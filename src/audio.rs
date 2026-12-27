//! Audio runtime — invoked by `start-audio`.
//!
//! Two backends are available, selected via [`AudioBackend`] when the program
//! is run:
//!
//! - [`AudioBackend::VM`] (default, always available): the program's audio
//!   entry point is compiled to bytecode and the cpal callback runs
//!   [`BytecodeProgram::execute`] once per sample. Portable, no external
//!   dependencies.
//!
//! - [`AudioBackend::C`] (gated on the `c_audio` feature): the program's C
//!   backend output is JIT-compiled to a dylib via `clang`, loaded via
//!   `libloading`, and the cpal callback calls the loaded function pointer
//!   directly. Faster but requires `clang` on the host.

use std::collections::VecDeque;
use std::sync::atomic::{AtomicBool, AtomicU32, Ordering};
use std::sync::{Arc, Mutex, OnceLock};

use cpal::traits::{DeviceTrait, HostTrait, StreamTrait};
use cpal::{
  BufferSize, FromSample, SampleRate, SizedSample, SupportedBufferSize,
};

use crate::interpreter::AudioStreamSettings;
use crate::midi_out::MidiMessage;
use crate::resample::Resampler;
use crate::thread_sync::{ThreadSharedTable, participant};
use crate::vm::bytecode::{BytecodeProgram, Code, UnixClock, system_unix_time};

/// The backend used to drive the audio thread's per-sample function. Picked
/// by the caller when starting an audio-capable program. Defaults to `VM`.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum AudioBackend {
  /// Compile to bytecode and run the bytecode VM per sample. Default;
  /// portable; no external dependencies.
  VM,
  /// JIT-compile the C backend output to a dylib and dlopen it.
  /// Requires the `c_audio` feature and a working `clang` on the host.
  /// Selecting this without the feature enabled panics at audio startup.
  C,
}

impl Default for AudioBackend {
  fn default() -> Self {
    Self::VM
  }
}

/// The compiled artifact the interpreter hands to `start-audio` once it
/// actually fires. The bytecode variant is always available; the C variant
/// only carries usable content with the `c_audio` feature.
pub enum AudioSource {
  Bytecode {
    program: BytecodeProgram,
    function_names: Vec<Arc<str>>,
    /// The main thread's shared-variable table, attached by the
    /// `start-audio` builtin (after activating it and bootstrap-publishing
    /// every shared global) so the audio thread's replica stays live: it
    /// adopts/publishes at each callback-batch boundary. `None` when the
    /// program has no thread-shared globals.
    shared_table: Option<Arc<ThreadSharedTable>>,
  },
  /// Pre-compiled C source string. Only constructible (and the audio path
  /// only wired up) when `c_audio` is enabled. The C path predates the
  /// shared-variable system: it bakes global values into the compiled
  /// source and never sees later main-thread writes.
  C(String),
}

/// A pending change for a running VM-backed audio stream, applied by the
/// cpal callback at its next batch boundary.
enum VmSwapMessage {
  /// Replace the whole driver — a freshly-compiled program, e.g. from a
  /// `--watch` reload. The new driver starts at its own sample 0, so
  /// `t`/`(audio-time)` restart alongside the rest of the program's state.
  Replace(Box<VmAudioDriver>),
  /// Start the program over after its audio code stopped with a runtime
  /// error (see `AudioRestart`): like `Replace`, except the new driver
  /// doesn't report the error the old one stopped with again.
  Restart(Box<VmAudioDriver>),
  /// Re-point the running driver at a different entry function in the same
  /// program, preserving program state and sample position. Carries an
  /// index into the running program's function table: entry *names* only
  /// exist at the IO-manager boundary (they're the one identifier shared
  /// between the main-thread artifact and the audio artifact, whose
  /// function orderings differ); they're resolved and validated against
  /// the running program before a message is ever sent.
  SwitchEntry(usize),
}

/// Main-thread bookkeeping for a running VM-backed stream.
struct VmStreamState {
  /// One-slot mailbox to the cpal callback. The callback only ever
  /// `try_lock`s it (never blocking the real-time thread); the main thread
  /// locks briefly to insert. A message overwritten before the callback
  /// consumes it is simply superseded — last write wins.
  mailbox: Arc<Mutex<Option<VmSwapMessage>>>,
  /// The entry the stream is currently (or will next be) running; makes
  /// the typical every-frame repeat `start-audio` call a cheap no-op.
  current_entry: Arc<str>,
  /// Function names of the running program, for resolving an entry switch
  /// to a function index before sending it to the callback.
  function_names: Vec<Arc<str>>,
  /// Set by `reset-audio-time`; the callback restarts the clock and clears
  /// it at its next batch. A flag rather than a mailbox message, so it
  /// never displaces a pending swap.
  reset_time: Arc<AtomicBool>,
  /// Whether the running driver's audio code has stopped with a runtime
  /// error (set by the callback, once per run): a later `start-audio`
  /// then restarts the program (`restart`) and clears it.
  stopped: Arc<AtomicBool>,
  /// The running program as compiled, to start it over.
  restart: AudioRestart,
  /// The settings the stream was opened with. A program asking for others
  /// gets a stream opened with them.
  settings: AudioStreamSettings,
  /// The output device's rate (`f32` bits), written by the callback; 0
  /// until its first batch.
  output_rate: Arc<AtomicU32>,
}

/// Active audio thread state. The cpal stream is `!Send`, so we stash it in a
/// Mutex on the thread that created it and never actually move it across
/// threads — the mutex is just a one-time-init slot.
struct AudioState {
  stream: cpal::Stream,
  vm: Option<VmStreamState>,
  #[cfg(feature = "c_audio")]
  c: Option<c_audio::CAudioState>,
}

// SAFETY: AudioState is only stashed in a Mutex on the thread that created
// it; we never actually move it across thread boundaries.
unsafe impl Send for AudioState {}

static AUDIO_STATE: Mutex<Option<AudioState>> = Mutex::new(None);

/// True iff a `start_audio_thread_*` call has previously succeeded in this
/// process. Used by IO managers to decide what to do when the
/// `start-audio` builtin fires for a second time without a fresh source —
/// if the stream is already running this is a benign repeat (typical
/// "called inside the frame callback" pattern); if not, the run was
/// started without audio support.
pub(crate) fn is_audio_thread_started() -> bool {
  AUDIO_STATE.lock().unwrap().is_some()
}

/// Find the index of the audio entry function in `function_names`.
fn find_audio_fn_index(
  entry_name: &str,
  function_names: &[Arc<str>],
) -> Result<usize, String> {
  function_names
    .iter()
    .position(|n| &**n == entry_name)
    .ok_or_else(|| {
      format!("audio entry `{entry_name}` not found in compiled bytecode")
    })
}

/// The sample formats the stream builder can emit: f32 natively, and
/// every other cpal format by converting easl's f32 samples per callback
/// (see `build_output_stream_in_format`, whose dispatch this must stay in
/// sync with).
fn supported_sample_format(format: cpal::SampleFormat) -> bool {
  use cpal::SampleFormat::*;
  matches!(
    format,
    F32 | F64 | I8 | I16 | I32 | I64 | U8 | U16 | U32 | U64
  )
}

/// Picks the output device and stream config `start-audio` uses: the
/// device's default config when its sample format is one we can emit,
/// otherwise a supported config from the device's list (preferring f32,
/// at a rate as close to 48kHz as that config allows). Devices differ
/// widely — AirPods report 24kHz in hands-free mode, pro interfaces
/// 96kHz, some hosts offer only integer formats — so nothing here may
/// assume a fixed rate or format; programs learn the real rate through
/// `(sample-rate)`.
fn preferred_output_device_and_config()
-> Result<(cpal::Device, cpal::SupportedStreamConfig), String> {
  let host = cpal::default_host();
  let device = host
    .default_output_device()
    .ok_or_else(|| "no audio output device".to_string())?;
  if let Ok(config) = device.default_output_config()
    && supported_sample_format(config.sample_format())
  {
    return Ok((device, config));
  }
  let supported: Vec<cpal::SupportedStreamConfigRange> = device
    .supported_output_configs()
    .map_err(|e| format!("query audio configs: {e}"))?
    .filter(|c| supported_sample_format(c.sample_format()))
    .collect();
  let range = supported
    .iter()
    .find(|c| c.sample_format() == cpal::SampleFormat::F32)
    .or_else(|| supported.first())
    .ok_or_else(|| {
      "no audio output config with a supported sample format".to_string()
    })?;
  let rate = SampleRate(
    48_000u32.clamp(range.min_sample_rate().0, range.max_sample_rate().0),
  );
  Ok((device, range.clone().with_sample_rate(rate)))
}

/// The sample rate `start-audio` would open a stream at right now for a
/// program that doesn't set one — the same device/config selection the
/// stream builder makes, and the rate such a program's audio code runs at.
/// `None` when no output device or usable config exists. Queried fresh on
/// every call: the default output device can change between program runs
/// (e.g. connecting bluetooth headphones between `--watch` reloads).
pub fn query_output_sample_rate() -> Option<f32> {
  preferred_output_device_and_config()
    .ok()
    .map(|(_, config)| config.sample_rate().0 as f32)
}

/// The config among `ranges` (a device's supported configs) that runs at
/// `rate` in `preferred`'s sample format and channel count, if the device
/// has one.
fn config_at_rate(
  mut ranges: impl Iterator<Item = cpal::SupportedStreamConfigRange>,
  preferred: &cpal::SupportedStreamConfig,
  rate: u32,
) -> Option<cpal::SupportedStreamConfig> {
  if preferred.sample_rate().0 == rate {
    return Some(preferred.clone());
  }
  ranges
    .find(|range| {
      range.channels() == preferred.channels()
        && range.sample_format() == preferred.sample_format()
        && (range.min_sample_rate().0..=range.max_sample_rate().0)
          .contains(&rate)
    })
    .map(|range| range.with_sample_rate(SampleRate(rate)))
}

/// The output device and config a stream opens with under `settings`: the
/// preferred config (`preferred_output_device_and_config`), at the rate
/// the program set when the device supports it.
fn output_device_and_config(
  settings: AudioStreamSettings,
) -> Result<(cpal::Device, cpal::SupportedStreamConfig), String> {
  let (device, preferred) = preferred_output_device_and_config()?;
  let config = settings
    .sample_rate
    .and_then(|rate| {
      config_at_rate(device.supported_output_configs().ok()?, &preferred, rate)
    })
    .unwrap_or(preferred);
  Ok((device, config))
}

/// The rate the output device runs at under `settings`
/// (`output-sample-rate`): the running stream's, when it was opened with
/// them, else the rate `start-audio` would open one at. `None` when no
/// output device or usable config exists.
pub(crate) fn output_sample_rate(settings: AudioStreamSettings) -> Option<f32> {
  if let Some(state) = AUDIO_STATE.lock().unwrap().as_ref()
    && let Some(vm) = &state.vm
    && vm.settings == settings
  {
    let rate = f32::from_bits(vm.output_rate.load(Ordering::Relaxed));
    if rate > 0. {
      return Some(rate);
    }
  }
  output_device_and_config(settings)
    .ok()
    .map(|(_, config)| config.sample_rate().0 as f32)
}

/// Set up a cpal output stream whose callback hands the whole interleaved
/// output buffer to `batch_fn` as `(output, channels, rate)`, opened on
/// the device's preferred config (whose rate `query_output_sample_rate`
/// reports) with `settings`' batch size, at `settings`' rate when the
/// device supports it (`rate` is the device's, either way). Returns the playing `Stream`,
/// which must be kept alive: here it's stored in `AUDIO_STATE`, and
/// embedders running their own audio engine on easl's device handling
/// (like easl-studio) keep it themselves.
pub fn build_audio_stream_batched<F>(
  settings: AudioStreamSettings,
  batch_fn: F,
) -> Result<cpal::Stream, String>
where
  F: FnMut(&mut [f32], usize, f32) + Send + 'static,
{
  let (device, supported) = output_device_and_config(settings)?;
  let sample_format = supported.sample_format();
  let channels = supported.channels() as usize;
  let rate = supported.sample_rate().0 as f32;
  let config = stream_config(&supported, settings, "output");
  let stream = build_output_stream_in_format(
    &device,
    &config,
    sample_format,
    channels,
    rate,
    batch_fn,
  )?;
  stream
    .play()
    .map_err(|e| format!("start audio playback: {e}"))?;
  Ok(stream)
}

/// The batch size of a stream opened without one set: what devices give by
/// default. It's requested rather than left to the device because a
/// device keeps the last size its process asked for (CoreAudio does), so a
/// `--watch` reload that stops setting one would keep the old size.
const DEFAULT_AUDIO_BATCH_FRAMES: u32 = 512;

/// The config to open a stream on a device whose preferred config is
/// `supported`: that config, with the batch size `settings` asks for (or
/// `DEFAULT_AUDIO_BATCH_FRAMES`) clamped to the sizes the device supports
/// (`direction` names the stream in the note saying so). A device that
/// doesn't report its sizes gets its default.
fn stream_config(
  supported: &cpal::SupportedStreamConfig,
  settings: AudioStreamSettings,
  direction: &str,
) -> cpal::StreamConfig {
  let mut config: cpal::StreamConfig = supported.config();
  let frames = settings.batch_frames.unwrap_or(DEFAULT_AUDIO_BATCH_FRAMES);
  match *supported.buffer_size() {
    SupportedBufferSize::Range { min, max } => {
      let clamped = frames.clamp(min, max);
      if clamped != frames && settings.batch_frames.is_some() {
        eprintln!(
          "Note: the audio {direction} device supports batches of {min} to \
           {max} frames, so it uses {clamped}-frame batches rather than \
           {frames}"
        );
      }
      config.buffer_size = BufferSize::Fixed(clamped);
    }
    SupportedBufferSize::Unknown => {
      if settings.batch_frames.is_some() {
        eprintln!(
          "Note: the audio {direction} device doesn't report the batch \
           sizes it supports, so it uses its default rather than \
           {frames}-frame batches"
        );
      }
    }
  }
  config
}

/// Builds the output stream in the device's sample format. f32 devices
/// take easl's samples directly; any other format runs `batch_fn` into a
/// reusable f32 scratch buffer and converts per sample (the scratch only
/// ever grows, so steady-state callbacks allocate nothing).
fn build_output_stream_in_format<F>(
  device: &cpal::Device,
  config: &cpal::StreamConfig,
  format: cpal::SampleFormat,
  channels: usize,
  rate: f32,
  mut batch_fn: F,
) -> Result<cpal::Stream, String>
where
  F: FnMut(&mut [f32], usize, f32) + Send + 'static,
{
  fn converting<T, F>(
    device: &cpal::Device,
    config: &cpal::StreamConfig,
    channels: usize,
    rate: f32,
    mut batch_fn: F,
  ) -> Result<cpal::Stream, String>
  where
    T: SizedSample + FromSample<f32>,
    F: FnMut(&mut [f32], usize, f32) + Send + 'static,
  {
    let mut scratch: Vec<f32> = vec![];
    device
      .build_output_stream(
        config,
        move |output: &mut [T], _: &cpal::OutputCallbackInfo| {
          scratch.resize(output.len(), 0.);
          batch_fn(&mut scratch, channels, rate);
          for (out, sample) in output.iter_mut().zip(scratch.iter()) {
            *out = T::from_sample(*sample);
          }
        },
        |err| eprintln!("audio stream error: {err}"),
        None,
      )
      .map_err(|e| format!("build audio stream: {e}"))
  }
  use cpal::SampleFormat::*;
  match format {
    F32 => device
      .build_output_stream(
        config,
        move |output: &mut [f32], _: &cpal::OutputCallbackInfo| {
          batch_fn(output, channels, rate);
        },
        |err| eprintln!("audio stream error: {err}"),
        None,
      )
      .map_err(|e| format!("build audio stream: {e}")),
    F64 => converting::<f64, F>(device, config, channels, rate, batch_fn),
    I8 => converting::<i8, F>(device, config, channels, rate, batch_fn),
    I16 => converting::<i16, F>(device, config, channels, rate, batch_fn),
    I32 => converting::<i32, F>(device, config, channels, rate, batch_fn),
    I64 => converting::<i64, F>(device, config, channels, rate, batch_fn),
    U8 => converting::<u8, F>(device, config, channels, rate, batch_fn),
    U16 => converting::<u16, F>(device, config, channels, rate, batch_fn),
    U32 => converting::<u32, F>(device, config, channels, rate, batch_fn),
    U64 => converting::<u64, F>(device, config, channels, rate, batch_fn),
    other => Err(format!("unsupported audio sample format {other}")),
  }
}

// ===================== Real-time audio input =====================
//
// A process-global capture stream (started by `start-listening`) pushes
// incoming frames, every channel kept, into a bounded FIFO. The output
// audio driver drains one frame per output sample into the program
// (`BytecodeProgram::audio_input`), where `(audio-input channel)`,
// `(audio-input)` (the frame's downmix), and `(audio-input-channel-count)`
// read it. This mirrors the MIDI listener: a device-owned callback thread
// produces, the real-time output callback consumes, and they meet only
// through a lock-guarded shared buffer.
//
// Input and output are independent devices on separate clocks. The input
// is opened at the program's rate when the device supports it, and
// resampled to it otherwise. Input piling up is dropped (see
// `CapturedInput::take_frames`), keeping its latency at the least the two
// streams' timing allows.

/// Max frames buffered before the input callback drops the oldest — caps
/// latency and prevents unbounded growth when nothing is consuming (e.g.
/// `start-listening` called without any `start-audio` output stream).
const AUDIO_INPUT_RING_CAPACITY: usize = 16384;

/// Audio input frames, interleaved: `channels` samples each, in the
/// device's channel order. The capture ring, and what a host supplies to a
/// [`VmAudioDriver`] in place of the live capture
/// (`VmAudioDriver::audio_input_override`).
#[derive(Clone, Debug, Default)]
pub struct AudioInputFrames {
  pub channels: usize,
  pub samples: VecDeque<f32>,
}

impl AudioInputFrames {
  /// Appends whole frames (interleaved, `channels` samples each), dropping
  /// the oldest frames past `capacity` frames.
  fn push_frames(
    &mut self,
    samples: impl IntoIterator<Item = f32>,
    capacity: usize,
  ) {
    self.samples.extend(samples);
    let max = capacity * self.channels;
    if self.samples.len() > max {
      let excess = self.samples.len() - max;
      self.samples.drain(..excess);
    }
  }

  /// Moves the next `frames` frames into `buffer` (replacing its contents),
  /// padded with silence when fewer are buffered.
  fn take_frames(&mut self, buffer: &mut Vec<f32>, frames: usize) {
    let wanted = frames * self.channels;
    buffer.clear();
    buffer.extend(self.samples.drain(..wanted.min(self.samples.len())));
    buffer.resize(wanted, 0.0);
  }
}

/// Output frames between backlog trims (about 0.17 s at 48 kHz). See
/// `CapturedInput::take_frames`.
const BACKLOG_WINDOW_FRAMES: usize = 8192;

/// The live capture: the frames the current input stream has delivered,
/// which stream that is, and how much of the buffered input the output has
/// needed lately.
#[derive(Debug, Default)]
struct CapturedInput {
  frames: AudioInputFrames,
  /// The current input stream's number. Frames from any other stream (a
  /// replaced one still delivering) are ignored.
  stream: u64,
  /// The fewest frames left over after a batch took its frames, among the
  /// batches since the last trim: input no batch needed, which only adds
  /// latency.
  min_leftover: Option<usize>,
  /// Output frames taken since the last trim.
  window_frames: usize,
  /// The current input stream's sample rate.
  rate: f32,
  /// Converts the input to the program's rate, when they differ: the rate
  /// it converts to, and the converter (see `take_frames`).
  resampler: Option<(f32, Resampler)>,
  /// Input frames on their way to the resampler.
  scratch: Vec<f32>,
}

impl CapturedInput {
  /// Starts accepting frames from a new stream with `channels` channels at
  /// `rate`, discarding what's buffered, and returns the stream's number.
  fn restart(&mut self, channels: usize, rate: f32) -> u64 {
    self.stream += 1;
    self.frames.channels = channels;
    self.frames.samples.clear();
    self.min_leftover = None;
    self.window_frames = 0;
    self.rate = rate;
    self.resampler = None;
    self.stream
  }

  /// Appends whole frames from input stream `stream`, if it's the current
  /// one (see `AudioInputFrames::push_frames`).
  fn push_frames(
    &mut self,
    stream: u64,
    samples: impl IntoIterator<Item = f32>,
    capacity: usize,
  ) {
    if stream == self.stream {
      self.frames.push_frames(samples, capacity);
    }
  }

  /// Moves the next `frames` frames at the program's `rate` into `buffer`,
  /// as `AudioInputFrames::take_frames` does, after dropping the backlog.
  /// Input at another rate goes through a resampler, which takes the input
  /// frames those frames need (about `frames` times the ratio of the
  /// rates). Input
  /// and output run on separate clocks, so input can pile up: a stream that
  /// started before the output, a late output batch, an input device
  /// running fast. Once per `BACKLOG_WINDOW_FRAMES` of output, the frames
  /// that every batch in the window left over were never needed, so the
  /// oldest that many are dropped at once, bringing the input back to the
  /// least latency the two streams' timing allows, at the cost of one jump
  /// in the input. Input that keeps arriving faster than the output takes it
  /// stays within about two windows of surplus.
  fn take_frames(&mut self, buffer: &mut Vec<f32>, frames: usize, rate: f32) {
    let channels = self.frames.channels;
    if channels == 0 || self.rate == rate {
      self.drop_backlog(frames, frames);
      self.frames.take_frames(buffer, frames);
      return;
    }
    if !matches!(&self.resampler, Some((to, _)) if *to == rate) {
      self.resampler = Some((rate, Resampler::new(channels, self.rate, rate)));
    }
    let needed = self.resampler.as_ref().unwrap().1.frames_needed(frames);
    self.drop_backlog(needed, frames);
    self.frames.take_frames(&mut self.scratch, needed);
    let (_, resampler) = self.resampler.as_mut().unwrap();
    resampler.push(&self.scratch);
    buffer.clear();
    resampler.produce(frames, buffer);
  }

  /// Records that a batch of `output_frames` frames is about to take
  /// `needed` input frames, and drops the backlog at the end of a window
  /// (see `take_frames`).
  fn drop_backlog(&mut self, needed: usize, output_frames: usize) {
    if self.frames.channels == 0 {
      return;
    }
    let available = self.frames.samples.len() / self.frames.channels;
    let leftover = available.saturating_sub(needed);
    let min_leftover = self.min_leftover.map_or(leftover, |m| m.min(leftover));
    self.window_frames += output_frames;
    if self.window_frames >= BACKLOG_WINDOW_FRAMES {
      self
        .frames
        .samples
        .drain(..min_leftover * self.frames.channels);
      self.min_leftover = None;
      self.window_frames = 0;
    } else {
      self.min_leftover = Some(min_leftover);
    }
  }
}

/// The captured input. Created on the first `start-listening`; shared (via
/// `Arc`) with the input stream's callback. Its channel count is the current
/// stream's (0 until one starts).
static AUDIO_INPUT_RING: OnceLock<Arc<Mutex<CapturedInput>>> = OnceLock::new();

fn audio_input_ring() -> &'static Arc<Mutex<CapturedInput>> {
  AUDIO_INPUT_RING.get_or_init(Default::default)
}

/// The live capture stream, kept alive here (it's `!Send`, so — like
/// `AudioState` — it's only ever stashed on the thread that built it).
/// Replacing it (a reload's `start-listening`, or selecting another device)
/// stops the old one.
struct AudioInputState {
  stream: cpal::Stream,
  /// The device's name, its config, and the settings the stream was opened
  /// with.
  source: (
    Option<String>,
    cpal::SupportedStreamConfig,
    AudioStreamSettings,
  ),
  /// Set when the stream reports an error (its device disconnected), after
  /// which it delivers nothing.
  failed: Arc<AtomicBool>,
}
// SAFETY: only stashed in this Mutex on the creating thread; never moved
// across threads.
unsafe impl Send for AudioInputState {}
static AUDIO_INPUT_STREAM: Mutex<Option<AudioInputState>> = Mutex::new(None);

/// Fills `buffer` with the next `frames` captured input frames
/// (interleaved) at the program's `rate`, padding with silence on
/// underrun, and returns their channel count and the input device's rate:
/// 0 for both, with `buffer` empty, when nothing is listening. Called once
/// per output batch by the audio driver, so the ring is locked once per
/// batch rather than once per sample.
pub(crate) fn drain_audio_input(
  buffer: &mut Vec<f32>,
  frames: usize,
  rate: f32,
) -> (usize, f32) {
  let Some(ring) = AUDIO_INPUT_RING.get() else {
    buffer.clear();
    return (0, 0.);
  };
  let mut ring = ring.lock().unwrap();
  ring.take_frames(buffer, frames, rate);
  (ring.frames.channels, ring.input_rate())
}

impl CapturedInput {
  /// The input stream's rate, 0 when nothing is listening.
  fn input_rate(&self) -> f32 {
    if self.frames.channels == 0 {
      0.
    } else {
      self.rate
    }
  }
}

/// The rate the audio input stream captures at, 0 when nothing is
/// listening (`input-sample-rate`).
pub(crate) fn input_sample_rate() -> f32 {
  AUDIO_INPUT_RING
    .get()
    .map_or(0., |ring| ring.lock().unwrap().input_rate())
}

/// The names of the available audio input devices, sorted alphabetically
/// so a caller can index into the list deterministically within a session
/// (absent device plug/unplug). Empty when enumeration fails or no input
/// devices exist. Backs the `listenable-sources` builtin.
pub fn listenable_sources() -> Vec<String> {
  let host = cpal::default_host();
  let mut names: Vec<String> = match host.input_devices() {
    Ok(devices) => devices.filter_map(|device| device.name().ok()).collect(),
    Err(_) => vec![],
  };
  names.sort();
  names
}

/// Resolves an input device: the default when `name` is `None`, else the
/// first whose name contains `name` (a substring match, so partial names
/// work). A miss lists the available devices to make selection easy.
fn resolve_input_device(name: Option<&str>) -> Result<cpal::Device, String> {
  let host = cpal::default_host();
  match name {
    None => host
      .default_input_device()
      .ok_or_else(|| "no audio input device available".to_string()),
    Some(name) => {
      let devices = host
        .input_devices()
        .map_err(|e| format!("enumerate audio input devices: {e}"))?;
      let mut available = vec![];
      for device in devices {
        match device.name() {
          Ok(device_name) if device_name.contains(name) => return Ok(device),
          Ok(device_name) => available.push(device_name),
          Err(_) => {}
        }
      }
      Err(format!(
        "no audio input device matching \"{name}\". Available input \
         devices: {}",
        if available.is_empty() {
          "(none)".to_string()
        } else {
          available.join(", ")
        }
      ))
    }
  }
}

/// Starts (or replaces) the real-time audio-input capture stream. `None`
/// uses the system default input device (typically the microphone); a name
/// selects a specific device by substring (e.g. a line-in / audio jack).
/// The stream is opened with `settings`' batch size, at the program's rate
/// (`settings`' or the output's) when the device supports it. Incoming
/// frames, every channel kept, are pushed into the shared ring that
/// `(audio-input)` reads.
pub fn start_audio_input(
  device_name: Option<&str>,
  settings: AudioStreamSettings,
) -> Result<(), String> {
  let device = resolve_input_device(device_name)?;
  let preferred = device
    .default_input_config()
    .map_err(|e| format!("query default audio input config: {e}"))?;
  let program_rate = settings
    .sample_rate
    .or_else(|| query_output_sample_rate().map(|rate| rate as u32));
  let supported = program_rate
    .and_then(|rate| {
      config_at_rate(device.supported_input_configs().ok()?, &preferred, rate)
    })
    .unwrap_or(preferred);
  // A stream already capturing this device with this config and these
  // settings is kept (a reload's `start-listening`): restarting it would
  // drop the input for the new stream's startup, about a tenth of a second.
  let source = (device.name().ok(), supported.clone(), settings);
  if AUDIO_INPUT_STREAM
    .lock()
    .unwrap()
    .as_ref()
    .is_some_and(|state| {
      state.source == source && !state.failed.load(Ordering::Relaxed)
    })
  {
    return Ok(());
  }
  let sample_format = supported.sample_format();
  let channels = supported.channels() as usize;
  let rate = supported.sample_rate().0 as f32;
  let config = stream_config(&supported, settings, "input");
  let ring = audio_input_ring().clone();
  // The old stream is paused, not just dropped: for an input device other
  // than the system default, cpal (0.15) keeps a stream alive through the
  // disconnect listener it registers, so a dropped one keeps delivering.
  // (The ring ignores a replaced stream's frames anyway.)
  if let Some(old) = AUDIO_INPUT_STREAM.lock().unwrap().take() {
    let _ = old.stream.pause();
  }
  let stream_number = ring.lock().unwrap().restart(channels, rate);
  let failed = Arc::new(AtomicBool::new(false));
  let stream = build_input_stream_in_format(
    &device,
    &config,
    sample_format,
    channels,
    ring.clone(),
    stream_number,
    failed.clone(),
  )
  .and_then(|stream| {
    stream
      .play()
      .map_err(|e| format!("start audio input capture: {e}"))?;
    Ok(stream)
  });
  let stream = match stream {
    Ok(stream) => stream,
    Err(e) => {
      ring.lock().unwrap().restart(0, 0.);
      return Err(e);
    }
  };
  *AUDIO_INPUT_STREAM.lock().unwrap() = Some(AudioInputState {
    stream,
    source,
    failed,
  });
  Ok(())
}

/// Builds the capture stream in the device's sample format, converting each
/// sample to `f32` and pushing whole frames into `ring` as its stream
/// number `stream` (dropping the oldest frames past the capacity bound),
/// and setting `failed` if the stream reports an error.
fn build_input_stream_in_format(
  device: &cpal::Device,
  config: &cpal::StreamConfig,
  format: cpal::SampleFormat,
  channels: usize,
  ring: Arc<Mutex<CapturedInput>>,
  stream: u64,
  failed: Arc<AtomicBool>,
) -> Result<cpal::Stream, String> {
  fn typed<T>(
    device: &cpal::Device,
    config: &cpal::StreamConfig,
    channels: usize,
    ring: Arc<Mutex<CapturedInput>>,
    stream: u64,
    failed: Arc<AtomicBool>,
  ) -> Result<cpal::Stream, String>
  where
    T: SizedSample,
    f32: FromSample<T>,
  {
    device
      .build_input_stream(
        config,
        move |input: &[T], _: &cpal::InputCallbackInfo| {
          let whole_frames = input.len() / channels.max(1) * channels;
          ring.lock().unwrap().push_frames(
            stream,
            input[..whole_frames].iter().map(|&s| f32::from_sample_(s)),
            AUDIO_INPUT_RING_CAPACITY,
          );
        },
        move |err| {
          failed.store(true, Ordering::Relaxed);
          eprintln!("audio input stream error: {err}");
        },
        None,
      )
      .map_err(|e| format!("build audio input stream: {e}"))
  }
  use cpal::SampleFormat::*;
  match format {
    F32 => typed::<f32>(device, config, channels, ring, stream, failed),
    F64 => typed::<f64>(device, config, channels, ring, stream, failed),
    I8 => typed::<i8>(device, config, channels, ring, stream, failed),
    I16 => typed::<i16>(device, config, channels, ring, stream, failed),
    I32 => typed::<i32>(device, config, channels, ring, stream, failed),
    I64 => typed::<i64>(device, config, channels, ring, stream, failed),
    U8 => typed::<u8>(device, config, channels, ring, stream, failed),
    U16 => typed::<u16>(device, config, channels, ring, stream, failed),
    U32 => typed::<u32>(device, config, channels, ring, stream, failed),
    U64 => typed::<u64>(device, config, channels, ring, stream, failed),
    other => Err(format!("unsupported audio input sample format {other}")),
  }
}

/// Per-sample wrapper over [`build_audio_stream_batched`], used by the C
/// audio path (whose unit of execution is a single function-pointer call).
#[cfg(feature = "c_audio")]
fn build_audio_stream<F>(sample_fn: F) -> Result<cpal::Stream, String>
where
  F: FnMut(f32, f32) -> f32 + Send + 'static,
{
  let mut sample_fn = sample_fn;
  let mut sample_index: u64 = 0;
  build_audio_stream_batched(
    AudioStreamSettings::default(),
    move |output, channels, rate| {
      for frame in output.chunks_mut(channels) {
        let t = sample_index as f32 / rate;
        sample_index = sample_index.wrapping_add(1);
        let sample = sample_fn(t, rate).clamp(-1.0, 1.0);
        for s in frame.iter_mut() {
          *s = sample;
        }
      }
    },
  )
}

/// One audio thread's iteration engine: the compiled bytecode replica plus
/// the shared-table plumbing for its batch boundaries. A batch (one cpal
/// callback, or one scripted step in the thread-sync test harness) adopts
/// newer cross-thread snapshots, runs the audio function once per sample,
/// and publishes whatever shared globals the samples wrote. The trace hooks
/// monomorphize away when passed `|_| {}` (the production path).
pub struct VmAudioDriver {
  program: BytecodeProgram,
  function_names: Vec<Arc<str>>,
  fn_index: usize,
  return_position: usize,
  /// Slot of the implicit `easl_audio_time` var, present iff the program
  /// calls `(audio-time)` (see `Program::extract_audio_info`). Written
  /// before every sample.
  time_slot: Option<usize>,
  /// Slot of the implicit `easl_sample_rate` var, present iff the program
  /// calls `(sample-rate)`. Written once per batch.
  rate_slot: Option<usize>,
  /// Slots/region of the implicit `easl_midi_*` vars, present iff the
  /// program queries MIDI. Refreshed once per batch from the live
  /// listener (or `midi_override`).
  midi_cc_slot: Option<usize>,
  midi_aftertouch_slot: Option<usize>,
  midi_pitch_bend_slot: Option<usize>,
  midi_down_notes_region: Option<usize>,
  /// Base slot of the `get-midi-note` table (`[128: (Option MidiNote)]`).
  midi_notes_slot: Option<usize>,
  /// Whether the program reads audio input. If so, each batch drains a
  /// frame per sample from the capture ring (locking it once per batch) into
  /// the program's `audio_input`.
  reads_audio_input: bool,
  /// Whether the program reads the input's sample rate without reading
  /// input, which each batch then looks up.
  reads_input_rate: bool,
  /// The output device's rate, when it differs from the rate the program
  /// runs at (`set_output_rate`).
  output_rate: Option<f32>,
  /// When set, input frames come from this instead of the live capture
  /// ring: tests (which must never open a real input device) and hosts with
  /// their own input. Padded with silence when exhausted.
  pub audio_input_override: Option<AudioInputFrames>,
  /// Generation of the MIDI snapshot last written into the replica —
  /// batches where no MIDI events arrived skip all refresh work.
  last_midi_generation: Option<u64>,
  /// When set, MIDI refreshes read this instead of the live listener —
  /// the deterministic path for tests (which must never touch real MIDI
  /// devices; setting it also keeps the process-global listener from
  /// ever starting).
  pub midi_override: Option<Arc<crate::interpreter::MidiState>>,
  /// The MIDI messages the current batch has sent, sent on after its last
  /// sample (preallocated, so a batch sending a few allocates nothing).
  midi_out: Vec<MidiMessage>,
  /// The clock `unix-time` reads in audio code: the system clock by
  /// default. Hosts without one (the web's audio worklet) give theirs, and
  /// tests a fixed one.
  pub unix_clock: UnixClock,
  /// When set, each batch's MIDI messages are appended here instead of
  /// going to the MIDI output — the path for tests (which must never touch
  /// real MIDI devices) and for hosts that send them on themselves.
  pub midi_out_capture: Option<Vec<MidiMessage>>,
  shared_table: Option<Arc<ThreadSharedTable>>,
  sample_index: u64,
  /// The runtime error the audio code stopped with, described with where
  /// it happened. Once it's set, the driver runs no more code: every
  /// sample is silent.
  runtime_error: Option<String>,
  /// The runtime error the run this one restarted reported (see
  /// `follow`), which this run doesn't report again if it stops with it.
  previously_reported_error: Option<String>,
  /// Whether `take_reported_error` has handed out this run's error.
  error_taken: bool,
  /// Whether `take_stop` has reported that this run stopped.
  stop_taken: bool,
}

/// An audio program as compiled, before any of it ran, to start over once
/// its audio code has stopped with a runtime error: a later `start-audio`
/// gives the program a fresh run (its state initialized again, adopting the
/// shared variables, from sample 0) at the entry it names.
#[derive(Clone)]
pub struct AudioRestart {
  code: Code,
  function_names: Vec<Arc<str>>,
  shared_table: Option<Arc<ThreadSharedTable>>,
}

impl AudioRestart {
  /// The restart of `program`, before it runs any audio code.
  pub fn new(
    program: &BytecodeProgram,
    function_names: &[Arc<str>],
    shared_table: Option<Arc<ThreadSharedTable>>,
  ) -> Self {
    Self {
      code: program.code.clone(),
      function_names: function_names.to_vec(),
      shared_table,
    }
  }
  /// A fresh run of the program, at `entry_name`.
  pub fn driver(&self, entry_name: &str) -> Result<VmAudioDriver, String> {
    VmAudioDriver::new(
      entry_name,
      BytecodeProgram::from_code(self.code.clone()),
      &self.function_names,
      self.shared_table.clone(),
    )
  }
}

impl VmAudioDriver {
  pub fn new(
    entry_name: &str,
    mut program: BytecodeProgram,
    function_names: &[Arc<str>],
    shared_table: Option<Arc<ThreadSharedTable>>,
  ) -> Result<Self, String> {
    if let Some(table) = &shared_table {
      program.attach_shared_atomics(table);
    }
    let fn_index = find_audio_fn_index(entry_name, function_names)?;
    let return_position =
      program.get_function_return_position(fn_index) as usize;
    let time_slot = program
      .get_global_slot("easl_audio_time")
      .map(|(slot, _)| slot as usize);
    let rate_slot = program
      .get_global_slot("easl_sample_rate")
      .map(|(slot, _)| slot as usize);
    let midi_cc_slot = program
      .get_global_slot("easl_midi_cc")
      .map(|(slot, _)| slot as usize);
    let midi_aftertouch_slot = program
      .get_global_slot("easl_midi_aftertouch")
      .map(|(slot, _)| slot as usize);
    let midi_pitch_bend_slot = program
      .get_global_slot("easl_midi_pitch_bend")
      .map(|(slot, _)| slot as usize);
    let midi_down_notes_region = program
      .code
      .dyn_memory_regions
      .iter()
      .find(|(name, _, _)| &**name == "easl_midi_down_notes")
      .map(|(_, region, _)| *region as usize);
    let midi_notes_slot = program
      .get_global_slot("easl_midi_notes")
      .map(|(slot, _)| slot as usize);
    let reads_audio_input = program.code.reads_audio_input();
    let reads_input_rate = program.code.reads_input_rate();
    Ok(Self {
      program,
      function_names: function_names.to_vec(),
      fn_index,
      return_position,
      time_slot,
      rate_slot,
      midi_cc_slot,
      midi_aftertouch_slot,
      midi_pitch_bend_slot,
      midi_down_notes_region,
      midi_notes_slot,
      reads_audio_input,
      reads_input_rate,
      output_rate: None,
      audio_input_override: None,
      last_midi_generation: None,
      midi_override: None,
      midi_out: Vec::with_capacity(256),
      unix_clock: system_unix_time,
      midi_out_capture: None,
      shared_table,
      sample_index: 0,
      runtime_error: None,
      previously_reported_error: None,
      error_taken: false,
      stop_taken: false,
    })
  }

  /// Takes over from `previous`, the run this one restarts: an error it
  /// reported isn't reported again, so a program failing the same way on
  /// every restart (say, one calling `start-audio` every frame) reports it
  /// once.
  pub fn follow(&mut self, previous: &mut VmAudioDriver) {
    self.previously_reported_error = previous
      .runtime_error
      .take()
      .or_else(|| previous.previously_reported_error.take());
  }

  /// Whether this run's audio code has stopped with a runtime error, true
  /// only the first time it's asked after it did: how a host learns to
  /// restart the program at the next `start-audio`, whether or not the
  /// error is reported again.
  pub fn take_stop(&mut self) -> bool {
    if self.stop_taken || self.runtime_error.is_none() {
      return false;
    }
    self.stop_taken = true;
    true
  }

  /// The runtime error this run stopped with, the first time it's asked
  /// for, unless the run it restarted reported the same one: what a host
  /// reports where stderr doesn't reach (the web's audio worklet).
  pub fn take_reported_error(&mut self) -> Option<&str> {
    if self.runtime_error.is_none()
      || self.error_taken
      || self.runtime_error == self.previously_reported_error
    {
      return None;
    }
    self.error_taken = true;
    self.runtime_error.as_deref()
  }

  /// Refreshes the audio replica's copies of the implicit `easl_midi_*`
  /// vars from the current MIDI snapshot, once per batch. Lock-free and
  /// allocation-free in the steady state: the snapshot load is an
  /// `arc_swap` read, and the generation check skips everything (including
  /// the one allocation, the down-notes region rebuild) until a MIDI
  /// event actually arrives.
  fn refresh_midi(&mut self) {
    if self.midi_cc_slot.is_none()
      && self.midi_aftertouch_slot.is_none()
      && self.midi_pitch_bend_slot.is_none()
      && self.midi_down_notes_region.is_none()
      && self.midi_notes_slot.is_none()
    {
      return;
    }
    let midi = match &self.midi_override {
      Some(state) => state.clone(),
      None => crate::midi::current_midi_state(),
    };
    if self.last_midi_generation == Some(midi.generation) {
      return;
    }
    self.last_midi_generation = Some(midi.generation);
    if let Some(slot) = self.midi_cc_slot {
      for (i, value) in midi.cc.iter().enumerate() {
        self.program.stack[slot + i] = value.to_bits();
      }
    }
    if let Some(slot) = self.midi_aftertouch_slot {
      self.program.stack[slot] = midi.channel_aftertouch.to_bits();
    }
    if let Some(slot) = self.midi_pitch_bend_slot {
      self.program.stack[slot] = midi.pitch_bend.to_bits();
    }
    if let Some(region) = self.midi_down_notes_region {
      self.program.dyn_memory[region] = crate::vm::bytecode::DynMemory::Words(
        midi
          .down_notes
          .iter()
          .flat_map(|n| [n.note, n.velocity.to_bits(), n.aftertouch.to_bits()])
          .collect(),
      );
    }
    if let Some(slot) = self.midi_notes_slot {
      let words = midi.note_table_words();
      self.program.stack[slot..slot + words.len()].copy_from_slice(&words);
    }
  }

  /// Restarts the clock: the next sample is sample 0, so `t`,
  /// `(audio-time)`, and `(audio-time period)` count from 0 again.
  pub fn reset_time(&mut self) {
    self.sample_index = 0;
  }

  /// Re-points the driver at a different entry function in its program, by
  /// name. Resolution happens once, here; everything past this point (the
  /// swap mailbox, the actual switch) works in function indices.
  pub fn switch_entry(&mut self, entry_name: &str) -> Result<(), String> {
    let fn_index = find_audio_fn_index(entry_name, &self.function_names)?;
    self.switch_entry_by_index(fn_index);
    Ok(())
  }

  /// Index-based sibling of `switch_entry`. Preserves all program state
  /// and the sample position (`t` keeps advancing — an entry switch is a
  /// live-performance move, not a restart). Message-ordering invariants
  /// make an index from a different artifact unreachable (a `Replace`
  /// superseding a pending switch drops it; a switch after a pending
  /// `Replace` retargets that driver directly), so the bounds check is
  /// pure insurance — a panic here would unwind into the real-time
  /// callback.
  fn switch_entry_by_index(&mut self, fn_index: usize) {
    if fn_index >= self.program.code.functions.len() {
      eprintln!("audio entry switch: function index out of range, ignoring");
      return;
    }
    self.fn_index = fn_index;
    self.return_position =
      self.program.get_function_return_position(fn_index) as usize;
  }

  /// Sets the output device's rate, which `(output-sample-rate)` reads, for
  /// a program running at another rate (resampled to it). Without it, the
  /// output runs at the program's rate.
  pub(crate) fn set_output_rate(&mut self, rate: f32) {
    self.output_rate = Some(rate);
  }

  /// The runtime error the audio code stopped with, if it has.
  pub fn runtime_error(&self) -> Option<&str> {
    self.runtime_error.as_deref()
  }

  /// Runs one batch of `frames` samples, calling `emit` with each computed
  /// (already clamped) sample. Adopts before the first sample and publishes
  /// after the last, so within a batch every read of a shared global is
  /// stable and the batch's writes become visible to other threads as one
  /// unit. A runtime error stops the audio code: it's reported on stderr
  /// (unless the run this one restarted reported the same one), and the
  /// rest of this batch and every later one is silent.
  pub fn run_batch(
    &mut self,
    frames: usize,
    rate: f32,
    mut emit: impl FnMut(f32),
    on_adopt: impl FnMut(u16),
    on_publish: impl FnMut(u16),
  ) {
    if self.runtime_error.is_some() {
      (0..frames).for_each(|_| emit(0.0));
      return;
    }
    if let Some(table) = &self.shared_table {
      self
        .program
        .adopt_shared(table, participant::AUDIO, on_adopt);
    }
    if let Some(slot) = self.rate_slot {
      self.program.stack[slot] = rate.to_bits();
    }
    self.program.audio_output_rate = self.output_rate.unwrap_or(rate);
    self.refresh_midi();
    // Pull this batch's captured input frames up front (one ring lock per
    // batch); each sample then selects its frame. Input a host supplies is
    // at the program's rate.
    if self.reads_audio_input {
      let input = &mut self.program.audio_input;
      let input_rate;
      (input.channels, input_rate) = match self.audio_input_override.as_mut() {
        Some(frames_override) => {
          frames_override.take_frames(&mut input.frames, frames);
          (frames_override.channels, rate)
        }
        None => drain_audio_input(&mut input.frames, frames, rate),
      };
      self.program.audio_input_rate =
        if input.channels == 0 { 0. } else { input_rate };
    } else if self.reads_input_rate {
      self.program.audio_input_rate = match &self.audio_input_override {
        Some(frames_override) if frames_override.channels > 0 => rate,
        Some(_) => 0.,
        None => input_sample_rate(),
      };
    }
    for i in 0..frames {
      let t = self.sample_index as f32 / rate;
      self.program.audio_samples = self.sample_index;
      self.program.audio_rate = rate;
      self.sample_index = self.sample_index.wrapping_add(1);
      if let Some(slot) = self.time_slot {
        self.program.stack[slot] = t.to_bits();
      }
      if self.reads_audio_input {
        self.program.audio_input.select_frame(i);
      }
      self.program.prepare_to_run_function(self.fn_index);
      let mut reset_time = false;
      if let Err(trap) = self.program.execute_audio(
        &mut self.midi_out,
        &mut reset_time,
        self.unix_clock,
      ) {
        let error = self.program.describe_trap(&trap.to_string());
        if self.previously_reported_error.as_ref() != Some(&error) {
          eprintln!("Runtime error in audio code: {error}");
        }
        self.runtime_error = Some(error);
        (i..frames).for_each(|_| emit(0.0));
        return;
      }
      // A reset by the sample's own code makes the next sample sample 0.
      if reset_time {
        self.sample_index = 0;
      }
      emit(
        f32::from_bits(self.program.stack[self.return_position])
          .clamp(-1.0, 1.0),
      );
    }
    if let Some(table) = &self.shared_table {
      self
        .program
        .publish_shared(table, participant::AUDIO, 0, on_publish);
    }
    match &mut self.midi_out_capture {
      Some(capture) => capture.append(&mut self.midi_out),
      None => {
        for message in self.midi_out.drain(..) {
          crate::midi::send_midi(message);
        }
      }
    }
  }
}

/// Boot the audio thread with the bytecode VM driver, or — if a VM-backed
/// stream is already running — hand it the new driver as a hot-swap,
/// applied at the callback's next batch boundary. Hot-swapping is what
/// makes the CLI's `--watch` reload work for audio: each reload compiles a
/// fresh program whose first `start-audio` call lands here with a fresh
/// source, and the running stream switches to it without being torn down
/// and rebuilt (no device re-open, no gap in playback) — unless the
/// program asks for different `settings` than the stream was opened with,
/// which take a new stream.
pub fn start_audio_thread_vm(
  entry_name: &str,
  program: BytecodeProgram,
  function_names: Vec<Arc<str>>,
  shared_table: Option<Arc<ThreadSharedTable>>,
  settings: AudioStreamSettings,
) -> Result<(), String> {
  // The MIDI sender starts here, on the main thread, rather than at the
  // audio thread's first send.
  if program.code.sends_midi() {
    crate::midi::start_output();
  }
  let restart =
    AudioRestart::new(&program, &function_names, shared_table.clone());
  let mut driver =
    VmAudioDriver::new(entry_name, program, &function_names, shared_table)?;
  let mut state_lock = AUDIO_STATE.lock().unwrap();
  if let Some(state) = state_lock.as_mut() {
    let Some(vm) = state.vm.as_mut() else {
      eprintln!(
        "Note: `start-audio` called with the VM backend, but the audio \
         thread was previously started via the C backend. Ignoring."
      );
      return Ok(());
    };
    if vm.settings != settings {
      // The old stream is paused before it's dropped, so it stops at once
      // even if cpal keeps it alive (see `start_audio_input`).
      if let Some(old) = state_lock.take() {
        let _ = old.stream.pause();
      }
    }
  }
  if let Some(state) = state_lock.as_mut()
    && let Some(vm) = state.vm.as_mut()
  {
    vm.current_entry = entry_name.into();
    vm.function_names = function_names;
    vm.restart = restart;
    // A stop the old run reported isn't the new program's to restart.
    vm.stopped.store(false, Ordering::Relaxed);
    *vm.mailbox.lock().unwrap() =
      Some(VmSwapMessage::Replace(Box::new(driver)));
    return Ok(());
  }
  let mailbox: Arc<Mutex<Option<VmSwapMessage>>> = Arc::new(Mutex::new(None));
  let cb_mailbox = mailbox.clone();
  let reset_time = Arc::new(AtomicBool::new(false));
  let cb_reset_time = reset_time.clone();
  let stopped = Arc::new(AtomicBool::new(false));
  let cb_stopped = stopped.clone();
  let output_rate = Arc::new(AtomicU32::new(0));
  let cb_output_rate = output_rate.clone();
  let program_rate = settings.sample_rate.map(|rate| rate as f32);
  let mut conversion = OutputConversion::default();
  let batch = move |output: &mut [f32], channels: usize, rate: f32| {
    // Apply any pending swap first, so it takes effect at a batch
    // boundary. `try_lock` only: if the main thread happens to be
    // mid-insert, run the old driver one more batch rather than blocking
    // the real-time thread.
    if let Ok(mut pending) = cb_mailbox.try_lock()
      && let Some(message) = pending.take()
    {
      match message {
        VmSwapMessage::Replace(new_driver) => {
          // Dropping the old driver deallocates its program here on the
          // audio thread — a one-off cost at swap time, well within a
          // batch's time budget.
          driver = *new_driver;
        }
        VmSwapMessage::Restart(mut new_driver) => {
          new_driver.follow(&mut driver);
          driver = *new_driver;
        }
        VmSwapMessage::SwitchEntry(fn_index) => {
          driver.switch_entry_by_index(fn_index);
        }
      }
    }
    if cb_reset_time.swap(false, Ordering::Relaxed) {
      driver.reset_time();
    }
    cb_output_rate.store(rate.to_bits(), Ordering::Relaxed);
    conversion.run_batch(&mut driver, output, channels, rate, program_rate);
    if driver.take_stop() {
      cb_stopped.store(true, Ordering::Relaxed);
    }
  };
  let stream = build_audio_stream_batched(settings, batch)?;
  *state_lock = Some(AudioState {
    stream,
    vm: Some(VmStreamState {
      mailbox,
      current_entry: entry_name.into(),
      function_names,
      reset_time,
      stopped,
      restart,
      settings,
      output_rate,
    }),
    #[cfg(feature = "c_audio")]
    c: None,
  });
  Ok(())
}

/// Runs a driver's batches for an output device, converting from the rate
/// the program runs at when the device runs at another, with the buffers
/// that takes (reused, so steady-state batches allocate nothing). Hosts
/// running a `VmAudioDriver` on their own stream use one per driver, in
/// place of calling `run_batch` directly, to play a program at a rate the
/// device can't run at.
#[derive(Default)]
pub struct OutputConversion {
  /// The rates it converts between, and the converter.
  resampler: Option<((f32, f32), Resampler)>,
  /// The program's samples for the current batch.
  samples: Vec<f32>,
  /// Those samples at the device's rate.
  converted: Vec<f32>,
}

impl OutputConversion {
  /// Fills `output` (interleaved, `channels` samples a frame, each frame
  /// one sample on every channel) at the device's `rate` from samples the
  /// driver computes at `program_rate` (the device's, when `None`), and
  /// tells the driver the device's rate, which `(output-sample-rate)` reads.
  pub fn run_batch(
    &mut self,
    driver: &mut VmAudioDriver,
    output: &mut [f32],
    channels: usize,
    rate: f32,
    program_rate: Option<f32>,
  ) {
    let frame_count = output.len() / channels;
    let program_rate = program_rate.unwrap_or(rate);
    let mut frames = output.chunks_mut(channels);
    if program_rate == rate {
      driver.run_batch(
        frame_count,
        rate,
        |sample| {
          frames
            .next()
            .expect("emit called past batch end")
            .fill(sample);
        },
        |_| {},
        |_| {},
      );
      return;
    }
    driver.set_output_rate(rate);
    if !matches!(&self.resampler, Some((rates, _)) if *rates == (program_rate, rate))
    {
      self.resampler =
        Some(((program_rate, rate), Resampler::new(1, program_rate, rate)));
    }
    let (_, resampler) = self.resampler.as_mut().unwrap();
    let needed = resampler.frames_needed(frame_count);
    self.samples.clear();
    let samples = &mut self.samples;
    driver.run_batch(
      needed,
      program_rate,
      |sample| samples.push(sample),
      |_| {},
      |_| {},
    );
    resampler.push(&self.samples);
    self.converted.clear();
    resampler.produce(frame_count, &mut self.converted);
    for (frame, &sample) in frames.zip(&self.converted) {
      frame.fill(sample.clamp(-1.0, 1.0));
    }
  }
}

/// Restarts a running VM-backed audio stream's clock at its next batch
/// (`reset-audio-time`). Without a running stream, or on a C-backend one,
/// there's no clock to reset.
pub fn reset_audio_time() {
  if let Some(state) = AUDIO_STATE.lock().unwrap().as_ref()
    && let Some(vm) = &state.vm
  {
    vm.reset_time.store(true, Ordering::Relaxed);
  }
}

/// Re-points a running VM-backed audio stream at a different entry
/// function in its already-loaded program. This is what repeated
/// `start-audio` calls within one program run come through (the compiled
/// source was consumed by the first call): with the same entry name — the
/// typical every-frame repeat — it's a cheap no-op; with a different name,
/// the running program switches entries at the next batch boundary,
/// preserving its state and sample position. Once the audio code has
/// stopped with a runtime error, any call starts the program over at the
/// entry it names (`AudioRestart`). On a C-backend stream this is a no-op —
/// the C driver calls a fixed compiled-in symbol, and without a fresh
/// source there is nothing to switch to.
pub fn switch_vm_audio_entry(entry_name: &str) -> Result<(), String> {
  let mut state_lock = AUDIO_STATE.lock().unwrap();
  let Some(state) = state_lock.as_mut() else {
    return Err("`start-audio`: no audio stream is running".to_string());
  };
  let Some(vm) = state.vm.as_mut() else {
    return Ok(());
  };
  if vm.stopped.swap(false, Ordering::Relaxed) {
    let driver = vm.restart.driver(entry_name)?;
    vm.current_entry = entry_name.into();
    *vm.mailbox.lock().unwrap() =
      Some(VmSwapMessage::Restart(Box::new(driver)));
    return Ok(());
  }
  if *vm.current_entry == *entry_name {
    return Ok(());
  }
  let fn_index = find_audio_fn_index(entry_name, &vm.function_names)?;
  vm.current_entry = entry_name.into();
  let mut pending = vm.mailbox.lock().unwrap();
  *pending = Some(match pending.take() {
    // An unconsumed replacement is still pending; retarget it directly so
    // the entry switch isn't lost when the replacement lands.
    Some(VmSwapMessage::Replace(mut driver)) => {
      driver.switch_entry_by_index(fn_index);
      VmSwapMessage::Replace(driver)
    }
    Some(VmSwapMessage::Restart(mut driver)) => {
      driver.switch_entry_by_index(fn_index);
      VmSwapMessage::Restart(driver)
    }
    _ => VmSwapMessage::SwitchEntry(fn_index),
  });
  Ok(())
}

/// Tears down the audio thread, if one is running: drops the cpal stream
/// (stopping playback) and clears all audio state, so a later
/// `start-audio` builds a fresh stream. Must be called from the thread
/// that started the audio — the cpal stream is not `Send`. The CLI's
/// `--watch` loop uses this when a reloaded program no longer has an audio
/// entry point; audio otherwise deliberately persists across reloads so
/// that `start-audio` hot-swaps instead of glitching.
pub fn stop_audio() {
  *AUDIO_STATE.lock().unwrap() = None;
}

/// Boot the audio thread with the C backend (JIT-compiled dylib). Requires
/// the `c_audio` feature.
#[cfg(feature = "c_audio")]
pub(crate) fn start_audio_thread_c(
  entry_name: &str,
  c_source: &str,
) -> Result<(), String> {
  c_audio::start_audio_thread_c(entry_name, c_source, &AUDIO_STATE)
}

#[cfg(not(feature = "c_audio"))]
pub(crate) fn start_audio_thread_c(
  _entry_name: &str,
  _c_source: &str,
) -> Result<(), String> {
  panic!(
    "AudioBackend::C was selected, but the `c_audio` cargo feature is not \
     enabled. Either enable `c_audio` (which adds a runtime dependency on \
     `clang` and `libloading`) or use AudioBackend::VM (the default)."
  )
}

#[cfg(feature = "c_audio")]
mod c_audio {
  //! C-backend audio path. Compiles the program's C source to a dylib via
  //! `clang`, dlopens it via `libloading`, and the cpal callback calls the
  //! loaded function pointer.

  use std::io::Write;
  use std::path::{Path, PathBuf};
  use std::process::Command;
  use std::sync::atomic::{AtomicPtr, AtomicU64, Ordering};
  use std::sync::{Arc, Mutex};

  use super::{AudioState, build_audio_stream};
  use crate::compiler::util::compile_word;

  type AudioFn = unsafe extern "C" fn(f32, f32) -> f32;

  pub(super) struct CAudioState {
    pub(crate) _lib: libloading::Library,
    pub(crate) _counter: Arc<AtomicU64>,
    pub(crate) _fn_ptr: Arc<AtomicPtr<()>>,
  }

  fn easl_fn_name_to_c(name: &str) -> String {
    compile_word(name.into())
  }

  fn inject_forward_decls(c_code: &str) -> String {
    let mut decls = String::new();
    for line in c_code.lines() {
      let trimmed = line.trim_start();
      if trimmed.starts_with("static")
        || trimmed.starts_with("inline")
        || trimmed.starts_with("typedef")
      {
        continue;
      }
      if !line.ends_with('{') {
        continue;
      }
      if !(line.contains('(') && line.contains(')')) {
        continue;
      }
      let decl = format!("{};\n", line.trim_end_matches('{').trim_end());
      decls.push_str(&decl);
    }
    format!("{decls}\n{c_code}")
  }

  fn compile_c_to_dylib(
    c_code: &str,
    tmp_dir: &Path,
    generation: u64,
  ) -> Result<PathBuf, String> {
    let c_path = tmp_dir.join(format!("audio_{generation}.c"));
    let dylib_name = if cfg!(target_os = "macos") {
      format!("libaudio_{generation}.dylib")
    } else if cfg!(target_os = "windows") {
      format!("audio_{generation}.dll")
    } else {
      format!("libaudio_{generation}.so")
    };
    let dylib_path = tmp_dir.join(dylib_name);
    {
      let mut f =
        std::fs::File::create(&c_path).map_err(|e| format!("write C: {e}"))?;
      f.write_all(c_code.as_bytes())
        .map_err(|e| format!("write C: {e}"))?;
    }
    let output = Command::new("clang")
      .args([
        "-shared",
        "-fPIC",
        "-O2",
        "-lm",
        "-o",
        dylib_path.to_str().unwrap(),
        c_path.to_str().unwrap(),
      ])
      .output()
      .map_err(|e| format!("clang exec: {e}"))?;
    if !output.status.success() {
      return Err(format!(
        "clang:\n{}",
        String::from_utf8_lossy(&output.stderr)
      ));
    }
    Ok(dylib_path)
  }

  fn load_audio_fn(
    dylib_path: &Path,
    symbol_name: &str,
  ) -> Result<(libloading::Library, AudioFn), String> {
    let lib = unsafe { libloading::Library::new(dylib_path) }
      .map_err(|e| format!("load dylib: {e}"))?;
    let raw_fn = unsafe {
      let sym: libloading::Symbol<AudioFn> = lib
        .get(symbol_name.as_bytes())
        .map_err(|e| format!("symbol `{symbol_name}`: {e}"))?;
      *sym
    };
    Ok((lib, raw_fn))
  }

  pub(super) fn start_audio_thread_c(
    entry_name: &str,
    c_source: &str,
    audio_state: &Mutex<Option<AudioState>>,
  ) -> Result<(), String> {
    let tmp_dir = std::env::temp_dir().join("easl_audio");
    std::fs::create_dir_all(&tmp_dir)
      .map_err(|e| format!("create tmp dir: {e}"))?;
    // The driver always calls through the generated fixed-signature
    // wrapper (see `append_c_audio_wrappers`), which stores the ambient
    // audio info and forwards to the 0/1-arg entry.
    let c_symbol =
      format!("{}_easl_audio_wrapper", easl_fn_name_to_c(entry_name));
    let c_with_decls = inject_forward_decls(c_source);

    let mut state_lock = audio_state.lock().unwrap();

    if let Some(existing) = state_lock.as_ref() {
      // Hot-swap the function pointer in the already-running stream.
      let Some(c_state) = &existing.c else {
        eprintln!(
          "Note: `start-audio` called with the C backend, but the audio \
           thread was previously started via the VM backend. Ignoring."
        );
        return Ok(());
      };
      let generation = c_state._counter.load(Ordering::Relaxed);
      let dylib_path =
        compile_c_to_dylib(&c_with_decls, &tmp_dir, generation + 1)?;
      let (lib, new_fn) = load_audio_fn(&dylib_path, &c_symbol)?;
      c_state._fn_ptr.store(new_fn as *mut (), Ordering::Release);
      c_state._counter.store(generation + 1, Ordering::Relaxed);
      // Leak the old library — code from it may be executing on the audio
      // thread; the stream's lifetime is the lifetime of the process.
      Box::leak(Box::new(lib));
      return Ok(());
    }

    let dylib_path = compile_c_to_dylib(&c_with_decls, &tmp_dir, 0)?;
    let (lib, raw_fn) = load_audio_fn(&dylib_path, &c_symbol)?;

    let fn_ptr: Arc<AtomicPtr<()>> =
      Arc::new(AtomicPtr::new(raw_fn as *mut ()));
    let cb_fn_ptr = fn_ptr.clone();
    let sample_fn = move |t: f32, rate: f32| {
      let fp = cb_fn_ptr.load(Ordering::Acquire);
      let func: AudioFn = unsafe { std::mem::transmute(fp) };
      unsafe { func(t, rate) }
    };
    let stream = build_audio_stream(sample_fn)?;
    let counter = Arc::new(AtomicU64::new(0));
    *state_lock = Some(AudioState {
      stream,
      vm: None,
      c: Some(CAudioState {
        _lib: lib,
        _counter: counter,
        _fn_ptr: fn_ptr,
      }),
    });
    Ok(())
  }
}

#[cfg(test)]
mod audio_input_frames_tests {
  use super::{AudioInputFrames, BACKLOG_WINDOW_FRAMES, CapturedInput};

  /// The capture ring keeps whole frames: past its capacity it drops the
  /// oldest frames, and a batch wanting more frames than it holds gets the
  /// rest as silence.
  #[test]
  fn frames_stay_whole() {
    let mut input = AudioInputFrames {
      channels: 2,
      samples: Default::default(),
    };
    input.push_frames([1., -1., 2., -2., 3., -3.], 2);
    assert_eq!(input.samples, [2., -2., 3., -3.]);
    let mut buffer = vec![9.];
    input.take_frames(&mut buffer, 3);
    assert_eq!(buffer, [2., -2., 3., -3., 0., 0.]);
    assert!(input.samples.is_empty());
  }

  /// A replaced input stream's frames (one still delivering after a reload
  /// or a device switch) never reach the capture.
  #[test]
  fn replaced_streams_are_ignored() {
    let mut input = CapturedInput::default();
    let first = input.restart(1, 48_000.);
    input.push_frames(first, [1.], 16);
    let second = input.restart(1, 48_000.);
    input.push_frames(first, [2.], 16);
    input.push_frames(second, [3.], 16);
    assert_eq!(input.frames.samples, [3.]);
  }

  /// A block of mono input frames numbered `start`, `start + 1`, ….
  fn block(start: usize, frames: usize) -> impl Iterator<Item = f32> {
    (start..start + frames).map(|frame| frame as f32)
  }

  /// Input left over after every batch of a window is dropped at the
  /// window's end, so the batch after it gets the newest input: here a
  /// startup backlog of three blocks, with one block arriving per batch.
  #[test]
  fn backlog_is_trimmed() {
    let mut input = CapturedInput::default();
    let stream = input.restart(1, 48_000.);
    let frames = 512;
    input.push_frames(stream, block(0, 3 * frames), usize::MAX);
    let mut buffer = vec![];
    let batches_per_window = BACKLOG_WINDOW_FRAMES / frames;
    for batch in 0..2 * batches_per_window {
      let start = (3 + batch) * frames;
      input.push_frames(stream, block(start, frames), usize::MAX);
      input.take_frames(&mut buffer, frames, 48_000.);
      let backlog = input.frames.samples.len();
      if batch + 1 < batches_per_window {
        assert_eq!(backlog, 3 * frames, "batch {batch}");
      } else {
        assert_eq!(backlog, 0, "batch {batch}");
        assert_eq!(buffer[0], start as f32, "batch {batch}");
      }
    }
  }

  /// Input arriving faster than the output takes it (a device running
  /// fast) stays within two windows' worth of surplus instead of growing.
  #[test]
  fn fast_input_stays_bounded() {
    let mut input = CapturedInput::default();
    let stream = input.restart(1, 48_000.);
    let (arriving, taken) = (600, 512);
    let mut buffer = vec![];
    for batch in 0..1000 {
      input.push_frames(stream, block(batch * arriving, arriving), usize::MAX);
      input.take_frames(&mut buffer, taken, 48_000.);
      assert!(
        input.frames.samples.len()
          <= 2 * (BACKLOG_WINDOW_FRAMES / taken) * (arriving - taken),
        "batch {batch}: {} frames buffered",
        input.frames.samples.len()
      );
    }
  }

  /// Input at another rate than the program's comes out at the program's:
  /// a 44.1 kHz input sine (with a few frames buffered ahead, as a live
  /// stream has), arriving 441 frames per 480-frame batch of a 48 kHz
  /// program, comes out as the same sine at 48 kHz across batches, with no
  /// backlog building up.
  #[test]
  fn input_is_resampled_to_the_program_rate() {
    let mut input = CapturedInput::default();
    let stream = input.restart(1, 44_100.);
    let sine = |frame: usize, rate: f32| {
      (std::f32::consts::TAU * 440. * frame as f32 / rate).sin()
    };
    let ahead = 4;
    input.push_frames(stream, (0..ahead).map(|f| sine(f, 44_100.)), usize::MAX);
    let mut buffer = vec![];
    let batches_per_window = BACKLOG_WINDOW_FRAMES / 480;
    for batch in 0..200 {
      let arriving = ahead + batch * 441..ahead + (batch + 1) * 441;
      input.push_frames(
        stream,
        arriving.map(|frame| sine(frame, 44_100.)),
        usize::MAX,
      );
      input.take_frames(&mut buffer, 480, 48_000.);
      assert_eq!(buffer.len(), 480);
      if batch < batches_per_window {
        for (i, &sample) in buffer.iter().enumerate() {
          let frame = batch * 480 + i;
          let expected = sine(frame, 48_000.);
          assert!(
            frame < 2 || (sample - expected).abs() < 0.002,
            "batch {batch}, frame {i}: {sample} vs {expected}"
          );
        }
      }
      assert!(input.frames.samples.len() <= 441 + ahead, "batch {batch}");
    }
  }
}

#[cfg(test)]
mod stream_config_tests {
  use cpal::{
    BufferSize, SampleFormat, SampleRate, SupportedBufferSize,
    SupportedStreamConfig, SupportedStreamConfigRange,
  };

  use super::{config_at_rate, stream_config};
  use crate::interpreter::AudioStreamSettings;

  fn device(buffer_size: SupportedBufferSize) -> SupportedStreamConfig {
    SupportedStreamConfig::new(
      2,
      SampleRate(48_000),
      buffer_size,
      SampleFormat::F32,
    )
  }

  fn batch(frames: Option<u32>) -> AudioStreamSettings {
    AudioStreamSettings {
      batch_frames: frames,
      sample_rate: None,
    }
  }

  /// A stream asks for the batch size the program set, or 512 frames,
  /// clamped to the device's range; on a device that doesn't report its
  /// range, it takes the device's default.
  #[test]
  fn batch_sizes_are_clamped() {
    let ranged = device(SupportedBufferSize::Range { min: 15, max: 4096 });
    let opened = |supported, frames| {
      stream_config(supported, batch(frames), "output").buffer_size
    };
    assert_eq!(opened(&ranged, None), BufferSize::Fixed(512));
    let large = device(SupportedBufferSize::Range {
      min: 1024,
      max: 4096,
    });
    assert_eq!(opened(&large, None), BufferSize::Fixed(1024));
    assert_eq!(opened(&ranged, Some(64)), BufferSize::Fixed(64));
    assert_eq!(opened(&ranged, Some(1)), BufferSize::Fixed(15));
    assert_eq!(opened(&ranged, Some(0)), BufferSize::Fixed(15));
    assert_eq!(opened(&ranged, Some(10_000)), BufferSize::Fixed(4096));
    let unknown = device(SupportedBufferSize::Unknown);
    assert_eq!(opened(&unknown, Some(64)), BufferSize::Default);
    assert_eq!(opened(&unknown, None), BufferSize::Default);
    let config = stream_config(&ranged, batch(Some(64)), "output");
    assert_eq!((config.channels, config.sample_rate.0), (2, 48_000));
  }

  /// A device is opened at the program's rate in its preferred format and
  /// channel count when one of its configs supports it.
  #[test]
  fn configs_at_a_rate() {
    let preferred = device(SupportedBufferSize::Unknown);
    let range = |channels, format, min, max| {
      SupportedStreamConfigRange::new(
        channels,
        SampleRate(min),
        SampleRate(max),
        SupportedBufferSize::Unknown,
        format,
      )
    };
    let ranges = [
      range(1, SampleFormat::F32, 8_000, 192_000),
      range(2, SampleFormat::I16, 8_000, 192_000),
      range(2, SampleFormat::F32, 44_100, 44_100),
      range(2, SampleFormat::F32, 88_200, 96_000),
    ];
    let at = |rate| {
      config_at_rate(ranges.iter().cloned(), &preferred, rate)
        .map(|config| (config.sample_rate().0, config.channels()))
    };
    assert_eq!(at(48_000), Some((48_000, 2)));
    assert_eq!(at(44_100), Some((44_100, 2)));
    assert_eq!(at(96_000), Some((96_000, 2)));
    assert_eq!(at(22_050), None);
  }
}
