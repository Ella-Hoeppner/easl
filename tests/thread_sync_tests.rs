//! Cross-thread shared-variable semantics tests.
//!
//! Each test runs `data/thread_sync/<name>.easl` under a scripted schedule
//! that single-steps the main thread's frame loop and the audio thread's
//! batch loop deterministically on one thread — `Frame` runs one frame
//! through the production `FrameDriver` path (including its boundary
//! adopt/publish), `AudioBatch(n)` runs `n` samples through the production
//! `VmAudioDriver::run_batch` (including its boundary adopt/publish). The
//! sharing semantics are boundary-batched, so iteration-granularity
//! scheduling is a complete model of every possible real-thread
//! interleaving.
//!
//! The ordered trace of publishes, adopts, prints, and audio samples is
//! golden-matched against `data/thread_sync/<name>.txt`, and every test
//! runs on both main-thread runtimes (tree-walking and bytecode VM) against
//! the same golden. The goldens pin *exactly* when cross-thread syncs
//! happen: a spurious publish/adopt is a silent performance bug, a missing
//! one is a correctness bug, and the bootstrap publish-all at `start-audio`
//! enumerates precisely which variables the static analysis classified as
//! shared.

mod common;

use std::sync::Arc;

use easl::audio::{AudioInputFrames, AudioRestart, AudioSource, VmAudioDriver};
use easl::compiler::core::load_easl_program_from_file;
use easl::compiler::program::CompilerTarget;
use easl::external::{ExternalVarError, ExternalVars};
use easl::interpreter::{
  AudioStreamSettings, BufferUpload, CaptureIO, CpuRuntime, DrawGeometry,
  EvalError, EvalException, FrameDriver, GpuBindingInfo, GpuEntryInfo,
  IOManager, MidiNoteState, MidiState, Primitive, StdoutIO, TEST_UNIX_INSTANT,
  Value, WindowEvent, run_program_entry_with_io_runtime_and_external_from_path,
};
use easl::render_settings::RenderSettings;
use easl::vm::bytecode::UnixInstant;
use std::fs;
use std::path::Path;

/// One step of the scripted cross-thread schedule.
#[derive(Clone)]
enum Step {
  /// Run one main-thread frame (through the production frame-driver path).
  Frame,
  /// Run one audio callback batch of the given sample count (through the
  /// production `VmAudioDriver::run_batch`).
  AudioBatch(usize),
  /// Overwrite a whole `@external` var through the embedder handle (f32
  /// words). External steps appearing before the first `Frame`/`AudioBatch`
  /// run *before* the program starts — the embedder-seeds-then-runs
  /// pattern.
  ExternalWrite(&'static str, &'static [f32]),
  /// Overwrite one element of an `@external` array var (read-modify-write
  /// on the whole variable, per the API contract).
  ExternalWriteIndex(&'static str, u32, f32),
  /// Read an `@external` var through the handle, tracing its value —
  /// adopts the newest published snapshot first.
  ExternalRead(&'static str),
  /// Overwrite a whole `@external` var with a `Value`, through the handle's
  /// `Value` methods (the only way to reach a var with no flat layout).
  ExternalWriteValue(&'static str, fn() -> Value),
  /// Overwrite one element of an `@external` array var with a `Value`.
  ExternalWriteIndexValue(&'static str, u32, fn() -> Value),
  /// Read an `@external` var as a `Value`, tracing it.
  ExternalReadValue(&'static str),
}
use Step::{
  AudioBatch, ExternalRead, ExternalReadValue, ExternalWrite,
  ExternalWriteIndex, ExternalWriteIndexValue, ExternalWriteValue, Frame,
};

impl Step {
  fn is_external(&self) -> bool {
    matches!(
      self,
      ExternalWrite(..)
        | ExternalWriteIndex(..)
        | ExternalRead(..)
        | ExternalWriteValue(..)
        | ExternalWriteIndexValue(..)
        | ExternalReadValue(..)
    )
  }
}

fn format_f32_words(words: &[u32]) -> String {
  words
    .iter()
    .map(|w| f32::from_bits(*w).to_string())
    .collect::<Vec<_>>()
    .join(" ")
}

/// A `Value` as trace text: deterministic (struct fields sorted by name),
/// with Strings quoted.
fn format_value(value: &Value) -> String {
  match value {
    Value::Prim(Primitive::F32(x)) => x.to_string(),
    Value::Prim(Primitive::U32(x)) => format!("{x}u"),
    Value::Prim(Primitive::I32(x)) => format!("{x}i"),
    Value::Prim(Primitive::Bool(x)) => x.to_string(),
    Value::String(s) => format!("{s:?}"),
    Value::Array(items) => format!(
      "[{}]",
      items.iter().map(format_value).collect::<Vec<_>>().join(" ")
    ),
    Value::Struct(fields) => {
      let mut fields: Vec<_> = fields.iter().collect();
      fields.sort_by(|a, b| a.0.cmp(b.0));
      format!(
        "{{{}}}",
        fields
          .into_iter()
          .map(|(name, value)| format!("{name}: {}", format_value(value)))
          .collect::<Vec<_>>()
          .join(" ")
      )
    }
    other => format!("{other:?}"),
  }
}

/// Executes one external step against the handle, returning its trace line.
fn run_external_step(handle: &ExternalVars, step: &Step) -> String {
  match step {
    ExternalWrite(name, values) => {
      let words: Vec<u32> = values.iter().map(|v| v.to_bits()).collect();
      handle
        .write_external_var_raw(name, &words)
        .unwrap_or_else(|e| panic!("external write of `{name}` failed: {e}"));
      format!("external-write: {name} = {}", format_f32_words(&words))
    }
    ExternalWriteIndex(name, index, value) => {
      handle
        .write_external_var_index_raw(name, *index, &[value.to_bits()])
        .unwrap_or_else(|e| panic!("external write of `{name}` failed: {e}"));
      format!("external-write: {name}[{index}] = {value}")
    }
    ExternalRead(name) => {
      let words = handle
        .read_external_var_raw(name)
        .unwrap_or_else(|e| panic!("external read of `{name}` failed: {e}"));
      format!("external-read: {name} = {}", format_f32_words(&words))
    }
    ExternalWriteValue(name, value) => {
      let value = value();
      handle
        .write_external_var(name, &value)
        .unwrap_or_else(|e| panic!("external write of `{name}` failed: {e}"));
      format!("external-write: {name} = {}", format_value(&value))
    }
    ExternalWriteIndexValue(name, index, value) => {
      let value = value();
      handle
        .write_external_var_index(name, *index, &value)
        .unwrap_or_else(|e| panic!("external write of `{name}` failed: {e}"));
      format!("external-write: {name}[{index}] = {}", format_value(&value))
    }
    ExternalReadValue(name) => {
      let value = handle
        .read_external_var(name)
        .unwrap_or_else(|e| panic!("external read of `{name}` failed: {e}"));
      format!("external-read: {name} = {}", format_value(&value))
    }
    _ => unreachable!(),
  }
}

/// A sample rate that makes `t = sample_index / rate` exactly representable
/// (increments of 1/8), keeping sample goldens free of float noise.
const TEST_SAMPLE_RATE: f32 = 8.0;

/// Test IO manager: no real window, no real audio stream, but a real
/// (headless) GPU — dispatches execute genuinely through the shared
/// `GpuCore` frame paths, exactly like `CaptureIO`, so the GPU↔thread sync
/// interplay is exercised for real. `spawn-window` walks the scripted
/// schedule; `start-audio` stashes a `VmAudioDriver` instead of opening a
/// cpal stream, and `AudioBatch` steps drive it.
struct ThreadSyncIO {
  schedule: Vec<Step>,
  trace: Vec<String>,
  /// When set, both the main thread's per-frame MIDI refresh and the
  /// stashed audio driver report this state instead of silence.
  spoofed_midi: Option<MidiState>,
  /// When set, the stashed audio driver reads its input frames from this
  /// instead of a real capture device — the deterministic input for
  /// `audio-input` tests.
  spoofed_audio_input: Option<AudioInputFrames>,
  /// Delegate for all GPU machinery (headless GpuCore, buffer readback,
  /// queued frame events). Its windowing loop is never used.
  inner: StdoutIO,
  audio: Option<VmAudioDriver>,
  /// The audio program as compiled, to restart it after its audio code
  /// stops with a runtime error.
  audio_restart: Option<AudioRestart>,
  /// Shared-variable names of the audio artifact, index-aligned with the
  /// `u16` indices the batch-boundary trace hooks report.
  audio_shared_names: Vec<Arc<str>>,
  /// The embedder handle, present when the schedule has external steps.
  external: Option<Arc<ExternalVars>>,
  frame_index: usize,
  audio_batch_index: usize,
}

impl ThreadSyncIO {
  fn new(
    schedule: Vec<Step>,
    external: Option<Arc<ExternalVars>>,
    initial_trace: Vec<String>,
  ) -> Self {
    Self {
      schedule,
      trace: initial_trace,
      spoofed_midi: None,
      spoofed_audio_input: None,
      inner: StdoutIO::new(),
      audio: None,
      audio_restart: None,
      audio_shared_names: Vec::new(),
      external,
      frame_index: 0,
      audio_batch_index: 0,
    }
  }

  /// Points `driver` at the test's spoofed inputs and captured MIDI
  /// output.
  fn configure_audio_driver(&self, driver: &mut VmAudioDriver) {
    driver.midi_override =
      Some(Arc::new(self.spoofed_midi.clone().unwrap_or_default()));
    driver.audio_input_override = self.spoofed_audio_input.clone();
    driver.midi_out_capture = Some(vec![]);
    driver.unix_clock = || Some(TEST_UNIX_INSTANT);
  }

  fn run_audio_batch(&mut self, frames: usize) {
    self
      .trace
      .push(format!("audio-batch {} x{frames}", self.audio_batch_index));
    self.audio_batch_index += 1;
    let Some(driver) = self.audio.as_mut() else {
      self.trace.push("(audio not started)".to_string());
      return;
    };
    // The hooks can't both borrow the trace while `run_batch` holds the
    // driver, so collect indices and append afterward — faithful to the
    // true order, since a batch is adopt-all, then samples, then
    // publish-all.
    let mut samples = Vec::with_capacity(frames);
    let mut adopted = Vec::new();
    let mut published = Vec::new();
    driver.run_batch(
      frames,
      TEST_SAMPLE_RATE,
      |sample| samples.push(sample),
      |index| adopted.push(index),
      |index| published.push(index),
    );
    for index in adopted {
      self.trace.push(format!(
        "audio-adopt: {}",
        self.audio_shared_names[index as usize]
      ));
    }
    self.trace.push(format!(
      "samples: {}",
      samples
        .iter()
        .map(|s| s.to_string())
        .collect::<Vec<_>>()
        .join(" ")
    ));
    for index in published {
      self.trace.push(format!(
        "audio-publish: {}",
        self.audio_shared_names[index as usize]
      ));
    }
    // The driver sends its batch's MIDI after publishing.
    for message in driver.midi_out_capture.as_mut().unwrap().drain(..) {
      self.trace.push(format!(
        "audio-midi-out: {}",
        format_midi(message.as_bytes())
      ));
    }
    // The error's first line, without its location's file path.
    if let Some(error) = driver.take_reported_error() {
      let message = error.lines().next().unwrap_or_default().to_string();
      self.trace.push(format!("audio-error: {message}"));
    }
  }
}

/// MIDI bytes as trace text: hex, status first.
fn format_midi(bytes: &[u8]) -> String {
  bytes
    .iter()
    .map(|byte| format!("{byte:02x}"))
    .collect::<Vec<_>>()
    .join(" ")
}

impl IOManager for ThreadSyncIO {
  fn println(&mut self, s: &str) {
    self.trace.push(format!("print: {s}"));
  }

  fn unix_time(&mut self) -> Option<UnixInstant> {
    Some(TEST_UNIX_INSTANT)
  }

  fn send_midi(&mut self, bytes: &[u8]) {
    self.trace.push(format!("midi-out: {}", format_midi(bytes)));
  }

  /// The batches run between frames here, so resetting now is resetting
  /// at the next batch.
  fn reset_audio_time(&mut self) {
    self.trace.push("reset-audio-time".to_string());
    if let Some(driver) = &mut self.audio {
      driver.reset_time();
    }
  }

  fn sample_rate(&self) -> f32 {
    TEST_SAMPLE_RATE
  }

  fn midi_state(&self) -> MidiState {
    self.spoofed_midi.clone().unwrap_or_default()
  }

  fn record_draw(
    &mut self,
    vert: u16,
    frag: u16,
    vert_name: &str,
    frag_name: &str,
    geometry: DrawGeometry,
    pre_upload: Vec<((u8, u8), BufferUpload)>,
    settings: RenderSettings,
    render_target: Option<(u8, u8)>,
  ) -> Result<(), EvalError> {
    self.trace.push(geometry.log_line(vert_name, frag_name));
    self.inner.record_draw(
      vert,
      frag,
      vert_name,
      frag_name,
      geometry,
      pre_upload,
      settings,
      render_target,
    )
  }

  fn record_clear(
    &mut self,
    render_target: Option<(u8, u8)>,
    pre_upload: Vec<((u8, u8), BufferUpload)>,
    color: Option<[f32; 4]>,
    depth: Option<f32>,
  ) -> Result<(), EvalError> {
    self
      .inner
      .record_clear(render_target, pre_upload, color, depth)
  }

  fn record_compute(
    &mut self,
    entry: u16,
    entry_name: &str,
    workgroup_count: (u32, u32, u32),
    pre_upload: Vec<((u8, u8), BufferUpload)>,
  ) -> Result<(), EvalError> {
    self.trace.push(format!(
      "dispatch-compute-shader {entry_name} {workgroup_count:?}"
    ));
    self
      .inner
      .record_compute(entry, entry_name, workgroup_count, pre_upload)
  }

  fn take_frame_draw_calls(&mut self) -> Vec<WindowEvent> {
    self.inner.take_frame_draw_calls()
  }

  fn record_close_window(&mut self) {
    self.trace.push("close-window".to_string());
    self.inner.record_close_window();
  }

  fn sync_gpu_to_cpu(
    &mut self,
    group: u8,
    binding: u8,
    size: u64,
  ) -> Option<Vec<u8>> {
    self.inner.sync_gpu_to_cpu(group, binding, size)
  }

  fn get_gpu(
    &self,
  ) -> Option<std::sync::Arc<std::sync::RwLock<easl::window::GpuCore>>> {
    self.inner.get_gpu()
  }

  fn set_gpu(
    &mut self,
    gpu: std::sync::Arc<std::sync::RwLock<easl::window::GpuCore>>,
  ) {
    self.inner.set_gpu(gpu)
  }

  fn ensure_gpu_ready(
    &mut self,
    wgsl: &str,
    binding_infos: &[GpuBindingInfo],
    gpu_entries: &[GpuEntryInfo],
  ) {
    self
      .inner
      .ensure_gpu_ready(wgsl, binding_infos, gpu_entries)
  }

  fn get_buffer_byte_size(&self, group: u8, binding: u8) -> Option<u64> {
    self.inner.get_buffer_byte_size(group, binding)
  }

  fn flush_queued_compute(&mut self) {
    self.inner.flush_queued_compute();
  }

  fn record_gpu_to_cpu_sync(&mut self, name: &Arc<str>) {
    self.trace.push(format!("readback: {name}"));
  }

  fn record_cpu_to_gpu_sync(&mut self, name: &Arc<str>) {
    self.trace.push(format!("upload: {name}"));
  }

  fn record_shared_publish(&mut self, name: &Arc<str>) {
    self.trace.push(format!("main-publish: {name}"));
  }

  fn record_shared_adopt(&mut self, name: &Arc<str>) {
    self.trace.push(format!("main-adopt: {name}"));
  }

  fn window_size(&self) -> (u32, u32) {
    (800, 600)
  }

  fn window_frame_index(&self) -> u32 {
    self.frame_index as u32
  }

  /// One second per frame, so a trace shows which frame's time a reader
  /// saw.
  fn window_time(&self) -> f32 {
    self.frame_index as f32
  }

  fn run_spawn_window_driver<D: FrameDriver<IO = Self>>(
    driver: &mut D,
  ) -> Result<bool, EvalError> {
    driver.io_mut().trace.push("spawn-window".to_string());
    let schedule = driver.io_mut().schedule.clone();
    let mut frame_index = 0;
    for step in schedule {
      match step {
        Step::Frame => {
          driver.io_mut().frame_index = frame_index;
          driver.io_mut().trace.push(format!("frame {frame_index}"));
          frame_index += 1;
          let frame_result = driver.run_frame();
          // Execute the frame's remaining queued GPU events and end it
          // through the same shared frame path the real winit loop and
          // `CaptureIO` use.
          let events = driver.io_mut().take_frame_draw_calls();
          if let Some(gpu) = driver.io_mut().get_gpu() {
            gpu.write().unwrap().render_frame(&events);
          }
          match frame_result {
            Ok(()) => {}
            Err(EvalException::CloseWindow) => break,
            Err(e) => return Err(e.into()),
          }
        }
        Step::AudioBatch(frames) => {
          driver.io_mut().run_audio_batch(frames);
        }
        external_step => {
          let io = driver.io_mut();
          let handle = io
            .external
            .as_ref()
            .expect("schedule has external steps but no handle");
          let line = run_external_step(handle, &external_step);
          io.trace.push(line);
        }
      }
    }
    Ok(false)
  }

  fn start_audio(
    &mut self,
    entry_name: &str,
    source: Option<AudioSource>,
    _settings: AudioStreamSettings,
  ) -> Result<(), EvalError> {
    match source {
      Some(AudioSource::Bytecode {
        program,
        function_names,
        shared_table,
      }) => {
        self.trace.push(format!("start-audio: {entry_name}"));
        self.audio_shared_names = program
          .code()
          .shared_vars()
          .iter()
          .map(|info| info.name.clone())
          .collect();
        self.audio_restart = Some(AudioRestart::new(
          &program,
          &function_names,
          shared_table.clone(),
        ));
        let mut driver = VmAudioDriver::new(
          entry_name,
          program,
          &function_names,
          shared_table,
        )
        .expect("failed to build audio driver");
        self.configure_audio_driver(&mut driver);
        self.audio = Some(driver);
      }
      Some(AudioSource::C(_)) => {
        panic!("thread-sync harness only supports the VM audio backend")
      }
      // A repeated start-audio call after the source was consumed restarts
      // audio code that stopped with a runtime error, as in production;
      // otherwise it's the production no-op, not traced (it happens every
      // frame).
      None => {
        if let Some(previous) = self.audio.as_mut()
          && previous.take_stop()
        {
          let mut driver = self
            .audio_restart
            .as_ref()
            .unwrap()
            .driver(entry_name)
            .expect("failed to restart audio driver");
          self.configure_audio_driver(&mut driver);
          driver.follow(self.audio.as_mut().unwrap());
          self.trace.push(format!("restart-audio: {entry_name}"));
          self.audio = Some(driver);
        }
      }
    }
    Ok(())
  }
}

fn run_thread_sync_test(name: &str, schedule: Vec<Step>) {
  run_thread_sync_test_inner(name, schedule, None, None)
}

fn run_thread_sync_test_with_midi(
  name: &str,
  schedule: Vec<Step>,
  spoofed_midi: Option<MidiState>,
) {
  run_thread_sync_test_inner(name, schedule, spoofed_midi, None)
}

/// Runs a test whose audio input has `channels` channels, its frames
/// `samples` (interleaved).
fn run_thread_sync_test_with_audio_input(
  name: &str,
  schedule: Vec<Step>,
  channels: usize,
  samples: &[f32],
) {
  let input = AudioInputFrames {
    channels,
    samples: samples.iter().copied().collect(),
  };
  run_thread_sync_test_inner(name, schedule, None, Some(input))
}

fn run_thread_sync_test_inner(
  name: &str,
  schedule: Vec<Step>,
  spoofed_midi: Option<MidiState>,
  spoofed_audio_input: Option<AudioInputFrames>,
) {
  let expected = fs::read_to_string(format!("./data/thread_sync/{name}.txt"))
    .unwrap_or_else(|_| panic!("Unable to read data/thread_sync/{name}.txt"));

  let source_path_str = format!("./data/thread_sync/{name}.easl");
  let source_path = Path::new(&source_path_str);

  let Ok(Ok((document, program_result))) =
    load_easl_program_from_file(source_path)
  else {
    panic!("{name}: failed to load program");
  };
  let mut program = match program_result {
    Ok(program) => program,
    Err(errors) => panic!("{}", errors.describe(&document)),
  };
  let errors = program.validate_raw_program(CompilerTarget::WGSL);
  assert!(errors.is_empty(), "{name}: compile errors: {errors:#?}");
  common::assert_valid_wgsl(&program);

  // External steps before the first Frame/AudioBatch are the embedder's
  // seed-then-run pattern: they execute against the handle before the
  // program starts.
  let boundary = schedule
    .iter()
    .position(|step| !step.is_external())
    .unwrap_or(schedule.len());
  let (pre_run_steps, loop_steps) = schedule.split_at(boundary);
  let has_external_steps = schedule.iter().any(|step| step.is_external());

  // Both main-thread runtimes must produce the identical trace: the frame
  // and batch boundaries are the semantics, not a runtime detail.
  for (runtime, label) in [
    (CpuRuntime::TreeWalking, "tree-walking"),
    (CpuRuntime::BytecodeVm, "bytecode VM"),
  ] {
    // A fresh handle per run — the table carries per-run version state.
    let external = has_external_steps.then(|| ExternalVars::new(&program));
    let initial_trace: Vec<String> = pre_run_steps
      .iter()
      .map(|step| run_external_step(external.as_ref().unwrap(), step))
      .collect();
    let (io, _) = run_program_entry_with_io_runtime_and_external_from_path(
      program.clone(),
      None,
      {
        let mut io = ThreadSyncIO::new(
          loop_steps.to_vec(),
          external.clone(),
          initial_trace,
        );
        io.spoofed_midi = spoofed_midi.clone();
        io.spoofed_audio_input = spoofed_audio_input.clone();
        io
      },
      source_path,
      runtime,
      external,
    )
    .unwrap_or_else(|e| panic!("{name}: evaluation error ({label}): {e:#?}"));
    // Lifted audio-closure scope globals (`<scope>_audio_data_<capture>`)
    // and audio entry clones (`<closure>_audio`) carry gensym'd closure
    // names whose numbering isn't stable across runs — normalize the
    // gensym'd prefix, keeping the (meaningful) capture name.
    let normalize = |line: String| -> String {
      let line = if let Some(index) = line.find("_scope_audio_data_") {
        let field = &line[index + "_scope_audio_data_".len()..];
        let prefix_start =
          line[..index].rfind(' ').map(|space| space + 1).unwrap_or(0);
        format!("{}<audio-scope>_{}", &line[..prefix_start], field)
      } else {
        line
      };
      if let Some(entry) = line.strip_prefix("start-audio: ")
        && entry.ends_with("_audio")
      {
        "start-audio: <audio-closure>".to_string()
      } else if let Some(entry) = line.strip_prefix("restart-audio: ")
        && entry.ends_with("_audio")
      {
        "restart-audio: <audio-closure>".to_string()
      } else {
        line
      }
    };
    let trace: String = io
      .trace
      .into_iter()
      .map(|line| format!("{}\n", normalize(line)))
      .collect();
    assert_eq!(trace, expected, "{name}: trace mismatch ({label})");
  }
}

/// Real concurrency, unlike the scripted tests: the program's frames and an
/// embedder thread write the same shared variable at the same time, then
/// both must agree on its final value (`concurrent_external_writes.easl`).
/// This exercises the whole publish/adopt cycle across real threads. It
/// rarely hits the nanosecond-wide race in `SharedVarSlot::publish` itself
/// (the unit tests in `thread_sync.rs` pin that), but it would catch a
/// protocol mistake that leaves participants disagreeing.
#[test]
fn concurrent_external_writes() {
  const RUNS: usize = 10;
  const EMBEDDER_WRITES: u32 = 50_000;
  let source_path =
    Path::new("./data/thread_sync/concurrent_external_writes.easl");
  let Ok(Ok((_, Ok(mut program)))) = load_easl_program_from_file(source_path)
  else {
    panic!("failed to load program")
  };
  let errors = program.validate_raw_program(CompilerTarget::WGSL);
  assert!(errors.is_empty(), "compile errors: {errors:#?}");
  common::assert_valid_wgsl(&program);
  for run in 0..RUNS {
    for runtime in [CpuRuntime::TreeWalking, CpuRuntime::BytecodeVm] {
      let external = ExternalVars::new(&program);
      let embedder = {
        let external = Arc::clone(&external);
        std::thread::spawn(move || {
          for value in 1..=EMBEDDER_WRITES {
            external.write_external_var_raw("shared", &[value]).unwrap();
          }
          external
            .write_external_var_raw("embedder-done", &[1])
            .unwrap();
        })
      };
      let (io, _) = run_program_entry_with_io_runtime_and_external_from_path(
        program.clone(),
        None,
        CaptureIO::new(),
        source_path,
        runtime,
        Some(Arc::clone(&external)),
      )
      .unwrap_or_else(|e| panic!("evaluation error ({runtime:?}): {e:#?}"));
      embedder.join().unwrap();
      let [main_value] = io.prints.as_slice() else {
        panic!("expected one print, got {:?}", io.prints)
      };
      let embedder_value = external.read_external_var_raw("shared").unwrap()[0];
      assert_eq!(
        *main_value,
        format!("{embedder_value}u"),
        "run {run} ({runtime:?}): the program and the embedder disagree \
         about `shared`"
      );
      // the last writer's value: the embedder's last write, or one of the
      // program's
      assert!(
        embedder_value == EMBEDDER_WRITES || embedder_value >= 1_000_000,
        "run {run} ({runtime:?}): unexpected final value {embedder_value}"
      );
    }
  }
}

/// An embedder storing to one element of an `@external` array of atomics
/// while the program's frames count themselves in another, on real
/// threads: both sides see each other's writes, and the embedder's element
/// writes never clobber the program's.
#[test]
fn concurrent_external_atomics() {
  const EMBEDDER_WRITES: u32 = 50_000;
  let source_path =
    Path::new("./data/thread_sync/concurrent_external_atomics.easl");
  let Ok(Ok((_, Ok(mut program)))) = load_easl_program_from_file(source_path)
  else {
    panic!("failed to load program")
  };
  let errors = program.validate_raw_program(CompilerTarget::WGSL);
  assert!(errors.is_empty(), "compile errors: {errors:#?}");
  common::assert_valid_wgsl(&program);
  for runtime in [CpuRuntime::TreeWalking, CpuRuntime::BytecodeVm] {
    let external = ExternalVars::new(&program);
    let embedder = {
      let external = Arc::clone(&external);
      std::thread::spawn(move || {
        for value in 1..=EMBEDDER_WRITES {
          external
            .write_external_var_index_raw("hits", 1, &[value])
            .unwrap();
        }
        external
          .write_external_var_raw("embedder-done", &[1])
          .unwrap();
      })
    };
    let (io, _) = run_program_entry_with_io_runtime_and_external_from_path(
      program.clone(),
      None,
      CaptureIO::new(),
      source_path,
      runtime,
      Some(Arc::clone(&external)),
    )
    .unwrap_or_else(|e| panic!("evaluation error ({runtime:?}): {e:#?}"));
    embedder.join().unwrap();
    let [frames, count, last_write] = io.prints.as_slice() else {
      panic!("expected three prints, got {:?}", io.prints)
    };
    assert_eq!(count, frames, "{runtime:?}: lost a frame's increment");
    assert_eq!(*last_write, format!("{EMBEDDER_WRITES}u"), "{runtime:?}");
    let frames: u32 = frames.trim_end_matches('u').parse().unwrap();
    assert_eq!(
      external.read_external_var_raw("hits").unwrap(),
      vec![frames, EMBEDDER_WRITES],
      "{runtime:?}"
    );
  }
}

macro_rules! thread_sync_test {
  ($name:ident, $schedule:expr) => {
    #[test]
    fn $name() {
      run_thread_sync_test(stringify!($name), $schedule.to_vec());
    }
  };
}

thread_sync_test!(audio_nested_wavetable_bank, [Frame, AudioBatch(2)]);
thread_sync_test!(audio_unix_time, [Frame, AudioBatch(2)]);
thread_sync_test!(
  shared_nested_runtime_sized_var,
  [Frame, AudioBatch(1), Frame, AudioBatch(1)]
);
thread_sync_test!(
  audio_nested_closure_dyn_capture,
  [Frame, AudioBatch(4), Frame, AudioBatch(4)]
);
thread_sync_test!(audio_packet_bank, [Frame, AudioBatch(2)]);
thread_sync_test!(
  nested_bank_main_to_audio,
  [Frame, AudioBatch(2), Frame, AudioBatch(2)]
);
thread_sync_test!(audio_rehandoff_two_sites, [Frame, AudioBatch(2)]);
thread_sync_test!(
  audio_restart_after_error,
  [
    Frame,
    AudioBatch(5),
    Frame,
    AudioBatch(4),
    Frame,
    AudioBatch(2),
    AudioBatch(2),
    Frame,
    AudioBatch(2)
  ]
);
thread_sync_test!(
  audio_rehandoff_repeated_site,
  [Frame, AudioBatch(2), Frame, AudioBatch(2)]
);
thread_sync_test!(
  main_to_audio,
  [
    Frame,
    AudioBatch(2),
    Frame,
    AudioBatch(2),
    Frame,
    AudioBatch(2)
  ]
);
thread_sync_test!(
  audio_to_main,
  [Frame, AudioBatch(3), Frame, AudioBatch(3), Frame]
);
thread_sync_test!(
  only_genuinely_shared_vars_sync,
  [Frame, AudioBatch(2), Frame, AudioBatch(2)]
);
thread_sync_test!(
  dynamic_array_shared,
  [
    Frame,
    AudioBatch(4),
    Frame,
    AudioBatch(4),
    Frame,
    AudioBatch(4)
  ]
);
thread_sync_test!(no_start_audio_no_publish, [Frame, Frame, Frame]);
thread_sync_test!(
  close_window_still_publishes,
  [Frame, Frame, AudioBatch(2), Frame, AudioBatch(2)]
);
thread_sync_test!(
  bidirectional_last_writer_wins,
  [Frame, Frame, AudioBatch(2), Frame, AudioBatch(2)]
);
thread_sync_test!(vec_shared, [Frame, AudioBatch(2), Frame, AudioBatch(2)]);
thread_sync_test!(
  audio_writes_array,
  [Frame, AudioBatch(3), Frame, AudioBatch(3), Frame]
);
thread_sync_test!(
  audio_write_gpu_read,
  [Frame, AudioBatch(2), Frame, AudioBatch(2), Frame]
);
thread_sync_test!(
  gpu_write_audio_read,
  [
    Frame,
    AudioBatch(2),
    Frame,
    AudioBatch(2),
    Frame,
    AudioBatch(2)
  ]
);
thread_sync_test!(gpu_write_no_audio_no_readback, [Frame, Frame, Frame]);
thread_sync_test!(gpu_write_before_start_audio, [Frame, Frame, AudioBatch(2)]);
thread_sync_test!(
  audio_and_gpu_write_cycle,
  [Frame, AudioBatch(2), Frame, AudioBatch(2), Frame]
);
thread_sync_test!(
  external_bools,
  [
    ExternalWriteValue("muted", || Value::Prim(Primitive::Bool(true))),
    Frame,
    ExternalReadValue("audible"),
    ExternalWriteValue("muted", || Value::Prim(Primitive::Bool(false))),
    Frame,
    ExternalReadValue("audible")
  ]
);
thread_sync_test!(
  audio_and_gpu_bools,
  [
    Frame,
    AudioBatch(2),
    Frame,
    AudioBatch(2),
    Frame,
    AudioBatch(2)
  ]
);
thread_sync_test!(
  external_to_main_and_gpu,
  [
    ExternalWrite("sliders", &[0.25, 0., 0., 0.]),
    Frame,
    ExternalWrite("sliders", &[0.5, 0., 0., 0.]),
    Frame,
    Frame
  ]
);
thread_sync_test!(
  main_to_external,
  [Frame, ExternalRead("level"), Frame, ExternalRead("level")]
);
thread_sync_test!(
  external_to_audio_direct,
  [
    ExternalWrite("gain", &[0.1]),
    Frame,
    AudioBatch(2),
    ExternalWrite("gain", &[0.3]),
    AudioBatch(2),
    Frame,
    AudioBatch(2)
  ]
);
thread_sync_test!(
  external_array_index_rmw,
  [
    ExternalWriteIndex("params", 1, 0.5),
    Frame,
    ExternalWriteIndex("params", 2, 0.25),
    Frame
  ]
);
thread_sync_test!(
  external_strings,
  [
    ExternalWriteValue("name", || Value::String("hi".into())),
    ExternalWriteValue("words", || Value::Array(vec![
      Value::String("a".into()),
      Value::String("b".into())
    ])),
    Frame,
    ExternalReadValue("name"),
    ExternalReadValue("labeled"),
    ExternalWriteIndexValue("words", 1, || Value::String("c".into())),
    ExternalWriteValue("name", || Value::String("yo".into())),
    Frame,
    ExternalReadValue("name"),
    ExternalReadValue("labeled")
  ]
);
thread_sync_test!(no_handle_no_external_publish, [Frame, Frame]);
thread_sync_test!(looped_audio_time, [Frame, AudioBatch(6)]);
thread_sync_test!(audio_empty_bodies, [Frame, AudioBatch(4)]);
thread_sync_test!(
  reset_audio_time,
  [
    Frame,
    AudioBatch(3),
    Frame,
    AudioBatch(3),
    Frame,
    AudioBatch(2)
  ]
);
thread_sync_test!(audio_reset_audio_time, [Frame, AudioBatch(7)]);
thread_sync_test!(
  reset_looped_audio_time,
  [Frame, AudioBatch(3), Frame, AudioBatch(3)]
);
thread_sync_test!(audio_midi_out, [Frame, AudioBatch(4), Frame, AudioBatch(4)]);
thread_sync_test!(
  external_seed_survives_start_audio,
  [ExternalWrite("gain", &[0.5]), Frame, AudioBatch(2)]
);
thread_sync_test!(
  audio_closure_scope,
  [Frame, AudioBatch(4), AudioBatch(4), Frame, AudioBatch(4)]
);
thread_sync_test!(ref_wavetable, [Frame, AudioBatch(8)]);
thread_sync_test!(
  audio_signal_operator_overloads,
  [Frame, AudioBatch(4), AudioBatch(4)]
);
thread_sync_test!(granular_engine, [Frame, AudioBatch(6), Frame]);
thread_sync_test!(audio_two_combs, [Frame, AudioBatch(6)]);
// Stateful closures stored in an array, driven by the audio thread.
thread_sync_test!(
  audio_wrapped_closure_built_after_statements,
  [Frame, AudioBatch(4)]
);
thread_sync_test!(
  audio_stateful_voice_bank,
  [Frame, AudioBatch(3), Frame, AudioBatch(3)]
);
thread_sync_test!(
  audio_closure_bank,
  [Frame, AudioBatch(4), AudioBatch(4), Frame, AudioBatch(4)]
);
thread_sync_test!(
  audio_mixed_closure_bank,
  [Frame, AudioBatch(4), AudioBatch(4), Frame, AudioBatch(4)]
);
thread_sync_test!(audio_ref_element_write, [Frame, AudioBatch(4), Frame]);
thread_sync_test!(
  audio_nested_closure_capture,
  [Frame, AudioBatch(4), AudioBatch(4)]
);
thread_sync_test!(
  audio_nested_closure_mixed_capture,
  [Frame, AudioBatch(4), AudioBatch(4)]
);
thread_sync_test!(
  audio_captured_closure_layouts,
  [Frame, AudioBatch(4), AudioBatch(4)]
);
thread_sync_test!(
  audio_match_voice,
  [Frame, AudioBatch(4), AudioBatch(4), Frame, AudioBatch(4)]
);
// Function values built through generic functions, driven by the audio
// thread.
thread_sync_test!(
  audio_generic_closure_bank,
  [Frame, AudioBatch(4), AudioBatch(4), Frame, AudioBatch(4)]
);
thread_sync_test!(
  audio_generic_union_bank,
  [Frame, AudioBatch(4), AudioBatch(4), Frame, AudioBatch(4)]
);
thread_sync_test!(audio_generic_layer_merge, [Frame, AudioBatch(4), Frame]);
thread_sync_test!(audio_generic_fn_pair, [Frame, AudioBatch(4), Frame]);
thread_sync_test!(audio_entry_with_function_values, [Frame, AudioBatch(2)]);
thread_sync_test!(
  audio_hof_effect_chain,
  [Frame, AudioBatch(4), AudioBatch(4), Frame, AudioBatch(4)]
);
thread_sync_test!(capture_path_injectivity, [Frame, AudioBatch(4)]);
thread_sync_test!(
  audio_hof_captured_closure,
  [Frame, AudioBatch(4), Frame, AudioBatch(4)]
);
thread_sync_test!(audio_captured_closure_hof, [Frame, AudioBatch(4), Frame]);
thread_sync_test!(audio_nested_lambda_capture, [Frame, AudioBatch(4), Frame]);
thread_sync_test!(audio_push_shared, [Frame, AudioBatch(2), Frame]);
thread_sync_test!(audio_subarray, [Frame, AudioBatch(4), Frame]);
thread_sync_test!(audio_def_function_initializer, [Frame, AudioBatch(2)]);
thread_sync_test!(audio_shared_atomics, [Frame, AudioBatch(2), Frame]);
thread_sync_test!(audio_closure_param_chain_deep, [Frame, AudioBatch(2)]);
thread_sync_test!(
  audio_struct_typed_captures_every_depth,
  [Frame, AudioBatch(2)]
);
thread_sync_test!(audio_shared_atomic_overwrite, [Frame, AudioBatch(1), Frame]);
thread_sync_test!(
  local_never_shared,
  [Frame, AudioBatch(2), Frame, AudioBatch(2)]
);
thread_sync_test!(audio_info_fns, [Frame, AudioBatch(4)]);
thread_sync_test!(audio_time_zero_arg, [Frame, AudioBatch(4)]);

/// The audio thread reads MIDI directly: the driver refreshes the audio
/// replica's `easl_midi_*` copies once per batch from the (spoofed)
/// snapshot — no window frame or thread-sharing machinery involved.
#[test]
fn midi_audio_read() {
  let mut midi = MidiState::default();
  midi.channel_aftertouch = 0.5;
  midi.generation = 1;
  run_thread_sync_test_with_midi(
    "midi_audio_read",
    [Frame, AudioBatch(3)].to_vec(),
    Some(midi),
  );
}

/// The audio thread iterating `down-midi-notes` (the polyphonic-synth
/// shape): length-bounded loop over the held-note list with per-element
/// field reads, against spoofed held notes.
#[test]
fn midi_audio_down_notes() {
  let mut midi = MidiState::default();
  midi.down_notes = vec![
    MidiNoteState {
      note: 60,
      velocity: 1.,
      aftertouch: 0.,
    },
    MidiNoteState {
      note: 64,
      velocity: 0.5,
      aftertouch: 0.,
    },
  ];
  midi.generation = 1;
  run_thread_sync_test_with_midi(
    "midi_audio_down_notes",
    [Frame, AudioBatch(2)].to_vec(),
    Some(midi),
  );
}

/// The audio thread using `get-midi-note` to look up notes by number
/// (builtin `Option`): sums held velocities across all 128 numbers.
#[test]
fn midi_audio_get_note() {
  let mut midi = MidiState::default();
  midi.down_notes = vec![
    MidiNoteState {
      note: 60,
      velocity: 1.,
      aftertouch: 0.,
    },
    MidiNoteState {
      note: 64,
      velocity: 0.5,
      aftertouch: 0.,
    },
  ];
  midi.generation = 1;
  run_thread_sync_test_with_midi(
    "midi_audio_get_note",
    [Frame, AudioBatch(2)].to_vec(),
    Some(midi),
  );
}

thread_sync_test!(audio_struct_dyn_capture, [Frame, AudioBatch(6)]);
thread_sync_test!(audio_dyn_alloc, [Frame, AudioBatch(2)]);
thread_sync_test!(audio_realloc_shared, [Frame, AudioBatch(2), Frame]);
thread_sync_test!(audio_nested_alloc_shared, [Frame, AudioBatch(2), Frame]);

/// Real-time audio input: a passthrough audio entry reads `(audio-input)`,
/// so the emitted samples equal the (deterministically spoofed) captured
/// mono input. Exercises the driver's per-sample frame selection.
#[test]
fn audio_input_passthrough() {
  run_thread_sync_test_with_audio_input(
    "audio_input_passthrough",
    [Frame, AudioBatch(3)].to_vec(),
    1,
    &[0.5, -0.25, 0.75],
  );
}
/// Stereo input: each channel of the current frame (by literal, and by a
/// loop over the channel count), their downmix (read twice in a sample),
/// and the channel count, seen by the audio entry and published to main.
#[test]
fn audio_input_channels() {
  run_thread_sync_test_with_audio_input(
    "audio_input_channels",
    [Frame, AudioBatch(3), Frame].to_vec(),
    2,
    &[0.5, -0.25, 0.75, 0.25, -1., 0.5],
  );
}
/// Reading a channel the input doesn't have stops the audio code with a
/// runtime error naming the input's channel count.
#[test]
fn audio_input_missing_channel() {
  run_thread_sync_test_with_audio_input(
    "audio_input_missing_channel",
    [Frame, AudioBatch(2)].to_vec(),
    2,
    &[0.5, -0.25, 0.75, 0.25],
  );
}
// With nothing listening, the input has no channels and its downmix is
// silence.
thread_sync_test!(audio_input_not_listening, [Frame, AudioBatch(2)]);
/// Audio code reads the output's rate and the input's (host-supplied input
/// runs at the program's rate).
#[test]
fn audio_stream_rates() {
  run_thread_sync_test_with_audio_input(
    "audio_stream_rates",
    [Frame, AudioBatch(2)].to_vec(),
    1,
    &[0.5, -0.5],
  );
}
thread_sync_test!(
  audio_window_time,
  [
    Frame,
    AudioBatch(2),
    Frame,
    AudioBatch(2),
    Frame,
    AudioBatch(2)
  ]
);
thread_sync_test!(
  audio_window_time_with_gpu,
  [
    Frame,
    AudioBatch(2),
    Frame,
    AudioBatch(2),
    Frame,
    AudioBatch(2)
  ]
);
thread_sync_test!(
  audio_entry_called_elsewhere,
  [
    Frame,
    AudioBatch(2),
    Frame,
    AudioBatch(2),
    Frame,
    AudioBatch(2)
  ]
);
thread_sync_test!(
  compute_entry_called_elsewhere,
  [Frame, AudioBatch(2), Frame]
);
thread_sync_test!(
  gpu_write_cpu_read_audio_read,
  [
    Frame,
    AudioBatch(2),
    Frame,
    AudioBatch(2),
    Frame,
    AudioBatch(2)
  ]
);

/// Building the embedder handle for a program whose other thread-shared
/// vars have no flat layout (a nested runtime-sized audio capture) lays out
/// only the `@external` ones.
#[test]
fn external_with_nested_audio_capture() {
  let Ok(Ok((_, Ok(mut program)))) =
    load_easl_program_from_file(std::path::Path::new(
      "./data/thread_sync/external_with_nested_audio_capture.easl",
    ))
  else {
    panic!("failed to load program");
  };
  assert!(
    program
      .validate_raw_program(CompilerTarget::WGSL)
      .is_empty()
  );
  let handle = ExternalVars::new(&program);
  handle
    .write_external_var_raw("gain", &[0.5f32.to_bits()])
    .unwrap();
  assert_eq!(
    handle.read_external_var_raw("gain").unwrap(),
    vec![0.5f32.to_bits()]
  );
}

/// A var holding a String has no flat word layout: the `_raw` methods
/// refuse it, and before anything publishes it reads as the empty string.
#[test]
fn external_string_not_flat() {
  let Ok(Ok((_, Ok(mut program)))) = load_easl_program_from_file(
    std::path::Path::new("./data/thread_sync/external_strings.easl"),
  ) else {
    panic!("failed to load program");
  };
  assert!(
    program
      .validate_raw_program(CompilerTarget::WGSL)
      .is_empty()
  );
  let handle = ExternalVars::new(&program);
  assert_eq!(
    handle.read_external_var_raw("name"),
    Err(ExternalVarError::NotFlat("name".to_string()))
  );
  assert_eq!(
    handle.write_external_var_raw("labeled", &[0]),
    Err(ExternalVarError::NotFlat("labeled".to_string()))
  );
  assert!(matches!(
    handle.read_external_var("name").unwrap(),
    Value::String(s) if s.is_empty()
  ));
}
