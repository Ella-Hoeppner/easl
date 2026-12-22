use std::sync::{Arc, RwLock};

use easl::render_settings::RenderSettings;
use easl::{
  audio::AudioSource,
  interpreter::{
    AudioStreamSettings, BufferUpload, DrawGeometry, EvalError, FrameDriver,
    IOManager, MidiState, StdoutIO, TextureHandle, UserspaceEvalError,
    WindowEvent,
  },
  thread_sync::AtomicWords,
  vm::bytecode::UnixInstant,
  window::GpuCore,
};

use js_sys::{Date, Function, Reflect};
use wasm_bindgen::{JsCast, JsValue};

use crate::atomics::SharedArrayWords;

/// The browser's clock: what `unix-time` and `precise-unix-time` read on
/// the web, on the page and in the audio worklet (which has no clock of its
/// own for the VM to read). The page has `performance.timeOrigin +
/// performance.now()`, which browsers coarsen to between 5 and 100
/// microseconds; the worklet has no `performance`, so it has `Date.now()`'s
/// milliseconds.
pub(crate) fn browser_unix_time() -> Option<UnixInstant> {
  let milliseconds = performance_milliseconds().unwrap_or_else(Date::now);
  let seconds = (milliseconds / 1000.).floor();
  (0. ..4_294_967_296.).contains(&seconds).then(|| UnixInstant {
    seconds: seconds as u32,
    nanoseconds: (((milliseconds - seconds * 1000.) * 1_000_000.) as u32)
      .min(999_999_999),
  })
}

/// Milliseconds since 1970 by the global scope's `performance`, when it has
/// one.
fn performance_milliseconds() -> Option<f64> {
  let performance =
    Reflect::get(&js_sys::global(), &"performance".into()).ok()?;
  if performance.is_undefined() {
    return None;
  }
  let origin = Reflect::get(&performance, &"timeOrigin".into())
    .ok()?
    .as_f64()?;
  let now: Function = Reflect::get(&performance, &"now".into())
    .ok()?
    .dyn_into()
    .ok()?;
  Some(origin + now.call0(&performance).ok()?.as_f64()?)
}

/// The web runtime's IO manager. GPU work and window/input queries go
/// through a `StdoutIO` holding the canvas's `GpuCore` (the page's event
/// listeners write input state into the same core the native window loop
/// does); printing goes to the page's `onPrint` callback, or else to the
/// browser console.
///
/// A browser can't block on the GPU, so CPU reads of GPU-written data
/// suspend the VM instead, and the runtime reads them back asynchronously
/// (see `VmRunState::AwaitingReadback`).
pub struct WebIO {
  inner: StdoutIO,
  /// Called with each printed line in place of the console.
  on_print: Option<Function>,
  /// The page's `args` (`IOManager::arguments`).
  arguments: Vec<String>,
}

impl WebIO {
  pub fn new(on_print: Option<Function>, arguments: Vec<String>) -> Self {
    Self {
      inner: StdoutIO::new(),
      on_print,
      arguments,
    }
  }

  /// Executes the GPU work queued so far, so a readback sees its results.
  /// Screen draws go into the GPU core's screen texture
  /// (`ScreenTarget::Texture`), which reaches the canvas when the frame
  /// ends: presenting happens whenever the browser regains control, which
  /// awaiting the readback gives it, so drawing into the canvas now would
  /// show a partial frame.
  pub fn flush_queued_gpu_work(&mut self) {
    let events = self.inner.take_frame_draw_calls();
    let gpu = self.inner.get_gpu().expect("the web runtime has a GPU");
    gpu.write().unwrap().execute_frame_gpu_work(&events);
  }
}

fn blocking_readback() -> ! {
  unreachable!("the bytecode VM suspends for readbacks on the web")
}

impl IOManager for WebIO {
  fn arguments(&self) -> Vec<String> {
    self.arguments.clone()
  }

  fn println(&mut self, s: &str) {
    match &self.on_print {
      Some(on_print) => {
        if let Err(error) = on_print.call1(&JsValue::NULL, &s.into()) {
          web_sys::console::error_2(&"easl: onPrint threw:".into(), &error);
        }
      }
      None => web_sys::console::log_1(&s.into()),
    }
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
    self
      .inner
      .record_compute(entry, entry_name, workgroup_count, pre_upload)
  }

  fn record_texture_write(
    &mut self,
    texture: &TextureHandle,
    pixels: Vec<u8>,
  ) -> Result<(), Vec<u8>> {
    self.inner.record_texture_write(texture, pixels)
  }

  fn take_frame_draw_calls(&mut self) -> Vec<WindowEvent> {
    self.inner.take_frame_draw_calls()
  }

  fn record_close_window(&mut self) {}

  fn sync_gpu_to_cpu(
    &mut self,
    _group: u8,
    _binding: u8,
    _size: u64,
  ) -> Option<Vec<u8>> {
    blocking_readback()
  }

  fn can_block_on_gpu(&self) -> bool {
    false
  }

  fn flush_queued_compute(&mut self) {
    blocking_readback()
  }

  fn run_spawn_window_driver<D: FrameDriver<IO = Self>>(
    _driver: &mut D,
  ) -> Result<bool, EvalError> {
    unreachable!("the web runtime drives frames from requestAnimationFrame")
  }

  fn window_size(&self) -> (u32, u32) {
    self.inner.window_size()
  }

  fn window_time(&self) -> f32 {
    self.inner.window_time()
  }

  fn window_delta_time(&self) -> f32 {
    self.inner.window_delta_time()
  }

  fn window_frame_index(&self) -> u32 {
    self.inner.window_frame_index()
  }

  fn key_down(&self, key: &str) -> bool {
    self.inner.key_down(key)
  }

  fn key_just_down(&self, key: &str) -> bool {
    self.inner.key_just_down(key)
  }

  fn mouse_coords(&self) -> (u32, u32) {
    self.inner.mouse_coords()
  }

  fn mouse_present(&self) -> bool {
    self.inner.mouse_present()
  }

  fn mouse_down(&self) -> bool {
    self.inner.mouse_down()
  }

  fn mouse_just_down(&self) -> bool {
    self.inner.mouse_just_down()
  }

  fn mouse_right_down(&self) -> bool {
    self.inner.mouse_right_down()
  }

  fn mouse_right_just_down(&self) -> bool {
    self.inner.mouse_right_just_down()
  }

  fn mouse_delta(&self) -> (f32, f32) {
    self.inner.mouse_delta()
  }

  fn mouse_scroll_delta(&self) -> (f32, f32) {
    self.inner.mouse_scroll_delta()
  }

  fn mouse_captured(&self) -> bool {
    self.inner.mouse_captured()
  }

  fn set_mouse_capture(&mut self, captured: bool) {
    self.inner.set_mouse_capture(captured)
  }

  fn get_gpu(&self) -> Option<Arc<RwLock<GpuCore>>> {
    self.inner.get_gpu()
  }

  fn set_gpu(&mut self, gpu: Arc<RwLock<GpuCore>>) {
    self.inner.set_gpu(gpu)
  }

  fn get_buffer_byte_size(&self, group: u8, binding: u8) -> Option<u64> {
    self.inner.get_buffer_byte_size(group, binding)
  }

  fn midi_state(&self) -> MidiState {
    easl::midi::current_midi_state().as_ref().clone()
  }

  /// The audio context's rate once audio is configured, so closure
  /// constructors run before `start-audio` see the rate audio will use.
  fn sample_rate(&self) -> f32 {
    crate::audio::sample_rate().unwrap_or(44_100.)
  }

  /// The audio context's rate, which is the program's once it has set one
  /// (`start` makes a context at it; the browser converts to the device).
  fn output_sample_rate(&self, settings: AudioStreamSettings) -> f32 {
    settings
      .sample_rate
      .map_or_else(|| self.sample_rate(), |rate| rate as f32)
  }

  fn unix_time(&mut self) -> Option<UnixInstant> {
    browser_unix_time()
  }

  /// Four bytes from the browser's `crypto.getRandomValues`.
  fn system_entropy(&mut self) -> Result<u32, EvalError> {
    let mut bytes = [0u8; 4];
    web_sys::window()
      .and_then(|window| window.crypto().ok())
      .and_then(|crypto| {
        crypto.get_random_values_with_u8_array(&mut bytes).ok()
      })
      .ok_or_else(|| {
        UserspaceEvalError::SystemEntropyUnavailable(
          "the browser's `crypto` isn't available".into(),
        )
        .into()
      })
      .map(|_| u32::from_le_bytes(bytes))
  }

  fn reset_audio_time(&mut self) {
    crate::audio::reset_time();
  }

  /// An audio worklet always renders 128-frame batches, so the batch size
  /// a program sets doesn't change them; a rate it sets is the audio
  /// context's.
  fn start_audio(
    &mut self,
    entry_name: &str,
    source: Option<AudioSource>,
    settings: AudioStreamSettings,
  ) -> Result<(), EvalError> {
    crate::audio::start(entry_name, source, settings.sample_rate)
      .map_err(|e| UserspaceEvalError::AudioRuntimeError(e).into())
  }

  /// Shared atomics live in `SharedArrayBuffer`s, which the audio worklet
  /// gets when it starts.
  fn shared_atomic_words(
    &mut self,
    index: usize,
    words: usize,
  ) -> Arc<dyn AtomicWords> {
    let words = SharedArrayWords::zeroed(words);
    crate::audio::share_atomic_buffer(index as u32, words.buffer().clone());
    words.into_words()
  }

  /// Every shared variable this side publishes goes to the audio worklet.
  fn record_shared_publish(&mut self, name: &Arc<str>) {
    crate::audio::forward_publish(name);
  }
}
