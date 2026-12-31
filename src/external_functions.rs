//! Calling a program's `@external` functions from the host.
//!
//! An `@external` `defn` is a function the embedding host calls directly:
//!
//! ```text
//! @external
//! (defn inside-form [render-data: vec4u p: vec2f]: bool ...)
//! ```
//!
//! The host builds a [`VmCpuRuntime`] for the validated program (with
//! [`WindowlessIO`] when nothing else runs it; a program needs no `@cpu`
//! entry), resolves each function once by name into an
//! [`ExternalFunctionHandle`], and calls it with [`VmCpuRuntime::call`] or
//! [`VmCpuRuntime::call_into`]. Calls run on the runtime's own state: the
//! globals they write persist to the next call. The compiler rejects an
//! `@external` function that could observe anything a running program
//! would see differently (see `compiler::external_functions`): it can't use
//! a global a shader uses, print, open windows, dispatch GPU work, or start
//! audio, and its parameters are values.
//!
//! Arguments and results are words in easl's wire encoding, a public
//! contract defined by type:
//!
//! ```text
//! scalar            -> 1 word (f32/i32/u32 bits; bool 0 or 1)
//! vector, matrix    -> its components in order (a matrix column-major)
//! struct (flat)     -> its fields in declaration order
//! enum (flat)       -> [discriminant, payload words padded to the largest]
//! unitlike value    -> 0 words
//! String            -> [char_count, chars...] (one codepoint a word)
//! dyn array [E]     -> [element_count, encode(E) x count]
//! struct w/ heap    -> fields in declaration order, each encoded
//! enum w/ heap      -> [discriminant, encode(that variant's payload)]
//! fixed array [N:E] -> N x encode(E)   (count is static, no prefix)
//! ```
//!
//! A flat value (one holding no `String` or runtime-sized array) is exactly
//! its words in the VM's slots, so flat arguments are copied straight into
//! the function's argument slots and a flat result straight out. The
//! encoding of a heap-holding value is checked as it's decoded; a flat
//! value's words are taken as they are (a bool other than 0 or 1, or an
//! enum discriminant out of range, gives an unspecified result).
//!
//! A runtime error in a call stops the runtime's calls: it leaves the
//! program's state partway through the call, so every later call returns
//! [`ExternalCallError::Stopped`]. A new compile makes a new runtime, with
//! handles resolved anew.
//!
//! When the program shares variables with other participants (an
//! [`crate::external::ExternalVars`] handle, an audio thread), each call
//! adopts their newest values first and publishes its own writes after.

use std::fmt::Display;
use std::sync::atomic::{AtomicU64, Ordering};

use crate::interpreter::{
  BufferUpload, DrawGeometry, EvalError, FrameDriver, IOManager,
  UserspaceEvalError, VmCpuRuntime, WindowEvent,
};
use crate::render_settings::RenderSettings;
use crate::thread_sync::participant;
use crate::vm::exports::ArgumentError;

/// A handle to one `@external` function of one runtime, from
/// [`VmCpuRuntime::external_function`].
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct ExternalFunctionHandle {
  runtime: u64,
  export: u32,
}

/// An `@external` function's signature, with each type as easl prints it
/// (`vec2f`, `(Pair f32 u32)`, `[String]`).
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct ExternalFunctionSignature {
  pub args: Vec<String>,
  pub return_type: String,
}

impl Display for ExternalFunctionSignature {
  fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
    write!(f, "(Fn [{}] {})", self.args.join(" "), self.return_type)
  }
}

/// Why a call of an `@external` function didn't happen, or failed.
#[derive(Clone, Debug, PartialEq)]
pub enum ExternalCallError {
  /// The program has no `@external` function by this name.
  NoSuchFunction(String),
  /// The handle came from another runtime.
  ForeignHandle,
  /// The function's signature isn't the one the host expected.
  SignatureMismatch {
    function: String,
    expected: ExternalFunctionSignature,
    actual: ExternalFunctionSignature,
  },
  /// The argument words don't make the function's arguments: argument
  /// `argument` (counting from 0) isn't a whole value.
  MalformedArgument { function: String, argument: usize },
  /// The function's arguments take `expected` words, but `given` were
  /// passed.
  ArgumentWords {
    function: String,
    expected: usize,
    given: usize,
  },
  /// The result takes `expected` words, but the buffer for it holds
  /// `given`.
  ResultWords {
    function: String,
    expected: usize,
    given: usize,
  },
  /// The result holds a `String` or runtime-sized array, so its size isn't
  /// known before the call: use [`VmCpuRuntime::call_into`].
  ResultNotFlat { function: String },
  /// The call failed with a runtime error, which stopped the runtime's
  /// calls.
  Runtime(EvalError),
  /// An earlier call failed with this runtime error, which stopped the
  /// runtime's calls.
  Stopped(EvalError),
}

impl Display for ExternalCallError {
  fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
    match self {
      Self::NoSuchFunction(name) => {
        write!(f, "the program has no `@external` function `{name}`")
      }
      Self::ForeignHandle => write!(
        f,
        "this `@external` function handle belongs to another runtime"
      ),
      Self::SignatureMismatch {
        function,
        expected,
        actual,
      } => write!(
        f,
        "`{function}` was expected to be `{expected}`, but it's `{actual}`"
      ),
      Self::MalformedArgument { function, argument } => write!(
        f,
        "argument {argument} of a call of `{function}` isn't a whole value"
      ),
      Self::ArgumentWords {
        function,
        expected,
        given,
      } => write!(
        f,
        "`{function}`'s arguments take {expected} words, but {given} were \
         passed"
      ),
      Self::ResultWords {
        function,
        expected,
        given,
      } => write!(
        f,
        "`{function}`'s result takes {expected} words, but its buffer holds \
         {given}"
      ),
      Self::ResultNotFlat { function } => write!(
        f,
        "`{function}`'s result holds a String or runtime-sized array; call \
         it with `call_into`"
      ),
      Self::Runtime(error) => write!(f, "{error}"),
      Self::Stopped(error) => write!(
        f,
        "an earlier call failed, which stopped this runtime's calls: {error}"
      ),
    }
  }
}

impl std::error::Error for ExternalCallError {}

/// An IO manager for a runtime that only has its `@external` functions
/// called: there's no window, GPU, or audio device, which those functions
/// can't use. Running a `@cpu` entry that needs one fails.
#[derive(Clone, Debug, Default)]
pub struct WindowlessIO;

fn no_window() -> EvalError {
  UserspaceEvalError::RuntimeError(
    "this program runs without a window (`WindowlessIO`)".to_string(),
  )
  .into()
}

impl IOManager for WindowlessIO {
  fn println(&mut self, s: &str) {
    println!("{s}");
  }
  fn record_draw(
    &mut self,
    _vert: u16,
    _frag: u16,
    _vert_name: &str,
    _frag_name: &str,
    _geometry: DrawGeometry,
    _pre_upload: Vec<((u8, u8), BufferUpload)>,
    _settings: RenderSettings,
    _render_target: Option<(u8, u8)>,
  ) -> Result<(), EvalError> {
    Err(no_window())
  }
  fn record_compute(
    &mut self,
    _entry: u16,
    _entry_name: &str,
    _workgroup_count: (u32, u32, u32),
    _pre_upload: Vec<((u8, u8), BufferUpload)>,
  ) -> Result<(), EvalError> {
    Err(no_window())
  }
  fn take_frame_draw_calls(&mut self) -> Vec<WindowEvent> {
    vec![]
  }
  fn record_close_window(&mut self) {}
  fn sync_gpu_to_cpu(
    &mut self,
    _group: u8,
    _binding: u8,
    _size: u64,
  ) -> Option<Vec<u8>> {
    None
  }
  fn run_spawn_window_driver<D: FrameDriver<IO = Self>>(
    _driver: &mut D,
  ) -> Result<bool, EvalError> {
    Err(no_window())
  }
}

static NEXT_RUNTIME_ID: AtomicU64 = AtomicU64::new(0);

/// A fresh id for a runtime, which its handles carry.
pub(crate) fn next_runtime_id() -> u64 {
  NEXT_RUNTIME_ID.fetch_add(1, Ordering::Relaxed)
}

impl<IO: IOManager> VmCpuRuntime<IO> {
  /// The names of the program's `@external` functions, as the main file
  /// writes them.
  pub fn external_function_names(&self) -> impl Iterator<Item = &str> {
    self.program.code.exports.iter().map(|export| &*export.name)
  }

  /// The `@external` function named `name`, as the main file writes it
  /// (`inside-form`, or `style/inside-form` for one an `(import style …)`
  /// brings in).
  pub fn external_function(
    &self,
    name: &str,
  ) -> Result<ExternalFunctionHandle, ExternalCallError> {
    let export = self
      .program
      .code
      .exports
      .iter()
      .position(|export| &*export.name == name)
      .ok_or_else(|| ExternalCallError::NoSuchFunction(name.to_string()))?;
    Ok(ExternalFunctionHandle {
      runtime: self.id,
      export: export as u32,
    })
  }

  /// `function`'s signature.
  pub fn external_signature(
    &self,
    function: ExternalFunctionHandle,
  ) -> Result<ExternalFunctionSignature, ExternalCallError> {
    let export = &self.program.code.exports[self.export_index(function)?];
    Ok(ExternalFunctionSignature {
      args: export.args.iter().map(|arg| arg.ty.to_string()).collect(),
      return_type: export.result.ty.to_string(),
    })
  }

  /// Checks that `function` takes arguments of the types `args` and
  /// returns `return_type`, each written as easl prints it (`vec2f`,
  /// `(Pair f32 u32)`).
  pub fn expect_external_signature(
    &self,
    function: ExternalFunctionHandle,
    args: &[&str],
    return_type: &str,
  ) -> Result<(), ExternalCallError> {
    let actual = self.external_signature(function)?;
    if actual
      .args
      .iter()
      .map(String::as_str)
      .eq(args.iter().copied())
      && actual.return_type == return_type
    {
      return Ok(());
    }
    Err(ExternalCallError::SignatureMismatch {
      function: self.export_name(function),
      expected: ExternalFunctionSignature {
        args: args.iter().map(|arg| arg.to_string()).collect(),
        return_type: return_type.to_string(),
      },
      actual,
    })
  }

  /// Calls `function` with `args`, its arguments wire-encoded one after
  /// another, writing its result, which must be flat, into `result`, which
  /// must be exactly its size. Allocates nothing for flat arguments.
  pub fn call(
    &mut self,
    function: ExternalFunctionHandle,
    args: &[u32],
    result: &mut [u32],
  ) -> Result<(), ExternalCallError> {
    let export = self.export_index(function)?;
    let Some(expected) = self.program.flat_export_result_words(export) else {
      return Err(ExternalCallError::ResultNotFlat {
        function: self.export_name(function),
      });
    };
    if expected != result.len() {
      return Err(ExternalCallError::ResultWords {
        function: self.export_name(function),
        expected,
        given: result.len(),
      });
    }
    self.run_export(function, export, args)?;
    result.copy_from_slice(
      self
        .program
        .flat_export_result(export)
        .expect("a flat result's words"),
    );
    self.finish_export(export);
    Ok(())
  }

  /// Calls `function` with `args`, its arguments wire-encoded one after
  /// another, replacing `result`'s contents with its wire-encoded result.
  pub fn call_into(
    &mut self,
    function: ExternalFunctionHandle,
    args: &[u32],
    result: &mut Vec<u32>,
  ) -> Result<(), ExternalCallError> {
    let export = self.export_index(function)?;
    self.run_export(function, export, args)?;
    result.clear();
    self.program.read_export_result(export, result);
    self.finish_export(export);
    Ok(())
  }

  fn export_index(
    &self,
    function: ExternalFunctionHandle,
  ) -> Result<usize, ExternalCallError> {
    if function.runtime != self.id {
      return Err(ExternalCallError::ForeignHandle);
    }
    Ok(function.export as usize)
  }

  fn export_name(&self, function: ExternalFunctionHandle) -> String {
    self.program.code.exports[function.export as usize]
      .name
      .to_string()
  }

  /// Passes `args`, adopts other participants' newest values of the shared
  /// variables export `export` uses, and runs it.
  fn run_export(
    &mut self,
    function: ExternalFunctionHandle,
    export: usize,
    args: &[u32],
  ) -> Result<(), ExternalCallError> {
    if let Some(error) = &self.calls_stopped {
      return Err(ExternalCallError::Stopped(error.clone()));
    }
    if let Err(error) = self.program.write_export_arguments(export, args) {
      let function = self.export_name(function);
      return Err(match error {
        ArgumentError::Malformed { argument } => {
          ExternalCallError::MalformedArgument { function, argument }
        }
        ArgumentError::WordCount { expected, given } => {
          ExternalCallError::ArgumentWords {
            function,
            expected,
            given,
          }
        }
      });
    }
    self.program.adopt_export_shared(
      export,
      &self.env.shared_table,
      participant::MAIN,
    );
    let index = self.program.code.exports[export].function as usize;
    if let Err(error) = self.run_function(index) {
      self.program.release_export_arguments(export);
      self.calls_stopped = Some(error.clone());
      return Err(ExternalCallError::Runtime(error));
    }
    Ok(())
  }

  /// Releases the arguments export `export`'s call was given and publishes
  /// the shared variables it wrote to the other participants.
  fn finish_export(&mut self, export: usize) {
    self.program.release_export_arguments(export);
    self.program.publish_export_shared(
      export,
      &self.env.shared_table,
      participant::MAIN,
    );
  }
}

#[cfg(test)]
mod tests {
  use std::collections::HashMap;
  use std::path::{Path, PathBuf};

  use crate::compiler::program::CompilerTarget;
  use crate::load_easl_program_from_sources;

  use super::*;

  const SOURCE: &str = "
@external
(var gain: f32)

@external
(var unused: vec4f)

(defn helper [x: f32]: f32
  (* x gain))

@external
(defn pure-add [x: f32 y: f32]: f32
  (+ x y))

@external
(defn through-helper [x: f32]: f32
  (helper x))

@external
(defn set-gain [g: f32]
  (= gain g))
";

  /// Each export syncs only the shared variables it uses, through
  /// everything it calls: a function using none syncs nothing.
  #[test]
  fn exports_sync_only_what_they_use() {
    let path = Path::new("/sync.easl");
    let sources = HashMap::from([(PathBuf::from(path), SOURCE.to_string())]);
    let Ok(Ok((_, Ok(mut program)))) =
      load_easl_program_from_sources(path, &sources)
    else {
      panic!("the program didn't load")
    };
    assert!(
      program
        .validate_raw_program(CompilerTarget::WGSL)
        .is_empty()
    );
    let runtime = VmCpuRuntime::new(program, WindowlessIO, None).unwrap();
    let code = &runtime.program.code;
    let gain = code
      .shared_vars
      .iter()
      .position(|var| var.name.ends_with("gain"))
      .unwrap() as u16;
    let sets = |name: &str| {
      let export = code
        .exports
        .iter()
        .find(|export| &*export.name == name)
        .unwrap();
      (export.adopts.clone(), export.publishes.clone())
    };
    assert_eq!(sets("pure-add"), (vec![], vec![]));
    assert_eq!(sets("through-helper"), (vec![gain], vec![]));
    assert_eq!(sets("set-gain"), (vec![gain], vec![gain]));
  }
}
