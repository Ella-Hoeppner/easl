//! State-preserving reloads (`easl::preserve`): each fixture runs for some
//! frames, then reloads into `<name>.after.easl` (an edit of it), which
//! adopts its state; the edited program's prints show what it carried over.

mod common;

use easl::compiler::core::load_easl_program_from_file;
use easl::compiler::program::{CompilerTarget, Program};
use easl::interpreter::{
  CaptureIO, VmCpuRuntime, run_program_entry_preserving_state,
};
use easl::preserve::PreservedState;
use std::fs;
use std::path::Path;

fn program(path: &str) -> Program {
  let Ok(Ok((_, Ok(mut program)))) =
    load_easl_program_from_file(Path::new(path))
  else {
    panic!("{path} didn't load")
  };
  let errors = program.validate_raw_program(CompilerTarget::WGSL);
  assert!(errors.is_empty(), "{path}: {errors:#?}");
  common::assert_valid_wgsl(&program);
  program
}

/// Runs `path` for `frames` frames, adopting `preserved`, and returns its
/// IO (prints and sync trace) and its state as the reload replaces it.
fn run(
  path: &str,
  frames: usize,
  preserved: Option<PreservedState>,
) -> (CaptureIO, PreservedState) {
  let mut io = CaptureIO::new();
  io.reload_after_frames = Some(frames);
  let (io, state) = run_program_entry_preserving_state(
    program(path),
    None,
    io,
    Path::new(path),
    preserved,
  )
  .unwrap_or_else(|error| panic!("{path}: {error}"));
  (io, state.expect("the run ended without reloading"))
}

/// Runs `name` for `frames` frames, then its edit for one, which must print
/// `after` (`before` being what the first run prints). Both run from the
/// same path, as a program reloaded after a save is: state is keyed by the
/// file its definitions are written in. Returns both runs' sync traces.
fn reload(
  name: &str,
  frames: usize,
  before: &[&str],
  after: &[&str],
) -> (Vec<String>, Vec<String>) {
  let directory = Path::new(env!("CARGO_TARGET_TMPDIR")).join(name);
  fs::create_dir_all(&directory).unwrap();
  let path = directory.join("main.easl");
  let path = path.to_str().unwrap();
  let edit = |version: &str| {
    fs::write(
      path,
      fs::read_to_string(format!("./data/preserve/{name}{version}.easl"))
        .unwrap(),
    )
    .unwrap()
  };
  edit("");
  let (first, state) = run(path, frames, None);
  assert_eq!(first.prints, before, "{name}: before the reload");
  edit(".after");
  let (second, _) = run(path, 1, Some(state));
  assert_eq!(second.prints, after, "{name}: after the reload");
  (first.sync_trace, second.sync_trace)
}

/// Globals carry over, adopted before the entry runs: the setup sees
/// `initialized` and skips resetting `total`, while the window's counter, a
/// local, starts over. A runtime-sized global and a sampler carry over; a
/// var whose type changed starts over, and a new one keeps its initial
/// value.
#[test]
fn cpu_state() {
  reload(
    "cpu_state",
    3,
    &["1u", "2u", "3u"],
    &[
      "true",
      "1u",
      "8u",
      "[2u 4u 6u 8u]",
      "0.",
      "5u",
      "(Sampler FilterMode/Linear AddressMode/Repeat)",
    ],
  );
}

/// A global only a shader touches, and one a dispatched closure wrote
/// through a reference (its copy-back deferred on the VM), carry over from
/// the GPU. The first keeps its buffer, unread: the reload reads nothing
/// back, and the edit binds the buffer where its binding moved to (a var
/// declared before it shifts the numbers). The second is a CPU value whose
/// newest copy a capture's global holds, so it's read back.
#[test]
fn gpu_state() {
  let (before, after) = reload("gpu_state", 3, &[], &["4u", "[4. 0.]"]);
  assert!(
    !before.iter().any(|line| line == "readback: steps"),
    "the reload read `steps` back: {before:?}"
  );
  assert_eq!(
    after
      .iter()
      .filter(|line| *line == "readback: steps" || *line == "upload: steps")
      .collect::<Vec<_>>(),
    ["readback: steps"],
    "{after:?}"
  );
}

/// A value the GPU wrote last, which the edit can't bind (no shader uses
/// it any more), is read from its buffer as the edit takes the device over.
#[test]
fn unbound_gpu_state() {
  let (before, after) = reload("unbound_gpu_state", 3, &[], &["3u"]);
  assert!(!before.iter().any(|line| line == "readback: steps"));
  assert!(after.iter().any(|line| line == "readback: steps"));
}

/// A runtime-sized array the GPU wrote last keeps its buffer and its
/// length, which the CPU keeps: reading the length reads nothing back.
#[test]
fn runtime_sized_gpu_state() {
  let (before, after) =
    reload("runtime_sized_gpu_state", 3, &[], &["4u", "[3u 0u 0u 0u]"]);
  assert!(!before.iter().any(|line| line == "readback: cells"));
  let readback = after.iter().position(|line| line == "readback: cells");
  let length = after.iter().position(|line| line == "print: 4u");
  assert!(length < readback, "{after:?}");
}

/// A texture carries over with the GPU device, pixels and all: the edit
/// reads back the red its first version rendered.
#[test]
fn texture_state() {
  reload("texture_state", 2, &[], &["(vec4f 1. 0. 0. 1.)"]);
}

/// Which vars a reload carries over: every user `var` (in a `mod` too) but
/// those holding function values; never a `def`.
#[test]
fn carried_vars() {
  let path = "./data/preserve/carried_vars.easl";
  let runtime =
    VmCpuRuntime::new(program(path), CaptureIO::new(), None).unwrap();
  let mut paths = runtime.carried_var_paths();
  paths.sort();
  assert_eq!(
    paths,
    [
      "counter",
      "inner/nested",
      "picture",
      "samples",
      "scratch",
      "smooth"
    ]
  );
}
