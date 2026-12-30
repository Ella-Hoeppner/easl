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
/// prints and its state as the reload replaces it.
fn run(
  path: &str,
  frames: usize,
  preserved: Option<PreservedState>,
) -> (Vec<String>, PreservedState) {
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
  (io.prints, state.expect("the run ended without reloading"))
}

/// Runs `name` for `frames` frames, then its edit for one, which must print
/// `after` (`before` being what the first run prints). Both run from the
/// same path, as a program reloaded after a save is: state is keyed by the
/// file its definitions are written in.
fn reload(name: &str, frames: usize, before: &[&str], after: &[&str]) {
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
  let (prints, state) = run(path, frames, None);
  assert_eq!(prints, before, "{name}: before the reload");
  edit(".after");
  let (prints, _) = run(path, 1, Some(state));
  assert_eq!(prints, after, "{name}: after the reload");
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
/// the GPU.
#[test]
fn gpu_state() {
  reload("gpu_state", 3, &[], &["4u", "[4. 0.]"]);
}

/// Which vars a reload carries over: every user `var` (in a `mod` too) but
/// those holding function values and textures; never a `def`.
#[test]
fn carried_vars() {
  let path = "./data/preserve/carried_vars.easl";
  let runtime =
    VmCpuRuntime::new(program(path), CaptureIO::new(), None).unwrap();
  let mut paths = runtime.carried_var_paths();
  paths.sort();
  assert_eq!(
    paths,
    ["counter", "inner/nested", "samples", "scratch", "smooth"]
  );
}
