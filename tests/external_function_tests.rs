//! `@external` functions (`easl::external_functions`): a host calls them on
//! a `VmCpuRuntime`, with arguments and results in the wire encoding.

mod common;

use easl::compiler::core::load_easl_program_from_file;
use easl::compiler::program::{CompilerTarget, Program};
use easl::external::ExternalVars;
use easl::external_functions::{
  ExternalCallError, ExternalFunctionSignature, WindowlessIO,
};
use easl::interpreter::{
  CpuRuntime, VmCpuRuntime, run_program_with_capture_and_runtime,
};
use easl::precompiled::PrecompiledProgram;
use std::path::Path;

fn program(name: &str) -> Program {
  let path = format!("./data/external/{name}.easl");
  let Ok(Ok((_, Ok(mut program)))) =
    load_easl_program_from_file(Path::new(&path))
  else {
    panic!("{path} didn't load")
  };
  let errors = program.validate_raw_program(CompilerTarget::WGSL);
  assert!(errors.is_empty(), "{path}: {errors:#?}");
  common::assert_valid_wgsl(&program);
  program
}

fn runtime(name: &str) -> VmCpuRuntime<WindowlessIO> {
  VmCpuRuntime::new(program(name), WindowlessIO, None).unwrap()
}

/// Calls `name` with `args`, returning its wire-encoded result.
fn call(
  runtime: &mut VmCpuRuntime<WindowlessIO>,
  name: &str,
  args: &[u32],
) -> Vec<u32> {
  let function = runtime.external_function(name).unwrap();
  let mut result = vec![];
  runtime
    .call_into(function, args, &mut result)
    .unwrap_or_else(|error| panic!("{name}: {error}"));
  result
}

fn circle(radius: f32) -> [u32; 4] {
  [0, radius.to_bits(), 0, 0]
}

fn bits(values: &[f32]) -> Vec<u32> {
  values.iter().map(|value| value.to_bits()).collect()
}

/// Flat arguments and results: scalars, vectors, a struct holding an enum
/// (its payload padded to the largest variant's), and a unitlike argument,
/// which takes no words. The program has no `@cpu` entry, and its shaders
/// share the shape functions.
#[test]
fn flat_values() {
  let mut runtime = style();
  let inside = [&circle(2.)[..], &bits(&[1., 1.])].concat();
  assert_eq!(call(&mut runtime, "inside-form", &inside), [1]);
  let outside = [&circle(1.)[..], &bits(&[1., 1.])].concat();
  assert_eq!(call(&mut runtime, "inside-form", &outside), [0]);
  // A box: `Hit` is `inside`, `distance`, then `Shape`: its discriminant
  // and two payload words, the largest variant's.
  let half_size = bits(&[2., 1.]);
  let render_data = [1, half_size[0], half_size[1], 0];
  let p = bits(&[0., 0.]);
  assert_eq!(
    call(&mut runtime, "hit", &[&render_data[..], &p].concat()),
    [&[1, (-1f32).to_bits(), 1][..], &half_size].concat()
  );
  // A circle's payload is one word, padded with a zero.
  assert_eq!(
    call(
      &mut runtime,
      "hit",
      &[&circle(1.)[..], &bits(&[3., 0.])].concat()
    ),
    [0, 2f32.to_bits(), 0, 1f32.to_bits(), 0]
  );
  assert_eq!(
    call(&mut runtime, "label-text-circle", &render_data),
    bits(&[0., 0., 1.])
  );
}

fn style() -> VmCpuRuntime<WindowlessIO> {
  runtime("style")
}

/// The globals a call writes persist to the next call: a plain `var` no
/// shader touches and a `@local` one.
#[test]
fn state_persists_between_calls() {
  let mut runtime = style();
  assert_eq!(call(&mut runtime, "call-count", &[]), [0]);
  for x in [1., 2., 3.] {
    call(
      &mut runtime,
      "inside-form",
      &[&circle(1.)[..], &bits(&[x, 0.5])].concat(),
    );
  }
  assert_eq!(call(&mut runtime, "call-count", &[]), [3]);
  assert_eq!(call(&mut runtime, "last-point-seen", &[]), bits(&[3., 0.5]));
  assert_eq!(call(&mut runtime, "reset", &[]), [0u32; 0]);
  assert_eq!(call(&mut runtime, "call-count", &[]), [0]);
}

/// `call` writes a flat result into an exact-size buffer.
#[test]
fn call_into_a_buffer() {
  let mut runtime = style();
  let function = runtime.external_function("label-text-circle").unwrap();
  let mut result = [0u32; 3];
  runtime.call(function, &circle(4.), &mut result).unwrap();
  assert_eq!(result, [0, 0, 4f32.to_bits()]);
  let mut short = [0u32; 2];
  assert_eq!(
    runtime.call(function, &circle(4.), &mut short),
    Err(ExternalCallError::ResultWords {
      function: "label-text-circle".to_string(),
      expected: 3,
      given: 2,
    })
  );
  assert_eq!(
    runtime.call(function, &[0, 0], &mut result),
    Err(ExternalCallError::ArgumentWords {
      function: "label-text-circle".to_string(),
      expected: 4,
      given: 2,
    })
  );
}

/// Signatures print their types as easl does, and a handle works only on
/// the runtime it came from.
#[test]
fn signatures_and_handles() {
  let runtime = style();
  let mut names: Vec<&str> = runtime.external_function_names().collect();
  names.sort();
  assert_eq!(
    names,
    [
      "call-count",
      "hit",
      "inside-form",
      "label-text-circle",
      "last-point-seen",
      "reset"
    ]
  );
  let hit = runtime.external_function("hit").unwrap();
  assert_eq!(
    runtime.external_signature(hit).unwrap().to_string(),
    "(Fn [vec4u vec2f Marker] Hit)"
  );
  runtime
    .expect_external_signature(hit, &["vec4u", "vec2f", "Marker"], "Hit")
    .unwrap();
  assert_eq!(
    runtime.expect_external_signature(hit, &["vec4u"], "Hit"),
    Err(ExternalCallError::SignatureMismatch {
      function: "hit".to_string(),
      expected: ExternalFunctionSignature {
        args: vec!["vec4u".to_string()],
        return_type: "Hit".to_string(),
      },
      actual: ExternalFunctionSignature {
        args: vec![
          "vec4u".to_string(),
          "vec2f".to_string(),
          "Marker".to_string()
        ],
        return_type: "Hit".to_string(),
      },
    })
  );
  assert_eq!(
    runtime.external_function("shape-of"),
    Err(ExternalCallError::NoSuchFunction("shape-of".to_string()))
  );
  let mut other = style();
  let mut result = vec![];
  assert_eq!(
    other.call_into(hit, &[], &mut result),
    Err(ExternalCallError::ForeignHandle)
  );
}

/// A precompiled program keeps its exports.
#[test]
fn precompiled_exports() {
  let precompiled = PrecompiledProgram::new(program("style")).unwrap();
  let bytes = precompiled.to_bytes();
  let mut runtime = VmCpuRuntime::from_precompiled(
    PrecompiledProgram::from_bytes(&bytes).unwrap(),
    WindowlessIO,
    None,
  )
  .unwrap();
  assert_eq!(
    call(&mut runtime, "label-text-circle", &circle(5.)),
    bits(&[0., 0., 5.])
  );
}

fn string(text: &str) -> Vec<u32> {
  [
    &[text.chars().count() as u32][..],
    &text.chars().map(u32::from).collect::<Vec<_>>(),
  ]
  .concat()
}

fn live_heap_cells(runtime: &VmCpuRuntime<WindowlessIO>) -> usize {
  runtime
    .program
    .heap()
    .iter()
    .filter(|cell| cell.is_some())
    .count()
}

/// Strings and runtime-sized arrays as arguments and results, alone and
/// inside structs, enums, and arrays. A call keeps none of the heap values
/// it was given or returned: only what it stored in a global stays.
#[test]
fn heap_values() {
  let mut runtime = runtime("heap");
  assert_eq!(call(&mut runtime, "shout", &string("hi")), string("hi!"));
  assert_eq!(call(&mut runtime, "total", &[3, 1, 2, 3]), [6]);
  assert_eq!(call(&mut runtime, "total", &[0]), [0]);
  let labels = [&[2][..], &string("a"), &string("bc"), &[2]].concat();
  let labeled_all = [
    &[2][..],
    &string("a"),
    &[2, 0, 1],
    &string("bc"),
    &[2, 1, 2],
  ]
  .concat();
  assert_eq!(call(&mut runtime, "label-all", &labels), labeled_all);
  let labeled = |label: &str, values: &[u32]| {
    [&string(label)[..], &[values.len() as u32], values].concat()
  };
  assert_eq!(
    call(&mut runtime, "first-token", &labeled("x", &[])),
    [&[0][..], &string("x")].concat()
  );
  assert_eq!(
    call(&mut runtime, "first-token", &labeled("x", &[7, 8])),
    [1, 7]
  );
  call(&mut runtime, "shout", &string("yo"));
  assert_eq!(
    call(&mut runtime, "heard", &[]),
    [&[2][..], &string("hi"), &string("yo")].concat()
  );
  // Calls repeated with the same arguments leave as many heap values
  // alive: their arguments are released, and each local result is released
  // as the next call rebinds it.
  let mut round = || {
    assert_eq!(call(&mut runtime, "label-all", &labels), labeled_all);
    assert_eq!(
      call(&mut runtime, "first-token", &labeled("x", &[7, 8])),
      [1, 7]
    );
    assert_eq!(
      call(&mut runtime, "heard", &[]),
      [&[2][..], &string("hi"), &string("yo")].concat()
    );
    live_heap_cells(&runtime)
  };
  let live = round();
  for _ in 0..10 {
    assert_eq!(round(), live);
  }
}

/// Argument words that don't make whole values are rejected before the
/// call runs.
#[test]
fn malformed_arguments() {
  let mut runtime = runtime("heap");
  let shout = runtime.external_function("shout").unwrap();
  let mut result = vec![];
  assert_eq!(
    runtime.call_into(shout, &[5, 104], &mut result),
    Err(ExternalCallError::MalformedArgument {
      function: "shout".to_string(),
      argument: 0,
    })
  );
  assert_eq!(
    runtime.call_into(shout, &[1, 104, 0], &mut result),
    Err(ExternalCallError::ArgumentWords {
      function: "shout".to_string(),
      expected: 2,
      given: 3,
    })
  );
  let token = runtime.external_function("first-token").unwrap();
  assert_eq!(
    runtime.call_into(token, &[0, u32::MAX], &mut result),
    Err(ExternalCallError::MalformedArgument {
      function: "first-token".to_string(),
      argument: 0,
    })
  );
  assert_eq!(
    runtime.call(shout, &string("hi"), &mut [0u32; 3]),
    Err(ExternalCallError::ResultNotFlat {
      function: "shout".to_string(),
    })
  );
  // None of them stopped the runtime.
  assert_eq!(call(&mut runtime, "shout", &string("ok")), string("ok!"));
}

/// A runtime error in a call comes back located, and stops the runtime's
/// calls.
#[test]
fn runtime_errors() {
  let mut runtime = runtime("heap");
  let element = runtime.external_function("element").unwrap();
  let mut result = [0u32];
  let Err(ExternalCallError::Runtime(error)) =
    runtime.call(element, &[2, 10, 20, 5], &mut result)
  else {
    panic!("an out-of-range index didn't fail")
  };
  let message = error.to_string();
  assert!(message.contains("heap.easl"), "{message}");
  assert!(message.contains("(values i)"), "{message}");
  assert_eq!(
    runtime.call(element, &[2, 10, 20, 0], &mut result),
    Err(ExternalCallError::Stopped(error))
  );
}

/// An imported module's `@external` functions are named as the main file
/// writes them, and the program's own code calls `@external` functions
/// like any other.
#[test]
fn module_names() {
  let mut runtime = runtime("modules");
  let mut names: Vec<&str> = runtime.external_function_names().collect();
  names.sort();
  assert_eq!(names, ["double", "shapes/area", "triple"]);
  assert_eq!(
    call(&mut runtime, "shapes/area", &[2f32.to_bits()]),
    [12f32.to_bits()]
  );
  assert_eq!(call(&mut runtime, "triple", &[5]), [15]);
  assert_eq!(
    call(&mut runtime, "double", &[1.5f32.to_bits()]),
    [3f32.to_bits()]
  );
  for cpu_runtime in [CpuRuntime::TreeWalking, CpuRuntime::BytecodeVm] {
    assert_eq!(
      run_program_with_capture_and_runtime(program("modules"), cpu_runtime)
        .unwrap(),
      ["6.", "6u"]
    );
  }
}

/// A call adopts what another participant published before it runs and
/// publishes its own writes after.
#[test]
fn shared_vars() {
  let program = program("shared");
  let vars = ExternalVars::new(&program);
  let mut runtime = VmCpuRuntime::new_with_external(
    program,
    WindowlessIO,
    None,
    Some(vars.clone()),
  )
  .unwrap();
  vars
    .write_external_var_raw("gain", &[3f32.to_bits()])
    .unwrap();
  assert_eq!(
    call(&mut runtime, "scaled", &[2f32.to_bits()]),
    [6f32.to_bits()]
  );
  call(&mut runtime, "set-gain", &[5f32.to_bits()]);
  assert_eq!(
    vars.read_external_var_raw("gain").unwrap(),
    [5f32.to_bits()]
  );
  assert_eq!(
    call(&mut runtime, "scaled", &[2f32.to_bits()]),
    [10f32.to_bits()]
  );
}
