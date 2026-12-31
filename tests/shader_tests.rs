use easl::compiler::core::{
  compile_easl_file_to_wgsl, load_easl_program_from_file,
};
use easl::compiler::entry::InputOrOutput;
use easl::compiler::error::CompileErrorKind;
use easl::compiler::program::{CompilerTarget, ValidationOptions};
use easl::compiler::render_interfaces::RenderInterfaceMismatch;
use easl::compiler::types::{
  TypeConstraintDescription, TypeDescription, TypeStateDescription,
};
use easl::compiler::vars::VariableAddressSpace;
use std::fs;
use std::path::Path;

/// Compiles a .easl file from data/ and writes output (WGSL or error description) to out/.
/// Returns Ok(wgsl) on success, or Err(Vec<CompileErrorKind>) on compile error.
/// Panics on parse errors, since those indicate a broken test file rather than
/// the kind of user-facing error we'd want to test for.
fn compile_shader(name: &str) -> Result<String, Vec<CompileErrorKind>> {
  fs::create_dir_all("./out/gpu/").expect("Unable to create out directory");
  match compile_easl_file_to_wgsl(&Path::new(&format!(
    "./data/gpu/{name}.easl"
  ))) {
    Ok(Ok(Ok(wgsl))) => {
      fs::write(format!("./out/gpu/{name}.wgsl"), &wgsl)
        .expect("Unable to write output file");
      Ok(wgsl)
    }
    Ok(Ok(Err((document, error_log)))) => {
      fs::write(
        format!("./out/gpu/{name}.wgsl"),
        error_log.describe(&document),
      )
      .expect("Unable to write output file");
      Err(error_log.errors.into_iter().map(|e| e.kind).collect())
    }
    Ok(Err(mut failed_documents)) => {
      let mut errors = vec![];
      std::mem::swap(
        &mut errors,
        &mut failed_documents
          .sources
          .last_mut()
          .unwrap()
          .0
          .parsing_failures,
      );
      let description = errors
        .into_iter()
        .map(|err| failed_documents.describe_parse_error(err))
        .collect::<Vec<String>>()
        .join("\n\n");
      fs::write(format!("./out/gpu/{name}.wgsl"), &description)
        .expect("Unable to write output file");
      panic!("Unexpected parse error in {name}:\n{description}");
    }
    Err(e) => panic!("IO error, couldn't load file {name}: \n{e:?}"),
  }
}

/// Validate that a WGSL string is well-formed and type-correct according to naga.
fn validate_wgsl(name: &str, wgsl: &str) {
  let module = naga::front::wgsl::parse_str(wgsl).unwrap_or_else(|e| {
    panic!(
      "{name}: naga failed to parse generated WGSL:\n{e}\n\
       See out/gpu/{name}.wgsl for the generated code.",
    )
  });
  let mut validator = naga::valid::Validator::new(
    naga::valid::ValidationFlags::all(),
    naga::valid::Capabilities::all(),
  );
  validator.validate(&module).unwrap_or_else(|e| {
    panic!(
      "{name}: naga validation failed on generated WGSL:\n{e}\n\
       See out/gpu/{name}.wgsl for the generated code."
    )
  });
}

/// Assert that a shader file compiles successfully to WGSL,
/// then validate the output with naga.
fn assert_compiles(name: &str) {
  let wgsl = compile_shader(name).unwrap_or_else(|errors| {
    panic!(
      "{name}.easl failed to compile: {errors:?}\n\
       See out/gpu/{name}.wgsl for details."
    )
  });
  validate_wgsl(name, &wgsl);
}

/// Assert that a shader file fails to compile with exactly the given errors.
fn assert_errors(name: &str, expected: &[CompileErrorKind]) {
  let actual = compile_shader(name).expect_err(&format!(
    "{name}.easl compiled successfully but was expected to fail.\n\
     See out/gpu/{name}.wgsl for the produced WGSL."
  ));

  for exp in expected {
    assert!(
      actual.iter().any(|a| a == exp),
      "Expected error `{exp}` not found.\n\
       Actual errors: {actual:?}\n\
       See out/gpu/{name}.wgsl for details."
    );
  }

  for act in &actual {
    assert!(
      expected.iter().any(|e| e == act),
      "Unexpected error `{act}`.\n\
       Expected errors: {expected:?}\n\
       See out/gpu/{name}.wgsl for details."
    );
  }
}

/// An unbound name is reported once, and the expressions whose types are
/// unknown only because of it aren't reported as `CouldntInferTypes`; an
/// unrelated expression beside them still is. The error kinds alone can't
/// show which expressions were reported, so this compares each error's
/// source text.
#[test]
fn unbound_name_dependents_failure() {
  let path = "./data/gpu/unbound_name_dependents_failure.easl";
  let source = fs::read_to_string(path).unwrap();
  let Ok(Ok(Err((_, error_log)))) = compile_easl_file_to_wgsl(Path::new(path))
  else {
    panic!("expected compile errors")
  };
  let mut actual: Vec<(String, String)> = error_log
    .errors
    .iter()
    .map(|error| {
      let span = error
        .source_trace
        .primary_position
        .as_ref()
        .unwrap()
        .span
        .clone();
      (error.kind.to_string(), source[span].to_string())
    })
    .collect();
  actual.sort();
  let mut expected: Vec<(String, String)> = [
    ("Unbound name: `abc`", "abc"),
    ("Unbound name: `abc`", "abc"),
    ("Unbound name: `abc`", "abc.x"),
    ("Unbound name: `abc`", "abc.xy"),
    ("Unbound name: `frobnicate`", "frobnicate"),
    ("Couldn't infer types", "(zeroed-array)"),
    ("Couldn't infer types", "zeroed-array"),
    ("Couldn't infer types", "unrelated"),
    ("Couldn't infer types", "print"),
  ]
  .into_iter()
  .map(|(kind, text)| (kind.to_string(), text.to_string()))
  .collect();
  expected.sort();
  assert_eq!(actual, expected);
}

/// A shader entry can't take a reference, whether annotated or dispatched;
/// an audio entry takes no parameters, and a CPU entry only an owned
/// `[String]`. Each entry is reported: a shader entry at its reference
/// parameter, the others at their parameter lists. Compares each
/// error's first line of source text, since the kinds alone can't show
/// that none was skipped.
#[test]
fn entry_reference_parameter_failure() {
  let path = "./data/gpu/entry_reference_parameter_failure.easl";
  let source = fs::read_to_string(path).unwrap();
  let Ok(Ok(Err((_, error_log)))) = compile_easl_file_to_wgsl(Path::new(path))
  else {
    panic!("expected compile errors")
  };
  let mut actual: Vec<(CompileErrorKind, String)> = error_log
    .errors
    .iter()
    .map(|error| {
      let span = error
        .source_trace
        .primary_position
        .as_ref()
        .unwrap()
        .span
        .clone();
      let first_line = source[span].lines().next().unwrap().to_string();
      (error.kind.clone(), first_line)
    })
    .collect();
  actual.sort_by(|a, b| a.1.cmp(&b.1));
  let reference = CompileErrorKind::EntryPointTakesReference;
  let mut expected: Vec<(CompileErrorKind, String)> = vec![
    (reference.clone(), "color".to_string()),
    (reference.clone(), "id".to_string()),
    (reference.clone(), "id".to_string()),
    (reference.clone(), "i".to_string()),
    (
      CompileErrorKind::AudioEntryHasWrongArgumentTypes,
      "[@ref level: f32]".to_string(),
    ),
    (
      CompileErrorKind::CpuEntryHasArguments,
      "[@ref args: [String]]".to_string(),
    ),
  ];
  expected.sort_by(|a, b| a.1.cmp(&b.1));
  assert_eq!(actual, expected);
}

/// A `let` binding's annotation must agree with an array literal's size,
/// runtime-sized or fixed; each mismatch names both types as written.
#[test]
fn let_array_size_annotation_failure() {
  let errors = compile_shader("let_array_size_annotation_failure").unwrap_err();
  let mut described: Vec<(String, String)> = errors
    .iter()
    .map(|error| match error {
      CompileErrorKind::IncompatibleTypes(expected, found) => {
        (expected.to_string(), found.to_string())
      }
      other => panic!("unexpected error: {other:?}"),
    })
    .collect();
  described.sort();
  assert_eq!(
    described,
    vec![
      ("[3: u32]".to_string(), "[2: ?]".to_string()),
      ("[u32]".to_string(), "[2: ?]".to_string()),
    ]
  );
}

macro_rules! success_test {
  ($name:ident) => {
    #[test]
    fn $name() {
      assert_compiles(stringify!($name));
    }
  };
}

macro_rules! error_test {
  ($name:ident, $($error:expr),+ $(,)?) => {
    #[test]
    fn $name() {
      assert_errors(stringify!($name), &[$($error),+]);
    }
  };
}

// --- Success tests ---

/// A host fills bool bindings as `u32`s, so their declarations are part of
/// the interface: every uniform and storage binding holding a bool (read
/// views too) is declared with `u32`s in its bools' place, and nothing else
/// changes type.
#[test]
fn bool_binding_declarations() {
  let wgsl = compile_shader("bool_bindings").unwrap();
  for expected in [
    "var<storage, read_write> points: array<Point_host>;",
    "var<storage> points_read_view: array<Point_host>;",
    "var<uniform> style: Style_host;",
    "var<workgroup> any_hidden: bool;",
    "var<private> verbose: bool = false;",
    "struct Point_host {\n  pos: vec2f,\n  visible: u32\n}",
    "struct Style_host {\n  outline: u32,\n  corners: vec4u\n}",
    "struct Point {\n  pos: vec2f,\n  visible: bool\n}",
    "@builtin(front_facing) facing: bool",
    "@location(1) easl_vertex_input_1: u32",
  ] {
    assert!(wgsl.contains(expected), "missing `{expected}` in:\n{wgsl}");
  }
}

/// Functions dispatched as vertex and fragment entries that other shaders
/// also call: WGSL forbids calling an entry point, so the callers call
/// plain copies, and the entries keep the names hosts see.
#[test]
fn render_entries_called_from_shaders() {
  assert_compiles("render_entries_called_from_shaders");
  let wgsl = compile_shader("render_entries_called_from_shaders").unwrap();
  for expected in [
    "@vertex\nfn corner(",
    "@vertex\nfn shifted(",
    "@fragment\nfn red(",
    "@fragment\nfn dimmed(",
  ] {
    assert!(wgsl.contains(expected), "missing `{expected}` in:\n{wgsl}");
  }
  for entry in ["corner", "red"] {
    let call = format!("{entry}(");
    let definition = format!("fn {entry}(");
    assert!(
      wgsl
        .lines()
        .all(|line| !line.contains(&call) || line.contains(&definition)),
      "a shader calls the entry `{entry}`:\n{wgsl}"
    );
  }
}

/// Hosts draw vertex inputs with their own vertex buffers, so everything
/// WGSL can take as an entry input stays as written, and flattening honors
/// written locations.
#[test]
fn vertex_inputs_keep_their_locations() {
  let wgsl = compile_shader("vertex_input_locations").unwrap();
  for expected in [
    "fn written(@location(3) corner: vec2f, @location(1) @interpolate(flat, first) id: u32)",
    "@location(5) position: vec2f",
    "@location(2) color: vec4f",
    "fn located(in: Located)",
    "@builtin(vertex_index) index: u32",
    "fn mixed(in: Mixed)",
    "@location(1) easl_vertex_input_1: vec2<f32>",
    "@location(2) easl_vertex_input_2: vec2<f32>",
    "@location(9) easl_vertex_input_9: vec4<f32>",
    "@location(12) easl_vertex_input_12: vec2<f32>",
    "@location(13) easl_vertex_input_13: vec2<f32>",
    "@location(0) corner: vec2f",
    "fn shared_first(s: Shared)",
    "fn shared_second(@location(0) c: vec2f, @location(1) easl_vertex_input_1: vec2<f32>, @location(2) easl_vertex_input_2: vec4<f32>)",
  ] {
    assert!(wgsl.contains(expected), "no `{expected}` in:\n{wgsl}");
  }
}

/// Fragment positions are the raw builtin by default. Compiled for window
/// regions, every fragment entry the program draws with offsets its
/// position by the implicit uniform, whether it takes the position as an
/// argument, a struct field, or a lookup; a fragment entry it doesn't draw
/// with doesn't.
#[test]
fn fragment_positions_are_offset_for_window_regions() {
  let name = "fragment_position_offset";
  assert_compiles(name);
  let plain = compile_shader(name).unwrap();
  assert!(!plain.contains("easl_fragment_position_offset"));

  let path = format!("./data/gpu/{name}.easl");
  let Ok(Ok((_, Ok(mut program)))) =
    load_easl_program_from_file(Path::new(&path))
  else {
    panic!("{name} should load");
  };
  let errors = program.validate_raw_program_with(
    CompilerTarget::WGSL,
    ValidationOptions {
      window_regions: true,
    },
  );
  assert!(errors.is_empty(), "{errors:?}");
  let wgsl = program.compile_to_target(CompilerTarget::WGSL).unwrap();
  fs::write(format!("./out/gpu/{name}_window_regions.wgsl"), &wgsl)
    .expect("Unable to write output file");
  validate_wgsl(name, &wgsl);
  assert_eq!(
    wgsl
      .matches(".x + easl_fragment_position_offset.x)")
      .count(),
    3
  );
  let library = &wgsl[wgsl.find("fn library_frag").unwrap()..];
  assert!(!library[..library.find("\n}").unwrap()].contains("offset"));
}

success_test!(render_located_varyings);
success_test!(interpolate);
success_test!(return_mutable_ref_param);
success_test!(closure_capture_ref_field);
success_test!(ref_field_condition);
success_test!(ref_index_positions);
success_test!(ref_arg_bindings);
success_test!(bitwise_compound_assignment);
success_test!(string_def);
success_test!(overloaded_fn_as_argument);

success_test!(user_fn_calls_generic_helper);
success_test!(inversion);
success_test!(associative);
success_test!(assignment);
success_test!(simple_shader);
success_test!(storage_read_views);
success_test!(bool_bindings);
success_test!(shader_only_bool_uniform);
success_test!(bool_varyings);
success_test!(vertex_data);
success_test!(variadic_vec);
success_test!(let_binding);
success_test!(block);
success_test!(accessor);
success_test!(swizzle);
success_test!(equality);
success_test!(variable);
success_test!(generic_struct);
success_test!(nested_generic_struct);
success_test!(generic_fn);
success_test!(monomorphized_fn);
success_test!(nested_monomorphized_fn);
success_test!(bool_match);
success_test!(int_match);
success_test!(generic_vec);
success_test!(heterogenous_vec_constructor);
success_test!(specialized_vec_constructor);
success_test!(for_loop);
success_test!(while_loop);
success_test!(math);
success_test!(if_macro);
success_test!(thread_macro);
success_test!(when_macro);
success_test!(array);
success_test!(argument_annotation);
success_test!(texture);
success_test!(cast);
success_test!(array_literal);
success_test!(fn_inlining);
success_test!(nested_fn_inlining);
success_test!(reference);
success_test!(generic_identity);
success_test!(shadow);
success_test!(let_in_let);
success_test!(block_in_let);
success_test!(match_in_let);
success_test!(block_in_application);
success_test!(match_in_application);
success_test!(let_in_application);
success_test!(mutating_block_lift);
success_test!(return_in_match);
success_test!(globally_mutating_block_lift);
success_test!(block_purity_filter);
success_test!(matrix);
success_test!(index_vec);
success_test!(index_mat_column);
success_test!(index_mat_assign);
success_test!(block_deexpressionify);
success_test!(block_deexpressionify_2);
success_test!(global_var_effect);
success_test!(array_assignment);
success_test!(variadic_arithmetic);
success_test!(application_in_return);
success_test!(deexpressionify_in_return);
success_test!(enum_generic_option);
success_test!(enum_generic_either);
success_test!(match_enum);
success_test!(match_enum_generic);
success_test!(option_map);
success_test!(swizzle_assignment);
success_test!(swizzle_compound);
success_test!(matrix_compound_native);
success_test!(unbound_dynamic_array_global);
success_test!(either_match);
success_test!(nested_option);
success_test!(enum_of_struct);
success_test!(address_space);
success_test!(monomorphized_name_collision);
success_test!(inlined_fn_name_collision);
success_test!(override_const);
success_test!(shadowed_arg);
success_test!(var_arg);
success_test!(angle_bracket);
success_test!(overload);
success_test!(overload_builtin);
success_test!(trig);
success_test!(any_and_all);
success_test!(vecb);
success_test!(array_literal_access);
success_test!(location_inference);
success_test!(double_monomorphize);
success_test!(complex_monomorphize);
success_test!(nested_user_reference);
success_test!(bind_discard);
success_test!(non_return_if);
success_test!(unused_enum);
success_test!(vector_equality);
success_test!(match_non_name_scrutinee);
success_test!(type_order);
success_test!(nested_let_name_reuse);
success_test!(local_binding_inlining);
success_test!(local_fn);
success_test!(returned_array);
success_test!(returned_array_generic);
success_test!(local_fn_inferred_type);
success_test!(passed_closure);
success_test!(float_match);
success_test!(for_multitype);
success_test!(complex_loops);
success_test!(reserved_wgsl_names);
success_test!(static_array_length);
success_test!(length_alias_gpu);
success_test!(storage_ref_gpu);
success_test!(data_packing_builtins);
success_test!(storage_ref_gpu_fragment);
success_test!(midi_cpu_with_shader);
success_test!(midi_in_shader);
success_test!(builtin_option_in_shader);
success_test!(declared_only_generic_instance);
success_test!(get_midi_note_shader);
success_test!(enum_bool_payload_gpu);
success_test!(audio_only_midi_not_emitted_to_gpu);
success_test!(audio_storage_ref_helper_not_emitted);
success_test!(midi_note_user_struct);
success_test!(dispatch_captured_hof_closure);
success_test!(dispatch_captured_hof_scoped_lambda);
success_test!(dispatch_captured_closure_receiver);
success_test!(dispatch_nested_lambda_outer_capture);
success_test!(audio_captured_closure_receiver);
error_test!(
  fragment_struct_output_invalid_failure,
  CompileErrorKind::Fragment0OutputInvalidType
);
error_test!(
  struct_field_invalid_annotation_failure,
  CompileErrorKind::InvalidStructFieldAnnotation
);
error_test!(
  struct_field_invalid_name_failure,
  CompileErrorKind::ExpectedLeaf
);
error_test!(
  render_located_varyings_mismatch_failure,
  CompileErrorKind::IncompatibleRenderEntryPoints(
    RenderInterfaceMismatch::Types {
      location: 0,
      output: TypeDescription::Struct("vec3f".into()),
      input: TypeDescription::Struct("vec2f".into()),
    }
  )
);
error_test!(
  render_inferred_varyings_mismatch_failure,
  CompileErrorKind::IncompatibleRenderEntryPoints(
    RenderInterfaceMismatch::NotOutput {
      location: 0,
      name: Some("start".into()),
      input: TypeDescription::Struct("vec2f".into()),
    }
  ),
  CompileErrorKind::IncompatibleRenderEntryPoints(
    RenderInterfaceMismatch::NotOutput {
      location: 1,
      name: Some("end".into()),
      input: TypeDescription::Struct("vec2f".into()),
    }
  ),
  CompileErrorKind::IncompatibleRenderEntryPoints(
    RenderInterfaceMismatch::Interpolations {
      location: 0,
      output: "flat-first".into(),
      input: "perspective-center".into(),
    }
  )
);
error_test!(
  into_dynamic_alias_gpu_failure,
  CompileErrorKind::RuntimeSizedLocalInGpuCode
);
error_test!(
  dyn_array_push_gpu_failure,
  CompileErrorKind::RuntimeSizedLocalInGpuCode
);
error_test!(
  dyn_array_concat_gpu_failure,
  CompileErrorKind::RuntimeSizedLocalInGpuCode
);
error_test!(
  dyn_array_reverse_gpu_failure,
  CompileErrorKind::RuntimeSizedLocalInGpuCode
);
error_test!(
  subarray_gpu_failure,
  CompileErrorKind::RuntimeSizedLocalInGpuCode
);
error_test!(
  unused_generic_const_failure,
  CompileErrorKind::UnusedGeneric("C".into())
);
error_test!(
  unused_generic_type_failure,
  CompileErrorKind::UnusedGeneric("U".into())
);
error_test!(
  unused_generic_struct_failure,
  CompileErrorKind::UnusedGeneric("B".into())
);
error_test!(
  unused_generic_enum_failure,
  CompileErrorKind::UnusedGeneric("B".into())
);
success_test!(def_sized_array);
error_test!(
  impure_initializer_failure,
  CompileErrorKind::ImpureInitializer(
    "printed".to_string(),
    "prints".to_string()
  ),
  CompileErrorKind::ImpureInitializer(
    "counted".to_string(),
    "writes `counter`".to_string()
  ),
  CompileErrorKind::ImpureInitializer(
    "loaded".to_string(),
    "reads a file (`load-text`)".to_string()
  ),
  CompileErrorKind::ImpureInitializer(
    "found".to_string(),
    "reads a file (`file-exists?`)".to_string()
  ),
  CompileErrorKind::ImpureInitializer(
    "saved".to_string(),
    "writes a file (`save-text`)".to_string()
  ),
  CompileErrorKind::ImpureInitializer(
    "words".to_string(),
    "reads a file (`load-words`)".to_string()
  ),
  CompileErrorKind::ImpureInitializer(
    "size".to_string(),
    "reads a file (`file-size`)".to_string()
  ),
  CompileErrorKind::ImpureInitializer(
    "saved-words".to_string(),
    "writes a file (`save-words`)".to_string()
  ),
  CompileErrorKind::ImpureInitializer(
    "started".to_string(),
    "reads window or input state".to_string()
  ),
  CompileErrorKind::ImpureInitializer(
    "sent".to_string(),
    "sends MIDI".to_string()
  ),
  CompileErrorKind::ImpureInitializer(
    "knob".to_string(),
    "reads MIDI input".to_string()
  ),
  CompileErrorKind::ImpureInitializer(
    "clock".to_string(),
    "reads the audio clock".to_string()
  ),
  CompileErrorKind::ImpureInitializer(
    "level".to_string(),
    "reads audio input".to_string()
  ),
  CompileErrorKind::ImpureInitializer(
    "input-channels".to_string(),
    "reads audio input".to_string()
  ),
  CompileErrorKind::ImpureInitializer(
    "rate".to_string(),
    "reads the sample rate".to_string()
  ),
  CompileErrorKind::ImpureInitializer(
    "delay".to_string(),
    "reads the sample rate".to_string()
  ),
  CompileErrorKind::ImpureInitializer(
    "device-rate".to_string(),
    "reads the sample rate".to_string()
  ),
  CompileErrorKind::ImpureInitializer(
    "seed".to_string(),
    "reads system entropy".to_string()
  ),
  CompileErrorKind::ImpureInitializer(
    "started-at".to_string(),
    "reads the clock".to_string()
  ),
  CompileErrorKind::ImpureInitializer(
    "started-precisely-at".to_string(),
    "reads the clock".to_string()
  ),
  CompileErrorKind::ImpureInitializer(
    "both".to_string(),
    "prints and writes `counter`".to_string()
  )
);
error_test!(
  array_size_def_failure,
  CompileErrorKind::NonConstantArraySize("called".to_string()),
  CompileErrorKind::NonConstantArraySize("fractional".to_string()),
  CompileErrorKind::NonConstantArraySize("from-float".to_string()),
  CompileErrorKind::NegativeArraySize("negative".to_string(), -2),
  CompileErrorKind::ArraySizeDividesByZero("by-zero".to_string()),
  CompileErrorKind::NonConstantArraySize("counter".to_string())
);
error_test!(
  unbound_array_size_failure,
  CompileErrorKind::UnboundName("max-segment-length".into()),
  CompileErrorKind::UnboundName("ring-spare".into()),
  CompileErrorKind::UnboundName("corner-count".into()),
  CompileErrorKind::UnboundName("total-count".into()),
  CompileErrorKind::UnboundName("missing-size".into()),
  CompileErrorKind::UnboundName("weight-count".into()),
  CompileErrorKind::UnboundName("extra-count".into()),
  CompileErrorKind::UnboundName("result-count".into()),
  CompileErrorKind::UnboundName("local-count".into()),
  CompileErrorKind::UnboundName("fn-arg-count".into()),
  CompileErrorKind::UnboundName("ascribed-count".into())
);
error_test!(
  non_constant_initializer_in_shader_failure,
  CompileErrorKind::NonConstantInitializerInShader("doubled".to_string()),
  CompileErrorKind::NonConstantInitializerInShader("start".to_string()),
  CompileErrorKind::NonConstantInitializerInShader("wave".to_string())
);
success_test!(closure);
success_test!(return_fn);
success_test!(okhsl);
success_test!(bitcast);
/// An application with more arguments than any overload of `+` takes,
/// whose arguments no associative overload accepts, keeps the error that
/// lists the overloads and the arguments as written.
#[test]
fn nary_user_overload_failures() {
  for (name, argument_types) in [
    (
      "nary_user_binary_three_args_failure",
      &["Foo", "Foo", "Foo"][..],
    ),
    ("nary_user_mixed_arity_failure", &["A", "B", "B"]),
    (
      "nary_user_mixed_overload_scalars_failure",
      &["(Fn []: f32)", "f32", "f32"],
    ),
    (
      "nary_mismatched_vector_sizes_failure",
      &["vec2f", "vec3f", "f32"],
    ),
    ("nary_bool_operand_failure", &["vec2f", "bool", "f32"]),
  ] {
    let errors = compile_shader(name).expect_err(name);
    assert!(
      errors.iter().any(|e| matches!(
        e,
        CompileErrorKind::FunctionArgumentTypesIncompatible { args, .. }
          if args.iter().map(|arg| arg.to_string()).eq(
            argument_types.iter().map(|t| t.to_string())
          )
      )),
      "{name}: {errors:?}"
    );
    assert!(
      errors.iter().all(|e| matches!(
        e,
        CompileErrorKind::FunctionArgumentTypesIncompatible { .. }
          | CompileErrorKind::CouldntInferTypes
      )),
      "{name}: {errors:?}"
    );
  }
}
/// A shift takes an integer scalar or vector, and a `u32` amount (a `vecNu`
/// of the same size for a vector); the error names the operands as written.
#[test]
fn shift_operand_failures() {
  for (name, argument_types) in [
    ("shift_i32_amount_failure", &["i32", "i32"]),
    ("shift_signed_vector_amount_failure", &["vec2u", "vec2i"]),
    ("shift_vector_size_mismatch_failure", &["vec2i", "vec3u"]),
    ("shift_float_failure", &["f32", "u32"]),
    ("shift_compound_i32_amount_failure", &["i32", "i32"]),
    (
      "shift_compound_vector_into_scalar_failure",
      &["u32", "vec2u"],
    ),
  ] {
    let errors = compile_shader(name).expect_err(name);
    assert!(
      errors.iter().any(|e| matches!(
        e,
        CompileErrorKind::FunctionArgumentTypesIncompatible { args, .. }
          if args.iter().map(|arg| arg.to_string()).eq(
            argument_types.iter().map(|t| t.to_string())
          )
      )),
      "{name}: {errors:?}"
    );
    assert!(
      errors.iter().all(|e| matches!(
        e,
        CompileErrorKind::FunctionArgumentTypesIncompatible { .. }
          | CompileErrorKind::CouldntInferTypes
          | CompileErrorKind::IncompatibleTypes(..)
      )),
      "{name}: {errors:?}"
    );
  }
}
/// `&&` and `||` take only scalar bools (`&` and `|` are the component-wise
/// forms), `^=` takes only integers, and `&` doesn't mix bools and
/// integers; each error names the operands as written.
#[test]
fn bool_operator_failures() {
  // `&&` has one signature, so a vector operand is a plain mismatch.
  let errors = compile_shader("bool_vector_short_circuit_failure")
    .expect_err("bool_vector_short_circuit_failure");
  assert!(
    errors.iter().any(|e| matches!(
      e,
      CompileErrorKind::IncompatibleTypes(expected, found)
        if expected.to_string() == "bool" && found.to_string() == "vec2b"
    )),
    "bool_vector_short_circuit_failure: {errors:?}"
  );
  for (name, argument_types) in [
    ("bool_xor_assignment_failure", &["bool", "bool"]),
    ("bool_integer_mix_failure", &["bool", "u32"]),
  ] {
    let errors = compile_shader(name).expect_err(name);
    assert!(
      errors.iter().any(|e| matches!(
        e,
        CompileErrorKind::FunctionArgumentTypesIncompatible { args, .. }
          if args.iter().map(|arg| arg.to_string()).eq(
            argument_types.iter().map(|t| t.to_string())
          )
      )),
      "{name}: {errors:?}"
    );
  }
}
success_test!(bool_varying_vertex_index_call);
success_test!(generated_bindings);
/// The compiler's own bindings get the same numbers on every compile:
/// each compile runs on a fresh thread, with fresh hash seeds, so the
/// passes creating them meet them in a different order.
#[test]
fn generated_bindings_every_hash_order() {
  let bindings = || {
    std::thread::spawn(|| {
      let wgsl = compile_shader("generated_bindings").unwrap();
      let mut lines: Vec<String> = wgsl
        .lines()
        .filter(|line| line.starts_with("@group"))
        .map(str::to_string)
        .collect();
      lines.sort();
      lines
    })
    .join()
    .unwrap()
  };
  let first = bindings();
  for attempt in 0..16 {
    assert_eq!(bindings(), first, "attempt {attempt}: bindings differ");
  }
}
success_test!(texture_load_integer_coordinates);
error_test!(
  texture_load_float_coordinates_failure,
  CompileErrorKind::UnsatisfiedTypeConstraint(
    TypeDescription::F32,
    TypeConstraintDescription {
      name: "Integer".into(),
      args: vec![],
    }
  )
);
success_test!(mixed_vec);
success_test!(flowers);
success_test!(enum_type);
success_test!(dispatch_shader_compiled_away);
success_test!(internal_returned_fn);
success_test!(nested_identity_abstraction);
success_test!(generic_constraint_success);
success_test!(return_success);
success_test!(duplicate_defn_success);
success_test!(exp_after_control_flow_success);
success_test!(vec_match_success);
success_test!(illegal_fn_type_match_success);
success_test!(attributes_success);
success_test!(var_initialization_success);
success_test!(var_name_collision_success);
success_test!(compute_success);
success_test!(dpdx_success);
success_test!(discard_success);
success_test!(arg_annotation_success);
success_test!(return_annotation_success);
success_test!(fragment_struct_outputs);
success_test!(local_generic_instance);
success_test!(user_reference_success);
success_test!(ownership_success);
success_test!(unit_literal_in_block);
success_test!(immutable_reference);
success_test!(atomic_type);
success_test!(atomic_store);
success_test!(atomic_load);
success_test!(atomic_ops);
success_test!(atomic_store_array);
success_test!(get_global_invocation_id);
success_test!(get_global_invocation_id_argument);
success_test!(get_global_invocation_id_argument_field);
success_test!(get_global_invocation_id_indirect);
success_test!(inner_fn_scope_type);
success_test!(partial_application);
success_test!(for_dash_var_name);
success_test!(when_discards_final_value);
success_test!(duplicate_enum_compilation);
success_test!(fieldless_enum);
success_test!(higher_order_sdf_ops);
success_test!(higher_order_sdf_ops_closures);
success_test!(block_deshadow);
success_test!(eta_abstracted_local_function);
success_test!(local_sdf_op);
success_test!(vec_negation);
success_test!(compute_success_inferred_workgroup_size);
success_test!(hanging_io_attribute_helper);
success_test!(string_using_functions_ignored);
success_test!(assign_array_in_struct);
success_test!(infix_bitwise);
success_test!(overloaded_hof);
success_test!(builtin_hof_argument);
success_test!(builtin_hof_argument_2);
success_test!(adjacent_let_shadow);
success_test!(noise_hof_nested_capture);
success_test!(hof_nested_capture);
success_test!(hof_tail_position_scope);
success_test!(for_shorthand);
success_test!(var_annotation_shorthand);
success_test!(mutate_var_ref_struct_field);
success_test!(mutate_var_ref_struct_field_indirect);
success_test!(mutable_closure_counter);
success_test!(assign_to_mut_ref_array);
success_test!(pass_const_sized_array);
success_test!(effect_in_array_access);
success_test!(sdf_hofs);
success_test!(deexpressionify_array_assign_with_let);
success_test!(const_sized_array_struct);
success_test!(let_ref_field);
success_test!(global_var_const_size_array);
success_test!(user_const_generic);
success_test!(reduce);
success_test!(generic_reduce);
success_test!(map);
success_test!(fold);
success_test!(atomic_field);
success_test!(return_effect_nonpropagating);
success_test!(const_generic_struct);
success_test!(const_generic_struct_indirect);
success_test!(multiple_callers_of_generic_ref_fn);
success_test!(audio_entry_ignored);
success_test!(mut_ref_struct_multiple_calls);
success_test!(mut_ref_swizzle);
success_test!(ref_swizzle);
success_test!(negate_negative_literal);
// todo!() we don't have a way of handling the case where the user passes a
// swizzle of a variable to a function expecting a mutable argument. Need to
// deexpressionify this into extracting the swizzle as it's own value, then
// replacing the in the original variable after the function call
// success_test!(swizzle_mut_ref);
// todo! this next test fails because we can't use const-generics at the
// expression level, not a horrible limitation since you can get the value \
// via array-length but it would be a nice QoL feature at some point
// success_test!(const_generic_value_usage);

// --- Error tests ---

success_test!(fn_value_struct_definition);
error_test!(
  gpu_dyn_array_return_failure,
  CompileErrorKind::GpuFunctionReturnsRuntimeSizedArray
);
error_test!(
  gpu_dyn_array_param_failure,
  CompileErrorKind::GpuFunctionAcceptsRuntimeSizedArray
);
error_test!(
  gpu_dyn_array_local_failure,
  CompileErrorKind::RuntimeSizedLocalInGpuCode
);
error_test!(
  gpu_dyn_struct_field_failure,
  CompileErrorKind::RuntimeSizedFieldOnGpu
);
error_test!(
  gpu_nested_dyn_array_binding_failure,
  CompileErrorKind::NestedRuntimeSizedArrayBinding
);
error_test!(
  swizzle_argument_type_mismatch_failure,
  CompileErrorKind::IncompatibleTypes(
    TypeStateDescription::Known(TypeDescription::Struct("vec2f".into())),
    TypeStateDescription::Known(TypeDescription::Struct("vec2u".into())),
  ),
  CompileErrorKind::FunctionArgumentTypesIncompatible {
    f: TypeStateDescription::Known(TypeDescription::Function {
      arg_types: vec![(
        TypeStateDescription::Known(TypeDescription::Struct("vec2u".into())),
        vec![],
      )],
      return_type: Box::new(TypeStateDescription::Known(TypeDescription::U32)),
    }),
    args: vec![TypeStateDescription::Known(TypeDescription::Struct(
      "vec2f".into()
    ))],
  }
);
error_test!(
  generic_constraint_failure,
  CompileErrorKind::FunctionArgumentTypesIncompatible {
    f: TypeStateDescription::Known(TypeDescription::Function {
      arg_types: vec![(
        TypeStateDescription::Known(TypeDescription::Bool),
        vec![TypeConstraintDescription {
          name: "Scalar".into(),
          args: vec![]
        }],
      )],
      return_type: Box::new(TypeStateDescription::Known(
        TypeDescription::Struct("(TwoOf bool)".into())
      )),
    }),
    args: vec![TypeStateDescription::Known(TypeDescription::Bool)],
  }
);
error_test!(
  return_failure,
  CompileErrorKind::IncompatibleTypes(
    TypeStateDescription::Known(TypeDescription::U32),
    TypeStateDescription::Known(TypeDescription::F32),
  )
);
error_test!(
  duplicate_defn_failure_duplicate,
  CompileErrorKind::DuplicateFunctionSignature("f".into())
);
error_test!(
  duplicate_defn_failure_builtin,
  CompileErrorKind::FunctionSignatureConflictsWithBuiltin("or".into())
);
error_test!(
  exp_after_control_flow_failure,
  CompileErrorKind::ExpressionAfterControlFlow("break".into())
);
error_test!(
  underscore_name_failure,
  CompileErrorKind::WildcardOutsidePattern
);
error_test!(vec_match_failure, CompileErrorKind::InvalidMatchPattern);
// A `match` choosing between two builtins (`+` / `-`) is a function value
// dispatched at runtime; both branches must survive.
success_test!(fn_value_builtin_merge);
success_test!(fn_value_global_var);
error_test!(
  attributes_failure_group_only,
  CompileErrorKind::GroupMissingBinding
);
error_test!(
  attributes_failure_binding_only,
  CompileErrorKind::BindingMissingGroup
);
error_test!(
  attributes_failure_no_address,
  CompileErrorKind::NeedAddressAnnotation
);
error_test!(
  attributes_failure_local_binding,
  CompileErrorKind::DisallowedGroupAndBinding(VariableAddressSpace::Local)
);
error_test!(
  var_initialization_failure_uniform,
  CompileErrorKind::DisallowedInitializationValue(
    VariableAddressSpace::Uniform
  )
);
error_test!(
  unsized_array_in_uniform,
  CompileErrorKind::UnsizedArrayInUniform
);
error_test!(
  gpu_dyn_struct_binding_failure,
  CompileErrorKind::RuntimeSizedFieldInBinding
);
error_test!(
  declared_nested_binding_failure,
  CompileErrorKind::NestedRuntimeSizedArrayBinding
);
success_test!(cpu_only_nested_runtime_sized_var);
error_test!(
  default_var_initializer_failure,
  CompileErrorKind::DisallowedInitializationValue(
    VariableAddressSpace::StorageReadWrite
  )
);
// The ref-arg aliasing rule (`validate_ref_arg_aliasing`): overlapping
// lvalues may not reach two reference params when either is mutable.
// The allowed disjoint shapes are pinned by the `disjoint_ref_args_swap`
// cpu test.
error_test!(
  aliased_ref_args_flat_failure,
  CompileErrorKind::AliasedRefArgs("x".to_string())
);
error_test!(
  aliased_ref_args_heap_failure,
  CompileErrorKind::AliasedRefArgs("x".to_string())
);
error_test!(
  aliased_ref_args_element_failure,
  CompileErrorKind::AliasedRefArgs("xs".to_string())
);
error_test!(
  gpu_dynamic_key_failure,
  CompileErrorKind::CPUExclusiveTypeInGPUEntryPoint("String".to_string())
);
// The ref-capture rules: closures may never capture a mutable reference
// argument, and closures capturing any reference argument may not
// escape the call (returns and host sinks; see
// `Program::validate_ref_captures`). The allowed local-helper shapes
// are pinned by the `local_ref_capture_helper` / `ref_capture_hof_arg`
// cpu tests.
error_test!(
  closure_captures_mut_ref_failure,
  CompileErrorKind::ClosureCapturesMutableRefArg("out".to_string())
);
error_test!(
  escaping_closure_captures_ref_failure,
  CompileErrorKind::EscapingClosureCapturesRefArg("data".to_string())
);
error_test!(
  escaping_closure_captures_ref_let_failure,
  CompileErrorKind::EscapingClosureCapturesRefArg("data".to_string())
);
error_test!(
  escaping_closure_captures_ref_nested_failure,
  CompileErrorKind::EscapingClosureCapturesRefArg("data".to_string())
);
error_test!(
  escaping_closure_captures_ref_call_failure,
  CompileErrorKind::EscapingClosureCapturesRefArg("data".to_string())
);
error_test!(
  builtin_function_value_failure,
  CompileErrorKind::BuiltinFunctionRedefinition("length".into()),
  CompileErrorKind::BuiltinFunctionRedefinition("sin".into()),
  CompileErrorKind::BuiltinFunctionRedefinition("step".into())
);
error_test!(
  invalid_enum_variant_failure,
  CompileErrorKind::InvalidEnumVariant
);
error_test!(
  variant_pattern_arity_failure,
  CompileErrorKind::VariantPatternValueCount("Pitch".into(), 2, 1)
);
error_test!(
  bool_entry_io_failure,
  CompileErrorKind::FragmentBoolOutput,
  CompileErrorKind::FragmentMustHaveLocation0Output,
  CompileErrorKind::NonFlatIntegerInterpolation("linear-center".into())
);
error_test!(
  escaping_closure_captures_ref_two_level_failure,
  CompileErrorKind::EscapingClosureCapturesRefArg("wavetable".to_string())
);
success_test!(unused_bool_var);
error_test!(
  external_local_var_failure,
  CompileErrorKind::ExternalLocalVar
);
error_test!(
  audio_time_outside_audio_failure,
  CompileErrorKind::AudioInfoOutsideAudio("audio-time".to_string())
);
error_test!(
  looped_audio_time_in_shader_failure,
  CompileErrorKind::AudioInfoOutsideAudio("audio-time".to_string())
);
error_test!(
  audio_input_outside_audio_failure,
  CompileErrorKind::AudioInfoOutsideAudio("audio-input".to_string()),
  CompileErrorKind::AudioInfoOutsideAudio("audio-input".to_string()),
  CompileErrorKind::AudioInfoOutsideAudio("audio-input".to_string()),
  CompileErrorKind::AudioInfoOutsideAudio(
    "audio-input-channel-count".to_string()
  )
);
error_test!(
  easl_reserved_name_failure,
  CompileErrorKind::EaslReservedName("easl_audio_time".to_string())
);
error_test!(
  easl_reserved_local_failure,
  CompileErrorKind::EaslReservedName("easl-sample_rate".to_string())
);
// The audio-closure emission pins: functions whose compilation would
// reference CPU-only closure-scope types — HoF specializations over
// dyn-capturing closures, nested audio clones — must be excluded from
// WGSL output (`type_makes_struct_cpu_only` signature gates plus
// usage-based emission; see each .easl header), leaving a module naga
// validates.
success_test!(audio_closure_plus_overload);
success_test!(audio_closure_chain_dyn_capture);
success_test!(audio_closure_ref_arg_struct_capture);

/// Pins the "easl as a WGSL library" contract: plain user-written
/// functions emit to WGSL even when no shader entry point reaches them
/// (here `scale-brightness` is only called from CPU code), so external
/// WGSL can call them.
#[test]
fn exported_helper_emitted() {
  let wgsl = compile_shader("exported_helper").unwrap_or_else(|errors| {
    panic!("exported_helper.easl failed to compile: {errors:?}")
  });
  validate_wgsl("exported_helper", &wgsl);
  assert!(
    wgsl.contains("fn scale_brightness"),
    "user-written helper missing from emitted WGSL:\n{wgsl}"
  );
}
/// The library contract extends to `@ref`-taking user functions via
/// their reference-monomorphization variants: the ref-mono pass is a
/// rename-family (the original is dropped from the registry), so the
/// function-space pointer variant keeps `directly_user_written` and
/// emits — and closure emission carries it along wherever a user-written
/// caller needs it. Pins the problem.easl dangling-reference bug.
#[test]
fn ref_helper_variant_emitted() {
  let wgsl = compile_shader("user_fn_calls_ref_helper").unwrap_or_else(|e| {
    panic!("user_fn_calls_ref_helper failed to compile: {e:?}")
  });
  validate_wgsl("user_fn_calls_ref_helper", &wgsl);
  assert!(
    wgsl.contains("fn env_level_function"),
    "ref-variant of user-written helper missing from emitted WGSL:\n{wgsl}"
  );
  assert!(
    wgsl.contains("fn sample_voice"),
    "user-written caller missing from emitted WGSL:\n{wgsl}"
  );
}

error_test!(
  audio_time_in_constructor_failure,
  CompileErrorKind::AudioInfoOutsideAudio("audio-time".to_string())
);
// Context-exclusivity holes in the fragmented validation system, pinned
// ahead of the unified context-exclusivity pass (see each .easl header
// for the pre-unification failure mode):
error_test!(
  fragment_exclusive_in_cpu_failure,
  CompileErrorKind::FragmentExclusiveFunctionOutsideFragment("dpdx".into())
);
error_test!(
  fragment_exclusive_in_audio_failure,
  CompileErrorKind::FragmentExclusiveFunctionOutsideFragment("dpdx".into())
);
error_test!(
  fragment_exclusive_in_frame_closure_failure,
  CompileErrorKind::FragmentExclusiveFunctionOutsideFragment("dpdx".into())
);
error_test!(
  vertex_index_in_frame_closure_failure,
  CompileErrorKind::InvalidBuiltinForEntryPoint(
    "vertex-index".into(),
    InputOrOutput::Input,
    "cpu".into(),
  )
);
error_test!(
  audio_entry_with_argument_failure,
  CompileErrorKind::AudioEntryHasWrongArgumentTypes
);
error_test!(
  storage_write_in_vertex_shader_failure,
  CompileErrorKind::StorageWriteInVertexShader("x".to_string())
);
error_test!(
  storage_read_in_vertex_written_in_fragment_failure,
  CompileErrorKind::StorageReadInVertexWrittenInFragment("counts".to_string())
);
error_test!(
  vertex_data_unsupported_type_failure,
  CompileErrorKind::EntryInputOrOutputMustBeScalarOrStruct(
    InputOrOutput::Input
  )
);
error_test!(
  vertex_data_too_many_attributes_failure,
  CompileErrorKind::TooManyVertexAttributes(17)
);
error_test!(
  vertex_location_overlap_failure,
  CompileErrorKind::OverlappingVertexLocations(0),
  CompileErrorKind::OverlappingVertexLocations(2),
  CompileErrorKind::OverlappingVertexLocations(4)
);
error_test!(
  vertex_location_out_of_range_failure,
  CompileErrorKind::VertexLocationOutOfRange(16)
);
error_test!(
  draw_data_not_gpu_array_failure,
  CompileErrorKind::DrawDataNotGpuArray
);
error_test!(
  vertex_data_count_mismatch_failure,
  CompileErrorKind::VertexDataCountMismatch("data-vert".to_string(), 1, 0),
  CompileErrorKind::VertexDataCountMismatch("plain-vert".to_string(), 0, 1)
);
error_test!(
  vertex_data_type_mismatch_failure,
  CompileErrorKind::VertexDataTypeMismatch(
    TypeDescription::Struct("vec2f".to_string()),
    TypeDescription::Struct("vec4f".to_string())
  )
);
error_test!(
  draw_writes_its_data_failure,
  CompileErrorKind::DrawWritesItsData("corners".to_string())
);
error_test!(
  print_in_audio_failure,
  CompileErrorKind::CPUExclusiveFunctionInAudioFunction("print".to_string())
);
error_test!(
  discard_in_cpu_failure,
  CompileErrorKind::DiscardOutsideFragment
);
error_test!(
  into_ambiguous_failure,
  CompileErrorKind::AmbiguousOverload("into".into())
);
error_test!(
  var_initialization_failure_storage,
  CompileErrorKind::DisallowedInitializationValue(
    VariableAddressSpace::StorageRead
  )
);
error_test!(
  module_use_annotation_private_failure,
  CompileErrorKind::UnboundName("secret".into())
);
error_test!(
  use_annotation_on_defn_failure,
  CompileErrorKind::InvalidAnnotation(
    "`@use` only applies to `mod` forms".into()
  )
);
error_test!(
  var_name_collision_failure_def,
  CompileErrorKind::NameCollision("a".into())
);
error_test!(
  var_name_collision_failure_defn,
  CompileErrorKind::NameCollision("a".into())
);
error_test!(
  compute_failure_workgroup_on_fragment,
  CompileErrorKind::WorkgroupSizeAnnotationOnInvalidEntry
);
error_test!(
  dpdx_failure,
  CompileErrorKind::FragmentExclusiveFunctionOutsideFragment("dpdx".into()),
  CompileErrorKind::FragmentExclusiveFunctionOutsideFragment("dpdy".into()),
);
error_test!(
  discard_failure_args,
  CompileErrorKind::BuiltInOperatorTakesNoArguments("discard".into())
);
error_test!(
  discard_failure_vertex,
  CompileErrorKind::UnboundName("discard".into())
);
error_test!(
  discard_failure_vertex_helper,
  CompileErrorKind::DiscardOutsideFragment
);
error_test!(
  arg_annotation_failure_wrong_type,
  CompileErrorKind::InvalidBuiltinType("front-facing".into())
);
error_test!(
  arg_annotation_failure_duplicate,
  CompileErrorKind::DuplicateBuiltinAttribute(
    InputOrOutput::Input,
    "front-facing".into(),
  )
);
error_test!(
  arg_annotation_failure_wrong_entry,
  CompileErrorKind::InvalidBuiltinForEntryPoint(
    "front-facing".into(),
    InputOrOutput::Input,
    "vertex".into(),
  )
);
error_test!(
  arg_annotation_failure_non_entry,
  CompileErrorKind::IOAttributesOnNonEntry
);
error_test!(
  arg_annotation_failure_invalid_singular,
  CompileErrorKind::InvalidArgumentAnnotation
);
error_test!(
  arg_annotation_failure_invalid_map,
  CompileErrorKind::InvalidArgumentAnnotation
);
error_test!(
  return_annotation_failure_non_entry,
  CompileErrorKind::IOAttributesOnNonEntry
);
error_test!(
  audio_entry_annotation_failure,
  CompileErrorKind::IOAttributesOnNonEntry
);
error_test!(
  return_annotation_failure_invalid,
  CompileErrorKind::InvalidReturnAnnotations
);
error_test!(
  user_reference_failure_workgroup,
  CompileErrorKind::PassedReferenceFromInvalidAddressSpace(
    VariableAddressSpace::Workgroup
  )
);
error_test!(
  user_reference_failure_storage_element_mutable,
  CompileErrorKind::PassedReferenceFromInvalidAddressSpace(
    VariableAddressSpace::StorageReadWrite
  ),
);
error_test!(
  user_reference_failure_handle,
  CompileErrorKind::PassedReferenceFromInvalidAddressSpace(
    VariableAddressSpace::Handle
  )
);
error_test!(
  user_reference_failure_immutable,
  CompileErrorKind::ImmutableOwnedPassedAsMutableReference
);
error_test!(
  ownership_failure_let_immutable,
  CompileErrorKind::ImmutableOwnedPassedAsMutableReference
);
error_test!(
  ownership_failure_ref_immutable,
  CompileErrorKind::ReferenceMustBeMutable
);
error_test!(
  ownership_failure_owned_immutable,
  CompileErrorKind::ImmutableOwnedPassedAsMutableReference
);
error_test!(
  captured_immutable_mutable_ref_failure,
  CompileErrorKind::ImmutableOwnedPassedAsMutableReference
);
error_test!(duplicate_field, CompileErrorKind::DuplicateStructFieldName);
error_test!(
  duplicate_variant_simple,
  CompileErrorKind::DuplicateEnumVariantName
);
error_test!(
  duplicate_variant_with_data,
  CompileErrorKind::DuplicateEnumVariantName
);
success_test!(fn_value_enum_definition);

error_test!(reserved_name_struct_struct, CompileErrorKind::InvalidName);
error_test!(reserved_name_struct_defn, CompileErrorKind::InvalidName);
error_test!(reserved_name_struct_def, CompileErrorKind::InvalidName);
error_test!(reserved_name_field_def, CompileErrorKind::InvalidName);
error_test!(reserved_name_fn_defn, CompileErrorKind::InvalidName);
error_test!(reserved_name_fn_enum, CompileErrorKind::InvalidName);
error_test!(reserved_name_fn_struct, CompileErrorKind::InvalidName);
error_test!(reserved_name_fn_number, CompileErrorKind::InvalidName);
error_test!(reserved_name_fn_let, CompileErrorKind::InvalidName);
error_test!(reserved_name_fn_match, CompileErrorKind::InvalidName);
error_test!(reserved_name_fn_if, CompileErrorKind::InvalidName);
error_test!(reserved_name_fn_when, CompileErrorKind::InvalidName);
error_test!(reserved_name_fn_return, CompileErrorKind::InvalidName);
error_test!(reserved_name_fn_break, CompileErrorKind::InvalidName);
error_test!(reserved_name_fn_continue, CompileErrorKind::InvalidName);
error_test!(reserved_name_let_defn, CompileErrorKind::InvalidName);
error_test!(
  invalid_name_tilde,
  CompileErrorKind::FunctionSignatureNotSquareBrackets
);
error_test!(invalid_name_dot, CompileErrorKind::InvalidName);
error_test!(invalid_name_leading_number, CompileErrorKind::InvalidName);
error_test!(
  render_setting_in_fragment,
  CompileErrorKind::CPUExclusiveFunctionInGPUEntryPoint(
    "set-blend".to_string()
  )
);
error_test!(
  midi_out_in_fragment,
  CompileErrorKind::CPUExclusiveFunctionInGPUEntryPoint(
    "send-midi-note-on".to_string()
  )
);
error_test!(
  audio_batch_size_in_audio_failure,
  CompileErrorKind::CPUExclusiveFunctionInAudioFunction(
    "set-audio-batch-size".to_string()
  )
);
error_test!(
  unix_time_in_shader_failure,
  CompileErrorKind::CPUExclusiveFunctionInGPUEntryPoint(
    "unix-time".to_string()
  ),
  CompileErrorKind::CPUExclusiveFunctionInGPUEntryPoint(
    "precise-unix-time".to_string()
  )
);
error_test!(
  cpu_entry_arguments_failure,
  CompileErrorKind::CpuEntryHasArguments
);
error_test!(
  annotated_lambda_parameter_failure,
  CompileErrorKind::AnnotatedLambdaParameter
);
error_test!(
  system_entropy_outside_main_failure,
  CompileErrorKind::CPUExclusiveFunctionInAudioFunction(
    "system-entropy".to_string()
  ),
  CompileErrorKind::CPUExclusiveFunctionInGPUEntryPoint(
    "system-entropy".to_string()
  )
);
error_test!(
  midi_sysex_in_audio,
  CompileErrorKind::CPUExclusiveFunctionInAudioFunction(
    "send-midi-sysex".to_string()
  )
);
error_test!(
  dispatch_in_fragment,
  CompileErrorKind::CPUExclusiveFunctionInGPUEntryPoint(
    "dispatch-render-shaders".to_string()
  )
);
error_test!(
  uniform_write_failure,
  CompileErrorKind::IllegalAddressSpaceGpuWrite(
    "x".to_string(),
    VariableAddressSpace::Uniform
  )
);
error_test!(
  indirect_uniform_write_failure,
  CompileErrorKind::IllegalAddressSpaceGpuWrite(
    "x".to_string(),
    VariableAddressSpace::Uniform
  )
);
error_test!(
  reference_uniform_write_failure,
  CompileErrorKind::IllegalAddressSpaceGpuWrite(
    "x".to_string(),
    VariableAddressSpace::Uniform
  )
);
error_test!(
  nested_texture_or_sampler_failure,
  CompileErrorKind::NestedTextureOrSampler("[3: (Texture2D f32)]".to_string()),
  CompileErrorKind::NestedTextureOrSampler("Material".to_string()),
  CompileErrorKind::NestedTextureOrSampler("Layer".to_string()),
  CompileErrorKind::NestedTextureOrSampler("[3: (Texture2D f32)]".to_string())
);
error_test!(
  integer_literal_out_of_range_failure,
  CompileErrorKind::IntegerLiteralOutOfRange(-1, "u32".to_string()),
  CompileErrorKind::IntegerLiteralOutOfRange(5000000000, "u32".to_string()),
  CompileErrorKind::IntegerLiteralOutOfRange(-3000000000, "i32".to_string())
);
error_test!(
  workgroup_size_dispatch_failure,
  CompileErrorKind::NonConstantWorkgroupSize,
  CompileErrorKind::WorkgroupSizeOutOfRange("512x1x1".to_string()),
  CompileErrorKind::WorkgroupSizeOutOfRange("16x16x2".to_string())
);
error_test!(
  workgroup_size_annotation_out_of_range_failure,
  CompileErrorKind::WorkgroupSizeOutOfRange("512x1x1".to_string())
);
error_test!(
  workgroup_size_outside_compute_failure,
  CompileErrorKind::WorkgroupSizeOutsideCompute
);
error_test!(
  enum_string_payload_on_gpu_failure,
  CompileErrorKind::CPUExclusiveTypeInGPUEntryPoint("String".to_string())
);
error_test!(
  enum_equality_incomparable_failure,
  CompileErrorKind::IncomparableEnum(
    "Shape".to_string(),
    "At".to_string(),
    "Point".to_string()
  )
);
error_test!(
  type_dependency_cycle_failure,
  CompileErrorKind::TypeDependencyCycle(vec![
    "Node".to_string(),
    "Edge".to_string(),
    "Node".to_string()
  ]),
  CompileErrorKind::TypeDependencyCycle(vec![
    "Tree".to_string(),
    "Tree".to_string()
  ])
);
error_test!(
  cyclic_definitions_failure,
  CompileErrorKind::CyclicTopLevelDefinitions(vec![
    "a".to_string(),
    "b".to_string(),
    "a".to_string()
  ]),
  CompileErrorKind::CyclicTopLevelDefinitions(vec![
    "d".to_string(),
    "d".to_string()
  ]),
  CompileErrorKind::CyclicTopLevelDefinitions(vec![
    "e".to_string(),
    "f".to_string(),
    "e".to_string()
  ])
);
error_test!(
  dispatched_read_only_write_failure,
  CompileErrorKind::IllegalAddressSpaceGpuWrite(
    "paths".to_string(),
    VariableAddressSpace::StorageRead
  ),
  CompileErrorKind::IllegalAddressSpaceGpuWrite(
    "u".to_string(),
    VariableAddressSpace::Uniform
  ),
  CompileErrorKind::IllegalAddressSpaceGpuWrite(
    "s".to_string(),
    VariableAddressSpace::StorageRead
  )
);
error_test!(
  atomic_type_failure,
  CompileErrorKind::UnsatisfiedTypeConstraint(
    TypeDescription::F32,
    TypeConstraintDescription {
      name: "Integer".into(),
      args: vec![]
    }
  )
);

error_test!(
  get_global_invocation_id_failure,
  CompileErrorKind::InvalidBuiltinForEntryPoint(
    "global-invocation-id".into(),
    InputOrOutput::Input,
    "fragment".into(),
  )
);

success_test!(dispatch_shader_unread_vertex_output);

error_test!(
  dispatch_shader_compiled_away_failure_too_many_inputs,
  CompileErrorKind::IncompatibleRenderEntryPoints(
    RenderInterfaceMismatch::NotOutput {
      location: 0,
      name: Some("x".into()),
      input: TypeDescription::F32,
    }
  )
);

error_test!(
  array_zero_arg_failure,
  CompileErrorKind::ArrayLookupInvalidArity(0)
);

error_test!(
  bind_group_collision,
  CompileErrorKind::BindGroupCollision("a".to_string(), "b".to_string())
);

error_test!(
  atomic_binding_failure,
  CompileErrorKind::CantBindNonConstructible
);

error_test!(
  string_usage_failure,
  CompileErrorKind::CPUExclusiveTypeInGPUEntryPoint("String".to_string())
);

error_test!(
  var_mutated_after_closed,
  CompileErrorKind::UseOfVariableCapturedByLetClosure("x".to_string()),
  CompileErrorKind::CapturedVariablePassedAsMutableReference("x".to_string())
);

error_test!(
  var_double_mutably_closed,
  CompileErrorKind::MutableCaptureAfterCapture("x".to_string()),
);

error_test!(
  var_used_after_mutably_closed,
  CompileErrorKind::UseOfVariableCapturedByLetClosure("x".to_string()),
);
error_test!(
  parse_unreadable_type_failure,
  CompileErrorKind::UnsatisfiedTypeConstraint(
    TypeDescription::Function {
      arg_types: vec![],
      return_type: Box::new(TypeStateDescription::Known(TypeDescription::F32)),
    },
    TypeConstraintDescription {
      name: "Serializable".into(),
      args: vec![]
    }
  ),
  CompileErrorKind::UnsatisfiedTypeConstraint(
    TypeDescription::Skolem("T".into()),
    TypeConstraintDescription {
      name: "Serializable".into(),
      args: vec![]
    }
  )
);
error_test!(
  closure_scope_string_on_gpu_failure,
  CompileErrorKind::CPUExclusiveTypeInGPUEntryPoint("String".into())
);
error_test!(
  closure_scope_runtime_sized_on_gpu_failure,
  CompileErrorKind::RuntimeSizedLocalInGpuCode
);
error_test!(
  captured_runtime_sized_local_failure,
  CompileErrorKind::RuntimeSizedLocalInGpuCode
);
error_test!(
  dataless_runtime_sized_array_failure,
  CompileErrorKind::RuntimeSizedArrayOfDatalessValues("Empty".into())
);
error_test!(
  global_ref_alias_failure,
  CompileErrorKind::AliasedGlobalRefArg(
    "reads-global".to_string(),
    "read-after-write".to_string()
  ),
  CompileErrorKind::AliasedGlobalRefArg(
    "writes-global".to_string(),
    "write-other".to_string()
  ),
  CompileErrorKind::AliasedGlobalRefArg(
    "immutable-ref".to_string(),
    "read-while-writing".to_string()
  ),
  CompileErrorKind::AliasedGlobalRefArg(
    "transitive".to_string(),
    "write-then-peek".to_string()
  ),
  CompileErrorKind::AliasedGlobalRefArg(
    "whole-length".to_string(),
    "grow".to_string()
  ),
  CompileErrorKind::AliasedGlobalRefArg(
    "closure-arg".to_string(),
    "with-row".to_string()
  ),
  CompileErrorKind::AliasedGlobalRefArg(
    "settings".to_string(),
    "bump-count".to_string()
  ),
  CompileErrorKind::AliasedGlobalRefArg(
    "drawn".to_string(),
    "draw-row".to_string()
  )
);
error_test!(
  call_scoped_closure_aliasing_failure,
  CompileErrorKind::CapturedVariableAliasedInCall("count".to_string()),
  CompileErrorKind::CapturedVariableAliasedInCall("total".to_string()),
  CompileErrorKind::CaptureAfterMutableCapture("count".to_string()),
  CompileErrorKind::MutableCaptureAfterCapture("count".to_string())
);
error_test!(
  kept_closure_capture_failure,
  CompileErrorKind::UseOfMutablyCapturedVariable("count".to_string()),
  CompileErrorKind::CapturedVariablePassedAsMutableReference(
    "count".to_string()
  )
);
error_test!(
  kept_closure_ref_capture_failure,
  CompileErrorKind::ClosureCapturesMutableRefArg("total".to_string())
);

error_test!(
  non_constructible_binding,
  CompileErrorKind::CantBindNonConstructible
);
error_test!(
  unresolved_const_generic_failure,
  CompileErrorKind::CouldntInferTypes
);
error_test!(
  bitcast_failure,
  CompileErrorKind::UnsatisfiedTypeConstraint(
    TypeDescription::Struct("vec4u".into()),
    TypeConstraintDescription {
      name: "Scalar".into(),
      args: vec![],
    }
  )
);

success_test!(gpu_window_info);
success_test!(early_return_unit);
success_test!(elided_bindings);
// First-class function values (see CLAUDE.md).
success_test!(fn_value_compute);
success_test!(fn_value_uncalled_array_hof);
success_test!(fn_value_union_signature_collision);
success_test!(fn_value_multi_member_set);
success_test!(fn_value_const_generic_array);
success_test!(fn_value_scoped_member_gpu);
success_test!(fn_value_nested_union_gpu);
success_test!(fn_value_returned_closure_hof);
success_test!(fn_value_nested_single_variant_union);
success_test!(fn_value_overloaded_array_hof);
success_test!(fn_value_nested_merge);
error_test!(
  fn_value_recursive_failure,
  CompileErrorKind::RecursiveFunctionValue
);
error_test!(
  fn_value_local_higher_order_member_failure,
  CompileErrorKind::UnsupportedFunctionValueSignature
);
error_test!(
  fn_value_lent_closure_alias_failure,
  CompileErrorKind::AliasedRefArgs("c".into())
);
error_test!(
  fn_value_stored_fn_to_hof_param_failure,
  CompileErrorKind::StoredFunctionToHigherOrderParameter
);
error_test!(
  copied_stateful_closure_let_failure,
  CompileErrorKind::CopiedStatefulClosure("f".into())
);
error_test!(
  lambda_break_escapes_failure,
  CompileErrorKind::BreakOutsideLoop
);
error_test!(
  copied_stateful_closure_generic_failure,
  CompileErrorKind::CopiedStatefulClosure("c".into())
);
error_test!(
  copied_stateful_closure_array_element_failure,
  CompileErrorKind::CopiedStatefulClosure("cs".into())
);
error_test!(
  copied_stateful_closure_hof_param_failure,
  CompileErrorKind::CopiedStatefulClosure("f".into())
);
error_test!(
  stored_stateful_closures_captured_twice_failure,
  CompileErrorKind::CopiedStatefulClosure("counters".into())
);
error_test!(
  match_on_struct_failure,
  CompileErrorKind::CantMatchOnType("P".into())
);
error_test!(
  match_on_array_failure,
  CompileErrorKind::CantMatchOnType("[2: u32]".into())
);
error_test!(
  match_on_string_failure,
  CompileErrorKind::CantMatchOnType("String".into())
);
error_test!(
  copied_stateful_closure_captured_failure,
  CompileErrorKind::CopiedStatefulClosure("c".into())
);
error_test!(
  copied_stateful_closure_stored_call_failure,
  CompileErrorKind::CopiedStatefulClosure("c".into())
);
error_test!(
  copied_stateful_closure_by_value_failure,
  CompileErrorKind::CopiedStatefulClosure("bank".into())
);
error_test!(
  copied_stateful_closure_struct_failure,
  CompileErrorKind::CopiedStatefulClosure("h".into())
);
error_test!(
  copied_stateful_closure_match_payload_failure,
  CompileErrorKind::CopiedStatefulClosure("f".into())
);
error_test!(
  copied_stateful_closure_loop_failure,
  CompileErrorKind::CopiedStatefulClosure("c".into())
);
error_test!(
  copied_stateful_closure_frame_closure_failure,
  CompileErrorKind::CopiedStatefulClosure("osc".into())
);
error_test!(
  copied_stateful_closure_audio_entry_failure,
  CompileErrorKind::CopiedStatefulClosure("osc".into())
);
success_test!(dispatched_captured_closure_bool);
error_test!(
  audio_handoff_then_main_use_failure,
  CompileErrorKind::CopiedStatefulClosure("osc".into())
);
error_test!(
  fn_value_dynamic_start_audio_failure,
  CompileErrorKind::DynamicFunctionValueNotAllowedHere("start-audio".into())
);
error_test!(
  fn_value_captured_stateful_array_failure,
  CompileErrorKind::PassedReferenceFromInvalidAddressSpace(
    VariableAddressSpace::StorageReadWrite
  )
);
error_test!(
  fn_value_ref_capture_escape_struct_failure,
  CompileErrorKind::EscapingClosureCapturesRefArg("x".into())
);
error_test!(
  fn_value_ref_capture_escape_array_failure,
  CompileErrorKind::EscapingClosureCapturesRefArg("x".into())
);
error_test!(
  fn_value_ref_capture_escape_global_failure,
  CompileErrorKind::EscapingClosureCapturesRefArg("x".into())
);
error_test!(
  closure_state_alias_failure,
  CompileErrorKind::AliasedRefArgs("c".into())
);
error_test!(
  fn_value_closure_state_alias_failure,
  CompileErrorKind::AliasedRefArgs("cs".into())
);
error_test!(
  fn_value_match_payload_immutable_ref_failure,
  CompileErrorKind::ClosureMutationThroughImmutableRef("v".into())
);
success_test!(const_generic_map_specialization);
success_test!(hof_closure_factory_arg_gpu);
success_test!(fn_value_overloaded_callee);
success_test!(fn_value_single_member_fragment);
success_test!(fn_value_mixed_signature_fields);
success_test!(fn_value_mixed_signature_assignment);
success_test!(nested_lambda_scope_temporary_gpu);
success_test!(lambda_return_fragment);
success_test!(lambda_discard_fragment);
success_test!(cpu_only_local_plain_field);
success_test!(let_bound_storage_array);
error_test!(
  compound_mat_divide_invalid,
  CompileErrorKind::FunctionArgumentTypesIncompatible {
    f: TypeStateDescription::OneOf(vec![
      TypeDescription::Function {
        arg_types: vec![
          (
            TypeStateDescription::Unknown,
            vec![TypeConstraintDescription {
              name: "Scalar".into(),
              args: vec![]
            }]
          ),
          (
            TypeStateDescription::Unknown,
            vec![TypeConstraintDescription {
              name: "Scalar".into(),
              args: vec![]
            }]
          ),
        ],
        return_type: Box::new(TypeStateDescription::Known(
          TypeDescription::Unit
        )),
      },
      TypeDescription::Function {
        arg_types: vec![
          (
            TypeStateDescription::Known(TypeDescription::Struct(
              "(vec2 ?)".into()
            )),
            vec![]
          ),
          (
            TypeStateDescription::Unknown,
            vec![TypeConstraintDescription {
              name: "Scalar".into(),
              args: vec![]
            }]
          ),
        ],
        return_type: Box::new(TypeStateDescription::Known(
          TypeDescription::Unit
        )),
      },
      TypeDescription::Function {
        arg_types: vec![
          (
            TypeStateDescription::Known(TypeDescription::Struct(
              "(vec3 ?)".into()
            )),
            vec![]
          ),
          (
            TypeStateDescription::Unknown,
            vec![TypeConstraintDescription {
              name: "Scalar".into(),
              args: vec![]
            }]
          ),
        ],
        return_type: Box::new(TypeStateDescription::Known(
          TypeDescription::Unit
        )),
      },
      TypeDescription::Function {
        arg_types: vec![
          (
            TypeStateDescription::Known(TypeDescription::Struct(
              "(vec4 ?)".into()
            )),
            vec![]
          ),
          (
            TypeStateDescription::Unknown,
            vec![TypeConstraintDescription {
              name: "Scalar".into(),
              args: vec![]
            }]
          ),
        ],
        return_type: Box::new(TypeStateDescription::Known(
          TypeDescription::Unit
        )),
      },
    ]),
    args: vec![
      TypeStateDescription::Known(TypeDescription::Struct("mat2x2f".into())),
      TypeStateDescription::Known(TypeDescription::F32),
    ],
  },
  CompileErrorKind::CouldntInferTypes,
);

#[test]
fn thread_macro_error_describes_with_source_position() {
  // Errors attributed to thread-macro scaffolding (the `let` the `->` macro
  // synthesizes) must describe with the position of the `->` form. The
  // scaffolding once carried positions with no document path, which made
  // `describe_document_position` panic inside error reporting whenever a
  // type conflict was attributed to a threaded expression.
  let (documents, program_result) =
    easl::compiler::core::load_easl_program_from_file(Path::new(
      "./data/gpu/thread_macro_scaffolding_error.easl",
    ))
    .expect("io error")
    .expect("parse error");
  let mut program = program_result.expect("program construction failed");
  let errors =
    program.validate_raw_program(easl::compiler::program::CompilerTarget::WGSL);
  assert!(!errors.is_empty(), "expected a type error");
  let described = errors.describe(&documents);
  assert!(
    described.contains("thread_macro_scaffolding_error.easl"),
    "description should name the source file:\n{described}"
  );
  assert!(
    described.contains("(-> dims"),
    "description should point at the `->` form:\n{described}"
  );
  assert!(
    !described.contains("[INTERNAL CODE]"),
    "description should not need the generated-code fallback:\n{described}"
  );
}

#[test]
fn describing_pathless_position_doesnt_panic() {
  // Compiler-synthesized AST nodes can carry positions with no document
  // path; describing one must degrade to a marker string, never panic — a
  // panic there happens *inside error reporting*, replacing a real compile
  // error with a crash.
  let documents =
    easl::parse::EaslMultiDocument::from_singular_document_sourceless(
      easl::parse::parse_easl(""),
    );
  let description = documents.describe_document_position(
    fsexp::document::DocumentPosition::new(0..0, vec![]),
  );
  assert!(description.contains("[INTERNAL CODE]"));
}

/// The `MidiNote` declaration only ships in programs that reference it:
/// a plain shader program carries no audio-runtime types, while MIDI
/// queries and direct uses of the struct both pull it in.
#[test]
fn midi_note_struct_emission_scoped() {
  let plain = compile_shader("simple_shader").unwrap();
  assert!(
    !plain.contains("MidiNote"),
    "plain shader output must not contain MidiNote"
  );
  let midi = compile_shader("midi_in_shader").unwrap();
  assert!(midi.contains("struct MidiNote"));
  let direct = compile_shader("midi_note_user_struct").unwrap();
  assert!(direct.contains("struct MidiNote"));
}
error_test!(
  builtin_type_redefinition_failure,
  CompileErrorKind::BuiltinTypeRedefinition("Option".into()),
  CompileErrorKind::BuiltinTypeRedefinition("vec4f".into()),
  CompileErrorKind::BuiltinTypeRedefinition("f32".into())
);
error_test!(
  bitwise_assignment_immutable_failure,
  CompileErrorKind::AssignmentTargetMustBeVariable("x".into())
);
error_test!(
  const_generic_assignment_failure,
  CompileErrorKind::AssignmentTargetMustBeVariable("C".into())
);
error_test!(
  barrier_in_fragment_failure,
  CompileErrorKind::BarrierOutsideCompute("workgroup-barrier".into())
);
error_test!(
  barrier_on_cpu_failure,
  CompileErrorKind::BarrierOutsideCompute("storage-barrier".into())
);
error_test!(
  workgroup_uniform_load_non_workgroup_failure,
  CompileErrorKind::WorkgroupUniformLoadOfNonWorkgroupVar("shared".into())
);
// Uniformity: each `uniformity_*_failure` is a case Chrome's WGSL compiler
// rejects, and `uniformity_accepted` holds ones it accepts.
success_test!(uniformity_accepted);
error_test!(
  uniformity_invocation_id_failure,
  CompileErrorKind::NonUniformControlFlow(
    "workgroup-barrier".into(),
    "`(local-invocation-index)`, which differs between invocations".into()
  )
);
error_test!(
  uniformity_storage_write_failure,
  CompileErrorKind::NonUniformControlFlow(
    "workgroup-barrier".into(),
    "`flag`, a storage-write variable, which invocations can see different values of (a `@uniform` or read-only `@storage` variable is the same for all of them)".into()
  )
);
error_test!(
  uniformity_workgroup_var_failure,
  CompileErrorKind::NonUniformControlFlow(
    "workgroup-barrier".into(),
    "`flag`, a `@workgroup` variable, which invocations can see different values of (`workgroup-uniform-load` reads it as a value every invocation shares)".into()
  )
);
error_test!(
  uniformity_loop_bound_failure,
  CompileErrorKind::NonUniformControlFlow(
    "workgroup-barrier".into(),
    "`(local-invocation-index)`, which differs between invocations".into()
  )
);
error_test!(
  uniformity_loop_break_failure,
  CompileErrorKind::NonUniformControlFlow(
    "workgroup-barrier".into(),
    "`(local-invocation-index)`, which differs between invocations".into()
  )
);
error_test!(
  uniformity_early_return_failure,
  CompileErrorKind::NonUniformControlFlow(
    "workgroup-barrier".into(),
    "`(local-invocation-index)`, which differs between invocations".into()
  )
);
error_test!(
  uniformity_helper_in_branch_failure,
  CompileErrorKind::NonUniformControlFlow(
    "workgroup-barrier".into(),
    "`(local-invocation-index)`, which differs between invocations".into()
  )
);
error_test!(
  uniformity_helper_argument_failure,
  CompileErrorKind::NonUniformControlFlow(
    "workgroup-barrier".into(),
    "`(local-invocation-index)`, which differs between invocations".into()
  )
);
error_test!(
  uniformity_local_variable_failure,
  CompileErrorKind::NonUniformControlFlow(
    "workgroup-barrier".into(),
    "`(local-invocation-index)`, which differs between invocations".into()
  )
);
error_test!(
  uniformity_short_circuit_failure,
  CompileErrorKind::NonUniformControlFlow(
    "workgroup-barrier".into(),
    "`(local-invocation-index)`, which differs between invocations".into()
  ),
  CompileErrorKind::NonUniformControlFlow(
    "storage-barrier".into(),
    "`(local-invocation-index)`, which differs between invocations".into()
  )
);
error_test!(
  uniformity_unused_function_failure,
  CompileErrorKind::NonUniformControlFlow(
    "workgroup-barrier".into(),
    "`flag`, a storage-write variable, which invocations can see different values of (a `@uniform` or read-only `@storage` variable is the same for all of them)".into()
  )
);
error_test!(
  uniformity_conditional_write_failure,
  CompileErrorKind::NonUniformControlFlow(
    "workgroup-barrier".into(),
    "`(local-invocation-index)`, which differs between invocations".into()
  )
);
error_test!(
  uniformity_loop_write_failure,
  CompileErrorKind::NonUniformControlFlow(
    "workgroup-barrier".into(),
    "`(local-invocation-index)`, which differs between invocations".into()
  )
);
error_test!(
  uniformity_derivative_failure,
  CompileErrorKind::NonUniformControlFlow(
    "dpdx".into(),
    "`position`, which differs between invocations".into()
  )
);
error_test!(
  uniformity_texture_sample_failure,
  CompileErrorKind::NonUniformControlFlow(
    "texture-sample".into(),
    "`(position)`, which differs between invocations".into()
  )
);
error_test!(texture_let_failure, CompileErrorKind::LocalTextureOrSampler);
error_test!(
  ambiguous_overload_failure,
  CompileErrorKind::AmbiguousOverload("step".into())
);

error_test!(
  sampler_without_settings_failure,
  CompileErrorKind::FunctionArgumentTypesIncompatible {
    f: TypeStateDescription::Known(TypeDescription::Function {
      arg_types: vec![
        (
          TypeStateDescription::Known(TypeDescription::Enum(
            "FilterMode".into()
          )),
          vec![],
        ),
        (
          TypeStateDescription::Known(TypeDescription::Enum(
            "AddressMode".into()
          )),
          vec![],
        ),
      ],
      return_type: Box::new(TypeStateDescription::Known(
        TypeDescription::Struct("Sampler".into())
      )),
    }),
    args: vec![],
  },
  CompileErrorKind::WrongArity(Some("Sampler".into()))
);

error_test!(
  current_directory_value_failure,
  CompileErrorKind::CurrentDirectoryNotCalled
);

error_test!(
  interpolate_invalid_failure,
  CompileErrorKind::InvalidInterpolation
);
error_test!(
  interpolate_sampling_failure,
  CompileErrorKind::InvalidInterpolationSampling(
    "flat".into(),
    "centroid".into()
  )
);
error_test!(
  interpolate_on_builtin_failure,
  CompileErrorKind::ConflictingAttributes
);
error_test!(
  location_on_builtin_failure,
  CompileErrorKind::ConflictingAttributes
);
error_test!(
  interpolate_integer_failure,
  CompileErrorKind::NonFlatIntegerInterpolation("linear-center".into()),
  CompileErrorKind::NonFlatIntegerInterpolation("perspective-sample".into())
);

/// An integer value passed between stages with no interpolation setting is
/// emitted `flat`, as WGSL requires; other values keep the default.
#[test]
fn interpolate_integers_default_to_flat() {
  let wgsl = compile_shader("interpolate").unwrap();
  for expected in [
    "@location(12) @interpolate(flat, first) m: u32",
    "@location(13) @interpolate(flat, first) n: vec3i",
    "@location(0) @interpolate(flat, first) id: u32",
    "@location(0) @interpolate(perspective, center) a: vec4f",
  ] {
    assert!(wgsl.contains(expected), "missing `{expected}` in:\n{wgsl}");
  }
}

error_test!(
  string_escape_failure,
  CompileErrorKind::InvalidStringEscape("\\q".into())
);
error_test!(
  shared_atomic_on_gpu_failure,
  CompileErrorKind::GpuUsedThreadSharedAtomic("counter".into())
);
error_test!(
  shared_atomic_in_struct_failure,
  CompileErrorKind::UnsupportedThreadSharedAtomicType("stats".into())
);
error_test!(
  unbound_name_in_generic_variant_failure,
  CompileErrorKind::UnboundName("g".into())
);
error_test!(
  external_signature_failure,
  CompileErrorKind::GenericExternalFunction,
  CompileErrorKind::ExternalFunctionTakesReference,
  CompileErrorKind::UnencodableExternalFunctionType("(Fn [f32]: f32)".into()),
  CompileErrorKind::UnencodableExternalFunctionType("(Texture2D f32)".into()),
  CompileErrorKind::OverloadedExternalFunction("describe".into()),
);
error_test!(
  external_entry_failure,
  CompileErrorKind::ExternalFunctionIsEntryPoint
);
error_test!(
  external_dispatched_failure,
  CompileErrorKind::ExternalFunctionIsEntryPoint
);
error_test!(
  external_calls_failure,
  CompileErrorKind::ExternalFunctionPrints,
  CompileErrorKind::ExternalFunctionReadsInput(
    "midi-cc".into(),
    "MIDI input".into()
  ),
  CompileErrorKind::ExternalFunctionReadsInput(
    "window-time".into(),
    "window or input state".into()
  ),
  CompileErrorKind::ExternalFunctionReadsInput(
    "sample-rate".into(),
    "the sample rate".into()
  ),
  CompileErrorKind::ExternalFunctionNeedsRunningProgram("spawn-window".into()),
  CompileErrorKind::ExternalFunctionNeedsRunningProgram(
    "send-midi-note-on".into()
  ),
  CompileErrorKind::ExternalFunctionNeedsRunningProgram("start-audio".into()),
);
error_test!(
  external_audio_info_failure,
  CompileErrorKind::AudioInfoOutsideAudio("audio-time".into()),
);
error_test!(
  external_gpu_globals_failure,
  CompileErrorKind::ExternalFunctionUsesGpuGlobal(
    "time".into(),
    "a shader uses".into()
  ),
  CompileErrorKind::ExternalFunctionUsesGpuGlobal(
    "shared-with-shader".into(),
    "a shader uses".into()
  ),
  CompileErrorKind::ExternalFunctionUsesGpuGlobal(
    "for-a-host".into(),
    "is declared as a GPU binding".into()
  ),
  CompileErrorKind::ExternalFunctionUsesGpuGlobal(
    "scale".into(),
    "a host can override".into()
  ),
);
