mod common;

use easl::compiler::core::load_easl_program_from_file;
use easl::compiler::program::CompilerTarget;
use easl::interpreter::{
  CaptureIO, CpuRuntime, IOManager, run_program_with_capture_and_runtime,
  run_program_with_runtime,
};
use std::fs;
use std::path::Path;

fn run_buffer_test(name: &str) {
  let expected = fs::read_to_string(format!("./data/buffer/{name}.txt"))
    .unwrap_or_else(|_| panic!("Unable to read data/buffer/{name}.txt"));

  let source_path_str = format!("./data/buffer/{name}.easl");
  let source_path = Path::new(&source_path_str);

  fs::create_dir_all("./out/buffer/").expect("Unable to create out directory");
  match load_easl_program_from_file(source_path) {
    Ok(Ok((_, Ok(mut program)))) => {
      let errors = program.validate_raw_program(CompilerTarget::WGSL);
      assert!(errors.is_empty(), "{name}: compile errors: {errors:#?}");
      common::assert_valid_wgsl(&program);

      // Every test runs on both CPU runtimes and must produce identical
      // output on each.
      let prints = run_program_with_capture_and_runtime(
        program.clone(),
        CpuRuntime::TreeWalking,
      )
      .unwrap_or_else(|e| {
        panic!("{name}: evaluation error (tree-walking): {e:#?}");
      });
      let output: String =
        prints.into_iter().map(|s| format!("{s}\n")).collect();
      assert_eq!(output, expected, "{name}: output mismatch (tree-walking)");
      let vm_prints =
        run_program_with_capture_and_runtime(program, CpuRuntime::BytecodeVm)
          .unwrap_or_else(|e| {
            panic!("{name}: evaluation error (bytecode VM): {e:#?}");
          });
      let vm_output: String =
        vm_prints.into_iter().map(|s| format!("{s}\n")).collect();
      assert_eq!(vm_output, expected, "{name}: output mismatch (bytecode VM)");
    }
    Ok(Ok((document, Err(errors)))) => {
      let description = errors.describe(&document);
      fs::write(format!("./out/buffer/{name}.wgsl"), description.clone())
        .expect("Unable to write output file");
      panic!("{description}");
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
      fs::write(format!("./out/buffer/{name}.wgsl"), &description)
        .expect("Unable to write output file");
      panic!("Unexpected parse error in {name}:\n{description}");
    }
    Err(e) => panic!("IO error, couldn't load file {name}: \n{e:?}"),
  }
}

/// Runs a program whose window is a 1×1 texture on both CPU runtimes,
/// comparing its prints followed by one `frame <i>: r g b a` line per frame
/// (the screen's pixel after the frame, as RGBA8) against
/// `<name>.screen.txt`. The web suite checks the same files against its
/// canvas.
fn run_screen_test(name: &str) {
  let expected = fs::read_to_string(format!("./data/buffer/{name}.screen.txt"))
    .unwrap_or_else(|_| panic!("Unable to read data/buffer/{name}.screen.txt"));
  let source_path_str = format!("./data/buffer/{name}.easl");
  let source_path = Path::new(&source_path_str);
  for runtime in [CpuRuntime::TreeWalking, CpuRuntime::BytecodeVm] {
    let Ok(Ok((_, Ok(mut program)))) = load_easl_program_from_file(source_path)
    else {
      panic!("{name}: failed to load program")
    };
    let errors = program.validate_raw_program(CompilerTarget::WGSL);
    assert!(errors.is_empty(), "{name}: compile errors: {errors:#?}");
    common::assert_valid_wgsl(&program);
    let mut io = CaptureIO::new();
    io.screen_size = Some((1, 1));
    let (io, _) = run_program_with_runtime(program, None, io, runtime)
      .unwrap_or_else(|e| {
        panic!("{name}: evaluation error ({runtime:?}): {e:#?}")
      });
    let output: String = io
      .prints
      .iter()
      .map(|s| format!("{s}\n"))
      .chain(io.screens.iter().enumerate().map(|(i, pixels)| {
        let channels: Vec<String> =
          pixels.iter().map(|c| c.to_string()).collect();
        format!("frame {i}: {}\n", channels.join(" "))
      }))
      .collect();
    assert_eq!(output, expected, "{name}: output mismatch ({runtime:?})");
  }
}

/// A texture held by a function parameter counts as a holder, so
/// reassigning its global while the parameter holds it gives the global a
/// new texture. Tree-walker only: the VM holds textures only in globals so
/// far.
#[test]
fn texture_parameter_holder() {
  let source_path = Path::new("./data/buffer/texture_parameter_holder.easl");
  let Ok(Ok((_, Ok(mut program)))) = load_easl_program_from_file(source_path)
  else {
    panic!("failed to load program")
  };
  let errors = program.validate_raw_program(CompilerTarget::WGSL);
  assert!(errors.is_empty(), "compile errors: {errors:#?}");
  common::assert_valid_wgsl(&program);
  let prints =
    run_program_with_capture_and_runtime(program, CpuRuntime::TreeWalking)
      .unwrap();
  assert_eq!(prints, vec!["[(vec4f 0. 0. 1. 1.) (vec4f 1. 0. 0. 1.)]"]);
}

/// Rewriting a texture variable every frame (nothing else holding its
/// texture) reuses its GPU texture instead of allocating one per frame.
#[test]
fn texture_reassigned_each_frame() {
  let source_path =
    Path::new("./data/buffer/texture_reassigned_each_frame.easl");
  for runtime in [CpuRuntime::TreeWalking, CpuRuntime::BytecodeVm] {
    let Ok(Ok((_, Ok(mut program)))) = load_easl_program_from_file(source_path)
    else {
      panic!("failed to load program")
    };
    let errors = program.validate_raw_program(CompilerTarget::WGSL);
    assert!(errors.is_empty(), "compile errors: {errors:#?}");
    common::assert_valid_wgsl(&program);
    let (io, _) =
      run_program_with_runtime(program, None, CaptureIO::new(), runtime)
        .unwrap();
    assert_eq!(io.prints, vec!["(vec4f 1. 0. 0. 1.)"], "{runtime:?}");
    let gpu = io.get_gpu().expect("the program used the GPU");
    // The variable's initial blank texture, rewritten every frame.
    let created = gpu.read().unwrap().textures_created();
    assert_eq!(created, 1, "{runtime:?}: {created} GPU textures created");
  }
}

macro_rules! screen_test {
  ($name:ident) => {
    #[test]
    fn $name() {
      run_screen_test(stringify!($name));
    }
  };
}

screen_test!(screen_draw_order);
screen_test!(screen_deferred_capture_draw);
screen_test!(screen_discard);
screen_test!(render_settings_depth);
screen_test!(render_settings_raster);
screen_test!(screen_draw_flushes);
screen_test!(screen_draw_frames);
screen_test!(screen_compute_before_window);
screen_test!(screen_fragment_captured_closures);
screen_test!(screen_vertex_reads_storage_write);
screen_test!(screen_instanced_draw);
screen_test!(screen_vertex_data);
screen_test!(screen_bool_vertex_data);
screen_test!(screen_bool_varyings);
screen_test!(screen_located_vertex_data);
screen_test!(screen_instance_data);
screen_test!(screen_indexed_draw);
screen_test!(screen_gpu_written_vertex_data);
screen_test!(screen_obj_mesh);
screen_test!(screen_read_then_write_draws);
screen_test!(screen_unread_vertex_outputs);

macro_rules! buffer_test {
  ($name:ident) => {
    #[test]
    fn $name() {
      run_buffer_test(stringify!($name));
    }
  };
}

buffer_test!(dispatch_capture_array_length);
buffer_test!(gpu_bools);
buffer_test!(bool_xor);
buffer_test!(shift_operands_gpu);
buffer_test!(bool_vector_ops_gpu);
buffer_test!(nary_mixed_arithmetic_gpu);
buffer_test!(call_scoped_closures_gpu);
buffer_test!(gpu_written_captures);
buffer_test!(particle_library);
buffer_test!(fieldless_structs_gpu);
buffer_test!(deferred_capture_accesses);
buffer_test!(gpu_sample_rate);
buffer_test!(gpu_set_sample_rate);
buffer_test!(multi_value_variants_gpu);
buffer_test!(uniform_enums);
buffer_test!(uniform_layouts);
buffer_test!(enum_constant_initializers);
buffer_test!(gpu_bool_corners);
buffer_test!(gpu_bool_uniforms_and_captures);
buffer_test!(gpu_bool_stored_closure);
buffer_test!(def_function_initializer);
buffer_test!(cpu_write_in_callee_keeps_gpu_writes);
buffer_test!(ref_element_arg_reads_gpu_writes);
buffer_test!(ref_element_write_back_keeps_gpu_writes);
buffer_test!(overloaded_entry_ascription);
buffer_test!(dispatch_captured_closure_unused);
buffer_test!(dispatch_closure_param_captures_closure);
buffer_test!(nested_closure_captures_gpu);
buffer_test!(nested_closure_mixed_captures_gpu);
buffer_test!(dispatch_captured_closure_layouts);
buffer_test!(dispatch_captured_closure_per_dispatch);
buffer_test!(dispatch_shared_dynamic_array_paths);
buffer_test!(dispatch_captured_closure_in_array);
buffer_test!(dispatch_closure_param_captures_closure_deep);
buffer_test!(dispatch_struct_typed_captures_every_depth);
buffer_test!(argument_order_gpu);
buffer_test!(workgroup_barriers);
buffer_test!(i32_literal_arithmetic);
buffer_test!(wgsl_builtin_spellings);
buffer_test!(short_circuit_gpu);
buffer_test!(for_update_runs_on_continue_gpu);
buffer_test!(storage_ref_gpu_roundtrip);
buffer_test!(storage_element_ref_gpu);
buffer_test!(generic_struct_arrays_gpu);
buffer_test!(data_packing_gpu);
buffer_test!(ref_read_to_owned_arg_gpu);
buffer_test!(ref_index_gpu);
buffer_test!(render_target_persistence);
buffer_test!(render_settings_blend);
buffer_test!(enum_equality_gpu);
buffer_test!(dispatch_workgroup_size);
buffer_test!(entries_called_from_shaders);
buffer_test!(gpu_read_outside_application);
buffer_test!(gpu_read_outside_application_dynamic);
buffer_test!(matrix_bindings);
buffer_test!(punctuated_entry_name);
buffer_test!(compute_batch_read_then_upload);
buffer_test!(fn_value_dyn_array_of_structs_gpu);
buffer_test!(fn_value_matrix_capture_gpu);
buffer_test!(enum_matrix_payload_gpu);
buffer_test!(bidirectional_transfer);
buffer_test!(bidirectional_transfer_windowless);
buffer_test!(array_assignment);
buffer_test!(array_assignment_cross_window);
buffer_test!(break_in_match);
buffer_test!(break_in_nonunit_match);
buffer_test!(cpu_atomic_assignment);
buffer_test!(bidirectional_transfer_array);
buffer_test!(bidirectional_transfer_render);
buffer_test!(closure_compute_entry_point);
buffer_test!(fn_value_union_closure_gpu);
buffer_test!(fn_value_stateful_array_gpu);
buffer_test!(fn_value_mixed_stateful_array_gpu);
buffer_test!(fn_value_array_param_copy_gpu);
buffer_test!(fn_value_captured_array_gpu);
buffer_test!(fn_value_dispatched_local_array_gpu);
buffer_test!(fn_value_match_payload_gpu);
buffer_test!(fn_value_hof_gpu);
buffer_test!(fn_value_captured_nested_closure_gpu);
buffer_test!(fn_value_union_nested_closure_gpu);
buffer_test!(fn_value_single_member_array_gpu);
buffer_test!(fn_value_generic_closure_array_gpu);
buffer_test!(fn_value_single_member_ref_helper_gpu);
buffer_test!(fn_value_generic_union_gpu);
buffer_test!(lambda_return_gpu);
buffer_test!(enum_padded_payload_gpu);
buffer_test!(fn_value_hof_arg_matrix_gpu);
buffer_test!(fn_value_mixed_signature_fields_gpu);
buffer_test!(single_variant_enum_buffer);
buffer_test!(load_red_pixel);
buffer_test!(dispatched_closure_wrapper_texture);
buffer_test!(set_render_target);
buffer_test!(struct_array_buffer);
buffer_test!(print_enum);
buffer_test!(buffer_size_consistency);
buffer_test!(iterative_compute_uniform);
buffer_test!(zero_length_zeroed_array);
buffer_test!(raymarching_sdf);
buffer_test!(abstracted_compute_dispatch);
buffer_test!(nested_closure_compute_dispatch);
buffer_test!(many_bindings_render);

/// A program whose vertex stage genuinely references more buffers than
/// Metal supports must fail with easl's pre-flight validation error (which
/// names the offending bindings), not an opaque wgpu-internal panic from
/// pipeline creation. Metal-specific budget, so macOS-only.
#[cfg(target_os = "macos")]
#[test]
#[should_panic(expected = "too many GPU buffer bindings in the vertex stage")]
fn too_many_vertex_bindings() {
  let source_path_str = "./data/buffer/too_many_vertex_bindings.easl";
  let source_path = Path::new(&source_path_str);
  let Ok(Ok((_, Ok(mut program)))) = load_easl_program_from_file(source_path)
  else {
    panic!("failed to load program")
  };
  let errors = program.validate_raw_program(CompilerTarget::WGSL);
  assert!(errors.is_empty(), "compile errors: {errors:#?}");
  common::assert_valid_wgsl(&program);
  let _ =
    run_program_with_capture_and_runtime(program, CpuRuntime::TreeWalking)
      .unwrap();
}
buffer_test!(render_target_pingpong);
buffer_test!(offscreen_render_compute_order);
buffer_test!(dispatch_from_scoped_frame_closure);
buffer_test!(save_png_roundtrip);
buffer_test!(sampler_modes);
buffer_test!(cpu_atomic_ops);
buffer_test!(many_dispatches_then_read);
buffer_test!(many_render_passes_then_read);
buffer_test!(gpu_only_global_no_vm_slots);
buffer_test!(texture_value_semantics);
buffer_test!(texture_in_place_writes);
buffer_test!(sampler_usage);
buffer_test!(save_png_dynamic_path);
buffer_test!(save_png_render_target);
buffer_test!(dispatch_captured_closure_hof);
buffer_test!(dispatch_nested_lambda_capture_roundtrip);
buffer_test!(dispatch_closure_captures_dynamic_array);
buffer_test!(dispatch_closure_captures_two_dynamic_arrays);
buffer_test!(dispatch_closure_captures_closure_with_dynamic_array);
buffer_test!(dispatch_closure_captures_closure_three_deep);
buffer_test!(hof_dispatch_captures_local_dynamic_array);
buffer_test!(elided_bindings);
buffer_test!(default_shared_var);

/// Window-info queries used inside GPU code compile into implicit uniform
/// bindings that the runtime refreshes from the IO manager each frame.
/// Spoofed IO values must round-trip through the binding upload, the
/// shader, and the storage readback — identically on both CPU runtimes.
/// Runtime-computed key queries: the keybind-scan pattern where the key
/// string is built at runtime. Dynamic keys are live CPU queries (no
/// implicit binding), literal keys keep the binding rewrite — both read
/// the same spoofed per-frame state, identically on both CPU runtimes.
#[test]
fn dynamic_key_query_spoofed() {
  use easl::interpreter::{
    CaptureIO, SpoofedWindowInfo, run_program_with_runtime,
  };
  let source_path_str = "./data/buffer/dynamic_key_query.easl";
  let source_path = Path::new(&source_path_str);
  let spoof = SpoofedWindowInfo {
    size: (320, 240),
    time: 0.,
    delta_time: 0.,
    frame_index: 0,
    mouse_coords: (0, 0),
    mouse_present: false,
    mouse_down: false,
    mouse_just_down: false,
    mouse_right_down: false,
    mouse_right_just_down: false,
    mouse_delta: (0., 0.),
    mouse_scroll_delta: (0., 0.),
    mouse_captured: false,
    keys_down: vec!["3u".to_string(), "7u".to_string(), "a".to_string()],
    keys_just_down: vec!["f1u".to_string()],
  };
  let expected = vec![
    "3u".to_string(),
    "7u".to_string(),
    "99u".to_string(),
    "100u".to_string(),
  ];
  for runtime in [CpuRuntime::TreeWalking, CpuRuntime::BytecodeVm] {
    let Ok(Ok((_, Ok(mut program)))) = load_easl_program_from_file(source_path)
    else {
      panic!("failed to load program")
    };
    let errors = program.validate_raw_program(CompilerTarget::WGSL);
    assert!(errors.is_empty(), "compile errors: {errors:#?}");
    common::assert_valid_wgsl(&program);
    let mut io = CaptureIO::new();
    io.spoofed_window_info = Some(spoof.clone());
    let (io, _) = run_program_with_runtime(program, None, io, runtime).unwrap();
    assert_eq!(io.prints, expected, "runtime {runtime:?}");
  }
}

#[test]
fn gpu_window_info_spoofed() {
  use easl::interpreter::{
    CaptureIO, SpoofedWindowInfo, run_program_with_runtime,
  };
  let source_path_str = "./data/buffer/gpu_window_info.easl";
  let source_path = Path::new(&source_path_str);
  let spoof = SpoofedWindowInfo {
    size: (320, 240),
    time: 42.5,
    delta_time: 0.25,
    frame_index: 7,
    mouse_coords: (12, 34),
    mouse_present: true,
    mouse_down: false,
    mouse_just_down: true,
    mouse_right_down: false,
    mouse_right_just_down: false,
    mouse_delta: (0., 0.),
    mouse_scroll_delta: (0., 0.),
    mouse_captured: false,
    keys_down: vec!["a".to_string()],
    keys_just_down: vec!["b".to_string()],
  };
  let expected =
    "[42.5 0.25 7. 320. 240. 12. 34. 1. 0. 1. 1. 0. 1.]".to_string();
  for runtime in [CpuRuntime::TreeWalking, CpuRuntime::BytecodeVm] {
    let Ok(Ok((_, Ok(mut program)))) = load_easl_program_from_file(source_path)
    else {
      panic!("failed to load program")
    };
    let errors = program.validate_raw_program(CompilerTarget::WGSL);
    assert!(errors.is_empty(), "compile errors: {errors:#?}");
    common::assert_valid_wgsl(&program);
    let mut io = CaptureIO::new();
    io.spoofed_window_info = Some(spoof.clone());
    let (io, _) = run_program_with_runtime(program, None, io, runtime).unwrap();
    assert_eq!(io.prints, vec![expected.clone()], "runtime {runtime:?}");
  }
}

/// `mouse-delta`, `mouse-scroll-delta`, `mouse-captured?`, the right mouse
/// button, and named keys reach both the GPU
/// (implicit bindings) and the CPU, and `capture-mouse` / `release-mouse`
/// reach the IO manager, identically on both CPU runtimes.
#[test]
fn mouse_capture_spoofed() {
  use easl::interpreter::{
    CaptureIO, SpoofedWindowInfo, run_program_with_runtime,
  };
  let source_path_str = "./data/buffer/mouse_capture.easl";
  let source_path = Path::new(&source_path_str);
  let spoof = SpoofedWindowInfo {
    size: (320, 240),
    time: 0.,
    delta_time: 0.,
    frame_index: 0,
    mouse_coords: (0, 0),
    mouse_present: true,
    mouse_down: false,
    mouse_just_down: false,
    mouse_right_down: true,
    mouse_right_just_down: false,
    mouse_delta: (-3.5, 12.25),
    mouse_scroll_delta: (2.5, -40.),
    mouse_captured: false,
    keys_down: vec![" ".to_string(), "ctrl".to_string()],
    keys_just_down: vec![],
  };
  let expected = vec![
    "[-3.5 12.25 0. 1. 0. 1. 0. 2.5 -40.]".to_string(),
    "(vec2f -3.5 12.25)".to_string(),
    "(vec2f 2.5 -40.)".to_string(),
    "true".to_string(),
    "true".to_string(),
    "false".to_string(),
  ];
  for runtime in [CpuRuntime::TreeWalking, CpuRuntime::BytecodeVm] {
    let Ok(Ok((_, Ok(mut program)))) = load_easl_program_from_file(source_path)
    else {
      panic!("failed to load program")
    };
    let errors = program.validate_raw_program(CompilerTarget::WGSL);
    assert!(errors.is_empty(), "compile errors: {errors:#?}");
    common::assert_valid_wgsl(&program);
    let mut io = CaptureIO::new();
    io.spoofed_window_info = Some(spoof.clone());
    let (io, _) = run_program_with_runtime(program, None, io, runtime).unwrap();
    assert_eq!(io.prints, expected, "runtime {runtime:?}");
    let captures: Vec<&String> = io
      .sync_trace
      .iter()
      .filter(|line| line.starts_with("mouse-capture"))
      .collect();
    assert_eq!(
      captures,
      vec!["mouse-capture: true", "mouse-capture: false"],
      "runtime {runtime:?}"
    );
  }
}

/// Spoofed MIDI values read inside a compute shader and printed back on
/// the CPU (`data/buffer/midi_gpu_read.easl`): the implicit MIDI
/// storage bindings upload through the ordinary dirty-upload machinery
/// on both runtimes.
#[test]
fn midi_gpu_read_spoofed() {
  use easl::interpreter::{
    CaptureIO, MidiNoteState, MidiState, run_program_with_runtime,
  };
  let source_path_str = "./data/buffer/midi_gpu_read.easl";
  let source_path = Path::new(&source_path_str);
  let mut midi = MidiState::default();
  midi.cc[3] = 0.25;
  midi.channel_aftertouch = 0.125;
  midi.pitch_bend = -0.5;
  midi.down_notes = vec![
    MidiNoteState {
      note: 60,
      velocity: 1.,
      aftertouch: 0.,
    },
    MidiNoteState {
      note: 64,
      velocity: 0.5,
      aftertouch: 0.25,
    },
  ];
  midi.generation = 1;
  let expected = "[0.25 0.125 -0.5 2. 64. 0.75]".to_string();
  for runtime in [CpuRuntime::TreeWalking, CpuRuntime::BytecodeVm] {
    let Ok(Ok((_, Ok(mut program)))) = load_easl_program_from_file(source_path)
    else {
      panic!("failed to load program")
    };
    let errors = program.validate_raw_program(CompilerTarget::WGSL);
    assert!(errors.is_empty(), "compile errors: {errors:#?}");
    common::assert_valid_wgsl(&program);
    let mut io = CaptureIO::new();
    io.spoofed_midi = Some(midi.clone());
    let (io, _) = run_program_with_runtime(program, None, io, runtime).unwrap();
    assert_eq!(io.prints, vec![expected.clone()], "runtime {runtime:?}");
  }
}

/// `get-midi-note` read inside a compute shader against spoofed MIDI,
/// round-tripped through the real GPU: pins the `easl_midi_notes` table
/// upload and the monomorphized `Option<MidiNote>` layout end-to-end on
/// both runtimes (note 60 held, 61 not, 64 held).
#[test]
fn get_midi_note_gpu_spoofed() {
  use easl::interpreter::{
    CaptureIO, MidiNoteState, MidiState, run_program_with_runtime,
  };
  let source_path_str = "./data/buffer/get_midi_note_gpu.easl";
  let source_path = Path::new(&source_path_str);
  let mut midi = MidiState::default();
  midi.down_notes = vec![
    MidiNoteState {
      note: 60,
      velocity: 1.,
      aftertouch: 0.75,
    },
    MidiNoteState {
      note: 64,
      velocity: 0.5,
      aftertouch: 0.25,
    },
  ];
  midi.generation = 1;
  let expected = "[1.75 -1. 64. 0.5]".to_string();
  for runtime in [CpuRuntime::TreeWalking, CpuRuntime::BytecodeVm] {
    let Ok(Ok((_, Ok(mut program)))) = load_easl_program_from_file(source_path)
    else {
      panic!("failed to load program")
    };
    let errors = program.validate_raw_program(CompilerTarget::WGSL);
    assert!(errors.is_empty(), "compile errors: {errors:#?}");
    common::assert_valid_wgsl(&program);
    let mut io = CaptureIO::new();
    io.spoofed_midi = Some(midi.clone());
    let (io, _) = run_program_with_runtime(program, None, io, runtime).unwrap();
    assert_eq!(io.prints, vec![expected.clone()], "runtime {runtime:?}");
  }
}
