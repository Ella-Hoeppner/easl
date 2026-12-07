mod common;

use easl::compiler::core::load_easl_program_from_file;
use easl::compiler::program::CompilerTarget;
use easl::interpreter::{
  CpuRuntime, IOEvent, run_program_test_io_with_runtime,
};
use std::fs;
use std::path::Path;

fn parse_events(txt: &str, name: &str) -> Vec<IOEvent> {
  txt
    .lines()
    .filter(|l| !l.trim().is_empty())
    .map(|line| {
      if let Some(msg) = line.strip_prefix("print: ") {
        IOEvent::Print(msg.to_string())
      } else if line == "spawn-window" {
        IOEvent::SpawnWindow
      } else if let Some((indexed, rest)) = line
        .strip_prefix("dispatch-render-shaders ")
        .map(|rest| (false, rest))
        .or_else(|| {
          line
            .strip_prefix("dispatch-indexed-render-shaders ")
            .map(|rest| (true, rest))
        })
      {
        // `<vert> <frag> <vertex or index count>`, then the instance count
        // when it isn't 1
        let parts: Vec<&str> = rest.split(' ').collect();
        assert!(
          parts.len() == 3 || parts.len() == 4,
          "{name}: malformed draw line: {line:?}"
        );
        IOEvent::DispatchShaders {
          vert: parts[0].to_string(),
          frag: parts[1].to_string(),
          count: parts[2].parse().expect("count must be u32"),
          instance_count: parts
            .get(3)
            .map_or(1, |n| n.parse().expect("instance_count must be u32")),
          indexed,
        }
      } else if let Some(rest) = line.strip_prefix("dispatch-compute-shader ") {
        let (entry, counts) =
          rest.split_once(" (vec3u ").unwrap_or_else(|| {
            panic!("{name}: malformed dispatch-compute-shader line: {line:?}")
          });
        let counts = counts.trim_end_matches(')');
        let parts: Vec<u32> = counts
          .split(' ')
          .map(|s| {
            s.trim_end_matches('u')
              .parse()
              .expect("workgroup count must be u32")
          })
          .collect();
        assert_eq!(
          parts.len(),
          3,
          "{name}: expected 3 workgroup counts in: {line:?}"
        );
        IOEvent::DispatchComputeShader {
          entry: entry.to_string(),
          workgroup_count: (parts[0], parts[1], parts[2]),
        }
      } else if let Some(rest) = line.strip_prefix("midi-out: ") {
        IOEvent::MidiOut(
          rest
            .split(' ')
            .map(|byte| u8::from_str_radix(byte, 16).expect("hex MIDI byte"))
            .collect(),
        )
      } else if line == "close-window" {
        IOEvent::CloseWindow
      } else if let Some(rest) = line.strip_prefix("start-audio ") {
        let (rest, sample_rate) = match rest.split_once(" sample-rate ") {
          Some((rest, rate)) => {
            (rest, Some(rate.parse().expect("sample rate")))
          }
          None => (rest, None),
        };
        let (entry, batch_frames) = match rest.split_once(" batch-size ") {
          Some((entry, frames)) => {
            (entry, Some(frames.parse().expect("batch size")))
          }
          None => (rest, None),
        };
        IOEvent::StartAudio {
          entry: entry.to_string(),
          batch_frames,
          sample_rate,
        }
      } else {
        panic!("{name}: unknown event format: {line:?}");
      }
    })
    .collect()
}

fn run_window_test(name: &str) {
  let expected_txt = fs::read_to_string(format!("./data/window/{name}.txt"))
    .unwrap_or_else(|_| panic!("Unable to read data/window/{name}.txt"));

  fs::create_dir_all("./out/window/").expect("Unable to create out directory");
  match load_easl_program_from_file(Path::new(&format!(
    "./data/window/{name}.easl"
  ))) {
    Ok(Ok((_, Ok(mut program)))) => {
      let errors = program.validate_raw_program(CompilerTarget::WGSL);
      assert!(errors.is_empty(), "{name}: compile errors: {errors:#?}");
      common::assert_valid_wgsl(&program);

      let expected = parse_events(&expected_txt, name);
      // Every test runs on both CPU runtimes and must produce an identical
      // event log on each.
      let io = run_program_test_io_with_runtime(
        program.clone(),
        CpuRuntime::TreeWalking,
      )
      .unwrap_or_else(|e| {
        panic!("{name}: evaluation error (tree-walking): {e:#?}");
      });
      assert_eq!(io.events, expected, "{name}: event mismatch (tree-walking)");
      let vm_io =
        run_program_test_io_with_runtime(program, CpuRuntime::BytecodeVm)
          .unwrap_or_else(|e| {
            panic!("{name}: evaluation error (bytecode VM): {e:#?}");
          });
      assert_eq!(
        vm_io.events, expected,
        "{name}: event mismatch (bytecode VM)"
      );
    }
    Ok(Ok((document, Err(errors)))) => {
      let description = errors.describe(&document);
      fs::write(format!("./out/window/{name}.wgsl"), description.clone())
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
      fs::write(format!("./out/window/{name}.wgsl"), &description)
        .expect("Unable to write output file");
      panic!("Unexpected parse error in {name}:\n{description}");
    }
    Err(e) => panic!("IO error, couldn't load file {name}: \n{e:?}"),
  }
}

macro_rules! window_test {
  ($name:ident) => {
    #[test]
    fn $name() {
      run_window_test(stringify!($name));
    }
  };
}

window_test!(simple);
window_test!(instanced_draw);
window_test!(vertex_data_draws);
window_test!(indirect);
window_test!(vec4f_in_between);
window_test!(abstraction);
window_test!(print_and_render);
window_test!(multi_render);
window_test!(multi_window);
window_test!(global_frame_counter);
window_test!(compute_dispatch);
window_test!(close_window);
window_test!(immediate_close_window);
window_test!(implicit_render_entry_points);
window_test!(closure_render_entry_points);
window_test!(print_after_close_window);
window_test!(spawn_window_captured_scope);
window_test!(spawn_window_named_closure);
window_test!(print_string);
window_test!(start_audio);
window_test!(audio_stream_settings);
window_test!(window_info_shared_helper);
window_test!(dynamic_array_closure_frames);
window_test!(midi_out);
