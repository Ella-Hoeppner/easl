//! Formatter tests. Most assert *properties* (idempotency, the width
//! limit, no blank line left after a line comment) rather than exact
//! golden output, so they survive tuning of the layout heuristics; a few
//! pin specific layouts the changes were made to produce.

use easl::format::format_easl_source;
use easl::parse::{EaslTree, Encloser, parse_easl, unescape_string_literal};
use fsexp::{Ast, EncloserOrOperator};

const MAX_WIDTH: usize = 80;

fn fmt(source: &str) -> String {
  format_easl_source(source).expect("source should parse")
}

/// Formatting is a fixed point: re-formatting already-formatted output
/// must not change it.
fn assert_idempotent(source: &str) {
  let once = fmt(source);
  let twice = fmt(&once);
  assert_eq!(once, twice, "formatting was not idempotent");
}

/// No emitted line exceeds the width limit, except line comments — which
/// can't be broken.
fn assert_within_width(source: &str) {
  for line in fmt(source).lines() {
    if line.trim_start().starts_with(';') {
      continue;
    }
    assert!(
      line.len() <= MAX_WIDTH,
      "line exceeds {MAX_WIDTH} columns ({}): {line:?}",
      line.len()
    );
  }
}

#[test]
fn line_comment_leaves_no_blank_line() {
  let out = fmt("(defn f []\n  ; a note\n  x)");
  assert_eq!(out, "(defn f []\n  ; a note\n  x)\n");
  assert!(
    !out.contains("\n\n"),
    "a line comment should not be followed by a blank line: {out:?}"
  );
}

#[test]
fn fn_body_indents_one_past_fn() {
  // A multi-line `fn` body sits one column past `fn`, not aligned with the
  // parameter list. Here `(fn` opens at column 5, so its body lands at
  // column 7 (one past the `f`).
  let out = fmt("(run (fn [] (first-thing) (second-thing)))");
  assert_eq!(
    out, "(run (fn []\n       (first-thing)\n       (second-thing)))\n",
    "fn body should indent one past `fn`:\n{out}"
  );
}

#[test]
fn long_named_call_puts_arguments_below() {
  // A long function name (past the inline-name threshold) with a multi-line
  // lambda argument drops the whole argument onto the next line rather than
  // shifting it far right.
  let out = fmt(
    "(defn main []
       (dispatch-compute-shader (fn [] (do-a-thing) (do-another-thing))
                                (vec3u n 1u 1u)))",
  );
  assert!(
    out.contains("(dispatch-compute-shader\n"),
    "long-named call should place its arguments below the name:\n{out}"
  );
}

#[test]
fn long_annotation_drops_type_below() {
  // A `:` annotation whose type would overflow the line puts the type on the
  // next line, one column past the annotated term, instead of exceeding the
  // width limit. When the term fits whole (a `defn`'s parameters), the type
  // goes below it rather than the term breaking to make room.
  let source = "(defn sequential-phase-mod [fundamental: (Fn [] f32)
                              stages-generator: (Fn [] [PhaseModStage])]: (Fn [] f32)
                 x)";
  assert_eq!(fmt(source), "(defn sequential-phase-mod [fundamental: (Fn [] f32)
                            stages-generator: (Fn [] [PhaseModStage])]:
                            (Fn [] f32)
  x)
");
  assert_idempotent(source);
  assert_within_width(source);
}

#[test]
fn return_type_drops_below_before_parameters_break() {
  // A parameter's type stays beside its name: the return type, whose
  // parameters fit on the line, goes below them instead.
  let source = "(defn squircle-button-pixel [normalized-size: vec2f]: (Fn [vec2f vec2f bool bool] vec3f)
  x)";
  assert_eq!(fmt(source), "(defn squircle-button-pixel [normalized-size: vec2f]:
                             (Fn [vec2f vec2f bool bool] vec3f)
  x)
");
  assert_idempotent(source);
}

#[test]
fn multi_line_type_lines_up_beside_its_term() {
  // A type that breaks across lines beside its term continues at its own
  // column, not the term's.
  let source = "(defn sequential-phase-mod [stages-generator: (Fn [PhaseModStage PhaseModStage PhaseModStage] [PhaseModStage])]: f32
  x)";
  assert_eq!(fmt(source), "(defn sequential-phase-mod [stages-generator: (Fn [PhaseModStage
                                                   PhaseModStage
                                                   PhaseModStage]
                                                  [PhaseModStage])]: f32
  x)
");
  assert_idempotent(source);
  assert_within_width(source);
}

#[test]
fn long_pattern_puts_arm_body_below() {
  // A `match` arm whose body would break into a tall column beside its long
  // pattern puts the body on the next line, one column past the pattern.
  // An arm that fits beside its pattern stays there.
  let source = "(defn f [s: Shape]: f32
     (match (classify-the-shape s)
       (Shape/RoundedRectangle corner-position corner-radius) (let [x (+ corner-position.x corner-position.y corner-radius)] (* x x))
       Shape/Dot 0.))";
  let out = fmt(source);
  assert!(
    out.contains(
      "    (Shape/RoundedRectangle corner-position corner-radius)\n     (let"
    ),
    "a long arm's body should go below its pattern:\n{out}"
  );
  assert!(
    out.contains("    Shape/Dot 0.))"),
    "a short arm should stay beside its pattern:\n{out}"
  );
  assert_idempotent(source);
  assert_within_width(source);
}

#[test]
fn long_binding_name_puts_value_below() {
  // A `let` binding whose value doesn't fit beside a long name puts the
  // value on the next line, one column past the name, as a long-named
  // call puts its arguments below the name.
  let source = "(defn f []
     (let [place-camera-at-angle (fn [x: f32] (let [camera-pos (* 2. (normalize (vec3f (* 4. (cis (* 0.25 x))) 1.)))] (place camera-pos)))]
       (place-camera-at-angle 1.)))";
  let out = fmt(source);
  assert!(
    out.contains("(let [place-camera-at-angle\n         (fn [x: f32]"),
    "a long binding name's value should go below it:\n{out}"
  );
  assert_idempotent(source);
  assert_within_width(source);
}

#[test]
fn binding_one_column_too_wide_breaks() {
  // A binding whose line is exactly one column past the limit breaks: the
  // space between a name and its value counts toward the width.
  let value = "x".repeat(71);
  let source = format!("(defn f []\n  (let [a {value}\n        b 1]\n    a))");
  assert_within_width(&source);
  assert_idempotent(&source);
}

#[test]
fn short_named_call_stays_aligned() {
  // A short name with a multi-line first argument keeps the aligned layout
  // (args under the first argument), not the fully-below layout.
  let out =
    fmt("(defn f [] (clamp (really-quite-a-long-value-here) low high))");
  assert!(
    out.contains("(clamp (really-quite-a-long-value-here)\n"),
    "short-named call should keep its first argument inline:\n{out}"
  );
}

#[test]
fn deeply_nested_code_respects_width_limit() {
  assert_within_width(
    "(defn main []
       (spawn-window
         (fn []
           (dispatch-compute-shader
             (fn []
               (= (accumulation-grid (+ (.x (global-invocation-id))
                                        (* (.x render-dimensions)
                                           (.y (global-invocation-id)))))
                  (vec4f 0.)))
             (vec3u render-dimensions 1u)))))",
  );
}

#[test]
fn idempotent_on_varied_forms() {
  assert_idempotent(
    "(def TAU: f32 6.28318530718)
     (defn rand [minimum: f32 maximum: f32]: f32
       ; a comment
       (+ minimum (* (- maximum minimum) (rand))))
     (defn main []
       (let [@var x 0u]
         (spawn-window
           (fn []
             (dispatch-render-shaders vert frag 3)))))",
  );
}

#[test]
fn small_forms_stay_on_one_line() {
  assert_eq!(fmt("(var rand-state: f32)"), "(var rand-state: f32)\n");
  assert_eq!(fmt("(vec2f (cos x) (sin x))"), "(vec2f (cos x) (sin x))\n");
}

#[test]
fn closing_paren_after_line_comment_keeps_alignment() {
  // A line comment as a list's last element keeps its newline, so the
  // closing parens start the next line, at the comment's column rather
  // than the left margin.
  let source = "(defn main []\n  (print 0.5\n         ; a note\n  ))";
  let out = fmt(source);
  assert_eq!(
    out, "(defn main []\n  (print 0.5\n         ; a note\n         ))\n",
    "closing parens should align with the comment:\n{out}"
  );
  assert_idempotent(source);
  // The same when the comment trails the list's first line.
  let trailing = "(defn main []\n  (print ; a note\n   0.5))";
  assert_idempotent(trailing);
  assert!(
    !fmt(trailing).lines().any(|line| line.starts_with(')')),
    "no closing paren should start at the left margin:\n{}",
    fmt(trailing)
  );
}

/// What every string literal in `source` means, in order.
fn string_values(source: &str) -> Vec<String> {
  fn collect(tree: &EaslTree, values: &mut Vec<String>) {
    match tree {
      Ast::Inner((_, EncloserOrOperator::Encloser(Encloser::Quote)), inner) => {
        let raw = match inner.first() {
          Some(Ast::Leaf(_, raw)) => raw.as_str(),
          _ => "",
        };
        values.push(unescape_string_literal(raw).unwrap());
      }
      Ast::Inner(_, children) => {
        for child in children {
          collect(child, values);
        }
      }
      Ast::Leaf(_, _) => {}
    }
  }
  let mut values = vec![];
  for tree in &parse_easl(source).syntax_trees {
    collect(tree, &mut values);
  }
  values
}

/// Formatting never changes what a string means, however the code around
/// it is laid out.
fn assert_strings_unchanged(source: &str) {
  assert_eq!(
    string_values(&fmt(source)),
    string_values(source),
    "formatting changed a string"
  );
}

#[test]
fn string_ending_in_a_newline_is_unchanged() {
  let source = "(defn newline []: String\n  \"\n\")";
  assert_eq!(fmt(source), "(defn newline []: String\n  \"\n\")\n");
  assert_strings_unchanged(source);
  assert_idempotent(source);
}

#[test]
fn multi_line_strings_are_unchanged_when_their_layout_changes() {
  for source in [
    "(defn f [] (print (concat \"one\n  two\n\" (string 1u) \"three\n\")))",
    "(defn f []\n  (let [text \"first\n   second\"\n        other \"x\"]\n    \
     (print text)))",
    "(defn f [] (some-very-long-function-name-here \"a\n\" \"b\"))",
    "(defn f [] (print \"say \\\"hi\\\" \\\\ and\n  keep this indent\"))",
  ] {
    assert_strings_unchanged(source);
    assert_idempotent(source);
  }
}

#[test]
fn line_continuations_line_up_after_the_quote() {
  let source = "(defn f []: String\n  \"a long sentence that \\\n\
                continues here \\\n      and ends here\")";
  assert_eq!(
    fmt(source),
    "(defn f []: String\n  \"a long sentence that \\\n   continues here \\\n   \
     and ends here\")\n"
  );
  assert_strings_unchanged(source);
  assert_idempotent(source);
}
