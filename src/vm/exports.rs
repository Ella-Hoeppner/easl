//! The export table: where a host's call of an `@external` function (see
//! `compiler::external_functions`) puts its arguments and finds its result.
//!
//! Arguments and results cross in the wire encoding (`vm::shared_sync`),
//! defined by type: a flat value is its words (scalars, vectors and
//! matrices by component, a matrix column-major, struct fields in order, an
//! enum's discriminant then its payload padded to the largest, nothing for
//! a unitlike value), which are also its slot words, so a flat argument is
//! copied straight into its slots; a value holding Strings or runtime-sized
//! arrays is decoded into fresh heap cells.

use std::ops::Range;
use std::sync::Arc;

use serde::{Deserialize, Serialize};

use crate::compiler::effects::Effect;
use crate::compiler::external_functions::DeclaredValue;
use crate::compiler::functions::TopLevelFunction;
use crate::compiler::types::Type;
use crate::vm::bytecode::{BytecodeProgram, ValueLayout};
use crate::vm::compile::BytecodeCompilationState;
use crate::vm::shared_sync::{
  release_flat_value_ids, serialize_flat_value, words_from_wire,
};

/// One `@external` function in a compiled program.
#[derive(Serialize, Deserialize, Clone, Debug)]
pub(crate) struct Export {
  /// The name the host calls it by.
  pub(crate) name: Arc<str>,
  /// The compiled function.
  pub(crate) function: u32,
  /// Its declared parameters, in order.
  pub(crate) args: Vec<ExportedValue>,
  pub(crate) result: ExportedValue,
  /// The shared variables (`Code::shared_vars` indices) it reads or writes,
  /// through everything it calls, which a call adopts other participants'
  /// newest values of first: none for a function using no shared state.
  #[serde(default)]
  pub(crate) adopts: Vec<u16>,
  /// The shared variables it writes, which a call publishes after.
  #[serde(default)]
  pub(crate) publishes: Vec<u16>,
}

/// One of an export's parameters, or its result.
#[derive(Serialize, Deserialize, Clone, Debug)]
pub(crate) struct ExportedValue {
  /// Its type, as easl prints it (`vec2f`, `(Pair f32 u32)`).
  pub(crate) ty: Arc<str>,
  pub(crate) layout: ValueLayout,
  /// Its first slot (unused for a value of no words).
  pub(crate) position: u16,
}

impl ExportedValue {
  fn slots(&self) -> Range<usize> {
    let start = usize::from(self.position);
    start..start + self.layout.words() as usize
  }
}

/// How a call of an export moves its words, worked out once from its
/// layouts (`BytecodeProgram::export_plans`).
#[derive(Clone, Debug)]
pub(crate) struct ExportPlan {
  /// The slots of all the arguments, when they're all flat and their slots
  /// are consecutive (as a function's are): one copy writes them.
  flat_args: Option<Range<usize>>,
  /// The arguments' total words, when they're all flat.
  flat_arg_words: Option<usize>,
  /// The result's slots, when it's flat.
  flat_result: Option<Range<usize>>,
}

/// Why a call's argument words don't make its arguments.
#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) enum ArgumentError {
  /// Argument `argument` (counting from 0) isn't a whole value: a count
  /// or discriminant in it is out of range, or the words run out.
  Malformed { argument: usize },
  /// The arguments take `expected` words, but `given` were passed.
  WordCount { expected: usize, given: usize },
}

impl Export {
  /// How a call of it moves its words.
  pub(crate) fn plan(&self) -> ExportPlan {
    let flat = self.args.iter().all(|arg| !arg.layout.involves_heap());
    // The arguments' nonempty slot ranges, joined when each starts where
    // the last ends.
    let joined = |slots: Option<Range<usize>>, next: Range<usize>| {
      Some(match slots {
        _ if next.is_empty() => slots,
        None => Some(next),
        Some(slots) if slots.end == next.start => Some(slots.start..next.end),
        Some(_) => return None,
      })
    };
    ExportPlan {
      flat_args: flat
        .then(|| {
          self
            .args
            .iter()
            .map(ExportedValue::slots)
            .try_fold(None, joined)
            .map(|slots| slots.unwrap_or(0..0))
        })
        .flatten(),
      flat_arg_words: flat.then(|| {
        self
          .args
          .iter()
          .map(|arg| arg.layout.words() as usize)
          .sum()
      }),
      flat_result: (!self.result.layout.involves_heap())
        .then(|| self.result.slots()),
    }
  }

  /// Whether every slot it names is below `stack_size` and every shared
  /// variable it names is below `shared_var_count` (see `Code::validate`).
  pub(crate) fn fits_in(
    &self,
    stack_size: usize,
    shared_var_count: usize,
  ) -> bool {
    self
      .args
      .iter()
      .chain(std::iter::once(&self.result))
      .all(|value| value.slots().end <= stack_size)
      && self
        .adopts
        .iter()
        .chain(self.publishes.iter())
        .all(|&index| usize::from(index) < shared_var_count)
  }
}

/// The end of the wire-encoded value of `layout` that starts at `start` in
/// `words`, when it's a whole value there: every count and discriminant in
/// range, and the words not running out.
fn wire_value_end(
  layout: &ValueLayout,
  words: &[u32],
  start: usize,
) -> Option<usize> {
  let read = |at: usize| words.get(at).copied();
  match layout {
    ValueLayout::Flat { words: size } => {
      let end = start.checked_add(*size as usize)?;
      (end <= words.len()).then_some(end)
    }
    ValueLayout::String => {
      let count = read(start)? as usize;
      let end = (start + 1).checked_add(count)?;
      (end <= words.len()).then_some(end)
    }
    ValueLayout::DynArray(element) => {
      let count = read(start)? as usize;
      let mut position = start + 1;
      if element.involves_heap() {
        // Each element takes at least a word, so this ends with the words.
        for _ in 0..count {
          position = wire_value_end(element, words, position)?;
        }
        Some(position)
      } else {
        let stride = element.words().max(1) as usize;
        let end = position.checked_add(count.checked_mul(stride)?)?;
        (end <= words.len()).then_some(end)
      }
    }
    ValueLayout::Struct(fields) => {
      fields.iter().try_fold(start, |position, field| {
        wire_value_end(field, words, position)
      })
    }
    ValueLayout::Enum { variants, .. } => {
      let variant = variants.get(read(start)? as usize)?;
      wire_value_end(variant, words, start + 1)
    }
    ValueLayout::FixedArray { count, element } => (0..*count)
      .try_fold(start, |position, _| {
        wire_value_end(element, words, position)
      }),
  }
}

impl BytecodeProgram {
  /// Writes the arguments of export `export`, wire-encoded one after
  /// another in `words`, into its function's argument slots. A flat
  /// argument's words are taken as they are: a bool that isn't 0 or 1, or a
  /// flat enum's discriminant out of range, makes a value easl code can't
  /// otherwise make (the VM stays memory-safe; the call's result is
  /// unspecified).
  pub(crate) fn write_export_arguments(
    &mut self,
    export: usize,
    words: &[u32],
  ) -> Result<(), ArgumentError> {
    let plan = &self.export_plans[export];
    if let Some(expected) = plan.flat_arg_words
      && words.len() != expected
    {
      return Err(ArgumentError::WordCount {
        expected,
        given: words.len(),
      });
    }
    if let Some(slots) = plan.flat_args.clone() {
      self.stack[slots].copy_from_slice(words);
      return Ok(());
    }
    let export = &self.code.exports[export];
    if plan.flat_arg_words.is_some() {
      let mut offset = 0;
      for arg in export.args.iter() {
        let slots = arg.slots();
        let size = slots.len();
        self.stack[slots].copy_from_slice(&words[offset..offset + size]);
        offset += size;
      }
      return Ok(());
    }
    let mut ends = Vec::with_capacity(export.args.len());
    let mut position = 0;
    for (argument, arg) in export.args.iter().enumerate() {
      position = wire_value_end(&arg.layout, words, position)
        .ok_or(ArgumentError::Malformed { argument })?;
      ends.push(position);
    }
    if position != words.len() {
      return Err(ArgumentError::WordCount {
        expected: position,
        given: words.len(),
      });
    }
    let mut start = 0;
    for (arg, end) in export.args.iter().zip(ends) {
      let slot_words = if arg.layout.involves_heap() {
        words_from_wire(
          &arg.layout,
          &words[start..end],
          &mut self.heap,
          &mut self.heap_free,
        )
      } else {
        words[start..end].to_vec()
      };
      self.stack[arg.slots()].copy_from_slice(&slot_words);
      start = end;
    }
    Ok(())
  }

  /// Appends the result of export `export`'s last call to `out`,
  /// wire-encoded.
  pub(crate) fn read_export_result(&self, export: usize, out: &mut Vec<u32>) {
    let result = &self.code.exports[export].result;
    serialize_flat_value(
      &result.layout,
      &self.stack[result.slots()],
      &self.heap,
      out,
    );
  }

  /// How many words export `export`'s result takes, when it's flat.
  pub(crate) fn flat_export_result_words(
    &self,
    export: usize,
  ) -> Option<usize> {
    Some(self.export_plans[export].flat_result.as_ref()?.len())
  }

  /// The result of export `export`'s last call, when it's flat: its slot
  /// words, which are its wire words.
  pub(crate) fn flat_export_result(&self, export: usize) -> Option<&[u32]> {
    let slots = self.export_plans[export].flat_result.clone()?;
    Some(&self.stack[slots])
  }

  /// Releases the heap values export `export`'s last call was given, which
  /// its argument slots own (as a VM caller's copies into them do), so none
  /// outlives the call. The result slot only borrows its ids, from where the
  /// function's body computed it (a function's return is a plain move), so
  /// it's left as it is: the function's next run moves over it.
  pub(crate) fn release_export_arguments(&mut self, export: usize) {
    if self.export_plans[export].flat_arg_words.is_some() {
      return;
    }
    let export = &self.code.exports[export];
    for arg in export.args.iter() {
      if arg.layout.involves_heap() {
        let slots = arg.slots();
        release_flat_value_ids(
          &arg.layout,
          &self.stack[slots.clone()],
          &mut self.heap,
          &mut self.heap_free,
        );
        self.stack[slots].fill(0);
      }
    }
  }
}

impl BytecodeCompilationState {
  /// Records `implementation`, an `@external` function just compiled as
  /// function `function`, in the export table. Its declared parameters
  /// that are unitlike take no words, and have no slots: later passes
  /// removed them from the function.
  pub(crate) fn record_export(
    &mut self,
    implementation: &TopLevelFunction,
    function: usize,
  ) {
    let external = implementation
      .external
      .as_ref()
      .expect("recording an export of a function that isn't `@external`");
    let Type::Function(signature) =
      implementation.expression.data.unwrap_known()
    else {
      panic!("a compiled function without a function type")
    };
    let compiled = &self.finished_functions[function];
    let mut compiled_args = signature
      .args
      .iter()
      .map(|(arg, _)| arg.var_type.unwrap_known())
      .zip(compiled.arg_positions.iter().copied());
    let unitlike = |declared: &DeclaredValue| ExportedValue {
      ty: declared.ty.clone(),
      layout: ValueLayout::Flat { words: 0 },
      position: 0,
    };
    let args = external
      .args
      .iter()
      .map(|declared| {
        if declared.unitlike {
          return unitlike(declared);
        }
        let (ty, position) = compiled_args
          .next()
          .expect("an export's compiled function lost a parameter");
        ExportedValue {
          ty: declared.ty.clone(),
          layout: ValueLayout::of(&ty),
          position,
        }
      })
      .collect();
    assert!(
      compiled_args.next().is_none(),
      "an export's compiled function gained a parameter"
    );
    let result = if external.result.unitlike {
      unitlike(&external.result)
    } else {
      ExportedValue {
        ty: external.result.ty.clone(),
        layout: ValueLayout::of(&signature.return_type.unwrap_known()),
        position: compiled.stack_frame_start,
      }
    };
    let effects = implementation.effects_with(&mut self.effects_memo);
    let (reads, writes) = effects.read_and_written_globals();
    let shared_indices = |names: &mut dyn Iterator<Item = Arc<str>>| {
      let mut indices: Vec<u16> = names
        .filter_map(|name| self.shared_var_indices.get(&name).copied())
        .collect();
      indices.sort();
      indices.dedup();
      indices
    };
    let length_reads = effects.0.iter().filter_map(|effect| match effect {
      Effect::ReadsArrayLength(name) => Some(name.clone()),
      _ => None,
    });
    let adopts = shared_indices(
      &mut reads
        .into_iter()
        .chain(writes.iter().cloned())
        .chain(length_reads),
    );
    let publishes = shared_indices(&mut writes.into_iter());
    self.exports.push(Export {
      name: external.name.clone(),
      function: function as u32,
      args,
      result,
      adopts,
      publishes,
    });
  }
}
