//! The bytecode compiler: lowers a fully-validated `TypedExp` tree into
//! `Instruction`s for the VM in `crate::vm::bytecode`. The two halves only
//! meet through `Code` / `BytecodeProgram`.

use std::collections::{HashMap, HashSet};
use std::mem;
use std::ops::Range;
use std::slice;
use std::sync::{Arc, RwLock};

use fsexp::document::DocumentPosition;

use crate::Never;
use crate::parse::EaslMultiDocument;

use crate::compiler::builtins::{ASSIGNMENT_OPS, short_circuit_deciding_value};
use crate::compiler::closure_lift::{
  LiftedCapture, LiftedCaptures, global_read,
};
use crate::compiler::effects::Effect;
use crate::compiler::enums::Enum;
use crate::compiler::error::SourceTrace;
use crate::compiler::exp_builder::ExpBuilder;
use crate::compiler::expression::{Accessor, ExpKind, Number, TypedExp};
use crate::compiler::functions::{
  EffectsMemo, FunctionImplementationKind, Ownership, RefMutability,
  TopLevelFunction, extract_mat_size as parse_mat_size,
};
use crate::compiler::program::NameContext;
use crate::compiler::structs::AbstractStruct;
use crate::compiler::types::{
  ConcreteArraySize, Type, TypeDescription, TypeState, VariableKind,
};
use crate::compiler::vertex_inputs::{DrawArgs, is_draw_array};
use crate::midi_out::MidiOutKind;
use crate::render_settings::RenderSetting;
use crate::thread_sync::AtomicOp;
use crate::vm::bytecode::{
  BytecodeProgram, Code, DeferredCopyBack, Function, HostBinding,
  HostBindingStorage, HostDispatch, HostOp, Instruction, Op, SharedVarInfo,
  WindowQueryKind,
};
use crate::vm::exports::Export;

// =============================================================================
// Bytecode compilation
// =============================================================================
//
// Everything below this point is the bytecode compiler. The VM (above) and the
// compiler (below) only meet through the `Code` / `BytecodeProgram` types: the
// compiler emits a Code, the VM executes it.

#[derive(Debug, Clone)]
pub(crate) struct IntermediateBytecodeFunction {
  pub name: Arc<str>,
  pub(crate) instructions: Range<u32>,
  pub(crate) stack_frame_start: u16,
  pub(crate) arg_positions: Vec<u16>,
  pub(crate) arg_sizes: Vec<u16>,
  /// Scratch slots (start, size) that every value copy in this function
  /// shares for the destination's old words (see `emit_copy_with_plan`).
  pub(crate) copy_scratch: Option<(u16, u16)>,
}

/// Where a per-usage-specialized function's argument lives at one call
/// site. Owned args and most ref args are stack slots; a runtime-sized
/// *global* passed by reference binds to its dynamic-memory region
/// instead — the specialized body then compiles the param's element and
/// length accesses to the same direct region ops (`DynLen`/`DynLoad`/
/// `DynStore`) as reads of the global itself: true aliasing, no
/// per-call copy of the array.
#[derive(Clone, Copy, PartialEq, Eq, Hash)]
pub(crate) enum RefArgBinding {
  Slot(u16),
  DynRegion { region: u16, stride: u16 },
}

/// A write-back recorded while compiling a mutable-position element
/// lookup, emitted when the enclosing application's arguments and call
/// have all been compiled (the flush at the end of the Application arm).
/// Simple write-backs are pre-built instructions; embedding-element
/// containers need a multi-instruction ownership sequence whose jumps
/// must be materialized at the flush position, so they carry the
/// ingredients instead.
/// How the enclosing context consumes an expression's compiled result —
/// the three-valued replacement for the old ref-position bool. `Value`:
/// an owned result slot. `Ref`: the storage will be read through (a bare
/// `@ref` arg) — element lookups preload without registering write-backs
/// (writes through an immutable ref are compile errors, so storing the
/// unchanged temp back would be pure waste), though embedding-element
/// temps still promote their snapshot ids (an intervening mutation
/// elsewhere in the argument list could otherwise free them) and release
/// them at flush. `MutRef`: mutable aliasing (`@var @ref` args,
/// assignment left-hand sides) — the full preload + pending-write-back
/// convention.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum CompilePosition {
  Value,
  Ref,
  MutRef,
}

impl CompilePosition {
  pub(crate) fn from_ownership(ownership: Ownership) -> Self {
    match ownership {
      Ownership::Owned => CompilePosition::Value,
      Ownership::Reference
      | Ownership::Pointer(_, RefMutability::Immutable) => CompilePosition::Ref,
      Ownership::MutableReference
      | Ownership::Pointer(_, RefMutability::Mutable) => {
        CompilePosition::MutRef
      }
    }
  }
}

pub(crate) enum PendingWriteBack {
  Raw(Instruction),
  /// Ownership-correct element write-back into an embedding-element
  /// container (see `emit_owned_element_write_back`).
  Embedding {
    container: EmbeddingContainer,
    index_slot: u16,
    temp: u16,
    stride: u16,
    element_type: Type,
  },
  /// Ownership-correct element write-back into a slot-resident
  /// fixed-size array whose element type involves heap ids (is one, or
  /// embeds them): release the array's current element ids (loaded to
  /// scratch), then `ArrayStore` the temp in, transferring its claims.
  /// No ensure-unique — fixed arrays are never `Arc`-shared.
  FixedArray {
    base_slot: u16,
    index_slot: u16,
    temp: u16,
    element_size: u16,
    element_type: Type,
  },
  /// Releases an immutable-ref-position temp's owned snapshot claims
  /// after the call: embedding-element temps promote at preload for
  /// snapshot integrity, and with no store transferring those claims
  /// into a container, they must be dropped at flush or they'd
  /// accumulate one net claim per execution. `HeapRelease` zeroes the
  /// slots it releases, so the temp is left stale-unclaimed like its
  /// mutable siblings.
  ReleaseTemp {
    temp: u16,
    element_type: Type,
  },
}

pub(crate) struct PendingRefFnUsage {
  pub name: Arc<str>,
  pub(crate) fn_dispatch_position: u32,
  /// `(arg index, patch group)` of the placeholder copy group emitted for
  /// each *owned* arg — ref args get no placeholders at all (they aren't
  /// copied at the call boundary; the per-usage specialization binds them
  /// directly to the caller's storage). The group's source slots, sizes,
  /// and jump targets are all filled at emission; resolution patches only
  /// the destination-relative operands the group recorded.
  pub(crate) arg_move_positions: Vec<(usize, PendingCopyGroup)>,
  pub(crate) return_move_position: u32,
  pub(crate) arg_positions: Vec<RefArgBinding>,
}

enum PatchedOperand {
  ReturnPosition,
  FirstArg,
}

struct PendingPatch {
  instruction_offset: u32,
  operand: PatchedOperand,
  dest_offset: u16,
}

/// A copy sequence emitted before its destination slots exist (the owned
/// args of a not-yet-specialized ref-arg callee). Instead of re-deriving
/// the sequence's shape at resolution time, emission records exactly which
/// operands are destination-relative and at what offset; `apply` rewrites
/// them once the destination is known. Everything else in the group —
/// sources, sizes, condition/constant slots, jump targets (absolute
/// instruction indices; the group is patched in place, never relocated) —
/// is final at emission.
pub(crate) struct PendingCopyGroup {
  start_position: u32,
  patches: Vec<PendingPatch>,
}

impl PendingCopyGroup {
  fn new(start_position: u32) -> Self {
    Self {
      start_position,
      patches: vec![],
    }
  }
  fn record(&mut self, position: u32, operand: PatchedOperand, offset: u16) {
    self.patches.push(PendingPatch {
      instruction_offset: position - self.start_position,
      operand,
      dest_offset: offset,
    });
  }
  pub fn apply(&self, instructions: &mut [Instruction], dest: u16) {
    for patch in self.patches.iter() {
      let instruction = &mut instructions
        [(self.start_position + patch.instruction_offset) as usize];
      match patch.operand {
        PatchedOperand::ReturnPosition => {
          instruction.return_position = dest + patch.dest_offset;
        }
        PatchedOperand::FirstArg => {
          instruction.arg_positions[0] = dest + patch.dest_offset;
        }
      }
    }
  }
}

/// A `spawn-window` whose frame closure has a captured scope. The frame fn
/// is a ref-arg function (its scope param is a mutable reference), so like
/// any other ref-arg usage it gets a per-usage specialized compile — but
/// it's invoked by the host through a function index rather than an
/// `InvokeFunction` instruction, so what gets patched after the deferred
/// compile is the `HostOp::SpawnWindow` payload instead of a call
/// instruction.
pub(crate) struct PendingFrameFnUsage {
  pub name: Arc<str>,
  pub(crate) host_op_index: usize,
  pub(crate) scope_slot: u16,
}

/// The dispatch copy-backs the CPU runtime defers (`Op::Defer`): a
/// dispatched closure's write to a capture stays in the capture's global,
/// on the GPU, until CPU code touches the captured location, which checks
/// first (`Op::ResolveDeferred`, at every access whose storage overlaps a
/// location). A location is registered when its storage is allocated, which
/// comes before any access to it is compiled: a `let`-bound `@var` whose
/// value can't dispatch, a frame closure's scope, or a global only the VM
/// holds, at the paths `DeferralCandidates` found copy-backs may target.
/// Each drops its deferrals when its storage gets a new value. A copy-back
/// into a place that isn't a registered location stays eager.
#[derive(Default)]
pub(crate) struct LazyCopyBacks {
  /// The written, unsplit capture globals copy-backs can be deferred from,
  /// with their indices into `BytecodeProgram::deferred_owners`.
  pub(crate) owners: HashMap<Arc<str>, u16>,
  /// Where copy-backs may be deferred to.
  pub(crate) candidates: DeferralCandidates,
  /// The locations (start slot and size) registered so far, by their
  /// indices into `BytecodeProgram::deferred`.
  pub(crate) locations: Vec<(u16, u16)>,
  /// The copy-backs this compile defers: their locations' indices, owners,
  /// and capture globals, the captured values' types, and the copy-backs'
  /// source positions (`Code::deferred_copy_backs`, in order).
  copy_backs: Vec<(u16, u16, Arc<str>, Type, SourceTrace)>,
  /// Set while compiling a place whose enclosing access checks it itself:
  /// a field of it, or a reference to it passed to a function, whose own
  /// accesses check.
  skip_place_check: bool,
  /// Set while compiling the copy-back functions, which run with their
  /// locations' deferrals already cleared.
  compiling_copy_backs: bool,
}

/// The places, as field paths from a variable, that a dispatch's copy-back
/// may be deferred into (see `LazyCopyBacks`), found before compiling: each
/// copy-back's target, and for one reached through a by-reference
/// parameter, the places the parameter is given at each call (a frame
/// closure's scope parameter, the scope `spawn-window` is given). Missing
/// one only leaves its copy-backs eager, and an extra one only adds checks
/// that never fire.
#[derive(Default)]
pub(crate) struct DeferralCandidates {
  globals: HashMap<Arc<str>, Vec<Vec<Arc<str>>>>,
  /// By function and local.
  locals: HashMap<(Arc<str>, Arc<str>), Vec<Vec<Arc<str>>>>,
  /// By frame function, paths within its scope.
  frame_scopes: HashMap<Arc<str>, Vec<Vec<Arc<str>>>>,
}

/// A place as a variable and the fields leading into it, when it's one.
fn field_path(place: &TypedExp) -> Option<(Arc<str>, Vec<Arc<str>>)> {
  match &place.kind {
    ExpKind::Name(name) => Some((name.clone(), vec![])),
    ExpKind::Access(Accessor::Field(field), inner) => {
      let (root, mut path) = field_path(inner)?;
      path.push(field.clone());
      Some((root, path))
    }
    _ => None,
  }
}

impl DeferralCandidates {
  /// The candidates in `functions`, whose copy-backs are assignments from
  /// the globals in `owners`; `globals` names the program's top-level vars.
  pub(crate) fn find(
    functions: &[(Arc<str>, Arc<RwLock<TopLevelFunction>>)],
    globals: &HashSet<Arc<str>>,
    owners: &HashMap<Arc<str>, u16>,
  ) -> Self {
    let parameters: HashMap<&Arc<str>, Vec<(Arc<str>, Ownership)>> = functions
      .iter()
      .filter_map(|(name, f)| {
        let f = f.read().unwrap();
        let ExpKind::Function(params, _) = &f.expression.kind else {
          return None;
        };
        let Type::Function(signature) = f.expression.data.unwrap_known() else {
          return None;
        };
        (params.len() == signature.args.len()).then(|| {
          let params = params
            .iter()
            .zip(signature.args.iter())
            .map(|((param, _), (arg, _))| {
              (param.clone(), arg.var_type.ownership)
            })
            .collect();
          (name, params)
        })
      })
      .collect();
    // Copy-back targets, the places each by-reference parameter is given,
    // and the frame functions, from every body.
    let mut targets: Vec<(Arc<str>, Arc<str>, Vec<Arc<str>>)> = vec![];
    let mut given: HashMap<
      (Arc<str>, Arc<str>),
      Vec<(Arc<str>, Arc<str>, Vec<Arc<str>>)>,
    > = HashMap::new();
    let mut frame_functions: HashSet<Arc<str>> = HashSet::new();
    for (name, f) in functions {
      let f = f.read().unwrap();
      f.expression
        .walk(&mut |exp| {
          let ExpKind::Application(callee, args) = &exp.kind else {
            return Ok::<bool, Never>(true);
          };
          let ExpKind::Name(callee) = &callee.kind else {
            return Ok(true);
          };
          if &**callee == "="
            && let ExpKind::Name(global) = &args[1].kind
            && owners.contains_key(global)
            && let Some((root, path)) = field_path(&args[0])
          {
            targets.push((name.clone(), root, path));
          } else if &**callee == "spawn-window"
            && let Some(frame) = args.first().and_then(|arg| {
              arg.data.with_dereferenced(|state| match state {
                TypeState::Known(Type::Function(signature)) => signature
                  .abstract_ancestor
                  .as_ref()
                  .map(|ancestor| ancestor.read().unwrap().name.clone()),
                _ => None,
              })
            })
          {
            frame_functions.insert(frame);
          } else if let Some(params) = parameters.get(callee)
            && params.len() == args.len()
          {
            for ((param, ownership), arg) in params.iter().zip(args.iter()) {
              if *ownership != Ownership::Owned
                && let Some((root, path)) = field_path(arg)
              {
                given
                  .entry((callee.clone(), param.clone()))
                  .or_default()
                  .push((name.clone(), root, path));
              }
            }
          }
          Ok(true)
        })
        .unwrap();
    }
    let mut candidates = Self::default();
    let mut seen = HashSet::new();
    while let Some((function, root, path)) = targets.pop() {
      if !seen.insert((function.clone(), root.clone(), path.clone())) {
        continue;
      }
      let params = parameters.get(&function);
      if let Some(params) = params
        && let Some(index) = params.iter().position(|(param, _)| *param == root)
      {
        if index + 1 == params.len() && frame_functions.contains(&function) {
          candidates
            .frame_scopes
            .entry(function.clone())
            .or_default()
            .push(path.clone());
        }
        for (caller, caller_root, caller_path) in
          given.get(&(function, root)).into_iter().flatten()
        {
          let mut full_path = caller_path.clone();
          full_path.extend(path.iter().cloned());
          targets.push((caller.clone(), caller_root.clone(), full_path));
        }
      } else if globals.contains(&root) {
        candidates.globals.entry(root).or_default().push(path);
      } else {
        candidates
          .locals
          .entry((function, root))
          .or_default()
          .push(path);
      }
    }
    candidates
  }
}

/// A variable whose storage can hold deferred locations.
pub(crate) enum VariableStorage<'a> {
  Local(&'a Arc<str>),
  FrameScope(&'a Arc<str>),
}

impl LazyCopyBacks {
  /// The indices of the locations overlapping slots `start..start + size`.
  fn overlapping_locations(&self, start: u16, size: u16) -> Vec<u16> {
    let end = u32::from(start) + u32::from(size);
    self
      .locations
      .iter()
      .enumerate()
      .filter(|&(_, &(location, location_size))| {
        u32::from(location) < end
          && u32::from(start) < u32::from(location) + u32::from(location_size)
      })
      .map(|(index, _)| index as u16)
      .collect()
  }
  /// The index of the copy-back of `global` (owner `owner`) into location
  /// `location`, registered if it's new.
  fn copy_back(
    &mut self,
    location: u16,
    owner: u16,
    global: &Arc<str>,
    value_type: &Type,
    source_trace: &SourceTrace,
  ) -> u16 {
    let existing = self
      .copy_backs
      .iter()
      .position(|(l, o, ..)| *l == location && *o == owner);
    existing.unwrap_or_else(|| {
      self.copy_backs.push((
        location,
        owner,
        global.clone(),
        value_type.clone(),
        source_trace.clone(),
      ));
      self.copy_backs.len() - 1
    }) as u16
  }
}

pub(crate) struct BytecodeCompilationState {
  pub(crate) consumed_stack_space: u16,
  /// CPU-runtime mode: compile the `@cpu` entry and its callees, lowering
  /// CPU-exclusive builtins to host ops and emitting sync-check
  /// instructions. False for audio-mode compilation (the current default),
  /// which never emits `Op::HostCall`.
  pub(crate) cpu_mode: bool,
  pub(crate) host_ops: Vec<HostOp>,
  pub(crate) host_types: Vec<Type>,
  pub(crate) host_strings: Vec<Arc<str>>,
  pub(crate) host_bindings: Vec<HostBinding>,
  pub(crate) host_dispatches: Vec<HostDispatch>,
  /// Name → index into `host_bindings` for GPU-bound globals.
  pub(crate) binding_indices: HashMap<Arc<str>, u16>,
  /// Globals whose values live host-side (textures) rather than in VM
  /// stack slots or dynamic memory; also includes runtime-sized arrays (for
  /// binding-indexed host ops like `PrintBinding` and the sync checks).
  pub(crate) dynamic_globals: HashMap<Arc<str>, u16>,
  /// Runtime-sized array globals: name → (region index into
  /// `BytecodeProgram::dyn_memory`, element stride in words). Element and
  /// length accesses compile to the direct `Dyn*` opcodes.
  pub(crate) dynamic_array_memory: HashMap<Arc<str>, (u16, u16)>,
  /// Regions of runtime-sized globals whose elements are heap values;
  /// carried into `Code::cell_regions`.
  pub(crate) cell_regions: Vec<u16>,
  /// Thread-shared globals: name → index into `shared_vars`. Populated for
  /// both compilation modes; drives `MarkSharedDirty` emission.
  pub(crate) shared_var_indices: HashMap<Arc<str>, u16>,
  /// The shared globals holding atomics (`SharedVarInfo::atomic`), which
  /// live in shared words: reads load them, writes store them, and atomic
  /// ops act on them directly.
  pub shared_atomics: HashSet<Arc<str>>,
  /// Storage records for the shared globals, index-aligned with the sorted
  /// shared-name list; filled during global allocation, carried into
  /// `Code::shared_vars`.
  pub shared_vars: Vec<Option<SharedVarInfo>>,
  pub globals: HashMap<Arc<str>, u16>,
  /// Name, base stack slot, and size in u32 slots of each global, in
  /// declaration order. Carried into `Code::globals` by `finalize` so
  /// external integrations can locate globals in the running program.
  pub(crate) global_slots: Vec<(Arc<str>, u16, u16)>,
  pub locals: HashMap<Arc<str>, u16>,
  /// Locals whose storage nothing changes while they're in scope: `match`
  /// payload bindings, which alias the matched value (snapshotted first
  /// when an arm could write it). An immutable `let` of a field of one
  /// aliases it instead of copying (see the `Let` arm).
  pub(crate) stable_locals: HashSet<Arc<str>>,
  /// Monomorphized name → base name, from the program's `NameContext`. Used
  /// to resolve monomorphized unit-variant constant names (e.g.
  /// `None_Option_f32`) back to the base variant names (`None`) that enum
  /// types' variant lists hold.
  pub(crate) monomorphized_to_base_names: HashMap<Arc<str>, Arc<str>>,
  pub(crate) instructions: Vec<Instruction>,
  pub(crate) finished_functions: Vec<IntermediateBytecodeFunction>,
  pub(crate) loop_start_instructions: Vec<u32>,
  pub(crate) break_jump_instruction_positions: Vec<Vec<u32>>,
  pub(crate) continue_jump_instruction_positions: Vec<Vec<u32>>,
  pub(crate) ref_arg_functions: Vec<(Arc<str>, Arc<RwLock<TopLevelFunction>>)>,
  pub(crate) current_function: Option<IntermediateBytecodeFunction>,
  pub(crate) pending_ref_arg_function_usages: Vec<PendingRefFnUsage>,
  /// Each per-usage ref-arg specialization compiled so far, by function
  /// and the storage its reference args bind to, with its index in
  /// `finished_functions`. Usages binding the same storage share one: its
  /// code depends on nothing else about the call site, and without
  /// recursion it's never running twice at once.
  pub(crate) ref_arg_specializations:
    HashMap<(Arc<str>, Vec<(usize, RefArgBinding)>), usize>,
  pub(crate) pending_frame_fn_usages: Vec<PendingFrameFnUsage>,
  pub(crate) array_mut_ref_store_instructions: Vec<Vec<PendingWriteBack>>,
  /// Lifted-capture records by entry fn name, copied from the validated
  /// `Program` (see `LiftedCaptures`); consumed by the audio-seed and
  /// dispatched-capture emitters.
  pub(crate) lifted_audio_captures: HashMap<Arc<str>, Arc<LiftedCaptures>>,
  pub(crate) lifted_gpu_captures: HashMap<Arc<str>, Arc<LiftedCaptures>>,
  /// Region bindings for the function currently being compiled as a
  /// per-usage ref-arg specialization, keyed by arg index. Set by
  /// `TopLevelFunction::compile_to_bytecode` just before the body
  /// compiles; the `Function` arm consumes it, registering each such
  /// param in `dynamic_array_memory` (and unregistering it after the
  /// body) instead of binding a local slot.
  pub(crate) pending_ref_region_params: HashMap<usize, (u16, u16)>,
  /// Callee effects for the whole compilation, which only reads function
  /// bodies (so no memoized entry can go stale).
  pub(crate) effects_memo: EffectsMemo,
  /// Set while compiling an assignment's target when
  /// `TypedExp::takes_target_elements` allows it: the element lookups
  /// along the target move elements holding heap values out of their
  /// containers (`Op::DynTake`/`HeapTake`) instead of sharing them, so
  /// storing into them copies nothing, and their write-backs move them back
  /// (`Op::DynPut`/`HeapPut`).
  pub(crate) take_elements: bool,
  /// `Code::source_positions` and `Code::instruction_sources` so far, and
  /// each position's index.
  source_positions: Vec<DocumentPosition>,
  source_position_indices: HashMap<DocumentPosition, u32>,
  instruction_sources: Vec<(u32, u32)>,
  /// The index of the source position instructions are being compiled
  /// from, `u32::MAX` for none.
  current_source: u32,
  /// `Code::documents`.
  pub documents: Option<Arc<EaslMultiDocument>>,
  pub(crate) lazy: LazyCopyBacks,
  /// `Code::exports`.
  pub(crate) exports: Vec<Export>,
}

impl BytecodeCompilationState {
  pub fn new() -> Self {
    Self {
      consumed_stack_space: 0,
      cpu_mode: false,
      host_ops: vec![],
      host_types: vec![],
      host_strings: vec![],
      host_bindings: vec![],
      host_dispatches: vec![],
      binding_indices: HashMap::new(),
      dynamic_globals: HashMap::new(),
      dynamic_array_memory: HashMap::new(),
      cell_regions: vec![],
      shared_var_indices: HashMap::new(),
      shared_atomics: HashSet::new(),
      shared_vars: vec![],
      globals: HashMap::new(),
      global_slots: vec![],
      locals: HashMap::new(),
      stable_locals: HashSet::new(),
      monomorphized_to_base_names: HashMap::new(),
      instructions: vec![],
      finished_functions: vec![],
      current_function: None,
      loop_start_instructions: vec![],
      break_jump_instruction_positions: vec![],
      continue_jump_instruction_positions: vec![],
      pending_ref_region_params: HashMap::new(),
      ref_arg_functions: vec![],
      pending_ref_arg_function_usages: vec![],
      ref_arg_specializations: HashMap::new(),
      pending_frame_fn_usages: vec![],
      array_mut_ref_store_instructions: vec![],
      lifted_audio_captures: HashMap::new(),
      lifted_gpu_captures: HashMap::new(),
      effects_memo: EffectsMemo::default(),
      take_elements: false,
      source_positions: vec![],
      source_position_indices: HashMap::new(),
      instruction_sources: vec![],
      current_source: u32::MAX,
      documents: None,
      lazy: LazyCopyBacks::default(),
      exports: vec![],
    }
  }
  /// Compiles the instructions `compile` emits as compiled from `position`,
  /// returning what it returns.
  fn compiling_from<T>(
    &mut self,
    position: &DocumentPosition,
    compile: impl FnOnce(&mut Self) -> T,
  ) -> T {
    let index = match self.source_position_indices.get(position) {
      Some(&index) => index,
      None => {
        let index = self.source_positions.len() as u32;
        self.source_positions.push(position.clone());
        self.source_position_indices.insert(position.clone(), index);
        index
      }
    };
    let enclosing = std::mem::replace(&mut self.current_source, index);
    let result = compile(self);
    self.current_source = enclosing;
    result
  }
  /// `size` slots of the current function's shared copy scratch (see
  /// `emit_copy_with_plan`), growing it when it's too small; fresh slots
  /// outside a function.
  fn copy_scratch(&mut self, size: u16) -> u16 {
    if let Some(function) = &self.current_function
      && let Some((start, available)) = function.copy_scratch
      && available >= size
    {
      return start;
    }
    let start = self.take_stack_slot(size);
    if let Some(function) = &mut self.current_function {
      function.copy_scratch = Some((start, size));
    }
    start
  }
  pub(crate) fn take_stack_slot(&mut self, size: u16) -> u16 {
    let i = self.consumed_stack_space;
    self.consumed_stack_space = self
      .consumed_stack_space
      .checked_add(size)
      .unwrap_or_else(|| {
        panic!(
          "the VM's 65536 slots ran out compiling `{}`",
          self
            .current_function
            .as_ref()
            .map_or("the program's globals", |f| &*f.name)
        )
      });
    i as u16
  }
  pub(crate) fn open_function(&mut self, name: Arc<str>, return_size: u16) {
    let instruction_start = self.instructions.len() as u32;
    self.current_function = Some(IntermediateBytecodeFunction {
      name,
      instructions: instruction_start..instruction_start,
      stack_frame_start: self.consumed_stack_space,
      arg_positions: vec![],
      arg_sizes: vec![],
      copy_scratch: None,
    });
    // Reserve the return slot(s) at the very start of the frame, before
    // any arg or body-temp allocation. The return value must not
    // time-share a slot with anything else: a slot that holds a heap id
    // during the body carries a release-on-overwrite obligation, and a
    // scalar return written over it would poison the next execution's
    // release (float bits misread as a heap id) and leak the cell.
    self.take_stack_slot(return_size);
    self.current_source = u32::MAX;
  }
  pub(crate) fn close_function(&mut self) {
    let mut f = self.current_function.take().unwrap();
    f.instructions.end = self.instructions.len() as u32;
    self.finished_functions.push(f);
  }
  pub(crate) fn push_instruction(&mut self, instruction: Instruction) {
    if self.instruction_sources.last().map(|&(_, source)| source)
      != Some(self.current_source)
    {
      self
        .instruction_sources
        .push((self.instructions.len() as u32, self.current_source));
    }
    self.instructions.push(instruction);
  }
  /// Emits an ownership-correct copy of a `t`-typed value from `src` to
  /// `dest` (see `HeapCopyPlan`). Flat values cost the same single `Move`
  /// as always; aggregates with embedded heap ids additionally release
  /// the destination's old ids before the move and promote the copied
  /// (borrowed) ids to owned shares after it — O(1) per statically-placed
  /// heap field, plus a discriminant compare-and-skip per heap-bearing
  /// enum variant.
  /// Replaces the contents of the runtime-sized global in region `memory`
  /// with those of the heap value in `src_slot`, whose elements are of type
  /// `element_type`.
  pub(crate) fn emit_region_assignment(
    &mut self,
    memory: u16,
    src_slot: u16,
    element_type: &Type,
  ) {
    let embedding_fixups =
      BytecodeCompilationState::embedding_element_fixups(element_type);
    let stride = vm_stack_size(element_type);
    // The region owns its elements' embedded ids: release the old contents
    // before the wholesale replacement, and re-own the fresh words after
    // (`RegionFromHeap`'s clone copies the cell's ids in as borrows).
    if let Some(fixups) = &embedding_fixups {
      self.emit_release_container_elements(
        EmbeddingContainer::Region(memory),
        stride,
        fixups,
      );
    }
    self.push_instruction(Instruction {
      op: Op::RegionFromHeap,
      arg_positions: [memory, src_slot, 0],
      return_position: 0,
    });
    if let Some(fixups) = &embedding_fixups {
      self.emit_reown_container_elements(
        EmbeddingContainer::Region(memory),
        stride,
        fixups,
      );
    }
  }
  pub(crate) fn emit_value_copy(
    &mut self,
    src: u16,
    size: u16,
    dest: u16,
    t: &Type,
  ) {
    if size == 0 {
      return;
    }
    let plan = HeapCopyPlan::for_type(t);
    self.emit_copy_with_plan(src, size, dest, t, &plan, &mut None);
  }
  /// The copy emitter behind `emit_value_copy`. With `pending: Some`, the
  /// destination isn't known yet (a ref-fn placeholder group, patched at
  /// specialization time): `dest` must be 0 and every destination-relative
  /// operand is recorded in the group instead of being computed.
  fn emit_copy_with_plan(
    &mut self,
    src: u16,
    size: u16,
    dest: u16,
    t: &Type,
    plan: &HeapCopyPlan,
    pending: &mut Option<PendingCopyGroup>,
  ) {
    match plan {
      HeapCopyPlan::WholeHeap => {
        if pending.is_none() {
          self.emit_container_dest_hygiene(dest, t);
        }
        self.emit_copy_instruction(Op::HeapCopy, [src, 0, 0], dest, 0, pending);
      }
      HeapCopyPlan::Flat => {
        self.emit_copy_instruction(Op::Move, [src, size, 0], dest, 0, pending);
      }
      HeapCopyPlan::Fixups(fixups) => {
        // The old value's ids are released only after the new value's are
        // promoted: a source that borrows the destination's own ids
        // (`(= b b)`, or a value read out of the destination) would
        // otherwise promote ids the release had just freed. So the old
        // words are saved to scratch first and released from there.
        // The old words are only needed until the release just below, so
        // every copy in the function can share one scratch area (big
        // structs copied at many places would otherwise each take their
        // own, and slots are few).
        let old = self.copy_scratch(size);
        let dest_source = if let Some(group) = pending {
          group.record(
            self.instructions.len() as u32,
            PatchedOperand::FirstArg,
            0,
          );
          0
        } else {
          dest
        };
        self.push_instruction(Instruction {
          op: Op::Move,
          arg_positions: [dest_source, size, 0],
          return_position: old,
        });
        self.emit_copy_instruction(Op::Move, [src, size, 0], dest, 0, pending);
        self.emit_heap_fixups(fixups, Op::HeapPromote, dest, pending);
        self.emit_heap_fixups(fixups, Op::HeapRelease, old, &mut None);
      }
    }
  }
  /// Emits one phase — `HeapRelease` or `HeapPromote` — of a fixup set
  /// against a copy destination. Static offsets emit unconditionally.
  /// Each enum region emits, per heap-bearing variant, a discriminant
  /// compare and a conditional skip over that variant's fixups (recursing
  /// for nested regions). The discriminant is read from the *destination*,
  /// which during the release phase (before the Move) holds the old
  /// value's discriminant and during the promote phase (after it) the
  /// newly copied value's — exactly the two variants whose payloads each
  /// phase must touch. A first-ever execution reads a zeroed destination:
  /// discriminant 0 with zeroed payload words, whose releases no-op.
  fn emit_heap_fixups(
    &mut self,
    fixups: &HeapFixups,
    op: Op,
    dest: u16,
    pending: &mut Option<PendingCopyGroup>,
  ) {
    for offset in fixups.static_offsets.iter() {
      self.emit_copy_instruction(op, [0, 0, 0], dest, *offset, pending);
    }
    for region in fixups.enum_regions.iter() {
      for (variant_index, variant_fixups) in region.variants.iter().enumerate()
      {
        if variant_fixups.is_empty() {
          continue;
        }
        let index_slot = self.emit_u32_constant(variant_index as u32);
        let condition_slot = self.take_stack_slot(1);
        let discriminant_slot = if let Some(group) = pending {
          group.record(
            self.instructions.len() as u32,
            PatchedOperand::FirstArg,
            region.discriminant_offset,
          );
          0
        } else {
          dest + region.discriminant_offset
        };
        self.push_instruction(Instruction {
          op: Op::IsEqualU32,
          arg_positions: [discriminant_slot, index_slot, 0],
          return_position: condition_slot,
        });
        let jump_position = self.instructions.len();
        self.push_instruction(Instruction {
          op: Op::JumpWhenNot,
          arg_positions: [condition_slot, 0, 0],
          return_position: 0,
        });
        self.emit_heap_fixups(variant_fixups, op, dest, pending);
        let after_variant = self.instructions.len() as u32;
        self.instructions[jump_position].arg_positions[1] =
          (after_variant >> 16) as u16;
        self.instructions[jump_position].arg_positions[2] =
          after_variant as u16;
      }
    }
  }
  /// Emits one instruction of a copy sequence whose `return_position` is
  /// destination-relative, either computing it directly or recording a
  /// patch in the pending group.
  fn emit_copy_instruction(
    &mut self,
    op: Op,
    arg_positions: [u16; 3],
    dest: u16,
    dest_offset: u16,
    pending: &mut Option<PendingCopyGroup>,
  ) {
    let return_position = if let Some(group) = pending {
      group.record(
        self.instructions.len() as u32,
        PatchedOperand::ReturnPosition,
        dest_offset,
      );
      0
    } else {
      dest + dest_offset
    };
    self.push_instruction(Instruction {
      op,
      arg_positions,
      return_position,
    });
  }

  /// The fixups of a container's *element* layout when its flat words
  /// embed heap ids without being one — the `DynMemory::Words`-with-ids
  /// case (`[(Option [f32])]`, `[Packet]`-with-dyn-field). Heap-value
  /// elements (`[[f32]]`, `[String]`) use `Cells` storage and return
  /// None, as do flat elements.
  fn embedding_element_fixups(element_type: &Type) -> Option<HeapFixups> {
    if is_heap_value_type(element_type) {
      return None;
    }
    let mut fixups = HeapFixups::default();
    collect_heap_fixups(element_type, 0, &mut fixups);
    (!fixups.is_empty()).then_some(fixups)
  }
  /// Emits a compile-time loop over a container's elements, running
  /// `body` per element with the element's words staged in `scratch`
  /// (the closure also decides whether the possibly-mutated scratch is
  /// written back). `length_of` and the load/store per backend are
  /// provided by the two public wrappers below.
  fn emit_element_loop(
    &mut self,
    length_source: EmbeddingContainer,
    stride: u16,
    write_back: bool,
    body: impl FnOnce(&mut Self, u16),
  ) {
    let length_slot = self.take_stack_slot(1);
    let (length_op, length_args) = match length_source {
      EmbeddingContainer::Cell(id_slot) => (Op::HeapLen, [id_slot, 0, 0]),
      EmbeddingContainer::Region(memory) => (Op::DynLen, [memory, stride, 0]),
    };
    self.push_instruction(Instruction {
      op: length_op,
      arg_positions: length_args,
      return_position: length_slot,
    });
    let index_slot = self.take_stack_slot(1);
    let one_slot = self.emit_u32_constant(1);
    self.push_instruction(Instruction {
      op: Op::Constant,
      arg_positions: [0, 0, 0],
      return_position: index_slot,
    });
    let loop_start = self.instructions.len() as u32;
    let condition_slot = self.take_stack_slot(1);
    self.push_instruction(Instruction {
      op: Op::LessThanU32,
      arg_positions: [index_slot, length_slot, 0],
      return_position: condition_slot,
    });
    let exit_jump = self.instructions.len();
    self.push_instruction(Instruction {
      op: Op::JumpWhenNot,
      arg_positions: [condition_slot, 0, 0],
      return_position: 0,
    });
    let scratch = self.take_stack_slot(stride);
    self.push_instruction(match length_source {
      EmbeddingContainer::Cell(id_slot) => Instruction {
        op: Op::HeapLoad,
        arg_positions: [id_slot, index_slot, stride],
        return_position: scratch,
      },
      EmbeddingContainer::Region(memory) => Instruction {
        op: Op::DynLoad,
        arg_positions: [memory, index_slot, stride],
        return_position: scratch,
      },
    });
    body(self, scratch);
    if write_back {
      self.push_instruction(match length_source {
        EmbeddingContainer::Cell(id_slot) => Instruction {
          op: Op::HeapStore,
          arg_positions: [id_slot, index_slot, scratch],
          return_position: stride,
        },
        EmbeddingContainer::Region(memory) => Instruction {
          op: Op::DynStore,
          arg_positions: [memory, index_slot, scratch],
          return_position: stride,
        },
      });
    }
    self.push_instruction(Instruction {
      op: Op::PlusU32,
      arg_positions: [index_slot, one_slot, 0],
      return_position: index_slot,
    });
    self.push_instruction(Instruction {
      op: Op::Jump,
      arg_positions: [(loop_start >> 16) as u16, loop_start as u16, 0],
      return_position: 0,
    });
    let after = self.instructions.len() as u32;
    self.instructions[exit_jump].arg_positions[1] = (after >> 16) as u16;
    self.instructions[exit_jump].arg_positions[2] = after as u16;
  }
  /// Re-owns a container's embedded element ids in place: each element's
  /// id words (borrows of whatever slots the container was built from)
  /// are replaced with fresh owned `Arc` shares, so the container's own
  /// words keep the cells alive regardless of what the source sites do
  /// next. Runs after any op that clones foreign words into a container
  /// (`HeapFromSlots`, `RegionFromHeap`, `HeapFromRegion`).
  fn emit_reown_container_elements(
    &mut self,
    container: EmbeddingContainer,
    stride: u16,
    fixups: &HeapFixups,
  ) {
    self.emit_element_loop(container, stride, true, |state, scratch| {
      state.emit_heap_fixups(fixups, Op::HeapPromote, scratch, &mut None);
    });
  }
  /// Releases every element's embedded ids — the mirror of re-owning,
  /// run before a container's contents are discarded (whole-region
  /// overwrite, or a cell about to be freed).
  fn emit_release_container_elements(
    &mut self,
    container: EmbeddingContainer,
    stride: u16,
    fixups: &HeapFixups,
  ) {
    self.emit_element_loop(container, stride, false, |state, scratch| {
      state.emit_heap_fixups(fixups, Op::HeapRelease, scratch, &mut None);
    });
  }
  /// Destination hygiene for slots about to be overwritten with a fresh
  /// container id: when this site's previous execution left a container
  /// here holding the last share of its cell, release the embedded
  /// element ids before the op's drop-on-overwrite frees the cell
  /// itself. Skipped when the slot's old cell is still shared — the
  /// other holders keep the elements alive.
  fn emit_container_dest_hygiene(&mut self, dest: u16, container_type: &Type) {
    let Type::Array(Some(ConcreteArraySize::Unsized), element_type) =
      container_type
    else {
      return;
    };
    let element_type = element_type.unwrap_known();
    let Some(fixups) = Self::embedding_element_fixups(&element_type) else {
      return;
    };
    let stride = vm_stack_size(&element_type);
    let unique_slot = self.take_stack_slot(1);
    self.push_instruction(Instruction {
      op: Op::HeapUnique,
      arg_positions: [dest, 0, 0],
      return_position: unique_slot,
    });
    let skip_jump = self.instructions.len();
    self.push_instruction(Instruction {
      op: Op::JumpWhenNot,
      arg_positions: [unique_slot, 0, 0],
      return_position: 0,
    });
    self.emit_release_container_elements(
      EmbeddingContainer::Cell(dest),
      stride,
      &fixups,
    );
    let after = self.instructions.len() as u32;
    self.instructions[skip_jump].arg_positions[1] = (after >> 16) as u16;
    self.instructions[skip_jump].arg_positions[2] = after as u16;
  }
  /// The copy-on-write half of embedding-element containers, emitted as
  /// instructions because the runtime's `Arc::make_mut` word clone can't
  /// re-own embedded ids (it has no layout): when the cell is shared,
  /// rebuild it as a fresh uniquely-owned cell whose elements hold fresh
  /// owned shares, release the old share, and repoint the container slot.
  /// Linear (unshared) use pays one `HeapUnique` and an untaken branch.
  fn emit_ensure_unique_cell(
    &mut self,
    id_slot: u16,
    stride: u16,
    fixups: &HeapFixups,
  ) {
    let unique_slot = self.take_stack_slot(1);
    self.push_instruction(Instruction {
      op: Op::HeapUnique,
      arg_positions: [id_slot, 0, 0],
      return_position: unique_slot,
    });
    let skip_jump = self.instructions.len();
    self.push_instruction(Instruction {
      op: Op::JumpWhen,
      arg_positions: [unique_slot, 0, 0],
      return_position: 0,
    });
    let length_slot = self.take_stack_slot(1);
    self.push_instruction(Instruction {
      op: Op::HeapLen,
      arg_positions: [id_slot, 0, 0],
      return_position: length_slot,
    });
    let fresh_slot = self.take_stack_slot(1);
    self.push_instruction(Instruction {
      op: Op::HeapZeroed,
      arg_positions: [length_slot, stride, 0],
      return_position: fresh_slot,
    });
    let index_slot = self.take_stack_slot(1);
    let one_slot = self.emit_u32_constant(1);
    self.push_instruction(Instruction {
      op: Op::Constant,
      arg_positions: [0, 0, 0],
      return_position: index_slot,
    });
    let loop_start = self.instructions.len() as u32;
    let condition_slot = self.take_stack_slot(1);
    self.push_instruction(Instruction {
      op: Op::LessThanU32,
      arg_positions: [index_slot, length_slot, 0],
      return_position: condition_slot,
    });
    let exit_jump = self.instructions.len();
    self.push_instruction(Instruction {
      op: Op::JumpWhenNot,
      arg_positions: [condition_slot, 0, 0],
      return_position: 0,
    });
    let scratch = self.take_stack_slot(stride);
    self.push_instruction(Instruction {
      op: Op::HeapLoad,
      arg_positions: [id_slot, index_slot, stride],
      return_position: scratch,
    });
    self.emit_heap_fixups(fixups, Op::HeapPromote, scratch, &mut None);
    self.push_instruction(Instruction {
      op: Op::HeapStore,
      arg_positions: [fresh_slot, index_slot, scratch],
      return_position: stride,
    });
    // The promoted shares now live in the fresh cell's words; zero the
    // scratch ids so nothing else ever releases them.
    self.emit_heap_fixups(fixups, Op::Constant, scratch, &mut None);
    self.push_instruction(Instruction {
      op: Op::PlusU32,
      arg_positions: [index_slot, one_slot, 0],
      return_position: index_slot,
    });
    self.push_instruction(Instruction {
      op: Op::Jump,
      arg_positions: [(loop_start >> 16) as u16, loop_start as u16, 0],
      return_position: 0,
    });
    let loop_end = self.instructions.len();
    self.instructions[exit_jump].arg_positions[1] =
      (loop_end as u32 >> 16) as u16;
    self.instructions[exit_jump].arg_positions[2] = loop_end as u16;
    self.push_instruction(Instruction {
      op: Op::HeapRelease,
      arg_positions: [0, 0, 0],
      return_position: id_slot,
    });
    self.push_instruction(Instruction {
      op: Op::Move,
      arg_positions: [fresh_slot, 1, 0],
      return_position: id_slot,
    });
    // The fresh slot's stale copy of the id must not be release-eligible
    // on this site's next execution — the container slot owns it now.
    self.push_instruction(Instruction {
      op: Op::Constant,
      arg_positions: [0, 0, 0],
      return_position: fresh_slot,
    });
    let after = self.instructions.len() as u32;
    self.instructions[skip_jump].arg_positions[1] = (after >> 16) as u16;
    self.instructions[skip_jump].arg_positions[2] = after as u16;
  }
  /// Pops the innermost pending-write-back frame and emits its entries in
  /// reverse order (innermost lookup writes back first). Every context
  /// that compiles an lvalue in ref position must have pushed a frame —
  /// the enclosing Application arm, or the special-cased `=` arms for
  /// nested element stores.
  /// Whether `value` is a stable local (`stable_locals`), or a field chain
  /// into one.
  fn reads_stable_local(&self, value: &TypedExp) -> bool {
    match &value.kind {
      ExpKind::Name(name) => self.stable_locals.contains(name),
      ExpKind::Access(Accessor::Field(_), inner) => {
        self.reads_stable_local(inner)
      }
      _ => false,
    }
  }
  /// Runs `compile` with `take_elements` off, for the code inside an
  /// assignment's target that isn't the target's own place: its index
  /// expressions.
  fn without_taking<T>(&mut self, compile: impl FnOnce(&mut Self) -> T) -> T {
    let take = mem::replace(&mut self.take_elements, false);
    let result = compile(self);
    self.take_elements = take;
    result
  }
  fn flush_pending_write_backs(&mut self) {
    let pending_write_backs =
      self.array_mut_ref_store_instructions.pop().unwrap();
    for write_back in pending_write_backs.into_iter().rev() {
      match write_back {
        PendingWriteBack::Raw(instruction) => {
          self.push_instruction(instruction);
        }
        PendingWriteBack::Embedding {
          container,
          index_slot,
          temp,
          stride,
          element_type,
        } => {
          self.emit_owned_element_write_back(
            container,
            index_slot,
            temp,
            stride,
            &element_type,
          );
        }
        PendingWriteBack::FixedArray {
          base_slot,
          index_slot,
          temp,
          element_size,
          element_type,
        } => {
          let mut element_fixups = HeapFixups::default();
          collect_heap_fixups(&element_type, 0, &mut element_fixups);
          let old_scratch = self.take_stack_slot(element_size);
          self.push_instruction(Instruction {
            op: Op::ArrayLookup,
            arg_positions: [base_slot, index_slot, element_size],
            return_position: old_scratch,
          });
          self.emit_heap_fixups(
            &element_fixups,
            Op::HeapRelease,
            old_scratch,
            &mut None,
          );
          self.push_instruction(Instruction {
            op: Op::ArrayStore,
            arg_positions: [temp, index_slot, element_size],
            return_position: base_slot,
          });
        }
        PendingWriteBack::ReleaseTemp { temp, element_type } => {
          let mut element_fixups = HeapFixups::default();
          collect_heap_fixups(&element_type, 0, &mut element_fixups);
          self.emit_heap_fixups(
            &element_fixups,
            Op::HeapRelease,
            temp,
            &mut None,
          );
        }
      }
    }
  }
  /// The flush half of a mutable-position element lookup on an
  /// embedding-element container (see `PendingWriteBack::Embedding`):
  /// ensure the cell is uniquely owned (cells only — regions are never
  /// shared; this runs after ALL argument evaluation and the call, so
  /// any share created anywhere before the mutation is handled), release
  /// the container's current element ids (read into scratch — releasing
  /// by id value is releasing the container's ids), then word-copy the
  /// temp in. Unlike `emit_embedding_element_store` there is no staging
  /// promote: the temp already owns its ids (promoted at preload — see
  /// the ref-position `HeapLoad`/`DynLoad` sites), and the word-copy
  /// transfers that claim to the container, leaving the temp's stale
  /// words unclaimed (the next preload overwrites them without release
  /// and re-promotes).
  fn emit_owned_element_write_back(
    &mut self,
    container: EmbeddingContainer,
    index_slot: u16,
    temp: u16,
    stride: u16,
    element_type: &Type,
  ) {
    let fixups = Self::embedding_element_fixups(element_type)
      .expect("owned element write-back on a non-embedding element type");
    if let EmbeddingContainer::Cell(id_slot) = container {
      self.emit_ensure_unique_cell(id_slot, stride, &fixups);
    }
    let old_scratch = self.take_stack_slot(stride);
    self.push_instruction(match container {
      EmbeddingContainer::Cell(id_slot) => Instruction {
        op: Op::HeapLoad,
        arg_positions: [id_slot, index_slot, stride],
        return_position: old_scratch,
      },
      EmbeddingContainer::Region(memory) => Instruction {
        op: Op::DynLoad,
        arg_positions: [memory, index_slot, stride],
        return_position: old_scratch,
      },
    });
    self.emit_heap_fixups(&fixups, Op::HeapRelease, old_scratch, &mut None);
    self.push_instruction(match container {
      EmbeddingContainer::Cell(id_slot) => Instruction {
        op: Op::HeapStore,
        arg_positions: [id_slot, index_slot, temp],
        return_position: stride,
      },
      EmbeddingContainer::Region(memory) => Instruction {
        op: Op::DynStore,
        arg_positions: [memory, index_slot, temp],
        return_position: stride,
      },
    });
  }
  /// An ownership-correct element store into an embedding-element
  /// container: ensure the cell is uniquely owned (cells only — regions
  /// are never shared), stage the new value with fresh owned shares,
  /// release the old element's embedded ids (read into scratch —
  /// releasing by id value is releasing the container's ids), word-copy
  /// the stage into the container, and zero the stage's id words
  /// (ownership moved into the container; the source slots keep their
  /// own). Promoting before releasing matters when the source borrows the
  /// element's own ids (an element read stored back): released first,
  /// those ids would already be freed.
  fn emit_embedding_element_store(
    &mut self,
    container: EmbeddingContainer,
    index_slot: u16,
    src_slot: u16,
    stride: u16,
    fixups: &HeapFixups,
  ) {
    if let EmbeddingContainer::Cell(id_slot) = container {
      self.emit_ensure_unique_cell(id_slot, stride, fixups);
    }
    let staging = self.take_stack_slot(stride);
    self.push_instruction(Instruction {
      op: Op::Move,
      arg_positions: [src_slot, stride, 0],
      return_position: staging,
    });
    self.emit_heap_fixups(fixups, Op::HeapPromote, staging, &mut None);
    let old_scratch = self.take_stack_slot(stride);
    self.push_instruction(match container {
      EmbeddingContainer::Cell(id_slot) => Instruction {
        op: Op::HeapLoad,
        arg_positions: [id_slot, index_slot, stride],
        return_position: old_scratch,
      },
      EmbeddingContainer::Region(memory) => Instruction {
        op: Op::DynLoad,
        arg_positions: [memory, index_slot, stride],
        return_position: old_scratch,
      },
    });
    self.emit_heap_fixups(fixups, Op::HeapRelease, old_scratch, &mut None);
    self.push_instruction(match container {
      EmbeddingContainer::Cell(id_slot) => Instruction {
        op: Op::HeapStore,
        arg_positions: [id_slot, index_slot, staging],
        return_position: stride,
      },
      EmbeddingContainer::Region(memory) => Instruction {
        op: Op::DynStore,
        arg_positions: [memory, index_slot, staging],
        return_position: stride,
      },
    });
    self.emit_heap_fixups(fixups, Op::Constant, staging, &mut None);
  }

  // --- Basic emit helpers ---

  /// Emit a 1-slot unary op and return the result slot.
  pub(crate) fn emit_unary(&mut self, op: Op, arg: u16) -> u16 {
    let result = self.take_stack_slot(1);
    self.push_instruction(Instruction {
      op,
      arg_positions: [arg, 0, 0],
      return_position: result,
    });
    result
  }
  /// Emit a 1-slot binary op and return the result slot.
  /// A fresh slot holding a copy of the word at `source`.
  fn emit_word_copy(&mut self, source: u16) -> u16 {
    let dest = self.take_stack_slot(1);
    self.emit_word_move(source, dest);
    dest
  }
  /// Copies the word at `source` to `dest`.
  fn emit_word_move(&mut self, source: u16, dest: u16) {
    self.push_instruction(Instruction {
      op: Op::Move,
      arg_positions: [source, 1, 0],
      return_position: dest,
    });
  }
  pub(crate) fn emit_binary(&mut self, op: Op, arg0: u16, arg1: u16) -> u16 {
    let result = self.take_stack_slot(1);
    self.push_instruction(Instruction {
      op,
      arg_positions: [arg0, arg1, 0],
      return_position: result,
    });
    result
  }
  /// Emit a u32 Constant into a fresh slot and return that slot.
  /// A slot holding whether the value at `a` equals the one at `b`, for a
  /// `match` arm: numbers and booleans directly, vectors component-wise.
  pub(crate) fn emit_match_equality(
    &mut self,
    t: &Type,
    a: u16,
    b: u16,
  ) -> u16 {
    let (count, element) = match t {
      Type::F32 | Type::I32 | Type::U32 | Type::Bool => (1, t.clone()),
      _ => vec_kind(t).expect("`match` on a non-vector struct"),
    };
    let op = match element {
      Type::F32 => Op::IsEqualF32,
      Type::I32 | Type::U32 => Op::IsEqualU32,
      Type::Bool => Op::IsEqualBool,
      _ => unreachable!("`match` on a vector of non-scalars"),
    };
    let mut result = self.emit_binary(op, a, b);
    for i in 1..count {
      let component = self.emit_binary(op, a + i, b + i);
      result = self.emit_binary(Op::LogicalAnd, result, component);
    }
    result
  }
  pub(crate) fn emit_u32_constant(&mut self, value: u32) -> u16 {
    let slot = self.take_stack_slot(1);
    self.push_instruction(Instruction {
      op: Op::Constant,
      arg_positions: [(value >> 16) as u16, value as u16, 0],
      return_position: slot,
    });
    slot
  }
  /// Emit an f32 Constant into a fresh slot and return that slot.
  pub(crate) fn emit_f32_constant(&mut self, value: f32) -> u16 {
    self.emit_u32_constant(value.to_bits())
  }
  /// Emit a 1-slot ternary op and return the result slot.
  pub(crate) fn emit_ternary(
    &mut self,
    op: Op,
    arg0: u16,
    arg1: u16,
    arg2: u16,
  ) -> u16 {
    let result = self.take_stack_slot(1);
    self.push_instruction(Instruction {
      op,
      arg_positions: [arg0, arg1, arg2],
      return_position: result,
    });
    result
  }
  /// Fan-out unary op across `size` consecutive slots, return base of result.
  pub(crate) fn emit_fanout_unary(
    &mut self,
    op: Op,
    arg: u16,
    size: u16,
  ) -> u16 {
    let result = self.take_stack_slot(size);
    for i in 0..size {
      self.push_instruction(Instruction {
        op,
        arg_positions: [arg + i, 0, 0],
        return_position: result + i,
      });
    }
    result
  }
  /// Fan-out binary op across `size` consecutive slots, return base of result.
  pub(crate) fn emit_fanout_binary(
    &mut self,
    op: Op,
    arg0: u16,
    arg1: u16,
    size: u16,
  ) -> u16 {
    let result = self.take_stack_slot(size);
    for i in 0..size {
      self.push_instruction(Instruction {
        op,
        arg_positions: [arg0 + i, arg1 + i, 0],
        return_position: result + i,
      });
    }
    result
  }
  /// Fan-out binary op where the right-hand side is a single scalar broadcast
  /// across all `size` element positions on the left.
  pub(crate) fn emit_fanout_binary_scalar_rhs(
    &mut self,
    op: Op,
    arg0: u16,
    scalar_rhs: u16,
    size: u16,
  ) -> u16 {
    let result = self.take_stack_slot(size);
    for i in 0..size {
      self.push_instruction(Instruction {
        op,
        arg_positions: [arg0 + i, scalar_rhs, 0],
        return_position: result + i,
      });
    }
    result
  }
  /// Fan-out binary op where the left-hand side is a single scalar broadcast.
  /// Binary op whose operands may independently be vec/mat or scalar,
  /// matching WGSL's broadcast semantics: (vec,vec) elementwise,
  /// (vec,scalar)/(scalar,vec) broadcast, (scalar,scalar) plain.
  pub(crate) fn emit_mixed_shape_binary(
    &mut self,
    arg_types: &[Type],
    arg_positions: &[u16],
    op_for: impl Fn(&Type) -> Op,
  ) -> u16 {
    match (vec_kind(&arg_types[0]), vec_kind(&arg_types[1])) {
      (Some((n, e)), Some(_)) => self.emit_fanout_binary(
        op_for(&e),
        arg_positions[0],
        arg_positions[1],
        n,
      ),
      (Some((n, e)), None) => self.emit_fanout_binary_scalar_rhs(
        op_for(&e),
        arg_positions[0],
        arg_positions[1],
        n,
      ),
      // The scalar's type, not the vector's: a shift's amount (`u32`) can
      // differ from the shifted value's type.
      (None, Some((n, _))) => self.emit_fanout_binary_scalar_lhs(
        op_for(&arg_types[0]),
        arg_positions[0],
        arg_positions[1],
        n,
      ),
      (None, None) => self.emit_binary(
        op_for(&arg_types[0]),
        arg_positions[0],
        arg_positions[1],
      ),
    }
  }
  pub(crate) fn emit_fanout_binary_scalar_lhs(
    &mut self,
    op: Op,
    scalar_lhs: u16,
    arg1: u16,
    size: u16,
  ) -> u16 {
    let result = self.take_stack_slot(size);
    for i in 0..size {
      self.push_instruction(Instruction {
        op,
        arg_positions: [scalar_lhs, arg1 + i, 0],
        return_position: result + i,
      });
    }
    result
  }

  // --- Element-wise (scalar-or-vec dispatch) emit helpers ---

  /// Compile an element-wise unary op, scalar or vector. The element-type → op
  /// resolver picks the scalar op based on the element type.
  fn emit_elementwise_unary(
    &mut self,
    arg_type: &Type,
    arg_pos: u16,
    op_for_element: impl Fn(&Type) -> Op,
  ) -> u16 {
    if let Some((count, elem)) = vec_kind(arg_type) {
      self.emit_fanout_unary(op_for_element(&elem), arg_pos, count)
    } else {
      self.emit_unary(op_for_element(arg_type), arg_pos)
    }
  }

  /// Compile an element-wise binary op, scalar or vector. Both args must have
  /// the same shape (same vec width or both scalars).
  fn emit_elementwise_binary(
    &mut self,
    arg_type: &Type,
    arg0: u16,
    arg1: u16,
    op_for_element: impl Fn(&Type) -> Op,
  ) -> u16 {
    if let Some((count, elem)) = vec_kind(arg_type) {
      self.emit_fanout_binary(op_for_element(&elem), arg0, arg1, count)
    } else {
      self.emit_binary(op_for_element(arg_type), arg0, arg1)
    }
  }

  /// Compile an element-wise ternary op, scalar or vector. All args must have
  /// the same shape.
  /// Compile an element-wise ternary op. The result has the shape of the
  /// vector operands; a scalar operand alongside them (`mix`'s blend
  /// factor, `extract-bits`'s offset and count) applies to every component.
  fn emit_elementwise_ternary(
    &mut self,
    arg_types: &[Type],
    arg_positions: &[u16],
    op_for_element: impl Fn(&Type) -> Op,
  ) -> u16 {
    let Some((count, elem)) = arg_types.iter().find_map(vec_kind) else {
      return self.emit_ternary(
        op_for_element(&arg_types[0]),
        arg_positions[0],
        arg_positions[1],
        arg_positions[2],
      );
    };
    let op = op_for_element(&elem);
    let component = |operand: usize, i: u16| {
      arg_positions[operand]
        + if vec_kind(&arg_types[operand]).is_some() {
          i
        } else {
          0
        }
    };
    let result = self.take_stack_slot(count);
    for i in 0..count {
      self.push_instruction(Instruction {
        op,
        arg_positions: [component(0, i), component(1, i), component(2, i)],
        return_position: result + i,
      });
    }
    result
  }

  /// Compile an in-place element-wise binary op (e.g. `+=`): the result is
  /// written back to `arg0`. Returns the slot (same as arg0).
  fn emit_elementwise_binary_inplace(
    &mut self,
    arg_type: &Type,
    arg0: u16,
    arg1: u16,
    op_for_element: impl Fn(&Type) -> Op,
  ) -> u16 {
    let count = vec_kind(arg_type).map(|(c, _)| c).unwrap_or(1);
    let elem_type = vec_kind(arg_type)
      .map(|(_, e)| e)
      .unwrap_or_else(|| arg_type.clone());
    let op = op_for_element(&elem_type);
    for i in 0..count {
      self.push_instruction(Instruction {
        op,
        arg_positions: [arg0 + i, arg1 + i, 0],
        return_position: arg0 + i,
      });
    }
    arg0
  }

  /// Compile a vector reduction "dot" op: sum of componentwise products.
  /// Both args must be the same vec type, returns a single-slot scalar of the
  /// element type.
  fn emit_dot(&mut self, elem: &Type, count: u16, a: u16, b: u16) -> u16 {
    let mul_op = arithmetic_op_for(elem, "*");
    let add_op = arithmetic_op_for(elem, "+");
    let products = self.emit_fanout_binary(mul_op, a, b, count);
    let mut acc = products;
    for i in 1..count {
      acc = self.emit_binary(add_op, acc, products + i);
    }
    acc
  }

  /// Compile matrix multiplication A * B in column-major flat storage.
  ///   A is matAC x AR (A_cols=AC, A_rows=AR — math RA x AC matrix).
  ///   B is matBC x BR (B_cols=BC, B_rows=BR — math RB x BC matrix).
  ///   Inner dim must match: AC == BR — so we don't take B's row count as a
  ///   parameter; it's implied to equal `a_cols`.
  ///   Result is matBC x AR (BC cols, AR rows).
  fn emit_mat_mul(
    &mut self,
    a_cols: u16,
    a_rows: u16,
    b_cols: u16,
    a: u16,
    b: u16,
    elem: &Type,
  ) -> u16 {
    let mul_op = arithmetic_op_for(elem, "*");
    let add_op = arithmetic_op_for(elem, "+");
    let result = self.take_stack_slot(b_cols * a_rows);
    for c in 0..b_cols {
      for r in 0..a_rows {
        let mut acc: Option<u16> = None;
        for k in 0..a_cols {
          let a_slot = a + k * a_rows + r;
          let b_slot = b + c * a_cols + k;
          let prod = self.emit_binary(mul_op, a_slot, b_slot);
          acc = Some(match acc {
            None => prod,
            Some(p) => self.emit_binary(add_op, p, prod),
          });
        }
        self.push_instruction(Instruction {
          op: Op::Move,
          arg_positions: [acc.unwrap(), 1, 0],
          return_position: result + c * a_rows + r,
        });
      }
    }
    result
  }

  /// Push either a Move (if op == Op::Move) or a single-slot conversion op.
  fn push_conv_or_move(&mut self, op: Op, src: u16, dest: u16) {
    if op == Op::Move {
      self.push_instruction(Instruction {
        op: Op::Move,
        arg_positions: [src, 1, 0],
        return_position: dest,
      });
    } else {
      self.push_instruction(Instruction {
        op,
        arg_positions: [src, 0, 0],
        return_position: dest,
      });
    }
  }

  /// Emit a type conversion for either a scalar or vector arg. Both src and
  /// dest can be scalar or vec (same width if vec→vec); we fan out element by
  /// element.
  fn emit_type_conversion(
    &mut self,
    src_type: &Type,
    src_pos: u16,
    target_elem: &Type,
  ) -> u16 {
    if let Some((count, src_elem)) = vec_kind(src_type) {
      let op = conversion_op(&src_elem, target_elem);
      let result = self.take_stack_slot(count);
      for i in 0..count {
        self.push_conv_or_move(op, src_pos + i, result + i);
      }
      result
    } else {
      let op = conversion_op(src_type, target_elem);
      let result = self.take_stack_slot(1);
      self.push_conv_or_move(op, src_pos, result);
      result
    }
  }

  // --- Builtin dispatch ---

  /// Compile a builtin function call into bytecode.
  fn compile_builtin(
    &mut self,
    f_name: &str,
    args: &Vec<TypedExp>,
    arg_positions: &[u16],
    arg_types: &[Type],
    return_type: &Type,
  ) -> Option<u16> {
    if f_name == "reset-audio-time" {
      self.push_instruction(Instruction {
        op: Op::ResetAudioTime,
        arg_positions: [0; 3],
        return_position: 0,
      });
      return None;
    }
    if f_name == "unix-time" || f_name == "precise-unix-time" {
      let precise = f_name == "precise-unix-time";
      let dest = self.take_stack_slot(if precise { 2 } else { 1 });
      self.push_instruction(Instruction {
        op: if precise {
          Op::PreciseUnixTime
        } else {
          Op::UnixTime
        },
        arg_positions: [0; 3],
        return_position: dest,
      });
      return Some(dest);
    }
    if f_name == "input-sample-rate" || f_name == "output-sample-rate" {
      let dest = self.take_stack_slot(1);
      self.push_instruction(Instruction {
        op: if f_name == "input-sample-rate" {
          Op::InputSampleRate
        } else {
          Op::OutputSampleRate
        },
        arg_positions: [0; 3],
        return_position: dest,
      });
      return Some(dest);
    }
    // `(audio-time period)` (the zero-argument form is rewritten into a
    // var read by `extract_audio_info`).
    if f_name == "audio-time" {
      let dest = self.take_stack_slot(1);
      self.push_instruction(Instruction {
        op: Op::LoopedAudioTime,
        arg_positions: [arg_positions[0], 0, 0],
        return_position: dest,
      });
      return Some(dest);
    }
    if f_name == "audio-input" || f_name == "audio-input-channel-count" {
      let op = match (f_name, arg_positions) {
        ("audio-input", []) => Op::AudioInputMix,
        ("audio-input", _) => Op::AudioInputChannel,
        _ => Op::AudioInputChannelCount,
      };
      let dest = self.take_stack_slot(1);
      self.push_instruction(Instruction {
        op,
        arg_positions: [arg_positions.first().copied().unwrap_or(0), 0, 0],
        return_position: dest,
      });
      return Some(dest);
    }
    // MIDI output: the arguments in order, a missing one (a trailing
    // channel, a raw message's absent data bytes) reading as 0.
    if let Some(kind) = MidiOutKind::of_builtin(f_name, args.len()) {
      let zero = (arg_positions.len() < 3).then(|| self.emit_u32_constant(0));
      let operand = |i: usize| arg_positions.get(i).copied().or(zero).unwrap();
      self.push_instruction(Instruction {
        op: Op::SendMidi,
        arg_positions: [operand(0), operand(1), operand(2)],
        return_position: kind as u16,
      });
      return None;
    }
    // Matrix constructors (e.g. mat2x2f, mat3x4i, ...). Two arg shapes:
    //   - N*M scalars laid out column-major.
    //   - N column-vecs (vecM) of the element type.
    // Stored as a flat N*M-slot block.
    if f_name.starts_with("mat")
      && let Some((cols, rows)) = parse_mat_size(f_name)
    {
      let total = (cols * rows) as u16;
      let target_elem = match f_name.as_bytes().get(6).copied() {
        Some(b'f') => Type::F32,
        Some(b'i') => Type::I32,
        Some(b'u') => Type::U32,
        _ => Type::F32,
      };
      let result_pos = self.take_stack_slot(total);
      let mut out_offset: u16 = 0;
      for (arg_i, t) in arg_types.iter().enumerate() {
        if let Some((n, src_elem)) = vec_kind(t) {
          let conv_op = conversion_op(&src_elem, &target_elem);
          for j in 0..n {
            self.push_conv_or_move(
              conv_op,
              arg_positions[arg_i] + j,
              result_pos + out_offset + j,
            );
          }
          out_offset += n;
        } else {
          let conv_op = conversion_op(t, &target_elem);
          self.push_conv_or_move(
            conv_op,
            arg_positions[arg_i],
            result_pos + out_offset,
          );
          out_offset += 1;
        }
      }
      return Some(result_pos);
    }

    // Vec constructors (e.g. vec2f, vec3u, vec4i, ...). These are NOT
    // StructConstructor in easl — they're builtin functions with several
    // possible arg shapes (N scalars, single scalar broadcast, or shorter-vec
    // + scalars).
    if let Some(c) = f_name.chars().nth(0)
      && c == 'v'
      && let Some(elem_char) = f_name.chars().nth(4)
      && f_name.len() == 5
      && &f_name[0..3] == "vec"
      && let Some(size_char) = f_name.chars().nth(3)
      && (size_char == '2' || size_char == '3' || size_char == '4')
      && matches!(elem_char, 'f' | 'i' | 'u' | 'b')
    {
      let target_count = size_char.to_digit(10).unwrap() as u16;
      let target_elem = match elem_char {
        'f' => Type::F32,
        'i' => Type::I32,
        'u' => Type::U32,
        'b' => Type::Bool,
        _ => unreachable!(),
      };
      let result_pos = self.take_stack_slot(target_count);
      let total_arg_slots: u16 = arg_types
        .iter()
        .map(|t| if let Some((n, _)) = vec_kind(t) { n } else { 1 })
        .sum();
      if args.len() == 1 && vec_kind(&arg_types[0]).is_none() {
        // Broadcast.
        let src_elem = arg_types[0].clone();
        let conv_op = conversion_op(&src_elem, &target_elem);
        for i in 0..target_count {
          self.push_conv_or_move(conv_op, arg_positions[0], result_pos + i);
        }
      } else if args.len() == 1
        && vec_kind(&arg_types[0])
          .map(|(n, _)| n == target_count)
          .unwrap_or(false)
      {
        // Vec→vec same width: maybe element type conversion.
        let (_, src_elem) = vec_kind(&arg_types[0]).unwrap();
        let conv_op = conversion_op(&src_elem, &target_elem);
        for i in 0..target_count {
          self.push_conv_or_move(conv_op, arg_positions[0] + i, result_pos + i);
        }
      } else if total_arg_slots == target_count {
        // Concatenation of scalars and shorter vecs.
        let mut out_offset: u16 = 0;
        for (arg_i, t) in arg_types.iter().enumerate() {
          if let Some((n, src_elem)) = vec_kind(t) {
            let conv_op = conversion_op(&src_elem, &target_elem);
            for j in 0..n {
              self.push_conv_or_move(
                conv_op,
                arg_positions[arg_i] + j,
                result_pos + out_offset + j,
              );
            }
            out_offset += n;
          } else {
            let conv_op = conversion_op(t, &target_elem);
            self.push_conv_or_move(
              conv_op,
              arg_positions[arg_i],
              result_pos + out_offset,
            );
            out_offset += 1;
          }
        }
      } else {
        todo!("vec constructor: unhandled arg shape for {f_name}");
      }
      return Some(result_pos);
    }

    match f_name {
      // --- Element-wise unary f32 math ---
      "cos" | "sin" | "tan" | "acos" | "asin" | "atan" | "sinh" | "cosh"
      | "tanh" | "asinh" | "acosh" | "atanh" | "floor" | "ceil" | "round"
      | "trunc" | "fract" | "exp" | "exp2" | "log" | "log2" | "sqrt"
      | "inverse-sqrt" | "saturate" | "degrees" | "radians" => {
        let op = match f_name {
          "cos" => Op::Cos,
          "sin" => Op::Sin,
          "tan" => Op::Tan,
          "acos" => Op::Acos,
          "asin" => Op::Asin,
          "atan" => Op::Atan,
          "sinh" => Op::Sinh,
          "cosh" => Op::Cosh,
          "tanh" => Op::Tanh,
          "asinh" => Op::Asinh,
          "acosh" => Op::Acosh,
          "atanh" => Op::Atanh,
          "floor" => Op::Floor,
          "ceil" => Op::Ceil,
          "round" => Op::Round,
          "trunc" => Op::Trunc,
          "fract" => Op::Fract,
          "exp" => Op::Exp,
          "exp2" => Op::Exp2,
          "log" => Op::Log,
          "log2" => Op::Log2,
          "sqrt" => Op::Sqrt,
          "inverse-sqrt" => Op::InvSqrt,
          "saturate" => Op::Saturate,
          "degrees" => Op::Degrees,
          "radians" => Op::Radians,
          _ => unreachable!(),
        };
        Some(self.emit_elementwise_unary(
          &arg_types[0],
          arg_positions[0],
          |_| op,
        ))
      }

      // --- Abs / Sign (signed, type-aware) ---
      "abs" => {
        let elem_for_dispatch = vec_kind(&arg_types[0])
          .map(|(_, e)| e)
          .unwrap_or_else(|| arg_types[0].clone());
        if elem_for_dispatch == Type::U32 {
          // abs on u32 is identity. Just Move the arg's slots into a fresh dest.
          let size = arg_types[0]
            .flat_data_size_in_u32s(&args[0].source_trace)
            .unwrap() as u16;
          let result = self.take_stack_slot(size);
          self.push_instruction(Instruction {
            op: Op::Move,
            arg_positions: [arg_positions[0], size, 0],
            return_position: result,
          });
          Some(result)
        } else {
          Some(self.emit_elementwise_unary(
            &arg_types[0],
            arg_positions[0],
            abs_op_for,
          ))
        }
      }
      "sign" => Some(self.emit_elementwise_unary(
        &arg_types[0],
        arg_positions[0],
        sign_op_for,
      )),

      // --- Binary f32 math ---
      "pow" => Some(self.emit_elementwise_binary(
        &arg_types[0],
        arg_positions[0],
        arg_positions[1],
        |_| Op::Pow,
      )),
      "atan2" => Some(self.emit_elementwise_binary(
        &arg_types[0],
        arg_positions[0],
        arg_positions[1],
        |_| Op::Atan2,
      )),
      "step" => Some(self.emit_elementwise_binary(
        &arg_types[0],
        arg_positions[0],
        arg_positions[1],
        |_| Op::Step,
      )),
      "ldexp" => Some(self.emit_elementwise_binary(
        &arg_types[0],
        arg_positions[0],
        arg_positions[1],
        |_| Op::Ldexp,
      )),

      // --- Ternary f32 math ---
      "fma" => {
        Some(
          self.emit_elementwise_ternary(arg_types, arg_positions, |_| Op::Fma),
        )
      }
      "smoothstep" => Some(self.emit_elementwise_ternary(
        arg_types,
        arg_positions,
        |_| Op::Smoothstep,
      )),
      "mix" => {
        Some(
          self.emit_elementwise_ternary(arg_types, arg_positions, |_| Op::Mix),
        )
      }

      // --- min / max / clamp ---
      "min" => Some(self.emit_elementwise_binary(
        &arg_types[0],
        arg_positions[0],
        arg_positions[1],
        min_op_for,
      )),
      "max" => Some(self.emit_elementwise_binary(
        &arg_types[0],
        arg_positions[0],
        arg_positions[1],
        max_op_for,
      )),
      "clamp" => Some(self.emit_elementwise_ternary(
        arg_types,
        arg_positions,
        clamp_op_for,
      )),

      // --- Arithmetic ---
      "+" => {
        Some(self.emit_mixed_shape_binary(arg_types, arg_positions, |e| {
          arithmetic_op_for(e, "+")
        }))
      }
      "-" => {
        if args.len() == 1 {
          let neg_op = |e: &Type| match e {
            Type::F32 => Op::NegateF32,
            Type::I32 => Op::NegateI32,
            _ => unreachable!(),
          };
          Some(self.emit_elementwise_unary(
            &arg_types[0],
            arg_positions[0],
            neg_op,
          ))
        } else {
          Some(self.emit_mixed_shape_binary(arg_types, arg_positions, |e| {
            arithmetic_op_for(e, "-")
          }))
        }
      }
      "*" => {
        // Dispatch table for multiplication:
        //   mat * mat  → matrix product
        //   mat * vec  → mat * col-vec
        //   vec * mat  → row-vec * mat
        //   mat * scalar / scalar * mat / vec * scalar / scalar * vec → broadcast
        //   vec * vec  → componentwise
        //   scalar * scalar → scalar
        let a_mat = mat_kind(&arg_types[0]);
        let b_mat = mat_kind(&arg_types[1]);
        let a_vec_only = vec_kind(&arg_types[0]).filter(|_| a_mat.is_none());
        let b_vec_only = vec_kind(&arg_types[1]).filter(|_| b_mat.is_none());
        match (a_mat, b_mat, a_vec_only, b_vec_only) {
          (Some((ac, ar, e)), Some((bc, _, _)), _, _) => {
            Some(self.emit_mat_mul(
              ac,
              ar,
              bc,
              arg_positions[0],
              arg_positions[1],
              &e,
            ))
          }
          (Some((ac, ar, e)), None, _, Some(_)) => Some(self.emit_mat_mul(
            ac,
            ar,
            1,
            arg_positions[0],
            arg_positions[1],
            &e,
          )),
          (None, Some((bc, br, e)), Some(_), _) => Some(self.emit_mat_mul(
            br,
            1,
            bc,
            arg_positions[0],
            arg_positions[1],
            &e,
          )),
          (Some((_, _, e)), None, _, None) => {
            let size = arg_types[0]
              .flat_data_size_in_u32s(&args[0].source_trace)
              .unwrap() as u16;
            Some(self.emit_fanout_binary_scalar_rhs(
              arithmetic_op_for(&e, "*"),
              arg_positions[0],
              arg_positions[1],
              size,
            ))
          }
          (None, Some((_, _, e)), None, _) => {
            let size = arg_types[1]
              .flat_data_size_in_u32s(&args[1].source_trace)
              .unwrap() as u16;
            Some(self.emit_fanout_binary_scalar_lhs(
              arithmetic_op_for(&e, "*"),
              arg_positions[0],
              arg_positions[1],
              size,
            ))
          }
          (None, None, Some((n, e)), Some(_)) => Some(self.emit_fanout_binary(
            arithmetic_op_for(&e, "*"),
            arg_positions[0],
            arg_positions[1],
            n,
          )),
          (None, None, Some((n, e)), None) => {
            Some(self.emit_fanout_binary_scalar_rhs(
              arithmetic_op_for(&e, "*"),
              arg_positions[0],
              arg_positions[1],
              n,
            ))
          }
          (None, None, None, Some((n, e))) => {
            Some(self.emit_fanout_binary_scalar_lhs(
              arithmetic_op_for(&e, "*"),
              arg_positions[0],
              arg_positions[1],
              n,
            ))
          }
          (None, None, None, None) => Some(self.emit_binary(
            arithmetic_op_for(&arg_types[0], "*"),
            arg_positions[0],
            arg_positions[1],
          )),
        }
      }
      "/" => {
        if args.len() == 1 {
          // Unary `/` is reciprocal: `(/ x)` ≡ `(/ 1 x)`.
          let (count, elem) = vec_kind(&arg_types[0])
            .unwrap_or_else(|| (1, arg_types[0].clone()));
          let one = match elem {
            Type::F32 => self.emit_f32_constant(1.0),
            Type::I32 | Type::U32 => self.emit_u32_constant(1),
            _ => unreachable!(),
          };
          let div_op = arithmetic_op_for(&elem, "/");
          if vec_kind(&arg_types[0]).is_some() {
            Some(self.emit_fanout_binary_scalar_lhs(
              div_op,
              one,
              arg_positions[0],
              count,
            ))
          } else {
            Some(self.emit_binary(div_op, one, arg_positions[0]))
          }
        } else {
          let a_vec = vec_kind(&arg_types[0]);
          let b_vec = vec_kind(&arg_types[1]);
          match (a_vec, b_vec) {
            (Some((n, e)), Some((_, _))) => Some(self.emit_fanout_binary(
              arithmetic_op_for(&e, "/"),
              arg_positions[0],
              arg_positions[1],
              n,
            )),
            (Some((n, e)), None) => Some(self.emit_fanout_binary_scalar_rhs(
              arithmetic_op_for(&e, "/"),
              arg_positions[0],
              arg_positions[1],
              n,
            )),
            (None, Some((n, e))) => Some(self.emit_fanout_binary_scalar_lhs(
              arithmetic_op_for(&e, "/"),
              arg_positions[0],
              arg_positions[1],
              n,
            )),
            (None, None) => Some(self.emit_binary(
              arithmetic_op_for(&arg_types[0], "/"),
              arg_positions[0],
              arg_positions[1],
            )),
          }
        }
      }
      "%" => {
        Some(self.emit_mixed_shape_binary(arg_types, arg_positions, |e| {
          arithmetic_op_for(e, "%")
        }))
      }

      // --- Compound assignment ---
      "+=" | "-=" | "*=" | "/=" | "%=" => {
        let base = &f_name[..f_name.len() - 1];
        let b_mat = mat_kind(&arg_types[1]);
        if base == "*"
          && let Some((b_cols, b_rows, e)) = b_mat
        {
          // The matrix-multiplying compound forms, `mat *= mat` and
          // `vec *= mat`: the product isn't elementwise in the lhs, so
          // compute it into fresh slots exactly like the binary `*` does,
          // then move it over the lhs. (All reads happen before the move,
          // so `(*= m m)` aliasing is fine.)
          let product =
            if let Some((a_cols, a_rows, _)) = mat_kind(&arg_types[0]) {
              self.emit_mat_mul(
                a_cols,
                a_rows,
                b_cols,
                arg_positions[0],
                arg_positions[1],
                &e,
              )
            } else {
              // row-vector times matrix
              self.emit_mat_mul(
                b_rows,
                1,
                b_cols,
                arg_positions[0],
                arg_positions[1],
                &e,
              )
            };
          let size = arg_types[0]
            .flat_data_size_in_u32s(&args[0].source_trace)
            .unwrap() as u16;
          self.push_instruction(Instruction {
            op: Op::Move,
            arg_positions: [product, size, 0],
            return_position: arg_positions[0],
          });
          Some(arg_positions[0])
        } else if let Some((n, e)) = vec_kind(&arg_types[0])
          && vec_kind(&arg_types[1]).is_none()
        {
          // `(op= vec scalar)` (and `mat *= scalar`) broadcasts the scalar
          // across the target's components
          let op = arithmetic_op_for(&e, base);
          for i in 0..n {
            self.push_instruction(Instruction {
              op,
              arg_positions: [arg_positions[0] + i, arg_positions[1], 0],
              return_position: arg_positions[0] + i,
            });
          }
          Some(arg_positions[0])
        } else {
          // same-shape operands (including `mat += mat` / `mat -= mat`,
          // which flat-count through vec_kind) go elementwise
          Some(self.emit_elementwise_binary_inplace(
            &arg_types[0],
            arg_positions[0],
            arg_positions[1],
            |e| arithmetic_op_for(e, base),
          ))
        }
      }

      // --- Plain assignment ---
      "into-dynamic-array"
        if matches!(
          return_type,
          Type::Array(Some(ConcreteArraySize::Unsized), _)
        ) =>
      {
        // A zero-length source array (`~[]`) is unitlike, so the
        // argument was stripped from the call by
        // `remove_unitlike_arguments` — the conversion still produces an
        // empty runtime-sized array.
        if args.is_empty() {
          let Type::Array(_, element_type) = return_type else {
            panic!("into-dynamic-array return type wasn't an array")
          };
          let element_type = element_type.unwrap_known();
          let dest = self.take_stack_slot(1);
          let length_slot = self.emit_u32_constant(0);
          if is_heap_value_type(&element_type) {
            self.push_instruction(Instruction {
              op: Op::HeapZeroedCells,
              arg_positions: [length_slot, 0, 0],
              return_position: dest,
            });
          } else {
            self.push_instruction(Instruction {
              op: Op::HeapZeroed,
              arg_positions: [length_slot, vm_stack_size(&element_type), 0],
              return_position: dest,
            });
          }
          return Some(dest);
        }
        // Use the argument expression's own type for both count and element
        // type: it's concrete at the call site (the signature's is
        // const-generic), and its element type is exactly what the new cell
        // holds.
        let Type::Array(Some(size), arg_element) = args[0].data.unwrap_known()
        else {
          panic!("into-dynamic-array argument wasn't a sized array")
        };
        let Some(count) = size.as_literal() else {
          panic!("into-dynamic-array argument wasn't a sized array")
        };
        let count = &count;
        let element_type = arg_element.unwrap_known();
        let dest = self.take_stack_slot(1);
        if is_heap_value_type(&element_type) {
          // The source slots hold heap ids; the new cell owns Arc shares
          // of their cells.
          self.push_instruction(Instruction {
            op: Op::HeapFromSlotsCells,
            arg_positions: [arg_positions[0], *count as u16, 0],
            return_position: dest,
          });
        } else {
          let stride = vm_stack_size(&element_type);
          let fixups = Self::embedding_element_fixups(&element_type);
          if fixups.is_some() {
            self.emit_container_dest_hygiene(dest, return_type);
          }
          self.push_instruction(Instruction {
            op: Op::HeapFromSlots,
            arg_positions: [arg_positions[0], *count as u16, stride],
            return_position: dest,
          });
          // The words just cloned in borrow their ids from the source
          // slots; give the cell owned shares of its own.
          if let Some(fixups) = fixups {
            self.emit_reown_container_elements(
              EmbeddingContainer::Cell(dest),
              stride,
              &fixups,
            );
          }
        }
        Some(dest)
      }
      "push" | "insert" | "remove"
        if matches!(
          return_type,
          Type::Array(Some(ConcreteArraySize::Unsized), _)
        ) =>
      {
        let Type::Array(_, element_type) = return_type else {
          panic!("dynamic-array utility return type wasn't an array")
        };
        let element_type = element_type.unwrap_known();
        let dest = self.take_stack_slot(1);
        let heap_element = is_heap_value_type(&element_type);
        let stride_marker = if heap_element {
          0
        } else {
          vm_stack_size(&element_type)
        };
        let value_words = stride_marker.max(1);
        let (op, block_slot) = match f_name {
          "push" => (Op::HeapPush, arg_positions[1]),
          "remove" => (Op::HeapRemove, arg_positions[1]),
          "insert" => {
            // HeapInsert reads the index word and the value words from
            // one contiguous block; the separately-compiled args are
            // staged into a fresh one.
            let block = self.take_stack_slot(1 + value_words);
            self.push_instruction(Instruction {
              op: Op::Move,
              arg_positions: [arg_positions[1], 1, 0],
              return_position: block,
            });
            self.push_instruction(Instruction {
              op: Op::Move,
              arg_positions: [arg_positions[2], value_words, 0],
              return_position: block + 1,
            });
            (Op::HeapInsert, block)
          }
          _ => unreachable!(),
        };
        let fixups = if heap_element {
          None
        } else {
          Self::embedding_element_fixups(&element_type)
        };
        if fixups.is_some() {
          self.emit_container_dest_hygiene(dest, return_type);
        }
        self.push_instruction(Instruction {
          op,
          arg_positions: [arg_positions[0], block_slot, stride_marker],
          return_position: dest,
        });
        // The new cell's flat words borrow their embedded ids from the
        // source cell and the value slots; give it owned shares, as
        // after `HeapFromSlots`.
        if let Some(fixups) = fixups {
          self.emit_reown_container_elements(
            EmbeddingContainer::Cell(dest),
            stride_marker,
            &fixups,
          );
        }
        Some(dest)
      }
      "zeroed-array"
        if matches!(
          return_type,
          Type::Array(Some(ConcreteArraySize::Unsized), _)
        ) =>
      {
        let Type::Array(_, element_type) = return_type else {
          panic!("zeroed-array return type wasn't an array")
        };
        let element_type = element_type.unwrap_known();
        let dest = self.take_stack_slot(1);
        if is_heap_value_type(&element_type) {
          self.push_instruction(Instruction {
            op: Op::HeapZeroedCells,
            arg_positions: [arg_positions[0], 0, 0],
            return_position: dest,
          });
        } else {
          let stride = vm_stack_size(&element_type);
          if Self::embedding_element_fixups(&element_type).is_some() {
            self.emit_container_dest_hygiene(dest, return_type);
          }
          self.push_instruction(Instruction {
            op: Op::HeapZeroed,
            arg_positions: [arg_positions[0], stride, 0],
            return_position: dest,
          });
        }
        Some(dest)
      }
      "=" => {
        if matches!(
          arg_types[0],
          Type::Array(Some(ConcreteArraySize::Unsized), _) | Type::String
        ) {
          // Whole-value assignment of a heap-backed value (runtime-sized
          // array or string) to a local: release the destination's old
          // heap cell and take a fresh id sharing the source's payload
          // (mutation later copies-on-write). A plain `Move` of the id
          // word would leave the destination borrowing a cell the source
          // site frees on its next execution.
          self.emit_container_dest_hygiene(arg_positions[0], &arg_types[0]);
          self.push_instruction(Instruction {
            op: Op::HeapCopy,
            arg_positions: [arg_positions[1], 0, 0],
            return_position: arg_positions[0],
          });
        } else {
          let arg_size = vm_stack_size(&arg_types[0]);
          self.emit_value_copy(
            arg_positions[1],
            arg_size,
            arg_positions[0],
            &arg_types[0],
          );
        }
        None
      }

      // --- Comparisons ---
      "==" if matches!(arg_types[0], Type::String) => {
        Some(self.emit_binary(Op::StrEq, arg_positions[0], arg_positions[1]))
      }
      "!=" if matches!(arg_types[0], Type::String) => {
        let eq =
          self.emit_binary(Op::StrEq, arg_positions[0], arg_positions[1]);
        Some(self.emit_unary(Op::LogicalNot, eq))
      }
      "==" | "!=" | "<" | ">" | "<=" | ">=" => {
        Some(self.emit_elementwise_binary(
          &arg_types[0],
          arg_positions[0],
          arg_positions[1],
          |e| compare_op_for(e, f_name),
        ))
      }

      // --- Boolean ---
      "!" | "not" => Some(self.emit_elementwise_unary(
        &arg_types[0],
        arg_positions[0],
        |_| Op::LogicalNot,
      )),
      "xor" => {
        Some(self.emit_mixed_shape_binary(arg_types, arg_positions, |_| {
          Op::IsNotEqualBool
        }))
      }

      // --- Bitwise ---
      "&" | "|" | "^" | "<<" | ">>" => {
        Some(self.emit_mixed_shape_binary(arg_types, arg_positions, |e| {
          bitwise_op_for(e, &f_name)
        }))
      }
      "&=" | "|=" | "^=" | "<<=" | ">>=" => {
        let base = &f_name[..f_name.len() - 1];
        if let Some((n, e)) = vec_kind(&arg_types[0])
          && vec_kind(&arg_types[1]).is_none()
        {
          // `(op= vec scalar)` applies the scalar to every component
          let op = bitwise_op_for(&e, base);
          for i in 0..n {
            self.push_instruction(Instruction {
              op,
              arg_positions: [arg_positions[0] + i, arg_positions[1], 0],
              return_position: arg_positions[0] + i,
            });
          }
          Some(arg_positions[0])
        } else {
          Some(self.emit_elementwise_binary_inplace(
            &arg_types[0],
            arg_positions[0],
            arg_positions[1],
            |e| bitwise_op_for(e, base),
          ))
        }
      }
      "count-one-bits" => Some(self.emit_elementwise_unary(
        &arg_types[0],
        arg_positions[0],
        |_| Op::CountOneBits,
      )),
      "count-leading-zeros" => Some(self.emit_elementwise_unary(
        &arg_types[0],
        arg_positions[0],
        |_| Op::CountLeadingZeros,
      )),
      "count-trailing-zeros" => Some(self.emit_elementwise_unary(
        &arg_types[0],
        arg_positions[0],
        |_| Op::CountTrailingZeros,
      )),
      "reverse-bits" => Some(self.emit_elementwise_unary(
        &arg_types[0],
        arg_positions[0],
        |_| Op::ReverseBits,
      )),
      "first-leading-bit" => Some(self.emit_elementwise_unary(
        &arg_types[0],
        arg_positions[0],
        |e| match e {
          Type::I32 => Op::FirstLeadingBitI32,
          _ => Op::FirstLeadingBitU32,
        },
      )),
      "first-trailing-bit" => Some(self.emit_elementwise_unary(
        &arg_types[0],
        arg_positions[0],
        |_| Op::FirstTrailingBit,
      )),
      "extract-bits" => Some(self.emit_elementwise_ternary(
        arg_types,
        arg_positions,
        |e| match e {
          Type::I32 => Op::ExtractBitsI32,
          _ => Op::ExtractBitsU32,
        },
      )),

      // --- Type conversions / casts ---
      "f32" => Some(self.emit_type_conversion(
        &arg_types[0],
        arg_positions[0],
        &Type::F32,
      )),
      "i32" => Some(self.emit_type_conversion(
        &arg_types[0],
        arg_positions[0],
        &Type::I32,
      )),
      "u32" => Some(self.emit_type_conversion(
        &arg_types[0],
        arg_positions[0],
        &Type::U32,
      )),
      "bool" => Some(self.emit_type_conversion(
        &arg_types[0],
        arg_positions[0],
        &Type::Bool,
      )),

      // --- bitcast (often called via bitcast<T> with the type baked in) ---
      n if n == "bitcast" || n.starts_with("bitcast<") => {
        let size = return_type
          .flat_data_size_in_u32s(&args[0].source_trace)
          .unwrap() as u16;
        let result = self.take_stack_slot(size);
        self.push_instruction(Instruction {
          op: Op::Move,
          arg_positions: [arg_positions[0], size, 0],
          return_position: result,
        });
        Some(result)
      }

      // --- Vector reductions / vector-only ops ---
      "dot" => {
        let (count, elem) = vec_kind(&arg_types[0]).unwrap();
        Some(self.emit_dot(&elem, count, arg_positions[0], arg_positions[1]))
      }
      // --- Strings ---
      "concat" if matches!(arg_types[0], Type::String) => {
        let result = self.take_stack_slot(1);
        self.push_instruction(Instruction {
          op: Op::StrConcat,
          arg_positions: [arg_positions[0], arg_positions[1], 0],
          return_position: result,
        });
        Some(result)
      }
      "concat" => {
        let Type::Array(_, element_type) = return_type else {
          panic!("array concat return type wasn't an array")
        };
        let element_type = element_type.unwrap_known();
        let dest = self.take_stack_slot(1);
        let heap_element = is_heap_value_type(&element_type);
        let stride_marker = if heap_element {
          0
        } else {
          vm_stack_size(&element_type)
        };
        let fixups = if heap_element {
          None
        } else {
          Self::embedding_element_fixups(&element_type)
        };
        if fixups.is_some() {
          self.emit_container_dest_hygiene(dest, return_type);
        }
        self.push_instruction(Instruction {
          op: Op::HeapConcat,
          arg_positions: [arg_positions[0], arg_positions[1], stride_marker],
          return_position: dest,
        });
        // The new cell's flat words borrow their embedded ids from the
        // source cells; give it owned shares, as after `HeapFromSlots`.
        if let Some(fixups) = fixups {
          self.emit_reown_container_elements(
            EmbeddingContainer::Cell(dest),
            stride_marker,
            &fixups,
          );
        }
        Some(dest)
      }
      "subarray" => {
        let Type::Array(_, element_type) = return_type else {
          panic!("subarray return type wasn't an array")
        };
        let element_type = element_type.unwrap_known();
        let dest = self.take_stack_slot(1);
        let heap_element = is_heap_value_type(&element_type);
        let stride_marker = if heap_element {
          0
        } else {
          vm_stack_size(&element_type)
        };
        let fixups = if heap_element {
          None
        } else {
          Self::embedding_element_fixups(&element_type)
        };
        if fixups.is_some() {
          self.emit_container_dest_hygiene(dest, return_type);
        }
        let range = self.take_stack_slot(2);
        self.emit_word_move(arg_positions[1], range);
        self.emit_word_move(arg_positions[2], range + 1);
        self.push_instruction(Instruction {
          op: Op::HeapSubarray,
          arg_positions: [arg_positions[0], range, stride_marker],
          return_position: dest,
        });
        // The new cell's flat words borrow their embedded ids from the
        // source cell; give it owned shares, as after `HeapFromSlots`.
        if let Some(fixups) = fixups {
          self.emit_reown_container_elements(
            EmbeddingContainer::Cell(dest),
            stride_marker,
            &fixups,
          );
        }
        Some(dest)
      }
      "reverse" => {
        let Type::Array(_, element_type) = return_type else {
          panic!("reverse return type wasn't an array")
        };
        let element_type = element_type.unwrap_known();
        let dest = self.take_stack_slot(1);
        let heap_element = is_heap_value_type(&element_type);
        let stride_marker = if heap_element {
          0
        } else {
          vm_stack_size(&element_type)
        };
        let fixups = if heap_element {
          None
        } else {
          Self::embedding_element_fixups(&element_type)
        };
        if fixups.is_some() {
          self.emit_container_dest_hygiene(dest, return_type);
        }
        self.push_instruction(Instruction {
          op: Op::HeapReverse,
          arg_positions: [arg_positions[0], 0, stride_marker],
          return_position: dest,
        });
        if let Some(fixups) = fixups {
          self.emit_reown_container_elements(
            EmbeddingContainer::Cell(dest),
            stride_marker,
            &fixups,
          );
        }
        Some(dest)
      }
      "get-char" => Some(self.emit_binary(
        Op::StrGetChar,
        arg_positions[0],
        arg_positions[1],
      )),
      // A string's cell is already a flat `[u32]`: a share, copied on the
      // first write like any array copy.
      "string->codepoints" => {
        Some(self.emit_unary(Op::HeapCopy, arg_positions[0]))
      }
      "codepoints->string" => {
        Some(self.emit_unary(Op::StrFromCodepoints, arg_positions[0]))
      }
      "substr" => {
        let result = self.take_stack_slot(1);
        self.push_instruction(Instruction {
          op: Op::StrSubstr,
          arg_positions: [arg_positions[0], arg_positions[1], arg_positions[2]],
          return_position: result,
        });
        Some(result)
      }

      "length" => {
        if matches!(arg_types[0], Type::String) {
          Some(self.emit_unary(Op::HeapLen, arg_positions[0]))
        } else if let Some((count, elem)) = vec_kind(&arg_types[0]) {
          let dot_pos =
            self.emit_dot(&elem, count, arg_positions[0], arg_positions[0]);
          Some(self.emit_unary(Op::Sqrt, dot_pos))
        } else {
          Some(self.emit_unary(Op::AbsF32, arg_positions[0]))
        }
      }
      "distance" => {
        if let Some((count, elem)) = vec_kind(&arg_types[0]) {
          let sub_op = arithmetic_op_for(&elem, "-");
          let diff = self.emit_fanout_binary(
            sub_op,
            arg_positions[0],
            arg_positions[1],
            count,
          );
          let dot_pos = self.emit_dot(&elem, count, diff, diff);
          Some(self.emit_unary(Op::Sqrt, dot_pos))
        } else {
          let diff =
            self.emit_binary(Op::MinusF32, arg_positions[0], arg_positions[1]);
          Some(self.emit_unary(Op::AbsF32, diff))
        }
      }
      "normalize" => {
        // v / length(v)
        let (count, elem) = vec_kind(&arg_types[0]).unwrap();
        let dot_pos =
          self.emit_dot(&elem, count, arg_positions[0], arg_positions[0]);
        let len = self.emit_unary(Op::Sqrt, dot_pos);
        Some(self.emit_fanout_binary_scalar_rhs(
          arithmetic_op_for(&elem, "/"),
          arg_positions[0],
          len,
          count,
        ))
      }
      "cross" => {
        // 3D vec only.
        // result.x = a.y * b.z - a.z * b.y
        // result.y = a.z * b.x - a.x * b.z
        // result.z = a.x * b.y - a.y * b.x
        let result = self.take_stack_slot(3);
        let a = arg_positions[0];
        let b = arg_positions[1];
        let mul = Op::MultiplyF32;
        let sub = Op::MinusF32;
        let ayz = self.emit_binary(mul, a + 1, b + 2);
        let azy = self.emit_binary(mul, a + 2, b + 1);
        self.push_instruction(Instruction {
          op: sub,
          arg_positions: [ayz, azy, 0],
          return_position: result,
        });
        let azx = self.emit_binary(mul, a + 2, b);
        let axz = self.emit_binary(mul, a, b + 2);
        self.push_instruction(Instruction {
          op: sub,
          arg_positions: [azx, axz, 0],
          return_position: result + 1,
        });
        let axy = self.emit_binary(mul, a, b + 1);
        let ayx = self.emit_binary(mul, a + 1, b);
        self.push_instruction(Instruction {
          op: sub,
          arg_positions: [axy, ayx, 0],
          return_position: result + 2,
        });
        Some(result)
      }
      "reflect" => {
        // reflect(I, N) = I - 2 * dot(N, I) * N
        let (count, elem) = vec_kind(&arg_types[0]).unwrap();
        let dot_pos =
          self.emit_dot(&elem, count, arg_positions[1], arg_positions[0]);
        let two_slot = self.emit_f32_constant(2.0);
        let two_dot = self.emit_binary(Op::MultiplyF32, two_slot, dot_pos);
        let scaled = self.emit_fanout_binary_scalar_lhs(
          Op::MultiplyF32,
          two_dot,
          arg_positions[1],
          count,
        );
        Some(self.emit_fanout_binary(
          Op::MinusF32,
          arg_positions[0],
          scaled,
          count,
        ))
      }
      "refract" => {
        // WGSL refract(I, N, eta):
        //   k = 1 - eta*eta*(1 - dot(N,I)*dot(N,I))
        //   if k < 0 return vec(0)
        //   else return eta*I - (eta*dot(N,I) + sqrt(k))*N
        let (count, elem) = vec_kind(&arg_types[0]).unwrap();
        let i_pos = arg_positions[0];
        let n_pos = arg_positions[1];
        let eta = arg_positions[2];
        let ni = self.emit_dot(&elem, count, n_pos, i_pos);
        let ni_sq = self.emit_binary(Op::MultiplyF32, ni, ni);
        let one_slot = self.emit_f32_constant(1.0);
        let one_minus_nisq = self.emit_binary(Op::MinusF32, one_slot, ni_sq);
        let eta_sq = self.emit_binary(Op::MultiplyF32, eta, eta);
        let etasq_term =
          self.emit_binary(Op::MultiplyF32, eta_sq, one_minus_nisq);
        let k = self.emit_binary(Op::MinusF32, one_slot, etasq_term);
        let zero_slot = self.emit_f32_constant(0.0);
        let k_neg = self.emit_binary(Op::LessThanF32, k, zero_slot);
        let k_neg_f32 = self.emit_unary(Op::BoolToF32, k_neg);
        let safe_k = self.emit_binary(Op::MaxF32, k, zero_slot);
        let sqrt_k = self.emit_unary(Op::Sqrt, safe_k);
        let eta_ni = self.emit_binary(Op::MultiplyF32, eta, ni);
        let scalar = self.emit_binary(Op::PlusF32, eta_ni, sqrt_k);
        let eta_i = self.emit_fanout_binary_scalar_lhs(
          Op::MultiplyF32,
          eta,
          i_pos,
          count,
        );
        let scaled_n = self.emit_fanout_binary_scalar_lhs(
          Op::MultiplyF32,
          scalar,
          n_pos,
          count,
        );
        let result_when_ok =
          self.emit_fanout_binary(Op::MinusF32, eta_i, scaled_n, count);
        let zero_vec = self.take_stack_slot(count);
        for i in 0..count {
          self.push_instruction(Instruction {
            op: Op::Constant,
            arg_positions: [0, 0, 0],
            return_position: zero_vec + i,
          });
        }
        // (vec zero loop kept inline since it writes to consecutive slots,
        //  not a single fresh slot — emit_*_constant wouldn't fit cleanly.)
        let result = self.take_stack_slot(count);
        for i in 0..count {
          self.push_instruction(Instruction {
            op: Op::Mix,
            arg_positions: [result_when_ok + i, zero_vec + i, k_neg_f32],
            return_position: result + i,
          });
        }
        Some(result)
      }
      "transpose" => {
        let (cols, rows, _elem) = mat_kind(&arg_types[0]).unwrap();
        let src = arg_positions[0];
        let result = self.take_stack_slot(cols * rows);
        for c_dst in 0..rows {
          for r_dst in 0..cols {
            let c_src = r_dst;
            let r_src = c_dst;
            self.push_instruction(Instruction {
              op: Op::Move,
              arg_positions: [src + c_src * rows + r_src, 1, 0],
              return_position: result + c_dst * cols + r_dst,
            });
          }
        }
        Some(result)
      }
      "determinant" => self.emit_determinant(&arg_types[0], arg_positions[0]),
      "face-forward" => {
        // WGSL faceForward(e1, e2, e3) = if dot(e2,e3) < 0 then e1 else -e1
        let (count, elem) = vec_kind(&arg_types[0]).unwrap();
        let dot_pos =
          self.emit_dot(&elem, count, arg_positions[1], arg_positions[2]);
        let zero_slot = self.emit_f32_constant(0.0);
        let lt_zero = self.emit_binary(Op::LessThanF32, dot_pos, zero_slot);
        let lt_zero_f32 = self.emit_unary(Op::BoolToF32, lt_zero);
        let neg_e1 =
          self.emit_fanout_unary(Op::NegateF32, arg_positions[0], count);
        let result = self.take_stack_slot(count);
        for i in 0..count {
          self.push_instruction(Instruction {
            op: Op::Mix,
            arg_positions: [neg_e1 + i, arg_positions[0] + i, lt_zero_f32],
            return_position: result + i,
          });
        }
        Some(result)
      }
      "zeroed-array" => {
        // Statically-sized zeroed array: allocate and zero-fill its slots —
        // zero is also the null heap id and the zero value of every closure
        // scope, so elements of any type start zeroed. (The runtime-sized
        // form only appears in positions the CPU-mode interceptions handle.)
        let total = vm_stack_size(return_type);
        let result = self.take_stack_slot(total);
        for i in 0..total {
          self.push_instruction(Instruction {
            op: Op::Constant,
            arg_positions: [0, 0, 0],
            return_position: result + i,
          });
        }
        Some(result)
      }
      "any" | "all" => {
        // OR (any) / AND (all) reduction over a boolean vector's
        // components; the scalar-bool overload is the identity.
        let op = if f_name == "any" {
          Op::LogicalOr
        } else {
          Op::LogicalAnd
        };
        if let Some((n, _)) = vec_kind(&arg_types[0]) {
          let result = self.take_stack_slot(1);
          self.push_instruction(Instruction {
            op: Op::Move,
            arg_positions: [arg_positions[0], 1, 0],
            return_position: result,
          });
          for i in 1..n {
            self.push_instruction(Instruction {
              op,
              arg_positions: [result, arg_positions[0] + i, 0],
              return_position: result,
            });
          }
          Some(result)
        } else {
          Some(arg_positions[0])
        }
      }
      "pack-4x8-snorm" => {
        Some(self.emit_unary(Op::PackSnorm4x8, arg_positions[0]))
      }
      "unpack-4x8-snorm" => {
        let result = self.take_stack_slot(4);
        self.push_instruction(Instruction {
          op: Op::UnpackSnorm4x8,
          arg_positions: [arg_positions[0], 0, 0],
          return_position: result,
        });
        Some(result)
      }
      "pack-4x8-unorm" => {
        Some(self.emit_unary(Op::PackUnorm4x8, arg_positions[0]))
      }
      "unpack-4x8-unorm" => {
        let result = self.take_stack_slot(4);
        self.push_instruction(Instruction {
          op: Op::UnpackUnorm4x8,
          arg_positions: [arg_positions[0], 0, 0],
          return_position: result,
        });
        Some(result)
      }
      "pack-2x16-snorm" => {
        Some(self.emit_unary(Op::PackSnorm2x16, arg_positions[0]))
      }
      "unpack-2x16-snorm" => {
        let result = self.take_stack_slot(2);
        self.push_instruction(Instruction {
          op: Op::UnpackSnorm2x16,
          arg_positions: [arg_positions[0], 0, 0],
          return_position: result,
        });
        Some(result)
      }
      "pack-2x16-unorm" => {
        Some(self.emit_unary(Op::PackUnorm2x16, arg_positions[0]))
      }
      "unpack-2x16-unorm" => {
        let result = self.take_stack_slot(2);
        self.push_instruction(Instruction {
          op: Op::UnpackUnorm2x16,
          arg_positions: [arg_positions[0], 0, 0],
          return_position: result,
        });
        Some(result)
      }
      "pack-4x8-u8" => Some(self.emit_unary(Op::Pack4xU8, arg_positions[0])),
      "unpack-4x8-u8" => {
        let result = self.take_stack_slot(4);
        self.push_instruction(Instruction {
          op: Op::Unpack4xU8,
          arg_positions: [arg_positions[0], 0, 0],
          return_position: result,
        });
        Some(result)
      }
      "pack-4x8-i8" => Some(self.emit_unary(Op::Pack4xI8, arg_positions[0])),
      "pack-4x8-i8-clamp" => {
        Some(self.emit_unary(Op::Pack4xI8Clamp, arg_positions[0]))
      }
      "pack-4x8-u8-clamp" => {
        Some(self.emit_unary(Op::Pack4xU8Clamp, arg_positions[0]))
      }
      "pack-2x16-float" => {
        Some(self.emit_unary(Op::Pack2x16Float, arg_positions[0]))
      }
      "unpack-2x16-float" => {
        let result = self.take_stack_slot(2);
        self.push_instruction(Instruction {
          op: Op::Unpack2x16Float,
          arg_positions: [arg_positions[0], 0, 0],
          return_position: result,
        });
        Some(result)
      }
      "unpack-4x8-i8" => {
        let result = self.take_stack_slot(4);
        self.push_instruction(Instruction {
          op: Op::Unpack4xI8,
          arg_positions: [arg_positions[0], 0, 0],
          return_position: result,
        });
        Some(result)
      }
      "dot-4-u8-packed" => Some(self.emit_binary(
        Op::Dot4U8Packed,
        arg_positions[0],
        arg_positions[1],
      )),
      "dot-4-i8-packed" => Some(self.emit_binary(
        Op::Dot4I8Packed,
        arg_positions[0],
        arg_positions[1],
      )),
      // Atomics: the VM runs one thread, so each op is the plain word
      // operation on the atomic's slot (`arg_positions[0]`, which an element
      // of an array of atomics reaches through its write-back). The
      // read-modify-write ops return the value from before the op.
      "atomic-load" => Some(self.emit_word_copy(arg_positions[0])),
      "atomic-store" => {
        self.emit_word_move(arg_positions[1], arg_positions[0]);
        None
      }
      "atomic-exchange" => {
        let old = self.emit_word_copy(arg_positions[0]);
        self.emit_word_move(arg_positions[1], arg_positions[0]);
        Some(old)
      }
      "atomic-add" | "atomic-sub" | "atomic-max" | "atomic-min"
      | "atomic-and" | "atomic-or" | "atomic-xor" => {
        let value_type = &arg_types[1];
        let op = match f_name {
          "atomic-add" => arithmetic_op_for(value_type, "+"),
          "atomic-sub" => arithmetic_op_for(value_type, "-"),
          "atomic-max" => max_op_for(value_type),
          "atomic-min" => min_op_for(value_type),
          "atomic-and" => bitwise_op_for(value_type, "&"),
          "atomic-or" => bitwise_op_for(value_type, "|"),
          _ => bitwise_op_for(value_type, "^"),
        };
        let old = self.emit_word_copy(arg_positions[0]);
        let new = self.emit_binary(op, old, arg_positions[1]);
        self.emit_word_move(new, arg_positions[0]);
        Some(old)
      }
      _ => todo!("haven't implemented builtin fn \"{f_name}\" for the VM yet"),
    }
  }

  /// determinant — supports square 2x2, 3x3, 4x4 f32 matrices.
  fn emit_determinant(&mut self, arg_type: &Type, m: u16) -> Option<u16> {
    let (cols, rows, _elem) = mat_kind(arg_type).unwrap();
    assert_eq!(cols, rows);
    let n = cols;
    let s = |row: u16, col: u16| m + col * n + row;
    match n {
      2 => {
        let ad = self.emit_binary(Op::MultiplyF32, s(0, 0), s(1, 1));
        let bc = self.emit_binary(Op::MultiplyF32, s(1, 0), s(0, 1));
        Some(self.emit_binary(Op::MinusF32, ad, bc))
      }
      3 => {
        let a = s(0, 0);
        let b = s(0, 1);
        let c = s(0, 2);
        let d = s(1, 0);
        let e = s(1, 1);
        let f = s(1, 2);
        let g = s(2, 0);
        let h = s(2, 1);
        let i = s(2, 2);
        Some(self.emit_det3(a, b, c, d, e, f, g, h, i))
      }
      4 => {
        let elem: Vec<Vec<u16>> =
          (0..4).map(|r| (0..4).map(|c| s(r, c)).collect()).collect();
        let mut signed_terms: Vec<(bool, u16)> = vec![];
        for j in 0..4 {
          let cols_kept: Vec<u16> = (0..4).filter(|c| *c != j).collect();
          let r_kept: Vec<u16> = (1..4).collect();
          let a = elem[r_kept[0] as usize][cols_kept[0] as usize];
          let b = elem[r_kept[0] as usize][cols_kept[1] as usize];
          let c = elem[r_kept[0] as usize][cols_kept[2] as usize];
          let d = elem[r_kept[1] as usize][cols_kept[0] as usize];
          let e = elem[r_kept[1] as usize][cols_kept[1] as usize];
          let f = elem[r_kept[1] as usize][cols_kept[2] as usize];
          let g = elem[r_kept[2] as usize][cols_kept[0] as usize];
          let h = elem[r_kept[2] as usize][cols_kept[1] as usize];
          let i = elem[r_kept[2] as usize][cols_kept[2] as usize];
          let minor = self.emit_det3(a, b, c, d, e, f, g, h, i);
          let term =
            self.emit_binary(Op::MultiplyF32, elem[0][j as usize], minor);
          signed_terms.push((j % 2 == 0, term));
        }
        let mut acc: Option<u16> = None;
        for (positive, term) in signed_terms {
          acc = Some(match acc {
            None => {
              if positive {
                term
              } else {
                let zero = self.emit_f32_constant(0.0);
                self.emit_binary(Op::MinusF32, zero, term)
              }
            }
            Some(p) => {
              if positive {
                self.emit_binary(Op::PlusF32, p, term)
              } else {
                self.emit_binary(Op::MinusF32, p, term)
              }
            }
          });
        }
        Some(acc.unwrap())
      }
      _ => unreachable!("determinant only defined for 2x2, 3x3, 4x4"),
    }
  }

  /// 3x3 determinant via standard cofactor expansion: a(ei-fh) - b(di-fg) + c(dh-eg).
  fn emit_det3(
    &mut self,
    a: u16,
    b: u16,
    c: u16,
    d: u16,
    e: u16,
    f: u16,
    g: u16,
    h: u16,
    i: u16,
  ) -> u16 {
    let ei = self.emit_binary(Op::MultiplyF32, e, i);
    let fh = self.emit_binary(Op::MultiplyF32, f, h);
    let m1 = self.emit_binary(Op::MinusF32, ei, fh);
    let am1 = self.emit_binary(Op::MultiplyF32, a, m1);
    let di = self.emit_binary(Op::MultiplyF32, d, i);
    let fg = self.emit_binary(Op::MultiplyF32, f, g);
    let m2 = self.emit_binary(Op::MinusF32, di, fg);
    let bm2 = self.emit_binary(Op::MultiplyF32, b, m2);
    let dh = self.emit_binary(Op::MultiplyF32, d, h);
    let eg = self.emit_binary(Op::MultiplyF32, e, g);
    let m3 = self.emit_binary(Op::MinusF32, dh, eg);
    let cm3 = self.emit_binary(Op::MultiplyF32, c, m3);
    let am1_minus_bm2 = self.emit_binary(Op::MinusF32, am1, bm2);
    self.emit_binary(Op::PlusF32, am1_minus_bm2, cm3)
  }

  pub(crate) fn finalize(
    self,
    init_function_index: Option<usize>,
    deferred_copy_backs: Vec<DeferredCopyBack>,
  ) -> (BytecodeProgram, Vec<Arc<str>>) {
    let code: Code = Code {
      function_instructions: self.instructions,
      functions: self
        .finished_functions
        .iter()
        .map(|f| Function {
          instructions: f.instructions.clone(),
          return_position: f.stack_frame_start,
          arg_words: f.arg_sizes.iter().copied().sum(),
          first_arg_position: f
            .arg_positions
            .first()
            .copied()
            .unwrap_or(f.stack_frame_start),
        })
        .collect(),
      init_function_index,
      globals: self.global_slots,
      min_stack_size: self.consumed_stack_space as usize,
      host_ops: self.host_ops,
      host_types: self.host_types,
      host_strings: self.host_strings,
      host_bindings: self.host_bindings,
      host_dispatches: self.host_dispatches,
      dyn_memory_count: self.dynamic_array_memory.len() as u16,
      cell_regions: self.cell_regions,
      dyn_memory_regions: {
        let mut regions: Vec<(Arc<str>, u16, u16)> = self
          .dynamic_array_memory
          .iter()
          .map(|(name, &(region, stride))| (name.clone(), region, stride))
          .collect();
        regions.sort_by_key(|(_, region, _)| *region);
        regions
      },
      shared_vars: self
        .shared_vars
        .into_iter()
        .map(|info| {
          info.expect(
            "thread-shared global never had its storage recorded during \
             global allocation",
          )
        })
        .collect(),
      source_positions: self.source_positions,
      instruction_sources: self.instruction_sources,
      documents: self.documents,
      described_sources: None,
      deferred_location_count: self.lazy.locations.len() as u16,
      deferred_owner_count: self.lazy.owners.len() as u16,
      deferred_copy_backs,
      deferred_owner_bindings: {
        let mut bindings = vec![u16::MAX; self.lazy.owners.len()];
        for (global, &owner) in self.lazy.owners.iter() {
          if let Some(&binding) = self.binding_indices.get(global) {
            bindings[usize::from(owner)] = binding;
          }
        }
        bindings
      },
      exports: self.exports,
    };
    // The CPU runtime runs the initializers itself, with its host: they can
    // use builtins that run as host ops, like `string`.
    let program = if self.cpu_mode {
      BytecodeProgram::without_initializing(code)
    } else {
      BytecodeProgram::from_code(code)
    };
    (
      program,
      self
        .finished_functions
        .iter()
        .map(|f| f.name.clone())
        .collect(),
    )
  }

  // --- CPU-runtime-mode helpers ---

  /// Append `op` to the host-op table and emit a `HostCall` instruction
  /// referencing it.
  pub(crate) fn emit_host_op(&mut self, op: HostOp) {
    let index = self.host_ops.len() as u16;
    self.host_ops.push(op);
    self.push_instruction(Instruction {
      op: Op::HostCall,
      arg_positions: [index, 0, 0],
      return_position: 0,
    });
  }
  pub(crate) fn host_type_index(&mut self, ty: &Type) -> u16 {
    if let Some(i) = self.host_types.iter().position(|t| t == ty) {
      i as u16
    } else {
      self.host_types.push(ty.clone());
      (self.host_types.len() - 1) as u16
    }
  }
  pub(crate) fn host_string_index(&mut self, s: &str) -> u16 {
    if let Some(i) = self.host_strings.iter().position(|t| &**t == s) {
      i as u16
    } else {
      self.host_strings.push(s.into());
      (self.host_strings.len() - 1) as u16
    }
  }
  /// Makes the deferred locations overlapping slots `start..start + size`
  /// current before they're touched (see `LazyCopyBacks`).
  pub(crate) fn emit_location_checks(&mut self, start: u16, size: u16) {
    if self.lazy.compiling_copy_backs {
      return;
    }
    for index in self.lazy.overlapping_locations(start, size) {
      self.push_instruction(Instruction {
        op: Op::ResolveDeferred,
        arg_positions: [index, 0, 0],
        return_position: 0,
      });
    }
  }
  /// Registers the locations at `paths` within a value of type `t` at slot
  /// `start`, returning their indices.
  fn register_locations(
    &mut self,
    paths: &[Vec<Arc<str>>],
    start: u16,
    t: &Type,
  ) -> Vec<u16> {
    paths
      .iter()
      .filter_map(|path| {
        let (offset, size) = vm_path_slots(t, path)?;
        let slots = (start + offset, size);
        if size == 0 {
          return None;
        }
        Some(self.location_index(slots).unwrap_or_else(|| {
          self.lazy.locations.push(slots);
          (self.lazy.locations.len() - 1) as u16
        }))
      })
      .collect()
  }
  /// Registers the locations in a variable's storage, at slot `start` with
  /// type `t` (a `let`-bound `@var` named `local`, or the scope of frame
  /// function `frame`), dropping their deferrals: the storage is getting a
  /// new value.
  pub(crate) fn register_variable_locations(
    &mut self,
    variable: VariableStorage,
    start: u16,
    t: &Type,
  ) {
    let paths = match variable {
      VariableStorage::Local(local) => {
        let Some(function) = &self.current_function else {
          return;
        };
        self
          .lazy
          .candidates
          .locals
          .get(&(function.name.clone(), local.clone()))
      }
      VariableStorage::FrameScope(frame) => {
        self.lazy.candidates.frame_scopes.get(frame)
      }
    };
    let Some(paths) = paths.cloned() else {
      return;
    };
    for index in self.register_locations(&paths, start, t) {
      self.push_instruction(Instruction {
        op: Op::DropDeferred,
        arg_positions: [index, 0, 0],
        return_position: 0,
      });
    }
  }
  /// Registers the locations in global `name` (one only the VM holds), at
  /// slot `start` with type `t`.
  pub(crate) fn register_global_locations(
    &mut self,
    name: &Arc<str>,
    start: u16,
    t: &Type,
  ) {
    if let Some(paths) = self.lazy.candidates.globals.get(name).cloned() {
      self.register_locations(&paths, start, t);
    }
  }
  /// The slots a place (a variable, or a field of one) occupies, when
  /// they're static.
  pub(crate) fn static_place_slots(
    &self,
    place: &TypedExp,
  ) -> Option<(u16, u16)> {
    match &place.kind {
      ExpKind::Name(name) => {
        if self.dynamic_array_memory.contains_key(name)
          || self.dynamic_globals.contains_key(name)
        {
          return None;
        }
        let slot = self
          .globals
          .get(name)
          .or_else(|| self.locals.get(name))
          .copied()?;
        Some((slot, vm_stack_size(&place.data.unwrap_known())))
      }
      ExpKind::Access(Accessor::Field(field_name), inner) => {
        let (start, _) = self.static_place_slots(inner)?;
        let Type::Struct(s) = inner.data.unwrap_known() else {
          return None;
        };
        let mut offset = 0u16;
        for field in s.fields.iter() {
          if field.name == *field_name {
            break;
          }
          offset += vm_stack_size(&field.field_type.unwrap_known());
        }
        Some((start + offset, vm_stack_size(&place.data.unwrap_known())))
      }
      _ => None,
    }
  }
  /// When `assignment` is a dispatch's copy-back of a written capture's
  /// global into the place it captured (`Program::add_dispatch_copy_backs`;
  /// the globals are the compiler's, so nothing else reads one) and the
  /// place is a deferrable location, defers it and returns true.
  pub(crate) fn try_defer_copy_back(&mut self, args: &[TypedExp]) -> bool {
    if self.lazy.compiling_copy_backs {
      return false;
    }
    let ExpKind::Name(global) = &args[1].kind else {
      return false;
    };
    let Some(&owner) = self.lazy.owners.get(global) else {
      return false;
    };
    let Some(location) = self.deferrable_location(&args[0]) else {
      return false;
    };
    let index = self.lazy.copy_back(
      location,
      owner,
      global,
      &args[0].data.unwrap_known(),
      &args[0].source_trace,
    );
    self.push_instruction(Instruction {
      op: Op::Defer,
      arg_positions: [index, 0, 0],
      return_position: 0,
    });
    true
  }
  /// The index of the location `place` is, when it's one.
  fn deferrable_location(&self, place: &TypedExp) -> Option<u16> {
    self.location_index(self.static_place_slots(place)?)
  }
  /// The index of the location at `slots`.
  fn location_index(&self, slots: (u16, u16)) -> Option<u16> {
    self
      .lazy
      .locations
      .iter()
      .position(|&location| location == slots)
      .map(|index| index as u16)
  }
  /// Seeds a dispatched closure's capture: `seed` compiles the captured
  /// value and writes it into the capture's globals. A written capture's
  /// global may hold a deferred location's value: when that's this
  /// capture's location, the global already holds its value, so seeding is
  /// skipped; otherwise that location gets its value first.
  fn emit_capture_seed(
    &mut self,
    capture: &LiftedCapture,
    captured_value: &TypedExp,
    seed: impl FnOnce(&mut Self),
  ) {
    let Some(&owner) = self.lazy.owners.get(&capture.global) else {
      self.emit_read_only_capture_seed(capture, captured_value, seed);
      return;
    };
    let skip = self.deferrable_location(captured_value).map(|location| {
      let index = self.lazy.copy_back(
        location,
        owner,
        &capture.global,
        &captured_value.data.unwrap_known(),
        &captured_value.source_trace,
      );
      let jump = self.instructions.len();
      self.push_instruction(Instruction {
        op: Op::JumpWhenDeferredAs,
        arg_positions: [index, 0, 0],
        return_position: 0,
      });
      jump
    });
    self.push_instruction(Instruction {
      op: Op::ResolveOwner,
      arg_positions: [owner, 0, 0],
      return_position: 0,
    });
    seed(self);
    if let Some(jump) = skip {
      let end = self.instructions.len() as u32;
      self.instructions[jump].arg_positions[1] = (end >> 16) as u16;
      self.instructions[jump].arg_positions[2] = end as u16;
    }
  }
  /// Seeds a capture the dispatched closure only reads. When the captured
  /// value is a deferred location's, held by another capture's global, the
  /// capture gets it by a copy on the GPU.
  fn emit_read_only_capture_seed(
    &mut self,
    capture: &LiftedCapture,
    captured_value: &TypedExp,
    seed: impl FnOnce(&mut Self),
  ) {
    let binding = self.binding_indices.get(&capture.global).copied();
    let location = (capture.split.is_none() && binding.is_some())
      .then(|| self.deferrable_location(captured_value))
      .flatten();
    let Some(location) = location else {
      seed(self);
      return;
    };
    let owner_binding = self.take_stack_slot(1);
    self.push_instruction(Instruction {
      op: Op::DeferredOwnerBinding,
      arg_positions: [location, 0, 0],
      return_position: owner_binding,
    });
    let to_seed = self.instructions.len();
    self.push_instruction(Instruction {
      op: Op::JumpWhenNot,
      arg_positions: [owner_binding, 0, 0],
      return_position: 0,
    });
    self.emit_host_op(HostOp::CopyBindingOnGpu {
      binding: binding.unwrap(),
      source_slot: owner_binding,
    });
    let to_end = self.instructions.len();
    self.push_instruction(Instruction {
      op: Op::Jump,
      arg_positions: [0, 0, 0],
      return_position: 0,
    });
    let seed_start = self.instructions.len() as u32;
    self.instructions[to_seed].arg_positions[1] = (seed_start >> 16) as u16;
    self.instructions[to_seed].arg_positions[2] = seed_start as u16;
    seed(self);
    let end = self.instructions.len() as u32;
    self.instructions[to_end].arg_positions[0] = (end >> 16) as u16;
    self.instructions[to_end].arg_positions[1] = end as u16;
  }
  /// Compiles the deferred copy-backs' functions, each assigning its
  /// capture's global to its location (bound as a local named for the
  /// purpose).
  pub(crate) fn compile_deferred_copy_backs(
    &mut self,
    names: &RwLock<NameContext>,
  ) -> Vec<DeferredCopyBack> {
    self.lazy.compiling_copy_backs = true;
    let copy_backs = mem::take(&mut self.lazy.copy_backs);
    let compiled = copy_backs
      .into_iter()
      .map(|(location, owner, global, value_type, source_trace)| {
        let mut names = names.write().unwrap();
        let function_name = names.gensym("deferred-copy-back");
        let place = names.gensym("deferred-location");
        drop(names);
        self.open_function(function_name, 0);
        self
          .locals
          .insert(place.clone(), self.lazy.locations[location as usize].0);
        let b = ExpBuilder::at(&source_trace);
        b.assign(
          b.name(&place, &value_type),
          global_read(&b, &global, &value_type),
        )
        .compile_to_bytecode(CompilePosition::Value, self);
        self.locals.remove(&place);
        self.close_function();
        DeferredCopyBack {
          function: (self.finished_functions.len() - 1) as u16,
          location,
          owner,
        }
      })
      .collect();
    self.lazy.compiling_copy_backs = false;
    compiled
  }
  /// Emits a GPU→CPU sync check for each GPU-bound global in `names` — the
  /// VM equivalent of the tree-walker's `check_cpu_readable` before an
  /// application evaluates.
  /// Emits a GPU→CPU sync check before a read of `name`, when it's a
  /// GPU-bound global (CPU-runtime mode only): a `CheckGpuRead`, which only
  /// reaches the host's `CheckGpuToCpu` when a dispatch may have written
  /// the binding since the CPU last read it. Every read of a GPU-bound
  /// global gets one, since the GPU may have written it since whatever
  /// check preceded the enclosing application.
  pub(crate) fn emit_read_check(&mut self, name: &Arc<str>) {
    if !self.cpu_mode {
      return;
    }
    if let Some(binding) = self.binding_indices.get(name).copied() {
      let check = self.host_ops.len() as u16;
      self.host_ops.push(HostOp::CheckGpuToCpu { binding });
      self.push_instruction(Instruction {
        op: Op::CheckGpuRead,
        arg_positions: [binding, check, 0],
        return_position: 0,
      });
    }
  }
  /// Emits the host op dispatching GPU work, then marks every binding the
  /// work writes as possibly GPU-newer.
  fn emit_dispatch(&mut self, dispatch: HostOp, writes: &[u16]) {
    self.emit_host_op(dispatch);
    for &binding in writes {
      self.push_instruction(Instruction {
        op: Op::MarkGpuNewer,
        arg_positions: [binding, 0, 0],
        return_position: 0,
      });
    }
  }
  /// Emits the post-write bookkeeping for each global in `names` — the VM
  /// equivalent of the tree-walker's `mark_cpu_written` after an
  /// application evaluates: `MarkCpuWritten` host ops for GPU-bound globals
  /// (CPU-runtime mode only), and `MarkSharedDirty` for thread-shared
  /// globals (both modes — the audio thread tracks its own writes the same
  /// way).
  pub(crate) fn emit_write_marks(&mut self, names: &[Arc<str>]) {
    for name in names {
      if self.cpu_mode
        && let Some(binding) = self.binding_indices.get(name).copied()
      {
        self.emit_host_op(HostOp::MarkCpuWritten { binding });
      }
      if let Some(index) = self.shared_var_indices.get(name).copied() {
        self.push_instruction(Instruction {
          op: if self.shared_atomics.contains(name) {
            Op::SharedAtomicStore
          } else {
            Op::MarkSharedDirty
          },
          arg_positions: [index, 0, 0],
          return_position: 0,
        });
      }
    }
  }
  /// Resolves a function-reference argument of a dispatch builtin: returns
  /// the entry point's name and its GPU read/write sets as binding indices.
  /// If the reference is a scope construction (a dispatched closure with
  /// captured locals), also compiles the captured values into the closure's
  /// implicit scope binding global and marks it CPU-written — the VM
  /// equivalent of `upload_dispatched_closure_scope`.
  fn resolve_dispatched_fn(
    &mut self,
    arg: &TypedExp,
  ) -> (Arc<str>, Vec<u16>, Vec<u16>) {
    let Type::Function(signature) = arg.data.unwrap_known() else {
      panic!("dispatched function argument had a non-function type")
    };
    let ancestor = signature
      .abstract_ancestor
      .clone()
      .expect("dispatched function had no abstract ancestor");
    let ancestor = ancestor.read().unwrap();
    let entry_name = ancestor.name.clone();
    let FunctionImplementationKind::Composite(implementation) =
      &ancestor.implementation
    else {
      panic!("dispatched function {entry_name} wasn't composite")
    };
    let effects = implementation
      .read()
      .unwrap()
      .effects_with(&mut self.effects_memo);
    let (reads, writes) = effects.gpu_read_and_written_globals();
    let read_indices: Vec<u16> = reads
      .iter()
      .filter_map(|n| self.binding_indices.get(n).copied())
      .collect();
    let write_indices: Vec<u16> = writes
      .iter()
      .filter_map(|n| self.binding_indices.get(n).copied())
      .collect();
    // Scope construction: write each captured value into its own implicit
    // binding (created by extract_dispatched_closure_scopes) so the
    // dispatch's pre-upload ships them to the GPU. Construction args align
    // with the scope struct's fields by order; captured closures recurse
    // into their own scope's bindings, walking the closure value's flat
    // slot layout by field offsets.
    if let ExpKind::Application(_, captured) = &arg.kind {
      let scope_struct = ancestor
        .captured_scope
        .as_ref()
        .expect("dispatched closure construction without captured scope");
      let captures = self
        .lifted_gpu_captures
        .get(&entry_name)
        .unwrap_or_else(|| {
          panic!(
            "compiler bug: no lifted-capture record for dispatched entry \
             `{entry_name}`"
          )
        })
        .clone();
      assert_eq!(
        scope_struct.fields.len(),
        captures.fields.len(),
        "lifted-capture record misaligned with scope struct"
      );
      for (capture, captured_value) in
        captures.fields.iter().zip(captured.iter())
      {
        self.emit_capture_seed(capture, captured_value, |state| {
          let value_pos = captured_value
            .compile_to_bytecode(CompilePosition::Value, state)
            .unwrap();
          state.emit_lifted_capture_write(capture, value_pos);
        });
      }
    }
    (entry_name, read_indices, write_indices)
  }
  /// Writes every capture of a `start-audio`d closure's scope into its
  /// lifted global (see `extract_audio_closure_scopes`), reading from the
  /// scope value's flat slot layout starting at `base_pos`. The audio-scope
  /// sibling of `emit_lifted_capture_write`. Every seeded global's name is
  /// pushed into `seeded`, so the caller can mark exactly those vars
  /// shared-dirty inside the same one-shot guard the writes run under.
  fn emit_audio_scope_seed_writes(
    &mut self,
    scope_struct: &AbstractStruct,
    base_pos: u16,
    captures: &LiftedCaptures,
    seeded: &mut Vec<Arc<str>>,
  ) {
    assert_eq!(
      scope_struct.fields.len(),
      captures.fields.len(),
      "lifted-capture record misaligned with scope struct"
    );
    let mut offset = 0u16;
    for capture in captures.fields.iter() {
      let global_name = &capture.global;
      let value_type = &capture.value_type;
      if let Some((memory, _)) =
        self.dynamic_array_memory.get(global_name).copied()
      {
        // A runtime-sized capture: the value slot holds a heap id; copy
        // its payload into the global's region.
        self.push_instruction(Instruction {
          op: Op::RegionFromHeap,
          arg_positions: [memory, base_pos + offset, 0],
          return_position: 0,
        });
      } else if let Some(position) = self.globals.get(global_name).copied() {
        let value_size = vm_stack_size(value_type);
        if value_size > 0 {
          // `emit_value_copy` keeps the single-`Move` fast path for flat
          // captures; a capture that embeds heap ids gets the
          // release-Move-promote sequence so the global owns its own
          // shares of the ids rather than borrowing the closure value's.
          self.emit_value_copy(
            base_pos + offset,
            value_size,
            position,
            value_type,
          );
        }
      } else {
        panic!(
          "lifted audio scope global `{global_name}` not found during \
           bytecode compilation"
        )
      }
      seeded.push(global_name.clone());
      offset += vm_stack_size(value_type);
    }
  }
  /// Writes one capture of a dispatched closure into its bindings (see
  /// `LiftedCapture`), reading the value from `value_pos`: the whole value,
  /// or for a split one, each runtime-sized array into its part's binding
  /// and the remaining words into the capture's own.
  fn emit_lifted_capture_write(
    &mut self,
    capture: &LiftedCapture,
    value_pos: u16,
  ) {
    let Some(split) = &capture.split else {
      self.emit_capture_field_write(
        &capture.global,
        &capture.value_type,
        value_pos,
      );
      return;
    };
    for part in split.parts.iter() {
      let offset = vm_path_offset(&capture.value_type, &part.path);
      self.emit_capture_field_write(
        &part.global,
        &part.part_type,
        value_pos + offset,
      );
    }
    if split.rest_type.is_none() {
      return;
    }
    let Some(&binding) = self.binding_indices.get(&capture.global) else {
      return;
    };
    let HostBindingStorage::Slots { position, .. } =
      self.host_bindings[binding as usize].storage
    else {
      panic!("a split capture's remaining fields weren't slot-backed")
    };
    let paths: Vec<&[Arc<str>]> =
      split.parts.iter().map(|part| &part.path[..]).collect();
    let mut runs = vec![];
    kept_word_runs(&capture.value_type, &paths, 0, &mut runs);
    let mut destination = position;
    for (source_offset, length) in runs {
      self.push_instruction(Instruction {
        op: Op::Move,
        arg_positions: [value_pos + source_offset, length, 0],
        return_position: destination,
      });
      destination += length;
    }
    self.emit_host_op(HostOp::MarkCpuWritten { binding });
  }
  /// Writes one data capture into its implicit binding: a `Move` for
  /// slot-backed bindings, or a `RegionFromHeap` for runtime-sized
  /// captures (the value slot holds a heap id; its payload is copied
  /// into the binding's region, exactly like whole-array assignment to a
  /// dynamic global).
  fn emit_capture_field_write(
    &mut self,
    global_name: &Arc<str>,
    field_type: &Type,
    value_pos: u16,
  ) {
    // A capture no shader reads (a captured closure the dispatched code
    // never calls) isn't a GPU binding: there's nothing to upload.
    let Some(&binding) = self.binding_indices.get(global_name) else {
      return;
    };
    match self.host_bindings[binding as usize].storage {
      HostBindingStorage::Slots { position, .. } => {
        let value_size = vm_stack_size(field_type);
        if value_size > 0 {
          self.push_instruction(Instruction {
            op: Op::Move,
            arg_positions: [value_pos, value_size, 0],
            return_position: position,
          });
        }
      }
      HostBindingStorage::DynamicMemory { memory } => {
        self.push_instruction(Instruction {
          op: Op::RegionFromHeap,
          arg_positions: [memory, value_pos, 0],
          return_position: 0,
        });
      }
      _ => panic!(
        "dispatched closure capture binding wasn't slot- or region-backed"
      ),
    }
    self.emit_host_op(HostOp::MarkCpuWritten { binding });
  }
}

// =============================================================================
// Free utility functions (don't take state)
// =============================================================================

/// Slot count of `t` in the VM's flat layout. Function-typed values are
/// represented by their captured scope's data (zero slots for scope-less
/// closures) — the code part of a closure is static, so only its captured
/// state occupies memory.
/// How many VM slots a value of type `t` occupies. The VM addresses its
/// slots with `u16`s, so a type needing more than that is a hard error,
/// never a truncated size.
pub fn vm_stack_size(t: &Type) -> u16 {
  let words = vm_stack_words(t);
  u16::try_from(words).unwrap_or_else(|_| {
    panic!(
      "a value of type {} needs {words} VM slots, more than the VM's 65536",
      TypeDescription::from(t.clone())
    )
  })
}

fn vm_stack_words(t: &Type) -> usize {
  match t {
    // A runtime-sized array *value* is a one-word heap id (see the
    // `Heap*` opcodes); only dynamic globals get region storage.
    Type::Array(Some(ConcreteArraySize::Unsized), _) => 1,
    // Strings are heap-backed the same way (see the `Str*` opcodes).
    Type::String => 1,
    // A fixed-size array occupies count × element-size slots. Recursing
    // with stack sizing rather than delegating to the flat layout is what
    // lets elements be heap values (one id word each) or embed them.
    Type::Array(Some(size), inner) => {
      let count = size.as_literal().unwrap_or_else(|| {
        panic!("vm_stack_size: non-literal array size in {t:?}")
      });
      count as usize * vm_stack_words(&inner.unwrap_known())
    }
    // Enums may carry runtime-sized payloads on the CPU (as heap-id words),
    // which `flat_data_size_in_u32s` can't size — compute the layout
    // (discriminant + max variant payload) with heap-id-aware field sizes.
    Type::Enum(e) => {
      1 + e
        .variants
        .iter()
        .map(|v| match v.inner_type.unwrap_known() {
          Type::Unit => 0,
          inner => vm_stack_words(&inner),
        })
        .max()
        .unwrap_or(0)
    }
    // A closure value occupies its captured scope's slots.
    Type::Function(_) => t
      .closure_data_type()
      .map_or(0, |data| vm_stack_words(&data)),
    _ => {
      match t
        .flat_data_size_in_u32s(&crate::compiler::error::SourceTrace::empty())
      {
        Ok(size) => size as usize,
        // flat_data_size_in_u32s errors on heap values nested in a struct —
        // e.g. a scope struct capturing a closure that captures a
        // runtime-sized array. Recurse per-field so each field sizes by
        // stack layout. (Not the default path: flat_data_size_in_u32s
        // special-cases matNxM sizing.)
        Err(e) => {
          if let Type::Struct(s) = t {
            s.fields
              .iter()
              .map(|field| vm_stack_words(&field.field_type.unwrap_known()))
              .sum()
          } else {
            panic!("vm_stack_size: unsizable type {t:?}: {e:?}")
          }
        }
      }
    }
  }
}

/// The op for copying a value of type `t` between slot regions: plain
/// `Move` fan-out for flat data, `HeapCopy` for runtime-sized array
/// values (which must take a fresh payload-sharing heap id so the copy has
/// value semantics — mutating either side copies-on-writes away from the
/// other).
/// True when an expression compiles to a slot owned by a *variable*
/// rather than by the expression's own site: a bare `Name`, or a chain
/// of field accesses rooted in one (`Accessor::Field` compiles to
/// base-slot + offset, an alias into the variable's storage). Array
/// indexing and swizzles always load into site-owned slots, so they
/// terminate a chain.
fn aliases_variable_storage(e: &TypedExp) -> bool {
  match &e.kind {
    ExpKind::Name(_) => true,
    ExpKind::Access(Accessor::Field(_), inner) => {
      aliases_variable_storage(inner)
    }
    _ => false,
  }
}

/// True for an array element, or a field chain into one: its words are
/// read out with any heap ids borrowed from the array, which can replace
/// or free them (a write-back through a reference to the element, say)
/// while a binding of the value is still live.
fn reads_array_element(e: &TypedExp) -> bool {
  match &e.kind {
    ExpKind::Access(Accessor::ArrayIndex(_), _) => true,
    ExpKind::Access(Accessor::Field(_), inner) => reads_array_element(inner),
    _ => false,
  }
}

/// Which storage an embedding-element container lives in: a heap cell
/// (locals and values, addressed through the id in a slot) or a
/// dynamic-memory region (globals). Regions are never `Arc`-shared, so
/// only cells need ensure-unique treatment.
#[derive(Clone, Copy)]
pub(crate) enum EmbeddingContainer {
  Cell(u16),
  Region(u16),
}

/// True for types whose VM value representation is a single heap id —
/// runtime-sized arrays and strings. Containers of such elements use
/// `DynMemory::Cells` storage (owned `Arc` children) rather than flat
/// words.
pub(crate) fn is_heap_value_type(t: &Type) -> bool {
  matches!(
    t,
    Type::Array(Some(ConcreteArraySize::Unsized), _) | Type::String
  )
}

/// How a value of a given type must be copied between stack locations to
/// preserve heap-id ownership (see "First-class runtime-sized arrays" —
/// a plain `Move` of an id word is a borrow of the source's allocation
/// site, which dangles when that site re-executes).
pub enum HeapCopyPlan {
  /// No heap ids anywhere: one bulk `Move`.
  Flat,
  /// The value *is* a single heap id: one `HeapCopy`.
  WholeHeap,
  /// An aggregate with embedded heap ids: release the destination's old
  /// ids, one bulk `Move`, then promote the copied (borrowed) ids to
  /// owned shares — see `HeapFixups` for how enum-embedded ids get
  /// discriminant-dispatched.
  Fixups(HeapFixups),
}

/// The heap-id locations within one value layout, as consumed by one
/// phase (release or promote) of a fixup copy. `static_offsets` are
/// unconditional; each `EnumRegion` contributes ids whose presence and
/// offsets depend on a discriminant word read at runtime, emitted as a
/// compare-and-skip dispatch per heap-bearing variant (heap-free variants
/// fall through with zero instructions).
#[derive(Default)]
pub(crate) struct HeapFixups {
  static_offsets: Vec<u16>,
  enum_regions: Vec<EnumRegion>,
}

impl HeapFixups {
  fn is_empty(&self) -> bool {
    self.static_offsets.is_empty() && self.enum_regions.is_empty()
  }
}

/// An enum embedded in a copied value's layout, with heap ids in at least
/// one variant's payload. `variants` is indexed by discriminant; nesting
/// (enum-in-struct-in-enum, ...) recurses through each variant's own
/// `HeapFixups`. All offsets are relative to the copied value's base, not
/// the region's.
struct EnumRegion {
  discriminant_offset: u16,
  variants: Vec<HeapFixups>,
}

impl HeapCopyPlan {
  pub(crate) fn for_type(t: &Type) -> Self {
    if is_heap_value_type(t) {
      return HeapCopyPlan::WholeHeap;
    }
    let mut fixups = HeapFixups::default();
    collect_heap_fixups(t, 0, &mut fixups);
    if fixups.is_empty() {
      HeapCopyPlan::Flat
    } else {
      HeapCopyPlan::Fixups(fixups)
    }
  }
}

/// Whether a value of this type contains any heap-id words (directly, or
/// embedded in struct fields, captured closure scopes, fixed-array
/// elements, or enum variant payloads). Total on abstract types — a
/// skolem contains no heap values and must not be sized.
pub(crate) fn involves_heap_values(t: &Type) -> bool {
  if is_heap_value_type(t) {
    return true;
  }
  match t {
    Type::Struct(s) => s
      .fields
      .iter()
      .any(|field| involves_heap_values(&field.field_type.unwrap_known())),
    Type::Function(_) => t
      .closure_data_type()
      .is_some_and(|data| involves_heap_values(&data)),
    Type::Array(_, inner) => involves_heap_values(&inner.unwrap_known()),
    Type::Enum(e) => e.variants.iter().any(|variant| {
      variant.inner_type.with_dereferenced(|state| match state {
        TypeState::Known(inner) => involves_heap_values(inner),
        _ => false,
      })
    }),
    _ => false,
  }
}

/// Collects the embedded heap-id locations within a value's flat slot
/// layout — unconditional offsets for struct/scope/fixed-array fields,
/// and discriminant-keyed `EnumRegion`s wherever an enum's payload can
/// hold heap ids (every variant's payload starts right after the
/// discriminant word, per `vm_stack_size`'s enum layout).
fn collect_heap_fixups(t: &Type, base: u16, out: &mut HeapFixups) {
  // Pre-check that also keeps this walk total: types with no heap values
  // contribute no offsets and need no size computation. Sizing must not
  // be attempted unconditionally because abstract types (skolems) can
  // still appear in stale signature views — copy plans are derived from
  // argument/return *expression* types, which are fully resolved, so an
  // abstract type reaching this walk is one with nothing to promote.
  if !involves_heap_values(t) {
    return;
  }
  if is_heap_value_type(t) {
    out.static_offsets.push(base);
    return;
  }
  match t {
    Type::Struct(s) => {
      let mut offset = base;
      for field in s.fields.iter() {
        let field_type = field.field_type.unwrap_known();
        collect_heap_fixups(&field_type, offset, out);
        offset += vm_stack_size(&field_type);
      }
    }
    Type::Function(_) => {
      if let Some(data) = t.closure_data_type() {
        collect_heap_fixups(&data, base, out);
      }
    }
    Type::Array(Some(size), inner) => {
      if let Some(count) = size.as_literal() {
        let inner = inner.unwrap_known();
        let stride = vm_stack_size(&inner);
        for i in 0..count as u16 {
          collect_heap_fixups(&inner, base + i * stride, out);
        }
      }
    }
    Type::Enum(e) => {
      let variants: Vec<HeapFixups> = e
        .variants
        .iter()
        .map(|variant| {
          let mut variant_fixups = HeapFixups::default();
          match variant.inner_type.unwrap_known() {
            Type::Unit => {}
            inner => collect_heap_fixups(&inner, base + 1, &mut variant_fixups),
          }
          variant_fixups
        })
        .collect();
      if variants.iter().any(|fixups| !fixups.is_empty()) {
        out.enum_regions.push(EnumRegion {
          discriminant_offset: base,
          variants,
        });
      }
    }
    _ => {}
  }
}

/// True when an assignment right-hand side is one of the forms with a
/// dedicated whole-global fast path in `try_compile_cpu_builtin`
/// (`zeroed-array`, `into-dynamic-array`).
fn assigns_special_dyn_rhs(rhs: &TypedExp) -> bool {
  if let ExpKind::Application(rhs_f, _) = &rhs.kind
    && let ExpKind::Name(rhs_f_name) = &rhs_f.kind
  {
    matches!(&**rhs_f_name, "zeroed-array" | "into-dynamic-array")
  } else {
    false
  }
}

/// Returns Some((element_count, element_type)) if `t` is a vec2/vec3/vec4 or
/// matNxM, or None otherwise. For matrices the count is N*M flat scalars.
/// Compiles a `match` whose arms compare the scrutinee for equality with
/// each pattern in turn (numbers, booleans, and vectors, whose patterns
/// are vector literals), the last arm being the default.
fn compile_equality_match(
  arms: &[(TypedExp, TypedExp)],
  scrutinee_type: &Type,
  scrutinee_pos: u16,
  result_type_size: u16,
  state: &mut BytecodeCompilationState,
) -> Option<u16> {
  let result_pos = if result_type_size > 0 {
    Some(state.take_stack_slot(result_type_size))
  } else {
    None
  };
  let mut arms = arms.to_vec();
  let last_arm_body = arms.pop().unwrap().1;
  let mut jump_into_block_instruction_positions = vec![];
  for (pattern, _) in arms.iter() {
    let pattern_pos = pattern
      .compile_to_bytecode(CompilePosition::Value, state)
      .unwrap();
    let equality_check_pos =
      state.emit_match_equality(scrutinee_type, scrutinee_pos, pattern_pos);
    jump_into_block_instruction_positions.push(state.instructions.len());
    state.push_instruction(Instruction {
      op: Op::JumpWhen,
      arg_positions: [equality_check_pos, 0, 0],
      return_position: 0,
    });
  }
  if let (Some(last_arm_result_pos), Some(result_pos)) = (
    last_arm_body.compile_to_bytecode(CompilePosition::Value, state),
    result_pos,
  ) {
    state.push_instruction(Instruction {
      op: Op::Move,
      arg_positions: [last_arm_result_pos, result_type_size, 0],
      return_position: result_pos,
    });
  }
  let mut arm_end_instruction_positions = vec![state.instructions.len()];
  state.push_instruction(Instruction {
    op: Op::Jump,
    arg_positions: [0, 0, 0],
    return_position: 0,
  });
  for (i, (_, body)) in arms.into_iter().enumerate() {
    let start_pos = state.instructions.len();
    state.instructions[jump_into_block_instruction_positions[i]]
      .arg_positions[1] = (start_pos >> 16) as u16;
    state.instructions[jump_into_block_instruction_positions[i]]
      .arg_positions[2] = start_pos as u16;
    if let (Some(arm_result_pos), Some(result_pos)) = (
      body.compile_to_bytecode(CompilePosition::Value, state),
      result_pos,
    ) {
      state.push_instruction(Instruction {
        op: Op::Move,
        arg_positions: [arm_result_pos, result_type_size, 0],
        return_position: result_pos,
      });
    }
    arm_end_instruction_positions.push(state.instructions.len());
    state.push_instruction(Instruction {
      op: Op::Jump,
      arg_positions: [0, 0, 0],
      return_position: 0,
    });
  }
  let match_block_end_pos = state.instructions.len();
  for arm_end_pos in arm_end_instruction_positions {
    state.instructions[arm_end_pos].arg_positions[0] =
      (match_block_end_pos >> 16) as u16;
    state.instructions[arm_end_pos].arg_positions[1] =
      match_block_end_pos as u16;
  }
  result_pos
}

fn vec_kind(t: &Type) -> Option<(u16, Type)> {
  if let Type::Struct(s) = t {
    let n = &*s.name;
    if (n == "vec2" || n == "vec3" || n == "vec4") && !s.fields.is_empty() {
      let count = s.fields.len() as u16;
      let elem = s.fields[0].field_type.unwrap_known();
      return Some((count, elem));
    }
    if let Some((cols, rows)) = parse_mat_size(n) {
      let elem = s.fields[0].field_type.unwrap_known();
      return Some((cols as u16 * rows as u16, elem));
    }
  }
  None
}

/// Returns Some((cols, rows, element_type)) for matNxM types.
/// The element count of a fixed-size indexable value: an array's length,
/// a vector's components, or a matrix's columns.
fn fixed_index_length(t: &Type) -> u16 {
  if let Type::Array(Some(size), _) = t {
    return size
      .as_literal()
      .unwrap_or_else(|| panic!("non-literal array size in {t:?}"))
      as u16;
  }
  if let Some((cols, _, _)) = mat_kind(t) {
    return cols;
  }
  vec_kind(t)
    .unwrap_or_else(|| panic!("indexed a value of non-indexable type {t:?}"))
    .0
}
fn mat_kind(t: &Type) -> Option<(u16, u16, Type)> {
  if let Type::Struct(s) = t
    && let Some((cols, rows)) = parse_mat_size(&s.name)
  {
    let elem = s.fields[0].field_type.unwrap_known();
    return Some((cols as u16, rows as u16, elem));
  }
  None
}

/// The opcode for the bitwise operator `base` (`&`, `|`, `^`, `<<`, `>>`)
/// on integers of type `elem`.
fn bitwise_op_for(elem: &Type, base: &str) -> Op {
  match base {
    "&" => Op::BitAnd,
    "|" => Op::BitOr,
    "^" => Op::BitXor,
    "<<" => Op::ShiftLeft,
    ">>" => match elem {
      Type::I32 => Op::ShiftRightI32,
      _ => Op::ShiftRightU32,
    },
    _ => unreachable!("not a bitwise operator: {base}"),
  }
}

fn arithmetic_op_for(elem: &Type, base: &str) -> Op {
  match (base, elem) {
    ("+", Type::F32) => Op::PlusF32,
    ("+", Type::I32) => Op::PlusI32,
    ("+", Type::U32) => Op::PlusU32,
    ("-", Type::F32) => Op::MinusF32,
    ("-", Type::I32) => Op::MinusI32,
    ("-", Type::U32) => Op::MinusU32,
    ("*", Type::F32) => Op::MultiplyF32,
    ("*", Type::I32) => Op::MultiplyI32,
    ("*", Type::U32) => Op::MultiplyU32,
    ("/", Type::F32) => Op::DivideF32,
    ("/", Type::I32) => Op::DivideI32,
    ("/", Type::U32) => Op::DivideU32,
    ("%", Type::F32) => Op::RemainderF32,
    ("%", Type::I32) => Op::RemainderI32,
    ("%", Type::U32) => Op::RemainderU32,
    _ => unreachable!("no scalar op for {base} on {elem:?}"),
  }
}

fn compare_op_for(elem: &Type, base: &str) -> Op {
  match (base, elem) {
    ("==", Type::F32) => Op::IsEqualF32,
    ("==", Type::I32) | ("==", Type::U32) => Op::IsEqualU32,
    ("==", Type::Bool) => Op::IsEqualBool,
    ("!=", Type::F32) => Op::IsNotEqualF32,
    ("!=", Type::I32) | ("!=", Type::U32) => Op::IsNotEqualU32,
    ("!=", Type::Bool) => Op::IsNotEqualBool,
    (">", Type::F32) => Op::GreaterThanF32,
    (">", Type::I32) => Op::GreaterThanI32,
    (">", Type::U32) => Op::GreaterThanU32,
    (">=", Type::F32) => Op::GreaterEqualF32,
    (">=", Type::I32) => Op::GreaterEqualI32,
    (">=", Type::U32) => Op::GreaterEqualU32,
    ("<", Type::F32) => Op::LessThanF32,
    ("<", Type::I32) => Op::LessThanI32,
    ("<", Type::U32) => Op::LessThanU32,
    ("<=", Type::F32) => Op::LessEqualF32,
    ("<=", Type::I32) => Op::LessEqualI32,
    ("<=", Type::U32) => Op::LessEqualU32,
    _ => unreachable!("no scalar compare op for {base} on {elem:?}"),
  }
}

fn min_op_for(elem: &Type) -> Op {
  match elem {
    Type::F32 => Op::MinF32,
    Type::I32 => Op::MinI32,
    Type::U32 => Op::MinU32,
    _ => unreachable!(),
  }
}
fn max_op_for(elem: &Type) -> Op {
  match elem {
    Type::F32 => Op::MaxF32,
    Type::I32 => Op::MaxI32,
    Type::U32 => Op::MaxU32,
    _ => unreachable!(),
  }
}
fn clamp_op_for(elem: &Type) -> Op {
  match elem {
    Type::F32 => Op::ClampF32,
    Type::I32 => Op::ClampI32,
    Type::U32 => Op::ClampU32,
    _ => unreachable!(),
  }
}
fn abs_op_for(elem: &Type) -> Op {
  match elem {
    Type::F32 => Op::AbsF32,
    Type::I32 => Op::AbsI32,
    Type::U32 => Op::Move, // u32 abs is identity; caller should special-case
    _ => unreachable!(),
  }
}
fn sign_op_for(elem: &Type) -> Op {
  match elem {
    Type::F32 => Op::SignF32,
    Type::I32 => Op::SignI32,
    _ => unreachable!(),
  }
}

/// Returns the conversion op needed to convert from src to dest element type.
/// Returns Op::Move when src == dest (just a copy).
fn conversion_op(src: &Type, dest: &Type) -> Op {
  match (src, dest) {
    (a, b) if a == b => Op::Move,
    (Type::F32, Type::U32) => Op::F32ToU32,
    (Type::F32, Type::I32) => Op::F32ToI32,
    (Type::F32, Type::Bool) => Op::F32ToBool,
    (Type::I32, Type::F32) => Op::I32ToF32,
    (Type::I32, Type::U32) => Op::I32ToU32,
    (Type::I32, Type::Bool) => Op::I32ToBool,
    (Type::U32, Type::F32) => Op::U32ToF32,
    (Type::U32, Type::I32) => Op::U32ToI32,
    (Type::U32, Type::Bool) => Op::U32ToBool,
    (Type::Bool, Type::F32) => Op::BoolToF32,
    (Type::Bool, Type::I32) => Op::BoolToI32,
    (Type::Bool, Type::U32) => Op::BoolToU32,
    _ => unreachable!("no conversion from {src:?} to {dest:?}"),
  }
}

/// Given a match-arm pattern for an enum scrutinee, return the variant index
/// that the pattern matches against. Patterns can be:
///   - `Name(variant_name)` — unit variant by name.
///   - `Application(constructor_fn, [bind_name])` — data variant.
///
/// Unit-variant pattern names arrive monomorphized for generic enums (e.g.
/// `None_Option_f32`) while `enum_type.variants` holds base names — resolve
/// through `monomorphized_to_base_names` before comparing.
fn enum_pattern_variant_index(
  pattern: &TypedExp,
  enum_type: &Enum,
  monomorphized_to_base_names: &HashMap<Arc<str>, Arc<str>>,
) -> u32 {
  let variant_name: Arc<str> = match &pattern.kind {
    ExpKind::Name(name) => monomorphized_to_base_names
      .get(name)
      .unwrap_or(name)
      .clone(),
    ExpKind::Application(f_box, _) => {
      if let TypeState::Known(Type::Function(f)) = &*f_box.data
        && let Some(abstract_ancestor) = &f.abstract_ancestor
      {
        let abstract_signature = abstract_ancestor.read().unwrap();
        if let FunctionImplementationKind::EnumConstructor(variant_name) =
          &abstract_signature.implementation
        {
          variant_name.clone()
        } else {
          panic!(
            "enum match arm Application pattern's function isn't an \
             EnumConstructor"
          )
        }
      } else {
        panic!("enum match arm Application pattern lacks Function type info")
      }
    }
    _ => panic!("unexpected enum match arm pattern kind: {:?}", pattern.kind),
  };
  enum_type
    .variants
    .iter()
    .position(|v| v.name == variant_name)
    .unwrap_or_else(|| {
      panic!(
        "no variant named {variant_name:?} in enum {:?}",
        enum_type.name
      )
    }) as u32
}

// =============================================================================
// TypedExp::compile_to_bytecode — the recursive tree walker that emits the
// bytecode for an entire program.
// =============================================================================

impl TypedExp {
  /// Compiles this index expression; a negative `i32` index traps.
  fn compile_index_to_bytecode(
    &self,
    state: &mut BytecodeCompilationState,
  ) -> u16 {
    let slot = self
      .compile_to_bytecode(CompilePosition::Value, state)
      .unwrap();
    if self.data.with_known(|t| *t == Type::I32)
      && self.literal_index().is_none()
    {
      state.push_instruction(Instruction {
        op: Op::CheckNonNegativeIndex,
        arg_positions: [slot, 0, 0],
        return_position: 0,
      });
    }
    slot
  }
  /// Traps unless this index, compiled to `slot`, is below `length`. A
  /// literal index already known to be in range needs no check.
  fn emit_index_bounds_check(
    &self,
    slot: u16,
    length: u16,
    state: &mut BytecodeCompilationState,
  ) {
    if self.literal_index().is_some_and(|i| i < length as i64) {
      return;
    }
    state.push_instruction(Instruction {
      op: Op::CheckIndex,
      arg_positions: [slot, length, 0],
      return_position: 0,
    });
  }
  /// The value of a non-negative integer literal index.
  fn literal_index(&self) -> Option<i64> {
    match self.kind {
      ExpKind::NumberLiteral(Number::Int(i)) if i >= 0 => Some(i),
      _ => None,
    }
  }
  /// `&&` and `||`: the second operand is compiled behind a jump, so it runs
  /// only when the first operand doesn't decide the result.
  fn try_compile_short_circuit(
    &self,
    f_name: &str,
    args: &[TypedExp],
    state: &mut BytecodeCompilationState,
  ) -> Option<Option<u16>> {
    let deciding_value = short_circuit_deciding_value(f_name)?;
    let result = state.take_stack_slot(1);
    let first = args[0]
      .compile_to_bytecode(CompilePosition::Value, state)
      .unwrap();
    state.push_instruction(Instruction {
      op: Op::Move,
      arg_positions: [first, 1, 0],
      return_position: result,
    });
    let skip_jump = state.instructions.len();
    state.push_instruction(Instruction {
      op: if deciding_value {
        Op::JumpWhen
      } else {
        Op::JumpWhenNot
      },
      arg_positions: [result, 0, 0],
      return_position: 0,
    });
    let second = args[1]
      .compile_to_bytecode(CompilePosition::Value, state)
      .unwrap();
    state.push_instruction(Instruction {
      op: Op::Move,
      arg_positions: [second, 1, 0],
      return_position: result,
    });
    let after = state.instructions.len() as u32;
    state.instructions[skip_jump].arg_positions[1] = (after >> 16) as u16;
    state.instructions[skip_jump].arg_positions[2] = after as u16;
    Some(Some(result))
  }
  /// CPU-runtime-mode lowering for builtins the pure VM can't express: GPU
  /// orchestration, printing, windowing, and dynamic-array access. Returns
  /// `None` when `f_name` isn't such a builtin, letting the generic path
  /// handle it. Must run before generic argument compilation, since several
  /// of these take arguments (function references, dynamic globals, string
  /// literals) that can't be compiled as ordinary values.
  /// Special-cased builtins available in BOTH compilation modes (unlike
  /// `try_compile_cpu_builtin`, which only the CPU runtime consults):
  /// dynamic-array length reads and element stores are legitimate audio
  /// code too (sample lookups, delay lines), and compile to the direct
  /// `Dyn*` opcodes rather than host ops. Returns `None` when the
  /// application isn't one of these shapes, letting the CPU interception
  /// and the generic path proceed.
  /// An atomic op on an atomic shared between threads (or an element of an
  /// array of them): one atomic operation on the shared word, so it can't
  /// lose another thread's concurrent update.
  fn try_compile_shared_atomic_op(
    &self,
    f_name: &str,
    args: &[TypedExp],
    state: &mut BytecodeCompilationState,
  ) -> Option<Option<u16>> {
    let operand_is_i32 = || args[1].data.unwrap_known() == Type::I32;
    let atomic_op = AtomicOp::of_builtin(f_name, operand_is_i32)?;
    let (name, index) = match &args.first()?.kind {
      ExpKind::Name(name) => (name, None),
      ExpKind::Access(Accessor::ArrayIndex(index), inner) => {
        let ExpKind::Name(name) = &inner.kind else {
          return None;
        };
        (name, Some((&**index, &**inner)))
      }
      ExpKind::Application(inner, indices) if indices.len() == 1 => {
        let ExpKind::Name(name) = &inner.kind else {
          return None;
        };
        (name, Some((&indices[0], &**inner)))
      }
      _ => return None,
    };
    if !state.shared_atomics.contains(name) {
      return None;
    }
    let shared_index = state.shared_var_indices[name];
    let offset = match index {
      Some((index, array)) => {
        let slot = index.compile_index_to_bytecode(state);
        index.emit_index_bounds_check(
          slot,
          fixed_index_length(&array.data.unwrap_known()),
          state,
        );
        slot
      }
      None => state.emit_u32_constant(0),
    };
    let operand = args.get(1).map(|operand| {
      operand
        .compile_to_bytecode(CompilePosition::Value, state)
        .unwrap()
    });
    let dest = (atomic_op != AtomicOp::Store).then(|| state.take_stack_slot(1));
    let op = Op::shared_atomic(atomic_op);
    state.push_instruction(Instruction {
      op,
      arg_positions: [shared_index, offset, operand.unwrap_or(offset)],
      return_position: dest.unwrap_or(0),
    });
    Some(dest)
  }
  /// `=` into an element of a runtime-sized array or into a whole
  /// dynamic-memory (global) array.
  /// Whether compiling this in value position leaves a fresh temp holding a
  /// heap id with its own share of a cell: an element of a runtime-sized
  /// array that's itself a heap value (`DynLoad`/`HeapLoad` mint one). A
  /// consumer that only reads through the id releases it right after, so
  /// the share doesn't last until the site next runs, which would make the
  /// next write to that element copy it.
  fn mints_element_share(&self) -> bool {
    matches!(&self.kind, ExpKind::Access(Accessor::ArrayIndex(_), container)
    if container.data.with_known(|t| {
      matches!(t, Type::Array(Some(ConcreteArraySize::Unsized), _))
    }))
      && self.data.with_known(is_heap_value_type)
  }
  /// Whether an assignment to this target, with the assignment's `others`
  /// arguments, may take the target's elements out of their containers
  /// while it runs (see `BytecodeCompilationState::take_elements`). A taken
  /// element leaves an empty one in its place until it's put back, so
  /// nothing evaluated meanwhile may reach the target's root: the target is
  /// a name with only field accesses and indexing on it, the name is a
  /// global or an owned local (a reference parameter could alias a global a
  /// callee reads), and neither the target's index expressions nor `others`
  /// read or write it.
  fn takes_target_elements(
    &self,
    others: &[TypedExp],
    state: &mut BytecodeCompilationState,
  ) -> bool {
    let mut indices = vec![];
    let mut place = self;
    let root = loop {
      match &place.kind {
        ExpKind::Access(Accessor::ArrayIndex(index), inner) => {
          indices.push(&**index);
          place = inner;
        }
        ExpKind::Access(Accessor::Field(_), inner) => place = inner,
        ExpKind::Name(name) => break name.clone(),
        _ => return false,
      }
    };
    if !(place.data.is_globally_bound
      || place.data.ownership == Ownership::Owned)
    {
      return false;
    }
    indices.into_iter().chain(others).all(|exp| {
      !exp
        .effects_with(&mut state.effects_memo)
        .0
        .iter()
        .any(|effect| match effect {
          Effect::ReadsVar(name)
          | Effect::ReadsArrayLength(name)
          | Effect::ModifiesLocalVar(name)
          | Effect::ModifiesGlobalVar(name) => *name == root,
          _ => false,
        })
    })
  }
  fn try_compile_dyn_array_store(
    args: &[TypedExp],
    state: &mut BytecodeCompilationState,
  ) -> Option<Option<u16>> {
    // element store into a dynamic-memory (global) array
    if let ExpKind::Access(Accessor::ArrayIndex(index_exp), inner) =
      &args[0].kind
      && let ExpKind::Name(name) = &inner.kind
      && let Some((memory, stride)) =
        state.dynamic_array_memory.get(name).copied()
      && let Type::Array(_, element_type) = inner.data.unwrap_known()
    {
      let index_slot = index_exp.compile_index_to_bytecode(state);
      let src_slot = args[1]
        .compile_to_bytecode(CompilePosition::Value, state)
        .unwrap();
      // A partial write: the rest of the array must be current first.
      state.emit_read_check(name);
      if let Some(fixups) = BytecodeCompilationState::embedding_element_fixups(
        &element_type.unwrap_known(),
      ) {
        state.emit_embedding_element_store(
          EmbeddingContainer::Region(memory),
          index_slot,
          src_slot,
          stride,
          &fixups,
        );
      } else {
        state.push_instruction(Instruction {
          op: Op::DynStore,
          arg_positions: [memory, index_slot, src_slot],
          return_position: stride,
        });
      }
      Some(None)
    } else if let ExpKind::Access(Accessor::ArrayIndex(index_exp), inner) =
      &args[0].kind
      && let Type::Array(_, element_type) = inner.data.unwrap_known()
      && matches!(
        inner.data.unwrap_known(),
        Type::Array(Some(ConcreteArraySize::Unsized), _)
      )
    {
      // element store into a runtime-sized array *value* (a local, a
      // field, or a nested element), through its heap id with
      // copy-on-write. The inner expression compiles in REF position:
      // when it's itself an element lookup (`(= ((g i) j) v)`), the
      // loaded id is a COW share whose mutation must be written back
      // to the parent container — value position would mutate a
      // discarded clone and silently drop the store.
      state.array_mut_ref_store_instructions.push(vec![]);
      state.take_elements = args[0].takes_target_elements(&args[1..], state);
      let heap_id_slot = inner
        .compile_to_bytecode(CompilePosition::MutRef, state)
        .unwrap();
      state.take_elements = false;
      let index_slot = index_exp.compile_index_to_bytecode(state);
      let src_slot = args[1]
        .compile_to_bytecode(CompilePosition::Value, state)
        .unwrap();
      let element_type = element_type.unwrap_known();
      let stride = vm_stack_size(&element_type);
      if let Some(fixups) =
        BytecodeCompilationState::embedding_element_fixups(&element_type)
      {
        state.emit_embedding_element_store(
          EmbeddingContainer::Cell(heap_id_slot),
          index_slot,
          src_slot,
          stride,
          &fixups,
        );
      } else {
        state.push_instruction(Instruction {
          op: Op::HeapStore,
          arg_positions: [heap_id_slot, index_slot, src_slot],
          return_position: stride,
        });
      }
      state.flush_pending_write_backs();
      Some(None)
    } else if let ExpKind::Name(name) = &args[0].kind
      && let Some((memory, _)) = state.dynamic_array_memory.get(name).copied()
      && let Type::Array(Some(ConcreteArraySize::Unsized), element_type) =
        args[0].data.unwrap_known()
      && !(state.cpu_mode
        && assigns_special_dyn_rhs(&args[1])
        && !involves_heap_values(&element_type.unwrap_known()))
    {
      // whole-array assignment of a general runtime-sized value to a
      // dynamic global: compile the value to a heap cell and copy its
      // payload into the global's region. (In cpu mode the direct
      // `zeroed-array`/`into-dynamic-array`/`load-wav` right-hand
      // sides keep their dedicated host/region fast paths in
      // `try_compile_cpu_builtin` — but only for flat element types;
      // heap-backed elements need `Cells` storage, which the generic
      // value-then-`RegionFromHeap` path produces.)
      if !state.cpu_mode
        && let ExpKind::Application(rhs_f, _) = &args[1].kind
        && let ExpKind::Name(rhs_f_name) = &rhs_f.kind
        && &**rhs_f_name == "load-wav"
      {
        panic!("load-wav is only available in the CPU runtime");
      }
      let src_slot = args[1]
        .compile_to_bytecode(CompilePosition::Value, state)
        .unwrap();
      state.emit_region_assignment(
        memory,
        src_slot,
        &element_type.unwrap_known(),
      );
      Some(None)
    } else {
      None
    }
  }
  fn try_compile_dyn_array_builtin(
    &self,
    f_name: &str,
    args: &[TypedExp],
    state: &mut BytecodeCompilationState,
  ) -> Option<Option<u16>> {
    match f_name {
      "array-length" => {
        if let ExpKind::Name(name) = &args[0].kind
          && let Some((memory, stride)) =
            state.dynamic_array_memory.get(name).copied()
        {
          let dest = state.take_stack_slot(1);
          state.push_instruction(Instruction {
            op: Op::DynLen,
            arg_positions: [memory, stride, 0],
            return_position: dest,
          });
          Some(Some(dest))
        } else if let Type::Array(Some(size), _) = args[0].data.unwrap_known()
          && let Some(n) = size.as_literal()
        {
          Some(Some(state.emit_u32_constant(n)))
        } else if matches!(
          args[0].data.unwrap_known(),
          Type::Array(Some(ConcreteArraySize::Unsized), _)
        ) {
          // runtime-sized array *value*: length via its heap id. A
          // dispatch never changes an array's length, so a deferred
          // location's length is current already.
          state.lazy.skip_place_check = matches!(
            args[0].kind,
            ExpKind::Name(_) | ExpKind::Access(Accessor::Field(_), _)
          );
          let heap_id_slot = args[0]
            .compile_to_bytecode(CompilePosition::Value, state)
            .unwrap();
          state.lazy.skip_place_check = false;
          let dest = state.take_stack_slot(1);
          state.push_instruction(Instruction {
            op: Op::HeapLen,
            arg_positions: [heap_id_slot, 0, 0],
            return_position: dest,
          });
          if args[0].mints_element_share() {
            state.push_instruction(Instruction {
              op: Op::HeapRelease,
              arg_positions: [0, 0, 0],
              return_position: heap_id_slot,
            });
          }
          Some(Some(dest))
        } else {
          panic!("array-length of unsupported array kind in VM runtime")
        }
      }
      "=" => match &args[0].source_trace.primary_position {
        // An out-of-range index in the stored element is reported at the
        // element, as the tree-walker reports it.
        Some(target)
          if matches!(
            args[0].kind,
            ExpKind::Access(Accessor::ArrayIndex(_), _)
          ) =>
        {
          state.compiling_from(target, |state| {
            Self::try_compile_dyn_array_store(args, state)
          })
        }
        _ => Self::try_compile_dyn_array_store(args, state),
      },
      _ => None,
    }
  }

  fn try_compile_cpu_builtin(
    &self,
    f_name: &str,
    args: &[TypedExp],
    state: &mut BytecodeCompilationState,
  ) -> Option<Option<u16>> {
    match f_name {
      "load-wav" => {
        // The path is compiled as an ordinary runtime `String` value (a
        // heap id), so a literal, a threaded-through `String` param, or
        // any computed string all work — the host op decodes it.
        let path_slot = args[0]
          .compile_to_bytecode(CompilePosition::Value, state)
          .expect("load-wav path produced no value");
        let dest = state.take_stack_slot(1);
        state.emit_host_op(HostOp::LoadWav { path_slot, dest });
        Some(Some(dest))
      }
      "load-text" => {
        let path_slot = args[0]
          .compile_to_bytecode(CompilePosition::Value, state)
          .expect("load-text path produced no value");
        let dest = state.take_stack_slot(1);
        state.emit_host_op(HostOp::LoadText { path_slot, dest });
        Some(Some(dest))
      }
      "load-words" => {
        let path_slot = args[0]
          .compile_to_bytecode(CompilePosition::Value, state)
          .expect("load-words path produced no value");
        let dest = state.take_stack_slot(1);
        state.emit_host_op(HostOp::LoadWords { path_slot, dest });
        Some(Some(dest))
      }
      "file-size" => {
        let path_slot = args[0]
          .compile_to_bytecode(CompilePosition::Value, state)
          .expect("file-size path produced no value");
        let dest = state.take_stack_slot(1);
        state.emit_host_op(HostOp::FileSize { path_slot, dest });
        Some(Some(dest))
      }
      "save-words" => {
        let words_slot = args[0]
          .compile_to_bytecode(CompilePosition::Value, state)
          .expect("save-words words produced no value");
        let path_slot = args[1]
          .compile_to_bytecode(CompilePosition::Value, state)
          .expect("save-words path produced no value");
        state.emit_host_op(HostOp::SaveWords {
          words_slot,
          path_slot,
        });
        Some(None)
      }
      "file-exists?" => {
        let path_slot = args[0]
          .compile_to_bytecode(CompilePosition::Value, state)
          .expect("file-exists? path produced no value");
        let dest = state.take_stack_slot(1);
        state.emit_host_op(HostOp::FileExists { path_slot, dest });
        Some(Some(dest))
      }
      "save-text" => {
        let text_slot = args[0]
          .compile_to_bytecode(CompilePosition::Value, state)
          .expect("save-text text produced no value");
        let path_slot = args[1]
          .compile_to_bytecode(CompilePosition::Value, state)
          .expect("save-text path produced no value");
        state.emit_host_op(HostOp::SaveText {
          text_slot,
          path_slot,
        });
        Some(None)
      }
      "start-listening" => {
        state.emit_host_op(HostOp::StartListening { device_slot: None });
        Some(None)
      }
      "start-listening-from" => {
        // The device name is a runtime `String` (a heap id), like
        // `load-wav`'s path — the host op decodes it.
        let device_slot = args[0]
          .compile_to_bytecode(CompilePosition::Value, state)
          .expect("start-listening-from device name produced no value");
        state.emit_host_op(HostOp::StartListening {
          device_slot: Some(device_slot),
        });
        Some(None)
      }
      "set-audio-batch-size" => {
        let frames_slot = args[0]
          .compile_to_bytecode(CompilePosition::Value, state)
          .expect("set-audio-batch-size frame count produced no value");
        state.emit_host_op(HostOp::SetAudioBatchSize { frames_slot });
        Some(None)
      }
      "set-sample-rate" => {
        let rate_slot = args[0]
          .compile_to_bytecode(CompilePosition::Value, state)
          .expect("set-sample-rate rate produced no value");
        state.emit_host_op(HostOp::SetSampleRate { rate_slot });
        Some(None)
      }
      "system-entropy" => {
        let dest = state.take_stack_slot(1);
        state.emit_host_op(HostOp::SystemEntropy { dest });
        Some(Some(dest))
      }
      "listenable-sources" => {
        let dest = state.take_stack_slot(1);
        state.emit_host_op(HostOp::ListenableSources { dest });
        Some(Some(dest))
      }
      "send-midi-sysex" => {
        let data_slot = args[0]
          .compile_to_bytecode(CompilePosition::Value, state)
          .expect("send-midi-sysex data produced no value");
        state.emit_host_op(HostOp::SendMidiSysex { data_slot });
        Some(None)
      }
      "select-midi-output" => {
        let name_slot = args[0]
          .compile_to_bytecode(CompilePosition::Value, state)
          .expect("select-midi-output port name produced no value");
        state.emit_host_op(HostOp::SelectMidiOutput { name_slot });
        Some(None)
      }
      "midi-output-ports" => {
        let dest = state.take_stack_slot(1);
        state.emit_host_op(HostOp::MidiOutputPorts { dest });
        Some(Some(dest))
      }
      "load-wav-raw" => {
        let path_slot = args[0]
          .compile_to_bytecode(CompilePosition::Value, state)
          .expect("load-wav-raw path produced no value");
        let dest = state.take_stack_slot(1);
        state.emit_host_op(HostOp::LoadWavRaw { path_slot, dest });
        Some(Some(dest))
      }
      "get-wav-sample-rate" => {
        let path_slot = args[0]
          .compile_to_bytecode(CompilePosition::Value, state)
          .expect("get-wav-sample-rate path produced no value");
        let dest = state.take_stack_slot(1);
        state.emit_host_op(HostOp::GetWavSampleRate { path_slot, dest });
        Some(Some(dest))
      }
      "save-wav" => {
        let path_slot = args[0]
          .compile_to_bytecode(CompilePosition::Value, state)
          .expect("save-wav path produced no value");
        let samples_slot = args[1]
          .compile_to_bytecode(CompilePosition::Value, state)
          .expect("save-wav samples produced no value");
        let rate_slot = args[2]
          .compile_to_bytecode(CompilePosition::Value, state)
          .expect("save-wav sample rate produced no value");
        state.emit_host_op(HostOp::SaveWav {
          path_slot,
          samples_slot,
          rate_slot,
        });
        Some(None)
      }
      // Video decoding + scrubbing. `Video` is a flat 3-slot struct
      // (`_source`, `_frame`, `_length`); `load-video` fills those slots
      // via a host op, while the scrubbing/query ops are pure slot
      // arithmetic — no host op, no clamp (clamping happens at decode).
      "load-video" => {
        let path_slot = args[0]
          .compile_to_bytecode(CompilePosition::Value, state)
          .expect("load-video path produced no value");
        let dest = state.take_stack_slot(3);
        state.emit_host_op(HostOp::LoadVideo { path_slot, dest });
        Some(Some(dest))
      }
      "progress-video-frame" => {
        let base = args[0]
          .compile_to_bytecode(CompilePosition::MutRef, state)
          .expect("progress-video-frame argument produced no place");
        let one = state.emit_u32_constant(1);
        state.push_instruction(Instruction {
          op: Op::PlusU32,
          arg_positions: [base + 1, one, 0],
          return_position: base + 1,
        });
        Some(None)
      }
      "jump-to-video-frame" => {
        let base = args[0]
          .compile_to_bytecode(CompilePosition::MutRef, state)
          .expect("jump-to-video-frame argument produced no place");
        let target = args[1]
          .compile_to_bytecode(CompilePosition::Value, state)
          .expect("jump-to-video-frame target produced no value");
        state.push_instruction(Instruction {
          op: Op::Move,
          arg_positions: [target, 1, 0],
          return_position: base + 1,
        });
        Some(None)
      }
      "get-current-frame-index" => {
        let base = args[0]
          .compile_to_bytecode(CompilePosition::Value, state)
          .expect("get-current-frame-index argument produced no value");
        Some(Some(base + 1))
      }
      "get-video-length" => {
        let base = args[0]
          .compile_to_bytecode(CompilePosition::Value, state)
          .expect("get-video-length argument produced no value");
        Some(Some(base + 2))
      }
      "print" => {
        let arg = &args[0];
        if let ExpKind::StringLiteral(text) = &arg.kind {
          let string = state.host_string_index(&text.to_string());
          state.emit_host_op(HostOp::PrintString { string });
        } else if let ExpKind::Name(name) = &arg.kind
          && let Some(binding) = state.dynamic_globals.get(name).copied()
        {
          // Printed straight from its binding, so the read check the
          // `Name` arm would emit goes here.
          state.emit_read_check(name);
          state.emit_host_op(HostOp::PrintBinding { binding });
        } else if let Type::Array(Some(ConcreteArraySize::Unsized), _) =
          arg.data.unwrap_known()
          && let ExpKind::Application(inner_f, inner_args) = &arg.kind
          && let ExpKind::Name(inner_name) = &inner_f.kind
          && &**inner_name == "zeroed-array"
        {
          // Print a runtime-sized zeroed array without materializing it.
          let len_slot = inner_args[0]
            .compile_to_bytecode(CompilePosition::Value, state)
            .unwrap();
          let ty = state.host_type_index(&arg.data.unwrap_known());
          state.emit_host_op(HostOp::PrintZeroed { len_slot, ty });
        } else {
          let slot = arg
            .compile_to_bytecode(CompilePosition::Value, state)
            .unwrap();
          let ty = state.host_type_index(&arg.data.unwrap_known());
          state.emit_host_op(HostOp::Print { slot, ty });
        }
        Some(None)
      }
      "resolve-path" => {
        let directory_slot = args[0]
          .compile_to_bytecode(CompilePosition::Value, state)
          .unwrap();
        let path_slot = args[1]
          .compile_to_bytecode(CompilePosition::Value, state)
          .unwrap();
        let dest = state.take_stack_slot(1);
        state.emit_host_op(HostOp::ResolvePath {
          directory_slot,
          path_slot,
          dest,
        });
        Some(Some(dest))
      }
      "parse" | "try-parse" => {
        let text_slot = args[0]
          .compile_to_bytecode(CompilePosition::Value, state)
          .unwrap();
        let t = self.data.unwrap_known();
        let ty = state.host_type_index(&t);
        let dest = state.take_stack_slot(vm_stack_size(&t));
        state.emit_host_op(HostOp::Parse {
          text_slot,
          ty,
          dest,
          optional: f_name == "try-parse",
        });
        Some(Some(dest))
      }
      "string" => {
        let arg = &args[0];
        let slot = arg
          .compile_to_bytecode(CompilePosition::Value, state)
          .unwrap();
        let ty = state.host_type_index(&arg.data.unwrap_known());
        let dest = state.take_stack_slot(1);
        state.emit_host_op(HostOp::Stringify { slot, ty, dest });
        Some(Some(dest))
      }
      "dispatch-compute-shader" => {
        let (entry_name, reads, writes) = state.resolve_dispatched_fn(&args[0]);
        let entry = state.host_string_index(&entry_name);
        let sets = state.host_dispatches.len() as u16;
        state.host_dispatches.push(HostDispatch {
          reads,
          writes: writes.clone(),
        });
        let workgroup_slot = args[1]
          .compile_to_bytecode(CompilePosition::Value, state)
          .unwrap();
        state.emit_dispatch(
          HostOp::DispatchCompute {
            entry,
            sets,
            workgroup_slot,
          },
          &writes,
        );
        Some(None)
      }
      "dispatch-render-shaders" | "dispatch-indexed-render-shaders" => {
        let (vert_name, mut reads, mut writes) =
          state.resolve_dispatched_fn(&args[0]);
        let (frag_name, frag_reads, frag_writes) =
          state.resolve_dispatched_fn(&args[1]);
        for r in frag_reads {
          if !reads.contains(&r) {
            reads.push(r);
          }
        }
        for w in frag_writes {
          if !writes.contains(&w) {
            writes.push(w);
          }
        }
        let draw = DrawArgs::of(f_name, args).unwrap();
        // A data array is never read on the CPU (so it needs no readback):
        // the draw reads its binding, uploaded first when the CPU wrote it,
        // and its length is a count.
        let mut binding = |arg: &TypedExp, state: &BytecodeCompilationState| {
          let ExpKind::Name(name) = &arg.kind else {
            panic!("a draw data array that isn't a global's name")
          };
          let binding = *state
            .binding_indices
            .get(name)
            .expect("a draw data array without a host binding");
          if !reads.contains(&binding) {
            reads.push(binding);
          }
          binding
        };
        let count = |arg: &TypedExp, state: &mut BytecodeCompilationState| {
          if is_draw_array(arg) {
            self
              .try_compile_dyn_array_builtin(
                "array-length",
                slice::from_ref(arg),
                state,
              )
              .flatten()
              .expect("a draw data array's length")
          } else {
            arg
              .compile_to_bytecode(CompilePosition::Value, state)
              .unwrap()
          }
        };
        let counted = draw
          .indices
          .or(draw.vertices)
          .expect("a draw without a vertex or index count");
        let count_slot = count(counted, state);
        let instance_count_slot = match draw.instances {
          Some(arg) => count(arg, state),
          None => state.emit_u32_constant(1),
        };
        let indices = draw.indices.map(|arg| binding(arg, state));
        let mut data =
          |arg: Option<&TypedExp>, state: &BytecodeCompilationState| {
            arg
              .filter(|arg| is_draw_array(arg))
              .map(|arg| binding(arg, state))
          };
        let vertex_data = data(draw.vertices, state);
        let instance_data = data(draw.instances, state);
        let vert = state.host_string_index(&vert_name);
        let frag = state.host_string_index(&frag_name);
        let sets = state.host_dispatches.len() as u16;
        state.host_dispatches.push(HostDispatch {
          reads,
          writes: writes.clone(),
        });
        state.emit_dispatch(
          HostOp::DispatchRender {
            vert,
            frag,
            sets,
            count_slot,
            instance_count_slot,
            indices,
            vertex_data,
            instance_data,
          },
          &writes,
        );
        Some(None)
      }
      "spawn-window" => {
        let Type::Function(signature) = args[0].data.unwrap_known() else {
          panic!("spawn-window argument had a non-function type")
        };
        let frame_name = signature
          .abstract_ancestor
          .as_ref()
          .expect("spawn-window callback had no abstract ancestor")
          .read()
          .unwrap()
          .name
          .clone();
        let stashed_frame_fn = state
          .ref_arg_functions
          .iter()
          .find_map(|(name, f)| (*name == frame_name).then(|| f.clone()));
        if let Some(stashed_frame_fn) = stashed_frame_fn {
          // Scoped frame fn: it's a ref-arg function (the scope param is a
          // mutable reference), so it hasn't been compiled standalone.
          // Materialize the scope here, then defer compiling the per-usage
          // specialization — scope param bound directly to these slots —
          // until the current function closes; the HostOp's frame_fn index
          // is patched then. VM slots persist, so mutations to captured
          // state persist across frames exactly like the tree-walker's
          // Function::Scoped semantics.
          let scope_slot = if let ExpKind::Application(_, captured) =
            &args[0].kind
          {
            let scope_type = {
              let f = stashed_frame_fn.read().unwrap();
              let Type::Function(signature) = f.expression.data.unwrap_known()
              else {
                panic!()
              };
              signature.args.last().unwrap().0.var_type.unwrap_known()
            };
            let scope_size = vm_stack_size(&scope_type);
            let scope_slot = state.take_stack_slot(scope_size);
            state.register_variable_locations(
              VariableStorage::FrameScope(&frame_name),
              scope_slot,
              &scope_type,
            );
            let mut offset = 0u16;
            for captured_value in captured {
              let value_pos = captured_value
                .compile_to_bytecode(CompilePosition::Value, state)
                .unwrap();
              let value_size =
                vm_stack_size(&captured_value.data.unwrap_known());
              if value_size > 0 {
                state.push_instruction(Instruction {
                  op: Op::Move,
                  arg_positions: [value_pos, value_size, 0],
                  return_position: scope_slot + offset,
                });
              }
              offset += value_size;
            }
            scope_slot
          } else {
            // Closure referenced by name: its value slots are its scope.
            args[0]
              .compile_to_bytecode(CompilePosition::MutRef, state)
              .unwrap()
          };
          let host_op_index = state.host_ops.len();
          state.emit_host_op(HostOp::SpawnWindow { frame_fn: 0 });
          state.pending_frame_fn_usages.push(PendingFrameFnUsage {
            name: frame_name,
            host_op_index,
            scope_slot,
          });
          return Some(None);
        }
        let frame_fn = state
          .finished_functions
          .iter()
          .position(|f| f.name == frame_name)
          .unwrap_or_else(|| {
            panic!("spawn-window frame fn {frame_name} not compiled")
          }) as u16;
        state.emit_host_op(HostOp::SpawnWindow { frame_fn });
        Some(None)
      }
      "close-window" => {
        state.emit_host_op(HostOp::CloseWindow);
        Some(None)
      }
      "capture-mouse" | "release-mouse" => {
        state.emit_host_op(HostOp::SetMouseCapture {
          captured: f_name == "capture-mouse",
        });
        Some(None)
      }
      "start-audio" => {
        let Type::Function(signature) = args[0].data.unwrap_known() else {
          panic!("start-audio argument had a non-function type")
        };
        let (original_name, scope_struct) = {
          let ancestor = signature
            .abstract_ancestor
            .as_ref()
            .expect("start-audio argument had no abstract ancestor")
            .read()
            .unwrap();
          (ancestor.name.clone(), ancestor.captured_scope.clone())
        };
        // A scoped closure runs on the audio thread as its audio clone
        // (see `extract_audio_closure_scopes`); seed the lifted capture
        // globals from the closure value before the host op's bootstrap
        // publish (or, on later calls, the ordinary frame-end publish)
        // ships them to the audio replica. Seeds run on EVERY execution:
        // `start-audio` hands off the value you pass it, so each call is
        // a fresh handoff — constructing a new closure and passing it
        // re-seeds the captured state (the keypress-selects-pitch
        // pattern). Call sites that shouldn't re-hand-off shouldn't
        // re-execute; a `start-audio` called unconditionally every frame
        // with a closure resets its state every frame, by meaning.
        let entry_name: Arc<str> = if let Some(scope_struct) = &scope_struct {
          let value_pos = args[0]
            .compile_to_bytecode(CompilePosition::Value, state)
            .unwrap();
          let mut seeded: Vec<Arc<str>> = vec![];
          let captures = state
            .lifted_audio_captures
            .get(&original_name)
            .unwrap_or_else(|| {
              panic!(
                "compiler bug: no lifted-capture record for audio entry \
                 `{original_name}`"
              )
            })
            .clone();
          state.emit_audio_scope_seed_writes(
            scope_struct,
            value_pos,
            &captures,
            &mut seeded,
          );
          // Mark the seeded shared vars dirty alongside the seeds, so the
          // host op's bootstrap publish (which consumes dirty flags) or
          // the frame-end publish ships them — the generic
          // post-application marking ignores `SeedsGlobalVar` effects so
          // that this, the builtin's own marking, is the only marking.
          for name in seeded {
            if let Some(shared_index) =
              state.shared_var_indices.get(&name).copied()
            {
              state.push_instruction(Instruction {
                op: Op::MarkSharedDirty,
                arg_positions: [shared_index, 0, 0],
                return_position: 0,
              });
            }
          }
          format!("{original_name}_audio").into()
        } else {
          original_name
        };
        let entry = state.host_string_index(&entry_name);
        state.emit_host_op(HostOp::StartAudio { entry });
        Some(None)
      }
      "window-resolution" | "mouse-coords" | "mouse-delta"
      | "mouse-scroll-delta" => {
        let dest = state.take_stack_slot(2);
        state.emit_host_op(HostOp::WindowQuery {
          kind: match f_name {
            "window-resolution" => WindowQueryKind::Resolution,
            "mouse-coords" => WindowQueryKind::MouseCoords,
            "mouse-delta" => WindowQueryKind::MouseDelta,
            _ => WindowQueryKind::MouseScrollDelta,
          },
          dest,
        });
        Some(Some(dest))
      }
      "window-time"
      | "window-delta-time"
      | "window-frame-index"
      | "mouse-present?"
      | "mouse-down?"
      | "mouse-just-down?"
      | "mouse-captured?"
      | "mouse-right-down?"
      | "mouse-right-just-down?" => {
        let dest = state.take_stack_slot(1);
        state.emit_host_op(HostOp::WindowQuery {
          kind: match f_name {
            "window-time" => WindowQueryKind::Time,
            "window-delta-time" => WindowQueryKind::DeltaTime,
            "window-frame-index" => WindowQueryKind::FrameIndex,
            "mouse-present?" => WindowQueryKind::MousePresent,
            "mouse-down?" => WindowQueryKind::MouseDown,
            "mouse-captured?" => WindowQueryKind::MouseCaptured,
            "mouse-right-down?" => WindowQueryKind::MouseRightDown,
            "mouse-right-just-down?" => WindowQueryKind::MouseRightJustDown,
            _ => WindowQueryKind::MouseJustDown,
          },
          dest,
        });
        Some(Some(dest))
      }
      "key-down?" | "key-just-down?" => {
        let just = f_name == "key-just-down?";
        let dest = state.take_stack_slot(1);
        if let ExpKind::StringLiteral(key) = &args[0].kind {
          let key = state.host_string_index(&key.to_string());
          state.emit_host_op(HostOp::KeyQuery { just, key, dest });
        } else {
          // Runtime-computed key: a live query against the IO manager's
          // per-frame key state (CPU-only — GPU-reachable non-literal
          // keys are a `GpuKeyQueryRequiresLiteralString` compile error).
          let key_slot = args[0]
            .compile_to_bytecode(CompilePosition::Value, state)
            .unwrap();
          state.emit_host_op(HostOp::KeyQueryDynamic {
            just,
            key_slot,
            dest,
          });
        }
        Some(Some(dest))
      }
      "texture-dimensions" => {
        let ExpKind::Name(name) = &args[0].kind else {
          panic!("texture-dimensions argument must be a texture global")
        };
        let binding = *state
          .dynamic_globals
          .get(name)
          .expect("texture-dimensions argument isn't a texture binding");
        let dest = state.take_stack_slot(2);
        state.emit_host_op(HostOp::TextureDims { binding, dest });
        Some(Some(dest))
      }
      "set-render-target" => {
        let ExpKind::Name(name) = &args[0].kind else {
          panic!("set-render-target argument must be a texture global")
        };
        let binding = *state
          .dynamic_globals
          .get(name)
          .expect("set-render-target argument isn't a texture binding");
        state.emit_host_op(HostOp::SetRenderTarget { binding });
        Some(None)
      }
      "reset-render-target" => {
        state.emit_host_op(HostOp::ResetRenderTarget);
        Some(None)
      }
      "reset-render-settings" => {
        state.emit_host_op(HostOp::ResetRenderSettings);
        Some(None)
      }
      "clear-target" => {
        let color_slot = args[0]
          .compile_to_bytecode(CompilePosition::Value, state)
          .unwrap();
        state.emit_host_op(HostOp::ClearTarget { color_slot });
        Some(None)
      }
      "clear-depth" => {
        let value_slot = args.first().map(|value| {
          value
            .compile_to_bytecode(CompilePosition::Value, state)
            .unwrap()
        });
        state.emit_host_op(HostOp::ClearDepth { value_slot });
        Some(None)
      }
      name if let Some(setting) = RenderSetting::of_setter(name) => {
        let slots = args
          .iter()
          .map(|arg| {
            arg
              .compile_to_bytecode(CompilePosition::Value, state)
              .unwrap()
          })
          .collect();
        state.emit_host_op(HostOp::SetRenderSetting { setting, slots });
        Some(None)
      }
      "save-png" => {
        let ExpKind::Name(name) = &args[0].kind else {
          panic!("save-png argument must be a texture global")
        };
        let binding = *state
          .dynamic_globals
          .get(name)
          .expect("save-png argument isn't a texture binding");
        let path_slot = args[1]
          .compile_to_bytecode(CompilePosition::Value, state)
          .expect("save-png path produced no value");
        state.emit_host_op(HostOp::SavePng { binding, path_slot });
        Some(None)
      }
      "=" => {
        // Only intercepted when a dynamic (host-side or dynamic-memory)
        // global is involved; slot-backed assignment uses the generic path.
        let lhs = &args[0];
        let rhs = &args[1];
        if let ExpKind::Name(name) = &lhs.kind
          && let Some((memory, stride)) =
            state.dynamic_array_memory.get(name).copied()
        {
          // whole-array assignment to a dynamic-memory array
          let ExpKind::Application(rhs_f, rhs_args) = &rhs.kind else {
            panic!("unsupported assignment to dynamic global in VM CPU runtime")
          };
          let ExpKind::Name(rhs_f_name) = &rhs_f.kind else {
            panic!()
          };
          match &**rhs_f_name {
            "zeroed-array" => {
              let len_slot = rhs_args[0]
                .compile_to_bytecode(CompilePosition::Value, state)
                .unwrap();
              state.push_instruction(Instruction {
                op: Op::DynResize,
                arg_positions: [memory, len_slot, 0],
                return_position: 0,
              });
            }
            "into-dynamic-array" => {
              // A zero-length source array (`~[]`) is unitlike, so the
              // argument was stripped from the call by
              // `remove_unitlike_arguments` — assign the empty array by
              // resizing the region to zero.
              if rhs_args.is_empty() {
                let len_slot = state.emit_u32_constant(0);
                state.push_instruction(Instruction {
                  op: Op::DynResize,
                  arg_positions: [memory, len_slot, 0],
                  return_position: 0,
                });
                return Some(None);
              }
              let source = &rhs_args[0];
              let Type::Array(Some(size), _) = source.data.unwrap_known()
              else {
                panic!("into-dynamic-array argument wasn't a sized array")
              };
              let Some(count) = size.as_literal() else {
                panic!("into-dynamic-array argument wasn't a sized array")
              };
              let src_slot = source
                .compile_to_bytecode(CompilePosition::Value, state)
                .unwrap();
              state.push_instruction(Instruction {
                op: Op::DynAssignFromSlots,
                arg_positions: [memory, src_slot, count as u16],
                return_position: stride,
              });
            }
            other => panic!(
              "unsupported assignment of `{other}` result to dynamic array \
               in VM CPU runtime"
            ),
          }
          Some(None)
        } else if let ExpKind::Name(name) = &lhs.kind
          && let Some(binding) = state.dynamic_globals.get(name).copied()
        {
          // One host-side global copied into another (`(= copied smooth)`).
          if let ExpKind::Name(source_name) = &rhs.kind
            && let Some(source) =
              state.dynamic_globals.get(source_name).copied()
          {
            state.emit_read_check(source_name);
            state.emit_host_op(HostOp::CopyHostGlobal { binding, source });
            return Some(None);
          }
          let ExpKind::Application(rhs_f, rhs_args) = &rhs.kind else {
            panic!("unsupported assignment to dynamic global in VM CPU runtime")
          };
          let ExpKind::Name(rhs_f_name) = &rhs_f.kind else {
            panic!()
          };
          match &**rhs_f_name {
            "load-image" => {
              let path_slot = rhs_args[0]
                .compile_to_bytecode(CompilePosition::Value, state)
                .expect("load-image path produced no value");
              state.emit_host_op(HostOp::AssignTextureFromImage {
                binding,
                path_slot,
              });
            }
            "get-video-frame-texture" => {
              // The `Video` arg's `_source`/`_frame` fields are at
              // `video_slot + 0`/`+ 1`; the host op decodes that frame and
              // uploads it to the texture binding.
              let video_slot = rhs_args[0]
                .compile_to_bytecode(CompilePosition::Value, state)
                .expect("get-video-frame-texture argument produced no value");
              state.emit_host_op(HostOp::AssignTextureFromVideoFrame {
                binding,
                video_slot,
              });
            }
            "blank-texture" => {
              // Both arg shapes compile to two consecutive u32 slots: (w h)
              // scalars are contiguous when compiled in sequence; a vec2u is
              // contiguous by construction.
              let size_slot = if rhs_args.len() == 2 {
                let w = rhs_args[0]
                  .compile_to_bytecode(CompilePosition::Value, state)
                  .unwrap();
                let h = rhs_args[1]
                  .compile_to_bytecode(CompilePosition::Value, state)
                  .unwrap();
                debug_assert_eq!(h, w + 1);
                w
              } else {
                rhs_args[0]
                  .compile_to_bytecode(CompilePosition::Value, state)
                  .unwrap()
              };
              state.emit_host_op(HostOp::AssignTextureBlank {
                binding,
                size_slot,
              });
            }
            "Sampler" => {
              let filter_slot = rhs_args[0]
                .compile_to_bytecode(CompilePosition::Value, state)
                .unwrap();
              let address_slot = rhs_args[1]
                .compile_to_bytecode(CompilePosition::Value, state)
                .unwrap();
              state.emit_host_op(HostOp::AssignSampler {
                binding,
                filter_slot,
                address_slot,
              });
            }
            other => panic!(
              "unsupported assignment of `{other}` result to dynamic global \
               in VM CPU runtime"
            ),
          }
          Some(None)
        } else {
          None
        }
      }
      _ => None,
    }
  }

  /// Compiles this expression. An application's or access's instructions
  /// are compiled from its source position (see
  /// `BytecodeCompilationState::compiling_from`), so a runtime error in
  /// them is reported there, as the tree-walker reports it.
  pub(crate) fn compile_to_bytecode(
    &self,
    position: CompilePosition,
    state: &mut BytecodeCompilationState,
  ) -> Option<u16> {
    match &self.source_trace.primary_position {
      Some(source)
        if matches!(
          self.kind,
          ExpKind::Application(..) | ExpKind::Access(..)
        ) =>
      {
        state.compiling_from(source, |state| {
          self.compile_unlocated_to_bytecode(position, state)
        })
      }
      _ => self.compile_unlocated_to_bytecode(position, state),
    }
  }

  fn compile_unlocated_to_bytecode(
    &self,
    position: CompilePosition,
    state: &mut BytecodeCompilationState,
  ) -> Option<u16> {
    use ExpKind::*;
    match &self.kind {
      NumberLiteral(number) => {
        let u = match number {
          Number::Int(i) => match self.data.unwrap_known() {
            Type::U32 => *i as u32,
            Type::I32 => (*i as i32) as u32,
            Type::F32 => (*i as f32).to_bits(),
            _ => panic!(),
          },
          Number::Float(f) => (*f as f32).to_bits(),
        };
        Some(state.emit_u32_constant(u))
      }
      BooleanLiteral(b) => Some(state.emit_u32_constant(*b as u32)),
      Block(exps) => exps
        .iter()
        .map(|exp| exp.compile_to_bytecode(CompilePosition::Value, state))
        .last()
        .unwrap_or(None),
      Application(f_exp, args) => {
        let ExpKind::Name(f_name) = &f_exp.kind else {
          panic!()
        };
        let f_name = f_name.clone();
        if state.cpu_mode && &*f_name == "=" && state.try_defer_copy_back(args)
        {
          return None;
        }
        // Mirrors the tree-walker's sync behavior: reads sync at each read
        // site (`emit_read_check`), and after the application, the globals
        // it writes itself (through its mutable-reference arguments) are
        // marked CPU-written / shared-dirty — writes inside a callee are
        // marked where they happen. All name resolution happens here at
        // compile time.
        let cpu_write_marks: Option<Vec<Arc<str>>> = (state.cpu_mode
          || !state.shared_var_indices.is_empty())
        .then(|| self.argument_writes().read_and_written_globals().1);
        if let Some(result) =
          self.try_compile_short_circuit(&f_name, args, state)
        {
          return result;
        }
        if let Some(result) =
          self.try_compile_shared_atomic_op(&f_name, args, state)
        {
          return result;
        }
        if let Some(result) =
          self.try_compile_dyn_array_builtin(&f_name, args, state)
        {
          if let Some(writes) = &cpu_write_marks {
            state.emit_write_marks(writes);
          }
          return result;
        }
        if state.cpu_mode
          && let Some(result) =
            self.try_compile_cpu_builtin(&f_name, args, state)
        {
          if let Some(writes) = &cpu_write_marks {
            state.emit_write_marks(writes);
          }
          return result;
        }
        let Type::Function(f_signature) = f_exp.data.unwrap_known() else {
          panic!()
        };
        let f_ancestor = f_signature.abstract_ancestor.unwrap_or_else(|| {
          panic!(
            "application of \"{f_name}\" reached bytecode compilation with \
             no abstract ancestor; every fully-lowered application callee \
             must carry one (closure scope constructions get the scope \
             struct's constructor attached in extract_inner_functions)"
          )
        });
        if matches!(
          f_ancestor.read().unwrap().implementation,
          FunctionImplementationKind::StructConstructor
        ) && matches!(self.data.unwrap_known(), Type::Function(_))
        {
          // A struct-constructor application whose own type is a function is
          // a closure's scope construction (produced by
          // extract_inner_functions): a closure's VM representation is just
          // its captured scope data, laid out like the scope struct. Kept
          // separate from the generic StructConstructor arm below because
          // scope layout uses vm_stack_size — captured fields can themselves
          // be closures.
          let total: u16 = args
            .iter()
            .map(|a| vm_stack_size(&a.data.unwrap_known()))
            .sum();
          let result = state.take_stack_slot(total);
          let mut offset = 0u16;
          for arg in args {
            let arg_pos = arg
              .compile_to_bytecode(CompilePosition::Value, state)
              .unwrap();
            let arg_type = arg.data.unwrap_known();
            let size = vm_stack_size(&arg_type);
            state.emit_value_copy(arg_pos, size, result + offset, &arg_type);
            offset += size;
          }
          if let Some(writes) = &cpu_write_marks {
            state.emit_write_marks(writes);
          }
          return Some(result);
        }
        state.array_mut_ref_store_instructions.push(vec![]);
        let Type::Function(f) = f_exp.data.unwrap_known() else {
          panic!()
        };
        let abstract_f = f.abstract_ancestor.unwrap();
        let abstract_f = abstract_f.read().unwrap();
        // An assignment's target may take its elements (see
        // `take_elements`).
        let takes_target = ASSIGNMENT_OPS.contains(&*f_name)
          && args[0].takes_target_elements(&args[1..], state);
        let arg_bindings: Vec<RefArgBinding> = args
          .iter()
          .zip(abstract_f.arg_types.iter())
          .enumerate()
          .map(|(i, (arg, (_, ownership)))| {
            // A runtime-sized region-backed value passed by reference
            // binds to its region directly — compiling it as a value
            // would deep-copy the whole array at every call (and writes
            // through the ref would mutate the copy). Whole-global refs
            // to storage/uniform-space vars never get here (the
            // reference monomorphizer inlines the specific global in
            // place of the parameter, so the argument is gone by VM
            // compile time); what remains is refs to runtime-sized
            // `@local` globals and region-registered ref *params*
            // forwarded onward within a per-usage specialization's
            // body.
            if *ownership != Ownership::Owned
              && let ExpKind::Name(arg_name) = &arg.kind
              && let Some((region, stride)) =
                state.dynamic_array_memory.get(arg_name).copied()
            {
              RefArgBinding::DynRegion { region, stride }
            } else {
              state.take_elements = takes_target && i == 0;
              // A function given a variable by reference checks its own
              // accesses to it.
              state.lazy.skip_place_check = *ownership != Ownership::Owned
                && matches!(
                  abstract_f.implementation,
                  FunctionImplementationKind::Composite(_)
                )
                && matches!(
                  arg.kind,
                  ExpKind::Name(_) | ExpKind::Access(Accessor::Field(_), _)
                );
              let slot = arg
                .compile_to_bytecode(
                  CompilePosition::from_ownership(*ownership),
                  state,
                )
                .unwrap();
              state.take_elements = false;
              state.lazy.skip_place_check = false;
              RefArgBinding::Slot(slot)
            }
          })
          .collect();
        // Slot view for the all-owned-args consumers (builtins, enum
        // constructors, non-ref composite calls — none of which can see a
        // region-bound arg).
        let arg_positions: Vec<u16> = arg_bindings
          .iter()
          .map(|binding| match binding {
            RefArgBinding::Slot(slot) => *slot,
            RefArgBinding::DynRegion { .. } => 0,
          })
          .collect();
        // Use the application expression's own type rather than the
        // signature's return type: it's always at least as resolved (e.g. a
        // const-generic `[N: T]` return annotated concrete at the call
        // site).
        let return_type = self.data.unwrap_known();
        let arg_types: Vec<Type> = f
          .args
          .iter()
          .map(|(arg, _)| arg.var_type.unwrap_known())
          .collect();
        // A write to part of a GPU-bound global modifies the rest of it
        // too, so the CPU copy must be current where the write lands: here
        // (after the arguments, which can run GPU work) for a builtin's
        // store, and again before the write-backs below for a callee that
        // can itself run GPU work.
        let partially_written_globals = self.partially_written_globals();
        for name in &partially_written_globals {
          state.emit_read_check(name);
        }
        let result_pos = match &abstract_f.implementation {
          FunctionImplementationKind::Builtin { .. } => state.compile_builtin(
            &f_name,
            args,
            &arg_positions,
            &arg_types,
            &return_type,
          ),
          FunctionImplementationKind::StructConstructor => {
            let struct_slot_pos =
              state.take_stack_slot(vm_stack_size(&self.data.unwrap_known()));
            let mut offset = 0u16;
            for arg in args {
              let arg_pos = arg
                .compile_to_bytecode(CompilePosition::Value, state)
                .unwrap();
              let arg_type = arg.data.unwrap_known();
              let arg_size = vm_stack_size(&arg_type);
              state.emit_value_copy(
                arg_pos,
                arg_size,
                struct_slot_pos + offset,
                &arg_type,
              );
              offset += arg_size;
            }
            Some(struct_slot_pos)
          }
          FunctionImplementationKind::EnumConstructor(variant_name) => {
            // Enum layout: [discriminant: u32, data: u32; N] where N is the
            // max variant inner size.
            let Type::Enum(ref enum_type) = return_type else {
              panic!("EnumConstructor: return type isn't Enum")
            };
            let variant_index = enum_type
              .variants
              .iter()
              .position(|v| v.name == *variant_name)
              .expect("EnumConstructor variant not found in enum")
              as u32;
            let total_size = vm_stack_size(&return_type);
            let result = state.take_stack_slot(total_size);
            // Discriminant at result[0] — first slot of the freshly allocated
            // region. We write it directly rather than using emit_u32_constant
            // because emit_* takes a fresh slot; we want to write into the
            // already-reserved `result`.
            state.push_instruction(Instruction {
              op: Op::Constant,
              arg_positions: [
                (variant_index >> 16) as u16,
                variant_index as u16,
                0,
              ],
              return_position: result,
            });
            let mut offset = 1u16;
            for (arg_i, arg) in args.iter().enumerate() {
              let arg_type = arg.data.unwrap_known();
              let arg_size = vm_stack_size(&arg_type);
              state.emit_value_copy(
                arg_positions[arg_i],
                arg_size,
                result + offset,
                &arg_type,
              );
              offset += arg_size;
            }
            Some(result)
          }
          FunctionImplementationKind::Composite(_) => {
            let return_size = vm_stack_size(&return_type);
            let result_position = state.take_stack_slot(return_size);
            if state
              .ref_arg_functions
              .iter()
              .find(|(ref_fn_name, _)| *ref_fn_name == f_name)
              .is_some()
            {
              let mut arg_move_positions = vec![];
              for arg_index in 0..arg_types.len() {
                // Only owned args get a call-boundary copy group (its
                // destinations patched during per-usage resolution); ref
                // args bind directly to the caller's slots, and an
                // unpatched placeholder for one would survive as a
                // garbage copy — for a heap-typed arg, a `HeapCopy`
                // dereferencing slot 0 as a heap id.
                if f.args[arg_index].0.var_type.ownership != Ownership::Owned {
                  continue;
                }
                let src = arg_positions[arg_index];
                // As in the non-ref path: plan from the argument
                // expression's own (fully resolved) type, not the
                // signature view.
                let arg_expression_type = args[arg_index].data.unwrap_known();
                let size = vm_stack_size(&arg_expression_type);
                let plan = HeapCopyPlan::for_type(&arg_expression_type);
                let mut pending =
                  Some(PendingCopyGroup::new(state.instructions.len() as u32));
                state.emit_copy_with_plan(
                  src,
                  size,
                  0,
                  &arg_expression_type,
                  &plan,
                  &mut pending,
                );
                arg_move_positions.push((arg_index, pending.unwrap()));
              }
              let fn_dispatch_position = state.instructions.len() as u32;
              state.push_instruction(Instruction {
                op: Op::InvokeFunction,
                arg_positions: [0, 0, 0],
                return_position: 0,
              });
              // The return copy's destination and plan are known here;
              // only the source (the callee's frame start) waits for
              // resolution, so the releases and promotes are emitted
              // final and just the middle instruction gets patched.
              let return_plan = HeapCopyPlan::for_type(&return_type);
              if let HeapCopyPlan::Fixups(fixups) = &return_plan {
                state.emit_heap_fixups(
                  fixups,
                  Op::HeapRelease,
                  result_position,
                  &mut None,
                );
              }
              let return_move_position = state.instructions.len() as u32;
              state.push_instruction(Instruction {
                op: match &return_plan {
                  HeapCopyPlan::WholeHeap => Op::HeapCopy,
                  _ => Op::Move,
                },
                arg_positions: [0, return_size, 0],
                return_position: result_position,
              });
              if let HeapCopyPlan::Fixups(fixups) = &return_plan {
                state.emit_heap_fixups(
                  fixups,
                  Op::HeapPromote,
                  result_position,
                  &mut None,
                );
              }
              state
                .pending_ref_arg_function_usages
                .push(PendingRefFnUsage {
                  name: f_name,
                  arg_move_positions,
                  fn_dispatch_position,
                  return_move_position,
                  arg_positions: arg_bindings,
                });
              Some(result_position)
            } else {
              let (fn_index, bytecode_fn) = state
                .finished_functions
                .iter()
                .enumerate()
                .find_map(|(i, f)| {
                  (f.name == f_name).then(|| (i as u16, f.clone()))
                })
                .unwrap_or_else(|| {
                  panic!("`{f_name}` wasn't compiled before its caller")
                });

              for ((arg_pos, arg), (fn_arg_pos, arg_size)) in
                arg_positions.iter().copied().zip(args.iter()).zip(
                  bytecode_fn
                    .arg_positions
                    .iter()
                    .copied()
                    .zip(bytecode_fn.arg_sizes.iter().copied()),
                )
              {
                // The argument expression's own type, not the signature
                // view: like the return type above, it's always at least
                // as resolved (a const-generic callee's signature view can
                // retain unsubstituted skolems, which would hide heap
                // fields from the copy plan).
                state.emit_value_copy(
                  arg_pos,
                  arg_size,
                  fn_arg_pos,
                  &arg.data.unwrap_known(),
                );
              }
              state.push_instruction(Instruction {
                op: Op::InvokeFunction,
                arg_positions: [fn_index, 0, 0],
                return_position: 0,
              });
              state.emit_value_copy(
                bytecode_fn.stack_frame_start,
                return_size,
                result_position,
                &return_type,
              );
              Some(result_position)
            }
          }
        };
        if matches!(
          abstract_f.implementation,
          FunctionImplementationKind::Composite(_)
        ) {
          for name in &partially_written_globals {
            state.emit_read_check(name);
          }
        }
        state.flush_pending_write_backs();
        if let Some(writes) = &cpu_write_marks {
          state.emit_write_marks(writes);
        }
        result_pos
      }
      Name(name) => {
        let check_place = !mem::take(&mut state.lazy.skip_place_check);
        state.emit_read_check(name);
        if state.shared_atomics.contains(name) {
          state.push_instruction(Instruction {
            op: Op::SharedAtomicLoad,
            arg_positions: [state.shared_var_indices[name], 0, 0],
            return_position: 0,
          });
        }
        if let Some((memory, stride)) =
          state.dynamic_array_memory.get(name).copied()
        {
          // A dynamic global read as a *value*: deep-copy the region into
          // a fresh heap cell (value semantics — later writes to the
          // global must not show through the copy).
          let dest = state.take_stack_slot(1);
          let embedding_fixups = if let Type::Array(
            Some(ConcreteArraySize::Unsized),
            element_type,
          ) = self.data.unwrap_known()
          {
            BytecodeCompilationState::embedding_element_fixups(
              &element_type.unwrap_known(),
            )
          } else {
            None
          };
          if embedding_fixups.is_some() {
            state.emit_container_dest_hygiene(dest, &self.data.unwrap_known());
          }
          state.push_instruction(Instruction {
            op: Op::HeapFromRegion,
            arg_positions: [memory, stride, 0],
            return_position: dest,
          });
          if let Some(fixups) = embedding_fixups {
            state.emit_reown_container_elements(
              EmbeddingContainer::Cell(dest),
              stride,
              &fixups,
            );
          }
          return Some(dest);
        }
        if state.dynamic_globals.contains_key(name) {
          panic!(
            "dynamic global {name:?} used in a position the VM CPU runtime \
             doesn't support (only element access, array-length, \
             assignment, and print)"
          );
        }
        if let Some(slot) = state
          .globals
          .get(name)
          .copied()
          .or_else(|| state.locals.get(name).copied())
        {
          if check_place && !state.lazy.locations.is_empty() {
            state.emit_location_checks(
              slot,
              vm_stack_size(&self.data.unwrap_known()),
            );
          }
          return Some(slot);
        }
        // Unit enum variant referenced by name: emit discriminant constant
        // into the first slot of a `total_size`-sized region (rest is unused
        // padding for the data portion). The name arrives monomorphized for
        // generic enums (e.g. `None_Option_f32`) while the enum's variant
        // list holds base names — resolve through the demangling map.
        if let Type::Enum(enum_type) = self.data.unwrap_known()
          && let base_name =
            state.monomorphized_to_base_names.get(name).unwrap_or(name)
          && let Some(idx) =
            enum_type.variants.iter().position(|v| v.name == *base_name)
        {
          let total_size = vm_stack_size(&self.data.unwrap_known());
          let result = state.take_stack_slot(total_size);
          state.push_instruction(Instruction {
            op: Op::Constant,
            arg_positions: [(idx as u32 >> 16) as u16, idx as u16, 0],
            return_position: result,
          });
          return Some(result);
        }
        // A bare reference to a scope-less closure value (a returned closure
        // whose captures are all themselves scope-less, so it carries no
        // captured data). Its VM representation is its scope data — here
        // empty — so it occupies zero slots; the dispatch function is resolved
        // statically from the type's abstract ancestor at the call site. (A
        // closure WITH captured data appears as a scope-struct construction,
        // handled by the Application arm, never as a bare Name.)
        if let Type::Function(_) = self.data.unwrap_known() {
          return Some(
            state.take_stack_slot(vm_stack_size(&self.data.unwrap_known())),
          );
        }
        panic!("Name {name:?} not found in scope")
      }
      Function(args, exp) => {
        let Type::Function(f) = self.data.unwrap_known() else {
          panic!()
        };
        let ref_region_params =
          std::mem::take(&mut state.pending_ref_region_params);
        let mut region_param_names = vec![];
        for (i, ((arg_name, _), arg_position)) in args
          .iter()
          .zip(
            state
              .current_function
              .as_ref()
              .unwrap()
              .arg_positions
              .clone()
              .iter(),
          )
          .enumerate()
        {
          if let Some(&(region, stride)) = ref_region_params.get(&i) {
            // A region-bound ref param: the body's accesses compile to
            // direct region ops, exactly as if they named the global
            // itself. Unregistered after the body so the param name
            // can't leak into later functions' compiles.
            state
              .dynamic_array_memory
              .insert(arg_name.clone(), (region, stride));
            region_param_names.push(arg_name.clone());
          } else {
            state.locals.insert(arg_name.clone(), *arg_position);
          }
        }
        let body_result =
          exp.compile_to_bytecode(CompilePosition::Value, state);
        for region_param_name in region_param_names {
          state.dynamic_array_memory.remove(&region_param_name);
        }
        if let Some(result_position) = body_result {
          state.push_instruction(Instruction {
            op: Op::Move,
            arg_positions: [
              result_position,
              vm_stack_size(&f.return_type.unwrap_known()),
              0,
            ],
            return_position: state
              .current_function
              .as_ref()
              .unwrap()
              .stack_frame_start,
          });
        }
        None
      }
      Let(bindings, body) => {
        for (name, _, kind, value) in bindings.iter() {
          // If the value is an Uninitialized placeholder (introduced by
          // deexpressionification when lifting match/if into statements), we
          // need to allocate a fresh slot of the binding's type so subsequent
          // assignments have a destination.
          if matches!(value.kind, ExpKind::Uninitialized) {
            let size = vm_stack_size(&value.data.unwrap_known());
            let slot = state.take_stack_slot(size);
            if *kind == VariableKind::Var {
              state.register_variable_locations(
                VariableStorage::Local(name),
                slot,
                &value.data.unwrap_known(),
              );
            }
            state.locals.insert(name.clone(), slot);
          } else {
            let value_pos = value
              .compile_to_bytecode(CompilePosition::Value, state)
              .unwrap();
            let t = value.data.unwrap_known();
            let size = vm_stack_size(&t);
            let flat = matches!(HeapCopyPlan::for_type(&t), HeapCopyPlan::Flat);
            let borrows_heap_ids = reads_array_element(value) && !flat;
            // An immutable binding of flat words in storage nothing changes
            // while it's in scope (a field of a `match` payload binding,
            // `stable_locals`) can't observe a change, so it aliases them:
            // the values a pattern names cost nothing.
            let reads_stable_storage = *kind == VariableKind::Let
              && flat
              && state.reads_stable_local(value);
            if (aliases_variable_storage(value) || borrows_heap_ids)
              && !reads_stable_storage
              && size > 0
            {
              // An initializer that compiles to another variable's
              // storage (a bare Name, or a field chain rooted in one)
              // must be bound by copy: aliasing it would let
              // reassignment of either side show through the other.
              // Value semantics, matching the tree-walker's clone. So
              // must an array element holding heap ids: the binding needs
              // its own shares of them, and the copy releases the shares
              // it took last time it ran. (Any other initializer's result
              // slot is owned by this binding alone, so aliasing it is
              // safe.)
              let slot = state.take_stack_slot(size);
              state.emit_value_copy(value_pos, size, slot, &t);
              state.locals.insert(name.clone(), slot);
            } else {
              state.locals.insert(name.clone(), value_pos);
            }
            // A deferral into a `@var`'s slots is dropped as it gets its
            // value, which must not dispatch: the dispatch could complete
            // an earlier deferral into them while the value is being built
            // there.
            if *kind == VariableKind::Var
              && !value.may_dispatch(&mut state.effects_memo)
            {
              state.register_variable_locations(
                VariableStorage::Local(name),
                state.locals[name],
                &t,
              );
            }
          }
        }
        body.compile_to_bytecode(CompilePosition::Value, state)
      }
      Match(scrutinee, arms) => {
        let result_type = self.data.unwrap_known();
        let result_type_size = vm_stack_size(&result_type);
        let scrutinee_pos = scrutinee
          .compile_to_bytecode(CompilePosition::Value, state)
          .unwrap();
        let scrutinee_type = scrutinee.data.unwrap_known();
        // Payload bindings alias the matched value's payload (they're
        // `stable_locals`). When an arm could write the variable it's read
        // from, they read a snapshot instead, holding the payload as
        // matched.
        let scrutinee_pos = if matches!(scrutinee_type, Type::Enum(_))
          && arms.iter().any(|(pattern, _)| {
            matches!(pattern.kind, ExpKind::Application(..))
          })
          && let Some(root) = scrutinee.name_or_inner_accessed_name()
          && arms.iter().any(|(_, body)| {
            body
              .effects_with(&mut state.effects_memo)
              .0
              .iter()
              .any(|effect| match effect {
                Effect::ModifiesLocalVar(name)
                | Effect::ModifiesGlobalVar(name) => name == root,
                _ => false,
              })
          }) {
          let size = vm_stack_size(&scrutinee_type);
          let snapshot = state.take_stack_slot(size);
          state.emit_value_copy(scrutinee_pos, size, snapshot, &scrutinee_type);
          snapshot
        } else {
          scrutinee_pos
        };
        if scrutinee_type == Type::Bool
          && arms[0].0.kind == ExpKind::BooleanLiteral(true)
        {
          let result_pos = if result_type_size > 0 {
            Some(state.take_stack_slot(result_type_size))
          } else {
            None
          };
          let true_branch_jump_instruction_pos = state.instructions.len();
          state.push_instruction(Instruction {
            op: Op::JumpWhen,
            arg_positions: [scrutinee_pos, 0, 0],
            return_position: 0,
          });
          // Arms are compiled for their effects even when the match's own
          // type is zero-size; a `Some` arm result with no result slot is
          // simply discarded (e.g. a statement-position `if` whose arms
          // are compound assignments — those return their mutated slot).
          if let (Some(false_branch_result_pos), Some(result_pos)) = (
            arms[1].1.compile_to_bytecode(CompilePosition::Value, state),
            result_pos,
          ) {
            state.push_instruction(Instruction {
              op: Op::Move,
              arg_positions: [false_branch_result_pos, result_type_size, 0],
              return_position: result_pos,
            });
          }
          let false_branch_end_jump_instruction_pos = state.instructions.len();
          state.push_instruction(Instruction {
            op: Op::Jump,
            arg_positions: [0, 0, 0],
            return_position: 0,
          });
          let true_branch_start_instruction_pos =
            state.instructions.len() as u32;
          state.instructions[true_branch_jump_instruction_pos].arg_positions
            [1] = (true_branch_start_instruction_pos >> 16) as u16;
          state.instructions[true_branch_jump_instruction_pos].arg_positions
            [2] = true_branch_start_instruction_pos as u16;
          if let (Some(true_branch_result_pos), Some(result_pos)) = (
            arms[0].1.compile_to_bytecode(CompilePosition::Value, state),
            result_pos,
          ) {
            state.push_instruction(Instruction {
              op: Op::Move,
              arg_positions: [true_branch_result_pos, result_type_size, 0],
              return_position: result_pos,
            });
          }
          let true_branch_end_pos = state.instructions.len() as u32;
          state.instructions[false_branch_end_jump_instruction_pos]
            .arg_positions[0] = (true_branch_end_pos >> 16) as u16;
          state.instructions[false_branch_end_jump_instruction_pos]
            .arg_positions[1] = true_branch_end_pos as u16;
          result_pos
        } else {
          match scrutinee_type {
            ref t
              if matches!(
                t,
                Type::F32 | Type::I32 | Type::U32 | Type::Bool
              ) || (vec_kind(t).is_some() && mat_kind(t).is_none()) =>
            {
              compile_equality_match(
                arms,
                &scrutinee_type,
                scrutinee_pos,
                result_type_size,
                state,
              )
            }
            Type::Enum(ref enum_type) => {
              // Enum scrutinee layout: [discriminant, data...].
              // scrutinee_pos points to discriminant.
              // Inner data begins at scrutinee_pos + 1.
              let result_pos = if result_type_size > 0 {
                Some(state.take_stack_slot(result_type_size))
              } else {
                None
              };
              let mut arms = arms.clone();
              let last_arm = arms.pop().unwrap();
              let last_arm_pattern = last_arm.0;
              let last_arm_body = last_arm.1;
              // Determine if the last arm has a data binding (e.g. `(Some x)`).
              // If so, bind it before compiling the body.
              if let ExpKind::Application(f_box, pattern_args) =
                &last_arm_pattern.kind
              {
                if let TypeState::Known(Type::Function(_)) = &*f_box.data {
                  if let Some((_, _, inner_name)) =
                    TypedExp::try_deconstruct_enum_pattern(f_box, pattern_args)
                  {
                    state.locals.insert(inner_name.clone(), scrutinee_pos + 1);
                    state.stable_locals.insert(inner_name.clone());
                  }
                }
              }
              let mut jump_into_block_instruction_positions = vec![];
              for (pattern, _) in arms.iter() {
                let variant_index = enum_pattern_variant_index(
                  pattern,
                  enum_type,
                  &state.monomorphized_to_base_names,
                );
                let const_slot = state.emit_u32_constant(variant_index);
                let eq_pos =
                  state.emit_binary(Op::IsEqualU32, scrutinee_pos, const_slot);
                jump_into_block_instruction_positions
                  .push(state.instructions.len());
                state.push_instruction(Instruction {
                  op: Op::JumpWhen,
                  arg_positions: [eq_pos, 0, 0],
                  return_position: 0,
                });
              }
              if let (Some(last_arm_result_pos), Some(result_pos)) = (
                last_arm_body
                  .compile_to_bytecode(CompilePosition::Value, state),
                result_pos,
              ) {
                state.push_instruction(Instruction {
                  op: Op::Move,
                  arg_positions: [last_arm_result_pos, result_type_size, 0],
                  return_position: result_pos,
                });
              }
              let mut arm_end_instruction_positions =
                vec![state.instructions.len()];
              state.push_instruction(Instruction {
                op: Op::Jump,
                arg_positions: [0, 0, 0],
                return_position: 0,
              });
              for (i, (pattern, body)) in arms.into_iter().enumerate() {
                let start_pos = state.instructions.len();
                state.instructions[jump_into_block_instruction_positions[i]]
                  .arg_positions[1] = (start_pos >> 16) as u16;
                state.instructions[jump_into_block_instruction_positions[i]]
                  .arg_positions[2] = start_pos as u16;
                if let ExpKind::Application(f_box, pattern_args) = &pattern.kind
                {
                  if let TypeState::Known(Type::Function(_)) = &*f_box.data {
                    if let Some((_, _, inner_name)) =
                      TypedExp::try_deconstruct_enum_pattern(
                        f_box,
                        pattern_args,
                      )
                    {
                      state
                        .locals
                        .insert(inner_name.clone(), scrutinee_pos + 1);
                      state.stable_locals.insert(inner_name.clone());
                    }
                  }
                }
                if let (Some(arm_result_pos), Some(result_pos)) = (
                  body.compile_to_bytecode(CompilePosition::Value, state),
                  result_pos,
                ) {
                  state.push_instruction(Instruction {
                    op: Op::Move,
                    arg_positions: [arm_result_pos, result_type_size, 0],
                    return_position: result_pos,
                  });
                }
                arm_end_instruction_positions.push(state.instructions.len());
                state.push_instruction(Instruction {
                  op: Op::Jump,
                  arg_positions: [0, 0, 0],
                  return_position: 0,
                });
              }
              let match_block_end_pos = state.instructions.len();
              for arm_end_pos in arm_end_instruction_positions {
                state.instructions[arm_end_pos].arg_positions[0] =
                  (match_block_end_pos >> 16) as u16;
                state.instructions[arm_end_pos].arg_positions[1] =
                  match_block_end_pos as u16;
              }
              result_pos
            }
            t => unreachable!(
              "`match` on a value of type {t:?}, which match validation \
               rejects (CantMatchOnType)"
            ),
          }
        }
      }
      WhileLoop {
        condition_expression,
        body_expression,
      } => {
        let loop_start_pos = state.instructions.len() as u32;
        state.loop_start_instructions.push(loop_start_pos);
        state.break_jump_instruction_positions.push(vec![]);
        state.continue_jump_instruction_positions.push(vec![]);
        let cond_pos = condition_expression
          .compile_to_bytecode(CompilePosition::Value, state)
          .unwrap();
        let jump_out_instruction_pos = state.instructions.len();
        state.push_instruction(Instruction {
          op: Op::JumpWhenNot,
          arg_positions: [cond_pos, 0, 0],
          return_position: 0,
        });
        body_expression.compile_to_bytecode(CompilePosition::Value, state);
        state.push_instruction(Instruction {
          op: Op::Jump,
          arg_positions: [
            (loop_start_pos >> 16) as u16,
            loop_start_pos as u16,
            0,
          ],
          return_position: 0,
        });
        let loop_end_pos = state.instructions.len();
        state.instructions[jump_out_instruction_pos].arg_positions[1] =
          (loop_end_pos >> 16) as u16;
        state.instructions[jump_out_instruction_pos].arg_positions[2] =
          loop_end_pos as u16;
        state.loop_start_instructions.pop();
        for break_jump_pos in
          state.break_jump_instruction_positions.pop().unwrap()
        {
          state.instructions[break_jump_pos as usize].arg_positions[0] =
            (loop_end_pos >> 16) as u16;
          state.instructions[break_jump_pos as usize].arg_positions[1] =
            loop_end_pos as u16;
        }
        for continue_jump_pos in
          state.continue_jump_instruction_positions.pop().unwrap()
        {
          state.instructions[continue_jump_pos as usize].arg_positions[0] =
            (loop_start_pos >> 16) as u16;
          state.instructions[continue_jump_pos as usize].arg_positions[1] =
            loop_start_pos as u16;
        }
        None
      }
      ForLoop {
        increment_variable_name,
        increment_variable_initial_value_expression,
        continue_condition_expression,
        update_expression,
        body_expression,
        increment_variable_type,
      } => {
        let increment_var_initial_value_pos =
          increment_variable_initial_value_expression
            .compile_to_bytecode(CompilePosition::Value, state)
            .unwrap();
        let increment_var_size = increment_variable_type
          .unwrap_known()
          .flat_data_size_in_u32s(&self.source_trace)
          .unwrap() as u16;
        let increment_var_pos = state.take_stack_slot(increment_var_size);
        state.push_instruction(Instruction {
          op: Op::Move,
          arg_positions: [
            increment_var_initial_value_pos,
            increment_var_size,
            0,
          ],
          return_position: increment_var_pos,
        });
        state
          .locals
          .insert(increment_variable_name.0.clone(), increment_var_pos);
        let loop_start_pos = state.instructions.len() as u32;
        state.loop_start_instructions.push(loop_start_pos);
        state.break_jump_instruction_positions.push(vec![]);
        state.continue_jump_instruction_positions.push(vec![]);
        let cond_pos = continue_condition_expression
          .compile_to_bytecode(CompilePosition::Value, state)
          .unwrap();
        let jump_out_instruction_pos = state.instructions.len();
        state.push_instruction(Instruction {
          op: Op::JumpWhenNot,
          arg_positions: [cond_pos, 0, 0],
          return_position: 0,
        });
        body_expression.compile_to_bytecode(CompilePosition::Value, state);
        let pre_update_pos = state.instructions.len();
        if let Some(update_expression) = update_expression {
          update_expression.compile_to_bytecode(CompilePosition::Value, state);
        }
        state.push_instruction(Instruction {
          op: Op::Jump,
          arg_positions: [
            (loop_start_pos >> 16) as u16,
            loop_start_pos as u16,
            0,
          ],
          return_position: 0,
        });
        let loop_end_pos = state.instructions.len();
        state.instructions[jump_out_instruction_pos].arg_positions[1] =
          (loop_end_pos >> 16) as u16;
        state.instructions[jump_out_instruction_pos].arg_positions[2] =
          loop_end_pos as u16;
        state.loop_start_instructions.pop();
        for break_jump_pos in
          state.break_jump_instruction_positions.pop().unwrap()
        {
          state.instructions[break_jump_pos as usize].arg_positions[0] =
            (loop_end_pos >> 16) as u16;
          state.instructions[break_jump_pos as usize].arg_positions[1] =
            loop_end_pos as u16;
        }
        for continue_jump_pos in
          state.continue_jump_instruction_positions.pop().unwrap()
        {
          state.instructions[continue_jump_pos as usize].arg_positions[0] =
            (pre_update_pos >> 16) as u16;
          state.instructions[continue_jump_pos as usize].arg_positions[1] =
            pre_update_pos as u16;
        }
        None
      }
      Break => {
        let jump_pos = state.instructions.len() as u32;
        state.push_instruction(Instruction {
          op: Op::Jump,
          arg_positions: [0, 0, 0],
          return_position: 0,
        });
        state
          .break_jump_instruction_positions
          .last_mut()
          .unwrap()
          .push(jump_pos);
        None
      }
      Continue => {
        let jump_pos = state.instructions.len() as u32;
        state.push_instruction(Instruction {
          op: Op::Jump,
          arg_positions: [0, 0, 0],
          return_position: 0,
        });
        state
          .continue_jump_instruction_positions
          .last_mut()
          .unwrap()
          .push(jump_pos);
        None
      }
      Return(exp) => {
        if let Some(return_value_pos) =
          exp.compile_to_bytecode(CompilePosition::Value, state)
        {
          state.push_instruction(Instruction {
            op: Op::Move,
            arg_positions: [
              return_value_pos,
              vm_stack_size(&exp.data.unwrap_known()),
              0,
            ],
            return_position: state
              .current_function
              .as_ref()
              .unwrap()
              .stack_frame_start,
          });
        }
        state.push_instruction(Instruction {
          op: Op::Return,
          arg_positions: [0, 0, 0],
          return_position: 0,
        });
        None
      }
      ArrayLiteral(inner_expressions) => {
        let element_type = inner_expressions[0].data.unwrap_known();
        let inner_data_size = vm_stack_size(&element_type);
        let array_pos = state
          .take_stack_slot(inner_data_size * (inner_expressions.len() as u16));
        for (i, inner_exp) in inner_expressions.iter().enumerate() {
          let inner_exp_pos = inner_exp
            .compile_to_bytecode(CompilePosition::Value, state)
            .unwrap();
          // Ownership-correct element copy: a fixed array's slots OWN
          // their element heap ids (like dyn containers' words), so
          // heap-involving elements are promoted in (and the previous
          // execution's ids released — the site's slots persist). Flat
          // elements compile to the same single Move as always.
          state.emit_value_copy(
            inner_exp_pos,
            inner_data_size,
            array_pos + (i as u16 * inner_data_size),
            &element_type,
          );
        }
        Some(array_pos)
      }
      Access(accessor, exp) => {
        match accessor {
          Accessor::ArrayIndex(index_exp) => {
            // Element read of a dynamic (dynamic-memory) global array. In a
            // mutable-reference position (assignment-op lhs, `@ref` args),
            // the same write-back pattern as slot-backed arrays applies: the
            // element is loaded into a temp, and a pending `DynStore`
            // records the write of the (possibly mutated) temp back into
            // the array once the enclosing call completes.
            if let ExpKind::Name(name) = &exp.kind
              && let Some((memory, stride)) =
                state.dynamic_array_memory.get(name).copied()
            {
              let dest = state.take_stack_slot(stride);
              let index_slot = state.without_taking(|state| {
                index_exp.compile_index_to_bytecode(state)
              });
              state.emit_read_check(name);
              let element_type = self.data.unwrap_known();
              if position == CompilePosition::MutRef
                && state.take_elements
                && involves_heap_values(&element_type)
              {
                let take_stride = if is_heap_value_type(&element_type) {
                  0
                } else {
                  stride
                };
                state.push_instruction(Instruction {
                  op: Op::DynTake,
                  arg_positions: [memory, index_slot, take_stride],
                  return_position: dest,
                });
                state
                  .array_mut_ref_store_instructions
                  .last_mut()
                  .unwrap()
                  .push(PendingWriteBack::Raw(Instruction {
                    op: Op::DynPut,
                    arg_positions: [memory, index_slot, dest],
                    return_position: take_stride,
                  }));
                return Some(dest);
              }
              state.push_instruction(Instruction {
                op: Op::DynLoad,
                arg_positions: [memory, index_slot, stride],
                return_position: dest,
              });
              if position != CompilePosition::Value {
                let element_type = self.data.unwrap_known();
                if let Some(fixups) =
                  BytecodeCompilationState::embedding_element_fixups(
                    &element_type,
                  )
                {
                  // The temp must OWN its snapshot: a borrowed id could
                  // be freed by a mutation of the container between this
                  // load and the enclosing call (strict left-to-right
                  // argument evaluation makes that expressible), and a
                  // mutable write-back needs claims it can transfer.
                  state.emit_heap_fixups(
                    &fixups,
                    Op::HeapPromote,
                    dest,
                    &mut None,
                  );
                  state
                    .array_mut_ref_store_instructions
                    .last_mut()
                    .unwrap()
                    .push(if position == CompilePosition::MutRef {
                      PendingWriteBack::Embedding {
                        container: EmbeddingContainer::Region(memory),
                        index_slot,
                        temp: dest,
                        stride,
                        element_type,
                      }
                    } else {
                      PendingWriteBack::ReleaseTemp {
                        temp: dest,
                        element_type,
                      }
                    });
                } else if position == CompilePosition::MutRef {
                  state
                    .array_mut_ref_store_instructions
                    .last_mut()
                    .unwrap()
                    .push(PendingWriteBack::Raw(Instruction {
                      op: Op::DynStore,
                      arg_positions: [memory, index_slot, dest],
                      return_position: stride,
                    }));
                }
              }
              return Some(dest);
            }
            if matches!(
              exp.data.unwrap_known(),
              Type::Array(Some(ConcreteArraySize::Unsized), _)
            ) {
              // element read of a runtime-sized array *value* through its
              // heap id. The inner expression inherits ref position: in a
              // mutable chain (`(+= ((g i) j) v)`), the inner lookup's
              // loaded COW share must register its own write-back so the
              // mutated child lands back in the parent — value position
              // would mutate a discarded clone.
              let heap_id_slot =
                exp.compile_to_bytecode(position, state).unwrap();
              let stride = vm_stack_size(&self.data.unwrap_known());
              let dest = state.take_stack_slot(stride);
              let index_slot = state.without_taking(|state| {
                index_exp.compile_index_to_bytecode(state)
              });
              let element_type = self.data.unwrap_known();
              if position == CompilePosition::MutRef
                && state.take_elements
                && involves_heap_values(&element_type)
              {
                let take_stride = if is_heap_value_type(&element_type) {
                  0
                } else {
                  // `HeapTake` makes a shared container unique with
                  // `make_mut`, which can't re-own ids embedded in its
                  // element words: they're re-owned here first.
                  let fixups =
                    BytecodeCompilationState::embedding_element_fixups(
                      &element_type,
                    )
                    .expect("an element involving heap values embeds them");
                  state.emit_ensure_unique_cell(heap_id_slot, stride, &fixups);
                  stride
                };
                state.push_instruction(Instruction {
                  op: Op::HeapTake,
                  arg_positions: [heap_id_slot, index_slot, take_stride],
                  return_position: dest,
                });
                state
                  .array_mut_ref_store_instructions
                  .last_mut()
                  .unwrap()
                  .push(PendingWriteBack::Raw(Instruction {
                    op: Op::HeapPut,
                    arg_positions: [heap_id_slot, index_slot, dest],
                    return_position: take_stride,
                  }));
                return Some(dest);
              }
              state.push_instruction(Instruction {
                op: Op::HeapLoad,
                arg_positions: [heap_id_slot, index_slot, stride],
                return_position: dest,
              });
              if position == CompilePosition::Value && exp.mints_element_share()
              {
                state.push_instruction(Instruction {
                  op: Op::HeapRelease,
                  arg_positions: [0, 0, 0],
                  return_position: heap_id_slot,
                });
              }
              if position != CompilePosition::Value {
                let element_type = self.data.unwrap_known();
                if let Some(fixups) =
                  BytecodeCompilationState::embedding_element_fixups(
                    &element_type,
                  )
                {
                  // The temp must OWN its snapshot ids (a borrow could be
                  // freed by an intervening mutation of the container —
                  // strict left-to-right argument evaluation makes that
                  // expressible — and by-then-shared cells need claims a
                  // mutable write-back can transfer); uniqueness for the
                  // mutation itself is established at the write-back
                  // flush, after every share-creating argument has been
                  // evaluated (see `emit_owned_element_write_back`).
                  state.emit_heap_fixups(
                    &fixups,
                    Op::HeapPromote,
                    dest,
                    &mut None,
                  );
                  state
                    .array_mut_ref_store_instructions
                    .last_mut()
                    .unwrap()
                    .push(if position == CompilePosition::MutRef {
                      PendingWriteBack::Embedding {
                        container: EmbeddingContainer::Cell(heap_id_slot),
                        index_slot,
                        temp: dest,
                        stride,
                        element_type,
                      }
                    } else {
                      PendingWriteBack::ReleaseTemp {
                        temp: dest,
                        element_type,
                      }
                    });
                } else if position == CompilePosition::MutRef {
                  state
                    .array_mut_ref_store_instructions
                    .last_mut()
                    .unwrap()
                    .push(PendingWriteBack::Raw(Instruction {
                      op: Op::HeapStore,
                      arg_positions: [heap_id_slot, index_slot, dest],
                      return_position: stride,
                    }));
                }
              }
              return Some(dest);
            }
            let inner_exp_pos =
              exp.compile_to_bytecode(position, state).unwrap();
            let element_type = self.data.unwrap_known();
            let inner_data_size = vm_stack_size(&element_type);
            let result_position = state.take_stack_slot(inner_data_size);
            let index_pos = state.without_taking(|state| {
              index_exp.compile_index_to_bytecode(state)
            });
            index_exp.emit_index_bounds_check(
              index_pos,
              fixed_index_length(&exp.data.unwrap_known()),
              state,
            );
            state.push_instruction(Instruction {
              op: Op::ArrayLookup,
              arg_positions: [inner_exp_pos, index_pos, inner_data_size],
              return_position: result_position,
            });
            if position != CompilePosition::Value {
              let mut element_fixups = HeapFixups::default();
              collect_heap_fixups(&element_type, 0, &mut element_fixups);
              if element_fixups.is_empty() {
                if position == CompilePosition::MutRef {
                  state
                    .array_mut_ref_store_instructions
                    .last_mut()
                    .unwrap()
                    .push(PendingWriteBack::Raw(Instruction {
                      op: Op::ArrayStore,
                      arg_positions: [
                        result_position,
                        index_pos,
                        inner_data_size,
                      ],
                      return_position: inner_exp_pos,
                    }));
                }
              } else {
                // The temp must OWN its snapshot ids — a borrow could be
                // freed by a mutation of the array between this lookup
                // and the enclosing call (strict left-to-right argument
                // evaluation makes that expressible).
                state.emit_heap_fixups(
                  &element_fixups,
                  Op::HeapPromote,
                  result_position,
                  &mut None,
                );
                state
                  .array_mut_ref_store_instructions
                  .last_mut()
                  .unwrap()
                  .push(if position == CompilePosition::MutRef {
                    PendingWriteBack::FixedArray {
                      base_slot: inner_exp_pos,
                      index_slot: index_pos,
                      temp: result_position,
                      element_size: inner_data_size,
                      element_type,
                    }
                  } else {
                    PendingWriteBack::ReleaseTemp {
                      temp: result_position,
                      element_type,
                    }
                  });
              }
            }
            Some(result_position)
          }
          Accessor::Field(field_name) => {
            // A field of a variable checks only its own slots.
            let check_place = !mem::take(&mut state.lazy.skip_place_check);
            state.lazy.skip_place_check = matches!(
              exp.kind,
              ExpKind::Name(_) | ExpKind::Access(Accessor::Field(_), _)
            );
            let inner_exp_pos =
              exp.compile_to_bytecode(position, state).unwrap();
            state.lazy.skip_place_check = false;
            let Type::Struct(s) = exp.data.unwrap_known() else {
              panic!()
            };
            let mut offset = 0u16;
            for field in s.fields.iter() {
              if field.name == *field_name {
                break;
              }
              offset += vm_stack_size(&field.field_type.unwrap_known());
            }
            if check_place && !state.lazy.locations.is_empty() {
              state.emit_location_checks(
                inner_exp_pos + offset,
                vm_stack_size(&self.data.unwrap_known()),
              );
            }
            Some(inner_exp_pos + offset)
          }
          Accessor::Swizzle(swizzle_fields) => {
            // For swizzles we just copy the values to a new location so that
            // we have the resulting vector as a contiguous chunk of memory.
            // This would cause problems if there was any kind of assignment
            // into a swizzle, but that should have always been desugared away
            // by an earlier stage of the compiler
            let inner_exp_pos = exp
              .compile_to_bytecode(CompilePosition::Value, state)
              .unwrap();
            let inner_data_size = self
              .data
              .unwrap_known()
              .flat_data_size_in_u32s(&self.source_trace)
              .unwrap() as u16;
            let result_position = state.take_stack_slot(inner_data_size);
            for (i, field) in swizzle_fields.iter().enumerate() {
              state.push_instruction(Instruction {
                op: Op::Move,
                arg_positions: [inner_exp_pos + field.index() as u16, 1, 0],
                return_position: result_position + i as u16,
              });
            }
            Some(result_position)
          }
        }
      }
      StringLiteral(text) => {
        // A string literal in value position materializes a fresh string
        // cell each execution. Literals consumed as compile-time
        // configuration (print fast paths, key queries, file paths) are
        // intercepted by their builtins before reaching this arm.
        let string = state.host_string_index(&text.to_string());
        let result = state.take_stack_slot(1);
        state.push_instruction(Instruction {
          op: Op::StrConst,
          arg_positions: [string, 0, 0],
          return_position: result,
        });
        Some(result)
      }
      Discard => panic!("bytecode vm can't handle discard statements"),
      // A unitlike value of a type that isn't `()` (an empty struct, say)
      // is still a value: it has a place, holding no words.
      Unit if self.data.with_known(|t| *t != Type::Unit) => {
        Some(state.take_stack_slot(0))
      }
      Uninitialized | Wildcard | Unit => None,
    }
  }
}

/// The VM word offset and size of the field at `path` within a value of
/// type `t` (closures laid out as their scopes), when it has one.
fn vm_path_slots(t: &Type, path: &[Arc<str>]) -> Option<(u16, u16)> {
  let Some((field, rest)) = path.split_first() else {
    return Some((0, vm_stack_size(t)));
  };
  let Type::Struct(s) = t.closure_data_type().unwrap_or_else(|| t.clone())
  else {
    return None;
  };
  let mut offset = 0;
  for struct_field in s.fields.iter() {
    let field_type = struct_field.field_type.unwrap_known();
    if &struct_field.name == field {
      let (inner_offset, size) = vm_path_slots(&field_type, rest)?;
      return Some((offset + inner_offset, size));
    }
    offset += vm_stack_size(&field_type);
  }
  None
}

/// The VM word offset of the field at `path` within a value of type `t`
/// (closures laid out as their scopes).
fn vm_path_offset(t: &Type, path: &[Arc<str>]) -> u16 {
  let Some((field, rest)) = path.split_first() else {
    return 0;
  };
  let Type::Struct(s) = t.closure_data_type().unwrap_or_else(|| t.clone())
  else {
    panic!("a split path runs through a non-struct type")
  };
  let mut offset = 0;
  for struct_field in s.fields.iter() {
    let field_type = struct_field.field_type.unwrap_known();
    if &struct_field.name == field {
      return offset + vm_path_offset(&field_type, rest);
    }
    offset += vm_stack_size(&field_type);
  }
  panic!("split path field `{field}` not found")
}

/// The runs of VM words, as (offset, length), that a value of type `t`
/// keeps once the fields at `paths` are split out, in order: the layout
/// of the split's remaining type.
fn kept_word_runs(
  t: &Type,
  paths: &[&[Arc<str>]],
  base: u16,
  runs: &mut Vec<(u16, u16)>,
) {
  if paths.iter().any(|path| path.is_empty()) {
    return;
  }
  if paths.is_empty() {
    let length = vm_stack_size(t);
    if length > 0 {
      match runs.last_mut() {
        Some((start, run_length)) if *start + *run_length == base => {
          *run_length += length;
        }
        _ => runs.push((base, length)),
      }
    }
    return;
  }
  let Type::Struct(s) = t.closure_data_type().unwrap_or_else(|| t.clone())
  else {
    panic!("a split path runs through a non-struct type")
  };
  let mut offset = base;
  for field in s.fields.iter() {
    let field_type = field.field_type.unwrap_known();
    let nested: Vec<&[Arc<str>]> = paths
      .iter()
      .filter_map(|path| match path.split_first() {
        Some((first, rest)) if first == &field.name => Some(rest),
        _ => None,
      })
      .collect();
    kept_word_runs(&field_type, &nested, offset, runs);
    offset += vm_stack_size(&field_type);
  }
}
