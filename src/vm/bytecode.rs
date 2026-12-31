//! The bytecode VM: `Op`, `Instruction`, `Function`, `Code`,
//! `BytecodeProgram`, and the `execute()` dispatch loop. The compiler that
//! produces these instructions lives in `crate::vm::compile`.

use std::ops::Range;
use std::sync::Arc;
#[cfg(not(target_arch = "wasm32"))]
use std::time::{SystemTime, UNIX_EPOCH};

use half::f16;
use serde::{Deserialize, Serialize};

use fsexp::document::DocumentPosition;

use crate::compiler::{
  error::SourceTrace, types::Type, vars::VariableAddressSpace,
};
use crate::midi_out::{MidiMessage, MidiOutError, MidiOutKind};
use crate::parse::EaslMultiDocument;
use crate::render_settings::RenderSetting;
use crate::thread_sync::{
  AtomicOp, AtomicWords, NativeAtomicWords, ThreadSharedTable,
};
use crate::vm::exports::{Export, ExportPlan};

// Public for easl's own integration tests, not a stable API.
#[doc(hidden)]
#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize)]
pub enum Op {
  // Control & memory
  Move,
  InvokeFunction,
  Return,
  Constant,
  JumpWhen,
  JumpWhenNot,
  Jump,

  // Arithmetic
  PlusF32,
  PlusI32,
  PlusU32,
  MinusF32,
  MinusI32,
  MinusU32,
  MultiplyF32,
  MultiplyI32,
  MultiplyU32,
  DivideF32,
  DivideI32,
  DivideU32,
  RemainderF32,
  RemainderI32,
  RemainderU32,
  NegateF32,
  NegateI32,

  // Comparisons
  IsEqualU32,
  IsEqualBool,
  IsEqualF32,
  IsNotEqualU32,
  IsNotEqualBool,
  IsNotEqualF32,
  GreaterThanU32,
  GreaterThanI32,
  GreaterThanF32,
  GreaterEqualU32,
  GreaterEqualI32,
  GreaterEqualF32,
  LessThanU32,
  LessThanI32,
  LessThanF32,
  LessEqualU32,
  LessEqualI32,
  LessEqualF32,

  // Logical
  LogicalAnd,
  LogicalOr,
  LogicalNot,

  // Bit ops (treat as u32; for i32 the bit pattern is identical)
  BitAnd,
  BitOr,
  BitXor,
  BitNot,
  ShiftLeft,
  ShiftRightU32,
  ShiftRightI32,
  CountOneBits,
  CountLeadingZeros,
  CountTrailingZeros,
  ReverseBits,
  FirstLeadingBitU32,
  FirstLeadingBitI32,
  FirstTrailingBit,
  ExtractBitsU32,
  ExtractBitsI32,
  InsertBits,

  // f32 unary math
  Acos,
  Cos,
  Sin,
  Tan,
  Atan,
  Asin,
  Floor,
  Ceil,
  Round,
  Trunc,
  Fract,
  Exp,
  Exp2,
  Log,
  Log2,
  Sinh,
  Cosh,
  Tanh,
  Asinh,
  Atanh,
  Acosh,
  Sqrt,
  InvSqrt,
  AbsF32,
  AbsI32,
  SignF32,
  SignI32,
  Saturate,
  Degrees,
  Radians,

  // f32 binary math
  Pow,
  Atan2,
  Step,
  MinF32,
  MinI32,
  MinU32,
  MaxF32,
  MaxI32,
  MaxU32,
  Ldexp,

  // f32 ternary math
  Fma,
  Smoothstep,
  Mix,
  ClampF32,
  ClampI32,
  ClampU32,

  // Type conversions
  U32ToF32,
  I32ToF32,
  F32ToU32,
  F32ToI32,
  U32ToI32,
  I32ToU32,
  U32ToBool,
  I32ToBool,
  F32ToBool,
  BoolToU32,
  BoolToI32,
  BoolToF32,

  // Array access
  ArrayLookup,
  ArrayStore,
  /// Traps unless the index in slot `arg_positions[0]` is below the
  /// length `arg_positions[1]` (an immediate): guards `ArrayLookup` on a
  /// fixed-size array, vector, or matrix.
  CheckIndex,
  /// Traps if the `i32` index in slot `arg_positions[0]` is negative.
  CheckNonNegativeIndex,

  // Dynamic (runtime-sized) global array access. These operate on
  // `BytecodeProgram::dyn_memory` — flat per-global word buffers living
  // outside the u16-addressed stack — with the memory region resolved at
  // compile time (`arg_positions[0]`) and the element index at runtime.
  // Element indices are bounds-checked (unlike stack ops, whose indices the
  // compiler guarantees).
  /// args: [memory, stride, _] → return_position: element count as u32
  DynLen,
  /// args: [memory, index_slot, stride] → return_position: element dest
  DynLoad,
  /// args: [memory, index_slot, src_slot]; return_position holds the stride
  DynStore,
  /// Moves element `index` of a dynamic region out into the dest, leaving
  /// an empty element (a null cell, or zeroed words) in its place, so the
  /// dest holds the element's only share and mutating it copies nothing.
  /// For elements involving heap values in a mutable place whose root
  /// nothing reads until `DynPut` puts it back (see `take_elements` in
  /// vm/compile.rs). args: [memory, index_slot, stride] → return_position:
  /// dest. A stride of 0 means the element is a heap value (a cell); the
  /// dest is then its heap id.
  DynTake,
  /// Moves the dest of a `DynTake` back into its element, leaving the
  /// source slots zeroed (they no longer own anything). args: [memory,
  /// index_slot, src_slot]; return_position holds the stride (0 for a heap
  /// value).
  DynPut,
  /// `(= arr (zeroed-array n))`: args [memory, len_slot, _]. Keeps the
  /// region in the lazily-zeroed state — no allocation until an element is
  /// written, and GPU uploads of the zeroed state stay `BufferUpload::Clear`
  DynResize,
  /// `(= arr (into-dynamic-array fixed))`: args [memory, src_slot, count];
  /// return_position holds the stride
  DynAssignFromSlots,

  // First-class dynamic-array *values*: one-word heap ids into
  // `BytecodeProgram::heap` (Arc'd cells, value semantics via
  // copy-on-write). Heap ids occupy exactly one stack slot everywhere —
  // locals, args, returns, struct/enum/scope fields — while dynamic
  // *globals* keep the region system above. Reclamation is
  // drop-on-overwrite: each op that writes a heap id into its statically
  // fixed destination slot releases the slot's previous cell first, so
  // a creation site retains at most one live cell. Copies (`HeapCopy`)
  // allocate a fresh id sharing the cell's payload via `Arc::clone`;
  // mutation goes through `Arc::make_mut`, cloning only when shared —
  // which is what makes value semantics hold: a bound copy keeps
  // observing the payload it was bound to even if the source is later
  // mutated. Heap-id words embedded in aggregates (struct/enum/scope
  // data) and handed out by plain `Move`s are *borrows*: they share the
  // owner's id without owning it, and stay valid until the owning
  // site next re-executes.
  /// args: [src_id_slot, _, _] → element count (0 for a null id)
  HeapLen,
  /// args: [id_slot, _, _] → 1 when the id is non-null and its cell has
  /// exactly one live share (this table entry), else 0. The branch
  /// condition for the compile-time-emitted ensure-unique / element-
  /// release sequences around containers whose flat element words embed
  /// heap ids (see "emit_embedding_element_store" in vm/compile.rs).
  HeapUnique,
  /// args: [id_slot, index_slot, stride] → element dest
  HeapLoad,
  /// args: [id_slot, index_slot, src_slot]; return_position = stride
  HeapStore,
  /// `DynTake` for an element of a heap cell (made unique first, which only
  /// copies its element words or child shares when it's shared). args:
  /// [id_slot, index_slot, stride] → return_position: dest.
  HeapTake,
  /// `DynPut` for an element of a heap cell. args: [id_slot, index_slot,
  /// src_slot]; return_position holds the stride.
  HeapPut,
  /// `(into-dynamic-array fixed)` as a value: args [src_slot, count,
  /// stride] → dest id slot
  HeapFromSlots,
  /// `(into-dynamic-array fixed)` when the element type is itself
  /// heap-backed: the `count` slots starting at `src_slot` hold heap ids,
  /// and the new cell owns `Arc` clones of their cells (`Cells` payload):
  /// args [src_slot, count, _] → dest id slot
  HeapFromSlotsCells,
  /// `(zeroed-array n)` as a value: args [len_slot, stride, _] → dest
  HeapZeroed,
  /// `(zeroed-array n)` when the element type is heap-backed: a `Cells`
  /// payload of `n` empty (`None`) children: args [len_slot, _, _] → dest
  HeapZeroedCells,
  /// `(push arr value)` — a fresh cell with `value` appended. `stride` 0
  /// marks a heap-backed element type: the value slot holds a heap id
  /// and the new cell owns an `Arc` share of its cell. Embedded heap ids
  /// in flat element words are *borrowed* copies — the compiler follows
  /// with a re-own loop, as after `HeapFromSlots`: args [arr_id_slot,
  /// value_slot, stride] → dest id slot
  HeapPush,
  /// `(insert arr index value)` — a fresh cell with `value` inserted at
  /// `index` (valid up to and including the length; out of range
  /// panics). The compiler stages the index word and the value words
  /// contiguously: args [arr_id_slot, block_slot, stride] where
  /// `block_slot` holds the index followed by the value (one id word
  /// when `stride` is 0, marking heap-backed elements) → dest id slot
  HeapInsert,
  /// `(remove arr index)` — a fresh cell with the element at `index`
  /// removed (out of range panics). `stride` 0 marks heap-backed
  /// elements: args [arr_id_slot, index_slot, stride] → dest id slot
  HeapRemove,
  /// `(concat a b)` — a fresh cell holding `a`'s elements followed by
  /// `b`'s. `stride` 0 marks a heap-backed element type (the cells hold
  /// heap ids and the new cell owns `Arc` shares of both sources');
  /// embedded heap ids in flat element words are borrowed and the
  /// compiler follows with a whole-result re-own loop, as after
  /// `HeapFromSlots`. Two flat `Zeroed` sources stay lazily zeroed: args
  /// [a_id_slot, b_id_slot, stride] → dest id slot
  HeapConcat,
  /// `(reverse arr)` — a fresh cell with `arr`'s elements in reverse
  /// order. `stride` 0 marks heap-backed elements (the new `Cells` own
  /// `Arc` shares of the source's); flat embedded heap ids are borrowed
  /// and the compiler follows with a whole-result re-own loop. A flat
  /// `Zeroed` source stays lazily zeroed (reversal of zeros is a no-op):
  /// args [arr_id_slot, _, stride] → dest id slot
  HeapReverse,
  /// A fresh array of the elements from `start` up to `end`, each clamped
  /// to the array's length: args [array_id_slot, range_slot, stride, with
  /// 0 meaning heap elements] → dest id slot, `range_slot` holding `start`
  /// and the slot after it `end`.
  HeapSubarray,
  /// Fresh id sharing `src`'s payload (value-semantics copy; O(1)):
  /// args [src_id_slot, _, _] → dest id slot
  HeapCopy,
  /// Frees the cell owned by the heap id in the slot (if any) and zeroes
  /// the slot. Emitted before a bulk `Move` copies an aggregate over a
  /// destination whose embedded heap-field slots hold the previous
  /// execution's owned ids — the Move would otherwise clobber them
  /// without release: args [_, _, _] → slot
  HeapRelease,
  /// Promotes a *borrowed* heap id, in place: replaces the id in the slot
  /// with a fresh id sharing the same payload (O(1) Arc clone). No
  /// release — the old id in the slot belongs to the copy's source, which
  /// still owns it. Emitted after a bulk `Move` of an aggregate with
  /// embedded heap fields, so the destination owns its ids rather than
  /// borrowing the source's (which dangle when the source site
  /// re-executes): args [_, _, _] → slot
  HeapPromote,
  /// Deep-copies a dynamic *global*'s region into a fresh cell: args
  /// [region, stride, _] → dest id slot
  HeapFromRegion,
  /// Copies a heap cell's payload words into a dynamic global's region
  /// (whole-array assignment to a global): args [region, src_id_slot,
  /// _]
  RegionFromHeap,

  // Runtime strings are heap cells too: one char codepoint per word
  // (stride 1), so `HeapLen`/`HeapCopy` and the drop-on-overwrite
  // discipline apply to them unchanged.
  /// Materialize the string literal `host_strings[arg0]` as a fresh
  /// cell: args [string_index, _, _] → dest id slot
  StrConst,
  /// args: [a_id_slot, b_id_slot, _] → dest id slot
  StrConcat,
  /// `(substr s start end)` — char indices, exclusive end; out-of-range
  /// indices clamp to the string (start >= end yields the empty
  /// string): args [s_id_slot, start_slot, end_slot] → dest id slot
  StrSubstr,
  /// The one-character string at a character index, trapping past the end:
  /// args [id_slot, index_slot, _] → dest id slot
  StrGetChar,
  /// A string of an array's codepoints, each word that isn't a Unicode
  /// scalar value becoming U+FFFD: args [array_id_slot, _, _] → dest id
  /// slot. The other direction is `HeapCopy`: a string's cell already is a
  /// flat `[u32]`.
  StrFromCodepoints,
  /// Content equality: args [a_id_slot, b_id_slot, _] → dest (bool)
  StrEq,

  /// Marks the thread-shared global `Code::shared_vars[arg_positions[0]]`
  /// as written since this thread's last publish boundary. Emitted after
  /// applications whose write set touches a shared global, in both
  /// compilation modes; a single store, so cheap enough for the audio
  /// hot path.
  MarkSharedDirty,

  /// The atomics shared between threads (`SharedVarInfo::atomic`) live in
  /// shared words, not in replicas. For these ops, `arg_positions[0]` is
  /// the var's index into `Code::shared_vars`.
  ///
  /// Loads the var's shared words into its slots (before a read).
  SharedAtomicLoad,
  /// Stores the words of the var's slots that changed since its last
  /// load or store into its shared words (after a write), so a write to
  /// one element doesn't overwrite another thread's update to another.
  SharedAtomicStore,
  /// The atomic ops on one shared word: arg 1 is a slot holding the word's
  /// offset into the var (wrapped to its length), arg 2 the operand's
  /// slot; the word's previous value goes to `return_position`.
  /// `SharedAtomicLoadWord` takes no operand, `SharedAtomicStoreWord`
  /// returns nothing.
  SharedAtomicLoadWord,
  SharedAtomicStoreWord,
  SharedAtomicExchange,
  SharedAtomicAdd,
  SharedAtomicSub,
  SharedAtomicMaxU32,
  SharedAtomicMaxI32,
  SharedAtomicMinU32,
  SharedAtomicMinI32,
  SharedAtomicAnd,
  SharedAtomicOr,
  SharedAtomicXor,

  /// Marks host binding `arg_positions[0]` as possibly newer on the GPU
  /// than on the CPU. Emitted after each dispatch for every binding it
  /// writes (CPU-runtime mode only).
  MarkGpuNewer,
  /// Makes sure CPU code is about to read host binding `arg_positions[0]`'s
  /// current value: when the binding is marked GPU-newer, clears the mark
  /// and runs host op `arg_positions[1]` (its `CheckGpuToCpu`), which reads
  /// it back. Unmarked, it's one load and branch, so it can guard every
  /// read (CPU-runtime mode only).
  CheckGpuRead,
  /// Makes sure CPU code is about to touch deferred location
  /// `arg_positions[0]`'s current value: when a dispatch's copy-back into
  /// it is deferred (`Op::Defer`), clears the deferral and runs its copy-back
  /// function, which reads the capture's global back (CPU-runtime mode
  /// only). Undeferred, it's one load and branch.
  ResolveDeferred,
  /// Drops deferred location `arg_positions[0]`'s deferral without copying
  /// anything: its storage is about to get a new value.
  DropDeferred,
  /// Runs the deferred copy-back holding capture global owner
  /// `arg_positions[0]`, if any (as `ResolveDeferred` would for its
  /// location): the global is about to get another value.
  ResolveOwner,
  /// Defers copy-back `arg_positions[0]` (`Code::deferred_copy_backs`): its
  /// location's newest value is now in its capture's global.
  Defer,
  /// Jumps to instruction `arg_positions[1] << 16 | arg_positions[2]` when
  /// copy-back `arg_positions[0]` is the one deferred at its location: its
  /// capture's global already holds the location's value.
  JumpWhenDeferredAs,
  /// Writes the host binding of the capture global holding deferred
  /// location `arg_positions[0]`'s value, plus one, into slot
  /// `return_position`, or 0 when the location holds its current value
  /// (or its global has no binding).
  DeferredOwnerBinding,

  // Data packing (multi-slot operands start at arg_positions[0]; the slots
  // they span are covered by Code::min_stack_size)
  PackSnorm4x8,
  UnpackSnorm4x8,
  PackUnorm4x8,
  UnpackUnorm4x8,
  PackSnorm2x16,
  UnpackSnorm2x16,
  PackUnorm2x16,
  UnpackUnorm2x16,
  Pack4xU8,
  Unpack4xU8,
  Pack4xI8,
  Unpack4xI8,
  Pack4xI8Clamp,
  Pack4xU8Clamp,
  Pack2x16Float,
  Unpack2x16Float,
  Dot4U8Packed,
  Dot4I8Packed,

  // `(audio-time period)`: the period's slot is `arg_positions[0]`; the
  // sample count and rate are the program's own (`audio_samples`,
  // `audio_rate`). See `looped_audio_time`.
  LoopedAudioTime,
  // Audio input, read from the program's `audio_input` (the current
  // frame, which the audio driver selects before every sample):
  // `(audio-input)`, the frame's downmix; `(audio-input channel)`, the
  // channel's sample (the channel's slot is `arg_positions[0]`), a trap
  // when the input has no such channel; `(audio-input-channel-count)`.
  AudioInputMix,
  AudioInputChannel,
  AudioInputChannelCount,

  // MIDI output, in both modes: builds the message of kind
  // `MidiOutKind::from_u16(return_position)` (an immediate) from the
  // three operand slots, then hands it to the host — the IO manager on the
  // CPU, the audio driver's batch on the audio thread. A message that
  // can't be built traps.
  SendMidi,
  // `(reset-audio-time)`, in both modes: the host restarts the audio clock
  // (`VmHost::reset_audio_time`). No operands.
  ResetAudioTime,
  // `(input-sample-rate)` / `(output-sample-rate)`, in both modes: the
  // host's (`VmHost::input_sample_rate`/`output_sample_rate`), written to
  // `return_position`.
  InputSampleRate,
  OutputSampleRate,
  // `(unix-time)`, in both modes: the host's clock (`VmHost::unix_time`),
  // its seconds written to `return_position`.
  UnixTime,
  // `(precise-unix-time)`, in both modes: the host's clock, its seconds
  // and nanoseconds written to `return_position` and the slot after it.
  PreciseUnixTime,

  // Host interface (CPU-runtime mode only; never emitted for audio).
  // `arg_positions[0]` indexes `Code::host_ops`. Everything the CPU
  // orchestration layer needs (print, GPU dispatch, sync checks, dynamic
  // arrays, window queries) goes through this single opcode so the dispatch
  // loop stays small and the audio hot path is untouched.
  HostCall,
}

impl Op {
  /// The opcode applying `op` to a shared atomic word.
  pub(crate) fn shared_atomic(op: AtomicOp) -> Self {
    match op {
      AtomicOp::Load => Op::SharedAtomicLoadWord,
      AtomicOp::Store => Op::SharedAtomicStoreWord,
      AtomicOp::Exchange => Op::SharedAtomicExchange,
      AtomicOp::Add => Op::SharedAtomicAdd,
      AtomicOp::Sub => Op::SharedAtomicSub,
      AtomicOp::MaxU32 => Op::SharedAtomicMaxU32,
      AtomicOp::MaxI32 => Op::SharedAtomicMaxI32,
      AtomicOp::MinU32 => Op::SharedAtomicMinU32,
      AtomicOp::MinI32 => Op::SharedAtomicMinI32,
      AtomicOp::And => Op::SharedAtomicAnd,
      AtomicOp::Or => Op::SharedAtomicOr,
      AtomicOp::Xor => Op::SharedAtomicXor,
    }
  }
  /// The inverse of [`Op::shared_atomic`].
  fn as_shared_atomic(self) -> AtomicOp {
    match self {
      Op::SharedAtomicLoadWord => AtomicOp::Load,
      Op::SharedAtomicStoreWord => AtomicOp::Store,
      Op::SharedAtomicExchange => AtomicOp::Exchange,
      Op::SharedAtomicAdd => AtomicOp::Add,
      Op::SharedAtomicSub => AtomicOp::Sub,
      Op::SharedAtomicMaxU32 => AtomicOp::MaxU32,
      Op::SharedAtomicMaxI32 => AtomicOp::MaxI32,
      Op::SharedAtomicMinU32 => AtomicOp::MinU32,
      Op::SharedAtomicMinI32 => AtomicOp::MinI32,
      Op::SharedAtomicAnd => AtomicOp::And,
      Op::SharedAtomicOr => AtomicOp::Or,
      Op::SharedAtomicXor => AtomicOp::Xor,
      other => unreachable!("{other:?} isn't a shared atomic op"),
    }
  }
}

#[derive(Debug, Clone, Copy, Serialize, Deserialize)]
pub struct Instruction {
  pub op: Op,
  pub(crate) arg_positions: [u16; 3],
  pub return_position: u16,
}

// SAFETY (for every unchecked stack access in an instruction's execution):
// the stack has more slots than any instruction's `max_touched_index`, which
// covers every slot it reads or writes, since `without_initializing` sizes it
// from them after `Code::validate` has bounded them.
impl Instruction {
  fn f32_unary(&self, stack: &mut [u32], f: impl Fn(f32) -> f32) {
    unsafe {
      *stack.get_unchecked_mut(self.return_position as usize) = f(
        f32::from_bits(*stack.get_unchecked(self.arg_positions[0] as usize)),
      )
      .to_bits();
    }
  }
  fn f32_binary(&self, stack: &mut [u32], f: impl Fn(f32, f32) -> f32) {
    unsafe {
      *stack.get_unchecked_mut(self.return_position as usize) = f(
        f32::from_bits(*stack.get_unchecked(self.arg_positions[0] as usize)),
        f32::from_bits(*stack.get_unchecked(self.arg_positions[1] as usize)),
      )
      .to_bits();
    }
  }
  fn f32_ternary(&self, stack: &mut [u32], f: impl Fn(f32, f32, f32) -> f32) {
    unsafe {
      *stack.get_unchecked_mut(self.return_position as usize) = f(
        f32::from_bits(*stack.get_unchecked(self.arg_positions[0] as usize)),
        f32::from_bits(*stack.get_unchecked(self.arg_positions[1] as usize)),
        f32::from_bits(*stack.get_unchecked(self.arg_positions[2] as usize)),
      )
      .to_bits();
    }
  }
  fn i32_unary(&self, stack: &mut [u32], f: impl Fn(i32) -> i32) {
    unsafe {
      *stack.get_unchecked_mut(self.return_position as usize) =
        f((*stack.get_unchecked(self.arg_positions[0] as usize)) as i32) as u32;
    }
  }
  fn i32_binary(&self, stack: &mut [u32], f: impl Fn(i32, i32) -> i32) {
    unsafe {
      *stack.get_unchecked_mut(self.return_position as usize) = f(
        (*stack.get_unchecked(self.arg_positions[0] as usize)) as i32,
        (*stack.get_unchecked(self.arg_positions[1] as usize)) as i32,
      ) as u32;
    }
  }
  fn i32_ternary(&self, stack: &mut [u32], f: impl Fn(i32, i32, i32) -> i32) {
    unsafe {
      *stack.get_unchecked_mut(self.return_position as usize) = f(
        (*stack.get_unchecked(self.arg_positions[0] as usize)) as i32,
        (*stack.get_unchecked(self.arg_positions[1] as usize)) as i32,
        (*stack.get_unchecked(self.arg_positions[2] as usize)) as i32,
      ) as u32;
    }
  }
  fn u32_unary(&self, stack: &mut [u32], f: impl Fn(u32) -> u32) {
    unsafe {
      *stack.get_unchecked_mut(self.return_position as usize) =
        f(*stack.get_unchecked(self.arg_positions[0] as usize));
    }
  }
  /// The word at the second operand's position.
  fn second_operand(&self, stack: &[u32]) -> u32 {
    unsafe { *stack.get_unchecked(self.arg_positions[1] as usize) }
  }
  /// The word at the third operand's position.
  fn third_operand(&self, stack: &[u32]) -> u32 {
    unsafe { *stack.get_unchecked(self.arg_positions[2] as usize) }
  }
  fn u32_binary(&self, stack: &mut [u32], f: impl Fn(u32, u32) -> u32) {
    unsafe {
      *stack.get_unchecked_mut(self.return_position as usize) = f(
        *stack.get_unchecked(self.arg_positions[0] as usize),
        *stack.get_unchecked(self.arg_positions[1] as usize),
      );
    }
  }
  fn u32_ternary(&self, stack: &mut [u32], f: impl Fn(u32, u32, u32) -> u32) {
    unsafe {
      *stack.get_unchecked_mut(self.return_position as usize) = f(
        *stack.get_unchecked(self.arg_positions[0] as usize),
        *stack.get_unchecked(self.arg_positions[1] as usize),
        *stack.get_unchecked(self.arg_positions[2] as usize),
      );
    }
  }
  fn f32_cmp(&self, stack: &mut [u32], f: impl Fn(f32, f32) -> bool) {
    unsafe {
      *stack.get_unchecked_mut(self.return_position as usize) = f(
        f32::from_bits(*stack.get_unchecked(self.arg_positions[0] as usize)),
        f32::from_bits(*stack.get_unchecked(self.arg_positions[1] as usize)),
      ) as u32;
    }
  }
  fn i32_cmp(&self, stack: &mut [u32], f: impl Fn(i32, i32) -> bool) {
    unsafe {
      *stack.get_unchecked_mut(self.return_position as usize) = f(
        (*stack.get_unchecked(self.arg_positions[0] as usize)) as i32,
        (*stack.get_unchecked(self.arg_positions[1] as usize)) as i32,
      ) as u32;
    }
  }
  fn u32_cmp(&self, stack: &mut [u32], f: impl Fn(u32, u32) -> bool) {
    unsafe {
      *stack.get_unchecked_mut(self.return_position as usize) = f(
        *stack.get_unchecked(self.arg_positions[0] as usize),
        *stack.get_unchecked(self.arg_positions[1] as usize),
      ) as u32;
    }
  }
  /// The highest stack slot this instruction can touch, given its operands
  /// (a slot index, or 0 when it touches none). The stack is sized from it
  /// (`BytecodeProgram::without_initializing`), which is what makes the
  /// unchecked slot accesses in `execute_with_host` sound, so it must cover
  /// every slot an op reads or writes. Computed in `u64`, where no operands
  /// can overflow it.
  fn max_touched_index(&self) -> u64 {
    let [a0, a1, a2] = self.arg_positions.map(u64::from);
    let r = u64::from(self.return_position);
    match self.op {
      // HostCall operands are metadata-table indices, not slots; the slots
      // host ops touch are covered by `Code::min_stack_size`.
      Op::InvokeFunction
      | Op::Return
      | Op::Jump
      | Op::HostCall
      | Op::ResetAudioTime => 0,
      // The length operand is an immediate.
      Op::CheckIndex | Op::CheckNonNegativeIndex => a0,
      Op::Constant => r,
      Op::Move => {
        if a1 == 0 {
          0
        } else {
          r.max(a0) + a1 - 1
        }
      }
      // Copies span `inner_data_size` (arg 2) slots; the array element's own
      // slots depend on a runtime index, so those ops check them as they
      // run.
      Op::ArrayLookup => (r + a2.saturating_sub(1)).max(a0).max(a1),
      Op::ArrayStore => (a0 + a2.saturating_sub(1)).max(r).max(a1),
      // Packing reads, and unpacking writes, consecutive slots.
      Op::PackSnorm4x8
      | Op::PackUnorm4x8
      | Op::Pack4xU8
      | Op::Pack4xI8
      | Op::Pack4xI8Clamp
      | Op::Pack4xU8Clamp => r.max(a0 + 3),
      Op::PackSnorm2x16 | Op::PackUnorm2x16 | Op::Pack2x16Float => {
        r.max(a0 + 1)
      }
      Op::UnpackSnorm4x8
      | Op::UnpackUnorm4x8
      | Op::Unpack4xU8
      | Op::Unpack4xI8 => (r + 3).max(a0),
      Op::UnpackSnorm2x16 | Op::UnpackUnorm2x16 | Op::Unpack2x16Float => {
        (r + 1).max(a0)
      }
      // arg_positions[0] is a dyn-memory region index, not a slot; stride
      // and count operands aren't slots either.
      Op::DynLen => r,
      Op::DynLoad => {
        // dest spans stride slots
        (r + a2.saturating_sub(1)).max(a1)
      }
      Op::DynStore => {
        // src spans stride (held in return_position) slots
        (a2 + r.saturating_sub(1)).max(a1)
      }
      Op::DynTake => (r + a2.max(1) - 1).max(a1),
      Op::DynPut => (a2 + r.max(1) - 1).max(a1),
      Op::HeapTake => (r + a2.max(1) - 1).max(a0).max(a1),
      Op::HeapPut => (a2 + r.max(1) - 1).max(a0).max(a1),
      Op::DynResize => a1,
      Op::MarkSharedDirty | Op::MarkGpuNewer | Op::CheckGpuRead => 0,
      // Operands are deferral-table indices (and a jump target).
      Op::ResolveDeferred
      | Op::DropDeferred
      | Op::ResolveOwner
      | Op::Defer
      | Op::JumpWhenDeferredAs => 0,
      Op::DeferredOwnerBinding => r,
      Op::LoopedAudioTime | Op::AudioInputChannel => a0.max(r),
      Op::AudioInputMix
      | Op::AudioInputChannelCount
      | Op::InputSampleRate
      | Op::OutputSampleRate
      | Op::UnixTime => r,
      Op::PreciseUnixTime => r + 1,
      // The message kind in `return_position` is an immediate.
      Op::SendMidi => a0.max(a1).max(a2),
      // The var's slots are a global's, covered by the globals' range.
      Op::SharedAtomicLoad | Op::SharedAtomicStore => 0,
      Op::SharedAtomicLoadWord => r.max(a1),
      Op::SharedAtomicStoreWord => a1.max(a2),
      Op::SharedAtomicExchange
      | Op::SharedAtomicAdd
      | Op::SharedAtomicSub
      | Op::SharedAtomicMaxU32
      | Op::SharedAtomicMaxI32
      | Op::SharedAtomicMinU32
      | Op::SharedAtomicMinI32
      | Op::SharedAtomicAnd
      | Op::SharedAtomicOr
      | Op::SharedAtomicXor => r.max(a1).max(a2),
      Op::HeapLen | Op::HeapCopy => r.max(a0),
      Op::HeapRelease | Op::HeapPromote => r,
      Op::HeapLoad => {
        // dest spans stride (arg 2) slots
        (r + a2.saturating_sub(1)).max(a0).max(a1)
      }
      Op::HeapStore => {
        // src spans stride (held in return_position) slots
        (a2 + r.saturating_sub(1)).max(a0).max(a1)
      }
      Op::HeapFromSlots => {
        // src spans count (arg 1) * stride (arg 2) slots
        r.max(a0 + (a1 * a2).saturating_sub(1))
      }
      Op::HeapPush => r.max(a0).max(a1 + a2.max(1) - 1),
      Op::HeapInsert => r.max(a0).max(a1 + a2.max(1)),
      Op::HeapRemove => r.max(a0).max(a1),
      Op::HeapConcat => r.max(a0).max(a1),
      Op::HeapReverse => r.max(a0),
      // arg 2 is a stride, and the range spans two slots
      Op::HeapSubarray => r.max(a0).max(a1 + 1),
      Op::HeapZeroed | Op::HeapZeroedCells => r.max(a0),
      Op::HeapFromSlotsCells => r.max(a0 + a1.saturating_sub(1)),
      // arg 0 is a region id, not a slot
      Op::HeapFromRegion => r,
      // arg 0 is a host_strings index, not a slot
      Op::StrConst => r,
      Op::RegionFromHeap => a1,
      Op::DynAssignFromSlots => {
        // src spans count (arg 2) * stride (return_position) slots
        a1 + (a2 * r).saturating_sub(1)
      }
      Op::JumpWhen | Op::JumpWhenNot => a0,
      _ => r.max(a0).max(a1).max(a2),
    }
  }
}

#[derive(Serialize, Deserialize, Clone)]
pub struct Function {
  pub(crate) instructions: Range<u32>,
  pub return_position: u16,
  /// Total stack words occupied by the function's arguments. Lets drivers
  /// that write args generically — e.g. the audio driver's optional `t` —
  /// know how many the function actually takes.
  pub(crate) arg_words: u16,
  /// Slot of the function's first argument. Args follow the reserved
  /// return slot(s) at the start of the frame, so this is NOT
  /// `return_position` — the return value must never time-share a slot
  /// with an arg (a heap-typed arg's release-on-overwrite would misread a
  /// scalar return's bits as a heap id). Meaningless when `arg_words` is
  /// 0.
  pub first_arg_position: u16,
}

/// How the CPU-side value of a GPU-bound global is stored in the VM runtime.
#[derive(Debug, Clone, Copy, Serialize, Deserialize)]
pub(crate) enum HostBindingStorage {
  /// Fixed-size value living directly in VM stack slots.
  Slots { position: u16, size: u16 },
  /// Texture held host-side as a `Value`; VM code accesses it through host
  /// ops (textures aren't word-addressable, and only CPU-orchestration code
  /// touches them).
  Dynamic,
  /// Runtime-sized array living in `BytecodeProgram::dyn_memory[memory]` as
  /// flat words; VM code accesses it directly through the `Dyn*` opcodes.
  DynamicMemory { memory: u16 },
}

/// Where a thread-shared global lives inside one compiled program.
#[derive(Debug, Clone, Copy, Serialize, Deserialize)]
pub enum SharedVarStorage {
  Slots { position: u16, size: u16 },
  DynMemory { region: u16, stride: u16 },
}

// Public for easl's own integration tests, not a stable API.
#[doc(hidden)]
/// Compile-time record of one thread-shared global (see
/// `Program::thread_shared_globals`): its name, value layout, and storage
/// location in this program. Index-aligned with the runtime `ThreadSharedTable`'s
/// slots — the list is derived from the program once and sorted by name, so
/// indices agree across every compiled artifact.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct SharedVarInfo {
  pub name: Arc<str>,
  /// How the var's value is laid out in VM words, for the shared-variable
  /// wire encoding (see `vm::shared_sync`).
  pub layout: ValueLayout,
  /// Which participants' code can touch this var (see
  /// `thread_sync::participant`); publish/adopt work is skipped for vars
  /// whose live audience (beyond the acting participant) is empty.
  pub audience: u32,
  pub storage: SharedVarStorage,
  /// Holds atomics: lives in shared words (`ThreadSharedTable` slot's
  /// `atomic_words`) that every participant uses directly, never published
  /// or adopted. Its storage is `Slots`, a local copy loaded before reads.
  #[serde(default)]
  pub atomic: bool,
}

/// The layout of a value in VM words, as far as sharing it across threads
/// needs: where heap ids sit, and what they point to. Derived from the
/// value's type at compile time (`ValueLayout::of`), so compiled programs
/// carry no compiler types and can be serialized.
#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub enum ValueLayout {
  /// Words holding no heap ids.
  Flat { words: u32 },
  /// A String: one heap-id word.
  String,
  /// A runtime-sized array of the given elements: one heap-id word.
  DynArray(Box<ValueLayout>),
  /// A struct (or closure scope) embedding heap ids, by field.
  Struct(Vec<ValueLayout>),
  /// An enum embedding heap ids: a discriminant word, then the variant's
  /// payload, padded to `words` in total.
  Enum {
    variants: Vec<ValueLayout>,
    words: u32,
  },
  /// A fixed-size array of elements embedding heap ids.
  FixedArray {
    count: u32,
    element: Box<ValueLayout>,
  },
}

impl ValueLayout {
  /// Words the value occupies in VM slots.
  pub fn words(&self) -> u32 {
    match self {
      Self::Flat { words } | Self::Enum { words, .. } => *words,
      Self::String | Self::DynArray(_) => 1,
      Self::Struct(fields) => fields.iter().map(Self::words).sum(),
      Self::FixedArray { count, element } => count * element.words(),
    }
  }
  /// Whether the value is or embeds a heap id.
  pub(crate) fn involves_heap(&self) -> bool {
    !matches!(self, Self::Flat { .. })
  }
  /// Whether the value is itself a heap id.
  pub(crate) fn is_heap_value(&self) -> bool {
    matches!(self, Self::String | Self::DynArray(_))
  }
}

// Public for easl's own integration tests, not a stable API.
#[doc(hidden)]
/// Backing store for one runtime-sized array: flat words in the VM's
/// element layout, a lazily-zeroed state that defers allocation until the
/// first element write (so huge GPU-only buffers never materialize
/// CPU-side, and upload as `BufferUpload::Clear`), or — when the element
/// type is itself heap-backed (a runtime-sized array or String) — owned
/// child cells. `Cells` elements are `Arc`s, so element lifetimes are
/// managed by Rust: storing bumps a refcount, dropping the container (or
/// COW-cloning it via the derived `Clone`) releases/shares children
/// automatically. `None` children are the empty array/string, matching
/// the null heap id. Which variant a container uses is fixed by its
/// element type at compile time; `Zeroed` occurs only for flat elements.
#[derive(Debug, Clone)]
pub enum DynMemory {
  Zeroed { elements: u32 },
  Words(Vec<u32>),
  Cells(Vec<Option<Arc<HeapCell>>>),
}

impl DynMemory {
  pub(crate) fn len_elements(&self, stride: usize) -> u32 {
    match self {
      DynMemory::Zeroed { elements } => *elements,
      DynMemory::Words(words) => (words.len() / stride.max(1)) as u32,
      DynMemory::Cells(cells) => cells.len() as u32,
    }
  }
  /// Moves heap-value element `index` out, leaving a null cell (an empty
  /// array) in its place.
  pub(crate) fn take_cell(&mut self, index: usize) -> Option<Arc<HeapCell>> {
    match self {
      DynMemory::Cells(cells) => cells[index].take(),
      DynMemory::Zeroed { .. } => None,
      DynMemory::Words(_) => panic!("take_cell on flat dynamic memory"),
    }
  }
  /// Puts a heap-value element taken by `take_cell` back.
  pub(crate) fn put_cell(&mut self, index: usize, cell: Option<Arc<HeapCell>>) {
    if let DynMemory::Zeroed { elements } = self {
      if cell.is_none() {
        return;
      }
      *self = DynMemory::Cells(vec![None; *elements as usize]);
    }
    let DynMemory::Cells(cells) = self else {
      panic!("put_cell on flat dynamic memory")
    };
    cells[index] = cell;
  }
  /// Moves flat element `index` (`stride` words, which may embed heap ids
  /// they own) into `dest`, zeroing it here.
  pub(crate) fn take_words(
    &mut self,
    index: usize,
    stride: usize,
    dest: &mut [u32],
  ) {
    match self {
      DynMemory::Words(words) => {
        let element = &mut words[index * stride..(index + 1) * stride];
        dest.copy_from_slice(element);
        element.fill(0);
      }
      DynMemory::Zeroed { .. } => dest.fill(0),
      DynMemory::Cells(_) => panic!("take_words on cell dynamic memory"),
    }
  }
  /// Puts a flat element taken by `take_words` back.
  pub(crate) fn put_words(&mut self, index: usize, stride: usize, src: &[u32]) {
    self.words_mut(stride)[index * stride..(index + 1) * stride]
      .copy_from_slice(src);
  }
  /// The flat words, materializing the lazily-zeroed state first. Only
  /// meaningful for flat-element storage.
  pub(crate) fn words_mut(&mut self, stride: usize) -> &mut Vec<u32> {
    if let DynMemory::Zeroed { elements } = self {
      *self = DynMemory::Words(vec![0u32; *elements as usize * stride]);
    }
    let DynMemory::Words(words) = self else {
      panic!("words_mut on cell-element dynamic memory")
    };
    words
  }
}

/// Compile-time record of a top-level var the host tracks: every GPU-bound
/// global (for sync bookkeeping) and every runtime-sized global (unsized
/// arrays / textures live host-side even without a GPU binding). The name is
/// kept only for logging and sync-trace parity with the tree-walking
/// interpreter — the runtime addresses entries exclusively by table index.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub(crate) struct HostBinding {
  pub name: Arc<str>,
  pub ty: Type,
  pub storage: HostBindingStorage,
  /// `(group, binding, address_space)` when GPU-bound; `None` for plain
  /// (e.g. private) runtime-sized globals.
  pub gpu: Option<(u8, u8, VariableAddressSpace)>,
}

/// Read/write binding-index sets for one GPU dispatch site, resolved from
/// the dispatched entry point's effects at compile time.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub(crate) struct HostDispatch {
  /// Bindings the dispatched shader(s) read (including length-only reads —
  /// `arrayLength()` derives from buffer size, so uploads must count them).
  pub reads: Vec<u16>,
  /// Bindings the dispatched shader(s) write.
  pub writes: Vec<u16>,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize)]
pub(crate) enum WindowQueryKind {
  /// vec2f, 2 slots.
  Resolution,
  Time,
  DeltaTime,
  FrameIndex,
  /// vec2u, 2 slots.
  MouseCoords,
  MousePresent,
  MouseDown,
  MouseJustDown,
  MouseRightDown,
  MouseRightJustDown,
  /// vec2f, 2 slots.
  MouseDelta,
  /// vec2f, 2 slots.
  MouseScrollDelta,
  MouseCaptured,
}

/// One entry in `Code::host_ops`. All `u16` fields are either VM stack slots
/// (`*_slot`, `dest`) or indices into the `Code` metadata tables (`ty` →
/// `host_types`, string-ish fields → `host_strings`, `binding` →
/// `host_bindings`, `sets` → `host_dispatches`).
#[derive(Debug, Clone, Serialize, Deserialize)]
pub(crate) enum HostOp {
  /// Print the value starting at `slot`, of type `host_types[ty]`, with the
  /// same formatting as the tree-walking interpreter.
  Print {
    slot: u16,
    ty: u16,
  },
  /// Print a string literal.
  PrintString {
    string: u16,
  },
  /// Print a lazily-zeroed unsized array (`(print (zeroed-array n): [T])`)
  /// without materializing it; `ty` is the array type.
  PrintZeroed {
    len_slot: u16,
    ty: u16,
  },
  /// Print the host-side value of a dynamic binding.
  PrintBinding {
    binding: u16,
  },
  /// If the binding is CPUOutOfDate (GPU wrote it), flush queued compute and
  /// read it back before CPU code reads the value. Early-returns when synced.
  CheckGpuToCpu {
    binding: u16,
  },
  /// CPU code just wrote this binding; its GPU copy is now stale.
  MarkCpuWritten {
    binding: u16,
  },
  /// The binding gets the value of the binding in slot `source_slot` (its
  /// index plus one) by a copy on the GPU, made before the next GPU work
  /// that uses it: the source holds a deferred location's value.
  CopyBindingOnGpu {
    binding: u16,
    source_slot: u16,
  },
  DispatchCompute {
    entry: u16,
    sets: u16,
    /// vec3u, 3 slots.
    workgroup_slot: u16,
  },
  DispatchRender {
    vert: u16,
    frag: u16,
    sets: u16,
    /// The vertices, or the indices when `indices` is set.
    count_slot: u16,
    instance_count_slot: u16,
    /// Host bindings of the draw's index and data arrays.
    indices: Option<u16>,
    vertex_data: Option<u16>,
    instance_data: Option<u16>,
  },
  WindowQuery {
    kind: WindowQueryKind,
    dest: u16,
  },
  KeyQuery {
    just: bool,
    key: u16,
    dest: u16,
  },
  /// A key query whose key is computed at runtime (`key_slot` holds a
  /// string heap id). Literal keys use `KeyQuery`'s interned index —
  /// and, when GPU-reachable, the implicit-binding rewrite; dynamic
  /// keys are CPU-only live queries (GPU reachability is rejected by
  /// `validate_gpu_window_info`).
  KeyQueryDynamic {
    just: bool,
    key_slot: u16,
    dest: u16,
  },
  /// Suspends execution; the driver runs the window frame loop, invoking
  /// function `frame_fn` once per frame, then resumes.
  SpawnWindow {
    frame_fn: u16,
  },
  /// Suspends the current (frame) execution; the frame loop stops.
  CloseWindow,
  /// `(capture-mouse)` / `(release-mouse)`.
  SetMouseCapture {
    captured: bool,
  },
  StartAudio {
    entry: u16,
  },
  /// `(start-listening)` / `(start-listening-from device)`: begin real-time
  /// audio capture. `device_slot` is `None` for the default input device,
  /// or `Some(slot)` where `slot` holds a device-name string's heap id.
  StartListening {
    device_slot: Option<u16>,
  },
  /// `(set-audio-batch-size frames)`: `frames_slot` holds the `u32` frame
  /// count.
  SetAudioBatchSize {
    frames_slot: u16,
  },
  /// `(set-sample-rate rate)`: `rate_slot` holds the `u32` rate.
  SetSampleRate {
    rate_slot: u16,
  },
  /// `(system-entropy)`: a random `u32` from the system, written to `dest`.
  SystemEntropy {
    dest: u16,
  },
  /// `(listenable-sources)`: build a `[String]` of the available input
  /// device names (sorted) as a fresh heap cell, writing its id to `dest`.
  ListenableSources {
    dest: u16,
  },
  /// `(send-midi-sysex data)`: `data_slot` holds the `[u32]` data's heap
  /// id.
  SendMidiSysex {
    data_slot: u16,
  },
  /// `(select-midi-output name)`: `name_slot` holds the name's string heap
  /// id.
  SelectMidiOutput {
    name_slot: u16,
  },
  /// `(midi-output-ports)`: like `ListenableSources`, for MIDI output
  /// ports.
  MidiOutputPorts {
    dest: u16,
  },
  /// `(load-wav path)`: parse the WAV file at the runtime string in
  /// `path_slot` (a heap-id slot — the argument is compiled as an
  /// ordinary `String` value, so a literal, a `String` parameter threaded
  /// through helpers, or any computed string all work) and store its
  /// samples as a fresh heap cell (f32 words, stride 1), writing the
  /// cell's id to `dest` (releasing the slot's previous occupant). An
  /// ordinary value — assignment to a dynamic global goes through the
  /// generic `RegionFromHeap` path like any other runtime-sized value.
  LoadWav {
    path_slot: u16,
    dest: u16,
  },
  /// `(load-text path)`: reads the file at the runtime string in `path_slot`
  /// (a heap-id slot) into a fresh string at `dest`.
  LoadText {
    path_slot: u16,
    dest: u16,
  },
  /// `(load-words path)`: reads the file at the runtime string in
  /// `path_slot` into a fresh `[u32]` at `dest`.
  LoadWords {
    path_slot: u16,
    dest: u16,
  },
  /// `(file-size path)`: the size in bytes of the file at the path in
  /// `path_slot`.
  FileSize {
    path_slot: u16,
    dest: u16,
  },
  /// `(save-words words path)`: writes the `[u32]` in `words_slot` to the
  /// path in `path_slot`.
  SaveWords {
    words_slot: u16,
    path_slot: u16,
  },
  /// `(file-exists? path)`: whether the path in `path_slot` is a file.
  FileExists {
    path_slot: u16,
    dest: u16,
  },
  /// `(save-text text path)`: writes the runtime string in `text_slot` to
  /// the path in `path_slot`.
  SaveText {
    text_slot: u16,
    path_slot: u16,
  },
  /// `(load-wav-raw path)`: like `LoadWav`, but stores the file's raw integer
  /// samples (as `i32` bits) instead of normalized f32s.
  LoadWavRaw {
    path_slot: u16,
    dest: u16,
  },
  /// `(get-wav-sample-rate path)`: read the WAV file's sample rate and write
  /// it (as `f32` bits) to the single slot `dest`. No heap allocation.
  GetWavSampleRate {
    path_slot: u16,
    dest: u16,
  },
  /// `(save-wav path samples rate)`: write the `[f32]` heap value at
  /// `samples_slot` to the WAV file at the runtime string in `path_slot`, at
  /// the sample rate in `rate_slot` (an `f32` slot).
  SaveWav {
    path_slot: u16,
    samples_slot: u16,
    rate_slot: u16,
  },
  /// `(load-video path)`: open the video source at the runtime string in
  /// `path_slot` (a heap-id slot, like `LoadWav`), registering a host-side
  /// decoder, and write the resulting `Video` struct's three `u32` fields
  /// into the slots at `dest` (`+0` = `_source` registry index, `+1` =
  /// `_frame` = 0, `+2` = `_length` frame count). The struct is plain flat
  /// data, so it copies by value like any other struct.
  LoadVideo {
    path_slot: u16,
    dest: u16,
  },
  /// `(= texture-global (get-video-frame-texture v))`: decode the current
  /// frame of the `Video` whose `_source`/`_frame` fields sit at
  /// `video_slot` (`+0` and `+1`) and upload the pixels to the texture
  /// binding. Frame index is clamped to the source's range at decode time.
  AssignTextureFromVideoFrame {
    binding: u16,
    video_slot: u16,
  },
  /// `(= texture-global (load-image path))`, with the path a `String` at
  /// `path_slot`.
  AssignTextureFromImage {
    binding: u16,
    path_slot: u16,
  },
  /// `(= global source-global)` between host-side globals (textures and
  /// samplers).
  CopyHostGlobal {
    binding: u16,
    source: u16,
  },
  /// `(resolve-path directory path)`: the `String`s at the slots joined as
  /// paths, into a new `String` at `dest`.
  ResolvePath {
    directory_slot: u16,
    path_slot: u16,
    dest: u16,
  },
  /// `(= sampler-global (Sampler filter address))`; the enum arguments'
  /// first slots hold their discriminants.
  AssignSampler {
    binding: u16,
    filter_slot: u16,
    address_slot: u16,
  },
  /// `(= texture-global (blank-texture w h))` — 2 u32 slots at `size_slot`.
  AssignTextureBlank {
    binding: u16,
    size_slot: u16,
  },
  /// `(texture-dimensions tex)` → vec2u (2 slots) at `dest`.
  TextureDims {
    binding: u16,
    dest: u16,
  },
  SetRenderTarget {
    binding: u16,
  },
  /// `save-png`: write the texture at `binding` to the path at
  /// `host_strings[path]` as a PNG, reading it back from the GPU first if
  /// it was rendered into.
  SavePng {
    binding: u16,
    path_slot: u16,
  },
  ResetRenderTarget,
  /// A render-setting setter (`set-blend`, …), with each argument's first
  /// slot: an enum's discriminant, a bool as 0 or 1, or a `vec4f`'s four
  /// words (`RenderSetting::words_per_argument`).
  SetRenderSetting {
    setting: RenderSetting,
    slots: Vec<u16>,
  },
  ResetRenderSettings,
  /// `(clear-target color)`: a vec4f, 4 slots.
  ClearTarget {
    color_slot: u16,
  },
  /// `(clear-depth)`, or `(clear-depth value)` with the value's slot.
  ClearDepth {
    value_slot: Option<u16>,
  },
  /// `(string x)`: format the value at `slot` (of type `host_types[ty]`)
  /// exactly as `print` would, and store the result as a fresh string
  /// cell whose id is written to `dest`.
  Stringify {
    slot: u16,
    ty: u16,
    dest: u16,
  },
  /// `(parse text)`, or with `optional`, `(try-parse text)`: the value of
  /// type `host_types[ty]` (the call's) that the string in `text_slot`
  /// writes, stored at `dest` (see `parse_words`).
  Parse {
    text_slot: u16,
    ty: u16,
    dest: u16,
    optional: bool,
  },
}

/// WGSL's `pack2x16float`: each component rounded to the nearest IEEE
/// binary16, the first in the low bits.
pub(crate) fn pack_2x16_float(v: [f32; 2]) -> u32 {
  v.iter()
    .enumerate()
    .map(|(i, x)| (f16::from_f32(*x).to_bits() as u32) << (i * 16))
    .sum()
}

/// WGSL's `unpack2x16float`, the inverse of [`pack_2x16_float`].
pub(crate) fn unpack_2x16_float(e: u32) -> [f32; 2] {
  [0, 1].map(|i| f16::from_bits((e >> (i * 16)) as u16).to_f32())
}

/// Why `execute_with_host` returned before running to completion.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum HostSuspendReason {
  SpawnWindow {
    frame_fn: u16,
  },
  CloseWindow,
  /// CPU code needs a GPU-written binding's value on a host that can't
  /// block on the GPU: the host reads it back asynchronously, then resumes.
  GpuReadback {
    binding: u16,
  },
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum RunResult {
  Finished,
  Suspended(HostSuspendReason),
  /// The program hit a fatal runtime error. Its call stack is cleared:
  /// it can't resume.
  Trapped(Trap),
}

/// The time `samples` samples into an audio stream at `rate`, looped to
/// `[0, period)` (`(audio-time period)`). Computed in `f64` from the exact
/// sample count and rounded to `f32` only at the end, so it stays as
/// precise as an `f32` in `[0, period)` can be however long the stream has
/// run, where an `f32` time looped in easl code loses precision as the time
/// grows. A period that isn't positive gives 0.
pub fn looped_audio_time(samples: u64, rate: f32, period: f32) -> f32 {
  if !(period > 0.) || !(rate > 0.) {
    return 0.;
  }
  let rate = rate as f64;
  let looped = (samples as f64 % (period as f64 * rate)) / rate;
  // Rounding to `f32` can reach `period` itself; the loop never does.
  (looped as f32).min(f32::from_bits(period.to_bits() - 1))
}

#[cfg(test)]
mod looped_audio_time_tests {
  use super::looped_audio_time;

  #[test]
  fn loops_from_the_exact_sample_count() {
    let rate = 44100.;
    // A tenth of a second past a whole second, a day and a bit into the
    // stream: an `f32` time there is only precise to ~8ms.
    let samples = 44100 * 100_000 + 4410;
    assert!((looped_audio_time(samples, rate, 1.) - 0.1).abs() < 1e-6);
    assert!(((samples as f32 / rate) % 1. - 0.1).abs() > 1e-3);
    assert_eq!(looped_audio_time(44100 * 7, rate, 1.), 0.);
    assert_eq!(looped_audio_time(4410, rate, -1.), 0.);
    assert_eq!(looped_audio_time(4410, rate, 0.), 0.);
    // Never reaches the period itself.
    assert!(looped_audio_time(44100 * 3 - 1, rate, 1.) < 1.);
  }
}

/// A fatal runtime error in easl code. The tree-walker reports the same
/// values, so both CPU runtimes fail with the same message.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Trap {
  IndexOutOfBounds {
    index: u32,
    length: u32,
  },
  NegativeIndex(i32),
  /// A `send-midi-*` call whose message couldn't be built.
  Midi(MidiOutError),
  InsertOutOfBounds {
    index: u32,
    length: u32,
  },
  RemoveOutOfBounds {
    index: u32,
    length: u32,
  },
  /// An integer `/` by zero. (A shader's gives its dividend, as WGSL
  /// defines.)
  DivisionByZero,
  /// An integer `%` by zero. (A shader's gives 0, as WGSL defines.)
  RemainderByZero,
  /// `(audio-input channel)` with a channel the input doesn't have.
  AudioInputChannel {
    channel: u32,
    channels: u32,
  },
  /// `(unix-time)` or `(precise-unix-time)` with no clock to read, or one
  /// outside what a `u32` of seconds since 1970 holds.
  Clock,
  /// `clamp` with its lower bound above its upper one. (A shader's gives
  /// what WGSL allows.)
  ClampBounds(ClampBounds),
}

/// The bounds of a `clamp` whose lower bound is above its upper one, as
/// the scalars they are (a float's bits, so `Trap` stays `Eq`).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ClampBounds {
  F32 { low: u32, high: u32 },
  I32 { low: i32, high: i32 },
  U32 { low: u32, high: u32 },
}

impl ClampBounds {
  /// The bounds as easl writes them (`1.`, `-2`, `3u`).
  fn written(&self) -> (String, String) {
    let float = |bits: u32| {
      let f = f32::from_bits(bits);
      let s = f.to_string();
      if s.contains('.') || !f.is_finite() {
        s
      } else {
        format!("{s}.")
      }
    };
    match *self {
      ClampBounds::F32 { low, high } => (float(low), float(high)),
      ClampBounds::I32 { low, high } => (low.to_string(), high.to_string()),
      ClampBounds::U32 { low, high } => (format!("{low}u"), format!("{high}u")),
    }
  }
}

impl std::fmt::Display for Trap {
  fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
    match self {
      Trap::IndexOutOfBounds { index, length } => {
        write!(f, "index {index} is out of bounds for length {length}")
      }
      Trap::Midi(error) => write!(f, "{error}"),
      Trap::NegativeIndex(index) => {
        write!(
          f,
          "index {index} is out of bounds: indices can't be negative"
        )
      }
      Trap::InsertOutOfBounds { index, length } => write!(
        f,
        "`insert` index {index} is out of bounds for an array of length \
         {length}"
      ),
      Trap::RemoveOutOfBounds { index, length } => write!(
        f,
        "`remove` index {index} is out of bounds for an array of length \
         {length}"
      ),
      Trap::DivisionByZero => write!(f, "integer division by zero"),
      Trap::RemainderByZero => write!(f, "integer remainder by zero"),
      Trap::AudioInputChannel {
        channel,
        channels: 0,
      } => write!(
        f,
        "audio input channel {channel} doesn't exist: nothing is listening \
         (see `start-listening`)"
      ),
      Trap::AudioInputChannel { channel, channels } => write!(
        f,
        "audio input channel {channel} doesn't exist: the input has \
         {channels} channel{}",
        if *channels == 1 { "" } else { "s" }
      ),
      Trap::Clock => write!(
        f,
        "couldn't read the clock: there's none here, or it's set before \
         1970 or past 2106 (the most a u32 of seconds holds)"
      ),
      Trap::ClampBounds(bounds) => {
        let (low, high) = bounds.written();
        write!(
          f,
          "`clamp`'s lower bound ({low}) is above its upper bound ({high}); \
           it takes the value first, then the bounds"
        )
      }
    }
  }
}

/// The audio input a program reads: a batch of frames (interleaved,
/// `channels` samples each) the audio driver captured, and which of them
/// is the current sample's.
#[derive(Debug, Default)]
pub(crate) struct AudioInput {
  pub(crate) frames: Vec<f32>,
  pub(crate) channels: usize,
  /// Where the current frame starts in `frames`.
  frame: usize,
  /// The current frame's downmix, once `(audio-input)` has computed it.
  mix: Option<f32>,
}

impl AudioInput {
  /// Makes frame `index` of the batch the current one.
  #[cfg(feature = "window")]
  pub(crate) fn select_frame(&mut self, index: usize) {
    self.frame = index * self.channels;
    self.mix = None;
  }

  /// The current frame's sample on `channel`, or `None` when the input has
  /// no such channel.
  fn channel(&self, channel: u32) -> Option<f32> {
    let channel = channel as usize;
    (channel < self.channels)
      .then(|| self.frames.get(self.frame + channel).copied().unwrap_or(0.))
  }

  /// The mean of the current frame's samples (0 with no input), computed
  /// at its first read in a sample.
  fn mix(&mut self) -> f32 {
    *self.mix.get_or_insert_with(|| {
      let frame = self
        .frames
        .get(self.frame..self.frame + self.channels)
        .unwrap_or(&[]);
      if frame.is_empty() {
        0.
      } else {
        frame.iter().sum::<f32>() / frame.len() as f32
      }
    })
  }
}

/// A var holding atomics, as one program sees it: the shared words, and
/// what this program last loaded or stored to them.
pub struct SharedAtomic {
  pub words: Arc<dyn AtomicWords>,
  pub shadow: Vec<u32>,
}

/// Mutable view of the per-shared-variable runtime state a host call (or
/// the thread-sync publish/adopt functions) may need alongside the stack
/// and dynamic memory.
pub(crate) struct SharedStateParts<'a> {
  pub dirty: &'a mut [bool],
  pub adopted: &'a mut [u64],
  pub scratch: &'a mut [Option<Vec<u32>>],
}

/// The CPU-orchestration side of the VM. `execute_with_host` calls
/// `host_call` for each `Op::HostCall` instruction; everything else in the
/// dispatch loop is untouched. The audio path uses `NoopHost` (audio-mode
/// compilation never emits `HostCall`), so after monomorphization it pays
/// nothing for this interface.
pub(crate) trait VmHost {
  type Error;
  fn host_call(
    &mut self,
    op: &HostOp,
    stack: &mut [u32],
    dyn_memory: &mut [DynMemory],
    heap: &mut Vec<Option<Arc<HeapCell>>>,
    heap_free: &mut Vec<u32>,
    shared: SharedStateParts<'_>,
    code: &Code,
  ) -> Result<Option<HostSuspendReason>, Self::Error>;
  /// Sends a MIDI message (`Op::SendMidi`).
  fn send_midi(&mut self, message: MidiMessage);
  /// Restarts the audio clock (`Op::ResetAudioTime`).
  fn reset_audio_time(&mut self);
  /// The audio input's sample rate, 0 when nothing is listening
  /// (`Op::InputSampleRate`).
  fn input_sample_rate(&mut self) -> f32;
  /// The audio output's sample rate (`Op::OutputSampleRate`).
  fn output_sample_rate(&mut self) -> f32;
  /// The current time, or `None` without a clock (`Op::UnixTime`,
  /// `Op::PreciseUnixTime`).
  fn unix_time(&mut self) -> Option<UnixInstant>;
}

/// Host for pure-math execution (audio, tests): host calls never occur.
pub(crate) struct NoopHost;
impl VmHost for NoopHost {
  type Error = std::convert::Infallible;
  fn host_call(
    &mut self,
    _op: &HostOp,
    _stack: &mut [u32],
    _dyn_memory: &mut [DynMemory],
    _heap: &mut Vec<Option<Arc<HeapCell>>>,
    _heap_free: &mut Vec<u32>,
    _shared: SharedStateParts<'_>,
    _code: &Code,
  ) -> Result<Option<HostSuspendReason>, Self::Error> {
    unreachable!("host call encountered in hostless VM execution")
  }
  fn send_midi(&mut self, _message: MidiMessage) {
    unreachable!("MIDI sent in hostless VM execution")
  }
  fn reset_audio_time(&mut self) {
    unreachable!("audio clock reset in hostless VM execution")
  }
  fn input_sample_rate(&mut self) -> f32 {
    unreachable!("input sample rate read in hostless VM execution")
  }
  fn output_sample_rate(&mut self) -> f32 {
    unreachable!("output sample rate read in hostless VM execution")
  }
  fn unix_time(&mut self) -> Option<UnixInstant> {
    unreachable!("clock read in hostless VM execution")
  }
}

/// Host for audio-thread execution: host calls never occur, MIDI messages
/// are collected for the audio driver to send after its batch, a clock
/// reset is recorded for the driver to apply after the sample, the
/// devices' rates are the ones the driver set on the program, and the time
/// is the driver's clock's.
pub struct AudioHost<'a> {
  pub midi_out: &'a mut Vec<MidiMessage>,
  pub reset_time: &'a mut bool,
  pub input_rate: f32,
  pub output_rate: f32,
  pub unix_clock: UnixClock,
}

/// A moment as whole seconds since 1970-01-01 UTC and the nanoseconds
/// past that second (`unix-time` reads the first, `precise-unix-time`
/// both). How many of the nanoseconds' digits mean anything is the clock's
/// precision.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct UnixInstant {
  pub seconds: u32,
  pub nanoseconds: u32,
}

/// A clock giving the current time, or `None` when it can't.
pub type UnixClock = fn() -> Option<UnixInstant>;

/// The system clock, as a `UnixClock`: `None` before 1970 or past 2106.
#[cfg(not(target_arch = "wasm32"))]
pub fn system_unix_time() -> Option<UnixInstant> {
  let elapsed = SystemTime::now().duration_since(UNIX_EPOCH).ok()?;
  Some(UnixInstant {
    seconds: u32::try_from(elapsed.as_secs()).ok()?,
    nanoseconds: elapsed.subsec_nanos(),
  })
}

/// wasm has no clock of its own to read: the web runtime gives its IO
/// manager and audio driver the browser's.
#[cfg(target_arch = "wasm32")]
pub fn system_unix_time() -> Option<UnixInstant> {
  None
}
impl VmHost for AudioHost<'_> {
  type Error = std::convert::Infallible;
  fn host_call(
    &mut self,
    _op: &HostOp,
    _stack: &mut [u32],
    _dyn_memory: &mut [DynMemory],
    _heap: &mut Vec<Option<Arc<HeapCell>>>,
    _heap_free: &mut Vec<u32>,
    _shared: SharedStateParts<'_>,
    _code: &Code,
  ) -> Result<Option<HostSuspendReason>, Self::Error> {
    unreachable!("host call encountered in audio VM execution")
  }
  fn send_midi(&mut self, message: MidiMessage) {
    self.midi_out.push(message);
  }
  fn reset_audio_time(&mut self) {
    *self.reset_time = true;
  }
  fn input_sample_rate(&mut self) -> f32 {
    self.input_rate
  }
  fn output_sample_rate(&mut self) -> f32 {
    self.output_rate
  }
  fn unix_time(&mut self) -> Option<UnixInstant> {
    (self.unix_clock)()
  }
}

/// A compiled program. It serializes with [`Code::to_bytes`] (without its
/// source map, unless it's been described: [`Code::describe_sources`]), so
/// another runtime instance can run the same program without compiling it:
/// the web runtime's audio worklet shares no memory with its page, and a
/// precompiled program (`crate::precompiled`) runs without the compiler.
#[derive(Serialize, Deserialize, Clone)]
pub struct Code {
  pub(crate) function_instructions: Vec<Instruction>,
  pub(crate) functions: Vec<Function>,
  /// Index of a synthetic function that populates global var slots with
  /// their initial values. `Some` when the program has at least one
  /// initialized global; `from_code` runs it once on construction so the
  /// globals are live before any user function executes. `None` when there
  /// are no initializers (no setup work needed).
  pub(crate) init_function_index: Option<usize>,
  /// Name, base stack slot, and size (in u32 stack slots) of each top-level
  /// var. Globals live at the bottom of the stack, below all function
  /// frames, and persist across `execute` calls; external integrations can
  /// use these to read or write globals in a running program (e.g.
  /// mirroring live uniform values into an audio VM).
  pub(crate) globals: Vec<(Arc<str>, u16, u16)>,
  /// Total stack slots the compiler's bump allocator consumed. Some slots
  /// are only ever written by host ops (whose operands aren't visible to
  /// `max_touched_index`), so stack sizing takes the max of this and the
  /// instruction-derived bound.
  pub(crate) min_stack_size: usize,
  /// Cold metadata for `Op::HostCall` (CPU-runtime mode; all empty for
  /// audio-mode programs).
  pub(crate) host_ops: Vec<HostOp>,
  pub(crate) host_types: Vec<Type>,
  pub(crate) host_strings: Vec<Arc<str>>,
  pub(crate) host_bindings: Vec<HostBinding>,
  pub(crate) host_dispatches: Vec<HostDispatch>,
  /// Number of runtime-sized array globals; sizes
  /// `BytecodeProgram::dyn_memory`.
  pub(crate) dyn_memory_count: u16,
  /// Regions whose elements are heap values (nested arrays, Strings),
  /// which start as empty `DynMemory::Cells` rather than `Zeroed` —
  /// zeroed storage only ever holds flat elements.
  pub(crate) cell_regions: Vec<u16>,
  /// Name, region index, and element stride (in u32 words) of each
  /// runtime-sized array global — the dynamic-memory analog of `globals`,
  /// for locating regions by name (e.g. the one-time global copy into a
  /// starting audio program, or external hosts streaming sample data).
  pub(crate) dyn_memory_regions: Vec<(Arc<str>, u16, u16)>,
  /// Thread-shared globals, sorted by name; empty when the program has no
  /// cross-thread sharing. `Op::MarkSharedDirty` indices and the runtime
  /// `ThreadSharedTable` slots address into this list.
  pub(crate) shared_vars: Vec<SharedVarInfo>,
  /// The source positions instructions were compiled from, which runtime
  /// errors are reported at (see `Code::source_trace`).
  #[serde(skip)]
  pub(crate) source_positions: Vec<DocumentPosition>,
  /// Runs of instructions compiled from one source position: each run's
  /// first instruction and its index into `source_positions` (`u32::MAX`
  /// for instructions with none), by instruction.
  #[serde(skip)]
  pub(crate) instruction_sources: Vec<(u32, u32)>,
  /// The documents the program was compiled from, which runtime errors are
  /// described against.
  #[serde(skip)]
  pub(crate) documents: Option<Arc<EaslMultiDocument>>,
  /// The source map with its positions already described, which serializes:
  /// how a runtime without the documents describes where errors happened
  /// (see [`Code::describe_sources`]).
  #[serde(default)]
  pub(crate) described_sources: Option<DescribedSources>,
  /// Locations a dispatch's copy-back into can be deferred, sizing
  /// `BytecodeProgram::deferred`.
  pub(crate) deferred_location_count: u16,
  /// Capture globals a deferred copy-back can read from, sizing
  /// `BytecodeProgram::deferred_owners`.
  pub(crate) deferred_owner_count: u16,
  /// The copy-backs that can be deferred (see `Op::Defer`).
  pub(crate) deferred_copy_backs: Vec<DeferredCopyBack>,
  /// Each deferred owner's host binding (`u16::MAX` for none).
  pub(crate) deferred_owner_bindings: Vec<u16>,
  /// The `@external` functions a host can call (CPU-runtime mode; empty
  /// for audio-mode programs).
  #[serde(default)]
  pub(crate) exports: Vec<Export>,
}

/// A dispatch's copy-back of a capture's global into the location it
/// captured, which the CPU runtime defers until CPU code touches the
/// location (or the global is about to get another value): until then the
/// location's newest value stays on the GPU.
#[derive(Serialize, Deserialize, Clone, Copy, Debug)]
pub(crate) struct DeferredCopyBack {
  /// The function copying the global into the location.
  pub(crate) function: u16,
  /// Indices into `BytecodeProgram::deferred` and `deferred_owners`.
  pub(crate) location: u16,
  pub(crate) owner: u16,
}

/// A source map whose positions are already described against their
/// documents, so describing where an error happened needs no documents.
#[derive(Serialize, Deserialize, Clone)]
pub(crate) struct DescribedSources {
  /// The runs of instructions compiled from one source position, as in
  /// `Code::instruction_sources`.
  instruction_sources: Vec<(u32, u32)>,
  /// The description of each of `Code::source_positions`.
  locations: Vec<String>,
}

/// The index into a source map's positions of the one instruction
/// `instruction` was compiled from: the innermost application around it
/// with one. `instruction_sources` holds the runs of instructions compiled
/// from one position.
fn source_index(
  instruction_sources: &[(u32, u32)],
  instruction: u32,
) -> Option<usize> {
  let run = instruction_sources
    .partition_point(|&(start, _)| start <= instruction)
    .checked_sub(1)?;
  Some(instruction_sources[run].1 as usize)
}

impl Code {
  /// The functions, by index (the index `prepare_to_run_function` takes).
  pub fn functions(&self) -> &[Function] {
    &self.functions
  }
  /// Every function's instructions, each function's a range of them.
  pub fn function_instructions(&self) -> &[Instruction] {
    &self.function_instructions
  }
  /// The instructions the function at `index` compiled to.
  #[doc(hidden)]
  pub fn instructions_of(&self, index: usize) -> &[Instruction] {
    let range = &self.functions[index].instructions;
    &self.function_instructions[range.start as usize..range.end as usize]
  }
  /// Each global's name and its slots: (name, first slot, slot count).
  pub fn globals(&self) -> &[(Arc<str>, u16, u16)] {
    &self.globals
  }
  /// The thread-shared globals, by shared index.
  pub fn shared_vars(&self) -> &[SharedVarInfo] {
    &self.shared_vars
  }
  /// The documents the program was compiled from, if they're kept.
  pub fn documents(&self) -> Option<&Arc<EaslMultiDocument>> {
    self.documents.as_ref()
  }
  /// Checks what running this code relies on without checking as it runs
  /// (the VM's unchecked accesses): every function's instructions are among
  /// the instructions, every function an instruction invokes exists, and
  /// every slot an instruction can touch (`Instruction::max_touched_index`)
  /// is below `MAX_STACK_SLOTS`, the most the stack is ever sized to. It
  /// runs on all code, the compiler's included (every `BytecodeProgram` is
  /// made by `without_initializing`, which runs it): the compiler's code
  /// should always pass, and code from anywhere else, like bytes, can't
  /// reach outside the VM's memory.
  pub(crate) fn validate(&self) -> Result<(), String> {
    let instruction_count = self.function_instructions.len() as u64;
    for (index, function) in self.functions.iter().enumerate() {
      let Range { start, end } = function.instructions;
      if start > end || u64::from(end) > instruction_count {
        return Err(format!(
          "function {index}'s instructions ({start}..{end}) aren't among \
           the {instruction_count} instructions"
        ));
      }
    }
    if let Some(index) = self.init_function_index
      && index >= self.functions.len()
    {
      return Err(format!("the initializer function {index} doesn't exist"));
    }
    if self.deferred_owner_bindings.len()
      != usize::from(self.deferred_owner_count)
    {
      return Err("the deferred owners' bindings don't match them".to_string());
    }
    for copy_back in self.deferred_copy_backs.iter() {
      if usize::from(copy_back.function) >= self.functions.len()
        || copy_back.location >= self.deferred_location_count
        || copy_back.owner >= self.deferred_owner_count
      {
        return Err(format!(
          "deferred copy-back {copy_back:?} names a function, location, or \
           owner that doesn't exist"
        ));
      }
    }
    for export in self.exports.iter() {
      if export.function as usize >= self.functions.len()
        || !export.fits_in(self.min_stack_size, self.shared_vars.len())
      {
        return Err(format!(
          "the export `{}` names a function, slots, or shared variables \
           that don't exist",
          export.name
        ));
      }
    }
    if self.min_stack_size as u64 > MAX_STACK_SLOTS {
      return Err(format!(
        "it needs {} stack slots, more than {MAX_STACK_SLOTS}",
        self.min_stack_size
      ));
    }
    for (index, instruction) in self.function_instructions.iter().enumerate() {
      if instruction.op == Op::InvokeFunction
        && usize::from(instruction.arg_positions[0]) >= self.functions.len()
      {
        return Err(format!(
          "instruction {index} invokes function {}, which doesn't exist",
          instruction.arg_positions[0]
        ));
      }
      let [a0, ..] = instruction.arg_positions;
      let deferral_operand_exists = match instruction.op {
        Op::ResolveDeferred | Op::DropDeferred | Op::DeferredOwnerBinding => {
          a0 < self.deferred_location_count
        }
        Op::ResolveOwner => a0 < self.deferred_owner_count,
        Op::Defer | Op::JumpWhenDeferredAs => {
          usize::from(a0) < self.deferred_copy_backs.len()
        }
        _ => true,
      };
      if !deferral_operand_exists {
        return Err(format!(
          "instruction {index} ({:?}) names deferral {a0}, which doesn't \
           exist",
          instruction.op
        ));
      }
      let touched = instruction.max_touched_index();
      if touched >= MAX_STACK_SLOTS {
        return Err(format!(
          "instruction {index} ({:?}) touches stack slot {touched}, past the \
           last ({})",
          instruction.op,
          MAX_STACK_SLOTS - 1
        ));
      }
    }
    Ok(())
  }
  /// The source position instruction `instruction` was compiled from.
  fn instruction_source(&self, instruction: u32) -> Option<&DocumentPosition> {
    self
      .source_positions
      .get(source_index(&self.instruction_sources, instruction)?)
  }
  /// Describes the source map's positions against the documents, so the
  /// code describes where its errors happened after it's serialized too
  /// (the audio code the runtime built with the compiler hands its
  /// worklet). Code without documents keeps no source map.
  pub fn describe_sources(&mut self) {
    let Some(documents) = &self.documents else {
      return;
    };
    self.described_sources = Some(DescribedSources {
      instruction_sources: self.instruction_sources.clone(),
      locations: self
        .source_positions
        .iter()
        .map(|position| documents.describe_document_position(position.clone()))
        .collect(),
    });
  }
  /// Where a run stopped at `site` (see `BytecodeProgram::trap_site`)
  /// happened, described against the documents or the described source
  /// map, if the code has either.
  pub(crate) fn describe_site(&self, site: &[u32]) -> Option<String> {
    if let Some(documents) = &self.documents
      && !documents.sources.is_empty()
    {
      let source_trace = self.source_trace(site);
      return source_trace
        .primary_position
        .is_some()
        .then(|| source_trace.describe_runtime_location(documents));
    }
    let described = self.described_sources.as_ref()?;
    let mut locations = site.iter().filter_map(|&instruction| {
      described
        .locations
        .get(source_index(&described.instruction_sources, instruction)?)
    });
    let primary = locations.next()?;
    Some(SourceTrace::join_location_descriptions(
      primary.clone(),
      locations.cloned(),
    ))
  }
  /// Where a run stopped at `site` (see `BytecodeProgram::trap_site`)
  /// happened: the first source position among its instructions, then the
  /// rest, the calls that led to it.
  pub fn source_trace(&self, site: &[u32]) -> SourceTrace {
    let mut positions = site
      .iter()
      .filter_map(|&instruction| self.instruction_source(instruction));
    SourceTrace {
      primary_position: positions.next().cloned(),
      secondary_positions: positions.cloned().collect(),
    }
  }
  /// Whether this program sends MIDI (`Op::SendMidi`).
  pub fn sends_midi(&self) -> bool {
    self
      .function_instructions
      .iter()
      .any(|instruction| instruction.op == Op::SendMidi)
  }
  /// Whether this code reads audio input (`audio-input`,
  /// `audio-input-channel-count`), so the audio driver must hand it the
  /// captured frames.
  #[cfg(feature = "window")]
  pub(crate) fn reads_audio_input(&self) -> bool {
    self.function_instructions.iter().any(|instruction| {
      matches!(
        instruction.op,
        Op::AudioInputMix | Op::AudioInputChannel | Op::AudioInputChannelCount
      )
    })
  }
  /// Whether the program reads the audio input's sample rate.
  #[cfg(feature = "window")]
  pub(crate) fn reads_input_rate(&self) -> bool {
    self
      .function_instructions
      .iter()
      .any(|instruction| instruction.op == Op::InputSampleRate)
  }
  /// This program's encoding, for [`Code::from_bytes`].
  pub fn to_bytes(&self) -> Vec<u8> {
    postcard::to_allocvec(self).expect("serializing bytecode failed")
  }
  /// Code from its encoding (`to_bytes`), checked as `validate` does, so
  /// running it can't reach outside the VM's memory however the bytes were
  /// made.
  pub fn from_bytes(bytes: &[u8]) -> Result<Self, String> {
    let code: Self = postcard::from_bytes(bytes)
      .map_err(|e| format!("invalid serialized bytecode: {e}"))?;
    code
      .validate()
      .map_err(|e| format!("invalid serialized bytecode: {e}"))?;
    Ok(code)
  }
}

/// The most stack slots a program has: slot positions are `u16`s.
const MAX_STACK_SLOTS: u64 = 1 << 16;

/// The slots of element `stack[index_slot]` of the fixed-size array whose
/// elements are `element_size` slots each, starting at slot `array`. The
/// index is a runtime value, so it's checked here against the stack (the
/// compiler checks it against the array's length first, with
/// `Op::CheckIndex`): code that skipped that check panics rather than
/// reaching past the stack.
fn element_slots(
  stack: &[u32],
  array: u16,
  index_slot: u16,
  element_size: u16,
) -> Range<usize> {
  let start = u64::from(array)
    + u64::from(stack[index_slot as usize]) * u64::from(element_size);
  let end = start + u64::from(element_size);
  if end > stack.len() as u64 {
    panic!(
      "easl bytecode indexed an array past the end of the stack (slots \
       {start}..{end} of {})",
      stack.len()
    );
  }
  start as usize..end as usize
}

// Public for easl's own integration tests, not a stable API.
#[doc(hidden)]
/// One heap-allocated dynamic-array value, referenced by heap-id words on
/// the stack (see the `Heap*` opcodes). The payload is `Arc`-shared
/// between value-semantics copies and cloned lazily on mutation.
#[derive(Debug, Clone)]
pub struct HeapCell {
  pub memory: DynMemory,
  /// Words per element (1 for nested arrays, whose elements are heap ids).
  pub(crate) stride: u16,
}

// Public for easl's own integration tests, not a stable API.
#[doc(hidden)]
/// A heap-id word: 0 is the null/empty id, any other value is
/// `heap_index + 1`.
pub fn heap_index(id: u32) -> Option<usize> {
  (id != 0).then(|| id as usize - 1)
}

/// Frees the cell owned by heap id `old_id`, if any — drop-on-overwrite
/// for a heap-id destination that's about to be rewritten. Used by the
/// dispatch loop's `release_cell!` and by host ops that write heap ids.
/// Takes the cell heap id `id` refers to out of the heap, freeing the id,
/// for an op moving the cell into a container.
pub(crate) fn take_heap_id(
  heap: &mut [Option<Arc<HeapCell>>],
  heap_free: &mut Vec<u32>,
  id: u32,
) -> Option<Arc<HeapCell>> {
  let i = heap_index(id)?;
  let cell = heap[i].take();
  heap_free.push(i as u32);
  cell
}

pub(crate) fn release_heap_id(
  heap: &mut Vec<Option<Arc<HeapCell>>>,
  heap_free: &mut Vec<u32>,
  old_id: u32,
) {
  if let Some(i) = heap_index(old_id) {
    heap[i] = None;
    heap_free.push(i as u32);
  }
}

/// Stores `cell` in a free heap slot and returns its id. Used by the
/// dispatch loop's `alloc_cell!` and by host ops that write heap ids.
pub(crate) fn alloc_heap_cell(
  heap: &mut Vec<Option<Arc<HeapCell>>>,
  heap_free: &mut Vec<u32>,
  cell: Arc<HeapCell>,
) -> u32 {
  match heap_free.pop() {
    Some(i) => {
      heap[i as usize] = Some(cell);
      i + 1
    }
    None => {
      heap.push(Some(cell));
      heap.len() as u32
    }
  }
}

/// Encodes a Rust string into string-cell payload words: one char
/// codepoint per word, stride 1.
pub(crate) fn string_to_words(s: &str) -> Vec<u32> {
  s.chars().map(|c| c as u32).collect()
}

/// `word` when it's a Unicode scalar value, otherwise U+FFFD.
pub(crate) fn codepoint_word(word: u32) -> u32 {
  char::from_u32(word).unwrap_or(char::REPLACEMENT_CHARACTER) as u32
}

/// Decodes string-cell payload words back into a Rust string.
pub(crate) fn words_to_string(words: &[u32]) -> String {
  words
    .iter()
    .map(|w| char::from_u32(*w).unwrap_or(char::REPLACEMENT_CHARACTER))
    .collect()
}

/// Reads the payload words of the string cell referenced by the heap id
/// `id` (a null id reads as the empty string).
pub(crate) fn heap_string_words(
  heap: &[Option<Arc<HeapCell>>],
  id: u32,
) -> &[u32] {
  match heap_index(id).and_then(|i| heap[i].as_ref()) {
    Some(cell) => match &cell.memory {
      DynMemory::Words(words) => words,
      // Strings are always word cells; the other variants can't occur
      // for a String-typed id.
      DynMemory::Zeroed { .. } | DynMemory::Cells(_) => &[],
    },
    None => &[],
  }
}

pub struct BytecodeProgram {
  pub(crate) code: Code,
  pub(crate) stack: Vec<u32>,
  pub(crate) call_stack: Vec<Range<u32>>,
  /// Backing store for runtime-sized array globals, indexed by the
  /// compile-time region ids baked into the `Dyn*` opcodes. Lives outside
  /// the u16-addressed stack, so these arrays aren't subject to its 2^16
  /// word limit.
  pub(crate) dyn_memory: Vec<DynMemory>,
  /// Backing store for first-class dynamic-array *values* (the `Heap*`
  /// opcodes): Arc'd cells addressed by heap-id words. `None` entries are
  /// free (their indices sit in `heap_free`).
  pub(crate) heap: Vec<Option<std::sync::Arc<HeapCell>>>,
  /// Free-list of released `heap` indices.
  pub(crate) heap_free: Vec<u32>,
  /// Per-shared-variable "written since my last publish" flags, aligned
  /// with `Code::shared_vars`. Set by `Op::MarkSharedDirty`; cleared when
  /// the owning thread publishes at an iteration boundary. Thread-local
  /// state (each replica has its own program), so plain bools.
  pub(crate) shared_dirty: Vec<bool>,
  /// Per-shared-variable version last adopted from the `ThreadSharedTable`,
  /// aligned with `Code::shared_vars`.
  pub(crate) shared_adopted: Vec<u64>,
  /// Per-shared-variable spare snapshot buffers, recycled between
  /// publications so steady-state publishing allocates nothing.
  pub(crate) shared_scratch: Vec<Option<Vec<u32>>>,
  /// Per-shared-variable shared words, for the vars holding atomics
  /// (`SharedVarInfo::atomic`), aligned with `Code::shared_vars`. Set by
  /// `attach_shared_atomics`.
  pub(crate) shared_atomics: Vec<Option<SharedAtomic>>,
  /// Per-host-binding "the GPU may have written this since the CPU last
  /// read it back" flags, aligned with `Code::host_bindings`. Set by
  /// `Op::MarkGpuNewer`, cleared by `Op::CheckGpuRead`; a flag may stay set
  /// after the binding syncs some other way, which only costs the next
  /// check a host call.
  pub(crate) gpu_newer: Vec<bool>,
  /// Per deferred location (`Code::deferred_location_count`), the
  /// copy-back deferred there (its index in `Code::deferred_copy_backs`
  /// plus one), or 0 when the location holds its current value.
  pub(crate) deferred: Vec<u32>,
  /// Per capture global a copy-back can be deferred from, the location
  /// whose deferred value it holds (its index plus one), or 0.
  pub(crate) deferred_owners: Vec<u32>,
  /// The audio driver's exact count of samples before the current one, and
  /// its sample rate, which `(audio-time period)` reads. Set by the driver
  /// before every sample; zero outside the audio thread.
  pub(crate) audio_samples: u64,
  pub(crate) audio_rate: f32,
  /// The audio devices' rates, which `(input-sample-rate)` and
  /// `(output-sample-rate)` read in audio code. Set by the driver before
  /// every batch; zero outside the audio thread.
  #[cfg(feature = "window")]
  pub(crate) audio_input_rate: f32,
  #[cfg(feature = "window")]
  pub(crate) audio_output_rate: f32,
  /// The audio input the `AudioInput*` ops read: the audio driver's batch
  /// of captured frames, and the current sample's frame. Empty outside the
  /// audio thread.
  pub(crate) audio_input: AudioInput,
  /// Where the last run that trapped or failed in a host call stopped: the
  /// instruction, then the call instruction of each function it was in,
  /// innermost first (see `Code::source_trace`).
  pub(crate) trap_site: Vec<u32>,
  /// How a call of each export moves its words (`Code::exports`), worked
  /// out once from the validated code.
  pub(crate) export_plans: Vec<ExportPlan>,
}

impl BytecodeProgram {
  pub fn code(&self) -> &Code {
    &self.code
  }
  pub fn into_code(self) -> Code {
    self.code
  }
  /// The stack: function arguments, return values, and globals' slots.
  pub fn stack(&self) -> &[u32] {
    &self.stack
  }
  /// The stack, to write arguments and globals into. A slice, so its length
  /// (which every instruction's slots fit in) can't change.
  pub fn stack_mut(&mut self) -> &mut [u32] {
    &mut self.stack
  }
  pub fn dyn_memory(&self) -> &[DynMemory] {
    &self.dyn_memory
  }
  // Public for easl's own integration tests, not a stable API.
  #[doc(hidden)]
  pub fn dyn_memory_mut(&mut self) -> &mut [DynMemory] {
    &mut self.dyn_memory
  }
  pub fn heap(&self) -> &[Option<std::sync::Arc<HeapCell>>] {
    &self.heap
  }
  /// A program from `code` whose top-level initializers haven't run: the
  /// caller runs `code.init_function_index` (as the CPU runtime does, with
  /// its host).
  pub(crate) fn without_initializing(code: Code) -> Self {
    // Code that reaches here unchecked (deserialized some way other than
    // `Code::from_bytes`) must not run past the stack.
    if let Err(error) = code.validate() {
      panic!("invalid easl bytecode: {error}");
    }
    let max_stack_size = code
      .function_instructions
      .iter()
      .map(Instruction::max_touched_index)
      .max()
      .map_or(0, |i| i as usize + 1)
      .max(code.min_stack_size);
    let program = Self {
      stack: vec![0u32; max_stack_size],
      call_stack: Vec::with_capacity(code.functions.len()),
      dyn_memory: (0..code.dyn_memory_count)
        .map(|region| {
          if code.cell_regions.contains(&region) {
            DynMemory::Cells(vec![])
          } else {
            DynMemory::Zeroed { elements: 0 }
          }
        })
        .collect(),
      heap: Vec::new(),
      heap_free: Vec::new(),
      shared_dirty: vec![false; code.shared_vars.len()],
      shared_adopted: vec![0; code.shared_vars.len()],
      shared_scratch: (0..code.shared_vars.len()).map(|_| None).collect(),
      shared_atomics: (0..code.shared_vars.len()).map(|_| None).collect(),
      gpu_newer: vec![false; code.host_bindings.len()],
      deferred: vec![0; usize::from(code.deferred_location_count)],
      deferred_owners: vec![0; usize::from(code.deferred_owner_count)],
      audio_samples: 0,
      audio_rate: 0.,
      #[cfg(feature = "window")]
      audio_input_rate: 0.,
      #[cfg(feature = "window")]
      audio_output_rate: 0.,
      audio_input: AudioInput::default(),
      trap_site: vec![],
      export_plans: code.exports.iter().map(Export::plan).collect(),
      code,
    };
    program
  }
  /// A program from `code`, its top-level initializers already run, with no
  /// host: their host ops would panic.
  pub fn from_code(code: Code) -> Self {
    let mut program = Self::without_initializing(code);
    if let Some(init_idx) = program.code.init_function_index {
      program.prepare_to_run_function(init_idx);
      program.execute();
    }
    program
  }
  /// Connects the vars holding atomics to their shared words in `table`
  /// (once per program, before it runs anything touching them), making
  /// native ones if no participant has made them yet.
  pub(crate) fn attach_shared_atomics(&mut self, table: &ThreadSharedTable) {
    for (index, info) in self.code.shared_vars.iter().enumerate() {
      if info.atomic {
        let words = info.layout.words() as usize;
        self.shared_atomics[index] = Some(SharedAtomic {
          words: table.slots[index]
            .atomic_words(words, || NativeAtomicWords::zeroed(words)),
          shadow: vec![0; words],
        });
      }
    }
  }
  pub fn prepare_to_run_function(&mut self, function_index: usize) {
    self.call_stack.clear();
    self
      .call_stack
      .push(self.code.functions[function_index].instructions.clone());
  }
  /// Gives function `function_index`, a `@cpu` entry point, the program's
  /// arguments when it takes them (its one argument, a `[String]`).
  pub(crate) fn pass_arguments(
    &mut self,
    function_index: usize,
    arguments: &[String],
  ) {
    let function = &self.code.functions[function_index];
    if function.arg_words == 0 {
      return;
    }
    let slot = function.first_arg_position as usize;
    let strings = arguments
      .iter()
      .map(|argument| {
        Some(Arc::new(HeapCell {
          memory: DynMemory::Words(string_to_words(argument)),
          stride: 1,
        }))
      })
      .collect();
    let array = Arc::new(HeapCell {
      memory: DynMemory::Cells(strings),
      stride: 1,
    });
    let id = alloc_heap_cell(&mut self.heap, &mut self.heap_free, array);
    let old = std::mem::replace(&mut self.stack[slot], id);
    release_heap_id(&mut self.heap, &mut self.heap_free, old);
  }
  pub fn get_function_return_position(&self, function_index: usize) -> u16 {
    self.code.functions[function_index].return_position
  }
  /// Dynamic-memory region index and element stride of the runtime-sized
  /// array global named `name`.
  pub fn get_dyn_memory_region(&self, name: &str) -> Option<(u16, u16)> {
    self
      .code
      .dyn_memory_regions
      .iter()
      .find(|(n, _, _)| &**n == name)
      .map(|&(_, region, stride)| (region, stride))
  }
  /// The functions of the copy-backs deferred now, which this forgets:
  /// running each one completes its copy-back.
  pub(crate) fn take_deferred_copy_backs(&mut self) -> Vec<usize> {
    let mut functions = vec![];
    for location in 0..self.deferred.len() {
      if let Some(copy_back) = (self.deferred[location] as usize)
        .checked_sub(1)
        .and_then(|index| self.code.deferred_copy_backs.get(index))
      {
        self.deferred[location] = 0;
        self.deferred_owners[usize::from(copy_back.owner)] = 0;
        functions.push(usize::from(copy_back.function));
      }
    }
    functions
  }
  /// Base stack slot and size (in u32 slots) of the global named `name`.
  pub fn get_global_slot(&self, name: &str) -> Option<(u16, u16)> {
    self
      .code
      .globals
      .iter()
      .find(|(n, _, _)| &**n == name)
      .map(|&(_, position, size)| (position, size))
  }
  /// Overwrite the global named `name` with raw u32 data (e.g. f32 bits),
  /// writing at most the global's size. Returns the number of stack slots
  /// written, or `None` if no such global exists.
  pub fn write_global(&mut self, name: &str, data: &[u32]) -> Option<usize> {
    let (position, size) = self.get_global_slot(name)?;
    let n = data.len().min(size as usize);
    self.stack[position as usize..position as usize + n]
      .copy_from_slice(&data[..n]);
    Some(n)
  }
  /// Runs without a host (audio-mode global initializers, tests). A trap
  /// here has no caller to report to, so it panics with the trap's message
  /// and location.
  pub fn execute(&mut self) {
    match self.execute_with_host(&mut NoopHost) {
      Ok(RunResult::Trapped(trap)) => panic!(
        "easl runtime error: {}",
        self.describe_trap(&trap.to_string())
      ),
      Ok(_) => {}
      Err(never) => match never {},
    }
  }
  #[cfg(feature = "window")]
  /// Runs without a host on the audio thread: appends the MIDI messages
  /// the run sends to `midi_out`, and sets `reset_time` if it resets the
  /// audio clock. A trap ends the run and is returned.
  pub(crate) fn execute_audio(
    &mut self,
    midi_out: &mut Vec<MidiMessage>,
    reset_time: &mut bool,
    unix_clock: UnixClock,
  ) -> Result<(), Trap> {
    let (input_rate, output_rate) =
      (self.audio_input_rate, self.audio_output_rate);
    match self.execute_with_host(&mut AudioHost {
      midi_out,
      reset_time,
      input_rate,
      output_rate,
      unix_clock,
    }) {
      Ok(RunResult::Trapped(trap)) => Err(trap),
      Ok(_) => Ok(()),
      Err(never) => match never {},
    }
  }
  /// `message`, about the last run that trapped, followed by where it
  /// stopped (see `trap_site`) when the code knows its source.
  pub(crate) fn describe_trap(&self, message: &str) -> String {
    match self.code.describe_site(&self.trap_site) {
      Some(location) => format!("{message}\n{location}"),
      None => message.to_string(),
    }
  }
  pub(crate) fn execute_with_host<H: VmHost>(
    &mut self,
    host: &mut H,
  ) -> Result<RunResult, H::Error> {
    let Self {
      code,
      stack,
      call_stack,
      dyn_memory,
      heap,
      heap_free,
      shared_dirty,
      shared_adopted,
      shared_scratch,
      shared_atomics,
      gpu_newer,
      deferred,
      deferred_owners,
      audio_samples,
      audio_rate,
      #[cfg(feature = "window")]
        audio_input_rate: _,
      #[cfg(feature = "window")]
        audio_output_rate: _,
      audio_input,
      trap_site,
      export_plans: _,
    } = self;
    // Heap helpers for the `Heap*` ops. `release` implements
    // drop-on-overwrite: the previous occupant of a heap-id destination
    // slot is freed (its payload dropped if this was the last
    // payload-sharing id) before the new id is written.
    macro_rules! release_cell {
      ($slot:expr) => {
        release_heap_id(heap, heap_free, stack[$slot as usize])
      };
    }
    macro_rules! alloc_cell {
      ($cell:expr) => {
        alloc_heap_cell(heap, heap_free, $cell)
      };
    }
    macro_rules! deref_cell {
      ($slot:expr) => {{
        let id = stack[$slot as usize];
        heap_index(id).and_then(|i| heap[i].as_ref())
      }};
    }
    let Some(mut ip) = call_stack.pop() else {
      return Ok(RunResult::Finished);
    };
    // Records where the run stopped in `trap_site`. `ip` has advanced past
    // the current instruction, and each frame on `call_stack` past its call.
    macro_rules! record_trap_site {
      () => {{
        trap_site.clear();
        trap_site.push(ip.start - 1);
        trap_site.extend(call_stack.iter().rev().map(|frame| frame.start - 1));
      }};
    }
    // Runs host op `$index`, suspending the run if the host asks to.
    macro_rules! host_call {
      ($index:expr) => {
        let result = host.host_call(
          &code.host_ops[$index as usize],
          stack,
          dyn_memory,
          heap,
          heap_free,
          SharedStateParts {
            dirty: shared_dirty,
            adopted: shared_adopted,
            scratch: shared_scratch,
          },
          code,
        );
        if result.is_err() {
          record_trap_site!();
        }
        if let Some(reason) = result? {
          // Resume point: `ip` has already advanced past this instruction,
          // so pushing it back means resuming continues with the next
          // instruction.
          call_stack.push(ip);
          return Ok(RunResult::Suspended(reason));
        }
      };
    }
    // Ends the run with a fatal runtime error.
    macro_rules! trap {
      ($trap:expr) => {{
        record_trap_site!();
        call_stack.clear();
        return Ok(RunResult::Trapped($trap));
      }};
    }
    loop {
      let Some(instruction_index) = ip.next() else {
        let Some(return_ip) = call_stack.pop() else {
          return Ok(RunResult::Finished);
        };
        ip = return_ip;
        continue;
      };
      // SAFETY: `ip` is always within a function's instructions, which
      // `Code::validate` (run when the program was made) checked are all
      // among `function_instructions`; a jump only moves `ip.start`, and a
      // start past the end ends the function.
      let instruction = unsafe {
        *code
          .function_instructions
          .get_unchecked(instruction_index as usize)
      };
      match instruction.op {
        // SAFETY: `Code::validate` checked the function exists.
        Op::InvokeFunction => unsafe {
          call_stack.push(ip.clone());
          ip = code
            .functions
            .get_unchecked(instruction.arg_positions[0] as usize)
            .instructions
            .clone();
        },
        Op::Return => {
          let Some(return_ip) = call_stack.pop() else {
            return Ok(RunResult::Finished);
          };
          ip = return_ip;
        }
        Op::PackSnorm4x8 => unsafe {
          let a = instruction.arg_positions[0] as usize;
          let mut result: u32 = 0;
          for i in 0..4 {
            let v = f32::from_bits(*stack.get_unchecked(a + i));
            let packed = (0.5 + 127.0 * v.clamp(-1.0, 1.0)).floor() as i8 as u8;
            result |= (packed as u32) << (i * 8);
          }
          *stack.get_unchecked_mut(instruction.return_position as usize) =
            result;
        },
        Op::UnpackSnorm4x8 => unsafe {
          let e = *stack.get_unchecked(instruction.arg_positions[0] as usize);
          let r = instruction.return_position as usize;
          for i in 0..4 {
            let byte = ((e >> (i * 8)) & 0xFF) as u8 as i8;
            *stack.get_unchecked_mut(r + i) =
              (byte as f32 / 127.0).max(-1.0).to_bits();
          }
        },
        Op::PackUnorm4x8 => unsafe {
          let a = instruction.arg_positions[0] as usize;
          let mut result: u32 = 0;
          for i in 0..4 {
            let v = f32::from_bits(*stack.get_unchecked(a + i));
            let packed = (0.5 + 255.0 * v.clamp(0.0, 1.0)).floor() as u8;
            result |= (packed as u32) << (i * 8);
          }
          *stack.get_unchecked_mut(instruction.return_position as usize) =
            result;
        },
        Op::UnpackUnorm4x8 => unsafe {
          let e = *stack.get_unchecked(instruction.arg_positions[0] as usize);
          let r = instruction.return_position as usize;
          for i in 0..4 {
            *stack.get_unchecked_mut(r + i) =
              (((e >> (i * 8)) & 0xFF) as f32 / 255.0).to_bits();
          }
        },
        Op::PackSnorm2x16 => unsafe {
          let a = instruction.arg_positions[0] as usize;
          let mut result: u32 = 0;
          for i in 0..2 {
            let v = f32::from_bits(*stack.get_unchecked(a + i));
            let packed =
              (0.5 + 32767.0 * v.clamp(-1.0, 1.0)).floor() as i16 as u16;
            result |= (packed as u32) << (i * 16);
          }
          *stack.get_unchecked_mut(instruction.return_position as usize) =
            result;
        },
        Op::UnpackSnorm2x16 => unsafe {
          let e = *stack.get_unchecked(instruction.arg_positions[0] as usize);
          let r = instruction.return_position as usize;
          for i in 0..2 {
            let half = ((e >> (i * 16)) & 0xFFFF) as u16 as i16;
            *stack.get_unchecked_mut(r + i) =
              (half as f32 / 32767.0).max(-1.0).to_bits();
          }
        },
        Op::PackUnorm2x16 => unsafe {
          let a = instruction.arg_positions[0] as usize;
          let mut result: u32 = 0;
          for i in 0..2 {
            let v = f32::from_bits(*stack.get_unchecked(a + i));
            let packed = (0.5 + 65535.0 * v.clamp(0.0, 1.0)).floor() as u16;
            result |= (packed as u32) << (i * 16);
          }
          *stack.get_unchecked_mut(instruction.return_position as usize) =
            result;
        },
        Op::UnpackUnorm2x16 => unsafe {
          let e = *stack.get_unchecked(instruction.arg_positions[0] as usize);
          let r = instruction.return_position as usize;
          for i in 0..2 {
            *stack.get_unchecked_mut(r + i) =
              (((e >> (i * 16)) & 0xFFFF) as f32 / 65535.0).to_bits();
          }
        },
        Op::Pack4xU8 => unsafe {
          let a = instruction.arg_positions[0] as usize;
          let mut result: u32 = 0;
          for i in 0..4 {
            result |= (*stack.get_unchecked(a + i) & 0xFF) << (i * 8);
          }
          *stack.get_unchecked_mut(instruction.return_position as usize) =
            result;
        },
        Op::Unpack4xU8 => unsafe {
          let e = *stack.get_unchecked(instruction.arg_positions[0] as usize);
          let r = instruction.return_position as usize;
          for i in 0..4 {
            *stack.get_unchecked_mut(r + i) = (e >> (i * 8)) & 0xFF;
          }
        },
        Op::Pack4xI8 => unsafe {
          let a = instruction.arg_positions[0] as usize;
          let mut result: u32 = 0;
          for i in 0..4 {
            result |= (*stack.get_unchecked(a + i) & 0xFF) << (i * 8);
          }
          *stack.get_unchecked_mut(instruction.return_position as usize) =
            result;
        },
        Op::Unpack4xI8 => unsafe {
          let e = *stack.get_unchecked(instruction.arg_positions[0] as usize);
          let r = instruction.return_position as usize;
          for i in 0..4 {
            *stack.get_unchecked_mut(r + i) =
              (((e >> (i * 8)) & 0xFF) as u8 as i8 as i32) as u32;
          }
        },
        Op::Pack4xI8Clamp => unsafe {
          let a = instruction.arg_positions[0] as usize;
          let mut result: u32 = 0;
          for i in 0..4 {
            let v = (*stack.get_unchecked(a + i) as i32).clamp(-128, 127);
            result |= (v as u8 as u32) << (i * 8);
          }
          *stack.get_unchecked_mut(instruction.return_position as usize) =
            result;
        },
        Op::Pack4xU8Clamp => unsafe {
          let a = instruction.arg_positions[0] as usize;
          let mut result: u32 = 0;
          for i in 0..4 {
            result |= (*stack.get_unchecked(a + i)).min(255) << (i * 8);
          }
          *stack.get_unchecked_mut(instruction.return_position as usize) =
            result;
        },
        Op::Pack2x16Float => unsafe {
          let a = instruction.arg_positions[0] as usize;
          *stack.get_unchecked_mut(instruction.return_position as usize) =
            pack_2x16_float([
              f32::from_bits(*stack.get_unchecked(a)),
              f32::from_bits(*stack.get_unchecked(a + 1)),
            ]);
        },
        Op::Unpack2x16Float => unsafe {
          let e = *stack.get_unchecked(instruction.arg_positions[0] as usize);
          let r = instruction.return_position as usize;
          for (i, v) in unpack_2x16_float(e).into_iter().enumerate() {
            *stack.get_unchecked_mut(r + i) = v.to_bits();
          }
        },
        Op::Dot4U8Packed => unsafe {
          let e1 = *stack.get_unchecked(instruction.arg_positions[0] as usize);
          let e2 = *stack.get_unchecked(instruction.arg_positions[1] as usize);
          let mut acc: u32 = 0;
          for i in 0..4 {
            acc = acc.wrapping_add(
              ((e1 >> (i * 8)) & 0xFF) * ((e2 >> (i * 8)) & 0xFF),
            );
          }
          *stack.get_unchecked_mut(instruction.return_position as usize) = acc;
        },
        Op::Dot4I8Packed => unsafe {
          let e1 = *stack.get_unchecked(instruction.arg_positions[0] as usize);
          let e2 = *stack.get_unchecked(instruction.arg_positions[1] as usize);
          let mut acc: i32 = 0;
          for i in 0..4u32 {
            let a = (((e1 >> (i * 8)) & 0xFF) as i32) << 24 >> 24;
            let b = (((e2 >> (i * 8)) & 0xFF) as i32) << 24 >> 24;
            acc += a * b;
          }
          *stack.get_unchecked_mut(instruction.return_position as usize) =
            acc as u32;
        },
        Op::HostCall => {
          host_call!(instruction.arg_positions[0]);
        }
        Op::LoopedAudioTime => {
          let period = stack[instruction.arg_positions[0] as usize];
          stack[instruction.return_position as usize] = looped_audio_time(
            *audio_samples,
            *audio_rate,
            f32::from_bits(period),
          )
          .to_bits();
        }
        Op::AudioInputMix => {
          stack[instruction.return_position as usize] =
            audio_input.mix().to_bits();
        }
        Op::AudioInputChannel => {
          let channel = stack[instruction.arg_positions[0] as usize];
          let Some(sample) = audio_input.channel(channel) else {
            trap!(Trap::AudioInputChannel {
              channel,
              channels: audio_input.channels as u32,
            });
          };
          stack[instruction.return_position as usize] = sample.to_bits();
        }
        Op::AudioInputChannelCount => {
          stack[instruction.return_position as usize] =
            audio_input.channels as u32;
        }
        Op::SendMidi => {
          let [a, b, c] = instruction.arg_positions;
          match MidiMessage::build(
            MidiOutKind::from_u16(instruction.return_position),
            [stack[a as usize], stack[b as usize], stack[c as usize]],
          ) {
            Ok(message) => host.send_midi(message),
            Err(error) => trap!(Trap::Midi(error)),
          }
        }
        Op::ResetAudioTime => host.reset_audio_time(),
        Op::InputSampleRate => {
          stack[instruction.return_position as usize] =
            host.input_sample_rate().to_bits();
        }
        Op::OutputSampleRate => {
          stack[instruction.return_position as usize] =
            host.output_sample_rate().to_bits();
        }
        Op::UnixTime => match host.unix_time() {
          Some(now) => {
            stack[instruction.return_position as usize] = now.seconds
          }
          None => trap!(Trap::Clock),
        },
        Op::PreciseUnixTime => match host.unix_time() {
          Some(now) => {
            let at = instruction.return_position as usize;
            stack[at] = now.seconds;
            stack[at + 1] = now.nanoseconds;
          }
          None => trap!(Trap::Clock),
        },
        Op::MarkGpuNewer => {
          gpu_newer[instruction.arg_positions[0] as usize] = true;
        }
        Op::CheckGpuRead => {
          let binding = instruction.arg_positions[0] as usize;
          if gpu_newer[binding] {
            gpu_newer[binding] = false;
            host_call!(instruction.arg_positions[1]);
          }
        }
        Op::ResolveDeferred | Op::ResolveOwner => {
          let operand = usize::from(instruction.arg_positions[0]);
          let location = if instruction.op == Op::ResolveDeferred {
            Some(operand)
          } else {
            (deferred_owners[operand] as usize).checked_sub(1)
          };
          if let Some(location) = location
            && let Some(copy_back) = (deferred[location] as usize)
              .checked_sub(1)
              .and_then(|index| code.deferred_copy_backs.get(index))
          {
            deferred[location] = 0;
            deferred_owners[usize::from(copy_back.owner)] = 0;
            call_stack.push(ip.clone());
            ip = code.functions[usize::from(copy_back.function)]
              .instructions
              .clone();
          }
        }
        Op::DropDeferred => {
          let location = usize::from(instruction.arg_positions[0]);
          if let Some(copy_back) = (deferred[location] as usize)
            .checked_sub(1)
            .and_then(|index| code.deferred_copy_backs.get(index))
          {
            deferred[location] = 0;
            deferred_owners[usize::from(copy_back.owner)] = 0;
          }
        }
        Op::Defer => {
          let index = instruction.arg_positions[0];
          let copy_back = code.deferred_copy_backs[usize::from(index)];
          let location = usize::from(copy_back.location);
          let owner = usize::from(copy_back.owner);
          // Whatever the location and the global held before is
          // superseded (the dispatch was seeded from the location, which
          // resolved both).
          if let Some(previous) = (deferred[location] as usize)
            .checked_sub(1)
            .and_then(|index| code.deferred_copy_backs.get(index))
          {
            deferred_owners[usize::from(previous.owner)] = 0;
          }
          if let Some(previous) = (deferred_owners[owner] as usize)
            .checked_sub(1)
            .and_then(|previous| deferred.get_mut(previous))
          {
            *previous = 0;
          }
          deferred[location] = u32::from(index) + 1;
          deferred_owners[owner] = copy_back.location as u32 + 1;
        }
        Op::DeferredOwnerBinding => {
          let location = usize::from(instruction.arg_positions[0]);
          let binding = (deferred[location] as usize)
            .checked_sub(1)
            .and_then(|index| code.deferred_copy_backs.get(index))
            .map(|copy_back| {
              code.deferred_owner_bindings[usize::from(copy_back.owner)]
            })
            .filter(|&binding| binding != u16::MAX)
            .map_or(0, |binding| u32::from(binding) + 1);
          // SAFETY: `max_touched_index` covers the return position.
          unsafe {
            *stack.get_unchecked_mut(instruction.return_position as usize) =
              binding;
          }
        }
        Op::JumpWhenDeferredAs => {
          let index = instruction.arg_positions[0];
          let location = code.deferred_copy_backs[usize::from(index)].location;
          if deferred[usize::from(location)] == u32::from(index) + 1 {
            ip.start = (instruction.arg_positions[1] as u32) << 16u32
              | (instruction.arg_positions[2] as u32);
          }
        }
        Op::Move => unsafe {
          let base = stack.as_mut_ptr();
          std::ptr::copy(
            base.add(instruction.arg_positions[0] as usize),
            base.add(instruction.return_position as usize),
            instruction.arg_positions[1] as usize,
          );
        },
        Op::Constant => unsafe {
          *stack.get_unchecked_mut(instruction.return_position as usize) =
            ((instruction.arg_positions[0] as u32) << 16u32)
              | instruction.arg_positions[1] as u32;
        },
        Op::JumpWhen => unsafe {
          let condition =
            *stack.get_unchecked(instruction.arg_positions[0] as usize);
          if condition != 0 {
            let new_pos = (instruction.arg_positions[1] as u32) << 16u32
              | (instruction.arg_positions[2] as u32);
            ip.start = new_pos;
          }
        },
        Op::JumpWhenNot => unsafe {
          let condition =
            *stack.get_unchecked(instruction.arg_positions[0] as usize);
          if condition == 0 {
            let new_pos = (instruction.arg_positions[1] as u32) << 16u32
              | (instruction.arg_positions[2] as u32);
            ip.start = new_pos;
          }
        },
        Op::Jump => {
          let new_pos = (instruction.arg_positions[0] as u32) << 16u32
            | (instruction.arg_positions[1] as u32);
          ip.start = new_pos;
        }

        // --- Arithmetic ---
        Op::PlusF32 => instruction.f32_binary(stack, |a, b| a + b),
        Op::PlusI32 => instruction.i32_binary(stack, |a, b| a.wrapping_add(b)),
        Op::PlusU32 => instruction.u32_binary(stack, |a, b| a.wrapping_add(b)),
        Op::MinusF32 => instruction.f32_binary(stack, |a, b| a - b),
        Op::MinusI32 => instruction.i32_binary(stack, |a, b| a.wrapping_sub(b)),
        Op::MinusU32 => instruction.u32_binary(stack, |a, b| a.wrapping_sub(b)),
        Op::MultiplyF32 => instruction.f32_binary(stack, |a, b| a * b),
        Op::MultiplyI32 => {
          instruction.i32_binary(stack, |a, b| a.wrapping_mul(b))
        }
        Op::MultiplyU32 => {
          instruction.u32_binary(stack, |a, b| a.wrapping_mul(b))
        }
        Op::DivideF32 => instruction.f32_binary(stack, |a, b| a / b),
        Op::DivideI32 => {
          if instruction.second_operand(stack) == 0 {
            trap!(Trap::DivisionByZero);
          }
          instruction.i32_binary(stack, |a, b| a.wrapping_div(b))
        }
        Op::DivideU32 => {
          if instruction.second_operand(stack) == 0 {
            trap!(Trap::DivisionByZero);
          }
          instruction.u32_binary(stack, |a, b| a / b)
        }
        Op::RemainderF32 => instruction.f32_binary(stack, |a, b| a % b),
        Op::RemainderI32 => {
          if instruction.second_operand(stack) == 0 {
            trap!(Trap::RemainderByZero);
          }
          instruction.i32_binary(stack, |a, b| a.wrapping_rem(b))
        }
        Op::RemainderU32 => {
          if instruction.second_operand(stack) == 0 {
            trap!(Trap::RemainderByZero);
          }
          instruction.u32_binary(stack, |a, b| a % b)
        }
        Op::NegateF32 => instruction.f32_unary(stack, |a| -a),
        Op::NegateI32 => instruction.i32_unary(stack, |a| a.wrapping_neg()),

        // --- Comparisons ---
        Op::IsEqualU32 => instruction.u32_cmp(stack, |a, b| a == b),
        Op::IsEqualBool => {
          instruction.u32_cmp(stack, |a, b| (a == 0) == (b == 0))
        }
        Op::IsEqualF32 => instruction.f32_cmp(stack, |a, b| a == b),
        Op::IsNotEqualU32 => instruction.u32_cmp(stack, |a, b| a != b),
        Op::IsNotEqualBool => {
          instruction.u32_cmp(stack, |a, b| (a == 0) != (b == 0))
        }
        Op::IsNotEqualF32 => instruction.f32_cmp(stack, |a, b| a != b),
        Op::GreaterThanU32 => instruction.u32_cmp(stack, |a, b| a > b),
        Op::GreaterThanI32 => instruction.i32_cmp(stack, |a, b| a > b),
        Op::GreaterThanF32 => instruction.f32_cmp(stack, |a, b| a > b),
        Op::GreaterEqualU32 => instruction.u32_cmp(stack, |a, b| a >= b),
        Op::GreaterEqualI32 => instruction.i32_cmp(stack, |a, b| a >= b),
        Op::GreaterEqualF32 => instruction.f32_cmp(stack, |a, b| a >= b),
        Op::LessThanU32 => instruction.u32_cmp(stack, |a, b| a < b),
        Op::LessThanI32 => instruction.i32_cmp(stack, |a, b| a < b),
        Op::LessThanF32 => instruction.f32_cmp(stack, |a, b| a < b),
        Op::LessEqualU32 => instruction.u32_cmp(stack, |a, b| a <= b),
        Op::LessEqualI32 => instruction.i32_cmp(stack, |a, b| a <= b),
        Op::LessEqualF32 => instruction.f32_cmp(stack, |a, b| a <= b),

        // --- Logical ---
        Op::LogicalAnd => instruction.u32_cmp(stack, |a, b| a != 0 && b != 0),
        Op::LogicalOr => instruction.u32_cmp(stack, |a, b| a != 0 || b != 0),
        Op::LogicalNot => instruction.u32_unary(stack, |a| (a == 0) as u32),

        // --- Bit ops ---
        Op::BitAnd => instruction.u32_binary(stack, |a, b| a & b),
        Op::BitOr => instruction.u32_binary(stack, |a, b| a | b),
        Op::BitXor => instruction.u32_binary(stack, |a, b| a ^ b),
        Op::BitNot => instruction.u32_unary(stack, |a| !a),
        Op::ShiftLeft => instruction.u32_binary(stack, |a, b| a << (b & 31)),
        Op::ShiftRightU32 => {
          instruction.u32_binary(stack, |a, b| a >> (b & 31))
        }
        Op::ShiftRightI32 => {
          instruction.i32_binary(stack, |a, b| a >> ((b as u32 & 31) as i32))
        }
        Op::CountOneBits => instruction.u32_unary(stack, |a| a.count_ones()),
        Op::CountLeadingZeros => {
          instruction.u32_unary(stack, |a| a.leading_zeros())
        }
        Op::CountTrailingZeros => {
          instruction.u32_unary(stack, |a| a.trailing_zeros())
        }
        Op::ReverseBits => instruction.u32_unary(stack, |a| a.reverse_bits()),
        Op::FirstLeadingBitU32 => instruction.u32_unary(stack, |a| {
          if a == 0 {
            u32::MAX
          } else {
            31 - a.leading_zeros()
          }
        }),
        Op::FirstLeadingBitI32 => instruction.i32_unary(stack, |a| {
          // WGSL: highest bit that differs from the sign bit, or -1 if none.
          if a == 0 || a == -1 {
            -1
          } else if a > 0 {
            31 - (a as u32).leading_zeros() as i32
          } else {
            31 - ((!a) as u32).leading_zeros() as i32
          }
        }),
        Op::FirstTrailingBit => instruction.u32_unary(stack, |a| {
          if a == 0 { u32::MAX } else { a.trailing_zeros() }
        }),
        Op::ExtractBitsU32 => {
          instruction.u32_ternary(stack, |e, offset, count| {
            let offset = offset & 31;
            let count = count & 31;
            let total = offset + count;
            if count == 0 {
              0
            } else if total > 32 {
              // matching WGSL semantics: if offset+count > 32, behavior is
              // a shift that effectively gives 0 high bits.
              (e >> offset)
                & ((1u64.checked_shl(count).unwrap_or(0).wrapping_sub(1))
                  as u32)
            } else if count == 32 {
              e >> offset
            } else {
              (e >> offset) & ((1u32 << count) - 1)
            }
          })
        }
        Op::ExtractBitsI32 => {
          instruction.i32_ternary(stack, |e, offset, count| {
            let offset = (offset as u32) & 31;
            let count = (count as u32) & 31;
            if count == 0 {
              0
            } else if count == 32 {
              e >> offset
            } else {
              let shifted = (e as u32) >> offset;
              let mask = (1u32 << count) - 1;
              let bits = shifted & mask;
              // sign-extend from `count` bits
              let sign_bit = 1u32 << (count - 1);
              if bits & sign_bit != 0 {
                (bits | !mask) as i32
              } else {
                bits as i32
              }
            }
          })
        }
        Op::InsertBits => instruction.u32_ternary(stack, |_, _, _| {
          // InsertBits is 4-arg (e, newbits, offset, count); we only have 3
          // slots so this op is unused in current emission. Placeholder.
          0
        }),

        // --- f32 unary math ---
        Op::Cos => instruction.f32_unary(stack, f32::cos),
        Op::Sin => instruction.f32_unary(stack, f32::sin),
        Op::Tan => instruction.f32_unary(stack, f32::tan),
        Op::Acos => instruction.f32_unary(stack, f32::acos),
        Op::Asin => instruction.f32_unary(stack, f32::asin),
        Op::Atan => instruction.f32_unary(stack, f32::atan),
        Op::Sinh => instruction.f32_unary(stack, f32::sinh),
        Op::Cosh => instruction.f32_unary(stack, f32::cosh),
        Op::Tanh => instruction.f32_unary(stack, f32::tanh),
        Op::Asinh => instruction.f32_unary(stack, f32::asinh),
        Op::Acosh => instruction.f32_unary(stack, f32::acosh),
        Op::Atanh => instruction.f32_unary(stack, f32::atanh),
        Op::Floor => instruction.f32_unary(stack, f32::floor),
        Op::Ceil => instruction.f32_unary(stack, f32::ceil),
        Op::Round => instruction.f32_unary(stack, |a| {
          // WGSL round is round-half-to-even (banker's rounding); Rust's
          // f32::round is round-half-away-from-zero. Use round_ties_even.
          a.round_ties_even()
        }),
        Op::Trunc => instruction.f32_unary(stack, f32::trunc),
        Op::Fract => instruction.f32_unary(stack, |a| a - a.floor()),
        Op::Exp => instruction.f32_unary(stack, f32::exp),
        Op::Exp2 => instruction.f32_unary(stack, f32::exp2),
        Op::Log => instruction.f32_unary(stack, f32::ln),
        Op::Log2 => instruction.f32_unary(stack, f32::log2),
        Op::Sqrt => instruction.f32_unary(stack, f32::sqrt),
        Op::InvSqrt => instruction.f32_unary(stack, |a| 1.0 / a.sqrt()),
        Op::AbsF32 => instruction.f32_unary(stack, f32::abs),
        Op::AbsI32 => instruction.i32_unary(stack, |a| a.wrapping_abs()),
        Op::SignF32 => instruction.f32_unary(stack, |a| {
          if a > 0.0 {
            1.0
          } else if a < 0.0 {
            -1.0
          } else {
            // includes +0.0, -0.0, NaN; WGSL sign(0) == 0, sign(NaN) == 0
            0.0
          }
        }),
        Op::SignI32 => instruction.i32_unary(stack, |a| a.signum()),
        Op::Saturate => instruction.f32_unary(stack, |a| a.clamp(0.0, 1.0)),
        Op::Degrees => {
          instruction.f32_unary(stack, |a| a * (180.0 / std::f32::consts::PI))
        }
        Op::Radians => {
          instruction.f32_unary(stack, |a| a * (std::f32::consts::PI / 180.0))
        }

        // --- f32 binary math ---
        Op::Pow => instruction.f32_binary(stack, f32::powf),
        Op::Atan2 => instruction.f32_binary(stack, f32::atan2),
        Op::Step => instruction
          .f32_binary(stack, |edge, x| if x < edge { 0.0 } else { 1.0 }),
        Op::MinF32 => instruction.f32_binary(stack, f32::min),
        Op::MinI32 => instruction.i32_binary(stack, i32::min),
        Op::MinU32 => instruction.u32_binary(stack, u32::min),
        Op::MaxF32 => instruction.f32_binary(stack, f32::max),
        Op::MaxI32 => instruction.i32_binary(stack, i32::max),
        Op::MaxU32 => instruction.u32_binary(stack, u32::max),
        Op::Ldexp => unsafe {
          let x = f32::from_bits(
            *stack.get_unchecked(instruction.arg_positions[0] as usize),
          );
          let e = (*stack.get_unchecked(instruction.arg_positions[1] as usize))
            as i32;
          *stack.get_unchecked_mut(instruction.return_position as usize) =
            (x * (2.0f32).powi(e)).to_bits();
        },

        // --- f32 ternary math ---
        Op::Fma => instruction.f32_ternary(stack, |a, b, c| a.mul_add(b, c)),
        Op::Smoothstep => instruction.f32_ternary(stack, |edge0, edge1, x| {
          let t = ((x - edge0) / (edge1 - edge0)).clamp(0.0, 1.0);
          t * t * (3.0 - 2.0 * t)
        }),
        Op::Mix => {
          instruction.f32_ternary(stack, |a, b, t| a * (1.0 - t) + b * t)
        }
        // `min(max(x, low), high)`, as WGSL defines it, so NaN bounds
        // follow `min` and `max`; reversed bounds are a trap.
        Op::ClampF32 => {
          let (low, high) = (
            instruction.second_operand(stack),
            instruction.third_operand(stack),
          );
          if f32::from_bits(low) > f32::from_bits(high) {
            trap!(Trap::ClampBounds(ClampBounds::F32 { low, high }));
          }
          instruction.f32_ternary(stack, |x, lo, hi| x.max(lo).min(hi))
        }
        Op::ClampI32 => {
          let (low, high) = (
            instruction.second_operand(stack) as i32,
            instruction.third_operand(stack) as i32,
          );
          if low > high {
            trap!(Trap::ClampBounds(ClampBounds::I32 { low, high }));
          }
          instruction.i32_ternary(stack, |x, lo, hi| x.max(lo).min(hi))
        }
        Op::ClampU32 => {
          let (low, high) = (
            instruction.second_operand(stack),
            instruction.third_operand(stack),
          );
          if low > high {
            trap!(Trap::ClampBounds(ClampBounds::U32 { low, high }));
          }
          instruction.u32_ternary(stack, |x, lo, hi| x.max(lo).min(hi))
        }

        // --- Conversions ---
        Op::U32ToF32 => instruction.u32_unary(stack, |a| (a as f32).to_bits()),
        Op::I32ToF32 => {
          instruction.i32_unary(stack, |a| (a as f32).to_bits() as i32)
        }
        Op::F32ToU32 => unsafe {
          let x = f32::from_bits(
            *stack.get_unchecked(instruction.arg_positions[0] as usize),
          );
          *stack.get_unchecked_mut(instruction.return_position as usize) =
            x as u32;
        },
        Op::F32ToI32 => unsafe {
          let x = f32::from_bits(
            *stack.get_unchecked(instruction.arg_positions[0] as usize),
          );
          *stack.get_unchecked_mut(instruction.return_position as usize) =
            (x as i32) as u32;
        },
        Op::U32ToI32 => instruction.u32_unary(stack, |a| a),
        Op::I32ToU32 => instruction.u32_unary(stack, |a| a),
        Op::U32ToBool => instruction.u32_unary(stack, |a| (a != 0) as u32),
        Op::I32ToBool => {
          instruction.u32_unary(stack, |a| ((a as i32) != 0) as u32)
        }
        Op::F32ToBool => {
          instruction.u32_unary(stack, |a| (f32::from_bits(a) != 0.0) as u32)
        }
        Op::BoolToU32 => instruction.u32_unary(stack, |a| (a != 0) as u32),
        Op::BoolToI32 => instruction.u32_unary(stack, |a| (a != 0) as u32),
        Op::BoolToF32 => instruction.u32_unary(stack, |a| {
          if a != 0 {
            1.0f32.to_bits()
          } else {
            0.0f32.to_bits()
          }
        }),

        Op::ArrayLookup => {
          let [arr_pos, index_pos, inner_data_size] = instruction.arg_positions;
          let element =
            element_slots(stack, arr_pos, index_pos, inner_data_size);
          stack.copy_within(element, instruction.return_position as usize);
        }

        Op::CheckIndex => {
          let [index_slot, length, _] = instruction.arg_positions;
          let index = stack[index_slot as usize];
          if index >= length as u32 {
            trap!(Trap::IndexOutOfBounds {
              index,
              length: length as u32,
            });
          }
        }
        Op::CheckNonNegativeIndex => {
          let index = stack[instruction.arg_positions[0] as usize] as i32;
          if index < 0 {
            trap!(Trap::NegativeIndex(index));
          }
        }
        Op::ArrayStore => {
          let [src_pos, index_pos, inner_data_size] = instruction.arg_positions;
          let element = element_slots(
            stack,
            instruction.return_position,
            index_pos,
            inner_data_size,
          );
          let src = src_pos as usize;
          stack.copy_within(src..src + inner_data_size as usize, element.start);
        }

        Op::DynLen => {
          let [memory, stride, _] = instruction.arg_positions;
          stack[instruction.return_position as usize] =
            dyn_memory[memory as usize].len_elements(stride as usize);
        }
        Op::DynLoad => {
          let [memory, index_slot, stride] = instruction.arg_positions;
          let stride = stride as usize;
          let index = stack[index_slot as usize] as usize;
          let region = &dyn_memory[memory as usize];
          let elements = region.len_elements(stride) as usize;
          if index >= elements {
            trap!(Trap::IndexOutOfBounds {
              index: index as u32,
              length: elements as u32,
            });
          }
          let dest = instruction.return_position as usize;
          match region {
            DynMemory::Zeroed { .. } => stack[dest..dest + stride].fill(0),
            DynMemory::Words(words) => stack[dest..dest + stride]
              .copy_from_slice(&words[index * stride..(index + 1) * stride]),
            // Cell elements: the dest slot receives a heap id owning a
            // share of the child (regions and the heap are separate
            // fields, so allocating here doesn't conflict with the
            // region borrow).
            DynMemory::Cells(cells) => {
              let child = cells[index].clone();
              release_cell!(instruction.return_position);
              stack[dest] = match child {
                Some(c) => alloc_cell!(c),
                None => 0,
              };
            }
          }
        }
        Op::DynStore => {
          let [memory, index_slot, src_slot] = instruction.arg_positions;
          let stride = instruction.return_position as usize;
          let index = stack[index_slot as usize] as usize;
          let region = &mut dyn_memory[memory as usize];
          let elements = region.len_elements(stride) as usize;
          if index >= elements {
            trap!(Trap::IndexOutOfBounds {
              index: index as u32,
              length: elements as u32,
            });
          }
          if let DynMemory::Cells(cells) = region {
            // The source slot holds a heap id; the region takes an owned
            // share of its cell.
            cells[index] = heap_index(stack[src_slot as usize])
              .and_then(|j| heap[j].clone());
          } else {
            let src = src_slot as usize;
            region.words_mut(stride)[index * stride..(index + 1) * stride]
              .copy_from_slice(&stack[src..src + stride]);
          }
        }
        Op::DynTake => {
          let [memory, index_slot, stride] = instruction.arg_positions;
          let index = stack[index_slot as usize] as usize;
          let region = &mut dyn_memory[memory as usize];
          let elements = region.len_elements(stride as usize) as usize;
          if index >= elements {
            trap!(Trap::IndexOutOfBounds {
              index: index as u32,
              length: elements as u32,
            });
          }
          let dest = instruction.return_position as usize;
          if stride == 0 {
            let child = region.take_cell(index);
            release_cell!(instruction.return_position);
            stack[dest] = child.map_or(0, |cell| alloc_cell!(cell));
          } else {
            let stride = stride as usize;
            region.take_words(index, stride, &mut stack[dest..dest + stride]);
          }
        }
        Op::DynPut => {
          let [memory, index_slot, src_slot] = instruction.arg_positions;
          let stride = instruction.return_position as usize;
          let index = stack[index_slot as usize] as usize;
          let region = &mut dyn_memory[memory as usize];
          let elements = region.len_elements(stride) as usize;
          if index >= elements {
            trap!(Trap::IndexOutOfBounds {
              index: index as u32,
              length: elements as u32,
            });
          }
          let src = src_slot as usize;
          if stride == 0 {
            region.put_cell(index, take_heap_id(heap, heap_free, stack[src]));
            stack[src] = 0;
          } else {
            region.put_words(index, stride, &stack[src..src + stride]);
            stack[src..src + stride].fill(0);
          }
        }
        Op::DynResize => {
          let [memory, len_slot, _] = instruction.arg_positions;
          dyn_memory[memory as usize] = DynMemory::Zeroed {
            elements: stack[len_slot as usize],
          };
        }
        Op::DynAssignFromSlots => {
          let [memory, src_slot, count] = instruction.arg_positions;
          let stride = instruction.return_position as usize;
          let src = src_slot as usize;
          dyn_memory[memory as usize] = DynMemory::Words(
            stack[src..src + count as usize * stride].to_vec(),
          );
        }

        Op::HeapLen => {
          let count = deref_cell!(instruction.arg_positions[0])
            .map(|cell| cell.memory.len_elements(cell.stride as usize))
            .unwrap_or(0);
          stack[instruction.return_position as usize] = count;
        }
        Op::HeapUnique => {
          let unique = deref_cell!(instruction.arg_positions[0])
            .map(|cell| std::sync::Arc::strong_count(cell) == 1)
            .unwrap_or(false);
          stack[instruction.return_position as usize] = unique as u32;
        }
        Op::HeapLoad => {
          let [id_slot, index_slot, stride] = instruction.arg_positions;
          let index = stack[index_slot as usize] as usize;
          let stride = stride as usize;
          let dest = instruction.return_position as usize;
          let Some(cell) = deref_cell!(id_slot) else {
            trap!(Trap::IndexOutOfBounds {
              index: index as u32,
              length: 0,
            });
          };
          let elements = cell.memory.len_elements(stride) as usize;
          if index >= elements {
            trap!(Trap::IndexOutOfBounds {
              index: index as u32,
              length: elements as u32,
            });
          }
          // Extract a cell-element child while the parent borrow is live;
          // the table mutation (release + alloc of the dest id) happens
          // after the borrow ends.
          let loaded_child = match &cell.memory {
            DynMemory::Zeroed { .. } => {
              stack[dest..dest + stride].fill(0);
              None
            }
            DynMemory::Words(words) => {
              stack[dest..dest + stride]
                .copy_from_slice(&words[index * stride..(index + 1) * stride]);
              None
            }
            DynMemory::Cells(cells) => Some(cells[index].clone()),
          };
          if let Some(child) = loaded_child {
            release_cell!(instruction.return_position);
            stack[dest] = match child {
              Some(c) => alloc_cell!(c),
              None => 0,
            };
          }
        }
        Op::HeapStore => {
          let [id_slot, index_slot, src_slot] = instruction.arg_positions;
          let stride = instruction.return_position as usize;
          let index = stack[index_slot as usize] as usize;
          let Some(i) = heap_index(stack[id_slot as usize]) else {
            trap!(Trap::IndexOutOfBounds {
              index: index as u32,
              length: 0,
            });
          };
          // For cell-element parents the source slot holds a heap id;
          // clone its cell out before mutably borrowing the parent.
          let src_child = if matches!(
            heap[i]
              .as_ref()
              .expect("heap id referencing a freed cell")
              .memory,
            DynMemory::Cells(_)
          ) {
            Some(
              heap_index(stack[src_slot as usize])
                .and_then(|j| heap[j].clone()),
            )
          } else {
            None
          };
          let cell = std::sync::Arc::make_mut(
            heap[i].as_mut().expect("heap id referencing a freed cell"),
          );
          let elements = cell.memory.len_elements(stride) as usize;
          if index >= elements {
            trap!(Trap::IndexOutOfBounds {
              index: index as u32,
              length: elements as u32,
            });
          }
          if let Some(child) = src_child {
            let DynMemory::Cells(cells) = &mut cell.memory else {
              unreachable!()
            };
            cells[index] = child;
          } else {
            let src = src_slot as usize;
            cell.memory.words_mut(stride)[index * stride..(index + 1) * stride]
              .copy_from_slice(&stack[src..src + stride]);
          }
        }
        Op::HeapFromSlotsCells => {
          let [src_slot, count, _] = instruction.arg_positions;
          let children: Vec<Option<Arc<HeapCell>>> = (0..count as usize)
            .map(|k| {
              heap_index(stack[src_slot as usize + k])
                .and_then(|j| heap[j].clone())
            })
            .collect();
          let cell = Arc::new(HeapCell {
            memory: DynMemory::Cells(children),
            stride: 1,
          });
          release_cell!(instruction.return_position);
          stack[instruction.return_position as usize] = alloc_cell!(cell);
        }
        Op::HeapZeroedCells => {
          let [len_slot, _, _] = instruction.arg_positions;
          let cell = Arc::new(HeapCell {
            memory: DynMemory::Cells(vec![
              None;
              stack[len_slot as usize] as usize
            ]),
            stride: 1,
          });
          release_cell!(instruction.return_position);
          stack[instruction.return_position as usize] = alloc_cell!(cell);
        }
        Op::HeapTake => {
          let [id_slot, index_slot, stride] = instruction.arg_positions;
          let index = stack[index_slot as usize] as usize;
          let Some(i) = heap_index(stack[id_slot as usize]) else {
            trap!(Trap::IndexOutOfBounds {
              index: index as u32,
              length: 0,
            });
          };
          // Shared cells are made unique first: element words embedding
          // heap ids by the compiler (`emit_ensure_unique_cell`), which
          // re-owns them; children of a cell container by `make_mut`,
          // whose clone takes a share of each.
          let container = Arc::make_mut(
            heap[i].as_mut().expect("heap id referencing a freed cell"),
          );
          let elements =
            container.memory.len_elements(stride as usize) as usize;
          if index >= elements {
            trap!(Trap::IndexOutOfBounds {
              index: index as u32,
              length: elements as u32,
            });
          }
          let dest = instruction.return_position as usize;
          if stride == 0 {
            let child = container.memory.take_cell(index);
            release_cell!(instruction.return_position);
            stack[dest] = child.map_or(0, |cell| alloc_cell!(cell));
          } else {
            let stride = stride as usize;
            container.memory.take_words(
              index,
              stride,
              &mut stack[dest..dest + stride],
            );
          }
        }
        Op::HeapPut => {
          let [id_slot, index_slot, src_slot] = instruction.arg_positions;
          let stride = instruction.return_position as usize;
          let index = stack[index_slot as usize] as usize;
          let src = src_slot as usize;
          let child =
            (stride == 0).then(|| take_heap_id(heap, heap_free, stack[src]));
          let Some(i) = heap_index(stack[id_slot as usize]) else {
            trap!(Trap::IndexOutOfBounds {
              index: index as u32,
              length: 0,
            });
          };
          let container = Arc::make_mut(
            heap[i].as_mut().expect("heap id referencing a freed cell"),
          );
          let elements = container.memory.len_elements(stride) as usize;
          if index >= elements {
            trap!(Trap::IndexOutOfBounds {
              index: index as u32,
              length: elements as u32,
            });
          }
          match child {
            Some(child) => {
              container.memory.put_cell(index, child);
              stack[src] = 0;
            }
            None => {
              container.memory.put_words(
                index,
                stride,
                &stack[src..src + stride],
              );
              stack[src..src + stride].fill(0);
            }
          }
        }
        Op::HeapFromSlots => {
          let [src_slot, count, stride] = instruction.arg_positions;
          let src = src_slot as usize;
          let cell = std::sync::Arc::new(HeapCell {
            memory: DynMemory::Words(
              stack[src..src + count as usize * stride as usize].to_vec(),
            ),
            stride,
          });
          release_cell!(instruction.return_position);
          stack[instruction.return_position as usize] = alloc_cell!(cell);
        }
        Op::HeapZeroed => {
          let [len_slot, stride, _] = instruction.arg_positions;
          let cell = std::sync::Arc::new(HeapCell {
            memory: DynMemory::Zeroed {
              elements: stack[len_slot as usize],
            },
            stride,
          });
          release_cell!(instruction.return_position);
          stack[instruction.return_position as usize] = alloc_cell!(cell);
        }
        Op::HeapPush | Op::HeapInsert | Op::HeapRemove => {
          let [arr_slot, block_slot, stride] = instruction.arg_positions;
          let cells_element = stride == 0;
          let flat_stride = (stride as usize).max(1);
          let block = block_slot as usize;
          let (index, value_slot) = match instruction.op {
            // push appends; the block is just the value
            Op::HeapPush => (u32::MAX, block),
            Op::HeapInsert => (stack[block], block + 1),
            Op::HeapRemove => (stack[block], block),
            _ => unreachable!(),
          };
          // The value's owned share (heap-backed elements) is cloned out
          // before borrowing the source cell.
          let value_child = cells_element.then(|| {
            heap_index(stack[value_slot]).and_then(|j| heap[j].clone())
          });
          let source = deref_cell!(arr_slot);
          let elements = source
            .map(|cell| cell.memory.len_elements(cell.stride as usize))
            .unwrap_or(0);
          let index = match instruction.op {
            Op::HeapPush => elements,
            Op::HeapInsert => {
              if index > elements {
                trap!(Trap::InsertOutOfBounds {
                  index,
                  length: elements,
                });
              }
              index
            }
            Op::HeapRemove => {
              if index >= elements {
                trap!(Trap::RemoveOutOfBounds {
                  index,
                  length: elements,
                });
              }
              index
            }
            _ => unreachable!(),
          } as usize;
          let removing = matches!(instruction.op, Op::HeapRemove);
          let memory = match source.map(|cell| &cell.memory) {
            // removal's bounds check already rejected an empty source
            None => {
              if cells_element {
                DynMemory::Cells(vec![value_child.clone().unwrap()])
              } else {
                DynMemory::Words(
                  stack[value_slot..value_slot + flat_stride].to_vec(),
                )
              }
            }
            Some(DynMemory::Cells(cells)) => {
              let mut cells = cells.clone();
              if removing {
                cells.remove(index);
              } else {
                cells.insert(index, value_child.clone().unwrap());
              }
              DynMemory::Cells(cells)
            }
            Some(DynMemory::Zeroed { elements }) if removing => {
              DynMemory::Zeroed {
                elements: elements - 1,
              }
            }
            Some(flat) => {
              let mut words = match flat {
                DynMemory::Words(words) => words.clone(),
                DynMemory::Zeroed { elements } => {
                  vec![0u32; *elements as usize * flat_stride]
                }
                DynMemory::Cells(_) => unreachable!(),
              };
              if removing {
                words.drain(index * flat_stride..(index + 1) * flat_stride);
              } else {
                words.splice(
                  index * flat_stride..index * flat_stride,
                  stack[value_slot..value_slot + flat_stride].iter().copied(),
                );
              }
              DynMemory::Words(words)
            }
          };
          let cell = Arc::new(HeapCell {
            memory,
            stride: if cells_element { 1 } else { stride },
          });
          release_cell!(instruction.return_position);
          stack[instruction.return_position as usize] = alloc_cell!(cell);
        }
        Op::HeapConcat => {
          let [a_slot, b_slot, stride] = instruction.arg_positions;
          let cells_element = stride == 0;
          let flat_stride = (stride as usize).max(1);
          let a = deref_cell!(a_slot);
          let b = deref_cell!(b_slot);
          let memory = if cells_element {
            let mut cells: Vec<Option<Arc<HeapCell>>> = Vec::with_capacity(
              [a, b]
                .into_iter()
                .flatten()
                .map(|c| c.memory.len_elements(1) as usize)
                .sum(),
            );
            for cell in [a, b].into_iter().flatten() {
              let DynMemory::Cells(children) = &cell.memory else {
                unreachable!("heap-backed concat source wasn't Cells")
              };
              cells.extend(children.iter().cloned());
            }
            DynMemory::Cells(cells)
          } else if let (
            None | Some(&DynMemory::Zeroed { .. }),
            None | Some(&DynMemory::Zeroed { .. }),
          ) = (a.map(|c| &c.memory), b.map(|c| &c.memory))
          {
            // both sources lazily zeroed (or empty) — keep the result lazy
            let count = |cell: Option<&Arc<HeapCell>>| {
              cell
                .map(|c| c.memory.len_elements(flat_stride))
                .unwrap_or(0)
            };
            DynMemory::Zeroed {
              elements: count(a) + count(b),
            }
          } else {
            let mut words: Vec<u32> = Vec::with_capacity(
              [a, b]
                .into_iter()
                .flatten()
                .map(|c| c.memory.len_elements(flat_stride) as usize)
                .sum::<usize>()
                * flat_stride,
            );
            for cell in [a, b].into_iter().flatten() {
              match &cell.memory {
                DynMemory::Words(w) => words.extend_from_slice(w),
                DynMemory::Zeroed { elements } => words.extend(
                  std::iter::repeat(0u32)
                    .take(*elements as usize * flat_stride),
                ),
                DynMemory::Cells(_) => {
                  unreachable!("flat concat source was Cells")
                }
              }
            }
            DynMemory::Words(words)
          };
          let cell = Arc::new(HeapCell {
            memory,
            stride: if cells_element { 1 } else { stride },
          });
          release_cell!(instruction.return_position);
          stack[instruction.return_position as usize] = alloc_cell!(cell);
        }
        Op::HeapReverse => {
          let [arr_slot, _, stride] = instruction.arg_positions;
          let cells_element = stride == 0;
          let flat_stride = (stride as usize).max(1);
          let memory = match deref_cell!(arr_slot).map(|cell| &cell.memory) {
            None => {
              if cells_element {
                DynMemory::Cells(vec![])
              } else {
                DynMemory::Words(vec![])
              }
            }
            Some(DynMemory::Cells(cells)) => {
              let mut cells = cells.clone();
              cells.reverse();
              DynMemory::Cells(cells)
            }
            // reversal of all-zeros is a no-op — keep it lazy
            Some(zeroed @ DynMemory::Zeroed { .. }) => zeroed.clone(),
            Some(DynMemory::Words(words)) => {
              let mut reversed = Vec::with_capacity(words.len());
              for block in words.chunks(flat_stride).rev() {
                reversed.extend_from_slice(block);
              }
              DynMemory::Words(reversed)
            }
          };
          let cell = Arc::new(HeapCell {
            memory,
            stride: if cells_element { 1 } else { stride },
          });
          release_cell!(instruction.return_position);
          stack[instruction.return_position as usize] = alloc_cell!(cell);
        }
        Op::HeapSubarray => {
          let [arr_slot, range_slot, stride] = instruction.arg_positions;
          let cells_element = stride == 0;
          let flat_stride = (stride as usize).max(1);
          let start = stack[range_slot as usize] as usize;
          let end = stack[range_slot as usize + 1] as usize;
          let range = |length: usize| {
            let (start, end) = (start.min(length), end.min(length));
            start..end.max(start)
          };
          let memory = match deref_cell!(arr_slot).map(|cell| &cell.memory) {
            None => {
              if cells_element {
                DynMemory::Cells(vec![])
              } else {
                DynMemory::Words(vec![])
              }
            }
            Some(DynMemory::Cells(cells)) => {
              DynMemory::Cells(cells[range(cells.len())].to_vec())
            }
            Some(DynMemory::Zeroed { elements }) => DynMemory::Zeroed {
              elements: range(*elements as usize).len() as u32,
            },
            Some(DynMemory::Words(words)) => {
              let elements = range(words.len() / flat_stride);
              DynMemory::Words(
                words[elements.start * flat_stride..elements.end * flat_stride]
                  .to_vec(),
              )
            }
          };
          let cell = Arc::new(HeapCell {
            memory,
            stride: if cells_element { 1 } else { stride },
          });
          release_cell!(instruction.return_position);
          stack[instruction.return_position as usize] = alloc_cell!(cell);
        }
        Op::HeapCopy => {
          let src = deref_cell!(instruction.arg_positions[0])
            .map(std::sync::Arc::clone);
          release_cell!(instruction.return_position);
          stack[instruction.return_position as usize] = match src {
            Some(cell) => alloc_cell!(cell),
            None => 0,
          };
        }
        Op::HeapRelease => {
          release_cell!(instruction.return_position);
          stack[instruction.return_position as usize] = 0;
        }
        Op::HeapPromote => {
          let shared =
            deref_cell!(instruction.return_position).map(std::sync::Arc::clone);
          stack[instruction.return_position as usize] = match shared {
            Some(cell) => alloc_cell!(cell),
            None => 0,
          };
        }
        Op::HeapFromRegion => {
          let [region, stride, _] = instruction.arg_positions;
          let cell = std::sync::Arc::new(HeapCell {
            memory: dyn_memory[region as usize].clone(),
            stride,
          });
          release_cell!(instruction.return_position);
          stack[instruction.return_position as usize] = alloc_cell!(cell);
        }
        Op::RegionFromHeap => {
          let [region, src_id_slot, _] = instruction.arg_positions;
          dyn_memory[region as usize] = match deref_cell!(src_id_slot) {
            Some(cell) => cell.memory.clone(),
            None => DynMemory::Zeroed { elements: 0 },
          };
        }

        Op::StrConst => {
          let words = string_to_words(
            &code.host_strings[instruction.arg_positions[0] as usize],
          );
          let cell = Arc::new(HeapCell {
            memory: DynMemory::Words(words),
            stride: 1,
          });
          release_cell!(instruction.return_position);
          stack[instruction.return_position as usize] = alloc_cell!(cell);
        }
        Op::StrConcat => {
          let [a_slot, b_slot, _] = instruction.arg_positions;
          let a = heap_string_words(heap, stack[a_slot as usize]);
          let b = heap_string_words(heap, stack[b_slot as usize]);
          let mut words = Vec::with_capacity(a.len() + b.len());
          words.extend_from_slice(a);
          words.extend_from_slice(b);
          let cell = Arc::new(HeapCell {
            memory: DynMemory::Words(words),
            stride: 1,
          });
          release_cell!(instruction.return_position);
          stack[instruction.return_position as usize] = alloc_cell!(cell);
        }
        Op::StrSubstr => {
          let [s_slot, start_slot, end_slot] = instruction.arg_positions;
          let words = heap_string_words(heap, stack[s_slot as usize]);
          let start = (stack[start_slot as usize] as usize).min(words.len());
          let end = (stack[end_slot as usize] as usize).min(words.len());
          let words = if start >= end {
            Vec::new()
          } else {
            words[start..end].to_vec()
          };
          let cell = Arc::new(HeapCell {
            memory: DynMemory::Words(words),
            stride: 1,
          });
          release_cell!(instruction.return_position);
          stack[instruction.return_position as usize] = alloc_cell!(cell);
        }
        Op::StrGetChar => {
          let [s_slot, index_slot, _] = instruction.arg_positions;
          let words = heap_string_words(heap, stack[s_slot as usize]);
          let index = stack[index_slot as usize];
          let Some(&word) = words.get(index as usize) else {
            let length = words.len() as u32;
            trap!(Trap::IndexOutOfBounds { index, length });
          };
          let cell = Arc::new(HeapCell {
            memory: DynMemory::Words(vec![word]),
            stride: 1,
          });
          release_cell!(instruction.return_position);
          stack[instruction.return_position as usize] = alloc_cell!(cell);
        }
        Op::StrFromCodepoints => {
          let words = match deref_cell!(instruction.arg_positions[0])
            .map(|cell| &cell.memory)
          {
            None => vec![],
            Some(DynMemory::Words(words)) => {
              words.iter().map(|word| codepoint_word(*word)).collect()
            }
            Some(DynMemory::Zeroed { elements }) => {
              vec![0; *elements as usize]
            }
            Some(DynMemory::Cells(_)) => {
              unreachable!("a [u32] is never stored as cells")
            }
          };
          let cell = Arc::new(HeapCell {
            memory: DynMemory::Words(words),
            stride: 1,
          });
          release_cell!(instruction.return_position);
          stack[instruction.return_position as usize] = alloc_cell!(cell);
        }
        Op::StrEq => {
          let [a_slot, b_slot, _] = instruction.arg_positions;
          stack[instruction.return_position as usize] =
            (heap_string_words(heap, stack[a_slot as usize])
              == heap_string_words(heap, stack[b_slot as usize]))
              as u32;
        }

        Op::MarkSharedDirty => {
          shared_dirty[instruction.arg_positions[0] as usize] = true;
        }
        Op::SharedAtomicLoad | Op::SharedAtomicStore => {
          let index = instruction.arg_positions[0] as usize;
          let SharedVarStorage::Slots { position, .. } =
            code.shared_vars[index].storage
          else {
            unreachable!("a shared atomic is slot-backed")
          };
          let shared = shared_atomics[index]
            .as_mut()
            .expect("shared atomics are attached before running");
          let slots = &mut stack[position as usize..][..shared.shadow.len()];
          if instruction.op == Op::SharedAtomicLoad {
            for (index, (slot, shadow)) in
              slots.iter_mut().zip(&mut shared.shadow).enumerate()
            {
              *slot = shared.words.load(index);
              *shadow = *slot;
            }
          } else {
            for (index, (slot, shadow)) in
              slots.iter().zip(&mut shared.shadow).enumerate()
            {
              if *slot != *shadow {
                shared.words.store(index, *slot);
                *shadow = *slot;
              }
            }
          }
        }
        Op::SharedAtomicLoadWord
        | Op::SharedAtomicStoreWord
        | Op::SharedAtomicExchange
        | Op::SharedAtomicAdd
        | Op::SharedAtomicSub
        | Op::SharedAtomicMaxU32
        | Op::SharedAtomicMaxI32
        | Op::SharedAtomicMinU32
        | Op::SharedAtomicMinI32
        | Op::SharedAtomicAnd
        | Op::SharedAtomicOr
        | Op::SharedAtomicXor => {
          let [index, offset_slot, operand_slot] = instruction.arg_positions;
          let shared = shared_atomics[index as usize]
            .as_ref()
            .expect("shared atomics are attached before running");
          let op = instruction.op.as_shared_atomic();
          let previous = shared.words.apply(
            op,
            stack[offset_slot as usize] as usize,
            stack[operand_slot as usize],
          );
          if op == AtomicOp::Store {
            continue;
          }
          stack[instruction.return_position as usize] = previous;
        }
      }
    }
  }
}

#[cfg(test)]
mod validation_tests {
  use std::panic::{AssertUnwindSafe, catch_unwind};

  use super::*;

  /// Every op: `Op`'s variants are all unit variants, encoded as their
  /// index.
  fn all_ops() -> Vec<Op> {
    (0u32..)
      .map_while(|index| {
        postcard::from_bytes::<Op>(&postcard::to_allocvec(&index).unwrap()).ok()
      })
      .collect()
  }

  /// Code with one function: `instructions` then a return.
  fn one_function(instructions: &[Instruction]) -> Code {
    let mut function_instructions = instructions.to_vec();
    function_instructions.push(Instruction {
      op: Op::Return,
      arg_positions: [0; 3],
      return_position: 0,
    });
    Code {
      functions: vec![Function {
        instructions: 0..function_instructions.len() as u32,
        return_position: 0,
        arg_words: 0,
        first_arg_position: 0,
      }],
      function_instructions,
      init_function_index: None,
      globals: vec![],
      min_stack_size: 0,
      host_ops: vec![],
      host_types: vec![],
      host_strings: vec![],
      host_bindings: vec![],
      host_dispatches: vec![],
      dyn_memory_count: 0,
      cell_regions: vec![],
      dyn_memory_regions: vec![],
      shared_vars: vec![],
      source_positions: vec![],
      instruction_sources: vec![],
      documents: None,
      described_sources: None,
      deferred_location_count: 0,
      deferred_owner_count: 0,
      deferred_copy_backs: vec![],
      deferred_owner_bindings: vec![],
      exports: vec![],
    }
  }

  fn instruction(op: Op, [a0, a1, a2, r]: [u16; 4]) -> Instruction {
    Instruction {
      op,
      arg_positions: [a0, a1, a2],
      return_position: r,
    }
  }

  /// Runs every op (but jumps and calls, which could loop) with random
  /// operands on a stack sized exactly to the op's `max_touched_index`, so
  /// the highest slot it claims is the stack's last. An op touching a slot
  /// past it would be an out-of-bounds unchecked access, which debug builds
  /// abort on; an op that panics on its operands (a missing heap value, no
  /// host) is fine. Operands stay small (they're also counts and strides,
  /// which size allocations); `validation_rejects_code_reaching_outside_memory`
  /// covers the largest.
  #[test]
  fn ops_stay_within_their_slots() {
    let mut seed = 0x2545_f491_4f6c_dd1du64;
    let mut random = move || {
      seed ^= seed << 13;
      seed ^= seed >> 7;
      seed ^= seed << 17;
      seed
    };
    let ops = all_ops();
    assert!(ops.len() > 150, "only found {} ops", ops.len());
    for op in ops {
      if matches!(
        op,
        Op::Jump
          | Op::JumpWhen
          | Op::JumpWhenNot
          | Op::InvokeFunction
          | Op::JumpWhenDeferredAs
      ) {
        continue;
      }
      for _ in 0..200 {
        let mut operand = || (random() % 24) as u16;
        let operands = [operand(), operand(), operand(), operand()];
        let code = one_function(&[instruction(op, operands)]);
        if code.validate().is_err() {
          continue;
        }
        let mut program = BytecodeProgram::without_initializing(code);
        for slot in program.stack.iter_mut() {
          *slot = (random() % 4) as u32;
        }
        let _ = catch_unwind(AssertUnwindSafe(|| {
          program.prepare_to_run_function(0);
          let _ = program.execute_with_host(&mut NoopHost);
        }));
      }
    }
  }

  #[test]
  fn validation_rejects_code_reaching_outside_memory() {
    let reject = |code: Code, what: &str| {
      assert!(code.validate().is_err(), "accepted {what}");
    };
    // A copy whose end would wrap a `u16`.
    reject(
      one_function(&[instruction(Op::Move, [u16::MAX, 2, 0, 0])]),
      "a wrapping move",
    );
    // Packing reads the three slots after its operand.
    reject(
      one_function(&[instruction(Op::Pack4xU8, [u16::MAX - 1, 0, 0, 0])]),
      "a pack past the last slot",
    );
    reject(
      one_function(&[instruction(Op::InvokeFunction, [1, 0, 0, 0])]),
      "a call to a missing function",
    );
    let mut code = one_function(&[]);
    code.functions[0].instructions = 0..2;
    reject(code, "a function past the instructions");
    let mut code = one_function(&[]);
    code.init_function_index = Some(1);
    reject(code, "a missing initializer");
    let mut code = one_function(&[]);
    code.min_stack_size = usize::MAX;
    reject(code, "a huge stack");
    reject(
      one_function(&[instruction(Op::ResolveDeferred, [0, 0, 0, 0])]),
      "a missing deferred location",
    );
    reject(
      one_function(&[instruction(Op::Defer, [0, 0, 0, 0])]),
      "a missing deferred copy-back",
    );
    let mut code = one_function(&[]);
    code.deferred_location_count = 1;
    code.deferred_owner_count = 1;
    code.deferred_owner_bindings = vec![u16::MAX];
    code.deferred_copy_backs = vec![DeferredCopyBack {
      function: 1,
      location: 0,
      owner: 0,
    }];
    reject(code, "a copy-back running a missing function");
    assert!(
      one_function(&[instruction(Op::Move, [u16::MAX - 1, 2, 0, 0])])
        .validate()
        .is_ok()
    );
  }

  #[test]
  fn deferred_copy_backs_run_once_unless_dropped() {
    // The copy-back function adds slot 1 to slot 0, so slot 0 counts its
    // runs.
    let run = |body: &[Instruction]| {
      let mut instructions = vec![instruction(Op::Constant, [0, 1, 0, 1])];
      instructions.extend_from_slice(body);
      let mut code = one_function(&instructions);
      let start = code.function_instructions.len() as u32;
      code.function_instructions.extend([
        instruction(Op::PlusU32, [0, 1, 0, 0]),
        instruction(Op::Return, [0, 0, 0, 0]),
      ]);
      code.functions.push(Function {
        instructions: start..start + 2,
        return_position: 0,
        arg_words: 0,
        first_arg_position: 0,
      });
      code.deferred_location_count = 1;
      code.deferred_owner_count = 1;
      code.deferred_owner_bindings = vec![u16::MAX];
      code.deferred_copy_backs = vec![DeferredCopyBack {
        function: 1,
        location: 0,
        owner: 0,
      }];
      let mut program = BytecodeProgram::without_initializing(code);
      program.prepare_to_run_function(0);
      program.execute();
      program.stack[0]
    };
    let defer = instruction(Op::Defer, [0, 0, 0, 0]);
    let resolve = instruction(Op::ResolveDeferred, [0, 0, 0, 0]);
    let resolve_owner = instruction(Op::ResolveOwner, [0, 0, 0, 0]);
    let drop = instruction(Op::DropDeferred, [0, 0, 0, 0]);
    assert_eq!(run(&[resolve]), 0);
    assert_eq!(run(&[defer, resolve, resolve]), 1);
    assert_eq!(run(&[defer, resolve_owner, resolve]), 1);
    assert_eq!(run(&[defer, drop, resolve, resolve_owner]), 0);
    assert_eq!(run(&[defer, resolve, defer, resolve]), 2);
  }

  #[test]
  fn array_access_past_the_stack_panics() {
    // An index no `CheckIndex` checked: the element would be past the stack.
    let mut program =
      BytecodeProgram::without_initializing(one_function(&[instruction(
        Op::ArrayLookup,
        [0, 1, 2, 4],
      )]));
    program.stack[1] = 1000;
    let result = catch_unwind(AssertUnwindSafe(|| {
      program.prepare_to_run_function(0);
      let _ = program.execute_with_host(&mut NoopHost);
    }));
    assert!(result.is_err());
  }
}
