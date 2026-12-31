use serde::{Deserialize, Serialize};
use std::{
  collections::{HashMap, HashSet},
  ops::Range,
  path::{Path, PathBuf},
  slice, vec,
};
use take_mut::take;
use thiserror::Error;

use std::sync::{
  Arc, Mutex, Weak,
  atomic::{AtomicU64, AtomicUsize, Ordering},
};

#[cfg(all(feature = "window", feature = "c_audio"))]
use crate::compiler::core::compile_easl_file_to_target;
use crate::compiler::effects::{
  EffectType, WindowInfoBindingSource, WindowInfoKind,
};
use crate::compiler::entry::EntryPoint;
use crate::compiler::modules::display_name;
use crate::compiler::state::StateManifest;
use crate::compiler::util::compile_word;
use crate::compiler::vertex_inputs::{
  DrawPositions, VertexInputLayout, is_draw_array,
};
use crate::compiler::{
  builtins::{
    ASSIGNMENT_OPS, ATOMIC_MUTATION_OPS, address_mode_enum, filter_mode_enum,
    short_circuit_deciding_value,
  },
  closure_lift::LiftedCaptures,
  enums::AbstractEnum,
  error::{CompileError, SourceTrace},
  expression::{Accessor, Exp, ExpKind, Number, SwizzleField},
  functions::{
    AbstractFunctionSignature, FunctionImplementationKind, FunctionSignature,
    Ownership, RefMutability,
  },
  program::{CompilerTarget, Program},
  structs::AbstractStruct,
  types::{
    BufferLayout, ConcreteArraySize, ConstGenericResolution, ExpTypeInfo, Type,
    TypeState, VariableKind, wgsl_matrix_column_stride_in_u32s,
  },
  vars::{GroupAndBinding, TopLevelVariableKind, VariableAddressSpace},
  wgsl::SAMPLE_RATE_VAR,
};
use crate::external::ExternalVars;
use crate::external_functions::next_runtime_id;
use crate::literal::type_source;
use crate::midi_out::{MidiMessage, MidiOutKind, sysex_message};
use crate::parse::{EaslMultiDocument, escape_string_literal};
use crate::precompiled::PrecompiledProgram;
use crate::preserve::PreservedState;
use crate::render_settings::{RenderSetting, RenderSettings};
use crate::thread_sync::{
  AtomicOp, AtomicWords, NativeAtomicWords, participant,
};
use crate::value_text::{
  read_value, written_string, written_struct_name, written_unitlike,
};
use crate::video::VideoRegistry;
use crate::vm::bytecode::{
  BytecodeProgram, ClampBounds, DynMemory, HeapCell, SharedAtomic, Trap,
  UnixInstant, ValueLayout, alloc_heap_cell, heap_index, heap_string_words,
  pack_2x16_float, release_heap_id, string_to_words, system_unix_time,
  unpack_2x16_float, words_to_string,
};
use crate::vm::compile::{involves_heap_values, vm_stack_size};
use crate::vm::shared_sync::{release_flat_value_ids, words_from_wire};

#[derive(Clone, PartialEq, Debug)]
pub enum Primitive {
  F32(f32),
  U32(u32),
  I32(i32),
  Bool(bool),
}

impl Primitive {
  fn as_num(self) -> f64 {
    match self {
      Primitive::F32(f) => f as f64,
      Primitive::U32(u) => u as f64,
      Primitive::I32(i) => i as f64,
      Primitive::Bool(b) => {
        if b {
          1.
        } else {
          0.
        }
      }
    }
  }
  fn cast(self, t: &Type) -> Self {
    let value = self.as_num();
    match t {
      Type::F32 => Self::F32(value as f32),
      Type::I32 => Self::I32(value as i32),
      Type::U32 => Self::U32(value as u32),
      Type::Bool => Self::Bool(value != 0.),
      _ => panic!("tried to cast primitive to non-primitive"),
    }
  }
}

#[derive(Clone, PartialEq, Debug, Error)]
pub enum InternalEvalError {
  #[error("Encountered a wildcard expression")]
  EncounteredWildcard,
  #[error("Invalid type for number literal expression")]
  InvalidNumberLiteralType,
  #[error("Floating point value encountered in integer-typed expression")]
  FloatInIntLiteral,
  #[error("Unbound name")]
  UnboundName(Arc<str>),
  #[error("Attempted to apply a non-name expression as a function")]
  AppliedNonName,
  #[error("Wrong arity. Expected {0} arguments, got {1}")]
  WrongArity(usize, usize),
  #[error("Attempted to access a field `{0}` on a non-struct")]
  AccessedFieldOnNonStruct(Arc<str>),
  #[error("Attempted to access non-existent field {0}")]
  NoSuchField(Arc<str>),
  #[error("No arm of match block matched scrutinee value")]
  NoMatchingArm,
  #[error("Attempted to create a zeroed function")]
  CantCreateZeroedFunction,
  #[error("Attempted to create a zeroed skolem")]
  CantCreateZeroedSkolem,
  #[error("Attempted to create a zeroed skolem-sized array")]
  CantCreateZeroedSkolemSizedArray,
  #[error("Attempted to array with invalid size")]
  InvalidArraySize,
  #[error("Loop conditional didn't have a boolean-typed value")]
  NonBooleanLoopCondition,
  #[error("Unrecognized struct name `{0}`")]
  UnrecognizedStructName(Arc<str>),
  #[error("Missing implementation for builtin function `{0}`")]
  UnimplementedBuiltin(Arc<str>),
  #[error("Deriviative function invoked on CPU")]
  DerivativeFunctionCantBeUsed,
  #[error("`discard` invoked on CPU")]
  Discard,
  #[error("Control flow exception `{0}` escaped to top-level")]
  ControlFlowExceptionEscapedToTopLevel(Arc<str>),
}

/// A `parse` whose text writes no value of its type.
#[derive(Clone, PartialEq, Debug, Error)]
#[error(
  "`parse` couldn't read {text} as a value of type `{type_name}`: {reason}"
)]
pub struct Unparsable {
  /// The text as a string literal, shortened when it's long.
  text: String,
  type_name: String,
  reason: String,
}

/// What `(parse text)` gives as type `t`, or with `optional`, what
/// `(try-parse text)` gives as type `t`, an `(Option T)`: `None` where
/// `parse` would fail. Both runtimes parse through it.
pub(crate) fn parse_value(
  text: &str,
  t: &Type,
  optional: bool,
) -> Result<Value, EvalError> {
  if optional {
    let Type::Enum(option) = t else {
      panic!("`try-parse` gives an `Option`")
    };
    // `None` is `Option`'s first variant, `Some` its second.
    let [none, some] = &option.variants[..] else {
      panic!("`Option` has two variants")
    };
    return Ok(match read_value(text, &some.inner_type.unwrap_known()) {
      Ok(value) => Value::Enum(some.name.clone(), Box::new(value)),
      Err(_) => Value::Enum(none.name.clone(), Box::new(Value::Unit)),
    });
  }
  read_value(text, t).map_err(|reason| {
    let mut shown: String = text.chars().take(60).collect();
    if shown.len() < text.len() {
      shown.push('…');
    }
    EvalError::Userspace(UserspaceEvalError::Unparsable(Box::new(Unparsable {
      text: format!("\"{}\"", escape_string_literal(&shown)),
      type_name: type_source(t),
      reason,
    })))
  })
}

/// The VM words of `value`, of type `t`, minting cells in `heap` for the
/// heap values it holds.
fn vm_words_minting(
  value: &Value,
  t: &Type,
  heap: &mut Vec<Option<Arc<HeapCell>>>,
  heap_free: &mut Vec<u32>,
) -> Vec<u32> {
  let layout = ValueLayout::of(t);
  if !layout.involves_heap() {
    return value.to_vm_words(t);
  }
  let mut wire = vec![];
  encode_value_wire(value, t, &mut wire);
  words_from_wire(&layout, &wire, heap, heap_free)
}

#[derive(Clone, PartialEq, Debug, Error)]
pub enum UserspaceEvalError {
  #[error("Compilation error: {0}")]
  CompilationError(Box<CompileError>),
  #[error("{0}")]
  Trap(Trap),
  #[error("{0}")]
  Unparsable(Box<Unparsable>),
  #[error(
    "`dispatch-compute-shader` was called with {count} \
     workgroups in the {dimension} dimension, but this GPU supports at most \
     {limit} workgroups per dimension. Use larger workgroups \
     (`@{{workgroup-size ...}}`), or split the work across several \
     dispatches"
  )]
  TooManyWorkgroups {
    dimension: &'static str,
    count: u32,
    limit: u32,
  },
  #[error("`window` feature not enabled")]
  WindowFeatureNotEnabled,
  #[error(
    "`start-audio` was called but no audio source was compiled for the \
     program; this run was started without audio support"
  )]
  AudioSourceMissing,
  #[error("Audio runtime error: {0}")]
  AudioRuntimeError(String),
  #[error(
    "`{0}` was called after `start-audio` or `start-listening`. Call it \
     before either: the audio streams are opened with the settings set \
     when they start"
  )]
  AudioSettingAfterStart(&'static str),
  #[error("`set-sample-rate` was called with 0 Hz; a sample rate is above 0")]
  ZeroSampleRate,
  #[error("`system-entropy` couldn't get randomness from the system: {0}")]
  SystemEntropyUnavailable(String),
  #[error("No `@cpu` entry point found")]
  NoCpuEntryPoint,
  #[error("Multiple `@cpu` entry points found, must specify a particular one")]
  MultipleCpuEntryPoints,
  #[error("Couldn't find `@cpu` entry point named {0}")]
  CpuEntryPointNotFound(Arc<str>),
  #[error("{0}")]
  RuntimeError(String),
  #[error("MIDI output error: {0}")]
  MidiOutputError(String),
}

#[derive(Clone, PartialEq, Debug, Error)]
pub enum EvalError {
  #[error(
    "Internal Interpreter Error: {0}\n\n\
     Please report this issue on github!"
  )]
  Internal(InternalEvalError),
  #[error("{0}")]
  Userspace(UserspaceEvalError),
  #[error("{0}")]
  Located(Box<LocatedEvalError>),
}

/// A userspace error and where in the program it happened.
#[derive(Clone, PartialEq, Debug)]
pub struct LocatedEvalError {
  pub error: UserspaceEvalError,
  /// The application that failed, then each call that led to it, innermost
  /// first.
  pub source_trace: SourceTrace,
  /// Set while the error leaves a function's body, until the call it leaves
  /// records itself in `source_trace`.
  leaving_call: bool,
  /// `source_trace` described against the program's documents (see
  /// `EvalError::described`).
  description: Option<String>,
}

impl std::fmt::Display for LocatedEvalError {
  fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
    write!(f, "{}", self.error)?;
    if let Some(description) = &self.description {
      write!(f, "\n{description}")?;
    }
    Ok(())
  }
}

impl EvalError {
  /// This error, if it's a userspace error with no location yet, located
  /// at the application at `source_trace`; a located error leaving a
  /// function's body records `source_trace` as the call it leaves.
  fn located_at(self, source_trace: &SourceTrace) -> Self {
    let Some(position) = &source_trace.primary_position else {
      return self;
    };
    match self {
      EvalError::Userspace(error) => {
        EvalError::Located(Box::new(LocatedEvalError {
          error,
          source_trace: position.clone().into(),
          leaving_call: false,
          description: None,
        }))
      }
      EvalError::Located(mut located) if located.leaving_call => {
        located
          .source_trace
          .secondary_positions
          .push(position.clone());
        located.leaving_call = false;
        EvalError::Located(located)
      }
      other => other,
    }
  }
  /// This error, leaving a function's body.
  fn leaving_call(self) -> Self {
    match self {
      EvalError::Located(mut located) => {
        located.leaving_call = true;
        EvalError::Located(located)
      }
      other => other,
    }
  }
  /// This error with its location described against `documents`, the
  /// documents its program was built from, so displaying it shows where it
  /// happened.
  pub fn described(self, documents: &EaslMultiDocument) -> Self {
    match self {
      EvalError::Located(mut located)
        if located.description.is_none() && !documents.sources.is_empty() =>
      {
        located.description =
          Some(located.source_trace.describe_runtime_location(documents));
        EvalError::Located(located)
      }
      other => other,
    }
  }
}

impl EvalError {
  /// This error, if it's a userspace error with no location yet, located
  /// where `program`'s last run stopped (see `BytecodeProgram::trap_site`),
  /// then described against `documents`. Code read back from bytes has no
  /// source positions, only the descriptions its source map was given
  /// before it was serialized (`Code::describe_sources`), if it was.
  fn located_in_vm(
    self,
    program: &BytecodeProgram,
    documents: &EaslMultiDocument,
  ) -> Self {
    match self {
      EvalError::Userspace(error) => {
        let source_trace = program.code.source_trace(&program.trap_site);
        if source_trace.primary_position.is_none() {
          return match program.code.describe_site(&program.trap_site) {
            Some(description) => {
              EvalError::Located(Box::new(LocatedEvalError {
                error,
                source_trace,
                leaving_call: false,
                description: Some(description),
              }))
            }
            None => EvalError::Userspace(error),
          };
        }
        EvalError::Located(Box::new(LocatedEvalError {
          error,
          source_trace,
          leaving_call: false,
          description: None,
        }))
        .described(documents)
      }
      other => other,
    }
  }
}

impl From<CompileError> for EvalError {
  fn from(e: CompileError) -> Self {
    Self::Userspace(UserspaceEvalError::CompilationError(Box::new(e)))
  }
}

impl From<UserspaceEvalError> for EvalError {
  fn from(e: UserspaceEvalError) -> Self {
    Self::Userspace(e)
  }
}

impl From<Trap> for EvalError {
  fn from(trap: Trap) -> Self {
    Self::Userspace(UserspaceEvalError::Trap(trap))
  }
}

impl From<Trap> for EvalException {
  fn from(trap: Trap) -> Self {
    EvalError::from(trap).into()
  }
}

/// WebGPU's default `maxComputeWorkgroupsPerDimension`.
const DEFAULT_MAX_COMPUTE_WORKGROUPS_PER_DIMENSION: u32 = 65535;

/// The element `index` names in a container of `length` elements, or the
/// trap both CPU runtimes report for it.
fn checked_index(index: i64, length: usize) -> Result<usize, Trap> {
  if index < 0 {
    return Err(Trap::NegativeIndex(index as i32));
  }
  if index as u64 >= length as u64 {
    return Err(Trap::IndexOutOfBounds {
      index: index as u32,
      length: length as u32,
    });
  }
  Ok(index as usize)
}

/// An index value's integer, signed or not.
fn index_value(index: &Value) -> i64 {
  match index {
    Value::Prim(Primitive::U32(u)) => *u as i64,
    Value::Prim(Primitive::I32(i)) => *i as i64,
    other => panic!("non-integer index {other:?}"),
  }
}

impl From<InternalEvalError> for EvalError {
  fn from(e: InternalEvalError) -> Self {
    Self::Internal(e)
  }
}

impl From<UserspaceEvalError> for EvalException {
  fn from(e: UserspaceEvalError) -> Self {
    EvalError::Userspace(e).into()
  }
}

impl From<InternalEvalError> for EvalException {
  fn from(e: InternalEvalError) -> Self {
    EvalError::Internal(e).into()
  }
}

use InternalEvalError::*;
use UserspaceEvalError::*;

#[derive(Clone, PartialEq, Debug)]
pub enum Function {
  StructConstructor(Vec<Arc<str>>),
  EnumConstructor(Arc<str>),
  Builtin(Arc<str>),
  Composite {
    arg_names: Vec<Arc<str>>,
    // Boxed: an inline `Exp` would make every `Value` (and every
    // `Result<Value, _>` temporary in the interpreter's frames) as large as
    // an expression node.
    expression: Box<Exp<ExpTypeInfo>>,
  },
  /// A closure with a captured scope struct. `inner` is the extracted composite
  /// function (which takes the scope struct as its first argument), and `scope`
  /// is the already-evaluated scope struct value.
  Scoped {
    inner: Box<Function>,
    scope: Box<Value>,
  },
}

impl Function {
  fn from_abstract_signature(
    f: &AbstractFunctionSignature,
    name: &Arc<str>,
    env: &EvaluationEnvironment<impl IOManager>,
  ) -> Result<Self, EvalError> {
    match &f.implementation {
      FunctionImplementationKind::Builtin { .. } => {
        Ok(Function::Builtin(name.clone()))
      }
      FunctionImplementationKind::StructConstructor => {
        Ok(Function::StructConstructor({
          let s = match env.structs.get(&f.name) {
            Some(s) => s,
            None => return Err(UnrecognizedStructName(f.name.clone()).into()),
          };
          s.fields.iter().map(|field| field.name.clone()).collect()
        }))
      }
      FunctionImplementationKind::EnumConstructor(variant_name) => {
        Ok(Function::EnumConstructor(variant_name.clone()))
      }
      FunctionImplementationKind::Composite(f) => {
        let f = f.read().unwrap();
        Ok(Function::Composite {
          arg_names: f
            .arg_names
            .iter()
            .map(|(arg_name, _)| arg_name.clone())
            .collect(),
          expression: Box::new(f.expression.clone()),
        })
      }
    }
  }
}

#[derive(Clone, PartialEq, Debug)]
pub enum Value {
  Unit,
  Prim(Primitive),
  Struct(HashMap<Arc<str>, Value>),
  Enum(Arc<str>, Box<Value>),
  Fun(Function),
  Array(Vec<Value>),
  /// A lazily-materialized array of a fixed number of zero elements.
  /// Created by `zeroed-array` to avoid allocating huge zero-filled Vecs.
  /// When uploaded to the GPU the window system clears the buffer efficiently
  /// instead of copying bytes from the CPU.
  ZeroedArray {
    length: usize,
  },
  Uninitialized,
  String(String),
  /// A texture: a reference to a GPU texture (see `TextureValue`).
  Texture(TextureValue),
  /// A sampler's settings, created by the `Sampler` constructor. Uploaded to the GPU as a
  /// `wgpu::Sampler`.
  Sampler(SamplerSettings),
}

/// A reference to a GPU texture that doesn't count as a holder of its
/// value: the GPU's own references (a binding, a queued upload, the source
/// of a pending copy). Every change to a texture's contents is queued in GPU
/// program order, so GPU work queued earlier can never observe a later
/// change, and these references never need to block one. A value holds a
/// `TextureValue` instead.
#[derive(Clone, Debug)]
pub struct TextureHandle(Arc<TextureInfo>);

#[derive(Debug)]
pub struct TextureInfo {
  /// Unique per texture; the GPU's textures are keyed by it.
  pub id: u64,
  pub width: u32,
  pub height: u32,
  /// How the GPU texture gets its initial contents, taken when the GPU
  /// creates it.
  init: Mutex<Option<TextureInit>>,
  /// How many `TextureValue`s refer to this texture.
  value_refs: AtomicUsize,
}

#[derive(Debug)]
pub enum TextureInit {
  /// RGBA8 pixels (`load-image`, video frames).
  Pixels(Vec<u8>),
  /// All zeros (`blank-texture`, and an unassigned texture var).
  Blank,
  /// The contents of another texture, as of when the copy runs in the
  /// GPU's program order.
  CopyOf(TextureHandle),
}

impl TextureHandle {
  pub fn id(&self) -> u64 {
    self.0.id
  }
  pub fn width(&self) -> u32 {
    self.0.width
  }
  pub fn height(&self) -> u32 {
    self.0.height
  }
  #[cfg(feature = "window")]
  /// Takes the initial contents; `None` once the GPU texture exists.
  pub(crate) fn take_init(&self) -> Option<TextureInit> {
    self.0.init.lock().unwrap().take()
  }
  /// `(width, height, rgba8_pixels)` of a texture the GPU hasn't created
  /// yet, when its initial contents are known without one.
  pub(crate) fn initial_pixels(&self) -> Option<(u32, u32, Vec<u8>)> {
    let (width, height) = (self.width(), self.height());
    match &*self.0.init.lock().unwrap() {
      Some(TextureInit::Pixels(data)) => Some((width, height, data.clone())),
      Some(TextureInit::Blank) => {
        Some((width, height, vec![0; (width * height * 4) as usize]))
      }
      _ => None,
    }
  }
  /// Takes the initial contents when they're pixels the GPU hasn't been
  /// given yet.
  pub(crate) fn take_initial_pixels(&self) -> Option<Vec<u8>> {
    let mut init = self.0.init.lock().unwrap();
    match init.take() {
      Some(TextureInit::Pixels(data)) => Some(data),
      other => {
        *init = other;
        None
      }
    }
  }
  /// Whether `other` refers to the same texture.
  pub(crate) fn same_texture(&self, other: &Self) -> bool {
    self.id() == other.id()
  }
  /// A weak reference, for a GPU store that frees a texture once no
  /// reference to it is left.
  pub fn downgrade(&self) -> Weak<TextureInfo> {
    Arc::downgrade(&self.0)
  }
}

impl PartialEq for TextureHandle {
  fn eq(&self, other: &Self) -> bool {
    self.same_texture(other)
  }
}

/// A texture as a value holds it: a cheap, clonable reference to a texture
/// that lives on the GPU, counted (`is_unique`). Copying a texture value
/// shares the texture; a change to its contents happens in place only when
/// no other value holds it, and otherwise goes to a copy (rendering:
/// `EvaluationEnvironment::prepare_render_target`; new pixels:
/// `assign_texture`), so textures keep value semantics.
#[derive(Debug, PartialEq)]
pub struct TextureValue(TextureHandle);

impl TextureValue {
  pub fn new(width: u32, height: u32, init: TextureInit) -> Self {
    static NEXT_ID: AtomicU64 = AtomicU64::new(0);
    Self(TextureHandle(Arc::new(TextureInfo {
      id: NEXT_ID.fetch_add(1, Ordering::Relaxed),
      width,
      height,
      init: Mutex::new(Some(init)),
      value_refs: AtomicUsize::new(1),
    })))
  }
  /// The texture, as a reference that doesn't count as a holder.
  pub fn handle(&self) -> &TextureHandle {
    &self.0
  }
  pub fn width(&self) -> u32 {
    self.0.width()
  }
  pub fn height(&self) -> u32 {
    self.0.height()
  }
  /// Whether this is the only value holding the texture, so its contents
  /// can change in place.
  pub(crate) fn is_unique(&self) -> bool {
    self.0.0.value_refs.load(Ordering::Acquire) == 1
  }
}

impl Clone for TextureValue {
  fn clone(&self) -> Self {
    self.0.0.value_refs.fetch_add(1, Ordering::AcqRel);
    Self(self.0.clone())
  }
}

impl Drop for TextureValue {
  fn drop(&mut self) {
    self.0.0.value_refs.fetch_sub(1, Ordering::AcqRel);
  }
}

/// How a sampler reads between texel centers (the builtin `FilterMode`).
#[derive(Clone, Copy, Debug, PartialEq, Eq, Default)]
pub enum SamplerFilter {
  #[default]
  Nearest,
  Linear,
}

/// How a sampler reads coordinates outside `[0, 1]` (the builtin
/// `AddressMode`).
#[derive(Clone, Copy, Debug, PartialEq, Eq, Default)]
pub enum SamplerAddress {
  #[default]
  ClampToEdge,
  Repeat,
  MirrorRepeat,
}

/// A sampler's settings. The default (an unassigned `Sampler` var) is
/// WebGPU's: nearest filtering, clamped to the edge.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Default)]
pub struct SamplerSettings {
  pub filter: SamplerFilter,
  pub address: SamplerAddress,
}

impl SamplerSettings {
  /// The settings `(Sampler filter address)` makes, from the variants'
  /// declaration-order indices (their discriminants).
  pub(crate) fn from_discriminants(filter: u32, address: u32) -> Self {
    Self {
      filter: match filter {
        0 => SamplerFilter::Nearest,
        1 => SamplerFilter::Linear,
        _ => unreachable!("FilterMode discriminant {filter}"),
      },
      address: match address {
        0 => SamplerAddress::ClampToEdge,
        1 => SamplerAddress::Repeat,
        2 => SamplerAddress::MirrorRepeat,
        _ => unreachable!("AddressMode discriminant {address}"),
      },
    }
  }

  /// Easl source that makes these settings.
  fn describe(&self) -> String {
    let filter = match self.filter {
      SamplerFilter::Nearest => "Nearest",
      SamplerFilter::Linear => "Linear",
    };
    let address = match self.address {
      SamplerAddress::ClampToEdge => "ClampToEdge",
      SamplerAddress::Repeat => "Repeat",
      SamplerAddress::MirrorRepeat => "MirrorRepeat",
    };
    format!("(Sampler FilterMode/{filter} AddressMode/{address})")
  }
}

impl Value {
  fn map_primitive_or_vec_components(
    &self,
    f: impl Fn(Primitive) -> Primitive,
  ) -> Self {
    match self {
      Value::Prim(p) => Value::Prim(f(p.clone())),
      Value::Struct(fields) => Value::Struct(
        fields
          .iter()
          .map(|(name, value)| {
            let Value::Prim(p) = value else { panic!() };
            (name.clone(), Value::Prim(f(p.clone())))
          })
          .collect(),
      ),
      _ => panic!(),
    }
  }
  fn multi_map_primitive_or_vec_components(
    values: &Vec<Value>,
    f: impl Fn(Vec<Primitive>) -> Primitive,
  ) -> Self {
    let vector_size = values
      .iter()
      .filter_map(|v| {
        if let Value::Struct(fields) = v {
          Some(fields.len())
        } else {
          None
        }
      })
      .max();
    if let Some(vector_size) = vector_size {
      Value::Struct(
        ["x", "y", "z", "w"]
          .into_iter()
          .take(vector_size)
          .map(|field_name| {
            (
              field_name.into(),
              Value::Prim(f(values
                .iter()
                .map(|value| match value {
                  Value::Prim(p) => p.clone(),
                  Value::Struct(vector) => {
                    vector.get(field_name).cloned().unwrap().unwrap_primitive()
                  }
                  _ => panic!(),
                })
                .collect())),
            )
          })
          .collect(),
      )
    } else {
      Value::Prim(f(values
        .iter()
        .map(|v| v.clone().unwrap_primitive())
        .collect()))
    }
  }
}

/// The trap an integer `/` or `%` (or `/=`, `%=`) by `divisor` hits, when
/// it or one of its components is zero.
fn integer_division_by_zero(f_name: &str, divisor: &Value) -> Option<Trap> {
  let trap = match f_name {
    "/" | "/=" => Trap::DivisionByZero,
    "%" | "%=" => Trap::RemainderByZero,
    _ => return None,
  };
  let is_integer_zero = |value: &Value| {
    matches!(
      value,
      Value::Prim(Primitive::I32(0)) | Value::Prim(Primitive::U32(0))
    )
  };
  let zero = match divisor {
    Value::Struct(components) => {
      components.iter().any(|(_, value)| is_integer_zero(value))
    }
    value => is_integer_zero(value),
  };
  zero.then_some(trap)
}

/// The trap for a `clamp` whose lower bound is above its upper one, in the
/// first component that is (`x`, `y`, `z`, `w`, as the VM checks them).
fn clamp_bounds_trap(low: &Value, high: &Value) -> Option<Trap> {
  let scalar = |low: &Value, high: &Value| match (low, high) {
    (Value::Prim(Primitive::F32(low)), Value::Prim(Primitive::F32(high))) => {
      (low > high).then(|| ClampBounds::F32 {
        low: low.to_bits(),
        high: high.to_bits(),
      })
    }
    (Value::Prim(Primitive::I32(low)), Value::Prim(Primitive::I32(high))) => {
      (low > high).then_some(ClampBounds::I32 {
        low: *low,
        high: *high,
      })
    }
    (Value::Prim(Primitive::U32(low)), Value::Prim(Primitive::U32(high))) => {
      (low > high).then_some(ClampBounds::U32 {
        low: *low,
        high: *high,
      })
    }
    _ => None,
  };
  let bounds = match (low, high) {
    (Value::Struct(lows), Value::Struct(highs)) => ["x", "y", "z", "w"]
      .into_iter()
      .find_map(|c| scalar(lows.get(c)?, highs.get(c)?)),
    _ => scalar(low, high),
  };
  bounds.map(Trap::ClampBounds)
}

fn primitive_arithmetic(
  a: Primitive,
  b: Primitive,
  f32_op: impl Fn(f32, f32) -> f32,
  i32_op: impl Fn(i32, i32) -> i32,
  u32_op: impl Fn(u32, u32) -> u32,
) -> Value {
  match (a, b) {
    (Primitive::F32(a), Primitive::F32(b)) => {
      Value::Prim(Primitive::F32(f32_op(a, b)))
    }
    (Primitive::I32(a), Primitive::I32(b)) => {
      Value::Prim(Primitive::I32(i32_op(a, b)))
    }
    (Primitive::U32(a), Primitive::U32(b)) => {
      Value::Prim(Primitive::U32(u32_op(a, b)))
    }
    _ => panic!(),
  }
}

/// Handles `get-char`, the string/codepoint conversions, and `subarray`,
/// split out of `apply_builtin_fn` for the same reason as
/// `apply_wav_builtin` below.
fn apply_sequence_builtin(
  f_name: &str,
  args: &mut Vec<(Value, Type)>,
) -> Result<Value, EvalException> {
  let number = |value: &Value| value.clone().unwrap_primitive().as_num();
  match f_name {
    "get-char" => {
      let (Value::String(s), index) = (&args[0].0, number(&args[1].0) as u32)
      else {
        panic!("get-char: expected a string")
      };
      match s.chars().nth(index as usize) {
        Some(c) => Ok(Value::String(c.to_string())),
        None => {
          let length = s.chars().count() as u32;
          Err(
            EvalError::from(UserspaceEvalError::Trap(Trap::IndexOutOfBounds {
              index,
              length,
            }))
            .into(),
          )
        }
      }
    }
    "string->codepoints" => {
      let Value::String(s) = &args[0].0 else {
        panic!("string->codepoints: expected a string")
      };
      Ok(Value::Array(
        string_to_words(s)
          .into_iter()
          .map(|word| Value::Prim(Primitive::U32(word)))
          .collect(),
      ))
    }
    "codepoints->string" => {
      let words: Vec<u32> = match &args[0].0 {
        Value::Array(elements) => {
          elements.iter().map(|e| number(e) as u32).collect()
        }
        Value::ZeroedArray { length } => vec![0; *length],
        Value::Uninitialized => vec![],
        _ => panic!("codepoints->string: expected an array"),
      };
      Ok(Value::String(words_to_string(&words)))
    }
    "subarray" => {
      let length = match &args[0].0 {
        Value::Array(elements) => elements.len(),
        Value::ZeroedArray { length } => *length,
        Value::Uninitialized => 0,
        _ => panic!("subarray: expected an array"),
      };
      let start = (number(&args[1].0) as usize).min(length);
      let end = (number(&args[2].0) as usize).min(length).max(start);
      Ok(match &args[0].0 {
        Value::Array(elements) => Value::Array(elements[start..end].to_vec()),
        Value::ZeroedArray { .. } => Value::ZeroedArray {
          length: end - start,
        },
        _ => Value::Array(vec![]),
      })
    }
    _ => panic!(),
  }
}

/// Handles `load-text`, `save-text`, `file-exists?`, and the raw-word file
/// builtins, split out of `apply_builtin_fn` for the same reason as
/// `apply_wav_builtin` below.
fn apply_text_builtin(
  f_name: &str,
  args: &mut Vec<(Value, Type)>,
) -> Result<Value, EvalException> {
  if f_name == "save-words" {
    let words = u32_words_from_value(args.remove(0).0);
    let Value::String(path) = args.remove(0).0 else {
      panic!("save-words: expected a string path")
    };
    save_words_file(&words, &path)?;
    return Ok(Value::Unit);
  }
  let mut string_arg = || match args.remove(0).0 {
    Value::String(s) => s,
    _ => panic!("{f_name}: expected a string argument"),
  };
  if f_name == "load-text" {
    return Ok(Value::String(load_text_file(&string_arg())?));
  }
  if f_name == "file-exists?" {
    return Ok(Value::Prim(Primitive::Bool(file_exists(&string_arg()))));
  }
  if f_name == "load-words" {
    return Ok(Value::Array(
      load_words_file(&string_arg())?
        .into_iter()
        .map(|word| Value::Prim(Primitive::U32(word)))
        .collect(),
    ));
  }
  if f_name == "file-size" {
    return Ok(Value::Prim(Primitive::U32(file_size(&string_arg())?)));
  }
  let text = string_arg();
  save_text_file(&text, &string_arg())?;
  Ok(Value::Unit)
}

/// A random `u32` from the OS's random source: `IOManager::system_entropy`'s
/// default.
#[cfg(not(target_arch = "wasm32"))]
fn os_entropy() -> Result<u32, EvalError> {
  getrandom::u32().map_err(|error| {
    UserspaceEvalError::SystemEntropyUnavailable(error.to_string()).into()
  })
}

/// wasm has no OS to ask: the web runtime's IO manager asks the browser.
#[cfg(target_arch = "wasm32")]
fn os_entropy() -> Result<u32, EvalError> {
  Err(
    UserspaceEvalError::SystemEntropyUnavailable(
      "this IO manager has no source of randomness".into(),
    )
    .into(),
  )
}

/// Whether `path` is a file: a directory, or anything unreachable, isn't.
/// Shared by the `file-exists?` builtin's tree-walker arm and the VM
/// runtime's `FileExists` host op.
fn file_exists(path: &str) -> bool {
  PathBuf::from(path).is_file()
}

/// The bytes of the file at `path`, four to a little-endian word, the last
/// word padded with zero bytes. Shared by the `load-words` builtin's
/// tree-walker arm and the VM runtime's `LoadWords` host op.
fn load_words_file(path: &str) -> Result<Vec<u32>, EvalError> {
  let bytes = std::fs::read(path).map_err(|e| {
    UserspaceEvalError::RuntimeError(format!(
      "load-words: failed to read \"{path}\": {e}"
    ))
  })?;
  Ok(
    bytes
      .chunks(4)
      .map(|chunk| {
        let mut word = [0u8; 4];
        word[..chunk.len()].copy_from_slice(chunk);
        u32::from_le_bytes(word)
      })
      .collect(),
  )
}

/// The size in bytes of the file at `path`. Shared by the `file-size`
/// builtin's tree-walker arm and the VM runtime's `FileSize` host op.
fn file_size(path: &str) -> Result<u32, EvalError> {
  let metadata = std::fs::metadata(path).map_err(|e| {
    UserspaceEvalError::RuntimeError(format!(
      "file-size: failed to read \"{path}\": {e}"
    ))
  })?;
  if !metadata.is_file() {
    return Err(
      UserspaceEvalError::RuntimeError(format!(
        "file-size: \"{path}\" isn't a file"
      ))
      .into(),
    );
  }
  u32::try_from(metadata.len()).map_err(|_| {
    UserspaceEvalError::RuntimeError(format!(
      "file-size: \"{path}\" is {} bytes, more than a u32 holds",
      metadata.len()
    ))
    .into()
  })
}

/// Writes `words` to the file at `path`, four little-endian bytes each,
/// replacing any file there and creating missing parent directories, like
/// `save_text_file`. Shared by the `save-words` builtin's tree-walker arm
/// and the VM runtime's `SaveWords` host op.
fn save_words_file(words: &[u32], path: &str) -> Result<(), EvalError> {
  let resolved = PathBuf::from(path);
  if let Some(parent) = resolved.parent()
    && !parent.as_os_str().is_empty()
  {
    std::fs::create_dir_all(parent).map_err(|e| {
      UserspaceEvalError::RuntimeError(format!(
        "save-words: failed to create directory for \"{path}\": {e}"
      ))
    })?;
  }
  let bytes: Vec<u8> =
    words.iter().flat_map(|word| word.to_le_bytes()).collect();
  std::fs::write(&resolved, bytes).map_err(|e| {
    UserspaceEvalError::RuntimeError(format!(
      "save-words: failed to write \"{path}\": {e}"
    ))
    .into()
  })
}

/// The UTF-8 text of the file at `path`. Shared by the `load-text`
/// builtin's tree-walker arm and the VM runtime's `LoadText` host op.
fn load_text_file(path: &str) -> Result<String, EvalError> {
  let bytes = std::fs::read(path).map_err(|e| {
    UserspaceEvalError::RuntimeError(format!(
      "load-text: failed to read \"{path}\": {e}"
    ))
  })?;
  String::from_utf8(bytes).map_err(|_| {
    UserspaceEvalError::RuntimeError(format!(
      "load-text: \"{path}\" isn't UTF-8 text"
    ))
    .into()
  })
}

/// Writes `text` to the file at `path`, replacing any file there and
/// creating missing parent directories, like `save_wav_file`. Shared by the
/// `save-text` builtin's tree-walker arm and the VM runtime's `SaveText`
/// host op.
fn save_text_file(text: &str, path: &str) -> Result<(), EvalError> {
  let resolved = PathBuf::from(path);
  if let Some(parent) = resolved.parent()
    && !parent.as_os_str().is_empty()
  {
    std::fs::create_dir_all(parent).map_err(|e| {
      UserspaceEvalError::RuntimeError(format!(
        "save-text: failed to create directory for \"{path}\": {e}"
      ))
    })?;
  }
  std::fs::write(&resolved, text).map_err(|e| {
    UserspaceEvalError::RuntimeError(format!(
      "save-text: failed to write \"{path}\": {e}"
    ))
    .into()
  })
}

/// Handles the file-I/O wav builtins (`load-wav-raw`, `get-wav-sample-rate`,
/// `save-wav`). Split out of `apply_builtin_fn` so their `Value` locals don't
/// enlarge that function's already-large debug stack frame — deeply-recursive
/// programs share it on the way down to a leaf builtin call, so a few extra
/// slots there can overflow the 8MB thread stack (as it did for the
/// `windowed_scope_upload_ordering` sync test).
fn apply_wav_builtin(
  f_name: &str,
  args: &mut Vec<(Value, Type)>,
) -> Result<Value, EvalException> {
  match f_name {
    "load-wav-raw" => {
      let Value::String(path) = args.remove(0).0 else {
        panic!("load-wav-raw: expected string path argument")
      };
      Ok(Value::Array(
        load_wav_samples_raw(&path)?
          .into_iter()
          .map(|sample| Value::Prim(Primitive::I32(sample)))
          .collect(),
      ))
    }
    "get-wav-sample-rate" => {
      let Value::String(path) = args.remove(0).0 else {
        panic!("get-wav-sample-rate: expected string path argument")
      };
      Ok(Value::Prim(Primitive::F32(
        load_wav_sample_rate(&path)? as f32
      )))
    }
    "save-wav" => {
      let Value::String(path) = args.remove(0).0 else {
        panic!("save-wav: expected string path argument")
      };
      let samples = f32_samples_from_value(args.remove(0).0);
      let Value::Prim(Primitive::F32(sample_rate)) = args.remove(0).0 else {
        panic!("save-wav: expected f32 sample rate")
      };
      save_wav_file(&path, &samples, sample_rate)?;
      Ok(Value::Unit)
    }
    _ => unreachable!("apply_wav_builtin called with non-wav builtin {f_name}"),
  }
}

/// The sample-rate builtins: setting the program's rate, which main's
/// `(sample-rate)` reads from then on, and the devices' rates.
fn apply_sample_rate_builtin<IO: IOManager>(
  f_name: &str,
  args: &[(Value, Type)],
  env: &mut EvaluationEnvironment<IO>,
) -> Result<Value, EvalException> {
  match f_name {
    "set-sample-rate" => {
      let Value::Prim(Primitive::U32(rate)) = args[0].0 else {
        panic!("set-sample-rate: expected a u32 rate")
      };
      env.set_sample_rate(rate)?;
      let name: Arc<str> = SAMPLE_RATE_VAR.into();
      if let Some(binding) =
        env.bindings.get_mut(&name).and_then(|v| v.last_mut())
      {
        binding.0 = Value::Prim(Primitive::F32(rate as f32));
        env.mark_cpu_written(&[name]);
      }
      Ok(Value::Unit)
    }
    "input-sample-rate" => {
      Ok(Value::Prim(Primitive::F32(env.io.input_sample_rate())))
    }
    _ => Ok(Value::Prim(Primitive::F32(
      env.io.output_sample_rate(env.audio_settings),
    ))),
  }
}

fn apply_builtin_fn<IO: IOManager>(
  f_name: Arc<str>,
  mut args: Vec<(Value, Type)>,
  return_type: Type,
  env: &mut EvaluationEnvironment<IO>,
) -> Result<Value, EvalException> {
  let return_type_clone = return_type.clone();
  let construct_vec = |vec_length: usize| {
    let Type::Struct(return_struct) = &return_type else {
      panic!()
    };
    let inner_type = return_struct.fields[0].field_type.unwrap_known();
    let mut inner_values: Vec<&Value> = args
      .iter()
      .flat_map(|(value, _)| match value {
        Value::Struct(fields) => ["x", "y", "z", "w"]
          .into_iter()
          .filter_map(|field| fields.get(field))
          .collect(),
        value => vec![value],
      })
      .collect();
    if inner_values.len() == 1 {
      inner_values = std::iter::repeat(inner_values[0])
        .take(vec_length)
        .collect();
    }
    Ok(Value::Struct(
      ["x", "y", "z", "w"]
        .into_iter()
        .zip(inner_values)
        .map(|(name, value)| {
          (name.into(), {
            let Value::Prim(primitive) = value else {
              panic!()
            };
            primitive.clone().cast(&inner_type).into()
          })
        })
        .collect(),
    ))
  };
  match &*f_name {
    "=" => Ok(args.remove(1).0),
    "<" | ">" | "<=" | ">=" => {
      let values = vec![args.remove(0).0, args.remove(0).0];
      Ok(Value::multi_map_primitive_or_vec_components(
        &values,
        |prims| {
          let (a, b) = (prims[0].clone().as_num(), prims[1].clone().as_num());
          Primitive::Bool(match &*f_name {
            "<" => a < b,
            ">" => a > b,
            "<=" => a <= b,
            ">=" => a >= b,
            _ => unreachable!(),
          })
        },
      ))
    }
    "==" => {
      if let (Value::String(a), Value::String(b)) = (&args[0].0, &args[1].0) {
        return Ok(Value::Prim(Primitive::Bool(a == b)));
      }
      let values = vec![args.remove(0).0, args.remove(0).0];
      Ok(Value::multi_map_primitive_or_vec_components(
        &values,
        |prims| Primitive::Bool(prims[0] == prims[1]),
      ))
    }
    "!=" | "xor" => {
      if let (Value::String(a), Value::String(b)) = (&args[0].0, &args[1].0) {
        return Ok(Value::Prim(Primitive::Bool(a != b)));
      }
      let values = vec![args.remove(0).0, args.remove(0).0];
      Ok(Value::multi_map_primitive_or_vec_components(
        &values,
        |prims| Primitive::Bool(prims[0] != prims[1]),
      ))
    }
    "not" | "!" => Ok(Value::multi_map_primitive_or_vec_components(
      &vec![args.remove(0).0],
      |prims| match prims[0] {
        Primitive::Bool(b) => Primitive::Bool(!b),
        _ => panic!("`!` takes bools"),
      },
    )),
    "&&" | "||" | "and" | "or" => {
      match (
        args.remove(0).0.unwrap_primitive(),
        args.remove(0).0.unwrap_primitive(),
      ) {
        (Primitive::Bool(a), Primitive::Bool(b)) => {
          Ok(Value::Prim(Primitive::Bool(match &*f_name {
            "&&" | "and" => a && b,
            "||" | "or" => a || b,
            _ => unreachable!(),
          })))
        }
        _ => panic!(),
      }
    }
    "atan2" => {
      let Value::Prim(Primitive::F32(y)) = args[0].0 else {
        panic!()
      };
      let Value::Prim(Primitive::F32(x)) = args[1].0 else {
        panic!()
      };
      Ok(Value::Prim(Primitive::F32(y.atan2(x))))
    }
    "sin" | "cos" | "tan" | "sinh" | "cosh" | "tanh" | "asin" | "acos"
    | "atan" | "asinh" | "acosh" | "atanh" => Ok(
      Value::map_primitive_or_vec_components(&args[0].0, |value| {
        let Primitive::F32(x) = value else { panic!() };
        Primitive::F32(match &*f_name {
          "sin" => x.sin(),
          "cos" => x.cos(),
          "tan" => x.tan(),
          "sinh" => x.sinh(),
          "cosh" => x.cosh(),
          "tanh" => x.tanh(),
          "asin" => x.asin(),
          "acos" => x.acos(),
          "atan" => x.atan(),
          "asinh" => x.asinh(),
          "acosh" => x.acosh(),
          "atanh" => x.atanh(),
          _ => unreachable!(),
        })
      }),
    ),
    "-" if args.len() == 1 => Ok(
      args
        .remove(0)
        .0
        .map_primitive_or_vec_components(|p| match p {
          Primitive::F32(f) => Primitive::F32(-f),
          Primitive::I32(i) => Primitive::I32(i.wrapping_neg()),
          _ => panic!(),
        }),
    ),
    "/" if args.len() == 1 => Ok(
      args
        .remove(0)
        .0
        .map_primitive_or_vec_components(|p| match p {
          Primitive::F32(f) => Primitive::F32(1. / f),
          _ => panic!(),
        }),
    ),
    "+" | "+=" | "-" | "-=" | "*" | "*=" | "/" | "/=" | "%" | "%=" | "min"
    | "max" => {
      if let Some(trap) = integer_division_by_zero(&f_name, &args[1].0) {
        return Err(trap.into());
      }
      let operator = |a: &Primitive, b: &Primitive| {
        primitive_arithmetic(
          a.clone(),
          b.clone(),
          match &*f_name {
            "+" | "+=" => |a, b| a + b,
            "-" | "-=" => |a, b| a - b,
            "*" | "*=" => |a, b| a * b,
            "/" | "/=" => |a, b| a / b,
            "%" | "%=" => |a, b| a % b,
            "min" => |a: f32, b: f32| a.min(b),
            "max" => |a: f32, b: f32| a.max(b),
            _ => unreachable!(),
          },
          // Integer arithmetic wraps, as in WGSL and the VM.
          match &*f_name {
            "+" | "+=" => |a: i32, b: i32| a.wrapping_add(b),
            "-" | "-=" => |a: i32, b: i32| a.wrapping_sub(b),
            "*" | "*=" => |a: i32, b: i32| a.wrapping_mul(b),
            "/" | "/=" => |a: i32, b: i32| a.wrapping_div(b),
            "%" | "%=" => |a: i32, b: i32| a.wrapping_rem(b),
            "min" => |a: i32, b: i32| a.min(b),
            "max" => |a: i32, b: i32| a.max(b),
            _ => unreachable!(),
          },
          match &*f_name {
            "+" | "+=" => |a: u32, b: u32| a.wrapping_add(b),
            "-" | "-=" => |a: u32, b: u32| a.wrapping_sub(b),
            "*" | "*=" => |a: u32, b: u32| a.wrapping_mul(b),
            "/" | "/=" => |a: u32, b: u32| a / b,
            "%" | "%=" => |a: u32, b: u32| a % b,
            "min" => |a: u32, b: u32| a.min(b),
            "max" => |a: u32, b: u32| a.max(b),
            _ => unreachable!(),
          },
        )
      };
      match (&args[0].0, &args[1].0) {
        (Value::Prim(a), Value::Prim(b)) => Ok(operator(a, b)),
        (Value::Prim(scalar), Value::Struct(vector)) => Ok(Value::Struct(
          vector
            .iter()
            .map(|(name, value)| {
              (name.clone(), {
                operator(scalar, &value.clone().unwrap_primitive())
              })
            })
            .collect(),
        )),
        (Value::Struct(vector), Value::Prim(scalar)) => Ok(Value::Struct(
          vector
            .iter()
            .map(|(name, value)| {
              (name.clone(), {
                operator(&value.clone().unwrap_primitive(), scalar)
              })
            })
            .collect(),
        )),
        (Value::Struct(a), Value::Struct(b)) => Ok(Value::Struct(
          a.iter()
            .map(|(name, value)| {
              (
                name.clone(),
                operator(
                  &value.clone().unwrap_primitive(),
                  &b.get(name).unwrap().clone().unwrap_primitive(),
                ),
              )
            })
            .collect(),
        )),
        // Matrix + matrix, matrix - matrix (component-wise on columns)
        (Value::Array(a), Value::Array(b))
          if matches!(&*f_name, "+" | "+=" | "-" | "-=") =>
        {
          Ok(Value::Array(
            a.iter()
              .zip(b.iter())
              .map(|(col_a, col_b)| {
                let (Value::Struct(va), Value::Struct(vb)) = (col_a, col_b)
                else {
                  panic!()
                };
                Value::Struct(
                  va.iter()
                    .map(|(name, value)| {
                      (
                        name.clone(),
                        operator(
                          &value.clone().unwrap_primitive(),
                          &vb.get(name).unwrap().clone().unwrap_primitive(),
                        ),
                      )
                    })
                    .collect(),
                )
              })
              .collect(),
          ))
        }
        // Scalar * matrix, matrix * scalar
        (Value::Prim(scalar), Value::Array(cols))
        | (Value::Array(cols), Value::Prim(scalar)) => Ok(Value::Array(
          cols
            .iter()
            .map(|col| {
              let Value::Struct(v) = col else { panic!() };
              Value::Struct(
                v.iter()
                  .map(|(name, value)| {
                    (
                      name.clone(),
                      operator(scalar, &value.clone().unwrap_primitive()),
                    )
                  })
                  .collect(),
              )
            })
            .collect(),
        )),
        // Matrix * vector: result[i] = sum_j(mat[j][i] * v[j])
        (Value::Array(cols), Value::Struct(v)) => {
          let row_fields: Vec<&str> = ["x", "y", "z", "w"]
            .into_iter()
            .filter(|f| cols[0].as_struct().contains_key(*f))
            .collect();
          let v_fields: Vec<&str> = ["x", "y", "z", "w"]
            .into_iter()
            .filter(|f| v.contains_key(*f))
            .collect();
          Ok(Value::Struct(
            row_fields
              .iter()
              .map(|row_field| {
                let mut acc: Option<Value> = None;
                for (col, &v_field) in cols.iter().zip(v_fields.iter()) {
                  let product = operator(
                    &col
                      .as_struct()
                      .get(*row_field)
                      .unwrap()
                      .clone()
                      .unwrap_primitive(),
                    &v.get(v_field).unwrap().clone().unwrap_primitive(),
                  );
                  acc = Some(match acc {
                    None => product,
                    Some(a) => primitive_arithmetic(
                      a.unwrap_primitive(),
                      product.unwrap_primitive(),
                      |a, b| a + b,
                      |a, b| a + b,
                      |a, b| a + b,
                    ),
                  });
                }
                ((*row_field).into(), acc.unwrap())
              })
              .collect(),
          ))
        }
        // Vector * matrix: result[j] = dot(v, col_j)
        (Value::Struct(v), Value::Array(cols)) => {
          let v_fields: Vec<&str> = ["x", "y", "z", "w"]
            .into_iter()
            .filter(|f| v.contains_key(*f))
            .collect();
          Ok(Value::Struct(
            ["x", "y", "z", "w"]
              .into_iter()
              .zip(cols.iter())
              .map(|(out_field, col)| {
                let col = col.as_struct();
                let mut acc: Option<Value> = None;
                for &v_field in &v_fields {
                  let product = operator(
                    &v.get(v_field).unwrap().clone().unwrap_primitive(),
                    &col.get(v_field).unwrap().clone().unwrap_primitive(),
                  );
                  acc = Some(match acc {
                    None => product,
                    Some(a) => primitive_arithmetic(
                      a.unwrap_primitive(),
                      product.unwrap_primitive(),
                      |a, b| a + b,
                      |a, b| a + b,
                      |a, b| a + b,
                    ),
                  });
                }
                (out_field.into(), acc.unwrap())
              })
              .collect(),
          ))
        }
        // Matrix * matrix: result_col_j = mat_a * col_j(mat_b)
        (Value::Array(a_cols), Value::Array(b_cols)) => {
          let a_row_fields: Vec<&str> = ["x", "y", "z", "w"]
            .into_iter()
            .filter(|f| a_cols[0].as_struct().contains_key(*f))
            .collect();
          Ok(Value::Array(
            b_cols
              .iter()
              .map(|b_col| {
                let b_col = b_col.as_struct();
                let b_fields: Vec<&str> = ["x", "y", "z", "w"]
                  .into_iter()
                  .filter(|f| b_col.contains_key(*f))
                  .collect();
                Value::Struct(
                  a_row_fields
                    .iter()
                    .map(|row_field| {
                      let mut acc: Option<Value> = None;
                      for (a_col, &b_field) in
                        a_cols.iter().zip(b_fields.iter())
                      {
                        let product = operator(
                          &a_col
                            .as_struct()
                            .get(*row_field)
                            .unwrap()
                            .clone()
                            .unwrap_primitive(),
                          &b_col
                            .get(b_field)
                            .unwrap()
                            .clone()
                            .unwrap_primitive(),
                        );
                        acc = Some(match acc {
                          None => product,
                          Some(a) => primitive_arithmetic(
                            a.unwrap_primitive(),
                            product.unwrap_primitive(),
                            |a, b| a + b,
                            |a, b| a + b,
                            |a, b| a + b,
                          ),
                        });
                      }
                      ((*row_field).into(), acc.unwrap())
                    })
                    .collect(),
                )
              })
              .collect(),
          ))
        }
        _ => panic!(),
      }
    }
    "vec2" | "vec2f" | "vec2i" | "vec2u" | "vec2b" => construct_vec(2),
    "vec3" | "vec3f" | "vec3i" | "vec3u" | "vec3b" => construct_vec(3),
    "vec4" | "vec4f" | "vec4i" | "vec4u" | "vec4b" => construct_vec(4),
    name if name.starts_with("mat") => {
      // Parse matNxM dimensions from the name
      let dims: Vec<usize> = name
        .trim_start_matches("mat")
        .trim_end_matches(|c: char| c.is_alphabetic())
        .split('x')
        .map(|s| s.parse().unwrap())
        .collect();
      let (num_cols, num_rows) = (dims[0], dims[1]);
      let values: Vec<Value> = args.into_iter().map(|(v, _)| v).collect();
      if values.len() == num_cols * num_rows {
        // Scalar constructor: group scalars into column vectors
        let columns: Vec<Value> = values
          .chunks(num_rows)
          .map(|col_scalars| {
            Value::Struct(
              ["x", "y", "z", "w"]
                .iter()
                .zip(col_scalars)
                .map(|(name, value)| ((*name).into(), value.clone()))
                .collect(),
            )
          })
          .collect();
        Ok(Value::Array(columns))
      } else if values.len() == num_cols {
        // Column vector constructor
        Ok(Value::Array(values))
      } else {
        panic!("invalid matrix constructor argument count")
      }
    }
    "length" => {
      if let Value::String(s) = &args[0].0 {
        return Ok(Value::Prim(Primitive::U32(s.chars().count() as u32)));
      }
      let Value::Struct(s) = &args[0].0 else {
        panic!()
      };
      let mut sum = 0.;
      for f in ["x", "y", "z", "w"] {
        if let Some(value) = s.get(f) {
          let value = value.clone().unwrap_primitive().as_num();
          sum += value * value;
        }
      }
      Ok(Value::Prim(Primitive::F32(sum.sqrt() as f32)))
    }
    "distance" => {
      let Value::Struct(a) = &args[0].0 else {
        panic!()
      };
      let Value::Struct(b) = &args[1].0 else {
        panic!()
      };
      let mut sum = 0.;
      for f in ["x", "y", "z", "w"] {
        if let Some(value_a) = a.get(f) {
          let value_a = value_a.clone().unwrap_primitive().as_num();
          let value_b = b.get(f).unwrap().clone().unwrap_primitive().as_num();
          let diff = value_a - value_b;
          sum += diff * diff;
        }
      }
      Ok(Value::Prim(Primitive::F32(sum.sqrt() as f32)))
    }
    "normalize" => {
      let Value::Struct(s) = &args[0].0 else {
        panic!()
      };
      let mut sum = 0.;
      for f in ["x", "y", "z", "w"] {
        if let Some(value) = s.get(f) {
          let value = value.clone().unwrap_primitive().as_num();
          sum += value * value;
        }
      }
      let length = sum.sqrt();
      Ok(Value::Struct(
        s.iter()
          .map(|(f, value)| {
            (
              f.clone(),
              Value::Prim(Primitive::F32(
                (value.clone().unwrap_primitive().as_num() / length) as f32,
              )),
            )
          })
          .collect(),
      ))
    }
    "dot" => {
      let Value::Struct(a) = &args[0].0 else {
        panic!()
      };
      let Value::Struct(b) = &args[1].0 else {
        panic!()
      };
      let mut sum = 0.;
      for f in ["x", "y", "z", "w"] {
        if let Some(value_a) = a.get(f) {
          let value_a = value_a.clone().unwrap_primitive().as_num();
          let value_b = b.get(f).unwrap().clone().unwrap_primitive().as_num();
          sum += value_a * value_b;
        }
      }
      Ok(Value::Prim(Primitive::F32(sum as f32)))
    }
    "cross" => {
      let Value::Struct(a) = &args[0].0 else {
        panic!()
      };
      let Value::Struct(b) = &args[1].0 else {
        panic!()
      };
      let get = |s: &HashMap<Arc<str>, Value>, f: &str| -> f64 {
        s.get(f).unwrap().clone().unwrap_primitive().as_num()
      };
      let ax = get(a, "x");
      let ay = get(a, "y");
      let az = get(a, "z");
      let bx = get(b, "x");
      let by = get(b, "y");
      let bz = get(b, "z");
      Ok(Value::Struct(
        [
          (
            Arc::from("x"),
            Value::Prim(Primitive::F32((ay * bz - az * by) as f32)),
          ),
          (
            Arc::from("y"),
            Value::Prim(Primitive::F32((az * bx - ax * bz) as f32)),
          ),
          (
            Arc::from("z"),
            Value::Prim(Primitive::F32((ax * by - ay * bx) as f32)),
          ),
        ]
        .into_iter()
        .collect(),
      ))
    }
    "reflect" => {
      let Value::Struct(e1) = &args[0].0 else {
        panic!()
      };
      let Value::Struct(e2) = &args[1].0 else {
        panic!()
      };
      // reflect(e1, e2) = e1 - 2 * dot(e2, e1) * e2
      let mut dot_val = 0.0_f64;
      for f in ["x", "y", "z", "w"] {
        if let Some(v1) = e1.get(f) {
          let v1 = v1.clone().unwrap_primitive().as_num();
          let v2 = e2.get(f).unwrap().clone().unwrap_primitive().as_num();
          dot_val += v2 * v1;
        }
      }
      Ok(Value::Struct(
        e1.iter()
          .map(|(f, value)| {
            let v1 = value.clone().unwrap_primitive().as_num();
            let v2 = e2.get(f).unwrap().clone().unwrap_primitive().as_num();
            (
              f.clone(),
              Value::Prim(Primitive::F32((v1 - 2.0 * dot_val * v2) as f32)),
            )
          })
          .collect(),
      ))
    }
    "refract" => {
      let Value::Struct(e1) = &args[0].0 else {
        panic!()
      };
      let Value::Struct(e2) = &args[1].0 else {
        panic!()
      };
      let Value::Prim(Primitive::F32(eta)) = &args[2].0 else {
        panic!()
      };
      let eta = *eta as f64;
      // dot(e2, e1)
      let mut dot_val = 0.0_f64;
      for f in ["x", "y", "z", "w"] {
        if let Some(v2) = e2.get(f) {
          let v2 = v2.clone().unwrap_primitive().as_num();
          let v1 = e1.get(f).unwrap().clone().unwrap_primitive().as_num();
          dot_val += v2 * v1;
        }
      }
      let k = 1.0 - eta * eta * (1.0 - dot_val * dot_val);
      if k < 0.0 {
        // Total internal reflection: return zero vector
        Ok(Value::Struct(
          e1.iter()
            .map(|(f, _)| (f.clone(), Value::Prim(Primitive::F32(0.0))))
            .collect(),
        ))
      } else {
        let coeff = eta * dot_val + k.sqrt();
        Ok(Value::Struct(
          e1.iter()
            .map(|(f, value)| {
              let v1 = value.clone().unwrap_primitive().as_num();
              let v2 = e2.get(f).unwrap().clone().unwrap_primitive().as_num();
              (
                f.clone(),
                Value::Prim(Primitive::F32((eta * v1 - coeff * v2) as f32)),
              )
            })
            .collect(),
        ))
      }
    }
    "face-forward" => {
      let Value::Struct(e1) = &args[0].0 else {
        panic!()
      };
      let Value::Struct(e2) = &args[1].0 else {
        panic!()
      };
      let Value::Struct(e3) = &args[2].0 else {
        panic!()
      };
      let mut dot_val = 0.0_f64;
      for f in ["x", "y", "z", "w"] {
        if let Some(v2) = e2.get(f) {
          let v2 = v2.clone().unwrap_primitive().as_num();
          let v3 = e3.get(f).unwrap().clone().unwrap_primitive().as_num();
          dot_val += v2 * v3;
        }
      }
      if dot_val < 0.0 {
        Ok(Value::Struct(e1.clone()))
      } else {
        Ok(Value::Struct(
          e1.iter()
            .map(|(f, v)| {
              let Primitive::F32(x) = v.clone().unwrap_primitive() else {
                panic!()
              };
              (f.clone(), Value::Prim(Primitive::F32(-x)))
            })
            .collect(),
        ))
      }
    }
    "determinant" => {
      let Value::Array(cols) = &args[0].0 else {
        panic!()
      };
      let n = cols.len();
      let get = |col: usize, row: &str| -> f64 {
        cols[col]
          .as_struct()
          .get(row)
          .unwrap()
          .clone()
          .unwrap_primitive()
          .as_num()
      };
      let det = if n == 2 {
        get(0, "x") * get(1, "y") - get(0, "y") * get(1, "x")
      } else if n == 3 {
        let (a00, a10, a20) = (get(0, "x"), get(0, "y"), get(0, "z"));
        let (a01, a11, a21) = (get(1, "x"), get(1, "y"), get(1, "z"));
        let (a02, a12, a22) = (get(2, "x"), get(2, "y"), get(2, "z"));
        a00 * (a11 * a22 - a12 * a21) - a01 * (a10 * a22 - a12 * a20)
          + a02 * (a10 * a21 - a11 * a20)
      } else if n == 4 {
        let g = |c: usize, r: &str| get(c, r);
        let s0 = g(0, "x") * g(1, "y") - g(1, "x") * g(0, "y");
        let s1 = g(0, "x") * g(2, "y") - g(2, "x") * g(0, "y");
        let s2 = g(0, "x") * g(3, "y") - g(3, "x") * g(0, "y");
        let s3 = g(1, "x") * g(2, "y") - g(2, "x") * g(1, "y");
        let s4 = g(1, "x") * g(3, "y") - g(3, "x") * g(1, "y");
        let s5 = g(2, "x") * g(3, "y") - g(3, "x") * g(2, "y");
        let c5 = g(2, "z") * g(3, "w") - g(3, "z") * g(2, "w");
        let c4 = g(1, "z") * g(3, "w") - g(3, "z") * g(1, "w");
        let c3 = g(1, "z") * g(2, "w") - g(2, "z") * g(1, "w");
        let c2 = g(0, "z") * g(3, "w") - g(3, "z") * g(0, "w");
        let c1 = g(0, "z") * g(2, "w") - g(2, "z") * g(0, "w");
        let c0 = g(0, "z") * g(1, "w") - g(1, "z") * g(0, "w");
        s0 * c5 - s1 * c4 + s2 * c3 + s3 * c2 - s4 * c1 + s5 * c0
      } else {
        panic!("determinant: unsupported matrix size {n}")
      };
      Ok(Value::Prim(Primitive::F32(det as f32)))
    }
    "transpose" => {
      let Value::Array(cols) = &args[0].0 else {
        panic!()
      };
      let num_cols = cols.len();
      let row_fields: Vec<&str> = ["x", "y", "z", "w"]
        .into_iter()
        .filter(|f| cols[0].as_struct().contains_key(*f))
        .collect();
      let col_fields: Vec<&str> = ["x", "y", "z", "w"][..num_cols].to_vec();
      let new_cols: Vec<Value> = row_fields
        .iter()
        .map(|row_field| {
          Value::Struct(
            col_fields
              .iter()
              .enumerate()
              .map(|(col_idx, col_field)| {
                let v =
                  cols[col_idx].as_struct().get(*row_field).unwrap().clone();
                ((*col_field).into(), v)
              })
              .collect(),
          )
        })
        .collect();
      Ok(Value::Array(new_cols))
    }
    "f32" => {
      let Value::Prim(x) = &args[0].0 else { panic!() };
      Ok(Value::Prim(Primitive::F32(x.clone().as_num() as f32)))
    }
    "i32" => {
      let Value::Prim(x) = &args[0].0 else { panic!() };
      let x = x.clone().as_num();
      Ok(Value::Prim(Primitive::I32(if x <= i32::MIN as f64 {
        i32::MIN
      } else if x >= i32::MAX as f64 {
        i32::MAX
      } else {
        x as i32
      })))
    }
    "u32" => {
      let Value::Prim(x) = &args[0].0 else { panic!() };
      let x = x.clone().as_num();
      Ok(Value::Prim(Primitive::U32(if x < 0. {
        0u32
      } else if x >= u32::MAX as f64 {
        u32::MAX
      } else {
        x as u32
      })))
    }
    "bool" => {
      let Value::Prim(x) = &args[0].0 else { panic!() };
      Ok(Value::Prim(Primitive::Bool(x.clone().as_num() != 0.)))
    }
    "abs" => Ok(args[0].0.map_primitive_or_vec_components(|p| match p {
      Primitive::F32(f) => Primitive::F32(f.abs()),
      Primitive::I32(i) => Primitive::I32(i.abs()),
      other => other,
    })),
    "sign" => Ok(args[0].0.map_primitive_or_vec_components(|p| match p {
      Primitive::F32(f) => Primitive::F32(if f == 0. {
        0.
      } else if f > 0. {
        1.
      } else {
        -1.
      }),
      Primitive::I32(i) => Primitive::I32(if i == 0 {
        0
      } else if i > 0 {
        1
      } else {
        -1
      }),
      other => other,
    })),
    "floor" | "ceil" | "round" | "fract" | "sqrt" | "trunc" | "saturate"
    | "degrees" | "radians" | "inverse-sqrt" => {
      Ok(args[0].0.map_primitive_or_vec_components(|p| {
        let Primitive::F32(x) = p else { panic!() };
        Primitive::F32(match &*f_name {
          "floor" => x.floor(),
          "ceil" => x.ceil(),
          // WGSL rounds ties to even, and defines `fract` as `x - floor(x)`.
          "round" => x.round_ties_even(),
          "fract" => x - x.floor(),
          "sqrt" => x.sqrt(),
          "trunc" => x.trunc(),
          "saturate" => x.clamp(0., 1.),
          "degrees" => x.to_degrees(),
          "radians" => x.to_radians(),
          "inverse-sqrt" => 1.0 / x.sqrt(),
          _ => panic!(),
        })
      }))
    }
    "&" | "&=" | "|" | "|=" | "^" | "^=" | "<<" | "<<=" | ">>" | ">>=" => {
      // A shift's amount is a `u32` whatever the shifted value's type, and
      // only its low 5 bits count, as in WGSL. `&`, `|`, and `^` also take
      // bools.
      let operator = |a: &Primitive, b: &Primitive| match (a, b) {
        (Primitive::Bool(a), Primitive::Bool(b)) => {
          Value::Prim(Primitive::Bool(match &*f_name {
            "&" | "&=" => a & b,
            "|" | "|=" => a | b,
            "^" => a ^ b,
            _ => unreachable!(),
          }))
        }
        (Primitive::I32(a), Primitive::I32(b)) => {
          Value::Prim(Primitive::I32(match &*f_name {
            "&" | "&=" => a & b,
            "|" | "|=" => a | b,
            "^" | "^=" => a ^ b,
            _ => unreachable!(),
          }))
        }
        (Primitive::I32(a), Primitive::U32(b)) => {
          Value::Prim(Primitive::I32(match &*f_name {
            "<<" | "<<=" => a << (b & 31),
            ">>" | ">>=" => a >> (b & 31),
            _ => unreachable!(),
          }))
        }
        (Primitive::U32(a), Primitive::U32(b)) => {
          Value::Prim(Primitive::U32(match &*f_name {
            "&" | "&=" => a & b,
            "|" | "|=" => a | b,
            "^" | "^=" => a ^ b,
            "<<" | "<<=" => a << (b & 31),
            ">>" | ">>=" => a >> (b & 31),
            _ => unreachable!(),
          }))
        }
        _ => panic!("bitwise ops require integer types"),
      };
      match (&args[0].0, &args[1].0) {
        (Value::Prim(a), Value::Prim(b)) => Ok(operator(a, b)),
        (Value::Prim(scalar), Value::Struct(vector)) => Ok(Value::Struct(
          vector
            .iter()
            .map(|(name, value)| {
              (
                name.clone(),
                operator(scalar, &value.clone().unwrap_primitive()),
              )
            })
            .collect(),
        )),
        (Value::Struct(vector), Value::Prim(scalar)) => Ok(Value::Struct(
          vector
            .iter()
            .map(|(name, value)| {
              (
                name.clone(),
                operator(&value.clone().unwrap_primitive(), scalar),
              )
            })
            .collect(),
        )),
        (Value::Struct(a), Value::Struct(b)) => Ok(Value::Struct(
          a.iter()
            .map(|(name, value)| {
              (
                name.clone(),
                operator(
                  &value.clone().unwrap_primitive(),
                  &b.get(name).unwrap().clone().unwrap_primitive(),
                ),
              )
            })
            .collect(),
        )),
        _ => panic!(),
      }
    }
    "pow" => Ok(Value::multi_map_primitive_or_vec_components(
      &args.into_iter().map(|(v, _)| v).collect(),
      |mut values| {
        let pow = values.remove(1);
        let base = values.remove(0);
        match (base, pow) {
          (Primitive::F32(base), Primitive::F32(pow)) => {
            Primitive::F32(base.powf(pow))
          }
          (Primitive::U32(base), Primitive::U32(pow)) => {
            Primitive::U32(base.pow(pow))
          }
          (Primitive::I32(base), Primitive::I32(pow)) => {
            Primitive::I32(base.pow(pow.abs() as u32))
          }
          _ => panic!(),
        }
      },
    )),
    "mix" => Ok(Value::multi_map_primitive_or_vec_components(
      &args.into_iter().map(|(v, _)| v).collect(),
      |mut values| {
        let p = values.remove(2);
        let b = values.remove(1);
        let a = values.remove(0);
        match (a, b, p) {
          (Primitive::F32(a), Primitive::F32(b), Primitive::F32(p)) => {
            Primitive::F32(a * (1. - p) + b * p)
          }
          _ => panic!(),
        }
      },
    )),
    "clamp" => {
      if let Some(trap) = clamp_bounds_trap(&args[1].0, &args[2].0) {
        return Err(trap.into());
      }
      Ok(Value::multi_map_primitive_or_vec_components(
        &args.into_iter().map(|(v, _)| v).collect(),
        |mut values| {
          let max = values.remove(2);
          let min = values.remove(1);
          let x = values.remove(0);
          // `min(max(x, low), high)`, as WGSL defines it (and the VM does).
          match (x, min, max) {
            (Primitive::F32(x), Primitive::F32(min), Primitive::F32(max)) => {
              Primitive::F32(x.max(min).min(max))
            }
            (Primitive::I32(x), Primitive::I32(min), Primitive::I32(max)) => {
              Primitive::I32(x.max(min).min(max))
            }
            (Primitive::U32(x), Primitive::U32(min), Primitive::U32(max)) => {
              Primitive::U32(x.max(min).min(max))
            }
            _ => panic!(),
          }
        },
      ))
    }
    "smoothstep" => Ok(Value::multi_map_primitive_or_vec_components(
      &args.into_iter().map(|(v, _)| v).collect(),
      |mut values| {
        let x = values.remove(2);
        let max = values.remove(1);
        let min = values.remove(0);
        match (min, max, x) {
          (Primitive::F32(min), Primitive::F32(max), Primitive::F32(x)) => {
            let t = ((x - min) / (max - min)).clamp(0., 1.);
            Primitive::F32(t * t * (3. - 2. * t))
          }
          _ => panic!(),
        }
      },
    )),
    "step" => Ok(Value::multi_map_primitive_or_vec_components(
      &args.into_iter().map(|(v, _)| v).collect(),
      |mut values| {
        let x = values.remove(1);
        let edge = values.remove(0);
        match (edge, x) {
          (Primitive::F32(edge), Primitive::F32(x)) => {
            Primitive::F32(if edge <= x { 1. } else { 0. })
          }
          _ => panic!(),
        }
      },
    )),
    "fma" => Ok(Value::multi_map_primitive_or_vec_components(
      &args.into_iter().map(|(v, _)| v).collect(),
      |mut values| {
        let c = values.remove(2);
        let b = values.remove(1);
        let a = values.remove(0);
        match (a, b, c) {
          (Primitive::F32(a), Primitive::F32(b), Primitive::F32(c)) => {
            Primitive::F32(a * b + c)
          }
          _ => panic!(),
        }
      },
    )),
    "exp" | "exp2" | "log" | "log2" => Ok(Value::Prim(Primitive::F32(
      match args.remove(0).0.unwrap_primitive() {
        Primitive::F32(x) => match &*f_name {
          "exp" => x.exp(),
          "exp2" => x.exp2(),
          "log" => x.ln(),
          "log2" => x.log2(),
          _ => unreachable!(),
        },
        _ => panic!(),
      },
    ))),
    "ldexp" => {
      let Value::Prim(Primitive::F32(e)) = args[0].0 else {
        panic!()
      };
      let Value::Prim(Primitive::I32(exp)) = args[1].0 else {
        panic!()
      };
      Ok(Value::Prim(Primitive::F32(e * (2.0f32).powi(exp))))
    }
    "any" | "all" => Ok(Value::Prim(Primitive::Bool(match args.remove(0).0 {
      Value::Struct(fields) => ["x", "y", "z", "w"]
        .into_iter()
        .filter_map(|name| {
          fields.get(name).map(|value| {
            let Primitive::Bool(b) = value.clone().unwrap_primitive() else {
              panic!()
            };
            b
          })
        })
        .reduce(|a, b| match &*f_name {
          "any" => a || b,
          "all" => a && b,
          _ => panic!(),
        })
        .unwrap(),
      _ => panic!(),
    }))),
    name if name.starts_with("bitcast") => {
      let target_scalar_type = match &return_type_clone {
        Type::F32 | Type::I32 | Type::U32 => return_type_clone.clone(),
        Type::Struct(s) => s.fields[0].field_type.unwrap_known(),
        _ => panic!("bitcast to unsupported type"),
      };
      let bitcast_prim = |p: Primitive| -> Primitive {
        let bits: u32 = match p {
          Primitive::F32(f) => f.to_bits(),
          Primitive::I32(i) => i as u32,
          Primitive::U32(u) => u,
          _ => panic!("bitcast from unsupported type"),
        };
        match &target_scalar_type {
          Type::F32 => Primitive::F32(f32::from_bits(bits)),
          Type::I32 => Primitive::I32(bits as i32),
          Type::U32 => Primitive::U32(bits),
          _ => panic!("bitcast to unsupported scalar type"),
        }
      };
      Ok(args[0].0.map_primitive_or_vec_components(bitcast_prim))
    }
    "array-length" => {
      let len = match &args[0].0 {
        Value::Array(arr) => arr.len(),
        Value::ZeroedArray { length } => *length,
        _ => panic!("array-length called on non-array"),
      };
      Ok(Value::Prim(Primitive::U32(len as u32)))
    }
    "dpdx" | "dpdy" | "dpdx-coarse" | "dpdy-coarse" | "dpdx-fine"
    | "dpdy-fine" => {
      Err(DerivativeFunctionCantBeUsed.into())
      // These should have an effect that isn't handled by default on the CPU
      // so that this is a compile-time error instead
    }
    // --- bit_manipulation_functions ---
    "count-leading-zeros" => {
      Ok(args[0].0.map_primitive_or_vec_components(|p| match p {
        Primitive::U32(v) => Primitive::U32(v.leading_zeros()),
        Primitive::I32(v) => Primitive::I32(v.leading_zeros() as i32),
        _ => panic!(),
      }))
    }
    "count-trailing-zeros" => {
      Ok(args[0].0.map_primitive_or_vec_components(|p| match p {
        Primitive::U32(v) => Primitive::U32(v.trailing_zeros()),
        Primitive::I32(v) => Primitive::I32(v.trailing_zeros() as i32),
        _ => panic!(),
      }))
    }
    "count-one-bits" => {
      Ok(args[0].0.map_primitive_or_vec_components(|p| match p {
        Primitive::U32(v) => Primitive::U32(v.count_ones()),
        Primitive::I32(v) => Primitive::I32(v.count_ones() as i32),
        _ => panic!(),
      }))
    }
    "reverse-bits" => {
      Ok(args[0].0.map_primitive_or_vec_components(|p| match p {
        Primitive::U32(v) => Primitive::U32(v.reverse_bits()),
        Primitive::I32(v) => Primitive::I32((v as u32).reverse_bits() as i32),
        _ => panic!(),
      }))
    }
    "first-leading-bit" => {
      Ok(args[0].0.map_primitive_or_vec_components(|p| match p {
        Primitive::U32(v) => Primitive::U32(if v == 0 {
          u32::MAX
        } else {
          31 - v.leading_zeros()
        }),
        Primitive::I32(v) => Primitive::I32(if v == 0 || v == -1 {
          -1
        } else if v > 0 {
          (31 - v.leading_zeros()) as i32
        } else {
          (31 - (!v).leading_zeros()) as i32
        }),
        _ => panic!(),
      }))
    }
    "first-trailing-bit" => {
      Ok(args[0].0.map_primitive_or_vec_components(|p| match p {
        Primitive::U32(v) => {
          Primitive::U32(if v == 0 { u32::MAX } else { v.trailing_zeros() })
        }
        Primitive::I32(v) => Primitive::I32(if v == 0 {
          -1
        } else {
          v.trailing_zeros() as i32
        }),
        _ => panic!(),
      }))
    }
    "extract-bits" => {
      let offset = match args[1].0 {
        Value::Prim(Primitive::U32(v)) => v,
        _ => panic!(),
      };
      let count = match args[2].0 {
        Value::Prim(Primitive::U32(v)) => v,
        _ => panic!(),
      };
      let o = offset.min(32);
      let c = count.min(32 - o);
      Ok(args[0].0.map_primitive_or_vec_components(|p| match p {
        Primitive::U32(e) => Primitive::U32(if c == 0 {
          0
        } else {
          (e >> o) & ((1u32 << c) - 1)
        }),
        Primitive::I32(e) => Primitive::I32(if c == 0 {
          0
        } else {
          let extracted = ((e as u32) >> o) & ((1u32 << c) - 1);
          let shift = 32 - c;
          ((extracted << shift) as i32) >> shift
        }),
        _ => panic!(),
      }))
    }
    "dot-4-u8-packed" => {
      let (Value::Prim(Primitive::U32(e1)), Value::Prim(Primitive::U32(e2))) =
        (&args[0].0, &args[1].0)
      else {
        panic!()
      };
      let mut acc: u32 = 0;
      for i in 0..4 {
        acc =
          acc.wrapping_add(((e1 >> (i * 8)) & 0xFF) * ((e2 >> (i * 8)) & 0xFF));
      }
      Ok(Value::Prim(Primitive::U32(acc)))
    }
    "dot-4-i8-packed" => {
      let (Value::Prim(Primitive::U32(e1)), Value::Prim(Primitive::U32(e2))) =
        (&args[0].0, &args[1].0)
      else {
        panic!()
      };
      let mut acc: i32 = 0;
      for i in 0..4u32 {
        let a = (((*e1 >> (i * 8)) & 0xFF) as i32) << 24 >> 24;
        let b = (((*e2 >> (i * 8)) & 0xFF) as i32) << 24 >> 24;
        acc += a * b;
      }
      Ok(Value::Prim(Primitive::I32(acc)))
    }
    // --- data_packing_functions ---
    "pack-4x8-snorm" => {
      let Value::Struct(v) = &args[0].0 else {
        panic!()
      };
      let mut result: u32 = 0;
      for (i, f) in ["x", "y", "z", "w"].iter().enumerate() {
        let Value::Prim(Primitive::F32(val)) = v.get(*f).unwrap() else {
          panic!()
        };
        let packed = (0.5 + 127.0 * val.clamp(-1.0, 1.0)).floor() as i8 as u8;
        result |= (packed as u32) << (i * 8);
      }
      Ok(Value::Prim(Primitive::U32(result)))
    }
    "unpack-4x8-snorm" => {
      let Value::Prim(Primitive::U32(e)) = &args[0].0 else {
        panic!()
      };
      Ok(Value::Struct(
        ["x", "y", "z", "w"]
          .iter()
          .enumerate()
          .map(|(i, f)| {
            let byte = ((e >> (i * 8)) & 0xFF) as u8 as i8;
            (
              (*f).into(),
              Value::Prim(Primitive::F32((byte as f32 / 127.0).max(-1.0))),
            )
          })
          .collect(),
      ))
    }
    "pack-4x8-unorm" => {
      let Value::Struct(v) = &args[0].0 else {
        panic!()
      };
      let mut result: u32 = 0;
      for (i, f) in ["x", "y", "z", "w"].iter().enumerate() {
        let Value::Prim(Primitive::F32(val)) = v.get(*f).unwrap() else {
          panic!()
        };
        let packed = (0.5 + 255.0 * val.clamp(0.0, 1.0)).floor() as u8;
        result |= (packed as u32) << (i * 8);
      }
      Ok(Value::Prim(Primitive::U32(result)))
    }
    "unpack-4x8-unorm" => {
      let Value::Prim(Primitive::U32(e)) = &args[0].0 else {
        panic!()
      };
      Ok(Value::Struct(
        ["x", "y", "z", "w"]
          .iter()
          .enumerate()
          .map(|(i, f)| {
            (
              (*f).into(),
              Value::Prim(Primitive::F32(
                ((e >> (i * 8)) & 0xFF) as f32 / 255.0,
              )),
            )
          })
          .collect(),
      ))
    }
    "pack-4x8-i8" => {
      let Value::Struct(v) = &args[0].0 else {
        panic!()
      };
      let mut result: u32 = 0;
      for (i, f) in ["x", "y", "z", "w"].iter().enumerate() {
        let Value::Prim(Primitive::I32(val)) = v.get(*f).unwrap() else {
          panic!()
        };
        result |= ((*val as u32) & 0xFF) << (i * 8);
      }
      Ok(Value::Prim(Primitive::U32(result)))
    }
    "unpack-4x8-i8" => {
      let Value::Prim(Primitive::U32(e)) = &args[0].0 else {
        panic!()
      };
      Ok(Value::Struct(
        ["x", "y", "z", "w"]
          .iter()
          .enumerate()
          .map(|(i, f)| {
            let byte = ((e >> (i * 8)) & 0xFF) as u8 as i8;
            ((*f).into(), Value::Prim(Primitive::I32(byte as i32)))
          })
          .collect(),
      ))
    }
    "pack-4x8-u8" => {
      let Value::Struct(v) = &args[0].0 else {
        panic!()
      };
      let mut result: u32 = 0;
      for (i, f) in ["x", "y", "z", "w"].iter().enumerate() {
        let Value::Prim(Primitive::U32(val)) = v.get(*f).unwrap() else {
          panic!()
        };
        result |= (val & 0xFF) << (i * 8);
      }
      Ok(Value::Prim(Primitive::U32(result)))
    }
    "unpack-4x8-u8" => {
      let Value::Prim(Primitive::U32(e)) = &args[0].0 else {
        panic!()
      };
      Ok(Value::Struct(
        ["x", "y", "z", "w"]
          .iter()
          .enumerate()
          .map(|(i, f)| {
            (
              (*f).into(),
              Value::Prim(Primitive::U32((e >> (i * 8)) & 0xFF)),
            )
          })
          .collect(),
      ))
    }
    "pack-4x8-i8-clamp" => {
      let Value::Struct(v) = &args[0].0 else {
        panic!()
      };
      let mut result: u32 = 0;
      for (i, f) in ["x", "y", "z", "w"].iter().enumerate() {
        let Value::Prim(Primitive::I32(val)) = v.get(*f).unwrap() else {
          panic!()
        };
        result |= (*val.clamp(&-128, &127) as u8 as u32) << (i * 8);
      }
      Ok(Value::Prim(Primitive::U32(result)))
    }
    "pack-4x8-u8-clamp" => {
      let Value::Struct(v) = &args[0].0 else {
        panic!()
      };
      let mut result: u32 = 0;
      for (i, f) in ["x", "y", "z", "w"].iter().enumerate() {
        let Value::Prim(Primitive::U32(val)) = v.get(*f).unwrap() else {
          panic!()
        };
        result |= val.min(&255) << (i * 8);
      }
      Ok(Value::Prim(Primitive::U32(result)))
    }
    "pack-2x16-snorm" => {
      let Value::Struct(v) = &args[0].0 else {
        panic!()
      };
      let mut result: u32 = 0;
      for (i, f) in ["x", "y"].iter().enumerate() {
        let Value::Prim(Primitive::F32(val)) = v.get(*f).unwrap() else {
          panic!()
        };
        let packed =
          (0.5 + 32767.0 * val.clamp(-1.0, 1.0)).floor() as i16 as u16;
        result |= (packed as u32) << (i * 16);
      }
      Ok(Value::Prim(Primitive::U32(result)))
    }
    "unpack-2x16-snorm" => {
      let Value::Prim(Primitive::U32(e)) = &args[0].0 else {
        panic!()
      };
      Ok(Value::Struct(
        ["x", "y"]
          .iter()
          .enumerate()
          .map(|(i, f)| {
            let half = ((e >> (i * 16)) & 0xFFFF) as u16 as i16;
            (
              (*f).into(),
              Value::Prim(Primitive::F32((half as f32 / 32767.0).max(-1.0))),
            )
          })
          .collect(),
      ))
    }
    "pack-2x16-unorm" => {
      let Value::Struct(v) = &args[0].0 else {
        panic!()
      };
      let mut result: u32 = 0;
      for (i, f) in ["x", "y"].iter().enumerate() {
        let Value::Prim(Primitive::F32(val)) = v.get(*f).unwrap() else {
          panic!()
        };
        let packed = (0.5 + 65535.0 * val.clamp(0.0, 1.0)).floor() as u16;
        result |= (packed as u32) << (i * 16);
      }
      Ok(Value::Prim(Primitive::U32(result)))
    }
    "unpack-2x16-unorm" => {
      let Value::Prim(Primitive::U32(e)) = &args[0].0 else {
        panic!()
      };
      Ok(Value::Struct(
        ["x", "y"]
          .iter()
          .enumerate()
          .map(|(i, f)| {
            (
              (*f).into(),
              Value::Prim(Primitive::F32(
                ((e >> (i * 16)) & 0xFFFF) as f32 / 65535.0,
              )),
            )
          })
          .collect(),
      ))
    }
    "pack-2x16-float" => {
      let Value::Struct(v) = &args[0].0 else {
        panic!()
      };
      let component = |f: &str| match v[f] {
        Value::Prim(Primitive::F32(x)) => x,
        _ => panic!(),
      };
      Ok(Value::Prim(Primitive::U32(pack_2x16_float([
        component("x"),
        component("y"),
      ]))))
    }
    "unpack-2x16-float" => {
      let Value::Prim(Primitive::U32(e)) = &args[0].0 else {
        panic!()
      };
      let [x, y] = unpack_2x16_float(*e);
      Ok(Value::Struct(
        [
          ("x".into(), Value::Prim(Primitive::F32(x))),
          ("y".into(), Value::Prim(Primitive::F32(y))),
        ]
        .into_iter()
        .collect(),
      ))
    }
    // todo!() matrix access (column indexing, etc.)
    // todo!() texture functions, for now I guess these should just error
    "print" => {
      if let Some(arg) = args.get(0) {
        env.io.println(&arg.0.format_for_print(&args[0].1, env)?);
      } else {
        env.io.println("()");
      }
      Ok(Value::Unit)
    }
    "string" => {
      let s = args[0].0.string_text(&args[0].1, env)?;
      Ok(Value::String(s))
    }
    "parse" | "try-parse" => {
      let Value::String(text) = &args[0].0 else {
        panic!("`{f_name}` was given a non-string")
      };
      Ok(parse_value(text, &return_type, &*f_name == "try-parse")?)
    }
    "concat" if matches!(args[0].0, Value::String(_)) => {
      let (Value::String(a), Value::String(b)) = (&args[0].0, &args[1].0)
      else {
        panic!()
      };
      let mut s = String::with_capacity(a.len() + b.len());
      s.push_str(a);
      s.push_str(b);
      Ok(Value::String(s))
    }
    "concat" => {
      let Type::Array(_, element_type) = return_type else {
        panic!("array concat return type wasn't an array")
      };
      // Two lazily-zeroed sources stay lazy; otherwise materialize.
      if let (
        Value::ZeroedArray { length: a },
        Value::ZeroedArray { length: b },
      ) = (&args[0].0, &args[1].0)
      {
        return Ok(Value::ZeroedArray { length: a + b });
      }
      let materialize = |value: Value| -> Result<Vec<Value>, EvalError> {
        Ok(match value {
          Value::Array(elements) => elements,
          Value::ZeroedArray { length } => {
            vec![Value::zeroed(element_type.kind.unwrap_known(), env)?; length]
          }
          _ => panic!("array concat argument wasn't an array"),
        })
      };
      let mut elements = materialize(args.remove(0).0)?;
      elements.extend(materialize(args.remove(0).0)?);
      Ok(Value::Array(elements))
    }
    "reverse" => {
      // Reversal of all-zeros is a no-op — keep it lazy.
      if let Value::ZeroedArray { length } = args[0].0 {
        return Ok(Value::ZeroedArray { length });
      }
      let Value::Array(mut elements) = args.remove(0).0 else {
        panic!("reverse argument wasn't an array")
      };
      elements.reverse();
      Ok(Value::Array(elements))
    }
    "get-char" | "string->codepoints" | "codepoints->string" | "subarray" => {
      apply_sequence_builtin(&f_name, &mut args)
    }
    "substr" => {
      let Value::String(s) = &args[0].0 else {
        panic!()
      };
      let start = args[1].0.clone().unwrap_primitive().as_num() as usize;
      let end = args[2].0.clone().unwrap_primitive().as_num() as usize;
      let chars: Vec<char> = s.chars().collect();
      let start = start.min(chars.len());
      let end = end.min(chars.len());
      Ok(Value::String(if start >= end {
        String::new()
      } else {
        chars[start..end].iter().collect()
      }))
    }
    "dispatch-compute-shader" => {
      let (compute_value, Type::Function(compute_f)) = &args[0] else {
        panic!()
      };
      let entry_name = compute_f
        .abstract_ancestor
        .as_ref()
        .unwrap()
        .read()
        .unwrap()
        .name
        .clone();
      env.upload_dispatched_closure_scope(compute_value, compute_f);
      let effects = compute_f.effects();
      let (read_global_variable_names, written_global_variable_names) =
        effects.gpu_read_and_written_globals();
      let (Value::Struct(wg), _) = &args[1] else {
        panic!()
      };
      let get_u32 = |field: &str| {
        let Value::Prim(Primitive::U32(v)) = wg[field] else {
          panic!()
        };
        v
      };
      let workgroup_count = (get_u32("x"), get_u32("y"), get_u32("z"));
      env.record_compute_dispatch(
        &entry_name,
        workgroup_count,
        &read_global_variable_names,
      )?;
      env.mark_gpu_written(&written_global_variable_names);
      Ok(Value::Unit)
    }
    "close-window" => {
      env.io.record_close_window();
      Err(EvalException::CloseWindow)
    }
    "start-audio" => {
      let (audio_value, Type::Function(audio_f)) = &args[0] else {
        panic!()
      };
      let (original_name, scope_struct) = {
        let ancestor =
          audio_f.abstract_ancestor.as_ref().unwrap().read().unwrap();
        (ancestor.name.clone(), ancestor.captured_scope.clone())
      };
      // A scoped closure runs on the audio thread as its audio clone
      // (see `extract_audio_closure_scopes`), whose captures live in
      // lifted thread-shared globals.
      let entry_name: Arc<str> = if scope_struct.is_some() {
        format!("{original_name}_audio").into()
      } else {
        original_name.clone()
      };
      #[cfg(feature = "window")]
      {
        // A typical program puts `(start-audio ...)` inside a
        // `spawn-window` callback that fires every frame, so this builtin
        // gets called repeatedly. We only have one `AudioSource` to spend
        // (the bytecode program / C source) — we move it to the IO manager
        // on the first call, then pass `None` on subsequent calls. The IO
        // manager decides what to do with each (StdoutIO noops on the
        // already-running case; StringIO records every event).
        let mut source = env.audio_source.take();
        // Seed the lifted capture globals from the closure value's scope
        // before the publish machinery ships them to the audio replica.
        // On EVERY call: `start-audio` hands off the value it's passed,
        // so each execution re-seeds the lifted capture globals from the
        // just-constructed closure. On the thread-starting call the
        // bootstrap publish below ships them; on later calls
        // `mark_cpu_written` inside the seeding sets the shared-dirty
        // flags and the ordinary frame-end publish ships them.
        if let Some(scope_struct) = &scope_struct
          && let Value::Fun(Function::Scoped { scope, .. }) = audio_value
        {
          let scope_value = (**scope).clone();
          let captures = env
            .lifted_audio_captures
            .get(&original_name)
            .unwrap_or_else(|| {
              panic!(
                "compiler bug: no lifted-capture record for audio entry \
                 `{original_name}`"
              )
            })
            .clone();
          env.seed_audio_scope_globals(scope_struct, &scope_value, &captures);
        }
        // First call (we hold the source): activate the shared table and
        // bootstrap-publish every shared global, so the new replica's first
        // adopt sees the current state of everything (e.g. `load-wav`ed
        // sample buffers). From here on both threads publish/adopt at their
        // iteration boundaries — later writes on either side propagate.
        if let Some(crate::audio::AudioSource::Bytecode {
          shared_table, ..
        }) = &mut source
        {
          env.shared_table.join(participant::AUDIO);
          env.publish_shared_globals(participant::AUDIO);
          *shared_table = Some(env.shared_table.clone());
        }
        let settings = env.start_audio_stream();
        env
          .io
          .start_audio(&entry_name, source, settings)
          .map_err(EvalException::Error)?;
        Ok(Value::Unit)
      }
      #[cfg(not(feature = "window"))]
      {
        let _ = (entry_name, audio_value);
        Err(EvalException::Error(WindowFeatureNotEnabled.into()))
      }
    }
    "spawn-window" => {
      let (callback, _) = args.remove(0);
      let (body, scope_binding) = match callback {
        Value::Fun(Function::Composite {
          arg_names: _,
          expression,
        }) => {
          let ExpKind::Function(_, body) = expression.kind else {
            panic!()
          };
          (*body, None)
        }
        Value::Fun(Function::Scoped { inner, scope }) => {
          let Function::Composite {
            arg_names,
            expression,
          } = *inner
          else {
            panic!("spawn-window: scoped inner must be composite")
          };
          let ExpKind::Function(_, body) = expression.kind else {
            panic!()
          };
          let scope_arg = arg_names
            .into_iter()
            .next()
            .expect("scoped function must have a scope arg");
          (*body, Some((scope_arg, *scope)))
        }
        _ => panic!("spawn-window: callback must be a function"),
      };
      if let Some((ref scope_arg, ref scope_val)) = scope_binding {
        env.bind(scope_arg.clone(), scope_val.clone(), Type::Unit);
      }
      let reload = {
        let mut driver = AstFrameDriver { body, env };
        IO::run_spawn_window_driver(&mut driver)?
      };
      if let Some((scope_arg, _)) = scope_binding {
        let _ = env.unbind(&scope_arg);
      }
      if reload {
        return Err(EvalException::ReloadRequested);
      }
      Ok(Value::Unit)
    }
    "into-dynamic-array" => Ok(if args.is_empty() {
      // A zero-length source array (`~[]`) is unitlike, so the argument
      // was stripped from the call by `remove_unitlike_arguments` — the
      // conversion still produces an empty runtime-sized array.
      Value::Array(vec![])
    } else {
      args.remove(0).0
    }),
    "push" | "insert" | "remove" => {
      let Type::Array(_, element_type) = return_type else {
        panic!("dynamic-array utility return type wasn't an array")
      };
      let removing = &*f_name == "remove";
      // args: (arr, value) for push, (arr, index, value) for insert,
      // (arr, index) for remove
      let arr = args.remove(0).0;
      let index = if &*f_name == "push" {
        None
      } else {
        let Value::Prim(Primitive::U32(index)) = args.remove(0).0 else {
          panic!("dynamic-array index wasn't a u32")
        };
        Some(index)
      };
      // `remove` keeps a lazily-zeroed array lazy; anything inserting a
      // (generally nonzero) value materializes it.
      let mut elements = match arr {
        Value::Array(elements) => elements,
        Value::ZeroedArray { length } => {
          if removing {
            let index = index.unwrap();
            if index as usize >= length {
              return Err(
                Trap::RemoveOutOfBounds {
                  index,
                  length: length as u32,
                }
                .into(),
              );
            }
            return Ok(Value::ZeroedArray { length: length - 1 });
          }
          let zero = Value::zeroed(element_type.kind.unwrap_known(), env)?;
          vec![zero; length]
        }
        _ => panic!("dynamic-array utility argument wasn't an array"),
      };
      match &*f_name {
        "push" => elements.push(args.remove(0).0),
        "insert" => {
          let index = index.unwrap();
          if index as usize > elements.len() {
            return Err(
              Trap::InsertOutOfBounds {
                index,
                length: elements.len() as u32,
              }
              .into(),
            );
          }
          elements.insert(index as usize, args.remove(0).0);
        }
        "remove" => {
          let index = index.unwrap();
          if index as usize >= elements.len() {
            return Err(
              Trap::RemoveOutOfBounds {
                index,
                length: elements.len() as u32,
              }
              .into(),
            );
          }
          elements.remove(index as usize);
        }
        _ => unreachable!(),
      }
      Ok(Value::Array(elements))
    }
    "load-wav" => {
      let Value::String(path) = args.remove(0).0 else {
        panic!("load-wav: expected string path argument")
      };
      Ok(Value::Array(
        load_wav_samples(&path)?
          .into_iter()
          .map(|sample| Value::Prim(Primitive::F32(sample)))
          .collect(),
      ))
    }
    "load-wav-raw" | "get-wav-sample-rate" | "save-wav" => {
      apply_wav_builtin(&f_name, &mut args)
    }
    "load-text" | "save-text" | "file-exists?" | "load-words"
    | "save-words" | "file-size" => apply_text_builtin(&f_name, &mut args),
    "load-image" => {
      let Value::String(path) = args.remove(0).0 else {
        panic!("load-image: expected string path argument")
      };
      Ok(load_image_value(&path)?)
    }
    "load-video" => {
      let Value::String(path) = args.remove(0).0 else {
        panic!("load-video: expected string path argument")
      };
      let resolved = PathBuf::from(&path);
      let (source_index, info) =
        env.video.open(&resolved.to_string_lossy()).map_err(|e| {
          UserspaceEvalError::RuntimeError(format!(
            "load-video: failed to open \"{path}\": {e}"
          ))
        })?;
      Ok(make_video_value(source_index, 0, info.frame_count))
    }
    "Sampler" => Ok(sampler_value(&args[0].0, &args[1].0)),
    "resolve-path" => {
      let (Value::String(directory), Value::String(path)) =
        (&args[0].0, &args[1].0)
      else {
        panic!("resolve-path: expected two strings")
      };
      Ok(Value::String(resolve_path(directory, path)))
    }
    "get-video-frame-texture" => {
      let (source, frame) = video_source_and_frame(&args[0].0);
      let decoded = env.video.decode_frame(source, frame).map_err(|e| {
        UserspaceEvalError::RuntimeError(format!(
          "get-video-frame-texture: {e}"
        ))
      })?;
      Ok(Value::Texture(TextureValue::new(
        decoded.width,
        decoded.height,
        TextureInit::Pixels(decoded.rgba),
      )))
    }
    "get-current-frame-index" => {
      let (_, frame) = video_source_and_frame(&args[0].0);
      Ok(Value::Prim(Primitive::U32(frame)))
    }
    "get-video-length" => {
      let Value::Struct(fields) = &args[0].0 else {
        panic!("get-video-length: expected Video argument")
      };
      let Value::Prim(Primitive::U32(length)) = fields["_length"] else {
        panic!("get-video-length: malformed Video")
      };
      Ok(Value::Prim(Primitive::U32(length)))
    }
    // `progress-video-frame` / `jump-to-video-frame` return the mutated
    // `Video`; the Application arm writes it back through the `@var @ref`
    // argument. Frame indices are unclamped here — clamping happens at
    // decode time in `get-video-frame-texture` — so the ops stay pure slot
    // arithmetic that never needs the registry.
    "progress-video-frame" => {
      let Value::Struct(mut fields) = args.remove(0).0 else {
        panic!("progress-video-frame: expected Video argument")
      };
      let Value::Prim(Primitive::U32(frame)) = fields["_frame"] else {
        panic!("progress-video-frame: malformed Video")
      };
      fields.insert("_frame".into(), Value::Prim(Primitive::U32(frame + 1)));
      Ok(Value::Struct(fields))
    }
    "jump-to-video-frame" => {
      let Value::Struct(mut fields) = args.remove(0).0 else {
        panic!("jump-to-video-frame: expected Video argument")
      };
      let Value::Prim(Primitive::U32(target)) = args.remove(0).0 else {
        panic!("jump-to-video-frame: expected u32 frame index")
      };
      fields.insert("_frame".into(), Value::Prim(Primitive::U32(target)));
      Ok(Value::Struct(fields))
    }
    "blank-texture" => {
      let (width, height) = if args.len() == 2 {
        let Value::Prim(Primitive::U32(w)) = args.remove(0).0 else {
          panic!("blank-texture: expected u32 width")
        };
        let Value::Prim(Primitive::U32(h)) = args.remove(0).0 else {
          panic!("blank-texture: expected u32 height")
        };
        (w, h)
      } else {
        let Value::Struct(dims) = args.remove(0).0 else {
          panic!("blank-texture: expected vec2u")
        };
        let Value::Prim(Primitive::U32(w)) = dims["x"] else {
          panic!()
        };
        let Value::Prim(Primitive::U32(h)) = dims["y"] else {
          panic!()
        };
        (w, h)
      };
      Ok(Value::Texture(TextureValue::new(
        width,
        height,
        TextureInit::Blank,
      )))
    }
    "texture-dimensions" => {
      // Both overloads: (tex) and (tex level). Textures have one level, so
      // the level argument doesn't change the answer.
      let Value::Texture(texture) = args.remove(0).0 else {
        panic!("texture-dimensions: expected Texture argument")
      };
      Ok(Value::Struct(
        [
          ("x".into(), Value::Prim(Primitive::U32(texture.width()))),
          ("y".into(), Value::Prim(Primitive::U32(texture.height()))),
        ]
        .into_iter()
        .collect(),
      ))
    }
    "reset-render-target" => {
      env.current_render_target = None;
      Ok(Value::Unit)
    }
    "reset-render-settings" | "clear-target" | "clear-depth" => {
      apply_render_command(env, &f_name, &args)
    }
    name if RenderSetting::of_setter(name).is_some() => {
      apply_render_command(env, &f_name, &args)
    }
    name if MidiOutKind::of_builtin(name, args.len()).is_some() => {
      apply_midi_out(env, &f_name, &args)
    }
    "send-midi-sysex" => {
      let data: Vec<u32> = match &args[0].0 {
        Value::Array(items) => items
          .iter()
          .map(|item| match item {
            Value::Prim(Primitive::U32(n)) => *n,
            other => panic!("send-midi-sysex: unexpected byte {other:?}"),
          })
          .collect(),
        Value::ZeroedArray { length } => vec![0; *length],
        other => panic!("send-midi-sysex: unexpected argument {other:?}"),
      };
      let bytes = sysex_message(&data)
        .map_err(|e| UserspaceEvalError::Trap(Trap::Midi(e)))?;
      env.io.send_midi(&bytes);
      Ok(Value::Unit)
    }
    "reset-audio-time" => {
      env.io.reset_audio_time();
      Ok(Value::Unit)
    }
    "set-audio-batch-size" => {
      let Value::Prim(Primitive::U32(frames)) = args[0].0 else {
        panic!("set-audio-batch-size: expected a u32 frame count")
      };
      env.set_audio_batch_size(frames)?;
      Ok(Value::Unit)
    }
    "set-sample-rate" | "input-sample-rate" | "output-sample-rate" => {
      apply_sample_rate_builtin(&f_name, &args, env)
    }
    "system-entropy" => {
      Ok(Value::Prim(Primitive::U32(env.io.system_entropy()?)))
    }
    "unix-time" => match env.io.unix_time() {
      Some(now) => Ok(Value::Prim(Primitive::U32(now.seconds))),
      None => Err(UserspaceEvalError::Trap(Trap::Clock).into()),
    },
    "precise-unix-time" => match env.io.unix_time() {
      Some(now) => Ok(Value::Struct(
        [
          ("x".into(), Value::Prim(Primitive::U32(now.seconds))),
          ("y".into(), Value::Prim(Primitive::U32(now.nanoseconds))),
        ]
        .into_iter()
        .collect(),
      )),
      None => Err(UserspaceEvalError::Trap(Trap::Clock).into()),
    },
    "select-midi-output" => {
      let Value::String(name) = &args[0].0 else {
        panic!("select-midi-output: expected string port name")
      };
      env.io.select_midi_output(name)?;
      Ok(Value::Unit)
    }
    "midi-output-ports" => Ok(Value::Array(
      env
        .io
        .midi_output_ports()
        .into_iter()
        .map(Value::String)
        .collect(),
    )),
    "start-listening" => {
      let settings = env.start_audio_stream();
      env.io.start_audio_input(None, settings)?;
      Ok(Value::Unit)
    }
    "start-listening-from" => {
      let Value::String(device) = &args[0].0 else {
        panic!("start-listening-from: expected string device name")
      };
      let settings = env.start_audio_stream();
      env.io.start_audio_input(Some(device.as_str()), settings)?;
      Ok(Value::Unit)
    }
    "listenable-sources" => Ok(Value::Array(
      env
        .io
        .listenable_sources()
        .into_iter()
        .map(Value::String)
        .collect(),
    )),
    "save-png" => {
      let texture = args.remove(0).0;
      let Value::String(path) = args.remove(0).0 else {
        panic!("save-png: expected string path argument")
      };
      let Value::Texture(texture) = texture else {
        panic!("save-png: expected Texture argument")
      };
      let (width, height, data) = env.read_texture(texture.handle())?;
      save_png_file(&path, width, height, &data)?;
      Ok(Value::Unit)
    }
    "window-resolution" => {
      let (w, h) = env.io.window_size();
      Ok(Value::Struct(
        [
          ("x".into(), Value::Prim(Primitive::U32(w))),
          ("y".into(), Value::Prim(Primitive::U32(h))),
        ]
        .into_iter()
        .collect(),
      ))
    }
    "window-time" => Ok(Value::Prim(Primitive::F32(env.io.window_time()))),
    "window-delta-time" => {
      Ok(Value::Prim(Primitive::F32(env.io.window_delta_time())))
    }
    "window-frame-index" => {
      Ok(Value::Prim(Primitive::U32(env.io.window_frame_index())))
    }
    "key-down?" => {
      let Value::String(key) = &args[0].0 else {
        panic!()
      };
      Ok(Value::Prim(Primitive::Bool(env.io.key_down(key))))
    }
    "key-just-down?" => {
      let Value::String(key) = &args[0].0 else {
        panic!()
      };
      Ok(Value::Prim(Primitive::Bool(env.io.key_just_down(key))))
    }
    "mouse-coords" => {
      let (x, y) = env.io.mouse_coords();
      Ok(Value::Struct(
        [
          ("x".into(), Value::Prim(Primitive::U32(x))),
          ("y".into(), Value::Prim(Primitive::U32(y))),
        ]
        .into_iter()
        .collect(),
      ))
    }
    "mouse-present?" => {
      Ok(Value::Prim(Primitive::Bool(env.io.mouse_present())))
    }
    "mouse-down?" => Ok(Value::Prim(Primitive::Bool(env.io.mouse_down()))),
    "mouse-just-down?" => {
      Ok(Value::Prim(Primitive::Bool(env.io.mouse_just_down())))
    }
    "mouse-right-down?" => {
      Ok(Value::Prim(Primitive::Bool(env.io.mouse_right_down())))
    }
    "mouse-right-just-down?" => {
      Ok(Value::Prim(Primitive::Bool(env.io.mouse_right_just_down())))
    }
    "mouse-delta" => {
      let (x, y) = env.io.mouse_delta();
      Ok(Value::Struct(
        [
          ("x".into(), Value::Prim(Primitive::F32(x))),
          ("y".into(), Value::Prim(Primitive::F32(y))),
        ]
        .into_iter()
        .collect(),
      ))
    }
    "mouse-scroll-delta" => {
      let (x, y) = env.io.mouse_scroll_delta();
      Ok(Value::Struct(
        [
          ("x".into(), Value::Prim(Primitive::F32(x))),
          ("y".into(), Value::Prim(Primitive::F32(y))),
        ]
        .into_iter()
        .collect(),
      ))
    }
    "mouse-captured?" => {
      Ok(Value::Prim(Primitive::Bool(env.io.mouse_captured())))
    }
    "capture-mouse" => {
      env.io.set_mouse_capture(true);
      Ok(Value::Unit)
    }
    "release-mouse" => {
      env.io.set_mouse_capture(false);
      Ok(Value::Unit)
    }
    "zeroed-array" => {
      let Type::Array(size, _) = return_type else {
        panic!()
      };
      let size = if let Some(arg) = args.get(0) {
        // dynamically sized
        let Value::Prim(Primitive::U32(size)) = arg.0 else {
          panic!()
        };
        size
      } else {
        // statically sized
        size.unwrap().as_literal().unwrap()
      };
      Ok(Value::ZeroedArray {
        length: size as usize,
      })
    }
    "atomic-load" => {
      let Value::Struct(fields) = args.remove(0).0 else {
        panic!()
      };
      Ok(fields["_"].clone())
    }
    "atomic-store" | "atomic-exchange" => {
      let val = args.remove(1).0;
      Ok(Value::Struct([("_".into(), val)].into_iter().collect()))
    }
    "atomic-add" | "atomic-sub" | "atomic-max" | "atomic-min"
    | "atomic-and" | "atomic-or" | "atomic-xor" => {
      let Value::Struct(ref fields) = args[0].0 else {
        panic!()
      };
      let old = fields["_"].clone().unwrap_primitive();
      let val = args[1].0.clone().unwrap_primitive();
      let new_prim = match (old, val) {
        (Primitive::U32(a), Primitive::U32(b)) => {
          Primitive::U32(match &*f_name {
            "atomic-add" => a.wrapping_add(b),
            "atomic-sub" => a.wrapping_sub(b),
            "atomic-max" => a.max(b),
            "atomic-min" => a.min(b),
            "atomic-and" => a & b,
            "atomic-or" => a | b,
            "atomic-xor" => a ^ b,
            _ => unreachable!(),
          })
        }
        (Primitive::I32(a), Primitive::I32(b)) => {
          Primitive::I32(match &*f_name {
            "atomic-add" => a.wrapping_add(b),
            "atomic-sub" => a.wrapping_sub(b),
            "atomic-max" => a.max(b),
            "atomic-min" => a.min(b),
            "atomic-and" => a & b,
            "atomic-or" => a | b,
            "atomic-xor" => a ^ b,
            _ => unreachable!(),
          })
        }
        _ => panic!("atomic operations require integer types"),
      };
      Ok(Value::Struct(
        [("_".into(), Value::Prim(new_prim))].into_iter().collect(),
      ))
    }
    _ => Err(UnimplementedBuiltin(f_name.into()).into()),
  }
}

impl Value {
  /// The text `(string x)` writes for this value, which `parse` reads
  /// back: a `String` is its own text, and anything else is written as
  /// `print` writes it.
  fn string_text(
    &self,
    t: &Type,
    env: &EvaluationEnvironment<impl IOManager>,
  ) -> Result<String, EvalError> {
    match self {
      Value::String(s) => Ok(s.clone()),
      _ => self.format_for_print(t, env),
    }
  }
  /// Formats a value for display, in easl's literal syntax (see
  /// `value_text`), every `String` (including ones nested in arrays,
  /// structs, and enums) quoted, so string boundaries are visible and the
  /// text reads back.
  fn format_for_print(
    &self,
    t: &Type,
    env: &EvaluationEnvironment<impl IOManager>,
  ) -> Result<String, EvalError> {
    // A unitlike value holds no data (it may have been erased to `()`), so
    // its type gives it.
    if let Some(text) = written_unitlike(t) {
      return Ok(text);
    }
    Ok(match (self, t) {
      (Value::Prim(Primitive::F32(f)), _) => {
        let s = f.to_string();
        if s.contains('.') || !f.is_finite() {
          s
        } else {
          format!("{s}.")
        }
      }
      (Value::Prim(Primitive::I32(i)), _) => i.to_string(),
      (Value::Prim(Primitive::U32(u)), _) => format!("{u}u"),
      (Value::Prim(Primitive::Bool(b)), _) => b.to_string(),
      (Value::Sampler(settings), _) => settings.describe(),
      (Value::Array(cols), Type::Struct(s)) if s.name.starts_with("mat") => {
        let scalar_type = s.fields[0].field_type.kind.unwrap_known();
        let suffix = match &scalar_type {
          Type::F32 => "f",
          Type::I32 => "i",
          Type::U32 => "u",
          _ => "",
        };
        // Format each column vector using its own value structure
        let formatted_cols: Vec<String> = cols
          .iter()
          .map(|col| {
            let Value::Struct(fields) = col else { panic!() };
            let formatted: Vec<String> = ["x", "y", "z", "w"]
              .iter()
              .filter_map(|f| fields.get(*f))
              .map(|v| v.format_for_print(&scalar_type, env))
              .collect::<Result<_, EvalError>>()?;
            Ok(format!(
              "(vec{}{suffix} {})",
              formatted.len(),
              formatted.join(" ")
            ))
          })
          .collect::<Result<_, EvalError>>()?;
        format!("({} {})", written_struct_name(s), formatted_cols.join(" "))
      }
      (Value::Struct(fields), Type::Struct(s)) => {
        let formatted_fields: Vec<String> = s
          .fields
          .iter()
          .map(|field| {
            let field_type = field.field_type.kind.unwrap_known();
            // A unitlike field holds no data, so it's left out of the
            // value; its type gives it.
            match fields.get(&field.name) {
              Some(value) => value.format_for_print(&field_type, env),
              None => written_unitlike(&field_type)
                .ok_or_else(|| NoSuchField(field.name.clone()).into()),
            }
          })
          .collect::<Result<_, _>>()?;
        format!(
          "({} {})",
          written_struct_name(s),
          formatted_fields.join(" ")
        )
      }
      (Value::Enum(variant, inner), Type::Enum(e)) => {
        let index = e.variants.iter().position(|v| &*v.name == &**variant);
        let enum_variant = index.map(|i| &e.variants[i]);
        let variant_type = enum_variant
          .map(|v| v.inner_type.kind.unwrap_known())
          .unwrap_or(Type::Unit);
        let several_values = enum_variant.is_some_and(|v| v.several_values);
        let is_unit_variant = index.is_none_or(|i| e.is_unit_variant(i));
        let variant = display_name(variant);
        match (&variant_type, &**inner) {
          _ if is_unit_variant => variant.to_string(),
          // A variant's several values print as themselves, not as the
          // struct holding them.
          (Type::Struct(s), Value::Struct(fields)) if several_values => {
            let values = s
              .fields
              .iter()
              .map(|field| {
                fields[&field.name]
                  .format_for_print(&field.field_type.kind.unwrap_known(), env)
              })
              .collect::<Result<Vec<_>, _>>()?;
            format!("({variant} {})", values.join(" "))
          }
          (t, _) => {
            format!("({} {})", variant, inner.format_for_print(t, env)?)
          }
        }
      }
      (Value::Array(items), Type::Array(_, inner_type)) => {
        let inner = inner_type.kind.unwrap_known();
        let formatted: Vec<String> = items
          .iter()
          .map(|item| item.format_for_print(&inner, env))
          .collect::<Result<_, _>>()?;
        format!("[{}]", formatted.join(" "))
      }
      (Value::ZeroedArray { length }, Type::Array(_, inner_type)) => {
        let inner = inner_type.kind.unwrap_known();
        let zero_val = Value::zeroed(inner.clone(), env)?;
        let items: Vec<String> =
          std::iter::repeat(zero_val.format_for_print(&inner, env))
            .take(*length)
            .collect::<Result<_, _>>()?;
        format!("[{}]", items.join(" "))
      }
      (Value::Unit, _) => "()".to_string(),
      (Value::String(s), _) => written_string(s),
      _ => format!("{:?}", self),
    })
  }

  fn zeroed(
    t: Type,
    env: &EvaluationEnvironment<impl IOManager>,
  ) -> Result<Self, EvalError> {
    // A static closure's zero value is the closure itself over a zeroed
    // scope — the value the VM's zero-filled slots denote.
    if let Type::Function(f) = &t
      && let Some(ancestor) = &f.abstract_ancestor
      && let Some(data_type) = t.closure_data_type()
    {
      let inner = {
        let signature = ancestor.read().unwrap();
        Function::from_abstract_signature(
          &signature,
          &signature.name.clone(),
          env,
        )?
      };
      return Ok(Value::Fun(if data_type == Type::Unit {
        inner
      } else {
        Function::Scoped {
          inner: Box::new(inner),
          scope: Box::new(Value::zeroed(data_type, env)?),
        }
      }));
    }
    Ok(match t {
      Type::Unit => Value::Unit,
      Type::F32 => Primitive::F32(0.).into(),
      Type::I32 => Primitive::I32(0).into(),
      Type::U32 => Primitive::U32(0).into(),
      Type::Bool => Primitive::Bool(false).into(),
      // Matrices are nominally one-field structs, but their values are
      // arrays of column vectors.
      Type::Struct(_) if let Some((cols, rows)) = t.matrix_dimensions() => {
        Value::from_vm_words(&t, &vec![0; cols * rows])
      }
      Type::Struct(s) => Value::Struct({
        let mut map = HashMap::new();
        for field in s.fields {
          map.insert(
            field.name,
            Value::zeroed(field.field_type.kind.unwrap_known(), env)?,
          );
        }
        map
      }),
      Type::Array(array_size, inner_type) => Value::Array(
        std::iter::repeat(Value::zeroed(inner_type.kind.unwrap_known(), env)?)
          .take(match array_size.unwrap() {
            ConcreteArraySize::Literal(size) => size as usize,
            ConcreteArraySize::Constant(name) => {
              let value = env.lookup(&(&*name).into())?;
              match value {
                Value::Prim(primitive) => match primitive {
                  Primitive::U32(u) => *u as usize,
                  Primitive::I32(i) => *i as usize,
                  _ => return Err(InvalidArraySize.into()),
                },
                _ => return Err(InvalidArraySize.into()),
              }
            }
            ConcreteArraySize::Unsized => 0,
            ConcreteArraySize::Skolem(_) => {
              return Err(CantCreateZeroedSkolemSizedArray.into());
            }
            ConcreteArraySize::UnificationVariable(const_generic_value) => {
              match &*const_generic_value.value.read().unwrap() {
                Some(ConstGenericResolution::Literal(x)) => *x as usize,
                _ => return Err(CantCreateZeroedSkolemSizedArray.into()),
              }
            }
          })
          .collect(),
      ),
      Type::Function(_) | Type::BoxedFunction(_) => {
        return Err(CantCreateZeroedFunction.into());
      }
      Type::Skolem(_, _) => return Err(CantCreateZeroedSkolem.into()),
      Type::Enum(e) => {
        let first_variant = &e.variants[0];
        Value::Enum(
          first_variant.name.clone(),
          Self::zeroed(first_variant.inner_type.unwrap_known(), env)?.into(),
        )
      }
      Type::String => Value::String(String::new()),
    })
  }
  fn unwrap_primitive(self) -> Primitive {
    match self {
      Value::Prim(p) => p,
      _ => panic!(),
    }
  }
  fn as_struct(&self) -> &HashMap<Arc<str>, Value> {
    match self {
      Value::Struct(s) => s,
      _ => panic!(),
    }
  }

  /// A closure value's data, as laid out by `Type::closure_data_type`: a
  /// scoped closure's scope struct (the tree-walker's `Function::Scoped`),
  /// `Unit` for a function without captures; values decoded from VM words
  /// already are that data.
  fn closure_data(&self) -> &Value {
    match self {
      Value::Fun(Function::Scoped { scope, .. }) => scope,
      Value::Fun(_) => &Value::Unit,
      data => data,
    }
  }
  /// Serializes this value of type `ty` to raw bytes for uploading to a GPU
  /// buffer with `layout`.
  pub(crate) fn to_binding_bytes(
    &self,
    ty: &Type,
    layout: BufferLayout,
  ) -> Vec<u8> {
    // A closure is laid out as its scope data, whether typed as a function
    // or as the scope struct its stored position lowered to.
    if let Some(data_type) = ty.closure_data_type() {
      return self.closure_data().to_binding_bytes(&data_type, layout);
    }
    if let Value::Fun(_) = self {
      return self.closure_data().to_binding_bytes(ty, layout);
    }
    if let Some((_, rows)) = ty.matrix_dimensions() {
      return matrix_to_binding_bytes(self, ty, rows);
    }
    match self {
      Value::Prim(Primitive::F32(f)) => f.to_bits().to_ne_bytes().to_vec(),
      Value::Prim(Primitive::U32(u)) => u.to_ne_bytes().to_vec(),
      Value::Prim(Primitive::I32(i)) => i.to_ne_bytes().to_vec(),
      Value::Prim(Primitive::Bool(b)) => (*b as u32).to_ne_bytes().to_vec(),
      Value::Struct(fields) => {
        let Type::Struct(s) = ty else { panic!() };
        let struct_size_u32s = ty.wgsl_flat_data_size_in_u32s_in(layout);
        let mut bytes = vec![];
        let mut offset_u32s = 0usize;
        for field in &s.fields {
          let ft = field.field_type.unwrap_known();
          let align = ft.wgsl_alignment_in_u32s_in(layout);
          let field_size = ft.wgsl_flat_data_size_in_u32s_in(layout);
          let target = ((offset_u32s + align - 1) / align) * align;
          bytes.extend(std::iter::repeat(0u8).take((target - offset_u32s) * 4));
          offset_u32s = target;
          if let Some(v) = fields.get(&field.name) {
            bytes.extend(v.to_binding_bytes(&ft, layout));
          } else {
            bytes.extend(std::iter::repeat(0u8).take(field_size * 4));
          }
          offset_u32s += field_size;
        }
        bytes.extend(
          std::iter::repeat(0u8).take((struct_size_u32s - offset_u32s) * 4),
        );
        bytes
      }
      Value::Array(inner_values) => {
        let Type::Array(_, inner_type) = &ty else {
          panic!()
        };
        let inner_ty = inner_type.unwrap_known();
        let elem_size = inner_ty.wgsl_flat_data_size_in_u32s_in(layout);
        let stride = inner_ty.wgsl_array_stride_in_u32s_in(layout);
        let mut bytes = vec![];
        for value in inner_values {
          bytes.extend(value.to_binding_bytes(&inner_ty, layout));
          bytes.extend(std::iter::repeat(0u8).take((stride - elem_size) * 4));
        }
        bytes
      }
      Value::ZeroedArray { length } => {
        let Type::Array(_, inner_type) = &ty else {
          panic!()
        };
        let stride = inner_type
          .unwrap_known()
          .wgsl_array_stride_in_u32s_in(layout);
        vec![0u8; length * stride * 4]
      }
      Value::Enum(variant, inner) => {
        let Type::Enum(e) = ty else {
          return vec![];
        };
        let discriminant = e
          .variants
          .iter()
          .position(|v| v.name == *variant)
          .unwrap_or(0) as u32;
        let max_inner_size = e.inner_flat_data_size_in_u32s().unwrap_or(0);
        let mut bytes = discriminant.to_ne_bytes().to_vec();
        if max_inner_size > 0 {
          // A uniform's data (`array<vec4u, M>`) starts 16 bytes in.
          if layout == BufferLayout::Uniform {
            bytes.resize(16, 0);
          }
          // The payload is the enum's `data: array<u32, N>`, which shaders
          // pack and unpack word by word with no alignment padding — the
          // flat VM word layout, not the payload type's own WGSL layout.
          if let Some(variant_def) =
            e.variants.iter().find(|v| v.name == *variant)
          {
            let inner_ty = variant_def.inner_type.unwrap_known();
            if inner_ty != Type::Unit {
              for word in inner.to_vm_words(&inner_ty) {
                bytes.extend(word.to_ne_bytes());
              }
            }
          }
        }
        bytes.resize(ty.wgsl_flat_data_size_in_u32s_in(layout) * 4, 0);
        bytes
      }
      _ => vec![],
    }
  }

  /// Deserializes a `Value` from the bytecode VM's flat stack layout (no
  /// alignment padding, matrices as cols*rows column-major scalars). The
  /// value shapes produced match the tree-walking interpreter's exactly
  /// (e.g. matrices as arrays of column vectors), so printing and GPU
  /// serialization behave identically across both runtimes.
  pub(crate) fn from_vm_words(t: &Type, words: &[u32]) -> Value {
    fn words_of(t: &Type) -> usize {
      t.flat_data_size_in_u32s(&crate::compiler::error::SourceTrace::empty())
        .unwrap() as usize
    }
    if let Some(data_type) = t.closure_data_type() {
      return Value::from_vm_words(&data_type, words);
    }
    match t {
      Type::F32 => Primitive::F32(f32::from_bits(words[0])).into(),
      Type::U32 => Primitive::U32(words[0]).into(),
      Type::I32 => Primitive::I32(words[0] as i32).into(),
      Type::Bool => Primitive::Bool(words[0] != 0).into(),
      Type::Unit => Value::Unit,
      Type::Struct(s)
        if s.name.starts_with("mat") && s.name.as_bytes().len() >= 6 =>
      {
        let cols = (s.name.as_bytes()[3] - b'0') as usize;
        let rows = (s.name.as_bytes()[5] - b'0') as usize;
        let elem = s.fields[0].field_type.kind.unwrap_known();
        let field_names = ["x", "y", "z", "w"];
        Value::Array(
          (0..cols)
            .map(|c| {
              Value::Struct(
                (0..rows)
                  .map(|r| {
                    (
                      Arc::<str>::from(field_names[r]),
                      Value::from_vm_words(
                        &elem,
                        &words[c * rows + r..c * rows + r + 1],
                      ),
                    )
                  })
                  .collect(),
              )
            })
            .collect(),
        )
      }
      Type::Struct(s) => {
        let mut map = HashMap::new();
        let mut offset = 0usize;
        for field in &s.fields {
          let field_type = field.field_type.kind.unwrap_known();
          let n = words_of(&field_type);
          map.insert(
            field.name.clone(),
            Value::from_vm_words(&field_type, &words[offset..offset + n]),
          );
          offset += n;
        }
        Value::Struct(map)
      }
      Type::Enum(e) => {
        let discriminant = words[0] as usize;
        let variant = &e.variants[discriminant];
        let inner_type = variant.inner_type.kind.unwrap_known();
        let inner = if inner_type == Type::Unit {
          Value::Unit
        } else {
          let n = words_of(&inner_type);
          Value::from_vm_words(&inner_type, &words[1..1 + n])
        };
        Value::Enum(variant.name.clone(), Box::new(inner))
      }
      Type::Array(Some(size), inner_type) if size.as_literal().is_some() => {
        let count = size.as_literal().unwrap();
        let inner = inner_type.kind.unwrap_known();
        let stride = words_of(&inner);
        Value::Array(
          (0..count as usize)
            .map(|i| {
              Value::from_vm_words(&inner, &words[i * stride..(i + 1) * stride])
            })
            .collect(),
        )
      }
      _ => panic!("from_vm_words: unsupported type {t:?}"),
    }
  }

  /// Serializes a `Value` into the bytecode VM's flat stack layout — the
  /// inverse of `from_vm_words`.
  pub(crate) fn to_vm_words(&self, t: &Type) -> Vec<u32> {
    fn words_of(t: &Type) -> usize {
      t.flat_data_size_in_u32s(&crate::compiler::error::SourceTrace::empty())
        .unwrap() as usize
    }
    if let Some(data_type) = t.closure_data_type() {
      return self.closure_data().to_vm_words(&data_type);
    }
    if let Value::Fun(_) = self {
      return self.closure_data().to_vm_words(t);
    }
    match (self, t) {
      (Value::Prim(Primitive::F32(f)), _) => vec![f.to_bits()],
      (Value::Prim(Primitive::U32(u)), _) => vec![*u],
      (Value::Prim(Primitive::I32(i)), _) => vec![*i as u32],
      (Value::Prim(Primitive::Bool(b)), _) => vec![*b as u32],
      (Value::Unit, _) => vec![],
      (Value::Array(cols), Type::Struct(s))
        if s.name.starts_with("mat") && s.name.as_bytes().len() >= 6 =>
      {
        let elem = s.fields[0].field_type.kind.unwrap_known();
        let field_names = ["x", "y", "z", "w"];
        let mut words = vec![];
        for col in cols {
          let Value::Struct(fields) = col else {
            panic!("matrix column wasn't a struct")
          };
          for name in field_names {
            if let Some(v) = fields.get(name) {
              words.extend(v.to_vm_words(&elem));
            }
          }
        }
        words
      }
      (Value::Struct(fields), Type::Struct(s)) => {
        let mut words = vec![];
        for field in &s.fields {
          let field_type = field.field_type.kind.unwrap_known();
          words.extend(fields[&field.name].to_vm_words(&field_type));
        }
        words
      }
      (Value::Enum(variant, inner), Type::Enum(e)) => {
        let discriminant = e
          .variants
          .iter()
          .position(|v| v.name == *variant)
          .expect("enum variant not found") as u32;
        let mut words = vec![discriminant];
        let inner_type = e
          .variants
          .iter()
          .find(|v| v.name == *variant)
          .unwrap()
          .inner_type
          .kind
          .unwrap_known();
        if inner_type != Type::Unit {
          words.extend(inner.to_vm_words(&inner_type));
        }
        words.resize(words_of(t), 0);
        words
      }
      (Value::Array(items), Type::Array(_, inner_type)) => {
        let inner = inner_type.kind.unwrap_known();
        let mut words = vec![];
        for item in items {
          words.extend(item.to_vm_words(&inner));
        }
        words
      }
      (Value::ZeroedArray { length }, Type::Array(_, inner_type)) => {
        let inner = inner_type.kind.unwrap_known();
        vec![0u32; length * words_of(&inner)]
      }
      _ => panic!("to_vm_words: unsupported value/type pair"),
    }
  }

  /// Deserializes a `Value` from raw GPU bytes, given the expected `Type`.
  pub(crate) fn from_gpu_bytes(bytes: &[u8], ty: &Type) -> Value {
    use crate::compiler::types::ConcreteArraySize;
    // Unsized arrays: the type carries no element count, so derive it from
    // how many whole elements fit in the returned byte slice.
    if let Type::Array(Some(ConcreteArraySize::Unsized), inner_type) = ty {
      let inner_ty = inner_type.unwrap_known();
      let elem_size = inner_ty.wgsl_flat_data_size_in_u32s();
      let align = inner_ty.wgsl_alignment_in_u32s();
      let stride = ((elem_size + align - 1) / align) * align;
      let stride_bytes = stride * 4;
      let count = if stride_bytes > 0 {
        bytes.len() / stride_bytes
      } else {
        0
      };
      let mut offset = 0;
      return Value::Array(
        (0..count)
          .map(|_| {
            let start = offset;
            let v = Self::from_gpu_bytes_at(bytes, &inner_ty, &mut offset);
            offset = start + stride_bytes;
            v
          })
          .collect(),
      );
    }
    Self::from_gpu_bytes_at(bytes, ty, &mut 0)
  }

  fn from_gpu_bytes_at(bytes: &[u8], ty: &Type, offset: &mut usize) -> Value {
    fn read_u32(bytes: &[u8], offset: &mut usize) -> u32 {
      let v = u32::from_ne_bytes(
        bytes[*offset..*offset + 4].try_into().unwrap_or([0; 4]),
      );
      *offset += 4;
      v
    }
    match ty {
      Type::U32 => Value::Prim(Primitive::U32(read_u32(bytes, offset))),
      Type::I32 => Value::Prim(Primitive::I32(read_u32(bytes, offset) as i32)),
      Type::F32 => {
        Value::Prim(Primitive::F32(f32::from_bits(read_u32(bytes, offset))))
      }
      Type::Bool => Value::Prim(Primitive::Bool(read_u32(bytes, offset) != 0)),
      Type::Struct(_) if let Some((cols, rows)) = ty.matrix_dimensions() => {
        matrix_from_gpu_bytes(bytes, ty, cols, rows, offset)
      }
      Type::Struct(s) => {
        let struct_start = *offset;
        let struct_size_u32s = ty.wgsl_flat_data_size_in_u32s();
        let mut field_cursor = 0usize;
        let mut fields_map = HashMap::new();
        for field in &s.fields {
          let inner_ty = field.field_type.unwrap_known();
          let align = inner_ty.wgsl_alignment_in_u32s();
          let size = inner_ty.wgsl_flat_data_size_in_u32s();
          field_cursor = ((field_cursor + align - 1) / align) * align;
          *offset = struct_start + field_cursor * 4;
          let v = Self::from_gpu_bytes_at(bytes, &inner_ty, offset);
          field_cursor += size;
          fields_map.insert(field.name.clone(), v);
        }
        *offset = struct_start + struct_size_u32s * 4;
        Value::Struct(fields_map)
      }
      Type::Array(Some(size), inner_type) => {
        let inner_ty = inner_type.unwrap_known();
        let elem_size = inner_ty.wgsl_flat_data_size_in_u32s();
        let align = inner_ty.wgsl_alignment_in_u32s();
        let stride = ((elem_size + align - 1) / align) * align;
        let count = size.as_literal().map(|n| n as usize).unwrap_or(0);
        Value::Array(
          (0..count)
            .map(|_| {
              let start = *offset;
              let v = Self::from_gpu_bytes_at(bytes, &inner_ty, offset);
              *offset = start + stride * 4;
              v
            })
            .collect(),
        )
      }
      Type::Enum(e) => {
        // GPU layout: { discriminant: u32, data: array<u32, N> }
        // where N = inner_flat_data_size_in_u32s() (max inner size across variants).
        let inner_size = e.inner_flat_data_size_in_u32s().unwrap_or(0);
        let discriminant = read_u32(bytes, offset) as usize;
        let inner_data_start = *offset;
        *offset += inner_size * 4;
        if let Some(variant) = e.variants.get(discriminant) {
          let inner_ty = variant.inner_type.unwrap_known();
          // The payload words are flat (see `to_binding_bytes`).
          let inner_value = if inner_ty == Type::Unit {
            Value::Unit
          } else {
            let words: Vec<u32> = (0..inner_size)
              .map(|i| {
                let mut word_offset = inner_data_start + i * 4;
                read_u32(bytes, &mut word_offset)
              })
              .collect();
            Value::from_vm_words(&inner_ty, &words)
          };
          Value::Enum(variant.name.clone(), inner_value.into())
        } else {
          Value::Uninitialized
        }
      }
      _ => Value::Uninitialized,
    }
  }
}

impl From<Primitive> for Value {
  fn from(primitive: Primitive) -> Self {
    Self::Prim(primitive)
  }
}

/// Describes what data to write into a GPU buffer binding before a dispatch.
#[derive(Debug, Clone, PartialEq)]
pub enum BufferUpload {
  /// Upload the given bytes verbatim.
  Data(Vec<u8>),
  /// Zero-fill `byte_count` bytes on the GPU side (no CPU allocation needed).
  Clear { byte_count: u64 },
  /// Copy another binding's buffer, on the GPU.
  CopyFrom((u8, u8)),
  /// Bind a texture to a texture binding.
  Texture(TextureHandle),
  /// Set a sampler binding's settings.
  Sampler(SamplerSettings),
}

/// What a draw draws besides its shaders: how many vertices (or indices)
/// and instances, and the buffers of the GPU-bound globals it reads as its
/// index buffer and as vertex data (see `vertex_inputs`).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct DrawGeometry {
  /// The vertices drawn, or the indices with `indices`.
  pub count: u32,
  pub instance_count: u32,
  pub indices: Option<(u8, u8)>,
  /// The arrays feeding the vertex shader's data parameters, in order:
  /// stepping per vertex, then per instance.
  pub vertex_data: Option<(u8, u8)>,
  pub(crate) instance_data: Option<(u8, u8)>,
}

impl DrawGeometry {
  /// `count` vertices of `instance_count` instances, with no buffers.
  pub fn counts(count: u32, instance_count: u32) -> Self {
    Self {
      count,
      instance_count,
      indices: None,
      vertex_data: None,
      instance_data: None,
    }
  }

  /// The event-log line for a draw of `vert` and `frag`: the builtin, the
  /// shaders, the vertex (or index) count, then the instance count when
  /// it isn't 1.
  pub fn log_line(&self, vert: &str, frag: &str) -> String {
    let builtin = if self.indices.is_some() {
      "dispatch-indexed-render-shaders"
    } else {
      "dispatch-render-shaders"
    };
    let count = self.count;
    match self.instance_count {
      1 => format!("{builtin} {vert} {frag} {count}"),
      instances => format!("{builtin} {vert} {frag} {count} {instances}"),
    }
  }

  /// The buffers the draw reads, by binding key.
  pub fn buffers(&self) -> impl Iterator<Item = (u8, u8)> {
    [self.indices, self.vertex_data, self.instance_data]
      .into_iter()
      .flatten()
  }
}

/// Internal frame-level GPU command, used by StdoutIO to pass commands to
/// the wgpu renderer in window.rs. Entry points are referenced by dense id
/// (index into the env's GPU entry table, resolved once at dispatch-record
/// time) so the GPU frame loop never does string work.
#[derive(Debug, Clone, PartialEq)]
pub enum WindowEvent {
  RenderShaders {
    vert: u16,
    frag: u16,
    geometry: DrawGeometry,
    pre_upload: Vec<((u8, u8), BufferUpload)>,
    settings: RenderSettings,
    /// If Some, render to this texture binding instead of the screen.
    render_target: Option<(u8, u8)>,
  },
  /// Clears a render target (the screen when `None`): its color to
  /// `color` and its depth buffer to `depth`, each when given.
  ClearTarget {
    render_target: Option<(u8, u8)>,
    pre_upload: Vec<((u8, u8), BufferUpload)>,
    color: Option<[f32; 4]>,
    depth: Option<f32>,
  },
  ComputeShader {
    entry: u16,
    workgroup_count: (u32, u32, u32),
    pre_upload: Vec<((u8, u8), BufferUpload)>,
  },
  /// Replaces a texture's contents with RGBA8 pixels, in place.
  WriteTexture {
    texture: TextureHandle,
    pixels: Vec<u8>,
  },
}

/// One GPU entry point, as `window.rs` needs it: the WGSL-compiled entry
/// name and the (group, binding) keys of every buffer binding the entry's
/// code (transitively) references. Indexed by dense entry id — the ids
/// `WindowEvent` carries. Each pipeline's bind group layouts are built from
/// exactly these sets, so a pipeline's per-stage binding budget only pays
/// for what its own entry points use.
#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub struct GpuEntryInfo {
  pub name: String,
  pub(crate) used_bindings: Vec<(u8, u8)>,
  /// A vertex entry's data parameters' layouts, in order (see
  /// `vertex_inputs`).
  pub(crate) vertex_inputs: Vec<VertexInputLayout>,
  /// A fragment entry with a `frag-depth` output: its pipelines need a
  /// depth attachment even with depth testing off.
  pub(crate) writes_frag_depth: bool,
}

/// A single observable event emitted by the interpreter, recorded by StringIO
/// in order of occurrence.
#[derive(Debug, Clone, PartialEq)]
pub enum IOEvent {
  Print(String),
  SpawnWindow,
  DispatchShaders {
    vert: String,
    frag: String,
    /// Vertices, or indices when `indexed`.
    count: u32,
    instance_count: u32,
    indexed: bool,
  },
  DispatchComputeShader {
    entry: String,
    workgroup_count: (u32, u32, u32),
  },
  StartAudio {
    entry: String,
    /// The batch size the program set, if it set one.
    batch_frames: Option<u32>,
    /// The sample rate the program set, if it set one.
    sample_rate: Option<u32>,
  },
  /// A MIDI message sent from the main thread, its bytes status first.
  MidiOut(Vec<u8>),
  CloseWindow,
}

/// Snapshot of merged MIDI input state, consumed by the per-frame
/// (main thread) and per-batch (audio thread) refreshes of the implicit
/// `easl_midi_*` globals backing the MIDI query builtins. Produced by the
/// live listener (`crate::midi`) on `StdoutIO`, and by fixed spoofed
/// values on the test IO managers (the trait default is silence, so test
/// suites stay deterministic on machines with real MIDI devices).
#[derive(Debug, Clone, Copy, PartialEq)]
pub struct MidiNoteState {
  /// MIDI note number, 0-127.
  pub note: u32,
  /// Strike velocity, 0..1.
  pub velocity: f32,
  /// Polyphonic key pressure (poly aftertouch) on this note, 0..1;
  /// starts at 0. on press, only moves on controllers with per-note
  /// pressure — see `MidiState::channel_aftertouch` for the common
  /// whole-keyboard flavor.
  pub aftertouch: f32,
}

#[derive(Debug, Clone, PartialEq)]
pub struct MidiState {
  /// Currently-held notes in press order.
  pub down_notes: Vec<MidiNoteState>,
  /// Last received value of each control-change controller (0-127),
  /// normalized to 0..1.
  pub cc: [f32; 128],
  /// Channel pressure (channel aftertouch), 0..1 — the whole-keyboard
  /// pressure most controllers send.
  pub channel_aftertouch: f32,
  /// Pitch-bend position, -1..1 with 0. at center.
  pub pitch_bend: f32,
  /// Bumped on every state change — refresh sites skip all work (and all
  /// allocation) when it hasn't moved since their last refresh.
  pub generation: u64,
}

impl Default for MidiState {
  fn default() -> Self {
    Self {
      down_notes: vec![],
      cc: [0.; 128],
      channel_aftertouch: 0.,
      pitch_bend: 0.,
      generation: 0,
    }
  }
}

impl MidiState {
  #[cfg(feature = "window")]
  /// Applies one raw MIDI message (status byte first) to the state, merging
  /// all channels, and bumps `generation` if it changed anything. Returns
  /// whether it did: messages easl doesn't track (clock, sysex, program
  /// change, pressure on a note that isn't held) leave the state untouched.
  pub(crate) fn apply_message(&mut self, message: &[u8]) -> bool {
    if message.is_empty() {
      return false;
    }
    // Channels are merged: only the message kind nibble matters.
    match message[0] & 0xF0 {
      0x90 | 0x80 if message.len() >= 3 => {
        let note = (message[1] & 0x7F) as u32;
        let velocity = (message[2] & 0x7F) as f32 / 127.;
        // Note-on with velocity 0 is a note-off by convention.
        let is_on = message[0] & 0xF0 == 0x90 && velocity > 0.;
        if is_on {
          if let Some(existing) =
            self.down_notes.iter_mut().find(|n| n.note == note)
          {
            // A re-strike restarts the note: fresh velocity, and the
            // pressure envelope starts over.
            existing.velocity = velocity;
            existing.aftertouch = 0.;
          } else {
            self.down_notes.push(MidiNoteState {
              note,
              velocity,
              aftertouch: 0.,
            });
          }
        } else {
          self.down_notes.retain(|n| n.note != note);
        }
      }
      0xB0 if message.len() >= 3 => {
        self.cc[(message[1] & 0x7F) as usize] =
          (message[2] & 0x7F) as f32 / 127.;
      }
      // Polyphonic key pressure (per-note aftertouch); pressure on a note
      // that isn't held is meaningless, so it's dropped.
      0xA0 if message.len() >= 3 => {
        let note = (message[1] & 0x7F) as u32;
        let Some(held) = self.down_notes.iter_mut().find(|n| n.note == note)
        else {
          return false;
        };
        held.aftertouch = (message[2] & 0x7F) as f32 / 127.;
      }
      // Channel pressure (whole-keyboard aftertouch); one data byte.
      0xD0 if message.len() >= 2 => {
        self.channel_aftertouch = (message[1] & 0x7F) as f32 / 127.;
      }
      0xE0 if message.len() >= 3 => {
        let raw =
          ((message[2] & 0x7F) as i32) << 7 | (message[1] & 0x7F) as i32;
        self.pitch_bend = (raw - 8192) as f32 / 8192.;
      }
      _ => return false,
    }
    self.generation = self.generation.wrapping_add(1);
    true
  }
  /// The flat VM/GPU words for the implicit `easl_midi_notes` table that
  /// `get-midi-note` reads: 128 `Option<MidiNote>` entries in note-number
  /// order, 4 words each — the enum discriminant (0 = `None`, 1 = `Some`,
  /// matching the builtin `Option`'s variant order) then the `MidiNote`
  /// payload (note, velocity bits, aftertouch bits), zero-padded for
  /// `None`. Matches `Value::to_vm_words` for `[128: (Option MidiNote)]`,
  /// so the tree-walker's value-built uploads and the VM's slot words
  /// agree byte-for-byte (pinned by the `get_midi_note_gpu` round trip).
  pub(crate) fn note_table_words(&self) -> Vec<u32> {
    let mut words = Vec::with_capacity(128 * 4);
    for note_num in 0..128u32 {
      match self.down_notes.iter().find(|n| n.note == note_num) {
        Some(n) => words.extend([
          1,
          n.note,
          n.velocity.to_bits(),
          n.aftertouch.to_bits(),
        ]),
        None => words.extend([0, 0, 0, 0]),
      }
    }
    words
  }

  /// The `Value` form of `note_table_words` for the tree-walking
  /// interpreter's `easl_midi_notes` binding — a 128-element array of
  /// `Some`/`None` (built by variant name, so it's independent of the
  /// enum's discriminant order; the GPU upload serializes it through the
  /// binding's concrete type).
  pub(crate) fn note_table_value(&self) -> Value {
    Value::Array(
      (0..128u32)
        .map(|note_num| {
          match self.down_notes.iter().find(|n| n.note == note_num) {
            Some(n) => Value::Enum(
              "Some".into(),
              Box::new(Value::Struct(
                [
                  ("note".into(), Value::Prim(Primitive::U32(n.note))),
                  ("velocity".into(), Value::Prim(Primitive::F32(n.velocity))),
                  (
                    "aftertouch".into(),
                    Value::Prim(Primitive::F32(n.aftertouch)),
                  ),
                ]
                .into_iter()
                .collect(),
              )),
            ),
            None => Value::Enum("None".into(), Box::new(Value::Unit)),
          }
        })
        .collect(),
    )
  }
}

/// Spoofed ambient window/input values for tests: when set on an IO
/// manager, its window-info accessors report these instead of real state,
/// so tests can assert that values plumb through the runtime (including
/// into GPU-side window-info bindings) deterministically.
#[derive(Debug, Clone, PartialEq)]
pub struct SpoofedWindowInfo {
  pub size: (u32, u32),
  pub time: f32,
  pub delta_time: f32,
  pub frame_index: u32,
  pub mouse_coords: (u32, u32),
  pub mouse_present: bool,
  pub mouse_down: bool,
  pub mouse_just_down: bool,
  pub mouse_right_down: bool,
  pub mouse_right_just_down: bool,
  pub mouse_delta: (f32, f32),
  pub mouse_scroll_delta: (f32, f32),
  pub mouse_captured: bool,
  /// Keys reported as currently held down.
  pub keys_down: Vec<String>,
  /// Keys reported as pressed this frame.
  pub keys_just_down: Vec<String>,
}

/// The current value of one window-info binding source, as flat u32 words
/// in the VM/GPU layout (shared by both CPU runtimes so their refreshes
/// agree).
pub(crate) fn window_info_words<IO: IOManager>(
  source: &WindowInfoBindingSource,
  io: &IO,
) -> Vec<u32> {
  match source {
    WindowInfoBindingSource::Simple(kind) => match kind {
      WindowInfoKind::Resolution => {
        let (w, h) = io.window_size();
        vec![w, h]
      }
      WindowInfoKind::Time => vec![io.window_time().to_bits()],
      WindowInfoKind::DeltaTime => vec![io.window_delta_time().to_bits()],
      WindowInfoKind::FrameIndex => vec![io.window_frame_index()],
      WindowInfoKind::MouseCoords => {
        let (x, y) = io.mouse_coords();
        vec![x, y]
      }
      WindowInfoKind::MousePresent => vec![io.mouse_present() as u32],
      WindowInfoKind::MouseDown => vec![io.mouse_down() as u32],
      WindowInfoKind::MouseJustDown => vec![io.mouse_just_down() as u32],
      WindowInfoKind::MouseRightDown => vec![io.mouse_right_down() as u32],
      WindowInfoKind::MouseRightJustDown => {
        vec![io.mouse_right_just_down() as u32]
      }
      WindowInfoKind::MouseDelta => {
        let (x, y) = io.mouse_delta();
        vec![x.to_bits(), y.to_bits()]
      }
      WindowInfoKind::MouseScrollDelta => {
        let (x, y) = io.mouse_scroll_delta();
        vec![x.to_bits(), y.to_bits()]
      }
      WindowInfoKind::MouseCaptured => vec![io.mouse_captured() as u32],
      WindowInfoKind::KeyDown | WindowInfoKind::KeyJustDown => {
        unreachable!(
          "key queries are recorded as KeyDown/KeyJustDown sources, never \
           Simple"
        )
      }
    },
    WindowInfoBindingSource::KeyDown(key) => {
      vec![io.key_down(key) as u32]
    }
    WindowInfoBindingSource::KeyJustDown(key) => {
      vec![io.key_just_down(key) as u32]
    }
  }
}

/// Which shader stages actually reference a binding, derived from the
/// transitive effects of each GPU entry point. `window.rs` maps this to
/// `wgpu::ShaderStages` when building bind group layouts — declaring only
/// genuinely-used stages matters because per-stage binding budgets are
/// limited (Metal caps the vertex stage at 16 buffer slots total, counting
/// every vertex-visible layout binding whether or not the shader uses it).
#[derive(
  Debug, Clone, Copy, PartialEq, Eq, Default, Serialize, Deserialize,
)]
pub struct BindingStages {
  pub vertex: bool,
  pub fragment: bool,
  pub compute: bool,
}

/// Everything `window.rs` needs to create and validate the wgpu binding for
/// one GPU-bound top-level variable.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct GpuBindingInfo {
  pub group: u8,
  pub binding: u8,
  /// Source-level variable name, for human-readable diagnostics.
  pub name: Arc<str>,
  pub kind: GpuBufferKind,
  /// Static size in bytes; 0 for dynamically-sized (unsized array) bindings.
  pub(crate) byte_size: u64,
  pub stages: BindingStages,
  /// For a read-only view of a storage-write var (see
  /// [`crate::compiler::storage_views`]): the var's binding, whose buffer
  /// is bound here too. A view has no buffer, uploads, or readbacks of its
  /// own.
  pub(crate) alias_of: Option<(u8, u8)>,
}

/// Describes the GPU buffer type for a top-level variable binding.
/// Used by `window.rs` to create the correct wgpu binding.
#[derive(Debug, Clone, Copy, PartialEq, Serialize, Deserialize)]
pub enum GpuBufferKind {
  Uniform,
  StorageReadOnly,
  StorageReadWrite,
  /// A 2D texture bound via `@group/@binding` with `Handle` address space.
  /// Backed by a `wgpu::Texture` rather than a `wgpu::Buffer`.
  Texture2D,
  /// A `Sampler` (also in the `Handle` address space), backed by a
  /// `wgpu::Sampler`.
  Sampler,
}

/// Tracks whether a GPU-bound buffer is in sync between CPU and GPU.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum SharedBufferState {
  /// CPU and GPU hold the same data.
  Synced,
  /// The GPU wrote to this buffer; the CPU value is stale.
  CPUOutOfDate,
  /// The CPU wrote to this buffer; the GPU copy needs to be uploaded.
  GPUOutOfDate,
}

/// The GPU-facing interface of a validated program: everything `GpuCore`
/// creation needs, derivable without constructing an evaluation
/// environment. Environment construction goes through this too, so
/// embedders that create the `GpuCore` themselves before spawning the
/// runtime (e.g. easl_studio) can never diverge from the runtime's own
/// derivation.
#[derive(Serialize, Deserialize)]
pub struct DerivedGpuInterface {
  pub(crate) binding_vars:
    Vec<(GroupAndBinding, Arc<str>, Type, VariableAddressSpace)>,
  pub(crate) binding_stages: HashMap<Arc<str>, BindingStages>,
  pub gpu_entries: Vec<GpuEntryInfo>,
  /// Source-level entry name -> dense id into `gpu_entries`.
  pub(crate) gpu_entry_ids: HashMap<Arc<str>, u16>,
  /// The bindings of the read-only views render shaders read storage-write
  /// vars through, each an alias of its var's binding.
  pub(crate) read_view_infos: Vec<GpuBindingInfo>,
}

impl DerivedGpuInterface {
  pub fn binding_infos(&self) -> Vec<GpuBindingInfo> {
    let mut infos =
      gpu_binding_infos_from(&self.binding_vars, &self.binding_stages);
    infos.extend(self.read_view_infos.iter().cloned());
    infos
  }
}

/// The components of a matrix column (a vector struct value), in order.
const VECTOR_COMPONENTS: [&str; 4] = ["x", "y", "z", "w"];

/// A matrix value's GPU bytes: its columns (vector structs, the runtimes'
/// matrix representation) laid out as WGSL's column vectors, each padded to
/// the column stride.
fn matrix_to_binding_bytes(matrix: &Value, ty: &Type, rows: usize) -> Vec<u8> {
  let Type::Struct(s) = ty else { unreachable!() };
  let element = s.fields[0].field_type.unwrap_known();
  let Value::Array(columns) = matrix else {
    panic!("a matrix value wasn't an array of columns")
  };
  let padding = (wgsl_matrix_column_stride_in_u32s(rows) - rows) * 4;
  let mut bytes = vec![];
  for column in columns {
    let Value::Struct(components) = column else {
      panic!("a matrix column wasn't a vector")
    };
    for component in &VECTOR_COMPONENTS[..rows] {
      bytes.extend(
        components[*component]
          .to_binding_bytes(&element, BufferLayout::Storage),
      );
    }
    bytes.extend(std::iter::repeat_n(0u8, padding));
  }
  bytes
}

/// Reads a matrix from GPU bytes at `offset`, the inverse of
/// `matrix_to_binding_bytes`.
fn matrix_from_gpu_bytes(
  bytes: &[u8],
  ty: &Type,
  cols: usize,
  rows: usize,
  offset: &mut usize,
) -> Value {
  let Type::Struct(s) = ty else { unreachable!() };
  let element = s.fields[0].field_type.unwrap_known();
  let stride = wgsl_matrix_column_stride_in_u32s(rows) * 4;
  let start = *offset;
  let columns = (0..cols)
    .map(|col| {
      *offset = start + col * stride;
      Value::Struct(
        VECTOR_COMPONENTS[..rows]
          .iter()
          .map(|component| {
            (
              Arc::<str>::from(*component),
              Value::from_gpu_bytes_at(bytes, &element, offset),
            )
          })
          .collect(),
      )
    })
    .collect();
  *offset = start + cols * stride;
  Value::Array(columns)
}

/// Pads a GPU buffer size to its binding kind's granularity. Storage
/// buffers use word (4-byte) granularity with a one-word minimum: WGSL
/// derives `arrayLength` from the buffer's byte size, so any extra
/// padding on a runtime-sized storage binding reads back as phantom
/// elements (empty arrays are the exception — see
/// `unsized_array_min_bytes`). Uniform (and other) bindings keep the
/// 16-byte padding WGSL uniform layouts expect.
/// One element's stride in bytes for an unsized-array type — the
/// minimum buffer size wgpu accepts for a storage binding of that type.
/// An empty runtime-sized array therefore always occupies (and, via
/// `arrayLength`, reports) exactly one phantom zeroed element on the
/// GPU; non-empty arrays get exact sizes.
fn unsized_array_min_bytes(ty: &Type) -> Option<u64> {
  let Type::Array(
    Some(crate::compiler::types::ConcreteArraySize::Unsized),
    inner,
  ) = ty
  else {
    return None;
  };
  let inner_ty = inner.unwrap_known();
  let elem_size = inner_ty.wgsl_flat_data_size_in_u32s();
  let align = inner_ty.wgsl_alignment_in_u32s();
  let stride = ((elem_size + align - 1) / align) * align;
  Some(stride as u64 * 4)
}

fn padded_buffer_bytes(raw_bytes: u64, storage: bool) -> u64 {
  if storage {
    ((raw_bytes + 3) / 4 * 4).max(4)
  } else {
    ((raw_bytes + 15) / 16 * 16).max(16)
  }
}

fn gpu_binding_infos_from(
  binding_vars: &[(GroupAndBinding, Arc<str>, Type, VariableAddressSpace)],
  binding_stages: &HashMap<Arc<str>, BindingStages>,
) -> Vec<GpuBindingInfo> {
  binding_vars
    .iter()
    .map(|(gb, name, ty, addr)| {
      let kind = match addr {
        VariableAddressSpace::Uniform => GpuBufferKind::Uniform,
        VariableAddressSpace::StorageRead => GpuBufferKind::StorageReadOnly,
        VariableAddressSpace::StorageReadWrite => {
          GpuBufferKind::StorageReadWrite
        }
        VariableAddressSpace::Handle if ty.is_sampler() => {
          GpuBufferKind::Sampler
        }
        VariableAddressSpace::Handle => GpuBufferKind::Texture2D,
        _ => unreachable!(),
      };
      // Textures and samplers have no buffer size (handled separately in
      // window.rs). 0 for unsized arrays → size handled dynamically in
      // window.rs.
      let size =
        if matches!(kind, GpuBufferKind::Texture2D | GpuBufferKind::Sampler) {
          0
        } else {
          let u32s = ty.wgsl_flat_data_size_in_u32s_in(BufferLayout::of(addr));
          if u32s == 0 {
            0
          } else {
            padded_buffer_bytes(
              u32s as u64 * 4,
              matches!(
                kind,
                GpuBufferKind::StorageReadOnly
                  | GpuBufferKind::StorageReadWrite
              ),
            )
          }
        };
      GpuBindingInfo {
        group: gb.group,
        binding: gb.binding,
        name: name.clone(),
        kind,
        byte_size: size,
        stages: binding_stages.get(name).copied().unwrap_or_default(),
        alias_of: None,
      }
    })
    .collect()
}

/// Derives the [`DerivedGpuInterface`] of a validated program. Only vars
/// actually referenced by GPU code (`Program::gpu_used_globals`) become
/// binding vars: a GPU-space var no shader touches is an ordinary CPU
/// value with no buffer, no uploads, and no readbacks — its declaration
/// exists only in the emitted WGSL.
pub fn derive_gpu_interface(program: &Program) -> DerivedGpuInterface {
  let gpu_used = program.gpu_used_globals();
  let binding_vars: Vec<(
    GroupAndBinding,
    Arc<str>,
    Type,
    VariableAddressSpace,
  )> = program
    .top_level_vars
    .iter()
    .filter_map(|var| {
      if let TopLevelVariableKind::Var {
        address_space,
        group_and_binding: Some(binding_spec),
      } = var.kind
        && gpu_used.contains(&var.name)
      {
        matches!(
          address_space,
          VariableAddressSpace::Uniform
            | VariableAddressSpace::StorageRead
            | VariableAddressSpace::StorageReadWrite
            | VariableAddressSpace::Handle
        )
        .then(|| {
          (
            binding_spec.specified(),
            var.name.clone(),
            var.var_type.clone(),
            address_space,
          )
        })
      } else {
        None
      }
    })
    .collect();
  // Which shader stages actually touch each GPU-bound global: union the
  // transitive effect read/write sets of every GPU entry point (this
  // covers implicit dispatched-closure scope bindings too — the scope
  // rewrite marks their reads as global). `gpu_read_and_written_globals`
  // rather than `read_and_written_globals`: length-only reads still
  // require the binding to be visible, since WGSL's arrayLength derives
  // from buffer size.
  let mut binding_stages: HashMap<Arc<str>, BindingStages> = HashMap::new();
  // A render entry reading a storage-write var through its read-only view
  // uses the view's binding instead (see `crate::compiler::storage_views`).
  let views = &program.storage_read_views;
  let mut view_stages: HashMap<Arc<str>, BindingStages> = HashMap::new();
  // Dense GPU entry table: every vertex/fragment/compute entry point gets
  // an id (its index), its WGSL-compiled name, and the (group, binding)
  // keys of the buffer bindings its code transitively references — the
  // basis for per-pipeline bind group layouts in window.rs. Sorted by
  // name so ids are deterministic across runs.
  let group_and_binding_by_name: HashMap<&Arc<str>, (u8, u8)> = binding_vars
    .iter()
    .map(|(gb, name, _, _)| (name, (gb.group, gb.binding)))
    .collect();
  let mut gpu_entries: Vec<GpuEntryInfo> = vec![];
  let mut gpu_entry_ids: HashMap<Arc<str>, u16> = HashMap::new();
  let mut entry_fns: Vec<(
    Arc<str>,
    EntryPoint,
    EffectType,
    bool,
    Vec<VertexInputLayout>,
  )> = vec![];
  for f in program.abstract_functions_iter() {
    let f = f.read().unwrap();
    let Some(entry) = f.entry_point else {
      continue;
    };
    let FunctionImplementationKind::Composite(implementation) =
      &f.implementation
    else {
      continue;
    };
    let implementation = implementation.read().unwrap();
    let effects = implementation.effects();
    if !matches!(entry, EntryPoint::Cpu | EntryPoint::Audio) {
      entry_fns.push((
        f.name.clone(),
        entry,
        effects.clone(),
        entry == EntryPoint::Fragment && implementation.writes_frag_depth(),
        implementation.vertex_inputs.clone(),
      ));
    }
    let (reads, writes) = effects.gpu_read_and_written_globals();
    for name in reads.into_iter().chain(writes.into_iter()) {
      let stages = if views.reads_through_view(&f.name, &name) {
        view_stages.entry(name).or_default()
      } else {
        binding_stages.entry(name).or_default()
      };
      match entry {
        EntryPoint::Vertex => stages.vertex = true,
        EntryPoint::Fragment => stages.fragment = true,
        EntryPoint::Compute(_) => stages.compute = true,
        EntryPoint::Cpu | EntryPoint::Audio => {}
      }
    }
  }
  entry_fns.sort_by(|(a, ..), (b, ..)| a.cmp(b));
  for (name, _, effects, writes_frag_depth, vertex_inputs) in entry_fns {
    let (reads, writes) = effects.gpu_read_and_written_globals();
    let mut used_bindings: Vec<(u8, u8)> = vec![];
    for global in reads.into_iter().chain(writes.into_iter()) {
      let key = match views.view_of(&global) {
        Some(view)
          if views.reads_through_view(&name, &global)
            && group_and_binding_by_name.contains_key(&global) =>
        {
          Some((view.binding.group, view.binding.binding))
        }
        _ => group_and_binding_by_name.get(&global).copied(),
      };
      if let Some(key) = key
        && !used_bindings.contains(&key)
      {
        used_bindings.push(key);
      }
    }
    gpu_entry_ids.insert(name.clone(), gpu_entries.len() as u16);
    gpu_entries.push(GpuEntryInfo {
      name: compile_word(name.clone()),
      used_bindings,
      vertex_inputs,
      writes_frag_depth,
    });
  }
  let read_view_infos = views
    .views
    .iter()
    .filter_map(|view| {
      let var = binding_vars
        .iter()
        .find(|(_, name, ..)| *name == view.var)?;
      let mut info =
        gpu_binding_infos_from(slice::from_ref(var), &HashMap::new()).pop()?;
      info.alias_of = Some((info.group, info.binding));
      info.group = view.binding.group;
      info.binding = view.binding.binding;
      info.name = format!("{} (read-only view)", view.var).into();
      info.kind = GpuBufferKind::StorageReadOnly;
      info.stages = view_stages.get(&view.var).copied().unwrap_or_default();
      Some(info)
    })
    .collect();
  DerivedGpuInterface {
    binding_vars,
    binding_stages,
    gpu_entries,
    gpu_entry_ids,
    read_view_infos,
  }
}

/// One frame of a `spawn-window` loop, abstracted over the executing
/// backend. The tree-walking interpreter and the bytecode-VM CPU runtime
/// each implement this; the per-IO-manager frame loops (real winit window,
/// StringIO's simulated frames, CaptureIO's headless frames) are written
/// once against this trait and work for both.
pub trait FrameDriver {
  type IO: IOManager;
  fn io_mut(&mut self) -> &mut Self::IO;
  fn wgsl(&self) -> &str;
  fn binding_infos(&self) -> Vec<GpuBindingInfo>;
  fn gpu_entries(&self) -> Vec<GpuEntryInfo>;
  /// Runs the frame body once. `Err(EvalException::CloseWindow)` stops the
  /// frame loop.
  fn run_frame(&mut self) -> Result<(), EvalException>;
  /// Overwrites the CPU-side value of the GPU-bound global at (`group`,
  /// `binding`) from raw GPU-layout bytes, marking it synced. For embedders
  /// whose IO manager owns a binding's GPU buffer and streams its live
  /// value into the running program each frame (easl_studio's sliders).
  /// Default: no-op.
  fn overwrite_binding_bytes(
    &mut self,
    _group: u8,
    _binding: u8,
    _bytes: &[u8],
  ) {
  }
}

/// Tree-walking-interpreter frame driver: evaluates the callback body once
/// per frame.
pub(crate) struct AstFrameDriver<'a, IO: IOManager> {
  pub body: Exp<ExpTypeInfo>,
  pub env: &'a mut EvaluationEnvironment<IO>,
}

impl<IO: IOManager> FrameDriver for AstFrameDriver<'_, IO> {
  type IO = IO;
  fn io_mut(&mut self) -> &mut IO {
    &mut self.env.io
  }
  fn wgsl(&self) -> &str {
    self.env.wgsl()
  }
  fn binding_infos(&self) -> Vec<GpuBindingInfo> {
    self.env.binding_infos()
  }
  fn gpu_entries(&self) -> Vec<GpuEntryInfo> {
    self.env.gpu_entries.clone()
  }
  fn run_frame(&mut self) -> Result<(), EvalException> {
    self.env.adopt_shared_globals();
    self.env.refresh_window_info_bindings();
    self.env.refresh_midi_state();
    let result = eval(self.body.clone(), self.env).map(|_| ());
    // Publish on success and on close-window (the frame's writes are still
    // real); genuine errors abort the run, so skip the publish.
    if matches!(result, Ok(()) | Err(EvalException::CloseWindow)) {
      self.env.publish_shared_globals(0);
    }
    result
  }
  fn overwrite_binding_bytes(&mut self, group: u8, binding: u8, bytes: &[u8]) {
    self
      .env
      .overwrite_binding_from_gpu_bytes(group, binding, bytes);
  }
}

/// How a program asks the host to open its audio streams: what it set
/// before its first `start-audio` or `start-listening`
/// (`set-audio-batch-size`, `set-sample-rate`). A host that opens real
/// devices requests these from them; one that doesn't (tests, an embedder
/// running its own audio engine) may ignore them.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub struct AudioStreamSettings {
  /// The frames per batch (one device callback) to request, or `None` when
  /// the program didn't set one (a native stream then requests 512). A
  /// device clamps it to the sizes it supports.
  pub batch_frames: Option<u32>,
  /// The rate the program's audio code runs at, or `None` for the output
  /// device's. A device that can't run at it is resampled.
  pub sample_rate: Option<u32>,
}

pub trait IOManager: Sized {
  fn println(&mut self, s: &str);
  /// `vert`/`frag` are dense GPU entry ids (see `GpuEntryInfo`); the name
  /// parameters carry the source-level names for event-log IO managers.
  fn record_draw(
    &mut self,
    vert: u16,
    frag: u16,
    vert_name: &str,
    frag_name: &str,
    geometry: DrawGeometry,
    pre_upload: Vec<((u8, u8), BufferUpload)>,
    settings: RenderSettings,
    render_target: Option<(u8, u8)>,
  ) -> Result<(), EvalError>;
  /// Queues clearing `render_target` (the screen when `None`): its color
  /// to `color` and its depth to `depth`, each when given. IO managers
  /// without a GPU ignore it.
  fn record_clear(
    &mut self,
    _render_target: Option<(u8, u8)>,
    _pre_upload: Vec<((u8, u8), BufferUpload)>,
    _color: Option<[f32; 4]>,
    _depth: Option<f32>,
  ) -> Result<(), EvalError> {
    Ok(())
  }
  fn record_compute(
    &mut self,
    entry: u16,
    entry_name: &str,
    workgroup_count: (u32, u32, u32),
    pre_upload: Vec<((u8, u8), BufferUpload)>,
  ) -> Result<(), EvalError>;
  /// Queues replacing `texture`'s contents with `pixels`, in GPU program
  /// order with the other recorded work. An IO manager that can't queue it
  /// returns the pixels, and the texture is replaced by a new one instead.
  fn record_texture_write(
    &mut self,
    _texture: &TextureHandle,
    pixels: Vec<u8>,
  ) -> Result<(), Vec<u8>> {
    Err(pixels)
  }
  fn take_frame_draw_calls(&mut self) -> Vec<WindowEvent>;
  fn record_close_window(&mut self);
  /// Copy a GPU-written buffer back to CPU. Returns Some(bytes) on success,
  /// None if GPU readback is not available (e.g. in StringIO).
  fn sync_gpu_to_cpu(
    &mut self,
    group: u8,
    binding: u8,
    size: u64,
  ) -> Option<Vec<u8>>;
  /// Copy a GPU-written binding texture back to CPU as
  /// `(width, height, rgba8_pixels)`, after the GPU work queued before it.
  /// Returns None when there's no GPU. Used by `save-png`.
  fn read_texture(
    &mut self,
    _texture: &TextureHandle,
  ) -> Option<(u32, u32, Vec<u8>)> {
    None
  }
  /// Called after each implicit GPU→CPU readback with the synced variable's
  /// name. These blocking syncs are the most expensive implicit operation in
  /// the runtime, so test IO managers override this to record a log that
  /// tests can assert on — catching both spurious syncs and missing ones.
  /// Production implementations keep this default no-op.
  fn record_gpu_to_cpu_sync(&mut self, _name: &Arc<str>) {}
  /// Called for each implicit CPU→GPU upload of a dirty binding var with the
  /// uploaded variable's name (at collection time — the bytes reach the GPU
  /// when the dispatch/draw they're attached to executes). Like
  /// `record_gpu_to_cpu_sync`, test IO managers override this to assert on
  /// upload behavior; production implementations keep this default no-op.
  fn record_cpu_to_gpu_sync(&mut self, _name: &Arc<str>) {}
  /// Called when a binding gets another's value by a copy on the GPU
  /// (`BufferUpload::CopyFrom`); test IO managers override it.
  fn record_gpu_copy(&mut self, _name: &Arc<str>) {}
  /// Called when this thread publishes a thread-shared variable's snapshot
  /// at an iteration boundary. Test IO managers override this to pin
  /// exactly when cross-thread syncs happen (spurious publications are
  /// silent performance bugs); production implementations keep the no-op.
  fn record_shared_publish(&mut self, _name: &Arc<str>) {}
  /// Called when this thread adopts a newer published snapshot of a
  /// thread-shared variable at an iteration boundary. See
  /// `record_shared_publish`.
  fn record_shared_adopt(&mut self, _name: &Arc<str>) {}
  /// Returns the current window dimensions in pixels, or (1, 1) if no window
  /// is open.
  fn window_size(&self) -> (u32, u32) {
    (1, 1)
  }
  /// Returns the time in seconds since the window was opened, or 0.0 if no
  /// window is open.
  fn window_time(&self) -> f32 {
    0.0
  }
  /// Returns the time in seconds between the previous frame and the current
  /// frame, or 0.0 if no window is open.
  fn window_delta_time(&self) -> f32 {
    0.0
  }
  /// Returns the number of frames rendered since the window opened (0 on the
  /// first frame), or 0 if no window is open.
  fn window_frame_index(&self) -> u32 {
    0
  }
  /// Returns true if the given key is currently held down. `key` should be a
  /// lowercase single character like `"a"` or `"b"`. Always returns false
  /// outside of a real window (e.g. in tests).
  fn key_down(&self, _key: &str) -> bool {
    false
  }
  /// Returns true if the given key was pressed this frame (not held from a
  /// previous frame). Always returns false outside of a real window.
  fn key_just_down(&self, _key: &str) -> bool {
    false
  }
  /// Returns the pixel position of the mouse cursor relative to the window.
  /// Defaults to (0, 0) when outside a real window or before any mouse event.
  fn mouse_coords(&self) -> (u32, u32) {
    (0, 0)
  }
  /// Returns true if the mouse cursor is currently inside the window.
  /// Always returns false outside of a real window.
  fn mouse_present(&self) -> bool {
    false
  }
  /// Returns true if the left mouse button is currently held down.
  /// Always returns false outside of a real window.
  fn mouse_down(&self) -> bool {
    false
  }
  /// Returns true if the left mouse button was pressed this frame (not held
  /// from a previous frame). Always returns false outside of a real window.
  fn mouse_just_down(&self) -> bool {
    false
  }
  /// Returns true if the right (secondary) mouse button is currently held
  /// down. Always returns false outside of a real window.
  fn mouse_right_down(&self) -> bool {
    false
  }
  /// Returns true if the right mouse button was pressed this frame. Always
  /// returns false outside of a real window.
  fn mouse_right_just_down(&self) -> bool {
    false
  }
  /// Returns the raw mouse motion accumulated since the previous frame, in
  /// (unscaled) device units, with +y pointing down. Keeps reporting motion
  /// while the cursor is captured and pinned in place. Always (0, 0) outside
  /// of a real window.
  fn mouse_delta(&self) -> (f32, f32) {
    (0., 0.)
  }
  /// Returns the mouse wheel / trackpad scrolling accumulated since the
  /// previous frame, in physical pixels (like `mouse-coords`), with +y
  /// scrolling down (toward the end of a document) and +x scrolling right.
  /// A wheel that scrolls by lines counts `window::SCROLL_LINE_HEIGHT`
  /// logical pixels per line. Always (0, 0) outside of a real window.
  fn mouse_scroll_delta(&self) -> (f32, f32) {
    (0., 0.)
  }
  /// Returns true while `capture-mouse` holds the cursor (hidden and locked
  /// to the window). Always false outside of a real window.
  fn mouse_captured(&self) -> bool {
    false
  }
  /// Requests that the cursor be captured (`true`) or released (`false`).
  /// The window applies the request at the end of the current frame. A
  /// no-op outside of a real window.
  fn set_mouse_capture(&mut self, _captured: bool) {}
  /// Returns the current GPU, if any. Used by `App::resumed` to detect an
  /// existing headless GPU so it can be reused rather than replaced.
  /// Default returns `None`; overridden by IO managers with real GPU access.
  #[cfg(feature = "window")]
  fn get_gpu(
    &self,
  ) -> Option<std::sync::Arc<std::sync::RwLock<crate::window::GpuCore>>> {
    None
  }
  /// Called after the wgpu device is created so compute dispatches can run
  /// synchronously. Default no-op for IO managers without real GPU access.
  #[cfg(feature = "window")]
  fn set_gpu(
    &mut self,
    _gpu: std::sync::Arc<std::sync::RwLock<crate::window::GpuCore>>,
  ) {
  }
  /// Called before a compute dispatch to lazily initialize a headless GPU
  /// context if no window-provided GPU is available yet. Default no-op.
  #[cfg(feature = "window")]
  fn ensure_gpu_ready(
    &mut self,
    _wgsl: &str,
    _binding_infos: &[GpuBindingInfo],
    _gpu_entries: &[GpuEntryInfo],
  ) {
  }
  /// Returns the current allocated byte size of the GPU buffer for the given
  /// binding. Used to determine readback size for dynamically-sized buffers
  /// (unsized arrays) whose size can't be derived from the type alone.
  /// Default returns `None`; overridden by IO managers with real GPU access.
  fn get_buffer_byte_size(&self, _group: u8, _binding: u8) -> Option<u64> {
    None
  }
  /// Returns true if a hot-reload has been requested (e.g. the source file
  /// changed). Checked by the window loop after each frame. Default: false.
  fn reload_requested(&self) -> bool {
    false
  }
  /// Called before re-running the program after a reload. Resets transient
  /// state (GPU handle, reload flag) so the new run starts clean.
  fn reset_for_reload(&mut self) {}
  /// Whether CPU reads of GPU-written data can block on the GPU. Hosts that
  /// can't (browsers) return false: the bytecode VM then suspends at each
  /// such read (`HostSuspendReason::GpuReadback`) for the host to read back
  /// asynchronously and resume. Default: true.
  fn can_block_on_gpu(&self) -> bool {
    true
  }
  /// Executes all queued compute events immediately, keeping render events
  /// deferred for end of frame. Called by `check_cpu_readable` when a
  /// CPU instruction needs to read a GPU-written variable mid-frame.
  /// Default no-op (used by StringIO and non-GPU paths).
  fn flush_queued_compute(&mut self) {}
  /// Returns a preferred window size and whether the window should steal
  /// focus.  Defaults to `None` (OS-default size, window takes focus).
  /// Override to create a small non-intrusive window during tests.
  fn preferred_window_hints(&self) -> Option<((u32, u32), bool)> {
    None
  }
  /// Runs the spawn-window event loop, invoking `driver.run_frame()` once
  /// per frame. Returns `true` if the loop exited because a hot-reload was
  /// requested, `false` for a normal exit.
  fn run_spawn_window_driver<D: FrameDriver<IO = Self>>(
    driver: &mut D,
  ) -> Result<bool, EvalError>;
  /// Start a background audio playback thread that calls the function named
  /// `entry_name` at the audio sample rate. The function must have signature
  /// `(t: f32, rate: f32) -> f32`. `source` carries the compiled artifact —
  /// either a bytecode program (default) or C source (with the `c_audio`
  /// feature) — and is consumed by the IO manager (typically moved onto the
  /// audio thread). `source` is `None` when the run was started without
  /// audio support; IO managers that do real audio playback should return
  /// `AudioSourceMissing` in that case, while testing managers (e.g.
  /// `StringIO`) may simply record the event. `settings` is how the program
  /// asks for its streams to be opened, the same on every call of a run.
  /// Default: not supported (returns an error). Overridden by IO managers
  /// that actually link to an audio backend.
  #[cfg(feature = "window")]
  fn start_audio(
    &mut self,
    _entry_name: &str,
    _source: Option<crate::audio::AudioSource>,
    _settings: AudioStreamSettings,
  ) -> Result<(), EvalError> {
    Err(
      UserspaceEvalError::AudioRuntimeError(
        "start-audio not supported by this IO manager".to_string(),
      )
      .into(),
    )
  }
  #[cfg(not(feature = "window"))]
  fn start_audio(&mut self, _entry_name: &str) -> Result<(), EvalError> {
    Err(WindowFeatureNotEnabled.into())
  }
  /// Begins real-time audio-input capture, `None` selecting the default
  /// input device and `Some(name)` a device by name substring (see
  /// `start-listening` / `start-listening-from`). Default: a no-op — only
  /// IO managers that actually link an audio backend (`StdoutIO`) open a
  /// real capture stream, so test managers never touch an input device.
  /// `settings` is as for `start_audio`.
  fn start_audio_input(
    &mut self,
    _device: Option<&str>,
    _settings: AudioStreamSettings,
  ) -> Result<(), EvalError> {
    Ok(())
  }
  /// The names of the available audio input devices (sorted), backing the
  /// `listenable-sources` builtin. Default: empty — only IO managers that
  /// link an audio backend enumerate real devices, keeping test output
  /// deterministic rather than dependent on the host's hardware.
  fn listenable_sources(&self) -> Vec<String> {
    vec![]
  }
  /// Restarts the audio clock (`reset-audio-time`) from the audio
  /// thread's next batch. Default: a no-op — only IO managers running an
  /// audio thread have a clock.
  fn reset_audio_time(&mut self) {}
  /// The current time (`unix-time`, `precise-unix-time`), or `None`
  /// without a clock (a `Trap::Clock`). Default: the system clock. Test
  /// managers return `TEST_UNIX_INSTANT`, so goldens stay deterministic,
  /// and the web asks the browser's clock.
  fn unix_time(&mut self) -> Option<UnixInstant> {
    system_unix_time()
  }
  /// The program's arguments, which a `@cpu` entry taking a `[String]`
  /// receives (the CLI's after `--`; a web page's `args`). Default: none.
  fn arguments(&self) -> Vec<String> {
    vec![]
  }
  /// A fresh random `u32` from the system (`system-entropy`). Default: the
  /// OS's random source (`getrandom`). Test managers return a fixed
  /// sequence instead, so goldens stay deterministic, and the web asks the
  /// browser's `crypto`.
  fn system_entropy(&mut self) -> Result<u32, EvalError> {
    os_entropy()
  }
  /// Sends a MIDI message (its bytes, status first) from the main thread
  /// (the `send-midi-*` builtins). Default: dropped — only `StdoutIO`
  /// reaches real devices, and test managers record the messages instead.
  fn send_midi(&mut self, _bytes: &[u8]) {}
  /// The names of the available MIDI output ports (sorted), backing
  /// `midi-output-ports`. Default: empty, like `listenable_sources`.
  fn midi_output_ports(&self) -> Vec<String> {
    vec![]
  }
  /// Sends later MIDI messages only to the output ports whose names contain
  /// `name` (`select-midi-output`). Default: a no-op.
  fn select_midi_output(&mut self, _name: &str) -> Result<(), EvalError> {
    Ok(())
  }
  /// The sample rate the audio stream runs (or would run) at for a program
  /// that doesn't set one, readable before any stream exists — main-thread
  /// `(sample-rate)` calls report this until `set-sample-rate` (the audio
  /// thread's copy is written by the driver instead). `StdoutIO` queries the output device with the same
  /// config selection the stream builder uses; this default is only a
  /// no-device fallback. Test managers (`StringIO`, `ThreadSyncIO`, and
  /// `CaptureIO` via this default) pin fixed rates instead, so goldens
  /// stay machine-independent.
  fn sample_rate(&self) -> f32 {
    44_100.
  }
  /// The rate the audio output device runs at, or would run at when opened
  /// with `settings` (`output-sample-rate`). Default: `sample_rate`, the
  /// output's rate when it can't run at the program's.
  fn output_sample_rate(&self, _settings: AudioStreamSettings) -> f32 {
    self.sample_rate()
  }
  /// The rate the audio input stream captures at, or 0 when nothing is
  /// listening (`input-sample-rate`). Default: 0, like
  /// `start_audio_input`'s default, which listens to nothing.
  fn input_sample_rate(&self) -> f32 {
    0.
  }
  /// Makes the shared words (zeroed, `words` long) of the shared var at
  /// `index` holding atomics, which every participant operates on directly.
  /// The web overrides this to keep them where its audio worklet can reach
  /// them.
  fn shared_atomic_words(
    &mut self,
    _index: usize,
    words: usize,
  ) -> Arc<dyn AtomicWords> {
    NativeAtomicWords::zeroed(words)
  }
  /// The current MIDI input snapshot, read once per frame to refresh the
  /// main thread's copies of the implicit `easl_midi_*` globals (the
  /// audio thread refreshes its own copies per batch, directly from the
  /// live listener). The default is silence, keeping test suites
  /// deterministic on machines with connected MIDI devices; `StdoutIO`
  /// overrides with the live listener, and the test managers override
  /// with their spoofable state.
  fn midi_state(&self) -> MidiState {
    MidiState::default()
  }
}

pub struct StdoutIO {
  frame_draw_calls: Vec<WindowEvent>,
  #[cfg(feature = "window")]
  gpu: Option<std::sync::Arc<std::sync::RwLock<crate::window::GpuCore>>>,
  #[cfg(feature = "window")]
  reload_flag: Option<std::sync::Arc<std::sync::atomic::AtomicBool>>,
  /// When set, the window will be created at this size without taking focus.
  window_hints: Option<((u32, u32), bool)>,
  /// The program's arguments, which a `@cpu` entry taking a `[String]`
  /// receives (`IOManager::arguments`).
  pub arguments: Vec<String>,
}

impl StdoutIO {
  pub fn new() -> Self {
    Self {
      frame_draw_calls: vec![],
      #[cfg(feature = "window")]
      gpu: None,
      #[cfg(feature = "window")]
      reload_flag: None,
      window_hints: None,
      arguments: vec![],
    }
  }

  /// Creates a `StdoutIO` that will signal hot-reload readiness via `flag`.
  /// When `flag` is set to `true` the window loop exits and the program
  /// returns `ReloadRequested` so the caller can recompile and rerun.
  #[cfg(feature = "window")]
  pub fn with_reload_flag(
    flag: std::sync::Arc<std::sync::atomic::AtomicBool>,
  ) -> Self {
    Self {
      frame_draw_calls: vec![],
      gpu: None,
      reload_flag: Some(flag),
      window_hints: None,
      arguments: vec![],
    }
  }

  /// Sets window hints: a preferred size and whether the window should take
  /// focus.  Used by the test suite to create small non-intrusive windows.
  pub fn set_window_hints(&mut self, size: (u32, u32), activate: bool) {
    self.window_hints = Some((size, activate));
  }
}

impl IOManager for StdoutIO {
  fn arguments(&self) -> Vec<String> {
    self.arguments.clone()
  }

  fn println(&mut self, s: &str) {
    println!("{s}");
  }

  /// Reports the rate the stream would open at on the current default
  /// output device, so `(sample-rate)` calls that run before
  /// `start-audio` (e.g. closure constructors sizing delay buffers)
  /// agree with the stream the handoff eventually opens.
  #[cfg(feature = "window")]
  fn sample_rate(&self) -> f32 {
    crate::audio::query_output_sample_rate().unwrap_or(44_100.)
  }

  #[cfg(feature = "window")]
  fn midi_state(&self) -> MidiState {
    crate::midi::current_midi_state().as_ref().clone()
  }

  fn record_draw(
    &mut self,
    vert: u16,
    frag: u16,
    _vert_name: &str,
    _frag_name: &str,
    geometry: DrawGeometry,
    pre_upload: Vec<((u8, u8), BufferUpload)>,
    settings: RenderSettings,
    render_target: Option<(u8, u8)>,
  ) -> Result<(), EvalError> {
    self.frame_draw_calls.push(WindowEvent::RenderShaders {
      vert,
      frag,
      geometry,
      pre_upload,
      settings,
      render_target,
    });
    Ok(())
  }

  fn record_clear(
    &mut self,
    render_target: Option<(u8, u8)>,
    pre_upload: Vec<((u8, u8), BufferUpload)>,
    color: Option<[f32; 4]>,
    depth: Option<f32>,
  ) -> Result<(), EvalError> {
    self.frame_draw_calls.push(WindowEvent::ClearTarget {
      render_target,
      pre_upload,
      color,
      depth,
    });
    Ok(())
  }

  fn record_compute(
    &mut self,
    entry: u16,
    _entry_name: &str,
    workgroup_count: (u32, u32, u32),
    pre_upload: Vec<((u8, u8), BufferUpload)>,
  ) -> Result<(), EvalError> {
    self.frame_draw_calls.push(WindowEvent::ComputeShader {
      entry,
      workgroup_count,
      pre_upload,
    });
    Ok(())
  }

  fn record_texture_write(
    &mut self,
    texture: &TextureHandle,
    pixels: Vec<u8>,
  ) -> Result<(), Vec<u8>> {
    self.frame_draw_calls.push(WindowEvent::WriteTexture {
      texture: texture.clone(),
      pixels,
    });
    Ok(())
  }

  fn take_frame_draw_calls(&mut self) -> Vec<WindowEvent> {
    std::mem::take(&mut self.frame_draw_calls)
  }

  fn record_close_window(&mut self) {}

  fn sync_gpu_to_cpu(
    &mut self,
    #[allow(unused_variables)] group: u8,
    #[allow(unused_variables)] binding: u8,
    #[allow(unused_variables)] size: u64,
  ) -> Option<Vec<u8>> {
    #[cfg(feature = "window")]
    if let Some(gpu) = &self.gpu {
      return Some(gpu.read().unwrap().read_buffer(group, binding, size));
    }
    None
  }

  fn read_texture(
    &mut self,
    #[allow(unused_variables)] texture: &TextureHandle,
  ) -> Option<(u32, u32, Vec<u8>)> {
    #[cfg(feature = "window")]
    if let Some(gpu) = self.gpu.clone() {
      // The render into this texture may still be queued.
      self.flush_queued_compute();
      return Some(gpu.write().unwrap().read_texture(texture));
    }
    None
  }

  #[cfg(feature = "window")]
  fn get_gpu(
    &self,
  ) -> Option<std::sync::Arc<std::sync::RwLock<crate::window::GpuCore>>> {
    self.gpu.clone()
  }

  #[cfg(feature = "window")]
  fn set_gpu(
    &mut self,
    gpu: std::sync::Arc<std::sync::RwLock<crate::window::GpuCore>>,
  ) {
    self.gpu = Some(gpu);
  }

  #[cfg(feature = "window")]
  fn ensure_gpu_ready(
    &mut self,
    wgsl: &str,
    binding_infos: &[GpuBindingInfo],
    gpu_entries: &[GpuEntryInfo],
  ) {
    if self.gpu.is_none() {
      // On hot-reload, reuse the GPU that's already in PERSISTENT_RELOAD_STATE
      // rather than creating a brand-new headless GPU.  Without this, a
      // pre-spawn-window compute dispatch (e.g. one-shot init shader) would run
      // on a throwaway GPU and its results would be lost when setup_window()
      // replaces self.gpu with the persistent one.
      if let Some(gpu) = crate::window::persistent_gpu() {
        gpu.write().unwrap().update_for_reload(
          wgsl,
          binding_infos,
          gpu_entries,
        );
        self.gpu = Some(gpu);
      } else {
        self.gpu = Some(crate::window::create_headless_gpu_core(
          wgsl,
          binding_infos,
          gpu_entries,
        ));
      }
    }
  }

  #[cfg(feature = "window")]
  fn get_buffer_byte_size(&self, group: u8, binding: u8) -> Option<u64> {
    self.gpu.as_ref().and_then(|gpu| {
      gpu
        .read()
        .unwrap()
        .binding_buffer_sizes
        .get(&(group, binding))
        .copied()
    })
  }

  fn window_size(&self) -> (u32, u32) {
    #[cfg(feature = "window")]
    if let Some(gpu) = &self.gpu {
      return gpu.read().unwrap().window_size;
    }
    (1, 1)
  }

  fn window_time(&self) -> f32 {
    #[cfg(feature = "window")]
    if let Some(gpu) = &self.gpu {
      return gpu.read().unwrap().window_time;
    }
    0.0
  }

  fn window_delta_time(&self) -> f32 {
    #[cfg(feature = "window")]
    if let Some(gpu) = &self.gpu {
      return gpu.read().unwrap().window_delta_time;
    }
    0.0
  }

  fn window_frame_index(&self) -> u32 {
    #[cfg(feature = "window")]
    if let Some(gpu) = &self.gpu {
      return gpu.read().unwrap().window_frame_index;
    }
    0
  }

  fn key_down(&self, _key: &str) -> bool {
    #[cfg(feature = "window")]
    if let Some(gpu) = &self.gpu {
      return gpu.read().unwrap().keys_down.contains(_key);
    }
    false
  }

  fn key_just_down(&self, _key: &str) -> bool {
    #[cfg(feature = "window")]
    if let Some(gpu) = &self.gpu {
      return gpu.read().unwrap().keys_just_down.contains(_key);
    }
    false
  }

  fn mouse_coords(&self) -> (u32, u32) {
    #[cfg(feature = "window")]
    if let Some(gpu) = &self.gpu {
      return gpu.read().unwrap().mouse_coords;
    }
    (0, 0)
  }

  fn mouse_present(&self) -> bool {
    #[cfg(feature = "window")]
    if let Some(gpu) = &self.gpu {
      return gpu.read().unwrap().mouse_present;
    }
    false
  }

  fn mouse_down(&self) -> bool {
    #[cfg(feature = "window")]
    if let Some(gpu) = &self.gpu {
      return gpu.read().unwrap().mouse_down;
    }
    false
  }

  fn mouse_just_down(&self) -> bool {
    #[cfg(feature = "window")]
    if let Some(gpu) = &self.gpu {
      return gpu.read().unwrap().mouse_just_down;
    }
    false
  }

  fn mouse_right_down(&self) -> bool {
    #[cfg(feature = "window")]
    if let Some(gpu) = &self.gpu {
      return gpu.read().unwrap().mouse_right_down;
    }
    false
  }

  fn mouse_right_just_down(&self) -> bool {
    #[cfg(feature = "window")]
    if let Some(gpu) = &self.gpu {
      return gpu.read().unwrap().mouse_right_just_down;
    }
    false
  }

  fn mouse_delta(&self) -> (f32, f32) {
    #[cfg(feature = "window")]
    if let Some(gpu) = &self.gpu {
      return gpu.read().unwrap().mouse_delta;
    }
    (0., 0.)
  }

  fn mouse_scroll_delta(&self) -> (f32, f32) {
    #[cfg(feature = "window")]
    if let Some(gpu) = &self.gpu {
      return gpu.read().unwrap().mouse_scroll_delta;
    }
    (0., 0.)
  }

  fn mouse_captured(&self) -> bool {
    #[cfg(feature = "window")]
    if let Some(gpu) = &self.gpu {
      return gpu.read().unwrap().mouse_captured;
    }
    false
  }

  fn set_mouse_capture(&mut self, _captured: bool) {
    #[cfg(feature = "window")]
    if let Some(gpu) = &self.gpu {
      gpu.write().unwrap().mouse_capture_request = Some(_captured);
    }
  }

  fn reload_requested(&self) -> bool {
    #[cfg(feature = "window")]
    if let Some(flag) = &self.reload_flag {
      return flag.load(Ordering::Relaxed);
    }
    false
  }

  fn preferred_window_hints(&self) -> Option<((u32, u32), bool)> {
    self.window_hints
  }

  fn reset_for_reload(&mut self) {
    #[cfg(feature = "window")]
    {
      self.gpu = None;
      if let Some(flag) = &self.reload_flag {
        flag.store(false, Ordering::Relaxed);
      }
    }
  }

  fn flush_queued_compute(&mut self) {
    #[cfg(feature = "window")]
    {
      let gpu = match self.gpu.as_ref().map(std::sync::Arc::clone) {
        Some(gpu) => gpu,
        None => return,
      };
      let all = std::mem::take(&mut self.frame_draw_calls);
      if all.is_empty() {
        return;
      }
      // Execute all queued GPU work in program order, through the same
      // implementation the end-of-frame path uses, then block until it
      // completes so the caller can read results back. Screen draws go into
      // the frame's screen image, which end-of-frame presents.
      let mut g = gpu.write().unwrap();
      g.execute_frame_gpu_work(&all);
      g.wait_idle();
    }
  }

  fn run_spawn_window_driver<D: FrameDriver<IO = Self>>(
    driver: &mut D,
  ) -> Result<bool, EvalError> {
    #[cfg(feature = "window")]
    return crate::window::run_window_loop(driver);
    #[cfg(not(feature = "window"))]
    {
      let _ = driver;
      Err(WindowFeatureNotEnabled.into())
    }
  }

  #[cfg(feature = "window")]
  fn start_audio(
    &mut self,
    entry_name: &str,
    source: Option<crate::audio::AudioSource>,
    settings: AudioStreamSettings,
  ) -> Result<(), EvalError> {
    let Some(source) = source else {
      // Repeated call: the audio source was already consumed on the first
      // call. If a stream is actually running, re-point it at `entry_name`
      // — a cheap no-op when the name is unchanged (a typical program puts
      // `start-audio` inside a frame callback), a live entry switch when
      // it isn't. If no stream is running, the run was started without
      // audio support in the first place.
      return if crate::audio::is_audio_thread_started() {
        crate::audio::switch_vm_audio_entry(entry_name)
          .map_err(|e| UserspaceEvalError::AudioRuntimeError(e).into())
      } else {
        Err(UserspaceEvalError::AudioSourceMissing.into())
      };
    };
    match source {
      crate::audio::AudioSource::Bytecode {
        program,
        function_names,
        shared_table,
      } => crate::audio::start_audio_thread_vm(
        entry_name,
        program,
        function_names,
        shared_table,
        settings,
      )
      .map_err(|e| UserspaceEvalError::AudioRuntimeError(e).into()),
      crate::audio::AudioSource::C(c_source) => {
        crate::audio::start_audio_thread_c(entry_name, &c_source)
          .map_err(|e| UserspaceEvalError::AudioRuntimeError(e).into())
      }
    }
  }
  #[cfg(not(feature = "window"))]
  fn start_audio(&mut self, _entry_name: &str) -> Result<(), EvalError> {
    Err(WindowFeatureNotEnabled.into())
  }
  #[cfg(feature = "window")]
  fn start_audio_input(
    &mut self,
    device: Option<&str>,
    settings: AudioStreamSettings,
  ) -> Result<(), EvalError> {
    crate::audio::start_audio_input(device, settings)
      .map_err(|e| UserspaceEvalError::AudioRuntimeError(e).into())
  }
  #[cfg(feature = "window")]
  fn listenable_sources(&self) -> Vec<String> {
    crate::audio::listenable_sources()
  }
  #[cfg(feature = "window")]
  fn send_midi(&mut self, bytes: &[u8]) {
    crate::midi::send_midi_bytes(bytes);
  }
  #[cfg(feature = "window")]
  fn reset_audio_time(&mut self) {
    crate::audio::reset_audio_time();
  }
  #[cfg(feature = "window")]
  fn output_sample_rate(&self, settings: AudioStreamSettings) -> f32 {
    crate::audio::output_sample_rate(settings).unwrap_or(self.sample_rate())
  }
  #[cfg(feature = "window")]
  fn input_sample_rate(&self) -> f32 {
    crate::audio::input_sample_rate()
  }
  #[cfg(feature = "window")]
  fn midi_output_ports(&self) -> Vec<String> {
    crate::midi::output_port_names()
  }
  #[cfg(feature = "window")]
  fn select_midi_output(&mut self, name: &str) -> Result<(), EvalError> {
    crate::midi::select_output(name)
      .map_err(|e| UserspaceEvalError::MidiOutputError(e).into())
  }
}

/// Test/debug IO manager. Records all IO events in a single ordered log and
/// simulates the window loop by running the frame callback `frame_count` times.
pub struct StringIO {
  pub events: Vec<IOEvent>,
  pub frame_count: usize,
  /// Tracks which frame is currently being evaluated (0-indexed). Used to
  /// return deterministic values from `window_time` and `window_delta_time`.
  pub frame_index: usize,
  /// When set, `midi_state` reports this instead of the trait-default
  /// silence, so tests can pin the MIDI query builtins deterministically.
  pub spoofed_midi: Option<MidiState>,
  /// How many times `system-entropy` has been called, which is what it
  /// returns (0, 1, 2, …), keeping goldens deterministic.
  pub entropy_calls: u32,
  /// The program's arguments (`IOManager::arguments`).
  pub arguments: Vec<String>,
}

impl Default for StringIO {
  fn default() -> Self {
    Self {
      events: vec![],
      frame_count: 10,
      frame_index: 0,
      spoofed_midi: None,
      entropy_calls: 0,
      arguments: vec![],
    }
  }
}

impl StringIO {
  pub fn new() -> Self {
    Self::default()
  }
}

/// The time under `StringIO` and `CaptureIO`: 2026-01-01 00:00:00.123456789
/// UTC.
pub const TEST_UNIX_INSTANT: UnixInstant = UnixInstant {
  seconds: 1_767_225_600,
  nanoseconds: 123_456_789,
};

impl IOManager for StringIO {
  fn arguments(&self) -> Vec<String> {
    self.arguments.clone()
  }

  fn println(&mut self, s: &str) {
    self.events.push(IOEvent::Print(s.to_string()));
  }

  fn system_entropy(&mut self) -> Result<u32, EvalError> {
    self.entropy_calls += 1;
    Ok(self.entropy_calls - 1)
  }

  fn unix_time(&mut self) -> Option<UnixInstant> {
    Some(TEST_UNIX_INSTANT)
  }

  fn send_midi(&mut self, bytes: &[u8]) {
    self.events.push(IOEvent::MidiOut(bytes.to_vec()));
  }

  /// Matches the thread-sync test harness's rate, so `t` values and
  /// rate-derived math stay exactly representable in goldens.
  fn sample_rate(&self) -> f32 {
    8.
  }

  fn midi_state(&self) -> MidiState {
    self.spoofed_midi.clone().unwrap_or_default()
  }

  fn record_draw(
    &mut self,
    _vert: u16,
    _frag: u16,
    vert_name: &str,
    frag_name: &str,
    geometry: DrawGeometry,
    _pre_upload: Vec<((u8, u8), BufferUpload)>,
    _settings: RenderSettings,
    _render_target: Option<(u8, u8)>,
  ) -> Result<(), EvalError> {
    self.events.push(IOEvent::DispatchShaders {
      vert: vert_name.to_string(),
      frag: frag_name.to_string(),
      count: geometry.count,
      instance_count: geometry.instance_count,
      indexed: geometry.indices.is_some(),
    });
    Ok(())
  }

  fn record_compute(
    &mut self,
    _entry: u16,
    entry_name: &str,
    workgroup_count: (u32, u32, u32),
    _pre_upload: Vec<((u8, u8), BufferUpload)>,
  ) -> Result<(), EvalError> {
    self.events.push(IOEvent::DispatchComputeShader {
      entry: entry_name.to_string(),
      workgroup_count,
    });
    Ok(())
  }

  fn take_frame_draw_calls(&mut self) -> Vec<WindowEvent> {
    vec![] // Events already logged directly; no rendering needed for StringIO
  }

  fn record_close_window(&mut self) {
    self.events.push(IOEvent::CloseWindow);
  }

  fn sync_gpu_to_cpu(
    &mut self,
    _group: u8,
    _binding: u8,
    _size: u64,
  ) -> Option<Vec<u8>> {
    None
  }

  fn window_size(&self) -> (u32, u32) {
    (800, 600)
  }

  fn window_time(&self) -> f32 {
    self.frame_index as f32 / 60.0
  }

  fn window_delta_time(&self) -> f32 {
    if self.frame_index == 0 {
      0.0
    } else {
      1.0 / 60.0
    }
  }

  fn window_frame_index(&self) -> u32 {
    self.frame_index as u32
  }

  fn run_spawn_window_driver<D: FrameDriver<IO = Self>>(
    driver: &mut D,
  ) -> Result<bool, EvalError> {
    driver.io_mut().events.push(IOEvent::SpawnWindow);
    let frame_count = driver.io_mut().frame_count;
    for i in 0..frame_count {
      driver.io_mut().frame_index = i;
      match driver.run_frame() {
        Ok(_) => {}
        Err(EvalException::CloseWindow) => break,
        Err(e) => return Err(e.into()),
      }
    }
    Ok(false)
  }

  #[cfg(feature = "window")]
  fn start_audio(
    &mut self,
    entry_name: &str,
    _source: Option<crate::audio::AudioSource>,
    settings: AudioStreamSettings,
  ) -> Result<(), EvalError> {
    self.events.push(IOEvent::StartAudio {
      entry: entry_name.to_string(),
      batch_frames: settings.batch_frames,
      sample_rate: settings.sample_rate,
    });
    Ok(())
  }
  #[cfg(not(feature = "window"))]
  fn start_audio(&mut self, entry_name: &str) -> Result<(), EvalError> {
    self.events.push(IOEvent::StartAudio {
      entry: entry_name.to_string(),
      batch_frames: None,
      sample_rate: None,
    });
    Ok(())
  }
}

/// IO manager for buffer/GPU integration tests: does real GPU dispatches
/// (same as `StdoutIO`) but also captures all `print` calls into a
/// `Vec<String>`. All behavior is delegated to the inner `StdoutIO`.
pub struct CaptureIO {
  pub prints: Vec<String>,
  /// Ordered trace of implicit GPU↔CPU transfers interleaved with prints:
  /// `upload: <name>` (CPU→GPU, via `record_cpu_to_gpu_sync`),
  /// `readback: <name>` (GPU→CPU, via `record_gpu_to_cpu_sync`), and
  /// `print: <text>` lines. Sync-behavior tests golden-match this against a
  /// `.sync.txt` file to assert exactly when transfers happen.
  pub sync_trace: Vec<String>,
  pub inner: StdoutIO,
  /// Test hook: when set, the window-info accessors report these values
  /// instead of deferring to the real window state. Lives here rather than
  /// on `StdoutIO` so production accessors stay branch-free — CaptureIO is
  /// the test/capture wrapper.
  pub spoofed_window_info: Option<SpoofedWindowInfo>,
  /// When set, `midi_state` reports this instead of the trait-default
  /// silence (never the live listener — capture runs must stay
  /// deterministic on machines with connected MIDI devices).
  pub spoofed_midi: Option<MidiState>,
  /// Test hook: when set, the window is a texture of this size
  /// (`ScreenTarget::Texture`), and its RGBA8 pixels are recorded in
  /// `screens` after each frame, from the first one that draws to it.
  pub screen_size: Option<(u32, u32)>,
  pub screens: Vec<Vec<u8>>,
  /// How many times `system-entropy` has been called, which is what it
  /// returns (0, 1, 2, …), like `StringIO`'s.
  pub entropy_calls: u32,
  /// Test hook: when set, the window loop ends after this many frames as
  /// though a reload were requested (as `StdoutIO`'s reload flag does when
  /// `--watch` sees a change), at the same frame boundary.
  pub reload_after_frames: Option<usize>,
}

impl CaptureIO {
  pub fn new() -> Self {
    Self {
      prints: vec![],
      sync_trace: vec![],
      inner: StdoutIO::new(),
      spoofed_window_info: None,
      spoofed_midi: None,
      screen_size: None,
      screens: vec![],
      entropy_calls: 0,
      reload_after_frames: None,
    }
  }
}

impl IOManager for CaptureIO {
  fn arguments(&self) -> Vec<String> {
    self.inner.arguments()
  }

  fn println(&mut self, s: &str) {
    self.prints.push(s.to_string());
    self.sync_trace.push(format!("print: {s}"));
    self.inner.println(s);
  }

  fn system_entropy(&mut self) -> Result<u32, EvalError> {
    self.entropy_calls += 1;
    Ok(self.entropy_calls - 1)
  }

  fn unix_time(&mut self) -> Option<UnixInstant> {
    Some(TEST_UNIX_INSTANT)
  }

  fn midi_state(&self) -> MidiState {
    self.spoofed_midi.clone().unwrap_or_default()
  }

  fn record_gpu_to_cpu_sync(&mut self, name: &Arc<str>) {
    self.sync_trace.push(format!("readback: {name}"));
  }

  fn record_cpu_to_gpu_sync(&mut self, name: &Arc<str>) {
    self.sync_trace.push(format!("upload: {name}"));
  }

  fn record_gpu_copy(&mut self, name: &Arc<str>) {
    self.sync_trace.push(format!("gpu-copy: {name}"));
  }

  fn record_draw(
    &mut self,
    vert: u16,
    frag: u16,
    vert_name: &str,
    frag_name: &str,
    geometry: DrawGeometry,
    pre_upload: Vec<((u8, u8), BufferUpload)>,
    settings: RenderSettings,
    render_target: Option<(u8, u8)>,
  ) -> Result<(), EvalError> {
    self.inner.record_draw(
      vert,
      frag,
      vert_name,
      frag_name,
      geometry,
      pre_upload,
      settings,
      render_target,
    )
  }

  fn record_clear(
    &mut self,
    render_target: Option<(u8, u8)>,
    pre_upload: Vec<((u8, u8), BufferUpload)>,
    color: Option<[f32; 4]>,
    depth: Option<f32>,
  ) -> Result<(), EvalError> {
    self
      .inner
      .record_clear(render_target, pre_upload, color, depth)
  }

  fn record_compute(
    &mut self,
    entry: u16,
    entry_name: &str,
    workgroup_count: (u32, u32, u32),
    pre_upload: Vec<((u8, u8), BufferUpload)>,
  ) -> Result<(), EvalError> {
    self
      .inner
      .record_compute(entry, entry_name, workgroup_count, pre_upload)
  }

  fn record_texture_write(
    &mut self,
    texture: &TextureHandle,
    pixels: Vec<u8>,
  ) -> Result<(), Vec<u8>> {
    self.inner.record_texture_write(texture, pixels)
  }

  fn take_frame_draw_calls(&mut self) -> Vec<WindowEvent> {
    self.inner.take_frame_draw_calls()
  }

  fn record_close_window(&mut self) {
    self.inner.record_close_window()
  }

  fn sync_gpu_to_cpu(
    &mut self,
    group: u8,
    binding: u8,
    size: u64,
  ) -> Option<Vec<u8>> {
    self.inner.sync_gpu_to_cpu(group, binding, size)
  }

  fn read_texture(
    &mut self,
    texture: &TextureHandle,
  ) -> Option<(u32, u32, Vec<u8>)> {
    self.inner.read_texture(texture)
  }

  #[cfg(feature = "window")]
  fn get_gpu(
    &self,
  ) -> Option<std::sync::Arc<std::sync::RwLock<crate::window::GpuCore>>> {
    self.inner.get_gpu()
  }

  #[cfg(feature = "window")]
  fn set_gpu(
    &mut self,
    gpu: std::sync::Arc<std::sync::RwLock<crate::window::GpuCore>>,
  ) {
    self.inner.set_gpu(gpu)
  }

  #[cfg(feature = "window")]
  fn ensure_gpu_ready(
    &mut self,
    wgsl: &str,
    binding_infos: &[GpuBindingInfo],
    gpu_entries: &[GpuEntryInfo],
  ) {
    self
      .inner
      .ensure_gpu_ready(wgsl, binding_infos, gpu_entries);
    if let Some(size) = self.screen_size
      && let Some(gpu) = self.inner.get_gpu()
    {
      gpu.write().unwrap().render_screen_to_texture(size);
    }
  }

  #[cfg(feature = "window")]
  fn get_buffer_byte_size(&self, group: u8, binding: u8) -> Option<u64> {
    self.inner.get_buffer_byte_size(group, binding)
  }

  fn window_size(&self) -> (u32, u32) {
    if let Some(spoof) = &self.spoofed_window_info {
      return spoof.size;
    }
    self.inner.window_size()
  }

  fn window_time(&self) -> f32 {
    if let Some(spoof) = &self.spoofed_window_info {
      return spoof.time;
    }
    self.inner.window_time()
  }

  fn window_delta_time(&self) -> f32 {
    if let Some(spoof) = &self.spoofed_window_info {
      return spoof.delta_time;
    }
    self.inner.window_delta_time()
  }

  fn window_frame_index(&self) -> u32 {
    if let Some(spoof) = &self.spoofed_window_info {
      return spoof.frame_index;
    }
    self.inner.window_frame_index()
  }

  fn key_down(&self, key: &str) -> bool {
    if let Some(spoof) = &self.spoofed_window_info {
      return spoof.keys_down.iter().any(|k| k == key);
    }
    self.inner.key_down(key)
  }

  fn key_just_down(&self, key: &str) -> bool {
    if let Some(spoof) = &self.spoofed_window_info {
      return spoof.keys_just_down.iter().any(|k| k == key);
    }
    self.inner.key_just_down(key)
  }

  fn mouse_coords(&self) -> (u32, u32) {
    if let Some(spoof) = &self.spoofed_window_info {
      return spoof.mouse_coords;
    }
    self.inner.mouse_coords()
  }

  fn mouse_present(&self) -> bool {
    if let Some(spoof) = &self.spoofed_window_info {
      return spoof.mouse_present;
    }
    self.inner.mouse_present()
  }

  fn mouse_down(&self) -> bool {
    if let Some(spoof) = &self.spoofed_window_info {
      return spoof.mouse_down;
    }
    self.inner.mouse_down()
  }

  fn mouse_just_down(&self) -> bool {
    if let Some(spoof) = &self.spoofed_window_info {
      return spoof.mouse_just_down;
    }
    self.inner.mouse_just_down()
  }

  fn mouse_right_down(&self) -> bool {
    if let Some(spoof) = &self.spoofed_window_info {
      return spoof.mouse_right_down;
    }
    self.inner.mouse_right_down()
  }

  fn mouse_right_just_down(&self) -> bool {
    if let Some(spoof) = &self.spoofed_window_info {
      return spoof.mouse_right_just_down;
    }
    self.inner.mouse_right_just_down()
  }

  fn mouse_delta(&self) -> (f32, f32) {
    if let Some(spoof) = &self.spoofed_window_info {
      return spoof.mouse_delta;
    }
    self.inner.mouse_delta()
  }

  fn mouse_scroll_delta(&self) -> (f32, f32) {
    if let Some(spoof) = &self.spoofed_window_info {
      return spoof.mouse_scroll_delta;
    }
    self.inner.mouse_scroll_delta()
  }

  fn mouse_captured(&self) -> bool {
    if let Some(spoof) = &self.spoofed_window_info {
      return spoof.mouse_captured;
    }
    self.inner.mouse_captured()
  }

  fn set_mouse_capture(&mut self, captured: bool) {
    // Spoofed runs pin `mouse_captured`, so they record the request (for
    // tests to assert on) instead of touching the real window.
    if self.spoofed_window_info.is_some() {
      self.sync_trace.push(format!("mouse-capture: {captured}"));
      return;
    }
    self.inner.set_mouse_capture(captured)
  }

  fn flush_queued_compute(&mut self) {
    self.inner.flush_queued_compute();
  }

  fn run_spawn_window_driver<D: FrameDriver<IO = Self>>(
    driver: &mut D,
  ) -> Result<bool, EvalError> {
    let mut frames = 0;
    loop {
      if driver.io_mut().reload_after_frames == Some(frames) {
        return Ok(true);
      }
      frames += 1;
      match driver.run_frame() {
        Ok(_) => {}
        Err(EvalException::CloseWindow) => break,
        Err(e) => return Err(e.into()),
      }
      // Execute the frame's remaining queued events and end it through the
      // same frame path the real winit loop uses (`GpuCore::render_frame`),
      // so that tests exercise production behavior. Without a captured
      // screen, screen draws run into a stand-in.
      #[cfg(feature = "window")]
      {
        let events = driver.io_mut().take_frame_draw_calls();
        if let Some(gpu) = driver.io_mut().get_gpu() {
          let mut gpu = gpu.write().unwrap();
          gpu.render_frame(&events);
          // The screen texture exists from the first frame that draws to
          // the screen; frames before it have shown nothing.
          if driver.io_mut().screen_size.is_some()
            && let Some((_, _, pixels)) = gpu.read_screen()
          {
            driver.io_mut().screens.push(pixels);
          }
        }
      }
      #[cfg(not(feature = "window"))]
      {
        driver.io_mut().flush_queued_compute();
        let _ = driver.io_mut().take_frame_draw_calls();
      }
    }
    Ok(false)
  }

  /// Never opens an output stream: capture runs are tests and tooling, which
  /// must stay silent. Audio behavior is tested by driving `VmAudioDriver`
  /// directly (see the thread-sync suite).
  #[cfg(feature = "window")]
  fn start_audio(
    &mut self,
    _entry_name: &str,
    _source: Option<crate::audio::AudioSource>,
    _settings: AudioStreamSettings,
  ) -> Result<(), EvalError> {
    Ok(())
  }
  #[cfg(not(feature = "window"))]
  fn start_audio(&mut self, _entry_name: &str) -> Result<(), EvalError> {
    Ok(())
  }
}

/// A GPU→CPU readback a CPU read is waiting on: the binding to copy back,
/// and how to decode it.
#[derive(Debug, Clone)]
pub struct PendingReadback {
  pub group: u8,
  pub binding: u8,
  /// Bytes to copy back.
  pub size: u64,
  name: Arc<str>,
  ty: Type,
}

// Public for easl's own integration tests, not a stable API.
#[doc(hidden)]
pub struct EvaluationEnvironment<IO: IOManager> {
  bindings: HashMap<Arc<str>, Vec<(Value, Type)>>,
  structs: HashMap<Arc<str>, AbstractStruct>,
  wgsl: String,
  pub io: IO,
  /// GPU-bound top-level vars (uniform + storage), in declaration order.
  binding_vars: Vec<(GroupAndBinding, Arc<str>, Type, VariableAddressSpace)>,
  /// Which shader stages reference each GPU-bound var, derived from entry
  /// point effects at construction.
  binding_stages: HashMap<Arc<str>, BindingStages>,
  /// Dense GPU entry table (see `GpuEntryInfo`); ids index this vec.
  gpu_entries: Vec<GpuEntryInfo>,
  /// Source-level entry name -> dense id into `gpu_entries`.
  gpu_entry_ids: HashMap<Arc<str>, u16>,
  /// The read-only view bindings (see `DerivedGpuInterface::read_view_infos`).
  read_view_infos: Vec<GpuBindingInfo>,
  /// Implicit uniform vars for window-info queries, refreshed from the IO
  /// manager at the start of each frame. The type is carried here (rather
  /// than looked up in `binding_vars`) because a query used only by CPU
  /// code is not GPU-used and so has no binding — its env value still
  /// needs the per-frame refresh.
  window_info_bindings: Vec<(WindowInfoBindingSource, Arc<str>, Type)>,
  /// Generation of the MIDI snapshot the tree-walker's `easl_midi_*`
  /// binding values were last refreshed from — refreshes are skipped
  /// while it hasn't moved.
  last_midi_generation: Option<u64>,
  /// The VM runtime's own generation cache: its authoritative copies
  /// live in VM slots/regions, not the env bindings, so it must track
  /// freshness separately (env construction refreshes the bindings
  /// unconditionally, which would otherwise mark the VM copies fresh
  /// before they were ever written).
  last_vm_midi_generation: Option<u64>,
  /// Sync state for each GPU-bound variable, keyed by name.
  buffer_states: HashMap<Arc<str>, SharedBufferState>,
  /// Bindings that get another binding's value by a copy on the GPU, with
  /// it (see `HostOp::CopyBindingOnGpu`).
  gpu_copies: HashMap<Arc<str>, Arc<str>>,
  /// Render target for subsequent `dispatch-render-shaders` calls. None means
  /// render to the screen. Set by `set-render-target`, reset by
  /// `reset-render-target`.
  current_render_target: Option<GroupAndBinding>,
  /// The render settings subsequent draws record (`set-blend-mode`, …).
  /// They persist, across frames too, until changed.
  render_settings: RenderSettings,
  /// How the program asks for its audio streams to be opened, passed to the
  /// IO manager when they start.
  audio_settings: AudioStreamSettings,
  /// Whether `start-audio` or `start-listening` has run, after which the
  /// audio settings can't change.
  audio_streams_started: bool,
  /// Host-side video decoders, keyed by the `_source` index in a `Video`
  /// value (see `video::VideoRegistry`). Main-thread only — a decoder can't
  /// cross to the audio thread, and `Video` is CPU-exclusive.
  video: VideoRegistry,
  /// Pre-compiled audio source for `start-audio`. Required for the
  /// `start-audio` builtin to actually start a stream; `None` means the run
  /// was started without audio support. Consumed (via `take`) on first
  /// `start-audio` invocation; later calls pass `None` and the IO manager
  /// decides what to do (noop if a stream is already running, error if not).
  #[cfg(feature = "window")]
  audio_source: Option<crate::audio::AudioSource>,
  /// Scope-struct names of audio closures whose lifted capture globals
  /// have already been seeded, so each closure's state is handed off
  /// exactly once (the tree-walker sibling of the VM's per-call-site
  /// one-shot seed guard).
  #[cfg(feature = "window")]
  /// Lifted-capture records by entry fn name, copied from the validated
  /// `Program` — the seed walkers read global names from these instead of
  /// reconstructing them (see `LiftedCaptures`).
  #[cfg(feature = "window")]
  lifted_audio_captures: HashMap<Arc<str>, Arc<LiftedCaptures>>,
  lifted_gpu_captures: HashMap<Arc<str>, Arc<LiftedCaptures>>,
  /// Thread-shared globals (see `Program::thread_shared_globals`) with
  /// their audience masks, sorted by name; index-aligned with
  /// `shared_table` slots and every compiled artifact's
  /// `Code::shared_vars`.
  shared_globals: Vec<(Arc<str>, Type, u32)>,
  /// The cross-thread coordination table for this run. Handed to the audio
  /// thread at `start-audio`.
  pub(crate) shared_table: Arc<crate::thread_sync::ThreadSharedTable>,
  /// Per-shared-variable "written since my last publish" flags for the
  /// tree-walker's replica (the env `Value`s). The VM runtime's replica
  /// tracks its own flags on the `BytecodeProgram`.
  shared_dirty: Vec<bool>,
  /// Per-shared-variable version last adopted, for the tree-walker replica.
  shared_adopted: Vec<u64>,
  /// Name → shared index, for the write-marking hook.
  shared_indices: HashMap<Arc<str>, usize>,
  /// The shared words of each shared global holding atomics (`None` for
  /// the rest): such a var isn't replicated, every read loads it and every
  /// write stores the words it changed.
  shared_atomics: Vec<Option<SharedAtomic>>,
  /// The documents the program was built from, which runtime errors are
  /// described against.
  documents: Arc<EaslMultiDocument>,
}

/// What an `EvaluationEnvironment` for running a program on the bytecode
/// VM is built from, derived from the validated program: its WGSL and GPU
/// interface, the implicit bindings the runtime refreshes, the lifted
/// closure captures, the thread-shared globals, and the variables that
/// start without initializers. It serializes as part of a precompiled
/// program (see `crate::precompiled`), without the documents, so errors
/// from a precompiled program have no source locations.
#[derive(Serialize, Deserialize)]
pub struct EnvironmentSpec {
  wgsl: String,
  gpu_interface: DerivedGpuInterface,
  window_info_bindings: Vec<(WindowInfoBindingSource, Arc<str>, Type)>,
  lifted_audio_captures: HashMap<Arc<str>, Arc<LiftedCaptures>>,
  lifted_gpu_captures: HashMap<Arc<str>, Arc<LiftedCaptures>>,
  shared_globals: Vec<(Arc<str>, Type, u32)>,
  /// Each top-level variable without an initializer, with whether it's in
  /// the handle space (a texture or sampler).
  unassigned_vars: Vec<(Arc<str>, Type, bool)>,
  #[serde(skip, default = "no_documents")]
  documents: Arc<EaslMultiDocument>,
}

fn no_documents() -> Arc<EaslMultiDocument> {
  Arc::new(EaslMultiDocument::empty())
}

impl EnvironmentSpec {
  pub fn of(program: Program) -> Result<Self, EvalError> {
    let mut spec = Self::without_wgsl(&program);
    spec.wgsl = program.compile_to_target(CompilerTarget::WGSL)?;
    Ok(spec)
  }
  /// The spec with its WGSL left empty, for an environment that compiles
  /// it after it's done with the program.
  fn without_wgsl(program: &Program) -> Self {
    let var_type = |name: &Arc<str>| {
      program
        .top_level_vars
        .iter()
        .find(|v| &v.name == name)
        .map(|v| v.var_type.clone())
    };
    Self {
      wgsl: String::new(),
      gpu_interface: derive_gpu_interface(program),
      window_info_bindings: program
        .window_info_bindings
        .iter()
        .map(|(source, name)| {
          let ty = var_type(name)
            .expect("window-info binding without a top-level var");
          (source.clone(), name.clone(), ty)
        })
        .collect(),
      lifted_audio_captures: program.lifted_audio_captures.clone(),
      lifted_gpu_captures: program.lifted_gpu_captures.clone(),
      shared_globals: program
        .thread_shared_globals()
        .into_iter()
        .map(|(name, audience)| {
          let ty = var_type(&name)
            .expect("thread-shared global missing from top-level vars");
          (name, ty, audience)
        })
        .collect(),
      unassigned_vars: program
        .top_level_vars
        .iter()
        .filter(|var| var.value.is_none())
        .map(|var| (var.name.clone(), var.var_type.clone(), var.is_handle()))
        .collect(),
      documents: program.documents.clone(),
    }
  }
}

impl<IO: IOManager> EvaluationEnvironment<IO> {
  /// `(set-audio-batch-size frames)`: an error once the audio streams have
  /// started, since they keep the batch size they were opened at.
  fn set_audio_batch_size(&mut self, frames: u32) -> Result<(), EvalError> {
    if self.audio_streams_started {
      return Err(
        UserspaceEvalError::AudioSettingAfterStart("set-audio-batch-size")
          .into(),
      );
    }
    self.audio_settings.batch_frames = Some(frames);
    Ok(())
  }
  /// `(set-sample-rate rate)`: an error once the audio streams have
  /// started, like `set_audio_batch_size`, or for 0 Hz. The runtime then
  /// writes main's copy of `easl_sample_rate`, which `(sample-rate)` reads.
  fn set_sample_rate(&mut self, rate: u32) -> Result<(), EvalError> {
    if self.audio_streams_started {
      return Err(
        UserspaceEvalError::AudioSettingAfterStart("set-sample-rate").into(),
      );
    }
    if rate == 0 {
      return Err(UserspaceEvalError::ZeroSampleRate.into());
    }
    self.audio_settings.sample_rate = Some(rate);
    Ok(())
  }
  /// The settings for an audio stream starting now (`start-audio`,
  /// `start-listening`), which fixes them for the rest of the run.
  fn start_audio_stream(&mut self) -> AudioStreamSettings {
    self.audio_streams_started = true;
    self.audio_settings
  }
  pub(crate) fn from_program(
    program: Program,
    io: IO,
  ) -> Result<Self, EvalError> {
    #[cfg(feature = "window")]
    return Self::from_program_with_audio_source(program, io, None);
    #[cfg(not(feature = "window"))]
    return Self::build_inner(program, io, None);
  }
  #[cfg(feature = "window")]
  pub(crate) fn from_program_with_audio_source(
    program: Program,
    io: IO,
    audio_source: Option<crate::audio::AudioSource>,
  ) -> Result<Self, EvalError> {
    Self::build_inner(program, io, audio_source, None)
  }
  fn build_inner(
    program: Program,
    io: IO,
    #[cfg(feature = "window")] audio_source: Option<crate::audio::AudioSource>,
    external_vars: Option<Arc<ExternalVars>>,
  ) -> Result<Self, EvalError> {
    let spec = EnvironmentSpec::without_wgsl(&program);
    let mut env = Self::from_spec(
      spec,
      io,
      #[cfg(feature = "window")]
      audio_source,
      external_vars,
    );
    env.structs = program
      .typedefs
      .structs
      .iter()
      .map(|s| (s.name.0.clone(), (&*s).clone()))
      .collect();
    // Enum unit-variant names are bound before global initializers are
    // evaluated, since an initializer may reference one (a function-union
    // member constant, say).
    {
      let mut unit_variant_names: HashSet<Arc<str>> = HashSet::new();
      for e in program.typedefs.enums.iter() {
        for (i, v) in e.variants.iter().enumerate() {
          if e.is_unit_variant(i) {
            unit_variant_names.insert(v.name.clone());
            env.bind(
              v.name.clone(),
              Value::Enum(v.name.clone(), Value::Unit.into()),
              Type::Unit, // enum unit constructors are never ZeroedArray
            );
          }
        }
      }
      // Generic enums' unit variants are referenced by monomorphized constant
      // names (e.g. `None_Option_f32`) — bind each such alias to the same
      // base-named value, so both value uses and match-pattern comparisons
      // (which evaluate the pattern name) resolve. The value keeps the base
      // variant name, matching how data-variant patterns compare via their
      // `EnumConstructor` ancestors' base names.
      for (monomorphized, base) in
        program.names.read().unwrap().monomorphized_to_base_names()
      {
        if unit_variant_names.contains(&base) {
          env.bind(
            monomorphized,
            Value::Enum(base, Value::Unit.into()),
            Type::Unit,
          );
        }
      }
    }
    for var in program.top_level_vars.iter() {
      let value = match &var.value {
        Some(exp) => eval(exp.clone(), &mut env)
          .map_err(|e| EvalError::from(e).described(&env.documents))?,
        None => env.unassigned_value(&var.var_type, var.is_handle()),
      };
      env.bind_top_level_var(var.name.clone(), value, var.var_type.clone());
    }
    env.refresh_frame_inputs();
    env.wgsl = program.compile_to_target(CompilerTarget::WGSL)?;
    Ok(env)
  }

  /// The environment a precompiled program runs in (see
  /// `crate::precompiled`): everything the bytecode VM's host side needs,
  /// without the program. Only the variables without initializers are
  /// bound, to their starting values: the VM computes the rest itself.
  pub fn from_precompiled(
    mut spec: EnvironmentSpec,
    io: IO,
    #[cfg(feature = "window")] audio_source: Option<crate::audio::AudioSource>,
    external_vars: Option<Arc<ExternalVars>>,
  ) -> Self {
    let unassigned_vars = std::mem::take(&mut spec.unassigned_vars);
    let mut env = Self::from_spec(
      spec,
      io,
      #[cfg(feature = "window")]
      audio_source,
      external_vars,
    );
    for (name, var_type, is_handle) in unassigned_vars {
      let value = env.unassigned_value(&var_type, is_handle);
      env.bind_top_level_var(name, value, var_type);
    }
    env.refresh_frame_inputs();
    env
  }

  /// An environment with no bindings yet, from `spec`.
  fn from_spec(
    spec: EnvironmentSpec,
    io: IO,
    #[cfg(feature = "window")] audio_source: Option<crate::audio::AudioSource>,
    external_vars: Option<Arc<ExternalVars>>,
  ) -> Self {
    let EnvironmentSpec {
      wgsl,
      gpu_interface:
        DerivedGpuInterface {
          binding_vars,
          binding_stages,
          gpu_entries,
          gpu_entry_ids,
          read_view_infos,
        },
      window_info_bindings,
      #[cfg(feature = "window")]
      lifted_audio_captures,
      lifted_gpu_captures,
      shared_globals,
      documents,
      ..
    } = spec;
    let shared_indices: HashMap<Arc<str>, usize> = shared_globals
      .iter()
      .enumerate()
      .map(|(index, (name, _, _))| (name.clone(), index))
      .collect();
    let shared_table = external_vars
      .as_ref()
      .map(|handle| handle.table_for_env(shared_globals.len()))
      .unwrap_or_else(|| {
        Arc::new(crate::thread_sync::ThreadSharedTable::new(
          shared_globals.len(),
        ))
      });
    let buffer_states = binding_vars
      .iter()
      .map(|(_, name, _, _)| (name.clone(), SharedBufferState::GPUOutOfDate))
      .collect();
    let mut io = io;
    let shared_atomics = shared_globals
      .iter()
      .enumerate()
      .map(|(index, (_, ty, _))| {
        ty.involves_atomic().then(|| {
          let words = vm_words_of(ty);
          SharedAtomic {
            words: shared_table.slots[index]
              .atomic_words(words, || io.shared_atomic_words(index, words)),
            shadow: vec![0; words],
          }
        })
      })
      .collect();
    Self {
      wgsl,
      bindings: HashMap::new(),
      structs: HashMap::new(),
      io,
      binding_vars,
      binding_stages,
      gpu_entries,
      gpu_entry_ids,
      read_view_infos,
      last_midi_generation: None,
      last_vm_midi_generation: None,
      window_info_bindings,
      buffer_states,
      gpu_copies: HashMap::new(),
      current_render_target: None,
      render_settings: RenderSettings::default(),
      audio_settings: AudioStreamSettings::default(),
      audio_streams_started: false,
      video: VideoRegistry::new(),
      #[cfg(feature = "window")]
      audio_source,
      #[cfg(feature = "window")]
      lifted_audio_captures,
      lifted_gpu_captures,
      shared_dirty: vec![false; shared_globals.len()],
      shared_adopted: vec![0; shared_globals.len()],
      shared_atomics,
      shared_globals,
      shared_table,
      shared_indices,
      documents,
    }
  }

  /// What a top-level variable without an initializer starts holding: a
  /// texture its own blank 1×1 texture, a sampler the default settings,
  /// anything else zero.
  fn unassigned_value(&self, var_type: &Type, is_handle: bool) -> Value {
    if var_type.is_sampler() {
      Value::Sampler(SamplerSettings::default())
    } else if is_handle {
      Value::Texture(TextureValue::new(1, 1, TextureInit::Blank))
    } else {
      // Unsized arrays and other unzeroable types fall back to
      // Uninitialized; the user must assign before use.
      Value::zeroed(var_type.clone(), self).unwrap_or(Value::Uninitialized)
    }
  }

  /// Binds a top-level variable to its starting value.
  fn bind_top_level_var(&mut self, name: Arc<str>, value: Value, ty: Type) {
    // Main's copy of the implicit `easl_sample_rate` var (see
    // `Program::extract_audio_info`), which shaders read too: the output
    // device's rate, knowable before any stream exists, so main-thread
    // `(sample-rate)` calls, like closure constructors sizing delay buffers
    // during `start-audio` argument evaluation, read a real value until the
    // program sets its own (`set-sample-rate`). The audio thread's own copy
    // is written by the driver instead.
    let value = if &*name == "easl_sample_rate" {
      Value::Prim(Primitive::F32(self.io.sample_rate()))
    } else {
      value
    };
    self.bind(name, value, ty);
  }

  /// Initial window-info and MIDI values: dispatches and code that run
  /// outside a frame loop see the IO manager's defaults and the live MIDI
  /// state rather than zeros.
  fn refresh_frame_inputs(&mut self) {
    self.refresh_window_info_bindings();
    self.refresh_midi_state();
  }
  pub fn wgsl(&self) -> &str {
    &self.wgsl
  }
  /// The dense GPU entry table (see `GpuEntryInfo`).
  pub fn gpu_entries(&self) -> &[GpuEntryInfo] {
    &self.gpu_entries
  }
  /// Refreshes the implicit window-info uniform bindings from the IO
  /// manager and marks them CPU-written, so the next GPU dispatch uploads
  /// the fresh values. Called at the start of every frame (and once at
  /// environment setup, so dispatches outside a frame loop see the IO
  /// manager's defaults rather than zeros).
  /// Refreshes the main thread's copies of the implicit `easl_midi_*`
  /// vars (see `Program::extract_audio_info`) from the IO manager's
  /// MIDI snapshot, marking them CPU-written so the dirty-upload
  /// machinery ships them to the GPU when shaders read them. Called at
  /// env construction and once per frame; a no-op for programs that
  /// never query MIDI (the vars only exist when used) and, via the
  /// snapshot's generation counter, on frames where no MIDI events have
  /// arrived — so idle MIDI state uploads exactly once. The audio
  /// thread's copies are refreshed per batch by `VmAudioDriver`
  /// instead, and the sharing analysis excludes the vars, so the
  /// publish/adopt machinery never overwrites either side's refresh.
  pub(crate) fn refresh_midi_state(&mut self) {
    if !self.bindings.contains_key("easl_midi_cc")
      && !self.bindings.contains_key("easl_midi_aftertouch")
      && !self.bindings.contains_key("easl_midi_pitch_bend")
      && !self.bindings.contains_key("easl_midi_down_notes")
      && !self.bindings.contains_key("easl_midi_notes")
    {
      return;
    }
    let midi = self.io.midi_state();
    if self.last_midi_generation == Some(midi.generation) {
      return;
    }
    self.last_midi_generation = Some(midi.generation);
    let mut written: Vec<Arc<str>> = vec![];
    let mut write = |name: &str, value: Value| {
      if let Some(binding) =
        self.bindings.get_mut(name).and_then(|v| v.last_mut())
      {
        binding.0 = value;
        written.push(name.into());
      }
    };
    write(
      "easl_midi_cc",
      Value::Array(
        midi
          .cc
          .iter()
          .map(|v| Value::Prim(Primitive::F32(*v)))
          .collect(),
      ),
    );
    write(
      "easl_midi_aftertouch",
      Value::Prim(Primitive::F32(midi.channel_aftertouch)),
    );
    write(
      "easl_midi_pitch_bend",
      Value::Prim(Primitive::F32(midi.pitch_bend)),
    );
    write(
      "easl_midi_down_notes",
      Value::Array(
        midi
          .down_notes
          .iter()
          .map(|n| {
            Value::Struct(
              [
                ("note".into(), Value::Prim(Primitive::U32(n.note))),
                ("velocity".into(), Value::Prim(Primitive::F32(n.velocity))),
                (
                  "aftertouch".into(),
                  Value::Prim(Primitive::F32(n.aftertouch)),
                ),
              ]
              .into_iter()
              .collect(),
            )
          })
          .collect(),
      ),
    );
    write("easl_midi_notes", midi.note_table_value());
    self.mark_cpu_written(&written);
  }
  pub(crate) fn refresh_window_info_bindings(&mut self) {
    if self.window_info_bindings.is_empty() {
      return;
    }
    let infos = self.window_info_bindings.clone();
    for (source, name, ty) in infos {
      let words = window_info_words(&source, &self.io);
      let value = Value::from_vm_words(&ty, &words);
      if let Some(binding) =
        self.bindings.get_mut(&name).and_then(|v| v.last_mut())
      {
        binding.0 = value;
      }
      self.mark_cpu_written(&[name]);
    }
  }
  /// Resolves a source-level GPU entry point name to its dense entry id.
  fn gpu_entry_id(&self, name: &str) -> u16 {
    *self.gpu_entry_ids.get(name).unwrap_or_else(|| {
      panic!(
        "easl internal error: dispatched entry point \"{name}\" is missing \
         from the GPU entry table"
      )
    })
  }

  /// Returns a `GpuBindingInfo` for each GPU-bound variable, then for each
  /// read-only view of one. `byte_size` is 0 for dynamically-sized (unsized
  /// array) bindings.
  pub fn binding_infos(&self) -> Vec<GpuBindingInfo> {
    let mut infos =
      gpu_binding_infos_from(&self.binding_vars, &self.binding_stages);
    infos.extend(self.read_view_infos.iter().cloned());
    infos
  }

  fn is_binding_var(&self, name: &Arc<str>) -> bool {
    self.binding_vars.iter().any(|(_, n, _, _)| n == name)
  }

  /// Whether GPU-bound var `name`'s CPU and GPU copies agree, or which is
  /// newer.
  pub(crate) fn buffer_state(
    &self,
    name: &Arc<str>,
  ) -> Option<SharedBufferState> {
    self.buffer_states.get(name).copied()
  }

  /// Sets GPU-bound var `name`'s sync state, for a reload handing over its
  /// GPU copy (`crate::preserve`).
  pub(crate) fn set_buffer_state(
    &mut self,
    name: Arc<str>,
    state: SharedBufferState,
  ) {
    self.buffer_states.insert(name, state);
  }

  /// If a dispatched shader entry is a closure with a captured scope, write
  /// the scope struct into the implicit storage binding created by
  /// `Program::extract_dispatched_closure_scopes` (named
  /// `<scope-struct-name>_data`) and mark it CPU-written, so the dirty-upload
  /// machinery ships the captured values to the GPU with the dispatch.
  fn upload_dispatched_closure_scope(
    &mut self,
    dispatched_value: &Value,
    dispatched_f: &FunctionSignature,
  ) {
    let Value::Fun(Function::Scoped { scope, .. }) = dispatched_value else {
      return;
    };
    let Some(ancestor) = &dispatched_f.abstract_ancestor else {
      return;
    };
    let Some(scope_struct) = ancestor.read().unwrap().captured_scope.clone()
    else {
      return;
    };
    // Each captured var has its own binding, and captured closures
    // recurse into their own scope's bindings (see
    // `extract_dispatched_closure_scopes`).
    let entry_name = ancestor.read().unwrap().name.clone();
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
    let mut written: Vec<Arc<str>> = vec![];
    let scope_value = (**scope).clone();
    self.write_scope_capture_bindings(
      &scope_struct,
      &scope_value,
      &captures,
      &mut written,
    );
    self.mark_cpu_written(&written);
  }
  /// Writes a `start-audio`d closure's captured scope values into the
  /// lifted globals (see `extract_audio_closure_scopes`). The audio-scope
  /// sibling of `write_scope_capture_bindings`.
  #[cfg(feature = "window")]
  fn seed_audio_scope_globals(
    &mut self,
    scope_struct: &AbstractStruct,
    scope_value: &Value,
    captures: &LiftedCaptures,
  ) {
    let mut written: Vec<Arc<str>> = vec![];
    self.write_lifted_captures(
      scope_struct,
      scope_value,
      captures,
      false,
      &mut written,
    );
    self.mark_cpu_written(&written);
  }
  fn write_scope_capture_bindings(
    &mut self,
    scope_struct: &AbstractStruct,
    scope_value: &Value,
    captures: &LiftedCaptures,
    written: &mut Vec<Arc<str>>,
  ) {
    self.write_lifted_captures(
      scope_struct,
      scope_value,
      captures,
      true,
      written,
    );
  }
  /// Writes each captured value of a lifted closure's scope into its
  /// globals (see `LiftedCapture`), pushing each global written into
  /// `written`. With `only_bindings`, globals that aren't GPU bindings (a
  /// capture no shader reads) are skipped.
  fn write_lifted_captures(
    &mut self,
    scope_struct: &AbstractStruct,
    scope_value: &Value,
    captures: &LiftedCaptures,
    only_bindings: bool,
    written: &mut Vec<Arc<str>>,
  ) {
    let Value::Struct(scope_fields) = scope_value else {
      return;
    };
    assert_eq!(
      scope_struct.fields.len(),
      captures.fields.len(),
      "lifted-capture record misaligned with scope struct"
    );
    for (field, capture) in
      scope_struct.fields.iter().zip(captures.fields.iter())
    {
      let Some(field_value) = scope_fields.get(&field.name) else {
        continue;
      };
      let value = closure_data_value(field_value);
      let mut write = |global: &Arc<str>, value: Value| {
        if only_bindings && !self.is_binding_var(global) {
          return;
        }
        if let Some(bindings) = self.bindings.get_mut(global)
          && let Some((slot, _)) = bindings.last_mut()
        {
          *slot = value;
          written.push(global.clone());
        }
      };
      match &capture.split {
        None => write(&capture.global, value),
        Some(split) => {
          for part in split.parts.iter() {
            if let Some(part_value) = value_at_path(&value, &part.path) {
              write(&part.global, part_value);
            }
          }
          if split.rest_type.is_some() {
            let paths: Vec<&[Arc<str>]> =
              split.parts.iter().map(|part| &part.path[..]).collect();
            write(&capture.global, value_without_paths(&value, &paths));
          }
        }
      }
    }
  }

  /// Serializes the current CPU value of each GPUOutOfDate binding var whose
  /// name appears in `names`, marks those buffers Synced, and returns the data
  /// ready for upload.
  fn collect_dirty_uploads(
    &mut self,
    names: &[Arc<str>],
  ) -> Vec<((u8, u8), BufferUpload)> {
    let mut result = vec![];
    for (gb, name, ty, addr) in &self.binding_vars {
      if !names.contains(name) {
        continue;
      }
      if self.buffer_states.get(name) != Some(&SharedBufferState::GPUOutOfDate)
      {
        continue;
      }
      if let Some(source) = self.gpu_copies.remove(name) {
        let source = self
          .binding_vars
          .iter()
          .find(|(_, binding, ..)| *binding == source)
          .map(|(gb, ..)| (gb.group, gb.binding))
          .expect("a GPU copy's source is a binding");
        result.push(((gb.group, gb.binding), BufferUpload::CopyFrom(source)));
        self.io.record_gpu_copy(name);
        self
          .buffer_states
          .insert(name.clone(), SharedBufferState::Synced);
        continue;
      }
      let value = self
        .bindings
        .get(name)
        .and_then(|v| v.last())
        .map(|(v, _)| v);
      let layout = BufferLayout::of(addr);
      let upload = match value {
        Some(Value::ZeroedArray { length }) => {
          let Type::Array(_, inner_type_info) = ty else {
            panic!()
          };
          let stride = inner_type_info
            .unwrap_known()
            .wgsl_array_stride_in_u32s_in(layout);
          // Minimum one element: wgpu rejects storage bindings smaller
          // than the element stride.
          let raw_bytes =
            (*length as u64 * stride as u64 * 4).max(stride as u64 * 4);
          let padded = padded_buffer_bytes(
            raw_bytes,
            matches!(
              addr,
              VariableAddressSpace::StorageRead
                | VariableAddressSpace::StorageReadWrite
            ),
          );
          BufferUpload::Clear { byte_count: padded }
        }
        Some(Value::Texture(texture)) => {
          BufferUpload::Texture(texture.handle().clone())
        }
        Some(Value::Sampler(settings)) => BufferUpload::Sampler(*settings),
        _ if *addr == VariableAddressSpace::Handle => {
          // Uninitialized texture — skip upload; the placeholder texture
          // created during GPU init remains bound.
          continue;
        }
        _ => {
          let mut bytes = value
            .map(|v| v.to_binding_bytes(ty, layout))
            .unwrap_or(vec![0u8; 4]);
          let target = padded_buffer_bytes(
            (bytes.len() as u64).max(unsized_array_min_bytes(ty).unwrap_or(0)),
            matches!(
              addr,
              VariableAddressSpace::StorageRead
                | VariableAddressSpace::StorageReadWrite
            ),
          ) as usize;
          bytes.resize(target, 0);
          BufferUpload::Data(bytes)
        }
      };
      result.push(((gb.group, gb.binding), upload));
      self.io.record_cpu_to_gpu_sync(name);
      self
        .buffer_states
        .insert(name.clone(), SharedBufferState::Synced);
    }
    result
  }

  /// Marks GPU-bound vars in `names` as CPUOutOfDate (GPU wrote them).
  fn mark_gpu_written(&mut self, names: &[Arc<str>]) {
    for name in names {
      if self.is_binding_var(name) {
        self
          .buffer_states
          .insert(name.clone(), SharedBufferState::CPUOutOfDate);
      }
    }
  }

  /// Makes binding `name` get `source`'s value by a copy on the GPU, before
  /// the next GPU work that uses it.
  fn copy_binding_on_gpu(&mut self, name: &Arc<str>, source: &Arc<str>) {
    self.gpu_copies.insert(name.clone(), source.clone());
    self
      .buffer_states
      .insert(name.clone(), SharedBufferState::GPUOutOfDate);
  }
  /// Marks GPU-bound vars in `names` as GPUOutOfDate (CPU wrote them).
  pub(crate) fn mark_cpu_written(&mut self, names: &[Arc<str>]) {
    for name in names {
      if let Some(shared_index) = self.shared_indices.get(name).copied() {
        if self.shared_atomics[shared_index].is_some() {
          self.store_shared_atomic(shared_index);
        } else {
          self.shared_dirty[shared_index] = true;
        }
      }
      if self.is_binding_var(name) {
        self.gpu_copies.remove(name);
        self
          .buffer_states
          .insert(name.clone(), SharedBufferState::GPUOutOfDate);
      }
    }
  }

  /// Publishes snapshots of dirty thread-shared globals to the shared
  /// table, acting as the main-thread participant — plus any var whose
  /// audience intersects `force_mask` regardless of dirtiness (the
  /// `start-audio` bootstrap passes `participant::AUDIO` so the new
  /// replica can adopt the current state of everything it can see).
  /// Called at the end of every frame. A var is published only when some
  /// *other* live participant is in its audience, so programs with no
  /// second participant pay one atomic load per boundary and nothing
  /// else.
  ///
  /// The GPU participates in the sharing system through this boundary: it
  /// has no publish loop of its own, so when the newest value of a shared
  /// binding lives on the GPU (buffer state CPUOutOfDate), main acts as
  /// its proxy — reading the buffer back here (which flushes this frame's
  /// queued GPU work first) and publishing the fresh value. This is what
  /// makes GPU writes visible to the audio thread. The readback is a real
  /// cost, paid only for genuinely-shared GPU-written variables and only
  /// while another thread is live; the `gpu_write_audio_read` /
  /// `gpu_write_no_audio_no_readback` goldens pin both sides.
  pub(crate) fn publish_shared_globals(&mut self, force_mask: u32) {
    let live_others = self.shared_table.live_others(participant::MAIN);
    if live_others == 0 {
      return;
    }
    for index in 0..self.shared_globals.len() {
      let audience = self.shared_globals[index].2;
      // Atomics live in their shared words, never in snapshots.
      if audience & live_others == 0 || self.shared_atomics[index].is_some() {
        continue;
      }
      let gpu_fresh = {
        let name = &self.shared_globals[index].0;
        self.buffer_states.get(name) == Some(&SharedBufferState::CPUOutOfDate)
      };
      if gpu_fresh {
        let name = self.shared_globals[index].0.clone();
        self.check_cpu_readable(&[name]);
      }
      // Forced (bootstrap) publishes are gap-filling only: restricted to
      // vars in main's own audience, and skipped when a snapshot already
      // exists — overwriting one would clobber another participant's
      // state (see the matching guard in `vm::shared_sync::publish_shared`).
      let forced = audience & force_mask != 0
        && audience & participant::MAIN != 0
        && !self.shared_table.slots[index].has_published();
      if !(forced || gpu_fresh || self.shared_dirty[index]) {
        continue;
      }
      let (name, ty, _) = self.shared_globals[index].clone();
      let Some((value, _)) =
        self.bindings.get(&name).and_then(|stack| stack.last())
      else {
        continue;
      };
      let words = if matches!(value, Value::Uninitialized) {
        if matches!(ty, Type::Array(_, _)) {
          // An unsized array before its first assignment is empty — publish
          // it as such, matching what the VM runtime (whose dynamic-memory
          // regions have no uninitialized state) publishes.
          Vec::new()
        } else {
          // Non-array Uninitialized (a texture that was never loaded);
          // textures can't be audio-reachable, so this is defensive.
          self.shared_dirty[index] = false;
          continue;
        }
      } else {
        value_to_shared_words(value, &ty)
      };
      let (version, _reusable_buffer) =
        self.shared_table.slots[index].publish(words);
      // Adopting our own publish would be a wasted copy; record its version
      // as already adopted.
      self.shared_adopted[index] = version;
      self.shared_dirty[index] = false;
      self.io.record_shared_publish(&name);
    }
  }

  /// Entry-start bootstrap for embedder-facing (`@external`) vars: adopt
  /// anything the handle pre-seeded, so even code before the first frame
  /// boundary (and frame 0's dispatches) sees the embedder's values.
  /// `@external` vars live in GPU-space address spaces and so can't have
  /// initializers — seeding is the embedder's job, through the handle.
  /// No-op unless an external handle is live.
  pub(crate) fn bootstrap_external_globals(&mut self) {
    if self.shared_table.live_others(participant::MAIN) & participant::EXTERNAL
      == 0
    {
      return;
    }
    self.adopt_shared_globals();
  }

  /// Adopts any shared-global snapshots published by other participants
  /// since we last looked, skipping vars outside the main thread's own
  /// audience (an audio↔embedder var flows between those two directly).
  /// Called at the start of every frame. For GPU-bound globals the
  /// adopted value marks the buffer GPUOutOfDate directly (not via
  /// `mark_cpu_written`, which would re-dirty the shared flag and
  /// ping-pong the value back at the next boundary).
  pub(crate) fn adopt_shared_globals(&mut self) {
    if self.shared_table.live_others(participant::MAIN) == 0 {
      return;
    }
    for index in 0..self.shared_globals.len() {
      if self.shared_globals[index].2 & participant::MAIN == 0
        || self.shared_atomics[index].is_some()
      {
        continue;
      }
      let Some(snapshot) = self.shared_table.slots[index]
        .adopt_if_newer(self.shared_adopted[index])
      else {
        continue;
      };
      let (name, ty, _) = self.shared_globals[index].clone();
      let value = shared_words_to_value(&snapshot.words, &ty);
      self.shared_adopted[index] = snapshot.version;
      drop(snapshot);
      if let Some(slot) = self
        .bindings
        .get_mut(&name)
        .and_then(|stack| stack.last_mut())
      {
        slot.0 = value;
      }
      if self.is_binding_var(&name) {
        self
          .buffer_states
          .insert(name.clone(), SharedBufferState::GPUOutOfDate);
      }
      self.io.record_shared_adopt(&name);
    }
  }

  /// A texture's pixels as RGBA8, `(width, height, pixels)`. Pixels live on
  /// the GPU, so this reads them back (after the GPU work queued so far,
  /// which may include writes to this texture). Without a GPU, nothing can
  /// have changed a texture, so it still has its initial contents.
  fn read_texture(
    &mut self,
    texture: &TextureHandle,
  ) -> Result<(u32, u32, Vec<u8>), EvalError> {
    self.setup_gpu_if_needed();
    if let Some(pixels) = self.io.read_texture(texture) {
      return Ok(pixels);
    }
    texture.initial_pixels().ok_or_else(|| {
      UserspaceEvalError::RuntimeError(
        "reading a texture's pixels needs a GPU".to_string(),
      )
      .into()
    })
  }

  /// Assigns `texture` to the texture variable `name`. When `texture` is
  /// new pixels no other value holds, of the same size as the texture `name`
  /// holds, and no other value holds that one either, the held texture's
  /// contents are replaced in place instead (queued in GPU program order),
  /// so no new GPU texture is made — e.g. a video frame variable updated
  /// every frame.
  fn assign_texture(&mut self, name: &Arc<str>, mut texture: TextureValue) {
    let held = match self.lookup(name) {
      Ok(Value::Texture(held))
        if held.is_unique()
          && texture.is_unique()
          && !held.handle().same_texture(texture.handle())
          && (held.width(), held.height())
            == (texture.width(), texture.height()) =>
      {
        Some(held.handle().clone())
      }
      _ => None,
    };
    if let Some(held) = held
      && let Some(pixels) = texture.handle().take_initial_pixels()
    {
      match self.io.record_texture_write(&held, pixels) {
        Ok(()) => return,
        Err(pixels) => {
          texture = TextureValue::new(
            texture.width(),
            texture.height(),
            TextureInit::Pixels(pixels),
          );
        }
      }
    }
    if let Some(slot) = self
      .bindings
      .get_mut(name)
      .and_then(|stack| stack.last_mut())
    {
      slot.0 = Value::Texture(texture);
    }
  }

  /// The render target of a draw being recorded, as its binding, with the
  /// upload binding the target's texture to it (applied in program order,
  /// with the draw). A texture another value also holds is replaced by a
  /// GPU copy first, so the render changes only the target (textures have
  /// value semantics); the copy runs in program order too, after the GPU
  /// work queued before it.
  /// Queues clearing the current render target's color and/or depth, in
  /// program order with the frame's other GPU work.
  fn record_clear(
    &mut self,
    color: Option<[f32; 4]>,
    depth: Option<f32>,
  ) -> Result<(), EvalError> {
    self.setup_gpu_if_needed();
    let (render_target, pre_upload) = self.prepare_render_target();
    self
      .io
      .record_clear(render_target, pre_upload, color, depth)
  }
  fn prepare_render_target(
    &mut self,
  ) -> (Option<(u8, u8)>, Vec<((u8, u8), BufferUpload)>) {
    let Some(gb) = self.current_render_target else {
      return (None, vec![]);
    };
    let name = self
      .binding_vars
      .iter()
      .find(|(binding_gb, _, _, _)| *binding_gb == gb)
      .map(|(_, name, _, _)| name.clone())
      .expect("render target isn't a texture binding");
    let Ok(Value::Texture(texture)) = self.lookup(&name) else {
      panic!("render target `{name}` doesn't hold a texture")
    };
    let mut texture = texture.handle().clone();
    let shared = !matches!(
      self.lookup(&name),
      Ok(Value::Texture(value)) if value.is_unique()
    );
    if shared {
      let copy = TextureValue::new(
        texture.width(),
        texture.height(),
        TextureInit::CopyOf(texture),
      );
      texture = copy.handle().clone();
      if let Some(slot) = self
        .bindings
        .get_mut(&name)
        .and_then(|stack| stack.last_mut())
      {
        slot.0 = Value::Texture(copy);
      }
    }
    let key = (gb.group, gb.binding);
    (Some(key), vec![(key, BufferUpload::Texture(texture))])
  }

  /// For any GPU-bound var in `names` that is CPUOutOfDate, reads the buffer
  /// back from GPU and updates the CPU-side binding.
  pub(crate) fn check_cpu_readable(&mut self, names: &[Arc<str>]) {
    let readbacks = self.pending_readbacks(names);
    if !readbacks.is_empty() {
      // Flush any queued compute before reading back, so the GPU has actually
      // run and the buffers contain up-to-date values.
      self.io.flush_queued_compute();
    }
    for readback in readbacks {
      if let Some(bytes) =
        self
          .io
          .sync_gpu_to_cpu(readback.group, readback.binding, readback.size)
      {
        self.apply_readback(&readback, &bytes);
      }
    }
  }

  /// Reads back the GPU-bound global `name` before a CPU read of it, if the
  /// GPU has written it since the CPU last had it.
  fn check_global_readable(&mut self, name: &Arc<str>) {
    if self.buffer_states.get(name) == Some(&SharedBufferState::CPUOutOfDate) {
      self.check_cpu_readable(&[name.clone()]);
    }
    self.load_shared_atomic(name);
  }

  /// Loads the current shared words of `name`, if it's a cross-thread
  /// atomic global, into its value.
  fn load_shared_atomic(&mut self, name: &Arc<str>) {
    let Some(index) = self.shared_indices.get(name).copied() else {
      return;
    };
    let Some(atomic) = &mut self.shared_atomics[index] else {
      return;
    };
    for (index, shadow) in atomic.shadow.iter_mut().enumerate() {
      *shadow = atomic.words.load(index);
    }
    let value =
      shared_words_to_value(&atomic.shadow, &self.shared_globals[index].1);
    if let Some(slot) = self
      .bindings
      .get_mut(name)
      .and_then(|stack| stack.last_mut())
    {
      slot.0 = value;
    }
  }

  /// Stores the words of cross-thread atomic global `index` that changed
  /// since it was last loaded, leaving the rest (another thread may have
  /// changed them since) alone. A write's target is read as an argument
  /// first, so that load is just before the write.
  fn store_shared_atomic(&mut self, index: usize) {
    let (name, ty, _) = &self.shared_globals[index];
    let Some((value, _)) =
      self.bindings.get(name).and_then(|stack| stack.last())
    else {
      return;
    };
    let words = value_to_shared_words(value, ty);
    let atomic = self.shared_atomics[index].as_mut().unwrap();
    for (index, (new, shadow)) in
      words.into_iter().zip(&mut atomic.shadow).enumerate()
    {
      if new != *shadow {
        atomic.words.store(index, new);
        *shadow = new;
      }
    }
  }

  /// Applies `op` to word `offset` (wrapped to the var's length) of
  /// cross-thread atomic global `index`, returning the previous value (or
  /// `Value::Unit` for a store). `signed` says whether the atomic holds an
  /// `i32`.
  fn shared_atomic_op(
    &self,
    index: usize,
    offset: usize,
    op: AtomicOp,
    operand: Option<Primitive>,
    signed: bool,
  ) -> Value {
    let bits = match operand {
      Some(Primitive::U32(u)) => u,
      Some(Primitive::I32(i)) => i as u32,
      None => 0,
      Some(other) => panic!("atomic operand must be an integer, got {other:?}"),
    };
    let atomic = self.shared_atomics[index].as_ref().unwrap();
    let previous = atomic.words.apply(op, offset, bits);
    match op {
      AtomicOp::Store => Value::Unit,
      _ if signed => Primitive::I32(previous as i32).into(),
      _ => Primitive::U32(previous).into(),
    }
  }

  /// The GPU-written bindings among `names` whose CPU copies are stale, each
  /// with the byte size of its readback.
  pub(crate) fn pending_readbacks(
    &self,
    names: &[Arc<str>],
  ) -> Vec<PendingReadback> {
    self
      .binding_vars
      .iter()
      .filter(|(_, name, _, addr)| {
        // Textures (Handle) are written to by render passes and cannot be read
        // back as buffers — skip them.
        *addr != VariableAddressSpace::Handle
          && names.contains(name)
          && self.buffer_states.get(name)
            == Some(&SharedBufferState::CPUOutOfDate)
      })
      .map(|(gb, name, ty, addr)| {
        let storage = matches!(
          addr,
          VariableAddressSpace::StorageRead
            | VariableAddressSpace::StorageReadWrite
        );
        PendingReadback {
          group: gb.group,
          binding: gb.binding,
          size: self.readback_size(*gb, name, ty, storage),
          name: name.clone(),
          ty: ty.clone(),
        }
      })
      .collect()
  }

  /// The byte size of a binding's readback. For statically-sized types it
  /// derives from the type. For dynamically-sized types (unsized arrays) it
  /// comes from the CPU-side element count rather than the padded GPU
  /// allocation size: reading back the padded size would make
  /// `from_gpu_bytes` count any padding bytes as extra elements.
  fn readback_size(
    &self,
    gb: GroupAndBinding,
    name: &Arc<str>,
    ty: &Type,
    storage: bool,
  ) -> u64 {
    // The binding's WGSL size, which is what its buffer holds; the flat
    // size would leave out WGSL's padding (a `vec3`'s fourth word, a
    // matrix's column padding).
    Some(ty.wgsl_flat_data_size_in_u32s())
      .filter(|&u32s| u32s > 0)
      .map(|u32s| padded_buffer_bytes(u32s as u64 * 4, storage))
      .or_else(|| {
        if let Type::Array(
          Some(crate::compiler::types::ConcreteArraySize::Unsized),
          inner,
        ) = ty
        {
          let inner_ty = inner.unwrap_known();
          let elem_size = inner_ty.wgsl_flat_data_size_in_u32s();
          let align = inner_ty.wgsl_alignment_in_u32s();
          let stride = ((elem_size + align - 1) / align) * align;
          let count = self
            .bindings
            .get(name)
            .and_then(|v| v.last())
            .map(|(v, _)| match v {
              Value::ZeroedArray { length } => *length,
              Value::Array(elems) => elems.len(),
              _ => 0,
            })
            .unwrap_or(0);
          Some(padded_buffer_bytes(count as u64 * stride as u64 * 4, true))
        } else {
          self.io.get_buffer_byte_size(gb.group, gb.binding)
        }
      })
      .unwrap_or(16)
  }

  /// Stores a readback's bytes as the binding's CPU-side value, marking it
  /// synced.
  pub(crate) fn apply_readback(
    &mut self,
    readback: &PendingReadback,
    bytes: &[u8],
  ) {
    let value = Value::from_gpu_bytes(bytes, &readback.ty);
    if let Some(stack) = self.bindings.get_mut(&readback.name) {
      if let Some(slot) = stack.last_mut() {
        slot.0 = value;
      }
    }
    self.io.record_gpu_to_cpu_sync(&readback.name);
    self
      .buffer_states
      .insert(readback.name.clone(), SharedBufferState::Synced);
    // The readback brought the GPU's write into main's replica, which the
    // other threads haven't seen: publish it like any other change.
    if let Some(shared_index) = self.shared_indices.get(&readback.name).copied()
    {
      self.shared_dirty[shared_index] = true;
    }
  }

  /// Overwrites the CPU-side value of the GPU-bound variable at
  /// `(group, binding)` with a value decoded from `bytes` (using the same
  /// byte layout as the variable's GPU buffer), and marks it `Synced`.
  /// Intended for host applications that write a binding's GPU buffer
  /// externally and need the interpreter's CPU-side copy to match without a
  /// GPU readback.  Returns false if no variable is bound at
  /// `(group, binding)`.
  pub(crate) fn overwrite_binding_from_gpu_bytes(
    &mut self,
    group: u8,
    binding: u8,
    bytes: &[u8],
  ) -> bool {
    let Some((_, name, ty, _)) = self
      .binding_vars
      .iter()
      .find(|(gb, _, _, _)| gb.group == group && gb.binding == binding)
    else {
      return false;
    };
    let name = name.clone();
    let ty = ty.clone();
    let value = Value::from_gpu_bytes(bytes, &ty);
    if let Some(stack) = self.bindings.get_mut(&name) {
      if let Some(slot) = stack.last_mut() {
        slot.0 = value;
      }
    }
    self.buffer_states.insert(name, SharedBufferState::Synced);
    true
  }

  /// Ensures a GPU context is available for compute dispatches. If the IO
  /// manager supports real GPU but none has been set yet (i.e. no window was
  /// opened), this lazily creates a headless GPU core.
  /// Queues a compute dispatch of `entry_name` (with the uploads of the
  /// globals it reads), after checking the workgroup counts against the
  /// GPU's limit.
  fn record_compute_dispatch(
    &mut self,
    entry_name: &str,
    workgroup_count: (u32, u32, u32),
    read_names: &[Arc<str>],
  ) -> Result<(), EvalError> {
    self.setup_gpu_if_needed();
    let limit = self.max_compute_workgroups_per_dimension();
    let (x, y, z) = workgroup_count;
    for (dimension, count) in [("x", x), ("y", y), ("z", z)] {
      if count > limit {
        return Err(
          TooManyWorkgroups {
            dimension,
            count,
            limit,
          }
          .into(),
        );
      }
    }
    let pre_upload = self.collect_dirty_uploads(read_names);
    self.io.record_compute(
      self.gpu_entry_id(entry_name),
      entry_name,
      workgroup_count,
      pre_upload,
    )
  }

  /// The GPU's limit on a compute dispatch's workgroups per dimension;
  /// WebGPU's default limit when there's no GPU.
  fn max_compute_workgroups_per_dimension(&self) -> u32 {
    #[cfg(feature = "window")]
    if let Some(gpu) = self.io.get_gpu() {
      return gpu
        .read()
        .unwrap()
        .device
        .limits()
        .max_compute_workgroups_per_dimension;
    }
    DEFAULT_MAX_COMPUTE_WORKGROUPS_PER_DIMENSION
  }

  fn setup_gpu_if_needed(&mut self) {
    #[cfg(feature = "window")]
    {
      let wgsl = self.wgsl.clone();
      let binding_infos = self.binding_infos();
      let gpu_entries = self.gpu_entries.clone();
      self
        .io
        .ensure_gpu_ready(&wgsl, &binding_infos, &gpu_entries);
    }
  }

  pub(crate) fn bind(&mut self, name: Arc<str>, value: Value, ty: Type) {
    if let Some(bindings) = self.bindings.get_mut(&name) {
      bindings.push((value, ty));
    } else {
      self.bindings.insert(name, vec![(value, ty)]);
    }
  }
  /// Pop the topmost binding for `name`, returning the popped `(value, type)`
  /// so the caller can inspect or move it back into the surrounding env
  /// (used for mutable-reference write-back after a function call).
  fn unbind(&mut self, name: &Arc<str>) -> (Value, Type) {
    let bindings = self.bindings.get_mut(name).unwrap();
    let popped = bindings.pop().unwrap();
    if bindings.is_empty() {
      self.bindings.remove(name);
    }
    popped
  }
  pub(crate) fn lookup(&self, name: &Arc<str>) -> Result<&Value, EvalError> {
    self
      .bindings
      .get(name)
      .map(|values| &values.last().unwrap().0)
      .ok_or(UnboundName(name.clone()).into())
  }
}

#[derive(Debug, Clone)]
pub enum EvalException {
  Error(EvalError),
  Break,
  Continue,
  Return(Value),
  CloseWindow,
  ReloadRequested,
}

impl EvalException {
  fn name(&self) -> &str {
    match self {
      EvalException::Error(_) => "Evaluation Error",
      EvalException::Break => "break",
      EvalException::Continue => "continue",
      EvalException::Return(_) => "return",
      EvalException::CloseWindow => "close-window",
      EvalException::ReloadRequested => "reload-requested",
    }
  }
}

impl From<EvalError> for EvalException {
  fn from(e: EvalError) -> Self {
    Self::Error(e)
  }
}

impl EvalException {
  /// `EvalError::located_at` for an error.
  fn located_at(self, source_trace: &SourceTrace) -> Self {
    match self {
      EvalException::Error(error) => {
        EvalException::Error(error.located_at(source_trace))
      }
      other => other,
    }
  }
  /// `EvalError::leaving_call` for an error.
  fn leaving_call(self) -> Self {
    match self {
      EvalException::Error(error) => EvalException::Error(error.leaving_call()),
      other => other,
    }
  }
}

impl From<EvalException> for EvalError {
  fn from(e: EvalException) -> Self {
    match e {
      EvalException::Error(err) => err,
      other => {
        ControlFlowExceptionEscapedToTopLevel(other.name().into()).into()
      }
    }
  }
}

/// A closure whose value is used as its scope struct (a function value
/// lowered to its closure's scope — stored in an array, a struct field, or a
/// union payload) is represented by that scope.
fn closure_as_scope(value: Value, data: &ExpTypeInfo) -> Value {
  match value {
    Value::Fun(Function::Scoped { scope, .. })
      if matches!(data.kind.try_unwrap_known(), Some(Type::Struct(_))) =>
    {
      *scope
    }
    value => value,
  }
}

/// Performs an assignment-op call (`=`, `+=`, swizzle-assign, …): resolves the
/// LHS place expression to a mutable slot in `env` and writes `new_value` there,
/// returning `Value::Unit`. Split out of `eval` so its `AccessKind` enum, access
/// vector, and traversal locals stay out of `eval`'s giant stack frame (the
/// recurring bloat that overflows deeply-recursive programs).
fn eval_assignment_op<IO: IOManager>(
  env: &mut EvaluationEnvironment<IO>,
  mut accessed_expression: Exp<ExpTypeInfo>,
  new_value: Value,
) -> Result<Value, EvalException> {
  enum AccessKind {
    Index(i64),
    Field(Arc<str>),
    Swizzle(Vec<SwizzleField>),
  }
  let mut accesses: Vec<AccessKind> = vec![];
  // Each access's result type: the element type an index access reaches,
  // for expanding a lazily-zeroed array it passes through.
  let mut access_types: Vec<Type> = vec![];
  let accessed_name = loop {
    if !matches!(accessed_expression.kind, ExpKind::Name(_)) {
      access_types.push(accessed_expression.data.unwrap_known());
    }
    match accessed_expression.kind {
      ExpKind::Name(name) => break name,
      ExpKind::Application(exp, mut index) => {
        let Value::Prim(index) = eval(index.remove(0), env)? else {
          panic!()
        };
        let index = match index {
          Primitive::U32(u) => u as i64,
          Primitive::I32(i) => i as i64,
          _ => panic!(),
        };
        accesses.push(AccessKind::Index(index));
        accessed_expression = *exp;
      }
      ExpKind::Access(accessor, exp) => {
        match accessor {
          Accessor::Field(field_name) => {
            accesses.push(AccessKind::Field(field_name))
          }
          Accessor::Swizzle(swizzle_fields) => {
            accesses.push(AccessKind::Swizzle(swizzle_fields))
          }
          Accessor::ArrayIndex(index_exp) => {
            let Value::Prim(index) = eval(*index_exp, env)? else {
              panic!()
            };
            let index = match index {
              Primitive::U32(u) => u as i64,
              Primitive::I32(i) => i as i64,
              _ => panic!(),
            };
            accesses.push(AccessKind::Index(index));
          }
        }
        accessed_expression = *exp;
      }
      _ => panic!(),
    }
  };
  // A write to part of a GPU-bound global modifies the rest of it too, so
  // the CPU copy must be current first: GPU work run while evaluating the
  // assigned value or the indices can have updated it.
  if !accesses.is_empty() {
    env.check_global_readable(&accessed_name);
  }
  if accesses.is_empty()
    && let Value::Texture(texture) = new_value
  {
    env.assign_texture(&accessed_name, texture);
    return Ok(Value::Unit);
  }
  // Pre-expand any ZeroedArray at the top-level binding before taking a
  // mutable reference. Value::zeroed needs an immutable &env borrow,
  // which would conflict with &mut env.bindings during traversal.
  if let Some((Value::ZeroedArray { length }, Type::Array(_, inner))) =
    env.bindings.get(&*accessed_name).and_then(|s| s.last())
  {
    let length = *length;
    let elem_ty = inner.unwrap_known();
    let zero_val = Value::zeroed(elem_ty, env)?;
    take(
      &mut env
        .bindings
        .get_mut(&*accessed_name)
        .unwrap()
        .last_mut()
        .unwrap()
        .0,
      |_| Value::Array(vec![zero_val; length]),
    );
  }
  // A lazily-zeroed array further along the path is expanded the same
  // way, one at a time (its zero element needs `env` unborrowed).
  while let Some((level, length)) = {
    let mut value =
      &env.bindings.get(&*accessed_name).unwrap().last().unwrap().0;
    let mut zeroed = None;
    for (level, access) in accesses.iter().rev().enumerate() {
      let next = match (access, value) {
        (_, Value::ZeroedArray { length }) => {
          zeroed = Some((level, *length));
          break;
        }
        (AccessKind::Index(i), Value::Array(a)) => {
          usize::try_from(*i).ok().and_then(|i| a.get(i))
        }
        (AccessKind::Field(name), Value::Struct(s)) => s.get(&**name),
        _ => None,
      };
      let Some(next) = next else { break };
      value = next;
    }
    zeroed
  } {
    let element_type = access_types[access_types.len() - 1 - level].clone();
    let zero = Value::zeroed(element_type, env)?;
    let mut value = &mut env
      .bindings
      .get_mut(&*accessed_name)
      .unwrap()
      .last_mut()
      .unwrap()
      .0;
    for access in accesses.iter().rev().take(level) {
      value = match (access, value) {
        (AccessKind::Index(i), Value::Array(a)) => &mut a[*i as usize],
        (AccessKind::Field(name), Value::Struct(s)) => {
          s.get_mut(&**name).unwrap()
        }
        _ => unreachable!("the path was walked above"),
      };
    }
    *value = Value::Array(vec![zero; length]);
  }
  let mut accessed_value = &mut env
    .bindings
    .get_mut(&*accessed_name)
    .unwrap()
    .last_mut()
    .unwrap()
    .0;
  let mut active_swizzle_fields: Option<Vec<usize>> = None;
  for access in accesses.into_iter().rev() {
    match access {
      AccessKind::Index(i) => match accessed_value {
        Value::Array(a) => {
          let i = checked_index(i, a.len())?;
          accessed_value = &mut a[i];
        }
        Value::Struct(s) => {
          // Vector stored as Struct with x/y/z/w fields.
          let field_name = ["x", "y", "z", "w"][checked_index(i, s.len())?];
          accessed_value = s.get_mut(field_name).unwrap();
        }
        _ => panic!(),
      },
      AccessKind::Field(name) => {
        if let Some(previous_swizzle_fields) = active_swizzle_fields {
          active_swizzle_fields = Some(vec![
            previous_swizzle_fields[SwizzleField::from_name(&*name).index()],
          ]);
        } else {
          let Value::Struct(s) = accessed_value else {
            panic!()
          };
          accessed_value = s.get_mut(&name).unwrap();
        }
      }
      AccessKind::Swizzle(swizzle_fields) => {
        if let Some(previous_swizzle_fields) = active_swizzle_fields {
          active_swizzle_fields = Some(
            swizzle_fields
              .into_iter()
              .map(|f| previous_swizzle_fields[f.index()])
              .collect(),
          );
        } else {
          active_swizzle_fields =
            Some(swizzle_fields.into_iter().map(|f| f.index()).collect());
        }
      }
    }
  }
  if let Some(active_swizzle_fields) = active_swizzle_fields {
    if active_swizzle_fields.len() == 1 {
      let Value::Struct(s) = accessed_value else {
        panic!()
      };
      *s.get_mut(SwizzleField::from_index(active_swizzle_fields[0]).name())
        .unwrap() = new_value;
    } else {
      let Value::Struct(s) = accessed_value else {
        panic!()
      };
      let Value::Struct(mut return_s) = new_value else {
        panic!()
      };
      for (target_field, source_field) in
        active_swizzle_fields.into_iter().zip(["x", "y", "z", "w"])
      {
        *s.get_mut(SwizzleField::from_index(target_field).name())
          .unwrap() = return_s.remove(source_field).unwrap();
      }
    }
  } else {
    *accessed_value = new_value;
  }
  Ok(Value::Unit)
}

/// `&&` and `||`: the second operand is evaluated only when the first
/// doesn't decide the result; `None` for any other application.
fn eval_short_circuit<IO: IOManager>(
  env: &mut EvaluationEnvironment<IO>,
  name: &str,
  args: &mut Vec<Exp<ExpTypeInfo>>,
) -> Option<Result<Value, EvalException>> {
  let deciding_value = short_circuit_deciding_value(name)?;
  let second = args.pop().unwrap();
  let first = args.pop().unwrap();
  Some((|| match eval(first, env)? {
    Value::Prim(Primitive::Bool(value)) if value == deciding_value => {
      Ok(Value::Prim(Primitive::Bool(value)))
    }
    Value::Prim(Primitive::Bool(_)) => eval(second, env),
    other => panic!("`{name}` operand must be a bool, got {other:?}"),
  })())
}

/// An atomic op on a cross-thread atomic global (or an element of an array
/// of them), performed directly on its shared word; `None` for any other
/// application.
fn eval_shared_atomic_op<IO: IOManager>(
  env: &mut EvaluationEnvironment<IO>,
  name: &str,
  args: &[Exp<ExpTypeInfo>],
) -> Option<Result<Value, EvalException>> {
  let operand_is_i32 = || args[1].data.kind.unwrap_known() == Type::I32;
  let op = AtomicOp::of_builtin(name, operand_is_i32)?;
  let (root, index) = match &args[0].kind {
    ExpKind::Name(root) => (root, None),
    ExpKind::Access(Accessor::ArrayIndex(index), inner) => {
      let ExpKind::Name(root) = &inner.kind else {
        return None;
      };
      (root, Some(&**index))
    }
    ExpKind::Application(inner, indices) if indices.len() == 1 => {
      let ExpKind::Name(root) = &inner.kind else {
        return None;
      };
      (root, Some(&indices[0]))
    }
    _ => return None,
  };
  let shared_index = env.shared_indices.get(root).copied()?;
  env.shared_atomics[shared_index].as_ref()?;
  Some((|| {
    let offset = match index {
      Some(index) => {
        let index = index_value(&eval(index.clone(), env)?);
        let length = env.shared_atomics[shared_index]
          .as_ref()
          .unwrap()
          .words
          .len();
        checked_index(index, length)?
      }
      None => 0,
    };
    let operand = match args.get(1) {
      Some(operand) => Some(eval(operand.clone(), env)?.unwrap_primitive()),
      None => None,
    };
    // The atomic's inner type: the operand's, or for a load, the field's.
    let signed = match &operand {
      Some(operand) => matches!(operand, Primitive::I32(_)),
      None => matches!(
        args[0].data.kind.unwrap_known(),
        Type::Struct(atomic)
          if atomic.fields[0].field_type.unwrap_known() == Type::I32
      ),
    };
    Ok(env.shared_atomic_op(shared_index, offset, op, operand, signed))
  })())
}

/// Performs an atomic mutation op (`atomic-store`, `atomic-add`, …): resolves
/// the atomic value's place, swaps in `new_value`, and returns the previous
/// inner value (or `Value::Unit` for `atomic-store`). Split out of `eval` for
/// the same stack-frame reason as `eval_assignment_op`.
fn eval_atomic_op<IO: IOManager>(
  env: &mut EvaluationEnvironment<IO>,
  mut accessed_expression: Exp<ExpTypeInfo>,
  op_name: &str,
  new_value: Value,
) -> Result<Value, EvalException> {
  enum AccessKind {
    Index(i64),
    Field(Arc<str>),
  }
  let mut accesses: Vec<AccessKind> = vec![];
  let accessed_name = loop {
    match accessed_expression.kind {
      ExpKind::Name(name) => break name,
      ExpKind::Application(exp, mut index) => {
        let Ok(Value::Prim(index)) = eval(index.remove(0), env) else {
          panic!()
        };
        let index = match index {
          Primitive::U32(u) => u as i64,
          Primitive::I32(i) => i as i64,
          _ => panic!(),
        };
        accesses.push(AccessKind::Index(index));
        accessed_expression = *exp;
      }
      ExpKind::Access(accessor, exp) => {
        match accessor {
          Accessor::Field(field_name) => {
            accesses.push(AccessKind::Field(field_name));
          }
          Accessor::ArrayIndex(index_exp) => {
            let Ok(Value::Prim(index)) = eval(*index_exp, env) else {
              panic!()
            };
            let index = match index {
              Primitive::U32(u) => u as i64,
              Primitive::I32(i) => i as i64,
              _ => panic!(),
            };
            accesses.push(AccessKind::Index(index));
          }
          Accessor::Swizzle(_) => panic!(),
        }
        accessed_expression = *exp;
      }
      _ => panic!(),
    }
  };
  let mut accessed_value = &mut env
    .bindings
    .get_mut(&*accessed_name)
    .unwrap()
    .last_mut()
    .unwrap()
    .0;
  for access in accesses.into_iter().rev() {
    match access {
      AccessKind::Index(i) => {
        let Value::Array(a) = accessed_value else {
          panic!()
        };
        let i = checked_index(i, a.len())?;
        accessed_value = &mut a[i];
      }
      AccessKind::Field(field_name) => {
        let Value::Struct(s) = accessed_value else {
          panic!()
        };
        accessed_value = s.get_mut(&field_name).unwrap();
      }
    }
  }
  let old_inner = match &*accessed_value {
    Value::Struct(fields) => fields["_"].clone(),
    _ => panic!("atomic op applied to non-atomic value"),
  };
  *accessed_value = new_value;
  if op_name == "atomic-store" {
    Ok(Value::Unit)
  } else {
    Ok(old_inner)
  }
}

/// The parameter types of a composite function's own implementation signature
/// (each `None` when not yet a known type). This is the authoritative view of
/// what each parameter expects — in particular a closure's trailing scope
/// parameter is typed here as its scope struct. Returns an empty vec for
/// non-composite callees (builtins, constructors). Kept a free function so its
/// locals stay out of `eval`'s giant stack frame.
fn composite_impl_param_types(
  f_arc: &Arc<std::sync::RwLock<AbstractFunctionSignature>>,
) -> Vec<Option<Type>> {
  if let FunctionImplementationKind::Composite(implementation) =
    &f_arc.read().unwrap().implementation
    && let Type::Function(impl_signature) = implementation
      .read()
      .unwrap()
      .expression
      .data
      .unwrap_known()
  {
    impl_signature
      .args
      .iter()
      .map(|(v, _)| v.var_type.kind.try_unwrap_known())
      .collect()
  } else {
    vec![]
  }
}

/// Write `new_value` back into the env at the location described by `lhs`.
/// Used to propagate mutations through a function's mutable-reference args
/// after the call returns: the callee mutates a *copy* of the value during
/// evaluation, and this walks the callsite expression backward (Name, Field,
/// ArrayIndex via Access or call-style) to find where the original lived and
/// overwrites it.
///
/// Bails out (returns `Ok(())` without writing) on swizzle accesses for now
/// — handling those needs the same component-shuffle logic the assignment
/// path has, and the assignment path will need to be reused/refactored to
/// avoid duplication. Until then, a `(helper v.zy)` callsite will see its
/// post-call mutations dropped silently. That's intentional: those tests
/// will continue to fail the same way they did before this change, which
/// is the deferral the user asked for.
fn write_back_through_lhs<IO: IOManager>(
  env: &mut EvaluationEnvironment<IO>,
  lhs: Exp<ExpTypeInfo>,
  new_value: Value,
) -> Result<(), EvalException> {
  enum AccessKind {
    Index(i64),
    Field(Arc<str>),
  }
  let mut accesses: Vec<AccessKind> = vec![];
  let mut cur = lhs;
  let accessed_name = loop {
    match cur.kind {
      ExpKind::Name(name) => break name,
      ExpKind::Application(callee, mut index_args) => {
        // A function-typed callee is a closure's scope construction
        // inlined at the call site: the scope struct is a temporary with
        // no named source, so there's nothing to write back to (matching
        // C/WGSL, where it's materialized as a caller-frame temporary).
        if matches!(callee.data.unwrap_known(), Type::Function(_)) {
          return Ok(());
        }
        // `(v 0u)` call-style indexing (used for vec/mat element access).
        let Value::Prim(index) = eval(index_args.remove(0), env)? else {
          panic!("expected scalar index in call-style access");
        };
        let index = match index {
          Primitive::U32(u) => u as i64,
          Primitive::I32(i) => i as i64,
          _ => panic!("non-integer index"),
        };
        accesses.push(AccessKind::Index(index));
        cur = *callee;
      }
      ExpKind::Access(accessor, inner) => {
        match accessor {
          Accessor::Field(field_name) => {
            accesses.push(AccessKind::Field(field_name))
          }
          Accessor::ArrayIndex(index_exp) => {
            let Value::Prim(index) = eval(*index_exp, env)? else {
              panic!("expected scalar array index");
            };
            let index = match index {
              Primitive::U32(u) => u as i64,
              Primitive::I32(i) => i as i64,
              _ => panic!("non-integer array index"),
            };
            accesses.push(AccessKind::Index(index));
          }
          Accessor::Swizzle(_) => {
            // Deferred — see fn doc comment.
            return Ok(());
          }
        }
        cur = *inner;
      }
      _ => {
        // Any other LHS shape (literal, block, etc.) wasn't a real
        // reference target to begin with; nothing to write back to.
        return Ok(());
      }
    }
  };
  // A write to part of a GPU-bound global modifies the rest of it too, so
  // the CPU copy must be current first: the callee can have run GPU work
  // that updated it.
  if !accesses.is_empty() {
    env.check_global_readable(&accessed_name);
  }
  // Descend through the env's binding with &mut and overwrite at the end.
  let mut slot = &mut env
    .bindings
    .get_mut(&*accessed_name)
    .unwrap()
    .last_mut()
    .unwrap()
    .0;
  for access in accesses.into_iter().rev() {
    match access {
      AccessKind::Index(i) => match slot {
        Value::Array(a) => {
          let i = checked_index(i, a.len())?;
          slot = &mut a[i];
        }
        Value::Struct(s) => {
          // Vector stored as Struct with x/y/z/w fields.
          let field_name = ["x", "y", "z", "w"][checked_index(i, s.len())?];
          slot = s.get_mut(field_name).unwrap();
        }
        _ => panic!("indexed access into non-array, non-struct value"),
      },
      AccessKind::Field(name) => {
        let Value::Struct(s) = slot else {
          panic!("field access on non-struct value");
        };
        slot = s.get_mut(&name).unwrap();
      }
    }
  }
  // If the source binding holds a closure (Function::Scoped) and the
  // incoming value is its bare mutated scope struct, update the wrapper's
  // captured scope in place rather than replacing the closure with data.
  if let Value::Fun(Function::Scoped { scope, .. }) = slot
    && !matches!(new_value, Value::Fun(_))
  {
    **scope = new_value;
  } else {
    *slot = new_value;
  }
  Ok(())
}

/// A draw application's data arrays: their roles, and the global each
/// argument names when it's one.
struct DrawArrays {
  positions: DrawPositions,
  names: Vec<Option<Arc<str>>>,
}

impl DrawArrays {
  /// The data arrays of an application of `name` to `args`, when it's a
  /// draw.
  fn of(name: &str, args: &[Exp<ExpTypeInfo>]) -> Option<Box<Self>> {
    let positions = DrawPositions::of(name, args)?;
    let names = args
      .iter()
      .map(|arg| match &arg.kind {
        ExpKind::Name(name) if is_draw_array(arg) => Some(name.clone()),
        _ => None,
      })
      .collect();
    Some(Box::new(Self { positions, names }))
  }
}

/// The length of the array global `name`, read without syncing it: the
/// GPU can't resize an array.
fn draw_array_length<IO: IOManager>(
  env: &EvaluationEnvironment<IO>,
  name: &Arc<str>,
) -> Result<Value, EvalException> {
  let length = match env.lookup(name)? {
    Value::Array(array) => array.len(),
    Value::ZeroedArray { length } => *length,
    Value::Uninitialized => 0,
    _ => panic!("a draw data array that isn't an array"),
  };
  Ok(Value::Prim(Primitive::U32(length as u32)))
}

/// Draws (`dispatch-render-shaders` / `dispatch-indexed-render-shaders`):
/// `args` are the shaders, then counts, a data array's argument being its
/// length (its contents are never read on the CPU; the draw reads its
/// buffer, uploaded first when the CPU wrote it).
fn eval_draw<IO: IOManager>(
  env: &mut EvaluationEnvironment<IO>,
  draw: &DrawArrays,
  args: Vec<(Value, Type)>,
) -> Result<Value, EvalException> {
  let (vert_value, Type::Function(vert_f)) = &args[0] else {
    panic!()
  };
  env.upload_dispatched_closure_scope(vert_value, vert_f);
  let (mut reads, mut writes) = vert_f.effects().gpu_read_and_written_globals();
  let vert_f_name = vert_f
    .abstract_ancestor
    .as_ref()
    .unwrap()
    .read()
    .unwrap()
    .name
    .clone();
  let (frag_value, Type::Function(frag_f)) = &args[1] else {
    panic!()
  };
  env.upload_dispatched_closure_scope(frag_value, frag_f);
  let (frag_reads, frag_writes) =
    frag_f.effects().gpu_read_and_written_globals();
  let frag_f_name = frag_f
    .abstract_ancestor
    .as_ref()
    .unwrap()
    .read()
    .unwrap()
    .name
    .clone();
  reads.extend(frag_reads);
  reads.extend(draw.names.iter().flatten().cloned());
  writes.extend(frag_writes);
  let count = |position: usize| match &args[position].0 {
    Value::Prim(Primitive::U32(count)) => *count,
    _ => panic!("a draw count that isn't a u32"),
  };
  let key = |position: Option<usize>| {
    let name = draw.names[position?].as_ref()?;
    let (binding, ..) = env
      .binding_vars
      .iter()
      .find(|(_, binding_name, ..)| binding_name == name)
      .expect("a draw data array without a GPU binding");
    Some((binding.group, binding.binding))
  };
  let positions = draw.positions;
  let geometry = DrawGeometry {
    count: count(
      positions
        .indices
        .or(positions.vertices)
        .expect("a draw without a vertex or index count"),
    ),
    instance_count: positions.instances.map_or(1, count),
    indices: key(positions.indices),
    vertex_data: key(positions.vertices),
    instance_data: key(positions.instances),
  };
  env.setup_gpu_if_needed();
  let mut pre_upload = env.collect_dirty_uploads(&reads);
  let (render_target, target_uploads) = env.prepare_render_target();
  pre_upload.extend(target_uploads);
  env.io.record_draw(
    env.gpu_entry_id(&vert_f_name),
    env.gpu_entry_id(&frag_f_name),
    &vert_f_name,
    &frag_f_name,
    geometry,
    pre_upload,
    env.render_settings,
    render_target,
  )?;
  env.mark_gpu_written(&writes);
  Ok(Value::Unit)
}

/// Makes the texture global `target` names the render target.
fn set_render_target<IO: IOManager>(
  env: &mut EvaluationEnvironment<IO>,
  target: &Exp<ExpTypeInfo>,
) -> Value {
  let ExpKind::Name(name) = &target.kind else {
    panic!("set-render-target argument must be a texture global")
  };
  let gb = env
    .binding_vars
    .iter()
    .find(|(_, binding_name, _, _)| binding_name == name)
    .map(|(gb, _, _, _)| *gb)
    .expect("set-render-target argument isn't a texture binding");
  env.current_render_target = Some(gb);
  Value::Unit
}

/// The value `(Sampler filter address)` makes. Kept out of
/// `apply_builtin_fn` so its locals don't grow that function's stack frame.
/// The render-setting setters, `reset-render-settings`, and the
/// target-clearing commands. Kept out of `apply_builtin_fn`'s match so its
/// locals don't grow that function's stack frame.
/// A `send-midi-*` call: builds the message from the argument words (each
/// argument's bits, a missing one reading as 0, as in the VM's
/// `Op::SendMidi`) and sends it.
fn apply_midi_out<IO: IOManager>(
  env: &mut EvaluationEnvironment<IO>,
  name: &str,
  args: &[(Value, Type)],
) -> Result<Value, EvalException> {
  let kind = MidiOutKind::of_builtin(name, args.len()).unwrap();
  let mut words = [0u32; 3];
  for (word, (value, _)) in words.iter_mut().zip(args) {
    *word = match value {
      Value::Prim(Primitive::U32(n)) => *n,
      Value::Prim(Primitive::F32(x)) => x.to_bits(),
      other => panic!("{name}: unexpected argument {other:?}"),
    };
  }
  let message = MidiMessage::build(kind, words)
    .map_err(|e| UserspaceEvalError::Trap(Trap::Midi(e)))?;
  env.io.send_midi(message.as_bytes());
  Ok(Value::Unit)
}

fn apply_render_command<IO: IOManager>(
  env: &mut EvaluationEnvironment<IO>,
  name: &str,
  args: &[(Value, Type)],
) -> Result<Value, EvalException> {
  match name {
    "reset-render-settings" => env.render_settings = RenderSettings::default(),
    "clear-target" => {
      let Value::Struct(fields) = &args[0].0 else {
        panic!("clear-target: expected a vec4f")
      };
      let color = ["x", "y", "z", "w"].map(|f| match fields[f] {
        Value::Prim(Primitive::F32(x)) => x,
        _ => panic!("clear-target: expected a vec4f"),
      });
      env.record_clear(Some(color), Some(1.))?;
    }
    "clear-depth" => {
      let depth = match args.first() {
        Some((Value::Prim(Primitive::F32(x)), _)) => *x,
        _ => 1.,
      };
      env.record_clear(None, Some(depth))?;
    }
    _ => {
      let setting = RenderSetting::of_setter(name)
        .unwrap_or_else(|| panic!("not a render command: {name}"));
      let words: Vec<u32> = args
        .iter()
        .flat_map(|(value, ty)| render_setting_words(name, value, ty))
        .collect();
      env.render_settings.set(setting, &words);
    }
  }
  Ok(Value::Unit)
}

/// A render-setting argument as `RenderSettings::set` takes it.
fn render_setting_words(name: &str, value: &Value, ty: &Type) -> Vec<u32> {
  match (value, ty) {
    (Value::Prim(Primitive::Bool(b)), _) => vec![*b as u32],
    (Value::Enum(variant, _), Type::Enum(e)) => vec![
      e.variants
        .iter()
        .position(|v| v.name == *variant)
        .unwrap_or_else(|| panic!("{name}: unknown variant {variant}"))
        as u32,
    ],
    (Value::Struct(fields), _) => ["x", "y", "z", "w"]
      .iter()
      .map(|f| match fields[*f] {
        Value::Prim(Primitive::F32(x)) => x.to_bits(),
        _ => panic!("{name}: expected a vec4f"),
      })
      .collect(),
    (other, _) => panic!("{name}: unexpected argument {other:?}"),
  }
}

fn sampler_value(filter: &Value, address: &Value) -> Value {
  let discriminant = |value: &Value, e: AbstractEnum| -> u32 {
    let Value::Enum(variant, _) = value else {
      panic!("sampler: expected an enum argument")
    };
    e.variants
      .iter()
      .position(|v| v.name == *variant)
      .expect("sampler: unknown variant") as u32
  };
  Value::Sampler(SamplerSettings::from_discriminants(
    discriminant(filter, filter_mode_enum()),
    discriminant(address, address_mode_enum()),
  ))
}

/// Writes a video-scrub op's mutated `Video` (returned by `apply_builtin_fn`)
/// back through its `@var @ref` argument. Kept out of `eval`'s giant match so
/// its locals don't inflate that already-large stack frame (`eval` recurses
/// deeply).
fn finish_video_mutation<IO: IOManager>(
  env: &mut EvaluationEnvironment<IO>,
  ref_arg_lhs_exprs: Vec<Option<Exp<ExpTypeInfo>>>,
  mutated_video: Value,
) -> Result<(), EvalException> {
  let lhs = ref_arg_lhs_exprs
    .into_iter()
    .flatten()
    .next()
    .expect("video-frame mutation op requires a mutable-reference argument");
  write_back_through_lhs(env, lhs, mutated_video)
}

pub fn eval(
  exp: Exp<ExpTypeInfo>,
  env: &mut EvaluationEnvironment<impl IOManager>,
) -> Result<Value, EvalException> {
  // Each substantial arm runs in its own helper so the recursion pays only
  // for the arm actually executing: in debug builds a function reserves
  // stack for every arm's locals at once, and `eval` is on the stack once
  // per level of every evaluated expression.
  if matches!(exp.kind, ExpKind::Application(..)) {
    return eval_application(exp, env);
  }
  let value = match exp.kind {
    ExpKind::Wildcard => return Err(EncounteredWildcard.into()),
    ExpKind::Unit => Value::Unit,
    ExpKind::Name(name) => {
      if exp.data.is_globally_bound {
        env.check_global_readable(&name);
      }
      env.lookup(&name)?.clone()
    }
    ExpKind::NumberLiteral(number) => match exp.data.kind.unwrap_known() {
      Type::F32 => Primitive::F32(match number {
        Number::Int(i) => i as f32,
        Number::Float(f) => f as f32,
      }),
      Type::I32 => Primitive::I32(match number {
        Number::Int(i) => i as i32,
        Number::Float(_) => return Err(FloatInIntLiteral.into()),
      }),
      Type::U32 => Primitive::U32(match number {
        Number::Int(i) => i as u32,
        Number::Float(_) => return Err(FloatInIntLiteral.into()),
      }),
      _ => return Err(InvalidNumberLiteralType.into()),
    }
    .into(),
    ExpKind::BooleanLiteral(b) => Primitive::Bool(b).into(),
    ExpKind::StringLiteral(s) => Value::String(s.to_string()),
    ExpKind::Function(arg_names, expression) => {
      Value::Fun(Function::Composite {
        arg_names: arg_names
          .iter()
          .map(|(arg_name, _)| arg_name.clone())
          .collect(),
        expression,
      })
    }
    ExpKind::Application(..) => unreachable!("dispatched above"),
    ExpKind::Access(accessor, inner) => eval_access(accessor, *inner, env)
      .map_err(|e| e.located_at(&exp.source_trace))?,
    ExpKind::Let(items, exp) => eval_let(items, *exp, env)?,
    ExpKind::Match(scrutinee, arms) => {
      return eval_match(*scrutinee, arms, env);
    }
    ExpKind::Block(exps) => exps
      .into_iter()
      .map(|exp| eval(exp, env))
      .collect::<Result<Vec<Value>, _>>()?
      .pop()
      .unwrap_or_else(|| Value::Unit),
    ExpKind::ForLoop {
      increment_variable_name,
      increment_variable_initial_value_expression,
      continue_condition_expression,
      update_expression,
      body_expression,
      ..
    } => eval_for_loop(
      increment_variable_name.0,
      *increment_variable_initial_value_expression,
      *continue_condition_expression,
      update_expression.map(|x| *x),
      *body_expression,
      env,
    )?,
    ExpKind::WhileLoop {
      condition_expression,
      body_expression,
    } => eval_while_loop(*condition_expression, *body_expression, env)?,
    ExpKind::Break => return Err(EvalException::Break),
    ExpKind::Continue => return Err(EvalException::Continue),
    ExpKind::Return(exp) => {
      return Err(EvalException::Return(eval(*exp, env)?));
    }
    ExpKind::Discard => return Err(Discard.into()),
    ExpKind::ArrayLiteral(exps) => Value::Array(
      exps
        .into_iter()
        .map(|exp| eval(exp, env))
        .collect::<Result<_, _>>()?,
    ),
    ExpKind::Uninitialized => Value::zeroed(exp.data.unwrap_known(), env)?,
  };
  Ok(closure_as_scope(value, &exp.data))
}

/// Evaluates an application, locating an error it fails with at it (see
/// `EvalError::located_at`).
fn eval_application<IO: IOManager>(
  mut exp: Exp<ExpTypeInfo>,
  env: &mut EvaluationEnvironment<IO>,
) -> Result<Value, EvalException> {
  let source_trace =
    std::mem::replace(&mut exp.source_trace, SourceTrace::empty());
  eval_unlocated_application(exp, env).map_err(|e| e.located_at(&source_trace))
}

/// Evaluates an application: a call (builtin, constructor, composite, or
/// closure) or an array lookup.
fn eval_unlocated_application<IO: IOManager>(
  exp: Exp<ExpTypeInfo>,
  env: &mut EvaluationEnvironment<IO>,
) -> Result<Value, EvalException> {
  let (_, written_global_variable_names) =
    exp.argument_writes().read_and_written_globals();
  let ExpKind::Application(f, mut args) = exp.kind else {
    unreachable!()
  };
  let value = match f.data.unwrap_known() {
    Type::Function(f_signature) => {
      // Capture per-parameter ownership before f_signature gets partially
      // moved by the abstract_ancestor pattern below. Needed at the end of
      // the Composite call path to decide which args want write-back.
      let param_ownerships: Vec<Ownership> = f_signature
        .args
        .iter()
        .map(|(v, _)| v.var_type.ownership)
        .collect();
      let name = match f.kind {
        ExpKind::Name(name) => name,
        _ => return Err(AppliedNonName.into()),
      };
      // `set-render-target` designates a texture *variable* (several can
      // hold one texture), so it's resolved by name, not by value.
      if &*name == "set-render-target" {
        return Ok(set_render_target(env, &args[0]));
      }
      if let Some(result) = eval_shared_atomic_op(env, &name, &args) {
        return result;
      }
      if let Some(result) = eval_short_circuit(env, &name, &mut args) {
        return result;
      }
      let f_arc = match f_signature.abstract_ancestor {
        Some(arc) => arc,
        None => panic!(
          "application of \"{name}\" reached the interpreter with no \
           abstract ancestor; every fully-lowered application callee must \
           carry one (closure scope constructions get the scope struct's \
           constructor attached in extract_inner_functions)"
        ),
      };
      // A struct-constructor application whose own type is a function is a
      // closure's scope construction (extract_inner_functions attaches the
      // scope struct's constructor as the callee's ancestor, and the
      // extracted inner fn as the expression type's ancestor). Evaluate the
      // struct directly and wrap it as Function::Scoped.
      if matches!(
        f_arc.read().unwrap().implementation,
        FunctionImplementationKind::StructConstructor
      ) && matches!(exp.data.kind, TypeState::Known(Type::Function(_)))
      {
        let field_names: Vec<Arc<str>> = {
          let s = env
            .structs
            .get(&name)
            .unwrap_or_else(|| panic!("unknown struct: {name}"));
          s.fields.iter().map(|f| f.name.clone()).collect()
        };
        let arg_values: Vec<Value> = args
          .into_iter()
          .map(|arg| eval(arg, env))
          .collect::<Result<_, _>>()?;
        let scope_struct =
          Value::Struct(field_names.into_iter().zip(arg_values).collect());
        if let Type::Function(outer_sig) = exp.data.unwrap_known()
          && let Some(inner_fn_arc) = outer_sig.abstract_ancestor
        {
          let inner_fn = {
            let sig = inner_fn_arc.read().unwrap();
            Function::from_abstract_signature(&sig, &sig.name.clone(), env)?
          };
          return Ok(Value::Fun(Function::Scoped {
            inner: Box::new(inner_fn),
            scope: Box::new(scope_struct),
          }));
        }
        return Ok(scope_struct);
      }
      let f =
        Function::from_abstract_signature(&*f_arc.read().unwrap(), &name, env)?;
      // For composite callees, re-derive the per-parameter ownerships
      // from the *implementation's* own function type — the same
      // signature-level source the VM's ref-arg detection uses — rather
      // than trusting the call site's signature view captured above.
      // The lowering passes that append trailing scope args are
      // supposed to keep that view aligned (and now do), but
      // bookkeeping driven by a stale view silently dropped the scope
      // write-back and leaked the binding, so the runtime prefers the
      // authoritative source (pinned by `closure_seeded_capture_read`).
      let param_ownerships: Vec<Ownership> =
        if let FunctionImplementationKind::Composite(implementation) =
          &f_arc.read().unwrap().implementation
          && let Type::Function(impl_signature) = implementation
            .read()
            .unwrap()
            .expression
            .data
            .unwrap_known()
        {
          impl_signature
            .args
            .iter()
            .map(|(v, _)| v.var_type.ownership)
            .collect()
        } else {
          param_ownerships
        };
      // The callee implementation's own parameter types — the authoritative
      // view of what each parameter expects. A closure's trailing scope
      // parameter is typed here as the scope struct even when the call site
      // types the argument as the closure's function type (as for `(m1 x)`
      // lowered to `inner_fn(x, m1)`), so it is what decides whether a
      // `Scoped` argument is unwrapped to its scope struct below. Derived in a helper
      // so its locals don't enlarge `eval`'s already-large stack frame — the
      // recurring hazard that overflows deeply-recursive programs.
      let impl_param_types = composite_impl_param_types(&f_arc);
      let arg_types: Vec<Type> =
        args.iter().map(|a| a.data.kind.unwrap_known()).collect();
      let return_type = exp.data.unwrap_known();
      let is_assignment_op = ASSIGNMENT_OPS.contains(&*name);
      let is_atomic_op = ATOMIC_MUTATION_OPS.contains(&*name);
      let accessed_expression =
        (is_assignment_op || is_atomic_op).then(|| args[0].clone());
      // GPU sync happens where it's needed, never for a callee's whole
      // static effect set: reads of GPU-bound globals sync at each read
      // (the `Name` arm; an element passed by reference is read as the
      // argument is evaluated), and only the globals this application
      // itself writes (through its mutable-reference arguments) are marked
      // CPU-written after it. Writes inside the callee are marked where
      // they happen, so a dispatch later in the callee that updates the
      // same global stays authoritative.
      // For args bound to a MUTABLE reference parameter, save a clone of
      // the callsite expression so we can write the (possibly mutated)
      // post-call value back into its source location once the call
      // returns. Owned args skip write-back, and so do immutable `@ref`
      // args: writes through them are compile errors, so their value
      // can't have changed — and writing the unchanged snapshot back
      // would clobber a mutation another argument's evaluation made to
      // the same location (a phantom write no reference performed).
      let ref_arg_lhs_exprs: Vec<Option<Exp<ExpTypeInfo>>> = args
        .iter()
        .zip(param_ownerships.iter())
        .map(|(arg, ownership)| match ownership {
          Ownership::MutableReference
          | Ownership::Pointer(_, RefMutability::Mutable) => Some(arg.clone()),
          Ownership::Owned
          | Ownership::Reference
          | Ownership::Pointer(_, RefMutability::Immutable) => None,
        })
        .collect();
      let is_array_length = &*f_arc.read().unwrap().name == "array-length";
      let draw = DrawArrays::of(&name, &args);
      let arg_values: Vec<Value> = args
        .into_iter()
        .enumerate()
        .map(|(i, arg)| {
          if let Some(draw) = &draw
            && let Some(array_name) = &draw.names[i]
          {
            return draw_array_length(env, array_name);
          }
          if is_array_length && let ExpKind::Name(array_name) = &arg.kind {
            // A length-only read: the GPU can never resize an array, so
            // this needs no readback.
            return Ok(env.lookup(array_name)?.clone());
          }
          if let Type::Function(f) = arg.data.unwrap_known()
            && let Some(f) = f.abstract_ancestor
            && let ExpKind::Name(f_name) = arg.kind
          {
            // A local binding may hold a closure value carrying captured
            // scope (Function::Scoped) — use it if present. Only rebuild
            // from the signature when the name isn't bound in the env,
            // i.e. it refers to a top-level function.
            if let Ok(value) = env.lookup(&f_name) {
              Ok(value.clone())
            } else {
              Ok(Value::Fun(Function::from_abstract_signature(
                &f.read().unwrap(),
                &f_name,
                env,
              )?))
            }
          } else {
            eval(arg, env)
          }
        })
        .collect::<Result<_, _>>()?;
      if let Some(draw) = draw {
        return eval_draw(
          env,
          &draw,
          arg_values.into_iter().zip(arg_types).collect(),
        );
      }
      let mut return_value = match f {
        Function::Builtin(name) => {
          // `progress-video-frame` / `jump-to-video-frame` take a `@var
          // @ref Video`: `apply_builtin_fn` returns the mutated `Video`,
          // which we write back through the reference and yield Unit.
          let is_video_mutation =
            matches!(&*name, "progress-video-frame" | "jump-to-video-frame");
          let result = apply_builtin_fn(
            name,
            arg_values.into_iter().zip(arg_types.into_iter()).collect(),
            return_type,
            env,
          )?;
          if is_video_mutation {
            finish_video_mutation(env, ref_arg_lhs_exprs, result)?;
            Value::Unit
          } else {
            result
          }
        }
        Function::StructConstructor(field_names) => Value::Struct(
          field_names
            .into_iter()
            .zip(arg_values.into_iter())
            .collect(),
        ),
        // A unitlike payload's argument is erased: it's the unit value.
        Function::EnumConstructor(variant_name) => Value::Enum(
          variant_name,
          arg_values.into_iter().next().unwrap_or(Value::Unit).into(),
        ),
        Function::Composite {
          arg_names,
          expression,
        } => {
          let ExpKind::Function(_, body) = expression.kind else {
            panic!()
          };
          if arg_names.len() != arg_values.len() {
            return Err(WrongArity(arg_names.len(), arg_values.len()).into());
          }
          assert_eq!(
            arg_names.len(),
            ref_arg_lhs_exprs.len(),
            "compiler bug: call-site argument bookkeeping misaligned with \
             `{name}`'s parameters — a silent zip truncation here drops \
             reference write-backs and leaks bindings"
          );
          for (i, (name, (value, ty))) in arg_names
            .iter()
            .zip(arg_values.into_iter().zip(arg_types.into_iter()))
            .enumerate()
          {
            // A closure value (Function::Scoped) arriving at a parameter
            // that expects the scope struct itself — the trailing scope arg
            // added by higher-order inlining, or a closure calling its OWN
            // inner function (`(m1 x)` lowered to `inner_fn(x, m1)`) — binds
            // the bare scope struct; write_back_through_lhs re-wraps the
            // mutated struct into the closure at the source binding. The call
            // site types this arg either as the scope struct or as the
            // closure's function type, so the decision follows the callee
            // implementation's own parameter type, which is always the scope
            // struct here — falling back to the argument's type when the
            // implementation view is unavailable (builtins, etc.).
            let expects_scope_struct = match impl_param_types.get(i) {
              Some(Some(t)) => !matches!(t, Type::Function(_)),
              _ => !matches!(ty, Type::Function(_)),
            };
            let (value, ty) = match value {
              Value::Fun(Function::Scoped { scope, .. })
                if expects_scope_struct =>
              {
                let scope_ty = match impl_param_types.get(i) {
                  Some(Some(t)) => t.clone(),
                  _ => ty,
                };
                (*scope, scope_ty)
              }
              other => (other, ty),
            };
            env.bind(name.clone(), value, ty);
          }
          let value = match eval(*body, env) {
            Ok(value) => Ok(value),
            Err(exception) => match exception {
              EvalException::Return(value) => Ok(value),
              other => Err(other.leaving_call()),
            },
          };
          // Mutable-reference write-back. For each arg bound to a
          // reference-typed parameter, pop its (possibly mutated) value
          // off the env and copy it back to wherever it came from in
          // the caller's environment, using the callsite LHS expression
          // we saved before the call. Owned args just get unbound and
          // the value dropped, same as before.
          for (name, lhs) in
            arg_names.iter().zip(ref_arg_lhs_exprs.into_iter()).rev()
          {
            let (binding_value, _) = env.unbind(name);
            if let Some(lhs_exp) = lhs {
              write_back_through_lhs(env, lhs_exp, binding_value)?;
            }
          }
          value?
        }
        Function::Scoped { inner, scope } => {
          // Call the inner function with scope prepended to args.
          let scoped_values: Vec<Value> =
            std::iter::once(*scope).chain(arg_values).collect();
          let scoped_types: Vec<Type> =
            std::iter::once(Type::Unit).chain(arg_types).collect();
          let Function::Composite {
            arg_names,
            expression,
          } = *inner
          else {
            panic!("Scoped inner must be Composite")
          };
          let ExpKind::Function(_, body) = expression.kind else {
            panic!()
          };
          if arg_names.len() != scoped_values.len() {
            return Err(
              WrongArity(arg_names.len(), scoped_values.len()).into(),
            );
          }
          for (name, (value, ty)) in arg_names
            .iter()
            .zip(scoped_values.into_iter().zip(scoped_types))
          {
            env.bind(name.clone(), value, ty);
          }
          let value = match eval(*body, env) {
            Ok(value) => Ok(value),
            Err(exception) => match exception {
              EvalException::Return(value) => Ok(value),
              other => Err(other.leaving_call()),
            },
          };
          for name in arg_names.iter() {
            let _ = env.unbind(name);
          }
          value?
        }
      };
      return_value = if is_assignment_op {
        eval_assignment_op(env, accessed_expression.unwrap(), return_value)?
      } else if is_atomic_op {
        eval_atomic_op(env, accessed_expression.unwrap(), &name, return_value)?
      } else {
        return_value
      };
      env.mark_cpu_written(&written_global_variable_names);
      return_value
    }
    Type::Array(_, inner_type) => {
      if args.len() != 1 {
        panic!();
      }
      let elem_type = inner_type.unwrap_known();
      let array = eval(*f, env)?;
      let index = index_value(&eval(args.remove(0), env)?);
      match array {
        Value::Array(array_values) => {
          array_values[checked_index(index, array_values.len())?].clone()
        }
        Value::ZeroedArray { length } => {
          checked_index(index, length)?;
          Value::zeroed(elem_type, env)?
        }
        _ => panic!(),
      }
    }
    _ => panic!(),
  };
  Ok(closure_as_scope(value, &exp.data))
}

fn eval_access<IO: IOManager>(
  accessor: Accessor,
  exp: Exp<ExpTypeInfo>,
  env: &mut EvaluationEnvironment<IO>,
) -> Result<Value, EvalException> {
  Ok({
    let exp_type = exp.data.unwrap_known();
    let value = eval(exp, env)?;
    match accessor {
      Accessor::Field(field_name) => match value {
        Value::Struct(s) => s
          .get(&field_name)
          .ok_or_else(|| NoSuchField(field_name.clone()))?
          .clone(),
        _ => return Err(AccessedFieldOnNonStruct(field_name.clone()).into()),
      },
      Accessor::Swizzle(swizzle_fields) => {
        let map = match value {
          Value::Struct(map) => map,
          _ => {
            return Err(
              AccessedFieldOnNonStruct(
                swizzle_fields
                  .iter()
                  .map(|f| f.name())
                  .fold(String::new(), |mut acc, name| {
                    acc += name;
                    acc
                  })
                  .into(),
              )
              .into(),
            );
          }
        };
        let values: Vec<Value> = swizzle_fields
          .into_iter()
          .map(|field| {
            map
              .get(match field {
                SwizzleField::X => "x",
                SwizzleField::Y => "y",
                SwizzleField::Z => "z",
                SwizzleField::W => "w",
              } as &str)
              .map(|v| v.clone())
              .ok_or_else(|| NoSuchField(field.name().into()))
          })
          .collect::<Result<Vec<Value>, _>>()?;
        Value::Struct(
          ["x", "y", "z", "w"]
            .into_iter()
            .map(|n| n.into())
            .zip(values.into_iter())
            .collect(),
        )
      }
      Accessor::ArrayIndex(exp) => {
        let index = index_value(&eval(*exp, env)?);
        match value {
          Value::Array(values) => {
            values[checked_index(index, values.len())?].clone()
          }
          Value::ZeroedArray { length } => {
            checked_index(index, length)?;
            let Type::Array(_, inner_type) = exp_type else {
              panic!()
            };
            Value::zeroed(inner_type.unwrap_known(), env)?
          }
          // Vector indexing: stored as a Struct with x/y/z/w fields.
          Value::Struct(fields) if exp_type.is_vector() => {
            let i = checked_index(index, fields.len())?;
            fields[["x", "y", "z", "w"][i]].clone()
          }
          _ => panic!(),
        }
      }
    }
  })
}

fn eval_let<IO: IOManager>(
  items: Vec<(Arc<str>, SourceTrace, VariableKind, Exp<ExpTypeInfo>)>,
  exp: Exp<ExpTypeInfo>,
  env: &mut EvaluationEnvironment<IO>,
) -> Result<Value, EvalException> {
  Ok({
    let names: Vec<Arc<str>> =
      items.iter().map(|(name, _, _, _)| name.clone()).collect();
    for (name, _, _, exp) in items {
      let ty = exp.data.kind.unwrap_known();
      let value = eval(exp, env)?;
      env.bind(name, value, ty);
    }
    let value = eval(exp, env)?;
    for name in names {
      let _ = env.unbind(&name);
    }
    value
  })
}

fn eval_match<IO: IOManager>(
  scrutinee: Exp<ExpTypeInfo>,
  arms: Vec<(Exp<ExpTypeInfo>, Exp<ExpTypeInfo>)>,
  env: &mut EvaluationEnvironment<IO>,
) -> Result<Value, EvalException> {
  let scrutinee = eval(scrutinee, env)?;
  for (match_exp, body_exp) in arms {
    if match_exp.kind == ExpKind::Wildcard {
      return eval(body_exp, env);
    }
    let enum_pattern_variant: Option<Arc<str>> = match &match_exp.kind {
      ExpKind::Application(f, _) => {
        if let Type::Function(f_sig) = f.data.unwrap_known()
          && let Some(abstract_f) = f_sig.abstract_ancestor
          && let FunctionImplementationKind::EnumConstructor(v) =
            &abstract_f.read().unwrap().implementation
        {
          Some(v.clone())
        } else {
          None
        }
      }
      _ => None,
    };
    if let Some(pattern_variant) = enum_pattern_variant {
      let ExpKind::Application(_, args) = match_exp.kind else {
        unreachable!()
      };
      if let Value::Enum(scrutinee_variant, inner_value) = &scrutinee
        && pattern_variant == *scrutinee_variant
      {
        // A unitlike payload's binding is erased (its reads are `()`).
        let Some(inner_pattern) = args.into_iter().next() else {
          return eval(body_exp, env);
        };
        let inner_ty = inner_pattern.data.kind.unwrap_known();
        let ExpKind::Name(inner_name) = inner_pattern.kind else {
          unreachable!()
        };
        env.bind(inner_name.clone(), (**inner_value).clone(), inner_ty);
        let result = eval(body_exp, env);
        let _ = env.unbind(&inner_name);
        return result;
      }
      continue;
    }
    if eval(match_exp, env)? == scrutinee {
      return eval(body_exp, env);
    }
  }
  return Err(NoMatchingArm.into());
}

fn eval_for_loop<IO: IOManager>(
  increment_variable_name: Arc<str>,
  increment_variable_initial_value_expression: Exp<ExpTypeInfo>,
  continue_condition_expression: Exp<ExpTypeInfo>,
  update_expression: Option<Exp<ExpTypeInfo>>,
  body_expression: Exp<ExpTypeInfo>,
  env: &mut EvaluationEnvironment<IO>,
) -> Result<Value, EvalException> {
  Ok({
    let initial_ty = increment_variable_initial_value_expression
      .data
      .kind
      .unwrap_known();
    let initial_value = eval(increment_variable_initial_value_expression, env)?;
    env.bind(increment_variable_name.clone(), initial_value, initial_ty);
    loop {
      let should_continue = eval(continue_condition_expression.clone(), env)?;
      match should_continue {
        Value::Prim(Primitive::Bool(b)) => {
          if !b {
            break;
          }
        }
        _ => return Err(NonBooleanLoopCondition.into()),
      }
      let mut broke = false;
      for maybe_exp in
        [Some(body_expression.clone()), update_expression.clone()]
      {
        if let Some(exp) = maybe_exp {
          match eval(exp, env) {
            Ok(_) | Err(EvalException::Continue) => {}
            Err(EvalException::Break) => {
              broke = true;
              break;
            }
            Err(e) => {
              return Err(e);
            }
          }
        }
      }
      if broke {
        break;
      }
    }
    let _ = env.unbind(&increment_variable_name);
    Value::Unit
  })
}

fn eval_while_loop<IO: IOManager>(
  condition_expression: Exp<ExpTypeInfo>,
  body_expression: Exp<ExpTypeInfo>,
  env: &mut EvaluationEnvironment<IO>,
) -> Result<Value, EvalException> {
  Ok({
    loop {
      let should_continue = eval(condition_expression.clone(), env)?;
      match should_continue {
        Value::Prim(Primitive::Bool(b)) => {
          if !b {
            break;
          }
        }
        _ => return Err(NonBooleanLoopCondition.into()),
      }
      match eval(body_expression.clone(), env) {
        Ok(_) | Err(EvalException::Continue) => {}
        Err(EvalException::Break) => break,
        Err(e) => {
          return Err(e);
        }
      }
    }
    Value::Unit
  })
}

fn run_program_with<IO: IOManager>(
  program: Program,
  entry_point_name: Option<&str>,
  io: IO,
) -> Result<(IO, bool), EvalError> {
  let entry = pick_entry_point_body(&program, entry_point_name)?;
  let mut env = EvaluationEnvironment::from_program(program, io)?;
  env.bootstrap_external_globals();
  let body = entry.bind_arguments(&mut env);
  match eval(body, &mut env) {
    Ok(_) => Ok((env.io, false)),
    Err(EvalException::ReloadRequested) => Ok((env.io, true)),
    Err(e) => Err(EvalError::from(e).described(&env.documents)),
  }
}

fn run_program_with_audio_source<IO: IOManager>(
  program: Program,
  entry_point_name: Option<&str>,
  io: IO,
  #[cfg(feature = "window")] audio_source: Option<crate::audio::AudioSource>,
  external_vars: Option<Arc<ExternalVars>>,
) -> Result<(IO, bool), EvalError> {
  let entry = pick_entry_point_body(&program, entry_point_name)?;
  let mut env = EvaluationEnvironment::build_inner(
    program,
    io,
    #[cfg(feature = "window")]
    audio_source,
    external_vars,
  )?;
  env.bootstrap_external_globals();
  let body = entry.bind_arguments(&mut env);
  match eval(body, &mut env) {
    Ok(_) => Ok((env.io, false)),
    Err(EvalException::ReloadRequested) => Ok((env.io, true)),
    Err(e) => Err(EvalError::from(e).described(&env.documents)),
  }
}

/// A `@cpu` entry point's body, and its parameter when it takes the
/// program's arguments.
struct EntryBody {
  parameter: Option<(Arc<str>, Type)>,
  body: Exp<ExpTypeInfo>,
}

impl EntryBody {
  /// The body, with its parameter (if any) bound to the program's
  /// arguments (`IOManager::arguments`).
  fn bind_arguments<IO: IOManager>(
    self,
    env: &mut EvaluationEnvironment<IO>,
  ) -> Exp<ExpTypeInfo> {
    if let Some((name, ty)) = self.parameter {
      let arguments =
        env.io.arguments().into_iter().map(Value::String).collect();
      env.bind(name, Value::Array(arguments), ty);
    }
    self.body
  }
}

/// Pick the right `@cpu` entry point function body to evaluate. Shared by
/// the audio-aware and non-audio runners.
fn pick_entry_point_body(
  program: &Program,
  entry_point_name: Option<&str>,
) -> Result<EntryBody, EvalError> {
  let mut cpu_fns = program.cpu_entry_points();
  let entry_fn = match entry_point_name {
    Some(name) => {
      let pos = cpu_fns
        .iter()
        .position(|f| &*f.read().unwrap().name == name)
        .ok_or_else(|| CpuEntryPointNotFound(name.into()))?;
      cpu_fns.remove(pos)
    }
    None => match cpu_fns.len() {
      0 => return Err(NoCpuEntryPoint.into()),
      1 => cpu_fns.remove(0),
      _ => return Err(MultipleCpuEntryPoints.into()),
    },
  };
  let FunctionImplementationKind::Composite(f) =
    &entry_fn.read().unwrap().implementation
  else {
    panic!("cpu entry point wasn't a composite function")
  };
  let f = f.read().unwrap();
  let ExpKind::Function(parameters, body) = &f.expression.kind else {
    panic!()
  };
  let parameter = parameters.first().map(|(name, _)| {
    let Type::Function(signature) = f.expression.data.unwrap_known() else {
      panic!("cpu entry point isn't a function")
    };
    (name.clone(), signature.args[0].0.var_type.unwrap_known())
  });
  Ok(EntryBody {
    parameter,
    body: *body.clone(),
  })
}

/// Which engine executes `@cpu` code. GPU orchestration (dispatch, sync
/// tracking, windowing) behaves identically in both; the bytecode VM is much
/// faster at the actual computation.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
pub enum CpuRuntime {
  TreeWalking,
  #[default]
  BytecodeVm,
}

/// Resolve the `@cpu` entry point's *name* with the same selection rules as
/// `pick_entry_point_body`.
pub(crate) fn pick_entry_point_name(
  program: &Program,
  entry_point_name: Option<&str>,
) -> Result<Arc<str>, EvalError> {
  let cpu_fns = program.cpu_entry_points();
  let entry_fn = match entry_point_name {
    Some(name) => cpu_fns
      .iter()
      .find(|f| &*f.read().unwrap().name == name)
      .ok_or_else(|| CpuEntryPointNotFound(name.into()))?,
    None => match cpu_fns.len() {
      0 => return Err(NoCpuEntryPoint.into()),
      1 => &cpu_fns[0],
      _ => return Err(MultipleCpuEntryPoints.into()),
    },
  };
  let name = entry_fn.read().unwrap().name.clone();
  Ok(name)
}

/// The bytecode-VM CPU runtime. Wraps a real `EvaluationEnvironment` — which
/// supplies all GPU-sync, upload/readback, printing, and audio machinery
/// unchanged — around a `BytecodeProgram` that executes the actual `@cpu`
/// code. Fixed-size GPU-bound globals live authoritatively in VM stack
/// slots (mirrored lazily into the env's `Value`s only when an upload needs
/// serialization); runtime-sized globals (unsized arrays, textures) live in
/// the env as `Value`s and are accessed from VM code through host ops.
pub struct VmCpuRuntime<IO: IOManager> {
  pub program: crate::vm::bytecode::BytecodeProgram,
  pub env: EvaluationEnvironment<IO>,
  /// Per-binding flag: VM slots have been written since the env's `Value`
  /// copy was last refreshed. Kept out of the hot path — set only by
  /// compiler-inserted `MarkCpuWritten` host ops.
  pub(crate) slots_dirty: Vec<bool>,
  function_names: Vec<Arc<str>>,
  open_window: Option<OpenWindow>,
  /// The `var`s a reload carries over (none for a precompiled program,
  /// which is never reloaded).
  pub(crate) manifest: StateManifest,
  /// State from the program this one replaces, adopted when the entry
  /// starts (see `crate::preserve`).
  pending_state: Option<PreservedState>,
  /// The suspended activity and host-binding index of a readback the run
  /// is waiting on (see `HostSuspendReason::GpuReadback`).
  awaiting_readback: Option<(Activity, u16)>,
  /// Identifies this runtime to the handles of its `@external` functions
  /// (see `crate::external_functions`).
  pub(crate) id: u64,
  /// The runtime error that stopped the `@external` functions' calls.
  pub(crate) calls_stopped: Option<EvalError>,
}

struct VmHostView<'a, IO: IOManager> {
  env: &'a mut EvaluationEnvironment<IO>,
  slots_dirty: &'a mut Vec<bool>,
}

impl<IO: IOManager> crate::vm::bytecode::VmHost for VmHostView<'_, IO> {
  type Error = EvalError;
  fn send_midi(&mut self, message: MidiMessage) {
    self.env.io.send_midi(message.as_bytes());
  }
  fn reset_audio_time(&mut self) {
    self.env.io.reset_audio_time();
  }
  fn input_sample_rate(&mut self) -> f32 {
    self.env.io.input_sample_rate()
  }
  fn output_sample_rate(&mut self) -> f32 {
    self.env.io.output_sample_rate(self.env.audio_settings)
  }
  fn unix_time(&mut self) -> Option<UnixInstant> {
    self.env.io.unix_time()
  }
  fn host_call(
    &mut self,
    op: &crate::vm::bytecode::HostOp,
    stack: &mut [u32],
    dyn_memory: &mut [crate::vm::bytecode::DynMemory],
    heap: &mut Vec<Option<Arc<HeapCell>>>,
    heap_free: &mut Vec<u32>,
    shared: crate::vm::bytecode::SharedStateParts<'_>,
    code: &crate::vm::bytecode::Code,
  ) -> Result<Option<crate::vm::bytecode::HostSuspendReason>, EvalError> {
    vm_host_call(
      self.env,
      self.slots_dirty,
      op,
      stack,
      dyn_memory,
      heap,
      heap_free,
      shared,
      code,
    )
  }
}

/// Builds a `Video` struct value (`_source`/`_frame`/`_length`) — the opaque
/// handle returned by `load-video`.
fn make_video_value(source: u32, frame: u32, length: u32) -> Value {
  Value::Struct(
    [
      ("_source".into(), Value::Prim(Primitive::U32(source))),
      ("_frame".into(), Value::Prim(Primitive::U32(frame))),
      ("_length".into(), Value::Prim(Primitive::U32(length))),
    ]
    .into_iter()
    .collect(),
  )
}

/// Reads the `(_source, _frame)` pair out of a `Video` struct value.
fn video_source_and_frame(video: &Value) -> (u32, u32) {
  let Value::Struct(fields) = video else {
    panic!("expected Video argument")
  };
  let Value::Prim(Primitive::U32(source)) = fields["_source"] else {
    panic!("malformed Video")
  };
  let Value::Prim(Primitive::U32(frame)) = fields["_frame"] else {
    panic!("malformed Video")
  };
  (source, frame)
}

/// `path` joined onto `directory`, unless it's absolute: what
/// `(resolve-path directory path)` computes.
fn resolve_path(directory: &str, path: &str) -> String {
  Path::new(directory)
    .join(path)
    .to_string_lossy()
    .into_owned()
}

/// Loads an image file into a `Value::Texture` (the path is absolute: the
/// module resolver resolves file builtins' paths). Shared by the `load-image` builtin and the VM
/// runtime's `AssignTextureFromImage` host op.
fn load_image_value(path: &str) -> Result<Value, EvalError> {
  let resolved = PathBuf::from(path);
  let img = image::open(&resolved)
    .map_err(|e| {
      UserspaceEvalError::RuntimeError(format!(
        "load-image: failed to open \"{path}\": {e}"
      ))
    })?
    .into_rgba8();
  let (width, height) = img.dimensions();
  Ok(Value::Texture(TextureValue::new(
    width,
    height,
    TextureInit::Pixels(img.into_raw()),
  )))
}

/// Writes RGBA8 pixels to `path` as a PNG (always PNG, whatever the
/// extension), creating missing parent directories. Shared by
/// the `save-png` builtin's tree-walker arm and the VM runtime's `SavePng`
/// host op.
fn save_png_file(
  path: &str,
  width: u32,
  height: u32,
  data: &[u8],
) -> Result<(), EvalError> {
  let resolved = PathBuf::from(path);
  if let Some(parent) = resolved.parent()
    && !parent.as_os_str().is_empty()
  {
    std::fs::create_dir_all(parent).map_err(|e| {
      UserspaceEvalError::RuntimeError(format!(
        "save-png: failed to create directory for \"{path}\": {e}"
      ))
    })?;
  }
  let img = image::RgbaImage::from_raw(width, height, data.to_vec())
    .expect("texture data length doesn't match its dimensions");
  img
    .save_with_format(&resolved, image::ImageFormat::Png)
    .map_err(|e| {
      UserspaceEvalError::RuntimeError(format!(
        "save-png: failed to write \"{path}\": {e}"
      ))
    })?;
  Ok(())
}

/// Loads a `.wav` file as mono f32 samples at the file's native sample
/// rate (multi-channel files are mixed down by averaging). Shared by the `load-wav` builtin's
/// tree-walker arm and the VM runtime's `LoadWav` host op.
fn load_wav_samples(path: &str) -> Result<Vec<f32>, EvalError> {
  let resolved = PathBuf::from(path);
  let wav_error = |e: hound::Error| {
    EvalError::from(UserspaceEvalError::RuntimeError(format!(
      "load-wav: failed to read \"{path}\": {e}"
    )))
  };
  let mut reader = hound::WavReader::open(&resolved).map_err(wav_error)?;
  let spec = reader.spec();
  let channels = (spec.channels as usize).max(1);
  let interleaved: Vec<f32> = match spec.sample_format {
    hound::SampleFormat::Float => reader
      .samples::<f32>()
      .collect::<Result<_, _>>()
      .map_err(wav_error)?,
    hound::SampleFormat::Int => {
      let scale = (1i64 << (spec.bits_per_sample - 1)) as f32;
      reader
        .samples::<i32>()
        .map(|s| s.map(|v| v as f32 / scale))
        .collect::<Result<_, _>>()
        .map_err(wav_error)?
    }
  };
  Ok(
    interleaved
      .chunks(channels)
      .map(|frame| frame.iter().sum::<f32>() / channels as f32)
      .collect(),
  )
}

/// Reads a `.wav` file's sample rate (Hz) without decoding its samples.
/// Shared by the `get-wav-sample-rate` builtin's tree-walker arm and the VM
/// runtime's `GetWavSampleRate` host op.
fn load_wav_sample_rate(path: &str) -> Result<u32, EvalError> {
  let resolved = PathBuf::from(path);
  let reader = hound::WavReader::open(&resolved).map_err(|e| {
    EvalError::from(UserspaceEvalError::RuntimeError(format!(
      "get-wav-sample-rate: failed to read \"{path}\": {e}"
    )))
  })?;
  Ok(reader.spec().sample_rate)
}

/// Loads a `.wav` file's raw integer samples over their natural range (no
/// normalization — 16-bit files yield [-32768, 32767]), averaging
/// multi-channel frames to mono like `load_wav_samples`. Float-format files
/// are scaled to the 16-bit integer range. Shared by the `load-wav-raw`
/// builtin's tree-walker arm and the VM runtime's `LoadWavRaw` host op.
fn load_wav_samples_raw(path: &str) -> Result<Vec<i32>, EvalError> {
  let resolved = PathBuf::from(path);
  let wav_error = |e: hound::Error| {
    EvalError::from(UserspaceEvalError::RuntimeError(format!(
      "load-wav-raw: failed to read \"{path}\": {e}"
    )))
  };
  let mut reader = hound::WavReader::open(&resolved).map_err(wav_error)?;
  let spec = reader.spec();
  let channels = (spec.channels as usize).max(1);
  let interleaved: Vec<i32> = match spec.sample_format {
    hound::SampleFormat::Int => reader
      .samples::<i32>()
      .collect::<Result<_, _>>()
      .map_err(wav_error)?,
    hound::SampleFormat::Float => reader
      .samples::<f32>()
      .map(|s| s.map(|v| (v * 32768.0).round() as i32))
      .collect::<Result<_, _>>()
      .map_err(wav_error)?,
  };
  Ok(
    interleaved
      .chunks(channels)
      .map(|frame| {
        (frame.iter().map(|&s| s as i64).sum::<i64>() / channels as i64) as i32
      })
      .collect(),
  )
}

/// Writes mono `f32` samples (nominally [-1, 1]) to `path` as a 16-bit PCM
/// WAV at `sample_rate` Hz. Samples are scaled by 32768 and clamped to the
/// `i16` range — the inverse of `load_wav_samples`' divide-by-32768, so
/// representable values (e.g. 0.5, 0.25) round-trip exactly, and
/// out-of-range inputs clip rather than wrap. Creates missing parent
/// directories, like `save_png_file`. Shared by the `save-wav` builtin's tree-walker arm and
/// the VM runtime's `SaveWav` host op.
fn save_wav_file(
  path: &str,
  samples: &[f32],
  sample_rate: f32,
) -> Result<(), EvalError> {
  let resolved = PathBuf::from(path);
  if let Some(parent) = resolved.parent()
    && !parent.as_os_str().is_empty()
  {
    std::fs::create_dir_all(parent).map_err(|e| {
      UserspaceEvalError::RuntimeError(format!(
        "save-wav: failed to create directory for \"{path}\": {e}"
      ))
    })?;
  }
  let spec = hound::WavSpec {
    channels: 1,
    sample_rate: sample_rate.round().max(1.0) as u32,
    bits_per_sample: 16,
    sample_format: hound::SampleFormat::Int,
  };
  let write_error = |e: hound::Error| {
    EvalError::from(UserspaceEvalError::RuntimeError(format!(
      "save-wav: failed to write \"{path}\": {e}"
    )))
  };
  let mut writer =
    hound::WavWriter::create(&resolved, spec).map_err(&write_error)?;
  for &sample in samples {
    let quantized = (sample * 32768.0).round().clamp(-32768.0, 32767.0) as i16;
    writer.write_sample(quantized).map_err(&write_error)?;
  }
  writer.finalize().map_err(&write_error)?;
  Ok(())
}

/// A tree-walker `[u32]` value's words.
fn u32_words_from_value(value: Value) -> Vec<u32> {
  match value {
    Value::Array(elements) => elements
      .into_iter()
      .map(|v| {
        let Value::Prim(Primitive::U32(word)) = v else {
          panic!("expected a u32 array")
        };
        word
      })
      .collect(),
    Value::ZeroedArray { length } => vec![0; length],
    Value::Uninitialized => vec![],
    _ => panic!("expected a u32 array"),
  }
}

/// Extracts a runtime `[f32]` value (`Array` of `f32` prims, or a lazily
/// `ZeroedArray`) into a flat `Vec<f32>` for `save-wav`.
fn f32_samples_from_value(value: Value) -> Vec<f32> {
  match value {
    Value::Array(elements) => elements
      .into_iter()
      .map(|v| {
        let Value::Prim(Primitive::F32(f)) = v else {
          panic!("save-wav: expected an f32 array")
        };
        f
      })
      .collect(),
    Value::ZeroedArray { length } => vec![0.0; length],
    _ => panic!("save-wav: expected an f32 array"),
  }
}

/// Reads a VM `[f32]` heap value (the id in `slot`) into a flat `Vec<f32>`
/// for the `SaveWav` host op. `[f32]` is flat, so its cell is `Words` (f32
/// bits, stride 1) or a lazily-`Zeroed` run.
fn vm_heap_f32_samples(heap: &[Option<Arc<HeapCell>>], id: u32) -> Vec<f32> {
  vm_heap_words(heap, id)
    .into_iter()
    .map(f32::from_bits)
    .collect()
}

/// The words of a VM runtime-sized array of one-word elements (the heap id
/// `id`; 0, the empty array, has none).
fn vm_heap_words(heap: &[Option<Arc<HeapCell>>], id: u32) -> Vec<u32> {
  match heap_index(id).and_then(|i| heap[i].as_ref()) {
    Some(cell) => match &cell.memory {
      DynMemory::Words(words) => words.to_vec(),
      DynMemory::Zeroed { elements } => vec![0; *elements as usize],
      DynMemory::Cells(_) => vec![],
    },
    None => vec![],
  }
}

/// Number of u32 words a type occupies in the VM's flat layout.
pub(crate) fn vm_words_of(t: &Type) -> usize {
  t.flat_data_size_in_u32s(&crate::compiler::error::SourceTrace::empty())
    .unwrap() as usize
}

/// Flattens a global's `Value` into the VM word layout used by shared
/// snapshots — arrays element-by-element (a `ZeroedArray` materializes as
/// zero words), everything else via `to_vm_words`.
pub(crate) fn value_to_shared_words(value: &Value, ty: &Type) -> Vec<u32> {
  if crate::vm::shared_sync::needs_wire_encoding(ty) {
    // A heap-embedding shared value (a dyn array of heap elements, or a
    // slot-backed struct/enum/fixed-array embedding one): the serialized
    // wire format. `encode_value_wire` handles both — a top-level dyn
    // array is count-prefixed, a struct/enum walked field-by-field — and
    // must produce bytes identical to the VM's `serialize_flat_value` /
    // `serialize_dyn_memory`, since either runtime can sit on either side.
    let mut out = Vec::new();
    encode_value_wire(value, ty, &mut out);
    return out;
  }
  if let Type::Array(_, element_type) = ty {
    let element_type = element_type.kind.unwrap_known();
    let stride = vm_words_of(&element_type).max(1);
    match value {
      Value::ZeroedArray { length } => vec![0u32; length * stride],
      Value::Array(items) => items
        .iter()
        .flat_map(|item| item.to_vm_words(&element_type))
        .collect(),
      other => panic!("can't publish {other:?} as a shared array"),
    }
  } else {
    value.to_vm_words(ty)
  }
}

/// The reverse of `value_to_shared_words`.
pub(crate) fn shared_words_to_value(words: &[u32], ty: &Type) -> Value {
  if crate::vm::shared_sync::needs_wire_encoding(ty) {
    let mut pos = 0usize;
    return decode_value_wire(ty, words, &mut pos);
  }
  if let Type::Array(_, element_type) = ty {
    let element_type = element_type.kind.unwrap_known();
    let stride = vm_words_of(&element_type).max(1);
    Value::Array(
      words
        .chunks(stride)
        .map(|chunk| Value::from_vm_words(&element_type, chunk))
        .collect(),
    )
  } else {
    Value::from_vm_words(ty, words)
  }
}

/// The shared words of a zero-initialized value of `ty`, a wire-encoded
/// var's value before anything publishes it.
pub(crate) fn zero_shared_words(ty: &Type) -> Vec<u32> {
  let mut out = Vec::new();
  encode_zero_wire(ty, &mut out);
  out
}

/// One value of the shared wire encoding (see vm/shared_sync.rs for the
/// format): flat subvalues as raw VM words, heap values count-prefixed
/// and inlined, aggregates field-by-field, heap-involving enums as
/// discriminant + exact-variant payload (self-delimiting, unpadded).
fn encode_value_wire(value: &Value, t: &Type, out: &mut Vec<u32>) {
  // A closure is encoded as its scope data, like `to_vm_words`.
  if let Some(data) = t.closure_data_type() {
    return encode_value_wire(value.closure_data(), &data, out);
  }
  if !involves_heap_values(t) {
    if matches!(value, Value::Uninitialized) {
      out.extend(std::iter::repeat(0).take(vm_words_of(t)));
    } else {
      out.extend(value.to_vm_words(t));
    }
    return;
  }
  match (value, t) {
    (Value::String(s), Type::String) => {
      let words = string_to_words(s);
      out.push(words.len() as u32);
      out.extend(words);
    }
    (Value::Uninitialized, Type::String) => out.push(0),
    (value, Type::Array(Some(ConcreteArraySize::Unsized), element_type)) => {
      let element_type = element_type.kind.unwrap_known();
      match value {
        Value::Array(items) => {
          out.push(items.len() as u32);
          for item in items {
            encode_value_wire(item, &element_type, out);
          }
        }
        Value::ZeroedArray { length } => {
          out.push(*length as u32);
          for _ in 0..*length {
            encode_zero_wire(&element_type, out);
          }
        }
        Value::Uninitialized => out.push(0),
        other => panic!("can't encode {other:?} as a shared array"),
      }
    }
    (Value::Struct(fields), Type::Struct(s)) => {
      for field in s.fields.iter() {
        let field_type = field.field_type.kind.unwrap_known();
        encode_value_wire(&fields[&field.name], &field_type, out);
      }
    }
    (Value::Enum(variant, inner), Type::Enum(e)) => {
      let discriminant = e
        .variants
        .iter()
        .position(|v| v.name == *variant)
        .expect("enum variant not found") as u32;
      out.push(discriminant);
      let inner_type = e.variants[discriminant as usize]
        .inner_type
        .kind
        .unwrap_known();
      if inner_type != Type::Unit {
        encode_value_wire(inner, &inner_type, out);
      }
    }
    (Value::Array(items), Type::Array(Some(_), element_type)) => {
      let element_type = element_type.kind.unwrap_known();
      for item in items {
        encode_value_wire(item, &element_type, out);
      }
    }
    (value, t) => {
      panic!("can't encode {value:?} as shared wire value of type {t:?}")
    }
  }
}

/// The wire encoding of a zero-initialized value of `t` — matching what
/// the VM serializes for `DynMemory::Zeroed` elements (flat zeros;
/// heap-value fields as the empty count; enums as variant 0's zero
/// payload).
fn encode_zero_wire(t: &Type, out: &mut Vec<u32>) {
  if let Some(data) = t.closure_data_type() {
    return encode_zero_wire(&data, out);
  }
  if !involves_heap_values(t) {
    out.extend(std::iter::repeat(0).take(vm_words_of(t)));
    return;
  }
  match t {
    Type::String | Type::Array(Some(ConcreteArraySize::Unsized), _) => {
      out.push(0)
    }
    Type::Struct(s) => {
      for field in s.fields.iter() {
        encode_zero_wire(&field.field_type.kind.unwrap_known(), out);
      }
    }
    Type::Enum(e) => {
      out.push(0);
      let inner_type = e.variants[0].inner_type.kind.unwrap_known();
      if inner_type != Type::Unit {
        encode_zero_wire(&inner_type, out);
      }
    }
    Type::Array(Some(size), element_type) => {
      let count = size
        .as_literal()
        .expect("non-literal fixed-array size in shared value");
      let element_type = element_type.kind.unwrap_known();
      for _ in 0..count {
        encode_zero_wire(&element_type, out);
      }
    }
    _ => panic!("unsupported type in shared wire encoding: {t:?}"),
  }
}

/// The reverse of `encode_value_wire`, advancing `pos` through `words`.
fn decode_value_wire(t: &Type, words: &[u32], pos: &mut usize) -> Value {
  // A closure decodes as its scope data, like `from_vm_words`.
  if let Some(data) = t.closure_data_type() {
    return decode_value_wire(&data, words, pos);
  }
  if !involves_heap_values(t) {
    let n = vm_words_of(t);
    let value = Value::from_vm_words(t, &words[*pos..*pos + n]);
    *pos += n;
    return value;
  }
  match t {
    Type::String => {
      let count = words[*pos] as usize;
      *pos += 1;
      let s = words_to_string(&words[*pos..*pos + count]);
      *pos += count;
      Value::String(s)
    }
    Type::Array(Some(ConcreteArraySize::Unsized), element_type) => {
      let element_type = element_type.kind.unwrap_known();
      let count = words[*pos] as usize;
      *pos += 1;
      Value::Array(
        (0..count)
          .map(|_| decode_value_wire(&element_type, words, pos))
          .collect(),
      )
    }
    Type::Struct(s) => {
      let mut map = HashMap::new();
      for field in s.fields.iter() {
        let field_type = field.field_type.kind.unwrap_known();
        map.insert(
          field.name.clone(),
          decode_value_wire(&field_type, words, pos),
        );
      }
      Value::Struct(map)
    }
    Type::Enum(e) => {
      let discriminant = words[*pos] as usize;
      *pos += 1;
      let variant = &e.variants[discriminant];
      let inner_type = variant.inner_type.kind.unwrap_known();
      let inner = if inner_type == Type::Unit {
        Value::Unit
      } else {
        decode_value_wire(&inner_type, words, pos)
      };
      Value::Enum(variant.name.clone(), Box::new(inner))
    }
    Type::Array(Some(size), element_type) => {
      let count = size
        .as_literal()
        .expect("non-literal fixed-array size in shared value");
      let element_type = element_type.kind.unwrap_known();
      Value::Array(
        (0..count)
          .map(|_| decode_value_wire(&element_type, words, pos))
          .collect(),
      )
    }
    _ => panic!("unsupported type in shared wire encoding: {t:?}"),
  }
}

/// Decodes one heap cell (a runtime-sized array or String payload) into a
/// `Value`. `Cells` children are self-contained `Arc`s, so no heap table
/// is needed — this covers every embedded (container-element) shape.
fn value_from_heap_cell(
  t: &Type,
  cell: Option<&Arc<HeapCell>>,
  heap: &[Option<Arc<HeapCell>>],
) -> Value {
  match t {
    Type::String => Value::String(match cell {
      Some(c) => match &c.memory {
        DynMemory::Words(words) => words_to_string(words),
        _ => String::new(),
      },
      None => String::new(),
    }),
    Type::Array(Some(ConcreteArraySize::Unsized), element_type) => {
      let element_type = element_type.kind.unwrap_known();
      let Some(c) = cell else {
        return Value::Array(vec![]);
      };
      match &c.memory {
        DynMemory::Zeroed { elements } => Value::ZeroedArray {
          length: *elements as usize,
        },
        DynMemory::Words(words) => {
          let stride = (vm_stack_size(&element_type) as usize).max(1);
          Value::Array(
            words
              .chunks(stride)
              .map(|chunk| value_from_vm_words_heap(&element_type, chunk, heap))
              .collect(),
          )
        }
        DynMemory::Cells(children) => Value::Array(
          children
            .iter()
            .map(|child| {
              value_from_heap_cell(&element_type, child.as_ref(), heap)
            })
            .collect(),
        ),
      }
    }
    other => panic!("value_from_heap_cell: unsupported cell type {other:?}"),
  }
}

/// Builds a `Value` view of a dynamic-memory array region. Only used at the
/// boundaries that genuinely need `Value`s — printing, and mirroring into
/// the env for GPU upload serialization; element accesses never build one.
fn dyn_memory_value(
  memory: &crate::vm::bytecode::DynMemory,
  ty: &Type,
  heap: &[Option<Arc<HeapCell>>],
) -> Value {
  use crate::vm::bytecode::DynMemory;
  let Type::Array(_, element_type) = ty else {
    panic!("dynamic-memory binding isn't an array")
  };
  let element_type = element_type.kind.unwrap_known();
  match memory {
    DynMemory::Zeroed { elements } => Value::ZeroedArray {
      length: *elements as usize,
    },
    DynMemory::Words(words) => {
      let stride = (vm_stack_size(&element_type) as usize).max(1);
      Value::Array(
        words
          .chunks(stride)
          .map(|chunk| value_from_vm_words_heap(&element_type, chunk, heap))
          .collect(),
      )
    }
    DynMemory::Cells(children) => Value::Array(
      children
        .iter()
        .map(|child| value_from_heap_cell(&element_type, child.as_ref(), heap))
        .collect(),
    ),
  }
}

/// The reverse of `dyn_memory_value`: flattens an env-side array `Value`
/// (e.g. a fresh GPU readback) into dynamic-memory words.
fn value_into_dyn_memory(
  value: &Value,
  ty: &Type,
) -> crate::vm::bytecode::DynMemory {
  use crate::vm::bytecode::DynMemory;
  let Type::Array(_, element_type) = ty else {
    panic!("dynamic-memory binding isn't an array")
  };
  let element_type = element_type.kind.unwrap_known();
  match value {
    Value::ZeroedArray { length } => DynMemory::Zeroed {
      elements: *length as u32,
    },
    Value::Uninitialized => DynMemory::Zeroed { elements: 0 },
    Value::Array(items) => DynMemory::Words(
      items
        .iter()
        .flat_map(|item| item.to_vm_words(&element_type))
        .collect(),
    ),
    other => panic!("can't store {other:?} in dynamic array memory"),
  }
}

/// Refresh the env's `Value` copies of slot-backed bindings from VM stack
/// slots, for any binding in `bindings` whose slots are dirty. Called before
/// upload serialization so `collect_dirty_uploads` sees current data.
fn refresh_dirty_slots<IO: IOManager>(
  env: &mut EvaluationEnvironment<IO>,
  slots_dirty: &mut [bool],
  bindings: &[u16],
  stack: &[u32],
  dyn_memory: &[crate::vm::bytecode::DynMemory],
  heap: &[Option<Arc<HeapCell>>],
  code: &crate::vm::bytecode::Code,
) {
  use crate::vm::bytecode::HostBindingStorage;
  for &index in bindings {
    if !slots_dirty[index as usize] {
      continue;
    }
    let binding = &code.host_bindings[index as usize];
    let value = match binding.storage {
      HostBindingStorage::Slots { position, size } => Value::from_vm_words(
        &binding.ty,
        &stack[position as usize..(position + size) as usize],
      ),
      HostBindingStorage::DynamicMemory { memory } => {
        dyn_memory_value(&dyn_memory[memory as usize], &binding.ty, heap)
      }
      HostBindingStorage::Dynamic => continue,
    };
    if let Some(stack_entry) = env.bindings.get_mut(&binding.name)
      && let Some(slot) = stack_entry.last_mut()
    {
      slot.0 = value;
    }
    slots_dirty[index as usize] = false;
  }
}

/// If the GPU holds the newest value of the given binding (buffer state
/// CPUOutOfDate), reads it back into the env (via `check_cpu_readable`,
/// which flushes queued GPU work first) and mirrors the fresh value into
/// the VM's authoritative storage. Shared by the `CheckGpuToCpu` host op
/// (CPU code about to read the variable) and the frame-boundary shared
/// publish (main proxying GPU writes to other threads).
pub(crate) fn readback_binding_into_vm<IO: IOManager>(
  env: &mut EvaluationEnvironment<IO>,
  slots_dirty: &mut [bool],
  shared_dirty: &mut [bool],
  binding: u16,
  stack: &mut [u32],
  dyn_memory: &mut [crate::vm::bytecode::DynMemory],
  code: &crate::vm::bytecode::Code,
) -> Result<(), EvalError> {
  let b = &code.host_bindings[binding as usize];
  if env.buffer_states.get(&b.name) == Some(&SharedBufferState::CPUOutOfDate) {
    env.check_cpu_readable(&[b.name.clone()]);
    mirror_readback_into_vm(
      env,
      slots_dirty,
      shared_dirty,
      binding,
      stack,
      dyn_memory,
      code,
    )?;
  }
  Ok(())
}

/// Copies a binding's freshly read-back env `Value` into the VM storage
/// where CPU code actually reads it. No-op unless the readback landed.
fn mirror_readback_into_vm<IO: IOManager>(
  env: &mut EvaluationEnvironment<IO>,
  slots_dirty: &mut [bool],
  shared_dirty: &mut [bool],
  binding: u16,
  stack: &mut [u32],
  dyn_memory: &mut [crate::vm::bytecode::DynMemory],
  code: &crate::vm::bytecode::Code,
) -> Result<(), EvalError> {
  use crate::vm::bytecode::HostBindingStorage;
  let b = &code.host_bindings[binding as usize];
  if env.buffer_states.get(&b.name) == Some(&SharedBufferState::Synced) {
    match b.storage {
      HostBindingStorage::Slots { position, size } => {
        let words = env.lookup(&b.name)?.to_vm_words(&b.ty);
        stack[position as usize..(position + size) as usize]
          .copy_from_slice(&words[..size as usize]);
        slots_dirty[binding as usize] = false;
      }
      HostBindingStorage::DynamicMemory { memory } => {
        dyn_memory[memory as usize] =
          value_into_dyn_memory(env.lookup(&b.name)?, &b.ty);
        slots_dirty[binding as usize] = false;
      }
      HostBindingStorage::Dynamic => {}
    }
    // The readback brought the GPU's write into this replica, which the
    // other threads haven't seen: publish it like any other change.
    if let Some(shared_index) =
      code.shared_vars.iter().position(|info| info.name == b.name)
    {
      shared_dirty[shared_index] = true;
    }
  }
  Ok(())
}

/// Builds a `Value` from VM stack words, dereferencing heap ids where the
/// type contains runtime-sized arrays — the heap-aware sibling of
/// `Value::from_vm_words`, needed because a dynamic-array *value* occupies
/// one stack word (a heap id) that only the heap can decode. Types with no
/// runtime-sized content delegate to `from_vm_words`, so flat values print
/// byte-identically to the tree-walking runtime.
fn value_from_vm_words_heap(
  t: &Type,
  words: &[u32],
  heap: &[Option<Arc<HeapCell>>],
) -> Value {
  if !t.involves_runtime_sized_array() && !t.involves_string() {
    return Value::from_vm_words(t, words);
  }
  match t {
    Type::String => {
      Value::String(words_to_string(heap_string_words(heap, words[0])))
    }
    Type::Array(Some(ConcreteArraySize::Unsized), element_type) => {
      let element_type = element_type.kind.unwrap_known();
      let id = words[0];
      if id == 0 {
        return Value::Array(vec![]);
      }
      let cell = heap[id as usize - 1]
        .as_ref()
        .expect("printed heap id references a freed cell");
      match &cell.memory {
        DynMemory::Zeroed { elements } => Value::ZeroedArray {
          length: *elements as usize,
        },
        DynMemory::Words(cell_words) => {
          let stride = (vm_stack_size(&element_type) as usize).max(1);
          Value::Array(
            cell_words
              .chunks(stride)
              .map(|chunk| value_from_vm_words_heap(&element_type, chunk, heap))
              .collect(),
          )
        }
        DynMemory::Cells(children) => Value::Array(
          children
            .iter()
            .map(|child| {
              value_from_heap_cell(&element_type, child.as_ref(), heap)
            })
            .collect(),
        ),
      }
    }
    Type::Array(Some(size), element_type) if size.as_literal().is_some() => {
      let count = size.as_literal().unwrap();
      let element_type = element_type.kind.unwrap_known();
      let stride = (vm_stack_size(&element_type) as usize).max(1);
      Value::Array(
        (0..count as usize)
          .map(|i| {
            value_from_vm_words_heap(
              &element_type,
              &words[i * stride..(i + 1) * stride],
              heap,
            )
          })
          .collect(),
      )
    }
    Type::Struct(s) => {
      let mut offset = 0usize;
      Value::Struct(
        s.fields
          .iter()
          .map(|field| {
            let field_type = field.field_type.unwrap_known();
            let size = vm_stack_size(&field_type) as usize;
            let value = value_from_vm_words_heap(
              &field_type,
              &words[offset..offset + size],
              heap,
            );
            offset += size;
            (field.name.clone(), value)
          })
          .collect(),
      )
    }
    Type::Enum(e) => {
      let discriminant = words[0] as usize;
      let variant = &e.variants[discriminant];
      let inner_type = variant.inner_type.kind.unwrap_known();
      let inner = if inner_type == Type::Unit {
        Value::Unit
      } else {
        let n = vm_stack_size(&inner_type) as usize;
        value_from_vm_words_heap(&inner_type, &words[1..1 + n], heap)
      };
      Value::Enum(variant.name.clone(), Box::new(inner))
    }
    other => panic!(
      "value_from_vm_words_heap: unsupported runtime-sized type {other:?}"
    ),
  }
}

fn vm_host_call<IO: IOManager>(
  env: &mut EvaluationEnvironment<IO>,
  slots_dirty: &mut Vec<bool>,
  op: &crate::vm::bytecode::HostOp,
  stack: &mut [u32],
  dyn_memory: &mut [crate::vm::bytecode::DynMemory],
  heap: &mut Vec<Option<Arc<HeapCell>>>,
  heap_free: &mut Vec<u32>,
  mut shared: crate::vm::bytecode::SharedStateParts<'_>,
  code: &crate::vm::bytecode::Code,
) -> Result<Option<crate::vm::bytecode::HostSuspendReason>, EvalError> {
  let _ = &mut shared;
  use crate::vm::bytecode::{HostBindingStorage, HostOp, HostSuspendReason};
  match op {
    HostOp::Print { slot, ty } => {
      let t = &code.host_types[*ty as usize];
      let n = vm_stack_size(t) as usize;
      let value = value_from_vm_words_heap(
        t,
        &stack[*slot as usize..*slot as usize + n],
        heap,
      );
      let formatted = value.format_for_print(t, env)?;
      env.io.println(&formatted);
    }
    HostOp::ResolvePath {
      directory_slot,
      path_slot,
      dest,
    } => {
      let joined = resolve_path(
        &words_to_string(heap_string_words(
          heap,
          stack[*directory_slot as usize],
        )),
        &words_to_string(heap_string_words(heap, stack[*path_slot as usize])),
      );
      let cell = Arc::new(HeapCell {
        memory: DynMemory::Words(string_to_words(&joined)),
        stride: 1,
      });
      release_heap_id(heap, heap_free, stack[*dest as usize]);
      stack[*dest as usize] = alloc_heap_cell(heap, heap_free, cell);
    }
    HostOp::Parse {
      text_slot,
      ty,
      dest,
      optional,
    } => {
      let text =
        words_to_string(heap_string_words(heap, stack[*text_slot as usize]));
      let t = &code.host_types[*ty as usize];
      let value = parse_value(&text, t, *optional)?;
      // The slots give up the heap values they held last time.
      let range = *dest as usize..*dest as usize + vm_stack_size(t) as usize;
      release_flat_value_ids(
        &ValueLayout::of(t),
        &stack[range.clone()],
        heap,
        heap_free,
      );
      let words = vm_words_minting(&value, t, heap, heap_free);
      stack[range].copy_from_slice(&words);
    }
    HostOp::Stringify { slot, ty, dest } => {
      let t = &code.host_types[*ty as usize];
      let n = vm_stack_size(t) as usize;
      let value = value_from_vm_words_heap(
        t,
        &stack[*slot as usize..*slot as usize + n],
        heap,
      );
      let formatted = value.string_text(t, env)?;
      let cell = Arc::new(HeapCell {
        memory: DynMemory::Words(string_to_words(&formatted)),
        stride: 1,
      });
      release_heap_id(heap, heap_free, stack[*dest as usize]);
      stack[*dest as usize] = alloc_heap_cell(heap, heap_free, cell);
    }
    HostOp::PrintBinding { binding } => {
      let b = &code.host_bindings[*binding as usize];
      let value = match b.storage {
        HostBindingStorage::DynamicMemory { memory } => {
          dyn_memory_value(&dyn_memory[memory as usize], &b.ty, heap)
        }
        _ => env.lookup(&b.name)?.clone(),
      };
      let formatted = value.format_for_print(&b.ty, env)?;
      env.io.println(&formatted);
    }
    HostOp::PrintString { string } => {
      let text = &code.host_strings[*string as usize];
      env.io.println(&written_string(text));
    }
    HostOp::PrintZeroed { len_slot, ty } => {
      let t = &code.host_types[*ty as usize];
      let value = Value::ZeroedArray {
        length: stack[*len_slot as usize] as usize,
      };
      let formatted = value.format_for_print(t, env)?;
      env.io.println(&formatted);
    }
    HostOp::CheckGpuToCpu { binding } => {
      // Textures never read back as buffers, so only a stale buffer binding
      // suspends.
      if !env.io.can_block_on_gpu()
        && !env
          .pending_readbacks(&[code.host_bindings[*binding as usize]
            .name
            .clone()])
          .is_empty()
      {
        return Ok(Some(HostSuspendReason::GpuReadback { binding: *binding }));
      }
      readback_binding_into_vm(
        env,
        slots_dirty,
        shared.dirty,
        *binding,
        stack,
        dyn_memory,
        code,
      )?;
    }
    HostOp::CopyBindingOnGpu {
      binding,
      source_slot,
    } => {
      let source = stack[usize::from(*source_slot)] as usize - 1;
      slots_dirty[usize::from(*binding)] = false;
      env.copy_binding_on_gpu(
        &code.host_bindings[usize::from(*binding)].name,
        &code.host_bindings[source].name,
      );
    }
    HostOp::MarkCpuWritten { binding } => {
      let b = &code.host_bindings[*binding as usize];
      if matches!(
        b.storage,
        HostBindingStorage::Slots { .. }
          | HostBindingStorage::DynamicMemory { .. }
      ) {
        slots_dirty[*binding as usize] = true;
      }
      let name = b.name.clone();
      env.mark_cpu_written(&[name]);
    }
    HostOp::DispatchCompute {
      entry,
      sets,
      workgroup_slot,
    } => {
      let dispatch = &code.host_dispatches[*sets as usize];
      refresh_dirty_slots(
        env,
        slots_dirty,
        &dispatch.reads,
        stack,
        dyn_memory,
        heap,
        code,
      );
      let read_names: Vec<Arc<str>> = dispatch
        .reads
        .iter()
        .map(|&i| code.host_bindings[i as usize].name.clone())
        .collect();
      let written_names: Vec<Arc<str>> = dispatch
        .writes
        .iter()
        .map(|&i| code.host_bindings[i as usize].name.clone())
        .collect();
      let ws = *workgroup_slot as usize;
      let workgroup_count = (stack[ws], stack[ws + 1], stack[ws + 2]);
      env.record_compute_dispatch(
        &code.host_strings[*entry as usize],
        workgroup_count,
        &read_names,
      )?;
      env.mark_gpu_written(&written_names);
    }
    HostOp::DispatchRender {
      vert,
      frag,
      sets,
      count_slot,
      instance_count_slot,
      indices,
      vertex_data,
      instance_data,
    } => {
      let dispatch = &code.host_dispatches[*sets as usize];
      refresh_dirty_slots(
        env,
        slots_dirty,
        &dispatch.reads,
        stack,
        dyn_memory,
        heap,
        code,
      );
      let read_names: Vec<Arc<str>> = dispatch
        .reads
        .iter()
        .map(|&i| code.host_bindings[i as usize].name.clone())
        .collect();
      let written_names: Vec<Arc<str>> = dispatch
        .writes
        .iter()
        .map(|&i| code.host_bindings[i as usize].name.clone())
        .collect();
      let gpu_key = |binding: &Option<u16>| {
        binding.map(|i| {
          let (group, binding, _) = code.host_bindings[i as usize]
            .gpu
            .expect("a draw data array without a GPU binding");
          (group, binding)
        })
      };
      let geometry = DrawGeometry {
        count: stack[*count_slot as usize],
        instance_count: stack[*instance_count_slot as usize],
        indices: gpu_key(indices),
        vertex_data: gpu_key(vertex_data),
        instance_data: gpu_key(instance_data),
      };
      env.setup_gpu_if_needed();
      let mut pre_upload = env.collect_dirty_uploads(&read_names);
      let (render_target, target_uploads) = env.prepare_render_target();
      pre_upload.extend(target_uploads);
      let vert_name = &code.host_strings[*vert as usize];
      let frag_name = &code.host_strings[*frag as usize];
      env.io.record_draw(
        env.gpu_entry_id(vert_name),
        env.gpu_entry_id(frag_name),
        vert_name,
        frag_name,
        geometry,
        pre_upload,
        env.render_settings,
        render_target,
      )?;
      env.mark_gpu_written(&written_names);
    }
    HostOp::WindowQuery { kind, dest } => {
      use crate::vm::bytecode::WindowQueryKind;
      let d = *dest as usize;
      match kind {
        WindowQueryKind::Resolution => {
          let (w, h) = env.io.window_size();
          stack[d] = w;
          stack[d + 1] = h;
        }
        WindowQueryKind::Time => stack[d] = env.io.window_time().to_bits(),
        WindowQueryKind::DeltaTime => {
          stack[d] = env.io.window_delta_time().to_bits()
        }
        WindowQueryKind::FrameIndex => stack[d] = env.io.window_frame_index(),
        WindowQueryKind::MouseCoords => {
          let (x, y) = env.io.mouse_coords();
          stack[d] = x;
          stack[d + 1] = y;
        }
        WindowQueryKind::MousePresent => {
          stack[d] = env.io.mouse_present() as u32
        }
        WindowQueryKind::MouseDown => stack[d] = env.io.mouse_down() as u32,
        WindowQueryKind::MouseJustDown => {
          stack[d] = env.io.mouse_just_down() as u32
        }
        WindowQueryKind::MouseRightDown => {
          stack[d] = env.io.mouse_right_down() as u32
        }
        WindowQueryKind::MouseRightJustDown => {
          stack[d] = env.io.mouse_right_just_down() as u32
        }
        WindowQueryKind::MouseDelta => {
          let (x, y) = env.io.mouse_delta();
          stack[d] = x.to_bits();
          stack[d + 1] = y.to_bits();
        }
        WindowQueryKind::MouseScrollDelta => {
          let (x, y) = env.io.mouse_scroll_delta();
          stack[d] = x.to_bits();
          stack[d + 1] = y.to_bits();
        }
        WindowQueryKind::MouseCaptured => {
          stack[d] = env.io.mouse_captured() as u32
        }
      }
    }
    HostOp::KeyQuery { just, key, dest } => {
      let key = &code.host_strings[*key as usize];
      stack[*dest as usize] = if *just {
        env.io.key_just_down(key)
      } else {
        env.io.key_down(key)
      } as u32;
    }
    HostOp::KeyQueryDynamic {
      just,
      key_slot,
      dest,
    } => {
      let key =
        words_to_string(heap_string_words(heap, stack[*key_slot as usize]));
      stack[*dest as usize] = if *just {
        env.io.key_just_down(&key)
      } else {
        env.io.key_down(&key)
      } as u32;
    }
    HostOp::SpawnWindow { frame_fn } => {
      return Ok(Some(HostSuspendReason::SpawnWindow {
        frame_fn: *frame_fn,
      }));
    }
    HostOp::CloseWindow => {
      env.io.record_close_window();
      return Ok(Some(HostSuspendReason::CloseWindow));
    }
    HostOp::StartAudio { entry } => {
      let entry_name = code.host_strings[*entry as usize].clone();
      #[cfg(feature = "window")]
      {
        let mut source = env.audio_source.take();
        // First call (we hold the source): activate the shared table and
        // bootstrap-publish every shared global from the VM replica, so the
        // new replica's first adopt sees the current state of everything
        // (e.g. `load-wav`ed sample buffers). From here on both threads
        // publish/adopt at their iteration boundaries — later writes on
        // either side propagate.
        if let Some(crate::audio::AudioSource::Bytecode {
          shared_table, ..
        }) = &mut source
        {
          let table = env.shared_table.clone();
          table.join(participant::AUDIO);
          // GPU-proxy pass: a shared binding whose newest value lives on
          // the GPU must be read back before the bootstrap publish, so the
          // audio replica's first adopt sees the true current state (the
          // tree-walker bootstrap gets this from `publish_shared_globals`).
          for info in code.shared_vars.iter() {
            if env.buffer_states.get(&info.name)
              != Some(&SharedBufferState::CPUOutOfDate)
            {
              continue;
            }
            if let Some(binding) =
              code.host_bindings.iter().position(|b| b.name == info.name)
            {
              readback_binding_into_vm(
                env,
                slots_dirty,
                &mut *shared.dirty,
                binding as u16,
                stack,
                dyn_memory,
                code,
              )?;
            }
          }
          crate::vm::shared_sync::publish_shared(
            stack,
            dyn_memory,
            heap,
            &mut shared,
            &code.shared_vars,
            &table,
            participant::MAIN,
            participant::AUDIO,
            |index| {
              env
                .io
                .record_shared_publish(&code.shared_vars[index as usize].name)
            },
          );
          *shared_table = Some(table);
        }
        let settings = env.start_audio_stream();
        env.io.start_audio(&entry_name, source, settings)?;
      }
      #[cfg(not(feature = "window"))]
      {
        let _ = entry_name;
        return Err(WindowFeatureNotEnabled.into());
      }
    }
    HostOp::StartListening { device_slot } => {
      let device = device_slot.map(|slot| {
        words_to_string(heap_string_words(heap, stack[slot as usize]))
      });
      let settings = env.start_audio_stream();
      env.io.start_audio_input(device.as_deref(), settings)?;
    }
    HostOp::SetAudioBatchSize { frames_slot } => {
      env.set_audio_batch_size(stack[*frames_slot as usize])?;
    }
    HostOp::SystemEntropy { dest } => {
      stack[*dest as usize] = env.io.system_entropy()?;
    }
    HostOp::SetSampleRate { rate_slot } => {
      let rate = stack[*rate_slot as usize];
      env.set_sample_rate(rate)?;
      if let Some((_, slot, _)) = code
        .globals
        .iter()
        .find(|(name, _, _)| &**name == SAMPLE_RATE_VAR)
      {
        stack[*slot as usize] = (rate as f32).to_bits();
        if let Some(index) = code
          .host_bindings
          .iter()
          .position(|binding| &*binding.name == SAMPLE_RATE_VAR)
          && let Some(flag) = slots_dirty.get_mut(index)
        {
          *flag = true;
        }
        env.mark_cpu_written(&[SAMPLE_RATE_VAR.into()]);
      }
    }
    HostOp::SendMidiSysex { data_slot } => {
      let data = match heap_index(stack[*data_slot as usize])
        .and_then(|i| heap[i].as_ref())
        .map(|cell| &cell.memory)
      {
        Some(DynMemory::Words(words)) => words.clone(),
        Some(DynMemory::Zeroed { elements }) => vec![0; *elements as usize],
        _ => vec![],
      };
      match sysex_message(&data) {
        Ok(bytes) => env.io.send_midi(&bytes),
        Err(e) => return Err(UserspaceEvalError::Trap(Trap::Midi(e)).into()),
      }
    }
    HostOp::SelectMidiOutput { name_slot } => {
      let name =
        words_to_string(heap_string_words(heap, stack[*name_slot as usize]));
      env.io.select_midi_output(&name)?;
    }
    HostOp::ListenableSources { dest } | HostOp::MidiOutputPorts { dest } => {
      // Build a `[String]` heap value: a `Cells` container whose children
      // are string cells (one codepoint per word), mirroring how the VM
      // represents any `[String]`.
      let names = match op {
        HostOp::ListenableSources { .. } => env.io.listenable_sources(),
        _ => env.io.midi_output_ports(),
      };
      let children: Vec<Option<Arc<HeapCell>>> = names
        .iter()
        .map(|name| {
          Some(Arc::new(HeapCell {
            memory: DynMemory::Words(string_to_words(name)),
            stride: 1,
          }))
        })
        .collect();
      let cell = Arc::new(HeapCell {
        memory: DynMemory::Cells(children),
        stride: 1,
      });
      release_heap_id(heap, heap_free, stack[*dest as usize]);
      stack[*dest as usize] = alloc_heap_cell(heap, heap_free, cell);
    }
    HostOp::LoadWav { path_slot, dest } => {
      let path =
        words_to_string(heap_string_words(heap, stack[*path_slot as usize]));
      let samples = load_wav_samples(&path)?;
      let cell = Arc::new(HeapCell {
        memory: DynMemory::Words(
          samples.into_iter().map(f32::to_bits).collect(),
        ),
        stride: 1,
      });
      release_heap_id(heap, heap_free, stack[*dest as usize]);
      stack[*dest as usize] = alloc_heap_cell(heap, heap_free, cell);
    }
    HostOp::LoadWords { path_slot, dest } => {
      let path =
        words_to_string(heap_string_words(heap, stack[*path_slot as usize]));
      let cell = Arc::new(HeapCell {
        memory: DynMemory::Words(load_words_file(&path)?),
        stride: 1,
      });
      release_heap_id(heap, heap_free, stack[*dest as usize]);
      stack[*dest as usize] = alloc_heap_cell(heap, heap_free, cell);
    }
    HostOp::FileSize { path_slot, dest } => {
      let path =
        words_to_string(heap_string_words(heap, stack[*path_slot as usize]));
      stack[*dest as usize] = file_size(&path)?;
    }
    HostOp::SaveWords {
      words_slot,
      path_slot,
    } => {
      let path =
        words_to_string(heap_string_words(heap, stack[*path_slot as usize]));
      save_words_file(
        &vm_heap_words(heap, stack[*words_slot as usize]),
        &path,
      )?;
    }
    HostOp::LoadText { path_slot, dest } => {
      let path =
        words_to_string(heap_string_words(heap, stack[*path_slot as usize]));
      let cell = Arc::new(HeapCell {
        memory: DynMemory::Words(string_to_words(&load_text_file(&path)?)),
        stride: 1,
      });
      release_heap_id(heap, heap_free, stack[*dest as usize]);
      stack[*dest as usize] = alloc_heap_cell(heap, heap_free, cell);
    }
    HostOp::FileExists { path_slot, dest } => {
      let path =
        words_to_string(heap_string_words(heap, stack[*path_slot as usize]));
      stack[*dest as usize] = file_exists(&path) as u32;
    }
    HostOp::SaveText {
      text_slot,
      path_slot,
    } => {
      let text =
        words_to_string(heap_string_words(heap, stack[*text_slot as usize]));
      let path =
        words_to_string(heap_string_words(heap, stack[*path_slot as usize]));
      save_text_file(&text, &path)?;
    }
    HostOp::LoadWavRaw { path_slot, dest } => {
      let path =
        words_to_string(heap_string_words(heap, stack[*path_slot as usize]));
      let samples = load_wav_samples_raw(&path)?;
      let cell = Arc::new(HeapCell {
        memory: DynMemory::Words(
          samples.into_iter().map(|s| s as u32).collect(),
        ),
        stride: 1,
      });
      release_heap_id(heap, heap_free, stack[*dest as usize]);
      stack[*dest as usize] = alloc_heap_cell(heap, heap_free, cell);
    }
    HostOp::GetWavSampleRate { path_slot, dest } => {
      let path =
        words_to_string(heap_string_words(heap, stack[*path_slot as usize]));
      let rate = load_wav_sample_rate(&path)?;
      stack[*dest as usize] = (rate as f32).to_bits();
    }
    HostOp::SaveWav {
      path_slot,
      samples_slot,
      rate_slot,
    } => {
      let path =
        words_to_string(heap_string_words(heap, stack[*path_slot as usize]));
      let samples = vm_heap_f32_samples(heap, stack[*samples_slot as usize]);
      let sample_rate = f32::from_bits(stack[*rate_slot as usize]);
      save_wav_file(&path, &samples, sample_rate)?;
    }
    HostOp::LoadVideo { path_slot, dest } => {
      let path =
        words_to_string(heap_string_words(heap, stack[*path_slot as usize]));
      let resolved = PathBuf::from(&path);
      let (source_index, info) =
        env.video.open(&resolved.to_string_lossy()).map_err(|e| {
          UserspaceEvalError::RuntimeError(format!(
            "load-video: failed to open \"{path}\": {e}"
          ))
        })?;
      stack[*dest as usize] = source_index;
      stack[*dest as usize + 1] = 0;
      stack[*dest as usize + 2] = info.frame_count;
    }
    HostOp::AssignTextureFromVideoFrame {
      binding,
      video_slot,
    } => {
      let source = stack[*video_slot as usize];
      let frame = stack[*video_slot as usize + 1];
      let decoded = env.video.decode_frame(source, frame).map_err(|e| {
        UserspaceEvalError::RuntimeError(format!(
          "get-video-frame-texture: {e}"
        ))
      })?;
      let name = code.host_bindings[*binding as usize].name.clone();
      env.assign_texture(
        &name,
        TextureValue::new(
          decoded.width,
          decoded.height,
          TextureInit::Pixels(decoded.rgba),
        ),
      );
    }
    HostOp::AssignTextureFromImage { binding, path_slot } => {
      let b = &code.host_bindings[*binding as usize];
      let path =
        words_to_string(heap_string_words(heap, stack[*path_slot as usize]));
      let Value::Texture(texture) = load_image_value(&path)? else {
        unreachable!()
      };
      let name = b.name.clone();
      env.assign_texture(&name, texture);
    }
    HostOp::CopyHostGlobal { binding, source } => {
      let value = env
        .lookup(&code.host_bindings[*source as usize].name)?
        .clone();
      let b = &code.host_bindings[*binding as usize];
      if let Some(stack_entry) = env.bindings.get_mut(&b.name)
        && let Some(slot) = stack_entry.last_mut()
      {
        slot.0 = value;
      }
    }
    HostOp::AssignSampler {
      binding,
      filter_slot,
      address_slot,
    } => {
      let b = &code.host_bindings[*binding as usize];
      let settings = SamplerSettings::from_discriminants(
        stack[*filter_slot as usize],
        stack[*address_slot as usize],
      );
      if let Some(stack_entry) = env.bindings.get_mut(&b.name)
        && let Some(slot) = stack_entry.last_mut()
      {
        slot.0 = Value::Sampler(settings);
      }
    }
    HostOp::AssignTextureBlank { binding, size_slot } => {
      let b = &code.host_bindings[*binding as usize];
      let width = stack[*size_slot as usize];
      let height = stack[*size_slot as usize + 1];
      let name = b.name.clone();
      if let Some(stack_entry) = env.bindings.get_mut(&name)
        && let Some(slot) = stack_entry.last_mut()
      {
        slot.0 =
          Value::Texture(TextureValue::new(width, height, TextureInit::Blank));
      }
    }
    HostOp::TextureDims { binding, dest } => {
      let b = &code.host_bindings[*binding as usize];
      let Value::Texture(texture) = env.lookup(&b.name)? else {
        panic!("texture-dimensions: expected Texture value")
      };
      stack[*dest as usize] = texture.width();
      stack[*dest as usize + 1] = texture.height();
    }
    HostOp::SetRenderTarget { binding } => {
      let b = &code.host_bindings[*binding as usize];
      let (group, binding, _) =
        b.gpu.expect("set-render-target on an unbound texture");
      env.current_render_target = Some(GroupAndBinding { group, binding });
    }
    HostOp::ResetRenderTarget => {
      env.current_render_target = None;
    }
    HostOp::SetRenderSetting { setting, slots } => {
      let words: Vec<u32> = slots
        .iter()
        .flat_map(|slot| {
          let slot = *slot as usize;
          &stack[slot..slot + setting.words_per_argument()]
        })
        .copied()
        .collect();
      env.render_settings.set(*setting, &words);
    }
    HostOp::ResetRenderSettings => {
      env.render_settings = RenderSettings::default();
    }
    HostOp::ClearTarget { color_slot } => {
      let c = *color_slot as usize;
      let color = [0, 1, 2, 3].map(|i| f32::from_bits(stack[c + i]));
      env.record_clear(Some(color), Some(1.))?;
    }
    HostOp::ClearDepth { value_slot } => {
      let depth =
        value_slot.map_or(1., |slot| f32::from_bits(stack[slot as usize]));
      env.record_clear(None, Some(depth))?;
    }
    HostOp::SetMouseCapture { captured } => {
      env.io.set_mouse_capture(*captured);
    }
    HostOp::SavePng { binding, path_slot } => {
      let b = &code.host_bindings[*binding as usize];
      let path =
        words_to_string(heap_string_words(heap, stack[*path_slot as usize]));
      let Value::Texture(texture) = env.lookup(&b.name)?.clone() else {
        panic!("save-png: expected Texture value")
      };
      let (width, height, data) = env.read_texture(texture.handle())?;
      save_png_file(&path, width, height, &data)?;
    }
  }
  Ok(None)
}

/// Bytecode-VM frame driver: runs the compiled frame function once per
/// frame. The frame closure's captured scope lives in the function's
/// argument slots, which persist across frames.
/// VM-runtime counterpart of `refresh_window_info_bindings`: window-info
/// bindings are fixed-size GPU-bound globals, so their authoritative values
/// live in VM stack slots. Writes the fresh words into the slots, marks the
/// binding's env mirror stale, marks it CPU-written so the next dispatch
/// uploads it, and marks it dirty when it's thread-shared (audio code reads
/// it), so the frame's end publishes it.
fn refresh_vm_window_info<IO: IOManager>(
  program: &mut crate::vm::bytecode::BytecodeProgram,
  env: &mut EvaluationEnvironment<IO>,
  slots_dirty: &mut Vec<bool>,
) {
  if env.window_info_bindings.is_empty() {
    return;
  }
  let infos = env.window_info_bindings.clone();
  for (source, name, _) in infos {
    let words = window_info_words(&source, &env.io);
    program.write_global(&name, &words);
    if let Some(index) = program
      .code
      .host_bindings
      .iter()
      .position(|binding| *binding.name == *name)
      && let Some(flag) = slots_dirty.get_mut(index)
    {
      *flag = true;
    }
    if let Some(index) = program
      .code
      .shared_vars
      .iter()
      .position(|info| *info.name == *name)
    {
      program.shared_dirty[index] = true;
    }
    env.mark_cpu_written(&[name]);
  }
}

/// VM-runtime counterpart of `refresh_midi_state`: writes the IO
/// manager's MIDI snapshot into the VM's copies of the implicit
/// `easl_midi_*` vars — stack slots for the fixed-size vars, the
/// dynamic-memory region for `easl_midi_down_notes` — marking each
/// GPU-bound one's env mirror stale and CPU-written so the next
/// dispatch uploads it (vars no shader touches have no binding and skip
/// that bookkeeping). A no-op for programs that never query MIDI and,
/// via the generation counter, on frames where no MIDI events have
/// arrived — so idle MIDI state uploads exactly once.
fn refresh_vm_midi<IO: IOManager>(
  program: &mut crate::vm::bytecode::BytecodeProgram,
  env: &mut EvaluationEnvironment<IO>,
  slots_dirty: &mut Vec<bool>,
) {
  let down_notes_region = program
    .code
    .dyn_memory_regions
    .iter()
    .find(|(name, _, _)| &**name == "easl_midi_down_notes")
    .map(|(_, region, _)| *region);
  if program.get_global_slot("easl_midi_notes").is_none()
    && program.get_global_slot("easl_midi_cc").is_none()
    && program.get_global_slot("easl_midi_pitch_bend").is_none()
    && program.get_global_slot("easl_midi_aftertouch").is_none()
    && down_notes_region.is_none()
  {
    return;
  }
  let midi = env.io.midi_state();
  if env.last_vm_midi_generation == Some(midi.generation) {
    return;
  }
  env.last_vm_midi_generation = Some(midi.generation);
  // Host-binding indices resolved up front (the writes below borrow the
  // program mutably); vars no shader touches have no binding and only
  // get their slots written.
  let host_binding_index = |name: &str| {
    program
      .code
      .host_bindings
      .iter()
      .position(|binding| &*binding.name == name)
  };
  let mut written: Vec<(Arc<str>, Option<usize>)> = vec![];
  for name in [
    "easl_midi_cc",
    "easl_midi_aftertouch",
    "easl_midi_pitch_bend",
    "easl_midi_down_notes",
    "easl_midi_notes",
  ] {
    written.push((name.into(), host_binding_index(name)));
  }
  let wrote_cc = program
    .write_global("easl_midi_cc", &midi.cc.map(f32::to_bits))
    .is_some();
  let wrote_aftertouch = program
    .write_global("easl_midi_aftertouch", &[midi.channel_aftertouch.to_bits()])
    .is_some();
  let wrote_pitch_bend = program
    .write_global("easl_midi_pitch_bend", &[midi.pitch_bend.to_bits()])
    .is_some();
  if let Some(region) = down_notes_region {
    program.dyn_memory[region as usize] = crate::vm::bytecode::DynMemory::Words(
      midi
        .down_notes
        .iter()
        .flat_map(|n| [n.note, n.velocity.to_bits(), n.aftertouch.to_bits()])
        .collect(),
    );
  }
  let wrote_notes = program
    .write_global("easl_midi_notes", &midi.note_table_words())
    .is_some();
  let wrote = [
    wrote_cc,
    wrote_aftertouch,
    wrote_pitch_bend,
    down_notes_region.is_some(),
    wrote_notes,
  ];
  let mut written_names: Vec<Arc<str>> = vec![];
  for ((name, binding_index), wrote) in written.into_iter().zip(wrote) {
    if !wrote {
      continue;
    }
    if let Some(index) = binding_index
      && let Some(flag) = slots_dirty.get_mut(index)
    {
      *flag = true;
    }
    written_names.push(name);
  }
  env.mark_cpu_written(&written_names);
}

struct VmFrameDriver<'a, IO: IOManager> {
  program: &'a mut crate::vm::bytecode::BytecodeProgram,
  env: &'a mut EvaluationEnvironment<IO>,
  slots_dirty: &'a mut Vec<bool>,
  frame_fn: usize,
}

/// Adopts newer cross-thread snapshots into the VM replica at a main-thread
/// boundary, keeping the env's GPU sync state coherent: an adopted
/// GPU-bound global means the GPU's copy is now stale (GPUOutOfDate — set
/// directly, not via `mark_cpu_written`, which would re-dirty the shared
/// flag and ping-pong the value back at the next boundary) and the env's
/// mirror `Value` is stale relative to the VM's authoritative storage
/// (`slots_dirty`). Shared by the frame driver and the entry-start
/// bootstrap.
fn vm_adopt_shared<IO: IOManager>(
  program: &mut crate::vm::bytecode::BytecodeProgram,
  env: &mut EvaluationEnvironment<IO>,
  slots_dirty: &mut Vec<bool>,
) {
  let table = env.shared_table.clone();
  if table.live_others(participant::MAIN) == 0 {
    return;
  }
  // shared index -> (name, host-binding index, GPU-bound?), resolved
  // before the adopt call so the hook can touch env state while the
  // program is mutably borrowed. Only runs once another participant
  // exists.
  let coherence: Vec<(Arc<str>, Option<(usize, bool)>)> = program
    .code
    .shared_vars
    .iter()
    .map(|info| {
      (
        info.name.clone(),
        program
          .code
          .host_bindings
          .iter()
          .position(|b| b.name == info.name)
          .map(|j| (j, program.code.host_bindings[j].gpu.is_some())),
      )
    })
    .collect();
  program.adopt_shared(&table, participant::MAIN, |index| {
    let (name, host_binding) = &coherence[index as usize];
    if let Some((j, gpu_bound)) = host_binding {
      slots_dirty[*j] = true;
      if *gpu_bound {
        env
          .buffer_states
          .insert(name.clone(), SharedBufferState::GPUOutOfDate);
      }
    }
    env.io.record_shared_adopt(name);
  });
}

/// Publishes the VM replica's dirty shared globals at a main-thread
/// boundary (plus any var whose audience intersects `force_mask`). First
/// runs the GPU-proxy pass: any *audible* shared binding whose newest
/// value lives on the GPU (CPUOutOfDate) is read back into the VM replica
/// and force-published — the GPU has no boundary of its own, so this is
/// what makes GPU writes visible to the audio thread (see
/// `publish_shared_globals` for the tree-walker equivalent).
fn vm_publish_shared<IO: IOManager>(
  program: &mut crate::vm::bytecode::BytecodeProgram,
  env: &mut EvaluationEnvironment<IO>,
  slots_dirty: &mut Vec<bool>,
  force_mask: u32,
) -> Result<(), EvalError> {
  let table = env.shared_table.clone();
  let live_others = table.live_others(participant::MAIN);
  if live_others == 0 {
    return Ok(());
  }
  for index in 0..program.code.shared_vars.len() {
    let info = &program.code.shared_vars[index];
    if info.audience & live_others == 0 {
      continue;
    }
    let name = &info.name;
    if env.buffer_states.get(name) != Some(&SharedBufferState::CPUOutOfDate) {
      continue;
    }
    let Some(binding) = program
      .code
      .host_bindings
      .iter()
      .position(|b| &b.name == name)
    else {
      continue;
    };
    readback_binding_into_vm(
      env,
      slots_dirty,
      &mut program.shared_dirty,
      binding as u16,
      &mut program.stack,
      &mut program.dyn_memory,
      &program.code,
    )?;
    program.shared_dirty[index] = true;
  }
  let shared_names: Vec<Arc<str>> = program
    .code
    .shared_vars
    .iter()
    .map(|info| info.name.clone())
    .collect();
  program.publish_shared(&table, participant::MAIN, force_mask, |index| {
    env.io.record_shared_publish(&shared_names[index as usize]);
  });
  Ok(())
}

/// Entry-start bootstrap for embedder-facing (`@external`) vars, VM side:
/// adopt anything the handle pre-seeded, so even code before the first
/// frame boundary (and frame 0's dispatches) sees the embedder's values.
/// `@external` vars live in GPU-space address spaces and so can't have
/// initializers — seeding is the embedder's job, through the handle.
/// No-op unless an external handle is live.
fn vm_bootstrap_external<IO: IOManager>(
  program: &mut crate::vm::bytecode::BytecodeProgram,
  env: &mut EvaluationEnvironment<IO>,
  slots_dirty: &mut Vec<bool>,
) -> Result<(), EvalError> {
  let table = env.shared_table.clone();
  if table.live_others(participant::MAIN) & participant::EXTERNAL == 0 {
    return Ok(());
  }
  vm_adopt_shared(program, env, slots_dirty);
  Ok(())
}

/// Starts a frame: adopts newer cross-thread snapshots, refreshes the
/// per-frame window-info and MIDI globals, and points the VM at the frame
/// function.
fn vm_begin_frame<IO: IOManager>(
  program: &mut crate::vm::bytecode::BytecodeProgram,
  env: &mut EvaluationEnvironment<IO>,
  slots_dirty: &mut Vec<bool>,
  frame_fn: usize,
) {
  vm_adopt_shared(program, env, slots_dirty);
  refresh_vm_window_info(program, env, slots_dirty);
  refresh_vm_midi(program, env, slots_dirty);
  program.prepare_to_run_function(frame_fn);
}

/// Ends a frame that finished or closed its window (either way, its writes
/// are real) by publishing them to the other threads.
fn vm_end_frame<IO: IOManager>(
  program: &mut crate::vm::bytecode::BytecodeProgram,
  env: &mut EvaluationEnvironment<IO>,
  slots_dirty: &mut Vec<bool>,
) -> Result<(), EvalError> {
  vm_publish_shared(program, env, slots_dirty, 0)
}

fn nested_spawn_window_error() -> EvalError {
  UserspaceEvalError::RuntimeError(
    "nested spawn-window is not supported".to_string(),
  )
  .into()
}

impl<IO: IOManager> FrameDriver for VmFrameDriver<'_, IO> {
  type IO = IO;
  fn io_mut(&mut self) -> &mut IO {
    &mut self.env.io
  }
  fn wgsl(&self) -> &str {
    self.env.wgsl()
  }
  fn binding_infos(&self) -> Vec<GpuBindingInfo> {
    self.env.binding_infos()
  }
  fn gpu_entries(&self) -> Vec<GpuEntryInfo> {
    self.env.gpu_entries.clone()
  }
  fn run_frame(&mut self) -> Result<(), EvalException> {
    use crate::vm::bytecode::{HostSuspendReason, RunResult};
    vm_begin_frame(self.program, self.env, self.slots_dirty, self.frame_fn);
    let mut host = VmHostView {
      env: self.env,
      slots_dirty: self.slots_dirty,
    };
    let result = match self.program.execute_with_host(&mut host) {
      Ok(RunResult::Finished) => Ok(()),
      Ok(RunResult::Suspended(HostSuspendReason::CloseWindow)) => {
        Err(EvalException::CloseWindow)
      }
      Ok(RunResult::Suspended(HostSuspendReason::SpawnWindow { .. })) => {
        Err(EvalException::Error(nested_spawn_window_error()))
      }
      Ok(RunResult::Suspended(HostSuspendReason::GpuReadback { .. })) => {
        unreachable!(
          "frame loops run by the IO manager are only used by IO managers \
           that can block on the GPU"
        )
      }
      Ok(RunResult::Trapped(trap)) => Err(EvalException::Error(
        EvalError::from(trap).located_in_vm(self.program, &self.env.documents),
      )),
      Err(e) => Err(EvalException::Error(
        e.located_in_vm(self.program, &self.env.documents),
      )),
    };
    // Publish on success and on close-window (the frame's writes are still
    // real); genuine errors abort the run, so skip the publish.
    if matches!(result, Ok(()) | Err(EvalException::CloseWindow))
      && let Err(e) = vm_end_frame(self.program, self.env, self.slots_dirty)
    {
      return Err(EvalException::Error(e));
    }
    result
  }
  fn overwrite_binding_bytes(&mut self, group: u8, binding: u8, bytes: &[u8]) {
    use crate::vm::bytecode::HostBindingStorage;
    if !self
      .env
      .overwrite_binding_from_gpu_bytes(group, binding, bytes)
    {
      return;
    }
    // The env's `Value` copy is a mirror; write through to the
    // VM-authoritative storage too (the same direction as a GPU readback).
    for (index, host_binding) in
      self.program.code.host_bindings.iter().enumerate()
    {
      let Some((g, b, _)) = host_binding.gpu else {
        continue;
      };
      if g != group || b != binding {
        continue;
      }
      let Ok(value) = self.env.lookup(&host_binding.name) else {
        continue;
      };
      match host_binding.storage {
        HostBindingStorage::Slots { position, size } => {
          let words = value.to_vm_words(&host_binding.ty);
          let n = (size as usize).min(words.len());
          self.program.stack[position as usize..position as usize + n]
            .copy_from_slice(&words[..n]);
          self.slots_dirty[index] = false;
        }
        HostBindingStorage::DynamicMemory { memory } => {
          self.program.dyn_memory[memory as usize] =
            value_into_dyn_memory(value, &host_binding.ty);
          self.slots_dirty[index] = false;
        }
        HostBindingStorage::Dynamic => {}
      }
    }
  }
}

impl<IO: IOManager> VmCpuRuntime<IO> {
  /// Builds the VM CPU runtime from an already-validated `Program`. The
  /// program is compiled twice from the same validated form: once to WGSL
  /// and what the `EvaluationEnvironment` (all GPU/host machinery) needs,
  /// and once to CPU-mode bytecode (for execution).
  pub fn new(
    program: Program,
    io: IO,
    #[cfg(feature = "window")] audio_source: Option<crate::audio::AudioSource>,
  ) -> Result<Self, EvalError> {
    Self::new_with_external(
      program,
      io,
      #[cfg(feature = "window")]
      audio_source,
      None,
    )
  }

  /// [`Self::new`] with an [`ExternalVars`] handle whose
  /// table the runtime will share with the embedder.
  pub fn new_with_external(
    program: Program,
    io: IO,
    #[cfg(feature = "window")] audio_source: Option<crate::audio::AudioSource>,
    external_vars: Option<Arc<ExternalVars>>,
  ) -> Result<Self, EvalError> {
    let spec = EnvironmentSpec::of(program.clone())?;
    let manifest = StateManifest::of(&program);
    let (vm_program, function_names) =
      program.compile_to_bytecode_program_cpu();
    Self::from_parts(
      spec,
      vm_program,
      function_names,
      manifest,
      io,
      #[cfg(feature = "window")]
      audio_source,
      external_vars,
    )
  }

  /// Builds the runtime for a precompiled program (see
  /// `crate::precompiled`), which needs no compiler.
  pub fn from_precompiled(
    precompiled: PrecompiledProgram,
    io: IO,
    external_vars: Option<Arc<ExternalVars>>,
  ) -> Result<Self, EvalError> {
    let PrecompiledProgram {
      cpu,
      cpu_function_names,
      audio,
      environment,
      ..
    } = precompiled;
    #[cfg(feature = "window")]
    let audio_source =
      audio.map(
        |(code, function_names)| crate::audio::AudioSource::Bytecode {
          program: BytecodeProgram::from_code(code),
          function_names,
          shared_table: None,
        },
      );
    #[cfg(not(feature = "window"))]
    drop(audio);
    Self::from_parts(
      environment,
      BytecodeProgram::without_initializing(cpu),
      cpu_function_names,
      StateManifest::default(),
      io,
      #[cfg(feature = "window")]
      audio_source,
      external_vars,
    )
  }

  fn from_parts(
    spec: EnvironmentSpec,
    mut vm_program: BytecodeProgram,
    function_names: Vec<Arc<str>>,
    manifest: StateManifest,
    io: IO,
    #[cfg(feature = "window")] audio_source: Option<crate::audio::AudioSource>,
    external_vars: Option<Arc<ExternalVars>>,
  ) -> Result<Self, EvalError> {
    let mut env = EvaluationEnvironment::from_precompiled(
      spec,
      io,
      #[cfg(feature = "window")]
      audio_source,
      external_vars,
    );
    vm_program.attach_shared_atomics(&env.shared_table);
    // Main's copy of the implicit `easl_sample_rate` var (see
    // `Program::extract_audio_info`) — the tree-walker env's copy is
    // seeded at env construction, but the VM reads its own slots.
    let main_sample_rate = env.io.sample_rate();
    vm_program.write_global("easl_sample_rate", &[main_sample_rate.to_bits()]);
    let mut slots_dirty = vec![false; vm_program.code.host_bindings.len()];
    // Top-level initializers, with the host: `string` and `resolve-path`
    // run as host ops. They're pure (`Program::validate_pure_initializers`),
    // so they never open a window or wait on the GPU.
    if let Some(init) = vm_program.code.init_function_index {
      use crate::vm::bytecode::RunResult;
      vm_program.prepare_to_run_function(init);
      let mut host = VmHostView {
        env: &mut env,
        slots_dirty: &mut slots_dirty,
      };
      let result = vm_program
        .execute_with_host(&mut host)
        .map_err(|e| e.located_in_vm(&vm_program, &env.documents))?;
      match result {
        RunResult::Finished => {}
        RunResult::Trapped(trap) => {
          return Err(
            EvalError::from(trap).located_in_vm(&vm_program, &env.documents),
          );
        }
        RunResult::Suspended(reason) => {
          unreachable!("a top-level initializer suspended: {reason:?}")
        }
      }
    }
    Ok(Self {
      program: vm_program,
      env,
      slots_dirty,
      function_names,
      open_window: None,
      manifest,
      pending_state: None,
      awaiting_readback: None,
      id: next_runtime_id(),
      calls_stopped: None,
    })
  }

  /// Runs the `@cpu` entry point named `entry_name` to completion,
  /// including any `spawn-window` frame loops. Returns `true` if a
  /// hot-reload was requested.
  pub fn run(&mut self, entry_name: &str) -> Result<bool, EvalError> {
    let mut state = self.start(entry_name)?;
    loop {
      match state {
        VmRunState::Finished => return Ok(false),
        VmRunState::WindowOpen => {
          let reload = IO::run_spawn_window_driver(&mut self.window_driver())?;
          if reload {
            return Ok(true);
          }
          state = self.resume_after_window()?;
        }
        VmRunState::AwaitingReadback => unreachable!(
          "IO managers that can't block on the GPU must drive the runtime \
           with `start`/`run_frame`/`complete_readback`"
        ),
      }
    }
  }

  /// [`Self::run`], carrying `preserved` (the state of the program this one
  /// replaces) into this one as its entry starts, and returning this
  /// program's state when a reload replaces it (see `crate::preserve`).
  pub fn run_preserving(
    &mut self,
    entry_name: &str,
    preserved: Option<PreservedState>,
  ) -> Result<Option<PreservedState>, EvalError> {
    self.pending_state = preserved;
    let mut state = self.start(entry_name)?;
    loop {
      match state {
        VmRunState::Finished => return Ok(None),
        VmRunState::WindowOpen => {
          let reload = IO::run_spawn_window_driver(&mut self.window_driver())?;
          if reload {
            return self.preserved_state().map(Some);
          }
          state = self.resume_after_window()?;
        }
        VmRunState::AwaitingReadback => unreachable!(
          "IO managers that can't block on the GPU must drive the runtime \
           with `start`/`run_frame`/`complete_readback`"
        ),
      }
    }
  }

  /// Adopts `state`, the state of the program this one replaces, as
  /// [`Self::start`] starts the entry: [`Self::run_preserving`]'s adoption,
  /// for hosts stepping the runtime themselves.
  pub fn adopt_on_start(&mut self, state: PreservedState) {
    self.pending_state = Some(state);
  }

  /// Runs function `function` (one taking no arguments) to completion,
  /// with the host, between frames.
  pub(crate) fn run_function(
    &mut self,
    function: usize,
  ) -> Result<(), EvalError> {
    use crate::vm::bytecode::RunResult;
    self.program.prepare_to_run_function(function);
    let mut host = VmHostView {
      env: &mut self.env,
      slots_dirty: &mut self.slots_dirty,
    };
    match self
      .program
      .execute_with_host(&mut host)
      .map_err(|e| e.located_in_vm(&self.program, &self.env.documents))?
    {
      RunResult::Finished => Ok(()),
      RunResult::Trapped(trap) => Err(
        EvalError::from(trap).located_in_vm(&self.program, &self.env.documents),
      ),
      RunResult::Suspended(reason) => {
        unreachable!("a function run between frames suspended: {reason:?}")
      }
    }
  }

  /// Begins running the `@cpu` entry point named `entry_name`, returning
  /// once it finishes, opens a window, or awaits a GPU readback. This and
  /// [`Self::run_frame`] and [`Self::complete_readback`] let hosts that own
  /// their frame loop (the browser's `requestAnimationFrame`) run programs;
  /// [`Self::run`] instead hands the loop to the IO manager.
  pub fn start(&mut self, entry_name: &str) -> Result<VmRunState, EvalError> {
    let entry_index = self
      .function_names
      .iter()
      .position(|n| &**n == entry_name)
      .ok_or_else(|| CpuEntryPointNotFound(entry_name.into()))?;
    vm_bootstrap_external(
      &mut self.program,
      &mut self.env,
      &mut self.slots_dirty,
    )?;
    if let Some(state) = self.pending_state.take() {
      self.adopt_state(state);
    }
    refresh_vm_window_info(
      &mut self.program,
      &mut self.env,
      &mut self.slots_dirty,
    );
    refresh_vm_midi(&mut self.program, &mut self.env, &mut self.slots_dirty);
    let arguments = self.env.io.arguments();
    self.program.pass_arguments(entry_index, &arguments);
    self.program.prepare_to_run_function(entry_index);
    self.execute(Activity::Entry)
  }

  /// Runs one frame of the open window. When the frame closes the window,
  /// the entry function resumes after its `spawn-window` call, and the
  /// returned state says what it did next.
  pub fn run_frame(&mut self) -> Result<VmRunState, EvalError> {
    let frame_fn = self
      .open_window
      .as_ref()
      .expect("no window is open")
      .frame_fn;
    vm_begin_frame(
      &mut self.program,
      &mut self.env,
      &mut self.slots_dirty,
      frame_fn,
    );
    self.execute(Activity::Frame)
  }

  /// The readback the run is waiting on, while it's
  /// [`VmRunState::AwaitingReadback`]. The host must execute the GPU work
  /// queued so far before reading the binding back.
  pub fn pending_readback(&self) -> Option<PendingReadback> {
    let (_, binding) = self.awaiting_readback?;
    let name = &self.program.code.host_bindings[binding as usize].name;
    self.env.pending_readbacks(&[name.clone()]).pop()
  }

  /// Supplies the bytes of the pending readback and resumes the run.
  pub fn complete_readback(
    &mut self,
    bytes: &[u8],
  ) -> Result<VmRunState, EvalError> {
    let readback = self.pending_readback().expect("no readback is pending");
    let (activity, binding) = self.awaiting_readback.take().unwrap();
    self.env.apply_readback(&readback, bytes);
    mirror_readback_into_vm(
      &mut self.env,
      &mut self.slots_dirty,
      &mut self.program.shared_dirty,
      binding,
      &mut self.program.stack,
      &mut self.program.dyn_memory,
      &self.program.code,
    )?;
    self.execute(activity)
  }

  /// The frame driver for the open window.
  fn window_driver(&mut self) -> VmFrameDriver<'_, IO> {
    let frame_fn = self
      .open_window
      .as_ref()
      .expect("no window is open")
      .frame_fn;
    VmFrameDriver {
      program: &mut self.program,
      env: &mut self.env,
      slots_dirty: &mut self.slots_dirty,
      frame_fn,
    }
  }

  /// Restores the entry function's continuation after its window closes
  /// and runs it onward.
  fn resume_after_window(&mut self) -> Result<VmRunState, EvalError> {
    let window = self.open_window.take().expect("no window is open");
    self.program.call_stack = window.continuation;
    self.execute(Activity::Entry)
  }

  /// Executes `activity` until it finishes or suspends. An opened window
  /// stashes the entry function's continuation, since each frame runs the
  /// frame function on the same call stack.
  fn execute(&mut self, activity: Activity) -> Result<VmRunState, EvalError> {
    use crate::vm::bytecode::{HostSuspendReason, RunResult};
    let mut host = VmHostView {
      env: &mut self.env,
      slots_dirty: &mut self.slots_dirty,
    };
    let result = self
      .program
      .execute_with_host(&mut host)
      .map_err(|e| e.located_in_vm(&self.program, &self.env.documents))?;
    match (activity, result) {
      (_, RunResult::Trapped(trap)) => Err(
        EvalError::from(trap).located_in_vm(&self.program, &self.env.documents),
      ),
      (_, RunResult::Suspended(HostSuspendReason::GpuReadback { binding })) => {
        self.awaiting_readback = Some((activity, binding));
        Ok(VmRunState::AwaitingReadback)
      }
      // close-window outside a window: nothing left to do.
      (
        Activity::Entry,
        RunResult::Finished
        | RunResult::Suspended(HostSuspendReason::CloseWindow),
      ) => Ok(VmRunState::Finished),
      (
        Activity::Entry,
        RunResult::Suspended(HostSuspendReason::SpawnWindow { frame_fn }),
      ) => {
        self.open_window = Some(OpenWindow {
          frame_fn: frame_fn as usize,
          continuation: std::mem::take(&mut self.program.call_stack),
        });
        Ok(VmRunState::WindowOpen)
      }
      (Activity::Frame, RunResult::Finished) => {
        vm_end_frame(&mut self.program, &mut self.env, &mut self.slots_dirty)?;
        Ok(VmRunState::WindowOpen)
      }
      (
        Activity::Frame,
        RunResult::Suspended(HostSuspendReason::CloseWindow),
      ) => {
        vm_end_frame(&mut self.program, &mut self.env, &mut self.slots_dirty)?;
        self.resume_after_window()
      }
      (
        Activity::Frame,
        RunResult::Suspended(HostSuspendReason::SpawnWindow { .. }),
      ) => Err(nested_spawn_window_error()),
    }
  }
}

/// Where a stepped [`VmCpuRuntime`] run stands.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum VmRunState {
  Finished,
  WindowOpen,
  /// Suspended until the host supplies a GPU readback; see
  /// [`VmCpuRuntime::pending_readback`].
  AwaitingReadback,
}

/// What the VM is running: the entry function, or a frame of its window.
#[derive(Debug, Clone, Copy)]
enum Activity {
  Entry,
  Frame,
}

/// A window opened by `spawn-window`: the frame function to run each frame,
/// and the entry function's continuation to resume once it closes.
struct OpenWindow {
  frame_fn: usize,
  continuation: Vec<Range<u32>>,
}

/// Runs a validated program's `@cpu` entry on the bytecode VM. The
/// counterpart of `run_program_with` for `CpuRuntime::BytecodeVm`.
fn run_program_vm_with<IO: IOManager>(
  program: Program,
  entry_point_name: Option<&str>,
  io: IO,
  #[cfg(feature = "window")] audio_source: Option<crate::audio::AudioSource>,
) -> Result<(IO, bool), EvalError> {
  run_program_vm_with_external(
    program,
    entry_point_name,
    io,
    #[cfg(feature = "window")]
    audio_source,
    None,
  )
}

fn run_program_vm_with_external<IO: IOManager>(
  program: Program,
  entry_point_name: Option<&str>,
  io: IO,
  #[cfg(feature = "window")] audio_source: Option<crate::audio::AudioSource>,
  external_vars: Option<Arc<ExternalVars>>,
) -> Result<(IO, bool), EvalError> {
  let entry_name = pick_entry_point_name(&program, entry_point_name)?;
  let mut runtime = VmCpuRuntime::new_with_external(
    program,
    io,
    #[cfg(feature = "window")]
    audio_source,
    external_vars,
  )?;
  let reload = runtime.run(&entry_name)?;
  Ok((runtime.env.io, reload))
}

/// Runs a validated program's `@cpu` entry on the chosen runtime.
pub fn run_program_with_runtime<IO: IOManager>(
  program: Program,
  entry_point_name: Option<&str>,
  io: IO,
  runtime: CpuRuntime,
) -> Result<(IO, bool), EvalError> {
  match runtime {
    CpuRuntime::TreeWalking => run_program_with(program, entry_point_name, io),
    CpuRuntime::BytecodeVm => run_program_vm_with(
      program,
      entry_point_name,
      io,
      #[cfg(feature = "window")]
      None,
    ),
  }
}

/// Runs on the default runtime with a pre-compiled audio source (the path
/// the CLI-facing entry points take).
#[cfg(feature = "window")]
fn run_program_default_runtime_with_audio<IO: IOManager>(
  program: Program,
  entry_point_name: Option<&str>,
  io: IO,
  audio_source: Option<crate::audio::AudioSource>,
) -> Result<(IO, bool), EvalError> {
  match CpuRuntime::default() {
    CpuRuntime::TreeWalking => run_program_with_audio_source(
      program,
      entry_point_name,
      io,
      audio_source,
      None,
    ),
    CpuRuntime::BytecodeVm => {
      run_program_vm_with(program, entry_point_name, io, audio_source)
    }
  }
}

/// `run_program_with_capture` with an explicit runtime choice.
pub fn run_program_with_capture_and_runtime(
  program: Program,
  runtime: CpuRuntime,
) -> Result<Vec<String>, EvalError> {
  let (io, _) =
    run_program_with_runtime(program, None, CaptureIO::new(), runtime)?;
  Ok(io.prints)
}

/// Runs `program` on the chosen runtime, returning its `CaptureIO`.
pub fn run_program_capturing_io_with_runtime(
  program: Program,
  runtime: CpuRuntime,
) -> Result<CaptureIO, EvalError> {
  Ok(run_program_with_runtime(program, None, CaptureIO::new(), runtime)?.0)
}

/// `run_program_test_io` with an explicit runtime choice.
pub fn run_program_test_io_with_runtime(
  program: Program,
  runtime: CpuRuntime,
) -> Result<StringIO, EvalError> {
  Ok(run_program_with_runtime(program, None, StringIO::new(), runtime)?.0)
}

pub fn run_program(program: Program) -> Result<(), EvalError> {
  run_program_with_runtime(
    program,
    None,
    StdoutIO::new(),
    CpuRuntime::default(),
  )?;
  Ok(())
}

pub fn run_program_entry(
  program: Program,
  entry: Option<&str>,
) -> Result<(), EvalError> {
  run_program_with_runtime(
    program,
    entry,
    StdoutIO::new(),
    CpuRuntime::default(),
  )?;
  Ok(())
}

pub fn run_program_entry_from_path(
  program: Program,
  entry: Option<&str>,
  source_path: &std::path::Path,
) -> Result<(), EvalError> {
  #[cfg(feature = "window")]
  {
    let audio_source = try_compile_audio_source(
      &program,
      source_path,
      crate::audio::AudioBackend::default(),
    );
    run_program_default_runtime_with_audio(
      program,
      entry,
      StdoutIO::new(),
      audio_source,
    )?;
  }
  #[cfg(not(feature = "window"))]
  {
    let _ = source_path;
    run_program_with_runtime(
      program,
      entry,
      StdoutIO::new(),
      CpuRuntime::default(),
    )?;
  }
  Ok(())
}

/// If the validated `program` contains at least one `@audio` entry point,
/// compile it for `audio_backend`. Returns `None` if there are no audio
/// entry points, or if compilation fails — failures are logged to stderr so
/// the rest of the run can proceed.
#[cfg(feature = "window")]
fn try_compile_audio_source(
  program: &Program,
  #[cfg_attr(not(feature = "c_audio"), allow(unused_variables))]
  source_path: &std::path::Path,
  audio_backend: crate::audio::AudioBackend,
) -> Option<crate::audio::AudioSource> {
  let has_audio_entry = !program
    .find_fn_names_by_entry_point(|e| e == EntryPoint::Audio)
    .is_empty();
  if !has_audio_entry {
    return None;
  }
  match audio_backend {
    crate::audio::AudioBackend::VM => try_compile_audio_bytecode(program),
    crate::audio::AudioBackend::C => {
      #[cfg(not(feature = "c_audio"))]
      panic!(
        "AudioBackend::C was selected, but the `c_audio` cargo feature is \
         not enabled. Either enable `c_audio` or use AudioBackend::VM (the \
         default)."
      );
      #[cfg(feature = "c_audio")]
      {
        // Closure audio entries rely on the thread-shared table to carry
        // their captured state (seeded lifted globals); the C path has
        // compile-time-baked globals and no table, so the captures would
        // be silent zeros. The lifted vars' `_audio_data_` infix is
        // compiler-generated, so its presence identifies a closure entry.
        if program
          .top_level_vars
          .iter()
          .any(|v| v.name.contains("_audio_data_"))
        {
          panic!(
            "The C audio backend doesn't support closure audio entries \
             (their captured state travels through the thread-shared \
             table, which the C path doesn't have); use AudioBackend::VM."
          );
        }
        try_compile_audio_c_source(program, source_path)
          .map(crate::audio::AudioSource::C)
      }
    }
  }
}

/// Clone `program` and compile it to a `BytecodeProgram` so the
/// `start-audio` builtin can run the audio entry function on the VM. The
/// program is assumed to have already been validated by the caller — every
/// public `run_program_entry_*` entry point hands us a Program that the
/// interpreter is already prepared to walk, which is the same precondition
/// `compile_to_bytecode_program` needs. (`validate_raw_program` is not
/// idempotent — its later passes lower `Ownership::Reference` to
/// `Ownership::Pointer(_)`, and an earlier pass on a re-run would panic on
/// the resulting Pointer.)
#[cfg(feature = "window")]
fn try_compile_audio_bytecode(
  program: &Program,
) -> Option<crate::audio::AudioSource> {
  let p = program.clone();
  let (bytecode_program, function_names) = p.compile_to_bytecode_program();
  Some(crate::audio::AudioSource::Bytecode {
    program: bytecode_program,
    function_names,
    // Attached by the `start-audio` builtin, which owns the activation +
    // bootstrap-publish sequence.
    shared_table: None,
  })
}

/// Appends one fixed-signature wrapper per audio entry to the compiled C
/// source: the C driver always calls a `fn(float, float) -> float`
/// pointer, so the wrapper stores the ambient audio info into the
/// implicit `easl_audio_time`/`easl_sample_rate` globals (when the
/// program uses them — the fixed names are what make this generable
/// against a separate compilation of the same source) and calls the
/// entry.
#[cfg(all(feature = "window", feature = "c_audio"))]
fn append_c_audio_wrappers(program: &Program, c_source: &mut String) {
  let has_var =
    |name: &str| program.top_level_vars.iter().any(|v| &*v.name == name);
  let stores = format!(
    "{}{}",
    if has_var("easl_audio_time") {
      "  easl_audio_time = t;\n"
    } else {
      ""
    },
    if has_var("easl_sample_rate") {
      "  easl_sample_rate = rate;\n"
    } else {
      ""
    }
  );
  for name in program.find_fn_names_by_entry_point(|e| e == EntryPoint::Audio) {
    let entry_c = compile_word(name.as_str().into());
    let call = format!("{entry_c}()");
    c_source.push_str(&format!(
      "\nfloat {entry_c}_easl_audio_wrapper(float t, float rate) {{\n\
       {stores}  (void)rate;\n  return {call};\n}}\n"
    ));
  }
}

#[cfg(all(feature = "window", feature = "c_audio"))]
fn try_compile_audio_c_source(
  program: &Program,
  source_path: &std::path::Path,
) -> Option<String> {
  match compile_easl_file_to_target(source_path, CompilerTarget::C) {
    Ok(Ok(Ok(mut c_source))) => {
      append_c_audio_wrappers(program, &mut c_source);
      Some(c_source)
    }
    Ok(Ok(Err((documents, errors)))) => {
      eprintln!(
        "Note: failed to compile program to C for audio support:\n{}",
        errors.describe(&documents)
      );
      None
    }
    Ok(Err(_)) => {
      eprintln!(
        "Note: failed to re-parse source for audio C compilation (parse error)"
      );
      None
    }
    Err(e) => {
      eprintln!("Note: failed to re-read source for audio C compilation: {e}");
      None
    }
  }
}

/// Runs the program with a caller-supplied IO manager and returns it together
/// with a flag indicating whether a hot-reload was requested (`true`) or the
/// program finished normally (`false`).
pub fn run_program_entry_with_io<IO: IOManager>(
  program: Program,
  entry: Option<&str>,
  io: IO,
) -> Result<(IO, bool), EvalError> {
  run_program_with(program, entry, io)
}

pub fn run_program_entry_with_io_from_path<IO: IOManager>(
  program: Program,
  entry: Option<&str>,
  io: IO,
  source_path: &std::path::Path,
) -> Result<(IO, bool), EvalError> {
  #[cfg(feature = "window")]
  {
    let audio_source = try_compile_audio_source(
      &program,
      source_path,
      crate::audio::AudioBackend::default(),
    );
    run_program_default_runtime_with_audio(program, entry, io, audio_source)
  }
  #[cfg(not(feature = "window"))]
  {
    let _ = source_path;
    run_program_with_runtime(program, entry, io, CpuRuntime::default())
  }
}

/// [`run_program_entry_with_io_from_path`], carrying `preserved` (the state
/// of the program this one replaces) into this one before its entry starts,
/// and returning this one's state when a reload replaces it (see
/// `crate::preserve`). Runs on the bytecode VM.
#[cfg(feature = "window")]
pub fn run_program_entry_preserving_state<IO: IOManager>(
  program: Program,
  entry: Option<&str>,
  io: IO,
  source_path: &std::path::Path,
  preserved: Option<PreservedState>,
) -> Result<(IO, Option<PreservedState>), EvalError> {
  let audio_source = try_compile_audio_source(
    &program,
    source_path,
    crate::audio::AudioBackend::default(),
  );
  let entry_name = pick_entry_point_name(&program, entry)?;
  let mut runtime = VmCpuRuntime::new(program, io, audio_source)?;
  let state = runtime.run_preserving(&entry_name, preserved)?;
  Ok((runtime.env.io, state))
}

/// `run_program_entry_with_io_from_path` with an explicit runtime choice.
/// Like it — and unlike the source-string-based runners — this compiles the
/// audio source eagerly when the program has an `@audio` entry point.
pub fn run_program_entry_with_io_and_runtime_from_path<IO: IOManager>(
  program: Program,
  entry: Option<&str>,
  io: IO,
  source_path: &std::path::Path,
  runtime: CpuRuntime,
) -> Result<(IO, bool), EvalError> {
  run_program_entry_with_io_runtime_and_external_from_path(
    program,
    entry,
    io,
    source_path,
    runtime,
    None,
  )
}

/// `run_program_entry_with_io_and_runtime_from_path` with an
/// [`ExternalVars`] handle, letting an embedder read and
/// write the program's `@external` globals while it runs. The handle must
/// have been created (via `ExternalVars::new`) from the same validated
/// `Program`.
pub fn run_program_entry_with_io_runtime_and_external_from_path<
  IO: IOManager,
>(
  program: Program,
  entry: Option<&str>,
  io: IO,
  source_path: &std::path::Path,
  runtime: CpuRuntime,
  external_vars: Option<Arc<ExternalVars>>,
) -> Result<(IO, bool), EvalError> {
  #[cfg(feature = "window")]
  {
    let audio_source = try_compile_audio_source(
      &program,
      source_path,
      crate::audio::AudioBackend::default(),
    );
    match runtime {
      CpuRuntime::TreeWalking => run_program_with_audio_source(
        program,
        entry,
        io,
        audio_source,
        external_vars,
      ),
      CpuRuntime::BytecodeVm => run_program_vm_with_external(
        program,
        entry,
        io,
        audio_source,
        external_vars,
      ),
    }
  }
  #[cfg(not(feature = "window"))]
  {
    let _ = source_path;
    match runtime {
      CpuRuntime::TreeWalking => {
        run_program_with_audio_source(program, entry, io, external_vars)
      }
      CpuRuntime::BytecodeVm => {
        run_program_vm_with_external(program, entry, io, external_vars)
      }
    }
  }
}

/// Like `run_program_entry_with_io_from_path`, but also accepts an explicit
/// [`AudioBackend`](crate::audio::AudioBackend) choice (defaults to `VM`).
/// Use this when the caller wants to opt into the C audio backend (requires
/// `c_audio` feature) instead of the default bytecode VM.
#[cfg(feature = "window")]
pub fn run_program_entry_with_io_and_audio_backend_from_path<IO: IOManager>(
  program: Program,
  entry: Option<&str>,
  io: IO,
  source_path: &std::path::Path,
  audio_backend: crate::audio::AudioBackend,
) -> Result<(IO, bool), EvalError> {
  let audio_source =
    try_compile_audio_source(&program, source_path, audio_backend);
  run_program_default_runtime_with_audio(program, entry, io, audio_source)
}

pub fn run_program_capturing_output(
  program: Program,
) -> Result<String, EvalError> {
  run_program_capturing_output_with_runtime(program, CpuRuntime::default())
}

pub fn run_program_capturing_output_with_runtime(
  program: Program,
  runtime: CpuRuntime,
) -> Result<String, EvalError> {
  let (io, _) =
    run_program_with_runtime(program, None, StringIO::new(), runtime)?;
  let mut output = String::new();
  for event in &io.events {
    if let IOEvent::Print(s) = event {
      output.push_str(s);
      output.push('\n');
    }
  }
  Ok(output)
}

pub fn run_program_test_io(program: Program) -> Result<StringIO, EvalError> {
  run_program_test_io_with_runtime(program, CpuRuntime::default())
}

pub fn run_program_with_capture(
  program: Program,
) -> Result<Vec<String>, EvalError> {
  let (io, _) = run_program_with_runtime(
    program,
    None,
    CaptureIO::new(),
    CpuRuntime::default(),
  )?;
  Ok(io.prints)
}

/// Re-export so downstream crates (e.g. `easl_cli`) can call this without
/// reaching into the `pub(crate)` `window` module.
#[cfg(feature = "window")]
pub use crate::window::close_persistent_window;

/// A captured value as a lifted capture global holds it: a closure as its
/// scope.
fn closure_data_value(value: &Value) -> Value {
  match value {
    Value::Fun(Function::Scoped { scope, .. }) => (**scope).clone(),
    other => other.clone(),
  }
}

/// The value at a field path within `value` (closures read as their
/// scopes).
fn value_at_path(value: &Value, path: &[Arc<str>]) -> Option<Value> {
  let Some((field, rest)) = path.split_first() else {
    return Some(value.clone());
  };
  let Value::Struct(fields) = closure_data_value(value) else {
    return None;
  };
  value_at_path(fields.get(field)?, rest)
}

/// `value` without the fields at `paths` (closures read as their scopes).
fn value_without_paths(value: &Value, paths: &[&[Arc<str>]]) -> Value {
  let value = closure_data_value(value);
  let Value::Struct(fields) = &value else {
    return value;
  };
  Value::Struct(
    fields
      .iter()
      .filter(|(name, _)| !paths.iter().any(|path| path == &[(*name).clone()]))
      .map(|(name, field_value)| {
        let nested: Vec<&[Arc<str>]> = paths
          .iter()
          .filter_map(|path| match path.split_first() {
            Some((first, rest)) if first == name && !rest.is_empty() => {
              Some(rest)
            }
            _ => None,
          })
          .collect();
        let field_value = if nested.is_empty() {
          field_value.clone()
        } else {
          value_without_paths(field_value, &nested)
        };
        (name.clone(), field_value)
      })
      .collect(),
  )
}
