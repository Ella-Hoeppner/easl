use fsexp::document::DocumentPosition;
use std::{collections::HashSet, fmt::Display, hash::Hash};
use take_mut::take;
use thiserror::Error;

use crate::{
  compiler::{
    annotation::AnnotationKind, entry::InputOrOutput,
    types::ConcreteArraySizeDescription, vars::VariableAddressSpace,
  },
  parse::{EaslMultiDocument, EaslTree},
};

use super::{
  annotation::Annotation,
  render_interfaces::RenderInterfaceMismatch,
  types::{TypeConstraintDescription, TypeDescription, TypeStateDescription},
};

use std::error::Error;

#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub struct SourceTrace {
  pub primary_position: Option<DocumentPosition>,
  pub secondary_positions: Vec<DocumentPosition>,
}

impl SourceTrace {
  pub fn empty() -> Self {
    Self {
      primary_position: None,
      secondary_positions: vec![],
    }
  }
  pub(crate) fn insert_as_secondary(mut self, other: Self) -> Self {
    for pos in other.into_document_positions_iter() {
      self.secondary_positions.push(pos);
    }
    self
  }
  pub fn document_positions_iter(
    &self,
  ) -> impl Iterator<Item = &DocumentPosition> {
    self
      .primary_position
      .iter()
      .chain(self.secondary_positions.iter())
  }
  pub(crate) fn into_document_positions_iter(
    self,
  ) -> impl Iterator<Item = DocumentPosition> {
    self
      .primary_position
      .into_iter()
      .chain(self.secondary_positions.into_iter())
  }
  pub fn primary_path(&self) -> Vec<usize> {
    self
      .primary_position
      .as_ref()
      .map(|pos| pos.path.clone())
      .unwrap_or_default()
  }
  /// Where a runtime error at this trace happened, described against the
  /// program's `documents`: the failing application, then the calls that
  /// led to it.
  pub(crate) fn describe_runtime_location(
    &self,
    documents: &EaslMultiDocument,
  ) -> String {
    Self::join_location_descriptions(
      self
        .primary_position
        .iter()
        .map(|position| documents.describe_document_position(position.clone()))
        .collect(),
      self
        .secondary_positions
        .iter()
        .map(|position| documents.describe_document_position(position.clone())),
    )
  }
  /// Where a runtime error happened, from the descriptions of its position
  /// (`primary`) and of the calls that led to it, innermost first.
  pub(crate) fn join_location_descriptions(
    primary: String,
    secondaries: impl Iterator<Item = String>,
  ) -> String {
    let mut description = primary;
    let mut secondaries = secondaries.peekable();
    if secondaries.peek().is_some() {
      description += "\ncalled from:";
      for secondary in secondaries {
        description += "\n";
        description += &secondary;
      }
    }
    description
  }
}

impl From<DocumentPosition> for SourceTrace {
  fn from(position: DocumentPosition) -> Self {
    Self {
      primary_position: position.into(),
      secondary_positions: vec![],
    }
  }
}

impl From<&DocumentPosition> for SourceTrace {
  fn from(position: &DocumentPosition) -> Self {
    position.clone().into()
  }
}

#[derive(Clone, Debug, Error)]
pub enum CompileErrorKind {
  #[error("Unrecognized type: `{0}`")]
  UnrecognizedTypeName(String),
  #[error("Invalid annotation: `{0}`")]
  InvalidAnnotation(String),
  #[error("Expected type annotation")]
  ExpectedTypeAnnotatedName,
  #[error("Struct fields must be typed")]
  StructFieldMissingType,
  #[error("Invalid type name")]
  InvalidTypeName,
  #[error("Couldn't find a type named `{0}`")]
  NoTypeNamed(String),
  #[error("Invalid array signature")]
  InvalidArraySignature,
  #[error("Array indexing needs 1 argument, got {0}")]
  ArrayLookupInvalidArity(usize),
  #[error("Invalid type definition")]
  InvalidTypeDefinition,
  #[error("No generic named `{0}`")]
  UnrecognizedGeneric(String),
  #[error("Invalid token `{0}`")]
  InvalidToken(String),
  #[error("Invalid var `{0}`")]
  InvalidTopLevelVar(String),
  #[error("Invalid defn `{0}`")]
  InvalidDefn(String),
  #[error("Invalid function")]
  InvalidFunction,
  #[error("Unrecognized top-level form")]
  UnrecognizedTopLevelForm(EaslTree),
  #[error("Invalid application `()`")]
  EmptyList,
  #[error("Missing type annotation")]
  MissingType,
  #[error("Unrecognized top-level form")]
  InvalidType(EaslTree),
  #[error("Function argument missing type")]
  FunctionArgMissingType,
  #[error("Invalid argument name")]
  InvalidArgumentName,
  #[error("Couldn't infer types")]
  CouldntInferTypes,
  #[error("Incompatible types: {0} != {1}")]
  IncompatibleTypes(TypeStateDescription, TypeStateDescription),
  #[error("Incompatible array sizes: {0} != {1}")]
  IncompatibleArraySize(
    ConcreteArraySizeDescription,
    ConcreteArraySizeDescription,
  ),
  #[error(
    "Function argument types incompatible. Function had type {}\n \
    Received arguments of types:\n{}",
    .f,
    .args.iter().map(|t| format!("{t}")).collect::<Vec<String>>().join("\n"))
    ]
  FunctionArgumentTypesIncompatible {
    f: TypeStateDescription,
    args: Vec<TypeStateDescription>,
  },
  #[error("Duplicate function signature `{0}`")]
  DuplicateFunctionSignature(String),
  #[error("Function signature `{0}` conflicts with built-in function")]
  FunctionSignatureConflictsWithBuiltin(String),
  #[error("Function expression has non-function type: {0}")]
  FunctionExpressionHasNonFunctionType(TypeDescription),
  #[error("Unbound name: `{0}`")]
  UnboundName(String),
  #[error("Applied non-function")]
  AppliedNonFunction,
  #[error(
    "Wrong number of arguments for function{}",
    .0.as_ref().map_or(String::new(), |name| format!(": `{}`", name))
  )]
  WrongArity(Option<String>),
  #[error("Expected leaf node")]
  ExpectedLeaf,
  #[error("Invalid function argument list")]
  InvalidFunctionArgumentList,
  #[error("Invalid function signature")]
  InvalidFunctionSignature,
  #[error("Function signature missing argument list")]
  FunctionSignatureMissingArgumentList,
  #[error("Function signature not enclosed in square brackets")]
  FunctionSignatureNotSquareBrackets,
  #[error("Function signature missing return type")]
  FunctionSignatureMissingReturnType,
  #[error("No field named `{field_name}` in struct `{struct_name}`")]
  NoSuchField {
    struct_name: String,
    field_name: String,
  },
  #[error("Accessor used on non-struct type")]
  AccessorOnNonStruct,
  #[error("Accessor had multiple arguments")]
  AccessorHadMultipleArguments,
  #[error("let block must have bindings")]
  LetBlockMissingBindings,
  #[error("Let bindings not enclosed in square brackets")]
  LetBindingsNotSquareBracketed,
  #[error("Odd number of children in let bindings")]
  OddNumberOfChildrenInLetBindings,
  #[error("Expected binding name")]
  ExpectedBindingName,
  #[error("Top-level constants may not have annotation")]
  ConstantMayNotHaveAnnotation,
  #[error("Invalid top-level variable annotation: {0:?}")]
  InvalidVariableAnnotation(AnnotationDescription),
  #[error("Invalid top-level function annotation: {0:?}")]
  InvalidFunctionAnnotation(AnnotationDescription),
  #[error("Invalid workgroup size: {0:?}")]
  InvalidWorkgroupSize(String),
  #[error("Conflicting entry point annotations")]
  ConflictingEntryPointAnnotations,
  #[error(
    "workgroup-size annotations are only allowed on functions marked as \
    `@compute` entry points"
  )]
  WorkgroupSizeAnnotationOnInvalidEntry,
  #[error(
    "A dispatch's workgroup size must be a compile-time constant: a `vec3u` \
     of literals, or a `def` holding one"
  )]
  NonConstantWorkgroupSize,
  #[error(
    "Workgroup size {0} is out of range: each dimension must be at least 1, \
     x and y at most 256, z at most 64, and x * y * z at most 256"
  )]
  WorkgroupSizeOutOfRange(String),
  #[error("`workgroup-size` can only be called from compute shaders")]
  WorkgroupSizeOutsideCompute,
  #[error("`{0}` can only be called from compute shaders")]
  BarrierOutsideCompute(String),
  #[error(
    "`{0}` must be called in uniform control flow, where every invocation \
     reaches it together, but whether this call runs depends on {1}"
  )]
  NonUniformControlFlow(String, String),
  #[error(
    "`workgroup-uniform-load` reads a `@workgroup` var, or part of one, but \
     `{0}` isn't one"
  )]
  WorkgroupUniformLoadOfNonWorkgroupVar(String),
  #[error("The literal `{0}` is out of range for `{1}`")]
  IntegerLiteralOutOfRange(i64, String),
  #[error(
    "`{0}` holds a texture or sampler inside an array, struct, or enum, \
     which isn't supported: a texture or sampler can only be a whole global \
     variable (use a separate `var` for each)"
  )]
  NestedTextureOrSampler(String),
  #[error(
    "A runtime-sized array of `{0}`, which holds no data, isn't supported \
     yet"
  )]
  RuntimeSizedArrayOfDatalessValues(String),
  #[error("Invalid assignment target")]
  InvalidAssignmentTarget,
  #[error("Assignment target must be a variable: `{0}`")]
  AssignmentTargetMustBeVariable(String),
  #[error(
    "reference arguments alias `{0}`: a function may not receive \
     overlapping reference arguments when any of them is mutable"
  )]
  AliasedRefArgs(String),
  #[error(
    "`{1}` is passed a reference into the global `{0}` but also uses `{0}` \
     itself (directly, or through what it calls), so it would see `{0}` \
     two different ways at once. Pass a copy instead of a reference, or \
     use only the reference inside `{1}`"
  )]
  AliasedGlobalRefArg(String, String),
  #[error(
    "a closure may not capture the mutable reference argument `{0}` unless \
     it's written directly as an argument of a call (a statement of its \
     own) to a function, not a builtin, that only calls it during the \
     call: any other closure would change its own copy of `{0}`, which \
     the caller would never see"
  )]
  ClosureCapturesMutableRefArg(String),
  #[error(
    "a closure capturing the reference argument `{0}` may not outlive \
     the call — remove `@ref` so the closure captures an owned copy of \
     the value"
  )]
  EscapingClosureCapturesRefArg(String),
  #[error("Match expression missing scrutinee")]
  MatchMissingScrutinee,
  #[error("Match expression missing arms")]
  MatchMissingArms,
  #[error("Incomplete match arm")]
  MatchIncompleteArm,
  #[error("Invalid struct field type")]
  InvalidStructFieldType,
  #[error("Invalid type bound")]
  InvalidTypeConstraint,
  #[error("`{0}` doesn't satisfy the bound `{1}`")]
  UnsatisfiedTypeConstraint(TypeDescription, TypeConstraintDescription),
  #[error("Invalid for loop header")]
  InvalidForLoopHeader,
  #[error("Invalid while loop")]
  InvalidWhileLoop,
  #[error("Return statement outside of function")]
  ReturnOutsideFunction,
  #[error("Enclosing function type wasn't a function type")]
  EnclosingFunctionTypeWasntFunction,
  #[error("Invalid return statement")]
  InvalidReturn,
  #[error("Macro error: {0}")]
  MacroError(String),
  #[error("Invalid array")]
  ArrayLiteralMistyped,
  #[error("Applications must use names")]
  ApplicationsMustUseNames,
  #[error("Anonymous functions are not yet supported")]
  AnonymousFunctionsNotYetSupported,
  #[error("Anonymous structs are not yet supported")]
  AnonymousStructsNotYetSupported,
  #[error("Internal compiler error: Encountered comment in source")]
  EncounteredCommentInSource,
  #[error("Can't use annotation here")]
  AnnotationNotAllowed,
  #[error("Invalid function type")]
  InvalidFunctionType,
  #[error(
    "Internal compiler error: Cannot inline function without abstract ancestor"
  )]
  CantInlineFunctionWithoutAbstractAncestor,
  #[error("Expected composite function")]
  ExpectedCompositeFunction,
  #[error("expected function, found non-function value")]
  ExpectedFunctionFoundNonFunction,
  #[error("Can't shadow top-level binding `{0}`")]
  CantShadowTopLevelBinding(String),
  #[error(
    "Invalid signature for @associative function, signature must conform to \
    (Fn [T T]: T)"
  )]
  InvalidAssociativeSignature,
  #[error("Can't bind a name to a typeless expression")]
  TypelessBinding,
  #[error("`discard` can only occur in @fragment functions")]
  DiscardOutsideFragment,
  #[error("function `{0}` can only occur in @fragment functions")]
  FragmentExclusiveFunctionOutsideFragment(String),
  #[error(
    "`{0}` can only be used in CPU code, but this call can run in a shader"
  )]
  CPUExclusiveFunctionInGPUEntryPoint(String),
  /// `key-down?`/`key-just-down?` reached GPU code with a non-literal key
  /// argument. GPU key queries compile into one implicit binding per
  /// distinct key, which requires the key to be a compile-time string
  /// literal.
  #[error(
    "`{0}` used in GPU code requires its key argument to be a string \
     literal, since each distinct key compiles into its own binding"
  )]
  GpuKeyQueryRequiresLiteralString(String),
  #[error("Type `{0}` cannot be used on the GPU")]
  CPUExclusiveTypeInGPUEntryPoint(String),
  #[error("`continue` can only occur inside a loop")]
  ContinueOutsideLoop,
  #[error("`break` can only occur inside a loop")]
  BreakOutsideLoop,
  #[error(
    "Wildcard encountered outside of pattern; `_` may not be used as a name"
  )]
  WildcardOutsidePattern,
  #[error(
    "Can't have additional patterns in a match block after a wildcard pattern"
  )]
  PatternAfterWildcard,
  #[error("The same pattern cannot appear twice in a match block")]
  DuplicatePattern,
  #[error("`match` expression doesn't have exhaustive patterns")]
  NonexhaustiveMatch,
  #[error(
    "`match` can't be used on a value of type \"{0}\": only numbers, \
    booleans, enums, and vectors can be matched"
  )]
  CantMatchOnType(String),
  #[error(
    "Invalid enum variant: a variant without data is a bare name (`Off`), \
     and one with data is its name and the types of its values \
     (`(Gain f32 bool)`)"
  )]
  InvalidEnumVariant,
  #[error("`{0}` holds {1} values, but this pattern names {2}")]
  VariantPatternValueCount(String, usize, usize),
  #[error("Cannot calculate size of type")]
  CantCalculateSize,
  #[error("Invalid `match` pattern")]
  InvalidMatchPattern,
  #[error("`binding` must be specified whenever `group` is specified")]
  GroupMissingBinding,
  #[error("`binding` must be specified whenever `group` is specified")]
  BindingMissingGroup,
  #[error("Address space must be annotated here, e.g. `address uniform`")]
  NeedAddressAnnotation,
  #[error("Invalid address space, this type is only compatible with `{0}`")]
  InvalidAddressSpace(VariableAddressSpace),
  #[error("Can't assign `group` or `binding` in address space `{0}`")]
  DisallowedGroupAndBinding(VariableAddressSpace),
  #[error("Variables {0} and {1} have the same binding and group numbers")]
  BindGroupCollision(String, String),
  #[error(
    "Variables in `{0}` may not be given an initial value. You can annotate \
     (unannotated variables default to `@storage-write`, annotate as `@local` \
     if it doesn't need to be shared between contexts)"
  )]
  DisallowedInitializationValue(VariableAddressSpace),
  #[error("Unsized arrays are not allowed in the `uniform` address space")]
  UnsizedArrayInUniform,
  #[error(
    "This variable is used by GPU shader code, but its type contains a \
     `{0}`, which can't be shared with the GPU. (a `{0}`-containing \
     variable is fine as long as no GPU entry point touches it)"
  )]
  UnshareableBindingType(String),
  #[error(
    "`@local` variables may not be marked `@external`: `@local` means one \
     independent copy per execution context, never shared. Use a GPU-space \
     address space instead (the default, `storage-write`, works)"
  )]
  ExternalLocalVar,
  #[error(
    "Texture variables may not be marked `@external`: textures have no \
     word-level serialization, so they can't be shared with an external \
     system"
  )]
  ExternalTextureVar,
  #[error(
    "The function passed to `start-audio` couldn't be statically resolved \
     to a single audio function; pass a lambda, a named function, or a \
     call that returns one specific closure"
  )]
  UnresolvableAudioFunction,
  #[error(
    "A closure passed to `start-audio` captures a value of a type that \
     can't be shared with the audio thread (`{0}`); capture flat values, \
     runtime-sized arrays, or other closures instead"
  )]
  UnshareableAudioCapture(String),
  #[error(
    "`{0}` holds atomics and is used by both the main thread and the audio \
     thread, so it can't also be used by GPU code"
  )]
  GpuUsedThreadSharedAtomic(String),
  #[error(
    "`{0}` holds atomics and is shared between threads, so its type must be \
     an atomic or a fixed-size array of atomics"
  )]
  UnsupportedThreadSharedAtomicType(String),
  #[error(
    "A GPU binding's type may contain a runtime-sized array only when the \
     binding itself is one; bind the runtime-sized array as its own \
     variable instead of embedding it in a struct, enum, or fixed-size \
     array"
  )]
  RuntimeSizedFieldInBinding,
  #[error(
    "Functions reachable from GPU entry points may not return \
     runtime-sized arrays"
  )]
  GpuFunctionReturnsRuntimeSizedArray,
  #[error(
    "Functions reachable from GPU entry points may not take runtime-sized \
     arrays as arguments"
  )]
  GpuFunctionAcceptsRuntimeSizedArray,
  #[error(
    "Runtime-sized values may not be created or locally bound in GPU code"
  )]
  RuntimeSizedLocalInGpuCode,
  #[error(
    "Structs and enums containing runtime-sized arrays may not be used in \
     GPU code"
  )]
  RuntimeSizedFieldOnGpu,
  #[error("Nested runtime-sized arrays may not be bound to GPU buffers")]
  NestedRuntimeSizedArrayBinding,
  #[error("The name `{0}` is used as both a variable name and a function name")]
  VariableFunctionNameCollision(String),
  #[error("Internal compiler error: Tried to compile Unit type")]
  TriedToCompileUnit,
  #[error("Invalid argument annotation")]
  InvalidArgumentAnnotation,
  #[error("Builtin attribute requires a name")]
  BuiltinAttributeNeedsName,
  #[error("Invalid builtin attribute name \"{0}\"")]
  InvalidBuiltinAttributeName(String),
  #[error("Multiple conflicting builtins found on function argument")]
  ConflictingBuiltinNames,
  #[error("Builtin argument occurs more than once")]
  DuplicateBuiltinArgument,
  #[error("Builtin arguments are only supported on entry points")]
  BuiltinArgumentsOnlyAllowedOnEntry,
  #[error("Builtin argument \"{0}\" isn't allowed on \"{1}\" entry point")]
  BuiltinArgumentsOnWrongEntry(String, String),
  #[error("Built-in operator \"{0}\" can't accept arguments")]
  BuiltInOperatorTakesNoArguments(String),
  #[error("Annotations are not allowed on type")]
  AnnotationNotAllowedOnType,
  #[error("Invalid \"location\" annotation")]
  InvalidIOLocation,
  #[error("Invalid \"interpolate\" annotation")]
  InvalidInterpolation,
  #[error("Sampling \"{1}\" is not allowed for interpolation \"{0}\"")]
  InvalidInterpolationSampling(String, String),
  #[error(
    "Integer and bool values passed between shader stages are always \
    interpolated `flat`; `{0}` isn't allowed"
  )]
  NonFlatIntegerInterpolation(String),
  #[error("Invalid annotation on return type, only \"location\" is allowed")]
  InvalidReturnTypeAnnotation,
  #[error("Invalid type for builtin \"{0}\"")]
  InvalidBuiltinType(String),
  #[error("Invalid struct field annotation")]
  InvalidStructFieldAnnotation,
  #[error("Invalid builtin struct field name \"{0}\"")]
  InvalidBuiltinStructFieldName(String),
  #[error("Invalid annotations on return type")]
  InvalidReturnAnnotations,
  #[error(
    "Conflicting attributes: each can appear once, and a builtin can't also \
    have a `location` or `interpolate`"
  )]
  ConflictingAttributes,
  #[error("Attributes are only allowed on shader entry points")]
  IOAttributesOnNonEntry,
  #[error("Compute entry-points must have a return type of ()")]
  ComputeEntryReturnType,
  #[error("Compute entry-points may not be assigned attributes")]
  ComputeEntryReturnAttributes,
  #[error("Audio entry point must return an f32")]
  AudioEntryHasWrongReturnType,
  #[error("Audio functions take no arguments")]
  AudioEntryHasWrongArgumentTypes,
  #[error(
    "`{0}` may only be called from audio functions (the function passed to \
     `start-audio`, or a helper called only from one)"
  )]
  AudioInfoOutsideAudio(String),
  #[error("The name `{0}` is reserved by the easl compiler")]
  EaslReservedName(String),
  #[error(
    "the generic parameter `{0}` is declared but never used in the type \
     signature; it can never be inferred, so remove it"
  )]
  UnusedGeneric(String),
  #[error(
    "`{0}` can only be used in CPU code, but this call can run on the \
     audio thread"
  )]
  CPUExclusiveFunctionInAudioFunction(String),
  #[error("CPU entry point must return unit")]
  CpuEntryHasReturnType,
  #[error(
    "A CPU entry point takes no arguments, or one `[String]`: the \
     program's command-line arguments"
  )]
  CpuEntryHasArguments,
  #[error(
    "An entry point can't take a parameter by reference: nothing calls it \
     with a variable for the reference to refer to"
  )]
  EntryPointTakesReference,
  #[error(
    "A lambda's parameters take only `@var`: `@ref`, and attributes like \
     `@{{builtin …}}` (on a parameter or the return type), need a `defn`"
  )]
  AnnotatedLambdaParameter,
  #[error("Duplicate {0} builtin attribute \"{1}\"")]
  DuplicateBuiltinAttribute(InputOrOutput, String),
  #[error("Builtin value \"{0}\" isn't a valid {2} for stage \"{1}\"")]
  InvalidBuiltinForEntryPoint(String, InputOrOutput, String),
  #[error("Cant assign attributes to values of this type")]
  CantAssignAttributesToType,
  #[error("Type \"{0}\" can't be used as an {1} for entry point")]
  InvalidTypeForEntryPoint(TypeDescription, InputOrOutput),
  #[error(
    "Return type for vertex entry point must contain a vec4f marked as \
    @{{builtin position}}"
  )]
  VertexMustHavePositionOutput,
  #[error(
    "Return type for fragment entry point must contain a vec4f marked as \
    @{{location 0}}"
  )]
  FragmentMustHaveLocation0Output,
  #[error(
    "A fragment shader can't output a bool: its render target holds no \
    bools"
  )]
  FragmentBoolOutput,
  #[error("Position output of vertex function must be a vec4f")]
  VertexPositionOutputInvalidType,
  #[error(
    "Value at location 0 in fragment return type must be vec4f, vec4u, or vec4i"
  )]
  Fragment0OutputInvalidType,
  #[error("Cant assign attributes to field \"{0}\" due to invalid type")]
  CantAssignAttributesToFieldOfType(String),
  #[error("All {0}s of entry points must be scalars or structs")]
  EntryInputOrOutputMustBeScalarOrStruct(InputOrOutput),
  #[error("Couldn't inline higher-order function")]
  UninlinableHigherOrderFunction,
  #[error("Type constraints on generic types are not yet supported")]
  TypeConstraintsNotYetSupported,
  #[error("Expression found after control flow operator \"{0}\"")]
  ExpressionAfterControlFlow(String),
  #[error("Invalid name")]
  InvalidName,
  #[error("Duplicate struct field name")]
  DuplicateStructFieldName,
  #[error("Duplicate enum variant name")]
  DuplicateEnumVariantName,
  #[error("Argument must be a named value, as this function expects reference")]
  ReferenceArgumentMustBeName,
  #[error(
    "Function expects a mutable reference, found a non-mutable reference"
  )]
  ReferenceMustBeMutable,
  #[error(
    "Function expects a mutable reference, but passed value is immutable"
  )]
  ImmutableOwnedPassedAsMutableReference,
  #[error("Can't pass variables in the \"{0}\" address space as references")]
  PassedReferenceFromInvalidAddressSpace(VariableAddressSpace),
  #[error("Wrong number of generic arguments: expected {0}, got {1}")]
  WrongNumberOfGenericArguments(usize, usize),
  #[error("Cyclic dependency detected between types: {0:?}")]
  TypeDependencyCycle(Vec<String>),
  #[error("Missing argument list in fn")]
  FnMissingArgumentList,
  #[error("Can't modify local variable \"{0}\" inside a closure")]
  CantModifyLocalVarInClosure(String),
  #[error(
    "`{0}` needs a statically-known function here, but this function value \
     is only known at runtime (it comes from an array, struct field, enum \
     payload, variable, or `if`/`match`)"
  )]
  DynamicFunctionValueNotAllowedHere(String),
  #[error(
    "a local function that takes or returns other functions can't be \
     stored or selected as a runtime value; define it at top level with \
     `defn`, or write the `fn` directly where it's stored"
  )]
  UnsupportedFunctionValueSignature,
  #[error(
    "a stored function can't be passed to a function that is itself a \
     higher-order parameter; pass it to a top-level function or a \
     let-bound `fn` instead"
  )]
  StoredFunctionToHigherOrderParameter,
  #[error(
    "this function value's representation would contain itself (a closure \
     capturing a value of its own kind), which can't be laid out in memory"
  )]
  RecursiveFunctionValue,
  #[error(
    "this function value is called, but no function is ever stored in it"
  )]
  CallOfEmptyFunctionValue,
  #[error(
    "this call mutates a closure stored in `{0}`, which is a read-only `@ref` \
     — make it `@var @ref`, or copy the closure first"
  )]
  ClosureMutationThroughImmutableRef(String),
  #[error(
    "`{0}` holds a closure that changes its own captured variables, and it's \
     copied here while it's still in use elsewhere, so the copies would \
     advance separately. Copying a stateful closure that stays in use isn't \
     supported yet: use it in only one place, pass it to a function \
     parameter instead (which shares it), or create a separate closure \
     (e.g. by calling the function that made it again)"
  )]
  CopiedStatefulClosure(String),
  #[error(
    "GPU entry point wrote to variable \"{0}\" in illegal address space \"{1}\""
  )]
  IllegalAddressSpaceGpuWrite(String, VariableAddressSpace),
  #[error(
    "vertex shaders can't write to GPU memory, but this write to \"{0}\" can \
     run in a vertex shader; write it from a compute or fragment shader \
     instead"
  )]
  StorageWriteInVertexShader(String),
  #[error(
    "this draw's vertex shader reads \"{0}\" while its fragment shader \
     writes it, which WebGPU doesn't allow in one draw; write it from a \
     compute shader, or in a separate draw"
  )]
  StorageReadInVertexWrittenInFragment(String),
  #[error(
    "this vertex shader's data parameters take {0} vertex attributes, more \
     than WebGPU's limit of 16 (each number, vector, and matrix column takes \
     one)"
  )]
  TooManyVertexAttributes(usize),
  #[error(
    "this vertex shader reads vertex data at location {0}, past WebGPU's \
     limit of 15"
  )]
  VertexLocationOutOfRange(usize),
  #[error(
    "shaders can't read \"{0}\": WGSL needs its initial value to be a \
     constant expression, and this one calls a function, reads a variable, \
     or builds an enum value from something the compiler can't compute \
     ahead of time. Compute it in the shader, or keep it in a GPU variable"
  )]
  NonConstantInitializerInShader(String),
  #[error(
    "`{0}` is used as an array size, so its value must be a constant \
     integer: computed from integer literals and other such `def`s with \
     `+`, `-`, `*`, `/`, `%`, the conversions `u32` and `i32`, integer \
     vectors (`vec2u`, `vec3i`, ...), and their components (`.x`, `.xy`, ...)"
  )]
  NonConstantArraySize(String),
  #[error(
    "`{0}` is used as an array size, but computing its value divides by zero"
  )]
  ArraySizeDividesByZero(String),
  #[error("`{0}` is used as an array size, but its value is {1}")]
  NegativeArraySize(String, i64),
  #[error(
    "the value of `{0}` {1}, but a top-level value's initializer can't have \
     effects: it runs once at startup, at a time the program doesn't say. \
     Do this in a function, like `main`, instead"
  )]
  ImpureInitializer(String, String),
  #[error("this vertex shader's inputs use location {0} twice")]
  OverlappingVertexLocations(usize),
  #[error(
    "an `@external` function can't also be an entry point: the host calls \
     it directly. Call it from the entry point instead"
  )]
  ExternalFunctionIsEntryPoint,
  #[error(
    "an `@external` function can't be generic: the host calls one compiled \
     body, so its signature must name concrete types"
  )]
  GenericExternalFunction,
  #[error(
    "an `@external` function's parameters can't be references (`@ref` or \
     `@var @ref`): the host passes values. Return the result instead"
  )]
  ExternalFunctionTakesReference,
  #[error(
    "an `@external` function can't take or return `{0}`: the host passes \
     values as words, and functions, textures, samplers, atomics, and videos \
     have no such form"
  )]
  UnencodableExternalFunctionType(String),
  #[error(
    "`{0}` is `@external`, so it can't share its name with another \
     function: the host calls it by name"
  )]
  OverloadedExternalFunction(String),
  #[error(
    "an `@external` function can't call `{0}`, which needs a running \
     program (a window, GPU work, audio, or MIDI output): the host calls \
     the function on its own"
  )]
  ExternalFunctionNeedsRunningProgram(String),
  #[error("an `@external` function can't print")]
  ExternalFunctionPrints,
  #[error(
    "an `@external` function can't call `{0}`: it reads {1}, which nothing \
     refreshes between the host's calls. Pass the value as an argument \
     instead"
  )]
  ExternalFunctionReadsInput(String, String),
  #[error(
    "an `@external` function can't use `{0}`, which {1}: the host's calls \
     run on the CPU, apart from the GPU's copy, so they could see a \
     different value. Pass the value as an argument instead"
  )]
  ExternalFunctionUsesGpuGlobal(String, String),
  #[error(
    "a draw's vertex data, instance data, and indices must be arrays held \
     by GPU-bound globals (`var`s not marked `@local`), passed by name"
  )]
  DrawDataNotGpuArray,
  #[error(
    "the vertex shader `{0}` takes {1} data parameter(s), but this draw \
     passes {2} data array(s)"
  )]
  VertexDataCountMismatch(String, usize, usize),
  #[error(
    "this draw's data array holds `{1}`, but the vertex shader's data \
     parameter is `{0}`"
  )]
  VertexDataTypeMismatch(TypeDescription, TypeDescription),
  #[error(
    "this draw's fragment shader writes \"{0}\", which the draw also reads \
     as vertex data or indices; WebGPU doesn't allow both in one draw"
  )]
  DrawWritesItsData(String),
  #[error(
    "a closure dispatched to the GPU writes `{0}`, which it captured, but \
     `{0}` can't be changed (it isn't a `@var` variable or a `@var @ref` \
     parameter), so the write could never reach it"
  )]
  CantMutateDispatchedClosureCapture(String),
  #[error("dispatch-compute-shader expects a `@compute` function, got `@{0}`")]
  WrongEntryPointTypeForDispatchComputeShader(String),
  #[error(
    "dispatch-render-shaders expects a `@vertex` function for first argument, got `@{0}`"
  )]
  WrongEntryPointTypeForDispatchVertexShader(String),
  #[error(
    "dispatch-compute-shaders expects a `@fragment` function for second argument, got `@{0}`"
  )]
  WrongEntryPointTypeForDispatchFragmentShader(String),
  #[error("start-audio expects an `@audio` function, got `@{0}`")]
  WrongEntryPointTypeForStartAudio(String),
  #[error("Function `{0}` is not a valid shader entry point")]
  InvalidShaderEntry(String),
  #[error("This draw's vertex and fragment shaders don't match: {0}")]
  IncompatibleRenderEntryPoints(RenderInterfaceMismatch),
  #[error(
    "Can't create a binding to a non-constructible type (contains an atomic or unsized array)"
  )]
  CantBindNonConstructible,
  #[error(
    "Textures and samplers must be global variables; they can't be bound \
    locally"
  )]
  LocalTextureOrSampler,
  #[error(
    "`current-directory` must be called directly, with no arguments: it \
    gives the directory of the file the call is written in"
  )]
  CurrentDirectoryNotCalled,
  #[error(
    "Unknown escape `{0}` in a string: the escapes are `\\n`, `\\t`, `\\r`, \
    `\\\"`, `\\\\`, and `\\` at the end of a line"
  )]
  InvalidStringEscape(String),
  #[error(
    "`{0}` is overloaded, and nothing here determines which overload is \
    meant; add a type ascription to pick one"
  )]
  AmbiguousOverload(String),
  #[error("Can't compute the size of a value of type String")]
  CantComputeSizeOfString,
  #[error("Invalid `import` expression")]
  InvalidImportStatement,
  #[error("Couldn't find the imported file \"{0}\"")]
  ImportNotFound(String),
  #[error("Invalid `mod` form: expected `(mod name forms...)`")]
  InvalidModuleForm,
  #[error(
    "Invalid `use` form: expected `(use module)` or `(use module [names...])`"
  )]
  InvalidUseStatement,
  #[error("Import cycle: {}", .0.join(" -> "))]
  ImportCycle(Vec<String>),
  #[error("`{0}` is already defined or imported in this scope")]
  NameCollision(String),
  #[error(
    "Top-level definitions depend on each other in a cycle: {}",
    .0.join(" -> ")
  )]
  CyclicTopLevelDefinitions(Vec<String>),
  #[error(
    "`{0}` values can't be compared with `==`: variant `{1}` holds a `{2}`, \
     which has no `==`"
  )]
  IncomparableEnum(String, String, String),
  #[error("`{0}` is a builtin type and can't be redefined")]
  BuiltinTypeRedefinition(String),
  #[error(
    "`{0}` is a builtin function, so a top-level value can't take its name"
  )]
  BuiltinFunctionRedefinition(String),
  #[error("`{0}` has no member named `{1}`")]
  UnknownModuleMember(String, String),
  #[error("`{0}` is private to its module")]
  PrivateName(String),
  #[error("`{0}` is not a module or enum")]
  NotANamespace(String),
  #[error("Module `{0}` can't be used as a value or type")]
  ModuleUsedAsValue(String),
  #[error(
    "Variable `{0}` cannot be captured: it is already mutably captured by \
    another closure"
  )]
  CaptureAfterMutableCapture(String),
  #[error(
    "Variable `{0}` cannot be mutably captured: it is already captured by \
    another closure"
  )]
  MutableCaptureAfterCapture(String),
  #[error(
    "Variable `{0}` is captured by a closure and cannot be passed as a \
    mutable reference"
  )]
  CapturedVariablePassedAsMutableReference(String),
  #[error(
    "Variable `{0}` has been mutably captured by a closure and cannot be \
    used directly"
  )]
  UseOfMutablyCapturedVariable(String),
  #[error(
    "Variable `{0}` is changed by a closure bound with `let`, which keeps \
     its own copy of it, so `{0}` can't be used directly while that closure \
     is around. Writing the closure directly as an argument of the call \
     that uses it (a statement of its own, calling a function rather than \
     a builtin), rather than binding it with `let`, gives its changes back \
     to `{0}` once the call returns"
  )]
  UseOfVariableCapturedByLetClosure(String),
  #[error(
    "`{0}` is captured by a closure passed to this call and passed to the \
     call by reference too, so the closure and the call would each work \
     on their own copy of it. Pass it one way or the other"
  )]
  CapturedVariableAliasedInCall(String),
}

impl CompileErrorKind {
  pub(crate) fn priority(&self) -> usize {
    use CompileErrorKind::*;
    match self {
      InvalidName | UnboundName(_) => 10,
      ExpectedFunctionFoundNonFunction => 2,
      CouldntInferTypes => 0,
      _ => 1,
    }
  }
}

impl PartialEq for CompileErrorKind {
  fn eq(&self, other: &Self) -> bool {
    match (self, other) {
      (Self::UnrecognizedTypeName(l0), Self::UnrecognizedTypeName(r0)) => {
        l0 == r0
      }
      (Self::InvalidAnnotation(l0), Self::InvalidAnnotation(r0)) => l0 == r0,
      (Self::NoTypeNamed(l0), Self::NoTypeNamed(r0)) => l0 == r0,
      (Self::CantMatchOnType(l0), Self::CantMatchOnType(r0)) => l0 == r0,
      (
        Self::VariantPatternValueCount(l0, l1, l2),
        Self::VariantPatternValueCount(r0, r1, r2),
      ) => l0 == r0 && l1 == r1 && l2 == r2,
      (
        Self::ArrayLookupInvalidArity(l0),
        Self::ArrayLookupInvalidArity(r0),
      ) => l0 == r0,
      (Self::UnrecognizedGeneric(l0), Self::UnrecognizedGeneric(r0)) => {
        l0 == r0
      }
      (Self::UnusedGeneric(l0), Self::UnusedGeneric(r0)) => l0 == r0,
      (Self::InvalidToken(l0), Self::InvalidToken(r0)) => l0 == r0,
      (Self::InvalidTopLevelVar(l0), Self::InvalidTopLevelVar(r0)) => l0 == r0,
      (Self::InvalidDefn(l0), Self::InvalidDefn(r0)) => l0 == r0,
      (
        Self::UnrecognizedTopLevelForm(l0),
        Self::UnrecognizedTopLevelForm(r0),
      ) => l0 == r0,
      (Self::InvalidType(l0), Self::InvalidType(r0)) => l0 == r0,
      (Self::IncompatibleTypes(l0, l1), Self::IncompatibleTypes(r0, r1)) => {
        (l0 == r0 && l1 == r1) || (l0 == r1 && l1 == r0)
      }
      (
        Self::FunctionArgumentTypesIncompatible {
          f: l_f,
          args: l_args,
        },
        Self::FunctionArgumentTypesIncompatible {
          f: r_f,
          args: r_args,
        },
      ) => l_f == r_f && l_args == r_args,
      (
        Self::DuplicateFunctionSignature(l0),
        Self::DuplicateFunctionSignature(r0),
      ) => l0 == r0,
      (
        Self::FunctionSignatureConflictsWithBuiltin(l0),
        Self::FunctionSignatureConflictsWithBuiltin(r0),
      ) => l0 == r0,
      (
        Self::FunctionExpressionHasNonFunctionType(l0),
        Self::FunctionExpressionHasNonFunctionType(r0),
      ) => l0 == r0,
      (Self::UnboundName(l0), Self::UnboundName(r0)) => l0 == r0,
      (Self::ImportCycle(l0), Self::ImportCycle(r0)) => l0 == r0,
      (Self::ImportNotFound(l0), Self::ImportNotFound(r0)) => l0 == r0,
      (Self::NameCollision(l0), Self::NameCollision(r0)) => l0 == r0,
      (
        Self::CyclicTopLevelDefinitions(l0),
        Self::CyclicTopLevelDefinitions(r0),
      ) => l0 == r0,
      (
        Self::IncomparableEnum(l0, l1, l2),
        Self::IncomparableEnum(r0, r1, r2),
      ) => l0 == r0 && l1 == r1 && l2 == r2,
      (Self::AmbiguousOverload(l0), Self::AmbiguousOverload(r0)) => l0 == r0,
      (
        Self::BuiltinTypeRedefinition(l0),
        Self::BuiltinTypeRedefinition(r0),
      ) => l0 == r0,
      (
        Self::BuiltinFunctionRedefinition(l0),
        Self::BuiltinFunctionRedefinition(r0),
      ) => l0 == r0,
      (
        Self::UnknownModuleMember(l0, l1),
        Self::UnknownModuleMember(r0, r1),
      ) => l0 == r0 && l1 == r1,
      (Self::PrivateName(l0), Self::PrivateName(r0)) => l0 == r0,
      (Self::NotANamespace(l0), Self::NotANamespace(r0)) => l0 == r0,
      (Self::ModuleUsedAsValue(l0), Self::ModuleUsedAsValue(r0)) => l0 == r0,
      (Self::WrongArity(l0), Self::WrongArity(r0)) => l0 == r0,
      (
        Self::NoSuchField {
          struct_name: l_struct_name,
          field_name: l_field_name,
        },
        Self::NoSuchField {
          struct_name: r_struct_name,
          field_name: r_field_name,
        },
      ) => l_struct_name == r_struct_name && l_field_name == r_field_name,
      (
        Self::InvalidVariableAnnotation(l0),
        Self::InvalidVariableAnnotation(r0),
      ) => l0 == r0,
      (
        Self::InvalidFunctionAnnotation(l0),
        Self::InvalidFunctionAnnotation(r0),
      ) => l0 == r0,
      (
        Self::AssignmentTargetMustBeVariable(l0),
        Self::AssignmentTargetMustBeVariable(r0),
      ) => l0 == r0,
      (Self::AliasedRefArgs(l0), Self::AliasedRefArgs(r0)) => l0 == r0,
      (
        Self::DynamicFunctionValueNotAllowedHere(l0),
        Self::DynamicFunctionValueNotAllowedHere(r0),
      ) => l0 == r0,
      (
        Self::ClosureMutationThroughImmutableRef(l0),
        Self::ClosureMutationThroughImmutableRef(r0),
      ) => l0 == r0,
      (Self::CopiedStatefulClosure(l0), Self::CopiedStatefulClosure(r0)) => {
        l0 == r0
      }
      (
        Self::ClosureCapturesMutableRefArg(l0),
        Self::ClosureCapturesMutableRefArg(r0),
      ) => l0 == r0,
      (
        Self::EscapingClosureCapturesRefArg(l0),
        Self::EscapingClosureCapturesRefArg(r0),
      ) => l0 == r0,
      (
        Self::UnsatisfiedTypeConstraint(l0, l1),
        Self::UnsatisfiedTypeConstraint(r0, r1),
      ) => l0 == r0 && l1 == r1,
      (Self::MacroError(l0), Self::MacroError(r0)) => l0 == r0,
      (
        Self::CantShadowTopLevelBinding(l0),
        Self::CantShadowTopLevelBinding(r0),
      ) => l0 == r0,
      (
        Self::IncompatibleArraySize(l0, l1),
        Self::IncompatibleArraySize(r0, r1),
      ) => l0 == r0 && l1 == r1,
      (
        Self::WorkgroupSizeOutOfRange(l0),
        Self::WorkgroupSizeOutOfRange(r0),
      ) => l0 == r0,
      (
        Self::IntegerLiteralOutOfRange(l0, l1),
        Self::IntegerLiteralOutOfRange(r0, r1),
      ) => l0 == r0 && l1 == r1,
      (Self::NestedTextureOrSampler(l0), Self::NestedTextureOrSampler(r0)) => {
        l0 == r0
      }
      (
        Self::RuntimeSizedArrayOfDatalessValues(l0),
        Self::RuntimeSizedArrayOfDatalessValues(r0),
      ) => l0 == r0,
      (Self::InvalidWorkgroupSize(l0), Self::InvalidWorkgroupSize(r0)) => {
        l0 == r0
      }
      (
        Self::FragmentExclusiveFunctionOutsideFragment(l0),
        Self::FragmentExclusiveFunctionOutsideFragment(r0),
      ) => l0 == r0,
      (Self::InvalidAddressSpace(l0), Self::InvalidAddressSpace(r0)) => {
        l0 == r0
      }
      (
        Self::DisallowedGroupAndBinding(l0),
        Self::DisallowedGroupAndBinding(r0),
      ) => l0 == r0,
      (
        Self::DisallowedInitializationValue(l0),
        Self::DisallowedInitializationValue(r0),
      ) => l0 == r0,
      (
        Self::VariableFunctionNameCollision(l0),
        Self::VariableFunctionNameCollision(r0),
      ) => l0 == r0,
      (
        Self::InvalidBuiltinAttributeName(l0),
        Self::InvalidBuiltinAttributeName(r0),
      ) => l0 == r0,
      (
        Self::BuiltinArgumentsOnWrongEntry(l0, l1),
        Self::BuiltinArgumentsOnWrongEntry(r0, r1),
      ) => l0 == r0 && l1 == r1,
      (
        Self::BuiltInOperatorTakesNoArguments(l0),
        Self::BuiltInOperatorTakesNoArguments(r0),
      ) => l0 == r0,
      (
        Self::InvalidInterpolationSampling(l0, l1),
        Self::InvalidInterpolationSampling(r0, r1),
      ) => l0 == r0 && l1 == r1,
      (
        Self::NonFlatIntegerInterpolation(l0),
        Self::NonFlatIntegerInterpolation(r0),
      ) => l0 == r0,
      (Self::InvalidStringEscape(l0), Self::InvalidStringEscape(r0)) => {
        l0 == r0
      }
      (Self::InvalidBuiltinType(l0), Self::InvalidBuiltinType(r0)) => l0 == r0,
      (
        Self::InvalidBuiltinStructFieldName(l0),
        Self::InvalidBuiltinStructFieldName(r0),
      ) => l0 == r0,
      (
        Self::DuplicateBuiltinAttribute(l0, l1),
        Self::DuplicateBuiltinAttribute(r0, r1),
      ) => l0 == r0 && l1 == r1,
      (
        Self::InvalidBuiltinForEntryPoint(l0, l1, l2),
        Self::InvalidBuiltinForEntryPoint(r0, r1, r2),
      ) => l0 == r0 && l1 == r1 && l2 == r2,
      (
        Self::InvalidTypeForEntryPoint(l0, l1),
        Self::InvalidTypeForEntryPoint(r0, r1),
      ) => l0 == r0 && l1 == r1,
      (
        Self::CantAssignAttributesToFieldOfType(l0),
        Self::CantAssignAttributesToFieldOfType(r0),
      ) => l0 == r0,
      (
        Self::EntryInputOrOutputMustBeScalarOrStruct(l0),
        Self::EntryInputOrOutputMustBeScalarOrStruct(r0),
      ) => l0 == r0,
      (
        Self::ExpressionAfterControlFlow(l0),
        Self::ExpressionAfterControlFlow(r0),
      ) => l0 == r0,
      (
        Self::PassedReferenceFromInvalidAddressSpace(l0),
        Self::PassedReferenceFromInvalidAddressSpace(r0),
      ) => l0 == r0,
      (
        Self::WrongNumberOfGenericArguments(l0, l1),
        Self::WrongNumberOfGenericArguments(r0, r1),
      ) => l0 == r0 && l1 == r1,
      (Self::TypeDependencyCycle(l0), Self::TypeDependencyCycle(r0)) => {
        l0 == r0
      }
      (
        Self::StorageWriteInVertexShader(l0),
        Self::StorageWriteInVertexShader(r0),
      ) => l0 == r0,
      (
        Self::StorageReadInVertexWrittenInFragment(l0),
        Self::StorageReadInVertexWrittenInFragment(r0),
      ) => l0 == r0,
      (
        Self::TooManyVertexAttributes(l0),
        Self::TooManyVertexAttributes(r0),
      ) => l0 == r0,
      (
        Self::VertexLocationOutOfRange(l0),
        Self::VertexLocationOutOfRange(r0),
      ) => l0 == r0,
      (
        Self::OverlappingVertexLocations(l0),
        Self::OverlappingVertexLocations(r0),
      ) => l0 == r0,
      (
        Self::UnencodableExternalFunctionType(l0),
        Self::UnencodableExternalFunctionType(r0),
      ) => l0 == r0,
      (
        Self::OverloadedExternalFunction(l0),
        Self::OverloadedExternalFunction(r0),
      ) => l0 == r0,
      (
        Self::ExternalFunctionNeedsRunningProgram(l0),
        Self::ExternalFunctionNeedsRunningProgram(r0),
      ) => l0 == r0,
      (
        Self::ExternalFunctionReadsInput(l0, l1),
        Self::ExternalFunctionReadsInput(r0, r1),
      ) => l0 == r0 && l1 == r1,
      (
        Self::ExternalFunctionUsesGpuGlobal(l0, l1),
        Self::ExternalFunctionUsesGpuGlobal(r0, r1),
      ) => l0 == r0 && l1 == r1,
      (
        Self::NonConstantInitializerInShader(l0),
        Self::NonConstantInitializerInShader(r0),
      ) => l0 == r0,
      (Self::ImpureInitializer(l0, l1), Self::ImpureInitializer(r0, r1)) => {
        l0 == r0 && l1 == r1
      }
      (Self::NonConstantArraySize(l0), Self::NonConstantArraySize(r0)) => {
        l0 == r0
      }
      (Self::ArraySizeDividesByZero(l0), Self::ArraySizeDividesByZero(r0)) => {
        l0 == r0
      }
      (Self::NegativeArraySize(l0, l1), Self::NegativeArraySize(r0, r1)) => {
        l0 == r0 && l1 == r1
      }
      (
        Self::VertexDataCountMismatch(l0, l1, l2),
        Self::VertexDataCountMismatch(r0, r1, r2),
      ) => l0 == r0 && l1 == r1 && l2 == r2,
      (
        Self::VertexDataTypeMismatch(l0, l1),
        Self::VertexDataTypeMismatch(r0, r1),
      ) => l0 == r0 && l1 == r1,
      (Self::DrawWritesItsData(l0), Self::DrawWritesItsData(r0)) => l0 == r0,
      (Self::BarrierOutsideCompute(l0), Self::BarrierOutsideCompute(r0)) => {
        l0 == r0
      }
      (
        Self::NonUniformControlFlow(l0, l1),
        Self::NonUniformControlFlow(r0, r1),
      ) => l0 == r0 && l1 == r1,
      (
        Self::WorkgroupUniformLoadOfNonWorkgroupVar(l0),
        Self::WorkgroupUniformLoadOfNonWorkgroupVar(r0),
      ) => l0 == r0,
      (
        Self::IncompatibleRenderEntryPoints(l0),
        Self::IncompatibleRenderEntryPoints(r0),
      ) => l0 == r0,
      _ => core::mem::discriminant(self) == core::mem::discriminant(other),
    }
  }
}

impl Hash for CompileErrorKind {
  fn hash<H: std::hash::Hasher>(&self, state: &mut H) {
    core::mem::discriminant(self).hash(state);
  }
}

impl Eq for CompileErrorKind {}

#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub struct CompileError {
  pub kind: CompileErrorKind,
  pub source_trace: SourceTrace,
}
impl CompileError {
  pub fn new(kind: CompileErrorKind, source_trace: SourceTrace) -> Self {
    Self { kind, source_trace }
  }
  pub fn describe(&self, documents: &EaslMultiDocument) -> String {
    let mut description = match &self.source_trace.primary_position {
      Some(pos) => documents.describe_document_position(pos.clone()),
      None => "[[Internal compiler failure: Couldn't locate source location \
              for error]]"
        .to_string(),
    };
    description += "\n";
    description += &format!("{}", self.kind);
    description += "\n";
    if !self.source_trace.secondary_positions.is_empty() {
      description += "reached via:\n";
      for pos in self.source_trace.secondary_positions.iter() {
        description += &documents.describe_document_position(pos.clone());
        description += "\n";
      }
    }
    description
  }
  pub(crate) fn priority(&self) -> usize {
    self.kind.priority()
  }
}

impl Display for CompileError {
  fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
    self.kind.fmt(f)
  }
}

impl Error for CompileError {}

pub(crate) type CompileResult<T> = Result<T, CompileError>;

pub fn err<T>(
  kind: CompileErrorKind,
  source_trace: SourceTrace,
) -> CompileResult<T> {
  Err(CompileError::new(kind, source_trace))
}

#[derive(Debug, Clone)]
pub struct ErrorLog {
  pub errors: HashSet<CompileError>,
}

impl ErrorLog {
  pub fn new() -> Self {
    Self {
      errors: HashSet::new(),
    }
  }
  pub fn log(&mut self, err: CompileError) {
    self.errors.insert(err);
  }
  pub(crate) fn log_all(
    &mut self,
    errs: impl IntoIterator<Item = CompileError>,
  ) {
    for err in errs.into_iter() {
      self.log(err);
    }
  }
  pub fn is_empty(&self) -> bool {
    self.errors.is_empty()
  }
  pub fn into_iter(self) -> impl Iterator<Item = CompileError> {
    self.errors.into_iter()
  }
  pub fn iter(&self) -> impl Iterator<Item = CompileError> {
    self.clone().into_iter()
  }
  pub fn describe(&self, document: &EaslMultiDocument) -> String {
    self
      .errors
      .iter()
      .map(|e| e.describe(document))
      .collect::<Vec<String>>()
      .join("\n")
  }
  pub fn filter_by_priority(&mut self) {
    if let Some(max_priority) =
      self.errors.iter().map(CompileError::priority).max()
    {
      take(&mut self.errors, |errors| {
        errors
          .into_iter()
          .filter(|e| e.priority() == max_priority)
          .collect()
      });
    }
  }
}

impl From<CompileError> for ErrorLog {
  fn from(e: CompileError) -> Self {
    let mut errors = ErrorLog::new();
    errors.log(e);
    errors
  }
}

impl From<Vec<CompileError>> for ErrorLog {
  fn from(errors: Vec<CompileError>) -> Self {
    ErrorLog {
      errors: errors.into_iter().collect(),
    }
  }
}

#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub enum AnnotationDescription {
  Singular(String),
  Map(Vec<(String, String)>),
  Array(Vec<String>),
  Multiple(Vec<Self>),
}

impl From<Annotation> for AnnotationDescription {
  fn from(annotation: Annotation) -> Self {
    match annotation.kind {
      AnnotationKind::Singular(s, _) => {
        AnnotationDescription::Singular((*s).to_string())
      }
      AnnotationKind::Map(items) => AnnotationDescription::Map(
        items
          .into_iter()
          .map(|(a, _, b, _)| ((*a).to_string(), (*b).to_string()))
          .collect(),
      ),
      AnnotationKind::Multiple(sub_annotations) => {
        AnnotationDescription::Multiple(
          sub_annotations.into_iter().map(|m| m.into()).collect(),
        )
      }
      AnnotationKind::Array(items) => AnnotationDescription::Array(
        items
          .into_iter()
          .map(|(name, _)| name.to_string())
          .collect(),
      ),
    }
  }
}
