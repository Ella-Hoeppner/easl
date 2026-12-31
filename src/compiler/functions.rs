use std::collections::{BTreeSet, HashMap, HashSet};

use std::sync::{Arc, RwLock, Weak};

use take_mut::take;

use crate::compiler::entry::BuiltinIOAttribute;
use crate::compiler::exp_builder::{ExpBuilder, let_around};
use crate::compiler::expression::compile_typed_name;
use crate::compiler::external_functions::ExternalFunction;
use crate::compiler::host_encoding::IoStruct;
use crate::compiler::types::{
  AbstractArraySize, ArraySizeConstants, BufferLayout, ConcreteArraySize,
};
use crate::compiler::vertex_inputs::VertexInputLayout;
use crate::vm::compile::{
  BytecodeCompilationState, CompilePosition, RefArgBinding,
};
use crate::{
  Never,
  compiler::{
    annotation::FunctionAnnotation,
    effects::{Effect, EffectType, UniformitySource},
    entry::{EntryPoint, IOAttributes},
    enums::AbstractEnum,
    expression::arg_list_and_return_type_from_easl_tree,
    program::{CompilerTarget, NameContext, TypeDefs},
    structs::AbstractStructField,
    types::{
      ConstGenericValue, GenericArgument, Variable, VariableKind,
      parse_generic_argument,
    },
    util::compile_word,
    vars::VariableAddressSpace,
  },
  parse::EaslTree,
};

use super::{
  annotation::Annotation,
  error::{
    CompileError, CompileErrorKind::*, CompileResult, ErrorLog, SourceTrace,
    err,
  },
  expression::{ExpKind, ExpressionCompilationPosition, TypedExp},
  program::Program,
  structs::AbstractStruct,
  types::{AbstractType, ExpTypeInfo, Type, TypeConstraint, TypeState},
  util::indent,
};

/// How an entry input crosses the stage boundary when it holds a located
/// bool (see `host_encoding`).
enum EncodedEntryInput {
  /// A struct, passed as its IO copy.
  Struct(IoStruct),
  /// A located bool or bool vector, passed as `u32`s.
  Located,
}

#[derive(Debug, Clone, PartialEq)]
pub(crate) struct FunctionArgumentAnnotation {
  pub var: bool,
  pub ownership: Ownership,
  pub attributes: IOAttributes,
}

impl FunctionArgumentAnnotation {
  pub fn empty(arg_source_trace: SourceTrace) -> Self {
    Self {
      var: false,
      ownership: Ownership::Owned,
      attributes: IOAttributes::empty(arg_source_trace),
    }
  }
}

#[derive(Debug, Clone, PartialEq)]
pub struct TopLevelFunction {
  pub(crate) name_source_trace: SourceTrace,
  pub(crate) arg_names: Vec<(Arc<str>, SourceTrace)>,
  pub(crate) arg_annotations: Vec<FunctionArgumentAnnotation>,
  pub(crate) return_attributes: IOAttributes,
  pub entry_point: Option<EntryPoint>,
  /// A fragment entry the program draws with (`dispatch-render-shaders`),
  /// whose pipelines easl's runtime builds — as opposed to one only
  /// compiled to WGSL for another host's pipelines.
  pub dispatched: bool,
  pub directly_user_written: bool,
  /// Marked `@external`: the embedding host calls it. Rename families
  /// (overload separation, reference monomorphization) keep it, so it
  /// identifies the function through every pass; a derived function
  /// doesn't.
  pub(crate) external: Option<ExternalFunction>,
  /// A vertex entry's data parameters' layouts, in order, once
  /// `Program::resolve_vertex_inputs` has run.
  pub(crate) vertex_inputs: Vec<VertexInputLayout>,
  /// Struct parameters this vertex entry flattens because another entry
  /// infers different locations for the struct.
  pub(crate) flattened_vertex_params: Vec<usize>,
  pub expression: TypedExp,
}

/// What a higher-order specialization specializes: `callee` with its
/// function-typed argument `argument_index` fixed to `inlined`. This, not
/// the name, identifies a specialization: overload separation leaves
/// function-typed arguments out of names, so distinct specializations can
/// share one. Functions are held weakly (a specialization doesn't keep what
/// it came from alive), which still pins their allocations, so identity
/// comparisons can't be fooled by a reused address.
#[derive(Debug, Clone)]
pub(crate) struct SpecializationOrigin {
  callee: Weak<RwLock<TopLevelFunction>>,
  argument_index: usize,
  inlined: InlinedFunction,
}

#[derive(Debug, Clone)]
enum InlinedFunction {
  Composite(Weak<RwLock<TopLevelFunction>>),
  Builtin(Box<AbstractFunctionSignature>),
}

impl SpecializationOrigin {
  pub fn new(
    callee: &Arc<RwLock<TopLevelFunction>>,
    argument_index: usize,
    inlined: &AbstractFunctionSignature,
  ) -> Self {
    Self {
      callee: Arc::downgrade(callee),
      argument_index,
      inlined: match &inlined.implementation {
        FunctionImplementationKind::Composite(implementation) => {
          InlinedFunction::Composite(Arc::downgrade(implementation))
        }
        _ => InlinedFunction::Builtin(Box::new(inlined.clone())),
      },
    }
  }
}

impl PartialEq for SpecializationOrigin {
  fn eq(&self, other: &Self) -> bool {
    Weak::ptr_eq(&self.callee, &other.callee)
      && self.argument_index == other.argument_index
      && match (&self.inlined, &other.inlined) {
        (InlinedFunction::Composite(a), InlinedFunction::Composite(b)) => {
          Weak::ptr_eq(a, b)
        }
        (InlinedFunction::Builtin(a), InlinedFunction::Builtin(b)) => a == b,
        _ => false,
      }
  }
}

impl TopLevelFunction {
  /// Makes owned parameters the body passes by reference addressable, by
  /// shadowing each with a `@var` local copy — function parameters aren't
  /// addressable in WGSL. The counterpart of deexpressionification's
  /// parameter rebinding, for parameters that become owned after it (a
  /// stateful function value read out of an array parameter, a scope
  /// parameter whose variant takes it by value).
  pub(crate) fn make_referenced_params_addressable(
    &mut self,
    names: &RwLock<NameContext>,
  ) {
    let Some(Type::Function(sig)) =
      self.expression.data.kind.try_unwrap_known()
    else {
      return;
    };
    let ExpKind::Function(arg_names, body) = &mut self.expression.kind else {
      return;
    };
    let owned_params: HashMap<Arc<str>, usize> = arg_names
      .iter()
      .enumerate()
      .filter(|(i, _)| {
        sig.args.get(*i).is_some_and(|(a, _)| {
          a.var_type.ownership == Ownership::Owned
            && a.kind != VariableKind::Var
        })
      })
      .map(|(i, (n, _))| (n.clone(), i))
      .collect();
    let mut referenced: BTreeSet<usize> = BTreeSet::new();
    let _ = body.walk(&mut |e| {
      if let ExpKind::Application(f, args) = &e.kind
        && let Some(Type::Function(callee)) = f.data.kind.try_unwrap_known()
      {
        for (a, (param, _)) in args.iter().zip(callee.args.iter()) {
          if param.var_type.ownership != Ownership::Owned
            && let Some(root) = a.name_or_inner_accessed_name()
            && let Some(i) = owned_params.get(root)
          {
            referenced.insert(*i);
          }
        }
      }
      Ok::<bool, Never>(true)
    });
    if referenced.is_empty() {
      return;
    }
    let mut bindings = vec![];
    for i in referenced {
      let (name, source) = arg_names[i].clone();
      let incoming = names.write().unwrap().gensym(&format!("{name}_in"));
      arg_names[i].0 = incoming.clone();
      let t = sig.args[i].0.var_type.unwrap_known();
      bindings.push((
        name,
        source.clone(),
        VariableKind::Var,
        ExpBuilder::at(&source).name(&incoming, &t),
      ));
    }
    take(body.as_mut(), |body| let_around(bindings, body));
    let ExpKind::Function(expression_names, _) = &self.expression.kind else {
      unreachable!()
    };
    self.arg_names = expression_names.clone();
  }
  pub(crate) fn derived_from(&self) -> Self {
    let mut derived = self.clone();
    derived.directly_user_written = false;
    derived.external = None;
    derived
  }
  /// Removes every unitlike argument from this function's own arg lists —
  /// the expression's arg names, its function type's args, and the
  /// `arg_names`/`arg_annotations` metadata — with the indices determined
  /// from the function type's own argument types. Idempotent: a second
  /// call finds no unitlike entries left and does nothing. That matters
  /// because several call sites' ancestor signatures can share one
  /// implementation Arc (HoF inlining reuses specializations),
  /// so this runs once per call site; a removal driven by a caller's
  /// indices instead of these lists' own contents over-removed here,
  /// nondeterministically with registry iteration order.
  pub(crate) fn remove_unitlike_arguments(&mut self, names: &mut NameContext) {
    let mut removed_indices: Vec<usize> = vec![];
    self.expression.data.as_known_mut(|t| {
      if let Type::Function(function_signature) = t {
        removed_indices = (0..function_signature.args.len())
          .rev()
          .filter(|i| {
            function_signature.args[*i]
              .0
              .var_type
              .unwrap_known()
              .is_unitlike(names)
          })
          .collect();
        for i in removed_indices.iter() {
          function_signature.args.remove(*i);
        }
      }
    });
    let ExpKind::Function(expression_arg_names, _) = &mut self.expression.kind
    else {
      panic!()
    };
    for i in removed_indices {
      expression_arg_names.remove(i);
      self.arg_names.remove(i);
      self.arg_annotations.remove(i);
    }
  }
}

#[derive(Debug, Clone)]
pub enum FunctionImplementationKind {
  Builtin {
    effect_type: EffectType,
    target_configuration: FunctionTargetConfiguration,
    target_specific_emulations: HashSet<CompilerTarget>,
  },
  StructConstructor,
  EnumConstructor(Arc<str>),
  Composite(Arc<RwLock<TopLevelFunction>>),
}
impl PartialEq for FunctionImplementationKind {
  fn eq(&self, other: &Self) -> bool {
    match (self, other) {
      (
        FunctionImplementationKind::Builtin {
          effect_type: a_et,
          target_configuration: a_tc,
          target_specific_emulations: a_tse,
        },
        FunctionImplementationKind::Builtin {
          effect_type: b_et,
          target_configuration: b_tc,
          target_specific_emulations: b_tse,
        },
      ) => a_et == b_et && a_tc == b_tc && a_tse == b_tse,
      (
        FunctionImplementationKind::StructConstructor,
        FunctionImplementationKind::StructConstructor,
      ) => true,
      (
        FunctionImplementationKind::EnumConstructor(a),
        FunctionImplementationKind::EnumConstructor(b),
      ) => a == b,
      (
        FunctionImplementationKind::Composite(a),
        FunctionImplementationKind::Composite(b),
      ) => *a.read().unwrap() == *b.read().unwrap(),
      _ => false,
    }
  }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum RefMutability {
  Immutable,
  Mutable,
}

#[derive(Debug, Clone, Copy, PartialEq)]
pub enum Ownership {
  Owned,
  Reference,
  MutableReference,
  /// A reference monomorphized to a concrete address space. The
  /// mutability of the `@ref` it came from rides along — the runtimes
  /// need it to decide write-back emission, and the pre-monomorphization
  /// `Reference`/`MutableReference` distinction is otherwise erased.
  Pointer(VariableAddressSpace, RefMutability),
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum SpecialCasedBuiltinFunction {
  Print,
  ZeroedArray,
}

/// The builtins that stand in for function values until
/// defunctionalization (`function_values`): wrapping a static function as a
/// boxed value, lending a static closure to a boxed parameter, and calling a
/// boxed value. They're recognized by this, never by name, so their
/// (generated) names can't be confused with a user's.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum FunctionBoxOp {
  Make,
  Borrow,
  Apply,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum FunctionTargetConfiguration {
  Default,
  FunctionBox(FunctionBoxOp),
  SpecialCased(SpecialCasedBuiltinFunction),
  BuiltinAttributeLookup(BuiltinIOAttribute),
  /// A builtin that's a pure alias of another builtin (e.g. the `into`
  /// conversion overloads, which alias the cast/constructor builtins).
  /// `rewrite_aliased_builtin_calls` replaces every resolved call to one
  /// of these with a call to the target builtin right after type
  /// inference, so no backend ever sees the alias name.
  AliasedBuiltin(&'static str),
}

#[derive(Debug, Clone, PartialEq)]
pub struct AbstractFunctionSignature {
  pub name: Arc<str>,
  pub(crate) generic_args: Vec<(Arc<str>, GenericArgument, SourceTrace)>,
  pub arg_types: Vec<(AbstractType, Ownership)>,
  pub return_type: AbstractType,
  pub implementation: FunctionImplementationKind,
  pub associative: bool,
  /// For the associative vector signatures of `+` and `*`: an application
  /// with more than two arguments may give some of them as scalars of the
  /// vector's element type (`(* v 0.5 0.5)`), as long as one is the
  /// vector. Associative expansion then gives each two-argument step the
  /// overload its operands take (vector-scalar, scalar-vector, or
  /// scalar-scalar). A stopgap until variadic functions with bounded
  /// argument types can express this.
  pub(crate) scalar_operands: bool,
  pub(crate) captured_scope: Option<AbstractStruct>,
  pub entry_point: Option<EntryPoint>,
  /// For a higher-order specialization, what it specializes; call sites
  /// needing the same specialization find it in the registry by this.
  pub(crate) specialized_from: Option<SpecializationOrigin>,
}

impl Default for AbstractFunctionSignature {
  fn default() -> Self {
    Self {
      name: "".into(),
      generic_args: vec![],
      arg_types: vec![],
      return_type: AbstractType::Unit,
      implementation: FunctionImplementationKind::Builtin {
        effect_type: EffectType::empty(),
        target_configuration: FunctionTargetConfiguration::Default,
        target_specific_emulations: HashSet::new(),
      },
      associative: false,
      scalar_operands: false,
      captured_scope: None,
      entry_point: None,
      specialized_from: None,
    }
  }
}

pub(crate) fn is_vec_name(name: &str) -> bool {
  matches!(
    name,
    "vec2"
      | "vec3"
      | "vec4"
      | "vec2f"
      | "vec3f"
      | "vec4f"
      | "vec2i"
      | "vec3i"
      | "vec4i"
      | "vec2u"
      | "vec3u"
      | "vec4u"
      | "vec2b"
      | "vec3b"
      | "vec4b"
  )
}

pub(crate) fn extract_vec_size(name: &str) -> Option<usize> {
  match name {
    "vec2" | "vec2f" | "vec2i" | "vec2u" | "vec2b" => Some(2usize),
    "vec3" | "vec3f" | "vec3i" | "vec3u" | "vec3b" => Some(3usize),
    "vec4" | "vec4f" | "vec4i" | "vec4u" | "vec4b" => Some(4usize),
    _ => None,
  }
}

pub(crate) fn extract_mat_size(name: &str) -> Option<(usize, usize)> {
  if name.len() < 6 || !name.starts_with("mat") {
    return None;
  }
  let bytes = name.as_bytes();
  if bytes[4] != b'x' {
    return None;
  }
  let cols = (bytes[3] as char).to_digit(10)? as usize;
  let rows = (bytes[5] as char).to_digit(10)? as usize;
  if !(2..=4).contains(&cols) || !(2..=4).contains(&rows) {
    return None;
  }
  if name.len() > 6 {
    if name.len() > 7 {
      return None;
    }
    match bytes[6] {
      b'f' | b'i' | b'u' => {}
      _ => return None,
    }
  }
  Some((cols, rows))
}

impl AbstractFunctionSignature {
  /// This function's name, if it's a builtin WGSL requires to be called in
  /// uniform control flow: a barrier, or one that takes derivatives (all
  /// the fragment-only builtins).
  pub(crate) fn uniform_control_builtin(&self) -> Option<Arc<str>> {
    let FunctionImplementationKind::Builtin { effect_type, .. } =
      &self.implementation
    else {
      return None;
    };
    effect_type
      .0
      .iter()
      .any(|e| {
        matches!(e, Effect::Barrier(_) | Effect::FragmentExclusiveFunction(_))
      })
      .then(|| self.name.clone())
  }
  /// The names of this function's const generics, which its body can read
  /// as `u32` values.
  pub(crate) fn const_generic_names(&self) -> Vec<Arc<str>> {
    self
      .generic_args
      .iter()
      .filter(|(_, generic_arg, _)| {
        matches!(generic_arg, GenericArgument::Constant)
      })
      .map(|(name, _, _)| name.clone())
      .collect()
  }
  pub(crate) fn is_builtin_vector_constructor(&self) -> bool {
    matches!(
      &self.implementation,
      FunctionImplementationKind::Builtin { .. }
    ) && is_vec_name(&*self.name)
  }
  pub(crate) fn reference_arg_positions(&self) -> Vec<usize> {
    self
      .arg_types
      .iter()
      .enumerate()
      .filter_map(|(i, (_, ownership))| match ownership {
        Ownership::Reference | Ownership::MutableReference => Some(i),
        _ => None,
      })
      .collect()
  }
  pub(crate) fn remove_unitlike_arguments(&mut self, names: &mut NameContext) {
    if let FunctionImplementationKind::Composite(implementation) =
      &self.implementation
    {
      take(&mut self.arg_types, |arg_types| {
        arg_types
          .into_iter()
          .filter(|(t, _)| !t.is_unitlike(names))
          .collect()
      });
      implementation
        .write()
        .unwrap()
        .remove_unitlike_arguments(names);
    }
  }
  pub(crate) fn inline_def_array_sizes(&mut self, sizes: &ArraySizeConstants) {
    for (arg_type, _) in self.arg_types.iter_mut() {
      arg_type
        .walk_mut(&mut |t| {
          match t {
            AbstractType::AbstractArray { size, .. } => {
              if let AbstractArraySize::Constant(constant_name) = size
                && let Some(n) = sizes.resolve(constant_name)
              {
                *size = AbstractArraySize::Literal(n);
              }
            }
            AbstractType::Type(t) => t.inline_def_array_sizes(sizes),
            _ => {}
          }
          Ok::<bool, Never>(true)
        })
        .unwrap();
    }
    self
      .return_type
      .walk_mut(&mut |t| {
        match t {
          AbstractType::AbstractArray { size, .. } => {
            if let AbstractArraySize::Constant(constant_name) = size
              && let Some(n) = sizes.resolve(constant_name)
            {
              *size = AbstractArraySize::Literal(n);
            }
          }
          AbstractType::Type(t) => t.inline_def_array_sizes(sizes),
          _ => {}
        }
        Ok::<bool, Never>(true)
      })
      .unwrap();
  }
  pub(crate) fn representative_type(
    &self,
    names: &mut NameContext,
  ) -> AbstractStruct {
    if let Some(captured_scope) = &self.captured_scope {
      return captured_scope.clone();
    }
    let name = names
      .get_monomorphized_name(self.name.clone(), vec!["Representative".into()]);
    let source_trace = match &self.implementation {
      FunctionImplementationKind::Composite(f) => {
        f.read().unwrap().name_source_trace.clone()
      }
      _ => SourceTrace::empty(),
    };
    AbstractStruct {
      name: (name.clone(), source_trace.clone()),
      filled_generics: HashMap::new(),
      fields: vec![AbstractStructField {
        attributes: IOAttributes::empty(source_trace.clone()),
        name,
        field_type: AbstractType::Unit,
        source_trace: source_trace.clone(),
      }],
      generic_args: vec![],
      abstract_ancestor: None,
      source_trace,
      opaque: false,
    }
  }
  pub(crate) fn from_defn_ast(
    mut children_iter: impl Iterator<Item = EaslTree>,
    first_child_source_trace: SourceTrace,
    parens_source_trace: SourceTrace,
    annotation: Option<Annotation>,
    program: &Program,
    errors: &mut ErrorLog,
  ) -> Option<Self> {
    use crate::parse::Encloser::*;
    use fsexp::syntax::EncloserOrOperator::*;
    let Some(name_ast) = children_iter.next() else {
      errors.log(CompileError::new(
        InvalidDefn("Missing Name".into()),
        parens_source_trace.clone(),
      ));
      return None;
    };
    let fn_and_generic_names: Option<(
      Arc<str>,
      SourceTrace,
      Vec<(Arc<str>, GenericArgument, SourceTrace)>,
    )> = match name_ast {
      EaslTree::Leaf(pos, name) => Some((name.into(), pos.into(), vec![])),
      EaslTree::Inner((_, Encloser(Parens)), subtrees) => {
        let mut subtrees_iter = subtrees.into_iter();
        if let Some(EaslTree::Leaf(pos, name)) = subtrees_iter.next() {
          match subtrees_iter
            .map(|subtree| {
              parse_generic_argument(subtree, &program.typedefs, &vec![])
            })
            .collect::<CompileResult<Vec<_>>>()
          {
            Ok(generic_args) => Some((name.into(), pos.into(), generic_args)),
            Err(e) => {
              errors.log(e);
              None
            }
          }
        } else {
          errors.log(CompileError::new(
            InvalidDefn("Invalid name".into()),
            first_child_source_trace,
          ));
          None
        }
      }
      _ => {
        errors.log(CompileError::new(
          InvalidDefn(
            "Expected name or parens with name and generic arguments".into(),
          ),
          first_child_source_trace,
        ));
        None
      }
    };
    let Some((fn_name, fn_name_source, generic_args)) = fn_and_generic_names
    else {
      return None;
    };
    let Some(arg_list_ast) = children_iter.next() else {
      errors.log(CompileError::new(
        InvalidDefn("Missing Argument List".into()),
        parens_source_trace.clone(),
      ));
      return None;
    };
    let skolems = generic_args
      .iter()
      .map(|(name, arg, _)| (name.clone(), arg.type_constraints()))
      .collect();

    if let Some((
      source_path,
      arg_names,
      arg_types,
      arg_annotations,
      return_info,
    )) = arg_list_and_return_type_from_easl_tree(
      arg_list_ast,
      &program.typedefs,
      &skolems,
      errors,
    ) {
      let arg_types: Vec<AbstractType> = match arg_types
        .into_iter()
        .map(|x| {
          x.ok_or_else(|| {
            CompileError::new(FunctionArgMissingType, source_path.clone())
          })
        })
        .collect::<CompileResult<Vec<_>>>()
      {
        Ok(t) => t,
        Err(e) => {
          errors.log(e);
          return None;
        }
      };
      let (return_type, return_source, return_annotation) = return_info
        .unwrap_or_else(|| (AbstractType::Unit, source_path.clone(), None));
      match return_type.concretize(
        &skolems,
        &program.typedefs,
        source_path.clone().into(),
      ) {
        Ok(concrete_return_type) => {
          match arg_types
            .iter()
            .zip(arg_annotations.iter())
            .map(|(t, annotation)| {
              let ownership = annotation.ownership;
              let mut typestate: ExpTypeInfo = t
                .concretize(
                  &skolems,
                  &program.typedefs,
                  source_path.clone().into(),
                )?
                .known()
                .into();
              typestate.ownership = ownership;
              Ok((
                (
                  Variable {
                    var_type: typestate,
                    kind: if annotation.var {
                      VariableKind::Var
                    } else {
                      VariableKind::Let
                    },
                  },
                  if let AbstractType::Generic(generic_name) = t {
                    generic_args
                      .iter()
                      .find_map(|(name, generic_arg, _)| {
                        if let GenericArgument::Type(constraints) = generic_arg
                          && generic_name == name
                        {
                          Some(constraints.clone())
                        } else {
                          None
                        }
                      })
                      .unwrap_or(vec![])
                  } else {
                    vec![]
                  },
                ),
                ownership,
              ))
            })
            .collect::<CompileResult<(
              Vec<(Variable, Vec<TypeConstraint>)>,
              Vec<Ownership>,
            )>>() {
            Ok((concrete_args, arg_ownerships)) => {
              match TypedExp::function_from_body_tree(
                source_path.clone(),
                children_iter.collect(),
                concrete_return_type.known().into(),
                arg_names.clone(),
                concrete_args,
                &program.typedefs,
                &skolems,
                &mut program.names.write().unwrap(),
              ) {
                Ok(expression) => {
                  let parsed_annotation = if let Some(annotation) = &annotation
                  {
                    match annotation.validate_as_function_annotation() {
                      Ok(is_associative) => is_associative,
                      Err(e) => {
                        errors.log(e);
                        FunctionAnnotation::default()
                      }
                    }
                  } else {
                    FunctionAnnotation::default()
                  };
                  let return_attributes =
                    if let Some(return_annotation) = return_annotation {
                      let (attributes, residual) =
                        IOAttributes::parse_from_annotation(
                          return_annotation,
                          None,
                          errors,
                        );
                      if !residual.is_empty() {
                        errors.log(CompileError {
                          kind: InvalidReturnAnnotations,
                          source_trace: source_path.clone(),
                        });
                      }
                      attributes
                    } else {
                      IOAttributes::empty(return_source)
                    };
                  let implementation = FunctionImplementationKind::Composite(
                    Arc::new(RwLock::new(TopLevelFunction {
                      name_source_trace: fn_name_source,
                      arg_names,
                      arg_annotations,
                      return_attributes,
                      entry_point: parsed_annotation.entry,
                      dispatched: false,
                      directly_user_written: true,
                      external: parsed_annotation
                        .external
                        .then(|| ExternalFunction::declared(fn_name.clone())),
                      vertex_inputs: vec![],
                      flattened_vertex_params: vec![],
                      expression,
                    })),
                  );
                  return Some(AbstractFunctionSignature {
                    name: fn_name,
                    generic_args,
                    arg_types: arg_types
                      .into_iter()
                      .zip(arg_ownerships)
                      .collect(),
                    return_type,
                    implementation,
                    associative: parsed_annotation.associative,
                    scalar_operands: false,
                    entry_point: parsed_annotation.entry,
                    specialized_from: None,
                    captured_scope: None,
                  });
                }
                Err(e) => errors.log(e),
              }
            }
            Err(e) => {
              errors.log(e);
            }
          }
        }
        Err(e) => {
          errors.log(e);
        }
      }
    }
    None
  }
  /// Whether a function value passed as argument `index` is used only
  /// during the call: the body only calls that parameter, or passes it
  /// directly to functions that use it only during their calls. A closure
  /// passed there is done with its captured variables when the call
  /// returns (see `TypedExp::call_scoped_closures`). A body some pass is
  /// rewriting counts as keeping it.
  pub(crate) fn uses_argument_only_during_call(&self, index: usize) -> bool {
    let FunctionImplementationKind::Composite(implementation) =
      &self.implementation
    else {
      return false;
    };
    let Ok(implementation) = implementation.try_read() else {
      return false;
    };
    let ExpKind::Function(arg_names, body) = &implementation.expression.kind
    else {
      return false;
    };
    let call_scoped = implementation.expression.call_scoped_closures();
    arg_names.get(index).is_some_and(|(param, _)| {
      body.uses_name_only_as_callee(param, &call_scoped)
    })
  }
  /// Whether this function may write through its argument `index`: a
  /// builtin taking it by mutable reference may, a composite one when its
  /// body writes a place rooted at the parameter (`TypedExp::place_writes`,
  /// following calls up to a bounded `depth`, past which it may).
  pub(crate) fn may_write_argument(&self, index: usize, depth: usize) -> bool {
    const MAX_DEPTH: usize = 64;
    let FunctionImplementationKind::Composite(implementation) =
      &self.implementation
    else {
      return true;
    };
    if depth > MAX_DEPTH {
      return true;
    }
    let Ok(implementation) = implementation.try_read() else {
      return true;
    };
    let ExpKind::Function(arg_names, body) = &implementation.expression.kind
    else {
      return true;
    };
    arg_names.get(index).is_none_or(|(param, _)| {
      body
        .place_writes(param, depth)
        .is_none_or(|fields| !fields.is_empty())
    })
  }
  pub(crate) fn has_uninlined_higher_order_arguments(&self) -> bool {
    self.arg_types.iter().any(|(t, _)| {
      if let AbstractType::Type(Type::Function(f)) = t
        && f.abstract_ancestor.is_none()
      {
        true
      } else {
        false
      }
    })
  }
  pub(crate) fn normalized_signature(
    &self,
  ) -> (Vec<Vec<TypeConstraint>>, Vec<AbstractType>, AbstractType) {
    let mut used_generic_names = vec![];
    for (t, _) in self.arg_types.iter() {
      t.track_generic_names(&mut used_generic_names);
    }
    self
      .return_type
      .track_generic_names(&mut used_generic_names);
    let generic_name_order: Vec<Arc<str>> = {
      let mut duplicate_generic_names = HashSet::new();
      used_generic_names
        .into_iter()
        .filter_map(|name| {
          if duplicate_generic_names.contains(&name) {
            None
          } else {
            duplicate_generic_names.insert(name.clone());
            Some(name)
          }
        })
        .collect()
    };
    let ordered_type_constraints: Vec<Vec<TypeConstraint>> = generic_name_order
      .iter()
      .map(|name| {
        self
          .generic_args
          .iter()
          .find_map(|(generic_name, generic_arg, _)| {
            if let GenericArgument::Type(constraints) = generic_arg
              && generic_name == name
            {
              Some(constraints.clone())
            } else {
              None
            }
          })
          .unwrap()
      })
      .collect();
    let rename_generics = |mut t: AbstractType| {
      for (i, name) in generic_name_order.iter().enumerate() {
        t = t.rename_generic(name, &format!("{i}"));
      }
      t
    };
    (
      ordered_type_constraints,
      self
        .arg_types
        .iter()
        .map(|(t, _)| rename_generics(t.clone()))
        .collect(),
      rename_generics(self.return_type.clone()),
    )
  }
  pub(crate) fn arg_names(
    &self,
    source_trace: &SourceTrace,
  ) -> CompileResult<Vec<(Arc<str>, SourceTrace)>> {
    if let FunctionImplementationKind::Composite(f) = &self.implementation {
      Ok(f.read().unwrap().arg_names.clone())
    } else {
      err(ExpectedCompositeFunction, source_trace.clone())
    }
  }
  pub fn implementation(
    &self,
    source_trace: SourceTrace,
  ) -> CompileResult<TopLevelFunction> {
    if let FunctionImplementationKind::Composite(f) = &self.implementation {
      Ok(f.read().unwrap().clone())
    } else {
      err(ExpectedCompositeFunction, source_trace)
    }
  }
  pub(crate) fn generate_monomorphized(
    &self,
    arg_types: Vec<Type>,
    return_type: Type,
    base_program: &Program,
    new_program: &mut Program,
    target: CompilerTarget,
    source_trace: SourceTrace,
  ) -> CompileResult<Self> {
    let mut monomorphized = self.clone();
    let mut generic_type_bindings = HashMap::new();
    let mut generic_constant_bindings = HashMap::new();
    for i in 0..self.arg_types.len() {
      self.arg_types[i].0.extract_generic_bindings(
        &arg_types[i],
        &mut generic_type_bindings,
        &mut generic_constant_bindings,
      );
    }
    self.return_type.extract_generic_bindings(
      &return_type,
      &mut generic_type_bindings,
      &mut generic_constant_bindings,
    );
    let generic_arg_names = self
      .generic_args
      .iter()
      .map(|(arg, generic_arg, _)| match generic_arg {
        GenericArgument::Type(bounds) => {
          let Some(generic_type) = generic_type_bindings.get(arg) else {
            return err(CouldntInferTypes, source_trace.clone());
          };
          if let Some(unsatisfied_bound) = bounds
            .iter()
            .find(|constraint| !generic_type.satisfies_constraint(constraint))
          {
            err(
              UnsatisfiedTypeConstraint(
                generic_type.clone().into(),
                unsatisfied_bound.clone().into(),
              ),
              source_trace.clone(),
            )
          } else {
            Ok(
              generic_type
                .monomorphized_name(
                  &mut new_program.names.write().unwrap(),
                  target,
                )
                .into(),
            )
          }
        }
        GenericArgument::Constant => match generic_constant_bindings.get(arg) {
          Some(value) => Ok(format!("{value}").into()),
          None => err(CouldntInferTypes, source_trace.clone()),
        },
      })
      .collect::<CompileResult<Vec<Arc<str>>>>()?;
    monomorphized.name = new_program
      .names
      .write()
      .unwrap()
      .get_monomorphized_name(self.name.clone(), generic_arg_names);
    monomorphized.generic_args = vec![];
    for t in monomorphized
      .arg_types
      .iter_mut()
      .map(|(t, _)| t)
      .chain(std::iter::once(&mut monomorphized.return_type))
    {
      take(t, |t| {
        t.fill_abstract_generics(
          &generic_type_bindings
            .iter()
            .map(|(a, b)| (a.clone(), AbstractType::Type(b.clone())))
            .collect::<HashMap<_, _>>(),
        )
        .fill_const_generics(&generic_constant_bindings)
      })
    }
    if let FunctionImplementationKind::Composite(monomorphized_fn) =
      &mut monomorphized.implementation
    {
      let mut new_fn = monomorphized_fn.read().unwrap().derived_from();
      // `derived_from` shares unification-variable Arcs with the generic
      // template; snapshot them into owned types first so `replace_skolems`
      // doesn't rewrite a skolem through an Arc shared with the template or a
      // sibling specialization (which leaked one specialization's element type
      // into another — see `TypeState::snapshot_owned`).
      new_fn.expression.snapshot_types();
      let replacement_pairs: HashMap<Arc<str>, Type> = generic_type_bindings
        .iter()
        .map(|(x, y)| (x.clone(), y.clone()))
        .collect();
      new_fn.expression.replace_skolems(&replacement_pairs);
      new_fn
        .expression
        .replace_const_generic_skolems(&generic_constant_bindings);
      new_fn
        .expression
        .fill_const_generic_values(&generic_constant_bindings);
      new_fn
        .expression
        .monomorphize(base_program, new_program, target)?;
      std::mem::swap(monomorphized_fn, &mut Arc::new(RwLock::new(new_fn)));
    } else {
      panic!("attempted to monomorphize non-composite abstract function")
    }
    Ok(monomorphized)
  }
  pub(crate) fn generate_higher_order_argument_inlined_version(
    &self,
    f_name: Arc<str>,
    argument_index: usize,
    signature: Arc<RwLock<AbstractFunctionSignature>>,
    ctx: &mut Program,
    source_trace: &SourceTrace,
  ) -> CompileResult<Self> {
    let mut implementation =
      self.implementation(source_trace.clone())?.derived_from();
    let arg_name = &self.arg_names(source_trace)?[argument_index].0;
    let inlined_fn_name = &signature.read().unwrap().name;
    if let TypeState::Known(Type::Function(f)) =
      &mut implementation.expression.data.kind
    {
      f.args[argument_index].0.kind = VariableKind::Var;
      if signature.read().unwrap().captured_scope.is_some() {
        f.args[argument_index].0.var_type.ownership =
          Ownership::MutableReference;
      }
      let f_arg = &mut f.args[argument_index].0.var_type.kind;
      if let TypeState::Known(Type::Function(f_arg)) = f_arg {
        f_arg.abstract_ancestor = Some(signature.clone());
      }
    } else {
      panic!()
    }
    implementation
      .expression
      .walk_mut(&mut |exp| -> Result<bool, Never> {
        match &mut exp.kind {
          ExpKind::Application(f_name, args) => {
            let ExpKind::Name(name) = &mut f_name.kind else {
              panic!()
            };
            if let Some(captured_scope) =
              &signature.read().unwrap().captured_scope
              && name == arg_name
            {
              f_name.data.as_known_mut(|f_type| {
                let Type::Function(f) = f_type else { panic!() };
                let new_arg_type = AbstractType::AbstractStruct(Arc::new(
                  captured_scope.clone(),
                ))
                .concretize(&vec![], &ctx.typedefs, f_name.source_trace.clone())
                .unwrap();
                args.push(
                  ExpBuilder::at(&f_name.source_trace)
                    .name(name, &new_arg_type),
                );
                *name = inlined_fn_name.clone();
                // The scope is passed by mutable reference (a stateful
                // closure advances it), as at every call that appends one.
                let mut var_type: ExpTypeInfo = new_arg_type.known().into();
                var_type.ownership = Ownership::MutableReference;
                f.args.push((
                  Variable {
                    var_type,
                    kind: VariableKind::Var,
                  },
                  vec![],
                ));
                f.abstract_ancestor = Some(signature.clone());
              });
            }
            Ok(true)
          }
          ExpKind::Name(name) => {
            if name == arg_name {
              exp.data.as_known_mut(|exp_type| {
                if let Type::Function(f) = exp_type {
                  if signature.read().unwrap().captured_scope.is_none() {
                    *name = inlined_fn_name.clone();
                  }
                  f.abstract_ancestor = Some(signature.clone());
                }
              });
              exp.data.ownership = Ownership::MutableReference;
            }
            Ok(true)
          }
          _ => Ok(true),
        }
      })
      .unwrap();
    let mut arg_types = self.arg_types.clone();
    let (AbstractType::Type(Type::Function(f)), ownership) =
      &mut arg_types[argument_index]
    else {
      panic!("tried to inline higher order fn for non-fn argument type");
    };
    if signature.read().unwrap().captured_scope.is_some() {
      *ownership = Ownership::MutableReference;
    }
    f.abstract_ancestor = Some(signature.clone());
    Ok(AbstractFunctionSignature {
      name: ctx
        .names
        .write()
        .unwrap()
        .gensym(&format!("{f_name}_{inlined_fn_name}")),
      generic_args: self.generic_args.clone(),
      arg_types,
      return_type: self.return_type.clone(),
      implementation: FunctionImplementationKind::Composite(Arc::new(
        RwLock::new(implementation),
      )),
      associative: self.associative,
      scalar_operands: self.scalar_operands,
      captured_scope: self.captured_scope.clone(),
      entry_point: self.entry_point,
      specialized_from: None,
    })
  }
  /// The bounds on the type generic `name` (its last declaration's, like
  /// the unification variable `concretize` binds it to).
  fn generic_constraints(&self, name: &Arc<str>) -> Vec<TypeConstraint> {
    self
      .generic_args
      .iter()
      .rev()
      .find_map(|(generic_name, generic_arg, _)| match generic_arg {
        GenericArgument::Type(bounds) if generic_name == name => {
          Some(bounds.clone())
        }
        _ => None,
      })
      .expect("unrecognized generic")
  }
  /// Whether `FunctionSignature::are_args_compatible` can accept arguments
  /// of these types for a concretization of this signature: false only when
  /// it rejects every concretization, either by arity or by a parameter
  /// whose concrete form doesn't depend on generics
  /// (`AbstractType::may_be_compatible_with`).
  pub(crate) fn may_accept_arguments(
    &self,
    arg_types: &[&mut TypeState],
  ) -> bool {
    if arg_types.len() == self.arg_types.len() {
      self
        .arg_types
        .iter()
        .zip(arg_types)
        .all(|((t, _), arg)| t.may_be_compatible_with(arg))
    } else {
      // An operand of a `scalar_operands` signature may be a scalar, which
      // its vector parameter's shape doesn't show.
      self.associative
        && !arg_types.is_empty()
        && (self.scalar_operands
          || self.arg_types.first().is_none_or(|(t, _)| {
            arg_types.iter().all(|arg| t.may_be_compatible_with(arg))
          }))
    }
  }
  pub(crate) fn concretize(
    f: Arc<RwLock<Self>>,
    typedefs: &TypeDefs,
    source_trace: &SourceTrace,
  ) -> CompileResult<FunctionSignature> {
    let f_borrowed = f.read().unwrap();
    let generic_variables: HashMap<Arc<str>, ExpTypeInfo> = f_borrowed
      .generic_args
      .iter()
      .filter_map(|(name, generic_arg, _)| {
        if let GenericArgument::Type(_) = generic_arg {
          Some((name.clone(), TypeState::fresh_unification_variable().into()))
        } else {
          None
        }
      })
      .collect();
    let generic_constants: HashMap<Arc<str>, ConstGenericValue> = f_borrowed
      .generic_args
      .iter()
      .filter_map(|(name, generic_arg, _)| {
        if let GenericArgument::Constant = generic_arg {
          Some((name.clone(), ConstGenericValue::fresh()))
        } else {
          None
        }
      })
      .collect();
    let mut args: Vec<_> = f_borrowed
      .arg_types
      .iter()
      .map(|(t, ownership)| {
        let (mut var_type, constraints) = match t {
          AbstractType::Generic(var_name) => (
            generic_variables
              .get(var_name)
              .expect("unrecognized generic")
              .clone(),
            f_borrowed.generic_constraints(var_name),
          ),
          AbstractType::Type(t) => (t.clone().known().into(), vec![]),
          AbstractType::AbstractStruct(s) => (
            Type::Struct(AbstractStruct::fill_generics(
              s.clone(),
              &generic_variables,
              &generic_constants,
              typedefs,
              source_trace,
            )?)
            .known()
            .into(),
            vec![],
          ),
          AbstractType::AbstractEnum(e) => (
            Type::Enum(AbstractEnum::fill_generics(
              e.clone(),
              &generic_variables,
              &generic_constants,
              typedefs,
              source_trace,
            )?)
            .known()
            .into(),
            vec![],
          ),
          AbstractType::AbstractArray {
            size, inner_type, ..
          } => (
            Type::Array(
              Some(size.fill_generics(&generic_constants)),
              inner_type
                .fill_generics(
                  &generic_variables,
                  &generic_constants,
                  typedefs,
                  source_trace,
                )?
                .into(),
            )
            .known()
            .into(),
            vec![],
          ),
          AbstractType::Unit => (TypeState::Known(Type::Unit).into(), vec![]),
        };
        var_type.ownership = *ownership;
        Ok((Variable::immutable(var_type), constraints))
      })
      .collect::<CompileResult<_>>()?;
    let mut return_type = match &f_borrowed.return_type {
      AbstractType::Generic(var_name) => generic_variables
        .get(var_name)
        .expect("unrecognized generic")
        .clone(),
      AbstractType::AbstractStruct(s) => {
        Type::Struct(AbstractStruct::fill_generics(
          s.clone(),
          &generic_variables,
          &generic_constants,
          typedefs,
          source_trace,
        )?)
        .known()
        .into()
      }
      AbstractType::AbstractEnum(e) => Type::Enum(AbstractEnum::fill_generics(
        e.clone(),
        &generic_variables,
        &generic_constants,
        typedefs,
        source_trace,
      )?)
      .known()
      .into(),
      AbstractType::Type(t) => t.clone().known().into(),
      AbstractType::AbstractArray {
        size, inner_type, ..
      } => Type::Array(
        Some(size.fill_generics(&generic_constants)),
        inner_type
          .fill_generics(
            &generic_variables,
            &generic_constants,
            typedefs,
            source_trace,
          )?
          .into(),
      )
      .known()
      .into(),
      AbstractType::Unit => TypeState::Known(Type::Unit).into(),
    };
    if !f_borrowed.generic_args.is_empty() {
      for (v, _) in args.iter_mut() {
        v.var_type.kind.replace_skolems_with_unification_variables(
          &generic_variables,
          &generic_constants,
        );
      }
      return_type.kind.replace_skolems_with_unification_variables(
        &generic_variables,
        &generic_constants,
      );
    }
    let bounded_generics = f_borrowed
      .generic_args
      .iter()
      .filter_map(|(name, generic_arg, _)| match generic_arg {
        GenericArgument::Type(bounds) if !bounds.is_empty() => {
          Some((generic_variables[name].clone(), bounds.clone()))
        }
        _ => None,
      })
      .collect();
    Ok(FunctionSignature {
      args,
      return_type,
      abstract_ancestor: Some(f.clone()),
      bounded_generics,
    })
  }
}

/// Whether `operand` may be a scalar operand of an application with
/// `scalar_operands` whose vector's element type is `element`: a scalar
/// (a number, or a generic bounded to one) of that type. The element type
/// itself can't tell: while unresolved, it doesn't rule out a vector.
fn may_be_scalar_operand(operand: &TypeState, element: &TypeState) -> bool {
  let scalar = TypeConstraint::scalar();
  TypeState::are_compatible(operand, element)
    && operand.with_dereferenced(|operand| match operand {
      TypeState::Known(t) => t.satisfies_constraint(&scalar),
      TypeState::OneOf(types) => {
        types.iter().any(|t| t.satisfies_constraint(&scalar))
      }
      _ => true,
    })
}

#[derive(Debug, Clone)]
pub struct FunctionSignature {
  pub(crate) abstract_ancestor: Option<Arc<RwLock<AbstractFunctionSignature>>>,
  pub args: Vec<(Variable, Vec<TypeConstraint>)>,
  pub return_type: ExpTypeInfo,
  /// In a concretization of a generic function (`concretize`), each
  /// bounded generic's type variable with its bounds. Inference doesn't
  /// consult them: once it's done, each variable's inferred type is checked
  /// against its bounds (`Program::check_generic_bounds`).
  pub(crate) bounded_generics: Vec<(ExpTypeInfo, Vec<TypeConstraint>)>,
}

impl PartialEq for FunctionSignature {
  fn eq(&self, other: &Self) -> bool {
    self.args == other.args && self.return_type == other.return_type
  }
}

impl FunctionSignature {
  /// The scope struct a closure value of this type carries: the captured
  /// scope of the function it denotes. `None` for a function without
  /// captures, or one not yet resolved to a function.
  pub(crate) fn closure_scope(&self) -> Option<AbstractStruct> {
    self
      .abstract_ancestor
      .as_ref()?
      .read()
      .unwrap()
      .captured_scope
      .clone()
  }
  pub fn compatible(&self, other: &Self) -> bool {
    if self.args.len() != other.args.len() {
      return false;
    }
    TypeState::are_compatible(&self.return_type, &other.return_type)
      && !self
        .args
        .iter()
        .zip(other.args.iter())
        .find(|((a_var, a_constraints), (b_var, b_constraints))| {
          !TypeState::are_compatible(&a_var.var_type, &b_var.var_type)
            || a_constraints != b_constraints
        })
        .is_some()
  }
  pub(crate) fn are_args_compatible(
    &self,
    arg_types: &[&mut TypeState],
  ) -> bool {
    if arg_types.len() != self.args.len() {
      if let Some(ancestor) = &self.abstract_ancestor {
        if ancestor.read().unwrap().associative {
          if arg_types.len() == 0 {
            return false;
          }
          let (arg, arg_constraints) = &self.args[0];
          let scalar = self.scalar_operand_type();
          // Whether some operand can be the vector (see
          // `AbstractFunctionSignature::scalar_operands`).
          let mut any_vector = false;
          for arg_typestate in arg_types {
            let vector =
              TypeState::are_compatible(arg_typestate, &arg.var_type.kind);
            if !vector
              && !scalar.as_ref().is_some_and(|scalar| {
                may_be_scalar_operand(arg_typestate, scalar)
              })
            {
              return false;
            }
            any_vector |= vector;
            if let TypeState::Known(t) = &**arg_typestate {
              for constraint in arg_constraints.iter() {
                if !t.satisfies_constraint(constraint) {
                  return false;
                }
              }
            }
          }
          return any_vector;
        }
      }
      return false;
    }
    for i in 0..arg_types.len() {
      let (arg, arg_constraints) = &self.args[i];
      if !TypeState::are_compatible(&arg.var_type, &arg_types[i]) {
        return false;
      }
      if let TypeState::Known(t) = &*arg_types[i] {
        for constraint in arg_constraints {
          if !t.satisfies_constraint(constraint) {
            return false;
          }
        }
      }
    }
    true
  }
  pub(crate) fn mutually_constrain_arguments(
    &mut self,
    mut args: Vec<&mut TypeState>,
    source_trace: SourceTrace,
    errors: &mut ErrorLog,
  ) -> bool {
    if args.len() == self.args.len() {
      let mut any_arg_changed = false;
      for i in 0..args.len() {
        let changed = args[i].mutually_constrain(
          &mut self.args[i].0.var_type,
          &source_trace,
          errors,
        );
        any_arg_changed |= changed;
      }
      any_arg_changed
    } else {
      if let Some(ancestor) = &self.abstract_ancestor {
        if ancestor.read().unwrap().associative {
          if args.len() != 0 {
            let scalar = self.scalar_operand_type();
            let arg_type = &mut self.args.get_mut(0).unwrap().0.var_type;
            let mut any_arg_changed = false;
            for i in 0..args.len() {
              // An operand that can only be the vector's element type is
              // one (see `AbstractFunctionSignature::scalar_operands`); one
              // that could still be either waits until it's known, and an
              // unknown one is the vector.
              let changed = match &scalar {
                Some(scalar)
                  if !args[i].is_unknown()
                    && may_be_scalar_operand(args[i], scalar) =>
                {
                  if TypeState::are_compatible(args[i], arg_type) {
                    false
                  } else {
                    args[i].mutually_constrain(
                      &mut scalar.clone(),
                      &source_trace,
                      errors,
                    )
                  }
                }
                _ => {
                  args[i].mutually_constrain(arg_type, &source_trace, errors)
                }
              };
              any_arg_changed |= changed;
            }
            return any_arg_changed;
          }
        }
      }
      errors.log(CompileError::new(
        WrongArity(self.name().map(|n| n.to_string())),
        source_trace,
      ));
      false
    }
  }
  /// For a signature with `scalar_operands`, the element type of its
  /// vector parameter, which an operand of an application with more
  /// arguments than it has parameters may have in place of the vector.
  fn scalar_operand_type(&self) -> Option<TypeState> {
    if !self
      .abstract_ancestor
      .as_ref()?
      .read()
      .unwrap()
      .scalar_operands
    {
      return None;
    }
    self
      .args
      .first()?
      .0
      .var_type
      .with_dereferenced(|t| match t {
        TypeState::Known(Type::Struct(s)) => {
          Some(s.fields.first()?.field_type.kind.clone())
        }
        _ => None,
      })
  }
  pub fn name(&self) -> Option<Arc<str>> {
    self
      .abstract_ancestor
      .as_ref()
      .map(|abstract_ancestor| abstract_ancestor.read().unwrap().name.clone())
  }
  pub fn effects(&self) -> EffectType {
    Self::callee_effects(&self.abstract_ancestor, &mut EffectsMemo::default())
  }
  /// The effects of calling a function whose type has this ancestor.
  pub(crate) fn callee_effects(
    abstract_ancestor: &Option<Arc<RwLock<AbstractFunctionSignature>>>,
    memo: &mut EffectsMemo,
  ) -> EffectType {
    if let Some(abstract_ancestor) = abstract_ancestor {
      match &abstract_ancestor.read().unwrap().implementation {
        FunctionImplementationKind::Composite(f) => memo.body_effects(f),
        FunctionImplementationKind::Builtin { effect_type, .. } => {
          effect_type.clone()
        }
        _ => EffectType::empty(),
      }
    } else {
      Effect::InvokesUnknownFunction.into()
    }
  }
  pub(crate) fn unwrap_type_signature(&self) -> Vec<Type> {
    self
      .args
      .iter()
      .map(|a| &a.0.var_type)
      .chain(std::iter::once(&self.return_type))
      .map(|t| t.unwrap_known())
      .collect::<Vec<Type>>()
  }
}

impl TopLevelFunction {
  /// Whether this function's output includes a `@{builtin frag-depth}`:
  /// its return value, or a field of the struct it returns.
  pub(crate) fn writes_frag_depth(&self) -> bool {
    let is_frag_depth = |attributes: &IOAttributes| {
      matches!(
        attributes.builtin(),
        Some((BuiltinIOAttribute::FragDepth, _))
      )
    };
    if is_frag_depth(&self.return_attributes) {
      return true;
    }
    let Type::Function(signature) = self.expression.data.unwrap_known() else {
      return false;
    };
    signature.return_type.with_known(|t| {
      matches!(t, Type::Struct(s)
        if s.fields.iter().any(|f| is_frag_depth(&f.attributes)))
    })
  }
  /// What WGSL can't express about runtime-sized arrays in this function:
  /// returning one, taking one by value, or binding one locally.
  /// GPU-reachable functions report these
  /// (`Program::validate_gpu_runtime_sized_use`); any other function with
  /// one isn't emitted to WGSL. A `@ref` runtime-sized param is fine: the
  /// only runtime-sized lvalues in GPU code are whole storage globals,
  /// which the reference monomorphizer inlines in place of the param.
  pub(crate) fn wgsl_runtime_sized_errors(&self) -> Vec<CompileError> {
    let mut errors = vec![];
    let Type::Function(signature) = self.expression.data.unwrap_known() else {
      return errors;
    };
    let is_runtime_sized =
      |t: &Type| matches!(t, Type::Array(Some(ConcreteArraySize::Unsized), _));
    let source_trace = &self.expression.source_trace;
    if is_runtime_sized(&signature.return_type.unwrap_known()) {
      errors.push(CompileError::new(
        GpuFunctionReturnsRuntimeSizedArray,
        source_trace.clone(),
      ));
    }
    if signature.args.iter().any(|(arg, _)| {
      arg.var_type.ownership == Ownership::Owned
        && is_runtime_sized(&arg.var_type.unwrap_known())
    }) {
      errors.push(CompileError::new(
        GpuFunctionAcceptsRuntimeSizedArray,
        source_trace.clone(),
      ));
    }
    // A closure holding one in its scope can't be bound either: the local
    // would hold the scope.
    let holds_runtime_sized = |t: &Type| {
      is_runtime_sized(t)
        || matches!(t, Type::Function(_)) && t.involves_runtime_sized_array()
    };
    self
      .expression
      .walk(&mut |exp| {
        if let ExpKind::Let(bindings, _) = &exp.kind {
          for (_, _, _, value) in bindings.iter() {
            if value.data.with_known(holds_runtime_sized) {
              errors.push(CompileError::new(
                RuntimeSizedLocalInGpuCode,
                value.source_trace.clone(),
              ));
            }
          }
        }
        Ok::<bool, Never>(true)
      })
      .unwrap();
    errors
  }
  /// Whether this function has a valid representation in `target`'s
  /// output — the leaf predicate of `compile_to_target`'s closure-based
  /// emission. A function is target-invalid through its effects
  /// (CPU-exclusive calls/types, window queries, address-space writes
  /// the GPU can't perform), through its types (runtime-sized values,
  /// Strings, or CPU-only closure scopes in the signature — see
  /// `type_makes_struct_cpu_only`), through a reference param bound to a
  /// non-function address space (WGSL: the storage-space `ptr` argument
  /// emission is malformed, and no shader-callable code can produce such
  /// a reference anyway), or through an entry-point marking the target
  /// doesn't compile. `unemittable_globals` is
  /// `Program::wgsl_unemittable_globals` (empty for other targets).
  pub(crate) fn is_valid_for_target(
    &self,
    program: &Program,
    target: CompilerTarget,
    unemittable_globals: &HashSet<Arc<str>>,
    memo: &mut EffectsMemo,
  ) -> bool {
    if !self
      .entry_point
      .map(|entry| entry.should_compile_to_target(target))
      .unwrap_or(true)
    {
      return false;
    }
    let Type::Function(signature) = self.expression.data.unwrap_known() else {
      panic!("attempted to validate function with invalid type data")
    };
    let signature_involves_cpu_only_types = signature
      .args
      .iter()
      .map(|(arg, _)| arg.var_type.unwrap_known())
      .chain(std::iter::once(signature.return_type.unwrap_known()))
      .any(|t| {
        t.involves_runtime_sized_array()
          || t.involves_string()
          || program.type_makes_struct_cpu_only(&t)
      });
    if signature_involves_cpu_only_types {
      return false;
    }
    if target == CompilerTarget::WGSL
      && signature.args.iter().any(|(arg, _)| {
        matches!(
          arg.var_type.ownership,
          Ownership::Pointer(space, _)
            if !matches!(
              space,
              VariableAddressSpace::Function | VariableAddressSpace::Local
            )
        )
      })
    {
      return false;
    }
    // A function that reads/writes a GPU-space global whose type can't be
    // a WGSL binding is CPU-only, even when its *signature* is clean. This
    // catches storage-ref-inlined variants (`sample_wavetable_<global>`),
    // whose `@ref Wavetable` param was replaced by a read of a global that
    // embeds a runtime-sized array — the signature loses the `Wavetable`
    // but the body still references the un-emittable binding.
    if target == CompilerTarget::WGSL {
      if !unemittable_globals.is_empty() {
        let mut reads_bad_global = false;
        self
          .expression
          .walk(&mut |exp| {
            if let ExpKind::Name(name) = &exp.kind
              && unemittable_globals.contains(name)
            {
              reads_bad_global = true;
              return Ok::<bool, Never>(false);
            }
            Ok(true)
          })
          .unwrap();
        if reads_bad_global {
          return false;
        }
      }
    }
    // A runtime-sized value used in a way WGSL can't express (see
    // `wgsl_runtime_sized_errors`) leaves the function no WGSL form.
    if target == CompilerTarget::WGSL
      && !self.wgsl_runtime_sized_errors().is_empty()
    {
      return false;
    }
    let effects = self.effects_with(memo);
    effects.cpu_exclusive_functions().is_empty()
      && effects.cpu_exclusive_types().is_empty()
      && effects.window_info_kinds().is_empty()
      && effects.gpu_illegal_address_space_writes(program).is_empty()
  }
  /// Emits this function, or an empty string when it isn't `valid` (its
  /// `is_valid_for_target`): skipped functions' bodies are never lowered at
  /// all.
  /// This vertex entry's flattened inputs, by parameter: each arrives as
  /// vertex attributes (`vertex_inputs`), rebuilt at the top of the body.
  fn flattened_vertex_inputs(&self) -> HashMap<usize, VertexInputLayout> {
    if self.entry_point != Some(EntryPoint::Vertex) {
      return HashMap::new();
    }
    self
      .vertex_data_params()
      .into_iter()
      .zip(self.vertex_inputs.iter().cloned())
      .filter(|(param, _)| self.flattens_vertex_param(*param))
      .collect()
  }
  pub fn compile(
    self,
    name: &str,
    names: &mut NameContext,
    valid: bool,
    target: CompilerTarget,
  ) -> CompileResult<String> {
    if target == CompilerTarget::WGSL && valid {
      let encoded_inputs: Vec<Option<EncodedEntryInput>> =
        if self.entry_point == Some(EntryPoint::Fragment) {
          self
            .param_types()
            .iter()
            .zip(self.arg_annotations.iter())
            .map(|(t, annotation)| {
              if let Some(io) = names.io_struct(t) {
                Some(EncodedEntryInput::Struct(io))
              } else if t.is_bool_scalar_or_vector()
                && annotation.attributes.location().is_some()
              {
                Some(EncodedEntryInput::Located)
              } else {
                None
              }
            })
            .collect()
        } else {
          vec![]
        };
      let encoded_output = if self.entry_point == Some(EntryPoint::Vertex) {
        names.io_struct(&self.return_type())
      } else {
        None
      };
      if encoded_inputs.iter().any(Option::is_some) || encoded_output.is_some()
      {
        return self.compile_io_wrapper(
          name,
          encoded_inputs,
          encoded_output,
          names,
        );
      }
    }
    let flattened_params = if target == CompilerTarget::WGSL {
      self.flattened_vertex_inputs()
    } else {
      HashMap::new()
    };
    let TypedExp { data, kind, .. } = self.expression;
    let Type::Function(signature) = data.unwrap_known() else {
      panic!("attempted to compile function with invalid type data")
    };
    let FunctionSignature {
      args, return_type, ..
    } = *signature;
    let (arg_names, body) = if let ExpKind::Function(arg_names, body) = kind {
      (arg_names, *body)
    } else {
      panic!("attempted to compile function with invalid ExpKind {kind:?}")
    };

    let fn_string = || {
      let mut vertex_data_bindings = String::new();
      let args = arg_names
        .into_iter()
        .zip(args.into_iter())
        .zip(self.arg_annotations.into_iter())
        .enumerate()
        .map(|(i, (((name, _), (arg, _)), annotation))| match target {
          CompilerTarget::WGSL
            if let Some(layout) = flattened_params.get(&i) =>
          {
            let (params, binding) =
              layout.compile_input(name, &arg.var_type.unwrap_known(), names);
            vertex_data_bindings += &binding;
            params
          }
          CompilerTarget::WGSL => {
            format!(
              "{}{}",
              annotation.attributes.compile(&arg.var_type.unwrap_known()),
              compile_typed_name(
                name,
                arg.var_type.ownership,
                arg.var_type,
                target,
                names
              )
            )
          }
          CompilerTarget::C => compile_typed_name(
            name,
            arg.var_type.ownership,
            arg.var_type,
            target,
            names,
          ),
          CompilerTarget::VM => panic!(),
        })
        .collect::<Vec<String>>()
        .join(", ");
      // A function that returns a scoped closure emits its return type as the
      // scope struct its body actually constructs — read straight from the tail
      // construction, the one closure-identity anchor no upstream pass can
      // collapse between two structurally-identical sibling closures (a
      // higher-order function returning a closure that captures its function
      // argument, applied to two different arguments, produces exactly such
      // siblings). Every other return falls back to the declared return type.
      let return_type_name = {
        let mut ctor_scope_name = None;
        if matches!(return_type.kind.unwrap_known(), Type::Function(_)) {
          let mut cur = &body;
          loop {
            match &cur.kind {
              ExpKind::Block(exps) => match exps.last() {
                Some(l) => cur = l,
                None => break,
              },
              ExpKind::Let(_, b) => cur = b.as_ref(),
              _ => break,
            }
          }
          if let ExpKind::Application(callee, _) = &cur.kind
            && let TypeState::Known(Type::Function(cs)) = &callee.data.kind
            && let Some(ca) = &cs.abstract_ancestor
            && matches!(
              ca.read().unwrap().implementation,
              FunctionImplementationKind::StructConstructor
            )
          {
            ctor_scope_name =
              Some(compile_word(ca.read().unwrap().name.clone()));
          }
        }
        ctor_scope_name
          .unwrap_or_else(|| return_type.monomorphized_name(names, target))
      };
      let fn_name = compile_word(name.into());
      let body = indent(
        vertex_data_bindings
          + &body.compile(
            if return_type.kind.unwrap_known() == Type::Unit {
              ExpressionCompilationPosition::InnerLine
            } else {
              ExpressionCompilationPosition::Return
            },
            names,
            target,
          ),
      );
      match target {
        CompilerTarget::C => {
          format!("{return_type_name} {fn_name}({args}) {{{body}\n}}")
        }
        CompilerTarget::WGSL => format!(
          "{}fn {fn_name}({args}){} {{{body}\n}}",
          self
            .entry_point
            .as_ref()
            .map(|e| e.compile())
            .unwrap_or(String::new()),
          if return_type.kind.unwrap_known() == Type::Unit {
            "".to_string()
          } else {
            format!(
              " -> {}{return_type_name}",
              self
                .return_attributes
                .compile(&return_type.kind.unwrap_known())
            )
          },
        ),
        CompilerTarget::VM => panic!(),
      }
    };
    Ok(if valid {
      fn_string()
    } else {
      String::new()
      // DEBUG: uncommenting the following will compile CPU-exclusive
      // functions as commented-out pseudocode in the final WGSL file
      // "// ".to_string() + &fn_string().replace("\n", "\n// ")
    })
  }
  /// Reports every IO attribute written on this function's parameters or
  /// return type (`IOAttributesOnNonEntry`): only shader entries have stage
  /// inputs and outputs.
  pub(crate) fn reject_io_attributes(&self, errors: &mut ErrorLog) {
    for attributes in self
      .arg_annotations
      .iter()
      .map(|a| &a.attributes)
      .chain(std::iter::once(&self.return_attributes))
    {
      if let Some(source_trace) = attributes.source_trace_if_not_empty() {
        errors.log(CompileError::new(IOAttributesOnNonEntry, source_trace));
      }
    }
  }
  /// This function's return type.
  fn return_type(&self) -> Type {
    let Type::Function(signature) = self.expression.data.unwrap_known() else {
      panic!("a top-level function without a function type")
    };
    signature.return_type.unwrap_known()
  }
  /// An entry whose inputs or output hold located bools, as WGSL: its body
  /// as a plain function, and the entry calling it, which takes and returns
  /// the bools as `u32`s (`encoded_inputs`, by parameter, and
  /// `encoded_output`; see `host_encoding`).
  fn compile_io_wrapper(
    self,
    name: &str,
    encoded_inputs: Vec<Option<EncodedEntryInput>>,
    encoded_output: Option<IoStruct>,
    names: &mut NameContext,
  ) -> CompileResult<String> {
    let entry = self
      .entry_point
      .clone()
      .expect("only entries pass values between stages");
    let flattened = self.flattened_vertex_inputs();
    let param_types = self.param_types();
    let return_type = self.return_type();
    let mut params = vec![];
    let mut args = vec![];
    let mut bindings = String::new();
    for (i, ((param, _), t)) in
      self.arg_names.iter().zip(param_types.iter()).enumerate()
    {
      let attributes = &self.arg_annotations[i].attributes;
      let param_name = compile_word(param.clone());
      if let Some(layout) = flattened.get(&i) {
        let (inputs, binding) = layout.compile_input(param.clone(), t, names);
        params.push(inputs);
        bindings += &binding;
        args.push(param_name);
        continue;
      }
      match encoded_inputs.get(i) {
        Some(Some(EncodedEntryInput::Struct(io))) => {
          params.push(format!("{param_name}: {}", io.name));
          args.push(format!("{}({param_name})", io.unpack));
        }
        Some(Some(EncodedEntryInput::Located)) => {
          params.push(format!(
            "{}{param_name}: {}",
            attributes.compile(t),
            names.host_type_name(t, BufferLayout::Storage)
          ));
          args.push(names.host_unpack(t, BufferLayout::Storage, param_name));
        }
        _ => {
          params.push(format!(
            "{}{param_name}: {}",
            attributes.compile(t),
            t.monomorphized_name(names, CompilerTarget::WGSL)
          ));
          args.push(param_name);
        }
      }
    }
    let body_name = names.gensym(&format!("{name}_body"));
    let call =
      format!("{}({})", compile_word(body_name.clone()), args.join(", "));
    let (output, result) = if return_type == Type::Unit {
      (String::new(), format!("{call};"))
    } else if let Some(io) = &encoded_output {
      (
        format!(" -> {}", io.name),
        format!("return {}({call});", io.pack),
      )
    } else {
      (
        format!(
          " -> {}{}",
          self.return_attributes.compile(&return_type),
          return_type.monomorphized_name(names, CompilerTarget::WGSL)
        ),
        format!("return {call};"),
      )
    };
    let wrapper = format!(
      "{}fn {}({}){output} {{{}\n}}",
      entry.compile(),
      compile_word(name.into()),
      params.join(", "),
      indent(bindings + "\n" + &result)
    );
    let body = TopLevelFunction {
      entry_point: None,
      arg_annotations: self
        .arg_annotations
        .into_iter()
        .map(|annotation| FunctionArgumentAnnotation {
          attributes: IOAttributes::empty(SourceTrace::empty()),
          ..annotation
        })
        .collect(),
      return_attributes: IOAttributes::empty(SourceTrace::empty()),
      ..self
    }
    .compile(&body_name, names, true, CompilerTarget::WGSL)?;
    Ok(format!("{body}\n\n{wrapper}"))
  }
  pub fn effects(&self) -> EffectType {
    self.effects_with(&mut EffectsMemo::default())
  }
  /// [`Self::effects`], reusing `memo`'s callee effects. A uniformity
  /// requirement on a parameter becomes one on the argument at its index,
  /// which each call resolves into what it passes.
  pub(crate) fn effects_with(&self, memo: &mut EffectsMemo) -> EffectType {
    let ExpKind::Function(params, _) = &self.expression.kind else {
      return EffectType::empty();
    };
    let mut effects = self.expression.effects_with(memo);
    let params: HashSet<Arc<str>> =
      params.iter().map(|(name, _)| name.clone()).collect();
    if effects.has_uniformity_source_in(&params) {
      effects.resolve_uniformity_sources(|source| match source {
        UniformitySource::Var(name) => self
          .arg_names
          .iter()
          .position(|(param, _)| param == name)
          .map(|index| HashSet::from([UniformitySource::Argument(index)])),
        UniformitySource::Argument(_) => None,
      });
    }
    effects
  }
  pub(crate) fn compile_to_bytecode(
    &self,
    f_name: &Arc<str>,
    state: &mut BytecodeCompilationState,
    ref_arg_positions: &[(usize, RefArgBinding)],
  ) {
    let Type::Function(f) = self.expression.data.unwrap_known() else {
      panic!()
    };
    state.open_function(
      f_name.clone(),
      crate::vm::compile::vm_stack_size(&f.return_type.unwrap_known()),
    );
    for (i, (arg, _)) in f.args.iter().enumerate() {
      let arg_size =
        crate::vm::compile::vm_stack_size(&arg.var_type.unwrap_known());
      let arg_slot = match ref_arg_positions
        .iter()
        .find(|(arg_index, _)| *arg_index == i)
      {
        Some((_, RefArgBinding::Slot(caller_slot))) => *caller_slot,
        Some((_, RefArgBinding::DynRegion { region, stride })) => {
          // A region-bound ref param has no slot; the `Function` arm
          // registers it in `dynamic_array_memory` under the param's
          // name instead, so the body's accesses compile to direct
          // region ops. The placeholder keeps `arg_positions`
          // index-aligned (callers only read the owned entries).
          state
            .pending_ref_region_params
            .insert(i, (*region, *stride));
          0
        }
        None => state.take_stack_slot(arg_size),
      };
      let current_function = state.current_function.as_mut().unwrap();
      current_function.arg_positions.push(arg_slot);
      current_function.arg_sizes.push(arg_size);
    }
    self
      .expression
      .compile_to_bytecode(CompilePosition::Value, state);
    state.close_function();
  }
}

/// Callee body effects, computed once each for the life of the memo. An
/// application's effects include its callee's body effects, so without one a
/// function called from many places (or from functions that are themselves
/// called from many places) is re-analyzed at every call. Use a memo only
/// while no function body is rewritten: one effects computation (what
/// `effects()` does), or a pass that only reads bodies.
#[derive(Default)]
pub(crate) struct EffectsMemo {
  /// By implementation address. Each entry holds its implementation, so no
  /// address is reused while the memo exists.
  callees: HashMap<usize, (Arc<RwLock<TopLevelFunction>>, EffectType)>,
}

impl EffectsMemo {
  /// The effects of `implementation`'s body, computed on first request.
  fn body_effects(
    &mut self,
    implementation: &Arc<RwLock<TopLevelFunction>>,
  ) -> EffectType {
    let key = Arc::as_ptr(implementation) as usize;
    if let Some((_, effects)) = self.callees.get(&key) {
      return effects.clone();
    }
    let effects = implementation.read().unwrap().effects_with(self);
    self
      .callees
      .insert(key, (implementation.clone(), effects.clone()));
    effects
  }
}
