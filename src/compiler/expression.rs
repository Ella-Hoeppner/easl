use core::fmt::Debug;
use fsexp::syntax::EncloserOrOperator;
use std::collections::{HashMap, HashSet};

use std::sync::{Arc, RwLock};
use take_mut::take;
use unicode_segmentation::UnicodeSegmentation;

use crate::compiler::constants::ConstantFolder;
use crate::compiler::exp_builder::{ExpBuilder, let_around};
use crate::compiler::function_values::{
  function_box_op, holds_boxed_function, is_function_value_borrow,
  is_pure_place,
};
use crate::compiler::modules::display_name;
use crate::compiler::structs::{
  indexable_vec_and_mat_types, make_concrete_vec_type,
};
use crate::{
  Never,
  compiler::{
    annotation::{Annotation, AnnotationKind, extract_annotation},
    builtins::{
      ASSIGNMENT_OPS, ATOMIC_MUTATION_OPS, INFIX_OPS, assignment_function,
      builtin_vec_constructor_type, dispatched_function_count,
      get_builtin_struct, is_builtin_mat_constructor_type, rename_builtin_fn,
      short_circuit_deciding_value,
    },
    effects::EffectType,
    entry::IOAttributes,
    enums::AbstractEnum,
    error::{CompileError, CompileErrorKind::*, CompileResult, err},
    functions::{
      AbstractFunctionSignature, EffectsMemo, FunctionArgumentAnnotation,
      FunctionBoxOp, FunctionSignature, FunctionTargetConfiguration, Ownership,
      RefMutability, SpecialCasedBuiltinFunction, SpecializationOrigin,
      TopLevelFunction, extract_vec_size,
    },
    program::{CompilerTarget, NameContext, Program, TypeDefs},
    structs::{AbstractStruct, Struct},
    types::{
      BufferLayout, ConcreteArraySize, ExpTypeInfo, GenericArgument,
      GenericArgumentValue, NameDefinitionSource, Type,
      TypeState::{self, *},
      Variable, VariableKind, extract_type_annotation,
      extract_type_annotation_ast,
    },
    util::{compile_word, indent},
    vars::{TopLevelVariableKind, VariableAddressSpace},
    wgsl::WGSL_PREDECLARED_NAMES,
  },
  parse::{EaslTree, unescape_string_literal},
};

#[derive(Debug, Clone, PartialEq)]
pub enum Number {
  Int(i64),
  Float(f64),
}

/// The body of a form that's always unit-typed (a loop body): its
/// statements, then `()`, so a last statement with a value (a call made for
/// its effects) is discarded like any other, as `when` does.
fn unit_body(
  mut statements: Vec<TypedExp>,
  source_trace: &SourceTrace,
) -> TypedExp {
  statements.push(TypedExp {
    data: Type::Unit.known().into(),
    kind: ExpKind::Unit,
    source_trace: source_trace.clone(),
  });
  TypedExp {
    data: Type::Unit.known().into(),
    kind: ExpKind::Block(statements),
    source_trace: source_trace.clone(),
  }
}

pub(crate) fn parse_number(
  num_str: &str,
  source_trace: SourceTrace,
) -> Option<TypedExp> {
  let mut known_type = None;
  let mut already_seen_decimal = false;
  let mut suffix_index = None;
  let mut has_minus = false;
  let mut graphemes = num_str.grapheme_indices(true).peekable();
  let mut seen_digit = false;
  while let Some((i, c)) = graphemes.next() {
    match c {
      "-" => {
        if i != 0 {
          return None;
        }
        has_minus = true;
      }
      "." => {
        if already_seen_decimal {
          return None;
        }
        known_type = Some(Type::F32);
        already_seen_decimal = true;
      }
      "i" | "u" | "f" => {
        if graphemes.peek().is_some() {
          return None;
        }
        let t = match c {
          "i" => Type::I32,
          "u" => Type::U32,
          "f" => Type::F32,
          _ => unreachable!(),
        };
        suffix_index = Some(i);
        if let Some(known_type) = known_type.as_ref() {
          if known_type != &t {
            return None;
          }
        } else {
          known_type = Some(t);
        }
      }
      _ => {
        if c < "0" || c > "9" {
          return None;
        }
        seen_digit = true;
      }
    }
  }
  if !seen_digit {
    return None;
  }
  let prefix_str = if let Some(suffix_index) = suffix_index {
    &num_str[..suffix_index]
  } else {
    num_str
  };
  Some(if let Some(Type::F32) = known_type {
    Exp {
      kind: ExpKind::NumberLiteral(Number::Float(
        prefix_str.parse::<f64>().unwrap(),
      )),
      data: Known(Type::F32).into(),
      source_trace,
    }
  } else {
    Exp {
      // A literal too big even for an `i64` saturates, and is then out of
      // range for every type (`validate_integer_literals`).
      kind: ExpKind::NumberLiteral(Number::Int({
        prefix_str.parse::<i64>().unwrap_or(if has_minus {
          i64::MIN
        } else {
          i64::MAX
        })
      })),
      data: known_type
        .map(|t| Known(t))
        .unwrap_or_else(|| {
          OneOf(if has_minus {
            vec![Type::F32, Type::I32]
          } else {
            vec![Type::F32, Type::I32, Type::U32]
          })
        })
        .into(),
      source_trace,
    }
  })
}

#[derive(Debug, Clone, PartialEq)]
pub struct Exp<D: Debug + Clone + PartialEq> {
  pub data: D,
  pub kind: ExpKind<D>,
  pub source_trace: SourceTrace,
}

#[derive(Debug, Clone, PartialEq)]
pub enum SwizzleField {
  X,
  Y,
  Z,
  W,
}

impl SwizzleField {
  pub fn index(&self) -> usize {
    match self {
      SwizzleField::X => 0,
      SwizzleField::Y => 1,
      SwizzleField::Z => 2,
      SwizzleField::W => 3,
    }
  }
  pub fn from_index(i: usize) -> Self {
    match i {
      0 => SwizzleField::X,
      1 => SwizzleField::Y,
      2 => SwizzleField::Z,
      3 => SwizzleField::W,
      _ => panic!(),
    }
  }
  pub fn name(&self) -> &str {
    match self {
      SwizzleField::X => "x",
      SwizzleField::Y => "y",
      SwizzleField::Z => "z",
      SwizzleField::W => "w",
    }
  }
  pub(crate) fn from_name(name: &str) -> Self {
    match name {
      "x" => SwizzleField::X,
      "y" => SwizzleField::Y,
      "z" => SwizzleField::Z,
      "w" => SwizzleField::W,
      _ => panic!(),
    }
  }
}

#[derive(Debug, Clone, PartialEq)]
pub enum Accessor {
  Field(Arc<str>),
  Swizzle(Vec<SwizzleField>),
  ArrayIndex(Box<TypedExp>),
}

pub(crate) fn swizzle_accessor_typestate(
  accessed_typestate: &ExpTypeInfo,
  fields: &Vec<SwizzleField>,
) -> ExpTypeInfo {
  let vec_struct = match fields.len() {
    2 => get_builtin_struct("vec2"),
    3 => get_builtin_struct("vec3"),
    4 => get_builtin_struct("vec4"),
    n => unreachable!("swizzle with {n} elements, expected 2-4"),
  };
  if let TypeState::Known(accessed_type) = &accessed_typestate.kind {
    if let Type::Struct(s) = accessed_type {
      if &*s.name != "vec" {
        Type::Struct(
          AbstractStruct::fill_generics_ordered(
            vec_struct.into(),
            vec![match &s.fields[0].field_type.kind {
              TypeState::UnificationVariable(uvar) => {
                GenericArgumentValue::Type(
                  TypeState::UnificationVariable(uvar.clone()).into(),
                )
              }
              TypeState::Known(inner_type) => {
                GenericArgumentValue::Type(inner_type.clone().known().into())
              }
              _ => unreachable!(),
            }],
            &TypeDefs::empty(),
            SourceTrace::empty(),
          )
          .unwrap(),
        )
        .known()
        .into()
      } else {
        unreachable!()
      }
    } else {
      unreachable!()
    }
  } else {
    TypeState::Unknown.into()
  }
}

pub(crate) fn swizzle_accessed_possibilities(
  fields: &Vec<SwizzleField>,
) -> ExpTypeInfo {
  let max_accessed_index = fields.iter().fold(0, |max_so_far, field| {
    max_so_far.max(match field {
      SwizzleField::X => 1,
      SwizzleField::Y => 2,
      SwizzleField::Z => 3,
      SwizzleField::W => 4,
    })
  });
  TypeState::OneOf(
    ["vec4", "vec3", "vec2"]
      .iter()
      .take(3.min(5 - max_accessed_index))
      .map(|name| {
        Type::Struct(
          AbstractStruct::fill_generics_with_unification_variables(
            get_builtin_struct(name).into(),
            &TypeDefs::empty(),
            SourceTrace::empty(),
          )
          .unwrap(),
        )
      })
      .collect::<Vec<Type>>(),
  )
  .simplified()
  .into()
}

impl Accessor {
  pub fn new(name: Arc<str>) -> Self {
    let chars: Vec<char> = name.chars().collect();
    (chars.len() >= 2 && chars.len() <= 4)
      .then(|| {
        use SwizzleField::*;
        chars
          .into_iter()
          .map(|char| match char {
            'x' => Some(X),
            'y' => Some(Y),
            'z' => Some(Z),
            'w' => Some(W),
            _ => None,
          })
          .collect::<Option<Vec<SwizzleField>>>()
      })
      .flatten()
      .map(|indeces| Self::Swizzle(indeces))
      .unwrap_or(Accessor::Field(name))
  }
  /// Compiles this accessor applied to a value of type `accessed`.
  pub fn compile(
    self,
    accessed: &TypeState,
    names: &mut NameContext,
    target: CompilerTarget,
  ) -> Arc<str> {
    match self {
      Accessor::Field(field_name) => {
        let field = match accessed {
          TypeState::Known(Type::Struct(s)) => {
            s.compiled_field_name(&field_name)
          }
          _ => compile_word(field_name),
        };
        format!(".{field}").into()
      }
      Accessor::Swizzle(field_indeces) => std::iter::once(".")
        .chain(
          field_indeces
            .into_iter()
            .map(|index| ["x", "y", "z", "w"][index as usize]),
        )
        .collect::<Vec<&str>>()
        .join("")
        .into(),
      Accessor::ArrayIndex(exp) => {
        format!("[{}]", exp.compile_value(names, target)).into()
      }
    }
  }
}

#[derive(Debug, Clone, PartialEq)]
pub enum ExpKind<D: Debug + Clone + PartialEq> {
  Wildcard,
  Unit,
  Name(Arc<str>),
  NumberLiteral(Number),
  BooleanLiteral(bool),
  StringLiteral(Arc<str>),
  Function(Vec<(Arc<str>, SourceTrace)>, Box<Exp<D>>),
  Application(Box<Exp<D>>, Vec<Exp<D>>),
  Access(Accessor, Box<Exp<D>>),
  Let(
    Vec<(Arc<str>, SourceTrace, VariableKind, Exp<D>)>,
    Box<Exp<D>>,
  ),
  Match(Box<Exp<D>>, Vec<(Exp<D>, Exp<D>)>),
  Block(Vec<Exp<D>>),
  ForLoop {
    increment_variable_name: (Arc<str>, SourceTrace),
    increment_variable_type: TypeState,
    increment_variable_initial_value_expression: Box<Exp<D>>,
    continue_condition_expression: Box<Exp<D>>,
    update_expression: Option<Box<Exp<D>>>,
    body_expression: Box<Exp<D>>,
  },
  WhileLoop {
    condition_expression: Box<Exp<D>>,
    body_expression: Box<Exp<D>>,
  },
  Break,
  Continue,
  Discard,
  Return(Box<Exp<D>>),
  ArrayLiteral(Vec<Exp<D>>),
  Uninitialized,
}
use ExpKind::*;

impl<D: Debug + Clone + PartialEq> ExpKind<D> {
  pub fn tag(&self) -> &str {
    match self {
      Wildcard => "Wildcard",
      Unit => "Unit",
      Name(_) => "Name",
      NumberLiteral(_) => "NumberLiteral",
      BooleanLiteral(_) => "BooleanLiteral",
      StringLiteral(_) => "StringLiteral",
      Function(_, _) => "Function",
      Application(_, _) => "Application",
      Access(_, _) => "Access",
      Let(_, _) => "Let",
      Match(_, _) => "Match",
      Block(_) => "Block",
      ForLoop { .. } => "ForLoop",
      WhileLoop { .. } => "WhileLoop",
      Break => "Break",
      Continue => "Continue",
      Discard => "Discard",
      Return(_) => "Return",
      ArrayLiteral(_) => "ArrayLiteral",
      Uninitialized => "Uninitialized",
    }
  }
}

use super::{
  effects::{Effect, UniformControlRequirement, UniformitySource},
  error::{CompileErrorKind, ErrorLog, SourceTrace},
  functions::FunctionImplementationKind,
  structs::{compiled_vec_or_mat_name, vec_and_mat_compile_names},
  types::{
    AbstractType, ImmutableProgramLocalContext, LocalContext,
    MutableProgramLocalContext, TypeConstraint, TypeDescription,
  },
};

#[derive(Clone, Copy, PartialEq, Eq)]
pub enum ExpressionCompilationPosition {
  Return,
  InnerLine,
  InnerExpression,
}

pub(crate) type TypedExp = Exp<ExpTypeInfo>;

pub(crate) fn arg_list_and_return_type_from_easl_tree(
  tree: EaslTree,
  typedefs: &TypeDefs,
  skolems: &Vec<(Arc<str>, Vec<TypeConstraint>)>,
  errors: &mut ErrorLog,
) -> Option<(
  SourceTrace,
  Vec<(Arc<str>, SourceTrace)>,
  Vec<Option<AbstractType>>,
  Vec<FunctionArgumentAnnotation>,
  Option<(AbstractType, SourceTrace, Option<Annotation>)>,
)> {
  use crate::parse::Encloser as E;
  use crate::parse::Operator as O;
  use fsexp::syntax::EncloserOrOperator::*;
  let (args_list_ast, return_type_ast) = if let EaslTree::Inner(
    (_, Operator(O::TypeAscription)),
    mut args_and_return_type,
  ) = tree
  {
    let return_type_ast = args_and_return_type.remove(1);
    let args_list_ast = args_and_return_type.remove(0);
    (args_list_ast, Some(return_type_ast))
  } else {
    (tree, None)
  };
  let return_info = match return_type_ast {
    Some(return_type_ast) => {
      let return_source = return_type_ast.position().into();
      let (return_type_ast, return_annotation) =
        extract_annotation(return_type_ast, errors);
      let return_type = match AbstractType::from_easl_tree(
        return_type_ast,
        typedefs,
        skolems,
      ) {
        Ok(t) => t,
        Err(e) => {
          errors.log(e);
          return None;
        }
      };
      Some((return_type, return_source, return_annotation))
    }
    None => None,
  };

  if let EaslTree::Inner((position, Encloser(E::Square)), arg_asts) =
    args_list_ast
  {
    let source_path: SourceTrace = position.into();
    let ((arg_types, arg_annotations), arg_names) = match arg_asts
      .into_iter()
      .map(|arg| -> CompileResult<_> {
        let (t_ast, arg_name_ast) = extract_type_annotation_ast(arg);
        let t = match t_ast {
          Some(t_ast) => {
            Some(AbstractType::from_easl_tree(t_ast, typedefs, skolems)?)
          }
          None => None,
        };
        let (arg_name_ast, arg_annotation) =
          extract_annotation(arg_name_ast, errors);
        if let EaslTree::Leaf(arg_name_pos, arg_name) = arg_name_ast {
          let arg_name_source_trace: SourceTrace = arg_name_pos.into();
          if let Some(arg_annotation) = arg_annotation {
            let (attributes, residual) = IOAttributes::parse_from_annotation(
              arg_annotation,
              Some((arg_name.clone().into(), arg_name_source_trace.clone())),
              errors,
            );
            let mut has_var = false;
            let mut has_ref = false;
            for (name, name_source, value) in residual {
              match (&*name, value) {
                ("var", None) => has_var = true,
                ("ref", None) => has_ref = true,
                _ => errors.log(CompileError {
                  kind: InvalidArgumentAnnotation,
                  source_trace: name_source,
                }),
              }
            }
            let arg_annotation = FunctionArgumentAnnotation {
              var: has_var && !has_ref,
              ownership: match (has_var, has_ref) {
                (true, true) => Ownership::MutableReference,
                (false, true) => Ownership::Reference,
                _ => Ownership::Owned,
              },
              attributes,
            };
            Ok((
              (t, arg_annotation),
              (arg_name.into(), arg_name_source_trace),
            ))
          } else {
            Ok((
              (
                t,
                FunctionArgumentAnnotation::empty(
                  arg_name_source_trace.clone(),
                ),
              ),
              (arg_name.into(), arg_name_source_trace),
            ))
          }
        } else {
          err(InvalidArgumentName, source_path.clone())
        }
      })
      .collect::<CompileResult<(
        (Vec<Option<AbstractType>>, Vec<FunctionArgumentAnnotation>),
        Vec<(Arc<str>, SourceTrace)>,
      )>>() {
      Ok(x) => x,
      Err(e) => {
        errors.log(e);
        return None;
      }
    };
    Some((
      source_path,
      arg_names,
      arg_types,
      arg_annotations,
      return_info,
    ))
  } else {
    errors.log(CompileError::new(
      FunctionSignatureNotSquareBrackets,
      args_list_ast.position().into(),
    ));
    return None;
  }
}

#[derive(Clone, Copy, PartialEq, Eq)]
pub(crate) enum SyntaxTreeContext {
  Default,
  MatchPattern,
}

pub(crate) fn compile_typed_name(
  name: Arc<str>,
  ownership: Ownership,
  ty: ExpTypeInfo,
  target: CompilerTarget,
  names: &mut NameContext,
) -> String {
  let mut type_name = ty.monomorphized_name(names, target);
  let value_name_follower = if target == CompilerTarget::C
    && let Some(index) = type_name.chars().position(|i| i == '[')
  {
    type_name.split_off(index)
  } else {
    String::new()
  };
  match target {
    CompilerTarget::WGSL => {
      format!(
        "{}: {}",
        compile_word(name),
        match ownership {
          Ownership::Owned => type_name,
          Ownership::Pointer(address_space, _) => {
            format!(
              "ptr<{}, {type_name}>",
              address_space
                .compile()
                .expect("pointer address space has no WGSL representation")
            )
          }
          Ownership::Reference | Ownership::MutableReference => {
            panic!(
              "encountered raw reference in argument ownership, this \
               should have been monomorphized into a pointer"
            )
          }
        }
      )
    }
    CompilerTarget::C => {
      format!(
        "{}{} {}{value_name_follower}",
        type_name,
        match ownership {
          Ownership::Owned => "",
          Ownership::Pointer(_, _) => "*",
          Ownership::Reference | Ownership::MutableReference => {
            panic!(
              "encountered raw reference in argument ownership, this \
               should have been monomorphized into a pointer"
            )
          }
        },
        compile_word(name)
      )
    }
    CompilerTarget::VM => panic!(),
  }
}

/// The names an expression binds, by what binds them (see
/// `TypedExp::local_bindings`).
#[derive(Default)]
pub struct LocalBindings {
  /// Names bound to values: `let` items, `match` payloads, `for` variables.
  /// None of these is ever a reference.
  pub values: HashSet<Arc<str>>,
  /// `let` items that aren't `var`s.
  pub(crate) immutable_lets: HashSet<Arc<str>>,
  pub(crate) match_payloads: HashSet<Arc<str>>,
  pub(crate) owned_params: HashSet<Arc<str>>,
  pub(crate) reference_params: HashSet<Arc<str>>,
}

/// How a call passes one reference argument to a function variant made by
/// `TypedExp::monomorphize_reference_address_spaces`.
enum RefArgPassing {
  /// Substituted into the variant: a global, or a static field path into
  /// one.
  Inlined {
    root: Arc<str>,
    path: Vec<Arc<str>>,
    /// The argument itself, substituted for the parameter.
    place: TypedExp,
    user_written: bool,
  },
  /// A read-only reference to a place in a storage/uniform global that
  /// isn't a static path (a runtime index): the variant takes the value
  /// instead, the snapshot the reference reads on every runtime.
  Copied,
  Pointer(VariableAddressSpace, RefMutability),
}

impl RefArgPassing {
  fn key(&self) -> String {
    match self {
      RefArgPassing::Inlined { root, path, .. } => {
        format!("inlined {root}.{}", path.join("."))
      }
      RefArgPassing::Copied => "copied".to_string(),
      RefArgPassing::Pointer(space, mutability) => {
        format!("pointer {space:?} {mutability:?}")
      }
    }
  }
}

/// The variants `monomorphize_reference_address_spaces` has made, by
/// (implementation address, each ref arg's `RefArgPassing::key`).
pub(crate) type ReferenceVariants =
  HashMap<(usize, Vec<String>), Arc<RwLock<AbstractFunctionSignature>>>;

impl TypedExp {
  /// Expands n-ary applications of associative functions into nested
  /// binary ones: `(+ a b c)` becomes `(+ (+ a b) c)`.
  /// Expands each application of an associative function with other than
  /// two arguments into nested two-argument ones, `(+ a b c)` into
  /// `(+ (+ a b) c)`. Each step calls the n-ary application's function,
  /// unless `step_callee` gives it another callee and its return type for
  /// the step's operand types (an application with `scalar_operands`
  /// whose step mixes a vector and a scalar).
  pub(crate) fn expand_associative_applications(
    &mut self,
    step_callee: &impl Fn(&TypedExp, [Type; 2]) -> Option<(TypedExp, Type)>,
  ) {
    self
      .walk_mut::<()>(&mut |exp| {
        loop {
          let mut needs_another_loop = false;
          take(&mut exp.kind, |exp_kind| {
            if let ExpKind::Application(f, args) = exp_kind {
              if let ExpKind::Name(_) = &f.kind
                && let Type::Function(x) = f.data.kind.unwrap_known()
                && let Some(abstract_ancestor) = &x.abstract_ancestor
                && abstract_ancestor.read().unwrap().associative
                && args.len() != 2
              {
                let mut args_iter = args.into_iter();
                let mut new_exp = args_iter.next().unwrap();
                if args_iter.len() == 0 {
                  needs_another_loop = true;
                } else {
                  while let Some(next_arg) = args_iter.next() {
                    let operand_types = [
                      new_exp.data.unwrap_known(),
                      next_arg.data.unwrap_known(),
                    ];
                    let (callee, data) = match step_callee(&f, operand_types) {
                      Some((callee, return_type)) => {
                        (Box::new(callee), return_type.known().into())
                      }
                      None => (f.clone(), exp.data.clone()),
                    };
                    new_exp = Exp {
                      kind: ExpKind::Application(
                        callee,
                        vec![new_exp, next_arg],
                      ),
                      data,
                      source_trace: exp.source_trace.clone(),
                    };
                  }
                }
                new_exp.kind
              } else {
                ExpKind::Application(f, args)
              }
            } else {
              exp_kind
            }
          });
          if !needs_another_loop {
            break;
          }
        }
        Ok(true)
      })
      .unwrap();
  }
  /// Rewrites applications that index data (`(arr i)`, `(v i)`, `(m i)`)
  /// into `Access(ArrayIndex(i), ...)` expressions.
  pub(crate) fn normalize_pseudoapplication_data_accesses(&mut self) {
    self
      .walk_mut(&mut |exp| {
        if let ExpKind::Application(f, _) = &exp.kind {
          let f_type = f.data.unwrap_known();
          let is_data_access = matches!(f_type, Type::Array(_, _))
            || f_type.is_vector()
            || f_type.is_matrix();
          if is_data_access {
            take(&mut exp.kind, |kind| {
              let ExpKind::Application(f, mut args) = kind else {
                panic!()
              };
              ExpKind::Access(
                Accessor::ArrayIndex(args.remove(0).into()),
                f.into(),
              )
            });
          }
        }
        Ok::<bool, Never>(true)
      })
      .unwrap();
  }
  /// Binds each non-place argument passed to a mutable-reference
  /// parameter of a composite function (a closure's scope, mostly) to a
  /// variable made just before the statement needing it, so it's evaluated
  /// exactly where the argument was: after earlier statements, and once per
  /// loop iteration or `match` arm that reaches it. A closure's scope gets
  /// its writes copied back into the variables it captured right after
  /// that statement (`closure_scope_copy_backs`): the capture checks let a
  /// closure written directly as a statement's call argument mutate its
  /// captures (`call_scoped_closures`). Returns what's left for the
  /// enclosing statement: bindings to make before it, copy-backs to run
  /// after it.
  pub(crate) fn extract_non_bound_mutable_references(
    &mut self,
    names: &RwLock<NameContext>,
  ) -> LiftedArguments {
    let bind_locally = |exp: &mut TypedExp, value_used: bool| {
      let lifted = exp.extract_non_bound_mutable_references(names);
      exp.bind_lifted_arguments(lifted, value_used, names);
    };
    let mut pending = LiftedArguments::default();
    self
      .walk_mut(&mut |node: &mut TypedExp| -> Result<bool, Never> {
        match &mut node.kind {
          ExpKind::Let(bindings, body) => {
            let mut new_bindings = Vec::with_capacity(bindings.len());
            let mut remaining = std::mem::take(bindings).into_iter();
            while let Some((name, st, kind, mut value)) = remaining.next() {
              let lifted = value.extract_non_bound_mutable_references(names);
              new_bindings.extend(lifted.bindings);
              new_bindings.push((name, st, kind, value));
              if !lifted.copy_backs.is_empty() {
                // The copy-backs run right after this binding, before the
                // rest.
                let rest: Vec<_> = remaining.by_ref().collect();
                take(&mut **body, |body| {
                  let data = body.data.clone();
                  let b = ExpBuilder::at(&body.source_trace);
                  let rest = if rest.is_empty() {
                    body
                  } else {
                    let_around(rest, body)
                  };
                  let mut statements = lifted.copy_backs;
                  statements.push(rest);
                  b.with_data(ExpKind::Block(statements), data)
                });
              }
            }
            *bindings = new_bindings;
            bind_locally(body, true);
            return Ok(false);
          }
          ExpKind::Block(statements) => {
            let last = statements.len().saturating_sub(1);
            for (i, statement) in statements.iter_mut().enumerate() {
              bind_locally(statement, i == last);
            }
            return Ok(false);
          }
          ExpKind::Match(scrutinee, arms) => {
            pending
              .extend(scrutinee.extract_non_bound_mutable_references(names));
            for (_, arm) in arms.iter_mut() {
              bind_locally(arm, true);
            }
            return Ok(false);
          }
          ExpKind::ForLoop {
            increment_variable_initial_value_expression,
            continue_condition_expression,
            update_expression,
            body_expression,
            ..
          } => {
            pending.extend(
              increment_variable_initial_value_expression
                .extract_non_bound_mutable_references(names),
            );
            pending.extend(
              continue_condition_expression
                .extract_non_bound_mutable_references(names),
            );
            if let Some(update) = update_expression {
              bind_locally(update, false);
            }
            bind_locally(body_expression, false);
            return Ok(false);
          }
          ExpKind::WhileLoop {
            condition_expression,
            body_expression,
          } => {
            pending.extend(
              condition_expression.extract_non_bound_mutable_references(names),
            );
            bind_locally(body_expression, false);
            return Ok(false);
          }
          ExpKind::Function(_, body) => {
            bind_locally(body, true);
            return Ok(false);
          }
          _ => {}
        }
        let ExpKind::Application(f_exp, args) = &mut node.kind else {
          return Ok(true);
        };
        let args_to_lift: Vec<usize> = {
          let Type::Function(f) = f_exp.data.unwrap_known() else {
            return Ok(true);
          };
          let Some(abstract_f) = &f.abstract_ancestor else {
            return Ok(true);
          };
          let abstract_f = abstract_f.read().unwrap();
          let FunctionImplementationKind::Composite(_) =
            abstract_f.implementation
          else {
            return Ok(true);
          };
          abstract_f
            .arg_types
            .iter()
            .enumerate()
            .filter_map(|(i, (_, ownership))| {
              if *ownership == Ownership::MutableReference
                && i < args.len()
                && args[i].name_or_inner_accessed_name().is_none()
              {
                Some(i)
              } else {
                None
              }
            })
            .collect()
        };
        for i in args_to_lift {
          let gensym: Arc<str> = names.write().unwrap().gensym("scope_arg");
          let old_arg = args[i].clone();
          args[i] = ExpBuilder::at(&old_arg.source_trace)
            .with_data(ExpKind::Name(gensym.clone()), old_arg.data.clone());
          let mut value = old_arg;
          pending.extend(value.extract_non_bound_mutable_references(names));
          pending
            .copy_backs
            .extend(value.closure_scope_copy_backs(&gensym));
          pending.bindings.push((
            gensym,
            value.source_trace.clone(),
            VariableKind::Var,
            value,
          ));
        }
        Ok(true)
      })
      .unwrap();
    pending
  }
  /// Wraps this statement in what `extract_non_bound_mutable_references`
  /// lifted out of it: its bindings before it, its copy-backs after it
  /// (before the `return`, for a `return`), yielding its value when
  /// `value_used`.
  pub(crate) fn bind_lifted_arguments(
    &mut self,
    lifted: LiftedArguments,
    value_used: bool,
    names: &RwLock<NameContext>,
  ) {
    let LiftedArguments {
      bindings,
      copy_backs,
    } = lifted;
    if bindings.is_empty() && copy_backs.is_empty() {
      return;
    }
    take(self, |exp| {
      let exp = if copy_backs.is_empty() {
        exp
      } else {
        let b = ExpBuilder::at(&exp.source_trace);
        let result = names.write().unwrap().gensym("statement_value");
        match exp.kind {
          ExpKind::Return(value) if value.data.unwrap_known() == Type::Unit => {
            let mut statements = vec![*value];
            statements.extend(copy_backs);
            statements
              .push(b.with_data(ExpKind::Return(Box::new(b.unit())), exp.data));
            b.block(statements)
          }
          ExpKind::Return(value) => {
            // `then_run` ends with the value; return it from there.
            b.then_run(*value, result, copy_backs).returning(exp.data)
          }
          kind if value_used => {
            b.then_run(Exp { kind, ..exp }, result, copy_backs)
          }
          kind => {
            let mut statements = vec![Exp { kind, ..exp }];
            statements.extend(copy_backs);
            b.block(statements)
          }
        }
      };
      if bindings.is_empty() {
        exp
      } else {
        let_around(bindings, exp)
      }
    });
  }
  /// This expression with its final value returned: `(return v)` in place
  /// of the value `v` ending it, through `let`s and blocks. `data` is the
  /// `return`'s.
  fn returning(self, data: ExpTypeInfo) -> TypedExp {
    let Exp {
      kind,
      data: own_data,
      source_trace,
    } = self;
    match kind {
      ExpKind::Let(bindings, body) => Exp {
        kind: ExpKind::Let(bindings, Box::new(body.returning(data.clone()))),
        data,
        source_trace,
      },
      ExpKind::Block(mut statements) => {
        if let Some(last) = statements.pop() {
          statements.push(last.returning(data.clone()));
        }
        Exp {
          kind: ExpKind::Block(statements),
          data,
          source_trace,
        }
      }
      kind => Exp {
        kind: ExpKind::Return(Box::new(Exp {
          kind,
          data: own_data,
          source_trace: source_trace.clone(),
        })),
        data,
        source_trace,
      },
    }
  }
  /// When this is a closure's scope construction (`(scope_struct captures...)`
  /// typed as the closure), the copy-backs giving the closure's writes back
  /// to what it captured once it's done, its scope held in `scope_arg`: one
  /// `(= capture scope_arg.field)` per captured place the closure may write.
  fn closure_scope_copy_backs(&self, scope_arg: &Arc<str>) -> Vec<TypedExp> {
    let Some(written) = self.closure_scope_fields_written() else {
      return vec![];
    };
    let (Application(_, captures), Some(scope), Some(scope_type)) = (
      &self.kind,
      self.closure_signature().and_then(|s| s.closure_scope()),
      self.data.with_known(|t| t.closure_data_type()),
    ) else {
      return vec![];
    };
    let b = ExpBuilder::at(&self.source_trace);
    scope
      .fields
      .iter()
      .zip(captures.iter())
      .filter(|(field, capture)| {
        written.as_ref().is_none_or(|w| w.contains(&field.name))
          && capture.name_or_inner_accessed_name().is_some()
      })
      .map(|(field, capture)| {
        let t = capture.data.unwrap_known();
        b.assign(
          capture.clone(),
          b.field(b.name(scope_arg, &scope_type), &field.name, t),
        )
      })
      .collect()
  }
  /// Puts `Program::add_dispatch_copy_backs`' copy-backs into this function
  /// (its whole `Function` expression): each dispatch's, right after the
  /// statement it is.
  pub(crate) fn add_dispatch_copy_backs(
    &mut self,
    program: &Program,
    errors: &mut ErrorLog,
  ) {
    let mut follow_ups: HashMap<*const TypedExp, Vec<TypedExp>> =
      HashMap::new();
    let mut dispatches: HashMap<*const TypedExp, (Arc<str>, SourceTrace)> =
      HashMap::new();
    self
      .walk_mut_with_ctx(
        &mut |exp, ctx| {
          let copy_backs = exp.dispatch_copy_backs(program, ctx, errors);
          if let Some((first, _)) = copy_backs.first() {
            let address = &*exp as *const TypedExp;
            dispatches
              .insert(address, (first.clone(), exp.source_trace.clone()));
            follow_ups.insert(
              address,
              copy_backs.into_iter().map(|(_, c)| c).collect(),
            );
          }
          Ok::<bool, Never>(true)
        },
        &mut ImmutableProgramLocalContext::empty(program),
      )
      .unwrap();
    if follow_ups.is_empty() {
      return;
    }
    self.place_statement_follow_ups(&mut follow_ups, &program.names);
    for address in follow_ups.keys() {
      let (captured, source_trace) = &dispatches[address];
      errors.log(CompileError::new(
        CantMutateDispatchedClosureCapture(display_name(captured).to_string()),
        source_trace.clone(),
      ));
    }
  }
  /// When this is a GPU dispatch, the copy-backs giving its dispatched
  /// closures' writes back to what they captured, each with the captured
  /// variable's name (`LiftedCapture::copy_backs`). A written capture
  /// that isn't a mutable place is `CantMutateDispatchedClosureCapture`.
  fn dispatch_copy_backs(
    &self,
    program: &Program,
    ctx: &ImmutableProgramLocalContext,
    errors: &mut ErrorLog,
  ) -> Vec<(Arc<str>, TypedExp)> {
    let Application(f, args) = &self.kind else {
      return vec![];
    };
    let Name(builtin) = &f.kind else {
      return vec![];
    };
    let mut copy_backs = vec![];
    for arg in args.iter().take(dispatched_function_count(builtin)) {
      let Application(_, sources) = &arg.kind else {
        continue;
      };
      let Some(entry) = arg.data.with_dereferenced(|state| match state {
        TypeState::Known(Type::Function(signature)) => signature
          .abstract_ancestor
          .as_ref()
          .map(|ancestor| ancestor.read().unwrap().name.clone()),
        _ => None,
      }) else {
        continue;
      };
      let Some(captures) = program.lifted_gpu_captures.get(&entry) else {
        continue;
      };
      for (capture, source) in captures.fields.iter().zip(sources.iter()) {
        if !capture.written {
          continue;
        }
        let Some(root) = source.name_or_inner_accessed_name() else {
          continue;
        };
        let mutable = ctx.variables.get(root).is_some_and(|(variable, _)| {
          variable.kind == VariableKind::Var
            || matches!(
              variable.var_type.ownership,
              Ownership::MutableReference
                | Ownership::Pointer(_, RefMutability::Mutable)
            )
        });
        if !mutable {
          errors.log(CompileError::new(
            CantMutateDispatchedClosureCapture(display_name(root).to_string()),
            source.source_trace.clone(),
          ));
          continue;
        }
        copy_backs.extend(
          capture
            .copy_backs(source)
            .into_iter()
            .map(|copy_back| (root.clone(), copy_back)),
        );
      }
    }
    copy_backs
  }
  /// Runs `follow_ups` (keyed by the address of the statement they follow)
  /// right after their statements, wherever those are, as
  /// `bind_lifted_arguments` runs copy-backs; after a `let` binding, the
  /// rest of the `let` follows them. Placed ones are removed from the map.
  fn place_statement_follow_ups(
    &mut self,
    follow_ups: &mut HashMap<*const TypedExp, Vec<TypedExp>>,
    names: &RwLock<NameContext>,
  ) {
    let place =
      |statement: &mut TypedExp,
       value_used: bool,
       follow_ups: &mut HashMap<*const TypedExp, Vec<TypedExp>>| {
        let key = match &statement.kind {
          Return(value) => &**value as *const TypedExp,
          _ => &*statement as *const TypedExp,
        };
        if let Some(copy_backs) = follow_ups.remove(&key) {
          statement.bind_lifted_arguments(
            LiftedArguments {
              bindings: vec![],
              copy_backs,
            },
            value_used,
            names,
          );
        }
      };
    self
      .walk_mut(&mut |node: &mut TypedExp| -> Result<bool, Never> {
        match &mut node.kind {
          Block(statements) => {
            let last = statements.len().saturating_sub(1);
            for (i, statement) in statements.iter_mut().enumerate() {
              place(statement, i == last, follow_ups);
            }
          }
          Let(bindings, body) => {
            place(body, true, follow_ups);
            let after: Vec<Option<Vec<TypedExp>>> = bindings
              .iter()
              .map(|(_, _, _, value)| {
                follow_ups.remove(&(value as *const TypedExp))
              })
              .collect();
            if after.iter().any(Option::is_some) {
              // Each binding's follow-ups run right after it, before the
              // rest of the `let`.
              let mut segments: Vec<(Vec<_>, Vec<TypedExp>)> = vec![];
              let mut current = vec![];
              for (binding, after) in
                std::mem::take(bindings).into_iter().zip(after)
              {
                current.push(binding);
                if let Some(after) = after {
                  segments.push((std::mem::take(&mut current), after));
                }
              }
              take(&mut **body, |body| {
                let data = body.data.clone();
                let b = ExpBuilder::at(&body.source_trace);
                let mut rest = if current.is_empty() {
                  body
                } else {
                  let_around(current, body)
                };
                let (first_segment, first_after) = segments.remove(0);
                for (segment, after) in segments.into_iter().rev() {
                  let mut statements = after;
                  statements.push(rest);
                  rest = let_around(
                    segment,
                    b.with_data(ExpKind::Block(statements), data.clone()),
                  );
                }
                *bindings = first_segment;
                let mut statements = first_after;
                statements.push(rest);
                b.with_data(ExpKind::Block(statements), data)
              });
            }
          }
          Function(_, body) => place(body, true, follow_ups),
          Match(_, arms) => {
            for (_, arm) in arms.iter_mut() {
              place(arm, true, follow_ups);
            }
          }
          ForLoop {
            update_expression,
            body_expression,
            ..
          } => {
            if let Some(update) = update_expression {
              place(update, false, follow_ups);
            }
            place(body_expression, false, follow_ups);
          }
          WhileLoop {
            body_expression, ..
          } => place(body_expression, false, follow_ups),
          _ => {}
        }
        Ok(true)
      })
      .unwrap();
  }
  /// When this is a closure's scope construction, the captures (the
  /// construction's arguments) the closure may write.
  fn closure_captures_written(&self) -> Option<Vec<&TypedExp>> {
    let written = self.closure_scope_fields_written()?;
    let Application(_, captures) = &self.kind else {
      return None;
    };
    let scope = self.closure_signature().and_then(|s| s.closure_scope());
    Some(
      captures
        .iter()
        .enumerate()
        .filter(|(j, _)| {
          let field = scope
            .as_ref()
            .and_then(|s| s.fields.get(*j))
            .map(|f| f.name.clone());
          written
            .as_ref()
            .is_none_or(|w| field.is_none_or(|f| w.contains(&f)))
        })
        .map(|(_, capture)| capture)
        .collect(),
    )
  }
  /// When this is a GPU dispatch, the places its dispatched closures
  /// capture and may write: each gets the closure's writes back right after
  /// the dispatch (`Program::add_dispatch_copy_backs`).
  pub(crate) fn dispatched_capture_writes(&self) -> Vec<&TypedExp> {
    let Application(f, args) = &self.kind else {
      return vec![];
    };
    let Name(builtin) = &f.kind else {
      return vec![];
    };
    args
      .iter()
      .take(dispatched_function_count(builtin))
      .flat_map(|arg| arg.closure_captures_written().unwrap_or_default())
      .collect()
  }
  /// Whether evaluating this can dispatch GPU work.
  pub(crate) fn may_dispatch(&self, memo: &mut EffectsMemo) -> bool {
    self.effects_with(memo).0.iter().any(|effect| {
      matches!(effect, Effect::CPUExclusiveFunction(name)
        if dispatched_function_count(name) > 0)
    })
  }
  /// The function type of a closure's scope construction.
  pub(crate) fn closure_signature(&self) -> Option<FunctionSignature> {
    let Application(constructor, _) = &self.kind else {
      return None;
    };
    let constructs_struct = constructor.data.with_dereferenced(|state| {
      matches!(state, TypeState::Known(Type::Function(f))
      if f.abstract_ancestor.as_ref().is_some_and(|a| matches!(
        a.read().unwrap().implementation,
        FunctionImplementationKind::StructConstructor
      )))
    });
    if !constructs_struct {
      return None;
    }
    self.data.with_dereferenced(|state| match state {
      TypeState::Known(Type::Function(f)) if f.closure_scope().is_some() => {
        Some((**f).clone())
      }
      _ => None,
    })
  }
  /// When this is a closure's scope construction, the fields of the scope
  /// the closure may write: `None` inside when it may write any.
  fn closure_scope_fields_written(&self) -> Option<Option<HashSet<Arc<str>>>> {
    let signature = self.closure_signature()?;
    let closure = signature.abstract_ancestor?;
    let closure = closure.read().unwrap();
    let FunctionImplementationKind::Composite(implementation) =
      &closure.implementation
    else {
      return Some(None);
    };
    let Ok(implementation) = implementation.try_read() else {
      return Some(None);
    };
    let ExpKind::Function(arg_names, body) = &implementation.expression.kind
    else {
      return Some(None);
    };
    let Some((scope, _)) = arg_names.last() else {
      return Some(None);
    };
    Some(body.place_writes(scope, 0))
  }
  /// The fields of the variable `root` (a parameter, mostly a closure's
  /// scope) this body may write, `None` when it may write the whole
  /// variable: places rooted at it assigned to, passed by mutable reference
  /// to a builtin or to a function that may write through that parameter,
  /// or captured by a closure that may write its own copy (copied back
  /// here). `depth` bounds the calls followed; past it, every call writes.
  pub(crate) fn place_writes(
    &self,
    root: &Arc<str>,
    depth: usize,
  ) -> Option<HashSet<Arc<str>>> {
    let mut fields = HashSet::new();
    let mut whole = false;
    let mut written = |place: &TypedExp| match place.scope_field(root) {
      Some(Some(field)) => {
        fields.insert(field);
      }
      Some(None) => whole = true,
      None => {}
    };
    self
      .walk(&mut |exp| {
        let Application(f, args) = &exp.kind else {
          return Ok::<bool, Never>(true);
        };
        if let Name(callee) = &f.kind
          && (ASSIGNMENT_OPS.contains(&**callee)
            || ATOMIC_MUTATION_OPS.contains(&**callee))
          && let Some(target) = args.first()
        {
          written(target);
        }
        for capture in exp.dispatched_capture_writes() {
          written(capture);
        }
        let Some(signature) = f.data.with_dereferenced(|state| match state {
          TypeState::Known(Type::Function(signature)) => {
            Some((**signature).clone())
          }
          _ => None,
        }) else {
          return Ok(true);
        };
        let callee = signature.abstract_ancestor.clone();
        for (i, ((param, _), arg)) in
          signature.args.iter().zip(args.iter()).enumerate()
        {
          // The callee's own declaration says how it takes the argument:
          // a call's view of it can be less precise.
          let ownership = callee
            .as_ref()
            .and_then(|c| c.read().unwrap().arg_types.get(i).map(|(_, o)| *o))
            .unwrap_or(param.var_type.ownership);
          if !matches!(
            ownership,
            Ownership::MutableReference
              | Ownership::Pointer(_, RefMutability::Mutable)
          ) {
            continue;
          }
          match arg.closure_captures_written() {
            // A closure's scope passed in: its captures it may write.
            Some(captures) => {
              for capture in captures {
                written(capture);
              }
            }
            None => {
              if callee.as_ref().is_none_or(|callee| {
                callee.read().unwrap().may_write_argument(i, depth + 1)
              }) {
                written(arg);
              }
            }
          }
        }
        Ok(true)
      })
      .unwrap();
    (!whole).then_some(fields)
  }
  /// When this place (a name, with field accesses and indexing) is rooted at
  /// `scope`: the field of it the place is in, or `None` inside for the
  /// whole scope.
  fn scope_field(&self, scope: &Arc<str>) -> Option<Option<Arc<str>>> {
    match &self.kind {
      Name(name) => (name == scope).then_some(None),
      Access(Accessor::Field(field), inner) if matches!(&inner.kind, Name(name) if name == scope) => {
        Some(Some(field.clone()))
      }
      Access(_, inner) => inner.scope_field(scope),
      Application(f, _)
        if f.data.with_dereferenced(|state| {
          matches!(state, TypeState::Known(Type::Array(..)))
            || matches!(state, TypeState::Known(t @ Type::Struct(_))
              if t.is_vector() || t.is_matrix())
        }) =>
      {
        f.scope_field(scope)
      }
      _ => None,
    }
  }

  pub(crate) fn function_from_body_tree(
    source_trace: SourceTrace,
    body_trees: Vec<EaslTree>,
    return_type: ExpTypeInfo,
    arg_names: Vec<(Arc<str>, SourceTrace)>,
    args: Vec<(Variable, Vec<TypeConstraint>)>,
    typedefs: &TypeDefs,
    skolems: &Vec<(Arc<str>, Vec<TypeConstraint>)>,
    names: &mut NameContext,
  ) -> CompileResult<Self> {
    let mut body_exps = body_trees
      .into_iter()
      .map(|t| {
        Self::try_from_easl_tree(
          t,
          typedefs,
          skolems,
          SyntaxTreeContext::Default,
          names,
        )
      })
      .collect::<CompileResult<Vec<TypedExp>>>()?;
    let body = if body_exps.len() == 1 {
      body_exps.remove(0)
    } else {
      Exp {
        data: Unknown.into(),
        source_trace: source_trace.clone(),
        kind: ExpKind::Block(body_exps),
      }
    };
    Ok(Exp {
      data: Known(Type::Function(Box::new(FunctionSignature {
        bounded_generics: vec![],
        abstract_ancestor: None,
        args,
        return_type,
      })))
      .into(),
      kind: ExpKind::Function(arg_names, Box::new(body)),
      source_trace,
    })
  }
  pub(crate) fn try_from_easl_tree(
    tree: EaslTree,
    typedefs: &TypeDefs,
    skolems: &Vec<(Arc<str>, Vec<TypeConstraint>)>,
    ctx: SyntaxTreeContext,
    names: &mut NameContext,
  ) -> CompileResult<Self> {
    let tree = if ctx == SyntaxTreeContext::MatchPattern {
      tree
    } else {
      typedefs.expand_several_values_construction(tree)
    };
    Ok(match tree {
      EaslTree::Leaf(position, leaf) => {
        let leaf: Arc<str> = leaf.into();
        let source_trace: SourceTrace = position.into();
        if &*leaf == "true" || &*leaf == "false" {
          Exp {
            kind: ExpKind::BooleanLiteral(&*leaf == "true"),
            data: Known(Type::Bool).into(),
            source_trace,
          }
        } else if let Some(num_exp) = parse_number(&leaf, source_trace.clone())
        {
          num_exp
        } else if &*leaf == "_".to_string() {
          Exp {
            kind: ExpKind::Wildcard,
            data: Unknown.into(),
            source_trace,
          }
        } else if leaf.contains('.') && leaf.chars().next() != Some('.') {
          let mut segments = leaf.split('.');
          if let Some(root_name) = segments.next() {
            segments.fold(
              Exp {
                kind: ExpKind::Name(root_name.into()),
                data: Unknown.into(),
                source_trace: source_trace.clone(),
              },
              |inner_expression, accessor_name| Exp {
                kind: ExpKind::Access(
                  Accessor::new(accessor_name.into()),
                  Box::new(inner_expression),
                ),
                data: Unknown.into(),
                source_trace: source_trace.clone(),
              },
            )
          } else {
            return err(InvalidToken(leaf.to_string()), source_trace);
          }
        } else {
          Exp {
            kind: ExpKind::Name(leaf),
            data: Unknown.into(),
            source_trace,
          }
        }
      }
      EaslTree::Inner((position, encloser_or_operator), children) => {
        use crate::parse::Encloser as E;
        use crate::parse::Operator as O;
        use fsexp::syntax::EncloserOrOperator::*;
        let encloser_or_operator_source_trace: SourceTrace = position.into();
        let mut children_iter = children.into_iter();
        match encloser_or_operator {
          Encloser(E::Parens) => {
            if let Some(first_child) = children_iter.next() {
              match &first_child {
                EaslTree::Leaf(position, first_child_name) => {
                  let source_trace: SourceTrace = position.clone().into();
                  if first_child_name.starts_with(".") {
                    if children_iter.len() == 1 {
                      Some(Exp {
                        data: Unknown.into(),
                        kind: ExpKind::Access(
                          Accessor::new(
                            first_child_name
                              .chars()
                              .skip(1)
                              .collect::<String>()
                              .into(),
                          ),
                          Box::new(Self::try_from_easl_tree(
                            children_iter.next().unwrap(),
                            typedefs,
                            skolems,
                            ctx,
                            names,
                          )?),
                        ),
                        source_trace,
                      })
                    } else {
                      return err(AccessorHadMultipleArguments, source_trace);
                    }
                  } else {
                    match first_child_name.as_str() {
                      "discard" | "break" | "continue" => {
                        if children_iter.len() == 0 {
                          Some(Exp {
                            data: Unknown.into(),
                            kind: match first_child_name.as_str() {
                              "discard" => ExpKind::Discard,
                              "break" => ExpKind::Break,
                              "continue" => ExpKind::Continue,
                              _ => unreachable!(),
                            },
                            source_trace,
                          })
                        } else {
                          return err(
                            BuiltInOperatorTakesNoArguments(
                              first_child_name.clone(),
                            ),
                            position.into(),
                          );
                        }
                      }
                      "fn" => {
                        let Some(arg_list_ast) = children_iter.next() else {
                          return err(FnMissingArgumentList, source_trace);
                        };
                        let mut errors = ErrorLog::new();
                        let parsed_arg_list =
                          arg_list_and_return_type_from_easl_tree(
                            arg_list_ast,
                            typedefs,
                            skolems,
                            &mut errors,
                          );
                        if let Some(err) = errors.into_iter().next() {
                          return Err(err);
                        }
                        let Some((
                          _,
                          arg_names,
                          arg_types,
                          arg_annotations,
                          return_info,
                        )) = parsed_arg_list
                        else {
                          return err(FnMissingArgumentList, source_trace);
                        };
                        // A lambda's parameters take `@var`, which only makes
                        // them assignable in its body; nothing else.
                        if let Some((_, (_, arg_source_trace))) =
                          arg_annotations.iter().zip(arg_names.iter()).find(
                            |(annotation, _)| {
                              annotation.ownership != Ownership::Owned
                                || !annotation.attributes.attributes.is_empty()
                            },
                          )
                        {
                          return err(
                            AnnotatedLambdaParameter,
                            arg_source_trace.clone(),
                          );
                        }
                        if let Some((_, return_source, Some(_))) = &return_info
                        {
                          return err(
                            AnnotatedLambdaParameter,
                            return_source.clone(),
                          );
                        }
                        let concrete_return_type: TypeState = match return_info
                        {
                          Some((return_type, return_type_source_trace, _)) => {
                            return_type
                              .concretize(
                                skolems,
                                typedefs,
                                return_type_source_trace,
                              )?
                              .known()
                          }
                          None => TypeState::Unknown,
                        };
                        let concrete_return_type: ExpTypeInfo =
                          TypeState::UnificationVariable(Arc::new(
                            RwLock::new(concrete_return_type),
                          ))
                          .into();
                        Some(Exp {
                          data: Type::Function(Box::new(FunctionSignature {
                            bounded_generics: vec![],
                            abstract_ancestor: None,
                            args: arg_types
                              .into_iter()
                              .zip(arg_names.iter())
                              .zip(arg_annotations.iter())
                              .map(
                                |((t, (_, arg_source_trace)), annotation)| {
                                  Ok((
                                    Variable {
                                      kind: if annotation.var {
                                        VariableKind::Var
                                      } else {
                                        VariableKind::Let
                                      },
                                      var_type: match t {
                                        Some(t) => t
                                          .concretize(
                                            skolems,
                                            typedefs,
                                            arg_source_trace.clone(),
                                          )?
                                          .known()
                                          .into(),
                                        None => TypeState::Unknown.into(),
                                      },
                                    },
                                    vec![],
                                  ))
                                },
                              )
                              .collect::<Result<Vec<_>, _>>()?,
                            return_type: concrete_return_type.clone(),
                          }))
                          .known()
                          .into(),
                          kind: ExpKind::Function(
                            arg_names,
                            Box::new(Exp {
                              data: concrete_return_type,
                              kind: ExpKind::Block({
                                let mut body_forms = vec![];
                                while let Some(exp) = children_iter.next() {
                                  body_forms.push(
                                    TypedExp::try_from_easl_tree(
                                      exp, typedefs, skolems, ctx, names,
                                    )?,
                                  );
                                }
                                body_forms
                              }),
                              source_trace: source_trace.clone(),
                            }),
                          ),
                          source_trace,
                        })
                      }
                      "let" => {
                        if children_iter.len() < 1 {
                          return err(LetBlockMissingBindings, source_trace);
                        }
                        let bindings_ast = children_iter.next().unwrap();
                        let mut child_exps = children_iter
                          .by_ref()
                          .map(|child| {
                            Self::try_from_easl_tree(
                              child, typedefs, skolems, ctx, names,
                            )
                          })
                          .collect::<CompileResult<Vec<Self>>>()?;
                        let body_exp = if child_exps.len() == 1 {
                          child_exps.remove(0)
                        } else {
                          Exp {
                            data: Unknown.into(),
                            kind: ExpKind::Block(child_exps),
                            source_trace: encloser_or_operator_source_trace
                              .clone(),
                          }
                        };
                        if let EaslTree::Inner(
                          (_, Encloser(E::Square)),
                          binding_asts,
                        ) = bindings_ast
                        {
                          if binding_asts.len() % 2 == 0 {
                            let mut binding_asts_iter =
                              binding_asts.into_iter();
                            let mut bindings = vec![];
                            while let Some(name_ast) = binding_asts_iter.next()
                            {
                              let value_ast = binding_asts_iter.next().unwrap();
                              let (ty, name_ast) = extract_type_annotation(
                                name_ast, typedefs, skolems,
                              )?;
                              let mut errors = ErrorLog::new();
                              let (name_ast, name_annotation) =
                                extract_annotation(name_ast, &mut errors);
                              if let Some(annotation_error) =
                                errors.into_iter().next()
                              {
                                return Err(annotation_error.clone());
                              }
                              match name_ast {
                                EaslTree::Leaf(pos, name) => {
                                  if name == "_" {
                                    return err(
                                      WildcardOutsidePattern,
                                      pos.into(),
                                    );
                                  } else {
                                    bindings.push((
                                      name.into(),
                                      pos.into(),
                                      match name_annotation {
                                        None => VariableKind::Let,
                                        Some(
                                          ref annotation @ Annotation {
                                            kind:
                                              AnnotationKind::Singular(
                                                ref tag,
                                                ..,
                                              ),
                                            ..
                                          },
                                        ) => match &**tag {
                                          "var" => VariableKind::Var,
                                          _ => {
                                            let source_trace =
                                              annotation.source_trace.clone();
                                            return err(
                                              InvalidVariableAnnotation(
                                                annotation.clone().into(),
                                              ),
                                              source_trace,
                                            );
                                          }
                                        },
                                        Some(annotation) => {
                                          let source_trace =
                                            annotation.source_trace.clone();
                                          return err(
                                            InvalidVariableAnnotation(
                                              annotation.into(),
                                            ),
                                            source_trace,
                                          );
                                        }
                                      },
                                      {
                                        let mut value_exp =
                                          Self::try_from_easl_tree(
                                            value_ast, typedefs, skolems, ctx,
                                            names,
                                          )?;
                                        if let Some(ty) = ty {
                                          value_exp.data = ty
                                            .concretize(
                                              skolems,
                                              typedefs,
                                              source_trace.clone(),
                                            )?
                                            .known()
                                            .into();
                                        }
                                        value_exp
                                      },
                                    ));
                                  }
                                }
                                EaslTree::Inner((position, _), _) => {
                                  return err(
                                    ExpectedBindingName,
                                    position.into(),
                                  );
                                }
                              }
                            }
                            Some(Exp {
                              data: Unknown.into(),
                              kind: ExpKind::Let(bindings, Box::new(body_exp)),
                              source_trace: encloser_or_operator_source_trace
                                .clone(),
                            })
                          } else {
                            return err(
                              OddNumberOfChildrenInLetBindings,
                              source_trace,
                            );
                          }
                        } else {
                          return err(
                            LetBindingsNotSquareBracketed,
                            source_trace,
                          );
                        }
                      }
                      "do" => {
                        let child_exps = children_iter
                          .by_ref()
                          .map(|child| {
                            Self::try_from_easl_tree(
                              child, typedefs, skolems, ctx, names,
                            )
                          })
                          .collect::<CompileResult<Vec<Self>>>()?;
                        Some(Exp {
                          data: Unknown.into(),
                          kind: ExpKind::Block(child_exps),
                          source_trace,
                        })
                      }
                      "match" => {
                        let scrutinee = Self::try_from_easl_tree(
                          children_iter.next().ok_or_else(|| {
                            CompileError::new(
                              MatchMissingScrutinee,
                              source_trace.clone(),
                            )
                          })?,
                          typedefs,
                          skolems,
                          ctx,
                          names,
                        )?;
                        let mut arms = vec![];
                        while let Some(pattern_subtree) = children_iter.next() {
                          let value_subtree =
                            children_iter.next().ok_or(CompileError::new(
                              MatchIncompleteArm,
                              source_trace.clone(),
                            ))?;
                          let (pattern_subtree, value_subtree) = typedefs
                            .expand_several_values_pattern(
                              pattern_subtree,
                              value_subtree,
                              names,
                            )?;
                          arms.push((
                            Self::try_from_easl_tree(
                              pattern_subtree,
                              typedefs,
                              skolems,
                              SyntaxTreeContext::MatchPattern,
                              names,
                            )?,
                            Self::try_from_easl_tree(
                              value_subtree,
                              typedefs,
                              skolems,
                              ctx,
                              names,
                            )?,
                          ));
                        }
                        if arms.is_empty() {
                          return err(MatchMissingArms, source_trace);
                        }
                        Some(Exp {
                          kind: Match(Box::new(scrutinee), arms),
                          data: Unknown.into(),
                          source_trace,
                        })
                      }
                      "for" => {
                        let header_tree =
                          children_iter.next().ok_or_else(|| {
                            CompileError::new(
                              InvalidForLoopHeader,
                              source_trace.clone(),
                            )
                          })?;
                        let (
                          increment_variable_name,
                          increment_variable_type,
                          increment_variable_initial_value_expression,
                          continue_condition_expression,
                          update_expression,
                        ) = if let EaslTree::Inner(
                          (
                            header_source_position,
                            EncloserOrOperator::Encloser(E::Square),
                          ),
                          mut header_subtrees,
                        ) = header_tree
                        {
                          match header_subtrees.len() {
                            4 => {
                              let name_subtree = header_subtrees.remove(0);
                              let init_value_subtree =
                                header_subtrees.remove(0);
                              let condition_subtree = header_subtrees.remove(0);
                              let update_subtree = header_subtrees.remove(0);
                              let (var_type_subtree, name_subtree) =
                                extract_type_annotation_ast(name_subtree);
                              (
                                if let EaslTree::Leaf(pos, name) = name_subtree
                                {
                                  (name.into(), pos.into())
                                } else {
                                  return Err(CompileError::new(
                                    InvalidForLoopHeader,
                                    header_source_position.into(),
                                  ));
                                },
                                var_type_subtree
                                  .map(|var_type_subtree| {
                                    Type::from_easl_tree(
                                      var_type_subtree,
                                      typedefs,
                                      skolems,
                                    )
                                    .map(|t| t.known())
                                  })
                                  .unwrap_or(Ok(TypeState::Unknown))?,
                                TypedExp::try_from_easl_tree(
                                  init_value_subtree,
                                  typedefs,
                                  skolems,
                                  ctx,
                                  names,
                                )?,
                                TypedExp::try_from_easl_tree(
                                  condition_subtree,
                                  typedefs,
                                  skolems,
                                  ctx,
                                  names,
                                )?,
                                TypedExp::try_from_easl_tree(
                                  update_subtree,
                                  typedefs,
                                  skolems,
                                  ctx,
                                  names,
                                )?,
                              )
                            }
                            1 | 2 => {
                              let max_value_subtree =
                                header_subtrees.pop().unwrap();
                              let (name, name_pos, var_type_subtree) =
                                if let Some(name_subtree) =
                                  header_subtrees.pop()
                                {
                                  let (var_type_subtree, name_subtree) =
                                    extract_type_annotation_ast(name_subtree);
                                  let EaslTree::Leaf(pos, name) = name_subtree
                                  else {
                                    return Err(CompileError::new(
                                      InvalidForLoopHeader,
                                      header_source_position.into(),
                                    ));
                                  };
                                  (name, pos, var_type_subtree)
                                } else {
                                  (
                                    names.gensym("loop_index").to_string(),
                                    max_value_subtree.position().clone(),
                                    None,
                                  )
                                };
                              (
                                (name.clone().into(), name_pos.clone().into()),
                                var_type_subtree
                                  .map(|var_type_subtree| {
                                    Type::from_easl_tree(
                                      var_type_subtree,
                                      typedefs,
                                      skolems,
                                    )
                                    .map(|t| t.known())
                                  })
                                  .unwrap_or(Ok(TypeState::Unknown))?,
                                TypedExp {
                                  data: TypeState::OneOf(vec![
                                    Type::F32,
                                    Type::U32,
                                    Type::I32,
                                  ])
                                  .into(),
                                  kind: ExpKind::NumberLiteral(Number::Int(0)),
                                  source_trace: name_pos.clone().into(),
                                },
                                TypedExp::try_from_easl_tree(
                                  EaslTree::Inner(
                                    (
                                      name_pos.clone(),
                                      EncloserOrOperator::Encloser(E::Parens),
                                    ),
                                    vec![
                                      EaslTree::Leaf(
                                        name_pos.clone(),
                                        "<".to_string(),
                                      ),
                                      EaslTree::Leaf(
                                        name_pos.clone(),
                                        name.clone(),
                                      ),
                                      max_value_subtree,
                                    ],
                                  ),
                                  typedefs,
                                  skolems,
                                  ctx,
                                  names,
                                )?,
                                TypedExp::try_from_easl_tree(
                                  EaslTree::Inner(
                                    (
                                      name_pos.clone(),
                                      EncloserOrOperator::Encloser(E::Parens),
                                    ),
                                    vec![
                                      EaslTree::Leaf(
                                        name_pos.clone(),
                                        "+=".to_string(),
                                      ),
                                      EaslTree::Leaf(name_pos.clone(), name),
                                      EaslTree::Leaf(
                                        name_pos.clone(),
                                        "1".to_string(),
                                      ),
                                    ],
                                  ),
                                  typedefs,
                                  skolems,
                                  ctx,
                                  names,
                                )?,
                              )
                            }
                            _ => {
                              return Err(CompileError::new(
                                InvalidForLoopHeader,
                                header_source_position.into(),
                              ));
                            }
                          }
                        } else {
                          return Err(CompileError::new(
                            InvalidForLoopHeader,
                            source_trace,
                          ));
                        };
                        let body_expressions = children_iter
                          .by_ref()
                          .map(|child| {
                            TypedExp::try_from_easl_tree(
                              child, typedefs, skolems, ctx, names,
                            )
                          })
                          .collect::<CompileResult<Vec<TypedExp>>>()?;
                        Some(Exp {
                          kind: ForLoop {
                            increment_variable_name,
                            increment_variable_type,
                            increment_variable_initial_value_expression:
                              Box::new(
                                increment_variable_initial_value_expression,
                              ),
                            continue_condition_expression: Box::new(
                              continue_condition_expression,
                            ),
                            update_expression: Some(Box::new(
                              update_expression,
                            )),
                            body_expression: Box::new(unit_body(
                              body_expressions,
                              &source_trace,
                            )),
                          },
                          data: Known(Type::Unit).into(),
                          source_trace,
                        })
                      }
                      "while" => {
                        let mut sub_expressions = children_iter
                          .by_ref()
                          .map(|child| {
                            TypedExp::try_from_easl_tree(
                              child, typedefs, skolems, ctx, names,
                            )
                          })
                          .collect::<CompileResult<Vec<TypedExp>>>()?;
                        if sub_expressions.len() < 1 {
                          return Err(CompileError::new(
                            InvalidWhileLoop,
                            source_trace,
                          ));
                        }
                        let condition_expression = sub_expressions.remove(0);
                        Some(Exp {
                          kind: ExpKind::WhileLoop {
                            condition_expression: Box::new(
                              condition_expression,
                            ),
                            body_expression: Box::new(unit_body(
                              sub_expressions,
                              &source_trace,
                            )),
                          },
                          data: Known(Type::Unit).into(),
                          source_trace,
                        })
                      }
                      "return" => {
                        if children_iter.len() == 1 {
                          let exp = TypedExp::try_from_easl_tree(
                            children_iter.next().unwrap(),
                            typedefs,
                            skolems,
                            ctx,
                            names,
                          )?;
                          Some(Exp {
                            kind: ExpKind::Return(Box::new(exp)),
                            data: TypeState::Unknown.into(),
                            source_trace,
                          })
                        } else if children_iter.len() == 0 {
                          // Bare `(return)` is sugar for `(return ())`.
                          Some(Exp {
                            kind: ExpKind::Return(Box::new(Exp {
                              kind: ExpKind::Unit,
                              data: Known(Type::Unit).into(),
                              source_trace: source_trace.clone(),
                            })),
                            data: TypeState::Unknown.into(),
                            source_trace,
                          })
                        } else {
                          return Err(CompileError::new(
                            InvalidReturn,
                            source_trace,
                          ));
                        }
                      }
                      _ => None,
                    }
                  }
                }
                _ => None,
              }
              .unwrap_or(Exp {
                kind: Application(
                  Box::new(Self::try_from_easl_tree(
                    first_child,
                    typedefs,
                    skolems,
                    ctx,
                    names,
                  )?),
                  children_iter
                    .map(|arg| {
                      Self::try_from_easl_tree(
                        arg, typedefs, skolems, ctx, names,
                      )
                    })
                    .collect::<CompileResult<_>>()?,
                ),
                data: Unknown.into(),
                source_trace: encloser_or_operator_source_trace,
              })
            } else {
              Exp {
                data: Type::Unit.known().into(),
                kind: ExpKind::Unit,
                source_trace: encloser_or_operator_source_trace,
              }
            }
          }
          Encloser(E::Square) => Exp {
            data: Type::Array(
              Some(ConcreteArraySize::Literal(children_iter.len() as u32)),
              Box::new(TypeState::Unknown.into()),
            )
            .known()
            .into(),
            kind: ArrayLiteral(
              children_iter
                .map(|ast| {
                  TypedExp::try_from_easl_tree(
                    ast, typedefs, skolems, ctx, names,
                  )
                })
                .collect::<CompileResult<Vec<TypedExp>>>()?,
            ),
            source_trace: encloser_or_operator_source_trace,
          },
          Encloser(E::Curly) => {
            return err(
              AnonymousStructsNotYetSupported,
              encloser_or_operator_source_trace,
            );
          }
          Encloser(E::LineComment) => {
            return err(
              EncounteredCommentInSource,
              encloser_or_operator_source_trace,
            );
          }
          Encloser(E::BlockComment) => {
            return err(
              EncounteredCommentInSource,
              encloser_or_operator_source_trace,
            );
          }
          Encloser(E::Quote) => TypedExp {
            data: Type::String.known().into(),
            kind: ExpKind::StringLiteral(
              if let Some(child) = children_iter.next() {
                let EaslTree::Leaf(_, raw) = child else {
                  panic!("string literal somehow had an inner node inside")
                };
                match unescape_string_literal(&raw) {
                  Ok(text) => text.into(),
                  Err(escape) => {
                    return err(
                      InvalidStringEscape(escape),
                      encloser_or_operator_source_trace,
                    );
                  }
                }
              } else {
                "".into()
              },
            ),
            source_trace: encloser_or_operator_source_trace,
          },
          Operator(o) => match o {
            O::Annotation => {
              return err(
                AnnotationNotAllowed,
                encloser_or_operator_source_trace,
              );
            }
            O::TypeAscription => {
              let mut exp = Self::try_from_easl_tree(
                children_iter.next().unwrap(),
                typedefs,
                skolems,
                ctx,
                names,
              )?;
              exp.data = Type::from_easl_tree(
                children_iter.next().unwrap(),
                typedefs,
                skolems,
              )?
              .known()
              .into();
              exp
            }
            O::ExpressionComment => unreachable!(
              "expression comment encountered, this should have been stripped"
            ),
            O::Into => {
              // `~a` is sugar for `(into a)`: rebuild the application
              // form and parse that, so `into` behaves like any
              // user-definable (and overloadable) function.
              let position = encloser_or_operator_source_trace
                .primary_position
                .clone()
                .expect("operator node without a source position");
              Self::try_from_easl_tree(
                EaslTree::Inner(
                  (position.clone(), Encloser(E::Parens)),
                  vec![
                    EaslTree::Leaf(position, "into".to_string()),
                    children_iter.next().unwrap(),
                  ],
                ),
                typedefs,
                skolems,
                ctx,
                names,
              )?
            }
          },
        }
      }
    })
  }
  /// Whether `predicate` holds for this expression or any expression nested
  /// in it. Stops at the first match.
  pub(crate) fn any_subexpression(
    &self,
    mut predicate: impl FnMut(&Self) -> bool,
  ) -> bool {
    self
      .walk(&mut |exp| if predicate(exp) { Err(()) } else { Ok(true) })
      .is_err()
  }
  /// Whether this expression may apply a function held in a local binding
  /// or reached through an accessor: it applies a function-typed callee
  /// that isn't a name, or binds a function-typed local (a parameter, `let`
  /// value, `match` binding, or loop variable) that such a call could name.
  pub(crate) fn may_apply_local_function(&self) -> bool {
    let is_function = |t: &TypeState| {
      t.with_dereferenced(|t| matches!(t, TypeState::Known(Type::Function(_))))
    };
    self.any_subexpression(|exp| match &exp.kind {
      Application(f, _) => {
        !matches!(f.kind, Name(_)) && is_function(&f.data.kind)
      }
      Function(..) => exp.data.with_dereferenced(|t| match t {
        TypeState::Known(Type::Function(f)) => f
          .args
          .iter()
          .any(|(arg, _)| is_function(&arg.var_type.kind)),
        _ => false,
      }),
      Let(bindings, _) => bindings
        .iter()
        .any(|(_, _, _, value)| is_function(&value.data.kind)),
      Match(scrutinee, arms) => {
        arms.iter().any(|(pattern, _)| match &pattern.kind {
          Name(_) => is_function(&scrutinee.data.kind),
          Application(_, args) => {
            args.iter().any(|arg| is_function(&arg.data.kind))
          }
          _ => false,
        })
      }
      ForLoop {
        increment_variable_type,
        ..
      } => is_function(increment_variable_type),
      _ => false,
    })
  }
  pub fn walk<'a, E>(
    &'a self,
    prewalk_handler: &mut impl FnMut(&'a Self) -> Result<bool, E>,
  ) -> Result<(), E> {
    if prewalk_handler(self)? {
      match &self.kind {
        Application(f, args) => {
          f.walk(prewalk_handler)?;
          for arg in args.iter() {
            arg.walk(prewalk_handler)?;
          }
        }
        Function(_, body) => body.walk(prewalk_handler)?,
        Access(access, body) => {
          if let Accessor::ArrayIndex(index_exp) = access {
            index_exp.walk(prewalk_handler)?
          }
          body.walk(prewalk_handler)?
        }
        Let(bindings, body) => {
          for (_, _, _, value) in bindings {
            value.walk(prewalk_handler)?;
          }
          body.walk(prewalk_handler)?;
        }
        Match(scrutinee, arms) => {
          scrutinee.walk(prewalk_handler)?;
          for (pattern, value) in arms {
            pattern.walk(prewalk_handler)?;
            value.walk(prewalk_handler)?;
          }
        }
        Block(expressions) => {
          for subexp in expressions {
            subexp.walk(prewalk_handler)?;
          }
        }
        ForLoop {
          increment_variable_initial_value_expression,
          continue_condition_expression,
          update_expression,
          body_expression,
          ..
        } => {
          increment_variable_initial_value_expression.walk(prewalk_handler)?;
          continue_condition_expression.walk(prewalk_handler)?;
          if let Some(update_expression) = &update_expression {
            update_expression.walk(prewalk_handler)?;
          }
          body_expression.walk(prewalk_handler)?;
        }
        WhileLoop {
          condition_expression,
          body_expression,
        } => {
          condition_expression.walk(prewalk_handler)?;
          body_expression.walk(prewalk_handler)?;
        }
        Return(exp) => exp.walk(prewalk_handler)?,
        ArrayLiteral(children) => {
          for child in children {
            child.walk(prewalk_handler)?;
          }
        }
        _ => {}
      }
    }
    Ok(())
  }
  pub fn walk_mut<E>(
    &mut self,
    prewalk_handler: &mut impl FnMut(&mut Self) -> Result<bool, E>,
  ) -> Result<(), E> {
    if prewalk_handler(self)? {
      match &mut self.kind {
        Application(f, args) => {
          f.walk_mut(prewalk_handler)?;
          for arg in args.iter_mut() {
            arg.walk_mut(prewalk_handler)?;
          }
        }
        Function(_, body) => body.walk_mut(prewalk_handler)?,

        Access(access, body) => {
          if let Accessor::ArrayIndex(index_exp) = access {
            index_exp.walk_mut(prewalk_handler)?
          }
          body.walk_mut(prewalk_handler)?
        }
        Let(bindings, body) => {
          for (_, _, _, value) in bindings {
            value.walk_mut(prewalk_handler)?;
          }
          body.walk_mut(prewalk_handler)?;
        }
        Match(scrutinee, arms) => {
          scrutinee.walk_mut(prewalk_handler)?;
          for (pattern, value) in arms {
            pattern.walk_mut(prewalk_handler)?;
            value.walk_mut(prewalk_handler)?;
          }
        }
        Block(expressions) => {
          for subexp in expressions {
            subexp.walk_mut(prewalk_handler)?;
          }
        }
        ForLoop {
          increment_variable_initial_value_expression,
          continue_condition_expression,
          update_expression,
          body_expression,
          ..
        } => {
          increment_variable_initial_value_expression
            .walk_mut(prewalk_handler)?;
          continue_condition_expression.walk_mut(prewalk_handler)?;
          if let Some(update_expression) = update_expression {
            update_expression.walk_mut(prewalk_handler)?;
          }
          body_expression.walk_mut(prewalk_handler)?;
        }
        WhileLoop {
          condition_expression,
          body_expression,
        } => {
          condition_expression.walk_mut(prewalk_handler)?;
          body_expression.walk_mut(prewalk_handler)?;
        }
        Return(exp) => exp.walk_mut(prewalk_handler)?,
        ArrayLiteral(children) => {
          for child in children {
            child.walk_mut(prewalk_handler)?;
          }
        }
        _ => {}
      }
    }
    Ok(())
  }
  pub(crate) fn walk_mut_with_ctx<E>(
    &mut self,
    prewalk_handler: &mut impl FnMut(
      &mut Self,
      &ImmutableProgramLocalContext,
    ) -> Result<bool, E>,
    ctx: &mut ImmutableProgramLocalContext,
  ) -> Result<(), E> {
    if prewalk_handler(self, ctx)? {
      match &mut self.kind {
        Application(f, args) => {
          f.walk_mut_with_ctx(prewalk_handler, ctx)?;
          for arg in args.iter_mut() {
            arg.walk_mut_with_ctx(prewalk_handler, ctx)?;
          }
        }
        Function(arg_names, body) => {
          let TypeState::Known(Type::Function(f)) = &self.data.kind else {
            unreachable!()
          };
          for (name, (arg, _)) in arg_names.iter().zip(f.args.iter()) {
            ctx.bind(&name.0, arg.clone(), name.1.clone());
          }
          body.walk_mut_with_ctx(prewalk_handler, ctx)?;
          for name in arg_names {
            ctx.unbind(&name.0);
          }
        }

        Access(access, body) => {
          if let Accessor::ArrayIndex(index_exp) = access {
            index_exp.walk_mut_with_ctx(prewalk_handler, ctx)?
          }
          body.walk_mut_with_ctx(prewalk_handler, ctx)?
        }
        Let(bindings, body) => {
          for (name, name_source_trace, kind, value) in bindings.iter_mut() {
            value.walk_mut_with_ctx(prewalk_handler, ctx)?;
            // A `let` binds a copy of its value, even when the value is
            // read through a reference (`(let [t v.age] ...)` with `v` a
            // `@ref`), as in inference.
            let mut binding_data = value.data.clone();
            binding_data.ownership = Ownership::Owned;
            ctx.bind(
              name,
              Variable::immutable(binding_data).with_kind(kind.clone()),
              name_source_trace.clone(),
            );
          }
          body.walk_mut_with_ctx(prewalk_handler, ctx)?;
          for (name, _, _, _) in bindings {
            ctx.unbind(name);
          }
        }
        Match(scrutinee, arms) => {
          scrutinee.walk_mut_with_ctx(prewalk_handler, ctx)?;
          for (pattern, value) in arms {
            pattern.walk_mut_with_ctx(prewalk_handler, ctx)?;
            let mut bound_names = vec![];
            match &mut pattern.kind {
              Name(n) => {
                bound_names.push(n.clone());
                ctx.bind(
                  n,
                  Variable {
                    kind: VariableKind::Let,
                    var_type: scrutinee.data.clone(),
                  },
                  pattern.source_trace.clone(),
                )
              }
              Application(f, args) => {
                if let Some((_, inner_exp, inner_name)) =
                  Self::try_deconstruct_enum_pattern_mut(f, args)
                {
                  bound_names.push(inner_name.clone());
                  ctx.bind(
                    &inner_name,
                    Variable {
                      kind: VariableKind::Let,
                      var_type: inner_exp.data.clone(),
                    },
                    inner_exp.source_trace.clone(),
                  );
                }
              }
              _ => {}
            }
            value.walk_mut_with_ctx(prewalk_handler, ctx)?;
            for name in bound_names {
              ctx.unbind(&name);
            }
          }
        }
        Block(expressions) => {
          for subexp in expressions {
            subexp.walk_mut_with_ctx(prewalk_handler, ctx)?;
          }
        }
        ForLoop {
          increment_variable_initial_value_expression,
          continue_condition_expression,
          update_expression,
          body_expression,
          increment_variable_name,
          increment_variable_type,
          ..
        } => {
          ctx.bind(
            &increment_variable_name.0,
            Variable::immutable(increment_variable_type.clone().into())
              .with_kind(VariableKind::Var),
            increment_variable_name.1.clone(),
          );
          increment_variable_initial_value_expression
            .walk_mut_with_ctx(prewalk_handler, ctx)?;
          continue_condition_expression
            .walk_mut_with_ctx(prewalk_handler, ctx)?;
          if let Some(update_expression) = update_expression {
            update_expression.walk_mut_with_ctx(prewalk_handler, ctx)?;
          }
          body_expression.walk_mut_with_ctx(prewalk_handler, ctx)?;
          ctx.unbind(&increment_variable_name.0);
        }
        WhileLoop {
          condition_expression,
          body_expression,
        } => {
          condition_expression.walk_mut_with_ctx(prewalk_handler, ctx)?;
          body_expression.walk_mut_with_ctx(prewalk_handler, ctx)?;
        }
        Return(exp) => exp.walk_mut_with_ctx(prewalk_handler, ctx)?,
        ArrayLiteral(children) => {
          for child in children {
            child.walk_mut_with_ctx(prewalk_handler, ctx)?;
          }
        }
        _ => {}
      }
    }
    Ok(())
  }
  /// The layout of the global this is a place rooted at, if WGSL declares
  /// it with its host type (a name, with field accesses, swizzles, and
  /// indexing on it; see `host_encoding`).
  fn host_encoded_place(&self, names: &NameContext) -> Option<BufferLayout> {
    let mut place = self;
    loop {
      match &place.kind {
        ExpKind::Name(name) => {
          return names.host_encoding.globals.get(name).copied();
        }
        ExpKind::Access(_, inner) => place = inner,
        ExpKind::Application(f, _)
          if f.data.with_known(|t| matches!(t, Type::Array(..))) =>
        {
          place = f
        }
        _ => return None,
      }
    }
  }
  /// The variant this constructs, if it's an application of an enum
  /// variant's constructor.
  pub(crate) fn constructed_enum_variant(&self) -> Option<Arc<str>> {
    let ExpKind::Application(callee, _) = &self.kind else {
      return None;
    };
    let TypeState::Known(Type::Function(signature)) = &callee.data.kind else {
      return None;
    };
    let ancestor = signature.abstract_ancestor.as_ref()?.read().unwrap();
    match &ancestor.implementation {
      FunctionImplementationKind::EnumConstructor(variant) => {
        Some(variant.clone())
      }
      _ => None,
    }
  }
  /// This enum construction as the WGSL value it builds, the enum's struct
  /// with its data words computed by `folder`: a constant expression, unlike
  /// a call of the variant's constructor function. Only a construction the
  /// folder computes is in an initializer WGSL declares
  /// (`Program::non_constant_initializers`).
  fn compile_enum_value(
    self,
    folder: &ConstantFolder,
    names: &mut NameContext,
  ) -> String {
    let enum_type = self.data.unwrap_known();
    let enum_name = enum_type.monomorphized_name(names, CompilerTarget::WGSL);
    let mut words = folder
      .fold(&self)
      .expect("a WGSL initializer's enum constructions are constant")
      .words()
      .into_iter()
      .map(|word| format!("{word}u"));
    let discriminant = words.next().unwrap();
    let data = words.collect::<Vec<_>>();
    if data.is_empty() {
      format!("{enum_name}({discriminant})")
    } else {
      format!("{enum_name}({discriminant}, array({}))", data.join(", "))
    }
  }
  /// A host-encoded place (`host_encoded_place`) in a binding with
  /// `layout` as WGSL accesses it: its host type, unconverted. An element
  /// of an array a uniform wraps (`Type::wraps_uniform_elements`) is its
  /// wrapper's `value`.
  fn compile_host_place(
    self,
    layout: BufferLayout,
    names: &mut NameContext,
    target: CompilerTarget,
  ) -> String {
    let element = |array: &TypedExp| {
      if layout == BufferLayout::Uniform
        && array.data.with_known(Type::wraps_uniform_elements)
      {
        ".value"
      } else {
        ""
      }
    };
    match self.kind {
      ExpKind::Name(name) => compile_word(name),
      ExpKind::Access(accessor, inner) => {
        let element = match accessor {
          Accessor::ArrayIndex(_) => element(&inner),
          _ => "",
        };
        let accessor = accessor.compile(&inner.data, names, target);
        inner.compile_host_place(layout, names, target) + &accessor + element
      }
      ExpKind::Application(f, mut args) => {
        let index = args.remove(0).compile_value(names, target);
        let element = element(&f);
        format!(
          "{}[{index}]{element}",
          f.compile_host_place(layout, names, target)
        )
      }
      _ => unreachable!("a host-encoded place is a name and accessors on it"),
    }
  }
  /// Compiles this expression where its value is read. A name of a
  /// reference variable (a `@ref` parameter, or a closure's scope) is a
  /// pointer in the output, so it's dereferenced.
  fn compile_value(
    self,
    names: &mut NameContext,
    target: CompilerTarget,
  ) -> String {
    let is_reference_name = matches!(self.kind, ExpKind::Name(_))
      && self.data.ownership != Ownership::Owned;
    let compiled = self.compile(
      ExpressionCompilationPosition::InnerExpression,
      names,
      target,
    );
    if is_reference_name {
      format!("(*{compiled})")
    } else {
      compiled
    }
  }
  fn compile_with_deref(
    self,
    names: &mut NameContext,
    target: CompilerTarget,
  ) -> String {
    let mut inner = self;
    let mut accessors = vec![];
    while let ExpKind::Access(accessor, subexp) = inner.kind {
      accessors.push(accessor.compile(&subexp.data, names, target));
      inner = *subexp;
    }
    let compiled_inner = inner.compile(
      ExpressionCompilationPosition::InnerExpression,
      names,
      target,
    );
    accessors
      .into_iter()
      .rev()
      .fold(format!("(*{compiled_inner})"), |acc, accessor| {
        acc + &accessor
      })
  }

  pub fn compile(
    self,
    position: ExpressionCompilationPosition,
    names: &mut NameContext,
    target: CompilerTarget,
  ) -> String {
    use ExpressionCompilationPosition::*;
    let wrap = |s: String| -> String {
      match position {
        Return => format!("\nreturn {s};"),
        InnerLine => format!("\n{s};"),
        InnerExpression => s,
      }
    };
    if let Some(layout) = self.host_encoded_place(names) {
      let t = self.data.unwrap_known();
      let raw = self.compile_host_place(layout, names, target);
      return wrap(names.host_unpack(&t, layout, raw));
    }
    if let Some(folder) = names.constant_folder.clone()
      && self.constructed_enum_variant().is_some()
    {
      return wrap(self.compile_enum_value(&folder, names));
    }
    match self.kind {
      Wildcard => panic!("compiling wildcard"),
      Unit => match position {
        Return => "".into(),
        InnerLine => "".into(),
        InnerExpression => panic!("compiling unit in inner position"),
      },
      Uninitialized => panic!("compiling Uninitialized"),
      // A returned name's value is read, so a reference variable is
      // dereferenced (see `compile_value`).
      Name(name) => wrap(
        if matches!(position, Return) && self.data.ownership != Ownership::Owned
        {
          format!("(*{})", compile_word(name))
        } else {
          compile_word(name)
        },
      ),
      NumberLiteral(num) => wrap(match num {
        Number::Int(i) => match self.data.kind.unwrap_known() {
          // An unsuffixed WGSL literal is an abstract integer, whose
          // constant arithmetic doesn't wrap at 32 bits. `-2147483648i`
          // would negate `2147483648i`, which no `i32` can hold.
          Type::I32 => match target {
            CompilerTarget::WGSL if i == i32::MIN as i64 => {
              "i32(-2147483648)".to_string()
            }
            CompilerTarget::WGSL => format!("{i}i"),
            _ => format!("{i}"),
          },
          Type::U32 => format!("{i}u"),
          Type::F32 => match target {
            CompilerTarget::WGSL => format!("{i}f"),
            CompilerTarget::C => format!("{i}.0f"),
            CompilerTarget::VM => panic!(),
          },
          _ => panic!("{:?}", self.data.kind),
        },
        Number::Float(f) => match target {
          CompilerTarget::WGSL => format!("{f}f"),
          CompilerTarget::C => {
            let s = f.to_string();
            if s.contains('.') { s } else { format!("{s}.") }
          }
          CompilerTarget::VM => panic!(),
        },
      }),
      BooleanLiteral(b) => wrap(format!("{b}")),
      StringLiteral(_) => panic!("Attempting to compile string"),
      Function(_, _) => panic!("Attempting to compile internal function"),
      Application(f, mut args) => wrap(match f.data.unwrap_known() {
        Type::Function(signature) => {
          let mut is_struct_constructor = false;
          let ExpKind::Name(name) = f.kind else {
            panic!("tried to compile application of non-name fn");
          };
          let is_assignment_operator = ASSIGNMENT_OPS.contains(name.as_ref());
          let f_str = rename_builtin_fn(&*name).unwrap_or_else(|| {
            if is_assignment_operator || INFIX_OPS.contains(name.as_ref()) {
              name.to_string()
            } else {
              compile_word(name)
            }
          });
          let arg_types = args
            .iter()
            .map(|a| a.data.unwrap_known())
            .collect::<Vec<_>>();
          // An assignment into a host-encoded place stores the value packed
          // (only `=` can, the compound assignments being integer-only).
          let packs_assigned_value = is_assignment_operator
            .then(|| args[0].host_encoded_place(names))
            .flatten()
            .filter(|layout| arg_types[0].needs_host_encoding(*layout));
          let mut arg_strs: Vec<String> = args
            .into_iter()
            .zip(if let Some(ancestor) = &signature.abstract_ancestor {
              ancestor
                .read()
                .unwrap()
                .arg_types
                .iter()
                .map(|(_, ownership)| *ownership)
                .collect::<Vec<_>>()
            } else {
              signature
                .args
                .iter()
                .map(|(arg, _)| arg.var_type.ownership)
                .collect()
            })
            .enumerate()
            .map(|(i, (arg, ownership))| {
              let mut needs_ref = false;
              let mut needs_deref = false;
              match (ownership, arg.data.ownership) {
                (Ownership::Owned, Ownership::Owned) => {}
                (Ownership::Owned, _) => needs_deref = true,
                (_, Ownership::Owned) => {
                  if !(i == 0 && is_assignment_operator) {
                    needs_ref = true;
                  }
                }
                _ => {
                  needs_deref = true;
                  if !(i == 0 && is_assignment_operator) {
                    needs_ref = true;
                  }
                }
              }

              if (needs_ref || i == 0 && is_assignment_operator)
                && let Some(layout) = arg.host_encoded_place(names)
              {
                let place = arg.compile_host_place(layout, names, target);
                if needs_ref {
                  format!("&{place}")
                } else {
                  place
                }
              } else if !needs_ref && !needs_deref {
                arg.compile(InnerExpression, names, target)
              } else {
                let mut arg_inner_value = arg;
                let mut surrounding_accessors = vec![];
                while let ExpKind::Access(accessor, inner_value) =
                  arg_inner_value.kind
                {
                  surrounding_accessors.push(accessor.compile(
                    &inner_value.data,
                    names,
                    target,
                  ));
                  arg_inner_value = *inner_value;
                }
                let mut compiled_inner_value =
                  arg_inner_value.compile(InnerExpression, names, target);
                if needs_deref {
                  compiled_inner_value = format!("(*{compiled_inner_value})");
                }
                let compiled_full_value =
                  surrounding_accessors.into_iter().rev().fold(
                    format!("{compiled_inner_value}"),
                    |acc, accessor| acc + &accessor,
                  );
                if needs_ref {
                  format!("&{compiled_full_value}")
                } else {
                  compiled_full_value
                }
              }
            })
            .collect();
          if let Some(layout) = packs_assigned_value {
            assert_eq!(f_str, "=", "only `=` assigns host-encoded values");
            let value = arg_strs.pop().unwrap();
            arg_strs.push(names.host_pack(&arg_types[0], layout, value));
          }
          if let Some(abstract_ancestor) = &signature.abstract_ancestor {
            match abstract_ancestor.read().unwrap().implementation {
              FunctionImplementationKind::Builtin {
                target_configuration,
                ..
              } => match target_configuration {
                FunctionTargetConfiguration::SpecialCased(special_case) => {
                  match special_case {
                    SpecialCasedBuiltinFunction::Print => match target {
                      CompilerTarget::WGSL => return "".into(),
                      CompilerTarget::C => {
                        return arg_types[0].c_printf_statements(
                          &arg_strs[0],
                          names,
                          target,
                        );
                      }
                      CompilerTarget::VM => panic!(),
                    },
                    SpecialCasedBuiltinFunction::ZeroedArray => {
                      return self.data.kind.monomorphized_name(names, target)
                        + "()";
                    }
                  }
                }
                FunctionTargetConfiguration::BuiltinAttributeLookup(
                  builtin_ioattribute,
                ) => return builtin_ioattribute.compiled_name().into(),
                FunctionTargetConfiguration::AliasedBuiltin(alias) => panic!(
                  "call to aliased builtin (alias of `{alias}`) survived to \
                   emission; `rewrite_aliased_builtin_calls` must run first"
                ),
                FunctionTargetConfiguration::FunctionBox(op) => panic!(
                  "a function value's {op:?} survived to emission; \
                   `defunctionalize_boxed_functions` must run first"
                ),
                FunctionTargetConfiguration::Default => {}
              },
              FunctionImplementationKind::StructConstructor => {
                is_struct_constructor = true
              }
              _ => {}
            }
          } else {
            panic!(
              "application of \"{f_str}\" reached compilation with no \
               abstract ancestor; every fully-lowered application callee \
               must carry one (closure scope constructions get the scope \
               struct's constructor attached in extract_inner_functions)"
            );
          }
          // WGSL's `^` takes only integers; on bools it's `!=`.
          let f_str = if target == CompilerTarget::WGSL
            && f_str == "^"
            && arg_types.iter().any(|t| t.is_bool_scalar_or_vector())
          {
            "!=".to_string()
          } else {
            f_str
          };
          if target == CompilerTarget::WGSL
            && BITWISE_OPERATORS.contains(&f_str.as_str())
          {
            broadcast_scalar_operand(&arg_types, &mut arg_strs, names);
          }
          if ASSIGNMENT_OPS.contains(&f_str.as_str()) {
            if arg_strs.len() == 2 {
              format!("{} {} {}", arg_strs[0], f_str, arg_strs[1])
            } else {
              panic!(
                "{} arguments to assignment op, expected 2",
                arg_strs.len()
              )
            }
          } else if target == CompilerTarget::WGSL
            && (f_str == "&" || f_str == "|")
            && arg_types.iter().all(|t| *t == Type::Bool)
          {
            // naga's Metal backend turns `bool & bool` into C++'s `&`, an
            // `int`, which Metal won't narrow back to `bool` in a struct
            // constructor. `select` evaluates both sides too.
            if f_str == "&" {
              format!("select(false, {}, {})", arg_strs[1], arg_strs[0])
            } else {
              format!("select({}, true, {})", arg_strs[1], arg_strs[0])
            }
          } else if INFIX_OPS.contains(&f_str.as_str()) {
            if arg_strs.len() == 2 {
              format!("({} {} {})", arg_strs[0], f_str, arg_strs[1])
            } else if arg_strs.len() == 1 && &f_str == "-" {
              format!("(-({}))", arg_strs[0])
            } else if arg_strs.len() == 1 && &f_str == "/" {
              format!("(1. / {})", arg_strs[0])
            } else {
              panic!("{} arguments to infix op, expected 2", arg_strs.len())
            }
          } else if let Some(wrapper_type) =
            builtin_vec_constructor_type(&f_str)
          {
            let wrapped_arg_strs = arg_strs
              .into_iter()
              .zip(arg_types)
              .map(|(s, t)| {
                if let Some(wrapper) = match t {
                  Type::F32 | Type::I32 | Type::U32 => Some(match target {
                    CompilerTarget::WGSL => {
                      format!("{wrapper_type}32")
                    }
                    CompilerTarget::C => match wrapper_type {
                      "f" => "(float)",
                      "i" => "(int32_t)",
                      "u" => "(uint32_t)",
                      _ => panic!(),
                    }
                    .to_string(),
                    CompilerTarget::VM => panic!(),
                  }),
                  Type::Struct(Struct { name, .. }) => match &*name {
                    "vec2" | "vec3" | "vec4" => {
                      Some(format!("{name}{wrapper_type}"))
                    }
                    _ => None,
                  },
                  _ => None,
                } {
                  format!("{wrapper}({s})")
                } else {
                  s
                }
              })
              .collect::<Vec<_>>();
            let args_str = wrapped_arg_strs.join(", ");
            match target {
              CompilerTarget::WGSL => {
                format!("{f_str}({args_str})")
              }
              CompilerTarget::C => format!("({f_str}){{{args_str}}}"),
              CompilerTarget::VM => panic!(),
            }
          } else {
            let args_str = arg_strs.join(", ");
            if (is_struct_constructor
              || is_builtin_mat_constructor_type(&f_str))
              && target == CompilerTarget::C
            {
              format!("({f_str}){{{args_str}}}")
            } else {
              format!("{f_str}({args_str})")
            }
          }
        }
        Type::Array(_, _) => {
          let f_str = f.compile(
            ExpressionCompilationPosition::InnerExpression,
            names,
            target,
          );
          let index_str = args.remove(0).compile_value(names, target);
          format!("{f_str}[{index_str}]")
        }
        // A matrix indexed by column (emitted for enum payloads holding
        // matrices). C matrices are structs of column fields, indexed through
        // the prelude's `index_matNxM` helpers.
        t @ Type::Struct(_) if t.is_matrix() => {
          let f_str = f.compile(
            ExpressionCompilationPosition::InnerExpression,
            names,
            target,
          );
          let index_str = args.remove(0).compile_value(names, target);
          if target == CompilerTarget::C {
            format!(
              "index_{}({f_str}, {index_str})",
              t.monomorphized_name(names, target)
            )
          } else {
            format!("{f_str}[{index_str}]")
          }
        }
        _ => panic!("tried to compile application of non-fn, non-array"),
      }),
      Access(accessor, subexp) => {
        let subexp_type = subexp.data.unwrap_known();
        // Accessing through a reference/pointer variable (e.g. a closure's
        // scope argument, or a `@ref` parameter used outside argument
        // position) requires an explicit dereference at the root. Only the
        // root `Name` derefs — projections above it already go through it.
        // Emitting `(*x).field` explicitly (rather than `x.field`) is
        // required by C and avoids relying on naga's pointer-access sugar
        // in WGSL.
        let deref_root = matches!(subexp.kind, ExpKind::Name(_))
          && subexp.data.ownership != Ownership::Owned;
        let compile_subexp =
          |subexp: TypedExp, names: &mut NameContext| -> String {
            let compiled = subexp.compile(InnerExpression, names, target);
            if deref_root {
              format!("(*{compiled})")
            } else {
              compiled
            }
          };
        let needs_c_index_helper = target == CompilerTarget::C
          && matches!(&accessor, Accessor::ArrayIndex(_))
          && (subexp_type.is_vector() || subexp_type.is_matrix());
        let needs_c_swizzle_constructor = target == CompilerTarget::C
          && matches!(&accessor, Accessor::Swizzle(fields) if fields.len() > 1);
        if needs_c_index_helper {
          let subexp_type_name =
            subexp.data.monomorphized_name(names, target).to_string();
          let Accessor::ArrayIndex(index) = accessor else {
            unreachable!()
          };
          let subexp_str = compile_subexp(*subexp, names);
          let index_str = index.compile_value(names, target);
          wrap(format!(
            "index_{subexp_type_name}({subexp_str}, {index_str})"
          ))
        } else if needs_c_swizzle_constructor {
          let result_type_name =
            self.data.monomorphized_name(names, target).to_string();
          let Accessor::Swizzle(fields) = accessor else {
            unreachable!()
          };
          let subexp_str = compile_subexp(*subexp, names);
          let components = fields
            .into_iter()
            .map(|index| {
              format!("{subexp_str}.{}", ["x", "y", "z", "w"][index as usize])
            })
            .collect::<Vec<_>>()
            .join(", ");
          wrap(format!("({result_type_name}){{{components}}}"))
        } else {
          let compiled_accessor = accessor.compile(&subexp.data, names, target);
          wrap(format!(
            "{}{compiled_accessor}",
            compile_subexp(*subexp, names)
          ))
        }
      }
      Let(bindings, body) => {
        let binding_lines: Vec<String> = bindings
          .into_iter()
          .map(|(name, _, variable_kind, value_exp)| {
            let typed_name = compile_typed_name(
              name,
              Ownership::Owned,
              value_exp.data.clone(),
              target,
              names,
            );
            if value_exp.kind == ExpKind::Uninitialized {
              match target {
                CompilerTarget::WGSL => {
                  format!("{} {typed_name};", variable_kind.compile(),)
                }
                CompilerTarget::C => typed_name + ";",
                CompilerTarget::VM => panic!(),
              }
            } else {
              let is_unit = value_exp.data.unwrap_known() == Type::Unit;
              let compiled_value =
                if value_exp.data.ownership != Ownership::Owned {
                  value_exp.clone().compile_with_deref(names, target)
                } else {
                  value_exp.clone().compile(InnerExpression, names, target)
                };
              if is_unit {
                format!("{compiled_value};")
              } else {
                match target {
                  CompilerTarget::WGSL => format!(
                    "{} {typed_name} = {compiled_value};",
                    variable_kind.compile(),
                  ),
                  CompilerTarget::C => {
                    format!("{typed_name} = {compiled_value};")
                  }
                  CompilerTarget::VM => panic!(),
                }
              }
            }
          })
          .collect();
        let value_line = body.compile(position, names, target);
        format!(
          "\n{{{}\n}}",
          indent(format!("\n{}{}", binding_lines.join("\n"), value_line))
        )
      }
      Match(scrutinee, arms) => match scrutinee.data.unwrap_known() {
        Type::Bool => match arms.len() {
          1 => {
            let (pattern, case) = arms.into_iter().next().unwrap();
            let compiled_case = case.compile(position, names, target);
            match pattern.kind {
              ExpKind::Wildcard => compiled_case,
              ExpKind::BooleanLiteral(true) => format!(
                "\nif ({}) {{{}\n}}",
                scrutinee.compile_value(names, target),
                indent(compiled_case),
              ),
              ExpKind::BooleanLiteral(false) => format!(
                "\nif (!{}) {{{}\n}}",
                scrutinee.compile_value(names, target),
                indent(compiled_case),
              ),
              _ => unreachable!(),
            }
          }
          2 => {
            let mut true_case = None;
            let mut false_case = None;
            let mut wildcard_case = None;
            for (pattern, case) in arms {
              if pattern.kind == ExpKind::Wildcard {
                wildcard_case = Some(case);
              } else if pattern.kind == ExpKind::BooleanLiteral(true) {
                true_case = Some(case);
              } else if pattern.kind == ExpKind::BooleanLiteral(false) {
                false_case = Some(case);
              } else {
                unreachable!()
              }
            }
            let (true_case, false_case) = if let Some(true_case) = true_case {
              (true_case, false_case.or(wildcard_case).unwrap())
            } else {
              (true_case.or(wildcard_case).unwrap(), false_case.unwrap())
            };
            let (true_case, false_case) = (
              if true_case.kind == ExpKind::Unit {
                indent("\n".to_string())
              } else {
                indent(true_case.compile(position, names, target))
              },
              if false_case.kind == ExpKind::Unit {
                indent("\n".to_string())
              } else {
                indent(false_case.compile(position, names, target))
              },
            );
            let condition = scrutinee.compile_value(names, target);
            if position == InnerExpression {
              format!("select({false_case}, {true_case}, {condition})")
            } else {
              format!(
                "\nif ({condition}) {{{true_case}\n}} \
                  else {{{false_case}\n}}",
              )
            }
          }
          _ => unreachable!(),
        },
        Type::Enum(_) => {
          let arm_count = arms.len();
          format!(
            "\nswitch({}.discriminant) {{\n  {}\n}}",
            scrutinee.clone().compile_value(names, target),
            indent(
              arms
                .into_iter()
                .enumerate()
                .map(|(i, (pattern, value))| {
                  let finisher =
                    if position == ExpressionCompilationPosition::Return {
                      ""
                    } else {
                      "  break;\n"
                    };
                  match pattern.kind {
                    Wildcard => format!(
                      "default: {{{}\n{finisher}}}",
                      indent(value.compile(position, names, target))
                    ),
                    ExpKind::Name(name) => {
                      let Type::Enum(e) = scrutinee.data.unwrap_known() else {
                        panic!("invalid pattern type in enum match block")
                      };
                      let generic_arg_names = e
                        .abstract_ancestor
                        .original_ancestor()
                        .generic_arg_monomorphized_names(
                          &e.variants
                            .iter()
                            .map(|variant| variant.inner_type.unwrap_known())
                            .collect(),
                          names,
                          target,
                        );
                      let Some(discriminant) =
                        e.variants.iter().enumerate().find_map(
                          |(i, variant)| {
                            (names.get_monomorphized_name(
                              variant.name.clone(),
                              generic_arg_names.clone(),
                            ) == name)
                              .then(|| i)
                          },
                        )
                      else {
                        panic!(
                          "invalid enum unit-variant name in match pattern \
                          \"{name}\""
                        )
                      };
                      format!(
                        "{}: {{{}\n{finisher}}}",
                        if i == arm_count - 1 {
                          "default".to_string()
                        } else {
                          format!("case {discriminant}u")
                        },
                        indent(value.compile(position, names, target))
                      )
                    }
                    ExpKind::Application(mut f, mut args) => {
                      // A payload holding no data was erased from the
                      // pattern (`remove_unitlike_values`), leaving nothing
                      // to bind.
                      let inner_value_name =
                        Self::try_deconstruct_enum_pattern_mut(
                          &mut f, &mut args,
                        )
                        .map(|(_, _, name)| name);
                      let TypeState::Known(Type::Function(f)) = &f.data.kind
                      else {
                        panic!("invalid pattern type in enum match block")
                      };
                      let f_abstract_ancestor =
                        f.abstract_ancestor.clone().unwrap();
                      let FunctionImplementationKind::EnumConstructor(
                        variant_name,
                      ) = &f_abstract_ancestor.read().unwrap().implementation
                      else {
                        panic!("invalid pattern type in enum match block")
                      };
                      let Type::Enum(e) = scrutinee.data.unwrap_known() else {
                        panic!("invalid pattern type in enum match block")
                      };
                      let Some((discriminant, variant)) = e
                        .variants
                        .iter()
                        .enumerate()
                        .find(|(_, variant)| variant.name == *variant_name)
                      else {
                        panic!("invalid pattern type in enum match block")
                      };
                      let case_label = if i == arm_count - 1 {
                        "default".to_string()
                      } else {
                        format!("case {discriminant}u")
                      };
                      let inner_type = variant.inner_type.unwrap_known();
                      let binding_line = match inner_value_name {
                        None => String::new(),
                        Some(inner_value_name) => {
                          let compiled_inner_name =
                            compile_word(inner_value_name);
                          match target {
                            CompilerTarget::C => {
                              let type_name =
                                inner_type.monomorphized_name(names, target);
                              let compiled_scrutinee =
                                scrutinee.clone().compile_value(names, target);
                              format!(
                                "{type_name} {compiled_inner_name};\n  \
                             memcpy(&{compiled_inner_name}, \
                             &({compiled_scrutinee}).data[0], \
                             sizeof({compiled_inner_name}));"
                              )
                            }
                            CompilerTarget::WGSL => {
                              let bitcasted_value = inner_type
                                .bitcasted_from_enum_data(
                                  scrutinee
                                    .clone()
                                    .compile(InnerExpression, names, target)
                                    .into(),
                                  &e,
                                  names,
                                  target,
                                );
                              // A `var`, so the payload is addressable when
                              // it's passed to a `@ref` parameter.
                              format!(
                            "var {compiled_inner_name} = {};",
                            bitcasted_value.compile(
                              ExpressionCompilationPosition::InnerExpression,
                              names,
                              target,
                            )
                          )
                            }
                            CompilerTarget::VM => panic!(),
                          }
                        }
                      };
                      format!(
                        "{case_label}: {{\n  {binding_line}{}\n{finisher}}}",
                        indent(value.compile(position, names, target))
                      )
                    }
                    _ => panic!("invalid pattern type in enum match block"),
                  }
                })
                .collect::<Vec<String>>()
                .join("\n")
            )
          )
        }
        Type::I32 | Type::U32 => {
          format!(
            "\nswitch ({}) {{\n  {}\n}}",
            scrutinee.compile_value(names, target),
            indent(
              arms
                .into_iter()
                .map(|(pattern, value)| format!(
                  "{}: {{{}\n{}}}",
                  if pattern.kind == Wildcard {
                    "default".to_string()
                  } else {
                    "case ".to_string()
                      + &pattern.compile(InnerExpression, names, target)
                  },
                  if value.kind == ExpKind::Unit {
                    "".to_string()
                  } else {
                    indent(value.compile(position, names, target))
                  },
                  if position == ExpressionCompilationPosition::Return {
                    ""
                  } else {
                    "  break;\n"
                  }
                ))
                .collect::<Vec<String>>()
                .join("\n")
            )
          )
        }
        other_type => {
          let arm_count = arms.len();
          let compiled_scrutinee = scrutinee.compile_value(names, target);
          arms
            .into_iter()
            .enumerate()
            .map(|(i, (pattern, value))| {
              let pattern_prefix = if i == (arm_count - 1) {
                " else".to_string()
              } else {
                let compiled_pattern =
                  pattern.compile(InnerExpression, names, target);
                let condition = match &other_type {
                  // C has no vector `==`: compare component-wise.
                  Type::Struct(s)
                    if s.abstract_ancestor.is_vec()
                      && target == CompilerTarget::C =>
                  {
                    format!(
                      "({})",
                      s.fields
                        .iter()
                        .map(|field| {
                          let field = compile_word(field.name.clone());
                          format!(
                            "({compiled_scrutinee}).{field} == \
                             ({compiled_pattern}).{field}"
                          )
                        })
                        .collect::<Vec<_>>()
                        .join(" && ")
                    )
                  }
                  Type::Struct(s) if s.abstract_ancestor.is_vec() => {
                    format!("all({compiled_scrutinee} == {compiled_pattern})")
                  }
                  _ => format!("({compiled_scrutinee} == {compiled_pattern})"),
                };
                format!(
                  "{} {condition}",
                  if i == 0 { "\nif" } else { " else if" }
                )
              };
              format!(
                "{} {{{}\n}}",
                pattern_prefix,
                indent(value.compile(position, names, target))
              )
            })
            .collect::<Vec<String>>()
            .join("")
        }
      },
      Block(expressions) => {
        let child_count = expressions.len();
        if child_count == 0 {
          String::new()
        } else {
          let child_strings: Vec<String> = expressions
            .into_iter()
            .enumerate()
            .map(|(i, child)| {
              child.compile(
                if i == child_count - 1 {
                  position
                } else {
                  ExpressionCompilationPosition::InnerLine
                },
                names,
                target,
              )
            })
            .collect();
          format!("\n{{{}\n}}", indent(child_strings.join("")))
        }
      }
      ForLoop {
        increment_variable_name,
        increment_variable_type,
        increment_variable_initial_value_expression,
        continue_condition_expression,
        update_expression,
        body_expression,
      } if update_expression
        .as_ref()
        .is_some_and(|update| !matches!(update.kind, Application(_, _))) =>
      {
        // An update that needs statements of its own can't sit in a `for`
        // header. WGSL runs it in a `continuing` block, which every
        // iteration ends with, `continue` included; C (compiled by clang)
        // keeps the header, wrapping the statements in a statement
        // expression.
        let variable = compile_word(increment_variable_name.0);
        let variable_type =
          increment_variable_type.monomorphized_name(names, target);
        let initial_value = increment_variable_initial_value_expression
          .compile_value(names, target);
        let condition =
          continue_condition_expression.compile_value(names, target);
        let update = update_expression.unwrap().compile(
          ExpressionCompilationPosition::InnerLine,
          names,
          target,
        );
        let body = body_expression.compile(
          ExpressionCompilationPosition::InnerLine,
          names,
          target,
        );
        match target {
          CompilerTarget::WGSL => format!(
            "\n{{\n  var {variable}: {variable_type} = {initial_value};\n  \
             loop {{\n    if !({condition}) {{ break; }}{}\n    \
             continuing {{{}\n    }}\n  }}\n}}",
            indent(indent(body)),
            indent(indent(indent(update)))
          ),
          CompilerTarget::C => format!(
            "\nfor ({variable_type} {variable} = {initial_value}; {condition}; \
             ({{{}\n}})) {{{}\n}}",
            indent(update),
            indent(body)
          ),
          CompilerTarget::VM => panic!(),
        }
      }
      ForLoop {
        increment_variable_name,
        increment_variable_type,
        increment_variable_initial_value_expression,
        continue_condition_expression,
        update_expression,
        body_expression,
      } => format!(
        "\nfor ({} = {}; {}; {}) {{{}\n}}",
        match target {
          CompilerTarget::WGSL => format!(
            "var {}: {}",
            compile_word(increment_variable_name.0),
            increment_variable_type.monomorphized_name(names, target)
          ),
          CompilerTarget::C => format!(
            "{} {}",
            increment_variable_type.monomorphized_name(names, target),
            compile_word(increment_variable_name.0)
          ),
          CompilerTarget::VM => panic!(),
        },
        increment_variable_initial_value_expression
          .compile_value(names, target),
        continue_condition_expression.compile_value(names, target),
        if let Some(update_expression) = update_expression {
          update_expression.compile(
            ExpressionCompilationPosition::InnerExpression,
            names,
            target,
          )
        } else {
          String::new()
        },
        indent(body_expression.compile(
          ExpressionCompilationPosition::InnerLine,
          names,
          target
        ))
      ),
      WhileLoop {
        condition_expression,
        body_expression,
      } => format!(
        "\nwhile ({}) {{{}\n}}",
        condition_expression.compile_value(names, target),
        indent(body_expression.compile(
          ExpressionCompilationPosition::InnerLine,
          names,
          target
        ))
      ),
      Break => "\nbreak;".to_string(),
      Continue => "\ncontinue;".to_string(),
      // WGSL's `discard` doesn't end the function (the invocation carries on
      // as a helper, its writes and outputs dropped), so a function
      // returning a value needs a `return` after one in tail position, or
      // its end is reachable without a value. The value is never used.
      Discard => match position {
        Return => format!(
          "\ndiscard;\nreturn {}();",
          self.data.monomorphized_name(names, target)
        ),
        InnerLine | InnerExpression => "\ndiscard;".to_string(),
      },
      ExpKind::Return(exp) => {
        if exp.data.kind == TypeState::Known(Type::Unit) {
          // A unit-valued return has no value to emit: run the returned
          // expression for its side effects (a bare `()` compiles to
          // nothing), then return without a value.
          format!(
            "{}\nreturn;",
            exp.compile(
              ExpressionCompilationPosition::InnerLine,
              names,
              target
            )
          )
        } else {
          format!("\nreturn {};", exp.compile_value(names, target))
        }
      }
      ArrayLiteral(children) => wrap(match target {
        CompilerTarget::C => {
          format!(
            "{{{}}}",
            children
              .into_iter()
              .map(|child| child.compile_value(names, target))
              .collect::<Vec<String>>()
              .join(", ")
          )
        }
        _ => format!(
          "{}({})",
          self.data.monomorphized_name(names, target),
          children
            .into_iter()
            .map(|child| child.compile_value(names, target))
            .collect::<Vec<String>>()
            .join(", ")
        ),
      }),
    }
  }

  /// An error for each expression whose type inference couldn't settle:
  /// `AmbiguousOverload` for a name still choosing between several function
  /// overloads, `CouldntInferTypes` otherwise (unless there's an ambiguous
  /// overload, which explains them).
  pub(crate) fn find_untyped(&mut self) -> Vec<CompileError> {
    let mut untyped = vec![];
    // Overload sets and literals left choosing because a sibling in their
    // application is unknown from an error (`+` beside an unbound name, a
    // literal passed to an unbound function), by address.
    let mut explained: HashSet<*const TypedExp> = HashSet::new();
    self
      .walk_mut::<()>(&mut |exp| {
        if let Application(f, args) = &exp.kind {
          let parts = || std::iter::once(&**f).chain(args.iter());
          if parts().any(|part| {
            !part.data.check_is_fully_known()
              && part.data.unknown_only_from_errors()
          }) {
            explained.extend(
              parts()
                .filter(|part| {
                  part
                    .data
                    .with_dereferenced(|t| matches!(t, TypeState::OneOf(_)))
                })
                .map(|part| part as *const TypedExp),
            );
          }
        }
        // An expression that only errors keep from being known is
        // explained by those errors.
        if !exp.data.is_fully_known()
          && !exp.data.unknown_only_from_errors()
          && !explained.contains(&(&*exp as *const TypedExp))
        {
          let kind = match (&exp.kind, &exp.data.kind) {
            (Name(name), TypeState::OneOf(candidates))
              if candidates.len() > 1
                && candidates
                  .iter()
                  .all(|candidate| matches!(candidate, Type::Function(_))) =>
            {
              CompileErrorKind::AmbiguousOverload(
                display_name(name).to_string(),
              )
            }
            _ => CompileErrorKind::CouldntInferTypes,
          };
          untyped.push(CompileError::new(kind, exp.source_trace.clone()));
        }
        Ok(true)
      })
      .unwrap();
    // An ambiguous overload leaves the expressions around it unresolved
    // too; reporting those as well would bury the actual cause.
    if untyped
      .iter()
      .any(|e| matches!(e.kind, CompileErrorKind::AmbiguousOverload(_)))
    {
      untyped.retain(|e| e.kind != CompileErrorKind::CouldntInferTypes);
    }
    untyped
  }
  pub(crate) fn validate_match_blocks(&mut self, errors: &mut ErrorLog) {
    self
      .walk_mut(&mut |exp| {
        match &mut exp.kind {
          Match(scrutinee, arms) => {
            if let TypeState::Known(t) = &scrutinee.data.kind {
              let is_type_valid = match t {
                Type::F32
                | Type::I32
                | Type::U32
                | Type::Bool
                | Type::Enum(_) => true,
                Type::Struct(s) => s.abstract_ancestor.is_vec(),
                _ => false,
              };
              if !is_type_valid {
                errors.log(CompileError {
                  kind: CompileErrorKind::CantMatchOnType(
                    TypeDescription::from(t.clone()).to_string(),
                  ),
                  source_trace: scrutinee.source_trace.clone(),
                });
                return Ok(true);
              };
              let mut first_wildcard: Option<SourceTrace> = None;
              let mut all_pattern_values: Vec<&ExpKind<ExpTypeInfo>> = vec![];
              for (pattern, _) in arms.iter_mut() {
                if let Some(first_wildcard) = &first_wildcard {
                  errors.log(CompileError {
                    kind: CompileErrorKind::PatternAfterWildcard,
                    source_trace: first_wildcard
                      .clone()
                      .insert_as_secondary(pattern.source_trace.clone()),
                  })
                }
                if all_pattern_values.contains(&&pattern.kind) {
                  errors.log(CompileError {
                    kind: CompileErrorKind::DuplicatePattern,
                    source_trace: pattern.source_trace.clone(),
                  })
                } else {
                  if !match &mut pattern.kind {
                    Wildcard => {
                      if first_wildcard.is_none() {
                        first_wildcard = Some(pattern.source_trace.clone())
                      }
                      true
                    }
                    NumberLiteral(_) | BooleanLiteral(_) | Name(_) => true,
                    Application(f, args) => {
                      Self::try_deconstruct_enum_pattern_mut(f, args).is_some()
                        || pattern.is_literal_struct_constructor()
                    }
                    _ => false,
                  } {
                    errors.log(CompileError {
                      kind: CompileErrorKind::InvalidMatchPattern,
                      source_trace: pattern.source_trace.clone(),
                    })
                  }
                  all_pattern_values.push(&pattern.kind);
                }
              }
              if first_wildcard.is_none() {
                let valid = match t {
                  Type::Bool => {
                    all_pattern_values.len() == 2
                      && all_pattern_values
                        .iter()
                        .find(|value| {
                          if let ExpKind::BooleanLiteral(true) = value {
                            true
                          } else {
                            false
                          }
                        })
                        .is_some()
                      && all_pattern_values
                        .iter()
                        .find(|value| {
                          if let ExpKind::BooleanLiteral(false) = value {
                            true
                          } else {
                            false
                          }
                        })
                        .is_some()
                  }
                  Type::Enum(e) => {
                    all_pattern_values.len() == e.variants.len()
                      && e
                        .variants
                        .iter()
                        .enumerate()
                        .find(|(i, variant)| {
                          all_pattern_values
                            .iter()
                            .find(|pattern_value| {
                              if e.is_unit_variant(*i) {
                                if let ExpKind::Name(name) = pattern_value {
                                  *name == variant.name
                                } else {
                                  false
                                }
                              } else {
                                // A packed variant's pattern calls its
                                // packed constructor, so match on what the
                                // callee constructs, not its name.
                                if let ExpKind::Application(f, _) =
                                  pattern_value
                                  && let TypeState::Known(Type::Function(f)) =
                                    &f.data.kind
                                  && let Some(ancestor) = &f.abstract_ancestor
                                  && let FunctionImplementationKind::EnumConstructor(
                                    constructed,
                                  ) = &ancestor.read().unwrap().implementation
                                {
                                  *constructed == variant.name
                                } else {
                                  false
                                }
                              }
                            })
                            .is_none()
                        })
                        .is_none()
                  }
                  _ => false,
                };
                if !valid {
                  errors.log(CompileError {
                    kind: CompileErrorKind::NonexhaustiveMatch,
                    source_trace: scrutinee.source_trace.clone(),
                  });
                }
              }
            }
          }
          _ => {}
        }
        Ok::<_, Never>(true)
      })
      .unwrap();
  }
  fn try_deconstruct_untyped_enum_pattern<'a>(
    f: &'a mut Box<TypedExp>,
    args: &'a mut Vec<TypedExp>,
  ) -> Option<&'a mut TypedExp> {
    if let ExpKind::Name(_) = &f.kind
      && args.len() == 1
      && let arg = &mut args[0]
      && let ExpKind::Name(_) = &arg.kind
    {
      return Some(arg);
    }
    None
  }
  fn try_deconstruct_enum_pattern_mut<'a>(
    f: &'a mut Box<TypedExp>,
    args: &'a mut Vec<TypedExp>,
  ) -> Option<(&'a mut Box<FunctionSignature>, &'a mut TypedExp, Arc<str>)> {
    if let TypeState::Known(Type::Function(f)) = &mut *f.data
      && let Some(abstract_f) = &f.abstract_ancestor
      && matches!(
        &abstract_f.read().unwrap().implementation,
        FunctionImplementationKind::EnumConstructor(_)
      )
      && args.len() == 1
      && let arg = &mut args[0]
      && let ExpKind::Name(inner_value_name) = &arg.kind
    {
      let inner_value_name = inner_value_name.clone();
      return Some((f, arg, inner_value_name));
    }
    None
  }
  pub(crate) fn try_deconstruct_enum_pattern<'a>(
    f: &'a Box<TypedExp>,
    args: &'a Vec<TypedExp>,
  ) -> Option<(&'a Box<FunctionSignature>, &'a TypedExp, Arc<str>)> {
    if let TypeState::Known(Type::Function(f)) = &*f.data
      && let Some(abstract_f) = &f.abstract_ancestor
      && let FunctionImplementationKind::EnumConstructor(_) =
        &abstract_f.read().unwrap().implementation
      && args.len() == 1
      && let arg = &args[0]
      && let ExpKind::Name(inner_value_name) = &arg.kind
    {
      let inner_value_name = inner_value_name.clone();
      return Some((f, arg, inner_value_name));
    }
    None
  }
  /// Whether evaluating this always leaves through `return`, `break`,
  /// `continue` or `discard`, so it never produces a value: it is one of
  /// those, or a `let`/block ending in one, or a `match` whose every arm
  /// does.
  /// For a function expression (a `defn`'s or a lambda's), rebinds each
  /// owned `@var` parameter as a `var` of the same name at the top of its
  /// body, so the body can assign it; callers see no difference.
  pub(crate) fn wrap_mutable_params(&mut self) {
    let ExpKind::Function(arg_names, body) = &mut self.kind else {
      return;
    };
    let Type::Function(f) = self.data.unwrap_known() else {
      return;
    };
    let mutable_args: Vec<_> = f
      .args
      .iter()
      .zip(arg_names.iter())
      .filter(|((var, _), _)| {
        var.kind == VariableKind::Var
          && var.var_type.ownership == Ownership::Owned
      })
      .map(|((var, _), (arg_name, _))| (arg_name.clone(), var.var_type.clone()))
      .collect();
    if mutable_args.is_empty() {
      return;
    }
    take(body, |body| {
      let b = ExpBuilder::at(&body.source_trace);
      let data = body.data.clone();
      let bindings = mutable_args
        .into_iter()
        .map(|(arg_name, arg_type)| {
          (
            arg_name.clone(),
            SourceTrace::empty(),
            VariableKind::Var,
            b.with_data(ExpKind::Name(arg_name), arg_type),
          )
        })
        .collect();
      b.with_data(ExpKind::Let(bindings, body), data).into()
    });
  }
  fn always_diverges(&self) -> bool {
    match &self.kind {
      Break | Continue | Discard | Return(_) => true,
      Let(_, body) => body.always_diverges(),
      Block(children) => children.last().is_some_and(Self::always_diverges),
      Match(_, arms) => {
        !arms.is_empty() && arms.iter().all(|(_, arm)| arm.always_diverges())
      }
      _ => false,
    }
  }
  /// When this is a not-yet-typed name of overloaded functions applied to
  /// `args`, gives it only the candidates `concrete_signatures_accepting`
  /// finds, sparing the concretization of overloads the arguments rule out.
  /// They stay a `OneOf` even when there's one, exactly as if every
  /// candidate had been given and `constrain_fn_by_argument_types` hadn't
  /// filtered them yet: it narrows them to the same set right after.
  fn give_overloads_accepting(
    &mut self,
    args: &mut [Self],
    ctx: &MutableProgramLocalContext,
  ) -> bool {
    let Name(name) = &self.kind else {
      return false;
    };
    if self.data.already_constrained_against_signatures
      || !ctx.program.names_functions(name)
      || !self.data.is_unknown()
    {
      return false;
    }
    let arg_types: Vec<&mut TypeState> =
      args.iter_mut().map(|arg| &mut arg.data.kind).collect();
    let Some(candidates) = ctx.program.concrete_signatures_accepting(
      name,
      &arg_types,
      &self.source_trace,
    ) else {
      return false;
    };
    self.data.already_constrained_against_signatures = true;
    self.data.with_dereferenced_mut(|typestate| {
      *typestate = TypeState::OneOf(candidates)
    });
    true
  }
  fn propagate_types_inner(
    &mut self,
    ctx: &mut MutableProgramLocalContext,
    errors: &mut ErrorLog,
  ) -> bool {
    if self.data.subtree_fully_typed {
      return false;
    }
    let changed = match &mut self.kind {
      Uninitialized => {
        self.data.subtree_fully_typed = true;
        false
      }
      Wildcard => {
        self.data.subtree_fully_typed = true;
        if !ctx.inside_pattern {
          errors.log(CompileError::new(
            WildcardOutsidePattern,
            self.source_trace.clone(),
          ))
        }
        false
      }
      Unit => {
        self.data.subtree_fully_typed = true;
        self
          .data
          .constrain(&Type::Unit.known(), &self.source_trace, errors)
      }
      Name(name) => {
        self.data.subtree_fully_typed = true;
        if !ctx.is_bound(name) {
          errors.log(CompileError::new(
            UnboundName(display_name(name).to_string()),
            self.source_trace.clone(),
          ));
          if self.data.is_unknown() {
            self.data.with_dereferenced_mut(|typestate| {
              *typestate = TypeState::UnknownFromError
            });
          }
        }
        self.data.is_globally_bound = ctx.is_globally_bound(name);
        if let Some(ownership) = ctx.get_variable_ownership(name) {
          self.data.ownership = ownership;
        }
        ctx.constrain_name_type(
          name,
          &self.source_trace,
          &mut self.data,
          errors,
        )
      }
      NumberLiteral(num) => {
        self.data.subtree_fully_typed = true;
        let changed = self.data.constrain(
          &match num {
            Number::Int(_) => {
              TypeState::OneOf(vec![Type::I32, Type::U32, Type::F32])
            }
            Number::Float(_) => Type::F32.known(),
          },
          &self.source_trace,
          errors,
        );
        changed
      }
      BooleanLiteral(_) => {
        self.data.subtree_fully_typed = true;
        let changed =
          self
            .data
            .constrain(&Type::Bool.known(), &self.source_trace, errors);
        changed
      }
      StringLiteral(_) => {
        self.data.subtree_fully_typed = true;
        let changed = self.data.constrain(
          &Type::String.known(),
          &self.source_trace,
          errors,
        );
        changed
      }
      Function(arg_names, body) => {
        ctx.push_enclosing_function_type(self.data.clone().kind);
        let changed = if let TypeState::Known(f_type) = &mut self.data.kind {
          match f_type {
            Type::Function(signature) => {
              let (name, arg_count, arg_type_states, return_type_state): (
                Option<Arc<str>>,
                usize,
                &Vec<ExpTypeInfo>,
                &mut ExpTypeInfo,
              ) = (
                signature.name(),
                signature.args.len(),
                &signature
                  .args
                  .iter()
                  .map(|(var, _)| var.var_type.clone())
                  .collect(),
                &mut signature.return_type,
              );
              let return_type_changed = body.data.mutually_constrain(
                return_type_state,
                &self.source_trace,
                errors,
              );
              if arg_count == arg_names.len() {
                for ((name, name_source_trace), t) in
                  arg_names.iter().zip(arg_type_states)
                {
                  ctx.bind(
                    name,
                    Variable::immutable(t.clone()),
                    name_source_trace.clone(),
                  )
                }
                let body_types_changed =
                  body.propagate_types_inner(ctx, errors);
                let mut argument_types = arg_names
                  .iter()
                  .map(|(name, _)| ctx.unbind(&name).unwrap().var_type.kind)
                  .collect::<Vec<_>>();
                let fn_type_changed = self.data.constrain_fn_by_argument_types(
                  argument_types.iter_mut().collect(),
                  &self.source_trace,
                  errors,
                );
                self.data.subtree_fully_typed = body.data.subtree_fully_typed;
                return_type_changed || body_types_changed || fn_type_changed
              } else {
                errors.log(CompileError::new(
                  WrongArity(name.map(|n| n.to_string())),
                  self.source_trace.clone(),
                ));
                false
              }
            }
            _ => {
              errors.log(CompileError::new(
                FunctionExpressionHasNonFunctionType(f_type.clone().into()),
                self.source_trace.clone(),
              ));
              false
            }
          }
        } else {
          false
        };
        ctx.pop_enclosing_function_type();
        changed
      }
      Application(f, args) => {
        let was_f_already_known = f.data.subtree_fully_typed;
        let mut anything_changed = false;
        for arg in args.iter_mut() {
          anything_changed |= arg.propagate_types_inner(ctx, errors);
        }
        anything_changed |= f.give_overloads_accepting(args, ctx);
        anything_changed |= f.propagate_types_inner(ctx, errors);
        // A call whose result isn't known yet, given an argument that's
        // unknown from an error, may be waiting on that argument (to pick
        // an overload, or to fill a generic), so its result is unknown from
        // the error too.
        if args.iter().any(|arg| {
          arg
            .data
            .with_dereferenced(|t| matches!(t, TypeState::UnknownFromError))
        }) {
          anything_changed |= self.data.constrain(
            &TypeState::UnknownFromError,
            &self.source_trace,
            errors,
          );
        }
        // Calling an unbound function: its result, and arguments nothing
        // else gives a type, are unknown from that error.
        if f
          .data
          .with_dereferenced(|t| matches!(t, TypeState::UnknownFromError))
        {
          anything_changed |= self.data.constrain(
            &TypeState::UnknownFromError,
            &self.source_trace,
            errors,
          );
          for arg in args.iter_mut() {
            anything_changed |= arg.data.constrain(
              &TypeState::UnknownFromError,
              &arg.source_trace,
              errors,
            );
          }
        }
        if !matches!(&f.kind, Name(_)) {
          let mut options = vec![
            Type::Function(Box::new(FunctionSignature {
              bounded_generics: vec![],
              abstract_ancestor: None,
              args: args
                .iter()
                .map(|arg| (Variable::immutable(arg.data.clone()), vec![]))
                .collect(),
              return_type: self.data.clone(),
            })),
            Type::Array(None, Box::new(TypeState::Unknown.into())),
          ];
          if args.len() == 1 {
            options.extend(indexable_vec_and_mat_types(&ctx.program.typedefs));
          }
          anything_changed |= f.data.constrain(
            &TypeState::OneOf(options),
            &self.source_trace,
            errors,
          );
        }
        if let TypeState::Known(f_type) = &mut f.data.kind {
          match f_type {
            Type::Function(signature) => {
              if signature
                .abstract_ancestor
                .as_ref()
                .map(|ancestor| ancestor.read().unwrap().associative)
                .unwrap_or(false)
                || args.len() == signature.args.len()
              {
                anything_changed |= self.data.mutually_constrain(
                  &mut signature.return_type,
                  &self.source_trace,
                  errors,
                );
                // The operands of a `scalar_operands` application with more
                // arguments than parameters needn't be the parameters' type
                // (`FunctionSignature::mutually_constrain_arguments` types
                // them).
                let scalar_operands = args.len() != signature.args.len()
                  && signature.abstract_ancestor.as_ref().is_some_and(
                    |ancestor| ancestor.read().unwrap().scalar_operands,
                  );
                if !scalar_operands {
                  for (arg, (fn_arg, _)) in
                    args.iter_mut().zip(signature.args.iter().cloned())
                  {
                    anything_changed |= arg.data.constrain(
                      &fn_arg.var_type.kind,
                      &self.source_trace,
                      errors,
                    );
                  }
                }
              } else {
                errors.log(CompileError::new(
                  WrongArity(signature.name().map(|n| n.to_string())),
                  self.source_trace.clone(),
                ));
              }
            }
            Type::Array(_, inner_type) => {
              if args.len() == 1 {
                anything_changed |= self.data.mutually_constrain(
                  inner_type,
                  &self.source_trace,
                  errors,
                );
                let first_arg = &mut args[0];
                first_arg.data.constrain(
                  &TypeState::OneOf(vec![Type::I32, Type::U32]),
                  &first_arg.source_trace,
                  errors,
                );

                if f.data.ownership != self.data.ownership {
                  self.data.ownership = f.data.ownership;
                  anything_changed = true;
                }

                self.data.is_globally_bound = f.data.is_globally_bound;
              } else {
                errors.log(CompileError::new(
                  ArrayLookupInvalidArity(args.len()),
                  self.source_trace.clone(),
                ));
              }
            }
            Type::Struct(_) if f_type.is_vector() || f_type.is_matrix() => {
              if args.len() == 1 {
                let result_type = if f_type.is_vector() {
                  f_type.vector_element_type()
                } else if let (Some((_, rows)), Some(scalar)) =
                  (f_type.matrix_dimensions(), f_type.matrix_scalar_type())
                {
                  make_concrete_vec_type(rows, scalar, &ctx.program.typedefs)
                } else {
                  None
                };
                if let Some(result_type) = result_type {
                  anything_changed |= self.data.constrain(
                    &TypeState::Known(result_type),
                    &self.source_trace,
                    errors,
                  );
                }
                let first_arg = &mut args[0];
                first_arg.data.constrain(
                  &TypeState::OneOf(vec![Type::I32, Type::U32]),
                  &first_arg.source_trace,
                  errors,
                );
                if f.data.ownership != self.data.ownership {
                  self.data.ownership = f.data.ownership;
                  anything_changed = true;
                }
                self.data.is_globally_bound = f.data.is_globally_bound;
              } else {
                errors.log(CompileError::new(
                  ArrayLookupInvalidArity(args.len()),
                  self.source_trace.clone(),
                ));
              }
            }
            _ => {
              errors.log(CompileError::new(
                AppliedNonFunction,
                self.source_trace.clone(),
              ));
            }
          }
        }
        anything_changed |= f.data.constrain_fn_by_argument_types(
          args.iter_mut().map(|arg| &mut arg.data.kind).collect(),
          &self.source_trace,
          errors,
        );
        anything_changed |= f.data.constrain_fn_by_return_type(
          &self.data.kind,
          &self.source_trace,
          errors,
        );
        self.data.subtree_fully_typed = was_f_already_known
          && args.iter().fold(f.data.subtree_fully_typed, |acc, arg| {
            acc && arg.data.subtree_fully_typed
          });

        anything_changed
      }
      Access(accessor, subexp) => {
        let anything_changed = match accessor {
          Accessor::Field(field_name) => {
            let mut anything_changed =
              subexp.propagate_types_inner(ctx, errors);
            // A field of a value that's unknown from an error is too.
            if subexp
              .data
              .with_dereferenced(|t| matches!(t, TypeState::UnknownFromError))
            {
              anything_changed |= self.data.constrain(
                &TypeState::UnknownFromError,
                &self.source_trace,
                errors,
              );
            }
            if let Known(t) = &mut subexp.data.kind {
              if let Type::Struct(s) = t {
                if let Some(x) =
                  &mut s.fields.iter_mut().find(|f| f.name == *field_name)
                {
                  anything_changed |= self.data.mutually_constrain(
                    &mut x.field_type,
                    &self.source_trace,
                    errors,
                  );
                } else {
                  errors.log(CompileError::new(
                    NoSuchField {
                      struct_name: s.abstract_ancestor.name.0.to_string(),
                      field_name: field_name.to_string(),
                    },
                    self.source_trace.clone(),
                  ));
                }
              } else {
                errors.log(CompileError::new(
                  AccessorOnNonStruct,
                  self.source_trace.clone(),
                ));
              }
            }
            if subexp.data.ownership != self.data.ownership {
              self.data.ownership = subexp.data.ownership;
              anything_changed = true;
            }
            self.data.subtree_fully_typed = subexp.data.subtree_fully_typed;
            anything_changed
          }
          Accessor::Swizzle(fields) => {
            // Type the swizzled vector first: its type is what this node's
            // own type derives from, and once it's fully typed this node is
            // too, so later passes won't revisit the derivation.
            let mut anything_changed =
              subexp.propagate_types_inner(ctx, errors);
            // A swizzle of a value that's unknown from an error is too, and
            // narrowing the value to the vectors the swizzle allows would
            // lose that.
            if subexp
              .data
              .with_dereferenced(|t| matches!(t, TypeState::UnknownFromError))
            {
              anything_changed |= self.data.constrain(
                &TypeState::UnknownFromError,
                &self.source_trace,
                errors,
              );
            } else {
              anything_changed |= subexp.data.constrain(
                &swizzle_accessed_possibilities(fields).kind,
                &self.source_trace,
                errors,
              );
              anything_changed |= self.data.constrain(
                &swizzle_accessor_typestate(&subexp.data, fields).kind,
                &self.source_trace,
                errors,
              );
            }
            self.data.subtree_fully_typed = subexp.data.subtree_fully_typed;
            anything_changed
          }
          Accessor::ArrayIndex(_) => panic!(
            "encountered Accessor::ArrayIndex at unexpected compiler stage"
          ),
        };
        self.data.is_globally_bound = subexp.data.is_globally_bound;
        anything_changed
      }
      Let(bindings, body) => {
        let mut anything_changed = body.data.mutually_constrain(
          &mut self.data,
          &self.source_trace,
          errors,
        );
        for (name, name_source_trace, _, value) in bindings.iter_mut() {
          anything_changed |= value.propagate_types_inner(ctx, errors);
          let mut binding_data = value.data.clone();
          binding_data.ownership = Ownership::Owned;
          ctx.bind(
            name,
            Variable::immutable(binding_data),
            name_source_trace.clone(),
          );
        }
        anything_changed |= body.propagate_types_inner(ctx, errors);
        for (name, source_trace, _, value) in bindings.iter_mut().rev() {
          let unbound_type = ctx.unbind(name).unwrap().var_type.kind;
          anything_changed |=
            value.data.constrain(&unbound_type, &source_trace, errors);
        }
        self.data.subtree_fully_typed = bindings.iter().fold(
          body.data.subtree_fully_typed,
          |acc, (_, _, _, binding_value)| {
            acc && binding_value.data.subtree_fully_typed
          },
        );
        anything_changed
      }
      Match(scrutinee, arms) => {
        let mut anything_changed = scrutinee.propagate_types_inner(ctx, errors);
        for (pattern, value) in arms.iter_mut() {
          let mut propagate_normally = true;
          if let Application(f, args) = &mut pattern.kind {
            f.propagate_types_inner(ctx, errors);
            if let Some((f, arg, inner_value_name)) =
              Self::try_deconstruct_enum_pattern_mut(f, args)
            {
              propagate_normally = false;
              anything_changed |= f.return_type.mutually_constrain(
                &mut scrutinee.data,
                &self.source_trace,
                errors,
              );
              anything_changed |= f.return_type.mutually_constrain(
                &mut pattern.data,
                &self.source_trace,
                errors,
              );
              anything_changed |= f.args[0].0.var_type.mutually_constrain(
                &mut arg.data,
                &self.source_trace,
                errors,
              );
              ctx.bind(
                &inner_value_name,
                Variable {
                  kind: VariableKind::Let,
                  var_type: f.args[0].0.var_type.clone(),
                },
                arg.source_trace.clone(),
              );
              anything_changed |= value.propagate_types_inner(ctx, errors);
              ctx.unbind(&inner_value_name);
            }
          }
          if propagate_normally {
            ctx.inside_pattern = true;
            anything_changed |= pattern.propagate_types_inner(ctx, errors);
            ctx.inside_pattern = false;
            anything_changed |= value.propagate_types_inner(ctx, errors);
            anything_changed |= pattern.data.mutually_constrain(
              &mut scrutinee.data,
              &self.source_trace,
              errors,
            );
          }
          anything_changed |= value.data.mutually_constrain(
            &mut self.data,
            &self.source_trace,
            errors,
          );
        }
        self.data.subtree_fully_typed = arms.iter().fold(
          scrutinee.data.subtree_fully_typed,
          |acc, (pattern, case)| {
            acc
              && pattern.data.subtree_fully_typed
              && case.data.subtree_fully_typed
          },
        );
        anything_changed
      }
      Block(children) => {
        let mut anything_changed = false;
        let child_count = children.len();
        for (i, child) in children.iter_mut().enumerate() {
          // A statement's value is discarded, and one that always leaves
          // through `return`/`break`/`continue`/`discard` has no value
          // anything else could constrain: give it unit.
          if i != child_count - 1 && child.always_diverges() {
            anything_changed |= child.data.constrain(
              &TypeState::Known(Type::Unit),
              &child.source_trace,
              errors,
            );
          }
          anything_changed |= child.propagate_types_inner(ctx, errors);
        }
        if let Some(exp) = children.last_mut() {
          anything_changed |= self.data.mutually_constrain(
            &mut exp.data,
            &self.source_trace,
            errors,
          );
        } else {
          anything_changed |= self.data.constrain(
            &TypeState::Known(Type::Unit),
            &self.source_trace,
            errors,
          );
        }
        self.data.subtree_fully_typed = children
          .iter()
          .fold(true, |acc, exp| acc && exp.data.subtree_fully_typed);
        anything_changed
      }
      ForLoop {
        increment_variable_name,
        increment_variable_type,
        increment_variable_initial_value_expression,
        continue_condition_expression,
        update_expression,
        body_expression,
      } => {
        let mut anything_changed = increment_variable_initial_value_expression
          .data
          .mutually_constrain(
            increment_variable_type,
            &increment_variable_initial_value_expression.source_trace,
            errors,
          );
        anything_changed |= increment_variable_initial_value_expression
          .propagate_types_inner(ctx, errors);
        ctx.bind(
          &increment_variable_name.0,
          Variable {
            kind: VariableKind::Var,
            var_type: increment_variable_type.clone().into(),
          },
          increment_variable_name.1.clone(),
        );
        anything_changed |= continue_condition_expression.data.constrain(
          &Type::Bool.known(),
          &continue_condition_expression.source_trace,
          errors,
        );

        if let Some(update_expression) = update_expression {
          anything_changed |= update_expression.data.constrain(
            &Type::Unit.known(),
            &update_expression.source_trace,
            errors,
          );
        }
        anything_changed |=
          continue_condition_expression.propagate_types_inner(ctx, errors);

        if let Some(update_expression) = update_expression {
          anything_changed |=
            update_expression.propagate_types_inner(ctx, errors);
        }
        anything_changed |= body_expression.propagate_types_inner(ctx, errors);
        let resulting_increment_var = ctx.unbind(&increment_variable_name.0);
        increment_variable_type.mutually_constrain(
          &mut resulting_increment_var.unwrap().var_type,
          &increment_variable_name.1,
          errors,
        );
        self.data.subtree_fully_typed =
          increment_variable_initial_value_expression
            .data
            .subtree_fully_typed
            && continue_condition_expression.data.subtree_fully_typed
            && if let Some(update_expression) = update_expression {
              update_expression.data.subtree_fully_typed
            } else {
              true
            }
            && body_expression.data.subtree_fully_typed;
        anything_changed
      }
      WhileLoop {
        condition_expression,
        body_expression,
      } => {
        let mut anything_changed = condition_expression.data.constrain(
          &Type::Bool.known(),
          &condition_expression.source_trace,
          errors,
        );
        anything_changed |= body_expression.data.constrain(
          &Type::Unit.known(),
          &condition_expression.source_trace,
          errors,
        );
        anything_changed |=
          condition_expression.propagate_types_inner(ctx, errors);
        anything_changed |= body_expression.propagate_types_inner(ctx, errors);
        self.data.subtree_fully_typed =
          condition_expression.data.subtree_fully_typed
            && body_expression.data.subtree_fully_typed;
        anything_changed
      }
      Break => {
        self.data.subtree_fully_typed = true;
        false
      }
      Continue => {
        self.data.subtree_fully_typed = true;
        false
      }
      Discard => {
        self.data.subtree_fully_typed = true;
        false
      }
      Return(exp) => {
        let mut changed = if let Some(t) = ctx.enclosing_function_type() {
          match t.as_fn_type_if_known(|| {
            CompileError::new(
              CompileErrorKind::EnclosingFunctionTypeWasntFunction,
              self.source_trace.clone(),
            )
          }) {
            Ok(fn_type) => {
              let changed = exp.data.mutually_constrain(
                &mut fn_type
                  .map(|fn_type| &mut fn_type.return_type)
                  .unwrap_or(&mut TypeState::Unknown.into()),
                &self.source_trace,
                errors,
              );
              changed
            }
            Err(e) => {
              errors.log(e);
              false
            }
          }
        } else {
          errors.log(CompileError::new(
            ReturnOutsideFunction,
            self.source_trace.clone(),
          ));
          false
        };
        changed |= exp.propagate_types_inner(ctx, errors);
        self.data.subtree_fully_typed = exp.data.subtree_fully_typed;
        changed
      }
      ArrayLiteral(children) => {
        // The literal's size is its element count, whatever an annotation on
        // its binding put in its type.
        let mut anything_changed = self.data.constrain(
          &TypeState::Known(Type::Array(
            Some(ConcreteArraySize::Literal(children.len() as u32)),
            Box::new(TypeState::Unknown.into()),
          )),
          &self.source_trace,
          errors,
        );
        for child in children.iter_mut() {
          self.data.as_known_mut(|array_type| {
            if let Type::Array(_, inner_type) = array_type {
              anything_changed |= child.data.mutually_constrain(
                inner_type.as_mut(),
                &child
                  .source_trace
                  .clone()
                  .insert_as_secondary(self.source_trace.clone()),
                errors,
              );
              anything_changed |= child.propagate_types_inner(ctx, errors);
            } else {
              errors.log(CompileError::new(
                CompileErrorKind::ArrayLiteralMistyped,
                self.source_trace.clone(),
              ));
            }
          });
        }
        self.data.subtree_fully_typed =
          if let Known(Type::Array(Some(_), _)) = self.data.kind {
            true
          } else {
            false
          } && children
            .iter()
            .map(|child| child.data.subtree_fully_typed)
            .reduce(|a, b| a && b)
            .unwrap_or(true);
        anything_changed
      }
    };
    self.data.subtree_fully_typed &= self.data.check_is_fully_known();
    changed
  }
  /// Infers what it can of this expression's types. `const_generics` are
  /// the enclosing function's const generics, which its body can read as
  /// `u32` values (see `TypedExp::fill_const_generic_values`).
  pub(crate) fn propagate_types(
    &mut self,
    program: &mut Program,
    const_generics: &[Arc<str>],
    errors: &mut ErrorLog,
  ) -> bool {
    self.propagate_types_inner(
      &mut LocalContext::with_const_generics(program, const_generics),
      errors,
    )
  }
  pub(crate) fn name_or_inner_accessed_name(&self) -> Option<&Arc<str>> {
    let mut exp = self;
    loop {
      match &exp.kind {
        ExpKind::Access(_, inner_exp) => exp = inner_exp,
        ExpKind::Application(f, _) => match f.data.kind.unwrap_known() {
          Type::Array(_, _) => exp = f,
          t @ Type::Struct(_) if t.is_vector() || t.is_matrix() => exp = f,
          _ => break,
        },
        ExpKind::Let(_, body) => exp = body,
        _ => break,
      }
    }
    if let ExpKind::Name(name) = &exp.kind {
      Some(name)
    } else {
      None
    }
  }
  fn validate_assignments_inner(
    &self,
    ctx: &mut ImmutableProgramLocalContext,
  ) -> CompileResult<()> {
    self.walk(&mut |exp| {
      Ok(match &exp.kind {
        Application(f, args) => {
          if let ExpKind::Name(f_name) = &f.kind {
            if ASSIGNMENT_OPS.contains(&&**f_name) {
              let assigned_expression = &args[0];
              if let Some(var_name) =
                assigned_expression.name_or_inner_accessed_name()
              {
                if !(ctx.get_variable_kind(var_name) == VariableKind::Var
                  || assigned_expression.data.ownership
                    == Ownership::MutableReference)
                {
                  return err(
                    AssignmentTargetMustBeVariable(var_name.to_string()),
                    exp.source_trace.clone(),
                  );
                }
              } else {
                return err(InvalidAssignmentTarget, exp.source_trace.clone());
              }
            }
          }
          // An argument to a `@var @ref` parameter is written, so it must
          // be mutable too. Checked here, where a lambda still sees the
          // bindings it captures by their own names (after closure
          // extraction, a capture is a field of the closure's scope).
          if let Type::Function(signature) = f.data.unwrap_known()
            && let Some(ancestor) = &signature.abstract_ancestor
            && let ancestor = ancestor.read().unwrap()
            && let FunctionImplementationKind::Composite(_) =
              ancestor.implementation
          {
            for (arg, (_, ownership)) in args.iter().zip(&ancestor.arg_types) {
              if *ownership != Ownership::MutableReference {
                continue;
              }
              let Some(var_name) = arg.name_or_inner_accessed_name() else {
                continue;
              };
              let error = match arg.data.ownership {
                Ownership::Reference => Some(ReferenceMustBeMutable),
                Ownership::Owned
                  if ctx.get_variable_kind(var_name) != VariableKind::Var =>
                {
                  Some(ImmutableOwnedPassedAsMutableReference)
                }
                _ => None,
              };
              if let Some(error) = error {
                return err(error, arg.source_trace.clone());
              }
            }
          }
          for arg in args {
            arg.validate_assignments_inner(ctx)?;
          }
          f.validate_assignments_inner(ctx)?;
          false
        }
        Let(binding_names_and_values, body) => {
          for (name, name_source_trace, kind, value) in binding_names_and_values
          {
            value.validate_assignments_inner(ctx)?;
            ctx.bind(
              name,
              Variable::immutable(value.data.clone()).with_kind(kind.clone()),
              name_source_trace.clone(),
            )
          }
          body.validate_assignments_inner(ctx)?;
          for (name, _, _, _) in binding_names_and_values {
            ctx.unbind(name);
          }
          false
        }
        Function(arg_names, body_exp) => {
          if let TypeState::Known(Type::Function(f)) = &exp.data.kind {
            for ((name, name_source_trace), (arg, _)) in
              arg_names.iter().zip(f.args.iter())
            {
              ctx.bind(name, arg.clone(), name_source_trace.clone());
            }
            body_exp.validate_assignments_inner(ctx)?;
            for (name, _) in arg_names {
              ctx.unbind(name);
            }
            false
          } else {
            unreachable!()
          }
        }
        ForLoop {
          increment_variable_name,
          increment_variable_type,
          increment_variable_initial_value_expression,
          continue_condition_expression,
          update_expression,
          body_expression,
        } => {
          ctx.bind(
            &increment_variable_name.0,
            Variable::immutable(increment_variable_type.clone().into())
              .with_kind(VariableKind::Var),
            increment_variable_name.1.clone(),
          );
          increment_variable_initial_value_expression
            .validate_assignments_inner(ctx)?;
          continue_condition_expression.validate_assignments_inner(ctx)?;

          if let Some(update_expression) = update_expression {
            update_expression.validate_assignments_inner(ctx)?;
          }
          body_expression.validate_assignments_inner(ctx)?;
          ctx.unbind(&increment_variable_name.0);
          false
        }
        _ => true,
      })
    })
  }
  /// Checks that every assignment's target can be assigned to. The
  /// function's `const_generics` are immutable values.
  pub(crate) fn validate_assignments(
    &self,
    program: &Program,
    const_generics: &[Arc<str>],
  ) -> CompileResult<()> {
    self.validate_assignments_inner(
      &mut ImmutableProgramLocalContext::with_const_generics(
        program,
        const_generics,
      ),
    )
  }
  pub(crate) fn replace_skolems(&mut self, skolems: &HashMap<Arc<str>, Type>) {
    self
      .walk_mut::<()>(&mut |exp| {
        if let Known(t) = &mut exp.data.kind {
          t.replace_skolems(skolems);
        }
        Ok(true)
      })
      .unwrap()
  }
  /// Collapses every node's type-state (and its nested types) into owned values,
  /// following any shared `UnificationVariable`. Run on a freshly cloned
  /// monomorphization body before `replace_skolems`, so per-specialization
  /// substitutions don't leak through unification-variable Arcs shared with the
  /// generic template or sibling specializations (see
  /// `TypeState::snapshot_owned`).
  pub(crate) fn snapshot_types(&mut self) {
    self
      .walk_mut::<()>(&mut |exp| {
        exp.data.kind.snapshot_owned();
        Ok(true)
      })
      .unwrap()
  }
  pub(crate) fn replace_const_generic_skolems(
    &mut self,
    bindings: &HashMap<Arc<str>, u32>,
  ) {
    self
      .walk_mut::<()>(&mut |exp| {
        if let Known(t) = &mut exp.data.kind {
          t.replace_const_generic_skolems(bindings);
        }
        Ok(true)
      })
      .unwrap()
  }
  /// Replaces each read of a const generic in `bindings` with the value it
  /// has in this instantiation: a `u32` literal. Deshadowing renamed every
  /// local that shared a const generic's name, so a name in `bindings` is
  /// always the generic.
  pub(crate) fn fill_const_generic_values(
    &mut self,
    bindings: &HashMap<Arc<str>, u32>,
  ) {
    self
      .walk_mut::<Never>(&mut |exp| {
        if let Name(name) = &exp.kind
          && let Some(&value) = bindings.get(name)
        {
          exp.kind = NumberLiteral(Number::Int(value as i64));
        }
        Ok(true)
      })
      .unwrap()
  }
  pub(crate) fn monomorphize(
    &mut self,
    base_program: &Program,
    new_program: &mut Program,
    target: CompilerTarget,
  ) -> CompileResult<()> {
    let source_trace = self.source_trace.clone();
    self.walk_mut::<CompileError>(&mut |exp: &mut TypedExp| {
      match &mut exp.kind {
        Name(name) => {
          if let Some(original_e) = base_program
            .typedefs
            .enums
            .iter()
            .find(|e| e.has_unit_variant_named(name))
          {
            if let Type::Enum(e) = exp.data.kind.unwrap_known() {
              let variant_types = e
                .variants
                .iter()
                .map(|variant| variant.inner_type.unwrap_known())
                .collect::<Vec<Type>>();
              let generic_arg_names = original_e
                .generic_arg_monomorphized_names(
                  &variant_types,
                  &mut new_program.names.write().unwrap(),
                  target,
                );
              *name = new_program
                .names
                .write()
                .unwrap()
                .get_monomorphized_name(name.clone(), generic_arg_names);
            }
          }
          // Monomorphize generic function references (e.g. passed as
          // higher-order function arguments).
          if let TypeState::Known(Type::Function(f)) = &mut exp.data.kind
            && let Some(signature) = &f.abstract_ancestor
            && let signature = signature.read().unwrap()
            && !signature.generic_args.is_empty()
            && let FunctionImplementationKind::Composite(implementation) =
              &signature.implementation
          {
            let monomorphized = signature.generate_monomorphized(
              f.args
                .iter()
                .map(|(var, _)| var.var_type.unwrap_known())
                .collect(),
              f.return_type.unwrap_known(),
              base_program,
              new_program,
              target,
              implementation
                .read()
                .unwrap()
                .expression
                .source_trace
                .clone(),
            )?;
            *name = monomorphized.name.clone();
            drop(signature);
            f.abstract_ancestor = Some(
              new_program
                .add_abstract_function(Arc::new(RwLock::new(monomorphized))),
            );
          }
        }
        Application(f, args) => {
          if let ExpKind::Name(f_name) = &mut f.kind {
            if let Some(abstract_signature) =
              if let TypeState::Known(Type::Function(f)) = &f.data.kind {
                f.abstract_ancestor.clone()
              } else {
                None
              }
            {
              match &abstract_signature.read().unwrap().implementation {
                FunctionImplementationKind::Builtin { .. } => {
                  if vec_and_mat_compile_names().contains(&**f_name) {
                    if let Type::Struct(s) = &exp.data.kind.unwrap_known() {
                      if let Some(mut compiled_name) = compiled_vec_or_mat_name(
                        &f_name,
                        s.fields[0].field_type.unwrap_known(),
                      ) {
                        std::mem::swap(f_name, &mut compiled_name);
                      }
                    } else {
                      unreachable!("")
                    }
                  } else if &**f_name == "bitcast" {
                    let sig = abstract_signature.read().unwrap();
                    let mut generic_type_bindings = HashMap::new();
                    let mut generic_constant_bindings = HashMap::new();
                    for i in 0..sig.arg_types.len() {
                      sig.arg_types[i].0.extract_generic_bindings(
                        &args[i].data.unwrap_known(),
                        &mut generic_type_bindings,
                        &mut generic_constant_bindings,
                      );
                    }
                    sig.return_type.extract_generic_bindings(
                      &exp.data.unwrap_known(),
                      &mut generic_type_bindings,
                      &mut generic_constant_bindings,
                    );
                    for (name, generic_arg, _) in &sig.generic_args {
                      if let GenericArgument::Type(bounds) = generic_arg {
                        if let Some(generic_type) =
                          generic_type_bindings.get(name)
                        {
                          if let Some(unsatisfied) = bounds
                            .iter()
                            .find(|c| !generic_type.satisfies_constraint(c))
                          {
                            return err(
                              UnsatisfiedTypeConstraint(
                                generic_type.clone().into(),
                                unsatisfied.clone().into(),
                              ),
                              source_trace.clone(),
                            );
                          }
                        }
                      }
                    }
                    let inner_type_name =
                      exp.data.kind.unwrap_known().monomorphized_name(
                        &mut new_program.names.write().unwrap(),
                        target,
                      );
                    std::mem::swap(
                      f_name,
                      &mut format!("bitcast<{inner_type_name}>",).into(),
                    )
                  }
                }
                FunctionImplementationKind::StructConstructor => {
                  if let Some(abstract_struct) = base_program
                    .typedefs
                    .structs
                    .iter()
                    .find(|s| s.name.0 == *f_name)
                  {
                    let arg_types: Vec<Type> =
                      args.iter().map(|arg| arg.data.unwrap_known()).collect();
                    if abstract_struct.generic_args.len() > 0
                      && let Some(monomorphized_struct) = abstract_struct
                        .generate_monomorphized(arg_types.clone())
                    {
                      let monomorphized_struct_rc =
                        Arc::new(monomorphized_struct.clone());
                      std::mem::swap(
                        f_name,
                        &mut AbstractStruct::concretized_name(
                          monomorphized_struct_rc.clone(),
                          &base_program.typedefs,
                          &mut new_program.names.write().unwrap(),
                          target,
                          exp.source_trace.clone(),
                        )?,
                      );
                      let mut new_typestate =
                        Type::Struct(AbstractStruct::fill_generics_ordered(
                          monomorphized_struct_rc.clone(),
                          vec![],
                          &base_program.typedefs,
                          source_trace.clone(),
                        )?)
                        .known();
                      exp.data.with_dereferenced_mut(|typestate| {
                        std::mem::swap(typestate, &mut new_typestate)
                      });
                      new_program
                        .add_monomorphized_struct(monomorphized_struct);
                    }
                  }
                }
                FunctionImplementationKind::EnumConstructor(variant_name) => {
                  let Type::Function(f) = f.data.unwrap_known() else {
                    unreachable!()
                  };
                  let Type::Enum(enum_type) = f.return_type.unwrap_known()
                  else {
                    unreachable!()
                  };
                  if let Some(abstract_enum) =
                    base_program.typedefs.enums.iter().find(|e| {
                      e.variants
                        .iter()
                        .find(|v| v.name == *variant_name)
                        .is_some()
                    })
                  {
                    if abstract_enum.generic_args.is_empty() {
                      new_program.add_monomorphized_enum(Arc::unwrap_or_clone(
                        abstract_enum.clone().into(),
                      ));
                    } else if let Some(monomorphized_enum) =
                      abstract_enum.generate_monomorphized(enum_type.clone())
                    {
                      let generic_arg_names = monomorphized_enum
                        .generic_arg_monomorphized_names(
                          &enum_type
                            .variants
                            .iter()
                            .map(|variant| variant.inner_type.unwrap_known())
                            .collect(),
                          &mut new_program.names.write().unwrap(),
                          target,
                        );
                      std::mem::swap(
                        f_name,
                        &mut new_program
                          .names
                          .write()
                          .unwrap()
                          .get_monomorphized_name(
                            f_name.clone(),
                            generic_arg_names,
                          ),
                      );
                      let monomorphized_enum = Arc::new(monomorphized_enum);
                      let mut new_typestate =
                        Type::Enum(AbstractEnum::fill_generics_ordered(
                          monomorphized_enum.clone(),
                          vec![],
                          &base_program.typedefs,
                          source_trace.clone(),
                        )?)
                        .known();
                      exp.data.with_dereferenced_mut(|typestate| {
                        std::mem::swap(typestate, &mut new_typestate)
                      });
                      // The payload as the monomorphized enum holds it, its
                      // generics (const ones included) filled.
                      let payload = monomorphized_enum
                        .variants
                        .iter()
                        .find(|v| v.name == *variant_name)
                        .expect("a constructed variant is in its enum")
                        .inner_type
                        .clone();
                      new_program.add_abstract_function(Arc::new(RwLock::new(
                        AbstractFunctionSignature {
                          name: f_name.clone(),
                          generic_args: vec![],
                          arg_types: vec![(payload, Ownership::Owned)],
                          return_type: AbstractType::AbstractEnum(
                            monomorphized_enum.clone(),
                          ),
                          implementation:
                            FunctionImplementationKind::EnumConstructor(
                              variant_name.clone(),
                            ),
                          associative: false,
                          scalar_operands: false,
                          captured_scope: None,
                          entry_point: None,
                          specialized_from: None,
                        },
                      )));
                      new_program.add_monomorphized_enum(Arc::unwrap_or_clone(
                        monomorphized_enum,
                      ));
                    }
                  }
                }
                FunctionImplementationKind::Composite(composite) => {
                  if !abstract_signature.read().unwrap().generic_args.is_empty()
                  {
                    let monomorphized = abstract_signature
                      .read()
                      .unwrap()
                      .generate_monomorphized(
                        args
                          .iter()
                          .map(|arg| arg.data.unwrap_known())
                          .collect(),
                        exp.data.unwrap_known().clone(),
                        base_program,
                        new_program,
                        target,
                        composite
                          .read()
                          .unwrap()
                          .expression
                          .source_trace
                          .clone(),
                      )?;
                    std::mem::swap(f_name, &mut monomorphized.name.clone());
                    let monomorphized = new_program.add_abstract_function(
                      Arc::new(RwLock::new(monomorphized)),
                    );
                    std::mem::swap(
                      &mut f.data.kind,
                      &mut Type::Function(
                        AbstractFunctionSignature::concretize(
                          monomorphized.clone(),
                          &new_program.typedefs,
                          &source_trace,
                        )
                        .unwrap()
                        .into(),
                      )
                      .known(),
                    );
                  }
                }
              }
            }
          }
        }
        _ => {}
      }
      Ok(true)
    })?;
    Ok(())
  }
  /// Replaces every usage of the ref parameter `param_name` in this
  /// (function) expression with `place` — a global, or a static field path
  /// into one — marking the rewritten nodes and every accessor/lookup chain
  /// rooted at them globally bound, mirroring what inference produces for
  /// expressions rooted at an ordinary global (the mutable-ref effect
  /// derivation reads the *outer* node's flag, and a stale local flag would
  /// turn writes through the inlined global into `ModifiesLocalVar` —
  /// invisible to the sync and sharing machinery).
  fn inline_global_place_in_place_of_ref_param(
    &mut self,
    param_name: &Arc<str>,
    place: &TypedExp,
  ) {
    let (global_name, _) = place
      .static_field_path()
      .expect("an inlined reference argument is a static global place");
    let global_name = global_name.clone();
    let mut inlined_place = place.clone();
    inlined_place
      .walk_mut::<Never>(&mut |e| {
        e.data.is_globally_bound = true;
        e.data.ownership = Ownership::Owned;
        Ok(true)
      })
      .unwrap();
    self
      .walk_mut::<Never>(&mut |e| {
        let param_rooted = |exp: &TypedExp| {
          let mut root = exp;
          loop {
            match &root.kind {
              ExpKind::Access(_, inner) => root = inner,
              // An array-lookup application is rooted at its callee.
              ExpKind::Application(callee, _) => root = callee,
              ExpKind::Name(name) => {
                break name == param_name || *name == global_name;
              }
              _ => break false,
            }
          }
        };
        if let ExpKind::Name(name) = &e.kind {
          if name == param_name {
            // The parameter's own node becomes the place's outermost
            // access (keeping the parameter's type); the accesses below it
            // read the global.
            e.kind = inlined_place.kind.clone();
            e.data.is_globally_bound = true;
            e.data.ownership = Ownership::Owned;
            return Ok(false);
          }
        } else if matches!(
          e.kind,
          ExpKind::Access(_, _) | ExpKind::Application(_, _)
        ) && param_rooted(e)
        {
          e.data.is_globally_bound = true;
          if matches!(
            e.data.ownership,
            Ownership::Reference | Ownership::MutableReference
          ) {
            e.data.ownership = Ownership::Owned;
          }
        }
        Ok(true)
      })
      .unwrap();
  }
  pub(crate) fn monomorphize_reference_address_spaces(
    &mut self,
    base_program: &Program,
    new_program: &mut Program,
    variants: &mut ReferenceVariants,
    walked: &mut HashMap<usize, Arc<RwLock<TopLevelFunction>>>,
  ) -> bool {
    self.resolve_split_globals(&base_program.split_globals);
    // Only calls to composite functions with reference parameters are
    // rewritten, so a body without one has nothing to walk.
    if !self.any_subexpression(|exp| {
      if let Application(f, _) = &exp.kind
        && let TypeState::Known(Type::Function(signature)) = &f.data.kind
        && let Some(abstract_ancestor) = &signature.abstract_ancestor
      {
        let abstract_ancestor = abstract_ancestor.read().unwrap();
        matches!(
          abstract_ancestor.implementation,
          FunctionImplementationKind::Composite(_)
        ) && (!matches!(f.kind, Name(_))
          || !abstract_ancestor.reference_arg_positions().is_empty())
      } else {
        false
      }
    }) {
      return false;
    }
    let mut changed = false;
    self
      .walk_mut_with_ctx::<Never>(
        &mut |exp: &mut TypedExp, ctx: &ImmutableProgramLocalContext| {
          match &mut exp.kind {
            Application(f, args) => {
              if let TypeState::Known(Type::Function(signature)) =
                &mut f.data.kind
                && let Some(abstract_ancestor) =
                  &mut signature.abstract_ancestor
                && let FunctionImplementationKind::Composite(top_level_f) =
                  abstract_ancestor
                    .clone()
                    .read()
                    .unwrap()
                    .implementation
                    .clone()
              {
                let ExpKind::Name(f_name) = &mut f.kind else {
                  panic!()
                };
                let reference_arg_positions =
                  abstract_ancestor.read().unwrap().reference_arg_positions();
                if !reference_arg_positions.is_empty() {
                  // A ref arg that names a storage/uniform-space global, or
                  // a static field path into one, doesn't become a pointer
                  // at all: the variant inlines a direct usage of that
                  // specific place in place of the parameter, and the
                  // argument disappears from the call. WGSL has no storage
                  // pointer parameters, but a per-(function, place)
                  // variant needs none — its body reads and writes the
                  // module-scope variable itself, so these refs work in
                  // GPU code and behave identically on the CPU (effects
                  // flow from the body's direct accesses). A split
                  // global's own name counts too, even when nothing's left
                  // for it to hold: accesses through it resolve to its
                  // parts. Element refs (a runtime index) can't be inlined
                  // this way: a read-only one passes the element's value
                  // (element refs are snapshots everywhere), and a mutable
                  // one keeps the pointer path, which
                  // `validate_context_exclusivity` restricts to cpu/audio
                  // contexts.
                  let passings: Vec<(usize, RefArgPassing)> =
                    reference_arg_positions
                      .into_iter()
                      .map(|i| {
                        let inlined = args[i].static_field_path().and_then(
                          |(root, path)| {
                            let user_written = base_program
                              .top_level_vars
                              .iter()
                              .find_map(|v| {
                                if v.name == *root
                                  && let TopLevelVariableKind::Var {
                                    address_space,
                                    ..
                                  } = v.kind
                                  && matches!(
                                    address_space,
                                    VariableAddressSpace::Uniform
                                      | VariableAddressSpace::StorageRead
                                      | VariableAddressSpace::StorageReadWrite
                                  )
                                {
                                  Some(v.directly_user_written)
                                } else {
                                  None
                                }
                              })
                              .or_else(|| {
                                base_program
                                  .split_globals
                                  .contains_key(root)
                                  .then_some(false)
                              })?;
                            Some(RefArgPassing::Inlined {
                              root: root.clone(),
                              path,
                              place: args[i].clone(),
                              user_written,
                            })
                          },
                        );
                        if let Some(inlined) = inlined {
                          return (i, inlined);
                        }
                        let name =
                          args[i].name_or_inner_accessed_name().unwrap();
                        let address_space = base_program
                          .top_level_vars
                          .iter()
                          .find_map(|v| {
                            if v.name == *name
                              && let TopLevelVariableKind::Var {
                                address_space,
                                ..
                              } = v.kind
                            {
                              Some(address_space)
                            } else {
                              None
                            }
                          })
                          .or_else(|| {
                            if let Some((v, _)) = ctx.variables.get(name)
                              && let Ownership::Pointer(address_space, _) =
                                v.var_type.ownership
                            {
                              Some(address_space)
                            } else {
                              None
                            }
                          })
                          .unwrap_or(VariableAddressSpace::Function);
                        // Preserve the reference's mutability through the
                        // pointer conversion — write-back emission depends
                        // on it after the Reference/MutableReference
                        // distinction is gone.
                        let mutability = match abstract_ancestor
                          .read()
                          .unwrap()
                          .arg_types[i]
                          .1
                        {
                          Ownership::Reference => RefMutability::Immutable,
                          Ownership::Pointer(_, m) => m,
                          _ => RefMutability::Mutable,
                        };
                        if mutability == RefMutability::Immutable
                          && matches!(
                            address_space,
                            VariableAddressSpace::Uniform
                              | VariableAddressSpace::StorageRead
                              | VariableAddressSpace::StorageReadWrite
                          )
                        {
                          return (i, RefArgPassing::Copied);
                        }
                        (i, RefArgPassing::Pointer(address_space, mutability))
                      })
                      .collect();
                  // The call site's own view and arguments: pointer
                  // ownerships, and the inlined arguments dropped
                  // (descending, so earlier indices stay valid).
                  for (i, passing) in passings.iter() {
                    let ownership = match passing {
                      RefArgPassing::Inlined { .. } => continue,
                      RefArgPassing::Copied => Ownership::Owned,
                      RefArgPassing::Pointer(address_space, mutability) => {
                        Ownership::Pointer(*address_space, *mutability)
                      }
                    };
                    if let Some((arg, _)) = signature.args.get_mut(*i) {
                      arg.var_type.ownership = ownership;
                    }
                  }
                  for (i, passing) in passings.iter().rev() {
                    if matches!(passing, RefArgPassing::Inlined { .. }) {
                      if *i < signature.args.len() {
                        signature.args.remove(*i);
                      }
                      args.remove(*i);
                    }
                  }
                  // One variant per (function, how each ref arg is
                  // passed), shared by every call site passing them alike.
                  let key = (
                    Arc::as_ptr(&top_level_f) as usize,
                    passings
                      .iter()
                      .map(|(_, passing)| passing.key())
                      .collect::<Vec<_>>(),
                  );
                  if let Some(variant) = variants.get(&key) {
                    *f_name = variant.read().unwrap().name.clone();
                    *abstract_ancestor = variant.clone();
                    changed = true;
                    return Ok(true);
                  }
                  let mut new_abstract_ancestor =
                    (**abstract_ancestor).read().unwrap().clone();
                  // Deliberately `.clone()`, not `.derived_from()`: this
                  // pass is a rename-family, not a derivation — the
                  // original ref-arg function is dropped from the registry
                  // (only fns with no ref args are re-added), so its
                  // address-space variants ARE the user's function under
                  // suffixed names, exactly like overload separation's
                  // renames. Keeping `directly_user_written` keeps
                  // user-written @ref fns in the library-emission
                  // contract via their function-space variant (storage-
                  // space variants are excluded by the WGSL validity
                  // predicate's pointer-space check instead).
                  let mut new_top_level_f = top_level_f.read().unwrap().clone();
                  let mut variant_name_parts: Vec<Arc<str>> = vec![];
                  for (i, passing) in passings.iter() {
                    match passing {
                      RefArgPassing::Inlined {
                        root,
                        path,
                        place,
                        user_written,
                      } => {
                        let param_name =
                          new_top_level_f.arg_names[*i].0.clone();
                        new_top_level_f
                          .expression
                          .inline_global_place_in_place_of_ref_param(
                            &param_name,
                            place,
                          );
                        // A variant reading a compiler-generated global (a
                        // lifted closure capture) exists only for the code
                        // that generated it, so it's emitted only when
                        // something emitted calls it.
                        if !user_written {
                          new_top_level_f.directly_user_written = false;
                        }
                        variant_name_parts.push(root.clone());
                        variant_name_parts.extend(path.iter().cloned());
                      }
                      RefArgPassing::Copied => {
                        let param_name =
                          new_top_level_f.arg_names[*i].0.clone();
                        new_top_level_f.expression.mark_name_owned(&param_name);
                        let TypeState::Known(Type::Function(new_signature)) =
                          &mut new_top_level_f.expression.data.kind
                        else {
                          panic!()
                        };
                        new_abstract_ancestor.arg_types[*i].1 =
                          Ownership::Owned;
                        // A by-value copy of a place the variant only reads.
                        let param = &mut new_signature.args[*i].0;
                        param.var_type.ownership = Ownership::Owned;
                        param.kind = VariableKind::Let;
                        variant_name_parts.push("value".into());
                      }
                      RefArgPassing::Pointer(address_space, mutability) => {
                        let ownership =
                          Ownership::Pointer(*address_space, *mutability);
                        let TypeState::Known(Type::Function(new_signature)) =
                          &mut new_top_level_f.expression.data.kind
                        else {
                          panic!()
                        };
                        new_abstract_ancestor.arg_types[*i].1 = ownership;
                        new_signature.args[*i].0.var_type.ownership = ownership;
                        variant_name_parts.push(address_space.name().into());
                      }
                    }
                  }
                  // Drop the inlined parameters from every parallel arg
                  // list of the variant — the ancestor's arg_types, its
                  // own function type, expression arg names, and metadata.
                  // Descending, so earlier indices stay valid.
                  for (i, passing) in passings.iter().rev() {
                    if !matches!(passing, RefArgPassing::Inlined { .. }) {
                      continue;
                    }
                    let i = *i;
                    new_abstract_ancestor.arg_types.remove(i);
                    new_top_level_f.expression.data.as_known_mut(|t| {
                      if let Type::Function(function_signature) = t {
                        function_signature.args.remove(i);
                      }
                    });
                    let ExpKind::Function(expression_arg_names, _) =
                      &mut new_top_level_f.expression.kind
                    else {
                      panic!()
                    };
                    expression_arg_names.remove(i);
                    new_top_level_f.arg_names.remove(i);
                    new_top_level_f.arg_annotations.remove(i);
                  }
                  if passings.iter().any(|(_, passing)| {
                    matches!(passing, RefArgPassing::Copied)
                  }) {
                    new_top_level_f
                      .make_referenced_params_addressable(&new_program.names);
                  }
                  let variant_implementation =
                    Arc::new(RwLock::new(new_top_level_f));
                  new_abstract_ancestor.implementation =
                    FunctionImplementationKind::Composite(
                      variant_implementation.clone(),
                    );
                  let new_name = new_program
                    .names
                    .write()
                    .unwrap()
                    .get_monomorphized_name(f_name.clone(), variant_name_parts);
                  *f_name = new_name.clone();
                  new_abstract_ancestor.name = new_name;
                  *abstract_ancestor = new_program.add_abstract_function(
                    Arc::new(RwLock::new(new_abstract_ancestor)),
                  );
                  variants.insert(key, abstract_ancestor.clone());
                  // The variant's own calls are rewritten right away, so a
                  // chain of them (a captured closure calling its own
                  // captured closures, each through a field path of the
                  // last) takes one pass, not one per link.
                  walked.insert(
                    Arc::as_ptr(&variant_implementation) as usize,
                    variant_implementation.clone(),
                  );
                  variant_implementation
                    .write()
                    .unwrap()
                    .expression
                    .monomorphize_reference_address_spaces(
                      base_program,
                      new_program,
                      variants,
                      walked,
                    );
                  changed = true;
                }
              };
              Ok(true)
            }
            _ => Ok(true),
          }
        },
        &mut ImmutableProgramLocalContext::empty(&base_program),
      )
      .unwrap();
    changed
  }
  /// Marks every use of `name` owned, with the accessor chains rooted at
  /// it: it names a value, not a reference.
  fn mark_name_owned(&mut self, name: &str) {
    let _ = self.walk_mut::<Never>(&mut |e| {
      if matches!(e.kind, ExpKind::Name(_) | ExpKind::Access(..))
        && e
          .name_or_inner_accessed_name()
          .is_some_and(|n| &**n == name)
      {
        e.data.ownership = Ownership::Owned;
      }
      Ok(true)
    });
  }
  pub(crate) fn inline_higher_order_arguments(
    &mut self,
    new_ctx: &mut Program,
  ) -> CompileResult<bool> {
    let mut changed = false;
    self.walk_mut::<CompileError>(&mut |exp: &mut TypedExp| {
      if let Application(f, args) = &mut exp.kind {
        if let TypeState::Known(Type::Function(f_signature)) = &mut f.data.kind
        {
          if let ExpKind::Name(f_name) = &mut f.kind {
            if let Some(abstract_signature) = &mut f_signature.abstract_ancestor
              && let FunctionImplementationKind::Composite(_) =
                abstract_signature.clone().read().unwrap().implementation
              && let Some((inlinable_arg_index, inlinable_abstract_signature)) =
                abstract_signature
                  .clone()
                  .read()
                  .unwrap()
                  .arg_types
                  .iter()
                  .enumerate()
                  .find_map(|(i, (t, _))| match t {
                    AbstractType::Type(Type::Function(f))
                      if f.abstract_ancestor.is_none() =>
                    {
                      if let Type::Function(arg_f) =
                        &args[i].data.unwrap_known()
                        && let Some(arg_abstract_signature) =
                          &arg_f.abstract_ancestor
                      {
                        // Found an inlinable HOF arg — proceed.
                        Some(Some((i, arg_abstract_signature.clone())))
                      } else {
                        // This abstract HOF arg position has no ancestor at
                        // the call site yet, so stop searching. We want to
                        // inline higher-order args in left-to-right order
                        // for name consistency
                        Some(None)
                      }
                    }
                    _ => None,
                  })
                  .flatten()
            {
              let representative_struct = inlinable_abstract_signature
                .read()
                .unwrap()
                .representative_type(&mut new_ctx.names.write().unwrap());
              let FunctionImplementationKind::Composite(callee) =
                abstract_signature.read().unwrap().implementation.clone()
              else {
                unreachable!()
              };
              // One specialization per (callee, argument, inlined function),
              // shared by every call site that needs it.
              let origin = SpecializationOrigin::new(
                &callee,
                inlinable_arg_index,
                &inlinable_abstract_signature.read().unwrap(),
              );
              let existing_signature = new_ctx
                .abstract_functions_iter()
                .find(|f| {
                  f.read().unwrap().specialized_from.as_ref() == Some(&origin)
                })
                .cloned();
              let signature = match existing_signature {
                Some(signature) => signature,
                None => {
                  let mut specialization = abstract_signature
                    .read()
                    .unwrap()
                    .generate_higher_order_argument_inlined_version(
                    f_name.clone(),
                    inlinable_arg_index,
                    inlinable_abstract_signature,
                    new_ctx,
                    &exp.source_trace,
                  )?;
                  specialization.specialized_from = Some(origin);
                  new_ctx.add_abstract_function(Arc::new(RwLock::new(
                    specialization,
                  )))
                }
              };
              *f_name = signature.read().unwrap().name.clone();
              *abstract_signature = signature;
              new_ctx.add_monomorphized_struct(representative_struct);
              changed = true;
            }
          } else {
            return err(
              UninlinableHigherOrderFunction,
              exp.source_trace.clone(),
            );
          }
        }
      }
      Ok(true)
    })?;
    Ok(changed)
  }
  pub(crate) fn assignment_function(inner_type: ExpTypeInfo) -> Self {
    TypedExp {
      kind: ExpKind::Name("=".into()),
      data: Type::Function(
        FunctionSignature {
          bounded_generics: vec![],
          abstract_ancestor: Some(Arc::new(RwLock::new(assignment_function()))),
          args: vec![
            (
              Variable::immutable({
                let mut reference_type = inner_type.clone();
                reference_type.ownership = Ownership::MutableReference;
                reference_type
              }),
              vec![],
            ),
            (Variable::immutable(inner_type.clone()), vec![]),
          ],
          return_type: Type::Unit.known().into(),
        }
        .into(),
      )
      .known()
      .into(),
      source_trace: SourceTrace::empty(),
    }
    .into()
  }
  /// Gives every local in this function body a name of its own (see
  /// `DeshadowScope`). The function's `const_generics` count as bound
  /// throughout, so a local sharing one's name is renamed and the name
  /// always means the generic.
  pub(crate) fn deshadow(
    &mut self,
    globals: &GlobalNames,
    const_generics: &[Arc<str>],
    errors: &mut ErrorLog,
    names: &mut NameContext,
  ) {
    let mut locals = DeshadowScope::default();
    for name in const_generics {
      locals.bind_unrenamed(name);
    }
    self.deshadow_inner(globals, &mut locals, errors, names);
  }
  fn deshadow_inner(
    &mut self,
    globals: &GlobalNames,
    locals: &mut DeshadowScope,
    errors: &mut ErrorLog,
    names: &mut NameContext,
  ) {
    self
      .walk_mut(&mut |exp| {
        Ok::<bool, Never>(match &mut exp.kind {
          Function(arg_names, body) => {
            for (name, name_source_trace) in arg_names.iter_mut() {
              locals.bind(name, name_source_trace, globals, names, errors);
            }
            body.deshadow_inner(globals, locals, errors, names);
            for (name, _) in arg_names.iter_mut().rev() {
              locals.unbind(name);
            }
            false
          }
          Let(let_bindings, body) => {
            for (name, source_trace, _, value) in let_bindings.iter_mut() {
              value.deshadow_inner(globals, locals, errors, names);
              locals.bind(name, &source_trace, globals, names, errors);
            }
            body.deshadow_inner(globals, locals, errors, names);
            for (name, _, _, _) in let_bindings.iter_mut().rev() {
              locals.unbind(name);
            }
            false
          }
          ForLoop {
            increment_variable_name,
            increment_variable_initial_value_expression,
            continue_condition_expression,
            update_expression,
            body_expression,
            ..
          } => {
            // The initializer is evaluated outside the loop's scope: it sees
            // the enclosing bindings, not the loop variable.
            increment_variable_initial_value_expression
              .deshadow_inner(globals, locals, errors, names);
            locals.bind(
              &mut increment_variable_name.0,
              &exp.source_trace,
              globals,
              names,
              errors,
            );
            continue_condition_expression
              .deshadow_inner(globals, locals, errors, names);
            if let Some(update_expression) = update_expression {
              update_expression.deshadow_inner(globals, locals, errors, names);
            }
            body_expression.deshadow_inner(globals, locals, errors, names);
            locals.unbind(&increment_variable_name.0);
            false
          }
          Match(scrutinee, arms) => {
            scrutinee.deshadow_inner(globals, locals, errors, names);
            for (pattern, value) in arms.iter_mut() {
              if let Application(f, args) = &mut pattern.kind
                && let Some(arg) =
                  Self::try_deconstruct_untyped_enum_pattern(f, args)
              {
                {
                  let ExpKind::Name(arg_name) = &mut arg.kind else {
                    unreachable!()
                  };
                  locals.bind(
                    arg_name,
                    &arg.source_trace,
                    globals,
                    names,
                    errors,
                  );
                  arg.deshadow_inner(globals, locals, errors, names);
                }
                value.deshadow_inner(globals, locals, errors, names);
                let ExpKind::Name(arg_name) = &mut arg.kind else {
                  unreachable!()
                };
                locals.unbind(arg_name);
              } else {
                value.deshadow_inner(globals, locals, errors, names);
              }
            }
            false
          }
          Name(name) => {
            if let Some(rename) = locals.current_name(name) {
              *name = rename;
            }
            false
          }
          _ => true,
        })
      })
      .unwrap()
  }
  pub(crate) fn validate_control_flow(
    &self,
    errors: &mut ErrorLog,
    enclosing_loop_count: usize,
  ) {
    self
      .walk(&mut |exp| {
        Ok::<_, Never>(match &exp.kind {
          ExpKind::Break | ExpKind::Continue => {
            if enclosing_loop_count == 0 {
              errors.log(CompileError {
                kind: if exp.kind == ExpKind::Break {
                  CompileErrorKind::BreakOutsideLoop
                } else {
                  CompileErrorKind::ContinueOutsideLoop
                },
                source_trace: exp.source_trace.clone(),
              });
            }
            true
          }
          ExpKind::ForLoop {
            increment_variable_initial_value_expression,
            continue_condition_expression,
            update_expression,
            body_expression,
            ..
          } => {
            increment_variable_initial_value_expression
              .validate_control_flow(errors, enclosing_loop_count);
            continue_condition_expression
              .validate_control_flow(errors, enclosing_loop_count);
            if let Some(update_expression) = update_expression {
              update_expression
                .validate_control_flow(errors, enclosing_loop_count);
            }
            body_expression
              .validate_control_flow(errors, enclosing_loop_count + 1);
            false
          }
          ExpKind::WhileLoop {
            body_expression,
            condition_expression,
          } => {
            condition_expression
              .validate_control_flow(errors, enclosing_loop_count);
            body_expression
              .validate_control_flow(errors, enclosing_loop_count + 1);
            false
          }
          // `break`/`continue` can't cross a function boundary: a lambda's
          // body starts outside any loop, whatever loops enclose the lambda.
          ExpKind::Function(_, body) => {
            body.validate_control_flow(errors, 0);
            false
          }
          _ => true,
        })
      })
      .unwrap();
  }
  fn internally_referenced_names(&self) -> Vec<(Arc<str>, Type)> {
    let mut names = HashSet::new();
    let mut name_type_pairs = vec![];
    self
      .walk(&mut |exp| {
        match &exp.kind {
          Name(name) => {
            if !names.contains(name) {
              names.insert(name.clone());
              name_type_pairs.push((name.clone(), exp.data.unwrap_known()))
            }
          }
          _ => {}
        }
        Ok::<_, Never>(true)
      })
      .unwrap();
    name_type_pairs
  }
  /// The variables an application writes through its mutable-reference
  /// arguments: the writes the application itself performs, as opposed to
  /// those of its callee's body or of its arguments' own subexpressions.
  /// Empty for anything but a function application.
  pub(crate) fn argument_writes(&self) -> EffectType {
    self
      .argument_write_targets()
      .into_iter()
      .map(|(_, effect)| effect)
      .collect::<HashSet<Effect>>()
      .into()
  }

  /// The globals an application writes only part of (an element or field)
  /// through its mutable-reference arguments. Such a write modifies the rest
  /// of the global too, so the CPU copy must be current when it lands.
  pub(crate) fn partially_written_globals(&self) -> Vec<Arc<str>> {
    self
      .argument_write_targets()
      .into_iter()
      .filter_map(|(arg, effect)| match effect {
        Effect::ModifiesGlobalVar(name) if !matches!(arg.kind, Name(_)) => {
          Some(name)
        }
        _ => None,
      })
      .collect()
  }

  /// Each argument an application writes through, with the write's effect.
  fn argument_write_targets(&self) -> Vec<(&Self, Effect)> {
    let Application(f, args) = &self.kind else {
      return vec![];
    };
    // A mutable `@ref` parameter writes through its argument — also after
    // reference-address-space monomorphization has turned it into a pointer
    // (a storage-global element passed by reference on the CPU / audio
    // thread takes that path).
    let Some(mutable_params) = f.data.kind.with_known(|t| match t {
      Type::Function(function_signature) => Some(
        function_signature
          .args
          .iter()
          .map(|(arg_var, _)| {
            matches!(
              arg_var.var_type.ownership,
              Ownership::MutableReference
                | Ownership::Pointer(_, RefMutability::Mutable)
            )
          })
          .collect::<Vec<bool>>(),
      ),
      _ => None,
    }) else {
      return vec![];
    };
    mutable_params
      .into_iter()
      .zip(args.iter())
      .filter_map(|(mutable_param, arg)| {
        if !mutable_param
          // A lent closure's write is its borrow's own (by-reference)
          // argument.
          || is_function_value_borrow(arg)
        {
          return None;
        }
        // A temporary in this position (a closure scope built for a
        // higher-order specialization's scope parameter, before
        // `extract_non_bound_mutable_references` binds it) is unobservable
        // once written: it modifies nothing named.
        let name = arg.name_or_inner_accessed_name()?.clone();
        Some((
          arg,
          if arg.data.is_globally_bound {
            Effect::ModifiesGlobalVar(name)
          } else {
            Effect::ModifiesLocalVar(name)
          },
        ))
      })
      .collect()
  }

  pub fn effects(&self) -> EffectType {
    self.effects_with(&mut EffectsMemo::default())
  }
  /// [`Self::effects`], reusing `memo`'s callee effects.
  pub(crate) fn effects_with(&self, memo: &mut EffectsMemo) -> EffectType {
    let mut e = match &self.kind {
      Name(name) => Effect::ReadsVar(name.clone()).into(),
      // A statement after one that can exit only runs in the invocations
      // that didn't, so it's conditioned on what the earlier exits depend
      // on.
      Block(exps) => {
        let mut effects = EffectType::empty();
        let mut exiting: Vec<(&SourceTrace, HashSet<UniformitySource>)> =
          vec![];
        for exp in exps {
          let mut exp_effects = exp.effects_with(memo);
          if exp_effects.depend_on_conditions() {
            for (trace, sources) in exiting.iter() {
              exp_effects.condition_on(sources, trace);
            }
          }
          if exp_effects.exits() {
            exiting.push((&exp.source_trace, exp_effects.exit_sources()));
          }
          effects.merge(exp_effects);
        }
        effects
      }
      ArrayLiteral(exps) => exps
        .into_iter()
        .map(|exp| exp.effects_with(memo))
        .reduce(|mut a, b| {
          a.merge(b);
          a
        })
        .unwrap_or_else(|| EffectType::empty())
        .into(),
      Let(items, exp) => {
        let mut effects = items.iter().fold(
          exp.effects_with(memo),
          |mut e, (_, _, _, value_exp)| {
            e.merge(value_exp.effects_with(memo));
            e
          },
        );
        let bound_names: HashSet<Arc<str>> =
          items.iter().map(|(name, _, _, _)| name.clone()).collect();
        if effects.has_uniformity_source_in(&bound_names) {
          let bindings = items
            .iter()
            .map(|(name, _, _, value)| {
              (name.clone(), value.uniformity_sources(memo))
            })
            .collect::<Vec<_>>();
          effects.bind_uniformity_sources(bindings);
        }
        effects.leave_scope(&bound_names);
        effects
      }
      Application(f, args) => match f.data.kind.with_dereferenced(|t| match t {
        TypeState::Known(Type::Function(function_signature)) => {
          Some(function_signature.abstract_ancestor.clone())
        }
        TypeState::Known(Type::Array(_, _)) => None,
        TypeState::Known(t @ Type::Struct(_))
          if t.is_vector() || t.is_matrix() =>
        {
          None
        }
        _ => unreachable!(),
      }) {
        Some(abstract_ancestor) => {
          let mut effects =
            FunctionSignature::callee_effects(&abstract_ancestor, memo);
          let writes = self.argument_writes();
          // A local's new value is computed from what the call reads.
          if writes
            .0
            .iter()
            .any(|e| matches!(e, Effect::ModifiesLocalVar(_)))
          {
            let sources = self.uniformity_sources(memo);
            for e in writes.0.iter() {
              if let Effect::ModifiesLocalVar(var) = e {
                effects.0.extend(sources.iter().map(|source| {
                  Effect::LocalWriteDependsOn(var.clone(), source.clone())
                }));
              }
            }
          }
          if let Some(builtin) =
            abstract_ancestor.as_ref().and_then(|ancestor| {
              ancestor.read().unwrap().uniform_control_builtin()
            })
          {
            effects.merge(Effect::RequiresUniformControl(Arc::new(
              UniformControlRequirement {
                builtin,
                call: self.source_trace.clone(),
              },
            )));
          }
          // The callee's requirements on its arguments are requirements on
          // what this call passes.
          if effects.has_uniformity_requirement_on_arguments() {
            effects.resolve_uniformity_sources(|source| match source {
              UniformitySource::Argument(index) => Some(
                args
                  .get(*index)
                  .map(|arg| arg.uniformity_sources(memo))
                  .unwrap_or_default(),
              ),
              _ => None,
            });
          }
          effects.merge(f.effects_with(memo));
          // `array-length` only inspects its argument's length, which the
          // GPU can never change — so an array variable passed to it
          // directly is a length-only read, not an element read.
          let is_array_length = abstract_ancestor
            .as_ref()
            .map(|ancestor| &*ancestor.read().unwrap().name == "array-length")
            .unwrap_or(false);
          let is_short_circuit = matches!(&f.kind, Name(name)
            if short_circuit_deciding_value(name).is_some());
          for (i, arg) in args.iter().enumerate() {
            if is_array_length && let ExpKind::Name(name) = &arg.kind {
              effects.merge(Effect::ReadsArrayLength(name.clone()));
              continue;
            }
            let mut arg_effects = arg.effects_with(memo);
            // `&&` and `||` evaluate their second operand only when the
            // first doesn't decide the result.
            if is_short_circuit && i == 1 && arg_effects.depend_on_conditions()
            {
              arg_effects.condition_on(
                &args[0].uniformity_sources(memo),
                &args[0].source_trace,
              );
            }
            effects.merge(arg_effects);
          }
          effects.merge(writes);
          effects
        }
        // Indexing an array, vector, or matrix.
        None => {
          let mut effects = f.effects_with(memo);
          effects.merge(args[0].effects_with(memo));
          effects
        }
      },
      Access(accessor, exp) => {
        let mut effects = exp.effects_with(memo);
        if let Accessor::ArrayIndex(index_exp) = accessor {
          effects.merge(index_exp.effects_with(memo))
        }
        effects
      }
      Match(exp, items) => {
        let mut effects = exp.effects_with(memo);
        let mut arm_effects = EffectType::empty();
        for (_, arm) in items {
          arm_effects.merge(arm.effects_with(memo));
        }
        // Which arm runs, and what a payload binding holds, depend on the
        // scrutinee.
        let payloads: HashSet<Arc<str>> = items
          .iter()
          .filter_map(|(pattern, _)| match &pattern.kind {
            Application(_, args) => Some(args),
            _ => None,
          })
          .flatten()
          .filter_map(|arg| match &arg.kind {
            Name(name) => Some(name.clone()),
            _ => None,
          })
          .collect();
        if arm_effects.depend_on_conditions()
          || arm_effects.has_uniformity_source_in(&payloads)
        {
          let sources = exp.uniformity_sources(memo);
          arm_effects.condition_on(&sources, &exp.source_trace);
          arm_effects.bind_uniformity_sources(
            payloads
              .iter()
              .map(|payload| (payload.clone(), sources.clone())),
          );
        }
        arm_effects.leave_scope(&payloads);
        effects.merge(arm_effects);
        effects
      }
      ForLoop {
        increment_variable_name,
        increment_variable_initial_value_expression,
        continue_condition_expression,
        update_expression,
        body_expression,
        ..
      } => {
        let body_effects = body_expression.effects_with(memo);
        let exit_sources = body_effects.exit_sources();
        let mut loop_effects = continue_condition_expression.effects_with(memo);
        if let Some(update_expression) = update_expression {
          loop_effects.merge(update_expression.effects_with(memo));
        }
        loop_effects.merge(body_effects);
        // Every iteration runs only for the invocations still looping: the
        // ones its condition and its exits kept.
        if loop_effects.depend_on_conditions() {
          let mut sources =
            continue_condition_expression.uniformity_sources(memo);
          sources.extend(exit_sources);
          loop_effects.condition_on(
            &sources,
            &continue_condition_expression.source_trace,
          );
        }
        let counter = HashSet::from([increment_variable_name.0.clone()]);
        if loop_effects.has_uniformity_source_in(&counter) {
          loop_effects.bind_uniformity_sources([(
            increment_variable_name.0.clone(),
            increment_variable_initial_value_expression
              .uniformity_sources(memo),
          )]);
        }
        let mut effects =
          increment_variable_initial_value_expression.effects_with(memo);
        effects.merge(loop_effects);
        effects.leave_scope(&counter);
        effects.leave_loop();
        effects
      }
      WhileLoop {
        condition_expression,
        body_expression,
      } => {
        let body_effects = body_expression.effects_with(memo);
        let exit_sources = body_effects.exit_sources();
        let mut effects = condition_expression.effects_with(memo);
        effects.merge(body_effects);
        if effects.depend_on_conditions() {
          let mut sources = condition_expression.uniformity_sources(memo);
          sources.extend(exit_sources);
          effects.condition_on(&sources, &condition_expression.source_trace);
        }
        effects.leave_loop();
        effects
      }
      Break => Effect::Break.into(),
      Return(exp) => {
        let mut inner_effects = exp.effects_with(memo);
        inner_effects.merge(Effect::Return);
        inner_effects
      }
      // A function boundary contains what's local to the call, exactly as
      // for a top-level function (`TopLevelFunction::effects`): reads and
      // writes of its own parameters, and `return`, which exits this
      // function rather than the enclosing one.
      // A parameter holds its value on entry and what's written to it.
      Function(arg_names, body) => {
        let mut effects = body.effects_with(memo);
        let params: HashSet<Arc<str>> =
          arg_names.iter().map(|(name, _)| name.clone()).collect();
        if effects.has_uniformity_source_in(&params) {
          effects.bind_uniformity_sources(params.iter().map(|param| {
            (
              param.clone(),
              HashSet::from([UniformitySource::Var(param.clone())]),
            )
          }));
        }
        effects.leave_function(&params);
        effects
      }
      Continue => Effect::Continue.into(),
      Discard => Effect::Discard.into(),
      _ => EffectType::empty(),
    };
    // A value holding a String anywhere (a String, or a struct, enum, or
    // array containing one) is CPU-only.
    if self.data.with_known(Type::involves_string) {
      e.merge(Effect::CPUExclusiveType("String".into()));
    }
    e
  }
  /// What this expression's value is computed from, for uniformity: the
  /// variables it reads, and the globals its callees read, since a callee's
  /// result may depend on any of them. A `workgroup-uniform-load`'s result
  /// is uniform, whatever it reads. A value computed by statements (a
  /// block, a `let`, a `match`, a loop) depends on everything they read,
  /// which covers what its locals hold and the conditions it's computed
  /// under.
  pub(crate) fn uniformity_sources(
    &self,
    memo: &mut EffectsMemo,
  ) -> HashSet<UniformitySource> {
    let mut sources = HashSet::new();
    self.collect_uniformity_sources(memo, &mut sources);
    sources
  }
  /// The sources of everything `effects` reads, for uniformity.
  fn add_read_sources(
    effects: &EffectType,
    sources: &mut HashSet<UniformitySource>,
  ) {
    for effect in effects.0.iter() {
      match effect {
        Effect::ReadsVar(name) => {
          sources.insert(UniformitySource::Var(name.clone()));
        }
        // Shaders read a builtin input from the variable each entry copies
        // it into.
        Effect::LookupBuiltinAttribute(attribute) => {
          sources
            .insert(UniformitySource::Var(attribute.compiled_name().into()));
        }
        _ => {}
      }
    }
  }
  fn collect_uniformity_sources(
    &self,
    memo: &mut EffectsMemo,
    sources: &mut HashSet<UniformitySource>,
  ) {
    self
      .walk(&mut |exp| {
        Ok::<bool, Never>(match &exp.kind {
          Name(name) => {
            if !matches!(exp.data.kind, TypeState::Known(Type::Function(_))) {
              sources.insert(UniformitySource::Var(name.clone()));
            }
            false
          }
          Function(..) => false,
          Application(f, args)
            if let TypeState::Known(Type::Function(signature)) =
              &f.data.kind =>
          {
            if let Some(ancestor) = &signature.abstract_ancestor {
              if &*ancestor.read().unwrap().name == "workgroup-uniform-load" {
                return Ok(false);
              }
              Self::add_read_sources(
                &FunctionSignature::callee_effects(
                  &signature.abstract_ancestor,
                  memo,
                ),
                sources,
              );
            }
            for arg in args {
              arg.collect_uniformity_sources(memo, sources);
            }
            false
          }
          Block(_)
          | Let(..)
          | Match(..)
          | ForLoop { .. }
          | WhileLoop { .. } => {
            Self::add_read_sources(&exp.effects_with(memo), sources);
            false
          }
          _ => true,
        })
      })
      .unwrap();
  }
  fn replace_internal_names(
    &mut self,
    new_names: &HashMap<Arc<str>, Arc<str>>,
  ) {
    self
      .walk_mut::<()>(&mut |exp| {
        match &mut exp.kind {
          Name(name) => {
            if let Some(replacement) = new_names.get(name) {
              std::mem::swap(name, &mut replacement.clone());
            }
          }
          _ => {}
        }
        Ok(true)
      })
      .unwrap()
  }
  /// Variables this expression writes through a mutable-reference argument
  /// of any call besides a stored-function call (`fnbox-apply`). That
  /// call takes the stored function by reference only so a stateful
  /// closure can advance in place; whether it does depends on which
  /// closures the value can hold, which `validate_copied_stateful_closures`
  /// judges once those are known.
  fn written_vars_besides_stored_function_calls(&self) -> HashSet<Arc<str>> {
    let mut written = HashSet::new();
    self
      .walk(&mut |exp| {
        if let Application(f, args) = &exp.kind
          && let TypeState::Known(Type::Function(signature)) = &f.data.kind
          && !signature
            .abstract_ancestor
            .as_ref()
            .is_some_and(|ancestor| {
              function_box_op(&ancestor.read().unwrap())
                == Some(FunctionBoxOp::Apply)
            })
        {
          for ((arg, _), arg_exp) in signature.args.iter().zip(args.iter()) {
            if matches!(
              arg.var_type.ownership,
              Ownership::MutableReference
                | Ownership::Pointer(_, RefMutability::Mutable)
            ) && let Some(name) = arg_exp.name_or_inner_accessed_name()
            {
              written.insert(name.clone());
            }
          }
        }
        Ok::<bool, Never>(true)
      })
      .unwrap();
    written
  }
  /// Whether `name` (a function-typed parameter) is only called here, or
  /// passed directly to functions that use it only during their calls, or
  /// captured by one of the function's call-scoped closures (`call_scoped`,
  /// `call_scoped_closures`) that only uses it so — never bound, stored,
  /// returned, captured by another closure, or handed to a builtin.
  pub(crate) fn uses_name_only_as_callee(
    &self,
    name: &Arc<str>,
    call_scoped: &HashSet<*const TypedExp>,
  ) -> bool {
    let names_it = |e: &TypedExp| matches!(&e.kind, Name(n) if n == name);
    let mut allowed: HashSet<*const TypedExp> = HashSet::new();
    self
      .walk(&mut |exp| {
        match &exp.kind {
          Function(..) if call_scoped.contains(&(exp as *const TypedExp)) => {}
          Function(..) => {
            return if exp.any_subexpression(names_it) {
              Err(())
            } else {
              Ok(false)
            };
          }
          Application(f, args) => {
            if names_it(f) {
              allowed.insert(&**f);
            }
            let callee = f.data.with_dereferenced(|state| match state {
              TypeState::Known(Type::Function(signature)) => {
                signature.abstract_ancestor.clone()
              }
              _ => None,
            });
            for (i, arg) in args.iter().enumerate() {
              if names_it(arg)
                && callee.as_ref().is_some_and(|callee| {
                  callee
                    .try_read()
                    .is_ok_and(|c| c.uses_argument_only_during_call(i))
                })
              {
                allowed.insert(arg);
              }
            }
          }
          Name(_) if names_it(exp) && !allowed.contains(&(exp as *const _)) => {
            return Err(());
          }
          _ => {}
        }
        Ok(true)
      })
      .is_ok()
  }
  /// The expressions in statement position here: a block's statements, a
  /// `let`'s values and body, a function's, `match` arm's, or loop's body, a
  /// `for` update, and a `return`'s value. Code after one runs only once
  /// it's done.
  fn statements(&self) -> Vec<&TypedExp> {
    let mut statements = vec![];
    self
      .walk(&mut |exp| {
        match &exp.kind {
          Block(exps) => statements.extend(exps.iter()),
          Let(bindings, body) => {
            statements.extend(bindings.iter().map(|(_, _, _, value)| value));
            statements.push(&**body);
          }
          Function(_, body) => statements.push(&**body),
          Match(_, arms) => statements.extend(arms.iter().map(|(_, arm)| arm)),
          ForLoop {
            update_expression,
            body_expression,
            ..
          } => {
            statements.extend(update_expression.as_deref());
            statements.push(&**body_expression);
          }
          WhileLoop {
            body_expression, ..
          } => statements.push(&**body_expression),
          Return(value) => statements.push(&**value),
          _ => {}
        }
        Ok::<bool, Never>(true)
      })
      .unwrap();
    statements
  }
  /// The closures here that are done with their captured variables once
  /// one statement is: each written directly as an argument of a call in
  /// statement position, to a parameter the callee uses only during the
  /// call (`AbstractFunctionSignature::uses_argument_only_during_call`), or
  /// to a GPU dispatch, which runs it in the GPU's program order. Such a
  /// closure may write its captured variables, `@var @ref` parameters
  /// included: its writes are copied back right after the statement
  /// (`extract_non_bound_mutable_references`, and
  /// `Program::add_dispatch_copy_backs` from a dispatched closure's capture
  /// globals), so the variables are usable again from then on.
  pub(crate) fn call_scoped_closures(&self) -> HashSet<*const TypedExp> {
    let mut closures = HashSet::new();
    for statement in self.statements() {
      let Application(f, args) = &statement.kind else {
        continue;
      };
      if let Name(builtin) = &f.kind {
        let dispatched = dispatched_function_count(builtin);
        for arg in args.iter().take(dispatched) {
          if matches!(arg.kind, Function(..)) {
            closures.insert(arg as *const TypedExp);
          }
        }
        if dispatched > 0 {
          continue;
        }
      }
      let Some(callee) = f.data.with_dereferenced(|state| match state {
        TypeState::Known(Type::Function(signature)) => {
          signature.abstract_ancestor.clone()
        }
        _ => None,
      }) else {
        continue;
      };
      let Ok(callee) = callee.try_read() else {
        continue;
      };
      for (i, arg) in args.iter().enumerate() {
        if matches!(arg.kind, Function(..))
          && callee.uses_argument_only_during_call(i)
        {
          closures.insert(arg as *const TypedExp);
        }
      }
    }
    closures
  }
  /// The variables a closure (a `Function` expression) captures: those it
  /// reads, and those it writes.
  fn captured_variable_uses(&self) -> (HashSet<Arc<str>>, HashSet<Arc<str>>) {
    let Function(_, body) = &self.kind else {
      return (HashSet::new(), HashSet::new());
    };
    let real_writes = body.written_vars_besides_stored_function_calls();
    let mut read_vars = HashSet::new();
    let mut written_vars = HashSet::new();
    for effect in self.effects().0.iter() {
      match effect {
        Effect::ReadsVar(var) | Effect::ReadsArrayLength(var) => {
          read_vars.insert(var.clone());
        }
        Effect::ModifiesLocalVar(var) if real_writes.contains(var) => {
          written_vars.insert(var.clone());
        }
        // a stored-function call's by-reference argument is still a read
        // of the variable
        Effect::ModifiesLocalVar(var) => {
          read_vars.insert(var.clone());
        }
        _ => {}
      }
    }
    for var in written_vars.iter() {
      read_vars.remove(var);
    }
    (read_vars, written_vars)
  }
  /// The closures here that are done with their captured variables once
  /// their statement is (`call_scoped_closures`), and those bound by a
  /// `let`.
  pub(crate) fn closure_sites(&self) -> ClosureSites {
    let mut let_bound = HashSet::new();
    self
      .walk(&mut |exp| {
        if let Let(bindings, _) = &exp.kind {
          for (_, _, _, value) in bindings.iter() {
            if matches!(value.kind, Function(..)) {
              let_bound.insert(value as *const TypedExp);
            }
          }
        }
        Ok::<bool, Never>(true)
      })
      .unwrap();
    ClosureSites {
      call_scoped: self.call_scoped_closures(),
      let_bound,
    }
  }
  /// Rejects uses of variables that would see the difference between a
  /// closure's captured copy and the variable itself. A closure holds a copy
  /// of each variable it captures, so once a closure writes its copy, the
  /// variable can't be used directly (a closure capturing it is still in
  /// use), captured by another closure, or passed by mutable reference. A
  /// call-scoped closure (`call_scoped_closures`) is done when its
  /// statement is, which copies its writes back, so its captures last only
  /// for its call: there, the call's other closures can't capture what it
  /// writes, nor can the call take it by reference. `sites` are the whole
  /// function's (`closure_sites`).
  pub(crate) fn catch_duplicate_closures_capturing_mutable_variables(
    &mut self,
    program: &Program,
    sites: &ClosureSites,
    errors: &mut ErrorLog,
  ) {
    #[derive(PartialEq, Clone, Copy, Debug)]
    enum VarUsageState {
      Uncaptured,
      Captured,
      CapturedMutably { let_bound: bool },
    }
    use VarUsageState::*;
    let mut var_usages: HashMap<Arc<str>, VarUsageState> = HashMap::new();
    self
      .walk_mut_with_ctx(
        &mut |exp, ctx| {
          let mut usages_to_delete: Vec<Arc<str>> = vec![];
          for name in var_usages.keys() {
            if ctx.variables.get(name).is_none() {
              usages_to_delete.push(name.clone());
            }
          }
          for name in usages_to_delete {
            var_usages.remove(&name);
          }
          let address = &*exp as *const TypedExp;
          let captures = match &exp.kind {
            ExpKind::Function(..) => exp.captured_variable_uses(),
            _ => (HashSet::new(), HashSet::new()),
          };
          match &mut exp.kind {
            ExpKind::Function(_, body) => {
              let (read_vars, written_vars) = captures;
              // A call-scoped closure's captures end with its call.
              let lasting = !sites.call_scoped.contains(&address);
              let let_bound = sites.let_bound.contains(&address);
              for var in written_vars {
                if var_usages.get(&var).cloned().unwrap_or(Uncaptured)
                  != Uncaptured
                {
                  errors.log(CompileError::new(
                    MutableCaptureAfterCapture(var.to_string()),
                    exp.source_trace.clone(),
                  ));
                } else if lasting {
                  var_usages.insert(var, CapturedMutably { let_bound });
                }
              }
              for var in read_vars {
                match var_usages.get(&var).cloned().unwrap_or(Uncaptured) {
                  CapturedMutably { .. } => {
                    errors.log(CompileError::new(
                      CaptureAfterMutableCapture(var.to_string()),
                      exp.source_trace.clone(),
                    ));
                  }
                  _ if lasting => {
                    var_usages.insert(var, Captured);
                  }
                  _ => {}
                }
              }
              body.catch_duplicate_closures_capturing_mutable_variables(
                program, sites, errors,
              );
              return Ok(false);
            }
            ExpKind::Application(f, args) => {
              if let Type::Function(f) = f.data.unwrap_known()
                && !f.abstract_ancestor.as_ref().is_some_and(|ancestor| {
                  function_box_op(&ancestor.read().unwrap())
                    == Some(FunctionBoxOp::Apply)
                })
              {
                for (i, (arg, _)) in f.args.iter().enumerate() {
                  if arg.var_type.ownership == Ownership::MutableReference {
                    if let Some(name) = args[i].name_or_inner_accessed_name()
                      && let Some(Captured | CapturedMutably { .. }) =
                        var_usages.get(name)
                    {
                      errors.log(CompileError::new(
                        CapturedVariablePassedAsMutableReference(
                          name.to_string(),
                        ),
                        args[i].source_trace.clone(),
                      ));
                    }
                  }
                }
                check_call_scoped_closure_arguments(
                  &f,
                  args,
                  &sites.call_scoped,
                  &|var| ctx.variables.get(var).is_some(),
                  errors,
                );
              }
            }
            ExpKind::Name(name) => {
              if let Some(CapturedMutably { let_bound }) = var_usages.get(name)
              {
                errors.log(CompileError::new(
                  if *let_bound {
                    UseOfVariableCapturedByLetClosure(name.to_string())
                  } else {
                    UseOfMutablyCapturedVariable(name.to_string())
                  },
                  exp.source_trace.clone(),
                ));
              }
            }
            _ => {}
          }
          Ok::<bool, Never>(true)
        },
        &mut ImmutableProgramLocalContext::empty(program),
      )
      .unwrap()
  }
  /// Marks every name bound to a value (a `let` item, `match` payload, or
  /// `for` variable) as owned: only parameters are ever references. A pass
  /// that binds a temporary builds its name from the bound value's data,
  /// which carries the value's ownership — a field read through a `@ref`
  /// is a reference, but the temporary holding it is a value. Emission
  /// dereferences names by their ownership, so this is settled here, once,
  /// from the bindings.
  pub(crate) fn mark_value_names_owned(&mut self) {
    let values = self.local_bindings().values;
    self
      .walk_mut(&mut |exp| {
        if let Name(name) = &exp.kind
          && values.contains(name)
        {
          exp.data.ownership = Ownership::Owned;
        }
        Ok::<bool, Never>(true)
      })
      .unwrap();
  }
  /// The names this expression's bindings introduce, by what binds them.
  /// Names are deshadowed, so each names one binding.
  pub fn local_bindings(&self) -> LocalBindings {
    let mut bindings = LocalBindings::default();
    self
      .walk(&mut |exp| {
        match &exp.kind {
          Let(items, _) => {
            for (name, _, kind, _) in items {
              bindings.values.insert(name.clone());
              if *kind == VariableKind::Let {
                bindings.immutable_lets.insert(name.clone());
              }
            }
          }
          Match(_, arms) => {
            for (pattern, _) in arms {
              if let Application(_, args) = &pattern.kind {
                for arg in args {
                  if let Name(name) = &arg.kind {
                    bindings.values.insert(name.clone());
                    bindings.match_payloads.insert(name.clone());
                  }
                }
              }
            }
          }
          ForLoop {
            increment_variable_name: (name, _),
            ..
          } => {
            bindings.values.insert(name.clone());
          }
          Function(arg_names, _) => {
            if let Some(Type::Function(signature)) =
              exp.data.kind.try_unwrap_known()
            {
              for ((name, _), (arg, _)) in
                arg_names.iter().zip(signature.args.iter())
              {
                if arg.var_type.ownership == Ownership::Owned {
                  bindings.owned_params.insert(name.clone());
                } else {
                  bindings.reference_params.insert(name.clone());
                }
              }
            }
          }
          _ => {}
        }
        Ok::<bool, Never>(true)
      })
      .unwrap();
    bindings
  }
  pub fn deexpressionify(&mut self, program: &Program, target: CompilerTarget) {
    let mut names = program.names.write().unwrap();
    let untraced = ExpBuilder::at(&SourceTrace::empty());
    // A local passed to a `@ref` parameter must be addressable, which a
    // WGSL `let` or parameter isn't. Rather than copying it at each call,
    // its binding is made addressable once: a `let` becomes a `var` (it's
    // never assigned, so only its addressability changes), and a parameter
    // is rebound as a `var` at the top of its function. `match` payloads
    // are always emitted as `var`s. (Names are deshadowed, so a name is one
    // binding.)
    let local_bindings = self.local_bindings();
    let mut promoted_to_var: HashSet<Arc<str>> = HashSet::new();
    let mut rebound_params: HashSet<Arc<str>> = HashSet::new();
    loop {
      let mut changed = false;
      let placeholder_exp_kind = ExpKind::Wildcard;
      let placeholder_exp = TypedExp {
        kind: ExpKind::Wildcard,
        data: TypeState::Unknown.into(),
        source_trace: SourceTrace::empty(),
      };
      self
        .walk_mut_with_ctx::<()>(
          &mut |exp, ctx| {
            if let Application(f, args) = &mut exp.kind {
              if let Some(param_ownerships) =
                f.data.kind.with_known(|t| match t {
                  Type::Function(f_type) => Some(
                    f_type
                      .args
                      .iter()
                      .map(|(param, _)| param.var_type.ownership)
                      .collect::<Vec<Ownership>>(),
                  ),
                  _ => None,
                })
              {
                for (i, (param_ownership, arg)) in param_ownerships
                  .into_iter()
                  .zip(args.iter_mut())
                  .enumerate()
                {
                  if matches!(
                    param_ownership,
                    Ownership::Reference | Ownership::MutableReference
                  ) && let ExpKind::Access(Accessor::Swizzle(_), _) =
                    &arg.kind
                  {
                    // The place's indices are evaluated once, for both the
                    // read and the per-component write-back.
                    let mut arg = arg.clone();
                    let index_bindings = arg.bind_place_indices(&mut names);
                    let ExpKind::Access(
                      Accessor::Swizzle(swizzle_fields),
                      arg_accessed_value,
                    ) = &arg.kind
                    else {
                      unreachable!()
                    };
                    let swizzle_vec_name =
                      names.gensym("extracted_swizzle_vec");
                    let result_name =
                      names.gensym("extracted_swizzle_ref_result");
                    let exp_builder = ExpBuilder::at(&exp.source_trace);
                    let arg_builder = ExpBuilder::at(&arg.source_trace);
                    let mut let_body_expressions = vec![exp_builder.with_data(
                      ExpKind::Name(result_name.clone()),
                      exp.data.clone(),
                    )];
                    if Ownership::MutableReference == param_ownership {
                      let Type::Struct(arg_accessed_struct) =
                        arg_accessed_value.data.unwrap_known()
                      else {
                        panic!()
                      };
                      let inner_scalar_type =
                        arg_accessed_struct.fields[0].field_type.unwrap_known();
                      let_body_expressions = swizzle_fields
                        .iter()
                        .enumerate()
                        .map(|(i, swizzle_field)| {
                          arg_builder.apply(
                            Self::assignment_function(
                              inner_scalar_type.clone().known().into(),
                            ),
                            vec![
                              arg_builder.field(
                                (**arg_accessed_value).clone(),
                                swizzle_field.name(),
                                inner_scalar_type.clone(),
                              ),
                              arg_builder.field(
                                arg_builder.with_data(
                                  ExpKind::Name(swizzle_vec_name.clone()),
                                  arg_accessed_value.data.clone(),
                                ),
                                ["x", "y", "z", "w"][i],
                                inner_scalar_type.clone(),
                              ),
                            ],
                            &Type::Unit,
                          )
                        })
                        .chain(let_body_expressions)
                        .collect();
                    }
                    exp.kind = ExpKind::Let(
                      index_bindings
                        .into_iter()
                        .chain([
                          (
                            swizzle_vec_name.clone(),
                            arg.source_trace.clone(),
                            VariableKind::Var,
                            arg.clone(),
                          ),
                          (
                            result_name.clone(),
                            exp.source_trace.clone(),
                            VariableKind::Let,
                            exp_builder.with_data(
                              ExpKind::Application(f.clone(), {
                                let mut new_args = args.clone();
                                new_args[i].kind =
                                  ExpKind::Name(swizzle_vec_name);
                                new_args
                              }),
                              exp.data.clone(),
                            ),
                          ),
                        ])
                        .collect(),
                      exp_builder
                        .with_data(
                          ExpKind::Block(let_body_expressions),
                          exp.data.clone(),
                        )
                        .into(),
                    );
                    changed = true;
                    return Ok(true);
                  }
                  if Ownership::Reference == param_ownership
                    && let ExpKind::Name(original_name) = &arg.kind
                    && let VariableKind::Let =
                      ctx.get_variable_kind(&original_name)
                    && let Some(NameDefinitionSource::LocalBinding(_)) =
                      ctx.get_name_definition_source(&original_name)
                    // Runtime-sized values are already addressable
                    // wherever they can legally reach shader code (a
                    // storage global, or a dispatched-closure capture
                    // lifted to one), and a runtime-sized local can't be
                    // represented in WGSL at all.
                    && !arg
                      .data
                      .unwrap_known()
                      .involves_runtime_sized_array()
                  {
                    if local_bindings.immutable_lets.contains(original_name) {
                      promoted_to_var.insert(original_name.clone());
                    } else if local_bindings
                      .owned_params
                      .contains(original_name)
                    {
                      rebound_params.insert(original_name.clone());
                    } else if !local_bindings
                      .match_payloads
                      .contains(original_name)
                      && !local_bindings
                        .reference_params
                        .contains(original_name)
                    {
                      panic!(
                        "`{original_name}` is passed by reference, but its \
                         binding is neither a `let`, a parameter, nor a \
                         `match` payload, so it can't be made addressable"
                      )
                    }
                  }
                }
                if let Name(name) = &f.kind {
                  if target == CompilerTarget::C {
                    let mut inserted_bindings = vec![];
                    if &**name == "print" {
                      // if argument to print isn't a name, extract it to a let
                      // binding (necessary because the compiler will reference
                      // individual fields from the value during formatting if
                      // it's a struct/enum)
                      if !matches!(args[0].kind, ExpKind::Name(_)) {
                        take(&mut args[0], |arg| {
                          let name = names.gensym("print_arg");
                          let new_arg = ExpBuilder::at(&arg.source_trace)
                            .with_data(
                              ExpKind::Name(name.clone()),
                              arg.data.clone(),
                            );
                          inserted_bindings.push((
                            name,
                            arg.source_trace.clone(),
                            VariableKind::Let,
                            arg,
                          ));
                          new_arg
                        });
                      }
                    }
                    if !inserted_bindings.is_empty() {
                      take(exp, |exp| let_around(inserted_bindings, exp));
                    }
                  }
                } else {
                  // All applications should ultimately have a simple name
                  // expression in the place of the function, rather than any
                  // kind of compound expression. The following ensures this.
                  let f_name = names.gensym("f_binding");
                  let mut name_exp = ExpBuilder::at(&f.source_trace)
                    .with_data(ExpKind::Name(f_name.clone()), f.data.clone());
                  std::mem::swap(f.as_mut(), &mut name_exp);
                  let mut temp = placeholder_exp.clone();
                  std::mem::swap(exp, &mut temp);
                  temp = let_around(
                    vec![(
                      f_name,
                      temp.source_trace.clone(),
                      VariableKind::Let,
                      name_exp,
                    )],
                    temp,
                  );
                  std::mem::swap(exp, &mut temp);
                  changed = true;
                }
              }
            }
            if let Match(scrutinee, arms) = &mut exp.kind {
              match &scrutinee.kind {
                Name(_) | NumberLiteral(_) | BooleanLiteral(_) => {}
                // A place holding function values stays the scrutinee, so
                // match arms can mutate the closures stored in it
                // (`defunctionalize_boxed_functions` binds it to a
                // temporary once it has aliased the payload bindings).
                _ if is_pure_place(scrutinee)
                  && scrutinee
                    .data
                    .kind
                    .try_unwrap_known()
                    .is_some_and(|t| holds_boxed_function(&t)) => {}
                _ => {
                  let scrutinee_gensym = names.gensym("scrutinee");
                  let mut scrutinee_name_exp =
                    ExpBuilder::at(&scrutinee.source_trace).with_data(
                      ExpKind::Name(scrutinee_gensym.clone()),
                      scrutinee.data.clone(),
                    );
                  std::mem::swap(&mut scrutinee_name_exp, scrutinee);
                  let mut temp = placeholder_exp.clone();
                  std::mem::swap(exp, &mut temp);
                  temp = let_around(
                    vec![(
                      scrutinee_gensym,
                      temp.source_trace.clone(),
                      VariableKind::Let,
                      scrutinee_name_exp,
                    )],
                    temp,
                  );
                  std::mem::swap(exp, &mut temp);
                  changed = true;
                  return Ok(true);
                }
              }
              if !exp.data.already_match_breaks_extracted
                && scrutinee.data.unwrap_known() != Type::Bool
                && arms
                  .iter()
                  .any(|(_, body)| body.effects().contains(&Effect::Break))
              {
                exp.data.already_match_breaks_extracted = true;
                let broke_gensym = names.gensym("broke");
                for (_, arm_body) in arms.iter_mut() {
                  arm_body
                    .walk_mut(&mut |arm_exp| match &mut arm_exp.kind {
                      ForLoop { .. } | WhileLoop { .. } => Ok(false),
                      Match { .. } => {
                        arm_exp.data.already_match_breaks_extracted = true;
                        Ok(true)
                      }
                      Break => {
                        take(arm_exp, |arm_exp| {
                          let b = ExpBuilder::at(&arm_exp.source_trace);
                          let data = arm_exp.data.clone();
                          let set_broke = b.apply(
                            Self::assignment_function(
                              Type::Bool.known().into(),
                            ),
                            vec![
                              b.name(&broke_gensym, &Type::Bool),
                              b.bool(true),
                            ],
                            &Type::Unit,
                          );
                          b.with_data(
                            ExpKind::Block(vec![set_broke, arm_exp]),
                            data,
                          )
                        });
                        Ok(false)
                      }
                      _ => Ok::<bool, Never>(true),
                    })
                    .unwrap();
                }
                let mut temp = placeholder_exp.clone();
                std::mem::swap(exp, &mut temp);

                let b = ExpBuilder::at(&temp.source_trace);
                let temp_data = temp.data.clone();
                let mut check_broke = b.match_on(
                  b.name(&broke_gensym, &Type::Bool),
                  vec![
                    (b.bool(true), b.typed(ExpKind::Break, Type::Unit)),
                    (b.bool(false), b.unit()),
                  ],
                  &Type::Unit,
                );
                check_broke.data.already_match_breaks_extracted = true;
                let broke_binding = (
                  broke_gensym,
                  temp.source_trace.clone(),
                  VariableKind::Var,
                  b.bool(false),
                );
                temp = if temp.data.unwrap_known() == Type::Unit {
                  b.with_data(
                    ExpKind::Let(
                      vec![broke_binding],
                      Box::new(b.block(vec![temp, check_broke])),
                    ),
                    temp_data,
                  )
                } else {
                  let match_result_gensym = names.gensym("match_result_gensym");
                  let result_binding = (
                    match_result_gensym.clone(),
                    temp.source_trace.clone(),
                    VariableKind::Let,
                    temp,
                  );
                  b.with_data(
                    ExpKind::Let(
                      vec![broke_binding, result_binding],
                      Box::new(b.typed(
                        ExpKind::Block(vec![
                          check_broke,
                          b.with_data(
                            ExpKind::Name(match_result_gensym),
                            temp_data.clone(),
                          ),
                        ]),
                        Type::Unit,
                      )),
                    ),
                    temp_data,
                  )
                };
                std::mem::swap(exp, &mut temp);
                changed = true;
                return Ok(true);
              }
            }
            if exp.short_circuit_to_match() {
              changed = true;
              return Ok(true);
            }
            match &mut exp.kind {
              Application(_, _)
              | ArrayLiteral(_)
              | Return(_)
              | Access(_, _)
              | Match(_, _) => {
                // Arguments are evaluated left to right. Lifting a later
                // argument's statements out of the expression would run
                // them before earlier arguments, so every earlier argument
                // with effects is first bound to a temporary, in order.
                // An effectful unit-typed argument is bound the same way:
                // unit values are later erased, and its evaluation must
                // stay, in its place in the order.
                let by_reference: Vec<bool> = match &exp.kind {
                  Application(f, _) => {
                    f.data.kind.with_dereferenced(|t| match t {
                      TypeState::Known(Type::Function(signature)) => signature
                        .args
                        .iter()
                        .map(|(a, _)| a.var_type.ownership != Ownership::Owned)
                        .collect(),
                      _ => vec![],
                    })
                  }
                  _ => vec![],
                };
                let is_application = matches!(exp.kind, Application(_, _));
                let mut ordered_bindings = vec![];
                {
                  let mut slots: Vec<&mut TypedExp> = match &mut exp.kind {
                    Application(_, args) | ArrayLiteral(args) => {
                      args.iter_mut().collect()
                    }
                    Return(inner_exp) => vec![inner_exp],
                    Access(_, inner_exp) => vec![inner_exp.as_mut()],
                    Match(scrutinee, _) => vec![scrutinee],
                    _ => unreachable!(),
                  };
                  let by_reference =
                    |i: usize| by_reference.get(i).copied().unwrap_or(false);
                  let effectful = |slot: &TypedExp| {
                    !matches!(slot.kind, Name(_))
                      && !slot.data.kind.with_dereferenced(|t| {
                        matches!(t, TypeState::Known(Type::Function(_)))
                      })
                      && !slot.effects().is_side_effect_free()
                  };
                  let diverges = slots.iter().any(|slot| {
                    matches!(slot.kind, Return(_) | Discard | Continue | Break)
                  });
                  let order_point = (!diverges)
                    .then(|| {
                      slots.iter().enumerate().find_map(|(i, slot)| {
                        if matches!(
                          slot.kind,
                          Block(_) | Match(_, _) | Let(_, _)
                        ) {
                          Some(i)
                        } else if is_application
                          && !by_reference(i)
                          && slot.data.kind.with_dereferenced(|t| {
                            matches!(t, TypeState::Known(Type::Unit))
                          })
                          && effectful(slot)
                        {
                          Some(i + 1)
                        } else {
                          None
                        }
                      })
                    })
                    .flatten();
                  if let Some(end) = order_point {
                    for i in 0..end {
                      if by_reference(i) || !effectful(slots[i]) {
                        continue;
                      }
                      let name = names.gensym("arg");
                      let slot = &mut slots[i];
                      let name_exp = ExpBuilder::at(&slot.source_trace)
                        .with_data(
                          ExpKind::Name(name.clone()),
                          slot.data.clone(),
                        );
                      let value = std::mem::replace(*slot, name_exp);
                      ordered_bindings.push((
                        name,
                        value.source_trace.clone(),
                        VariableKind::Let,
                        value,
                      ));
                    }
                  }
                }
                if !ordered_bindings.is_empty() {
                  take(exp, |exp| let_around(ordered_bindings, exp));
                  changed = true;
                  return Ok(true);
                }
                let mut slots: Vec<&mut TypedExp> = match &mut exp.kind {
                  Application(_, args) | ArrayLiteral(args) => {
                    args.iter_mut().collect()
                  }
                  Return(inner_exp) => vec![inner_exp],
                  Access(_, inner_exp) => {
                    vec![inner_exp.as_mut()]
                  }
                  Match(scrutinee, _) => {
                    vec![scrutinee]
                  }
                  _ => unreachable!(),
                };
                if let Some(first_control_flow_violation) =
                  slots.iter().find(|exp| match exp.kind {
                    Return(_) | Discard | Continue | Break => true,
                    _ => false,
                  })
                {
                  let mut control_flow_exp =
                    (**first_control_flow_violation).clone();
                  std::mem::swap(exp, &mut control_flow_exp);
                  changed = true;
                } else {
                  let mut previously_referenced_names: Vec<(Arc<str>, Type)> =
                    vec![];
                  let mut restructure_index: Option<usize> = None;
                  for arg_index in 0..slots.len() {
                    let arg = &mut slots[arg_index];
                    match &arg.kind {
                      Return(_) => {
                        restructure_index = Some(arg_index);
                      }
                      Block(_) | Match(_, _) | Let(_, _) => {
                        restructure_index = Some(arg_index);
                        let effects = arg.effects();
                        let mut overridden_names: Vec<(Arc<str>, Type)> =
                          vec![];
                        for (name, t) in previously_referenced_names {
                          let modified = effects
                            .0
                            .contains(&Effect::ModifiesLocalVar(name.clone()))
                            || (effects.0.contains(
                              &Effect::ModifiesGlobalVar(name.clone()),
                            ) && !t.involves_runtime_sized_array());
                          if modified {
                            overridden_names.push((name, t));
                          }
                        }
                        if !overridden_names.is_empty() {
                          changed = true;
                          let mut replacement_types: HashMap<Arc<str>, Type> =
                            HashMap::new();
                          let mut replacement_names: HashMap<
                            Arc<str>,
                            Arc<str>,
                          > = HashMap::new();
                          for (name, t) in overridden_names {
                            let replacement_name =
                              names.gensym(&format!("original_{name}"));
                            replacement_names
                              .insert(name.clone(), replacement_name);
                            replacement_types.insert(name, t);
                          }
                          for arg in &mut slots[0..arg_index] {
                            arg.replace_internal_names(&replacement_names);
                          }
                          take(exp, |exp| TypedExp {
                            data: exp.data.clone(),
                            kind: ExpKind::Let(
                              replacement_names
                                .into_iter()
                                .map(|(old_name, new_name)| {
                                  (
                                    new_name,
                                    exp.source_trace.clone(),
                                    VariableKind::Let,
                                    untraced.name(
                                      &old_name,
                                      &replacement_types
                                        .remove(&old_name)
                                        .unwrap(),
                                    ),
                                  )
                                })
                                .collect(),
                              exp.into(),
                            ),
                            source_trace: SourceTrace::empty(),
                          });
                          return Ok(true);
                        }
                        break;
                      }
                      _ => {}
                    }
                    for (name, t) in arg.internally_referenced_names() {
                      if previously_referenced_names
                        .iter()
                        .find(|(existing_name, _)| name == *existing_name)
                        .is_none()
                      {
                        previously_referenced_names.push((name, t));
                      }
                    }
                  }
                  if let Some(restructure_index) = restructure_index {
                    let arg = &mut slots[restructure_index];
                    changed = true;
                    match &mut arg.kind {
                      Return(_) => {
                        let mut inner_expressions = vec![];
                        for i in 0..restructure_index + 1 {
                          let mut temp = placeholder_exp.clone();
                          std::mem::swap(slots[i], &mut temp);
                          inner_expressions.push(temp);
                        }
                        let data =
                          inner_expressions.last().unwrap().data.clone();
                        *exp = untraced
                          .with_data(ExpKind::Block(inner_expressions), data);
                      }
                      Block(_) => {
                        let mut prefix_statements = vec![];
                        take(*arg, |arg| {
                          let Block(mut statements) = arg.kind else {
                            unreachable!()
                          };
                          let value = statements.pop().unwrap();
                          prefix_statements = statements;
                          value
                        });
                        take(exp, |exp| {
                          let t = exp.data.clone();
                          prefix_statements.push(exp);
                          untraced
                            .with_data(ExpKind::Block(prefix_statements), t)
                        });
                      }
                      Match(_, _) => {
                        let name: Arc<str> = names.gensym("match_gensym");
                        let mut match_exp = untraced
                          .with_data(Name(name.clone()), arg.data.clone());
                        std::mem::swap(*arg, &mut match_exp);
                        take(exp, |exp| TypedExp {
                          data: exp.data.clone(),
                          kind: ExpKind::Let(
                            vec![(
                              name,
                              SourceTrace::empty(),
                              VariableKind::Let,
                              match_exp,
                            )],
                            exp.into(),
                          ),
                          source_trace: SourceTrace::empty(),
                        });
                      }
                      Let(bindings, body) => {
                        let mut extracted_bindings = vec![];
                        std::mem::swap(&mut extracted_bindings, bindings);
                        let mut temp = placeholder_exp.clone();
                        std::mem::swap(&mut temp, body);
                        std::mem::swap(*arg, &mut temp);
                        take(exp, |exp| TypedExp {
                          data: exp.data.clone(),
                          kind: ExpKind::Let(extracted_bindings, exp.into()),
                          source_trace: SourceTrace::empty(),
                        });
                      }
                      _ => unreachable!(),
                    };
                  }
                }
              }
              WhileLoop {
                condition_expression,
                body_expression,
              } => match &condition_expression.kind {
                Block(_) | Match(_, _) | Let(_, _) | Return(_) => {
                  let b = ExpBuilder::at(&condition_expression.source_trace);
                  let condition = std::mem::replace(
                    condition_expression.as_mut(),
                    b.bool(true),
                  );
                  take(body_expression.as_mut(), |body_expression| {
                    let data = body_expression.data.clone();
                    ExpBuilder::at(&body_expression.source_trace).with_data(
                      ExpKind::Block(vec![
                        b.break_unless(condition),
                        body_expression,
                      ]),
                      data,
                    )
                  });
                  changed = true;
                }
                _ => {}
              },
              ForLoop {
                increment_variable_initial_value_expression,
                continue_condition_expression,
                body_expression,
                ..
              } => {
                match &increment_variable_initial_value_expression.kind {
                  Block(_) | Match(_, _) | Let(_, _) | Return(_) => {
                    let initial_value_name = names.gensym("initial_value");
                    let mut replacement_initial_value_exp = ExpBuilder::at(
                      &increment_variable_initial_value_expression.source_trace,
                    )
                    .with_data(
                      ExpKind::Name(initial_value_name.clone()),
                      increment_variable_initial_value_expression.data.clone(),
                    );
                    std::mem::swap(
                      &mut replacement_initial_value_exp,
                      increment_variable_initial_value_expression,
                    );
                    take(exp, |exp| {
                      let_around(
                        vec![(
                          initial_value_name,
                          replacement_initial_value_exp.source_trace.clone(),
                          VariableKind::Let,
                          replacement_initial_value_exp,
                        )],
                        exp,
                      )
                    });
                    changed = true;
                    return Ok(true);
                  }
                  _ => {}
                }
                // An update needing statements of its own stays in its slot,
                // where it runs after every iteration, `continue` included;
                // the backends emit such an update as statements (WGSL: a
                // `loop` with a `continuing` block).
                let condition_needs_extraction = matches!(
                  &continue_condition_expression.kind,
                  Block(_) | Match(_, _) | Let(_, _) | Return(_)
                );
                if condition_needs_extraction {
                  let b =
                    ExpBuilder::at(&continue_condition_expression.source_trace);
                  let condition = std::mem::replace(
                    continue_condition_expression.as_mut(),
                    b.bool(true),
                  );
                  take(body_expression.as_mut(), |body_expression| {
                    let body_builder =
                      ExpBuilder::at(&body_expression.source_trace);
                    // The condition check comes FIRST in the rebuilt
                    // body: the loop's own condition is now the
                    // constant `true`, so this check is all that
                    // stands between an empty iteration space and the
                    // body. Appended at the end instead, every
                    // extracted for loop became a do-while — the body
                    // ran once even when the condition was false on
                    // entry (real crashes: iterating an empty
                    // `down-midi-notes` indexed out of bounds).
                    let inner_expressions =
                      vec![b.break_unless(condition), body_expression];
                    body_builder
                      .typed(ExpKind::Block(inner_expressions), Type::Unit)
                  });
                  changed = true;
                }
              }
              Let(items, body) => loop {
                let mut restructured = false;
                enum Restructure {
                  None,
                  RemoveIndex(usize),
                  RemoveAllPast(usize),
                }
                let mut restructure: Restructure = Restructure::None;
                for (index, (binding_name, _, variable_kind, value)) in
                  items.iter_mut().enumerate()
                {
                  if value.data.with_known(|t| matches!(t, Type::Function(_))) {
                    *variable_kind = VariableKind::Var;
                  }
                  match &value.kind {
                    Let(_, _) => {
                      restructured = true;
                      let mut inner_value = placeholder_exp_kind.clone();
                      std::mem::swap(&mut inner_value, &mut value.kind);
                      let Let(inner_bindings, mut inner_body) = inner_value
                      else {
                        unreachable!()
                      };
                      std::mem::swap(&mut *inner_body, &mut items[index].3);
                      items.splice(index..index, inner_bindings);
                      break;
                    }
                    Block { .. } => {
                      restructured = true;
                      let mut inner_statements = vec![];
                      let Block(expressions) = &mut value.kind else {
                        unreachable!()
                      };
                      std::mem::swap(&mut inner_statements, expressions);
                      match inner_statements.len() {
                        0 => {
                          restructure = Restructure::RemoveIndex(index);
                        }
                        1 => {
                          std::mem::swap(value, &mut inner_statements[0]);
                        }
                        _ => {
                          let mut binding_value =
                            inner_statements.pop().unwrap();
                          take(body, |body| {
                            let body_type = body.data.clone();
                            let mut inner_bindings = items.split_off(index);
                            std::mem::swap(
                              &mut inner_bindings.first_mut().unwrap().3,
                              &mut binding_value,
                            );
                            inner_statements.push(untraced.with_data(
                              ExpKind::Let(inner_bindings, body.into()),
                              body_type.clone(),
                            ));
                            untraced
                              .with_data(
                                ExpKind::Block(inner_statements),
                                body_type,
                              )
                              .into()
                          });
                        }
                      }
                      break;
                    }
                    Match(_, _) => {
                      restructured = true;
                      *variable_kind = VariableKind::Var;
                      let mut match_exp = untraced
                        .with_data(ExpKind::Uninitialized, value.data.clone());
                      std::mem::swap(&mut match_exp, value);
                      let binding_type = value.data.clone();
                      let binding_name = binding_name.clone();
                      let inner_bindings = items.split_off(index + 1);
                      let body_type = body.data.clone();
                      take(body, |body| {
                        let Match(_, arms) = &mut match_exp.kind else {
                          unreachable!()
                        };
                        for (_, arm_body) in arms.iter_mut() {
                          take(arm_body, |arm_body| {
                            untraced.apply(
                              Self::assignment_function(binding_type.clone()),
                              vec![
                                untraced.with_data(
                                  ExpKind::Name(binding_name.clone()),
                                  binding_type.clone(),
                                ),
                                arm_body,
                              ],
                              &Type::Unit,
                            )
                          });
                        }
                        untraced
                          .with_data(
                            ExpKind::Block(vec![
                              match_exp,
                              untraced.with_data(
                                ExpKind::Let(inner_bindings, body.into()),
                                body_type.clone(),
                              ),
                            ]),
                            body_type,
                          )
                          .into()
                      });
                      break;
                    }
                    Discard | Return(_) | Break | Continue => {
                      restructured = true;
                      restructure = Restructure::RemoveAllPast(index);
                      std::mem::swap(value, body);
                      break;
                    }
                    _ => {}
                  }
                }
                match restructure {
                  Restructure::None => {}
                  Restructure::RemoveIndex(i) => {
                    items.remove(i);
                  }
                  Restructure::RemoveAllPast(i) => {
                    let _ = items.split_off(i);
                  }
                }
                if !restructured {
                  break;
                }
              },
              Block(inner_exps) => {
                let initial_len = inner_exps.len();
                take(inner_exps, |mut inner_exps| {
                  if let Some(last) = inner_exps.pop() {
                    inner_exps
                      .into_iter()
                      .filter(|exp| !exp.effects().is_side_effect_free())
                      .chain(std::iter::once(last))
                      .collect()
                  } else {
                    inner_exps
                  }
                });
                if inner_exps.len() != initial_len {
                  changed = true;
                }
              }
              _ => {}
            }
            Ok(true)
          },
          &mut ImmutableProgramLocalContext::empty(&program),
        )
        .unwrap();
      if !changed {
        break;
      }
    }
    if !rebound_params.is_empty() {
      self
        .walk_mut(&mut |exp| {
          let Some(Type::Function(signature)) =
            exp.data.kind.try_unwrap_known()
          else {
            return Ok::<bool, Never>(true);
          };
          let ExpKind::Function(arg_names, body) = &mut exp.kind else {
            return Ok(true);
          };
          let mut rebindings = vec![];
          for ((arg_name, source), (arg, _)) in
            arg_names.iter_mut().zip(signature.args.iter())
          {
            if rebound_params.contains(arg_name) {
              let incoming = names.gensym(&format!("{arg_name}_in"));
              rebindings.push((
                std::mem::replace(arg_name, incoming.clone()),
                source.clone(),
                VariableKind::Var,
                ExpBuilder::at(source)
                  .name(&incoming, &arg.var_type.unwrap_known()),
              ));
            }
          }
          if !rebindings.is_empty() {
            take(body.as_mut(), |body| let_around(rebindings, body));
          }
          Ok(true)
        })
        .unwrap();
    }
    if !promoted_to_var.is_empty() {
      self
        .walk_mut(&mut |exp| {
          if let Let(bindings, _) = &mut exp.kind {
            for (name, _, kind, _) in bindings.iter_mut() {
              if promoted_to_var.contains(name) {
                *kind = VariableKind::Var;
              }
            }
          }
          Ok::<bool, Never>(true)
        })
        .unwrap();
    }
  }
  /// Rewrites `(&& a b)` into `(match a true b false false)` (and `(|| a b)`
  /// into `(match a true true false b)`) when `b` is about to have
  /// statements lifted out of it, which would run them before `a` decides
  /// whether `b` is evaluated at all. Otherwise the application stays, and
  /// every backend short-circuits it. Returns whether it rewrote.
  fn short_circuit_to_match(&mut self) -> bool {
    let Application(f, args) = &self.kind else {
      return false;
    };
    let Name(f_name) = &f.kind else {
      return false;
    };
    let Some(deciding_value) = short_circuit_deciding_value(f_name) else {
      return false;
    };
    if !matches!(
      args[1].kind,
      Block(_)
        | Match(_, _)
        | Let(_, _)
        | Return(_)
        | Discard
        | Continue
        | Break
    ) {
      return false;
    }
    take(self, |exp| {
      let b = ExpBuilder::at(&exp.source_trace);
      let Application(_, args) = exp.kind else {
        unreachable!()
      };
      let [first, second]: [TypedExp; 2] =
        args.try_into().unwrap_or_else(|_| {
          panic!("a short-circuiting builtin takes exactly two arguments")
        });
      let deciding_arm = (b.bool(deciding_value), b.bool(deciding_value));
      let other_arm = (b.bool(!deciding_value), second);
      let arms = if deciding_value {
        vec![deciding_arm, other_arm]
      } else {
        vec![other_arm, deciding_arm]
      };
      b.with_data(Match(Box::new(first), arms), exp.data)
    });
    true
  }
  pub(crate) fn throw_away_inner_values_in_blocks(
    &mut self,
    program: &Program,
  ) {
    self
      .walk_mut(&mut |exp| {
        match &mut exp.kind {
          Block(inner_exps) => {
            let len = inner_exps.len();
            if len > 1 {
              for inner_exp in inner_exps.iter_mut().take(len - 1) {
                if inner_exp.data.unwrap_known() != Type::Unit {
                  take(inner_exp, |inner_exp| {
                    ExpBuilder::at(&inner_exp.source_trace).typed(
                      ExpKind::Let(
                        vec![(
                          program.names.write().unwrap().gensym("throwaway"),
                          SourceTrace::empty(),
                          VariableKind::Let,
                          inner_exp,
                        )],
                        Box::new(ExpBuilder::at(&SourceTrace::empty()).unit()),
                      ),
                      Type::Unit,
                    )
                  });
                }
              }
            }
          }
          _ => {}
        }
        Ok::<bool, Never>(true)
      })
      .unwrap()
  }
  /// Binds each index expression inside the place `self` (the `(next-index)`
  /// in `(arr (next-index))`) to a temporary, so the place can be written
  /// once per vector component while its indices are evaluated exactly
  /// once. Returns the bindings, in evaluation order.
  pub(crate) fn bind_place_indices(
    &mut self,
    names: &mut NameContext,
  ) -> Vec<(Arc<str>, SourceTrace, VariableKind, TypedExp)> {
    let mut bindings = vec![];
    let mut bind = |index: &mut TypedExp,
                    bindings: &mut Vec<(
      Arc<str>,
      SourceTrace,
      VariableKind,
      TypedExp,
    )>| {
      if matches!(index.kind, NumberLiteral(_)) {
        return;
      }
      let name = names.gensym("place_index");
      let name_exp = ExpBuilder::at(&index.source_trace)
        .with_data(Name(name.clone()), index.data.clone());
      let value = std::mem::replace(index, name_exp);
      bindings.push((
        name,
        value.source_trace.clone(),
        VariableKind::Let,
        value,
      ));
    };
    fn walk(
      place: &mut TypedExp,
      bindings: &mut Vec<(Arc<str>, SourceTrace, VariableKind, TypedExp)>,
      bind: &mut impl FnMut(
        &mut TypedExp,
        &mut Vec<(Arc<str>, SourceTrace, VariableKind, TypedExp)>,
      ),
    ) {
      match &mut place.kind {
        Access(Accessor::Field(_) | Accessor::Swizzle(_), inner) => {
          walk(inner, bindings, bind)
        }
        Access(Accessor::ArrayIndex(index), inner) => {
          walk(inner, bindings, bind);
          bind(index, bindings);
        }
        Application(array, args)
          if matches!(
            array.data.kind.try_unwrap_known(),
            Some(Type::Array(_, _))
          ) =>
        {
          walk(array, bindings, bind);
          for index in args.iter_mut() {
            bind(index, bindings);
          }
        }
        _ => {}
      }
    }
    walk(self, &mut bindings, &mut bind);
    bindings
  }
  pub(crate) fn desugar_swizzle_assignments(
    &mut self,
    names: &mut NameContext,
  ) {
    if let ExpKind::Application(f, args) = &self.kind
      && let ExpKind::Name(f_name) = &f.kind
      && &**f_name == "="
      && let Some(first_arg) = args.get(0)
      && let Some(second_arg) = args.get(1)
      && let ExpKind::Access(accessor, accessed) = &first_arg.kind
      && let Accessor::Swizzle(fields) = accessor
    {
      // The target's indices are evaluated once, before the value.
      let mut accessed = accessed.clone();
      let mut bindings = accessed.bind_place_indices(names);
      let gensym_name: Arc<str> = names.gensym("swizzle_assignment");
      let b = ExpBuilder::at(&self.source_trace);
      let assignments = fields
        .iter()
        .enumerate()
        .map(|(i, swizzle_field)| {
          let Type::Struct(s) = accessed.data.unwrap_known() else {
            unreachable!("swizzle on non-vector")
          };
          let field_name = swizzle_field.name();
          let field_type = s
            .fields
            .iter()
            .find_map(|struct_field| {
              (&*struct_field.name == field_name)
                .then(|| struct_field.field_type.clone())
            })
            .expect("couldn't find field when desugaring swizzle");
          // A scalar assignment of its own: the original `=` is typed for
          // the whole swizzle.
          b.apply(
            Self::assignment_function(field_type.clone()),
            vec![
              b.with_data(
                ExpKind::Access(
                  Accessor::Field(field_name.into()),
                  accessed.clone(),
                ),
                field_type.clone(),
              ),
              b.with_data(
                ExpKind::Access(
                  Accessor::Field(["x", "y", "z", "w"][i].into()),
                  Box::new(b.with_data(
                    ExpKind::Name(gensym_name.clone()),
                    second_arg.data.clone(),
                  )),
                ),
                field_type,
              ),
            ],
            &Type::Unit,
          )
        })
        .collect();
      bindings.push((
        gensym_name,
        SourceTrace::empty(),
        VariableKind::Let,
        second_arg.clone(),
      ));
      *self = b.with_data(
        ExpKind::Let(
          bindings,
          Box::new(b.with_data(ExpKind::Block(assignments), self.data.clone())),
        ),
        self.data.clone(),
      );
    }
  }
  pub(crate) fn is_literal_struct_constructor(&self) -> bool {
    match &self.kind {
      NumberLiteral(_) | BooleanLiteral(_) => true,
      Application(f, args) => match &f.data.unwrap_known() {
        Type::Function(f) => {
          if let Some(f) = &f.abstract_ancestor {
            let f = f.read().unwrap();
            (match f.implementation {
              FunctionImplementationKind::Builtin { .. } => {
                f.is_builtin_vector_constructor()
              }
              FunctionImplementationKind::StructConstructor => true,
              _ => false,
            }) && args.iter().all(Self::is_literal_struct_constructor)
          } else {
            false
          }
        }
        _ => false,
      },
      _ => false,
    }
  }
}

/// The top-level names a function body can refer to, and the identifiers
/// every top-level definition (these, types, and enum variants) compiles to,
/// along with WGSL's predeclared names.
pub(crate) struct GlobalNames {
  names: HashSet<Arc<str>>,
  compiled: HashSet<String>,
}

impl GlobalNames {
  pub fn new(
    names: impl IntoIterator<Item = Arc<str>>,
    type_names: impl IntoIterator<Item = Arc<str>>,
  ) -> Self {
    let names: HashSet<Arc<str>> = names.into_iter().collect();
    let compiled = names
      .iter()
      .cloned()
      .chain(type_names)
      .map(compile_word)
      .chain(WGSL_PREDECLARED_NAMES.iter().map(|name| name.to_string()))
      .collect();
    Self { names, compiled }
  }
}

/// The local bindings deshadowing has seen in one function body. Every local
/// name ends up bound at most once per function, and compiles to an
/// identifier no other local or global name compiles to.
#[derive(Default)]
struct DeshadowScope {
  /// For each name written at a binding, the names its bindings in scope
  /// were given (the innermost last); empty when the binding in scope kept
  /// its name.
  renames: HashMap<Arc<str>, Vec<Arc<str>>>,
  /// The name each renamed binding was written with.
  originals: HashMap<Arc<str>, Arc<str>>,
  /// The identifiers the function's local names compile to.
  compiled: HashSet<String>,
}

impl DeshadowScope {
  fn bind(
    &mut self,
    name: &mut Arc<str>,
    source_trace: &SourceTrace,
    globals: &GlobalNames,
    names: &mut NameContext,
    errors: &mut ErrorLog,
  ) {
    if globals.names.contains(name) {
      errors.log(CompileError::new(
        CompileErrorKind::CantShadowTopLevelBinding(
          display_name(name).to_string(),
        ),
        source_trace.clone(),
      ));
    }
    let compiled = compile_word(name.clone());
    if self.renames.contains_key(name)
      || self.compiled.contains(&compiled)
      || globals.compiled.contains(&compiled)
    {
      let rename = names.gensym(&(name.to_string() + "_deshadowed"));
      self.originals.insert(rename.clone(), name.clone());
      self.compiled.insert(compile_word(rename.clone()));
      self
        .renames
        .entry(name.clone())
        .or_default()
        .push(rename.clone());
      *name = rename;
    } else {
      self.bind_unrenamed(name);
    }
  }
  /// Binds `name` under its own name.
  fn bind_unrenamed(&mut self, name: &Arc<str>) {
    self.renames.insert(name.clone(), vec![]);
    self.compiled.insert(compile_word(name.clone()));
  }
  fn unbind(&mut self, name: &Arc<str>) {
    if let Some(original) = self.originals.get(name) {
      self.renames.get_mut(original).unwrap().pop();
    }
  }
  /// The name the binding in scope for `name` was given, if it was renamed.
  fn current_name(&self, name: &Arc<str>) -> Option<Arc<str>> {
    self.renames.get(name)?.last().cloned()
  }
}

/// Where a function's closures are, for the capture checks
/// (`TypedExp::closure_sites`): the call-scoped ones, and those bound by a
/// `let`.
pub(crate) struct ClosureSites {
  pub(crate) call_scoped: HashSet<*const TypedExp>,
  pub(crate) let_bound: HashSet<*const TypedExp>,
}

/// Checks a call's call-scoped closure arguments (`call_scoped`) against
/// each other and the call's other arguments. While the call runs, each
/// closure works on its own copy of what it captures, copied back after
/// the call, so a variable one of them writes can't be captured by
/// another, nor passed to the call by reference, and one any of them
/// captures can't be passed by mutable reference: the call would see two
/// copies of it. `is_local` tells local variables, the only ones captured,
/// from globals.
fn check_call_scoped_closure_arguments(
  callee: &FunctionSignature,
  args: &[TypedExp],
  call_scoped: &HashSet<*const TypedExp>,
  is_local: &dyn Fn(&Arc<str>) -> bool,
  errors: &mut ErrorLog,
) {
  let closures: Vec<(&TypedExp, HashSet<Arc<str>>, HashSet<Arc<str>>)> = args
    .iter()
    .filter(|arg| call_scoped.contains(&(*arg as *const TypedExp)))
    .map(|arg| {
      let (read, written) = arg.captured_variable_uses();
      let local = |vars: HashSet<Arc<str>>| {
        vars.into_iter().filter(|var| is_local(var)).collect()
      };
      (arg, local(read), local(written))
    })
    .collect();
  if closures.is_empty() {
    return;
  }
  for (i, (_, read, written)) in closures.iter().enumerate() {
    for (other, other_read, other_written) in closures.iter().skip(i + 1) {
      for var in written.intersection(other_written) {
        errors.log(CompileError::new(
          MutableCaptureAfterCapture(var.to_string()),
          other.source_trace.clone(),
        ));
      }
      for var in written.intersection(other_read) {
        errors.log(CompileError::new(
          CaptureAfterMutableCapture(var.to_string()),
          other.source_trace.clone(),
        ));
      }
      for var in read.intersection(other_written) {
        errors.log(CompileError::new(
          MutableCaptureAfterCapture(var.to_string()),
          other.source_trace.clone(),
        ));
      }
    }
  }
  for ((param, _), arg) in callee.args.iter().zip(args.iter()) {
    let ownership = param.var_type.ownership;
    if ownership == Ownership::Owned {
      continue;
    }
    let Some(name) = arg.name_or_inner_accessed_name() else {
      continue;
    };
    let aliased = closures.iter().any(|(_, read, written)| {
      written.contains(name)
        || (ownership == Ownership::MutableReference && read.contains(name))
    });
    if aliased {
      errors.log(CompileError::new(
        CapturedVariableAliasedInCall(name.to_string()),
        arg.source_trace.clone(),
      ));
    }
  }
}

/// What `TypedExp::extract_non_bound_mutable_references` lifts out of an
/// expression for its enclosing statement: bindings to make before it, and
/// copy-backs to run after it.
#[derive(Default)]
pub(crate) struct LiftedArguments {
  pub(crate) bindings: Vec<(Arc<str>, SourceTrace, VariableKind, TypedExp)>,
  pub(crate) copy_backs: Vec<TypedExp>,
}

impl LiftedArguments {
  fn extend(&mut self, other: LiftedArguments) {
    self.bindings.extend(other.bindings);
    self.copy_backs.extend(other.copy_backs);
  }
}

/// The bitwise operators and their compound assignments, which take a
/// vector beside a scalar (applying the scalar to every component) where
/// WGSL doesn't; and `!=`, which `xor` on bools (`^`'s alias) compiles to.
const BITWISE_OPERATORS: [&str; 11] = [
  "&", "|", "^", "<<", ">>", "&=", "|=", "^=", "<<=", ">>=", "!=",
];

/// Broadcasts a bitwise operator's scalar operand beside a vector to a
/// vector of its own type (`v >> vec2<u32>(1u)`), since WGSL requires both
/// operands to have the same shape.
fn broadcast_scalar_operand(
  arg_types: &[Type],
  arg_strs: &mut [String],
  names: &mut NameContext,
) {
  let size = |t: &Type| match t {
    Type::Struct(s) => extract_vec_size(&s.name),
    _ => None,
  };
  let (scalar, vector) = match (size(&arg_types[0]), size(&arg_types[1])) {
    (Some(_), None) => (1, 0),
    (None, Some(_)) => (0, 1),
    _ => return,
  };
  let broadcast = Type::vector_of(
    size(&arg_types[vector]).unwrap(),
    arg_types[scalar].clone(),
  )
  .monomorphized_name(names, CompilerTarget::WGSL);
  arg_strs[scalar] = format!("{broadcast}({})", arg_strs[scalar]);
}
