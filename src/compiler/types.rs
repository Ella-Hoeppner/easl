use core::fmt::Debug;
use std::{
  cell::RefCell,
  collections::{HashMap, HashSet},
  fmt::Display,
  ops::{Deref, DerefMut},
};

use std::sync::{Arc, RwLock};

use fsexp::{document::DocumentPosition, syntax::EncloserOrOperator};
use take_mut::take;

use crate::{
  compiler::{
    builtins::{get_builtin_struct, scalar_bitcast},
    entry::IOAttributes,
    enums::{AbstractEnum, Enum, UntypedEnum},
    error::{CompileError, CompileErrorKind},
    exp_builder::{
      ExpBuilder, builtin_signature, function_type, struct_constructor,
    },
    expression::TypedExp,
    functions::{
      Ownership, extract_mat_size as extract_mat_size_from_name,
      extract_vec_size,
    },
    graph::topological_order,
    modules::display_name,
    program::{CompilerTarget, NameContext, TypeDefs},
    structs::UntypedStruct,
    vars::VariableAddressSpace,
  },
  parse::{EaslTree, Encloser, Operator},
};

use super::{
  error::{CompileErrorKind::*, CompileResult, ErrorLog, SourceTrace, err},
  functions::FunctionSignature,
  program::Program,
  structs::{AbstractStruct, Struct},
  util::compile_word,
};

/// The letter easl's vector and matrix shorthands use for a scalar
/// element type (`f` in `vec2f`).
fn scalar_suffix(element: &Type) -> Option<&'static str> {
  match element {
    Type::F32 => Some("f"),
    Type::I32 => Some("i"),
    Type::U32 => Some("u"),
    Type::Bool => Some("b"),
    _ => None,
  }
}

/// The layout rules a GPU buffer's contents follow. A uniform's are
/// WGSL's stricter ones: every struct, enum, and array in it is aligned to
/// 16 bytes (so a struct's size is a multiple of 16), and every array's
/// stride is a multiple of 16. WGSL emission declares a uniform whose types
/// don't naturally follow them with host types that do (`host_encoding`).
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub(crate) enum BufferLayout {
  Storage,
  Uniform,
}

impl BufferLayout {
  /// The layout of a binding in `space`.
  pub(crate) fn of(space: &VariableAddressSpace) -> Self {
    if *space == VariableAddressSpace::Uniform {
      BufferLayout::Uniform
    } else {
      BufferLayout::Storage
    }
  }
}

/// `size` rounded up to a multiple of `align` (unchanged for an `align` of
/// 0).
pub(crate) fn round_up_to(align: usize, size: usize) -> usize {
  if align == 0 {
    return size;
  }
  size.div_ceil(align) * align
}

/// The WGSL stride between a matrix's column vectors, in u32s, for a
/// matrix of 32-bit elements with `rows` rows: a column is a `vec<rows>`,
/// padded to its alignment.
pub(crate) fn wgsl_matrix_column_stride_in_u32s(rows: usize) -> usize {
  if rows == 2 { 2 } else { 4 }
}

pub(crate) fn contains_name_leaf(name: &Arc<str>, tree: &EaslTree) -> bool {
  match &tree {
    EaslTree::Leaf(_, leaf) => leaf == &**name,
    EaslTree::Inner(_, children) => children
      .iter()
      .fold(false, |acc, child| acc || contains_name_leaf(name, child)),
  }
}

#[derive(Debug, Clone, PartialEq)]
pub(crate) enum UntypedType {
  Struct(UntypedStruct),
  Enum(UntypedEnum),
}
impl UntypedType {
  pub(crate) fn references_type_name(&self, name: &Arc<str>) -> bool {
    match self {
      UntypedType::Struct(untyped_struct) => {
        untyped_struct.references_type_name(name)
      }
      UntypedType::Enum(untyped_enum) => {
        untyped_enum.references_type_name(name)
      }
    }
  }

  pub fn name(&self) -> &Arc<str> {
    match self {
      UntypedType::Struct(untyped_struct) => &untyped_struct.name.0,
      UntypedType::Enum(untyped_enum) => &untyped_enum.name.0,
    }
  }

  pub fn source_trace(&self) -> &SourceTrace {
    match self {
      UntypedType::Struct(untyped_struct) => &untyped_struct.source_trace,
      UntypedType::Enum(untyped_enum) => &untyped_enum.source_trace,
    }
  }

  /// The types ordered so each comes after every type it references, or
  /// the reference cycles among them, each listing the types along it and
  /// closing back to its first.
  pub(crate) fn sort_by_references(
    unsorted_types: &[Self],
  ) -> Result<Vec<Self>, Vec<Vec<Arc<str>>>> {
    let dependencies: Vec<Vec<usize>> = unsorted_types
      .iter()
      .map(|typ| {
        (0..unsorted_types.len())
          .filter(|j| typ.references_type_name(unsorted_types[*j].name()))
          .collect()
      })
      .collect();
    topological_order(&dependencies)
      .map(|order| {
        order
          .into_iter()
          .map(|i| unsorted_types[i].clone())
          .collect()
      })
      .map_err(|cycles| {
        cycles
          .into_iter()
          .map(|cycle| {
            cycle
              .iter()
              .chain(std::iter::once(&cycle[0]))
              .map(|i| unsorted_types[*i].name().clone())
              .collect()
          })
          .collect()
      })
  }
}

#[derive(Debug, Clone, PartialEq)]
pub enum AbstractType {
  Unit,
  Generic(Arc<str>),
  Type(Type),
  AbstractStruct(Arc<AbstractStruct>),
  AbstractEnum(Arc<AbstractEnum>),
  AbstractArray {
    size: AbstractArraySize,
    inner_type: Box<Self>,
    source_trace: SourceTrace,
  },
}

impl AbstractType {
  /// Whether this parameter type, once concretized, can be compatible
  /// (`TypeState::are_compatible`) with an argument of type `arg`. Only a
  /// type whose concrete form doesn't depend on generics is ruled out: a
  /// struct or enum (compatible only with one of the same name) or a scalar
  /// (compatible only with itself).
  pub(crate) fn may_be_compatible_with(&self, arg: &TypeState) -> bool {
    let matches = |t: &Type| match self {
      AbstractType::AbstractStruct(s) => {
        matches!(t, Type::Struct(t) if t.name == s.name.0)
      }
      AbstractType::AbstractEnum(e) => {
        matches!(t, Type::Enum(t) if t.name == e.name.0)
      }
      AbstractType::Unit => *t == Type::Unit,
      AbstractType::Type(
        scalar @ (Type::Unit | Type::F32 | Type::I32 | Type::U32 | Type::Bool),
      ) => t == scalar,
      _ => true,
    };
    arg.with_dereferenced(|arg| match arg {
      TypeState::Known(t) => matches(t),
      TypeState::OneOf(ts) => ts.iter().any(matches),
      _ => true,
    })
  }
  /// This type as it would be written in easl: `(Pair T f32)`, `[N: T]`.
  pub fn describe(&self) -> String {
    match self {
      AbstractType::Unit => "()".to_string(),
      AbstractType::Generic(name) => name.to_string(),
      AbstractType::Type(t) => TypeDescription::from(t.clone()).to_string(),
      AbstractType::AbstractStruct(s) => {
        let original = original_struct_definition(s);
        describe_abstract_instance(
          &original.name.0,
          &original.generic_args,
          &s.filled_generics,
        )
      }
      AbstractType::AbstractEnum(e) => {
        let original = original_enum_definition(e);
        describe_abstract_instance(
          &original.name.0,
          &original.generic_args,
          &e.filled_generics,
        )
      }
      AbstractType::AbstractArray {
        size, inner_type, ..
      } => match size {
        AbstractArraySize::Unsized => format!("[{}]", inner_type.describe()),
        AbstractArraySize::Literal(n) => {
          format!("[{n}: {}]", inner_type.describe())
        }
        AbstractArraySize::Constant(name)
        | AbstractArraySize::Generic(name) => {
          format!("[{name}: {}]", inner_type.describe())
        }
      },
    }
  }
  /// `Type::for_each_function_signature_mut` over the concrete types within
  /// this type.
  pub(crate) fn for_each_function_signature_mut(
    &mut self,
    visit: &mut impl FnMut(&mut FunctionSignature),
  ) {
    match self {
      AbstractType::Type(t) => t.for_each_function_signature_mut(visit),
      AbstractType::AbstractArray { inner_type, .. } => {
        inner_type.for_each_function_signature_mut(visit)
      }
      AbstractType::Unit
      | AbstractType::Generic(_)
      | AbstractType::AbstractStruct(_)
      | AbstractType::AbstractEnum(_) => {}
    }
  }
  pub(crate) fn track_generic_names(&self, names: &mut Vec<Arc<str>>) {
    match self {
      AbstractType::Generic(name) => names.push(name.clone()),
      AbstractType::AbstractArray { inner_type, .. } => {
        inner_type.track_generic_names(names)
      }
      AbstractType::AbstractStruct(abstract_struct) => {
        for f in abstract_struct.fields.iter() {
          f.field_type.track_generic_names(names);
        }
      }
      _ => {}
    }
  }
  /// Collects the names of *every* generic parameter referenced anywhere
  /// in this type — type generics (`AbstractType::Generic`, and `Skolem`s
  /// inside concrete function/array/struct/enum types) and const generics
  /// (`AbstractArraySize::Generic` and `ConcreteArraySize::Skolem` array
  /// sizes). Unlike `track_generic_names` (type-generics only, for
  /// signature normalization), this is exhaustive so a generic used only
  /// inside a `(Fn ...)` arg, an enum payload, or an array size still
  /// counts as used. Over-collecting is harmless for the unused-generic
  /// check (only a missed name could falsely flag a used generic).
  pub(crate) fn track_all_generic_names(&self, names: &mut Vec<Arc<str>>) {
    match self {
      AbstractType::Generic(name) => names.push(name.clone()),
      AbstractType::AbstractArray {
        size, inner_type, ..
      } => {
        if let AbstractArraySize::Generic(name) = size {
          names.push(name.clone());
        }
        inner_type.track_all_generic_names(names);
      }
      AbstractType::AbstractStruct(abstract_struct) => {
        for f in abstract_struct.fields.iter() {
          f.field_type.track_all_generic_names(names);
        }
      }
      AbstractType::AbstractEnum(abstract_enum) => {
        for v in abstract_enum.variants.iter() {
          v.inner_type.track_all_generic_names(names);
        }
      }
      AbstractType::Type(t) => t.track_skolem_names(names),
      AbstractType::Unit => {}
    }
  }
  pub fn walk_mut<E>(
    &mut self,
    prewalk_handler: &mut impl FnMut(&mut Self) -> Result<bool, E>,
  ) -> Result<(), E> {
    if !prewalk_handler(self)? {
      return Ok(());
    }
    match self {
      AbstractType::AbstractStruct(s) => {
        for field in Arc::make_mut(s).fields.iter_mut() {
          field.field_type.walk_mut(prewalk_handler)?;
        }
      }
      AbstractType::AbstractEnum(e) => {
        for variant in Arc::make_mut(e).variants.iter_mut() {
          variant.inner_type.walk_mut(prewalk_handler)?;
        }
      }
      AbstractType::AbstractArray { inner_type, .. } => {
        inner_type.walk_mut(prewalk_handler)?;
      }
      _ => {}
    }
    Ok(())
  }
  pub(crate) fn fill_generics(
    &self,
    generics: &HashMap<Arc<str>, ExpTypeInfo>,
    generic_constants: &HashMap<Arc<str>, ConstGenericValue>,
    typedefs: &TypeDefs,
    source_trace: &SourceTrace,
  ) -> CompileResult<ExpTypeInfo> {
    Ok(match self {
      AbstractType::Unit => TypeState::Known(Type::Unit).into(),
      AbstractType::Generic(var_name) => generics
        .get(var_name)
        .expect("unrecognized generic name")
        .clone(),
      AbstractType::Type(t) => t.clone().known().into(),
      AbstractType::AbstractStruct(s) => {
        Type::Struct(AbstractStruct::fill_generics(
          s.clone(),
          generics,
          generic_constants,
          typedefs,
          source_trace,
        )?)
        .known()
        .into()
      }
      AbstractType::AbstractEnum(e) => Type::Enum(AbstractEnum::fill_generics(
        e.clone(),
        generics,
        generic_constants,
        typedefs,
        source_trace,
      )?)
      .known()
      .into(),
      AbstractType::AbstractArray {
        size, inner_type, ..
      } => Type::Array(
        Some(size.fill_generics(generic_constants)),
        inner_type
          .fill_generics(generics, generic_constants, typedefs, source_trace)?
          .into(),
      )
      .known()
      .into(),
    })
  }
  pub(crate) fn concretize(
    &self,
    skolems: &Vec<(Arc<str>, Vec<TypeConstraint>)>,
    typedefs: &TypeDefs,
    source_trace: SourceTrace,
  ) -> CompileResult<Type> {
    match self {
      AbstractType::Unit => Ok(Type::Unit),
      AbstractType::Generic(name) => {
        if let Some(constraints) =
          skolems.iter().find_map(|(skolem_name, constraints)| {
            (skolem_name == name).then(|| constraints.clone())
          })
        {
          Ok(Type::Skolem(Arc::clone(name), constraints))
        } else {
          err(UnrecognizedGeneric(name.to_string()), source_trace)
        }
      }
      AbstractType::AbstractStruct(s) => Ok(Type::Struct(
        AbstractStruct::concretize(s.clone(), typedefs, skolems, source_trace)?,
      )),
      AbstractType::AbstractEnum(e) => Ok(Type::Enum(
        AbstractEnum::concretize(e.clone(), typedefs, skolems, source_trace)?,
      )),
      AbstractType::Type(t) => Ok(t.clone()),
      AbstractType::AbstractArray {
        size, inner_type, ..
      } => Ok(Type::Array(
        Some(size.concretize(skolems)),
        Box::new(
          inner_type
            .concretize(skolems, typedefs, source_trace)?
            .known()
            .into(),
        ),
      )),
    }
  }
  /// An array type: concrete when its size and element type both are,
  /// otherwise abstract until its generics are filled (like a generic
  /// struct).
  pub fn array(
    size: AbstractArraySize,
    inner_type: AbstractType,
    source_trace: SourceTrace,
  ) -> Self {
    match (size.concrete(), inner_type) {
      (Some(size), AbstractType::Type(inner_type)) => AbstractType::Type(
        Type::Array(Some(size), Box::new(inner_type.known().into())),
      ),
      (_, inner_type) => AbstractType::AbstractArray {
        size,
        inner_type: Box::new(inner_type),
        source_trace,
      },
    }
  }
  pub(crate) fn fill_abstract_generics(
    self,
    generics: &HashMap<Arc<str>, AbstractType>,
  ) -> Self {
    match self {
      AbstractType::Unit => AbstractType::Unit,
      AbstractType::Generic(var_name) => generics
        .iter()
        .find_map(|(name, t)| (*name == var_name).then(|| t))
        .expect("unrecognized generic name in struct")
        .clone(),
      AbstractType::Type(t) => AbstractType::Type(t),
      AbstractType::AbstractStruct(s) => {
        AbstractType::AbstractStruct(Arc::new(
          (*s)
            .clone()
            .partially_fill_abstract_generics(generics.clone()),
        ))
      }
      AbstractType::AbstractEnum(e) => AbstractType::AbstractEnum(Arc::new(
        (*e)
          .clone()
          .partially_fill_abstract_generics(generics.clone()),
      )),
      AbstractType::AbstractArray {
        size,
        inner_type,
        source_trace,
      } => AbstractType::array(
        size,
        inner_type.fill_abstract_generics(generics),
        source_trace,
      ),
    }
  }
  pub(crate) fn fill_const_generics(
    self,
    bindings: &HashMap<Arc<str>, u32>,
  ) -> Self {
    match self {
      AbstractType::AbstractArray {
        size,
        inner_type,
        source_trace,
      } => {
        let inner = inner_type.fill_const_generics(bindings);
        let size = match size {
          AbstractArraySize::Generic(name) if bindings.contains_key(&name) => {
            AbstractArraySize::Literal(bindings[&name])
          }
          size => size,
        };
        AbstractType::array(size, inner, source_trace)
      }
      AbstractType::AbstractStruct(s) => {
        let mut s = Arc::unwrap_or_clone(s);
        for f in s.fields.iter_mut() {
          take(&mut f.field_type, |t| t.fill_const_generics(bindings))
        }
        AbstractType::AbstractStruct(Arc::new(s))
      }
      AbstractType::AbstractEnum(e) => {
        let mut e = Arc::unwrap_or_clone(e);
        for v in e.variants.iter_mut() {
          take(&mut v.inner_type, |t| t.fill_const_generics(bindings));
        }
        AbstractType::AbstractEnum(Arc::new(e))
      }
      other => other,
    }
  }
  pub fn compile(
    self,
    typedefs: &TypeDefs,
    names: &mut NameContext,
    source_trace: &SourceTrace,
    target: CompilerTarget,
  ) -> CompileResult<String> {
    Ok(match self {
      AbstractType::Unit => {
        return Err(CompileError::new(
          CompileErrorKind::TriedToCompileUnit,
          source_trace.clone(),
        ));
      }
      AbstractType::Generic(_) => {
        panic!("attempted to compile generic struct field")
      }
      AbstractType::Type(t) => t.monomorphized_name(names, target),
      AbstractType::AbstractStruct(t) => {
        let concrete = AbstractStruct::concretize(
          t,
          typedefs,
          &vec![],
          source_trace.clone(),
        )?;
        Type::Struct(concrete).monomorphized_name(names, target)
      }
      AbstractType::AbstractEnum(e) => {
        let concrete =
          AbstractEnum::concretize(e, typedefs, &vec![], source_trace.clone())?;
        Type::Enum(concrete).monomorphized_name(names, target)
      }
      AbstractType::AbstractArray {
        size, inner_type, ..
      } => {
        let size_str = size.compile_type();
        let inner =
          inner_type.compile(typedefs, names, source_trace, target)?;
        if size_str.is_empty() {
          format!("array<{inner}>")
        } else {
          format!("array<{inner}, {size_str}>")
        }
      }
    })
  }
  pub fn from_easl_tree(
    tree: EaslTree,
    typedefs: &TypeDefs,
    skolems: &Vec<(Arc<str>, Vec<TypeConstraint>)>,
  ) -> CompileResult<Self> {
    match tree {
      EaslTree::Leaf(position, leaf) => {
        let leaf_rc: Arc<str> = leaf.into();
        Ok(
          if skolems.iter().find(|(name, _)| *name == leaf_rc).is_some() {
            AbstractType::Generic(leaf_rc)
          } else {
            AbstractType::Type(Type::from_name(
              leaf_rc,
              position.clone(),
              typedefs,
              skolems,
            )?)
          },
        )
      }
      EaslTree::Inner(
        (position, EncloserOrOperator::Encloser(Encloser::Parens)),
        children,
      ) => {
        if children.is_empty() {
          return Ok(Self::Unit);
        }
        let mut children_iter = children.iter();
        let generic_struct_name =
          if let Some(EaslTree::Leaf(_, leaf)) = children_iter.next() {
            leaf
          } else {
            return err(InvalidTypeName, position.into());
          };
        if generic_struct_name.as_str() == "Fn" {
          Ok(AbstractType::Type(Type::from_easl_tree(
            EaslTree::Inner(
              (position, EncloserOrOperator::Encloser(Encloser::Parens)),
              children,
            ),
            typedefs,
            skolems,
          )?))
        } else {
          let mut children_iter = children.into_iter();
          let generic_type_name =
            if let EaslTree::Leaf(_, leaf) = children_iter.next().unwrap() {
              leaf
            } else {
              unreachable!()
            };
          match (
            typedefs
              .structs
              .iter()
              .find(|s| &*s.name.0 == generic_type_name.as_str()),
            typedefs
              .enums
              .iter()
              .find(|e| &*e.name.0 == generic_type_name.as_str()),
          ) {
            (Some(generic_struct), None) => {
              let (type_args, const_args) = parse_type_and_const_generic_args(
                children_iter,
                &generic_struct.generic_args,
                typedefs,
                skolems,
                &position,
              )?;
              let mut s =
                generic_struct.clone().fill_abstract_generics(type_args);
              if !const_args.is_empty() {
                s = s.fill_const_generics(&const_args);
              }
              Ok(AbstractType::AbstractStruct(Arc::new(s)))
            }
            (None, Some(generic_enum)) => {
              let (type_args, const_args) = parse_type_and_const_generic_args(
                children_iter,
                &generic_enum.generic_args,
                typedefs,
                skolems,
                &position,
              )?;
              let mut e =
                generic_enum.clone().fill_abstract_generics(type_args);
              if !const_args.is_empty() {
                e = e.fill_const_generics(&const_args);
              }
              Ok(AbstractType::AbstractEnum(Arc::new(e)))
            }
            (None, None) => {
              return Err(CompileError::new(
                NoTypeNamed(generic_type_name.clone().into()),
                position.into(),
              ));
            }
            (Some(_), Some(_)) => panic!("duplicate type name encountered"),
          }
        }
      }
      EaslTree::Inner(
        (position, EncloserOrOperator::Encloser(Encloser::Square)),
        array_children,
      ) => {
        let source_trace: SourceTrace = position.into();
        let (size, inner_tree) =
          split_array_type_tree(array_children, source_trace.clone(), skolems)?;
        let inner_type =
          AbstractType::from_easl_tree(inner_tree, typedefs, skolems)?;
        let size = match size {
          ConcreteArraySize::Literal(n) => AbstractArraySize::Literal(n),
          ConcreteArraySize::Constant(name) => {
            AbstractArraySize::Constant(name)
          }
          ConcreteArraySize::Skolem(name) => AbstractArraySize::Generic(name),
          ConcreteArraySize::Unsized => AbstractArraySize::Unsized,
          ConcreteArraySize::UnificationVariable(_) => {
            unreachable!("a parsed array size is never a unification variable")
          }
        };
        Ok(AbstractType::array(size, inner_type, source_trace))
      }
      _ => err(InvalidStructFieldType, tree.position().clone().into()),
    }
  }
  pub(crate) fn extract_generic_bindings(
    &self,
    concrete_type: &Type,
    type_bindings: &mut HashMap<Arc<str>, Type>,
    constant_bindings: &mut HashMap<Arc<str>, u32>,
  ) {
    match self {
      AbstractType::Generic(generic) => {
        type_bindings.insert(generic.clone(), concrete_type.clone());
      }
      AbstractType::AbstractStruct(abstract_struct) => {
        if let Type::Struct(s) = concrete_type {
          abstract_struct.extract_generic_bindings(
            s,
            type_bindings,
            constant_bindings,
          );
        } else {
          panic!("incompatible types in extract_generic_bindings")
        }
      }
      AbstractType::AbstractEnum(abstract_enum) => {
        if let Type::Enum(e) = concrete_type {
          abstract_enum.extract_generic_bindings(
            e,
            type_bindings,
            constant_bindings,
          );
        } else {
          panic!("incompatible types in extract_generic_bindings")
        }
      }
      AbstractType::AbstractArray {
        size, inner_type, ..
      } => {
        if let Type::Array(Some(concrete_size), inner) = concrete_type {
          if let AbstractArraySize::Generic(name) = size
            && let Some(lit) = concrete_size.as_literal()
          {
            constant_bindings.insert(name.clone(), lit);
          }
          inner_type.extract_generic_bindings(
            &inner.unwrap_known(),
            type_bindings,
            constant_bindings,
          );
        } else {
          panic!(
            "incompatible types in extract_generic_bindings: expected Array"
          )
        }
      }
      AbstractType::Type(t) => {
        t.extract_skolem_bindings(
          concrete_type,
          type_bindings,
          constant_bindings,
        );
      }
      AbstractType::Unit => {}
    }
  }
  /// Substitutes the generics bound in `bindings` wherever they appear as
  /// skolems inside a concrete type (a generic nested in a function type,
  /// say). Skolems without a binding are left alone.
  pub(crate) fn replace_bound_skolems(
    &mut self,
    bindings: &HashMap<Arc<str>, Type>,
  ) {
    if let AbstractType::Type(t) = self {
      let mut skolems = vec![];
      t.track_skolem_names(&mut skolems);
      if !skolems.is_empty() && skolems.iter().all(|n| bindings.contains_key(n))
      {
        t.replace_skolems(bindings);
      }
    }
  }
  pub(crate) fn rename_generic(self, old_name: &str, new_name: &str) -> Self {
    match self {
      AbstractType::Generic(name) => {
        AbstractType::Generic(if &*name == old_name {
          new_name.into()
        } else {
          name
        })
      }
      AbstractType::AbstractStruct(s) => {
        let mut s = Arc::unwrap_or_clone(s);
        s.generic_args = s
          .generic_args
          .into_iter()
          .map(|(name, arg, source)| {
            (
              if &*name == old_name {
                new_name.into()
              } else {
                name
              },
              arg,
              source,
            )
          })
          .collect();
        s.fields = s
          .fields
          .into_iter()
          .map(|mut f| {
            f.field_type = f.field_type.rename_generic(old_name, new_name);
            f
          })
          .collect();
        AbstractType::AbstractStruct(Arc::new(s))
      }
      other => other,
    }
  }
  pub(crate) fn flat_data_size_in_u32s(
    &self,
    source_trace: &SourceTrace,
  ) -> CompileResult<usize> {
    Ok(match self {
      AbstractType::Unit => 0,
      AbstractType::Generic(_) => panic!(
        "encountered Generic while calculating flat_data_size_in_u32s, this should \
        never happen"
      ),
      AbstractType::Type(t) => t.flat_data_size_in_u32s(source_trace)?,
      AbstractType::AbstractStruct(s) => s
        .fields
        .iter()
        .map(|f| f.field_type.flat_data_size_in_u32s(source_trace))
        .collect::<CompileResult<Vec<usize>>>()?
        .into_iter()
        .sum::<usize>(),
      AbstractType::AbstractEnum(e) => {
        // The GPU/C backing struct always carries a discriminant word (see the
        // `Type::Enum` arm of `Type::flat_data_size_in_u32s`), so the flat
        // layout always includes it — even for a single-variant enum.
        let discriminant = if e.variants.is_empty() { 0 } else { 1 };
        e.inner_flat_data_size_in_u32s()? + discriminant
      }
      AbstractType::AbstractArray {
        size,
        inner_type,
        source_trace,
      } => {
        inner_type.flat_data_size_in_u32s(source_trace)?
          * match size {
            AbstractArraySize::Literal(x) => *x as usize,
            _ => {
              return Err(CompileError::new(
                CompileErrorKind::CantCalculateSize,
                source_trace.clone(),
              ));
            }
          }
      }
    })
  }
  pub(crate) fn is_vec4f(&self) -> bool {
    match self {
      AbstractType::Type(t) => t.is_vec4f(),
      AbstractType::AbstractStruct(s) => s.is_vec4f(),
      _ => false,
    }
  }
  pub(crate) fn is_unitlike(&self, names: &mut NameContext) -> bool {
    match self {
      AbstractType::Unit => true,
      AbstractType::Generic(_) => false,
      AbstractType::Type(t) => t.is_unitlike(names),
      AbstractType::AbstractStruct(abstract_struct) => {
        !abstract_struct.opaque
          && !abstract_struct
            .fields
            .iter()
            .any(|f| !f.field_type.is_unitlike(names))
      }
      AbstractType::AbstractEnum(abstract_enum) => {
        if abstract_enum.variants.len() <= 1 {
          abstract_enum
            .variants
            .get(0)
            .map(|v| v.inner_type.is_unitlike(names))
            .unwrap_or(true)
        } else {
          false
        }
      }
      AbstractType::AbstractArray {
        size, inner_type, ..
      } => {
        inner_type.is_unitlike(names)
          || match size {
            AbstractArraySize::Literal(s) => *s == 0,
            _ => false,
          }
      }
    }
  }
}

/// The values of the `def`s array sizes can name (see
/// `Program::inline_def_array_sizes`), and the `def`s found named as sizes
/// whose values aren't constant integers.
pub(crate) struct ArraySizeConstants {
  pub values: HashMap<Arc<str>, u32>,
  /// The `def`s with no constant integer value.
  pub invalid: HashSet<Arc<str>>,
  /// The invalid `def`s named as array sizes.
  pub(crate) named_invalid: RefCell<HashSet<Arc<str>>>,
}

impl ArraySizeConstants {
  /// The size `name` stands for, noting a `def` that has none.
  pub fn resolve(&self, name: &Arc<str>) -> Option<u32> {
    if self.invalid.contains(name) {
      self.named_invalid.borrow_mut().insert(name.clone());
    }
    self.values.get(name).copied()
  }
}

#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub enum AbstractArraySize {
  Literal(u32),
  Constant(Arc<str>),
  Generic(Arc<str>),
  Unsized,
}

#[derive(Debug, Clone, PartialEq)]
pub enum ConcreteArraySize {
  Literal(u32),
  Constant(Arc<str>),
  Skolem(Arc<str>),
  UnificationVariable(ConstGenericValue),
  Unsized,
}

impl AbstractArraySize {
  /// This size as a concrete one, unless it's still generic.
  pub(crate) fn concrete(&self) -> Option<ConcreteArraySize> {
    match self {
      AbstractArraySize::Literal(n) => Some(ConcreteArraySize::Literal(*n)),
      AbstractArraySize::Constant(name) => {
        Some(ConcreteArraySize::Constant(name.clone()))
      }
      AbstractArraySize::Unsized => Some(ConcreteArraySize::Unsized),
      AbstractArraySize::Generic(_) => None,
    }
  }
  pub(crate) fn compile_type(&self) -> String {
    match self {
      AbstractArraySize::Literal(size) => format!("{size}"),
      AbstractArraySize::Constant(name) => {
        compile_word(format!("{name}").into())
      }
      AbstractArraySize::Unsized => String::new(),
      AbstractArraySize::Generic(_) => {
        panic!(
          "compiling AbstractArraySize generic, this should have been replaced"
        )
      }
    }
  }
  pub(crate) fn fill_generics(
    &self,
    generics: &HashMap<Arc<str>, ConstGenericValue>,
  ) -> ConcreteArraySize {
    match self {
      AbstractArraySize::Literal(x) => ConcreteArraySize::Literal(*x),
      AbstractArraySize::Unsized => ConcreteArraySize::Unsized,
      AbstractArraySize::Constant(x) => ConcreteArraySize::Constant(x.clone()),
      AbstractArraySize::Generic(x) => ConcreteArraySize::UnificationVariable(
        generics
          .get(x)
          .expect("unrecognized generic constant name")
          .clone(),
      ),
    }
  }
  pub(crate) fn concretize(
    &self,
    skolems: &Vec<(Arc<str>, Vec<TypeConstraint>)>,
  ) -> ConcreteArraySize {
    match self {
      AbstractArraySize::Literal(value) => ConcreteArraySize::Literal(*value),
      AbstractArraySize::Unsized => ConcreteArraySize::Unsized,
      AbstractArraySize::Constant(name) => {
        ConcreteArraySize::Constant(name.clone())
      }
      AbstractArraySize::Generic(name) => {
        if skolems
          .iter()
          .find(|(skolem_name, _)| *skolem_name == *name)
          .is_some()
        {
          ConcreteArraySize::Skolem(name.clone())
        } else {
          panic!("unrecognized generic constant name")
        }
      }
    }
  }
}

impl ConcreteArraySize {
  pub(crate) fn as_literal(&self) -> Option<u32> {
    match self {
      ConcreteArraySize::Literal(n) => Some(*n),
      ConcreteArraySize::UnificationVariable(v) => {
        match &*v.value.read().unwrap() {
          Some(ConstGenericResolution::Literal(n)) => Some(*n),
          _ => None,
        }
      }
      _ => None,
    }
  }
  pub(crate) fn compile_type(&self) -> String {
    match self {
      ConcreteArraySize::Literal(size) => format!("{size}"),
      ConcreteArraySize::Constant(name) => {
        compile_word(format!("{name}").into())
      }
      ConcreteArraySize::Unsized => String::new(),
      ConcreteArraySize::UnificationVariable(value) => {
        let guard = value.value.read().unwrap();
        match &*guard {
          Some(ConstGenericResolution::Literal(n)) => format!("{n}"),
          Some(ConstGenericResolution::Skolem(_)) => {
            panic!(
              "compiling UnificationVariable resolved to skolem, \
              this should have been replaced"
            )
          }
          None => {
            panic!("ConcreteArraySize unification var wasn't unified")
          }
        }
      }
      ConcreteArraySize::Skolem(_) => {
        panic!(
          "compiling ConcreteArraySize skolem, this should have been replaced"
        )
      }
    }
  }
  pub(crate) fn constrain(
    &mut self,
    other: &Self,
    source_trace: &SourceTrace,
  ) -> CompileResult<bool> {
    match (&self, other) {
      (ConcreteArraySize::Literal(a), ConcreteArraySize::Literal(b)) => {
        if a == b {
          Ok(false)
        } else {
          err(
            IncompatibleArraySize(self.clone().into(), other.clone().into()),
            source_trace.clone(),
          )
        }
      }
      (ConcreteArraySize::Constant(a), ConcreteArraySize::Constant(b)) => {
        if a == b {
          Ok(false)
        } else {
          err(
            IncompatibleArraySize(self.clone().into(), other.clone().into()),
            source_trace.clone(),
          )
        }
      }
      (ConcreteArraySize::Skolem(a), ConcreteArraySize::Skolem(b)) => {
        if a == b {
          Ok(false)
        } else {
          err(
            IncompatibleArraySize(self.clone().into(), other.clone().into()),
            source_trace.clone(),
          )
        }
      }
      (ConcreteArraySize::Unsized, ConcreteArraySize::Unsized) => Ok(false),
      (
        ConcreteArraySize::UnificationVariable(var),
        ConcreteArraySize::Literal(value),
      )
      | (
        ConcreteArraySize::Literal(value),
        ConcreteArraySize::UnificationVariable(var),
      ) => {
        let mut unification_value = var.value.write().unwrap();
        match &*unification_value {
          Some(ConstGenericResolution::Literal(existing)) => {
            if existing == value {
              Ok(false)
            } else {
              err(
                IncompatibleArraySize(
                  self.clone().into(),
                  other.clone().into(),
                ),
                source_trace.clone(),
              )
            }
          }
          Some(ConstGenericResolution::Skolem(_)) => Ok(false),
          None => {
            *unification_value = Some(ConstGenericResolution::Literal(*value));
            Ok(true)
          }
        }
      }
      (
        ConcreteArraySize::UnificationVariable(var),
        ConcreteArraySize::Skolem(name),
      )
      | (
        ConcreteArraySize::Skolem(name),
        ConcreteArraySize::UnificationVariable(var),
      ) => {
        let mut unification_value = var.value.write().unwrap();
        match &*unification_value {
          Some(_) => Ok(false),
          None => {
            *unification_value =
              Some(ConstGenericResolution::Skolem(name.clone()));
            Ok(true)
          }
        }
      }
      (
        ConcreteArraySize::UnificationVariable(a),
        ConcreteArraySize::UnificationVariable(b),
      ) => {
        if Arc::ptr_eq(&a.value, &b.value) {
          return Ok(false);
        }
        let a_resolution = a.value.read().unwrap().clone();
        let b_resolution = b.value.read().unwrap().clone();
        match (a_resolution, b_resolution) {
          (Some(a_resolution), Some(b_resolution)) => {
            if a_resolution == b_resolution {
              Ok(false)
            } else {
              err(
                IncompatibleArraySize(
                  self.clone().into(),
                  other.clone().into(),
                ),
                source_trace.clone(),
              )
            }
          }
          (Some(resolution), None) => {
            *b.value.write().unwrap() = Some(resolution);
            Ok(true)
          }
          (None, Some(resolution)) => {
            *a.value.write().unwrap() = Some(resolution);
            Ok(true)
          }
          (None, None) => Ok(false),
        }
      }
      (ConcreteArraySize::UnificationVariable(_), _)
      | (_, ConcreteArraySize::UnificationVariable(_)) => Ok(false),
      _ => err(
        IncompatibleArraySize(self.clone().into(), other.clone().into()),
        source_trace.clone(),
      ),
    }
  }
  pub(crate) fn are_compatible(a: &Self, b: &Self) -> bool {
    match (a, b) {
      (ConcreteArraySize::Literal(a), ConcreteArraySize::Literal(b)) => a == b,
      (ConcreteArraySize::Constant(a), ConcreteArraySize::Constant(b)) => {
        a == b
      }
      (ConcreteArraySize::Skolem(a), ConcreteArraySize::Skolem(b)) => a == b,
      (ConcreteArraySize::Unsized, ConcreteArraySize::Unsized) => true,
      (ConcreteArraySize::UnificationVariable(u), other)
      | (other, ConcreteArraySize::UnificationVariable(u)) => match other {
        ConcreteArraySize::Literal(x) => match &*u.value.read().unwrap() {
          Some(ConstGenericResolution::Literal(u_value)) => u_value == x,
          _ => true,
        },
        ConcreteArraySize::UnificationVariable(other_u) => {
          match (&*u.value.read().unwrap(), &*other_u.value.read().unwrap()) {
            (Some(a), Some(b)) => a == b,
            _ => true,
          }
        }
        ConcreteArraySize::Skolem(_) => true,
        _ => false,
      },
      _ => false,
    }
  }
}

/// Parse an array-size token that may carry a `u` or `i` numeric suffix
/// (e.g. `"3u"`, `"16i"`) into a `ConcreteArraySize`. Suffixed literals are
/// treated identically to their bare counterparts; an unparseable token is
/// returned as a `Constant` (named-constant reference).
fn parse_array_size(
  num_str: &str,
  skolems: &Vec<(Arc<str>, Vec<TypeConstraint>)>,
) -> ConcreteArraySize {
  if let Ok(n) = num_str
    .trim_end_matches(|c| c == 'u' || c == 'i')
    .parse::<u32>()
  {
    ConcreteArraySize::Literal(n)
  } else if skolems.iter().any(|(name, _)| &**name == num_str) {
    ConcreteArraySize::Skolem(num_str.into())
  } else {
    ConcreteArraySize::Constant(num_str.into())
  }
}

/// Splits the contents of an array type's `[...]` into its size and its
/// element type's tree: `[N: T]` or, runtime-sized, `[T]`.
fn split_array_type_tree(
  array_children: Vec<EaslTree>,
  source_trace: SourceTrace,
  skolems: &Vec<(Arc<str>, Vec<TypeConstraint>)>,
) -> CompileResult<(ConcreteArraySize, EaslTree)> {
  if array_children.len() != 1 {
    return err(InvalidArraySignature, source_trace);
  }
  let child = array_children.into_iter().next().unwrap();
  match child {
    EaslTree::Inner(
      (position, EncloserOrOperator::Operator(Operator::TypeAscription)),
      mut type_annotation_children,
    ) => {
      if let EaslTree::Leaf(_, num_str) = type_annotation_children.remove(0) {
        Ok((
          parse_array_size(&num_str, skolems),
          type_annotation_children.remove(0),
        ))
      } else {
        err(InvalidArraySignature, position.into())
      }
    }
    other => Ok((ConcreteArraySize::Unsized, other)),
  }
}

fn parse_array_type_tree(
  array_children: Vec<EaslTree>,
  source_trace: SourceTrace,
  typedefs: &TypeDefs,
  skolems: &Vec<(Arc<str>, Vec<TypeConstraint>)>,
) -> CompileResult<Type> {
  let (size, inner_tree) =
    split_array_type_tree(array_children, source_trace, skolems)?;
  let inner_type = Type::from_easl_tree(inner_tree, typedefs, skolems)?;
  Ok(Type::Array(Some(size), Box::new(inner_type.known().into())))
}

/// A const generic argument written in a type: a `u32` literal, or a
/// const generic in scope.
fn parse_const_generic_arg(
  tree: EaslTree,
  skolems: &Vec<(Arc<str>, Vec<TypeConstraint>)>,
) -> CompileResult<ConstGenericResolution> {
  let EaslTree::Leaf(position, leaf) = tree else {
    return err(InvalidTypeName, tree.position().clone().into());
  };
  if let Ok(n) = leaf
    .trim_end_matches(|c: char| c == 'u' || c == 'i')
    .parse::<u32>()
  {
    Ok(ConstGenericResolution::Literal(n))
  } else if skolems.iter().any(|(name, _)| **name == *leaf) {
    Ok(ConstGenericResolution::Skolem(leaf.as_str().into()))
  } else {
    err(UnrecognizedTypeName(leaf.to_string()), position.into())
  }
}

fn parse_type_and_const_generic_args(
  children_iter: impl Iterator<Item = EaslTree>,
  generic_arg_defs: &[(Arc<str>, GenericArgument, SourceTrace)],
  typedefs: &TypeDefs,
  skolems: &Vec<(Arc<str>, Vec<TypeConstraint>)>,
  position: &DocumentPosition,
) -> CompileResult<(Vec<AbstractType>, HashMap<Arc<str>, u32>)> {
  let mut type_args = vec![];
  let mut const_args = HashMap::new();
  for (subtree, (name, generic_arg, _)) in
    children_iter.zip(generic_arg_defs.iter())
  {
    match generic_arg {
      GenericArgument::Type(_) => {
        type_args
          .push(AbstractType::from_easl_tree(subtree, typedefs, skolems)?);
      }
      GenericArgument::Constant => {
        if let EaslTree::Leaf(pos, value_str) = &subtree {
          if let Ok(n) = value_str
            .trim_end_matches(|c: char| c == 'u' || c == 'i')
            .parse::<u32>()
          {
            const_args.insert(name.clone(), n);
          } else if skolems.iter().any(|(s, _)| **s == **value_str) {
            // Skolem forwarding — leave unfilled, monomorphization handles it later
          } else {
            return err(
              UnrecognizedTypeName(value_str.to_string()),
              pos.clone().into(),
            );
          }
        } else {
          return err(InvalidTypeName, position.clone().into());
        }
      }
    }
  }
  Ok((type_args, const_args))
}

#[derive(Debug, Clone, PartialEq)]
pub enum ConstGenericResolution {
  Literal(u32),
  Skolem(Arc<str>),
}

#[derive(Debug, Clone)]
pub struct ConstGenericValue {
  pub(crate) value: Arc<RwLock<Option<ConstGenericResolution>>>,
}
impl PartialEq for ConstGenericValue {
  fn eq(&self, other: &Self) -> bool {
    *self.value.read().unwrap() == *other.value.read().unwrap()
  }
}

impl ConstGenericValue {
  pub fn fresh() -> Self {
    Self {
      value: Arc::new(RwLock::new(None)),
    }
  }
  pub fn resolved(resolution: ConstGenericResolution) -> Self {
    Self {
      value: Arc::new(RwLock::new(Some(resolution))),
    }
  }
}

impl ConcreteArraySize {
  /// Whether this size is settled enough to compile against: everything
  /// except an unification variable whose cell is still empty. An
  /// unresolved cell must count as not-fully-known, so incomplete
  /// inference surfaces as `CouldntInferTypes` rather than reaching a
  /// backend as an unsizable type.
  pub(crate) fn is_resolved(&self) -> bool {
    match self {
      ConcreteArraySize::UnificationVariable(var) => {
        var.value.read().unwrap().is_some()
      }
      _ => true,
    }
  }
}

#[derive(Debug, Clone, PartialEq)]
pub enum Type {
  Unit,
  F32,
  I32,
  U32,
  Bool,
  String,
  Struct(Struct),
  Enum(Enum),
  Function(Box<FunctionSignature>),
  /// A function VALUE whose identity isn't statically known: a function
  /// stored in an array / struct field / enum payload / global, merged by an
  /// `if`/`match`, or held in a `@var`. Introduced right after type inference
  /// by `box_function_values` (so the higher-order-inlining machinery, which
  /// requires every `Function` to carry one static ancestor, treats these as
  /// opaque data), and eliminated by `defunctionalize_boxed_functions`, which
  /// lowers each occurrence to its per-usage representation (unit, a closure
  /// scope struct, or a tagged-union enum). The signature's ancestor is always
  /// `None`. No backend ever sees this variant.
  BoxedFunction(Box<FunctionSignature>),
  Skolem(Arc<str>, Vec<TypeConstraint>),
  Array(Option<ConcreteArraySize>, Box<ExpTypeInfo>),
}
/// Type names built into the language rather than defined as builtin
/// structs or enums: the primitives `Type::from_name` recognizes, and `Fn`.
pub const PRIMITIVE_TYPE_NAMES: &[&str] = &[
  "None", "F32", "f32", "I32", "i32", "U32", "u32", "Bool", "bool", "String",
  "Fn",
];

impl Type {
  /// The `size`-component vector of `element` (`vec3f` for 3 and `f32`).
  pub(crate) fn vector_of(size: usize, element: Type) -> Type {
    Type::Struct(
      AbstractStruct::fill_generics_ordered(
        get_builtin_struct(&format!("vec{size}")).into(),
        vec![GenericArgumentValue::Type(element.known().into())],
        &TypeDefs::empty(),
        SourceTrace::empty(),
      )
      .unwrap(),
    )
  }
  /// Calls `visit` on every function signature within this type: a function
  /// type's own, and those nested in its parameter and return types, struct
  /// fields, enum payloads, and array elements.
  pub(crate) fn for_each_function_signature_mut(
    &mut self,
    visit: &mut impl FnMut(&mut FunctionSignature),
  ) {
    match self {
      Type::Function(signature) | Type::BoxedFunction(signature) => {
        visit(signature);
        for (arg, _) in signature.args.iter_mut() {
          arg.var_type.kind.for_each_function_signature_mut(visit);
        }
        signature
          .return_type
          .kind
          .for_each_function_signature_mut(visit);
      }
      Type::Struct(s) => {
        for field in s.fields.iter_mut() {
          field.field_type.kind.for_each_function_signature_mut(visit);
        }
      }
      Type::Enum(e) => {
        for variant in e.variants.iter_mut() {
          variant
            .inner_type
            .kind
            .for_each_function_signature_mut(visit);
        }
      }
      Type::Array(_, inner) => {
        inner.kind.for_each_function_signature_mut(visit)
      }
      Type::Unit
      | Type::F32
      | Type::I32
      | Type::U32
      | Type::Bool
      | Type::String
      | Type::Skolem(_, _) => {}
    }
  }
  pub(crate) fn c_printf_statements(
    &self,
    arg_str: &str,
    names: &mut NameContext,
    target: CompilerTarget,
  ) -> String {
    match self {
      Type::Unit => format!("\nprintf(\"()\");"),
      Type::F32 => format!("\nprint_f32({arg_str});"),
      Type::I32 => format!("\nprintf(\"%di\", {arg_str});"),
      Type::U32 => format!("\nprintf(\"%uu\", {arg_str});"),
      Type::Bool => format!("\nprintf(\"%s\", {arg_str});"),
      Type::String => format!("\nprintf(\"\\\"%s\\\"\", {arg_str});"),
      Type::Struct(s) => {
        let mut output = format!("\nprintf(\"({}\");", s.name);
        for f in s.fields.iter() {
          output += "\nprintf(\" \");";
          let sub_arg_str = arg_str.to_string() + "." + &f.name;
          output += &f.field_type.unwrap_known().c_printf_statements(
            &sub_arg_str,
            names,
            target,
          );
        }
        output += "\nprintf(\")\");";
        output
      }
      Type::Enum(_) => todo!(),
      Type::Function(_) | Type::BoxedFunction(_) => format!("<fn>"),
      Type::Array(_, _) => todo!(),
      Type::Skolem(_, _) => panic!(),
    }
  }
  pub(crate) fn is_sampler(&self) -> bool {
    matches!(self, Type::Struct(s) if &*s.name == "Sampler")
  }
  /// Whether this type is, or contains, an `Atomic`.
  pub(crate) fn involves_atomic(&self) -> bool {
    match self {
      Type::Struct(s) => {
        &*s.name == "Atomic"
          || s
            .fields
            .iter()
            .any(|f| f.field_type.unwrap_known().involves_atomic())
      }
      Type::Array(_, inner) => inner.unwrap_known().involves_atomic(),
      _ => false,
    }
  }
  /// Whether this type holds a texture or sampler inside it (as an array
  /// element, struct field, or enum payload) rather than being one.
  pub(crate) fn nests_texture_or_sampler(&self) -> bool {
    match self {
      Type::Struct(s) if matches!(&*s.name, "Texture2D" | "Sampler") => false,
      _ => self.involves_texture_or_sampler(),
    }
  }
  /// Whether this type is, or contains, a texture or sampler.
  pub(crate) fn involves_texture_or_sampler(&self) -> bool {
    match self {
      Type::Struct(s) => {
        matches!(&*s.name, "Texture2D" | "Sampler")
          || s
            .fields
            .iter()
            .any(|f| f.field_type.unwrap_known().involves_texture_or_sampler())
      }
      Type::Enum(e) => e
        .variants
        .iter()
        .any(|v| v.inner_type.unwrap_known().involves_texture_or_sampler()),
      Type::Array(_, inner) => {
        inner.unwrap_known().involves_texture_or_sampler()
      }
      _ => false,
    }
  }
  pub(crate) fn is_constructible(&self) -> bool {
    match self {
      Type::F32 | Type::I32 | Type::U32 | Type::Bool => true,
      Type::Struct(s) => match &*s.name {
        "Atomic" | "Texture2D" | "Sampler" => false,
        _ => s
          .fields
          .iter()
          .all(|f| f.field_type.unwrap_known().is_constructible()),
      },
      Type::Enum(e) => e
        .variants
        .iter()
        .all(|v| v.inner_type.unwrap_known().is_constructible()),
      Type::Array(size, inner) => {
        size.is_some() && inner.unwrap_known().is_constructible()
      }
      Type::Unit
      | Type::Function(_)
      | Type::BoxedFunction(_)
      | Type::String
      | Type::Skolem(_, _) => true,
    }
  }
  pub fn tag(&self) -> &str {
    match self {
      Type::Unit => "Unit",
      Type::F32 => "F32",
      Type::I32 => "I32",
      Type::U32 => "U32",
      Type::Bool => "Bool",
      Type::String => "String",
      Type::Struct(_) => "Struct",
      Type::Enum(_) => "Enum",
      Type::Function(_) => "Function",
      Type::BoxedFunction(_) => "BoxedFunction",
      Type::Skolem(_, _) => "Skolem",
      Type::Array(_, _) => "Array",
    }
  }
  /// Whether values of this type hold no data (they're unitlike), apart from
  /// function values, whose representation is decided later.
  pub(crate) fn is_dataless(&self) -> bool {
    !self.involves_function() && self.is_unitlike(&mut NameContext::empty())
  }
  /// The element type of a runtime-sized array, anywhere in this type, whose
  /// values hold no data, if there's one. Such an array's length is data,
  /// but the arrays the runtimes hold have none for dataless elements.
  pub(crate) fn dataless_runtime_sized_element(&self) -> Option<Type> {
    match self {
      Type::Array(Some(ConcreteArraySize::Unsized), element) => {
        let element = element.unwrap_known();
        if element.is_dataless() {
          Some(element)
        } else {
          element.dataless_runtime_sized_element()
        }
      }
      Type::Array(_, element) => {
        element.unwrap_known().dataless_runtime_sized_element()
      }
      Type::Struct(s) => s.fields.iter().find_map(|field| {
        field
          .field_type
          .unwrap_known()
          .dataless_runtime_sized_element()
      }),
      Type::Enum(e) => e.variants.iter().find_map(|variant| {
        variant
          .inner_type
          .unwrap_known()
          .dataless_runtime_sized_element()
      }),
      _ => None,
    }
  }
  pub(crate) fn is_unitlike(&self, names: &mut NameContext) -> bool {
    match self {
      Type::Unit => true,
      Type::Struct(s) => {
        !s.abstract_ancestor.opaque
          && !s.fields.iter().any(|f| {
            !f.field_type.kind.with_dereferenced(|f| match f {
              TypeState::Known(t) => t.is_unitlike(names),
              _ => false,
            })
          })
      }
      Type::Enum(e) => {
        if e.variants.len() <= 1 {
          e.variants
            .get(0)
            .map(|v| {
              v.inner_type.kind.with_dereferenced(|f| match f {
                TypeState::Known(t) => t.is_unitlike(names),
                _ => false,
              })
            })
            .unwrap_or(true)
        } else {
          false
        }
      }
      Type::Function(function_signature) => function_signature
        .abstract_ancestor
        .as_ref()
        .map(|f| {
          f.read()
            .unwrap()
            .representative_type(names)
            .is_unitlike(names)
        })
        .unwrap_or(false),
      Type::Array(array_size, inner_type) => {
        inner_type.kind.with_dereferenced(|f| match f {
          TypeState::Known(t) => t.is_unitlike(names),
          _ => false,
        }) || match array_size {
          Some(size) => match size {
            ConcreteArraySize::Literal(size) => *size == 0,
            _ => false,
          },
          None => false,
        }
      }
      _ => false,
    }
  }
  pub(crate) fn inline_def_array_sizes(&mut self, sizes: &ArraySizeConstants) {
    self.walk_mut(&|t| {
      if let Type::Function(f) = t
        && let Some(f) = &f.abstract_ancestor
      {
        f.write().unwrap().inline_def_array_sizes(sizes);
      }
      if let Type::Array(Some(size), _) = t
        && let ConcreteArraySize::Constant(constant_name) = size
        && let Some(n) = sizes.resolve(constant_name)
      {
        *size = ConcreteArraySize::Literal(n);
      }
    });
  }
  /// Whether this type contains a runtime-sized array anywhere in its
  /// structure (directly, as an element/field, inside an enum variant, or
  /// in a closure's captured scope). Such types have no fixed GPU layout:
  /// values of them are CPU-only, and functions whose signatures involve
  /// them are skipped during WGSL/C emission.
  pub(crate) fn involves_runtime_sized_array(&self) -> bool {
    match self {
      Type::Function(_) => self
        .closure_data_type()
        .is_some_and(|scope| scope.involves_runtime_sized_array()),
      Type::Array(Some(ConcreteArraySize::Unsized), _) => true,
      Type::Array(_, inner) => {
        inner.kind.unwrap_known().involves_runtime_sized_array()
      }
      Type::Struct(s) => s
        .fields
        .iter()
        .any(|f| f.field_type.unwrap_known().involves_runtime_sized_array()),
      Type::Enum(e) => e
        .variants
        .iter()
        .any(|v| v.inner_type.unwrap_known().involves_runtime_sized_array()),
      _ => false,
    }
  }
  /// Whether this type is, or contains anywhere in its structure, a function
  /// type. A function type has no static name (its `monomorphized_name` needs
  /// an abstract ancestor), so overload separation must exclude any type
  /// involving one from the name-mangling suffix — including a function type
  /// nested inside an array/struct/enum (`[(Fn ...)]`), not just a top-level
  /// one.
  pub(crate) fn involves_function(&self) -> bool {
    match self {
      Type::Function(_) => true,
      Type::Array(_, inner) => inner.kind.unwrap_known().involves_function(),
      Type::Struct(s) => s
        .fields
        .iter()
        .any(|f| f.field_type.unwrap_known().involves_function()),
      Type::Enum(e) => e
        .variants
        .iter()
        .any(|v| v.inner_type.unwrap_known().involves_function()),
      _ => false,
    }
  }
  /// Whether this type is, or contains anywhere in its structure (a
  /// closure's captured scope included), a `String`. Inspects nested types
  /// in place: every expression's effects ask this.
  pub(crate) fn involves_string(&self) -> bool {
    match self {
      Type::String => true,
      Type::Function(_) => self
        .closure_data_type()
        .is_some_and(|scope| scope.involves_string()),
      Type::Array(_, inner) => inner.kind.with_known(Type::involves_string),
      Type::Struct(s) => s
        .fields
        .iter()
        .any(|f| f.field_type.with_known(Type::involves_string)),
      Type::Enum(e) => e
        .variants
        .iter()
        .any(|v| v.inner_type.with_known(Type::involves_string)),
      _ => false,
    }
  }

  /// Whether this type embeds a `Video` (directly or nested). `Video` is
  /// CPU-only (opaque, never emitted to WGSL, all its ops are
  /// CPU-exclusive), so any struct/enum/array embedding one is CPU-only for
  /// emission purposes — like `String` — and must be skipped from WGSL
  /// struct emission so it doesn't dangle on the unemitted `Video` type.
  pub(crate) fn involves_video(&self) -> bool {
    match self {
      Type::Struct(s) => {
        &*s.name == "Video"
          || s
            .fields
            .iter()
            .any(|f| f.field_type.unwrap_known().involves_video())
      }
      Type::Array(_, inner) => inner.kind.unwrap_known().involves_video(),
      Type::Enum(e) => e
        .variants
        .iter()
        .any(|v| v.inner_type.unwrap_known().involves_video()),
      _ => false,
    }
  }

  /// Whether this type can be the element/whole type of a WGSL
  /// storage/uniform binding: no `String` (not host-shareable, matching
  /// `validate_gpu_used_binding_types`; bools are host-encoded), and no
  /// runtime-sized
  /// array except as the outermost `array<sized>` — a struct/enum/fixed
  /// array *embedding* one, or a nested `[[T]]`, has no binding layout
  /// (WGSL allows a runtime-sized array only as a whole binding of `array<
  /// fixed>`). A function reading such a global is CPU-only.
  pub(crate) fn is_valid_wgsl_binding_layout(&self) -> bool {
    if self.involves_string() {
      return false;
    }
    match self {
      Type::Array(Some(ConcreteArraySize::Unsized), element_type) => {
        !element_type.unwrap_known().involves_runtime_sized_array()
      }
      other => !other.involves_runtime_sized_array(),
    }
  }

  /// The data a static closure value carries: its captured scope struct
  /// (`Some(Unit)` for a function without captures). Every backend lays a
  /// closure value out as exactly this — WGSL declares a function-typed
  /// field as its scope struct, the VM gives it the scope's slots — so
  /// host-side layout code sizes and (de)serializes function types through
  /// it. `None` for a non-function type or one whose function isn't resolved
  /// yet.
  pub(crate) fn closure_data_type(&self) -> Option<Type> {
    let Type::Function(f) = self else {
      return None;
    };
    f.abstract_ancestor.as_ref()?;
    match f.closure_scope() {
      Some(scope) => scope.concrete_type(),
      None => Some(Type::Unit),
    }
  }
  pub(crate) fn flat_data_size_in_u32s(
    &self,
    source_trace: &SourceTrace,
  ) -> CompileResult<usize> {
    Ok(match self {
      Type::Unit => 0,
      Type::F32 | Type::I32 | Type::U32 | Type::Bool => 1,
      Type::Struct(s) => {
        // Matrices are nominally one-field-of-T opaque structs, but their
        // VM and GPU storage is N*M elements. Special-case so size queries
        // see the true storage.
        if let Some((cols, rows)) = extract_mat_size_from_name(&s.name)
          && let Some(elem) =
            s.fields.first().map(|f| f.field_type.unwrap_known())
        {
          cols * rows * elem.flat_data_size_in_u32s(source_trace)?
        } else {
          s.fields
            .iter()
            .map(|f| {
              f.field_type
                .unwrap_known()
                .flat_data_size_in_u32s(source_trace)
            })
            .collect::<CompileResult<Vec<usize>>>()?
            .into_iter()
            .sum::<usize>()
        }
      }
      Type::Enum(e) => {
        // Every enum's GPU/C backing struct carries a `discriminant: u32` word
        // (see `AbstractEnum::compile_if_non_generic`), and the bitcast
        // packing/unpacking (`push_bitcastable_chunks` /
        // `bitcasted_from_enum_data_inner`) always includes it — even for a
        // single-variant enum.
        let discriminant = if e.variants.is_empty() { 0 } else { 1 };
        e.inner_flat_data_size_in_u32s()? + discriminant
      }
      Type::Function(_) => match self.closure_data_type() {
        Some(data) => data.flat_data_size_in_u32s(source_trace)?,
        None => {
          return err(UninlinableHigherOrderFunction, source_trace.clone());
        }
      },
      Type::BoxedFunction(_) => {
        panic!("tried to calculate size of an un-lowered boxed function")
      }
      Type::Skolem(_, _) => panic!("tried to calculate size of skolem"),
      Type::Array(size, inner_type) => {
        inner_type
          .unwrap_known()
          .flat_data_size_in_u32s(source_trace)?
          * match size.as_ref().and_then(|s| s.as_literal()) {
            Some(x) => x as usize,
            None => {
              return Err(CompileError::new(
                CompileErrorKind::CantCalculateSize,
                source_trace.clone(),
              ));
            }
          }
      }
      Type::String => {
        return err(CantComputeSizeOfString, source_trace.clone());
      }
    })
  }
  /// Returns the WGSL AlignOf for this type, in u32s (bytes / 4), in a
  /// storage buffer.
  /// See <https://www.w3.org/TR/WGSL/#alignment-and-size>
  pub(crate) fn wgsl_alignment_in_u32s(&self) -> usize {
    self.wgsl_alignment_in_u32s_in(BufferLayout::Storage)
  }
  /// [`Self::wgsl_alignment_in_u32s`] in a buffer with `layout`.
  pub(crate) fn wgsl_alignment_in_u32s_in(
    &self,
    layout: BufferLayout,
  ) -> usize {
    let natural = self.wgsl_natural_alignment_in_u32s_in(layout);
    if layout == BufferLayout::Uniform && self.is_wgsl_composite() {
      natural.max(4)
    } else {
      natural
    }
  }
  /// Whether this is a struct, enum, or array in WGSL (a vector or matrix
  /// isn't): the types a uniform aligns to 16 bytes.
  pub(crate) fn is_wgsl_composite(&self) -> bool {
    match self {
      Type::Struct(_) => {
        !self.is_vector() && self.matrix_dimensions().is_none()
      }
      Type::Enum(_) | Type::Array(..) => true,
      Type::Function(_) => self
        .closure_data_type()
        .is_some_and(|data| data.is_wgsl_composite()),
      _ => false,
    }
  }
  /// The alignment of this type's parts, before a uniform raises it.
  fn wgsl_natural_alignment_in_u32s_in(&self, layout: BufferLayout) -> usize {
    match self {
      Type::F32 | Type::I32 | Type::U32 | Type::Bool => 1,
      Type::Struct(s) => match &*s.name {
        "vec2" => 2,
        "vec3" | "vec4" => 4,
        // A matrix aligns like its column vectors.
        _ if let Some((_, rows)) = self.matrix_dimensions() => {
          wgsl_matrix_column_stride_in_u32s(rows)
        }
        _ => s
          .fields
          .iter()
          .map(|f| {
            f.field_type
              .unwrap_known()
              .wgsl_alignment_in_u32s_in(layout)
          })
          .max()
          .unwrap_or(1),
      },
      Type::Array(_, inner) => {
        inner.unwrap_known().wgsl_alignment_in_u32s_in(layout)
      }
      Type::Function(_) => self
        .closure_data_type()
        .map_or(1, |data| data.wgsl_alignment_in_u32s_in(layout)),
      _ => 1,
    }
  }
  /// The stride between elements of an array of this type in a buffer
  /// with `layout`, in u32s: the element's size rounded up to its
  /// alignment, and in a uniform to 16 bytes.
  pub(crate) fn wgsl_array_stride_in_u32s_in(
    &self,
    layout: BufferLayout,
  ) -> usize {
    let stride = round_up_to(
      self.wgsl_alignment_in_u32s_in(layout),
      self.wgsl_flat_data_size_in_u32s_in(layout),
    );
    match layout {
      BufferLayout::Uniform => round_up_to(4, stride),
      BufferLayout::Storage => stride,
    }
  }
  /// Returns the WGSL SizeOf for this type, in u32s (bytes / 4), in a
  /// storage buffer.
  /// For vec3, this is 3 (12 bytes), NOT rounded up to its AlignOf of 16.
  /// For user-defined structs and arrays, inter-field / stride padding IS
  /// included.
  /// See <https://www.w3.org/TR/WGSL/#alignment-and-size>
  pub(crate) fn wgsl_flat_data_size_in_u32s(&self) -> usize {
    self.wgsl_flat_data_size_in_u32s_in(BufferLayout::Storage)
  }
  /// [`Self::wgsl_flat_data_size_in_u32s`] in a buffer with `layout`.
  pub(crate) fn wgsl_flat_data_size_in_u32s_in(
    &self,
    layout: BufferLayout,
  ) -> usize {
    let round_up = round_up_to;
    match self {
      Type::F32 | Type::I32 | Type::U32 | Type::Bool => 1,
      Type::Unit => 0,
      Type::Struct(s) => match &*s.name {
        // For vec types, SizeOf != round_up(AlignOf, SizeOf).
        // vec3 SizeOf = 12 bytes (3 u32s), AlignOf = 16 bytes (4 u32s).
        "vec2" => 2,
        "vec3" => 3,
        "vec4" => 4,
        // Matrices are nominally one-field opaque structs; WGSL lays them
        // out as their column vectors, each padded to its alignment.
        _ if let Some((cols, rows)) = self.matrix_dimensions() => {
          cols * wgsl_matrix_column_stride_in_u32s(rows)
        }
        _ => {
          let mut offset = 0usize;
          for field in &s.fields {
            let ft = field.field_type.unwrap_known();
            offset = round_up(ft.wgsl_alignment_in_u32s_in(layout), offset);
            offset += ft.wgsl_flat_data_size_in_u32s_in(layout);
          }
          round_up(self.wgsl_alignment_in_u32s_in(layout), offset)
        }
      },
      Type::Enum(e) => {
        // Compiled as struct { discriminant: u32, data: array<u32, N> },
        // or in a uniform `data: array<vec4u, ⌈N/4⌉>`, which starts 16
        // bytes in; a uniform's enum is 16-byte aligned, so it's a
        // multiple of 16 bytes.
        let data = e.inner_flat_data_size_in_u32s().unwrap_or(0);
        match layout {
          BufferLayout::Uniform if data > 0 => 4 + round_up(4, data),
          BufferLayout::Uniform => 4,
          BufferLayout::Storage => 1 + data,
        }
      }
      Type::Array(size, inner_type) => {
        let stride = inner_type
          .unwrap_known()
          .wgsl_array_stride_in_u32s_in(layout);
        match size.as_ref().and_then(|s| s.as_literal()) {
          Some(x) => stride * x as usize,
          None => 0,
        }
      }
      Type::Function(_) => self
        .closure_data_type()
        .map_or(0, |data| data.wgsl_flat_data_size_in_u32s_in(layout)),
      _ => 0,
    }
  }
  pub(crate) fn satisfies_constraint(
    &self,
    constraint: &TypeConstraint,
  ) -> bool {
    if let Type::Skolem(_, skolem_constraints) = self {
      skolem_constraints.contains(&constraint)
    } else {
      match constraint.kind {
        TypeConstraintKind::Scalar => {
          *self == Type::I32 || *self == Type::F32 || *self == Type::U32
        }
        TypeConstraintKind::ScalarOrBool => {
          *self == Type::I32
            || *self == Type::F32
            || *self == Type::U32
            || *self == Type::Bool
        }
        TypeConstraintKind::Integer => *self == Type::I32 || *self == Type::U32,
        TypeConstraintKind::IntegerOrBool => {
          *self == Type::I32 || *self == Type::U32 || *self == Type::Bool
        }
        TypeConstraintKind::Function => matches!(self, Type::Function(_)),
        TypeConstraintKind::Enum => matches!(self, Type::Enum(_)),
        TypeConstraintKind::Serializable => self.is_serializable(),
      }
    }
  }
  pub fn from_easl_tree(
    tree: EaslTree,
    typedefs: &TypeDefs,
    skolems: &Vec<(Arc<str>, Vec<TypeConstraint>)>,
  ) -> CompileResult<Self> {
    match tree {
      EaslTree::Leaf(position, type_name) => {
        Type::from_name(type_name.into(), position, typedefs, skolems)
      }
      EaslTree::Inner(
        (position, EncloserOrOperator::Encloser(Encloser::Parens)),
        type_signature_children,
      ) => {
        let source_trace: SourceTrace = position.into();
        let mut signature_leaves = type_signature_children.into_iter();
        match signature_leaves.next() {
          None => Ok(Self::Unit),
          Some(EaslTree::Leaf(_, struct_name))
            if struct_name.as_str() == "Fn" =>
          {
            match (
              signature_leaves.len(),
              signature_leaves.next(),
              signature_leaves.next(),
            ) {
              (
                2,
                Some(EaslTree::Inner(
                  (_, EncloserOrOperator::Encloser(Encloser::Square)),
                  arg_type_asts,
                )),
                Some(return_type_ast),
              ) => Ok(Self::Function(Box::new(FunctionSignature {
                bounded_generics: vec![],
                abstract_ancestor: None,
                args: arg_type_asts
                  .into_iter()
                  .map(|arg_type_ast| {
                    Ok((
                      Variable::immutable(
                        Self::from_easl_tree(arg_type_ast, typedefs, skolems)?
                          .known()
                          .into(),
                      ),
                      vec![],
                    ))
                  })
                  .collect::<CompileResult<Vec<_>>>()?,
                return_type: Self::from_easl_tree(
                  return_type_ast,
                  typedefs,
                  skolems,
                )?
                .known()
                .into(),
              }))),
              _ => err(InvalidFunctionType, source_trace),
            }
          }
          Some(EaslTree::Leaf(_, type_name)) => {
            if signature_leaves.len() == 0 {
              return err(InvalidTypeName, source_trace);
            } else {
              let generic_arg_kinds = typedefs
                .structs
                .iter()
                .find(|s| &*s.name.0 == type_name)
                .map(|s| &s.generic_args)
                .or_else(|| {
                  typedefs
                    .enums
                    .iter()
                    .find(|e| &*e.name.0 == type_name)
                    .map(|e| &e.generic_args)
                });
              // Each argument is parsed as the kind of generic it fills: a
              // type, or a `u32` constant (a literal or a const generic).
              let generic_args: Vec<GenericArgumentValue> = signature_leaves
                .enumerate()
                .map(|(i, signature_arg)| {
                  if let Some(kinds) = generic_arg_kinds
                    && let Some((_, GenericArgument::Constant, _)) =
                      kinds.get(i)
                  {
                    return Ok(GenericArgumentValue::Constant(
                      ConstGenericValue::resolved(parse_const_generic_arg(
                        signature_arg,
                        skolems,
                      )?),
                    ));
                  }
                  Ok(GenericArgumentValue::Type(
                    AbstractType::from_easl_tree(
                      signature_arg,
                      typedefs,
                      skolems,
                    )?
                    .concretize(skolems, typedefs, source_trace.clone())?
                    .known()
                    .into(),
                  ))
                })
                .collect::<CompileResult<Vec<GenericArgumentValue>>>()?;
              if let Some(s) =
                typedefs.structs.iter().find(|s| &*s.name.0 == type_name)
              {
                Ok(Type::Struct(AbstractStruct::fill_generics_ordered(
                  Arc::new(s.clone()),
                  generic_args,
                  typedefs,
                  source_trace.clone(),
                )?))
              } else if let Some(e) =
                typedefs.enums.iter().find(|e| &*e.name.0 == type_name)
              {
                Ok(Type::Enum(AbstractEnum::fill_generics_ordered(
                  e.clone().into(),
                  generic_args,
                  typedefs,
                  source_trace.clone(),
                )?))
              } else {
                return err(NoTypeNamed(type_name.into()), source_trace);
              }
            }
          }
          _ => return err(InvalidTypeName, source_trace),
        }
      }
      EaslTree::Inner(
        (position, EncloserOrOperator::Encloser(Encloser::Square)),
        array_children,
      ) => parse_array_type_tree(
        array_children,
        position.into(),
        typedefs,
        skolems,
      ),
      other => {
        let source_trace = other.position().clone().into();
        return err(InvalidType(other), source_trace);
      }
    }
  }
  pub fn compatible(&self, other: &Self) -> bool {
    let b = match (self, other) {
      (Type::Function(a), Type::Function(b)) => a.compatible(b),
      (Type::BoxedFunction(a), Type::BoxedFunction(b)) => a.compatible(b),
      (Type::Struct(a), Type::Struct(b)) => a.compatible(b),
      (Type::Enum(a), Type::Enum(b)) => a.compatible(b),
      (Type::Array(size_a, a), Type::Array(size_b, b)) => {
        TypeState::are_compatible(a, b)
          && match (size_a, size_b) {
            (Some(a), Some(b)) => ConcreteArraySize::are_compatible(a, b),
            _ => true,
          }
      }
      (a, b) => a == b,
    };
    b
  }
  pub(crate) fn compatible_with_any(&self, others: &[Self]) -> bool {
    others.iter().find(|x| self.compatible(x)).is_some()
  }
  pub(crate) fn filter_compatibles(&self, others: &[Self]) -> Vec<Self> {
    others
      .iter()
      .filter(|x| self.compatible(x))
      .cloned()
      .collect()
  }
  pub(crate) fn from_name(
    name: Arc<str>,
    source_position: DocumentPosition,
    typedefs: &TypeDefs,
    skolems: &Vec<(Arc<str>, Vec<TypeConstraint>)>,
  ) -> CompileResult<Self> {
    use Type::*;
    let source_trace: SourceTrace = source_position.into();
    Ok(match &*name {
      "None" => Unit,
      "F32" | "f32" => F32,
      "I32" | "i32" => I32,
      "U32" | "u32" => U32,
      "Bool" | "bool" => Bool,
      "String" => String,
      _ => {
        if let Some(constraints) =
          skolems.iter().find_map(|(skolem_name, constraints)| {
            (name == *skolem_name).then(|| constraints.clone())
          })
        {
          Skolem(name, constraints)
        } else if let Some(s) =
          typedefs.structs.iter().find(|s| s.name.0 == name)
        {
          Struct(AbstractStruct::fill_generics_with_unification_variables(
            Arc::new(s.clone()),
            &typedefs,
            source_trace.clone(),
          )?)
        } else if let Some(e) = typedefs.enums.iter().find(|e| e.name.0 == name)
        {
          Enum(AbstractEnum::fill_generics_with_unification_variables(
            e.clone().into(),
            &typedefs,
            source_trace.clone(),
          )?)
        } else if let Some(s) = typedefs
          .type_aliases
          .iter()
          .find_map(|(alias, s)| (*alias == name).then(|| s))
        {
          Struct(AbstractStruct::fill_generics_with_unification_variables(
            s.clone(),
            &typedefs,
            source_trace.clone(),
          )?)
        } else {
          return err(UnrecognizedTypeName(name.to_string()), source_trace);
        }
      }
    })
  }
  pub(crate) fn monomorphized_name(
    &self,
    names: &mut NameContext,
    target: CompilerTarget,
  ) -> String {
    match target {
      CompilerTarget::WGSL | CompilerTarget::VM => match self {
        Type::Unit => "Unit".to_string(),
        Type::F32 => "f32".to_string(),
        Type::I32 => "i32".to_string(),
        Type::U32 => "u32".to_string(),
        Type::Bool => "bool".to_string(),
        Type::Struct(s) => match &*s.name {
          "Texture2D" => format!(
            "texture_2d<{}>",
            s.fields[0]
              .field_type
              .unwrap_known()
              .monomorphized_name(names, target)
          ),
          "Sampler" => "sampler".to_string(),
          "Atomic" => format!(
            "atomic<{}>",
            s.fields[0]
              .field_type
              .unwrap_known()
              .monomorphized_name(names, target)
          ),
          _ => compile_word(s.monomorphized_name(names, target)),
        },
        Type::Enum(e) => compile_word(e.monomorphized_name(names, target)),
        Type::Array(size, inner_type) => {
          let inner = inner_type.monomorphized_name(names, target);
          let size_str = size
            .clone()
            .map(|size| size.compile_type())
            .unwrap_or_default();
          if size_str.is_empty() {
            format!("array<{inner}>")
          } else {
            format!("array<{inner}, {size_str}>")
          }
        }
        Type::Function(f) => {
          let Some(f) = &f.abstract_ancestor else {
            panic!(
              "Attempted to compile ConcreteFunction type with no abstract ancestor"
            );
          };
          f.read()
            .unwrap()
            .representative_type(names)
            .name
            .0
            .to_string()
        }
        Type::BoxedFunction(f) => boxed_function_name(f, names, target),
        Type::Skolem(name, _) => {
          panic!("Attempted to compile Skolem \"{name}\"")
        }
        Type::String => "String".into(),
      },
      CompilerTarget::C => match self {
        Type::Unit => "void".to_string(),
        Type::F32 => "float".to_string(),
        Type::I32 => "int32_t".to_string(),
        Type::U32 => "uint32_t".to_string(),
        Type::Bool => "bool".to_string(),
        Type::Struct(s) => match &*s.name {
          "Texture2D" => format!(
            "texture_2d<{}>",
            s.fields[0]
              .field_type
              .unwrap_known()
              .monomorphized_name(names, target)
          ),
          "Sampler" => "sampler".to_string(),
          "Atomic" => format!(
            "atomic<{}>",
            s.fields[0]
              .field_type
              .unwrap_known()
              .monomorphized_name(names, target)
          ),
          _ => compile_word(s.monomorphized_name(names, target)),
        },
        Type::Enum(e) => compile_word(e.monomorphized_name(names, target)),
        Type::Array(size, inner_type) => {
          format!(
            "{}[{}]",
            inner_type.monomorphized_name(names, target),
            size
              .clone()
              .map(|size| format!("{}", size.compile_type()))
              .unwrap_or(String::new())
          )
        }
        Type::Function(f) => {
          let Some(f) = &f.abstract_ancestor else {
            panic!(
              "Attempted to compile ConcreteFunction type with no abstract ancestor"
            );
          };
          f.read()
            .unwrap()
            .representative_type(names)
            .name
            .0
            .to_string()
        }
        Type::BoxedFunction(f) => boxed_function_name(f, names, target),
        Type::Skolem(name, _) => {
          panic!("Attempted to compile Skolem \"{name}\"")
        }
        Type::String => "String".into(),
      },
    }
  }
  /// Collects the names of every `Skolem` (an unresolved generic
  /// parameter) referenced anywhere in this type, including const-generic
  /// array sizes (`ConcreteArraySize::Skolem`) and generics nested inside
  /// function signatures, array elements, struct fields, and enum
  /// payloads. Used by the unused-generic check to see generics that
  /// appear only inside a concrete `Type` (e.g. a `(Fn [T] U)` argument).
  pub(crate) fn track_skolem_names(&self, names: &mut Vec<Arc<str>>) {
    match self {
      Type::Skolem(name, _) => names.push(name.clone()),
      Type::Function(f) | Type::BoxedFunction(f) => {
        for (arg, _) in f.args.iter() {
          if let Some(t) = arg.var_type.kind.try_unwrap_known() {
            t.track_skolem_names(names);
          }
        }
        if let Some(t) = f.return_type.kind.try_unwrap_known() {
          t.track_skolem_names(names);
        }
      }
      Type::Array(size, inner_type) => {
        if let Some(ConcreteArraySize::Skolem(name)) = size {
          names.push(name.clone());
        }
        if let Some(t) = inner_type.kind.try_unwrap_known() {
          t.track_skolem_names(names);
        }
      }
      Type::Struct(s) => {
        for field in s.fields.iter() {
          if let Some(t) = field.field_type.kind.try_unwrap_known() {
            t.track_skolem_names(names);
          }
        }
      }
      Type::Enum(e) => {
        for v in e.variants.iter() {
          if let Some(t) = v.inner_type.kind.try_unwrap_known() {
            t.track_skolem_names(names);
          }
        }
      }
      _ => {}
    }
  }
  /// Extract generic bindings from a Type that may contain Skolems, by
  /// walking it in parallel with the corresponding concrete type.
  pub(crate) fn extract_skolem_bindings(
    &self,
    concrete: &Type,
    type_bindings: &mut HashMap<Arc<str>, Type>,
    constant_bindings: &mut HashMap<Arc<str>, u32>,
  ) {
    match (self, concrete) {
      (Type::Skolem(name, _), _) => {
        type_bindings.insert(name.clone(), concrete.clone());
      }
      (Type::Function(abstract_f), Type::Function(concrete_f))
      | (Type::BoxedFunction(abstract_f), Type::BoxedFunction(concrete_f)) => {
        // `try_unwrap_known`, never a direct `TypeState::Known` match: a
        // type resolved through unification (e.g. a generic HoF's return
        // closure consumed by a user overload) sits behind a
        // `UnificationVariable`, and matching the raw variant would
        // silently skip it, leaving generics unbound at monomorphization.
        for (i, (abs_arg, _)) in abstract_f.args.iter().enumerate() {
          if let Some((conc_arg, _)) = concrete_f.args.get(i) {
            if let (Some(abs_t), Some(conc_t)) = (
              abs_arg.var_type.kind.try_unwrap_known(),
              conc_arg.var_type.kind.try_unwrap_known(),
            ) {
              abs_t.extract_skolem_bindings(
                &conc_t,
                type_bindings,
                constant_bindings,
              );
            }
          }
        }
        if let (Some(abs_ret), Some(conc_ret)) = (
          abstract_f.return_type.kind.try_unwrap_known(),
          concrete_f.return_type.kind.try_unwrap_known(),
        ) {
          abs_ret.extract_skolem_bindings(
            &conc_ret,
            type_bindings,
            constant_bindings,
          );
        }
      }
      (
        Type::Array(abs_size, abs_inner),
        Type::Array(conc_size, conc_inner),
      ) => {
        if let (Some(ConcreteArraySize::Skolem(name)), Some(conc_size)) =
          (abs_size, conc_size)
        {
          if let Some(lit) = conc_size.as_literal() {
            constant_bindings.insert(name.clone(), lit);
          }
        }
        if let (Some(abs_t), Some(conc_t)) = (
          abs_inner.kind.try_unwrap_known(),
          conc_inner.kind.try_unwrap_known(),
        ) {
          abs_t.extract_skolem_bindings(
            &conc_t,
            type_bindings,
            constant_bindings,
          );
        }
      }
      (Type::Struct(abs_s), Type::Struct(conc_s)) => {
        for (abs_field, conc_field) in
          abs_s.fields.iter().zip(conc_s.fields.iter())
        {
          if let (Some(abs_t), Some(conc_t)) = (
            abs_field.field_type.kind.try_unwrap_known(),
            conc_field.field_type.kind.try_unwrap_known(),
          ) {
            abs_t.extract_skolem_bindings(
              &conc_t,
              type_bindings,
              constant_bindings,
            );
          }
        }
      }
      (Type::Enum(abs_e), Type::Enum(conc_e)) => {
        for (abs_v, conc_v) in abs_e.variants.iter().zip(conc_e.variants.iter())
        {
          if let (Some(abs_t), Some(conc_t)) = (
            abs_v.inner_type.kind.try_unwrap_known(),
            conc_v.inner_type.kind.try_unwrap_known(),
          ) {
            abs_t.extract_skolem_bindings(
              &conc_t,
              type_bindings,
              constant_bindings,
            );
          }
        }
      }
      _ => {}
    }
  }
  pub(crate) fn replace_skolems(&mut self, skolems: &HashMap<Arc<str>, Type>) {
    if let Type::Skolem(s, _) = &self {
      std::mem::swap(self, &mut skolems.get(s).unwrap().clone())
    } else {
      match self {
        Type::Struct(s) => {
          for field in s.fields.iter_mut() {
            field
              .field_type
              .as_known_mut(|t| t.replace_skolems(skolems));
          }
        }
        Type::Enum(e) => {
          for variant in e.variants.iter_mut() {
            variant
              .inner_type
              .as_known_mut(|t| t.replace_skolems(skolems));
          }
        }
        Type::Function(f) | Type::BoxedFunction(f) => {
          f.return_type.as_known_mut(|t| t.replace_skolems(skolems));
          for (arg, _) in f.args.iter_mut() {
            arg.var_type.as_known_mut(|t| t.replace_skolems(skolems))
          }
        }
        Type::Array(_, inner_type) => {
          inner_type.as_known_mut(|t| t.replace_skolems(skolems));
        }
        _ => {}
      }
    }
  }
  /// Snapshots the type-states nested inside this type (array element, struct
  /// fields, enum payloads, function args/return) into owned values, following
  /// and collapsing any shared `UnificationVariable`. See
  /// `TypeState::snapshot_owned`.
  pub(crate) fn snapshot_nested_type_states(&mut self) {
    match self {
      Type::Struct(s) => {
        for field in s.fields.iter_mut() {
          field.field_type.kind.snapshot_owned();
        }
      }
      Type::Enum(e) => {
        for variant in e.variants.iter_mut() {
          variant.inner_type.kind.snapshot_owned();
        }
      }
      Type::Function(f) | Type::BoxedFunction(f) => {
        f.return_type.kind.snapshot_owned();
        for (arg, _) in f.args.iter_mut() {
          arg.var_type.kind.snapshot_owned();
        }
      }
      Type::Array(_, inner_type) => inner_type.kind.snapshot_owned(),
      _ => {}
    }
  }
  pub(crate) fn replace_const_generic_skolems(
    &mut self,
    bindings: &HashMap<Arc<str>, u32>,
  ) {
    match self {
      Type::Array(size, inner_type) => {
        if let Some(concrete_size) = size {
          match concrete_size {
            ConcreteArraySize::Skolem(name) => {
              if let Some(&value) = bindings.get(name) {
                *size = Some(ConcreteArraySize::Literal(value));
              }
            }
            ConcreteArraySize::UnificationVariable(v) => {
              let resolved_name =
                if let Some(ConstGenericResolution::Skolem(name)) =
                  &*v.value.read().unwrap()
                {
                  bindings.get(name).copied()
                } else {
                  None
                };
              if let Some(value) = resolved_name {
                *size = Some(ConcreteArraySize::Literal(value));
              }
            }
            _ => {}
          }
        }
        inner_type.as_known_mut(|t| t.replace_const_generic_skolems(bindings));
      }
      Type::Struct(s) => {
        for field in s.fields.iter_mut() {
          field
            .field_type
            .as_known_mut(|t| t.replace_const_generic_skolems(bindings));
        }
      }
      Type::Enum(e) => {
        for variant in e.variants.iter_mut() {
          variant
            .inner_type
            .as_known_mut(|t| t.replace_const_generic_skolems(bindings));
        }
      }
      Type::Function(f) | Type::BoxedFunction(f) => {
        f.return_type
          .as_known_mut(|t| t.replace_const_generic_skolems(bindings));
        for (arg, _) in f.args.iter_mut() {
          arg
            .var_type
            .as_known_mut(|t| t.replace_const_generic_skolems(bindings))
        }
      }
      _ => {}
    }
  }
  pub(crate) fn bitcastable_chunk_accessors(
    &self,
    value_name: Arc<str>,
  ) -> Vec<TypedExp> {
    let mut chunks = vec![];
    self.push_bitcastable_chunks(
      ExpBuilder::at(&SourceTrace::empty()).name(&value_name, self),
      &mut chunks,
    );
    chunks
  }
  /// Appends the u32-bitcastable leaf accessors of `base` (an expression of
  /// this type), recursing through structs, fixed arrays, and nested enums: an
  /// enum contributes its `discriminant` word plus each of its flat `data`
  /// words, a struct/array recurses into every field/element. This is what
  /// packs a value into an enum variant's flat `data: array<u32, N>` payload
  /// (and, inverted, reads it back) — array elements and struct fields that are
  /// themselves aggregates (e.g. a captured-scope struct holding an
  /// `array<FnUnion, N>`) must be flattened to their scalar leaves, since no
  /// backend can bitcast a whole struct/enum to `u32`.
  fn push_bitcastable_chunks(
    &self,
    base: TypedExp,
    chunks: &mut Vec<TypedExp>,
  ) {
    let b = ExpBuilder::at(&SourceTrace::empty());
    match self {
      Type::Unit => {}
      Type::F32 | Type::I32 | Type::U32 | Type::Bool => chunks.push(base),
      // A matrix is nominally a one-field struct; its leaves are its
      // columns' components, column-major (`m[0u].x`, `m[0u].y`, ...).
      Type::Struct(s) if let Some((cols, rows)) = self.matrix_dimensions() => {
        let element = s.fields[0].field_type.unwrap_known();
        let column_type = Type::vector_of(rows, element.clone());
        for col in 0..cols {
          let column =
            b.index(base.clone(), b.u32(col as u32), column_type.clone());
          for component in ["x", "y", "z", "w"].into_iter().take(rows) {
            element.push_bitcastable_chunks(
              b.field(column.clone(), component, element.clone()),
              chunks,
            );
          }
        }
      }
      Type::Struct(s) => {
        for f in s.fields.iter() {
          let field_type = f.field_type.unwrap_known();
          let access = b.field(base.clone(), &f.name, field_type.clone());
          field_type.push_bitcastable_chunks(access, chunks);
        }
      }
      Type::Enum(e) => {
        let data_array_length = e.inner_flat_data_size_in_u32s().unwrap();
        chunks.push(b.field(base.clone(), "discriminant", Type::U32));
        let data_array_type = Type::Array(
          Some(ConcreteArraySize::Literal(data_array_length as u32)),
          Box::new(Type::U32.known().into()),
        );
        for i in 0..data_array_length {
          chunks.push(b.index(
            b.field(base.clone(), "data", data_array_type.clone()),
            b.u32(i as u32),
            Type::U32,
          ));
        }
      }
      Type::Array(Some(ConcreteArraySize::Literal(n)), inner_type) => {
        let inner = inner_type.unwrap_known();
        for i in 0..*n {
          let elem = b.index(base.clone(), b.u32(i), inner.clone());
          inner.push_bitcastable_chunks(elem, chunks);
        }
      }
      Type::Array(_, _) => {
        panic!("called bitcastable_chunk_accessors on unsized Array")
      }
      // A closure's value is its captured scope data, which every backend
      // lays out as the scope struct.
      Type::Function(_) => {
        let data = self
          .closure_data_type()
          .expect("packed an unresolved function value into an enum");
        data.push_bitcastable_chunks(base, chunks);
      }
      _ => {
        panic!("called bitcastable_chunk_accessors on invalid type")
      }
    }
  }
  fn bitcasted_from_enum_data_inner(
    &self,
    enum_value_name: &Arc<str>,
    enum_type: &Enum,
    current_index: usize,
    names: &mut NameContext,
    target: CompilerTarget,
  ) -> (TypedExp, usize) {
    let b = ExpBuilder::at(&SourceTrace::empty());
    let data_array_access = |offset: usize| {
      let data_array_type = Type::Array(
        Some(ConcreteArraySize::Literal(
          enum_type.inner_flat_data_size_in_u32s().unwrap() as u32,
        )),
        Box::new(Type::U32.known().into()),
      );
      b.index(
        b.field(
          b.name(enum_value_name, &Type::Enum(enum_type.clone())),
          "data",
          data_array_type,
        ),
        b.u32((current_index + offset) as u32),
        Type::U32,
      )
    };
    match self {
      Type::Unit => (b.unit(), 0),
      // A closure is rebuilt as a construction of its scope struct typed as
      // the closure — the scope-construction shape backends recognize.
      Type::Function(_) => {
        let data = self
          .closure_data_type()
          .expect("unpacked an unresolved function value from an enum");
        let (mut value, consumed) = data.bitcasted_from_enum_data_inner(
          enum_value_name,
          enum_type,
          current_index,
          names,
          target,
        );
        value.data = self.clone().known().into();
        (value, consumed)
      }
      // WGSL/C have no `bitcast` to `bool`; unpack via `data[i] != 0u`
      // (0 = false, non-zero = true), the inverse of the constructor's
      // `u32(bool)` pack. `!=` is an infix op, so this compiles to
      // `(data[i] != 0u)` on both targets.
      Type::Bool => {
        // The two operand ownerships must be present: the compiler zips call
        // args against the ancestor's `arg_types` to decide ref/deref, so an
        // empty list would drop both args.
        let not_equal = builtin_signature(
          "!=",
          vec![(Type::U32, Ownership::Owned), (Type::U32, Ownership::Owned)],
          Type::Bool,
          None,
        );
        (
          b.call(
            &not_equal,
            vec![data_array_access(0), b.u32(0)],
            &Type::Bool,
          ),
          1,
        )
      }
      Type::F32 | Type::I32 | Type::U32 => {
        let bitcast_type = function_type(
          &Arc::new(RwLock::new(scalar_bitcast())),
          &[Type::U32],
          self,
        );
        let bitcast_name: Arc<str> =
          format!("bitcast<{}>", self.monomorphized_name(names, target)).into();
        (
          b.apply(
            b.name(&bitcast_name, &bitcast_type),
            vec![data_array_access(0)],
            self,
          ),
          1,
        )
      }
      Type::Enum(e) => {
        let name = e.monomorphized_name(names, target);
        let inner_data_size = e.inner_flat_data_size_in_u32s().unwrap();
        // A nested enum value is reconstructed by calling its WGSL backing
        // struct's constructor. A 0-payload enum (all unit variants) is emitted
        // as `struct { discriminant: u32 }` with NO `data` field — WGSL forbids
        // `array<u32, 0>` — so its constructor takes only the discriminant.
        // Matching that here is what keeps the reconstruction from emitting a
        // spurious `array<u32, 0>()` argument.
        let (ctor_fields, call_args) = if inner_data_size == 0 {
          (vec![Type::U32], vec![data_array_access(0)])
        } else {
          let inner_data_array_type = Type::Array(
            Some(ConcreteArraySize::Literal(inner_data_size as u32)),
            Box::new(Type::U32.known().into()),
          );
          (
            vec![Type::U32, inner_data_array_type.clone()],
            vec![
              data_array_access(0),
              b.array(
                (0..inner_data_size)
                  .map(|i| data_array_access(i + 1))
                  .collect(),
                inner_data_array_type,
              ),
            ],
          )
        };
        let enum_t = Type::Enum(e.clone());
        let constructor = struct_constructor(&name, &ctor_fields, &enum_t);
        (
          b.apply(
            b.callee(&constructor, &ctor_fields, &enum_t),
            call_args,
            &enum_t,
          ),
          inner_data_size + 1,
        )
      }
      // A matrix is rebuilt from its components, column-major, by the
      // matrix constructor that takes all of them as scalars.
      Type::Struct(s) if let Some((cols, rows)) = self.matrix_dimensions() => {
        let element = s.fields[0].field_type.unwrap_known();
        let component_count = cols * rows;
        let components: Vec<TypedExp> = (0..component_count)
          .map(|i| {
            element
              .bitcasted_from_enum_data_inner(
                enum_value_name,
                enum_type,
                current_index + i,
                names,
                target,
              )
              .0
          })
          .collect();
        let component_types = vec![element; component_count];
        let constructor = struct_constructor(&s.name, &component_types, self);
        (
          b.apply(
            b.callee(&constructor, &component_types, self),
            components,
            self,
          ),
          component_count,
        )
      }
      Type::Struct(s) => {
        let (constructor_args, consumed_indeces) = s.fields.iter().fold(
          (vec![], 0),
          |(mut constructor_args, consumed_indeces), field| {
            let (arg, arg_consumed_indeces) = field
              .field_type
              .unwrap_known()
              .bitcasted_from_enum_data_inner(
                enum_value_name,
                enum_type,
                current_index + consumed_indeces,
                names,
                target,
              );
            constructor_args.push(arg);
            (constructor_args, consumed_indeces + arg_consumed_indeces)
          },
        );
        let field_types: Vec<Type> = s
          .fields
          .iter()
          .map(|field| field.field_type.unwrap_known())
          .collect();
        let struct_t = Type::Struct(s.clone());
        let constructor = struct_constructor(
          &s.monomorphized_name(names, target),
          &field_types,
          &struct_t,
        );
        (
          b.apply(
            b.callee(&constructor, &field_types, &struct_t),
            constructor_args,
            &struct_t,
          ),
          consumed_indeces,
        )
      }
      Type::Array(size, inner_type) => {
        let Some(ConcreteArraySize::Literal(size)) = size else {
          panic!("tried to construct unsized array form enum data")
        };
        let size = *size as usize;
        let inner_type = inner_type.unwrap_known();
        let inner_type_size = inner_type
          .flat_data_size_in_u32s(&SourceTrace::empty())
          .unwrap();
        (
          b.array(
            (0..size)
              .map(|i| {
                inner_type
                  .bitcasted_from_enum_data_inner(
                    enum_value_name,
                    enum_type,
                    current_index + i * inner_type_size,
                    names,
                    target,
                  )
                  .0
              })
              .collect(),
            self.clone(),
          ),
          size * inner_type_size,
        )
      }
      _ => {
        panic!("called bitcasted_from_enum_data_inner on invalid type")
      }
    }
  }
  pub(crate) fn bitcasted_from_enum_data(
    &self,
    enum_value_name: Arc<str>,
    enum_type: &Enum,
    names: &mut NameContext,
    target: CompilerTarget,
  ) -> TypedExp {
    self
      .bitcasted_from_enum_data_inner(
        &enum_value_name,
        enum_type,
        0,
        names,
        target,
      )
      .0
  }
  pub(crate) fn replace_skolems_with_unification_variables(
    &mut self,
    replacements: &HashMap<Arc<str>, ExpTypeInfo>,
    const_replacements: &HashMap<Arc<str>, ConstGenericValue>,
  ) {
    match self {
      Type::Struct(s) => {
        for f in s.fields.iter_mut() {
          f.field_type.replace_skolems_with_unification_variables(
            replacements,
            const_replacements,
          );
        }
      }
      Type::Enum(e) => {
        for v in e.variants.iter_mut() {
          v.inner_type.replace_skolems_with_unification_variables(
            replacements,
            const_replacements,
          );
        }
      }
      Type::Function(f) | Type::BoxedFunction(f) => {
        for (arg, _) in f.args.iter_mut() {
          arg.var_type.replace_skolems_with_unification_variables(
            replacements,
            const_replacements,
          );
        }
        f.return_type.replace_skolems_with_unification_variables(
          replacements,
          const_replacements,
        );
      }
      Type::Array(size, t) => {
        // A const-generic array size is baked as a `ConcreteArraySize::Skolem`
        // when it appears inside a function-typed argument (which is stored as
        // a concrete `Type::Function`). At a call site those skolems must
        // become the same fresh unification variables the outer signature
        // uses, so the size can be inferred from the actual argument.
        if let Some(ConcreteArraySize::Skolem(name)) = size
          && let Some(value) = const_replacements.get(name)
        {
          *size = Some(ConcreteArraySize::UnificationVariable(value.clone()));
        }
        t.replace_skolems_with_unification_variables(
          replacements,
          const_replacements,
        )
      }
      _ => {}
    }
  }
  pub fn known(self) -> TypeState {
    TypeState::Known(self)
  }
  pub(crate) fn required_address_space(&self) -> Option<VariableAddressSpace> {
    if let Type::Struct(s) = self
      && (&*s.name == "Texture2D" || &*s.name == "Sampler")
    {
      Some(VariableAddressSpace::Handle)
    } else {
      None
    }
  }
  pub fn check_is_fully_known(&self) -> bool {
    match self {
      Type::Struct(s) => !s
        .fields
        .iter()
        .find(|field| !field.field_type.check_is_fully_known())
        .is_some(),
      Type::Enum(e) => !e
        .variants
        .iter()
        .find(|variant| !variant.inner_type.check_is_fully_known())
        .is_some(),
      Type::Function(function_signature)
      | Type::BoxedFunction(function_signature) => {
        function_signature.args.iter().fold(
          function_signature.return_type.check_is_fully_known(),
          |typed_so_far, (arg_var, _)| {
            typed_so_far && arg_var.var_type.check_is_fully_known()
          },
        )
      }
      Type::Array(size, inner_type) => {
        size.as_ref().map(|s| s.is_resolved()).unwrap_or(false)
          && inner_type.check_is_fully_known()
      }
      _ => true,
    }
  }
  /// `check_is_fully_known`, counting `TypeState::UnknownFromError` parts
  /// as known (see `TypeState::unknown_only_from_errors`).
  pub(crate) fn unknown_only_from_errors(&self) -> bool {
    match self {
      Type::Struct(s) => s
        .fields
        .iter()
        .all(|field| field.field_type.unknown_only_from_errors()),
      Type::Enum(e) => e
        .variants
        .iter()
        .all(|variant| variant.inner_type.unknown_only_from_errors()),
      Type::Function(signature) | Type::BoxedFunction(signature) => {
        signature.return_type.unknown_only_from_errors()
          && signature
            .args
            .iter()
            .all(|(arg, _)| arg.var_type.unknown_only_from_errors())
      }
      Type::Array(size, inner_type) => {
        size.as_ref().is_some_and(|s| s.is_resolved())
          && inner_type.unknown_only_from_errors()
      }
      _ => true,
    }
  }
  pub(crate) fn is_attributable(&self) -> bool {
    match self {
      Type::F32 | Type::I32 | Type::U32 | Type::Bool => true,
      Type::Struct(s) => match &*s.abstract_ancestor.original_ancestor().name.0
      {
        "vec2" | "vec3" | "vec4" => {
          match s.fields.first().unwrap().field_type.unwrap_known() {
            Type::F32 | Type::I32 | Type::U32 => true,
            _ => false,
          }
        }
        _ => false,
      },
      _ => false,
    }
  }
  pub(crate) fn is_location_attributable(&self) -> bool {
    *self != Type::Bool && self.is_attributable()
  }
  /// Whether an entry input or output of this type, with `attributes`, has
  /// a WGSL form. A bool or bool vector with a location is passed as `u32`s
  /// where both sides are easl's (`located_bools`: vertex outputs and
  /// fragment inputs, see `host_encoding`; vertex inputs flatten), never as
  /// a fragment output, whose render target holds no bools; a bool can
  /// always be a builtin (`front-facing`).
  pub(crate) fn is_attributable_with(
    &self,
    attributes: &IOAttributes,
    located_bools: bool,
  ) -> bool {
    self.is_location_attributable()
      || (self.is_attributable() && attributes.builtin().is_some())
      || (located_bools
        && self.is_bool_scalar_or_vector()
        && attributes.builtin().is_none())
  }
  /// A `bool` or a bool vector.
  pub(crate) fn is_bool_scalar_or_vector(&self) -> bool {
    *self == Type::Bool || self.vector_element_type() == Some(Type::Bool)
  }
  pub(crate) fn is_vector(&self) -> bool {
    if let Type::Struct(s) = self
      && (&*s.name == "vec2" || &*s.name == "vec3" || &*s.name == "vec4")
    {
      true
    } else {
      false
    }
  }
  pub(crate) fn is_matrix(&self) -> bool {
    if let Type::Struct(s) = self {
      crate::compiler::functions::extract_mat_size(&s.name).is_some()
    } else {
      false
    }
  }
  /// Whether values of this type have a written form, which `string`
  /// writes and `parse` reads: everything but functions, closures, and the
  /// GPU and video handles. A part inference hasn't settled yet might be
  /// (the check after inference sees it settled).
  pub(crate) fn is_serializable(&self) -> bool {
    let part = |state: &TypeState| {
      state.with_dereferenced(|state| match state {
        TypeState::Known(t) => t.is_serializable(),
        _ => true,
      })
    };
    match self {
      Type::Unit
      | Type::F32
      | Type::I32
      | Type::U32
      | Type::Bool
      | Type::String => true,
      Type::Struct(_) if self.matrix_dimensions().is_some() => true,
      Type::Struct(s) => {
        !s.abstract_ancestor.opaque
          && s.fields.iter().all(|field| part(&field.field_type))
      }
      Type::Enum(e) => {
        e.variants.iter().all(|variant| part(&variant.inner_type))
      }
      Type::Array(Some(_), element) => part(element),
      Type::Array(None, _)
      | Type::Function(_)
      | Type::BoxedFunction(_)
      | Type::Skolem(_, _) => false,
    }
  }
  pub(crate) fn matrix_dimensions(&self) -> Option<(usize, usize)> {
    if let Type::Struct(s) = self {
      crate::compiler::functions::extract_mat_size(&s.name)
    } else {
      None
    }
  }
  pub(crate) fn vector_element_type(&self) -> Option<Type> {
    if let Type::Struct(s) = self
      && crate::compiler::functions::extract_vec_size(&s.name).is_some()
    {
      s.fields
        .first()?
        .field_type
        .with_dereferenced(|ts| match ts {
          TypeState::Known(t) => Some(t.clone()),
          _ => None,
        })
    } else {
      None
    }
  }
  /// An integer scalar, or a vector of integers.
  pub(crate) fn is_integer_scalar_or_vector(&self) -> bool {
    matches!(self, Type::U32 | Type::I32)
      || matches!(self.vector_element_type(), Some(Type::U32 | Type::I32))
  }
  pub(crate) fn matrix_scalar_type(&self) -> Option<Type> {
    if let Type::Struct(s) = self
      && crate::compiler::functions::extract_mat_size(&s.name).is_some()
    {
      s.fields
        .first()?
        .field_type
        .with_dereferenced(|ts| match ts {
          TypeState::Known(t) => Some(t.clone()),
          _ => None,
        })
    } else {
      None
    }
  }
  pub(crate) fn is_vec3u(&self) -> bool {
    if let Type::Struct(s) = self
      && &*s.name == "vec3"
      && s
        .fields
        .get(0)
        .map(|f| f.field_type.unwrap_known() == Type::U32)
        .unwrap_or(false)
    {
      true
    } else {
      false
    }
  }
  pub(crate) fn is_vec4f(&self) -> bool {
    if let Type::Struct(s) = self
      && &*s.name == "vec4"
      && s
        .fields
        .get(0)
        .map(|f| f.field_type.unwrap_known() == Type::F32)
        .unwrap_or(false)
    {
      true
    } else {
      false
    }
  }
  pub fn walk_mut(&mut self, f: &impl Fn(&mut Self)) {
    f(self);
    match self {
      Type::Struct(s) => {
        for field in s.fields.iter_mut() {
          field.field_type.try_as_known_mut(|t| t.walk_mut(f));
        }
      }
      Type::Enum(e) => {
        for variant in e.variants.iter_mut() {
          variant.inner_type.try_as_known_mut(|t| t.walk_mut(f));
        }
      }
      Type::Function(signature) | Type::BoxedFunction(signature) => {
        signature.return_type.try_as_known_mut(|t| t.walk_mut(f));
        for (arg, _) in signature.args.iter_mut() {
          arg.var_type.try_as_known_mut(|t| t.walk_mut(f));
        }
      }
      Type::Array(_, inner_type) => {
        inner_type.try_as_known_mut(|t| t.walk_mut(f));
      }
      _ => {}
    }
  }
}

/// A readable, identifier-safe name for a boxed function type, from its
/// signature (`fnval_f32_to_f32`). Only used for names minted between boxing
/// and defunctionalization (monomorphization / overload-separation suffixes);
/// no emitted code ever contains it.
fn boxed_function_name(
  f: &FunctionSignature,
  names: &mut NameContext,
  target: CompilerTarget,
) -> String {
  let mut name = "fnval".to_string();
  for (arg, _) in f.args.iter() {
    name += "_";
    name += &arg
      .var_type
      .unwrap_known()
      .monomorphized_name(names, target);
  }
  name += "_to_";
  name += &f
    .return_type
    .unwrap_known()
    .monomorphized_name(names, target);
  compile_word(name.into())
}

pub(crate) fn extract_type_annotation_ast(
  exp: EaslTree,
) -> (Option<EaslTree>, EaslTree) {
  if let EaslTree::Inner(
    (_, EncloserOrOperator::Operator(Operator::TypeAscription)),
    mut children,
  ) = exp
  {
    (Some(children.remove(1)), children.remove(0))
  } else {
    (None, exp)
  }
}

pub(crate) fn extract_type_annotation(
  exp: EaslTree,
  typedefs: &TypeDefs,
  skolems: &Vec<(Arc<str>, Vec<TypeConstraint>)>,
) -> CompileResult<(Option<AbstractType>, EaslTree)> {
  let (t, value) = extract_type_annotation_ast(exp);
  Ok((
    t.map(|t| AbstractType::from_easl_tree(t, typedefs, skolems))
      .map_or(Ok(None), |v| v.map(Some))?,
    value,
  ))
}

#[derive(Debug, Clone)]
pub struct ExpTypeInfo {
  pub kind: TypeState,
  pub ownership: Ownership,
  pub(crate) is_globally_bound: bool,
  pub(crate) subtree_fully_typed: bool,
  pub errored: bool,
  pub(crate) fully_known_cached: bool,
  pub(crate) already_constrained_against_signatures: bool,
  pub(crate) already_match_breaks_extracted: bool,
  /// Scratch index used by `defunctionalize_boxed_functions` to associate
  /// flow-analysis data with each node of a function instance's body. Not
  /// identity (excluded from `PartialEq`) and meaningless outside that pass.
  pub(crate) defun_slot: Option<u32>,
}

impl PartialEq for ExpTypeInfo {
  /// Only the type itself, its ownership, and global-boundedness are
  /// identity; the remaining fields are traversal memoization state and two
  /// values differing only there denote the same type.
  fn eq(&self, other: &Self) -> bool {
    self.kind == other.kind
      && self.ownership == other.ownership
      && self.is_globally_bound == other.is_globally_bound
  }
}

impl Deref for ExpTypeInfo {
  type Target = TypeState;

  fn deref(&self) -> &Self::Target {
    &self.kind
  }
}

impl DerefMut for ExpTypeInfo {
  fn deref_mut(&mut self) -> &mut Self::Target {
    &mut self.kind
  }
}

impl From<TypeState> for ExpTypeInfo {
  fn from(kind: TypeState) -> Self {
    ExpTypeInfo {
      kind,
      ownership: Ownership::Owned,
      subtree_fully_typed: false,
      fully_known_cached: false,
      is_globally_bound: false,
      errored: false,
      already_constrained_against_signatures: false,
      already_match_breaks_extracted: false,
      defun_slot: None,
    }
  }
}

impl ExpTypeInfo {
  pub(crate) fn is_fully_known(&mut self) -> bool {
    if self.fully_known_cached {
      return true;
    }
    if self.check_is_fully_known() {
      self.fully_known_cached = true;
    }
    self.fully_known_cached
  }
}

#[derive(Debug, Clone)]
pub enum TypeState {
  Unknown,
  /// Unknown because of an error already reported: an unbound name's type
  /// starts here, and inference passes it on wherever it would pass on
  /// `Unknown`. It behaves exactly like `Unknown` otherwise; it only lets
  /// `find_untyped` leave out the expressions that error already explains,
  /// rather than reporting each as `CouldntInferTypes`.
  UnknownFromError,
  OneOf(Vec<Type>),
  Known(Type),
  UnificationVariable(Arc<RwLock<TypeState>>),
}
impl PartialEq for TypeState {
  /// Equality is semantic, not structural: both sides are fully
  /// dereferenced first, so a resolved `UnificationVariable` compares equal
  /// to the bare state it resolves to. Representation details of how a type
  /// arrived (through unification or directly) are not part of its
  /// identity.
  fn eq(&self, other: &Self) -> bool {
    self.with_dereferenced(|a| {
      other.with_dereferenced(|b| match (a, b) {
        (TypeState::Unknown, TypeState::Unknown) => true,
        (TypeState::UnknownFromError, TypeState::UnknownFromError) => true,
        (TypeState::OneOf(a), TypeState::OneOf(b)) => a == b,
        (TypeState::Known(a), TypeState::Known(b)) => a == b,
        (TypeState::UnificationVariable(_), _)
        | (_, TypeState::UnificationVariable(_)) => {
          unreachable!("with_dereferenced yielded a unification variable")
        }
        _ => false,
      })
    })
  }
}

impl TypeState {
  /// `Type::for_each_function_signature_mut` over every type this state
  /// could be.
  pub(crate) fn for_each_function_signature_mut(
    &mut self,
    visit: &mut impl FnMut(&mut FunctionSignature),
  ) {
    match self {
      TypeState::Unknown | TypeState::UnknownFromError => {}
      TypeState::OneOf(types) => {
        for t in types.iter_mut() {
          t.for_each_function_signature_mut(visit);
        }
      }
      TypeState::Known(t) => t.for_each_function_signature_mut(visit),
      TypeState::UnificationVariable(variable) => variable
        .write()
        .unwrap()
        .for_each_function_signature_mut(visit),
    }
  }
  pub(crate) fn as_fn_type_if_known(
    &mut self,
    err_fn: impl Fn() -> CompileError,
  ) -> CompileResult<Option<&mut FunctionSignature>> {
    if let TypeState::Known(t) = self {
      if let Type::Function(signature) = t {
        Ok(Some(signature))
      } else {
        Err(err_fn())
      }
    } else {
      Ok(None)
    }
  }
  pub fn check_is_fully_known(&self) -> bool {
    self.with_dereferenced(|typestate| {
      if let TypeState::Known(t) = typestate {
        t.check_is_fully_known()
      } else {
        false
      }
    })
  }
  /// Whether this state is `Unknown` or `UnknownFromError`.
  pub(crate) fn is_unknown(&self) -> bool {
    self.with_dereferenced(|typestate| {
      matches!(typestate, TypeState::Unknown | TypeState::UnknownFromError)
    })
  }
  /// Whether every part of this type that isn't known is
  /// `UnknownFromError`: whether fixing the errors it depends on would be
  /// all it takes to know it.
  pub(crate) fn unknown_only_from_errors(&self) -> bool {
    self.with_dereferenced(|typestate| match typestate {
      TypeState::UnknownFromError => true,
      TypeState::Known(t) => t.unknown_only_from_errors(),
      _ => false,
    })
  }
  pub(crate) fn unwrap_known(&self) -> Type {
    self.with_dereferenced(|typestate| {
      if let TypeState::Known(t) = typestate {
        t.clone()
      } else {
        panic!("unwrapped non-Known TypeState \"{typestate:?}\"")
      }
    })
  }
  /// Runs `f` on the known type in place, without cloning it; panics, like
  /// `unwrap_known`, if the type isn't known.
  pub(crate) fn with_known<T>(&self, f: impl FnOnce(&Type) -> T) -> T {
    self.with_dereferenced(|typestate| match typestate {
      TypeState::Known(t) => f(t),
      _ => panic!("unwrapped non-Known TypeState \"{typestate:?}\""),
    })
  }
  /// Whether the type is known and satisfies `f`, without cloning it.
  pub(crate) fn is_known_and(&self, f: impl FnOnce(&Type) -> bool) -> bool {
    self.with_dereferenced(
      |typestate| matches!(typestate, TypeState::Known(t) if f(t)),
    )
  }
  pub(crate) fn try_unwrap_known(&self) -> Option<Type> {
    self.with_dereferenced(|typestate| {
      if let TypeState::Known(t) = typestate {
        Some(t.clone())
      } else {
        None
      }
    })
  }
  pub(crate) fn as_known_mut<O>(
    &mut self,
    f: impl FnOnce(&mut Type) -> O,
  ) -> O {
    self.with_dereferenced_mut(|typestate| {
      if let TypeState::Known(t) = typestate {
        f(t)
      } else {
        panic!("as_known_mut on a non-Known TypeState")
      }
    })
  }
  pub(crate) fn try_as_known_mut<O>(
    &mut self,
    f: impl FnOnce(&mut Type) -> O,
  ) -> Option<O> {
    self.with_dereferenced_mut(|typestate| {
      if let TypeState::Known(t) = typestate {
        Some(f(t))
      } else {
        None
      }
    })
  }
  pub(crate) fn fresh_unification_variable() -> Self {
    TypeState::UnificationVariable(Arc::new(RwLock::new(TypeState::Unknown)))
  }
  pub(crate) fn with_dereferenced<T>(&self, f: impl FnOnce(&Self) -> T) -> T {
    match self {
      TypeState::UnificationVariable(var) => {
        (&*var.read().unwrap()).with_dereferenced(f)
      }
      other => f(other),
    }
  }
  pub(crate) fn with_dereferenced_mut<T>(
    &mut self,
    f: impl FnOnce(&mut Self) -> T,
  ) -> T {
    match self {
      TypeState::UnificationVariable(var) => {
        (&mut *var.write().unwrap()).with_dereferenced_mut(f)
      }
      other => f(other),
    }
  }
  /// Replaces this type-state — and every type-state nested inside it — with an
  /// owned copy that follows and collapses each `UnificationVariable`, so no
  /// `Arc<RwLock<TypeState>>` remains shared with any other value.
  ///
  /// Monomorphization clones a generic function body with `derived_from` (a
  /// shallow clone that shares unification-variable Arcs). Without this,
  /// `replace_skolems`' `with_dereferenced_mut` rewrites a skolem *through* a
  /// shared Arc, so one specialization's substitution leaks into another that
  /// shares the same lingering inferred type — e.g. the `(zeroed-array)` local
  /// in a generic `map` body, whose element type is a unification variable
  /// resolved to the element generic. Snapshotting each clone before
  /// substitution gives it independent types.
  pub(crate) fn snapshot_owned(&mut self) {
    let mut resolved = self.with_dereferenced(|ts| ts.clone());
    match &mut resolved {
      TypeState::Known(t) => t.snapshot_nested_type_states(),
      TypeState::OneOf(ts) => {
        for t in ts.iter_mut() {
          t.snapshot_nested_type_states();
        }
      }
      TypeState::Unknown
      | TypeState::UnknownFromError
      | TypeState::UnificationVariable(_) => {}
    }
    *self = resolved;
  }
  pub(crate) fn are_compatible<'a>(a: &'a Self, b: &'a Self) -> bool {
    use TypeState::*;
    a.with_dereferenced(|a| {
      b.with_dereferenced(|b| match (a, b) {
        (Unknown | UnknownFromError, _) => true,
        (_, Unknown | UnknownFromError) => true,
        (UnificationVariable(_), _) => unreachable!(),
        (_, UnificationVariable(_)) => unreachable!(),
        (Known(a), Known(b)) => a.compatible(b),
        (OneOf(a), Known(b)) => b.compatible_with_any(a),
        (Known(a), OneOf(b)) => a.compatible_with_any(b),
        (OneOf(a), OneOf(b)) => {
          a.iter().find(|a| a.compatible_with_any(b)).is_some()
        }
      })
    })
  }
  pub(crate) fn constrain(
    &mut self,
    other: &TypeState,
    source_trace: &SourceTrace,
    errors: &mut ErrorLog,
  ) -> bool {
    if *self == *other {
      return false;
    }
    self.with_dereferenced_mut(move |mut this| {
      other.with_dereferenced(|other| {
        let result = match (&mut this, &other) {
          (TypeState::UnificationVariable(_), _)
          | (_, TypeState::UnificationVariable(_)) => unreachable!(),
          (_, TypeState::Unknown) => false,
          // An unknown type meeting one that's unknown from an error is
          // unknown from it too; any other state already says more.
          (TypeState::Unknown, TypeState::UnknownFromError) => {
            *this = TypeState::UnknownFromError;
            true
          }
          (_, TypeState::UnknownFromError) => false,
          (TypeState::Unknown | TypeState::UnknownFromError, _) => {
            std::mem::swap(this, &mut other.clone());
            true
          }
          (TypeState::Known(current_type), TypeState::Known(other_type)) => {
            if !current_type.compatible(&other_type) {
              errors.log(CompileError::new(
                IncompatibleTypes(this.clone().into(), other.clone().into()),
                source_trace.clone(),
              ));
              false
            } else {
              match (current_type, other_type) {
                (
                  Type::Function(signature),
                  Type::Function(other_signature),
                ) => {
                  let mut anything_changed = signature.return_type.constrain(
                    &other_signature.return_type.kind,
                    source_trace,
                    errors,
                  );
                  for ((t, _), (other_t, _)) in
                    signature.args.iter_mut().zip(other_signature.args.iter())
                  {
                    let changed = t.var_type.constrain(
                      &other_t.var_type.kind,
                      source_trace,
                      errors,
                    );
                    anything_changed |= changed;
                  }
                  anything_changed
                }
                (Type::Struct(s), Type::Struct(other_s)) => {
                  let mut anything_changed = false;
                  for (t, other_t) in
                    s.fields.iter_mut().zip(other_s.fields.iter())
                  {
                    let changed = t.field_type.constrain(
                      &other_t.field_type.kind,
                      source_trace,
                      errors,
                    );
                    anything_changed |= changed;
                  }
                  anything_changed
                }
                (Type::Enum(e), Type::Enum(other_e)) => {
                  let mut anything_changed = false;
                  for (v, other_v) in
                    e.variants.iter_mut().zip(other_e.variants.iter())
                  {
                    let changed = v.inner_type.constrain(
                      &other_v.inner_type.kind,
                      source_trace,
                      errors,
                    );
                    anything_changed |= changed;
                  }
                  anything_changed
                }
                (
                  Type::Array(size, inner_type),
                  Type::Array(other_size, other_inner_type),
                ) => {
                  let mut anything_changed = inner_type.constrain(
                    &other_inner_type.kind,
                    source_trace,
                    errors,
                  );
                  if let Some(other_size) = other_size {
                    if let Some(size) = size.as_mut() {
                      match size.constrain(other_size, source_trace) {
                        Ok(changed) => {
                          anything_changed |= changed;
                        }
                        Err(e) => errors.log(e),
                      }
                    } else {
                      *size = Some(other_size.clone());
                      anything_changed = true;
                    }
                  }
                  anything_changed
                }
                _ => false,
              }
            }
          }
          (
            TypeState::OneOf(possibilities),
            TypeState::OneOf(other_possibilities),
          ) => {
            let mut new_possibilities = vec![];
            let mut changed = false;
            for possibility in possibilities {
              if possibility.compatible_with_any(other_possibilities) {
                new_possibilities.push(possibility.clone());
              } else {
                changed = true;
              }
            }
            std::mem::swap(
              this,
              &mut TypeState::OneOf(new_possibilities).simplified(),
            );
            changed
          }
          (TypeState::OneOf(possibilities), TypeState::Known(t)) => {
            let compatible = t.filter_compatibles(&possibilities);
            if !compatible.is_empty() {
              // Progress only if the candidates actually narrowed: a set
              // that stays the same (say, while an error elsewhere keeps the
              // other side from resolving) must not keep inference looping.
              let narrowed = TypeState::OneOf(compatible).simplified();
              let changed = narrowed != *this;
              *this = narrowed;
              changed
            } else {
              errors.log(CompileError::new(
                IncompatibleTypes(this.clone().into(), other.clone().into()),
                source_trace.clone(),
              ));
              false
            }
          }
          (TypeState::Known(t), TypeState::OneOf(possibilities)) => {
            let compatible = t.filter_compatibles(&possibilities);
            if compatible.is_empty() {
              errors.log(CompileError::new(
                IncompatibleTypes(this.clone().into(), other.clone().into()),
                source_trace.clone(),
              ));
              false
            } else if let Type::Function(signature) = t
              && signature.abstract_ancestor.is_none()
            {
              // A function type with no definition behind it (from a type
              // ascription) narrows the candidates rather than replacing
              // them, so the chosen function keeps its definition.
              let mut narrowed = TypeState::OneOf(compatible).simplified();
              narrowed.constrain(
                &TypeState::Known(t.clone()),
                source_trace,
                errors,
              );
              let changed = narrowed != *this;
              *this = narrowed;
              changed
            } else {
              false
            }
          }
        };
        this.simplify();
        result
      })
    })
  }
  /// `constrain` against a state the caller no longer needs: when this
  /// state is still unknown, `other` is moved in rather than cloned.
  pub(crate) fn constrain_owned(
    &mut self,
    other: TypeState,
    source_trace: &SourceTrace,
    errors: &mut ErrorLog,
  ) -> bool {
    if matches!(
      other,
      TypeState::Unknown
        | TypeState::UnknownFromError
        | TypeState::UnificationVariable(_)
    ) || !self.with_dereferenced(|this| this.is_unknown())
    {
      return self.constrain(&other, source_trace, errors);
    }
    self.with_dereferenced_mut(|this| *this = other.simplified());
    true
  }
  pub(crate) fn mutually_constrain(
    &mut self,
    other: &mut TypeState,
    source_trace: &SourceTrace,
    errors: &mut ErrorLog,
  ) -> bool {
    let self_changed = self.constrain(other, source_trace, errors);
    let other_changed = other.constrain(self, source_trace, errors);
    self_changed || other_changed
  }
  pub(crate) fn constrain_fn_by_return_type(
    &mut self,
    return_type: &TypeState,
    source_trace: &SourceTrace,
    errors: &mut ErrorLog,
  ) -> bool {
    self.with_dereferenced_mut(|typestate| {
      if let TypeState::OneOf(possibilities) = typestate {
        let kept: Vec<bool> = possibilities
          .iter()
          .map(|possibility| match possibility {
            Type::Function(signature) => TypeState::are_compatible(
              &signature.return_type.kind,
              return_type,
            ),
            _ => true,
          })
          .collect();
        if !kept.contains(&true) {
          errors.log(CompileError::new(
            IncompatibleTypes(
              typestate.clone().into(),
              return_type.clone().into(),
            ),
            source_trace.clone(),
          ));
          false
        } else {
          let anything_changed = kept.contains(&false);
          let mut kept = kept.into_iter();
          possibilities.retain(|_| kept.next().unwrap());
          typestate.simplify();
          anything_changed
        }
      } else {
        false
      }
    })
  }
  pub(crate) fn constrain_fn_by_argument_types(
    &mut self,
    mut arg_types: Vec<&mut TypeState>,
    source_trace: &SourceTrace,
    errors: &mut ErrorLog,
  ) -> bool {
    self.with_dereferenced_mut(|typestate| match typestate {
      TypeState::OneOf(possibilities) => {
        let mut anything_changed = false;
        let mut kept = Vec::with_capacity(possibilities.len());
        for possibility in possibilities.iter() {
          let keep = match possibility {
            Type::Function(signature) => {
              signature.are_args_compatible(&arg_types)
            }
            Type::Array(_, _) => {
              arg_types.len() == 1
                && TypeState::are_compatible(
                  &arg_types[0],
                  &TypeState::OneOf(vec![Type::U32, Type::I32]),
                )
            }
            Type::Struct(_)
              if possibility.is_vector() || possibility.is_matrix() =>
            {
              arg_types.len() == 1
                && TypeState::are_compatible(
                  &arg_types[0],
                  &TypeState::OneOf(vec![Type::U32, Type::I32]),
                )
            }
            _ => {
              errors.log(CompileError::new(
                ExpectedFunctionFoundNonFunction,
                source_trace.clone(),
              ));
              kept.push(false);
              continue;
            }
          };
          anything_changed |= !keep;
          kept.push(keep);
        }
        if !kept.contains(&true) {
          errors.log(CompileError::new(
            FunctionArgumentTypesIncompatible {
              f: typestate.clone().into(),
              args: arg_types.into_iter().map(|t| t.clone().into()).collect(),
            },
            source_trace.clone(),
          ));
          false
        } else {
          let mut kept = kept.into_iter();
          possibilities.retain(|_| kept.next().unwrap());
          typestate.simplify();
          anything_changed
        }
      }
      TypeState::Known(t) => match t {
        Type::Function(signature) => {
          if !signature.are_args_compatible(&arg_types) {
            errors.log(CompileError::new(
              FunctionArgumentTypesIncompatible {
                f: typestate.clone().into(),
                args: arg_types.into_iter().map(|t| t.clone().into()).collect(),
              },
              source_trace.clone(),
            ));
            false
          } else {
            signature.mutually_constrain_arguments(
              arg_types,
              source_trace.clone(),
              errors,
            )
          }
        }
        Type::Array(_, _) => {
          if arg_types.len() == 1 {
            arg_types[0].constrain(
              &TypeState::OneOf(vec![Type::I32, Type::U32]),
              source_trace,
              errors,
            )
          } else {
            errors.log(CompileError::new(
              ArrayLookupInvalidArity(arg_types.len()),
              source_trace.clone(),
            ));
            false
          }
        }
        Type::Struct(_) if t.is_vector() || t.is_matrix() => {
          if arg_types.len() == 1 {
            arg_types[0].constrain(
              &TypeState::OneOf(vec![Type::I32, Type::U32]),
              source_trace,
              errors,
            )
          } else {
            errors.log(CompileError::new(
              ArrayLookupInvalidArity(arg_types.len()),
              source_trace.clone(),
            ));
            false
          }
        }
        _ => {
          errors.log(CompileError::new(
            ExpectedFunctionFoundNonFunction,
            source_trace.clone(),
          ));
          false
        }
      },
      TypeState::Unknown | TypeState::UnknownFromError => false,
      TypeState::UnificationVariable(_) => unreachable!(),
    })
  }
  pub fn simplify(&mut self) {
    if let TypeState::OneOf(possibilities) = self {
      if possibilities.len() == 1 {
        *self = possibilities.remove(0).known();
      }
    }
  }
  pub(crate) fn simplified(mut self) -> Self {
    self.simplify();
    self
  }
  pub(crate) fn monomorphized_name(
    &self,
    names: &mut NameContext,
    target: CompilerTarget,
  ) -> String {
    self.unwrap_known().monomorphized_name(names, target)
  }
  pub(crate) fn replace_skolems_with_unification_variables(
    &mut self,
    replacements: &HashMap<Arc<str>, ExpTypeInfo>,
    const_replacements: &HashMap<Arc<str>, ConstGenericValue>,
  ) {
    if let Some(replacement) =
      self.with_dereferenced_mut(|typestate| match typestate {
        TypeState::OneOf(types) => {
          for t in types.iter_mut() {
            t.replace_skolems_with_unification_variables(
              replacements,
              const_replacements,
            );
          }
          None
        }
        TypeState::Known(t) => {
          if let Type::Skolem(name, _) = t
            && let Some(replacement) = replacements.get(name)
          {
            Some(replacement.kind.clone())
          } else {
            t.replace_skolems_with_unification_variables(
              replacements,
              const_replacements,
            );
            None
          }
        }
        _ => None,
      })
    {
      *self = replacement;
    }
  }
}

#[derive(Debug, Clone, Copy, PartialEq)]
pub enum VariableKind {
  Let,
  Var,
  Override,
}

impl VariableKind {
  pub fn compile(self) -> &'static str {
    match self {
      VariableKind::Let => "let",
      VariableKind::Var => "var",
      VariableKind::Override => "override",
    }
  }
}

#[derive(Debug, Clone, PartialEq)]
pub struct Variable {
  pub kind: VariableKind,
  pub(crate) var_type: ExpTypeInfo,
}

impl Variable {
  pub fn immutable(var_type: ExpTypeInfo) -> Self {
    Self {
      var_type,
      kind: VariableKind::Let,
    }
  }
  pub fn mutable(var_type: ExpTypeInfo) -> Self {
    Self {
      var_type,
      kind: VariableKind::Var,
    }
  }
  pub fn with_kind(mut self, kind: VariableKind) -> Self {
    self.kind = kind;
    self
  }
}

#[derive(Debug, Clone, PartialEq)]
pub(crate) enum TypeConstraintKind {
  Scalar,
  ScalarOrBool,
  Integer,
  /// An integer or a bool: what `&`, `|`, and `^` take.
  IntegerOrBool,
  Function,
  /// Any enum (for the builtin enum `==`/`!=`; not writable in source).
  Enum,
  /// Types whose values have a written form `parse` reads
  /// (`Type::is_serializable`).
  Serializable,
}

#[derive(Debug, Clone, PartialEq)]
pub struct TypeConstraint {
  kind: TypeConstraintKind,
  args: Vec<Vec<TypeConstraint>>,
}

impl TypeConstraint {
  pub fn name(&self) -> String {
    match self.kind {
      TypeConstraintKind::Scalar => "Scalar",
      TypeConstraintKind::ScalarOrBool => "ScalarOrBool",
      TypeConstraintKind::Integer => "Integer",
      TypeConstraintKind::IntegerOrBool => "IntegerOrBool",
      TypeConstraintKind::Function => "Function",
      TypeConstraintKind::Enum => "Enum",
      TypeConstraintKind::Serializable => "Serializable",
    }
    .to_string()
  }
  pub fn scalar() -> Self {
    Self {
      kind: TypeConstraintKind::Scalar,
      args: vec![],
    }
  }
  pub(crate) fn scalar_or_bool() -> Self {
    Self {
      kind: TypeConstraintKind::ScalarOrBool,
      args: vec![],
    }
  }
  pub fn integer() -> Self {
    Self {
      kind: TypeConstraintKind::Integer,
      args: vec![],
    }
  }
  pub(crate) fn integer_or_bool() -> Self {
    Self {
      kind: TypeConstraintKind::IntegerOrBool,
      args: vec![],
    }
  }
  pub fn function() -> Self {
    Self {
      kind: TypeConstraintKind::Function,
      args: vec![],
    }
  }
  pub fn enum_type() -> Self {
    Self {
      kind: TypeConstraintKind::Enum,
      args: vec![],
    }
  }
  pub(crate) fn serializable() -> Self {
    Self {
      kind: TypeConstraintKind::Serializable,
      args: vec![],
    }
  }
}

pub(crate) fn parse_type_constraint(
  ast: EaslTree,
  _typedefs: &TypeDefs,
  _generic_args: &Vec<Arc<str>>,
) -> CompileResult<TypeConstraint> {
  match ast {
    EaslTree::Leaf(position, name) => match name.as_str() {
      "Scalar" => Ok(TypeConstraint::scalar()),
      "ScalarOrBool" => Ok(TypeConstraint::scalar_or_bool()),
      "Integer" => Ok(TypeConstraint::integer()),
      "IntegerOrBool" => Ok(TypeConstraint::integer_or_bool()),
      "Serializable" => Ok(TypeConstraint::serializable()),
      _ => err(TypeConstraintsNotYetSupported, position.into()),
    },
    EaslTree::Inner(
      (position, EncloserOrOperator::Operator(Operator::TypeAscription)),
      _children,
    ) => {
      err(TypeConstraintsNotYetSupported, position.into())
      /*let source_trace: SourceTrace = position.into();
      let mut children_iter = children.into_iter();
      let name = if let EaslTree::Leaf(_, name) =
        children_iter.next().ok_or_else(|| {
          CompileError::new(InvalidTypeConstraint, source_trace.clone())
        })? {
        name.into()
      } else {
        return err(InvalidTypeConstraint, source_trace);
      };
      let args = children_iter
        .map(|child_ast| {
          AbstractType::from_easl_tree(
            child_ast,
            structs,
            aliases,
            generic_args,
          )
        })
        .collect::<CompileResult<Vec<AbstractType>>>()?;
      Ok(TypeConstraint { name, args })*/
    }
    _ => err(InvalidTypeConstraint, ast.position().clone().into()),
  }
}

#[derive(Debug, Clone, PartialEq)]
pub(crate) enum GenericArgument {
  Type(Vec<TypeConstraint>),
  Constant,
}

impl GenericArgument {
  pub(crate) fn type_constraints(&self) -> Vec<TypeConstraint> {
    match self {
      GenericArgument::Type(type_constraints) => type_constraints.clone(),
      GenericArgument::Constant => vec![],
    }
  }
}

#[derive(Debug, Clone, PartialEq)]
pub(crate) enum GenericArgumentValue {
  Type(ExpTypeInfo),
  Constant(ConstGenericValue),
}

pub(crate) fn parse_generic_argument(
  ast: EaslTree,
  typedefs: &TypeDefs,
  generic_args: &Vec<Arc<str>>,
) -> CompileResult<(Arc<str>, GenericArgument, SourceTrace)> {
  match ast {
    EaslTree::Leaf(pos, generic_name) => Ok((
      generic_name.into(),
      GenericArgument::Type(vec![]),
      pos.into(),
    )),
    EaslTree::Inner(
      (position, EncloserOrOperator::Operator(Operator::TypeAscription)),
      mut children,
    ) => {
      if children.len() < 2 {
        return err(
          InvalidDefn("Invalid generic name".into()),
          position.into(),
        );
      }
      let bounds_tree = children.remove(1);
      if let EaslTree::Leaf(_, generic_name) = children.remove(0) {
        if let EaslTree::Leaf(ref pos, ref constraint_name) = bounds_tree {
          if constraint_name == "u32" {
            return Ok((
              generic_name.into(),
              GenericArgument::Constant,
              pos.clone().into(),
            ));
          }
        }
        match bounds_tree {
          EaslTree::Inner(
            (pos, EncloserOrOperator::Encloser(Encloser::Square)),
            bound_children,
          ) => Ok((
            generic_name.into(),
            GenericArgument::Type(
              bound_children
                .into_iter()
                .map(|child_ast| {
                  parse_type_constraint(child_ast, typedefs, generic_args)
                })
                .collect::<CompileResult<_>>()?,
            ),
            pos.into(),
          )),
          other => {
            let pos = other.position().into();
            Ok((
              generic_name.into(),
              GenericArgument::Type(vec![parse_type_constraint(
                other,
                typedefs,
                generic_args,
              )?]),
              pos,
            ))
          }
        }
      } else {
        err(InvalidDefn("Invalid generic name".into()), position.into())
      }
    }
    _ => err(
      InvalidDefn("Invalid generic name".into()),
      ast.position().clone().into(),
    ),
  }
}

#[derive(Debug)]
pub(crate) struct LocalContext<P: Deref<Target = Program>> {
  pub variables: HashMap<Arc<str>, (Variable, SourceTrace)>,
  pub(crate) enclosing_function_types: Vec<TypeState>,
  pub(crate) inside_pattern: bool,
  pub program: P,
}

impl<P: Deref<Target = Program>> LocalContext<P> {
  pub fn empty(program: P) -> Self {
    Self {
      variables: HashMap::new(),
      enclosing_function_types: vec![],
      inside_pattern: false,
      program,
    }
  }
  /// A context for a function body whose function has `const_generics`,
  /// which the body reads as immutable `u32` values.
  pub(crate) fn with_const_generics(
    program: P,
    const_generics: &[Arc<str>],
  ) -> Self {
    let mut context = Self::empty(program);
    for name in const_generics {
      context.bind(
        name,
        Variable::immutable(Type::U32.known().into()),
        SourceTrace::empty(),
      );
    }
    context
  }
  pub(crate) fn push_enclosing_function_type(&mut self, typestate: TypeState) {
    self.enclosing_function_types.push(typestate);
  }
  pub(crate) fn pop_enclosing_function_type(&mut self) {
    self.enclosing_function_types.pop();
  }
  pub(crate) fn enclosing_function_type(&mut self) -> Option<&mut TypeState> {
    self.enclosing_function_types.last_mut()
  }
  pub fn bind(&mut self, name: &str, v: Variable, s: SourceTrace) {
    self.variables.insert(name.into(), (v, s));
  }
  pub(crate) fn unbind(&mut self, name: &str) -> Option<Variable> {
    self
      .variables
      .remove(name)
      //.unwrap_or_else(|| panic!("failed to unbind {name}"))
      .map(|x| x.0)
  }
  pub(crate) fn is_bound(&self, name: &str) -> bool {
    self.variables.contains_key(name)
      || self.program.names_functions(name)
      || self
        .program
        .top_level_vars
        .iter()
        .find(|top_level_var| &*top_level_var.name == name)
        .is_some()
      || self
        .program
        .typedefs
        .enums
        .iter()
        .find(|e| e.has_unit_variant_named(name))
        .is_some()
  }
  pub(crate) fn is_globally_bound(&self, name: &str) -> bool {
    self.program.names_functions(name)
      || self
        .program
        .top_level_vars
        .iter()
        .find(|top_level_var| &*top_level_var.name == name)
        .is_some()
      || self
        .program
        .typedefs
        .enums
        .iter()
        .find(|e| e.has_unit_variant_named(name))
        .is_some()
  }
  pub(crate) fn get_variable_kind(&self, name: &str) -> VariableKind {
    self
      .variables
      .get(name)
      .map(|(var, _)| var.kind.clone())
      .or(
        self
          .program
          .top_level_vars
          .iter()
          .find_map(|v| (&*v.name == name).then(|| v.variable_kind())),
      )
      .unwrap_or_else(|| {
        panic!(
          "compiler bug: variable {name:?} not found in local context \
           (in-scope: {:?})",
          self.variables.keys().collect::<Vec<_>>()
        )
      })
  }
  pub(crate) fn get_name_definition_source(
    &self,
    name: &str,
  ) -> Option<NameDefinitionSource> {
    self
      .variables
      .get(name)
      .map(|(_, source_trace)| {
        NameDefinitionSource::LocalBinding(source_trace.primary_path())
      })
      .or(self.program.top_level_vars.iter().find_map(|v| {
        (&*v.name == name).then(|| {
          NameDefinitionSource::GlobalBinding(v.source_trace.primary_path())
        })
      }))
  }
}

#[derive(Debug, Clone, PartialEq)]
pub enum NameDefinitionSource {
  BuiltInFunction(Vec<usize>),
  Defn(Vec<Vec<usize>>),
  Struct(Vec<usize>),
  Enum(Vec<usize>),
  GlobalBinding(Vec<usize>),
  LocalBinding(Vec<usize>),
}

pub(crate) type ImmutableProgramLocalContext<'p> = LocalContext<&'p Program>;

pub(crate) type MutableProgramLocalContext<'p> = LocalContext<&'p mut Program>;
impl<'p> MutableProgramLocalContext<'p> {
  pub(crate) fn get_variable_ownership(&self, name: &str) -> Option<Ownership> {
    if let Some((var, _)) = self.variables.get(name) {
      Some(var.var_type.ownership)
    } else {
      None
    }
  }
  fn get_typestate_mut(
    &mut self,
    name: &str,
    source_trace: SourceTrace,
  ) -> CompileResult<Result<&mut TypeState, TypeState>> {
    if let Some((var, _)) = self.variables.get_mut(name) {
      Ok(Ok(&mut var.var_type))
    } else if let Some(top_level_var) = self
      .program
      .top_level_vars
      .iter_mut()
      .find(|var| &*var.name == name)
    {
      Ok(Err(top_level_var.var_type.clone().known()))
    } else if let Some(e) = self
      .program
      .typedefs
      .enums
      .iter()
      .find(|e| e.has_unit_variant_named(name))
    {
      Ok(Err(
        Type::Enum(AbstractEnum::fill_generics_with_unification_variables(
          e.clone().into(),
          &self.program.typedefs,
          source_trace,
        )?)
        .known(),
      ))
    } else {
      Err(CompileError::new(
        UnboundName(display_name(name).into()),
        source_trace,
      ))
    }
  }
  pub(crate) fn constrain_name_type(
    &mut self,
    name: &Arc<str>,
    source_trace: &SourceTrace,
    t: &mut ExpTypeInfo,
    errors: &mut ErrorLog,
  ) -> bool {
    if self.program.names_functions(name) {
      if t.already_constrained_against_signatures {
        return false;
      }
      t.already_constrained_against_signatures = true;
      match self.program.concrete_signatures(name, source_trace.clone()) {
        Err(e) => {
          errors.log(e);
          false
        }
        Ok(Some(signatures)) => {
          t.constrain_owned(TypeState::OneOf(signatures), source_trace, errors)
        }
        Ok(None) => panic!(),
      }
    } else {
      match self.get_typestate_mut(name, source_trace.clone()) {
        Ok(typestate) => match typestate {
          Ok(typestate) => {
            t.mutually_constrain(typestate, source_trace, errors)
          }
          // A fresh copy of a global's type (a generic unit variant gets
          // new unification variables each time): constraining it would be
          // discarded, so only constraining `t` is progress.
          Err(typestate) => t.constrain(&typestate, source_trace, errors),
        },
        Err(e) => {
          errors.log(e);
          false
        }
      }
    }
  }
}

#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub enum ConcreteArraySizeDescription {
  Literal(u32),
  Constant(String),
  Skolem(String),
  UnificationVariable(Option<u32>),
  Unsized,
}

impl From<ConcreteArraySize> for ConcreteArraySizeDescription {
  fn from(value: ConcreteArraySize) -> Self {
    match value {
      ConcreteArraySize::Literal(x) => Self::Literal(x),
      ConcreteArraySize::Constant(x) => Self::Constant(x.to_string()),
      ConcreteArraySize::Skolem(x) => Self::Skolem(x.to_string()),
      ConcreteArraySize::UnificationVariable(value) => {
        Self::UnificationVariable(
          if let Some(ConstGenericResolution::Literal(n)) =
            value.value.read().unwrap().clone()
          {
            Some(n)
          } else {
            None
          },
        )
      }
      ConcreteArraySize::Unsized => Self::Unsized,
    }
  }
}

impl Display for ConcreteArraySizeDescription {
  fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
    f.write_fmt(core::format_args!(
      "{}",
      match self {
        Self::Literal(size) => format!("{size}"),
        Self::Constant(name) => compile_word((**name).into()),
        Self::Unsized => String::new(),
        // A generic size reads as its name, and a size inference has
        // resolved as that size; one it hasn't yet is `?`, as an unknown
        // type is.
        Self::Skolem(name) => name.clone(),
        Self::UnificationVariable(Some(size)) => format!("{size}"),
        Self::UnificationVariable(None) => "?".to_string(),
      }
    ))
  }
}

#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub enum TypeDescription {
  Unit,
  F32,
  I32,
  U32,
  Bool,
  String,
  Struct(String),
  Enum(String),
  Function {
    arg_types: Vec<(TypeStateDescription, Vec<TypeConstraintDescription>)>,
    return_type: Box<TypeStateDescription>,
  },
  Skolem(String),
  Array(
    Option<ConcreteArraySizeDescription>,
    Box<TypeStateDescription>,
  ),
}
impl From<Type> for TypeDescription {
  fn from(t: Type) -> Self {
    match t {
      Type::Unit => Self::Unit,
      Type::F32 => Self::F32,
      Type::I32 => Self::I32,
      Type::U32 => Self::U32,
      Type::Bool => Self::Bool,
      Type::String => Self::String,
      Type::Struct(s) => Self::Struct(match &*s.name {
        "Texture2D" => format!(
          "(Texture2D {})",
          TypeStateDescription::from(s.fields[0].field_type.kind.clone())
            .to_string()
        ),
        // A vector or matrix of a known scalar, in easl's shorthand
        // (`vec2f`, `mat3x3u`), so types differing only in their element
        // are distinguishable.
        name
          if (extract_vec_size(name).is_some()
            || extract_mat_size_from_name(name).is_some())
            && let Some(suffix) = s
              .fields
              .first()
              .and_then(|field| field.field_type.kind.try_unwrap_known())
              .and_then(|element| scalar_suffix(&element)) =>
        {
          format!("{name}{suffix}")
        }
        _ => {
          let original = original_struct_definition(&s.abstract_ancestor);
          describe_generic_instance(
            &original.name.0,
            &original.generic_args,
            original.fields.iter().zip(s.fields.iter()).map(
              |(abstract_field, field)| {
                (&abstract_field.field_type, &field.field_type.kind)
              },
            ),
          )
        }
      }),
      Type::Function(f) | Type::BoxedFunction(f) => Self::Function {
        arg_types: f
          .args
          .into_iter()
          .map(|(var, constraints)| {
            (
              TypeStateDescription::from(var.var_type.kind),
              constraints
                .into_iter()
                .map(TypeConstraintDescription::from)
                .collect(),
            )
          })
          .collect(),
        return_type: TypeStateDescription::from(f.return_type.kind).into(),
      },
      Type::Skolem(name, _) => Self::Skolem(name.to_string()),
      Type::Array(array_size, t) => Self::Array(
        array_size.map(|size| size.into()),
        TypeStateDescription::from(t.kind).into(),
      ),
      Type::Enum(e) => Self::Enum({
        let original = original_enum_definition(&e.abstract_ancestor);
        describe_generic_instance(
          &original.name.0,
          &original.generic_args,
          original.variants.iter().zip(e.variants.iter()).map(
            |(abstract_variant, variant)| {
              (&abstract_variant.inner_type, &variant.inner_type.kind)
            },
          ),
        )
      }),
    }
  }
}

/// `name` applied to its generics as filled in `filled` (the generic's own
/// name where unfilled), or just `name` for a type without generics.
fn describe_abstract_instance(
  name: &str,
  generic_args: &[(Arc<str>, GenericArgument, SourceTrace)],
  filled: &HashMap<Arc<str>, AbstractType>,
) -> String {
  if generic_args.is_empty() {
    return name.to_string();
  }
  let args: Vec<String> = generic_args
    .iter()
    .map(|(generic, _, _)| {
      filled
        .get(generic)
        .map_or_else(|| generic.to_string(), AbstractType::describe)
    })
    .collect();
  format!("({name} {})", args.join(" "))
}

/// The definition a (possibly monomorphized or partially filled) struct comes
/// from, which still has all its generic arguments.
fn original_struct_definition(s: &AbstractStruct) -> &AbstractStruct {
  match &s.abstract_ancestor {
    Some(parent) => original_struct_definition(parent),
    None => s,
  }
}

fn original_enum_definition(e: &AbstractEnum) -> &AbstractEnum {
  match &e.abstract_ancestor {
    Some(parent) => original_enum_definition(parent),
    None => e,
  }
}

/// `name` applied to its generic arguments, `(Pair f32 u32)`, or just `name`
/// for a type without generics. Each argument is read off a concrete part
/// (`parts` pairs the definition's field or payload types with the
/// instance's); one not yet known is `?`.
fn describe_generic_instance<'a>(
  name: &str,
  generic_args: &[(Arc<str>, GenericArgument, SourceTrace)],
  parts: impl Iterator<Item = (&'a AbstractType, &'a TypeState)>,
) -> String {
  if generic_args.is_empty() {
    return name.to_string();
  }
  let mut bindings = HashMap::new();
  for (abstract_type, concrete) in parts {
    bind_generic_descriptions(abstract_type, concrete, &mut bindings);
  }
  let args: Vec<String> = generic_args
    .iter()
    .map(|(generic, _, _)| {
      bindings.remove(generic).unwrap_or_else(|| "?".to_string())
    })
    .collect();
  format!("({name} {})", args.join(" "))
}

/// Records how each generic in `abstract_type` is filled in `concrete`.
/// Display-only: tolerates unknown and mismatched types.
fn bind_generic_descriptions(
  abstract_type: &AbstractType,
  concrete: &TypeState,
  bindings: &mut HashMap<Arc<str>, String>,
) {
  let Some(concrete) = concrete.try_unwrap_known() else {
    return;
  };
  match (abstract_type, concrete) {
    (AbstractType::Generic(generic), concrete) => {
      bindings
        .entry(generic.clone())
        .or_insert_with(|| TypeDescription::from(concrete).to_string());
    }
    (AbstractType::AbstractStruct(abstract_struct), Type::Struct(s)) => {
      for (abstract_field, field) in
        abstract_struct.fields.iter().zip(&s.fields)
      {
        bind_generic_descriptions(
          &abstract_field.field_type,
          &field.field_type.kind,
          bindings,
        );
      }
    }
    (AbstractType::AbstractEnum(abstract_enum), Type::Enum(e)) => {
      for (abstract_variant, variant) in
        abstract_enum.variants.iter().zip(&e.variants)
      {
        bind_generic_descriptions(
          &abstract_variant.inner_type,
          &variant.inner_type.kind,
          bindings,
        );
      }
    }
    (
      AbstractType::AbstractArray {
        size, inner_type, ..
      },
      Type::Array(concrete_size, inner),
    ) => {
      if let AbstractArraySize::Generic(generic) = size
        && let Some(size) = concrete_size.as_ref().and_then(|s| s.as_literal())
      {
        bindings
          .entry(generic.clone())
          .or_insert_with(|| size.to_string());
      }
      bind_generic_descriptions(inner_type, &inner.kind, bindings);
    }
    _ => {}
  }
}
impl Display for TypeDescription {
  fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
    write!(
      f,
      "{}",
      match self {
        Self::Unit => "()".to_string(),
        Self::F32 => "f32".to_string(),
        Self::I32 => "i32".to_string(),
        Self::U32 => "u32".to_string(),
        Self::Bool => "bool".to_string(),
        Self::String => "String".to_string(),
        Self::Struct(name) => name.clone(),
        Self::Enum(name) => name.clone(),
        Self::Array(size, inner_type) => match size {
          Some(ConcreteArraySizeDescription::Unsized) | None => {
            format!("[{}]", inner_type.to_string())
          }
          Some(size) => format!("[{}: {}]", size, inner_type.to_string()),
        },
        Self::Function {
          arg_types,
          return_type,
        } => {
          format!(
            "(Fn [{}]: {})",
            arg_types
              .iter()
              .map(|(t, _)| t.to_string())
              .collect::<Vec<String>>()
              .join(" "),
            return_type.to_string()
          )
        }
        Self::Skolem(name) => name.to_string(),
      }
    )
  }
}

#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub enum TypeStateDescription {
  Unknown,
  OneOf(Vec<TypeDescription>),
  Known(TypeDescription),
}
impl From<TypeState> for TypeStateDescription {
  fn from(typestate: TypeState) -> Self {
    typestate.with_dereferenced(|typestate| match typestate {
      TypeState::Unknown | TypeState::UnknownFromError => Self::Unknown,
      TypeState::OneOf(items) => {
        Self::OneOf(items.iter().cloned().map(TypeDescription::from).collect())
      }
      TypeState::Known(t) => Self::Known(TypeDescription::from(t.clone())),
      TypeState::UnificationVariable(_) => unreachable!(),
    })
  }
}
impl Display for TypeStateDescription {
  fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
    write!(
      f,
      "{}",
      match self {
        Self::Unknown => "?".to_string(),
        Self::OneOf(items) => items
          .into_iter()
          .map(|t| t.to_string())
          .collect::<Vec<String>>()
          .join(" or "),
        Self::Known(t) => t.to_string(),
      }
    )
  }
}

#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub struct TypeConstraintDescription {
  pub name: String,
  pub args: Vec<String>,
}
impl From<TypeConstraint> for TypeConstraintDescription {
  fn from(constraint: TypeConstraint) -> Self {
    Self {
      name: constraint.name().to_string(),
      args: (0..constraint.args.len())
        .map(|i| ((65 + (i as u8)) as char).to_string().into())
        .collect(),
    }
  }
}
impl Display for TypeConstraintDescription {
  fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
    write!(
      f,
      "{}",
      if !self.args.is_empty() {
        format!(
          "({} {})",
          self.name,
          self
            .args
            .iter()
            .map(|arg| arg.to_string())
            .collect::<Vec<String>>()
            .join(" ")
        )
      } else {
        self.name.clone().to_string()
      }
    )
  }
}

#[cfg(test)]
mod tests {
  use super::*;

  /// Array sizes print as they'd be written: a number, a generic's name,
  /// or `?` while inference hasn't determined one.
  #[test]
  fn array_size_descriptions_read_like_source() {
    let array = |size| {
      TypeDescription::Array(
        Some(size),
        Box::new(TypeStateDescription::Known(TypeDescription::U32)),
      )
      .to_string()
    };
    assert_eq!(array(ConcreteArraySizeDescription::Literal(3)), "[3: u32]");
    assert_eq!(
      array(ConcreteArraySizeDescription::UnificationVariable(Some(3))),
      "[3: u32]"
    );
    assert_eq!(
      array(ConcreteArraySizeDescription::UnificationVariable(None)),
      "[?: u32]"
    );
    assert_eq!(
      array(ConcreteArraySizeDescription::Skolem("C".into())),
      "[C: u32]"
    );
  }
}
