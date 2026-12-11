use std::collections::{HashMap, HashSet};

use std::sync::Arc;

use crate::compiler::program::CompilerTarget;
use crate::{
  compiler::{
    annotation::extract_annotation,
    entry::IOAttributes,
    error::err,
    functions::is_vec_name,
    program::{NameContext, TypeDefs},
    types::{
      ConstGenericValue, GenericArgument, GenericArgumentValue, TypeConstraint,
      contains_name_leaf, extract_type_annotation_ast,
    },
    util::{compile_word, read_leaf},
  },
  parse::EaslTree,
};

use super::{
  error::{
    CompileError, CompileErrorKind::*, CompileResult, ErrorLog, SourceTrace,
  },
  types::{AbstractType, ExpTypeInfo, Type, TypeState},
};

#[derive(Debug, Clone, PartialEq)]
pub(crate) struct UntypedStructField {
  attributes: IOAttributes,
  name: Arc<str>,
  type_ast: EaslTree,
  source_trace: SourceTrace,
}

impl UntypedStructField {
  fn from_field_tree(ast: EaslTree, errors: &mut ErrorLog) -> Option<Self> {
    let source_trace = ast.position().clone().into();
    let path = ast.position().clone();
    let (type_ast, inner_ast) = extract_type_annotation_ast(ast);
    let Some(type_ast) = type_ast else {
      errors.log(CompileError::new(StructFieldMissingType, path.into()));
      return None;
    };
    let (name_ast, annotation) = extract_annotation(inner_ast, errors);
    let name_source = name_ast.position().into();
    let name = match read_leaf(name_ast) {
      Ok(name) => name,
      Err(e) => {
        errors.log(e);
        return None;
      }
    };
    let (attributes, leftovers) = if let Some(annotation) = annotation {
      IOAttributes::parse_from_annotation(
        annotation,
        Some((name.clone(), name_source)),
        errors,
      )
    } else {
      (IOAttributes::empty(path.into()), vec![])
    };
    if !leftovers.is_empty() {
      let mut source_trace = leftovers[0].1.clone();
      if let Some((_, secondary_source)) = &leftovers[0].2 {
        source_trace =
          source_trace.insert_as_secondary(secondary_source.clone());
      }
      for (_, secondary_source, value) in &leftovers[1..] {
        source_trace =
          source_trace.insert_as_secondary(secondary_source.clone());
        if let Some((_, secondary_source)) = value {
          source_trace =
            source_trace.insert_as_secondary(secondary_source.clone());
        }
      }
      errors.log(CompileError::new(
        InvalidStructFieldAnnotation,
        source_trace,
      ));
    }
    Some(Self {
      attributes,
      name,
      type_ast,
      source_trace,
    })
  }
  pub(crate) fn references_type_name(&self, name: &Arc<str>) -> bool {
    contains_name_leaf(&name, &self.type_ast)
  }
  pub(crate) fn assign_type(
    self,
    typedefs: &TypeDefs,
    skolems: &Vec<(Arc<str>, Vec<TypeConstraint>)>,
  ) -> CompileResult<AbstractStructField> {
    Ok(AbstractStructField {
      attributes: self.attributes,
      name: self.name,
      field_type: AbstractType::from_easl_tree(
        self.type_ast,
        typedefs,
        skolems,
      )?,
      source_trace: self.source_trace,
    })
  }
}

/// The name of the field of a variant's payload struct holding its `i`th
/// value (see `UntypedStruct::of_values`).
pub(crate) fn payload_field_name(i: usize) -> Arc<str> {
  format!("v{i}").into()
}

#[derive(Debug, Clone, PartialEq)]
pub(crate) struct UntypedStruct {
  pub name: (Arc<str>, SourceTrace),
  pub fields: Vec<UntypedStructField>,
  pub(crate) generic_args: Vec<(Arc<str>, GenericArgument, SourceTrace)>,
  pub source_trace: SourceTrace,
}

impl UntypedStruct {
  /// The payload struct of an enum variant holding several values, of
  /// `value_types` in order: fields `v0`, `v1`, … (see
  /// `UntypedEnum::pack_several_values`).
  pub(crate) fn of_values(
    name: (Arc<str>, SourceTrace),
    generic_args: Vec<(Arc<str>, GenericArgument, SourceTrace)>,
    value_types: Vec<EaslTree>,
    source_trace: SourceTrace,
  ) -> Self {
    Self {
      name,
      generic_args,
      fields: value_types
        .into_iter()
        .enumerate()
        .map(|(i, type_ast)| UntypedStructField {
          attributes: IOAttributes::empty(source_trace.clone()),
          name: payload_field_name(i),
          type_ast,
          source_trace: source_trace.clone(),
        })
        .collect(),
      source_trace,
    }
  }
  pub(crate) fn from_field_trees(
    name: (Arc<str>, SourceTrace),
    generic_args: Vec<(Arc<str>, GenericArgument, SourceTrace)>,
    field_asts: Vec<EaslTree>,
    source_trace: SourceTrace,
    errors: &mut ErrorLog,
  ) -> Self {
    Self {
      name,
      generic_args,
      fields: field_asts
        .into_iter()
        .filter_map(|field| UntypedStructField::from_field_tree(field, errors))
        .collect(),
      source_trace,
    }
  }
  pub(crate) fn references_type_name(&self, name: &Arc<str>) -> bool {
    self
      .fields
      .iter()
      .fold(false, |acc, field| acc || field.references_type_name(name))
  }
  pub(crate) fn assign_types(
    self,
    typedefs: &TypeDefs,
  ) -> CompileResult<AbstractStruct> {
    Ok(AbstractStruct {
      name: self.name,
      fields: self
        .fields
        .into_iter()
        .map(|field| {
          field.assign_type(
            typedefs,
            &self
              .generic_args
              .iter()
              .map(|(n, arg, _)| (n.clone(), arg.type_constraints()))
              .collect(),
          )
        })
        .collect::<CompileResult<Vec<AbstractStructField>>>()?,
      generic_args: self.generic_args.clone(),
      filled_generics: HashMap::new(),
      abstract_ancestor: None,
      source_trace: self.source_trace,
      opaque: false,
    })
  }
}

pub(crate) fn compiled_vec_or_mat_name(
  base_struct_name: &str,
  inner_type: Type,
) -> Option<Arc<str>> {
  match inner_type {
    Type::F32 => Some("f"),
    Type::I32 => Some("i"),
    Type::U32 => Some("u"),
    Type::Bool => Some("<bool>"),
    _ => None,
  }
  .map(|suffix| format!("{base_struct_name}{suffix}").into())
}

pub(crate) fn make_concrete_vec_type(
  rows: usize,
  scalar: Type,
  typedefs: &TypeDefs,
) -> Option<Type> {
  let vec_name: Arc<str> = format!("vec{rows}").into();
  let abs = typedefs
    .structs
    .iter()
    .find(|s| s.name.0 == vec_name)?
    .clone();
  AbstractStruct::fill_generics_ordered(
    Arc::new(abs),
    vec![GenericArgumentValue::Type(TypeState::Known(scalar).into())],
    typedefs,
    SourceTrace::empty(),
  )
  .ok()
  .map(Type::Struct)
}

pub(crate) fn indexable_vec_and_mat_types(typedefs: &TypeDefs) -> Vec<Type> {
  let mut results = vec![];
  let shape_names: Vec<Arc<str>> = (2..=4)
    .map(|n| format!("vec{n}").into())
    .chain(
      (2..=4).flat_map(|n| (2..=4).map(move |m| format!("mat{n}x{m}").into())),
    )
    .collect();
  for name in shape_names {
    if let Some(abs) = typedefs.structs.iter().find(|s| s.name.0 == name)
      && let Ok(filled) =
        AbstractStruct::fill_generics_with_unification_variables(
          Arc::new(abs.clone()),
          typedefs,
          SourceTrace::empty(),
        )
    {
      results.push(Type::Struct(filled));
    }
  }
  results
}

#[derive(Debug, Clone, PartialEq)]
pub struct AbstractStructField {
  pub attributes: IOAttributes,
  pub name: Arc<str>,
  pub(crate) field_type: AbstractType,
  pub source_trace: SourceTrace,
}

impl AbstractStructField {
  pub(crate) fn concretize(
    &self,
    typedefs: &TypeDefs,
    skolems: &Vec<(Arc<str>, Vec<TypeConstraint>)>,
    source_trace: SourceTrace,
  ) -> CompileResult<StructField> {
    Ok(StructField {
      attributes: self.attributes.clone(),
      name: Arc::clone(&self.name),
      field_type: self
        .field_type
        .concretize(skolems, typedefs, source_trace)?
        .known()
        .into(),
    })
  }
  pub(crate) fn fill_generics(
    &self,
    generics: &HashMap<Arc<str>, ExpTypeInfo>,
    generic_constants: &HashMap<Arc<str>, ConstGenericValue>,
    typedefs: &TypeDefs,
    source_trace: &SourceTrace,
  ) -> CompileResult<StructField> {
    Ok(StructField {
      attributes: self.attributes.clone(),
      name: self.name.clone(),
      field_type: self.field_type.fill_generics(
        generics,
        generic_constants,
        typedefs,
        source_trace,
      )?,
    })
  }
  fn fill_abstract_generics(
    self,
    generics: &HashMap<Arc<str>, AbstractType>,
  ) -> Self {
    AbstractStructField {
      attributes: self.attributes,
      name: self.name,
      field_type: self.field_type.fill_abstract_generics(generics),
      source_trace: self.source_trace.clone(),
    }
  }
  pub fn compile(
    self,
    name: String,
    typedefs: &TypeDefs,
    names: &mut NameContext,
    target: CompilerTarget,
  ) -> CompileResult<String> {
    let annotation = self.attributes.compile(
      &self
        .field_type
        .concretize(&vec![], typedefs, self.source_trace.clone())
        .expect("an emitted struct's fields are concrete"),
    );
    let field_type =
      self
        .field_type
        .compile(typedefs, names, &self.source_trace, target)?;
    Ok(match target {
      CompilerTarget::WGSL => {
        format!("  {annotation}{name}: {field_type}")
      }
      CompilerTarget::C => format!("  {field_type} {name};"),
      CompilerTarget::VM => panic!(),
    })
  }
}

pub(crate) fn vec_and_mat_compile_names() -> HashSet<String> {
  (2..=4)
    .flat_map(|n| {
      std::iter::once(format!("vec{n}"))
        .chain((2..=4).map(move |m| format!("mat{n}x{m}")))
    })
    .collect()
}

#[derive(Debug, Clone, PartialEq)]
pub struct AbstractStruct {
  pub name: (Arc<str>, SourceTrace),
  pub(crate) filled_generics: HashMap<Arc<str>, AbstractType>,
  pub fields: Vec<AbstractStructField>,
  pub(crate) generic_args: Vec<(Arc<str>, GenericArgument, SourceTrace)>,
  pub(crate) abstract_ancestor: Option<Arc<Self>>,
  pub source_trace: SourceTrace,
  pub opaque: bool,
}

impl AbstractStruct {
  /// This struct as a concrete type, when it has no generics (e.g. a
  /// closure's captured scope, whose fields are all concrete).
  pub(crate) fn concrete_type(&self) -> Option<Type> {
    AbstractType::AbstractStruct(Arc::new(self.clone()))
      .concretize(&vec![], &TypeDefs::empty(), SourceTrace::empty())
      .ok()
  }
  pub(crate) fn original_ancestor(&self) -> &Self {
    &self
      .abstract_ancestor
      .as_ref()
      .map(|ancestor| ancestor.original_ancestor())
      .unwrap_or(&self)
  }
  pub(crate) fn is_unitlike(&self, names: &mut NameContext) -> bool {
    !self.fields.iter().any(|f| !f.field_type.is_unitlike(names))
  }
  pub(crate) fn concretize(
    s: Arc<Self>,
    typedefs: &TypeDefs,
    skolems: &Vec<(Arc<str>, Vec<TypeConstraint>)>,
    source_trace: SourceTrace,
  ) -> CompileResult<Struct> {
    Ok(Struct {
      name: Arc::clone(&s.name.0),
      fields: s
        .fields
        .iter()
        .map(|f| f.concretize(typedefs, skolems, source_trace.clone()))
        .collect::<CompileResult<Vec<_>>>()?,
      abstract_ancestor: s,
    })
  }
  pub(crate) fn compile_if_non_generic(
    self,
    typedefs: &TypeDefs,
    names: &mut NameContext,
    target: CompilerTarget,
  ) -> CompileResult<Option<String>> {
    self
      .generic_args
      .is_empty()
      .then(|| {
        let field_types: Vec<Type> = self
          .fields
          .iter()
          .map(|f| {
            f.field_type.concretize(
              &vec![],
              typedefs,
              self.source_trace.clone(),
            )
          })
          .collect::<CompileResult<Vec<Type>>>()?;
        let monomorphized_name =
          compile_word(self.monomorphized_name(&field_types, names, target));
        let field_names =
          compile_field_names(self.fields.iter().map(|field| &field.name));
        Ok(match target {
          CompilerTarget::WGSL => {
            let fields = self
              .fields
              .into_iter()
              .zip(field_names)
              .map(|(field, name)| field.compile(name, typedefs, names, target))
              .collect::<CompileResult<Vec<String>>>()?
              .join(",\n");
            format!("struct {monomorphized_name} {{\n{fields}\n}}")
          }
          CompilerTarget::C => {
            let fields = self
              .fields
              .into_iter()
              .zip(field_names)
              .map(|(field, name)| field.compile(name, typedefs, names, target))
              .collect::<CompileResult<Vec<String>>>()?
              .join("\n");
            format!("typedef struct {{\n{fields}\n}} {monomorphized_name};")
          }
          CompilerTarget::VM => panic!(),
        })
      })
      .map_or(Ok(None), |v| v.map(Some))
  }
  /// Defines this struct's IO copy, if a located field holds a bool (see
  /// `host_encoding`), returning whether it did.
  pub(crate) fn register_io_struct(
    &self,
    typedefs: &TypeDefs,
    names: &mut NameContext,
  ) -> bool {
    if !self.generic_args.is_empty() {
      return false;
    }
    let Ok(field_types) = self
      .fields
      .iter()
      .map(|f| {
        f.field_type
          .concretize(&vec![], typedefs, self.source_trace.clone())
      })
      .collect::<CompileResult<Vec<Type>>>()
    else {
      return false;
    };
    let name = compile_word(self.monomorphized_name(
      &field_types,
      names,
      CompilerTarget::WGSL,
    ));
    let fields = compile_field_names(self.fields.iter().map(|f| &f.name))
      .into_iter()
      .zip(self.fields.iter())
      .zip(field_types)
      .map(|((field_name, field), t)| (field_name, field.attributes.clone(), t))
      .collect();
    names.register_io_struct(name, fields)
  }
  /// This struct without its fields' entry attributes: what's declared for
  /// a struct whose IO copy carries them (see `host_encoding`).
  pub(crate) fn without_io_attributes(&self) -> Self {
    Self {
      fields: self
        .fields
        .iter()
        .map(|field| AbstractStructField {
          attributes: IOAttributes::empty(field.source_trace.clone()),
          ..field.clone()
        })
        .collect(),
      ..self.clone()
    }
  }
  pub(crate) fn monomorphized_name(
    &self,
    field_types: &Vec<Type>,
    names: &mut NameContext,
    target: CompilerTarget,
  ) -> Arc<str> {
    let mut generic_type_bindings = HashMap::new();
    let mut generic_constant_bindings = HashMap::new();
    // Paired by name: a unitlike field can have been pruned (see
    // `Program::remove_unitlike_values`).
    let original = self.original_ancestor();
    for (field, field_type) in self.fields.iter().zip(field_types.iter()) {
      if let Some(original_field) =
        original.fields.iter().find(|f| f.name == field.name)
      {
        original_field.field_type.extract_generic_bindings(
          field_type,
          &mut generic_type_bindings,
          &mut generic_constant_bindings,
        );
      }
    }
    // A generic only a pruned field used keeps the type it was filled with.
    for (generic, filled) in self.filled_generics.iter() {
      if let AbstractType::Type(t) = filled {
        generic_type_bindings
          .entry(generic.clone())
          .or_insert_with(|| t.clone());
      }
    }

    let name = &*self.name.0;

    vec_and_mat_compile_names()
      .contains(name)
      .then(|| {
        compiled_vec_or_mat_name(
          name,
          generic_type_bindings.values().next().unwrap().clone(),
        )
      })
      .flatten()
      .unwrap_or_else(|| {
        self
          .original_ancestor()
          .generic_args
          .iter()
          .fold(
            self.name.0.to_string(),
            |name_so_far, (generic_arg_name, _, _)| {
              name_so_far
                + "_"
                + &generic_type_bindings
                  .get(generic_arg_name)
                  .map(|x| x.monomorphized_name(names, target))
                  .unwrap_or_else(|| {
                    format!(
                      "{}",
                      generic_constant_bindings.get(generic_arg_name).unwrap()
                    )
                  })
            },
          )
          .into()
      })
      .into()
  }
  pub(crate) fn concretized_name(
    s: Arc<Self>,
    typedefs: &TypeDefs,
    names: &mut NameContext,
    target: CompilerTarget,
    source_trace: SourceTrace,
  ) -> CompileResult<Arc<str>> {
    let concretized =
      Self::concretize(s.clone(), typedefs, &vec![], source_trace)?;
    Ok(
      s.monomorphized_name(
        &concretized
          .fields
          .iter()
          .map(|f| f.field_type.unwrap_known())
          .collect(),
        names,
        target,
      ),
    )
  }
  pub(crate) fn generate_monomorphized(
    &self,
    field_types: Vec<Type>,
  ) -> Option<AbstractStruct> {
    if self.generic_args.is_empty() {
      return None;
    }
    let mut generic_type_bindings = HashMap::new();
    let mut generic_constant_bindings = HashMap::new();
    for (field, field_type) in self.fields.iter().zip(field_types.iter()) {
      field.field_type.extract_generic_bindings(
        field_type,
        &mut generic_type_bindings,
        &mut generic_constant_bindings,
      );
    }
    let filled_generics: HashMap<Arc<str>, AbstractType> = self
      .generic_args
      .iter()
      .filter_map(|(name, arg, _)| match arg {
        GenericArgument::Type(_) => generic_type_bindings
          .get(name)
          .map(|t| (name.clone(), AbstractType::Type(t.clone()))),
        GenericArgument::Constant => None,
      })
      .collect();
    Some(AbstractStruct {
      name: self.name.clone(),
      generic_args: vec![],
      fields: self
        .fields
        .iter()
        .map(|field| {
          let mut new_field = field.clone();
          // Fills the generic wherever it appears: the field itself, an
          // array's elements, a generic struct's or enum's arguments.
          new_field.field_type = new_field
            .field_type
            .fill_abstract_generics(&filled_generics);
          // A generic nested inside a concrete type (`(Fn [T] T)`) is a
          // skolem there.
          new_field
            .field_type
            .replace_bound_skolems(&generic_type_bindings);
          if !generic_constant_bindings.is_empty() {
            new_field.field_type = new_field
              .field_type
              .fill_const_generics(&generic_constant_bindings);
          }
          new_field
        })
        .collect(),
      filled_generics,
      abstract_ancestor: Some(self.clone().into()),
      source_trace: self.source_trace.clone(),
      opaque: self.opaque,
    })
  }
  pub(crate) fn fill_generics(
    s: Arc<Self>,
    generics: &HashMap<Arc<str>, ExpTypeInfo>,
    generic_constants: &HashMap<Arc<str>, ConstGenericValue>,
    typedefs: &TypeDefs,
    source_trace: &SourceTrace,
  ) -> CompileResult<Struct> {
    let new_fields = s
      .fields
      .iter()
      .map(|field| {
        field.fill_generics(generics, generic_constants, typedefs, source_trace)
      })
      .collect::<CompileResult<Vec<_>>>()?;
    Ok(Struct {
      name: s.name.0.clone(),
      abstract_ancestor: s,
      fields: new_fields,
    })
  }
  pub(crate) fn fill_generics_ordered(
    s: Arc<Self>,
    generics: Vec<GenericArgumentValue>,
    typedefs: &TypeDefs,
    source_trace: SourceTrace,
  ) -> CompileResult<Struct> {
    if s.generic_args.len() != generics.len() {
      return err(
        WrongNumberOfGenericArguments(s.generic_args.len(), generics.len()),
        source_trace,
      );
    }
    let mut generics_map: HashMap<Arc<str>, ExpTypeInfo> = HashMap::new();
    let mut generic_constants_map: HashMap<Arc<str>, ConstGenericValue> =
      HashMap::new();
    for ((name, generic_argument, _), generic_value) in
      s.generic_args.iter().cloned().zip(generics.into_iter())
    {
      match generic_argument {
        GenericArgument::Type(_) => match generic_value {
          GenericArgumentValue::Type(t) => {
            generics_map.insert(name, t);
          }
          GenericArgumentValue::Constant(_) => {
            panic!("const-generic found when type-generic was expected");
          }
        },
        GenericArgument::Constant => match generic_value {
          GenericArgumentValue::Type(_) => {
            panic!("type-generic found when const-generic was expected");
          }
          GenericArgumentValue::Constant(c) => {
            generic_constants_map.insert(name, c);
          }
        },
      }
    }
    Self::fill_generics(
      s,
      &generics_map,
      &generic_constants_map,
      typedefs,
      &source_trace,
    )
  }
  pub(crate) fn fill_generics_with_unification_variables(
    s: Arc<Self>,
    typedefs: &TypeDefs,
    source_trace: SourceTrace,
  ) -> CompileResult<Struct> {
    let generic_values = s
      .generic_args
      .iter()
      .map(|(_, a, _)| match a {
        GenericArgument::Type(_) => GenericArgumentValue::Type(
          TypeState::fresh_unification_variable().into(),
        ),
        GenericArgument::Constant => {
          GenericArgumentValue::Constant(ConstGenericValue::fresh())
        }
      })
      .collect();
    Self::fill_generics_ordered(s, generic_values, typedefs, source_trace)
  }
  pub(crate) fn partially_fill_abstract_generics(
    self,
    generics: HashMap<Arc<str>, AbstractType>,
  ) -> AbstractStruct {
    let abstract_ancestor = self.clone().into();
    AbstractStruct {
      name: self.name.clone(),
      generic_args: self
        .generic_args
        .into_iter()
        .filter(|(name, _, _)| !generics.contains_key(name))
        .collect(),
      fields: self
        .fields
        .iter()
        .map(|field| field.clone().fill_abstract_generics(&generics))
        .collect(),
      filled_generics: self
        .filled_generics
        .into_iter()
        .chain(generics.into_iter())
        .collect(),
      abstract_ancestor: Some(abstract_ancestor),
      source_trace: self.source_trace,
      opaque: self.opaque,
    }
  }
  pub(crate) fn fill_abstract_generics(
    self,
    generics: Vec<AbstractType>,
  ) -> AbstractStruct {
    let generics_map: HashMap<Arc<str>, AbstractType> = self
      .generic_args
      .iter()
      .map(|(n, _, _)| n)
      .cloned()
      .zip(generics.into_iter())
      .collect();
    self.partially_fill_abstract_generics(generics_map)
  }
  pub(crate) fn fill_const_generics(
    self,
    bindings: &HashMap<Arc<str>, u32>,
  ) -> AbstractStruct {
    let abstract_ancestor = self.clone().into();
    AbstractStruct {
      name: self.name.clone(),
      generic_args: self
        .generic_args
        .into_iter()
        .filter(|(name, arg, _)| match arg {
          GenericArgument::Constant => !bindings.contains_key(name),
          GenericArgument::Type(_) => true,
        })
        .collect(),
      fields: self
        .fields
        .into_iter()
        .map(|mut field| {
          field.field_type = field.field_type.fill_const_generics(bindings);
          field
        })
        .collect(),
      filled_generics: self.filled_generics,
      abstract_ancestor: Some(abstract_ancestor),
      source_trace: self.source_trace,
      opaque: self.opaque,
    }
  }
  pub(crate) fn extract_generic_bindings(
    &self,
    concrete_struct: &Struct,
    generic_bindings: &mut HashMap<Arc<str>, Type>,
    constant_bindings: &mut HashMap<Arc<str>, u32>,
  ) {
    for i in 0..concrete_struct.fields.len() {
      self.fields[i].field_type.extract_generic_bindings(
        &concrete_struct.fields[i].field_type.unwrap_known(),
        generic_bindings,
        constant_bindings,
      );
    }
  }
  pub(crate) fn is_vec(&self) -> bool {
    is_vec_name(&*self.name.0)
  }
  pub(crate) fn is_vec4f(&self) -> bool {
    &*self.name.0 == "vec4"
      && self
        .fields
        .get(0)
        .map(|f| f.field_type == AbstractType::Type(Type::F32))
        .unwrap_or(false)
  }
}

/// The identifiers the fields named `field_names` compile to, in order: each
/// one's `compile_word` form, except that a field whose form an earlier field
/// already has (`a-b` after `a_b`) gets a suffix no field's form has.
fn compile_field_names<'a>(
  field_names: impl Iterator<Item = &'a Arc<str>>,
) -> Vec<String> {
  let natural: Vec<String> =
    field_names.map(|name| compile_word(name.clone())).collect();
  let mut taken: HashSet<String> = natural.iter().cloned().collect();
  let mut emitted = HashSet::new();
  natural
    .into_iter()
    .map(|name| {
      if emitted.insert(name.clone()) {
        return name;
      }
      let mut i = 1;
      loop {
        let candidate = format!("{name}_{i}");
        if taken.insert(candidate.clone()) {
          return candidate;
        }
        i += 1;
      }
    })
    .collect()
}

#[derive(Debug, Clone, PartialEq)]
pub struct StructField {
  pub attributes: IOAttributes,
  pub name: Arc<str>,
  pub(crate) field_type: ExpTypeInfo,
}

#[derive(Debug, Clone)]
pub struct Struct {
  pub name: Arc<str>,
  pub fields: Vec<StructField>,
  pub(crate) abstract_ancestor: Arc<AbstractStruct>,
}

impl PartialEq for Struct {
  /// The abstract ancestor is lineage metadata, not identity: the same
  /// concrete struct can arrive from different monomorphization paths
  /// carrying either the original generic ancestor or a monomorphized
  /// wrapper around it. (Mirrors `FunctionSignature`'s `PartialEq`, which
  /// likewise ignores `abstract_ancestor`.)
  fn eq(&self, other: &Self) -> bool {
    self.name == other.name && self.fields == other.fields
  }
}

impl Struct {
  /// The identifier the field named `name` compiles to.
  pub(crate) fn compiled_field_name(&self, name: &Arc<str>) -> String {
    let index = self
      .fields
      .iter()
      .position(|field| &field.name == name)
      .expect("an accessed field belongs to its struct");
    compile_field_names(self.fields.iter().map(|field| &field.name))
      .swap_remove(index)
  }
  pub(crate) fn check_type_constraints(
    &self,
    source_trace: &SourceTrace,
    errors: &mut ErrorLog,
  ) {
    let abstract_s = self.abstract_ancestor.clone();
    let ancestor_s = abstract_s.original_ancestor();
    let mut generic_bindings = HashMap::new();
    let mut constant_bindings = HashMap::new();
    ancestor_s.extract_generic_bindings(
      self,
      &mut generic_bindings,
      &mut constant_bindings,
    );
    for (name, generic_arg, _) in ancestor_s.generic_args.iter() {
      if let GenericArgument::Type(constraints) = generic_arg {
        let generic_arg_type = generic_bindings
          .get(name)
          .expect("couldn't find filled generic argument");
        for constraint in constraints {
          if !generic_arg_type.satisfies_constraint(&constraint) {
            errors.log(CompileError::new(
              UnsatisfiedTypeConstraint(
                generic_arg_type.clone().into(),
                constraint.clone().into(),
              ),
              source_trace.clone(),
            ));
          }
        }
      }
    }
  }
  pub fn compatible(&self, other: &Self) -> bool {
    self.fields.iter().zip(other.fields.iter()).fold(
      self.name == other.name,
      |compatible_so_far, (field, other_field)| {
        field.field_type.with_dereferenced(|typestate| {
          compatible_so_far
            && if let TypeState::Known(t) = typestate {
              other_field.field_type.with_dereferenced(|other_typestate| {
                if let TypeState::Known(other_t) = other_typestate {
                  t.compatible(other_t)
                } else {
                  true
                }
              })
            } else {
              true
            }
        })
      },
    )
  }
  pub(crate) fn monomorphized_name(
    &self,
    names: &mut NameContext,
    target: CompilerTarget,
  ) -> Arc<str> {
    self.abstract_ancestor.monomorphized_name(
      &self
        .fields
        .iter()
        .map(|f| f.field_type.unwrap_known())
        .collect(),
      names,
      target,
    )
  }
}
