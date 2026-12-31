use std::fmt::Display;
use std::str::FromStr;
use std::sync::Arc;

use fsexp::syntax::EncloserOrOperator::{self, *};

use crate::compiler::entry::EntryPoint;
use crate::compiler::error::CompileErrorKind;
use crate::compiler::util::compile_word;
use crate::compiler::vars::{GroupAndBinding, VariableAddressSpace};
use crate::compiler::workgroups::check_workgroup_size;
use crate::parse::EaslTree;
use crate::parse::{Encloser::*, Operator};

use super::error::{
  CompileError, CompileErrorKind::*, CompileResult, ErrorLog, SourceTrace, err,
};

#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub enum AnnotationKind {
  Singular(Arc<str>, SourceTrace),
  Map(Vec<(Arc<str>, SourceTrace, Arc<str>, SourceTrace)>),
  Array(Vec<(Arc<str>, SourceTrace)>),
  Multiple(Vec<Annotation>),
}

impl Display for AnnotationKind {
  fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
    match self {
      AnnotationKind::Singular(s, _) => write!(f, "{}", s),
      AnnotationKind::Map(items) => {
        write!(f, "{{\n")?;
        for (key, _, val, _) in items {
          write!(f, "  {} {}\n", key, val)?;
        }
        write!(f, "\n}}")
      }
      AnnotationKind::Array(items) => {
        write!(f, "[")?;
        for (val, _) in items {
          write!(f, "{val}")?;
        }
        write!(f, "]")
      }
      AnnotationKind::Multiple(sub_annotations) => {
        for annotation in sub_annotations.iter() {
          annotation.fmt(f).unwrap();
          write!(f, "\n")?
        }
        Ok(())
      }
    }
  }
}

#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub struct Annotation {
  pub kind: AnnotationKind,
  pub source_trace: SourceTrace,
}

impl Display for Annotation {
  fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
    self.kind.fmt(f)
  }
}

impl Annotation {
  pub(crate) fn from_annotation_tree(ast: EaslTree) -> CompileResult<Self> {
    match ast {
      EaslTree::Leaf(pos, singular) => {
        let source_trace: SourceTrace = pos.into();
        Ok(Self {
          kind: AnnotationKind::Singular(singular.into(), source_trace.clone()),
          source_trace: source_trace,
        })
      }
      EaslTree::Inner((pos, Encloser(Curly)), map_fields) => {
        let source_trace: SourceTrace = pos.into();
        if map_fields.len() % 2 == 0 {
          Ok(Self {
            kind: AnnotationKind::Map(
              map_fields
                .into_iter()
                .map(|field| {
                  if let EaslTree::Leaf(pos, field_string) = field {
                    Ok((field_string.into(), pos.into()))
                  } else {
                    err(
                      InvalidAnnotation("fields must all be leaves".into()),
                      source_trace.clone(),
                    )
                  }
                })
                .collect::<CompileResult<Vec<(Arc<str>, SourceTrace)>>>()?
                .chunks(2)
                .map(|arr| {
                  (
                    arr[0].0.clone(),
                    arr[0].1.clone(),
                    arr[1].0.clone(),
                    arr[1].1.clone(),
                  )
                })
                .collect(),
            ),
            source_trace,
          })
        } else {
          err(
            InvalidAnnotation("fields must all be leaves".into()),
            source_trace,
          )
        }
      }
      EaslTree::Inner((pos, Encloser(Square)), array_fields) => {
        let source_trace: SourceTrace = pos.into();
        Ok(Self {
          kind: AnnotationKind::Array(
            array_fields
              .into_iter()
              .map(|field| {
                if let EaslTree::Leaf(pos, field_string) = field {
                  Ok((field_string.into(), pos.into()))
                } else {
                  err(
                    InvalidAnnotation("fields must all be leaves".into()),
                    source_trace.clone(),
                  )
                }
              })
              .collect::<CompileResult<_>>()?,
          ),
          source_trace,
        })
      }
      _ => err(
        InvalidAnnotation("fields must all be leaves".into()),
        ast.position().clone().into(),
      ),
    }
  }
  pub fn compile(self) -> String {
    self
      .properties()
      .into_iter()
      .fold(String::new(), |s, (name, _, value)| {
        if let Some((value, _)) = value {
          s + &format!("@{}({})", compile_word(name), compile_word(value))
        } else {
          match &*name {
            "vertex" | "fragment" | "compute" => s + &format!("@{name} "),
            _ => s,
          }
        }
      })
  }
  pub fn properties(
    &self,
  ) -> Vec<(Arc<str>, SourceTrace, Option<(Arc<str>, SourceTrace)>)> {
    match &self.kind {
      AnnotationKind::Singular(name, source_trace) => {
        vec![(name.clone(), source_trace.clone(), None)]
      }
      AnnotationKind::Map(items) => items
        .iter()
        .cloned()
        .map(|(name, name_source, value, value_source)| {
          (name, name_source, Some((value, value_source)))
        })
        .collect(),
      AnnotationKind::Multiple(sub_annotations) => sub_annotations
        .into_iter()
        .map(Self::properties)
        .reduce(|mut a, mut b| {
          a.append(&mut b);
          a
        })
        .unwrap_or(vec![]),
      AnnotationKind::Array(items) => items
        .iter()
        .map(|(name, source_trace)| (name.clone(), source_trace.clone(), None))
        .collect(),
    }
  }
  pub(crate) fn validate_as_top_level_var_data(
    &self,
  ) -> CompileResult<(
    Option<GroupAndBinding>,
    Option<VariableAddressSpace>,
    bool,
  )> {
    let mut group = None;
    let mut binding = None;
    let mut address_space = None;
    let mut external = false;
    // `external` is a standalone marker annotation; strip it before the
    // positional (array-form) matching below so `@external @[uniform 0 0]`
    // works with the annotations stacked in either order.
    let properties: Vec<_> = self
      .properties()
      .into_iter()
      .filter(|(name, _, value)| {
        if &**name == "external" && value.is_none() {
          external = true;
          false
        } else {
          true
        }
      })
      .collect();
    let property_count = properties.len();
    for (i, (name, name_source, value)) in properties.into_iter().enumerate() {
      match (&*name, value) {
        ("group", Some((value, value_source))) => match u8::from_str(&*value) {
          Ok(value) => group = Some(value),
          Err(_) => {
            return err(
              InvalidVariableAnnotation(self.clone().into()),
              value_source,
            );
          }
        },
        ("binding", Some((value, value_source))) => match u8::from_str(&*value)
        {
          Ok(value) => binding = Some(value),
          Err(_) => {
            return err(
              InvalidVariableAnnotation(self.clone().into()),
              value_source,
            );
          }
        },
        ("address", Some((value, value_source))) => {
          match VariableAddressSpace::from_str(&*value) {
            Some(a) => address_space = Some(a),
            None => {
              return err(
                InvalidVariableAnnotation(self.clone().into()),
                value_source,
              );
            }
          }
        }
        (array_value, None) => match (i, property_count) {
          // A one-element array (`@[uniform]`) elides the group/binding
          // numbers; the compiler assigns free ones at the end of
          // validation.
          (0, 3) | (0, 1) => {
            match VariableAddressSpace::from_str(array_value) {
              Some(a) => address_space = Some(a),
              None => {
                return err(
                  InvalidVariableAnnotation(self.clone().into()),
                  name_source,
                );
              }
            }
          }
          (1, 3) | (0, 2) => match u8::from_str(array_value) {
            Ok(value) => group = Some(value),
            Err(_) => {
              return err(
                InvalidVariableAnnotation(self.clone().into()),
                name_source,
              );
            }
          },
          (2, 3) | (1, 2) => match u8::from_str(array_value) {
            Ok(value) => binding = Some(value),
            Err(_) => {
              return err(
                InvalidVariableAnnotation(self.clone().into()),
                name_source,
              );
            }
          },
          _ => {
            return err(
              InvalidVariableAnnotation(self.clone().into()),
              name_source,
            );
          }
        },
        _ => {
          return err(
            InvalidVariableAnnotation(self.clone().into()),
            name_source,
          );
        }
      }
    }
    Ok((
      match (group, binding) {
        (Some(_), None) => {
          return err(
            CompileErrorKind::GroupMissingBinding,
            self.source_trace.clone(),
          );
        }
        (None, Some(_)) => {
          return err(
            CompileErrorKind::BindingMissingGroup,
            self.source_trace.clone(),
          );
        }
        (None, None) => None,
        (Some(group), Some(binding)) => {
          Some(GroupAndBinding { group, binding })
        }
      },
      address_space,
      external,
    ))
  }
  pub(crate) fn validate_as_function_annotation(
    &self,
  ) -> CompileResult<FunctionAnnotation> {
    let mut parsed_annotation = FunctionAnnotation::default();
    let mut workgroup_size: Option<u32> = None;
    for (name, name_source, value) in self.properties().into_iter() {
      match (&*name, value) {
        ("associative", None) => {
          parsed_annotation.associative = true;
        }
        ("external", None) => {
          parsed_annotation.external = true;
        }
        ("workgroup-size", Some((size_str, size_source))) => {
          if let Ok(size) = size_str.parse::<u32>() {
            if let Err(kind) = check_workgroup_size([size, 1, 1]) {
              return Err(CompileError::new(kind, size_source));
            }
            workgroup_size = Some(size);
          } else {
            return Err(CompileError::new(
              InvalidWorkgroupSize(size_str.to_string()),
              size_source,
            ));
          }
        }
        ("fragment" | "vertex" | "compute" | "cpu" | "audio", None) => {
          if parsed_annotation.entry.is_none() {
            parsed_annotation.entry = Some(match &*name {
              "fragment" => EntryPoint::Fragment,
              "vertex" => EntryPoint::Vertex,
              "compute" => EntryPoint::Compute([1, 1, 1]),
              "cpu" => EntryPoint::Cpu,
              "audio" => EntryPoint::Audio,
              _ => unreachable!(),
            })
          } else {
            return Err(CompileError::new(
              ConflictingEntryPointAnnotations,
              name_source,
            ));
          }
        }
        _ => {
          return Err(CompileError::new(
            InvalidFunctionAnnotation(self.clone().into()),
            name_source,
          ));
        }
      }
    }
    if parsed_annotation.external && parsed_annotation.entry.is_some() {
      return Err(CompileError::new(
        ExternalFunctionIsEntryPoint,
        self.source_trace.clone(),
      ));
    }
    if let Some(entry) = parsed_annotation.entry {
      match entry {
        EntryPoint::Compute(_) => {
          parsed_annotation.entry =
            Some(EntryPoint::Compute([workgroup_size.unwrap_or(1), 1, 1]))
        }
        _ => {
          if workgroup_size.is_some() {
            return Err(CompileError::new(
              WorkgroupSizeAnnotationOnInvalidEntry,
              self.source_trace.clone(),
            ));
          }
        }
      }
    }
    Ok(parsed_annotation)
  }
}

#[derive(Default)]
pub(crate) struct FunctionAnnotation {
  pub(crate) associative: bool,
  pub(crate) entry: Option<EntryPoint>,
  /// `@external`: the embedding host calls it (see
  /// `compiler::external_functions`).
  pub(crate) external: bool,
}

pub(crate) fn extract_annotation(
  exp: EaslTree,
  errors: &mut ErrorLog,
) -> (EaslTree, Option<Annotation>) {
  if let EaslTree::Inner(
    (_, EncloserOrOperator::Operator(Operator::Annotation)),
    mut children,
  ) = exp
  {
    let annotation_tree = children.remove(0);
    let exp = children.remove(0);
    match Annotation::from_annotation_tree(annotation_tree) {
      Ok(annotation) => {
        let (exp, inner_annotation) = extract_annotation(exp, errors);
        if let Some(inner_annotation) = inner_annotation {
          (
            exp,
            Some(Annotation {
              source_trace: annotation
                .source_trace
                .clone()
                .insert_as_secondary(inner_annotation.source_trace.clone()),
              kind: AnnotationKind::Multiple(vec![
                annotation,
                inner_annotation,
              ]),
            }),
          )
        } else {
          (exp, Some(annotation))
        }
      }
      Err(err) => {
        errors.log(err);
        (exp, None)
      }
    }
  } else {
    (exp, None)
  }
}
