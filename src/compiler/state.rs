//! Stable identities for the state a reload carries over, and the manifest
//! of which of a compile's top-level `var`s have one: what a
//! state-preserving reload (`crate::preserve`) matches between a running
//! program and its new compile. A key comes from where a var is written,
//! never from its internal name, which depends on how the file was reached.

use std::fmt::Display;
use std::sync::Arc;

use crate::compiler::{
  program::Program, types::Type, vars::TopLevelVariableKind,
};

/// A top-level `var`, identified by where it's written: its file, and its
/// path within it (`x`, or `inner/x` inside `(mod inner …)`). The same in
/// every program that compiles the definition.
#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub(crate) struct StateKey {
  pub(crate) file: Arc<str>,
  pub(crate) path: Arc<str>,
}

impl Display for StateKey {
  fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
    write!(f, "`{}`", self.path)
  }
}

#[derive(Clone, Debug)]
pub(crate) struct StateEntry {
  pub(crate) key: StateKey,
  pub(crate) ty: Type,
  /// The var's internal name in this compile.
  pub(crate) name: Arc<str>,
}

/// The `var`s of a compile a reload carries over: every user-written `var`
/// but those holding function values (judged by its declared type: a
/// function value's representation is specific to the compile that made
/// it) or of types with no value to carry (`Type::is_carried_over`).
#[derive(Clone, Debug, Default)]
pub(crate) struct StateManifest {
  pub(crate) entries: Vec<StateEntry>,
}

impl StateManifest {
  pub(crate) fn of(program: &Program) -> Self {
    let mut entries = vec![];
    for var in program.top_level_vars.iter() {
      if !var.directly_user_written
        || var.holds_function_values
        || !matches!(var.kind, TopLevelVariableKind::Var { .. })
        || !var.var_type.is_carried_over()
      {
        continue;
      }
      let Some(form) = program
        .definition_forms
        .iter()
        .find(|form| form.internal == var.name)
      else {
        continue;
      };
      entries.push(StateEntry {
        key: StateKey {
          file: program
            .documents
            .sources
            .get(form.file)
            .map(|(_, path, _)| path.as_str())
            .unwrap_or("")
            .into(),
          path: form.path.clone(),
        },
        ty: var.var_type.clone(),
        name: var.name.clone(),
      });
    }
    Self { entries }
  }
}

impl Type {
  /// Whether a reload carries a value of this type over: one that can be
  /// written out (`is_serializable`), a `Sampler`, whose value is its
  /// settings, or a texture, whose value stays on the GPU device the reload
  /// carries over. Not atomics, videos, or function values.
  pub(crate) fn is_carried_over(&self) -> bool {
    self.is_serializable()
      || self.is_sampler()
      || matches!(self, Type::Struct(s) if &*s.name == "Texture2D")
  }
}
