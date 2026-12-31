//! `@external` functions: functions the embedding host calls directly.
//!
//! An `@external` `defn` is part of the program's interface with its
//! embedder, as an `@external` var is. The host calls it on the VM's CPU
//! runtime, with its arguments and return value in the wire encoding
//! (`vm::shared_sync`), between runs of nothing else: no frame loop, window,
//! audio thread, or GPU device. The rules below keep such a call from
//! observing anything that would differ from what the program's own code
//! sees, each a compile error:
//! - its signature is concrete (no generics), takes values (no `@ref`s), and
//!   has a written form (`Type::is_serializable`); its name names only it
//!   (`validate_external_signatures`, right after inference);
//! - nothing it calls needs a running program (a window, GPU work, audio,
//!   MIDI output), prints, or reads state only a running program refreshes
//!   (window and input state, MIDI input, the sample rates)
//!   (`validate_external_function_calls`, before window-info queries become
//!   reads of globals);
//! - nothing it calls uses a global a shader uses or a host binds, or an
//!   `override` (`validate_external_function_globals`, once entry points are
//!   all marked): the host's calls see the CPU's copy of a global, which a
//!   GPU the instance doesn't drive would leave behind.
//! Audio-only builtins are rejected by context exclusivity, which counts an
//! `@external` function as running on the CPU.

use std::collections::HashMap;
use std::sync::{Arc, RwLock};

use crate::{
  Never,
  compiler::{
    effects::Effect,
    error::{CompileError, CompileErrorKind::*, ErrorLog, SourceTrace},
    expression::ExpKind,
    functions::{
      AbstractFunctionSignature, FunctionImplementationKind, Ownership,
      TopLevelFunction,
    },
    modules::display_name,
    program::Program,
    types::{Type, TypeDescription, TypeState},
    vars::{TopLevelVariableKind, VariableAddressSpace},
  },
};

/// What the host needs to know of an `@external` function. It's recorded on
/// the function itself (`TopLevelFunction::external`), so it follows the
/// function through every pass that renames it.
#[derive(Debug, Clone, PartialEq)]
pub(crate) struct ExternalFunction {
  /// The name the host calls it by: how the main file writes it.
  pub(crate) name: Arc<str>,
  /// Its parameters and its result as declared, recorded right after
  /// inference (`validate_external_signatures`): a later pass removes
  /// unitlike parameters from the function itself.
  pub(crate) args: Vec<DeclaredValue>,
  pub(crate) result: DeclaredValue,
}

/// One of an `@external` function's parameters, or its result, as
/// declared.
#[derive(Debug, Clone, PartialEq)]
pub(crate) struct DeclaredValue {
  /// Its type, as easl prints it (`vec2f`, `(Pair f32 u32)`).
  pub(crate) ty: Arc<str>,
  /// Whether its type is unitlike, so it holds no data.
  pub(crate) unitlike: bool,
}

impl ExternalFunction {
  /// A function marked `@external` with internal name `name`, before
  /// inference has settled its types.
  pub(crate) fn declared(name: Arc<str>) -> Self {
    Self {
      name,
      args: vec![],
      result: DeclaredValue {
        ty: "()".into(),
        unitlike: true,
      },
    }
  }
}

/// The builtins that read state a running program refreshes, which nothing
/// refreshes between a host's calls, with what they read (window and input
/// queries carry `Effect::WindowInfo` instead).
const REFRESHED_INPUT_BUILTINS: [(&str, &str); 8] = [
  ("midi-cc", "MIDI input"),
  ("midi-aftertouch", "MIDI input"),
  ("midi-pitch-bend", "MIDI input"),
  ("down-midi-notes", "MIDI input"),
  ("get-midi-note", "MIDI input"),
  ("sample-rate", "the sample rate"),
  ("input-sample-rate", "the sample rate"),
  ("output-sample-rate", "the sample rate"),
];

/// A function an `@external` function reaches through calls, with the call
/// that first reached it and the `@external` function that call traces back
/// to (none for an `@external` function itself).
struct Reached {
  implementation: Arc<RwLock<TopLevelFunction>>,
  discovery: Option<(SourceTrace, Arc<RwLock<TopLevelFunction>>)>,
}

impl Reached {
  /// `trace` with the call that reached this function and its `@external`
  /// root as secondary positions, as context exclusivity reports a use.
  fn located(&self, trace: SourceTrace) -> SourceTrace {
    match &self.discovery {
      None => trace,
      Some((edge, root)) => trace
        .insert_as_secondary(edge.clone())
        .insert_as_secondary(root.read().unwrap().name_source_trace.clone()),
    }
  }
}

impl AbstractFunctionSignature {
  /// Whether this is a function marked `@external`.
  pub(crate) fn is_external(&self) -> bool {
    matches!(
      &self.implementation,
      FunctionImplementationKind::Composite(implementation)
        if implementation.read().unwrap().external.is_some()
    )
  }
}

impl Program {
  /// The composite functions marked `@external`.
  pub(crate) fn external_functions(
    &self,
  ) -> Vec<Arc<RwLock<TopLevelFunction>>> {
    self
      .abstract_functions_iter()
      .filter_map(|signature| {
        let FunctionImplementationKind::Composite(implementation) =
          &signature.read().unwrap().implementation
        else {
          return None;
        };
        implementation
          .read()
          .unwrap()
          .external
          .is_some()
          .then(|| implementation.clone())
      })
      .collect()
  }

  /// Checks each `@external` function's signature and name and records its
  /// declared types and the name the host calls it by. Runs right after
  /// inference, before overload groups are resolved away.
  pub(crate) fn validate_external_signatures(&mut self, errors: &mut ErrorLog) {
    for (name, signatures) in self.abstract_functions.iter() {
      for signature in signatures.iter() {
        let signature = signature.read().unwrap();
        let FunctionImplementationKind::Composite(implementation) =
          &signature.implementation
        else {
          continue;
        };
        let mut implementation = implementation.write().unwrap();
        if implementation.external.is_none() {
          continue;
        }
        let overloaded = signatures.len() > 1
          || self
            .overload_groups
            .values()
            .any(|members| members.contains(name));
        if overloaded {
          errors.log(CompileError::new(
            OverloadedExternalFunction(display_name(name).to_string()),
            implementation.name_source_trace.clone(),
          ));
        }
        if !signature.generic_args.is_empty() {
          errors.log(CompileError::new(
            GenericExternalFunction,
            implementation.name_source_trace.clone(),
          ));
          continue;
        }
        for ((_, ownership), (_, arg_source)) in signature
          .arg_types
          .iter()
          .zip(implementation.arg_names.iter())
        {
          if *ownership != Ownership::Owned {
            errors.log(CompileError::new(
              ExternalFunctionTakesReference,
              arg_source.clone(),
            ));
          }
        }
        let TypeState::Known(Type::Function(function_type)) =
          &implementation.expression.data.kind
        else {
          panic!("an inferred function without a function type")
        };
        let arg_types: Vec<Type> = function_type
          .args
          .iter()
          .map(|(arg, _)| arg.var_type.unwrap_known())
          .collect();
        let return_type = function_type.return_type.unwrap_known();
        for (t, source) in arg_types
          .iter()
          .zip(implementation.arg_names.iter().map(|(_, source)| source))
          .chain(std::iter::once((
            &return_type,
            &implementation.name_source_trace,
          )))
        {
          if !t.is_serializable() {
            errors.log(CompileError::new(
              UnencodableExternalFunctionType(
                TypeDescription::from(t.clone()).to_string(),
              ),
              source.clone(),
            ));
          }
        }
        let mut names = self.names.write().unwrap();
        let mut declared = |t: &Type| DeclaredValue {
          ty: TypeDescription::from(t.clone()).to_string().into(),
          unitlike: t.is_unitlike(&mut names),
        };
        let args = arg_types.iter().map(&mut declared).collect();
        let result = declared(&return_type);
        drop(names);
        let written_name = self
          .main_file_index
          .written_names
          .get(name)
          .cloned()
          .unwrap_or_else(|| name.clone());
        implementation.external = Some(ExternalFunction {
          name: written_name,
          args,
          result,
        });
      }
    }
  }

  /// Every function the `@external` functions reach through calls, by
  /// implementation, with how each was first reached.
  fn external_reach(&self) -> Vec<Reached> {
    let mut reached: Vec<Reached> = vec![];
    let mut indices: HashMap<usize, usize> = HashMap::new();
    for implementation in self.external_functions() {
      indices.insert(Arc::as_ptr(&implementation) as usize, reached.len());
      reached.push(Reached {
        implementation,
        discovery: None,
      });
    }
    let mut next = 0;
    while next < reached.len() {
      let root = match &reached[next].discovery {
        Some((_, root)) => root.clone(),
        None => reached[next].implementation.clone(),
      };
      let mut callees: Vec<(SourceTrace, Arc<RwLock<TopLevelFunction>>)> =
        vec![];
      reached[next]
        .implementation
        .read()
        .unwrap()
        .expression
        .walk(&mut |exp| {
          if let ExpKind::Application(callee, _) = &exp.kind
            && let TypeState::Known(Type::Function(signature)) =
              &callee.data.kind
            && let Some(ancestor) = &signature.abstract_ancestor
            && let FunctionImplementationKind::Composite(implementation) =
              &ancestor.read().unwrap().implementation
          {
            callees.push((exp.source_trace.clone(), implementation.clone()));
          }
          Ok::<bool, Never>(true)
        })
        .unwrap();
      for (call, implementation) in callees {
        let key = Arc::as_ptr(&implementation) as usize;
        if indices.contains_key(&key) {
          continue;
        }
        indices.insert(key, reached.len());
        reached.push(Reached {
          implementation,
          discovery: Some((call, root.clone())),
        });
      }
      next += 1;
    }
    reached
  }

  /// Rejects a call, in an `@external` function or anything it calls, of a
  /// builtin that needs a running program, prints, or reads state a running
  /// program refreshes. Runs before window-info queries become reads of
  /// globals (`extract_gpu_window_info`).
  pub(crate) fn validate_external_function_calls(&self, errors: &mut ErrorLog) {
    for reached in self.external_reach() {
      let mut violations = vec![];
      reached
        .implementation
        .read()
        .unwrap()
        .expression
        .walk(&mut |exp| {
          if let ExpKind::Application(callee, _) = &exp.kind
            && let TypeState::Known(Type::Function(signature)) =
              &callee.data.kind
            && let Some(ancestor) = &signature.abstract_ancestor
            && let FunctionImplementationKind::Builtin { effect_type, .. } =
              &ancestor.read().unwrap().implementation
          {
            let name = display_name(&ancestor.read().unwrap().name).to_string();
            let effects = &effect_type.0;
            let kind = if let Some((_, read)) = REFRESHED_INPUT_BUILTINS
              .iter()
              .find(|(builtin, _)| **builtin == *name)
            {
              Some(ExternalFunctionReadsInput(name, read.to_string()))
            } else if effects
              .iter()
              .any(|effect| matches!(effect, Effect::WindowInfo(_)))
            {
              Some(ExternalFunctionReadsInput(
                name,
                "window or input state".to_string(),
              ))
            } else if effects.contains(&Effect::Print) {
              Some(ExternalFunctionPrints)
            } else if effects.contains(&Effect::Window)
              || effects.contains(&Effect::MidiOut)
            {
              Some(ExternalFunctionNeedsRunningProgram(name))
            } else {
              None
            };
            if let Some(kind) = kind {
              violations.push((kind, exp.source_trace.clone()));
            }
          }
          Ok::<bool, Never>(true)
        })
        .unwrap();
      for (kind, trace) in violations {
        errors.log(CompileError::new(kind, reached.located(trace)));
      }
    }
  }

  /// Rejects an `@external` function a dispatch or `start-audio` made an
  /// entry point, and a use, in an `@external` function or anything it
  /// calls, of a global a shader uses, one whose declaration gives it a binding, or an
  /// `override`. Runs once every entry point is marked, dispatched ones
  /// included, so `gpu_used_globals` is complete.
  pub(crate) fn validate_external_function_globals(
    &self,
    errors: &mut ErrorLog,
  ) {
    for implementation in self.external_functions() {
      let implementation = implementation.read().unwrap();
      if implementation.entry_point.is_some() {
        errors.log(CompileError::new(
          ExternalFunctionIsEntryPoint,
          implementation.name_source_trace.clone(),
        ));
      }
    }
    let gpu_used = self.gpu_used_globals();
    let reasons: HashMap<Arc<str>, &'static str> = self
      .top_level_vars
      .iter()
      .filter_map(|var| {
        let reason = match var.kind {
          // A constant holds one value everywhere.
          TopLevelVariableKind::Const => return None,
          TopLevelVariableKind::Override => "a host can override",
          TopLevelVariableKind::Var {
            address_space: VariableAddressSpace::Local,
            ..
          } => return None,
          TopLevelVariableKind::Var {
            address_space: VariableAddressSpace::Workgroup,
            ..
          } => "is workgroup memory, which only compute shaders have",
          _ if gpu_used.contains(&var.name) => "a shader uses",
          _ if var.declared_binding => "is declared as a GPU binding",
          _ => return None,
        };
        Some((var.name.clone(), reason))
      })
      .collect();
    if reasons.is_empty() {
      return;
    }
    for reached in self.external_reach() {
      let mut violations = vec![];
      reached
        .implementation
        .read()
        .unwrap()
        .expression
        .walk(&mut |exp| {
          if let ExpKind::Name(name) = &exp.kind
            && let Some(reason) = reasons.get(name)
          {
            violations.push((
              ExternalFunctionUsesGpuGlobal(
                display_name(name).to_string(),
                reason.to_string(),
              ),
              exp.source_trace.clone(),
            ));
          }
          Ok::<bool, Never>(true)
        })
        .unwrap();
      for (kind, trace) in violations {
        errors.log(CompileError::new(kind, reached.located(trace)));
      }
    }
  }
}
