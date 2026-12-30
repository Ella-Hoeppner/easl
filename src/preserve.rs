//! State-preserving reloads: carrying a running program's top-level `var`s
//! into a new compile of it, as `--watch` does on each save. When a reload
//! replaces the running program, each var in its manifest
//! (`compiler::state`) is written out by key. The new program adopts each
//! value whose key it also has, with the same type, right after its own
//! initializers run and before its entry starts. Nothing else carries
//! over: the entry runs from its start, its locals made afresh.
//!
//! Values cross in the shared-variable wire format (`vm::shared_sync`),
//! which moves values between separate heaps.

use std::sync::Arc;

use crate::compiler::serialized_type::same_layout;
use crate::compiler::state::StateKey;
use crate::compiler::types::Type;
use crate::interpreter::{
  EvalError, IOManager, SamplerSettings, Value, VmCpuRuntime,
  readback_binding_into_vm, shared_words_to_value, value_to_shared_words,
};
use crate::vm::bytecode::{HostBindingStorage, SharedVarStorage, ValueLayout};
use crate::vm::shared_sync::{decode_storage, encode_storage};

/// A running program's top-level `var`s, written out when a reload replaces
/// it, for the program replacing it to adopt.
pub struct PreservedState {
  values: Vec<PreservedValue>,
}

struct PreservedValue {
  key: StateKey,
  ty: Type,
  value: Carried,
}

enum Carried {
  /// In the shared-variable wire format.
  Words(Vec<u32>),
  Sampler(SamplerSettings),
}

/// Where a var's value is in the VM's CPU runtime.
enum Storage {
  Vm(SharedVarStorage),
  /// Held host-side as a `Value`: a sampler, or a GPU binding no VM code
  /// touches.
  Host,
}

impl<IO: IOManager> VmCpuRuntime<IO> {
  /// This program's top-level `var`s, by key, for a reload replacing it:
  /// what [`VmCpuRuntime::run_preserving`] returns, for hosts stepping the
  /// runtime themselves. First completes every deferred copy-back and reads
  /// back what the GPU wrote, so the values written out are the newest.
  /// Call it between frames.
  pub fn preserved_state(&mut self) -> Result<PreservedState, EvalError> {
    for function in self.program.take_deferred_copy_backs() {
      self.run_function(function)?;
    }
    let mut values = vec![];
    for entry in self.manifest.entries.clone() {
      let Some(storage) = self.storage(&entry.name) else {
        continue;
      };
      if let Some(binding) = self.host_binding(&entry.name) {
        readback_binding_into_vm(
          &mut self.env,
          &mut self.slots_dirty,
          &mut self.program.shared_dirty,
          binding,
          &mut self.program.stack,
          &mut self.program.dyn_memory,
          &self.program.code,
        )?;
      }
      let value = match storage {
        Storage::Vm(storage) => {
          let mut words = vec![];
          encode_storage(
            &storage,
            &ValueLayout::of(&entry.ty),
            &self.program.stack,
            &self.program.dyn_memory,
            &self.program.heap,
            &mut words,
          );
          Carried::Words(words)
        }
        Storage::Host => {
          self.env.check_cpu_readable(&[entry.name.clone()]);
          match self.env.lookup(&entry.name)? {
            Value::Sampler(settings) => Carried::Sampler(*settings),
            value => Carried::Words(value_to_shared_words(value, &entry.ty)),
          }
        }
      };
      values.push(PreservedValue {
        key: entry.key,
        ty: entry.ty,
        value,
      });
    }
    Ok(PreservedState { values })
  }

  /// Adopts `state`, the state of the program this one replaces: each value
  /// whose key this program also has, with the same type, marked written so
  /// it uploads and publishes like any CPU write. A value whose type changed
  /// keeps this program's, and is reported.
  pub(crate) fn adopt_state(&mut self, state: PreservedState) {
    let mut changed = vec![];
    for entry in self.manifest.entries.clone() {
      let Some(preserved) =
        state.values.iter().find(|value| value.key == entry.key)
      else {
        continue;
      };
      if !same_layout(&preserved.ty, &entry.ty) {
        changed.push(entry.key.to_string());
        continue;
      }
      let name = &entry.name;
      match (self.storage(name), &preserved.value) {
        (Some(Storage::Vm(storage)), Carried::Words(words)) => {
          let program = &mut self.program;
          decode_storage(
            &storage,
            &ValueLayout::of(&entry.ty),
            words,
            &mut program.stack,
            &mut program.dyn_memory,
            &mut program.heap,
            &mut program.heap_free,
          );
          if let Some(binding) = self.host_binding(name) {
            self.slots_dirty[usize::from(binding)] = true;
          }
          if let Some(shared) = self
            .program
            .code
            .shared_vars
            .iter()
            .position(|var| var.name == *name)
          {
            self.program.shared_dirty[shared] = true;
          }
        }
        (Some(Storage::Host), carried) => {
          let value = match carried {
            Carried::Words(words) => shared_words_to_value(words, &entry.ty),
            Carried::Sampler(settings) => Value::Sampler(*settings),
          };
          self.env.bind(name.clone(), value, entry.ty.clone());
        }
        _ => continue,
      }
      self.env.mark_cpu_written(&[name.clone()]);
    }
    if !changed.is_empty() {
      eprintln!("note: reset {} (its type changed)", changed.join(", "));
    }
  }

  /// The paths of the `var`s a reload carries over, for tests.
  #[doc(hidden)]
  pub fn carried_var_paths(&self) -> Vec<String> {
    self
      .manifest
      .entries
      .iter()
      .map(|entry| entry.key.path.to_string())
      .collect()
  }

  /// Where var `name` lives, if this compile holds it.
  fn storage(&self, name: &Arc<str>) -> Option<Storage> {
    if let Some((region, stride)) = self.program.get_dyn_memory_region(name) {
      return Some(Storage::Vm(SharedVarStorage::DynMemory { region, stride }));
    }
    if let Some((position, size)) = self.program.get_global_slot(name) {
      return Some(Storage::Vm(SharedVarStorage::Slots { position, size }));
    }
    self
      .program
      .code
      .host_bindings
      .iter()
      .any(|binding| {
        binding.name == *name
          && matches!(binding.storage, HostBindingStorage::Dynamic)
      })
      .then_some(Storage::Host)
  }

  /// Var `name`'s host binding, if it has one.
  fn host_binding(&self, name: &Arc<str>) -> Option<u16> {
    self
      .program
      .code
      .host_bindings
      .iter()
      .position(|binding| binding.name == *name)
      .map(|binding| binding as u16)
  }
}
