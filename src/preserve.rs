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
//!
//! The GPU device carries over too, with the state: a var whose newest
//! value is on the GPU hands over its buffer, unread, which the new
//! program binds at its own binding number (whatever the numbers shifted
//! to) and reads back only if its CPU code reads it; a texture hands over
//! its handle, pixels and all.

use std::sync::Arc;
#[cfg(feature = "window")]
use std::sync::RwLock;

use crate::compiler::serialized_type::same_layout;
use crate::compiler::state::StateKey;
use crate::compiler::types::{ConcreteArraySize, Type};
use crate::compiler::vars::VariableAddressSpace;
use crate::interpreter::{
  EvalError, IOManager, SamplerSettings, SharedBufferState, TextureValue,
  Value, VmCpuRuntime, readback_binding_into_vm, shared_words_to_value,
  value_to_shared_words,
};
use crate::vm::bytecode::{
  DynMemory, HostBindingStorage, SharedVarStorage, ValueLayout,
};
use crate::vm::shared_sync::{decode_storage, encode_storage};
#[cfg(feature = "window")]
use crate::window::GpuCore;

/// A running program's top-level `var`s, written out when a reload replaces
/// it, for the program replacing it to adopt.
pub struct PreservedState {
  values: Vec<PreservedValue>,
  /// The GPU device the program ran on, which the program replacing it
  /// takes over: the values left on it, and the textures, live there.
  #[cfg(feature = "window")]
  gpu: Option<Arc<RwLock<GpuCore>>>,
}

struct PreservedValue {
  key: StateKey,
  ty: Type,
  value: Carried,
}

// Without the `window` feature there's no GPU to carry values on.
#[cfg_attr(not(feature = "window"), allow(dead_code))]
enum Carried {
  /// In the shared-variable wire format, with the binding whose buffer
  /// holds the same value, if one does.
  Words {
    words: Vec<u32>,
    on_gpu: Option<GpuCopy>,
  },
  /// Newest on the GPU, in a buffer of the device the state carries.
  Gpu {
    copy: GpuCopy,
    /// The element count of a runtime-sized array, which the CPU keeps.
    length: Option<usize>,
    /// The bytes a readback copies (when the new program can't bind the
    /// buffer as it is).
    readback_size: u64,
  },
  Sampler(SamplerSettings),
  Texture(TextureValue),
}

/// A var's GPU buffer, by the binding it had.
#[derive(Clone, Copy)]
#[cfg_attr(not(feature = "window"), allow(dead_code))]
struct GpuCopy {
  binding: (u8, u8),
  space: VariableAddressSpace,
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
    #[cfg(feature = "window")]
    let gpu = self.env.io.get_gpu();
    #[cfg(feature = "window")]
    let has_gpu = gpu.is_some();
    #[cfg(not(feature = "window"))]
    let has_gpu = false;
    let mut values = vec![];
    for entry in self.manifest.entries.clone() {
      let Some(storage) = self.storage(&entry.name) else {
        continue;
      };
      let gpu_copy = self.gpu_copy(&entry.name);
      let buffer_state = self.env.buffer_state(&entry.name);
      if has_gpu
        && let Some(copy) = gpu_copy
        && buffer_state == Some(SharedBufferState::CPUOutOfDate)
      {
        let readback_size = self
          .env
          .pending_readbacks(&[entry.name.clone()])
          .first()
          .map_or(0, |readback| readback.size);
        values.push(PreservedValue {
          key: entry.key,
          value: Carried::Gpu {
            copy,
            length: self.array_length(&entry.name, &entry.ty, &storage)?,
            readback_size,
          },
          ty: entry.ty,
        });
        continue;
      }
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
      // The GPU's copy is the same value, so the new program needn't upload
      // it again.
      let on_gpu = gpu_copy.filter(|_| {
        has_gpu
          && self.env.buffer_state(&entry.name)
            == Some(SharedBufferState::Synced)
      });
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
          Carried::Words { words, on_gpu }
        }
        Storage::Host => {
          self.env.check_cpu_readable(&[entry.name.clone()]);
          match self.env.lookup(&entry.name)? {
            Value::Sampler(settings) => Carried::Sampler(*settings),
            Value::Texture(texture) => Carried::Texture(texture.clone()),
            value => Carried::Words {
              words: value_to_shared_words(value, &entry.ty),
              on_gpu,
            },
          }
        }
      };
      values.push(PreservedValue {
        key: entry.key,
        ty: entry.ty,
        value,
      });
    }
    Ok(PreservedState {
      values,
      #[cfg(feature = "window")]
      gpu,
    })
  }

  /// Adopts `state`, the state of the program this one replaces: each value
  /// whose key this program also has, with the same type. A value on the
  /// CPU is marked written, so it uploads and publishes like any CPU write;
  /// a value on the GPU keeps its buffer, which this program binds where its
  /// binding is, and is read back only when CPU code reads it. This program
  /// takes over the state's GPU device, so textures keep their pixels. A
  /// value whose type changed keeps this program's, and is reported.
  pub(crate) fn adopt_state(&mut self, mut state: PreservedState) {
    let mut changed = vec![];
    let mut adopted: Vec<(usize, Carried)> = vec![];
    for (index, entry) in self.manifest.entries.clone().into_iter().enumerate()
    {
      let Some(position) =
        state.values.iter().position(|value| value.key == entry.key)
      else {
        continue;
      };
      let preserved = state.values.swap_remove(position);
      if !same_layout(&preserved.ty, &entry.ty) {
        changed.push(entry.key.to_string());
        continue;
      }
      adopted.push((index, preserved.value));
    }
    #[cfg(feature = "window")]
    let adopted = self.take_over_gpu(state.gpu.take(), adopted);
    for (index, carried) in adopted {
      let entry = self.manifest.entries[index].clone();
      let name = &entry.name;
      match carried {
        Carried::Gpu { length, .. } => {
          self.adopt_gpu_newer(name, &entry.ty, length);
          continue;
        }
        Carried::Words {
          words,
          on_gpu: Some(_),
        } => {
          // Kept with its buffer, which holds the same value.
          self.write_words(name, &entry.ty, &words);
          self
            .env
            .set_buffer_state(name.clone(), SharedBufferState::Synced);
          continue;
        }
        Carried::Words {
          words,
          on_gpu: None,
        } => self.write_words(name, &entry.ty, &words),
        Carried::Sampler(settings) => {
          if !matches!(self.storage(name), Some(Storage::Host)) {
            continue;
          }
          self.env.bind(
            name.clone(),
            Value::Sampler(settings),
            entry.ty.clone(),
          );
        }
        Carried::Texture(texture) => {
          if !matches!(self.storage(name), Some(Storage::Host)) {
            continue;
          }
          self.env.bind(
            name.clone(),
            Value::Texture(texture),
            entry.ty.clone(),
          );
        }
      }
      self.env.mark_cpu_written(&[name.clone()]);
    }
    if !changed.is_empty() {
      eprintln!("note: reset {} (its type changed)", changed.join(", "));
    }
  }

  /// Takes over `gpu`, the device the state's program ran on: points it at
  /// this program, moving each buffer `adopted` keeps to its var's binding
  /// here. A value left on the GPU that this program can't bind the same
  /// way (no binding, or one in another address space) is read back from
  /// its buffer first, becoming an ordinary CPU value; one on the CPU whose
  /// buffer can't be kept is just that.
  #[cfg(feature = "window")]
  fn take_over_gpu(
    &mut self,
    gpu: Option<Arc<RwLock<GpuCore>>>,
    adopted: Vec<(usize, Carried)>,
  ) -> Vec<(usize, Carried)> {
    let Some(gpu) = gpu else {
      return adopted;
    };
    let mut moves = vec![];
    let adopted = adopted
      .into_iter()
      .map(|(index, carried)| {
        let entry = &self.manifest.entries[index];
        let new_binding = self.gpu_copy(&entry.name);
        let kept = |copy: &GpuCopy| {
          new_binding
            .filter(|new| new.space == copy.space)
            .map(|new| (copy.binding, new.binding))
        };
        let carried = match carried {
          Carried::Gpu {
            copy,
            length,
            readback_size,
          } => match kept(&copy) {
            Some(moved) => {
              moves.push(moved);
              Carried::Gpu {
                copy,
                length,
                readback_size,
              }
            }
            None => {
              let (group, binding) = copy.binding;
              let bytes =
                gpu
                  .read()
                  .unwrap()
                  .read_buffer(group, binding, readback_size);
              self.env.io.record_gpu_to_cpu_sync(&entry.name);
              let value = Value::from_gpu_bytes(&bytes, &entry.ty);
              Carried::Words {
                words: value_to_shared_words(&value, &entry.ty),
                on_gpu: None,
              }
            }
          },
          Carried::Words { words, on_gpu } => {
            let on_gpu = on_gpu.filter(|copy| match kept(copy) {
              Some(moved) => {
                moves.push(moved);
                true
              }
              None => false,
            });
            Carried::Words { words, on_gpu }
          }
          other => other,
        };
        (index, carried)
      })
      .collect();
    gpu.write().unwrap().update_for_reload_carrying(
      self.env.wgsl(),
      &self.env.binding_infos(),
      self.env.gpu_entries(),
      &moves,
    );
    self.env.io.set_gpu(gpu);
    adopted
  }

  /// Adopts var `name`'s value left on the GPU: marked newer there, so the
  /// first CPU read reads it back. A runtime-sized array keeps its length on
  /// the CPU, which reads it without a readback.
  fn adopt_gpu_newer(
    &mut self,
    name: &Arc<str>,
    ty: &Type,
    length: Option<usize>,
  ) {
    if let Some(length) = length {
      if let Some((region, _)) = self.program.get_dyn_memory_region(name) {
        self.program.dyn_memory[usize::from(region)] = DynMemory::Zeroed {
          elements: length as u32,
        };
      }
      self
        .env
        .bind(name.clone(), Value::ZeroedArray { length }, ty.clone());
    }
    if let Some(binding) = self.host_binding(name) {
      self.program.gpu_newer[usize::from(binding)] = true;
    }
    self
      .env
      .set_buffer_state(name.clone(), SharedBufferState::CPUOutOfDate);
  }

  /// Writes `words`, var `name`'s value in the wire format, where this
  /// program keeps it.
  fn write_words(&mut self, name: &Arc<str>, ty: &Type, words: &[u32]) {
    match self.storage(name) {
      Some(Storage::Vm(storage)) => {
        let program = &mut self.program;
        decode_storage(
          &storage,
          &ValueLayout::of(ty),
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
      Some(Storage::Host) => {
        self.env.bind(
          name.clone(),
          shared_words_to_value(words, ty),
          ty.clone(),
        );
      }
      None => {}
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

  /// Var `name`'s GPU buffer binding, if it has one (not a texture's or a
  /// sampler's).
  fn gpu_copy(&self, name: &Arc<str>) -> Option<GpuCopy> {
    let binding = self.host_binding(name)?;
    let (group, binding, space) =
      self.program.code.host_bindings[usize::from(binding)].gpu?;
    (space != VariableAddressSpace::Handle).then_some(GpuCopy {
      binding: (group, binding),
      space,
    })
  }

  /// The element count of var `name`, when it's a runtime-sized array.
  fn array_length(
    &self,
    name: &Arc<str>,
    ty: &Type,
    storage: &Storage,
  ) -> Result<Option<usize>, EvalError> {
    Ok(match storage {
      Storage::Vm(SharedVarStorage::DynMemory { region, stride }) => Some(
        self.program.dyn_memory[usize::from(*region)]
          .len_elements(usize::from(*stride)) as usize,
      ),
      Storage::Vm(SharedVarStorage::Slots { .. }) => None,
      Storage::Host
        if matches!(ty, Type::Array(Some(ConcreteArraySize::Unsized), _)) =>
      {
        match self.env.lookup(name)? {
          Value::Array(elements) => Some(elements.len()),
          Value::ZeroedArray { length } => Some(*length),
          _ => Some(0),
        }
      }
      Storage::Host => None,
    })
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
