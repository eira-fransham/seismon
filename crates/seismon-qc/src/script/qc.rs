//! Loading QuakeC (`progs.dat` and `csprogs.dat`) VMs.
//!
//! This spawns the root entity that a `progs.dat` is loaded on (with the [`QcVmConfig`] that
//! `bevy_qcvm_scripting` loads it with), and makes the [`ScriptSchema`] from the loaded VM.

use bevy::prelude::*;
use bevy_mod_commands::CvarValue;
use bevy_qcvm_scripting::{
    QcFunction, QcProgs, QcProgsHandle, QcStorageComponent, QcVmConfig, QcVmInstance, QcVmLoaded,
    QcWorldspawn,
    qcvm::{self, Backend, Type},
};
use hashbrown::HashMap;

use super::{ScriptSchema, ScriptVar};
use crate::{QcValue, VmStorage, is_storable};

/// Makes the [`ScriptSchema`] of each VM when it is loaded.
pub fn build(app: &mut App) {
    app.add_observer(insert_schema);
}

/// Spawns the root of a QuakeC VM, which loads `progs`. The VM is loaded once the root has a
/// [`ScriptSchema`] (see [`super`]). If it fails to load, the root gets a
/// [`QcVmLoadError`](bevy_qcvm_scripting::QcVmLoadError).
///
/// `bundle` is anything else that the root needs, e.g. its `Name` and [`QcStorage`] (if the
/// storage doesn't depend on the [`ScriptSchema`]).
///
/// [`QcStorage`]: crate::QcStorage
pub fn spawn_vm(
    world: &mut World,
    progs: Handle<QcProgs>,
    config: QcVmConfig,
    bundle: impl Bundle,
) -> Entity {
    world
        .spawn((
            QcWorldspawn,
            config,
            QcStorageComponent::new(VmStorage::default()),
            QcProgsHandle(progs),
            bundle,
        ))
        .id()
}

/// The backend chosen by a value of the server's `pr_jit` cvar, defaults to the interpreter.
pub fn backend_for(pr_jit: Option<&CvarValue>) -> Backend {
    let Some(value) = pr_jit else {
        return Backend::Interpreter;
    };
    match value.read::<f32>() {
        Ok(0.) => Backend::Interpreter,
        Ok(_) => Backend::Jit,
        Err(_) => {
            warn!("Invalid pr_jit {:?}, using the interpreter", value.as_str());
            Backend::Interpreter
        }
    }
}

/// The CRC in the header of a `progs.dat`, which says which defs it was compiled against.
pub fn progs_crc(bytes: &[u8]) -> Option<i32> {
    Some(i32::from_le_bytes(bytes.get(4..8)?.try_into().ok()?))
}

/// Makes the [`ScriptSchema`] of a VM that has just been loaded (or reloaded), and inserts it on
/// its root.
fn insert_schema(loaded: On<QcVmLoaded>, mut commands: Commands, vms: Query<&QcVmInstance>) {
    let root = loaded.entity;
    let Ok(instance) = vms.get(root) else {
        return;
    };
    let schema = schema(instance);
    commands.entity(root).insert(schema);
}

fn schema(context: &QcVmInstance) -> ScriptSchema {
    let vm = context.vm();

    let mut functions = HashMap::new();
    for def in vm.functions().iter() {
        if def.index == 0 {
            continue;
        }
        functions
            .entry(def.name.to_string_lossy().unwrap_or_default().into_owned())
            .or_insert(QcFunction::from_index(def.index));
    }

    let fields = vm
        .field_defs()
        .iter()
        .filter_map(|def| {
            let ty = Type::try_from(def.type_).ok()?;
            Some(ScriptVar {
                name: def.name.to_string_lossy()?.into_owned(),
                offset: def.offset,
                ty,
            })
        })
        .collect::<Vec<_>>();

    // The globals in the defs are at fixed addresses (even if the `progs.dat` has no defs for
    // them), and the host globals are wherever the `progs.dat` put them.
    let mut globals = context
        .defs()
        .globals()
        .into_iter()
        .map(|info| {
            (info.name.to_owned(), info.offset, info.type_, info.vector_root == info.offset)
        })
        .chain(
            context
                .layout()
                .host_globals()
                .iter()
                .filter(|global| context.defs().global_by_name(&global.name).is_none())
                .flat_map(|global| {
                    let name = global.name.to_string();
                    let components = if global.type_ == Type::Vector {
                        ["_x", "_y", "_z"]
                            .into_iter()
                            .zip(0..)
                            .map(|(suffix, i)| {
                                (format!("{name}{suffix}"), global.offset + i, Type::Float, false)
                            })
                            .collect()
                    } else {
                        Vec::new()
                    };
                    std::iter::once((name, global.offset, global.type_, true)).chain(components)
                }),
        )
        .filter(|&(_, _, ty, _)| is_storable(ty))
        .collect::<Vec<_>>();
    globals.sort_by_key(|&(_, offset, ty, _)| (offset, ty != Type::Vector));

    let initial_globals = globals
        .iter()
        .filter(|&&(_, _, _, is_root)| is_root)
        .filter_map(|(name, offset, ty, _)| {
            Some((name.clone(), initial_value(context, *offset, *ty)?))
        })
        .collect();

    ScriptSchema {
        functions,
        fields,
        globals: globals
            .into_iter()
            .map(|(name, offset, ty, _)| ScriptVar { name, offset, ty })
            .collect(),
        initial_globals,
    }
}

/// The initial value of the global at `offset` from the `progs.dat`.
fn initial_value(context: &QcVmInstance, offset: u16, ty: Type) -> Option<QcValue> {
    let world = context.worldspawn();
    let vm = context.vm();
    let value = match ty {
        Type::Vector => {
            return vm.initial_global_vector(offset).ok().map(QcValue::Vector);
        }
        _ => vm.initial_global(offset).ok()?,
    };

    Some(match value {
        qcvm::Value::Float(f) => QcValue::Float(f),
        qcvm::Value::Vector(v) => QcValue::Vector(v),
        qcvm::Value::String(s) => QcValue::String(s),
        // Entities can only be initialised to world.
        qcvm::Value::Entity(_) => QcValue::Entity(world),
        qcvm::Value::Function(f @ qcvm::Function::Index(_)) => QcValue::Function(f.into()),
        // The progs can only initialise globals to their own functions.
        qcvm::Value::Function(qcvm::Function::Host(_)) | qcvm::Value::Field(_) => return None,
        qcvm::Value::Void => QcValue::zero(ty, world)?,
    })
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn backend_for_pr_jit() {
        let backend = |value: &str| backend_for(Some(&CvarValue::new(value)));

        // Off by default, and any nonzero value turns it on.
        assert_eq!(backend_for(None), Backend::Interpreter);
        assert_eq!(backend("1"), Backend::Jit);
        assert_eq!(backend("2"), Backend::Jit);
        assert_eq!(backend("0"), Backend::Interpreter);
        assert_eq!(backend("not a number"), Backend::Interpreter);
    }
}
