//! Calling into the game's scripts.
//!
//! - Each script runs in a VM, on its root entity (the worldspawn, which has the VM's
//!   [`QcVmInstance`]). Entities belong to a VM through `QcOwnedBy`.
//! - Named functions (entry points such as `StartFrame` and `CSQC_UpdateView`, and spawn functions)
//!   are called with [`call_named`].
//! - Function values (e.g. the `think` field) are [`ScriptFn`]s, which are called with
//!   [`call_fn`].
//! - What the script defines (functions, fields and globals) is in its [`ScriptSchema`], which is
//!   inserted on the VM's root when the script is loaded (and reloaded), see [`qc`].
//!
//! Both work from inside builtins too, including while the VM is running (e.g. to run touch
//! functions from a movement builtin): QuakeC runs re-entrantly.

pub mod qc;

use bevy::prelude::*;
use bevy_qcvm_scripting::{
    QcFunction, QcVmExt as _, QcVmInstance,
    qcvm::{self, Type},
};
use hashbrown::HashMap;

use crate::{QcValue, qc_error};

/// A function value from a script (e.g. in an entity's `think` field), which may be null. Function
/// values are only meaningful in the VM they came from.
pub type ScriptFn = QcFunction;

/// The name of `function` in the VM with root `root` (empty for the null function, or if the VM
/// isn't loaded).
pub fn function_name(world: &World, root: Entity, function: &ScriptFn) -> String {
    world
        .get::<QcVmInstance>(root)
        .and_then(|instance| function.name(instance.vm()))
        .and_then(|name| name.to_string_lossy().map(|name| name.into_owned()))
        .unwrap_or_default()
}

/// A field or global that a script defines.
#[derive(Debug, Clone, PartialEq)]
pub struct ScriptVar {
    pub name: String,
    /// The offset of the field (as passed to builtins such as `find`) or global. Vectors and their
    /// `_x` etc. components alias, as in QuakeC.
    pub offset: u16,
    pub ty: Type,
}

/// What a VM's script defines, on the VM's root. The VM is loaded once this exists.
///
/// This is made by the glue code of the script's language (e.g. [`qc`]) whenever the script is
/// loaded or reloaded.
#[derive(Component, Debug, Clone, Default)]
pub struct ScriptSchema {
    /// The functions that the script defines (including builtins it declares), by name.
    pub functions: HashMap<String, ScriptFn>,
    /// The entity fields that the script defines, in the order it defines them (which builtins
    /// such as `entityfieldname` number them in). Some may have types that fields can't be stored
    /// as (see [`crate::is_storable`]).
    pub fields: Vec<ScriptVar>,
    /// The globals that are stored by the engine (those in the defs, and the extension globals
    /// the engine asked for), including vector components.
    pub globals: Vec<ScriptVar>,
    /// The initial values of the globals in [`ScriptSchema::globals`] (without vector
    /// components, which are initialised with their vector), by name.
    pub initial_globals: Vec<(String, QcValue)>,
}

impl ScriptSchema {
    /// The function called `name`, if the script defines it.
    pub fn function_name(&self, function: &ScriptFn) -> Option<&str> {
        self.functions.iter().find(|(_, f)| *f == function).map(|(name, _)| name.as_str())
    }

    /// The function called `name`, if the script defines it.
    pub fn function(&self, name: &str) -> Option<&ScriptFn> {
        self.functions.get(name)
    }

    pub fn defines(&self, name: &str) -> bool {
        self.functions.contains_key(name)
    }
}

/// Converts arguments for the VM with root `root`.
fn script_args(root: Entity, args: impl IntoIterator<Item = QcValue>) -> Vec<qcvm::Value> {
    args.into_iter().map(|arg| arg.to_qc(root)).collect()
}

/// Calls a function value of the VM with root `root` with `args`, returning what it returned.
/// Calling the null function does nothing.
pub fn call_fn(
    world: &mut World,
    root: Entity,
    function: &ScriptFn,
    args: impl IntoIterator<Item = QcValue>,
) -> anyhow::Result<qcvm::Value> {
    if function.is_null() {
        // TODO: This might actually be valid! Check against Quake and re-evaluate.
        warn!("Tried to call the null function");
        return Ok(qcvm::Value::Void);
    }
    seismon_core::perf_count!(crate::counters::CALLS);
    seismon_core::perf_span_detailed!("qc_call");
    let args = script_args(root, args);
    let mut vm = world
        .get_entity_mut(root)
        .map_err(|_| qc_error(format!("The root of the QuakeC VM, {root}, doesn't exist")))?;
    vm.call(function.clone(), args)
}

/// Calls the function named `name` of the VM with root `root`, returning what it returned, or
/// `None` if the VM's script doesn't define it (or isn't loaded).
pub fn call_named(
    world: &mut World,
    root: Entity,
    name: &str,
    args: impl IntoIterator<Item = QcValue>,
) -> anyhow::Result<Option<qcvm::Value>> {
    let Some(function) = world.get::<QcVmInstance>(root).and_then(|vm| vm.function(name)) else {
        return Ok(None);
    };
    seismon_core::perf_span!("qc_call_named", name);
    seismon_core::perf_count!(crate::counters::CALLS);
    let args = script_args(root, args);
    let mut vm = world.entity_mut(root);
    vm.call(function, args).map(Some).map_err(|e| e.context(format!("in {name}")))
}

/// A return value as a float, e.g. for functions that return whether they handled something.
/// Values that aren't numbers are 0.
pub fn as_f32(value: &qcvm::Value) -> f32 {
    match *value {
        qcvm::Value::Float(f) => f,
        qcvm::Value::Vector(v) => v.x,
        _ => 0.,
    }
}
