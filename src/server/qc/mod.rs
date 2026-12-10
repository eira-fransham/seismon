//! Running the server's QuakeC (`progs.dat`) with `bevy_qcvm_scripting`.
//!
//! QuakeC entities are Bevy entities with the components in [`fields`], and the globals defined by
//! `progdefs.h` are in [`globals::QcGlobals`] on worldspawn. QuakeC accesses them through
//! [`VmStorage`](crate::common::qc::VmStorage), which uses [`ServerQcStorage`] for the server's
//! VM.

pub mod builtins;
pub mod edict;
pub mod fields;
pub mod find_index;
pub mod globals;

use std::sync::Arc;

use bevy::prelude::*;
pub use bevy_qcvm_scripting::QcScriptingPlugin;
use bevy_qcvm_scripting::{
    QcVmConfig, QcVmInstance, RemovedEntities,
    qcvm::{Backend, MissingArguments, VmOptions},
};

pub use crate::common::qc::is_storable;
use crate::common::{
    qc::{
        QC_MAX_STATEMENTS, QcStorage, QcStorageImpl, SsqcBuiltins, add_core_plugin,
        ext::add_shared_extensions,
        extension::SeismonExtensionPlugin,
        qc_error,
        storage::{self, QcHandle},
    },
    script::{self, ScriptFn},
};

use self::{
    edict::{Edict, EdictTable},
    fields::{FieldError, QcTables, QcValue},
};
use super::{ServerCtx, error::ServerError, rng::ServerRng};

/// Calls a function value of the level's script (e.g. an entity's `think`), ignoring what it
/// returns.
///
/// This is used for every call from the server into the script by function value, including from
/// inside builtins (e.g. touch functions run by `walkmove`).
pub fn call_fn(world: &mut World, function: &ScriptFn) -> Result<(), ServerError> {
    let root = world
        .get_resource::<QcTables>()
        .map(|tables| tables.worldspawn)
        .ok_or_else(|| qc_error("No level is loaded"))?;
    script::call_fn(world, root, function, [])?;
    Ok(())
}

/// Calls the function called `name` of the level's script (e.g. a spawn function), ignoring what
/// it returns. Returns whether the script defines it.
pub fn call_named(world: &mut World, name: &str) -> Result<bool, ServerError> {
    let Some(root) = world.get_resource::<QcTables>().map(|tables| tables.worldspawn) else {
        return Ok(false);
    };
    Ok(script::call_named(world, root, name, [])?.is_some())
}

/// The level's QuakeC VM.
///
/// Only code that needs the VM's own state (e.g. the globals that the `progs.dat` defines for
/// itself) should use this: everything else should go through the language-agnostic APIs in
/// [`crate::common::script`].
pub fn level_vm(world: &World, tables: &QcTables) -> Option<QcVmInstance> {
    world.get::<QcVmInstance>(tables.worldspawn).cloned()
}

/// The configuration of the server's VM, for the worldspawn that `progs.dat` is attached to.
///
/// `backend` is normally chosen by `pr_jit` (see [`backend_for`](crate::common::script::qc::backend_for)).
pub fn vm_config(backend: Backend) -> QcVmConfig {
    QcVmConfig::new::<SsqcBuiltins>(Arc::new(qcvm_defs_quake1::Quake1))
        .with_options(VmOptions {
            // `id1/progs.dat` relies on stale parameters: `ogre_smash12` calls `ai_charge()`
            // without its argument, so it gets whatever the last call left in `OFS_PARM0`.
            missing_arguments: MissingArguments::Stale,
            max_statements: QC_MAX_STATEMENTS,
            backend,
            // Not cached: `VmStorage` reads fields and globals directly from their components
            // (see `QcStorageImpl::field_access`), which costs less than filling the cache and
            // flushing it before every builtin call. On `qbj3_hcm` the cache made ticks ~10%
            // slower.
            cache_host_access: false,
            // Builtins are registered before any VM loads.
            cache_builtins: true,
        })
        // `remove` despawns entities, but QuakeC can still have them in fields and globals. In
        // Quake they are freed edicts, which read as zero, rather than errors.
        .with_removed_entities(RemovedEntities::Zero)
}

/// The storage of the server's VM: the components in [`fields`] and [`globals::QcGlobals`],
/// accessed through the [`QcTables`] and [`EdictTable`] of the current level.
pub fn server_storage() -> QcStorage {
    QcStorage(Arc::new(ServerQcStorage))
}

fn field_error(error: FieldError) -> anyhow::Error {
    match error {
        FieldError::NoSuchField { name } => storage::no_such_field(&name),
        other => anyhow::format_err!("{}", other.to_string()),
    }
}

fn tables(world: &World) -> Result<&QcTables, anyhow::Error> {
    world.get_resource::<QcTables>().ok_or_else(|| anyhow::format_err!("No level is loaded"))
}

fn server_error(error: ServerError) -> anyhow::Error {
    builtins::to_interop(error)
}

/// See [`server_storage`].
pub struct ServerQcStorage;

impl QcStorageImpl for ServerQcStorage {
    fn field(&self, world: &World, name: &str) -> Option<QcHandle> {
        world.get_resource::<QcTables>()?.fields.handle(name)
    }

    fn global(&self, world: &World, name: &str) -> Option<QcHandle> {
        world.get_resource::<QcTables>()?.globals.handle(name)
    }

    fn field_name(&self, world: &World, offset: u16) -> Option<String> {
        world.get_resource::<QcTables>()?.fields.name_at(offset).map(str::to_owned)
    }

    fn get_field(
        &self,
        world: &World,
        entity: Entity,
        field: QcHandle,
    ) -> Result<QcValue, anyhow::Error> {
        tables(world)?.fields.get_by(world, entity, field).map_err(field_error)
    }

    fn set_field(
        &self,
        world: &mut World,
        entity: Entity,
        field: QcHandle,
        value: QcValue,
    ) -> Result<(), anyhow::Error> {
        let fields = tables(world)?.fields.clone();
        fields.set_by(world, entity, field, value).map_err(field_error)
    }

    fn get_global(&self, world: &World, global: QcHandle) -> Result<QcValue, anyhow::Error> {
        let tables = tables(world)?;
        tables.globals.get_by(world, tables.worldspawn, global).map_err(field_error)
    }

    fn set_global(
        &self,
        world: &mut World,
        global: QcHandle,
        value: QcValue,
    ) -> Result<(), anyhow::Error> {
        let tables = tables(world)?;
        let (globals, worldspawn) = (tables.globals.clone(), tables.worldspawn);
        globals.set_by(world, worldspawn, global, value).map_err(field_error)
    }

    fn field_at(&self, world: &World, offset: u16) -> Option<QcHandle> {
        let fields = &world.get_resource::<QcTables>()?.fields;
        fields.handle(fields.name_at(offset)?)
    }

    fn find_string(
        &self,
        world: &mut World,
        after: usize,
        field: QcHandle,
        value: &[u8],
    ) -> Option<Option<Entity>> {
        if field.kind != bevy_qcvm_scripting::qcvm::Type::String {
            return None;
        }
        let after = u16::try_from(after).ok()?;
        let fields = world.get_resource::<QcTables>()?.fields.clone();
        let found = world.resource_scope(|world, mut table: Mut<EdictTable>| {
            table.bypass_change_detection().find_string(
                field.index,
                after,
                value,
                |index, entity| match fields.get_by(
                    world,
                    entity,
                    QcHandle { kind: field.kind, index },
                ) {
                    Ok(QcValue::String(s)) => s.as_bytes().map(Box::from),
                    _ => None,
                },
            )
        });
        Some(found.map(|(_, entity)| entity))
    }

    fn field_access(&self, world: &World, field: QcHandle) -> Option<storage::DirectAccess> {
        tables(world).ok()?.fields.direct_access(field)
    }

    fn global_access(&self, world: &World, global: QcHandle) -> Option<storage::DirectAccess> {
        tables(world).ok()?.globals.direct_access(global)
    }

    fn edict(&self, world: &World, entity: Entity) -> Option<usize> {
        world.get::<Edict>(entity).map(|edict| edict.0 as usize)
    }

    fn freed_edict(&self, world: &World, entity: Entity) -> Option<usize> {
        world.get_resource::<EdictTable>()?.freed_edict(entity).map(usize::from)
    }

    fn next_edict(&self, world: &World, after: usize) -> Option<(usize, Entity)> {
        world
            .get_resource::<EdictTable>()?
            .range((std::ops::Bound::Excluded(after), std::ops::Bound::Unbounded))
            .next()
            .map(|(edict, entity)| (edict as usize, entity))
    }

    fn spawn(&self, world: &mut World) -> Result<Entity, anyhow::Error> {
        ServerCtx::new(world).spawn_entity().map_err(server_error)
    }

    fn free(&self, world: &mut World, entity: Entity) -> Result<(), anyhow::Error> {
        ServerCtx::new(world).free(entity).map_err(server_error)
    }

    fn random(&self, world: &mut World) -> f32 {
        world.resource_mut::<ServerRng>().random_qc()
    }

    fn format_entity(&self, world: &World, entity: Entity) -> String {
        format_entity(world, entity)
    }
}

/// Sets up `bevy_qcvm_scripting` to run the server's QuakeC.
pub fn build(app: &mut App) {
    add_core_plugin(app);
    register_builtins(app);
}

/// Registers the server's builtins and adds its engine extensions.
pub fn register_builtins(app: &mut App) {
    builtins::register(app.world_mut());
    add_shared_extensions::<SsqcBuiltins>(app);
    app.add_plugins(
        SeismonExtensionPlugin::<_, SsqcBuiltins>::new(builtins::StatsExtension).hidden(),
    );
}

/// Formats every field of an entity, as `objerror` prints it.
pub fn format_entity(world: &World, entity: Entity) -> String {
    let Some(tables) = world.get_resource::<QcTables>() else {
        return format!("{entity}");
    };

    let mut out = String::from("{");
    for field in tables.fields.fields() {
        let Ok(value) = tables.fields.get(world, entity, &field.name) else {
            continue;
        };
        out.push_str(&format!(" {}: {},", field.name, format_value(world, &value)));
    }
    out.push_str(" }");
    out
}

/// Formats a value using QuakeC-level concepts (edict numbers, function names).
pub fn format_value(world: &World, value: &QcValue) -> String {
    match value {
        QcValue::Float(f) => format!("{f:?}"),
        QcValue::Vector(v) => format!("[{:?},{:?},{:?}]", v.x, v.y, v.z),
        QcValue::String(s) => format!("\"{}\"", s.as_bytes().unwrap_or_default().escape_ascii()),
        QcValue::Entity(e) => match world.get::<edict::Edict>(*e) {
            Some(edict) => format!("e{}", edict.0),
            // Removed entities are no longer edicts, but they're shown as the edict they were.
            None => match world.get_resource::<edict::EdictTable>().and_then(|t| t.freed_edict(*e))
            {
                Some(edict) => format!("e{edict}"),
                None => format!("{e}"),
            },
        },
        QcValue::Function(f) if f.is_null() => "null".to_owned(),
        QcValue::Function(f) => {
            let root = world.get_resource::<QcTables>().map(|tables| tables.worldspawn);
            let name = root.map(|root| script::function_name(world, root, f)).unwrap_or_default();
            format!("{name}()")
        }
    }
}
