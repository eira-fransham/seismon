//! Where each QuakeC VM stores its fields and globals.
//!
//! Each VM's worldspawn has a [`QcStorage`], which the engine uses to access fields and globals
//! by name. The VM itself accesses them by offset, through [`VmStorage`], which looks up the
//! [`QcStorage`]'s handle for each offset the first time QuakeC uses it.

use std::{any::Any, fmt, sync::Arc};

use bevy::prelude::*;
use bevy_qcvm_scripting::{
    QcFunction, QcLayout, StorageResult, Value,
    qcvm::{Type, VectorField, userdata::AddrError},
    vm_root,
};
use parking_lot::RwLock;

use super::QcValue;

/// A field or global which has been looked up by name, so that it can be accessed (repeatedly)
/// without looking it up again. Only valid with the storage it came from, until the next level is
/// loaded.
#[derive(Copy, Clone, Debug, PartialEq, Eq)]
pub struct QcHandle {
    /// The type of the field or global.
    pub kind: Type,
    /// Which field or global this is, as defined by the [`QcStorageImpl`].
    pub index: u32,
}

/// Reads one field of the entity it's given, or one global of the worldspawn it's given, without
/// looking anything up by name or handle. `None` means the entity has no QuakeC fields (e.g. it was
/// removed).
pub type DirectGet = Arc<dyn Fn(&World, Entity) -> Option<QcValue> + Send + Sync>;

/// Writes one field of the entity it's given, or one global of the worldspawn it's given, as
/// [`QcStorageImpl::set_field`] does.
pub type DirectSet = Arc<dyn Fn(&mut World, Entity, QcValue) -> anyhow::Result<()> + Send + Sync>;

/// A way to access one field or global directly, which [`VmStorage`] resolves once per offset, so
/// that QuakeC's accesses skip the storage's lookups.
#[derive(Clone)]
pub struct DirectAccess {
    pub get: DirectGet,
    pub set: DirectSet,
}

/// The fields, globals and entities of a QuakeC VM.
///
/// Every method is given the world, and implementations find the VM's state from it (e.g. from
/// resources for the server, or components of the VM's worldspawn). Methods that take an entity
/// are only called with entities that belong to the VM.
pub trait QcStorageImpl: Any + Send + Sync + 'static {
    /// Looks up the entity field named `name`, if there is one.
    fn field(&self, world: &World, name: &str) -> Option<QcHandle>;

    /// Looks up the global named `name`, if there is one.
    fn global(&self, world: &World, name: &str) -> Option<QcHandle>;

    /// The name of the entity field at `offset` (as passed to builtins such as `find`).
    fn field_name(&self, world: &World, offset: u16) -> Option<String>;

    /// The entity field at `offset` (as passed to builtins such as `find`).
    fn field_at(&self, world: &World, offset: u16) -> Option<QcHandle> {
        self.field(world, &self.field_name(world, offset)?)
    }

    /// The first entity with an edict number greater than `after` whose string field `field` is
    /// `value`, as `find` returns, if the storage has a faster way to find it than checking every
    /// entity. `None` if it doesn't, and `Some(None)` if there is no such entity.
    fn find_string(
        &self,
        world: &mut World,
        after: usize,
        field: QcHandle,
        value: &[u8],
    ) -> Option<Option<Entity>> {
        let _ = (world, after, field, value);
        None
    }

    /// Gets a field of `entity`.
    fn get_field(
        &self,
        world: &World,
        entity: Entity,
        field: QcHandle,
    ) -> Result<QcValue, anyhow::Error>;

    /// Sets a field of `entity`.
    ///
    /// This must only change that field, and store `value` as it is (so that getting the field
    /// returns `value`), as QuakeC caches fields and globals between builtin calls (see
    /// `VmOptions::cache_host_access`). The same goes for [`QcStorageImpl::set_global`].
    fn set_field(
        &self,
        world: &mut World,
        entity: Entity,
        field: QcHandle,
        value: QcValue,
    ) -> Result<(), anyhow::Error>;

    /// Gets a global.
    fn get_global(&self, world: &World, global: QcHandle) -> Result<QcValue, anyhow::Error>;

    /// Sets a global.
    fn set_global(
        &self,
        world: &mut World,
        global: QcHandle,
        value: QcValue,
    ) -> Result<(), anyhow::Error>;

    /// A direct way to access `field`, valid until the next level is loaded, if the storage has
    /// one. Otherwise [`QcStorageImpl::get_field`] and [`QcStorageImpl::set_field`] are used.
    fn field_access(&self, world: &World, field: QcHandle) -> Option<DirectAccess> {
        let _ = (world, field);
        None
    }

    /// A direct way to access `global` (given the VM's worldspawn), as for
    /// [`QcStorageImpl::field_access`].
    fn global_access(&self, world: &World, global: QcHandle) -> Option<DirectAccess> {
        let _ = (world, global);
        None
    }

    /// The edict number of `entity`, if it is allocated.
    fn edict(&self, world: &World, entity: Entity) -> Option<usize>;

    /// The edict number that `entity` had before it was removed. QuakeC often keeps using
    /// entities it has just removed (e.g. with `nextent`).
    fn freed_edict(&self, world: &World, entity: Entity) -> Option<usize>;

    /// The first allocated entity with an edict number greater than `after`.
    fn next_edict(&self, world: &World, after: usize) -> Option<(usize, Entity)>;

    /// Allocates a new entity, with every field zero.
    fn spawn(&self, world: &mut World) -> Result<Entity, anyhow::Error>;

    /// Removes `entity`.
    fn free(&self, world: &mut World, entity: Entity) -> Result<(), anyhow::Error>;

    /// A random number in `[0, 1]`, as returned by `random`.
    fn random(&self, world: &mut World) -> f32;

    /// Formats every field of `entity`, as `objerror` prints it.
    fn format_entity(&self, world: &World, entity: Entity) -> String;
}

/// The storage of a QuakeC VM, on its worldspawn.
#[derive(Component, Clone)]
pub struct QcStorage(pub Arc<dyn QcStorageImpl>);

impl fmt::Debug for QcStorage {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.debug_tuple("QcStorage").finish_non_exhaustive()
    }
}

/// The storage of the VM that `entity` belongs to, along with that VM's worldspawn.
pub fn storage_of(world: &World, entity: Entity) -> Option<(Entity, Arc<dyn QcStorageImpl>)> {
    let root = vm_root(world, entity)?;
    let storage = world.get::<QcStorage>(root)?;
    Some((root, storage.0.clone()))
}

/// The error for accessing a field or global that doesn't exist. QuakeC treats this as the address
/// being out of range.
pub fn no_such_field(name: &str) -> anyhow::Error {
    anyhow::format_err!("No QuakeC field or global named {name}")
}

/// A field or global that QuakeC accesses at an offset, and the handle it has in the [`QcStorage`]
/// once it has been looked up.
struct Slot {
    /// The name that the [`QcStorage`] knows it by (`{name}_x` etc. for vector components).
    name: String,
    handle: std::sync::OnceLock<QcHandle>,
    /// The storage's direct access, once the handle is known (`None` if it has none).
    direct: std::sync::OnceLock<Option<DirectAccess>>,
}

impl Slot {
    fn new(name: &str, component: Option<VectorField>) -> Self {
        let name = match component {
            Some(VectorField::Y) => format!("{name}_y"),
            Some(VectorField::Z) => format!("{name}_z"),
            Some(VectorField::XOrScalar) => format!("{name}_x"),
            None => name.to_owned(),
        };
        Self { name, handle: Default::default(), direct: Default::default() }
    }

    /// The storage's direct access to this slot, looked up with `lookup` once the handle is known.
    fn direct(&self, lookup: impl FnOnce() -> Option<DirectAccess>) -> Option<&DirectAccess> {
        self.direct.get_or_init(lookup).as_ref()
    }

    /// The handle, looked up with `lookup` the first time it's found.
    fn handle(&self, lookup: impl FnOnce(&str) -> Option<QcHandle>) -> StorageResult<QcHandle> {
        if let Some(handle) = self.handle.get() {
            return Ok(*handle);
        }
        // Not cached when it's missing, as the storage may not have its tables yet.
        let handle = lookup(&self.name).ok_or(AddrError::OutOfRange)?;
        Ok(*self.handle.get_or_init(|| handle))
    }
}

/// The slots of fields or globals, by offset: as accessed as a scalar, and as a vector.
type Slots = Vec<[Option<Slot>; 2]>;

fn slots<'a>(
    entries: impl IntoIterator<Item = (u16, &'a str, Type, Option<VectorField>)>,
) -> Slots {
    let mut out: Slots = Vec::new();
    for (offset, name, ty, component) in entries {
        let index = usize::from(offset);
        if out.len() <= index {
            out.resize_with(index + 1, || [None, None]);
        }
        let slot = usize::from(ty == Type::Vector && component.is_none());
        out[index][slot] = Some(Slot::new(name, component));
    }
    out
}

fn slot(slots: &Slots, offset: u16, ty: Type) -> StorageResult<&Slot> {
    let [scalar, vector] = slots.get(usize::from(offset)).ok_or(AddrError::OutOfRange)?;
    match ty {
        Type::Vector => vector.as_ref(),
        _ => scalar.as_ref(),
    }
    .ok_or(AddrError::OutOfRange)
}

/// The handles that `OP_STATE` uses.
struct StateHandles {
    self_: QcHandle,
    time: QcHandle,
    nextthink: QcHandle,
    frame: QcHandle,
    think: QcHandle,
}

/// What [`VmStorage`] knows about the VM it was bound to.
struct Bound {
    worldspawn: Entity,
    fields: Slots,
    globals: Slots,
    storage: std::sync::OnceLock<Arc<dyn QcStorageImpl>>,
    state: std::sync::OnceLock<StateHandles>,
}

/// The storage that the VM uses ([`bevy_qcvm_scripting::QcStorage`]), which accesses fields and
/// globals by offset through the [`QcStorage`] on the VM's worldspawn.
#[derive(Default)]
pub struct VmStorage {
    bound: RwLock<Option<Bound>>,
}

fn other(error: anyhow::Error) -> AddrError<anyhow::Error> {
    AddrError::Other { error }
}

/// The error for accessing a field of an entity without QuakeC fields (e.g. one that was removed).
/// Cheap to make, as QuakeC often reads fields of removed entities, which read as zero.
#[derive(Debug)]
struct NoQcFields(Entity);

impl fmt::Display for NoQcFields {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "{} has no QuakeC fields", self.0)
    }
}

impl std::error::Error for NoQcFields {}

impl VmStorage {
    fn bound(&self) -> StorageResult<parking_lot::MappedRwLockReadGuard<'_, Bound>> {
        parking_lot::RwLockReadGuard::try_map(self.bound.read(), Option::as_ref)
            .map_err(|_| other(anyhow::format_err!("The storage isn't bound to a VM")))
    }
}

impl Bound {
    /// The worldspawn's [`QcStorage`].
    fn storage(&self, world: &World) -> StorageResult<&Arc<dyn QcStorageImpl>> {
        if let Some(storage) = self.storage.get() {
            return Ok(storage);
        }
        let worldspawn = self.worldspawn;
        let storage = world.get::<QcStorage>(worldspawn).ok_or_else(|| {
            other(anyhow::format_err!("The QuakeC VM of {worldspawn} has no storage"))
        })?;
        Ok(self.storage.get_or_init(|| storage.0.clone()))
    }

    #[allow(clippy::too_many_arguments)]
    fn set(
        &self,
        world: &mut World,
        slots: &Slots,
        offset: u16,
        entity: Entity,
        value: Value,
        set: impl FnOnce(&dyn QcStorageImpl, &mut World, QcHandle, QcValue) -> anyhow::Result<()>,
        lookup: impl FnOnce(&dyn QcStorageImpl, &World, &str) -> Option<QcHandle>,
        direct: impl FnOnce(&dyn QcStorageImpl, &World, QcHandle) -> Option<DirectAccess>,
    ) -> StorageResult<()> {
        let ty = if matches!(value, Value::Vector(_)) { Type::Vector } else { Type::AnyScalar };
        let slot = slot(slots, offset, ty)?;
        let storage = self.storage(world)?;
        let handle = slot.handle(|name| lookup(&**storage, world, name))?;
        let value = QcValue::from_qc(value, handle.kind, self.worldspawn).map_err(other)?;
        if let Some(access) = slot.direct(|| direct(&**storage, world, handle)) {
            let set = access.set.clone();
            return set(world, entity, value).map_err(other);
        }
        let storage = storage.clone();
        set(&*storage, world, handle, value).map_err(other)
    }

    /// Gets the field or global in `slots` at `offset`, of `entity`.
    #[allow(clippy::too_many_arguments)]
    fn get(
        &self,
        world: &World,
        slots: &Slots,
        offset: u16,
        ty: Type,
        entity: Entity,
        get: impl FnOnce(&dyn QcStorageImpl, QcHandle) -> anyhow::Result<QcValue>,
        lookup: impl FnOnce(&dyn QcStorageImpl, &str) -> Option<QcHandle>,
        direct: impl FnOnce(&dyn QcStorageImpl, QcHandle) -> Option<DirectAccess>,
    ) -> StorageResult<Value> {
        let slot = slot(slots, offset, ty)?;
        let storage = self.storage(world)?;
        let handle = slot.handle(|name| lookup(&**storage, name))?;
        let value = match slot.direct(|| direct(&**storage, handle)) {
            Some(access) => (access.get)(world, entity)
                .ok_or_else(|| other(anyhow::Error::new(NoQcFields(entity))))?,
            None => get(&**storage, handle).map_err(other)?,
        };
        Ok(value.to_qc(self.worldspawn))
    }

    /// The handles that `OP_STATE` uses.
    fn state_handles(
        &self,
        storage: &dyn QcStorageImpl,
        world: &World,
    ) -> anyhow::Result<&StateHandles> {
        if let Some(handles) = self.state.get() {
            return Ok(handles);
        }
        let global = |name: &str| storage.global(world, name).ok_or_else(|| no_such_field(name));
        let field = |name: &str| storage.field(world, name).ok_or_else(|| no_such_field(name));
        let handles = StateHandles {
            self_: global("self")?,
            time: global("time")?,
            nextthink: field("nextthink")?,
            frame: field("frame")?,
            think: field("think")?,
        };
        Ok(self.state.get_or_init(|| handles))
    }
}

impl bevy_qcvm_scripting::QcStorage for VmStorage {
    fn bind(&self, _world: &mut World, layout: &QcLayout) -> anyhow::Result<()> {
        let entries = |defs: &[bevy_qcvm_scripting::LayoutEntry]| {
            defs.iter().map(|def| (def.offset, def.name.to_string(), def.type_)).collect::<Vec<_>>()
        };
        let fields = entries(layout.field_defs());
        let globals = layout
            .host_globals()
            .iter()
            .map(|global| (global.offset, global.name.to_string(), global.type_))
            .collect::<Vec<_>>();
        let expand = |defs: &[(u16, String, Type)]| {
            let mut out = Vec::new();
            for (offset, name, ty) in defs {
                out.push((*offset, name.clone(), *ty, None));
                if *ty == Type::Vector {
                    for (i, component) in VectorField::FIELDS.into_iter().enumerate() {
                        out.push((offset + i as u16, name.clone(), Type::Float, Some(component)));
                    }
                }
            }
            out
        };
        let (fields, globals) = (expand(&fields), expand(&globals));
        let slots_of = |defs: &[(u16, String, Type, Option<VectorField>)]| {
            slots(defs.iter().map(|(offset, name, ty, c)| (*offset, name.as_str(), *ty, *c)))
        };

        *self.bound.write() = Some(Bound {
            fields: slots_of(&fields),
            globals: slots_of(&globals),
            worldspawn: layout.worldspawn(),
            storage: Default::default(),
            state: Default::default(),
        });
        Ok(())
    }

    fn get_field(
        &self,
        world: &World,
        entity: Entity,
        offset: u16,
        ty: Type,
    ) -> StorageResult<Value> {
        crate::perf_count!(QC_FIELD_GETS);
        let bound = self.bound()?;
        bound.get(
            world,
            &bound.fields,
            offset,
            ty,
            entity,
            |storage, handle| storage.get_field(world, entity, handle),
            |storage, name| storage.field(world, name),
            |storage, handle| storage.field_access(world, handle),
        )
    }

    fn set_field(
        &self,
        world: &mut World,
        entity: Entity,
        offset: u16,
        value: Value,
    ) -> StorageResult<()> {
        crate::perf_count!(QC_FIELD_SETS);
        let bound = self.bound()?;
        bound.set(
            world,
            &bound.fields,
            offset,
            entity,
            value,
            |storage, world, handle, value| storage.set_field(world, entity, handle, value),
            |storage, world, name| storage.field(world, name),
            |storage, world, handle| storage.field_access(world, handle),
        )
    }

    fn get_global(&self, world: &World, offset: u16, ty: Type) -> StorageResult<Value> {
        let bound = self.bound()?;
        bound.get(
            world,
            &bound.globals,
            offset,
            ty,
            bound.worldspawn,
            |storage, handle| storage.get_global(world, handle),
            |storage, name| storage.global(world, name),
            |storage, handle| storage.global_access(world, handle),
        )
    }

    fn set_global(&self, world: &mut World, offset: u16, value: Value) -> StorageResult<()> {
        let bound = self.bound()?;
        bound.set(
            world,
            &bound.globals,
            offset,
            bound.worldspawn,
            value,
            |storage, world, handle, value| storage.set_global(world, handle, value),
            |storage, world, name| storage.global(world, name),
            |storage, world, handle| storage.global_access(world, handle),
        )
    }

    /// Sets `self`'s `frame`, `nextthink` and `think`, as Quake's `OP_STATE` does.
    fn state(&self, world: &mut World, frame: f32, think: QcFunction) -> anyhow::Result<()> {
        let bound = self.bound().map_err(|e| match e {
            AddrError::Other { error } => error,
            AddrError::OutOfRange => anyhow::format_err!("The storage isn't bound to a VM"),
        })?;
        let storage = bound
            .storage(world)
            .map_err(|_| anyhow::format_err!("The QuakeC VM has no storage"))?
            .clone();
        let handles = bound.state_handles(&*storage, world)?;
        let QcValue::Entity(entity) = storage.get_global(world, handles.self_)? else {
            anyhow::bail!("`self` is not an entity");
        };
        let QcValue::Float(time) = storage.get_global(world, handles.time)? else {
            anyhow::bail!("`time` is not a float");
        };
        for (handle, value) in [
            (handles.nextthink, QcValue::Float(time + 0.1)),
            (handles.frame, QcValue::Float(frame)),
            (handles.think, QcValue::Function(think.clone())),
        ] {
            storage.set_field(world, entity, handle, value)?;
        }
        Ok(())
    }
}
