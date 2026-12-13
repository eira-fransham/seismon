//! Values of QuakeC fields and globals.

use bevy::prelude::*;
use bevy_qcvm_scripting::{
    QcString,
    qcvm::{self, EntityRef, Type},
};

use crate::common::script::{self, ScriptFn};

/// The value of a field or global.
#[derive(Debug, Clone, PartialEq)]
pub enum QcValue {
    Float(f32),
    Vector(Vec3),
    String(QcString),
    /// An entity. `world` is the worldspawn entity.
    Entity(Entity),
    Function(ScriptFn),
}

impl QcValue {
    /// The zero value of type `ty`, or `None` if fields and globals can't have that type (see
    /// [`super::is_storable`]). Entities are zero when they're `world`.
    pub fn zero(ty: Type, world: Entity) -> Option<Self> {
        Some(match ty {
            Type::Float => Self::Float(0.),
            Type::Vector => Self::Vector(Vec3::ZERO),
            Type::String => Self::String(QcString::NULL),
            Type::Entity => Self::Entity(world),
            Type::Function => Self::Function(ScriptFn::NULL),
            Type::AnyScalar | Type::Void | Type::Field => return None,
        })
    }

    pub fn kind(&self) -> Type {
        match self {
            Self::Float(_) => Type::Float,
            Self::Vector(_) => Type::Vector,
            Self::String(_) => Type::String,
            Self::Entity(_) => Type::Entity,
            Self::Function(_) => Type::Function,
        }
    }
}

impl QcValue {
    /// This value as the VM passes it, for the VM on `worldspawn` (which is `world`).
    pub fn to_qc(&self, worldspawn: Entity) -> qcvm::Value {
        match self {
            Self::Float(f) => qcvm::Value::Float(*f),
            Self::Vector(v) => qcvm::Value::Vector(*v),
            Self::String(s) => qcvm::Value::String(s.clone()),
            Self::Entity(e) => qcvm::Value::Entity(entity_ref(worldspawn, *e)),
            Self::Function(f) => f.to_value(),
        }
    }

    /// A value from the VM, to store in a field or global of type `kind`. `void` is the zero of
    /// `kind`.
    pub fn from_qc(value: qcvm::Value, kind: Type, worldspawn: Entity) -> anyhow::Result<Self> {
        Ok(match (kind, value) {
            (_, qcvm::Value::Void) => Self::zero(kind, worldspawn)
                .ok_or_else(|| anyhow::format_err!("Fields and globals can't be of type {kind}"))?,
            (Type::Float, qcvm::Value::Float(f)) => Self::Float(f),
            (Type::Vector, qcvm::Value::Vector(v)) => Self::Vector(v),
            (Type::String, qcvm::Value::String(s)) => Self::String(s),
            (Type::Entity, qcvm::Value::Entity(e)) => Self::Entity(ref_entity(worldspawn, e)),
            (Type::Function, qcvm::Value::Function(f)) => Self::Function(f.into()),
            (kind, value) => {
                anyhow::bail!("Expected a QuakeC {kind}, found {value:?}")
            }
        })
    }
}

/// The QuakeC reference to `entity`, in the VM on `worldspawn` (which is `world`).
pub fn entity_ref(worldspawn: Entity, entity: Entity) -> EntityRef {
    if entity == worldspawn { None } else { std::num::NonZero::new(entity.to_bits()) }
}

/// The entity that a QuakeC reference refers to, in the VM on `worldspawn` (which is `world`).
pub fn ref_entity(worldspawn: Entity, entity: EntityRef) -> Entity {
    entity.map_or(worldspawn, |bits| Entity::from_bits(bits.get()))
}

/// Formats a value for debug output, using QuakeC-level concepts.
///
/// Functions are named from the `progs.dat` of the VM whose worldspawn is `root` (or have an
/// empty name without one), and `entity` formats entity references, e.g. as edict numbers.
pub fn format_value(
    world: &World,
    value: &QcValue,
    root: Option<Entity>,
    entity: impl FnOnce(Entity) -> String,
) -> String {
    match value {
        QcValue::Float(f) => format!("{f:?}"),
        QcValue::Vector(v) => format!("[{:?},{:?},{:?}]", v.x, v.y, v.z),
        QcValue::String(s) => format!("\"{}\"", s.as_bytes().unwrap_or_default().escape_ascii()),
        QcValue::Entity(e) => entity(*e),
        QcValue::Function(f) if f.is_null() => "null".to_owned(),
        QcValue::Function(f) => {
            let name = root.map(|root| script::function_name(world, root, f)).unwrap_or_default();
            format!("{name}()")
        }
    }
}
