//! Introspection of the calling VM's entity fields and functions (`entityfieldname`,
//! `putentityfieldstring`, `parseentitydata`, `isfunction`, `callfunction` etc.), as in FTEQW.

use arrayvec::ArrayVec;
use bevy::prelude::*;
use bevy_qcvm_scripting::{NamespaceBuilder, QcCall};
use bevy_qcvm_scripting::{
    QcField, QcString, Value,
    qcvm::{MAX_ARGS, Type, VmScalarType},
};

use super::{
    entities::{edict_of, entity_for_edict},
    qc_string, strings,
};
use crate::common::{
    qc::{
        QcValue, QcVmCtx,
        extension::SeismonExtension,
        qc_error,
        stub::{Any, Ent, S, string},
        text::com_parse,
        with_vm_ctx,
    },
    script::{self, ScriptFn},
};

/// Introspection of the calling VM's entity fields and functions.
#[derive(Debug, Clone, Copy, Default)]
pub struct ReflectionExtension;

impl SeismonExtension for ReflectionExtension {
    fn names(&self) -> &'static [&'static str] {
        &["DP_QC_ENTITYDATA", "DP_QC_ENTITYSTRING"]
    }

    fn builtins<N: 'static>(&self, ns: &mut NamespaceBuilder<'_, N>) {
        register(ns);
    }
}

/// FTEQW's field type numbers (`ev_*`).
fn field_type_number(kind: Type) -> f32 {
    let scalar = match kind {
        Type::Vector => return 3.,
        Type::Void | Type::AnyScalar => VmScalarType::Void,
        Type::String => VmScalarType::String,
        Type::Float => VmScalarType::Float,
        Type::Entity => VmScalarType::Entity,
        Type::Field => VmScalarType::FieldRef,
        Type::Function => VmScalarType::Function,
    };
    f32::from(scalar as u8)
}

/// The definition of field number `index` of the calling VM (`name`, offset and type).
fn field_def(ctx: &QcVmCtx<'_>, index: f32) -> Result<Option<(String, u16, Type)>, anyhow::Error> {
    if index < 0. {
        return Ok(None);
    }
    Ok(ctx
        .schema()?
        .fields
        .get(index as usize)
        .map(|field| (field.name.clone(), field.offset, field.ty)))
}

/// A field value as text, like FTEQW's `PR_UglyValueString`: numbers as they'd be written,
/// entities as their numbers and functions by name.
pub fn value_string(ctx: &QcVmCtx<'_>, value: &QcValue) -> Result<Vec<u8>, anyhow::Error> {
    Ok(match value {
        QcValue::Float(f) => f.to_string().into_bytes(),
        QcValue::Vector(v) => format!("{} {} {}", v.x, v.y, v.z).into_bytes(),
        QcValue::String(s) => s.as_bytes().unwrap_or_default().to_vec(),
        QcValue::Entity(e) => edict_of(ctx, *e).to_string().into_bytes(),
        QcValue::Function(f) => script::function_name(ctx.world, ctx.root, f).into_bytes(),
    })
}

/// Parses a field value of type `kind` from text (the reverse of [`value_string`]).
pub fn parse_value(
    ctx: &QcVmCtx<'_>,
    kind: Type,
    s: &[u8],
) -> Result<Option<QcValue>, anyhow::Error> {
    Ok(Some(match kind {
        Type::Float => QcValue::Float(strings::atof(s)),
        Type::Vector => QcValue::Vector(strings::stov(s)),
        Type::String => QcValue::String(QcString::from_bytes(s)),
        Type::Entity => {
            let edict = strings::atof(s).max(0.) as usize;
            match entity_for_edict(ctx, edict) {
                Some(entity) => QcValue::Entity(entity),
                None => return Ok(None),
            }
        }
        Type::Function => {
            let name = String::from_utf8_lossy(s);
            match ctx.schema()?.function(&name) {
                Some(function) => QcValue::Function(function.clone()),
                None if s.is_empty() => QcValue::Function(ScriptFn::NULL),
                None => return Ok(None),
            }
        }
        Type::Field | Type::AnyScalar | Type::Void => return Ok(None),
    }))
}

/// Sets the field `name` of `entity` from text, returning whether it worked.
fn put_field_string(
    ctx: &mut QcVmCtx<'_>,
    entity: Entity,
    name: &str,
    s: &[u8],
) -> Result<bool, anyhow::Error> {
    let Some(kind) = ctx.storage.field(ctx.world, name).map(|field| field.kind) else {
        return Ok(false);
    };
    match parse_value(ctx, kind, s)? {
        Some(value) => {
            ctx.set_field(entity, name, value)?;
            Ok(true)
        }
        None => Ok(false),
    }
}

/// Parses an entity's fields in the map format (`{ "key" "value" ... }`) from `s` into `entity`,
/// like `parseentitydata` (FTEQW's `ED_ParseEdict`). Returns the offset just after the closing
/// brace, or `None` if `s` doesn't start with an entity.
pub fn parse_entity_data(
    ctx: &mut QcVmCtx<'_>,
    entity: Entity,
    s: &[u8],
) -> Result<Option<usize>, anyhow::Error> {
    let Some(open) = com_parse(s, 0, false) else {
        return Ok(None);
    };
    if open.text != b"{" {
        return Ok(None);
    }

    let mut pos = open.end;
    loop {
        let Some(key) = com_parse(s, pos, false) else {
            return Ok(None);
        };
        if key.text == b"}" {
            return Ok(Some(key.end));
        }
        let Some(value) = com_parse(s, key.end, false) else {
            return Ok(None);
        };
        pos = value.end;

        let mut key_name = String::from_utf8_lossy(&key.text).into_owned();
        let mut value_text = value.text;
        // Keys that start with `_` are for tools, not QuakeC.
        if key_name.starts_with('_') {
            continue;
        }
        // `angle` is a shorthand for the yaw.
        if key_name == "angle" {
            key_name = "angles".to_owned();
            value_text = format!("0 {} 0", strings::atof(&value_text)).into_bytes();
        }

        if !put_field_string(ctx, entity, &key_name, &value_text)? {
            warn!("parseentitydata: can't set {key_name:?}");
        }
    }
}

fn register<N: 'static>(ns: &mut NamespaceBuilder<'_, N>) {
    ns.register("isfunction", |call: &mut QcCall, name: S| {
        with_vm_ctx(call, |ctx| {
            let name = String::from_utf8_lossy(string(&name));
            Ok(if ctx.schema()?.defines(&name) { 1. } else { 0. })
        })
    })
    .register(
        "callfunction",
        |call: &mut QcCall, a: Any, b: Any, c: Any, d: Any, e: Any, f: Any, g: Any, h: Any| {
            let argc = call.argc().min(8);
            if argc == 0 {
                return Err(qc_error("callfunction needs at least one argument"));
            }
            let raw = [a, b, c, d, e, f, g, h];
            let (name, args) = raw[..argc].split_last().expect("argc > 0");
            let Value::String(name) = name else {
                return Err(qc_error("callfunction: the last argument must be a function name"));
            };
            // FTEQW does nothing for undefined functions.
            let Some(name) = name.to_string_lossy() else {
                return Ok(());
            };
            let Some(function) = call.instance().function(&name) else {
                return Ok(());
            };

            // The arguments are passed through as they are. Their types aren't known, so anything
            // passed as a vector stays a vector, which a float parameter reads the first component
            // of.
            let args = args
                .iter()
                .enumerate()
                .map(|(i, arg)| match (arg, call.vector_arg(i)) {
                    (Value::Float(_), Some(v)) => Value::Vector(v),
                    (arg, _) => arg.clone(),
                })
                .collect::<ArrayVec<Value, MAX_ARGS>>();

            call.call::<Value>(function, args)?;
            Ok(())
        },
    )
    .register("numentityfields", |call: &mut QcCall| {
        with_vm_ctx(call, |ctx| Ok(ctx.schema()?.fields.len() as f32))
    })
    .register("entityfieldname", |call: &mut QcCall, index: f32| {
        with_vm_ctx(call, |ctx| {
            Ok(match field_def(ctx, index)? {
                Some((name, ..)) => qc_string(name),
                None => QcString::NULL,
            })
        })
    })
    .register("entityfieldtype", |call: &mut QcCall, index: f32| {
        with_vm_ctx(call, |ctx| {
            Ok(field_def(ctx, index)?.map_or(0., |(_, _, kind)| field_type_number(kind)))
        })
    })
    .register("entityfieldref", |call: &mut QcCall, index: f32| {
        with_vm_ctx(call, |ctx| {
            Ok(QcField(field_def(ctx, index)?.map_or(0, |(_, offset, _)| offset)))
        })
    })
    .register("findentityfield", |call: &mut QcCall, name: S| {
        with_vm_ctx(call, |ctx| {
            let name = string(&name);
            Ok(ctx
                .schema()?
                .fields
                .iter()
                .position(|field| field.name.as_bytes() == name)
                .map_or(0., |index| index as f32))
        })
    })
    .register("getentityfieldstring", |call: &mut QcCall, index: f32, e: Ent| {
        with_vm_ctx(call, |ctx| {
            let entity = e;
            let Some((name, _, kind)) = field_def(ctx, index)? else {
                return Ok(QcString::NULL);
            };
            if ctx.storage.field(ctx.world, &name).is_none() {
                return Ok(QcString::NULL);
            }
            let value = ctx.get_field(entity, &name)?;
            // Like FTEQW, zero vectors are empty.
            if kind == Type::Vector && value == QcValue::Vector(Vec3::ZERO) {
                return Ok(QcString::NULL);
            }
            Ok(qc_string(value_string(ctx, &value)?))
        })
    })
    .register("putentityfieldstring", |call: &mut QcCall, index: f32, e: Ent, s: S| {
        with_vm_ctx(call, |ctx| {
            let entity = e;
            let Some((name, ..)) = field_def(ctx, index)? else {
                return Ok(0.);
            };
            Ok(if put_field_string(ctx, entity, &name, string(&s))? { 1. } else { 0. })
        })
    })
    .register("parseentitydata", |call: &mut QcCall, e: Ent, s: S, offset: f32| {
        let argc = call.argc();
        with_vm_ctx(call, |ctx| {
            let entity = e;
            let s = string(&s);
            let offset = if argc > 2 { (offset.max(0.) as usize).min(s.len()) } else { 0 };
            Ok(match parse_entity_data(ctx, entity, &s[offset..])? {
                Some(end) => (offset + end) as f32,
                None => 0.,
            })
        })
    });
}

/// `VmScalarType`'s numbers are FTEQW's `ev_*` numbers.
const _: () = assert!(VmScalarType::Function as u8 == 6);
