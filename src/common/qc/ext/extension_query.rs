//! Builtins about builtins and engine extensions (`checkbuiltin`, `checkextension`).

use bevy_qcvm_scripting::QcCall;
use bevy_qcvm_scripting::{NamespaceBuilder, QcBuiltinRegistry, QcFunction, Value};

use bevy::prelude::*;
use bevy_qcvm_scripting::qcvm::{BuiltinListDefs, QcDefs};

use crate::common::qc::{
    extension::{QcExtensions, SeismonExtension},
    stub::{Any, S, string},
    with_vm_ctx,
};

/// The builtins that QuakeC uses to find out which builtins and engine extensions there are
/// (`checkbuiltin` and `checkextension`).
#[derive(Debug, Clone, Copy, Default)]
pub struct ExtensionQueryExtension;

/// The numbers of [`ExtensionQueryExtension`]'s builtins.
static EXTENSION_QUERY_BUILTINS: BuiltinListDefs = BuiltinListDefs(&[(99, "checkextension")]);

impl SeismonExtension for ExtensionQueryExtension {
    fn defs(&self) -> Option<&'static dyn QcDefs> {
        Some(&EXTENSION_QUERY_BUILTINS)
    }

    fn builtins<N: 'static>(&self, ns: &mut NamespaceBuilder<'_, N>) {
        register(ns);
    }
}

fn register<N: 'static>(ns: &mut NamespaceBuilder<'_, N>) {
    ns.register("checkbuiltin", |call: &mut QcCall, function: Any| {
        let Value::Function(function) = function else {
            return Ok(0.);
        };
        let function = QcFunction::from(function);
        let instance = call.instance();
        let Some(def) = function.def(instance.vm()) else {
            return Ok(0.);
        };
        if def.offset >= 0 {
            // Defined in QuakeC.
            return Ok(0.);
        }
        // Builtins are the functions registered in this namespace, by their canonical name if
        // the defs know the builtin's number.
        let name = instance.defs().builtin_name(def.offset.unsigned_abs());
        let progs_name = def.name.to_string_lossy().unwrap_or_default();
        let name = name.unwrap_or(&progs_name);
        let registered = call.world().resource::<QcBuiltinRegistry>().get::<N>(name).is_some();
        Ok::<_, anyhow::Error>(if registered { 1. } else { 0. })
    })
    .register("checkextension", |call: &mut QcCall, name: S| {
        with_vm_ctx(call, |ctx| {
            let name = String::from_utf8_lossy(string(&name));
            let supported =
                ctx.world.get::<QcExtensions>(ctx.root).is_some_and(|e| e.supports(&name));
            Ok(if supported { 1. } else { 0. })
        })
    });
}
