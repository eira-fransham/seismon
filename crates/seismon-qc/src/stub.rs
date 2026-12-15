//! Argument types and helpers for builtins, and stubs for builtins that aren't implemented yet.
//!
//! Builtins receive arguments as converted by `bevy_qcvm_scripting`: floats are `f32`, vectors
//! are [`Vec3Arg`], entities are [`Ent`]s, strings are [`S`], field references are [`Fld`] and
//! functions are [`Func`]. Types that QuakeC can't represent natively (FTEQW's `int`, `__uint`,
//! `__variant` etc.) are [`Any`] for now. Builtins that need the world take a `&mut QcCall`
//! first.
//!
//! Builtins that are passed a removed entity don't run and return zero, unless they take it as a
//! [`MaybeRemoved`]. That's for builtins that only use the entity as an edict number to continue
//! from, like `find` and `nextent`.

use bevy::ecs::entity::Entity;
pub use bevy_qcvm_scripting::MaybeRemoved;
use bevy_qcvm_scripting::{QcField, QcFunction, QcRest, QcString, Value};
use seismon_qstr::QString;

/// A string argument.
pub type S = QcString;
/// An entity argument.
pub type Ent = Entity;
/// A vector argument.
pub type Vec3Arg = [f32; 3];
/// A field reference argument (`.float` etc.).
pub type Fld = QcField;
/// A function argument. The null function is `None`.
pub type Func = Option<QcFunction>;
/// An argument of a type that QuakeC can't represent natively (e.g. FTEQW's `int` or
/// `__variant`), which is passed as an untyped scalar.
pub type Any = Value;

/// The bytes of a string argument (empty for the null string).
pub fn string(s: &S) -> &[u8] {
    s.as_bytes().unwrap_or_default()
}

/// Concatenates a string argument and the rest of the arguments after it, read as strings.
///
/// Equivalent to `PF_VarString`.
pub fn rest_bytes(first: &S, rest: &QcRest<'_>) -> Vec<u8> {
    let mut out = string(first).to_vec();
    out.extend(rest.concat_bytes());
    out
}

/// [`rest_bytes`] as a [`QString`].
pub fn rest_string(first: &S, rest: &QcRest<'_>) -> QString {
    rest_bytes(first, rest).into()
}

/// A builtin that isn't implemented yet. In debug builds this panics, so that progs that need it
/// are noticed.
macro_rules! todo_builtin {
    ($name:literal) => {{
        const ERROR_MSG: &str = concat!("TODO: ", $name);

        if cfg!(debug_assertions) {
            panic!("{ERROR_MSG}")
        } else {
            bevy::log::error!("{ERROR_MSG}");
        }

        Ok::<(), anyhow::Error>(())
    }};
}
pub(crate) use todo_builtin;

/// The error for calling a builtin that has only been stubbed out. Unlike `todo_builtin!`, this
/// never panics: the VM that called it is expected to handle the error.
#[macro_export]
macro_rules! unimplemented_builtin {
    ($name:literal, $number:literal) => {
        Err(anyhow::format_err!(concat!("unimplemented builtin `", $name, "` (#", $number, ")")))
    };
    ($name:literal) => {
        Err(anyhow::format_err!(concat!("unimplemented unnumbered builtin `", $name, "`")))
    };
}
pub use crate::unimplemented_builtin;
