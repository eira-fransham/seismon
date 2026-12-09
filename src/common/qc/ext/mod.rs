//! The engine extensions that don't depend on which side (server or client) they run on: maths,
//! strings, string buffers, tokenizing, cvars, entities, reflection and files (see
//! [`SeismonExtensionsPlugins`]).
//!
//! These are FTEQW and DarkPlaces extensions to Quake's builtins, and like in FTEQW they are added
//! for both the server's QuakeC and CSQC. FTEQW's `pr_bgcmd.c` is the reference for their
//! behavior.
//!
//! This VM has no integer opcodes (CRC 5927 `progs.dat`s are compiled for vanilla Quake), so
//! FTEQW's `int` values are floats: builtins that take or return `int` (`stoi`, `ftoi` etc.) use
//! the float's value.
//!
//! Per-VM state (string buffers, tokens, open files) is stored in components on the calling VM's
//! worldspawn, so VMs never see each other's state.

pub mod buffers;
pub mod cvars;
pub mod entities;
pub mod extension_query;
pub mod files;
pub mod math;
pub mod printf;
pub mod reflection;
pub mod strings;
pub mod tokens;

use std::marker::PhantomData;

use bevy::{app::PluginGroupBuilder, prelude::*};
use bevy_qcvm_scripting::{QcBuiltinRegistry, QcField, QcString, Value};

pub use self::{
    buffers::StringBufferExtension, cvars::CvarExtension, entities::EntitySearchExtension,
    extension_query::ExtensionQueryExtension, files::FileExtension, math::MathExtension,
    reflection::ReflectionExtension, strings::StringHandlingExtension, tokens::TokenizerExtension,
};
use crate::common::{
    qc::{
        extension::{SeismonExtension, SeismonExtensionPlugin},
        ref_entity,
    },
    script::ScriptFn,
};

/// Guarantees about how the VM works, which every VM has: temporary strings are never freed while
/// QuakeC can still use them.
///
/// This is part of the engine rather than optional, so it isn't in [`SeismonExtensionsPlugins`]:
/// it's added by whatever sets up a VM's namespace.
#[derive(Debug, Clone, Copy, Default)]
pub struct CoreExtension;

impl SeismonExtension for CoreExtension {
    fn names(&self) -> &'static [&'static str] {
        &["DP_QC_MULTIPLETEMPSTRINGS", "DP_QC_UNLIMITEDTEMPSTRINGS", "FTE_QC_PERSISTENTTEMPSTRINGS"]
    }
}

/// The engine extensions that both the server's QuakeC and CSQC have, for the VMs whose builtins
/// are in the namespace `N`.
pub struct SeismonExtensionsPlugins<N>(PhantomData<fn() -> N>);

impl<N> Default for SeismonExtensionsPlugins<N> {
    fn default() -> Self {
        Self(PhantomData)
    }
}

impl<N: 'static> PluginGroup for SeismonExtensionsPlugins<N> {
    fn build(self) -> PluginGroupBuilder {
        PluginGroupBuilder::start::<Self>()
            .add(SeismonExtensionPlugin::<_, N>::new(ExtensionQueryExtension))
            .add(SeismonExtensionPlugin::<_, N>::new(MathExtension))
            .add(SeismonExtensionPlugin::<_, N>::new(StringHandlingExtension))
            .add(SeismonExtensionPlugin::<_, N>::new(StringBufferExtension))
            .add(SeismonExtensionPlugin::<_, N>::new(TokenizerExtension))
            .add(SeismonExtensionPlugin::<_, N>::new(CvarExtension))
            .add(SeismonExtensionPlugin::<_, N>::new(EntitySearchExtension))
            .add(SeismonExtensionPlugin::<_, N>::new(ReflectionExtension))
            // TODO: The file builtins are waiting on being able to access `AssetServer` from
            // QuakeC, so their extensions aren't advertised yet.
            .add(SeismonExtensionPlugin::<_, N>::new(FileExtension).hidden())
    }
}

/// Adds the extensions that every VM with builtins in the namespace `N` has: [`CoreExtension`]
/// and [`SeismonExtensionsPlugins`].
pub fn add_shared_extensions<N: 'static>(app: &mut App) {
    app.add_plugins((
        SeismonExtensionPlugin::<_, N>::new(CoreExtension),
        SeismonExtensionsPlugins::<N>::default(),
    ));
}

/// The names of the builtins that [`SeismonExtensionsPlugins`] registers.
pub fn ext_builtin_names() -> Vec<String> {
    struct Names;

    let mut app = App::new();
    app.add_plugins(SeismonExtensionsPlugins::<Names>::default());
    let mut names = app
        .world()
        .resource::<QcBuiltinRegistry>()
        .iter_namespace::<Names>()
        .into_iter()
        .map(|(name, _)| name.into_owned())
        .collect::<Vec<_>>();
    names.sort();
    names
}

/// A string to return to QuakeC.
pub fn qc_string(bytes: impl AsRef<[u8]>) -> QcString {
    QcString::from_bytes(bytes.as_ref())
}

/// An untyped (`__variant`) argument, decoded.
#[derive(Debug, Clone, PartialEq)]
pub enum AnyArg {
    Void,
    Float(f32),
    String(QcString),
    Entity(Entity),
    Function(ScriptFn),
    Field(QcField),
}

impl AnyArg {
    /// Decodes an untyped argument of the VM with root `root`.
    pub fn decode(value: &Value, root: Entity) -> Result<Self, anyhow::Error> {
        Ok(match value {
            Value::Void => Self::Void,
            Value::Float(f) => Self::Float(*f),
            // Untyped arguments are single scalars, so this is only the first component.
            Value::Vector(v) => Self::Float(v.x),
            Value::String(s) => Self::String(s.clone()),
            Value::Entity(e) => Self::Entity(ref_entity(root, *e)),
            Value::Function(f) => Self::Function(f.clone().into()),
            Value::Field(f) => Self::Field((*f).into()),
        })
    }

    /// The argument as a number (0 for non-numbers).
    pub fn float(&self) -> f32 {
        match self {
            Self::Float(f) => *f,
            // Functions aren't numbers, but null is 0 (and other functions aren't).
            Self::Function(f) => {
                if f.is_null() {
                    0.
                } else {
                    1.
                }
            }
            Self::Field(f) => f32::from(f.0),
            _ => 0.,
        }
    }

    /// The argument as a string (empty for non-strings).
    pub fn bytes(&self) -> &[u8] {
        match self {
            Self::String(s) => s.as_bytes().unwrap_or_default(),
            _ => &[],
        }
    }
}

#[cfg(test)]
mod tests {
    use bevy_qcvm_scripting::qcvm::{BuiltinAddress, ExtensionDefs, QcDefs};
    use qcvm_defs_quake1::{BuiltinAddr, Quake1};

    use super::*;

    /// The defs of every shared extension that has any.
    fn extension_defs() -> Vec<&'static dyn QcDefs> {
        [
            &CoreExtension as &dyn SeismonExtension,
            &ExtensionQueryExtension,
            &MathExtension,
            &StringHandlingExtension,
            &StringBufferExtension,
            &TokenizerExtension,
            &CvarExtension,
            &EntitySearchExtension,
            &ReflectionExtension,
            &FileExtension,
        ]
        .into_iter()
        .filter_map(|extension| extension.defs())
        .collect()
    }

    /// Every builtin number that the shared extensions define.
    fn numbered_builtins() -> Vec<(u32, &'static str)> {
        extension_defs().into_iter().flat_map(|defs| defs.builtins()).collect()
    }

    #[test]
    fn extension_numbers_dont_shadow_quake_or_csqc() {
        for (number, name) in numbered_builtins() {
            assert_eq!(
                BuiltinAddr::from_number(number),
                None,
                "#{number} is one of Quake's builtins"
            );
            if let Some(csqc) = qcvm_defs_csqc::Csqc.builtin_name(number) {
                assert_eq!(csqc, name, "#{number} is a different CSQC builtin");
            }
        }
    }

    #[test]
    fn numbered_builtins_are_registered() {
        let names = ext_builtin_names();
        for (number, name) in numbered_builtins() {
            assert!(names.iter().any(|n| n == name), "#{number} {name} isn't registered");
        }
    }

    #[test]
    fn builtins_resolve_by_number() {
        let defs =
            ExtensionDefs { base: std::sync::Arc::new(Quake1), extensions: extension_defs() };
        assert_eq!(defs.builtin_name(12), Some("vlen"));
        assert_eq!(defs.builtin_name(94), Some("min"));
        assert_eq!(defs.builtin_name(218), Some("bitshift"));
        assert_eq!(defs.builtin_name(339), Some("print"));
        assert_eq!(defs.builtin_name(512), Some("num_for_edict"));
        assert_eq!(defs.builtin_name(5), None);
        assert_eq!(defs.crc(), Some(5927));
    }
}
