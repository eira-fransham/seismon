//! Engine extensions to QuakeC, as Bevy plugins.
//!
//! An engine extension (e.g. DarkPlaces' `DP_QC_SPRINTF`) is a set of builtins, builtin numbers,
//! cvars and commands, and the names that `checkextension` reports for it. Each one is a
//! [`SeismonExtension`], which is added to an [`App`] with a [`SeismonExtensionPlugin`] for the
//! builtin namespace of the VMs that it should apply to (e.g.
//! [`SsqcBuiltins`](super::SsqcBuiltins)). An extension that applies to more than one kind of VM is
//! added once for each namespace.
//!
//! Once its plugin is added, an extension applies to every VM (and every console [`Registry`]) that
//! is created afterwards, optionally narrowed down with a [filter](SeismonExtensionPlugin::filter):
//!
//! - Its builtins are registered in the plugin's namespace when the plugin is built.
//! - Its [defs](SeismonExtension::defs) (e.g. builtin numbers) are added to the defs of each VM
//!   whose [`QcVmConfig::builtin_namespace`] is the plugin's namespace, before the VM is loaded.
//! - Its names are added to the VM's [`QcExtensions`], unless the plugin is
//!   [hidden](SeismonExtensionPlugin::hidden).
//! - Its [cvars and commands](SeismonExtension::registry) are registered once in each console
//!   [`Registry`], however many namespaces it was added for.

use std::{any::TypeId, marker::PhantomData, sync::Arc};

use bevy::{ecs::query::QueryFilter, platform::collections::HashSet, prelude::*};
use bevy_mod_commands::Registry;
use bevy_qcvm_scripting::NamespaceBuilder;
use bevy_qcvm_scripting::{
    QcVmConfig,
    qcvm::{ExtensionDefs, QcDefs},
};

/// An engine extension to QuakeC, which is added to an [`App`] with a [`SeismonExtensionPlugin`].
///
/// This mirrors Bevy's [`Plugin`]: [`SeismonExtensionPlugin`] does what every extension needs (see
/// the [module docs](self)), and calls these methods for what is specific to this extension.
pub trait SeismonExtension: Send + Sync + 'static {
    /// The names that `checkextension` reports for this extension, as other engines name them
    /// (e.g. `DP_QC_SPRINTF`). An extension can provide more than one.
    fn names(&self) -> &'static [&'static str] {
        &[]
    }

    /// Globals, fields and builtin numbers that this extension defines, which are added to the
    /// defs of each VM that it applies to.
    ///
    /// Builtins that are numbered here are dispatched by number under their canonical name, so
    /// `progs.dat`s can declare them under any name (or with no name at all).
    fn defs(&self) -> Option<&'static dyn QcDefs> {
        None
    }

    /// Registers this extension's builtins in `ns`, the namespace that the extension was added
    /// for.
    fn builtins<N: 'static>(&self, _ns: &mut NamespaceBuilder<'_, N>)
    where
        Self: Sized,
    {
    }

    /// Registers this extension's cvars and commands on `entity`, a console [`Registry`].
    fn registry(&self, _entity: &mut EntityWorldMut) {}

    /// Sets up the VM with the worldspawn `root` for this extension, before the VM is loaded (e.g.
    /// to add per-VM state).
    fn vm(&self, _root: &mut EntityWorldMut) {}

    /// Sets up the app for this extension, like [`Plugin::build`].
    fn build(&self, _app: &mut App) {}
}

/// Which owners an extension applies to: VMs are owned by the entity that their worldspawn is a
/// child of (e.g. the server or the client), and console [`Registry`]s by the entity that they're
/// on. See [`SeismonExtensionPlugin::filter`].
#[derive(Clone, Copy)]
pub struct ExtensionFilter(fn(&World, Entity) -> bool);

impl ExtensionFilter {
    /// A filter for owners that match the query filter `F`.
    pub fn new<F: QueryFilter + 'static>() -> Self {
        fn matches<F: QueryFilter>(world: &World, entity: Entity) -> bool {
            world
                .try_query_filtered::<(), F>()
                .is_some_and(|mut query| query.get(world, entity).is_ok())
        }

        Self(matches::<F>)
    }

    /// Whether `owner` matches the filter.
    pub fn matches(&self, world: &World, owner: Entity) -> bool {
        (self.0)(world, owner)
    }
}

/// Adds the engine extension `E` for the VMs whose builtins are in the namespace `N`.
pub struct SeismonExtensionPlugin<E: SeismonExtension, N: 'static> {
    /// The extension.
    pub extension: Arc<E>,
    /// Which owners the extension applies to, or `None` for every owner.
    pub filter: Option<ExtensionFilter>,
    /// If `true`, prevent the [`names`](SeismonExtension::names) from being reported by `checkextension`.
    pub hidden: bool,
    _namespace: PhantomData<fn() -> N>,
}

impl<E: SeismonExtension, N: 'static> SeismonExtensionPlugin<E, N> {
    /// Adds `extension` for every owner.
    pub fn new(extension: E) -> Self {
        Self {
            extension: Arc::new(extension),
            filter: None,
            hidden: false,
            _namespace: PhantomData,
        }
    }

    /// Only applies the extension to owners (see [`ExtensionFilter`]) that match `F`, e.g.
    /// [`ClientSide`](crate::client::ClientSide).
    pub fn filter<F: QueryFilter + 'static>(mut self) -> Self {
        self.filter = Some(ExtensionFilter::new::<F>());
        self
    }

    /// Doesn't report the extension's names from `checkextension`, but still applies it.
    pub fn hidden(mut self) -> Self {
        self.hidden = true;
        self
    }
}

impl<E: SeismonExtension, N: 'static> Plugin for SeismonExtensionPlugin<E, N> {
    fn build(&self, app: &mut App) {
        self.extension.build(app);
        self.extension.builtins(&mut NamespaceBuilder::<N>::new_unregistered(app.world_mut()));

        let entry = ExtensionEntry {
            extension_type: TypeId::of::<E>(),
            extension_name: std::any::type_name::<E>(),
            namespace: TypeId::of::<N>(),
            extension: self.extension.clone(),
            filter: self.filter,
            hidden: self.hidden,
        };

        if !app.world().contains_resource::<SeismonExtensions>() {
            app.init_resource::<SeismonExtensions>()
                .add_observer(on_vm_config_added)
                .add_observer(on_registry_added);
        }
        app.world_mut().resource_mut::<SeismonExtensions>().add(entry);

        // Registries that already exist (e.g. the client's, which is spawned when the client
        // plugin is built) get the extension too.
        let world = app.world_mut();
        let registries =
            world.query_filtered::<Entity, With<Registry>>().iter(world).collect::<Vec<_>>();
        for registry in registries {
            apply_registry_extensions(world, registry);
        }
    }
}

/// An extension that has been added to the app, for one namespace.
#[derive(Clone)]
struct ExtensionEntry {
    extension_type: TypeId,
    extension_name: &'static str,
    namespace: TypeId,
    extension: Arc<dyn SeismonExtension>,
    filter: Option<ExtensionFilter>,
    hidden: bool,
}

impl ExtensionEntry {
    fn applies_to(&self, world: &World, owner: Entity) -> bool {
        self.filter.is_none_or(|filter| filter.matches(world, owner))
    }
}

/// Every extension that has been added to the app, in the order that they were added.
#[derive(Resource, Default)]
pub struct SeismonExtensions {
    entries: Vec<ExtensionEntry>,
}

impl SeismonExtensions {
    fn add(&mut self, entry: ExtensionEntry) {
        if let Some(defs) = entry.extension.defs() {
            for other in self.entries.iter().filter(|other| other.namespace == entry.namespace) {
                let Some(other_defs) = other.extension.defs() else {
                    continue;
                };
                for (number, name) in defs.builtins() {
                    if let Some(other_name) = other_defs.builtin_name(number)
                        && other_name != name
                    {
                        panic!(
                            "{} numbers builtin #{number} {name:?}, but {} numbers it {other_name:?}",
                            entry.extension_name, other.extension_name,
                        );
                    }
                }
            }
        }

        self.entries.push(entry);
    }

    /// The names of the extensions for the namespace `namespace` that `checkextension` reports,
    /// for any owner.
    pub fn advertised_names(&self, namespace: TypeId) -> Vec<&'static str> {
        self.entries
            .iter()
            .filter(|entry| entry.namespace == namespace && !entry.hidden)
            .flat_map(|entry| entry.extension.names().iter().copied())
            .collect()
    }
}

/// The names of the extensions that a VM supports, on its worldspawn, for `checkextension`.
#[derive(Component, Debug, Clone, Default)]
pub struct QcExtensions(pub Vec<&'static str>);

impl QcExtensions {
    /// Whether the VM supports the extension `name` (case-insensitively, like other engines).
    pub fn supports(&self, name: &str) -> bool {
        self.0.iter().any(|extension| extension.eq_ignore_ascii_case(name))
    }
}

/// The extensions whose cvars and commands have been registered in a console [`Registry`].
#[derive(Component, Debug, Default)]
pub struct RegistryExtensions(HashSet<TypeId>);

fn on_vm_config_added(event: On<Add<QcVmConfig>>, mut commands: Commands) {
    let root = event.entity;
    commands.queue(move |world: &mut World| apply_vm_extensions(world, root));
}

fn on_registry_added(event: On<Add<Registry>>, mut commands: Commands) {
    let entity = event.entity;
    commands.queue(move |world: &mut World| apply_registry_extensions(world, entity));
}

/// Applies the extensions for the namespace of the VM with the worldspawn `root`.
fn apply_vm_extensions(world: &mut World, root: Entity) {
    let Some(namespace) = world.get::<QcVmConfig>(root).map(|config| config.builtin_namespace)
    else {
        return;
    };
    let owner = world.get::<ChildOf>(root).map_or(root, ChildOf::parent);
    let entries = world
        .resource::<SeismonExtensions>()
        .entries
        .iter()
        .filter(|entry| entry.namespace == namespace && entry.applies_to(world, owner))
        .cloned()
        .collect::<Vec<_>>();

    let mut names = Vec::new();
    let mut extension_defs = Vec::new();
    for entry in &entries {
        if !entry.hidden {
            names.extend_from_slice(entry.extension.names());
        }
        extension_defs.extend(entry.extension.defs());
    }

    let mut config = world.get_mut::<QcVmConfig>(root).expect("checked above");
    for defs in &extension_defs {
        for (number, name) in defs.builtins() {
            if let Some(base_name) = config.defs.builtin_name(number)
                && base_name != name
            {
                error!(
                    "Builtin #{number} is {base_name:?} for this VM, so it can't be {name:?} as an \
                     extension numbers it"
                );
            }
        }
    }
    let base = config.defs.clone();
    config.defs = Arc::new(ExtensionDefs { base, extensions: extension_defs });

    let mut root = world.entity_mut(root);
    root.insert(QcExtensions(names));
    for entry in &entries {
        entry.extension.vm(&mut root);
    }
}

/// Registers the cvars and commands of the extensions that apply to the console [`Registry`] on
/// `entity`, if they haven't been registered there yet.
fn apply_registry_extensions(world: &mut World, entity: Entity) {
    let Some(extensions) = world.get_resource::<SeismonExtensions>() else {
        return;
    };
    let applied = world.get::<RegistryExtensions>(entity);
    let entries = extensions
        .entries
        .iter()
        .filter(|entry| {
            !applied.is_some_and(|applied| applied.0.contains(&entry.extension_type))
                && entry.applies_to(world, entity)
        })
        .cloned()
        .collect::<Vec<_>>();
    if entries.is_empty() {
        return;
    }

    let mut entity = world.entity_mut(entity);
    for entry in entries {
        let mut applied = entity.entry::<RegistryExtensions>().or_default();
        // The same extension can be added for more than one namespace.
        if applied.get_mut().0.insert(entry.extension_type) {
            entry.extension.registry(&mut entity);
        }
    }
}
