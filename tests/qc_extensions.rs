//! Engine extensions (`SeismonExtensionPlugin`) applied to the server's and the client's VMs and
//! console registries.

use std::sync::Arc;

use bevy::prelude::*;
use bevy_mod_commands::{RegisterCmdExt as _, Registry};
use bevy_qcvm_scripting::{
    NamespaceBuilder, QcVmConfig,
    qcvm::{BuiltinListDefs, QcDefs},
};
use seismon::{
    client::{ClientRoot, ClientSide},
    common::qc::{
        CsqcBuiltins, SsqcBuiltins,
        extension::{QcExtensions, SeismonExtension, SeismonExtensionPlugin},
    },
    server::Server,
};

/// How many times an extension's `registry` has run on an entity.
#[derive(Component, Default)]
struct RegistryCalls(u32);

static TEST_BUILTINS: BuiltinListDefs = BuiltinListDefs(&[(1001, "test_builtin")]);

#[derive(Default)]
struct TestExtension;

impl SeismonExtension for TestExtension {
    fn names(&self) -> &'static [&'static str] {
        &["TEST_EXTENSION"]
    }

    fn defs(&self) -> Option<&'static dyn QcDefs> {
        Some(&TEST_BUILTINS)
    }

    fn builtins<N: 'static>(&self, ns: &mut NamespaceBuilder<'_, N>) {
        ns.register("test_builtin", || 1.);
    }

    fn registry(&self, entity: &mut EntityWorldMut) {
        entity.cvar("test_cvar", "1", "A test cvar");
        entity.entry::<RegistryCalls>().or_default().get_mut().0 += 1;
    }
}

static CONFLICTING_BUILTINS: BuiltinListDefs = BuiltinListDefs(&[(1001, "other_builtin")]);

#[derive(Default)]
struct ConflictingExtension;

impl SeismonExtension for ConflictingExtension {
    fn defs(&self) -> Option<&'static dyn QcDefs> {
        Some(&CONFLICTING_BUILTINS)
    }
}

/// An app with a server and a client, which both have a console.
fn app() -> (App, Entity, Entity) {
    let mut app = App::new();
    let server = app.world_mut().spawn(Server).id();
    let client = app.world_mut().spawn(ClientRoot).id();
    (app, server, client)
}

fn add_registries(app: &mut App, owners: [Entity; 2]) {
    for owner in owners {
        app.world_mut().entity_mut(owner).cvar("existing_cvar", "0", "");
    }
}

/// Spawns the worldspawn of a VM owned by `owner`, with builtins in the namespace `N`.
fn spawn_vm<N: 'static>(app: &mut App, owner: Entity) -> Entity {
    let config = QcVmConfig::new::<N>(Arc::new(qcvm_defs_quake1::Quake1));
    app.world_mut().spawn((config, ChildOf(owner))).id()
}

fn supports(app: &App, root: Entity, name: &str) -> bool {
    app.world().get::<QcExtensions>(root).is_some_and(|e| e.supports(name))
}

fn builtin_name(app: &App, root: Entity, number: u32) -> Option<&'static str> {
    app.world().get::<QcVmConfig>(root).unwrap().defs.builtin_name(number)
}

fn has_cvar(app: &App, owner: Entity) -> bool {
    app.world().get::<Registry>(owner).unwrap().contains("test_cvar")
}

#[test]
fn extensions_apply_to_vms_in_their_namespace() {
    let (mut app, server, client) = app();
    app.add_plugins(SeismonExtensionPlugin::<_, CsqcBuiltins>::new(TestExtension));

    let ssqc = spawn_vm::<SsqcBuiltins>(&mut app, server);
    let csqc = spawn_vm::<CsqcBuiltins>(&mut app, client);

    assert!(supports(&app, csqc, "test_extension"));
    assert_eq!(builtin_name(&app, csqc, 1001), Some("test_builtin"));
    // Quake's builtins still resolve.
    assert_eq!(builtin_name(&app, csqc, 12), Some("vlen"));

    assert!(!supports(&app, ssqc, "TEST_EXTENSION"));
    assert_eq!(builtin_name(&app, ssqc, 1001), None);

    let registry = app.world().resource::<bevy_qcvm_scripting::QcBuiltinRegistry>();
    assert!(registry.get::<CsqcBuiltins>("test_builtin").is_some());
    assert!(registry.get::<SsqcBuiltins>("test_builtin").is_none());
}

#[test]
fn extensions_for_both_namespaces_register_their_cvars_once() {
    let (mut app, server, client) = app();
    app.add_plugins((
        SeismonExtensionPlugin::<_, SsqcBuiltins>::new(TestExtension),
        SeismonExtensionPlugin::<_, CsqcBuiltins>::new(TestExtension),
    ));
    add_registries(&mut app, [server, client]);

    for owner in [server, client] {
        assert!(has_cvar(&app, owner));
        assert_eq!(app.world().get::<RegistryCalls>(owner).unwrap().0, 1);
    }
}

#[test]
fn filters_apply_to_vms_and_registries() {
    let (mut app, server, client) = app();
    app.add_plugins(
        SeismonExtensionPlugin::<_, SsqcBuiltins>::new(TestExtension).filter::<ClientSide>(),
    );
    add_registries(&mut app, [server, client]);

    assert!(has_cvar(&app, client));
    assert!(!has_cvar(&app, server));

    // The namespace matches, but the owner doesn't.
    let ssqc = spawn_vm::<SsqcBuiltins>(&mut app, server);
    assert!(!supports(&app, ssqc, "TEST_EXTENSION"));
    let ssqc_on_client = spawn_vm::<SsqcBuiltins>(&mut app, client);
    assert!(supports(&app, ssqc_on_client, "TEST_EXTENSION"));
}

#[test]
fn extensions_apply_to_registries_that_already_exist() {
    let (mut app, server, client) = app();
    add_registries(&mut app, [server, client]);
    app.add_plugins(SeismonExtensionPlugin::<_, SsqcBuiltins>::new(TestExtension));

    assert!(has_cvar(&app, server));
    assert!(has_cvar(&app, client));
}

#[test]
fn hidden_extensions_apply_but_arent_reported() {
    let (mut app, server, _) = app();
    app.add_plugins(SeismonExtensionPlugin::<_, SsqcBuiltins>::new(TestExtension).hidden());

    let ssqc = spawn_vm::<SsqcBuiltins>(&mut app, server);
    assert!(!supports(&app, ssqc, "TEST_EXTENSION"));
    assert_eq!(builtin_name(&app, ssqc, 1001), Some("test_builtin"));
}

#[test]
#[should_panic = "numbers builtin #1001"]
fn conflicting_builtin_numbers_panic() {
    let (mut app, ..) = app();
    app.add_plugins((
        SeismonExtensionPlugin::<_, SsqcBuiltins>::new(TestExtension),
        SeismonExtensionPlugin::<_, SsqcBuiltins>::new(ConflictingExtension),
    ));
}

#[test]
fn conflicting_builtin_numbers_in_other_namespaces_are_allowed() {
    let (mut app, ..) = app();
    app.add_plugins((
        SeismonExtensionPlugin::<_, SsqcBuiltins>::new(TestExtension),
        SeismonExtensionPlugin::<_, CsqcBuiltins>::new(ConflictingExtension),
    ));
}
