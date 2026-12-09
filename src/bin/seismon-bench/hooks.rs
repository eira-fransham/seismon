//! Changes to the listen server's state for the client benchmark, run inside the server's app (the
//! client's, or the server thread's), as the client has no access to the server thread's world.

use bevy::prelude::*;
use bevy_mod_commands::{Cmd, RunCmd};
use seismon::{
    common::qc::QcValue,
    server::{Server, parity},
};

/// The player's edict.
const PLAYER: u16 = 1;
/// The `FL_NOTARGET` bit of `flags`.
const FL_NOTARGET: u32 = 128;
/// How many updates after the player spawns to pause the server, with `--pause-server`, so that
/// the client has received where everything is first.
const PAUSE_DELAY: u32 = 30;

/// What to do to the server.
#[derive(Resource, Clone, Default)]
pub struct ServerHooks {
    /// Console commands to run on the server before anything else (e.g. cvars).
    pub cmds: Vec<String>,
    /// Where to teleport the player when they spawn, and optionally which way to face.
    pub pos: Option<(Vec3, Option<f32>)>,
    /// Make the player unkillable and invisible to monsters.
    pub god: bool,
    /// Pause the server shortly after the player spawns.
    pub pause: bool,
}

impl ServerHooks {
    pub fn install(&self, app: &mut App) {
        app.insert_resource(self.clone())
            .add_systems(Startup, run_server_cmds)
            .add_systems(Update, apply_player_hooks);
    }
}

fn run_server_cmds(
    hooks: Res<ServerHooks>,
    servers: Query<Entity, With<Server>>,
    mut commands: Commands,
) {
    for server in &servers {
        for cmd in &hooks.cmds {
            match Cmd::parse(cmd) {
                Ok(cmd) => commands.trigger(RunCmd::new(server, cmd)),
                Err(e) => error!("Couldn't parse {cmd:?}: {e}"),
            }
        }
    }
}

/// Whether the player has spawned in the current level.
fn player_spawned(world: &World) -> bool {
    parity::map_path(world).is_some()
        && matches!(
            parity::edict_field(world, PLAYER, "classname"),
            Ok(QcValue::String(s)) if s.as_bytes() == Some(&b"player"[..])
        )
}

#[derive(Default)]
struct HookState {
    /// The map that the player was last teleported in.
    teleported_in: Option<String>,
    /// Updates since the player was first seen, for `--pause-server`.
    updates_since_spawn: u32,
    paused: bool,
}

fn apply_player_hooks(world: &mut World, mut state: Local<HookState>) {
    if !player_spawned(world) {
        return;
    }
    let hooks = world.resource::<ServerHooks>().clone();
    let map = parity::map_path(world).map(str::to_owned);

    if hooks.god {
        let takedamage = parity::edict_field(world, PLAYER, "takedamage");
        if !matches!(takedamage, Ok(QcValue::Float(0.))) {
            let flags = match parity::edict_field(world, PLAYER, "flags") {
                Ok(QcValue::Float(flags)) => flags as u32,
                _ => 0,
            };
            let results = [
                parity::set_edict_field(
                    world,
                    PLAYER,
                    "flags",
                    QcValue::Float((flags | FL_NOTARGET) as f32),
                ),
                parity::set_edict_field(world, PLAYER, "takedamage", QcValue::Float(0.)),
            ];
            for result in results {
                if let Err(e) = result {
                    error!("Couldn't make the player invulnerable: {e}");
                }
            }
        }
    }

    if let Some((pos, yaw)) = hooks.pos
        && state.teleported_in != map
    {
        state.teleported_in = map.clone();
        if let Err(e) = parity::move_edict(world, PLAYER, pos) {
            error!("Couldn't teleport the player: {e}");
        }
        if let Some(yaw) = yaw {
            // `fixangle` makes the server send the new angles to the client.
            let results = [
                parity::set_edict_field(
                    world,
                    PLAYER,
                    "angles",
                    QcValue::Vector(Vec3::new(0., yaw, 0.)),
                ),
                parity::set_edict_field(world, PLAYER, "fixangle", QcValue::Float(1.)),
            ];
            for result in results {
                if let Err(e) = result {
                    error!("Couldn't turn the player: {e}");
                }
            }
        }
        info!("Teleported the player to {pos}");
    }

    if hooks.pause && !state.paused {
        state.updates_since_spawn += 1;
        if state.updates_since_spawn >= PAUSE_DELAY {
            state.paused = true;
            let servers =
                world.query_filtered::<Entity, With<Server>>().iter(world).collect::<Vec<_>>();
            for server in servers {
                world.trigger(RunCmd::new(server, Cmd::parse("sv_paused 1").unwrap()));
            }
            info!("Paused the server");
        }
    }
}
