//! Running a server without a window, renderer or client, driven by structured client messages.
//!
//! Used by the integration tests and by `seismon-bench`. Every [`App::update`] advances time by a
//! fixed [`HeadlessConfig::tick`], and the server is configured to run exactly one tick (and send
//! one snapshot) per update, so runs are deterministic (given `sv_seed`).

use std::{path::PathBuf, time::Duration};

use bevy::{prelude::*, time::TimeUpdateStrategy};
use bevy_mod_commands::{Cmd, RunCmd};
use bevy_mod_pakfile::PakfilePlugin;
use seismon_bsp::{BspLoaderPlugins, config::BspLoaderConfig};
use seismon_utils::QAngles;

use crate::{
    common::net::{
        ButtonFlags, ClientCmd, ClientMessage, ClientPayload, MessageKind, ServerMessage,
    },
    server::{
        SeismonServerPlugin,
        app::{ServerApp, build_server_app, insert_server_app},
        parity, spawn_server,
    },
};

/// The default tick length and snapshot interval.
pub const DEFAULT_TICK: Duration = Duration::from_millis(50);

/// Where the server runs.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Default, clap::ValueEnum)]
pub enum ServerMode {
    /// In the app's world.
    #[default]
    SameWorld,
    /// In a sub-app of its own. The app's world owns the maps.
    SubApp,
}

/// Adds plugins to an [`App`] while it's being built.
pub type AddPlugins = Box<dyn FnOnce(&mut App)>;

/// How to build a [`HeadlessServer`].
pub struct HeadlessConfig {
    pub mode: ServerMode,
    /// The game directories, lowest priority first. The last is written to (e.g. by `save`).
    pub game_dirs: Vec<PathBuf>,
    /// How much time each update advances by.
    pub tick: Duration,
    /// Plugins to add before the server's, e.g. `LogPlugin`.
    pub extra_plugins: Option<AddPlugins>,
    /// Called after the engine's own plugins are added, just before the server's, and before the
    /// app is finished (e.g. to register extra builtins).
    pub setup: Option<AddPlugins>,
}

impl HeadlessConfig {
    pub fn new(game_dirs: impl IntoIterator<Item = PathBuf>) -> Self {
        Self {
            mode: ServerMode::default(),
            game_dirs: game_dirs.into_iter().collect(),
            tick: DEFAULT_TICK,
            extra_plugins: None,
            setup: None,
        }
    }
}

/// An app running a server, with the entity of the server that it runs.
pub struct HeadlessServer {
    pub app: App,
    /// The server entity, in [`HeadlessServer::server_world`].
    pub server: Entity,
    pub mode: ServerMode,
    pub tick: Duration,
}

impl HeadlessServer {
    pub fn new(config: HeadlessConfig) -> Self {
        let HeadlessConfig { mode, game_dirs, tick, extra_plugins, setup } = config;
        let mut app = App::new();

        app.add_plugins(PakfilePlugin::from_paths(game_dirs.iter().cloned()))
            .add_plugins(MinimalPlugins);

        if let Some(extra_plugins) = extra_plugins {
            extra_plugins(&mut app);
        }

        app.add_plugins((
            AssetPlugin::default(),
            bevy::transform::TransformPlugin,
            bevy::image::ImagePlugin::default(),
            bevy::mesh::MeshPlugin,
            bevy::world_serialization::WorldSerializationPlugin,
        ))
        // The BSP loader creates materials, but nothing renders them.
        .init_asset::<StandardMaterial>()
        .init_asset::<seismon_bsp::bsp::lighting::AnimatedLighting>()
        .add_plugins(BspLoaderPlugins(BspLoaderConfig { no_bsp_lighting: true, ..default() }))
        // Every `update` advances exactly one server tick.
        .insert_resource(TimeUpdateStrategy::ManualDuration(tick));

        if let Some(setup) = setup {
            setup(&mut app);
        }

        let server = match mode {
            ServerMode::SameWorld => {
                app.add_plugins(SeismonServerPlugin);
                app.finish();
                app.cleanup();
                spawn_server(app.world_mut()).id()
            }
            ServerMode::SubApp => {
                let mut server_app = build_server_app(&mut app, |server| {
                    server.add_plugins(PakfilePlugin::from_paths(game_dirs));
                });
                server_app.sub_app.insert_resource(TimeUpdateStrategy::ManualDuration(tick));
                app.finish();
                app.cleanup();
                insert_server_app(&mut app, server_app)
            }
        };

        let mut this = Self { app, server, mode, tick };
        // One tick and one snapshot per update, unlike the defaults.
        let secs = tick.as_secs_f32();
        this.run_cmd(&format!("sv_mintic {secs}"));
        this.run_cmd(&format!("sys_ticrate {secs}"));
        this
    }

    /// Queues `cmd` on the server's own console.
    pub fn run_cmd(&mut self, cmd: &str) {
        let cmd = Cmd::parse(cmd).unwrap_or_else(|e| panic!("Couldn't parse {cmd:?}: {e}"));
        let server = self.server;
        self.server_world_mut().trigger(RunCmd::new(server, cmd));
    }

    /// The world that the server runs in.
    pub fn server_world(&self) -> &World {
        match self.mode {
            ServerMode::SameWorld => self.app.world(),
            ServerMode::SubApp => self.app.sub_app(ServerApp).world(),
        }
    }

    pub fn server_world_mut(&mut self) -> &mut World {
        match self.mode {
            ServerMode::SameWorld => self.app.world_mut(),
            ServerMode::SubApp => self.app.sub_app_mut(ServerApp).world_mut(),
        }
    }

    /// Sends `cmd` to the server as client 0, directly into the server's world.
    pub fn send(&mut self, cmd: ClientCmd) {
        self.server_world_mut().write_message(ClientMessage {
            client_id: 0,
            kind: MessageKind::Reliable,
            payload: ClientPayload::Structured([cmd].into()),
        });
    }

    /// Sends a string command (e.g. `spawn`) to the server as client 0.
    pub fn string_cmd(&mut self, cmd: &str) {
        self.send(ClientCmd::StringCmd { cmd: cmd.to_owned().into() });
    }

    /// Starts `map` and signs on as client 0, returning the messages the server sent while doing
    /// so. Fails if the level doesn't load within `timeout`.
    ///
    /// This is a time rather than a number of updates, as loading (e.g. compiling QuakeC) happens
    /// on other threads while updates spin.
    pub fn load_map_and_sign_on(
        &mut self,
        map: &str,
        timeout: std::time::Duration,
    ) -> Result<Vec<ServerMessage>, String> {
        self.run_cmd(&format!("map {map}"));

        let mut cursor = self.server_world().resource::<Messages<ServerMessage>>().get_cursor();
        let mut messages = Vec::new();

        // Wait for the level to load and the server to spawn (it sends the sign-on data).
        let start = std::time::Instant::now();
        loop {
            if start.elapsed() >= timeout {
                return Err(format!("{map} didn't load in {timeout:?}"));
            }
            self.update();
            let world_messages = self.server_world().resource::<Messages<ServerMessage>>();
            messages.extend(cursor.read(world_messages).cloned());
            if !messages.is_empty() {
                break;
            }
        }

        for cmd in ["prespawn", "spawn", "begin"] {
            self.string_cmd(cmd);
            self.update();
            let world_messages = self.server_world().resource::<Messages<ServerMessage>>();
            messages.extend(cursor.read(world_messages).cloned());
        }

        Ok(messages)
    }

    /// Makes the player (edict 1) unkillable and invisible to monsters, by setting the standard
    /// `takedamage` and `flags` (`FL_NOTARGET`) fields, so long runs don't end in a `restart`.
    pub fn make_player_invulnerable(&mut self) -> Result<(), String> {
        use crate::common::qc::QcValue;

        const PLAYER: u16 = 1;
        const FL_NOTARGET: f32 = 128.;

        let world = self.server_world_mut();
        let flags = match parity::edict_field(world, PLAYER, "flags") {
            Ok(QcValue::Float(flags)) => flags,
            other => return Err(format!("Player has no float `flags`: {other:?}")),
        };
        let flags = (flags as u32 | FL_NOTARGET as u32) as f32;
        parity::set_edict_field(world, PLAYER, "flags", QcValue::Float(flags))
            .map_err(|e| e.to_string())?;
        parity::set_edict_field(world, PLAYER, "takedamage", QcValue::Float(0.))
            .map_err(|e| e.to_string())
    }

    /// Teleports the player (edict 1) to `origin`.
    pub fn teleport_player(&mut self, origin: Vec3) -> Result<(), String> {
        parity::move_edict(self.server_world_mut(), 1, origin).map_err(|e| e.to_string())
    }
}

impl std::ops::Deref for HeadlessServer {
    type Target = App;

    fn deref(&self) -> &App {
        &self.app
    }
}

impl std::ops::DerefMut for HeadlessServer {
    fn deref_mut(&mut self) -> &mut App {
        &mut self.app
    }
}

/// Scripted input for tick `tick`, with ticks of length `tick_len`.
///
/// This walks, strafes, jumps, shoots, uses and turns, but in a cycle that roughly returns to the
/// same spot, so the player doesn't wander off into slime or a skill-select teleporter: those
/// restart or change the level (with `localcmd`).
pub fn scripted_move(tick: usize, tick_len: Duration) -> ClientCmd {
    const CYCLE: usize = 80;

    let cycle = tick / CYCLE;
    let t = tick % CYCLE;

    // Turn 45 degrees at the end of each cycle.
    let yaw = (cycle as f32 * 45. + if t >= 70 { (t - 70) as f32 * 4.5 } else { 0. }) % 360.;
    let (fwd_move, side_move) = match t {
        0..10 => (200, 0),
        20..30 => (-200, 0),
        40..50 => (0, 200),
        60..70 => (0, -200),
        _ => (0, 0),
    };

    let mut button_flags = ButtonFlags::empty();
    if (30..32).contains(&t) {
        button_flags |= ButtonFlags::JUMP;
    }
    if (50..53).contains(&t) {
        button_flags |= ButtonFlags::ATTACK;
    }
    if t == 15 {
        button_flags |= ButtonFlags::USE;
    }

    ClientCmd::Move {
        delta_time: tick_len,
        angles: QAngles { pitch_deg: (t as f32 * 0.2).sin() * 10., yaw_deg: yaw, roll_deg: 0. },
        fwd_move,
        side_move,
        up_move: 0,
        button_flags,
        // Switch between the axe and the shotgun now and then.
        impulse: if t == 55 { (1 + cycle % 2) as u32 } else { 0 },
    }
}

/// Input that stands still, turning a full circle every `ticks_per_turn` ticks.
pub fn spin_move(tick: usize, ticks_per_turn: usize, tick_len: Duration) -> ClientCmd {
    let yaw = (tick % ticks_per_turn.max(1)) as f32 / ticks_per_turn.max(1) as f32 * 360.;
    ClientCmd::Move {
        delta_time: tick_len,
        angles: QAngles { pitch_deg: 0., yaw_deg: yaw, roll_deg: 0. },
        fwd_move: 0,
        side_move: 0,
        up_move: 0,
        button_flags: ButtonFlags::empty(),
        impulse: 0,
    }
}
