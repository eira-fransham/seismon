//! Building the full client app (window, renderer, audio and listen server), as used by the
//! `seismon` binary and `seismon-bench`.

pub mod menu;

use std::{path::PathBuf, sync::Arc};

use bevy::{
    audio::AudioPlugin,
    camera::{Exposure, Hdr},
    core_pipeline::tonemapping::Tonemapping,
    image::{ImageFilterMode, ImageSamplerDescriptor},
    log::{Level, LogPlugin},
    post_process::bloom::Bloom,
    prelude::*,
    render::view::ColorGrading,
    window::{PresentMode, PrimaryWindow},
};
use bevy_mod_commands::{Cmd, CvarValue, PendingCommands, RegisterCmdExt as _};
use bevy_mod_mdl::MdlPlugin;
use bevy_mod_pakfile::PakfilePlugin;
use bevy_mod_spr::SprPlugin;
use bevy_seedling::{
    context::AudioContextConfig, firewheel::FirewheelConfig, spatial::SpatialListener3D,
};

use crate::{
    client::{
        CompositesView, SeismonClientPlugin, SeismonGameSettings, default_overlay_camera,
        default_world_camera,
    },
    common::{Template, console::StuffCmds},
    listen::{ListenServerMode, SeismonListenServerPlugin},
};

/// Where the listen server runs.
#[derive(clap::ValueEnum, Debug, Clone, Copy, PartialEq, Eq)]
pub enum ListenServerKind {
    /// In the client's world.
    SingleThreaded,
    /// In a world of its own, on a thread of its own.
    MultiThreaded,
}

impl Default for ListenServerKind {
    fn default() -> Self {
        // There are no threads on the web.
        if cfg!(target_family = "wasm") { Self::SingleThreaded } else { Self::MultiThreaded }
    }
}

/// Changes an [`App`] while it's being built.
pub type ConfigureApp = Arc<dyn Fn(&mut App) + Send + Sync>;

/// How to build the client app.
pub struct ClientAppConfig {
    /// The directory that contains `id1`.
    pub base_dir: PathBuf,
    /// The mod to run, if any.
    pub game: Option<String>,
    pub listen_server: ListenServerKind,
    /// Commands to run at startup, after `quake.rc` (e.g. `+map start`). See [`stuff_cmds`].
    pub commands: Vec<Cmd>,
    pub resolution: (u32, u32),
    pub present_mode: PresentMode,
    /// Called with the app that the listen server runs in: the client's app, or the server
    /// thread's own app.
    pub configure_server: Option<ConfigureApp>,
    /// The log filter, as for `RUST_LOG`, instead of Bevy's default.
    pub log_filter: Option<String>,
}

impl ClientAppConfig {
    pub fn new(base_dir: PathBuf) -> Self {
        Self {
            base_dir,
            game: None,
            listen_server: ListenServerKind::default(),
            commands: Vec::new(),
            resolution: (1366, 768),
            present_mode: PresentMode::AutoVsync,
            configure_server: None,
            log_filter: None,
        }
    }
}

/// The game directories to load data from, lowest priority first: `id1`, then `game` if given.
pub fn game_dirs(base_dir: &std::path::Path, game: Option<&str>) -> Vec<PathBuf> {
    [Some("id1"), game]
        .into_iter()
        .flatten()
        .map(|game| {
            let dir = base_dir.join(game);
            dir.canonicalize().unwrap_or(dir)
        })
        .collect()
}

/// Builds the client app, with a listen server. Call [`App::run`] to start it.
pub fn build_client_app(config: ClientAppConfig) -> App {
    let ClientAppConfig {
        base_dir,
        game,
        listen_server,
        commands,
        resolution,
        present_mode,
        configure_server,
        log_filter,
    } = config;

    let mut app = App::new();
    let default_plugins = DefaultPlugins
        .set(WindowPlugin {
            primary_window: Some(bevy::window::Window {
                title: "Seismon".into(),
                name: Some("seismon-engine".into()),
                resolution: resolution.into(),
                present_mode,
                // Tells wasm not to override default event handling, like F5, Ctrl+R etc.
                prevent_default_event_handling: false,
                ..default()
            }),
            ..default()
        })
        .set(LogPlugin {
            level: Level::WARN,
            filter: "wgpu=error,bevy_asset=off".into(),
            ..Default::default()
        })
        .set(ImagePlugin::default().with_default_sampler(ImageSamplerDescriptor {
            mag_filter: ImageFilterMode::Nearest,
            min_filter: ImageFilterMode::Linear,
            mipmap_filter: ImageFilterMode::Linear,
            ..default()
        }));

    let default_plugins = match log_filter {
        Some(filter) => default_plugins.set(LogPlugin { filter, ..default() }),
        None => default_plugins,
    };

    let default_plugins =
        default_plugins.disable::<AudioPlugin>().add_group(bevy_seedling::SeedlingPlugins);

    // A threaded listen server runs on a thread of its own, so leave it a core rather than giving
    // every core to the task pools.
    let default_plugins = match listen_server {
        ListenServerKind::MultiThreaded => default_plugins.set(TaskPoolPlugin {
            task_pool_options: TaskPoolOptions {
                max_total_threads: bevy::tasks::available_parallelism().saturating_sub(1).max(1),
                ..default()
            },
        }),
        ListenServerKind::SingleThreaded => default_plugins,
    };

    let games = game_dirs(&base_dir, game.as_deref());

    let single_threaded = listen_server == ListenServerKind::SingleThreaded;
    let listen_server = SeismonListenServerPlugin {
        mode: match listen_server {
            ListenServerKind::SingleThreaded => ListenServerMode::SameWorld,
            ListenServerKind::MultiThreaded => {
                let games = games.clone();
                let configure_server = configure_server.clone();
                let asset_sources: Arc<dyn Fn(&mut App) + Send + Sync> =
                    Arc::new(move |server: &mut App| {
                        server.add_plugins(PakfilePlugin::from_paths(games.iter().cloned()));
                        if let Some(configure_server) = &configure_server {
                            configure_server(server);
                        }
                    });
                ListenServerMode::Thread { asset_sources }
            }
        },
    };

    app
        // TODO: Respect game dir.
        // TODO: Use `BEVY_ASSET_ROOT`
        .add_plugins(PakfilePlugin::from_paths(games))
        .add_plugins(default_plugins)
        .insert_resource(AudioContextConfig(FirewheelConfig {
            // `bevy_seedling` updates the offset of every spatial emitter every frame that the
            // listener moves, so each live sound sends an event per frame. Maps with many static
            // ambient sounds (e.g. Arcane Dimensions' torches and `ambient_*` entities) easily
            // exceed the defaults, especially when several frames land in one audio block.
            immediate_event_capacity: 4096,
            event_queue_capacity: 512,
            // Keep `bevy_seedling`'s defaults for everything else (e.g. its larger
            // `channel_capacity`).
            ..AudioContextConfig::default().0
        }))
        // TODO: These shouldn't be here, we should have `SeismonCorePlugin`
        .add_plugins(MdlPlugin::default())
        .add_plugins(SprPlugin::default())
        .add_plugins(SeismonClientPlugin {
            base_dir: Some(base_dir),
            game,
            main_menu: menu::build_main_menu,
            configure_client: Box::new(move |client| configure_client(client, commands.clone())),
            local_client_replicated_cvars_whitelist: &[
                // Arcane Dimensions' cutscene camera accesses these from the server.
                "viewsize",
                "crosshair",
                // QBJ3 accesses `cl_upspeed` to handle swimming upwards, and `hudstyle` to
                // control whether the custom HUD is used.
                "cl_upspeed",
                "hudstyle",
            ],
        })
        .add_plugins(listen_server)
        .add_systems(Startup, startup);

    if single_threaded && let Some(configure_server) = &configure_server {
        configure_server(&mut app);
    }

    app
}

const DEFAULT_EXPOSURE: Exposure = Exposure { ev100: 8.6 };

fn cmd_exposure(
    In((_, val)): In<(Entity, CvarValue)>,
    mut exposures: Query<(&mut Exposure, Has<Template>)>,
) {
    let new_exposure = match val.as_str() {
        "indoor" => Exposure::INDOOR,
        "blender" => Exposure::BLENDER,
        "sunlight" => Exposure::SUNLIGHT,
        "overcast" => Exposure::OVERCAST,
        "default" => DEFAULT_EXPOSURE,
        _ => match val.read() {
            Ok(exposure) => Exposure { ev100: exposure },
            Err(_) => {
                // TODO: Error handling
                return;
            }
        },
    };

    for (mut exposure, _) in &mut exposures {
        *exposure = new_exposure;
    }
}

fn cmd_saturation(
    In((_, saturation)): In<(Entity, CvarValue)>,
    mut gradings: Query<(&mut ColorGrading, Has<Template>)>,
) {
    let saturation: f32 = match saturation.read() {
        Ok(saturation) => saturation,
        Err(_) => {
            // TODO: Error handling
            return;
        }
    };

    for (mut grading, _) in &mut gradings {
        grading.highlights.saturation = saturation;
        grading.midtones.saturation = saturation;
        grading.shadows.saturation = saturation;
    }
}

fn cmd_postsaturation(
    In((_, saturation)): In<(Entity, CvarValue)>,
    mut gradings: Query<(&mut ColorGrading, Has<Template>)>,
) {
    let saturation: f32 = match saturation.read() {
        Ok(saturation) => saturation,
        Err(_) => {
            // TODO: Error handling
            return;
        }
    };

    for (mut grading, _) in &mut gradings {
        grading.global.post_saturation = saturation;
    }
}

fn cmd_gamma(
    In((_, gamma)): In<(Entity, CvarValue)>,
    mut gradings: Query<(&mut ColorGrading, Has<Template>)>,
) {
    let gamma: f32 = match gamma.read() {
        Ok(gamma) => gamma,
        Err(_) => {
            // TODO: Error handling
            return;
        }
    };

    for (mut grading, _) in &mut gradings {
        grading.highlights.gamma = gamma;
        grading.midtones.gamma = gamma;
        grading.shadows.gamma = gamma;
    }
}

fn cmd_tonemapping(
    In((_, new_tonemapping)): In<(Entity, CvarValue)>,
    // The world cameras leave tonemapping to the camera that composites them with the overlay.
    mut tonemapping: Query<&mut Tonemapping, With<CompositesView>>,
) {
    let new_tonemapping = match &*new_tonemapping.as_str().to_lowercase() {
        "tmmf" => Tonemapping::TonyMcMapface,
        "agx" => Tonemapping::AgX,
        "aces" => Tonemapping::AcesFitted,
        "blender" => Tonemapping::BlenderFilmic,
        "sbdt" => Tonemapping::SomewhatBoringDisplayTransform,
        // TODO: Should we rename the setting to "linear" to match Bevy?
        "none" => Tonemapping::Linear,
        _ => {
            // TODO: Error handling
            return;
        }
    };

    for mut tonemapping in &mut tonemapping {
        *tonemapping = new_tonemapping;
    }
}

fn cmd_gametitle(
    In((_, new_name)): In<(Entity, CvarValue)>,
    mut window: Query<&mut Window, With<PrimaryWindow>>,
) {
    if let Ok(mut window) = window.single_mut() {
        window.title = new_name.to_string();
    }
}

fn startup(mut commands: Commands, mut game_settings: ResMut<SeismonGameSettings>) {
    // Both cameras need `Hdr` to share their intermediate texture. Post-processing only happens on
    // the overlay camera, which composites the world and the overlay (see `CompositesView`).
    let world_camera_bundle = (default_world_camera(), SpatialListener3D, Hdr, Exposure::BLENDER);
    let overlay_camera_bundle = (
        default_overlay_camera(),
        Hdr,
        Tonemapping::TonyMcMapface,
        Exposure::BLENDER,
        Bloom::default(),
    );

    // main game camera
    let world_camera_template = commands.spawn(world_camera_bundle).id();
    // overlay camera for viewmodel/HUD
    let overlay_camera_template = commands.spawn(overlay_camera_bundle).id();

    game_settings.camera_templates.world = Some(world_camera_template);
    game_settings.camera_templates.overlay = Some(overlay_camera_template);
}

/// Parses the `+cmd args...` command-line arguments, to be run by `stuffcmds`.
pub fn stuff_cmds(args: &[String]) -> Vec<Cmd> {
    let mut out = Vec::new();
    let mut args = args.iter();
    let mut next = args.next();
    while let Some(cur) = next {
        if let Some(rest) = cur.strip_prefix("+") {
            let mut cmd = rest.to_string();
            loop {
                next = args.next();

                if let Some(arg) = next {
                    if arg.starts_with("+") {
                        break;
                    }

                    cmd.push(' ');
                    cmd.push_str(arg);
                } else {
                    break;
                }
            }

            match Cmd::parse(&cmd) {
                Ok(parsed) => out.push(parsed),
                Err(e) => warn!("Couldn't parse cmd {:?}: {}", cmd, e),
            }
        } else {
            warn!("Arg without command: {}", cur);
            next = args.next();
        }
    }

    out
}

/// Registers the binary's own client commands, and queues the startup config.
fn configure_client(client: &mut EntityWorldMut, stuff_cmds: Vec<Cmd>) {
    client
        .insert(StuffCmds(stuff_cmds))
        .cvar_on_set("cl_title", "Quake", cmd_gametitle, "Set the title of the window")
        .cvar_on_set(
            "r_exposure",
            "default",
            cmd_exposure,
            "Set the physically-based exposure of the screen: indoor, sunlight, overcast, \
             blender, or a specific ev100 value",
        )
        .cvar_on_set("gamma", "1", cmd_gamma, "Adjust the gamma of the screen")
        .cvar_on_set(
            "r_saturation",
            "1",
            cmd_saturation,
            "Adjust the color saturation of the screen",
        )
        .cvar_on_set(
            "r_postsaturation",
            "1",
            cmd_postsaturation,
            "Adjust the color saturation of the screen (applied after tonemapping)",
        )
        .cvar_on_set(
            "r_tonemapping",
            "sbdt",
            cmd_tonemapping,
            "Set the tonemapping type - Tony McMapFace (tmmf), AgX, ACES, Blender Filmic \
             (blender), Somewhat Boring Display Transform (sbdt), or none",
        );

    if let Some(mut pending) = client.get_mut::<PendingCommands>() {
        pending.push_back(Cmd::parse("exec quake.rc").unwrap());
    }
}
