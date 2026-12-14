mod music;
mod statics;

use bevy::{app::Plugin, prelude::*};
use bevy_seedling::prelude::*;

pub use music::MusicPlayer;
pub use statics::{STATIC_VOICES, StaticPool, StaticSound, StaticVoice};

use std::io;

use snafu::Snafu;

pub const REVERB_AMT: f32 = 0.1;

#[derive(Snafu, Debug)]
pub enum SoundError {
    #[snafu(display("No such music track: {name}"))]
    NoSuchTrack { name: String },
    #[snafu(context(false), display("I/O error: {source}"))]
    Io { source: io::Error },
}

/// Data needed for sound spatialization.
///
/// This struct is updated every frame.
#[derive(Default, Debug, Clone, Resource)]
pub struct Listener {
    pub origin: Vec3,
    pub rotation: Quat,
    pub left_ear: Vec3,
    pub right_ear: Vec3,
}

impl Listener {
    pub fn origin(&self) -> Vec3 {
        self.origin
    }

    pub fn left_ear(&self) -> Vec3 {
        self.left_ear
    }

    pub fn right_ear(&self) -> Vec3 {
        self.right_ear
    }

    pub fn set_origin(&mut self, new_origin: Vec3) {
        self.origin = new_origin;
    }

    pub fn set_left_ear(&mut self, new_origin: Vec3) {
        self.left_ear = new_origin;
    }

    pub fn set_right_ear(&mut self, new_origin: Vec3) {
        self.right_ear = new_origin;
    }
}

pub struct SeismonSoundPlugin;

#[derive(NodeLabel, PartialEq, Eq, Debug, Hash, Clone, Default)]
pub struct ReverbBus;

#[derive(NodeLabel, PartialEq, Eq, Debug, Hash, Clone, Default)]
pub struct MasterOut;

/// Gate for all spatialized output (the main sample pool and its reverb send).
///
/// Silenced whenever there is no active [`SpatialListener3D`], since
/// `bevy_seedling` leaves spatial offsets at zero (full volume, no panning)
/// when there is no listener, e.g. between `ServerInfo` and `SetView` on map load.
#[derive(NodeLabel, PartialEq, Eq, Debug, Hash, Clone, Default)]
pub struct SpatialOut;

#[derive(PoolLabel, PartialEq, Eq, Debug, Hash, Clone, Default)]
pub struct MainPool;

#[derive(PoolLabel, PartialEq, Eq, Debug, Hash, Clone, Default)]
pub struct MusicPool;

/// Pool for non-spatialized sounds that should play even without a listener, e.g. menu sounds
/// (`S_LocalSound`).
#[derive(PoolLabel, PartialEq, Eq, Debug, Hash, Clone, Default)]
pub struct LocalPool;

impl Plugin for SeismonSoundPlugin {
    fn build(&self, app: &mut bevy::prelude::App) {
        let mut commands = app.world_mut().commands();

        commands
            .spawn((VolumeNode { volume: Volume::Decibels(-40.), ..Default::default() }, ReverbBus))
            .chain_node(FreeverbNode::default())
            .connect(SpatialOut);

        commands.spawn((VolumeNode::default(), MasterOut));
        // Starts silent, as there is no listener at startup.
        commands
            .spawn((VolumeNode { volume: Volume::SILENT, ..Default::default() }, SpatialOut))
            .connect(MasterOut);

        commands.spawn((SamplerPool(MusicPool), PoolSize(1..=1)));
        // Static sounds have their own voices, so that they can never take the dynamic sounds'.
        commands
            .spawn((
                SamplerPool(StaticPool),
                PoolSize(STATIC_VOICES..=STATIC_VOICES),
                sample_effects![
                    (SpatialBasicNode::default(), SpatialScale::default()),
                    SendNode::new(Volume::default(), ReverbBus)
                ],
            ))
            .connect(SpatialOut);
        commands.spawn((SamplerPool(LocalPool), PoolSize(4..=16)));
        commands
            .spawn((
                SamplerPool(MainPool),
                PoolSize(256..=256),
                sample_effects![
                    (SpatialBasicNode::default(), SpatialScale::default()),
                    SendNode::new(Volume::default(), ReverbBus)
                ],
            ))
            .connect(SpatialOut);

        app.init_resource::<MusicPlayer>()
            .init_resource::<Listener>()
            .add_message::<MixerMessage>()
            .add_systems(Update, systems::update_mixer)
            .add_systems(
                PostUpdate,
                statics::virtualize_static_sounds
                    .after(bevy::transform::TransformSystems::Propagate),
            )
            // Run before `Queue` so the gate change is sent in the same frame as the
            // first real spatial offsets computed by `bevy_seedling`.
            .add_systems(Last, systems::gate_spatial_output.before(SeedlingSystems::Queue));
    }
}

#[derive(Component)]
#[require(Transform, SamplePlayer, MainPool)]
pub struct Sound;

#[derive(Debug, Clone)]
pub struct StartStaticSound {
    pub world: Entity,
    pub src: Handle<AudioSample>,
    pub origin: Vec3,
    pub volume: f32,
    pub attenuation: f32,
}

#[derive(Clone, Debug, Resource)]
pub struct GlobalMixer {
    pub mixer: Entity,
}

/// The entity whose channels a sound occupies (Quake's `entnum`).
///
/// This is separate from the sound's position: a sound can be owned by an entity that isn't
/// sent this frame (or ever), and keeps playing after its owner is despawned, as in Quake.
#[derive(Component, Debug)]
#[relationship(relationship_target = OwnedSounds)]
pub struct SoundOf(pub Entity);

/// The sounds owned by an entity. See [`SoundOf`].
#[derive(Component, Debug)]
#[relationship_target(relationship = SoundOf)]
pub struct OwnedSounds(Vec<Entity>);

/// Represents a single audio channel, capable of playing one sound at a time.
#[derive(Clone, Debug, Component)]
pub struct Channel {
    channel: i32,
}

/// Where a [`StartSound`] plays.
#[derive(Debug, Clone, Copy)]
pub enum SoundPosition {
    /// At `origin` in `world`'s space, like Quake's `S_StartSound`: doesn't follow the owner, so
    /// it doesn't matter whether the owner is visible, or was ever sent.
    Fixed { world: Entity, origin: Vec3 },
    /// At `offset` from the owner, following it (CSQC `sound` on a CSQC entity).
    Attached { offset: Vec3 },
}

#[derive(Debug, Clone)]
pub struct StartSound {
    /// The entity whose channel the sound plays on. See [`SoundOf`].
    pub owner: Entity,
    pub src: Handle<AudioSample>,
    pub ent_channel: i32,
    pub volume: f32,
    pub attenuation: f32,
    pub position: SoundPosition,
}

#[derive(Debug, Clone, Copy)]
pub struct StopSound {
    pub entity: Entity,
    pub ent_channel: i32,
}

#[derive(Debug, Clone)]
// TODO: Make this an asset
pub enum MusicSource {
    Named(String),
    TrackId(usize),
}

#[derive(Message, Debug, Clone)]
pub enum MixerMessage {
    StartSound(StartSound),
    StopSound(StopSound),
    StartStaticSound(StartStaticSound),
    /// Play a non-spatialized sound, like `S_LocalSound`. `volume` is linear, from 0 to 1.
    StartLocalSound {
        src: Handle<AudioSample>,
        volume: f32,
    },
    /// If None, restarts already-playing music
    StartMusic(Option<MusicSource>),
    PauseMusic,
    StopMusic,
}

mod systems {
    use bevy::ecs::{entity_disabling::Disabled, query::Allow};

    use crate::DEFAULT_SOUND_PACKET_ATTENUATION;

    use super::*;

    /// Mute spatialized output while no [`SpatialListener3D`] is active.
    ///
    /// Disabled entities (such as the `Template` world camera) are skipped by the query.
    pub fn gate_spatial_output(
        listeners: Query<(), With<SpatialListener3D>>,
        mut gate: Query<&mut VolumeNode, With<SpatialOut>>,
    ) {
        let target = if listeners.is_empty() { Volume::SILENT } else { Volume::UNITY_GAIN };
        for mut node in &mut gate {
            // Only write on change, to avoid sending a patch every frame.
            if node.volume != target {
                node.volume = target;
            }
        }
    }

    /// Stops the sound playing on `channel` of `entity`, if there is one.
    ///
    /// The owner may be [`Disabled`] (e.g. not sent in the latest frame), so it's queried with
    /// [`Allow<Disabled>`].
    fn stop_channel(
        commands: &mut Commands,
        owned: &Query<&OwnedSounds, Allow<Disabled>>,
        channels: &Query<&Channel, With<Sound>>,
        entity: Entity,
        channel: i32,
    ) {
        let Ok(owned) = owned.get(entity) else {
            return;
        };
        for sound in owned.iter() {
            if channels.get(sound).is_ok_and(|c| c.channel == channel)
                && let Ok(mut e) = commands.get_entity(sound)
            {
                e.try_despawn();
            }
        }
    }

    pub fn update_mixer(
        channels: Query<&Channel, With<Sound>>,
        mut music_player: ResMut<MusicPlayer>,
        asset_server: Res<AssetServer>,
        mut events: MessageReader<MixerMessage>,
        owned: Query<&OwnedSounds, Allow<Disabled>>,
        mut commands: Commands,
        mut all_sounds: Query<&mut SamplerNode>,
    ) {
        for event in events.read() {
            match *event {
                // A sound replaces the sound on the same channel of the same entity, except on
                // channel 0, which never replaces anything (as in Quake's `S_StartSound`).
                MixerMessage::StartSound(StartSound { owner, ent_channel, .. })
                    if ent_channel != 0 =>
                {
                    stop_channel(&mut commands, &owned, &channels, owner, ent_channel);
                }
                MixerMessage::StopSound(StopSound { entity, ent_channel }) => {
                    stop_channel(&mut commands, &owned, &channels, entity, ent_channel);
                }
                _ => {}
            }

            match event {
                MixerMessage::StartSound(sound) => {
                    let attenuation = if sound.attenuation.is_finite() {
                        sound.attenuation
                    } else {
                        DEFAULT_SOUND_PACKET_ATTENUATION
                    };
                    seismon_core::perf_count!(crate::counters::SOUND_ENTITIES);
                    let (parent, translation) = match sound.position {
                        SoundPosition::Fixed { world, origin } => (world, origin),
                        SoundPosition::Attached { offset } => (sound.owner, offset),
                    };
                    commands.spawn((
                        Sound,
                        ChildOf(parent),
                        SoundOf(sound.owner),
                        Channel { channel: sound.ent_channel },
                        SamplePlayer::new(sound.src.clone()),
                        Transform::from_translation(translation),
                        sample_effects![
                            (
                                SpatialBasicNode {
                                    volume: Volume::Linear(sound.volume),
                                    ..Default::default()
                                },
                                SpatialScale(Vec3::splat(attenuation))
                            ),
                            SendNode::new(Volume::Linear(REVERB_AMT), ReverbBus)
                        ],
                    ));
                }
                MixerMessage::StopSound(StopSound { .. }) => {
                    // Handled by previous match
                }
                MixerMessage::StartStaticSound(sound) => {
                    let attenuation = if sound.attenuation.is_finite() {
                        sound.attenuation
                    } else {
                        DEFAULT_SOUND_PACKET_ATTENUATION
                    };
                    // Silent until `virtualize_static_sounds` gives it a voice.
                    commands.spawn((
                        StaticSound { src: sound.src.clone(), volume: sound.volume, attenuation },
                        ChildOf(sound.world),
                        Transform::from_translation(sound.origin),
                    ));
                }
                MixerMessage::StartLocalSound { src, volume } => {
                    commands.spawn((
                        SamplePlayer::new(src.clone()).with_volume(Volume::Linear(*volume)),
                        LocalPool,
                    ));
                }
                MixerMessage::StartMusic(Some(MusicSource::Named(named))) => {
                    // TODO: Error handling
                    music_player
                        .play_named(&asset_server, &mut commands, MusicPool, named)
                        .unwrap();
                }
                MixerMessage::StartMusic(Some(MusicSource::TrackId(id))) => {
                    // TODO: Error handling
                    music_player.play_track(&asset_server, &mut commands, MusicPool, *id).unwrap();
                }
                MixerMessage::StartMusic(None) => music_player.resume(&mut all_sounds),
                MixerMessage::StopMusic => music_player.stop(&mut commands),
                MixerMessage::PauseMusic => music_player.pause(&mut all_sounds),
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use bevy::ecs::entity_disabling::Disabled;

    use super::*;

    fn app() -> App {
        let mut app = App::new();
        app.add_plugins((MinimalPlugins, AssetPlugin::default(), TransformPlugin))
            .init_resource::<MusicPlayer>()
            .add_message::<MixerMessage>()
            .add_systems(Update, systems::update_mixer);
        app
    }

    fn start(app: &mut App, entity: Entity, ent_channel: i32) {
        start_at(app, entity, ent_channel, SoundPosition::Attached { offset: Vec3::ZERO });
    }

    fn start_at(app: &mut App, owner: Entity, ent_channel: i32, position: SoundPosition) {
        app.world_mut().write_message(MixerMessage::StartSound(StartSound {
            owner,
            src: Handle::default(),
            ent_channel,
            volume: 1.,
            attenuation: 1.,
            position,
        }));
        app.update();
    }

    /// The only `Sound` in the world.
    fn single_sound(app: &mut App) -> Entity {
        app.world_mut().query_filtered::<Entity, With<Sound>>().single(app.world()).unwrap()
    }

    fn channels(app: &mut App, entity: Entity) -> Vec<i32> {
        let mut query = app.world_mut().query::<(&Channel, &SoundOf)>();
        let mut channels = query
            .iter(app.world())
            .filter(|(_, owner)| owner.0 == entity)
            .map(|(channel, _)| channel.channel)
            .collect::<Vec<_>>();
        channels.sort();
        channels
    }

    #[test]
    fn sounds_start_on_entities_without_children() {
        let mut app = app();
        let entity = app.world_mut().spawn(Transform::default()).id();
        start(&mut app, entity, 1);
        assert_eq!(channels(&mut app, entity), [1]);
    }

    #[test]
    fn channels_replace_except_channel_0() {
        let mut app = app();
        let entity = app.world_mut().spawn(Transform::default()).id();
        start(&mut app, entity, 1);
        start(&mut app, entity, 1);
        start(&mut app, entity, 0);
        start(&mut app, entity, 0);
        assert_eq!(channels(&mut app, entity), [0, 0, 1]);
    }

    #[test]
    fn channels_replace_on_disabled_owner() {
        let mut app = app();
        let entity = app.world_mut().spawn((Transform::default(), Disabled)).id();
        start(&mut app, entity, 2);
        start(&mut app, entity, 2);
        assert_eq!(channels(&mut app, entity), [2]);
    }

    #[test]
    fn stop_sound_on_disabled_owner() {
        let mut app = app();
        let entity = app.world_mut().spawn((Transform::default(), Disabled)).id();
        start(&mut app, entity, 4);
        app.world_mut()
            .write_message(MixerMessage::StopSound(StopSound { entity, ent_channel: 4 }));
        app.update();
        assert_eq!(channels(&mut app, entity), [0i32; 0]);
    }

    #[test]
    fn fixed_sound_on_disabled_owner_is_placed_at_origin() {
        let mut app = app();
        let world = app.world_mut().spawn(Transform::from_scale(Vec3::splat(0.5))).id();
        let owner = app.world_mut().spawn((Transform::default(), ChildOf(world), Disabled)).id();
        let origin = Vec3::new(100., 200., 300.);
        start_at(&mut app, owner, 1, SoundPosition::Fixed { world, origin });
        app.update();

        let sound = single_sound(&mut app);
        assert_eq!(app.world().get::<ChildOf>(sound).unwrap().parent(), world);
        assert_eq!(app.world().get::<SoundOf>(sound).unwrap().0, owner);
        let global = app.world().get::<GlobalTransform>(sound).unwrap().translation();
        assert_eq!(global, Vec3::new(50., 100., 150.));
    }

    #[test]
    fn fixed_sounds_outlive_owner() {
        let mut app = app();
        let world = app.world_mut().spawn(Transform::default()).id();
        let owner = app.world_mut().spawn((Transform::default(), ChildOf(world))).id();
        start_at(&mut app, owner, 1, SoundPosition::Fixed { world, origin: Vec3::X });
        app.world_mut().entity_mut(owner).despawn();
        app.update();

        single_sound(&mut app);
    }

    #[test]
    fn attached_sound_follows_owner() {
        let mut app = app();
        let world = app.world_mut().spawn(Transform::default()).id();
        let owner = app.world_mut().spawn((Transform::from_xyz(10., 0., 0.), ChildOf(world))).id();
        start_at(&mut app, owner, 1, SoundPosition::Attached { offset: Vec3::Z });
        app.world_mut().get_mut::<Transform>(owner).unwrap().translation.x = 20.;
        app.update();
        app.update();

        let sound = single_sound(&mut app);
        let global = app.world().get::<GlobalTransform>(sound).unwrap().translation();
        assert_eq!(global, Vec3::new(20., 0., 1.));
    }
}
