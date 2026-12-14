//! Static sounds (`svc_spawnstaticsound`), which loop for the whole level.
//!
//! Like Quake, which mixes static sounds in their own channels (after the dynamic ones, up to
//! `MAX_CHANNELS`) and skips those that are out of earshot, static sounds have their own
//! [`StaticPool`], and only the loudest [`STATIC_VOICES`] in range of the listener are playing.
//! Without this, a map with hundreds of ambient sounds takes every voice, and one-shot sounds
//! (weapons, monsters, doors) never play.

use bevy::{ecs::entity::EntityHashSet, prelude::*};
use bevy_seedling::{prelude::*, spatial::SpatialListener3D};

use super::{REVERB_AMT, ReverbBus};

/// The pool that static sounds play in, separate from the dynamic sounds' `MainPool`.
#[derive(PoolLabel, PartialEq, Eq, Debug, Hash, Clone, Default)]
pub struct StaticPool;

/// How many static sounds can play at once (Quake's `MAX_CHANNELS`, less the dynamic channels).
pub const STATIC_VOICES: usize = 128;

/// The distance at which a sound with an attenuation of 1 becomes silent
/// (Quake's `sound_nominal_clip_dist`).
pub const SOUND_NOMINAL_CLIP_DIST: f32 = 1000.;

/// A looping static sound, placed by its `Transform` in its parent's (the worldspawn's) space.
///
/// Silent until [`virtualize_static_sounds`] gives it a [`StaticVoice`] child.
#[derive(Component, Debug, Clone)]
#[require(Transform)]
pub struct StaticSound {
    pub src: Handle<AudioSample>,
    pub volume: f32,
    pub attenuation: f32,
}

/// The playing sampler of a [`StaticSound`], which is its only child.
#[derive(Component, Debug)]
pub struct StaticVoice;

/// The volume of a sound `distance` units from the listener, from 0 to 1, as in Quake's
/// `SND_Spatialize`. An attenuation of 0 (`ATTN_NONE`) can be heard everywhere.
pub fn static_gain(distance: f32, attenuation: f32) -> f32 {
    if attenuation == 0. {
        return 1.;
    }
    (1. - distance * attenuation / SOUND_NOMINAL_CLIP_DIST).max(0.)
}

/// The static sounds to give voices to: those that can be heard (gain above 0), loudest first,
/// at most `cap` of them.
pub fn select_static_voices(
    candidates: impl IntoIterator<Item = (Entity, f32)>,
    cap: usize,
) -> Vec<Entity> {
    let mut audible = candidates.into_iter().filter(|&(_, gain)| gain > 0.).collect::<Vec<_>>();
    audible.sort_unstable_by(|(_, a), (_, b)| b.total_cmp(a));
    audible.truncate(cap);
    audible.into_iter().map(|(entity, _)| entity).collect()
}

/// Gives voices to the static sounds that [`select_static_voices`] picks for the listener's
/// position, and takes them from the rest. With no listener, no static sound plays.
///
/// Distances are measured in each sound's parent's space, i.e. Quake units, as the worldspawn is
/// scaled and rotated into Bevy's space.
pub fn virtualize_static_sounds(
    mut commands: Commands,
    listeners: Query<&GlobalTransform, With<SpatialListener3D>>,
    parents: Query<&GlobalTransform>,
    emitters: Query<(Entity, &StaticSound, &ChildOf, &Transform, &GlobalTransform)>,
    voices: Query<(Entity, &ChildOf), With<StaticVoice>>,
) {
    let selected = match listeners.iter().next() {
        Some(listener) => {
            let listener = listener.translation();
            let candidates =
                emitters.iter().filter_map(|(entity, sound, child_of, transform, _)| {
                    // The listener, in the same space as the sound's `Transform`.
                    let parent = parents.get(child_of.parent()).ok()?;
                    let listener = parent.affine().inverse().transform_point3(listener);
                    let distance = listener.distance(transform.translation);
                    Some((entity, static_gain(distance, sound.attenuation)))
                });
            select_static_voices(candidates, STATIC_VOICES)
        }
        None => Vec::new(),
    };
    let mut selected = selected.into_iter().collect::<EntityHashSet>();

    // Keep the voices that are still selected, so that they don't restart.
    for (voice, child_of) in &voices {
        if !selected.remove(&child_of.parent()) {
            commands.entity(voice).try_despawn();
        }
    }

    for emitter in selected {
        let Ok((_, sound, _, _, global_transform)) = emitters.get(emitter) else {
            continue;
        };
        commands.spawn((
            StaticVoice,
            StaticPool,
            ChildOf(emitter),
            SamplePlayer::new(sound.src.clone()).looping(),
            Transform::IDENTITY,
            // Transforms have already been propagated this frame, so without this the voice would
            // play at the origin until the next frame.
            *global_transform,
            sample_effects![
                (
                    SpatialBasicNode { volume: Volume::Linear(sound.volume), ..Default::default() },
                    SpatialScale(Vec3::splat(sound.attenuation))
                ),
                SendNode::new(Volume::Linear(REVERB_AMT), ReverbBus)
            ],
        ));
    }
}

#[cfg(test)]
mod tests {
    use bevy::transform::TransformSystems;

    use super::{super::systems::update_mixer, *};
    use crate::sound::{
        MainPool, MixerMessage, MusicPlayer, Sound, SoundPosition, StartSound, StartStaticSound,
    };

    #[test]
    fn static_gain_matches_quake() {
        assert_eq!(static_gain(0., 1.), 1.);
        assert_eq!(static_gain(500., 1.), 0.5);
        // `ATTN_STATIC` fades out at 333 units.
        assert_eq!(static_gain(400., 3.), 0.);
        // `ATTN_NONE`.
        assert_eq!(static_gain(1e6, 0.), 1.);
    }

    #[test]
    fn select_caps_and_drops_silent() {
        let mut world = World::new();
        let candidates =
            (0..300).map(|i| (world.spawn_empty().id(), i as f32 / 300.)).collect::<Vec<_>>();
        let chosen = select_static_voices(candidates.iter().copied(), 128);
        assert_eq!(chosen.len(), 128);

        let gain = |e: Entity| candidates.iter().find(|(c, _)| *c == e).unwrap().1;
        let min_chosen = chosen.iter().map(|&e| gain(e)).fold(f32::INFINITY, f32::min);
        let max_unchosen = candidates
            .iter()
            .filter(|(e, _)| !chosen.contains(e))
            .map(|&(_, g)| g)
            .fold(f32::NEG_INFINITY, f32::max);
        assert!(min_chosen >= max_unchosen);
        assert!(chosen.iter().all(|&e| gain(e) > 0.));

        let silent = [(world.spawn_empty().id(), 0.)];
        assert!(select_static_voices(silent, 128).is_empty());
    }

    fn app() -> App {
        let mut app = App::new();
        app.add_plugins((MinimalPlugins, AssetPlugin::default(), TransformPlugin))
            .init_resource::<MusicPlayer>()
            .add_message::<MixerMessage>()
            .add_systems(Update, update_mixer)
            .add_systems(PostUpdate, virtualize_static_sounds.after(TransformSystems::Propagate));
        app
    }

    /// A worldspawn with the BSP loader's TrenchBroom-to-Bevy transform.
    fn worldspawn(app: &mut App) -> Entity {
        let quake_to_bevy = Mat3::from_cols(Vec3::NEG_Z, Vec3::NEG_X, Vec3::Y) / 39.37;
        app.world_mut().spawn(Transform::from_matrix(Mat4::from_mat3(quake_to_bevy))).id()
    }

    /// Spawns a listener at the Quake position `quake` in `world`.
    fn listener(app: &mut App, world: Entity, quake: Vec3) -> Entity {
        let transform = bevy_position(app, world, quake);
        app.world_mut().spawn((SpatialListener3D, Transform::from_translation(transform))).id()
    }

    fn bevy_position(app: &App, world: Entity, quake: Vec3) -> Vec3 {
        app.world().get::<Transform>(world).unwrap().transform_point(quake)
    }

    fn start_static(app: &mut App, world: Entity, origin: Vec3) {
        app.world_mut().write_message(MixerMessage::StartStaticSound(StartStaticSound {
            world,
            src: Handle::default(),
            origin,
            volume: 1.,
            attenuation: 3.,
        }));
    }

    /// The `StaticSound`s that have a voice.
    fn voiced(app: &mut App) -> Vec<Vec3> {
        let mut voices = app.world_mut().query_filtered::<&ChildOf, With<StaticVoice>>();
        let parents = voices.iter(app.world()).map(ChildOf::parent).collect::<Vec<_>>();
        parents
            .into_iter()
            .map(|parent| app.world().get::<Transform>(parent).unwrap().translation)
            .collect()
    }

    fn static_sounds_app() -> (App, Entity, Entity) {
        let mut app = app();
        let world = worldspawn(&mut app);
        let listener = listener(&mut app, world, Vec3::new(500., 0., 0.));
        start_static(&mut app, world, Vec3::new(600., 0., 0.));
        start_static(&mut app, world, Vec3::new(1500., 0., 0.));
        app.update();
        app.update();
        (app, world, listener)
    }

    #[test]
    fn static_voices_use_worldspawn_space() {
        let (mut app, ..) = static_sounds_app();
        assert_eq!(voiced(&mut app), [Vec3::new(600., 0., 0.)]);
    }

    #[test]
    fn static_voices_follow_listener() {
        let (mut app, world, listener) = static_sounds_app();
        let new_position = bevy_position(&app, world, Vec3::new(1500., 0., 0.));
        app.world_mut().get_mut::<Transform>(listener).unwrap().translation = new_position;
        app.update();
        app.update();
        assert_eq!(voiced(&mut app), [Vec3::new(1500., 0., 0.)]);
    }

    #[test]
    fn no_listener_no_static_voices() {
        let mut app = app();
        let world = worldspawn(&mut app);
        start_static(&mut app, world, Vec3::ZERO);
        app.update();
        app.update();
        assert!(voiced(&mut app).is_empty());
    }

    #[test]
    fn dynamic_sounds_stay_in_main_pool() {
        let mut app = app();
        let world = worldspawn(&mut app);
        listener(&mut app, world, Vec3::ZERO);
        for _ in 0..300 {
            start_static(&mut app, world, Vec3::ZERO);
        }
        app.world_mut().write_message(MixerMessage::StartSound(StartSound {
            owner: world,
            src: Handle::default(),
            ent_channel: 1,
            volume: 1.,
            attenuation: 1.,
            position: SoundPosition::Fixed { world, origin: Vec3::ZERO },
        }));
        app.update();
        app.update();

        let mut voices = app.world_mut().query_filtered::<Has<StaticPool>, With<StaticVoice>>();
        let voices = voices.iter(app.world()).collect::<Vec<_>>();
        assert_eq!(voices.len(), STATIC_VOICES);
        assert!(voices.iter().all(|&in_static_pool| in_static_pool));

        let mut dynamic = app
            .world_mut()
            .query_filtered::<(Has<MainPool>, Has<StaticPool>), (With<Sound>, Without<StaticVoice>)>();
        assert_eq!(dynamic.iter(app.world()).collect::<Vec<_>>(), [(true, false)]);
    }
}
