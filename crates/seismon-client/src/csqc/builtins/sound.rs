//! CSQC's sound builtins (`sound`, `precache_sound`, `localsound`, `pointsound`, `ambientsound`
//! and `SetListener`), which play sounds with the engine's mixer.
//!
//! Sounds on CSQC entities are children of them, and follow them (see
//! [`sync_csqc_transforms`](crate::csqc::storage::sync_csqc_transforms)). Sounds that
//! aren't on an entity are on the client's worldspawn. `soundlength` isn't implemented, as it has
//! to wait for the sound to load.

use std::collections::HashMap;

use bevy::prelude::*;
use bevy_qcvm_scripting::QcString;
use bevy_qcvm_scripting::{NamespaceBuilder, QcCall, QcOptional};
use bevy_seedling::prelude::AudioSample;

use crate::{
    Connection,
    csqc::{scene::CsqcScene, storage::csqc_storage},
    sound::{MixerMessage, SoundPosition, StartSound, StartStaticSound},
};
use seismon_physics::EntitySolid;
use seismon_qc::{
    stub::{Ent, S, Vec3Arg, string},
    with_vm_ctx,
};

/// The sounds that CSQC has precached, by name, on the CSQC worldspawn.
#[derive(Component, Debug, Default)]
pub struct CsqcSounds(HashMap<String, Handle<AudioSample>>);

impl CsqcSounds {
    /// The number of sounds that CSQC has precached.
    pub fn len(&self) -> usize {
        self.0.len()
    }

    pub fn is_empty(&self) -> bool {
        self.0.is_empty()
    }

    /// The handles of every sound that CSQC has precached.
    pub fn handles(&self) -> impl Iterator<Item = bevy::asset::UntypedAssetId> + '_ {
        self.0.values().map(|handle| handle.id().untyped())
    }
}

/// The listener that CSQC set with `SetListener` this frame.
#[derive(Debug, Clone, Copy, PartialEq)]
pub struct CsqcListener {
    pub origin: Vec3,
    pub forward: Vec3,
    pub up: Vec3,
}

/// The sound called `name` (relative to `sound/`), precaching it if it hasn't been, or `None` for
/// no name.
pub fn sound_handle(world: &mut World, root: Entity, name: &str) -> Option<Handle<AudioSample>> {
    if name.is_empty() {
        return None;
    }
    if let Some(handle) = world.get::<CsqcSounds>(root).and_then(|sounds| sounds.0.get(name)) {
        return Some(handle.clone());
    }
    let handle = world.resource::<AssetServer>().load::<AudioSample>(format!("sound/{name}"));
    world
        .entity_mut(root)
        .entry::<CsqcSounds>()
        .or_default()
        .get_mut()
        .0
        .insert(name.to_owned(), handle.clone());
    Some(handle)
}

/// The client's worldspawn, which sounds that aren't on an entity are attached to.
fn client_worldspawn(world: &World) -> Option<Entity> {
    Some(world.get_resource::<Connection>()?.client_state()?.worldspawn)
}

fn mix(world: &mut World, message: MixerMessage) {
    world.write_message(message);
}

fn precache(
    name: S,
) -> impl FnOnce(&mut seismon_qc::QcVmCtx<'_>) -> Result<QcString, anyhow::Error> {
    move |ctx| {
        sound_handle(ctx.world, ctx.root, &String::from_utf8_lossy(string(&name)));
        Ok(name)
    }
}

pub fn register<N: 'static>(ns: &mut NamespaceBuilder<'_, N>) {
    ns.register("precache_sound", |call: &mut QcCall, name: S| with_vm_ctx(call, precache(name)))
        .register("precache_sound2", |call: &mut QcCall, name: S| with_vm_ctx(call, precache(name)))
        .register(
            "sound",
            |call: &mut QcCall,
             e: Ent,
             channel: f32,
             sample: S,
             volume: f32,
             attenuation: f32,
             speed_pct: QcOptional<f32>,
             flags: QcOptional<f32>,
             time_offset: QcOptional<f32>| {
                if speed_pct.is_some_and(|pct| pct != 0. && pct != 100.)
                    || flags.is_some_and(|flags| flags != 0.)
                    || time_offset.is_some_and(|offset| offset != 0.)
                {
                    warn_once!("sound: pitch, flags and start times aren't supported");
                }
                with_vm_ctx(call, |ctx| {
                    let entity = e;
                    let name = String::from_utf8_lossy(string(&sample)).into_owned();
                    let Some(src) = sound_handle(ctx.world, ctx.root, &name) else {
                        return Ok(());
                    };

                    let (owner, position) = if entity == ctx.root {
                        let Some(world_entity) = client_worldspawn(ctx.world) else {
                            return Ok(());
                        };
                        (
                            world_entity,
                            SoundPosition::Fixed { world: world_entity, origin: Vec3::ZERO },
                        )
                    } else {
                        // Brush entities' sounds come from their middle, as in FTEQW.
                        let storage = csqc_storage(ctx.world, ctx.root);
                        let fields = ctx.world.get::<crate::csqc::storage::CsqcFields>(entity);
                        let offset = match (storage, fields) {
                            (Some(storage), Some(fields))
                                if fields.float(storage.hot().solid) as i32
                                    == EntitySolid::Bsp as i32 =>
                            {
                                let hot = storage.hot();
                                (fields.vec3(hot.mins) + fields.vec3(hot.maxs)) / 2.
                            }
                            _ => Vec3::ZERO,
                        };
                        (entity, SoundPosition::Attached { offset })
                    };

                    mix(
                        ctx.world,
                        MixerMessage::StartSound(StartSound {
                            owner,
                            src,
                            ent_channel: channel as i32,
                            volume,
                            attenuation,
                            position,
                        }),
                    );
                    Ok(())
                })
            },
        )
        .register(
            "pointsound",
            |call: &mut QcCall, origin: Vec3Arg, sample: S, volume: f32, attenuation: f32| {
                with_vm_ctx(call, |ctx| {
                    let name = String::from_utf8_lossy(string(&sample)).into_owned();
                    if let Some(src) = sound_handle(ctx.world, ctx.root, &name)
                        && let Some(entity) = client_worldspawn(ctx.world)
                    {
                        mix(
                            ctx.world,
                            MixerMessage::StartSound(StartSound {
                                owner: entity,
                                src,
                                ent_channel: 0,
                                volume,
                                attenuation,
                                position: SoundPosition::Fixed {
                                    world: entity,
                                    origin: origin.into(),
                                },
                            }),
                        );
                    }
                    Ok(())
                })
            },
        )
        .register(
            "ambientsound",
            |call: &mut QcCall, origin: Vec3Arg, sample: S, volume: f32, attenuation: f32| {
                with_vm_ctx(call, |ctx| {
                    let name = String::from_utf8_lossy(string(&sample)).into_owned();
                    if let Some(src) = sound_handle(ctx.world, ctx.root, &name)
                        && let Some(world_entity) = client_worldspawn(ctx.world)
                    {
                        mix(
                            ctx.world,
                            MixerMessage::StartStaticSound(StartStaticSound {
                                world: world_entity,
                                src,
                                origin: origin.into(),
                                volume,
                                attenuation,
                            }),
                        );
                    }
                    Ok(())
                })
            },
        )
        .register(
            "localsound",
            |call: &mut QcCall, sample: S, _channel: QcOptional<f32>, volume: QcOptional<f32>| {
                let volume = volume.unwrap_or(1.);
                with_vm_ctx(call, |ctx| {
                    let name = String::from_utf8_lossy(string(&sample)).into_owned();
                    if let Some(src) = sound_handle(ctx.world, ctx.root, &name) {
                        mix(ctx.world, MixerMessage::StartLocalSound { src, volume });
                    }
                    Ok(())
                })
            },
        )
        .register(
            "SetListener",
            |call: &mut QcCall,
             origin: Vec3Arg,
             forward: Vec3Arg,
             _right: Vec3Arg,
             up: Vec3Arg,
             reverb: QcOptional<f32>| {
                if reverb.is_some_and(|reverb| reverb != 0.) {
                    warn_once!("SetListener: reverb types aren't supported");
                }
                with_vm_ctx(call, |ctx| {
                    if let Some(mut scene) = ctx.world.get_resource_mut::<CsqcScene>() {
                        scene.listener = Some(CsqcListener {
                            origin: origin.into(),
                            forward: forward.into(),
                            up: up.into(),
                        });
                    }
                    Ok(())
                })
            },
        );
}
