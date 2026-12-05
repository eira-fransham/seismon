//! Soft blob shadows under models, which ground them in the world without real-time lights.
//!
//! Each model gets a box under its feet, drawn with [`BlobShadowMaterial`], which darkens the
//! surfaces inside it using the camera's depth prepass. The shadow points straight down, like
//! Half-Life's. This is the fallback for maps without a light grid: a light-grid-aware shadow
//! would replace the shader's falloff, keeping the same per-model boxes.
//!
//! Models that are mostly fullbright (flames, torches) are light sources rather than lit objects,
//! so they don't cast shadows.

use bevy::{
    math::Affine3A,
    asset::{AssetPath, embedded_asset, embedded_path},
    camera::visibility::VisibilitySystems,
    mesh::MeshVertexBufferLayoutRef,
    pbr::{Material, MaterialPipeline, MaterialPipelineKey, MaterialPlugin},
    prelude::*,
    render::render_resource::{
        AsBindGroup, CompareFunction, Face, RenderPipelineDescriptor, ShaderType,
        SpecializedMeshPipelineError,
    },
    shader::ShaderRef,
    transform::TransformSystems,
};
use bevy_mod_commands::{CvarCache, Registry};
use bevy_mod_mdl::{CalculatedMdlSettings, Mdl};
use serde::Deserialize;

use super::{ClientRoot, Connection, state::ViewModel};

/// How far above a model's feet the shadow box reaches, in Quake units. Catches floors that are
/// slightly higher than the feet (slopes, stairs).
const SHADOW_LIFT: f32 = 8.;

/// How far below a model's feet its shadow reaches, in Quake units. The shadow fades out over
/// this distance.
const SHADOW_DROP: f32 = 56.;

const SHADOW_HEIGHT: f32 = SHADOW_LIFT + SHADOW_DROP;

/// Models with more than this fraction of fullbright texels don't cast shadows.
const MAX_FULLBRIGHT_FRACTION: f32 = 0.5;

/// The shadow's radius relative to the average horizontal half-extent of the model's frame.
/// Frame bounds include outstretched limbs and weapons, so the body is narrower than them.
const RADIUS_SCALE: f32 = 0.9;

pub(crate) struct BlobShadowPlugin;

impl Plugin for BlobShadowPlugin {
    fn build(&self, app: &mut App) {
        embedded_asset!(app, "blob_shadow.wesl");

        app.add_plugins(MaterialPlugin::<BlobShadowMaterial>::default())
            .add_systems(Startup, init_blob_shadow_assets)
            .add_systems(Update, (update_shadow_material, spawn_blob_shadows))
            .add_systems(
                PostUpdate,
                place_blob_shadows
                    .after(TransformSystems::Propagate)
                    .before(VisibilitySystems::VisibilityPropagate),
            );
    }
}

#[derive(Deserialize, Clone, Copy, Debug)]
pub struct ShadowVars {
    /// 0: no shadows, 1: blob shadows.
    pub r_shadows: f32,
    /// The darkness at the centre of a shadow, from 0 to 1.
    pub r_shadowalpha: f32,
}

/// Draws a soft shadow inside the box of its mesh. See the [module docs](self).
#[derive(Asset, AsBindGroup, TypePath, Clone, Debug)]
pub struct BlobShadowMaterial {
    #[uniform(0)]
    pub params: BlobShadowParams,
}

#[derive(ShaderType, Clone, Copy, Debug, PartialEq)]
pub struct BlobShadowParams {
    /// The darkness at the centre of the shadow, from 0 to 1.
    pub opacity: f32,
    /// The height of the model's feet in the box's local space (-0.5 to 0.5).
    pub feet_z: f32,
}

impl Material for BlobShadowMaterial {
    fn fragment_shader() -> ShaderRef {
        ShaderRef::Path(
            AssetPath::from_path_buf(embedded_path!("blob_shadow.wesl")).with_source("embedded"),
        )
    }

    fn alpha_mode(&self) -> AlphaMode {
        AlphaMode::Blend
    }

    // The shadow draws over the depth prepass, so it mustn't be part of it.
    fn enable_prepass() -> bool {
        false
    }

    fn enable_shadows() -> bool {
        false
    }

    fn specialize(
        _pipeline: &MaterialPipeline,
        descriptor: &mut RenderPipelineDescriptor,
        _layout: &MeshVertexBufferLayoutRef,
        _key: MaterialPipelineKey<Self>,
    ) -> Result<(), SpecializedMeshPipelineError> {
        // Drawing the back faces covers every pixel whose surface could be inside the box, even
        // when the camera is inside it. The surfaces themselves are found in the fragment shader.
        descriptor.primitive.cull_mode = Some(Face::Front);
        if let Some(depth_stencil) = &mut descriptor.depth_stencil {
            depth_stencil.depth_compare = Some(CompareFunction::Always);
            depth_stencil.depth_write_enabled = Some(false);
        }

        Ok(())
    }
}

#[derive(Resource)]
struct BlobShadowAssets {
    mesh: Handle<Mesh>,
    material: Handle<BlobShadowMaterial>,
}

fn init_blob_shadow_assets(
    mut commands: Commands,
    mut meshes: ResMut<Assets<Mesh>>,
    mut materials: ResMut<Assets<BlobShadowMaterial>>,
) {
    commands.insert_resource(BlobShadowAssets {
        mesh: meshes.add(Cuboid::from_length(1.)),
        material: materials.add(BlobShadowMaterial {
            params: BlobShadowParams {
                opacity: 0.,
                feet_z: 0.5 - SHADOW_LIFT / SHADOW_HEIGHT,
            },
        }),
    });
}

/// The blob shadow of a model's root entity (the entity with [`CalculatedMdlSettings`]).
#[derive(Component, Debug)]
#[relationship(relationship_target = BlobShadows)]
pub struct BlobShadowOf(pub Entity);

#[derive(Component, Debug)]
#[relationship_target(relationship = BlobShadowOf, linked_spawn)]
pub struct BlobShadows(Vec<Entity>);

/// Stops a model from casting a blob shadow.
#[derive(Component, Debug, Default)]
pub struct NoBlobShadow;

fn shadow_vars(client: &(&Registry, &CvarCache<ShadowVars>)) -> Option<ShadowVars> {
    let (registry, vars) = *client;
    match vars.read(registry) {
        Ok(vars) => Some(vars),
        Err(e) => {
            error!("Could not read shadow cvars: {e}");
            None
        }
    }
}

fn update_shadow_material(
    client: Single<(&Registry, &CvarCache<ShadowVars>), With<ClientRoot>>,
    assets: Res<BlobShadowAssets>,
    mut materials: ResMut<Assets<BlobShadowMaterial>>,
) {
    let Some(vars) = shadow_vars(&client) else { return };
    let opacity = vars.r_shadowalpha.clamp(0., 1.);

    let needs_update =
        materials.get(&assets.material).is_some_and(|mat| mat.params.opacity != opacity);
    if needs_update && let Some(mut mat) = materials.get_mut(&assets.material) {
        mat.params.opacity = opacity;
    }
}

/// Gives each model in the world a shadow, once the model has loaded.
fn spawn_blob_shadows(
    mut commands: Commands,
    conn: Option<Res<Connection>>,
    assets: Res<BlobShadowAssets>,
    mdls: Res<Assets<Mdl>>,
    models: Query<(Entity, &CalculatedMdlSettings), (Without<BlobShadows>, Without<NoBlobShadow>)>,
    ancestors: Query<&ChildOf>,
    view_models: Query<(), With<ViewModel>>,
) {
    let Some(worldspawn) =
        conn.as_ref().and_then(|conn| conn.client_state.as_ref()).map(|state| state.worldspawn)
    else {
        return;
    };

    for (model, settings) in &models {
        let Some(mdl) = mdls.get(settings.mdl()) else { continue };

        let is_view_model =
            ancestors.iter_ancestors(model).any(|ancestor| view_models.contains(ancestor));
        if is_view_model || mdl.fullbright_fraction() > MAX_FULLBRIGHT_FRACTION {
            commands.entity(model).insert(NoBlobShadow);
            continue;
        }

        // The shadow is placed in Quake space by `place_blob_shadows`, so it lives under the
        // worldspawn rather than under the model (which may be rotated and scaled).
        commands.spawn((
            Name::new("Blob Shadow"),
            BlobShadowOf(model),
            ChildOf(worldspawn),
            Mesh3d(assets.mesh.clone()),
            MeshMaterial3d(assets.material.clone()),
            Transform::default(),
            Visibility::Hidden,
        ));
    }
}

/// Where a model's shadow box goes, in Quake space.
///
/// `quake_from_model` maps the model's mesh space (its root entity's local space) to Quake space,
/// and `min`/`max` are the bounds of its current frame in mesh space.
fn shadow_transform(quake_from_model: Affine3A, min: Vec3, max: Vec3) -> Transform {
    let corners = [
        Vec3::new(min.x, min.y, min.z),
        Vec3::new(max.x, min.y, min.z),
        Vec3::new(min.x, max.y, min.z),
        Vec3::new(max.x, max.y, min.z),
        Vec3::new(min.x, min.y, max.z),
        Vec3::new(max.x, min.y, max.z),
        Vec3::new(min.x, max.y, max.z),
        Vec3::new(max.x, max.y, max.z),
    ];
    let feet = corners
        .iter()
        .map(|&corner| quake_from_model.transform_point3(corner).z)
        .fold(f32::INFINITY, f32::min);
    let centre = quake_from_model.transform_point3((min + max) / 2.);

    // The model's size along its own horizontal axes, so the shadow doesn't grow as it turns.
    let half_extents = (max - min) / 2.;
    let half_x = quake_from_model.matrix3.x_axis.length() * half_extents.x;
    let half_y = quake_from_model.matrix3.y_axis.length() * half_extents.y;
    let radius = (half_x + half_y) / 2. * RADIUS_SCALE;

    Transform {
        translation: Vec3::new(centre.x, centre.y, feet + SHADOW_LIFT - SHADOW_HEIGHT / 2.),
        rotation: Quat::IDENTITY,
        scale: Vec3::new(radius * 2., radius * 2., SHADOW_HEIGHT),
    }
}

/// Moves each shadow under its model. This runs after transform propagation so that the shadow
/// is under the model's position this frame, and writes the shadow's [`GlobalTransform`] itself.
fn place_blob_shadows(
    client: Single<(&Registry, &CvarCache<ShadowVars>), With<ClientRoot>>,
    mdls: Res<Assets<Mdl>>,
    models: Query<(&GlobalTransform, &CalculatedMdlSettings, &InheritedVisibility)>,
    parents: Query<&GlobalTransform, Without<BlobShadowOf>>,
    mut shadows: Query<
        (&BlobShadowOf, &ChildOf, &mut Transform, &mut GlobalTransform, &mut Visibility),
        Without<CalculatedMdlSettings>,
    >,
) {
    let enabled = shadow_vars(&client).is_some_and(|vars| vars.r_shadows != 0.);

    for (BlobShadowOf(model), ChildOf(parent), mut transform, mut global, mut visibility) in
        &mut shadows
    {
        // Disabled models (and their shadows' parents) aren't matched, so their shadows hide.
        let placed = enabled
            .then(|| models.get(*model).ok().zip(parents.get(*parent).ok()))
            .flatten()
            .filter(|((_, _, model_visibility), _)| model_visibility.get())
            .and_then(|((model_global, settings, _), parent_global)| {
                let mdl = mdls.get(settings.mdl())?;
                let (min, max) = mdl
                    .frames()
                    .get(settings.frame() as usize)
                    .map(|frame| (frame.min, frame.max))
                    .or_else(|| mdl.bounds())?;

                let quake_from_model = parent_global.affine().inverse() * model_global.affine();
                let local = shadow_transform(quake_from_model, min, max);
                Some((local, parent_global.mul_transform(local)))
            });

        let new_visibility = if let Some((local, new_global)) = placed {
            transform.set_if_neq(local);
            global.set_if_neq(new_global);
            Visibility::Inherited
        } else {
            Visibility::Hidden
        };
        visibility.set_if_neq(new_visibility);
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn shadow_is_under_the_feet() {
        // A 32x32x56 model standing with its origin 24 units above its feet, like a Quake monster.
        let min = Vec3::new(-16., -16., -24.);
        let max = Vec3::new(16., 16., 32.);
        let at = Vec3::new(100., 200., 300.);

        let shadow = shadow_transform(Affine3A::from_translation(at), min, max);

        let top = shadow.translation.z + shadow.scale.z / 2.;
        let bottom = shadow.translation.z - shadow.scale.z / 2.;
        assert_eq!(top, at.z - 24. + SHADOW_LIFT);
        assert_eq!(bottom, at.z - 24. - SHADOW_DROP);
        assert_eq!(shadow.translation.truncate(), at.truncate());
        assert_eq!(shadow.scale.x, 32. * RADIUS_SCALE);
        assert_eq!(shadow.rotation, Quat::IDENTITY);
    }

    #[test]
    fn shadow_size_does_not_change_as_the_model_turns() {
        let min = Vec3::new(-10., -20., 0.);
        let max = Vec3::new(10., 20., 50.);

        let facing = shadow_transform(Affine3A::IDENTITY, min, max);
        let turned = shadow_transform(Affine3A::from_rotation_z(1.), min, max);

        assert!((facing.scale - turned.scale).abs().max_element() < 1e-4);
    }

    #[test]
    fn shadow_follows_mesh_scale_and_offset() {
        // MDL meshes are stored as bytes, scaled and offset into model space by the root entity.
        let quake_from_model = Affine3A::from_scale_rotation_translation(
            Vec3::new(0.5, -0.5, 0.25),
            Quat::IDENTITY,
            Vec3::new(-32., 32., -24.),
        );
        let min = Vec3::ZERO;
        let max = Vec3::splat(128.);

        let shadow = shadow_transform(quake_from_model, min, max);

        // The model spans -32..32 in X and Y, and -24..8 in Z.
        let top = shadow.translation.z + shadow.scale.z / 2.;
        assert_eq!(top, -24. + SHADOW_LIFT);
        assert_eq!(shadow.translation.truncate(), Vec2::ZERO);
        assert_eq!(shadow.scale.x, 64. * RADIUS_SCALE);
    }
}
