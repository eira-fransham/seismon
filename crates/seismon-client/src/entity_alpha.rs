//! Per-entity translucency.
//!
//! Materials are shared by every entity that uses a texture or skin, so the meshes of a
//! translucent entity get blended copies ("variants") of their materials instead. Variants are
//! cached by source material and alpha, so entities with the same alpha share them.

use core::marker::PhantomData;

use bevy::{
    ecs::{
        entity::EntityHashSet,
        system::{StaticSystemParam, SystemParam, SystemParamItem},
    },
    platform::collections::{HashMap, HashSet},
    prelude::*,
    render::storage::ShaderBuffer,
};
use bevy_mod_mdl::{VatFadingFrom, VatStandardMaterial};
use seismon_bsp::{bevy_materialize, special_textures::LiquidMaterial};

use seismon_core::net::alpha_to_byte;

/// The alpha of a translucent entity: 1 is fully transparent and 254
/// almost opaque. Opaque entities don't have this component.
#[derive(Component, Clone, Copy, PartialEq, Eq, Hash, Debug)]
pub struct EntityAlpha(u8);

impl EntityAlpha {
    /// The component for an entity with this alpha, or `None` if the entity is opaque.
    pub fn new(alpha: f32) -> Option<Self> {
        match alpha_to_byte(alpha) {
            255 => None,
            byte => Some(Self(byte)),
        }
    }

    pub fn alpha(self) -> f32 {
        (self.0 - 1) as f32 / 254.
    }
}

/// A material that can be given a blended copy for translucent entities.
pub trait TranslucentMaterial: Material + Clone {
    /// What [`translucent_copy`](Self::translucent_copy) needs to make a copy.
    type CopyParam: SystemParam + 'static;

    /// Makes a blended copy of `self` with the given alpha.
    fn translucent_copy(
        &self,
        alpha: f32,
        param: &mut SystemParamItem<'_, '_, Self::CopyParam>,
    ) -> Self;

    /// Brings `copy`, made by [`translucent_copy`](Self::translucent_copy), up to date after
    /// `self` changed.
    fn update_translucent_copy(&self, copy: &mut Self, alpha: f32);
}

/// A component that stands in for a mesh's `MeshMaterial3d<M>` while something else has taken
/// it off the mesh for a while, holding the material the mesh goes back to.
///
/// The material of such a mesh is read from here, and replaced by inserting a new
/// `MeshMaterial3d<M>`, which the owner of the component is expected to take in its place.
pub trait ProxiedMaterial<M: Asset>: Component {
    /// The material the mesh goes back to.
    fn material(&self) -> &Handle<M>;
}

/// [`ProxiedMaterial`] implementation for materials which are _not_ proxied. It can't be
/// constructed and only exists as a type-level marker.
#[derive(Component)]
pub struct NotProxied<T: Asset>(!, PhantomData<fn() -> T>);

impl<T: Asset> ProxiedMaterial<T> for NotProxied<T> {
    fn material(&self) -> &Handle<T> {
        unreachable!("`NotProxied<T>` is unconstructable")
    }
}

/// While a VAT mesh fades, `bevy_open_vat` draws it with a blend material made from its own.
impl ProxiedMaterial<VatStandardMaterial> for VatFadingFrom {
    fn material(&self) -> &Handle<VatStandardMaterial> {
        VatFadingFrom::material(self)
    }
}

fn make_translucent(material: &mut StandardMaterial, alpha: f32) {
    // Alpha-tested (`{`) textures are fully transparent where they were cut out, so blending
    // keeps them cut out.
    material.alpha_mode = AlphaMode::Blend;
    // Multiplied, so that liquids keep their `water_alpha`.
    material.base_color.set_alpha(material.base_color.alpha() * alpha);
}

impl TranslucentMaterial for StandardMaterial {
    type CopyParam = ();

    fn translucent_copy(&self, alpha: f32, (): &mut ()) -> Self {
        let mut copy = self.clone();
        make_translucent(&mut copy, alpha);
        copy
    }

    fn update_translucent_copy(&self, copy: &mut Self, alpha: f32) {
        *copy = self.translucent_copy(alpha, &mut ());
    }
}

impl TranslucentMaterial for LiquidMaterial {
    type CopyParam = ();

    fn translucent_copy(&self, alpha: f32, (): &mut ()) -> Self {
        let mut copy = self.clone();
        make_translucent(&mut copy.base, alpha);
        copy
    }

    fn update_translucent_copy(&self, copy: &mut Self, alpha: f32) {
        *copy = self.translucent_copy(alpha, &mut ());
    }
}

impl TranslucentMaterial for VatStandardMaterial {
    type CopyParam = ResMut<'static, Assets<ShaderBuffer>>;

    fn translucent_copy(&self, alpha: f32, buffers: &mut ResMut<'_, Assets<ShaderBuffer>>) -> Self {
        let mut copy = bevy_mod_mdl::copy_vat_material(self, buffers);
        make_translucent(&mut copy.base, alpha);
        copy
    }

    fn update_translucent_copy(&self, copy: &mut Self, alpha: f32) {
        // The copy keeps its own instance buffers.
        let instance = copy.extension.instance.clone();
        *copy = self.clone();
        copy.extension.instance = instance;
        make_translucent(&mut copy.base, alpha);
    }
}

/// The blended variants of materials of type `M`.
#[derive(Resource)]
pub struct TranslucentVariants<M: Asset> {
    variants: HashMap<(AssetId<M>, EntityAlpha), Handle<M>>,
    /// Variant -> the source material and alpha it was made from.
    derived: HashMap<AssetId<M>, (AssetId<M>, EntityAlpha)>,
}

impl<M: Asset> Default for TranslucentVariants<M> {
    fn default() -> Self {
        Self { variants: default(), derived: default() }
    }
}

impl<M: TranslucentMaterial> TranslucentVariants<M> {
    /// The variant of `source` with the given alpha, made if it doesn't exist yet. `None` if
    /// `source` isn't loaded.
    fn get_or_insert(
        &mut self,
        source: &Handle<M>,
        alpha: EntityAlpha,
        materials: &mut Assets<M>,
        param: &mut SystemParamItem<'_, '_, M::CopyParam>,
    ) -> Option<Handle<M>> {
        let key = (source.id(), alpha);
        if let Some(variant) = self.variants.get(&key) {
            return Some(variant.clone());
        }

        let variant = materials.get(source)?.translucent_copy(alpha.alpha(), param);
        let variant = materials.add(variant);
        self.variants.insert(key, variant.clone());
        self.derived.insert(variant.id(), key);
        Some(variant)
    }

    fn is_variant(&self, id: AssetId<M>) -> bool {
        self.derived.contains_key(&id)
    }

    /// Drops the variants not in `used`. Their assets are freed once no mesh uses them.
    fn retain(&mut self, used: &HashSet<AssetId<M>>) {
        self.variants.retain(|_, variant| used.contains(&variant.id()));
        self.derived.retain(|variant, _| used.contains(variant));
    }
}

/// The material a mesh would have if its entity were opaque, while it has a blended variant.
#[derive(Component)]
pub struct TranslucentSource<M: Asset>(Handle<M>);

/// Keeps variants in step with their source materials, which can change after loading (e.g. MDL
/// interpolation being toggled, or animated textures).
pub fn update_translucent_variants<M: TranslucentMaterial>(
    mut events: MessageReader<AssetEvent<M>>,
    variants: Res<TranslucentVariants<M>>,
    mut materials: ResMut<Assets<M>>,
) {
    if variants.variants.is_empty() {
        events.clear();
        return;
    }

    for event in events.read() {
        let AssetEvent::Modified { id } = *event else { continue };
        if variants.is_variant(id) {
            continue;
        }

        let Some(source) = materials.get(id).cloned() else { continue };
        for (&(_, alpha), variant) in variants.variants.iter().filter(|((src, _), _)| *src == id) {
            if let Some(mut copy) = materials.get_mut(variant) {
                source.update_translucent_copy(&mut copy, alpha.alpha());
            }
        }
    }
}

/// Gives the meshes of translucent entities blended variants of their materials, and gives them
/// back their own materials when the entity becomes opaque again.
///
/// Meshes are re-checked whenever their material is replaced (e.g. a new skin), as the new
/// material is a shared, opaque one.
///
/// A mesh whose material is proxied via a different material (currently only applies to a VAT mesh
/// in the process of animation blending) is given its new material by inserting it, for the owner
/// of `S` to take in place of the one it holds.
#[expect(clippy::too_many_arguments, reason = "Bevy system")]
#[expect(clippy::type_complexity, reason = "`meshes` is a ParamSet")]
pub fn apply_entity_alpha<M: TranslucentMaterial, S: ProxiedMaterial<M>>(
    mut commands: Commands,
    mut variants: ResMut<TranslucentVariants<M>>,
    mut materials: ResMut<Assets<M>>,
    mut param: StaticSystemParam<M::CopyParam>,
    changed_alpha: Query<Entity, Changed<EntityAlpha>>,
    mut removed_alpha: RemovedComponents<EntityAlpha>,
    children: Query<&Children>,
    parents: Query<&ChildOf>,
    alphas: Query<&EntityAlpha>,
    mut meshes: ParamSet<(
        Query<Entity, Changed<MeshMaterial3d<M>>>,
        Query<(Option<&mut MeshMaterial3d<M>>, Option<&S>, Option<&TranslucentSource<M>>)>,
    )>,
) {
    let mut dirty = EntityHashSet::default();
    for root in changed_alpha.iter().chain(removed_alpha.read()) {
        dirty.extend(children.iter_descendants(root));
    }
    dirty.extend(&meshes.p0());

    let mut meshes = meshes.p1();
    let mut swapped = false;
    // Inserted by commands, so not on their meshes yet.
    let mut inserted = Vec::new();
    for mesh in dirty {
        let Ok((material, material_proxy, source)) = meshes.get_mut(mesh) else { continue };
        let current = match (&material, material_proxy) {
            (Some(material), _) => material.0.clone(),
            (None, Some(material_proxy)) => material_proxy.material().clone(),
            (None, None) => continue,
        };
        let alpha = parents.iter_ancestors(mesh).find_map(|ancestor| alphas.get(ancestor).ok());

        let original = if variants.is_variant(current.id()) {
            let Some(source) = source else {
                error!("Mesh {mesh} has a translucent material but no source material");
                continue;
            };
            source.0.clone()
        } else {
            current.clone()
        };
        let new = match alpha {
            Some(&alpha) => variants.get_or_insert(&original, alpha, &mut materials, &mut param),
            None => Some(original.clone()),
        };
        let Some(new) = new else { continue };

        if new != current {
            match material {
                Some(mut material) => material.0 = new,
                None => {
                    inserted.push(new.id());
                    commands.entity(mesh).insert(MeshMaterial3d(new));
                }
            }
            swapped = true;
        }

        match alpha {
            Some(_) if source.is_none_or(|source| source.0 != original) => {
                commands.entity(mesh).insert(TranslucentSource(original));
            }
            None if source.is_some() => {
                commands.entity(mesh).remove::<TranslucentSource<M>>();
            }
            _ => {}
        }
    }

    if swapped {
        // A proxied variant is still in use, as the mesh goes back to it.
        let used = meshes
            .iter()
            .filter_map(|(material, material_proxy, _)| {
                material
                    .map(|material| material.0.id())
                    .or(material_proxy.map(|s| s.material().id()))
            })
            .chain(inserted)
            .filter(|&id| variants.is_variant(id))
            .collect();
        variants.retain(&used);
    }
}

fn add_translucent_material<M: TranslucentMaterial, S: ProxiedMaterial<M>>(app: &mut App) {
    app.init_resource::<TranslucentVariants<M>>().add_systems(
        PreUpdate,
        (update_translucent_variants::<M>, apply_entity_alpha::<M, S>)
            .chain()
            // `bevy_materialize` inserts the materials of new meshes there.
            .after(bevy_materialize::insert_generic_materials),
    );
}

pub struct EntityAlphaPlugin;

impl Plugin for EntityAlphaPlugin {
    fn build(&self, app: &mut App) {
        add_translucent_material::<StandardMaterial, NotProxied<_>>(app);
        add_translucent_material::<LiquidMaterial, NotProxied<_>>(app);
        // Runs before `VatSystems`, so a fading mesh's new material shows this frame.
        add_translucent_material::<VatStandardMaterial, VatFadingFrom>(app);
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// Stands in for `VatFadingFrom`, which only `bevy_open_vat` can insert.
    #[derive(Component)]
    struct TestMaterialProxy(Handle<StandardMaterial>);

    impl ProxiedMaterial<StandardMaterial> for TestMaterialProxy {
        fn material(&self) -> &Handle<StandardMaterial> {
            &self.0
        }
    }

    /// What `bevy_open_vat` does as a mesh starts fading.
    fn apply_proxy_material(app: &mut App, mesh: Entity) {
        let material = material_of(app, mesh);
        app.world_mut()
            .entity_mut(mesh)
            .remove::<MeshMaterial3d<StandardMaterial>>()
            .insert(TestMaterialProxy(material));
    }

    fn alpha(alpha: f32) -> EntityAlpha {
        EntityAlpha::new(alpha).unwrap()
    }

    #[test]
    fn opaque_has_no_component() {
        assert_eq!(EntityAlpha::new(1.), None);
        assert_eq!(EntityAlpha::new(0.), Some(EntityAlpha(1)));
        assert!((alpha(0.25).alpha() - 0.25).abs() < 0.01);
    }

    #[test]
    fn variants_are_cached() {
        let mut materials = Assets::<StandardMaterial>::default();
        let source = materials.add(StandardMaterial::default());
        let mut variants = TranslucentVariants::<StandardMaterial>::default();

        let a = variants.get_or_insert(&source, alpha(0.25), &mut materials, &mut ()).unwrap();
        let b = variants.get_or_insert(&source, alpha(0.25), &mut materials, &mut ()).unwrap();
        let c = variants.get_or_insert(&source, alpha(0.5), &mut materials, &mut ()).unwrap();
        assert_eq!(a, b);
        assert_ne!(a, c);
        assert!(variants.is_variant(a.id()));
        assert!(!variants.is_variant(source.id()));

        let variant = materials.get(&a).unwrap();
        assert!(matches!(variant.alpha_mode, AlphaMode::Blend));
        assert!((variant.base_color.alpha() - 0.25).abs() < 0.01);
        assert!(matches!(materials.get(&source).unwrap().alpha_mode, AlphaMode::Opaque));
    }

    fn app() -> App {
        let mut app = App::new();
        app.add_plugins((MinimalPlugins, AssetPlugin::default()))
            .init_asset::<StandardMaterial>()
            .init_resource::<TranslucentVariants<StandardMaterial>>()
            .add_systems(
                Update,
                (
                    update_translucent_variants::<StandardMaterial>,
                    apply_entity_alpha::<StandardMaterial, TestMaterialProxy>,
                )
                    .chain(),
            );
        app
    }

    fn material_of(app: &App, mesh: Entity) -> Handle<StandardMaterial> {
        app.world().get::<MeshMaterial3d<StandardMaterial>>(mesh).unwrap().0.clone()
    }

    #[test]
    fn meshes_of_translucent_entities_get_variants() {
        let mut app = app();
        let source = app
            .world_mut()
            .resource_mut::<Assets<StandardMaterial>>()
            .add(StandardMaterial { base_color: Color::WHITE, ..default() });
        let root = app.world_mut().spawn(alpha(0.25)).id();
        let mesh = app.world_mut().spawn((MeshMaterial3d(source.clone()), ChildOf(root))).id();

        app.update();
        let variant = material_of(&app, mesh);
        assert_ne!(variant, source);
        let materials = app.world().resource::<Assets<StandardMaterial>>();
        assert!(matches!(materials.get(&variant).unwrap().alpha_mode, AlphaMode::Blend));

        // A changed source material updates its variant.
        app.world_mut()
            .resource_mut::<Assets<StandardMaterial>>()
            .get_mut(&source)
            .unwrap()
            .base_color = Color::BLACK;
        // Asset events are sent in `PostUpdate`, so the variant catches up a frame later.
        app.update();
        app.update();
        let materials = app.world().resource::<Assets<StandardMaterial>>();
        assert_eq!(materials.get(&variant).unwrap().base_color.to_srgba().red, 0.);

        // A new alpha swaps to another variant of the same source.
        app.world_mut().entity_mut(root).insert(alpha(0.5));
        app.update();
        let half = material_of(&app, mesh);
        assert_ne!(half, variant);
        assert_ne!(half, source);
        assert!(
            !app.world()
                .resource::<TranslucentVariants<StandardMaterial>>()
                .is_variant(variant.id())
        );

        // Becoming opaque restores the source.
        app.world_mut().entity_mut(root).remove::<EntityAlpha>();
        app.update();
        assert_eq!(material_of(&app, mesh), source);
        assert!(app.world().get::<TranslucentSource<StandardMaterial>>(mesh).is_none());
    }

    #[test]
    fn replaced_materials_get_variants() {
        let mut app = app();
        let mut materials = app.world_mut().resource_mut::<Assets<StandardMaterial>>();
        let first = materials.add(StandardMaterial::default());
        let second = materials.add(StandardMaterial::default());
        let root = app.world_mut().spawn(alpha(0.25)).id();
        let mesh = app.world_mut().spawn((MeshMaterial3d(first.clone()), ChildOf(root))).id();
        app.update();

        // E.g. a new skin, which `bevy_materialize` applies by inserting the opaque material.
        app.world_mut().entity_mut(mesh).insert(MeshMaterial3d(second.clone()));
        app.update();
        let variant = material_of(&app, mesh);
        let variants = app.world().resource::<TranslucentVariants<StandardMaterial>>();
        assert_eq!(variants.derived.get(&variant.id()).map(|(src, _)| *src), Some(second.id()));
        assert_eq!(app.world().get::<TranslucentSource<StandardMaterial>>(mesh).unwrap().0, second);
    }

    #[test]
    fn meshes_with_proxied_materials_get_variants() {
        let mut app = app();
        let source = app
            .world_mut()
            .resource_mut::<Assets<StandardMaterial>>()
            .add(StandardMaterial::default());
        let root = app.world_mut().spawn(alpha(0.25)).id();
        let mesh = app.world_mut().spawn((MeshMaterial3d(source.clone()), ChildOf(root))).id();
        // Another entity, whose alpha changes swap variants (and so drop unused ones).
        let other_root = app.world_mut().spawn(alpha(0.75)).id();
        let other =
            app.world_mut().spawn((MeshMaterial3d(source.clone()), ChildOf(other_root))).id();
        app.update();
        let quarter = material_of(&app, mesh);
        apply_proxy_material(&mut app, mesh);

        // The swapped-out variant is still in use, so it isn't dropped.
        app.world_mut().entity_mut(other_root).insert(alpha(0.5));
        app.update();
        assert_ne!(material_of(&app, other), source);
        let variants = app.world().resource::<TranslucentVariants<StandardMaterial>>();
        assert!(variants.is_variant(quarter.id()));

        // A new alpha is inserted as the mesh's material, for the owner of the swapped-out one
        // to take, and is made from the source, not from the variant.
        app.world_mut().entity_mut(root).insert(alpha(0.5));
        app.update();
        let half = material_of(&app, mesh);
        assert_ne!(half, quarter);
        let variants = app.world().resource::<TranslucentVariants<StandardMaterial>>();
        assert_eq!(variants.derived.get(&half.id()).map(|(src, _)| *src), Some(source.id()));
        assert!(variants.is_variant(half.id()), "kept although only inserted by a command");
        assert_eq!(app.world().get::<TranslucentSource<StandardMaterial>>(mesh).unwrap().0, source);

        // Becoming opaque while swapped out inserts the source.
        apply_proxy_material(&mut app, mesh);
        app.world_mut().entity_mut(root).remove::<EntityAlpha>();
        app.update();
        assert_eq!(material_of(&app, mesh), source);
        assert!(app.world().get::<TranslucentSource<StandardMaterial>>(mesh).is_none());
    }
}
