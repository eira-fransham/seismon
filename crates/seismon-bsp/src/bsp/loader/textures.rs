use bsp::*;
use loader::BspLoadCtx;
use wgpu_types::{Extent3d, TextureDimension, TextureFormat};

use crate::*;

pub struct EmbeddedTextures {
    pub images: HashMap<String, (Image, Handle<Image>)>,
    pub textures: HashMap<String, BspEmbeddedTexture>,
}

/// The images of an embedded texture with fullbright texels, split into its lit and fullbright
/// parts (see [`bevy_mod_mdl::PaletteLayers`]). Ordinary and animated surfaces use these; liquids
/// and sky use the unsplit image.
pub struct FullbrightImages {
    /// The texture with its fullbright texels black.
    pub base: Handle<Image>,
    /// Only the fullbright texels, for [`bevy_mod_mdl::apply_fullbrights`].
    pub glow: Handle<Image>,
}

/// Splits a texture into its lit and fullbright parts, or returns `None` if it has no fullbright
/// texels.
///
/// Only the Quake palette has fullbright colors, so textures with their `own_palette` (e.g. in
/// BSP30) aren't split. Index 255 of a `cutout` texture is transparent, not fullbright.
#[cfg(feature = "client")]
fn split_fullbrights(
    indices: &[u8],
    width: u32,
    height: u32,
    palette: &Palette,
    own_palette: bool,
    cutout: bool,
) -> Option<bevy_mod_mdl::PaletteLayers> {
    if own_palette {
        return None;
    }

    let layers = bevy_mod_mdl::palette_layers(
        indices,
        width,
        height,
        palette,
        cutout.then_some(CUTOUT_INDEX),
    );
    layers.glow.is_some().then_some(layers)
}

/// The palette index of transparent texels in cutout (`{`) textures.
const CUTOUT_INDEX: u8 = 255;

fn is_cutout_texture(name: &str) -> bool {
    name.as_bytes()[0] == b'{'
}

impl EmbeddedTextures {
    pub async fn setup<'a, 'lc>(ctx: &mut BspLoadCtx<'a, 'lc>) -> anyhow::Result<Self> {
        let config = &ctx.loader.tb_server.config;

        // Have to clone `texture_palette` for the borrow checker. Can't figure out why.
        // Can't and_then because of the await.
        let palette = match &config.texture_palette {
            Some(palette_path) => {
                match ctx.load_context.read_asset_bytes(palette_path.clone()).await.ok() {
                    Some(bytes) => Palette::parse(&bytes)
                        .map_err(|err| anyhow!("Parsing palette file {palette_path:?}: {err}"))?,
                    None => QUAKE_PALETTE.clone(),
                }
            }
            None => QUAKE_PALETTE.clone(),
        };

        let images: HashMap<String, (Image, Handle<Image>)> = ctx
            .data
            .textures
            .iter()
            .flatten()
            .filter(|texture| texture.data.full.is_some())
            .map(|texture| {
                let Some(data) = &texture.data.full else { unreachable!() };
                let name = texture.header.name;

                let is_cutout_texture = is_cutout_texture(name.as_str());

                let palette = texture.data.palette.as_ref().unwrap_or(&palette);

                let image = Image::new(
                    Extent3d {
                        width: texture.header.width,
                        height: texture.header.height,
                        ..default()
                    },
                    TextureDimension::D2,
                    data.iter()
                        .copied()
                        .flat_map(|pixel| {
                            if config.embedded_texture_cutouts
                                && is_cutout_texture
                                && pixel == CUTOUT_INDEX
                            {
                                [0; 4]
                            } else {
                                let [r, g, b] = palette.colors[pixel as usize];
                                [r, g, b, 255]
                            }
                        })
                        .collect(),
                    TextureFormat::Rgba8UnormSrgb,
                    config.bsp_textures_asset_usages,
                );

                let image_handle =
                    ctx.load_context.get_label_handle(format!("{TEXTURE_PREFIX}{name}"));

                (name.as_str().to_string(), (image, image_handle))
            })
            .collect();

        #[cfg_attr(not(feature = "client"), allow(unused_mut))]
        let mut fullbrights: HashMap<String, FullbrightImages> = default();
        #[cfg(feature = "client")]
        for texture in ctx.data.textures.iter().flatten() {
            let Some(data) = &texture.data.full else {
                continue;
            };
            let name = texture.header.name.as_str();
            let Some(layers) = split_fullbrights(
                data,
                texture.header.width,
                texture.header.height,
                &palette,
                texture.data.palette.is_some(),
                config.embedded_texture_cutouts && is_cutout_texture(name),
            ) else {
                continue;
            };
            let Some(glow) = layers.glow else {
                continue;
            };

            let mut add = |suffix: &str, mut image: Image| {
                image.asset_usage = config.bsp_textures_asset_usages;
                ctx.load_context
                    .add_labeled_asset(format!("{TEXTURE_PREFIX}{name}_{suffix}"), image)
            };
            let base = add("base", layers.base);
            let glow = add("glow", glow);
            fullbrights.insert(name.to_string(), FullbrightImages { base, glow });
        }

        let mut textures: HashMap<String, BspEmbeddedTexture> =
            HashMap::with_capacity_and_hasher(images.len(), default());

        for (name, (image, image_handle)) in &images {
            #[cfg(feature = "client")]
            let is_cutout_texture = is_cutout_texture(name);

            let material = (config.load_embedded_texture)(EmbeddedTextureLoadView {
                parent_view: TextureLoadView {
                    name: name.as_str(),
                    tb_server: &ctx.loader.tb_server,
                    load_context: ctx.load_context,
                    asset_server: ctx.asset_server,
                    entities: ctx.entities,
                    #[cfg(feature = "client")]
                    alpha_mode: is_cutout_texture.then_some(AlphaMode::Mask(0.5)),
                    embedded_textures: Some(&images),
                },

                bsp_format: ctx.data.parse_ctx.format,
                image_handle,
                image,
                fullbright_textures: &fullbrights,
            })
            .await;

            textures
                .insert(name.clone(), BspEmbeddedTexture { image: image_handle.clone(), material });
        }

        Ok(Self { images, textures })
    }

    /// Loads the placeholder images, and returns the embedded textures.
    pub fn finalize(self, ctx: &mut BspLoadCtx) -> HashMap<String, BspEmbeddedTexture> {
        for (name, (image, _)) in self.images {
            ctx.load_context.add_labeled_asset(format!("{TEXTURE_PREFIX}{name}"), image);
        }

        self.textures
    }
}

#[cfg(all(test, feature = "client"))]
mod tests {
    use super::*;

    fn test_palette() -> Palette {
        Palette { colors: std::array::from_fn(|i| [i as u8; 3]) }
    }

    #[test]
    fn quake_texture_is_split() {
        let layers =
            split_fullbrights(&[10, 230], 2, 1, &test_palette(), false, false).expect("split");
        assert_eq!(layers.base.data.as_deref().unwrap(), &[10, 10, 10, 255, 0, 0, 0, 255]);
        assert_eq!(
            layers.glow.unwrap().data.as_deref().unwrap(),
            &[0, 0, 0, 255, 230, 230, 230, 255]
        );
    }

    #[test]
    fn own_palette_is_not_split() {
        assert!(split_fullbrights(&[10, 230], 2, 1, &test_palette(), true, false).is_none());
    }

    #[test]
    fn no_fullbrights_is_not_split() {
        assert!(split_fullbrights(&[10, 223], 2, 1, &test_palette(), false, false).is_none());
    }

    #[test]
    fn cutout_index_is_not_fullbright() {
        assert!(split_fullbrights(&[10, 255], 2, 1, &test_palette(), false, true).is_none());
        let layers =
            split_fullbrights(&[230, 255], 2, 1, &test_palette(), false, true).expect("split");
        assert_eq!(layers.base.data.as_deref().unwrap(), &[0, 0, 0, 255, 0, 0, 0, 0]);
        assert_eq!(
            layers.glow.unwrap().data.as_deref().unwrap(),
            &[230, 230, 230, 255, 0, 0, 0, 0]
        );
    }
}
