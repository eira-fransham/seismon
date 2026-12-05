// A soft blob shadow under a model, drawn as a box that darkens the surfaces inside it.
//
// The box is in Quake space (local +Z is up). Its top is slightly above the model's feet and it
// extends down from there, so floors under the model are darkened, fading out as they get further
// below the feet. Anything above the box (the model's own body) is left alone.

import bevy_pbr::render::{
    forward_io::VertexOutput,
    mesh_functions::{get_local_from_world, get_world_from_local},
    mesh_view_bindings::{fog, view},
    view_transformations::{frag_coord_to_ndc, position_ndc_to_world},
};

@if(DEPTH_PREPASS)
import bevy_pbr::prepass::utils::prepass_depth;

@if(DISTANCE_FOG)
import bevy_pbr::render::pbr_functions::apply_fog;

struct BlobShadowMaterial {
    // The darkness at the centre of the blob, from 0 to 1.
    opacity: f32,
    // The height of the model's feet in the box's local space (-0.5 is the bottom, 0.5 the top).
    feet_z: f32,
}

@group(constants::MATERIAL_BIND_GROUP) @binding(0) var<uniform> material: BlobShadowMaterial;

@if(DEPTH_PREPASS)
fn shadow(in: VertexOutput) -> vec4f {
    // The visible surface behind this fragment of the box.
    let depth = prepass_depth(in.position, 0u);
    let world_position = position_ndc_to_world(frag_coord_to_ndc(vec4(in.position.xy, depth, 1.0)));
    let local = (get_local_from_world(in.instance_index) * vec4(world_position, 1.0)).xyz;

    // Derivatives must be taken before any non-uniform control flow.
    let surface_normal = normalize(cross(dpdx(world_position), dpdy(world_position)));

    if any(abs(local) > vec3(0.5)) {
        return vec4(0.0);
    }

    // Soft circular falloff from the centre to the edge of the box.
    let radial = 1.0 - smoothstep(0.35, 1.0, length(local.xy) * 2.0);

    // Fades out as the surface gets further below the feet.
    let below = saturate((material.feet_z - local.z) / (material.feet_z + 0.5));
    let height = 1.0 - below * below;

    // Only darkens surfaces facing up or down, so walls inside the box don't get streaks.
    let world_up =
        normalize((get_world_from_local(in.instance_index) * vec4(0.0, 0.0, 1.0, 0.0)).xyz);
    let facing = smoothstep(0.4, 0.8, abs(dot(surface_normal, world_up)));

    let alpha = material.opacity * radial * height * facing;

    // Blending towards black darkens the surface. In fog, the fog in front of the surface
    // shouldn't be darkened, so blend towards the fog's contribution instead.
    var color = vec4(0.0, 0.0, 0.0, alpha);
@if(DISTANCE_FOG)
    color = apply_fog(fog, color, world_position, view.world_position, in.position.xy);
    return color;
}

// Without a depth prepass there's no surface to darken.
@if(!DEPTH_PREPASS)
fn shadow(in: VertexOutput) -> vec4f {
    return vec4(0.0);
}

@fragment
fn fragment(in: VertexOutput) -> @location(0) vec4f {
    return shadow(in);
}
