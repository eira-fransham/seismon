//! CSQC's lighting builtins: `lightstyle`, which sets the client's lightstyles (until the server
//! next sets the same style), and `getlight`, the light from the map's lightmaps at a point (see
//! [`crate::light`]).

use bevy::prelude::*;
use bevy_qcvm_scripting::{NamespaceBuilder, QcCall, QcOptional};

use crate::{Connection, light::light_point};
use seismon_qc::{
    stub::{S, Vec3Arg, string},
    with_vm_ctx,
};

pub fn register<N: 'static>(ns: &mut NamespaceBuilder<'_, N>) {
    ns.register(
        "lightstyle",
        |call: &mut QcCall, id: f32, pattern: S, rgb: QcOptional<Vec3Arg>| {
            if rgb.is_some_and(|rgb| Vec3::from(rgb) != Vec3::ONE) {
                warn_once!("lightstyle: coloured lightstyles aren't supported");
            }
            with_vm_ctx(call, |ctx| {
                if id < 0. {
                    return Ok(());
                }
                let source = string(&pattern).to_vec().into();
                if let Some(state) = ctx
                    .world
                    .get_resource_mut::<Connection>()
                    .and_then(|conn| conn.into_inner().client_state_mut())
                {
                    state.set_lightstyle(id as usize, source);
                }
                Ok(())
            })
        },
    )
    .register("getlight", |call: &mut QcCall, origin: Vec3Arg| {
        with_vm_ctx(call, |ctx| {
            let Some(handle) = super::super::map_handle(ctx.world) else {
                return Ok(Vec3::ZERO.to_array());
            };
            let Some(state) =
                ctx.world.get_resource::<Connection>().and_then(Connection::client_state)
            else {
                return Ok(Vec3::ZERO.to_array());
            };
            let Some(bsp) = ctx.world.resource::<Assets<seismon_bsp::bsp::Bsp>>().get(&handle)
            else {
                return Ok(Vec3::ZERO.to_array());
            };
            let time = ctx.world.resource::<Time<Virtual>>().elapsed_secs_f64();
            let light = light_point(&bsp.data, origin.into(), |style| {
                state.lightstyle_value(style.0 as usize, time)
            });
            Ok(light.to_array())
        })
    });
}
