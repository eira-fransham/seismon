//! The parts of Seismon shared by the client and the server: the console, networking, maths and
//! profiling. QuakeC support is in `seismon_qc`.

pub mod console;
pub mod math;
pub mod net;
pub mod perf;
pub mod save;
pub mod shared_asset;
pub mod utils;

use bevy::prelude::*;

#[derive(Component, Default, Copy, Clone, Reflect)]
pub struct Template;

pub fn default_base_dir() -> std::path::PathBuf {
    match std::env::current_dir() {
        Ok(cwd) => cwd,
        Err(e) => {
            error!("cannot access current directory: {}", e);
            std::process::exit(1);
        }
    }
}
