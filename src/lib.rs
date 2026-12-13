#[cfg(all(feature = "tracing-disabled", feature = "trace"))]
compile_error!("`tracing-disabled` turns off every span, so it can't be used with `trace`");

pub use seismon_client as client;
pub use seismon_core as common;
pub use seismon_physics as physics;
pub use seismon_qc as qc;
pub use seismon_server as server;

pub mod app;
pub mod headless;
pub mod listen;
