#[cfg(all(feature = "tracing-disabled", feature = "trace"))]
compile_error!("`tracing-disabled` turns off every span, so it can't be used with `trace`");

pub mod app;
pub mod client;
pub mod common;
pub mod headless;
pub mod listen;
pub mod server;
