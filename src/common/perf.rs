//! Profiling instrumentation: spans and event counters.
//!
//! - [`perf_span!`](crate::perf_span) enters a `tracing` span when the `trace` feature is enabled,
//!   and compiles to nothing otherwise. Use it inside large systems, to split them up further than
//!   Bevy's per-system spans do. Keep span names stable, so traces of different commits can be
//!   compared.
//! - [`perf_count!`](crate::perf_count) adds to one of the [`counters`] when the `perf-counters`
//!   feature is enabled, and compiles to nothing otherwise. [`PerfCountersPlugin`] reports them as
//!   [`Diagnostic`]s, as the total for each frame.
//!
//! These are used by `seismon-bench`, which also reads the counters directly.

use std::sync::atomic::{AtomicU64, Ordering};

use bevy::{
    diagnostic::{Diagnostic, DiagnosticPath, Diagnostics, RegisterDiagnostic as _},
    prelude::*,
};

/// Enters a span until the end of the enclosing scope, if the `trace` feature is enabled.
///
/// Takes the same arguments as [`info_span!`]: `perf_span!("name")` or `perf_span!("name", field =
/// value)`. Fields are only evaluated if the feature is enabled.
#[macro_export]
macro_rules! perf_span {
    ($($args:tt)*) => {
        #[cfg(feature = "trace")]
        let _perf_span = ::bevy::log::info_span!($($args)*).entered();
    };
}

/// Like [`perf_span!`], but returns the entered span, to end it before the end of the scope with
/// [`drop`].
#[macro_export]
macro_rules! perf_enter {
    ($($args:tt)*) => {{
        #[cfg(feature = "trace")]
        let span = $crate::common::perf::PerfSpan(::bevy::log::info_span!($($args)*).entered());
        #[cfg(not(feature = "trace"))]
        let span = $crate::common::perf::PerfSpan();
        span
    }};
}

/// A span entered by [`perf_enter!`](crate::perf_enter), which ends when this is dropped.
#[must_use = "The span ends when this is dropped"]
pub struct PerfSpan(#[cfg(feature = "trace")] pub bevy::log::tracing::span::EnteredSpan);

/// The `tracing` target of [`perf_span_detailed!`] spans.
pub const DETAILED_SPANS_TARGET: &str = "seismon_detailed_spans";

/// Like [`perf_span!`], but for spans that are too frequent to always record (e.g. one per
/// QuakeC call or collision trace). These have their own target, [`DETAILED_SPANS_TARGET`], at the
/// `trace` level, so they're only recorded if the log filter asks for them (e.g.
/// `RUST_LOG=info,seismon_detailed_spans=trace`, or `--detailed-spans` in `seismon-bench`) without
/// also enabling `seismon`'s debug logging, which is expensive in hot loops.
#[macro_export]
macro_rules! perf_span_detailed {
    ($name:literal $(, $($fields:tt)*)?) => {
        #[cfg(feature = "trace")]
        let _perf_span = ::bevy::log::trace_span!(
            target: "seismon_detailed_spans",
            $name
            $(, $($fields)*)?
        )
        .entered();
    };
}

/// Adds `n` (default 1) to the counter `counters::NAME`, if the `perf-counters` feature is enabled.
#[macro_export]
macro_rules! perf_count {
    ($name:ident) => {
        $crate::perf_count!($name, 1)
    };
    ($name:ident, $n:expr) => {{
        #[cfg(feature = "perf-counters")]
        $crate::common::perf::counters::$name.add(($n) as u64);
    }};
}

/// A counter of events, summed over all threads.
pub struct PerfCounter {
    /// The name of the counter, which is also its diagnostic path after `seismon/`.
    pub name: &'static str,
    pub description: &'static str,
    value: AtomicU64,
}

impl PerfCounter {
    const fn new(name: &'static str, description: &'static str) -> Self {
        Self { name, description, value: AtomicU64::new(0) }
    }

    #[inline]
    pub fn add(&self, n: u64) {
        self.value.fetch_add(n, Ordering::Relaxed);
    }

    /// The current value of the counter, setting it to 0.
    pub fn take(&self) -> u64 {
        self.value.swap(0, Ordering::Relaxed)
    }

    /// The diagnostic path that [`PerfCountersPlugin`] reports this counter as.
    pub fn diagnostic_path(&self) -> DiagnosticPath {
        DiagnosticPath::from_components(["seismon", self.name])
    }
}

macro_rules! define_counters {
    ($($ident:ident => $name:literal, $description:literal;)*) => {
        /// The event counters. See [`perf_count!`](crate::perf_count).
        pub mod counters {
            use super::PerfCounter;

            $(
                #[doc = $description]
                pub static $ident: PerfCounter = PerfCounter::new($name, $description);
            )*

            /// Every counter.
            pub static ALL: &[&PerfCounter] = &[$(&$ident),*];
        }
    };
}

define_counters! {
    SERVER_TICKS => "server/ticks", "Server ticks run";
    SERVER_SNAPSHOTS => "server/snapshots", "Snapshots sent, one per client per snapshot tick";
    SERVER_SNAPSHOT_CMDS => "server/snapshot_cmds", "Structured commands in sent snapshots";
    SERVER_BASELINES => "server/baselines", "Entity baselines sent";
    SERVER_FAST_UPDATES => "server/fast_updates", "Entity updates sent";
    SERVER_BROADCAST_CMDS => "server/broadcast_cmds", "Broadcast commands copied into snapshots";
    SERVER_SOUNDS => "server/sounds", "Sounds copied into snapshots";
    SERVER_PAYLOAD_BYTES => "server/payload_bytes", "Bytes of encoded payloads (sv_skipprotocol 0 only)";
    SERVER_EDICT_SCANS => "server/edict_scans", "Full scans of the edict table";
    SERVER_PUSHERS => "server/pushers", "Pusher moves (doors, platforms)";
    SERVER_THINKS => "server/thinks", "Think functions run";
    CLIENT_MESSAGES => "client/messages", "Server messages received";
    CLIENT_SERVER_CMDS => "client/server_cmds", "Server commands decoded";
    CLIENT_CMD_CLONES => "client/cmd_clones", "Server commands cloned while handling them";
    CLIENT_ENTITY_UPDATES => "client/entity_updates", "Entity updates applied";
    CLIENT_ENTITY_UPDATES_UNCHANGED => "client/entity_updates_unchanged", "Entity updates applied that didn't change the entity's state";
    CLIENT_UPDATE_BATCHES => "client/update_batches", "Batches of entity updates applied";
    CLIENT_DEAD_ENTITY_SCANS => "client/dead_entity_scans", "Scans for entities not in the last snapshot";
    CLIENT_CSQC_NODES => "client/csqc_nodes_spawned", "CSQC 2D draw nodes spawned";
    CLIENT_UI_NODES => "client/ui_nodes_spawned", "UI nodes spawned, including each glyph of text";
    CLIENT_SOUND_ENTITIES => "client/sound_entities_spawned", "Sound entities spawned";
    CLIENT_PARTICLE_EFFECTS => "client/particle_effects_spawned", "Particle effect entities spawned";
    QC_CALLS => "qc/calls", "Calls into QuakeC (or another script) from the engine";
    QC_FIELD_GETS => "qc/field_gets", "Entity field and global reads by scripts";
    QC_FIELD_SETS => "qc/field_sets", "Entity field and global writes by scripts";
    QC_FIND_SCANS => "qc/find_scans", "Scans of every entity by `find`-style builtins";
    COLLISION_TRACES => "collision/traces", "Traces through the world and entities";
}

/// Takes the value of every counter, setting them to 0.
pub fn take_all() -> impl Iterator<Item = (&'static str, u64)> {
    counters::ALL.iter().map(|counter| (counter.name, counter.take()))
}

/// Whether the counters are compiled in.
pub const COUNTERS_ENABLED: bool = cfg!(feature = "perf-counters");

/// Reports each counter as a [`Diagnostic`] (`seismon/<name>`), with one measurement per frame.
///
/// The counters are reset every frame, so nothing else should take them while this is added.
pub struct PerfCountersPlugin;

impl Plugin for PerfCountersPlugin {
    fn build(&self, app: &mut App) {
        for counter in counters::ALL {
            app.register_diagnostic(Diagnostic::new(counter.diagnostic_path()));
        }
        app.add_systems(Last, report_counters);

        #[cfg(feature = "perf-counters")]
        app.add_observer(|_: On<Add<Node>>| crate::perf_count!(CLIENT_UI_NODES));
    }
}

pub fn report_counters(mut diagnostics: Diagnostics, mut paths: Local<Vec<DiagnosticPath>>) {
    if paths.is_empty() {
        *paths = counters::ALL.iter().map(|counter| counter.diagnostic_path()).collect();
    }

    for (counter, path) in counters::ALL.iter().zip(&*paths) {
        let value = counter.take();
        diagnostics.add_measurement(path, || value as f64);
    }
}
