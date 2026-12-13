//! Profiling instrumentation: spans and event counters.
//!
//! - [`perf_span!`](crate::perf_span) enters a `tracing` span when the `trace` feature is enabled,
//!   and compiles to nothing otherwise. Use it inside large systems, to split them up further than
//!   Bevy's per-system spans do. Keep span names stable, so traces of different commits can be
//!   compared.
//! - [`perf_count!`](crate::perf_count) adds to a [`PerfCounter`] when the `perf-counters` feature
//!   is enabled, and compiles to nothing otherwise. Each crate defines the counters it adds to
//!   with [`perf_counters!`](crate::perf_counters), conventionally in a `counters` module.
//!   [`PerfCountersPlugin`] reports every counter (see [`all`]) as a [`Diagnostic`], as the total
//!   for each frame.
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
        let span = $crate::perf::PerfSpan(::bevy::log::info_span!($($args)*).entered());
        #[cfg(not(feature = "trace"))]
        let span = $crate::perf::PerfSpan();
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

/// Adds `n` (default 1) to a [`PerfCounter`] (e.g. `perf_count!(counters::TICKS)`), if the
/// `perf-counters` feature is enabled.
#[macro_export]
macro_rules! perf_count {
    ($counter:path) => {
        $crate::perf_count!($counter, 1)
    };
    ($counter:path, $n:expr) => {{
        #[cfg(feature = "perf-counters")]
        $counter.add(($n) as u64);
    }};
}

/// Defines [`PerfCounter`] statics, and registers them in [`all`] if the `perf-counters` feature
/// is enabled (in the calling crate, which forwards it to `seismon-core`):
///
/// ```ignore
/// pub mod counters {
///     seismon_core::perf_counters! {
///         TICKS => "server/ticks", "Server ticks run";
///     }
/// }
/// ```
///
/// The name is the counter's diagnostic path after `seismon/`, and must be unique.
#[macro_export]
macro_rules! perf_counters {
    ($($ident:ident => $name:literal, $description:literal;)*) => {
        $(
            #[doc = $description]
            pub static $ident: $crate::perf::PerfCounter =
                $crate::perf::PerfCounter::new($name, $description);

            #[cfg(feature = "perf-counters")]
            $crate::perf::inventory::submit!($crate::perf::CounterRegistration(&$ident));
        )*
    };
}

#[cfg(feature = "perf-counters")]
#[doc(hidden)]
pub use inventory;

/// A counter of events, summed over all threads.
pub struct PerfCounter {
    /// The name of the counter, which is also its diagnostic path after `seismon/`.
    pub name: &'static str,
    pub description: &'static str,
    value: AtomicU64,
}

impl PerfCounter {
    /// A counter at 0. Use [`perf_counters!`](crate::perf_counters) to define counters, which
    /// also registers them.
    pub const fn new(name: &'static str, description: &'static str) -> Self {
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

/// A counter registered by [`perf_counters!`](crate::perf_counters).
#[doc(hidden)]
pub struct CounterRegistration(pub &'static PerfCounter);

#[cfg(feature = "perf-counters")]
inventory::collect!(CounterRegistration);

/// Every registered counter, sorted by name. Empty if the `perf-counters` feature is disabled.
pub fn all() -> &'static [&'static PerfCounter] {
    #[cfg(feature = "perf-counters")]
    {
        static ALL: std::sync::LazyLock<Vec<&'static PerfCounter>> =
            std::sync::LazyLock::new(|| {
                let mut all = inventory::iter::<CounterRegistration>
                    .into_iter()
                    .map(|registration| registration.0)
                    .collect::<Vec<_>>();
                all.sort_by_key(|counter| counter.name);
                debug_assert!(
                    all.windows(2).all(|pair| pair[0].name != pair[1].name),
                    "two perf counters have the same name"
                );
                all
            });
        &ALL
    }
    #[cfg(not(feature = "perf-counters"))]
    {
        &[]
    }
}

/// Takes the value of every counter, setting them to 0.
pub fn take_all() -> impl Iterator<Item = (&'static str, u64)> {
    all().iter().map(|counter| (counter.name, counter.take()))
}

/// Whether the counters are compiled in.
pub const COUNTERS_ENABLED: bool = cfg!(feature = "perf-counters");

/// Reports each counter as a [`Diagnostic`] (`seismon/<name>`), with one measurement per frame.
///
/// The counters are reset every frame, so nothing else should take them while this is added.
pub struct PerfCountersPlugin;

impl Plugin for PerfCountersPlugin {
    fn build(&self, app: &mut App) {
        for counter in all() {
            app.register_diagnostic(Diagnostic::new(counter.diagnostic_path()));
        }
        app.add_systems(Last, report_counters);
    }
}

pub fn report_counters(mut diagnostics: Diagnostics, mut paths: Local<Vec<DiagnosticPath>>) {
    if paths.is_empty() {
        *paths = all().iter().map(|counter| counter.diagnostic_path()).collect();
    }

    for (counter, path) in all().iter().zip(&*paths) {
        let value = counter.take();
        diagnostics.add_measurement(path, || value as f64);
    }
}

#[cfg(all(test, feature = "perf-counters"))]
mod tests {
    use super::*;

    crate::perf_counters! {
        TEST_B => "test/b", "A test counter";
        TEST_A => "test/a", "Another test counter";
    }

    #[test]
    fn counters_are_registered_sorted_and_taken() {
        let names = all().iter().map(|counter| counter.name).collect::<Vec<_>>();
        assert!(names.is_sorted(), "{names:?}");
        assert!(names.contains(&"test/a") && names.contains(&"test/b"), "{names:?}");

        crate::perf_count!(TEST_A);
        crate::perf_count!(self::TEST_B, 3);
        let taken = take_all().filter(|(name, _)| name.starts_with("test/")).collect::<Vec<_>>();
        assert_eq!(taken, [("test/a", 1), ("test/b", 3)]);
        assert_eq!(TEST_A.take(), 0);
    }
}
