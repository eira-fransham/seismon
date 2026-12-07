//! Benchmark results: summary statistics, the JSON report format, and comparing reports.

use std::{collections::BTreeMap, path::Path};

use serde::{Deserialize, Serialize};

/// Summary statistics of a series of samples.
#[derive(Serialize, Deserialize, Debug, Clone, Default)]
pub struct Stats {
    pub count: usize,
    pub total: f64,
    pub mean: f64,
    pub min: f64,
    pub p50: f64,
    pub p95: f64,
    pub p99: f64,
    pub max: f64,
}

impl Stats {
    pub fn of(samples: &[f64]) -> Self {
        if samples.is_empty() {
            return Self::default();
        }

        let mut sorted = samples.to_vec();
        sorted.sort_by(f64::total_cmp);
        let percentile = |p: f64| {
            let index = ((sorted.len() - 1) as f64 * p).round() as usize;
            sorted[index]
        };
        let total = sorted.iter().sum::<f64>();

        Self {
            count: sorted.len(),
            total,
            mean: total / sorted.len() as f64,
            min: sorted[0],
            p50: percentile(0.5),
            p95: percentile(0.95),
            p99: percentile(0.99),
            max: sorted[sorted.len() - 1],
        }
    }
}

/// The results of one benchmark run, as written by `--out`.
#[derive(Serialize, Deserialize, Debug, Clone, Default)]
pub struct Report {
    pub label: String,
    /// `git describe`-style revision of the working tree, with `-dirty` if it has changes.
    pub git_rev: String,
    /// `server` or `client`.
    pub kind: String,
    /// The command line.
    pub args: Vec<String>,
    /// Whether this was built with debug assertions (i.e. probably not optimised).
    pub debug_build: bool,
    /// The `seismon` features that this was built with that affect measurements.
    pub features: Vec<String>,
    pub game: Option<String>,
    pub map: String,
    /// Wall-clock seconds that the measured part of the run took.
    pub wall_secs: f64,
    /// Statistics for each metric, by name: `frame_ms`/`tick_ms` and friends, `counter/...` (per
    /// frame or tick) and `diag/...` (Bevy diagnostics, per frame).
    pub metrics: BTreeMap<String, Stats>,
    /// The raw samples of the main timing metric, in order, for plotting.
    pub series: BTreeMap<String, Vec<f64>>,
    /// Anything worth knowing about the run, e.g. that the level changed during it.
    pub notes: Vec<String>,
}

impl Report {
    pub fn new(kind: &str, label: String, game: Option<String>, map: String) -> Self {
        Self {
            label,
            git_rev: git_rev(),
            kind: kind.into(),
            args: std::env::args().collect(),
            debug_build: cfg!(debug_assertions),
            features: enabled_features(),
            game,
            map,
            ..Default::default()
        }
    }

    pub fn write(&self, path: &Path) -> std::io::Result<()> {
        if let Some(parent) = path.parent() {
            std::fs::create_dir_all(parent)?;
        }
        std::fs::write(path, serde_json::to_string_pretty(self)?)
    }

    pub fn read(path: &Path) -> Result<Self, String> {
        let text =
            std::fs::read_to_string(path).map_err(|e| format!("{}: {e}", path.display()))?;
        serde_json::from_str(&text).map_err(|e| format!("{}: {e}", path.display()))
    }

    /// Prints the most important metrics.
    pub fn print_summary(&self) {
        println!(
            "{} {} on {}{} ({}, {})",
            self.kind,
            self.label,
            self.map,
            self.game.as_ref().map(|g| format!(" ({g})")).unwrap_or_default(),
            self.git_rev,
            if self.debug_build { "DEBUG BUILD" } else { "optimised" },
        );
        for note in &self.notes {
            println!("  note: {note}");
        }
        println!(
            "  {:<44} {:>10} {:>10} {:>10} {:>10} {:>10}",
            "metric", "mean", "p50", "p95", "p99", "max"
        );
        for (name, stats) in &self.metrics {
            // Counters that never fired aren't interesting.
            if stats.max == 0. {
                continue;
            }
            println!(
                "  {name:<44} {:>10.3} {:>10.3} {:>10.3} {:>10.3} {:>10.3}",
                stats.mean, stats.p50, stats.p95, stats.p99, stats.max
            );
        }
    }
}

/// The revision of the source tree this was built from, when run from it.
fn git_rev() -> String {
    let git = |args: &[&str]| {
        std::process::Command::new("git")
            .arg("-C")
            .arg(env!("CARGO_MANIFEST_DIR"))
            .args(args)
            .output()
            .ok()
            .filter(|out| out.status.success())
            .map(|out| String::from_utf8_lossy(&out.stdout).trim().to_owned())
    };

    let Some(rev) = git(&["rev-parse", "--short", "HEAD"]) else {
        return "unknown".into();
    };
    let dirty = git(&["status", "--porcelain", "--untracked-files=no"])
        .is_some_and(|status| !status.is_empty());
    if dirty { format!("{rev}-dirty") } else { rev }
}

fn enabled_features() -> Vec<String> {
    [
        ("trace", cfg!(feature = "trace")),
        ("trace-tracy", cfg!(feature = "trace-tracy")),
        ("trace-tracy-memory", cfg!(feature = "trace-tracy-memory")),
        ("trace-chrome", cfg!(feature = "trace-chrome")),
        ("perf-counters", cfg!(feature = "perf-counters")),
    ]
    .into_iter()
    .filter(|(_, enabled)| *enabled)
    .map(|(name, _)| name.to_owned())
    .collect()
}

/// Collects samples of named metrics.
#[derive(Default)]
pub struct Samples(pub BTreeMap<String, Vec<f64>>);

impl Samples {
    pub fn push(&mut self, name: &str, value: f64) {
        match self.0.get_mut(name) {
            Some(samples) => samples.push(value),
            None => {
                self.0.insert(name.to_owned(), vec![value]);
            }
        }
    }

    /// Fills in `report`'s metrics, keeping the raw samples of the metrics named in `series`.
    pub fn finish(self, report: &mut Report, series: &[&str]) {
        for (name, samples) in self.0 {
            report.metrics.insert(name.clone(), Stats::of(&samples));
            if series.contains(&name.as_str()) {
                report.series.insert(name, samples);
            }
        }
    }
}

/// Prints how each metric changed from `base` to `new`.
pub fn compare(base: &Report, new: &Report, filter: Option<&str>, all: bool) {
    println!("base: {} ({}, {}, {})", base.label, base.git_rev, base.map, base.kind);
    println!(" new: {} ({}, {}, {})", new.label, new.git_rev, new.map, new.kind);
    if base.map != new.map || base.game != new.game {
        println!("warning: the runs are of different maps");
    }
    if base.debug_build != new.debug_build || base.features != new.features {
        println!(
            "warning: the runs were built differently ({:?} vs {:?})",
            base.features, new.features
        );
    }

    println!(
        "{:<44} {:>10} {:>10} {:>8}   {:>10} {:>10} {:>8}",
        "metric", "base mean", "new mean", "change", "base p95", "new p95", "change"
    );

    let names = base.metrics.keys().chain(new.metrics.keys()).collect::<std::collections::BTreeSet<_>>();
    for name in names {
        if filter.is_some_and(|filter| !name.contains(filter)) {
            continue;
        }
        let empty = Stats::default();
        let a = base.metrics.get(name).unwrap_or(&empty);
        let b = new.metrics.get(name).unwrap_or(&empty);
        if !all && a.max == 0. && b.max == 0. {
            continue;
        }

        let change = |a: f64, b: f64| {
            if a == b {
                "0%".to_owned()
            } else if a == 0. {
                "new".to_owned()
            } else {
                format!("{:+.1}%", (b - a) / a * 100.)
            }
        };
        println!(
            "{name:<44} {:>10.3} {:>10.3} {:>8}   {:>10.3} {:>10.3} {:>8}",
            a.mean,
            b.mean,
            change(a.mean, b.mean),
            a.p95,
            b.p95,
            change(a.p95, b.p95)
        );
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn stats_of_samples() {
        let stats = Stats::of(&[4., 1., 3., 2., 5.]);
        assert_eq!(stats.count, 5);
        assert_eq!(stats.min, 1.);
        assert_eq!(stats.max, 5.);
        assert_eq!(stats.p50, 3.);
        assert_eq!(stats.mean, 3.);
        assert_eq!(stats.total, 15.);
    }

    #[test]
    fn stats_of_nothing() {
        assert_eq!(Stats::of(&[]).count, 0);
    }
}
