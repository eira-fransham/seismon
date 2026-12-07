//! Benchmarks and profiling harness for Seismon.
//!
//! ```sh
//! # Build with symbols (and counters). Add `trace-tracy` to stream spans to Tracy.
//! cargo build --profile profiling --bin seismon-bench --features perf-counters
//!
//! # The server alone, headless, for 2000 ticks of scripted input:
//! ./target/profiling/seismon-bench server -d $PWD/.quake --map e1m1 --input scripted
//!
//! # The whole game, turning on the spot, at a viewpoint:
//! ./target/profiling/seismon-bench client -d ~/Library/Application\ Support/FTEQW --game qbj3 \
//!     --map qbj3_radiatoryang --input spin --pos 100,200,300 --god
//!
//! # How two runs differ:
//! ./target/profiling/seismon-bench compare target/bench/a.json target/bench/b.json
//! ```
//!
//! Results are printed, and written as JSON to `--out` (by default
//! `target/bench/<label>-<time>.json`).
//!
//! Frame and tick times should be measured in builds without the `trace*` features, as recording
//! spans has a cost. `perf-counters` is cheap.

mod client;
mod hooks;
mod input;
mod report;
mod server;

use std::{path::PathBuf, process::ExitCode, time::Duration};

use bevy::math::Vec3;
use clap::{Parser, Subcommand};

use crate::{input::InputMode, report::Report};

#[derive(Parser, Debug)]
#[command(about = "Benchmarks and profiling harness for Seismon")]
struct Opt {
    #[command(subcommand)]
    command: Command,
}

#[derive(Subcommand, Debug)]
enum Command {
    /// Run the server alone, without a window, renderer or client.
    Server(server::ServerArgs),
    /// Run the whole game, with a window, renderer, audio and listen server.
    Client(client::ClientArgs),
    /// Print how the metrics of two reports differ.
    Compare {
        base: PathBuf,
        new: PathBuf,
        /// Only metrics whose names contain this.
        #[arg(long)]
        filter: Option<String>,
        /// Include metrics that are always 0.
        #[arg(long)]
        all: bool,
    },
    /// Print the summary of a report.
    Show { report: PathBuf },
}

/// Arguments shared by `server` and `client`.
#[derive(clap::Args, Debug)]
pub struct CommonArgs {
    /// The directory that contains `id1`. Must be absolute.
    #[arg(long, short = 'd')]
    base_dir: Option<PathBuf>,

    /// The mod to run, if any.
    #[arg(long)]
    game: Option<String>,

    /// The map to run.
    #[arg(long, default_value = "start")]
    map: String,

    /// Frames or ticks to run, after the level starts, before measuring.
    #[arg(long, default_value_t = 200)]
    warmup: usize,

    /// The server's tick length in milliseconds. Every server tick sends a snapshot unless
    /// `--cvar sys_ticrate=<secs>` says otherwise. For the client bench, the server's tick is left
    /// alone, and this is the frame length of scripted input without `--fixed-dt`.
    #[arg(long, default_value_t = 1000. / 72.)]
    tick_ms: f64,

    /// The player's input: idle, scripted, spin, or replay:<file>.
    #[arg(long, default_value = "idle")]
    input: InputMode,

    /// Record the movement commands sent to the server to this file, for `--input replay:<file>`.
    #[arg(long)]
    record_input: Option<PathBuf>,

    /// Teleport the player here once they spawn: `x,y,z` or `x,y,z,yaw`.
    #[arg(long)]
    pos: Option<String>,

    /// Make the player unkillable and invisible to monsters (`takedamage` and `FL_NOTARGET`).
    #[arg(long)]
    god: bool,

    /// A server cvar to set before the level starts, as `name=value` (e.g.
    /// `sv_skipprotocol=0`). Can be repeated.
    #[arg(long = "cvar", value_name = "NAME=VALUE")]
    cvars: Vec<String>,

    /// The seed of the server's random number generator.
    #[arg(long, default_value_t = 0)]
    seed: u64,

    /// Give up if the level hasn't loaded after this many updates (server bench).
    #[arg(long, default_value_t = 10_000)]
    load_frames: usize,

    /// Also record the frequent spans (each QuakeC call, think, trace and trigger touch), with
    /// the `trace` feature. These have a noticeable cost.
    #[arg(long)]
    detailed_spans: bool,

    /// Also record `bevy_mod_scripting`'s spans, with the `trace` feature: one for every world
    /// access by a script. These cost more than what they measure, so only use them to count.
    #[arg(long)]
    scripting_spans: bool,

    /// A name for this run, used in the report and its default path.
    #[arg(long)]
    label: Option<String>,

    /// Where to write the JSON report. `-` to not write one.
    #[arg(long)]
    out: Option<PathBuf>,
}

impl CommonArgs {
    fn base_dir(&self) -> Result<PathBuf, String> {
        let base_dir = self
            .base_dir
            .clone()
            .or_else(|| std::env::current_dir().ok())
            .ok_or("Pass --base-dir")?;
        // Bevy resolves relative paths against the executable's directory.
        Ok(std::path::absolute(&base_dir).unwrap_or(base_dir))
    }

    fn game_dirs(&self) -> Result<Vec<PathBuf>, String> {
        let base_dir = self.base_dir()?;
        let dirs = seismon::app::game_dirs(&base_dir, self.game.as_deref());
        for dir in &dirs {
            if !dir.is_dir() {
                return Err(format!("{} doesn't exist", dir.display()));
            }
        }
        Ok(dirs)
    }

    fn tick(&self) -> Duration {
        Duration::from_secs_f64(self.tick_ms / 1000.)
    }

    /// The server console commands for `--cvar`.
    fn server_cmds(&self) -> impl Iterator<Item = String> + '_ {
        self.cvars.iter().map(|cvar| match cvar.split_once('=') {
            Some((name, value)) => format!("{name} \"{value}\""),
            None => cvar.clone(),
        })
    }

    fn pos(&self) -> Result<Option<(Vec3, Option<f32>)>, String> {
        let Some(pos) = &self.pos else {
            return Ok(None);
        };
        let parts = pos
            .split(',')
            .map(|part| part.trim().parse::<f32>().map_err(|e| format!("--pos {pos:?}: {e}")))
            .collect::<Result<Vec<_>, _>>()?;
        match parts[..] {
            [x, y, z] => Ok(Some((Vec3::new(x, y, z), None))),
            [x, y, z, yaw] => Ok(Some((Vec3::new(x, y, z), Some(yaw)))),
            _ => Err(format!("--pos {pos:?}: expected x,y,z or x,y,z,yaw")),
        }
    }

    /// The log filter, which also decides which spans are recorded.
    fn log_filter(&self) -> String {
        use seismon::common::perf::DETAILED_SPANS_TARGET;

        // `bevy_mod_scripting` records a span for every world access by a script, which is a few
        // hundred per server tick on simple maps, and costs more than the accesses themselves.
        // (`bevy_mod_scripting_world` and friends: targets match by prefix.)
        let scripting = if self.scripting_spans { "info" } else { "warn" };
        let detailed = if self.detailed_spans { "trace" } else { "off" };

        let base = std::env::var("RUST_LOG")
            .unwrap_or_else(|_| "info,wgpu=error,naga=warn".to_owned());
        format!("{base},bevy_mod_scripting={scripting},{DETAILED_SPANS_TARGET}={detailed}")
    }

    fn label(&self) -> String {
        self.label.clone().unwrap_or_else(|| self.map.clone())
    }

    fn out_path(&self, kind: &str) -> Option<PathBuf> {
        match &self.out {
            Some(path) if path.as_os_str() == "-" => None,
            Some(path) => Some(path.clone()),
            None => {
                let secs = std::time::SystemTime::now()
                    .duration_since(std::time::UNIX_EPOCH)
                    .map_or(0, |d| d.as_secs());
                Some(
                    PathBuf::from(env!("CARGO_MANIFEST_DIR"))
                        .join("target/bench")
                        .join(format!("{kind}-{}-{secs}.json", self.label())),
                )
            }
        }
    }
}

fn finish(report: Result<Report, String>, out: Option<PathBuf>) -> ExitCode {
    match report {
        Ok(report) => {
            report.print_summary();
            if let Some(out) = out {
                match report.write(&out) {
                    Ok(()) => println!("Wrote {}", out.display()),
                    Err(e) => {
                        eprintln!("error: couldn't write {}: {e}", out.display());
                        return ExitCode::FAILURE;
                    }
                }
            }
            ExitCode::SUCCESS
        }
        Err(e) => {
            eprintln!("error: {e}");
            ExitCode::FAILURE
        }
    }
}

fn main() -> ExitCode {
    match Opt::parse().command {
        Command::Server(args) => {
            let out = args.common.out_path("server");
            finish(server::run(args), out)
        }
        Command::Client(args) => {
            let out = args.common.out_path("client");
            finish(client::run(args), out)
        }
        Command::Compare { base, new, filter, all } => {
            match (Report::read(&base), Report::read(&new)) {
                (Ok(base), Ok(new)) => {
                    report::compare(&base, &new, filter.as_deref(), all);
                    ExitCode::SUCCESS
                }
                (Err(e), _) | (_, Err(e)) => {
                    eprintln!("error: {e}");
                    ExitCode::FAILURE
                }
            }
        }
        Command::Show { report } => match Report::read(&report) {
            Ok(report) => {
                report.print_summary();
                ExitCode::SUCCESS
            }
            Err(e) => {
                eprintln!("error: {e}");
                ExitCode::FAILURE
            }
        },
    }
}
