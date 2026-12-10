//! `seismon-bench server`: the server alone, without a window, renderer or client.

use std::{io::Write as _, path::PathBuf, time::Instant};

use bevy::{
    log::{self, LogPlugin},
    prelude::*,
};
use seismon::{
    common::{
        net::{ServerMessage, ServerPayload},
        perf,
    },
    headless::{HeadlessConfig, HeadlessServer, ServerMode},
    server::parity,
};

use crate::{
    CommonArgs,
    input::{InputSource, Recorder},
    report::{Report, Samples},
};

#[derive(clap::Args, Debug)]
pub struct ServerArgs {
    #[command(flatten)]
    pub common: CommonArgs,

    /// How many ticks to measure, after the warmup.
    #[arg(long, default_value_t = 2000)]
    pub ticks: usize,

    /// Give up if the level hasn't loaded after this many seconds.
    #[arg(long, default_value_t = 120.)]
    pub load_timeout: f64,

    /// Where the server runs.
    #[arg(long, value_enum, default_value_t)]
    pub mode: ServerMode,

    /// Write the payloads sent to the client while measuring to this file, for the
    /// `seismon-net-nq` `payload` benchmark (`SEISMON_BENCH_SNAPSHOTS`).
    #[arg(long)]
    pub dump_snapshots: Option<PathBuf>,
}

/// The header of a snapshot dump, followed by the protocol id (one length byte and the id), then
/// each payload as a little-endian `u32` length and the encoded bytes.
pub const SNAPSHOT_MAGIC: &[u8; 4] = b"SBSN";

pub fn run(args: ServerArgs) -> Result<Report, String> {
    let ServerArgs { common, ticks, load_timeout, mode, dump_snapshots } = args;
    let tick = common.tick();
    let game_dirs = common.game_dirs()?;

    let mut config = HeadlessConfig { mode, tick, ..HeadlessConfig::new(game_dirs) };
    let log_filter = common.log_filter();
    config.extra_plugins = Some(Box::new(move |app| {
        app.add_plugins(LogPlugin {
            level: log::Level::TRACE,
            filter: log_filter,
            ..Default::default()
        });
    }));

    let mut server = HeadlessServer::new(config);
    server.run_cmd(&format!("sv_seed {}", common.seed));
    for cmd in common.server_cmds() {
        server.run_cmd(&cmd);
    }

    let load_start = Instant::now();
    let signon = server
        .load_map_and_sign_on(&common.map, std::time::Duration::from_secs_f64(load_timeout))?;
    info!(
        "Loaded {} in {:.2}s ({} sign-on messages)",
        common.map,
        load_start.elapsed().as_secs_f64(),
        signon.len()
    );

    if common.god {
        server.make_player_invulnerable()?;
    }
    if let Some((pos, _)) = common.pos()? {
        server.teleport_player(pos)?;
    }

    let input = InputSource::new(common.input.clone(), ticks)?;
    let mut recorder = common.record_input.as_deref().map(Recorder::create).transpose()?;
    let mut dump = dump_snapshots.as_deref().map(SnapshotDump::create).transpose()?;

    let mut cursor = server.server_world().resource::<Messages<ServerMessage>>().get_cursor();
    let map_path = parity::map_path(server.server_world()).map(str::to_owned);

    let mut report = Report::new("server", common.label(), common.game.clone(), common.map.clone());
    let mut samples = Samples::default();
    let mut tick_index = 0;

    let mut step = |server: &mut HeadlessServer, measure: bool, samples: &mut Samples| {
        if let Some(cmd) = input.get(tick_index, tick) {
            if let Some(recorder) = &mut recorder {
                recorder.record(&cmd);
            }
            server.send(cmd);
        }
        tick_index += 1;

        let start = Instant::now();
        server.update();
        let elapsed = start.elapsed();

        let messages = server.server_world().resource::<Messages<ServerMessage>>();
        let messages = cursor.read(messages).collect::<Vec<_>>();

        if measure {
            samples.push("tick_ms", elapsed.as_secs_f64() * 1000.);
            samples.push("messages", messages.len() as f64);
            for (name, value) in perf::take_all() {
                samples.push(&format!("counter/{name}"), value as f64);
            }
            if let Some(dump) = &mut dump {
                let protocol = parity::protocol(server.server_world());
                for msg in &messages {
                    dump.write(msg, protocol);
                }
            }
        }
    };

    for _ in 0..common.warmup {
        step(&mut server, false, &mut samples);
    }
    // Discard whatever the warmup counted.
    perf::take_all().for_each(drop);

    let start = Instant::now();
    for _ in 0..ticks {
        step(&mut server, true, &mut samples);
    }
    report.wall_secs = start.elapsed().as_secs_f64();

    if let Some(recorder) = &mut recorder {
        recorder.flush();
    }
    if let Some(dump) = &mut dump {
        dump.flush();
    }

    if parity::map_path(server.server_world()).map(str::to_owned) != map_path {
        report.notes.push(format!(
            "The level changed during the run (now {:?}), e.g. because the player died",
            parity::map_path(server.server_world())
        ));
    }
    if !perf::COUNTERS_ENABLED {
        report.notes.push("Built without `perf-counters`, so there are no counters".into());
    }

    samples.finish(&mut report, &["tick_ms"]);
    Ok(report)
}

struct SnapshotDump {
    out: std::io::BufWriter<std::fs::File>,
    wrote_header: bool,
}

impl SnapshotDump {
    fn create(path: &std::path::Path) -> Result<Self, String> {
        let file = std::fs::File::create(path).map_err(|e| format!("{}: {e}", path.display()))?;
        Ok(Self { out: std::io::BufWriter::new(file), wrote_header: false })
    }

    fn write(
        &mut self,
        msg: &ServerMessage,
        protocol: Option<&'static dyn seismon::common::net::NetProtocol>,
    ) {
        let (bytes, protocol) = match (&msg.payload, protocol) {
            (ServerPayload::Structured { protocol, buf }, _) => {
                (buf.to_bytes(*protocol), *protocol)
            }
            (ServerPayload::Encoded(bytes), Some(protocol)) => (bytes.to_vec(), protocol),
            (ServerPayload::Encoded(_), None) => return,
        };

        if !self.wrote_header {
            self.wrote_header = true;
            let id = protocol.id().as_bytes();
            let _ = self.out.write_all(SNAPSHOT_MAGIC);
            let _ = self.out.write_all(&[id.len() as u8]);
            let _ = self.out.write_all(id);
        }
        let _ = self.out.write_all(&(bytes.len() as u32).to_le_bytes());
        let _ = self.out.write_all(&bytes);
    }

    fn flush(&mut self) {
        let _ = self.out.flush();
    }
}
