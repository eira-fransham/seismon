//! The cost of passing server messages to a client in the same process: building a payload with
//! and without encoding it (`sv_skipprotocol`), and decoding it on the client.
//!
//! By default this uses synthetic snapshots, shaped like those of a busy map (hundreds of entity
//! updates per snapshot). To use real ones, record them with
//! `seismon-bench server ... --dump-snapshots <file>` and run:
//!
//! ```sh
//! SEISMON_BENCH_SNAPSHOTS=<file> cargo bench -p seismon-net-nq --bench payload
//! ```

use std::hint::black_box;

use bevy_math::Vec3;
use criterion::{BatchSize, Criterion, Throughput, criterion_group, criterion_main};
use seismon_net::{
    EntityUpdate, NetProtocol, ServerCmd, ServerCmdDecoder, ServerMessageBuf, ServerPayload,
};
use seismon_net_nq::{FITZQUAKE, NETQUAKE, RMQ};

/// The header of a snapshot dump written by `seismon-bench server --dump-snapshots`.
const SNAPSHOT_MAGIC: &[u8; 4] = b"SBSN";

struct Snapshots {
    name: String,
    protocol: &'static dyn NetProtocol,
    bufs: Vec<ServerMessageBuf>,
}

impl Snapshots {
    fn cmd_count(&self) -> u64 {
        self.bufs.iter().map(|buf| buf.len() as u64).sum()
    }
}

/// Snapshots like those of a busy map: `entities` entity updates, of which about a third move.
fn synthetic(snapshots: usize, entities: u32) -> Snapshots {
    let bufs = (0..snapshots)
        .map(|i| {
            let mut buf = ServerMessageBuf::new();
            buf.push(ServerCmd::Time { time: i as f32 / 72. });
            for ent_id in 1..=entities {
                let mut update = EntityUpdate::empty(ent_id);
                update.model_id = Some(ent_id % 50 + 1);
                if ent_id % 3 == 0 {
                    let t = i as f32 + ent_id as f32;
                    update.origin_x = Some(t.sin() * 512.);
                    update.origin_y = Some(t.cos() * 512.);
                    update.origin_z = Some(ent_id as f32);
                    update.yaw = Some(t % 360.);
                    update.frame_id = Some(i as u32 % 8);
                }
                buf.push(ServerCmd::FastUpdate(update));
            }
            for sound in 0..(i % 3) {
                buf.push(ServerCmd::Sound {
                    volume: None,
                    attenuation: None,
                    entity_id: sound as u32 + 1,
                    channel: 1,
                    sound_id: 3,
                    position: Vec3::new(1., 2., 3.),
                });
            }
            buf
        })
        .collect();

    Snapshots { name: format!("synthetic-{entities}"), protocol: &FITZQUAKE, bufs }
}

/// Snapshots recorded by `seismon-bench server --dump-snapshots`.
fn recorded(path: &str) -> Snapshots {
    let bytes = std::fs::read(path).unwrap_or_else(|e| panic!("{path}: {e}"));
    let rest = bytes.strip_prefix(SNAPSHOT_MAGIC).unwrap_or_else(|| panic!("{path}: not a dump"));
    let (&id_len, rest) = rest.split_first().expect("truncated dump");
    let (id, mut rest) = rest.split_at(id_len as usize);
    let id = std::str::from_utf8(id).expect("protocol id isn't UTF-8");
    let protocol: &'static dyn NetProtocol = [&NETQUAKE as &dyn NetProtocol, &FITZQUAKE, &RMQ]
        .into_iter()
        .find(|protocol| protocol.id() == id)
        .unwrap_or_else(|| panic!("unknown protocol {id}"));

    let mut decoder = ServerCmdDecoder::new(protocol);
    let mut bufs = Vec::new();
    while rest.len() >= 4 {
        let len = u32::from_le_bytes(rest[..4].try_into().unwrap()) as usize;
        let (payload, next) = rest[4..].split_at(len);
        rest = next;

        let mut cmds = Vec::new();
        decoder.decode_all(payload, &mut cmds).expect("malformed payload");
        bufs.push(cmds.into_iter().collect());
    }

    let name = std::path::Path::new(path)
        .file_stem()
        .map_or("recorded".into(), |stem| stem.to_string_lossy().into_owned());
    Snapshots { name, protocol, bufs }
}

fn bench_snapshots(c: &mut Criterion, snapshots: &Snapshots) {
    let protocol = snapshots.protocol;
    let mut group = c.benchmark_group(format!("payload/{}", snapshots.name));
    group.throughput(Throughput::Elements(snapshots.cmd_count()));

    // The server: making the payload of each snapshot (moving the buffer into it).
    group.bench_function("server_skip_protocol", |b| {
        b.iter_batched(
            || snapshots.bufs.clone(),
            |bufs| {
                for buf in bufs {
                    black_box(ServerPayload::new(protocol, buf, true));
                }
            },
            BatchSize::LargeInput,
        )
    });
    group.bench_function("server_encode", |b| {
        b.iter_batched(
            || snapshots.bufs.clone(),
            |bufs| {
                for buf in bufs {
                    black_box(ServerPayload::new(protocol, buf, false));
                }
            },
            BatchSize::LargeInput,
        )
    });

    // The client: decoding each payload into the pending commands, which are reused.
    let structured = snapshots
        .bufs
        .iter()
        .map(|buf| ServerPayload::new(protocol, buf.clone(), true))
        .collect::<Vec<_>>();
    let encoded = snapshots
        .bufs
        .iter()
        .map(|buf| ServerPayload::new(protocol, buf.clone(), false))
        .collect::<Vec<_>>();

    for (name, payloads) in
        [("client_decode_structured", &structured), ("client_decode_encoded", &encoded)]
    {
        group.bench_function(name, |b| {
            let mut decoder = ServerCmdDecoder::new(protocol);
            let mut pending = Vec::new();
            b.iter(|| {
                for payload in payloads {
                    pending.clear();
                    payload.decode_into(&mut decoder, &mut pending);
                    black_box(&pending);
                }
            })
        });
    }

    // The client then clones each decoded command again, out of `Messages<ServerCmd>`.
    let decoded = snapshots
        .bufs
        .iter()
        .map(|buf| {
            let mut cmds = Vec::new();
            buf.decode_into(&mut ServerCmdDecoder::new(protocol), &mut cmds);
            cmds
        })
        .collect::<Vec<_>>();
    group.bench_function("client_clone_cmds", |b| {
        b.iter(|| {
            // This will probably get optimised to something akin to `to_vec` anyway but we might
            // as well keep it reasonably similar.
            #[expect(clippy::iter_cloned_collect, reason = "Closer to the Seismon implementation")]
            for cmds in &decoded {
                black_box(cmds.iter().cloned().collect::<Vec<_>>());
            }
        })
    });

    // The server copies the broadcast buffer into each client's packet.
    group.bench_function("server_append", |b| {
        b.iter_batched(
            ServerMessageBuf::new,
            |mut packet| {
                for buf in &snapshots.bufs {
                    packet.append(buf);
                }
                packet
            },
            BatchSize::LargeInput,
        )
    });

    group.finish();
}

fn payload(c: &mut Criterion) {
    match std::env::var("SEISMON_BENCH_SNAPSHOTS") {
        Ok(path) => bench_snapshots(c, &recorded(&path)),
        Err(_) => {
            bench_snapshots(c, &synthetic(72, 50));
            bench_snapshots(c, &synthetic(72, 600));
        }
    }
}

criterion_group!(benches, payload);
criterion_main!(benches);
