//! Perf counters for the server, reported by `seismon_core::perf::PerfCountersPlugin`.

seismon_core::perf_counters! {
    TICKS => "server/ticks", "Server ticks run";
    SNAPSHOTS => "server/snapshots", "Snapshots sent, one per client per snapshot tick";
    SNAPSHOT_CMDS => "server/snapshot_cmds", "Structured commands in sent snapshots";
    BASELINES => "server/baselines", "Entity baselines sent";
    FAST_UPDATES => "server/fast_updates", "Entity updates sent";
    BROADCAST_CMDS => "server/broadcast_cmds", "Broadcast commands copied into snapshots";
    SOUNDS => "server/sounds", "Sounds copied into snapshots";
    PAYLOAD_BYTES => "server/payload_bytes", "Bytes of encoded payloads (sv_skipprotocol 0 only)";
    EDICT_SCANS => "server/edict_scans", "Full scans of the edict table";
    PUSHERS => "server/pushers", "Pusher moves (doors, platforms)";
    THINKS => "server/thinks", "Think functions run";
}
