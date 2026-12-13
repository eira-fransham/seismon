//! Perf counters for the client, reported by `seismon_core::perf::PerfCountersPlugin`.

seismon_core::perf_counters! {
    MESSAGES => "client/messages", "Server messages received";
    SERVER_CMDS => "client/server_cmds", "Server commands decoded";
    CMD_CLONES => "client/cmd_clones", "Server commands cloned while handling them";
    ENTITY_UPDATES => "client/entity_updates", "Entity updates applied";
    ENTITY_UPDATES_UNCHANGED => "client/entity_updates_unchanged", "Entity updates applied that didn't change the entity's state";
    UPDATE_BATCHES => "client/update_batches", "Batches of entity updates applied";
    DEAD_ENTITY_SCANS => "client/dead_entity_scans", "Scans for entities not in the last snapshot";
    CSQC_NODES => "client/csqc_nodes_spawned", "CSQC 2D draw nodes spawned";
    UI_NODES => "client/ui_nodes_spawned", "UI nodes spawned, including each glyph of text";
    SOUND_ENTITIES => "client/sound_entities_spawned", "Sound entities spawned";
    PARTICLE_EFFECTS => "client/particle_effects_spawned", "Particle effect entities spawned";
}
