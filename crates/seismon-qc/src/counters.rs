//! Perf counters for QuakeC VMs, reported by `seismon_core::perf::PerfCountersPlugin`.

seismon_core::perf_counters! {
    CALLS => "qc/calls", "Calls into QuakeC (or another script) from the engine";
    FIELD_GETS => "qc/field_gets", "Entity field and global reads by scripts";
    FIELD_SETS => "qc/field_sets", "Entity field and global writes by scripts";
    FIND_SCANS => "qc/find_scans", "Scans of every entity by `find`-style builtins";
}
