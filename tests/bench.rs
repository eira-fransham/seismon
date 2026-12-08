//! Smoke tests of `seismon-bench`, on the shareware data:
//!
//! ```sh
//! SEISMON_QUAKE_DIR=/path/to/quake/id1 cargo test --test bench -- --ignored
//! ```

use std::{path::PathBuf, process::Command};

mod common;

fn bench() -> Command {
    Command::new(env!("CARGO_BIN_EXE_seismon-bench"))
}

/// The directory containing `id1`.
fn base_dir() -> PathBuf {
    let id1 = std::path::absolute(common::quake_dir()).unwrap();
    id1.parent().unwrap().to_owned()
}

fn run(cmd: &mut Command) -> String {
    let out = cmd.output().unwrap();
    let stdout = String::from_utf8_lossy(&out.stdout).into_owned();
    assert!(
        out.status.success(),
        "{cmd:?} failed:\n{stdout}\n{}",
        String::from_utf8_lossy(&out.stderr)
    );
    stdout
}

#[test]
#[ignore = "needs the Quake data (SEISMON_QUAKE_DIR)"]
fn server_bench_writes_a_report_that_compares_equal_to_itself() {
    let out_dir = PathBuf::from(env!("CARGO_TARGET_TMPDIR")).join("bench");
    std::fs::create_dir_all(&out_dir).unwrap();
    let report_path = out_dir.join("e1m1.json");

    run(bench()
        .args([
            "server", "--map", "e1m1", "--ticks", "100", "--warmup", "20", "--input", "scripted",
        ])
        .arg("-d")
        .arg(base_dir())
        .arg("--out")
        .arg(&report_path));

    let report: serde_json::Value =
        serde_json::from_str(&std::fs::read_to_string(&report_path).unwrap()).unwrap();
    assert_eq!(report["kind"], "server");
    assert_eq!(report["map"], "e1m1");
    assert_eq!(report["metrics"]["tick_ms"]["count"], 100);
    assert_eq!(report["series"]["tick_ms"].as_array().unwrap().len(), 100);
    if cfg!(feature = "perf-counters") {
        assert_eq!(report["metrics"]["counter/server/ticks"]["mean"], 1.);
        assert!(report["metrics"]["counter/qc/calls"]["total"].as_f64().unwrap() > 0.);
    }

    let compared = run(bench().arg("compare").arg(&report_path).arg(&report_path));
    assert!(compared.contains("tick_ms"), "{compared}");
    assert!(!compared.contains('+') && !compared.contains("-0."), "{compared}");
}
