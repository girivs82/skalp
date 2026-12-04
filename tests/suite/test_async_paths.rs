//! `skalp async-paths`: each async block's slowest routed data paths, as
//! connected chains of cells from a start net to an end register's input

use std::path::{Path, PathBuf};
use std::process::Command;
use tempfile::TempDir;

/// Four clients take turns at one server through a `match arbitrate`
const SHARED_SERVER: &str = "tests/fixtures/ncl_streams_shared_server.sk";

fn skalp(dir: &Path, args: &[&str]) -> String {
    let output = Command::new(PathBuf::from(env!("CARGO_BIN_EXE_skalp")))
        .args(args)
        .current_dir(dir)
        .output()
        .expect("skalp runs");
    let stdout = String::from_utf8_lossy(&output.stdout).into_owned();
    assert!(
        output.status.success(),
        "skalp {args:?} failed:\n{stdout}\n{}",
        String::from_utf8_lossy(&output.stderr)
    );
    stdout
}

#[test]
fn async_paths_are_connected_chains_to_registers() {
    let dir = TempDir::new().unwrap();
    let source = Path::new(env!("CARGO_MANIFEST_DIR")).join(SHARED_SERVER);
    skalp(
        dir.path(),
        &[
            "synth",
            source.to_str().unwrap(),
            "-d",
            "ice40-hx8k",
            "-f",
            "-o",
            "out",
        ],
    );
    let listing = skalp(
        dir.path(),
        &[
            "async-paths",
            "out",
            "--per-check",
            "2",
            "--json",
            "paths.json",
        ],
    );
    assert!(listing.contains("paths at the"), "{listing}");

    let netlist: skalp_lir::gate_netlist::GateNetlist = serde_json::from_str(
        &std::fs::read_to_string(dir.path().join("out/design_routed.json")).unwrap(),
    )
    .unwrap();
    let by_path = |p: &str| {
        netlist
            .cells
            .iter()
            .find(|c| c.path == p)
            .unwrap_or_else(|| panic!("no cell {p}"))
    };
    let paths: Vec<serde_json::Value> =
        serde_json::from_str(&std::fs::read_to_string(dir.path().join("paths.json")).unwrap())
            .unwrap();
    assert!(!paths.is_empty());
    let mut ends = std::collections::HashSet::new();
    for p in &paths {
        // A block's `go` or `done` delay, never one of its handshake delays
        let delay = p["delay"].as_str().unwrap();
        assert!(
            delay.contains("ncl_bundle.go") || delay.contains("ncl_bundle.done"),
            "{delay}"
        );
        // Each hop reads the net the one before it drives
        let mut net = p["start_net"].as_str().unwrap().to_string();
        for hop in p["hops"].as_array().unwrap() {
            let cell = by_path(hop[0].as_str().unwrap());
            let input = hop[2].as_u64().unwrap() as usize;
            let output = hop[3].as_u64().unwrap() as usize;
            assert_eq!(netlist.nets[cell.inputs[input].0 as usize].name, net, "{p}");
            assert!(cell.clock.is_none(), "a clocked cell inside a path: {p}");
            net = netlist.nets[cell.outputs[output].0 as usize].name.clone();
        }
        // ... and the last one feeds a register of the block
        let end = by_path(p["end_cell"].as_str().unwrap());
        assert!(end.clock.is_some(), "{p}");
        let input = p["end_input"].as_u64().unwrap() as usize;
        assert_eq!(netlist.nets[end.inputs[input].0 as usize].name, net, "{p}");
        // Listed once per start and end
        assert!(
            ends.insert((p["start_net"].to_string(), p["end_cell"].to_string(), input)),
            "{p}"
        );
    }
}
