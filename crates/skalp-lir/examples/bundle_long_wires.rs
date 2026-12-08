//! How much of each bundled-data block's matched delay pays for long wires.
//!
//! A matched delay is sized across corners: the paths it covers at the slow
//! corner against its own cells at the fast one. Wires and LUTs sit at
//! different points between the corners on silicon, so a path of wires is
//! where a chain of LUTs tracks worst. This tool times every block twice:
//! as routed, and with the wires that use the named switch classes taken out
//! of the covered paths, as if those nets were dual-rail and measured by
//! completion detection instead of covered by the chain. The drop in the
//! required delay is the most that measuring those nets could save (before
//! the completion detector's own delay), and the net count is what it costs.
//!
//! ```text
//! cargo run --release -p skalp-lir --example bundle_long_wires -- \
//!     BUILD_DIR MIN_PS [CLASS_PATTERN ...]
//! ```
//!
//! A net is measured where its wire into a pin has at least `MIN_PS` (at
//! the slow corner) in those classes; 0 measures every such wire.
//! The last two columns measure only the nets a register or latch drives:
//! those are monotonic once launched, so they can be encoded dual-rail at
//! their source; a net from logic glitches while its inputs settle and needs
//! its own local matched delay before it can be encoded.
//! `BUILD_DIR` holds `design_routed.json` and `design_delays.json` (with
//! `slow` and `fast` corners); patterns are globs on switch class names
//! (default `*span2*` and `*span6*`, the medium and long wires of Lattice
//! Nexus).

use skalp_lir::delay_calibration::is_bundle_timing_cell;
use skalp_lir::gate_netlist::{Cell, GateNetId, GateNetlist};
use skalp_lir::glob::glob_matches;
use skalp_lir::ncl_bundle::{check_matched_delays, BundleCheck, BundleDelays};
use skalp_lir::timed_sim::DelayAnnotation;
use std::collections::{BTreeMap, HashSet};

/// Covered paths at `slow` and the blocks' timing cells at `fast`; with
/// `measured`, the wire to a data pin drops its delay in the measured classes
struct Across<'a> {
    slow: &'a DelayAnnotation,
    fast: &'a DelayAnnotation,
    measured: Option<&'a [bool]>,
    /// Only wires with at least this much delay in measured classes (at
    /// the slow corner) are measured
    min_ps: i64,
    /// Only nets a register or latch drives are measured
    state_only: bool,
}

/// Whether a register or latch drives `net`: such a net is monotonic once
/// launched, so it can be encoded dual-rail at its source without glitching
fn of_state(nl: &GateNetlist, net: GateNetId) -> bool {
    nl.nets[net.0 as usize].driver.is_some_and(|d| {
        let c = &nl.cells[d.0 as usize];
        c.clock.is_some() || c.path.contains("latch")
    })
}

/// Delay of a wire in the measured classes
fn long_ps(split: &[(u32, i64)], measured: &[bool]) -> i64 {
    split
        .iter()
        .filter(|&&(k, _)| measured[k as usize])
        .map(|&(_, d)| d)
        .sum()
}

impl Across<'_> {
    fn of(&self, cell: &Cell) -> &DelayAnnotation {
        if is_bundle_timing_cell(cell) {
            self.fast
        } else {
            self.slow
        }
    }
}

impl BundleDelays for Across<'_> {
    fn wire_ps(&self, nl: &GateNetlist, net: GateNetId, cell: &Cell, input: usize) -> i64 {
        let a = self.of(cell);
        let full = a.wire_ps(nl, net, cell, input);
        match self.measured {
            Some(m) if !is_bundle_timing_cell(cell) => {
                let split = a
                    .cells
                    .get(cell.id.0 as usize)
                    .and_then(|c| c.wire_classes.get(input));
                match split {
                    Some(split)
                        if long_ps(split, m) >= self.min_ps
                            && (!self.state_only || of_state(nl, net)) =>
                    {
                        // The net is measured: none of its wire is covered
                        0
                    }
                    _ => full,
                }
            }
            _ => full,
        }
    }
    fn clock_wire_ps(&self, nl: &GateNetlist, net: GateNetId, cell: &Cell) -> i64 {
        self.of(cell).clock_wire_ps(nl, net, cell)
    }
    fn arc_ps(&self, cell: &Cell, input: usize, output: usize) -> Option<i64> {
        self.of(cell).arc_ps(cell, input, output)
    }
    fn clock_to_out_ps(&self, cell: &Cell) -> i64 {
        self.of(cell).clock_to_out_ps(cell)
    }
    fn launches(&self, cell: &Cell, output: usize) -> bool {
        self.of(cell).launches(cell, output)
    }
    fn setup_ps(&self, cell: &Cell, input: usize) -> i64 {
        self.slow
            .setup_ps(cell, input)
            .max(self.fast.setup_ps(cell, input))
    }
    fn hold_ps(&self, cell: &Cell, input: usize) -> i64 {
        self.slow
            .hold_ps(cell, input)
            .max(self.fast.hold_ps(cell, input))
    }
}

/// Worst data arrival of the setup-like checks of each block's `done`
fn worst_done(checks: &[BundleCheck]) -> BTreeMap<String, (i64, i64)> {
    let mut by_block = BTreeMap::new();
    for c in checks.iter().filter(|c| {
        c.delay_path.contains("ncl_bundle.done") && matches!(c.times, "next state" | "acknowledge")
    }) {
        let e = by_block
            .entry(c.prefix.trim_end_matches('.').to_string())
            .or_insert((i64::MIN, c.control_ps));
        e.0 = e.0.max(c.data_ps);
    }
    by_block
}

fn main() -> Result<(), Box<dyn std::error::Error>> {
    let args: Vec<String> = std::env::args().skip(1).collect();
    let usage = "usage: BUILD_DIR MIN_PS [CLASS ...]";
    let dir = std::path::PathBuf::from(args.first().ok_or(usage)?);
    let min_ps: i64 = args.get(1).ok_or(usage)?.parse()?;
    let patterns: Vec<String> = if args.len() > 2 {
        args[2..].to_vec()
    } else {
        vec!["*span2*".into(), "*span6*".into()]
    };
    let read = |name: &str| -> Result<std::io::BufReader<std::fs::File>, std::io::Error> {
        Ok(std::io::BufReader::new(std::fs::File::open(
            dir.join(name),
        )?))
    };
    let netlist: GateNetlist = serde_json::from_reader(read("design_routed.json")?)?;
    let corners: Vec<DelayAnnotation> = serde_json::from_reader(read("design_delays.json")?)?;
    let named = |n: &str| {
        corners
            .iter()
            .find(|c| c.corner == n)
            .ok_or_else(|| format!("no '{n}' corner"))
    };
    let (slow, fast) = (named("slow")?, named("fast")?);
    let measured: Vec<bool> = slow
        .classes
        .iter()
        .map(|c| patterns.iter().any(|p| glob_matches(p, c)))
        .collect();
    println!(
        "measured classes: {} of {}",
        measured.iter().filter(|&&m| m).count(),
        measured.len()
    );

    let base = worst_done(&check_matched_delays(
        &netlist,
        &Across {
            slow,
            fast,
            measured: None,
            min_ps,
            state_only: false,
        },
    ));
    let cut = worst_done(&check_matched_delays(
        &netlist,
        &Across {
            slow,
            fast,
            measured: Some(&measured),
            min_ps,
            state_only: false,
        },
    ));
    let cut_state = worst_done(&check_matched_delays(
        &netlist,
        &Across {
            slow,
            fast,
            measured: Some(&measured),
            min_ps,
            state_only: true,
        },
    ));

    // Nets of each block with a wire in a measured class into the block
    let mut nets: BTreeMap<String, HashSet<GateNetId>> = BTreeMap::new();
    for cell in netlist.cells.iter().filter(|c| !is_bundle_timing_cell(c)) {
        let Some(prefix) = base
            .keys()
            .find(|p| cell.path.starts_with(&format!("{p}.")))
        else {
            continue;
        };
        let Some(d) = slow.cells.get(cell.id.0 as usize) else {
            continue;
        };
        for (pin, split) in d.wire_classes.iter().enumerate() {
            if long_ps(split, &measured) >= min_ps.max(1) {
                if let Some(&net) = cell.inputs.get(pin) {
                    nets.entry(prefix.clone()).or_default().insert(net);
                }
            }
        }
    }

    println!(
        "{:<28} {:>10} {:>10} {:>7} {:>8} {:>8} {:>10} {:>7}",
        "block", "paths ns", "local ns", "saved", "nets", "of state", "state ns", "saved"
    );
    for (block, &(data, _)) in &base {
        let local = cut.get(block).map_or(0, |c| c.0);
        let n = nets.get(block).map_or(0, HashSet::len);
        let state = nets
            .get(block)
            .map_or(0, |s| s.iter().filter(|&&n| of_state(&netlist, n)).count());
        let local_state = cut_state.get(block).map_or(0, |c| c.0);
        println!(
            "{:<28} {:>10.3} {:>10.3} {:>6.0}% {:>8} {:>8} {:>10.3} {:>6.0}%",
            block,
            data as f64 / 1000.0,
            local as f64 / 1000.0,
            100.0 * (data - local) as f64 / data.max(1) as f64,
            n,
            state,
            local_state as f64 / 1000.0,
            100.0 * (data - local_state) as f64 / data.max(1) as f64,
        );
    }
    Ok(())
}
