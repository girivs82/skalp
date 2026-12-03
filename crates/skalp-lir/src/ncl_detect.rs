//! Late-arrival detectors inside bundled-data async blocks
//!
//! A self-timed block's `done` is a matched delay sized across corners: its
//! chain of LUTs must outlast the paths it covers at the slow corner while
//! it runs at the fast one. Most parts sit far inside that range, so most
//! steps wait for a margin they do not need. A late-arrival detector lets a
//! block use a shorter delay for as long as it observes that the shorter
//! one is enough, and fall back to the safe one as soon as it is not:
//!
//! * a **canary** delay (`ncl_bundle.canary`, a matched delay of `go`) is
//!   sized like `done` but at one corner (the device database's silicon
//!   calibration, or each of the fast and slow corners where it has none),
//!   not across corners;
//! * a **fast** delay (`ncl_bundle.fast`, a matched delay of the canary)
//!   adds a guard band after it, sized across corners so the detectors
//!   below have settled by its end;
//! * `done` is the fast delay or the block's own (safe) delay, picked by a
//!   selector register. Both are low between steps, so the selector changes
//!   only then (on `go`);
//! * **canary latches** (`ncl_bundle.detect.c<i>`, LUTs: no new clock
//!   nets) are open while the canary is low and hold from its rise until
//!   `go` falls. They watch the nets the step's `done` waits for (the
//!   block's register inputs, its outputs and its `ready`), or where the
//!   block's inputs reach such a net too (and may change it at any time),
//!   the nets from the block's own state that its logic mixes with them
//!   ([`watched_nets`]). A compare tree ORs the differences between the
//!   latches and the nets;
//! * a **set gate** (`.set`) passes the compare once the fast delay is up:
//!   some net was still changing after the canary, a near miss. It sets
//!   one of two sticky **error latches** (`.err0`, `.err1`), one for the
//!   steps of each parity: the governor reads a step's latch on the next
//!   `go`, which flips the parity, and the latch stays cleared through the
//!   step after;
//! * a **governor** on `go` turns the selector off on an error and back on
//!   after [`CLEAN_STEPS`] steps in a row without one. It starts off (safe)
//!   after reset, and while off still watches: a step on the safe delay
//!   that a fast one would have cut short counts as an error too.
//!
//! A step that runs on the fast delay is correct as long as every late net
//! has shown itself (between the canary and `done`) on some earlier step.
//! What could get past is a path slower than the guard band that no step
//! exercised for [`CLEAN_STEPS`] steps while the part drifted; the guard
//! band sets how far the part may drift between two such steps.
//!
//! The bundle checks (`ncl_bundle`) size the canary at its corner against
//! the watched nets ("canary"), the fast delay against the compare tree and
//! the logic from the watched nets on ("detector"), and check that the
//! error latches reach the governor before the next `go` ("detector
//! settle").
//!
//! The evidence is only as good as the steps it comes from: a part slower
//! than the calibration on a path that the clean steps did not exercise
//! can still be cut short on the fast delay (in timed simulation of a
//! multiply-accumulate chain, data slowed 1.4x against the delays gave
//! wrong results, where the safe delays hold to 1.8x).

use crate::gate_netlist::{
    Cell, CellId, GateNet, GateNetId, GateNetlist, DETECT_OP, MATCHED_DELAY_OP,
};
use crate::ncl_bundle::MatchedDelay;
use crate::ncl_measure::{add_lut, add_matched_delay, lut4, step_delays};
use std::collections::{BTreeMap, HashMap, HashSet};

/// Path, under a block's prefix, of the canary delay
pub const CANARY_PATH: &str = "ncl_bundle.canary";
/// Path, under a block's prefix, of the guard band after the canary
pub const FAST_PATH: &str = "ncl_bundle.fast";
/// Path, under a block's prefix, of the detectors and the governor
pub const DETECT_PATH: &str = "ncl_bundle.detect";
/// Steps in a row without a late arrival before the governor picks the
/// fast delay again (a 3-bit counter's range)
pub const CLEAN_STEPS: u32 = 8;

/// Path suffix, under a block's detector path, of the gate that sets the
/// error latches
pub const SET_SUFFIX: &str = ".set";
/// Names of the error latches of even and odd steps
const ERR_EVEN: &str = "err0";
const ERR_ODD: &str = "err1";

/// Input of a canary latch that its watched net drives (`[canary, net,
/// q, q]`)
pub const CANARY_NET_PIN: usize = 1;

/// Stands for a LUT's own output among its inputs (see [`add_feedback_lut`])
const FEEDBACK: GateNetId = GateNetId(u32::MAX);

/// Input of `done`'s selecting LUT that the fast delay drives
pub const DONE_FAST_PIN: usize = 2;
/// Input of `done`'s selecting LUT that the selector drives
pub const DONE_SELECT_PIN: usize = 3;

/// Blocks given detectors, with the number of nets each one watches
#[derive(Debug, Default, Clone, PartialEq)]
pub struct DetectReport {
    /// Prefix and watched nets of each block given detectors
    pub watched: BTreeMap<String, usize>,
    /// Blocks left alone, with the reason
    pub skipped: BTreeMap<String, &'static str>,
}

/// Give every self-timed block of `netlist` late-arrival detectors and a
/// governor (see the module notes). Blocks whose `done` already waits for
/// something else (measured nets), and blocks with no reset register to
/// copy, are left alone.
pub fn add_late_detectors(netlist: &mut GateNetlist) -> DetectReport {
    let mut report = DetectReport::default();
    for (prefix, (go, done)) in step_delays(netlist) {
        if netlist
            .cells
            .iter()
            .any(|c| c.path.starts_with(&format!("{prefix}{DETECT_PATH}")))
        {
            continue;
        }
        if netlist.cells[done.and_cell.0 as usize].inputs.len() != 2 {
            report
                .skipped
                .insert(prefix, "its done already waits for something else");
            continue;
        }
        match build(netlist, &prefix, &go, &done) {
            Ok(n) => {
                report.watched.insert(prefix, n);
            }
            Err(why) => {
                report.skipped.insert(prefix, why);
            }
        }
    }
    netlist.rebuild_net_connectivity();
    report
}

/// The nets block `prefix`'s `done` waits for: the inputs of the registers
/// its controls clock, its outputs (but the controls) and its `ready`
pub fn endpoints(netlist: &GateNetlist, prefix: &str) -> Vec<GateNetId> {
    let controls = controls(netlist);
    let mut seen = HashSet::new();
    let mut nets = Vec::new();
    let mut add = |n: GateNetId| {
        if !controls.contains(&n) && seen.insert(n) {
            nets.push(n);
        }
    };
    for cell in netlist.cells.iter().filter(|c| {
        c.path.starts_with(prefix)
            && !is_detector(c)
            && c.clock.is_some_and(|k| controls.contains(&k))
    }) {
        for &n in &cell.inputs {
            add(n);
        }
    }
    for (i, net) in netlist.nets.iter().enumerate() {
        if crate::ncl_bundle::is_block_output(netlist, net, prefix) {
            add(GateNetId(i as u32));
        }
    }
    if let Some((_, _, ready)) = crate::ncl_bundle::step_control_ready(netlist, prefix) {
        add(ready);
    }
    nets
}

fn controls(netlist: &GateNetlist) -> HashSet<GateNetId> {
    crate::ncl_bundle::find_matched_delays(netlist)
        .iter()
        .map(|m| m.control)
        .collect()
}

/// The nets block `prefix`'s detectors watch: of what its `done` waits for
/// ([`endpoints`]), the nets computed from the block's own state alone. A
/// net that the block's inputs reach as well may change at any time (the
/// sender moves on to its next value once it has been taken, and a block's
/// `ready` follows its inputs' requests), so it is not watched itself:
/// the nets from state alone that its logic mixes with those inputs (the
/// frontier) are, and the logic after them is timed across corners
/// ("detector")
pub fn watched_nets(netlist: &GateNetlist, prefix: &str) -> Vec<GateNetId> {
    let controls = controls(netlist);
    let mut state: HashMap<GateNetId, bool> = HashMap::new();
    let mut seen = HashSet::new();
    let mut watched = Vec::new();
    for e in endpoints(netlist, prefix) {
        let mut stack = vec![e];
        let mut visited = HashSet::new();
        while let Some(n) = stack.pop() {
            if !visited.insert(n) {
                continue;
            }
            if state_only(netlist, prefix, &controls, n, &mut state) {
                if seen.insert(n) {
                    watched.push(n);
                }
                continue;
            }
            // Mixed: look through the gate that computes it
            let Some(d) = netlist.nets[n.0 as usize].driver else {
                continue;
            };
            let cell = &netlist.cells[d.0 as usize];
            if cell.path.starts_with(prefix)
                && cell.clock.is_none()
                && !is_detector(cell)
                && !controls.contains(&n)
            {
                stack.extend(cell.inputs.iter().copied());
            }
        }
    }
    watched
}

/// Whether `net` is computed from block `prefix`'s registers (and
/// constants) alone
fn state_only(
    netlist: &GateNetlist,
    prefix: &str,
    controls: &HashSet<GateNetId>,
    net: GateNetId,
    memo: &mut HashMap<GateNetId, bool>,
) -> bool {
    if let Some(&v) = memo.get(&net) {
        return v;
    }
    // Pending: a loop (a latch) counts as not state alone
    memo.insert(net, false);
    let v = match netlist.nets[net.0 as usize].driver {
        None => false,
        Some(_) if controls.contains(&net) => false,
        Some(d) => {
            let cell = &netlist.cells[d.0 as usize];
            if !cell.path.starts_with(prefix) || is_detector(cell) {
                false
            } else if let Some(k) = cell.clock {
                controls.contains(&k)
            } else {
                cell.inputs
                    .iter()
                    .all(|&i| state_only(netlist, prefix, controls, i, memo))
            }
        }
    };
    memo.insert(net, v);
    v
}

/// The nets block `prefix`'s canary latches take (what [`watched_nets`]
/// gave when they were built)
pub fn canary_nets(netlist: &GateNetlist, prefix: &str) -> Vec<GateNetId> {
    let latch = format!("{prefix}{DETECT_PATH}.c");
    netlist
        .cells
        .iter()
        .filter(|c| {
            is_detector(c)
                && c.path
                    .strip_prefix(&latch)
                    .is_some_and(|i| i.bytes().all(|b| b.is_ascii_digit()))
        })
        .filter_map(|c| c.inputs.get(CANARY_NET_PIN).copied())
        .collect()
}

/// Whether `cell` belongs to a block's detectors or governor
pub fn is_detector(cell: &Cell) -> bool {
    cell.source_op.as_deref() == Some(DETECT_OP)
}

/// The gate of block `prefix` that sets its error latches, if it has
/// detectors: `[fast, late, late, late]`
pub fn set_gate<'a>(netlist: &'a GateNetlist, prefix: &str) -> Option<&'a Cell> {
    let path = format!("{prefix}{DETECT_PATH}{SET_SUFFIX}");
    netlist.cells.iter().find(|c| c.path == path)
}

/// The outputs of every error latch: each holds a step's verdict and is
/// read only by the governor on a later `go`, so no check but "detector
/// settle" times them
pub fn error_outputs(netlist: &GateNetlist) -> HashSet<GateNetId> {
    let names = [ERR_EVEN, ERR_ODD].map(|n| format!("{DETECT_PATH}.{n}"));
    netlist
        .cells
        .iter()
        .filter(|c| is_detector(c) && names.iter().any(|n| c.path.ends_with(n.as_str())))
        .flat_map(|c| c.outputs.iter().copied())
        .collect()
}

/// A LUT like `template` whose inputs may read its own output
/// ([`FEEDBACK`]): a latch
fn add_feedback_lut(
    netlist: &mut GateNetlist,
    template: &Cell,
    path: String,
    inputs: Vec<GateNetId>,
    init: u64,
) -> GateNetId {
    let out = add_lut(netlist, template, path, DETECT_OP, inputs, init);
    let cell = netlist.cells.last_mut().expect("the LUT just added");
    for input in cell.inputs.iter_mut().filter(|n| **n == FEEDBACK) {
        *input = out;
    }
    out
}

/// A register like `template` (a plain D register with reset) named `path`,
/// clocked by `clock`, taking `d`
fn add_register(
    netlist: &mut GateNetlist,
    template: &Cell,
    path: String,
    clock: GateNetId,
    d: GateNetId,
) -> GateNetId {
    let out = netlist.add_net(GateNet::new(GateNetId(0), format!("{path}_q")));
    let mut cell = template.clone();
    cell.id = CellId(0);
    cell.path = path;
    cell.source_op = Some(DETECT_OP.to_string());
    cell.inputs = vec![d];
    cell.outputs = vec![out];
    cell.clock = Some(clock);
    netlist.add_cell(cell);
    out
}

/// Build block `prefix`'s detectors and governor; the number of nets
/// watched
fn build(
    netlist: &mut GateNetlist,
    prefix: &str,
    go: &MatchedDelay,
    done: &MatchedDelay,
) -> Result<usize, &'static str> {
    let lut = netlist
        .cells
        .iter()
        .find(|c| {
            c.path.starts_with(prefix)
                && c.path.ends_with(".st_latch")
                && c.lut_init.is_some()
                && c.inputs.len() == 4
        })
        .ok_or("no single-LUT step latch to copy LUTs from")?
        .clone();
    // A plain D register with the block's reset (clears to 0: the governor
    // starts on the safe delay)
    let reg = netlist
        .cells
        .iter()
        .find(|c| {
            c.path.starts_with(prefix)
                && c.clock == Some(go.control)
                && c.reset.is_some()
                && c.inputs.len() == 1
                && c.outputs.len() == 1
        })
        .ok_or("no register with a reset on go to copy")?
        .clone();
    if done.chain.is_empty() {
        return Err("its done delay has no chain");
    }
    let watched = watched_nets(netlist, prefix);
    if watched.is_empty() {
        return Err("nothing for done to wait for");
    }
    let detect = format!("{prefix}{DETECT_PATH}");
    let lut_of = |netlist: &mut GateNetlist, path: String, inputs: Vec<GateNetId>, init: u64| {
        add_lut(netlist, &lut, path, DETECT_OP, inputs, init)
    };

    // The canary and the guard band after it (routed timing sizes both)
    let canary = add_matched_delay(
        netlist,
        done,
        go.control,
        &format!("{prefix}{CANARY_PATH}"),
        (done.chain.len() * 3 / 5).max(1),
    );
    let fast = add_matched_delay(
        netlist,
        done,
        canary,
        &format!("{prefix}{FAST_PATH}"),
        (done.chain.len() / 10).max(1),
    );

    // Canary latches: open while the canary is low, holding from its rise
    // until `go` falls. Built from LUTs (no new clock), like everything
    // below but the governor's registers, which are on `go`.
    let latch = lut4(|a| {
        let (en, d, q) = (a & 1 != 0, a & 2 != 0, a & 4 != 0);
        if en {
            q
        } else {
            d
        }
    });
    let canaries: Vec<(GateNetId, GateNetId)> = watched
        .iter()
        .enumerate()
        .map(|(i, &w)| {
            let q = add_feedback_lut(
                netlist,
                &lut,
                format!("{detect}.c{i}"),
                vec![canary, w, FEEDBACK, FEEDBACK],
                latch,
            );
            (q, w)
        })
        .collect();
    // The differences between them and the nets, ORed
    let xor2 = lut4(|a| ((a & 1) ^ (a >> 1 & 1)) | ((a >> 2 & 1) ^ (a >> 3 & 1)) != 0);
    let mut level: Vec<GateNetId> = canaries
        .chunks(2)
        .enumerate()
        .map(|(k, pair)| {
            let (c0, w0) = pair[0];
            let (c1, w1) = *pair.last().expect("a chunk is never empty");
            lut_of(
                netlist,
                format!("{detect}.x{k}"),
                vec![c0, w0, c1, w1],
                xor2,
            )
        })
        .collect();
    let mut depth = 0;
    while level.len() > 1 {
        level = level
            .chunks(4)
            .enumerate()
            .map(|(k, group)| {
                let inputs = (0..4).map(|j| group[j.min(group.len() - 1)]).collect();
                lut_of(
                    netlist,
                    format!("{detect}.or{depth}_{k}"),
                    inputs,
                    lut4(|a| a != 0),
                )
            })
            .collect();
        depth += 1;
    }
    let late = level[0];
    // A late net, seen once the fast delay is up (until `go` falls: the
    // canary, and the fast delay after it, fall with it before the latches
    // can open and change the compare). The fast delay, not `done`: on the
    // safe delay `done` may come before the canary, while the compare is
    // still catching up with nets that changed just before it.
    let set = lut_of(
        netlist,
        format!("{detect}{SET_SUFFIX}"),
        vec![fast, late, late, late],
        lut4(|a| a & 3 == 3),
    );
    // Two sticky error latches, one for the steps of each parity: a step
    // sets its own, the governor reads it on the next `go`, which flips the
    // parity, and it stays cleared through the step after. The parity
    // register comes first (its input is wired below).
    let parity = add_register(netlist, &reg, format!("{detect}.p"), go.control, set);
    let flip = lut_of(
        netlist,
        format!("{detect}.p_next"),
        vec![parity, parity, parity, parity],
        lut4(|a| a & 1 == 0),
    );
    set_register_input(netlist, &format!("{detect}.p"), flip);
    let sticky = |netlist: &mut GateNetlist, name: &str, on: bool| {
        add_feedback_lut(
            netlist,
            &lut,
            format!("{detect}.{name}"),
            vec![set, parity, FEEDBACK, FEEDBACK],
            lut4(|a| {
                let (s, p, q) = (a & 1 != 0, a & 2 != 0, a & 4 != 0);
                p == on && (s || q)
            }),
        )
    };
    let err0 = sticky(netlist, ERR_EVEN, false);
    let err1 = sticky(netlist, ERR_ODD, true);
    let err = lut_of(
        netlist,
        format!("{detect}.err"),
        vec![parity, err0, err1, err1],
        lut4(|a| if a & 1 != 0 { a & 4 != 0 } else { a & 2 != 0 }),
    );

    // The governor: a count of clean steps and the selector, on `go`. The
    // registers' outputs are made first (their inputs are wired below).
    let count: Vec<GateNetId> = (0..3)
        .map(|b| add_register(netlist, &reg, format!("{detect}.n{b}"), go.control, err))
        .collect();
    let select = add_register(netlist, &reg, format!("{detect}.sel"), go.control, err);
    for b in 0..3usize {
        let next = lut_of(
            netlist,
            format!("{detect}.n{b}_next"),
            vec![err, count[0], count[1], count[2]],
            count_next_init(b),
        );
        let path = format!("{detect}.n{b}");
        set_register_input(netlist, &path, next);
    }
    let full = lut_of(
        netlist,
        format!("{detect}.full"),
        vec![count[0], count[1], count[2], count[2]],
        lut4(|a| a & 7 == 7),
    );
    // inputs [err, sel, full, full]: off after an error, else on once the
    // count is full (and kept on)
    let select_next = lut_of(
        netlist,
        format!("{detect}.sel_next"),
        vec![err, select, full, full],
        lut4(|a| a & 1 == 0 && a & 6 != 0),
    );
    set_register_input(netlist, &format!("{detect}.sel"), select_next);

    // `done` becomes `go & (sel ? fast : chain)`
    let and = &mut netlist.cells[done.and_cell.0 as usize];
    let mut inputs = vec![and.inputs[0], and.inputs[1], fast, fast];
    inputs[DONE_SELECT_PIN] = select;
    *and = Cell {
        id: and.id,
        path: and.path.clone(),
        source_op: Some(MATCHED_DELAY_OP.to_string()),
        inputs,
        outputs: and.outputs.clone(),
        lut_init: Some(select_init()),
        clock: None,
        reset: None,
        ..lut
    };
    Ok(watched.len())
}

/// Bit `b` of the governor's next count over `[err, n0, n1, n2]`: 0 after
/// an error, else the count plus one, held at its top
fn count_next_init(b: usize) -> u64 {
    lut4(|a| {
        let v = a >> 1 & 7;
        a & 1 == 0 && (if v == 7 { 7 } else { v + 1 }) >> b & 1 == 1
    })
}

/// `done`'s selecting LUT over `[go, chain, fast, sel]`: `go & (sel ? fast
/// : chain)`
fn select_init() -> u64 {
    lut4(|a| a & 1 != 0 && if a & 8 != 0 { a & 4 != 0 } else { a & 2 != 0 })
}

/// Wire `d` into the register named `path`
fn set_register_input(netlist: &mut GateNetlist, path: &str, d: GateNetId) {
    if let Some(cell) = netlist.cells.iter_mut().rev().find(|c| c.path == path) {
        cell.inputs = vec![d];
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::ncl_bundle::{
        check_matched_delays, is_report_only, size_matched_delays, CANARY, DETECTOR,
        DETECTOR_SETTLE,
    };
    use crate::ncl_measure::tests::{block, Delays};

    #[test]
    fn a_block_gets_detectors_and_their_delays_sized() {
        let mut nl = block(true);
        let report = add_late_detectors(&mut nl);
        // Both registers' inputs (one also the block's output) and `ready`
        assert_eq!(report.watched.get("top.a."), Some(&3), "{report:?}");
        let done = nl
            .cells
            .iter()
            .find(|c| c.path == "top.a.ncl_bundle.done.mdly0_and")
            .unwrap();
        assert_eq!(
            nl.nets[done.inputs[DONE_FAST_PIN].0 as usize].name,
            "top.a.ncl_bundle.fast.mdly0_q"
        );
        assert_eq!(
            nl.nets[done.inputs[DONE_SELECT_PIN].0 as usize].name,
            "top.a.ncl_bundle.detect.sel_q"
        );
        size_matched_delays(&mut nl, &Delays, 0);
        let checks = check_matched_delays(&nl, &Delays);
        for times in [CANARY, DETECTOR, DETECTOR_SETTLE] {
            assert!(
                checks.iter().any(|c| c.times == times),
                "no {times}: {checks:?}"
            );
        }
        for c in &checks {
            assert!(is_report_only(c.times) || c.slack_ps() >= 0, "{c:?}");
        }
        // `done`'s own checks still time only the block (not the detectors)
        let own = checks
            .iter()
            .find(|c| c.delay_path == "top.a.ncl_bundle.done.mdly0_and" && c.times == "next state")
            .expect("done's own next state check");
        let canary = checks.iter().find(|c| c.times == CANARY).unwrap();
        assert!(canary.data_ps >= own.data_ps, "{canary:?}\n{own:?}");
        // A second pass leaves the block alone
        assert!(add_late_detectors(&mut nl).watched.is_empty());
    }

    #[test]
    fn the_governor_counts_clean_steps_and_resets_on_an_error() {
        let step = |err: u32, v: u32| -> u32 {
            (0..3)
                .map(|b| ((count_next_init(b) >> (err | v << 1) & 1) as u32) << b)
                .sum()
        };
        assert_eq!(step(0, 0), 1);
        assert_eq!(step(0, 6), 7);
        assert_eq!(step(0, 7), 7);
        assert_eq!(step(1, 5), 0);
    }

    #[test]
    fn the_selecting_done_picks_the_fast_delay_only_when_selected() {
        let init = select_init();
        let at = |go: u32, chain: u32, fast: u32, sel: u32| {
            init >> (go | chain << 1 | fast << 2 | sel << 3) & 1 == 1
        };
        assert!(!at(0, 1, 1, 0) && !at(0, 1, 1, 1), "low without go");
        assert!(at(1, 1, 0, 0) && !at(1, 0, 1, 0), "safe: the chain");
        assert!(at(1, 0, 1, 1) && !at(1, 1, 0, 1), "fast: the fast delay");
    }
}
