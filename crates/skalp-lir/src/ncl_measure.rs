//! Measured nets inside bundled-data async blocks
//!
//! A self-timed block's `done` is a matched delay sized to cover every path
//! of its step: the chain of LUTs must outlast the paths at the slow corner
//! while it runs at the fast one, because on silicon each kind of delay sits
//! at its own point between the corners. Routing wires and LUTs sit far
//! apart (on one measured part, LUTs near half the slow corner and medium
//! wires at it), so a path with long wires on it costs the chain the most
//! margin.
//!
//! A measured net takes that wire out of what the chain covers. The net is
//! sent dual-rail over its long wire and the far end detects when it has
//! arrived, so the wire's delay is observed instead of predicted. A block's
//! registers load on `go`, and its paths from them must settle before
//! `done`; the next `go` loads what they computed. So the rails must hold
//! the net's value from when it settles until the next `go` has loaded it,
//! and only then return to zero:
//!
//! * an **encode delay** (`ncl_bundle.measure_en`, a matched delay of `go`)
//!   rises once the net has settled at its source after the registers
//!   loaded; it covers only the net's own fan-in cone, which is local;
//! * `open` ([`MEASURE_OP`]) is the encode delay or the block's reset, and
//!   `clear` is a short **clear delay** of `go` (`ncl_bundle.measure_clr`)
//!   until the encode delay rises: once the next `go` has reached the
//!   registers, over the clock network, and they have loaded. (`seen`, set
//!   by the encode delay and held while the clear delay is high, stands in
//!   for the encode delay there, so `clear` cannot glitch when `go` falls);
//! * two **encoders** (`ncl_bundle.measure.t<i>` and `.f<i>`,
//!   [`MEASURE_ENCODE_OP`]) are latches with a clear: while `open` they
//!   follow the net (true rail) or its complement (false rail), otherwise
//!   they hold, and `clear` zeroes them. The far sinks read the true rail.
//!   During reset they follow the net, so the first `go` loads the right
//!   values;
//! * **completion detection** ([`MEASURE_OP`]): an OR of each net's rails,
//!   next to its sinks, and an AND tree over the block's nets;
//! * a **tail delay** (`ncl_bundle.measure_tail`, a matched delay of the
//!   completion) covers the logic between the measured nets and the
//!   registers, and `done` waits for it as well as for its own chain.
//!
//! Only nets computed from the block's own registers can be measured (they
//! hold still from when they settle until the next `go`), and only where
//! their sinks feed nothing but those registers (everything else, such as
//! the block's outputs and its `ready`, is read at other times). A net
//! downstream or upstream of another measured net is left alone.
//!
//! [`long_nets`] finds the candidates in a routed netlist (any net with a
//! long routed wire to a sink inside a self-timed block) and
//! [`measure_long_nets`] builds the measurement for them. The bundle checks
//! (`ncl_bundle`) then size the encode delay against the nets' fan-in
//! ("measure encode") and against the rails' clearing ("measure clear"),
//! the clear delay so the rails clear only after the registers have loaded
//! them ("measure hold"), and the tail delay against what follows them
//! ("next state" against the tail).

use crate::gate_netlist::{
    Cell, CellId, GateNet, GateNetId, GateNetlist, MATCHED_DELAY_OP, MEASURE_ENCODE_OP, MEASURE_OP,
};
use crate::ncl_bundle::{find_matched_delays, MatchedDelay};
use crate::timed_sim::DelayAnnotation;
use std::collections::{BTreeMap, HashMap, HashSet, VecDeque};

/// Path, under a block's prefix, of the matched delay that encodes the
/// block's measured nets (its cells are `<this>.mdly0_<k>` and `_and`)
pub const MEASURE_EN_PATH: &str = "ncl_bundle.measure_en";
/// Path, under a block's prefix, of the matched delay of `go` that clears
/// the rails once the registers have loaded them
pub const MEASURE_CLEAR_PATH: &str = "ncl_bundle.measure_clr";
/// Path, under a block's prefix, of the matched delay after the completion
/// of the block's measured nets
pub const MEASURE_TAIL_PATH: &str = "ncl_bundle.measure_tail";
/// Path, under a block's prefix, of the encoders and the completion tree
pub const MEASURE_PATH: &str = "ncl_bundle.measure";

/// Most cells a measured net's fan-out cone may reach before it is given up
const CONE_LIMIT: usize = 20_000;

/// Truth table of a 4-input LUT computing `f` of its address (bit `k` of
/// the address is input `k`)
fn lut4(f: impl Fn(u32) -> bool) -> u64 {
    (0..16u32)
        .filter(|&a| f(a))
        .fold(0, |init, a| init | 1 << a)
}

/// Input of an encoder that `open` drives
pub const ENCODER_OPEN_PIN: usize = 0;
/// Input of an encoder that the measured net drives
pub const ENCODER_NET_PIN: usize = 1;
/// Input of an encoder that `clear` drives
pub const ENCODER_CLEAR_PIN: usize = 3;

/// One rail's encoder over `[open, n, own, clear]`: while `open`, the net
/// at its value `want`; otherwise its own output, or zero with `clear`
fn encoder_init(want: bool) -> u64 {
    lut4(|a| {
        let open = a & 1 != 0;
        let n = a & 2 != 0;
        let own = a & 4 != 0;
        let clear = a & 8 != 0;
        if open {
            n == want
        } else {
            own && !clear
        }
    })
}

/// A net with a long routed wire inside a self-timed block
#[derive(Debug, Clone, PartialEq)]
pub struct LongNet {
    /// The block's prefix (`top.u.`)
    pub block: String,
    /// The net's name
    pub net: String,
    /// Its sinks with a long wire: cell path and input pin
    pub sinks: Vec<(String, usize)>,
    /// The longest of those wires at the corner they were taken from, ps
    pub wire_ps: i64,
}

/// The `go` and `done` delays of each self-timed block, by prefix
fn step_delays(netlist: &GateNetlist) -> BTreeMap<String, (MatchedDelay, MatchedDelay)> {
    let matched = find_matched_delays(netlist);
    let mut blocks = BTreeMap::new();
    for go in matched.iter().filter(|m| {
        netlist.cells[m.and_cell.0 as usize]
            .path
            .ends_with("ncl_bundle.go.mdly0_and")
    }) {
        let done = matched.iter().find(|m| {
            m.prefix == go.prefix
                && m.source == go.control
                && netlist.cells[m.and_cell.0 as usize]
                    .path
                    .ends_with("ncl_bundle.done.mdly0_and")
        });
        if let Some(done) = done {
            blocks.insert(go.prefix.clone(), (go.clone(), done.clone()));
        }
    }
    blocks
}

/// Nets of `routed` (with delays `delays`, at the slow corner say) whose
/// wire to a sink inside a self-timed block is at least `min_ps`, longest
/// first
pub fn long_nets(routed: &GateNetlist, delays: &DelayAnnotation, min_ps: i64) -> Vec<LongNet> {
    let blocks = step_delays(routed);
    let mut found: HashMap<GateNetId, LongNet> = HashMap::new();
    for cell in &routed.cells {
        if cell.is_kept() {
            continue;
        }
        let Some(block) = blocks.keys().find(|p| cell.path.starts_with(p.as_str())) else {
            continue;
        };
        let Some(d) = delays.cells.get(cell.id.0 as usize) else {
            continue;
        };
        for (pin, &net) in cell.inputs.iter().enumerate() {
            let ps = d.wire_ps.get(pin).copied().unwrap_or(0);
            if ps < min_ps {
                continue;
            }
            let n = &routed.nets[net.0 as usize];
            let Some(driver) = n.driver.map(|d| &routed.cells[d.0 as usize]) else {
                continue;
            };
            if !driver.path.starts_with(block.as_str()) || driver.is_kept() {
                continue;
            }
            let entry = found.entry(net).or_insert_with(|| LongNet {
                block: block.clone(),
                net: n.name.clone(),
                sinks: Vec::new(),
                wire_ps: 0,
            });
            entry.sinks.push((cell.path.clone(), pin));
            entry.wire_ps = entry.wire_ps.max(ps);
        }
    }
    let mut nets: Vec<LongNet> = found.into_values().collect();
    nets.sort_by(|a, b| b.wire_ps.cmp(&a.wire_ps).then_with(|| a.net.cmp(&b.net)));
    nets
}

/// What [`measure_long_nets`] did
#[derive(Debug, Clone, Default, PartialEq)]
pub struct MeasureReport {
    /// Nets measured, by block prefix
    pub measured: BTreeMap<String, usize>,
    /// Candidates whose fan-out reaches more than the block's registers
    pub not_to_registers: usize,
    /// Candidates computed from more than the block's registers
    pub not_from_registers: usize,
    /// Candidates upstream or downstream of a measured net
    pub nested: usize,
    /// Candidates not found in the netlist by name
    pub not_found: usize,
}

/// The cells `sinks` reach through combinational logic, if every path ends
/// at a register of block `prefix` clocked by `go`
fn cone_to_registers(
    netlist: &GateNetlist,
    prefix: &str,
    go: GateNetId,
    sinks: &[CellId],
) -> Option<HashSet<CellId>> {
    let mut seen: HashSet<CellId> = HashSet::new();
    let mut queue: VecDeque<CellId> = sinks.iter().copied().collect();
    while let Some(id) = queue.pop_front() {
        if !seen.insert(id) {
            continue;
        }
        if seen.len() > CONE_LIMIT {
            return None;
        }
        let cell = &netlist.cells[id.0 as usize];
        if !cell.path.starts_with(prefix) || cell.is_kept() {
            tracing::debug!("measure: cone reaches {} (outside or kept)", cell.path);
            return None;
        }
        if let Some(clock) = cell.clock {
            // A plain register of this strobe ends the path; a RAM or DSP
            // may also have combinational outputs, and another strobe's
            // register is read at another time
            if clock != go || cell.ram_ports().is_some() || cell.dsp_ports().is_some() {
                tracing::debug!("measure: cone reaches {} (not a register of go)", cell.path);
                return None;
            }
            continue;
        }
        for &out in &cell.outputs {
            let net = &netlist.nets[out.0 as usize];
            if net.is_output {
                tracing::debug!("measure: cone reaches output {}", net.name);
                return None;
            }
            for &(next, _) in &net.fanout {
                queue.push_back(next);
            }
        }
    }
    Some(seen)
}

/// The combinational fan-in cone of `net` inside `prefix`, if it is
/// computed only from the block's registers clocked by `go` (and constants)
fn fan_in_from_registers(
    netlist: &GateNetlist,
    prefix: &str,
    go: GateNetId,
    net: GateNetId,
) -> Option<HashSet<CellId>> {
    let mut seen = HashSet::new();
    let mut queue = VecDeque::from([net]);
    while let Some(n) = queue.pop_front() {
        let Some(d) = netlist.nets[n.0 as usize].driver else {
            // An undriven net is a block input (or a design input)
            tracing::debug!(
                "measure: {} reads an input",
                netlist.nets[net.0 as usize].name
            );
            return None;
        };
        let cell = &netlist.cells[d.0 as usize];
        if !cell.path.starts_with(prefix) || cell.is_kept() {
            tracing::debug!(
                "measure: {} reads {} (outside or kept)",
                netlist.nets[net.0 as usize].name,
                cell.path
            );
            return None;
        }
        if let Some(clock) = cell.clock {
            if clock != go || cell.ram_ports().is_some() || cell.dsp_ports().is_some() {
                tracing::debug!(
                    "measure: {} reads {} (not a register of go)",
                    netlist.nets[net.0 as usize].name,
                    cell.path
                );
                return None;
            }
            continue;
        }
        if seen.insert(d) {
            if seen.len() > CONE_LIMIT {
                return None;
            }
            queue.extend(cell.inputs.iter().copied());
        }
    }
    Some(seen)
}

/// Measure up to `max_per_block` of `candidates` (from [`long_nets`] on a
/// routed copy of `netlist`, matched to it by name) in each block: see the
/// module notes. A block that already has measured nets is left as it is.
pub fn measure_long_nets(
    netlist: &mut GateNetlist,
    candidates: &[LongNet],
    max_per_block: usize,
) -> MeasureReport {
    let mut report = MeasureReport::default();
    let blocks = step_delays(netlist);
    let net_ids: HashMap<&str, GateNetId> = netlist
        .nets
        .iter()
        .enumerate()
        .map(|(i, n)| (n.name.as_str(), GateNetId(i as u32)))
        .collect();
    let cell_ids: HashMap<&str, CellId> = netlist
        .cells
        .iter()
        .map(|c| (c.path.as_str(), c.id))
        .collect();
    let mut chosen: BTreeMap<String, Vec<(GateNetId, Vec<(CellId, usize)>)>> = BTreeMap::new();
    let mut cones: HashMap<String, (HashSet<CellId>, HashSet<CellId>)> = HashMap::new();
    for cand in candidates {
        let Some((go, _)) = blocks.get(&cand.block) else {
            report.not_found += 1;
            continue;
        };
        let already = netlist.cells.iter().any(|c| {
            c.path.starts_with(&cand.block) && c.source_op.as_deref() == Some(MEASURE_ENCODE_OP)
        });
        if already {
            continue;
        }
        let picks = chosen.entry(cand.block.clone()).or_default();
        if picks.len() >= max_per_block {
            continue;
        }
        let Some(&net) = net_ids.get(cand.net.as_str()) else {
            report.not_found += 1;
            continue;
        };
        let sinks: Vec<(CellId, usize)> = cand
            .sinks
            .iter()
            .filter_map(|(path, pin)| {
                let id = *cell_ids.get(path.as_str())?;
                (netlist.cells[id.0 as usize].inputs.get(*pin) == Some(&net)).then_some((id, *pin))
            })
            .collect();
        if sinks.is_empty() {
            report.not_found += 1;
            continue;
        }
        let sink_cells: Vec<CellId> = sinks.iter().map(|&(c, _)| c).collect();
        let Some(cone) = cone_to_registers(netlist, &cand.block, go.control, &sink_cells) else {
            report.not_to_registers += 1;
            continue;
        };
        let Some(fan) = fan_in_from_registers(netlist, &cand.block, go.control, net) else {
            report.not_from_registers += 1;
            continue;
        };
        let (down, up) = cones.entry(cand.block.clone()).or_default();
        // Not after a measured net (its input would settle from a rail),
        // nor before one (that one's input would)
        if fan.iter().any(|c| down.contains(c)) || cone.iter().any(|c| up.contains(c)) {
            report.nested += 1;
            continue;
        }
        down.extend(cone);
        up.extend(fan);
        picks.push((net, sinks));
    }
    for (block, picks) in chosen {
        if picks.is_empty() {
            continue;
        }
        let (go, done) = blocks[&block].clone();
        if build(netlist, &block, &go, &done, &picks).is_some() {
            report.measured.insert(block, picks.len());
        }
    }
    netlist.rebuild_net_connectivity();
    report
}

/// A new matched delay of `source` named `<prefix><path>.mdly0_*` with
/// `stages` stages, built like `template` (whose first stage is a buffer of
/// its source and whose AND is two-input). Returns its output.
fn add_matched_delay(
    netlist: &mut GateNetlist,
    template: &MatchedDelay,
    source: GateNetId,
    name: &str,
    stages: usize,
) -> GateNetId {
    let first = netlist.cells[template.chain[0].0 as usize].clone();
    let and = netlist.cells[template.and_cell.0 as usize].clone();
    let mut prev = source;
    for k in 0..stages.max(1) {
        let out = netlist.add_net(GateNet::new(GateNetId(0), format!("{name}.mdly0_n{k}")));
        let mut stage = if k == 0 { first.clone() } else { and.clone() };
        stage.id = CellId(0);
        stage.path = format!("{name}.mdly0_{k}");
        stage.inputs = if k == 0 {
            vec![source]
        } else {
            vec![source, prev]
        };
        stage.outputs = vec![out];
        netlist.add_cell(stage);
        prev = out;
    }
    let out = netlist.add_net(GateNet::new(GateNetId(0), format!("{name}.mdly0_q")));
    let mut cell = and;
    cell.id = CellId(0);
    cell.path = format!("{name}.mdly0_and");
    cell.inputs = vec![source, prev];
    cell.outputs = vec![out];
    netlist.add_cell(cell);
    out
}

/// A 4-input LUT like `template` named `path`, of `op`
fn add_lut(
    netlist: &mut GateNetlist,
    template: &Cell,
    path: String,
    op: &str,
    inputs: Vec<GateNetId>,
    init: u64,
) -> GateNetId {
    let out = netlist.add_net(GateNet::new(GateNetId(0), format!("{path}_q")));
    let mut cell = template.clone();
    cell.id = CellId(0);
    cell.path = path;
    cell.source_op = Some(op.to_string());
    cell.inputs = inputs;
    cell.outputs = vec![out];
    cell.lut_init = Some(init);
    cell.clock = None;
    cell.reset = None;
    netlist.add_cell(cell);
    out
}

/// Build the measurement of `picks` in block `prefix` (see the module
/// notes). Needs the block's single-LUT step latch as the template for its
/// LUTs; `None` without one.
fn build(
    netlist: &mut GateNetlist,
    prefix: &str,
    go: &MatchedDelay,
    done: &MatchedDelay,
    picks: &[(GateNetId, Vec<(CellId, usize)>)],
) -> Option<()> {
    let lut = netlist
        .cells
        .iter()
        .find(|c| {
            c.path.starts_with(prefix)
                && c.path.ends_with(".st_latch")
                && c.lut_init.is_some()
                && c.inputs.len() == 4
        })?
        .clone();
    if done.chain.is_empty() {
        return None;
    }
    // Start the new delays at a share of `done` (routed timing sizes them)
    let en = add_matched_delay(
        netlist,
        done,
        go.control,
        &format!("{prefix}{MEASURE_EN_PATH}"),
        done.chain.len() / 2,
    );
    // The block's reset, from its registers: the rails follow their nets
    // during it
    let reset = {
        let mut count: HashMap<GateNetId, usize> = HashMap::new();
        for c in netlist
            .cells
            .iter()
            .filter(|c| c.path.starts_with(prefix) && c.clock == Some(go.control))
        {
            if let Some(r) = c.reset {
                *count.entry(r).or_default() += 1;
            }
        }
        count
            .into_iter()
            .max_by_key(|&(r, n)| (n, r.0))
            .map(|(r, _)| r)
    };
    let open = match reset {
        Some(rst) => add_lut(
            netlist,
            &lut,
            format!("{prefix}{MEASURE_PATH}.open"),
            MEASURE_OP,
            vec![en, rst, rst, rst],
            lut4(|a| a & 3 != 0),
        ),
        None => en,
    };
    let after_go = add_matched_delay(
        netlist,
        done,
        go.control,
        &format!("{prefix}{MEASURE_CLEAR_PATH}"),
        1,
    );
    // `clear` must pulse only after `go` rises: when `go` falls, the clear
    // delay and the encode delay both fall, in either order, and a plain
    // `after_go & !en` would glitch if the encode delay fell first. So it
    // reads `seen` instead: set by the encode delay and held while the
    // clear delay is high, it only falls after the clear delay has.
    let seen = netlist.add_net(GateNet::new(
        GateNetId(0),
        format!("{prefix}{MEASURE_PATH}.seen_q"),
    ));
    {
        let mut cell = lut.clone();
        cell.id = CellId(0);
        cell.path = format!("{prefix}{MEASURE_PATH}.seen");
        cell.source_op = Some(MEASURE_OP.to_string());
        cell.inputs = vec![en, after_go, seen, seen];
        cell.outputs = vec![seen];
        cell.lut_init = Some(lut4(|a| a & 1 != 0 || a & 6 == 6));
        cell.clock = None;
        cell.reset = None;
        netlist.add_cell(cell);
    }
    let clear = add_lut(
        netlist,
        &lut,
        format!("{prefix}{MEASURE_PATH}.clear"),
        MEASURE_OP,
        vec![after_go, seen, seen, seen],
        lut4(|a| a & 3 == 1),
    );
    let mut complete = Vec::new();
    for (i, (net, sinks)) in picks.iter().enumerate() {
        let mut rails = Vec::new();
        for (rail, want) in [("t", true), ("f", false)] {
            let own = netlist.add_net(GateNet::new(
                GateNetId(0),
                format!("{prefix}{MEASURE_PATH}.{rail}{i}_q"),
            ));
            let mut cell = lut.clone();
            cell.id = CellId(0);
            cell.path = format!("{prefix}{MEASURE_PATH}.{rail}{i}");
            cell.source_op = Some(MEASURE_ENCODE_OP.to_string());
            let mut inputs = vec![open, *net, own, clear];
            inputs[ENCODER_OPEN_PIN] = open;
            inputs[ENCODER_NET_PIN] = *net;
            inputs[ENCODER_CLEAR_PIN] = clear;
            cell.inputs = inputs;
            cell.outputs = vec![own];
            cell.lut_init = Some(encoder_init(want));
            cell.clock = None;
            cell.reset = None;
            netlist.add_cell(cell);
            rails.push(own);
        }
        let (t, f) = (rails[0], rails[1]);
        for &(cell, pin) in sinks {
            netlist.cells[cell.0 as usize].inputs[pin] = t;
        }
        complete.push(add_lut(
            netlist,
            &lut,
            format!("{prefix}{MEASURE_PATH}.c{i}"),
            MEASURE_OP,
            vec![t, f, f, f],
            lut4(|a| a & 3 != 0),
        ));
    }
    // The AND tree over the nets' completions
    let mut level = 0;
    while complete.len() > 1 {
        complete = complete
            .chunks(4)
            .enumerate()
            .map(|(k, group)| {
                let inputs = (0..4).map(|j| group[j.min(group.len() - 1)]).collect();
                add_lut(
                    netlist,
                    &lut,
                    format!("{prefix}{MEASURE_PATH}.all{level}_{k}"),
                    MEASURE_OP,
                    inputs,
                    lut4(|a| a == 15),
                )
            })
            .collect();
        level += 1;
    }
    let tail = add_matched_delay(
        netlist,
        done,
        complete[0],
        &format!("{prefix}{MEASURE_TAIL_PATH}"),
        done.chain.len() / 4,
    );
    // `done` waits for the tail as well: its AND becomes a 4-input LUT,
    // `go & chain & tail` (the tail on two inputs)
    let and = &mut netlist.cells[done.and_cell.0 as usize];
    let path = and.path.clone();
    let (source, chain) = (and.inputs[0], and.inputs[1]);
    let outputs = and.outputs.clone();
    *and = Cell {
        id: and.id,
        path,
        source_op: Some(MATCHED_DELAY_OP.to_string()),
        inputs: vec![source, chain, tail, tail],
        outputs,
        lut_init: Some(lut4(|a| a & 7 == 7)),
        clock: None,
        reset: None,
        ..lut
    };
    Some(())
}

/// The rails of block `prefix`'s measured nets (the encoders' outputs)
pub fn measured_rails(netlist: &GateNetlist, prefix: &str) -> HashSet<GateNetId> {
    netlist
        .cells
        .iter()
        .filter(|c| c.path.starts_with(prefix) && c.source_op.as_deref() == Some(MEASURE_ENCODE_OP))
        .flat_map(|c| c.outputs.iter().copied())
        .collect()
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::gate_netlist::STEP_CONTROL_OP;
    use crate::ncl_bundle::{
        check_matched_delays, is_report_only, size_matched_delays, BundleDelays, MEASURE_CLEAR,
        MEASURE_ENCODE, MEASURE_HOLD,
    };

    fn net(netlist: &mut GateNetlist, name: &str) -> GateNetId {
        netlist.add_net(GateNet::new(GateNetId(0), name.into()))
    }

    fn lut(netlist: &mut GateNetlist, path: &str, inputs: Vec<GateNetId>, out: GateNetId) {
        let mut cell = Cell::new_comb(
            CellId(0),
            "LUT4".into(),
            "test".into(),
            0.0,
            path.into(),
            inputs,
            vec![out],
        );
        cell.lut_init = Some(0x8000);
        netlist.add_cell(cell);
    }

    /// A matched delay `<prefix>ncl_bundle.<name>` of `from` with `stages`
    /// stages, driving `out`
    fn delay(
        netlist: &mut GateNetlist,
        prefix: &str,
        name: &str,
        from: GateNetId,
        out: GateNetId,
        stages: usize,
    ) {
        let mut prev = from;
        for k in 0..=stages {
            let last = k == stages;
            let o = if last {
                out
            } else {
                net(netlist, &format!("{prefix}ncl_bundle.{name}.mdly0_n{k}"))
            };
            let mut cell = Cell::new_comb(
                CellId(0),
                if k == 0 { "BUF" } else { "AND2" }.into(),
                "test".into(),
                0.0,
                if last {
                    format!("{prefix}ncl_bundle.{name}.mdly0_and")
                } else {
                    format!("{prefix}ncl_bundle.{name}.mdly0_{k}")
                },
                if k == 0 { vec![from] } else { vec![from, prev] },
                vec![o],
            );
            cell.source_op = Some(MATCHED_DELAY_OP.to_string());
            netlist.add_cell(cell);
            prev = o;
        }
    }

    /// A self-timed block `top.a.` whose registers load on `go`: `q0` feeds
    /// `far` through one gate, and `far` reaches register `q1` through the
    /// gate `use` (over a long wire, see [`Delays`]). With `to_output`,
    /// `use` is also a block output.
    fn block(to_output: bool) -> GateNetlist {
        let mut nl = GateNetlist::new("top".into(), "test".into());
        let req = nl.add_input("req".into());
        let p = "top.a.";
        let step = net(&mut nl, "top.a.__ncl_step_req");
        let go = net(&mut nl, "top.a.__ncl_go");
        let done = net(&mut nl, "top.a.__ncl_done");
        let ready = net(&mut nl, "top.a.__ncl_ready");
        let mut st = Cell::new_comb(
            CellId(0),
            "LUT4".into(),
            "test".into(),
            0.0,
            "top.a.ncl_bundle.step.st_latch".into(),
            vec![req, done, ready, step],
            vec![step],
        );
        st.source_op = Some(STEP_CONTROL_OP.to_string());
        st.lut_init = Some(0x3320);
        nl.add_cell(st);
        delay(&mut nl, p, "go", step, go, 2);
        delay(&mut nl, p, "done", go, done, 8);
        let q0 = net(&mut nl, "top.a.q0");
        let q1 = net(&mut nl, "top.a.q1");
        let far = net(&mut nl, "top.a.far");
        let used = net(&mut nl, "top.a.used");
        lut(&mut nl, "top.a.ready_gate", vec![q1], ready);
        lut(&mut nl, "top.a.far_gate", vec![q0], far);
        lut(&mut nl, "top.a.use", vec![far, q1], used);
        let rst = nl.add_input("rst".into());
        for (path, d, q) in [("top.a.r0", q1, q0), ("top.a.r1", used, q1)] {
            nl.add_cell(Cell::new_seq(
                CellId(0),
                "FD1P3IX".into(),
                "test".into(),
                0.0,
                path.into(),
                vec![d],
                vec![q],
                go,
                Some(rst),
            ));
        }
        if to_output {
            nl.nets[used.0 as usize].is_output = true;
        }
        nl.rebuild_net_connectivity();
        nl
    }

    /// 100 ps per cell, a 2 ns wire from `far` to `use`, 300 ps of clock
    /// network to the registers and a 50 ps hold
    struct Delays;

    impl BundleDelays for Delays {
        fn wire_ps(&self, nl: &GateNetlist, net: GateNetId, cell: &Cell, _: usize) -> i64 {
            let rail = nl.nets[net.0 as usize].driver.is_some_and(|d| {
                nl.cells[d.0 as usize].source_op.as_deref() == Some(MEASURE_ENCODE_OP)
            });
            let far = nl.nets[net.0 as usize].name == "top.a.far";
            if cell.path == "top.a.use" && (far || rail) {
                2000
            } else {
                0
            }
        }
        fn clock_wire_ps(&self, _: &GateNetlist, _: GateNetId, _: &Cell) -> i64 {
            300
        }
        fn arc_ps(&self, _: &Cell, _: usize, _: usize) -> Option<i64> {
            Some(100)
        }
        fn clock_to_out_ps(&self, _: &Cell) -> i64 {
            100
        }
        fn setup_ps(&self, _: &Cell, _: usize) -> i64 {
            0
        }
        fn hold_ps(&self, _: &Cell, _: usize) -> i64 {
            50
        }
    }

    fn far() -> LongNet {
        LongNet {
            block: "top.a.".into(),
            net: "top.a.far".into(),
            sinks: vec![("top.a.use".into(), 0)],
            wire_ps: 2000,
        }
    }

    #[test]
    fn a_long_net_is_measured_and_its_delays_sized() {
        let mut nl = block(false);
        let report = measure_long_nets(&mut nl, &[far()], 64);
        assert_eq!(report.measured.get("top.a."), Some(&1), "{report:?}");
        // The far sink reads the true rail; `done` waits for the tail too
        let use_cell = nl.cells.iter().find(|c| c.path == "top.a.use").unwrap();
        let t = &nl.nets[use_cell.inputs[0].0 as usize];
        assert_eq!(t.name, "top.a.ncl_bundle.measure.t0_q");
        let done = nl
            .cells
            .iter()
            .find(|c| c.path == "top.a.ncl_bundle.done.mdly0_and")
            .unwrap();
        assert_eq!(
            nl.nets[done.inputs[2].0 as usize].name,
            "top.a.ncl_bundle.measure_tail.mdly0_q"
        );
        // Each new check is made, and sizing makes every one pass
        size_matched_delays(&mut nl, &Delays, 0);
        let checks = check_matched_delays(&nl, &Delays);
        for times in [MEASURE_ENCODE, MEASURE_CLEAR, MEASURE_HOLD] {
            assert!(
                checks.iter().any(|c| c.times == times),
                "no {times}: {checks:?}"
            );
        }
        let tail = checks
            .iter()
            .find(|c| c.delay_path.contains(MEASURE_TAIL_PATH))
            .expect("a check against the tail");
        assert_eq!(tail.times, "next state");
        for c in checks.iter().filter(|c| !is_report_only(c.times)) {
            assert!(c.slack_ps() >= 0, "{c:?}");
        }
        // The chain no longer covers the long wire: `done`'s own check
        // times the paths that do not go through the measured net
        let own = checks
            .iter()
            .find(|c| c.delay_path == "top.a.ncl_bundle.done.mdly0_and" && c.times == "next state")
            .expect("done's own next state check");
        assert!(own.data_ps + 2000 <= tail.data_ps, "{own:?}\n{tail:?}");
    }

    #[test]
    fn a_net_read_outside_the_block_is_not_measured() {
        let mut nl = block(true);
        let report = measure_long_nets(&mut nl, &[far()], 64);
        assert!(report.measured.is_empty());
        assert_eq!(report.not_to_registers, 1);
    }

    #[test]
    fn long_nets_are_found_from_routed_delays() {
        let nl = block(false);
        let mut delays = DelayAnnotation::default();
        delays.cells = nl
            .cells
            .iter()
            .map(|c| crate::timed_sim::CellDelays {
                wire_ps: c
                    .inputs
                    .iter()
                    .map(|&n| Delays.wire_ps(&nl, n, c, 0))
                    .collect(),
                ..Default::default()
            })
            .collect();
        assert_eq!(long_nets(&nl, &delays, 1000), vec![far()]);
        assert!(long_nets(&nl, &delays, 3000).is_empty());
    }

    #[test]
    fn encoders_follow_while_open_hold_after_and_clear() {
        let t = encoder_init(true);
        let f = encoder_init(false);
        let at = |init: u64, open: bool, n: bool, own: bool, clear: bool| {
            let a = (open as u32) << ENCODER_OPEN_PIN
                | (n as u32) << ENCODER_NET_PIN
                | (own as u32) << 2
                | (clear as u32) << ENCODER_CLEAR_PIN;
            init >> a & 1 == 1
        };
        for own in [false, true] {
            // Open: the net's value on its rail, whatever was held
            assert!(at(t, true, true, own, false));
            assert!(!at(t, true, false, own, false));
            assert!(at(f, true, false, own, false));
            assert!(!at(f, true, true, own, false));
            for n in [false, true] {
                // Closed: held, whatever the net does
                assert_eq!(at(t, false, n, own, false), own);
                assert_eq!(at(f, false, n, own, false), own);
                // Cleared
                assert!(!at(t, false, n, own, true));
                assert!(!at(f, false, n, own, true));
            }
        }
    }
}
