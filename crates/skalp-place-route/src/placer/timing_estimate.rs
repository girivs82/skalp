//! Slack-based net criticality for timing-driven placement.
//!
//! A static timing estimate on cell positions, before routing: each cell
//! costs its [`DelayModel::cell_delay`], and each connection
//! [`DelayModel::connection_delay`] for the tile offset between its ends
//! (measured on the device's routing graph when the placer could). Paths start at registers, pads and constants and end at register
//! and pad inputs, as in the analyzer that runs after routing.
//!
//! As there too, a flip-flop on the falling edge of its clock
//! ([`ff_clock_falling`]) launches and captures half a period from the
//! rising edge: [`estimate_slacks`] times a design with any once per
//! launching edge, a path between opposite edges getting half a period.
//!
//! A net's criticality is `1 - slack / worst_delay`: 1 on the worst path, 0 on
//! a net with a whole clock period to spare. Only how critical nets are
//! relative to each other matters to the placer, so a rough delay model is
//! enough.

use crate::collections::HashMap;
use crate::timing::clock_targets::ClockTargets;
use crate::timing::DelayModel;
use skalp_lir::gate_netlist::{
    ff_clock_falling, ff_timing_exception, Cell, CellId, GateNetId, GateNetlist, TimingException,
};
use std::collections::VecDeque;

/// Delay of a connection between cells at `from` and `to`
/// ([`DelayModel::connection_delay`] at their tile offset).
fn connection_delay(model: &DelayModel, from: (f64, f64), to: (f64, f64)) -> f64 {
    let dx = (from.0 - to.0).abs().round() as u32;
    let dy = (from.1 - to.1).abs().round() as u32;
    model.connection_delay(dx, dy)
}

/// Whether a cell starts and ends timing paths: registers, RAMs and other
/// clocked cells, and cells with no inputs (pads, constants).
fn is_path_boundary(cell: &Cell) -> bool {
    cell.clock.is_some() || cell.inputs.is_empty()
}

/// Whether a path timed into `cell` ends there: a register or pad, but not
/// the first register of a synchronizer (`#[cdc]`), into which no path is
/// timed
fn path_end(cell: &Cell) -> bool {
    is_path_boundary(cell) && ff_timing_exception(cell) != Some(TimingException::UntimedTo)
}

/// Whether `cell` launches and captures on the falling edge of its clock
/// (pads, constants and other clocked cells count as the rising edge)
fn on_falling_edge(cell: &Cell) -> bool {
    cell.clock.is_some() && ff_clock_falling(cell)
}

/// Arrival and required times of every net's driver output, on a placement.
struct Analysis {
    /// Latest arrival at each net's driver output (ns)
    arrival: Vec<f64>,
    /// Latest time each net's driver output may switch (ns); infinite for
    /// nets that end no timing path
    required: Vec<f64>,
    /// Latest time each cell may see its inputs (ns), by cell index
    input_required: Vec<f64>,
    /// Delay of the worst path (ns); 0 when there is none
    worst: f64,
}

/// Delay (ns) of each connection, from its ends' positions: 0 when either
/// end is unplaced.
fn by_position<'a>(
    model: &'a DelayModel,
    position: impl Fn(CellId) -> Option<(f64, f64)> + 'a,
) -> impl Fn(CellId, CellId, usize) -> f64 + 'a {
    move |driver, sink, _| match (position(driver), position(sink)) {
        (Some(from), Some(to)) => connection_delay(model, from, to),
        _ => 0.0,
    }
}

/// Static timing of `netlist` with each connection taking `wire(driver,
/// sink, sink input)` ns.
fn analyse(
    netlist: &GateNetlist,
    model: &DelayModel,
    wire_delay: &impl Fn(CellId, CellId, usize) -> f64,
) -> Analysis {
    analyse_ending(netlist, model, wire_delay, None, None, None)
}

/// [`analyse`] once per timing domain of `netlist`: its clocked logic, and
/// its bundled-data async blocks if it has any. An async block's paths run
/// from latch to latch through its matched delays and are as long as the
/// block's step, several clock periods: timed together with the clocked
/// logic, they would set the worst path, and every clocked path, however
/// short of its clock period, would look barely critical next to them.
/// Each domain's paths are measured against its own worst path instead.
fn analyse_domains(
    netlist: &GateNetlist,
    model: &DelayModel,
    wire_delay: &impl Fn(CellId, CellId, usize) -> f64,
) -> Vec<Analysis> {
    let async_cells = crate::timing::sta::async_block_cells(netlist);
    if async_cells.is_empty() {
        return vec![analyse(netlist, model, wire_delay)];
    }
    let clocked = |cell: &Cell| !async_cells.contains(&cell.id);
    let in_async = |cell: &Cell| async_cells.contains(&cell.id);
    [
        &clocked as &dyn Fn(&Cell) -> bool,
        &in_async as &dyn Fn(&Cell) -> bool,
    ]
    .into_iter()
    .map(|ends| analyse_ending(netlist, model, wire_delay, None, None, Some(ends)))
    .filter(|a| a.worst > 0.0)
    .collect()
}

/// [`analyse`], with each path end (a register or pad input) required by
/// `end_required(cell)` ns after the launching edge when given, and by the
/// worst path's delay otherwise. With `launch_edge`, only registers on that
/// edge (`true`: the falling edge; pads and constants count as rising)
/// launch paths, and nets no such path reaches arrive at minus infinity.
fn analyse_ending(
    netlist: &GateNetlist,
    model: &DelayModel,
    wire_delay: &impl Fn(CellId, CellId, usize) -> f64,
    end_required: Option<&dyn Fn(&Cell) -> f64>,
    launch_edge: Option<bool>,
    ends: Option<&dyn Fn(&Cell) -> bool>,
) -> Analysis {
    // Path ends: register and pad inputs, of the cells `ends` takes
    let path_end = |cell: &Cell| path_end(cell) && ends.is_none_or(|f| f(cell));
    let nets = &netlist.nets;
    let cell_index: HashMap<CellId, usize> =
        HashMap::from_iter(netlist.cells.iter().enumerate().map(|(i, c)| (c.id, i)));
    let driver = |net: GateNetId| -> Option<&Cell> {
        nets.get(net.0 as usize)
            .and_then(|n| n.driver)
            .and_then(|id| cell_index.get(&id).map(|&i| &netlist.cells[i]))
    };
    let wire = |net: GateNetId, sink: &Cell, pin: usize| -> f64 {
        driver(net).map_or(0.0, |d| wire_delay(d.id, sink.id, pin))
    };

    // Combinational cells in topological order (Kahn). Cells on a
    // combinational loop are never released and keep a zero arrival.
    let combinational: Vec<usize> = (0..netlist.cells.len())
        .filter(|&i| !is_path_boundary(&netlist.cells[i]))
        .collect();
    let index: HashMap<CellId, usize> = HashMap::from_iter(
        combinational
            .iter()
            .enumerate()
            .map(|(k, &i)| (netlist.cells[i].id, k)),
    );
    let mut pending = vec![0usize; combinational.len()];
    let mut fanout: Vec<Vec<usize>> = vec![Vec::new(); combinational.len()];
    for (k, &i) in combinational.iter().enumerate() {
        for &input in &netlist.cells[i].inputs {
            if let Some(&from) = driver(input).and_then(|d| index.get(&d.id)) {
                pending[k] += 1;
                fanout[from].push(k);
            }
        }
    }
    let mut queue: VecDeque<usize> = (0..combinational.len())
        .filter(|&k| pending[k] == 0)
        .collect();
    let mut order = Vec::with_capacity(combinational.len());
    while let Some(k) = queue.pop_front() {
        order.push(combinational[k]);
        for &next in &fanout[k] {
            pending[next] -= 1;
            if pending[next] == 0 {
                queue.push_back(next);
            }
        }
    }

    // Arrival at each net's driver output.
    let mut arrival = vec![0.0f64; nets.len()];
    // What a cell starts from before its inputs: 0 when every register
    // launches, so that a combinational loop's cells keep a zero arrival
    let none = if launch_edge.is_some() {
        f64::NEG_INFINITY
    } else {
        0.0
    };
    for cell in netlist.cells.iter().filter(|c| is_path_boundary(c)) {
        let launch = if launch_edge.is_some_and(|falling| falling != on_falling_edge(cell))
            || ff_timing_exception(cell) == Some(TimingException::UntimedFrom)
        {
            f64::NEG_INFINITY
        } else if cell.clock.is_some() {
            model.dff_clk_to_q
        } else {
            0.0
        };
        for &out in &cell.outputs {
            arrival[out.0 as usize] = launch;
        }
    }
    for &i in &order {
        let cell = &netlist.cells[i];
        let latest = cell
            .inputs
            .iter()
            .enumerate()
            .map(|(pin, &input)| arrival[input.0 as usize] + wire(input, cell, pin))
            .fold(none, f64::max);
        let out_time = latest + model.cell_delay(&cell.cell_type);
        for &out in &cell.outputs {
            arrival[out.0 as usize] = out_time;
        }
    }

    // Path ends: inputs of registers and pads. The worst path is the one
    // that takes most of the time it has: a path into a `#[multicycle(N)]`
    // register counts as an `N`th of its delay, and one with a time of its
    // own (`#[max_delay]`) is measured against that time, not the others.
    let mut worst = 0.0f64;
    for cell in netlist.cells.iter().filter(|c| path_end(c)) {
        let periods = match ff_timing_exception(cell) {
            Some(TimingException::MaxDelay(_)) => continue,
            Some(TimingException::Multicycle(cycles)) => cycles.max(1) as f64,
            _ => 1.0,
        };
        for (pin, &input) in cell.inputs.iter().enumerate() {
            let delay = arrival[input.0 as usize] + wire(input, cell, pin) + model.dff_setup;
            worst = worst.max(delay / periods);
        }
    }
    // Without clock targets, an end is required by the worst path's delay,
    // as many times over as it has periods
    let relative_required = |cell: &Cell| match ff_timing_exception(cell) {
        Some(TimingException::MaxDelay(picoseconds)) => picoseconds as f64 / 1000.0,
        Some(TimingException::Multicycle(cycles)) => worst * cycles.max(1) as f64,
        _ => worst,
    };

    // Required times, backwards from the ends.
    let mut required = vec![f64::INFINITY; nets.len()];
    let mut input_required = vec![f64::INFINITY; netlist.cells.len()];
    for (i, cell) in netlist.cells.iter().enumerate() {
        if path_end(cell) {
            input_required[i] =
                end_required.map_or_else(|| relative_required(cell), |f| f(cell)) - model.dff_setup;
            for (pin, &input) in cell.inputs.iter().enumerate() {
                let r = input_required[i] - wire(input, cell, pin);
                let slot = &mut required[input.0 as usize];
                *slot = slot.min(r);
            }
        }
    }
    for &i in order.iter().rev() {
        let cell = &netlist.cells[i];
        let out_required = cell
            .outputs
            .iter()
            .map(|o| required[o.0 as usize])
            .fold(f64::INFINITY, f64::min);
        if !out_required.is_finite() {
            continue;
        }
        input_required[i] = out_required - model.cell_delay(&cell.cell_type);
        for (pin, &input) in cell.inputs.iter().enumerate() {
            let r = input_required[i] - wire(input, cell, pin);
            let slot = &mut required[input.0 as usize];
            *slot = slot.min(r);
        }
    }

    Analysis {
        arrival,
        required,
        input_required,
        worst,
    }
}

/// Arrival and required times on a placement, against each path end's own
/// clock ([`estimate_slacks`]): one [`EdgeTiming`] for each launching edge
/// timed apart
pub struct SlackEstimate {
    /// One for paths from every register, or, in a design with
    /// falling-edge flip-flops, one for paths from each edge
    pub edges: Vec<EdgeTiming>,
}

/// Arrival and required times of the paths launched on one clock edge
/// (or on every edge)
pub struct EdgeTiming {
    /// Latest arrival at each net's driver output (ns after the launching
    /// edge; minus infinity where no path from this edge reaches), by net
    /// index
    pub arrival: Vec<f64>,
    /// Latest time each cell may see its inputs (ns after the launching
    /// edge), by cell index; infinite for a cell that ends no timing path
    pub input_required: Vec<f64>,
}

impl EdgeTiming {
    /// Slack (ns) of the connection from a driver whose output switches at
    /// `arrival` to cell index `sink`, the wire taking `wire` ns
    pub fn slack(&self, arrival: f64, wire: f64, sink: usize) -> f64 {
        self.input_required
            .get(sink)
            .map_or(f64::INFINITY, |&required| required - arrival - wire)
    }
}

/// Static timing of `netlist` with cells at `position` and each connection
/// taking [`DelayModel::connection_delay`] for its ends' tile offset (0 when
/// either is unplaced). A register or pad input must see its data within
/// the required time ([`ClockTargets::required_ns`]) of the clock that
/// captures it (the default frequency for a pad), and half a period sooner
/// where the data was launched on the other edge, as the analyzer after
/// routing has it.
pub fn estimate_slacks(
    netlist: &GateNetlist,
    model: &DelayModel,
    position: impl Fn(CellId) -> Option<(f64, f64)>,
    clocks: &ClockTargets,
) -> SlackEstimate {
    let wire = by_position(model, position);
    // All registers launch at once here, so a register on a divided clock
    // is given the time of a path from the clock it is divided from
    let mhz = |cell: &Cell| {
        cell.clock
            .map_or(clocks.default_mhz, |c| clocks.fastest_launch_mhz(c))
    };
    let launch_edges = if netlist
        .cells
        .iter()
        .any(|c| c.clock.is_some() && ff_clock_falling(c))
    {
        vec![Some(false), Some(true)]
    } else {
        vec![None]
    };
    let edges = launch_edges
        .into_iter()
        .map(|launch_edge| {
            let end_required = |cell: &Cell| {
                let half = if launch_edge.unwrap_or(false) != on_falling_edge(cell) {
                    500.0 / mhz(cell)
                } else {
                    0.0
                };
                clocks.capture_budget_ns(cell, mhz(cell), half)
            };
            let a = analyse_ending(
                netlist,
                model,
                &wire,
                Some(&end_required),
                launch_edge,
                None,
            );
            EdgeTiming {
                arrival: a.arrival,
                input_required: a.input_required,
            }
        })
        .collect();
    SlackEstimate { edges }
}

/// Criticality of each net in `netlist` (by index), with cells at `position`:
/// that of its most critical connection. Nets with no placed driver and
/// sinks get 0.
pub fn net_criticalities(
    netlist: &GateNetlist,
    model: &DelayModel,
    position: impl Fn(CellId) -> Option<(f64, f64)>,
) -> Vec<f64> {
    let mut critical = vec![0.0; netlist.nets.len()];
    for a in analyse_domains(netlist, model, &by_position(model, position)) {
        for (c, (&arrival, &required)) in critical.iter_mut().zip(a.arrival.iter().zip(&a.required))
        {
            if required.is_finite() {
                *c = f64::max(*c, (1.0 - (required - arrival) / a.worst).clamp(0.0, 1.0));
            }
        }
    }
    critical
}

/// Criticality of each connection of each net in `netlist` (by net index,
/// then in the order of the net's `fanout`), with each connection taking
/// `wire(driver, sink, sink input)` ns: a placer that knows which BEL each
/// cell is on can price a connection by its BELs, not only its tiles (see
/// [`DelayModel::bel_connection_delay`]).
///
/// A net's sinks need not be equally critical: one may sit on the worst path
/// while the others have time to spare. Pricing each connection by its own
/// criticality (as VPR and nextpnr do) lets the placer pull the critical sink
/// in without dragging the rest along.
pub fn connection_criticalities(
    netlist: &GateNetlist,
    model: &DelayModel,
    wire: impl Fn(CellId, CellId, usize) -> f64,
) -> Vec<Vec<f64>> {
    let domains = analyse_domains(netlist, model, &wire);
    let cell_index: HashMap<CellId, usize> =
        HashMap::from_iter(netlist.cells.iter().enumerate().map(|(i, c)| (c.id, i)));
    netlist
        .nets
        .iter()
        .enumerate()
        .map(|(n, net)| {
            net.fanout
                .iter()
                .map(|&(sink, pin)| {
                    let Some(&i) = cell_index.get(&sink) else {
                        return 0.0;
                    };
                    let wire = net.driver.map_or(0.0, |d| wire(d, sink, pin));
                    domains
                        .iter()
                        .filter(|a| a.input_required[i].is_finite())
                        .map(|a| {
                            let slack = a.input_required[i] - (a.arrival[n] + wire);
                            (1.0 - slack / a.worst).clamp(0.0, 1.0)
                        })
                        .fold(0.0, f64::max)
                })
                .collect()
        })
        .collect()
}

#[cfg(test)]
mod tests {
    use super::*;
    use skalp_lir::gate_netlist::{GateNet, GateNetlist};

    /// reg a -> lut x -> lut y -> reg b, and reg a -> reg c directly.
    fn chain() -> GateNetlist {
        let mut n = GateNetlist::new("t".to_string(), "test".to_string());
        let clk = n.add_net(GateNet::new(GateNetId(0), "clk".to_string()));
        let q = n.add_net(GateNet::new(GateNetId(0), "q".to_string()));
        let x = n.add_net(GateNet::new(GateNetId(0), "x".to_string()));
        let y = n.add_net(GateNet::new(GateNetId(0), "y".to_string()));
        let qb = n.add_net(GateNet::new(GateNetId(0), "qb".to_string()));
        let qc = n.add_net(GateNet::new(GateNetId(0), "qc".to_string()));
        let mut ff = |name: &str, d: GateNetId, q: GateNetId| {
            let mut c = Cell::new_comb(
                CellId(0),
                "OXIDE_FF".to_string(),
                "nexus".to_string(),
                0.0,
                name.to_string(),
                vec![d],
                vec![q],
            );
            c.clock = Some(clk);
            n.add_cell(c);
        };
        ff("a", y, q);
        ff("b", y, qb);
        ff("c", q, qc);
        for (name, input, output) in [("lx", q, x), ("ly", x, y)] {
            n.add_cell(Cell::new_comb(
                CellId(0),
                "OXIDE_COMB".to_string(),
                "nexus".to_string(),
                0.0,
                name.to_string(),
                vec![input],
                vec![output],
            ));
        }
        n
    }

    #[test]
    fn the_long_path_is_critical_and_the_short_one_is_not() {
        let n = chain();
        let positions: HashMap<CellId, (f64, f64)> = HashMap::from_iter(
            n.cells
                .iter()
                .enumerate()
                .map(|(i, c)| (c.id, (i as f64, 0.0))),
        );
        let crit = net_criticalities(&n, &DelayModel::nexus(), |id| positions.get(&id).copied());
        let by_name = |name: &str| crit[n.nets.iter().position(|x| x.name == name).unwrap()];
        assert!(by_name("x") > 0.99, "x {}", by_name("x"));
        assert!(by_name("y") > 0.99, "y {}", by_name("y"));
        assert!(by_name("q") > 0.99, "q starts the long path");
        assert!(by_name("qc") < 0.01, "qc ends nowhere");
    }

    /// A register the design gives more time (`#[multicycle]`) or a time
    /// of its own (`#[max_delay]`) is required by that time, and the path
    /// into it no longer counts as the design's worst for its whole delay
    #[test]
    fn a_registers_exception_sets_when_its_inputs_are_required() {
        use skalp_lir::gate_netlist::FF_TIMING_PARAM;
        let model = DelayModel::nexus();
        let with = |a: Option<TimingException>, b: Option<TimingException>| {
            let mut n = chain();
            for (cell, exception) in [(0, a), (1, b)] {
                if let Some(exception) = exception {
                    n.cells[cell]
                        .parameters
                        .insert(FF_TIMING_PARAM.to_string(), exception.param());
                }
            }
            n
        };
        let positions = |n: &GateNetlist| -> HashMap<CellId, (f64, f64)> {
            HashMap::from_iter(
                n.cells
                    .iter()
                    .enumerate()
                    .map(|(i, c)| (c.id, (i as f64, 0.0))),
            )
        };

        // Against a 100 MHz clock: `a` has two periods, `b` 3 ns, `c` one
        let n = with(
            Some(TimingException::Multicycle(2)),
            Some(TimingException::MaxDelay(3000)),
        );
        let at = positions(&n);
        let clocks = ClockTargets::uniform(100.0);
        let estimate = estimate_slacks(&n, &model, |id| at.get(&id).copied(), &clocks);
        let required = &estimate.edges[0].input_required;
        assert!((required[0] - (20.0 - model.dff_setup)).abs() < 1e-9);
        assert!((required[1] - (3.0 - model.dff_setup)).abs() < 1e-9);
        assert!((required[2] - (10.0 - model.dff_setup)).abs() < 1e-9);

        // Relative to the worst path: with eight periods for the long path
        // into `a` and `b`, the short one into `c` is the critical one
        let plain = with(None, None);
        let at = positions(&plain);
        let before = net_criticalities(&plain, &model, |id| at.get(&id).copied());
        let eight = Some(TimingException::Multicycle(8));
        let relaxed = with(eight, eight);
        let after = net_criticalities(&relaxed, &model, |id| at.get(&id).copied());
        let net = |name: &str| plain.nets.iter().position(|x| x.name == name).unwrap();
        assert!(
            before[net("y")] > 0.99 && after[net("y")] < 0.5,
            "y {after:?}"
        );
        assert!(
            before[net("x")] > 0.99 && after[net("x")] < 0.5,
            "x {after:?}"
        );
        assert!(
            after[net("q")] > 0.99,
            "q now ends the worst path, at c: {after:?}"
        );
    }

    /// A net driving both the long path and a register right away: only the
    /// connection on the long path is critical.
    #[test]
    fn each_connection_has_its_own_criticality() {
        let n = chain();
        let positions: HashMap<CellId, (f64, f64)> = HashMap::from_iter(
            n.cells
                .iter()
                .enumerate()
                .map(|(i, c)| (c.id, (i as f64, 0.0))),
        );
        let model = DelayModel::nexus();
        let per_net = net_criticalities(&n, &model, |id| positions.get(&id).copied());
        let crit = connection_criticalities(
            &n,
            &model,
            by_position(&model, |id| positions.get(&id).copied()),
        );
        let q = n.nets.iter().position(|x| x.name == "q").unwrap();
        let sink_name = |k: usize| {
            let id = n.nets[q].fanout[k].0;
            n.cells.iter().find(|c| c.id == id).unwrap().path.clone()
        };
        assert_eq!(crit[q].len(), 2);
        for (k, &c) in crit[q].iter().enumerate() {
            match sink_name(k).as_str() {
                "lx" => assert!(c > 0.99, "q -> lx {c}"),
                "c" => assert!(c < 0.5, "q -> c {c}"),
                other => panic!("unexpected sink {other}"),
            }
        }
        // A net is as critical as its most critical connection.
        for (net, conns) in per_net.iter().zip(&crit) {
            let most = conns.iter().copied().fold(0.0, f64::max);
            assert!(
                (net - most).abs() < 1e-9 || conns.is_empty(),
                "{net} vs {most}"
            );
        }
    }

    /// The clocked chain beside a self-timed block whose latch-to-latch
    /// path (eight LUTs, its matched delay of one buffer and an AND) is far
    /// longer: the clocked chain's long path is as critical as the block's,
    /// each against its own domain's worst path, not barely critical next
    /// to the block's
    #[test]
    fn clocked_paths_are_measured_apart_from_async_blocks() {
        let mut n = chain();
        let net = |n: &mut GateNetlist, name: &str| {
            n.add_net(GateNet::new(GateNetId(0), name.to_string()))
        };
        let req = net(&mut n, "req");
        let go = net(&mut n, "top.u.__ncl_go");
        let chained = net(&mut n, "top.u.go_d0");
        for (path, inputs, output) in [
            ("top.u.ncl_bundle.go_0", vec![req], chained),
            ("top.u.ncl_bundle.go_and", vec![req, chained], go),
        ] {
            let mut cell = Cell::new_comb(
                CellId(0),
                "OXIDE_COMB".to_string(),
                "nexus".to_string(),
                0.0,
                path.to_string(),
                inputs,
                vec![output],
            );
            cell.source_op = Some(skalp_lir::gate_netlist::MATCHED_DELAY_OP.to_string());
            n.add_cell(cell);
        }
        // The block's latch feeds itself through eight LUTs
        let q = net(&mut n, "top.u.q");
        let mut d = q;
        for k in 0..8 {
            let next = net(&mut n, &format!("top.u.n{k}"));
            n.add_cell(Cell::new_comb(
                CellId(0),
                "OXIDE_COMB".to_string(),
                "nexus".to_string(),
                0.0,
                format!("top.u.l{k}"),
                vec![d],
                vec![next],
            ));
            d = next;
        }
        let mut latch = Cell::new_comb(
            CellId(0),
            "OXIDE_FF".to_string(),
            "nexus".to_string(),
            0.0,
            "top.u.state".to_string(),
            vec![d],
            vec![q],
        );
        latch.clock = Some(go);
        n.add_cell(latch);
        n.rebuild_net_connectivity();
        assert!(!crate::timing::sta::async_block_cells(&n).is_empty());

        let positions: HashMap<CellId, (f64, f64)> = HashMap::from_iter(
            n.cells
                .iter()
                .enumerate()
                .map(|(i, c)| (c.id, ((i % 4) as f64, 0.0))),
        );
        let crit = net_criticalities(&n, &DelayModel::nexus(), |id| positions.get(&id).copied());
        let by_name = |name: &str| crit[n.nets.iter().position(|x| x.name == name).unwrap()];
        assert!(by_name("y") > 0.99, "clocked long path {}", by_name("y"));
        assert!(
            by_name("top.u.n7") > 0.99,
            "async long path {}",
            by_name("top.u.n7")
        );
        assert!(by_name("qc") < 0.01, "qc ends nowhere");
    }
}
