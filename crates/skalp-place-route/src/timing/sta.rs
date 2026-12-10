//! Family-independent static timing analysis of a placed and routed design.
//!
//! The engine walks routed nets and combinational cells to find the longest
//! register-to-register path. What a delay is comes from a [`TimingModel`],
//! which each FPGA family supplies from its own timing data.
//!
//! Each clock is checked against its own frequency ([`ClockTargets`]), with
//! the clock's arrival at every register taken from its routed clock net, so
//! skew counts. [`analyze`] checks setup with a slow-corner model;
//! [`analyze_hold`] checks hold with a fast-corner one. A path between two
//! clocks is given the capturing clock's period, as if launched on that
//! clock. Setup times paths from input pads as launched at the clock
//! source; hold does not time them.
//!
//! Clocks the design makes from one another with divider registers
//! ([`ClockTargets::related`]) are the exception: their edges keep a
//! fixed place to one another. Setup is analyzed once per launching clock
//! among them, a path having the time from a launching edge to the next
//! capturing one ([`ClockTargets::path_period_ns`]): the divided clock's
//! period inside it, one period of the faster clock across. A divided
//! clock is taken to leave its divider a clock-to-output delay after the
//! divider's own clock arrives there, in setup and in hold.
//!
//! A flip-flop the design excepts from timing (see
//! [`skalp_lir::gate_netlist::TimingException`]) launches no path when it is
//! quasi-static (`#[cdc]`), and captures none when it is a synchronizer's
//! first stage or declared `#[false_path]`. The paths into a
//! `#[multicycle(N)]` register have `N` periods for setup, and those into a
//! `#[max_delay(T)]` register the time `T`
//! ([`ClockTargets::capture_budget_ns`]); their hold check is the usual one,
//! at the edge that launched the data.
//!
//! A flip-flop on the falling edge of its clock (see
//! [`skalp_lir::gate_netlist::ff_clock_falling`]) launches and captures half
//! a period from the rising edge. Where a design has any, each analysis runs
//! once per launching edge, and a path between opposite edges gets half a
//! period for setup and half a period more for hold.

use super::clock_targets::{divider_of, is_clock_buffer, ClockTargets, Relation};
use super::{ClockSummary, CriticalPath, FailingInstance, HoldReport, PathStep, TimingReport};
use crate::bitstream::config::PlacedDesign;
use crate::collections::{HashMap, HashMapExt, HashSet, HashSetExt};
use crate::device::{CellPin, Device, PipId, WireId, FF_PIN_CLK};
use skalp_lir::gate_netlist::{
    ff_clock_falling, ff_timing_exception, Cell, CellId, GateNetId, TimingException,
};
use std::collections::{BTreeMap, BTreeSet};

const PS_PER_NS: f64 = 1000.0;

/// Arrival of a net no timed path reaches, in early (hold) analysis: far
/// enough out that adding path delays to it stays far out.
const NO_PATH: i64 = i64::MAX / 4;

/// An input a clocked cell samples.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct TimingEndpoint {
    /// Index into the cell's inputs
    pub input: usize,
    /// The router pin that input arrives on
    pub pin: usize,
    /// Setup time in picoseconds
    pub setup_ps: i64,
    /// Hold time in picoseconds
    pub hold_ps: i64,
    /// The cell input whose clock samples it, for a block with several
    /// clocks (a DDR gearbox takes data on its slow clock); `None`: the
    /// cell's own clock
    pub clock: Option<usize>,
}

/// How fast a storage element built in the fabric leaves a metastable state
/// (see `skalp_lir::ncl_bundle::ArbiterTiming`), from the device database
#[derive(Debug, Clone, Copy, PartialEq)]
pub struct Metastability {
    /// Resolution time constant, in picoseconds, margins included
    pub tau_ps: f64,
    /// Metastability window, in picoseconds
    pub t0_ps: f64,
}

/// Device-database name of the element a self-timed block's step latch and
/// its arbiters' mutual exclusions are built as where the library has LUTs:
/// one 4-input LUT with its output fed back
/// (`skalp_lir::gate_netlist::STEP_LATCH_INIT`,
/// `skalp_lir::gate_netlist::ARBITER_MUTEX_INIT`)
pub const STEP_LATCH_ELEMENT: &str = "lut4_feedback_latch";

/// One FPGA family's delays.
pub trait TimingModel {
    /// Delay through a routing switch, in picoseconds.
    fn interconnect_ps(&self, pip: PipId) -> i64;

    /// The delay class of a routing switch the model has no delay for, which
    /// [`interconnect_ps`](Self::interconnect_ps) then times as 0 ps: its
    /// class name, or its wire names where it has no class. `None` where the
    /// model times the switch.
    fn untimed_pip(&self, _pip: PipId) -> Option<String> {
        None
    }

    /// The delay class of a routing switch, where the model times switches
    /// by class
    fn pip_class(&self, _pip: PipId) -> Option<String> {
        None
    }

    /// When an output is launched by a clock edge or is a pad's: the
    /// clock-to-output delay, or 0 for pads. `None` if the output is a
    /// combinational function of the cell's inputs, or a constant (a cell
    /// with no inputs that is not a pad: it launches no path).
    fn launch_ps(&self, cell: &Cell, output: usize) -> Option<i64>;

    /// Combinational delay from an input to an output. `None` if there is no
    /// path between them.
    fn arc_ps(&self, cell: &Cell, input: usize, output: usize) -> Option<i64>;

    /// Inputs a clocked cell samples, with their setup times.
    fn endpoints(&self, cell: &Cell) -> Vec<TimingEndpoint>;

    /// The cell input whose clock launches an output that
    /// [`launch_ps`](Self::launch_ps) gives a clock-to-output delay for, for
    /// a block with several clocks; `None`: the cell's own clock
    fn launch_clock(&self, _cell: &Cell, _output: usize) -> Option<usize> {
        None
    }

    /// Router pins an input reaches. Most inputs have one.
    fn input_pins(&self, _cell: &Cell, input: usize) -> Vec<usize> {
        vec![input]
    }

    /// Whether an input arrives on dedicated wiring the router doesn't handle.
    fn is_dedicated(&self, _cell: &Cell, _input: usize) -> bool {
        false
    }

    /// Measured metastability of a fabric element, by its device-database
    /// name (such as [`STEP_LATCH_ELEMENT`]); `None` where the device data
    /// has none
    fn metastability(&self, _element: &str) -> Option<Metastability> {
        None
    }
}

/// Worst arrival at a net's driver output: the latest in setup analysis, the
/// earliest in hold analysis.
#[derive(Debug, Clone, Copy)]
struct Arrival {
    time: i64,
    /// The net on the driver's input that sets the arrival
    from: Option<GateNetId>,
    /// Routing delay into the driver on that input
    route_ps: i64,
    /// Delay through the driver from that input, or its launch delay
    cell_ps: i64,
}

struct Engine<'a, D: Device + ?Sized> {
    device: &'a D,
    model: &'a dyn TimingModel,
    design: &'a PlacedDesign<'a>,
    /// Per-net map from a routed wire to the pip that drives it
    drivers: HashMap<GateNetId, HashMap<WireId, PipId>>,
    /// Worst arrival time at each net, and the input that set it
    arrivals: HashMap<GateNetId, Arrival>,
    visiting: HashSet<GateNetId>,
    /// Earliest arrivals (hold) rather than latest (setup)
    early: bool,
    /// Cells of bundled-data async blocks: clocked timing does not cross
    /// them (their own matched delays time them, see [`check_bundles`])
    async_cells: HashSet<CellId>,
    /// Only registers on this clock launch paths (hold inside one async
    /// block, whose registers share its step clock)
    launch_clock: Option<GateNetId>,
    /// Only registers on this edge of their clock launch paths (`true`:
    /// the falling edge); `None`: every register, in a design that has no
    /// falling-edge flip-flops. Untimed inputs count as rising-edge launches.
    launch_edge: Option<bool>,
    /// Only registers on these clocks launch paths, in the setup analysis
    /// of a design with clocks made from one another; `None`: every
    /// register
    launch_from: Option<LaunchFrom>,
    /// The design's clocks, for those a divider register makes: such a
    /// clock leaves its divider a clock-to-output delay after the
    /// divider's own clock arrives there. `None`: every clock is taken
    /// from its own net's source.
    targets: Option<&'a ClockTargets>,
}

/// The registers that launch paths in one setup pass over a design with
/// clocks made from one another by dividers
/// ([`ClockTargets::related`]): a path's time depends on both its clocks
/// there, so each launching clock is analyzed on its own.
#[derive(Debug, Clone, Copy, PartialEq)]
enum LaunchFrom {
    /// Registers on clocks no divider relates, and input pads
    Unrelated,
    /// Registers on one clock of a family of related clocks
    Clock(Relation),
}

/// The launching clocks to analyze setup for: all at once in a design
/// with no divided clocks, else the unrelated ones together and each
/// related clock that has registers on its own
fn launch_groups(
    netlist: &skalp_lir::gate_netlist::GateNetlist,
    targets: &ClockTargets,
) -> Vec<Option<LaunchFrom>> {
    if targets.related.is_empty() {
        return vec![None];
    }
    let mut clocks: BTreeSet<(u32, u32)> = BTreeSet::new();
    for cell in &netlist.cells {
        if let Some(relation) = cell.clock.and_then(|clock| targets.related.get(&clock)) {
            clocks.insert((relation.root.0, relation.ratio));
        }
    }
    std::iter::once(Some(LaunchFrom::Unrelated))
        .chain(clocks.into_iter().map(|(root, ratio)| {
            Some(LaunchFrom::Clock(Relation {
                root: GateNetId(root),
                ratio,
            }))
        }))
        .collect()
}

/// Whether no path into `cell` is timed: the first register of a
/// synchronizer (`#[cdc]`)
fn untimed_into(cell: &Cell) -> bool {
    ff_timing_exception(cell) == Some(TimingException::UntimedTo)
}

/// Whether `cell` samples (or launches) on the falling edge of the clock on
/// its input `clock_input` (`None`: its own clock)
fn on_falling_edge(cell: &Cell, clock_input: Option<usize>) -> bool {
    clock_input.is_none() && cell.clock.is_some() && ff_clock_falling(cell)
}

/// The launching edges to analyze `netlist` for: each edge on its own where
/// it has falling-edge flip-flops, else all registers at once
fn launch_edges(netlist: &skalp_lir::gate_netlist::GateNetlist) -> Vec<Option<bool>> {
    if netlist
        .cells
        .iter()
        .any(|c| c.clock.is_some() && ff_clock_falling(c))
    {
        vec![Some(false), Some(true)]
    } else {
        vec![None]
    }
}

/// Half a period of `clock` where a path launched on edge `launch_edge`
/// (see [`Engine::launch_edge`]) is captured on the other edge, else zero:
/// what such a path loses for setup and gains for hold, in ns
fn half_period_between(
    targets: &ClockTargets,
    clock: GateNetId,
    launch_edge: Option<bool>,
    capture_falling: bool,
) -> f64 {
    if launch_edge.unwrap_or(false) != capture_falling {
        500.0 / targets.mhz(clock)
    } else {
        0.0
    }
}

impl<D: Device + ?Sized> Engine<'_, D> {
    /// Routing delay of a net from its source to one input pin of a cell.
    /// Where the device cannot name the pin's wire, the router's delay for
    /// the whole net stands in for it.
    fn route_delay(&mut self, net: GateNetId, cell: CellId, pin: usize) -> i64 {
        let Some(loc) = self.design.placement.placements.get(&cell) else {
            return 0;
        };
        let Some(route) = self.design.routing.routes.get(&net) else {
            return 0;
        };
        let Some(mut wire) =
            self.device
                .bel_pin_wire(loc.tile_x, loc.tile_y, loc.bel_index, CellPin::Input(pin))
        else {
            return i64::from(route.delay);
        };
        let device = self.device;
        let drivers = self.drivers.entry(net).or_insert_with(|| {
            route
                .pips
                .iter()
                .filter_map(|&p| device.pip(p).map(|info| (info.dst_wire, p)))
                .collect()
        });
        let mut total = 0;
        let mut hops = 0;
        while let Some(&pip) = drivers.get(&wire) {
            total += self.model.interconnect_ps(pip);
            let Some(info) = device.pip(pip) else { break };
            wire = info.src_wire;
            hops += 1;
            if hops > 10_000 {
                break;
            }
        }
        total
    }

    /// The routing delay of [`route_delay`](Self::route_delay) split by
    /// the delay class `model` gives each switch on the way, summed per
    /// class in the order met from the pin back; empty where the device
    /// cannot name the pin's wire or the model names no classes
    fn route_classes(&mut self, net: GateNetId, cell: CellId, pin: usize) -> Vec<(String, i64)> {
        let Some(loc) = self.design.placement.placements.get(&cell) else {
            return Vec::new();
        };
        let Some(route) = self.design.routing.routes.get(&net) else {
            return Vec::new();
        };
        let Some(mut wire) =
            self.device
                .bel_pin_wire(loc.tile_x, loc.tile_y, loc.bel_index, CellPin::Input(pin))
        else {
            return Vec::new();
        };
        let device = self.device;
        let drivers = self.drivers.entry(net).or_insert_with(|| {
            route
                .pips
                .iter()
                .filter_map(|&p| device.pip(p).map(|info| (info.dst_wire, p)))
                .collect()
        });
        let mut classes: Vec<(String, i64)> = Vec::new();
        let mut hops = 0;
        while let Some(&pip) = drivers.get(&wire) {
            let Some(class) = self.model.pip_class(pip) else {
                return Vec::new();
            };
            let ps = self.model.interconnect_ps(pip);
            match classes.iter_mut().find(|(c, _)| *c == class) {
                Some((_, total)) => *total += ps,
                None => classes.push((class, ps)),
            }
            let Some(info) = device.pip(pip) else { break };
            wire = info.src_wire;
            hops += 1;
            if hops > 10_000 {
                break;
            }
        }
        classes
    }

    /// Arrival time where nothing timed launches a path: time zero for
    /// setup, which times such inputs from the clock source; none for hold.
    fn untimed(&self) -> i64 {
        if self.early
            || self.launch_edge == Some(true)
            || matches!(self.launch_from, Some(LaunchFrom::Clock(_)))
        {
            NO_PATH
        } else {
            0
        }
    }

    /// The clock net on cell input `input`, or the cell's own clock
    fn clock_net(cell: &Cell, input: Option<usize>) -> Option<GateNetId> {
        match input {
            Some(input) => cell.inputs.get(input).copied(),
            None => cell.clock,
        }
    }

    /// When the clock on cell input `input` (the cell's own clock for
    /// `None`) reaches the cell, from the clock net's source
    fn clock_arrival_on(&mut self, cell: &Cell, input: Option<usize>) -> i64 {
        let Some(clock) = Self::clock_net(cell, input) else {
            return 0;
        };
        let pin = match input {
            Some(input) => self
                .model
                .input_pins(cell, input)
                .first()
                .copied()
                .unwrap_or(input),
            None => FF_PIN_CLK,
        };
        self.clock_source_arrival(clock, 0) + self.route_delay(clock, cell.id, pin)
    }

    /// When a clock made by a divider register leaves the source of its
    /// net, counted from the source of the clock its family is made from:
    /// a divider's output changes a clock-to-output delay after the
    /// divider's own clock reaches it, and a buffer's a buffer delay after
    /// its input. Zero for every other clock, which is timed from its own
    /// net's source.
    fn clock_source_arrival(&mut self, clock: GateNetId, depth: usize) -> i64 {
        let related = self
            .targets
            .is_some_and(|targets| targets.related.contains_key(&clock));
        if !related || depth > 64 {
            return 0;
        }
        let netlist = self.design.netlist;
        let info = &netlist.nets[clock.0 as usize];
        let Some(driver) = info.driver.and_then(|id| netlist.get_cell(id)) else {
            return 0;
        };
        let output = info.driver_pin.unwrap_or(0);
        if let Some((own_clock, _)) = divider_of(driver) {
            return self.clock_source_arrival(own_clock, depth + 1)
                + self.route_delay(own_clock, driver.id, FF_PIN_CLK)
                + self.model.launch_ps(driver, output).unwrap_or(0);
        }
        if is_clock_buffer(driver) {
            let input = driver.inputs[0];
            let pin = self
                .model
                .input_pins(driver, 0)
                .first()
                .copied()
                .unwrap_or(0);
            return self.clock_source_arrival(input, depth + 1)
                + self.route_delay(input, driver.id, pin)
                + self.model.arc_ps(driver, 0, output).unwrap_or(0);
        }
        0
    }

    fn net_arrival(&mut self, net: GateNetId) -> i64 {
        if let Some(arrival) = self.arrivals.get(&net) {
            return arrival.time;
        }
        if !self.visiting.insert(net) {
            return self.untimed();
        }
        let netlist = self.design.netlist;
        let info = &netlist.nets[net.0 as usize];
        let driver = info.driver.and_then(|id| netlist.get_cell(id));
        let output = info.driver_pin.unwrap_or(0);
        let arrival = match driver {
            // An async block's output: its handshake, not this clock, says
            // when it is read
            Some(cell) if self.async_cells.contains(&cell.id) => Arrival {
                time: self.untimed(),
                from: None,
                route_ps: 0,
                cell_ps: 0,
            },
            Some(cell) => self.output_time(cell, output),
            None => Arrival {
                time: self.untimed(),
                from: None,
                route_ps: 0,
                cell_ps: 0,
            },
        };
        self.visiting.remove(&net);
        self.arrivals.insert(net, arrival);
        arrival.time
    }

    /// Arrival of an input at the cell (latest, or earliest in hold
    /// analysis) and the routing delay part of it, or `None` if it is not
    /// timed.
    fn input_time(&mut self, cell: &Cell, input: usize) -> Option<(i64, GateNetId, i64)> {
        let net = *cell.inputs.get(input)?;
        if self.design.tied.value(cell.id, input).is_some() {
            return None;
        }
        let arrival = self.net_arrival(net);
        if arrival >= NO_PATH {
            return None;
        }
        if self.model.is_dedicated(cell, input) {
            return Some((arrival, net, 0));
        }
        let delays = self
            .model
            .input_pins(cell, input)
            .into_iter()
            .map(|pin| self.route_delay(net, cell.id, pin))
            .collect::<Vec<_>>();
        let routing = if self.early {
            delays.into_iter().min()
        } else {
            delays.into_iter().max()
        }
        .unwrap_or(0);
        Some((arrival + routing, net, routing))
    }

    fn output_time(&mut self, cell: &Cell, output: usize) -> Arrival {
        if let Some(launch) = self.model.launch_ps(cell, output) {
            let clock_input = self.model.launch_clock(cell, output);
            let clock_net = Self::clock_net(cell, clock_input);
            // Pads launch nothing hold has to check
            let other_clock = self
                .launch_clock
                .is_some_and(|clock| clock_net != Some(clock));
            let other_edge = self
                .launch_edge
                .is_some_and(|falling| falling != on_falling_edge(cell, clock_input));
            // A register the design says changes only while the clocks that
            // read it are stopped launches no path either
            let untimed_from = ff_timing_exception(cell) == Some(TimingException::UntimedFrom);
            // In a pass for one launching clock, or for the clocks no
            // divider relates, the other registers launch nothing
            let relation = self
                .targets
                .and_then(|targets| clock_net.and_then(|net| targets.related.get(&net)))
                .copied();
            let other_family = match self.launch_from {
                None => false,
                Some(LaunchFrom::Unrelated) => relation.is_some(),
                Some(LaunchFrom::Clock(launching)) => relation != Some(launching),
            };
            if untimed_from
                || other_edge
                || other_family
                || (self.early && (clock_net.is_none() || other_clock))
            {
                return Arrival {
                    time: NO_PATH,
                    from: None,
                    route_ps: 0,
                    cell_ps: 0,
                };
            }
            // A register launches when its clock reaches it: the clock's
            // routing shows as the routing into the launching cell.
            let clock = self.clock_arrival_on(cell, clock_input);
            return Arrival {
                time: clock + launch,
                from: None,
                route_ps: clock,
                cell_ps: launch,
            };
        }
        // Setup takes the latest timed input, from time zero; hold the
        // earliest
        let mut best = Arrival {
            time: if self.early { NO_PATH } else { 0 },
            from: None,
            route_ps: 0,
            cell_ps: 0,
        };
        // A constant (a cell with no inputs, or one whose every timed arc
        // comes from a constant) never changes, so it launches no path
        let mut arcs = 0;
        let mut timed = 0;
        for input in 0..cell.inputs.len() {
            let Some(delay) = self.model.arc_ps(cell, input, output) else {
                continue;
            };
            arcs += 1;
            if let Some((time, net, route_ps)) = self.input_time(cell, input) {
                timed += 1;
                let candidate = time + delay;
                let better = if self.early {
                    candidate < best.time
                } else {
                    candidate > best.time
                };
                if better {
                    best = Arrival {
                        time: candidate,
                        from: Some(net),
                        route_ps,
                        cell_ps: delay,
                    };
                }
            }
        }
        if timed == 0 {
            best.time = if cell.inputs.is_empty() || arcs > 0 {
                NO_PATH
            } else {
                self.untimed()
            };
        }
        best
    }

    /// The nets on the worst path into `net`, from its start.
    fn nets_through(&self, mut net: GateNetId) -> Vec<GateNetId> {
        let mut nets = vec![net];
        let mut seen = HashSet::from_iter([net]);
        while let Some(Arrival {
            from: Some(previous),
            ..
        }) = self.arrivals.get(&net).copied()
        {
            if !seen.insert(previous) {
                break;
            }
            nets.push(previous);
            net = previous;
        }
        nets.reverse();
        nets
    }

    fn path_steps(&self, nets: &[GateNetId]) -> Vec<PathStep> {
        let netlist = self.design.netlist;
        nets.iter()
            .map(|&net| {
                let info = &netlist.nets[net.0 as usize];
                let driver = info.driver.and_then(|id| netlist.get_cell(id));
                let arrival = self.arrivals.get(&net).copied();
                PathStep {
                    net: info.name.clone(),
                    cell: driver.map(|c| c.path.clone()).unwrap_or_default(),
                    cell_type: driver.map(|c| c.cell_type.clone()).unwrap_or_default(),
                    tile: driver
                        .and_then(|c| self.design.placement.placements.get(&c.id))
                        .map(|loc| (loc.tile_x, loc.tile_y)),
                    arrival: arrival.map_or(0.0, |a| a.time as f64 / PS_PER_NS),
                    route_in: arrival.map_or(0.0, |a| a.route_ps as f64 / PS_PER_NS),
                    cell_delay: arrival.map_or(0.0, |a| a.cell_ps as f64 / PS_PER_NS),
                }
            })
            .collect()
    }
}

/// Analyze a placed and routed design against a clock frequency in MHz.
pub fn analyze<D: Device + ?Sized>(
    device: &D,
    model: &dyn TimingModel,
    design: &PlacedDesign<'_>,
    targets: &ClockTargets,
) -> TimingReport {
    let netlist = design.netlist;
    let async_cells = async_block_cells(netlist);
    // Per clock: registers, the longest path as a whole-period one (for the
    // frequency it allows), and the worst slack
    let mut per_clock: BTreeMap<u32, (usize, f64, f64)> = BTreeMap::new();
    let mut paths = Vec::new();
    let mut engines = Vec::new();

    let passes: Vec<(Option<LaunchFrom>, Option<bool>)> = launch_groups(netlist, targets)
        .into_iter()
        .flat_map(|from| {
            launch_edges(netlist)
                .into_iter()
                .map(move |edge| (from, edge))
        })
        .collect();
    for (pass, (launch_from, launch_edge)) in passes.into_iter().enumerate() {
        let mut engine = Engine {
            device,
            model,
            design,
            drivers: HashMap::new(),
            arrivals: HashMap::new(),
            visiting: HashSet::new(),
            early: false,
            async_cells: async_cells.clone(),
            launch_clock: None,
            launch_edge,
            launch_from,
            targets: Some(targets),
        };
        for cell in &netlist.cells {
            if engine.async_cells.contains(&cell.id) {
                continue;
            }
            let endpoints = model.endpoints(cell);
            if pass == 0 {
                // Each clock the cell samples on, counted once
                let mut clocks: Vec<GateNetId> = Vec::new();
                for endpoint in &endpoints {
                    if let Some(clock) = Engine::<D>::clock_net(cell, endpoint.clock) {
                        if !clocks.contains(&clock) {
                            clocks.push(clock);
                        }
                    }
                }
                for clock in &clocks {
                    per_clock
                        .entry(clock.0)
                        .or_insert((0, 0.0, f64::INFINITY))
                        .0 += 1;
                }
            }
            // The first register of a synchronizer: its input changes with no
            // relation to its clock, so no path into it is timed
            if untimed_into(cell) {
                continue;
            }
            for endpoint in endpoints {
                let Some(clock) = Engine::<D>::clock_net(cell, endpoint.clock) else {
                    continue;
                };
                // The time from the launching edge to the capturing one:
                // the capturing clock's period, or less between two
                // clocks made from one source. Opposite edges halve it.
                let launching = match launch_from {
                    Some(LaunchFrom::Clock(relation)) => Some(relation),
                    _ => None,
                };
                let (period_ns, periods_in_capture) = targets.path_period_ns(launching, clock);
                let half = if launch_edge.unwrap_or(false) != on_falling_edge(cell, endpoint.clock)
                {
                    period_ns / 2.0
                } else {
                    0.0
                };
                let target_ns = targets.capture_budget_ns(cell, 1000.0 / period_ns, half);
                let capture = engine.clock_arrival_on(cell, endpoint.clock);
                let Some(routed) = engine.input_time_at(cell, endpoint) else {
                    continue;
                };
                let (time, net) = routed;
                // From the capturing edge at the clock's source
                let delay_ns = (time + endpoint.setup_ps - capture) as f64 / PS_PER_NS;
                let worst = per_clock.entry(clock.0).or_insert((0, 0.0, f64::INFINITY));
                // The period this path allows; a path with a time of its
                // own (`#[max_delay]`) bounds no clock
                let whole = targets
                    .period_allowed_ns(cell, delay_ns, half > 0.0)
                    .map_or(0.0, |allowed| allowed * periods_in_capture);
                worst.1 = worst.1.max(whole);
                worst.2 = worst.2.min(target_ns - delay_ns);
                let nets = engine.nets_through(net);
                let path = nets
                    .iter()
                    .map(|n| netlist.nets[n.0 as usize].name.clone())
                    .collect::<Vec<_>>();
                paths.push((
                    CriticalPath {
                        delay: delay_ns,
                        required: target_ns,
                        slack: target_ns - delay_ns,
                        source: path.first().cloned().unwrap_or_default(),
                        destination: cell.path.clone(),
                        path,
                        steps: Vec::new(),
                    },
                    nets,
                    clock,
                    whole,
                    engines.len(),
                ));
            }
        }
        engines.push(engine);
    }

    // Worst slack first: with clocks at different frequencies, the longest
    // path need not be the one that fails by most.
    paths.sort_by(|a, b| a.0.slack.total_cmp(&b.0.slack));
    let failing_paths = paths.iter().filter(|p| p.0.slack < 0.0).count();
    let mut by_instance: BTreeMap<&str, (usize, f64)> = BTreeMap::new();
    for (path, ..) in paths.iter().filter(|p| p.0.slack < 0.0) {
        let instance = path
            .destination
            .rsplit_once('.')
            .map_or("", |(parent, _)| parent);
        let entry = by_instance.entry(instance).or_insert((0, 0.0));
        entry.0 += 1;
        entry.1 = entry.1.min(path.slack);
    }
    let mut failing_by_instance: Vec<FailingInstance> = by_instance
        .into_iter()
        .map(|(instance, (endpoints, worst_slack))| FailingInstance {
            instance: instance.to_string(),
            endpoints,
            worst_slack,
        })
        .collect();
    failing_by_instance.sort_by(|a, b| a.worst_slack.total_cmp(&b.worst_slack));
    let worst = paths.first().map(|p| (p.3, p.0.slack, p.2));
    paths.truncate(10);
    let paths: Vec<CriticalPath> = paths
        .into_iter()
        .map(|(mut path, nets, _, _, pass)| {
            path.steps = engines[pass].path_steps(&nets);
            path
        })
        .collect();

    let clock_summaries = per_clock
        .iter()
        .map(|(&net, &(registers, delay, slack))| {
            let clock = GateNetId(net);
            ClockSummary {
                name: netlist.nets[net as usize].name.clone(),
                frequency: if delay > 0.0 {
                    PS_PER_NS / (delay + targets.uncertainty_ns)
                } else {
                    targets.mhz(clock)
                },
                register_count: registers,
                worst_slack: if slack.is_finite() {
                    slack
                } else {
                    targets.required_ns(clock)
                },
            }
        })
        .collect();

    // The report's headline is the clock with the worst slack. Its
    // frequencies count the uncertainty in the period, as the check does.
    let (target_frequency, design_frequency, worst_slack) = match worst {
        Some((delay, slack, clock)) if delay > 0.0 => (
            targets.mhz(clock),
            PS_PER_NS / (delay + targets.uncertainty_ns),
            slack,
        ),
        _ => (targets.default_mhz, targets.default_mhz, 0.0),
    };
    TimingReport {
        target_frequency,
        design_frequency,
        worst_negative_slack: (-worst_slack).max(0.0),
        failing_paths,
        meets_timing: failing_paths == 0,
        clock_summaries,
        critical_paths: paths,
        hold: None,
        bundles: Vec::new(),
        bundles_by_corner: Vec::new(),
        failing_by_instance,
        untimed_switches: Vec::new(),
    }
}

/// Hold check of a placed and routed design: the earliest each register
/// input can change after a clock edge, against the time it must hold after
/// that edge reaches the register. `model` gives the fast corner's delays.
pub fn analyze_hold<D: Device + ?Sized>(
    device: &D,
    model: &dyn TimingModel,
    design: &PlacedDesign<'_>,
    targets: &ClockTargets,
) -> HoldReport {
    let async_cells = async_block_cells(design.netlist);
    let engine = |launch_clock, async_cells, launch_edge| Engine {
        device,
        model,
        design,
        drivers: HashMap::new(),
        arrivals: HashMap::new(),
        visiting: HashSet::new(),
        early: true,
        async_cells,
        launch_clock,
        launch_edge,
        launch_from: None,
        targets: Some(targets),
    };
    let margin_ps = targets.hold_margin_ns * PS_PER_NS;
    // Synchronous registers, timed through everything but async blocks;
    // then each async block's step clock on its own, from its registers to
    // its registers. Its step clock comes from fabric logic, so its skew can
    // be large; what enters from other blocks is held by the handshake.
    let mut groups: Vec<(Option<GateNetId>, Vec<&Cell>)> = vec![(None, Vec::new())];
    let mut by_clock: BTreeMap<u32, Vec<&Cell>> = BTreeMap::new();
    for cell in &design.netlist.cells {
        if async_cells.contains(&cell.id) {
            if let Some(clock) = cell.clock {
                by_clock.entry(clock.0).or_default().push(cell);
            }
        } else {
            groups[0].1.push(cell);
        }
    }
    groups.extend(
        by_clock
            .into_iter()
            .map(|(clock, cells)| (Some(GateNetId(clock)), cells)),
    );
    let mut engines = Vec::new();
    let mut paths = Vec::new();
    // Synchronous registers once per launching edge (see launch_edges); an
    // async block's registers all load on its step clock's rising edge
    let edges = launch_edges(design.netlist);
    for (launch_clock, cells) in groups {
        let group_edges = if launch_clock.is_some() {
            vec![None]
        } else {
            edges.clone()
        };
        for launch_edge in group_edges {
            let mut e = engine(
                launch_clock,
                if launch_clock.is_some() {
                    HashSet::new()
                } else {
                    async_cells.clone()
                },
                launch_edge,
            );
            for cell in &cells {
                if untimed_into(cell) {
                    continue;
                }
                for endpoint in model.endpoints(cell) {
                    let Some(clock) = Engine::<D>::clock_net(cell, endpoint.clock) else {
                        continue;
                    };
                    let capture = e.clock_arrival_on(cell, endpoint.clock);
                    let Some((time, net)) = e.input_time_at(cell, endpoint) else {
                        continue;
                    };
                    // Data launched on the other edge changes half a period
                    // after the capturing edge it must hold for
                    let half = half_period_between(
                        targets,
                        clock,
                        launch_edge,
                        on_falling_edge(cell, endpoint.clock),
                    );
                    let delay = (time - capture) as f64 / PS_PER_NS + half;
                    let required = (endpoint.hold_ps as f64 + margin_ps) / PS_PER_NS;
                    paths.push((delay, required, net, *cell, engines.len()));
                }
            }
            engines.push(e);
        }
    }
    paths.sort_by(|a, b| (a.0 - a.1).total_cmp(&(b.0 - b.1)));
    let violations = paths.iter().filter(|p| p.0 < p.1).count();
    let worst_slack = paths.first().map_or(0.0, |p| p.0 - p.1);
    let netlist = design.netlist;
    let paths = paths
        .into_iter()
        .take(10)
        .map(|(delay, required, net, cell, group)| {
            let engine = &engines[group];
            let nets = engine.nets_through(net);
            let path: Vec<String> = nets
                .iter()
                .map(|n| netlist.nets[n.0 as usize].name.clone())
                .collect();
            CriticalPath {
                delay,
                required,
                slack: delay - required,
                source: path.first().cloned().unwrap_or_default(),
                destination: cell.path.clone(),
                path,
                steps: engine.path_steps(&nets),
            }
        })
        .collect();
    HoldReport {
        worst_slack,
        violations,
        paths,
    }
}

impl<D: Device + ?Sized> Engine<'_, D> {
    /// Arrival at an endpoint, on the router pin that endpoint names.
    fn input_time_at(&mut self, cell: &Cell, endpoint: TimingEndpoint) -> Option<(i64, GateNetId)> {
        let net = *cell.inputs.get(endpoint.input)?;
        if self.design.tied.value(cell.id, endpoint.input).is_some() {
            return None;
        }
        let arrival = self.net_arrival(net);
        if arrival >= NO_PATH {
            return None;
        }
        Some((arrival + self.route_delay(net, cell.id, endpoint.pin), net))
    }
}

/// Routed delays for checking the matched delays of bundled-data async
/// blocks (see `skalp_lir::ncl_bundle`).
struct RoutedBundleDelays<'e, 'a, D: Device + ?Sized> {
    engine: std::cell::RefCell<&'e mut Engine<'a, D>>,
    model: &'a dyn TimingModel,
}

impl<D: Device + ?Sized> RoutedBundleDelays<'_, '_, D> {
    /// Metastability figures of a latch in one LUT with its own feedback,
    /// from the device data where it has them
    fn lut_latch_timing(&self) -> skalp_lir::ncl_bundle::ArbiterTiming {
        lut_latch_timing(self.model)
    }
}

/// Metastability figures of a latch in one LUT with its own feedback, from
/// `model`'s device data where it has them
fn lut_latch_timing(model: &dyn TimingModel) -> skalp_lir::ncl_bundle::ArbiterTiming {
    let default = skalp_lir::ncl_bundle::ArbiterTiming::default();
    match model.metastability(STEP_LATCH_ELEMENT) {
        Some(m) => skalp_lir::ncl_bundle::ArbiterTiming {
            tau_ps: m.tau_ps,
            t0_ps: m.t0_ps,
            measured: true,
            ..default
        },
        None => default,
    }
}

impl<D: Device + ?Sized> skalp_lir::ncl_bundle::BundleDelays for RoutedBundleDelays<'_, '_, D> {
    fn wire_ps(
        &self,
        _netlist: &skalp_lir::gate_netlist::GateNetlist,
        net: GateNetId,
        cell: &Cell,
        input: usize,
    ) -> i64 {
        if self.model.is_dedicated(cell, input) {
            return 0;
        }
        let mut engine = self.engine.borrow_mut();
        self.model
            .input_pins(cell, input)
            .into_iter()
            .map(|pin| engine.route_delay(net, cell.id, pin))
            .max()
            .unwrap_or(0)
    }

    fn wire_classes_ps(
        &self,
        _netlist: &skalp_lir::gate_netlist::GateNetlist,
        net: GateNetId,
        cell: &Cell,
        input: usize,
    ) -> Vec<(String, i64)> {
        if self.model.is_dedicated(cell, input) {
            return Vec::new();
        }
        // The pin whose delay `wire_ps` gives: the slowest of the input's
        let mut engine = self.engine.borrow_mut();
        let Some(pin) = self
            .model
            .input_pins(cell, input)
            .into_iter()
            .max_by_key(|&pin| engine.route_delay(net, cell.id, pin))
        else {
            return Vec::new();
        };
        engine.route_classes(net, cell.id, pin)
    }

    fn clock_wire_ps(
        &self,
        _netlist: &skalp_lir::gate_netlist::GateNetlist,
        net: GateNetId,
        cell: &Cell,
    ) -> i64 {
        self.engine
            .borrow_mut()
            .route_delay(net, cell.id, FF_PIN_CLK)
    }

    fn arc_ps(&self, cell: &Cell, input: usize, output: usize) -> Option<i64> {
        self.model.arc_ps(cell, input, output)
    }

    fn clock_to_out_ps(&self, cell: &Cell) -> i64 {
        self.model.launch_ps(cell, 0).unwrap_or(0)
    }

    fn launches(&self, cell: &Cell, output: usize) -> bool {
        cell.clock.is_some() && self.model.launch_ps(cell, output).is_some()
    }

    fn setup_ps(&self, cell: &Cell, input: usize) -> i64 {
        self.model
            .endpoints(cell)
            .iter()
            .find(|e| e.input == input)
            .map_or(0, |e| e.setup_ps)
    }

    fn hold_ps(&self, cell: &Cell, input: usize) -> i64 {
        self.model
            .endpoints(cell)
            .iter()
            .find(|e| e.input == input)
            .map_or(0, |e| e.hold_ps)
    }

    fn step_latch_timing(&self) -> skalp_lir::ncl_bundle::ArbiterTiming {
        self.lut_latch_timing()
    }

    /// An arbiter's mutual exclusion is also one LUT with its own feedback
    /// (`skalp_lir::gate_netlist::ARBITER_MUTEX_INIT`), the same element as
    /// the step latch
    fn arbiter_timing(&self) -> skalp_lir::ncl_bundle::ArbiterTiming {
        self.lut_latch_timing()
    }
}

/// Check the matched delays of bundled-data async blocks against routed
/// delays from `model` (one corner).
pub fn check_bundles<D: Device + ?Sized>(
    device: &D,
    model: &dyn TimingModel,
    design: &PlacedDesign<'_>,
) -> Vec<skalp_lir::ncl_bundle::BundleCheck> {
    let mut engine = Engine {
        device,
        model,
        design,
        drivers: HashMap::new(),
        arrivals: HashMap::new(),
        visiting: HashSet::new(),
        early: false,
        async_cells: HashSet::new(),
        launch_clock: None,
        launch_edge: None,
        launch_from: None,
        targets: None,
    };
    let delays = RoutedBundleDelays {
        engine: std::cell::RefCell::new(&mut engine),
        model,
    };
    skalp_lir::ncl_bundle::check_matched_delays(design.netlist, &delays)
}

/// Check the matched delays of bundled-data async blocks at a device's
/// calibrated corner: `calibration` (see [`skalp_lir::delay_calibration`])
/// applied to the routed delays of its corner and its `from` corner, found
/// by name in `corners`. Metastability figures of the step latches and
/// arbiters come from `model`, as the other corners' checks take them.
pub fn check_bundles_calibrated(
    model: &dyn TimingModel,
    netlist: &skalp_lir::gate_netlist::GateNetlist,
    calibration: &skalp_lir::delay_calibration::DelayCalibration,
    corners: &[&skalp_lir::timed_sim::DelayAnnotation],
) -> Result<Vec<skalp_lir::ncl_bundle::BundleCheck>, crate::error::PlaceRouteError> {
    let named = |name: &str| corners.iter().copied().find(|d| d.corner == name);
    let base = named(&calibration.corner).ok_or_else(|| {
        crate::error::PlaceRouteError::TimingFailed(format!(
            "the delay calibration scales the '{}' corner, which place and route did not time",
            calibration.corner
        ))
    })?;
    let (delays, _) = skalp_lir::timed_sim::DelayAnnotation::calibrated(
        base,
        named(&calibration.from),
        calibration,
        netlist,
    )
    .map_err(|e| crate::error::PlaceRouteError::TimingFailed(format!("delay calibration: {e}")))?;
    let delays = CalibratedBundleDelays {
        delays: &delays,
        latch: lut_latch_timing(model),
    };
    Ok(skalp_lir::ncl_bundle::check_matched_delays(
        netlist, &delays,
    ))
}

/// Check the matched delays of bundled-data async blocks for any part the
/// vendor's corners bound, without knowing where in that range each kind of
/// delay sits on the part: the paths a matched delay covers at one corner and
/// the delay's own cells (its chain, its AND and the step latch) at the other.
///
/// Checking each corner on its own assumes every delay of the die sits at
/// the same point between the corners. It does not: on a measured LFCPNX,
/// LUTs sat near half the slow corner and medium wires at it, so a chain of
/// LUTs covering a path of wires fell short on silicon while both corners
/// passed. Here every check is made twice, once with the covered paths at
/// `slow` and the matched delays' cells at `fast` (what setup-like checks
/// need) and once the other way round (holds), and the worse of each is kept
/// by [`summarize_bundles`]. Setup and hold requirements take the larger of
/// the two corners'. Metastability figures come from `model`.
pub fn check_bundles_across_corners(
    model: &dyn TimingModel,
    netlist: &skalp_lir::gate_netlist::GateNetlist,
    slow: &skalp_lir::timed_sim::DelayAnnotation,
    fast: &skalp_lir::timed_sim::DelayAnnotation,
) -> Vec<(&'static str, Vec<skalp_lir::ncl_bundle::BundleCheck>)> {
    let latch = lut_latch_timing(model);
    let check = |control_slow: bool| {
        let delays = AcrossCornerDelays {
            slow,
            fast,
            control_slow,
            latch,
        };
        skalp_lir::ncl_bundle::check_matched_delays(netlist, &delays)
    };
    // The two are independent, and each takes seconds on a large design
    std::thread::scope(|scope| {
        let fast_control = scope.spawn(|| check(false));
        let slow_control = check(true);
        vec![
            (
                "slow paths, fast delays",
                fast_control.join().expect("matched delay check"),
            ),
            ("fast paths, slow delays", slow_control),
        ]
    })
}

/// Delays of a routed design with a bundled-data block's own timing cells
/// at one corner and every other cell at the other (see
/// [`check_bundles_across_corners`]); a wire takes the corner of the cell it
/// enters
struct AcrossCornerDelays<'a> {
    slow: &'a skalp_lir::timed_sim::DelayAnnotation,
    fast: &'a skalp_lir::timed_sim::DelayAnnotation,
    /// The timing cells at the slow corner (and the rest at the fast one)
    control_slow: bool,
    latch: skalp_lir::ncl_bundle::ArbiterTiming,
}

impl AcrossCornerDelays<'_> {
    fn of(&self, cell: &Cell) -> &skalp_lir::timed_sim::DelayAnnotation {
        let control = skalp_lir::delay_calibration::is_bundle_timing_cell(cell);
        if control == self.control_slow {
            self.slow
        } else {
            self.fast
        }
    }
}

impl skalp_lir::ncl_bundle::BundleDelays for AcrossCornerDelays<'_> {
    fn wire_ps(
        &self,
        netlist: &skalp_lir::gate_netlist::GateNetlist,
        net: GateNetId,
        cell: &Cell,
        input: usize,
    ) -> i64 {
        // A measured net's rail is timed at the paths' corner on both sides
        // of a check: the data and the completion that watches it take the
        // same route
        let annotation = if skalp_lir::delay_calibration::is_measured_wire(netlist, net) {
            if self.control_slow {
                self.fast
            } else {
                self.slow
            }
        } else {
            self.of(cell)
        };
        annotation.wire_ps(netlist, net, cell, input)
    }
    fn clock_wire_ps(
        &self,
        netlist: &skalp_lir::gate_netlist::GateNetlist,
        net: GateNetId,
        cell: &Cell,
    ) -> i64 {
        self.of(cell).clock_wire_ps(netlist, net, cell)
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
    fn arbiter_timing(&self) -> skalp_lir::ncl_bundle::ArbiterTiming {
        self.latch
    }
}

/// Calibrated routed delays, with the device's latch metastability
struct CalibratedBundleDelays<'a> {
    delays: &'a skalp_lir::timed_sim::DelayAnnotation,
    latch: skalp_lir::ncl_bundle::ArbiterTiming,
}

impl skalp_lir::ncl_bundle::BundleDelays for CalibratedBundleDelays<'_> {
    fn wire_ps(
        &self,
        netlist: &skalp_lir::gate_netlist::GateNetlist,
        net: GateNetId,
        cell: &Cell,
        input: usize,
    ) -> i64 {
        self.delays.wire_ps(netlist, net, cell, input)
    }
    fn clock_wire_ps(
        &self,
        netlist: &skalp_lir::gate_netlist::GateNetlist,
        net: GateNetId,
        cell: &Cell,
    ) -> i64 {
        self.delays.clock_wire_ps(netlist, net, cell)
    }
    fn arc_ps(&self, cell: &Cell, input: usize, output: usize) -> Option<i64> {
        self.delays.arc_ps(cell, input, output)
    }
    fn clock_to_out_ps(&self, cell: &Cell) -> i64 {
        self.delays.clock_to_out_ps(cell)
    }
    fn launches(&self, cell: &Cell, output: usize) -> bool {
        self.delays.launches(cell, output)
    }
    fn setup_ps(&self, cell: &Cell, input: usize) -> i64 {
        self.delays.setup_ps(cell, input)
    }
    fn hold_ps(&self, cell: &Cell, input: usize) -> i64 {
        self.delays.hold_ps(cell, input)
    }
    fn arbiter_timing(&self) -> skalp_lir::ncl_bundle::ArbiterTiming {
        self.latch
    }
}

/// Every delay of a routed design that a timed simulation needs, from
/// `model` (one corner), keyed to the routed netlist
pub fn annotate_delays<D: Device + ?Sized>(
    device: &D,
    model: &dyn TimingModel,
    design: &PlacedDesign<'_>,
    corner: &str,
) -> skalp_lir::timed_sim::DelayAnnotation {
    let mut engine = Engine {
        device,
        model,
        design,
        drivers: HashMap::new(),
        arrivals: HashMap::new(),
        visiting: HashSet::new(),
        early: false,
        async_cells: HashSet::new(),
        launch_clock: None,
        launch_edge: None,
        launch_from: None,
        targets: None,
    };
    let delays = RoutedBundleDelays {
        engine: std::cell::RefCell::new(&mut engine),
        model,
    };
    skalp_lir::timed_sim::DelayAnnotation::capture(design.netlist, &delays, corner)
}

/// The routing load of every net of a routed design, for switching
/// energy: the delays (from `model`, at `corner`) of the routing switches
/// each net uses, summed with each switch once
pub fn net_loads(
    model: &dyn TimingModel,
    netlist: &skalp_lir::gate_netlist::GateNetlist,
    routing: &crate::router::RoutingResult,
    corner: &str,
) -> skalp_lir::switching_energy::NetLoads {
    let mut routing_ps = vec![0i64; netlist.nets.len()];
    let mut switches = vec![0u32; netlist.nets.len()];
    for (net, route) in &routing.routes {
        let Some(slot) = routing_ps.get_mut(net.0 as usize) else {
            continue;
        };
        let mut pips = route.pips.clone();
        pips.sort_unstable_by_key(|p| p.0);
        pips.dedup();
        *slot = pips.iter().map(|&p| model.interconnect_ps(p).max(0)).sum();
        switches[net.0 as usize] = pips.len() as u32;
    }
    skalp_lir::switching_energy::NetLoads {
        corner: corner.to_string(),
        routing_ps,
        switches,
    }
}

/// The routed switches `model` has no delay for (timed as 0 ps), one entry
/// per delay class with how many switches and nets use it and one net for an
/// example, most-used first. A routed path through such a switch is faster
/// in timing than on silicon by however long the switch really takes.
pub fn untimed_switches(
    model: &dyn TimingModel,
    netlist: &skalp_lir::gate_netlist::GateNetlist,
    routing: &crate::router::RoutingResult,
) -> Vec<super::UntimedSwitches> {
    let mut by_class: BTreeMap<String, (usize, BTreeSet<u32>)> = BTreeMap::new();
    for (&net, route) in &routing.routes {
        let mut pips = route.pips.clone();
        pips.sort_unstable_by_key(|p| p.0);
        pips.dedup();
        for pip in pips {
            if let Some(class) = model.untimed_pip(pip) {
                let entry = by_class.entry(class).or_default();
                entry.0 += 1;
                entry.1.insert(net.0);
            }
        }
    }
    let mut out: Vec<super::UntimedSwitches> = by_class
        .into_iter()
        .map(|(class, (switches, nets))| super::UntimedSwitches {
            class,
            switches,
            nets: nets.len(),
            example_net: nets
                .iter()
                .next()
                .and_then(|&n| netlist.nets.get(n as usize))
                .map(|n| n.name.clone())
                .unwrap_or_default(),
        })
        .collect();
    out.sort_by(|a, b| b.nets.cmp(&a.nets).then(a.class.cmp(&b.class)));
    out
}

/// Every routed net's switches with their wires, delay classes and delays
/// at `model`'s corner, and every cell's placement (`design_routes.json`)
pub fn routed_switches<D: Device + ?Sized>(
    device: &D,
    model: &dyn TimingModel,
    netlist: &skalp_lir::gate_netlist::GateNetlist,
    placement: &crate::placer::PlacementResult,
    routing: &crate::router::RoutingResult,
) -> (Vec<super::PlacedCell>, Vec<super::RoutedNetSwitches>) {
    let wire_name = |wire: WireId| {
        device
            .wire(wire)
            .map_or_else(|| format!("wire{}", wire.0), |w| w.name.clone())
    };
    let mut cells: Vec<super::PlacedCell> = placement
        .placements
        .iter()
        .filter_map(|(id, loc)| {
            netlist
                .cells
                .get(id.0 as usize)
                .map(|cell| super::PlacedCell {
                    cell: cell.path.clone(),
                    x: loc.tile_x,
                    y: loc.tile_y,
                    bel: loc.bel_index,
                })
        })
        .collect();
    cells.sort_by(|a, b| a.cell.cmp(&b.cell).then(a.bel.cmp(&b.bel)));
    let mut nets: Vec<super::RoutedNetSwitches> = routing
        .routes
        .iter()
        .filter(|(_, route)| !route.pips.is_empty())
        .map(|(net, route)| super::RoutedNetSwitches {
            net: netlist
                .nets
                .get(net.0 as usize)
                .map_or_else(|| format!("net{}", net.0), |n| n.name.clone()),
            switches: route
                .pips
                .iter()
                .filter_map(|&pip| {
                    let info = device.pip(pip)?;
                    Some(super::RoutedSwitch {
                        from: wire_name(info.src_wire),
                        to: wire_name(info.dst_wire),
                        class: model.pip_class(pip),
                        ps: model.interconnect_ps(pip),
                    })
                })
                .collect(),
        })
        .collect();
    nets.sort_by(|a, b| a.net.cmp(&b.net));
    (cells, nets)
}

/// Worst-corner summary of bundle checks made at several named corners
pub fn summarize_bundles(
    corners: &[(&str, Vec<skalp_lir::ncl_bundle::BundleCheck>)],
) -> Vec<super::BundleReport> {
    let mut by_key: BTreeMap<(String, &'static str), super::BundleReport> = BTreeMap::new();
    for (corner, checks) in corners {
        for c in checks {
            let slack_ns = c.slack_ps() as f64 / PS_PER_NS;
            let key = (c.delay_path.clone(), c.times);
            let worse = by_key.get(&key).is_none_or(|r| slack_ns < r.slack_ns);
            let unmeasured =
                c.unmeasured_settle || by_key.get(&key).is_some_and(|r| r.unmeasured_settle);
            if worse {
                by_key.insert(
                    key,
                    super::BundleReport {
                        block: c.prefix.trim_end_matches('.').to_string(),
                        delay: c.delay_path.clone(),
                        times: c.times.to_string(),
                        data_ns: c.data_ps as f64 / PS_PER_NS,
                        control_ns: c.control_ps as f64 / PS_PER_NS,
                        slack_ns,
                        chain_len: c.chain_len,
                        corner: corner.to_string(),
                        unmeasured_settle: unmeasured,
                        tap_saves_ns: c
                            .tap_saves_ps
                            .iter()
                            .map(|&(k, p)| (k, p as f64 / PS_PER_NS))
                            .collect(),
                    },
                );
            } else if let Some(r) = by_key.get_mut(&key) {
                r.unmeasured_settle |= unmeasured;
            }
        }
    }
    by_key.into_values().collect()
}

/// Cells of the bundled-data async blocks of a netlist (found from their
/// matched delays)
pub(crate) fn async_block_cells(netlist: &skalp_lir::gate_netlist::GateNetlist) -> HashSet<CellId> {
    let prefixes: Vec<String> = skalp_lir::ncl_bundle::find_matched_delays(netlist)
        .into_iter()
        .map(|m| m.prefix)
        .collect();
    let mut cells = HashSet::new();
    if prefixes.is_empty() {
        return cells;
    }
    for cell in &netlist.cells {
        if prefixes.iter().any(|p| cell.path.starts_with(p.as_str())) {
            cells.insert(cell.id);
        }
    }
    cells
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::bitstream::prepare::TiedInputs;
    use crate::device::ice40::{Ice40Device, Ice40Variant};
    use crate::placer::PlacementResult;
    use crate::router::RoutingResult;
    use skalp_lir::gate_netlist::{GateNet, GateNetlist};

    /// Registers launch 100 ps after their clock; a logic cell's first input
    /// is 9 ns slow, its others 100 ps; registers sample input 0
    struct Stub;

    impl TimingModel for Stub {
        fn interconnect_ps(&self, _pip: PipId) -> i64 {
            0
        }
        fn launch_ps(&self, cell: &Cell, _output: usize) -> Option<i64> {
            cell.clock.map(|_| 100)
        }
        fn arc_ps(&self, cell: &Cell, input: usize, _output: usize) -> Option<i64> {
            if cell.clock.is_some() {
                return None;
            }
            Some(if input == 0 { 9000 } else { 100 })
        }
        fn endpoints(&self, cell: &Cell) -> Vec<TimingEndpoint> {
            if cell.clock.is_none() {
                return Vec::new();
            }
            vec![TimingEndpoint {
                input: 0,
                pin: 0,
                setup_ps: 0,
                hold_ps: 0,
                clock: None,
            }]
        }
    }

    /// Cells' own delays at one corner: `lut_ps` through a LUT and from a
    /// register's clock, `carry_ps` through a carry cell; no wire delay
    struct CornerDelays {
        lut_ps: i64,
        carry_ps: i64,
    }

    impl skalp_lir::ncl_bundle::BundleDelays for CornerDelays {
        fn wire_ps(&self, _: &GateNetlist, _: GateNetId, _: &Cell, _: usize) -> i64 {
            0
        }
        fn clock_wire_ps(&self, _: &GateNetlist, _: GateNetId, _: &Cell) -> i64 {
            0
        }
        fn arc_ps(&self, cell: &Cell, _: usize, _: usize) -> Option<i64> {
            Some(if cell.cell_type == "CCU2" {
                self.carry_ps
            } else {
                self.lut_ps
            })
        }
        fn clock_to_out_ps(&self, _: &Cell) -> i64 {
            self.lut_ps
        }
        fn setup_ps(&self, _: &Cell, _: usize) -> i64 {
            0
        }
    }

    /// A self-timed block (`go` and `done` matched delays of one LUT and an
    /// AND each) whose register feeds itself through two carry cells
    fn block_with_carry_feedback() -> GateNetlist {
        let mut netlist = GateNetlist::new("top".into(), "test".into());
        let req = netlist.add_input("req".into());
        let ack = netlist.add_output("ack".into());
        let net = |netlist: &mut GateNetlist, name: &str| {
            netlist.add_net(GateNet::new(GateNetId(0), name.to_string()))
        };
        let go = net(&mut netlist, "top.u.__ncl_go");
        for (name, from, out) in [("go", req, go), ("done", go, ack)] {
            let chained = net(&mut netlist, &format!("top.u.{name}_d0"));
            for (path, inputs, output) in [
                (format!("top.u.ncl_bundle.{name}_0"), vec![from], chained),
                (
                    format!("top.u.ncl_bundle.{name}_and"),
                    vec![from, chained],
                    out,
                ),
            ] {
                let mut cell = Cell::new_comb(
                    CellId(0),
                    "LUT4".into(),
                    "test".into(),
                    0.0,
                    path,
                    inputs,
                    vec![output],
                );
                cell.source_op = Some(skalp_lir::gate_netlist::MATCHED_DELAY_OP.to_string());
                netlist.add_cell(cell);
            }
        }
        let q = net(&mut netlist, "top.u.q");
        let mut d = q;
        for k in 0..2 {
            let next = net(&mut netlist, &format!("top.u.n{k}"));
            netlist.add_cell(Cell::new_comb(
                CellId(0),
                "CCU2".into(),
                "test".into(),
                0.0,
                format!("top.u.inc{k}"),
                vec![d],
                vec![next],
            ));
            d = next;
        }
        netlist.add_cell(Cell::new_seq(
            CellId(0),
            "FD1P3IX".into(),
            "test".into(),
            0.0,
            "top.u.state".into(),
            vec![d],
            vec![q],
            go,
            None,
        ));
        netlist.rebuild_net_connectivity();
        netlist
    }

    /// A block whose next state settles in time at both corners can still
    /// miss `done` on silicon, where its carry cells sit nearer the slow
    /// corner than the LUTs of its matched delay: the calibrated corner's
    /// check finds it
    #[test]
    fn matched_delays_are_checked_at_the_calibrated_corner() {
        use skalp_lir::timed_sim::DelayAnnotation;
        let netlist = block_with_carry_feedback();
        let slow = DelayAnnotation::capture(
            &netlist,
            &CornerDelays {
                lut_ps: 100,
                carry_ps: 40,
            },
            "slow",
        );
        let fast = DelayAnnotation::capture(
            &netlist,
            &CornerDelays {
                lut_ps: 100,
                carry_ps: 20,
            },
            "fast",
        );
        let next_state = |checks: &[skalp_lir::ncl_bundle::BundleCheck]| {
            checks
                .iter()
                .find(|c| c.times == "next state")
                .expect("a next-state check")
                .slack_ps()
        };
        // go at 200, done at 400; the register launches at 300
        assert_eq!(
            next_state(&skalp_lir::ncl_bundle::check_matched_delays(
                &netlist, &slow
            )),
            20
        );
        assert_eq!(
            next_state(&skalp_lir::ncl_bundle::check_matched_delays(
                &netlist, &fast
            )),
            60
        );
        // On silicon the carry cells are twice as slow as at the slow
        // corner, the LUTs as at it
        let calibration = skalp_lir::delay_calibration::DelayCalibration::from_json(
            r#"{"corner": "slow", "cells": [
                {"cell": "CCU2", "factor": 2.0}, {"cell": "*", "factor": 1.0}]}"#,
        )
        .unwrap();
        let checks = check_bundles_calibrated(&Stub, &netlist, &calibration, &[&slow, &fast])
            .expect("the calibration's corner was timed");
        assert_eq!(next_state(&checks), -60);

        // A calibration of a corner place and route did not time
        let typical =
            skalp_lir::delay_calibration::DelayCalibration::from_json(r#"{"corner": "typical"}"#)
                .unwrap();
        assert!(check_bundles_calibrated(&Stub, &netlist, &typical, &[&slow, &fast]).is_err());
    }

    /// Each corner on its own passes; a part whose LUTs (the matched delay)
    /// are as fast as the fast corner's while the rest is as slow as the
    /// slow corner's does not, and the check across the corners finds it.
    /// Its other half (paths fast, delays slow) is the one holds need.
    #[test]
    fn matched_delays_are_checked_across_the_corners() {
        use skalp_lir::timed_sim::DelayAnnotation;
        let netlist = block_with_carry_feedback();
        let slow = DelayAnnotation::capture(
            &netlist,
            &CornerDelays {
                lut_ps: 100,
                carry_ps: 40,
            },
            "slow",
        );
        let fast = DelayAnnotation::capture(
            &netlist,
            &CornerDelays {
                lut_ps: 50,
                carry_ps: 20,
            },
            "fast",
        );
        let next_state = |checks: &[skalp_lir::ncl_bundle::BundleCheck]| {
            checks
                .iter()
                .find(|c| c.times == "next state")
                .expect("a next-state check")
                .slack_ps()
        };
        // slow: go at 200, done at 400, the next state at 200 + 100 + 2 x 40;
        // fast: go at 100, done at 200, the next state at 100 + 50 + 2 x 20
        assert_eq!(
            next_state(&skalp_lir::ncl_bundle::check_matched_delays(
                &netlist, &slow
            )),
            20
        );
        assert_eq!(
            next_state(&skalp_lir::ncl_bundle::check_matched_delays(
                &netlist, &fast
            )),
            10
        );
        let across = check_bundles_across_corners(&Stub, &netlist, &slow, &fast);
        assert_eq!(across.len(), 2);
        // paths slow, delays fast: go and done at 100 and 200, the register
        // launches 100 after go and the carries take 80
        assert_eq!(next_state(&across[0].1), -80);
        // paths fast, delays slow: done at 400, the next state at 200 + 50 + 40
        assert_eq!(next_state(&across[1].1), 110);
        // summarized, the worse of every check is kept
        let report = summarize_bundles(&across);
        let worst = report
            .iter()
            .find(|b| b.times == "next state")
            .expect("a next-state report");
        assert_eq!(worst.corner, "slow paths, fast delays");
        assert!(worst.slack_ns < 0.0);
    }

    /// A constant never changes, so the slow arc from the one that drives
    /// a logic cell's first input is no path: the register-to-register path
    /// through the cell's other input is the one timed
    #[test]
    fn constants_launch_no_path() {
        let mut netlist = GateNetlist::new("top".into(), "test".into());
        let net = |netlist: &mut GateNetlist, name: &str| {
            netlist.add_net(GateNet::new(GateNetId(0), name.to_string()))
        };
        let clk = net(&mut netlist, "clk");
        let constant = net(&mut netlist, "constant");
        let q = net(&mut netlist, "q");
        let d = net(&mut netlist, "d");
        netlist.add_cell(Cell::new_comb(
            CellId(0),
            "LUT4".into(),
            "test".into(),
            0.0,
            "constant_driver".into(),
            Vec::new(),
            vec![constant],
        ));
        netlist.add_cell(Cell::new_comb(
            CellId(0),
            "LUT4".into(),
            "test".into(),
            0.0,
            "logic".into(),
            vec![constant, q],
            vec![d],
        ));
        netlist.add_cell(Cell::new_seq(
            CellId(0),
            "DFF".into(),
            "test".into(),
            0.0,
            "reg".into(),
            vec![d],
            vec![q],
            clk,
            None,
        ));
        let (placement, routing, tied) = (
            PlacementResult::default(),
            RoutingResult::default(),
            TiedInputs::default(),
        );
        let design = PlacedDesign {
            netlist: &netlist,
            placement: &placement,
            routing: &routing,
            tied: &tied,
        };
        let device = Ice40Device::new(Ice40Variant::Hx1k);
        let report = analyze(&device, &Stub, &design, &ClockTargets::uniform(100.0));
        let path = report
            .critical_paths
            .first()
            .expect("the register is timed");
        assert_eq!(path.source, "q", "{path:?}");
        assert!((path.delay - 0.2).abs() < 1e-9, "{path:?}");
        assert!(report.meets_timing);
    }

    /// Two registers feeding each other through a 9 ns arc: with one on the
    /// falling edge both paths are half-period ones and fail at 100 MHz, as
    /// both on the rising edge they meet the period. Hold gains the half
    /// period.
    #[test]
    fn paths_between_clock_edges_get_half_a_period() {
        let build = |falling: bool| {
            let mut netlist = GateNetlist::new("top".into(), "test".into());
            let net = |netlist: &mut GateNetlist, name: &str| {
                netlist.add_net(GateNet::new(GateNetId(0), name.to_string()))
            };
            let clk = net(&mut netlist, "clk");
            let (qa, da, qb, db) = (
                net(&mut netlist, "qa"),
                net(&mut netlist, "da"),
                net(&mut netlist, "qb"),
                net(&mut netlist, "db"),
            );
            for (name, input, output) in [("la", qb, da), ("lb", qa, db)] {
                netlist.add_cell(Cell::new_comb(
                    CellId(0),
                    "LUT4".into(),
                    "test".into(),
                    0.0,
                    name.into(),
                    vec![input],
                    vec![output],
                ));
            }
            for (name, d, q, on_fall) in [("ra", da, qa, false), ("rb", db, qb, falling)] {
                let id = netlist.add_cell(Cell::new_seq(
                    CellId(0),
                    "DFF".into(),
                    "test".into(),
                    0.0,
                    name.into(),
                    vec![d],
                    vec![q],
                    clk,
                    None,
                ));
                if on_fall {
                    netlist.cells[id.0 as usize].parameters.insert(
                        skalp_lir::gate_netlist::FF_CLOCK_EDGE_PARAM.to_string(),
                        skalp_lir::gate_netlist::FF_CLOCK_FALLING.to_string(),
                    );
                }
            }
            netlist
        };
        let (placement, routing, tied) = (
            PlacementResult::default(),
            RoutingResult::default(),
            TiedInputs::default(),
        );
        let device = Ice40Device::new(Ice40Variant::Hx1k);
        let targets = ClockTargets::uniform(100.0);
        for falling in [false, true] {
            let netlist = build(falling);
            let design = PlacedDesign {
                netlist: &netlist,
                placement: &placement,
                routing: &routing,
                tied: &tied,
            };
            let report = analyze(&device, &Stub, &design, &targets);
            assert_eq!(
                report.critical_paths.len(),
                2,
                "{falling}: {:#?}",
                report.critical_paths
            );
            for path in &report.critical_paths {
                assert!((path.delay - 9.1).abs() < 1e-9, "{path:?}");
                let required = if falling { 5.0 } else { 10.0 } - targets.uncertainty_ns;
                assert!(
                    (path.required - required).abs() < 1e-9,
                    "{falling}: {path:?}"
                );
            }
            assert_eq!(report.meets_timing, !falling);
            // The pair needs twice the half-period path's delay
            let period = if falling { 2.0 * 9.1 } else { 9.1 } + targets.uncertainty_ns;
            assert!(
                (report.design_frequency - 1000.0 / period).abs() < 1e-6,
                "{falling}: {}",
                report.design_frequency
            );
            let hold = analyze_hold(&device, &Stub, &design, &targets);
            let gain = if falling { 5.0 } else { 0.0 };
            assert!(
                (hold.worst_slack - (9.1 + gain - targets.hold_margin_ns)).abs() < 1e-9,
                "{falling}: {hold:?}"
            );
        }
    }

    /// A register divides `clk` (200 MHz) by two, and its output clocks
    /// `rs` and `rs2`. A path that stays on the divided clock has its
    /// period, 10 ns; a path between it and `clk`, either way, has one
    /// period of `clk`. The divided clock leaves its divider 100 ps after
    /// `clk` arrives there, which a path into it gains for setup and
    /// loses for hold.
    #[test]
    fn paths_on_and_across_a_divided_clock_get_the_time_between_their_edges() {
        use skalp_lir::gate_netlist::{TimingException, FF_TIMING_PARAM};
        let mut netlist = GateNetlist::new("top".into(), "test".into());
        let mut net = |name: &str| netlist.add_net(GateNet::new(GateNetId(0), name.to_string()));
        let (clk, half, constant) = (net("clk"), net("half"), net("constant"));
        let (toggled, qf, df, ds, qs, ds2, qs2, df2, qf2) = (
            net("toggled"),
            net("qf"),
            net("df"),
            net("ds"),
            net("qs"),
            net("ds2"),
            net("qs2"),
            net("df2"),
            net("qf2"),
        );
        netlist.add_cell(Cell::new_comb(
            CellId(0),
            "LUT4".into(),
            "test".into(),
            0.0,
            "constant_driver".into(),
            Vec::new(),
            vec![constant],
        ));
        // A LUT's first input is 9 ns slow, its second 100 ps
        let fast = |from| vec![constant, from];
        let slow = |from| vec![from];
        for (name, inputs, output) in [
            ("l_toggle", fast(half), toggled),
            ("l_f", fast(qf), df),
            ("l_fs", fast(qf), ds),
            ("l_ss", slow(qs), ds2),
            ("l_sf", fast(qs), df2),
        ] {
            netlist.add_cell(Cell::new_comb(
                CellId(0),
                "LUT4".into(),
                "test".into(),
                0.0,
                name.into(),
                inputs,
                vec![output],
            ));
        }
        for (name, d, q, clock) in [
            ("divider", toggled, half, clk),
            ("rf", df, qf, clk),
            ("rs", ds, qs, half),
            ("rs2", ds2, qs2, half),
            ("rf2", df2, qf2, clk),
        ] {
            let id = netlist.add_cell(Cell::new_seq(
                CellId(0),
                "DFF".into(),
                "test".into(),
                0.0,
                name.into(),
                vec![d],
                vec![q],
                clock,
                None,
            ));
            if name == "divider" {
                netlist.cells[id.0 as usize].parameters.insert(
                    FF_TIMING_PARAM.to_string(),
                    TimingException::DividesClock(2).param(),
                );
            }
        }
        let (placement, routing, tied) = (
            PlacementResult::default(),
            RoutingResult::default(),
            TiedInputs::default(),
        );
        let design = PlacedDesign {
            netlist: &netlist,
            placement: &placement,
            routing: &routing,
            tied: &tied,
        };
        let device = Ice40Device::new(Ice40Variant::Hx1k);
        let targets = ClockTargets::derive(&netlist, 200.0, |_, _| Vec::new());
        assert_eq!(targets.mhz(clk), 200.0);
        assert_eq!(targets.mhz(half), 100.0);

        let report = analyze(&device, &Stub, &design, &targets);
        // (register, delay from the capturing edge, time the path has)
        let expected = [
            ("divider", 0.2, 5.0),
            ("rf", 0.2, 5.0),
            // From `clk`: launched at 0, captured 100 ps late
            ("rs", 0.1, 5.0),
            // Within the divided clock: its own period
            ("rs2", 9.1, 10.0),
            // Into `clk`: launched 100 ps late
            ("rf2", 0.3, 5.0),
        ];
        assert_eq!(
            report.critical_paths.len(),
            expected.len(),
            "{:#?}",
            report.critical_paths
        );
        for (register, delay, required) in expected {
            let path = report
                .critical_paths
                .iter()
                .find(|p| p.destination == register)
                .unwrap_or_else(|| panic!("a path into {register}"));
            assert!((path.delay - delay).abs() < 1e-9, "{path:?}");
            assert!((path.required - required).abs() < 1e-9, "{path:?}");
        }
        assert!(report.meets_timing, "{report:#?}");
        // Each clock's frequency is what its paths allow: `clk` its
        // longest path of 0.3 ns; the divided clock 9.1 ns for the path
        // inside it (the 0.1 ns path from `clk` allows it 0.2 ns)
        let frequency = |name: &str| {
            report
                .clock_summaries
                .iter()
                .find(|c| c.name == name)
                .unwrap_or_else(|| panic!("clock {name}"))
                .frequency
        };
        assert!((frequency("clk") - 1000.0 / 0.3).abs() < 1e-6);
        assert!((frequency("half") - 1000.0 / 9.1).abs() < 1e-6);

        // Hold: `rs` sees its data 200 ps after `clk` and its clock 100 ps
        // after it
        let hold = analyze_hold(&device, &Stub, &design, &targets);
        assert!((hold.worst_slack - 0.1).abs() < 1e-9, "{hold:?}");

        // Without the relation every register is on a clock of its own
        // frequency, and the path inside the divided clock fails at the
        // default
        let unrelated = ClockTargets::uniform(200.0);
        let report = analyze(&device, &Stub, &design, &unrelated);
        assert_eq!(report.failing_paths, 1, "{:#?}", report.critical_paths);
    }

    /// Two registers on one clock, each feeding the other through one
    /// LUT; `ra` carries `exception`
    fn register_pair(exception: skalp_lir::gate_netlist::TimingException) -> GateNetlist {
        use skalp_lir::gate_netlist::FF_TIMING_PARAM;
        let mut netlist = GateNetlist::new("top".into(), "test".into());
        let net = |netlist: &mut GateNetlist, name: &str| {
            netlist.add_net(GateNet::new(GateNetId(0), name.to_string()))
        };
        let clk = net(&mut netlist, "clk");
        let (qa, da, qb, db) = (
            net(&mut netlist, "qa"),
            net(&mut netlist, "da"),
            net(&mut netlist, "qb"),
            net(&mut netlist, "db"),
        );
        for (name, input, output) in [("la", qb, da), ("lb", qa, db)] {
            netlist.add_cell(Cell::new_comb(
                CellId(0),
                "LUT4".into(),
                "test".into(),
                0.0,
                name.into(),
                vec![input],
                vec![output],
            ));
        }
        for (name, d, q) in [("ra", da, qa), ("rb", db, qb)] {
            let id = netlist.add_cell(Cell::new_seq(
                CellId(0),
                "DFF".into(),
                "test".into(),
                0.0,
                name.into(),
                vec![d],
                vec![q],
                clk,
                None,
            ));
            if name == "ra" {
                netlist.cells[id.0 as usize]
                    .parameters
                    .insert(FF_TIMING_PARAM.to_string(), exception.param());
            }
        }
        netlist
    }

    /// Two registers feeding each other through a 9 ns arc. Marking `ra`
    /// untimed-from (`#[cdc(cdc_type = quasi_static)]`) leaves only the path
    /// launched from `rb`; marking it untimed-to (a synchronizer's first
    /// stage) leaves only the path launched from `ra`. Hold follows setup.
    #[test]
    fn timing_exceptions_drop_paths_from_or_into_a_register() {
        use skalp_lir::gate_netlist::TimingException;
        let (placement, routing, tied) = (
            PlacementResult::default(),
            RoutingResult::default(),
            TiedInputs::default(),
        );
        let device = Ice40Device::new(Ice40Variant::Hx1k);
        let targets = ClockTargets::uniform(100.0);
        for (exception, source) in [
            (TimingException::UntimedFrom, "qb"),
            (TimingException::UntimedTo, "qa"),
        ] {
            let netlist = register_pair(exception);
            let design = PlacedDesign {
                netlist: &netlist,
                placement: &placement,
                routing: &routing,
                tied: &tied,
            };
            let report = analyze(&device, &Stub, &design, &targets);
            assert_eq!(
                report.critical_paths.len(),
                1,
                "{exception:?}: {:#?}",
                report.critical_paths
            );
            assert_eq!(report.critical_paths[0].source, source, "{exception:?}");
            let hold = analyze_hold(&device, &Stub, &design, &targets);
            assert!(
                (hold.worst_slack - (9.1 - targets.hold_margin_ns)).abs() < 1e-9,
                "{exception:?}: {hold:?}"
            );
        }
    }

    /// The paths into a `#[multicycle(2)]` register have two periods, and
    /// those into a `#[max_delay]` register its own time; the other
    /// register's paths keep one period. Each path here takes 9.1 ns. Hold
    /// is checked at the launching edge either way.
    #[test]
    fn a_registers_exception_sets_the_time_its_paths_have() {
        use skalp_lir::gate_netlist::TimingException;
        let (placement, routing, tied) = (
            PlacementResult::default(),
            RoutingResult::default(),
            TiedInputs::default(),
        );
        let device = Ice40Device::new(Ice40Variant::Hx1k);
        // (exception on `ra`, clock MHz, time the paths into `ra` have)
        let cases = [
            (TimingException::Multicycle(2), 100.0, 20.0),
            (TimingException::Multicycle(2), 200.0, 10.0),
            (TimingException::Multicycle(3), 200.0, 15.0),
            (TimingException::MaxDelay(12_500), 200.0, 12.5),
            (TimingException::MaxDelay(4_000), 100.0, 4.0),
        ];
        for (exception, mhz, budget) in cases {
            let netlist = register_pair(exception);
            let design = PlacedDesign {
                netlist: &netlist,
                placement: &placement,
                routing: &routing,
                tied: &tied,
            };
            let targets = ClockTargets::uniform(mhz);
            let report = analyze(&device, &Stub, &design, &targets);
            let into = |register: &str| {
                report
                    .critical_paths
                    .iter()
                    .find(|p| p.destination == register)
                    .unwrap_or_else(|| panic!("{exception:?}: a path into {register}"))
            };
            let period = 1000.0 / mhz;
            assert!((into("ra").required - budget).abs() < 1e-9, "{exception:?}");
            assert!(
                (into("ra").slack - (budget - 9.1)).abs() < 1e-9,
                "{exception:?}"
            );
            assert!((into("rb").required - period).abs() < 1e-9, "{exception:?}");
            let failing = [budget, period].iter().filter(|b| **b < 9.1).count();
            assert_eq!(report.failing_paths, failing, "{exception:?} at {mhz} MHz");

            // The clock's frequency is the one its slowest path allows:
            // 9.1 ns into `rb`; into `ra` an `N`th of it, or nothing for a
            // time that is not the clock's
            let summary = &report.clock_summaries[0];
            assert!(
                (summary.frequency - 1000.0 / 9.1).abs() < 1e-6,
                "{exception:?}: {summary:?}"
            );

            let hold = analyze_hold(&device, &Stub, &design, &targets);
            assert!(
                (hold.worst_slack - (9.1 - targets.hold_margin_ns)).abs() < 1e-9,
                "{exception:?}: {hold:?}"
            );
        }

        // With an uncertainty, `N` periods lose it once
        let netlist = register_pair(TimingException::Multicycle(2));
        let design = PlacedDesign {
            netlist: &netlist,
            placement: &placement,
            routing: &routing,
            tied: &tied,
        };
        let mut targets = ClockTargets::uniform(200.0);
        targets.uncertainty_ns = 0.3;
        let report = analyze(&device, &Stub, &design, &targets);
        let into_ra = report
            .critical_paths
            .iter()
            .find(|p| p.destination == "ra")
            .expect("a path into ra");
        assert!((into_ra.required - 9.7).abs() < 1e-9, "{into_ra:?}");
        assert_eq!(
            targets.period_allowed_ns(&netlist.cells[2], 9.1, false),
            Some(4.4)
        );
    }

    /// Times every switch but numbers 7 and 8, which it has no delay for
    struct PartlyTimed;

    impl TimingModel for PartlyTimed {
        fn interconnect_ps(&self, pip: PipId) -> i64 {
            if self.untimed_pip(pip).is_some() {
                0
            } else {
                100
            }
        }
        fn untimed_pip(&self, pip: PipId) -> Option<String> {
            match pip.0 {
                7 => Some("entry -> mid".into()),
                8 => Some("A -> B (no class)".into()),
                _ => None,
            }
        }
        fn launch_ps(&self, _cell: &Cell, _output: usize) -> Option<i64> {
            None
        }
        fn arc_ps(&self, _cell: &Cell, _input: usize, _output: usize) -> Option<i64> {
            None
        }
        fn endpoints(&self, _cell: &Cell) -> Vec<TimingEndpoint> {
            Vec::new()
        }
    }

    /// Routed switches the model can't time are reported by class, each
    /// switch once per net, with the nets that use them, most-used first;
    /// timed switches are not
    #[test]
    fn untimed_switches_are_reported_by_class() {
        let mut netlist = GateNetlist::new("top".into(), "test".into());
        let a = netlist.add_net(GateNet::new(GateNetId(0), "a".into()));
        let b = netlist.add_net(GateNet::new(GateNetId(0), "b".into()));
        let c = netlist.add_net(GateNet::new(GateNetId(0), "c".into()));
        let mut routing = RoutingResult::default();
        for (net, pips) in [(a, vec![7, 7, 3]), (b, vec![7, 8]), (c, vec![1, 2])] {
            let mut route = crate::router::Route::new(net);
            route.pips = pips.into_iter().map(PipId).collect();
            routing.routes.insert(net, route);
        }
        let untimed = untimed_switches(&PartlyTimed, &netlist, &routing);
        let got: Vec<(&str, usize, usize)> = untimed
            .iter()
            .map(|u| (u.class.as_str(), u.switches, u.nets))
            .collect();
        assert_eq!(
            got,
            vec![("entry -> mid", 2, 2), ("A -> B (no class)", 1, 1)]
        );
        assert_eq!(untimed[0].example_net, "a");
        assert_eq!(untimed[1].example_net, "b");
    }

    /// Times switch 7 by its class "entry -> mid" at 250 ps, others 100 ps
    /// with no class
    struct Classed;

    impl TimingModel for Classed {
        fn interconnect_ps(&self, pip: PipId) -> i64 {
            if pip.0 == 7 {
                250
            } else {
                100
            }
        }
        fn pip_class(&self, pip: PipId) -> Option<String> {
            (pip.0 == 7).then(|| "entry -> mid".into())
        }
        fn launch_ps(&self, _cell: &Cell, _output: usize) -> Option<i64> {
            None
        }
        fn arc_ps(&self, _cell: &Cell, _input: usize, _output: usize) -> Option<i64> {
            None
        }
        fn endpoints(&self, _cell: &Cell) -> Vec<TimingEndpoint> {
            Vec::new()
        }
    }

    /// The route dump names each switch's wires as the device does, keeps
    /// the route's switch order and gives each switch its class and delay;
    /// nets without switches are left out, cells carry their placement
    #[test]
    fn routed_switches_name_wires_classes_and_delays() {
        use crate::device::BelType;
        use crate::device::Device;
        use crate::placer::PlacementLoc;
        let device = Ice40Device::new(Ice40Variant::Hx1k);
        let mut netlist = GateNetlist::new("top".into(), "test".into());
        let a = netlist.add_net(GateNet::new(GateNetId(0), "a".into()));
        let b = netlist.add_net(GateNet::new(GateNetId(0), "b".into()));
        let cell = netlist.add_cell(Cell::new_comb(
            CellId(0),
            "LUT4".into(),
            "test".into(),
            0.0,
            "top.lut".into(),
            vec![b],
            vec![a],
        ));
        let mut placement = PlacementResult::default();
        placement
            .placements
            .insert(cell, PlacementLoc::new(3, 5, 2, BelType::Lut4));
        let mut routing = RoutingResult::default();
        for (net, pips) in [(a, vec![7, 3]), (b, vec![])] {
            let mut route = crate::router::Route::new(net);
            route.pips = pips.into_iter().map(PipId).collect();
            routing.routes.insert(net, route);
        }
        let (cells, nets) = routed_switches(&device, &Classed, &netlist, &placement, &routing);
        assert_eq!(cells.len(), 1);
        assert_eq!(
            (cells[0].cell.as_str(), cells[0].x, cells[0].y, cells[0].bel),
            ("top.lut", 3, 5, 2)
        );
        assert_eq!(nets.len(), 1, "net b has no switches");
        assert_eq!(nets[0].net, "a");
        let wire = |w| device.wire(w).expect("a device wire").name.clone();
        let got: Vec<_> = nets[0]
            .switches
            .iter()
            .map(|s| (s.from.clone(), s.to.clone(), s.class.clone(), s.ps))
            .collect();
        let want: Vec<_> = [(7, Some("entry -> mid".to_string()), 250), (3, None, 100)]
            .into_iter()
            .map(|(pip, class, ps)| {
                let info = device.pip(PipId(pip)).expect("a device pip");
                (wire(info.src_wire), wire(info.dst_wire), class, ps)
            })
            .collect();
        assert_eq!(got, want);
    }
}
