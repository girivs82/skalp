//! Timing of a placed netlist
//!
//! Once the cells have places, the delay of every path can be worked out
//! from what the PDK itself says, with nothing fitted:
//!
//! - a cell's delay and its output's transition time come from the
//!   library's tables, at the transition on its input and the load on its
//!   output;
//! - a net's load is the capacitance of the pins it reaches (the
//!   library's figure for a rising and for a falling net) and of its
//!   wire (see [`super::wires`]). The wire's resistance hides the far
//!   part of a net from a fast edge: with the net reduced to a capacitor
//!   at the driver and one behind a resistor, the driver's tables are
//!   read at the capacitance that takes the charge the net really takes
//!   in the stretch of the edge that decides the figure (up to the
//!   edge's middle for the delay, between the slew thresholds for the
//!   transition time). The transition is then reshaped: into that net
//!   the output starts fast and ends in a slow tail through the wire, so
//!   the cell, taken as the source its tables describe there (a
//!   current that falls off by a power of what is left of the swing:
//!   the power from how the delay grows with the load beside the
//!   transition), drives the reduced net and the edge is read at its
//!   pin ([`super::wires::Source`]);
//! - the wire to each pin is a wait and then one time constant, with
//!   the mean (its Elmore sum) and the spread of the wire's answer
//!   there ([`super::wires::Way`]), and the edge that goes through it
//!   is the driver's as it is at its pin: what comes out the far end,
//!   how much later and how much slower, is settled with the driver
//!   ([`super::wires::Transition::through`]). (Elmore's sum itself is
//!   only what a slow straight edge takes; a sharp one is through one
//!   time constant in 0.69 of it, and one that still bends at its
//!   middle, as a cell's does on a heavy net, takes longer.)
//!
//! Arrival times are followed from every clocked output and input port to
//! every flip-flop input and output port, the latest and the earliest of
//! rising and of falling edges apart, once for each clock edge that
//! launches data. At each end they are checked against the clock that
//! reads it: the latest arrival must leave the cell's setup time before
//! the next reading edge, the earliest must stay its hold time after the
//! edge that launched it. Which clocks there are, what the ports' delays
//! are outside the design and which paths are exempt is the
//! [`TimedDesign`] that the SDC file for other tools is written from, so
//! that Skalp and they check the same thing.
//!
//! Clocks are ideal until a clock tree is built: every flip-flop sees its
//! clock's edge at the same moment, sharp. That is what there is to say
//! of a placement, and what sign-off tools assume of one too. With the
//! clock trees in the netlist ([`super::clock_tree`]) the clocks are
//! followed like data ([`TimingOptions::propagated`]): each clock's edge
//! from its source through the tree's buffers and wires to every clock
//! pin, where it arrives late by the tree's delay and with the
//! transition time the tree gives it. Data is then launched that much
//! later, and checked against the reading edge where and when it
//! arrives: the latest data against the earliest the reading edge can
//! be for setup, the earliest data against the latest for hold. Ports
//! stay timed against their clock at its source.
//!
//! The latest and the earliest a clock's edge can be at a pin differ
//! where the library gives the pins on the tree a range of capacitance.
//! The edge that launches data and the edge that reads it come the same
//! way as far as the last pin of the tree above both flip-flops, and
//! whatever the capacitances there are, they are the same for both: a
//! check that sets the latest of one edge against the earliest of the
//! other counts a difference on that part which cannot be. It is taken
//! out of each check, as OpenSTA takes it out (clock reconvergence
//! pessimism, its `Crpr.cc`): at the last pin both edges pass, the
//! lesser of how far apart the latest and the earliest of the launching
//! edge and of the reading edge are there. What may be taken out
//! depends on where the launching flip-flop hangs on the tree, so the
//! data of each net of the tree with flip-flops on it is followed on
//! its own ([`Launch`]). A flip-flop that reads its own data shares
//! the clock's way with itself down to its own pin, more than with
//! another flip-flop on the same net, so beside each arrival the best
//! of another flip-flop's data is kept ([`RunnerUp`]) and an end is
//! checked against both, each with what it shares. With clocks that
//! are at each pin at one moment only, nothing of this is done.
//!
//! Once the nets are routed ([`super::route`]) their wires are no longer
//! guessed from the pins ([`analyze_routed`]): each net's wire is the
//! tree its route makes of it, on the layers the route takes, through
//! its vias, beside the wires that the other routes put there. Once
//! the wires are drawn ([`super::wiring`]) they are taken as drawn
//! ([`analyze_wired`]): every piece on its own track, every via, the
//! vias' pads.
//!
//! Not looked at: the pulse a clock must have, clocks gated by logic that
//! data reaches, and paths that start at a clock used as data.

use super::design::{Design, NetPin, Terminals};
use super::route::Routed;
use super::wires::{
    net_wires, pi_load, ways, ExtractionRules, NetWire, PiLoad, Source, Swing, Transition, Way,
    WireModel,
};
use super::wiring::{laid_wires, Wired};
use super::{AsicError, Lef, Result};
use crate::collections::HashMap;
use skalp_lir::gate_netlist::{ff_timing_exception, GateNetlist, TimingException};
use skalp_lir::pdk_netlist::{driving_pins, instance_name, ClockSource, PortDrive, TimedDesign};
use skalp_lir::tech_library::{ArcSense, CheckArc, DelayArc, LookupTable, TechLibrary};
use std::fmt::Write as _;

const RISE: usize = 0;
const FALL: usize = 1;
/// The latest arrivals (checked for setup), and the earliest (for hold)
const LATE: usize = 0;
const EARLY: usize = 1;

/// No pin before this one on a path
const START: u32 = u32::MAX;

/// What to analyse with
#[derive(Debug, Clone, Copy, Default)]
pub struct TimingOptions<'a> {
    /// The PDK's extraction rules, for the capacitance of wires among
    /// their neighbours (from the LEF alone without them)
    pub rules: Option<&'a ExtractionRules>,
    /// How many of the worst ends of each kind to trace the path of
    pub paths: usize,
    /// Follow each clock through the netlist to the pins it clocks (its
    /// tree's delay and transition times), not ideal clocks: for a netlist
    /// with its clock trees built
    pub propagated: bool,
    /// For hold repair: list every end whose hold slack is under this
    /// many picoseconds, with the places on its earliest path where delay
    /// could be added ([`TimingReport::hold_short`])
    pub hold_short_of_ps: Option<f64>,
    /// The library the latest arrivals (the setup checks, the nets'
    /// slack and transitions) are timed with, where it is not the one
    /// the design is built with: the cells at a slow corner
    pub setup_library: Option<&'a TechLibrary>,
    /// The libraries the earliest arrivals (the hold checks) are timed
    /// with, where not the one the design is built with: the cells at
    /// a fast corner, and at any other where data can be too early (a
    /// slow one makes clock trees slower, and an input that comes at
    /// its stated time early against them). With several, each end's
    /// hold check is the worst of them. Empty for the design's own.
    pub hold_libraries: &'a [&'a TechLibrary],
    /// The pads' own timing, for a design in a pad ring: with it paths
    /// begin and end at the bond pads, not at the pads' core pins
    pub pads: Option<&'a PadTiming<'a>>,
}

/// What times the pads of a design in a pad ring
#[derive(Debug, Clone, Copy)]
pub struct PadTiming<'a> {
    /// The pad cells' libraries: each with the cells' library of the
    /// same corner (the one the design is built with, and every one of
    /// [`TimingOptions::setup_library`] and
    /// [`TimingOptions::hold_libraries`])
    pub libraries: &'a [(&'a TechLibrary, &'a TechLibrary)],
    /// What an output's bond pad drives outside the chip, in
    /// femtofarads
    pub load_ff: f64,
}

/// A pad between a port and its bond pad: its arc between the two, and
/// for an output the load of the pad's pin on the port's net (latest and
/// earliest, rising and falling)
#[derive(Debug, Clone)]
struct PadArc {
    /// The pad's cell
    cell: String,
    /// The most the pad's output may drive, in femtofarads
    max_ff: Option<f64>,
    /// The pad's arc with its transition times as the cells' library
    /// measures them
    arc: DelayArc,
    pin_ff: [[f64; 2]; 2],
    /// What a transition time of the pads' library is in the cells'
    /// library's measure, as a share of it (0.75 where the pads state
    /// 10% to 90% of the swing and the cells 20% to 80%)
    to_cells: f64,
    /// The slowest edge the pads' library allows at the pad's input
    /// pin and at its output, in its own measure
    max_in_ps: Option<f64>,
    max_out_ps: Option<f64>,
}

/// A pad's arc with every transition time (the tables' first axis, the
/// transition tables' values) in the cells' library's measure
fn in_the_cells_measure(arc: &DelayArc, to_cells: f64) -> DelayArc {
    let mut arc = arc.clone();
    for table in [&mut arc.cell_rise, &mut arc.cell_fall]
        .into_iter()
        .flatten()
    {
        table.slew_ps.iter_mut().for_each(|at| *at *= to_cells);
    }
    for table in [&mut arc.rise_transition, &mut arc.fall_transition]
        .into_iter()
        .flatten()
    {
        table.slew_ps.iter_mut().for_each(|at| *at *= to_cells);
        for row in &mut table.values_ps {
            row.iter_mut().for_each(|value| *value *= to_cells);
        }
    }
    arc
}

/// The pads of a design whose paths begin and end at its bond pads
#[derive(Debug, Clone, PartialEq, Default)]
pub struct PadsReport {
    /// Ports timed through an input pad, and through an output pad
    pub inputs: usize,
    pub outputs: usize,
    /// What each output's bond pad drives outside, in femtofarads
    pub load_ff: f64,
    /// Pads with more to drive than their library allows: the pin that
    /// drives (`a` for an input's net inside, `q_PAD` for an output's
    /// bond pad), its load and the most allowed, in femtofarads
    pub overloaded: Vec<(String, f64, f64)>,
    /// Pad pins with a slower edge than the pads' library allows: the
    /// pin (`q` for the core's net at an output's pad, `q_PAD` for a
    /// bond pad), its transition time and the slowest allowed, in
    /// picoseconds as the pads' library measures them
    pub slow: Vec<(String, f64, f64)>,
}

/// One pin along a path
#[derive(Debug, Clone, PartialEq)]
pub struct PathStep {
    /// `U12/A`, or a port's name
    pub pin: String,
    /// The cell the pin is on (empty for a port)
    pub cell: String,
    pub rising: bool,
    /// When the edge gets here, in picoseconds after the launching clock
    /// edge
    pub arrival_ps: f64,
}

/// A path's end and how it does against its check
#[derive(Debug, Clone, PartialEq)]
pub struct Endpoint {
    /// `U12/D`, or an output port's name
    pub pin: String,
    /// The edge of the data that is the worst
    pub rising: bool,
    /// The clock that launches the data and the one that reads it
    pub launch: String,
    pub capture: String,
    /// In picoseconds after the launching clock edge
    pub arrival_ps: f64,
    pub required_ps: f64,
    /// Positive when met
    pub slack_ps: f64,
    /// How much of the difference between the latest and the earliest
    /// the two clock edges can be there was taken out of the check, in
    /// picoseconds: that of the part of the clock's way that the edge
    /// which launches the data and the edge which reads it both take
    pub shared_clock_ps: f64,
    /// The path, for the worst ends ([`TimingOptions::paths`])
    pub path: Vec<PathStep>,
}

/// A cell's input on the earliest path to an end that is short of its
/// hold check: a place where delay could be added
#[derive(Debug, Clone, PartialEq)]
pub struct HoldPin {
    /// The cell, as the design's component (and the netlist's cell) of
    /// this index, and its pin
    pub component: usize,
    pub pin: String,
    /// The design's net the pin is on
    pub net: usize,
    /// How much later the latest data could come to this pin with every
    /// setup check beyond it still met, in picoseconds (infinite when
    /// none is beyond)
    pub setup_slack_ps: f64,
    /// The transition time of the earliest edge here, in picoseconds
    pub slew_ps: f64,
    /// How much later the end's earliest data can be made by delay here,
    /// in picoseconds: with more, what comes through another input of a
    /// cell further on is the earliest (infinite where there is none, as
    /// at the end itself)
    pub gain_ps: f64,
}

/// An end whose earliest data comes too soon
#[derive(Debug, Clone, PartialEq)]
pub struct HoldShort {
    /// `U12/D`, or an output port's name
    pub end: String,
    /// How much later the earliest data must come, in picoseconds
    pub short_ps: f64,
    /// The cell inputs on the earliest path, from its start to the end
    pub pins: Vec<HoldPin>,
}

/// The checks of one kind over the design
#[derive(Debug, Clone, Default, PartialEq)]
pub struct Slacks {
    /// The worst slack, when anything is checked
    pub worst_ps: Option<f64>,
    /// The sum of the negative slacks
    pub total_negative_ps: f64,
    /// Ends with negative slack
    pub violations: usize,
    /// Every end checked, the worst first
    pub ends: Vec<Endpoint>,
}

/// A clock as analysed
#[derive(Debug, Clone, PartialEq)]
pub struct ClockReport {
    pub name: String,
    pub period_ps: f64,
    /// Flip-flops it clocks
    pub registers: usize,
    /// With propagated clocks: the earliest and the latest its edge
    /// reaches a flip-flop after leaving its source, in picoseconds. The
    /// difference is the clock's skew.
    pub latency_ps: Option<(f64, f64)>,
    /// With propagated clocks: the slowest transition its edge has at a
    /// flip-flop's clock pin, in picoseconds
    pub slew_ps: Option<f64>,
}

/// What timing analysis found
#[derive(Debug, Clone, Default, PartialEq)]
pub struct TimingReport {
    pub clocks: Vec<ClockReport>,
    /// The pads the paths run through, where the pads are timed
    /// ([`TimingOptions::pads`])
    pub pads: Option<PadsReport>,
    /// Latest arrivals against setup (and recovery) times
    pub setup: Slacks,
    /// Earliest arrivals against hold (and removal) times
    pub hold: Slacks,
    /// Flip-flop inputs and output ports that no timed path reaches
    pub unreached: usize,
    /// Pins on loops of gates, which are not timed
    pub looped: usize,
    /// Whether wires were weighed with extraction rules
    pub with_rules: bool,
    /// The wires are as the nets' routes lay them, not trees over pins
    pub routed: bool,
    /// The wires are as detailed routing drew them
    pub drawn: bool,
    /// Whether clocks were followed through the netlist
    /// ([`TimingOptions::propagated`])
    pub propagated: bool,
    /// Per net of the design: its setup slack in picoseconds (how much
    /// later its driver could switch with every check still met), or
    /// `None` on no checked path
    pub net_slack_ps: Vec<Option<f64>>,
    /// Per net of the design, per pin of the net in its order: the
    /// setup slack at the pin in picoseconds (how much later the edge
    /// could be there with every check beyond the pin still met), or
    /// `None` on no checked path. At a net's driver it is the net's
    /// slack; a reader with more than that is on no path as late as the
    /// net's latest.
    pub pin_slack_ps: Vec<Vec<Option<f64>>>,
    /// Per net of the design: the slowest transition its edges have.
    /// `None` for a net nothing drives or no edge reaches.
    pub net_slew_ps: Vec<Option<NetSlew>>,
    /// The longest any checked path takes, in picoseconds
    pub longest_path_ps: f64,
    /// With [`TimingOptions::hold_short_of_ps`]: the ends short of their
    /// hold check by that measure, the worst first. Timed with several
    /// libraries for hold ([`TimingOptions::hold_libraries`]), an end is
    /// listed once for each it is short with, each with its own way to
    /// it
    pub hold_short: Vec<HoldShort>,
    /// What the timed input ports are driven by
    pub inputs: Inputs,
    /// Where the two kinds of check were timed with libraries of their
    /// own ([`TimingOptions::setup_library`],
    /// [`TimingOptions::hold_libraries`]): the name of the one the setup
    /// checks were timed with, and of the one the hold checks were
    /// (of each, with `, ` between, where they were several)
    pub corners: Option<(String, String)>,
}

/// The slowest transition the edges on a net have, in picoseconds
#[derive(Debug, Clone, Copy, PartialEq)]
pub struct NetSlew {
    /// At the net's driver
    pub driver_ps: f64,
    /// At the slowest of all its pins: a wire's resistance makes an edge
    /// slower on its way
    pub slowest_ps: f64,
    /// The driver is an input port that declares how long its edge
    /// takes: nothing the port drives makes that edge faster or slower
    pub stated: bool,
    /// What the net's driver has to drive, as the analysis weighs the
    /// net's wire and pins, in femtofarads
    pub load_ff: f64,
    /// For the net of an input port on a pad the pads' library times:
    /// the most that library lets the pad drive, in femtofarads
    pub pad_most_ff: Option<f64>,
}

impl NetSlew {
    /// Whether the net is its input pad's, and more than the pads'
    /// library lets the pad drive
    pub fn heavy(&self) -> bool {
        self.pad_most_ff.is_some_and(|most| self.load_ff > most)
    }

    /// Whether the net is slower than `limit_ps` by anything that what
    /// it drives could change. A declared edge is slow by declaration:
    /// the net of a port with one is over the limit only where its wire
    /// makes the edge slower than both.
    pub fn over(&self, limit_ps: f64) -> bool {
        let limit = if self.stated {
            limit_ps.max(self.driver_ps)
        } else {
            limit_ps
        };
        self.slowest_ps > limit
    }
}

/// How many of a design's timed input ports are driven by what
#[derive(Debug, Clone, Default, PartialEq)]
pub struct Inputs {
    /// By a cell of the library outside the design: its name
    pub cell: Option<String>,
    /// How many that cell drives
    pub driven: usize,
    /// How many say how long their own edge takes
    pub stated: usize,
    /// How many are perfect sources: a clean step, whatever they drive
    pub ideal: usize,
}

/// What a pin is on
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum On {
    Port(usize),
    Cell(usize),
}

struct PinNode<'a> {
    net: usize,
    on: On,
    /// The pin's name on its cell (the port's name for a port)
    name: &'a str,
}

/// One clock edge that launches data
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
struct Tag {
    clock: usize,
    rising: bool,
}

/// Where the data of a pass is launched from. Without a clock that can
/// be at a pin earlier or later, everything a clock edge launches is one
/// pass. With one, what a check may take out for the clock's way that
/// launch and reading share depends on where the launching flip-flop
/// hangs on the tree, so the flip-flops on each net of the tree are a
/// pass of their own, and the input ports another.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
enum Launch {
    All,
    Ports,
    /// The flip-flops whose clock pins are on this net, clocked by this
    /// edge of it
    Tree(usize, usize),
}

/// A time per late/early, per pin, per rise/fall
type Times = [Vec<[f64; 2]>; 2];

/// Per late/early, per pin, per rise/fall: the pin and edge an arrival
/// comes from
type Before = [Vec<[(u32, u8); 2]>; 2];

/// No flip-flop
const NOBODY: u32 = u32::MAX;
/// In a [`Before`]'s second figure beside the edge: the arrival before
/// is the runner-up's ([`RunnerUp`])
const RUNNER_UP: u8 = 2;

/// With the flip-flops on one net of a tree ([`Launch::Tree`]): whose
/// data each arrival is, and the best arrival of anyone else's data. A
/// flip-flop that reads its own data shares its clock's whole way with
/// itself, down to its own pin; data of another on the same net only
/// as far as the net's driver. So at an end the latest (or earliest)
/// arrival is not enough: where it is the end's own flip-flop's, the
/// best of another's is checked as well, with less taken out.
struct RunnerUp {
    /// The net of the tree and the edge that clocks its flip-flops
    net: usize,
    edge: usize,
    /// Per late/early, per pin, per rise/fall: the clock pin of the
    /// flip-flop whose data the pass's arrival is
    whose: [Vec<[u32; 2]>; 2],
    /// The best arrival of another flip-flop's data, and whose
    arrival: Times,
    other: [Vec<[u32; 2]>; 2],
    before: Before,
}

/// Arrivals of the data one clock edge launches
struct Pass {
    tag: Tag,
    /// The pins the launching clock edge passes on its way to the net
    /// its flip-flops are on, from that net's driver back to the clock's
    /// source, each with how much later than the earliest the latest
    /// edge can be there
    shared: Vec<(usize, f64)>,
    runner_up: Option<RunnerUp>,
    /// Per late/early, per pin, per rise/fall: picoseconds after the edge
    arrival: Times,
    /// The pin and edge before, on the path that decides the arrival
    before: Before,
    /// Per pin, per rise/fall: when the latest arrival must be there for
    /// every check beyond the pin to be met
    required: Vec<[f64; 2]>,
}

impl Pass {
    /// An arrival at a pin, the pass's or its runner-up, and where it
    /// comes from
    fn at(&self, which: usize, pin: usize, edge: usize, runner_up: bool) -> (f64, (u32, u8)) {
        match (&self.runner_up, runner_up) {
            (Some(runner), true) => (
                runner.arrival[which][pin][edge],
                runner.before[which][pin][edge],
            ),
            _ => (
                self.arrival[which][pin][edge],
                self.before[which][pin][edge],
            ),
        }
    }

    /// The pin, the edge and which of the two arrivals a [`Before`] names
    fn step((pin, edge): (u32, u8)) -> (usize, usize, bool) {
        (
            pin as usize,
            (edge & !RUNNER_UP) as usize,
            edge & RUNNER_UP != 0,
        )
    }
}

/// An end's worst check so far
#[derive(Clone, Copy)]
struct Worst {
    pass: usize,
    edge: usize,
    capture: usize,
    arrival: f64,
    required: f64,
    slack: f64,
    /// What was taken out for the clock's way both edges share
    shared: f64,
    /// The arrival is the pass's runner-up at the end ([`RunnerUp`])
    runner_up: bool,
}

struct Analysis<'a> {
    design: &'a Design,
    netlist: &'a GateNetlist,
    timed: &'a TimedDesign,
    pins: Vec<PinNode<'a>>,
    /// Per net: its driving pin
    driver: Vec<Option<usize>>,
    /// Per pin: the delays into it through its cell (from pin, arc)
    arcs_into: Vec<Vec<(usize, &'a DelayArc)>>,
    /// Per pin: the delays into it from its cell's clock pin
    launches: Vec<Vec<(usize, &'a DelayArc)>>,
    /// Per pin: the checks on it (clock pin, check)
    checks: Vec<Vec<(usize, &'a CheckArc)>>,
    /// Per pin: the clocks that reach it as a clock pin, and whether
    /// turned upside down on the way
    clocks_at: HashMap<usize, Vec<(usize, bool)>>,
    /// Pins in an order that has every pin after those it depends on
    order: Vec<usize>,
    /// Per late/early, per net: what a rising and a falling driver sees
    /// of it. The two differ where the library gives the pins on the
    /// net a range of capacitance: the latest arrivals are timed with
    /// the most, the earliest with the least
    load: [Vec<[PiLoad; 2]>; 2],
    /// Per late/early, per pin: what the wire is from the net's driver
    /// to it
    way: [Vec<[Way; 2]>; 2],
    /// Per late/early, per pin, per rise/fall: transition time
    slew: Times,
    /// Per net: the pins at the far ends of its wire
    readers: Vec<Vec<usize>>,
    /// Per late/early, per pin at the far end of a wire, per rise/fall:
    /// the delay the wire adds to the driver's edge, picoseconds
    wire_ps: Times,
    /// How the library states a transition time
    swing: Swing,
    /// How a cell's output moves on a wire with resistance
    source: Source,
    /// Per design port: its entry in the constraints' ports, unless it
    /// never changes
    port_timing: HashMap<usize, usize>,
    /// Per design port that something real drives from outside: what
    port_drive: HashMap<usize, Drive<'a>>,
    /// Per design port on a pad whose library is known: the pad
    port_pad: HashMap<usize, PadArc>,
    /// What an output's bond pad drives outside, in femtofarads
    pad_load_ff: f64,
    /// Per pin: the exception of the register whose data pin it is
    excepted: Vec<Option<TimingException>>,
    /// Per clock: the net it starts on
    clock_start: Vec<Option<usize>>,
    /// Whether clocks are followed through the netlist
    propagated: bool,
    /// Then, per clock, per late/early, per pin, per rise/fall: how long
    /// after leaving the clock's source the edge that makes the pin rise
    /// or fall is there
    clock_time: Vec<Times>,
    /// Per pin on a clock's way: the one pin its edge comes from, and
    /// whether the same way up, upside down, or either by what the
    /// library says of the cell between. None at a clock's source, and
    /// where an edge may come from more than one pin.
    clock_from: Vec<Option<(usize, ArcSense)>>,
    /// Whether any clock's edge can be at a pin later than its earliest
    shares: bool,
}

/// The edge of its clock pin a clocked arc or a check goes by
fn active(clock_rising: bool) -> usize {
    if clock_rising {
        RISE
    } else {
        FALL
    }
}

/// The output edges an input edge makes through an arc
fn out_edges(sense: ArcSense, edge: usize) -> &'static [usize] {
    match (sense, edge) {
        (ArcSense::Same, RISE) | (ArcSense::Inverted, FALL) => &[RISE],
        (ArcSense::Same, _) | (ArcSense::Inverted, _) => &[FALL],
        (ArcSense::Either, _) => &[RISE, FALL],
    }
}

/// What drives an input port from outside the design
#[derive(Clone, Copy)]
enum Drive<'a> {
    /// An edge that takes this long at the port, whatever it drives
    Transition(f64),
    /// A library cell with the port's net for its load: its arc from
    /// its input to its output
    Cell(&'a DelayArc),
}

fn delay_table(arc: &DelayArc, edge: usize) -> Option<&LookupTable> {
    if edge == RISE {
        arc.cell_rise.as_ref()
    } else {
        arc.cell_fall.as_ref()
    }
}

/// How a cell's tables grow where its output alone sets the pace
/// ([`Source::alone`]): at the heaviest load they are given for, for the
/// sharpest edge at the input
pub(super) fn alone(slew: &LookupTable, delay: &LookupTable) -> Option<(f64, f64)> {
    let sharpest = *slew.slew_ps.first()?;
    let top_ff = slew.other.last()?.min(*delay.other.last()?);
    Source::alone(
        top_ff,
        |load_ff| slew.at(sharpest, load_ff),
        |load_ff| delay.at(sharpest, load_ff),
    )
}

fn slew_table(arc: &DelayArc, edge: usize) -> Option<&LookupTable> {
    if edge == RISE {
        arc.rise_transition.as_ref()
    } else {
        arc.fall_transition.as_ref()
    }
}

/// Whether `new` replaces `old` as the latest (or the earliest)
fn takes(which: usize, new: f64, old: f64) -> bool {
    if which == LATE {
        new > old
    } else {
        new < old
    }
}

fn unset(which: usize) -> f64 {
    if which == LATE {
        f64::NEG_INFINITY
    } else {
        f64::INFINITY
    }
}

/// From a clock edge that launches data to the edge that reads it: the
/// shortest time from any launching edge to the reading edge next after
/// it, and the time to the reading edge the same data must not reach (the
/// one a period before, or the same one against the next launch,
/// whichever is later). Edges come every period from their offset.
fn relation(launch: (f64, f64), capture: (f64, f64)) -> (f64, f64) {
    let whole = |ps: f64| (ps.round() as i64).max(1);
    let (launch_period, capture_period) = (whole(launch.0), whole(capture.0));
    let (launch_at, capture_at) = (launch.1.round() as i64, capture.1.round() as i64);
    let gcd = {
        let (mut a, mut b) = (launch_period, capture_period);
        while b != 0 {
            (a, b) = (b, a % b);
        }
        a
    };
    // The pattern of edges repeats after the two periods' common multiple
    let edges = (capture_period / gcd).min(100_000);
    let setup = (0..edges)
        .map(|k| {
            let launched = launch_at + k * launch_period;
            let next = (launched - capture_at).div_euclid(capture_period) + 1;
            capture_at + next * capture_period - launched
        })
        .min()
        .unwrap_or(capture_period);
    (
        setup as f64,
        (setup - launch_period.min(capture_period)) as f64,
    )
}

impl<'a> Analysis<'a> {
    /// The pads of the design's ports, from the pads' library that goes
    /// with `library`. None where the design has no ring or no pad
    /// timing was asked for.
    fn pads_of(
        library: &TechLibrary,
        design: &Design,
        options: &TimingOptions,
    ) -> Result<HashMap<usize, PadArc>> {
        let mut pads = HashMap::default();
        let (Some(ring), Some(timing)) = (&design.ring, options.pads) else {
            return Ok(pads);
        };
        let of_pads = timing
            .libraries
            .iter()
            .find(|(cells, _)| std::ptr::eq(*cells, library))
            .map(|(_, pads)| *pads)
            .ok_or_else(|| {
                AsicError::Design(format!(
                    "the pads are timed, but no pad library goes with the cells' library `{}`: \
                     every corner the design is timed at needs its pads' library",
                    library.name
                ))
            })?;
        // The two libraries may measure a transition time between
        // other points of the swing
        let to_cells = Swing::of(of_pads).ramp(1.0) / Swing::of(library).ramp(1.0);
        for seat in &ring.ports {
            let cell = &ring.cells[seat.cell].cell;
            let port = &design.pins[seat.port];
            let (from, to) = if port.is_input {
                (&seat.bond_pin, &seat.core_pin)
            } else {
                (&seat.core_pin, &seat.bond_pin)
            };
            let max_ff = of_pads
                .get_cell(cell)
                .and_then(|entry| entry.drive.as_ref())
                .and_then(|drive| drive.max_capacitance_ff);
            let tables = of_pads
                .get_cell(cell)
                .and_then(|entry| entry.tables.as_ref())
                .ok_or_else(|| {
                    AsicError::Design(format!(
                        "the pad library `{}` has no timing for `{cell}`, the pad of port `{}`",
                        of_pads.name, port.name
                    ))
                })?;
            let arc = tables
                .delays
                .iter()
                .find(|arc| arc.from == *from && arc.to == *to && arc.clock_rising.is_none())
                .ok_or_else(|| {
                    AsicError::Design(format!(
                        "the pad library `{}` gives `{cell}` no delay from {from} to {to}, \
                         the way of port `{}` through it",
                        of_pads.name, port.name
                    ))
                })?;
            let pin_ff = if port.is_input {
                [[0.0; 2]; 2]
            } else if let Some(&[rise, fall]) = tables.pin_capacitance_range_ff.get(from) {
                [[rise.1, fall.1], [rise.0, fall.0]]
            } else {
                let (rise, fall) = tables
                    .pin_capacitance_ff
                    .get(from)
                    .copied()
                    .unwrap_or((0.0, 0.0));
                [[rise, fall]; 2]
            };
            pads.insert(
                seat.port,
                PadArc {
                    cell: cell.clone(),
                    max_ff,
                    arc: in_the_cells_measure(arc, to_cells),
                    pin_ff,
                    to_cells,
                    max_in_ps: tables
                        .pin_max_transition_ps
                        .get(from)
                        .copied()
                        .or(of_pads.max_transition_ps),
                    max_out_ps: of_pads.max_transition_ps,
                },
            );
        }
        Ok(pads)
    }

    /// The pads the design is timed through
    fn pads(&self) -> Option<PadsReport> {
        if self.port_pad.is_empty() {
            return None;
        }
        let mut report = PadsReport {
            load_ff: self.pad_load_ff,
            ..Default::default()
        };
        let mut ports: Vec<&usize> = self.port_pad.keys().collect();
        ports.sort();
        for &port in ports {
            let (pad, pin) = (&self.port_pad[&port], &self.design.pins[port]);
            let at = self
                .pins
                .iter()
                .position(|node| matches!(node.on, On::Port(on) if on == port));
            let bond = super::pads::bond_name(&pin.name);
            // The edges at the pad's two pins, in its library's measure
            let (edge_in, edge_out) = if pin.is_input {
                let stated = match self.port_drive.get(&port) {
                    Some(Drive::Transition(picoseconds)) => *picoseconds,
                    _ => 0.0,
                };
                let inside = at.map_or(0.0, |node| {
                    self.slew[LATE][node][RISE].max(self.slew[LATE][node][FALL])
                });
                ((&bond, stated), (&pin.name, inside / pad.to_cells))
            } else {
                let (mut inside, mut outside) = (0.0_f64, 0.0_f64);
                for edge in [RISE, FALL] {
                    let slew = at.map_or(0.0, |node| self.slew[LATE][node][edge]);
                    let out = if pad.arc.sense == ArcSense::Inverted {
                        1 - edge
                    } else {
                        edge
                    };
                    inside = inside.max(slew);
                    if let Some(table) = slew_table(&pad.arc, out) {
                        outside = outside.max(table.at(slew, self.pad_load_ff));
                    }
                }
                (
                    (&pin.name, inside / pad.to_cells),
                    (&bond, outside / pad.to_cells),
                )
            };
            for ((name, slew), limit) in [(edge_in, pad.max_in_ps), (edge_out, pad.max_out_ps)] {
                if let Some(limit) = limit.filter(|limit| slew > *limit) {
                    report.slow.push((name.clone(), slew, limit));
                }
            }
            let load_ff = if pin.is_input {
                report.inputs += 1;
                // The whole of the port's net
                at.map_or(0.0, |node| {
                    let net = self.pins[node].net;
                    self.load[LATE][net][RISE]
                        .total_ff
                        .max(self.load[LATE][net][FALL].total_ff)
                })
            } else {
                report.outputs += 1;
                self.pad_load_ff
            };
            if let Some(max_ff) = pad.max_ff.filter(|max_ff| load_ff > *max_ff) {
                let name = if pin.is_input {
                    pin.name.clone()
                } else {
                    bond.clone()
                };
                report.overloaded.push((name, load_ff, max_ff));
            }
        }
        Some(report)
    }

    /// What an input's pad takes from its bond pad to the port's pin,
    /// with the port's net for its load: 0 for a port on no pad. The
    /// edge at the bond pad is the one the port is said to have.
    fn pad_into(&self, port: usize, which: usize, net: usize, edge: usize) -> f64 {
        let Some(pad) = self.port_pad.get(&port) else {
            return 0.0;
        };
        // Said as the pads' library measures an edge at a bond pad
        let stated = match self.port_drive.get(&port) {
            Some(Drive::Transition(picoseconds)) => *picoseconds * pad.to_cells,
            _ => 0.0,
        };
        delay_table(&pad.arc, edge).map_or(0.0, |table| {
            table.at(stated, self.seen(which, net, &pad.arc, edge, stated).0)
        })
    }

    /// What an output's pad adds between the port's pin and the bond
    /// pad, for the edge that leaves the port: 0 for a port on no pad
    fn through_pad(&self, port: usize, which: usize, pin: usize, edge: usize) -> f64 {
        let Some(pad) = self.port_pad.get(&port) else {
            return 0.0;
        };
        // A pad between a port and its bond pad does not turn the edge
        let out = if pad.arc.sense == ArcSense::Inverted {
            1 - edge
        } else {
            edge
        };
        delay_table(&pad.arc, out).map_or(0.0, |table| {
            table.at(self.slew[which][pin][edge], self.pad_load_ff)
        })
    }

    /// What the timed input ports are driven by, counted
    fn inputs(&self) -> Inputs {
        let mut inputs = Inputs::default();
        for (port, &index) in &self.port_timing {
            let timing = &self.timed.ports[index];
            if !timing.is_input {
                continue;
            }
            match (&timing.drive, self.port_drive.get(port)) {
                (PortDrive::Cell(name), Some(_)) => {
                    inputs.cell = Some(name.clone());
                    inputs.driven += 1;
                }
                (_, Some(_)) => inputs.stated += 1,
                (_, None) => inputs.ideal += 1,
            }
        }
        inputs
    }

    fn pin_name(&self, pin: usize) -> String {
        let node = &self.pins[pin];
        match node.on {
            On::Port(_) => node.name.to_string(),
            On::Cell(component) => {
                format!("{}/{}", self.design.components[component].name, node.name)
            }
        }
    }

    fn cell_name(&self, pin: usize) -> String {
        match self.pins[pin].on {
            On::Port(_) => String::new(),
            On::Cell(component) => self.design.components[component].cell.clone(),
        }
    }

    /// The load a cell's output works against on a net, in femtofarads:
    /// for its delay, and for its transition time. The wire's resistance
    /// hides the far part of the net from a fast edge, so each is the
    /// capacitance that takes the charge the net really takes in the
    /// stretch of the edge that decides it: up to its middle for the
    /// delay, between the slew thresholds for the transition time (which
    /// is itself read from the arc's table at that load).
    fn seen(
        &self,
        which: usize,
        net: usize,
        arc: &DelayArc,
        edge: usize,
        input_slew: f64,
    ) -> (f64, f64) {
        let load = &self.load[which][net][edge];
        let Some(table) = slew_table(arc, edge) else {
            return (load.total_ff, load.total_ff);
        };
        if load.far_ff <= 0.0 || load.ohm <= 0.0 {
            return (load.total_ff, load.total_ff);
        }
        let (lower, upper) = (self.swing.lower, self.swing.upper);
        let ramp = |for_slew: f64| self.swing.ramp(table.at(input_slew, for_slew));
        let mut for_slew = load.total_ff;
        for _ in 0..32 {
            let next = load.charged_ff(ramp(for_slew), lower, upper);
            let settled = (next - for_slew).abs() <= 1e-6 * load.total_ff;
            for_slew = next;
            if settled {
                break;
            }
        }
        (load.charged_ff(ramp(for_slew), 0.0, 0.5), for_slew)
    }

    /// The edge of a cell's output on its net, for an edge that comes in
    /// with `input_slew`: its transition time the table's, read where
    /// the net loads the cell, and reshaped by the wire's resistance
    /// (see [`Source`])
    fn leaves(
        &self,
        which: usize,
        net: usize,
        arc: &DelayArc,
        edge: usize,
        input_slew: f64,
        table: &LookupTable,
    ) -> Transition {
        let load = &self.load[which][net][edge];
        let at_ff = self.seen(which, net, arc, edge, input_slew).1;
        let slew_at = |load_ff| table.at(input_slew, load_ff);
        match delay_table(arc, edge) {
            // At its latest an edge ends as the slower reading of its
            // cell's tables has it
            Some(delay) if which == LATE => self.source.latest_into(
                load,
                at_ff,
                slew_at,
                |load_ff| delay.at(input_slew, load_ff),
                alone(table, delay),
            ),
            delay => self.source.edge_into(
                load,
                at_ff,
                slew_at,
                delay.map(|delay| move |load_ff| delay.at(input_slew, load_ff)),
            ),
        }
    }

    /// Settle what an edge that leaves a net's driver as `shape` is at
    /// the far ends of the net's wire: the delay the wire adds, and the
    /// transition time there
    fn carry(&mut self, which: usize, net: usize, edge: usize, shape: &mut Transition) {
        for index in 0..self.readers[net].len() {
            let pin = self.readers[net][index];
            let (delay, slew) = shape.through(self.way[which][pin][edge], self.swing);
            self.wire_ps[which][pin][edge] = delay;
            self.slew[which][pin][edge] = slew;
        }
    }

    /// The delay a wire adds to its driver's edge on the way to a pin
    fn through_wire(&self, which: usize, pin: usize, edge: usize) -> f64 {
        self.wire_ps[which][pin][edge]
    }

    /// When a clock's edge comes, after its rising edge
    fn edge_at(&self, clock: usize, rising: bool) -> (f64, f64) {
        let period = self.timed.clocks[clock].period_ps;
        (period, if rising { 0.0 } else { period / 2.0 })
    }

    /// A clock's edge at one of its clock pins: how much later than at
    /// the clock's source, and its transition time. Ideal clocks are
    /// there at once, sharp.
    fn clock_edge(&self, clock: usize, which: usize, pin: usize, edge: usize) -> (f64, f64) {
        if !self.propagated {
            return (0.0, 0.0);
        }
        let finite = |value: f64| if value.is_finite() { value } else { 0.0 };
        (
            self.clock_time
                .get(clock)
                .map_or(0.0, |time| finite(time[which][pin][edge])),
            finite(self.slew[which][pin][edge]),
        )
    }

    /// The transition time of the clock edge at a clock pin, whatever
    /// clock it is
    fn clock_slew(&self, which: usize, pin: usize, edge: usize) -> f64 {
        let slew = self.slew[which][pin][edge];
        if self.propagated && slew.is_finite() {
            slew
        } else {
            0.0
        }
    }

    /// Carry arrivals to a pin at the far end of a wire from the net's
    /// driver. False when the pin is no such pin.
    fn along_wire(
        &self,
        pin: usize,
        arrival: &mut Times,
        mut before: Option<&mut Before>,
        mut runner_up: Option<&mut RunnerUp>,
    ) -> bool {
        let net = self.pins[pin].net;
        if self.driver[net] == Some(pin) {
            return false;
        }
        let Some(driver) = self.driver[net] else {
            return true;
        };
        for which in [LATE, EARLY] {
            for edge in [RISE, FALL] {
                let at_driver = arrival[which][driver][edge];
                let slew = self.slew[which][driver][edge];
                if at_driver.is_finite() && slew.is_finite() {
                    arrival[which][pin][edge] = at_driver + self.through_wire(which, pin, edge);
                    if let Some(before) = before.as_deref_mut() {
                        before[which][pin][edge] = (driver as u32, edge as u8);
                    }
                    if let Some(runner) = runner_up.as_deref_mut() {
                        runner.whose[which][pin][edge] = runner.whose[which][driver][edge];
                        let second = runner.arrival[which][driver][edge];
                        if second.is_finite() {
                            runner.arrival[which][pin][edge] =
                                second + self.through_wire(which, pin, edge);
                            runner.other[which][pin][edge] = runner.other[which][driver][edge];
                            runner.before[which][pin][edge] =
                                (driver as u32, edge as u8 | RUNNER_UP);
                        }
                    }
                }
            }
        }
        true
    }

    /// Offer an arrival of one flip-flop's data at a pin: it becomes the
    /// pass's arrival there, the runner-up, or neither
    #[allow(clippy::too_many_arguments)]
    fn offer(
        which: usize,
        pin: usize,
        edge: usize,
        (at, whose, from): (f64, u32, (u32, u8)),
        arrival: &mut Times,
        before: &mut Before,
        runner: &mut RunnerUp,
    ) {
        if !at.is_finite() {
            return;
        }
        let best = arrival[which][pin][edge];
        if whose == runner.whose[which][pin][edge] {
            if takes(which, at, best) {
                arrival[which][pin][edge] = at;
                before[which][pin][edge] = from;
            }
        } else if takes(which, at, best) {
            runner.arrival[which][pin][edge] = best;
            runner.other[which][pin][edge] = runner.whose[which][pin][edge];
            runner.before[which][pin][edge] = before[which][pin][edge];
            arrival[which][pin][edge] = at;
            runner.whose[which][pin][edge] = whose;
            before[which][pin][edge] = from;
        } else if takes(which, at, runner.arrival[which][pin][edge]) {
            runner.arrival[which][pin][edge] = at;
            runner.other[which][pin][edge] = whose;
            runner.before[which][pin][edge] = from;
        }
    }

    /// Carry arrivals to a cell's output pin from the cell's inputs
    fn through_cell(
        &self,
        pin: usize,
        arrival: &mut Times,
        mut before: Option<&mut Before>,
        mut runner_up: Option<&mut RunnerUp>,
    ) {
        let net = self.pins[pin].net;
        for (from, arc) in &self.arcs_into[pin] {
            for which in [LATE, EARLY] {
                for input in [RISE, FALL] {
                    let at_input = arrival[which][*from][input];
                    let slew = self.slew[which][*from][input];
                    if !at_input.is_finite() || !slew.is_finite() {
                        continue;
                    }
                    for &edge in out_edges(arc.sense, input) {
                        let Some(table) = delay_table(arc, edge) else {
                            continue;
                        };
                        let through = table.at(slew, self.seen(which, net, arc, edge, slew).0);
                        let arrives = at_input + through;
                        if let (Some(runner), Some(before)) =
                            (runner_up.as_deref_mut(), before.as_deref_mut())
                        {
                            let first = (
                                arrives,
                                runner.whose[which][*from][input],
                                (*from as u32, input as u8),
                            );
                            let second = (
                                runner.arrival[which][*from][input] + through,
                                runner.other[which][*from][input],
                                (*from as u32, input as u8 | RUNNER_UP),
                            );
                            Self::offer(which, pin, edge, first, arrival, before, runner);
                            Self::offer(which, pin, edge, second, arrival, before, runner);
                            continue;
                        }
                        if takes(which, arrives, arrival[which][pin][edge]) {
                            arrival[which][pin][edge] = arrives;
                            if let Some(before) = before.as_deref_mut() {
                                before[which][pin][edge] = (*from as u32, input as u8);
                            }
                        }
                    }
                }
            }
        }
    }

    /// Follow every clock's edges from its source to the pins it reaches
    /// (see [`Analysis::clock_time`]). A clock made by a register starts
    /// when its master's edge has reached that register and come out of
    /// it.
    fn follow_clocks(&mut self) {
        let count = self.pins.len();
        let unreached = || {
            [
                vec![[unset(LATE); 2]; count],
                vec![[unset(EARLY); 2]; count],
            ]
        };
        let mut times: Vec<Option<Times>> = vec![None; self.timed.clocks.len()];
        loop {
            let mut progress = false;
            for clock in 0..self.timed.clocks.len() {
                if times[clock].is_some() {
                    continue;
                }
                let mut time = unreached();
                let Some(source) = self.clock_start[clock].and_then(|net| self.driver[net]) else {
                    times[clock] = Some(time);
                    progress = true;
                    continue;
                };
                match self.timed.clocks[clock].source {
                    ClockSource::Port(_) => {
                        time[LATE][source] = [0.0; 2];
                        time[EARLY][source] = [0.0; 2];
                        // A clock that comes in through a pad starts
                        // at its bond pad: the pad's delay into the
                        // clock's net is the first of its tree's
                        if let On::Port(port) = self.pins[source].on {
                            let net = self.pins[source].net;
                            for which in [LATE, EARLY] {
                                for edge in [RISE, FALL] {
                                    time[which][source][edge] =
                                        self.pad_into(port, which, net, edge);
                                }
                            }
                        }
                    }
                    ClockSource::Register { master, .. } => {
                        let Some(of_master) = times.get(master).and_then(|t| t.as_ref()) else {
                            continue;
                        };
                        let net = self.pins[source].net;
                        for (clock_pin, arc) in &self.launches[source] {
                            let edge_in = active(arc.clock_rising == Some(true));
                            for which in [LATE, EARLY] {
                                let at_pin = of_master[which][*clock_pin][edge_in];
                                let at_pin = if at_pin.is_finite() { at_pin } else { 0.0 };
                                let slew = self.clock_slew(which, *clock_pin, edge_in);
                                for edge in [RISE, FALL] {
                                    let Some(table) = delay_table(arc, edge) else {
                                        continue;
                                    };
                                    let out = at_pin
                                        + table.at(slew, self.seen(which, net, arc, edge, slew).0);
                                    if takes(which, out, time[which][source][edge]) {
                                        time[which][source][edge] = out;
                                    }
                                }
                            }
                        }
                    }
                }
                for index in 0..self.order.len() {
                    let pin = self.order[index];
                    if pin == source || self.along_wire(pin, &mut time, None, None) {
                        continue;
                    }
                    if matches!(self.pins[pin].on, On::Cell(_)) {
                        self.through_cell(pin, &mut time, None, None);
                    }
                }
                times[clock] = Some(time);
                progress = true;
            }
            if !progress {
                break;
            }
        }
        self.clock_time = times
            .into_iter()
            .map(|time| time.unwrap_or_else(unreached))
            .collect();

        // The way back from each pin a clock's edge reaches
        let reached = |pin: usize| {
            self.clock_time
                .iter()
                .any(|time| time[LATE][pin].iter().any(|at| at.is_finite()))
        };
        let mut from: Vec<Option<(usize, ArcSense)>> = vec![None; count];
        for (pin, back) in from.iter_mut().enumerate() {
            if !reached(pin) {
                continue;
            }
            let net = self.pins[pin].net;
            if self.driver[net] != Some(pin) {
                *back = self.driver[net]
                    .filter(|driver| reached(*driver))
                    .map(|driver| (driver, ArcSense::Same));
                continue;
            }
            let mut ways = self.arcs_into[pin]
                .iter()
                .filter(|(input, _)| reached(*input))
                .map(|(input, arc)| (*input, arc.sense));
            *back = match (ways.next(), ways.next()) {
                (Some(way), None) => Some(way),
                _ => None,
            };
        }
        self.clock_from = from;
        self.shares = (0..self.clock_time.len()).any(|clock| {
            (0..count).any(|pin| {
                [RISE, FALL]
                    .iter()
                    .any(|&edge| self.apart(clock, pin, Some(edge)) > 0.0)
            })
        });
    }

    /// How much later than the earliest the latest edge of a clock can
    /// be at a pin. Where the edge is not known (above a cell that the
    /// library does not say turns an edge or leaves it), the lesser of
    /// the two edges'.
    fn apart(&self, clock: usize, pin: usize, edge: Option<usize>) -> f64 {
        let Some(time) = self.clock_time.get(clock) else {
            return 0.0;
        };
        let of = |edge: usize| {
            let (late, early) = (time[LATE][pin][edge], time[EARLY][pin][edge]);
            if late.is_finite() && early.is_finite() {
                (late - early).max(0.0)
            } else {
                0.0
            }
        };
        match edge {
            Some(edge) => of(edge),
            None => of(RISE).min(of(FALL)),
        }
    }

    /// One pin back on a clock edge's way: the clock it is an edge of
    /// there, the pin and the edge. A clock made by a register goes on
    /// as its master's edge at that register's clock pin.
    fn back(
        &self,
        clock: usize,
        pin: usize,
        edge: Option<usize>,
    ) -> Option<(usize, usize, Option<usize>)> {
        let starts_here = self.clock_start[clock].and_then(|net| self.driver[net]) == Some(pin);
        if starts_here {
            let ClockSource::Register { master, .. } = self.timed.clocks[clock].source else {
                return None;
            };
            let (clock_pin, arc) = self.launches[pin].first()?;
            if self.launches[pin]
                .iter()
                .any(|(other, _)| other != clock_pin)
            {
                return None;
            }
            return Some((
                master,
                *clock_pin,
                Some(active(arc.clock_rising == Some(true))),
            ));
        }
        let (before, sense) = self.clock_from[pin]?;
        let edge = match sense {
            ArcSense::Same => edge,
            ArcSense::Inverted => edge.map(|edge| 1 - edge),
            ArcSense::Either => None,
        };
        Some((clock, before, edge))
    }

    /// The pins a clock's edge passes from a pin back to its source, the
    /// pin itself first, with how far apart the edge can be at each
    fn way_back(&self, clock: usize, pin: usize, edge: usize) -> Vec<(usize, f64)> {
        let mut way = Vec::new();
        let mut at = Some((clock, pin, Some(edge)));
        while let Some((clock, pin, edge)) = at {
            if way.len() > self.pins.len() {
                break;
            }
            way.push((pin, self.apart(clock, pin, edge)));
            at = self.back(clock, pin, edge);
        }
        way
    }

    /// What a check may take out for the part of the clock's way that
    /// the edge launching a pass's data and the edge reading it at a
    /// clock pin both take: at the last pin both pass, the lesser of how
    /// far apart the latest and the earliest of the one and of the other
    /// can be there. (As OpenSTA takes it out, `Crpr.cc`.)
    fn shared_clock(&self, pass: &Pass, clock: usize, clock_pin: usize, edge: usize) -> f64 {
        if pass.shared.is_empty() {
            return 0.0;
        }
        let mut at = Some((clock, clock_pin, Some(edge)));
        let mut steps = 0;
        while let Some((clock, pin, edge)) = at {
            if let Some((_, launched)) = pass.shared.iter().find(|(shared, _)| *shared == pin) {
                return launched.min(self.apart(clock, pin, edge));
            }
            steps += 1;
            if steps > self.pins.len() {
                break;
            }
            at = self.back(clock, pin, edge);
        }
        0.0
    }

    /// Whether a clock pin's launching arc launches the data of a tag
    fn launched_by(&self, tag: Tag, clock_pin: usize, arc: &DelayArc) -> bool {
        self.clocks_at.get(&clock_pin).is_some_and(|clocks| {
            clocks.iter().any(|&(clock, turned)| {
                clock == tag.clock && ((arc.clock_rising == Some(true)) != turned) == tag.rising
            })
        })
    }

    /// The passes a clock edge's data is followed in (see [`Launch`])
    fn starts(&self, tag: Tag) -> Vec<Launch> {
        if !self.shares {
            return vec![Launch::All];
        }
        let mut starts = Vec::new();
        let from_ports = self.port_timing.iter().any(|(port, _)| {
            self.design.pins[*port].is_input
                && tag.rising
                && self
                    .port_delays(*port)
                    .iter()
                    .any(|(clock, _, _)| *clock == tag.clock)
        });
        if from_ports {
            starts.push(Launch::Ports);
        }
        for arcs in &self.launches {
            for (clock_pin, arc) in arcs {
                if self.launched_by(tag, *clock_pin, arc) {
                    let start = Launch::Tree(
                        self.pins[*clock_pin].net,
                        active(arc.clock_rising == Some(true)),
                    );
                    if !starts.contains(&start) {
                        starts.push(start);
                    }
                }
            }
        }
        starts.sort();
        starts
    }

    /// Transition times everywhere, latest and earliest: each pin from
    /// those before it
    fn settle_slews(&mut self) {
        for index in 0..self.order.len() {
            let pin = self.order[index];
            let net = self.pins[pin].net;
            if self.driver[net] != Some(pin) {
                // At the far end of a wire: settled with the net's
                // driver
                continue;
            }
            if let On::Port(port) = self.pins[pin].on {
                // Where nothing says how sharp an input is: a clean step
                let step = Transition::straight(0.0);
                let mut shape = [[step.clone(), step.clone()], [step.clone(), step]];
                // The edge as it is outside the design
                let stated = match self.port_drive.get(&port) {
                    Some(Drive::Transition(picoseconds)) => *picoseconds,
                    _ => 0.0,
                };
                match self.port_drive.get(&port) {
                    // On a pad that edge is the bond pad's, and the
                    // pad drives the port's net
                    _ if self.port_pad.contains_key(&port) => {
                        let arc = &self.port_pad[&port].arc;
                        let stated = stated * self.port_pad[&port].to_cells;
                        for which in [LATE, EARLY] {
                            for edge in [RISE, FALL] {
                                if let Some(table) = slew_table(arc, edge) {
                                    shape[which][edge] =
                                        self.leaves(which, net, arc, edge, stated, table);
                                }
                            }
                        }
                    }
                    None => {}
                    Some(Drive::Transition(picoseconds)) => {
                        let ramp = Transition::straight(*picoseconds);
                        shape = [[ramp.clone(), ramp.clone()], [ramp.clone(), ramp]];
                    }
                    // The cell outside the design is itself driven by a
                    // clean step, and has this net for its load
                    Some(Drive::Cell(arc)) => {
                        for which in [LATE, EARLY] {
                            for edge in [RISE, FALL] {
                                if let Some(table) = slew_table(arc, edge) {
                                    shape[which][edge] =
                                        self.leaves(which, net, arc, edge, 0.0, table);
                                }
                            }
                        }
                    }
                }
                for which in [LATE, EARLY] {
                    for edge in [RISE, FALL] {
                        self.slew[which][pin][edge] = shape[which][edge].slew_ps;
                        self.carry(which, net, edge, &mut shape[which][edge]);
                    }
                }
                continue;
            }
            for which in [LATE, EARLY] {
                let mut found = [unset(which); 2];
                let mut shape: [Option<Transition>; 2] = [None, None];
                // An ideal clock's edge is sharp
                for (clock_pin, arc) in &self.launches[pin] {
                    let clock_slew =
                        self.clock_slew(which, *clock_pin, active(arc.clock_rising == Some(true)));
                    for edge in [RISE, FALL] {
                        if let Some(table) = slew_table(arc, edge) {
                            let leaves = self.leaves(which, net, arc, edge, clock_slew, table);
                            if takes(which, leaves.slew_ps, found[edge]) {
                                found[edge] = leaves.slew_ps;
                                shape[edge] = Some(leaves);
                            }
                        }
                    }
                }
                for (from, arc) in &self.arcs_into[pin] {
                    for input in [RISE, FALL] {
                        let at_input = self.slew[which][*from][input];
                        if !at_input.is_finite() {
                            continue;
                        }
                        for &edge in out_edges(arc.sense, input) {
                            if delay_table(arc, edge).is_none() {
                                continue;
                            }
                            if let Some(table) = slew_table(arc, edge) {
                                let leaves = self.leaves(which, net, arc, edge, at_input, table);
                                if takes(which, leaves.slew_ps, found[edge]) {
                                    found[edge] = leaves.slew_ps;
                                    shape[edge] = Some(leaves);
                                }
                            }
                        }
                    }
                }
                self.slew[which][pin] = found;
                for (edge, shape) in shape.iter_mut().enumerate() {
                    if let Some(shape) = shape {
                        self.carry(which, net, edge, shape);
                    }
                }
            }
        }
    }

    /// Follow the data one clock edge launches through the design
    fn pass(&self, tag: Tag, from: Launch) -> Pass {
        let count = self.pins.len();
        let shared = match from {
            Launch::Tree(net, edge) => self.driver[net]
                .map(|driver| self.way_back(tag.clock, driver, edge))
                .unwrap_or_default(),
            Launch::All | Launch::Ports => Vec::new(),
        };
        let runner_up = match from {
            Launch::Tree(net, edge) => Some(RunnerUp {
                net,
                edge,
                whose: [vec![[NOBODY; 2]; count], vec![[NOBODY; 2]; count]],
                arrival: [
                    vec![[unset(LATE); 2]; count],
                    vec![[unset(EARLY); 2]; count],
                ],
                other: [vec![[NOBODY; 2]; count], vec![[NOBODY; 2]; count]],
                before: [vec![[(START, 0); 2]; count], vec![[(START, 0); 2]; count]],
            }),
            Launch::All | Launch::Ports => None,
        };
        let mut pass = Pass {
            tag,
            shared,
            runner_up,
            arrival: [
                vec![[unset(LATE); 2]; count],
                vec![[unset(EARLY); 2]; count],
            ],
            before: [vec![[(START, 0); 2]; count], vec![[(START, 0); 2]; count]],
            required: vec![[f64::INFINITY; 2]; count],
        };
        for &pin in &self.order {
            let net = self.pins[pin].net;
            if self.along_wire(
                pin,
                &mut pass.arrival,
                Some(&mut pass.before),
                pass.runner_up.as_mut(),
            ) {
                continue;
            }
            if let On::Port(port) = self.pins[pin].on {
                // An input changes its declared delay after its clock's
                // rising edge
                let declared = self.port_delays(port);
                if let (Some(&(_, earliest, latest)), true) = (
                    declared
                        .iter()
                        .find(|(clock, _, _)| *clock == tag.clock && tag.rising),
                    matches!(from, Launch::All | Launch::Ports),
                ) {
                    // A driving cell's own delay is part of the delay
                    // the port declares; what this net adds to it by
                    // loading the cell is not
                    let mut loaded = [[0.0; 2]; 2];
                    if self.port_pad.contains_key(&port) {
                        // An input's pad is in the chip: the delay the
                        // port declares is the bond pad's, and the
                        // pad's whole delay follows it
                        for which in [LATE, EARLY] {
                            for edge in [RISE, FALL] {
                                loaded[which][edge] = self.pad_into(port, which, net, edge);
                            }
                        }
                    } else if let Some(Drive::Cell(arc)) = self.port_drive.get(&port) {
                        for which in [LATE, EARLY] {
                            for edge in [RISE, FALL] {
                                if let Some(table) = delay_table(arc, edge) {
                                    loaded[which][edge] = table
                                        .at(0.0, self.seen(which, net, arc, edge, 0.0).0)
                                        - table.at(0.0, 0.0);
                                }
                            }
                        }
                    }
                    pass.arrival[LATE][pin] = [
                        latest as f64 + loaded[LATE][RISE],
                        latest as f64 + loaded[LATE][FALL],
                    ];
                    pass.arrival[EARLY][pin] = [
                        earliest as f64 + loaded[EARLY][RISE],
                        earliest as f64 + loaded[EARLY][FALL],
                    ];
                }
                continue;
            }
            let On::Cell(component) = self.pins[pin].on else {
                continue;
            };
            for (clock_pin, arc) in &self.launches[pin] {
                // A register nothing is timed from launches nothing
                let exception = self
                    .netlist
                    .cells
                    .get(component)
                    .and_then(ff_timing_exception);
                if exception == Some(TimingException::UntimedFrom) {
                    continue;
                }
                if !self.launched_by(tag, *clock_pin, arc) {
                    continue;
                }
                // The clock's edge at the clock pin, then through the cell
                let edge_in = active(arc.clock_rising == Some(true));
                let here = match from {
                    Launch::All => true,
                    Launch::Ports => false,
                    Launch::Tree(net, edge) => self.pins[*clock_pin].net == net && edge_in == edge,
                };
                if !here {
                    continue;
                }
                for edge in [RISE, FALL] {
                    let Some(table) = delay_table(arc, edge) else {
                        continue;
                    };
                    for which in [LATE, EARLY] {
                        let (at_pin, slew) = self.clock_edge(tag.clock, which, *clock_pin, edge_in);
                        let out = at_pin + table.at(slew, self.seen(which, net, arc, edge, slew).0);
                        if let Some(runner) = pass.runner_up.as_mut() {
                            Self::offer(
                                which,
                                pin,
                                edge,
                                (out, *clock_pin as u32, (*clock_pin as u32, edge_in as u8)),
                                &mut pass.arrival,
                                &mut pass.before,
                                runner,
                            );
                        } else if takes(which, out, pass.arrival[which][pin][edge]) {
                            pass.arrival[which][pin][edge] = out;
                            pass.before[which][pin][edge] = (*clock_pin as u32, edge_in as u8);
                        }
                    }
                }
            }
            self.through_cell(
                pin,
                &mut pass.arrival,
                Some(&mut pass.before),
                pass.runner_up.as_mut(),
            );
        }
        pass
    }

    /// A port's delays outside the design, by clock
    fn port_delays(&self, port: usize) -> &[(usize, i64, i64)] {
        self.port_timing
            .get(&port)
            .map_or(&[], |&index| self.timed.ports[index].delays.as_slice())
    }
}

impl<'a> Analysis<'a> {
    fn build(
        netlist: &'a GateNetlist,
        library: &'a TechLibrary,
        design: &'a Design,
        lef: &Lef,
        timed: &'a TimedDesign,
        options: &TimingOptions,
        routed: Option<(&Routed, Option<&Wired>)>,
    ) -> Result<(Self, bool)> {
        // Component `i` is the netlist's cell `i`
        let logic = design.components.iter().filter(|c| !c.physical_only);
        if logic.clone().count() != netlist.cells.len()
            || logic
                .zip(&netlist.cells)
                .any(|(component, cell)| component.name != instance_name(cell))
        {
            return Err(AsicError::Design(
                "the placement is not of this netlist: their cells differ".into(),
            ));
        }
        let entry_of = |component: usize| {
            netlist
                .cells
                .get(component)
                .and_then(|cell| library.get_cell(&cell.cell_type))
        };

        let mut pins: Vec<PinNode> = Vec::new();
        let mut net_pins = Vec::with_capacity(design.nets.len());
        let mut cell_pin: HashMap<(usize, &str), usize> = HashMap::default();
        for (n, net) in design.nets.iter().enumerate() {
            let first = pins.len();
            for pin in &net.pins {
                match pin {
                    NetPin::Port(index) => {
                        pins.push(PinNode {
                            net: n,
                            on: On::Port(*index),
                            name: &design.pins[*index].name,
                        });
                    }
                    NetPin::Cell { component, pin } => {
                        cell_pin.insert((*component, pin.as_str()), pins.len());
                        pins.push(PinNode {
                            net: n,
                            on: On::Cell(*component),
                            name: pin,
                        });
                    }
                }
            }
            net_pins.push(first..pins.len());
        }
        let count = pins.len();

        // The wires, and from them each net's driver, load and delays
        let terminals = Terminals::of(design, lef);
        // Wires as their routes lay them where the nets are routed, else
        // as trees over their pins
        let (model, wires) = match routed {
            Some((routed, wired)) => {
                let laid = laid_wires(design, lef, &terminals, routed, wired);
                let model = WireModel::with_wires(design, lef, &terminals, options.rules, &laid)?;
                let wires = model.laid_wires(&laid);
                (model, wires)
            }
            None => {
                let model = WireModel::new(design, lef, &terminals, options.rules)?;
                let wires: Vec<Option<NetWire>> = net_wires(design, lef, &terminals, &model);
                (model, wires)
            }
        };
        // Per late/early, per rise/fall: where the library gives a
        // range, the most for the latest and the least for the earliest
        let port_pad = Self::pads_of(library, design, options)?;
        let pin_load = |pin: &PinNode| -> [[f64; 2]; 2] {
            let component = match pin.on {
                On::Cell(component) => component,
                // An output's pad loads the port's net with its pin
                On::Port(port) => {
                    return port_pad
                        .get(&port)
                        .filter(|_| !design.pins[port].is_input)
                        .map_or([[0.0; 2]; 2], |pad| pad.pin_ff);
                }
            };
            let Some(entry) = entry_of(component) else {
                return [[0.0; 2]; 2];
            };
            let tables = entry.tables.as_ref();
            if let Some(&[rise, fall]) =
                tables.and_then(|t| t.pin_capacitance_range_ff.get(pin.name))
            {
                return [[rise.1, fall.1], [rise.0, fall.0]];
            }
            let by_edge = tables
                .and_then(|t| t.pin_capacitance_ff.get(pin.name))
                .map(|&(rise, fall)| [rise, fall]);
            [by_edge.unwrap_or_else(|| {
                let both = entry
                    .drive
                    .as_ref()
                    .and_then(|d| d.pin_capacitance_ff.get(pin.name))
                    .copied()
                    .unwrap_or(0.0);
                [both; 2]
            }); 2]
        };
        let mut driver = vec![None; design.nets.len()];
        let mut readers = vec![Vec::new(); design.nets.len()];
        let mut load = [
            vec![[PiLoad::default(); 2]; design.nets.len()],
            vec![[PiLoad::default(); 2]; design.nets.len()],
        ];
        let mut way = [
            vec![[Way::default(); 2]; count],
            vec![[Way::default(); 2]; count],
        ];
        for (n, wire) in wires.iter().enumerate() {
            let Some(wire) = wire else {
                continue;
            };
            let ids: Vec<usize> = wire.ends.iter().map(|&i| net_pins[n].start + i).collect();
            driver[n] = Some(ids[0]);
            readers[n] = ids[1..].to_vec();
            // The driver's own pin is no load on it, and a joint of the
            // wire is no pin
            let of_pins: Vec<[[f64; 2]; 2]> = ids
                .iter()
                .enumerate()
                .map(|(i, &id)| {
                    if i == 0 {
                        [[0.0; 2]; 2]
                    } else {
                        pin_load(&pins[id])
                    }
                })
                .collect();
            for which in [LATE, EARLY] {
                for edge in [RISE, FALL] {
                    if which == EARLY && of_pins.iter().all(|of| of[EARLY][edge] == of[LATE][edge])
                    {
                        load[EARLY][n][edge] = load[LATE][n][edge];
                        for id in &ids {
                            way[EARLY][*id][edge] = way[LATE][*id][edge];
                        }
                        continue;
                    }
                    let at_ends: Vec<f64> = of_pins
                        .iter()
                        .map(|of| of[which][edge])
                        .chain(std::iter::repeat_n(0.0, wire.joints))
                        .collect();
                    load[which][n][edge] = pi_load(&wire.branches, &at_ends);
                    for (id, to) in ids.iter().zip(ways(&wire.branches, &at_ends)) {
                        way[which][*id][edge] = to;
                    }
                }
            }
        }

        // Each cell's delays and checks, between the pins it has connected
        let mut arcs_into: Vec<Vec<(usize, &DelayArc)>> = vec![Vec::new(); count];
        let mut launches: Vec<Vec<(usize, &DelayArc)>> = vec![Vec::new(); count];
        let mut checks: Vec<Vec<(usize, &CheckArc)>> = vec![Vec::new(); count];
        let mut excepted = vec![None; count];
        let mut clock_pins: Vec<bool> = vec![false; count];
        for (component, cell) in netlist.cells.iter().enumerate() {
            let Some(entry) = library.get_cell(&cell.cell_type) else {
                continue;
            };
            let at = |name: &str| cell_pin.get(&(component, name)).copied();
            if let Some(exception) = ff_timing_exception(cell) {
                for data in entry.inputs.iter().take(cell.inputs.len()) {
                    if let Some(pin) = at(data) {
                        excepted[pin] = Some(exception);
                    }
                }
            }
            let Some(tables) = &entry.tables else {
                continue;
            };
            for arc in &tables.delays {
                let (Some(from), Some(to)) = (at(&arc.from), at(&arc.to)) else {
                    continue;
                };
                if arc.clock_rising.is_some() {
                    launches[to].push((from, arc));
                    clock_pins[from] = true;
                } else {
                    arcs_into[to].push((from, arc));
                }
            }
            for check in &tables.checks {
                let (Some(pin), Some(clock)) = (at(&check.pin), at(&check.clock)) else {
                    continue;
                };
                checks[pin].push((clock, check));
                clock_pins[clock] = true;
            }
        }

        // An order with every pin after the pins its timing comes from
        let mut waits = vec![0usize; count];
        let mut feeds: Vec<Vec<usize>> = vec![Vec::new(); count];
        for (pin, node) in pins.iter().enumerate() {
            match driver[node.net] {
                Some(driving) if driving != pin => {
                    waits[pin] = 1;
                    feeds[driving].push(pin);
                }
                _ => {
                    // A clocked output also waits for its clock pin: the
                    // edge there has a transition time of its own once
                    // clocks are followed through the netlist
                    for (from, _) in arcs_into[pin].iter().chain(&launches[pin]) {
                        waits[pin] += 1;
                        feeds[*from].push(pin);
                    }
                }
            }
        }
        let mut order: Vec<usize> = (0..count).filter(|&pin| waits[pin] == 0).collect();
        let mut next = 0;
        while next < order.len() {
            let pin = order[next];
            next += 1;
            for &fed in &feeds[pin] {
                waits[fed] -= 1;
                if waits[fed] == 0 {
                    order.push(fed);
                }
            }
        }

        // Which clock reaches each clock pin, through buffers and gates
        let net_of_name: HashMap<&str, usize> = design
            .nets
            .iter()
            .enumerate()
            .map(|(n, net)| (net.name.as_str(), n))
            .collect();
        let view =
            skalp_lir::pdk_netlist::physical_netlist(netlist, library).map_err(|problems| {
                AsicError::Design(format!(
                    "the netlist cannot be timed on library {}:\n  {}",
                    library.name,
                    problems.join("\n  ")
                ))
            })?;
        let net_of: HashMap<skalp_lir::gate_netlist::GateNetId, usize> = view
            .net_ids
            .iter()
            .zip(&view.nets)
            .filter_map(|(id, name)| Some((*id, *net_of_name.get(name.as_str())?)))
            .collect();
        let mut clocks_at: HashMap<usize, Vec<(usize, bool)>> = HashMap::default();
        let mut clock_start: Vec<Option<usize>> = vec![None; timed.clocks.len()];
        for (index, clock) in timed.clocks.iter().enumerate() {
            let source = match clock.source {
                ClockSource::Port(net) => Some(net),
                ClockSource::Register { cell, .. } => netlist
                    .cells
                    .get(cell)
                    .and_then(|c| c.outputs.first().copied()),
            };
            let Some(&start) = source.and_then(|net| net_of.get(&net)) else {
                continue;
            };
            clock_start[index] = Some(start);
            let mut seen: Vec<(usize, bool)> = Vec::new();
            let mut stack = vec![(start, false)];
            while let Some((net, turned)) = stack.pop() {
                if seen.contains(&(net, turned)) {
                    continue;
                }
                seen.push((net, turned));
                for pin in net_pins[net].clone() {
                    if driver[net] == Some(pin) {
                        continue;
                    }
                    if clock_pins[pin] {
                        let reached = clocks_at.entry(pin).or_default();
                        if !reached.contains(&(index, turned)) {
                            reached.push((index, turned));
                        }
                        continue;
                    }
                    let On::Cell(component) = pins[pin].on else {
                        continue;
                    };
                    if netlist
                        .cells
                        .get(component)
                        .is_none_or(|c| c.is_sequential())
                    {
                        continue;
                    }
                    for &output in &feeds[pin] {
                        for (from, arc) in &arcs_into[output] {
                            if *from == pin {
                                let turned = turned != (arc.sense == ArcSense::Inverted);
                                stack.push((pins[output].net, turned));
                            }
                        }
                    }
                }
            }
        }

        let mut port_timing = HashMap::default();
        for (index, port) in timed.ports.iter().enumerate() {
            if port.is_static {
                continue;
            }
            let Some(&net) = net_of.get(&port.net) else {
                continue;
            };
            for pin in &design.nets[net].pins {
                if let NetPin::Port(design_port) = pin {
                    port_timing.insert(*design_port, index);
                }
            }
        }

        // What drives the inputs from outside
        let mut port_drive = HashMap::default();
        for (&design_port, &index) in &port_timing {
            let drive = match &timed.ports[index].drive {
                PortDrive::Ideal => continue,
                PortDrive::Transition(picoseconds) => Drive::Transition(*picoseconds),
                PortDrive::Cell(name) => {
                    let (input, output) = driving_pins(library, name).map_err(AsicError::Design)?;
                    let arc = library
                        .get_cell(name)
                        .and_then(|cell| cell.tables.as_ref())
                        .and_then(|tables| {
                            tables.delays.iter().find(|arc| {
                                arc.from == input && arc.to == output && arc.clock_rising.is_none()
                            })
                        })
                        .ok_or_else(|| {
                            AsicError::Design(format!(
                                "the library gives `{name}` no delay from {input} to {output}, so \
                                 it cannot stand for what drives the inputs"
                            ))
                        })?;
                    Drive::Cell(arc)
                }
            };
            port_drive.insert(design_port, drive);
        }

        let swing = Swing::of(library);
        let mut analysis = Self {
            design,
            netlist,
            timed,
            pins,
            driver,
            arcs_into,
            launches,
            checks,
            clocks_at,
            order,
            load,
            way,
            slew: [
                vec![[unset(LATE); 2]; count],
                vec![[unset(EARLY); 2]; count],
            ],
            readers,
            wire_ps: [vec![[0.0; 2]; count], vec![[0.0; 2]; count]],
            swing,
            source: Source::new(swing),
            port_timing,
            port_drive,
            port_pad,
            pad_load_ff: options.pads.map_or(0.0, |pads| pads.load_ff),
            excepted,
            clock_start,
            propagated: options.propagated,
            clock_time: Vec::new(),
            clock_from: Vec::new(),
            shares: false,
        };
        analysis.settle_slews();
        if analysis.propagated {
            analysis.follow_clocks();
        }
        Ok((analysis, model.has_rules()))
    }

    /// The clock edges that launch anything
    fn tags(&self) -> Vec<Tag> {
        let mut tags: Vec<Tag> = Vec::new();
        let mut add = |tag: Tag| {
            if !tags.contains(&tag) {
                tags.push(tag);
            }
        };
        for &index in self.port_timing.values() {
            let port = &self.timed.ports[index];
            if port.is_input {
                for &(clock, _, _) in &port.delays {
                    add(Tag {
                        clock,
                        rising: true,
                    });
                }
            }
        }
        for arcs in &self.launches {
            for (clock_pin, arc) in arcs {
                for &(clock, turned) in self.clocks_at.get(clock_pin).into_iter().flatten() {
                    add(Tag {
                        clock,
                        rising: (arc.clock_rising == Some(true)) != turned,
                    });
                }
            }
        }
        tags.sort_by_key(|tag| (tag.clock, !tag.rising));
        tags
    }

    /// Check what a pass brings to every end, keeping each end's worst
    fn check(&self, index: usize, pass: &mut Pass, worst: &mut [HashMap<usize, Worst>; 2]) {
        let group = |clock: usize| self.timed.clocks[clock].group;
        let launch = self.edge_at(pass.tag.clock, pass.tag.rising);
        let mut keep = |which: usize, pin: usize, found: Worst| {
            let entry = worst[which].entry(pin).or_insert(found);
            if found.slack < entry.slack {
                *entry = found;
            }
        };
        for pin in 0..self.pins.len() {
            for (clock_pin, check) in &self.checks[pin] {
                if self.excepted[pin] == Some(TimingException::UntimedTo) {
                    continue;
                }
                for &(capture, turned) in self.clocks_at.get(clock_pin).into_iter().flatten() {
                    if group(capture) != group(pass.tag.clock) {
                        continue;
                    }
                    let reading = self.edge_at(capture, check.clock_rising != turned);
                    let (setup, hold) = relation(launch, reading);
                    let which = if check.kind.is_late() { LATE } else { EARLY };
                    // The latest data is read by the earliest the reading
                    // edge can be there, the earliest by the latest
                    let (reads_at, clock_slew) = self.clock_edge(
                        capture,
                        if which == LATE { EARLY } else { LATE },
                        *clock_pin,
                        active(check.clock_rising),
                    );
                    // Less what the two edges cannot differ by, having
                    // come the same way: as far as the tree's net the
                    // data was launched behind, or, for the flip-flop's
                    // own data, as far as its own clock pin
                    let reading_edge = active(check.clock_rising);
                    let shared = self.shared_clock(pass, capture, *clock_pin, reading_edge);
                    let own = pass
                        .runner_up
                        .as_ref()
                        .filter(|runner| self.pins[*clock_pin].net == runner.net)
                        .map(|runner| {
                            self.apart(pass.tag.clock, *clock_pin, Some(runner.edge))
                                .min(self.apart(capture, *clock_pin, Some(reading_edge)))
                        });
                    for edge in [RISE, FALL] {
                        let table = if edge == RISE {
                            check.rise_constraint.as_ref()
                        } else {
                            check.fall_constraint.as_ref()
                        };
                        let Some(table) = table else {
                            continue;
                        };
                        let needs = table.at(clock_slew, self.slew[which][pin][edge]);
                        // The pass's arrival, and the best of another
                        // flip-flop's data where one is kept
                        let mut arrivals = vec![(
                            pass.arrival[which][pin][edge],
                            pass.runner_up
                                .as_ref()
                                .map_or(NOBODY, |runner| runner.whose[which][pin][edge]),
                            false,
                        )];
                        if let Some(runner) = &pass.runner_up {
                            arrivals.push((
                                runner.arrival[which][pin][edge],
                                runner.other[which][pin][edge],
                                true,
                            ));
                        }
                        let mut least: Option<Worst> = None;
                        for (arrival, whose, runner_up) in arrivals {
                            if !arrival.is_finite() {
                                continue;
                            }
                            let shared = match own {
                                Some(own) if whose == *clock_pin as u32 => own,
                                _ => shared,
                            };
                            let required = if which == LATE {
                                reads_at
                                    + shared
                                    + match self.excepted[pin] {
                                        Some(TimingException::MaxDelay(ps)) => ps as f64 - needs,
                                        Some(TimingException::Multicycle(cycles)) => {
                                            setup + cycles.saturating_sub(1) as f64 * reading.0
                                                - needs
                                        }
                                        _ => setup - needs,
                                    }
                            } else {
                                reads_at - shared + hold + needs
                            };
                            let slack = if which == LATE {
                                required - arrival
                            } else {
                                arrival - required
                            };
                            if least.is_none_or(|least| slack < least.slack) {
                                least = Some(Worst {
                                    pass: index,
                                    edge,
                                    capture,
                                    arrival,
                                    required,
                                    slack,
                                    shared,
                                    runner_up,
                                });
                            }
                        }
                        let Some(least) = least else {
                            continue;
                        };
                        if which == LATE {
                            // When the pass's arrival has to be there for
                            // the worse of the two to be met
                            let at = &mut pass.required[pin][edge];
                            *at = at.min(pass.arrival[LATE][pin][edge] + least.slack);
                        }
                        keep(which, pin, least);
                    }
                }
            }
            let On::Port(port) = self.pins[pin].on else {
                continue;
            };
            if self.design.pins[port].is_input {
                continue;
            }
            for &(capture, earliest, latest) in self.port_delays(port) {
                if group(capture) != group(pass.tag.clock) {
                    continue;
                }
                let (setup, hold) = relation(launch, self.edge_at(capture, true));
                for (which, required) in [
                    (LATE, setup - latest as f64),
                    (EARLY, hold - earliest as f64),
                ] {
                    for edge in [RISE, FALL] {
                        let arrival = pass.arrival[which][pin][edge];
                        if !arrival.is_finite() {
                            continue;
                        }
                        // On a pad the path ends at the bond pad: the
                        // pad's delay from the port's edge into what
                        // the bond pad drives
                        let through = self.through_pad(port, which, pin, edge);
                        let (arrival, required) = (arrival + through, required);
                        let slack = if which == LATE {
                            let at = &mut pass.required[pin][edge];
                            *at = at.min(required - through);
                            required - arrival
                        } else {
                            arrival - required
                        };
                        keep(
                            which,
                            pin,
                            Worst {
                                pass: index,
                                edge,
                                capture,
                                arrival,
                                required,
                                slack,
                                shared: 0.0,
                                runner_up: false,
                            },
                        );
                    }
                }
            }
        }
    }

    /// Carry the required times of a pass back from its ends to every
    /// pin before them: a pin's is the earliest any pin after it needs,
    /// less the delay between the two
    fn require(&self, pass: &mut Pass) {
        for &pin in self.order.iter().rev() {
            let net = self.pins[pin].net;
            if self.driver[net] != Some(pin) {
                let Some(driver) = self.driver[net] else {
                    continue;
                };
                for edge in [RISE, FALL] {
                    let needed = pass.required[pin][edge];
                    let slew = self.slew[LATE][driver][edge];
                    if needed.is_finite() && slew.is_finite() {
                        let at = &mut pass.required[driver][edge];
                        *at = at.min(needed - self.through_wire(LATE, pin, edge));
                    }
                }
                continue;
            }
            for (from, arc) in &self.arcs_into[pin] {
                for input in [RISE, FALL] {
                    let slew = self.slew[LATE][*from][input];
                    if !slew.is_finite() {
                        continue;
                    }
                    for &edge in out_edges(arc.sense, input) {
                        let needed = pass.required[pin][edge];
                        let (true, Some(table)) = (needed.is_finite(), delay_table(arc, edge))
                        else {
                            continue;
                        };
                        let delay = table.at(slew, self.seen(LATE, net, arc, edge, slew).0);
                        let at = &mut pass.required[*from][input];
                        *at = at.min(needed - delay);
                    }
                }
            }
        }
    }

    /// Each net's setup slack: the least, over every clock edge that
    /// launches data through it, of how much later its driver's edge
    /// could come with every check beyond still met. `None` for a net on
    /// no checked path.
    fn net_slacks(&self, passes: &[Pass]) -> Vec<Option<f64>> {
        self.driver
            .iter()
            .map(|driver| {
                let driver = (*driver)?;
                let mut least: Option<f64> = None;
                for pass in passes {
                    for edge in [RISE, FALL] {
                        let slack = pass.required[driver][edge] - pass.arrival[LATE][driver][edge];
                        if slack.is_finite() {
                            least = Some(least.map_or(slack, |l: f64| l.min(slack)));
                        }
                    }
                }
                least
            })
            .collect()
    }

    /// Each pin's setup slack, per net in the order of the net's pins:
    /// the least, over every clock edge that launches data through it,
    /// of how much later the edge could be at the pin
    fn pin_slacks(&self, passes: &[Pass]) -> Vec<Vec<Option<f64>>> {
        let mut slacks: Vec<Vec<Option<f64>>> = vec![Vec::new(); self.driver.len()];
        for (pin, node) in self.pins.iter().enumerate() {
            let mut least: Option<f64> = None;
            for pass in passes {
                for edge in [RISE, FALL] {
                    let slack = pass.required[pin][edge] - pass.arrival[LATE][pin][edge];
                    if slack.is_finite() {
                        least = Some(least.map_or(slack, |l: f64| l.min(slack)));
                    }
                }
            }
            slacks[node.net].push(least);
        }
        slacks
    }

    /// Per net: the slowest transition at its driver, and at any of
    /// its pins
    fn net_slews(&self) -> Vec<Option<NetSlew>> {
        let slowest = |pin: usize| {
            let [rise, fall] = self.slew[LATE][pin];
            [rise, fall]
                .into_iter()
                .filter(|slew| slew.is_finite())
                .fold(None, |most: Option<f64>, slew| {
                    Some(most.map_or(slew, |most| most.max(slew)))
                })
        };
        let mut slews: Vec<Option<NetSlew>> = self
            .driver
            .iter()
            .map(|driver| {
                let driver = (*driver)?;
                let stated = match self.pins[driver].on {
                    On::Port(port) => {
                        matches!(self.port_drive.get(&port), Some(Drive::Transition(_)))
                    }
                    On::Cell(_) => false,
                };
                let net = self.pins[driver].net;
                let pad_most_ff = match self.pins[driver].on {
                    On::Port(port) => self.port_pad.get(&port).and_then(|pad| pad.max_ff),
                    On::Cell(_) => None,
                };
                slowest(driver).map(|slew| NetSlew {
                    driver_ps: slew,
                    slowest_ps: slew,
                    stated,
                    load_ff: self.load[LATE][net][RISE]
                        .total_ff
                        .max(self.load[LATE][net][FALL].total_ff),
                    pad_most_ff,
                })
            })
            .collect();
        for (pin, node) in self.pins.iter().enumerate() {
            if let (Some(net), Some(slew)) = (slews[node.net].as_mut(), slowest(pin)) {
                net.slowest_ps = net.slowest_ps.max(slew);
            }
        }
        slews
    }

    /// The path that decides an arrival, from its start
    fn path(
        &self,
        pass: &Pass,
        which: usize,
        pin: usize,
        edge: usize,
        runner_up: bool,
    ) -> Vec<PathStep> {
        let mut steps = Vec::new();
        let end = (pin, edge);
        let mut path_start = end;
        let (mut pin, mut edge, mut runner_up) = (pin, edge, runner_up);
        // No path is longer than the design has pins
        for _ in 0..=self.pins.len() {
            let (arrival, before) = pass.at(which, pin, edge, runner_up);
            path_start = (pin, edge);
            steps.push(PathStep {
                pin: self.pin_name(pin),
                cell: self.cell_name(pin),
                rising: edge == RISE,
                // A clock pin: the launching edge itself, when its clock
                // brings it there
                arrival_ps: if arrival.is_finite() {
                    arrival
                } else {
                    self.clock_edge(pass.tag.clock, which, pin, edge).0
                },
            });
            if before.0 == START || !arrival.is_finite() {
                break;
            }
            (pin, edge, runner_up) = Pass::step(before);
        }
        steps.reverse();
        // A path that begins or ends at a port on a pad begins or ends
        // at the bond pad
        let ends = [steps.first().cloned(), steps.last().cloned()];
        let (first, last) = (path_start, end);
        if let (On::Port(port), Some(step)) = (self.pins[first.0].on, &ends[0]) {
            if let Some(pad) = self.port_pad.get(&port) {
                if self.design.pins[port].is_input {
                    let net = self.pins[first.0].net;
                    steps.insert(
                        0,
                        PathStep {
                            pin: super::pads::bond_name(&self.design.pins[port].name),
                            cell: pad.cell.clone(),
                            rising: step.rising,
                            arrival_ps: step.arrival_ps - self.pad_into(port, which, net, first.1),
                        },
                    );
                }
            }
        }
        if let (On::Port(port), Some(step)) = (self.pins[last.0].on, &ends[1]) {
            if let Some(pad) = self.port_pad.get(&port) {
                if !self.design.pins[port].is_input {
                    steps.push(PathStep {
                        pin: super::pads::bond_name(&self.design.pins[port].name),
                        cell: pad.cell.clone(),
                        rising: step.rising,
                        arrival_ps: step.arrival_ps + self.through_pad(port, which, last.0, last.1),
                    });
                }
            }
        }
        steps
    }

    /// The ends whose hold slack is under `margin`, the worst first, each
    /// with the cell inputs its earliest data passes on the way
    fn hold_short(
        &self,
        worst: &HashMap<usize, Worst>,
        passes: &[Pass],
        margin: f64,
    ) -> Vec<HoldShort> {
        // What a pin has to spare against setup: the least over every
        // clock edge that launches data through it
        let spare = |pin: usize| {
            passes
                .iter()
                .flat_map(|pass| {
                    [RISE, FALL]
                        .map(|edge| pass.required[pin][edge] - pass.arrival[LATE][pin][edge])
                })
                .fold(f64::INFINITY, f64::min)
        };
        let mut found: Vec<(usize, &Worst)> = worst
            .iter()
            .filter(|(_, w)| w.slack < margin)
            .map(|(pin, w)| (*pin, w))
            .collect();
        found.sort_by(|a, b| a.1.slack.total_cmp(&b.1.slack).then(a.0.cmp(&b.0)));
        found
            .into_iter()
            .map(|(end, w)| {
                let pass = &passes[w.pass];
                let mut pins = Vec::new();
                let (mut pin, mut edge, mut runner_up) = (end, w.edge, w.runner_up);
                // What delay before this point of the path can gain
                let mut gain = f64::INFINITY;
                for _ in 0..=self.pins.len() {
                    let (arrival, came_from) = pass.at(EARLY, pin, edge, runner_up);
                    if !arrival.is_finite() {
                        break;
                    }
                    let node = &self.pins[pin];
                    let before = came_from.0;
                    if self.driver[node.net] == Some(pin) && before != START {
                        // A cell's output: the earliest through its
                        // other inputs is this much later
                        // (wherever the same clock edge launched it)
                        let other = passes
                            .iter()
                            .filter(|other| other.tag == pass.tag)
                            .flat_map(|pass| {
                                self.arcs_into[pin]
                                    .iter()
                                    .filter(|(from, _)| *from != before as usize)
                                    .map(move |way| (pass, way))
                            })
                            .flat_map(|(pass, (from, arc))| {
                                [RISE, FALL].into_iter().filter_map(move |input| {
                                    let at_input = pass.arrival[EARLY][*from][input];
                                    let slew = self.slew[EARLY][*from][input];
                                    let table = out_edges(arc.sense, input)
                                        .contains(&edge)
                                        .then(|| delay_table(arc, edge))
                                        .flatten()?;
                                    (at_input.is_finite() && slew.is_finite()).then(|| {
                                        at_input
                                            + table.at(
                                                slew,
                                                self.seen(EARLY, node.net, arc, edge, slew).0,
                                            )
                                    })
                                })
                            })
                            .fold(f64::INFINITY, f64::min);
                        gain = gain.min((other - arrival).max(0.0));
                    }
                    if let (On::Cell(component), true) =
                        (node.on, self.driver[node.net] != Some(pin))
                    {
                        pins.push(HoldPin {
                            component,
                            pin: node.name.to_string(),
                            net: node.net,
                            setup_slack_ps: spare(pin),
                            slew_ps: self.slew[EARLY][pin][edge],
                            gain_ps: gain,
                        });
                    }
                    if before == START {
                        break;
                    }
                    (pin, edge, runner_up) = Pass::step(came_from);
                }
                pins.reverse();
                HoldShort {
                    end: self.pin_name(end),
                    short_ps: margin - w.slack,
                    pins,
                }
            })
            .collect()
    }

    fn slacks(
        &self,
        which: usize,
        worst: &HashMap<usize, Worst>,
        passes: &[Pass],
        paths: usize,
    ) -> Slacks {
        let mut found: Vec<(usize, Worst)> = worst.iter().map(|(pin, w)| (*pin, *w)).collect();
        found.sort_by(|a, b| a.1.slack.total_cmp(&b.1.slack).then(a.0.cmp(&b.0)));
        let ends: Vec<Endpoint> = found
            .iter()
            .enumerate()
            .map(|(rank, (pin, w))| {
                let pass = &passes[w.pass];
                Endpoint {
                    pin: self.pin_name(*pin),
                    rising: w.edge == RISE,
                    launch: self.timed.clocks[pass.tag.clock].name.clone(),
                    capture: self.timed.clocks[w.capture].name.clone(),
                    arrival_ps: w.arrival,
                    required_ps: w.required,
                    slack_ps: w.slack,
                    shared_clock_ps: w.shared,
                    path: if rank < paths {
                        self.path(pass, which, *pin, w.edge, w.runner_up)
                    } else {
                        Vec::new()
                    },
                }
            })
            .collect();
        Slacks {
            worst_ps: ends.first().map(|end| end.slack_ps),
            total_negative_ps: ends.iter().map(|end| end.slack_ps.min(0.0)).sum(),
            violations: ends.iter().filter(|end| end.slack_ps < 0.0).count(),
            ends,
        }
    }
}

/// Time a placed netlist against its constraints (see the module's
/// description). `design` is the placement of `netlist`, as
/// [`super::place`] or [`super::place_and_repair`] returns it.
pub fn analyze(
    netlist: &GateNetlist,
    library: &TechLibrary,
    design: &Design,
    lef: &Lef,
    timed: &TimedDesign,
    options: &TimingOptions,
) -> Result<TimingReport> {
    analyze_with(netlist, library, design, lef, timed, options, None)
}

/// As [`analyze`], with every routed net's wire taken from its route
/// (see [`Routed::wires`]): the layers it is on, the way it takes from
/// its driver to each pin, its vias, and the nets it runs beside.
pub fn analyze_routed(
    netlist: &GateNetlist,
    library: &TechLibrary,
    design: &Design,
    lef: &Lef,
    timed: &TimedDesign,
    options: &TimingOptions,
    routed: &Routed,
) -> Result<TimingReport> {
    analyze_with(
        netlist,
        library,
        design,
        lef,
        timed,
        options,
        Some((routed, None)),
    )
}

/// As [`analyze_routed`], with the wires as detailed routing drew them
/// (see [`Wired::wires`]): each piece on its own track, every via. A
/// net that has no drawn wires keeps the wire of its global route.
#[allow(clippy::too_many_arguments)]
pub fn analyze_wired(
    netlist: &GateNetlist,
    library: &TechLibrary,
    design: &Design,
    lef: &Lef,
    timed: &TimedDesign,
    options: &TimingOptions,
    routed: &Routed,
    wired: &Wired,
) -> Result<TimingReport> {
    analyze_with(
        netlist,
        library,
        design,
        lef,
        timed,
        options,
        Some((routed, Some(wired))),
    )
}

fn analyze_with(
    netlist: &GateNetlist,
    library: &TechLibrary,
    design: &Design,
    lef: &Lef,
    timed: &TimedDesign,
    options: &TimingOptions,
    routed: Option<(&Routed, Option<&Wired>)>,
) -> Result<TimingReport> {
    let late = options.setup_library.unwrap_or(library);
    // Each library the hold checks are timed with, once
    let mut early: Vec<&TechLibrary> = Vec::new();
    for &other in options.hold_libraries {
        if !early.iter().any(|known| std::ptr::eq(*known, other)) {
            early.push(other);
        }
    }
    if early.is_empty() {
        early.push(library);
    }
    for &other in std::iter::once(&late).chain(&early) {
        if !std::ptr::eq(other, library) {
            same_cells(netlist, library, other)?;
        }
    }
    let names = |early: &[&TechLibrary]| {
        early
            .iter()
            .map(|library| library.name.as_str())
            .collect::<Vec<_>>()
            .join(", ")
    };
    if early.len() == 1 && std::ptr::eq(late, early[0]) {
        // One library for both kinds of check: one analysis
        let mut report = analyze_one(netlist, late, design, lef, timed, options, routed)?;
        if !std::ptr::eq(late, library) {
            report.corners = Some((late.name.clone(), names(&early)));
        }
        return Ok(report);
    }
    // A corner is a world of its own: the hold checks at the fast one
    // are of its early data against its own clocks, not against the
    // slow one's. So the design is timed once with each library, and
    // each kind of check taken from its own.
    let mut report = None;
    let mut holds: Vec<(Slacks, Vec<HoldShort>)> = Vec::new();
    for &other in &early {
        let timed_there = analyze_one(netlist, other, design, lef, timed, options, routed)?;
        holds.push((timed_there.hold.clone(), timed_there.hold_short.clone()));
        if std::ptr::eq(other, late) {
            report = Some(timed_there);
        }
    }
    let mut report = match report {
        Some(report) => report,
        None => analyze_one(
            netlist,
            late,
            design,
            lef,
            timed,
            &TimingOptions {
                hold_short_of_ps: None,
                ..*options
            },
            routed,
        )?,
    };
    (report.hold, report.hold_short) = worst_holds(holds);
    // What an input on a path that is too early has to spare against
    // setup is what it has where setup is checked
    for end in &mut report.hold_short {
        for at in &mut end.pins {
            let index = design.nets[at.net].pins.iter().position(|pin| {
                matches!(pin, NetPin::Cell { component, pin }
                    if *component == at.component && *pin == at.pin)
            });
            at.setup_slack_ps = index
                .and_then(|index| report.pin_slack_ps[at.net].get(index).copied().flatten())
                .unwrap_or(f64::INFINITY);
        }
    }
    report.corners = Some((late.name.clone(), names(&early)));
    Ok(report)
}

/// The hold checks of a design timed with several libraries, as one:
/// each end as it is where its data is earliest against its check. An
/// end that is short of its check is listed once for each library it
/// is short with: the earliest way to it is not the same way at every
/// corner, and delay on the one does not make the other later. One
/// library's are returned as they are.
fn worst_holds(mut holds: Vec<(Slacks, Vec<HoldShort>)>) -> (Slacks, Vec<HoldShort>) {
    if holds.len() == 1 {
        return holds.remove(0);
    }
    let mut ends: Vec<Endpoint> = Vec::new();
    let mut at: HashMap<String, usize> = HashMap::default();
    let mut short: Vec<HoldShort> = Vec::new();
    for (slacks, shorts) in holds {
        for end in slacks.ends {
            match at.get(&end.pin) {
                Some(&index) => {
                    if end.slack_ps < ends[index].slack_ps {
                        ends[index] = end;
                    }
                }
                None => {
                    at.insert(end.pin.clone(), ends.len());
                    ends.push(end);
                }
            }
        }
        short.extend(shorts);
    }
    // The worst first, as one library's are
    ends.sort_by(|a, b| a.slack_ps.total_cmp(&b.slack_ps).then(a.pin.cmp(&b.pin)));
    short.sort_by(|a, b| b.short_ps.total_cmp(&a.short_ps).then(a.end.cmp(&b.end)));
    let slacks = Slacks {
        worst_ps: ends.first().map(|end| end.slack_ps),
        total_negative_ps: ends.iter().map(|end| end.slack_ps.min(0.0)).sum(),
        violations: ends.iter().filter(|end| end.slack_ps < 0.0).count(),
        ends,
    };
    (slacks, short)
}

/// Whether `other` is a library of the cells `netlist` is built of in
/// `library`: each with the same pins, and with timing tables where
/// `library` has them. A library of other cells would time another
/// design.
pub fn same_cells(netlist: &GateNetlist, library: &TechLibrary, other: &TechLibrary) -> Result<()> {
    let mut seen: std::collections::HashSet<&str> = std::collections::HashSet::new();
    for cell in &netlist.cells {
        if !seen.insert(cell.cell_type.as_str()) {
            continue;
        }
        // A cell the build's own library does not time (a tap) is not
        // timed at the corner either
        let Some(built) = library.get_cell(&cell.cell_type) else {
            continue;
        };
        let Some(there) = other.get_cell(&cell.cell_type) else {
            return Err(AsicError::Design(format!(
                "library {} has no cell {}, which the design is built of: a corner is \
                 timed with a library of the same cells",
                other.name, cell.cell_type
            )));
        };
        if there.inputs != built.inputs || there.outputs != built.outputs {
            return Err(AsicError::Design(format!(
                "cell {} has other pins in library {} ({} into {}) than in {} ({} into {}): \
                 a corner is timed with a library of the same cells",
                cell.cell_type,
                other.name,
                there.inputs.join(" "),
                there.outputs.join(" "),
                library.name,
                built.inputs.join(" "),
                built.outputs.join(" "),
            )));
        }
        if built.tables.is_some() && there.tables.is_none() {
            return Err(AsicError::Design(format!(
                "cell {} has no timing tables in library {}",
                cell.cell_type, other.name
            )));
        }
    }
    Ok(())
}

/// The design timed with one library
fn analyze_one(
    netlist: &GateNetlist,
    library: &TechLibrary,
    design: &Design,
    lef: &Lef,
    timed: &TimedDesign,
    options: &TimingOptions,
    routed: Option<(&Routed, Option<&Wired>)>,
) -> Result<TimingReport> {
    if let Some(clock) = timed.clocks.iter().find(|c| c.period_ps < 1.0) {
        return Err(AsicError::Design(format!(
            "clock `{}` has a period of {} ps, which is no period to time against",
            clock.name, clock.period_ps
        )));
    }
    let (analysis, with_rules) =
        Analysis::build(netlist, library, design, lef, timed, options, routed)?;
    let mut passes: Vec<Pass> = analysis
        .tags()
        .into_iter()
        .flat_map(|tag| {
            let analysis = &analysis;
            analysis
                .starts(tag)
                .into_iter()
                .map(move |from| analysis.pass(tag, from))
        })
        .collect();
    let mut worst: [HashMap<usize, Worst>; 2] = [HashMap::default(), HashMap::default()];
    for (index, pass) in passes.iter_mut().enumerate() {
        analysis.check(index, pass, &mut worst);
        analysis.require(pass);
    }

    // Ends something should reach and nothing timed does
    let unreached = (0..analysis.pins.len())
        .filter(|&pin| {
            let is_end = match analysis.pins[pin].on {
                On::Cell(_) => {
                    analysis.checks[pin].iter().any(|(_, c)| c.kind.is_late())
                        && analysis.excepted[pin] != Some(TimingException::UntimedTo)
                }
                On::Port(port) => {
                    !design.pins[port].is_input && !analysis.port_delays(port).is_empty()
                }
            };
            is_end && !worst[LATE].contains_key(&pin)
        })
        .count();
    let longest_path_ps = worst[LATE].values().map(|w| w.arrival).fold(0.0, f64::max);
    let mut registers = vec![0usize; timed.clocks.len()];
    let mut latency: Vec<Option<(f64, f64)>> = vec![None; timed.clocks.len()];
    let mut slowest: Vec<Option<f64>> = vec![None; timed.clocks.len()];
    // A flip-flop is counted once for each output its clock launches
    for arcs in &analysis.launches {
        let Some((clock_pin, arc)) = arcs.first() else {
            continue;
        };
        for &(clock, _) in analysis.clocks_at.get(clock_pin).into_iter().flatten() {
            registers[clock] += 1;
            if !analysis.propagated {
                continue;
            }
            let edge = active(arc.clock_rising == Some(true));
            let early = analysis.clock_edge(clock, EARLY, *clock_pin, edge).0;
            let (late, slew) = analysis.clock_edge(clock, LATE, *clock_pin, edge);
            let slowest = slowest[clock].get_or_insert(slew);
            *slowest = slowest.max(slew);
            let (least, most) = latency[clock].get_or_insert((early, late));
            *least = least.min(early);
            *most = most.max(late);
        }
    }
    Ok(TimingReport {
        pads: analysis.pads(),
        clocks: timed
            .clocks
            .iter()
            .zip(registers)
            .zip(latency.into_iter().zip(slowest))
            .map(|((clock, registers), (latency_ps, slew_ps))| ClockReport {
                name: clock.name.clone(),
                period_ps: clock.period_ps,
                registers,
                latency_ps,
                slew_ps,
            })
            .collect(),
        setup: analysis.slacks(LATE, &worst[LATE], &passes, options.paths),
        hold: analysis.slacks(EARLY, &worst[EARLY], &passes, options.paths),
        unreached,
        looped: analysis.pins.len() - analysis.order.len(),
        with_rules,
        routed: routed.is_some(),
        drawn: routed.is_some_and(|(_, wired)| wired.is_some()),
        propagated: options.propagated,
        net_slack_ps: analysis.net_slacks(&passes),
        pin_slack_ps: analysis.pin_slacks(&passes),
        net_slew_ps: analysis.net_slews(),
        inputs: analysis.inputs(),
        longest_path_ps,
        hold_short: options
            .hold_short_of_ps
            .map(|margin| analysis.hold_short(&worst[EARLY], &passes, margin))
            .unwrap_or_default(),
        corners: None,
    })
}

impl TimingReport {
    /// The report as text: the clocks, how the checks do, and the worst
    /// paths of each kind
    pub fn text(&self) -> String {
        let ns = |ps: f64| ps / 1e3;
        let mut out = String::from(if self.drawn {
            "Timing after detailed routing\n"
        } else if self.routed {
            "Timing after global routing\n"
        } else {
            "Timing after placement\n"
        });
        let _ = writeln!(
            out,
            "Clocks are {}; wires are {}{}.{}\n",
            if self.propagated {
                "followed through their trees"
            } else {
                "ideal"
            },
            if self.drawn {
                "as they are drawn, weighed from the tracks they are on"
            } else if self.routed {
                "as their routes lay them, weighed from the layers they are on"
            } else {
                "estimated from the placement"
            },
            if self.with_rules {
                " and the PDK's extraction rules"
            } else {
                " as if each were alone (no extraction rules given)"
            },
            match &self.corners {
                Some((setup, hold)) if setup == hold => {
                    format!("\nThe cells are timed with library {setup}.")
                }
                Some((setup, hold)) if hold.contains(", ") => format!(
                    "\nSetup checks are timed with library {setup}, hold checks with \
                     libraries {hold} (each end as it is where it has the least to spare)."
                ),
                Some((setup, hold)) => format!(
                    "\nSetup checks are timed with library {setup}, hold checks with \
                     library {hold}."
                ),
                None => String::new(),
            }
        );
        if let Some(pads) = &self.pads {
            let _ = writeln!(
                out,
                "Paths begin and end at the bond pads: {} inputs come in through their pads, \
                 {} outputs leave through theirs into {} pF each.\n",
                pads.inputs,
                pads.outputs,
                pads.load_ff / 1e3
            );
            for (pin, load_ff, max_ff) in &pads.overloaded {
                let _ = writeln!(
                    out,
                    "The pad that drives {pin} has {:.3} pF to drive, and its library allows \
                     {:.3} pF.\n",
                    load_ff / 1e3,
                    max_ff / 1e3
                );
            }
            for (pin, slew_ps, max_ps) in &pads.slow {
                let _ = writeln!(
                    out,
                    "The edge at the pad's pin {pin} takes {:.3} ns, and the pads' library \
                     allows {:.3} ns.\n",
                    slew_ps / 1e3,
                    max_ps / 1e3
                );
            }
        }
        let inputs = &self.inputs;
        if inputs.driven + inputs.stated > 0 {
            let mut parts = Vec::new();
            if let Some(cell) = &inputs.cell {
                parts.push(format!("{} driven by a {cell}", inputs.driven));
            }
            if inputs.stated > 0 {
                parts.push(format!("{} with the edge they declare", inputs.stated));
            }
            if inputs.ideal > 0 {
                parts.push(format!("{} as perfect sources", inputs.ideal));
            }
            let _ = writeln!(out, "Inputs: {}.\n", parts.join(", "));
        }
        for clock in &self.clocks {
            let _ = write!(
                out,
                "Clock {}: period {:.3} ns, {} flip-flops",
                clock.name,
                ns(clock.period_ps),
                clock.registers
            );
            if let Some((least, most)) = clock.latency_ps {
                let _ = write!(
                    out,
                    ", reaches them {:.3} to {:.3} ns after its source (skew {:.3} ns)",
                    ns(least),
                    ns(most),
                    ns(most - least)
                );
            }
            if let Some(slew) = clock.slew_ps {
                let _ = write!(out, ", its transition there at most {:.3} ns", ns(slew));
            }
            let _ = writeln!(out);
        }
        for (name, slacks) in [("Setup", &self.setup), ("Hold", &self.hold)] {
            match slacks.worst_ps {
                Some(worst) => {
                    let _ = writeln!(
                        out,
                        "{name}: worst slack {:.3} ns, total negative slack {:.3} ns, {} of {} \
                         ends fail",
                        ns(worst),
                        ns(slacks.total_negative_ps),
                        slacks.violations,
                        slacks.ends.len()
                    );
                }
                None => {
                    let _ = writeln!(out, "{name}: nothing to check");
                }
            }
        }
        if self.unreached > 0 {
            let _ = writeln!(
                out,
                "{} flip-flop inputs and output ports are reached by no timed path",
                self.unreached
            );
        }
        if self.looped > 0 {
            let _ = writeln!(
                out,
                "{} pins are on loops of gates and are not timed",
                self.looped
            );
        }
        for (name, slacks) in [("setup", &self.setup), ("hold", &self.hold)] {
            for end in slacks.ends.iter().filter(|end| !end.path.is_empty()) {
                let _ = writeln!(
                    out,
                    "\nWorst {name}: {} ({}), launched by {}, read by {}",
                    end.pin,
                    if end.rising { "rising" } else { "falling" },
                    end.launch,
                    end.capture
                );
                let _ = writeln!(out, "  arrival ns  pin");
                for step in &end.path {
                    let _ = writeln!(
                        out,
                        "  {:>10.3}  {} {}{}",
                        ns(step.arrival_ps),
                        step.pin,
                        if step.rising { "^" } else { "v" },
                        if step.cell.is_empty() {
                            String::new()
                        } else {
                            format!(" ({})", step.cell)
                        }
                    );
                }
                let _ = writeln!(
                    out,
                    "  arrival {:.3} ns, required {:.3} ns, slack {:.3} ns{}",
                    ns(end.arrival_ps),
                    ns(end.required_ps),
                    ns(end.slack_ps),
                    if end.shared_clock_ps > 0.0 {
                        format!(
                            " ({:.3} ns of the clock's spread taken out: both edges come the \
                             same way that far)",
                            ns(end.shared_clock_ps)
                        )
                    } else {
                        String::new()
                    }
                );
            }
        }
        out
    }

    /// Every end checked, one per line:
    /// `pin,check,edge,launch,capture,arrival_ns,required_ns,slack_ns`
    pub fn ends_csv(&self) -> String {
        let mut out =
            String::from("pin,check,edge,launch,capture,arrival_ns,required_ns,slack_ns\n");
        for (name, slacks) in [("setup", &self.setup), ("hold", &self.hold)] {
            for end in &slacks.ends {
                let _ = writeln!(
                    out,
                    "{},{name},{},{},{},{:.4},{:.4},{:.4}",
                    end.pin,
                    if end.rising { "rise" } else { "fall" },
                    end.launch,
                    end.capture,
                    end.arrival_ps / 1e3,
                    end.required_ps / 1e3,
                    end.slack_ps / 1e3
                );
            }
        }
        out
    }
}

#[cfg(test)]
mod tests {
    use super::relation;

    #[test]
    fn edges_of_one_clock_are_a_period_apart() {
        // Rising to rising: the next edge reads, the same edge must not
        assert_eq!(relation((10_000.0, 0.0), (10_000.0, 0.0)), (10_000.0, 0.0));
        // Rising to falling: half a period, and the falling edge before
        assert_eq!(
            relation((10_000.0, 0.0), (10_000.0, 5_000.0)),
            (5_000.0, -5_000.0)
        );
        assert_eq!(
            relation((10_000.0, 5_000.0), (10_000.0, 0.0)),
            (5_000.0, -5_000.0)
        );
    }

    #[test]
    fn a_clock_and_one_made_from_it_meet_a_fast_period_apart() {
        // The slow clock's edges are edges of the fast one: from either to
        // the other the nearest pair is one fast period apart, and the
        // edge that launched is itself one that reads
        for ratio in [2.0, 3.0, 8.0] {
            let (fast, slow) = ((5_000.0, 0.0), (5_000.0 * ratio, 0.0));
            assert_eq!(relation(fast, slow), (5_000.0, 0.0), "divide by {ratio}");
            assert_eq!(relation(slow, fast), (5_000.0, 0.0), "divide by {ratio}");
        }
        // Clocks that are no multiple of one another: the nearest pair
        // over the whole pattern (3 ns after 6 ns comes 7 ns... 9 to 14)
        assert_eq!(relation((3_000.0, 0.0), (7_000.0, 0.0)).0, 1_000.0);
    }
}
