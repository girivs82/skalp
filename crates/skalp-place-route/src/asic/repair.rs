//! Repairing what a placed netlist's drivers cannot drive
//!
//! Synthesis picks each gate without knowing its wires and maps it at the
//! smallest drive strength, so a net with many readers, or a long one, can
//! load its driver beyond what switches cleanly: the output's transition
//! grows slow, and static timing reports slew and capacitance violations.
//! Once the cells have places the loads are known, and this pass fixes
//! the netlist:
//!
//! - a net's load is the capacitance of the pins it reaches plus that of
//!   its wire, estimated from the placement and the PDK's extraction
//!   rules (see [`super::wires`]);
//! - a driver whose load makes its output slower than the slew target is
//!   replaced by the smallest cell of the same function that drives the
//!   load in time and is no slower into it than the driver is (a cell
//!   with a second stage inside is strong and small, and late);
//! - where no such cell is, the net's readers are split into
//!   groups by where they are, each small enough for a buffer, and a
//!   buffer is put in the middle of each group: of the buffers that
//!   drive the group within the slew target, the one through which the
//!   group is reached soonest, counting what its input adds to the
//!   driver's delay (so never a delay cell where the library has a
//!   buffer). The buffers are the library's ordinary ones and, of
//!   those named for clock trees, the ones that nothing else keeps
//!   from logic: a library with no cells of its own for clocks has
//!   every buffer named for them.
//!
//! One call makes one round of changes and says where the new buffers
//! belong; the caller places them and calls again, until a round changes
//! nothing (see [`super::place_and_repair`]). A resized driver loads its
//! own inputs more, and the net above a row of buffers may itself need
//! buffers: later rounds see both with real positions.
//!
//! Clock nets are left alone: a clock tree is built for them once the
//! placement is settled, and mended on its routed wires by rules of its
//! own (see `clock_tree`).
//!
//! A net within the slew target can still be slow: a small cell into
//! thirty pins switches cleanly and late. That is no fault of the
//! loads, and matters only where timing fails: [`speed_round`] sizes
//! the drivers on failing paths for delay, and [`part_round`] puts the
//! readers such a net does not wait for behind buffers (see
//! [`super::place_for_timing`]).

use super::design::{Design, Terminals};
use super::lef::{Lef, PinDirection};
use super::timing::NetSlew;
use super::wires::{ExtractionRules, Footprint, WireModel};
use super::{AsicError, Result};
use crate::collections::HashMap;
use skalp_lir::gate_netlist::{Cell, CellId, GateNet, GateNetId, GateNetlist};
use skalp_lir::pdk_netlist::{instance_name, PhysicalNetlist};
use skalp_lir::tech_library::{CellFunction, LibraryCell, TechLibrary};

/// The library's slowest allowed transition is divided by this for the
/// target: wires add resistance the load model leaves out, and later steps
/// (clock trees, routing detours, hold fixes) need room
const DEFAULT_SLEW_MARGIN: f64 = 2.0;

/// What repair aims for
#[derive(Debug, Clone, Default)]
pub struct RepairOptions {
    /// The slowest transition a driver may have, in picoseconds. Half the
    /// library's own limit when not given.
    pub max_slew_ps: Option<f64>,
    /// The PDK's extraction rules, for the capacitance of wires among
    /// their neighbours. Without them a wire is weighed as if alone, from
    /// the LEF's figures.
    pub rules: Option<ExtractionRules>,
    /// The library cell taken to drive the input ports: a port's net may
    /// load it as much as it could a cell of that kind in the design.
    /// Without one a port is taken to drive what the library's strongest
    /// buffer does.
    pub driving_cell: Option<String>,
    /// How far below the slowest transition allowed the loads are
    /// repaired to, as a share of it (0.02: to 98% of it). Repair works
    /// from this flow's own measure of each wire, and a sign-off
    /// extraction measures a little differently: a net repaired to just
    /// within the limit here can be just over it there.
    pub margin: f64,
    /// The pad cells that drive the nets of the input ports seated on
    /// them, by cell name, as [`pad_drivers`](super::pads::pad_drivers)
    /// reads them from the pads' library: such a port's net may load
    /// its pad as much as the pads' library allows (its transition
    /// tables and its `max_capacitance`) and no more. Without a pad's
    /// cell a port is taken as `driving_cell` says.
    pub pads: HashMap<String, LibraryCell>,
}

/// What repair did, over all its rounds
#[derive(Debug, Clone, Default)]
pub struct RepairReport {
    /// The slew target, in picoseconds, and the transition the loads
    /// were repaired to (the target less the margin)
    pub max_slew_ps: f64,
    pub repaired_to_ps: f64,
    /// Nets whose driver was over its load before anything was changed
    pub overloaded: usize,
    /// Drivers replaced by a stronger cell
    pub resized: usize,
    /// Buffers added
    pub buffers: usize,
    /// Nets still over their driver's load at the end, by name
    pub unrepaired: Vec<String>,
}

/// What repair did where timing analysis measured a net slower than
/// the target (see [`repair_round`]'s `measured`)
#[derive(Debug, Clone, Default, PartialEq)]
pub struct MeasuredRepair {
    /// The slew target, in picoseconds, and the transition the loads
    /// are repaired to (the target less the margin)
    pub max_slew_ps: f64,
    pub repaired_to_ps: f64,
    /// Nets measured slower than they are repaired to before anything
    /// was changed
    pub slow: usize,
    /// Input pads whose nets were measured heavier than the pads'
    /// library lets them drive before anything was changed
    pub heavy: usize,
    /// Drivers replaced by a stronger cell
    pub resized: usize,
    /// Cells added: buffers behind a driver, and copies beside one
    pub buffers: usize,
    /// Of those, copies of a driver beside it
    pub copies: usize,
    /// Rounds that changed the netlist: each is followed by measuring
    /// again (after routing: by routing again)
    pub rounds: usize,
    /// Nets still slower than the target at the end, with their slowest
    /// transition in picoseconds, the slowest first
    pub still_slow: Vec<(String, f64)>,
    /// The rows had no room for the cells a round wanted
    pub no_room: bool,
}

/// The transition the loads are repaired to: the slew target
/// ([`slew_target_ps`]) less the margin ([`RepairOptions::margin`])
pub fn repair_to_ps(library: &TechLibrary, options: &RepairOptions) -> Result<f64> {
    let target = slew_target_ps(library, options)?;
    if !(0.0..1.0).contains(&options.margin) {
        return Err(AsicError::Design(format!(
            "a slew margin of {} % is not from 0 to below 100",
            100.0 * options.margin
        )));
    }
    Ok(target * (1.0 - options.margin))
}

/// One round's changes
#[derive(Debug, Default)]
pub struct Round {
    /// Nets found over their driver's load
    pub overloaded: Vec<String>,
    /// Nets among them this round could not improve
    pub stuck: Vec<String>,
    pub resized: usize,
    pub buffers: usize,
    /// Of the buffers: copies of a net's driver, put beside it
    pub copies: usize,
    /// Where each new buffer belongs: instance name to the lower left
    /// corner wanted, in database units
    pub hints: HashMap<String, (i64, i64)>,
}

impl Round {
    pub fn changed(&self) -> bool {
        self.resized + self.buffers > 0
    }
}

/// How long a cell takes to drive a load, in picoseconds: the slowest
/// of its arcs, rising or falling, as the library's straight lines give
/// them. `None` for a cell the library gives no arcs for.
fn delay_ps(cell: &LibraryCell, load_ff: f64) -> Option<f64> {
    let arcs = &cell.timing.as_ref()?.arcs;
    arcs.values()
        .map(|arc| {
            let fall = f64::from(arc.fall_base_ps) + arc.fall_slope_ps_per_ff * load_ff;
            arc.rise_delay_ps(load_ff).max(fall)
        })
        .reduce(f64::max)
}

/// A buffer where a pad's wire enters the core is a repair of the pad's
/// net only where it takes at least this share of the load off the pad:
/// a buffer set beside the one reader the net has there already would
/// be followed by another in every round
const SMALLEST_PAD_GAIN: f64 = 0.1;

/// The slew target for a library
pub fn slew_target_ps(library: &TechLibrary, options: &RepairOptions) -> Result<f64> {
    match options.max_slew_ps.or(library
        .max_transition_ps
        .map(|limit| limit / DEFAULT_SLEW_MARGIN))
    {
        Some(target) if target > 0.0 => Ok(target),
        Some(target) => Err(AsicError::Design(format!(
            "a slew limit of {target} ps is not positive"
        ))),
        None => Err(AsicError::Design(format!(
            "library {} gives no transition limit (`default_max_transition`) to repair the \
             design's loads against; give one",
            library.name
        ))),
    }
}

/// A reader of a net: a cell's input pin
#[derive(Clone)]
struct Reader {
    component: usize,
    pin: String,
    at: (i64, i64),
    capacitance_ff: f64,
    /// Which of its net's pins it is
    index: usize,
}

struct Repairer<'a> {
    lef: &'a Lef,
    design: &'a Design,
    wires: WireModel<'a>,
    slew_ps: f64,
    /// Buffers the library offers, smallest first, with their load limits
    buffers: Vec<(&'a LibraryCell, f64)>,
}

impl<'a> Repairer<'a> {
    /// The load a cell drives within the slew target, if the library says
    fn limit(&self, entry: &LibraryCell) -> Option<f64> {
        entry.drive.as_ref().map(|d| d.load_limit_ff(self.slew_ps))
    }

    /// The buffer for a load behind a driver: of those that drive the
    /// load within the slew target, the one through which the load is
    /// reached soonest, by the library's straight lines: what its input
    /// adds to the driver's delay, and its own delay into the load. A
    /// strong buffer is quick into its load and heavy on what drives
    /// it; a delay cell drives a load in time and late. Among equals
    /// (and where the library gives no delays) the smallest. `None`
    /// where none drives the load in time.
    fn fastest(&self, driver: Option<&LibraryCell>, load_ff: f64) -> Option<&'a LibraryCell> {
        // Picoseconds the driver is later for each femtofarad more
        let per_ff = driver
            .and_then(|driver| Some(delay_ps(driver, 1.0)? - delay_ps(driver, 0.0)?))
            .unwrap_or(0.0);
        let late = |buffer: &LibraryCell| -> Option<f64> {
            let input = buffer
                .drive
                .as_ref()
                .and_then(|drive| drive.pin_capacitance_ff.get(buffer.inputs.first()?))
                .copied()
                .unwrap_or(0.0);
            Some(per_ff * input + delay_ps(buffer, load_ff)?)
        };
        // Smallest first, so the first of the fastest is the smallest
        let mut best: Option<(&'a LibraryCell, Option<f64>)> = None;
        for (buffer, limit) in &self.buffers {
            if *limit < load_ff {
                continue;
            }
            let delay = late(buffer);
            let better = match (&best, delay) {
                (None, _) => true,
                (Some((_, Some(least))), Some(delay)) => delay < *least - 1e-9,
                (Some((_, None)), Some(_)) => true,
                (Some(_), None) => false,
            };
            if better {
                best = Some((buffer, delay));
            }
        }
        best.map(|(buffer, _)| buffer)
    }

    /// Whether the LEF has the cell, on the rows' site
    fn placeable(&self, entry: &LibraryCell) -> bool {
        let site = self.design.rows.first().map(|r| r.site.as_str());
        self.lef
            .macros
            .get(entry.physical_name())
            .is_some_and(|m| m.site.as_deref() == site)
    }

    /// Load of a group of readers and the wire that joins them to `from`.
    /// `own` is the wire the net has now, which the new wire replaces.
    fn load(
        &self,
        from: Option<(i64, i64)>,
        readers: &[Reader],
        others: &[(i64, i64)],
        own: &Footprint,
    ) -> f64 {
        let mut points: Vec<(i64, i64)> = from.into_iter().collect();
        points.extend(readers.iter().map(|r| r.at));
        points.extend(others);
        readers.iter().map(|r| r.capacitance_ff).sum::<f64>()
            + self.wires.estimate(&points, Some(own)).capacitance_ff
    }

    /// Split readers into groups by position, each within `limit`: the
    /// longer side of the box around a group is cut at its middle reader
    /// until the group and its wire load a buffer at its centre no more
    /// than that. With `parted` the readers are cut once whatever they
    /// load.
    fn groups(
        &self,
        mut readers: Vec<Reader>,
        limit: f64,
        parted: bool,
        own: &Footprint,
        out: &mut Vec<Vec<Reader>>,
    ) {
        let centre = centre(&readers);
        if readers.len() <= 1 || (!parted && self.load(Some(centre), &readers, &[], own) <= limit) {
            out.push(readers);
            return;
        }
        let (x0, x1, y0, y1) = readers.iter().fold(
            (i64::MAX, i64::MIN, i64::MAX, i64::MIN),
            |(x0, x1, y0, y1), r| {
                (
                    x0.min(r.at.0),
                    x1.max(r.at.0),
                    y0.min(r.at.1),
                    y1.max(r.at.1),
                )
            },
        );
        if x1 - x0 >= y1 - y0 {
            readers.sort_by_key(|r| (r.at.0, r.at.1, r.component));
        } else {
            readers.sort_by_key(|r| (r.at.1, r.at.0, r.component));
        }
        let upper = readers.split_off(readers.len() / 2);
        self.groups(readers, limit, false, own, out);
        self.groups(upper, limit, false, own, out);
    }
}

/// The middle of a group of readers
fn centre(readers: &[Reader]) -> (i64, i64) {
    let n = readers.len().max(1) as i64;
    (
        readers.iter().map(|r| r.at.0).sum::<i64>() / n,
        readers.iter().map(|r| r.at.1).sum::<i64>() / n,
    )
}

/// The other cells of the library that do what `entry` does, with the
/// same pins: what it can be replaced by
fn same_kind<'a>(
    library: &'a TechLibrary,
    entry: &'a LibraryCell,
) -> impl Iterator<Item = &'a LibraryCell> {
    let pins = |c: &LibraryCell| {
        c.pins
            .as_ref()
            .map(|p| (p.clock.clone(), p.reset.clone(), p.reset_active_low))
    };
    library
        .find_cells_by_function(&entry.function)
        .into_iter()
        .filter(move |other| {
            other.name != entry.name
                && other.inputs == entry.inputs
                && other.outputs == entry.outputs
                && pins(other) == pins(entry)
        })
}

/// A change to make to the netlist
enum Change {
    Resize {
        component: usize,
        to: String,
    },
    Buffer {
        net: usize,
        cell: String,
        at: (i64, i64),
        readers: Vec<(usize, String)>,
        /// The cell is a copy of this component, the net's driver, and
        /// reads what that reads: beside it, not behind it
        copy_of: Option<usize>,
    },
}

/// One round of repair on a placed design. `view` is the netlist as the
/// design was built from it; `options` give the transition time the
/// loads are held to (see [`slew_target_ps`]), the extraction rules to
/// weigh wires with and the cell that drives the input ports. The
/// netlist is changed; the design is not (see [`Round::hints`]).
///
/// What a driver can drive is read from a straight line through its
/// transition table: the transition against the load, for a sharp edge
/// at its input and with no resistance in the wire. `measured` is what
/// timing analysis found instead, per net of the design
/// ([`TimingReport::net_slew_ps`](super::timing::TimingReport::net_slew_ps)):
/// the slowest transition at the net's driver and at any of its pins,
/// with the edges the driver's inputs really have and the wires as they
/// are (see [`NetSlew`]). A net with a measurement is held to the target
/// less what the measurement is slower than the line says at the net's
/// load: it is over its load exactly when it was measured slower than
/// the target. Where no stronger cell will do, a buffer or an inverter
/// gets copies of itself beside it that take the readers far from it
/// (no path is a cell longer for it); behind any other driver the
/// readers are parted behind buffers.
pub fn repair_round(
    netlist: &mut GateNetlist,
    library: &TechLibrary,
    view: &PhysicalNetlist,
    design: &Design,
    lef: &Lef,
    options: &RepairOptions,
    measured: Option<&[Option<NetSlew>]>,
) -> Result<Round> {
    round_of(
        netlist, library, view, design, lef, options, measured, None, None,
    )
}

/// A faster driver must gain this share of the driver's own delay into
/// its load, by the library's straight lines, to be worth the change:
/// less is within what the lines leave out
const SMALLEST_SPEED_GAIN: f64 = 0.02;

/// One round of sizing for timing on a placed design: the same view,
/// options and netlist as [`repair_round`]. `slack_ps` is the setup
/// slack timing analysis found per net of the design
/// ([`TimingReport::net_slack_ps`](super::timing::TimingReport::net_slack_ps)).
///
/// The driver of a net on a failing path (slack below `below_ps`: zero,
/// or less for the paths that fail by most only) is replaced
/// by the cell of the same function and pins through which the path is
/// soonest by the library's straight lines: what the cell gains into
/// the net's load as placed, less what its heavier inputs cost the
/// cells that drive them where those are on a failing path too (the
/// most any of its inputs costs). A cell is taken only if it drives
/// the load within the slew target and gains more than
/// a fiftieth of the driver's delay. Nets that meet
/// their timing are left as they are: slack a design does not need is
/// not worth the area. Loads are not repaired here: the caller repairs
/// them after the round, since a stronger cell loads what drives it.
#[allow(clippy::too_many_arguments)]
pub fn speed_round(
    netlist: &mut GateNetlist,
    library: &TechLibrary,
    view: &PhysicalNetlist,
    design: &Design,
    lef: &Lef,
    options: &RepairOptions,
    slack_ps: &[Option<f64>],
    below_ps: f64,
) -> Result<Round> {
    round_of(
        netlist,
        library,
        view,
        design,
        lef,
        options,
        None,
        Some((slack_ps, below_ps)),
        None,
    )
}

/// A buffer's delay into the readers behind it is counted this many
/// times over against the slack they have to spare: the library's
/// straight lines leave out the wire to the readers and the slower edge
/// they get
const PART_SPARE: f64 = 1.5;

/// One round of buffers for timing on a placed design: the same view,
/// options and netlist as [`repair_round`]. `slack_ps` is the setup
/// slack per net and `pin_slack_ps` per pin of each net
/// ([`TimingReport::pin_slack_ps`](super::timing::TimingReport::pin_slack_ps)).
///
/// A net on a failing path (slack below `below_ps`) is as late as its
/// latest reader needs it; its other readers load the driver all the
/// same. Those with slack to spare over the net's (more than
/// [`PART_SPARE`] times what a buffer takes into them) are put behind
/// a buffer beside the driver, the buffer that reaches them soonest
/// ([`Repairer::fastest`]), or behind several in their midst where one
/// cannot drive them all within the slew target. The driver is then
/// loaded by the readers that decide its timing, the buffers' inputs
/// and less wire. A net is parted only if its driver gains more than
/// a fiftieth of its delay by the library's straight lines; whether
/// the design gains is for the caller to measure.
#[allow(clippy::too_many_arguments)]
pub fn part_round(
    netlist: &mut GateNetlist,
    library: &TechLibrary,
    view: &PhysicalNetlist,
    design: &Design,
    lef: &Lef,
    options: &RepairOptions,
    slack_ps: &[Option<f64>],
    pin_slack_ps: &[Vec<Option<f64>>],
    below_ps: f64,
) -> Result<Round> {
    round_of(
        netlist,
        library,
        view,
        design,
        lef,
        options,
        None,
        Some((slack_ps, below_ps)),
        Some(pin_slack_ps),
    )
}

#[allow(clippy::too_many_arguments)]
fn round_of(
    netlist: &mut GateNetlist,
    library: &TechLibrary,
    view: &PhysicalNetlist,
    design: &Design,
    lef: &Lef,
    options: &RepairOptions,
    measured: Option<&[Option<NetSlew>]>,
    late: Option<(&[Option<f64>], f64)>,
    part: Option<&[Vec<Option<f64>>]>,
) -> Result<Round> {
    let slew_ps = repair_to_ps(library, options)?;
    let terminals = Terminals::of(design, lef);
    let wires = WireModel::new(design, lef, &terminals, options.rules.as_ref())?;
    // What drives a port, as far as the library says
    let port_cell = options
        .driving_cell
        .as_deref()
        .and_then(|name| library.get_cell(name));

    let mut repairer = Repairer {
        lef,
        design,
        wires,
        slew_ps,
        buffers: Vec::new(),
    };
    // The library's buffers, and of the ones named for clock trees
    // those that nothing else keeps from logic: a library with no
    // cells of its own for clocks has every buffer named for them, and
    // nothing else left for a load but its delay cells
    let mut buffers: Vec<(&LibraryCell, f64)> = [CellFunction::Buf, CellFunction::ClkBuf]
        .iter()
        .flat_map(|function| library.find_cells_by_function(function))
        .filter(|entry| entry.function == CellFunction::Buf || entry.buffers_loads)
        .filter(|entry| entry.inputs.len() == 1 && entry.outputs.len() == 1)
        .filter(|entry| repairer.placeable(entry))
        .filter_map(|entry| Some((entry, repairer.limit(entry)?)))
        .collect();
    buffers.sort_by(|a, b| {
        let area = |c: &LibraryCell| c.area.unwrap_or(f64::MAX);
        area(a.0)
            .total_cmp(&area(b.0))
            .then(a.0.name.cmp(&b.0.name))
    });
    repairer.buffers = buffers;
    // With no cell named for it, a port is taken to drive what the
    // library's strongest buffer does
    let port_cell = port_cell.or(repairer
        .buffers
        .iter()
        .max_by(|a, b| a.1.total_cmp(&b.1))
        .map(|(entry, _)| *entry));
    // An input port on a pad the pads' library times is driven by its
    // pad; any other by the stand-in
    let port_entry = |port: usize| -> Option<&LibraryCell> {
        design
            .ring
            .as_ref()
            .and_then(|ring| {
                let seat = ring.ports.iter().find(|seat| seat.port == port)?;
                options.pads.get(&ring.cells[seat.cell].cell)
            })
            .or(port_cell)
    };
    let on_a_pad = |port: usize| {
        design.ring.as_ref().is_some_and(|ring| {
            ring.ports.iter().any(|seat| {
                seat.port == port && options.pads.contains_key(&ring.cells[seat.cell].cell)
            })
        })
    };

    let entry_of = |component: usize| -> Option<&LibraryCell> {
        library.get_cell(&netlist.cells.get(component)?.cell_type)
    };
    let mut round = Round::default();
    let mut changes: Vec<Change> = Vec::new();

    // For sizing: the nets each cell reads, by pin, and what drives each
    // net (a cell of the library, or the port's stand-in)
    let is_output = |component: usize, pin: &str| {
        lef.macros
            .get(&design.components[component].cell)
            .and_then(|m| m.pins.get(pin))
            .map(|p| p.direction)
            == Some(PinDirection::Output)
    };
    let mut reads: HashMap<usize, Vec<(&str, usize)>> = HashMap::default();
    let mut driven_by: Vec<Option<&LibraryCell>> = vec![None; design.nets.len()];
    if late.is_some() {
        for (n, net) in design.nets.iter().enumerate() {
            for pin in &net.pins {
                match pin {
                    super::NetPin::Port(index) => {
                        if design.pins[*index].is_input {
                            driven_by[n] = port_entry(*index);
                        }
                    }
                    super::NetPin::Cell { component, pin } => {
                        if is_output(*component, pin) {
                            driven_by[n] = entry_of(*component);
                        } else {
                            reads.entry(*component).or_default().push((pin, n));
                        }
                    }
                }
            }
        }
    }

    // The net each cell drives, where nets were measured: a buffer
    // behind a pad is chosen again for what its own net weighs
    let mut drives: HashMap<usize, usize> = HashMap::default();
    if measured.is_some() {
        for (n, net) in design.nets.iter().enumerate() {
            for pin in &net.pins {
                if let super::NetPin::Cell { component, pin } = pin {
                    if is_output(*component, pin) {
                        drives.insert(*component, n);
                    }
                }
            }
        }
    }

    for (n, net) in design.nets.iter().enumerate() {
        if net.is_clock {
            continue;
        }
        // The driver (a cell's output or an input port), the cell pins that
        // read the net, and the output ports on it
        let mut driver: Option<(Option<usize>, (i64, i64))> = None;
        let mut driving_port: Option<usize> = None;
        let mut readers: Vec<Reader> = Vec::new();
        let mut ports: Vec<(i64, i64)> = Vec::new();
        for (index, (terminal, pin)) in terminals.nets[n].iter().zip(&net.pins).enumerate() {
            let at = terminals.position(design, terminal);
            match pin {
                super::NetPin::Port(index) => {
                    if design.pins[*index].is_input {
                        driver = Some((None, at));
                        driving_port = Some(*index);
                    } else {
                        ports.push(at);
                    }
                }
                super::NetPin::Cell { component, pin } => {
                    let c = &design.components[*component];
                    let direction = lef
                        .macros
                        .get(&c.cell)
                        .and_then(|m| m.pins.get(pin))
                        .map(|p| p.direction);
                    if direction == Some(PinDirection::Output) {
                        driver = Some((Some(*component), at));
                    } else {
                        let capacitance_ff = entry_of(*component)
                            .and_then(|e| e.drive.as_ref())
                            .and_then(|d| d.pin_capacitance_ff.get(pin))
                            .copied()
                            .unwrap_or(0.0);
                        readers.push(Reader {
                            component: *component,
                            pin: pin.clone(),
                            at,
                            capacitance_ff,
                            index,
                        });
                    }
                }
            }
        }
        let Some((driver, driver_at)) = driver else {
            continue;
        };
        if readers.is_empty() {
            continue;
        }
        // The net's wire as placed: no neighbour of whatever replaces it
        let all: Vec<(i64, i64)> = terminals.nets[n]
            .iter()
            .map(|t| terminals.position(design, t))
            .collect();
        let own = repairer.wires.footprint(&all);
        let load = repairer.load(Some(driver_at), &readers, &ports, &own);
        let driver_entry = driver.and_then(entry_of);
        let port_cell = driving_port.and_then(port_entry);
        let padded = driving_port.is_some_and(on_a_pad);
        let drive = match driver {
            Some(_) => driver_entry,
            None => port_cell,
        }
        .and_then(|entry| entry.drive.as_ref());
        let Some(drive) = drive else {
            continue;
        };
        if let (Some((late, below_ps)), Some(pin_slack)) = (late, part) {
            // Buffers for timing: the readers of a failing net that have
            // slack to spare go behind a buffer, off the driver's load
            let Some(slack) = late.get(n).copied().flatten().filter(|s| *s < below_ps) else {
                continue;
            };
            // A port loads what drives it only where a cell is named
            // for that or the port is on a pad: timing takes any other
            // port's edge as given
            let by = match driver {
                Some(_) => driver_entry,
                None if padded => port_cell,
                None => options.driving_cell.as_ref().and(port_cell),
            };
            let Some(by) = by else {
                continue;
            };
            let (Some(now), Some(per_ff)) = (
                delay_ps(by, load),
                delay_ps(by, 1.0).zip(delay_ps(by, 0.0)).map(|(a, b)| a - b),
            ) else {
                continue;
            };
            let spare = |reader: &Reader| {
                pin_slack
                    .get(n)
                    .and_then(|pins| pins.get(reader.index))
                    .copied()
                    .flatten()
                    .map_or(f64::INFINITY, |s| s - slack)
            };
            let input_ff = |buffer: &LibraryCell| {
                buffer
                    .drive
                    .as_ref()
                    .and_then(|drive| drive.pin_capacitance_ff.get(buffer.inputs.first()?))
                    .copied()
                    .unwrap_or(0.0)
            };
            let strongest_buffer = repairer.buffers.iter().map(|b| b.1).fold(0.0_f64, f64::max);
            // The readers with more to spare than their buffer takes:
            // the more readers a buffer has the longer it takes, so the
            // set is narrowed until it holds
            let mut need = repairer
                .buffers
                .iter()
                .filter_map(|(buffer, _)| delay_ps(buffer, 0.0))
                .fold(f64::INFINITY, f64::min)
                * PART_SPARE;
            let mut plan: Vec<(Vec<Reader>, (i64, i64), &LibraryCell)> = Vec::new();
            for _ in 0..8 {
                plan.clear();
                let (off, kept): (Vec<Reader>, Vec<Reader>) =
                    readers.iter().cloned().partition(|r| spare(r) > need);
                if off.is_empty() || kept.is_empty() {
                    break;
                }
                let mut groups = Vec::new();
                let whole = repairer.load(Some(driver_at), &off, &[], &own);
                if whole <= strongest_buffer {
                    groups.push(off);
                } else {
                    repairer.groups(off, strongest_buffer, false, &own, &mut groups);
                }
                let beside = groups.len() == 1;
                let mut slowest = 0.0_f64;
                for group in groups {
                    let at = if beside { driver_at } else { centre(&group) };
                    let group_load = repairer.load(Some(at), &group, &[], &own);
                    let Some(buffer) = repairer.fastest(Some(by), group_load) else {
                        plan.clear();
                        break;
                    };
                    slowest = slowest.max(delay_ps(buffer, group_load).unwrap_or(0.0));
                    plan.push((group, at, buffer));
                }
                if plan.is_empty() || slowest * PART_SPARE <= need {
                    break;
                }
                need = slowest * PART_SPARE;
                plan.clear();
            }
            // What the driver is left with: the readers kept, the
            // buffers' inputs and the wire among them
            let left_with = |plan: &[(Vec<Reader>, (i64, i64), &LibraryCell)]| {
                let mut left: Vec<Reader> = readers
                    .iter()
                    .filter(|r| {
                        !plan
                            .iter()
                            .any(|(group, _, _)| group.iter().any(|g| g.index == r.index))
                    })
                    .cloned()
                    .collect();
                left.extend(plan.iter().map(|(_, at, buffer)| Reader {
                    component: usize::MAX,
                    pin: String::new(),
                    at: *at,
                    capacitance_ff: input_ff(buffer),
                    index: usize::MAX,
                }));
                repairer.load(Some(driver_at), &left, &ports, &own)
            };
            let mut gain = match plan.is_empty() {
                true => 0.0,
                false => per_ff * (load - left_with(&plan)),
            };
            // A weak driver whose readers all wait for it: every reader
            // behind one buffer beside it, where the two together are
            // sooner into the load than the driver alone
            let all = repairer.load(Some(driver_at), &readers, &[], &own);
            let buffers = matches!(by.function, CellFunction::Buf | CellFunction::ClkBuf);
            if let Some(buffer) = repairer.fastest(Some(by), all).filter(|_| !buffers) {
                let whole = vec![(readers.clone(), driver_at, buffer)];
                let through = delay_ps(by, left_with(&whole)).zip(delay_ps(buffer, all));
                if let Some((first, second)) = through {
                    if now - first - second > gain {
                        gain = now - first - second;
                        plan = whole;
                    }
                }
            }
            if plan.is_empty() || gain <= SMALLEST_SPEED_GAIN * now {
                continue;
            }
            for (group, at, buffer) in plan {
                changes.push(Change::Buffer {
                    net: n,
                    cell: buffer.name.clone(),
                    at,
                    readers: group.iter().map(|r| (r.component, r.pin.clone())).collect(),
                    copy_of: None,
                });
                round.buffers += 1;
            }
            continue;
        }
        if let Some((late, below_ps)) = late {
            // Sizing for timing: only the driver of a net on a failing
            // path, and only for a cell through which the path is sooner
            let failing = |net: usize| {
                late.get(net)
                    .copied()
                    .flatten()
                    .is_some_and(|s| s < below_ps)
            };
            let (Some(component), Some(entry)) = (driver, driver_entry) else {
                continue;
            };
            let Some(now) = delay_ps(entry, load).filter(|_| failing(n)) else {
                continue;
            };
            let input_ff = |cell: &LibraryCell, pin: &str| {
                cell.drive
                    .as_ref()
                    .and_then(|d| d.pin_capacitance_ff.get(pin))
                    .copied()
                    .unwrap_or(0.0)
            };
            // What a cell's heavier inputs cost the failing paths that
            // come to them: the most over its inputs
            let cost = |other: &LibraryCell| -> f64 {
                reads
                    .get(&component)
                    .into_iter()
                    .flatten()
                    .filter(|(_, net)| failing(*net))
                    .map(|(pin, net)| {
                        let per_ff = driven_by[*net]
                            .and_then(|d| Some(delay_ps(d, 1.0)? - delay_ps(d, 0.0)?))
                            .unwrap_or(0.0);
                        per_ff * (input_ff(other, pin) - input_ff(entry, pin))
                    })
                    .fold(0.0, f64::max)
            };
            let faster = same_kind(library, entry)
                .filter(|other| repairer.placeable(other))
                .filter(|other| {
                    other
                        .drive
                        .as_ref()
                        .is_some_and(|drive| drive.load_limit_ff(slew_ps) >= load)
                })
                .filter_map(|other| Some((now - delay_ps(other, load)? - cost(other), other)))
                .filter(|(gain, _)| *gain > SMALLEST_SPEED_GAIN * now)
                .max_by(|a, b| {
                    let area = |c: &LibraryCell| c.area.unwrap_or(f64::MAX);
                    a.0.total_cmp(&b.0)
                        .then(area(b.1).total_cmp(&area(a.1)))
                        .then(b.1.name.cmp(&a.1.name))
                });
            if let Some((_, faster)) = faster {
                changes.push(Change::Resize {
                    component,
                    to: faster.name.clone(),
                });
                round.resized += 1;
            }
            continue;
        }
        // The transition the straight line is read at for this net: the
        // target, less what the net was measured slower than the line
        // (a port's declared edge is no measure of what drives the port:
        // its net is held to the line unless its wire alone is too much)
        let measure = measured.and_then(|measured| measured[n]);
        let slow = measure.is_some_and(|slew| slew.over(slew_ps));
        // A pad's net is weighed as the analysis weighs it, where it
        // has: on its routed wire, which a long way across the ring
        // can make far heavier than the wire as placed is taken to be.
        // What is estimated of the net here is then in proportion.
        let estimated = load;
        let load = match measure {
            Some(slew) if padded && slew.load_ff > 0.0 => slew.load_ff,
            _ => load,
        };
        let heavier = if estimated > 0.0 {
            load / estimated
        } else {
            1.0
        };
        let held_to = match measure {
            Some(slew) if slow || !slew.stated => slew_ps - (slew.slowest_ps - drive.slew_ps(load)),
            _ => slew_ps,
        };
        let limit = drive.load_limit_ff(held_to);
        // Of that, what is the driver's own (the edge at its input, its
        // load): the rest is the wire's, and goes with the wire
        let driver_held_to = match measure {
            Some(slew) if slow => slew_ps - (slew.driver_ps - drive.slew_ps(load)),
            _ => slew_ps,
        };
        if !slow && (load <= limit || limit <= 0.0) {
            continue;
        }
        round.overloaded.push(net.name.clone());

        // A stronger cell of the same function, the smallest that will do
        // and is no slower
        if let (Some(component), Some(entry)) = (driver, driver_entry) {
            let stronger = same_kind(library, entry)
                .filter(|other| repairer.placeable(other))
                .filter(|other| {
                    other
                        .drive
                        .as_ref()
                        .is_some_and(|drive| drive.load_limit_ff(held_to) >= load)
                })
                // And no slower into this load than the cell it would
                // replace: a cell with a second stage inside drives
                // more at a sharper edge, but later
                .filter(
                    |other| match (delay_ps(other, load), delay_ps(entry, load)) {
                        (Some(new), Some(old)) => new <= old,
                        _ => true,
                    },
                )
                .min_by(|a, b| {
                    let area = |c: &LibraryCell| c.area.unwrap_or(f64::MAX);
                    area(a).total_cmp(&area(b)).then(a.name.cmp(&b.name))
                });
            if let Some(stronger) = stronger {
                changes.push(Change::Resize {
                    component,
                    to: stronger.name.clone(),
                });
                round.resized += 1;
                continue;
            }
        }

        // A pad's net. The wire from the pad to the core is on the pad
        // whatever is done among the readers, and it is often most of
        // what the pad drives: one buffer where that wire enters the
        // core takes all the rest off the pad. Its own net is repaired
        // like any other in the next round. Where that leaves the pad
        // little lighter (the wire to the core is the load) nothing is
        // done.
        if padded {
            let (x0, y0, x1, y1) = design.core();
            let at = (driver_at.0.clamp(x0, x1), driver_at.1.clamp(y0, y1));
            let behind = repairer.load(Some(at), &readers, &ports, &own);
            let wire = heavier
                * repairer
                    .wires
                    .estimate(&[driver_at, at], Some(&own))
                    .capacitance_ff;
            let input_ff = |buffer: &LibraryCell| {
                buffer
                    .drive
                    .as_ref()
                    .and_then(|drive| drive.pin_capacitance_ff.get(buffer.inputs.first()?))
                    .copied()
                    .unwrap_or(0.0)
            };
            // The buffers that drive what is behind them in time, or
            // the strongest where none does
            let mut able: Vec<&LibraryCell> = repairer
                .buffers
                .iter()
                .filter(|(_, most)| *most >= behind)
                .map(|(entry, _)| *entry)
                .collect();
            if able.is_empty() {
                able.extend(
                    repairer
                        .buffers
                        .iter()
                        .max_by(|a, b| a.1.total_cmp(&b.1))
                        .map(|(entry, _)| *entry),
                );
            }
            // The one through which the readers are reached soonest: of
            // those whose pin the pad drives within its limit at the
            // end of that wire, or of them all where the wire leaves
            // room for none (the pad is over its limit then whatever
            // stands there, and a light pin on a slow cell is no
            // repair of that). Smallest first: the first of equals is
            // the smallest.
            let per_ff = port_cell
                .and_then(|pad| Some(delay_ps(pad, 1.0)? - delay_ps(pad, 0.0)?))
                .unwrap_or(0.0);
            let late = |buffer: &LibraryCell| {
                per_ff * input_ff(buffer) + delay_ps(buffer, behind).unwrap_or(0.0)
            };
            let within: Vec<&LibraryCell> = able
                .iter()
                .copied()
                .filter(|buffer| wire + input_ff(buffer) <= limit)
                .collect();
            let buffer = if within.is_empty() { &able } else { &within }
                .iter()
                .copied()
                .reduce(|soonest, buffer| {
                    if late(buffer) < late(soonest) - 1e-9 {
                        buffer
                    } else {
                        soonest
                    }
                });
            // A net whose one reader is a buffer has had its repair, or
            // is as if it had: only a shorter wire to a buffer at the
            // core's edge is a gain on it, not a lighter pin on one
            // more buffer in the row. Shorter by the way itself: two
            // estimates of nearly the same wire differ by more than a
            // buffer's pin weighs (one ends at the core's edge, the
            // other among the cells' own wires).
            let lone_buffer = match &readers[..] {
                [only] => entry_of(only.component).is_some_and(|entry| {
                    entry.inputs.len() == 1
                        && matches!(entry.function, CellFunction::Buf | CellFunction::ClkBuf)
                }),
                _ => false,
            };
            let way =
                |to: (i64, i64)| ((to.0 - driver_at.0).abs() + (to.1 - driver_at.1).abs()) as f64;
            let gains = |buffer: &LibraryCell| {
                let (left, now) = if lone_buffer {
                    (way(at), way(readers[0].at))
                } else {
                    (wire + input_ff(buffer), load)
                };
                left < now * (1.0 - SMALLEST_PAD_GAIN)
            };
            // A buffer at the core's edge already, and its pin is what
            // puts the pad over its limit: a buffer of the same kind
            // with a lighter pin that still drives what is behind it
            // in time, the soonest of those
            if lone_buffer && !buffer.is_some_and(gains) {
                let only = &readers[0];
                let behind = measured
                    .zip(drives.get(&only.component))
                    .and_then(|(measured, net)| measured[*net])
                    .map(|slew| slew.load_ff);
                let lighter = entry_of(only.component)
                    .zip(behind)
                    .and_then(|(now, behind)| {
                        let stays = load - only.capacitance_ff;
                        same_kind(library, now)
                            .filter(|other| repairer.placeable(other))
                            .filter(|other| {
                                repairer.limit(other).is_some_and(|most| most >= behind)
                            })
                            .filter(|other| stays + input_ff(other) <= limit)
                            .min_by(|a, b| {
                                let late = |c: &LibraryCell| {
                                    per_ff * input_ff(c) + delay_ps(c, behind).unwrap_or(0.0)
                                };
                                let area = |c: &LibraryCell| c.area.unwrap_or(f64::MAX);
                                late(a)
                                    .total_cmp(&late(b))
                                    .then(area(a).total_cmp(&area(b)))
                                    .then(a.name.cmp(&b.name))
                            })
                    });
                match lighter {
                    Some(lighter) if load > limit => {
                        changes.push(Change::Resize {
                            component: only.component,
                            to: lighter.name.clone(),
                        });
                        round.resized += 1;
                    }
                    _ => round.stuck.push(net.name.clone()),
                }
                continue;
            }
            match buffer {
                Some(buffer) if gains(buffer) => {
                    changes.push(Change::Buffer {
                        net: n,
                        cell: buffer.name.clone(),
                        at,
                        readers: readers
                            .iter()
                            .map(|r| (r.component, r.pin.clone()))
                            .collect(),
                        copy_of: None,
                    });
                    round.buffers += 1;
                }
                _ => round.stuck.push(net.name.clone()),
            }
            continue;
        }

        // Buffers: groups of readers, each within what the strongest
        // buffer drives, each behind the buffer that reaches it soonest
        if repairer.buffers.is_empty() {
            round.stuck.push(net.name.clone());
            continue;
        }
        // The readers of a net measured slow are parted even where one
        // buffer would do by the line: the same load behind one more
        // cell is no faster. What the new nets come to is measured in
        // the next round
        let strongest_buffer = repairer.buffers.iter().map(|b| b.1).fold(0.0_f64, f64::max);
        // A buffer or an inverter measured slow is not given more cells
        // behind it, which the path through it would be longer by: a
        // copy of it beside it, reading what it reads, takes the readers
        // far from it
        let copied = driver.zip(driver_entry).filter(|(_, entry)| {
            slow && entry.inputs.len() == 1
                && entry.outputs.len() == 1
                && matches!(entry.function, CellFunction::Buf | CellFunction::Inv)
        });
        let mut groups = Vec::new();
        let mut planned: Vec<Change> = Vec::new();
        if let Some((component, entry)) = copied {
            repairer.groups(
                readers.clone(),
                drive.load_limit_ff(driver_held_to),
                true,
                &own,
                &mut groups,
            );
            // The driver keeps the group nearest it
            let far = |group: &Vec<Reader>| {
                let at = centre(group);
                (at.0 - driver_at.0).abs() + (at.1 - driver_at.1).abs()
            };
            if let Some(kept) = (0..groups.len()).min_by_key(|&k| (far(&groups[k]), k)) {
                groups.remove(kept);
            }
            for group in groups.drain(..) {
                planned.push(Change::Buffer {
                    net: n,
                    cell: entry.name.clone(),
                    at: centre(&group),
                    readers: group.iter().map(|r| (r.component, r.pin.clone())).collect(),
                    copy_of: Some(component),
                });
            }
        } else {
            repairer.groups(readers.clone(), strongest_buffer, slow, &own, &mut groups);
        }
        for group in groups {
            let mut at = centre(&group);
            if group.len() == 1 {
                // One reader far away: a buffer halfway shares the wire
                let wire = repairer
                    .wires
                    .estimate(&[driver_at, group[0].at], Some(&own))
                    .capacitance_ff;
                if readers.len() > 1 || wire < group[0].capacitance_ff {
                    // Among several readers a lone one is driven directly;
                    // a lone heavy pin no buffer helps
                    continue;
                }
                at = (
                    (group[0].at.0 + driver_at.0) / 2,
                    (group[0].at.1 + driver_at.1) / 2,
                );
            }
            let group_load = repairer.load(Some(at), &group, &[], &own);
            let buffer = repairer
                .fastest(driver_entry.or(port_cell), group_load)
                .or(repairer
                    .buffers
                    .iter()
                    .max_by(|a, b| a.1.total_cmp(&b.1))
                    .map(|(entry, _)| *entry))
                .expect("the library has a buffer");
            planned.push(Change::Buffer {
                net: n,
                cell: buffer.name.clone(),
                at,
                readers: group.iter().map(|r| (r.component, r.pin.clone())).collect(),
                copy_of: None,
            });
        }
        // Buffers must lighten the driver's load, or they are no repair:
        // every reader behind its own buffer only moves the problem
        let buffered: usize = planned
            .iter()
            .map(|c| match c {
                Change::Buffer { readers, .. } => readers.len(),
                Change::Resize { .. } => 0,
            })
            .sum();
        let single = readers.len() == 1;
        if planned.is_empty() || (!single && planned.len() >= buffered) {
            round.stuck.push(net.name.clone());
            continue;
        }
        round.buffers += planned.len();
        if copied.is_some() {
            round.copies += planned.len();
        }
        changes.extend(planned);
    }

    // Make the changes
    let library_name = netlist.library_name.clone();
    let mut names: std::collections::HashSet<String> =
        netlist.nets.iter().map(|n| n.name.clone()).collect();
    for change in changes {
        match change {
            Change::Resize { component, to } => {
                let cell = &mut netlist.cells[component];
                cell.cell_type = to;
            }
            Change::Buffer {
                net,
                cell,
                at,
                readers,
                copy_of,
            } => {
                let source = view.net_ids[net];
                let base = netlist.nets[source.0 as usize].name.clone();
                // A copy reads what its original reads
                let (reads, suffix) = match copy_of {
                    Some(component) => (netlist.cells[component].inputs.clone(), "copy"),
                    None => (vec![source], "buf"),
                };
                let mut k = 0;
                let name = loop {
                    let name = format!("{base}_{suffix}{k}");
                    if names.insert(name.clone()) {
                        break name;
                    }
                    k += 1;
                };
                let output = netlist.add_net(GateNet::new(GateNetId(0), name.clone()));
                let entry = library
                    .get_cell(&cell)
                    .expect("the buffer is in the library");
                let mut buffer = Cell::new_comb(
                    CellId(0),
                    cell.clone(),
                    library_name.clone(),
                    entry.fit,
                    format!("{name}.driver"),
                    reads,
                    vec![output],
                );
                buffer.function = Some(entry.function.clone());
                let id = netlist.add_cell(buffer);
                for (component, pin) in readers {
                    let reader = &mut netlist.cells[component];
                    let Some(reader_entry) = library.get_cell(&reader.cell_type) else {
                        continue;
                    };
                    let pins = reader_entry.pins.as_ref();
                    if let Some(slot) = reader_entry.inputs.iter().position(|p| *p == pin) {
                        if reader.inputs.get(slot) == Some(&source) {
                            reader.inputs[slot] = output;
                        }
                    } else if pins.and_then(|p| p.reset.as_deref()) == Some(pin.as_str())
                        && reader.reset == Some(source)
                    {
                        reader.reset = Some(output);
                    }
                }
                let lef_cell = &lef.macros[entry.physical_name()];
                let (w, h) = (
                    design.to_dbu(lef_cell.width),
                    design.to_dbu(lef_cell.height),
                );
                round.hints.insert(
                    instance_name(&netlist.cells[id.0 as usize]),
                    (at.0 - w / 2, at.1 - h / 2),
                );
            }
        }
    }
    if round.changed() {
        netlist.rebuild_net_connectivity();
    }
    Ok(round)
}
