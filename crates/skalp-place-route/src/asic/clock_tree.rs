//! Clock trees: bringing a clock to every flip-flop at about the same time
//!
//! Synthesis leaves a clock as one net from its source to every flip-flop
//! it clocks. No cell drives hundreds of clock pins and the wire between
//! them with a clean edge, so once the flip-flops have places the net is
//! made a tree of buffers. What matters about the tree is less how late
//! the clock arrives than how evenly: a flip-flop that sees the edge later
//! than the one that sends it data loses that much of its hold time, one
//! that sees it earlier that much of its setup time.
//!
//! The tree here is even by construction, level by level from the
//! flip-flops up:
//!
//! - the pins to drive are split into groups by where they are: the box
//!   around them is cut at its middle pin across its longer side, and each
//!   half again, to the same depth everywhere, so that the groups hold the
//!   same number of pins (to within one) and cover areas of like size.
//!   The depth is the least at which the strongest buffer brings the
//!   clock to every pin of every group within the slew target: its edge
//!   on the group's pins and wire, from its own tables, followed through
//!   the wire to each pin as timing analysis follows it at its latest
//!   (see [`super::repair`] for the target, [`super::wires`] for the
//!   edge and the wire);
//! - each group gets a buffer at its middle, the same cell for the whole
//!   level: the smallest that does the same for every group;
//! - the buffers are the pins of the next level up, until what is left
//!   loads the clock's source no more than it drives. A clock that comes
//!   in at a port is given a single buffer to drive: what is outside the
//!   design then sees one pin, and the tree is the design's own.
//!
//! A buffer's edge depends on the edge that comes into it, and that is
//! the level above's to settle, which is built later. A level is
//! therefore first built on a usual transition coming in. With the
//! whole tree there, what each level brings to the next is worked out
//! from the source down (a port's edge as timing analysis takes it: a
//! clean step, its stated transition, or its driving cell's), and the
//! tree is built again on those, until it is built on what it brings
//! itself. Each buffer below the top level then leaves the middle of
//! its pins for the side of them that faces the buffer above, as far as
//! it still drives its pins within the target: the wire from above is
//! shorter for it, and the clock earlier.
//!
//! Every flip-flop is then behind the same number of buffers of the same
//! kinds, each driving about the same load over about the same distance.
//! The buffers keep their places from then on: refining the placement
//! for shorter wires does not move them (see [`super::detail::refine`]),
//! so that what the tree was built to bring to the flip-flops
//! ([`Tree::built_to_ps`]) is what timing analysis finds there.
//! What unevenness is left (groups are not identical, and the legal
//! places of the buffers are not exactly their middles) is measured, not
//! assumed: timing analysis follows the clock through the tree as built
//! ([`super::timing::TimingOptions::propagated`]) and reports when the
//! edge reaches the first and the last flip-flop.
//!
//! A tree is built on the wires its groups are estimated to take. Once
//! the wires are drawn it is measured on them, and a net of it that is
//! slower there than the tree was built to is mended with the tree's
//! shape and evenness kept (see [`mend`]).
//!
//! Buffers come from the library's clock buffers
//! ([`CellFunction::ClkBuf`]: cells a PDK keeps for clocks, with rising
//! and falling delays alike), or from its ordinary buffers when it names
//! none. Like repair, this changes the netlist and says where the new
//! cells belong; the caller places them.
//!
//! Not done: trimming the remaining skew with wire or delay cells,
//! gated clocks as their own subtrees, and useful skew.

use super::design::{Design, NetPin, Terminals};
use super::lef::{Lef, PinDirection};
use super::timing::NetSlew;
use super::wires::{
    pi_load, ways, ExtractionRules, Footprint, Source, Swing, Transition, WireModel,
};
use super::Result;
use crate::collections::HashMap;
use skalp_lir::gate_netlist::{Cell, CellId, GateNet, GateNetId, GateNetlist};
use skalp_lir::pdk_netlist::{instance_name, PhysicalNetlist, PortDrive};
use skalp_lir::tech_library::{CellFunction, LibraryCell, TechLibrary};

/// One clock's tree
#[derive(Debug, Clone, Default, PartialEq)]
pub struct Tree {
    /// The clock net, as the netlist names it
    pub net: String,
    /// Pins the clock is brought to
    pub sinks: usize,
    /// Per level, from the flip-flops up: the buffer cell and how many
    pub levels: Vec<(String, usize)>,
    /// Whether what the source is left to drive is still more than it
    /// drives within the slew target (no buffer in the library is strong
    /// enough to reduce it further)
    pub overloaded: bool,
    /// The slowest transition the tree was built to bring to a pin of
    /// the clock's own (its lowest level's estimate, with every level
    /// above bringing it what it was built to), in picoseconds: what
    /// timing analysis then finds on the tree as placed, to a few parts
    /// in a hundred
    pub built_to_ps: f64,
}

impl Tree {
    pub fn buffers(&self) -> usize {
        self.levels.iter().map(|(_, count)| count).sum()
    }
}

/// What building the clock trees did
#[derive(Debug, Clone, Default)]
pub struct ClockTrees {
    /// The clocks that got buffers
    pub trees: Vec<Tree>,
    /// Where each new buffer belongs: instance name to the lower left
    /// corner wanted, in database units
    pub hints: HashMap<String, (i64, i64)>,
    /// The nets of the trees, the clocks' own included
    pub nets: Vec<GateNetId>,
}

impl ClockTrees {
    pub fn buffers(&self) -> usize {
        self.trees.iter().map(Tree::buffers).sum()
    }
}

/// Something the clock is brought to: a cell's pin, or a buffer of the
/// level below
#[derive(Clone)]
struct Load {
    at: (i64, i64),
    capacitance_ff: f64,
    what: What,
}

#[derive(Clone)]
enum What {
    Pin { component: usize, pin: String },
    Buffer(usize),
}

/// A buffer to add: its cell, where, and what it drives
struct Planned {
    cell: String,
    at: (i64, i64),
    drives: Vec<What>,
}

struct Builder<'a> {
    wires: WireModel<'a>,
    /// The clock net's wire as placed, which the tree replaces
    own: Footprint,
    /// How the library states a transition time
    swing: Swing,
    /// A cell's edge on a net, as timing analysis takes it
    source: Source,
    /// The slowest transition a clock pin may see, in picoseconds
    slew_ps: f64,
}

impl Builder<'_> {
    /// Load of a group and the wire that joins it to `from`
    fn load(&self, from: (i64, i64), group: &[Load]) -> f64 {
        let mut points = vec![from];
        points.extend(group.iter().map(|l| l.at));
        group.iter().map(|l| l.capacitance_ff).sum::<f64>()
            + self.wires.estimate(&points, Some(&self.own)).capacitance_ff
    }

    /// The slowest transition a pin of a group sees when `cell` at `from`
    /// drives the group, in picoseconds, as timing analysis will find it
    /// at its latest: the cell's edge on the net as it sees it
    /// ([`Source::latest_into`], from the cell's own tables for a clock
    /// that comes in with a usual transition, within the limit), followed through the
    /// wire to each pin ([`super::wires::Transition::through`]). A cell
    /// without tables is taken by its drive's straight line, as a ramp
    /// behind a resistor.
    fn slew_at_pins(
        &self,
        cell: &LibraryCell,
        from: (i64, i64),
        group: &[Load],
        coming_in: Option<f64>,
    ) -> f64 {
        let Some(drive) = cell.drive.as_ref() else {
            return f64::INFINITY;
        };
        let mut points = vec![from];
        points.extend(group.iter().map(|l| l.at));
        let mut pins = vec![0.0];
        pins.extend(group.iter().map(|l| l.capacitance_ff));
        let branches = self.wires.branches(&points, Some(&self.own));
        let seen = pi_load(&branches, &pins);
        let ways = ways(&branches, &pins);
        // The capacitance the net is to a cell with the transition
        // `slew_at`: what takes the charge between the thresholds
        let charged = |slew_at: &dyn Fn(f64) -> f64| {
            let mut at_ff = seen.total_ff;
            if seen.far_ff > 0.0 && seen.ohm > 0.0 {
                for _ in 0..32 {
                    let next = seen.charged_ff(
                        self.swing.ramp(slew_at(at_ff)),
                        self.swing.lower,
                        self.swing.upper,
                    );
                    let settled = (next - at_ff).abs() <= 1e-6 * seen.total_ff;
                    at_ff = next;
                    if settled {
                        break;
                    }
                }
            }
            at_ff
        };
        let slowest = |mut edge: Transition| {
            let at_pin = edge.slew_ps;
            ways.iter()
                .map(|way| edge.through(*way, self.swing).1)
                .fold(at_pin, f64::max)
        };
        // From the cell's tables, for the transition the clock comes
        // into the cell with. That is the level above's to settle, and
        // while that is not built it is taken as a usual one: the
        // middle one the table is given for, and no slower than the
        // tree is built to bring to any pin, this cell's own included.
        let mut worst: Option<f64> = None;
        for arc in cell.tables.iter().flat_map(|tables| &tables.delays) {
            for (slew, delay) in [
                (&arc.rise_transition, &arc.cell_rise),
                (&arc.fall_transition, &arc.cell_fall),
            ] {
                let Some(slew) = slew else {
                    continue;
                };
                let coming_in = coming_in.unwrap_or_else(|| {
                    slew.slew_ps
                        .get(slew.slew_ps.len() / 2)
                        .copied()
                        .unwrap_or(0.0)
                        .min(self.slew_ps)
                });
                let slew_at = |load_ff: f64| slew.at(coming_in, load_ff);
                let at_ff = charged(&slew_at);
                let edge = match delay {
                    Some(delay) => self.source.latest_into(
                        &seen,
                        at_ff,
                        slew_at,
                        |load_ff| delay.at(coming_in, load_ff),
                        super::timing::alone(slew, delay),
                    ),
                    None => self
                        .source
                        .edge_into(&seen, at_ff, slew_at, None::<fn(f64) -> f64>),
                };
                let found = slowest(edge);
                worst = Some(worst.map_or(found, |worst| worst.max(found)));
            }
        }
        worst.unwrap_or_else(|| {
            let slew_at = |load_ff: f64| drive.slew_ps(load_ff);
            let at_ff = charged(&slew_at);
            slowest(
                self.source
                    .edge_into(&seen, at_ff, slew_at, None::<fn(f64) -> f64>),
            )
        })
    }

    /// The slowest transition a pin of a group sees when an edge that
    /// takes `slew_ps` at `from`, whatever it drives, is followed through
    /// the wire to each pin: what an input port brings that is a clean
    /// step or states its transition
    fn ramp_at_pins(&self, slew_ps: f64, from: (i64, i64), group: &[Load]) -> f64 {
        let mut points = vec![from];
        points.extend(group.iter().map(|l| l.at));
        let mut pins = vec![0.0];
        pins.extend(group.iter().map(|l| l.capacitance_ff));
        let branches = self.wires.branches(&points, Some(&self.own));
        ways(&branches, &pins)
            .iter()
            .map(|way| Transition::straight(slew_ps).through(*way, self.swing).1)
            .fold(slew_ps, f64::max)
    }

    /// Whether `cell` at `from` brings the clock to every pin of a group
    /// within the slew target, with a load its library allows
    fn drives(
        &self,
        cell: &LibraryCell,
        from: (i64, i64),
        group: &[Load],
        coming_in: Option<f64>,
    ) -> bool {
        let limit = cell
            .drive
            .as_ref()
            .and_then(|drive| drive.max_capacitance_ff)
            .unwrap_or(f64::INFINITY);
        self.load(from, group) <= limit
            && self.slew_at_pins(cell, from, group, coming_in) <= self.slew_ps
    }

    /// The loads in `2^depth` groups by where they are
    fn split(mut loads: Vec<Load>, depth: usize, out: &mut Vec<Vec<Load>>) {
        if depth == 0 || loads.len() <= 1 {
            if !loads.is_empty() {
                out.push(loads);
            }
            return;
        }
        let (x0, x1, y0, y1) = loads.iter().fold(
            (i64::MAX, i64::MIN, i64::MAX, i64::MIN),
            |(x0, x1, y0, y1), l| {
                (
                    x0.min(l.at.0),
                    x1.max(l.at.0),
                    y0.min(l.at.1),
                    y1.max(l.at.1),
                )
            },
        );
        let key = |l: &Load| match &l.what {
            What::Pin { component, .. } => (0, *component),
            What::Buffer(index) => (1, *index),
        };
        if x1 - x0 >= y1 - y0 {
            loads.sort_by_key(|l| (l.at.0, l.at.1, key(l)));
        } else {
            loads.sort_by_key(|l| (l.at.1, l.at.0, key(l)));
        }
        let upper = loads.split_off(loads.len() / 2);
        Self::split(loads, depth - 1, out);
        Self::split(upper, depth - 1, out);
    }

    /// The loads in the fewest even groups that the buffer `cell` at
    /// each group's middle drives within the slew target. Groups of one
    /// pin are as far as splitting goes.
    fn groups(&self, loads: &[Load], cell: &LibraryCell, coming_in: Option<f64>) -> Vec<Vec<Load>> {
        let mut depth = 0;
        loop {
            let mut groups = Vec::new();
            Self::split(loads.to_vec(), depth, &mut groups);
            let fits = groups.iter().all(|group| {
                group.len() == 1 || self.drives(cell, middle(group), group, coming_in)
            });
            if fits {
                return groups;
            }
            depth += 1;
        }
    }
}

/// What a tree is built to next when it was built to `aim_ps`, its
/// lowest level was estimated to bring `built_to_ps` to the pins (0 when
/// there is no estimate), and timing analysis measured `measured_ps`
/// there, over the limit `limit_ps`: tighter, by as much as it was over,
/// than what it was built to bring. That may be well within its aim, and
/// an aim the same tree still meets would build the same tree again.
pub(super) fn tighter_aim(aim_ps: f64, built_to_ps: f64, limit_ps: f64, measured_ps: f64) -> f64 {
    let built_to = if built_to_ps > 0.0 {
        aim_ps.min(built_to_ps)
    } else {
        aim_ps
    };
    built_to * limit_ps / measured_ps
}

/// How often a tree is built again on the transitions its own levels
/// bring to one another
const TREE_ROUNDS: usize = 8;

/// The middle of a group
fn middle(group: &[Load]) -> (i64, i64) {
    let n = group.len().max(1) as i64;
    (
        group.iter().map(|l| l.at.0).sum::<i64>() / n,
        group.iter().map(|l| l.at.1).sum::<i64>() / n,
    )
}

/// The buffers clock trees are built from, smallest first, with what each
/// drives within the slew target: the library's clock buffers, or its
/// ordinary ones when it has none
fn tree_buffers<'a>(
    library: &'a TechLibrary,
    design: &Design,
    lef: &Lef,
    slew_ps: f64,
) -> Vec<(&'a LibraryCell, f64)> {
    let site = design.rows.first().map(|r| r.site.as_str());
    let of = |function: CellFunction| -> Vec<(&'a LibraryCell, f64)> {
        let mut buffers: Vec<(&LibraryCell, f64)> = library
            .find_cells_by_function(&function)
            .into_iter()
            .filter(|entry| entry.inputs.len() == 1 && entry.outputs.len() == 1)
            .filter(|entry| {
                lef.macros
                    .get(entry.physical_name())
                    .is_some_and(|m| m.site.as_deref() == site)
            })
            .filter_map(|entry| Some((entry, entry.drive.as_ref()?.load_limit_ff(slew_ps))))
            .filter(|(_, limit)| *limit > 0.0)
            .collect();
        buffers.sort_by(|a, b| {
            let area = |c: &LibraryCell| c.area.unwrap_or(f64::MAX);
            area(a.0)
                .total_cmp(&area(b.0))
                .then(a.0.name.cmp(&b.0.name))
        });
        buffers
    };
    let clock = of(CellFunction::ClkBuf);
    if clock.is_empty() {
        of(CellFunction::Buf)
    } else {
        clock
    }
}

/// Join the pin of a cell that reads net `from` to net `to` instead
fn join(
    netlist: &mut GateNetlist,
    library: &TechLibrary,
    component: usize,
    pin: &str,
    from: GateNetId,
    to: GateNetId,
) {
    let reader = &mut netlist.cells[component];
    let Some(entry) = library.get_cell(&reader.cell_type) else {
        return;
    };
    let pins = entry.pins.as_ref();
    if let Some(slot) = entry.inputs.iter().position(|p| p == pin) {
        if reader.inputs.get(slot) == Some(&from) {
            reader.inputs[slot] = to;
        }
    } else if pins.and_then(|p| p.clock.as_deref()) == Some(pin) && reader.clock == Some(from) {
        reader.clock = Some(to);
    } else if pins.and_then(|p| p.reset.as_deref()) == Some(pin) && reader.reset == Some(from) {
        reader.reset = Some(to);
    }
}

/// Build the tree of every clock net of a placed design. `view` is the
/// netlist as the design was built from it; `slew_ps` the slowest
/// transition a clock net may have. The netlist is changed; the design is
/// not (see [`ClockTrees::hints`]). `aims` names clock nets to be built to
/// a tighter transition than `slew_ps`: the caller's, when a tree as
/// placed and timed came out slower than it was built to. `ports` says
/// what drives the input ports that are not a clean step, by their nets.
#[allow(clippy::too_many_arguments)]
pub fn build(
    netlist: &mut GateNetlist,
    library: &TechLibrary,
    view: &PhysicalNetlist,
    design: &Design,
    lef: &Lef,
    slew_ps: f64,
    aims: &HashMap<String, f64>,
    ports: &HashMap<GateNetId, PortDrive>,
    rules: Option<&ExtractionRules>,
) -> Result<ClockTrees> {
    let terminals = Terminals::of(design, lef);
    let limit_ps = slew_ps;
    let swing = Swing::of(library);
    let mut built = ClockTrees::default();
    let mut names: std::collections::HashSet<String> =
        netlist.nets.iter().map(|n| n.name.clone()).collect();
    let library_name = netlist.library_name.clone();

    for (n, net) in design.nets.iter().enumerate() {
        if !net.is_clock {
            continue;
        }
        let slew_ps = aims.get(&net.name).copied().unwrap_or(limit_ps);
        let buffers = tree_buffers(library, design, lef, slew_ps);
        // The buffer that drives the most within the target decides how
        // far the pins are split
        let strongest = buffers
            .iter()
            .max_by(|a, b| a.1.total_cmp(&b.1))
            .map(|(cell, _)| *cell);
        // The source (a cell's output or an input port) and the pins the
        // clock is brought to
        let mut source: Option<(Option<usize>, (i64, i64))> = None;
        let mut sinks: Vec<Load> = Vec::new();
        for (terminal, pin) in terminals.nets[n].iter().zip(&net.pins) {
            let at = terminals.position(design, terminal);
            match pin {
                NetPin::Port(index) => {
                    if design.pins[*index].is_input {
                        source = Some((None, at));
                    }
                }
                NetPin::Cell { component, pin } => {
                    let c = &design.components[*component];
                    let direction = lef
                        .macros
                        .get(&c.cell)
                        .and_then(|m| m.pins.get(pin))
                        .map(|p| p.direction);
                    if direction == Some(PinDirection::Output) {
                        source = Some((Some(*component), at));
                    } else {
                        let capacitance_ff = netlist
                            .cells
                            .get(*component)
                            .and_then(|cell| library.get_cell(&cell.cell_type))
                            .and_then(|e| e.drive.as_ref())
                            .and_then(|d| d.pin_capacitance_ff.get(pin))
                            .copied()
                            .unwrap_or(0.0);
                        sinks.push(Load {
                            at,
                            capacitance_ff,
                            what: What::Pin {
                                component: *component,
                                pin: pin.clone(),
                            },
                        });
                    }
                }
            }
        }
        let Some((source, source_at)) = source else {
            continue;
        };
        if sinks.is_empty() {
            continue;
        }
        built.nets.push(view.net_ids[n]);
        // What the source drives within the slew target. What drives a
        // port is not the design's to know: a port is given one pin to
        // drive and no more, so that the tree behind it is the design's
        // own whatever is outside.
        let source_drive = match source {
            Some(component) => {
                let entry = netlist
                    .cells
                    .get(component)
                    .and_then(|cell| library.get_cell(&cell.cell_type))
                    .filter(|entry| entry.drive.is_some());
                match entry {
                    Some(entry) => Some(entry),
                    None => continue,
                }
            }
            None => None,
        };
        let source_drives = |builder: &Builder, level: &[Load]| match source_drive {
            Some(entry) => builder.drives(entry, source_at, level, None),
            None => level.len() == 1,
        };
        let all: Vec<(i64, i64)> = terminals.nets[n]
            .iter()
            .map(|t| terminals.position(design, t))
            .collect();
        let wires = WireModel::new(design, lef, &terminals, rules)?;
        let builder = Builder {
            own: wires.footprint(&all),
            wires,
            swing,
            source: Source::new(swing),
            slew_ps,
        };

        // A level is built before the one above it, on a usual
        // transition coming into its buffers. With the whole tree there,
        // what each level brings to the one below is worked out from the
        // source down, and the tree built again on those, until it is
        // built on what it brings itself.
        let mut coming: Vec<Option<f64>> = Vec::new();
        let mut rounds = 0;
        let (tree, planned) = loop {
            let mut tree = Tree {
                net: net.name.clone(),
                sinks: sinks.len(),
                ..Default::default()
            };
            let mut planned: Vec<Planned> = Vec::new();
            let mut level = sinks.clone();
            let mut shape: Vec<Vec<(&LibraryCell, usize, Vec<Load>)>> = Vec::new();
            loop {
                if source_drives(&builder, &level) {
                    break;
                }
                let Some(strongest) = strongest else {
                    tree.overloaded = true;
                    break;
                };
                let into = coming.get(tree.levels.len()).copied().flatten();
                let groups = builder.groups(&level, strongest, into);
                if groups.len() >= level.len() && level.len() > 1 {
                    // A buffer for every pin moves the load without
                    // lightening it: no buffer here drives these pins
                    tree.overloaded = true;
                    break;
                }
                // The smallest buffer that drives every group of the level
                let (cell, _) = buffers
                    .iter()
                    .find(|(cell, _)| {
                        cell.drive.is_some()
                            && groups
                                .iter()
                                .all(|group| builder.drives(cell, middle(group), group, into))
                    })
                    .or(buffers.iter().max_by(|a, b| a.1.total_cmp(&b.1)))
                    .expect("there are buffers");
                let input_ff = cell
                    .drive
                    .as_ref()
                    .and_then(|d| d.pin_capacitance_ff.get(&cell.inputs[0]))
                    .copied()
                    .unwrap_or(0.0);
                shape.push(
                    groups
                        .iter()
                        .enumerate()
                        .map(|(k, group)| (*cell, planned.len() + k, group.clone()))
                        .collect(),
                );
                let single = groups.len() == 1;
                let mut above = Vec::with_capacity(groups.len());
                for group in groups {
                    let at = middle(&group);
                    above.push(Load {
                        at,
                        capacitance_ff: input_ff,
                        what: What::Buffer(planned.len()),
                    });
                    planned.push(Planned {
                        cell: cell.name.clone(),
                        at,
                        drives: group.into_iter().map(|l| l.what).collect(),
                    });
                }
                tree.levels.push((cell.name.clone(), above.len()));
                level = above;
                if single {
                    // One buffer for everything: the source drives that, or
                    // nothing more can be done for it
                    tree.overloaded = !source_drives(&builder, &level);
                    break;
                }
            }
            // What comes into each level's buffers, from the source
            // down: a cell of the design (what comes into that is not
            // followed further), or a port with what is said to drive
            // it, as timing analysis takes it
            let mut into = if shape.is_empty() {
                None
            } else if let Some(entry) = source_drive {
                Some(builder.slew_at_pins(entry, source_at, &level, None))
            } else {
                Some(match ports.get(&view.net_ids[n]) {
                    None | Some(PortDrive::Ideal) => builder.ramp_at_pins(0.0, source_at, &level),
                    Some(PortDrive::Transition(picoseconds)) => {
                        builder.ramp_at_pins(*picoseconds, source_at, &level)
                    }
                    // The cell outside is itself driven by a clean step
                    Some(PortDrive::Cell(name)) => match library.get_cell(name) {
                        Some(entry) => builder.slew_at_pins(entry, source_at, &level, Some(0.0)),
                        None => builder.ramp_at_pins(0.0, source_at, &level),
                    },
                })
            };
            // Where the buffers are. A level is built with each buffer
            // in the middle of what it drives. The wire from the buffer
            // above is shorter with the buffer on the side of its pins
            // that faces it, and no longer to its own pins as the box
            // around them counts it: from the top level down, each
            // buffer goes as far that way as it still drives its pins
            // within the limit. (The buffers below it are still in
            // their middles then, and what comes into it is what the
            // level above brings to buffers in theirs: both are no
            // better than what the tree ends with.) The buffers of the
            // top level stay in their middles: nothing but the source
            // would hold them back, and the clock would reach the pins
            // on the far side later than those on the near one.
            let mut at: Vec<(i64, i64)> = planned.iter().map(|buffer| buffer.at).collect();
            let mut above: Vec<Option<usize>> = vec![None; planned.len()];
            for (_, buffer, group) in shape.iter().flatten() {
                for load in group {
                    if let What::Buffer(below) = load.what {
                        above[below] = Some(*buffer);
                    }
                }
            }
            let as_placed = |at: &[(i64, i64)], group: &[Load]| -> Vec<Load> {
                group
                    .iter()
                    .map(|load| match load.what {
                        What::Buffer(below) => Load {
                            at: at[below],
                            ..load.clone()
                        },
                        What::Pin { .. } => load.clone(),
                    })
                    .collect()
            };
            let top = into;
            for buffers in shape.iter().rev() {
                let mut out = 0.0_f64;
                for (cell, buffer, group) in buffers {
                    let group = as_placed(&at, group);
                    let from = at[*buffer];
                    if let Some(above) = above[*buffer] {
                        let (x0, x1, y0, y1) = group.iter().fold(
                            (i64::MAX, i64::MIN, i64::MAX, i64::MIN),
                            |(x0, x1, y0, y1), l| {
                                (
                                    x0.min(l.at.0),
                                    x1.max(l.at.0),
                                    y0.min(l.at.1),
                                    y1.max(l.at.1),
                                )
                            },
                        );
                        let to = (at[above].0.clamp(x0, x1), at[above].1.clamp(y0, y1));
                        let toward = |share: f64| {
                            (
                                from.0 + ((to.0 - from.0) as f64 * share).round() as i64,
                                from.1 + ((to.1 - from.1) as f64 * share).round() as i64,
                            )
                        };
                        let fits = |share: f64| builder.drives(cell, toward(share), &group, into);
                        let share = if fits(1.0) {
                            1.0
                        } else if !fits(0.0) {
                            0.0
                        } else {
                            let (mut near, mut far) = (0.0, 1.0);
                            for _ in 0..8 {
                                let middle = (near + far) / 2.0;
                                if fits(middle) {
                                    near = middle;
                                } else {
                                    far = middle;
                                }
                            }
                            near
                        };
                        at[*buffer] = toward(share);
                    }
                    out = out.max(builder.slew_at_pins(cell, at[*buffer], &group, into));
                }
                into = Some(out);
            }
            // What each level brings to the next with every buffer in
            // its place
            let mut into = top;
            let mut brought: Vec<Option<f64>> = vec![None; shape.len()];
            for (depth, buffers) in shape.iter().enumerate().rev() {
                brought[depth] = into;
                let out = buffers
                    .iter()
                    .map(|(cell, buffer, group)| {
                        builder.slew_at_pins(cell, at[*buffer], &as_placed(&at, group), into)
                    })
                    .fold(0.0_f64, f64::max);
                if depth == 0 {
                    tree.built_to_ps = out;
                }
                into = Some(out);
            }
            for (buffer, at) in planned.iter_mut().zip(&at) {
                buffer.at = *at;
            }
            rounds += 1;
            if brought == coming || rounds >= TREE_ROUNDS {
                break (tree, planned);
            }
            coming = brought;
        };
        if planned.is_empty() {
            if tree.overloaded {
                built.trees.push(tree);
            }
            continue;
        }

        // Make the buffers: each with the net it drives
        let source_net = view.net_ids[n];
        let base = netlist.nets[source_net.0 as usize].name.clone();
        let mut outputs: Vec<GateNetId> = Vec::with_capacity(planned.len());
        let mut cells: Vec<CellId> = Vec::with_capacity(planned.len());
        for buffer in &planned {
            let mut k = outputs.len();
            let name = loop {
                let name = format!("{base}_tree{k}");
                if names.insert(name.clone()) {
                    break name;
                }
                k += 1;
            };
            let mut tree_net = GateNet::new(GateNetId(0), name.clone());
            tree_net.is_clock = true;
            let output = netlist.add_net(tree_net);
            let entry = library
                .get_cell(&buffer.cell)
                .expect("the buffer is in the library");
            // Its input is joined once the level above is known: the
            // clock itself for now
            let mut cell = Cell::new_comb(
                CellId(0),
                buffer.cell.clone(),
                library_name.clone(),
                entry.fit,
                format!("{name}.driver"),
                vec![source_net],
                vec![output],
            );
            cell.function = Some(entry.function.clone());
            let id = netlist.add_cell(cell);
            let lef_cell = &lef.macros[entry.physical_name()];
            let (w, h) = (
                design.to_dbu(lef_cell.width),
                design.to_dbu(lef_cell.height),
            );
            built.hints.insert(
                instance_name(&netlist.cells[id.0 as usize]),
                (buffer.at.0 - w / 2, buffer.at.1 - h / 2),
            );
            built.nets.push(output);
            outputs.push(output);
            cells.push(id);
        }
        for (buffer, &output) in planned.iter().zip(&outputs) {
            for driven in &buffer.drives {
                match driven {
                    What::Buffer(index) => {
                        netlist.cells[cells[*index].0 as usize].inputs[0] = output;
                    }
                    What::Pin { component, pin } => {
                        join(netlist, library, *component, pin, source_net, output);
                    }
                }
            }
        }
        built.trees.push(tree);
    }
    if !built.hints.is_empty() {
        netlist.rebuild_net_connectivity();
    }
    Ok(built)
}

/// What one round of [`mend`] did
#[derive(Debug, Clone, Default)]
pub struct Mended {
    /// The nets of the trees measured slower than they may be, by name
    pub slow: Vec<String>,
    /// Buffers changed for a stronger cell
    pub resized: usize,
    /// Buffers added: copies of a buffer beside it
    pub copies: usize,
    /// Buffers added over the copies of a clock's first buffer
    pub added: usize,
    /// Where each new buffer belongs: instance name to the lower left
    /// corner wanted, in database units
    pub hints: HashMap<String, (i64, i64)>,
    /// The nets the new buffers drive, by name: clock nets
    pub nets: Vec<String>,
    /// The levels that changed: the clock's own net, the level counted
    /// from the flip-flops up, and the buffer cell and how many it has
    /// now
    pub levels: Vec<(String, usize, String, usize)>,
}

impl Mended {
    pub fn changed(&self) -> bool {
        self.resized + self.copies + self.added > 0
    }
}

/// A buffer of a tree as [`mend`] finds it in a design
struct Grown {
    component: usize,
    /// The net it drives and the net it reads, as the design counts them
    drives: usize,
    reads: usize,
    at: (i64, i64),
    /// What it drives
    loads: Vec<Load>,
}

/// One round of mending the clock trees of a design against what timing
/// analysis measured on it: `measured` is per net of the design (see
/// [`super::timing::TimingReport::net_slew_ps`]), and `aim_ps` the slowest
/// transition a net of a tree may have. `view` is the netlist as the
/// design was built from it. The netlist is changed; the design is not
/// (see [`Mended::hints`]).
///
/// A tree is built on the wires its groups are estimated to take, and is
/// what it is once its wires are drawn: a net of it can then be slower
/// than the tree was built to. The tree keeps its shape, which the wires
/// are drawn to, and its evenness: where a net is slower than `aim_ps`,
/// every buffer of its level (the buffers as many levels above the
/// flip-flops of the same clock) is changed for the same stronger cell,
/// the smallest with which every net of the level comes within the aim,
/// going by how much less its transition is into the same load by the
/// library's straight line. Where no cell is strong enough, every buffer
/// of the level gets a copy beside it that reads what it reads and takes
/// the half of its pins farther from it, as the tree would be were it
/// split once more there. The level above then drives more than it did:
/// it is looked at with the copies it was given (or the heavier pins of
/// stronger cells), and where the same line says it will be slower than
/// the aim with them it is strengthened the same way, in the same round. The first buffer of a clock has no level
/// above: it and its copy get one buffer over them, so that the clock's
/// source still drives one pin. The caller places the cells, routes what
/// changed, measures and calls again.
#[allow(clippy::too_many_arguments)]
pub fn mend(
    netlist: &mut GateNetlist,
    library: &TechLibrary,
    view: &PhysicalNetlist,
    design: &Design,
    lef: &Lef,
    aim_ps: f64,
    measured: &[Option<NetSlew>],
    rules: Option<&ExtractionRules>,
) -> Result<Mended> {
    let terminals = Terminals::of(design, lef);
    let wires = WireModel::new(design, lef, &terminals, rules)?;
    let mut mended = Mended::default();

    // The buffers of the trees: a cell with one input and one output
    // that reads a clock net and drives one
    let entry_of = |netlist: &GateNetlist, component: usize| {
        library.get_cell(&netlist.cells.get(component)?.cell_type)
    };
    let is_buffer = |component: usize| {
        entry_of(netlist, component).is_some_and(|entry| {
            entry.inputs.len() == 1
                && entry.outputs.len() == 1
                && matches!(entry.function, CellFunction::ClkBuf | CellFunction::Buf)
        })
    };
    let mut grown: Vec<Grown> = Vec::new();
    // Per component: the clock net it reads as a buffer would
    let mut reads: HashMap<usize, usize> = HashMap::default();
    for (n, net) in design.nets.iter().enumerate() {
        if !net.is_clock {
            continue;
        }
        let mut driver: Option<(usize, (i64, i64))> = None;
        let mut loads: Vec<Load> = Vec::new();
        for (terminal, pin) in terminals.nets[n].iter().zip(&net.pins) {
            let NetPin::Cell { component, pin } = pin else {
                continue;
            };
            let at = terminals.position(design, terminal);
            let direction = lef
                .macros
                .get(&design.components[*component].cell)
                .and_then(|m| m.pins.get(pin))
                .map(|p| p.direction);
            if direction == Some(PinDirection::Output) {
                driver = Some((*component, at));
            } else {
                if is_buffer(*component) {
                    reads.insert(*component, n);
                }
                let capacitance_ff = entry_of(netlist, *component)
                    .and_then(|e| e.drive.as_ref())
                    .and_then(|d| d.pin_capacitance_ff.get(pin))
                    .copied()
                    .unwrap_or(0.0);
                loads.push(Load {
                    at,
                    capacitance_ff,
                    what: What::Pin {
                        component: *component,
                        pin: pin.clone(),
                    },
                });
            }
        }
        if let Some((component, at)) = driver.filter(|(component, _)| is_buffer(*component)) {
            if !loads.is_empty() {
                grown.push(Grown {
                    component,
                    drives: n,
                    reads: usize::MAX,
                    at,
                    loads,
                });
            }
        }
    }
    grown.retain_mut(|buffer| match reads.get(&buffer.component) {
        Some(net) => {
            buffer.reads = *net;
            true
        }
        None => false,
    });
    // Each buffer's clock (the net at the top of its tree) and its level
    // (how many buffers at most are between it and a flip-flop)
    let by_net: HashMap<usize, usize> = grown
        .iter()
        .enumerate()
        .map(|(index, buffer)| (buffer.drives, index))
        .collect();
    let root = |mut index: usize| {
        // No tree is deeper than it has buffers
        for _ in 0..grown.len() {
            match by_net.get(&grown[index].reads) {
                Some(above) => index = *above,
                None => break,
            }
        }
        grown[index].reads
    };
    let mut level = vec![0usize; grown.len()];
    for _ in 0..grown.len() {
        let mut moved = false;
        for index in 0..grown.len() {
            if let Some(&above) = by_net.get(&grown[index].reads) {
                if level[above] < level[index] + 1 {
                    level[above] = level[index] + 1;
                    moved = true;
                }
            }
        }
        if !moved {
            break;
        }
    }
    let mut levels: std::collections::BTreeMap<(usize, usize), Vec<usize>> = Default::default();
    for (index, level) in level.iter().enumerate() {
        levels.entry((root(index), *level)).or_default().push(index);
    }

    let buffers = tree_buffers(library, design, lef, aim_ps);
    let mut names: std::collections::HashSet<String> =
        netlist.nets.iter().map(|n| n.name.clone()).collect();
    let library_name = netlist.library_name.clone();
    // A net of the trees for a new buffer, named after its clock
    let mut net_for = |netlist: &mut GateNetlist, root: usize| {
        let base = netlist.nets[view.net_ids[root].0 as usize].name.clone();
        let mut k = 0;
        let name = loop {
            let name = format!("{base}_tree{k}");
            if names.insert(name.clone()) {
                break name;
            }
            k += 1;
        };
        let mut tree_net = GateNet::new(GateNetId(0), name.clone());
        tree_net.is_clock = true;
        (netlist.add_net(tree_net), name)
    };
    // The load of a buffer at `from` with `loads` on a net that takes
    // the place of design net `net`
    let load_of = |net: usize, from: (i64, i64), loads: &[Load]| {
        let all: Vec<(i64, i64)> = terminals.nets[net]
            .iter()
            .map(|t| terminals.position(design, t))
            .collect();
        let own = wires.footprint(&all);
        let mut points = vec![from];
        points.extend(loads.iter().map(|l| l.at));
        loads.iter().map(|l| l.capacitance_ff).sum::<f64>()
            + wires.estimate(&points, Some(&own)).capacitance_ff
    };
    // The buffers made in this round, and per buffer of the design the
    // copies made a level below it that read what it drives
    let mut made: Vec<CellId> = Vec::new();
    let mut more: HashMap<usize, Vec<Load>> = HashMap::default();
    // and how much heavier the pins it drives are for stronger cells there
    let mut heavier: HashMap<usize, f64> = HashMap::default();
    // The levels of each clock from the flip-flops up: what a level is
    // given to drive is known when the level above is looked at
    for ((root, height), members) in levels {
        // Each net of the level that is slower than the aim, or would be
        // with the copies it was just given: its load as it will be, its
        // slowest transition as measured, and what its buffer's
        // transition is by the library's line into the load it has. A
        // cell is taken to be faster or slower on the net by as much as
        // its line is lower or higher at its load
        let mut nets: Vec<(f64, f64, f64)> = Vec::new();
        let mut strongest_now = 0.0_f64;
        for index in &members {
            let buffer = &grown[*index];
            let Some(measure) = measured[buffer.drives] else {
                continue;
            };
            let Some(drive) = entry_of(netlist, buffer.component).and_then(|e| e.drive.as_ref())
            else {
                continue;
            };
            let load = load_of(buffer.drives, buffer.at, &buffer.loads);
            let line = drive.slew_ps(load);
            let given = more.contains_key(index) || heavier.contains_key(index);
            let (load, slowest) = match given {
                true => {
                    let mut loads = buffer.loads.clone();
                    loads.extend(more.get(index).into_iter().flatten().cloned());
                    let load = load_of(buffer.drives, buffer.at, &loads)
                        + heavier.get(index).copied().unwrap_or(0.0);
                    (load, measure.slowest_ps - line + drive.slew_ps(load))
                }
                false => (load, measure.slowest_ps),
            };
            let over = match given {
                true => slowest > aim_ps,
                false => measure.over(aim_ps),
            };
            if !over {
                continue;
            }
            if measure.over(aim_ps) {
                mended.slow.push(design.nets[buffer.drives].name.clone());
            }
            nets.push((load, measure.slowest_ps, line));
            strongest_now = strongest_now.max(drive.load_limit_ff(aim_ps));
        }
        if nets.is_empty() {
            continue;
        }
        let stronger = buffers
            .iter()
            .filter(|(_, limit)| *limit > strongest_now)
            .filter_map(|(cell, _)| Some((*cell, cell.drive.as_ref()?)))
            .find(|(_, drive)| {
                nets.iter().all(|&(load, slowest, line)| {
                    load <= drive.max_capacitance_ff.unwrap_or(f64::INFINITY)
                        && slowest - line + drive.slew_ps(load) <= aim_ps
                })
            });
        let root_name = design.nets[root].name.clone();
        if let Some((cell, _)) = stronger {
            let input_ff = |entry: &LibraryCell| {
                entry
                    .drive
                    .as_ref()
                    .and_then(|drive| drive.pin_capacitance_ff.get(entry.inputs.first()?))
                    .copied()
                    .unwrap_or(0.0)
            };
            for index in &members {
                let component = grown[*index].component;
                if netlist.cells[component].cell_type != cell.name {
                    // The buffer above drives a heavier pin
                    if let (Some(above), Some(was)) = (
                        by_net.get(&grown[*index].reads),
                        entry_of(netlist, component),
                    ) {
                        *heavier.entry(*above).or_default() += input_ff(cell) - input_ff(was);
                    }
                    netlist.cells[component].cell_type = cell.name.clone();
                    netlist.cells[component].function = Some(cell.function.clone());
                    mended.resized += 1;
                }
            }
            mended
                .levels
                .push((root_name, height, cell.name.clone(), members.len()));
            continue;
        }
        // No cell is strong enough: every buffer of the level shares its
        // pins with a copy of itself
        let mut count = members.len();
        let mut cell_name = None;
        let mut copied: Vec<(CellId, (i64, i64))> = Vec::new();
        for index in &members {
            let buffer = &grown[*index];
            let mut loads = buffer.loads.clone();
            loads.extend(more.get(index).into_iter().flatten().cloned());
            let mut halves = Vec::new();
            Builder::split(loads, 1, &mut halves);
            if halves.len() < 2 {
                continue;
            }
            // The buffer keeps the half nearer it
            let far = |group: &Vec<Load>| {
                let at = middle(group);
                (at.0 - buffer.at.0).abs() + (at.1 - buffer.at.1).abs()
            };
            let kept = usize::from(far(&halves[1]) < far(&halves[0]));
            let group = halves.swap_remove(1 - kept);
            let source = view.net_ids[buffer.drives];
            let (output, name) = net_for(netlist, root);
            let original = &netlist.cells[buffer.component];
            let (cell_type, reads) = (original.cell_type.clone(), original.inputs.clone());
            let entry = library
                .get_cell(&cell_type)
                .expect("the buffer is in the library");
            let mut copy = Cell::new_comb(
                CellId(0),
                cell_type.clone(),
                library_name.clone(),
                entry.fit,
                format!("{name}.driver"),
                reads,
                vec![output],
            );
            copy.function = Some(entry.function.clone());
            let id = netlist.add_cell(copy);
            for load in &group {
                match &load.what {
                    What::Pin { component, pin } => {
                        join(netlist, library, *component, pin, source, output);
                    }
                    What::Buffer(below) => {
                        netlist.cells[made[*below].0 as usize].inputs[0] = output;
                    }
                }
            }
            let at = middle(&group);
            let lef_cell = &lef.macros[entry.physical_name()];
            let (w, h) = (
                design.to_dbu(lef_cell.width),
                design.to_dbu(lef_cell.height),
            );
            mended.hints.insert(
                instance_name(&netlist.cells[id.0 as usize]),
                (at.0 - w / 2, at.1 - h / 2),
            );
            mended.nets.push(name);
            mended.copies += 1;
            count += 1;
            cell_name = Some(cell_type);
            copied.push((id, at));
            // The buffer above drives the copy too
            if let Some(above) = by_net.get(&buffer.reads) {
                let capacitance_ff = entry
                    .drive
                    .as_ref()
                    .and_then(|drive| drive.pin_capacitance_ff.get(&entry.inputs[0]))
                    .copied()
                    .unwrap_or(0.0);
                more.entry(*above).or_default().push(Load {
                    at,
                    capacitance_ff,
                    what: What::Buffer(made.len()),
                });
            }
            made.push(id);
        }
        let Some(cell) = cell_name else {
            continue;
        };
        mended
            .levels
            .push((root_name.clone(), height, cell.clone(), count));
        // The level at the top is what the clock's source drives, and a
        // source drives one pin of a tree: the buffers and their copies
        // get one buffer over them
        if grown[members[0]].reads != root {
            continue;
        }
        let input_ff = library
            .get_cell(&cell)
            .and_then(|entry| Some((entry.drive.as_ref()?, entry.inputs.first()?)))
            .and_then(|(drive, pin)| drive.pin_capacitance_ff.get(pin))
            .copied()
            .unwrap_or(0.0);
        let under: Vec<Load> = members
            .iter()
            .map(|index| grown[*index].at)
            .chain(copied.iter().map(|(_, at)| *at))
            .map(|at| Load {
                at,
                capacitance_ff: input_ff,
                what: What::Buffer(0),
            })
            .collect();
        let at = middle(&under);
        let load = load_of(root, at, &under);
        let Some((over, _)) = buffers
            .iter()
            .find(|(_, limit)| *limit >= load)
            .or(buffers.iter().max_by(|a, b| a.1.total_cmp(&b.1)))
        else {
            continue;
        };
        let source = view.net_ids[root];
        let (output, name) = net_for(netlist, root);
        let mut buffer = Cell::new_comb(
            CellId(0),
            over.name.clone(),
            library_name.clone(),
            over.fit,
            format!("{name}.driver"),
            vec![source],
            vec![output],
        );
        buffer.function = Some(over.function.clone());
        let id = netlist.add_cell(buffer);
        for index in &members {
            netlist.cells[grown[*index].component].inputs[0] = output;
        }
        for (copy, _) in &copied {
            netlist.cells[copy.0 as usize].inputs[0] = output;
        }
        let lef_cell = &lef.macros[over.physical_name()];
        let (w, h) = (
            design.to_dbu(lef_cell.width),
            design.to_dbu(lef_cell.height),
        );
        mended.hints.insert(
            instance_name(&netlist.cells[id.0 as usize]),
            (at.0 - w / 2, at.1 - h / 2),
        );
        mended.nets.push(name);
        mended.added += 1;
        mended
            .levels
            .push((root_name, height + 1, over.name.clone(), 1));
    }
    if mended.changed() {
        netlist.rebuild_net_connectivity();
    }
    Ok(mended)
}

#[cfg(test)]
mod tests {
    use super::tighter_aim;

    #[test]
    fn a_tree_found_too_slow_is_built_to_less_than_it_was_built_to() {
        // Built to 59.5 ps within an aim of 60 and measured at 60.16: an
        // aim tighter by 60 / 60.16 alone (59.84) is one the same tree
        // meets, and nothing would change
        let aim = tighter_aim(60.0, 59.5, 60.0, 60.16);
        assert!(aim < 59.5, "{aim}");
        assert!((aim - 59.5 * 60.0 / 60.16).abs() < 1e-9, "{aim}");
        // Without an estimate the aim itself is what was built to
        let aim = tighter_aim(60.0, 0.0, 60.0, 66.0);
        assert!((aim - 60.0 * 60.0 / 66.0).abs() < 1e-9, "{aim}");
        // A second round starts from the tighter aim, not from the limit
        let again = tighter_aim(50.0, 49.0, 60.0, 61.0);
        assert!(again < 49.0, "{again}");
    }
}
