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
//!   clock to every pin of every group within the slew target: its own
//!   transition into the group's pins and wire, made slower on the way to
//!   the farthest pin by the wire's resistance (see [`super::repair`] for
//!   the target and the load model, [`super::wires`] for the wire);
//! - each group gets a buffer at its middle, the same cell for the whole
//!   level: the smallest that does the same for every group;
//! - the buffers are the pins of the next level up, until what is left
//!   loads the clock's source no more than it drives. A clock that comes
//!   in at a port is given a single buffer to drive: what is outside the
//!   design then sees one pin, and the tree is the design's own.
//!
//! Every flip-flop is then behind the same number of buffers of the same
//! kinds, each driving about the same load over about the same distance.
//! The buffer a clock's port drives keeps its place from then on:
//! refining the placement for shorter wires does not move it (see
//! [`super::detail::refine`]), or it would go to the port.
//! What unevenness is left (groups are not identical, and the legal
//! places of the buffers are not exactly their middles) is measured, not
//! assumed: timing analysis follows the clock through the tree as built
//! ([`super::timing::TimingOptions::propagated`]) and reports when the
//! edge reaches the first and the last flip-flop.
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
use super::wires::{elmore_ps, ramp_through, ExtractionRules, Footprint, WireModel};
use super::Result;
use crate::collections::HashMap;
use skalp_lir::gate_netlist::{Cell, CellId, GateNet, GateNetId, GateNetlist};
use skalp_lir::pdk_netlist::{instance_name, PhysicalNetlist};
use skalp_lir::tech_library::{CellDrive, CellFunction, LibraryCell, TechLibrary};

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
    /// The shares of the swing a transition is timed between
    thresholds: (f64, f64),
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

    /// The slowest transition a pin of a group sees when a cell with
    /// `drive` at `from` drives the group, in picoseconds: the cell's own
    /// transition into the pins and the wire that joins them, made slower
    /// on the way to each pin by the wire's resistance, as timing analysis
    /// will find it ([`super::wires::ramp_through`] over the Elmore delay
    /// to the pin)
    fn slew_at_pins(&self, drive: &CellDrive, from: (i64, i64), group: &[Load]) -> f64 {
        let mut points = vec![from];
        points.extend(group.iter().map(|l| l.at));
        let mut pins = vec![0.0];
        pins.extend(group.iter().map(|l| l.capacitance_ff));
        let branches = self.wires.branches(&points, Some(&self.own));
        let load =
            pins.iter().sum::<f64>() + branches.iter().map(|b| b.capacitance_ff).sum::<f64>();
        let leaves = drive.slew_ps(load);
        let farthest = elmore_ps(&branches, &pins)
            .into_iter()
            .fold(0.0_f64, f64::max);
        let (lower, upper) = self.thresholds;
        ramp_through(farthest, leaves, lower, upper).1
    }

    /// Whether a cell with `drive` at `from` brings the clock to every
    /// pin of a group within the slew target, with a load its library
    /// allows
    fn drives(&self, drive: &CellDrive, from: (i64, i64), group: &[Load]) -> bool {
        self.load(from, group) <= drive.max_capacitance_ff.unwrap_or(f64::INFINITY)
            && self.slew_at_pins(drive, from, group) <= self.slew_ps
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

    /// The loads in the fewest even groups that a buffer with `drive` at
    /// each group's middle drives within the slew target. Groups of one
    /// pin are as far as splitting goes.
    fn groups(&self, loads: &[Load], drive: &CellDrive) -> Vec<Vec<Load>> {
        let mut depth = 0;
        loop {
            let mut groups = Vec::new();
            Self::split(loads.to_vec(), depth, &mut groups);
            let fits = groups
                .iter()
                .all(|group| group.len() == 1 || self.drives(drive, middle(group), group));
            if fits {
                return groups;
            }
            depth += 1;
        }
    }
}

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

/// Build the tree of every clock net of a placed design. `view` is the
/// netlist as the design was built from it; `slew_ps` the slowest
/// transition a clock net may have. The netlist is changed; the design is
/// not (see [`ClockTrees::hints`]). `aims` names clock nets to be built to
/// a tighter transition than `slew_ps`: the caller's, when a tree as
/// placed and timed came out slower than it was built to.
#[allow(clippy::too_many_arguments)]
pub fn build(
    netlist: &mut GateNetlist,
    library: &TechLibrary,
    view: &PhysicalNetlist,
    design: &Design,
    lef: &Lef,
    slew_ps: f64,
    aims: &HashMap<String, f64>,
    rules: Option<&ExtractionRules>,
) -> Result<ClockTrees> {
    let terminals = Terminals::of(design, lef);
    let limit_ps = slew_ps;
    let thresholds = library.slew_thresholds.unwrap_or((0.2, 0.8));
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
            .and_then(|(cell, _)| cell.drive.as_ref());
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
                let drive = netlist
                    .cells
                    .get(component)
                    .and_then(|cell| library.get_cell(&cell.cell_type))
                    .and_then(|e| e.drive.as_ref());
                match drive {
                    Some(drive) => Some(drive),
                    None => continue,
                }
            }
            None => None,
        };
        let source_drives = |builder: &Builder, level: &[Load]| match source_drive {
            Some(drive) => builder.drives(drive, source_at, level),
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
            thresholds,
            slew_ps,
        };

        let mut tree = Tree {
            net: net.name.clone(),
            sinks: sinks.len(),
            ..Default::default()
        };
        let mut planned: Vec<Planned> = Vec::new();
        let mut level = sinks;
        loop {
            if source_drives(&builder, &level) {
                break;
            }
            let Some(strongest) = strongest else {
                tree.overloaded = true;
                break;
            };
            let groups = builder.groups(&level, strongest);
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
                    cell.drive.as_ref().is_some_and(|drive| {
                        groups
                            .iter()
                            .all(|group| builder.drives(drive, middle(group), group))
                    })
                })
                .or(buffers.iter().max_by(|a, b| a.1.total_cmp(&b.1)))
                .expect("there are buffers");
            let input_ff = cell
                .drive
                .as_ref()
                .and_then(|d| d.pin_capacitance_ff.get(&cell.inputs[0]))
                .copied()
                .unwrap_or(0.0);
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
                        let reader = &mut netlist.cells[*component];
                        let Some(entry) = library.get_cell(&reader.cell_type) else {
                            continue;
                        };
                        let pins = entry.pins.as_ref();
                        if let Some(slot) = entry.inputs.iter().position(|p| p == pin) {
                            if reader.inputs.get(slot) == Some(&source_net) {
                                reader.inputs[slot] = output;
                            }
                        } else if pins.and_then(|p| p.clock.as_deref()) == Some(pin.as_str())
                            && reader.clock == Some(source_net)
                        {
                            reader.clock = Some(output);
                        } else if pins.and_then(|p| p.reset.as_deref()) == Some(pin.as_str())
                            && reader.reset == Some(source_net)
                        {
                            reader.reset = Some(output);
                        }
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
