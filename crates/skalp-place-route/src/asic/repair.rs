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
//!   load in time;
//! - where no size of the driver does, the net's readers are split into
//!   groups by where they are, each small enough for a buffer, and a
//!   buffer is put in the middle of each group.
//!
//! One call makes one round of changes and says where the new buffers
//! belong; the caller places them and calls again, until a round changes
//! nothing (see [`super::place_and_repair`]). A resized driver loads its
//! own inputs more, and the net above a row of buffers may itself need
//! buffers: later rounds see both with real positions.
//!
//! Clock nets are left alone: a clock tree is built for them once the
//! placement is settled (see `clock_tree`).

use super::design::{Design, Terminals};
use super::lef::{Lef, PinDirection};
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
}

/// What repair did, over all its rounds
#[derive(Debug, Clone, Default)]
pub struct RepairReport {
    /// The slew target used, in picoseconds
    pub max_slew_ps: f64,
    /// Nets whose driver was over its load before anything was changed
    pub overloaded: usize,
    /// Drivers replaced by a stronger cell
    pub resized: usize,
    /// Buffers added
    pub buffers: usize,
    /// Nets still over their driver's load at the end, by name
    pub unrepaired: Vec<String>,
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
    /// Where each new buffer belongs: instance name to the lower left
    /// corner wanted, in database units
    pub hints: HashMap<String, (i64, i64)>,
}

impl Round {
    pub fn changed(&self) -> bool {
        self.resized + self.buffers > 0
    }
}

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
    /// than that
    fn groups(
        &self,
        mut readers: Vec<Reader>,
        limit: f64,
        own: &Footprint,
        out: &mut Vec<Vec<Reader>>,
    ) {
        let centre = centre(&readers);
        if readers.len() <= 1 || self.load(Some(centre), &readers, &[], own) <= limit {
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
        self.groups(readers, limit, own, out);
        self.groups(upper, limit, own, out);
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
    },
}

/// One round of repair on a placed design. `view` is the netlist as the
/// design was built from it; `slew_ps` the transition time the loads are
/// held to (see [`slew_target_ps`]); of `options` the round reads the
/// extraction rules to weigh wires with and the cell that drives the
/// input ports. The netlist is changed; the design is not (see
/// [`Round::hints`]).
pub fn repair_round(
    netlist: &mut GateNetlist,
    library: &TechLibrary,
    view: &PhysicalNetlist,
    design: &Design,
    lef: &Lef,
    slew_ps: f64,
    options: &RepairOptions,
) -> Result<Round> {
    let terminals = Terminals::of(design, lef);
    let wires = WireModel::new(design, lef, &terminals, options.rules.as_ref())?;
    // What a port's net may load whatever drives the port
    let port_limit = options
        .driving_cell
        .as_deref()
        .and_then(|name| library.get_cell(name))
        .and_then(|entry| entry.drive.as_ref())
        .map(|drive| drive.load_limit_ff(slew_ps));

    let mut repairer = Repairer {
        lef,
        design,
        wires,
        slew_ps,
        buffers: Vec::new(),
    };
    let mut buffers: Vec<(&LibraryCell, f64)> = library
        .find_cells_by_function(&CellFunction::Buf)
        .into_iter()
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
    let strongest_buffer = repairer.buffers.iter().map(|b| b.1).fold(0.0_f64, f64::max);

    let entry_of = |component: usize| -> Option<&LibraryCell> {
        library.get_cell(&netlist.cells.get(component)?.cell_type)
    };
    let mut round = Round::default();
    let mut changes: Vec<Change> = Vec::new();

    for (n, net) in design.nets.iter().enumerate() {
        if net.is_clock {
            continue;
        }
        // The driver (a cell's output or an input port), the cell pins that
        // read the net, and the output ports on it
        let mut driver: Option<(Option<usize>, (i64, i64))> = None;
        let mut readers: Vec<Reader> = Vec::new();
        let mut ports: Vec<(i64, i64)> = Vec::new();
        for (terminal, pin) in terminals.nets[n].iter().zip(&net.pins) {
            let at = terminals.position(design, terminal);
            match pin {
                super::NetPin::Port(index) => {
                    if design.pins[*index].is_input {
                        driver = Some((None, at));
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
        // A port drives what its driving cell does; with none named, what
        // the library's strongest buffer does
        let driver_entry = driver.and_then(entry_of);
        let limit = match (driver, driver_entry) {
            (Some(_), Some(entry)) => match repairer.limit(entry) {
                Some(limit) => limit,
                None => continue,
            },
            (Some(_), None) => continue,
            (None, _) => port_limit.unwrap_or(strongest_buffer),
        };
        if load <= limit || limit <= 0.0 {
            continue;
        }
        round.overloaded.push(net.name.clone());

        // A stronger cell of the same function, the smallest that will do
        if let (Some(component), Some(entry)) = (driver, driver_entry) {
            let same_pins = |other: &LibraryCell| {
                let pins = |c: &LibraryCell| {
                    c.pins
                        .as_ref()
                        .map(|p| (p.clock.clone(), p.reset.clone(), p.reset_active_low))
                };
                other.inputs == entry.inputs
                    && other.outputs == entry.outputs
                    && pins(other) == pins(entry)
            };
            let stronger = library
                .find_cells_by_function(&entry.function)
                .into_iter()
                .filter(|other| other.name != entry.name && same_pins(other))
                .filter(|other| repairer.placeable(other))
                .filter(|other| repairer.limit(other).is_some_and(|l| l >= load))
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

        // Buffers: groups of readers, each within what the strongest
        // buffer drives, each behind the smallest buffer that drives it
        if repairer.buffers.is_empty() {
            round.stuck.push(net.name.clone());
            continue;
        }
        let mut groups = Vec::new();
        repairer.groups(readers.clone(), strongest_buffer, &own, &mut groups);
        let mut planned: Vec<Change> = Vec::new();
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
                .buffers
                .iter()
                .find(|(_, limit)| *limit >= group_load)
                .or(repairer.buffers.iter().max_by(|a, b| a.1.total_cmp(&b.1)))
                .expect("the library has a buffer");
            planned.push(Change::Buffer {
                net: n,
                cell: buffer.0.name.clone(),
                at,
                readers: group.iter().map(|r| (r.component, r.pin.clone())).collect(),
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
            } => {
                let source = view.net_ids[net];
                let base = netlist.nets[source.0 as usize].name.clone();
                let mut k = 0;
                let name = loop {
                    let name = format!("{base}_buf{k}");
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
                    vec![source],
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
