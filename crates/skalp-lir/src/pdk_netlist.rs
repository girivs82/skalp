//! Gate netlists on a PDK's cells: making one physical, and writing it out
//!
//! A netlist mapped onto a library read from a PDK's Liberty file
//! ([`crate::liberty`]) still follows the mapper's conventions: every reset
//! is active high, and a cell's pins are implied by the order of its
//! connections. Two steps turn it into what place and route, static timing
//! and equivalence checking tools read:
//!
//! - [`fit_to_library`] checks that every cell exists in the library with
//!   the pins the netlist connects, and makes the netlist match the
//!   cells' electrical behaviour (an inverter in front of an active-low
//!   reset pin).
//! - [`write_structural_verilog`] writes the netlist as structural Verilog,
//!   each instance connected by the library cell's real pin names.
//!
//! Both report everything they cannot express as errors, so a netlist that
//! is written is one the PDK's own tools will read the same way.

use crate::gate_netlist::{
    ff_timing_exception, Cell, CellId, GateNet, GateNetId, GateNetlist, TimingException,
    FF_CLOCK_EDGE_PARAM, FF_CLOCK_FALLING, FF_INIT_PARAM, FF_RESET_HELD_PARAM,
};
use crate::tech_library::{CellFunction, LibraryCell, TechLibrary};
use crate::timing_constraints::{default_io_delay, TimingConstraints};
use indexmap::IndexMap;
use skalp_frontend::hir::{DelayAmount, IoDelay};
use std::collections::{BTreeMap, HashMap, HashSet};
use std::fmt::Write as _;

/// Parameter set to "1" on a flip-flop whose reset net is active low,
/// because [`fit_to_library`] wired it to an active-low reset pin. (Before
/// that step every reset net is active high.)
pub const FF_RESET_ACTIVE_LOW_PARAM: &str = "RESET_ACTIVE_LOW";

/// Make a mapped netlist match the library's physical cells
///
/// Fails, listing every problem, when the netlist holds something the
/// library cannot build: a cell type the library lacks, a flip-flop that
/// loads on the falling edge, a connection the cell has no pin for. On
/// success the netlist's flip-flops on active-low reset pins have their
/// reset inverted (reusing the inverter's input when the reset was already
/// an inverted signal) and carry [`FF_RESET_ACTIVE_LOW_PARAM`].
///
/// The warnings returned say where the chip will differ from simulation: a
/// standard cell powers up holding an unknown value, so a register whose
/// start value is 1 holds it only once it has been reset.
pub fn fit_to_library(
    netlist: &mut GateNetlist,
    library: &TechLibrary,
) -> Result<Vec<String>, Vec<String>> {
    let mut problems = Problems::default();

    // Passes that add a cell after mapping (a tie for a constant port of a
    // sub-module) name it generically and say what it is by its function:
    // such a cell becomes the library's cell of that function.
    for cell in &mut netlist.cells {
        if library.get_cell(&cell.cell_type).is_some() {
            continue;
        }
        let replacement = cell
            .function
            .as_ref()
            .and_then(|function| library.find_cells_by_function(function).into_iter().next());
        if let Some(entry) = replacement {
            cell.cell_type = entry.name.clone();
            cell.library = library.name.clone();
        }
    }

    for cell in &netlist.cells {
        let Some(entry) = library.get_cell(&cell.cell_type) else {
            problems.add(format!(
                "no cell `{}` in library `{}`",
                cell.cell_type, library.name
            ));
            continue;
        };
        check_cell(cell, entry, &mut problems);
    }
    problems.finish()?;

    let power_up_high = netlist
        .cells
        .iter()
        .filter(|cell| cell.parameters.get(FF_INIT_PARAM).map(String::as_str) == Some("1"))
        .count();
    let mut warnings = Vec::new();
    if power_up_high > 0 {
        warnings.push(format!(
            "{power_up_high} register bits start at 1, and a standard cell has no power-up \
             value: they (like every register) hold an unknown value until reset"
        ));
    }

    // A flip-flop that is never reset, built from a cell with a reset
    // pin: the pin gets a tie cell of its own at the level that keeps the
    // reset off. One for each, so that none has a wire across the design
    // and the load of every other on it.
    let held: Vec<usize> = (0..netlist.cells.len())
        .filter(|index| {
            netlist.cells[*index]
                .parameters
                .contains_key(FF_RESET_HELD_PARAM)
        })
        .collect();
    for &index in &held {
        let cell = &netlist.cells[index];
        let low = library
            .get_cell(&cell.cell_type)
            .and_then(|entry| entry.pins.as_ref())
            .is_some_and(|pins| pins.reset_active_low);
        let level = if low {
            CellFunction::TieHigh
        } else {
            CellFunction::TieLow
        };
        let Some(tie) = library.find_best_cell(&level) else {
            return Err(vec![format!(
                "library `{}` has no flip-flop without a reset and no {} cell to hold the \
                 reset of `{}` off",
                library.name,
                if low { "tie-high" } else { "tie-low" },
                cell.cell_type
            )]);
        };
        let (tie_name, tie_fit) = (tie.name.clone(), tie.fit);
        let path = cell.path.clone();
        let name = unused_net_name(netlist, &format!("{path}.reset_off"));
        let off = netlist.add_net(GateNet::new(GateNetId(0), name));
        let mut tie = Cell::new_comb(
            CellId(0),
            tie_name,
            library.name.clone(),
            tie_fit,
            format!("{path}.reset_tie"),
            Vec::new(),
            vec![off],
        )
        .with_function(level);
        tie.source_op = Some("ResetHeldOff".to_string());
        netlist.add_cell(tie);
        let cell = &mut netlist.cells[index];
        cell.reset = Some(off);
        if low {
            cell.parameters
                .insert(FF_RESET_ACTIVE_LOW_PARAM.to_string(), "1".to_string());
        }
    }
    if !held.is_empty() {
        // The constant they were on may have no other reader
        netlist.rebuild_net_connectivity();
        netlist.remove_dead_cells();
        netlist.rebuild_net_connectivity();
    }

    // Resets: a netlist cell's reset net is active high. Give each cell on
    // an active-low reset pin the inverse of its net, made once per net.
    let active_low = |cell: &Cell| {
        cell.reset.is_some()
            && !cell.parameters.contains_key(FF_RESET_ACTIVE_LOW_PARAM)
            && library
                .get_cell(&cell.cell_type)
                .and_then(|entry| entry.pins.as_ref())
                .is_some_and(|pins| pins.reset_active_low)
    };
    let nets_to_invert: Vec<GateNetId> = {
        let mut seen = HashSet::new();
        netlist
            .cells
            .iter()
            .filter(|cell| active_low(cell))
            .filter_map(|cell| cell.reset)
            .filter(|net| seen.insert(*net))
            .collect()
    };
    if nets_to_invert.is_empty() {
        return Ok(warnings);
    }
    let inverter = library
        .find_cells_by_function(&CellFunction::Inv)
        .first()
        .map(|entry| (entry.name.clone(), entry.fit))
        .ok_or_else(|| vec![format!("library `{}` has no inverter", library.name)])?;

    let mut inverse: HashMap<GateNetId, GateNetId> = HashMap::new();
    for net in nets_to_invert {
        // An active-low reset in the design reached the mapper as an
        // inverted signal: its inverter's input is the net wanted
        let driver = netlist.nets[net.0 as usize]
            .driver
            .map(|id| &netlist.cells[id.0 as usize])
            .filter(|cell| cell.function == Some(CellFunction::Inv) && cell.inputs.len() == 1);
        let inverted = match driver {
            Some(cell) => cell.inputs[0],
            None => {
                let name =
                    unused_net_name(netlist, &format!("{}_n", netlist.nets[net.0 as usize].name));
                let inverted = netlist.add_net(GateNet::new(GateNetId(0), name));
                let mut cell = Cell::new_comb(
                    CellId(0),
                    inverter.0.clone(),
                    library.name.clone(),
                    inverter.1,
                    format!("{}.reset_inv", netlist.nets[net.0 as usize].name),
                    vec![net],
                    vec![inverted],
                )
                .with_function(CellFunction::Inv);
                cell.source_op = Some("ActiveLowResetInv".to_string());
                netlist.add_cell(cell);
                inverted
            }
        };
        inverse.insert(net, inverted);
    }
    for cell in &mut netlist.cells {
        if active_low(cell) {
            cell.reset = cell.reset.map(|net| inverse[&net]);
            cell.parameters
                .insert(FF_RESET_ACTIVE_LOW_PARAM.to_string(), "1".to_string());
        }
    }
    // Inverters whose only loads were the resets just moved off them
    netlist.rebuild_net_connectivity();
    netlist.remove_dead_cells();
    netlist.rebuild_net_connectivity();
    Ok(warnings)
}

/// A name no net of the netlist has yet, starting from `wanted`
fn unused_net_name(netlist: &GateNetlist, wanted: &str) -> String {
    let mut name = wanted.to_string();
    let mut suffix = 1;
    while netlist.get_net_id(&name).is_some() {
        suffix += 1;
        name = format!("{wanted}{suffix}");
    }
    name
}

/// What a netlist cell asks of its library cell that the cell cannot do
fn check_cell(cell: &Cell, entry: &LibraryCell, problems: &mut Problems) {
    let kind = &cell.cell_type;
    if cell.inputs.len() != entry.inputs.len() || cell.outputs.len() != entry.outputs.len() {
        problems.add(format!(
            "`{kind}` is connected with {} inputs and {} outputs, but the cell has {} and {}",
            cell.inputs.len(),
            cell.outputs.len(),
            entry.inputs.len(),
            entry.outputs.len()
        ));
    }
    let pins = entry.pins.as_ref();
    if cell.clock.is_some() && pins.and_then(|p| p.clock.as_ref()).is_none() {
        problems.add(format!(
            "`{kind}` is clocked, but the cell has no clock pin"
        ));
    }
    if cell.reset.is_some() && pins.and_then(|p| p.reset.as_ref()).is_none() {
        problems.add(format!("`{kind}` is reset, but the cell has no reset pin"));
    }
    if cell.reset.is_none() && pins.and_then(|p| p.reset.as_ref()).is_some() {
        problems.add(format!(
            "`{kind}` has a reset pin, and nothing is connected to it"
        ));
    }
    if cell.parameters.get(FF_CLOCK_EDGE_PARAM).map(String::as_str) == Some(FF_CLOCK_FALLING) {
        problems.add(format!(
            "a register loads on the falling clock edge, and `{kind}` loads on the rising one \
             (falling-edge flip-flops are not supported for this library yet)"
        ));
    }
}

/// Problems found, each kind once with how many times it occurred
#[derive(Default)]
struct Problems {
    counts: IndexMap<String, usize>,
}

impl Problems {
    fn add(&mut self, problem: String) {
        *self.counts.entry(problem).or_default() += 1;
    }

    fn finish(self) -> Result<(), Vec<String>> {
        if self.counts.is_empty() {
            return Ok(());
        }
        Err(self
            .counts
            .into_iter()
            .map(|(problem, count)| match count {
                1 => problem,
                n => format!("{problem} ({n} cells)"),
            })
            .collect())
    }
}

/// Words a Verilog identifier may not be, among the names a design uses
const VERILOG_KEYWORDS: &[&str] = &[
    "always",
    "and",
    "assign",
    "begin",
    "buf",
    "case",
    "default",
    "else",
    "end",
    "endcase",
    "endmodule",
    "for",
    "function",
    "if",
    "initial",
    "inout",
    "input",
    "integer",
    "module",
    "nand",
    "negedge",
    "nor",
    "not",
    "or",
    "output",
    "parameter",
    "posedge",
    "reg",
    "signed",
    "supply0",
    "supply1",
    "tri",
    "wire",
    "xnor",
    "xor",
];

/// A name as Verilog source: itself when it is a plain identifier, an
/// escaped identifier (`\name `, which may hold any printable character)
/// otherwise
pub fn verilog_name(name: &str) -> String {
    let mut chars = name.chars();
    let plain = chars
        .next()
        .is_some_and(|c| c.is_ascii_alphabetic() || c == '_')
        && chars.all(|c| c.is_ascii_alphanumeric() || c == '_' || c == '$')
        && !VERILOG_KEYWORDS.contains(&name);
    if plain {
        name.to_string()
    } else {
        // An escaped identifier ends at the first white space
        let escaped: String = name
            .chars()
            .map(|c| if c.is_whitespace() { '_' } else { c })
            .collect();
        format!("\\{escaped} ")
    }
}

/// `count[3]` is bit 3 of `count`
fn bus_bit(name: &str) -> Option<(&str, usize)> {
    let (base, rest) = name.rsplit_once('[')?;
    let index = rest.strip_suffix(']')?.parse().ok()?;
    Some((base, index))
}

/// The module's ports: each a scalar or a bus, and how every port net is
/// referred to inside the module
struct Ports {
    /// Declarations, in port order: (direction, name, width if a bus)
    declarations: Vec<(&'static str, String, Option<usize>)>,
    /// A port net's reference: `clk` or `count[3]`
    reference: HashMap<GateNetId, String>,
    /// A port net's name as the source has it, one per bit: `count[3]`
    source_name: HashMap<GateNetId, String>,
}

impl Ports {
    fn of(netlist: &GateNetlist) -> Self {
        let mut ports = Ports {
            declarations: Vec::new(),
            reference: HashMap::new(),
            source_name: HashMap::new(),
        };
        // A flattened hierarchy names every net by its instance path, the
        // top's ports included (`top.clk`). A port is known outside the
        // module by its own name, so the path all ports share is dropped.
        let prefix = {
            let mut names = netlist
                .inputs
                .iter()
                .chain(&netlist.outputs)
                .map(|id| netlist.nets[id.0 as usize].name.as_str());
            let first = names.next().and_then(|name| name.split_once('.'));
            match first {
                Some((path, _))
                    if names.all(|n| n.split_once('.').is_some_and(|(p, _)| p == path)) =>
                {
                    path.len() + 1
                }
                _ => 0,
            }
        };
        let port_name = |id: &GateNetId| &netlist.nets[id.0 as usize].name[prefix..];
        for (direction, nets) in [("input", &netlist.inputs), ("output", &netlist.outputs)] {
            // Bits of one base name, to see which bases are whole buses
            let mut bits: BTreeMap<&str, Vec<usize>> = BTreeMap::new();
            for id in nets {
                if let Some((base, index)) = bus_bit(port_name(id)) {
                    bits.entry(base).or_default().push(index);
                }
            }
            let whole_bus = |base: &str| {
                let mut indices = bits[base].clone();
                indices.sort_unstable();
                indices.iter().copied().eq(0..indices.len())
            };
            let mut declared: HashSet<&str> = HashSet::new();
            for id in nets {
                let name = port_name(id);
                ports.source_name.insert(*id, name.to_string());
                match bus_bit(name).filter(|(base, _)| whole_bus(base)) {
                    Some((base, index)) => {
                        if declared.insert(base) {
                            ports.declarations.push((
                                direction,
                                verilog_name(base),
                                Some(bits[base].len()),
                            ));
                        }
                        ports
                            .reference
                            .insert(*id, format!("{}[{index}]", verilog_name(base)));
                    }
                    None => {
                        ports
                            .declarations
                            .push((direction, verilog_name(name), None));
                        ports.reference.insert(*id, verilog_name(name));
                    }
                }
            }
        }
        ports
    }
}

/// The name of a cell's instance in everything written for the PDK's
/// tools: the Verilog, the SDC and the placement
pub fn instance_name(cell: &Cell) -> String {
    format!("U{}", cell.id.0)
}

/// A cell's connections by the library cell's pin names: inputs, clock,
/// reset, then outputs
fn pin_connections<'a>(cell: &Cell, entry: &'a LibraryCell) -> Vec<(&'a str, GateNetId)> {
    let mut connections: Vec<(&str, GateNetId)> = Vec::new();
    connections.extend(
        entry
            .inputs
            .iter()
            .map(String::as_str)
            .zip(cell.inputs.iter().copied()),
    );
    if let Some(pins) = &entry.pins {
        if let (Some(pin), Some(net)) = (pins.clock.as_deref(), cell.clock) {
            connections.push((pin, net));
        }
        if let (Some(pin), Some(net)) = (pins.reset.as_deref(), cell.reset) {
            connections.push((pin, net));
        }
    }
    connections.extend(
        entry
            .outputs
            .iter()
            .map(String::as_str)
            .zip(cell.outputs.iter().copied()),
    );
    connections
}

/// How many nets a cell connects
fn connection_count(cell: &Cell) -> usize {
    cell.inputs.len() + cell.outputs.len() + cell.clock.iter().count() + cell.reset.iter().count()
}

/// Write a netlist as structural Verilog on the library's physical cells
///
/// The netlist must have been through [`fit_to_library`]. Ports whose bits
/// are all present (`count[0]` to `count[7]`) are declared as buses; any
/// other name that is not a plain identifier is written escaped. Fails,
/// listing every problem, on a net that is read but never driven and on a
/// port name used twice.
pub fn write_structural_verilog(
    netlist: &GateNetlist,
    library: &TechLibrary,
) -> Result<String, Vec<String>> {
    let mut problems = Problems::default();
    let ports = Ports::of(netlist);

    let mut port_names = HashSet::new();
    for (_, name, _) in &ports.declarations {
        if !port_names.insert(name.as_str()) {
            problems.add(format!("`{}` is the name of two ports", name.trim()));
        }
    }

    // Nets some cell connects to
    let mut connected: HashSet<GateNetId> = HashSet::new();
    let mut driven: HashSet<GateNetId> = netlist.inputs.iter().copied().collect();
    for cell in &netlist.cells {
        connected.extend(cell.inputs.iter().chain(&cell.outputs));
        connected.extend(cell.clock.iter().chain(cell.reset.iter()));
        driven.extend(&cell.outputs);
    }
    for id in connected.iter().chain(&netlist.outputs) {
        if !driven.contains(id) {
            problems.add(format!(
                "net `{}` is read but nothing drives it",
                netlist.nets[id.0 as usize].name
            ));
        }
    }

    let reference = |id: GateNetId| -> String {
        ports
            .reference
            .get(&id)
            .cloned()
            .unwrap_or_else(|| verilog_name(&netlist.nets[id.0 as usize].name))
    };

    let mut out = String::new();
    let _ = writeln!(
        out,
        "// Generated by SKALP: gate-level netlist on library {}",
        library.name
    );
    let _ = writeln!(out, "module {} (", verilog_name(&netlist.name));
    for (i, (direction, name, width)) in ports.declarations.iter().enumerate() {
        let range = match width {
            Some(width) => format!(" [{}:0]", width - 1),
            None => String::new(),
        };
        let comma = if i + 1 < ports.declarations.len() {
            ","
        } else {
            ""
        };
        let _ = writeln!(out, "    {direction}{range} {name}{comma}");
    }
    out.push_str(");\n\n");

    let mut wires: Vec<GateNetId> = connected
        .iter()
        .copied()
        .filter(|id| !ports.reference.contains_key(id))
        .collect();
    wires.sort_unstable_by_key(|id| id.0);
    let mut wire_names = HashSet::new();
    for id in &wires {
        let name = reference(*id);
        if !wire_names.insert(name.clone()) || port_names.contains(name.as_str()) {
            problems.add(format!("`{}` is the name of two nets", name.trim()));
        }
        let _ = writeln!(out, "    wire {name};");
    }
    out.push('\n');

    for cell in &netlist.cells {
        let Some(entry) = library.get_cell(&cell.cell_type) else {
            problems.add(format!(
                "no cell `{}` in library `{}`",
                cell.cell_type, library.name
            ));
            continue;
        };
        let connections = pin_connections(cell, entry);
        if connections.len() != connection_count(cell) {
            problems.add(format!(
                "`{}` has connections its cell has no pin for",
                cell.cell_type
            ));
        }
        let _ = writeln!(
            out,
            "    {} {} (",
            verilog_name(entry.physical_name()),
            instance_name(cell)
        );
        for (i, (pin, net)) in connections.iter().enumerate() {
            let comma = if i + 1 < connections.len() { "," } else { "" };
            let _ = writeln!(
                out,
                "        .{}({}){comma}",
                verilog_name(pin),
                reference(*net)
            );
        }
        out.push_str("    );\n");
    }
    out.push_str("endmodule\n");

    problems.finish()?;
    Ok(out)
}

/// A netlist as place and route sees it: instances of the library's
/// physical cells, the nets between their pins, and the module's ports,
/// all named as [`write_structural_verilog`] names them (a tool that reads
/// the Verilog and a placement of this view finds the same objects)
#[derive(Debug, Clone)]
pub struct PhysicalNetlist {
    /// The module's name
    pub name: String,
    /// Net names; instances and ports refer to a net by its index here
    pub nets: Vec<String>,
    /// The netlist's net behind each entry of `nets`
    pub net_ids: Vec<GateNetId>,
    /// The module's ports, one per bit
    pub ports: Vec<PhysicalPort>,
    /// The cells
    pub instances: Vec<PhysicalInstance>,
}

/// One bit of a module port
#[derive(Debug, Clone)]
pub struct PhysicalPort {
    /// `clk`, or `count[3]` for a bit of a bus
    pub name: String,
    /// An input of the module (an output otherwise)
    pub is_input: bool,
    /// Index of the port's net in [`PhysicalNetlist::nets`]
    pub net: usize,
}

/// One cell instance. Instance `i` of the view is cell `i` of the netlist.
#[derive(Debug, Clone)]
pub struct PhysicalInstance {
    /// Instance name (`U12`)
    pub name: String,
    /// The library cell placed (`sky130_fd_sc_hd__nand2_1`)
    pub cell: String,
    /// Signal pins and the net each connects to
    pub connections: Vec<(String, usize)>,
    /// The pin the cell is clocked on, as its library says (a LEF need
    /// not mark it: IHP's sg13g2 gives every pin `USE SIGNAL`)
    pub clock: Option<String>,
}

/// A name as a placement file (DEF) and the tools that read Verilog into
/// one have it: the characters that mean a bus bit or a level of hierarchy
/// there are escaped when they are part of the name itself
fn layout_name(name: &str) -> String {
    let mut out = String::with_capacity(name.len());
    for c in name.chars() {
        match c {
            '[' | ']' | '/' | '\\' => {
                out.push('\\');
                out.push(c);
            }
            c if c.is_whitespace() => out.push('_'),
            c => out.push(c),
        }
    }
    out
}

/// The netlist as place and route sees it (see [`PhysicalNetlist`])
///
/// The netlist must have been through [`fit_to_library`]. Fails on what
/// [`write_structural_verilog`] fails on.
pub fn physical_netlist(
    netlist: &GateNetlist,
    library: &TechLibrary,
) -> Result<PhysicalNetlist, Vec<String>> {
    let mut problems = Problems::default();
    let ports = Ports::of(netlist);

    let mut view = PhysicalNetlist {
        name: netlist.name.clone(),
        nets: Vec::new(),
        net_ids: Vec::new(),
        ports: Vec::new(),
        instances: Vec::with_capacity(netlist.cells.len()),
    };
    let mut index_of: HashMap<GateNetId, usize> = HashMap::new();
    let mut net_index = |id: GateNetId, view: &mut PhysicalNetlist| -> usize {
        *index_of.entry(id).or_insert_with(|| {
            let name = match ports.source_name.get(&id) {
                // A bit of a port declared as a bus keeps its brackets
                Some(source) => match bus_bit(source) {
                    Some((base, index)) if ports.reference[&id].ends_with(']') => {
                        format!("{}[{index}]", layout_name(base))
                    }
                    _ => layout_name(source),
                },
                None => layout_name(&netlist.nets[id.0 as usize].name),
            };
            view.nets.push(name);
            view.net_ids.push(id);
            view.nets.len() - 1
        })
    };

    for (is_input, nets) in [(true, &netlist.inputs), (false, &netlist.outputs)] {
        for id in nets {
            let net = net_index(*id, &mut view);
            view.ports.push(PhysicalPort {
                name: view.nets[net].clone(),
                is_input,
                net,
            });
        }
    }
    let mut port_names = HashSet::new();
    for port in &view.ports {
        if !port_names.insert(port.name.as_str()) {
            problems.add(format!("`{}` is the name of two ports", port.name));
        }
    }

    for cell in &netlist.cells {
        let Some(entry) = library.get_cell(&cell.cell_type) else {
            problems.add(format!(
                "no cell `{}` in library `{}`",
                cell.cell_type, library.name
            ));
            continue;
        };
        let connections = pin_connections(cell, entry);
        if connections.len() != connection_count(cell) {
            problems.add(format!(
                "`{}` has connections its cell has no pin for",
                cell.cell_type
            ));
        }
        let connections = connections
            .into_iter()
            .map(|(pin, net)| (pin.to_string(), net_index(net, &mut view)))
            .collect();
        view.instances.push(PhysicalInstance {
            name: instance_name(cell),
            cell: entry.physical_name().to_string(),
            connections,
            clock: cell
                .clock
                .and(entry.pins.as_ref())
                .and_then(|pins| pins.clock.clone()),
        });
    }

    let mut names = HashSet::new();
    for name in &view.nets {
        if !names.insert(name.as_str()) {
            problems.add(format!("`{name}` is the name of two nets"));
        }
    }

    problems.finish()?;
    Ok(view)
}

/// Where a clock of a netlist comes from
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ClockSource {
    /// A clock port (its net)
    Port(GateNetId),
    /// The output of a register (a cell index) that divides the clock
    /// `master` (an index into [`TimedDesign::clocks`]) by `ratio`
    Register {
        cell: usize,
        master: usize,
        ratio: u32,
    },
}

/// A clock of a netlist
#[derive(Debug, Clone, PartialEq)]
pub struct TimedClock {
    /// As the SDC file names it: the port, or the signal a divider drives
    pub name: String,
    pub period_ps: f64,
    /// Index into [`TimedDesign::groups`]
    pub group: usize,
    pub source: ClockSource,
}

/// A data port of a netlist and its timing outside the design
#[derive(Debug, Clone, PartialEq)]
pub struct TimedPort {
    pub net: GateNetId,
    /// As the Verilog names the port
    pub name: String,
    pub is_input: bool,
    /// The port does not change while the design runs: on no timed path
    pub is_static: bool,
    /// Its delay outside the design against each clock it is timed with
    pub delays: Vec<ClockDelay>,
    /// What drives an input from outside
    pub drive: PortDrive,
}

/// What drives an input port from outside the design
#[derive(Debug, Clone, PartialEq, Default)]
pub enum PortDrive {
    /// A perfect source: a clean step, whatever the port has to drive
    #[default]
    Ideal,
    /// An edge that takes this many picoseconds at the port, whatever
    /// the port has to drive (`set_input_transition`)
    Transition(f64),
    /// This library cell, with the port's net as its load
    /// (`set_driving_cell`)
    Cell(String),
}

/// The timing constraints of a netlist, settled on its clocks and ports:
/// what [`write_sdc`] writes for other tools, and what Skalp's own timing
/// analysis checks, so that both time the same thing
#[derive(Debug, Clone, PartialEq, Default)]
pub struct TimedDesign {
    /// Clock ports in the netlist's order, then the clocks divider
    /// registers make, each after the clock it divides
    pub clocks: Vec<TimedClock>,
    /// Clocks of one group keep a fixed phase to one another; clocks of
    /// different groups are asynchronous
    pub groups: Vec<Vec<usize>>,
    /// Input ports, then output ports; clock ports are not among them
    pub ports: Vec<TimedPort>,
}

impl TimedDesign {
    /// The constraints of a netlist. `Ok(None)` for a design with no
    /// clock port, and an error for a clock whose period is not known.
    pub fn of(
        netlist: &GateNetlist,
        constraints: &TimingConstraints,
    ) -> Result<Option<Self>, String> {
        if netlist.clocks.is_empty() {
            return Ok(None);
        }
        let ports = Ports::of(netlist);
        let port_of = |net: &GateNetId| {
            ports.reference[net]
                .trim_start_matches('\\')
                .trim_end()
                .to_string()
        };
        let mut timed = TimedDesign::default();
        // Groups as the source declares them; a clock it does not declare
        // stands alone
        let mut declared: Vec<Option<usize>> = Vec::new();
        for clock in &netlist.clocks {
            let source_name = ports.source_name[clock].as_str();
            let period_ps = constraints.period_ps(source_name).ok_or_else(|| {
                format!(
                    "clock `{source_name}` has no frequency: give its domain one (`'clk: \
                     100MHz`) or pass --library-frequency"
                )
            })?;
            let group = constraints.group(source_name);
            let index = timed.clocks.len();
            let position = declared
                .iter()
                .position(|of| group.is_some() && *of == group);
            let group = match position {
                Some(position) => {
                    timed.groups[position].push(index);
                    position
                }
                None => {
                    declared.push(group);
                    timed.groups.push(vec![index]);
                    timed.groups.len() - 1
                }
            };
            timed.clocks.push(TimedClock {
                name: port_of(clock),
                period_ps,
                group,
                source: ClockSource::Port(*clock),
            });
        }
        let reach = PortClocks::of(netlist);
        for &divider in &reach.dividers {
            let cell = &netlist.cells[divider];
            let output = cell.outputs[0];
            // The clock it divides: the one its own clock pin is on
            let master = cell
                .clock
                .and_then(|net| reach.clock_ports(net).into_iter().next())
                .filter(|&master| master < timed.clocks.len())
                .ok_or_else(|| {
                    format!(
                        "register `{}` drives a clock, but its own clock comes from no clock \
                         port",
                        netlist.nets[output.0 as usize].name
                    )
                })?;
            // As settled on the design's logic and named in its source
            // (`half`). A divider nothing was settled for is named after
            // its net and divides by what its flip-flop says, or by two,
            // the most a register can do: its output rises at most every
            // second period
            let net_name = &netlist.nets[output.0 as usize].name;
            let (name, ratio) = match constraints.made_clocks.get(net_name) {
                Some(made) => (made.name.clone(), made.ratio),
                None => (
                    ports
                        .reference
                        .get(&output)
                        .cloned()
                        .unwrap_or_else(|| verilog_name(net_name))
                        .trim_start_matches('\\')
                        .trim_end()
                        .to_string(),
                    match ff_timing_exception(cell) {
                        Some(TimingException::DividesClock(ratio)) if ratio >= 2 => ratio,
                        _ => 2,
                    },
                ),
            };
            // It keeps a fixed phase to the clock it is made from
            let group = timed.clocks[master].group;
            timed.groups[group].push(timed.clocks.len());
            timed.clocks.push(TimedClock {
                name,
                period_ps: timed.clocks[master].period_ps * ratio as f64,
                group,
                source: ClockSource::Register {
                    cell: divider,
                    master,
                    ratio,
                },
            });
        }

        let default_delay = default_io_delay();
        for (nets, is_input) in [(&netlist.inputs, true), (&netlist.outputs, false)] {
            for net in nets.iter().filter(|net| !netlist.clocks.contains(net)) {
                let declared = constraints.port(&ports.source_name[net]);
                // A static port is on no timed path, but a port with no
                // delay at all is reported as unconstrained by the tools
                // that check the constraints: it gets a delay of zero as
                // well
                let is_static = declared.is_some_and(|d| d.is_static);
                let own_clock = declared.and_then(|d| d.clock.as_ref()).and_then(|clock| {
                    netlist
                        .clocks
                        .iter()
                        .position(|net| ports.source_name[net] == *clock)
                });
                let clocks = match own_clock {
                    Some(clock) => vec![clock],
                    None => {
                        let reached = reach.reached_from(*net, is_input);
                        if reached.is_empty() {
                            (0..timed.clocks.len()).collect()
                        } else {
                            reached
                        }
                    }
                };
                let delay = declared
                    .and_then(|d| {
                        if is_input {
                            d.input_delay
                        } else {
                            d.output_delay
                        }
                    })
                    .unwrap_or(default_delay);
                let delay = if is_static {
                    IoDelay::exactly(DelayAmount::Picoseconds(0.0))
                } else {
                    delay
                };
                let delays: Vec<ClockDelay> = clocks
                    .into_iter()
                    .map(|clock| {
                        let period = timed.clocks[clock].period_ps;
                        (
                            clock,
                            delay.min.picoseconds(period).round() as i64,
                            delay.max.picoseconds(period).round() as i64,
                        )
                    })
                    .collect();
                timed.ports.push(TimedPort {
                    net: *net,
                    name: port_of(net),
                    is_input,
                    is_static,
                    delays,
                    drive: match declared.and_then(|d| d.input_transition_ps) {
                        _ if !is_input || is_static => PortDrive::Ideal,
                        Some(picoseconds) => PortDrive::Transition(picoseconds),
                        None => constraints
                            .driving_cell
                            .clone()
                            .map_or(PortDrive::Ideal, PortDrive::Cell),
                    },
                });
            }
        }
        Ok(Some(timed))
    }
}

/// Timing constraints for a netlist written by
/// [`write_structural_verilog`], as an SDC file. Static timing and place
/// and route tools read it beside the Verilog.
///
/// - A `create_clock` on every clock port, at the period of its domain.
/// - Clocks made from one another form a group; with several groups, a
///   `set_clock_groups -asynchronous` over them. A clock port the source
///   gives no domain is a group of its own.
/// - On every other port a `set_input_delay` or `set_output_delay`: the
///   delay the port declares, or [`default_io_delay`], against the clock
///   of the port's domain. A port with no domain is timed against the
///   clocks of the registers it reaches (every clock if it reaches none).
///   A delay declared as a range is written as its `-min` and `-max`.
/// - A `set_false_path` through every port declared `static`, which also
///   gets a delay of zero so that no port is left without one.
///
/// - For every flip-flop with a timing exception, the command that states
///   it on the flip-flop's pins: `set_false_path -to` its data pins for a
///   register declared `#[false_path]` or the first of a `#[cdc]`
///   synchronizer, `set_false_path -from` its clock pin for a quasi-static
///   one, `set_multicycle_path` (setup `N`, hold `N - 1`) for
///   `#[multicycle(N)]`, and `set_max_delay` for `#[max_delay(T)]`.
///
/// Ports, instances and pins are named as the Verilog names them. Returns `Ok(None)` for a
/// design with no clock port, which has nothing to constrain this way, and
/// an error for a clock whose period is not known.
pub fn write_sdc(
    netlist: &GateNetlist,
    library: &TechLibrary,
    constraints: &TimingConstraints,
) -> Result<Option<String>, String> {
    let Some(timed) = TimedDesign::of(netlist, constraints)? else {
        return Ok(None);
    };
    let mut out = String::from("# Generated by SKALP: timing constraints\n");
    // Whole picoseconds, written in nanoseconds
    let ns = |ps: f64| ps.round() / 1e3;

    for clock in &timed.clocks {
        let name = &clock.name;
        match clock.source {
            ClockSource::Port(_) => {
                // SDC is Tcl: braces keep a bus bit's brackets literal
                let _ = writeln!(
                    out,
                    "create_clock -name {{{name}}} -period {} [get_ports {{{name}}}]",
                    ns(clock.period_ps)
                );
            }
            // A register whose output clocks other registers makes a
            // clock of its own there, a whole number of its own clock's
            // periods long. The tools time nothing on it unless it is
            // declared.
            ClockSource::Register { cell, ratio, .. } => {
                let cell = &netlist.cells[cell];
                let entry = library.get_cell(&cell.cell_type).ok_or_else(|| {
                    format!("no cell `{}` in library `{}`", cell.cell_type, library.name)
                })?;
                let pin = |name: &str| {
                    let name = verilog_name(name);
                    format!(
                        "U{}/{}",
                        cell.id.0,
                        name.trim_start_matches('\\').trim_end()
                    )
                };
                let clock_pin = entry
                    .pins
                    .as_ref()
                    .and_then(|pins| pins.clock.as_deref())
                    .ok_or_else(|| format!("cell `{}` has no clock pin", cell.cell_type))?;
                let output_pin = entry
                    .outputs
                    .first()
                    .ok_or_else(|| format!("cell `{}` has no output pin", cell.cell_type))?;
                let _ = writeln!(
                    out,
                    "create_generated_clock -name {{{name}}} -source [get_pins {{{}}}] \
                     -divide_by {ratio} [get_pins {{{}}}]",
                    pin(clock_pin),
                    pin(output_pin)
                );
            }
        }
    }

    // No path from one group to another is to be timed as if their edges
    // were aligned (a crossing between two is a synchronizer, checked by
    // the CDC analysis)
    if timed.groups.len() > 1 {
        out.push_str("set_clock_groups -asynchronous");
        for members in &timed.groups {
            let names: Vec<&str> = members
                .iter()
                .map(|&clock| timed.clocks[clock].name.as_str())
                .collect();
            let _ = write!(out, " -group {{{}}}", names.join(" "));
        }
        out.push('\n');
    }

    for (command, path_end, is_input) in [
        ("set_input_delay", "-from", true),
        ("set_output_delay", "-to", false),
    ] {
        // Ports with the same delays against the same clocks share their
        // commands
        let mut together: Vec<(&[ClockDelay], Vec<&str>)> = Vec::new();
        let mut unchanging: Vec<&str> = Vec::new();
        for port in timed.ports.iter().filter(|p| p.is_input == is_input) {
            if port.is_static {
                unchanging.push(&port.name);
            }
            match together.iter_mut().find(|(of, _)| *of == port.delays) {
                Some((_, members)) => members.push(&port.name),
                None => together.push((&port.delays, vec![&port.name])),
            }
        }
        for (delays, members) in together {
            let members = members.join(" ");
            for (position, (clock, earliest, latest)) in delays.iter().copied().enumerate() {
                let add = if position > 0 { " -add_delay" } else { "" };
                let clock = &timed.clocks[clock].name;
                let bounds = if earliest == latest {
                    vec![("", latest)]
                } else {
                    vec![("-min ", earliest), ("-max ", latest)]
                };
                for (bound, ps) in bounds {
                    let _ = writeln!(
                        out,
                        "{command} {bound}{} -clock {{{clock}}}{add} [get_ports {{{members}}}]",
                        ns(ps as f64)
                    );
                }
            }
        }
        if !unchanging.is_empty() {
            let _ = writeln!(
                out,
                "set_false_path {path_end} [get_ports {{{}}}]",
                unchanging.join(" ")
            );
        }
    }
    // What drives the inputs: ports with the same drive share a command
    let mut driven: Vec<(&PortDrive, Vec<&str>)> = Vec::new();
    for port in timed.ports.iter().filter(|p| p.drive != PortDrive::Ideal) {
        match driven.iter_mut().find(|(of, _)| **of == port.drive) {
            Some((_, members)) => members.push(&port.name),
            None => driven.push((&port.drive, vec![&port.name])),
        }
    }
    for (drive, members) in driven {
        let members = members.join(" ");
        match drive {
            PortDrive::Ideal => {}
            PortDrive::Transition(picoseconds) => {
                let _ = writeln!(
                    out,
                    "set_input_transition {} [get_ports {{{members}}}]",
                    ns(*picoseconds)
                );
            }
            PortDrive::Cell(name) => {
                let (_, output) = driving_pins(library, name)?;
                let _ = writeln!(
                    out,
                    "set_driving_cell -lib_cell {name} -pin {output} [get_ports {{{members}}}]"
                );
            }
        }
    }
    write_register_exceptions(netlist, library, ns, &mut out)?;
    Ok(Some(out))
}

/// The input and the output pin of a cell that is to drive input ports:
/// a cell with one of each (a buffer or an inverter), so that nothing has
/// to say which of its pins is meant.
pub fn driving_pins<'a>(
    library: &'a TechLibrary,
    name: &str,
) -> Result<(&'a str, &'a str), String> {
    let cell = library
        .get_cell(name)
        .ok_or_else(|| format!("the library has no cell `{name}` to drive the inputs"))?;
    match (cell.inputs.as_slice(), cell.outputs.as_slice()) {
        ([input], [output]) => Ok((input.as_str(), output.as_str())),
        _ => Err(format!(
            "`{name}` cannot stand for what drives the inputs: it has {} inputs and {} outputs, \
             and a driving cell has one of each (a buffer or an inverter)",
            cell.inputs.len(),
            cell.outputs.len()
        )),
    }
}

/// The timing exceptions of the netlist's flip-flops, as the SDC commands
/// that name their pins: the data pins of a flip-flop whose incoming paths
/// are the exception, the clock pin of one whose outgoing paths are.
/// Flip-flops with the same exception share its commands.
fn write_register_exceptions(
    netlist: &GateNetlist,
    library: &TechLibrary,
    ns: impl Fn(f64) -> f64,
    out: &mut String,
) -> Result<(), String> {
    let mut exceptions: Vec<(TimingException, Vec<String>)> = Vec::new();
    for cell in &netlist.cells {
        let Some(exception) = ff_timing_exception(cell) else {
            continue;
        };
        // A divider's clock is declared with the clocks
        if matches!(exception, TimingException::DividesClock(_)) {
            continue;
        }
        let entry = library
            .get_cell(&cell.cell_type)
            .ok_or_else(|| format!("no cell `{}` in library `{}`", cell.cell_type, library.name))?;
        // As `write_structural_verilog` names the instance and its pins
        let pin = |name: &str| {
            let name = verilog_name(name);
            format!(
                "U{}/{}",
                cell.id.0,
                name.trim_start_matches('\\').trim_end()
            )
        };
        let pins: Vec<String> = match exception {
            TimingException::UntimedFrom => {
                let clock = entry.pins.as_ref().and_then(|pins| pins.clock.as_deref());
                clock.map(pin).into_iter().collect()
            }
            TimingException::UntimedTo
            | TimingException::Multicycle(_)
            | TimingException::MaxDelay(_)
            | TimingException::DividesClock(_) => entry
                .inputs
                .iter()
                .take(cell.inputs.len())
                .map(|name| pin(name))
                .collect(),
        };
        if pins.is_empty() {
            return Err(format!(
                "cell `{}` has no pin to put the timing exception of its register on",
                cell.cell_type
            ));
        }
        match exceptions.iter_mut().find(|(of, _)| *of == exception) {
            Some((_, members)) => members.extend(pins),
            None => exceptions.push((exception, pins)),
        }
    }
    for (exception, pins) in exceptions {
        let pins = format!("[get_pins {{{}}}]", pins.join(" "));
        match exception {
            TimingException::UntimedFrom => {
                let _ = writeln!(out, "set_false_path -from {pins}");
            }
            TimingException::UntimedTo => {
                let _ = writeln!(out, "set_false_path -to {pins}");
            }
            // The register loads every `cycles` periods: its data has that
            // long to arrive, and must still only hold past the edge that
            // launched it
            TimingException::Multicycle(cycles) => {
                let _ = writeln!(out, "set_multicycle_path {cycles} -setup -to {pins}");
                let _ = writeln!(
                    out,
                    "set_multicycle_path {} -hold -to {pins}",
                    cycles.saturating_sub(1)
                );
            }
            TimingException::MaxDelay(picoseconds) => {
                let _ = writeln!(out, "set_max_delay {} -to {pins}", ns(picoseconds as f64));
            }
            TimingException::DividesClock(_) => {}
        }
    }
    Ok(())
}

/// A port's delay against one clock: the clock (an index into the
/// netlist's clocks), then its earliest and latest value in picoseconds
pub type ClockDelay = (usize, i64, i64);

/// Which clocks time the registers a port's logic reaches. A clock is a
/// clock port (by its index in the netlist's clocks) or the output of a
/// divider register (after the ports, in the order of `dividers`).
struct PortClocks<'a> {
    netlist: &'a GateNetlist,
    /// Cells that read each net (data and reset pins)
    readers: HashMap<GateNetId, Vec<usize>>,
    /// The cell that drives each net
    driver: HashMap<GateNetId, usize>,
    /// Registers (cell indices) whose output is the clock of other
    /// registers, each after the divider its own clock comes from
    dividers: Vec<usize>,
}

impl<'a> PortClocks<'a> {
    fn of(netlist: &'a GateNetlist) -> Self {
        let mut readers: HashMap<GateNetId, Vec<usize>> = HashMap::new();
        let mut driver = HashMap::new();
        for (index, cell) in netlist.cells.iter().enumerate() {
            for net in cell.inputs.iter().chain(cell.reset.iter()) {
                readers.entry(*net).or_default().push(index);
            }
            for net in &cell.outputs {
                driver.insert(*net, index);
            }
        }
        let mut clocks = Self {
            netlist,
            readers,
            driver,
            dividers: Vec::new(),
        };
        // The registers behind other registers' clock pins, those nearest
        // the clock ports first: a divider of a divided clock comes after
        // the divider that makes that clock
        let mut pending: Vec<usize> = Vec::new();
        for cell in netlist.cells.iter().filter(|c| c.is_sequential()) {
            for source in cell.clock.map_or(Vec::new(), |net| clocks.sources(net).1) {
                if !pending.contains(&source) {
                    pending.push(source);
                }
            }
        }
        while !pending.is_empty() {
            let ready = |divider: &usize, placed: &[usize]| {
                let own = netlist.cells[*divider].clock;
                own.map_or(Vec::new(), |net| clocks.sources(net).1)
                    .iter()
                    .all(|source| placed.contains(source))
            };
            let next = pending
                .iter()
                .position(|divider| ready(divider, &clocks.dividers))
                // Dividers that clock one another in a ring: any order
                .unwrap_or(0);
            let divider = pending.remove(next);
            clocks.dividers.push(divider);
        }
        clocks
    }

    /// What is behind a register's clock net, through any gating logic:
    /// the clock ports (indices into `netlist.clocks`) and the registers
    /// (cell indices) whose outputs it comes from
    fn sources(&self, clock_net: GateNetId) -> (Vec<usize>, Vec<usize>) {
        let (mut ports, mut registers) = (Vec::new(), Vec::new());
        let mut seen = std::collections::HashSet::new();
        let mut stack = vec![clock_net];
        while let Some(net) = stack.pop() {
            if !seen.insert(net) {
                continue;
            }
            if let Some(port) = self.netlist.clocks.iter().position(|c| *c == net) {
                ports.push(port);
            } else if let Some(&index) = self.driver.get(&net) {
                let cell = &self.netlist.cells[index];
                if cell.is_sequential() {
                    registers.push(index);
                } else {
                    stack.extend(cell.inputs.iter().copied());
                }
            }
        }
        (ports, registers)
    }

    /// The clocks behind a register's clock net: clock ports, and the
    /// clocks divider registers make
    fn clock_ports(&self, clock_net: GateNetId) -> Vec<usize> {
        let (mut clocks, registers) = self.sources(clock_net);
        clocks.extend(registers.iter().filter_map(|register| {
            let position = self.dividers.iter().position(|d| d == register)?;
            Some(self.netlist.clocks.len() + position)
        }));
        clocks
    }

    /// Clocks of the registers that logic from an input port reaches
    /// (`forward`), or that an output port's logic reads, in clock order
    fn reached_from(&self, port: GateNetId, forward: bool) -> Vec<usize> {
        let mut found = std::collections::BTreeSet::new();
        let mut seen = std::collections::HashSet::new();
        let mut stack = vec![port];
        while let Some(net) = stack.pop() {
            if !seen.insert(net) {
                continue;
            }
            let cells: Vec<usize> = if forward {
                self.readers.get(&net).cloned().unwrap_or_default()
            } else {
                self.driver.get(&net).copied().into_iter().collect()
            };
            for cell in cells {
                let cell = &self.netlist.cells[cell];
                match cell.clock {
                    Some(clock) => found.extend(self.clock_ports(clock)),
                    None if forward => stack.extend(cell.outputs.iter().copied()),
                    None => stack.extend(cell.inputs.iter().copied()),
                }
            }
        }
        found.into_iter().collect()
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::gate_netlist::FF_TIMING_PARAM;
    use crate::liberty::{import_liberty, parse_liberty};

    const LIBRARY: &str = r#"
    library (demo) {
        cell ("demo__inv_1") {
            area : 3.75;
            pin (A) { direction : input; }
            pin (Y) { direction : output; function : "!A"; }
        }
        cell ("demo__mux2_1") {
            area : 11.0;
            pin (A0) { direction : input; }
            pin (A1) { direction : input; }
            pin (S) { direction : input; }
            pin (X) { direction : output; function : "(A0&!S) | (A1&S)"; }
        }
        cell ("demo__conb_1") {
            area : 3.75;
            pin (HI) { direction : output; function : "1"; }
            pin (LO) { direction : output; function : "0"; }
        }
        cell ("demo__dfxtp_1") {
            area : 20.0;
            ff (IQ, IQ_N) { clocked_on : "CLK"; next_state : "D"; }
            pin (CLK) { direction : input; }
            pin (D) { direction : input; }
            pin (Q) { direction : output; function : "IQ"; }
        }
        cell ("demo__dfrtp_1") {
            area : 25.0;
            ff (IQ, IQ_N) { clear : "!RESET_B"; clocked_on : "CLK"; next_state : "D"; }
            pin (CLK) { direction : input; }
            pin (D) { direction : input; }
            pin (RESET_B) { direction : input; }
            pin (Q) { direction : output; function : "IQ"; }
        }
    }"#;

    fn library() -> TechLibrary {
        import_liberty(&parse_liberty(LIBRARY).unwrap(), &[])
            .unwrap()
            .0
    }

    fn comb(
        netlist: &mut GateNetlist,
        kind: &str,
        function: CellFunction,
        inputs: Vec<GateNetId>,
        output: GateNetId,
    ) {
        let cell = Cell::new_comb(
            CellId(0),
            kind.into(),
            "demo".into(),
            0.0,
            kind.into(),
            inputs,
            vec![output],
        )
        .with_function(function);
        netlist.add_cell(cell);
    }

    fn flop(
        netlist: &mut GateNetlist,
        kind: &str,
        function: CellFunction,
        d: GateNetId,
        q: GateNetId,
        clk: GateNetId,
        reset: Option<GateNetId>,
    ) -> CellId {
        let cell = Cell::new_seq(
            CellId(0),
            kind.into(),
            "demo".into(),
            0.0,
            kind.into(),
            vec![d],
            vec![q],
            clk,
            reset,
        )
        .with_function(function);
        netlist.add_cell(cell)
    }

    /// Two reset flip-flops and a mux, with a bus output
    fn design() -> GateNetlist {
        let mut n = GateNetlist::new("top".into(), "demo".into());
        let clk = n.add_clock("clk".into());
        let rst = n.add_reset("rst".into());
        let sel = n.add_input("sel".into());
        let d = n.add_input("d".into());
        let q0 = n.add_output("q[0]".into());
        let q1 = n.add_output("q[1]".into());
        let next = n.add_net(GateNet::new(GateNetId(0), "top.next".into()));
        let one = n.add_net(GateNet::new(GateNetId(0), "const_1".into()));
        let tie = Cell::new_comb(
            CellId(0),
            "demo__conb_1:HI".into(),
            "demo".into(),
            0.0,
            "tie".into(),
            vec![],
            vec![one],
        )
        .with_function(CellFunction::TieHigh);
        n.add_cell(tie);
        comb(
            &mut n,
            "demo__mux2_1",
            CellFunction::Mux2,
            vec![sel, d, one],
            next,
        );
        flop(
            &mut n,
            "demo__dfrtp_1",
            CellFunction::DffR,
            next,
            q0,
            clk,
            Some(rst),
        );
        flop(
            &mut n,
            "demo__dfrtp_1",
            CellFunction::DffR,
            q0,
            q1,
            clk,
            Some(rst),
        );
        n
    }

    #[test]
    fn an_active_low_reset_pin_gets_the_inverted_reset_once() {
        let lib = library();
        let mut n = design();
        fit_to_library(&mut n, &lib).unwrap();

        let inverters: Vec<&Cell> = n
            .cells
            .iter()
            .filter(|c| c.function == Some(CellFunction::Inv))
            .collect();
        assert_eq!(inverters.len(), 1, "one inverter serves both flip-flops");
        let rst = n.get_net_id("rst").unwrap();
        assert_eq!(inverters[0].inputs, [rst]);
        let rst_n = inverters[0].outputs[0];
        for flop in n
            .cells
            .iter()
            .filter(|c| c.function == Some(CellFunction::DffR))
        {
            assert_eq!(flop.reset, Some(rst_n));
            assert_eq!(
                flop.parameters
                    .get(FF_RESET_ACTIVE_LOW_PARAM)
                    .map(String::as_str),
                Some("1")
            );
        }

        // Fitting again changes nothing
        let cells = n.cells.len();
        fit_to_library(&mut n, &lib).unwrap();
        assert_eq!(n.cells.len(), cells);
    }

    /// [`design`] with two more flip-flops that are never reset, built
    /// from the cell with a reset pin as the mapper builds them for a
    /// library with no other: their reset on the constant that keeps it
    /// off, and marked
    fn held() -> (GateNetlist, [CellId; 2]) {
        let mut n = design();
        let (clk, d) = (n.get_net_id("clk").unwrap(), n.get_net_id("d").unwrap());
        let zero = n.add_net(GateNet::new(GateNetId(0), "const_0".into()));
        let tie = Cell::new_comb(
            CellId(0),
            "demo__conb_1:LO".into(),
            "demo".into(),
            0.0,
            "tie_low".into(),
            vec![],
            vec![zero],
        )
        .with_function(CellFunction::TieLow);
        n.add_cell(tie);
        let mut ids = Vec::new();
        for name in ["plain[0]", "plain[1]"] {
            let q = n.add_output(name.into());
            let id = flop(
                &mut n,
                "demo__dfrtp_1",
                CellFunction::DffR,
                d,
                q,
                clk,
                Some(zero),
            );
            n.cells[id.0 as usize]
                .parameters
                .insert(FF_RESET_HELD_PARAM.into(), "1".into());
            ids.push(id);
        }
        (n, [ids[0], ids[1]])
    }

    #[test]
    fn a_reset_pin_held_off_gets_a_tie_cell_of_its_own() {
        let lib = library();
        let (mut n, _) = held();
        fit_to_library(&mut n, &lib).unwrap();
        // The cells were renumbered when the constant's cell went: find
        // the two by their outputs
        let flops: Vec<&Cell> = ["plain[0]", "plain[1]"]
            .iter()
            .map(|name| {
                let q = n.get_net_id(name).unwrap();
                n.cells.iter().find(|c| c.outputs == [q]).unwrap()
            })
            .collect();
        let mut nets = Vec::new();
        for flop in &flops {
            // An active-low pin: held off by a tie-high cell, and marked
            // so that nothing inverts it again
            let reset = flop.reset.expect("the pin is connected");
            let driver = n.nets[reset.0 as usize]
                .driver
                .expect("something drives it");
            let tie = &n.cells[driver.0 as usize];
            assert_eq!(tie.function, Some(CellFunction::TieHigh));
            assert_eq!(tie.cell_type, "demo__conb_1:HI");
            assert_eq!(
                flop.parameters
                    .get(FF_RESET_ACTIVE_LOW_PARAM)
                    .map(String::as_str),
                Some("1")
            );
            // Nothing else reads it
            let readers = n
                .cells
                .iter()
                .filter(|c| c.inputs.contains(&reset) || c.reset == Some(reset))
                .count();
            assert_eq!(readers, 1);
            nets.push(reset);
        }
        // One tie cell for each
        assert_ne!(nets[0], nets[1]);
        // The constant they were on has no reader left, and its cell is
        // gone; the design's own reset still gets its one inverter
        assert!(!n
            .cells
            .iter()
            .any(|c| c.function == Some(CellFunction::TieLow)));
        let inverters = n
            .cells
            .iter()
            .filter(|c| c.function == Some(CellFunction::Inv))
            .count();
        assert_eq!(inverters, 1);
    }

    #[test]
    fn a_reset_pin_cannot_be_held_off_without_a_tie_cell_or_left_open() {
        // The library without its tie cell
        let lib = import_liberty(
            &parse_liberty(LIBRARY).unwrap(),
            &["demo__conb_1".to_string()],
        )
        .unwrap()
        .0;
        let mut n = GateNetlist::new("top".into(), "demo".into());
        let (clk, d) = (n.add_clock("clk".into()), n.add_input("d".into()));
        let q = n.add_output("q".into());
        let zero = n.add_net(GateNet::new(GateNetId(0), "const_0".into()));
        let id = flop(
            &mut n,
            "demo__dfrtp_1",
            CellFunction::DffR,
            d,
            q,
            clk,
            Some(zero),
        );
        n.cells[id.0 as usize]
            .parameters
            .insert(FF_RESET_HELD_PARAM.into(), "1".into());
        let errors = fit_to_library(&mut n, &lib).unwrap_err();
        assert!(
            errors
                .iter()
                .any(|e| e.contains("no flip-flop without a reset and no tie-high cell")),
            "{errors:?}"
        );

        // A cell with a reset pin and nothing on it
        let lib = library();
        let mut n = design();
        let (clk, d) = (n.get_net_id("clk").unwrap(), n.get_net_id("d").unwrap());
        let q = n.add_output("extra".into());
        flop(&mut n, "demo__dfrtp_1", CellFunction::DffR, d, q, clk, None);
        let errors = fit_to_library(&mut n, &lib).unwrap_err();
        assert!(
            errors
                .iter()
                .any(|e| e.contains("has a reset pin, and nothing is connected to it")),
            "{errors:?}"
        );
    }

    #[test]
    fn a_reset_that_was_already_inverted_loses_its_inverter() {
        let lib = library();
        let mut n = GateNetlist::new("top".into(), "demo".into());
        let clk = n.add_clock("clk".into());
        let rst_n = n.add_reset("rst_n".into());
        let d = n.add_input("d".into());
        let q = n.add_output("q".into());
        let rst = n.add_net(GateNet::new(GateNetId(0), "rst".into()));
        comb(&mut n, "demo__inv_1", CellFunction::Inv, vec![rst_n], rst);
        flop(
            &mut n,
            "demo__dfrtp_1",
            CellFunction::DffR,
            d,
            q,
            clk,
            Some(rst),
        );

        fit_to_library(&mut n, &lib).unwrap();
        assert!(n
            .cells
            .iter()
            .all(|c| c.function != Some(CellFunction::Inv)));
        assert_eq!(n.cells.len(), 1);
        assert_eq!(n.cells[0].reset, Some(rst_n));
    }

    #[test]
    fn writes_real_cell_and_pin_names() {
        let lib = library();
        let mut n = design();
        fit_to_library(&mut n, &lib).unwrap();
        let verilog = write_structural_verilog(&n, &lib).unwrap();

        assert!(verilog.contains("module top ("), "{verilog}");
        assert!(verilog.contains("    input clk,"), "{verilog}");
        assert!(verilog.contains("    output [1:0] q\n"), "{verilog}");
        // A name with a dot is escaped; a plain one is not
        assert!(verilog.contains("    wire \\top.next ;"), "{verilog}");
        assert!(verilog.contains("    wire const_1;"), "{verilog}");
        // The tie entry instantiates the physical cell, by its own output
        assert!(
            verilog.contains("demo__conb_1 U0 (\n        .HI(const_1)\n    );"),
            "{verilog}"
        );
        // Mux2 lists [sel, d0, d1]: S, A0, A1 on this cell
        assert!(
            verilog.contains(
                ".S(sel),\n        .A0(d),\n        .A1(const_1),\n        .X(\\top.next )"
            ),
            "{verilog}"
        );
        assert!(
            verilog.contains(
                ".D(\\top.next ),\n        .CLK(clk),\n        .RESET_B(rst_n),\n        .Q(q[0])"
            ),
            "{verilog}"
        );
        assert!(verilog.trim_end().ends_with("endmodule"));
    }

    #[test]
    fn declared_clocks_and_port_delays_go_into_the_constraints() {
        use crate::timing_constraints::{ClockConstraint, PortConstraint};
        let mut n = design();
        let slow = n.add_input("clk_slow".into());
        n.clocks.push(slow);
        let other = n.add_input("clk_other".into());
        n.clocks.push(other);
        let clock = |port: &str, period_ps: f64, group| ClockConstraint {
            port: port.into(),
            period_ps: Some(period_ps),
            group,
        };
        let mut constraints = TimingConstraints {
            // `clk_slow` is made from `clk`; `clk_other` is unrelated
            clocks: vec![
                clock("clk", 5_000.0, 0),
                clock("clk_slow", 10_000.0, 0),
                clock("clk_other", 8_000.0, 1),
            ],
            ..TimingConstraints::default()
        };
        let on = |clock: &str| PortConstraint {
            clock: Some(clock.into()),
            ..PortConstraint::default()
        };
        constraints.ports.insert(
            "d".into(),
            PortConstraint {
                input_delay: Some(IoDelay {
                    min: DelayAmount::Picoseconds(500.0),
                    max: DelayAmount::Picoseconds(3_000.0),
                }),
                ..on("clk")
            },
        );
        constraints.ports.insert(
            "sel".into(),
            PortConstraint {
                is_static: true,
                ..PortConstraint::default()
            },
        );
        // A share of the period is a share of the port's own clock's
        constraints.ports.insert(
            "q".into(),
            PortConstraint {
                output_delay: Some(IoDelay::exactly(DelayAmount::ShareOfPeriod(0.3))),
                ..on("clk_slow")
            },
        );
        assert_eq!(
            write_sdc(&n, &library(), &constraints).unwrap().unwrap(),
            "# Generated by SKALP: timing constraints\n\
             create_clock -name {clk} -period 5 [get_ports {clk}]\n\
             create_clock -name {clk_slow} -period 10 [get_ports {clk_slow}]\n\
             create_clock -name {clk_other} -period 8 [get_ports {clk_other}]\n\
             set_clock_groups -asynchronous -group {clk clk_slow} -group {clk_other}\n\
             set_input_delay 1 -clock {clk} [get_ports {rst}]\n\
             set_input_delay 0 -clock {clk} [get_ports {sel}]\n\
             set_input_delay -min 0.5 -clock {clk} [get_ports {d}]\n\
             set_input_delay -max 3 -clock {clk} [get_ports {d}]\n\
             set_false_path -from [get_ports {sel}]\n\
             set_output_delay 3 -clock {clk_slow} [get_ports {q[0] q[1]}]\n"
        );

        // A clock with no period cannot be constrained
        constraints.clocks[2].period_ps = None;
        assert_eq!(
            write_sdc(&n, &library(), &constraints).unwrap_err(),
            "clock `clk_other` has no frequency: give its domain one (`'clk: 100MHz`) or pass \
             --library-frequency"
        );
    }

    #[test]
    fn a_flip_flops_timing_exception_is_stated_on_its_pins() {
        let lib = library();
        let mut n = design();
        fit_to_library(&mut n, &lib).unwrap();
        let flops: Vec<usize> = n
            .cells
            .iter()
            .enumerate()
            .filter(|(_, c)| c.clock.is_some())
            .map(|(i, _)| i)
            .collect();
        let sdc_with = |first: TimingException, second: TimingException| {
            let mut n = n.clone();
            for (flop, exception) in flops.iter().zip([first, second]) {
                n.cells[*flop]
                    .parameters
                    .insert(FF_TIMING_PARAM.to_string(), exception.param());
            }
            let sdc = write_sdc(&n, &lib, &TimingConstraints::uniform(10_000.0))
                .unwrap()
                .unwrap();
            // What follows the clock and the port delays
            sdc.lines()
                .filter(|l| {
                    l.starts_with("set_false_path")
                        || l.contains("_path ")
                        || l.starts_with("set_max_delay")
                })
                .map(|l| format!("{l}\n"))
                .collect::<String>()
        };
        let (a, b) = (n.cells[flops[0]].id.0, n.cells[flops[1]].id.0);

        // Into a register: its data pin; out of one: its clock pin
        assert_eq!(
            sdc_with(TimingException::UntimedTo, TimingException::UntimedFrom),
            format!(
                "set_false_path -to [get_pins {{U{a}/D}}]\n\
                 set_false_path -from [get_pins {{U{b}/CLK}}]\n"
            )
        );
        // Flip-flops with one exception share its commands
        assert_eq!(
            sdc_with(
                TimingException::Multicycle(4),
                TimingException::Multicycle(4)
            ),
            format!(
                "set_multicycle_path 4 -setup -to [get_pins {{U{a}/D U{b}/D}}]\n\
                 set_multicycle_path 3 -hold -to [get_pins {{U{a}/D U{b}/D}}]\n"
            )
        );
        let bounded = sdc_with(
            TimingException::MaxDelay(1250),
            TimingException::MaxDelay(800),
        );
        assert!(
            bounded.contains(&format!("set_max_delay 1.25 -to [get_pins {{U{a}/D}}]\n")),
            "{bounded}"
        );
        assert!(
            bounded.contains(&format!("set_max_delay 0.8 -to [get_pins {{U{b}/D}}]\n")),
            "{bounded}"
        );
    }

    /// A divider of a divider: each is declared from the clock on its own
    /// clock pin, the first one first whatever the order of the cells, and
    /// the registers on the last one are timed at its period. A divider
    /// that states its ratio is believed; one that does not halves.
    #[test]
    fn a_chain_of_divider_registers_is_declared_master_first() {
        let lib = library();
        let mut n = GateNetlist::new("top".into(), "demo".into());
        let clk = n.add_clock("clk".into());
        let d = n.add_input("d".into());
        let q = n.add_output("q".into());
        let half = n.add_net(GateNet::new(GateNetId(0), "top.half".into()));
        let half_n = n.add_net(GateNet::new(GateNetId(0), "top.half_n".into()));
        let slow = n.add_net(GateNet::new(GateNetId(0), "top.slow".into()));
        let slow_n = n.add_net(GateNet::new(GateNetId(0), "top.slow_n".into()));
        // Cells in the order that would be wrong: user, second, first
        flop(&mut n, "demo__dfxtp_1", CellFunction::Dff, d, q, slow, None);
        let second = flop(
            &mut n,
            "demo__dfxtp_1",
            CellFunction::Dff,
            slow_n,
            slow,
            half,
            None,
        );
        let first = flop(
            &mut n,
            "demo__dfxtp_1",
            CellFunction::Dff,
            half_n,
            half,
            clk,
            None,
        );
        comb(&mut n, "demo__inv_1", CellFunction::Inv, vec![half], half_n);
        comb(&mut n, "demo__inv_1", CellFunction::Inv, vec![slow], slow_n);
        let position = n.cells.iter().position(|c| c.id == second).unwrap();
        n.cells[position].parameters.insert(
            FF_TIMING_PARAM.to_string(),
            TimingException::DividesClock(3).param(),
        );
        let (first, second) = (first.0, second.0);
        assert_eq!(
            write_sdc(&n, &lib, &TimingConstraints::uniform(10_000.0))
                .unwrap()
                .unwrap(),
            format!(
                "# Generated by SKALP: timing constraints\n\
                 create_clock -name {{clk}} -period 10 [get_ports {{clk}}]\n\
                 create_generated_clock -name {{top.half}} -source [get_pins {{U{first}/CLK}}] \
                 -divide_by 2 [get_pins {{U{first}/Q}}]\n\
                 create_generated_clock -name {{top.slow}} -source [get_pins {{U{second}/CLK}}] \
                 -divide_by 3 [get_pins {{U{second}/Q}}]\n\
                 set_input_delay 12 -clock {{top.slow}} [get_ports {{d}}]\n\
                 set_output_delay 12 -clock {{top.slow}} [get_ports {{q}}]\n"
            )
        );
    }

    #[test]
    fn writes_a_clock_constraint_for_each_clock_port() {
        let n = design();
        // A fifth of the period outside the design on each data port
        assert_eq!(
            write_sdc(&n, &library(), &TimingConstraints::uniform(12_500.0))
                .unwrap()
                .unwrap(),
            "# Generated by SKALP: timing constraints\n\
             create_clock -name {clk} -period 12.5 [get_ports {clk}]\n\
             set_input_delay 2.5 -clock {clk} [get_ports {rst sel d}]\n\
             set_output_delay 2.5 -clock {clk} [get_ports {q[0] q[1]}]\n"
        );
        // Two clock ports are two domains. A port is timed against the
        // clock of the registers it reaches, and against both where it
        // reaches none (a path straight from input to output).
        let mut two = design();
        let other = two.add_input("clk_b".into());
        two.clocks.push(other);
        let through = two.add_input("through".into());
        let out = two.add_output("out".into());
        let inverter = Cell::new_comb(
            CellId(0),
            "demo__inv_1".into(),
            "demo".into(),
            0.0,
            "through".into(),
            vec![through],
            vec![out],
        )
        .with_function(CellFunction::Inv);
        two.add_cell(inverter);
        assert_eq!(
            write_sdc(&two, &library(), &TimingConstraints::uniform(10_000.0))
                .unwrap()
                .unwrap(),
            "# Generated by SKALP: timing constraints\n\
             create_clock -name {clk} -period 10 [get_ports {clk}]\n\
             create_clock -name {clk_b} -period 10 [get_ports {clk_b}]\n\
             set_clock_groups -asynchronous -group {clk} -group {clk_b}\n\
             set_input_delay 2 -clock {clk} [get_ports {rst sel d}]\n\
             set_input_delay 2 -clock {clk} [get_ports {through}]\n\
             set_input_delay 2 -clock {clk_b} -add_delay [get_ports {through}]\n\
             set_output_delay 2 -clock {clk} [get_ports {q[0] q[1]}]\n\
             set_output_delay 2 -clock {clk} [get_ports {out}]\n\
             set_output_delay 2 -clock {clk_b} -add_delay [get_ports {out}]\n"
        );
        let mut combinational = GateNetlist::new("top".into(), "demo".into());
        combinational.add_input("a".into());
        assert_eq!(
            write_sdc(
                &combinational,
                &library(),
                &TimingConstraints::uniform(10_000.0)
            )
            .unwrap(),
            None
        );
    }

    #[test]
    fn refuses_what_the_library_cannot_build() {
        let lib = library();

        let mut n = design();
        let (clk, d) = (n.get_net_id("clk").unwrap(), n.get_net_id("d").unwrap());
        let q = n.add_output("extra".into());
        flop(&mut n, "DFFE_X1", CellFunction::DffE, d, q, clk, None);
        let errors = fit_to_library(&mut n, &lib).unwrap_err();
        assert!(
            errors.iter().any(|e| e.contains("no cell `DFFE_X1`")),
            "{errors:?}"
        );

        let mut n = design();
        let q = n.add_output("extra".into());
        let id = flop(&mut n, "demo__dfxtp_1", CellFunction::Dff, d, q, clk, None);
        n.cells[id.0 as usize]
            .parameters
            .insert(FF_INIT_PARAM.into(), "1".into());
        let warnings = fit_to_library(&mut n, &lib).unwrap();
        assert!(
            warnings
                .iter()
                .any(|w| w.contains("1 register bits start at 1")),
            "{warnings:?}"
        );

        let mut n = design();
        let q = n.add_output("extra".into());
        let id = flop(&mut n, "demo__dfxtp_1", CellFunction::Dff, d, q, clk, None);
        n.cells[id.0 as usize]
            .parameters
            .insert(FF_CLOCK_EDGE_PARAM.into(), FF_CLOCK_FALLING.into());
        let errors = fit_to_library(&mut n, &lib).unwrap_err();
        assert!(
            errors.iter().any(|e| e.contains("falling clock edge")),
            "{errors:?}"
        );

        // A plain flip-flop cell cannot take a reset
        let mut n = design();
        let (q, rst) = (n.add_output("extra".into()), n.get_net_id("rst").unwrap());
        flop(
            &mut n,
            "demo__dfxtp_1",
            CellFunction::Dff,
            d,
            q,
            clk,
            Some(rst),
        );
        let errors = fit_to_library(&mut n, &lib).unwrap_err();
        assert!(
            errors.iter().any(|e| e.contains("no reset pin")),
            "{errors:?}"
        );
    }

    #[test]
    fn a_generic_cell_becomes_the_library_cell_of_its_function() {
        let lib = library();
        let mut n = design();
        n.add_tie_cell("zero", 0);
        let (zero, y) = (n.get_net_id("zero").unwrap(), n.add_output("y".into()));
        comb(&mut n, "INV_X1", CellFunction::Inv, vec![zero], y);
        fit_to_library(&mut n, &lib).unwrap();
        let verilog = write_structural_verilog(&n, &lib).unwrap();
        assert!(verilog.contains(".LO(zero)"), "{verilog}");
        assert!(verilog.contains("demo__inv_1 U"), "{verilog}");
        assert!(
            !verilog.contains("TIE0_X1") && !verilog.contains("INV_X1"),
            "{verilog}"
        );
    }

    #[test]
    fn ports_of_a_flattened_hierarchy_keep_their_own_names() {
        let lib = library();
        let mut n = GateNetlist::new("top_design".into(), "demo".into());
        let clk = n.add_clock("top.clk".into());
        let d = n.add_input("top.d[0]".into());
        let q = n.add_output("top.q[0]".into());
        let inner = n.add_net(GateNet::new(GateNetId(0), "top.u1.x".into()));
        comb(&mut n, "demo__inv_1", CellFunction::Inv, vec![d], inner);
        flop(
            &mut n,
            "demo__dfxtp_1",
            CellFunction::Dff,
            inner,
            q,
            clk,
            None,
        );
        fit_to_library(&mut n, &lib).unwrap();
        let verilog = write_structural_verilog(&n, &lib).unwrap();
        assert!(verilog.contains("    input clk,"), "{verilog}");
        assert!(verilog.contains("    input [0:0] d,"), "{verilog}");
        assert!(verilog.contains("    output [0:0] q\n"), "{verilog}");
        assert!(verilog.contains(".A(d[0])"), "{verilog}");
        assert!(verilog.contains("wire \\top.u1.x ;"), "{verilog}");
        assert_eq!(
            write_sdc(&n, &library(), &TimingConstraints::uniform(10_000.0))
                .unwrap()
                .unwrap()
                .lines()
                .nth(1)
                .unwrap(),
            "create_clock -name {clk} -period 10 [get_ports {clk}]"
        );
    }

    #[test]
    fn refuses_to_write_a_net_nothing_drives() {
        let lib = library();
        let mut n = design();
        let floating = n.add_net(GateNet::new(GateNetId(0), "floating".into()));
        let y = n.add_output("y".into());
        comb(&mut n, "demo__inv_1", CellFunction::Inv, vec![floating], y);
        fit_to_library(&mut n, &lib).unwrap();
        let errors = write_structural_verilog(&n, &lib).unwrap_err();
        assert!(
            errors
                .iter()
                .any(|e| e.contains("`floating` is read but nothing drives it")),
            "{errors:?}"
        );
    }

    #[test]
    fn names_that_are_not_identifiers_are_escaped() {
        assert_eq!(verilog_name("clk"), "clk");
        assert_eq!(verilog_name("top.u1.n3"), "\\top.u1.n3 ");
        assert_eq!(verilog_name("count[3]"), "\\count[3] ");
        assert_eq!(verilog_name("wire"), "\\wire ");
        assert_eq!(verilog_name("3x"), "\\3x ");
    }
}
