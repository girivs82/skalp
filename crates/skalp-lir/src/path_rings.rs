//! Ring oscillators through a design's own paths, for measuring their delay
//! on a chip.
//!
//! A bundled-data async block's matched delays are sized from the timing
//! model. To check that model against one chip, a separate *ring build*
//! closes each of a block's slowest data paths into a ring oscillator while
//! keeping the path's cells, their sites and (with the router's route hints)
//! their routes: the ring then runs at the speed of the very wires and cells
//! the product build uses, on that die.
//!
//! [`build_path_rings`] makes that netlist from three parts:
//!
//! - the product's gate netlist, from which each path's cells are copied
//!   with their paths (so a placement from the product build places them
//!   where they were) and each net between them keeps its name (so the
//!   product's routes can be given as hints);
//! - the paths, as a list of hops (cell, input pin, output pin);
//! - a controller netlist with an input that counts the rings' oscillation
//!   and an output bus with one enable per ring.
//!
//! Every hop is made to pass its path input on to its path output whatever
//! the cell's other inputs do:
//!
//! - a look-up table is given a new truth table that copies the path input
//!   (its input-to-output delay depends on the pin, not on the table), and
//!   its other inputs are tied low;
//! - any other cell (a carry cell, a multiplier) keeps its function, and its
//!   other inputs are tied to constants found by search that make the output
//!   follow the input. An input the netlist cannot set (a carry cell's carry
//!   in, wired to the cell below it) must not matter: the constants have to
//!   work for either value of it.
//!
//! Each ring is closed by one new look-up table from the last hop's output
//! back to the path's start net, gated by the ring's enable: a NAND when the
//! path itself does not invert (so the loop inverts once), an AND when it
//! does. A disabled ring stands still. The rings' start nets, each gated by
//! its enable, are ORed into the controller's counting input, so the
//! controller counts whichever ring it has enabled.

use crate::gate_netlist::{Cell, CellId, GateNet, GateNetId, GateNetlist};
use crate::primitive_eval::{evaluate_primitive, primitive_for_cell};
use crate::tech_library::CellFunction;
use serde::{Deserialize, Serialize};
use std::collections::{HashMap, HashSet};

/// One cell a path passes through
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct RingHop {
    /// The cell's hierarchical path in the product netlist
    pub cell: String,
    /// The input pin the path enters by
    pub input: usize,
    /// The output pin it leaves by
    pub output: usize,
}

/// A path to close into a ring
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct RingPath {
    /// A name for reports (the block and the check the path came from)
    pub name: String,
    /// The net the path starts from, which drives the first hop
    pub start_net: String,
    /// The cells it passes, in order
    pub hops: Vec<RingHop>,
    /// Instead of a path: the matched delay (its AND cell's path) to ring
    /// in place, in a replica build (see [`build_replica_rings`])
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub in_place_delay: Option<String>,
}

/// Where the controller connects
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct RingController {
    /// The controller's input that counts the enabled ring's oscillation
    pub osc_input: String,
    /// The controller's output bus of ring enables (`NAME[k]` for ring k)
    pub enable_output: String,
}

/// A ring in a built netlist
#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub struct BuiltRing {
    /// Its enable bit
    pub index: usize,
    /// The path's name
    pub name: String,
    /// The net the closing gate drives (the path's start net): it changes
    /// twice per period while the ring runs
    pub tap_net: String,
    /// The path's cells
    pub hops: usize,
    /// How many of them invert
    pub inverting_hops: usize,
    /// The closing gate: `nand` or `and`
    pub closing: String,
    /// Look-up tables given a copying truth table
    pub retabled: usize,
    /// Other cells' inputs tied to constants, as (cell, input, value)
    pub ties: Vec<(String, usize, bool)>,
}

/// A path left out, and why
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct SkippedPath {
    /// The path's name
    pub name: String,
    /// Why it was left out
    pub reason: String,
}

/// The ring build's netlist and what it holds
#[derive(Debug, Clone)]
pub struct PathRings {
    /// The controller with the rings in it
    pub netlist: GateNetlist,
    /// The rings, by enable bit
    pub rings: Vec<BuiltRing>,
    /// The paths left out
    pub skipped: Vec<SkippedPath>,
    /// The matched delays to ring in place (a replica build joins them)
    pub in_place: Vec<InPlaceRing>,
}

/// A matched delay rung in place, as [`build`] leaves it for
/// [`build_replica_rings`] to join
#[derive(Debug, Clone)]
pub struct InPlaceRing {
    /// Its enable bit
    pub index: usize,
    /// The delay's AND cell's path
    pub delay: String,
    /// The controller's enable net for it
    pub enable: GateNetId,
    /// The net the counting OR reads for it, joined to the delay's first
    /// stage
    pub osc: GateNetId,
}

/// The controller output that rings the delays rung in place: high some
/// time after a ring's enable rises (the enable parks the delay's block),
/// low with it
pub const RING_ON_OUTPUT: &str = "ring_on";

/// What the controller's cell paths and net names start with in the ring
/// netlist (`ring_ctl.top.clk`)
pub const CONTROLLER_PREFIX: &str = "ring_ctl.";

/// Prefix of a replica ring's cells and nets, followed by the ring's
/// number and a dot (see [`build_replica_rings`])
pub const REPLICA_PREFIX: &str = "path_rings.replica";

/// A carry cell's carry-in pin: `[A0, B0, C0, D0, A1, B1, C1, D1, CIN]`
const CARRY_IN: usize = 8;
/// A carry cell's carry-out pin: `[S0, S1, COUT]`
const CARRY_OUT: usize = 2;

/// What a carry cell's carry in is when the path does not enter by it. It
/// comes from the cell below on the carry chain's own wire, whatever sits
/// there, so the netlist cannot simply tie it.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum CarryIn {
    /// Not known: the constants must work for either value
    Unknown,
    /// Held at this value (the design ties it)
    Fixed(bool),
    /// Whatever the search picks: the cell below is added to hold it
    Free,
}

/// The carry cell below `cell` on its chain, from which its carry in comes
fn carry_source<'a>(product: &'a GateNetlist, cell: &Cell) -> Option<&'a Cell> {
    let net = &product.nets[cell.inputs.get(CARRY_IN)?.0 as usize];
    let driver = &product.cells[net.driver?.0 as usize];
    (driver.function == Some(CellFunction::Ccu2) && net.driver_pin == Some(CARRY_OUT))
        .then_some(driver)
}

/// Truth tables (INIT0, INIT1) and input values that make a carry cell's
/// carry out `value` whatever its own carry in: its upper half neither
/// propagates (the table at the row its inputs select is 0) nor, for 0,
/// generates. The generate bit is read from the table's row of A, B and C
/// (D at 0), so D1 = 1 moves the propagate row away from it.
fn carry_holding(value: bool) -> (u16, u16, [bool; 9]) {
    let mut inputs = [false; 9];
    if value {
        inputs[7] = true; // D1
        (0, 0x0001, inputs)
    } else {
        (0, 0, inputs)
    }
}

/// A truth table over `inputs` inputs whose output copies input `pin`
fn copying_table(pin: usize, inputs: usize) -> u64 {
    let rows = 1usize << inputs.clamp(4, 6);
    (0..rows)
        .filter(|row| (row >> pin) & 1 == 1)
        .fold(0u64, |table, row| table | (1u64 << row))
}

/// How a hop passes its input on, once sensitised
#[derive(Debug, Clone, PartialEq, Eq)]
struct Sensitised {
    /// A copying truth table to give the cell
    table: Option<u64>,
    /// Constant for each input other than the path's (None: left as the
    /// unsettable input it is, or the path input itself)
    constants: Vec<Option<bool>>,
    /// The output is the inverse of the input
    inverts: bool,
}

/// Small deterministic generator for the search's random assignments
struct Lcg(u64);
impl Lcg {
    fn next_bit(&mut self) -> bool {
        self.0 = self
            .0
            .wrapping_mul(6364136223846793005)
            .wrapping_add(1442695040888963407);
        (self.0 >> 33) & 1 == 1
    }
}

/// Make `cell` pass input `pin` to output `out`
fn sensitise(cell: &Cell, pin: usize, out: usize, carry: CarryIn) -> Result<Sensitised, String> {
    let n = cell.inputs.len();
    if pin >= n || out >= cell.outputs.len() {
        return Err(format!(
            "has {n} inputs and {} outputs, not input {pin} and output {out}",
            cell.outputs.len()
        ));
    }
    if cell.clock.is_some() {
        return Err("is a register or latch".into());
    }
    if cell.lut_init.is_some() {
        let mut constants = vec![Some(false); n];
        constants[pin] = None;
        return Ok(Sensitised {
            table: Some(copying_table(pin, n)),
            constants,
            inverts: false,
        });
    }
    let primitive = primitive_for_cell(cell);
    let is_carry = cell.function == Some(CellFunction::Ccu2) && pin != CARRY_IN;
    let (unknown, fixed) = match carry {
        CarryIn::Unknown if is_carry => (vec![CARRY_IN], None),
        CarryIn::Fixed(v) if is_carry => (Vec::new(), Some(v)),
        _ => (Vec::new(), None),
    };
    let side: Vec<usize> = (0..n)
        .filter(|&i| i != pin && !unknown.contains(&i) && !(fixed.is_some() && i == CARRY_IN))
        .collect();
    // The output for each value of the path input, under every value of the
    // unsettable inputs: Some(inverts) if it always follows the same way
    let follows = |values: &[bool]| -> Option<bool> {
        let mut way = None;
        for u in 0..(1usize << unknown.len()) {
            let mut inputs = vec![false; n];
            for (&i, &v) in side.iter().zip(values) {
                inputs[i] = v;
            }
            for (j, &i) in unknown.iter().enumerate() {
                inputs[i] = (u >> j) & 1 == 1;
            }
            if let Some(v) = fixed {
                inputs[CARRY_IN] = v;
            }
            inputs[pin] = false;
            let low = *evaluate_primitive(&primitive, &inputs).get(out)?;
            inputs[pin] = true;
            let high = *evaluate_primitive(&primitive, &inputs).get(out)?;
            if low == high || way.is_some_and(|w| w != low) {
                return None;
            }
            way = Some(low);
        }
        way
    };
    let s = side.len();
    let mut candidates: Vec<Vec<bool>> = vec![vec![false; s], vec![true; s]];
    for base in [false, true] {
        for i in 0..s {
            let mut v = vec![base; s];
            v[i] = !base;
            candidates.push(v);
        }
    }
    if s <= 12 {
        candidates.extend((0..1usize << s).map(|m| (0..s).map(|i| (m >> i) & 1 == 1).collect()));
    } else {
        let mut lcg = Lcg(0x5eed ^ pin as u64);
        candidates.extend((0..4096).map(|_| (0..s).map(|_| lcg.next_bit()).collect()));
    }
    for values in candidates {
        if let Some(inverts) = follows(&values) {
            let mut constants = vec![None; n];
            for (&i, &v) in side.iter().zip(&values) {
                constants[i] = Some(v);
            }
            return Ok(Sensitised {
                table: None,
                constants,
                inverts,
            });
        }
    }
    Err(format!(
        "found no constants on its other inputs that pass input {pin} to output {out}"
    ))
}

/// The product's 4-input look-up table cell type and library, for the gates
/// this adds
fn lut_kind(product: &GateNetlist) -> Result<(String, String), String> {
    product
        .cells
        .iter()
        .find(|c| c.function == Some(CellFunction::Lut4) && c.lut_init.is_some())
        .map(|c| (c.cell_type.clone(), c.library.clone()))
        .ok_or_else(|| "the product netlist has no 4-input look-up table to copy".to_string())
}

/// Build the ring netlist: see the module documentation. Paths are taken in
/// order; a path that shares a cell or net with one already taken, or whose
/// hop cannot be sensitised, is left out (with the reason), and at most as
/// many are taken as the controller has enables.
pub fn build_path_rings(
    product: &GateNetlist,
    paths: &[RingPath],
    controller: &GateNetlist,
    ports: &RingController,
) -> Result<PathRings, String> {
    build(product, paths, controller, ports, false).map(|(rings, _)| rings)
}

/// How a replica build's controller joins the product
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ReplicaHookup {
    /// The controller's clock input, and the product net that drives it
    pub clock: (String, String),
    /// Look-up tables added beside the controller, reading its outputs
    pub tables: Vec<RingTable>,
    /// Product nets gated by controller outputs: each (output, net) has
    /// every load of the net read it ANDed with the output. The output that
    /// rises once the taps are set holds a net that starts the design low
    /// until then; an idle-high serial line of the controller's own can
    /// share the product's (its report goes out while the product's line
    /// is idle).
    pub gates: Vec<(String, String)>,
    /// Gated nets whose gate is a register on the controller's clock rather
    /// than a bare AND: the loads read the AND a clock later, so the gate
    /// adds no logic level to the paths through the net (for a net already
    /// near the clock's limit; only for a net of the controller's clock
    /// domain, as the register samples it on that clock)
    pub registered: Vec<String>,
}

/// A look-up table of a replica build, reading controller outputs.
///
/// The numbers that depend on the design's timing (what each ring should
/// count, which taps are safe at which measured ratio) are kept out of the
/// controller's logic and in tables like these: they are whole cells of
/// their own that no synthesis folds into the logic around them, so a
/// second build with other numbers changes only their truth tables and can
/// keep every cell and route of the first.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct RingTable {
    /// The cell's name, under the controller's prefix (`ring_ctl.table.<name>`)
    pub name: String,
    /// The controller outputs it reads, first one the lowest bit of the
    /// truth table's index (at most 4)
    pub inputs: Vec<String>,
    /// Its truth table: bit `i` is the output when the inputs read `i`
    pub init: u64,
    /// What it drives
    pub drives: TableDrive,
}

/// What a [`RingTable`] drives
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum TableDrive {
    /// An input of the controller (with no pad)
    Controller(String),
    /// Product nets: tap nets (`<delay>_tap<k>`, as place and route's
    /// `--delay-taps` names them), the same tap of several delays. The first
    /// the product already has (place and route tapped it before) is driven
    /// by the table instead of the tie cell that held it, the loads of the
    /// others move to it, and they stay as its aliases (so place and route
    /// finds each tap by its name when it moves a delay's taps); when the
    /// product has none, the table's output takes the first name
    Product(Vec<String>),
}

/// The truth table of a look-up table of four inputs that computes `init`
/// of its first `inputs` (the others are not connected and read low)
fn table_init(init: u64, inputs: usize) -> u64 {
    let entries = 1usize << inputs;
    (0..16).fold(0, |acc, i| acc | (((init >> (i % entries)) & 1) << i))
}

/// The product with rings made of *copies* of the paths' cells added to it,
/// for measuring at power-up how fast a part runs against the model, beside
/// the design rather than in place of it.
///
/// Each hop's cell is copied under [`REPLICA_PREFIX`] (`<prefix><ring>.`),
/// as are the nets between them, and marked to be placed next to the
/// original ([`crate::gate_netlist::PLACE_NEAR_PARAM`]); the copies are
/// sensitised and the rings closed and gathered as [`build_path_rings`]
/// does. A path through a cell that is neither a look-up table nor a carry
/// cell is left out. The controller's pads are dropped and its ports joined
/// to the product as `hookup` says; the product's own cells and nets are
/// kept as they are.
pub fn build_replica_rings(
    product: &GateNetlist,
    paths: &[RingPath],
    controller: &GateNetlist,
    ports: &RingController,
    hookup: &ReplicaHookup,
) -> Result<PathRings, String> {
    let (mut rings, port_nets) = build(product, paths, controller, ports, true)?;
    let extra = std::mem::replace(
        &mut rings.netlist,
        GateNetlist::new(String::new(), String::new()),
    );
    let port = |name: &str| {
        port_nets
            .iter()
            .find(|(n, _)| *n == name || n.ends_with(&format!(".{name}")))
            .map(|(_, &id)| id)
            .ok_or_else(|| format!("the controller has no port {name}"))
    };
    let product_net = |name: &str| {
        product
            .nets
            .iter()
            .position(|n| n.name == name)
            .map(|i| GateNetId(i as u32))
            .ok_or_else(|| format!("the product has no net {name}"))
    };
    // The controller's clock is the product's net
    let mut joined: HashMap<GateNetId, GateNetId> = HashMap::new();
    joined.insert(port(&hookup.clock.0)?, product_net(&hookup.clock.1)?);
    // Each table's output: a controller input, or the product's tap nets
    let mut untied: HashSet<CellId> = HashSet::new();
    let mut merged: HashMap<GateNetId, GateNetId> = HashMap::new();
    // (table, the controller net it drives) or (table, product net, or the
    // name of a new net)
    let mut to_controller: Vec<(&RingTable, GateNetId)> = Vec::new();
    let mut to_product: Vec<(&RingTable, Result<GateNetId, String>)> = Vec::new();
    for table in &hookup.tables {
        if table.inputs.is_empty() || table.inputs.len() > 4 {
            return Err(format!(
                "table {} reads {} inputs (1 to 4)",
                table.name,
                table.inputs.len()
            ));
        }
        for input in &table.inputs {
            port(input)?;
        }
        match &table.drives {
            TableDrive::Controller(name) => to_controller.push((table, port(name)?)),
            TableDrive::Product(group) => {
                let Some(first_name) = group.first() else {
                    return Err(format!("table {} drives no net", table.name));
                };
                let mut kept: Option<GateNetId> = None;
                for name in group {
                    let Some(i) = product.nets.iter().position(|n| &n.name == name) else {
                        continue;
                    };
                    let id = GateNetId(i as u32);
                    let tie = product.nets[i].driver.filter(|d| {
                        matches!(
                            product.cells[d.0 as usize].function,
                            Some(CellFunction::TieLow) | Some(CellFunction::TieHigh)
                        )
                    });
                    let Some(tie) = tie else {
                        return Err(format!("the product's net {name} is driven by logic"));
                    };
                    untied.insert(tie);
                    match kept {
                        None => kept = Some(id),
                        Some(to) => {
                            merged.insert(id, to);
                        }
                    }
                }
                to_product.push((table, kept.ok_or_else(|| first_name.clone())));
            }
        }
    }
    let gates = hookup
        .gates
        .iter()
        .map(|(output, net)| {
            Ok((
                port(output)?,
                product_net(net)?,
                hookup.registered.contains(net),
            ))
        })
        .collect::<Result<Vec<_>, String>>()?;
    if let Some(net) = hookup
        .registered
        .iter()
        .find(|net| !hookup.gates.iter().any(|(_, gated)| gated == *net))
    {
        return Err(format!("{net} is to be registered but is not gated"));
    }
    let product_clock = product_net(&hookup.clock.1)?;

    let mut out = product.clone();
    out.cells.retain(|c| !untied.contains(&c.id));
    for cell in out.cells.iter_mut() {
        for input in cell.inputs.iter_mut() {
            if let Some(&to) = merged.get(input) {
                *input = to;
            }
        }
    }
    // A merged tap net stays as an alias, so place and route finds the tap
    // by its name when it moves the delay's taps
    for (&from, &to) in &merged {
        out.nets[from.0 as usize].alias_of = Some(to);
    }
    out.rebuild_net_connectivity();
    let mut map: Vec<GateNetId> = Vec::with_capacity(extra.nets.len());
    for net in &extra.nets {
        if let Some(&to) = joined.get(&net.id) {
            map.push(to);
            continue;
        }
        map.push(out.add_net(GateNet::new(GateNetId(0), net.name.clone())));
    }
    let remap = |ids: &[GateNetId]| ids.iter().map(|id| map[id.0 as usize]).collect::<Vec<_>>();
    for cell in &extra.cells {
        let mut copy = cell.clone();
        copy.inputs = remap(&cell.inputs);
        copy.outputs = remap(&cell.outputs);
        copy.clock = cell.clock.map(|c| map[c.0 as usize]);
        copy.reset = cell.reset.map(|r| map[r.0 as usize]);
        out.add_cell(copy);
    }
    for (list, from) in [
        (&mut out.inputs, &extra.inputs),
        (&mut out.outputs, &extra.outputs),
        (&mut out.clocks, &extra.clocks),
        (&mut out.resets, &extra.resets),
    ] {
        for id in remap(from) {
            if !list.contains(&id) {
                list.push(id);
            }
        }
    }
    // The tables
    let (lut_type, lut_library) = lut_kind(product)?;
    let drives: Vec<(&RingTable, GateNetId)> = to_controller
        .into_iter()
        .map(|(table, net)| (table, map[net.0 as usize]))
        .chain(to_product.into_iter().map(|(table, net)| {
            let net = net.unwrap_or_else(|name| out.add_net(GateNet::new(GateNetId(0), name)));
            (table, net)
        }))
        .collect();
    for (table, output) in drives {
        let inputs = table
            .inputs
            .iter()
            .map(|name| port(name).map(|id| map[id.0 as usize]))
            .collect::<Result<Vec<_>, _>>()?;
        let mut cell = Cell::new_comb(
            CellId(0),
            lut_type.clone(),
            lut_library.clone(),
            0.0,
            format!("{CONTROLLER_PREFIX}table.{}", table.name),
            inputs,
            vec![output],
        );
        cell.function = Some(CellFunction::Lut4);
        cell.lut_init = Some(table_init(table.init, table.inputs.len()));
        out.add_cell(cell);
    }
    // Gate the product's nets: its loads read each one ANDed with the
    // controller's output (or that AND a clock later, from a register of the
    // kind the controller's own registers are)
    let register_kind = extra
        .cells
        .iter()
        .find(|c| c.clock.is_some() && c.function == Some(CellFunction::Dff))
        .map(|c| (c.cell_type.clone(), c.library.clone(), c.fit));
    for (k, (output, held, registered)) in gates.into_iter().enumerate() {
        let output = map[output.0 as usize];
        let gated = out.add_net(GateNet::new(
            GateNetId(0),
            format!(
                "{CONTROLLER_PREFIX}held.{}",
                product.nets[held.0 as usize].name
            ),
        ));
        for cell in out.cells.iter_mut() {
            for input in cell.inputs.iter_mut() {
                if *input == held {
                    *input = gated;
                }
            }
        }
        for id in out.outputs.iter_mut() {
            if *id == held {
                *id = gated;
            }
        }
        let name = if k == 0 {
            format!("{CONTROLLER_PREFIX}held_and")
        } else {
            format!("{CONTROLLER_PREFIX}held_and{k}")
        };
        let and_out = if registered {
            out.add_net(GateNet::new(
                GateNetId(0),
                format!(
                    "{CONTROLLER_PREFIX}held_d.{}",
                    product.nets[held.0 as usize].name
                ),
            ))
        } else {
            gated
        };
        let mut and = Cell::new_comb(
            CellId(0),
            lut_type.clone(),
            lut_library.clone(),
            0.0,
            name.clone(),
            vec![held, output],
            vec![and_out],
        );
        and.function = Some(CellFunction::Lut4);
        and.lut_init = Some(0x8888);
        out.add_cell(and);
        if registered {
            let (cell_type, library, fit) = register_kind
                .clone()
                .ok_or("the controller has no register to copy for a registered gate")?;
            let mut reg = Cell::new_seq(
                CellId(0),
                cell_type,
                library,
                fit,
                format!("{name}_q"),
                vec![and_out],
                vec![gated],
                product_clock,
                None,
            );
            reg.function = Some(CellFunction::Dff);
            out.add_cell(reg);
        }
    }
    out.rebuild_net_connectivity();
    if !rings.in_place.is_empty() {
        let ring_on = map[port(RING_ON_OUTPUT)?.0 as usize];
        join_in_place_rings(
            &mut out,
            &mut rings,
            &map,
            ring_on,
            (&lut_type, &lut_library),
        )?;
    }
    out.rebuild_net_connectivity();
    out.rebuild_cache();
    rings.netlist = out;
    Ok(rings)
}

/// Ring the matched delays of `rings.in_place` in place
/// ([`crate::ncl_bundle::ring_matched_delay`]), each only while its block
/// is stopped:
///
/// - the block's run request (`ncl_req`, read by its own cells) is ANDed
///   with the inverse of every in-place ring enable of the block, so a ring's
///   enable stops the block between steps (a step that has begun runs to
///   its end);
/// - the delay's ring net is `enable & ring_on & !ncl_ack`: the block's
///   acknowledge is low once it has stopped, and the controller raises
///   `ring_on` some clocks after the enable, so the step decision the falling
///   request may have caught has settled and the acknowledge stays low.
///
/// Only a self-timed block's `go` delay rings: its source, the step request,
/// is low while the acknowledge is, which holds `go` low while it rings.
/// When the enable falls the ring stops with it, and the block's step guard
/// holds its next step until every stage has cleared.
fn join_in_place_rings(
    out: &mut GateNetlist,
    rings: &mut PathRings,
    map: &[GateNetId],
    ring_on: GateNetId,
    lut: (&str, &str),
) -> Result<(), String> {
    use crate::ncl_bundle::{find_matched_delays, ring_matched_delay, DELAY_RING_SUFFIX};
    // (a port net of a flattened block is often an alias of the net its
    // driver drives)
    let net_named = |out: &GateNetlist, name: &str| {
        out.nets
            .iter()
            .position(|n| n.name == name)
            .map(|i| out.resolve_alias(GateNetId(i as u32)))
            .ok_or_else(|| format!("the product has no net {name}"))
    };
    let lut_cell = |path: String, inputs: Vec<GateNetId>, output: GateNetId, init: u64| {
        let n = inputs.len();
        let mut cell = Cell::new_comb(
            CellId(0),
            lut.0.into(),
            lut.1.into(),
            0.0,
            path,
            inputs,
            vec![output],
        );
        cell.function = Some(CellFunction::Lut4);
        cell.lut_init = Some(table_init(init, n));
        cell
    };
    // Each block's run request and the enables that stop it
    let mut stops: Vec<(String, Vec<GateNetId>)> = Vec::new();
    for ring in rings.in_place.clone() {
        let md = find_matched_delays(out)
            .into_iter()
            .find(|m| out.cells[m.and_cell.0 as usize].path == ring.delay)
            .ok_or_else(|| format!("{} is not a matched delay of the product", ring.delay))?;
        let source = &out.nets[md.source.0 as usize].name;
        if !source.ends_with("__ncl_step_req") {
            return Err(format!(
                "{} is not the go delay of a self-timed block (it delays {source}): only those ring in place",
                ring.delay
            ));
        }
        let ack = net_named(out, &format!("{}ncl_ack", md.prefix))?;
        let base = ring.delay.strip_suffix("_and").unwrap_or(&ring.delay);
        let name = format!("{base}{DELAY_RING_SUFFIX}");
        if out.nets.iter().any(|n| n.name == name) {
            return Err(format!("{} is rung already", ring.delay));
        }
        let ring_net = out.add_net(GateNet::new(GateNetId(0), name));
        let enable = map[ring.enable.0 as usize];
        // enable & ring_on & !ack over [enable, ring_on, ack]
        out.add_cell(lut_cell(
            format!("{CONTROLLER_PREFIX}in_place{}.ring", ring.index),
            vec![enable, ring_on, ack],
            ring_net,
            0x08,
        ));
        ring_matched_delay(out, &md, ring_net)?;
        // The count reads the first stage
        let first = out.cells[md.chain[0].0 as usize].outputs[0];
        let osc = map[ring.osc.0 as usize];
        for cell in out.cells.iter_mut() {
            for input in cell.inputs.iter_mut().filter(|i| **i == osc) {
                *input = first;
            }
        }
        let built = &mut rings.rings[ring.index];
        built.tap_net = out.nets[first.0 as usize].name.clone();
        built.hops = md.chain.len();
        match stops.iter_mut().find(|(p, _)| *p == md.prefix) {
            Some((_, enables)) => enables.push(enable),
            None => stops.push((md.prefix.clone(), vec![enable])),
        }
    }
    for (j, (prefix, enables)) in stops.into_iter().enumerate() {
        if enables.len() > 3 {
            return Err(format!("{prefix} has more than 3 delays rung in place"));
        }
        let req = net_named(out, &format!("{prefix}ncl_req"))?;
        let gated = out.add_net(GateNet::new(
            GateNetId(0),
            format!("{CONTROLLER_PREFIX}parked.{prefix}ncl_req"),
        ));
        for cell in out.cells.iter_mut().filter(|c| c.path.starts_with(&prefix)) {
            for input in cell.inputs.iter_mut().filter(|i| **i == req) {
                *input = gated;
            }
        }
        // req & !(enables) over [req, enables..]: only the index with req alone
        let mut inputs = vec![req];
        inputs.extend(enables);
        out.add_cell(lut_cell(
            format!("{CONTROLLER_PREFIX}park{j}"),
            inputs,
            gated,
            0x02,
        ));
    }
    Ok(())
}

/// [`build_path_rings`], or with `replica` the rings of copies of the
/// paths' cells (see [`build_replica_rings`]); also the logic-side net of
/// each controller port whose pad was dropped, by port name
fn build(
    product: &GateNetlist,
    paths: &[RingPath],
    controller: &GateNetlist,
    ports: &RingController,
    replica: bool,
) -> Result<(PathRings, HashMap<String, GateNetId>), String> {
    let (lut_type, lut_library) = lut_kind(product)?;
    let cells: HashMap<&str, &Cell> = product.cells.iter().map(|c| (c.path.as_str(), c)).collect();
    let net_name = |id: GateNetId| product.nets[id.0 as usize].name.clone();

    // The controller's ports and their pads
    let find = |name: &str| {
        controller
            .nets
            .iter()
            .find(|n| n.name == name || n.name.ends_with(&format!(".{name}")))
            .map(|n| n.id)
    };
    let osc_port = find(&ports.osc_input)
        .ok_or_else(|| format!("the controller has no input {}", ports.osc_input))?;
    let mut enable_ports: Vec<GateNetId> = Vec::new();
    while let Some(id) = find(&format!("{}[{}]", ports.enable_output, enable_ports.len())) {
        enable_ports.push(id);
    }
    if enable_ports.is_empty() {
        return Err(format!(
            "the controller has no output bus {}",
            ports.enable_output
        ));
    }
    let is_pad = |c: &Cell| {
        matches!(
            c.function,
            Some(CellFunction::InputPad)
                | Some(CellFunction::OutputPad)
                | Some(CellFunction::ClockPad)
        )
    };
    // The input pad of the counting input: its output net is what the
    // controller's logic reads
    let osc_pad = controller
        .cells
        .iter()
        .find(|c| is_pad(c) && c.inputs.contains(&osc_port));
    let osc_net = osc_pad.map_or(osc_port, |c| c.outputs[0]);
    let mut dropped: HashSet<CellId> = osc_pad.map(|c| c.id).into_iter().collect();
    let mut dropped_nets: HashSet<GateNetId> = [osc_port].into_iter().collect();
    for &port in &enable_ports {
        for c in controller
            .cells
            .iter()
            .filter(|c| is_pad(c) && c.inputs.contains(&port))
        {
            dropped.insert(c.id);
            dropped_nets.extend(c.outputs.iter().copied());
        }
        dropped_nets.insert(port);
    }
    // A replica build drops every pad of the controller: its ports join the
    // product's nets. The net the controller's logic uses for each
    let mut port_nets: HashMap<String, GateNetId> = HashMap::new();
    if replica {
        for c in controller.cells.iter().filter(|c| is_pad(c)) {
            let (Some(&port), Some(&logic)) = (c.inputs.first(), c.outputs.first()) else {
                continue;
            };
            // An input pad reads the port and drives the logic; an output
            // pad the other way round
            let (port, logic) =
                if controller.nets[port.0 as usize].is_input || controller.inputs.contains(&port) {
                    (port, logic)
                } else {
                    (logic, port)
                };
            let name = controller.nets[port.0 as usize].name.clone();
            port_nets.insert(name, logic);
            dropped.insert(c.id);
            dropped_nets.insert(port);
        }
        // A netlist without pads (synthesis leaves them to place and route):
        // its logic uses the port nets themselves
        for &port in controller.inputs.iter().chain(&controller.outputs) {
            let name = &controller.nets[port.0 as usize].name;
            if port != osc_net && !enable_ports.contains(&port) && !port_nets.contains_key(name) {
                port_nets.insert(name.clone(), port);
            }
        }
    }

    // The controller, without those pads; its nets keep their ids. Its
    // cells and nets go under their own prefix: synthesis names both
    // designs' cells alike (`top.aig.n123`), and a controller cell named as
    // a product cell would take that cell's place, and a net its route
    let mut out = GateNetlist::new(controller.name.clone(), controller.library_name.clone());
    for net in &controller.nets {
        let mut copy = net.clone();
        copy.name = format!("{CONTROLLER_PREFIX}{}", net.name);
        copy.driver = None;
        copy.driver_pin = None;
        copy.fanout.clear();
        if (dropped_nets.contains(&net.id) || port_nets.values().any(|&n| n == net.id))
            && net.id != osc_net
        {
            copy.is_input = false;
            copy.is_output = false;
        }
        out.add_net(copy);
    }
    out.nets[osc_net.0 as usize].is_input = false;
    for cell in &controller.cells {
        if !dropped.contains(&cell.id) {
            let mut copy = cell.clone();
            copy.path = format!("{CONTROLLER_PREFIX}{}", cell.path);
            out.add_cell(copy);
        }
    }
    let kept = |ids: &[GateNetId]| -> Vec<GateNetId> {
        ids.iter()
            .copied()
            .filter(|id| !dropped_nets.contains(id) && *id != osc_net)
            .filter(|id| !replica || !port_nets.values().any(|n| n == id))
            .collect()
    };
    out.inputs = kept(&controller.inputs);
    out.outputs = kept(&controller.outputs);
    out.clocks = kept(&controller.clocks);
    out.resets = kept(&controller.resets);
    out.floorplan = controller.floorplan.clone();
    out.settle_wait_ps = controller.settle_wait_ps;
    // The enables, now internal nets
    for &port in &enable_ports {
        let net = &mut out.nets[port.0 as usize];
        net.is_output = false;
    }

    let zero = out.add_net(GateNet::new(GateNetId(0), "path_rings.zero".into()));
    let one = out.add_net(GateNet::new(GateNetId(0), "path_rings.one".into()));
    let tie = |out: &mut GateNetlist, net: GateNetId, function: CellFunction, ty: &str| {
        let mut cell = Cell::new_comb(
            CellId(0),
            ty.into(),
            out.library_name.clone(),
            0.0,
            format!("{}_driver", out.nets[net.0 as usize].name),
            Vec::new(),
            vec![net],
        );
        cell.function = Some(function);
        out.add_cell(cell);
    };
    tie(&mut out, zero, CellFunction::TieLow, "TIE0_X1");
    tie(&mut out, one, CellFunction::TieHigh, "TIE1_X1");

    let lut = |path: String, inputs: Vec<GateNetId>, output: GateNetId, table: u64| {
        let mut cell = Cell::new_comb(
            CellId(0),
            lut_type.clone(),
            lut_library.clone(),
            0.0,
            path,
            inputs,
            vec![output],
        );
        cell.function = Some(CellFunction::Lut4);
        cell.lut_init = Some(table);
        cell
    };

    let mut used_cells: HashSet<&str> = HashSet::new();
    let mut used_nets: HashSet<String> = out.nets.iter().map(|n| n.name.clone()).collect();
    let mut rings = Vec::new();
    let mut skipped = Vec::new();
    let mut in_place = Vec::new();
    let mut taps: Vec<(GateNetId, GateNetId)> = Vec::new();
    'paths: for path in paths {
        let skip = |reason: String| SkippedPath {
            name: path.name.clone(),
            reason,
        };
        if rings.len() == enable_ports.len() {
            skipped.push(skip(format!(
                "the controller has {} enables",
                enable_ports.len()
            )));
            continue;
        }
        // A matched delay rung in place: the replica build joins it
        if let Some(delay) = &path.in_place_delay {
            if !replica {
                skipped.push(skip("a delay is rung in place in a replica build".into()));
                continue;
            }
            let k = rings.len();
            let enable = enable_ports[k];
            let osc = out.add_net(GateNet::new(
                GateNetId(0),
                format!("path_rings.in_place{k}.osc"),
            ));
            taps.push((osc, enable));
            in_place.push(InPlaceRing {
                index: k,
                delay: delay.clone(),
                enable,
                osc,
            });
            rings.push(BuiltRing {
                index: k,
                name: path.name.clone(),
                tap_net: String::new(),
                hops: 0,
                inverting_hops: 0,
                closing: "in place".into(),
                retabled: 0,
                ties: Vec::new(),
            });
            continue;
        }
        if path.hops.is_empty() {
            skipped.push(skip("passes no cell".into()));
            continue;
        }
        // A replica ring's cells and nets: copies, under the ring's prefix
        let ring_number = rings.len();
        let rename = |name: &str| {
            if replica {
                format!("{REPLICA_PREFIX}{ring_number}.{name}")
            } else {
                name.to_string()
            }
        };
        let copy_of = |cell: &Cell| {
            let mut copy = cell.clone();
            if replica {
                copy.path = rename(&cell.path);
                copy.parameters.insert(
                    crate::gate_netlist::PLACE_NEAR_PARAM.to_string(),
                    cell.path.clone(),
                );
            }
            copy
        };
        // The path's cells and the nets it names, all new to this build
        let mut plan = Vec::new();
        let mut names: Vec<String> = vec![path.start_net.clone()];
        let on_path: HashSet<&str> = path.hops.iter().map(|h| h.cell.as_str()).collect();
        // Carry cells below a hop, added to hold its carry in: (cell, value)
        let mut supports: Vec<(&Cell, bool)> = Vec::new();
        let mut fixed_carry: HashMap<CellId, bool> = HashMap::new();
        for hop in &path.hops {
            let Some(&cell) = cells.get(hop.cell.as_str()) else {
                skipped.push(skip(format!("{} is not in the product netlist", hop.cell)));
                continue 'paths;
            };
            // A buffer or inverter is a look-up table of one input: its copy
            // passes the path on as it is
            if replica
                && cell.lut_init.is_none()
                && !matches!(
                    cell.function,
                    Some(CellFunction::Ccu2) | Some(CellFunction::Buf) | Some(CellFunction::Inv)
                )
            {
                skipped.push(skip(format!(
                    "{} is a {}: replicas are made of look-up tables and carry cells",
                    hop.cell, cell.cell_type
                )));
                continue 'paths;
            }
            if (!replica && used_cells.contains(hop.cell.as_str()))
                || plan.iter().any(|(c, _, _): &(&Cell, _, _)| c.id == cell.id)
            {
                skipped.push(skip(format!("{} is in a ring already", hop.cell)));
                continue 'paths;
            }
            // Where the carry in comes from, if the path enters a carry
            // cell another way
            let mut below = None;
            let carry = if cell.function == Some(CellFunction::Ccu2) && hop.input != CARRY_IN {
                let net = &product.nets[cell.inputs[CARRY_IN].0 as usize];
                let tie = net
                    .driver
                    .map(|d| &product.cells[d.0 as usize])
                    .and_then(|d| match d.function {
                        Some(CellFunction::TieLow) => Some(false),
                        Some(CellFunction::TieHigh) => Some(true),
                        _ => None,
                    });
                match (tie, carry_source(product, cell)) {
                    (Some(v), _) => CarryIn::Fixed(v),
                    (None, Some(source))
                        if (replica || !used_cells.contains(source.path.as_str()))
                            && !on_path.contains(source.path.as_str()) =>
                    {
                        below = Some(source);
                        CarryIn::Free
                    }
                    _ => CarryIn::Unknown,
                }
            } else {
                CarryIn::Unknown
            };
            let how = match sensitise(cell, hop.input, hop.output, carry) {
                Ok(how) => how,
                Err(why) => {
                    skipped.push(skip(format!("{} {why}", hop.cell)));
                    continue 'paths;
                }
            };
            if let CarryIn::Fixed(v) = carry {
                fixed_carry.insert(cell.id, v);
            }
            names.extend(cell.outputs.iter().map(|&o| net_name(o)));
            if let Some(source) = below {
                if supports
                    .iter()
                    .any(|(c, _): &(&Cell, bool)| c.id == source.id)
                {
                    skipped.push(skip(format!("{} holds two carries", source.path)));
                    continue 'paths;
                }
                names.extend(source.outputs.iter().map(|&o| net_name(o)));
                let value = how.constants[CARRY_IN].unwrap_or(false);
                supports.push((source, value));
            }
            plan.push((cell, hop, how));
        }
        let mut seen = HashSet::new();
        if let Some(clash) = names
            .iter()
            .find(|n| (!replica && used_nets.contains(*n)) || !seen.insert(n.as_str()))
        {
            skipped.push(skip(format!("net {clash} is in a ring already")));
            continue;
        }

        let k = rings.len();
        let enable = enable_ports[k];
        let start = out.add_net(GateNet::new(GateNetId(0), rename(&path.start_net)));
        let mut previous = start;
        let mut ties = Vec::new();
        let (mut retabled, mut inverting) = (0, 0);
        // The carry cells holding carry ins: their carry outs, by the net
        // name the hop reads
        let mut held: HashMap<String, GateNetId> = HashMap::new();
        for &(source, value) in &supports {
            used_cells.insert(source.path.as_str());
            let outputs: Vec<GateNetId> = source
                .outputs
                .iter()
                .map(|&o| out.add_net(GateNet::new(GateNetId(0), rename(&net_name(o)))))
                .collect();
            let (init0, init1, values) = carry_holding(value);
            let mut copy = copy_of(source);
            copy.inputs = values
                .iter()
                .take(source.inputs.len())
                .map(|&v| if v { one } else { zero })
                .collect();
            copy.outputs = outputs.clone();
            copy.parameters
                .insert("INIT0".into(), crate::carry_chain::format_init(init0));
            copy.parameters
                .insert("INIT1".into(), crate::carry_chain::format_init(init1));
            held.insert(net_name(source.outputs[CARRY_OUT]), outputs[CARRY_OUT]);
            out.add_cell(copy);
        }
        for (cell, hop, how) in &plan {
            used_cells.insert(hop.cell.as_str());
            let outputs: Vec<GateNetId> = cell
                .outputs
                .iter()
                .map(|&o| out.add_net(GateNet::new(GateNetId(0), rename(&net_name(o)))))
                .collect();
            let carry_net = cell
                .inputs
                .get(CARRY_IN)
                .and_then(|&n| held.get(&net_name(n)).copied())
                .filter(|_| cell.function == Some(CellFunction::Ccu2));
            let inputs: Vec<GateNetId> = (0..cell.inputs.len())
                .map(|i| match how.constants[i] {
                    _ if i == hop.input => previous,
                    _ if i == CARRY_IN && carry_net.is_some() => carry_net.expect("checked"),
                    _ if i == CARRY_IN && fixed_carry.contains_key(&cell.id) => {
                        if fixed_carry[&cell.id] {
                            one
                        } else {
                            zero
                        }
                    }
                    Some(true) => one,
                    Some(false) => zero,
                    // A carry in from a cell the build does not hold: what
                    // is below drives it, whatever the netlist says
                    None => zero,
                })
                .collect();
            if how.table.is_none() {
                ties.extend(
                    how.constants
                        .iter()
                        .enumerate()
                        .filter(|&(i, _)| i != hop.input)
                        .filter_map(|(i, v)| v.map(|v| (hop.cell.clone(), i, v))),
                );
            }
            let mut copy = copy_of(cell);
            copy.inputs = inputs;
            copy.outputs = outputs.clone();
            if let Some(table) = how.table {
                copy.lut_init = Some(table);
                retabled += 1;
            }
            out.add_cell(copy);
            inverting += usize::from(how.inverts);
            previous = outputs[hop.output];
        }
        // NAND (inputs: end, enable) when the path keeps the sense, else AND
        let (closing, table) = if inverting % 2 == 0 {
            ("nand", 0x7777)
        } else {
            ("and", 0x8888)
        };
        let close = lut(
            format!("path_rings.ring{k}.close"),
            vec![previous, enable],
            start,
            table,
        );
        out.add_cell(close);
        taps.push((start, enable));
        used_nets.extend(names);
        rings.push(BuiltRing {
            index: k,
            name: path.name.clone(),
            tap_net: rename(&path.start_net),
            hops: plan.len(),
            inverting_hops: inverting,
            closing: closing.into(),
            retabled,
            ties,
        });
    }
    if rings.is_empty() {
        return Err("no path could be closed into a ring".into());
    }
    // Enables of rings not built stay low: the controller still drives them

    // Each tap gated by its enable, ORed in pairs, then four at a time
    let mut level: Vec<GateNetId> = Vec::new();
    for (j, pair) in taps.chunks(2).enumerate() {
        let net = out.add_net(GateNet::new(GateNetId(0), format!("path_rings.or0_{j}")));
        let (inputs, table) = match pair {
            [(a, ea), (b, eb)] => (vec![*a, *ea, *b, *eb], 0xF888),
            [(a, ea)] => (vec![*a, *ea], 0x8888),
            _ => unreachable!(),
        };
        out.add_cell(lut(format!("path_rings.or0_{j}"), inputs, net, table));
        level.push(net);
    }
    let mut depth = 1;
    while level.len() > 1 {
        let mut next = Vec::new();
        for (j, group) in level.chunks(4).enumerate() {
            let net = out.add_net(GateNet::new(
                GateNetId(0),
                format!("path_rings.or{depth}_{j}"),
            ));
            // OR of the inputs there are (missing inputs read low)
            out.add_cell(lut(
                format!("path_rings.or{depth}_{j}"),
                group.to_vec(),
                net,
                0xFFFE,
            ));
            next.push(net);
        }
        level = next;
        depth += 1;
    }
    // The last OR drives the controller's counting net
    let root = level[0];
    let root_driver = out.nets[root.0 as usize]
        .driver
        .expect("the OR tree drives its nets");
    out.cells[root_driver.0 as usize].outputs[0] = osc_net;
    out.nets[root.0 as usize].driver = None;
    out.nets[root.0 as usize].driver_pin = None;
    out.nets[osc_net.0 as usize].driver = Some(root_driver);
    out.nets[osc_net.0 as usize].driver_pin = Some(0);
    out.rebuild_cache();
    Ok((
        PathRings {
            netlist: out,
            rings,
            skipped,
            in_place,
        },
        port_nets,
    ))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn copying_tables_follow_their_pin() {
        assert_eq!(copying_table(0, 4), 0xAAAA);
        assert_eq!(copying_table(1, 2), 0xCCCC);
        assert_eq!(copying_table(3, 4), 0xFF00);
        // A 5-input table: input 4 picks the upper half
        assert_eq!(copying_table(4, 5) & 0xFFFF_FFFF, 0xFFFF_0000);
    }

    fn cell(function: CellFunction, inputs: usize, outputs: usize) -> Cell {
        let mut c = Cell::new_comb(
            CellId(0),
            "X".into(),
            "lib".into(),
            0.0,
            "c".into(),
            (0..inputs as u32).map(GateNetId).collect(),
            (100..100 + outputs as u32).map(GateNetId).collect(),
        );
        c.function = Some(function);
        c
    }

    #[test]
    fn a_carry_cell_is_sensitised_whatever_its_carry_in() {
        // INIT 0x6666: each half's table is A ^ B. S0 = A0 ^ B0 ^ CIN
        // follows A0 one way for CIN = 0 and the other for CIN = 1, and the
        // carry in cannot be held: refused
        let mut c = cell(CellFunction::Ccu2, 9, 3);
        c.parameters.insert("INIT0".into(), "0x6666".into());
        c.parameters.insert("INIT1".into(), "0x6666".into());
        assert!(sensitise(&c, 0, 0, CarryIn::Unknown).is_err());
        // B1 to S1: A0 = B0 stops the carry in at bit 0, so S1 follows B1
        // the same way for either carry in
        let how = sensitise(&c, 5, 1, CarryIn::Unknown).expect("sensitised");
        let p = primitive_for_cell(&c);
        for cin in [false, true] {
            for b1 in [false, true] {
                let mut inputs: Vec<bool> =
                    how.constants.iter().map(|v| v.unwrap_or(false)).collect();
                inputs[8] = cin;
                inputs[5] = b1;
                assert_eq!(evaluate_primitive(&p, &inputs)[1], b1 ^ how.inverts);
            }
        }
    }

    #[test]
    fn a_held_carry_out_ignores_its_own_carry_in() {
        for value in [false, true] {
            let (init0, init1, mut inputs) = carry_holding(value);
            for cin in [false, true] {
                inputs[CARRY_IN] = cin;
                let out = crate::carry_chain::ccu2_eval(init0, init1, &inputs);
                assert_eq!(out[CARRY_OUT], value);
            }
        }
    }

    #[test]
    fn a_carry_cell_whose_carry_in_is_held_takes_a_path_the_unknown_one_cannot() {
        // S0 = A0 ^ B0 ^ CIN: refused with the carry in unknown, but with
        // it held (by the cell below, or tied) it follows A0
        let mut c = cell(CellFunction::Ccu2, 9, 3);
        c.parameters.insert("INIT0".into(), "0x6666".into());
        c.parameters.insert("INIT1".into(), "0x6666".into());
        assert!(sensitise(&c, 0, 0, CarryIn::Unknown).is_err());
        let free = sensitise(&c, 0, 0, CarryIn::Free).expect("sensitised");
        assert!(free.constants[CARRY_IN].is_some());
        let fixed = sensitise(&c, 0, 0, CarryIn::Fixed(true)).expect("sensitised");
        let p = primitive_for_cell(&c);
        let mut inputs: Vec<bool> = fixed.constants.iter().map(|v| v.unwrap_or(false)).collect();
        inputs[CARRY_IN] = true;
        for a in [false, true] {
            inputs[0] = a;
            assert_eq!(evaluate_primitive(&p, &inputs)[0], a ^ fixed.inverts);
        }
    }

    #[test]
    fn a_multiplier_is_sensitised_by_a_single_bit_on_the_other_operand() {
        let mut c = cell(
            CellFunction::Dsp,
            18 + 18 + crate::gate_netlist::DSP_C_BITS + 2,
            36,
        );
        c.parameters
            .insert(crate::gate_netlist::DSP_A_BITS_PARAM.into(), "18".into());
        c.parameters
            .insert(crate::gate_netlist::DSP_B_BITS_PARAM.into(), "18".into());
        c.parameters
            .insert(crate::gate_netlist::DSP_P_BITS_PARAM.into(), "36".into());
        // A3 to P10: B7 = 1, everything else 0
        let how = sensitise(&c, 3, 10, CarryIn::Unknown).expect("sensitised");
        assert!(!how.inverts);
        let ones: Vec<usize> = (0..c.inputs.len())
            .filter(|&i| how.constants[i] == Some(true))
            .collect();
        assert_eq!(ones, vec![18 + 7]);
    }

    /// A self-timed block's `go` delay rung in place: its block's own cells
    /// read the run request stopped by the ring's enable, the delay's ring
    /// net is the enable, `ring_on` and the stopped acknowledge, and the
    /// counting OR reads the delay's first stage. Any other delay is refused.
    #[test]
    fn a_go_delay_rings_in_place_while_its_block_is_stopped() {
        use crate::gate_netlist::{MATCHED_DELAY_OP, STEP_CONTROL_OP};
        use crate::ncl_bundle::find_matched_delays;
        let lut = |path: &str, inputs: Vec<GateNetId>, out: GateNetId, op: Option<&str>| {
            let mut c = Cell::new_comb(
                CellId(0),
                "LUT4".into(),
                "lib".into(),
                0.0,
                path.into(),
                inputs,
                vec![out],
            );
            c.function = Some(CellFunction::Lut4);
            c.lut_init = Some(0x8888);
            c.source_op = op.map(str::to_string);
            c
        };
        let net =
            |n: &mut GateNetlist, name: &str| n.add_net(GateNet::new(GateNetId(0), name.into()));
        let product = |delay_of: &str| {
            let mut p = GateNetlist::new("p".into(), "lib".into());
            let clk = net(&mut p, "top.clk");
            // The block's ports are aliases of the nets their drivers drive
            let req = net(&mut p, "top.u__ncl_req_q");
            let ack = net(&mut p, "top.u__ncl_ack_raw");
            for (alias, of) in [("top.u.ncl_req", req), ("top.u.ncl_ack", ack)] {
                let a = net(&mut p, alias);
                p.nets[a.0 as usize].alias_of = Some(of);
            }
            let step = net(&mut p, "top.u.__ncl_step_req");
            let go = net(&mut p, "top.u.__ncl_go");
            let done = net(&mut p, "top.u.__ncl_done");
            p.add_cell(lut(
                "top.u.st",
                vec![req, done],
                step,
                Some(STEP_CONTROL_OP),
            ));
            p.add_cell(lut("top.u.ack_or", vec![req, step, go], ack, None));
            p.add_cell(lut("top.parent", vec![clk, ack], req, None));
            let source = if delay_of == "go" { step } else { go };
            let control = if delay_of == "go" { go } else { done };
            let base = format!("top.u.ncl_bundle.{delay_of}.mdly0");
            let mut prev = source;
            for k in 0..3 {
                let out = net(&mut p, &format!("{base}_n{k}"));
                let inputs = if k == 0 {
                    vec![source]
                } else {
                    vec![source, prev]
                };
                p.add_cell(lut(
                    &format!("{base}_{k}"),
                    inputs,
                    out,
                    Some(MATCHED_DELAY_OP),
                ));
                prev = out;
            }
            p.add_cell(lut(
                &format!("{base}_and"),
                vec![source, prev],
                control,
                Some(MATCHED_DELAY_OP),
            ));
            if delay_of != "go" {
                p.add_cell(lut("top.u.go_src", vec![step], go, None));
            } else {
                p.add_cell(lut("top.u.done_src", vec![go], done, None));
            }
            p.rebuild_net_connectivity();
            p.rebuild_cache();
            p
        };
        let mut ctl = GateNetlist::new("c".into(), "lib".into());
        let cclk = ctl.add_input("top.clk".into());
        let osc = ctl.add_input("top.ring_osc".into());
        let seen = net(&mut ctl, "top.seen");
        ctl.add_cell(lut("top.aig.n1", vec![osc, cclk], seen, None));
        for name in ["top.ring_en[0]", "top.ring_on"] {
            let o = ctl.add_output(name.into());
            ctl.add_cell(lut(&format!("{name}_drv"), vec![seen], o, None));
        }
        ctl.rebuild_cache();
        let ports = RingController {
            osc_input: "ring_osc".into(),
            enable_output: "ring_en".into(),
        };
        let hookup = ReplicaHookup {
            clock: ("clk".into(), "top.clk".into()),
            tables: Vec::new(),
            gates: Vec::new(),
            registered: Vec::new(),
        };
        let path = |delay_of: &str| RingPath {
            name: "chain".into(),
            start_net: String::new(),
            hops: Vec::new(),
            in_place_delay: Some(format!("top.u.ncl_bundle.{delay_of}.mdly0_and")),
        };
        let built = build_replica_rings(&product("go"), &[path("go")], &ctl, &ports, &hookup)
            .expect("rung in place");
        let n = &built.netlist;
        let name = |id: GateNetId| n.nets[id.0 as usize].name.as_str();
        let cell = |path: &str| n.cells.iter().find(|c| c.path == path).expect(path);
        let md = find_matched_delays(n)
            .into_iter()
            .find(|m| name(m.control) == "top.u.__ncl_go")
            .unwrap();
        let ring = md.ring.expect("a ring net");
        assert_eq!(name(ring), "top.u.ncl_bundle.go.mdly0_ring");
        let driver = &n.cells[n.nets[ring.0 as usize].driver.unwrap().0 as usize];
        let ins: Vec<&str> = driver.inputs.iter().map(|&i| name(i)).collect();
        assert_eq!(
            ins,
            [
                "ring_ctl.top.ring_en[0]",
                "ring_ctl.top.ring_on",
                "top.u__ncl_ack_raw"
            ]
        );
        let first = n.cells[md.chain[0].0 as usize].outputs[0];
        assert_eq!(built.rings[0].tap_net, name(first));
        assert_eq!(built.rings[0].hops, 3);
        // The block's cells read the stopped request; its parent drives the request
        let parked = "ring_ctl.parked.top.u.ncl_req";
        for c in ["top.u.st", "top.u.ack_or"] {
            assert_eq!(name(cell(c).inputs[0]), parked, "{c}");
        }
        let park = &n.cells[n
            .nets
            .iter()
            .position(|x| x.name == parked)
            .map(|i| n.nets[i].driver.unwrap())
            .unwrap()
            .0 as usize];
        let ins: Vec<&str> = park.inputs.iter().map(|&i| name(i)).collect();
        assert_eq!(ins, ["top.u__ncl_req_q", "ring_ctl.top.ring_en[0]"]);
        assert_eq!(park.lut_init, Some(0x2222));
        // The counting OR reads the first stage
        assert!(n
            .cells
            .iter()
            .any(|c| c.path.starts_with("path_rings.or") && c.inputs.contains(&first)));

        // A delay whose source is not the step request may not ring
        let err = build_replica_rings(&product("done"), &[path("done")], &ctl, &ports, &hookup)
            .unwrap_err();
        assert!(err.contains("not the go delay"), "{err}");
    }

    /// Two look-up tables of a product closed into a ring with a
    /// controller: the cells and nets keep their names, the tables copy the
    /// path, the controller's ports lose their pads and the rings drive its
    /// counting net
    /// A replica build keeps the product as it is and adds copies of the
    /// path next to the originals, its controller clocked by the product's
    /// net, driving the named tap nets and holding the named net
    #[test]
    fn replicas_are_added_beside_the_product() {
        let lut = |path: &str, inputs: Vec<GateNetId>, out: GateNetId, init: u64| {
            let mut c = Cell::new_comb(
                CellId(0),
                "LUT4".into(),
                "lib".into(),
                0.0,
                path.into(),
                inputs,
                vec![out],
            );
            c.function = Some(CellFunction::Lut4);
            c.lut_init = Some(init);
            c
        };
        let net =
            |n: &mut GateNetlist, name: &str| n.add_net(GateNet::new(GateNetId(0), name.into()));
        let mut product = GateNetlist::new("p".into(), "lib".into());
        let (clk, a, x, n1, n2) = (
            net(&mut product, "top.clk"),
            net(&mut product, "top.a"),
            net(&mut product, "top.x"),
            net(&mut product, "top.n1"),
            net(&mut product, "top.n2"),
        );
        product.add_cell(lut("top.l0", vec![a, x], n1, 0x8888));
        product.add_cell(lut("top.l1", vec![n1, clk], n2, 0x6666));
        // A net whose gate is a register
        let (y, n3) = (net(&mut product, "top.y"), net(&mut product, "top.n3"));
        product.add_cell(lut("top.l2", vec![y, a], n3, 0x8888));
        // Two delays' first taps, held low by tie cells, which one tap bit sets
        for d in ["d", "e"] {
            let tap = net(&mut product, &format!("top.{d}_tap1"));
            let out = net(&mut product, &format!("top.{d}_n"));
            let mut tie = Cell::new_comb(
                CellId(0),
                "GND".into(),
                "lib".into(),
                0.0,
                format!("top.{d}_tap1_tie"),
                vec![],
                vec![tap],
            );
            tie.function = Some(CellFunction::TieLow);
            product.add_cell(tie);
            product.add_cell(lut(&format!("top.{d}_stage"), vec![n1, tap], out, 0xEEEE));
        }
        product.rebuild_cache();

        let mut ctl = GateNetlist::new("c".into(), "lib".into());
        let pad =
            |ctl: &mut GateNetlist, path: &str, f: CellFunction, i: GateNetId, o: GateNetId| {
                let mut c = Cell::new_comb(
                    CellId(0),
                    "PAD".into(),
                    "lib".into(),
                    0.0,
                    path.into(),
                    vec![i],
                    vec![o],
                );
                c.function = Some(f);
                ctl.add_cell(c);
            };
        let input = |ctl: &mut GateNetlist, name: &str, f: CellFunction| {
            let port = ctl.add_input(format!("top.{name}"));
            let logic = net(ctl, &format!("top.{name}_i"));
            pad(ctl, &format!("top.{name}_ibuf"), f, port, logic);
            logic
        };
        let output = |ctl: &mut GateNetlist, name: &str, from: GateNetId| {
            let logic = net(ctl, &format!("top.{name}_o"));
            ctl.add_cell(lut(&format!("top.drive_{name}"), vec![from], logic, 0xAAAA));
            let port = ctl.add_output(format!("top.{name}"));
            pad(
                ctl,
                &format!("top.{name}_obuf"),
                CellFunction::OutputPad,
                logic,
                port,
            );
        };
        let cclk = input(&mut ctl, "clk", CellFunction::ClockPad);
        let osc = input(&mut ctl, "ring_osc", CellFunction::InputPad);
        let ex = input(&mut ctl, "ex", CellFunction::InputPad);
        let seen = net(&mut ctl, "top.seen");
        ctl.add_cell(lut("top.aig.n1", vec![osc, cclk], seen, 0x8888));
        let uses_ex = net(&mut ctl, "top.uses_ex");
        ctl.add_cell(lut("top.aig.n2", vec![ex, seen], uses_ex, 0x8888));
        output(&mut ctl, "ring_en[0]", seen);
        output(&mut ctl, "level[0]", uses_ex);
        output(&mut ctl, "done", seen);
        let seen_q = net(&mut ctl, "top.seen_q");
        let mut ff = Cell::new_seq(
            CellId(0),
            "FF".into(),
            "lib".into(),
            0.1,
            "top.aig.latch1".into(),
            vec![seen],
            vec![seen_q],
            cclk,
            None,
        );
        ff.function = Some(CellFunction::Dff);
        ctl.add_cell(ff);
        ctl.rebuild_cache();

        let path = RingPath {
            name: "p".into(),
            start_net: "top.a".into(),
            hops: vec![RingHop {
                cell: "top.l0".into(),
                input: 0,
                output: 0,
            }],
            in_place_delay: None,
        };
        let built = build_replica_rings(
            &product,
            &[path],
            &ctl,
            &RingController {
                osc_input: "ring_osc".into(),
                enable_output: "ring_en".into(),
            },
            &ReplicaHookup {
                clock: ("clk".into(), "top.clk".into()),
                tables: vec![
                    RingTable {
                        name: "ex".into(),
                        inputs: vec!["done".into()],
                        init: 0b10,
                        drives: TableDrive::Controller("ex".into()),
                    },
                    RingTable {
                        name: "tap1".into(),
                        inputs: vec!["level[0]".into(), "done".into()],
                        init: 0b0110,
                        drives: TableDrive::Product(vec!["top.d_tap1".into(), "top.e_tap1".into()]),
                    },
                ],
                gates: vec![
                    ("done".into(), "top.x".into()),
                    ("done".into(), "top.y".into()),
                ],
                registered: vec!["top.y".into()],
            },
        )
        .expect("built");
        assert_eq!(built.rings.len(), 1);
        assert_eq!(built.rings[0].tap_net, "path_rings.replica0.top.a");
        let n = &built.netlist;
        let cell = |path: &str| {
            n.cells
                .iter()
                .find(|c| c.path == path)
                .unwrap_or_else(|| panic!("{path}"))
        };
        let name = |id: GateNetId| n.nets[id.0 as usize].name.as_str();
        // The product's cell is as it was, but reads the held net
        let l0 = cell("top.l0");
        assert_eq!(l0.lut_init, Some(0x8888));
        assert_eq!(name(l0.inputs[0]), "top.a");
        assert_eq!(name(l0.inputs[1]), "ring_ctl.held.top.x");
        let held = cell("ring_ctl.held_and");
        assert_eq!(name(held.inputs[0]), "top.x");
        assert_eq!(name(held.inputs[1]), "ring_ctl.top.done_o");
        // A registered gate: the AND, then a register of the controller's
        // kind on its clock
        assert_eq!(name(cell("top.l2").inputs[0]), "ring_ctl.held.top.y");
        let and = cell("ring_ctl.held_and1");
        assert_eq!(name(and.inputs[0]), "top.y");
        assert_eq!(name(and.outputs[0]), "ring_ctl.held_d.top.y");
        let reg = cell("ring_ctl.held_and1_q");
        assert_eq!(
            (reg.cell_type.as_str(), reg.function.clone()),
            ("FF", Some(CellFunction::Dff))
        );
        assert_eq!(name(reg.inputs[0]), "ring_ctl.held_d.top.y");
        assert_eq!(name(reg.outputs[0]), "ring_ctl.held.top.y");
        assert_eq!(reg.clock.map(name), Some("top.clk"));
        // Its copy, next to it
        let copy = cell("path_rings.replica0.top.l0");
        assert_eq!(copy.lut_init, Some(0xAAAA));
        assert_eq!(name(copy.inputs[0]), "path_rings.replica0.top.a");
        assert_eq!(
            copy.parameters
                .get(crate::gate_netlist::PLACE_NEAR_PARAM)
                .map(String::as_str),
            Some("top.l0")
        );
        // The controller, clocked by the product's net, with its tables: one
        // driving its own input, one the tap nets
        let seen = cell("ring_ctl.top.aig.n1");
        assert_eq!(name(seen.inputs[1]), "top.clk");
        let ex = cell("ring_ctl.table.ex");
        assert_eq!(name(ex.inputs[0]), "ring_ctl.top.done_o");
        assert_eq!(name(ex.outputs[0]), "ring_ctl.top.ex_i");
        assert_eq!(ex.lut_init, Some(0xAAAA));
        assert_eq!(
            name(cell("ring_ctl.top.aig.n2").inputs[0]),
            "ring_ctl.top.ex_i"
        );
        let tap = cell("ring_ctl.table.tap1");
        assert_eq!(name(tap.inputs[0]), "ring_ctl.top.level[0]_o");
        assert_eq!(name(tap.inputs[1]), "ring_ctl.top.done_o");
        assert_eq!(tap.lut_init, Some(0x6666));
        assert_eq!(name(tap.outputs[0]), "top.d_tap1");
        // ... and through it both delays' taps, their tie cells gone
        assert_eq!(name(cell("top.d_stage").inputs[1]), "top.d_tap1");
        assert_eq!(name(cell("top.e_stage").inputs[1]), "top.d_tap1");
        assert!(!n.cells.iter().any(|c| c.path.ends_with("_tap1_tie")));
        let e_tap = n
            .nets
            .iter()
            .position(|x| x.name == "top.e_tap1")
            .expect("kept");
        assert_eq!(name(n.resolve_alias(GateNetId(e_tap as u32))), "top.d_tap1");
        // No pads left of the controller
        assert!(!n.cells.iter().any(|c| c.cell_type == "PAD"));
    }

    #[test]
    fn a_path_is_closed_into_a_ring_with_the_controller() {
        let lut = |path: &str, inputs: Vec<GateNetId>, out: GateNetId, init: u64| {
            let mut c = Cell::new_comb(
                CellId(0),
                "LUT4".into(),
                "lib".into(),
                0.0,
                path.into(),
                inputs,
                vec![out],
            );
            c.function = Some(CellFunction::Lut4);
            c.lut_init = Some(init);
            c
        };
        let mut product = GateNetlist::new("p".into(), "lib".into());
        let net =
            |n: &mut GateNetlist, name: &str| n.add_net(GateNet::new(GateNetId(0), name.into()));
        let (a, x, y, n1, n2) = (
            net(&mut product, "top.a"),
            net(&mut product, "top.x"),
            net(&mut product, "top.y"),
            net(&mut product, "top.n1"),
            net(&mut product, "top.n2"),
        );
        product.add_cell(lut("top.l0", vec![a, x], n1, 0x8888));
        product.add_cell(lut("top.l1", vec![y, n1], n2, 0x6666));
        product.rebuild_cache();

        let mut ctl = GateNetlist::new("c".into(), "lib".into());
        let pad = |path: &str, f: CellFunction, i: GateNetId, o: GateNetId| {
            let mut c = Cell::new_comb(
                CellId(0),
                "PAD".into(),
                "lib".into(),
                0.0,
                path.into(),
                vec![i],
                vec![o],
            );
            c.function = Some(f);
            c
        };
        let osc_port = ctl.add_input("top.ring_osc".into());
        let osc = net(&mut ctl, "top.ring_osc_i");
        ctl.add_cell(pad(
            "top.ring_osc_ibuf",
            CellFunction::InputPad,
            osc_port,
            osc,
        ));
        let seen = net(&mut ctl, "top.seen");
        ctl.add_cell(lut("top.aig.n1", vec![osc], seen, 0xAAAA));
        for k in 0..2 {
            let en = ctl.add_output(format!("top.ring_en[{k}]"));
            ctl.add_cell(lut(&format!("top.aig.n{}", 2 + k), vec![seen], en, 0x5555));
            let pin = net(&mut ctl, &format!("top.ring_en[{k}]_pad"));
            ctl.add_cell(pad(
                &format!("top.ring_en[{k}]_obuf"),
                CellFunction::OutputPad,
                en,
                pin,
            ));
        }
        ctl.rebuild_cache();

        let path = RingPath {
            name: "p".into(),
            start_net: "top.a".into(),
            hops: vec![
                RingHop {
                    cell: "top.l0".into(),
                    input: 0,
                    output: 0,
                },
                RingHop {
                    cell: "top.l1".into(),
                    input: 1,
                    output: 0,
                },
            ],
            in_place_delay: None,
        };
        let built = build_path_rings(
            &product,
            &[path],
            &ctl,
            &RingController {
                osc_input: "ring_osc".into(),
                enable_output: "ring_en".into(),
            },
        )
        .expect("built");
        assert_eq!(built.rings.len(), 1);
        let ring = &built.rings[0];
        assert_eq!((ring.hops, ring.inverting_hops, ring.retabled), (2, 0, 2));
        assert_eq!(ring.closing, "nand");
        assert_eq!(ring.tap_net, "top.a");
        let n = &built.netlist;
        let cell = |path: &str| {
            n.cells
                .iter()
                .find(|c| c.path == path)
                .unwrap_or_else(|| panic!("{path}"))
        };
        let name = |id: GateNetId| n.nets[id.0 as usize].name.as_str();
        // The path, with its names, copying tables and its side inputs tied
        let l0 = cell("top.l0");
        assert_eq!(
            (name(l0.inputs[0]), name(l0.outputs[0])),
            ("top.a", "top.n1")
        );
        assert_eq!(l0.lut_init, Some(0xAAAA));
        assert_eq!(name(l0.inputs[1]), "path_rings.zero");
        let l1 = cell("top.l1");
        assert_eq!(name(l1.inputs[1]), "top.n1");
        assert_eq!(l1.lut_init, Some(0xCCCC));
        // Closed back to the start by the enable
        let close = cell("path_rings.ring0.close");
        assert_eq!(name(close.outputs[0]), "top.a");
        assert_eq!(name(close.inputs[0]), "top.n2");
        assert_eq!(name(close.inputs[1]), "ring_ctl.top.ring_en[0]");
        // The controller: renamed, no pads on its ring ports, its counting
        // net driven by the rings
        assert!(n
            .cells
            .iter()
            .all(|c| !c.path.contains("ibuf") && !c.path.contains("obuf")));
        assert!(n.cells.iter().any(|c| c.path == "ring_ctl.top.aig.n1"));
        let counted = n.get_net("ring_ctl.top.ring_osc_i").expect("counting net");
        let driver = &n.cells[counted.driver.expect("driven").0 as usize];
        assert!(driver.path.starts_with("path_rings.or"));
        assert!(n.inputs.is_empty() && n.outputs.is_empty());
        assert_eq!(n.multiply_driven_nets(), Vec::<GateNetId>::new());
    }
}
