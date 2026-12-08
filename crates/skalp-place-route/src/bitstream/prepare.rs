//! Prepare a placed design for routing and configuration.
//!
//! Family-independent: turns a netlist's connectivity into what the router and
//! bitstream emitters need, handling the connections with no routing (constants
//! and dedicated carry paths) and fixing IO cells on their assigned sites.

use crate::collections::{HashMap, HashMapExt};
use crate::device::{
    BelType, Device, DIST_RAM_PIN_RAD, FF_PIN_CE, FF_PIN_CLK, FF_PIN_LSR, WIDE_LUT_PIN_SEL,
};
use crate::error::{PlaceRouteError, Result};
use crate::placer::PlacementResult;
use skalp_lir::gate_netlist::{Cell, CellId, GateNet, GateNetId, GateNetlist};
use skalp_lir::tech_library::CellFunction;

fn emit_err(message: String) -> PlaceRouteError {
    PlaceRouteError::BitstreamFailed(message)
}

/// Constant inputs found while preparing a netlist for routing.
#[derive(Debug, Default)]
pub struct TiedInputs {
    /// (cell, input index) → the constant it reads
    values: HashMap<(CellId, usize), bool>,
}

impl TiedInputs {
    /// The constant an input reads, if it is tied.
    pub fn value(&self, cell: CellId, index: usize) -> Option<bool> {
        self.values.get(&(cell, index)).copied()
    }
}

pub(crate) fn constant_value(cell: &Cell) -> Option<bool> {
    match cell.function {
        Some(CellFunction::TieHigh) => Some(true),
        Some(CellFunction::TieLow) => Some(false),
        _ if crate::placer::is_constant_cell(&cell.cell_type) => {
            Some(cell.cell_type.contains('1') || cell.cell_type.contains("VCC"))
        }
        _ => None,
    }
}

fn is_carry(cell: &Cell) -> bool {
    cell.function == Some(CellFunction::Ccu2)
}

pub(crate) fn is_pad(cell: &Cell) -> bool {
    matches!(
        cell.function,
        Some(CellFunction::InputPad)
            | Some(CellFunction::OutputPad)
            | Some(CellFunction::BidirPad)
            | Some(CellFunction::ClockPad)
    )
}

fn is_multiplier(cell: &Cell) -> bool {
    cell.dsp_ports().is_some()
}

fn is_flip_flop(cell: &Cell) -> bool {
    cell.clock.is_some()
}

/// Router pin number of a flip-flop's `index`-th input. A flip-flop takes
/// `[D]` or `[D, enable]`; its reset is [`Cell::reset`], except for a reset
/// given as a second input.
pub(crate) fn ff_pin(cell: &Cell, index: usize) -> usize {
    match (cell.function.as_ref(), index) {
        (Some(CellFunction::DffE | CellFunction::DffRE), 1) => FF_PIN_CE,
        (Some(CellFunction::DffR), 1) => FF_PIN_LSR,
        _ => index,
    }
}

/// Which net drives each constant cell's output.
fn constant_nets(netlist: &GateNetlist) -> HashMap<GateNetId, bool> {
    netlist
        .cells
        .iter()
        .filter_map(|cell| {
            let value = constant_value(cell)?;
            Some((*cell.outputs.first()?, value))
        })
        .collect()
}

/// Put block RAM connections on the device's RAM pins, for a flow that routes
/// the netlist as it is (without [`prepare_for_routing`]).
///
/// A RAM cell lists its inputs and outputs in [`RamPorts`] order; the device
/// says which pin each lands on ([`Device::ram_input_pin`],
/// [`Device::ram_output_pin`]). Inputs with no pin, and inputs tied low that
/// configuration holds low, are left unconnected.
///
/// [`RamPorts`]: skalp_lir::gate_netlist::RamPorts
pub fn map_ram_pins(netlist: &GateNetlist, device: &dyn Device) -> GateNetlist {
    let constants = constant_nets(netlist);
    let mut mapped = netlist.clone();
    for cell in &netlist.cells {
        let Some(ports) = cell.ram_ports() else {
            continue;
        };
        for (index, &net) in cell.inputs.iter().enumerate() {
            let pin = device.ram_input_pin(cell, &ports, index).filter(|_| {
                constants.get(&net) != Some(&false)
                    || device.ram_input_needs_low_driver(cell, &ports, index)
            });
            let fanout = &mut mapped.nets[net.0 as usize].fanout;
            if let Some(entry) = fanout.iter().position(|&(c, i)| c == cell.id && i == index) {
                match pin {
                    Some(pin) => fanout[entry].1 = pin,
                    None => {
                        fanout.remove(entry);
                    }
                }
            }
        }
        for (index, &net) in cell.outputs.iter().enumerate() {
            mapped.nets[net.0 as usize].driver_pin =
                Some(device.ram_output_pin(cell, &ports, index));
        }
    }
    mapped
}

/// Give block RAM and multiplier inputs tied low a real driver where the device
/// needs one, and add the inputs a device needs held low that a cell does not
/// have ([`Device::low_driven_input_count`]: a large RAM's, a multiplier's,
/// the unexposed inputs of a Nexus ADC).
///
/// A device may be able to hold some RAM inputs high or low with configuration
/// alone; the others must be driven. This adds a constant-zero LUT per cell that
/// needs one, so those inputs are routed like any signal.
pub fn drive_constant_inputs(netlist: &GateNetlist, device: &dyn Device) -> GateNetlist {
    let constants = constant_nets(netlist);
    // A RAM whose write enable is tied low is never written: synthesis may
    // keep a write port for a memory only ever read, with its enable folded
    // to a constant
    let mut marked = netlist.clone();
    for cell in marked.cells.iter_mut() {
        let read_only = cell
            .ram_ports()
            .is_some_and(|ports| constants.get(&cell.inputs[ports.write_en]) == Some(&false));
        if read_only {
            cell.parameters.insert(
                skalp_lir::gate_netlist::RAM_READ_ONLY_PARAM.to_string(),
                "1".to_string(),
            );
        }
    }
    let netlist = &marked;
    let mut driven = netlist.clone();
    for ram in netlist.cells.iter() {
        let ports = ram.ram_ports();
        let extra_low_inputs = device.low_driven_input_count(ram);
        // Besides RAMs and multipliers, a hard block (the ADC) may have
        // inputs its primitive does not expose that must be held low
        if ports.is_none() && !is_multiplier(ram) && extra_low_inputs == 0 {
            continue;
        }
        let inputs: Vec<usize> = (0..ram.inputs.len())
            .filter(|&i| {
                constants.get(&ram.inputs[i]) == Some(&false)
                    && match &ports {
                        Some(ports) => device.ram_input_needs_low_driver(ram, ports, i),
                        None => device.dsp_input_needs_low_driver(ram, i),
                    }
            })
            .collect();
        // A netlist this already ran on (an earlier build's routed netlist)
        // has the extra inputs and the driver: they are kept, not added again
        let extended = ram
            .parameters
            .contains_key(crate::device::EXTRA_INPUTS_PARAM);
        let extra_low_inputs = if extended { 0 } else { extra_low_inputs };
        let zero_name = format!("{}.zero", ram.path);
        let existing = netlist
            .cells
            .iter()
            .find(|c| c.path == format!("{zero_name}_driver") && c.outputs.len() == 1)
            .map(|c| c.outputs[0]);
        let inputs: Vec<usize> = inputs
            .into_iter()
            .filter(|&i| Some(ram.inputs[i]) != existing)
            .collect();
        if inputs.is_empty() && extra_low_inputs == 0 {
            continue;
        }
        let net = match existing {
            Some(net) => net,
            None => {
                let net = driven.add_net(GateNet::new(GateNetId(0), zero_name.clone()));
                let mut zero = Cell::new_comb(
                    CellId(0),
                    "LUT4".to_string(),
                    ram.library.clone(),
                    0.0,
                    format!("{zero_name}_driver"),
                    Vec::new(),
                    vec![net],
                );
                zero.function = Some(CellFunction::Lut4);
                zero.lut_init = Some(0);
                driven.add_cell(zero);
                net
            }
        };
        let copy = driven
            .cells
            .iter_mut()
            .find(|c| c.id == ram.id)
            .expect("the RAM cell was copied");
        for input in inputs {
            copy.inputs[input] = net;
        }
        if extra_low_inputs > 0 {
            let first = copy.inputs.len();
            copy.parameters.insert(
                crate::device::EXTRA_INPUTS_PARAM.to_string(),
                first.to_string(),
            );
            copy.inputs.extend(vec![net; extra_low_inputs]);
            // A tied pin on the clock network takes its own constant: a
            // clock net enters the network once and reaches only clock pins
            let probe = copy.clone();
            let clock_inputs: Vec<usize> = (first..first + extra_low_inputs)
                .filter(|&i| {
                    device
                        .hard_block_input_pin(&probe, i)
                        .is_some_and(crate::device::is_clock_pin)
                })
                .collect();
            if !clock_inputs.is_empty() {
                let clock_net = driven.add_net(GateNet::new(
                    GateNetId(0),
                    format!("{}.zero_clock", ram.path),
                ));
                let mut zero = Cell::new_comb(
                    CellId(0),
                    "LUT4".to_string(),
                    ram.library.clone(),
                    0.0,
                    format!("{}.zero_clock_driver", ram.path),
                    Vec::new(),
                    vec![clock_net],
                );
                zero.function = Some(CellFunction::Lut4);
                zero.lut_init = Some(0);
                driven.add_cell(zero);
                let copy = driven
                    .cells
                    .iter_mut()
                    .find(|c| c.id == ram.id)
                    .expect("the RAM cell was copied");
                for i in clock_inputs {
                    copy.inputs[i] = clock_net;
                }
            }
        }
    }
    drive_constant_flip_flop_data(&mut driven, &constants);
    drive_constant_lut_ram_inputs(&mut driven, &constants);
    drive_constant_hard_block_inputs(&mut driven, &constants, device);
    drive_constant_pad_outputs(&mut driven, &constants);
    driven
}

/// The net of a LUT that outputs `value`, one per value and purpose: made
/// the first time it is asked for, named after `purpose`.
///
/// A netlist this already ran on (an earlier build's routed netlist, to
/// which logic was then added) has the LUT: its net is used again. A second
/// LUT of the same name would leave two cells that place and route cannot
/// tell apart by name, and a later run starting from this one's placement
/// and routes moved the first to where the second was, so the net with every
/// earlier load (a thousand flip-flops across the device) lost its route in
/// each such run.
fn constant_driver(
    netlist: &mut GateNetlist,
    drivers: &mut HashMap<bool, GateNetId>,
    library: &str,
    purpose: &str,
    value: bool,
) -> GateNetId {
    *drivers.entry(value).or_insert_with(|| {
        let name = format!("{purpose}_{}", u8::from(value));
        let init = if value { 0xFFFF } else { 0 };
        let driver_path = format!("{name}_driver");
        let existing = netlist.cells.iter().find(|c| {
            c.path == driver_path
                && c.function == Some(CellFunction::Lut4)
                && c.lut_init == Some(init)
                && c.inputs.is_empty()
                && c.outputs.len() == 1
        });
        if let Some(existing) = existing {
            return existing.outputs[0];
        }
        let net = netlist.add_net(GateNet::new(GateNetId(0), name.clone()));
        let mut driver = Cell::new_comb(
            CellId(0),
            "LUT4".to_string(),
            library.to_string(),
            0.0,
            driver_path,
            Vec::new(),
            vec![net],
        );
        driver.function = Some(CellFunction::Lut4);
        driver.lut_init = Some(init);
        netlist.add_cell(driver);
        net
    })
}

/// Give each constant input of an output or bidirectional pad (its data, and
/// a bidirectional pad's tristate control) a LUT that outputs it. Nothing
/// else drives such an input then: left unrouted, the input mux in front of
/// it passes whatever wire it selects by default, or its undriven default
/// (on the CertusPro-NX, an LED meant to stay on followed a counter bit, and
/// a bidirectional pad with its tristate control tied to "drive" stayed
/// tristated).
fn drive_constant_pad_outputs(netlist: &mut GateNetlist, constants: &HashMap<GateNetId, bool>) {
    let mut drivers: HashMap<bool, GateNetId> = HashMap::new();
    for index in 0..netlist.cells.len() {
        let cell = &netlist.cells[index];
        // Data, then (a bidirectional pad's) tristate control
        let routed_inputs = match cell.function {
            Some(CellFunction::OutputPad) => 1,
            Some(CellFunction::BidirPad) => 2,
            _ => continue,
        };
        let tied: Vec<(usize, bool)> = (0..routed_inputs.min(cell.inputs.len()))
            .filter_map(|i| Some((i, *constants.get(&cell.inputs[i])?)))
            .collect();
        let library = cell.library.clone();
        for (input, value) in tied {
            let net = constant_driver(
                netlist,
                &mut drivers,
                &library,
                "constant_pad_output",
                value,
            );
            netlist.cells[index].inputs[input] = net;
        }
    }
}

/// Replace each constant input of a hard block (a PLL, an input reference
/// generator) with a LUT that outputs it: such a block's pins come through
/// the fabric, whose input muxes cannot hold a constant.
fn drive_constant_hard_block_inputs(
    netlist: &mut GateNetlist,
    constants: &HashMap<GateNetId, bool>,
    device: &dyn Device,
) {
    let mut drivers: HashMap<bool, GateNetId> = HashMap::new();
    for index in 0..netlist.cells.len() {
        let cell = &netlist.cells[index];
        let tied: Vec<(usize, bool)> = (0..cell.inputs.len())
            .filter(|&i| device.hard_block_input_pin(cell, i).is_some())
            .filter_map(|i| Some((i, *constants.get(&cell.inputs[i])?)))
            .filter(|&(i, value)| device.hard_block_input_unrouted_value(cell, i) != Some(value))
            .collect();
        if tied.is_empty() {
            continue;
        }
        let library = cell.library.clone();
        for (input, value) in tied {
            let net = constant_driver(
                netlist,
                &mut drivers,
                &library,
                "constant_hard_block_input",
                value,
            );
            netlist.cells[index].inputs[input] = net;
        }
    }
}

/// Replace a constant flip-flop data input with a LUT that outputs it.
///
/// A flip-flop's data input cannot be held at a constant by configuration, so
/// one constant LUT per value drives every flip-flop that needs it.
fn drive_constant_flip_flop_data(netlist: &mut GateNetlist, constants: &HashMap<GateNetId, bool>) {
    let mut drivers: HashMap<bool, GateNetId> = HashMap::new();
    for index in 0..netlist.cells.len() {
        let cell = &netlist.cells[index];
        if !is_flip_flop(cell) || cell.ram_ports().is_some() || is_multiplier(cell) {
            continue;
        }
        let Some(&value) = cell.inputs.first().and_then(|net| constants.get(net)) else {
            continue;
        };
        let library = cell.library.clone();
        let net = constant_driver(netlist, &mut drivers, &library, "constant_ff_data", value);
        netlist.cells[index].inputs[0] = net;
    }
}

/// Replace each constant input of a LUT RAM (such as a read address that
/// selects one fixed word) with a LUT that outputs it: the storage LUTs'
/// address and data pins cannot be held at a constant by configuration.
fn drive_constant_lut_ram_inputs(netlist: &mut GateNetlist, constants: &HashMap<GateNetId, bool>) {
    let mut drivers: HashMap<bool, GateNetId> = HashMap::new();
    for index in 0..netlist.cells.len() {
        let cell = &netlist.cells[index];
        if cell.function != Some(CellFunction::DistRam16x4) {
            continue;
        }
        let tied: Vec<(usize, bool)> = (0..cell.inputs.len())
            .filter_map(|i| Some((i, *constants.get(&cell.inputs[i])?)))
            .collect();
        let library = cell.library.clone();
        for (input, value) in tied {
            let net = constant_driver(
                netlist,
                &mut drivers,
                &library,
                "constant_lut_ram_input",
                value,
            );
            netlist.cells[index].inputs[input] = net;
        }
    }
}

/// Rewrite a netlist's connectivity into what the router should route.
///
/// Rebuilds every net's fanout from the cells, because clock pins are absent
/// from it. Leaves out connections with no routing: constants (set with
/// [`emit_bits`]) and the dedicated carry path from one `CCU2` to the next.
pub fn prepare_for_routing(
    netlist: &GateNetlist,
    device: &dyn Device,
) -> (GateNetlist, TiedInputs) {
    let constants = constant_nets(netlist);
    let mut prepared = netlist.clone();
    let mut tied = TiedInputs::default();
    for net in &mut prepared.nets {
        net.fanout.clear();
        // Routed as ordinary signals: LFCPNX clock tree data is incomplete.
        net.is_clock = false;
        net.is_reset = false;
    }

    let connect = |nets: &mut Vec<GateNet>, net: GateNetId, cell: CellId, pin: usize| {
        nets[net.0 as usize].fanout.push((cell, pin));
    };
    for cell in &netlist.cells {
        if constant_value(cell).is_some() {
            continue;
        }
        if is_multiplier(cell) {
            for (index, &net) in cell.inputs.iter().enumerate() {
                if let Some(&value) = constants.get(&net) {
                    tied.values.insert((cell.id, index), value);
                } else if let Some(pin) = device.dsp_input_pin(cell, index) {
                    connect(&mut prepared.nets, net, cell.id, pin);
                }
            }
            continue;
        }
        let hard_block_pins = device.is_hard_block(cell)
            || (0..cell.outputs.len().max(cell.inputs.len())).any(|i| {
                device.hard_block_input_pin(cell, i).is_some()
                    || device.hard_block_output_pin(cell, i).is_some()
            });
        if hard_block_pins {
            // Constant inputs were given drivers ([`drive_constant_inputs`])
            for (index, &net) in cell.inputs.iter().enumerate() {
                if let Some(pin) = device.hard_block_input_pin(cell, index) {
                    connect(&mut prepared.nets, net, cell.id, pin);
                }
            }
            for (index, &net) in cell.outputs.iter().enumerate() {
                if let Some(pin) = device.hard_block_output_pin(cell, index) {
                    prepared.nets[net.0 as usize].driver_pin = Some(pin);
                }
            }
            continue;
        }
        if let Some(ports) = cell.ram_ports() {
            for (index, &net) in cell.inputs.iter().enumerate() {
                if let Some(&value) = constants.get(&net) {
                    tied.values.insert((cell.id, index), value);
                } else if let Some(pin) = device.ram_input_pin(cell, &ports, index) {
                    connect(&mut prepared.nets, net, cell.id, pin);
                }
            }
            for (index, &net) in cell.outputs.iter().enumerate() {
                prepared.nets[net.0 as usize].driver_pin =
                    Some(device.ram_output_pin(cell, &ports, index));
            }
            continue;
        }
        for (index, &net) in cell.inputs.iter().enumerate() {
            if let Some(&value) = constants.get(&net) {
                tied.values.insert((cell.id, index), value);
                continue;
            }
            if is_carry(cell) && index == 8 {
                continue;
            }
            if cell.function == Some(CellFunction::Lut5) {
                // A wide LUT's inputs 0..3 feed both of its LUTs; input 4 is
                // the select of the mux between them.
                if index < 4 {
                    connect(&mut prepared.nets, net, cell.id, index);
                    connect(&mut prepared.nets, net, cell.id, 4 + index);
                } else {
                    connect(&mut prepared.nets, net, cell.id, WIDE_LUT_PIN_SEL);
                }
                continue;
            }
            if cell.function == Some(CellFunction::DistRam16x4) && (9..=12).contains(&index) {
                // Each read address bit feeds all four storage LUTs.
                for lut in 0..4 {
                    let pin = DIST_RAM_PIN_RAD + 4 * (index - 9) + lut;
                    connect(&mut prepared.nets, net, cell.id, pin);
                }
                continue;
            }
            let pin = if is_flip_flop(cell) {
                ff_pin(cell, index)
            } else {
                index
            };
            connect(&mut prepared.nets, net, cell.id, pin);
        }
        if let Some(clock) = cell.clock {
            connect(&mut prepared.nets, clock, cell.id, FF_PIN_CLK);
        }
        if let Some(reset) = cell.reset {
            connect(&mut prepared.nets, reset, cell.id, FF_PIN_LSR);
        }
    }
    (prepared, tied)
}

/// Copy a netlist for the placer, hiding pads so only logic gets placed.
/// Take out the buffers synthesis leaves on the outputs of PLLs (it keeps
/// a named copy of a signal that is passed to an instance), connecting
/// their loads to the PLL output itself. A PLL output reaches its loads on
/// dedicated wires (the clock network, or a hard block's own clock input),
/// which a buffer placed in a logic tile would cut it off from. A buffer
/// that drives a primary output stays.
pub fn bypass_pll_output_buffers(netlist: &GateNetlist) -> Option<GateNetlist> {
    let is_buffer = |cell: &Cell| {
        matches!(
            cell.function,
            Some(CellFunction::Buf) | Some(CellFunction::ClkBuf)
        ) && cell.inputs.len() == 1
            && cell.outputs.len() == 1
            && cell.clock.is_none()
    };
    let from_pll = |net: GateNetId| {
        netlist
            .nets
            .get(net.0 as usize)
            .and_then(|n| n.driver)
            .and_then(|d| netlist.get_cell(d))
            .is_some_and(crate::device::nexus::pll::is_pll)
    };
    let outputs: std::collections::HashSet<GateNetId> = netlist.outputs.iter().copied().collect();
    // buffer output net -> the PLL output it copies
    let bypass: HashMap<GateNetId, GateNetId> = netlist
        .cells
        .iter()
        .filter(|c| is_buffer(c) && from_pll(c.inputs[0]) && !outputs.contains(&c.outputs[0]))
        .map(|c| (c.outputs[0], c.inputs[0]))
        .collect();
    if bypass.is_empty() {
        return None;
    }
    let mut out = netlist.clone();
    let through = |net: &mut GateNetId| {
        if let Some(&source) = bypass.get(net) {
            *net = source;
        }
    };
    for cell in &mut out.cells {
        if bypass.contains_key(&cell.outputs.first().copied().unwrap_or(GateNetId(u32::MAX)))
            && is_buffer(cell)
        {
            continue;
        }
        cell.inputs.iter_mut().for_each(through);
        if let Some(clock) = cell.clock.as_mut() {
            through(clock);
        }
        if let Some(reset) = cell.reset.as_mut() {
            through(reset);
        }
    }
    out.rebuild_net_connectivity();
    out.remove_dead_cells();
    Some(out)
}

pub fn logic_only_netlist(netlist: &GateNetlist) -> GateNetlist {
    let mut logic = netlist.clone();
    for cell in &mut logic.cells {
        if is_pad(cell) {
            cell.cell_type = "TIE_PAD".to_string();
            cell.function = None;
            cell.parameters.clear();
        }
    }
    logic
}

/// Fix each pad on the site its `LOC` names.
pub fn place_pads(
    device: &dyn Device,
    netlist: &GateNetlist,
    placement: &mut PlacementResult,
) -> Result<()> {
    let packages = device.packages();
    let pins = device
        .default_package()
        .and_then(|name| packages.get(name))
        .or_else(|| packages.values().next())
        .map(|p| &p.pins)
        .ok_or_else(|| emit_err("No package pin data for this device".to_string()))?;

    for cell in netlist.cells.iter().filter(|c| is_pad(c)) {
        let Some(loc) = cell.parameters.get("LOC") else {
            return Err(emit_err(format!(
                "Pad '{}' has no pin assignment. Annotate the port with @ {{ pin: \"...\" }}",
                cell.path
            )));
        };
        let &(x, y, bel) = pins.get(loc).ok_or_else(|| {
            let mut known: Vec<&str> = pins.keys().map(String::as_str).collect();
            known.sort_unstable();
            emit_err(format!(
                "Pin '{}' on '{}' has no known location. Known pins: {}",
                loc,
                cell.path,
                known.join(", ")
            ))
        })?;
        let pad_wire = device
            .bel_pin_wire(x, y, bel as usize, crate::device::CellPin::Input(0))
            .or_else(|| device.bel_pin_wire(x, y, bel as usize, crate::device::CellPin::Output(0)));
        if pad_wire.is_none() {
            return Err(emit_err(format!(
                "Pin '{loc}' on '{}' is on an IO site with no device data",
                cell.path
            )));
        }
        placement.placements.insert(
            cell.id,
            crate::placer::PlacementLoc::new(x, y, bel as usize, BelType::IoCell),
        );
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn constant_pad_outputs_get_a_driver() {
        let mut netlist = GateNetlist::new("top".to_string(), "test".to_string());
        let one = netlist.add_net(GateNet::new(GateNetId(0), "one".to_string()));
        let pad = netlist.add_net(GateNet::new(GateNetId(0), "led_pad".to_string()));
        let mut tie = Cell::new_comb(
            CellId(0),
            "TIE1_X1".to_string(),
            "test".to_string(),
            0.0,
            "tie".to_string(),
            Vec::new(),
            vec![one],
        );
        tie.function = Some(CellFunction::TieHigh);
        netlist.add_cell(tie);
        let mut obuf = Cell::new_comb(
            CellId(0),
            "SEIO33_OB".to_string(),
            "test".to_string(),
            0.0,
            "led_obuf".to_string(),
            vec![one],
            vec![pad],
        );
        obuf.function = Some(CellFunction::OutputPad);
        netlist.add_cell(obuf);

        let device =
            crate::device::ice40::Ice40Device::new(crate::device::ice40::Ice40Variant::Hx1k);
        let driven = drive_constant_inputs(&netlist, &device);
        let obuf = driven.cells.iter().find(|c| c.path == "led_obuf").unwrap();
        let driver = driven
            .cells
            .iter()
            .find(|c| c.outputs.contains(&obuf.inputs[0]))
            .expect("the pad's input has a driver");
        assert_eq!(driver.function, Some(CellFunction::Lut4));
        assert_eq!(driver.lut_init, Some(0xFFFF));
    }

    /// Run on a netlist it already ran on, to which a flip-flop with constant
    /// data was then added: the new flip-flop reads the constant LUT that is
    /// there, and no second LUT of that name is made
    #[test]
    fn a_constant_flip_flop_added_later_shares_the_driver() {
        let mut netlist = GateNetlist::new("top".to_string(), "test".to_string());
        let zero = netlist.add_net(GateNet::new(GateNetId(0), "zero".to_string()));
        let clk = netlist.add_net(GateNet::new(GateNetId(0), "clk".to_string()));
        let mut tie = Cell::new_comb(
            CellId(0),
            "TIE0_X1".to_string(),
            "test".to_string(),
            0.0,
            "tie".to_string(),
            Vec::new(),
            vec![zero],
        );
        tie.function = Some(CellFunction::TieLow);
        netlist.add_cell(tie);
        let add_ff = |netlist: &mut GateNetlist, name: &str, data: GateNetId| {
            let q = netlist.add_net(GateNet::new(GateNetId(0), format!("{name}_q")));
            let mut ff = Cell::new_seq(
                CellId(0),
                "DFF_X1".to_string(),
                "test".to_string(),
                0.0,
                name.to_string(),
                vec![data],
                vec![q],
                clk,
                None,
            );
            ff.function = Some(CellFunction::Dff);
            netlist.add_cell(ff);
        };
        add_ff(&mut netlist, "first", zero);
        let device =
            crate::device::ice40::Ice40Device::new(crate::device::ice40::Ice40Variant::Hx1k);
        let mut once = drive_constant_inputs(&netlist, &device);
        let data_of = |n: &GateNetlist, path: &str| {
            n.cells.iter().find(|c| c.path == path).unwrap().inputs[0]
        };
        let constant = data_of(&once, "first");
        assert_ne!(constant, zero, "the first flip-flop reads a constant LUT");

        // Logic added to the earlier build's netlist
        let zero = once.nets.iter().find(|n| n.name == "zero").unwrap().id;
        add_ff(&mut once, "second", zero);
        let twice = drive_constant_inputs(&once, &device);
        assert_eq!(data_of(&twice, "first"), constant);
        assert_eq!(data_of(&twice, "second"), constant, "the same LUT's net");
        let paths: std::collections::HashSet<&str> =
            twice.cells.iter().map(|c| c.path.as_str()).collect();
        assert_eq!(paths.len(), twice.cells.len(), "cell names stay unique");
        let names: std::collections::HashSet<&str> =
            twice.nets.iter().map(|n| n.name.as_str()).collect();
        assert_eq!(names.len(), twice.nets.len(), "net names stay unique");
    }

    /// Run again on a netlist it already ran on (an earlier build's routed
    /// netlist), the low inputs a multiplier needs are neither driven nor
    /// added a second time
    #[test]
    fn multiplier_low_inputs_are_added_once() {
        use skalp_lir::gate_netlist::{
            DSP_A_BITS_PARAM, DSP_B_BITS_PARAM, DSP_C_BITS, DSP_P_BITS_PARAM,
        };
        let mut netlist = GateNetlist::new("top".to_string(), "nexus".to_string());
        let zero = netlist.add_net(GateNet::new(GateNetId(0), "zero".to_string()));
        let signal = netlist.add_net(GateNet::new(GateNetId(0), "x".to_string()));
        let product = netlist.add_net(GateNet::new(GateNetId(0), "p".to_string()));
        let mut tie = Cell::new_comb(
            CellId(0),
            "TIE0_X1".to_string(),
            "nexus".to_string(),
            0.0,
            "tie".to_string(),
            Vec::new(),
            vec![zero],
        );
        tie.function = Some(CellFunction::TieLow);
        netlist.add_cell(tie);
        // A and B, the C bits, then the two signed inputs (tied low)
        let mut inputs = vec![signal; 36 + DSP_C_BITS];
        inputs.extend([zero, zero]);
        let mut mult = Cell::new_comb(
            CellId(0),
            "MULT18X18".to_string(),
            "nexus".to_string(),
            0.0,
            "m".to_string(),
            inputs,
            vec![product],
        );
        for (name, value) in [
            (DSP_A_BITS_PARAM, "18"),
            (DSP_B_BITS_PARAM, "18"),
            (DSP_P_BITS_PARAM, "36"),
        ] {
            mult.parameters.insert(name.to_string(), value.to_string());
        }
        netlist.add_cell(mult);
        let device =
            crate::device::nexus::NexusDevice::new(crate::device::nexus::NexusVariant::Lifcl40);
        let once = drive_constant_inputs(&netlist, &device);
        let twice = drive_constant_inputs(&once, &device);
        let m = |n: &GateNetlist| n.cells.iter().find(|c| c.path == "m").unwrap().clone();
        assert!(
            m(&once).inputs.len() > m(&netlist).inputs.len(),
            "low inputs added"
        );
        assert_eq!(twice.cells.len(), once.cells.len(), "no second driver");
        assert_eq!(m(&twice).inputs, m(&once).inputs, "inputs as they were");
        let paths: std::collections::HashSet<&str> =
            twice.cells.iter().map(|c| c.path.as_str()).collect();
        assert_eq!(paths.len(), twice.cells.len(), "cell names stay unique");
    }

    /// A bidirectional pad that always drives: its tristate control is tied
    /// to a constant, which must reach the pad through a LUT like its data
    #[test]
    fn constant_bidir_pad_tristate_gets_a_driver() {
        let mut netlist = GateNetlist::new("top".to_string(), "test".to_string());
        let zero = netlist.add_net(GateNet::new(GateNetId(0), "zero".to_string()));
        let data = netlist.add_net(GateNet::new(GateNetId(0), "data".to_string()));
        let read = netlist.add_net(GateNet::new(GateNetId(0), "read".to_string()));
        let mut tie = Cell::new_comb(
            CellId(0),
            "TIE0_X1".to_string(),
            "test".to_string(),
            0.0,
            "tie".to_string(),
            Vec::new(),
            vec![zero],
        );
        tie.function = Some(CellFunction::TieLow);
        netlist.add_cell(tie);
        let mut bidir = Cell::new_comb(
            CellId(0),
            "SEIO18".to_string(),
            "test".to_string(),
            0.0,
            "dq_iobuf".to_string(),
            vec![data, zero],
            vec![read],
        );
        bidir.function = Some(CellFunction::BidirPad);
        netlist.add_cell(bidir);

        let device =
            crate::device::ice40::Ice40Device::new(crate::device::ice40::Ice40Variant::Hx1k);
        let driven = drive_constant_inputs(&netlist, &device);
        let bidir = driven.cells.iter().find(|c| c.path == "dq_iobuf").unwrap();
        assert_eq!(bidir.inputs[0], data, "the routed data input is kept");
        let driver = driven
            .cells
            .iter()
            .find(|c| c.outputs.contains(&bidir.inputs[1]))
            .expect("the pad's tristate control has a driver");
        assert_eq!(driver.function, Some(CellFunction::Lut4));
        assert_eq!(driver.lut_init, Some(0));
    }

    /// A LUT RAM read at a fixed address: its address pins cannot be held
    /// at a constant by configuration, so each constant gets a LUT driver
    #[test]
    fn constant_lut_ram_inputs_get_a_driver() {
        let mut netlist = GateNetlist::new("top".to_string(), "test".to_string());
        let tie = |netlist: &mut GateNetlist, value: bool| {
            let net = netlist.add_net(GateNet::new(GateNetId(0), format!("tie{value}")));
            let mut cell = Cell::new_comb(
                CellId(0),
                "TIE".to_string(),
                "test".to_string(),
                0.0,
                format!("tie{value}_cell"),
                Vec::new(),
                vec![net],
            );
            cell.function = Some(if value {
                CellFunction::TieHigh
            } else {
                CellFunction::TieLow
            });
            netlist.add_cell(cell);
            net
        };
        let (zero, one) = (tie(&mut netlist, false), tie(&mut netlist, true));
        let signal = netlist.add_net(GateNet::new(GateNetId(0), "wd".to_string()));
        let out = netlist.add_net(GateNet::new(GateNetId(0), "q".to_string()));
        // 4 data, 4 write address, write enable, 4 read address (word 1)
        let mut inputs = vec![signal; 9];
        inputs.extend([one, zero, zero, zero]);
        let mut ram = Cell::new_comb(
            CellId(0),
            "DPR16X4".to_string(),
            "test".to_string(),
            0.0,
            "ram".to_string(),
            inputs,
            vec![out],
        );
        ram.function = Some(CellFunction::DistRam16x4);
        netlist.add_cell(ram);

        let device =
            crate::device::ice40::Ice40Device::new(crate::device::ice40::Ice40Variant::Hx1k);
        let driven = drive_constant_inputs(&netlist, &device);
        let ram = driven.cells.iter().find(|c| c.path == "ram").unwrap();
        assert_eq!(&ram.inputs[..9], &[signal; 9], "signals stay");
        for (pin, value) in [(9, 0xFFFF), (10, 0), (11, 0), (12, 0)] {
            let driver = driven
                .cells
                .iter()
                .find(|c| c.outputs.contains(&ram.inputs[pin]))
                .expect("the address pin has a driver");
            assert_eq!(driver.function, Some(CellFunction::Lut4), "pin {pin}");
            assert_eq!(driver.lut_init, Some(value), "pin {pin}");
        }
    }
}
