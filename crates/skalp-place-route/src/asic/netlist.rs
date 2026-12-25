//! The laid-out design as a netlist with its power: what a layout is
//! compared with (LVS)
//!
//! The gate netlist a build writes (`design_gates.v`) has the cells
//! that compute and the nets between them. The layout has more: well
//! taps and fill cells, which no net of the design names, and on every
//! cell the pins for power, ground and the wells, joined by the power
//! grid. A tool that extracts the layout's devices and compares them
//! with a netlist wants all of that in the netlist. [`powered_verilog`]
//! writes it from the design as laid out.

use super::design::{Design, NetPin};
use super::lef::{Lef, PinUse};
use super::{AsicError, Result};
use crate::collections::{HashMap, HashMapExt};
use skalp_lir::pdk_netlist::verilog_name;
use std::fmt::Write as _;

/// A name of the design as Verilog source. The design has its names as
/// DEF writes them, with a backslash before a bracket or a divider that
/// is part of the name (`s0\[0\]`); Verilog has the name itself, as an
/// escaped identifier where it is no plain one.
fn written(name: &str) -> String {
    verilog_name(&name.replace('\\', ""))
}

/// `count[3]` is bit 3 of `count`
fn bus_bit(name: &str) -> Option<(&str, usize)> {
    let (base, rest) = name.rsplit_once('[')?;
    let index = rest.strip_suffix(']')?.parse().ok()?;
    Some((base, index))
}

/// The design as structural Verilog with its power: a module of the
/// design's name whose ports are the design's pins and the power grid's
/// nets, and an instance for every component, fill cells and taps too,
/// with each pin on its net: the signal pins on the nets of the design,
/// the power, ground and well pins on the grid's net they are on.
///
/// Pins whose bits are all there (`count[0]` to `count[7]`) are declared
/// as a bus, as the gate netlist declares them.
///
/// It fails for a design without a power grid, and for a component whose
/// cell the LEF does not have.
pub fn powered_verilog(design: &Design, lef: &Lef) -> Result<String> {
    let Some(grid) = &design.power else {
        return Err(AsicError::Design(
            "the design has no power grid: there is no power net to put its cells' power pins \
             on"
            .to_string(),
        ));
    };

    // The ports: buses where every bit of a name is there, in the order
    // the pins come
    let mut widths: HashMap<&str, Vec<usize>> = HashMap::new();
    for pin in &design.pins {
        if let Some((base, bit)) = bus_bit(&pin.name) {
            widths.entry(base).or_default().push(bit);
        }
    }
    let is_bus = |base: &str| {
        let plain = verilog_name(base) == base;
        let alone = !design.pins.iter().any(|pin| pin.name == base);
        widths.get(base).is_some_and(|bits| {
            let mut sorted = bits.clone();
            sorted.sort_unstable();
            plain && alone && sorted.iter().copied().eq(0..bits.len())
        })
    };
    // How a pin of the design is written where it is used
    let port = |name: &str| match bus_bit(name) {
        Some((base, bit)) if is_bus(base) => format!("{base}[{bit}]"),
        _ => verilog_name(name),
    };

    // A net is called by the first pin of the design on it, else by its
    // own name
    let mut called: Vec<Option<String>> = vec![None; design.nets.len()];
    let mut also: Vec<(String, String)> = Vec::new();
    for pin in &design.pins {
        match &called[pin.net] {
            None => called[pin.net] = Some(port(&pin.name)),
            Some(first) => also.push((port(&pin.name), first.clone())),
        }
    }
    let reference = |net: usize| {
        called[net]
            .clone()
            .unwrap_or_else(|| written(&design.nets[net].name))
    };

    let mut out = String::new();
    let _ = writeln!(
        out,
        "// {}: the design as laid out, with its power, ground and well connections,\n// its \
         well taps and its fill cells. Written by skalp for layout-versus-schematic checks.",
        design.name
    );
    let mut ports: Vec<String> = Vec::new();
    let mut declarations = String::new();
    let mut declared: Vec<&str> = Vec::new();
    for net in &grid.nets {
        ports.push(verilog_name(&net.name));
        let _ = writeln!(declarations, "  inout {};", verilog_name(&net.name));
    }
    // In a pad ring the chip's ports are the pads' bond sides, under
    // their names outside, and the ring's own supplies; the design's
    // ports are nets between the pads and the core
    let ring = design.ring.as_ref();
    let own_supplies = || {
        ring.into_iter()
            .flat_map(|ring| &ring.supplies)
            .filter(|supply| !grid.nets.iter().any(|net| net.name == supply.net))
    };
    for supply in own_supplies() {
        ports.push(verilog_name(&supply.net));
        let _ = writeln!(declarations, "  inout {};", verilog_name(&supply.net));
    }
    // How a port is written on the bond side of its pad
    let outside = |name: &str| match bus_bit(name) {
        Some((base, bit)) if is_bus(base) => format!("{base}_PAD[{bit}]"),
        _ => verilog_name(&super::pads::bond_name(name)),
    };
    for pin in &design.pins {
        let direction = if pin.is_input { "input" } else { "output" };
        match bus_bit(&pin.name) {
            Some((base, _)) if is_bus(base) => {
                if !declared.contains(&base) {
                    declared.push(base);
                    let width = widths[base].len() - 1;
                    if ring.is_some() {
                        ports.push(format!("{base}_PAD"));
                        let _ = writeln!(declarations, "  {direction} [{width}:0] {base}_PAD;");
                        let _ = writeln!(declarations, "  wire [{width}:0] {base};");
                    } else {
                        ports.push(base.to_string());
                        let _ = writeln!(declarations, "  {direction} [{width}:0] {base};");
                    }
                }
            }
            _ if ring.is_some() => {
                ports.push(outside(&pin.name));
                let _ = writeln!(declarations, "  {direction} {};", outside(&pin.name));
                let _ = writeln!(declarations, "  wire {};", verilog_name(&pin.name));
            }
            _ => {
                ports.push(verilog_name(&pin.name));
                let _ = writeln!(declarations, "  {direction} {};", verilog_name(&pin.name));
            }
        }
    }
    let _ = writeln!(
        out,
        "module {} (\n  {}\n);",
        verilog_name(&design.name),
        ports.join(",\n  ")
    );
    out.push_str(&declarations);
    for (index, net) in design.nets.iter().enumerate() {
        if called[index].is_none() && !net.pins.is_empty() {
            let _ = writeln!(out, "  wire {};", written(&net.name));
        }
    }
    for (port, first) in &also {
        let _ = writeln!(out, "  assign {port} = {first};");
    }

    // Each component's signal pins, from the nets
    let mut signals: Vec<Vec<(&str, usize)>> = vec![Vec::new(); design.components.len()];
    for (index, net) in design.nets.iter().enumerate() {
        for pin in &net.pins {
            if let NetPin::Cell { component, pin } = pin {
                signals[*component].push((pin, index));
            }
        }
    }
    for (component, signals) in design.components.iter().zip(&signals) {
        let Some(cell) = lef.macros.get(&component.cell) else {
            return Err(AsicError::Design(format!(
                "`{}` is a `{}`, a cell the LEF given does not have: its power pins are not \
                 known",
                component.name, component.cell
            )));
        };
        let mut pins: Vec<String> = Vec::new();
        // In the order the LEF has the cell's pins
        for pin in cell.pins.values() {
            match pin.pin_use {
                PinUse::Power | PinUse::Ground => {
                    if let Some(net) = grid.nets.iter().find(|net| net.pins.contains(&pin.name)) {
                        pins.push(format!(
                            ".{}({})",
                            verilog_name(&pin.name),
                            verilog_name(&net.name)
                        ));
                    }
                }
                _ => {
                    if let Some((_, net)) = signals.iter().find(|(name, _)| *name == pin.name) {
                        pins.push(format!(".{}({})", verilog_name(&pin.name), reference(*net)));
                    }
                }
            }
        }
        let _ = writeln!(
            out,
            "  {} {} ({});",
            verilog_name(&component.cell),
            written(&component.name),
            pins.join(", ")
        );
    }
    // The pad ring's cells: a pad with its port's net on the core's side
    // and the chip's port on the bond side, every cell with the supplies
    // the ring carries
    for (index, c) in ring
        .into_iter()
        .flat_map(|ring| ring.cells.iter().enumerate())
    {
        let ring = ring.expect("a cell of the ring has its ring");
        let Some(cell) = lef.macros.get(&c.cell) else {
            return Err(AsicError::Design(format!(
                "`{}` is a `{}`, a cell the LEF given does not have",
                c.name, c.cell
            )));
        };
        let seat = ring.ports.iter().find(|seat| seat.cell == index);
        let mut pins: Vec<String> = Vec::new();
        // A bond pad is on the net of the pad's pin it lies on
        if let Some(bond) = ring.bonds.iter().find(|bond| bond.cell == index) {
            let supply = ring.supplies.iter().find(|supply| supply.pin == bond.on);
            let port = ring
                .ports
                .iter()
                .find(|seat| seat.cell == bond.pad && seat.bond_pin == bond.on);
            let net = match (supply, port) {
                (Some(supply), _) => Some(verilog_name(&supply.net)),
                (None, Some(seat)) => Some(outside(&design.pins[seat.port].name)),
                (None, None) => None,
            };
            if let Some(net) = net {
                pins.push(format!(".{}({net})", verilog_name(&bond.pin)));
            }
            let _ = writeln!(
                out,
                "  {} {} ({});",
                verilog_name(&c.cell),
                written(&c.name),
                pins.join(", ")
            );
            continue;
        }
        for pin in cell.pins.values() {
            let net = match pin.pin_use {
                PinUse::Power | PinUse::Ground => ring
                    .supplies
                    .iter()
                    .find(|supply| supply.pin == pin.name)
                    .map(|supply| verilog_name(&supply.net)),
                _ => seat.and_then(|seat| {
                    let port = &design.pins[seat.port];
                    if pin.name == seat.core_pin {
                        Some(reference(port.net))
                    } else if pin.name == seat.bond_pin {
                        Some(outside(&port.name))
                    } else {
                        None
                    }
                }),
            };
            if let Some(net) = net {
                pins.push(format!(".{}({net})", verilog_name(&pin.name)));
            }
        }
        let _ = writeln!(
            out,
            "  {} {} ({});",
            verilog_name(&c.cell),
            written(&c.name),
            pins.join(", ")
        );
    }
    let _ = writeln!(out, "endmodule");
    Ok(out)
}
