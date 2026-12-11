//! The wires a placement implies, as SPEF
//!
//! Before a design is routed its wires are an estimate (see
//! [`super::wires`]). Written in the format extraction tools write real
//! wires in, any timing tool can time the placement with the same wires
//! Skalp's own analysis uses: each net is the tree from its driver to its
//! pins, every connection a resistor with half its capacitance at either
//! end.

use super::design::{Design, NetPin, Terminals};
use super::wires::{net_wires, LaidWire, NetWire, WireModel};
use super::Lef;
use std::fmt::Write as _;

/// The estimated wires of a placed design as a SPEF file. Capacitance to
/// neighbours is part of each net's capacitance to ground: which net is
/// beside which is not known before routing.
pub fn write_spef(design: &Design, lef: &Lef, model: &WireModel) -> String {
    let terminals = Terminals::of(design, lef);
    let mut out = header(design);
    write_wires(&mut out, design, &net_wires(design, lef, &terminals, model));
    out
}

fn header(design: &Design) -> String {
    let mut out = String::new();
    let _ = writeln!(out, "*SPEF \"IEEE 1481-1998\"");
    let _ = writeln!(out, "*DESIGN \"{}\"", design.name);
    let _ = writeln!(out, "*DATE \"\"");
    let _ = writeln!(out, "*VENDOR \"SKALP\"");
    let _ = writeln!(out, "*PROGRAM \"skalp\"");
    let _ = writeln!(out, "*VERSION \"{}\"", env!("CARGO_PKG_VERSION"));
    let _ = writeln!(out, "*DESIGN_FLOW \"PIN_CAP NONE\" \"NAME_SCOPE LOCAL\"");
    let _ = writeln!(out, "*DIVIDER /");
    let _ = writeln!(out, "*DELIMITER :");
    let _ = writeln!(out, "*BUS_DELIMITER [ ]");
    let _ = writeln!(out, "*T_UNIT 1 PS");
    let _ = writeln!(out, "*C_UNIT 1 FF");
    let _ = writeln!(out, "*R_UNIT 1 OHM");
    let _ = writeln!(out, "*L_UNIT 1 HENRY");
    out
}

/// As [`write_spef`], with the nets' wires as their routes lay them:
/// `wires` is what [`WireModel::laid_wires`] makes of
/// [`super::route::Routed::wires`]. A point of a wire that is no pin is
/// named after its net (`net:3`).
pub fn write_routed_spef(design: &Design, wires: &[Option<NetWire>]) -> String {
    let mut out = header(design);
    write_wires(&mut out, design, wires);
    out
}

/// What each routed net's wire comes to, as CSV, to compare with a
/// detailed route and its extraction: the net, its pins, the microns of
/// wire on each layer that any net has wire on, its vias and their
/// resistance, and the whole wire's resistance and capacitance. `laid`
/// is [`super::route::Routed::wires`], `wires` what
/// [`WireModel::laid_wires`] makes of it.
pub fn routed_wires_csv(
    design: &Design,
    lef: &Lef,
    laid: &[Option<LaidWire>],
    wires: &[Option<NetWire>],
) -> String {
    let mut on_layer = vec![false; lef.layers.len()];
    for run in laid
        .iter()
        .flatten()
        .flat_map(|wire| &wire.links)
        .flat_map(|link| &link.runs)
    {
        on_layer[run.layer] = true;
    }
    let layers: Vec<usize> = (0..lef.layers.len()).filter(|&l| on_layer[l]).collect();
    let mut out = String::from("net,pins");
    for &layer in &layers {
        let _ = write!(out, ",{}_um", lef.layers[layer].name);
    }
    out.push_str(",vias,via_ohm,resistance_ohm,capacitance_ff\n");
    for ((net, laid), wire) in design.nets.iter().zip(laid).zip(wires) {
        let (Some(laid), Some(wire)) = (laid, wire) else {
            continue;
        };
        let mut length = vec![0.0; lef.layers.len()];
        for run in laid.links.iter().flat_map(|link| &link.runs) {
            length[run.layer] += run.weight * (run.to - run.from).abs() as f64 / design.dbu as f64;
        }
        let _ = write!(out, "{},{}", net.name, net.pins.len());
        for &layer in &layers {
            let _ = write!(out, ",{:.3}", length[layer]);
        }
        let vias = laid.links.iter().filter(|link| link.via_ohm > 0.0);
        let _ = writeln!(
            out,
            ",{},{:.3},{:.3},{:.4}",
            vias.clone().count(),
            vias.map(|link| link.via_ohm).sum::<f64>(),
            wire.branches.iter().map(|b| b.resistance_ohm).sum::<f64>(),
            wire.capacitance_ff()
        );
    }
    out
}

fn write_wires(out: &mut String, design: &Design, wires: &[Option<NetWire>]) {
    for (net, wire) in design.nets.iter().zip(wires) {
        let Some(wire) = wire else {
            continue;
        };
        // Each end as SPEF names it, and whether it drives the net
        let mut ends: Vec<(String, bool)> = wire
            .ends
            .iter()
            .enumerate()
            .map(|(position, &index)| match &net.pins[index] {
                NetPin::Port(port) => (design.pins[*port].name.clone(), true),
                NetPin::Cell { component, pin } => (
                    format!("{}:{pin}", design.components[*component].name),
                    position == 0,
                ),
            })
            .collect();
        // The wire's own points, after the pins
        ends.extend((1..=wire.joints).map(|joint| (format!("{}:{joint}", net.name), false)));
        let _ = writeln!(out, "\n*D_NET {} {:.6}", net.name, wire.capacitance_ff());
        let _ = writeln!(out, "*CONN");
        for ((name, drives), &index) in ends.iter().zip(&wire.ends) {
            match &net.pins[index] {
                NetPin::Port(port) => {
                    let direction = if design.pins[*port].is_input {
                        "I"
                    } else {
                        "O"
                    };
                    let _ = writeln!(out, "*P {name} {direction}");
                }
                NetPin::Cell { .. } => {
                    let _ = writeln!(out, "*I {name} {}", if *drives { "O" } else { "I" });
                }
            }
        }
        let mut at_end = vec![0.0; ends.len()];
        for branch in &wire.branches {
            at_end[branch.from] += branch.capacitance_ff / 2.0;
            at_end[branch.to] += branch.capacitance_ff / 2.0;
        }
        let _ = writeln!(out, "*CAP");
        for (number, ((name, _), capacitance)) in ends.iter().zip(&at_end).enumerate() {
            let _ = writeln!(out, "{} {name} {capacitance:.6}", number + 1);
        }
        let _ = writeln!(out, "*RES");
        for (number, branch) in wire.branches.iter().enumerate() {
            let _ = writeln!(
                out,
                "{} {} {} {:.6}",
                number + 1,
                ends[branch.from].0,
                ends[branch.to].0,
                branch.resistance_ohm
            );
        }
        let _ = writeln!(out, "*END");
    }
}
