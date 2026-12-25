//! The power grid: how supply and ground reach every cell
//!
//! A standard cell takes its supply from two rails that it draws along
//! its top and bottom edge; the cells of a row abut, so their rails join
//! into two that run the length of the row, and neighbouring rows are
//! turned so that they share one. Rails alone are long and thin. Above
//! them the grid lays straps: wide wires on the upper layers, crossing
//! the rails, with vias down to every rail of their net they cross, so
//! that no cell is far from thick metal.
//!
//! - **Rails.** Read from the cells in use: a power or ground pin that
//!   reaches from one side of its cell to the other is a piece of a rail.
//!   Its name is the net's (`VPWR`, `VGND`); other power and ground pins
//!   of the cells (well connections) join the same nets.
//! - **Straps.** On the highest routing layer that crosses the rails,
//!   straps of each net evenly over the core, as many as keep those of
//!   a net within [`PowerOptions::pitch_um`] of each other. If there is a layer above it, the same again across those
//!   straps, joining them.
//! - **Vias.** Where a strap crosses a rail or a strap of its own net,
//!   the two are joined through every layer between them: on each cut
//!   layer as many cuts as fit in the crossing by that layer's rules (cut
//!   width, spacing, how far metal must reach beyond a cut), with a pad
//!   on each layer in between, grown to the layer's least area. Pads on
//!   a rail stay inside the rail, where the cells leave room for them.
//! - **Widths.** A strap is as wide as its layer's least width, as
//!   [`PowerOptions::width_um`] asks, and as its vias need: one cut with
//!   its metal around it must fit across the strap.
//!
//! - **Pads.** Inside a pad ring whose file names the pins that carry
//!   the core's supply (`core_supply`), the grid is joined to those
//!   pins' rails in the ring's cells: from the top layer wires go out
//!   over the pads wherever a strap points at them (see [`join_ring`]).
//!   A net of which no wire gets to a rail is an error, not a grid
//!   left open.
//!
//! The grid is metal like any other: it goes into the DEF (special nets,
//! their vias, a pin for each net on its topmost strap), and routing and
//! wire estimates count it among the metal that is there before any net
//! is routed.
//!
//! Not done: sizing the straps by the current they carry (no power
//! analysis feeds this yet), rings around the core, macros and their
//! pins, and more than one supply. The wires to the pads are as wide as
//! the room between the straps' lines gives, not sized by the pads'
//! current.

use super::design::{Component, Design};
use super::lef::{Cut, Direction, Lef, PinUse};
use super::pads::{sheet_round_pins, Ring, Side};
use super::{AsicError, Result};
use std::collections::HashMap;
use std::fmt::Write as _;

/// What DEF calls a wire that takes a supply from the pads to the
/// core's grid
pub const TO_THE_PADS: &str = "IOWIRE";

/// A box: x0, y0, x1, y1, in database units
type Box = (i64, i64, i64, i64);

/// How the grid is laid
#[derive(Debug, Clone, Copy, PartialEq, Default)]
pub struct PowerOptions {
    /// The most from one strap of a net to the next of the same net, in
    /// microns: as many straps as keep within it are spread evenly over
    /// the core. Ten row heights when not given
    pub pitch_um: Option<f64>,
    /// The least width of a strap, in microns; what the layer and the
    /// vias need when not given
    pub width_um: Option<f64>,
}

/// One of the grid's nets
#[derive(Debug, Clone, PartialEq)]
pub struct PowerNet {
    pub name: String,
    pub ground: bool,
    /// The cells' pins that are on it, by name
    pub pins: Vec<String>,
}

/// A via: its shapes around the point it is put at, layer by layer (the
/// metal below, the cuts, the metal above)
#[derive(Debug, Clone, PartialEq)]
pub struct Via {
    pub name: String,
    pub shapes: Vec<(String, Box)>,
}

/// A wire of the grid
#[derive(Debug, Clone, PartialEq)]
pub struct PowerWire {
    pub net: usize,
    pub layer: String,
    /// A rail along a row (the cells' own pins lie on it) or a strap
    pub rail: bool,
    /// What DEF calls its shape (`FOLLOWPIN`, `STRIPE`, another tool's
    /// `DRCFILL` and so on); empty when it has none
    pub drawn: String,
    pub shape: Box,
}

/// A via of the grid: the net, which via, and where
#[derive(Debug, Clone, Copy, PartialEq)]
pub struct Join {
    pub net: usize,
    pub via: usize,
    pub at: (i64, i64),
}

/// The power grid of a design
#[derive(Debug, Clone, PartialEq, Default)]
pub struct PowerGrid {
    pub nets: Vec<PowerNet>,
    pub vias: Vec<Via>,
    pub wires: Vec<PowerWire>,
    pub joins: Vec<Join>,
    /// Where each net is reached from outside: the net, the layer and
    /// the shape of its pin
    pub pins: Vec<(usize, String, Box)>,
}

impl PowerGrid {
    /// Put the power and ground pins of the cells in use on the grid's
    /// nets, as far as they are not on them yet
    pub fn connect(&mut self, components: &[Component], lef: &Lef) {
        let mut seen: Vec<&str> = Vec::new();
        for c in components {
            if seen.contains(&c.cell.as_str()) {
                continue;
            }
            seen.push(&c.cell);
            let Some(cell) = lef.macros.get(&c.cell) else {
                continue;
            };
            for pin in cell.pins.values() {
                let ground = match pin.pin_use {
                    PinUse::Power => false,
                    PinUse::Ground => true,
                    _ => continue,
                };
                let on_a_net = self.nets.iter().any(|net| net.pins.contains(&pin.name));
                if let (false, Some(net)) = (
                    on_a_net,
                    self.nets.iter_mut().find(|net| net.ground == ground),
                ) {
                    net.pins.push(pin.name.clone());
                }
            }
        }
    }

    /// Every piece of metal of the grid on a routing layer, vias' pads
    /// included: layer name and box
    pub fn metal(&self) -> impl Iterator<Item = (&str, Box, bool)> + '_ {
        let wires = self
            .wires
            .iter()
            .map(|wire| (wire.layer.as_str(), wire.shape, wire.rail));
        let pads = self.joins.iter().flat_map(move |join| {
            let (x, y) = join.at;
            self.vias[join.via]
                .shapes
                .iter()
                .map(move |(layer, (a, b, c, d))| {
                    (layer.as_str(), (x + a, y + b, x + c, y + d), false)
                })
        });
        wires.chain(pads)
    }

    /// Rails that no strap of their net reaches through a via: none, in
    /// a grid that holds together
    pub fn unreached_rails(&self) -> Vec<&PowerWire> {
        self.wires
            .iter()
            .filter(|wire| wire.rail)
            .filter(|rail| {
                let (x0, y0, x1, y1) = rail.shape;
                !self.joins.iter().any(|join| {
                    join.net == rail.net
                        && join.at.0 >= x0
                        && join.at.0 <= x1
                        && join.at.1 >= y0
                        && join.at.1 <= y1
                        && self.vias[join.via]
                            .shapes
                            .iter()
                            .any(|(layer, _)| *layer == rail.layer)
                })
            })
            .collect()
    }

    /// The grid in words: its nets, and what lies on each layer
    pub fn text(&self, dbu: i64) -> String {
        let um = |value: i64| value as f64 / dbu as f64;
        let mut out = String::new();
        let names: Vec<&str> = self.nets.iter().map(|net| net.name.as_str()).collect();
        let _ = writeln!(out, "Power grid: {}", names.join(", "));
        let mut layers: Vec<&str> = Vec::new();
        for wire in &self.wires {
            if !layers.contains(&wire.layer.as_str()) {
                layers.push(&wire.layer);
            }
        }
        for layer in layers {
            let on: Vec<&PowerWire> = self
                .wires
                .iter()
                .filter(|w| w.layer == layer && w.drawn != TO_THE_PADS)
                .collect();
            if on.is_empty() {
                continue;
            }
            let width = on
                .iter()
                .map(|w| (w.shape.2 - w.shape.0).min(w.shape.3 - w.shape.1))
                .max()
                .unwrap_or(0);
            let length: i64 = on
                .iter()
                .map(|w| (w.shape.2 - w.shape.0).max(w.shape.3 - w.shape.1))
                .sum();
            let kind = if on.iter().all(|w| w.rail) {
                "rails"
            } else {
                "straps"
            };
            let _ = writeln!(
                out,
                "  {layer}: {} {kind} {:.2} um wide, {:.0} um in all",
                on.len(),
                um(width),
                um(length)
            );
        }
        let cuts: usize = self
            .joins
            .iter()
            .map(|join| self.vias[join.via].shapes.len().saturating_sub(2))
            .sum();
        let _ = writeln!(out, "  {} vias, {cuts} cuts", self.joins.len());
        let out_to = |net: usize| {
            self.wires
                .iter()
                .filter(|w| w.net == net && w.drawn == TO_THE_PADS)
                .count()
        };
        if (0..self.nets.len()).any(|net| out_to(net) > 0) {
            let each: Vec<String> = self
                .nets
                .iter()
                .enumerate()
                .map(|(net, of)| format!("{} by {}", of.name, out_to(net)))
                .collect();
            let _ = writeln!(
                out,
                "  joined to the pad ring's rails: {} wires",
                each.join(", ")
            );
        }
        out
    }
}

/// A rail as the cells draw it: the net's pin name, whether it is
/// ground, the layer, and the box
type Rail = (String, bool, String, Box);

/// The rails of the design's rows and the power pins of its cells
fn rails(design: &Design, lef: &Lef) -> (Vec<Rail>, Vec<(String, bool)>) {
    // Where rails lie in a cell as drawn: pin, ground, layer, span, height
    let mut spans: Vec<(&str, bool, &str, i64, i64, i64)> = Vec::new();
    let mut pins: Vec<(String, bool)> = Vec::new();
    let mut seen: Vec<&str> = Vec::new();
    for c in &design.components {
        if seen.contains(&c.cell.as_str()) {
            continue;
        }
        seen.push(&c.cell);
        let Some(cell) = lef.macros.get(&c.cell) else {
            continue;
        };
        for pin in cell.pins.values() {
            let ground = match pin.pin_use {
                PinUse::Power => false,
                PinUse::Ground => true,
                _ => continue,
            };
            if !pins.iter().any(|(name, _)| *name == pin.name) {
                pins.push((pin.name.clone(), ground));
            }
            for (layer, rect) in &pin.shapes {
                let on_metal = lef.layers.iter().any(|l| l.name == *layer);
                if on_metal && rect.x0 <= 0.0 && rect.x1 >= cell.width {
                    let span = (
                        pin.name.as_str(),
                        ground,
                        layer.as_str(),
                        design.to_dbu(rect.y0),
                        design.to_dbu(rect.y1),
                        c.height,
                    );
                    if !spans.contains(&span) {
                        spans.push(span);
                    }
                }
            }
        }
    }
    let mut rails: Vec<Rail> = Vec::new();
    for row in &design.rows {
        for &(pin, ground, layer, low, high, height) in &spans {
            if height != row.height {
                continue;
            }
            let (low, high) = if row.orient.is_upside_down() {
                (height - high, height - low)
            } else {
                (low, high)
            };
            let rail = (
                pin.to_string(),
                ground,
                layer.to_string(),
                (row.x, row.y + low, row.end(), row.y + high),
            );
            if !rails.contains(&rail) {
                rails.push(rail);
            }
        }
    }
    (rails, pins)
}

/// How far metal reaches beyond a cut along x and along y, for the two
/// ways a layer's rule may be turned
fn turned((small, large): (f64, f64)) -> [(f64, f64); 2] {
    [(small, large), (large, small)]
}

/// What confines a via's cuts on one side: nothing (the pad may reach
/// beyond the crossing), or the metal's own edges across x or across y
#[derive(Debug, Clone, Copy, PartialEq)]
enum Confined {
    Free,
    AcrossX,
    AcrossY,
}

/// The cuts of one cut layer in a crossing, in database units
#[derive(Debug, Clone, Copy, PartialEq)]
struct Fit {
    /// Columns and rows of cuts
    cuts: (i64, i64),
    /// How far the metal below and above reaches beyond the cuts, along
    /// x and along y
    under: (i64, i64),
    over: (i64, i64),
    /// How far the cuts stay inside the crossing's edges, along x and y
    margin: (i64, i64),
}

/// The cuts of one cut layer in a crossing `width` by `height` (database
/// units): the most that fit with the metal confined as said, and of
/// those the way with the least metal around. `None` when not one fits.
fn cuts_in(
    cut: &Cut,
    (width, height): (i64, i64),
    below: Confined,
    above: Confined,
    dbu: f64,
) -> Option<Fit> {
    let to = |microns: f64| (microns * dbu).round() as i64;
    let (size, spacing) = (to(cut.width), to(cut.spacing));
    let mut best: Option<Fit> = None;
    for under in turned(cut.below) {
        for over in turned(cut.above) {
            let (under, over) = ((to(under.0), to(under.1)), (to(over.0), to(over.1)));
            let take = |confined: Confined, reach: (i64, i64)| match confined {
                Confined::Free => (0, 0),
                Confined::AcrossX => (reach.0, 0),
                Confined::AcrossY => (0, reach.1),
            };
            let (a, b) = (take(below, under), take(above, over));
            let margin = (a.0.max(b.0), a.1.max(b.1));
            let count = |room: i64| {
                if room < size {
                    0
                } else {
                    (room - size) / (size + spacing) + 1
                }
            };
            let cuts = (count(width - 2 * margin.0), count(height - 2 * margin.1));
            if cuts.0 == 0 || cuts.1 == 0 {
                continue;
            }
            let key = |fit: &Fit| {
                (
                    fit.cuts.0 * fit.cuts.1,
                    -(fit.under.0 + fit.under.1 + fit.over.0 + fit.over.1),
                )
            };
            let fit = Fit {
                cuts,
                under,
                over,
                margin,
            };
            if best.is_none_or(|had| key(&fit) > key(&had)) {
                best = Some(fit);
            }
        }
    }
    best
}

/// The least width across which one cut fits with its metal, in
/// database units: the cut and the smaller reach of the metal on the
/// confined side, twice
fn least_width(cut: &Cut, reach: (f64, f64), dbu: f64) -> i64 {
    ((cut.width + 2.0 * reach.0) * dbu).round() as i64
}

/// Lays the grid's vias, keeping one definition of each shape
struct Vias<'a> {
    lef: &'a Lef,
    dbu: f64,
    /// The manufacturing grid, in database units
    grid: i64,
    vias: Vec<Via>,
}

impl Vias<'_> {
    /// The vias that join layer `from` to layer `to` (indices into the
    /// LEF's layers, `from` below `to`) in the crossing `area`: one for
    /// every cut layer between them, all at the crossing's middle. The
    /// metal on `from` is confined as `below` says, that on `to` as
    /// `above` says; pads on the layers between are free.
    fn stack(
        &mut self,
        from: usize,
        to: usize,
        area: Box,
        below: Confined,
        above: Confined,
    ) -> Result<(Vec<usize>, (i64, i64))> {
        let snap = |value: i64| value.div_euclid(self.grid) * self.grid;
        let at = (snap((area.0 + area.2) / 2), snap((area.1 + area.3) / 2));
        // The crossing as it lies around that point, on the grid
        let half = (
            snap((area.2 - at.0).min(at.0 - area.0)),
            snap((area.3 - at.1).min(at.1 - area.1)),
        );
        let size = (2 * half.0, 2 * half.1);
        // Per layer of the stack: its pad, as far as the cuts ask
        let mut pads: Vec<Option<Box>> = vec![None; to - from + 1];
        let mut cut_shapes: Vec<Vec<Box>> = Vec::with_capacity(to - from);
        for layer in from..to {
            let Some(cut) = &self.lef.layers[layer].cut_above else {
                return Err(AsicError::Power(format!(
                    "the LEF files give no rules for the cut layer above `{}` (width, spacing \
                     and enclosure): the power grid cannot be joined through it",
                    self.lef.layers[layer].name
                )));
            };
            let under = if layer == from { below } else { Confined::Free };
            let over = if layer + 1 == to {
                above
            } else {
                Confined::Free
            };
            let Some(fit) = cuts_in(cut, size, under, over, self.dbu) else {
                return Err(AsicError::Power(format!(
                    "no `{}` cut fits where `{}` and `{}` of the power grid cross ({:.3} by \
                     {:.3} um)",
                    cut.name,
                    self.lef.layers[from].name,
                    self.lef.layers[to].name,
                    size.0 as f64 / self.dbu,
                    size.1 as f64 / self.dbu
                )));
            };
            let cut_size = (cut.width * self.dbu).round() as i64;
            let step = cut_size + (cut.spacing * self.dbu).round() as i64;
            // The array in the middle of the room it has, on the grid
            let (columns, rows) = fit.cuts;
            let span = |count: i64| (count - 1) * step + cut_size;
            let corner = |half: i64, margin: i64, span: i64| {
                let low = -half + margin;
                low + snap((2 * (half - margin) - span) / 2)
            };
            let corner = (
                corner(half.0, fit.margin.0, span(columns)),
                corner(half.1, fit.margin.1, span(rows)),
            );
            let mut shapes = Vec::with_capacity((columns * rows) as usize);
            for row in 0..rows {
                for column in 0..columns {
                    let (x, y) = (corner.0 + column * step, corner.1 + row * step);
                    shapes.push((x, y, x + cut_size, y + cut_size));
                }
            }
            let around = (
                corner.0,
                corner.1,
                corner.0 + span(columns),
                corner.1 + span(rows),
            );
            let grow = |pad: &mut Option<Box>, reach: (i64, i64)| {
                let wanted = (
                    around.0 - reach.0,
                    around.1 - reach.1,
                    around.2 + reach.0,
                    around.3 + reach.1,
                );
                *pad = Some(match *pad {
                    None => wanted,
                    Some(had) => (
                        had.0.min(wanted.0),
                        had.1.min(wanted.1),
                        had.2.max(wanted.2),
                        had.3.max(wanted.3),
                    ),
                });
            };
            grow(&mut pads[layer - from], fit.under);
            grow(&mut pads[layer + 1 - from], fit.over);
            cut_shapes.push(shapes);
        }
        // Pads between the two ends stand alone: each at least as wide
        // as its layer's wires and of its layer's least area, grown
        // along the layer's direction
        let mut indices = Vec::with_capacity(to - from);
        for layer in from + 1..to {
            let this = &self.lef.layers[layer];
            let pad = pads[layer - from].as_mut().expect("a cut on either side");
            let least = (this.width * self.dbu).round() as i64;
            let widen = |low: &mut i64, high: &mut i64, to: i64| {
                if *high - *low < to {
                    let more = (to - (*high - *low) + 2 * self.grid - 1) / (2 * self.grid);
                    *low -= more * self.grid;
                    *high += more * self.grid;
                }
            };
            widen(&mut pad.0, &mut pad.2, least);
            widen(&mut pad.1, &mut pad.3, least);
            if let Some(area) = this.min_area {
                let area = area * self.dbu * self.dbu;
                if this.direction == Direction::Horizontal {
                    let across = (pad.3 - pad.1) as f64;
                    let along = (area / across).ceil() as i64;
                    widen(&mut pad.0, &mut pad.2, along);
                } else {
                    let across = (pad.2 - pad.0) as f64;
                    let along = (area / across).ceil() as i64;
                    widen(&mut pad.1, &mut pad.3, along);
                }
            }
        }
        for (offset, cuts) in cut_shapes.into_iter().enumerate() {
            let layer = from + offset;
            let cut = self.lef.layers[layer]
                .cut_above
                .as_ref()
                .expect("checked above");
            let mut shapes = vec![(
                self.lef.layers[layer].name.clone(),
                pads[offset].expect("a cut above"),
            )];
            let count = cuts.len();
            shapes.extend(cuts.into_iter().map(|shape| (cut.name.clone(), shape)));
            shapes.push((
                self.lef.layers[layer + 1].name.clone(),
                pads[offset + 1].expect("a cut below"),
            ));
            let index = match self.vias.iter().position(|via| via.shapes == shapes) {
                Some(index) => index,
                None => {
                    self.vias.push(Via {
                        name: format!("{}_{}cut_{}", cut.name, count, self.vias.len()),
                        shapes,
                    });
                    self.vias.len() - 1
                }
            };
            indices.push(index);
        }
        Ok((indices, at))
    }
}

/// Where straps go along a span from `low` to `high`: `pairs` of them,
/// evenly, the supply's a quarter of the way into each stretch and the
/// ground's three quarters. Each is put on the nearest of `tracks`
/// (start, step, count) where the layer has tracks there, and on the
/// manufacturing grid.
fn strap_places(
    (low, high): (i64, i64),
    pairs: i64,
    tracks: Option<(i64, i64, i64)>,
    grid: i64,
) -> Vec<(bool, i64)> {
    let stretch = (high - low) as f64 / pairs as f64;
    let mut places = Vec::with_capacity(2 * pairs as usize);
    for pair in 0..pairs {
        for (ground, part) in [(false, 0.25), (true, 0.75)] {
            let wanted = low as f64 + (pair as f64 + part) * stretch;
            let at = match tracks {
                Some((start, step, count)) if step > 0 && count > 0 => {
                    let nearest = ((wanted - start as f64) / step as f64).round() as i64;
                    start + nearest.clamp(0, count - 1) * step
                }
                _ => wanted.round() as i64,
            };
            places.push((ground, (at / grid) * grid));
        }
    }
    places
}

/// The pad ring's metal as it lies on the chip, for a grid that is to
/// reach the pads' supply rails
struct RingMetal {
    /// By layer, the cells' pins: the grid's net a pin is on (a pin of
    /// the core's supply), or none, and the shape
    pins: HashMap<String, Vec<(Option<usize>, Box)>>,
    /// By layer (cut layers too), the cells' blocked sheets
    sheets: HashMap<String, Vec<Box>>,
}

impl RingMetal {
    fn of(design: &Design, ring: &Ring, lef: &Lef) -> Self {
        let mut pins: HashMap<String, Vec<(Option<usize>, Box)>> = HashMap::new();
        let mut sheets: HashMap<String, Vec<Box>> = HashMap::new();
        for c in &ring.cells {
            let Some(cell) = lef.macros.get(&c.cell) else {
                continue;
            };
            let lies = |rect: &super::lef::Rect| {
                c.placed((
                    design.to_dbu(rect.x0),
                    design.to_dbu(rect.y0),
                    design.to_dbu(rect.x1),
                    design.to_dbu(rect.y1),
                ))
            };
            for pin in cell.pins.values() {
                let net = ring
                    .supplies
                    .iter()
                    .find(|supply| supply.core && supply.pin == pin.name)
                    .map(|supply| usize::from(supply.ground));
                for (layer, rect) in &pin.shapes {
                    pins.entry(layer.clone())
                        .or_default()
                        .push((net, lies(rect)));
                }
            }
            for (layer, rect) in &cell.obstructions {
                sheets.entry(layer.clone()).or_default().push(lies(rect));
            }
        }
        RingMetal { pins, sheets }
    }

    /// The pins of `net` on a layer
    fn own(&self, net: usize, layer: &str) -> Vec<Box> {
        self.pins
            .get(layer)
            .into_iter()
            .flatten()
            .filter(|(of, _)| *of == Some(net))
            .map(|(_, shape)| *shape)
            .collect()
    }

    /// What `net` must keep off on a layer: the pins that are not its
    /// own, and the blocked sheets but for what lies within `clearance`
    /// of its own pins (a pad's LEF blocks a layer as one sheet, its
    /// pins' metal under it)
    fn blocked(&self, net: usize, layer: &str, clearance: i64) -> Vec<Box> {
        let own = self.own(net, layer);
        let mut blocked: Vec<Box> = self
            .pins
            .get(layer)
            .into_iter()
            .flatten()
            .filter(|(of, _)| *of != Some(net))
            .map(|(_, shape)| *shape)
            .collect();
        for sheet in self.sheets.get(layer).into_iter().flatten() {
            let near: Vec<Box> = own
                .iter()
                .filter(|pin| {
                    pin.0 - clearance < sheet.2
                        && pin.2 + clearance > sheet.0
                        && pin.1 - clearance < sheet.3
                        && pin.3 + clearance > sheet.1
                })
                .copied()
                .collect();
            blocked.extend(sheet_round_pins(*sheet, &near, clearance).0);
        }
        blocked
    }
}

/// Whether `shape` lies wholly on the metal of `pieces`
fn covered(shape: Box, pieces: &[Box]) -> bool {
    let mut rest = vec![shape];
    for piece in pieces {
        let mut cut = Vec::new();
        for (x0, y0, x1, y1) in rest {
            if piece.0 >= x1 || piece.2 <= x0 || piece.1 >= y1 || piece.3 <= y0 {
                cut.push((x0, y0, x1, y1));
                continue;
            }
            let (low, high) = (piece.1.max(y0), piece.3.min(y1));
            for part in [
                (x0, y0, x1, low),
                (x0, high, x1, y1),
                (x0, low, piece.0.min(x1), high),
                (piece.2.max(x0), low, x1, high),
            ] {
                if part.0 < part.2 && part.1 < part.3 {
                    cut.push(part);
                }
            }
        }
        rest = cut;
        if rest.is_empty() {
            return true;
        }
    }
    rest.is_empty()
}

/// A box as a side of the ring sees it: across the way out first (low,
/// high), then along it (near, far), the way out counting up. The same
/// turn takes a box so seen back to the chip.
fn seen_from(side: Side, (x0, y0, x1, y1): Box) -> Box {
    match side {
        Side::North => (x0, y0, x1, y1),
        Side::South => (x0, -y1, x1, -y0),
        Side::East => (y0, x0, y1, x1),
        Side::West => (y0, -x1, y1, -x0),
    }
}

fn on_the_chip(side: Side, (a0, d0, a1, d1): Box) -> Box {
    match side {
        Side::North => (a0, d0, a1, d1),
        Side::South => (a0, -d1, a1, -d0),
        Side::East => (d0, a0, d1, a1),
        Side::West => (-d1, a0, -d0, a1),
    }
}

/// A strap of the grid that points at a side of the ring: its net, the
/// span it takes across the way out, and where it ends (as the side
/// sees it)
struct Outward {
    net: usize,
    side: Side,
    /// The spans the wire may take across the way out (low, high), the
    /// widest first: the first that gets to a rail is drawn
    ways: Vec<(i64, i64)>,
    from: i64,
    /// The strap below that the wire out is to be joined to first, when
    /// it is not the strap's own layer that goes out
    over: Option<(usize, Box)>,
}

/// Join the grid to the core's supply rails in the pad ring.
///
/// The pads, fillers and corners of a ring carry the core's supply
/// round the chip on rails of their own, pins of every cell that meet
/// side by side. From the grid's top layer a wire goes out to them
/// wherever a strap points at the ring: from both ends of the top
/// layer's straps, and from each end of the straps below, where a
/// piece of the top layer is laid along the strap and joined to it
/// (beyond the strap's end, the strap drawn on under it, where the
/// ring leaves that room; else over the strap's last stretch). A wire
/// is as wide as the first of its spans that gets to a rail: the wide
/// one where the next strap's line leaves room, else the strap's. A wire
/// goes out as far as the ring's cells leave the top layer free, to the
/// highest rail of its net it gets over: a rail on the top layer itself
/// it runs into, one below it is joined to through vias, where the
/// cells' blocked metal and the other pins leave room for every pad
/// and cut. A wire that reaches no rail is not drawn.
///
/// Returns how many wires each net was joined by.
#[allow(clippy::too_many_arguments)]
fn join_ring(
    design: &Design,
    ring: &Ring,
    lef: &Lef,
    top: usize,
    outward: &[Outward],
    vias: &mut Vias,
    wires: &mut Vec<PowerWire>,
    joins: &mut Vec<Join>,
) -> [usize; 2] {
    let dbu = design.dbu as f64;
    let metal = RingMetal::of(design, ring, lef);
    let clearance_of = |layer: &str| -> i64 {
        if let Some(found) = lef.layers.iter().find(|l| l.name == layer) {
            return (found.spacing.farthest() * dbu).round() as i64;
        }
        lef.layers
            .iter()
            .filter_map(|l| l.cut_above.as_ref())
            .find(|cut| cut.name == layer)
            .map_or(0, |cut| {
                (cut.most_spacing.max(cut.spacing) * dbu).round() as i64
            })
    };
    let top_name = lef.layers[top].name.as_str();
    let top_clearance = clearance_of(top_name);
    let apart = |a: Box, b: Box, by: i64| {
        a.0 - by >= b.2 || a.2 + by <= b.0 || a.1 - by >= b.3 || a.3 + by <= b.1
    };
    let mut blocked: HashMap<(usize, String), Vec<Box>> = HashMap::new();
    let mut joined = [0usize; 2];
    for out in outward {
        let net = out.net;
        let mut blocked_on = |layer: &str| -> Vec<Box> {
            blocked
                .entry((net, layer.to_string()))
                .or_insert_with(|| metal.blocked(net, layer, clearance_of(layer)))
                .clone()
        };
        for &(a0, a1) in &out.ways {
            let mut drawn = false;
            // How far out the top layer is free
            let mut limit = seen_from(out.side, ring.die).3;
            for shape in blocked_on(top_name) {
                let (b0, near, b1, far) = seen_from(out.side, shape);
                if b0 < a1 + top_clearance && b1 > a0 - top_clearance && far > out.from {
                    limit = limit.min(near - top_clearance);
                }
            }
            // The rails of the net the wire gets over, the highest first
            // and of those the nearest
            let mut rails: Vec<(usize, i64, i64)> = Vec::new();
            for layer in (0..=top).rev() {
                let name = lef.layers[layer].name.as_str();
                let own = metal.own(net, name);
                let mut here: Vec<(usize, i64, i64)> = Vec::new();
                for pin in &own {
                    let (b0, near, b1, far) = seen_from(out.side, *pin);
                    if b0 >= a1 || b1 <= a0 || near < out.from || near >= limit {
                        continue;
                    }
                    let rail = (layer, near, far);
                    let whole = on_the_chip(out.side, (a0, near, a1, far));
                    if !here.contains(&rail) && covered(whole, &own) {
                        here.push(rail);
                    }
                }
                here.sort_by_key(|rail| rail.1);
                rails.extend(here);
            }
            for (layer, near, far) in rails {
                let end = far.min(limit);
                if end <= near {
                    continue;
                }
                let had = vias.vias.len();
                // Other metal of the grid on the top layer is kept off
                let clear_of_the_grid = |shape: Box| {
                    wires.iter().all(|other| {
                        if other.net == net || other.layer != top_name {
                            return true;
                        }
                        // By the layer's rule for the wider of the two and
                        // the length they run side by side
                        let narrow = |s: Box| (s.2 - s.0).min(s.3 - s.1);
                        let beside = (shape.2.min(other.shape.2) - shape.0.max(other.shape.0))
                            .max(shape.3.min(other.shape.3) - shape.1.max(other.shape.1));
                        let rule = lef.layers[top].spacing.between(
                            narrow(shape).max(narrow(other.shape)) as f64 / dbu,
                            beside as f64 / dbu,
                        );
                        apart(shape, other.shape, (rule * dbu).round() as i64)
                    })
                };
                let mut laid: Vec<Join> = Vec::new();
                let mut wire = on_the_chip(out.side, (a0, out.from, a1, end));
                let mut fits = true;
                let mut drawn_on: Option<Box> = None;
                if let Some((lower, below)) = out.over {
                    // A piece along the strap below, as long as it is
                    // wide, and the two joined under it: beyond the
                    // strap's end, the strap drawn on under it, where
                    // the ring leaves that room, and else over the
                    // strap's last stretch
                    let (b0, _, b1, _) = seen_from(out.side, below);
                    let length = a1 - a0;
                    let lower_name = lef.layers[lower].name.as_str();
                    let confined = if out.side.is_horizontal() {
                        Confined::AcrossX
                    } else {
                        Confined::AcrossY
                    };
                    let mut joint = None;
                    for beyond in [true, false] {
                        let (j0, j1) = if beyond {
                            (out.from, out.from + length)
                        } else {
                            (out.from - length, out.from)
                        };
                        let piece = on_the_chip(out.side, (a0, j0, a1, end));
                        let area = on_the_chip(out.side, (a0.max(b0), j0, a1.min(b1), j1));
                        let more = on_the_chip(out.side, (b0, out.from, b1, j1));
                        if beyond {
                            let by = clearance_of(lower_name);
                            let within = more.0 >= ring.inside.0
                                && more.1 >= ring.inside.1
                                && more.2 <= ring.inside.2
                                && more.3 <= ring.inside.3;
                            let free = blocked_on(lower_name)
                                .iter()
                                .all(|other| apart(more, *other, by));
                            if !within || !free || j1 >= end {
                                continue;
                            }
                        }
                        if !clear_of_the_grid(piece) {
                            continue;
                        }
                        // The pad above may reach beyond the strap below
                        // where the wire is the wider of the two
                        let had = vias.vias.len();
                        let Ok((stack, at)) = vias
                            .stack(lower, top, area, confined, confined)
                            .or_else(|_| vias.stack(lower, top, area, confined, Confined::Free))
                        else {
                            continue;
                        };
                        let in_the_wire = stack.iter().all(|&via| {
                            vias.vias[via].shapes.iter().all(|(name, (a, b, c, d))| {
                                let shape = (at.0 + a, at.1 + b, at.0 + c, at.1 + d);
                                let (s0, _, s1, _) = seen_from(out.side, shape);
                                name != top_name
                                    || (s0 >= a0 && s1 <= a1 && clear_of_the_grid(shape))
                            })
                        });
                        if !in_the_wire {
                            vias.vias.truncate(had);
                            continue;
                        }
                        joint = Some((piece, stack, at, beyond.then_some(more)));
                        break;
                    }
                    match joint {
                        Some((piece, stack, at, more)) => {
                            wire = piece;
                            drawn_on = more;
                            laid.extend(stack.into_iter().map(|via| Join { net, via, at }));
                        }
                        None => fits = false,
                    }
                }
                fits = fits && clear_of_the_grid(wire);
                if fits && layer < top {
                    // Down to the rail: the rail runs along the side, the
                    // wire across it
                    let area = on_the_chip(out.side, (a0, near, a1, end));
                    let (along, across) = if out.side.is_horizontal() {
                        (Confined::AcrossY, Confined::AcrossX)
                    } else {
                        (Confined::AcrossX, Confined::AcrossY)
                    };
                    match vias.stack(layer, top, area, along, across) {
                        Ok((stack, at)) => {
                            let rail_name = lef.layers[layer].name.as_str();
                            let own = metal.own(net, rail_name);
                            for &via in &stack {
                                for (name, (a, b, c, d)) in &vias.vias[via].shapes {
                                    let shape = (at.0 + a, at.1 + b, at.0 + c, at.1 + d);
                                    let by = clearance_of(name);
                                    let free = blocked_on(name)
                                        .iter()
                                        .all(|other| apart(shape, *other, by));
                                    let on_the_rail = name != rail_name || covered(shape, &own);
                                    fits = fits && free && on_the_rail;
                                }
                            }
                            laid.extend(stack.into_iter().map(|via| Join { net, via, at }));
                        }
                        Err(_) => fits = false,
                    }
                }
                if !fits {
                    vias.vias.truncate(had);
                    continue;
                }
                wires.push(PowerWire {
                    net,
                    layer: top_name.to_string(),
                    rail: false,
                    drawn: TO_THE_PADS.to_string(),
                    shape: wire,
                });
                if let (Some((lower, below)), Some(more)) = (out.over, drawn_on) {
                    // The strap below is that much longer
                    let (b0, _, b1, _) = seen_from(out.side, below);
                    let (_, _, _, far) = seen_from(out.side, more);
                    let lower_name = lef.layers[lower].name.as_str();
                    for strap in wires.iter_mut().filter(|w| w.net == net && !w.rail) {
                        let (s0, near, s1, had) = seen_from(out.side, strap.shape);
                        if strap.layer == lower_name && (s0, s1) == (b0, b1) && had < far {
                            strap.shape = on_the_chip(out.side, (s0, near, s1, far));
                        }
                    }
                }
                joins.extend(laid);
                joined[net] += 1;
                drawn = true;
                break;
            }
            if drawn {
                break;
            }
        }
    }
    joined
}

/// Lay the power grid of a floorplanned design: its rails as the rows
/// have them, straps above, and the vias between
pub fn build(design: &Design, lef: &Lef, options: &PowerOptions) -> Result<PowerGrid> {
    let dbu = design.dbu as f64;
    let grid = lef
        .manufacturing_grid
        .map_or(1, |grid| ((grid * dbu).round() as i64).max(1));
    let (rails, pins) = rails(design, lef);
    if rails.is_empty() {
        return Err(AsicError::Power(
            "the cells have no power or ground pin that runs from one side to the other: there \
             are no rails to build a power grid on"
                .into(),
        ));
    }
    // The nets: named after the rails' pins, the supply first
    let mut nets: Vec<PowerNet> = Vec::new();
    for ground in [false, true] {
        let Some((name, ..)) = rails.iter().find(|rail| rail.1 == ground) else {
            return Err(AsicError::Power(format!(
                "the cells have no {} rail",
                if ground { "ground" } else { "power" }
            )));
        };
        if let Some((other, ..)) = rails
            .iter()
            .find(|rail| rail.1 == ground && rail.0 != *name)
        {
            return Err(AsicError::Power(format!(
                "the cells' {} rails are on two pins, `{name}` and `{other}`: one supply only \
                 is supported",
                if ground { "ground" } else { "power" }
            )));
        }
        let mut on: Vec<String> = vec![name.clone()];
        for (pin, is_ground) in &pins {
            if *is_ground == ground && !on.contains(pin) {
                on.push(pin.clone());
            }
        }
        nets.push(PowerNet {
            name: name.clone(),
            ground,
            pins: on,
        });
    }
    let net_of = |ground: bool| usize::from(ground);
    let layer_index = |name: &str| lef.layers.iter().position(|l| l.name == name);
    let rail_layer = layer_index(&rails[0].2).expect("rails are on routing layers");
    if let Some(other) = rails.iter().find(|rail| rail.2 != rails[0].2) {
        return Err(AsicError::Power(format!(
            "the cells' rails are on two layers, `{}` and `{}`",
            rails[0].2, other.2
        )));
    }
    // A rail both nets claim would short them
    for (i, a) in rails.iter().enumerate() {
        for b in &rails[i + 1..] {
            let apart =
                a.3 .3 <= b.3 .1 || b.3 .3 <= a.3 .1 || a.3 .2 <= b.3 .0 || b.3 .2 <= a.3 .0;
            if a.1 != b.1 && !apart {
                return Err(AsicError::Power(format!(
                    "a power and a ground rail overlap at y = {:.3} um: the rows are not turned \
                     to share their rails",
                    a.3 .1.max(b.3 .1) as f64 / dbu
                )));
            }
        }
    }

    // The straps' layers: the highest that crosses the rails, and the
    // highest above it along them
    let Some(lower) = (rail_layer + 1..lef.layers.len())
        .rfind(|&i| lef.layers[i].direction == Direction::Vertical)
    else {
        return Err(AsicError::Power(format!(
            "no routing layer above `{}` runs across the rails: there is none to lay power \
             straps on",
            lef.layers[rail_layer].name
        )));
    };
    let upper =
        (lower + 1..lef.layers.len()).rfind(|&i| lef.layers[i].direction == Direction::Horizontal);
    let cut_above = |layer: usize| {
        lef.layers[layer].cut_above.as_ref().ok_or_else(|| {
            AsicError::Power(format!(
                "the LEF files give no rules for the cut layer above `{}` (width, spacing and \
                 enclosure): the power grid cannot be joined through it",
                lef.layers[layer].name
            ))
        })
    };
    // Widths: the layer's least, what is asked, and one cut of each via
    // the strap ends
    let even = |value: i64| ((value + 2 * grid - 1) / (2 * grid)) * 2 * grid;
    let asked = options
        .width_um
        .map_or(0, |width| (width * dbu).round() as i64);
    let least = |layer: usize| (lef.layers[layer].width * dbu).round() as i64;
    let mut lower_width = least(lower).max(asked).max(least_width(
        cut_above(lower - 1)?,
        cut_above(lower - 1)?.above,
        dbu,
    ));
    let mut upper_width = 0;
    if let Some(upper) = upper {
        lower_width = lower_width.max(least_width(cut_above(lower)?, cut_above(lower)?.below, dbu));
        upper_width = even(least(upper).max(asked).max(least_width(
            cut_above(upper - 1)?,
            cut_above(upper - 1)?.above,
            dbu,
        )));
    }
    let lower_width = even(lower_width);

    let (x0, y0, x1, y1) = design.core();
    let row_height = design.rows.iter().map(|row| row.height).max().unwrap_or(0);
    let pitch = match options.pitch_um {
        Some(pitch) if pitch > 0.0 => (pitch * dbu).round() as i64,
        Some(pitch) => {
            return Err(AsicError::Power(format!(
                "a power strap pitch of {pitch} um is not a positive length"
            )))
        }
        None => 10 * row_height,
    };
    let tracks_of = |layer: usize, at_x: bool| {
        design
            .tracks
            .iter()
            .find(|t| t.layer == lef.layers[layer].name && t.at_x == at_x)
            .map(|t| (t.start, t.step, t.count))
    };
    let fits = |span: i64, width: i64, layer: usize| -> Result<i64> {
        // As many as keep straps of a net no farther apart than asked
        let pitch = pitch.max(1);
        let pairs = ((span + pitch - 1) / pitch).max(1);
        // Two straps to a stretch, each with as much room beside it
        if span / pairs < 4 * width {
            return Err(AsicError::Power(format!(
                "the core is {:.2} um across, too little for a power and a ground strap {:.2} \
                 um wide on `{}`",
                span as f64 / dbu,
                width as f64 / dbu,
                lef.layers[layer].name
            )));
        }
        Ok(pairs)
    };

    let mut wires: Vec<PowerWire> = rails
        .iter()
        .map(|(_, ground, layer, shape)| PowerWire {
            net: net_of(*ground),
            layer: layer.clone(),
            rail: true,
            drawn: "FOLLOWPIN".to_string(),
            shape: *shape,
        })
        .collect();
    let mut vias = Vias {
        lef,
        dbu,
        grid,
        vias: Vec::new(),
    };
    let mut joins: Vec<Join> = Vec::new();

    // Straps across the rails, from the lowest rail to the highest
    let columns = strap_places(
        (x0, x1),
        fits(x1 - x0, lower_width, lower)?,
        tracks_of(lower, true),
        grid,
    );
    let (rails_low, rails_high) = rails.iter().fold((y1, y0), |(low, high), rail| {
        (low.min(rail.3 .1), high.max(rail.3 .3))
    });
    let mut lower_straps: Vec<(bool, Box)> = Vec::with_capacity(columns.len());
    for &(ground, x) in &columns {
        let shape = (
            x - lower_width / 2,
            rails_low.min(y0),
            x + lower_width / 2,
            rails_high.max(y1),
        );
        lower_straps.push((ground, shape));
        wires.push(PowerWire {
            net: net_of(ground),
            layer: lef.layers[lower].name.clone(),
            rail: false,
            drawn: "STRIPE".to_string(),
            shape,
        });
        for (_, _, _, rail) in rails.iter().filter(|rail| rail.1 == ground) {
            let area = (shape.0.max(rail.0), rail.1, shape.2.min(rail.2), rail.3);
            if area.0 >= area.2 {
                continue;
            }
            let (stack, at) = vias.stack(
                rail_layer,
                lower,
                area,
                Confined::AcrossY,
                Confined::AcrossX,
            )?;
            joins.extend(stack.into_iter().map(|via| Join {
                net: net_of(ground),
                via,
                at,
            }));
        }
    }

    // Straps along the rails on the layer above, joining those below
    let mut pins: Vec<(usize, String, Box)> = Vec::new();
    let mut upper_straps: Vec<(bool, Box)> = Vec::new();
    if let Some(upper) = upper {
        let rows = strap_places(
            (y0, y1),
            fits(y1 - y0, upper_width, upper)?,
            tracks_of(upper, false),
            grid,
        );
        for &(ground, y) in &rows {
            let shape = (x0, y - upper_width / 2, x1, y + upper_width / 2);
            upper_straps.push((ground, shape));
            wires.push(PowerWire {
                net: net_of(ground),
                layer: lef.layers[upper].name.clone(),
                rail: false,
                drawn: "STRIPE".to_string(),
                shape,
            });
            if !pins.iter().any(|(net, ..)| *net == net_of(ground)) {
                pins.push((net_of(ground), lef.layers[upper].name.clone(), shape));
            }
            for &(_, below) in lower_straps.iter().filter(|(g, _)| *g == ground) {
                let area = (below.0, shape.1, below.2, shape.3);
                let (stack, at) =
                    vias.stack(lower, upper, area, Confined::AcrossX, Confined::AcrossY)?;
                joins.extend(stack.into_iter().map(|via| Join {
                    net: net_of(ground),
                    via,
                    at,
                }));
            }
        }
    } else {
        for &(ground, shape) in &lower_straps {
            if !pins.iter().any(|(net, ..)| *net == net_of(ground)) {
                pins.push((net_of(ground), lef.layers[lower].name.clone(), shape));
            }
        }
    }
    // In a pad ring the grid takes its supply from the pads' rails
    if let Some(ring) = design
        .ring
        .as_ref()
        .filter(|ring| ring.supplies.iter().any(|supply| supply.core))
    {
        let mut outward: Vec<Outward> = Vec::new();
        // A wire out is as wide as leaves the layer half free between
        // it and the next strap's, and the spacing the layer asks of
        // its widest wires: thick metal for the long way to the pads,
        // where the straps over the core are many and short
        let top = upper.unwrap_or(lower);
        let apart = (lef.layers[top].spacing.farthest() * dbu).round() as i64;
        let columns_at: Vec<i64> = lower_straps.iter().map(|(_, s)| (s.0 + s.2) / 2).collect();
        let rows_at: Vec<i64> = upper_straps.iter().map(|(_, s)| (s.1 + s.3) / 2).collect();
        let narrow = lower_width.max(upper_width);
        let wide = |lines: &[i64], at: i64| -> Option<(i64, i64)> {
            let next = lines
                .iter()
                .map(|other| (other - at).abs())
                .filter(|distance| *distance > 0)
                .min()?;
            let width = ((next / 2).min(next - apart) / (2 * grid)) * 2 * grid;
            (width > narrow).then_some((at - width / 2, at + width / 2))
        };
        match upper {
            Some(_) => {
                for &(ground, (sx0, sy0, sx1, sy1)) in &upper_straps {
                    for (side, from) in [(Side::East, sx1), (Side::West, -sx0)] {
                        outward.push(Outward {
                            net: net_of(ground),
                            side,
                            ways: wide(&rows_at, (sy0 + sy1) / 2)
                                .into_iter()
                                .chain([(sy0, sy1)])
                                .collect(),
                            from,
                            over: None,
                        });
                    }
                }
                // Over the ends of the straps below, a piece as wide as
                // either layer asks
                let width = lower_width.max(upper_width);
                for &(ground, below) in &lower_straps {
                    let middle = (below.0 + below.2) / 2;
                    for (side, from) in [(Side::North, below.3), (Side::South, -below.1)] {
                        outward.push(Outward {
                            net: net_of(ground),
                            side,
                            ways: wide(&columns_at, middle)
                                .into_iter()
                                .chain([(middle - width / 2, middle + width / 2)])
                                .collect(),
                            from,
                            over: Some((lower, below)),
                        });
                    }
                }
            }
            None => {
                for &(ground, (sx0, sy0, sx1, sy1)) in &lower_straps {
                    for (side, from) in [(Side::North, sy1), (Side::South, -sy0)] {
                        outward.push(Outward {
                            net: net_of(ground),
                            side,
                            ways: wide(&columns_at, (sx0 + sx1) / 2)
                                .into_iter()
                                .chain([(sx0, sx1)])
                                .collect(),
                            from,
                            over: None,
                        });
                    }
                }
            }
        }
        let joined = join_ring(
            design, ring, lef, top, &outward, &mut vias, &mut wires, &mut joins,
        );
        for supply in ring.supplies.iter().filter(|supply| supply.core) {
            if joined[net_of(supply.ground)] == 0 {
                return Err(AsicError::Power(format!(
                    "no strap of `{}` reaches the pad ring's `{}` rails: on `{}`, the grid's top \
                     layer, the ring's cells leave no way from the core to a `{}` pin that a via \
                     could be set on. Without `core_supply` in the pad ring's file the grid is \
                     built without being joined to the pads",
                    nets[net_of(supply.ground)].name,
                    supply.pin,
                    lef.layers[upper.unwrap_or(lower)].name,
                    supply.pin
                )));
            }
        }
    }
    // A via at the end of a strap may reach beyond it with its pad, and
    // a pad is narrower than its strap. Where it is narrower than the
    // layer's least width (IHP's TopMetal1: a pad of 1.26 um where 1.64
    // are wanted), what stands out would be metal too narrow by
    // itself: the strap is drawn on to the pad's end
    for wire in wires.iter_mut().filter(|wire| !wire.rail) {
        let Some(layer) = lef.layers.iter().position(|l| l.name == wire.layer) else {
            continue;
        };
        let vertical = lef.layers[layer].direction == Direction::Vertical;
        let was = wire.shape;
        for join in joins.iter().filter(|join| join.net == wire.net) {
            for (_, (a, b, c, d)) in vias.vias[join.via]
                .shapes
                .iter()
                .filter(|(name, _)| *name == wire.layer)
            {
                let pad = (join.at.0 + a, join.at.1 + b, join.at.0 + c, join.at.1 + d);
                // (across the strap, then along it)
                let (pad_across, pad_along, across) = if vertical {
                    ((pad.0, pad.2), (pad.1, pad.3), (was.0, was.2))
                } else {
                    ((pad.1, pad.3), (pad.0, pad.2), (was.1, was.3))
                };
                let on_it = pad_across.0 >= across.0 && pad_across.1 <= across.1;
                let touches = if vertical {
                    pad.1 <= was.3 && pad.3 >= was.1
                } else {
                    pad.0 <= was.2 && pad.2 >= was.0
                };
                if !on_it || !touches || pad_across.1 - pad_across.0 >= least(layer) {
                    continue;
                }
                if vertical {
                    wire.shape.1 = wire.shape.1.min(pad_along.0);
                    wire.shape.3 = wire.shape.3.max(pad_along.1);
                } else {
                    wire.shape.0 = wire.shape.0.min(pad_along.0);
                    wire.shape.2 = wire.shape.2.max(pad_along.1);
                }
            }
        }
        if wire.shape != was {
            for (net, layer, shape) in pins.iter_mut() {
                if *net == wire.net && *layer == wire.layer && *shape == was {
                    *shape = wire.shape;
                }
            }
        }
    }
    // Net by net, as a DEF lists them
    pins.sort_by_key(|(net, ..)| *net);
    wires.sort_by_key(|wire| wire.net);
    joins.sort_by_key(|join| join.net);

    let grid = PowerGrid {
        nets,
        vias: vias.vias,
        wires,
        joins,
        pins,
    };
    if let Some(rail) = grid.unreached_rails().first() {
        return Err(AsicError::Power(format!(
            "no strap reaches the `{}` rail at y = {:.3} um",
            grid.nets[rail.net].name,
            rail.shape.1 as f64 / dbu
        )));
    }
    Ok(grid)
}

#[cfg(test)]
mod tests {
    use super::super::def::{read_def, write_def};
    use super::super::floorplan::floorplan;
    use super::super::route::{route, RouteOptions};
    use super::super::tests::{demo_lef, mesh, with_taps};
    use super::super::{place, FloorplanOptions};
    use super::*;

    fn with_grid() -> FloorplanOptions {
        FloorplanOptions {
            power: Some(PowerOptions::default()),
            ..with_taps()
        }
    }

    fn overlap(a: Box, b: Box) -> bool {
        a.0 < b.2 && b.0 < a.2 && a.1 < b.3 && b.1 < a.3
    }

    fn inside(a: Box, b: Box) -> bool {
        a.0 >= b.0 && a.1 >= b.1 && a.2 <= b.2 && a.3 <= b.3
    }

    #[test]
    fn rails_straps_and_vias_make_two_nets_that_hold_together() {
        let lef = demo_lef();
        let design = floorplan(&mesh(12), &lef, &with_grid()).expect("the mesh has a floorplan");
        let grid = design.power.as_ref().expect("a grid is laid");
        // Supply and ground, named after the cells' rail pins
        let names: Vec<(&str, bool)> = grid
            .nets
            .iter()
            .map(|n| (n.name.as_str(), n.ground))
            .collect();
        assert_eq!(names, [("VPWR", false), ("VGND", true)]);
        assert!(grid.nets[0].pins.iter().any(|i| i == "VPWR"));
        // A rail between every two rows and one at each end, by turns
        let rails: Vec<&PowerWire> = grid.wires.iter().filter(|w| w.rail).collect();
        assert_eq!(rails.len(), design.rows.len() + 1);
        assert!(rails.iter().all(|r| r.layer == "met1"));
        let mut by_height: Vec<(i64, usize)> = rails.iter().map(|r| (r.shape.1, r.net)).collect();
        by_height.sort_unstable();
        assert!(by_height.windows(2).all(|pair| pair[0].1 != pair[1].1));
        // The demo stack ends at met3: straps up the core on met2, and
        // along it on met3
        let straps = |layer: &str| -> Vec<&PowerWire> {
            grid.wires
                .iter()
                .filter(|w| !w.rail && w.layer == layer)
                .collect()
        };
        let (met2, met3) = (straps("met2"), straps("met3"));
        assert!(met2.len() >= 2 && met2.len() % 2 == 0);
        assert!(met3.len() >= 2 && met3.len() % 2 == 0);
        assert_eq!(
            grid.wires.len(),
            rails.len() + met2.len() + met3.len(),
            "nothing on other layers"
        );
        let core = design.core();
        for strap in &met2 {
            let (x0, y0, x1, y1) = strap.shape;
            // As wide as a via2 cut with met2 around it; on the grid
            assert_eq!(x1 - x0, 280);
            assert!(x0 >= core.0 && x1 <= core.2 && y0 <= core.1 && y1 >= core.3);
            assert_eq!((x0 % 5, x1 % 5), (0, 0));
        }
        for strap in &met3 {
            assert_eq!(strap.shape.3 - strap.shape.1, 330);
        }
        // No two wires of different nets touch on a layer
        let metal: Vec<(usize, &str, Box)> = grid
            .wires
            .iter()
            .map(|w| (w.net, w.layer.as_str(), w.shape))
            .chain(grid.joins.iter().flat_map(|join| {
                grid.vias[join.via].shapes.iter().map(move |(layer, s)| {
                    let (x, y) = join.at;
                    (
                        join.net,
                        layer.as_str(),
                        (x + s.0, y + s.1, x + s.2, y + s.3),
                    )
                })
            }))
            .collect();
        for (i, a) in metal.iter().enumerate() {
            for b in &metal[i + 1..] {
                assert!(
                    a.0 == b.0 || a.1 != b.1 || !overlap(a.2, b.2),
                    "{a:?} and {b:?}"
                );
            }
        }
        // Every strap up the core is joined to every rail of its net,
        // and to every strap of its net along the core
        for strap in &met2 {
            let crossing = |other: &PowerWire| {
                grid.joins
                    .iter()
                    .filter(|join| {
                        join.net == strap.net
                            && join.at.0 > strap.shape.0
                            && join.at.0 < strap.shape.2
                            && join.at.1 > other.shape.1
                            && join.at.1 < other.shape.3
                    })
                    .count()
            };
            for rail in rails.iter().filter(|r| r.net == strap.net) {
                assert_eq!(crossing(rail), 1, "met1 to met2 is one cut layer");
            }
            for along in met3.iter().filter(|s| s.net == strap.net) {
                assert_eq!(crossing(along), 1);
            }
        }
        assert!(grid.unreached_rails().is_empty());
        // One pin a net, on its topmost strap
        assert_eq!(grid.pins.len(), 2);
        for (net, layer, shape) in &grid.pins {
            assert_eq!(layer, "met3");
            assert!(met3.iter().any(|s| s.net == *net && s.shape == *shape));
        }
        let text = grid.text(design.dbu);
        assert!(
            text.contains("VPWR, VGND") && text.contains("met2:") && text.contains("rails"),
            "{text}"
        );
    }

    #[test]
    fn a_via_keeps_its_cut_layers_rules() {
        let lef = demo_lef();
        let design = floorplan(&mesh(12), &lef, &with_grid()).expect("the mesh has a floorplan");
        let grid = design.power.as_ref().unwrap();
        assert!(!grid.vias.is_empty());
        for via in &grid.vias {
            let (bottom, cuts, top) = (
                &via.shapes[0],
                &via.shapes[1..via.shapes.len() - 1],
                &via.shapes[via.shapes.len() - 1],
            );
            let below = lef.layers.iter().find(|l| l.name == bottom.0).unwrap();
            let rules = below.cut_above.as_ref().unwrap();
            let to = |microns: f64| (microns * 1000.0).round() as i64;
            assert!(!cuts.is_empty());
            for (i, (layer, cut)) in cuts.iter().enumerate() {
                assert_eq!(*layer, rules.name);
                assert_eq!(
                    (cut.2 - cut.0, cut.3 - cut.1),
                    (to(rules.width), to(rules.width))
                );
                assert_eq!((cut.0 % 5, cut.1 % 5), (0, 0), "on the manufacturing grid");
                // Metal reaches beyond every cut by the rule: the smaller
                // amount on two opposite sides, the larger on the others
                for (pad, reach) in [(bottom.1, rules.below), (top.1, rules.above)] {
                    assert!(inside(*cut, pad));
                    let x = (cut.0 - pad.0).min(pad.2 - cut.2);
                    let y = (cut.1 - pad.1).min(pad.3 - cut.3);
                    assert!(
                        x.min(y) >= to(reach.0) && x.max(y) >= to(reach.1),
                        "{} in {via:?}",
                        rules.name
                    );
                }
                // Cuts keep their spacing
                for (_, other) in &cuts[i + 1..] {
                    let apart = (other.0 - cut.2)
                        .max(cut.0 - other.2)
                        .max(other.1 - cut.3)
                        .max(cut.1 - other.3);
                    assert!(apart >= to(rules.spacing));
                }
            }
        }
        // On a rail the pad stays inside the rail
        for join in &grid.joins {
            let (x, y) = join.at;
            for (layer, s) in &grid.vias[join.via].shapes {
                if layer == "met1" {
                    let pad = (x + s.0, y + s.1, x + s.2, y + s.3);
                    assert!(grid
                        .wires
                        .iter()
                        .any(|w| w.rail && w.net == join.net && inside(pad, w.shape)));
                }
            }
        }
    }

    #[test]
    fn the_grid_is_written_to_def_and_read_back() {
        let lef = demo_lef();
        let (design, _) = place(&mesh(8), &lef, &with_grid()).expect("the mesh places");
        let text = write_def(&design);
        let grid = design.power.as_ref().unwrap();
        assert!(text.contains(&format!("VIAS {} ;", grid.vias.len())));
        assert!(text.contains("SPECIALNETS 2 ;"));
        assert!(text.contains("- VPWR ( * VPWR ) + USE POWER"));
        assert!(text.contains("+ SHAPE FOLLOWPIN"));
        assert!(text.contains("- VGND + NET VGND + SPECIAL + DIRECTION INOUT + USE GROUND"));
        assert!(text.contains(&format!("PINS {} ;", design.pins.len() + 2)));
        // Special nets come before the nets, vias before the components
        let at = |word: &str| text.find(word).unwrap();
        assert!(at("END VIAS") < at("COMPONENTS") && at("END SPECIALNETS") < at("\nNETS"));
        let back = read_def(&text, "mesh.def", &lef).expect("the DEF reads");
        assert_eq!(back.power.as_ref(), Some(grid));
        assert_eq!(back.pins.len(), design.pins.len());
        assert_eq!(write_def(&back), text);
    }

    #[test]
    fn a_via_made_from_a_rule_reads_as_its_shapes() {
        let lef = demo_lef();
        let text = "VERSION 5.8 ;\nDESIGN t ;\nUNITS DISTANCE MICRONS 1000 ;\n\
                    DIEAREA ( 0 0 ) ( 10000 10000 ) ;\n\
                    VIAS 1 ;\n- v12 + VIARULE M1M2_PR + CUTSIZE 150 150 + LAYERS met1 via met2 \
                    + CUTSPACING 170 170 + ENCLOSURE 85 55 55 85 + ROWCOL 1 2 ;\nEND VIAS\n\
                    PINS 1 ;\n- VPWR + NET VPWR + SPECIAL + DIRECTION INOUT + USE POWER\n\
                    + PORT + LAYER met2 ( -140 -2000 ) ( 140 2000 ) + FIXED ( 5000 5000 ) N ;\n\
                    END PINS\n\
                    SPECIALNETS 2 ;\n- VPWR ( * VPWR ) ( * VPB ) + USE POWER\n\
                    + ROUTED met1 480 + SHAPE FOLLOWPIN ( 1000 5000 ) ( 9000 * )\n\
                    NEW met2 280 + SHAPE STRIPE ( 5000 3000 ) ( * 7000 )\n\
                    NEW met3 300 + SHAPE DRCFILL ( 4000 5000 ) ( 6000 5000 )\n\
                    NEW met1 0 + SHAPE STRIPE ( 5000 5000 ) v12 ;\n\
                    - clk ( u1 CLK ) + USE CLOCK ;\nEND SPECIALNETS\nEND DESIGN\n";
        let design = read_def(text, "t.def", &lef).expect("the DEF reads");
        let grid = design.power.expect("a grid is read");
        assert_eq!(grid.nets.len(), 1, "only power and ground nets");
        assert_eq!(grid.nets[0].pins, ["VPWR", "VPB"]);
        assert_eq!(
            grid.vias[0].shapes,
            [
                ("met1".to_string(), (-320, -130, 320, 130)),
                ("via".to_string(), (-235, -75, -85, 75)),
                ("via".to_string(), (85, -75, 235, 75)),
                ("met2".to_string(), (-290, -160, 290, 160)),
            ]
        );
        assert_eq!(
            grid.wires
                .iter()
                .map(|w| (w.layer.as_str(), w.rail, w.shape))
                .collect::<Vec<_>>(),
            [
                ("met1", true, (1000, 4760, 9000, 5240)),
                ("met2", false, (4860, 3000, 5140, 7000)),
                ("met3", false, (4000, 4850, 6000, 5150)),
            ]
        );
        assert_eq!(
            grid.joins,
            [Join {
                net: 0,
                via: 0,
                at: (5000, 5000)
            }]
        );
        assert_eq!(
            grid.pins,
            [(0, "met2".to_string(), (4860, 3000, 5140, 7000))]
        );
        assert!(design.pins.is_empty());
    }

    #[test]
    fn the_grid_takes_tracks_from_routing() {
        let lef = demo_lef();
        let (bare, _) = place(&mesh(8), &lef, &with_taps()).expect("the mesh places");
        let (gridded, _) = place(&mesh(8), &lef, &with_grid()).expect("the mesh places");
        let free = |design: &Design, name: &str| -> u32 {
            let mut design = design.clone();
            design.nets.clear();
            design.pins.clear();
            let routed = route(&design, &lef, &RouteOptions::default()).expect("it routes");
            let layer = routed.layers.iter().find(|l| l.name == name).unwrap();
            layer.capacity.iter().sum()
        };
        // Same floorplan either way
        assert_eq!(bare.die, gridded.die);
        // Straps up the core take met2 tracks, straps along it met3's;
        // on met1 the vias' pads lie inside the rails, which were
        // counted before
        assert!(free(&gridded, "met2") < free(&bare, "met2"));
        assert!(free(&gridded, "met3") < free(&bare, "met3"));
        assert_eq!(free(&gridded, "met1"), free(&bare, "met1"));
        // And the nets still find their ways
        let routed = route(&gridded, &lef, &RouteOptions::default()).expect("the mesh routes");
        assert_eq!(routed.overflow(), 0, "{}", routed.text());
    }

    #[test]
    fn what_a_grid_cannot_be_built_from_is_said() {
        let design = floorplan(&mesh(6), &demo_lef(), &with_taps()).expect("a floorplan");
        let message = |lef: &Lef, options: PowerOptions| {
            build(&design, lef, &options)
                .expect_err("no grid")
                .to_string()
        };
        // A cut layer without rules
        let mut lef = demo_lef();
        lef.layers[1].cut_above = None;
        assert!(message(&lef, PowerOptions::default())
            .contains("no rules for the cut layer above `met1`"));
        // No layer across the rails
        let mut lef = demo_lef();
        lef.layers.truncate(2);
        assert!(message(&lef, PowerOptions::default()).contains("runs across the rails"));
        // Straps wider than the core has room for
        let wide = PowerOptions {
            width_um: Some(500.0),
            ..Default::default()
        };
        assert!(message(&demo_lef(), wide).contains("too little for a power and a ground strap"));
        let no_pitch = PowerOptions {
            pitch_um: Some(0.0),
            ..Default::default()
        };
        assert!(message(&demo_lef(), no_pitch).contains("not a positive length"));
    }

    #[test]
    fn straps_follow_the_pitch_and_width_asked_for() {
        let lef = demo_lef();
        let options = FloorplanOptions {
            power: Some(PowerOptions {
                pitch_um: Some(8.0),
                width_um: Some(0.6),
            }),
            ..with_taps()
        };
        let design = floorplan(&mesh(12), &lef, &options).expect("the mesh has a floorplan");
        let grid = design.power.as_ref().unwrap();
        let core = design.core();
        let mut power: Vec<i64> = grid
            .wires
            .iter()
            .filter(|w| !w.rail && w.layer == "met2" && w.net == 0)
            .map(|w| {
                assert_eq!(w.shape.2 - w.shape.0, 600);
                (w.shape.0 + w.shape.2) / 2
            })
            .collect();
        power.sort_unstable();
        assert_eq!(power.len() as i64, (core.2 - core.0 + 7999) / 8000);
        assert!(power.windows(2).all(|pair| pair[1] - pair[0] <= 8000 + 460));
        // Evenly: the core's width over their number apart, to a track
        let stretch = (core.2 - core.0) / power.len() as i64;
        for pair in power.windows(2) {
            assert!((pair[1] - pair[0] - stretch).abs() <= 460, "{power:?}");
        }
    }

    // A via at a strap's end reaches beyond it with its pad, which is
    // narrower than the strap. Where the layer allows no metal that
    // narrow (IHP's TopMetal1 wants 1.64 um, and a TopVia1's pad is 1.26:
    // KLayout's TM1.a at one end of every strap), the strap covers it.
    #[test]
    fn a_strap_covers_a_pad_at_its_end_that_is_too_narrow_to_stand_out() {
        let straps_and_pads = |lef: &Lef| {
            let design = floorplan(&mesh(12), lef, &with_grid()).expect("the mesh has a floorplan");
            let grid = design.power.clone().expect("a grid is laid");
            let straps: Vec<PowerWire> = grid
                .wires
                .iter()
                .filter(|w| !w.rail && w.layer == "met2")
                .cloned()
                .collect();
            let pads: Vec<(usize, Box)> = grid
                .joins
                .iter()
                .flat_map(|join| {
                    grid.vias[join.via]
                        .shapes
                        .iter()
                        .filter(|(layer, _)| layer == "met2")
                        .map(|(_, (a, b, c, d))| {
                            (
                                join.net,
                                (join.at.0 + a, join.at.1 + b, join.at.0 + c, join.at.1 + d),
                            )
                        })
                        .collect::<Vec<_>>()
                })
                .collect();
            (straps, pads)
        };
        let standing_out = |straps: &[PowerWire], pads: &[(usize, Box)]| -> usize {
            pads.iter()
                .filter(|(net, pad)| {
                    !straps
                        .iter()
                        .any(|strap| strap.net == *net && inside(*pad, strap.shape))
                })
                .count()
        };
        // The demo, with metal reaching 0.3 um beyond a cut onto met2:
        // a pad taller than a rail
        let tall = || {
            let mut lef = demo_lef();
            let below = lef
                .layers
                .iter_mut()
                .find(|layer| layer.name == "met1")
                .expect("the demo has met1");
            below.cut_above.as_mut().expect("with cuts over it").above = (0.3, 0.3);
            lef
        };
        // Its met2 may be as narrow as any pad: the pads at the straps'
        // ends stand out, and the straps end with the rails
        let (plain, pads) = straps_and_pads(&tall());
        assert!(standing_out(&plain, &pads) > 0);
        // With a least width no pad has, every pad lies in its strap,
        // and the straps are as many
        let mut wide = tall();
        let met2 = wide
            .layers
            .iter_mut()
            .find(|layer| layer.name == "met2")
            .expect("the demo has met2");
        let widest = pads.iter().map(|(_, pad)| pad.2 - pad.0).max().unwrap();
        met2.width = (widest + 20) as f64 / 1000.0;
        let (covering, pads) = straps_and_pads(&wide);
        assert!(pads.iter().all(|(_, pad)| pad.2 - pad.0 <= widest));
        assert_eq!(standing_out(&covering, &pads), 0);
        assert_eq!(covering.len(), plain.len());
        let longer = covering
            .iter()
            .zip(&plain)
            .filter(|(now, before)| now.shape.3 - now.shape.1 > before.shape.3 - before.shape.1)
            .count();
        assert!(longer > 0);
    }
    /// The demo cells' LEF with the demo pads', and with the two thick
    /// layers above when asked
    fn chip_lef(top: bool) -> Lef {
        let mut lef = Lef::default();
        lef.read_text(
            include_str!("../../../../tests/fixtures/pdk/demo_sc.lef"),
            "demo_sc.lef",
        )
        .expect("the cells read");
        if top {
            lef.read_text(
                include_str!("../../../../tests/fixtures/pdk/demo_top.lef"),
                "demo_top.lef",
            )
            .expect("the top layers read");
        }
        lef.read_text(
            include_str!("../../../../tests/fixtures/pdk/demo_io.lef"),
            "demo_io.lef",
        )
        .expect("the pads read");
        lef.finish().expect("the LEF is complete")
    }

    /// A ring for the mesh of `side`, with a supply pad on every side
    fn ring_of(side: usize, core_supply: bool) -> super::super::pads::PadRingOptions {
        use super::super::pads::{PadRingOptions, PadSpec};
        let pad = |name: String, cell: &str, port: Option<String>| PadSpec {
            name,
            cell: format!("demo_io__{cell}"),
            port,
            pin: None,
        };
        let mut west: Vec<PadSpec> = (0..side)
            .map(|i| pad(format!("u_in_{i}"), "in", Some(format!("in[{i}]"))))
            .collect();
        west.push(pad("u_vdd_w".into(), "vdd", None));
        let mut east: Vec<PadSpec> = (0..side)
            .map(|i| pad(format!("u_out_{i}"), "out", Some(format!("out[{i}]"))))
            .collect();
        east.push(pad("u_vss_e".into(), "vss", None));
        PadRingOptions {
            site: "demo_io".into(),
            corner_site: "demo_io_corner".into(),
            corner: "demo_io__corner".into(),
            fillers: vec![
                "demo_io__fill_20".into(),
                "demo_io__fill_5".into(),
                "demo_io__fill_1".into(),
            ],
            edge_spacing_um: 140.0,
            core_power_pin: core_supply.then(|| "vdd".into()),
            core_ground_pin: core_supply.then(|| "vss".into()),
            bond_pad: None,
            south: vec![pad("u_vdd".into(), "vdd", None)],
            north: vec![pad("u_vss".into(), "vss", None)],
            west,
            east,
        }
    }

    /// The pins and blocked sheets of the ring's cells as they lie:
    /// layer, box, the cell, and the pin's name (none for a sheet)
    fn ring_shapes<'d>(
        design: &'d Design,
        lef: &'d Lef,
    ) -> Vec<(&'d str, Box, usize, Option<&'d str>)> {
        let ring = design.ring.as_ref().expect("a ring");
        let mut shapes = Vec::new();
        for (index, c) in ring.cells.iter().enumerate() {
            let cell = &lef.macros[&c.cell];
            let lies = |r: &super::super::lef::Rect| {
                c.placed((
                    design.to_dbu(r.x0),
                    design.to_dbu(r.y0),
                    design.to_dbu(r.x1),
                    design.to_dbu(r.y1),
                ))
            };
            for pin in cell.pins.values() {
                for (layer, rect) in &pin.shapes {
                    shapes.push((layer.as_str(), lies(rect), index, Some(pin.name.as_str())));
                }
            }
            for (layer, rect) in &cell.obstructions {
                shapes.push((layer.as_str(), lies(rect), index, None));
            }
        }
        shapes
    }

    #[test]
    fn in_a_pad_ring_the_grid_takes_its_supply_from_the_pads_rails() {
        let lef = chip_lef(true);
        let options = FloorplanOptions {
            pads: Some(ring_of(12, true)),
            ..with_grid()
        };
        let design = floorplan(&mesh(12), &lef, &options).expect("the chip has a floorplan");
        let grid = design.power.as_ref().expect("a grid is laid");
        let ring = design.ring.as_ref().expect("a ring");
        let shapes = ring_shapes(&design, &lef);
        // Straps up the core on met4 and along it on met5, the top
        // layer; from it the wires to the pads
        let out: Vec<&PowerWire> = grid.wires.iter().filter(|w| w.drawn == "IOWIRE").collect();
        assert!(out.iter().all(|w| w.layer == "met5" && !w.rail));
        let (x0, y0, x1, y1) = design.core();
        for net in 0..2 {
            // To every side of the ring
            let sides = [
                out.iter()
                    .filter(|w| w.net == net && w.shape.0 < x0)
                    .count(),
                out.iter()
                    .filter(|w| w.net == net && w.shape.2 > x1)
                    .count(),
                out.iter()
                    .filter(|w| w.net == net && w.shape.1 < y0)
                    .count(),
                out.iter()
                    .filter(|w| w.net == net && w.shape.3 > y1)
                    .count(),
            ];
            assert!(sides.iter().all(|&count| count > 0), "{sides:?}");
        }
        // Each as wide as leaves met5 half free to the next strap's
        // line, where that is more than the strap's own 2 um: thick
        // metal for the way to the pads, and more cuts at its ends
        let across = |s: Box| (s.2 - s.0).min(s.3 - s.1);
        let line = |s: Box| {
            if s.2 - s.0 > s.3 - s.1 {
                (s.1 + s.3) / 2
            } else {
                (s.0 + s.2) / 2
            }
        };
        let level = |s: Box| s.2 - s.0 > s.3 - s.1;
        for wire in &out {
            let next = out
                .iter()
                .filter(|other| level(other.shape) == level(wire.shape))
                .map(|other| (line(other.shape) - line(wire.shape)).abs())
                .filter(|distance| *distance > 0)
                .min()
                .expect("a wire of the other net beside it");
            let width = across(wire.shape);
            assert!(width > 2000 || next / 2 <= 2000, "{:?}", wire.shape);
            assert!(
                2 * width <= next,
                "{:?} with the next {next} away",
                wire.shape
            );
            // Wires of the two nets keep met5's spacing: 2 um, and 5 um
            // where one is 5 um wide and they run 50 um side by side
            for other in out.iter().filter(|other| other.net != wire.net) {
                let (a, b) = (wire.shape, other.shape);
                let gap = (a.0.max(b.0) - a.2.min(b.2)).max(a.1.max(b.1) - a.3.min(b.3));
                let beside = (a.2.min(b.2) - a.0.max(b.0)).max(a.3.min(b.3) - a.1.max(b.1));
                let wide = width.max(across(b)) >= 5000 && beside >= 50_000;
                assert!(
                    gap >= if wide { 5000 } else { 2000 },
                    "{a:?} and {b:?} are {gap} apart"
                );
            }
        }
        // What is joined to what, by this test's own arithmetic: metal
        // of one layer that overlaps or meets along an edge, the shapes
        // of one via, the shapes of one pin of one cell
        for (net, pin) in [(0usize, "vdd"), (1, "vss")] {
            let mut metal: Vec<(&str, Box)> = Vec::new();
            let mut group: Vec<usize> = Vec::new();
            let mut groups = 0;
            for wire in grid.wires.iter().filter(|w| w.net == net) {
                metal.push((wire.layer.as_str(), wire.shape));
                group.push(groups);
                groups += 1;
            }
            let wires = metal.len();
            for join in grid.joins.iter().filter(|j| j.net == net) {
                for (layer, (a, b, c, d)) in &grid.vias[join.via].shapes {
                    let lies = (join.at.0 + a, join.at.1 + b, join.at.0 + c, join.at.1 + d);
                    metal.push((layer.as_str(), lies));
                    group.push(groups);
                }
                groups += 1;
            }
            let mut cells: Vec<usize> = Vec::new();
            for &(layer, shape, cell, name) in &shapes {
                if name == Some(pin) {
                    metal.push((layer, shape));
                    group.push(groups + cell);
                    cells.push(metal.len() - 1);
                }
            }
            let meet = |a: Box, b: Box| {
                let (w, h) = (a.2.min(b.2) - a.0.max(b.0), a.3.min(b.3) - a.1.max(b.1));
                (w > 0 && h >= 0) || (w >= 0 && h > 0)
            };
            let mut changed = true;
            while changed {
                changed = false;
                for i in 0..metal.len() {
                    for j in 0..i {
                        if group[i] != group[j]
                            && metal[i].0 == metal[j].0
                            && meet(metal[i].1, metal[j].1)
                        {
                            let (from, to) = (group[i], group[j]);
                            for g in group.iter_mut().filter(|g| **g == from) {
                                *g = to;
                            }
                            changed = true;
                        }
                    }
                }
            }
            // Every rail and strap of the net with every `pin` of the
            // ring's cells
            let first = group[0];
            assert!(
                group[..wires].iter().all(|g| *g == first),
                "{pin}: the grid is in pieces"
            );
            assert!(
                cells.iter().all(|&i| group[i] == first),
                "{pin}: {} of {} pins of the ring are not joined to the grid",
                cells.iter().filter(|&&i| group[i] != first).count(),
                cells.len()
            );
            // Outside the core the net's metal keeps the layer's
            // spacing from every pin that is not its own, lies under no
            // blocked sheet but beside its own pins, and its cuts are
            // on its own pins
            let gap =
                |a: Box, b: Box| (a.0.max(b.0) - a.2.min(b.2)).max(a.1.max(b.1) - a.3.min(b.3));
            let own: Vec<(&str, Box)> = shapes
                .iter()
                .filter(|s| s.3 == Some(pin))
                .map(|s| (s.0, s.1))
                .collect();
            for &(layer, shape) in &metal[..cells[0]] {
                if inside(shape, ring.inside) {
                    continue;
                }
                let Some(rule) = lef.layers.iter().find(|l| l.name == layer) else {
                    continue;
                };
                let least = (rule.spacing.least() * design.dbu as f64).round() as i64;
                for &(other, there, _, name) in &shapes {
                    if other != layer || name == Some(pin) {
                        continue;
                    }
                    let on_its_own = own.iter().any(|(l, o)| *l == layer && overlap(*o, shape));
                    match name {
                        Some(name) => assert!(
                            gap(shape, there) >= least,
                            "{pin} on {layer} at {shape:?} is {} from `{name}` at {there:?}",
                            gap(shape, there)
                        ),
                        None => assert!(
                            gap(shape, there) >= least || on_its_own,
                            "{pin} on {layer} at {shape:?} under blocked metal at {there:?}"
                        ),
                    }
                }
            }
        }
        // The ring's supplies are on the grid's nets
        assert!(grid.nets[0].pins.iter().any(|p| p == "vdd"));
        assert!(grid.nets[1].pins.iter().any(|p| p == "vss"));
        // And the grid in a DEF says so
        let def = write_def(&design);
        assert!(def.contains("+ SHAPE IOWIRE"));
    }

    #[test]
    fn a_ring_whose_rails_the_grid_cannot_reach_is_said() {
        // Without the thick layers met3 is the top: the pads' supply
        // rail lies on it nearest the core, and the ground's behind it
        let lef = chip_lef(false);
        let options = FloorplanOptions {
            pads: Some(ring_of(6, true)),
            ..with_grid()
        };
        let message = floorplan(&mesh(6), &lef, &options)
            .expect_err("the ground's rails are out of reach")
            .to_string();
        assert!(
            message.contains("no strap of `VGND` reaches the pad ring's `vss` rails"),
            "{message}"
        );
        // A ring whose file names no supply for the core is left alone
        let options = FloorplanOptions {
            pads: Some(ring_of(6, false)),
            ..with_grid()
        };
        let design = floorplan(&mesh(6), &lef, &options).expect("a floorplan");
        let grid = design.power.as_ref().expect("a grid is laid");
        assert!(grid.wires.iter().all(|w| w.drawn != "IOWIRE"));
    }
}
