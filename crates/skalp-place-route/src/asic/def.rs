//! Reading and writing DEF, the format the PDK's own tools exchange
//! floorplans and placements in
//!
//! [`write_def`] writes a [`Design`]: die, rows, tracks, components, pins
//! and nets, and its power grid where it has one (the grid's vias, a pin
//! for each of its nets, and the nets as special nets). [`read_def`]
//! reads the same back, and reads what other tools write (a floorplan to
//! place into, a placement to check or to compare), skipping the
//! sections placement has no use for: signal routing, blockages.

use super::design::{Component, Design, Net, NetPin, Orient, Pin, Row, Status, Tracks};
use super::lef::{tokenize, Lef, PinUse};
use super::power::{Join, PowerGrid, PowerNet, PowerWire, Via};
use super::wiring::Wired;
use super::{AsicError, Result};
use crate::collections::{HashMap, HashMapExt};
use std::fmt::Write as _;

/// A power pin as read: its net's name, its layer and its shape on the
/// chip
type PowerPin = (String, String, (i64, i64, i64, i64));

/// The design as DEF text
pub fn write_def(design: &Design) -> String {
    write(design, None)
}

/// The design with its nets' wires as detailed routing drew them
/// (`+ ROUTED` in `NETS`)
pub fn write_routed_def(design: &Design, wired: &Wired) -> String {
    write(design, Some(wired))
}

fn write(design: &Design, wired: Option<&Wired>) -> String {
    let mut out = String::new();
    let _ = writeln!(out, "VERSION 5.8 ;");
    let _ = writeln!(out, "DIVIDERCHAR \"/\" ;");
    let _ = writeln!(out, "BUSBITCHARS \"[]\" ;");
    let _ = writeln!(out, "DESIGN {} ;", design.name);
    let _ = writeln!(out, "UNITS DISTANCE MICRONS {} ;", design.dbu);
    let (x0, y0, x1, y1) = design.die;
    let _ = writeln!(out, "DIEAREA ( {x0} {y0} ) ( {x1} {y1} ) ;");
    for row in &design.rows {
        let _ = writeln!(
            out,
            "ROW {} {} {} {} {} DO {} BY 1 STEP {} 0 ;",
            row.name,
            row.site,
            row.x,
            row.y,
            row.orient.name(),
            row.sites,
            row.step
        );
    }
    for tracks in &design.tracks {
        let _ = writeln!(
            out,
            "TRACKS {} {} DO {} STEP {} LAYER {} ;",
            if tracks.at_x { "X" } else { "Y" },
            tracks.start,
            tracks.count,
            tracks.step,
            tracks.layer
        );
    }

    if let Some(grid) = design.power.as_ref().filter(|grid| !grid.vias.is_empty()) {
        let _ = writeln!(out, "VIAS {} ;", grid.vias.len());
        for via in &grid.vias {
            let _ = write!(out, "    - {}", via.name);
            for (layer, (a, b, c, d)) in &via.shapes {
                let _ = write!(out, "\n      + RECT {layer} ( {a} {b} ) ( {c} {d} )");
            }
            let _ = writeln!(out, " ;");
        }
        let _ = writeln!(out, "END VIAS");
    }

    let ring = design.ring.as_ref();
    let seat_of = |port: usize| {
        ring.and_then(|ring| ring.ports.iter().find(|seat| seat.port == port))
            .map(|seat| (seat, &ring.expect("a seat has its ring").cells[seat.cell]))
    };
    let _ = writeln!(
        out,
        "COMPONENTS {} ;",
        design.components.len() + ring.map_or(0, |ring| ring.cells.len())
    );
    // The pad ring first: its pads are cells of the chip, its corners
    // and fillers are put in
    if let Some(ring) = ring {
        for (index, c) in ring.cells.iter().enumerate() {
            let source = if ring.pads.iter().flatten().any(|pad| *pad == index) {
                ""
            } else {
                " + SOURCE DIST"
            };
            let _ = writeln!(
                out,
                "    - {} {}{source} + FIXED ( {} {} ) {} ;",
                c.name,
                c.cell,
                c.x,
                c.y,
                c.orient.name()
            );
        }
    }
    for c in &design.components {
        let source = if c.physical_only {
            " + SOURCE DIST"
        } else {
            ""
        };
        let place = match c.status {
            Status::Unplaced => " + UNPLACED".to_string(),
            Status::Placed => format!(" + PLACED ( {} {} ) {}", c.x, c.y, c.orient.name()),
            Status::Fixed => format!(" + FIXED ( {} {} ) {}", c.x, c.y, c.orient.name()),
        };
        let _ = writeln!(out, "    - {} {}{source}{place} ;", c.name, c.cell);
    }
    let _ = writeln!(out, "END COMPONENTS");

    let power_pins = design.power.as_ref().map_or(0, |grid| grid.pins.len());
    let _ = writeln!(out, "PINS {} ;", design.pins.len() + power_pins);
    if let Some(grid) = &design.power {
        for (net, layer, (a, b, c, d)) in &grid.pins {
            let net = &grid.nets[*net];
            let (x, y) = ((a + c) / 2, (b + d) / 2);
            let _ = writeln!(
                out,
                "    - {name} + NET {name} + SPECIAL + DIRECTION INOUT + USE {}\n      + PORT\n        \
                 + LAYER {layer} ( {} {} ) ( {} {} )\n        + FIXED ( {x} {y} ) N ;",
                if net.ground { "GROUND" } else { "POWER" },
                a - x,
                b - y,
                c - x,
                d - y,
                name = net.name
            );
        }
    }
    for (index, pin) in design.pins.iter().enumerate() {
        // A port on a pad leaves the chip on the pad's bond pin, under
        // its name outside: the pin's highest metal
        if let Some((seat, _)) = seat_of(index) {
            let name = super::pads::bond_name(&pin.name);
            let _ = write!(
                out,
                "    - {name} + NET {name} + DIRECTION {} + USE SIGNAL",
                if pin.is_input { "INPUT" } else { "OUTPUT" }
            );
            if let Some((layer, lies)) = &seat.bond {
                let (x, y) = ((lies.0 + lies.2) / 2, (lies.1 + lies.3) / 2);
                let _ = write!(
                    out,
                    "\n      + PORT\n        + LAYER {layer} ( {} {} ) ( {} {} )\n        + FIXED ( {x} {y} ) N",
                    lies.0 - x,
                    lies.1 - y,
                    lies.2 - x,
                    lies.3 - y
                );
            }
            let _ = writeln!(out, " ;");
            continue;
        }
        let _ = write!(
            out,
            "    - {} + NET {} + DIRECTION {} + USE SIGNAL",
            pin.name,
            design.nets[pin.net].name,
            if pin.is_input { "INPUT" } else { "OUTPUT" }
        );
        if pin.placed {
            let (a, b, c, d) = pin.shape;
            let _ = write!(
                out,
                "\n      + PORT\n        + LAYER {} ( {a} {b} ) ( {c} {d} )\n        + PLACED ( {} {} ) N",
                pin.layer, pin.x, pin.y
            );
        }
        let _ = writeln!(out, " ;");
    }
    let _ = writeln!(out, "END PINS");

    // The pads' own supplies, carried round the ring from cell to cell
    let own: Vec<&super::pads::RingSupply> = ring
        .iter()
        .flat_map(|ring| &ring.supplies)
        .filter(|supply| !supply.core || design.power.is_none())
        .collect();
    let bonds: Vec<SupplyBond> = ring
        .iter()
        .flat_map(|ring| {
            ring.bonds.iter().map(|bond| {
                (
                    bond.on.as_str(),
                    ring.cells[bond.cell].name.as_str(),
                    bond.pin.as_str(),
                )
            })
        })
        .collect();
    match &design.power {
        Some(grid) => write_power(&mut out, grid, &own, &bonds),
        None if !own.is_empty() => {
            let _ = writeln!(out, "SPECIALNETS {} ;", own.len());
            write_ring_supplies(&mut out, &own, &bonds);
            let _ = writeln!(out, "END SPECIALNETS");
        }
        None => {}
    }

    let _ = writeln!(
        out,
        "NETS {} ;",
        design.nets.len() + ring.map_or(0, |ring| ring.ports.len())
    );
    // The nets between the pads and the bond side: each a pad's pin and
    // the chip's pin on it, with no wire
    for seat in ring.iter().flat_map(|ring| &ring.ports) {
        let name = super::pads::bond_name(&design.pins[seat.port].name);
        let pad = &ring.expect("a seat has its ring").cells[seat.cell];
        let ring = ring.expect("a seat has its ring");
        let bond = ring
            .bonds
            .iter()
            .find(|bond| bond.pad == seat.cell)
            .map(|bond| format!(" ( {} {} )", ring.cells[bond.cell].name, bond.pin))
            .unwrap_or_default();
        let _ = writeln!(
            out,
            "    - {name} ( PIN {name} ) ( {} {} ){bond} + USE SIGNAL ;",
            pad.name, seat.bond_pin
        );
    }
    for (index, net) in design.nets.iter().enumerate() {
        let _ = write!(out, "    - {}", net.name);
        for pin in &net.pins {
            match pin {
                // A port on a pad: the net is on the pad's pin
                NetPin::Port(index) if seat_of(*index).is_some() => {
                    let (seat, pad) = seat_of(*index).expect("the port has a seat");
                    let _ = write!(out, " ( {} {} )", pad.name, seat.core_pin);
                }
                NetPin::Port(index) => {
                    let _ = write!(out, " ( PIN {} )", design.pins[*index].name);
                }
                NetPin::Cell { component, pin } => {
                    let _ = write!(out, " ( {} {pin} )", design.components[*component].name);
                }
            }
        }
        let _ = write!(
            out,
            " + USE {}",
            if net.is_clock { "CLOCK" } else { "SIGNAL" }
        );
        let wiring = wired.and_then(|wired| Some((wired, wired.nets.get(index)?.as_ref()?)));
        if let Some((wired, wiring)) = wiring {
            let mut first = true;
            let mut start = |out: &mut String, layer: &str| {
                let word = if std::mem::take(&mut first) {
                    "+ ROUTED"
                } else {
                    "  NEW"
                };
                let _ = write!(out, "\n      {word} {layer}");
            };
            for s in &wiring.segments {
                start(&mut out, wired.layer_name(s.layer));
                let _ = write!(
                    out,
                    " ( {} {} ) ( {} {} )",
                    s.from.0, s.from.1, s.to.0, s.to.1
                );
            }
            for (via, layer) in wiring
                .vias
                .iter()
                .map(|via| (via, wired.via_layer(via.via)))
            {
                start(&mut out, layer);
                let _ = write!(
                    out,
                    " ( {} {} ) {}",
                    via.at.0, via.at.1, wired.vias[via.via]
                );
            }
            for (layer, (x0, y0, x1, y1)) in &wiring.patches {
                start(&mut out, wired.layer_name(*layer));
                let _ = write!(out, " ( {x0} {y0} ) RECT ( 0 0 {} {} )", x1 - x0, y1 - y0);
            }
        }
        let _ = writeln!(out, " ;");
    }
    let _ = writeln!(out, "END NETS");
    let _ = writeln!(out, "END DESIGN");
    out
}

/// The power grid's nets as special nets: the cells' pins on each, its
/// rails and straps as paths along their middle, and its vias
fn write_ring_supplies(
    out: &mut String,
    supplies: &[&super::pads::RingSupply],
    bonds: &[SupplyBond],
) {
    for supply in supplies {
        let _ = write!(out, "    - {} ( * {} )", supply.net, supply.pin);
        for (_, bond, pin) in bonds.iter().filter(|(on, _, _)| *on == supply.pin) {
            let _ = write!(out, " ( {bond} {pin} )");
        }
        let _ = writeln!(
            out,
            " + USE {} ;",
            if supply.ground { "GROUND" } else { "POWER" }
        );
    }
}

/// A bond pad on a supply pad: the pad's supply pin it lies on, the
/// bond pad's name and its pin
type SupplyBond<'d> = (&'d str, &'d str, &'d str);

fn write_power(
    out: &mut String,
    grid: &PowerGrid,
    ring: &[&super::pads::RingSupply],
    bonds: &[SupplyBond],
) {
    let _ = writeln!(out, "SPECIALNETS {} ;", grid.nets.len() + ring.len());
    write_ring_supplies(out, ring, bonds);
    for (index, net) in grid.nets.iter().enumerate() {
        let _ = write!(out, "    - {}", net.name);
        for pin in &net.pins {
            let _ = write!(out, " ( * {pin} )");
        }
        // Bond pads on the pads of this supply (a supply of the ring's
        // own is written above)
        for (_, bond, pin) in bonds.iter().filter(|(on, _, _)| {
            net.pins.iter().any(|pin| pin == on) && !ring.iter().any(|own| own.pin == *on)
        }) {
            let _ = write!(out, " ( {bond} {pin} )");
        }
        let _ = write!(
            out,
            " + USE {}",
            if net.ground { "GROUND" } else { "POWER" }
        );
        // Wires a path can say (a middle line on whole units), then the
        // vias, then the rest as rectangles
        let mut first = true;
        let mut start = |out: &mut String| {
            let _ = write!(out, "\n      {} ", if first { "+ ROUTED" } else { "NEW" });
            first = false;
        };
        let mut rectangles: Vec<&PowerWire> = Vec::new();
        for wire in grid.wires.iter().filter(|wire| wire.net == index) {
            let (x0, y0, x1, y1) = wire.shape;
            let shape = if wire.drawn.is_empty() {
                String::new()
            } else {
                format!(" + SHAPE {}", wire.drawn)
            };
            let (width, from, to) = if x1 - x0 >= y1 - y0 {
                (y1 - y0, (x0, (y0 + y1) / 2), (x1, (y0 + y1) / 2))
            } else {
                (x1 - x0, ((x0 + x1) / 2, y0), ((x0 + x1) / 2, y1))
            };
            if width % 2 != 0 {
                rectangles.push(wire);
                continue;
            }
            start(out);
            let _ = write!(
                out,
                "{} {width}{shape} ( {} {} ) ( {} {} )",
                wire.layer, from.0, from.1, to.0, to.1
            );
        }
        for join in grid.joins.iter().filter(|join| join.net == index) {
            let via = &grid.vias[join.via];
            let Some((bottom, _)) = via.shapes.first() else {
                continue;
            };
            start(out);
            let _ = write!(
                out,
                "{bottom} 0 + SHAPE STRIPE ( {} {} ) {}",
                join.at.0, join.at.1, via.name
            );
        }
        for wire in rectangles {
            let (x0, y0, x1, y1) = wire.shape;
            let _ = write!(
                out,
                "\n      + RECT {} ( {x0} {y0} ) ( {x1} {y1} )",
                wire.layer
            );
        }
        let _ = writeln!(out, " ;");
    }
    let _ = writeln!(out, "END SPECIALNETS");
}

struct Reader<'a> {
    tokens: Vec<(&'a str, usize)>,
    at: usize,
    file: &'a str,
}

impl<'a> Reader<'a> {
    fn error<T>(&self, message: impl Into<String>) -> Result<T> {
        let line = self
            .tokens
            .get(self.at.min(self.tokens.len().saturating_sub(1)))
            .map_or(0, |t| t.1);
        Err(AsicError::Parse {
            file: self.file.to_string(),
            line,
            message: message.into(),
        })
    }

    fn peek(&self) -> Option<&'a str> {
        self.tokens.get(self.at).map(|t| t.0)
    }

    fn next(&mut self) -> Result<&'a str> {
        match self.tokens.get(self.at) {
            Some(token) => {
                self.at += 1;
                Ok(token.0)
            }
            None => self.error("the file ends in the middle of a statement"),
        }
    }

    fn expect(&mut self, word: &str) -> Result<()> {
        let found = self.next()?;
        if found == word {
            Ok(())
        } else {
            self.at -= 1;
            self.error(format!("expected `{word}`, found `{found}`"))
        }
    }

    fn integer(&mut self) -> Result<i64> {
        let text = self.next()?;
        match text.parse::<i64>() {
            Ok(value) => Ok(value),
            // Some writers give whole numbers as `12.0`
            Err(_) => match text.parse::<f64>() {
                Ok(value) if value.fract() == 0.0 => Ok(value as i64),
                _ => {
                    self.at -= 1;
                    self.error(format!("expected a whole number, found `{text}`"))
                }
            },
        }
    }

    /// `( x y )`
    fn point(&mut self) -> Result<(i64, i64)> {
        self.expect("(")?;
        let x = self.integer()?;
        let y = self.integer()?;
        self.expect(")")?;
        Ok((x, y))
    }

    fn skip_statement(&mut self) -> Result<()> {
        while self.next()? != ";" {}
        Ok(())
    }

    /// Skip a section that ends with `END <keyword>`
    fn skip_section(&mut self, keyword: &str) -> Result<()> {
        loop {
            if self.next()? == "END" && self.peek() == Some(keyword) {
                self.at += 1;
                return Ok(());
            }
        }
    }

    fn orient(&mut self) -> Result<Orient> {
        let name = self.next()?;
        match Orient::from_name(name) {
            Some(orient) => Ok(orient),
            None => {
                self.at -= 1;
                self.error(format!("`{name}` is not an orientation"))
            }
        }
    }
}

/// A point of a pin's shape as placed in orientation `orient`
fn turn(orient: Orient, (x, y): (i64, i64)) -> (i64, i64) {
    match orient {
        Orient::N => (x, y),
        Orient::S => (-x, -y),
        Orient::W => (-y, x),
        Orient::E => (y, -x),
        Orient::FN => (-x, y),
        Orient::FS => (x, -y),
        // Mirrored top to bottom, then turned as W and E are (what
        // KLayout and OpenROAD read the two as)
        Orient::FW => (y, x),
        Orient::FE => (-y, -x),
    }
}

/// Read a design from DEF text. `lef` gives the size of its cells; `file`
/// names the text in errors.
pub fn read_def(text: &str, file: &str, lef: &Lef) -> Result<Design> {
    let mut r = Reader {
        tokens: tokenize(text),
        at: 0,
        file,
    };
    let mut design = Design {
        name: String::new(),
        dbu: 0,
        die: (0, 0, 0, 0),
        rows: Vec::new(),
        tracks: Vec::new(),
        components: Vec::new(),
        pins: Vec::new(),
        nets: Vec::new(),
        power: None,
        ring: None,
    };
    // Pins name their nets before the nets are read
    let mut pin_nets: Vec<String> = Vec::new();
    // The power grid, as far as the file has one
    let mut grid = PowerGrid::default();
    let mut power_pins: Vec<PowerPin> = Vec::new();

    while let Some(keyword) = r.peek() {
        r.at += 1;
        match keyword {
            "DESIGN" => {
                design.name = r.next()?.to_string();
                r.skip_statement()?;
            }
            "UNITS" => {
                r.expect("DISTANCE")?;
                r.expect("MICRONS")?;
                design.dbu = r.integer()?;
                r.skip_statement()?;
            }
            "DIEAREA" => {
                let mut points = Vec::new();
                while r.peek() == Some("(") {
                    points.push(r.point()?);
                }
                r.expect(";")?;
                if points.len() < 2 {
                    return r.error("DIEAREA needs at least two points");
                }
                design.die = (
                    points.iter().map(|p| p.0).min().unwrap_or(0),
                    points.iter().map(|p| p.1).min().unwrap_or(0),
                    points.iter().map(|p| p.0).max().unwrap_or(0),
                    points.iter().map(|p| p.1).max().unwrap_or(0),
                );
            }
            "ROW" => {
                let name = r.next()?.to_string();
                let site = r.next()?.to_string();
                let x = r.integer()?;
                let y = r.integer()?;
                let orient = r.orient()?;
                let (mut count_x, mut count_y, mut step) = (1, 1, 0);
                if r.peek() == Some("DO") {
                    r.at += 1;
                    count_x = r.integer()?;
                    r.expect("BY")?;
                    count_y = r.integer()?;
                    if r.peek() == Some("STEP") {
                        r.at += 1;
                        step = r.integer()?;
                        r.integer()?;
                    }
                }
                r.skip_statement()?;
                if count_y != 1 {
                    return r.error(format!("row `{name}` is vertical, which is not supported"));
                }
                let Some(lef_site) = lef.sites.get(&site) else {
                    return r.error(format!("row `{name}` is of site `{site}`, not in the LEF"));
                };
                let scale = |microns: f64| (microns * design.dbu as f64).round() as i64;
                if step == 0 {
                    step = scale(lef_site.width);
                }
                design.rows.push(Row {
                    name,
                    site,
                    x,
                    y,
                    orient,
                    sites: count_x,
                    step,
                    height: scale(lef_site.height),
                });
            }
            "TRACKS" => {
                let at_x = match r.next()? {
                    "X" => true,
                    "Y" => false,
                    other => return r.error(format!("expected X or Y, found `{other}`")),
                };
                let start = r.integer()?;
                r.expect("DO")?;
                let count = r.integer()?;
                r.expect("STEP")?;
                let step = r.integer()?;
                let mut layers = Vec::new();
                loop {
                    match r.next()? {
                        ";" => break,
                        "LAYER" => {}
                        "MASK" => {
                            r.next()?;
                        }
                        layer => layers.push(layer),
                    }
                }
                for layer in layers {
                    design.tracks.push(Tracks {
                        layer: layer.to_string(),
                        at_x,
                        start,
                        count,
                        step,
                    });
                }
            }
            "COMPONENTS" => {
                r.skip_statement()?;
                components(&mut r, &mut design, lef)?;
            }
            "PINS" => {
                r.skip_statement()?;
                pins(&mut r, &mut design, &mut pin_nets, &mut power_pins)?;
            }
            "NETS" => {
                r.skip_statement()?;
                nets(&mut r, &mut design, lef)?;
            }
            "END" => {
                // END DESIGN
                r.next()?;
            }
            "VIAS" => {
                r.skip_statement()?;
                vias(&mut r, &mut grid)?;
            }
            "SPECIALNETS" => {
                r.skip_statement()?;
                special_nets(&mut r, &mut grid)?;
            }
            // Sections placement does not use
            "NONDEFAULTRULES"
            | "REGIONS"
            | "BLOCKAGES"
            | "GROUPS"
            | "FILLS"
            | "SLOTS"
            | "STYLES"
            | "SCANCHAINS"
            | "PINPROPERTIES"
            | "PROPERTYDEFINITIONS"
            | "BEGINEXT" => r.skip_section(keyword)?,
            _ => r.skip_statement()?,
        }
    }

    if design.dbu == 0 {
        return r.error("the file gives no units (`UNITS DISTANCE MICRONS`)");
    }
    // A pin's net, by name; a pin on a net the NETS section lacks gets one
    let mut net_index: HashMap<String, usize> = HashMap::with_capacity(design.nets.len());
    for (i, net) in design.nets.iter().enumerate() {
        net_index.insert(net.name.clone(), i);
    }
    for (i, name) in pin_nets.into_iter().enumerate() {
        let net = *net_index.entry(name.clone()).or_insert_with(|| {
            design.nets.push(Net {
                name,
                pins: Vec::new(),
                is_clock: false,
                weight: 1.0,
            });
            design.nets.len() - 1
        });
        design.pins[i].net = net;
        if !design.nets[net].pins.contains(&NetPin::Port(i)) {
            design.nets[net].pins.push(NetPin::Port(i));
        }
    }
    if !grid.nets.is_empty() {
        for (name, layer, shape) in power_pins {
            if let Some(net) = grid.nets.iter().position(|net| net.name == name) {
                grid.pins.push((net, layer, shape));
            }
        }
        grid.pins.sort_by_key(|(net, ..)| *net);
        design.power = Some(grid);
    }
    Ok(design)
}

fn components(r: &mut Reader, design: &mut Design, lef: &Lef) -> Result<()> {
    loop {
        match r.next()? {
            "END" => {
                r.expect("COMPONENTS")?;
                return Ok(());
            }
            "-" => {}
            other => {
                r.at -= 1;
                return r.error(format!("expected a component, found `{other}`"));
            }
        }
        let name = r.next()?.to_string();
        let cell = r.next()?.to_string();
        let Some(lef_cell) = lef.macros.get(&cell) else {
            r.at -= 1;
            return r.error(format!(
                "component `{name}` is a `{cell}`, which the LEF files do not describe"
            ));
        };
        let mut component = Component {
            name,
            cell,
            x: 0,
            y: 0,
            orient: Orient::N,
            status: Status::Unplaced,
            width: design.to_dbu(lef_cell.width),
            height: design.to_dbu(lef_cell.height),
            physical_only: false,
        };
        loop {
            match r.next()? {
                ";" => break,
                "+" => match r.next()? {
                    status @ ("PLACED" | "FIXED" | "COVER") => {
                        (component.x, component.y) = r.point()?;
                        component.orient = r.orient()?;
                        component.status = if status == "PLACED" {
                            Status::Placed
                        } else {
                            Status::Fixed
                        };
                    }
                    "UNPLACED" => component.status = Status::Unplaced,
                    "SOURCE" => component.physical_only = r.next()? == "DIST",
                    _ => {}
                },
                _ => {}
            }
        }
        design.components.push(component);
    }
}

/// The `VIAS` section: each via's shapes around its point, as drawn
/// (`+ RECT`) or as made from a rule (`+ VIARULE` with the cuts' size,
/// spacing, rows and columns and the metal's reach beyond them)
fn vias(r: &mut Reader, grid: &mut PowerGrid) -> Result<()> {
    loop {
        match r.next()? {
            "END" => {
                r.expect("VIAS")?;
                return Ok(());
            }
            "-" => {}
            other => {
                r.at -= 1;
                return r.error(format!("expected a via, found `{other}`"));
            }
        }
        let name = r.next()?.to_string();
        let mut shapes: Vec<(String, (i64, i64, i64, i64))> = Vec::new();
        let mut made = false;
        let (mut cut, mut spacing) = ((0, 0), (0, 0));
        let mut layers: Option<[String; 3]> = None;
        let mut reach = [0i64; 4];
        let mut offset = [0i64; 4];
        let (mut rows, mut columns) = (1, 1);
        let mut origin = (0, 0);
        loop {
            match r.next()? {
                ";" => break,
                "+" => match r.next()? {
                    "RECT" => {
                        let layer = r.next()?.to_string();
                        while r.peek() != Some("(") {
                            // `+ MASK n`
                            r.next()?;
                        }
                        let (a, b) = (r.point()?, r.point()?);
                        shapes.push((
                            layer,
                            (a.0.min(b.0), a.1.min(b.1), a.0.max(b.0), a.1.max(b.1)),
                        ));
                    }
                    "VIARULE" => {
                        r.next()?;
                        made = true;
                    }
                    "CUTSIZE" => cut = (r.integer()?, r.integer()?),
                    "CUTSPACING" => spacing = (r.integer()?, r.integer()?),
                    "LAYERS" => {
                        layers = Some([
                            r.next()?.to_string(),
                            r.next()?.to_string(),
                            r.next()?.to_string(),
                        ]);
                    }
                    "ENCLOSURE" => {
                        for value in &mut reach {
                            *value = r.integer()?;
                        }
                    }
                    "OFFSET" => {
                        for value in &mut offset {
                            *value = r.integer()?;
                        }
                    }
                    "ROWCOL" => (rows, columns) = (r.integer()?, r.integer()?),
                    "ORIGIN" => origin = (r.integer()?, r.integer()?),
                    _ => {}
                },
                _ => {}
            }
        }
        if made {
            let Some([bottom, cut_layer, top]) = layers else {
                return r.error(format!(
                    "via `{name}` is made from a rule but names no LAYERS"
                ));
            };
            let width = columns * cut.0 + (columns - 1) * spacing.0;
            let height = rows * cut.1 + (rows - 1) * spacing.1;
            let (x0, y0) = (origin.0 - width / 2, origin.1 - height / 2);
            shapes.push((
                bottom,
                (
                    x0 - reach[0] + offset[0],
                    y0 - reach[1] + offset[1],
                    x0 + width + reach[0] + offset[0],
                    y0 + height + reach[1] + offset[1],
                ),
            ));
            for row in 0..rows {
                for column in 0..columns {
                    let x = x0 + column * (cut.0 + spacing.0);
                    let y = y0 + row * (cut.1 + spacing.1);
                    shapes.push((cut_layer.clone(), (x, y, x + cut.0, y + cut.1)));
                }
            }
            shapes.push((
                top,
                (
                    x0 - reach[2] + offset[2],
                    y0 - reach[3] + offset[3],
                    x0 + width + reach[2] + offset[2],
                    y0 + height + reach[3] + offset[3],
                ),
            ));
        }
        grid.vias.push(Via { name, shapes });
    }
}

/// The `SPECIALNETS` section: the power and ground nets with the cells'
/// pins on them, their wires (paths along the middle of each, or
/// rectangles) and their vias. Other special nets are passed over.
fn special_nets(r: &mut Reader, grid: &mut PowerGrid) -> Result<()> {
    loop {
        match r.next()? {
            "END" => {
                r.expect("SPECIALNETS")?;
                return Ok(());
            }
            "-" => {}
            other => {
                r.at -= 1;
                return r.error(format!("expected a special net, found `{other}`"));
            }
        }
        let name = r.next()?.to_string();
        let index = grid.nets.len();
        let mut net = PowerNet {
            name,
            ground: false,
            pins: Vec::new(),
        };
        let mut powers = false;
        let mut wires: Vec<PowerWire> = Vec::new();
        let mut joins: Vec<Join> = Vec::new();
        // The path being read: its layer, width, the shape it is said to
        // be, and the point it has come to
        let mut path: Option<(String, i64, String)> = None;
        let mut last: Option<(i64, i64)> = None;
        loop {
            let word = r.next()?;
            match word {
                ";" => break,
                "(" if path.is_none() => {
                    // A connection: `( * pin )`, `( component pin )`
                    let component = r.next()?;
                    let pin = r.next()?.to_string();
                    if component == "*" && !net.pins.contains(&pin) {
                        net.pins.push(pin);
                    }
                    while r.next()? != ")" {}
                }
                "(" => {
                    // A point of the path; `*` keeps the last value
                    let (had_x, had_y) = last.unwrap_or((0, 0));
                    let x = match r.next()? {
                        "*" => had_x,
                        _ => {
                            r.at -= 1;
                            r.integer()?
                        }
                    };
                    let y = match r.next()? {
                        "*" => had_y,
                        _ => {
                            r.at -= 1;
                            r.integer()?
                        }
                    };
                    // An extension value may follow
                    while r.next()? != ")" {}
                    let (layer, width, drawn) = path.clone().expect("a path is open");
                    if let Some((from_x, from_y)) = last {
                        if (from_x, from_y) != (x, y) && width > 0 {
                            let half = width / 2;
                            let shape = if from_y == y {
                                (from_x.min(x), y - half, from_x.max(x), y + half)
                            } else {
                                (x - half, from_y.min(y), x + half, from_y.max(y))
                            };
                            wires.push(PowerWire {
                                net: index,
                                layer,
                                rail: drawn == "FOLLOWPIN",
                                drawn,
                                shape,
                            });
                        }
                    }
                    last = Some((x, y));
                }
                "NEW" => {
                    let layer = r.next()?.to_string();
                    let width = r.integer()?;
                    path = Some((layer, width, String::new()));
                    last = None;
                }
                "+" => match r.next()? {
                    "USE" => match r.next()? {
                        "POWER" => powers = true,
                        "GROUND" => {
                            powers = true;
                            net.ground = true;
                        }
                        _ => {}
                    },
                    "ROUTED" | "FIXED" | "COVER" => {
                        let layer = r.next()?.to_string();
                        let width = r.integer()?;
                        path = Some((layer, width, String::new()));
                        last = None;
                    }
                    "SHAPE" => {
                        let shape = r.next()?;
                        if let Some(path) = &mut path {
                            path.2 = shape.to_string();
                        }
                    }
                    "RECT" => {
                        let layer = r.next()?.to_string();
                        while r.peek() != Some("(") {
                            r.next()?;
                        }
                        let (a, b) = (r.point()?, r.point()?);
                        wires.push(PowerWire {
                            net: index,
                            layer,
                            rail: false,
                            drawn: String::new(),
                            shape: (a.0.min(b.0), a.1.min(b.1), a.0.max(b.0), a.1.max(b.1)),
                        });
                    }
                    _ => {}
                },
                // A via's name after a point of a path puts it there
                via if path.is_some() => {
                    if let (Some(at), Some(via)) =
                        (last, grid.vias.iter().position(|v| v.name == via))
                    {
                        joins.push(Join {
                            net: index,
                            via,
                            at,
                        });
                    }
                }
                _ => {}
            }
        }
        if powers {
            grid.nets.push(net);
            grid.wires.extend(wires);
            grid.joins.extend(joins);
        }
    }
}

fn pins(
    r: &mut Reader,
    design: &mut Design,
    pin_nets: &mut Vec<String>,
    power_pins: &mut Vec<PowerPin>,
) -> Result<()> {
    loop {
        match r.next()? {
            "END" => {
                r.expect("PINS")?;
                return Ok(());
            }
            "-" => {}
            other => {
                r.at -= 1;
                return r.error(format!("expected a pin, found `{other}`"));
            }
        }
        let name = r.next()?.to_string();
        let mut pin = Pin {
            name: name.clone(),
            net: 0,
            is_input: true,
            layer: String::new(),
            shape: (0, 0, 0, 0),
            x: 0,
            y: 0,
            placed: false,
        };
        let mut net = name;
        let mut orient = Orient::N;
        let mut special = false;
        loop {
            match r.next()? {
                ";" => break,
                "+" => match r.next()? {
                    "NET" => net = r.next()?.to_string(),
                    "DIRECTION" => pin.is_input = r.next()? != "OUTPUT",
                    "SPECIAL" => special = true,
                    "USE" => special |= matches!(r.next()?, "POWER" | "GROUND"),
                    "LAYER" if pin.layer.is_empty() => {
                        pin.layer = r.next()?.to_string();
                        while r.peek() != Some("(") {
                            // MASK, SPACING or DESIGNRULEWIDTH and its value
                            r.next()?;
                        }
                        let a = r.point()?;
                        let b = r.point()?;
                        pin.shape = (a.0, a.1, b.0, b.1);
                    }
                    "PLACED" | "FIXED" | "COVER" if !pin.placed => {
                        (pin.x, pin.y) = r.point()?;
                        orient = r.orient()?;
                        pin.placed = true;
                    }
                    _ => {}
                },
                _ => {}
            }
        }
        let a = turn(orient, (pin.shape.0, pin.shape.1));
        let b = turn(orient, (pin.shape.2, pin.shape.3));
        pin.shape = (a.0.min(b.0), a.1.min(b.1), a.0.max(b.0), a.1.max(b.1));
        // Power pins are not ends of signal nets: they belong to the
        // power grid
        if !special {
            design.pins.push(pin);
            pin_nets.push(net);
        } else if pin.placed && !pin.layer.is_empty() {
            let (a, b, c, d) = pin.shape;
            power_pins.push((net, pin.layer, (pin.x + a, pin.y + b, pin.x + c, pin.y + d)));
        }
    }
}

fn nets(r: &mut Reader, design: &mut Design, lef: &Lef) -> Result<()> {
    let component_index: HashMap<String, usize> = {
        let mut index = HashMap::with_capacity(design.components.len());
        for (i, c) in design.components.iter().enumerate() {
            index.insert(c.name.clone(), i);
        }
        index
    };
    let pin_index: HashMap<String, usize> = {
        let mut index = HashMap::with_capacity(design.pins.len());
        for (i, p) in design.pins.iter().enumerate() {
            index.insert(p.name.clone(), i);
        }
        index
    };
    loop {
        match r.next()? {
            "END" => {
                r.expect("NETS")?;
                return Ok(());
            }
            "-" => {}
            other => {
                r.at -= 1;
                return r.error(format!("expected a net, found `{other}`"));
            }
        }
        let mut net = Net {
            name: r.next()?.to_string(),
            pins: Vec::new(),
            is_clock: false,
            weight: 1.0,
        };
        // Connections come first; everything from the first `+` on is
        // properties and routing
        while r.peek() == Some("(") {
            r.at += 1;
            let owner = r.next()?;
            let pin = r.next()?;
            while r.next()? != ")" {}
            if owner == "PIN" {
                match pin_index.get(pin) {
                    Some(index) => net.pins.push(NetPin::Port(*index)),
                    None => {
                        return r.error(format!(
                            "net `{}` connects pin `{pin}`, which the PINS section lacks",
                            net.name
                        ))
                    }
                }
            } else {
                let Some(&component) = component_index.get(owner) else {
                    return r.error(format!(
                        "net `{}` connects component `{owner}`, which the COMPONENTS section \
                         lacks",
                        net.name
                    ));
                };
                let is_clock = lef
                    .macros
                    .get(&design.components[component].cell)
                    .and_then(|m| m.pins.get(pin))
                    .is_some_and(|p| p.pin_use == PinUse::Clock);
                net.is_clock |= is_clock;
                net.pins.push(NetPin::Cell {
                    component,
                    pin: pin.to_string(),
                });
            }
        }
        loop {
            match r.next()? {
                ";" => break,
                "USE" if r.peek() == Some("CLOCK") => net.is_clock = true,
                _ => {}
            }
        }
        design.nets.push(net);
    }
}
