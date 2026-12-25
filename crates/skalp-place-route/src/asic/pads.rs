//! The pad ring: the cells that carry a chip's ports and supplies to
//! its bond pads, set round the core on rows of their own, with a
//! corner cell where two sides meet and filler cells in every gap so
//! that the supply rails the pads carry run unbroken round the chip

use super::design::{Component, Design, Orient, Row, Status};
use super::lef::{Lef, PinDirection, PinUse};
use super::{AsicError, Result};
use crate::collections::HashMap;
use skalp_lir::tech_library::{LibraryCell, TechLibrary};

/// A side of the chip
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Side {
    South,
    East,
    North,
    West,
}

impl Side {
    pub const ALL: [Side; 4] = [Side::South, Side::East, Side::North, Side::West];

    pub fn name(self) -> &'static str {
        match self {
            Side::South => "SOUTH",
            Side::East => "EAST",
            Side::North => "NORTH",
            Side::West => "WEST",
        }
    }

    /// Runs along x
    pub fn is_horizontal(self) -> bool {
        matches!(self, Side::South | Side::North)
    }

    /// How a pad on this side is turned: its bond edge to the chip's
    /// edge, its other edge to the core
    pub fn orient(self) -> Orient {
        match self {
            Side::South => Orient::N,
            Side::North => Orient::FS,
            Side::East => Orient::W,
            Side::West => Orient::FW,
        }
    }
}

/// One pad of the ring
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct PadSpec {
    /// The instance's name
    pub name: String,
    /// The pad cell
    pub cell: String,
    /// The port of the design the pad carries; none for a supply pad
    pub port: Option<String>,
    /// The pad's pin the core's net of that port is on, when the pad
    /// cell has more than one that could be it
    pub pin: Option<String>,
}

/// A port of the design on its pad
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct PadPort {
    /// Index of the pad in [`Ring::cells`]
    pub cell: usize,
    /// Index of the port in the design's pins
    pub port: usize,
    /// The pad's pin on the core's side, which the port's net is on
    pub core_pin: String,
    /// The pad's pin that leaves the chip
    pub bond_pin: String,
    /// That pin's metal on the highest routing layer it has any on, as
    /// it lies: the layer and the box. There the chip's pin is.
    pub bond: Option<(String, (i64, i64, i64, i64))>,
}

/// A pad's blocked metal round the pin a port sits on. A pad's LEF
/// blocks a layer as one sheet, its pins' own metal under it: read to
/// the letter, no wire could reach such a pin. So within `clearance` of
/// the pin the sheet is taken to be the pin's: the first list is what
/// of `sheet` stays metal to keep off, the second what of it goes with
/// the pins.
pub fn sheet_round_pins(
    sheet: Bounds,
    pins: &[Bounds],
    clearance: i64,
) -> (Vec<Bounds>, Vec<Bounds>) {
    let mut rest = vec![sheet];
    let mut with_pins = Vec::new();
    for pin in pins {
        let hole = (
            (pin.0 - clearance).max(sheet.0),
            (pin.1 - clearance).max(sheet.1),
            (pin.2 + clearance).min(sheet.2),
            (pin.3 + clearance).min(sheet.3),
        );
        if hole.0 >= hole.2 || hole.1 >= hole.3 {
            continue;
        }
        with_pins.push(hole);
        let mut cut = Vec::new();
        for piece in rest {
            let (x0, y0, x1, y1) = piece;
            if hole.0 >= x1 || hole.2 <= x0 || hole.1 >= y1 || hole.3 <= y0 {
                cut.push(piece);
                continue;
            }
            // Below and above the hole over the piece's whole width,
            // left and right of it between those
            let (low, high) = (hole.1.max(y0), hole.3.min(y1));
            for part in [
                (x0, y0, x1, low),
                (x0, high, x1, y1),
                (x0, low, hole.0.min(x1), high),
                (hole.2.max(x0), low, x1, high),
            ] {
                if part.0 < part.2 && part.1 < part.3 {
                    cut.push(part);
                }
            }
        }
        rest = cut;
    }
    (rest, with_pins)
}

type Bounds = (i64, i64, i64, i64);

/// The bond pad of a pad ring: the cell, and where its corner lies
/// from a pad's as the pad is drawn (bond edge down), in microns
#[derive(Debug, Clone, PartialEq)]
pub struct BondSpec {
    pub cell: String,
    pub x_um: f64,
    pub y_um: f64,
}

/// A bond pad on its pad
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Bond {
    /// The bond pad and its pad, in the ring's cells
    pub cell: usize,
    pub pad: usize,
    /// The bond pad's pin
    pub pin: String,
    /// The pad's pin its metal lies on
    pub on: String,
    /// The bond pin's highest metal as it lies: layer and box
    pub metal: (String, Bounds),
}

/// What the pad ring is to be like
#[derive(Debug, Clone)]
pub struct PadRingOptions {
    /// The site the pads and fillers sit on
    pub site: String,
    /// The site of a corner cell
    pub corner_site: String,
    /// The corner cell
    pub corner: String,
    /// The filler cells
    pub fillers: Vec<String>,
    /// Space between the chip's edge and the pads, in microns (where
    /// the seal ring and the bond pads go)
    pub edge_spacing_um: f64,
    /// The pads' pins that carry the core's supply round the ring, power
    /// and ground: they are on the core's supply nets. Every other
    /// supply pin of the ring's cells (the pads' own supply) is a net of
    /// its own, round the ring.
    pub core_power_pin: Option<String>,
    pub core_ground_pin: Option<String>,
    /// The bond pad set on every pad, where the pad cells have none of
    /// their own
    pub bond_pad: Option<BondSpec>,
    /// The pads of each side in order: south and north from the left,
    /// east and west from the bottom
    pub south: Vec<PadSpec>,
    pub east: Vec<PadSpec>,
    pub north: Vec<PadSpec>,
    pub west: Vec<PadSpec>,
}

impl PadRingOptions {
    /// Read a pad ring's description from a file (see [`Self::read_text`])
    pub fn read(path: &std::path::Path) -> Result<Self> {
        let text = std::fs::read_to_string(path)
            .map_err(|e| AsicError::Design(format!("{}: {e}", path.display())))?;
        Self::read_text(&text, &path.display().to_string())
    }

    /// Read a pad ring's description: lines of words, `#` to the end of
    /// a line a comment.
    ///
    /// ```text
    /// site          sg13g2_ioSite
    /// corner_site   sg13g2_cornerSite
    /// corner        sg13g2_Corner
    /// fillers       sg13g2_Filler10000 sg13g2_Filler4000 sg13g2_Filler200
    /// edge_spacing  140              # microns, to the chip's edge
    /// core_supply   vdd vss          # the pads' pins for the core's supply
    /// bond_pad      bondpad_70x70 5 -70   # a cell on every pad, from its corner
    ///
    /// south                          # from the left
    ///   u_clk   sg13g2_IOPadIn       clk
    ///   u_vdd   sg13g2_IOPadVdd
    /// east                           # from the bottom
    ///   u_q0    sg13g2_IOPadOut4mA   q[0]
    /// north
    ///   u_vss   sg13g2_IOPadVss
    /// west
    ///   u_d     sg13g2_IOPadInOut4mA d p2c    # the pad's pin for the port
    /// ```
    ///
    /// A pad is its instance's name, its cell, and the port of the
    /// design it carries (none for a supply pad), with the pad's pin on
    /// the core's side where the cell has more than one that could be
    /// it.
    pub fn read_text(text: &str, file: &str) -> Result<Self> {
        let mut options = PadRingOptions {
            site: String::new(),
            corner_site: String::new(),
            corner: String::new(),
            fillers: Vec::new(),
            edge_spacing_um: 0.0,
            core_power_pin: None,
            core_ground_pin: None,
            bond_pad: None,
            south: Vec::new(),
            east: Vec::new(),
            north: Vec::new(),
            west: Vec::new(),
        };
        let mut side: Option<Side> = None;
        let mut given: Vec<&str> = Vec::new();
        for (number, line) in text.lines().enumerate() {
            let line = line.split('#').next().unwrap_or("");
            let words: Vec<&str> = line.split_whitespace().collect();
            let wrong =
                |what: &str| Err(AsicError::Design(format!("{file}:{}: {what}", number + 1)));
            let Some(&first) = words.first() else {
                continue;
            };
            let indented = line.starts_with(char::is_whitespace);
            if !indented {
                if given.contains(&first) {
                    return wrong(&format!("`{first}` is given twice"));
                }
                given.push(first);
            }
            match (first, &words[1..]) {
                _ if indented => {
                    let Some(side) = side else {
                        return wrong("a pad before any side (`south`, `east`, `north`, `west`)");
                    };
                    let pad =
                        match &words[..] {
                            [name, cell] => (name, cell, None, None),
                            [name, cell, port] => (name, cell, Some(port), None),
                            [name, cell, port, pin] => (name, cell, Some(port), Some(pin)),
                            _ => return wrong(
                                "a pad is an instance name, a cell, and for a port its name and \
                                 if need be the pad's pin",
                            ),
                        };
                    let pad = PadSpec {
                        name: pad.0.to_string(),
                        cell: pad.1.to_string(),
                        port: pad.2.map(|port| port.to_string()),
                        pin: pad.3.map(|pin| pin.to_string()),
                    };
                    match side {
                        Side::South => options.south.push(pad),
                        Side::East => options.east.push(pad),
                        Side::North => options.north.push(pad),
                        Side::West => options.west.push(pad),
                    }
                }
                ("site", [name]) => options.site = name.to_string(),
                ("corner_site", [name]) => options.corner_site = name.to_string(),
                ("corner", [name]) => options.corner = name.to_string(),
                ("fillers", names) if !names.is_empty() => {
                    options.fillers = names.iter().map(|name| name.to_string()).collect()
                }
                ("edge_spacing", [microns]) => match microns.parse::<f64>() {
                    Ok(microns) if microns >= 0.0 && microns.is_finite() => {
                        options.edge_spacing_um = microns
                    }
                    _ => return wrong(&format!("`{microns}` is not a length in microns")),
                },
                ("core_supply", [power, ground]) => {
                    options.core_power_pin = Some(power.to_string());
                    options.core_ground_pin = Some(ground.to_string());
                }
                ("bond_pad", [cell, x, y]) => match (x.parse::<f64>(), y.parse::<f64>()) {
                    (Ok(x), Ok(y)) if x.is_finite() && y.is_finite() => {
                        options.bond_pad = Some(BondSpec {
                            cell: cell.to_string(),
                            x_um: x,
                            y_um: y,
                        })
                    }
                    _ => return wrong(&format!("`{x} {y}` is not a place in microns")),
                },
                ("south", []) => side = Some(Side::South),
                ("east", []) => side = Some(Side::East),
                ("north", []) => side = Some(Side::North),
                ("west", []) => side = Some(Side::West),
                (
                    "site" | "corner_site" | "corner" | "fillers" | "edge_spacing" | "core_supply"
                    | "bond_pad" | "south" | "east" | "north" | "west",
                    _,
                ) => return wrong(&format!("`{first}` does not take what follows it")),
                _ => return wrong(&format!("`{first}` is no word of a pad ring's description")),
            }
        }
        for (word, missing) in [
            ("site", options.site.is_empty()),
            ("corner_site", options.corner_site.is_empty()),
            ("corner", options.corner.is_empty()),
            ("fillers", options.fillers.is_empty()),
        ] {
            if missing {
                return Err(AsicError::Design(format!("{file}: no `{word}` is given")));
            }
        }
        Ok(options)
    }

    pub fn side(&self, side: Side) -> &[PadSpec] {
        match side {
            Side::South => &self.south,
            Side::East => &self.east,
            Side::North => &self.north,
            Side::West => &self.west,
        }
    }
}

/// A supply the ring's cells carry round the chip by lying side by
/// side: every pin of that name of every cell of the ring is on it
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct RingSupply {
    /// The net's name
    pub net: String,
    pub ground: bool,
    /// The cells' pin
    pub pin: String,
    /// The core's supply (its net is the power grid's, when there is
    /// one), not one of the pads' own
    pub core: bool,
}

/// The name a port of the design has outside the chip, on the bond side
/// of its pad: `clk_PAD`, and `a_PAD[3]` for a bit of a bus. The port's
/// own name stays the net's on the core's side of the pad.
pub fn bond_name(port: &str) -> String {
    match port.rfind('[') {
        Some(at) if port.ends_with(']') => format!("{}_PAD{}", &port[..at], &port[at..]),
        _ => format!("{port}_PAD"),
    }
}

/// A pad ring laid out
#[derive(Debug, Clone)]
pub struct Ring {
    /// The chip's outline
    pub die: (i64, i64, i64, i64),
    /// What the ring leaves free inside it
    pub inside: (i64, i64, i64, i64),
    /// The rows the pads sit on, and one per corner
    pub rows: Vec<Row>,
    /// Corners, pads and fillers, all fixed
    pub cells: Vec<Component>,
    /// Per side, the index in `cells` of each of its pads, in order
    pub pads: [Vec<usize>; 4],
    /// The design's ports on their pads, once [`seat_ports`] has put
    /// them there
    pub ports: Vec<PadPort>,
    /// The supplies the ring's cells carry
    pub supplies: Vec<RingSupply>,
    /// The bond pads, one on every pad (cells of the ring too)
    pub bonds: Vec<Bond>,
}

/// The pad ring of a chip whose inside must be at least `inside` wide
/// and high (design units): the smallest ring that holds every side's
/// pads and that inside, on whole sites.
///
/// A side's pads are spread evenly: the gaps between them and to the
/// corners are the side's free length over one more than its pads, cut
/// down to whole sites, and what that leaves over goes half to each
/// end (the lower end has the odd site). Every gap is closed with
/// filler cells, the widest that fits first.
pub fn ring(lef: &Lef, options: &PadRingOptions, inside: (i64, i64)) -> Result<Ring> {
    let site = lef.sites.get(&options.site).ok_or_else(|| {
        AsicError::Design(format!(
            "the LEF files define no pad site `{}`",
            options.site
        ))
    })?;
    let corner_site = lef.sites.get(&options.corner_site).ok_or_else(|| {
        AsicError::Design(format!(
            "the LEF files define no corner site `{}`",
            options.corner_site
        ))
    })?;
    let step = lef.dbu(site.width);
    let depth = lef.dbu(site.height);
    let outline = |name: &str, what: &str| -> Result<(i64, i64)> {
        let cell = lef.macros.get(name).ok_or_else(|| {
            AsicError::Design(format!("the LEF files describe no {what} `{name}`"))
        })?;
        Ok((lef.dbu(cell.width), lef.dbu(cell.height)))
    };
    let corner = outline(&options.corner, "corner cell")?;
    if corner != (depth, depth)
        || lef.dbu(corner_site.width) != depth
        || lef.dbu(corner_site.height) != depth
    {
        return Err(AsicError::Design(format!(
            "corner cell `{}` and its site `{}` are not squares as wide as the pad site `{}` is \
             high",
            options.corner, options.corner_site, options.site
        )));
    }
    if step <= 0 || depth <= 0 {
        return Err(AsicError::Design(format!(
            "pad site `{}` has no size",
            options.site
        )));
    }
    let mut fillers = Vec::new();
    for name in &options.fillers {
        let (width, height) = outline(name, "pad filler cell")?;
        if height != depth || width % step != 0 || width == 0 {
            return Err(AsicError::Design(format!(
                "pad filler `{name}` does not fit the pad site `{}`",
                options.site
            )));
        }
        fillers.push((name.as_str(), width));
    }
    fillers.sort_by(|a, b| b.1.cmp(&a.1).then(a.0.cmp(b.0)));
    if options.edge_spacing_um < 0.0 || !options.edge_spacing_um.is_finite() {
        return Err(AsicError::Design(format!(
            "a pad edge spacing of {} um is not a length",
            options.edge_spacing_um
        )));
    }
    let edge = lef.dbu(options.edge_spacing_um);

    // Every side's pads and what they take of it
    let mut widths: [Vec<i64>; 4] = Default::default();
    let mut names: Vec<&str> = Vec::new();
    for (s, side) in Side::ALL.into_iter().enumerate() {
        for pad in options.side(side) {
            let (width, height) = outline(&pad.cell, "pad cell")?;
            if height != depth || width % step != 0 || width == 0 {
                return Err(AsicError::Design(format!(
                    "pad cell `{}` does not fit the pad site `{}`",
                    pad.cell, options.site
                )));
            }
            if names.contains(&pad.name.as_str()) {
                return Err(AsicError::Design(format!(
                    "the pad ring names `{}` twice",
                    pad.name
                )));
            }
            names.push(&pad.name);
            widths[s].push(width);
        }
    }
    let taken = |s: usize| widths[s].iter().sum::<i64>();
    let whole = |length: i64| (length.max(step) + step - 1) / step * step;
    let length_x = whole(inside.0.max(taken(0)).max(taken(2)));
    let length_y = whole(inside.1.max(taken(1)).max(taken(3)));
    let reach = edge + depth;
    let die = (0, 0, 2 * reach + length_x, 2 * reach + length_y);
    let inside = (reach, reach, reach + length_x, reach + length_y);

    let mut rows = Vec::new();
    let mut cells = Vec::new();
    let mut pads: [Vec<usize>; 4] = Default::default();
    // The lower left corner of what sits `along` a side
    let at = |side: Side, along: i64| match side {
        Side::South => (reach + along, edge),
        Side::North => (reach + along, inside.3),
        Side::West => (edge, reach + along),
        Side::East => (inside.2, reach + along),
    };
    for (s, side) in Side::ALL.into_iter().enumerate() {
        let length = if side.is_horizontal() {
            length_x
        } else {
            length_y
        };
        let (x, y) = at(side, 0);
        rows.push(Row {
            name: format!("IO_{}", side.name()),
            site: options.site.clone(),
            x,
            y,
            orient: side.orient(),
            sites: length / step,
            step,
            height: depth,
        });
        let count = widths[s].len() as i64;
        let free = length - taken(s);
        let gap = free / (count + 1) / step * step;
        let ends = free - gap * (count - 1).max(0);
        let ends = if count == 0 { free } else { ends };
        let first = if count == 0 {
            free
        } else {
            ends / 2 / step * step
        };
        let fill = |from: i64, to: i64, cells: &mut Vec<Component>| -> Result<()> {
            let mut along = from;
            while along < to {
                let Some(&(name, width)) = fillers.iter().find(|f| f.1 <= to - along) else {
                    return Err(AsicError::Design(format!(
                        "no pad filler closes a gap of {} um on the {} side",
                        (to - along) as f64 / lef.dbu(1.0) as f64,
                        side.name().to_lowercase()
                    )));
                };
                let (x, y) = at(side, along);
                cells.push(Component {
                    name: format!("IO_FILL_{}_{}", side.name(), along / step),
                    cell: name.to_string(),
                    x,
                    y,
                    orient: side.orient(),
                    status: Status::Fixed,
                    width,
                    height: depth,
                    physical_only: true,
                });
                along += width;
            }
            Ok(())
        };
        let mut along = 0;
        let mut next = first;
        for (pad, &width) in options.side(side).iter().zip(&widths[s]) {
            fill(along, next, &mut cells)?;
            let (x, y) = at(side, next);
            pads[s].push(cells.len());
            cells.push(Component {
                name: pad.name.clone(),
                cell: pad.cell.clone(),
                x,
                y,
                orient: side.orient(),
                status: Status::Fixed,
                width,
                height: depth,
                physical_only: true,
            });
            along = next + width;
            next = along + gap;
        }
        fill(along, length, &mut cells)?;
    }
    // A corner where two sides meet, turned so that its rails meet theirs
    for (name, x, y, orient) in [
        ("SOUTH_WEST", edge, edge, Orient::N),
        ("SOUTH_EAST", inside.2, edge, Orient::FN),
        ("NORTH_EAST", inside.2, inside.3, Orient::S),
        ("NORTH_WEST", edge, inside.3, Orient::FS),
    ] {
        rows.push(Row {
            name: format!("IO_CORNER_{name}"),
            site: options.corner_site.clone(),
            x,
            y,
            orient,
            sites: 1,
            step: depth,
            height: depth,
        });
        cells.push(Component {
            name: format!("IO_CORNER_{name}_INST"),
            cell: options.corner.clone(),
            x,
            y,
            orient,
            status: Status::Fixed,
            width: depth,
            height: depth,
            physical_only: true,
        });
    }
    // A bond pad on every pad, turned as its pad is
    let mut bonds: Vec<Bond> = Vec::new();
    if let Some(spec) = &options.bond_pad {
        let (width, height) = outline(&spec.cell, "bond pad")?;
        let bond_cell = &lef.macros[&spec.cell];
        let on_metal = |layer: &str| lef.layers.iter().position(|l| l.name == layer);
        let mut with_metal = bond_cell.pins.values().filter(|pin| {
            pin.shapes
                .iter()
                .any(|(layer, _)| on_metal(layer).is_some())
        });
        let (Some(bond_pin), None) = (with_metal.next(), with_metal.next()) else {
            return Err(AsicError::Design(format!(
                "bond pad `{}` must have one pin with metal on a routing layer",
                spec.cell
            )));
        };
        let (x, y) = (lef.dbu(spec.x_um), lef.dbu(spec.y_um));
        for index in pads.iter().flatten().copied().collect::<Vec<_>>() {
            let pad = cells[index].clone();
            let covers = pad.placed((x, y, x + width, y + height));
            if covers.0 < die.0 || covers.1 < die.1 || covers.2 > die.2 || covers.3 > die.3 {
                return Err(AsicError::Design(format!(
                    "the bond pad of `{}` would lie outside the chip: `edge_spacing` leaves no \
                     room for it",
                    pad.name
                )));
            }
            let bond = Component {
                name: format!("IO_BOND_{}", pad.name),
                cell: spec.cell.clone(),
                x: covers.0,
                y: covers.1,
                orient: pad.orient,
                status: Status::Fixed,
                width,
                height,
                physical_only: true,
            };
            let lies = |c: &Component, rect: &super::lef::Rect| {
                c.placed((
                    lef.dbu(rect.x0),
                    lef.dbu(rect.y0),
                    lef.dbu(rect.x1),
                    lef.dbu(rect.y1),
                ))
            };
            // The pad's pin the bond pad's metal lies on: metal of one
            // layer that overlaps or meets along an edge
            let meet = |a: Bounds, b: Bounds| {
                let (w, h) = (a.2.min(b.2) - a.0.max(b.0), a.3.min(b.3) - a.1.max(b.1));
                (w > 0 && h >= 0) || (w >= 0 && h > 0)
            };
            let mut on: Vec<&str> = Vec::new();
            for pin in lef.macros[&pad.cell].pins.values() {
                let meets = pin.shapes.iter().any(|(layer, rect)| {
                    bond_pin.shapes.iter().any(|(bond_layer, bond_rect)| {
                        layer == bond_layer && meet(lies(&pad, rect), lies(&bond, bond_rect))
                    })
                });
                if meets {
                    on.push(&pin.name);
                }
            }
            let [on] = on[..] else {
                return Err(AsicError::Design(format!(
                    "the bond pad of `{}` must lie on one pin of `{}`: it lies on {}",
                    pad.name,
                    pad.cell,
                    if on.is_empty() {
                        "none".to_string()
                    } else {
                        on.join(", ")
                    }
                )));
            };
            let metal = bond_pin
                .shapes
                .iter()
                .filter_map(|(layer, rect)| Some((on_metal(layer)?, layer, rect)))
                .max_by_key(|(slot, _, _)| *slot)
                .map(|(_, layer, rect)| (layer.clone(), lies(&bond, rect)))
                .expect("the pin has metal on a routing layer");
            bonds.push(Bond {
                cell: cells.len(),
                pad: index,
                pin: bond_pin.name.clone(),
                on: on.to_string(),
                metal,
            });
            cells.push(bond);
        }
    }
    // The supplies: every power and ground pin the ring's cells have
    let mut supplies: Vec<RingSupply> = Vec::new();
    for c in &cells {
        for pin in lef.macros[&c.cell].pins.values() {
            let ground = match pin.pin_use {
                PinUse::Power => false,
                PinUse::Ground => true,
                _ => continue,
            };
            match supplies.iter().find(|s| s.pin == pin.name) {
                Some(known) if known.ground != ground => {
                    return Err(AsicError::Design(format!(
                        "pin `{}` is a power pin on some cells of the pad ring and a ground pin \
                         on others (`{}`)",
                        pin.name, c.cell
                    )));
                }
                Some(_) => {}
                None => {
                    let core = if ground {
                        &options.core_ground_pin
                    } else {
                        &options.core_power_pin
                    };
                    supplies.push(RingSupply {
                        net: pin.name.to_uppercase(),
                        ground,
                        pin: pin.name.clone(),
                        core: core.as_ref() == Some(&pin.name),
                    });
                }
            }
        }
    }
    for (pin, what) in [
        (&options.core_power_pin, "power"),
        (&options.core_ground_pin, "ground"),
    ] {
        if let Some(pin) = pin {
            if !supplies.iter().any(|s| s.core && s.pin == *pin) {
                return Err(AsicError::Design(format!(
                    "no cell of the pad ring has a {what} pin `{pin}` for the core's supply"
                )));
            }
        }
    }
    Ok(Ring {
        die,
        inside,
        rows,
        cells,
        pads,
        ports: Vec::new(),
        supplies,
        bonds,
    })
}

/// Put every port of a design on its pad: the port's pin becomes the
/// metal of the pad's pin on the core's side, where the port's net is
/// routed to as to any cell's pin.
///
/// The pad's pin for an input port is the one signal pin the pad cell
/// drives, for an output port the one signal pin it reads beside the
/// one that leaves the chip; a pad cell with more of either needs its
/// pin named. Every port needs a pad.
pub fn seat_ports(design: &mut Design, lef: &Lef, options: &PadRingOptions) -> Result<()> {
    let Some(ring) = design.ring.as_mut() else {
        return Err(AsicError::Design("the design has no pad ring".into()));
    };
    let specs: Vec<&PadSpec> = Side::ALL
        .into_iter()
        .flat_map(|side| options.side(side))
        .collect();
    let cells: Vec<usize> = ring.pads.iter().flatten().copied().collect();
    let mut seated: Vec<Option<usize>> = vec![None; design.pins.len()];
    ring.ports.clear();
    for (spec, &index) in specs.iter().zip(&cells) {
        let Some(port_name) = &spec.port else {
            continue;
        };
        let Some(port) = design.pins.iter().position(|p| p.name == *port_name) else {
            return Err(AsicError::Design(format!(
                "pad `{}` is for a port `{port_name}` the design does not have",
                spec.name
            )));
        };
        if let Some(other) = seated[port] {
            return Err(AsicError::Design(format!(
                "pads `{}` and `{}` are both for the port `{port_name}`",
                ring.cells[other].name, spec.name
            )));
        }
        seated[port] = Some(index);
        let c = &ring.cells[index];
        let cell = &lef.macros[&c.cell];
        let signals = |direction: PinDirection| -> Vec<&str> {
            cell.pins
                .values()
                .filter(|p| p.pin_use == PinUse::Signal && p.direction == direction)
                .map(|p| p.name.as_str())
                .collect()
        };
        let is_input = design.pins[port].is_input;
        let (to_core, to_bond) = if is_input {
            (PinDirection::Output, PinDirection::Input)
        } else {
            (PinDirection::Input, PinDirection::Output)
        };
        let one = |found: Vec<&str>, what: &str| -> Result<String> {
            match found.as_slice() {
                [only] => Ok(only.to_string()),
                _ => Err(AsicError::Design(format!(
                    "pad cell `{}` has {} pins that could be {what} of the {} port `{port_name}` \
                     ({}): a pad of this kind is not supported yet",
                    c.cell,
                    found.len(),
                    if is_input { "input" } else { "output" },
                    found.join(", ")
                ))),
            }
        };
        let core_pin = match &spec.pin {
            Some(name) => {
                if !cell.pins.contains_key(name) {
                    return Err(AsicError::Design(format!(
                        "pad cell `{}` has no pin `{name}`",
                        c.cell
                    )));
                }
                name.clone()
            }
            None => one(signals(to_core), "the core's side")?,
        };
        // The pin that leaves the chip goes both ways on a pad that
        // does; on another it is the one the other way from the core's
        let both: Vec<&str> = signals(PinDirection::Inout)
            .into_iter()
            .filter(|name| *name != core_pin)
            .collect();
        let bond: Vec<&str> = if both.is_empty() {
            signals(to_bond)
                .into_iter()
                .filter(|name| *name != core_pin)
                .collect()
        } else {
            both
        };
        let bond_pin = one(bond, "the bond side")?;
        // The pin's largest piece of metal on a routing layer
        let metal = cell.pins[&core_pin]
            .shapes
            .iter()
            .filter(|(layer, _)| lef.layers.iter().any(|l| l.name == *layer))
            .max_by(|a, b| {
                let area = |r: &super::lef::Rect| (r.x1 - r.x0) * (r.y1 - r.y0);
                area(&a.1).total_cmp(&area(&b.1))
            });
        let Some((layer, rect)) = metal else {
            return Err(AsicError::Design(format!(
                "pin `{core_pin}` of pad cell `{}` has no metal on a routing layer",
                c.cell
            )));
        };
        let lies = c.placed((
            lef.dbu(rect.x0),
            lef.dbu(rect.y0),
            lef.dbu(rect.x1),
            lef.dbu(rect.y1),
        ));
        let bond = cell.pins[&bond_pin]
            .shapes
            .iter()
            .filter_map(|(layer, rect)| {
                let slot = lef.layers.iter().position(|l| l.name == *layer)?;
                Some((slot, layer, rect))
            })
            .max_by_key(|(slot, _, _)| *slot)
            .map(|(_, layer, rect)| {
                (
                    layer.clone(),
                    c.placed((
                        lef.dbu(rect.x0),
                        lef.dbu(rect.y0),
                        lef.dbu(rect.x1),
                        lef.dbu(rect.y1),
                    )),
                )
            });
        // With a bond pad on the pad the port leaves the chip there
        let bond = match ring.bonds.iter().find(|bond| bond.pad == index) {
            Some(on_it) if on_it.on != bond_pin => {
                return Err(AsicError::Design(format!(
                    "the bond pad of `{}` lies on its pin `{}`, and its port leaves the chip on \
                     `{bond_pin}`",
                    c.name, on_it.on
                )));
            }
            Some(on_it) => Some(on_it.metal.clone()),
            None => bond,
        };
        let (x, y) = ((lies.0 + lies.2) / 2, (lies.1 + lies.3) / 2);
        let pin = &mut design.pins[port];
        pin.layer = layer.clone();
        pin.shape = (lies.0 - x, lies.1 - y, lies.2 - x, lies.3 - y);
        (pin.x, pin.y) = (x, y);
        pin.placed = true;
        ring.ports.push(PadPort {
            cell: index,
            port,
            core_pin,
            bond_pin,
            bond,
        });
    }
    let without: Vec<&str> = design
        .pins
        .iter()
        .zip(&seated)
        .filter(|(_, pad)| pad.is_none())
        .map(|(pin, _)| pin.name.as_str())
        .collect();
    if !without.is_empty() {
        return Err(AsicError::Design(format!(
            "{} of the design's ports have no pad in the pad ring: {}",
            without.len(),
            without
                .iter()
                .take(8)
                .copied()
                .collect::<Vec<_>>()
                .join(", ")
        )));
    }
    Ok(())
}

/// The pad cells of a pads' library as drivers of the nets inside the
/// chip, for load repair ([`RepairOptions::pads`](super::RepairOptions)),
/// by cell name: each with how fast its output switches into a load
/// said as the cells' library measures a transition time (the two may
/// measure it between other points of the swing), and with the most
/// the pads' library lets it drive
pub fn pad_drivers(cells: &TechLibrary, pads: &TechLibrary) -> HashMap<String, LibraryCell> {
    use super::wires::Swing;
    let to_cells = Swing::of(pads).ramp(1.0) / Swing::of(cells).ramp(1.0);
    pads.iter_cells()
        .filter(|(_, entry)| entry.drive.is_some())
        .map(|(name, entry)| {
            let mut entry = entry.clone();
            if let Some(drive) = entry.drive.as_mut() {
                drive.slew_base_ps *= to_cells;
                drive.slew_ps_per_ff *= to_cells;
            }
            (name.clone(), entry)
        })
        .collect()
}

#[cfg(test)]
mod tests {
    use super::*;

    const PADS: &str = "\
VERSION 5.8 ;
UNITS
  DATABASE MICRONS 1000 ;
END UNITS
SITE io
  CLASS PAD ;
  SYMMETRY R90 ;
  SIZE 1.00 BY 180.00 ;
END io
SITE io_corner
  CLASS PAD ;
  SYMMETRY R90 ;
  SIZE 180.00 BY 180.00 ;
END io_corner
MACRO corner
  CLASS PAD SPACER ;
  SIZE 180 BY 180 ;
  SITE io_corner ;
END corner
MACRO fill50
  CLASS PAD SPACER ;
  SIZE 50 BY 180 ;
  SITE io ;
END fill50
MACRO fill20
  CLASS PAD SPACER ;
  SIZE 20 BY 180 ;
  SITE io ;
END fill20
MACRO fill10
  CLASS PAD SPACER ;
  SIZE 10 BY 180 ;
  SITE io ;
END fill10
MACRO fill1
  CLASS PAD SPACER ;
  SIZE 1 BY 180 ;
  SITE io ;
END fill1
MACRO pad_in
  CLASS PAD INPUT ;
  SIZE 80 BY 180 ;
  SITE io ;
END pad_in
END LIBRARY
";

    fn lef() -> Lef {
        let mut lef = Lef::default();
        lef.read_text(PADS, "pads.lef").expect("the LEF reads");
        lef
    }

    fn options(counts: [usize; 4]) -> PadRingOptions {
        let side = |name: &str, count: usize| {
            (0..count)
                .map(|i| PadSpec {
                    name: format!("{name}{i}"),
                    cell: "pad_in".into(),
                    port: None,
                    pin: None,
                })
                .collect::<Vec<_>>()
        };
        PadRingOptions {
            site: "io".into(),
            corner_site: "io_corner".into(),
            corner: "corner".into(),
            fillers: vec![
                "fill1".into(),
                "fill10".into(),
                "fill50".into(),
                "fill20".into(),
            ],
            edge_spacing_um: 140.0,
            core_power_pin: None,
            core_ground_pin: None,
            bond_pad: None,
            south: side("s", counts[0]),
            east: side("e", counts[1]),
            north: side("n", counts[2]),
            west: side("w", counts[3]),
        }
    }

    #[test]
    fn the_ring_closes_round_the_inside_with_every_gap_filled() {
        let lef = lef();
        let ring = ring(&lef, &options([2, 2, 2, 1]), (360_000, 360_000)).expect("a ring");
        assert_eq!(ring.die, (0, 0, 1_000_000, 1_000_000));
        assert_eq!(ring.inside, (320_000, 320_000, 680_000, 680_000));
        // Rows as OpenROAD's `make_io_sites -offset 140` makes them
        let row = |name: &str| ring.rows.iter().find(|r| r.name == name).expect(name);
        let south = row("IO_SOUTH");
        assert_eq!(
            (south.x, south.y, south.orient, south.sites),
            (320_000, 140_000, Orient::N, 360)
        );
        let north = row("IO_NORTH");
        assert_eq!(
            (north.x, north.y, north.orient),
            (320_000, 680_000, Orient::FS)
        );
        let east = row("IO_EAST");
        assert_eq!((east.x, east.y, east.orient), (680_000, 320_000, Orient::W));
        let west = row("IO_WEST");
        assert_eq!(
            (west.x, west.y, west.orient),
            (140_000, 320_000, Orient::FW)
        );
        // Corners where OpenROAD's `place_corners` puts them
        let cell = |name: &str| ring.cells.iter().find(|c| c.name == name).expect(name);
        for (name, x, y, orient) in [
            ("IO_CORNER_SOUTH_WEST_INST", 140_000, 140_000, Orient::N),
            ("IO_CORNER_SOUTH_EAST_INST", 680_000, 140_000, Orient::FN),
            ("IO_CORNER_NORTH_EAST_INST", 680_000, 680_000, Orient::S),
            ("IO_CORNER_NORTH_WEST_INST", 140_000, 680_000, Orient::FS),
        ] {
            let c = cell(name);
            assert_eq!((c.x, c.y, c.orient), (x, y, orient), "{name}");
        }
        // Two pads on 360 um: 200 free, gaps of 66, 67 at each end
        assert_eq!((cell("s0").x, cell("s0").y), (387_000, 140_000));
        assert_eq!(cell("s1").x, 387_000 + 80_000 + 66_000);
        assert_eq!(
            (cell("e0").x, cell("e0").y, cell("e0").orient),
            (680_000, 387_000, Orient::W)
        );
        assert_eq!((cell("n1").y, cell("n1").orient), (680_000, Orient::FS));
        // One pad on 360 um: 280 free, 140 at each end
        assert_eq!(
            (cell("w0").x, cell("w0").y, cell("w0").orient),
            (140_000, 460_000, Orient::FW)
        );
        assert_eq!(
            ring.pads.iter().map(Vec::len).collect::<Vec<_>>(),
            [2, 2, 2, 1]
        );

        // The ring's cells cover the band between the edge spacing and
        // the inside exactly once
        let boxes: Vec<_> = ring.cells.iter().map(Component::covers).collect();
        let area: i64 = boxes.iter().map(|b| (b.2 - b.0) * (b.3 - b.1)).sum();
        assert_eq!(area, 720_000 * 720_000 - 360_000 * 360_000);
        for (i, a) in boxes.iter().enumerate() {
            assert!(a.0 >= 140_000 && a.1 >= 140_000 && a.2 <= 860_000 && a.3 <= 860_000);
            assert!(
                a.2 <= 320_000 || a.0 >= 680_000 || a.3 <= 320_000 || a.1 >= 680_000,
                "{} lies in the inside",
                ring.cells[i].name
            );
            for b in &boxes[i + 1..] {
                assert!(a.2 <= b.0 || b.2 <= a.0 || a.3 <= b.1 || b.3 <= a.1);
            }
        }
        // The widest filler first: 67 um is 50, 10, then seven of 1
        let first: Vec<&str> = ring
            .cells
            .iter()
            .filter(|c| c.name.starts_with("IO_FILL_SOUTH") && c.x < 387_000)
            .map(|c| c.cell.as_str())
            .collect();
        assert_eq!(
            first,
            ["fill50", "fill10", "fill1", "fill1", "fill1", "fill1", "fill1", "fill1", "fill1"]
        );
    }

    /// The demo cells' LEF with the demo pads'
    fn chip_lef() -> Lef {
        let mut lef = Lef::default();
        lef.read_text(
            include_str!("../../../../tests/fixtures/pdk/demo_sc.lef"),
            "demo_sc.lef",
        )
        .expect("the cells read");
        lef.read_text(
            include_str!("../../../../tests/fixtures/pdk/demo_io.lef"),
            "demo_io.lef",
        )
        .expect("the pads read");
        lef.finish().expect("the LEF is complete")
    }

    /// A ring for the mesh of `side`: its inputs on the west, its
    /// outputs on the east, the supplies south and north
    fn mesh_pads(side: usize) -> PadRingOptions {
        let pad = |name: String, cell: &str, port: Option<String>| PadSpec {
            name,
            cell: format!("demo_io__{cell}"),
            port,
            pin: None,
        };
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
            core_power_pin: Some("vdd".into()),
            core_ground_pin: Some("vss".into()),
            bond_pad: None,
            south: vec![pad("u_vdd".into(), "vdd", None)],
            north: vec![pad("u_vss".into(), "vss", None)],
            west: (0..side)
                .map(|i| pad(format!("u_in_{i}"), "in", Some(format!("in[{i}]"))))
                .collect(),
            east: (0..side)
                .map(|i| pad(format!("u_out_{i}"), "out", Some(format!("out[{i}]"))))
                .collect(),
        }
    }

    #[test]
    fn the_core_sits_inside_the_ring_and_every_port_on_its_pad() {
        use super::super::floorplan::{floorplan, FloorplanOptions};
        use super::super::tests::mesh;
        let lef = chip_lef();
        let options = FloorplanOptions {
            pads: Some(mesh_pads(3)),
            ..Default::default()
        };
        let design = floorplan(&mesh(3), &lef, &options).expect("a floorplan");
        let ring = design.ring.as_ref().expect("the design has its ring");
        // One pad of 80 um south and north, three west and east
        assert_eq!(design.die, (0, 0, 720_000, 880_000));
        assert_eq!(ring.inside, (320_000, 320_000, 400_000, 560_000));
        // The rows are the core's only, in the middle of the inside
        let core = design.core();
        assert!(core.0 > 320_000 && core.1 > 320_000 && core.2 < 400_000 && core.3 < 560_000);
        // (to the site: the slack's half is cut down to whole sites)
        assert!((core.0 - 320_000 - (400_000 - core.2)).abs() < 2 * 460);
        assert!(design.rows.iter().all(|row| row.name.starts_with("ROW_")));
        // ... and on the grid the tracks are laid from the chip's
        // corner, so that the cells' pins lie on tracks as without a ring
        assert!(design
            .rows
            .iter()
            .all(|row| row.x % row.step == 0 && row.y % row.height == 0));
        // No cell of the ring is a component of the design
        assert_eq!(design.components.len(), 9);
        // The tracks reach over the whole chip
        assert!(design
            .tracks
            .iter()
            .all(|t| t.start + (t.count - 1) * t.step > if t.at_x { 710_000 } else { 870_000 }));

        // An input port lies on its pad's `p2c`, an output on `c2p`: the
        // pin's metal on the second layer as the turned pad has it
        assert_eq!(ring.ports.len(), 6);
        for seat in &ring.ports {
            let pad = &ring.cells[seat.cell];
            let pin = &design.pins[seat.port];
            assert!(pin.placed);
            assert_eq!(pin.layer, "met2");
            assert_eq!(seat.bond_pin, "pad");
            let (x0, y0, x1, y1) = (
                pin.x + pin.shape.0,
                pin.y + pin.shape.1,
                pin.x + pin.shape.2,
                pin.y + pin.shape.3,
            );
            if pin.is_input {
                assert_eq!(seat.core_pin, "p2c");
                assert_eq!(pad.orient, Orient::FW);
                // West: the pad's depth runs along x from the chip's edge
                assert_eq!((x0, x1), (140_000 + 157_810, 320_000));
                assert_eq!((y0 - pad.y, y1 - pad.y), (39_830, 40_120));
            } else {
                assert_eq!(seat.core_pin, "c2p");
                assert_eq!(pad.orient, Orient::W);
                assert_eq!((x0, x1), (400_000, 400_000 + 13_000));
                assert_eq!((y0 - pad.y, y1 - pad.y), (38_145, 41_855));
            }
        }
        // in[0] is the first pad from the bottom
        let seat = ring
            .ports
            .iter()
            .find(|seat| design.pins[seat.port].name == "in[0]")
            .expect("in[0] has its pad");
        let first = &ring.cells[seat.cell];
        let low = ring.pads[3].iter().map(|&i| ring.cells[i].y).min();
        assert_eq!(Some(first.y), low);
    }

    #[test]
    fn a_bond_pad_is_set_on_every_pad_and_carries_the_chips_pin() {
        use super::super::def::write_def;
        use super::super::floorplan::{floorplan, FloorplanOptions};
        use super::super::tests::mesh;
        let lef = chip_lef();
        let with_bonds = |x_um: f64, y_um: f64| FloorplanOptions {
            pads: Some(PadRingOptions {
                bond_pad: Some(BondSpec {
                    cell: "demo_io__bond".into(),
                    x_um,
                    y_um,
                }),
                ..mesh_pads(3)
            }),
            ..Default::default()
        };
        let design = floorplan(&mesh(3), &lef, &with_bonds(5.0, -70.0)).expect("a floorplan");
        let ring = design.ring.as_ref().expect("the design has its ring");
        // The chip is 720 by 880 um, its pads 140 um in from the edge:
        // each has a bond pad of 70 um on its bond edge, 5 um from the
        // pad's side, turned with it
        assert_eq!(ring.bonds.len(), 8);
        let lies = |pad: &str| {
            let bond = ring
                .cells
                .iter()
                .find(|c| c.name == format!("IO_BOND_{pad}"))
                .unwrap_or_else(|| panic!("{pad} has no bond pad"));
            (bond.covers(), bond.orient)
        };
        assert_eq!(
            lies("u_vdd"),
            ((325_000, 70_000, 395_000, 140_000), Orient::N)
        );
        assert_eq!(
            lies("u_vss"),
            ((325_000, 740_000, 395_000, 810_000), Orient::FS)
        );
        assert_eq!(
            lies("u_in_0"),
            ((70_000, 325_000, 140_000, 395_000), Orient::FW)
        );
        assert_eq!(
            lies("u_in_2"),
            ((70_000, 485_000, 140_000, 555_000), Orient::FW)
        );
        assert_eq!(
            lies("u_out_1"),
            ((580_000, 405_000, 650_000, 475_000), Orient::W)
        );
        // Each on the pin of its pad that its metal meets: a port's pad
        // on the pin that leaves the chip, a supply pad on its supply
        for bond in &ring.bonds {
            let pad = &ring.cells[bond.pad];
            let on = match pad.cell.as_str() {
                "demo_io__vdd" => "vdd",
                "demo_io__vss" => "vss",
                _ => "pad",
            };
            assert_eq!(
                (bond.pin.as_str(), bond.on.as_str()),
                ("pad", on),
                "{}",
                pad.name
            );
        }
        // The chip's pin of a port is the bond pad's metal
        for seat in &ring.ports {
            let bond = ring
                .bonds
                .iter()
                .find(|bond| bond.pad == seat.cell)
                .unwrap();
            let (layer, metal) = seat.bond.clone().expect("the port leaves the chip");
            assert_eq!(layer, "met3");
            assert_eq!(metal, ring.cells[bond.cell].covers());
        }
        // The DEF has the bond pads as cells, on their pads' nets
        let def = write_def(&design);
        for line in [
            "- IO_BOND_u_in_0 demo_io__bond + SOURCE DIST + FIXED ( 70000 325000 ) FW ;",
            "- in_PAD[0] ( PIN in_PAD[0] ) ( u_in_0 pad ) ( IO_BOND_u_in_0 pad ) + USE SIGNAL ;",
            "- VDD ( * vdd ) ( IO_BOND_u_vdd pad ) + USE POWER ;",
            "- VSS ( * vss ) ( IO_BOND_u_vss pad ) + USE GROUND ;",
        ] {
            assert!(def.contains(line), "the DEF lacks `{line}`:\n{def}");
        }

        // A bond pad that would lie beyond the chip's edge, or on no
        // pin of its pad, is refused
        let message = |x_um: f64, y_um: f64| {
            floorplan(&mesh(3), &lef, &with_bonds(x_um, y_um))
                .expect_err("no such ring")
                .to_string()
        };
        assert!(message(5.0, -150.0).contains("would lie outside the chip"));
        assert!(message(5.0, -80.0).contains("must lie on one pin of `demo_io__"));
    }

    #[test]
    fn a_port_without_a_pad_or_a_pad_of_an_unknown_kind_is_refused() {
        use super::super::floorplan::{floorplan, FloorplanOptions};
        use super::super::tests::mesh;
        let lef = chip_lef();
        let said = |pads: PadRingOptions| {
            let options = FloorplanOptions {
                pads: Some(pads),
                ..Default::default()
            };
            floorplan(&mesh(3), &lef, &options).unwrap_err().to_string()
        };
        let mut missing = mesh_pads(3);
        missing.east.pop();
        let message = said(missing);
        assert!(
            message.contains("1 of the design's ports have no pad"),
            "{message}"
        );
        assert!(message.contains("out[2]"), "{message}");

        let mut unknown = mesh_pads(3);
        unknown.west[0].port = Some("clk".into());
        let message = said(unknown);
        assert!(
            message.contains("a port `clk` the design does not have"),
            "{message}"
        );

        let mut twice = mesh_pads(3);
        twice.west[1].port = Some("in[0]".into());
        let message = said(twice);
        assert!(message.contains("both for the port `in[0]`"), "{message}");

        // A pad with a pin each way and an enable: not a kind supported
        let mut both = mesh_pads(3);
        both.east[0].cell = "demo_io__inout".into();
        let message = said(both);
        assert!(
            message.contains("has 2 pins that could be the core's side"),
            "{message}"
        );
        // unless its pin is named
        let mut named = mesh_pads(3);
        named.west[0].cell = "demo_io__inout".into();
        named.west[0].pin = Some("p2c".into());
        let options = FloorplanOptions {
            pads: Some(named),
            ..Default::default()
        };
        let design = floorplan(&mesh(3), &lef, &options).expect("a floorplan");
        let ring = design.ring.as_ref().expect("a ring");
        let seat = ring
            .ports
            .iter()
            .find(|seat| design.pins[seat.port].name == "in[0]")
            .expect("in[0] has its pad");
        assert_eq!(seat.core_pin, "p2c");
        assert_eq!(seat.bond_pin, "pad");
    }

    #[test]
    fn a_sheet_over_a_pin_is_the_pins_round_it() {
        // A pin at the sheet's upper edge, as a pad's core pin is
        let sheet = (0, 0, 800, 1800);
        let pin = (398, 1578, 401, 1800);
        let (rest, with_pin) = sheet_round_pins(sheet, &[pin], 6);
        assert_eq!(with_pin, [(392, 1572, 407, 1800)]);
        assert_eq!(
            rest,
            [
                (0, 0, 800, 1572),
                (0, 1572, 392, 1800),
                (407, 1572, 800, 1800)
            ]
        );
        let area =
            |boxes: &[Bounds]| -> i64 { boxes.iter().map(|b| (b.2 - b.0) * (b.3 - b.1)).sum() };
        assert_eq!(area(&rest) + area(&with_pin), 800 * 1800);
        // A pin clear of the sheet leaves it whole
        let (rest, with_pin) = sheet_round_pins(sheet, &[(398, 1900, 401, 2000)], 6);
        assert_eq!((rest, with_pin), (vec![sheet], vec![]));
        // Two pins, the second in a piece the first left
        let (rest, with_pins) = sheet_round_pins(sheet, &[pin, (100, 1700, 110, 1800)], 6);
        assert_eq!(with_pins.len(), 2);
        assert_eq!(area(&rest) + area(&with_pins), 800 * 1800);
        assert!(rest.iter().all(|piece| with_pins.iter().all(|hole| {
            hole.0 >= piece.2 || hole.2 <= piece.0 || hole.1 >= piece.3 || hole.3 <= piece.1
        })));
    }

    #[test]
    fn a_pad_rings_description_reads() {
        let text = "\
# The demo ring
site          demo_io
corner_site   demo_io_corner
corner        demo_io__corner
fillers       demo_io__fill_20 demo_io__fill_5 demo_io__fill_1
edge_spacing  140   # to the chip's edge
core_supply   vdd vss
bond_pad      demo_io__bond 5 -70

south
  u_clk  demo_io__in   clk
  u_vdd  demo_io__vdd
east
  u_q0   demo_io__out  q[0]
north
west
  u_d    demo_io__inout d p2c
";
        let read = PadRingOptions::read_text(text, "ring.pads").expect("it reads");
        assert_eq!(read.site, "demo_io");
        assert_eq!(read.corner_site, "demo_io_corner");
        assert_eq!(read.corner, "demo_io__corner");
        assert_eq!(read.fillers.len(), 3);
        assert_eq!(read.edge_spacing_um, 140.0);
        assert_eq!(read.core_power_pin.as_deref(), Some("vdd"));
        assert_eq!(read.core_ground_pin.as_deref(), Some("vss"));
        assert_eq!(
            read.bond_pad,
            Some(BondSpec {
                cell: "demo_io__bond".into(),
                x_um: 5.0,
                y_um: -70.0
            })
        );
        let pad = |name: &str, cell: &str, port: Option<&str>, pin: Option<&str>| PadSpec {
            name: name.into(),
            cell: cell.into(),
            port: port.map(Into::into),
            pin: pin.map(Into::into),
        };
        assert_eq!(
            read.south,
            [
                pad("u_clk", "demo_io__in", Some("clk"), None),
                pad("u_vdd", "demo_io__vdd", None, None)
            ]
        );
        assert_eq!(read.east, [pad("u_q0", "demo_io__out", Some("q[0]"), None)]);
        assert!(read.north.is_empty());
        assert_eq!(
            read.west,
            [pad("u_d", "demo_io__inout", Some("d"), Some("p2c"))]
        );

        let said = |text: &str| {
            PadRingOptions::read_text(text, "ring.pads")
                .unwrap_err()
                .to_string()
        };
        assert_eq!(
            said("site a\n  u_clk pad clk\n"),
            "ring.pads:2: a pad before any side (`south`, `east`, `north`, `west`)"
        );
        assert_eq!(
            said("site a\nsite b\n"),
            "ring.pads:2: `site` is given twice"
        );
        assert_eq!(
            said("edge_spacing wide\n"),
            "ring.pads:1: `wide` is not a length in microns"
        );
        assert_eq!(
            said("core_supply vdd\n"),
            "ring.pads:1: `core_supply` does not take what follows it"
        );
        assert_eq!(
            said("sites a\n"),
            "ring.pads:1: `sites` is no word of a pad ring's description"
        );
        assert!(said("south\n  u_clk\n").contains("a pad is an instance name, a cell"));
        assert_eq!(
            said("site a\ncorner_site b\n"),
            "ring.pads: no `corner` is given"
        );
    }

    #[test]
    fn a_turned_cells_metal_lies_where_the_gds_puts_it() {
        // A cell 80 by 180 with a mark near its lower left corner: where
        // the mark lies in each orientation, by the rule the GDS writer
        // follows (rotation about the origin, then the shift that puts
        // the turned cell's lower left corner on the placement point)
        let (w, h) = (80, 180);
        let mark = (5, 0, 75, 3);
        let by_rotation = |mirror: bool, angle: i32, dx: i64, dy: i64| {
            let turn = |(x, y): (i64, i64)| {
                let y = if mirror { -y } else { y };
                let (x, y) = match angle {
                    0 => (x, y),
                    90 => (-y, x),
                    180 => (-x, -y),
                    _ => (y, -x),
                };
                (x + dx, y + dy)
            };
            let (a, b) = (turn((mark.0, mark.1)), turn((mark.2, mark.3)));
            (a.0.min(b.0), a.1.min(b.1), a.0.max(b.0), a.1.max(b.1))
        };
        for (orient, mirror, angle, dx, dy) in [
            (Orient::N, false, 0, 0, 0),
            (Orient::S, false, 180, w, h),
            (Orient::W, false, 90, h, 0),
            (Orient::E, false, 270, 0, w),
            (Orient::FN, true, 180, w, 0),
            (Orient::FS, true, 0, 0, h),
            (Orient::FW, true, 90, 0, 0),
            (Orient::FE, true, 270, h, w),
        ] {
            assert_eq!(
                orient.turned((w, h), mark),
                by_rotation(mirror, angle, dx, dy),
                "{}",
                orient.name()
            );
        }
        // A pad on the west side has its bond edge on the chip's edge
        assert_eq!(Orient::FW.turned((w, h), mark), (0, 5, 3, 75));
        // and one on the east side at the other end
        assert_eq!(Orient::W.turned((w, h), mark), (177, 5, 180, 75));
    }

    #[test]
    fn a_side_with_more_pads_than_the_inside_is_long_makes_the_chip_larger() {
        let lef = lef();
        let ring = ring(&lef, &options([6, 0, 1, 1]), (100_000, 100_500)).expect("a ring");
        // Six pads of 80 um take 480; the other way 100.5 um is 101 sites
        assert_eq!(ring.die, (0, 0, 640_000 + 480_000, 640_000 + 101_000));
        let south: Vec<i64> = ring.pads[0].iter().map(|&i| ring.cells[i].x).collect();
        assert_eq!(
            south,
            [320_000, 400_000, 480_000, 560_000, 640_000, 720_000]
        );
        // A side without pads is fillers from corner to corner
        assert!(ring.pads[1].is_empty());
        let east: i64 = ring
            .cells
            .iter()
            .filter(|c| c.name.starts_with("IO_FILL_EAST"))
            .map(|c| c.width)
            .sum();
        assert_eq!(east, 101_000);
    }

    #[test]
    fn what_does_not_fit_the_pad_site_is_refused() {
        let lef = lef();
        let mut unknown = options([1, 1, 1, 1]);
        unknown.south[0].cell = "pad_out".into();
        let said = ring(&lef, &unknown, (0, 0)).unwrap_err().to_string();
        assert!(said.contains("no pad cell `pad_out`"), "{said}");

        let mut twice = options([2, 1, 1, 1]);
        twice.south[1].name = "s0".into();
        let said = ring(&lef, &twice, (0, 0)).unwrap_err().to_string();
        assert!(said.contains("names `s0` twice"), "{said}");

        // Without the 1 um filler a gap of 67 um cannot be closed
        let mut coarse = options([2, 2, 2, 2]);
        coarse.fillers = vec!["fill50".into(), "fill10".into()];
        let said = ring(&lef, &coarse, (360_000, 360_000))
            .unwrap_err()
            .to_string();
        assert!(
            said.contains("no pad filler closes a gap of 7 um"),
            "{said}"
        );

        let mut site = options([1, 1, 1, 1]);
        site.site = "pads".into();
        let said = ring(&lef, &site, (0, 0)).unwrap_err().to_string();
        assert!(said.contains("no pad site `pads`"), "{said}");
    }
}
