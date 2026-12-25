//! Writing the routed design as GDSII, the format a chip is handed to
//! the foundry in
//!
//! The cells are the PDK's own: their structures are copied, byte for
//! byte, out of the GDS files the PDK ships for its library
//! ([`Cells::read`]). What Skalp adds is the top structure: a reference
//! to its cell for every component, the nets' wires and vias, the power
//! grid, the pins with their names, and the die's outline
//! ([`write_gds`]).
//!
//! Which GDS layer a LEF layer's shapes go on is the PDK's to say, and
//! it says it in a stream-out layer map ([`LayerMap`]): the table its
//! own flows read (`KLAYOUT_DEF_LAYER_MAP` in a LibreLane PDK
//! configuration), with a line for each layer and kind of shape:
//!
//! ```text
//! Metal1   NET,SPNET,PIN,LEFPIN,VIA   8    0
//! Metal1   PIN,LEFPIN                 8    2
//! NAME     Metal1/PIN                 8    25
//! Via1     VIA                        19   0
//! DIEAREA  ALL                        189  4
//! ```
//!
//! The file holds what the PDK's own stream-out holds when the layers
//! are laid over each other: wires and vias are written as plain
//! rectangles in the top structure, as Magic writes them (KLayout keeps
//! a structure for each via and paths for the wires).

use super::design::{Component, Design, Orient};
use super::lef::Lef;
use super::wiring::Wired;
use super::{AsicError, Result};
use crate::collections::{HashMap, HashSet, HashSetExt};

/// A rectangle in the design's units: x0, y0, x1, y1
type Shape = (i64, i64, i64, i64);

const HEADER: u16 = 0x0002;
const BGNLIB: u16 = 0x0102;
const LIBNAME: u16 = 0x0206;
const UNITS: u16 = 0x0305;
const ENDLIB: u16 = 0x0400;
const BGNSTR: u16 = 0x0502;
const STRNAME: u16 = 0x0606;
const ENDSTR: u16 = 0x0700;
const BOUNDARY: u16 = 0x0800;
const SREF: u16 = 0x0A00;
const TEXT: u16 = 0x0C00;
const LAYER: u16 = 0x0D02;
const DATATYPE: u16 = 0x0E02;
const XY: u16 = 0x1003;
const ENDEL: u16 = 0x1100;
const SNAME: u16 = 0x1206;
const TEXTTYPE: u16 = 0x1602;
const PRESENTATION: u16 = 0x1701;
const STRING: u16 = 0x1906;
const STRANS: u16 = 0x1A01;
const ANGLE: u16 = 0x1C05;

/// What a shape is, as a stream-out layer map tells shapes apart
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum Kind {
    /// A wire of a signal net
    Net,
    /// A wire of the power grid
    SpecialNet,
    /// Metal or a cut of a via
    Via,
    /// The metal of a pin of the design
    Pin,
    /// The name of a pin of the design, as text on its metal
    PinName,
    /// Fill
    Fill,
}

impl Kind {
    fn word(self) -> &'static str {
        match self {
            Kind::Net => "NET",
            Kind::SpecialNet => "SPNET",
            Kind::Via => "VIA",
            Kind::Pin => "PIN",
            Kind::PinName => "NAME",
            Kind::Fill => "FILL",
        }
    }

    fn what(self) -> &'static str {
        match self {
            Kind::Net => "the wires of signal nets",
            Kind::SpecialNet => "the wires of the power grid",
            Kind::Via => "the shapes of vias",
            Kind::Pin => "the metal of pins",
            Kind::PinName => "the names of pins",
            Kind::Fill => "fill",
        }
    }
}

/// A GDS layer: its number and its datatype
pub type GdsLayer = (i16, i16);

/// A PDK's stream-out layer map: the GDS layers the shapes of each LEF
/// layer go on, by kind of shape. A kind may go on several.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct LayerMap {
    layers: HashMap<(String, Kind), Vec<GdsLayer>>,
    /// Where the die's outline goes (`DIEAREA`), if anywhere
    pub die: Vec<GdsLayer>,
}

impl LayerMap {
    /// Read a layer map. `file` names the text in errors.
    pub fn read(text: &str, file: &str) -> Result<Self> {
        let mut map = LayerMap::default();
        for (index, line) in text.lines().enumerate() {
            let line = line.split('#').next().unwrap_or("");
            let words: Vec<&str> = line.split_whitespace().collect();
            if words.is_empty() {
                continue;
            }
            let error = |message: String| AsicError::Parse {
                file: file.to_string(),
                line: index + 1,
                message,
            };
            let [name, kinds, layer, datatype] = words[..] else {
                return Err(error(format!(
                    "a line of a layer map has four words (a layer, the kinds of shape, a GDS \
                     layer and a datatype); this one has {}",
                    words.len()
                )));
            };
            let number = |word: &str, what: &str| {
                word.parse::<i16>()
                    .ok()
                    .filter(|n| *n >= 0)
                    .ok_or_else(|| error(format!("`{word}` is not a GDS {what}")))
            };
            let to = (number(layer, "layer")?, number(datatype, "datatype")?);
            if name == "DIEAREA" {
                map.die.push(to);
                continue;
            }
            // `NAME Metal1/PIN 8 25`, `NAME met1/LABEL,met1/LEFPIN 68 5`:
            // text for the pins on a layer (PDKs differ in which of the
            // two words they use for the design's own pins; `LEFPIN` is
            // the pins of the cells)
            if name == "NAME" {
                for (layer, purpose) in kinds.split(',').filter_map(|of| of.split_once('/')) {
                    if matches!(purpose, "PIN" | "LABEL") {
                        map.add(layer, Kind::PinName, to);
                    }
                }
                continue;
            }
            for kind in kinds.split(',') {
                let kinds: &[Kind] = match kind {
                    "NET" => &[Kind::Net],
                    "SPNET" => &[Kind::SpecialNet],
                    "VIA" => &[Kind::Via],
                    "PIN" => &[Kind::Pin],
                    "FILL" => &[Kind::Fill],
                    "ALL" => &[
                        Kind::Net,
                        Kind::SpecialNet,
                        Kind::Via,
                        Kind::Pin,
                        Kind::Fill,
                    ],
                    // Kinds of shape Skalp does not write: the cells'
                    // own pins and obstructions (their GDS has them),
                    // blockages, and what other tools add
                    _ => &[],
                };
                for kind in kinds {
                    map.add(name, *kind, to);
                }
            }
        }
        Ok(map)
    }

    fn add(&mut self, layer: &str, kind: Kind, to: GdsLayer) {
        let layers = self.layers.entry((layer.to_string(), kind)).or_default();
        if !layers.contains(&to) {
            layers.push(to);
        }
    }

    /// The GDS layers shapes of `kind` on `layer` go on: none if the map
    /// has no line for them
    pub fn of(&self, layer: &str, kind: Kind) -> &[GdsLayer] {
        self.layers
            .get(&(layer.to_string(), kind))
            .map_or(&[], Vec::as_slice)
    }
}

/// The structures of the PDK's cell GDS files, as they stand there
#[derive(Debug, Clone, Default)]
pub struct Cells {
    /// Database units in a user unit, and a database unit in metres, as
    /// the files give them (their eight bytes each)
    units: Option<[u8; 16]>,
    /// A database unit in metres
    unit_m: f64,
    /// By name: the structure's records from `BGNSTR` to `ENDSTR`, and
    /// the structures it refers to
    structures: HashMap<String, (Vec<u8>, Vec<String>)>,
    /// The names in the order read
    order: Vec<String>,
}

impl Cells {
    /// Add the structures of a GDS file. `file` names it in errors. All
    /// files must be in the same units; of two structures with one name
    /// the first read stands.
    pub fn read(&mut self, bytes: &[u8], file: &str) -> Result<()> {
        let error = |message: String| AsicError::Parse {
            file: file.to_string(),
            line: 0,
            message,
        };
        let mut at = 0;
        // The structure being read: where it began, its name, what it
        // refers to
        let mut open: Option<(usize, Option<String>, Vec<String>)> = None;
        let mut ended = false;
        while at + 4 <= bytes.len() {
            let length = u16::from_be_bytes([bytes[at], bytes[at + 1]]) as usize;
            let kind = u16::from_be_bytes([bytes[at + 2], bytes[at + 3]]);
            if length < 4 || at + length > bytes.len() {
                return Err(error(format!(
                    "this is no GDS file, or it is cut short: the record at byte {at} says it \
                     is {length} bytes long"
                )));
            }
            let data = &bytes[at + 4..at + length];
            match kind {
                UNITS => {
                    let units: [u8; 16] = data.try_into().map_err(|_| {
                        error("the units of a GDS file are two numbers of eight bytes".to_string())
                    })?;
                    let unit_m = real8(&units[8..]);
                    match self.units {
                        None => {
                            self.units = Some(units);
                            self.unit_m = unit_m;
                        }
                        Some(_) if (unit_m / self.unit_m - 1.0).abs() < 1e-9 => {}
                        Some(_) => {
                            return Err(error(format!(
                                "its database unit is {unit_m:e} m, that of the cell files read \
                                 before it {:e} m: cells in different units cannot go into one \
                                 file as they are",
                                self.unit_m
                            )));
                        }
                    }
                }
                BGNSTR => open = Some((at, None, Vec::new())),
                STRNAME => {
                    if let Some((_, name, _)) = &mut open {
                        *name = Some(text(data));
                    }
                }
                SNAME => {
                    if let Some((_, _, refers)) = &mut open {
                        let name = text(data);
                        if !refers.contains(&name) {
                            refers.push(name);
                        }
                    }
                }
                ENDSTR => {
                    let Some((start, Some(name), refers)) = open.take() else {
                        return Err(error(
                            "a structure ends that did not begin, or has no name".to_string(),
                        ));
                    };
                    if !self.structures.contains_key(&name) {
                        self.order.push(name.clone());
                        self.structures
                            .insert(name, (bytes[start..at + length].to_vec(), refers));
                    }
                }
                ENDLIB => {
                    ended = true;
                    break;
                }
                _ => {}
            }
            at += length;
        }
        if !ended || open.is_some() || self.units.is_none() {
            return Err(error(
                "this is no GDS file, or it is cut short: it does not end as a library does"
                    .to_string(),
            ));
        }
        Ok(())
    }

    /// Whether the files have a structure of this name
    pub fn has(&self, name: &str) -> bool {
        self.structures.contains_key(name)
    }

    /// How many structures were read
    pub fn len(&self) -> usize {
        self.order.len()
    }

    pub fn is_empty(&self) -> bool {
        self.order.is_empty()
    }
}

/// What [`write_gds`] wrote
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct GdsReport {
    /// Structures copied from the cell files: the cells in use and what
    /// they refer to
    pub cells: usize,
    /// References to cells in the top structure: one for each component
    pub references: usize,
    /// Rectangles of the top structure's own: wires, vias, pins, the
    /// die
    pub shapes: usize,
    /// Pin names written as text
    pub labels: usize,
    /// Layers with pins whose metal, or whose names, the layer map has
    /// no GDS layer for: those were left out
    pub pins_left_out: Vec<String>,
}

/// The routed design as a GDS library: the cells it uses, copied from
/// `cells`, and a top structure of the design's name with a reference
/// for each component, the wires and vias of `wired`, the power grid,
/// the pins and the die's outline, on the GDS layers `map` gives.
///
/// The file is in the cells' unit, which need not be the design's: a
/// design in half nanometres goes into a file in nanometres when every
/// point of it lies on a whole one.
///
/// It fails, writing nothing, when a cell in use is not in `cells`, when
/// `map` has no GDS layer for a layer that carries wires or vias (such a
/// file would be a chip with metal missing), or when a point of the
/// design is not on the cells' grid.
pub fn write_gds(
    design: &Design,
    wired: &Wired,
    lef: &Lef,
    map: &LayerMap,
    cells: &Cells,
) -> Result<(Vec<u8>, GdsReport)> {
    let Some(units) = cells.units else {
        return Err(AsicError::Design(
            "no cell GDS was read: the cells of the design are the PDK's, and their layout \
             comes from its GDS files"
                .to_string(),
        ));
    };
    // GDS units in one of the design's, as a fraction: `per_micron` of
    // the cells' in `design.dbu` of the design's
    let per_micron = (1e-6 / cells.unit_m).round();
    if (per_micron * cells.unit_m / 1e-6 - 1.0).abs() > 1e-9 || per_micron < 1.0 {
        return Err(AsicError::Design(format!(
            "the cell GDS has a database unit of {:e} m, which is not a whole part of a micron",
            cells.unit_m
        )));
    }
    let common = gcd(per_micron as i64, design.dbu);
    let scale = (per_micron as i64 / common, design.dbu / common);

    // The cells in use, and what they refer to, each once, in the order
    // first met
    let mut copied: Vec<&str> = Vec::new();
    let mut seen: HashSet<&str> = HashSet::new();
    let mut missing: Vec<&str> = Vec::new();
    // (the pad ring's cells are cells of the layout like any other)
    let ring_cells = || design.ring.iter().flat_map(|ring| &ring.cells);
    for component in design.components.iter().chain(ring_cells()) {
        let mut next = vec![component.cell.as_str()];
        while let Some(name) = next.pop() {
            if !seen.insert(name) {
                continue;
            }
            match cells.structures.get_key_value(name) {
                Some((name, (_, refers))) => {
                    copied.push(name);
                    next.extend(refers.iter().map(String::as_str));
                }
                None => missing.push(name),
            }
        }
    }
    if !missing.is_empty() {
        missing.sort_unstable();
        return Err(AsicError::Design(format!(
            "the cell GDS has no layout for {}: {}",
            if missing.len() == 1 {
                "a cell of the design".to_string()
            } else {
                format!("{} cells of the design", missing.len())
            },
            listed(&missing)
        )));
    }
    if seen.contains(design.name.as_str()) {
        return Err(AsicError::Design(format!(
            "the design is named `{}` as a cell of the cell GDS is: its layout cannot go into \
             one file with that cell's",
            design.name
        )));
    }

    let mut top = Top {
        out: Vec::new(),
        scale,
        map,
        shapes: 0,
        labels: 0,
        without: Vec::new(),
        pins_left_out: Vec::new(),
        off_grid: None,
    };

    for layer in &map.die {
        top.rectangle(*layer, design.die);
    }

    // The components
    for component in design.components.iter().chain(ring_cells()) {
        // A cell's layout is drawn round its own point of origin: the
        // lower left corner of its outline as LEF draws it, or as far
        // from it as the LEF's `ORIGIN` says
        let origin = lef.macros.get(&component.cell).map_or((0, 0), |cell| {
            let units = |um: f64| (um * design.dbu as f64).round() as i64;
            (units(cell.origin.0), units(cell.origin.1))
        });
        let (mirrored, angle, at) = reference(component, origin);
        top.record(SREF, &[]);
        top.record(SNAME, &padded(&component.cell));
        if mirrored || angle != 0 {
            top.record(STRANS, &[if mirrored { 0x80 } else { 0 }, 0]);
        }
        if angle != 0 {
            top.record(ANGLE, &to_real8(f64::from(angle)));
        }
        top.points(&[at]);
        top.record(ENDEL, &[]);
    }

    // The power grid
    if let Some(grid) = &design.power {
        for wire in &grid.wires {
            top.shape(&wire.layer, Kind::SpecialNet, wire.shape);
        }
        for join in &grid.joins {
            for (layer, (x0, y0, x1, y1)) in &grid.vias[join.via].shapes {
                let (x, y) = join.at;
                top.shape(layer, Kind::Via, (x + x0, y + y0, x + x1, y + y1));
            }
        }
        for (net, layer, shape) in &grid.pins {
            top.pin(layer, *shape, &grid.nets[*net].name);
        }
    }

    // The nets' wires
    for wiring in wired.nets.iter().flatten() {
        for segment in &wiring.segments {
            // A piece of wire is drawn half its width around its middle
            // line, beyond its ends as beside it
            let half = design.to_dbu(lef.layers[segment.layer].width) / 2;
            let (a, b) = (segment.from, segment.to);
            top.shape(
                wired.layer_name(segment.layer),
                Kind::Net,
                (
                    a.0.min(b.0) - half,
                    a.1.min(b.1) - half,
                    a.0.max(b.0) + half,
                    a.1.max(b.1) + half,
                ),
            );
        }
        for via in &wiring.vias {
            let name = &wired.vias[via.via];
            let Some(defined) = lef.vias.get(name) else {
                return Err(AsicError::Design(format!(
                    "the wires use the via `{name}`, which the LEF given does not define"
                )));
            };
            let (x, y) = via.at;
            for (layer, r) in &defined.shapes {
                top.shape(
                    layer,
                    Kind::Via,
                    (
                        x + design.to_dbu(r.x0),
                        y + design.to_dbu(r.y0),
                        x + design.to_dbu(r.x1),
                        y + design.to_dbu(r.y1),
                    ),
                );
            }
        }
        for (layer, patch) in &wiring.patches {
            top.shape(wired.layer_name(*layer), Kind::Net, *patch);
        }
    }

    // The design's pins
    for (index, pin) in design.pins.iter().enumerate() {
        // A port on a pad: the chip's pin is the pad's bond pin, under
        // its name outside; the port's own metal is the pad's
        let seat = design
            .ring
            .iter()
            .flat_map(|ring| &ring.ports)
            .find(|seat| seat.port == index);
        if let Some(seat) = seat {
            if let Some((layer, lies)) = &seat.bond {
                top.pin(layer, *lies, &super::pads::bond_name(&pin.name));
            }
            continue;
        }
        if !pin.placed {
            continue;
        }
        let (x0, y0, x1, y1) = pin.shape;
        top.pin(
            &pin.layer,
            (pin.x + x0, pin.y + y0, pin.x + x1, pin.y + y1),
            &pin.name,
        );
    }

    if !top.without.is_empty() {
        top.without.sort();
        let lines: Vec<String> = top
            .without
            .iter()
            .map(|(layer, kind)| format!("{} on {layer} (`{layer} {}`)", kind.what(), kind.word()))
            .collect();
        return Err(AsicError::Design(format!(
            "the layer map has no GDS layer for {}: the design has such shapes, and a layout \
             without them would not be the design's",
            lines.join(", ")
        )));
    }

    if let Some((x, y)) = top.off_grid {
        return Err(AsicError::Design(format!(
            "the cell GDS has a database unit of {:e} m, and the design, in units of 1/{} \
             micron, has a point that is not a whole number of those: ({x} {y})",
            cells.unit_m, design.dbu
        )));
    }

    let mut out = Vec::new();
    record(&mut out, HEADER, &600i16.to_be_bytes());
    // No time of writing: the same design gives the same file
    let date: Vec<u8> = [1970i16, 1, 1, 0, 0, 0]
        .iter()
        .cycle()
        .take(12)
        .flat_map(|n| n.to_be_bytes())
        .collect();
    record(&mut out, BGNLIB, &date);
    record(&mut out, LIBNAME, &padded(&design.name));
    record(&mut out, UNITS, &units);
    for name in &copied {
        out.extend_from_slice(&cells.structures[*name].0);
    }
    record(&mut out, BGNSTR, &date);
    record(&mut out, STRNAME, &padded(&design.name));
    out.extend_from_slice(&top.out);
    record(&mut out, ENDSTR, &[]);
    record(&mut out, ENDLIB, &[]);
    top.pins_left_out.sort();
    Ok((
        out,
        GdsReport {
            cells: copied.len(),
            references: design.components.len() + ring_cells().count(),
            shapes: top.shapes,
            labels: top.labels,
            pins_left_out: top.pins_left_out,
        },
    ))
}

/// The top structure as it is written
struct Top<'a> {
    out: Vec<u8>,
    /// GDS units in one of the design's: so many in so many
    scale: (i64, i64),
    map: &'a LayerMap,
    shapes: usize,
    labels: usize,
    /// Layers and kinds of shape the map has no GDS layer for, of those
    /// that must have one
    without: Vec<(String, Kind)>,
    pins_left_out: Vec<String>,
    /// A point of the design that is not on the file's grid, if any
    off_grid: Option<(i64, i64)>,
}

impl Top<'_> {
    fn record(&mut self, kind: u16, data: &[u8]) {
        record(&mut self.out, kind, data);
    }

    fn points(&mut self, points: &[(i64, i64)]) {
        let mut data = Vec::with_capacity(points.len() * 8);
        let (times, over) = self.scale;
        for (x, y) in points {
            if (x * times % over != 0 || y * times % over != 0) && self.off_grid.is_none() {
                self.off_grid = Some((*x, *y));
            }
            // A chip of two metres a side is beyond what the format
            // counts to; so is one beyond what is made
            data.extend_from_slice(&((x * times / over) as i32).to_be_bytes());
            data.extend_from_slice(&((y * times / over) as i32).to_be_bytes());
        }
        self.record(XY, &data);
    }

    fn rectangle(&mut self, (layer, datatype): GdsLayer, (x0, y0, x1, y1): Shape) {
        self.record(BOUNDARY, &[]);
        self.record(LAYER, &layer.to_be_bytes());
        self.record(DATATYPE, &datatype.to_be_bytes());
        self.points(&[(x0, y0), (x0, y1), (x1, y1), (x1, y0), (x0, y0)]);
        self.record(ENDEL, &[]);
        self.shapes += 1;
    }

    /// A shape of wires or vias: on every GDS layer the map gives its
    /// kind, and noted if it gives none
    fn shape(&mut self, layer: &str, kind: Kind, shape: Shape) {
        let map = self.map;
        let to = map.of(layer, kind);
        if to.is_empty() {
            let entry = (layer.to_string(), kind);
            if !self.without.contains(&entry) {
                self.without.push(entry);
            }
        }
        for to in to {
            self.rectangle(*to, shape);
        }
    }

    /// A pin of the design: its metal as a pin's, and its name on it
    fn pin(&mut self, layer: &str, shape: Shape, name: &str) {
        let map = self.map;
        let (metal, names) = (map.of(layer, Kind::Pin), map.of(layer, Kind::PinName));
        if (metal.is_empty() || names.is_empty())
            && !self.pins_left_out.iter().any(|left| left == layer)
        {
            self.pins_left_out.push(layer.to_string());
        }
        for to in metal {
            self.rectangle(*to, shape);
        }
        let middle = ((shape.0 + shape.2) / 2, (shape.1 + shape.3) / 2);
        for (layer, texttype) in names {
            self.record(TEXT, &[]);
            self.record(LAYER, &layer.to_be_bytes());
            self.record(TEXTTYPE, &texttype.to_be_bytes());
            // Set about its middle
            self.record(PRESENTATION, &[0, 0b0101]);
            self.points(&[middle]);
            self.record(STRING, &padded(name));
            self.record(ENDEL, &[]);
            self.labels += 1;
        }
    }
}

fn gcd(a: i64, b: i64) -> i64 {
    if b == 0 {
        a
    } else {
        gcd(b, a % b)
    }
}

fn record(out: &mut Vec<u8>, kind: u16, data: &[u8]) {
    out.extend_from_slice(&((data.len() + 4) as u16).to_be_bytes());
    out.extend_from_slice(&kind.to_be_bytes());
    out.extend_from_slice(data);
}

/// A name as a record holds it: of an even number of bytes
fn padded(name: &str) -> Vec<u8> {
    let mut bytes = name.as_bytes().to_vec();
    if bytes.len() % 2 == 1 {
        bytes.push(0);
    }
    bytes
}

/// The text of a record, without the byte that fills it to an even
/// length
fn text(data: &[u8]) -> String {
    let end = data.iter().position(|b| *b == 0).unwrap_or(data.len());
    String::from_utf8_lossy(&data[..end]).into_owned()
}

fn listed(names: &[&str]) -> String {
    const MOST: usize = 8;
    let mut out = names
        .iter()
        .take(MOST)
        .map(|name| format!("`{name}`"))
        .collect::<Vec<_>>()
        .join(", ");
    if names.len() > MOST {
        out.push_str(&format!(" and {} more", names.len() - MOST));
    }
    out
}

/// A number as GDS writes one: a sign, an exponent of 16 above 64 and
/// seven bytes of fraction
fn to_real8(value: f64) -> [u8; 8] {
    if value == 0.0 {
        return [0; 8];
    }
    let (sign, mut rest) = if value < 0.0 {
        (0x80u8, -value)
    } else {
        (0, value)
    };
    let mut exponent = 64i32;
    while rest >= 1.0 {
        rest /= 16.0;
        exponent += 1;
    }
    while rest < 1.0 / 16.0 {
        rest *= 16.0;
        exponent -= 1;
    }
    let fraction = (rest * 2f64.powi(56)).round() as u64;
    let mut out = fraction.to_be_bytes();
    out[0] = sign | exponent as u8;
    out
}

fn real8(bytes: &[u8]) -> f64 {
    let mut fraction = [0u8; 8];
    fraction[1..].copy_from_slice(&bytes[1..8]);
    let value = u64::from_be_bytes(fraction) as f64 / 2f64.powi(56)
        * 16f64.powi(i32::from(bytes[0] & 0x7f) - 64);
    if bytes[0] & 0x80 != 0 {
        -value
    } else {
        value
    }
}

/// How a placed cell is referred to: mirrored about its x axis or not,
/// then turned by the angle (degrees, counterclockwise), then its point
/// of origin put at the point given. `origin` is where that point lies
/// in the cell from its outline's lower left corner.
fn reference(component: &Component, origin: (i64, i64)) -> (bool, i32, (i64, i64)) {
    let (mirrored, angle) = match component.orient {
        Orient::N => (false, 0),
        Orient::S => (false, 180),
        Orient::W => (false, 90),
        Orient::E => (false, 270),
        Orient::FN => (true, 180),
        Orient::FS => (true, 0),
        Orient::FW => (true, 90),
        Orient::FE => (true, 270),
    };
    // The point of origin goes where the cell's placement takes it
    let (x, y, ..) = component.placed((origin.0, origin.1, origin.0, origin.1));
    (mirrored, angle, (x, y))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_cell_drawn_round_a_point_off_its_corner_is_referred_to_by_that_point() {
        // A cell 70 by 50 whose layout is drawn round a point 20 right
        // of and 15 above its corner, with a mark in it. In every
        // orientation the mark as GDS places it (mirror, turn, shift)
        // lies where the placement puts that metal
        let origin = (20, 15);
        let mark = (30, 5, 64, 12);
        for orient in [
            Orient::N,
            Orient::S,
            Orient::W,
            Orient::E,
            Orient::FN,
            Orient::FS,
            Orient::FW,
            Orient::FE,
        ] {
            let component = Component {
                name: "u".into(),
                cell: "cell".into(),
                x: 1000,
                y: 2000,
                orient,
                status: crate::asic::design::Status::Fixed,
                width: 70,
                height: 50,
                physical_only: true,
            };
            let (mirrored, angle, at) = reference(&component, origin);
            let drawn = |(x, y): (i64, i64)| {
                // In the cell's layout the mark lies from the origin
                let (x, y) = (x - origin.0, y - origin.1);
                let y = if mirrored { -y } else { y };
                let (x, y) = match angle {
                    0 => (x, y),
                    90 => (-y, x),
                    180 => (-x, -y),
                    _ => (y, -x),
                };
                (x + at.0, y + at.1)
            };
            let (a, b) = (drawn((mark.0, mark.1)), drawn((mark.2, mark.3)));
            assert_eq!(
                (a.0.min(b.0), a.1.min(b.1), a.0.max(b.0), a.1.max(b.1)),
                component.placed(mark),
                "{}",
                orient.name()
            );
            // With the origin on the corner the point is the one the
            // turned outline's corner asks
            let (.., corner) = reference(&component, (0, 0));
            let shift = match orient {
                Orient::N | Orient::FW => (0, 0),
                Orient::S => (70, 50),
                Orient::W => (50, 0),
                Orient::E => (0, 70),
                Orient::FN => (70, 0),
                Orient::FS => (0, 50),
                Orient::FE => (50, 70),
            };
            assert_eq!(corner, (1000 + shift.0, 2000 + shift.1));
        }
    }

    #[test]
    fn numbers_are_written_as_gds_reads_them() {
        // The units every GDS file of a PDK in nanometres begins with
        assert_eq!(
            to_real8(1e-3),
            [0x3e, 0x41, 0x89, 0x37, 0x4b, 0xc6, 0xa7, 0xf0]
        );
        assert_eq!(
            to_real8(1e-9),
            [0x39, 0x44, 0xb8, 0x2f, 0xa0, 0x9b, 0x5a, 0x54]
        );
        for value in [1e-9, 1e-3, 90.0, 180.0, 270.0, -2.5, 0.0] {
            let back = real8(&to_real8(value));
            assert!((back - value).abs() <= value.abs() * 1e-15, "{value}");
        }
    }

    #[test]
    fn a_layer_map_says_where_each_kind_of_shape_goes() {
        let map = LayerMap::read(
            "# a comment\n\
             Metal1  NET,SPNET,PIN,LEFPIN,VIA  8 0\n\
             Metal1  PIN,LEFPIN  8 2   # the pin's own\n\
             Metal1  LEFOBS  8 4\n\
             NAME    Metal1/PIN  8 25\n\
             NAME    met1/LABEL,met1/LEFPIN  68 5\n\
             Via1    VIA  19 0\n\
             OVERLAP ALL  63 0\n\
             DIEAREA ALL  189 4\n",
            "pdk.map",
        )
        .unwrap();
        assert_eq!(map.of("Metal1", Kind::Net), [(8, 0)]);
        assert_eq!(map.of("Metal1", Kind::Pin), [(8, 0), (8, 2)]);
        assert_eq!(map.of("Metal1", Kind::PinName), [(8, 25)]);
        assert_eq!(map.of("met1", Kind::PinName), [(68, 5)]);
        assert_eq!(map.of("Metal1", Kind::Fill), []);
        assert_eq!(map.of("Via1", Kind::Via), [(19, 0)]);
        assert_eq!(map.of("Via1", Kind::Net), []);
        assert_eq!(map.of("OVERLAP", Kind::SpecialNet), [(63, 0)]);
        assert_eq!(map.die, [(189, 4)]);

        let error = LayerMap::read("Metal1 NET 8\n", "pdk.map").unwrap_err();
        assert!(error.to_string().starts_with("pdk.map:1: "), "{error}");
        let error = LayerMap::read("\nMetal1 NET eight 0\n", "pdk.map").unwrap_err();
        assert!(
            error
                .to_string()
                .contains("pdk.map:2: `eight` is not a GDS layer"),
            "{error}"
        );
    }
}
