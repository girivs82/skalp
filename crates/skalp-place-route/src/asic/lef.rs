//! Reading LEF: a PDK's description of its routing layers, placement sites
//! and the outline and pins of every cell
//!
//! A PDK ships a technology LEF (units, sites, layers) and one or more cell
//! LEFs (one `MACRO` per cell). [`Lef::read`] reads any number of them into
//! one description. Only what placement and routing use is kept; the rest
//! of each file is skipped, block by block, so a statement this reader does
//! not know is never mistaken for one it does.
//!
//! Lengths are kept as the files give them, in microns; [`Lef::dbu`]
//! converts to the integer database units placement works in.

use super::{AsicError, Result};
use indexmap::IndexMap;
use std::path::Path;

/// A rectangle in microns, relative to its cell's origin
#[derive(Debug, Clone, Copy, PartialEq)]
pub struct Rect {
    pub x0: f64,
    pub y0: f64,
    pub x1: f64,
    pub y1: f64,
}

/// A placement site: the unit a row is made of
#[derive(Debug, Clone, PartialEq)]
pub struct Site {
    pub name: String,
    pub width: f64,
    pub height: f64,
    /// `CLASS CORE` (standard cell rows), as opposed to `PAD`
    pub is_core: bool,
    /// The site's symmetries, as LEF names them (`X`, `Y`, `R90`)
    pub symmetry: Vec<String>,
}

/// The preferred direction of a routing layer's wires
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Direction {
    Horizontal,
    Vertical,
}

/// A routing layer
#[derive(Debug, Clone, PartialEq)]
pub struct Layer {
    pub name: String,
    pub direction: Direction,
    /// Track pitch in x and in y
    pub pitch: (f64, f64),
    /// Offset of the first track in x and in y
    pub offset: (f64, f64),
    /// Default wire width
    pub width: f64,
    /// The smallest area a shape on the layer may have, in square microns
    pub min_area: Option<f64>,
    /// The smallest area a space wholly enclosed by one shape on the
    /// layer may have, in square microns (`MINENCLOSEDAREA`; of several,
    /// the largest)
    pub min_enclosed_area: Option<f64>,
    /// Capacitance of a wire to what lies under it, in picofarads per
    /// square micron (`CAPACITANCE CPERSQDIST`)
    pub area_capacitance: f64,
    /// Capacitance of each edge of a wire, in picofarads per micron
    /// (`EDGECAPACITANCE`)
    pub edge_capacitance: f64,
    /// Resistance of a square of wire, in ohms (`RESISTANCE RPERSQ`)
    pub sheet_resistance: f64,
    /// The cut layer between this layer and the next routing layer above
    /// it, where the LEF files give one with its rules
    pub cut_above: Option<Cut>,
    /// How far apart two shapes on the layer must be
    pub spacing: Spacing,
    /// How thick a wire of the layer is, in microns (`THICKNESS`; 0 when
    /// the LEF gives none): its sides are that high
    pub thickness: f64,
    /// What a gate bears of the layer's metal while the layer is made
    pub antenna: Antenna,
}

/// A layer's antenna rule (the `ANTENNA...` statements of its `LAYER`
/// block). While a layer is etched, the metal of it that is joined to a
/// transistor's gate through the layers made so far collects charge,
/// and the gate's thin oxide bears only so much: so much metal area
/// (top, or the sides, which is what the etch works on) for the area
/// of the gate. A diffusion joined to the same metal (a driver's
/// output, a diode) lets the charge go, and the rule allows more with
/// it.
#[derive(Debug, Clone, PartialEq)]
pub struct Antenna {
    /// The most metal area (a cut layer: cut area) for the gate area on
    /// it, with no diffusion (`ANTENNAAREARATIO`)
    pub area_ratio: Option<f64>,
    /// The same for the area of the metal's sides
    /// (`ANTENNASIDEAREARATIO`)
    pub side_ratio: Option<f64>,
    /// The same with a diffusion on the metal, by the diffusion's area
    /// in square microns (`ANTENNADIFFAREARATIO`,
    /// `ANTENNADIFFSIDEAREARATIO`; a plain number is one point at area
    /// 0; empty when the LEF gives none). See [`Antenna::at`].
    pub diff_area_ratio: Vec<(f64, f64)>,
    pub diff_side_ratio: Vec<(f64, f64)>,
    /// What the metal's area and its sides' area are multiplied by
    /// (`ANTENNAAREAFACTOR`, `ANTENNASIDEAREAFACTOR`; 1 by default),
    /// and whether only where there is a diffusion (`DIFFUSEONLY`)
    pub area_factor: (f64, bool),
    pub side_factor: (f64, bool),
    /// With a diffusion: its area times this is taken off the metal's
    /// (`ANTENNAAREAMINUSDIFF`), and its area times this added to the
    /// gate's (`ANTENNAGATEPLUSDIFF`)
    pub area_minus_diff: f64,
    pub gate_plus_diff: f64,
    /// With a diffusion: what the metal's area is multiplied by, by the
    /// diffusion's area (`ANTENNAAREADIFFREDUCEPWL`; empty: 1)
    pub area_diff_reduce: Vec<(f64, f64)>,
    /// The same ratios for what a gate has borne of this layer and all
    /// those like it below, added up (`ANTENNACUMAREARATIO`,
    /// `ANTENNACUMSIDEAREARATIO`, `ANTENNACUMDIFFAREARATIO`,
    /// `ANTENNACUMDIFFSIDEAREARATIO`): IHP's sg13g2 states only these
    /// for its metals
    pub cum_area_ratio: Option<f64>,
    pub cum_side_ratio: Option<f64>,
    pub cum_diff_area_ratio: Vec<(f64, f64)>,
    pub cum_diff_side_ratio: Vec<(f64, f64)>,
}

impl Default for Antenna {
    fn default() -> Self {
        Antenna {
            area_ratio: None,
            side_ratio: None,
            diff_area_ratio: Vec::new(),
            diff_side_ratio: Vec::new(),
            area_factor: (1.0, false),
            side_factor: (1.0, false),
            area_minus_diff: 0.0,
            gate_plus_diff: 0.0,
            area_diff_reduce: Vec::new(),
            cum_area_ratio: None,
            cum_side_ratio: None,
            cum_diff_area_ratio: Vec::new(),
            cum_diff_side_ratio: Vec::new(),
        }
    }
}

impl Antenna {
    /// A table of the rule read at a diffusion area: straight lines
    /// between its points, the last line carried on beyond them, the
    /// first point's value before it. `None` for an empty table.
    pub fn at(points: &[(f64, f64)], area: f64) -> Option<f64> {
        let (first, last) = (points.first()?, points.last()?);
        if points.len() == 1 || area <= first.0 {
            return Some(first.1);
        }
        let k = points
            .windows(2)
            .position(|pair| area <= pair[1].0)
            .unwrap_or(points.len() - 2);
        let (a, b) = (points[k], points[k + 1]);
        if b.0 == a.0 {
            return Some(last.1);
        }
        Some(a.1 + (b.1 - a.1) * (area - a.0) / (b.0 - a.0))
    }

    /// Whether the LEF gives the layer any ratio to keep
    pub fn any(&self) -> bool {
        self.area_ratio.is_some()
            || self.side_ratio.is_some()
            || !self.diff_area_ratio.is_empty()
            || !self.diff_side_ratio.is_empty()
            || self.cumulative()
    }

    /// Whether the LEF gives the layer a ratio for what adds up over
    /// the layers
    pub fn cumulative(&self) -> bool {
        self.cum_area_ratio.is_some()
            || self.cum_side_ratio.is_some()
            || !self.cum_diff_area_ratio.is_empty()
            || !self.cum_diff_side_ratio.is_empty()
    }
}

/// A routing layer's spacing rule: the least distance between two
/// shapes, by the width of the wider one and by how far they run side
/// by side (`SPACINGTABLE PARALLELRUNLENGTH`; a plain `SPACING` is a
/// table of one entry)
#[derive(Debug, Clone, PartialEq, Default)]
pub struct Spacing {
    /// The run lengths the columns start at, in microns, rising
    pub lengths: Vec<f64>,
    /// Per width a row starts at, rising: the spacing for each column
    pub rows: Vec<(f64, Vec<f64>)>,
}

impl Spacing {
    /// The least distance, in microns, between two shapes of which the
    /// wider is `width` wide and that run `side_by_side` microns beside
    /// each other (0 or less when they only meet at corners). 0 when the
    /// LEF gives the layer no rule.
    pub fn between(&self, width: f64, side_by_side: f64) -> f64 {
        const EPS: f64 = 1e-9;
        let Some((_, row)) = self
            .rows
            .iter()
            .rev()
            .find(|(from, _)| width >= *from - EPS)
            .or(self.rows.first())
        else {
            return 0.0;
        };
        let column = self
            .lengths
            .iter()
            .rposition(|from| side_by_side >= *from - EPS)
            .unwrap_or(0);
        row.get(column).or(row.last()).copied().unwrap_or(0.0)
    }

    /// The largest distance the rule asks of any two shapes
    pub fn farthest(&self) -> f64 {
        self.rows
            .iter()
            .flat_map(|(_, row)| row.iter())
            .copied()
            .fold(0.0, f64::max)
    }

    /// The spacing between two wires of the layer's least width
    pub fn least(&self) -> f64 {
        self.rows
            .first()
            .and_then(|(_, row)| row.first())
            .copied()
            .unwrap_or(0.0)
    }
}

/// A via the LEF defines (`VIA <name> [DEFAULT]` with its shapes): a
/// cut and the metal around it on the layers it joins
#[derive(Debug, Clone, PartialEq)]
pub struct Via {
    pub name: String,
    /// One the router may use for signal wires (`DEFAULT`)
    pub default: bool,
    /// Layer name and rectangle, relative to the via's middle, in
    /// microns
    pub shapes: Vec<(String, Rect)>,
}

impl Layer {
    /// Capacitance of a wire of the default width, in femtofarads per
    /// micron of its length
    pub fn wire_ff_per_um(&self) -> f64 {
        1e3 * (self.area_capacitance * self.width + 2.0 * self.edge_capacitance)
    }
}

/// A cut layer: the holes that join the routing layer below to the one
/// above, and the rules a via through it keeps
#[derive(Debug, Clone, PartialEq)]
pub struct Cut {
    pub name: String,
    /// A cut is a square this wide, in microns
    pub width: f64,
    /// From one cut's edge to the next cut's
    pub spacing: f64,
    /// The most any rule of the layer asks from one cut's edge to the
    /// next's (IHP's sg13g2 asks more of a cut with three neighbours)
    pub most_spacing: f64,
    /// How far the metal below reaches beyond a cut: on two opposite
    /// sides, and on the other two
    pub below: (f64, f64),
    /// The same for the metal above
    pub above: (f64, f64),
    /// Resistance of one cut, in ohms (0 when the LEF gives none)
    pub resistance_ohm: f64,
    /// What a gate bears of the layer's cuts while they are made
    pub antenna: Antenna,
}

/// What a cell is for, from its `CLASS`
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum MacroClass {
    /// A logic cell
    Core,
    /// A well tap
    WellTap,
    /// A filler
    Spacer,
    /// An antenna diode
    Antenna,
    /// A tie-high or tie-low cell
    Tie,
    /// A row end cap
    EndCap,
    /// Anything that is not a standard cell (a block, a pad, a cover)
    Other,
}

/// What a pin carries, from its `USE`
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum PinUse {
    Signal,
    Clock,
    Power,
    Ground,
    Analog,
}

/// A pin's direction
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum PinDirection {
    Input,
    Output,
    Inout,
}

/// One pin of a cell
#[derive(Debug, Clone, PartialEq)]
pub struct MacroPin {
    pub name: String,
    pub direction: PinDirection,
    pub pin_use: PinUse,
    /// The pin's shapes: layer and rectangle. A polygon is kept as the
    /// rectangle around it.
    pub shapes: Vec<(String, Rect)>,
    /// The area of the gates on the pin, in square microns
    /// (`ANTENNAGATEAREA`; of several, the largest), and of the
    /// diffusion on it (`ANTENNADIFFAREA`, likewise): 0 without
    pub gate_area: f64,
    pub diff_area: f64,
}

impl MacroPin {
    /// The middle of the pin's shapes, where placement takes its wires to
    /// end
    pub fn center(&self) -> Option<(f64, f64)> {
        let first = self.shapes.first()?.1;
        let bounds = self.shapes.iter().fold(first, |b, (_, r)| Rect {
            x0: b.x0.min(r.x0),
            y0: b.y0.min(r.y0),
            x1: b.x1.max(r.x1),
            y1: b.y1.max(r.y1),
        });
        Some(((bounds.x0 + bounds.x1) / 2.0, (bounds.y0 + bounds.y1) / 2.0))
    }
}

/// A cell's physical outline
#[derive(Debug, Clone, PartialEq)]
pub struct Macro {
    pub name: String,
    pub class: MacroClass,
    pub width: f64,
    pub height: f64,
    /// Where the cell's own point of origin lies from the lower left
    /// corner of its outline (`ORIGIN`): the point its layout is drawn
    /// round. The shapes here are kept from the outline's corner,
    /// whatever the origin
    pub origin: (f64, f64),
    /// The site its rows are made of
    pub site: Option<String>,
    /// The cell's symmetries, as LEF names them (`X`, `Y`, `R90`)
    pub symmetry: Vec<String>,
    pub pins: IndexMap<String, MacroPin>,
    /// Layers the cell has shapes on, pins and obstructions alike
    pub layers_used: Vec<String>,
    /// The cell's metal that is no pin (`OBS`): layer name and box
    pub obstructions: Vec<(String, Rect)>,
}

impl Macro {
    /// Every shape of the cell on routing layers, pins and obstructions
    /// alike: metal a wire on the same layer cannot cross
    pub fn metal(&self) -> impl Iterator<Item = &(String, Rect)> {
        self.pins
            .values()
            .flat_map(|pin| pin.shapes.iter())
            .chain(&self.obstructions)
    }

    /// A cell that is placed in standard cell rows
    pub fn is_standard_cell(&self) -> bool {
        self.class != MacroClass::Other
    }
}

/// Everything read from a PDK's LEF files
#[derive(Debug, Clone, Default)]
pub struct Lef {
    /// Database units per micron (`DATABASE MICRONS`)
    pub dbu_per_micron: i64,
    /// The grid every shape must lie on, in microns
    pub manufacturing_grid: Option<f64>,
    pub sites: IndexMap<String, Site>,
    /// Routing layers, lowest first
    pub layers: Vec<Layer>,
    pub macros: IndexMap<String, Macro>,
    /// The vias defined with fixed shapes
    pub vias: IndexMap<String, Via>,
}

impl Lef {
    /// Read LEF files into one description. A technology LEF must be among
    /// them, since it alone gives the units and the sites.
    pub fn read<P: AsRef<Path>>(paths: &[P]) -> Result<Self> {
        let mut lef = Lef::default();
        for path in paths {
            let path = path.as_ref();
            let text = std::fs::read_to_string(path)
                .map_err(|e| AsicError::Design(format!("cannot read {}: {e}", path.display())))?;
            lef.read_text(&text, &path.display().to_string())?;
        }
        lef.finish()
    }

    /// Where the tracks of the routing layers lie, from a file of lines
    /// `<layer> X|Y <offset> <pitch>` in microns (the `tracks.info` of
    /// OpenLane's PDK settings): X for the tracks a vertical wire runs
    /// on (their places in x), Y for those in y. The layers named take
    /// these in place of the technology LEF's `OFFSET` and `PITCH`: a
    /// technology LEF may give no offset where its cells' pins are
    /// drawn for tracks half a pitch in (gf180mcu). Empty lines and
    /// lines that begin with `#` are skipped.
    pub fn read_tracks(&mut self, text: &str, file: &str) -> Result<()> {
        for (number, line) in text.lines().enumerate() {
            let line = line.trim();
            if line.is_empty() || line.starts_with('#') {
                continue;
            }
            let error = |what: String| {
                Err(AsicError::Design(format!(
                    "{file}:{}: {what} (expected `<layer> X|Y <offset> <pitch>`)",
                    number + 1
                )))
            };
            let words: Vec<&str> = line.split_whitespace().collect();
            let [layer, axis, offset, pitch] = words.as_slice() else {
                return error(format!("`{line}` is not four words"));
            };
            let (Ok(offset), Ok(pitch)) = (offset.parse::<f64>(), pitch.parse::<f64>()) else {
                return error(format!("`{offset}` and `{pitch}` are not both numbers"));
            };
            if !(offset >= 0.0 && pitch > 0.0) {
                return error(format!(
                    "an offset of {offset} and a pitch of {pitch} are not tracks"
                ));
            }
            let Some(found) = self.layers.iter_mut().find(|l| l.name == *layer) else {
                return error(format!("the LEF files have no routing layer `{layer}`"));
            };
            match *axis {
                "X" | "x" => (found.offset.0, found.pitch.0) = (offset, pitch),
                "Y" | "y" => (found.offset.1, found.pitch.1) = (offset, pitch),
                _ => return error(format!("`{axis}` is neither X nor Y")),
            }
        }
        Ok(())
    }

    /// Read LEF text (one file's worth) into this description
    pub fn read_text(&mut self, text: &str, file: &str) -> Result<()> {
        Parser::new(text, file).parse(self)
    }

    /// Check that what was read is enough to place with
    pub fn finish(mut self) -> Result<Self> {
        // A cut layer without a WIDTH (IHP's Via1 to Via4) has the size
        // of the cuts in the vias defined on it: the smallest of them.
        // One that no via tells either is no layer to cut through.
        for index in 0..self.layers.len() {
            let Some(cut) = &self.layers[index].cut_above else {
                continue;
            };
            if cut.width > 0.0 {
                continue;
            }
            let width = self
                .vias
                .values()
                .flat_map(|via| &via.shapes)
                .filter(|(layer, _)| *layer == cut.name)
                .map(|(_, rect)| (rect.x1 - rect.x0).min(rect.y1 - rect.y0))
                .filter(|width| *width > 0.0)
                .min_by(f64::total_cmp);
            match width {
                Some(width) => {
                    if let Some(cut) = &mut self.layers[index].cut_above {
                        cut.width = width;
                    }
                }
                None => self.layers[index].cut_above = None,
            }
        }
        if self.dbu_per_micron == 0 {
            return Err(AsicError::Design(
                "the LEF files give no units (`DATABASE MICRONS`): a technology LEF must be \
                 among them"
                    .into(),
            ));
        }
        if !self.sites.values().any(|site| site.is_core) {
            return Err(AsicError::Design(
                "the LEF files define no core site: a technology LEF must be among them".into(),
            ));
        }
        Ok(self)
    }

    /// A length in microns as database units
    pub fn dbu(&self, microns: f64) -> i64 {
        (microns * self.dbu_per_micron as f64).round() as i64
    }

    /// The layers signal wires between the cells named are taken to run
    /// on: the lowest horizontal and the lowest vertical routing layer
    /// above the lowest layer those cells have signal pins on. That layer
    /// is the cells' own (their pins and internal wiring fill it), and a
    /// router leaves it for the first layers that have room.
    pub fn route_layers<'a>(
        &self,
        cells: impl IntoIterator<Item = &'a str>,
    ) -> Option<(usize, usize)> {
        let mut seen: Vec<&str> = Vec::new();
        let mut lowest: Option<usize> = None;
        for cell in cells {
            if seen.contains(&cell) {
                continue;
            }
            seen.push(cell);
            let Some(cell) = self.macros.get(cell) else {
                continue;
            };
            let signal = cell
                .pins
                .values()
                .filter(|pin| matches!(pin.pin_use, PinUse::Signal | PinUse::Clock));
            for (layer, _) in signal.flat_map(|pin| pin.shapes.iter()) {
                if let Some(index) = self.layers.iter().position(|l| l.name == *layer) {
                    lowest = Some(lowest.map_or(index, |l| l.min(index)));
                }
            }
        }
        let first = lowest.map_or(0, |index| index + 1);
        let above = |direction: Direction| {
            (first..self.layers.len()).find(|&i| self.layers[i].direction == direction)
        };
        Some((above(Direction::Horizontal)?, above(Direction::Vertical)?))
    }

    /// The layers for wires that end at the chip's edge: the lowest
    /// horizontal and the lowest vertical routing layer above every layer
    /// the cells named have shapes on (so a pin never blocks a cell)
    pub fn pin_layers<'a>(
        &self,
        cells: impl IntoIterator<Item = &'a str>,
    ) -> Option<(&Layer, &Layer)> {
        let mut used: Vec<&str> = Vec::new();
        let mut seen: Vec<&str> = Vec::new();
        for cell in cells {
            if seen.contains(&cell) {
                continue;
            }
            seen.push(cell);
            if let Some(cell) = self.macros.get(cell) {
                for layer in &cell.layers_used {
                    if !used.contains(&layer.as_str()) {
                        used.push(layer);
                    }
                }
            }
        }
        let used_by_cells = |layer: &Layer| used.contains(&layer.name.as_str());
        let first_free = self
            .layers
            .iter()
            .rposition(used_by_cells)
            .map_or(0, |index| index + 1);
        let free = &self.layers[first_free.min(self.layers.len())..];
        let vertical = free.iter().find(|l| l.direction == Direction::Vertical)?;
        let horizontal = free.iter().find(|l| l.direction == Direction::Horizontal)?;
        Some((horizontal, vertical))
    }
}

/// What a `LAYER` block describes
enum LayerRead {
    Routing(Box<Layer>),
    Cut(Box<Cut>),
}

/// One token and the line it is on
struct Token<'a> {
    text: &'a str,
    line: usize,
}

struct Parser<'a> {
    tokens: Vec<Token<'a>>,
    at: usize,
    file: &'a str,
}

/// Split LEF or DEF text into tokens: words, with a quoted string as one
/// token and `#` comments dropped
pub(super) fn tokenize(text: &str) -> Vec<(&str, usize)> {
    let mut tokens = Vec::new();
    for (number, line) in text.lines().enumerate() {
        let bytes = line.as_bytes();
        let mut i = 0;
        while i < bytes.len() {
            let c = bytes[i];
            if c.is_ascii_whitespace() {
                i += 1;
            } else if c == b'#' {
                break;
            } else if c == b'"' {
                let end = line[i + 1..].find('"').map_or(line.len(), |e| i + 2 + e);
                tokens.push((&line[i..end], number + 1));
                i = end;
            } else {
                let start = i;
                while i < bytes.len() && !bytes[i].is_ascii_whitespace() {
                    i += 1;
                }
                tokens.push((&line[start..i], number + 1));
            }
        }
    }
    tokens
}

impl<'a> Parser<'a> {
    fn new(text: &'a str, file: &'a str) -> Self {
        let tokens = tokenize(text)
            .into_iter()
            .map(|(text, line)| Token { text, line })
            .collect();
        Parser {
            tokens,
            at: 0,
            file,
        }
    }

    fn error<T>(&self, message: impl Into<String>) -> Result<T> {
        let line = self
            .tokens
            .get(self.at.min(self.tokens.len().saturating_sub(1)))
            .map_or(0, |t| t.line);
        Err(AsicError::Parse {
            file: self.file.to_string(),
            line,
            message: message.into(),
        })
    }

    fn peek(&self) -> Option<&'a str> {
        self.tokens.get(self.at).map(|t| t.text)
    }

    fn next(&mut self) -> Result<&'a str> {
        match self.tokens.get(self.at) {
            Some(token) => {
                self.at += 1;
                Ok(token.text)
            }
            None => self.error("the file ends in the middle of a statement"),
        }
    }

    fn number(&mut self) -> Result<f64> {
        let text = self.next()?;
        match text.parse() {
            Ok(value) => Ok(value),
            Err(_) => {
                self.at -= 1;
                self.error(format!("expected a number, found `{text}`"))
            }
        }
    }

    /// The rest of a statement, up to its `;`
    fn statement(&mut self) -> Result<Vec<&'a str>> {
        let mut words = Vec::new();
        loop {
            match self.next()? {
                ";" => return Ok(words),
                word => words.push(word),
            }
        }
    }

    /// Skip a block that ends with `END <name>`
    fn skip_block(&mut self, name: &str) -> Result<()> {
        loop {
            if self.next()? == "END" && self.peek() == Some(name) {
                self.at += 1;
                return Ok(());
            }
        }
    }

    fn parse(&mut self, lef: &mut Lef) -> Result<()> {
        while let Some(keyword) = self.peek() {
            self.at += 1;
            // Keywords are written in any case (`ViaRULE` in IHP's
            // technology LEF)
            match keyword.to_ascii_uppercase().as_str() {
                "UNITS" => self.units(lef)?,
                "MANUFACTURINGGRID" => {
                    lef.manufacturing_grid = Some(self.number()?);
                    self.statement()?;
                }
                "SITE" => {
                    let site = self.site()?;
                    lef.sites.insert(site.name.clone(), site);
                }
                "LAYER" => match self.layer()? {
                    Some(LayerRead::Routing(layer)) => {
                        lef.layers.retain(|l| l.name != layer.name);
                        lef.layers.push(*layer);
                    }
                    // Layers are listed from the lowest up: a cut layer
                    // joins the routing layer before it to the next
                    Some(LayerRead::Cut(cut)) => {
                        if let Some(below) = lef.layers.last_mut() {
                            below.cut_above = Some(*cut);
                        }
                    }
                    None => {}
                },
                "MACRO" => {
                    let cell = self.cell()?;
                    lef.macros.insert(cell.name.clone(), cell);
                }
                "VIA" => {
                    if let Some(via) = self.via()? {
                        lef.vias.insert(via.name.clone(), via);
                    }
                }
                // Blocks that end with `END <their name>`
                "VIARULE" | "NONDEFAULTRULE" => {
                    let name = self.next()?;
                    self.skip_block(name)?;
                }
                // Blocks that end with `END <their keyword>`
                "PROPERTYDEFINITIONS" | "SPACING" | "IRDROP" | "BEGINEXT" => {
                    self.skip_block(keyword)?
                }
                "END" => {
                    // `END LIBRARY`
                    self.next()?;
                }
                _ => {
                    self.statement()?;
                }
            }
        }
        Ok(())
    }

    fn units(&mut self, lef: &mut Lef) -> Result<()> {
        loop {
            match self.next()? {
                "END" => {
                    self.next()?;
                    return Ok(());
                }
                "DATABASE" => {
                    let words = self.statement()?;
                    let value = match words.as_slice() {
                        ["MICRONS", value] => value.parse::<f64>().ok(),
                        _ => None,
                    };
                    match value {
                        Some(value) if value >= 1.0 => lef.dbu_per_micron = value.round() as i64,
                        _ => return self.error("expected `DATABASE MICRONS <units>`"),
                    }
                }
                _ => {
                    self.statement()?;
                }
            }
        }
    }

    fn site(&mut self) -> Result<Site> {
        let name = self.next()?;
        let mut site = Site {
            name: name.to_string(),
            width: 0.0,
            height: 0.0,
            is_core: false,
            symmetry: Vec::new(),
        };
        loop {
            match self.next()? {
                "END" => {
                    self.next()?;
                    break;
                }
                "SIZE" => {
                    site.width = self.number()?;
                    if self.next()? != "BY" {
                        return self.error("expected `SIZE <width> BY <height>`");
                    }
                    site.height = self.number()?;
                    self.statement()?;
                }
                // In either case: gf180mcu's technology LEF writes `core`
                "CLASS" => {
                    site.is_core = self
                        .statement()?
                        .first()
                        .is_some_and(|class| class.eq_ignore_ascii_case("CORE"))
                }
                "SYMMETRY" => {
                    site.symmetry = self.statement()?.iter().map(|s| s.to_string()).collect()
                }
                _ => {
                    self.statement()?;
                }
            }
        }
        if site.width <= 0.0 || site.height <= 0.0 {
            return self.error(format!("site `{name}` has no size"));
        }
        Ok(site)
    }

    /// A `VIA` block; `None` for one that has no shapes of its own (it
    /// names a rule to generate them from)
    fn via(&mut self) -> Result<Option<Via>> {
        let name = self.next()?;
        let mut via = Via {
            name: name.to_string(),
            default: false,
            shapes: Vec::new(),
        };
        if self.peek() == Some("DEFAULT") {
            self.at += 1;
            via.default = true;
        }
        let mut layer: Option<&str> = None;
        loop {
            match self.next()? {
                "END" if self.peek() == Some(name) => {
                    self.at += 1;
                    break;
                }
                "LAYER" => layer = self.statement()?.first().copied(),
                "RECT" => {
                    let words = self.statement()?;
                    // `RECT [MASK n] x0 y0 x1 y1`
                    let numbers: Vec<f64> = words
                        .iter()
                        .rev()
                        .take(4)
                        .filter_map(|w| w.parse().ok())
                        .collect();
                    match (layer, numbers.as_slice()) {
                        (Some(layer), [y1, x1, y0, x0]) => via.shapes.push((
                            layer.to_string(),
                            Rect {
                                x0: x0.min(*x1),
                                y0: y0.min(*y1),
                                x1: x0.max(*x1),
                                y1: y0.max(*y1),
                            },
                        )),
                        _ => {
                            return self.error(format!(
                                "via `{name}`: expected `RECT x0 y0 x1 y1` after a LAYER"
                            ))
                        }
                    }
                }
                _ => {
                    self.statement()?;
                }
            }
        }
        Ok((!via.shapes.is_empty()).then_some(via))
    }

    /// A `LAYER` block; `None` for a layer that carries no wires and
    /// joins none (or a cut layer without its rules)
    fn layer(&mut self) -> Result<Option<LayerRead>> {
        let name = self.next()?;
        let mut routing = false;
        let mut cut = false;
        let mut spacing = None;
        let mut most_spacing = 0.0f64;
        let (mut below, mut above) = (None, None);
        let mut cut_resistance = 0.0;
        let mut direction = None;
        let mut pitch = None;
        let mut offset = None;
        let mut width = 0.0;
        let mut min_area = None;
        let mut min_enclosed_area: Option<f64> = None;
        let (mut area_capacitance, mut edge_capacitance, mut sheet_resistance) = (0.0, 0.0, 0.0);
        let mut plain_spacing: Option<f64> = None;
        let mut table = Spacing::default();
        let mut thickness = 0.0;
        let mut antenna = Antenna::default();
        loop {
            match self.next()? {
                "END" if self.peek() == Some(name) => {
                    self.at += 1;
                    break;
                }
                "THICKNESS" => {
                    thickness = self.number()?;
                    self.statement()?;
                }
                "ANTENNAAREARATIO" => {
                    antenna.area_ratio = Some(self.number()?);
                    self.statement()?;
                }
                "ANTENNASIDEAREARATIO" => {
                    antenna.side_ratio = Some(self.number()?);
                    self.statement()?;
                }
                "ANTENNACUMAREARATIO" => {
                    antenna.cum_area_ratio = Some(self.number()?);
                    self.statement()?;
                }
                "ANTENNACUMSIDEAREARATIO" => {
                    antenna.cum_side_ratio = Some(self.number()?);
                    self.statement()?;
                }
                // A plain number, or `PWL ( ( d1 r1 ) ( d2 r2 ) ... )`
                keyword @ ("ANTENNADIFFAREARATIO"
                | "ANTENNADIFFSIDEAREARATIO"
                | "ANTENNACUMDIFFAREARATIO"
                | "ANTENNACUMDIFFSIDEAREARATIO"
                | "ANTENNAAREADIFFREDUCEPWL") => {
                    let words = self.statement()?;
                    let numbers: Vec<f64> = words
                        .iter()
                        .filter(|word| !matches!(**word, "PWL" | "(" | ")"))
                        .map(|word| word.trim_matches(|c| c == '(' || c == ')'))
                        .filter(|word| !word.is_empty())
                        .map(|word| word.parse::<f64>())
                        .collect::<std::result::Result<_, _>>()
                        .or_else(|_| {
                            self.error(format!("layer `{name}`: expected numbers in {keyword}"))
                        })?;
                    let points: Vec<(f64, f64)> = match numbers.as_slice() {
                        [ratio] => vec![(0.0, *ratio)],
                        pairs if !pairs.is_empty() && pairs.len() % 2 == 0 => {
                            pairs.chunks(2).map(|pair| (pair[0], pair[1])).collect()
                        }
                        _ => {
                            return self.error(format!(
                                "layer `{name}`: {keyword} takes a number or pairs of numbers"
                            ))
                        }
                    };
                    match keyword {
                        "ANTENNADIFFAREARATIO" => antenna.diff_area_ratio = points,
                        "ANTENNADIFFSIDEAREARATIO" => antenna.diff_side_ratio = points,
                        "ANTENNACUMDIFFAREARATIO" => antenna.cum_diff_area_ratio = points,
                        "ANTENNACUMDIFFSIDEAREARATIO" => antenna.cum_diff_side_ratio = points,
                        _ => antenna.area_diff_reduce = points,
                    }
                }
                keyword @ ("ANTENNAAREAFACTOR" | "ANTENNASIDEAREAFACTOR") => {
                    let factor = self.number()?;
                    let only = self.statement()?.first() == Some(&"DIFFUSEONLY");
                    if keyword == "ANTENNAAREAFACTOR" {
                        antenna.area_factor = (factor, only);
                    } else {
                        antenna.side_factor = (factor, only);
                    }
                }
                "ANTENNAAREAMINUSDIFF" => {
                    antenna.area_minus_diff = self.number()?;
                    self.statement()?;
                }
                "ANTENNAGATEPLUSDIFF" => {
                    antenna.gate_plus_diff = self.number()?;
                    self.statement()?;
                }
                "AREA" => {
                    min_area = Some(self.number()?);
                    self.statement()?;
                }
                "MINENCLOSEDAREA" => {
                    let area = self.number()?;
                    min_enclosed_area = Some(min_enclosed_area.map_or(area, |a| a.max(area)));
                    self.statement()?;
                }
                "EDGECAPACITANCE" => {
                    edge_capacitance = self.number()?;
                    self.statement()?;
                }
                "CAPACITANCE" if self.peek() == Some("CPERSQDIST") => {
                    self.at += 1;
                    area_capacitance = self.number()?;
                    self.statement()?;
                }
                // A cut layer's resistance is per cut
                "RESISTANCE" if cut && self.peek() != Some("RPERSQ") => {
                    cut_resistance = self.number()?;
                    self.statement()?;
                }
                "RESISTANCE" if self.peek() == Some("RPERSQ") => {
                    self.at += 1;
                    sheet_resistance = self.number()?;
                    self.statement()?;
                }
                "TYPE" => {
                    let kind = self.statement()?;
                    routing = kind.first() == Some(&"ROUTING");
                    cut = kind.first() == Some(&"CUT");
                }
                // A cut layer's plain spacing, and how far metal reaches
                // beyond a cut (`ENCLOSURE [BELOW | ABOVE] a b`)
                "SPACING" if cut => {
                    let value = self.number()?;
                    // Only the plain rule: one with conditions after the
                    // number is for cases a plain array does not meet
                    most_spacing = most_spacing.max(value);
                    if self.statement()?.is_empty() && spacing.is_none() {
                        spacing = Some(value);
                    }
                }
                // A routing layer's plain spacing (one with conditions
                // after the number is for cases the table covers)
                "SPACING" => {
                    let value = self.number()?;
                    if self.statement()?.is_empty() && plain_spacing.is_none() {
                        plain_spacing = Some(value);
                    }
                }
                // `SPACINGTABLE PARALLELRUNLENGTH l.. WIDTH w s.. ... ;`
                "SPACINGTABLE" => {
                    let words = self.statement()?;
                    if words.first() == Some(&"PARALLELRUNLENGTH") {
                        let mut read = Spacing::default();
                        let mut row: Option<(f64, Vec<f64>)> = None;
                        for word in &words[1..] {
                            if *word == "WIDTH" {
                                read.rows.extend(row.take());
                                row = Some((f64::NAN, Vec::new()));
                                continue;
                            }
                            let Ok(value) = word.parse::<f64>() else {
                                return self.error(format!(
                                    "layer `{name}`: expected a number in SPACINGTABLE, found `{word}`"
                                ));
                            };
                            match &mut row {
                                None => read.lengths.push(value),
                                Some((width, _)) if width.is_nan() => *width = value,
                                Some((_, spacings)) => spacings.push(value),
                            }
                        }
                        read.rows.extend(row);
                        read.rows
                            .retain(|(width, row)| !width.is_nan() && !row.is_empty());
                        if !read.rows.is_empty() {
                            table = read;
                        }
                    }
                }
                "ENCLOSURE" if cut => {
                    let words = self.statement()?;
                    let (side, rest) = match words.first() {
                        Some(&"BELOW") => (Some(false), &words[1..]),
                        Some(&"ABOVE") => (Some(true), &words[1..]),
                        _ => (None, &words[..]),
                    };
                    // Again only the plain rule (two numbers, no more)
                    if let [a, b] = rest {
                        if let (Ok(a), Ok(b)) = (a.parse::<f64>(), b.parse::<f64>()) {
                            let pair = (a.min(b), a.max(b));
                            if side != Some(true) && below.is_none() {
                                below = Some(pair);
                            }
                            if side != Some(false) && above.is_none() {
                                above = Some(pair);
                            }
                        }
                    }
                }
                "DIRECTION" => {
                    direction = match self.statement()?.first() {
                        Some(&"HORIZONTAL") => Some(Direction::Horizontal),
                        Some(&"VERTICAL") => Some(Direction::Vertical),
                        _ => None,
                    }
                }
                keyword @ ("PITCH" | "OFFSET") => {
                    let x = self.number()?;
                    let rest = self.statement()?;
                    let y = match rest.first() {
                        Some(y) => match y.parse() {
                            Ok(y) => y,
                            Err(_) => return self.error(format!("expected a number in {keyword}")),
                        },
                        None => x,
                    };
                    if keyword == "PITCH" {
                        pitch = Some((x, y));
                    } else {
                        offset = Some((x, y));
                    }
                }
                "WIDTH" => {
                    width = self.number()?;
                    self.statement()?;
                }
                _ => {
                    self.statement()?;
                }
            }
        }
        if cut {
            // A cut layer may leave its cuts' size to the vias defined
            // on it: `finish` takes it from them
            return Ok(spacing.map(|spacing| {
                LayerRead::Cut(Box::new(Cut {
                    name: name.to_string(),
                    width,
                    spacing,
                    most_spacing: most_spacing.max(spacing),
                    below: below.unwrap_or((0.0, 0.0)),
                    above: above.unwrap_or((0.0, 0.0)),
                    resistance_ohm: cut_resistance,
                    antenna,
                }))
            }));
        }
        if !routing {
            return Ok(None);
        }
        let (Some(direction), Some(pitch)) = (direction, pitch) else {
            return self.error(format!(
                "routing layer `{name}` lacks a DIRECTION or a PITCH"
            ));
        };
        Ok(Some(LayerRead::Routing(Box::new(Layer {
            name: name.to_string(),
            direction,
            pitch,
            // LEF's default: the first track is half a pitch in
            offset: offset.unwrap_or((pitch.0 / 2.0, pitch.1 / 2.0)),
            width,
            min_area,
            min_enclosed_area,
            area_capacitance,
            edge_capacitance,
            sheet_resistance,
            cut_above: None,
            spacing: match plain_spacing {
                _ if !table.rows.is_empty() => table,
                Some(spacing) => Spacing {
                    lengths: vec![0.0],
                    rows: vec![(0.0, vec![spacing])],
                },
                None => table,
            },
            thickness,
            antenna,
        }))))
    }

    fn cell(&mut self) -> Result<Macro> {
        let name = self.next()?;
        let mut cell = Macro {
            name: name.to_string(),
            class: MacroClass::Core,
            width: 0.0,
            height: 0.0,
            origin: (0.0, 0.0),
            site: None,
            symmetry: Vec::new(),
            pins: IndexMap::new(),
            layers_used: Vec::new(),
            obstructions: Vec::new(),
        };
        loop {
            match self.next()? {
                "END" if self.peek() == Some(name) => {
                    self.at += 1;
                    break;
                }
                "CLASS" => {
                    let words: Vec<String> = self
                        .statement()?
                        .iter()
                        .map(|word| word.to_ascii_uppercase())
                        .collect();
                    let words: Vec<&str> = words.iter().map(String::as_str).collect();
                    cell.class = match words.as_slice() {
                        ["CORE"] => MacroClass::Core,
                        ["CORE", "WELLTAP"] => MacroClass::WellTap,
                        ["CORE", "SPACER"] => MacroClass::Spacer,
                        ["CORE", "ANTENNACELL"] => MacroClass::Antenna,
                        ["CORE", "TIEHIGH" | "TIELOW"] => MacroClass::Tie,
                        ["CORE", _] => MacroClass::Core,
                        ["ENDCAP", ..] => MacroClass::EndCap,
                        _ => MacroClass::Other,
                    };
                }
                "SIZE" => {
                    cell.width = self.number()?;
                    if self.next()? != "BY" {
                        return self.error("expected `SIZE <width> BY <height>`");
                    }
                    cell.height = self.number()?;
                    self.statement()?;
                }
                "ORIGIN" => {
                    cell.origin = (self.number()?, self.number()?);
                    self.statement()?;
                }
                "SITE" => cell.site = self.statement()?.first().map(|s| s.to_string()),
                "SYMMETRY" => {
                    cell.symmetry = self.statement()?.iter().map(|s| s.to_string()).collect()
                }
                "PIN" => {
                    let pin = self.pin(&mut cell.layers_used)?;
                    cell.pins.insert(pin.name.clone(), pin);
                }
                "OBS" => {
                    let shapes = self.shapes(&mut cell.layers_used)?;
                    cell.obstructions.extend(shapes);
                }
                _ => {
                    self.statement()?;
                }
            }
        }
        if cell.width <= 0.0 || cell.height <= 0.0 {
            return self.error(format!("cell `{name}` has no size"));
        }
        // LEF draws a cell's shapes from its point of origin, and
        // `ORIGIN` says how far that point lies from the outline's
        // lower left corner, the point a placement gives. All who read
        // the shapes take them from that corner
        let (dx, dy) = cell.origin;
        if dx != 0.0 || dy != 0.0 {
            let shapes = cell
                .pins
                .values_mut()
                .flat_map(|pin| pin.shapes.iter_mut())
                .chain(cell.obstructions.iter_mut());
            for (_, shape) in shapes {
                *shape = Rect {
                    x0: shape.x0 + dx,
                    y0: shape.y0 + dy,
                    x1: shape.x1 + dx,
                    y1: shape.y1 + dy,
                };
            }
        }
        Ok(cell)
    }

    fn pin(&mut self, layers_used: &mut Vec<String>) -> Result<MacroPin> {
        let name = self.next()?;
        let mut pin = MacroPin {
            name: name.to_string(),
            direction: PinDirection::Input,
            pin_use: PinUse::Signal,
            shapes: Vec::new(),
            gate_area: 0.0,
            diff_area: 0.0,
        };
        loop {
            match self.next()? {
                "END" if self.peek() == Some(name) => {
                    self.at += 1;
                    break;
                }
                "ANTENNAGATEAREA" => {
                    pin.gate_area = pin.gate_area.max(self.number()?);
                    self.statement()?;
                }
                "ANTENNADIFFAREA" => {
                    pin.diff_area = pin.diff_area.max(self.number()?);
                    self.statement()?;
                }
                "DIRECTION" => {
                    pin.direction = match self.statement()?.first() {
                        Some(&"OUTPUT") => PinDirection::Output,
                        Some(&"INOUT") | Some(&"FEEDTHRU") => PinDirection::Inout,
                        _ => PinDirection::Input,
                    }
                }
                "USE" => {
                    pin.pin_use = match self.statement()?.first() {
                        Some(&"CLOCK") => PinUse::Clock,
                        Some(&"POWER") => PinUse::Power,
                        Some(&"GROUND") => PinUse::Ground,
                        Some(&"ANALOG") => PinUse::Analog,
                        _ => PinUse::Signal,
                    }
                }
                "PORT" => pin.shapes.extend(self.shapes(layers_used)?),
                _ => {
                    self.statement()?;
                }
            }
        }
        Ok(pin)
    }

    /// The shapes of a `PORT` or `OBS` block, up to its `END`
    fn shapes(&mut self, layers_used: &mut Vec<String>) -> Result<Vec<(String, Rect)>> {
        let mut shapes = Vec::new();
        let mut layer: Option<&str> = None;
        loop {
            match self.next()? {
                "END" => return Ok(shapes),
                "LAYER" => {
                    let words = self.statement()?;
                    layer = words.first().copied();
                    if let Some(name) = layer {
                        if !layers_used.iter().any(|l| l == name) {
                            layers_used.push(name.to_string());
                        }
                    }
                }
                keyword @ ("RECT" | "POLYGON") => {
                    let words = self.statement()?;
                    // `MASK n` and `ITERATE` clauses are not coordinates
                    let mut numbers = Vec::new();
                    let mut words = words.iter().peekable();
                    while let Some(word) = words.next() {
                        if *word == "MASK" {
                            words.next();
                        } else if let Ok(value) = word.parse::<f64>() {
                            numbers.push(value);
                        } else {
                            break;
                        }
                    }
                    if numbers.len() < 4 || numbers.len() % 2 != 0 {
                        return self.error(format!("{keyword} needs pairs of coordinates"));
                    }
                    let Some(layer) = layer else {
                        return self.error(format!("{keyword} before any LAYER"));
                    };
                    let xs = numbers.iter().step_by(2).copied();
                    let ys = numbers.iter().skip(1).step_by(2).copied();
                    shapes.push((
                        layer.to_string(),
                        Rect {
                            x0: xs.clone().fold(f64::INFINITY, f64::min),
                            y0: ys.clone().fold(f64::INFINITY, f64::min),
                            x1: xs.fold(f64::NEG_INFINITY, f64::max),
                            y1: ys.fold(f64::NEG_INFINITY, f64::max),
                        },
                    ));
                }
                _ => {
                    self.statement()?;
                }
            }
        }
    }
}
