//! Reading and writing DEF, the format the PDK's own tools exchange
//! floorplans and placements in
//!
//! [`write_def`] writes a [`Design`]: die, rows, tracks, components, pins
//! and nets. [`read_def`] reads the same back, and reads what other tools
//! write (a floorplan to place into, a placement to check or to compare),
//! skipping the sections placement has no use for: routing, power nets,
//! vias, blockages.

use super::design::{Component, Design, Net, NetPin, Orient, Pin, Row, Status, Tracks};
use super::lef::{tokenize, Lef, PinUse};
use super::{AsicError, Result};
use crate::collections::{HashMap, HashMapExt};
use std::fmt::Write as _;

/// The design as DEF text
pub fn write_def(design: &Design) -> String {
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

    let _ = writeln!(out, "COMPONENTS {} ;", design.components.len());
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

    let _ = writeln!(out, "PINS {} ;", design.pins.len());
    for pin in &design.pins {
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

    let _ = writeln!(out, "NETS {} ;", design.nets.len());
    for net in &design.nets {
        let _ = write!(out, "    - {}", net.name);
        for pin in &net.pins {
            match pin {
                NetPin::Port(index) => {
                    let _ = write!(out, " ( PIN {} )", design.pins[*index].name);
                }
                NetPin::Cell { component, pin } => {
                    let _ = write!(out, " ( {} {pin} )", design.components[*component].name);
                }
            }
        }
        let _ = writeln!(
            out,
            " + USE {} ;",
            if net.is_clock { "CLOCK" } else { "SIGNAL" }
        );
    }
    let _ = writeln!(out, "END NETS");
    let _ = writeln!(out, "END DESIGN");
    out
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
        Orient::FW => (-y, -x),
        Orient::FE => (y, x),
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
    };
    // Pins name their nets before the nets are read
    let mut pin_nets: Vec<String> = Vec::new();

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
                pins(&mut r, &mut design, &mut pin_nets)?;
            }
            "NETS" => {
                r.skip_statement()?;
                nets(&mut r, &mut design, lef)?;
            }
            "END" => {
                // END DESIGN
                r.next()?;
            }
            // Sections placement does not use
            "VIAS"
            | "NONDEFAULTRULES"
            | "REGIONS"
            | "SPECIALNETS"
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

fn pins(r: &mut Reader, design: &mut Design, pin_nets: &mut Vec<String>) -> Result<()> {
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
        // Power pins are not ends of signal nets
        if !special {
            design.pins.push(pin);
            pin_nets.push(net);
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
