//! The placement database: rows, components, pins and nets
//!
//! Every length is in database units (`dbu` of them to a micron), as DEF
//! has them. A component's position is the lower left corner of its
//! outline as placed.

use super::lef::{Lef, PinUse};
use super::{AsicError, Result};
use crate::collections::{HashMap, HashMapExt};

/// How a component is turned. Standard cells in rows use the four
/// orientations that keep the outline upright; the other four DEF has
/// (quarter turns) are kept only so a file holding them reads.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Orient {
    /// As drawn
    N,
    /// Turned half round
    S,
    /// Mirrored left to right
    FN,
    /// Mirrored top to bottom
    FS,
    W,
    E,
    FW,
    FE,
}

impl Orient {
    pub fn name(self) -> &'static str {
        match self {
            Orient::N => "N",
            Orient::S => "S",
            Orient::FN => "FN",
            Orient::FS => "FS",
            Orient::W => "W",
            Orient::E => "E",
            Orient::FW => "FW",
            Orient::FE => "FE",
        }
    }

    pub fn from_name(name: &str) -> Option<Self> {
        Some(match name {
            "N" => Orient::N,
            "S" => Orient::S,
            "FN" => Orient::FN,
            "FS" => Orient::FS,
            "W" => Orient::W,
            "E" => Orient::E,
            "FW" => Orient::FW,
            "FE" => Orient::FE,
            _ => return None,
        })
    }

    /// Top and bottom swapped relative to the drawing
    pub fn is_upside_down(self) -> bool {
        matches!(self, Orient::S | Orient::FS)
    }

    /// Left and right swapped relative to the drawing
    pub fn is_mirrored(self) -> bool {
        matches!(self, Orient::S | Orient::FN)
    }

    /// The same orientation mirrored left to right
    pub fn mirrored(self) -> Self {
        match self {
            Orient::N => Orient::FN,
            Orient::FN => Orient::N,
            Orient::S => Orient::FS,
            Orient::FS => Orient::S,
            other => other,
        }
    }

    /// Where a rectangle of a cell `width` by `height` as drawn lies,
    /// from the lower left corner of the cell as placed in this
    /// orientation (DEF's rule: the turned cell's lower left corner is
    /// its placement point)
    pub fn turned(
        self,
        (width, height): (i64, i64),
        (x0, y0, x1, y1): (i64, i64, i64, i64),
    ) -> (i64, i64, i64, i64) {
        match self {
            Orient::N => (x0, y0, x1, y1),
            Orient::S => (width - x1, height - y1, width - x0, height - y0),
            Orient::FN => (width - x1, y0, width - x0, y1),
            Orient::FS => (x0, height - y1, x1, height - y0),
            Orient::W => (height - y1, x0, height - y0, x1),
            Orient::E => (y0, width - x1, y1, width - x0),
            Orient::FW => (y0, x0, y1, x1),
            Orient::FE => (height - y1, width - x1, height - y0, width - x0),
        }
    }

    /// A quarter turn, which a standard cell row never holds
    pub fn is_quarter_turn(self) -> bool {
        matches!(self, Orient::W | Orient::E | Orient::FW | Orient::FE)
    }
}

/// Whether a component has a place, and whether placement may change it
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Status {
    Unplaced,
    Placed,
    /// Placed where it must stay (a well tap)
    Fixed,
}

/// A cell instance
#[derive(Debug, Clone)]
pub struct Component {
    pub name: String,
    /// The library cell
    pub cell: String,
    pub x: i64,
    pub y: i64,
    pub orient: Orient,
    pub status: Status,
    /// The cell's outline, from the LEF
    pub width: i64,
    pub height: i64,
    /// Not in the netlist: put in by the floorplan (a well tap)
    pub physical_only: bool,
}

impl Component {
    /// Where a rectangle of the cell as drawn (design units) lies on
    /// the chip
    pub fn placed(&self, rect: (i64, i64, i64, i64)) -> (i64, i64, i64, i64) {
        let (a, b, c, d) = self.orient.turned((self.width, self.height), rect);
        (self.x + a, self.y + b, self.x + c, self.y + d)
    }

    /// The box the cell covers on the chip
    pub fn covers(&self) -> (i64, i64, i64, i64) {
        self.placed((0, 0, self.width, self.height))
    }
}

/// A row of placement sites
#[derive(Debug, Clone)]
pub struct Row {
    pub name: String,
    pub site: String,
    pub x: i64,
    pub y: i64,
    pub orient: Orient,
    /// Number of sites
    pub sites: i64,
    /// Width of a site
    pub step: i64,
    /// Height of the row
    pub height: i64,
}

impl Row {
    /// The x just past the row's last site
    pub fn end(&self) -> i64 {
        self.x + self.sites * self.step
    }
}

/// The routing tracks of one layer in one direction
#[derive(Debug, Clone)]
pub struct Tracks {
    pub layer: String,
    /// Tracks at fixed x (vertical wires); at fixed y otherwise
    pub at_x: bool,
    pub start: i64,
    pub count: i64,
    pub step: i64,
}

/// A port of the design: where a net leaves the chip
#[derive(Debug, Clone)]
pub struct Pin {
    pub name: String,
    pub net: usize,
    pub is_input: bool,
    /// The pin's metal: layer, and a rectangle relative to its position
    pub layer: String,
    pub shape: (i64, i64, i64, i64),
    pub x: i64,
    pub y: i64,
    pub placed: bool,
}

/// One end of a net
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum NetPin {
    /// A pin of a component
    Cell { component: usize, pin: String },
    /// A port of the design
    Port(usize),
}

/// A net
#[derive(Debug, Clone)]
pub struct Net {
    pub name: String,
    pub pins: Vec<NetPin>,
    /// Carries a clock: some cell reads it on a clock pin
    pub is_clock: bool,
    /// How much its wire counts beside other nets' when cells are placed:
    /// 1 for every net when only wirelength matters, more for a net on a
    /// path with little time to spare
    pub weight: f64,
}

/// A design being placed
#[derive(Debug, Clone)]
pub struct Design {
    pub name: String,
    /// Database units per micron
    pub dbu: i64,
    /// The chip's outline: x0, y0, x1, y1
    pub die: (i64, i64, i64, i64),
    pub rows: Vec<Row>,
    pub tracks: Vec<Tracks>,
    pub components: Vec<Component>,
    pub pins: Vec<Pin>,
    pub nets: Vec<Net>,
    /// The power grid, once it is laid (or read from a DEF that has one)
    pub power: Option<super::power::PowerGrid>,
    /// The pad ring round the core, when the design is a chip with
    /// pads: its cells are no components of the design
    pub ring: Option<super::pads::Ring>,
}

/// One end of a net as placement sees it: what it is on, and where on it
#[derive(Debug, Clone, Copy)]
pub struct Terminal {
    /// Index of the component, or of the port when `is_port`
    pub index: usize,
    pub is_port: bool,
    /// The pin's middle relative to the lower left corner of the cell as
    /// drawn (zero for a port)
    pub dx: i64,
    pub dy: i64,
}

/// Every net's ends, with pin positions looked up once
#[derive(Debug, Clone)]
pub struct Terminals {
    /// Per net
    pub nets: Vec<Vec<Terminal>>,
    /// Per component: the nets it is on (each once)
    pub nets_of: Vec<Vec<usize>>,
}

impl Terminals {
    pub fn of(design: &Design, lef: &Lef) -> Self {
        let mut nets_of = vec![Vec::new(); design.components.len()];
        let nets = design
            .nets
            .iter()
            .enumerate()
            .map(|(n, net)| {
                net.pins
                    .iter()
                    .map(|pin| match pin {
                        NetPin::Port(index) => Terminal {
                            index: *index,
                            is_port: true,
                            dx: 0,
                            dy: 0,
                        },
                        NetPin::Cell { component, pin } => {
                            let c = &design.components[*component];
                            let center = lef
                                .macros
                                .get(&c.cell)
                                .and_then(|m| m.pins.get(pin))
                                .and_then(|p| p.center());
                            let (dx, dy) = match center {
                                Some((x, y)) => (design.to_dbu(x), design.to_dbu(y)),
                                None => (c.width / 2, c.height / 2),
                            };
                            if nets_of[*component].last() != Some(&n) {
                                nets_of[*component].push(n);
                            }
                            Terminal {
                                index: *component,
                                is_port: false,
                                dx,
                                dy,
                            }
                        }
                    })
                    .collect()
            })
            .collect();
        Terminals { nets, nets_of }
    }

    /// Where a terminal is in the design as placed
    pub fn position(&self, design: &Design, terminal: &Terminal) -> (i64, i64) {
        if terminal.is_port {
            let pin = &design.pins[terminal.index];
            return (pin.x, pin.y);
        }
        let c = &design.components[terminal.index];
        let dx = if c.orient.is_mirrored() {
            c.width - terminal.dx
        } else {
            terminal.dx
        };
        let dy = if c.orient.is_upside_down() {
            c.height - terminal.dy
        } else {
            terminal.dy
        };
        (c.x + dx, c.y + dy)
    }

    /// Half the perimeter of the box around a net's ends
    pub fn net_hpwl(&self, design: &Design, net: usize) -> i64 {
        let mut ends = self.nets[net].iter().map(|t| self.position(design, t));
        let Some((x, y)) = ends.next() else {
            return 0;
        };
        let (mut x0, mut x1, mut y0, mut y1) = (x, x, y, y);
        for (x, y) in ends {
            x0 = x0.min(x);
            x1 = x1.max(x);
            y0 = y0.min(y);
            y1 = y1.max(y);
        }
        (x1 - x0) + (y1 - y0)
    }

    /// The design's wirelength estimate: the sum over its nets
    pub fn hpwl(&self, design: &Design) -> i64 {
        (0..self.nets.len())
            .map(|net| self.net_hpwl(design, net))
            .sum()
    }
}

impl Design {
    /// A length in microns in the design's database units
    pub fn to_dbu(&self, microns: f64) -> i64 {
        (microns * self.dbu as f64).round() as i64
    }

    /// The box around the rows: x0, y0, x1, y1
    pub fn core(&self) -> (i64, i64, i64, i64) {
        let x0 = self.rows.iter().map(|r| r.x).min().unwrap_or(0);
        let y0 = self.rows.iter().map(|r| r.y).min().unwrap_or(0);
        let x1 = self.rows.iter().map(Row::end).max().unwrap_or(0);
        let y1 = self.rows.iter().map(|r| r.y + r.height).max().unwrap_or(0);
        (x0, y0, x1, y1)
    }

    /// Half-perimeter wirelength of all nets, in database units
    pub fn hpwl(&self, lef: &Lef) -> i64 {
        Terminals::of(self, lef).hpwl(self)
    }

    /// Area of the movable cells over the row area the fixed ones leave
    pub fn utilization(&self) -> f64 {
        let rows: i64 = self.rows.iter().map(|r| r.sites * r.step * r.height).sum();
        let (mut fixed, mut movable) = (0, 0);
        for c in &self.components {
            if c.status == Status::Fixed {
                fixed += c.width * c.height;
            } else {
                movable += c.width * c.height;
            }
        }
        if rows > fixed {
            movable as f64 / (rows - fixed) as f64
        } else {
            f64::INFINITY
        }
    }

    /// The design of a netlist, nothing placed: its components (sized from
    /// the LEF), ports and nets
    pub fn from_netlist(
        netlist: &skalp_lir::pdk_netlist::PhysicalNetlist,
        lef: &Lef,
    ) -> Result<Self> {
        let mut missing: Vec<&str> = Vec::new();
        let mut components = Vec::with_capacity(netlist.instances.len());
        let mut nets: Vec<Net> = netlist
            .nets
            .iter()
            .map(|name| Net {
                name: name.clone(),
                pins: Vec::new(),
                is_clock: false,
                weight: 1.0,
            })
            .collect();
        let pins = netlist
            .ports
            .iter()
            .enumerate()
            .map(|(index, port)| {
                nets[port.net].pins.push(NetPin::Port(index));
                Pin {
                    name: port.name.clone(),
                    net: port.net,
                    is_input: port.is_input,
                    layer: String::new(),
                    shape: (0, 0, 0, 0),
                    x: 0,
                    y: 0,
                    placed: false,
                }
            })
            .collect();
        let mut problems: Vec<String> = Vec::new();
        for (index, instance) in netlist.instances.iter().enumerate() {
            let Some(cell) = lef.macros.get(&instance.cell) else {
                if !missing.contains(&instance.cell.as_str()) {
                    missing.push(&instance.cell);
                }
                continue;
            };
            if !cell.is_standard_cell() {
                problems.push(format!(
                    "`{}` is not a standard cell, and only those are placed",
                    cell.name
                ));
            }
            for (pin, net) in &instance.connections {
                match cell.pins.get(pin) {
                    Some(p) => {
                        if p.pin_use == PinUse::Clock || instance.clock.as_ref() == Some(pin) {
                            nets[*net].is_clock = true;
                        }
                    }
                    None => problems.push(format!(
                        "cell `{}` has no pin `{pin}` in the LEF",
                        cell.name
                    )),
                }
                nets[*net].pins.push(NetPin::Cell {
                    component: index,
                    pin: pin.clone(),
                });
            }
            components.push(Component {
                name: instance.name.clone(),
                cell: instance.cell.clone(),
                x: 0,
                y: 0,
                orient: Orient::N,
                status: Status::Unplaced,
                width: lef.dbu(cell.width),
                height: lef.dbu(cell.height),
                physical_only: false,
            });
        }
        if !missing.is_empty() {
            problems.push(format!(
                "the LEF files describe no cell named {}",
                missing
                    .iter()
                    .map(|name| format!("`{name}`"))
                    .collect::<Vec<_>>()
                    .join(", ")
            ));
        }
        if !problems.is_empty() {
            problems.sort();
            problems.dedup();
            return Err(AsicError::Design(problems.join("\n")));
        }
        Ok(Design {
            name: netlist.name.clone(),
            dbu: lef.dbu_per_micron,
            die: (0, 0, 0, 0),
            rows: Vec::new(),
            tracks: Vec::new(),
            components,
            pins,
            nets,
            power: None,
            ring: None,
        })
    }

    /// Index of every component by name
    pub fn component_index(&self) -> HashMap<&str, usize> {
        let mut index = HashMap::with_capacity(self.components.len());
        for (i, c) in self.components.iter().enumerate() {
            index.insert(c.name.as_str(), i);
        }
        index
    }
}
