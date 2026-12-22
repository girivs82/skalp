//! Hard IP blocks configured over the configuration bus: the PCIe controller
//! (Lattice's `PCIELL` primitive), the SERDES quads (`PCSX4`) and each
//! quad's reference clock mux (`PCSREFMUX`).
//!
//! Everything device-specific comes from the device data:
//! - the blocks' fabric pins are the fixed connections (`conns`) of their
//!   tiles: a pin wire `J<pin>_<core><n>` connects to a CIB wire, inputs
//!   from it, outputs into it ([`sites`]); an input fed from a `JCLK` wire,
//!   or an output feeding a device-global wire, is on the clock network;
//! - the inputs a design must hold low, `tied_inputs.json`
//!   ([`super::tied_inputs`]), by primitive port;
//! - the hard-wired pairs between the blocks, `fixed_pairs.json`, which are
//!   not routed;
//! - the primitives' port facts, `primitive_ports.json`: buses numbered
//!   from an offset, the dedicated pads, and the ports with no known wire;
//! - the register IP types and their setting defaults ([`super::ipblock`]).
//!
//! What SKALP knows is how a Nexus device names these blocks: the controller
//! is `PCIELL_CORE_PCIELL0` in the `PCIE_LL` tile; lane `n` of the SERDES is
//! `PCS_CORE_PCS<n>` in tile `PCS_<n>`, four lanes to a quad; a quad's
//! reference clock mux is `PCSREFMUX8_CORE_PCSREFMUX<q>` in the quad's first
//! lane tile, its pins named after the quad (`Q<q>CLK`). A `PCSX4` port
//! `CH<k>_<pin>` is lane `k` of its quad's `<pin>`, and a port without the
//! prefix is a quad pin on the first lane's block. A `fixed_pairs.json`
//! entry's `lane` is the device's lane number at its SERDES end.

use super::prjoxide_graph::{load_tiletype, TileBitsDb};
use super::prjoxide_load::PrjoxideTile;
use skalp_lir::gate_netlist::{Cell, CellId, GateNetId, GateNetlist};
use std::collections::{BTreeMap, BTreeSet, HashMap};
use std::path::Path;

/// First router pin number of a block's routed pins that are not clocks:
/// the pins of a [`Kind`] are numbered from here in [`HardIp::pins`] order
/// (clock pins from [`crate::device::HARD_CLOCK_PIN_BASE`] instead).
pub const ROUTER_PIN_BASE: usize = 1000;

/// Lanes in a SERDES quad.
pub const LANES_PER_QUAD: u32 = 4;

/// The parameter that puts a block on a named site ([`Site::name`]).
pub const LOC_PARAM: &str = "LOC";

/// The kinds of block.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, PartialOrd, Ord)]
pub enum Kind {
    /// The PCIe controller (`PCIELL`)
    PcieController,
    /// A SERDES quad (`PCSX4`)
    SerdesQuad,
    /// A SERDES quad's reference clock mux (`PCSREFMUX`)
    RefclkMux,
}

impl Kind {
    /// The vendor primitive that places this kind of block.
    pub fn primitive(self) -> &'static str {
        match self {
            Kind::PcieController => "PCIELL",
            Kind::SerdesQuad => "PCSX4",
            Kind::RefclkMux => "PCSREFMUX",
        }
    }

    /// The block type the device data's `tied_inputs.json` and
    /// `fixed_pairs.json` name.
    fn block_type(self) -> &'static str {
        match self {
            Kind::PcieController => "PCIELL_CORE",
            Kind::SerdesQuad => "PCS_CORE",
            Kind::RefclkMux => "PCSREFMUX8_CORE",
        }
    }

    /// Whether blocks of this kind belong to a SERDES quad.
    pub fn on_quad(self) -> bool {
        !matches!(self, Kind::PcieController)
    }

    const ALL: [Kind; 3] = [Kind::PcieController, Kind::SerdesQuad, Kind::RefclkMux];
}

/// The kind of block a cell is, if it is one.
pub fn kind_of(cell: &Cell) -> Option<Kind> {
    let name = cell
        .cell_type
        .strip_prefix("BLACKBOX_")
        .unwrap_or(&cell.cell_type);
    Kind::ALL.into_iter().find(|k| k.primitive() == name)
}

/// A plain buffer synthesis may leave on a connection.
fn is_buffer(cell: &Cell) -> bool {
    use skalp_lir::tech_library::CellFunction;
    matches!(
        cell.function,
        Some(CellFunction::Buf) | Some(CellFunction::ClkBuf)
    ) && cell.inputs.len() == 1
        && cell.outputs.len() == 1
        && cell.clock.is_none()
}

/// The kind of block a device data block type is.
fn kind_of_block_type(block: &str) -> Option<Kind> {
    Kind::ALL.into_iter().find(|k| k.block_type() == block)
}

/// A reference clock mux pin without the quad its name starts with
/// (`Q0CLKSEL0` is `CLKSEL0`): the primitive's ports do not name the quad.
fn without_quad(pin: &str) -> &str {
    let Some(rest) = pin.strip_prefix('Q') else {
        return pin;
    };
    let digits = rest.chars().take_while(char::is_ascii_digit).count();
    if digits == 0 || digits == rest.len() {
        return pin;
    }
    &rest[digits..]
}

/// One pin of a block: the tile that names its wire and the wire's name
/// there, its direction, and whether it is on the clock network.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct SitePin {
    pub x: u32,
    pub y: u32,
    pub wire: String,
    pub output: bool,
    pub clock: bool,
}

/// One block of the device.
#[derive(Debug, Clone)]
pub struct Site {
    pub kind: Kind,
    /// The quad number (0 for the controller)
    pub index: u32,
    /// The tile its BEL is in: the controller's tile, a quad's first lane's
    pub x: u32,
    pub y: u32,
    /// Its name: `PCIELL`, `PCSX4_Q<q>`, `PCSREFMUX_Q<q>`
    pub name: String,
    /// Its pins by the name the primitive's port gives them
    pub pins: BTreeMap<String, SitePin>,
    /// The tiles of the block (prjoxide tile names): the controller's tile,
    /// a quad's four lane tiles in lane order, a mux's quad's first lane tile
    pub tiles: Vec<PrjoxideTile>,
}

/// A pin wire of a core in a tile's connections: (pin, instance number).
fn core_pin<'a>(wire: &'a str, core: &str) -> Option<(&'a str, u32)> {
    let base = wire.rsplit_once(':').map_or(wire, |(_, b)| b);
    if base.len() != wire.len() {
        return None;
    }
    let rest = base.strip_prefix('J')?;
    let marker = format!("_{core}");
    let at = rest.rfind(&marker)?;
    let number = rest[at + marker.len()..].parse().ok()?;
    Some((&rest[..at], number))
}

/// The pins of `core` in a tile type's connections, by (pin, instance).
fn core_pins(db: &TileBitsDb, core: &str) -> BTreeMap<(String, u32), (String, bool, bool)> {
    let mut pins = BTreeMap::new();
    for (dst, src) in db.conns() {
        if let Some((pin, n)) = core_pin(dst, core) {
            let clock = src
                .rsplit(':')
                .next()
                .is_some_and(|w| w.starts_with("JCLK"));
            pins.insert((pin.to_string(), n), (dst.to_string(), false, clock));
        } else if let Some((pin, n)) = core_pin(src, core) {
            let clock = dst.starts_with("G:");
            pins.entry((pin.to_string(), n))
                .or_insert((src.to_string(), true, clock));
        }
    }
    pins
}

/// The lane number of a SERDES lane tile type (`PCS_<n>`).
pub fn lane_of_tile(tiletype: &str) -> Option<u32> {
    tiletype.strip_prefix("PCS_")?.parse().ok()
}

/// Every block of a device whose tiles are `tiles`.
pub fn sites(db_root: &Path, family: &str, tiles: &[PrjoxideTile]) -> Result<Vec<Site>, String> {
    let mut dbs: BTreeMap<String, Option<TileBitsDb>> = BTreeMap::new();
    let mut db_of = |tiletype: &str| -> Result<Option<TileBitsDb>, String> {
        if !dbs.contains_key(tiletype) {
            let loaded = load_tiletype(db_root, family, tiletype)?;
            dbs.insert(tiletype.to_string(), loaded);
        }
        Ok(dbs.get(tiletype).cloned().flatten())
    };
    let mut sites = Vec::new();
    let site_pin = |tile: &PrjoxideTile, (wire, output, clock): (String, bool, bool)| SitePin {
        x: tile.x,
        y: tile.y,
        wire,
        output,
        clock,
    };

    // The PCIe controller
    for tile in tiles.iter().filter(|t| t.tiletype == "PCIE_LL") {
        let Some(db) = db_of(&tile.tiletype)? else {
            continue;
        };
        let pins: BTreeMap<String, SitePin> = core_pins(&db, "PCIELL_CORE_PCIELL")
            .into_iter()
            .map(|((pin, _), at)| (pin, site_pin(tile, at)))
            .collect();
        if pins.is_empty() {
            continue;
        }
        sites.push(Site {
            kind: Kind::PcieController,
            index: 0,
            x: tile.x,
            y: tile.y,
            name: "PCIELL".to_string(),
            pins,
            tiles: vec![tile.clone()],
        });
    }

    // SERDES quads: four lane tiles each, and the quad's reference clock mux
    let mut lanes: BTreeMap<u32, &PrjoxideTile> = BTreeMap::new();
    for tile in tiles {
        if let Some(lane) = lane_of_tile(&tile.tiletype) {
            lanes.insert(lane, tile);
        }
    }
    let quads: BTreeSet<u32> = lanes.keys().map(|l| l / LANES_PER_QUAD).collect();
    for quad in quads {
        let first = quad * LANES_PER_QUAD;
        let quad_tiles: Vec<&PrjoxideTile> = (first..first + LANES_PER_QUAD)
            .filter_map(|l| lanes.get(&l).copied())
            .collect();
        if quad_tiles.len() != LANES_PER_QUAD as usize {
            continue;
        }
        let mut pins = BTreeMap::new();
        let mut mux_pins = BTreeMap::new();
        for (k, tile) in quad_tiles.iter().enumerate() {
            let lane = first + k as u32;
            let Some(db) = db_of(&tile.tiletype)? else {
                continue;
            };
            for ((pin, n), at) in core_pins(&db, "PCS_CORE_PCS") {
                if n != lane {
                    continue;
                }
                let at = site_pin(tile, at);
                pins.insert(format!("CH{k}_{pin}"), at.clone());
                // The first lane's block also holds the quad's own pins,
                // which the primitive names without a lane
                if k == 0 {
                    pins.insert(pin, at);
                }
            }
            if k == 0 {
                for ((pin, n), at) in core_pins(&db, "PCSREFMUX8_CORE_PCSREFMUX") {
                    if n == quad {
                        mux_pins.insert(without_quad(&pin).to_string(), site_pin(tile, at));
                    }
                }
            }
        }
        if pins.is_empty() {
            continue;
        }
        let (x, y) = (quad_tiles[0].x, quad_tiles[0].y);
        sites.push(Site {
            kind: Kind::SerdesQuad,
            index: quad,
            x,
            y,
            name: format!("PCSX4_Q{quad}"),
            pins,
            tiles: quad_tiles.iter().map(|&t| t.clone()).collect(),
        });
        if !mux_pins.is_empty() {
            sites.push(Site {
                kind: Kind::RefclkMux,
                index: quad,
                x,
                y,
                name: format!("PCSREFMUX_Q{quad}"),
                pins: mux_pins,
                tiles: vec![quad_tiles[0].clone()],
            });
        }
    }
    Ok(sites)
}

/// One hard-wired connection between two blocks' ports, from the device
/// data.
#[derive(Debug, Clone, PartialEq, Eq, serde::Deserialize)]
pub struct FixedPair {
    /// The port of the block the pair is listed under
    pub pin: String,
    /// `in` or `out`, at `pin`
    pub dir: String,
    /// The block type at the other end
    pub to: String,
    /// The other end's port
    pub to_pin: String,
    /// The device's lane number at the SERDES end, if the pin is a lane's
    #[serde(default)]
    pub lane: Option<u32>,
}

/// The device data's hard-wired pairs (`fixed_pairs.json`) by block type.
fn load_fixed_pairs(
    db_root: &Path,
    family: &str,
) -> Result<BTreeMap<String, Vec<FixedPair>>, String> {
    let path = db_root.join(family).join("fixed_pairs.json");
    let text = match std::fs::read_to_string(&path) {
        Ok(text) => text,
        Err(e) if e.kind() == std::io::ErrorKind::NotFound => return Ok(BTreeMap::new()),
        Err(e) => return Err(format!("{}: {e}", path.display())),
    };
    let file: BTreeMap<String, serde_json::Value> =
        serde_json::from_str(&text).map_err(|e| format!("{}: {e}", path.display()))?;
    let mut out = BTreeMap::new();
    for (block, pairs) in file {
        if block.starts_with('_') {
            continue;
        }
        let pairs: Vec<FixedPair> = serde_json::from_value(pairs)
            .map_err(|e| format!("{}: block {block}: {e}", path.display()))?;
        out.insert(block, pairs);
    }
    Ok(out)
}

/// The other end of a hard-wired port.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct FixedEnd {
    /// The kind of block at the other end
    pub kind: Kind,
    /// Its port there
    pub port: String,
    /// The quad the wire is on: every quad block at either end must be on
    /// it. `None`: the two ends are on the same quad.
    pub quad: Option<u32>,
}

/// A family's hard IP blocks and what the device data says of their pins.
#[derive(Debug, Clone, Default)]
pub struct HardIp {
    sites: Vec<Site>,
    /// Per kind: every routed pin, in router pin order
    pins: BTreeMap<Kind, Vec<String>>,
    /// Per kind: the routed pins on the clock network
    clock_pins: BTreeMap<Kind, BTreeSet<String>>,
    /// Per kind: the pins a design must hold low, in name order
    tied_low: BTreeMap<Kind, Vec<String>>,
    /// Per kind: the hard-wired ports, each with the other end
    fixed: BTreeMap<Kind, BTreeMap<String, FixedEnd>>,
    /// Per kind: buses whose bit `i` is the block's pin `i + offset`, by bus
    /// name (without a lane prefix)
    bus_offset: BTreeMap<Kind, BTreeMap<String, usize>>,
    /// Per kind: the dedicated pads, each with whether it is an output
    pads: BTreeMap<Kind, BTreeMap<String, bool>>,
    /// Per kind: ports (or buses) the device data knows no wire for
    unmapped: BTreeMap<Kind, BTreeSet<String>>,
    /// The quad the controller's lanes are hard-wired to
    controller_quad: Option<u32>,
}

/// A primitive's port facts in the device data (`primitive_ports.json`).
/// Names with `CH<k>_` stand for every lane of a quad.
#[derive(Debug, Default, serde::Deserialize)]
struct PrimitivePorts {
    #[serde(default)]
    bus_offset: BTreeMap<String, usize>,
    /// Dedicated pads: `input` or `output`
    #[serde(default)]
    pads: BTreeMap<String, String>,
    #[serde(default)]
    unmapped_outputs: Vec<String>,
    #[serde(default)]
    unmapped_inputs: Vec<String>,
}

/// The lane placeholder of `primitive_ports.json` names.
const ANY_LANE: &str = "CH<k>_";

/// The ports a `primitive_ports.json` name stands for.
fn lane_names(name: &str) -> Vec<String> {
    match name.strip_prefix(ANY_LANE) {
        Some(rest) => (0..LANES_PER_QUAD)
            .map(|k| format!("CH{k}_{rest}"))
            .collect(),
        None => vec![name.to_string()],
    }
}

/// The device data's port facts per kind of block.
fn load_primitive_ports(
    db_root: &Path,
    family: &str,
) -> Result<BTreeMap<Kind, PrimitivePorts>, String> {
    let path = db_root.join(family).join("primitive_ports.json");
    let text = match std::fs::read_to_string(&path) {
        Ok(text) => text,
        Err(e) if e.kind() == std::io::ErrorKind::NotFound => return Ok(BTreeMap::new()),
        Err(e) => return Err(format!("{}: {e}", path.display())),
    };
    let file: BTreeMap<String, serde_json::Value> =
        serde_json::from_str(&text).map_err(|e| format!("{}: {e}", path.display()))?;
    let mut out = BTreeMap::new();
    for (name, ports) in file {
        let Some(kind) = Kind::ALL.into_iter().find(|k| k.primitive() == name) else {
            continue;
        };
        let ports: PrimitivePorts = serde_json::from_value(ports)
            .map_err(|e| format!("{}: {name}: {e}", path.display()))?;
        out.insert(kind, ports);
    }
    Ok(out)
}

/// A port's lane prefix (`CH<k>_`) and the rest of its name.
pub fn split_lane(port: &str) -> (&str, &str) {
    let lane_len = port
        .strip_prefix("CH")
        .and_then(|rest| {
            let digits = rest.chars().take_while(char::is_ascii_digit).count();
            (digits > 0 && rest[digits..].starts_with('_')).then_some(2 + digits + 1)
        })
        .unwrap_or(0);
    port.split_at(lane_len)
}

/// The lane number of a port's `CH<k>_` prefix.
pub fn lane_of_port(port: &str) -> Option<u32> {
    let (prefix, _) = split_lane(port);
    prefix.strip_prefix("CH")?.strip_suffix('_')?.parse().ok()
}

/// One end of a hard-wired connection in a design.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
struct LinkEnd {
    /// The cell's [`CellId`] number
    cell: u32,
    kind: Kind,
}

/// A hard-wired connection a design makes: its two ends, and the quad the
/// device wires it on (`None`: the same quad at both ends).
#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord)]
struct Link {
    ends: [LinkEnd; 2],
    ports: [String; 2],
    quad: Option<u32>,
}

impl HardIp {
    /// The blocks of a device and their pins, from the device data. A
    /// device without these blocks has none.
    pub fn load(db_root: &Path, family: &str, tiles: &[PrjoxideTile]) -> Result<Self, String> {
        let sites = sites(db_root, family, tiles)?;
        if sites.is_empty() {
            return Ok(Self::default());
        }
        let tied = super::tied_inputs::low_pins(db_root, family)?;
        let pairs = load_fixed_pairs(db_root, family)?;
        let mut hard = Self {
            sites,
            ..Self::default()
        };
        for (kind, ports) in load_primitive_ports(db_root, family)? {
            let offsets = ports
                .bus_offset
                .iter()
                .map(|(bus, &offset)| {
                    let bus = bus.strip_prefix(ANY_LANE).unwrap_or(bus);
                    (split_lane(bus).1.to_string(), offset)
                })
                .collect();
            hard.bus_offset.insert(kind, offsets);
            let pads = hard.pads.entry(kind).or_default();
            for (name, direction) in &ports.pads {
                let output = match direction.as_str() {
                    "input" => false,
                    "output" => true,
                    other => {
                        return Err(format!(
                            "primitive_ports.json: {} pad {name} has direction '{other}', \
                             not input or output",
                            kind.primitive()
                        ))
                    }
                };
                for port in lane_names(name) {
                    pads.insert(port, output);
                }
            }
            let unmapped = hard.unmapped.entry(kind).or_default();
            for name in ports.unmapped_outputs.iter().chain(&ports.unmapped_inputs) {
                unmapped.extend(lane_names(name));
            }
        }
        // The quad the controller's lanes are wired to
        hard.controller_quad = pairs
            .get(Kind::PcieController.block_type())
            .and_then(|list| list.iter().filter_map(|p| p.lane).min())
            .map(|lane| lane / LANES_PER_QUAD);
        for (block, list) in &pairs {
            let Some(kind) = kind_of_block_type(block) else {
                continue;
            };
            for pair in list {
                let Some(to) = kind_of_block_type(&pair.to) else {
                    continue;
                };
                let name = |k: Kind, pin: &str| match (k, pair.lane) {
                    (Kind::SerdesQuad, Some(lane)) => {
                        format!("CH{}_{pin}", lane % LANES_PER_QUAD)
                    }
                    (Kind::RefclkMux, _) => without_quad(pin).to_string(),
                    _ => pin.to_string(),
                };
                let quad = match pair.lane {
                    Some(lane) => Some(lane / LANES_PER_QUAD),
                    None if kind.on_quad() && to.on_quad() => None,
                    None => hard.controller_quad,
                };
                let (pin, to_pin) = (name(kind, &pair.pin), name(to, &pair.to_pin));
                hard.fixed.entry(kind).or_default().insert(
                    pin.clone(),
                    FixedEnd {
                        kind: to,
                        port: to_pin.clone(),
                        quad,
                    },
                );
                hard.fixed.entry(to).or_default().insert(
                    to_pin,
                    FixedEnd {
                        kind,
                        port: pin,
                        quad,
                    },
                );
            }
        }
        // A hard-wired pin takes its value from the other end, so it is not
        // tied: the fabric cannot reach it
        for (block, low) in &tied {
            let Some(kind) = kind_of_block_type(block) else {
                continue;
            };
            let names: Vec<String> = low
                .iter()
                .map(|p| match kind {
                    Kind::RefclkMux => without_quad(p).to_string(),
                    _ => p.clone(),
                })
                .filter(|p| hard.fixed(kind, p).is_none())
                .collect();
            hard.tied_low.entry(kind).or_default().extend(names);
        }
        for list in hard.tied_low.values_mut() {
            list.sort();
            list.dedup();
        }
        for kind in Kind::ALL {
            let mut routed: BTreeSet<String> = BTreeSet::new();
            let mut clocks: BTreeSet<String> = BTreeSet::new();
            for site in hard.sites.iter().filter(|s| s.kind == kind) {
                for (name, pin) in &site.pins {
                    if hard.fixed(kind, name).is_some() || hard.pad(kind, name).is_some() {
                        continue;
                    }
                    routed.insert(name.clone());
                    if pin.clock {
                        clocks.insert(name.clone());
                    }
                }
            }
            hard.pins.insert(kind, routed.into_iter().collect());
            hard.clock_pins.insert(kind, clocks);
        }
        Ok(hard)
    }

    /// Every block of the device.
    pub fn sites(&self) -> &[Site] {
        &self.sites
    }

    /// Every routed pin of a kind of block, in router pin order.
    pub fn pins(&self, kind: Kind) -> &[String] {
        self.pins.get(&kind).map_or(&[], Vec::as_slice)
    }

    /// The pins of a kind of block a design must hold low.
    pub fn tied_low(&self, kind: Kind) -> &[String] {
        self.tied_low.get(&kind).map_or(&[], Vec::as_slice)
    }

    /// The other end of a hard-wired port of a kind of block.
    pub fn fixed(&self, kind: Kind, port: &str) -> Option<&FixedEnd> {
        self.fixed.get(&kind)?.get(port)
    }

    /// Whether a port of a kind of block is a dedicated pad: `Some(true)`
    /// for an output.
    pub fn pad(&self, kind: Kind, port: &str) -> Option<bool> {
        self.pads.get(&kind)?.get(port).copied()
    }

    /// Router pin number of a pin of a kind of block.
    pub fn router_pin(&self, kind: Kind, pin: &str) -> Option<usize> {
        let index = self.pins(kind).iter().position(|p| p == pin)?;
        let clock = self.clock_pins.get(&kind).is_some_and(|c| c.contains(pin));
        Some(if clock {
            crate::device::HARD_CLOCK_PIN_BASE + index
        } else {
            ROUTER_PIN_BASE + index
        })
    }

    /// The pin of a kind of block behind a router pin number.
    pub fn pin_of_router_pin(&self, kind: Kind, router_pin: usize) -> Option<&str> {
        let pins = self.pins(kind);
        let index = router_pin
            .checked_sub(crate::device::HARD_CLOCK_PIN_BASE)
            .filter(|&i| i < pins.len())
            .or_else(|| {
                router_pin
                    .checked_sub(ROUTER_PIN_BASE)
                    .filter(|&i| i < pins.len())
            })?;
        pins.get(index).map(String::as_str)
    }

    /// The pin a primitive port (`NAME` or a bus bit `NAME[i]`) is, by
    /// the device data's name for it: bit `i` of a bus is pin
    /// `NAME<i + offset>` for the buses the device data numbers from
    /// `offset`.
    pub fn pin_of_port(&self, kind: Kind, port: &str) -> String {
        let Some((name, rest)) = port.split_once('[') else {
            return port.to_string();
        };
        let Ok(bit) = rest.trim_end_matches(']').parse::<usize>() else {
            return super::ddr::port_key(port);
        };
        let (_, bus) = split_lane(name);
        let offset = self
            .bus_offset
            .get(&kind)
            .and_then(|o| o.get(bus))
            .copied()
            .unwrap_or(0);
        format!("{name}{}", bit + offset)
    }

    /// The pin a cell's `index`-th input or output port is.
    pub fn port_pin(&self, cell: &Cell, output: bool, index: usize) -> Option<String> {
        let kind = kind_of(cell)?;
        Some(self.pin_of_port(kind, cell.blackbox_pin(output, index)?))
    }

    /// Every port of a cell, as (whether an output, index, pin).
    fn ports<'a>(&'a self, cell: &'a Cell) -> impl Iterator<Item = (bool, usize, String)> + 'a {
        [false, true].into_iter().flat_map(move |output| {
            (0..).map_while(move |index| Some((output, index, self.port_pin(cell, output, index)?)))
        })
    }

    /// The tied pins a cell does not connect, in the order the inputs the
    /// backend adds for them take ([`skalp_lir::gate_netlist::EXTRA_INPUTS_PARAM`]).
    pub fn missing_tied(&self, cell: &Cell) -> Vec<&str> {
        let Some(kind) = kind_of(cell) else {
            return Vec::new();
        };
        let mut ports: BTreeSet<String> = BTreeSet::new();
        let mut index = 0;
        while let Some(port) = self.port_pin(cell, false, index) {
            ports.insert(port);
            index += 1;
        }
        self.tied_low(kind)
            .iter()
            .filter(|p| !ports.contains(p.as_str()))
            .map(String::as_str)
            .collect()
    }

    /// Router pin of a block cell's `index`-th input, if it is routed: its
    /// own ports first, then the tied pins the backend added.
    pub fn input_router_pin(&self, cell: &Cell, index: usize) -> Option<usize> {
        let kind = kind_of(cell)?;
        let first_added = cell
            .parameters
            .get(skalp_lir::gate_netlist::EXTRA_INPUTS_PARAM)
            .and_then(|v| v.parse::<usize>().ok());
        let pin = match first_added.filter(|&first| index >= first) {
            Some(first) => self.missing_tied(cell).get(index - first)?.to_string(),
            None => self.port_pin(cell, false, index)?,
        };
        if self.fixed(kind, &pin).is_some() || self.pad(kind, &pin).is_some() {
            return None;
        }
        self.router_pin(kind, &pin)
    }

    /// Router pin of a block cell's `index`-th output, if it is routed.
    pub fn output_router_pin(&self, cell: &Cell, index: usize) -> Option<usize> {
        let kind = kind_of(cell)?;
        let pin = self.port_pin(cell, true, index)?;
        if self.fixed(kind, &pin).is_some() || self.pad(kind, &pin).is_some() {
            return None;
        }
        self.router_pin(kind, &pin)
    }

    /// What is wrong with a block cell's ports, for an error: ports that are
    /// neither pins of the block, nor hard-wired, nor pads; ports the device
    /// data knows no wire for; and inputs or outputs on the wrong side.
    pub fn port_problems(&self, cell: &Cell) -> Option<String> {
        let kind = kind_of(cell)?;
        let site = self.sites.iter().find(|s| s.kind == kind)?;
        let unmapped = self.unmapped.get(&kind);
        let mut problems = Vec::new();
        for (output, index, pin) in self.ports(cell) {
            let side = |is_output: bool| if is_output { "an output" } else { "an input" };
            if self.fixed(kind, &pin).is_some() {
                continue;
            }
            if let Some(pad_output) = self.pad(kind, &pin) {
                if pad_output != output {
                    problems.push(format!("{pin} ({} pad of the block)", side(pad_output)));
                }
                continue;
            }
            let bus = cell
                .blackbox_pin(output, index)
                .map_or(pin.as_str(), |p| p.split('[').next().unwrap_or(p));
            if unmapped.is_some_and(|u| u.contains(&pin) || u.contains(bus)) {
                problems.push(format!("{pin} (the device data knows no wire for it)"));
                continue;
            }
            match site.pins.get(&pin) {
                None => problems.push(format!("{pin} (not a fabric pin of the block)")),
                Some(at) if at.output != output => {
                    problems.push(format!("{pin} ({} of the block)", side(at.output)))
                }
                Some(_) => {}
            }
        }
        (!problems.is_empty()).then(|| {
            format!(
                "'{}' ({}) has ports the device data does not describe: {}",
                cell.path,
                kind.primitive(),
                problems.join(", ")
            )
        })
    }

    /// Connects each dedicated pad port of a block straight to its top-level
    /// port, leaving out the I/O buffer synthesis put on the port: the pads
    /// are the block's own, with no fabric I/O between. The pad's `LOC`
    /// goes with the buffer, since the pad's ball is fixed by the block's
    /// site. `None` if nothing changed. A pad port must reach a top-level
    /// port through nothing but that buffer.
    pub fn bypass_dedicated_pads(
        &self,
        netlist: &GateNetlist,
        is_pad: &dyn Fn(&Cell) -> bool,
    ) -> Result<Option<GateNetlist>, String> {
        let mut out = netlist.clone();
        let mut driver_of: HashMap<GateNetId, usize> = HashMap::new();
        let mut readers: HashMap<GateNetId, Vec<usize>> = HashMap::new();
        for (index, cell) in out.cells.iter().enumerate() {
            for &net in &cell.outputs {
                driver_of.insert(net, index);
            }
            for &net in &cell.inputs {
                readers.entry(net).or_default().push(index);
            }
        }
        let mut gone: BTreeSet<usize> = BTreeSet::new();
        let mut enables: Vec<GateNetId> = Vec::new();
        let mut rewire: Vec<(usize, bool, usize, GateNetId)> = Vec::new();
        for (index, cell) in out.cells.iter().enumerate() {
            let Some(kind) = kind_of(cell) else {
                continue;
            };
            for (output, port, pin) in self.ports(cell) {
                let Some(pad_output) = self.pad(kind, &pin) else {
                    continue;
                };
                if pad_output != output {
                    continue; // port_problems reports it
                }
                let net = if output {
                    cell.outputs[port]
                } else {
                    cell.inputs[port]
                };
                let complain = || {
                    let mut reaches: Vec<String> = driver_of
                        .get(&net)
                        .filter(|&&d| d != index)
                        .into_iter()
                        .chain(readers.get(&net).into_iter().flatten())
                        .filter(|&&c| c != index)
                        .map(|&c| format!("'{}' ({})", out.cells[c].path, out.cells[c].cell_type))
                        .collect();
                    if reaches.is_empty() {
                        reaches.push("nothing".to_string());
                    }
                    format!(
                        "'{}' ({}) {pin} is a dedicated pad of the block: connect it \
                         straight to a top-level {} (it reaches {})",
                        cell.path,
                        kind.primitive(),
                        if output { "output" } else { "input" },
                        reaches.join(", ")
                    )
                };
                // Walk to the port through the buffers synthesis left on the
                // connection; the walk passes only nets nothing else uses
                let mut chain: Vec<usize> = Vec::new();
                let mut at = net;
                let port_net = if output {
                    loop {
                        let reading = readers.get(&at).map_or(&[][..], Vec::as_slice);
                        let top = netlist.outputs.contains(&at);
                        match reading {
                            [] if top => break at,
                            [next] if is_buffer(&out.cells[*next]) && !top => {
                                chain.push(*next);
                                at = out.cells[*next].outputs[0];
                            }
                            // The port is the pad's input (the I/O buffer
                            // pass) or its output (the pad insertion pass)
                            [pad]
                                if is_pad(&out.cells[*pad])
                                    && out.cells[*pad].inputs.first() == Some(&at)
                                    && out.cells[*pad].outputs.len() == 1 =>
                            {
                                let pad_cell = &out.cells[*pad];
                                chain.push(*pad);
                                enables.extend(pad_cell.inputs.iter().skip(1).copied());
                                if top {
                                    break at;
                                }
                                if netlist.outputs.contains(&pad_cell.outputs[0]) {
                                    break pad_cell.outputs[0];
                                }
                                return Err(complain());
                            }
                            _ => return Err(complain()),
                        }
                    }
                } else {
                    let mut reader = index;
                    loop {
                        if readers.get(&at).is_some_and(|r| r != &[reader]) {
                            return Err(complain());
                        }
                        let Some(&driver) = driver_of.get(&at) else {
                            if netlist.inputs.contains(&at) {
                                break at;
                            }
                            return Err(complain());
                        };
                        let cell = &out.cells[driver];
                        let pad = is_pad(cell) && cell.inputs.len() == 1;
                        if !pad && !is_buffer(cell) {
                            return Err(complain());
                        }
                        chain.push(driver);
                        reader = driver;
                        at = cell.inputs[0];
                        if pad {
                            if !netlist.inputs.contains(&at) {
                                return Err(complain());
                            }
                            break at;
                        }
                    }
                };
                if port_net != net {
                    rewire.push((index, output, port, port_net));
                }
                gone.extend(chain);
            }
        }
        if gone.is_empty() {
            return Ok(None);
        }
        for (index, output, port, net) in rewire {
            let cell = &mut out.cells[index];
            if output {
                cell.outputs[port] = net;
            } else {
                cell.inputs[port] = net;
            }
        }
        // An output buffer's enable driver goes with it when nothing else
        // reads it
        for net in enables {
            let Some(&driver) = driver_of.get(&net) else {
                continue;
            };
            let still_read = readers
                .get(&net)
                .is_some_and(|r| r.iter().any(|reader| !gone.contains(reader)));
            let cell = &out.cells[driver];
            if !still_read
                && cell.inputs.is_empty()
                && cell.outputs.len() == 1
                && !netlist.outputs.contains(&net)
            {
                gone.insert(driver);
            }
        }
        let mut index = 0;
        out.cells.retain(|_| {
            index += 1;
            !gone.contains(&(index - 1))
        });
        out.rebuild_net_connectivity();
        Ok(Some(out))
    }

    /// The hard-wired connections a design makes, each once. A hard-wired
    /// port may connect only to the port at its other end: the device wires
    /// them to each other and to nothing else.
    fn links(&self, netlist: &GateNetlist) -> Result<Vec<Link>, String> {
        // Every port on each net a hard-wired port is on
        let mut on_net: HashMap<GateNetId, Vec<(usize, bool, usize)>> = HashMap::new();
        for (index, cell) in netlist.cells.iter().enumerate() {
            for (output, nets) in [(false, &cell.inputs), (true, &cell.outputs)] {
                for (port, &net) in nets.iter().enumerate() {
                    on_net.entry(net).or_default().push((index, output, port));
                }
            }
        }
        let mut links = BTreeSet::new();
        for (index, cell) in netlist.cells.iter().enumerate() {
            let Some(kind) = kind_of(cell) else {
                continue;
            };
            for (output, port, pin) in self.ports(cell) {
                let Some(end) = self.fixed(kind, &pin) else {
                    continue;
                };
                let net = if output {
                    cell.outputs[port]
                } else {
                    cell.inputs[port]
                };
                let wrong = |what: String| {
                    format!(
                        "'{}' ({}) {pin} is hard-wired to the {}'s {} and cannot connect to {what}",
                        cell.path,
                        kind.primitive(),
                        end.kind.primitive(),
                        end.port
                    )
                };
                if netlist.inputs.contains(&net) || netlist.outputs.contains(&net) {
                    return Err(wrong("a top-level port".to_string()));
                }
                for &(other, other_output, other_port) in on_net.get(&net).into_iter().flatten() {
                    if (other, other_output, other_port) == (index, output, port) {
                        continue;
                    }
                    let other_cell = &netlist.cells[other];
                    let other_pin = self.port_pin(other_cell, other_output, other_port);
                    let matches = kind_of(other_cell) == Some(end.kind)
                        && other_pin.as_deref() == Some(end.port.as_str())
                        && other_output != output;
                    if !matches {
                        return Err(wrong(format!(
                            "'{}' {}",
                            other_cell.path,
                            other_pin.unwrap_or_else(|| other_cell.cell_type.clone())
                        )));
                    }
                    let mut ends = [
                        (
                            LinkEnd {
                                cell: cell.id.0,
                                kind,
                            },
                            pin.clone(),
                        ),
                        (
                            LinkEnd {
                                cell: other_cell.id.0,
                                kind: end.kind,
                            },
                            end.port.clone(),
                        ),
                    ];
                    ends.sort();
                    let [(a, a_port), (b, b_port)] = ends;
                    links.insert(Link {
                        ends: [a, b],
                        ports: [a_port, b_port],
                        quad: end.quad,
                    });
                }
            }
        }
        Ok(links.into_iter().collect())
    }

    /// Where each block cell of a design goes: the index of its site in
    /// [`HardIp::sites`]. A cell goes to the site its [`LOC_PARAM`] names;
    /// a quad's blocks go to the quad their hard-wired connections are on;
    /// the rest take the first free site of their kind. The controller
    /// needs the quad its lanes are wired to, and every quad its reference
    /// clock mux: Lattice's PCIe IP always places them together, and an
    /// absent mux leaves the quad's clock select inputs floating high.
    pub fn choose_sites(&self, netlist: &GateNetlist) -> Result<HashMap<CellId, usize>, String> {
        let cells: Vec<(&Cell, Kind)> = netlist
            .cells
            .iter()
            .filter_map(|c| Some((c, kind_of(c)?)))
            .collect();
        let mut chosen: HashMap<CellId, usize> = HashMap::new();
        if cells.is_empty() {
            return Ok(chosen);
        }
        for &(cell, kind) in &cells {
            if !self.sites.iter().any(|s| s.kind == kind) {
                return Err(format!(
                    "'{}': this device has no {} block, or the device data does not describe it",
                    cell.path,
                    kind.primitive()
                ));
            }
            if let Some(problem) = self.port_problems(cell) {
                return Err(problem);
            }
        }
        let links = self.links(netlist)?;
        let path = |id: CellId| netlist.get_cell(id).map_or("?", |c| c.path.as_str());
        let mut owner: HashMap<usize, CellId> = HashMap::new();
        let mut take = |chosen: &mut HashMap<CellId, usize>, cell: CellId, site: usize| {
            if let Some(&other) = owner.get(&site) {
                return Err(format!(
                    "'{}' and '{}' both need block {}",
                    path(other),
                    path(cell),
                    self.sites[site].name
                ));
            }
            owner.insert(site, cell);
            chosen.insert(cell, site);
            Ok(())
        };
        let site_of = |kind: Kind, quad: u32| {
            self.sites
                .iter()
                .position(|s| s.kind == kind && s.index == quad)
        };

        // Sites named by the design
        for &(cell, kind) in &cells {
            let Some(loc) = cell.parameters.get(LOC_PARAM) else {
                continue;
            };
            let loc = loc.trim().trim_matches('"');
            let site = self
                .sites
                .iter()
                .position(|s| s.kind == kind && s.name == loc)
                .ok_or_else(|| {
                    let names: Vec<&str> = self
                        .sites
                        .iter()
                        .filter(|s| s.kind == kind)
                        .map(|s| s.name.as_str())
                        .collect();
                    format!(
                        "'{}': {LOC_PARAM} {loc} is not a {} block of this device ({})",
                        cell.path,
                        kind.primitive(),
                        names.join(", ")
                    )
                })?;
            take(&mut chosen, cell.id, site)?;
        }
        // Quads their hard-wired connections are on
        loop {
            let mut placed = false;
            for link in &links {
                for (end, other) in [(0, 1), (1, 0)] {
                    let (cell, kind) = (CellId(link.ends[end].cell), link.ends[end].kind);
                    if !kind.on_quad() || chosen.contains_key(&cell) {
                        continue;
                    }
                    let other = &link.ends[other];
                    let quad = link.quad.or_else(|| {
                        other
                            .kind
                            .on_quad()
                            .then(|| chosen.get(&CellId(other.cell)))
                            .flatten()
                            .map(|&s| self.sites[s].index)
                    });
                    let Some(quad) = quad else {
                        continue;
                    };
                    let site = site_of(kind, quad).ok_or_else(|| {
                        format!(
                            "'{}' is hard-wired to quad {quad}, which this device does not have",
                            path(cell)
                        )
                    })?;
                    take(&mut chosen, cell, site)?;
                    placed = true;
                }
            }
            if !placed {
                break;
            }
        }
        // The rest: the first free site of their kind
        for &(cell, kind) in &cells {
            if chosen.contains_key(&cell.id) {
                continue;
            }
            let site = (0..self.sites.len())
                .find(|&s| self.sites[s].kind == kind && !chosen.values().any(|&c| c == s))
                .ok_or_else(|| {
                    format!(
                        "'{}': this device has no free {} block left",
                        cell.path,
                        kind.primitive()
                    )
                })?;
            take(&mut chosen, cell.id, site)?;
        }

        // Every hard-wired connection on the quad the device wires it on
        for link in &links {
            let quads: Vec<(usize, u32)> = (0..2)
                .filter(|&e| link.ends[e].kind.on_quad())
                .map(|e| (e, self.sites[chosen[&CellId(link.ends[e].cell)]].index))
                .collect();
            let wrong = |e: usize, on: u32, wired: u32| {
                let other = 1 - e;
                format!(
                    "'{}' is on quad {on}, but its {} is hard-wired to '{}' {} on quad {wired}",
                    path(CellId(link.ends[e].cell)),
                    link.ports[e],
                    path(CellId(link.ends[other].cell)),
                    link.ports[other]
                )
            };
            match link.quad {
                Some(wired) => {
                    if let Some(&(e, on)) = quads.iter().find(|&&(_, on)| on != wired) {
                        return Err(wrong(e, on, wired));
                    }
                }
                None => {
                    if let [(_, a), (e, b)] = quads[..] {
                        if a != b {
                            return Err(wrong(e, b, a));
                        }
                    }
                }
            }
        }
        // The controller with its quad, every quad with its mux
        let used = |kind: Kind, quad: u32| {
            chosen
                .values()
                .any(|&s| self.sites[s].kind == kind && self.sites[s].index == quad)
        };
        for &(cell, kind) in &cells {
            let quad = self.sites[chosen[&cell.id]].index;
            let needs = match kind {
                Kind::PcieController => self.controller_quad.map(|q| {
                    (
                        Kind::SerdesQuad,
                        q,
                        "the SERDES quad its lanes are wired to",
                    )
                }),
                Kind::SerdesQuad if site_of(Kind::RefclkMux, quad).is_some() => {
                    Some((Kind::RefclkMux, quad, "its reference clock mux"))
                }
                _ => None,
            };
            if let Some((need, quad, what)) = needs {
                if !used(need, quad) {
                    return Err(format!(
                        "'{}' ({}) needs {what}: add a {} on quad {quad}",
                        cell.path,
                        kind.primitive(),
                        need.primitive()
                    ));
                }
            }
        }
        Ok(chosen)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn core_pin_wires_are_recognised() {
        assert_eq!(
            core_pin(
                "JAUX_POWER_DETECTED0_PCIELL_CORE_PCIELL0",
                "PCIELL_CORE_PCIELL"
            ),
            Some(("AUX_POWER_DETECTED0", 0))
        );
        assert_eq!(
            core_pin("JTXCLK_PCS_CORE_PCS1", "PCS_CORE_PCS"),
            Some(("TXCLK", 1))
        );
        assert_eq!(
            core_pin(
                "JQ0CLKSEL0_PCSREFMUX8_CORE_PCSREFMUX0",
                "PCSREFMUX8_CORE_PCSREFMUX"
            ),
            Some(("Q0CLKSEL0", 0))
        );
        // A wire of another tile, or of another core, is not one
        assert_eq!(core_pin("S1E44:JCIBMUXOUTA4", "PCIELL_CORE_PCIELL"), None);
        assert_eq!(core_pin("JTXCLK_PCS_CORE_PCS1", "PCIELL_CORE_PCIELL"), None);
    }

    #[test]
    fn bus_bits_take_the_device_datas_offset() {
        let mut hard = HardIp::default();
        hard.bus_offset.insert(
            Kind::SerdesQuad,
            [("PIPE_TX_DEEMPH".to_string(), 2)].into_iter().collect(),
        );
        assert_eq!(split_lane("CH1_PIPE_TX_DEEMPH"), ("CH1_", "PIPE_TX_DEEMPH"));
        assert_eq!(split_lane("CHANNEL"), ("", "CHANNEL"));
        assert_eq!(split_lane("CH_X"), ("", "CH_X"));
        assert_eq!(
            hard.pin_of_port(Kind::SerdesQuad, "CH1_PIPE_TX_DEEMPH[0]"),
            "CH1_PIPE_TX_DEEMPH2"
        );
        assert_eq!(
            hard.pin_of_port(Kind::SerdesQuad, "CH1_TXDATA[7]"),
            "CH1_TXDATA7"
        );
        assert_eq!(hard.pin_of_port(Kind::SerdesQuad, "ACTMD"), "ACTMD");
        assert_eq!(
            hard.pin_of_port(Kind::PcieController, "PIPE_TX_DEEMPH[0]"),
            "PIPE_TX_DEEMPH0"
        );
    }

    #[test]
    fn pins_take_their_direction_and_clock_from_the_connections() {
        let db: TileBitsDb = ron::from_str(
            r#"(conns: {
                "JA_PCS_CORE_PCS2": [(from_wire: "S1E1:JCIBMUXOUTC1")],
                "JCK_PCS_CORE_PCS2": [(from_wire: "S1E4:JCLK0")],
                "S1:JF5_CIBTEST": [(from_wire: "JQ_PCS_CORE_PCS2")],
                "G:JX_TMID": [(from_wire: "JCKO_PCS_CORE_PCS2")],
            })"#,
        )
        .expect("parses");
        let pins = core_pins(&db, "PCS_CORE_PCS");
        let get = |p: &str| pins.get(&(p.to_string(), 2)).cloned();
        assert_eq!(get("A"), Some(("JA_PCS_CORE_PCS2".into(), false, false)));
        assert_eq!(get("CK"), Some(("JCK_PCS_CORE_PCS2".into(), false, true)));
        assert_eq!(get("Q"), Some(("JQ_PCS_CORE_PCS2".into(), true, false)));
        assert_eq!(get("CKO"), Some(("JCKO_PCS_CORE_PCS2".into(), true, true)));
    }

    /// The device data's blocks: one controller and two quads on the
    /// LFCPNX-100, with every pin of the PCIe tables.
    #[test]
    fn device_data_blocks() {
        let Some(db) = crate::device::nexus::prjoxide_load::find_database() else {
            eprintln!("PRJOXIDE_DB not found — skipping");
            return;
        };
        let tiles = match crate::device::nexus::prjoxide_load::load_tilegrid(
            &db,
            crate::device::nexus::NexusVariant::Lfcpnx100,
        ) {
            Ok(tiles) => tiles,
            Err(e) => {
                eprintln!("no LFCPNX-100 tiles: {e} — skipping");
                return;
            }
        };
        let hard = HardIp::load(&db, "LFCPNX", &tiles).expect("loads");
        let Some(pcie) = hard.sites().iter().find(|s| s.kind == Kind::PcieController) else {
            eprintln!("no PCIe connections in this database — skipping");
            return;
        };
        assert_eq!(pcie.pins.len(), 797);
        let ckusro = &pcie.pins["LINK0_CKUSRO"];
        assert!(ckusro.output && ckusro.clock);
        let ckusri = &pcie.pins["LINK0_CKUSRI"];
        assert!(!ckusri.output && ckusri.clock);
        let quad = hard
            .sites()
            .iter()
            .find(|s| s.kind == Kind::SerdesQuad && s.index == 0)
            .expect("quad 0");
        assert!(quad.pins.contains_key("CH1_TXCLK"));
        assert!(quad.pins.contains_key("ACTMD"));
        let mux = hard
            .sites()
            .iter()
            .find(|s| s.kind == Kind::RefclkMux && s.index == 0)
            .expect("quad 0's reference clock mux");
        assert!(mux.pins.contains_key("CLKSEL0"));
        assert_eq!((mux.x, mux.y), (quad.x, quad.y));
        // Hard-wired ports are not routed; lane pairs name the lane's port
        let ck250 = hard
            .fixed(Kind::PcieController, "LINK0_CK250I")
            .expect("hard-wired");
        assert_eq!(ck250.kind, Kind::SerdesQuad);
        assert_eq!(ck250.port, "CH0_PIPE_PCLKOUT_LL0");
        assert_eq!(ck250.quad, Some(0));
        let altclk = hard.fixed(Kind::SerdesQuad, "ALTCLKIN").expect("mux clock");
        assert_eq!(
            (altclk.kind, altclk.port.as_str()),
            (Kind::RefclkMux, "CLKOUT")
        );
        assert_eq!(altclk.quad, None);
        // The serial pads are not routed either
        assert_eq!(hard.pad(Kind::SerdesQuad, "CH2_SDRXP"), Some(false));
        assert_eq!(hard.pad(Kind::SerdesQuad, "CH2_SDTXN"), Some(true));
        assert!(hard.router_pin(Kind::SerdesQuad, "CH2_SDRXP").is_none());
        assert!(hard
            .router_pin(Kind::PcieController, "LINK0_CK250I")
            .is_none());
        // Every routed pin has a router pin, clocks on the clock range
        let pin = hard
            .router_pin(Kind::PcieController, "LINK0_CKUSRI")
            .expect("routed");
        assert!(crate::device::is_clock_pin(pin));
        assert_eq!(
            hard.pin_of_router_pin(Kind::PcieController, pin),
            Some("LINK0_CKUSRI")
        );
        assert!(hard.pins(Kind::SerdesQuad).len() < crate::device::HARD_CLOCK_PIN_COUNT);
        assert!(hard.tied_low(Kind::SerdesQuad).len() > 500);
        assert!(hard
            .tied_low(Kind::RefclkMux)
            .iter()
            .any(|i| i == "CLKSEL0"));
    }

    /// A device with one controller wired to lanes 0-3 (quad 0) and two
    /// quads, each with its mux.
    fn two_quads() -> HardIp {
        let pin = |output: bool| SitePin {
            x: 0,
            y: 0,
            wire: String::new(),
            output,
            clock: false,
        };
        let site = |kind: Kind, index: u32, name: &str, pins: &[(&str, bool)]| Site {
            kind,
            index,
            x: index,
            y: 0,
            name: name.to_string(),
            pins: pins.iter().map(|&(p, o)| (p.to_string(), pin(o))).collect(),
            tiles: Vec::new(),
        };
        let mut hard = HardIp {
            sites: vec![
                site(Kind::PcieController, 0, "PCIELL", &[("LINK0_RX", true)]),
                site(Kind::SerdesQuad, 0, "PCSX4_Q0", &[("CH0_TXD", false)]),
                site(Kind::RefclkMux, 0, "PCSREFMUX_Q0", &[("CLK", false)]),
                site(Kind::SerdesQuad, 1, "PCSX4_Q1", &[("CH0_TXD", false)]),
                site(Kind::RefclkMux, 1, "PCSREFMUX_Q1", &[("CLK", false)]),
            ],
            controller_quad: Some(0),
            ..HardIp::default()
        };
        let mut wire = |a: Kind, a_pin: &str, b: Kind, b_pin: &str, quad: Option<u32>| {
            hard.fixed.entry(a).or_default().insert(
                a_pin.to_string(),
                FixedEnd {
                    kind: b,
                    port: b_pin.to_string(),
                    quad,
                },
            );
            hard.fixed.entry(b).or_default().insert(
                b_pin.to_string(),
                FixedEnd {
                    kind: a,
                    port: a_pin.to_string(),
                    quad,
                },
            );
        };
        wire(
            Kind::PcieController,
            "LINK0_CK250I",
            Kind::SerdesQuad,
            "CH0_PCLKOUT",
            Some(0),
        );
        wire(
            Kind::SerdesQuad,
            "ALTCLKIN",
            Kind::RefclkMux,
            "CLKOUT",
            None,
        );
        hard.pads.insert(
            Kind::SerdesQuad,
            [
                ("CH0_SDRXP".to_string(), false),
                ("CH0_SDTXP".to_string(), true),
            ]
            .into_iter()
            .collect(),
        );
        hard
    }

    /// A netlist of black-box cells: (type, path, inputs, outputs, LOC),
    /// each port `(name, net)`.
    #[allow(clippy::type_complexity)]
    fn design(
        cells: &[(&str, &str, &[(&str, u32)], &[(&str, u32)], Option<&str>)],
        inputs: &[u32],
        outputs: &[u32],
    ) -> GateNetlist {
        use skalp_lir::gate_netlist::{GateNet, BLACKBOX_INPUTS_PARAM, BLACKBOX_OUTPUTS_PARAM};
        let mut netlist = GateNetlist::new("top".to_string(), "test".to_string());
        let nets = cells
            .iter()
            .flat_map(|c| c.2.iter().chain(c.3.iter()).map(|p| p.1))
            .chain(inputs.iter().copied())
            .chain(outputs.iter().copied())
            .max()
            .map_or(0, |n| n + 1);
        for n in 0..nets {
            netlist.add_net(GateNet::new(GateNetId(n), format!("n{n}")));
        }
        for (i, (cell_type, path, ins, outs, loc)) in cells.iter().enumerate() {
            let mut cell = Cell::new_comb(
                CellId(i as u32),
                cell_type.to_string(),
                "lfcpnx".to_string(),
                0.0,
                path.to_string(),
                ins.iter().map(|p| GateNetId(p.1)).collect(),
                outs.iter().map(|p| GateNetId(p.1)).collect(),
            );
            if cell_type.starts_with("BLACKBOX_") {
                let names =
                    |ports: &[(&str, u32)]| ports.iter().map(|p| p.0).collect::<Vec<_>>().join(",");
                cell.parameters
                    .insert(BLACKBOX_INPUTS_PARAM.to_string(), names(ins));
                cell.parameters
                    .insert(BLACKBOX_OUTPUTS_PARAM.to_string(), names(outs));
            }
            if let Some(loc) = loc {
                cell.parameters
                    .insert(LOC_PARAM.to_string(), loc.to_string());
            }
            netlist.add_cell(cell);
        }
        netlist.inputs = inputs.iter().map(|&n| GateNetId(n)).collect();
        netlist.outputs = outputs.iter().map(|&n| GateNetId(n)).collect();
        netlist.rebuild_net_connectivity();
        netlist
    }

    fn site_names(hard: &HardIp, netlist: &GateNetlist) -> Result<Vec<String>, String> {
        let chosen = hard.choose_sites(netlist)?;
        Ok(netlist
            .cells
            .iter()
            .filter_map(|c| Some(hard.sites()[*chosen.get(&c.id)?].name.clone()))
            .collect())
    }

    #[test]
    fn blocks_go_to_the_quad_they_are_wired_to() {
        let hard = two_quads();
        // The controller pulls its quad to quad 0, the quad its mux
        let netlist = design(
            &[
                ("BLACKBOX_PCSREFMUX", "mux", &[], &[("CLKOUT", 2)], None),
                (
                    "BLACKBOX_PCSX4",
                    "quad",
                    &[("ALTCLKIN", 2)],
                    &[("CH0_PCLKOUT", 1)],
                    None,
                ),
                ("BLACKBOX_PCIELL", "pcie", &[("LINK0_CK250I", 1)], &[], None),
            ],
            &[],
            &[],
        );
        assert_eq!(
            site_names(&hard, &netlist),
            Ok(vec![
                "PCSREFMUX_Q0".to_string(),
                "PCSX4_Q0".to_string(),
                "PCIELL".to_string()
            ])
        );
        // A quad of its own goes where its LOC says, its mux with it
        let netlist = design(
            &[
                ("BLACKBOX_PCSREFMUX", "mux", &[], &[("CLKOUT", 0)], None),
                (
                    "BLACKBOX_PCSX4",
                    "quad",
                    &[("ALTCLKIN", 0)],
                    &[],
                    Some("PCSX4_Q1"),
                ),
            ],
            &[],
            &[],
        );
        assert_eq!(
            site_names(&hard, &netlist),
            Ok(vec!["PCSREFMUX_Q1".to_string(), "PCSX4_Q1".to_string()])
        );
    }

    #[test]
    fn wrong_hard_wiring_is_refused() {
        let hard = two_quads();
        // The controller's lanes are on quad 0
        let netlist = design(
            &[
                ("BLACKBOX_PCSREFMUX", "mux", &[], &[("CLKOUT", 2)], None),
                (
                    "BLACKBOX_PCSX4",
                    "quad",
                    &[("ALTCLKIN", 2)],
                    &[("CH0_PCLKOUT", 1)],
                    Some("PCSX4_Q1"),
                ),
                ("BLACKBOX_PCIELL", "pcie", &[("LINK0_CK250I", 1)], &[], None),
            ],
            &[],
            &[],
        );
        let err = hard.choose_sites(&netlist).expect_err("wrong quad");
        assert!(err.contains("quad 1") && err.contains("quad 0"), "{err}");
        // A hard-wired port reaches nothing but its other end
        let netlist = design(
            &[
                ("BLACKBOX_PCSREFMUX", "mux", &[], &[("CLKOUT", 2)], None),
                (
                    "BLACKBOX_PCSX4",
                    "quad",
                    &[("ALTCLKIN", 2)],
                    &[("CH0_PCLKOUT", 1)],
                    None,
                ),
                ("BLACKBOX_PCIELL", "pcie", &[("LINK0_CK250I", 1)], &[], None),
                ("LUT4", "fabric", &[("A", 1)], &[], None),
            ],
            &[],
            &[],
        );
        let err = hard
            .choose_sites(&netlist)
            .expect_err("fabric on a hard wire");
        assert!(err.contains("'fabric'"), "{err}");
        // The controller needs its quad, a quad its mux
        let netlist = design(&[("BLACKBOX_PCIELL", "pcie", &[], &[], None)], &[], &[]);
        let err = hard.choose_sites(&netlist).expect_err("no quad");
        assert!(err.contains("PCSX4 on quad 0"), "{err}");
        let netlist = design(&[("BLACKBOX_PCSX4", "quad", &[], &[], None)], &[], &[]);
        let err = hard.choose_sites(&netlist).expect_err("no mux");
        assert!(err.contains("PCSREFMUX on quad 0"), "{err}");
        // Two blocks on one site
        let netlist = design(
            &[
                ("BLACKBOX_PCIELL", "a", &[], &[], None),
                ("BLACKBOX_PCIELL", "b", &[], &[], None),
            ],
            &[],
            &[],
        );
        assert!(hard.choose_sites(&netlist).is_err());
    }

    #[test]
    fn dedicated_pads_connect_straight_to_their_ports() {
        let hard = two_quads();
        let mut netlist = design(
            &[
                ("IB", "rx_pad", &[("I", 0)], &[("O", 1)], Some("AB1")),
                (
                    "BLACKBOX_PCSX4",
                    "quad",
                    &[("CH0_SDRXP", 1)],
                    &[("CH0_SDTXP", 2)],
                    None,
                ),
                ("TIE1", "one", &[], &[("Y", 4)], None),
                ("OB", "tx_pad", &[("I", 2), ("T", 4)], &[("O", 3)], None),
            ],
            &[0],
            &[3],
        );
        use skalp_lir::tech_library::CellFunction;
        netlist.cells[0].function = Some(CellFunction::InputPad);
        netlist.cells[3].function = Some(CellFunction::OutputPad);
        let is_pad = |c: &Cell| {
            matches!(
                c.function,
                Some(CellFunction::InputPad) | Some(CellFunction::OutputPad)
            )
        };
        let out = hard
            .bypass_dedicated_pads(&netlist, &is_pad)
            .expect("bypassed")
            .expect("changed");
        assert_eq!(out.cells.len(), 1, "{:?}", out.cells);
        assert_eq!(out.cells[0].inputs, [GateNetId(0)]);
        assert_eq!(out.cells[0].outputs, [GateNetId(3)]);
        // Nothing to do the second time
        assert!(hard
            .bypass_dedicated_pads(&out, &is_pad)
            .expect("bypassed")
            .is_none());
        // The I/O buffer pass keeps the port on the buffer's input, here
        // behind a buffer synthesis left
        let mut netlist = design(
            &[
                ("BLACKBOX_PCSX4", "quad", &[], &[("CH0_SDTXP", 2)], None),
                ("BUF", "kept", &[("A", 2)], &[("Z", 5)], None),
                ("OB", "tx_pad", &[("I", 5)], &[("O", 3)], None),
            ],
            &[],
            &[5],
        );
        netlist.cells[1].function = Some(CellFunction::Buf);
        netlist.cells[2].function = Some(CellFunction::OutputPad);
        let out = hard
            .bypass_dedicated_pads(&netlist, &is_pad)
            .expect("bypassed")
            .expect("changed");
        assert_eq!(out.cells.len(), 1);
        assert_eq!(out.cells[0].outputs, [GateNetId(5)]);
        // A pad port that the fabric also reads is refused
        let netlist = design(
            &[
                ("BLACKBOX_PCSX4", "quad", &[("CH0_SDRXP", 1)], &[], None),
                ("LUT4", "fabric", &[("A", 1)], &[("Z", 2)], None),
            ],
            &[],
            &[],
        );
        assert!(hard.bypass_dedicated_pads(&netlist, &is_pad).is_err());
    }
}
