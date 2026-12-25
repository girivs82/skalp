//! What a placed net's wire will weigh, before there is a wire
//!
//! A router has not run when the netlist's loads are repaired, so a net's
//! wire capacitance is worked out from what is known of the wire it will
//! get:
//!
//! - **Its length and layers.** A spanning tree over the net's pins, each
//!   connection an L of one horizontal and one vertical run, on the lowest
//!   horizontal and vertical routing layers above the cells' own pin layer
//!   ([`Lef::route_layers`]). Its resistance is the metal's and that of
//!   the vias a route cannot do without: the driver's up from its pin,
//!   one at every corner, one where a connection leaves a point on the
//!   other layer than the wire came on ([`WireModel::branches`]).
//! - **Its neighbours.** Most of a routed wire's capacitance in a dense
//!   process is to the wires beside it, and how near those are depends on
//!   how full the layer is. Every net's tree is laid over a grid, with the
//!   metal the cells themselves have on each layer (pins and internal
//!   wiring) and the power rails that run the length of every row, and
//!   each grid square's share of occupied track length is the chance that
//!   any one track beside a wire there holds metal. A shape takes up
//!   every track whose centre line it covers.
//!   The nearest neighbour on a side is then one pitch away with that
//!   chance, two pitches away with the chance the first track is free and
//!   the second is not, and so on.
//! - **The process.** A PDK's extraction rules ([`ExtractionRules`], the
//!   file its parasitic extractor reads) tabulate, from a field solver,
//!   the capacitance per length of a wire on each layer against the
//!   distance to its neighbour, for each combination of layers lying
//!   under and over it. The estimate is the expectation of those tables
//!   over the neighbour distances above and over whether the adjacent
//!   layers cover the wire. Cover is counted as the extractor the rules
//!   are written for counts it ([`WireModel::covered`]): the wires that
//!   cross, each for the whole of its track, and the power grid; not
//!   wires that run the same way, nor the cells' own metal.
//!
//! Left out: wire that a full layer pushes onto the layers above (every
//! run is weighed on the lowest pair), and the capacitance between wires
//! that run the same way on different layers, which only wires laid by
//! their routes get ([`WireModel::laid_wires`]).
//!
//! Nothing here is fitted to routed designs: the inputs are the placement,
//! the LEF geometry and the PDK's own tables. Without extraction rules the
//! capacitance falls back to the LEF's figures for a wire alone over the
//! substrate, which leaves the neighbours out and reads low.

use super::design::{Design, NetPin, Terminals};
use super::lef::{Direction, Lef, Macro, MacroPin, PinDirection, PinUse, Rect};
use super::{AsicError, Result};
use crate::collections::HashMap;

/// One row of an extraction table: at a distance to the neighbouring wire,
/// the capacitance per micron to that neighbour and to everything else
/// (the layers under and over, or the substrate), both for one side of the
/// wire
#[derive(Debug, Clone, Copy, PartialEq)]
struct RuleRow {
    /// Edge to edge, in microns
    distance: f64,
    /// Femtofarads per micron to the neighbour
    coupling: f64,
    /// Femtofarads per micron to the rest, for this side
    fringe: f64,
}

/// A table for one layer in one surrounding: rows by rising distance, the
/// last being the wire with no neighbour in reach
#[derive(Debug, Clone, Default, PartialEq)]
struct RuleTable {
    rows: Vec<RuleRow>,
}

impl RuleTable {
    /// Capacitance per micron of one side of a wire whose neighbour on
    /// that side is `distance` away, in femtofarads: to the neighbour and
    /// to the rest together
    fn side(&self, distance: f64) -> f64 {
        let total = |row: &RuleRow| row.coupling + row.fringe;
        let Some(first) = self.rows.first() else {
            return 0.0;
        };
        if distance <= first.distance {
            return total(first);
        }
        for pair in self.rows.windows(2) {
            if distance <= pair[1].distance {
                let span = pair[1].distance - pair[0].distance;
                let t = if span > 0.0 {
                    (distance - pair[0].distance) / span
                } else {
                    1.0
                };
                return total(&pair[0]) + t * (total(&pair[1]) - total(&pair[0]));
            }
        }
        self.alone()
    }

    /// One side of a wire with no neighbour in reach
    fn alone(&self) -> f64 {
        self.rows
            .last()
            .map_or(0.0, |row| row.coupling + row.fringe)
    }

    /// The distance from which a neighbour no longer counts
    fn reach(&self) -> f64 {
        self.rows.last().map_or(0.0, |row| row.distance)
    }

    /// The value of a table of diagonal coupling at a sideways distance
    /// (how far apart two wires still count is for the one who asks: see
    /// [`WireModel::ff_per_um_across`])
    fn diagonal(&self, distance: f64) -> f64 {
        self.fringe(distance)
    }

    /// Capacitance per micron of one side of a wire to everything but
    /// the neighbour that is `distance` away on that side: between the
    /// table's rows in proportion, the first row's nearer than that and
    /// the last row's farther
    fn fringe(&self, distance: f64) -> f64 {
        let Some(first) = self.rows.first() else {
            return 0.0;
        };
        if distance <= first.distance {
            return first.fringe;
        }
        for pair in self.rows.windows(2) {
            if distance <= pair[1].distance {
                let span = pair[1].distance - pair[0].distance;
                let t = if span > 0.0 {
                    (distance - pair[0].distance) / span
                } else {
                    1.0
                };
                return pair[0].fringe + t * (pair[1].fringe - pair[0].fringe);
            }
        }
        self.rows.last().map_or(0.0, |row| row.fringe)
    }
}

/// The tables of one routing layer
#[derive(Debug, Clone, Default, PartialEq)]
struct RuleLayer {
    /// By (layer under, layer over), each numbered from 1 with 0 for none
    /// (the substrate under, nothing over)
    tables: HashMap<(usize, usize), RuleTable>,
    /// By the layer above (numbered from 1): the capacitance per micron
    /// between a wire of this layer and one of that layer running the
    /// same way, against the sideways distance between their edges
    diagonal: HashMap<usize, RuleTable>,
}

/// A PDK's extraction rules in OpenRCX's format: for each routing layer,
/// the capacitance of a wire against the distance to its neighbour, by
/// what lies under and over it
#[derive(Debug, Clone, Default, PartialEq)]
pub struct ExtractionRules {
    /// By routing layer, lowest first
    layers: Vec<RuleLayer>,
}

impl ExtractionRules {
    /// Read a rules file
    pub fn read(path: &std::path::Path) -> Result<Self> {
        let text = std::fs::read_to_string(path)
            .map_err(|e| AsicError::Design(format!("cannot read {}: {e}", path.display())))?;
        Self::read_text(&text, &path.display().to_string())
    }

    /// Read rules from text. The file is a list of tables, each headed by
    /// the layer and its surrounding (`Metal 2 OVER 1 UNDER 3`) and a
    /// `DIST count <n> width <w>` line, with rows of distance, coupling
    /// capacitance, fringe capacitance and resistance, in picofarads and
    /// ohms per micron. A table of diagonal coupling (`Metal 3 DIAGUNDER
    /// 5`) has, in the fringe column, the capacitance between a wire of
    /// the layer and a parallel one of the layer above it named, against
    /// the sideways distance between them. Tables of resistance
    /// (`RESOVER`) are not used. Of several
    /// process corners (`DensityModel`) the first is read.
    pub fn read_text(text: &str, file: &str) -> Result<Self> {
        let error = |line: usize, message: String| AsicError::Parse {
            file: file.to_string(),
            line: line + 1,
            message,
        };
        let mut rules = ExtractionRules::default();
        let mut declared: Option<usize> = None;
        // The table being read: where it goes, and how many rows are left
        // (a diagonal table is filed under its upper layer, as `over`,
        // with `usize::MAX` as `under`)
        const DIAGONAL: usize = usize::MAX;
        let mut heading: Option<(usize, usize, usize)> = None;
        let mut table: Option<((usize, usize, usize), RuleTable)> = None;
        let mut models = 0;
        for (number, line) in text.lines().enumerate() {
            let words: Vec<&str> = line.split_whitespace().collect();
            let integer = |word: &str| {
                word.parse::<usize>()
                    .map_err(|_| error(number, format!("`{word}` is not a layer number")))
            };
            match words.as_slice() {
                ["LayerCount", count] => declared = Some(integer(count)?),
                ["DensityModel", _] => {
                    models += 1;
                }
                // Only the first corner
                _ if models > 1 => {}
                ["END", "DIST"] => {
                    if let Some(((layer, under, over), read)) = table.take() {
                        // The rules may leave a diagonal table empty
                        // (the layers are too far apart to matter)
                        if read.rows.is_empty() && under != DIAGONAL {
                            return Err(error(number, "a table with no rows".to_string()));
                        }
                        if rules.layers.len() < layer {
                            rules.layers.resize(layer, RuleLayer::default());
                        }
                        let layer = &mut rules.layers[layer - 1];
                        if under == DIAGONAL {
                            if !read.rows.is_empty() {
                                layer.diagonal.insert(over, read);
                            }
                        } else {
                            layer.tables.insert((under, over), read);
                        }
                    }
                    heading = None;
                }
                ["Metal", layer, "OVER", under] => {
                    heading = Some((integer(layer)?, integer(under)?, 0));
                }
                ["Metal", layer, "UNDER", over] => {
                    heading = Some((integer(layer)?, 0, integer(over)?));
                }
                ["Metal", layer, "OVER", under, "UNDER", over] => {
                    heading = Some((integer(layer)?, integer(under)?, integer(over)?));
                }
                ["Metal", layer, "DIAGUNDER", over] => {
                    heading = Some((integer(layer)?, DIAGONAL, integer(over)?));
                }
                // Section headings and the tables left out
                ["Metal", ..] => heading = None,
                ["DIST", "count", _, "width", _] => {
                    if let Some(key) = heading {
                        if key.0 == 0 {
                            return Err(error(number, "layers are numbered from 1".to_string()));
                        }
                        table = Some((key, RuleTable::default()));
                    }
                }
                [distance, coupling, fringe, _resistance] if table.is_some() => {
                    let value = |word: &str| {
                        word.parse::<f64>()
                            .map_err(|_| error(number, format!("`{word}` is not a number")))
                    };
                    let row = RuleRow {
                        distance: value(distance)?,
                        // Picofarads to femtofarads
                        coupling: 1e3 * value(coupling)?,
                        fringe: 1e3 * value(fringe)?,
                    };
                    let rows = &mut table.as_mut().expect("checked above").1.rows;
                    if rows.last().is_some_and(|last| last.distance > row.distance) {
                        return Err(error(
                            number,
                            "the rows of a table must rise in distance".to_string(),
                        ));
                    }
                    rows.push(row);
                }
                _ => {}
            }
        }
        if rules.layers.is_empty() {
            return Err(AsicError::Design(format!(
                "{file} holds no capacitance tables (`Metal <n> OVER <m>`): it is not an \
                 OpenRCX extraction rules file"
            )));
        }
        if let Some(declared) = declared {
            if rules.layers.len() > declared {
                return Err(AsicError::Design(format!(
                    "{file} declares {declared} layers and has tables for layer {}",
                    rules.layers.len()
                )));
            }
            rules.layers.resize(declared, RuleLayer::default());
        }
        Ok(rules)
    }

    /// How many routing layers the rules describe
    pub fn layer_count(&self) -> usize {
        self.layers.len()
    }

    /// The table of a layer (numbered from 0) for what lies under and over
    /// it (numbered from 1, 0 for nothing). Where the rules have no table
    /// for the pair, the nearest surrounding they do have stands in: the
    /// same layer under with nothing over, then the wire over the
    /// substrate.
    fn table(&self, layer: usize, under: usize, over: usize) -> Option<&RuleTable> {
        let tables = &self.layers.get(layer)?.tables;
        tables
            .get(&(under, over))
            .or_else(|| tables.get(&(under, 0)))
            .or_else(|| tables.get(&(0, over)))
            .or_else(|| tables.get(&(0, 0)))
    }

    /// Capacitance per micron between parallel wires on two layers
    /// (numbered from 0, `lower` under `upper`) whose edges are
    /// `distance` apart sideways (0 where one is over the other), in
    /// femtofarads, as the rules' diagonal table for the pair has it
    fn diagonal(&self, lower: usize, upper: usize, distance: f64) -> f64 {
        self.layers
            .get(lower)
            .and_then(|layer| layer.diagonal.get(&(upper + 1)))
            .map_or(0.0, |table| table.diagonal(distance))
    }

    /// Whether the rules have a diagonal table for a pair of layers
    fn has_diagonal(&self, lower: usize, upper: usize) -> bool {
        self.layers
            .get(lower)
            .is_some_and(|layer| layer.diagonal.contains_key(&(upper + 1)))
    }
}

/// One routing layer as the estimate uses it
#[derive(Debug, Clone)]
struct WireLayer {
    name: String,
    /// Track to track, in microns
    pitch: f64,
    /// Of a wire, in microns
    width: f64,
    horizontal: bool,
    /// Where the layer's tracks are: the centre line of one, and the step
    /// to the next, in database units
    track_start: i64,
    track_step: i64,
    /// The first of the tracks the floorplan gives the layer the other
    /// way (for pieces across its direction), as a centre line
    cross_start: i64,
    /// A wire alone over the substrate, from the LEF, in femtofarads per
    /// micron
    alone_ff_per_um: f64,
    /// Of a wire of the layer's width, from the LEF's sheet resistance,
    /// in ohms per micron
    ohm_per_um: f64,
}

/// Metal laid over the grid: per layer, per grid square, the track length
/// it takes up, in database units
type Laid = HashMap<(usize, usize), f64>;

/// A box: x0, y0, x1, y1, in database units
type Box = (i64, i64, i64, i64);

/// A power rail: its layer's name and its box
type Rail<'l> = (&'l str, Box);

/// One connection of a tree and the two Ls it may be routed as
type Edge = ((i64, i64), (i64, i64));

/// One connection of a net's tree, as a resistor with its capacitance
/// along it
#[derive(Debug, Clone, Copy, PartialEq)]
pub struct Branch {
    /// Indices of the points it joins, `from` nearer the first point
    pub from: usize,
    pub to: usize,
    pub resistance_ohm: f64,
    pub capacitance_ff: f64,
}

/// The delay of a tree of branches from its first point to every point,
/// in picoseconds, by Elmore's sum: each branch's resistance times the
/// capacitance beyond it (half its own, spread along it, and all of what
/// hangs below), added up along the way. `load_ff` is what each point
/// adds (a pin's capacitance).
pub fn elmore_ps(branches: &[Branch], load_ff: &[f64]) -> Vec<f64> {
    // Branches come parent before child: capacitance below each point,
    // gathered from the leaves up
    let mut below: Vec<f64> = load_ff.to_vec();
    for branch in branches.iter().rev() {
        below[branch.from] += below[branch.to] + branch.capacitance_ff;
    }
    let mut delay = vec![0.0; load_ff.len()];
    for branch in branches {
        // Ohms times femtofarads are femtoseconds
        delay[branch.to] = delay[branch.from]
            + branch.resistance_ohm * (branch.capacitance_ff / 2.0 + below[branch.to]) * 1e-3;
    }
    delay
}

/// How a wire answers at one of its points to an edge at its first: the
/// mean of the time it takes (Elmore's sum) and how far it spreads about
/// that mean, in picoseconds.
///
/// A step at the driver does not arrive as a step a little later. It
/// arrives smeared, and by how much is the wire's second moment. One time
/// constant has a spread equal to its mean; the far end of a long wire
/// has less (it waits, then rises), and that tells on an edge that is no
/// straight line: see [`Transition::through`].
#[derive(Debug, Clone, Copy, Default, PartialEq)]
pub struct Way {
    pub mean_ps: f64,
    pub spread_ps: f64,
}

/// What a tree of branches is from its first point to every point (see
/// [`Way`]); `load_ff` as for [`elmore_ps`]. Each branch's capacitance is
/// half at either end, as for [`pi_load`].
pub fn ways(branches: &[Branch], load_ff: &[f64]) -> Vec<Way> {
    let mut at: Vec<f64> = load_ff.to_vec();
    for branch in branches {
        at[branch.from] += branch.capacitance_ff / 2.0;
        at[branch.to] += branch.capacitance_ff / 2.0;
    }
    let first = next_moment(branches, &at, &vec![1.0; at.len()]);
    let second = next_moment(branches, &at, &first);
    first
        .iter()
        .zip(&second)
        .map(|(first, second)| {
            // Ohms times femtofarads are femtoseconds
            let mean_ps = first * 1e-3;
            let variance = 2.0 * second * 1e-6 - mean_ps * mean_ps;
            Way {
                mean_ps,
                // A point near the driver on a net with much behind it
                // spreads more than its mean (a quick start and a long
                // tail): there one time constant is the better picture
                spread_ps: variance.max(0.0).sqrt().min(mean_ps),
            }
        })
        .collect()
}

/// Each point's next moment of voltage from the last (`weight`): the
/// resistance shared with every capacitor (`at`, per point) times that
/// capacitor's charge
fn next_moment(branches: &[Branch], at: &[f64], weight: &[f64]) -> Vec<f64> {
    let mut below: Vec<f64> = at.iter().zip(weight).map(|(c, w)| c * w).collect();
    for branch in branches.iter().rev() {
        below[branch.from] += below[branch.to];
    }
    let mut moment = vec![0.0; at.len()];
    for branch in branches {
        moment[branch.to] = moment[branch.from] + branch.resistance_ohm * below[branch.to];
    }
    moment
}

/// A net's wire as a tree of branches from its driver
#[derive(Debug, Clone, PartialEq)]
pub struct NetWire {
    /// The net's ends in the tree's order, as indices into the net's
    /// pins: the driver first
    pub ends: Vec<usize>,
    /// Points of the tree that are no pin (where a routed wire turns,
    /// branches or changes layer): numbered after the ends
    pub joints: usize,
    /// Branches between points: an end by its place in `ends`, a joint
    /// by `ends.len()` and up
    pub branches: Vec<Branch>,
}

/// One straight piece of wire: its layer, the way it runs, the
/// coordinate it runs at and its two ends (database units), and how much
/// of it counts (a connection that may go either way round a corner is
/// half one way and half the other)
#[derive(Debug, Clone, Copy, PartialEq)]
pub struct Run {
    pub layer: usize,
    pub horizontal: bool,
    pub at: i64,
    pub from: i64,
    pub to: i64,
    pub weight: f64,
    /// Where across its layer the piece may lie, when its route leaves
    /// that open (a stretch from one grid cell to the next may take any
    /// track of theirs, and `at` is only where it would lie if alone);
    /// `None` for a piece that ends on pins
    pub within: Option<(i64, i64)>,
}

/// One connection of a net's wire as it is laid: the points it joins
/// (`from` nearer the driver), its straight pieces, and the resistance
/// of the vias it goes through
#[derive(Debug, Clone, PartialEq, Default)]
pub struct Link {
    pub from: usize,
    pub to: usize,
    pub runs: Vec<Run>,
    pub via_ohm: f64,
}

/// A net's wire as it is laid over the chip: the net's ends (as indices
/// into its pins, the driver first), the number of points that are no
/// pin, and the connections, each after the one that leads to it
#[derive(Debug, Clone, PartialEq, Default)]
pub struct LaidWire {
    pub ends: Vec<usize>,
    pub joints: usize,
    pub links: Vec<Link>,
    /// Whether the pieces lie where they are drawn (a detailed router's
    /// wires), or where a global route has them for now, some yet to be
    /// given their track. Drawn pieces are weighed with what is drawn
    /// beside them, where it is ([`WireModel::beside`]).
    pub drawn: bool,
}

/// The net's pin that drives it: a cell's output or an input port
pub(super) fn driver_of(design: &Design, lef: &Lef, net: &super::design::Net) -> Option<usize> {
    net.pins.iter().position(|pin| match pin {
        NetPin::Port(index) => design.pins[*index].is_input,
        NetPin::Cell { component, pin } => lef
            .macros
            .get(&design.components[*component].cell)
            .and_then(|m| m.pins.get(pin))
            .is_some_and(|p| p.direction == PinDirection::Output),
    })
}

/// The pieces of a connection between two points whose way is not
/// known: straight if it can be, else half each of the two ways round
/// the corner, on the layers given for horizontal and vertical pieces
pub(super) fn corner_runs(
    (horizontal, vertical): (usize, usize),
    a: (i64, i64),
    b: (i64, i64),
) -> Vec<Run> {
    let across = |at: i64, weight: f64| Run {
        layer: horizontal,
        horizontal: true,
        at,
        from: a.0,
        to: b.0,
        weight,
        within: None,
    };
    let up = |at: i64, weight: f64| Run {
        layer: vertical,
        horizontal: false,
        at,
        from: a.1,
        to: b.1,
        weight,
        within: None,
    };
    if a == b {
        Vec::new()
    } else if a.1 == b.1 {
        vec![across(a.1, 1.0)]
    } else if a.0 == b.0 {
        vec![up(a.0, 1.0)]
    } else {
        vec![
            across(a.1, 0.5),
            up(b.0, 0.5),
            up(a.0, 0.5),
            across(b.1, 0.5),
        ]
    }
}

impl NetWire {
    /// Capacitance of the whole wire, in femtofarads
    pub fn capacitance_ff(&self) -> f64 {
        self.branches.iter().map(|b| b.capacitance_ff).sum()
    }
}

/// The wire of every net of a placed design that has a driver (a cell's
/// output or an input port) and something for it to drive; `None` for the
/// others
pub fn net_wires(
    design: &Design,
    lef: &Lef,
    terminals: &Terminals,
    model: &WireModel,
) -> Vec<Option<NetWire>> {
    design
        .nets
        .iter()
        .enumerate()
        .map(|(n, net)| {
            let driver = driver_of(design, lef, net)?;
            if net.pins.len() < 2 {
                return None;
            }
            let mut ends: Vec<usize> = vec![driver];
            ends.extend((0..net.pins.len()).filter(|&i| i != driver));
            let points: Vec<(i64, i64)> = ends
                .iter()
                .map(|&i| terminals.position(design, &terminals.nets[n][i]))
                .collect();
            let own = model.footprint(&points);
            Some(NetWire {
                branches: model.branches(&points, Some(&own)),
                joints: 0,
                ends,
            })
        })
        .collect()
}

/// What a driver sees of its net: a capacitor at its pin, and a second
/// behind a resistor, with the same first three moments of admittance as
/// the whole tree (O'Brien and Savarino's reduction). The far capacitor
/// is the part of the net the wire's resistance hides from a fast edge.
#[derive(Debug, Clone, Copy, Default, PartialEq)]
pub struct PiLoad {
    /// Everything on the net, in femtofarads
    pub total_ff: f64,
    pub near_ff: f64,
    pub far_ff: f64,
    pub ohm: f64,
}

impl PiLoad {
    /// The capacitance that takes the charge the net really takes while
    /// a ramp `ramp_ps` long at the driver goes from the share `from` of
    /// its swing to the share `to`: all of the near part, and of the far
    /// part as much as follows through the resistor in that time
    pub fn charged_ff(&self, ramp_ps: f64, from: f64, to: f64) -> f64 {
        let tau = self.ohm * self.far_ff * 1e-3;
        if tau <= 0.0 || to <= from {
            return self.total_ff;
        }
        if ramp_ps <= 0.0 {
            return self.near_ff;
        }
        // The far capacitor's voltage when the ramp is at a share of its
        // swing
        let far = |share: f64| {
            let t = share * ramp_ps;
            (t + tau * (-t / tau).exp_m1()) / ramp_ps
        };
        self.near_ff + self.far_ff * (far(to) - far(from)) / (to - from)
    }
}

/// The driver's view of a tree of branches (see [`PiLoad`]); `load_ff`
/// as for [`elmore_ps`]. Each branch's capacitance is half at either end.
pub fn pi_load(branches: &[Branch], load_ff: &[f64]) -> PiLoad {
    let mut at: Vec<f64> = load_ff.to_vec();
    for branch in branches {
        at[branch.from] += branch.capacitance_ff / 2.0;
        at[branch.to] += branch.capacitance_ff / 2.0;
    }
    let first = next_moment(branches, &at, &vec![1.0; at.len()]);
    let second = next_moment(branches, &at, &first);
    let total_ff: f64 = at.iter().sum();
    let y2: f64 = at.iter().zip(&first).map(|(c, m)| c * m).sum();
    let y3: f64 = at.iter().zip(&second).map(|(c, m)| c * m).sum();
    if y2 <= 0.0 || y3 <= 0.0 {
        return PiLoad {
            total_ff,
            near_ff: total_ff,
            far_ff: 0.0,
            ohm: 0.0,
        };
    }
    let far_ff = (y2 * y2 / y3).min(total_ff);
    PiLoad {
        total_ff,
        near_ff: total_ff - far_ff,
        far_ff,
        ohm: y3 * y3 / (y2 * y2 * y2),
    }
}

/// How a library states a transition time: the two shares of the swing
/// it is measured between, and the factor the measured time was divided
/// by to give the library's figure (Liberty's `slew_derate_from_library`;
/// gf180mcu measures from 30% to 70% and states twice that, the time
/// from 10% to 90% of a straight edge). Every transition time of a
/// library is such a figure: its tables' axes and values and its limits.
#[derive(Debug, Clone, Copy, PartialEq)]
pub struct Swing {
    pub lower: f64,
    pub upper: f64,
    pub derate: f64,
}

impl Swing {
    /// Measured between two shares of the swing and stated as measured
    pub fn between(lower: f64, upper: f64) -> Self {
        Swing {
            lower,
            upper,
            derate: 1.0,
        }
    }

    /// A library's: from 20% to 80% as measured where it does not say
    pub fn of(library: &skalp_lir::tech_library::TechLibrary) -> Self {
        let (lower, upper) = library.slew_thresholds.unwrap_or((0.2, 0.8));
        Swing {
            lower,
            upper,
            derate: library.slew_derate.unwrap_or(1.0),
        }
    }

    /// How long a straight edge with the stated transition time takes
    /// from rail to rail
    pub fn ramp(&self, slew: f64) -> f64 {
        slew * self.derate / (self.upper - self.lower)
    }

    /// The transition time stated for an edge that takes `measured`
    /// between the two shares
    pub fn stated(&self, measured: f64) -> f64 {
        measured / self.derate
    }
}

/// A ramp through a wire: the delay it adds between the middles of the
/// two edges, and the transition time at the far end, in picoseconds.
/// The wire is one time constant (its Elmore delay, `tau_ps`); the edge
/// going in has the transition time `slew_ps` as its library states one
/// ([`Swing`]) and is a straight line from rail to rail. A sharp step
/// comes out after 0.69 of the time constant, a slow ramp after all of
/// it: Elmore's sum is the bound, not the delay.
pub fn ramp_through(tau_ps: f64, slew_ps: f64, swing: Swing) -> (f64, f64) {
    if tau_ps <= 0.0 {
        return (0.0, slew_ps);
    }
    let (lower, upper) = (swing.lower, swing.upper);
    let ramp = swing.ramp(slew_ps);
    // The far end's voltage, as a share of the swing
    let at = |t: f64| -> f64 {
        if ramp <= 0.0 {
            1.0 - (-t / tau_ps).exp()
        } else if t <= ramp {
            (t + tau_ps * (-t / tau_ps).exp_m1()) / ramp
        } else {
            1.0 + tau_ps / ramp * (-ramp / tau_ps).exp_m1() * (-(t - ramp) / tau_ps).exp()
        }
    };
    let crossing = |level: f64| -> f64 {
        let (mut low, mut high) = (0.0, ramp + 50.0 * tau_ps);
        for _ in 0..80 {
            let middle = (low + high) / 2.0;
            if at(middle) < level {
                low = middle;
            } else {
                high = middle;
            }
        }
        (low + high) / 2.0
    };
    (
        crossing(0.5) - ramp / 2.0,
        swing.stated(crossing(upper) - crossing(lower)),
    )
}

/// The edge of a cell's output on a net whose wire has resistance.
///
/// A library's tables give the delay and the transition into a plain
/// capacitor. Behind a resistive wire the output does not move like
/// that: the near part of the net charges at once and the far part
/// follows through the wire, so the edge starts fast and ends in a slow
/// tail, and takes longer between its thresholds than into any one
/// capacitor that takes the same charge.
///
/// The cell is taken as what its tables say it is around the load it
/// works against: a current that follows a ramp at its input and falls
/// off as the output nears its rail, by a power of what is left of the
/// swing. Three figures fix it, and the tables give all three there: the
/// transition time, how the transition grows with the load, and how the
/// delay grows beside it.
///
/// - A current that does not care where the output is (a transistor
///   that is saturated to the end) makes a straight edge: its delay
///   grows 0.83 as fast as its 20% to 80% transition.
/// - A current in proportion to what is left (a resistor) makes an
///   exponential one: 0.5 as fast.
/// - A real cell is between the two, and its library says where: the
///   power is the one at which the two grow in the tables' proportion.
///
/// The power decides how the edge bends where it passes the middle of
/// its swing, which is what a wire turns into delay
/// ([`Transition::through`]), and how long a tail the net's far part
/// draws out of it. Taken as a resistor, a cell that is none ends its
/// edge too slowly behind a wire, and bends too much at the middle.
///
/// That source then drives the net as the driver sees it ([`PiLoad`]),
/// and the edge is read at the cell's pin. Without wire resistance its
/// transition is the table's own value.
#[derive(Debug, Clone)]
pub struct Source {
    /// How a transition time is stated
    swing: Swing,
    /// What a source of each power and ramp length does into a
    /// capacitor
    fit: std::sync::Arc<Fit>,
    /// The same for a transistor of each reach: the other reading of a
    /// cell's tables ([`Law`]), for an edge at its latest
    transistor: std::sync::Arc<Fit>,
}

/// How a source's current falls off as its output nears the rail: what
/// it is, as a share of the most, with `left` of the swing still between
/// the source's ramp and the output.
///
/// A library's tables give one figure for this (how the delay grows
/// beside the transition), and one figure leaves the edge's shape open.
/// Two readings stand for what a cell does, each with that one figure:
///
/// - the current is what is left to a power, smoothly less all the way
///   (a resistor's power is one);
/// - the current is a transistor's: steady while more than `reach` of
///   the swing is left (the transistor saturated), and from there on
///   down what a transistor gives below saturation, `z (2 - z)` of the
///   most with the share `z` of the reach that is left. The larger the
///   reach, the sooner the cell ends as a resistor.
///
/// Against circuit simulation the first is the better on falling edges,
/// the second on rising ones, whose tail on a heavy net with resistance
/// it draws out as the simulated cell does; where they differ, the
/// simulated edge is the slower of the two or near it.
#[derive(Debug, Clone, Copy, PartialEq)]
enum Law {
    Power(f64),
    Transistor(f64),
}

impl Law {
    fn share(self, left: f64) -> f64 {
        let left = left.max(0.0);
        match self {
            Law::Power(power) => left.powf(power),
            Law::Transistor(reach) => {
                let z = (left / reach).min(1.0);
                z * (2.0 - z)
            }
        }
    }

    /// What is left where the current is the share `rate` of its most:
    /// all of the swing where it never is that much
    fn pace(self, rate: f64) -> f64 {
        if rate >= self.share(1.0) {
            return 1.0;
        }
        match self {
            Law::Power(power) => rate.powf(1.0 / power),
            Law::Transistor(reach) => reach * (1.0 - (1.0 - rate).sqrt()),
        }
    }

    /// How long what is left takes to run down from `from` to `to` once
    /// the ramp is over, in time constants
    fn runs_down(self, from: f64, to: f64) -> f64 {
        let (from, to) = (from.max(1e-300), to.max(1e-300));
        if from <= to {
            return 0.0;
        }
        match self {
            Law::Power(power) => {
                let rest = 1.0 - power;
                if rest < 1e-9 {
                    (from / to).ln()
                } else {
                    (from.powf(rest) - to.powf(rest)) / rest
                }
            }
            Law::Transistor(reach) => {
                // Steady down to the reach; below it the time is the
                // integral of 1 / (z (2 - z)), half the logarithm of
                // z / (2 - z), in units of the reach
                let steady = (from - to.max(reach)).max(0.0);
                if to >= reach {
                    return steady;
                }
                let below = |left: f64| {
                    let z = left / reach;
                    (z / (2.0 - z)).ln() / 2.0
                };
                steady + reach * (below(from.min(reach)) - below(to))
            }
        }
    }

    /// The current's share of its most at the end of a step that leaves
    /// `left` with `left + weight x share = room` (`room` above nothing)
    fn settles(self, weight: f64, room: f64) -> f64 {
        match self {
            Law::Power(power) => {
                // By the share itself, share^(1/power) + weight x share
                // = room: that rises and bends upward, so that Newton's
                // steps from above come down onto it
                let inverse = 1.0 / power;
                let mut share = (room / weight).min(room.powf(power)).min(1.0);
                for _ in 0..40 {
                    let left = share.powf(inverse);
                    let over = left + weight * share - room;
                    let slope = inverse * left / share + weight;
                    let next = share - over / slope;
                    if next <= 0.0 || next.is_nan() {
                        return 0.0;
                    }
                    let settled = (share - next).abs() <= 1e-13 * share;
                    share = next;
                    if settled {
                        break;
                    }
                }
                share
            }
            Law::Transistor(reach) => {
                if room - weight >= reach {
                    return 1.0;
                }
                // Below the reach: reach x z + weight x z (2 - z) = room,
                // the lesser root, in the form that loses no digits
                let sum = reach + 2.0 * weight;
                let z = 2.0 * room / (sum + (sum * sum - 4.0 * weight * room).max(0.0).sqrt());
                let z = z.clamp(0.0, 1.0);
                z * (2.0 - z)
            }
        }
    }
}

/// Into a capacitor, by the figure of the source's law (rows: powers, or
/// a transistor's reaches) and its ramp's length in time constants (rising along a row):
/// the transition in time constants, how much it grows when the
/// capacitor grows by [`Source::STEP`], and how much the delay grows for
/// each unit the transition does
#[derive(Debug)]
struct Fit {
    /// The rows are a transistor's reaches, not powers
    reaches: bool,
    powers: Vec<f64>,
    lengths: Vec<f64>,
    shapes: Vec<Vec<f64>>,
    growths: Vec<Vec<f64>>,
    ratios: Vec<Vec<f64>>,
}

/// The tabulated sources, by how a transition time is stated: filling
/// one takes a moment, and every analysis of a run wants the same
type Fits = std::sync::Mutex<Vec<([u64; 4], std::sync::Arc<Fit>)>>;
static FITS: std::sync::OnceLock<Fits> = std::sync::OnceLock::new();

/// When a source's output into a capacitor is at each of `levels`
/// (rising shares of the swing), in time constants: the source's current
/// is by `law` what is left between its ramp (`length` time constants
/// from rail to rail) and the output. Exact enough to tabulate: the
/// ramp's part by small steps, the rest in closed form.
fn into_capacitor(law: Law, length: f64, levels: [f64; 3]) -> [f64; 3] {
    const STEPS: usize = 256;
    let mut found = [f64::NAN; 3];
    // How far the output is behind the ramp: nothing at the start, and
    // never more than where the current keeps pace with the ramp
    let mut behind = 0.0_f64;
    if length > 0.0 {
        let most = law.pace(1.0 / length);
        let slope = |behind: f64| 1.0 / length - law.share(behind);
        let step = |behind: f64, h: f64| -> f64 {
            let k1 = slope(behind);
            let k2 = slope(behind + h / 2.0 * k1);
            let k3 = slope(behind + h / 2.0 * k2);
            let k4 = slope(behind + h * k3);
            (behind + h / 6.0 * (k1 + 2.0 * k2 + 2.0 * k3 + k4)).clamp(0.0, most)
        };
        let h = length / STEPS as f64;
        for index in 0..STEPS {
            let t = index as f64 * h;
            let next = step(behind, h);
            let output = (t + h) / length - next;
            for (level, found) in levels.iter().zip(&mut found) {
                if found.is_nan() && output >= *level {
                    // Within this step: halve it down
                    let (mut low, mut high) = (0.0, h);
                    for _ in 0..48 {
                        let middle = (low + high) / 2.0;
                        if (t + middle) / length - step(behind, middle) < *level {
                            low = middle;
                        } else {
                            high = middle;
                        }
                    }
                    *found = t + (low + high) / 2.0;
                }
            }
            behind = next;
        }
    } else {
        behind = 1.0;
    }
    // The ramp is over: what is left runs down by the law alone
    for (level, found) in levels.iter().zip(&mut found) {
        if found.is_nan() {
            *found = length + law.runs_down(behind, 1.0 - level);
        }
    }
    found
}

impl Fit {
    /// The powers tabulated: from nearly a current that does not fall
    /// off at all to a resistor's
    const POWERS: usize = 20;
    /// Ramp lengths tabulated: this many, evenly by ratio, between these
    const POINTS: usize = 96;
    const SHORTEST: f64 = 1e-3;
    const LONGEST: f64 = 1e4;

    fn of(swing: Swing, reaches: bool) -> std::sync::Arc<Fit> {
        let key = [
            swing.lower.to_bits(),
            swing.upper.to_bits(),
            swing.derate.to_bits(),
            reaches as u64,
        ];
        let fits = FITS.get_or_init(Default::default);
        let mut fits = fits.lock().unwrap_or_else(|poisoned| poisoned.into_inner());
        if let Some((_, fit)) = fits.iter().find(|(of, _)| *of == key) {
            return fit.clone();
        }
        let fit = std::sync::Arc::new(Fit::new(swing, reaches));
        fits.push((key, fit.clone()));
        fit
    }

    /// The law of a row's figure
    fn law(&self, figure: f64) -> Law {
        if self.reaches {
            Law::Transistor(figure)
        } else {
            Law::Power(figure)
        }
    }

    fn new(swing: Swing, reaches: bool) -> Self {
        // The row nearest a resistor last: a power of one, a reach of
        // twice the swing
        let powers: Vec<f64> = (1..=Self::POWERS)
            .map(|row| row as f64 / Self::POWERS as f64)
            .map(|power| if reaches { 2.0 * power } else { power })
            .collect();
        let by = (Self::LONGEST / Self::SHORTEST).ln() / (Self::POINTS - 1) as f64;
        let lengths: Vec<f64> = (0..Self::POINTS)
            .map(|point| Self::SHORTEST * (by * point as f64).exp())
            .collect();
        let mut fit = Fit {
            reaches,
            powers,
            lengths,
            shapes: Vec::new(),
            growths: Vec::new(),
            ratios: Vec::new(),
        };
        // The transition as stated and the middle of the edge, in time
        // constants
        let measured = |law: Law, length: f64| -> (f64, f64) {
            let [lower, middle, upper] =
                into_capacitor(law, length, [swing.lower, 0.5, swing.upper]);
            (swing.stated(upper - lower), middle)
        };
        let more = 1.0 + Source::STEP;
        for &power in &fit.powers {
            let power = fit.law(power);
            let (mut shapes, mut growths, mut ratios) = (Vec::new(), Vec::new(), Vec::new());
            for &length in &fit.lengths {
                // A capacitor larger by the step is a time constant
                // longer by it: the ramp is shorter in those
                let (shape, middle) = measured(power, length);
                let (larger, later) = measured(power, length / more);
                let grown = more * larger - shape;
                shapes.push(shape);
                // Growths fall as lengths rise: what the steps of the
                // sum leave of a rise is no rise
                let growth = (more * larger / shape).min(growths.last().copied().unwrap_or(more));
                growths.push(growth);
                ratios.push(if grown > 1e-9 * shape {
                    (more * later - middle) / grown
                } else {
                    f64::INFINITY
                });
            }
            fit.shapes.push(shapes);
            fit.growths.push(growths);
            fit.ratios.push(ratios);
        }
        fit
    }

    /// In one row: the ramp length at which the transition grows by
    /// `growth` with the load (between the tabulated lengths on a
    /// straight line by the length's logarithm), with the transition's
    /// shape and the delay's share of the growth there. None where the
    /// table does not feel the load at all.
    fn along(&self, row: usize, growth: f64) -> Option<(f64, f64, f64)> {
        let growths = &self.growths[row];
        let above = growths.partition_point(|g| *g > growth);
        if above == 0 {
            return Some((0.0, self.shapes[row][0], self.ratios[row][0]));
        }
        if above == growths.len() {
            return None;
        }
        let (g0, g1) = (growths[above - 1], growths[above]);
        let share = if g0 > g1 {
            (g0 - growth) / (g0 - g1)
        } else {
            0.0
        };
        let between =
            |values: &[f64]| values[above - 1] + share * (values[above] - values[above - 1]);
        let (x0, x1) = (self.lengths[above - 1], self.lengths[above]);
        Some((
            x0 * (x1 / x0).powf(share),
            between(&self.shapes[row]),
            between(&self.ratios[row]),
        ))
    }

    /// The source of a given figure (a power, or a reach) whose
    /// transition into a capacitor grows by `growth` with the load:
    /// between the two rows the figure lies between. None where the
    /// table does not feel the load.
    fn with(&self, figure: f64, growth: f64) -> Option<(Law, f64, f64)> {
        let last = self.powers.len() - 1;
        let figure = figure.clamp(self.powers[0], self.powers[last]);
        let above = self
            .powers
            .partition_point(|power| *power < figure)
            .clamp(1, last);
        let (lower, upper) = (self.powers[above - 1], self.powers[above]);
        let (from, to) = (self.along(above - 1, growth)?, self.along(above, growth)?);
        let part = (figure - lower) / (upper - lower);
        let between = |a: f64, b: f64| a + part * (b - a);
        Some((
            self.law(figure),
            between(from.0, to.0),
            between(from.1, to.1),
        ))
    }

    /// The source whose transition into a capacitor grows by `growth`
    /// with the load and whose delay grows `ratio` times as much as its
    /// transition (a resistor's where no delay is known): its power, its
    /// ramp's length in time constants, and about what its transition is
    /// in those. None where the table does not feel the load: a ramp
    /// with nothing behind it, which no wire reshapes.
    fn source(&self, growth: f64, ratio: Option<f64>) -> Option<(Law, f64, f64)> {
        let last = self.powers.len() - 1;
        let (length, shape, least) = self.along(last, growth)?;
        let resistor = Some((self.law(self.powers[last]), length, shape));
        let Some(ratio) = ratio.filter(|ratio| ratio.is_finite()) else {
            return resistor;
        };
        if ratio <= least {
            return resistor;
        }
        // Down the powers: the delay's share rises as the power falls
        let mut upper = (self.powers[last], length, shape, least);
        for row in (0..last).rev() {
            let Some((length, shape, share)) = self.along(row, growth) else {
                break;
            };
            let lower = (self.powers[row], length, shape, share);
            if share <= upper.3 || share.is_nan() {
                if self.reaches && !share.is_nan() {
                    // Two reaches the tables cannot tell apart (both
                    // past before the edge is measured): on to the
                    // first they can
                    upper = lower;
                    continue;
                }
                // No telling the powers apart here
                break;
            }
            if ratio <= share {
                let part = ((ratio - upper.3) / (share - upper.3)).clamp(0.0, 1.0);
                let between = |a: f64, b: f64| a + part * (b - a);
                return Some((
                    self.law(between(upper.0, lower.0)),
                    between(upper.1, lower.1),
                    between(upper.2, lower.2),
                ));
            }
            upper = lower;
        }
        Some((self.law(upper.0), upper.1, upper.2))
    }
}

/// A source at work on a net, step by step in time: the pin's voltage so
/// far, as a share of the swing
#[derive(Debug, Clone)]
struct Driven {
    /// How the current falls off with what is left
    law: Law,
    /// The source's ramp, rail to rail, in picoseconds
    ramp: f64,
    /// The current with all of the swing left, in femtofarads times the
    /// swing per picosecond
    most: f64,
    /// The net: all of its capacitance, the part at the pin, and the
    /// time constant by which the far part follows (none where the far
    /// part is none)
    total: f64,
    near: f64,
    follows: f64,
    /// The time between two samples, in picoseconds
    step: f64,
    /// What a step leaves of the difference between the near part and
    /// the far
    decay: f64,
    /// The voltage the net would be at with its charge spread evenly,
    /// how far the pin is ahead of the far part, and the current, now
    even: f64,
    ahead: f64,
    current: f64,
    /// The pin's voltage, from the ramp's start, one per step
    pin: Vec<f64>,
}

impl Driven {
    /// Steps the time between the two thresholds of a transition is
    /// taken in
    const STEPS: f64 = 64.0;
    /// No edge is followed further than this many steps
    const MOST_STEPS: usize = 1 << 16;

    fn new(law: Law, ramp: f64, most: f64, load: &PiLoad, step: f64) -> Self {
        let total = load.near_ff + load.far_ff;
        let follows = if load.near_ff > 0.0 {
            load.ohm * 1e-3 * load.near_ff * load.far_ff / total
        } else {
            0.0
        };
        let mut driven = Driven {
            law,
            ramp,
            most,
            total,
            near: load.near_ff,
            follows,
            step,
            decay: if follows > 0.0 {
                (-step / follows).exp()
            } else {
                0.0
            },
            even: 0.0,
            ahead: 0.0,
            current: 0.0,
            pin: vec![0.0],
        };
        if ramp <= 0.0 {
            driven.current = most;
        }
        driven
    }

    /// One step on. The current over the step is the mean of what it is
    /// at its two ends, and the one at the far end depends on where the
    /// pin gets to: solved, not guessed, so that a strong source that
    /// keeps pace with its ramp does not run ahead of it.
    fn on(&mut self) {
        let h = self.step;
        let far = self.total - self.near;
        // The pin after the step is `still` and `per` for each unit of
        // current over it
        let (still, per) = if self.follows > 0.0 {
            let fed = self.follows * (1.0 - self.decay) / self.near;
            (
                self.even + self.ahead * self.decay * far / self.total,
                h / self.total + fed * far / self.total,
            )
        } else {
            (self.even, h / self.total)
        };
        let time = self.pin.len() as f64 * h;
        let ramp = if self.ramp > 0.0 {
            (time / self.ramp).min(1.0)
        } else {
            1.0
        };
        // What is left after the step, `left`: left + weight * left^power
        // = room
        let weight = per * self.most / 2.0;
        let room = ramp - still - per * self.current / 2.0;
        let (current, mean) = if room <= 0.0 {
            // The current of the step's start alone takes the pin to the
            // ramp: no more than gets it there
            (0.0, ((ramp - still) / per).max(0.0))
        } else {
            let share = self.law.settles(weight, room);
            let current = self.most * share;
            (current, (self.current + current) / 2.0)
        };
        self.even += h * mean / self.total;
        if self.follows > 0.0 {
            self.ahead =
                self.ahead * self.decay + mean * self.follows * (1.0 - self.decay) / self.near;
        }
        self.current = current;
        self.pin.push(if self.follows > 0.0 {
            self.even + self.ahead * far / self.total
        } else {
            self.even
        });
    }

    /// The pin's voltage a number of steps after the ramp's start
    fn at(&mut self, sample: usize) -> f64 {
        while self.pin.len() <= sample && self.pin.len() < Self::MOST_STEPS {
            self.on();
        }
        self.pin[sample.min(self.pin.len() - 1)]
    }

    /// When the edge is at the lower threshold, the middle and the upper
    /// threshold behind one time constant of `spread` picoseconds, after
    /// the ramp's start: the pin's samples through the time constant,
    /// each stretch between two of them a straight line, which is exact
    /// for that. None where it never gets there in all the steps.
    fn behind(&mut self, spread: f64, swing: Swing) -> Option<[f64; 3]> {
        let h = self.step;
        let keeps = (-h / spread).exp();
        let levels = [swing.lower, 0.5, swing.upper];
        let mut found = [f64::NAN; 3];
        let mut next = 0;
        let (mut there, mut sample) = (0.0, 0);
        while next < levels.len() && sample + 1 < Self::MOST_STEPS {
            let (from, to) = (self.at(sample), self.at(sample + 1));
            let rise = (to - from) / h * spread;
            let after = to - rise + (there - from + rise) * keeps;
            while next < levels.len() && after >= levels[next] {
                let part = if after > there {
                    ((levels[next] - there) / (after - there)).clamp(0.0, 1.0)
                } else {
                    1.0
                };
                found[next] = (sample as f64 + part) * h;
                next += 1;
            }
            there = after;
            sample += 1;
        }
        found.iter().all(|at| !at.is_nan()).then_some(found)
    }

    /// When the pin is at `level`, in picoseconds after the ramp's start
    fn crossing(&mut self, level: f64) -> f64 {
        let mut sample = 1;
        while self.at(sample) < level && sample + 1 < Self::MOST_STEPS {
            sample += 1;
        }
        let (before, after) = (self.pin[sample - 1], self.at(sample));
        let part = if after > before {
            ((level - before) / (after - before)).clamp(0.0, 1.0)
        } else {
            1.0
        };
        (sample as f64 - 1.0 + part) * self.step
    }
}

impl Source {
    /// The growth in load the tables' slopes are taken over
    const STEP: f64 = 0.05;

    /// For transition times stated as `swing` says
    pub fn new(swing: Swing) -> Self {
        Source {
            swing,
            fit: Fit::of(swing, false),
            transistor: Fit::of(swing, true),
        }
    }

    /// The transition time, in picoseconds, of a cell's output on a net
    /// it sees as `load`: [`Source::edge_into`]'s, for a cell of which
    /// no more is known than its transition
    pub fn slew_into(&self, load: &PiLoad, at_ff: f64, slew_at: impl Fn(f64) -> f64) -> f64 {
        self.edge_into(load, at_ff, slew_at, None::<fn(f64) -> f64>)
            .slew_ps
    }

    /// The edge of a cell's output on a net it sees as `load`, where
    /// `slew_at` and `delay_at` read the cell's tables at a capacitance
    /// in femtofarads and `at_ff` is the capacitance the net is to the
    /// cell (see [`PiLoad::charged_ff`]). Without a delay to read, the
    /// cell is taken as a ramp behind a resistor.
    pub fn edge_into(
        &self,
        load: &PiLoad,
        at_ff: f64,
        slew_at: impl Fn(f64) -> f64,
        delay_at: Option<impl Fn(f64) -> f64>,
    ) -> Transition {
        let table = slew_at(at_ff);
        let straight = Transition::straight(table);
        if load.ohm <= 0.0 || load.far_ff <= 0.0 || at_ff <= 0.0 || table <= 0.0 {
            return straight;
        }
        let more = at_ff * (1.0 + Self::STEP);
        let grown = slew_at(more) - table;
        if grown <= 0.0 {
            // The table does not feel the load: a ramp with nothing
            // behind it, which no wire reshapes
            return straight;
        }
        let ratio = delay_at.map(|delay_at| (delay_at(more) - delay_at(at_ff)) / grown);
        let growth = 1.0 + grown / table;
        let Some((slew_ps, driven)) = self
            .fit
            .source(growth, ratio)
            .and_then(|source| self.read(source, load, at_ff, table))
        else {
            return straight;
        };
        Transition {
            slew_ps,
            driven: Some(driven),
            tail: None,
        }
    }

    /// How a cell's tables grow where its output alone sets the pace: at
    /// the heaviest load they are given for (`top_ff`), read by
    /// `slew_at` and `delay_at` for the sharpest edge at the cell's
    /// input. The growth of the transition with the load, and how much
    /// of it the delay grows by. None where the tables do not feel the
    /// load there.
    pub fn alone(
        top_ff: f64,
        slew_at: impl Fn(f64) -> f64,
        delay_at: impl Fn(f64) -> f64,
    ) -> Option<(f64, f64)> {
        let less = top_ff / (1.0 + Self::STEP);
        let table = slew_at(less);
        let grown = slew_at(top_ff) - table;
        if !(top_ff > 0.0 && table > 0.0 && grown > 0.0) {
            return None;
        }
        let ratio = (delay_at(top_ff) - delay_at(less)) / grown;
        ratio.is_finite().then_some((1.0 + grown / table, ratio))
    }

    /// [`Source::edge_into`]'s edge at its latest: the tables leave open
    /// how the cell's current falls off ([`Law`]), and of the two
    /// readings the one that ends its edge later says how slow the edge
    /// can be, at the pin and at every reader. The delay a wire adds is
    /// the first reading's, which has the middle of the edge right.
    ///
    /// On the heaviest nets with resistance the first reading alone ends
    /// a rising edge 2% to 4% too soon against a circuit simulation (the
    /// transistor ends as a resistor, with a longer tail than a smooth
    /// falling off gives); the later of the two is within about 1% of
    /// it, on rising edges and on falling ones.
    ///
    /// How far from the rail the transistor's current begins to fall
    /// off is the cell's own, whatever it drives, and the tables tell it
    /// only where the output is slow against everything before it in
    /// the cell. Under a light load (a strong buffer on a clock net) the
    /// edge is over in the time the cell's inside takes, the tables read
    /// there as a current that never falls off, and such an edge comes
    /// through a wire with resistance far sharper than the cell's does:
    /// 133 ps where a circuit simulation has 156 ps, on 300 fF behind
    /// 220 ohm. So the transistor is read with the longer of two
    /// reaches: the one its tables give at the load, and the one they
    /// give where the cell is `alone` ([`Source::alone`]).
    pub fn latest_into(
        &self,
        load: &PiLoad,
        at_ff: f64,
        slew_at: impl Fn(f64) -> f64,
        delay_at: impl Fn(f64) -> f64,
        alone: Option<(f64, f64)>,
    ) -> Transition {
        let mut edge = self.edge_into(load, at_ff, &slew_at, Some(&delay_at));
        if edge.driven.is_none() {
            return edge;
        }
        let table = slew_at(at_ff);
        let more = at_ff * (1.0 + Self::STEP);
        let grown = slew_at(more) - table;
        let ratio = (delay_at(more) - delay_at(at_ff)) / grown;
        let growth = 1.0 + grown / table;
        let reach = |(law, ..): (Law, f64, f64)| match law {
            Law::Transistor(reach) => reach,
            Law::Power(_) => 0.0,
        };
        let here = self.transistor.source(growth, Some(ratio));
        let own = alone
            .and_then(|(growth, ratio)| self.transistor.source(growth, Some(ratio)))
            .map(reach)
            .filter(|own| here.is_none_or(|here| *own > reach(here)))
            .and_then(|own| self.transistor.with(own, growth));
        let read = own
            .or(here)
            .and_then(|source| self.read(source, load, at_ff, table));
        if let Some((slew_ps, driven)) = read {
            edge.slew_ps = edge.slew_ps.max(slew_ps);
            edge.tail = Some(driven);
        }
        edge
    }

    /// A cell's tables read as one family of sources (`fit`), and that
    /// source at work on the net: the transition at the pin, and the
    /// edge. None where the family has no source for the tables.
    fn read(
        &self,
        (law, length, about): (Law, f64, f64),
        load: &PiLoad,
        at_ff: f64,
        table: f64,
    ) -> Option<(f64, Driven)> {
        // In the source's own time constants first, into the capacitor
        // the table was read at: what the transition comes to by the
        // very steps the net is then followed in, so that with no wire
        // the answer is the table's
        let step = about * self.swing.derate / Driven::STEPS;
        let plain = PiLoad {
            total_ff: 1.0,
            near_ff: 1.0,
            far_ff: 0.0,
            ohm: 0.0,
        };
        let mut alone = Driven::new(law, length, 1.0, &plain, step);
        let shape = self
            .swing
            .stated(alone.crossing(self.swing.upper) - alone.crossing(self.swing.lower));
        if shape <= 0.0 || shape.is_nan() {
            return None;
        }
        // In picoseconds: the time constant into `at_ff`
        let tau = table / shape;
        let mut driven = Driven::new(law, length * tau, at_ff / tau, load, step * tau);
        let slew_ps = self
            .swing
            .stated(driven.crossing(self.swing.upper) - driven.crossing(self.swing.lower));
        Some((slew_ps, driven))
    }
}

/// An edge as it moves at the pin that drives a net: its transition time
/// as the library states one, and its shape.
///
/// A cell's output into a net with resistance and much capacitance is no
/// straight line: it starts fast and ends in a long tail, and it is
/// still bending where it passes the middle of its swing ([`Source`]
/// follows it). An edge of which only the transition time is known (a
/// port's) is a straight line from rail to rail.
#[derive(Debug, Clone)]
pub struct Transition {
    /// The transition time at the pin, in picoseconds
    pub slew_ps: f64,
    /// The edge as its source makes it, where it is no straight line
    driven: Option<Driven>,
    /// The same edge by the other reading of its cell's tables, where
    /// the edge is wanted at its latest ([`Source::latest_into`])
    tail: Option<Driven>,
}

impl Transition {
    /// A straight line from rail to rail with the transition time
    /// `slew_ps`
    pub fn straight(slew_ps: f64) -> Self {
        Transition {
            slew_ps,
            driven: None,
            tail: None,
        }
    }

    /// The edge through a wire: the delay the wire adds between the
    /// middle of the edge at the driver and at the far point, and the
    /// transition time there, in picoseconds.
    ///
    /// The wire is taken as a wait and then one time constant, the two
    /// chosen to have the wire's mean and its spread ([`Way`]). A slow
    /// straight ramp comes out after the mean, whatever the spread. An
    /// edge that bends at its middle comes out later than that, by half
    /// the square of the spread for every unit of time over which its
    /// slope falls off: a cell's output on a heavy net with resistance
    /// is such an edge, and the far readers of that net are where it
    /// tells (a twentieth of the wire's delay, measured against a
    /// circuit simulation).
    pub fn through(&mut self, way: Way, swing: Swing) -> (f64, f64) {
        if way.mean_ps <= 0.0 {
            return (0.0, self.slew_ps);
        }
        let spread = way.spread_ps.clamp(0.0, way.mean_ps);
        let wait = way.mean_ps - spread;
        let Some(driven) = self.driven.as_mut() else {
            let (delay, slew) = ramp_through(spread, self.slew_ps, swing);
            return (wait + delay, slew);
        };
        let middle = driven.crossing(0.5);
        if spread <= 0.0 {
            return (wait, self.slew_ps);
        }
        let Some(found) = driven.behind(spread, swing) else {
            // Never got there in all the steps: as a straight line would
            let (delay, slew) = ramp_through(spread, self.slew_ps, swing);
            return (wait + delay, slew);
        };
        let slew = swing.stated(found[2] - found[0]);
        // At its latest, the edge ends as the later of its two readings
        let tail = self
            .tail
            .as_mut()
            .and_then(|tail| tail.behind(spread, swing))
            .map_or(slew, |found| slew.max(swing.stated(found[2] - found[0])));
        (wait + found[1] - middle, tail)
    }
}

/// What a net's wire comes to
#[derive(Debug, Clone, Copy, Default, PartialEq)]
pub struct WireEstimate {
    /// Length on the horizontal layer, in microns
    pub horizontal_um: f64,
    /// Length on the vertical layer, in microns
    pub vertical_um: f64,
    /// Capacitance of the wire, in femtofarads
    pub capacitance_ff: f64,
}

impl WireEstimate {
    pub fn length_um(&self) -> f64 {
        self.horizontal_um + self.vertical_um
    }
}

/// The wires of a placed design, as far as placement tells: how full each
/// layer is where, and from that what any tree of wire would weigh
#[derive(Debug, Clone)]
pub struct WireModel<'a> {
    rules: Option<&'a ExtractionRules>,
    layers: Vec<WireLayer>,
    /// Index of the layer horizontal runs are on, and vertical ones
    horizontal: usize,
    vertical: usize,
    /// The resistance of the vias a wire that is not routed yet is
    /// taken to go through: from a cell's pin up to the horizontal layer
    /// and up to the vertical one, and between the two, in ohms (one cut
    /// of each cut layer between)
    climbs: Climbs,
    dbu: f64,
    /// The grid: origin, square side (database units), squares each way
    origin: (i64, i64),
    side: i64,
    columns: usize,
    rows: usize,
    /// The rows' box: x0, y0, x1, y1
    core: (i64, i64, i64, i64),
    /// Per layer, per square: occupied track length, in database units
    laid: Vec<Vec<f64>>,
    /// Per layer, per square: the area the power grid's metal keeps
    /// from the wires of other layers (every track it touches, whole),
    /// in square database units
    area: Vec<Vec<f64>>,
    /// Per layer, per square: the area the nets' wires keep from a wire
    /// on another layer that crosses them, by the way they run
    /// (horizontal ones first): see [`WireModel::covered`]
    crossed: [Vec<Vec<f64>>; 2],
    /// What lies on each track, where the nets' wires are laid by their
    /// routes (see [`WireModel::with_wires`])
    tracks: Option<Tracks>,
}

/// See [`WireModel::climbs`]
#[derive(Debug, Clone, Copy, Default, PartialEq)]
struct Climbs {
    /// From a pin to the horizontal layer, and to the vertical one
    from_pin: [f64; 2],
    /// Between the horizontal layer and the vertical one
    turn: f64,
}

/// What lies on every track of every layer, stretch by stretch along it:
/// the metal a wire on a track has beside it is what is on the tracks
/// next to it there, not what the neighbourhood holds on average. A
/// clock's trunk between flip-flops and a stub among a gate's pins are
/// in the same grid square and have quite different company.
#[derive(Debug, Clone, Default)]
struct Tracks {
    /// A track is looked at in stretches this long (database units)
    stretch: i64,
    /// Per layer: its tracks, and the stretches along one
    size: Vec<(usize, usize)>,
    /// Per layer, per track and stretch: metal length there (database
    /// units; more than the stretch where several wires are laid on the
    /// one track)
    fill: Vec<Vec<f64>>,
    /// The same, of wires alone: the nets' and the power grid's, not the
    /// cells' own metal
    wires: Vec<Vec<f64>>,
    /// The same, of the power grid alone
    grid: Vec<Vec<f64>>,
    /// How wide the power grid's metal on a track is (microns) and
    /// where its middle lies across the tracks, by layer and by the
    /// place of track and stretch
    grid_width: HashMap<(usize, usize), (f64, i64)>,
    /// Per net with a routed wire: the track of each of its pieces, in
    /// the order of its connections
    taken: Vec<Vec<usize>>,
    /// The pieces that run across their layer's tracks (the steps from
    /// one track to the next), by layer and by the stretch along the way
    /// they run: where across that way each lies, and from where to
    /// where
    steps: HashMap<(usize, i64), Vec<Step>>,
    /// Every piece drawn, the nets' and the power grid's, by layer, by
    /// the way it runs (horizontal or not) and by the stretch along
    /// that way
    pieces: HashMap<(usize, bool, i64), Vec<Piece>>,
    /// For a drawn piece (by layer and direction), the stretches of it
    /// that the pieces on its lower side have it nearest on their upper
    /// side (from, to, the lower piece): see [`WireModel::drawn_ff`]
    paired: Paired,
    /// The drawn pieces by layer, direction and the track their lower
    /// edge is in ([`WireModel::track_of_edge`]), in order along it
    by_track: HashMap<(usize, bool, i64), Vec<Piece>>,
    /// What each drawn piece of a net has from the pieces on other
    /// layers that are not under or over it, in femtofarads
    /// ([`WireModel::weigh_across`])
    across: HashMap<(usize, bool, Piece), f64>,
}

/// A piece across its layer's tracks: the coordinate it runs at, its
/// two ends, the lower first, and its net
type Step = (i64, i64, i64, usize);

/// What a side of a wire keeps of the rules' figure to everything but
/// its neighbour, where that neighbour is a piece of the wire's own net.
/// The extractor the rules are written for books the figure once for the
/// two pieces that face each other, not once for each: the field between
/// two pieces at one voltage is no field, and what goes down and up from
/// the gap they share is one gap's worth.
const OWN_SHARE: f64 = 0.5;

/// A piece of metal as it is drawn, for what lies beside it: its lower
/// and upper edge across the way it runs, its two ends along it, and
/// its net ([`NO_NET`] for the power grid)
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
struct Piece {
    low: i64,
    high: i64,
    from: i64,
    to: i64,
    net: usize,
}

/// By a drawn piece (with its layer and direction), the stretches of it
/// that pieces on its lower side are paired with (from, to, that piece)
type Paired = HashMap<(usize, bool, Piece), Vec<(i64, i64, Piece)>>;

/// From this much capacitance on, in femtofarads, what a stretch of a
/// piece has to one wire on another layer is between the two nets, and
/// weighs on both; less than that is taken as the upper wire's to
/// ground. It is the extractor's threshold for a coupling.
const COUPLING_FF: f64 = 0.1;

/// The net of the power grid's metal among the [`Piece`]s
const NO_NET: usize = usize::MAX;

/// One side of a drawn piece: the stretches along it that have another
/// piece nearest to them there (from, to, that piece), and the
/// stretches that have none within reach
type Side = (Vec<(i64, i64, Piece)>, Vec<(i64, i64)>);

/// How many layers down and up a drawn piece is looked at for what is
/// under and over it (see [`WireModel::cover_on`])
const LAYERS_OF_COVER: usize = 5;

/// A piece further than this many pitches from a wire's edge is no
/// neighbour of it, whatever the rules' tables reach
const PITCHES_BESIDE: i64 = 10;

/// A step that has no other step of its layer this many pitches to its
/// lower side weighs twice on the wire above it (see
/// [`WireModel::ff_per_um_over_steps`])
const STEP_ALONE: f64 = 10.0;

/// The same reach for a wire along its tracks, in tracks (see
/// [`WireModel::ff_per_um_across`])
const WIRE_ALONE: i64 = 10;

fn stretches_of(model: &WireModel, layer: usize) -> usize {
    model.tracks.as_ref().map_or(1, |t| t.size[layer].1)
}

/// A track is looked at in stretches of this many routing pitches: a
/// few tracks' width, so that a neighbour counts where it runs alongside
/// and not where it merely is in the same part of the chip
const PITCHES_PER_STRETCH: f64 = 4.0;

/// Wires that run the same way count for each other's capacitance up to
/// this many layers apart, and up to this many tracks of the upper
/// layer to either side: the reach the extractor has that the rules'
/// diagonal tables are written for
const LAYERS_ACROSS: usize = 3;
const TRACKS_ACROSS: i64 = 3;

/// Grid squares are this many of the wider routing pitch on a side: wide
/// enough that a square's share of occupied tracks is a share of many
/// tracks, narrow enough to tell a crowded corner from an empty one
const TRACKS_PER_SQUARE: f64 = 24.0;

impl<'a> WireModel<'a> {
    /// Lay every net's tree and every cell's own metal over the grid.
    /// With `rules`, capacitance comes from them; without, from the LEF.
    pub fn new(
        design: &Design,
        lef: &Lef,
        terminals: &Terminals,
        rules: Option<&'a ExtractionRules>,
    ) -> Result<Self> {
        Self::with_wires(design, lef, terminals, rules, &[])
    }

    /// As [`WireModel::new`], with the nets' wires where they are laid:
    /// a net that `laid` has a wire for takes up the tracks of that
    /// wire, on the layers it is on; any other the tree over its pins.
    /// What lies where is then also kept track by track, with the
    /// stretches that their routes leave free across their grid cells
    /// given tracks of their own, and [`WireModel::laid_wires`] weighs
    /// each piece by what is on the tracks beside it.
    pub fn with_wires(
        design: &Design,
        lef: &Lef,
        terminals: &Terminals,
        rules: Option<&'a ExtractionRules>,
        routed: &[Option<LaidWire>],
    ) -> Result<Self> {
        let used = design
            .components
            .iter()
            .filter(|c| !c.physical_only)
            .map(|c| c.cell.as_str());
        let Some((horizontal, vertical)) = lef.route_layers(used) else {
            return Err(AsicError::Design(
                "the LEF files have no horizontal and vertical routing layer above the cells' \
                 pins to estimate wires on"
                    .into(),
            ));
        };
        if let Some(rules) = rules {
            if rules.layer_count() != lef.layers.len() {
                return Err(AsicError::Design(format!(
                    "the extraction rules describe {} routing layers and the LEF files {}: \
                     they are not of the same process",
                    rules.layer_count(),
                    lef.layers.len()
                )));
            }
        }
        let layers: Vec<WireLayer> = lef
            .layers
            .iter()
            .map(|layer| {
                let horizontal = layer.direction == Direction::Horizontal;
                WireLayer {
                    name: layer.name.clone(),
                    // A horizontal layer's tracks are a y pitch apart
                    pitch: if horizontal {
                        layer.pitch.1
                    } else {
                        layer.pitch.0
                    },
                    width: layer.width,
                    horizontal,
                    track_start: 0,
                    track_step: 0,
                    cross_start: 0,
                    alone_ff_per_um: layer.wire_ff_per_um(),
                    ohm_per_um: if layer.width > 0.0 {
                        layer.sheet_resistance / layer.width
                    } else {
                        0.0
                    },
                }
            })
            .collect();
        for index in [horizontal, vertical] {
            let layer = &layers[index];
            if layer.pitch <= 0.0 || layer.width <= 0.0 {
                return Err(AsicError::Design(format!(
                    "layer {} has no pitch or width in the LEF files",
                    layer.name
                )));
            }
        }

        let dbu = design.dbu as f64;
        let (x0, y0, x1, y1) = design.die;
        let pitch = layers[horizontal].pitch.max(layers[vertical].pitch);
        let side = ((TRACKS_PER_SQUARE * pitch * dbu).round() as i64).max(1);
        let squares = |span: i64| (((span.max(1)) + side - 1) / side).max(1) as usize;
        // The cells' pins are on the layer below the lower of the two
        // (see [`Lef::route_layers`]); through the cut layers from one
        // layer up to another, one cut of each
        let climb = |from: usize, to: usize| -> f64 {
            (from.min(to)..from.max(to))
                .map(|layer| {
                    lef.layers[layer]
                        .cut_above
                        .as_ref()
                        .map_or(0.0, |cut| cut.resistance_ohm)
                })
                .sum()
        };
        let pins = horizontal.min(vertical).saturating_sub(1);
        let climbs = Climbs {
            from_pin: [climb(pins, horizontal), climb(pins, vertical)],
            turn: climb(horizontal, vertical),
        };
        let mut model = WireModel {
            rules,
            horizontal,
            vertical,
            climbs,
            dbu,
            origin: (x0, y0),
            side,
            columns: squares(x1 - x0),
            rows: squares(y1 - y0),
            core: design.core(),
            laid: Vec::new(),
            area: Vec::new(),
            crossed: [Vec::new(), Vec::new()],
            tracks: None,
            layers,
        };
        model.laid = vec![vec![0.0; model.columns * model.rows]; model.layers.len()];
        model.area = model.laid.clone();
        model.crossed = [model.laid.clone(), model.laid.clone()];
        // Tracks as the floorplan has them, else as the LEF places them
        // from the die's corner
        for (layer, from_lef) in model.layers.iter_mut().zip(&lef.layers) {
            let across_x = !layer.horizontal;
            let tracks = design
                .tracks
                .iter()
                .find(|t| t.layer == layer.name && t.at_x == across_x);
            (layer.track_start, layer.track_step) = match tracks {
                Some(tracks) => (tracks.start, tracks.step),
                None => {
                    let (offset, origin) = if across_x {
                        (from_lef.offset.0, x0)
                    } else {
                        (from_lef.offset.1, y0)
                    };
                    (
                        origin + (offset * dbu).round() as i64,
                        (layer.pitch * dbu).round() as i64,
                    )
                }
            };
            layer.cross_start = design
                .tracks
                .iter()
                .find(|t| t.layer == layer.name && t.at_x != across_x)
                .map_or_else(
                    || {
                        let (offset, origin) = if across_x {
                            (from_lef.offset.1, y0)
                        } else {
                            (from_lef.offset.0, x0)
                        };
                        origin + (offset * dbu).round() as i64
                    },
                    |tracks| tracks.start,
                );
        }

        // The cells' own metal
        let index_of: HashMap<&str, usize> = lef
            .layers
            .iter()
            .enumerate()
            .map(|(i, layer)| (layer.name.as_str(), i))
            .collect();
        // With routes, track by track as well
        if routed.iter().any(Option::is_some) {
            let stretch = ((PITCHES_PER_STRETCH * pitch * dbu).round() as i64).max(1);
            let size: Vec<(usize, usize)> = model
                .layers
                .iter()
                .map(|layer| {
                    let (across, along) = if layer.horizontal {
                        (y1 - layer.track_start, x1 - x0)
                    } else {
                        (x1 - layer.track_start, y1 - y0)
                    };
                    let tracks = if layer.track_step > 0 {
                        (across.max(0) / layer.track_step + 1) as usize
                    } else {
                        1
                    };
                    (tracks, ((along.max(1) + stretch - 1) / stretch) as usize)
                })
                .collect();
            model.tracks = Some(Tracks {
                stretch,
                fill: size.iter().map(|&(t, n)| vec![0.0; t * n]).collect(),
                wires: size.iter().map(|&(t, n)| vec![0.0; t * n]).collect(),
                grid: size.iter().map(|&(t, n)| vec![0.0; t * n]).collect(),
                grid_width: HashMap::default(),
                size,
                taken: vec![Vec::new(); design.nets.len()],
                steps: HashMap::default(),
                pieces: HashMap::default(),
                paired: HashMap::default(),
                by_track: HashMap::default(),
                across: HashMap::default(),
            });
        }
        // Per track: the cells' and the power grid's metal, and the trees
        // of nets without a route
        let mut on_tracks = Laid::default();
        let mut trees = Laid::default();
        let mut laid = Laid::default();
        let mut area = Laid::default();
        for (layer, shape) in cell_metal(design, lef) {
            if let Some(&layer) = index_of.get(layer) {
                model.lay_box(&mut laid, &mut on_tracks, layer, shape);
            }
        }
        // A rail or strap takes up every track it covers, and is one
        // wire, on the track down its middle
        let mut grid = Laid::default();
        let mut grid_width: HashMap<(usize, usize), (f64, i64)> = HashMap::default();
        let mut drawn: Vec<(usize, bool, Piece)> = Vec::new();
        for (layer, shape, wire) in grid_metal(design, lef) {
            if let Some(&layer) = index_of.get(layer) {
                model.lay_box(&mut laid, &mut on_tracks, layer, shape);
                // The pad of a via between two wires of the grid is
                // metal on the layer, and no more: it covers nothing
                // and is beside nothing, as the extractor has it
                if !wire {
                    continue;
                }
                model.lay_area(&mut area, layer, model.whole_tracks(layer, shape));
                let (x0, y0, x1, y1) = shape;
                let (at, from, to, wide) = if model.layers[layer].horizontal {
                    ((y0 + y1) / 2, x0, x1, y1 - y0)
                } else {
                    ((x0 + x1) / 2, y0, y1, x1 - x0)
                };
                let wide = wide as f64 / model.dbu;
                model.on_track(layer, at, from, to, |slot, length| {
                    *grid.entry((layer, slot)).or_insert(0.0) += length;
                    let widest = grid_width.entry((layer, slot)).or_insert((0.0, at));
                    if wide > widest.0 {
                        *widest = (wide, at);
                    }
                });
                // As it is drawn, running the way it is longer
                let piece = if x1 - x0 >= y1 - y0 {
                    (
                        true,
                        Piece {
                            low: y0,
                            high: y1,
                            from: x0,
                            to: x1,
                            net: NO_NET,
                        },
                    )
                } else {
                    (
                        false,
                        Piece {
                            low: x0,
                            high: x1,
                            from: y0,
                            to: y1,
                            net: NO_NET,
                        },
                    )
                };
                drawn.push((layer, piece.0, piece.1));
            }
        }
        // Every net's tree: a wire of the layer's width on one track
        let mut wires = Laid::default();
        let mut crossed = [Laid::default(), Laid::default()];
        for net in 0..design.nets.len() {
            if let Some(Some(wire)) = routed.get(net) {
                model.lay_wire(&mut wires, wire);
                for run in wire.links.iter().flat_map(|link| &link.runs) {
                    let kept = run.weight * model.kept_across(run.layer, run.horizontal);
                    model.along(
                        run.horizontal,
                        run.at,
                        run.from,
                        run.to,
                        |square, length| {
                            *crossed[usize::from(!run.horizontal)]
                                .entry((run.layer, square))
                                .or_insert(0.0) += kept * length;
                        },
                    );
                }
                continue;
            }
            let points: Vec<(i64, i64)> = terminals.nets[net]
                .iter()
                .map(|t| terminals.position(design, t))
                .collect();
            model.lay_tree(&mut wires, &points);
            model.runs(&points, |layer, horizontal, at, from, to, weight| {
                let kept = weight * model.kept_across(layer, horizontal);
                model.along(horizontal, at, from, to, |square, length| {
                    *crossed[usize::from(!horizontal)]
                        .entry((layer, square))
                        .or_insert(0.0) += kept * length;
                });
            });
            model.runs(&points, |layer, _, at, from, to, weight| {
                model.on_track(layer, at, from, to, |slot, length| {
                    *trees.entry((layer, slot)).or_insert(0.0) += weight * length;
                });
            });
        }
        if model.tracks.is_some() {
            for ((layer, slot), length) in on_tracks {
                model.fill(layer, slot, length);
            }
            for ((layer, slot), length) in trees {
                model.fill_wire(layer, slot, length);
            }
            if let Some(tracks) = &mut model.tracks {
                for ((layer, slot), length) in grid {
                    tracks.wires[layer][slot] += length;
                    tracks.grid[layer][slot] += length;
                }
                tracks.grid_width = grid_width;
            }
            for (layer, horizontal, piece) in drawn {
                model.draw(layer, horizontal, piece);
            }
            model.take_tracks(routed);
        }
        for ((layer, square), length) in wires {
            model.laid[layer][square] += length;
        }
        for (way, crossed) in crossed.into_iter().enumerate() {
            for ((layer, square), area) in crossed {
                model.crossed[way][layer][square] += area;
            }
        }
        for ((layer, square), length) in laid {
            model.laid[layer][square] += length;
        }
        for ((layer, square), covered) in area {
            model.area[layer][square] += covered;
        }
        Ok(model)
    }

    /// The names of the layers horizontal and vertical runs are taken to
    /// be on
    pub fn route_layers(&self) -> (&str, &str) {
        (
            &self.layers[self.horizontal].name,
            &self.layers[self.vertical].name,
        )
    }

    /// Whether capacitance comes from extraction rules (or from the LEF)
    pub fn has_rules(&self) -> bool {
        self.rules.is_some()
    }

    fn square(&self, x: i64, y: i64) -> usize {
        let column = ((x - self.origin.0).div_euclid(self.side)).clamp(0, self.columns as i64 - 1);
        let row = ((y - self.origin.1).div_euclid(self.side)).clamp(0, self.rows as i64 - 1);
        row as usize * self.columns + column as usize
    }

    /// Call `f` with each grid square a run from `from` to `to` along one
    /// axis passes through and the length of the run inside it
    fn along(&self, horizontal: bool, at: i64, from: i64, to: i64, mut f: impl FnMut(usize, f64)) {
        let (from, to) = (from.min(to), from.max(to));
        if from == to {
            return;
        }
        let origin = if horizontal {
            self.origin.0
        } else {
            self.origin.1
        };
        let mut position = from;
        while position < to {
            let index = (position - origin).div_euclid(self.side);
            let end = (origin + (index + 1) * self.side).min(to);
            let square = if horizontal {
                self.square(position, at)
            } else {
                self.square(at, position)
            };
            f(square, (end - position) as f64);
            position = end;
        }
    }

    /// The power rails of the design's rows: a cell's power and ground
    /// pins that reach from one side of the cell to the other are pieces
    /// of rails that run the length of the row, whether or not a cell
    /// sits at every spot (the power grid draws them in full). Each rail
    /// once, though the rows on both sides of it draw it: layer name and
    /// box.
    fn rails<'l>(design: &Design, lef: &'l Lef) -> Vec<Rail<'l>> {
        // Where rails lie in a cell as drawn: layer and the span across
        let mut spans: Vec<(&'l str, i64, i64, i64)> = Vec::new();
        let mut seen: Vec<&str> = Vec::new();
        for c in &design.components {
            if seen.contains(&c.cell.as_str()) {
                continue;
            }
            seen.push(&c.cell);
            let Some(cell) = lef.macros.get(&c.cell) else {
                continue;
            };
            for pin in cell.pins.values().filter(|pin| is_rail(pin, cell)) {
                for (layer, rect) in &pin.shapes {
                    if rect.x0 <= 0.0 && rect.x1 >= cell.width {
                        let span = (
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
        let mut rails: Vec<Rail<'l>> = Vec::new();
        for row in &design.rows {
            for &(layer, low, high, height) in &spans {
                if height != row.height {
                    continue;
                }
                let (low, high) = if row.orient.is_upside_down() {
                    (height - high, height - low)
                } else {
                    (low, high)
                };
                let rail = (layer, (row.x, row.y + low, row.end(), row.y + high));
                if !rails.contains(&rail) {
                    rails.push(rail);
                }
            }
        }
        rails
    }

    /// The area of a box of metal on a layer, square by square
    fn lay_area(&self, area: &mut Laid, layer: usize, (x0, y0, x1, y1): Box) {
        let column =
            |x: i64| ((x - self.origin.0).div_euclid(self.side)).clamp(0, self.columns as i64 - 1);
        let row =
            |y: i64| ((y - self.origin.1).div_euclid(self.side)).clamp(0, self.rows as i64 - 1);
        for r in row(y0)..=row(y1) {
            for c in column(x0)..=column(x1) {
                let (sx, sy) = (self.origin.0 + c * self.side, self.origin.1 + r * self.side);
                let w = (x1.min(sx + self.side) - x0.max(sx)).max(0);
                let h = (y1.min(sy + self.side) - y0.max(sy)).max(0);
                if w > 0 && h > 0 {
                    let square = r as usize * self.columns + c as usize;
                    *area.entry((layer, square)).or_insert(0.0) += w as f64 * h as f64;
                }
            }
        }
    }

    /// Lay a box of metal: its length along the layer's direction on
    /// every track whose centre line it covers (one at least: a shape
    /// between two tracks still takes one)
    fn lay_box(&self, laid: &mut Laid, on_tracks: &mut Laid, layer: usize, shape: Box) {
        let this = &self.layers[layer];
        let horizontal = this.horizontal;
        let (x0, y0, x1, y1) = shape;
        // (from, to) along the tracks and (low, high) across them
        let ((from, to), (low, high)) = if horizontal {
            ((x0, x1), (y0, y1))
        } else {
            ((y0, y1), (x0, x1))
        };
        if to <= from || high < low {
            return;
        }
        let step = this.track_step;
        let covered: Vec<i64> = if step > 0 {
            let first = (low - this.track_start).div_euclid(step)
                + i64::from((low - this.track_start).rem_euclid(step) != 0);
            let last = (high - this.track_start).div_euclid(step);
            (first..=last)
                .map(|k| this.track_start + k * step)
                .collect()
        } else {
            Vec::new()
        };
        let tracks = if covered.is_empty() {
            vec![(low + high) / 2]
        } else {
            covered
        };
        for across in tracks {
            self.along(horizontal, across, from, to, |square, length| {
                *laid.entry((layer, square)).or_insert(0.0) += length;
            });
            self.on_track(layer, across, from, to, |slot, length| {
                *on_tracks.entry((layer, slot)).or_insert(0.0) += length;
            });
        }
    }

    /// The track of a layer nearest a coordinate across it
    /// Whether a piece runs across its layer's tracks (a step from one
    /// track to the next, as detailed routing draws them)
    fn crosses(&self, run: &Run) -> bool {
        run.horizontal != self.layers[run.layer].horizontal
    }

    fn track(&self, layer: usize, at: i64) -> usize {
        let this = &self.layers[layer];
        let tracks = self.tracks.as_ref().map_or(1, |t| t.size[layer].0);
        if this.track_step <= 0 {
            return 0;
        }
        let nearest = ((at - this.track_start) as f64 / this.track_step as f64).round() as i64;
        nearest.clamp(0, tracks as i64 - 1) as usize
    }

    /// Call `f` with each stretch of its track that a run on a layer
    /// passes (as the place of track and stretch in the layer's list)
    /// and the length of the run in it. Nothing without tracks.
    fn on_track(&self, layer: usize, at: i64, from: i64, to: i64, mut f: impl FnMut(usize, f64)) {
        let Some(tracks) = &self.tracks else {
            return;
        };
        let (from, to) = (from.min(to), from.max(to));
        let (_, stretches) = tracks.size[layer];
        let origin = if self.layers[layer].horizontal {
            self.origin.0
        } else {
            self.origin.1
        };
        let track = self.track(layer, at);
        let mut position = from;
        while position < to {
            let index = (position - origin).div_euclid(tracks.stretch);
            let end = (origin + (index + 1) * tracks.stretch).min(to);
            let stretch = index.clamp(0, stretches as i64 - 1) as usize;
            f(track * stretches + stretch, (end - position) as f64);
            position = end;
        }
    }

    /// A net's drawn piece as the pieces around it see it: its edges
    /// across the way it runs and its two ends
    fn piece_of(&self, net: usize, run: &Run) -> Piece {
        let half = (self.layers[run.layer].width * self.dbu / 2.0).round() as i64;
        Piece {
            low: run.at - half,
            high: run.at + half,
            from: run.from.min(run.to),
            to: run.from.max(run.to),
            net,
        }
    }

    /// What a drawn piece has beside it on its lower side or on its
    /// upper: the other pieces of its layer that run its way, the nets'
    /// and the power grid's, each where it is and as wide as it is. The
    /// stretches of the piece that have one nearest to them, within
    /// [`PITCHES_BESIDE`] pitches of its edge, and the stretches that
    /// have none. Of two as near, the one that begins first is the one
    /// beside (two pieces of a net overlap where they meet, each drawn
    /// half a width beyond its end).
    ///
    /// Pieces that run the other way are no neighbours: beside a step
    /// across the tracks that leaves the steps of other wires, and not
    /// the wires along the tracks, which meet it end on.
    fn nearest(&self, layer: usize, horizontal: bool, piece: &Piece, upper: bool) -> Side {
        let (from, to) = (piece.from, piece.to);
        let Some(tracks) = &self.tracks else {
            return (Vec::new(), vec![(from, to)]);
        };
        if to <= from {
            return (Vec::new(), Vec::new());
        }
        let origin = if horizontal {
            self.origin.0
        } else {
            self.origin.1
        };
        let reach = (PITCHES_BESIDE as f64 * self.layers[layer].pitch * self.dbu).round() as i64;
        // Edge to edge, for the pieces wholly to this side
        let gap = |other: &Piece| {
            if upper {
                other.low - piece.high
            } else {
                piece.low - other.high
            }
        };
        let first = (from - origin).div_euclid(tracks.stretch);
        let last = (to - 1 - origin).div_euclid(tracks.stretch);
        let mut there: Vec<Piece> = (first..=last)
            .filter_map(|stretch| tracks.pieces.get(&(layer, horizontal, stretch)))
            .flatten()
            .filter(|other| other.from < to && other.to > from)
            .filter(|other| gap(other) > 0 && gap(other) < reach)
            .copied()
            .collect();
        there.sort_unstable_by_key(|other| (gap(other), other.from, other.to, other.net));
        there.dedup();
        // What of the piece has nothing nearer yet
        let mut met = Vec::new();
        let mut open = vec![(from, to)];
        for other in there {
            let mut left = Vec::with_capacity(open.len() + 1);
            for (lo, hi) in open {
                let (a, b) = (lo.max(other.from), hi.min(other.to));
                if b <= a {
                    left.push((lo, hi));
                    continue;
                }
                met.push((a, b, other));
                if lo < a {
                    left.push((lo, a));
                }
                if b < hi {
                    left.push((b, hi));
                }
            }
            open = left;
            if open.is_empty() {
                break;
            }
        }
        (met, open)
    }

    /// Pair every drawn piece with what is nearest on its upper side,
    /// and keep the pairs by the upper piece: a piece is weighed on its
    /// lower side by the pieces that look up at it, as the extractor
    /// the rules are written for goes through a layer (see
    /// [`WireModel::drawn_ff`])
    fn pair_pieces(&mut self) {
        let Some(tracks) = &self.tracks else {
            return;
        };
        let mut all: Vec<(usize, bool, Piece)> = tracks
            .pieces
            .iter()
            .flat_map(|(&(layer, horizontal, _), pieces)| {
                pieces.iter().map(move |&piece| (layer, horizontal, piece))
            })
            .collect();
        all.sort_unstable();
        all.dedup();
        let mut paired = Paired::default();
        for (layer, horizontal, lower) in all {
            for (from, to, upper) in self.nearest(layer, horizontal, &lower, true).0 {
                // The power grid's metal is weighed for no one
                if upper.net != NO_NET {
                    paired
                        .entry((layer, horizontal, upper))
                        .or_default()
                        .push((from, to, lower));
                }
            }
        }
        if let Some(tracks) = &mut self.tracks {
            tracks.paired = paired;
        }
    }

    /// The track of a layer, counted across the way a piece runs, that
    /// an edge of the piece is in: the tracks as the floorplan has them
    /// that way, each from half a wire's width below its centre line to
    /// the next
    fn track_of_edge(&self, layer: usize, horizontal: bool, edge: i64) -> i64 {
        let this = &self.layers[layer];
        let pitch = if this.track_step > 0 {
            this.track_step
        } else {
            (this.pitch * self.dbu).round() as i64
        };
        let first = if horizontal == this.horizontal {
            this.track_start
        } else {
            this.cross_start
        };
        let half = (this.width * self.dbu / 2.0).round() as i64;
        (edge - (first - half)).div_euclid(pitch.max(1)).max(0)
    }

    /// As [`WireModel::nearest`], for the pairing across layers
    /// ([`WireModel::weigh_across`]): the pieces that begin further up
    /// (or down) across the layer than this one, within
    /// [`PITCHES_BESIDE`] pitches of its edge, those that overlap it
    /// among them, the nearest first
    fn facing(&self, layer: usize, horizontal: bool, piece: &Piece, upper: bool) -> Side {
        let (from, to) = (piece.from, piece.to);
        let Some(tracks) = &self.tracks else {
            return (Vec::new(), vec![(from, to)]);
        };
        if to <= from {
            return (Vec::new(), Vec::new());
        }
        let origin = if horizontal {
            self.origin.0
        } else {
            self.origin.1
        };
        let reach = (PITCHES_BESIDE as f64 * self.layers[layer].pitch * self.dbu).round() as i64;
        let there = |other: &Piece| {
            if upper {
                other.low > piece.low && other.low < piece.high + reach
            } else {
                other.low < piece.low && piece.low < other.high + reach
            }
        };
        let first = (from - origin).div_euclid(tracks.stretch);
        let last = (to - 1 - origin).div_euclid(tracks.stretch);
        let mut others: Vec<Piece> = (first..=last)
            .filter_map(|stretch| tracks.pieces.get(&(layer, horizontal, stretch)))
            .flatten()
            .filter(|other| other.from < to && other.to > from && there(other))
            .copied()
            .collect();
        others.sort_unstable_by_key(|other| {
            let far = if upper { other.low } else { -other.low };
            (far, other.from, other.to, other.net)
        });
        others.dedup();
        let mut met = Vec::new();
        let mut open = vec![(from, to)];
        for other in others {
            let mut left = Vec::with_capacity(open.len() + 1);
            for (lo, hi) in open {
                let (a, b) = (lo.max(other.from), hi.min(other.to));
                if b <= a {
                    left.push((lo, hi));
                    continue;
                }
                met.push((a, b, other));
                if lo < a {
                    left.push((lo, a));
                }
                if b < hi {
                    left.push((b, hi));
                }
            }
            open = left;
            if open.is_empty() {
                break;
            }
        }
        (met, open)
    }

    /// What every drawn piece of a net has from the pieces on other
    /// layers that run its way and are not under or over it: the rules'
    /// tables of diagonal coupling (`DIAGUNDER`), applied piece by
    /// piece as the extractor they are written for applies them.
    ///
    /// It goes through the pieces of a layer that run one way. Each
    /// counts, as the lower one, for the stretches of it that have a
    /// piece beside them on its upper side, for the stretches that have
    /// none there, and once more for the stretches that have none on
    /// its lower side: so a wire with nothing below it on its layer
    /// counts twice. (A rail or strap of the power grid counts only
    /// where a net's piece is beside it on its upper side.)
    ///
    /// Such a stretch is paired, on each of the next [`LAYERS_ACROSS`]
    /// layers up, with the pieces that run its way there, where no
    /// layer from the one above it up to that one covers it
    /// ([`WireModel::taken_on`], on the line of its lower edge): first
    /// with those on the track of that layer its lower edge is in, then
    /// for what they leave with those one track up, one down, and so on
    /// to [`TRACKS_ACROSS`] tracks either side. A pair has what the
    /// table gives at the sideways gap between the two (none where one
    /// is over the other) for the length they share. It weighs on the
    /// upper piece. Where the two are of different nets and it is
    /// [`COUPLING_FF`] or more, it is between the two nets and weighs
    /// on the lower piece too. What the power grid has above is no
    /// net's.
    ///
    /// Every wire that is there counts. (The extractor itself walks
    /// each upper track with an index that only moves forward along a
    /// line of the lower layer, and so misses wires that lie behind
    /// where an earlier stretch of the line ended: its figure for this
    /// term is 5 to 12% less on the designs it was compared on.)
    fn weigh_across(&mut self) {
        let (Some(rules), Some(tracks)) = (self.rules, &self.tracks) else {
            return;
        };
        let mut all: Vec<(usize, bool, Piece)> = tracks
            .pieces
            .iter()
            .flat_map(|(&(layer, horizontal, _), pieces)| {
                pieces.iter().map(move |&piece| (layer, horizontal, piece))
            })
            .collect();
        all.sort_unstable();
        all.dedup();
        let mut by_track: HashMap<(usize, bool, i64), Vec<Piece>> = HashMap::default();
        for &(layer, horizontal, piece) in &all {
            by_track
                .entry((
                    layer,
                    horizontal,
                    self.track_of_edge(layer, horizontal, piece.low),
                ))
                .or_default()
                .push(piece);
        }
        for pieces in by_track.values_mut() {
            pieces.sort_unstable_by_key(|piece| (piece.from, piece.to, piece.low, piece.net));
        }
        let offsets: Vec<i64> = std::iter::once(0)
            .chain((1..=TRACKS_ACROSS).flat_map(|k| [k, -k]))
            .collect();
        let top = self.layers.len() - 1;
        let mut across: HashMap<(usize, bool, Piece), f64> = HashMap::default();
        for &(layer, horizontal, lower) in &all {
            if (layer + 1..=(layer + LAYERS_ACROSS).min(top))
                .all(|upper| !rules.has_diagonal(layer, upper))
            {
                continue;
            }
            // The stretches it counts for
            let (met, open) = self.facing(layer, horizontal, &lower, true);
            let mut stretches: Vec<(i64, i64)> = met
                .into_iter()
                .filter(|(_, _, other)| {
                    other.low > lower.high && (lower.net != NO_NET || other.net != NO_NET)
                })
                .map(|(from, to, _)| (from, to))
                .collect();
            if lower.net != NO_NET {
                stretches.extend(open);
                stretches.extend(self.facing(layer, horizontal, &lower, false).1);
            }
            for stretch in stretches {
                let mut clear = vec![stretch];
                for upper in layer + 1..=(layer + LAYERS_ACROSS).min(top) {
                    // What no layer covers up to and on this one
                    let covered = self.taken_on(upper, horizontal, lower.low, stretch);
                    clear = clear
                        .into_iter()
                        .flat_map(|(mut from, to)| {
                            let mut left = Vec::new();
                            for &(lo, hi) in &covered {
                                if hi <= from {
                                    continue;
                                }
                                if lo >= to {
                                    break;
                                }
                                if lo > from {
                                    left.push((from, lo));
                                }
                                from = from.max(hi);
                                if from >= to {
                                    break;
                                }
                            }
                            if from < to {
                                left.push((from, to));
                            }
                            left
                        })
                        .collect();
                    if clear.is_empty() {
                        break;
                    }
                    if !rules.has_diagonal(layer, upper) {
                        continue;
                    }
                    let under = self.track_of_edge(upper, horizontal, lower.low);
                    for &part in &clear {
                        let mut left = vec![part];
                        for offset in &offsets {
                            let Some(there) = by_track.get(&(upper, horizontal, under + offset))
                            else {
                                continue;
                            };
                            let mut rest = Vec::new();
                            for (from, to) in left {
                                let mut at = from;
                                for other in there {
                                    if other.to <= at {
                                        continue;
                                    }
                                    if other.from >= to {
                                        break;
                                    }
                                    if other.from > at {
                                        rest.push((at, other.from));
                                    }
                                    let (a, b) = (at.max(other.from), to.min(other.to));
                                    at = b;
                                    let gap = (other.low - lower.high).max(lower.low - other.high);
                                    let ff =
                                        rules.diagonal(layer, upper, gap.max(0) as f64 / self.dbu)
                                            * (b - a) as f64
                                            / self.dbu;
                                    if other.net != NO_NET {
                                        *across
                                            .entry((upper, horizontal, *other))
                                            .or_insert(0.0) += ff;
                                        if lower.net != NO_NET
                                            && lower.net != other.net
                                            && ff >= COUPLING_FF
                                        {
                                            *across
                                                .entry((layer, horizontal, lower))
                                                .or_insert(0.0) += ff;
                                        }
                                    }
                                    if at >= to {
                                        break;
                                    }
                                }
                                if at < to {
                                    rest.push((at, to));
                                }
                            }
                            left = rest;
                            if left.is_empty() {
                                break;
                            }
                        }
                    }
                }
            }
        }
        if let Some(tracks) = &mut self.tracks {
            tracks.by_track = by_track;
            tracks.across = across;
        }
    }

    /// The stretches of a line (running `horizontal` or not) that a
    /// layer covers, as the extractor the rules are written for sees
    /// it: the layer in cells a pitch wide across its tracks and a
    /// wire's width long, a cell taken by any wire of the power grid
    /// that touches it and by any net's piece that runs across the line
    fn taken_on(
        &self,
        other: usize,
        horizontal: bool,
        line: i64,
        (from, to): (i64, i64),
    ) -> Vec<(i64, i64)> {
        let mut taken = Vec::new();
        let Some(tracks) = &self.tracks else {
            return taken;
        };
        let origin = |horizontal: bool| {
            if horizontal {
                self.origin.0
            } else {
                self.origin.1
            }
        };
        // A stretch of metal widened to the cells it touches
        let cells = |lo: i64, hi: i64, size: i64, anchor: i64| {
            if size <= 0 {
                return (lo, hi);
            }
            (
                anchor + (lo - anchor).div_euclid(size) * size,
                anchor + ((hi - anchor).div_euclid(size) + 1) * size,
            )
        };
        let that = &self.layers[other];
        let pitch = if that.track_step > 0 {
            that.track_step
        } else {
            (that.pitch * self.dbu).round() as i64
        };
        let width = (that.width * self.dbu).round() as i64;
        let edge = that.track_start - pitch / 2;
        // Along the line and across it: a pitch across the other
        // layer's tracks, a width along them
        let (along, across) = if that.horizontal == horizontal {
            ((width, 0), (pitch, edge))
        } else {
            ((pitch, edge), (width, 0))
        };
        let mut hit = |lo: i64, hi: i64, a: i64, b: i64| {
            let (a, b) = cells(a, b, across.0, across.1);
            if a <= line && line < b {
                let (lo, hi) = cells(lo, hi, along.0, along.1);
                if lo < to && hi > from {
                    taken.push((lo.max(from), hi.min(to)));
                }
            }
        };
        // Pieces that run across the line, the nets' and the grid's,
        // are found by where it lies: there, and as far from there as
        // a cell reaches beyond the metal in it
        let beyond = pitch.max(width);
        let stretch_of =
            |at: i64, horizontal: bool| (at - origin(horizontal)).div_euclid(tracks.stretch);
        for crossing in
            stretch_of(line - beyond, !horizontal)..=stretch_of(line + beyond, !horizontal)
        {
            for piece in tracks
                .pieces
                .get(&(other, !horizontal, crossing))
                .into_iter()
                .flatten()
            {
                hit(piece.low, piece.high, piece.from, piece.to);
            }
        }
        // and the grid's that run its way, by where it runs
        let first = stretch_of(from - beyond, horizontal);
        let last = stretch_of(to - 1 + beyond, horizontal);
        for stretch in first..=last {
            for piece in tracks
                .pieces
                .get(&(other, horizontal, stretch))
                .into_iter()
                .flatten()
                .filter(|piece| piece.net == NO_NET)
            {
                hit(piece.from, piece.to, piece.low, piece.high);
            }
        }
        // (a piece is kept for every stretch it passes)
        taken.sort_unstable();
        taken.dedup();
        taken
    }

    /// What a line along a layer has under and over it, stretch by
    /// stretch (from, to, the layer under, the layer over), as the
    /// extractor the rules are written for sees it: each layer in cells
    /// a pitch wide across its tracks and a wire's width long, a cell
    /// taken by any wire of the power grid that touches it and by any
    /// net's piece that runs across the line; under the line is the
    /// first layer going down with a taken cell on it, over it the
    /// first going up, within [`LAYERS_OF_COVER`] layers. Pieces of
    /// nets that run the same way are no cover (they are beside or they
    /// are not), and a cell's own metal is none.
    fn cover_on(
        &self,
        layer: usize,
        horizontal: bool,
        line: i64,
        (from, to): (i64, i64),
    ) -> Vec<(i64, i64, Option<usize>, Option<usize>)> {
        if self.tracks.is_none() {
            return vec![(from, to, None, None)];
        }
        let low = layer.saturating_sub(LAYERS_OF_COVER);
        let high = (layer + LAYERS_OF_COVER).min(self.layers.len() - 1);
        let mut taken: Vec<Vec<(i64, i64)>> = vec![Vec::new(); self.layers.len()];
        for other in (low..=high).filter(|&other| other != layer) {
            taken[other] = self.taken_on(other, horizontal, line, (from, to));
        }
        let mut cuts: Vec<i64> = taken
            .iter()
            .flatten()
            .flat_map(|&(lo, hi)| [lo, hi])
            .filter(|&cut| cut > from && cut < to)
            .collect();
        cuts.extend([from, to]);
        cuts.sort_unstable();
        cuts.dedup();
        cuts.windows(2)
            .map(|pair| {
                let middle = (pair[0] + pair[1]) / 2;
                let covered = |other: &usize| {
                    taken[*other]
                        .iter()
                        .any(|&(lo, hi)| lo <= middle && middle < hi)
                };
                (
                    pair[0],
                    pair[1],
                    (low..layer).rev().find(covered),
                    (layer + 1..=high).find(covered),
                )
            })
            .collect()
    }

    /// The capacitance of a drawn piece of a net, in femtofarads, as
    /// the extractor the rules are written for comes to it. It goes
    /// through the pieces of a layer that run one way and pairs each
    /// with what is nearest on its upper side
    /// ([`WireModel::nearest`]), stretch by stretch. Such a pair
    /// weighs, on the upper side of the lower piece and on the lower
    /// side of the upper one alike, what the rules give at the distance
    /// between them with what is under and over the *lower* piece there
    /// ([`WireModel::cover_on`] on the line of its lower edge):
    ///
    /// - two nets: the capacitance to the neighbour and to the rest;
    /// - two pieces of one net: no neighbour to charge, only what the
    ///   rules give to everything but a neighbour that near, once for
    ///   the pair: half each under or over other metal, and all of it
    ///   to the lower piece where there is none.
    ///
    /// A stretch of the upper side with nothing in reach weighs as a
    /// wire alone. So does a stretch of the lower side with nothing in
    /// reach. But a stretch of the lower side whose piece below is
    /// paired with another (two pieces of a net that overlap where they
    /// meet are both over it, and it is paired with one) weighs
    /// nothing.
    fn drawn_ff(&self, net: usize, run: &Run) -> f64 {
        let length = (run.to - run.from).abs() as f64 / self.dbu;
        let alone = self.layers[run.layer].alone_ff_per_um;
        let (Some(rules), Some(tracks)) = (self.rules, &self.tracks) else {
            return length * alone;
        };
        let (layer, horizontal) = (run.layer, run.horizontal);
        let piece = self.piece_of(net, run);
        let key = |layer: Option<usize>| layer.map_or(0, |layer| layer + 1);
        // A stretch on a line, at what a table gives it (told whether
        // anything is under or over); half a lone wire without a table
        let weigh = |line: i64, stretch: (i64, i64), rate: &dyn Fn(&RuleTable, bool) -> f64| {
            self.cover_on(layer, horizontal, line, stretch)
                .into_iter()
                .map(|(from, to, under, over)| {
                    (to - from) as f64 / self.dbu
                        * rules
                            .table(layer, key(under), key(over))
                            .map_or(alone / 2.0, |table| {
                                rate(table, under.is_some() || over.is_some())
                            })
                })
                .sum::<f64>()
        };
        let lone = |table: &RuleTable, _: bool| table.fringe(f64::INFINITY);
        let um = |gap: i64| gap as f64 / self.dbu;
        let mut total = 0.0;
        // Its upper side: what it is paired with, and the rest alone
        let (met, open) = self.nearest(layer, horizontal, &piece, true);
        for (from, to, upper) in met {
            let distance = um(upper.low - piece.high);
            total += weigh(piece.low, (from, to), &|table, covered| {
                if upper.net == net {
                    table.fringe(distance) * if covered { OWN_SHARE } else { 1.0 }
                } else {
                    table.side(distance)
                }
            });
        }
        for stretch in open {
            total += weigh(piece.low, stretch, &lone);
        }
        // Its lower side: the pieces paired with it, and alone where
        // nothing is in reach
        for &(from, to, lower) in tracks
            .paired
            .get(&(layer, horizontal, piece))
            .into_iter()
            .flatten()
        {
            let distance = um(piece.low - lower.high);
            total += weigh(lower.low, (from, to), &|table, covered| {
                if lower.net == net {
                    table.fringe(distance) * if covered { OWN_SHARE } else { 0.0 }
                } else {
                    table.side(distance)
                }
            });
        }
        for stretch in self.nearest(layer, horizontal, &piece, false).1 {
            total += weigh(piece.low, stretch, &lone);
        }
        total
    }

    /// What a drawn piece of a net has from the pieces on other layers
    /// that are not under or over it ([`WireModel::weigh_across`])
    fn across_ff(&self, net: usize, run: &Run) -> f64 {
        self.tracks.as_ref().map_or(0.0, |tracks| {
            tracks
                .across
                .get(&(run.layer, run.horizontal, self.piece_of(net, run)))
                .copied()
                .unwrap_or(0.0)
        })
    }

    /// How much of a stretch of a track holds the wire of the net that
    /// `own` is of, up to all of it
    fn own_on_slot(&self, layer: usize, track: i64, stretch: usize, own: &Laid) -> f64 {
        let Some(tracks) = &self.tracks else {
            return 0.0;
        };
        let (count, stretches) = tracks.size[layer];
        if track < 0 || track >= count as i64 {
            return 0.0;
        }
        let slot = track as usize * stretches + stretch;
        let own = own.get(&(layer, slot)).copied().unwrap_or(0.0);
        (own / tracks.stretch as f64).clamp(0.0, 1.0)
    }

    /// The connections of a spanning tree over points (Prim's algorithm,
    /// rectilinear distance), as indices of points: each connection joins
    /// a point to one joined before it, starting from the first point
    pub(super) fn tree(points: &[(i64, i64)]) -> Vec<(usize, usize)> {
        let mut edges = Vec::with_capacity(points.len().saturating_sub(1));
        if points.len() < 2 {
            return edges;
        }
        let far = |a: (i64, i64), b: (i64, i64)| (a.0 - b.0).abs() + (a.1 - b.1).abs();
        let mut nearest: Vec<(i64, usize)> =
            points.iter().map(|p| (far(*p, points[0]), 0)).collect();
        let mut joined = vec![false; points.len()];
        joined[0] = true;
        for _ in 1..points.len() {
            let next = (0..points.len())
                .filter(|&i| !joined[i])
                .min_by_key(|&i| (nearest[i].0, i))
                .expect("a point not yet joined");
            joined[next] = true;
            edges.push((nearest[next].1, next));
            for i in 0..points.len() {
                if !joined[i] {
                    let d = far(points[i], points[next]);
                    if d < nearest[i].0 {
                        nearest[i] = (d, next);
                    }
                }
            }
        }
        edges
    }

    /// Call `f` for each straight run of one connection: its layer,
    /// whether it is horizontal, the coordinate it runs at, its two ends,
    /// and its weight (a connection is half one L and half the other)
    fn runs_of(&self, (a, b): Edge, f: &mut impl FnMut(usize, bool, i64, i64, i64, f64)) {
        if a.1 == b.1 {
            f(self.horizontal, true, a.1, a.0, b.0, 1.0);
        } else if a.0 == b.0 {
            f(self.vertical, false, a.0, a.1, b.1, 1.0);
        } else {
            f(self.horizontal, true, a.1, a.0, b.0, 0.5);
            f(self.vertical, false, b.0, a.1, b.1, 0.5);
            f(self.vertical, false, a.0, a.1, b.1, 0.5);
            f(self.horizontal, true, b.1, a.0, b.0, 0.5);
        }
    }

    /// Call `f` for each straight run of the tree over `points`
    fn runs(&self, points: &[(i64, i64)], mut f: impl FnMut(usize, bool, i64, i64, i64, f64)) {
        for (a, b) in Self::tree(points) {
            self.runs_of((points[a], points[b]), &mut f);
        }
    }

    /// The tree over `points` as resistors and capacitors: one branch per
    /// connection, from a point joined earlier to the point it joins,
    /// starting at the first point (a net's driver). `own` as for
    /// [`WireModel::estimate`].
    ///
    /// A connection's resistance is its metal's and that of the vias a
    /// routed wire goes through on its way, which on a process with
    /// thick metal and small cuts is most of it (IHP's cuts between
    /// its lower layers are 20 ohm each, as much as 40 um of wire):
    /// - the driver's own, from its pin up to the layer its wire
    ///   leaves on;
    /// - one between the two layers where a connection turns its
    ///   corner;
    /// - one where a connection leaves a point on the other layer than
    ///   the wire came to it on.
    ///
    /// A connection round a corner is half one L and half the other,
    /// so it leaves on either layer and arrives on either, half each,
    /// and the vias are counted by those shares. A reader's own vias,
    /// from the wire down to its pin, carry that pin alone and are left
    /// out.
    pub fn branches(&self, points: &[(i64, i64)], own: Option<&Footprint>) -> Vec<Branch> {
        // Per point: the share of the wire that comes to it on the
        // horizontal layer (the rest on the vertical); none at the
        // driver, which is a pin
        let mut comes: Vec<Option<f64>> = vec![None; points.len()];
        Self::tree(points)
            .into_iter()
            .map(|(from, to)| {
                let mut branch = Branch {
                    from,
                    to,
                    resistance_ohm: 0.0,
                    capacitance_ff: 0.0,
                };
                self.runs_of(
                    (points[from], points[to]),
                    &mut |layer, horizontal, at, start, end, weight| {
                        self.along(horizontal, at, start, end, |square, length| {
                            let um = weight * length / self.dbu;
                            branch.resistance_ohm += um * self.layers[layer].ohm_per_um;
                            branch.capacitance_ff +=
                                um * self.ff_per_um(layer, horizontal, square, own);
                        });
                    },
                );
                let (a, b) = (points[from], points[to]);
                // The share that leaves horizontally, and that arrives so
                let (leaves, arrives) = match (a.0 != b.0, a.1 != b.1) {
                    // No wire at all: the point is the one it joins
                    (false, false) => {
                        comes[to] = comes[from];
                        return branch;
                    }
                    (true, false) => (1.0, 1.0),
                    (false, true) => (0.0, 0.0),
                    (true, true) => {
                        branch.resistance_ohm += self.climbs.turn;
                        (0.5, 0.5)
                    }
                };
                branch.resistance_ohm += match comes[from] {
                    None => {
                        leaves * self.climbs.from_pin[0] + (1.0 - leaves) * self.climbs.from_pin[1]
                    }
                    Some(came) => {
                        (came * (1.0 - leaves) + (1.0 - came) * leaves) * self.climbs.turn
                    }
                };
                comes[to] = Some(arrives);
                branch
            })
            .collect()
    }

    fn lay_tree(&self, laid: &mut Laid, points: &[(i64, i64)]) {
        self.runs(points, |layer, horizontal, at, from, to, weight| {
            self.along(horizontal, at, from, to, |square, length| {
                *laid.entry((layer, square)).or_insert(0.0) += weight * length;
            });
        });
    }

    fn lay_wire(&self, laid: &mut Laid, wire: &LaidWire) {
        for run in wire.links.iter().flat_map(|link| &link.runs) {
            self.along(
                run.horizontal,
                run.at,
                run.from,
                run.to,
                |square, length| {
                    *laid.entry((run.layer, square)).or_insert(0.0) += run.weight * length;
                },
            );
        }
    }

    /// Whether a piece of a net's wire lies where it says: one of a
    /// drawn wire, not a stretch that is yet to be given its track, nor
    /// half of a connection that may go either way round a corner
    fn is_drawn(wire: &LaidWire, run: &Run) -> bool {
        wire.drawn && run.within.is_none() && run.weight == 1.0
    }

    /// Keep a drawn piece for what lies beside it ([`WireModel::beside`])
    fn draw(&mut self, layer: usize, horizontal: bool, piece: Piece) {
        let origin = if horizontal {
            self.origin.0
        } else {
            self.origin.1
        };
        let Some(tracks) = &mut self.tracks else {
            return;
        };
        if piece.to <= piece.from {
            return;
        }
        let first = (piece.from - origin).div_euclid(tracks.stretch);
        let last = (piece.to - 1 - origin).div_euclid(tracks.stretch);
        for stretch in first..=last {
            tracks
                .pieces
                .entry((layer, horizontal, stretch))
                .or_default()
                .push(piece);
        }
    }

    fn fill(&mut self, layer: usize, slot: usize, length: f64) {
        if let Some(tracks) = &mut self.tracks {
            tracks.fill[layer][slot] += length;
        }
    }

    /// As [`WireModel::fill`], for a net's wire
    fn fill_wire(&mut self, layer: usize, slot: usize, length: f64) {
        if let Some(tracks) = &mut self.tracks {
            tracks.fill[layer][slot] += length;
            tracks.wires[layer][slot] += length;
        }
    }

    /// Give every piece of the routed wires its track. A piece that ends
    /// on pins lies where they are. A stretch between grid cells lies
    /// where its route leaves it room: the longest first, each on the
    /// track of its grid cells that has the least metal in its way, the
    /// nearest to where it would lie alone among equals. That is the
    /// order and the choice of a router's track assignment; what two
    /// wires then still share is laid beside (see
    /// [`WireModel::laid_wires`]).
    fn take_tracks(&mut self, routed: &[Option<LaidWire>]) {
        let mut taken: Vec<Vec<usize>> = routed
            .iter()
            .map(|wire| {
                wire.iter()
                    .flat_map(|wire| &wire.links)
                    .flat_map(|link| &link.runs)
                    .map(|run| self.track(run.layer, run.at))
                    .collect()
            })
            .collect();
        // Pieces on pins, where they are
        let mut open: Vec<(i64, usize, usize, Run)> = Vec::new();
        for (net, wire) in routed.iter().enumerate() {
            let runs = wire.iter().flat_map(|w| &w.links).flat_map(|l| &l.runs);
            for (index, run) in runs.enumerate() {
                if wire.as_ref().is_some_and(|wire| Self::is_drawn(wire, run)) {
                    self.draw(run.layer, run.horizontal, self.piece_of(net, run));
                }
                // A piece across its layer's tracks lies on none
                if self.crosses(run) {
                    let (from, to) = (run.from.min(run.to), run.from.max(run.to));
                    let origin = if run.horizontal {
                        self.origin.0
                    } else {
                        self.origin.1
                    };
                    if let Some(tracks) = &mut self.tracks {
                        let first = (from - origin).div_euclid(tracks.stretch);
                        let last = (to - origin).div_euclid(tracks.stretch);
                        for stretch in first..=last {
                            tracks
                                .steps
                                .entry((run.layer, stretch))
                                .or_default()
                                .push((run.at, from, to, net));
                        }
                    }
                    continue;
                }
                if run.within.is_some() {
                    open.push(((run.to - run.from).abs(), net, index, *run));
                    continue;
                }
                let mut slots = Vec::new();
                self.on_track(run.layer, run.at, run.from, run.to, |slot, length| {
                    slots.push((slot, run.weight * length));
                });
                for (slot, length) in slots {
                    self.fill_wire(run.layer, slot, length);
                }
            }
        }
        // Stretches between grid cells: the longest first
        open.sort_by_key(|&(length, net, index, _)| (std::cmp::Reverse(length), net, index));
        for (_, net, index, run) in open {
            let (low, high) = run.within.unwrap_or((run.at, run.at));
            let wanted = self.track(run.layer, run.at) as i64;
            let (first, last) = (
                self.track(run.layer, low) as i64,
                self.track(run.layer, high) as i64,
            );
            let stretch = self.tracks.as_ref().map_or(1, |t| t.stretch) as f64;
            let stretches = self.tracks.as_ref().map_or(1, |t| t.size[run.layer].1);
            let mut along = Vec::new();
            self.on_track(run.layer, run.at, run.from, run.to, |slot, length| {
                along.push((slot % stretches, run.weight * length));
            });
            // Metal in the way on a track: what would not fit beside
            // this piece in each stretch
            let in_the_way = |track: i64| -> f64 {
                let Some(tracks) = &self.tracks else {
                    return 0.0;
                };
                along
                    .iter()
                    .map(|&(at, length)| {
                        let there = tracks.fill[run.layer][track as usize * stretches + at];
                        (there + length - stretch).max(0.0).min(length)
                    })
                    .sum()
            };
            let mut best = (in_the_way(wanted), 0, wanted);
            for track in first.min(wanted)..=last.max(wanted) {
                let candidate = (in_the_way(track), (track - wanted).abs(), track);
                if candidate.0 < best.0 - 1e-6
                    || ((candidate.0 - best.0).abs() <= 1e-6 && candidate.1 < best.1)
                {
                    best = candidate;
                }
            }
            let track = best.2 as usize;
            taken[net][index] = track;
            for (at, length) in along {
                self.fill_wire(run.layer, track * stretches + at, length);
            }
        }
        if let Some(tracks) = &mut self.tracks {
            tracks.taken = taken;
        }
        self.pair_pieces();
        self.weigh_across();
    }

    /// Wires as they are laid, as resistors and capacitors: a branch for
    /// every connection, its resistance from its layers' sheet
    /// resistance and its vias, its capacitance from what lies beside,
    /// under and over each piece (the net's own wire left out)
    pub fn laid_wires(&self, laid: &[Option<LaidWire>]) -> Vec<Option<NetWire>> {
        laid.iter()
            .enumerate()
            .map(|(net, wire)| {
                let wire = wire.as_ref()?;
                let mut own = Laid::default();
                self.lay_wire(&mut own, wire);
                let own = Footprint(own);
                // The track of each piece, and what the net itself has
                // on the tracks
                let taken: Vec<usize> = match &self.tracks {
                    Some(tracks) if tracks.taken.get(net).is_some_and(|t| !t.is_empty()) => {
                        tracks.taken[net].clone()
                    }
                    _ => wire
                        .links
                        .iter()
                        .flat_map(|link| &link.runs)
                        .map(|run| self.track(run.layer, run.at))
                        .collect(),
                };
                let mut own_tracks = Laid::default();
                let pieces = wire.links.iter().flat_map(|link| &link.runs);
                for (run, &track) in pieces.zip(&taken) {
                    if self.crosses(run) {
                        continue;
                    }
                    self.on_track(run.layer, run.at, run.from, run.to, |slot, length| {
                        let slot = track * stretches_of(self, run.layer)
                            + slot % stretches_of(self, run.layer);
                        *own_tracks.entry((run.layer, slot)).or_insert(0.0) += run.weight * length;
                    });
                }
                let mut piece = 0;
                let stretches = |layer: usize| self.tracks.as_ref().map_or(1, |t| t.size[layer].1);
                let branches = wire
                    .links
                    .iter()
                    .map(|link| {
                        let mut branch = Branch {
                            from: link.from,
                            to: link.to,
                            resistance_ohm: link.via_ohm,
                            capacitance_ff: 0.0,
                        };
                        for run in &link.runs {
                            piece += 1;
                            let um = run.weight * (run.to - run.from).abs() as f64 / self.dbu;
                            branch.resistance_ohm += um * self.layers[run.layer].ohm_per_um;
                            // A drawn piece, by the pieces that run
                            // its way beside it and on the layers
                            // over and under it, where they are
                            if self.tracks.is_some() && Self::is_drawn(wire, run) {
                                branch.capacitance_ff +=
                                    self.drawn_ff(net, run) + self.across_ff(net, run);
                                continue;
                            }
                            // Without tracks, and for a piece across
                            // them that is not drawn, by what its
                            // square of the chip holds
                            if self.tracks.is_none() || self.crosses(run) {
                                self.along(
                                    run.horizontal,
                                    run.at,
                                    run.from,
                                    run.to,
                                    |square, length| {
                                        let um = run.weight * length / self.dbu;
                                        branch.capacitance_ff += um
                                            * self.ff_per_um(
                                                run.layer,
                                                run.horizontal,
                                                square,
                                                Some(&own),
                                            );
                                    },
                                );
                                continue;
                            }
                            // Stretch by stretch of its track, with what
                            // the tracks beside it hold there
                            let layer = run.layer;
                            let mut position = run.from.min(run.to);
                            let track = taken[piece - 1] as i64;
                            self.on_track(layer, run.at, run.from, run.to, |slot, length| {
                                let stretch = slot % stretches(layer);
                                let square = if run.horizontal {
                                    self.square(position, run.at)
                                } else {
                                    self.square(run.at, position)
                                };
                                let over_steps = self.ff_per_um_over_steps(
                                    layer,
                                    track,
                                    stretch,
                                    square,
                                    (position, position + length as i64),
                                    &own_tracks,
                                );
                                position += length as i64;
                                // Other wires laid on this very track
                                // are in truth on the tracks next to it
                                let same = self.on_slot(layer, track, stretch, &own_tracks);
                                let beside = |side: i64, k: i64| {
                                    let at = track + side * k;
                                    let there = self.wire_on_slot(layer, at, stretch, &own_tracks);
                                    let pushed = if k == 1 { same / 2.0 } else { 0.0 };
                                    let own = self.own_on_slot(layer, at, stretch, &own_tracks);
                                    ((there + pushed).min(1.0), own)
                                };
                                let across = self.ff_per_um_across(
                                    layer,
                                    track,
                                    stretch,
                                    square,
                                    &own_tracks,
                                );
                                let sides =
                                    self.ff_per_um_beside(layer, run.horizontal, square, beside);
                                branch.capacitance_ff +=
                                    run.weight * length / self.dbu * (sides + across + over_steps);
                            });
                        }
                        branch
                    })
                    .collect();
                Some(NetWire {
                    ends: wire.ends.clone(),
                    joints: wire.joints,
                    branches,
                })
            })
            .collect()
    }

    /// What the tree over `points` takes up on the grid: to be left out
    /// when the wire of the same net is weighed (see
    /// [`WireModel::estimate`])
    pub fn footprint(&self, points: &[(i64, i64)]) -> Footprint {
        let mut laid = Laid::default();
        self.lay_tree(&mut laid, points);
        Footprint(laid)
    }

    /// The share of a layer's tracks in a square that hold metal, other
    /// than `own`
    fn occupancy(&self, layer: usize, square: usize, own: Option<&Footprint>) -> f64 {
        let pitch = self.layers[layer].pitch * self.dbu;
        if pitch <= 0.0 {
            return 0.0;
        }
        // Track length the square has: its area over the pitch
        let room = self.side as f64 * self.side as f64 / pitch;
        let own = own
            .and_then(|own| own.0.get(&(layer, square)))
            .copied()
            .unwrap_or(0.0);
        ((self.laid[layer][square] - own) / room).clamp(0.0, 1.0)
    }

    /// A box of metal on a layer, widened to the whole of every track it
    /// touches: the strips a pitch wide about the tracks' centre lines
    fn whole_tracks(&self, layer: usize, (x0, y0, x1, y1): Box) -> Box {
        let this = &self.layers[layer];
        let step = this.track_step;
        if step <= 0 {
            return (x0, y0, x1, y1);
        }
        let edge = this.track_start - step / 2;
        let down = |v: i64| edge + (v - edge).div_euclid(step) * step;
        let up = |v: i64| {
            edge + ((v - edge).div_euclid(step) + i64::from((v - edge).rem_euclid(step) != 0))
                * step
        };
        if this.horizontal {
            (x0, down(y0), x1, up(y1))
        } else {
            (down(x0), y0, up(x1), y1)
        }
    }

    /// How wide a strip a wire on a layer keeps from a wire that crosses
    /// it on another layer, in database units. A wire along its layer's
    /// tracks keeps the whole of its track, a pitch wide: that is how
    /// extraction counts it (in cells of the layer's pitch, taken
    /// whenever metal touches them), and the field of the crossing wire
    /// does end on it over more than its width. A piece across the
    /// tracks keeps its own width.
    fn kept_across(&self, layer: usize, horizontal: bool) -> f64 {
        let this = &self.layers[layer];
        let wide = if horizontal == this.horizontal && this.pitch > this.width {
            this.pitch
        } else {
            this.width
        };
        wide * self.dbu
    }

    /// How much of a wire that runs one way (`horizontal` or not),
    /// anywhere in a square, has a layer's metal under or over it: the
    /// share of the square's area that the power grid keeps on the layer
    /// and that the nets' wires running the other way keep (see
    /// [`WireModel::kept_across`]).
    ///
    /// That is cover as the extractor the rules are written for counts
    /// it, and the tables are its own. A wire that runs the same way is
    /// no cover: it is beside this one or it is not, and
    /// [`WireModel::ff_per_um_across`] and
    /// [`WireModel::ff_per_um_over_steps`] weigh it. The cells' own metal
    /// is none either: the extractor is given the wires and never sees
    /// inside a cell.
    fn covered(&self, layer: usize, square: usize, horizontal: bool) -> f64 {
        let wires = &self.crossed[usize::from(horizontal)];
        let metal = self.area[layer][square] + wires[layer][square];
        (metal / (self.side as f64 * self.side as f64)).clamp(0.0, 1.0)
    }

    /// Capacitance per micron of a wire on a layer in a square, in
    /// femtofarads
    fn ff_per_um(
        &self,
        layer: usize,
        horizontal: bool,
        square: usize,
        own: Option<&Footprint>,
    ) -> f64 {
        let beside = self.occupancy(layer, square, own);
        self.ff_per_um_beside(layer, horizontal, square, |_, _| (beside, 0.0))
    }

    /// As [`WireModel::ff_per_um`], with the chance that the track `k`
    /// tracks to one side (-1) or the other (1) holds metal given by
    /// `beside`: another net's (or a cell's, or the power grid's) first,
    /// then the wire's own net's.
    ///
    /// A piece of the wire's own net beside it is no neighbour to charge:
    /// the two are at one voltage. It is still metal: the field of that
    /// side that would have ended further off ends on it, and what is
    /// left goes down and up as it does beside any neighbour that near.
    /// So that side weighs the table's figure to everything but the
    /// neighbour, less what the neighbour takes of it ([`OWN_SHARE`]).
    fn ff_per_um_beside(
        &self,
        layer: usize,
        horizontal: bool,
        square: usize,
        beside: impl Fn(i64, i64) -> (f64, f64),
    ) -> f64 {
        let this = &self.layers[layer];
        // The nearest neighbour on one side: k tracks away when the k-1
        // nearer tracks are free and that one is not
        self.ff_per_um_sides(layer, horizontal, square, |table, own_share, way| {
            let mut side = 0.0;
            let mut free = 1.0;
            let mut k = 1;
            loop {
                let distance = k as f64 * this.pitch - this.width;
                if distance >= table.reach() || free < 1e-9 {
                    break;
                }
                let (others, own) = beside(way, k);
                let others = others.clamp(0.0, 1.0);
                let own = own.clamp(0.0, 1.0 - others);
                let distance = distance.max(0.0);
                side += free
                    * (others * table.side(distance) + own * own_share * table.fringe(distance));
                free *= 1.0 - others - own;
                k += 1;
            }
            side + free * table.alone()
        })
    }

    /// Capacitance per micron of a wire on a layer in a square, in
    /// femtofarads: for each of what it can have under and over it there
    /// (by [`WireModel::covered`]) the rules' table, and from `side` what
    /// one side of the wire (-1 or 1) weighs by that table. `side` is
    /// also given the share that a neighbour of the wire's own net
    /// leaves of the table's figure (see [`WireModel::ff_per_um_beside`]).
    fn ff_per_um_sides(
        &self,
        layer: usize,
        horizontal: bool,
        square: usize,
        side: impl Fn(&RuleTable, f64, i64) -> f64,
    ) -> f64 {
        let Some(rules) = self.rules else {
            return self.layers[layer].alone_ff_per_um;
        };
        let this = &self.layers[layer];
        let below = layer.checked_sub(1);
        let above = (layer + 1 < self.layers.len()).then_some(layer + 1);
        let cover = |other: Option<usize>| {
            other.map_or(0.0, |other| self.covered(other, square, horizontal))
        };
        let (covered_below, covered_above) = (cover(below), cover(above));

        let mut total = 0.0;
        for (under, share_under) in [(None, 1.0 - covered_below), (below, covered_below)] {
            for (over, share_over) in [(None, 1.0 - covered_above), (above, covered_above)] {
                let share = share_under * share_over;
                if share <= 0.0 {
                    continue;
                }
                let key = |l: Option<usize>| l.map_or(0, |l| l + 1);
                let Some(table) = rules.table(layer, key(under), key(over)) else {
                    total += share * this.alone_ff_per_um;
                    continue;
                };
                for way in [-1, 1] {
                    total += share * side(table, OWN_SHARE, way);
                }
            }
        }
        total
    }

    /// How much of a stretch of a track holds wire other than `own`: a
    /// net's or the power grid's, not a cell's metal, which the
    /// extractor the rules are written for never sees. Nothing beyond
    /// the layer's tracks; more than one where several wires are laid
    /// on the one track.
    fn on_slot(&self, layer: usize, track: i64, stretch: usize, own: &Laid) -> f64 {
        let Some(tracks) = &self.tracks else {
            return 0.0;
        };
        let (count, stretches) = tracks.size[layer];
        if track < 0 || track >= count as i64 {
            return 0.0;
        }
        let slot = track as usize * stretches + stretch;
        let own = own.get(&(layer, slot)).copied().unwrap_or(0.0);
        ((tracks.wires[layer][slot] - own) / tracks.stretch as f64).max(0.0)
    }

    /// As [`WireModel::on_slot`], up to all of the stretch
    fn wire_on_slot(&self, layer: usize, track: i64, stretch: usize, own: &Laid) -> f64 {
        self.on_slot(layer, track, stretch, own).min(1.0)
    }

    /// How much of a stretch of a track the power grid holds, up to all
    /// of it, how wide its metal there is (microns) and where its
    /// middle lies across the tracks
    fn grid_on_slot(&self, layer: usize, track: i64, stretch: usize) -> (f64, f64, i64) {
        let this = &self.layers[layer];
        let centre = this.track_start + track * this.track_step;
        let Some(tracks) = &self.tracks else {
            return (0.0, this.width, centre);
        };
        let (count, stretches) = tracks.size[layer];
        if track < 0 || track >= count as i64 {
            return (0.0, this.width, centre);
        }
        let slot = track as usize * stretches + stretch;
        let (width, at) = tracks
            .grid_width
            .get(&(layer, slot))
            .copied()
            .unwrap_or((this.width, centre));
        (
            (tracks.grid[layer][slot] / tracks.stretch as f64).clamp(0.0, 1.0),
            width,
            at,
        )
    }

    /// As [`WireModel::wire_on_slot`], of the nets' wires alone
    fn net_on_slot(&self, layer: usize, track: i64, stretch: usize, own: &Laid) -> f64 {
        let Some(tracks) = &self.tracks else {
            return 0.0;
        };
        let (count, stretches) = tracks.size[layer];
        if track < 0 || track >= count as i64 {
            return 0.0;
        }
        let slot = track as usize * stretches + stretch;
        let own = own.get(&(layer, slot)).copied().unwrap_or(0.0);
        let nets = tracks.wires[layer][slot] - tracks.grid[layer][slot] - own;
        (nets / tracks.stretch as f64).clamp(0.0, 1.0)
    }

    /// Capacitance per micron that a wire on a track gets from wires
    /// that run the same way on other layers, in femtofarads: the term
    /// the rules tabulate as diagonal coupling (`DIAGUNDER`), which
    /// [`WireModel::ff_per_um_beside`] leaves out.
    ///
    /// As the extractor the rules are written for applies them: a wire
    /// is paired with one wire on each layer up to [`LAYERS_ACROSS`]
    /// above it, the first met going outward track by track from the
    /// one over it, up to [`TRACKS_ACROSS`] tracks of that layer to
    /// either side. The size is the table's value at the sideways
    /// distance between the two wires' edges. Metal crossing on a layer
    /// between the two screens them from each other, for the share of
    /// the length the crossing layer's tracks are taken.
    ///
    /// It is the upper wire that weighs more for it, by every wire
    /// below that meets it first. The lower wire does not: the field
    /// that ends on the wire above is field its own tables already
    /// count, as ending on whatever lies around it. With little else
    /// near it, the upper wire has no such field to give up.
    ///
    /// The extractor measures from the nets' wires, each with the wire
    /// next to it on its upper side, and from what is left of a wire
    /// that has none there or none on its lower side. Two things follow
    /// that are its doing rather than the rules'. A wire with nothing
    /// within [`WIRE_ALONE`] tracks of its lower side is measured twice
    /// and counts twice. And the power grid's rails and straps, which
    /// are only ever what a net's wire has beside it, count where they
    /// are that: for the length a net's wire is the next thing on their
    /// upper side, within the same reach, and not at all without one.
    fn ff_per_um_across(
        &self,
        layer: usize,
        track: i64,
        stretch: usize,
        square: usize,
        own: &Laid,
    ) -> f64 {
        let (Some(rules), Some(_)) = (self.rules, &self.tracks) else {
            return 0.0;
        };
        let this = &self.layers[layer];
        if this.track_step <= 0 {
            return 0.0;
        }
        let at = this.track_start + track * this.track_step;
        let centre = |layer: &WireLayer, track: i64| layer.track_start + track * layer.track_step;
        let nearest = |layer: &WireLayer, at: i64| {
            ((at - layer.track_start) as f64 / layer.track_step as f64).round() as i64
        };
        // The tracks of a layer over a place, the nearest first
        let outward = |layer: &WireLayer, at: i64| {
            let middle = nearest(layer, at);
            let mut tracks: Vec<i64> = (middle - TRACKS_ACROSS..=middle + TRACKS_ACROSS).collect();
            tracks.sort_by_key(|&k| ((centre(layer, k) - at).abs(), k));
            tracks
        };
        let mut total = 0.0;
        let low = layer.saturating_sub(LAYERS_ACROSS);
        for other in low..layer {
            let that = &self.layers[other];
            if that.horizontal != this.horizontal || that.track_step <= 0 {
                continue;
            }
            // Crossing metal between the two
            let open: f64 = (other + 1..layer)
                .filter(|&between| self.layers[between].horizontal != this.horizontal)
                .map(|between| 1.0 - self.occupancy(between, square, None))
                .product();
            if open <= 0.0 {
                continue;
            }
            let gap = |a: i64, b: i64, wide: f64| {
                ((a - b).abs() as f64 / self.dbu - (this.width + wide) / 2.0).max(0.0)
            };
            let none = Laid::default();
            // Every wire below that meets this one first
            let mut term = 0.0;
            let reach = (TRACKS_ACROSS + 1) * this.track_step;
            for j in nearest(that, at - reach)..=nearest(that, at + reach) {
                let below = centre(that, j);
                let net = self.net_on_slot(other, j, stretch, own);
                // A net's wire with nothing on its layer within reach
                // on its lower side counts twice (see
                // [`WireModel::ff_per_um_over_steps`])
                let lone: f64 = (1..=WIRE_ALONE)
                    .map(|k| 1.0 - self.wire_on_slot(other, j - k, stretch, &none))
                    .product();
                // A rail or strap counts where the nearest wire on its
                // upper side, within the same reach, is a net's
                let (rail, rail_width, rail_at) = self.grid_on_slot(other, j, stretch);
                let mut beside = 0.0;
                if rail > 0.0 {
                    let mut free = 1.0;
                    for k in 1..=WIRE_ALONE {
                        let wire = self.wire_on_slot(other, j + k, stretch, &none);
                        let (grid, _, _) = self.grid_on_slot(other, j + k, stretch);
                        let grid = grid.min(wire);
                        beside += free * (wire - grid);
                        free *= 1.0 - wire;
                    }
                }
                let wire = net * (1.0 + lone);
                let rail = rail * beside;
                if wire + rail <= 0.0 {
                    continue;
                }
                let mut free = 1.0;
                let mut met = false;
                for k in outward(this, below) {
                    if k == track {
                        met = true;
                        break;
                    }
                    free *= 1.0 - self.wire_on_slot(layer, k, stretch, own);
                }
                if met {
                    term += wire * free * rules.diagonal(other, layer, gap(below, at, that.width));
                    term +=
                        rail * free * rules.diagonal(other, layer, gap(rail_at, at, rail_width));
                }
            }
            total += open * term;
        }
        total
    }

    /// Capacitance per micron that a stretch of a wire on a track, from
    /// `span.0` to `span.1` along it, gets from the steps under it: the
    /// pieces on the layers below that run across their own tracks, and
    /// so the same way as this wire. A detailed router draws one wherever
    /// a wire changes track, and on the layer under this one they are the
    /// only wires that run its way.
    ///
    /// The same term of the rules as in [`WireModel::ff_per_um_across`]
    /// (`DIAGUNDER`), on the same terms: the wire above weighs more for
    /// it and the step does not, a step counts for the first wire met
    /// going outward from the track over it, and metal crossing between
    /// the two (this layer's own crossing pieces too) screens them. The
    /// net's own steps count as any other's: their field ends on this
    /// wire all the same.
    ///
    /// A step with no other step of its layer within [`STEP_ALONE`]
    /// pitches to its lower side counts twice. That is the extractor's
    /// doing rather than the rules': it takes such a wire's two sides
    /// one after the other and books the wire above for each.
    fn ff_per_um_over_steps(
        &self,
        layer: usize,
        track: i64,
        stretch: usize,
        square: usize,
        span: (i64, i64),
        own: &Laid,
    ) -> f64 {
        let (Some(rules), Some(tracks)) = (self.rules, &self.tracks) else {
            return 0.0;
        };
        let this = &self.layers[layer];
        if this.track_step <= 0 || span.1 <= span.0 {
            return 0.0;
        }
        let at = this.track_start + track * this.track_step;
        let centre = |k: i64| this.track_start + k * this.track_step;
        let mut total = 0.0;
        let low = layer.saturating_sub(LAYERS_ACROSS);
        for other in low..layer {
            let that = &self.layers[other];
            if that.horizontal == this.horizontal {
                continue;
            }
            let Some(steps) = tracks.steps.get(&(other, stretch as i64)) else {
                continue;
            };
            // Crossing metal over the step, up to this layer
            let open: f64 = (other + 1..=layer)
                .map(|between| 1.0 - self.covered(between, square, this.horizontal))
                .product();
            if open <= 0.0 {
                continue;
            }
            let alone = (STEP_ALONE * that.pitch * self.dbu).round() as i64;
            for &(across, from, to, _) in steps {
                let (start, end) = (from.max(span.0), to.min(span.1));
                if end <= start {
                    continue;
                }
                // The first wire met from the track over the step
                let middle =
                    ((across - this.track_start) as f64 / this.track_step as f64).round() as i64;
                let mut outward: Vec<i64> =
                    (middle - TRACKS_ACROSS..=middle + TRACKS_ACROSS).collect();
                outward.sort_by_key(|&k| ((centre(k) - across).abs(), k));
                let mut free = 1.0;
                let mut met = false;
                for k in outward {
                    if k == track {
                        met = true;
                        break;
                    }
                    free *= 1.0 - self.wire_on_slot(layer, k, stretch, own);
                }
                if !met {
                    continue;
                }
                let beside = steps.iter().any(|&(other_at, a, b, _)| {
                    other_at < across && across - other_at <= alone && a < end && b > start
                });
                let times = if beside { 1.0 } else { 2.0 };
                let gap = ((across - at).abs() as f64 / self.dbu - (this.width + that.width) / 2.0)
                    .max(0.0);
                total +=
                    times * open * free * (end - start) as f64 * rules.diagonal(other, layer, gap);
            }
        }
        total / (span.1 - span.0) as f64
    }

    /// The wire of a tree over `points`. `own` is what the same net
    /// already takes up on the grid, which is no neighbour of its own
    /// wire.
    pub fn estimate(&self, points: &[(i64, i64)], own: Option<&Footprint>) -> WireEstimate {
        let mut estimate = WireEstimate::default();
        self.runs(points, |layer, horizontal, at, from, to, weight| {
            self.along(horizontal, at, from, to, |square, length| {
                let um = weight * length / self.dbu;
                if horizontal {
                    estimate.horizontal_um += um;
                } else {
                    estimate.vertical_um += um;
                }
                estimate.capacitance_ff += um * self.ff_per_um(layer, horizontal, square, own);
            });
        });
        estimate
    }

    /// The share of occupied tracks on the two layers wires run on, over
    /// the grid squares in the rows' box: horizontal, vertical
    pub fn mean_occupancy(&self) -> (f64, f64) {
        let (x0, y0, x1, y1) = self.core;
        let mut inside: Vec<usize> = Vec::new();
        for row in 0..self.rows {
            for column in 0..self.columns {
                let x = self.origin.0 + column as i64 * self.side + self.side / 2;
                let y = self.origin.1 + row as i64 * self.side + self.side / 2;
                if x >= x0 && x < x1 && y >= y0 && y < y1 {
                    inside.push(row * self.columns + column);
                }
            }
        }
        if inside.is_empty() {
            inside = (0..self.columns * self.rows).collect();
        }
        let mean = |layer: usize| {
            inside
                .iter()
                .map(|&square| self.occupancy(layer, square, None))
                .sum::<f64>()
                / inside.len() as f64
        };
        (mean(self.horizontal), mean(self.vertical))
    }
}

/// What one net's tree takes up on a [`WireModel`]'s grid
#[derive(Debug, Clone, Default)]
pub struct Footprint(Laid);

/// The metal a placed design has before any net is routed, as layer
/// names and boxes: the power rails the length of every row, the power
/// grid above them where one is laid (straps and the pads of its vias),
/// and every cell's own pins and obstructions where the cell is placed
pub(super) fn fixed_metal<'l>(design: &Design, lef: &'l Lef) -> Vec<Rail<'l>> {
    let mut metal = power_metal(design, lef);
    metal.extend(cell_metal(design, lef));
    metal
}

/// The metal of the pad ring's cells, placed: every pin and obstruction
/// of the pads, corners and fillers on the routing layers
pub(super) fn ring_metal<'l>(design: &Design, lef: &'l Lef) -> Vec<Rail<'l>> {
    let mut metal = Vec::new();
    let Some(ring) = &design.ring else {
        return metal;
    };
    for c in &ring.cells {
        let Some(cell) = lef.macros.get(&c.cell) else {
            continue;
        };
        for (layer, rect) in cell.metal() {
            let Some(layer) = lef.layers.iter().find(|l| l.name == *layer) else {
                continue;
            };
            let lies = c.placed((
                design.to_dbu(rect.x0),
                design.to_dbu(rect.y0),
                design.to_dbu(rect.x1),
                design.to_dbu(rect.y1),
            ));
            metal.push((layer.name.as_str(), lies));
        }
    }
    metal
}

/// The wires of the power grid: the rows' rails and the straps and via
/// pads over them
pub(super) fn power_metal<'l>(design: &Design, lef: &'l Lef) -> Vec<Rail<'l>> {
    grid_metal(design, lef)
        .into_iter()
        .map(|(layer, shape, _)| (layer, shape))
        .collect()
}

/// The metal of the power grid, each piece with whether it is a wire of
/// it (a rail or a strap) and not the pad of a via between two of them.
/// The pads are metal to keep off, but an extractor sees the wires only.
fn grid_metal<'l>(design: &Design, lef: &'l Lef) -> Vec<(&'l str, Box, bool)> {
    let mut metal: Vec<(&str, Box, bool)> = WireModel::rails(design, lef)
        .into_iter()
        .map(|(layer, shape)| (layer, shape, true))
        .collect();
    if let Some(grid) = &design.power {
        let wires = grid.wires.len();
        for (index, (layer, shape, rail)) in grid.metal().enumerate() {
            // The rails are there already, once each
            if rail {
                continue;
            }
            if let Some(layer) = lef.layers.iter().find(|l| l.name == layer) {
                metal.push((layer.name.as_str(), shape, index < wires));
            }
        }
    }
    metal
}

/// The metal cells have of their own, placed: pins and obstructions (not
/// the power pins that are pieces of the rows' rails)
fn cell_metal<'l>(design: &Design, lef: &'l Lef) -> Vec<Rail<'l>> {
    let mut metal = ring_metal(design, lef);
    for c in &design.components {
        let Some(cell) = lef.macros.get(&c.cell) else {
            continue;
        };
        let power_rails = cell
            .pins
            .values()
            .filter(|pin| is_rail(pin, cell))
            .flat_map(|pin| pin.shapes.iter());
        let rest = cell
            .pins
            .values()
            .filter(|pin| !is_rail(pin, cell))
            .flat_map(|pin| pin.shapes.iter())
            .chain(&cell.obstructions);
        // A cell outside the rows (none today) keeps its own rails
        let in_a_row = design.rows.iter().any(|row| row.y == c.y);
        let shapes: Vec<&(String, Rect)> = if in_a_row {
            rest.collect()
        } else {
            rest.chain(power_rails).collect()
        };
        for (layer, rect) in shapes {
            let lies = c.placed((
                design.to_dbu(rect.x0),
                design.to_dbu(rect.y0),
                design.to_dbu(rect.x1),
                design.to_dbu(rect.y1),
            ));
            metal.push((layer.as_str(), lies));
        }
    }
    metal
}

/// Whether a cell's pin is a piece of a power rail: a power or ground
/// pin with a shape from one side of the cell to the other
fn is_rail(pin: &MacroPin, cell: &Macro) -> bool {
    matches!(pin.pin_use, PinUse::Power | PinUse::Ground)
        && pin
            .shapes
            .iter()
            .any(|(_, rect)| rect.x0 <= 0.0 && rect.x1 >= cell.width)
}

#[cfg(test)]
mod tests {
    use super::super::tests::{demo_lef, mesh, with_taps};
    use super::super::{place, FloorplanOptions};
    use super::*;

    const RULES: &str = include_str!("../../../../tests/fixtures/pdk/demo_sc.rules");

    fn rules() -> ExtractionRules {
        ExtractionRules::read_text(RULES, "demo_sc.rules").expect("the fixture reads")
    }

    fn close(a: f64, b: f64) -> bool {
        (a - b).abs() <= 1e-9 * a.abs().max(b.abs()).max(1.0)
    }

    #[test]
    fn the_rules_reader_keeps_the_capacitance_tables() {
        let rules = rules();
        assert_eq!(rules.layer_count(), 4);
        // The lowest layer lies over the substrate or under any other
        let mut li1: Vec<_> = rules.layers[0].tables.keys().copied().collect();
        li1.sort();
        assert_eq!(li1, [(0, 0), (0, 2), (0, 3), (0, 4)]);
        // A middle layer also between two
        let mut met1: Vec<_> = rules.layers[1].tables.keys().copied().collect();
        met1.sort();
        assert_eq!(met1, [(0, 0), (0, 3), (0, 4), (1, 0), (1, 3), (1, 4)]);
        // The top layer has nothing over it; resistance tables are not
        // kept
        let mut met3: Vec<_> = rules.layers[3].tables.keys().copied().collect();
        met3.sort();
        assert_eq!(met3, [(0, 0), (1, 0), (2, 0), (3, 0)]);

        // Diagonal tables are kept by the pair of layers: between rows
        // in proportion, the last row's value from there on, and
        // nothing for a pair the rules do not tabulate
        assert!(close(rules.diagonal(1, 3, 0.0), 0.020));
        assert!(close(rules.diagonal(1, 3, 0.17), 0.018));
        assert!(close(rules.diagonal(1, 3, 0.68), 0.013));
        assert!(close(rules.diagonal(1, 3, 5.0), 0.010));
        assert!(close(rules.diagonal(1, 2, 0.0), 0.030));
        assert_eq!(rules.diagonal(0, 2, 0.0), 0.0);
        assert_eq!(rules.diagonal(3, 5, 0.0), 0.0);

        // Picofarads become femtofarads; rows are a side of the wire
        let table = rules.table(0, 0, 0).unwrap();
        assert_eq!(table.rows.len(), 7);
        assert_eq!(
            table.rows[0],
            RuleRow {
                distance: 0.17,
                coupling: 1e3 * 7.04e-05,
                fringe: 1e3 * 1.32e-05,
            }
        );
        assert!(close(table.side(0.17), 0.0704 + 0.0132));
        // nearer than the first row is the first row
        assert!(close(table.side(0.05), table.side(0.17)));
        // between rows, in proportion
        let between = (table.side(0.17) + table.side(0.34)) / 2.0;
        assert!(close(table.side(0.255), between));
        // from the last row on the wire is alone
        assert_eq!(table.reach(), 2.04);
        assert!(close(table.alone(), 0.0396));
        assert!(close(table.side(2.04), 0.0396));
        assert!(close(table.side(50.0), 0.0396));

        // A surrounding the rules do not tabulate falls back: the same
        // layer under with nothing over, then the wire over the substrate
        assert_eq!(rules.table(3, 2, 9), rules.table(3, 2, 0));
        assert_eq!(rules.table(0, 7, 9), rules.table(0, 0, 0));
        assert!(rules.table(4, 0, 0).is_none());
    }

    #[test]
    fn the_rules_reader_says_what_is_wrong_with_a_file() {
        let error = |text: &str| {
            ExtractionRules::read_text(text, "bad.rules")
                .unwrap_err()
                .to_string()
        };
        assert!(
            error("VERSION 5.7 ;\nLAYER met1\nEND met1\n").contains("holds no capacitance tables")
        );
        let falling =
            "Metal 1 OVER 0\nDIST count 2 width 0.1\n0.4 1e-5 1e-5 0\n0.2 1e-5 1e-5 0\nEND DIST\n";
        assert_eq!(
            error(falling),
            "bad.rules:4: the rows of a table must rise in distance"
        );
        let text = "Metal 1 OVER 0\nDIST count 1 width 0.1\n0.4 x 1e-5 0\nEND DIST\n";
        assert_eq!(error(text), "bad.rules:3: `x` is not a number");
        let text = "Metal 0 OVER 0\nDIST count 1 width 0.1\n";
        assert_eq!(error(text), "bad.rules:2: layers are numbered from 1");
        let text = "Metal 1 OVER 0\nDIST count 0 width 0.1\nEND DIST\n";
        assert_eq!(error(text), "bad.rules:3: a table with no rows");
        let text = "LayerCount 1\nMetal 2 OVER 0\nDIST count 1 width 0.1\n0.1 0 1e-5 0\nEND DIST\n";
        assert!(error(text).contains("declares 1 layers and has tables for layer 2"));

        // Only the first process corner is read
        let one =
            "DensityModel 0\nMetal 1 OVER 0\nDIST count 1 width 0.1\n0.1 0 1e-5 0\nEND DIST\n";
        let two = format!(
            "{one}DensityModel 1\nMetal 1 OVER 0\nDIST count 1 width 0.1\n0.1 0 9e-5 0\nEND DIST\n"
        );
        let read = ExtractionRules::read_text(&two, "two.rules").unwrap();
        assert_eq!(read, ExtractionRules::read_text(one, "one.rules").unwrap());

        // Rules of another process are refused
        let lef = demo_lef();
        let (design, _) = place(&mesh(4), &lef, &with_taps()).unwrap();
        let terminals = Terminals::of(&design, &lef);
        let error = WireModel::new(&design, &lef, &terminals, Some(&read))
            .unwrap_err()
            .to_string();
        assert!(
            error.contains("describe 1 routing layers and the LEF files 4"),
            "{error}"
        );
    }

    #[test]
    fn wires_run_on_the_layers_above_the_cells_pins() {
        let lef = demo_lef();
        // The demo cells' signal pins are on li1: wires take met1 and met2
        let layers = lef.route_layers(["demo_sc__nand2_1", "demo_sc__dfxtp_1"]);
        assert_eq!(layers, Some((1, 2)));
        assert_eq!(lef.layers[1].name, "met1");
        assert_eq!(lef.layers[2].name, "met2");
        // Power pins on met1 do not make met1 the cells' own layer
        assert!(lef.macros["demo_sc__nand2_1"]
            .pins
            .values()
            .any(|pin| pin.shapes.iter().any(|(layer, _)| layer == "met1")));
        // With no cells at all, the lowest layers
        assert_eq!(lef.route_layers([]), Some((1, 0)));
    }

    #[test]
    fn a_wire_alone_weighs_what_the_lef_says() {
        let lef = demo_lef();
        let (design, _) = place(&mesh(8), &lef, &with_taps()).unwrap();
        let terminals = Terminals::of(&design, &lef);
        let model = WireModel::new(&design, &lef, &terminals, None).unwrap();
        assert!(!model.has_rules());
        assert_eq!(model.route_layers(), ("met1", "met2"));

        let (met1, met2) = (&lef.layers[1], &lef.layers[2]);
        // A straight run is on one layer
        let wire = model.estimate(&[(10_000, 20_000), (25_000, 20_000)], None);
        assert!(close(wire.horizontal_um, 15.0) && wire.vertical_um == 0.0);
        assert!(close(wire.capacitance_ff, 15.0 * met1.wire_ff_per_um()));
        let wire = model.estimate(&[(10_000, 20_000), (10_000, 14_000)], None);
        assert!(wire.horizontal_um == 0.0 && close(wire.vertical_um, 6.0));
        assert!(close(wire.capacitance_ff, 6.0 * met2.wire_ff_per_um()));
        // A tree: each connection one run each way, the nearest joined
        // first (the spanning tree of these three is 15 + 9 microns)
        let points = [(10_000, 20_000), (25_000, 20_000), (25_000, 29_000)];
        let wire = model.estimate(&points, None);
        assert!(close(wire.length_um(), 24.0));
        let bent = model.estimate(&[(10_000, 20_000), (22_000, 25_000)], None);
        assert!(close(bent.horizontal_um, 12.0) && close(bent.vertical_um, 5.0));
        assert!(close(
            bent.capacitance_ff,
            12.0 * met1.wire_ff_per_um() + 5.0 * met2.wire_ff_per_um()
        ));
        // One point, or none, is no wire
        assert_eq!(model.estimate(&[(5, 5)], None), WireEstimate::default());
        assert_eq!(model.estimate(&[], None), WireEstimate::default());
    }

    #[test]
    fn a_wire_not_routed_yet_goes_through_the_vias_a_routed_one_would() {
        let lef = demo_lef();
        let (design, _) = place(&mesh(8), &lef, &with_taps()).unwrap();
        let terminals = Terminals::of(&design, &lef);
        let model = WireModel::new(&design, &lef, &terminals, None).unwrap();
        // Pins on li1, horizontal wires on met1 and vertical ones on met2
        let (li1, met1, met2) = (&lef.layers[0], &lef.layers[1], &lef.layers[2]);
        let cut =
            |layer: &crate::asic::lef::Layer| layer.cut_above.as_ref().unwrap().resistance_ohm;
        let (mcon, via) = (cut(li1), cut(met1));
        assert!(mcon > 0.0 && via > 0.0);
        let along =
            |layer: &crate::asic::lef::Layer, um: f64| um * layer.sheet_resistance / layer.width;
        // Straight along the rows: up from the driver's pin to met1
        let straight = model.branches(&[(10_000, 20_000), (25_000, 20_000)], None);
        assert!(close(straight[0].resistance_ohm, mcon + along(met1, 15.0)));
        // Straight up the rows: up to met2
        let up = model.branches(&[(10_000, 20_000), (10_000, 14_000)], None);
        assert!(close(up[0].resistance_ohm, mcon + via + along(met2, 6.0)));
        // Round a corner: either L, half each; up to met1 or to met2,
        // and between the two at the corner
        let bent = model.branches(&[(10_000, 20_000), (22_000, 25_000)], None);
        assert!(close(
            bent[0].resistance_ohm,
            mcon + 0.5 * via + via + along(met1, 12.0) + along(met2, 5.0)
        ));
        // A tree: along the rows and then up them is a change of layer
        // where the second connection leaves the first; on along the
        // rows is none; round a corner after a straight one is half a
        // change, and its own corner
        let points = [
            (10_000, 20_000),
            (25_000, 20_000),
            (25_000, 29_000),
            (25_000, 41_000),
            (40_000, 50_000),
        ];
        let tree = model.branches(&points, None);
        let ohms: Vec<f64> = tree.iter().map(|branch| branch.resistance_ohm).collect();
        assert_eq!(
            tree.iter().map(|b| (b.from, b.to)).collect::<Vec<_>>(),
            [(0, 1), (1, 2), (2, 3), (3, 4)]
        );
        assert!(close(ohms[0], mcon + along(met1, 15.0)));
        assert!(close(ohms[1], via + along(met2, 9.0)));
        assert!(close(ohms[2], along(met2, 12.0)));
        assert!(close(
            ohms[3],
            0.5 * via + via + along(met1, 15.0) + along(met2, 9.0)
        ));
        // A point on the one it joins has no wire, and what goes on
        // from it leaves as from the one below
        let twice = model.branches(
            &[(10_000, 20_000), (10_000, 20_000), (10_000, 14_000)],
            None,
        );
        assert_eq!(twice[0].resistance_ohm, 0.0);
        assert!(close(
            twice[1].resistance_ohm,
            mcon + via + along(met2, 6.0)
        ));
    }

    /// One side of a wire among neighbours that each hold metal with a
    /// chance: the sum the model is meant to compute, written out
    fn expected_side(table: &RuleTable, pitch: f64, width: f64, chance: f64) -> f64 {
        let mut side = 0.0;
        let mut free = 1.0;
        for k in 1..100 {
            let distance = k as f64 * pitch - width;
            if distance >= table.reach() {
                break;
            }
            side += free * chance * table.side(distance);
            free *= 1.0 - chance;
        }
        side + free * table.alone()
    }

    #[test]
    fn a_wire_among_neighbours_weighs_what_the_rules_say() {
        let lef = demo_lef();
        let rules = rules();
        let (design, _) = place(&mesh(12), &lef, &with_taps()).unwrap();
        let terminals = Terminals::of(&design, &lef);
        let model = WireModel::new(&design, &lef, &terminals, Some(&rules)).unwrap();
        assert!(model.has_rules());

        // A short horizontal run inside one grid square in the core
        let (x0, y0, x1, y1) = design.core();
        let (x, y) = ((x0 + x1) / 2, (y0 + y1) / 2);
        let square = model.square(x, y);
        let length = 2_000;
        assert_eq!(model.square(x + length, y), square, "pick another spot");
        let wire = model.estimate(&[(x, y), (x + length, y)], None);

        // By hand: met1 with met2 over it where met2's wires cross it,
        // each side among neighbours a pitch apart. The cells' own li1
        // under it is no cover, though it fills its tracks.
        let met1 = &lef.layers[1];
        let beside = model.occupancy(1, square, None);
        let below = model.covered(0, square, true);
        let above = model.covered(2, square, true);
        assert!(beside > 0.05 && beside < 1.0, "{beside}");
        assert!(model.occupancy(0, square, None) > 0.0);
        assert!(below == 0.0 && above > 0.0, "{below} {above}");
        // (a wire that ran the other way would have the rails under it,
        // and nothing of met2's wires over it: they run its way)
        assert_eq!(model.covered(2, square, false), 0.0);
        let side = |under, over| {
            expected_side(
                rules.table(1, under, over).unwrap(),
                met1.pitch.1,
                met1.width,
                beside,
            )
        };
        let per_um = 2.0
            * ((1.0 - below) * (1.0 - above) * side(0, 0)
                + below * (1.0 - above) * side(1, 0)
                + (1.0 - below) * above * side(0, 3)
                + below * above * side(1, 3));
        assert!(
            close(wire.capacitance_ff, 2.0 * per_um),
            "{} against {}",
            wire.capacitance_ff,
            2.0 * per_um
        );
        // More than the wire alone over the substrate, less than one
        // with a neighbour on the next track on both sides everywhere
        let table = rules.table(1, 0, 0).unwrap();
        assert!(per_um > 2.0 * table.alone());
        assert!(per_um < 2.0 * table.side(met1.pitch.1 - met1.width) * 1.5);

        // A net is no neighbour of itself: with its own wire left out the
        // tracks beside it are emptier and it weighs less
        let net = (0..design.nets.len())
            .max_by_key(|&n| terminals.net_hpwl(&design, n))
            .unwrap();
        let points: Vec<(i64, i64)> = terminals.nets[net]
            .iter()
            .map(|t| terminals.position(&design, t))
            .collect();
        let own = model.footprint(&points);
        let with_itself = model.estimate(&points, None);
        let without = model.estimate(&points, Some(&own));
        assert!(close(with_itself.length_um(), without.length_um()));
        assert!(without.capacitance_ff < with_itself.capacitance_ff);
        assert!(without.capacitance_ff > 0.0);
    }

    #[test]
    fn fuller_tracks_mean_nearer_neighbours_and_heavier_wires() {
        let lef = demo_lef();
        let rules = rules();
        let per_um = |utilization: f64| {
            let options = FloorplanOptions {
                utilization,
                ..with_taps()
            };
            let (design, _) = place(&mesh(16), &lef, &options).unwrap();
            let terminals = Terminals::of(&design, &lef);
            let model = WireModel::new(&design, &lef, &terminals, Some(&rules)).unwrap();
            let (mut length, mut capacitance) = (0.0, 0.0);
            for net in 0..design.nets.len() {
                let points: Vec<(i64, i64)> = terminals.nets[net]
                    .iter()
                    .map(|t| terminals.position(&design, t))
                    .collect();
                let own = model.footprint(&points);
                let wire = model.estimate(&points, Some(&own));
                length += wire.length_um();
                capacitance += wire.capacitance_ff;
            }
            (capacitance / length, model.mean_occupancy())
        };
        let (sparse, sparse_use) = per_um(0.3);
        let (dense, dense_use) = per_um(0.8);
        // The rails take the same share of met1 either way; the wires
        // crowd met2, which holds nothing else
        assert!(
            dense_use.1 > 1.5 * sparse_use.1,
            "{dense_use:?} {sparse_use:?}"
        );
        assert!(dense > sparse, "{dense} against {sparse}");
    }

    /// A wire of one straight piece on met2
    fn piece(at: i64, from: i64, to: i64, within: Option<(i64, i64)>) -> Option<LaidWire> {
        Some(LaidWire {
            drawn: false,
            ends: vec![0, 1],
            joints: 0,
            links: vec![Link {
                from: 0,
                to: 1,
                runs: vec![Run {
                    layer: 2,
                    horizontal: false,
                    at,
                    from,
                    to,
                    weight: 1.0,
                    within,
                }],
                via_ohm: 0.0,
            }],
        })
    }

    #[test]
    fn a_routed_wire_weighs_by_what_is_on_the_tracks_beside_it() {
        let lef = demo_lef();
        let rules = rules();
        let (mut design, _) = place(&mesh(12), &lef, &with_taps()).unwrap();
        // Three nets, whose wires are laid by hand below
        design.nets.truncate(3);
        let terminals = Terminals::of(&design, &lef);
        let empty = WireModel::new(&design, &lef, &terminals, Some(&rules)).unwrap();
        assert!(empty.tracks.is_none());

        // A spot in the core: a track of met2 (vertical) and two
        // stretches along it at the bottom of one grid square
        let met2 = empty.layers[2].clone();
        assert!(!met2.horizontal);
        let (x0, y0, x1, y1) = design.core();
        let k = ((x0 + x1) / 2 - met2.track_start) / met2.track_step;
        let x = |track: i64| met2.track_start + track * met2.track_step;
        let row = ((y0 + y1) / 2 - empty.origin.1) / empty.side;
        let from = empty.origin.1 + row * empty.side;
        let stretch =
            ((PITCHES_PER_STRETCH * met2.pitch.max(empty.layers[1].pitch) * design.dbu as f64)
                .round()) as i64;
        let to = from + 2 * stretch;
        assert_eq!(empty.square(x(k), from), empty.square(x(k + 1), to - 1));

        // One wire with another on the next track, and a third far off
        let laid = [
            piece(x(k), from, to, None),
            piece(x(k + 1), from, to, None),
            piece(x(k + 60), from, to, None),
        ];
        let model = WireModel::with_wires(&design, &lef, &terminals, Some(&rules), &laid).unwrap();
        let tracks = model.tracks.as_ref().expect("with routes, tracks are kept");
        assert_eq!(tracks.stretch, stretch);
        assert_eq!(
            tracks.taken,
            vec![
                vec![k as usize],
                vec![k as usize + 1],
                vec![k as usize + 60]
            ]
        );
        let none = Laid::default();
        let first = ((from - model.origin.1) / stretch) as usize;
        for at in [first, first + 1] {
            assert!(close(model.on_slot(2, k + 1, at, &none), 1.0));
            assert!(close(model.on_slot(2, k, at, &none), 1.0));
            for free in [k - 2, k - 1, k + 2, k + 3, k + 59, k + 61] {
                assert_eq!(model.on_slot(2, free, at, &none), 0.0, "track {free}");
            }
        }
        assert_eq!(model.on_slot(2, k, first + 2, &none), 0.0);

        // By hand: what met1 covers under it and met3 over it, and on
        // each side either the neighbour a pitch away or nothing
        let wires = model.laid_wires(&laid);
        let weigh = |track: i64, sides: &dyn Fn(&RuleTable) -> f64| -> f64 {
            let square = model.square(x(track), from);
            let (below, above) = (
                model.covered(1, square, false),
                model.covered(3, square, false),
            );
            let mut per_um = 0.0;
            for (under, share_under) in [(0, 1.0 - below), (2, below)] {
                for (over, share_over) in [(0, 1.0 - above), (4, above)] {
                    if share_under * share_over > 0.0 {
                        let table = rules.table(2, under, over).expect("met2 has tables");
                        per_um += share_under * share_over * sides(table);
                    }
                }
            }
            per_um * (to - from) as f64 / design.dbu as f64
        };
        let near = met2.pitch - met2.width;
        let capacitance = |net: usize| wires[net].as_ref().unwrap().capacitance_ff();
        let beside_one = weigh(k, &|table| table.side(near) + table.alone());
        let alone = weigh(k + 60, &|table| 2.0 * table.alone());
        assert!(
            close(capacitance(0), beside_one),
            "{} against {beside_one}",
            capacitance(0)
        );
        assert!(close(
            capacitance(1),
            weigh(k + 1, &|t| t.side(near) + t.alone())
        ));
        assert!(
            close(capacitance(2), alone),
            "{} against {alone}",
            capacitance(2)
        );
        assert!(capacitance(0) > capacitance(2));
        // Resistance is the layer's, whatever lies beside
        let ohm = (to - from) as f64 / design.dbu as f64 * met2.ohm_per_um;
        for wire in wires.iter().flatten() {
            assert!(close(wire.branches[0].resistance_ohm, ohm));
        }
    }

    #[test]
    fn wires_running_the_same_way_two_layers_apart_weigh_on_each_other() {
        let lef = demo_lef();
        let rules = rules();
        // The same rules without the table for met1 under met3
        let (before, rest) = RULES.split_once("Metal 2 DIAGUNDER 4").unwrap();
        let (_, after) = rest.split_once("END DIST").unwrap();
        let plain = ExtractionRules::read_text(&format!("{before}{after}"), "plain").unwrap();
        assert_eq!(plain.diagonal(1, 3, 0.0), 0.0);

        let (mut design, _) = place(&mesh(12), &lef, &with_taps()).unwrap();
        design.nets.truncate(3);
        let terminals = Terminals::of(&design, &lef);
        let empty = WireModel::new(&design, &lef, &terminals, Some(&rules)).unwrap();
        let (met1, met3) = (empty.layers[1].clone(), empty.layers[3].clone());
        assert!(met1.horizontal && met3.horizontal);

        // In the middle of the core: a met3 track, the met1 track one
        // below the nearest under it, and two stretches along them
        let (x0, y0, x1, y1) = design.core();
        let row = ((y0 + y1) / 2 - empty.origin.1) / empty.side;
        let inside = empty.origin.1 + row * empty.side + empty.side / 2;
        let upper = (inside - met3.track_start) / met3.track_step;
        let y3 = |track: i64| met3.track_start + track * met3.track_step;
        let lower = (y3(upper) - met1.track_start) / met1.track_step - 1;
        let y1_of = |track: i64| met1.track_start + track * met1.track_step;
        let column = ((x0 + x1) / 2 - empty.origin.0) / empty.side;
        let from = empty.origin.0 + column * empty.side;
        let stretch =
            ((PITCHES_PER_STRETCH * met1.pitch.max(empty.layers[2].pitch) * design.dbu as f64)
                .round()) as i64;
        let (middle, to) = (from + stretch, from + 2 * stretch);
        let run = |layer: usize, at: i64, from: i64, to: i64| {
            Some(LaidWire {
                drawn: false,
                ends: vec![0, 1],
                joints: 0,
                links: vec![Link {
                    from: 0,
                    to: 1,
                    runs: vec![Run {
                        layer,
                        horizontal: true,
                        at,
                        from,
                        to,
                        weight: 1.0,
                        within: None,
                    }],
                    via_ohm: 0.0,
                }],
            })
        };
        // A met3 wire over the first stretch only, a met1 wire under
        // both, and a second met3 wire on the next track up over both
        let laid = [
            run(3, y3(upper), from, middle),
            run(1, y1_of(lower), from, to),
            run(3, y3(upper + 1), from, to),
        ];
        let model = WireModel::with_wires(&design, &lef, &terminals, Some(&rules), &laid).unwrap();
        let without =
            WireModel::with_wires(&design, &lef, &terminals, Some(&plain), &laid).unwrap();
        let square = model.square(from, y3(upper));
        assert_eq!(square, model.square(to - 1, y1_of(lower)));
        assert_eq!(square, model.square(to - 1, y3(upper + 1)));

        // By hand. Sideways, edge to edge, in microns:
        let dbu = design.dbu as f64;
        let gap = |a: i64, b: i64| {
            ((a - b).abs() as f64 / dbu - (met1.width + met3.width) / 2.0).max(0.0)
        };
        let (near, far) = (
            gap(y1_of(lower), y3(upper)),
            gap(y1_of(lower), y3(upper + 1)),
        );
        assert!(far > near);
        // what met2, crossing between them, leaves open:
        let open = 1.0 - model.occupancy(2, square, None);
        assert!(open > 0.0);
        // A lower wire is paired with the first wire it meets above:
        // the near one where that runs, the far one beyond its end.
        // Track by track, what the upper wires have from it (what else
        // they have is from the rails, the same wherever it is):
        let first = ((from - model.origin.0) / stretch) as usize;
        let own = |net: usize| {
            let mut own = Laid::default();
            for run in &laid[net].as_ref().unwrap().links[0].runs {
                model.on_track(run.layer, run.at, run.from, run.to, |slot, length| {
                    *own.entry((run.layer, slot)).or_insert(0.0) += length;
                });
            }
            own
        };
        // The same wires with the lower one elsewhere
        let mut apart = laid.clone();
        apart[1] = run(1, y1_of(lower), from + 40 * stretch, to + 40 * stretch);
        let other = WireModel::with_wires(&design, &lef, &terminals, Some(&rules), &apart).unwrap();
        let other_without =
            WireModel::with_wires(&design, &lef, &terminals, Some(&plain), &apart).unwrap();
        let from_below = |net: usize, track: i64, at: usize| {
            model.ff_per_um_across(3, track, at, square, &own(net))
                - other.ff_per_um_across(3, track, at, square, &own(net))
        };
        let (to_near, to_far) = (
            open * rules.diagonal(1, 3, near),
            open * rules.diagonal(1, 3, far),
        );
        assert!(to_near > to_far && to_far > 0.0);
        assert!(close(from_below(0, upper, first), to_near));
        assert!(close(from_below(2, upper + 1, first), 0.0));
        assert!(close(from_below(2, upper + 1, first + 1), to_far));
        // The lower wire weighs no more for them
        for at in [first, first + 1] {
            assert_eq!(model.ff_per_um_across(1, lower, at, square, &own(1)), 0.0);
        }

        // And so the wires weigh: with the table and without, with the
        // lower wire under them and elsewhere
        let weigh = |model: &WireModel, laid: &[Option<LaidWire>], net: usize| {
            model.laid_wires(laid)[net]
                .as_ref()
                .unwrap()
                .capacitance_ff()
        };
        let gained = |net: usize| {
            (weigh(&model, &laid, net) - weigh(&without, &laid, net))
                - (weigh(&other, &apart, net) - weigh(&other_without, &apart, net))
        };
        let um = stretch as f64 / dbu;
        let within = |a: f64, b: f64| (a - b).abs() < 1e-9;
        assert!(within(gained(0), um * to_near), "{}", gained(0));
        assert!(within(gained(2), um * to_far), "{}", gained(2));
        assert!(within(
            weigh(&model, &laid, 1) - weigh(&without, &laid, 1),
            0.0
        ));
    }

    /// A wire of one straight piece
    fn straight(layer: usize, horizontal: bool, at: i64, from: i64, to: i64) -> Option<LaidWire> {
        Some(LaidWire {
            drawn: false,
            ends: vec![0, 1],
            joints: 0,
            links: vec![Link {
                from: 0,
                to: 1,
                runs: vec![Run {
                    layer,
                    horizontal,
                    at,
                    from,
                    to,
                    weight: 1.0,
                    within: None,
                }],
                via_ohm: 0.0,
            }],
        })
    }

    #[test]
    fn a_piece_of_a_wires_own_net_beside_it_is_no_neighbour_to_charge() {
        let lef = demo_lef();
        let rules = rules();
        let (mut design, _) = place(&mesh(12), &lef, &with_taps()).unwrap();
        design.nets.truncate(4);
        let terminals = Terminals::of(&design, &lef);
        let empty = WireModel::new(&design, &lef, &terminals, Some(&rules)).unwrap();
        let met2 = empty.layers[2].clone();
        assert!(!met2.horizontal);
        let (x0, y0, x1, y1) = design.core();
        let k = ((x0 + x1) / 2 - met2.track_start) / met2.track_step;
        let x = |track: i64| met2.track_start + track * met2.track_step;
        let row = ((y0 + y1) / 2 - empty.origin.1) / empty.side;
        let from = empty.origin.1 + row * empty.side;
        let stretch =
            ((PITCHES_PER_STRETCH * met2.pitch.max(empty.layers[1].pitch) * design.dbu as f64)
                .round()) as i64;
        let to = from + stretch;
        let dbu = design.dbu as f64;
        let link = |from: usize, to: usize, horizontal: bool, at: i64, a: i64, b: i64| Link {
            from,
            to,
            runs: vec![Run {
                layer: 2,
                horizontal,
                at,
                from: a,
                to: b,
                weight: 1.0,
                within: None,
            }],
            via_ohm: 0.0,
        };
        // Across the tracks, far from the wires along them: a step of
        // one net with a step of another a little above it, and a net
        // with two steps as far from each other
        let (a, b) = (x(k + 20), x(k + 21));
        let up = 3 * met2.track_step / 2;
        let (low, high) = (from + stretch / 4, from + stretch / 4 + up);
        let laid = [
            // One net on two neighbouring tracks
            Some(LaidWire {
                drawn: true,
                ends: vec![0, 1],
                joints: 1,
                links: vec![
                    link(0, 1, false, x(k), from, to),
                    link(1, 2, false, x(k + 1), from, to),
                ],
            }),
            Some(LaidWire {
                drawn: true,
                ends: vec![0, 1],
                joints: 0,
                links: vec![link(0, 1, true, low, a, b)],
            }),
            Some(LaidWire {
                drawn: true,
                ends: vec![0, 1],
                joints: 0,
                links: vec![link(0, 1, true, high, a, b)],
            }),
            Some(LaidWire {
                drawn: true,
                ends: vec![0, 1],
                joints: 1,
                links: vec![
                    link(
                        0,
                        1,
                        true,
                        low,
                        a + 40 * met2.track_step,
                        b + 40 * met2.track_step,
                    ),
                    link(
                        1,
                        2,
                        true,
                        high,
                        a + 40 * met2.track_step,
                        b + 40 * met2.track_step,
                    ),
                ],
            }),
        ];
        let model = WireModel::with_wires(&design, &lef, &terminals, Some(&rules), &laid).unwrap();
        let wires = model.laid_wires(&laid);
        let capacitance = |net: usize| wires[net].as_ref().unwrap().capacitance_ff();
        let branch =
            |net: usize, piece: usize| wires[net].as_ref().unwrap().branches[piece].capacitance_ff;
        // By hand: stretch by stretch of a line along the layer the
        // table for what is under and over it there, at what one side
        // of a piece has (told whether anything is under or over)
        let half = (met2.width * dbu / 2.0).round() as i64;
        let on = |line: i64,
                  horizontal: bool,
                  (start, end): (i64, i64),
                  side: &dyn Fn(&RuleTable, bool) -> f64|
         -> f64 {
            let key = |layer: Option<usize>| layer.map_or(0, |layer| layer + 1);
            let cover = model.cover_on(2, horizontal, line, (start, end));
            assert_eq!(cover.first().unwrap().0, start);
            assert_eq!(cover.last().unwrap().1, end);
            cover
                .iter()
                .map(|&(a, b, under, over)| {
                    let table = rules
                        .table(2, key(under), key(over))
                        .expect("met2 has tables");
                    (b - a) as f64 / dbu * side(table, under.is_some() || over.is_some())
                })
                .sum()
        };
        let lone = |table: &RuleTable, _: bool| table.fringe(f64::INFINITY);

        // Two pieces of one net side by side: between them the field
        // to everything else, as beside any neighbour that near, once
        // for the two, with what is under and over the lower of them:
        // half each where there is any, all of it to the lower piece
        // where there is none. No field from one to the other.
        let near = met2.pitch - met2.width;
        let (lower, upper) = (x(k) - half, x(k + 1) - half);
        let shared = |table: &RuleTable, covered: bool| {
            table.fringe(near) * if covered { OWN_SHARE } else { 1.0 }
        };
        let left = |table: &RuleTable, covered: bool| {
            table.fringe(near) * if covered { OWN_SHARE } else { 0.0 }
        };
        let first = on(lower, false, (from, to), &lone) + on(lower, false, (from, to), &shared);
        let second = on(lower, false, (from, to), &left) + on(upper, false, (from, to), &lone);
        assert!(
            close(branch(0, 0), first),
            "{} against {first}",
            branch(0, 0)
        );
        assert!(
            close(branch(0, 1), second),
            "{} against {second}",
            branch(0, 1)
        );
        assert!(first > second);
        let strangers = 2.0
            * on(lower, false, (from, to), &|t, _| {
                t.fringe(f64::INFINITY) + t.side(near)
            });
        assert!(capacitance(0) < strangers);

        // A step has the steps beside it for neighbours, however far
        // from the tracks they lie, and not the wires along the tracks.
        // The two weigh the same from each other: what the rules give
        // with what is under and over the lower one.
        let apart = up as f64 / dbu - met2.width;
        assert!(apart > 0.0 && apart < rules.table(2, 0, 0).unwrap().reach());
        let facing = |table: &RuleTable, _: bool| table.side(apart);
        let between = on(low - half, true, (a, b), &facing);
        let step = on(low - half, true, (a, b), &lone) + between;
        assert!(
            close(capacitance(1), step),
            "{} against {step}",
            capacitance(1)
        );
        let step = between + on(high - half, true, (a, b), &lone);
        assert!(
            close(capacitance(2), step),
            "{} against {step}",
            capacitance(2)
        );
        // and two steps of one net are to each other what two pieces
        // along the tracks are
        let far = a + 40 * met2.track_step;
        let there = (far, far + b - a);
        let shared = |table: &RuleTable, covered: bool| {
            table.fringe(apart) * if covered { OWN_SHARE } else { 1.0 }
        };
        let left = |table: &RuleTable, covered: bool| {
            table.fringe(apart) * if covered { OWN_SHARE } else { 0.0 }
        };
        let own_steps = on(low - half, true, there, &lone)
            + on(low - half, true, there, &shared)
            + on(low - half, true, there, &left)
            + on(high - half, true, there, &lone);
        assert!(
            close(capacitance(3), own_steps),
            "{} against {own_steps}",
            capacitance(3)
        );
    }

    #[test]
    fn a_piece_is_weighed_from_below_by_the_piece_that_looks_up_at_it() {
        let lef = demo_lef();
        let rules = rules();
        let (mut design, _) = place(&mesh(12), &lef, &with_taps()).unwrap();
        design.nets.truncate(3);
        let terminals = Terminals::of(&design, &lef);
        let empty = WireModel::new(&design, &lef, &terminals, Some(&rules)).unwrap();
        let (met2, met3) = (empty.layers[2].clone(), empty.layers[3].clone());
        assert!(!met2.horizontal && met3.horizontal);
        let (x0, y0, x1, y1) = design.core();
        let k = ((x0 + x1) / 2 - met2.track_start) / met2.track_step;
        let x = |track: i64| met2.track_start + track * met2.track_step;
        let row = ((y0 + y1) / 2 - empty.origin.1) / empty.side;
        let from = empty.origin.1 + row * empty.side;
        let stretch =
            ((PITCHES_PER_STRETCH * met2.pitch.max(empty.layers[1].pitch) * design.dbu as f64)
                .round()) as i64;
        let to = from + 2 * stretch;
        let dbu = design.dbu as f64;
        let half = (met2.width * dbu / 2.0).round() as i64;
        let middle = (from + to) / 2;
        let piece = |layer: usize, horizontal: bool, at: i64, a: i64, b: i64| Run {
            layer,
            horizontal,
            at,
            from: a,
            to: b,
            weight: 1.0,
            within: None,
        };
        let link = |from: usize, to: usize, run: Run| Link {
            from,
            to,
            runs: vec![run],
            via_ohm: 0.0,
        };
        // A wire on one track. On the next track up a wire of two
        // pieces, each drawn half a width beyond where they meet. And a
        // wire across over the first, which ends there.
        let over = met3.track_start
            + ((from + stretch / 2 - met3.track_start) / met3.track_step) * met3.track_step;
        let laid = [
            Some(LaidWire {
                drawn: true,
                ends: vec![0, 1],
                joints: 0,
                links: vec![link(0, 1, piece(2, false, x(k), from, to))],
            }),
            Some(LaidWire {
                drawn: true,
                ends: vec![0, 1],
                joints: 1,
                links: vec![
                    link(0, 2, piece(2, false, x(k + 1), from, middle + half)),
                    link(2, 1, piece(2, false, x(k + 1), middle - half, to)),
                ],
            }),
            Some(LaidWire {
                drawn: true,
                ends: vec![0, 1],
                joints: 0,
                links: vec![link(0, 1, piece(3, true, over, x(k - 8), x(k)))],
            }),
        ];
        let model = WireModel::with_wires(&design, &lef, &terminals, Some(&rules), &laid).unwrap();
        let wires = model.laid_wires(&laid);
        let branch =
            |net: usize, piece: usize| wires[net].as_ref().unwrap().branches[piece].capacitance_ff;
        let key = |layer: Option<usize>| layer.map_or(0, |layer| layer + 1);
        let on = |line: i64, (start, end): (i64, i64), side: &dyn Fn(&RuleTable) -> f64| -> f64 {
            model
                .cover_on(2, false, line, (start, end))
                .iter()
                .map(|&(a, b, under, over)| {
                    let table = rules
                        .table(2, key(under), key(over))
                        .expect("met2 has tables");
                    (b - a) as f64 / dbu * side(table)
                })
                .sum()
        };
        let (lower, upper) = (x(k) - half, x(k + 1) - half);
        // The wire across is over the lower wire's edge and not over
        // the upper one's
        let is_over = |line: i64| {
            model
                .cover_on(2, false, line, (from, to))
                .iter()
                .any(|&(_, _, _, over)| over == Some(3))
        };
        assert!(is_over(lower) && !is_over(upper));

        let near = met2.pitch - met2.width;
        let lone = |table: &RuleTable| table.fringe(f64::INFINITY);
        let facing = |table: &RuleTable| table.side(near);
        // The lower wire: alone on its lower side, the other net beside
        // it on its upper side for all its length
        let below = on(lower, (from, to), &lone) + on(lower, (from, to), &facing);
        assert!(
            close(branch(0, 0), below),
            "{} against {below}",
            branch(0, 0)
        );
        // The two pieces over it: each alone on its upper side for all
        // it is drawn. From below each weighs what the lower wire
        // weighs from it, with what is under and over the *lower* wire:
        // and where the two overlap, the lower wire is paired with the
        // one that begins first, and the other has nothing there.
        let one =
            on(upper, (from, middle + half), &lone) + on(lower, (from, middle + half), &facing);
        let other = on(upper, (middle - half, to), &lone) + on(lower, (middle + half, to), &facing);
        assert!(close(branch(1, 0), one), "{} against {one}", branch(1, 0));
        assert!(
            close(branch(1, 1), other),
            "{} against {other}",
            branch(1, 1)
        );
        // Not what its own edge has over it, nor the overlap twice
        let own_edge =
            on(upper, (from, middle + half), &lone) + on(upper, (from, middle + half), &facing);
        assert!(!close(one, own_edge));
        let twice = on(upper, (middle - half, to), &lone) + on(lower, (middle - half, to), &facing);
        assert!(other < twice);
        // What the two nets have from each other is the same
        assert!(close(
            on(lower, (from, to), &facing),
            on(lower, (from, middle + half), &facing) + on(lower, (middle + half, to), &facing)
        ));
    }

    #[test]
    fn a_rail_weighs_on_the_wire_over_it_only_beside_a_nets_wire() {
        let lef = demo_lef();
        let rules = rules();
        let (mut design, _) = place(&mesh(12), &lef, &with_taps()).unwrap();
        design.nets.truncate(2);
        let terminals = Terminals::of(&design, &lef);
        let empty = WireModel::new(&design, &lef, &terminals, Some(&rules)).unwrap();
        let (met1, met3) = (empty.layers[1].clone(), empty.layers[3].clone());
        assert!(met1.horizontal && met3.horizontal);
        let (x0, y0, x1, y1) = design.core();
        let column = ((x0 + x1) / 2 - empty.origin.0) / empty.side;
        let from = empty.origin.0 + column * empty.side;
        let stretch =
            ((PITCHES_PER_STRETCH * met1.pitch.max(empty.layers[2].pitch) * design.dbu as f64)
                .round()) as i64;
        let to = from + stretch;
        let y1_of = |track: i64| met1.track_start + track * met1.track_step;
        let y3 = |track: i64| met3.track_start + track * met3.track_step;
        let over = |y: i64| ((y - met3.track_start) as f64 / met3.track_step as f64).round() as i64;
        let run = |layer: usize, at: i64| straight(layer, true, at, from, to);
        let none = Laid::default();
        let dbu = design.dbu as f64;
        let first = ((from - empty.origin.0) / stretch) as usize;

        // A rail in the middle of the core, found on its track
        let rail = {
            let laid = [run(3, y3(over((y0 + y1) / 2)))];
            let model =
                WireModel::with_wires(&design, &lef, &terminals, Some(&rules), &laid).unwrap();
            let middle = ((y0 + y1) / 2 - met1.track_start) / met1.track_step;
            (middle..middle + 40)
                .find(|&track| model.grid_on_slot(1, track, first).0 > 0.0)
                .expect("a rail over the middle of the core")
        };
        let upper = over(y1_of(rail));
        let gap = |below: i64, above: i64, wide: f64| {
            ((below - y3(above)).abs() as f64 / dbu - (met3.width + wide) / 2.0).max(0.0)
        };

        // A met3 wire over the rail and nothing else: the rail adds
        // nothing to it
        let laid = [run(3, y3(upper))];
        let model = WireModel::with_wires(&design, &lef, &terminals, Some(&rules), &laid).unwrap();
        let square = model.square(from, y3(upper));
        let (share, wide, middle) = model.grid_on_slot(1, rail, first);
        assert!(close(share, 1.0) && wide > met1.width);
        assert_eq!(model.ff_per_um_across(3, upper, first, square, &none), 0.0);

        // With a net's wire on met1 two tracks up from the rail, the
        // rail counts for as long as that wire runs beside it, at the
        // distance from the rail's own edge where it lies (which need
        // not be on a track), and the wire for itself,
        // once: the rail is on its lower side
        let laid = [run(3, y3(upper)), run(1, y1_of(rail + 2))];
        let model = WireModel::with_wires(&design, &lef, &terminals, Some(&rules), &laid).unwrap();
        let open = 1.0 - model.occupancy(2, square, None);
        assert!(open > 0.0);
        let by_hand = open
            * (rules.diagonal(1, 3, gap(middle, upper, wide))
                + rules.diagonal(1, 3, gap(y1_of(rail + 2), upper, met1.width)));
        assert!(by_hand > 0.0);
        let found = model.ff_per_um_across(3, upper, first, square, &none);
        assert!(close(found, by_hand), "{found} against {by_hand}");

        // On the rail's lower side the same wire leaves the rail out
        let laid = [run(3, y3(upper)), run(1, y1_of(rail - 2))];
        let model = WireModel::with_wires(&design, &lef, &terminals, Some(&rules), &laid).unwrap();
        let found = model.ff_per_um_across(3, upper, first, square, &none);
        // and, the nearest rail below it being more than a track or
        // two away, counts as its own rows of the core have it
        let lone: f64 = (1..=WIRE_ALONE)
            .map(|k| 1.0 - model.wire_on_slot(1, rail - 2 - k, first, &none))
            .product();
        let by_hand =
            open * (1.0 + lone) * rules.diagonal(1, 3, gap(y1_of(rail - 2), upper, met1.width));
        assert!(close(found, by_hand), "{found} against {by_hand}");

        // Below the lowest rail a wire has nothing on its lower side,
        // and counts twice for the wire over it
        let lowest = (0..rail)
            .find(|&track| model.grid_on_slot(1, track, first).0 > 0.0)
            .expect("the first row's rail");
        let below = lowest - 2;
        assert!(below >= 0);
        let upper = over(y1_of(below));
        let laid = [run(3, y3(upper)), run(1, y1_of(below))];
        let model = WireModel::with_wires(&design, &lef, &terminals, Some(&rules), &laid).unwrap();
        let square = model.square(from, y3(upper));
        let open = 1.0 - model.occupancy(2, square, None);
        let found = model.ff_per_um_across(3, upper, first, square, &none);
        let by_hand = open * 2.0 * rules.diagonal(1, 3, gap(y1_of(below), upper, met1.width));
        assert!(by_hand > 0.0);
        assert!(close(found, by_hand), "{found} against {by_hand}");

        // A drawn piece of met2 that crosses a rail has it under it for
        // the whole of the met1 tracks the rail touches, and nothing
        // under it before and after
        let met2 = model.layers[2].clone();
        let (_, (_, rail_low, _, rail_high)) = WireModel::rails(&design, &lef)
            .into_iter()
            .find(|(layer, shape)| *layer == met1.name && shape.1 > (y0 + y1) / 2)
            .expect("a rail above the middle of the core");
        let (_, down, _, up) = model.whole_tracks(1, (x0, rail_low, x1, rail_high));
        assert!(down < rail_low && up > rail_high);
        let reach = 2 * met1.track_step;
        let line = met2.track_start
            + ((from - met2.track_start) / met2.track_step) * met2.track_step
            - (met2.width * dbu / 2.0).round() as i64;
        let mut under: Vec<(i64, i64, Option<usize>)> = Vec::new();
        for (a, b, below, _) in model.cover_on(2, false, line, (down - reach, up + reach)) {
            match under.last_mut() {
                Some(last) if last.2 == below => last.1 = b,
                _ => under.push((a, b, below)),
            }
        }
        assert_eq!(
            under,
            vec![
                (down - reach, down, None),
                (down, up, Some(1)),
                (up, up + reach, None)
            ]
        );
    }

    #[test]
    fn a_wire_that_crosses_another_keeps_its_whole_track_from_it() {
        let lef = demo_lef();
        let rules = rules();
        let (mut design, _) = place(&mesh(12), &lef, &with_taps()).unwrap();
        design.nets.truncate(2);
        let terminals = Terminals::of(&design, &lef);
        let empty = WireModel::new(&design, &lef, &terminals, Some(&rules)).unwrap();
        let (met2, met3) = (empty.layers[2].clone(), empty.layers[3].clone());
        assert!(!met2.horizontal && met3.horizontal);
        assert!(met2.pitch > met2.width);

        // In the middle of the core: a met3 wire along a track, and met2
        // wires under it in the same grid square
        let (x0, y0, x1, y1) = design.core();
        let column = ((x0 + x1) / 2 - empty.origin.0) / empty.side;
        let row = ((y0 + y1) / 2 - empty.origin.1) / empty.side;
        let (left, bottom) = (
            empty.origin.0 + column * empty.side,
            empty.origin.1 + row * empty.side,
        );
        let y = met3.track_start
            + ((bottom + empty.side / 2 - met3.track_start) / met3.track_step) * met3.track_step;
        let x = met2.track_start
            + ((left + empty.side / 2 - met2.track_start) / met2.track_step) * met2.track_step;
        let length = empty.side / 2;
        let over = straight(3, true, y, left, left + length);
        let square = empty.square(left, y);
        let side = empty.side as f64;
        let dbu = design.dbu as f64;
        let model = |under: Option<LaidWire>| {
            let laid = [over.clone(), under];
            let model =
                WireModel::with_wires(&design, &lef, &terminals, Some(&rules), &laid).unwrap();
            let weight = model.laid_wires(&laid)[0]
                .as_ref()
                .unwrap()
                .capacitance_ff();
            (model, weight)
        };
        // Far off, the wire under it is nothing to the one above
        let far = bottom + 40 * empty.side;
        let (apart, alone) = model(straight(2, false, x, far, far + length));
        // (the wire above is no cover of itself, and runs its own way)
        let bare = apart.covered(2, square, true);
        assert_eq!(apart.covered(3, square, true), 0.0);

        // Across under it, along its own track: a strip a pitch wide,
        // though the wire is narrower
        let (crossing, crossed) = model(straight(2, false, x, bottom, bottom + length));
        let kept = crossing.covered(2, square, true) - bare;
        let strip = length as f64 * met2.pitch * dbu / (side * side);
        assert!(close(kept, strip), "{kept} against {strip}");
        assert!(crossed > alone, "{crossed} against {alone}");
        // The same way under it, as a step across met2's tracks: no
        // cover at all (what such a piece does to the wire over it is
        // another matter: see the next test)
        let (stepping, _) = model(straight(2, true, y, left, left + length));
        assert!(close(stepping.covered(2, square, true), bare));
        // and to a wire that runs the other way, that step is cover over
        // its own width
        let across = stepping.covered(2, square, false) - apart.covered(2, square, false);
        let strip = length as f64 * met2.width * dbu / (side * side);
        assert!(close(across, strip), "{across} against {strip}");
    }

    #[test]
    fn a_step_across_its_tracks_weighs_on_the_wire_over_it() {
        let lef = demo_lef();
        let rules = rules();
        // The same rules without the table for met2 under met3
        let (before, rest) = RULES.split_once("Metal 3 DIAGUNDER 4").unwrap();
        let (_, after) = rest.split_once("END DIST").unwrap();
        let plain = ExtractionRules::read_text(&format!("{before}{after}"), "plain").unwrap();
        assert_eq!(plain.diagonal(2, 3, 0.0), 0.0);
        assert!(rules.diagonal(2, 3, 0.0) > 0.0);

        let (mut design, _) = place(&mesh(12), &lef, &with_taps()).unwrap();
        design.nets.truncate(4);
        let terminals = Terminals::of(&design, &lef);
        let empty = WireModel::new(&design, &lef, &terminals, Some(&rules)).unwrap();
        let (met2, met3) = (empty.layers[2].clone(), empty.layers[3].clone());
        assert!(!met2.horizontal && met3.horizontal);

        // In the middle of the core: two met3 wires on neighbouring
        // tracks over two stretches, and steps of met2 under them
        let (x0, y0, x1, y1) = design.core();
        let column = ((x0 + x1) / 2 - empty.origin.0) / empty.side;
        let row = ((y0 + y1) / 2 - empty.origin.1) / empty.side;
        let from = empty.origin.0 + column * empty.side;
        let inside = empty.origin.1 + row * empty.side + empty.side / 2;
        let upper = (inside - met3.track_start) / met3.track_step;
        let y = |track: i64| met3.track_start + track * met3.track_step;
        let stretch =
            ((PITCHES_PER_STRETCH * met2.pitch.max(empty.layers[1].pitch) * design.dbu as f64)
                .round()) as i64;
        let to = from + 2 * stretch;
        let dbu = design.dbu as f64;
        // One step, a pitch of met2 long, right under the first wire in
        // the first stretch; another as long under the second wire in
        // the second stretch, a little to the side of it
        let (a, b) = (from + stretch / 4, from + stretch / 4 + met2.track_step);
        let (c, d) = (a + stretch, b + stretch);
        let aside = y(upper + 1) + met3.track_step / 4;
        let laid = [
            straight(3, true, y(upper), from, to),
            straight(3, true, y(upper + 1), from, to),
            straight(2, true, y(upper), a, b),
            straight(2, true, aside, c, d),
        ];
        let model = WireModel::with_wires(&design, &lef, &terminals, Some(&rules), &laid).unwrap();
        let without =
            WireModel::with_wires(&design, &lef, &terminals, Some(&plain), &laid).unwrap();
        let square = model.square(from, y(upper));
        assert_eq!(square, model.square(to - 1, y(upper + 1)));
        // The steps lie on no track
        let tracks = model.tracks.as_ref().unwrap();
        assert!(tracks.wires[2].iter().all(|&metal| metal == 0.0));
        assert_eq!(tracks.steps.values().map(Vec::len).sum::<usize>(), 2);

        // By hand: a step counts over its length (the ends it is drawn
        // with are pieces of their own: see `Wired::wires`), at the
        // sideways distance between the edges, for the wire nearest
        // over it, and twice with no other step beside it
        let open = 1.0 - model.covered(3, square, true);
        assert!(open > 0.0);
        let drawn = (b - a) as f64;
        let gap = ((aside - y(upper + 1)) as f64 / dbu - (met2.width + met3.width) / 2.0).max(0.0);
        let first = ((from - model.origin.0) / stretch) as usize;
        let none = Laid::default();
        let over = |track: i64, at: usize| {
            let start = from + (at - first) as i64 * stretch;
            model.ff_per_um_over_steps(3, track, at, square, (start, start + stretch), &none)
        };
        let under_it = 2.0 * open * drawn * rules.diagonal(2, 3, 0.0) / stretch as f64;
        let beside_it = 2.0 * open * drawn * rules.diagonal(2, 3, gap) / stretch as f64;
        assert!(under_it > 0.0 && beside_it > 0.0);
        assert!(close(over(upper, first), under_it));
        assert!(close(over(upper + 1, first + 1), beside_it));
        // Each step for one wire only: the one it meets first
        assert_eq!(over(upper + 1, first), 0.0);
        assert_eq!(over(upper, first + 1), 0.0);
        // and over part of a stretch, for what of the step is under it
        let some = (b - a) / 4;
        let part = model.ff_per_um_over_steps(3, upper, first, square, (from, a + some), &none);
        assert!(close(
            part,
            2.0 * open * some as f64 * rules.diagonal(2, 3, 0.0) / (a + some - from) as f64
        ));

        // So the wires weigh, and the steps themselves no more for it
        let weigh = |model: &WireModel, net: usize| {
            model.laid_wires(&laid)[net]
                .as_ref()
                .unwrap()
                .capacitance_ff()
        };
        let gained = |net: usize| weigh(&model, net) - weigh(&without, net);
        let um = stretch as f64 / dbu;
        let within = |a: f64, b: f64| (a - b).abs() < 1e-9;
        assert!(within(gained(0), um * under_it), "{}", gained(0));
        assert!(within(gained(1), um * beside_it), "{}", gained(1));
        assert!(within(gained(2), 0.0) && within(gained(3), 0.0));

        // A second step on the lower side of the first, within reach of
        // it: the first is no longer alone and counts once
        let mut paired = laid.clone();
        paired[3] = straight(2, true, y(upper) - 2 * met2.track_step, a, b);
        let model =
            WireModel::with_wires(&design, &lef, &terminals, Some(&rules), &paired).unwrap();
        let lower_gap =
            (2.0 * met2.track_step as f64 / dbu - (met2.width + met3.width) / 2.0).max(0.0);
        let found =
            model.ff_per_um_over_steps(3, upper, first, square, (from, from + stretch), &none);
        let expected =
            open * drawn * (rules.diagonal(2, 3, 0.0) + 2.0 * rules.diagonal(2, 3, lower_gap))
                / stretch as f64;
        assert!(close(found, expected), "{found} against {expected}");
    }

    #[test]
    fn stretches_between_grid_cells_take_tracks_of_their_own() {
        let lef = demo_lef();
        let rules = rules();
        let (mut design, _) = place(&mesh(12), &lef, &with_taps()).unwrap();
        design.nets.truncate(3);
        let terminals = Terminals::of(&design, &lef);
        let empty = WireModel::new(&design, &lef, &terminals, Some(&rules)).unwrap();
        let met2 = empty.layers[2].clone();
        let (x0, y0, x1, y1) = design.core();
        let k = ((x0 + x1) / 2 - met2.track_start) / met2.track_step;
        let x = |track: i64| met2.track_start + track * met2.track_step;
        let row = ((y0 + y1) / 2 - empty.origin.1) / empty.side;
        let from = empty.origin.1 + row * empty.side;
        let stretch =
            ((PITCHES_PER_STRETCH * met2.pitch.max(empty.layers[1].pitch) * design.dbu as f64)
                .round()) as i64;

        // A wire on pins, and two stretches whose routes would have
        // them on its track, free to lie three tracks to either side:
        // the longer takes the nearest free track, the shorter the next
        let room = Some((x(k - 3), x(k + 3)));
        let laid = [
            piece(x(k), from, from + 2 * stretch, None),
            piece(x(k), from, from + stretch, room),
            piece(x(k), from, from + 2 * stretch, room),
        ];
        let model = WireModel::with_wires(&design, &lef, &terminals, Some(&rules), &laid).unwrap();
        let taken = &model.tracks.as_ref().unwrap().taken;
        assert_eq!(taken[0], vec![k as usize]);
        assert_eq!(taken[2], vec![k as usize - 1]);
        assert_eq!(taken[1], vec![k as usize + 1]);

        // So the wire on pins has a neighbour on both sides along the
        // first stretch and on one side along the second
        let wires = model.laid_wires(&laid);
        let square = model.square(x(k), from);
        let (below, above) = (
            model.covered(1, square, false),
            model.covered(3, square, false),
        );
        let near = met2.pitch - met2.width;
        let mut per_um = [0.0; 2];
        for (under, share_under) in [(0, 1.0 - below), (2, below)] {
            for (over, share_over) in [(0, 1.0 - above), (4, above)] {
                if share_under * share_over > 0.0 {
                    let table = rules.table(2, under, over).unwrap();
                    per_um[0] += share_under * share_over * 2.0 * table.side(near);
                    per_um[1] += share_under * share_over * (table.side(near) + table.alone());
                }
            }
        }
        let expected = (per_um[0] + per_um[1]) * stretch as f64 / design.dbu as f64;
        let found = wires[0].as_ref().unwrap().capacitance_ff();
        assert!(close(found, expected), "{found} against {expected}");

        // Without room, wires that their routes lay on one track are
        // taken to lie beside each other: half to each side
        let laid = [
            piece(x(k), from, from + stretch, None),
            piece(x(k), from, from + stretch, None),
            piece(x(k + 60), from, from + stretch, None),
        ];
        let model = WireModel::with_wires(&design, &lef, &terminals, Some(&rules), &laid).unwrap();
        let wires = model.laid_wires(&laid);
        let mut per_um = 0.0;
        for (under, share_under) in [(0, 1.0 - below), (2, below)] {
            for (over, share_over) in [(0, 1.0 - above), (4, above)] {
                if share_under * share_over > 0.0 {
                    let table = rules.table(2, under, over).unwrap();
                    let mut side = 0.5 * table.side(near);
                    // Beyond the half that is taken, the tracks further
                    // out are free
                    side += 0.5 * table.alone();
                    per_um += share_under * share_over * 2.0 * side;
                }
            }
        }
        let expected = per_um * stretch as f64 / design.dbu as f64;
        let found = wires[0].as_ref().unwrap().capacitance_ff();
        assert!(close(found, expected), "{found} against {expected}");
        assert!(found > wires[2].as_ref().unwrap().capacitance_ff());
    }

    #[test]
    fn power_rails_run_the_length_of_every_row_once() {
        let lef = demo_lef();
        let (design, _) = place(&mesh(12), &lef, &with_taps()).unwrap();
        // Each cell draws a ground rail along its bottom and a power rail
        // along its top, 0.48 wide and half outside the cell; rows are
        // turned alternately, so neighbours share a rail
        let rails = WireModel::rails(&design, &lef);
        assert_eq!(rails.len(), design.rows.len() + 1);
        let (x0, y0, x1, y1) = design.core();
        let mut lows: Vec<i64> = Vec::new();
        for (layer, (from, low, to, high)) in &rails {
            assert_eq!(*layer, "met1");
            assert_eq!((*from, *to), (x0, x1));
            assert_eq!(high - low, 480);
            lows.push(*low);
        }
        lows.sort();
        let expected: Vec<i64> = (0..=design.rows.len() as i64)
            .map(|row| y0 + row * 2720 - 240)
            .collect();
        assert_eq!(lows, expected);
        assert_eq!(lows.last().unwrap() + 240, y1);

        // A rail covers the centre lines of the two tracks beside the
        // row's edge (0.17 from it, where the rail reaches 0.24), over
        // its whole length; a shape between two tracks takes one
        let terminals = Terminals::of(&design, &lef);
        let model = WireModel::new(&design, &lef, &terminals, None).unwrap();
        let (mut laid, mut area) = (Laid::default(), Laid::default());
        let rail = rails[1].1;
        let mut on_tracks = Laid::default();
        model.lay_box(&mut laid, &mut on_tracks, 1, rail);
        model.lay_area(&mut area, 1, rail);
        // (no routes: nothing is kept track by track)
        assert!(on_tracks.is_empty());
        let length = (x1 - x0) as f64;
        assert!(close(laid.values().sum::<f64>(), 2.0 * length));
        assert!(close(area.values().sum::<f64>(), 480.0 * length));
        // What it keeps from a wire that crosses it on another layer is
        // the whole of those two tracks, a pitch each
        let step = model.layers[1].track_step;
        let whole = model.whole_tracks(1, rail);
        assert_eq!((whole.0, whole.2), (rail.0, rail.2));
        assert_eq!(whole.3 - whole.1, 2 * step);
        assert!(whole.1 < rail.1 && whole.3 > rail.3);
        // (a box that ends on the edges of its tracks is whole already)
        assert_eq!(model.whole_tracks(1, whole), whole);
        let (mut laid, mut area) = (Laid::default(), Laid::default());
        let track = model.layers[1].track_start + 5 * step;
        let between = (x0, track + 100, x0 + 3000, track + 200);
        model.lay_box(&mut laid, &mut on_tracks, 1, between);
        model.lay_area(&mut area, 1, between);
        assert!(close(laid.values().sum::<f64>(), 3000.0));
        assert!(close(area.values().sum::<f64>(), 300_000.0));
        // A shape that reaches from one track's strip into the next
        // keeps both
        let whole = model.whole_tracks(1, between);
        assert_eq!(whole.3 - whole.1, 2 * step);

        // With the rails and the wires, a quarter of met1's tracks at
        // least are taken in the rows: two tracks of every eight
        let (met1, _) = model.mean_occupancy();
        assert!(met1 > 0.25 && met1 < 0.9, "{met1}");
    }
    #[test]
    fn a_trees_delay_is_each_resistance_times_what_lies_beyond_it() {
        // Driver 0 to pin 1 (100 ohm, 10 fF of wire), from there to pin 2
        // (200 ohm, 20 fF) and to pin 3 (50 ohm, 4 fF); the pins load
        // 2, 3 and 5 fF
        let branch = |from, to, resistance_ohm, capacitance_ff| Branch {
            from,
            to,
            resistance_ohm,
            capacitance_ff,
        };
        let branches = [
            branch(0, 1, 100.0, 10.0),
            branch(1, 2, 200.0, 20.0),
            branch(1, 3, 50.0, 4.0),
        ];
        let delay = elmore_ps(&branches, &[0.0, 2.0, 3.0, 5.0]);
        // Beyond the first branch: half its own wire, pin 1, and all of
        // both branches below with their pins
        let to_1 = 100.0 * (5.0 + 2.0 + (20.0 + 3.0) + (4.0 + 5.0)) * 1e-3;
        let to_2 = to_1 + 200.0 * (10.0 + 3.0) * 1e-3;
        let to_3 = to_1 + 50.0 * (2.0 + 5.0) * 1e-3;
        for (found, expected) in delay.iter().zip([0.0, to_1, to_2, to_3]) {
            assert!((found - expected).abs() < 1e-9, "{delay:?}");
        }
    }
    #[test]
    fn a_driver_sees_the_near_end_and_what_follows_through_the_wire() {
        // One connection: 200 ohm, 20 fF of wire, a 5 fF pin at its end.
        // Half the wire is at the driver; the rest is behind the resistor
        let branches = [Branch {
            from: 0,
            to: 1,
            resistance_ohm: 200.0,
            capacitance_ff: 20.0,
        }];
        let load = pi_load(&branches, &[0.0, 5.0]);
        let near = |a: f64, b: f64| (a - b).abs() < 1e-9;
        assert!(
            near(load.total_ff, 25.0) && near(load.near_ff, 10.0),
            "{load:?}"
        );
        assert!(near(load.far_ff, 15.0) && near(load.ohm, 200.0), "{load:?}");
        // The far end's time constant is 3 ps. Over a whole edge, a slow
        // one charges all of it, an instant one none, one as long as the
        // time constant 1/e of it
        assert!(near(load.charged_ff(0.0, 0.0, 1.0), 10.0));
        assert!((load.charged_ff(3_000.0, 0.0, 1.0) - 25.0).abs() < 0.02);
        assert!(near(
            load.charged_ff(3.0, 0.0, 1.0),
            10.0 + 15.0 * (-1f64).exp()
        ));
        // Up to the middle of the edge the far end has followed less
        // than over the whole of it, and late in the edge more
        let (first_half, whole) = (
            load.charged_ff(30.0, 0.0, 0.5),
            load.charged_ff(30.0, 0.0, 1.0),
        );
        assert!(first_half < whole && whole < load.charged_ff(30.0, 0.5, 1.0));
        assert!(near(
            first_half,
            10.0 + 15.0 * (1.0 - (1.0 - (-5f64).exp()) / 5.0)
        ));
        // No resistance: one capacitor
        let ideal = pi_load(
            &[Branch {
                resistance_ohm: 0.0,
                ..branches[0]
            }],
            &[0.0, 5.0],
        );
        assert!(near(ideal.near_ff, 25.0) && near(ideal.charged_ff(0.0, 0.0, 1.0), 25.0));
    }

    #[test]
    fn a_step_leaves_a_wire_sooner_than_a_slow_ramp() {
        let tau = 40.0;
        // A step: half way after ln 2 time constants, from 20% to 80% in
        // ln 4
        let (delay, slew) = ramp_through(tau, 0.0, Swing::between(0.2, 0.8));
        assert!((delay - tau * 2f64.ln()).abs() < 1e-6, "{delay}");
        assert!((slew - tau * 4f64.ln()).abs() < 1e-6, "{slew}");
        // A ramp much slower than the wire comes out a time constant
        // later, as it went in
        let (delay, slew) = ramp_through(tau, 3_000.0, Swing::between(0.2, 0.8));
        assert!((delay - tau).abs() < 1e-3, "{delay}");
        assert!((slew - 3_000.0).abs() < 1.0, "{slew}");
        // In between, in between
        let (delay, slew) = ramp_through(tau, 60.0, Swing::between(0.2, 0.8));
        assert!(delay > tau * 2f64.ln() && delay < tau, "{delay}");
        assert!(slew > 60.0 && slew < 60.0 + tau * 4f64.ln(), "{slew}");
        // No wire, no change
        assert_eq!(
            ramp_through(0.0, 60.0, Swing::between(0.2, 0.8)),
            (0.0, 60.0)
        );
    }

    #[test]
    fn a_library_that_states_twice_what_it_measures_gets_its_own_figures() {
        // From 30% to 70%, stated as twice that
        let swing = Swing {
            lower: 0.3,
            upper: 0.7,
            derate: 0.5,
        };
        let tau = 40.0;
        // A step: the same delay, and between the two shares the time
        // constant's ln(7/3), stated twice
        let (delay, slew) = ramp_through(tau, 0.0, swing);
        assert!((delay - tau * 2f64.ln()).abs() < 1e-6, "{delay}");
        assert!(
            (slew - 2.0 * tau * (7f64 / 3.0).ln()).abs() < 1e-6,
            "{slew}"
        );
        // A straight edge stated as 3,000 ps takes 3,000 x 0.5 / 0.4 from
        // rail to rail, and comes out of a short wire as it went in
        assert!((swing.ramp(3_000.0) - 3_750.0).abs() < 1e-9);
        assert!((swing.stated(1_500.0) - 3_000.0).abs() < 1e-9);
        let (delay, slew) = ramp_through(tau, 3_000.0, swing);
        assert!((delay - tau).abs() < 1e-3, "{delay}");
        assert!((slew - 3_000.0).abs() < 1.0, "{slew}");
        // The same edge on a library that states what it measures
        // between the same shares is 1,500 ps there
        let plain = Swing::between(0.3, 0.7);
        let (same_delay, measured) = ramp_through(tau, 1_500.0, plain);
        assert!((same_delay - delay).abs() < 1e-9);
        assert!((measured - slew * 0.5).abs() < 1e-9);

        // A cell that is a 100 ps ramp behind 2 kilohms drives 30 fF at
        // its pin and 50 fF behind 3 kilohms: stated by either library,
        // the edge at the pin is the same edge
        let table = |swing: Swing| {
            move |ff: f64| ramp_through(2.0 * ff, swing.stated(100.0 * 0.4), swing).1
        };
        let load = PiLoad {
            total_ff: 80.0,
            near_ff: 30.0,
            far_ff: 50.0,
            ohm: 3000.0,
        };
        let stated = Source::new(swing).slew_into(&load, 55.0, table(swing));
        let measured = Source::new(plain).slew_into(&load, 55.0, table(plain));
        assert!(
            (stated * 0.5 - measured).abs() < 1e-6 * measured,
            "{stated} against {measured}"
        );
        assert!(measured > table(plain)(55.0));
    }

    #[test]
    fn a_cells_edge_on_a_resistive_wire_is_slower_than_its_table_says() {
        let source = Source::new(Swing::between(0.2, 0.8));
        // A cell that is a 100 ps ramp behind 2 kilohms, as its table
        // would show it: the transition into a plain capacitor
        let (ramp, kilohm) = (100.0, 2.0);
        let table = |ff: f64| ramp_through(kilohm * ff, ramp * 0.6, Swing::between(0.2, 0.8)).1;
        // No resistance in the wire: the table's own value, at any load
        let plain = PiLoad {
            total_ff: 80.0,
            near_ff: 80.0,
            far_ff: 0.0,
            ohm: 0.0,
        };
        assert_eq!(source.slew_into(&plain, 80.0, table), table(80.0));

        // 30 fF at the pin and 50 fF behind 3 kilohms: the same cell and
        // net stepped through time, the pin's voltage read at 20% and 80%
        let load = PiLoad {
            total_ff: 80.0,
            near_ff: 30.0,
            far_ff: 50.0,
            ohm: 3000.0,
        };
        let stepped = {
            let (dt, mut near, mut far) = (0.001, 0.0_f64, 0.0_f64);
            let (mut at_20, mut at_80) = (None, None);
            let mut t = 0.0;
            while at_80.is_none() {
                let drive = (t / ramp).min(1.0);
                let into_near = (drive - near) / kilohm - (near - far) / 3.0;
                let into_far = (near - far) / 3.0;
                near += dt * into_near / load.near_ff;
                far += dt * into_far / load.far_ff;
                t += dt;
                if at_20.is_none() && near >= 0.2 {
                    at_20 = Some(t);
                }
                if near >= 0.8 {
                    at_80 = Some(t);
                }
            }
            at_80.unwrap() - at_20.unwrap()
        };
        // Whatever single capacitor the net is taken for, the cell is
        // found again from its table, and the edge comes out the same
        for at_ff in [40.0, 55.0, 80.0] {
            let slew = source.slew_into(&load, at_ff, table);
            assert!(
                (slew - stepped).abs() < 0.002 * stepped,
                "{slew} against {stepped}"
            );
        }
        // The tail through the wire makes it slower than into the
        // capacitor that takes the same charge between the thresholds
        let ramp_at_pin = |ff: f64| table(ff) / 0.6;
        let mut charged = load.total_ff;
        for _ in 0..50 {
            charged = load.charged_ff(ramp_at_pin(charged), 0.2, 0.8);
        }
        assert!(charged > load.near_ff && charged < load.total_ff);
        assert!(
            stepped > table(charged),
            "{stepped} against {}",
            table(charged)
        );

        // A table that does not feel the load has nothing behind its
        // ramp, and no wire reshapes it
        assert_eq!(source.slew_into(&load, 55.0, |_| 75.0), 75.0);
    }

    /// Equal but for the last figures of a sum
    fn nearly(found: f64, expected: f64) -> bool {
        (found - expected).abs() <= 1e-6 * expected.abs().max(1.0)
    }

    #[test]
    fn a_wire_has_a_mean_and_a_spread_to_each_of_its_points() {
        // Two kilohms in a row, 10 fF after each: by hand, the first
        // moments are 1k x 20 = 20 ps and 20 + 1k x 10 = 30 ps, the
        // second 1k x (10 x 20 + 10 x 30) = 500 ps2 and 500 + 1k x 10 x
        // 30 = 800 ps2
        let branch = |from, to| Branch {
            from,
            to,
            resistance_ohm: 1000.0,
            capacitance_ff: 0.0,
        };
        let to = ways(&[branch(0, 1), branch(1, 2)], &[0.0, 10.0, 10.0]);
        assert_eq!(to[0], Way::default());
        assert!(nearly(to[1].mean_ps, 20.0) && nearly(to[2].mean_ps, 30.0));
        // The far end spreads less than its mean: the square root of
        // 2 x 800 - 30 x 30
        assert!(nearly(to[2].spread_ps, 700f64.sqrt()), "{:?}", to[2]);
        // The point on the way spreads more than its mean (2 x 500 - 20
        // x 20 is 600): one time constant, no more
        assert!(nearly(to[1].spread_ps, 20.0), "{:?}", to[1]);
        // The means are Elmore's sums, with a wire's own capacitance too
        let wired = [
            Branch {
                capacitance_ff: 4.0,
                ..branch(0, 1)
            },
            Branch {
                capacitance_ff: 6.0,
                ..branch(1, 2)
            },
        ];
        let loads = [0.0, 10.0, 10.0];
        for (way, elmore) in ways(&wired, &loads).iter().zip(elmore_ps(&wired, &loads)) {
            assert!(nearly(way.mean_ps, elmore), "{way:?} against {elmore}");
            assert!(way.spread_ps <= way.mean_ps);
        }
    }

    /// A source whose current is what is left between a ramp and its
    /// output to the power `power`, and a net of `near` fF at its pin
    /// and `far` fF behind `ohm`, stepped through time a femtosecond at
    /// a go: when the pin and a point a wait and a time constant on
    /// (`way`) pass the shares `levels` of the swing. `ps_per_ff` is the
    /// source's time constant for each femtofarad.
    fn stepped(
        law: Law,
        ramp: f64,
        ps_per_ff: f64,
        (near, far, ohm): (f64, f64, f64),
        way: Way,
        levels: [f64; 3],
    ) -> ([f64; 3], [f64; 3]) {
        let dt = 0.001;
        let (wait, spread) = (way.mean_ps - way.spread_ps, way.spread_ps);
        let (mut pin, mut beyond, mut there) = (0.0_f64, 0.0_f64, 0.0_f64);
        let (mut at_pin, mut at_point) = ([f64::NAN; 3], [f64::NAN; 3]);
        let mut t = 0.0;
        while at_point[2].is_nan() {
            let drive = if ramp > 0.0 { (t / ramp).min(1.0) } else { 1.0 };
            let current = law.share(drive - pin) / ps_per_ff;
            let through = if far > 0.0 {
                (pin - beyond) / (ohm * 1e-3)
            } else {
                0.0
            };
            let next = pin + dt * (current - through) / near;
            if far > 0.0 {
                beyond += dt * through / far;
            }
            let after = there + dt * (pin - there) / spread;
            for (index, level) in levels.iter().enumerate() {
                if at_pin[index].is_nan() && next >= *level {
                    at_pin[index] = t + dt * (level - pin) / (next - pin);
                }
                if at_point[index].is_nan() && after >= *level {
                    at_point[index] = wait + t + dt * (level - there) / (after - there);
                }
            }
            (pin, there) = (next, after);
            t += dt;
        }
        (at_pin, at_point)
    }

    #[test]
    fn a_cell_is_found_again_from_how_its_delay_and_transition_grow() {
        let swing = Swing::between(0.2, 0.8);
        let source = Source::new(swing);
        let levels = [0.2, 0.5, 0.8];
        let nowhere = Way {
            mean_ps: 1.0,
            spread_ps: 1.0,
        };
        // A cell whose current falls off as the power 0.4 of what is
        // left, behind a 60 ps ramp, 2 ps of time constant for each
        // femtofarad: its tables, as a library would hold them
        let (power, ramp, ps_per_ff) = (0.4, 60.0, 2.0);
        let tables = |ff: f64| {
            stepped(
                Law::Power(power),
                ramp,
                ps_per_ff,
                (ff, 0.0, 0.0),
                nowhere,
                levels,
            )
            .0
        };
        let slew_at = |ff: f64| {
            let [lower, _, upper] = tables(ff);
            upper - lower
        };
        let delay_at = |ff: f64| tables(ff)[1];
        // Its delay grows more for each unit of its transition than a
        // resistor's would (0.5), less than a steady current's (0.83)
        let ratio = (delay_at(84.0) - delay_at(80.0)) / (slew_at(84.0) - slew_at(80.0));
        assert!(ratio > 0.6 && ratio < 0.8, "{ratio}");
        // Into a plain capacitor: the table's own value
        let plain = PiLoad {
            total_ff: 80.0,
            near_ff: 80.0,
            far_ff: 0.0,
            ohm: 0.0,
        };
        let edge = source.edge_into(&plain, 80.0, slew_at, Some(delay_at));
        assert_eq!(edge.slew_ps, slew_at(80.0));

        // 30 fF at the pin and 50 fF behind 3 kilohms, and a reader 40 ps
        // down the wire that spreads by 32 ps
        let load = PiLoad {
            total_ff: 80.0,
            near_ff: 30.0,
            far_ff: 50.0,
            ohm: 3000.0,
        };
        let way = Way {
            mean_ps: 40.0,
            spread_ps: 32.0,
        };
        let (at_pin, at_reader) = stepped(
            Law::Power(power),
            ramp,
            ps_per_ff,
            (30.0, 50.0, 3000.0),
            way,
            levels,
        );
        // Whatever single capacitor the net is taken for, the cell is
        // found again from its tables, and its edge at the pin and at
        // the reader come out as stepped: to the part in a thousand its
        // steps and the tables' straight lines are good for
        for at_ff in [45.0, 60.0, 80.0] {
            let mut edge = source.edge_into(&load, at_ff, slew_at, Some(delay_at));
            let (delay, slew) = edge.through(way, swing);
            for (what, found, expected) in [
                ("the pin's transition", edge.slew_ps, at_pin[2] - at_pin[0]),
                ("the wire's delay", delay, at_reader[1] - at_pin[1]),
                ("the reader's transition", slew, at_reader[2] - at_reader[0]),
            ] {
                assert!(
                    (found - expected).abs() < 1e-3 * expected,
                    "{what} at {at_ff} fF: {found} against {expected}"
                );
            }
        }
        // The edge still bends where it passes its middle, so the wire
        // holds it up for longer than it would a straight edge of the
        // same transition time, which no wire holds up for longer than
        // its mean
        let delay = at_reader[1] - at_pin[1];
        let straight = Transition::straight(at_pin[2] - at_pin[0]).through(way, swing);
        assert!(straight.0 <= way.mean_ps, "{straight:?}");
        assert!(delay > straight.0 + 1.0, "{delay} against {straight:?}");

        // Taken for a resistor (no delay to tell by), the same cell
        // would end its edge in a longer tail than it has, and the wire
        // would seem to hold that edge up for longer still
        let mut resistor = source.edge_into(&load, 60.0, slew_at, None::<fn(f64) -> f64>);
        assert!(resistor.slew_ps > 1.02 * (at_pin[2] - at_pin[0]));
        assert!(resistor.through(way, swing).0 > delay + 0.3);
    }

    #[test]
    fn an_edge_through_a_wire_waits_and_then_follows_one_time_constant() {
        let swing = Swing::between(0.2, 0.8);
        let way = Way {
            mean_ps: 40.0,
            spread_ps: 25.0,
        };
        // A step comes out after the wait and ln 2 of the time constant,
        // as sharp as the time constant leaves it
        let (delay, slew) = Transition::straight(0.0).through(way, swing);
        assert!(nearly(delay, 15.0 + 25.0 * 2f64.ln()), "{delay}");
        assert!(nearly(slew, 25.0 * 4f64.ln()), "{slew}");
        // A slow straight edge after the mean, whatever the spread, and
        // as it went in
        for spread_ps in [0.0, 25.0, 40.0] {
            let way = Way { spread_ps, ..way };
            let (delay, slew) = Transition::straight(3_000.0).through(way, swing);
            assert!((delay - 40.0).abs() < 1e-3, "{delay}");
            assert!((slew - 3_000.0).abs() < 1.0, "{slew}");
        }
        // No wire, no delay
        let here = Way::default();
        assert_eq!(Transition::straight(60.0).through(here, swing), (0.0, 60.0));
    }

    #[test]
    fn an_edge_at_its_latest_ends_as_the_slower_reading_of_its_tables() {
        let swing = Swing::between(0.2, 0.8);
        let source = Source::new(swing);
        let levels = [0.2, 0.5, 0.8];
        let nowhere = Way {
            mean_ps: 1.0,
            spread_ps: 1.0,
        };
        // A cell that is a transistor: its current steady until 0.6 of
        // the swing is left and falling off from there, 2 ps of time
        // constant for each femtofarad, behind a ramp of 120 ps (long
        // enough to tell in the transition: a transistor's does not
        // feel a ramp that is over before its lower threshold)
        let (law, ramp, ps_per_ff) = (Law::Transistor(0.6), 120.0, 2.0);
        let tables = |ff: f64| stepped(law, ramp, ps_per_ff, (ff, 0.0, 0.0), nowhere, levels).0;
        let slew_at = |ff: f64| {
            let [lower, _, upper] = tables(ff);
            upper - lower
        };
        let delay_at = |ff: f64| tables(ff)[1];
        // Into a plain capacitor either reading is the table's own value
        let plain = PiLoad {
            total_ff: 80.0,
            near_ff: 80.0,
            far_ff: 0.0,
            ohm: 0.0,
        };
        let edge = source.latest_into(&plain, 80.0, slew_at, delay_at, None);
        assert_eq!(edge.slew_ps, slew_at(80.0));

        let load = PiLoad {
            total_ff: 80.0,
            near_ff: 30.0,
            far_ff: 50.0,
            ohm: 3000.0,
        };
        let way = Way {
            mean_ps: 40.0,
            spread_ps: 32.0,
        };
        let (at_pin, at_reader) = stepped(law, ramp, ps_per_ff, (30.0, 50.0, 3000.0), way, levels);
        let mut smooth = source.edge_into(&load, 80.0, slew_at, Some(delay_at));
        let mut latest = source.latest_into(&load, 80.0, slew_at, delay_at, None);
        // The tables read as a current that falls off smoothly end the
        // edge sooner than the transistor does behind the wire; read as
        // a transistor's, they find the cell again, at the pin and at
        // the reader
        assert!(smooth.slew_ps < 0.99 * latest.slew_ps, "{smooth:?}");
        let (sooner, shorter) = smooth.through(way, swing);
        let (delay, slew) = latest.through(way, swing);
        for (what, found, expected) in [
            (
                "the pin's transition",
                latest.slew_ps,
                at_pin[2] - at_pin[0],
            ),
            ("the reader's transition", slew, at_reader[2] - at_reader[0]),
        ] {
            assert!(
                (found - expected).abs() < 2e-3 * expected,
                "{what}: {found} against {expected}"
            );
        }
        assert!(shorter < slew, "{shorter} against {slew}");
        // The delay the wire adds stays the first reading's
        assert_eq!(delay, sooner);

        // A cell whose current does fall off smoothly keeps the edge
        // that reading gives it where the transistor's would end sooner
        let tables = |ff: f64| {
            stepped(
                Law::Power(0.3),
                ramp,
                ps_per_ff,
                (ff, 0.0, 0.0),
                nowhere,
                levels,
            )
            .0
        };
        let slew_at = |ff: f64| {
            let [lower, _, upper] = tables(ff);
            upper - lower
        };
        let delay_at = |ff: f64| tables(ff)[1];
        let smooth = source.edge_into(&load, 80.0, slew_at, Some(delay_at));
        let latest = source.latest_into(&load, 80.0, slew_at, delay_at, None);
        assert!(latest.slew_ps >= smooth.slew_ps, "{latest:?} {smooth:?}");
    }

    #[test]
    fn a_cell_under_a_light_load_ends_its_edge_as_its_tables_say_where_it_is_alone() {
        let swing = Swing::between(0.2, 0.8);
        let source = Source::new(swing);
        // A strong clock buffer (IHP's sg13g2_buf_16) as a circuit
        // simulation has it into one capacitor: its delay and its
        // transition in picoseconds at six loads, behind the edge its
        // input has on a clock net and behind the sharpest edge its
        // library is given for; then the same cell into 51 fF at its
        // pin and 301 fF behind 220 ohm (50 fF and 295 fF falling): the
        // transition at the far capacitor.
        let given = [100.0, 218.0, 352.0, 600.0, 1000.0, 2400.0];
        struct Measured {
            delay: [f64; 6],
            slew: [f64; 6],
            sharp_delay: [f64; 6],
            sharp_slew: [f64; 6],
            net: (f64, f64, f64),
            at_far: f64,
        }
        let rising = Measured {
            delay: [96.7, 117.7, 141.2, 184.1, 253.2, 494.2],
            slew: [34.0, 62.5, 95.6, 157.4, 257.3, 607.0],
            sharp_delay: [65.1, 86.3, 109.6, 152.5, 221.5, 462.4],
            sharp_slew: [33.6, 62.4, 95.6, 157.4, 257.3, 607.0],
            net: (51.0, 301.0, 220.0),
            at_far: 152.8,
        };
        let falling = Measured {
            delay: [89.7, 107.9, 127.0, 161.5, 216.6, 408.5],
            slew: [30.2, 51.0, 75.1, 120.4, 194.4, 453.9],
            sharp_delay: [71.8, 89.9, 109.0, 143.5, 198.5, 390.4],
            sharp_slew: [30.2, 50.9, 75.1, 120.4, 194.4, 453.9],
            net: (50.0, 295.0, 220.0),
            at_far: 125.1,
        };
        // A table as a library is read: a straight line between loads
        let between = |values: [f64; 6], ff: f64| {
            let upper = given
                .partition_point(|at| *at < ff)
                .clamp(1, given.len() - 1);
            let part = (ff - given[upper - 1]) / (given[upper] - given[upper - 1]);
            values[upper - 1] + part * (values[upper] - values[upper - 1])
        };
        for measured in [rising, falling] {
            let (near, far, ohm) = measured.net;
            let load = PiLoad {
                total_ff: near + far,
                near_ff: near,
                far_ff: far,
                ohm,
            };
            // One capacitor behind one resistor: its time constant is
            // the wire's mean and its spread
            let way = Way {
                mean_ps: ohm * far * 1e-3,
                spread_ps: ohm * far * 1e-3,
            };
            let slew_at = |ff: f64| between(measured.slew, ff);
            let delay_at = |ff: f64| between(measured.delay, ff);
            let mut at_ff = load.total_ff;
            for _ in 0..32 {
                at_ff = load.charged_ff(swing.ramp(slew_at(at_ff)), swing.lower, swing.upper);
            }
            // Under this load the cell's edge is over in the time its
            // inside takes: read there alone, the tables have the edge
            // through the wire a tenth too sharp
            let mut at_the_load = source.latest_into(&load, at_ff, slew_at, delay_at, None);
            let (sooner, sharp) = at_the_load.through(way, swing);
            assert!(
                sharp < 0.95 * measured.at_far,
                "{sharp} against {}",
                measured.at_far
            );
            // Where the cell is alone they tell how its current falls
            // off, and the edge is no sharper than the circuit's
            let alone = Source::alone(
                given[5],
                |ff| between(measured.sharp_slew, ff),
                |ff| between(measured.sharp_delay, ff),
            );
            let mut latest = source.latest_into(&load, at_ff, slew_at, delay_at, alone);
            let (delay, slew) = latest.through(way, swing);
            assert!(
                slew >= measured.at_far && slew < 1.1 * measured.at_far,
                "{slew} against {}",
                measured.at_far
            );
            assert!(latest.slew_ps >= at_the_load.slew_ps);
            // The delay the wire adds stays the first reading's
            assert_eq!(delay, sooner);
            // Under a heavy load the two are one reading
            let heavy = PiLoad {
                total_ff: 2000.0,
                near_ff: 300.0,
                far_ff: 1700.0,
                ohm,
            };
            let way = Way {
                mean_ps: ohm * 1700.0 * 1e-3,
                spread_ps: ohm * 1700.0 * 1e-3,
            };
            let sharp_slew = |ff: f64| between(measured.sharp_slew, ff);
            let sharp_delay = |ff: f64| between(measured.sharp_delay, ff);
            let mut before = source.latest_into(&heavy, 2000.0, sharp_slew, sharp_delay, None);
            let mut now = source.latest_into(&heavy, 2000.0, sharp_slew, sharp_delay, alone);
            let (before, now) = (before.through(way, swing).1, now.through(way, swing).1);
            assert!(
                (now - before).abs() < 2e-3 * before,
                "{now} against {before}"
            );
        }
    }

    #[test]
    fn a_transistor_into_a_capacitor_is_as_it_can_be_worked_out() {
        // No ramp, a reach of half the swing: steady to the middle, in
        // half a time constant, and from there what is left runs down as
        // the integral of 1 / (z (2 - z)) says: to 0.2 left (z = 0.4) in
        // another quarter of ln 4
        let levels = [0.2, 0.5, 0.8];
        let found = into_capacitor(Law::Transistor(0.5), 0.0, levels);
        for (found, expected) in found.iter().zip([0.2, 0.5, 0.5 + 4.0_f64.ln() / 4.0]) {
            assert!(nearly(*found, expected), "{found} against {expected}");
        }
        // A step's end is where what is left and the current it leaves
        // add up to the room there is, above the reach and below it
        for reach in [0.3, 0.65, 1.5] {
            let law = Law::Transistor(reach);
            for (weight, room) in [(0.01, 0.9), (0.2, 0.5), (0.5, 0.05), (3.0, 1.0)] {
                let share = law.settles(weight, room);
                let left = room - weight * share;
                assert!(left >= 0.0, "{left}");
                assert!(
                    nearly(law.share(left), share),
                    "reach {reach}, weight {weight}, room {room}: {share}"
                );
            }
            // The current is the share it is where that much is left
            for rate in [0.1, 0.5, 0.9] {
                let left = law.pace(rate);
                assert!(left >= 1.0 || nearly(law.share(left), rate), "{rate}");
            }
        }
        // Behind a long ramp a transistor keeps pace with it as any
        // source does: its transition is the ramp's
        let [lower, _, upper] = into_capacitor(Law::Transistor(0.5), 1e3, levels);
        assert!(nearly((upper - lower) / 600.0, 1.0), "{lower} {upper}");
    }

    #[test]
    fn a_source_into_a_capacitor_is_tabulated_as_it_can_be_worked_out() {
        let levels = [0.2, 0.5, 0.8];
        // A resistor behind a step: the logarithms
        for (found, level) in into_capacitor(Law::Power(1.0), 0.0, levels)
            .iter()
            .zip(levels)
        {
            assert!((found + (1.0 - level).ln()).abs() < 1e-9, "{found}");
        }
        // The square root of what is left: 2 (1 - sqrt(left))
        for (found, level) in into_capacitor(Law::Power(0.5), 0.0, levels)
            .iter()
            .zip(levels)
        {
            assert!(
                (found - 2.0 * (1.0 - (1.0 - level).sqrt())).abs() < 1e-9,
                "{found}"
            );
        }
        // A resistor behind a ramp: as a ramp through one time constant
        let swing = Swing::between(0.2, 0.8);
        for length in [0.3, 2.0, 30.0] {
            let [lower, middle, upper] = into_capacitor(Law::Power(1.0), length, levels);
            let (delay, slew) = ramp_through(1.0, length * 0.6, swing);
            assert!((upper - lower - slew).abs() < 1e-6 * slew, "{length}");
            assert!((middle - length / 2.0 - delay).abs() < 1e-6, "{length}");
        }
        // A ramp far longer than the time constant comes out as it went
        // in, whatever the power
        let [lower, _, upper] = into_capacitor(Law::Power(0.3), 1e3, levels);
        assert!((upper - lower - 600.0).abs() < 0.01, "{}", upper - lower);
    }

    #[test]
    fn a_piece_that_crosses_covers_to_the_end_of_its_cell_wherever_that_lies() {
        let lef = demo_lef();
        let rules = rules();
        let (mut design, _) = place(&mesh(12), &lef, &with_taps()).unwrap();
        design.nets.truncate(1);
        let terminals = Terminals::of(&design, &lef);
        let empty = WireModel::new(&design, &lef, &terminals, Some(&rules)).unwrap();
        let (met2, met3) = (empty.layers[2].clone(), empty.layers[3].clone());
        assert!(!met2.horizontal && met3.horizontal);
        let (x0, y0, x1, y1) = design.core();
        let stretch =
            ((PITCHES_PER_STRETCH * met2.pitch.max(empty.layers[1].pitch) * design.dbu as f64)
                .round()) as i64;
        // A met3 wire that ends exactly where one stretch of the layers'
        // lists of pieces ends and the next begins
        let edge = empty.origin.0 + ((x0 + x1) / 2 - empty.origin.0) / stretch * stretch;
        let y = met3.track_start
            + (((y0 + y1) / 2 - met3.track_start) / met3.track_step) * met3.track_step;
        let laid = [
            straight(3, true, y, edge - 3 * stretch, edge).map(|wire| LaidWire {
                drawn: true,
                ..wire
            }),
        ];
        let model = WireModel::with_wires(&design, &lef, &terminals, Some(&rules), &laid).unwrap();
        // Its last cell, a wire's width long, reaches beyond its end:
        // a line up met2 there has it over it, and one beyond the cell
        // has not
        let width = (met3.width * design.dbu as f64).round() as i64;
        let end = (edge.div_euclid(width) + 1) * width;
        assert!(end > edge);
        let over = |line: i64| {
            model
                .cover_on(2, false, line, (y - 4 * width, y + 4 * width))
                .iter()
                .any(|&(_, _, _, over)| over == Some(3))
        };
        assert!(over(edge - 1) && over(edge) && over(end - 1));
        assert!(!over(end));
    }

    #[test]
    fn a_drawn_piece_weighs_on_the_pieces_that_run_its_way_on_the_layers_over_it() {
        let lef = demo_lef();
        let rules = rules();
        let (mut design, _) = place(&mesh(12), &lef, &with_taps()).unwrap();
        design.nets.truncate(5);
        let terminals = Terminals::of(&design, &lef);
        let empty = WireModel::new(&design, &lef, &terminals, Some(&rules)).unwrap();
        let (met1, met2, met3) = (
            empty.layers[1].clone(),
            empty.layers[2].clone(),
            empty.layers[3].clone(),
        );
        assert!(met1.horizontal && !met2.horizontal && met3.horizontal);
        let dbu = design.dbu as f64;
        let (half1, half3) = (
            (met1.width * dbu / 2.0).round() as i64,
            (met3.width * dbu / 2.0).round() as i64,
        );
        let (x0, y0, x1, y1) = design.core();
        let y1_of = |track: i64| met1.track_start + track * met1.track_step;
        let y3 = |track: i64| met3.track_start + track * met3.track_step;
        // The met3 track a line across met3 is in: a wire on a track
        // has its lower edge in it
        let on3 = |edge: i64| empty.track_of_edge(3, true, edge);
        assert_eq!(on3(y3(5) - half3), 5);
        assert_eq!(on3(y3(5) - half3 - 1), 4);
        let drawn = |layer: usize, horizontal: bool, at: i64, a: i64, b: i64| {
            straight(layer, horizontal, at, a, b).map(|wire| LaidWire {
                drawn: true,
                ..wire
            })
        };
        let weigh = |laid: &[Option<LaidWire>]| -> Vec<f64> {
            let model =
                WireModel::with_wires(&design, &lef, &terminals, Some(&rules), laid).unwrap();
            model
                .laid_wires(laid)
                .iter()
                .map(|wire| wire.as_ref().map_or(0.0, NetWire::capacitance_ff))
                .collect()
        };
        // What the wires have with a lower one there that they have not
        // without it
        let gained = |laid: &[Option<LaidWire>], lower: usize| -> Vec<f64> {
            let mut without = laid.to_vec();
            without[lower] = None;
            weigh(laid)
                .iter()
                .zip(weigh(&without))
                .map(|(with, without)| with - without)
                .collect()
        };
        // The rules' figure for a met1 piece and a met3 piece on a
        // track, by the sideways gap between their edges
        let rate = |low: i64, high: i64, track: i64| {
            let (under, over) = (y3(track) - half3, y3(track) + half3);
            let gap = (under - high).max(low - over).max(0);
            rules.diagonal(1, 3, gap as f64 / dbu)
        };
        let um = |a: i64, b: i64| (b - a) as f64 / dbu;
        let within = |a: f64, b: f64| (a - b).abs() < 1e-9;

        // The rails on met1, from the lowest up
        let mut rails: Vec<(i64, i64)> = WireModel::rails(&design, &lef)
            .into_iter()
            .filter(|(layer, _)| *layer == met1.name)
            .map(|(_, shape)| (shape.1, shape.3))
            .collect();
        rails.sort_unstable();
        let (below, above) = rails
            .windows(2)
            .map(|pair| (pair[0], pair[1]))
            .find(|(below, _)| below.0 > (y0 + y1) / 2)
            .expect("two rails above the middle of the core");

        // A met1 wire between two rails. On met3 a wire one track up
        // from where it lies for half its length, and one two tracks up
        // for all of it: it weighs on the nearer for the length they
        // share, and on the other for the rest. It has a rail beside it
        // on each side, and so counts once. So little is the upper
        // wires' to ground, and the lower wire has nothing from them.
        let y = y1_of((below.1 - met1.track_start) / met1.track_step + 3);
        assert!(y - half1 > below.1 && y + half1 < above.0);
        let (low, high) = (y - half1, y + half1);
        let under = on3(low);
        let from = x0 + (x1 - x0) / 4;
        let to = from + 4 * met3.track_step;
        let middle = (from + to) / 2;
        let laid = [
            drawn(1, true, y, from, to),
            drawn(3, true, y3(under + 1), from, middle),
            drawn(3, true, y3(under + 2), from, to),
            // and one over the lower rail, which has all the rail gives
            drawn(3, true, y3(on3(below.0)), from, to),
        ];
        let (near, far) = (
            rate(low, high, under + 1) * um(from, middle),
            rate(low, high, under + 2) * um(middle, to),
        );
        assert!(near > 0.0 && far > 0.0 && near < COUPLING_FF);
        let found = gained(&laid, 0);
        assert!(within(found[1], near), "{} against {near}", found[1]);
        assert!(within(found[2], far), "{} against {far}", found[2]);
        // A rail weighs on the wire over it where a net's piece is
        // beside the rail on its upper side: here, for the length of
        // the met1 wire, and not without it
        let from_rail = rate(below.0, below.1, on3(below.0)) * um(from, to);
        assert!(from_rail > 0.0);
        assert!(
            within(found[3], from_rail),
            "{} against {from_rail}",
            found[3]
        );

        // Below the lowest rail a wire has nothing on its lower side
        // and counts twice. Long enough, what it has to the wire over
        // it is between the two nets and weighs on both. A met2 wire
        // that crosses between them keeps its whole track from that.
        let lowest = rails[0];
        let y = y1_of((lowest.0 - met1.track_start) / met1.track_step - 2);
        assert!(y - half1 > 0 && y + half1 < lowest.0);
        let (low, high) = (y - half1, y + half1);
        let under = on3(low);
        let per_um = rate(low, high, under);
        let length = ((COUPLING_FF / per_um + 2.0) * dbu).round() as i64;
        let (from, to) = (x0 + met3.track_step, x0 + met3.track_step + length);
        assert!(to < x1);
        let laid = [
            drawn(1, true, y, from, to),
            drawn(3, true, y3(under), from, to),
        ];
        let found = gained(&laid, 0);
        let each = per_um * um(from, to);
        assert!(each >= COUPLING_FF);
        assert!(
            within(found[1], 2.0 * each),
            "{} against {each} twice",
            found[1]
        );
        let upper = gained(&laid, 1);
        assert!(
            within(upper[0], 2.0 * each),
            "{} against {each} twice",
            upper[0]
        );

        let x = met2.track_start
            + (((from + to) / 2 - met2.track_start) / met2.track_step) * met2.track_step;
        let mut crossed = laid.to_vec();
        crossed.push(drawn(
            2,
            false,
            x,
            y - 4 * met1.track_step,
            y3(under) + 4 * met3.track_step,
        ));
        let model =
            WireModel::with_wires(&design, &lef, &terminals, Some(&rules), &crossed).unwrap();
        let kept: i64 = model
            .taken_on(2, true, low, (from, to))
            .iter()
            .map(|&(a, b)| b - a)
            .sum();
        assert_eq!(kept, met2.track_step);
        let found = gained(&crossed, 0);
        // (each part of the wire now less than a coupling, or not:
        // the upper wire has it either way)
        let left = per_um * (um(from, to) - kept as f64 / dbu);
        assert!(
            within(found[1], 2.0 * left),
            "{} against {left} twice",
            found[1]
        );
    }

    #[test]
    fn the_pad_of_a_via_of_the_power_grid_covers_nothing() {
        let lef = demo_lef();
        let rules = rules();
        let options = FloorplanOptions {
            power: Some(Default::default()),
            ..with_taps()
        };
        let (mut design, _) = place(&mesh(12), &lef, &options).unwrap();
        design.nets.truncate(1);
        // Where a strap up the core meets one along it, with a pad on
        // met2 made to reach four tracks beyond the strap on each side
        let pitch = design.to_dbu(lef.layers[2].pitch.0);
        let grid = design.power.as_mut().expect("a grid is laid");
        let strap = grid
            .wires
            .iter()
            .find(|wire| !wire.rail && wire.layer == "met2")
            .expect("a strap on met2")
            .shape;
        let join = grid
            .joins
            .iter()
            .find(|join| {
                join.at.0 > strap.0
                    && join.at.0 < strap.2
                    && grid.vias[join.via]
                        .shapes
                        .iter()
                        .any(|(layer, _)| layer == "met3")
            })
            .expect("the strap meets one on met3");
        let join = *join;
        for (layer, shape) in &mut grid.vias[join.via].shapes {
            if layer == "met2" {
                shape.0 -= 4 * pitch;
                shape.2 += 4 * pitch;
            }
        }
        let (wires, pads): (Vec<_>, Vec<_>) = grid_metal(&design, &lef)
            .into_iter()
            .partition(|&(_, _, wire)| wire);
        let grid = design.power.as_ref().unwrap();
        assert_eq!(wires.len(), grid.wires.len());
        assert!(pads
            .iter()
            .any(|&(layer, shape, _)| layer == "met2" && shape.0 < strap.0 - 3 * pitch));
        // The pads are still metal to keep off
        assert_eq!(power_metal(&design, &lef).len(), wires.len() + pads.len());

        let terminals = Terminals::of(&design, &lef);
        let (x, y) = join.at;
        let laid = [
            straight(3, true, y + 20 * pitch, x - 8 * pitch, x + 8 * pitch).map(|wire| LaidWire {
                drawn: true,
                ..wire
            }),
        ];
        let model = WireModel::with_wires(&design, &lef, &terminals, Some(&rules), &laid).unwrap();
        // Over a line on met1 through the place, met2 is there for the
        // tracks the strap touches and no further
        let (left, _, right, _) = model.whole_tracks(2, strap);
        assert!(left > x - 2 * pitch && right < x + 2 * pitch);
        let mut over: Vec<(i64, i64)> = Vec::new();
        for (a, b, _, above) in model.cover_on(1, true, y, (x - 6 * pitch, x + 6 * pitch)) {
            if above == Some(2) {
                match over.last_mut() {
                    Some(last) if last.1 == a => last.1 = b,
                    _ => over.push((a, b)),
                }
            }
        }
        assert_eq!(over, vec![(left, right)]);
    }
}
