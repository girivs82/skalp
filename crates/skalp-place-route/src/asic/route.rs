//! Global routing: which way each net goes, and whether the wires fit
//!
//! Placement puts the cells where their nets are short; whether those
//! nets can then be wired is a question of room. Every routing layer has
//! so many tracks, some of them taken by the cells' own metal and the
//! power rails, and where many nets want to cross the same stretch there
//! may be fewer tracks than wires. Global routing answers that before
//! any wire is drawn exactly: it divides the chip into a grid of cells
//! some tracks wide, counts the tracks that cross from each grid cell to
//! the next on each layer, and finds every net a way over the grid, so
//! that no crossing carries more nets than it has tracks.
//!
//! - **The grid.** A grid cell is [`RouteOptions::tracks`] pitches of the
//!   lowest routing layer on a side. A layer's wires run one way (LEF's
//!   preferred direction), so on a layer a net moves between grid cells
//!   along that direction only; between layers it moves within a grid
//!   cell, through a via. Layers the cells' signal pins are on, and those
//!   below, are the cells' own: nets leave them at once and are routed
//!   above (see [`Lef::route_layers`]).
//! - **Room.** A track crosses from one grid cell to the next when no
//!   metal that is there before routing (the cells' own, the rails and
//!   the power grid: see [`fixed_metal`]) comes
//!   nearer to it than a wire may, between the middles of the two cells.
//!   The crossing's capacity is the number of such tracks.
//! - **Pins and vias.** A net reaches a pin below the routed layers by a
//!   via whose pad lies on the nearest track of the lowest routed layer,
//!   over the pin; a port's metal lies where the floorplan drew it. Such
//!   a landing keeps other nets off its track like any metal, so it is
//!   taken out of the crossing's tracks before routing. The net itself
//!   runs on from its landing along that track and is not counted there
//!   again, where the track is clear from the landing to the middle of
//!   the next grid cell; where another net's landing or other metal is
//!   in its way on that track, it has to change tracks and takes one
//!   like any other net. A via anywhere else leaves a pad on a track of
//!   each of its two layers, somewhere in its grid cell: on the half
//!   towards one
//!   neighbour or the half towards the other, so it takes half a track,
//!   as an expectation, of each of the two crossings beside it, except
//!   of one the net's own wire goes over (the pad is that wire's end).
//! - **Wire inside a grid cell.** Pins of one net in the same grid cell
//!   are joined there, whatever way the net then takes, and what joins
//!   them is in the way of other nets. Along the lowest routed layer
//!   the piece runs on from one pin's landing on its track; across that
//!   layer's tracks it is a jog on the same layer where the pins are at
//!   most two tracks apart, and a piece on the layer above where they
//!   are farther (the choice that is in the way on fewer tracks, the
//!   jog among equals since it needs no vias). A wire that comes over a
//!   crossing ends somewhere before the middle of the next grid cell,
//!   anywhere with equal chance; a piece counts against the crossing
//!   with the chance that such a wire comes as far as it lies, for
//!   every track it is on there.
//! - **Ways.** A net's ends are joined one after another, each by the
//!   cheapest way from what is joined already (Dijkstra's search over
//!   grid cells and layers). A step costs its length, a via costs
//!   [`RouteOptions::via`] steps, and a crossing that is full costs more:
//!   by how far over it would be now, and by how often it has been over
//!   before. Nets through crossings that are over are taken up and
//!   routed again against those prices, round after round, until nothing
//!   is over or the rounds run out (negotiated congestion, as PathFinder
//!   does it for FPGAs). What is still over then is reported: the
//!   placement does not fit its wires there.
//!
//! The result says where each net goes ([`Routed::guides`] writes it as
//! the route guides a detailed router follows), how full each layer is,
//! and where it is over.
//!
//! It also says what each wire is made of ([`Routed::wires`]): the
//! stretches on each layer and the vias between a net's driver and each
//! of its pins, from which its resistance and capacitance are weighed
//! and the design is timed again ([`super::timing::analyze_routed`]).
//!
//! Not done: timing as a cost (every net takes its cheapest
//! way by length and room).

use super::design::{Design, NetPin, Terminals};
use super::lef::{Direction, Lef};
use super::wires::{corner_runs, driver_of, fixed_metal, LaidWire, Link, Run, WireModel};
use super::{AsicError, Result};
use crate::collections::HashMap;
use std::cmp::Reverse;
use std::collections::BinaryHeap;
use std::fmt::Write as _;

/// How nets are routed
#[derive(Debug, Clone, Copy, PartialEq)]
pub struct RouteOptions {
    /// Pitches of the lowest routing layer to a side of a grid cell
    pub tracks: usize,
    /// What a via costs, in steps from one grid cell to the next. By
    /// default the wire its pads take up: a pitch of track on each of
    /// its two layers. (A via is not worth more wire than that: it has
    /// next to no capacitance, and its resistance delays what is beyond
    /// it by far less than a step of wire loads the driver. Priced at a
    /// whole step, routes went round to save vias, and many-pin nets
    /// came out longer than a detailed router lays them.)
    pub via: f64,
    /// Rounds of taking up and routing again the nets through crossings
    /// that are over
    pub rounds: usize,
    /// How much of the way from the net's driver to where a branch
    /// leaves what is routed counts against that branch, beside the
    /// branch's own length, for a net that is given no weight of its
    /// own ([`route_weighted`]). Nothing by default: each branch joins
    /// the nearest routed piece of its net, for the least wire.
    pub path: f64,
}

impl Default for RouteOptions {
    fn default() -> Self {
        RouteOptions {
            tracks: 15,
            via: 2.0 / 15.0,
            rounds: 40,
            path: 0.0,
        }
    }
}

/// One layer of the routing grid
#[derive(Debug, Clone)]
pub struct GridLayer {
    pub name: String,
    pub horizontal: bool,
    /// Nets are routed on it (it is above the cells' own layers)
    pub routed: bool,
    /// Per crossing: the tracks that cross, and the nets routed over it
    pub capacity: Vec<u32>,
    pub usage: Vec<u32>,
    /// Per crossing: the half tracks that the pads of other nets' vias
    /// are expected to take there (see the module's text on vias)
    pub pads: Vec<u32>,
    /// Per crossing: the half tracks taken by wire that stays inside
    /// the grid cells beside it, joining pins of one net there (see the
    /// module's text), at most all the crossing has
    pub local: Vec<u32>,
}

/// A place on the grid: layer, column, row
pub type Place = (usize, usize, usize);

/// The way of one net: steps between neighbouring places, each either
/// along a layer or through a via, and where its ends are
#[derive(Debug, Clone, Default, PartialEq)]
pub struct NetRoute {
    pub steps: Vec<(Place, Place)>,
    /// Each end's grid cell, the layer its pin is on, and the place its
    /// route starts from
    pub ends: Vec<(usize, Place)>,
    /// The crossings (layer and index) its own landings are on where
    /// the landing's track is clear from there to the next grid cell:
    /// there its wire runs on that track and is not counted
    pub own: Vec<(usize, usize)>,
    /// All the crossings its landings are on: a via of the net beside
    /// one has the landing for its pad
    pub lands: Vec<(usize, usize)>,
}

/// A design's nets routed over the grid
#[derive(Debug, Clone)]
pub struct Routed {
    /// The grid: lower left corner, side of a cell (database units),
    /// columns and rows
    pub origin: (i64, i64),
    pub side: i64,
    pub columns: usize,
    pub rows: usize,
    pub layers: Vec<GridLayer>,
    /// Per net of the design; `None` for a net with fewer than two ends
    pub nets: Vec<Option<NetRoute>>,
    /// Rounds of routing again that were needed
    pub rounds: usize,
    dbu: i64,
    die: (i64, i64, i64, i64),
}

/// What routing came to on one layer
#[derive(Debug, Clone, PartialEq)]
pub struct LayerUse {
    pub name: String,
    /// Wire on the layer, in microns (steps between grid cells; a net's
    /// steps over its own landings count here, not in `usage`)
    pub wire_um: f64,
    /// Tracks over all crossings, and the tracks taken over all
    /// crossings: by nets' wires, and by the pads of vias (two halves to
    /// a track)
    pub capacity: u64,
    pub usage: u64,
    /// Nets beyond the tracks, over all crossings that are over
    pub overflow: u64,
    /// The fullest crossing: nets over tracks
    pub fullest: f64,
}

impl GridLayer {
    /// What is taken of a crossing, in half tracks: a wire takes a
    /// track, a via's pad beside the crossing half of one, and wire
    /// inside the grid cells beside it what it comes to there
    fn halves(&self, index: usize) -> u32 {
        2 * self.usage[index] + self.pads[index] + self.local[index]
    }

    /// Crossings along a row (horizontal layer) or up a column
    fn crossings(horizontal: bool, columns: usize, rows: usize) -> usize {
        if horizontal {
            columns.saturating_sub(1) * rows
        } else {
            columns * rows.saturating_sub(1)
        }
    }
}

impl Routed {
    /// Use of every routed layer
    pub fn layer_use(&self) -> Vec<LayerUse> {
        let um = self.side as f64 / self.dbu as f64;
        // Wire is every step of every net, also those on a net's own
        // landing tracks, which take no room
        let mut steps = vec![0usize; self.layers.len()];
        for net in self.nets.iter().flatten() {
            for (a, b) in &net.steps {
                if a.0 == b.0 {
                    steps[a.0] += 1;
                }
            }
        }
        self.layers
            .iter()
            .zip(steps)
            .filter(|(layer, _)| layer.routed)
            .map(|(layer, steps)| {
                let mut used = LayerUse {
                    name: layer.name.clone(),
                    wire_um: steps as f64 * um,
                    capacity: 0,
                    usage: 0,
                    overflow: 0,
                    fullest: 0.0,
                };
                let mut halves = 0u64;
                for (index, &capacity) in layer.capacity.iter().enumerate() {
                    let taken = layer.halves(index);
                    used.capacity += u64::from(capacity);
                    halves += u64::from(taken);
                    used.overflow += u64::from(taken.saturating_sub(2 * capacity).div_ceil(2));
                    if taken > 0 {
                        let full = f64::from(taken) / f64::from(2 * capacity.max(1));
                        let full = if capacity == 0 { f64::INFINITY } else { full };
                        used.fullest = used.fullest.max(full);
                    }
                }
                used.usage = halves.div_ceil(2);
                used
            })
            .collect()
    }

    /// Nets beyond the tracks, over all crossings of all layers
    pub fn overflow(&self) -> u64 {
        self.layer_use().iter().map(|layer| layer.overflow).sum()
    }

    /// Wire over all layers, in microns
    pub fn wire_um(&self) -> f64 {
        self.layer_use().iter().map(|layer| layer.wire_um).sum()
    }

    /// Vias: steps between layers, and from each pin up to where its
    /// route starts
    pub fn vias(&self) -> usize {
        self.nets
            .iter()
            .flatten()
            .map(|net| {
                net.steps.iter().filter(|(a, b)| a.0 != b.0).count()
                    + net
                        .ends
                        .iter()
                        .map(|(pin_layer, place)| place.0.abs_diff(*pin_layer))
                        .sum::<usize>()
            })
            .sum()
    }

    /// The report: the grid, and each layer's wire and fullness
    pub fn text(&self) -> String {
        let mut out = String::new();
        let um = self.side as f64 / self.dbu as f64;
        let _ = writeln!(
            out,
            "Global routing: {} x {} grid cells of {:.2} um, {} nets, {} rounds of routing again",
            self.columns,
            self.rows,
            um,
            self.nets.iter().flatten().count(),
            self.rounds
        );
        let _ = writeln!(
            out,
            "{:<10} {:>12} {:>10} {:>10} {:>8} {:>9} {:>9}",
            "layer", "wire um", "tracks", "used", "full %", "fullest %", "over"
        );
        for layer in self.layer_use() {
            let _ = writeln!(
                out,
                "{:<10} {:>12.0} {:>10} {:>10} {:>8.1} {:>9.0} {:>9}",
                layer.name,
                layer.wire_um,
                layer.capacity,
                layer.usage,
                100.0 * layer.usage as f64 / layer.capacity.max(1) as f64,
                100.0 * layer.fullest,
                layer.overflow
            );
        }
        let _ = writeln!(
            out,
            "Total: {:.0} um of wire, {} vias, {} nets over the tracks of a crossing",
            self.wire_um(),
            self.vias(),
            self.overflow()
        );
        out
    }

    /// The box of a grid cell, inside the die
    fn cell_box(&self, column: usize, row: usize) -> (i64, i64, i64, i64) {
        let x0 = self.origin.0 + column as i64 * self.side;
        let y0 = self.origin.1 + row as i64 * self.side;
        (
            x0,
            y0,
            (x0 + self.side).min(self.die.2.max(x0 + 1)),
            (y0 + self.side).min(self.die.3.max(y0 + 1)),
        )
    }

    /// The routes as route guides: for every net the boxes, layer by
    /// layer, its wire is to stay in (the grid cells on its way, runs of
    /// cells joined into one box), in the format OpenROAD's detailed
    /// router reads. From each pin's own layer up to where the net's
    /// route starts, the pin's grid cell is given on every layer.
    pub fn guides(&self, design: &Design) -> String {
        let mut out = String::new();
        for (net, route) in design.nets.iter().zip(&self.nets) {
            let Some(route) = route else {
                continue;
            };
            // Per layer: the grid cells the net is in
            let mut cells: Vec<Vec<(usize, usize)>> = vec![Vec::new(); self.layers.len()];
            for (a, b) in &route.steps {
                cells[a.0].push((a.1, a.2));
                cells[b.0].push((b.1, b.2));
            }
            for (pin_layer, place) in &route.ends {
                let (low, high) = (place.0.min(*pin_layer), place.0.max(*pin_layer));
                for layer in cells.iter_mut().take(high + 1).skip(low) {
                    layer.push((place.1, place.2));
                }
            }
            let _ = writeln!(out, "{}\n(", net.name);
            for (layer, mut cells) in cells.into_iter().enumerate() {
                let horizontal = self.layers[layer].horizontal;
                // Along the layer's direction, runs of neighbours
                cells.sort_by_key(|&(c, r)| if horizontal { (r, c) } else { (c, r) });
                cells.dedup();
                let mut at = 0;
                while at < cells.len() {
                    let mut end = at;
                    while end + 1 < cells.len() && {
                        let (a, b) = (cells[end], cells[end + 1]);
                        if horizontal {
                            a.1 == b.1 && a.0 + 1 == b.0
                        } else {
                            a.0 == b.0 && a.1 + 1 == b.1
                        }
                    } {
                        end += 1;
                    }
                    let first = self.cell_box(cells[at].0, cells[at].1);
                    let last = self.cell_box(cells[end].0, cells[end].1);
                    let _ = writeln!(
                        out,
                        "{} {} {} {} {}",
                        first.0, first.1, last.2, last.3, self.layers[layer].name
                    );
                    at = end + 1;
                }
            }
            let _ = writeln!(out, ")");
        }
        out
    }
}

impl Routed {
    /// The nets' wires as their routes lay them, for weighing and
    /// timing: each net that has a route and a driver as a tree from its
    /// driver, through the grid cells and layers of its route.
    ///
    /// A route says which grid cells a wire passes, not where in them.
    /// The pins say: a straight stretch along a row of grid cells runs
    /// at the height of the net's pins in those cells (the middle one of
    /// them), a stretch up a column likewise, and wires turn where such
    /// stretches meet. A stretch that passes no pin lies as near as its
    /// grid cells let it to the stretches it joins. In its own grid cell
    /// a pin joins the wire where it is nearest: a stretch passing
    /// through the cell, the point where stretches meet, or another pin
    /// of the net there, on the lowest layers; a pin below the routed
    /// layers goes up to them through its vias first.
    /// A net whose pins all share one grid cell and layer is the tree
    /// over its pins.
    pub fn wires(
        &self,
        design: &Design,
        lef: &Lef,
        terminals: &Terminals,
    ) -> Vec<Option<LaidWire>> {
        let used = design
            .components
            .iter()
            .filter(|c| !c.physical_only)
            .map(|c| c.cell.as_str());
        let Some(lowest) = lef.route_layers(used) else {
            return vec![None; design.nets.len()];
        };
        // Through the cut layers from one layer up to another: one cut
        // of each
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
        let middle = |values: &mut Vec<i64>| -> Option<i64> {
            values.sort_unstable();
            values.get(values.len().saturating_sub(1) / 2).copied()
        };
        let mut wires = Vec::with_capacity(design.nets.len());
        for (n, (net, route)) in design.nets.iter().zip(&self.nets).enumerate() {
            let (Some(route), Some(driver)) = (route, driver_of(design, lef, net)) else {
                wires.push(None);
                continue;
            };
            let mut ends: Vec<usize> = vec![driver];
            ends.extend((0..net.pins.len()).filter(|&i| i != driver));
            let at: Vec<(i64, i64)> = ends
                .iter()
                .map(|&i| terminals.position(design, &terminals.nets[n][i]))
                .collect();
            // Points: the pins, then joints as they come
            let mut points: Vec<(i64, i64)> = at.clone();
            let mut edges: Vec<(usize, usize, Vec<Run>, f64)> = Vec::new();
            // A pin below its route's layer has a joint over it, at the
            // top of its vias
            let tops: Vec<usize> = ends
                .iter()
                .enumerate()
                .map(|(point, &pin)| {
                    let (pin_layer, place) = route.ends[pin];
                    let ohm = climb(pin_layer, place.0);
                    if ohm > 0.0 {
                        points.push(at[point]);
                        edges.push((points.len() - 1, point, Vec::new(), ohm));
                        points.len() - 1
                    } else {
                        point
                    }
                })
                .collect();

            let one_place = route.ends.iter().all(|end| end.1 == route.ends[0].1);
            if route.steps.is_empty() && one_place {
                // All in one grid cell: the tree over the pins
                for (from, to) in WireModel::tree(&at) {
                    edges.push((
                        tops[from],
                        tops[to],
                        corner_runs(lowest, at[from], at[to]),
                        0.0,
                    ));
                }
            } else {
                // Stretches along rows and up columns: grid cells that
                // steps along a row join share a height, those that
                // steps up a column join share an x
                let cell = |place: Place| place.2 * self.columns + place.1;
                let mut along: Vec<usize> = (0..self.columns * self.rows).collect();
                let mut up = along.clone();
                fn find(sets: &mut [usize], mut i: usize) -> usize {
                    while sets[i] != i {
                        sets[i] = sets[sets[i]];
                        i = sets[i];
                    }
                    i
                }
                for (a, b) in &route.steps {
                    if a.0 != b.0 {
                        continue;
                    }
                    let sets = if a.2 == b.2 { &mut along } else { &mut up };
                    let (x, y) = (find(sets, cell(*a)), find(sets, cell(*b)));
                    sets[x] = y;
                }
                let mut pins_in: HashMap<usize, Vec<usize>> = HashMap::default();
                for (point, &pin) in ends.iter().enumerate() {
                    pins_in
                        .entry(cell(route.ends[pin].1))
                        .or_default()
                        .push(point);
                }
                // Per stretch: the heights (or xs) of the pins it passes
                let mut heights: HashMap<usize, Vec<i64>> = HashMap::default();
                let mut xs: HashMap<usize, Vec<i64>> = HashMap::default();
                for (&cell, pins) in &pins_in {
                    let (row, column) = (find(&mut along, cell), find(&mut up, cell));
                    for &point in pins {
                        heights.entry(row).or_default().push(at[point].1);
                        xs.entry(column).or_default().push(at[point].0);
                    }
                }
                // Where each stretch lies: at the middle one of its
                // pins. One that passes no pin lies as near as its grid
                // cells let it to what it joins: a stretch up the next
                // column, taken because the pins' own was full, hugs
                // that column's near edge and does not go out to its
                // middle. (Twice over, for a pinless stretch between
                // pinless stretches.)
                let mut x_of: HashMap<usize, i64> = HashMap::default();
                let mut y_of: HashMap<usize, i64> = HashMap::default();
                for (&set, values) in xs.iter_mut() {
                    x_of.extend(middle(values).map(|x| (set, x)));
                }
                for (&set, values) in heights.iter_mut() {
                    y_of.extend(middle(values).map(|y| (set, y)));
                }
                for _ in 0..2 {
                    let mut beside_x: HashMap<usize, Vec<i64>> = HashMap::default();
                    let mut beside_y: HashMap<usize, Vec<i64>> = HashMap::default();
                    for (a, b) in &route.steps {
                        if a.0 != b.0 {
                            continue;
                        }
                        for (here, there) in [(a, b), (b, a)] {
                            if a.2 == b.2 {
                                // Along a row: its ends are columns
                                let set = find(&mut up, cell(*here));
                                let other = find(&mut up, cell(*there));
                                if !x_of.contains_key(&set) {
                                    if let Some(&x) = x_of.get(&other) {
                                        let low = self.origin.0 + here.1 as i64 * self.side;
                                        beside_x
                                            .entry(set)
                                            .or_default()
                                            .push(x.clamp(low, low + self.side - 1));
                                    }
                                }
                            } else {
                                let set = find(&mut along, cell(*here));
                                let other = find(&mut along, cell(*there));
                                if !y_of.contains_key(&set) {
                                    if let Some(&y) = y_of.get(&other) {
                                        let low = self.origin.1 + here.2 as i64 * self.side;
                                        beside_y
                                            .entry(set)
                                            .or_default()
                                            .push(y.clamp(low, low + self.side - 1));
                                    }
                                }
                            }
                        }
                    }
                    for (set, mut values) in beside_x {
                        x_of.extend(middle(&mut values).map(|x| (set, x)));
                    }
                    for (set, mut values) in beside_y {
                        y_of.extend(middle(&mut values).map(|y| (set, y)));
                    }
                }
                let mut where_is = |place: Place| -> (i64, i64) {
                    let index = cell(place);
                    let x = x_of
                        .get(&find(&mut up, index))
                        .copied()
                        .unwrap_or(self.origin.0 + place.1 as i64 * self.side + self.side / 2);
                    let y = y_of
                        .get(&find(&mut along, index))
                        .copied()
                        .unwrap_or(self.origin.1 + place.2 as i64 * self.side + self.side / 2);
                    (x, y)
                };
                // A joint for every place on the route
                let mut joint_of: HashMap<Place, usize> = HashMap::default();
                let mut joint = |place: Place, points: &mut Vec<(i64, i64)>| -> usize {
                    *joint_of.entry(place).or_insert_with(|| {
                        points.push(where_is(place));
                        points.len() - 1
                    })
                };
                for (a, b) in &route.steps {
                    let (from, to) = (joint(*a, &mut points), joint(*b, &mut points));
                    if a.0 != b.0 {
                        edges.push((from, to, Vec::new(), climb(a.0, b.0)));
                        continue;
                    }
                    let horizontal = self.layers[a.0].horizontal;
                    let (p, q) = (points[from], points[to]);
                    // It may lie anywhere across the row (or column) of
                    // grid cells it runs along
                    let low = if horizontal {
                        self.origin.1 + a.2 as i64 * self.side
                    } else {
                        self.origin.0 + a.1 as i64 * self.side
                    };
                    let run = if horizontal {
                        Run {
                            layer: a.0,
                            horizontal,
                            at: p.1,
                            from: p.0,
                            to: q.0,
                            weight: 1.0,
                            within: Some((low, low + self.side - 1)),
                        }
                    } else {
                        Run {
                            layer: a.0,
                            horizontal,
                            at: p.0,
                            from: p.1,
                            to: q.1,
                            weight: 1.0,
                            within: Some((low, low + self.side - 1)),
                        }
                    };
                    edges.push((from, to, vec![run], 0.0));
                }
                // The pins of each place join the wire where it is
                // nearest, one after another: at the place's joint, on
                // a stretch that passes through their grid cell (which
                // gets a joint there), or at a pin of the place that is
                // joined already
                let mut by_place: Vec<(Place, Vec<usize>)> = Vec::new();
                for (point, &pin) in ends.iter().enumerate() {
                    let place = route.ends[pin].1;
                    match by_place.iter_mut().find(|(p, _)| *p == place) {
                        Some((_, pins)) => pins.push(point),
                        None => by_place.push((place, vec![point])),
                    }
                }
                let apart = |a: (i64, i64), b: (i64, i64)| (a.0 - b.0).abs() + (a.1 - b.1).abs();
                for (place, pins) in by_place {
                    let hub = joint(place, &mut points);
                    let low = (
                        self.origin.0 + place.1 as i64 * self.side,
                        self.origin.1 + place.2 as i64 * self.side,
                    );
                    let high = (low.0 + self.side - 1, low.1 + self.side - 1);
                    let mut joined: Vec<usize> = vec![hub];
                    let mut left: Vec<usize> = pins.iter().map(|&point| tops[point]).collect();
                    while !left.is_empty() {
                        // The nearest of what is left to what is there:
                        // distance, which of `left`, the point to join
                        // and the stretch that point is on, if it is
                        // no point yet
                        let mut best: Option<Nearest> = None;
                        for (which, &pin) in left.iter().enumerate() {
                            let at = points[pin];
                            let mut offer = |distance: i64, to: (i64, i64), on: Option<usize>| {
                                if best.is_none_or(|b| distance < b.0) {
                                    best = Some((distance, which, to, on));
                                }
                            };
                            for &there in &joined {
                                offer(apart(at, points[there]), points[there], None);
                            }
                            for (index, edge) in edges.iter().enumerate() {
                                let [run] = edge.2.as_slice() else {
                                    continue;
                                };
                                if run.within.is_none() {
                                    continue;
                                }
                                // The part of the stretch in this cell
                                let (cell_low, cell_high, across) = if run.horizontal {
                                    (low.0, high.0, (low.1, high.1))
                                } else {
                                    (low.1, high.1, (low.0, high.0))
                                };
                                let from = run.from.min(run.to).max(cell_low);
                                let to = run.from.max(run.to).min(cell_high);
                                if from > to || run.at < across.0 || run.at > across.1 {
                                    continue;
                                }
                                let nearest = if run.horizontal {
                                    (at.0.clamp(from, to), run.at)
                                } else {
                                    (run.at, at.1.clamp(from, to))
                                };
                                offer(apart(at, nearest), nearest, Some(index));
                            }
                        }
                        let Some((_, which, to, on)) = best else {
                            break;
                        };
                        let pin = left.swap_remove(which);
                        // The point to join: one there is, or a new
                        // joint that parts the stretch it lies on
                        let known = joined.iter().copied().find(|&there| points[there] == to);
                        let target = match (known, on) {
                            (Some(there), _) => there,
                            (None, Some(index)) => {
                                let (first, second, run) =
                                    (edges[index].0, edges[index].1, edges[index].2[0]);
                                if points[first] == to {
                                    first
                                } else if points[second] == to {
                                    second
                                } else {
                                    let along = if run.horizontal { to.0 } else { to.1 };
                                    points.push(to);
                                    let new = points.len() - 1;
                                    edges[index] =
                                        (first, new, vec![Run { to: along, ..run }], 0.0);
                                    edges.push((
                                        new,
                                        second,
                                        vec![Run { from: along, ..run }],
                                        0.0,
                                    ));
                                    new
                                }
                            }
                            (None, None) => hub,
                        };
                        if !joined.contains(&target) {
                            joined.push(target);
                        }
                        edges.push((
                            target,
                            pin,
                            corner_runs(lowest, points[target], points[pin]),
                            0.0,
                        ));
                        joined.push(pin);
                    }
                }
            }

            // From the driver outwards: each connection after the one
            // that leads to it, joints numbered as they are reached
            let mut next: Vec<Vec<usize>> = vec![Vec::new(); points.len()];
            for (index, edge) in edges.iter().enumerate() {
                next[edge.0].push(index);
                next[edge.1].push(index);
            }
            let mut number: Vec<Option<usize>> = vec![None; points.len()];
            for (point, slot) in number.iter_mut().enumerate().take(ends.len()) {
                *slot = Some(point);
            }
            let mut joints = 0;
            let mut reached = vec![false; points.len()];
            let mut taken = vec![false; edges.len()];
            let mut queue = std::collections::VecDeque::from([0usize]);
            reached[0] = true;
            let mut links = Vec::with_capacity(edges.len());
            while let Some(point) = queue.pop_front() {
                for &index in &next[point] {
                    if taken[index] {
                        continue;
                    }
                    taken[index] = true;
                    let edge = &edges[index];
                    let other = if edge.0 == point { edge.1 } else { edge.0 };
                    if reached[other] {
                        continue;
                    }
                    reached[other] = true;
                    let mut name = |point: usize| {
                        *number[point].get_or_insert_with(|| {
                            joints += 1;
                            ends.len() + joints - 1
                        })
                    };
                    // Its pieces the way it is followed: from the driver
                    let mut runs = edge.2.clone();
                    if edge.0 != point {
                        runs.reverse();
                        for run in &mut runs {
                            std::mem::swap(&mut run.from, &mut run.to);
                        }
                    }
                    links.push(Link {
                        from: name(point),
                        to: name(other),
                        runs,
                        via_ohm: edge.3,
                    });
                    queue.push_back(other);
                }
            }
            wires.push(Some(LaidWire {
                ends,
                joints,
                links,
            }));
        }
        wires
    }
}

/// Where a pin joins its net's wire: how far it is, which pin of those
/// left, the point to join, and the connection that point lies on if it
/// is no joint yet
type Nearest = (i64, usize, (i64, i64), Option<usize>);

/// The index of the crossing between two neighbouring cells of a layer
fn crossing(horizontal: bool, columns: usize, a: (usize, usize), b: (usize, usize)) -> usize {
    if horizontal {
        a.1 * (columns - 1) + a.0.min(b.0)
    } else {
        a.1.min(b.1) * columns + a.0
    }
}

/// Costs no further apart than this are the same: sums of the same
/// steps in another order
const SAME: f64 = 1e-9;

/// A cost ordered for the search heap; costs are never NaN
#[derive(Debug, Clone, Copy, PartialEq)]
struct Cost(f64);

impl Eq for Cost {}

impl PartialOrd for Cost {
    fn partial_cmp(&self, other: &Self) -> Option<std::cmp::Ordering> {
        Some(self.cmp(other))
    }
}

impl Ord for Cost {
    fn cmp(&self, other: &Self) -> std::cmp::Ordering {
        self.0.total_cmp(&other.0)
    }
}

/// The search for nets' ways over the grid
struct Router<'a> {
    options: &'a RouteOptions,
    /// Per net, what [`RouteOptions::path`] is for all
    paths: &'a [f64],
    columns: usize,
    rows: usize,
    layers: Vec<GridLayer>,
    /// Per layer, per crossing: how often it has been over
    history: Vec<Vec<f64>>,
    /// What being over costs now: grows round by round
    pressure: f64,
    /// Search state, kept between searches: cost so far, where from, and
    /// the search that last wrote them
    cost: Vec<f64>,
    /// Of the cost so far, what is new wire (the rest is the way from
    /// the driver to where the way left what was routed)
    fresh: Vec<f64>,
    from: Vec<u32>,
    stamp: Vec<u32>,
    search: u32,
    /// Per net: the crossings its own landings are on. Its wire there
    /// runs on the landing's track, which the capacity leaves out
    /// already: it takes no room and pays no price for fullness.
    owned: Vec<Vec<(usize, usize)>>,
    /// Per net: the crossings beside its landings, whether or not it
    /// can run on over them. A via of the net there has the landing for
    /// its pad, which the capacity leaves out already.
    lands: Vec<Vec<(usize, usize)>>,
}

impl Router<'_> {
    fn node(&self, place: Place) -> usize {
        (place.0 * self.rows + place.2) * self.columns + place.1
    }

    fn place(&self, node: usize) -> Place {
        let column = node % self.columns;
        let rest = node / self.columns;
        (rest / self.rows, column, rest % self.rows)
    }

    /// What a step over a crossing costs a net that is not on it yet
    fn step(&self, net: usize, layer: usize, index: usize) -> f64 {
        if self.owned[net].contains(&(layer, index)) {
            return 1.0;
        }
        let this = &self.layers[layer];
        let over = (this.halves(index) + 2).saturating_sub(2 * this.capacity[index]);
        (1.0 + self.history[layer][index]) * (1.0 + self.pressure * f64::from(over) / 2.0)
    }

    /// The crossings of a layer at a grid cell: to the cell before and
    /// to the cell after, along the layer's direction
    fn beside(&self, place: Place) -> [Option<usize>; 2] {
        let (layer, column, row) = place;
        let horizontal = self.layers[layer].horizontal;
        if horizontal {
            [
                (column > 0)
                    .then(|| crossing(true, self.columns, (column - 1, row), (column, row))),
                (column + 1 < self.columns)
                    .then(|| crossing(true, self.columns, (column, row), (column + 1, row))),
            ]
        } else {
            [
                (row > 0).then(|| crossing(false, self.columns, (column, row - 1), (column, row))),
                (row + 1 < self.rows)
                    .then(|| crossing(false, self.columns, (column, row), (column, row + 1))),
            ]
        }
    }

    /// Whether a via of the net at a place leaves its pad among the
    /// layer's tracks there: not on a layer nets are not routed on, and
    /// not where the net lands itself (the pad is the landing, or on its
    /// track)
    fn pad_counts(&self, net: usize, place: Place) -> bool {
        self.layers[place.0].routed
            && !self
                .beside(place)
                .into_iter()
                .flatten()
                .any(|index| self.lands[net].contains(&(place.0, index)))
    }

    /// What a via between two places costs a net: the via itself, more
    /// where the crossings beside it are full, since its pad takes half
    /// a track of each that the net's own wire does not go over
    fn via(&self, net: usize, a: Place, b: Place) -> f64 {
        let (mut sum, mut number) = (0.0, 0usize);
        for place in [a, b] {
            if !self.pad_counts(net, place) {
                continue;
            }
            let this = &self.layers[place.0];
            for index in self.beside(place).into_iter().flatten() {
                if this.capacity[index] == 0 {
                    continue;
                }
                let over = (this.halves(index) + 1).saturating_sub(2 * this.capacity[index]);
                sum += (1.0 + self.history[place.0][index])
                    * (1.0 + self.pressure * f64::from(over) / 2.0);
                number += 1;
            }
        }
        if number == 0 {
            self.options.via
        } else {
            self.options.via * sum / number as f64
        }
    }

    /// The crossings a net's vias take half a track of: at every place a
    /// via of its begins or ends, those beside it that have tracks and
    /// that the net's own wire does not go over
    fn pads(&self, net: usize, steps: &[(Place, Place)]) -> Vec<(usize, usize)> {
        let mut wired: Vec<(usize, usize)> = Vec::new();
        let mut at: Vec<Place> = Vec::new();
        for (a, b) in steps {
            if a.0 == b.0 {
                let horizontal = self.layers[a.0].horizontal;
                wired.push((
                    a.0,
                    crossing(horizontal, self.columns, (a.1, a.2), (b.1, b.2)),
                ));
            } else {
                at.push(*a);
                at.push(*b);
            }
        }
        wired.sort_unstable();
        at.sort_unstable();
        at.dedup();
        let mut pads = Vec::new();
        for place in at {
            if !self.pad_counts(net, place) {
                continue;
            }
            for index in self.beside(place).into_iter().flatten() {
                if self.layers[place.0].capacity[index] > 0
                    && wired.binary_search(&(place.0, index)).is_err()
                {
                    pads.push((place.0, index));
                }
            }
        }
        pads
    }

    /// Join `ends` (places, the first joined first) by cheapest ways,
    /// inside the box `within` (columns and rows, inclusive)
    fn join(
        &mut self,
        net: usize,
        ends: &[Place],
        within: (usize, usize, usize, usize),
    ) -> Vec<(Place, Place)> {
        let mut steps: Vec<(Place, Place)> = Vec::new();
        let mut tree: Vec<usize> = vec![self.node(ends[0])];
        let mut far: HashMap<usize, f64> = HashMap::default();
        far.insert(tree[0], 0.0);
        let path = self.paths.get(net).copied().unwrap_or(self.options.path);
        let mut wanted: Vec<usize> = ends[1..].iter().map(|end| self.node(*end)).collect();
        wanted.retain(|node| *node != tree[0]);
        wanted.sort_unstable();
        wanted.dedup();
        let (c0, c1, r0, r1) = within;
        while !wanted.is_empty() {
            self.search += 1;
            let search = self.search;
            // Of ways that cost the same, the one with the least new
            // wire: where the way back to the driver counts in full,
            // leaving the tree far out and leaving it near the driver
            // cost the same, and only the first shares its wire
            let mut heap: BinaryHeap<(Reverse<Cost>, Reverse<Cost>, Reverse<usize>)> =
                BinaryHeap::new();
            for &node in &tree {
                let seed = path * far[&node];
                self.cost[node] = seed;
                self.fresh[node] = 0.0;
                self.from[node] = u32::MAX;
                self.stamp[node] = search;
                heap.push((Reverse(Cost(seed)), Reverse(Cost(0.0)), Reverse(node)));
            }
            let mut reached = None;
            while let Some((Reverse(Cost(cost)), Reverse(Cost(fresh)), Reverse(node))) = heap.pop()
            {
                // Not what the node was last reached with: found better since
                if cost != self.cost[node] || fresh != self.fresh[node] {
                    continue;
                }
                if wanted.binary_search(&node).is_ok() {
                    reached = Some(node);
                    break;
                }
                let (layer, column, row) = self.place(node);
                let mut next: [(Option<Place>, f64); 4] = [(None, 0.0); 4];
                if self.layers[layer].routed {
                    let horizontal = self.layers[layer].horizontal;
                    let neighbours: [Option<(usize, usize)>; 2] = if horizontal {
                        [
                            (column > c0).then(|| (column - 1, row)),
                            (column < c1).then(|| (column + 1, row)),
                        ]
                    } else {
                        [
                            (row > r0).then(|| (column, row - 1)),
                            (row < r1).then(|| (column, row + 1)),
                        ]
                    };
                    for (slot, neighbour) in neighbours.into_iter().enumerate() {
                        if let Some(to) = neighbour {
                            let index = crossing(horizontal, self.columns, (column, row), to);
                            next[slot] = (Some((layer, to.0, to.1)), self.step(net, layer, index));
                        }
                    }
                }
                // Through a via: up, and down as far as the cells' own
                // layers (a pin may be on one)
                let here = (layer, column, row);
                if layer + 1 < self.layers.len() {
                    let to = (layer + 1, column, row);
                    next[2] = (Some(to), self.via(net, here, to));
                }
                if layer > 0 {
                    let to = (layer - 1, column, row);
                    next[3] = (Some(to), self.via(net, here, to));
                }
                for (to, price) in next {
                    let Some(to) = to else {
                        continue;
                    };
                    // A layer nets are not routed on is only passed
                    // through on the way to a pin there
                    let to_node = self.node(to);
                    if !self.layers[to.0].routed && wanted.binary_search(&to_node).is_err() {
                        continue;
                    }
                    let (total, new) = (cost + price, fresh + price);
                    let better = self.stamp[to_node] != search || {
                        let known = self.cost[to_node];
                        total < known - SAME || (total <= known + SAME && new < self.fresh[to_node])
                    };
                    if better {
                        self.stamp[to_node] = search;
                        self.cost[to_node] = total;
                        self.fresh[to_node] = new;
                        self.from[to_node] = node as u32;
                        heap.push((Reverse(Cost(total)), Reverse(Cost(new)), Reverse(to_node)));
                    }
                }
            }
            let Some(mut node) = reached else {
                // Nothing reaches the rest inside the box: the caller
                // widens it
                return Vec::new();
            };
            wanted.retain(|w| *w != node);
            let mut way: Vec<usize> = Vec::new();
            while self.from[node] != u32::MAX {
                let before = self.from[node] as usize;
                steps.push((self.place(before), self.place(node)));
                tree.push(node);
                way.push(node);
                node = before;
            }
            let mut length = far[&node];
            let mut before = node;
            for &node in way.iter().rev() {
                length += if self.place(before).0 == self.place(node).0 {
                    1.0
                } else {
                    self.options.via
                };
                far.insert(node, length);
                before = node;
            }
        }
        steps
    }

    /// Count a net's steps on the crossings they go over and its vias'
    /// pads on the crossings beside them, or take them off
    fn count(&mut self, net: usize, steps: &[(Place, Place)], on: bool) {
        for (layer, index) in self.pads(net, steps) {
            let pads = &mut self.layers[layer].pads[index];
            if on {
                *pads += 1;
            } else {
                *pads -= 1;
            }
        }
        for (a, b) in steps {
            if a.0 != b.0 {
                continue;
            }
            let horizontal = self.layers[a.0].horizontal;
            let index = crossing(horizontal, self.columns, (a.1, a.2), (b.1, b.2));
            if self.owned[net].contains(&(a.0, index)) {
                continue;
            }
            let usage = &mut self.layers[a.0].usage[index];
            if on {
                *usage += 1;
            } else {
                *usage -= 1;
            }
        }
    }

    /// Whether any of a net's steps goes over a crossing that is over,
    /// or any of its vias has its pad beside one
    fn is_over(&self, net: usize, steps: &[(Place, Place)]) -> bool {
        let over = |layer: usize, index: usize| {
            let this = &self.layers[layer];
            this.halves(index) > 2 * this.capacity[index]
        };
        steps.iter().any(|(a, b)| {
            a.0 == b.0 && {
                let horizontal = self.layers[a.0].horizontal;
                let index = crossing(horizontal, self.columns, (a.1, a.2), (b.1, b.2));
                !self.owned[net].contains(&(a.0, index)) && over(a.0, index)
            }
        }) || self
            .pads(net, steps)
            .into_iter()
            .any(|(layer, index)| over(layer, index))
    }
}

/// Where a net lands on a routed layer: the net, the landing's box, and
/// whether it is put on the nearest track
type Landing = (usize, (i64, i64, i64, i64), bool);

/// Route every net of a placed design over the grid
pub fn route(design: &Design, lef: &Lef, options: &RouteOptions) -> Result<Routed> {
    route_weighted(design, lef, options, &[])
}

/// As [`route`], with for each net how much the way back to its driver
/// counts against a branch beside the branch's own length (see
/// [`RouteOptions::path`], which stands for a net `paths` has nothing
/// for)
pub fn route_weighted(
    design: &Design,
    lef: &Lef,
    options: &RouteOptions,
    paths: &[f64],
) -> Result<Routed> {
    let used = design
        .components
        .iter()
        .filter(|c| !c.physical_only)
        .map(|c| c.cell.as_str());
    let Some((horizontal, vertical)) = lef.route_layers(used) else {
        return Err(AsicError::Design(
            "the LEF files have no horizontal and vertical routing layer above the cells' pins \
             to route on"
                .into(),
        ));
    };
    let lowest = horizontal.min(vertical);
    let dbu = design.dbu as f64;
    let pitch_of = |index: usize| {
        let layer = &lef.layers[index];
        if layer.direction == Direction::Horizontal {
            layer.pitch.1
        } else {
            layer.pitch.0
        }
    };
    let side = ((options.tracks.max(1) as f64 * pitch_of(lowest) * dbu).round() as i64).max(1);
    let (x0, y0, x1, y1) = design.die;
    let cells = |span: i64| ((span.max(1) + side - 1) / side).max(1) as usize;
    let (columns, rows) = (cells(x1 - x0), cells(y1 - y0));

    // Metal that is there before routing, by layer
    let index_of: HashMap<&str, usize> = lef
        .layers
        .iter()
        .enumerate()
        .map(|(i, layer)| (layer.name.as_str(), i))
        .collect();
    let mut metal: Vec<Vec<(i64, i64, i64, i64)>> = vec![Vec::new(); lef.layers.len()];
    for (layer, shape) in fixed_metal(design, lef) {
        if let Some(&layer) = index_of.get(layer) {
            metal[layer].push(shape);
        }
    }

    // Every net's ends on the grid
    let terminals = Terminals::of(design, lef);
    let column_of = |x: i64| ((x - x0).div_euclid(side)).clamp(0, columns as i64 - 1) as usize;
    let row_of = |y: i64| ((y - y0).div_euclid(side)).clamp(0, rows as i64 - 1) as usize;
    let mut ends: Vec<Vec<(usize, Place)>> = Vec::with_capacity(design.nets.len());
    // Where nets land on the routed layers before they go anywhere: per
    // layer, the net, the landing's box, and whether it is put on the
    // nearest track (a via's pad) or lies where it is drawn (a port)
    let mut landings: Vec<Vec<Landing>> = vec![Vec::new(); lef.layers.len()];
    // Where each net's pins are
    let mut spots: Vec<Vec<(i64, i64)>> = Vec::with_capacity(design.nets.len());
    for (n, (net, its)) in design.nets.iter().zip(&terminals.nets).enumerate() {
        let mut found = Vec::with_capacity(its.len());
        let mut at = Vec::with_capacity(its.len());
        for (pin, terminal) in net.pins.iter().zip(its) {
            let (x, y) = terminals.position(design, terminal);
            at.push((x, y));
            let pin_layer = match pin {
                NetPin::Port(port) => index_of.get(design.pins[*port].layer.as_str()).copied(),
                NetPin::Cell { component, pin } => lef
                    .macros
                    .get(&design.components[*component].cell)
                    .and_then(|cell| cell.pins.get(pin))
                    .and_then(|pin| {
                        pin.shapes
                            .iter()
                            .filter_map(|(layer, _)| index_of.get(layer.as_str()).copied())
                            .min()
                    }),
            }
            .unwrap_or(lowest);
            if net.pins.len() >= 2 {
                match pin {
                    // A port's metal is where the floorplan drew it
                    NetPin::Port(port) if pin_layer >= lowest => {
                        let (a, b, c, d) = design.pins[*port].shape;
                        landings[pin_layer].push((n, (x + a, y + b, x + c, y + d), false));
                    }
                    // A pin below the routed layers is reached by a via
                    // from the lowest of them, whose pad takes a piece
                    // of the track over the pin
                    _ if pin_layer < lowest => {
                        let half = (lef.layers[lowest].width * dbu / 2.0).round() as i64;
                        landings[lowest].push((n, (x - half, y - half, x + half, y + half), true));
                    }
                    _ => {}
                }
            }
            // A pin below the routed layers is left through vias at once
            found.push((pin_layer, (pin_layer.max(lowest), column_of(x), row_of(y))));
        }
        ends.push(found);
        spots.push(at);
    }

    // Per net: the crossings its own landings are on
    let mut owned: Vec<Vec<(usize, usize)>> = vec![Vec::new(); design.nets.len()];
    let mut lands: Vec<Vec<(usize, usize)>> = vec![Vec::new(); design.nets.len()];
    let mut layers: Vec<GridLayer> = Vec::with_capacity(lef.layers.len());
    for (index, layer) in lef.layers.iter().enumerate() {
        let is_horizontal = layer.direction == Direction::Horizontal;
        let count = GridLayer::crossings(is_horizontal, columns, rows);
        let mut this = GridLayer {
            name: layer.name.clone(),
            horizontal: is_horizontal,
            routed: index >= lowest,
            capacity: vec![0; count],
            usage: vec![0; count],
            pads: vec![0; count],
            local: vec![0; count],
        };
        if this.routed {
            // The layer's tracks: as the floorplan has them, else as the
            // LEF places them from the die's corner
            let across_x = !is_horizontal;
            let tracks = design
                .tracks
                .iter()
                .find(|t| t.layer == layer.name && t.at_x == across_x);
            let step = (pitch_of(index) * dbu).round() as i64;
            let (start, step, number) = match tracks {
                Some(tracks) => (tracks.start, tracks.step, tracks.count),
                None if step > 0 => {
                    let (offset, origin, end) = if across_x {
                        (layer.offset.0, x0, x1)
                    } else {
                        (layer.offset.1, y0, y1)
                    };
                    let start = origin + (offset * dbu).round() as i64;
                    (start, step, ((end - start).max(0) + step - 1) / step)
                }
                None => (0, 0, 0),
            };
            // A wire on a track keeps its spacing from other metal: the
            // pitch less the wire's width, from its own edge
            let half = (layer.width * dbu / 2.0).round() as i64;
            let clear = (step - half).max(half);
            // Per track: the stretches along it that metal keeps a wire
            // out of
            let mut kept: HashMap<i64, Vec<(i64, i64)>> = HashMap::default();
            if step > 0 {
                for &(bx0, by0, bx1, by1) in &metal[index] {
                    let ((from, to), (low, high)) = if is_horizontal {
                        ((bx0, bx1), (by0, by1))
                    } else {
                        ((by0, by1), (bx0, bx1))
                    };
                    // Tracks whose middle is nearer than `clear` to the box
                    let first = (low - clear + 1 - start).div_euclid(step)
                        + i64::from((low - clear + 1 - start).rem_euclid(step) != 0);
                    let last = (high + clear - 1 - start).div_euclid(step);
                    for track in first.max(0)..=last.min(number - 1) {
                        kept.entry(track)
                            .or_default()
                            .push((from - clear, to + clear));
                    }
                }
            }
            let (along, across) = if is_horizontal {
                (columns, rows)
            } else {
                (rows, columns)
            };
            let (along_origin, across_origin) = if is_horizontal { (x0, y0) } else { (y0, x0) };
            // The nets' own landings keep other nets' wires off their
            // tracks the same way. The net itself runs on from its
            // landing along that track, over the crossing to the next
            // grid cell, where nothing else on the track is in its way
            // there: no other net's landing and none of the metal above
            let tracks_of = |low: i64, high: i64| {
                let first = (low - clear + 1 - start).div_euclid(step)
                    + i64::from((low - clear + 1 - start).rem_euclid(step) != 0);
                let last = (high + clear - 1 - start).div_euclid(step);
                first.max(0)..=last.min(number - 1)
            };
            let across_of = |&(_, (bx0, by0, bx1, by1), on_track): &Landing| {
                let ((from, to), (mut low, mut high)) = if is_horizontal {
                    ((bx0, bx1), (by0, by1))
                } else {
                    ((by0, by1), (bx0, bx1))
                };
                if on_track {
                    let middle = (low + high) / 2;
                    let nearest = ((middle - start) as f64 / step as f64).round() as i64;
                    let at = start + nearest.clamp(0, number - 1) * step;
                    (low, high) = (at - half, at + half);
                }
                ((from, to), (low, high))
            };
            if step > 0 && number > 0 {
                // Per track: what lands on it, and whose it is
                let mut landed: HashMap<i64, Vec<(i64, i64, usize)>> = HashMap::default();
                for landing in &landings[index] {
                    let ((from, to), (low, high)) = across_of(landing);
                    for track in tracks_of(low, high) {
                        landed.entry(track).or_default().push((
                            from - clear,
                            to + clear,
                            landing.0,
                        ));
                    }
                }
                for landing in &landings[index] {
                    let net = landing.0;
                    let ((from, to), (low, high)) = across_of(landing);
                    for track in tracks_of(low, high) {
                        // The crossings this stretch of the track is on
                        let lane = ((start + track * step - across_origin).div_euclid(side))
                            .clamp(0, across as i64 - 1)
                            as usize;
                        for at in 0..along.saturating_sub(1) {
                            let middle = along_origin + at as i64 * side + side / 2;
                            if to + clear <= middle || from - clear >= middle + side {
                                continue;
                            }
                            let place = if is_horizontal {
                                (at, lane)
                            } else {
                                (lane, at)
                            };
                            let next = if is_horizontal {
                                (at + 1, lane)
                            } else {
                                (lane, at + 1)
                            };
                            let own = (index, crossing(is_horizontal, columns, place, next));
                            if !lands[net].contains(&own) {
                                lands[net].push(own);
                            }
                            // From the landing over the boundary to
                            // the far end of the crossing
                            let boundary = along_origin + (at as i64 + 1) * side;
                            let (begin, end) = if from + to < 2 * boundary {
                                (to + clear, middle + side)
                            } else {
                                (middle, from - clear)
                            };
                            let in_the_way = |a: i64, b: i64| a < end && b > begin;
                            let clear_of_metal = kept
                                .get(&track)
                                .is_none_or(|all| !all.iter().any(|&(a, b)| in_the_way(a, b)));
                            let clear_of_landings = landed.get(&track).is_none_or(|all| {
                                !all.iter()
                                    .any(|&(a, b, other)| other != net && in_the_way(a, b))
                            });
                            if !(clear_of_metal && clear_of_landings) {
                                continue;
                            }
                            if !owned[net].contains(&own) {
                                owned[net].push(own);
                            }
                        }
                    }
                }
                for (track, stretches) in landed {
                    kept.entry(track)
                        .or_default()
                        .extend(stretches.into_iter().map(|(a, b, _)| (a, b)));
                }
            }
            // Crossings: the tracks free between the two cells' middles
            for lane in 0..across {
                let low = across_origin + lane as i64 * side;
                let high = low + side;
                if step <= 0 {
                    continue;
                }
                let first =
                    (low - start).div_euclid(step) + i64::from((low - start).rem_euclid(step) != 0);
                let last = (high - 1 - start).div_euclid(step);
                for at in 0..along.saturating_sub(1) {
                    let from = along_origin + at as i64 * side + side / 2;
                    let to = from + side;
                    let free = (first.max(0)..=last.min(number - 1))
                        .filter(|track| {
                            kept.get(track).is_none_or(|stretches| {
                                stretches.iter().all(|&(a, b)| b <= from || a >= to)
                            })
                        })
                        .count();
                    let place = if is_horizontal {
                        (at, lane)
                    } else {
                        (lane, at)
                    };
                    let next = if is_horizontal {
                        (at + 1, lane)
                    } else {
                        (lane, at + 1)
                    };
                    this.capacity[crossing(is_horizontal, columns, place, next)] = free as u32;
                }
            }
        }
        layers.push(this);
    }

    // Wire that stays inside a grid cell: pins of one net there are
    // joined there, whatever way the net then takes, and what joins
    // them is in the way of wires over the crossings beside. How much,
    // each piece by where it lies (see the module's text).
    let above = horizontal.max(vertical);
    let step_of_lowest = (pitch_of(lowest) * dbu).max(1.0);
    let runs_along: Vec<bool> = layers.iter().map(|layer| layer.horizontal).collect();
    let mut in_the_way: Vec<Vec<f64>> = layers
        .iter()
        .map(|layer| vec![0.0; layer.capacity.len()])
        .collect();
    for (net, at) in spots.iter().enumerate() {
        if design.nets[net].pins.len() < 2 {
            continue;
        }
        let mut by_cell: HashMap<(usize, usize), Vec<(i64, i64)>> = HashMap::default();
        for &(x, y) in at {
            by_cell
                .entry((column_of(x), row_of(y)))
                .or_default()
                .push((x, y));
        }
        for ((column, row), points) in by_cell {
            // The crossing of a layer whose stretch a spot in this grid
            // cell lies in (towards the cell before or the cell after),
            // and the chance that a wire over that crossing comes as
            // far as the spot: it ends anywhere between the boundary
            // and the middle of the cell with equal chance
            let over = |layer: usize, (x, y): (i64, i64)| -> Option<(usize, f64)> {
                let is_horizontal = runs_along[layer];
                let (cell, cells, along, origin) = if is_horizontal {
                    (column, columns, x, x0)
                } else {
                    (row, rows, y, y0)
                };
                let low = origin + cell as i64 * side;
                let after = along >= low + side / 2;
                let first = if after { cell } else { cell.checked_sub(1)? };
                if first + 1 >= cells {
                    return None;
                }
                let boundary = if after { low + side } else { low };
                let reached = 1.0 - (2.0 * (boundary - along).abs() as f64 / side as f64).min(1.0);
                let (a, b) = if is_horizontal {
                    ((first, row), (first + 1, row))
                } else {
                    ((column, first), (column, first + 1))
                };
                Some((crossing(is_horizontal, columns, a, b), reached))
            };
            for (a, b) in WireModel::tree(&points) {
                let (a, b) = (points[a], points[b]);
                let mut take = |layer: usize, spot: Option<(usize, f64)>, tracks: f64| {
                    if let Some((index, reached)) = spot {
                        in_the_way[layer][index] += tracks * reached;
                    }
                };
                // How far apart the pins are along the lowest layer
                // and across it
                let (along, across) = if runs_along[lowest] {
                    ((a.0 - b.0).abs(), (a.1 - b.1).abs())
                } else {
                    ((a.1 - b.1).abs(), (a.0 - b.0).abs())
                };
                let (first, second) = (over(lowest, a), over(lowest, b));
                let apart = first.map(|f| f.0) != second.map(|s| s.0);
                // Along the lowest layer the piece runs on from one
                // pin's landing on its track, to where the other pin
                // is: in the other pin's stretch (if that is another)
                // it takes that track up to there. It may start from
                // either pin.
                if along > 0 && apart {
                    take(lowest, first, 0.5);
                    take(lowest, second, 0.5);
                }
                if across == 0 {
                    continue;
                }
                // Across the lowest layer's tracks: a jog on that layer
                // is in the way on every track between the two pins'
                // own, where it lies (at either pin); a piece on the
                // layer above on one track there. The one in the way
                // of fewer is laid, the jog among equals (it needs no
                // vias).
                let between = ((across as f64 / step_of_lowest).round() - 1.0).max(0.0);
                if between <= 1.0 {
                    take(lowest, first, between / 2.0);
                    take(lowest, second, between / 2.0);
                } else {
                    // From one pin to the other: in each stretch it
                    // lies in, as far as its end nearest that boundary
                    let (first, second) = (over(above, a), over(above, b));
                    match (first, second) {
                        (Some(f), Some(s)) if f.0 == s.0 => {
                            take(above, Some((f.0, f.1.max(s.1))), 1.0);
                        }
                        _ => {
                            // Over the middle of the cell: in each
                            // stretch from the middle on
                            take(above, first, 1.0);
                            take(above, second, 1.0);
                        }
                    }
                }
            }
        }
    }
    for (layer, tracks) in layers.iter_mut().zip(in_the_way) {
        for (index, tracks) in tracks.into_iter().enumerate() {
            layer.local[index] = ((2.0 * tracks).round() as u32).min(2 * layer.capacity[index]);
        }
    }

    let nodes = layers.len() * rows * columns;
    let mut router = Router {
        options,
        paths,
        columns,
        rows,
        history: layers.iter().map(|l| vec![0.0; l.capacity.len()]).collect(),
        layers,
        pressure: 0.5,
        cost: vec![0.0; nodes],
        fresh: vec![0.0; nodes],
        from: vec![u32::MAX; nodes],
        stamp: vec![0; nodes],
        search: 0,
        owned,
        lands,
    };

    // Short nets first: they have the least choice of way
    let mut order: Vec<usize> = (0..design.nets.len())
        .filter(|&net| ends[net].len() >= 2)
        .collect();
    order.sort_by_key(|&net| (terminals.net_hpwl(design, net), net));
    let mut routes: Vec<Option<NetRoute>> = vec![None; design.nets.len()];
    let route_net = |router: &mut Router, net: usize, widen: usize| -> Vec<(Place, Place)> {
        let mut places: Vec<Place> = ends[net].iter().map(|(_, place)| *place).collect();
        if let Some(driver) = driver_of(design, lef, &design.nets[net]) {
            places.swap(0, driver);
        }
        let (mut c0, mut c1, mut r0, mut r1) = (usize::MAX, 0, usize::MAX, 0);
        for place in &places {
            c0 = c0.min(place.1);
            c1 = c1.max(place.1);
            r0 = r0.min(place.2);
            r1 = r1.max(place.2);
        }
        let single = places.iter().all(|place| *place == places[0]);
        if single {
            return Vec::new();
        }
        // A way may leave the box around the net's ends by a few cells,
        // more in later rounds; the whole grid if nothing else does
        let mut margin = 2 + 2 * widen;
        loop {
            let within = (
                c0.saturating_sub(margin),
                (c1 + margin).min(columns - 1),
                r0.saturating_sub(margin),
                (r1 + margin).min(rows - 1),
            );
            let steps = router.join(net, &places, within);
            if !steps.is_empty() || within == (0, columns - 1, 0, rows - 1) {
                return steps;
            }
            margin = columns.max(rows);
        }
    };
    for &net in &order {
        let steps = route_net(&mut router, net, 0);
        router.count(net, &steps, true);
        routes[net] = Some(NetRoute {
            steps,
            ends: ends[net].clone(),
            own: router.owned[net].clone(),
            lands: router.lands[net].clone(),
        });
    }
    let mut rounds = 0;
    while rounds < options.rounds {
        let over: Vec<usize> = order
            .iter()
            .copied()
            .filter(|&net| {
                routes[net]
                    .as_ref()
                    .is_some_and(|r| router.is_over(net, &r.steps))
            })
            .collect();
        if over.is_empty() {
            break;
        }
        rounds += 1;
        // What is over now is remembered against the crossing
        for (layer, history) in router.layers.iter().zip(router.history.iter_mut()) {
            for (index, past) in history.iter_mut().enumerate() {
                let beyond = layer
                    .halves(index)
                    .saturating_sub(2 * layer.capacity[index]);
                if beyond > 0 {
                    *past += f64::from(beyond) / f64::from(2 * layer.capacity[index].max(1));
                }
            }
        }
        router.pressure *= 1.5;
        for net in over {
            let old = routes[net].take().expect("the net was routed");
            router.count(net, &old.steps, false);
            let steps = route_net(&mut router, net, rounds);
            router.count(net, &steps, true);
            routes[net] = Some(NetRoute {
                steps,
                ends: old.ends,
                own: old.own,
                lands: old.lands,
            });
        }
    }

    Ok(Routed {
        origin: (x0, y0),
        side,
        columns,
        rows,
        layers: router.layers,
        nets: routes,
        rounds,
        dbu: design.dbu,
        die: design.die,
    })
}

#[cfg(test)]
mod tests {
    use super::super::design::{Net, Pin};
    use super::super::place;
    use super::super::tests::{demo_lef, mesh, with_taps};
    use super::*;

    /// Whether the steps join all the ends into one piece
    fn joined(route: &NetRoute) -> bool {
        let mut pieces: Vec<Vec<Place>> = Vec::new();
        let mut add = |a: Place, b: Place| {
            let of =
                |pieces: &Vec<Vec<Place>>, p: Place| pieces.iter().position(|s| s.contains(&p));
            match (of(&pieces, a), of(&pieces, b)) {
                (Some(i), Some(j)) if i != j => {
                    let moved = pieces.remove(i.max(j));
                    pieces[i.min(j)].extend(moved);
                }
                (Some(_), Some(_)) => {}
                (Some(i), None) => pieces[i].push(b),
                (None, Some(j)) => pieces[j].push(a),
                (None, None) => pieces.push(if a == b { vec![a] } else { vec![a, b] }),
            }
        };
        for (a, b) in &route.steps {
            add(*a, *b);
        }
        for (_, place) in &route.ends {
            add(*place, *place);
        }
        pieces.len() == 1
    }

    #[test]
    fn every_net_of_a_placed_mesh_gets_a_way_that_fits() {
        let lef = demo_lef();
        let (design, _) = place(&mesh(8), &lef, &with_taps()).expect("the mesh places");
        let routed = route(&design, &lef, &RouteOptions::default()).expect("the mesh routes");
        assert_eq!(routed.nets.len(), design.nets.len());
        // The demo cells' pins are on li1: nets are routed from met1 up
        let routed_layers: Vec<&str> = routed
            .layers
            .iter()
            .filter(|l| l.routed)
            .map(|l| l.name.as_str())
            .collect();
        assert_eq!(routed_layers.first(), Some(&"met1"));
        assert!(!routed.layers[0].routed);

        let mut usage: Vec<Vec<u32>> = routed
            .layers
            .iter()
            .map(|l| vec![0; l.usage.len()])
            .collect();
        for (net, route) in design.nets.iter().zip(&routed.nets) {
            let route = route
                .as_ref()
                .unwrap_or_else(|| panic!("{} has no way", net.name));
            assert_eq!(route.ends.len(), net.pins.len());
            assert!(joined(route), "{} is in pieces", net.name);
            for (a, b) in &route.steps {
                if a.0 == b.0 {
                    // Along the layer's direction, to the next cell, on
                    // a layer nets are routed on
                    let layer = &routed.layers[a.0];
                    assert!(layer.routed, "{} on {}", net.name, layer.name);
                    let (along, across) = if layer.horizontal {
                        (a.1.abs_diff(b.1), a.2.abs_diff(b.2))
                    } else {
                        (a.2.abs_diff(b.2), a.1.abs_diff(b.1))
                    };
                    assert_eq!((along, across), (1, 0), "{} on {}", net.name, layer.name);
                    let index = crossing(layer.horizontal, routed.columns, (a.1, a.2), (b.1, b.2));
                    if !route.own.contains(&(a.0, index)) {
                        usage[a.0][index] += 1;
                    }
                } else {
                    // Through a via: the same cell, the next layer
                    assert_eq!((a.1, a.2), (b.1, b.2));
                    assert_eq!(a.0.abs_diff(b.0), 1);
                }
            }
            // Every end starts on a routed layer, over its pin
            for (pin_layer, place) in &route.ends {
                assert!(routed.layers[place.0].routed);
                assert!(place.0 >= *pin_layer);
            }
        }
        // The grid counts what the nets use, and nothing is over
        for (layer, counted) in routed.layers.iter().zip(&usage) {
            assert_eq!(&layer.usage, counted, "{}", layer.name);
        }
        // Vias' pads: half a track of each crossing beside a via that
        // has tracks and that the net's wire does not go over, except
        // where the net lands itself
        let mut pads: Vec<Vec<u32>> = routed
            .layers
            .iter()
            .map(|l| vec![0; l.pads.len()])
            .collect();
        for route in routed.nets.iter().flatten() {
            let index_of = |a: Place, b: Place| {
                crossing(
                    routed.layers[a.0].horizontal,
                    routed.columns,
                    (a.1, a.2),
                    (b.1, b.2),
                )
            };
            let wired: Vec<(usize, usize)> = route
                .steps
                .iter()
                .filter(|(a, b)| a.0 == b.0)
                .map(|(a, b)| (a.0, index_of(*a, *b)))
                .collect();
            let mut vias: Vec<Place> = route
                .steps
                .iter()
                .filter(|(a, b)| a.0 != b.0)
                .flat_map(|(a, b)| [*a, *b])
                .filter(|place| routed.layers[place.0].routed)
                .collect();
            vias.sort_unstable();
            vias.dedup();
            for (layer, column, row) in vias {
                let here = (layer, column, row);
                let mut beside = Vec::new();
                if routed.layers[layer].horizontal {
                    if column > 0 {
                        beside.push(index_of((layer, column - 1, row), here));
                    }
                    if column + 1 < routed.columns {
                        beside.push(index_of(here, (layer, column + 1, row)));
                    }
                } else {
                    if row > 0 {
                        beside.push(index_of((layer, column, row - 1), here));
                    }
                    if row + 1 < routed.rows {
                        beside.push(index_of(here, (layer, column, row + 1)));
                    }
                }
                if beside.iter().any(|i| route.lands.contains(&(layer, *i))) {
                    continue;
                }
                for index in beside {
                    if routed.layers[layer].capacity[index] > 0 && !wired.contains(&(layer, index))
                    {
                        pads[layer][index] += 1;
                    }
                }
            }
        }
        for (layer, counted) in routed.layers.iter().zip(&pads) {
            assert_eq!(&layer.pads, counted, "{}", layer.name);
        }
        assert!(pads.iter().flatten().sum::<u32>() > 0);
        assert_eq!(routed.overflow(), 0);
        assert!(routed.wire_um() > 0.0 && routed.vias() > 0);
        // A mesh placed as a mesh needs about its half perimeter of wire:
        // a grid cell more or less at either end of each net
        let hpwl = design.hpwl(&lef) as f64 / design.dbu as f64;
        let um = routed.side as f64 / design.dbu as f64;
        let slack = 2.0 * um * design.nets.len() as f64;
        assert!(
            (routed.wire_um() - hpwl).abs() < slack,
            "{} against {hpwl}",
            routed.wire_um()
        );
        let text = routed.text();
        assert!(
            text.contains("met1") && text.contains("0 nets over the tracks"),
            "{text}"
        );
    }

    #[test]
    fn a_crossing_holds_the_tracks_that_metal_leaves_free() {
        let lef = demo_lef();
        let (placed, _) = place(&mesh(8), &lef, &with_taps()).expect("the mesh places");
        // First the cells alone, no net landing anywhere
        let mut design = placed.clone();
        design.nets.clear();
        design.pins.clear();
        let routed = route(&design, &lef, &RouteOptions::default()).expect("nothing routes");
        let layer = |name: &str| routed.layers.iter().find(|l| l.name == name).unwrap();
        let side_um = routed.side as f64 / design.dbu as f64;
        // met2 has no metal of the cells: every crossing holds all the
        // tracks of a grid cell (one more or less, as the tracks fall)
        let met2 = layer("met2");
        let tracks = side_um / 0.46;
        let inside = |index: usize| index % routed.columns + 1 < routed.columns;
        for (index, &capacity) in met2.capacity.iter().enumerate() {
            if inside(index) {
                assert!(
                    (f64::from(capacity) - tracks).abs() <= 1.0,
                    "{capacity} of {tracks}"
                );
            }
        }
        // met1 carries the power rails the length of every row: over the
        // rows no crossing has all its tracks, and none has none
        let met1 = layer("met1");
        let tracks = (side_um / 0.34).round() as u32;
        let (x0, y0, x1, y1) = design.core();
        let mut over_rows = 0;
        for row in 0..routed.rows {
            for column in 0..routed.columns - 1 {
                let x = routed.origin.0 + (column as i64 + 1) * routed.side;
                let y = routed.origin.1 + row as i64 * routed.side;
                let capacity =
                    met1.capacity[crossing(true, routed.columns, (column, row), (column + 1, row))];
                assert!(capacity <= tracks + 1);
                if x - routed.side / 2 >= x0
                    && x + routed.side / 2 <= x1
                    && y >= y0
                    && y + routed.side <= y1
                {
                    over_rows += 1;
                    assert!(capacity < tracks && capacity > 0, "{capacity} of {tracks}");
                }
            }
        }
        assert!(over_rows > 0);
        // The cells' own layer is not routed on
        assert!(layer("li1").capacity.iter().all(|&c| c == 0));

        // With the nets, every pin is reached by a via from met1 whose
        // pad takes the track over the pin on the crossing it lies on:
        // met1 has fewer tracks free by about that many, never more
        let with_nets = route(&placed, &lef, &RouteOptions::default()).expect("the mesh routes");
        let free = |routed: &Routed, name: &str| -> u32 {
            let layer = routed.layers.iter().find(|l| l.name == name).unwrap();
            layer.capacity.iter().sum()
        };
        let pins: usize = placed
            .nets
            .iter()
            .map(|net| {
                net.pins
                    .iter()
                    .filter(|pin| matches!(pin, NetPin::Cell { .. }))
                    .count()
            })
            .sum();
        let taken = free(&routed, "met1") - free(&with_nets, "met1");
        assert!(
            taken as usize > pins / 4 && taken as usize <= 2 * pins,
            "{taken} for {pins} pins"
        );
        for (bare, netted) in routed.layers.iter().zip(&with_nets.layers) {
            assert!(bare
                .capacity
                .iter()
                .zip(&netted.capacity)
                .all(|(b, n)| n <= b));
        }
        // A net's landings are on crossings of met1, some of which it
        // may use for nothing
        let mut free_rides = 0;
        for (net, route) in placed.nets.iter().zip(&with_nets.nets) {
            let route = route.as_ref().unwrap();
            let on_cells = net
                .pins
                .iter()
                .any(|pin| matches!(pin, NetPin::Cell { .. }));
            let on_met1 = |(layer, _): &(usize, usize)| with_nets.layers[*layer].name == "met1";
            assert_eq!(on_cells, route.lands.iter().any(on_met1), "{}", net.name);
            assert!(route.own.iter().all(|own| route.lands.contains(own)));
            free_rides += route.own.len();
        }
        assert!(free_rides > 0);
    }

    #[test]
    fn wire_inside_a_grid_cell_is_in_the_way_of_what_crosses_beside_it() {
        let lef = demo_lef();
        // Three nets, each with both its pins in one grid cell of the
        // middle row (cells of 6.9 um). With no cells in the design the
        // lowest routed layer is li1, up the columns with a track every
        // 0.46 um; met1 above it runs along the rows.
        let mut design = across(3, 3);
        let side = 6900;
        let low = side + 345;
        for (net, column, (ax, ay), (bx, by)) in [
            // on one track, one pin near the cell's lower edge and one
            // near its upper
            (0, 5, (345, low), (345, low + 6210)),
            // two tracks apart, both in the lower half
            (1, 9, (345, low), (1265, low + 690)),
            // five tracks apart at one height, both in the left half
            (2, 13, (345, low), (2645, low)),
        ] {
            for (pin, (x, y)) in [(2 * net, (ax, ay)), (2 * net + 1, (bx, by))] {
                design.pins[pin].x = column as i64 * side + x;
                design.pins[pin].y = y;
            }
        }
        let routed = route(&design, &lef, &RouteOptions::default()).expect("the nets route");
        let layer = |name: &str| routed.layers.iter().find(|l| l.name == name).unwrap();
        let (li1, met1) = (layer("li1"), layer("met1"));
        assert!(li1.routed && !li1.horizontal && met1.horizontal);
        let along = |column: usize| crossing(true, 20, (column, 1), (column + 1, 1));
        let up = |column: usize, row: usize| crossing(false, 20, (column, row), (column, row + 1));
        // A wire over a crossing comes as far as a spot 0.345 um from
        // the boundary with a chance of 1 - 0.345 / 3.45 = 0.9, and
        // 1.035 um from it with 0.7.
        //
        // The first net's wire runs along one pin's track into the
        // other pin's half of the cell: half a track (it may start from
        // either pin) of the crossing below and of the one above, 0.45
        // of a track with the chance: one half track each, rounded
        assert_eq!((li1.local[up(5, 0)], li1.local[up(5, 1)]), (1, 1));
        // The second net jogs on li1 over the one track between its
        // pins' own, at either pin: (0.9 + 0.7) / 2 of a track of the
        // crossing below, two half tracks rounded; nothing above, and
        // nothing on met1
        assert_eq!((li1.local[up(9, 0)], li1.local[up(9, 1)]), (2, 0));
        assert_eq!((met1.local[along(8)], met1.local[along(9)]), (0, 0));
        // The third net's pins are too far apart to jog: a piece of
        // met1 from one to the other, in the way of what comes from
        // the cell to the left as far as its left end (0.9 of a track,
        // two half tracks rounded), and nothing on li1
        assert_eq!((met1.local[along(12)], met1.local[along(13)]), (2, 0));
        assert_eq!((li1.local[up(13, 0)], li1.local[up(13, 1)]), (0, 0));
        // That is all there is
        assert_eq!(li1.local.iter().sum::<u32>(), 4);
        assert_eq!(met1.local.iter().sum::<u32>(), 2);
        // and it counts as taken where a net wants to cross
        assert_eq!(met1.halves(along(12)), 2);
    }

    #[test]
    fn a_net_runs_on_from_its_landing_only_where_its_track_is_clear() {
        let lef = demo_lef();
        // Four nets from the middle of the die to its right edge. The
        // first two land on one track of met1, the second right in the
        // first one's way to the next grid cell; the third lands alone
        // on a track of its own; the fourth lands on the first two's
        // track, well before them
        let mut design = across(4, 3);
        let side = 6900;
        let track = |k: i64| 170 + 340 * k;
        let y = track((side + side / 2) / 340);
        assert_eq!(y / side, 1);
        for (net, x, at) in [
            (0, 5 * side + 4000, y),
            (1, 5 * side + 6000, y),
            (2, 5 * side + 4000, track(y / 340 + 4)),
            (3, 3 * side + 1000, y),
        ] {
            design.pins[2 * net].x = x;
            design.pins[2 * net].y = at;
            // each to its own height at the right edge
            design.pins[2 * net + 1].y = side + 1000 + 1020 * net as i64;
        }
        let routed = route(&design, &lef, &RouteOptions::default()).expect("the nets route");
        let met1 = routed.layers.iter().position(|l| l.name == "met1").unwrap();
        let over = |column: usize| (met1, crossing(true, 20, (column, 1), (column + 1, 1)));
        let net = |n: usize| routed.nets[n].as_ref().unwrap();
        // Each lands on the crossing whose stretch (from the middle of
        // one grid cell to the middle of the next) it lies in
        assert!(net(0).lands.contains(&over(5)));
        assert!(net(1).lands.contains(&over(5)));
        assert!(net(2).lands.contains(&over(5)));
        assert!(net(3).lands.contains(&over(2)));
        // The first cannot run on to the right past the second, the
        // others can
        assert!(!net(0).own.contains(&over(5)));
        assert!(net(1).own.contains(&over(5)));
        assert!(net(2).own.contains(&over(5)));
        assert!(net(3).own.contains(&over(2)));
        // The two tracks landed on are out of that crossing's count,
        // once each
        let capacity = |column: usize| routed.layers[met1].capacity[over(column).1];
        assert_eq!(capacity(5) + 2, capacity(8));
        assert_eq!(capacity(2) + 1, capacity(8));
        // Where the first net crosses there all the same it takes a
        // track like any other net (as the fourth does, come from
        // farther off); the second and third take none
        let crosses = |n: usize| {
            net(n)
                .steps
                .iter()
                .any(|(a, b)| a.0 == met1 && b.0 == met1 && a.2 == 1 && a.1.min(b.1) == 5)
        };
        let counted = [0, 3].into_iter().filter(|&n| crosses(n)).count() as u32;
        assert_eq!(routed.layers[met1].usage[over(5).1], counted);
        assert_eq!(routed.overflow(), 0);
    }

    /// `count` nets straight across a die of `rows` grid cells' height,
    /// all through its middle row: pins on met1 at the left and the right
    /// edge, no cells
    fn across(count: usize, rows: i64) -> Design {
        let side = 6900;
        let width = 20 * side;
        let mut design = Design {
            name: "across".to_string(),
            dbu: 1000,
            die: (0, 0, width, rows * side),
            rows: Vec::new(),
            tracks: Vec::new(),
            components: Vec::new(),
            pins: Vec::new(),
            nets: Vec::new(),
            power: None,
        };
        let y = (rows / 2) * side + 100;
        for net in 0..count {
            for (name, x, is_input) in [("a", 100, true), ("b", width - 100, false)] {
                design.pins.push(Pin {
                    name: format!("{name}[{net}]"),
                    net,
                    is_input,
                    layer: "met1".to_string(),
                    shape: (-70, -70, 70, 70),
                    x,
                    y: y + 150 * net as i64,
                    placed: true,
                });
            }
            design.nets.push(Net {
                name: format!("n{net}"),
                pins: vec![NetPin::Port(2 * net), NetPin::Port(2 * net + 1)],
                is_clock: false,
                weight: 1.0,
            });
        }
        design
    }

    #[test]
    fn nets_that_do_not_fit_one_row_of_the_grid_take_the_next() {
        let lef = demo_lef();
        // Forty nets across where met1 has twenty tracks to a grid cell
        let design = across(40, 3);
        let routed = route(&design, &lef, &RouteOptions::default()).expect("the nets route");
        assert_eq!((routed.columns, routed.rows), (20, 3));
        let met1 = routed.layers.iter().position(|l| l.name == "met1").unwrap();
        let capacity = routed.layers[met1].capacity[crossing(true, 20, (9, 1), (10, 1))];
        assert!((19..=21).contains(&capacity), "{capacity}");
        // The shortest ways are all through the middle row on met1,
        // which holds half of them: the rest go by another row or
        // another layer, and every crossing has room
        assert_eq!(routed.overflow(), 0, "{}", routed.text());
        let through = |row: usize| {
            routed.layers[met1].usage[crossing(true, 20, (9, row), (10, row))]
                + routed
                    .layers
                    .iter()
                    .enumerate()
                    .filter(|(index, l)| l.horizontal && *index != met1)
                    .map(|(_, l)| l.usage[crossing(true, 20, (9, row), (10, row))])
                    .sum::<u32>()
        };
        assert_eq!(through(0) + through(1) + through(2), 40);
        let on_met1 = routed.layers[met1].usage[crossing(true, 20, (9, 1), (10, 1))];
        assert!(
            on_met1 > 0 && on_met1 <= capacity,
            "{on_met1} of {capacity}"
        );
        for net in routed.nets.iter().flatten() {
            assert!(joined(net));
        }
    }

    #[test]
    fn a_via_takes_half_a_track_beside_it_where_its_net_has_no_wire() {
        let lef = demo_lef();
        // One net from the lower left to the upper right: along met1,
        // up a vertical layer, along met1 again, or the like
        let mut design = across(1, 5);
        design.pins[0].y = 100;
        let routed = route(&design, &lef, &RouteOptions::default()).expect("the net routes");
        let net = routed.nets[0].as_ref().unwrap();
        assert!(joined(net));
        // The wire up the die is on one layer, in one column
        let up: Vec<(Place, Place)> = net
            .steps
            .iter()
            .copied()
            .filter(|(a, b)| a.0 == b.0 && !routed.layers[a.0].horizontal)
            .collect();
        assert!(!up.is_empty(), "{:?}", net.steps);
        let (vertical, column) = (up[0].0 .0, up[0].0 .1);
        assert!(up
            .iter()
            .all(|(a, b)| (a.0, a.1, b.1) == (vertical, column, column)));
        let (low, high) = up.iter().fold((usize::MAX, 0), |(low, high), (a, b)| {
            (low.min(a.2).min(b.2), high.max(a.2).max(b.2))
        });
        // The wire's own crossings carry the wire and no pad; the one
        // past either end, where there is one, half a track for the pad
        // of the via the wire ends in
        let layer = &routed.layers[vertical];
        let at = |row: usize| crossing(false, routed.columns, (column, row), (column, row + 1));
        for row in low..high {
            assert_eq!((layer.usage[at(row)], layer.pads[at(row)]), (1, 0));
        }
        let mut halves = 0;
        if low > 0 {
            assert_eq!((layer.usage[at(low - 1)], layer.pads[at(low - 1)]), (0, 1));
            halves += 1;
        }
        if high + 1 < routed.rows {
            assert_eq!((layer.usage[at(high)], layer.pads[at(high)]), (0, 1));
            halves += 1;
        }
        assert_eq!(layer.pads.iter().sum::<u32>(), halves);
        // Half tracks count towards what is used of the layer
        let used = routed
            .layer_use()
            .into_iter()
            .find(|l| l.name == layer.name)
            .unwrap();
        assert_eq!(
            used.usage,
            (2 * (high - low) as u64 + u64::from(halves)).div_ceil(2)
        );
        assert_eq!(routed.overflow(), 0);
    }

    #[test]
    fn what_cannot_fit_is_reported_as_over() {
        let mut lef = demo_lef();
        // Nothing above met2, and a die one grid cell high: forty nets
        // and one horizontal layer of twenty tracks
        lef.layers.truncate(3);
        let design = across(40, 1);
        let options = RouteOptions {
            rounds: 5,
            ..Default::default()
        };
        let routed = route(&design, &lef, &options).expect("the nets route");
        assert_eq!(routed.rounds, 5);
        assert!(routed.overflow() >= 19 * 19, "{}", routed.text());
        let met1 = routed
            .layer_use()
            .into_iter()
            .find(|l| l.name == "met1")
            .unwrap();
        assert!(met1.fullest >= 1.9 && met1.overflow == routed.overflow());
        assert!(!routed.text().contains(" 0 nets over the tracks"));
        // Every net is still routed whole
        assert!(routed.nets.iter().flatten().all(joined));
    }

    #[test]
    fn guides_give_each_nets_boxes_layer_by_layer() {
        let lef = demo_lef();
        let (design, _) = place(&mesh(4), &lef, &with_taps()).expect("the mesh places");
        let routed = route(&design, &lef, &RouteOptions::default()).expect("the mesh routes");
        let guides = routed.guides(&design);
        // One block for every net, in the design's order
        let names: Vec<&str> = guides
            .lines()
            .zip(guides.lines().skip(1))
            .filter(|(_, next)| *next == "(")
            .map(|(name, _)| name)
            .collect();
        let nets: Vec<&str> = design.nets.iter().map(|n| n.name.as_str()).collect();
        assert_eq!(names, nets);
        assert_eq!(guides.lines().filter(|l| *l == ")").count(), nets.len());
        // A gate's output: boxes on li1 over its pins (the cells' pins
        // are there), and on met1 above them where its route starts
        let terminals = Terminals::of(&design, &lef);
        let net = design.nets.iter().position(|n| n.name == "n_0_0").unwrap();
        let block: Vec<(i64, i64, i64, i64, &str)> = guides
            .split("n_0_0\n(\n")
            .nth(1)
            .unwrap()
            .split("\n)")
            .next()
            .unwrap()
            .lines()
            .map(|line| {
                let f: Vec<&str> = line.split(' ').collect();
                let n = |i: usize| f[i].parse::<i64>().unwrap();
                (n(0), n(1), n(2), n(3), f[4])
            })
            .collect();
        for terminal in &terminals.nets[net] {
            let (x, y) = terminals.position(&design, terminal);
            for layer in ["li1", "met1"] {
                assert!(
                    block.iter().any(|&(x0, y0, x1, y1, l)| l == layer
                        && x0 <= x
                        && x < x1
                        && y0 <= y
                        && y < y1),
                    "no {layer} box over ({x}, {y}) in {block:?}"
                );
            }
        }
        // Boxes are whole grid cells inside the die
        for &(x0, y0, x1, y1, _) in &block {
            assert!(x0 < x1 && y0 < y1);
            assert_eq!((x0 - routed.origin.0) % routed.side, 0);
            assert_eq!((y0 - routed.origin.1) % routed.side, 0);
            assert!(
                x1 <= design.die.2.max(x0 + routed.side)
                    && y1 <= design.die.3.max(y0 + routed.side)
            );
        }
    }

    #[test]
    fn a_stretch_that_passes_no_pin_lies_near_what_it_joins() {
        let lef = demo_lef();
        let (design, _) = place(&mesh(8), &lef, &with_taps()).expect("the mesh places");
        let mut routed = route(&design, &lef, &RouteOptions::default()).expect("the mesh routes");
        let terminals = Terminals::of(&design, &lef);
        // A net of two pins in one column of grid cells, rows apart,
        // with a column to its right
        let (net, a, b) = routed
            .nets
            .iter()
            .enumerate()
            .find_map(|(n, route)| {
                let route = route.as_ref()?;
                let [a, b] = route.ends.as_slice() else {
                    return None;
                };
                let (a, b) = (a.1, b.1);
                (a.1 == b.1 && a.2 != b.2 && a.1 + 1 < routed.columns && a.0 == 1 && b.0 == 1)
                    .then_some((n, a, b))
            })
            .expect("the mesh has such a net");
        // Send it round by the next column: out on met1, up or down
        // on met2, back on met1
        let column = a.1 + 1;
        let mut steps = vec![
            ((1, a.1, a.2), (1, column, a.2)),
            ((1, column, a.2), (2, column, a.2)),
        ];
        let (first, last) = (a.2.min(b.2), a.2.max(b.2));
        for row in first..last {
            steps.push(((2, column, row), (2, column, row + 1)));
        }
        steps.push(((2, column, b.2), (1, column, b.2)));
        steps.push(((1, column, b.2), (1, a.1, b.2)));
        routed.nets[net].as_mut().unwrap().steps = steps;

        let wire = routed.wires(&design, &lef, &terminals)[net]
            .clone()
            .expect("the net has a wire");
        let runs: Vec<&Run> = wire.links.iter().flat_map(|link| &link.runs).collect();
        // The stretch up the next column lies at that column's near
        // edge, not at its middle
        let edge = routed.origin.0 + column as i64 * routed.side;
        let up: Vec<&&Run> = runs.iter().filter(|run| !run.horizontal).collect();
        assert!(!up.is_empty());
        for run in &up {
            assert_eq!((run.layer, run.at), (2, edge), "{run:?}");
            assert_eq!(run.within, Some((edge, edge + routed.side - 1)));
        }
        // So the wire is the way between the pins by that edge
        let position = |pin: usize| terminals.position(&design, &terminals.nets[net][pin]);
        let (p, q) = (position(0), position(1));
        assert!(p.0 < edge && q.0 < edge);
        let length: f64 = runs
            .iter()
            .map(|run| run.weight * (run.to - run.from).abs() as f64)
            .sum();
        let expected = ((edge - p.0) + (edge - q.0) + (p.1 - q.1).abs()) as f64;
        assert!(
            (length - expected).abs() < 1e-6,
            "{length} against {expected}"
        );
    }

    #[test]
    fn a_via_is_priced_as_the_track_its_pads_take() {
        // Two pitches of the fifteen to a grid cell
        let options = RouteOptions::default();
        assert!((options.via - 2.0 / options.tracks as f64).abs() < 1e-12);

        // Priced like a whole step of wire, routes go round to save
        // vias: more wire, fewer vias, for the same nets on the same grid
        let lef = demo_lef();
        let (design, _) = place(&mesh(12), &lef, &with_taps()).expect("the mesh places");
        let steps = |routed: &Routed| -> usize {
            routed
                .nets
                .iter()
                .flatten()
                .map(|net| net.steps.iter().filter(|(a, b)| a.0 == b.0).count())
                .sum()
        };
        let cheap = route(&design, &lef, &options).expect("the mesh routes");
        let dear = route(
            &design,
            &lef,
            &RouteOptions {
                via: 1.0,
                ..options
            },
        )
        .expect("the mesh routes");
        assert!(cheap.nets.iter().flatten().all(joined));
        assert!(
            steps(&cheap) <= steps(&dear),
            "{} steps against {}",
            steps(&cheap),
            steps(&dear)
        );
        assert!(
            cheap.vias() >= dear.vias(),
            "{} vias against {}",
            cheap.vias(),
            dear.vias()
        );
        assert!(steps(&cheap) < steps(&dear) || cheap.vias() == dear.vias());
    }

    #[test]
    fn a_routes_wire_is_a_tree_from_the_driver_that_reaches_every_pin() {
        let lef = demo_lef();
        let (design, _) = place(&mesh(8), &lef, &with_taps()).expect("the mesh places");
        let routed = route(&design, &lef, &RouteOptions::default()).expect("the mesh routes");
        let terminals = Terminals::of(&design, &lef);
        let wires = routed.wires(&design, &lef, &terminals);
        assert_eq!(wires.len(), design.nets.len());
        let mcon = lef.layers[0]
            .cut_above
            .as_ref()
            .expect("the fixture has cut rules")
            .resistance_ohm;
        assert_eq!(mcon, 9.3);

        let (mut seen, mut over_cells) = (0, 0);
        for (n, (net, wire)) in design.nets.iter().zip(&wires).enumerate() {
            let route = routed.nets[n].as_ref().expect("every net is routed");
            let wire = wire
                .as_ref()
                .unwrap_or_else(|| panic!("{} has no wire", net.name));
            seen += 1;
            // The driver first, then every other pin once
            let driver = driver_of(&design, &lef, net).expect("every net is driven");
            assert_eq!(wire.ends[0], driver, "{}", net.name);
            let mut pins = wire.ends.clone();
            pins.sort_unstable();
            assert_eq!(pins, (0..net.pins.len()).collect::<Vec<_>>());

            // A tree: one connection fewer than points, each from a
            // point already reached, to one not reached before
            let points = wire.ends.len() + wire.joints;
            assert_eq!(wire.links.len(), points - 1, "{}", net.name);
            let position =
                |end: usize| terminals.position(&design, &terminals.nets[n][wire.ends[end]]);
            let mut at: Vec<Option<(f64, f64)>> = vec![None; points];
            let start = position(0);
            at[0] = Some((start.0 as f64, start.1 as f64));
            let mut length = 0.0;
            for link in &wire.links {
                let from = at[link.from]
                    .unwrap_or_else(|| panic!("{}: {link:?} before what leads to it", net.name));
                assert!(
                    at[link.to].is_none(),
                    "{}: {link:?} closes a ring",
                    net.name
                );
                // Where its pieces lead: a connection round a corner is
                // half each way, so the halves add up to the whole
                let mut to = from;
                for run in &link.runs {
                    assert_eq!(
                        run.horizontal, routed.layers[run.layer].horizontal,
                        "{}: {run:?} runs across its layer",
                        net.name
                    );
                    assert!(routed.layers[run.layer].routed, "{}: {run:?}", net.name);
                    let step = run.weight * (run.to - run.from) as f64;
                    if run.horizontal {
                        to.0 += step;
                    } else {
                        to.1 += step;
                    }
                    length += step.abs();
                }
                assert!(
                    link.via_ohm == 0.0 || link.runs.is_empty(),
                    "{}: {link:?}",
                    net.name
                );
                at[link.to] = Some(to);
            }
            // Followed from the driver, the pieces end on every pin
            for (end, reached) in at.iter().enumerate().take(wire.ends.len()) {
                let (x, y) = position(end);
                assert_eq!(
                    *reached,
                    Some((x as f64, y as f64)),
                    "{}: end {end} of {wire:?}",
                    net.name
                );
            }
            // A pin joins the wire where it is nearest: by no longer
            // a way than to any stretch that passes its grid cell
            let length_of = |link: &Link| -> f64 {
                link.runs
                    .iter()
                    .map(|run| run.weight * (run.to - run.from).abs() as f64)
                    .sum()
            };
            for (end, &pin) in wire.ends.iter().enumerate() {
                let (_, place) = route.ends[pin];
                let low = (
                    (routed.origin.0 + place.1 as i64 * routed.side) as f64,
                    (routed.origin.1 + place.2 as i64 * routed.side) as f64,
                );
                let high = (
                    low.0 + (routed.side - 1) as f64,
                    low.1 + (routed.side - 1) as f64,
                );
                // The point the pin's wire starts from: over the pin,
                // at the top of its vias
                let of_end = |point: usize| -> Vec<&Link> {
                    wire.links
                        .iter()
                        .filter(|l| l.from == point || l.to == point)
                        .collect()
                };
                let mut point = end;
                if let [only] = of_end(end).as_slice() {
                    if only.via_ohm > 0.0 {
                        point = if only.from == end { only.to } else { only.from };
                    }
                }
                let taken = of_end(point)
                    .into_iter()
                    .filter(|l| l.via_ohm == 0.0)
                    .map(length_of)
                    .fold(f64::INFINITY, f64::min);
                let here = at[end].unwrap();
                for link in &wire.links {
                    let [run] = link.runs.as_slice() else {
                        continue;
                    };
                    if run.within.is_none() {
                        continue;
                    }
                    let (cell_low, cell_high, across, along) = if run.horizontal {
                        (low.0, high.0, (low.1, high.1), here.0)
                    } else {
                        (low.1, high.1, (low.0, high.0), here.1)
                    };
                    let from = (run.from.min(run.to) as f64).max(cell_low);
                    let to = (run.from.max(run.to) as f64).min(cell_high);
                    let level = run.at as f64;
                    if from > to || level < across.0 || level > across.1 {
                        continue;
                    }
                    let off = if run.horizontal { here.1 } else { here.0 };
                    let to_it = (along - along.clamp(from, to)).abs() + (off - level).abs();
                    assert!(
                        taken <= to_it + 1e-6,
                        "{}: end {end} goes {taken} with {run:?} {to_it} away",
                        net.name
                    );
                }
            }
            // No shorter than the box around the pins asks, no longer
            // than its grid cells allow (a stretch between neighbouring
            // cells or from a pin to its cell's joint is under two
            // sides)
            let along = route.steps.iter().filter(|(a, b)| a.0 == b.0).count();
            assert!(
                length >= terminals.net_hpwl(&design, n) as f64,
                "{}",
                net.name
            );
            assert!(
                length <= (2 * routed.side) as f64 * (along + net.pins.len()) as f64,
                "{}",
                net.name
            );
            // A cell's pin is on li1 and its route starts on met1 or
            // above: a contact of its own at least
            for (end, &pin) in wire.ends.iter().enumerate() {
                let (layer, place) = route.ends[pin];
                if layer >= place.0 {
                    continue;
                }
                let up: Vec<&Link> = wire
                    .links
                    .iter()
                    .filter(|l| l.from == end || l.to == end)
                    .collect();
                assert_eq!(up.len(), 1, "{}: {up:?}", net.name);
                assert!(up[0].runs.is_empty() && up[0].via_ohm >= mcon);
            }
            // A change of layer along the way is a via with its ohms
            let vias = route.steps.iter().filter(|(a, b)| a.0 != b.0).count();
            let with_ohms = wire.links.iter().filter(|l| l.via_ohm > 0.0).count();
            assert!(with_ohms >= vias, "{}", net.name);
            if !route.steps.is_empty() {
                over_cells += 1;
            }
        }
        assert_eq!(seen, design.nets.len());
        assert!(
            over_cells > 10,
            "only {over_cells} nets leave their grid cell"
        );
    }
}
