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
//!   metal that is there before routing (see [`fixed_metal`]) comes
//!   nearer to it than a wire may, between the middles of the two cells.
//!   The crossing's capacity is the number of such tracks.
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
//! Not done: the wires of a power grid above the rails as blockages (no
//! grid is built yet), timing as a cost (every net takes its cheapest
//! way by length and room), and estimating each net's resistance and
//! capacitance from its route instead of from a tree over its pins.

use super::design::{Design, NetPin, Terminals};
use super::lef::{Direction, Lef};
use super::wires::fixed_metal;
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
    /// What a via costs, in steps from one grid cell to the next
    pub via: f64,
    /// Rounds of taking up and routing again the nets through crossings
    /// that are over
    pub rounds: usize,
}

impl Default for RouteOptions {
    fn default() -> Self {
        RouteOptions {
            tracks: 15,
            via: 1.0,
            rounds: 40,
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
    /// Wire on the layer, in microns (steps between grid cells)
    pub wire_um: f64,
    /// Tracks over all crossings, and nets over all crossings
    pub capacity: u64,
    pub usage: u64,
    /// Nets beyond the tracks, over all crossings that are over
    pub overflow: u64,
    /// The fullest crossing: nets over tracks
    pub fullest: f64,
}

impl GridLayer {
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
        self.layers
            .iter()
            .filter(|layer| layer.routed)
            .map(|layer| {
                let mut used = LayerUse {
                    name: layer.name.clone(),
                    wire_um: 0.0,
                    capacity: 0,
                    usage: 0,
                    overflow: 0,
                    fullest: 0.0,
                };
                for (&capacity, &usage) in layer.capacity.iter().zip(&layer.usage) {
                    used.capacity += u64::from(capacity);
                    used.usage += u64::from(usage);
                    used.overflow += u64::from(usage.saturating_sub(capacity));
                    used.wire_um += f64::from(usage) * um;
                    if usage > 0 {
                        let full = f64::from(usage) / f64::from(capacity.max(1));
                        let full = if capacity == 0 { f64::INFINITY } else { full };
                        used.fullest = used.fullest.max(full);
                    }
                }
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

/// The index of the crossing between two neighbouring cells of a layer
fn crossing(horizontal: bool, columns: usize, a: (usize, usize), b: (usize, usize)) -> usize {
    if horizontal {
        a.1 * (columns - 1) + a.0.min(b.0)
    } else {
        a.1.min(b.1) * columns + a.0
    }
}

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
    from: Vec<u32>,
    stamp: Vec<u32>,
    search: u32,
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
    fn step(&self, layer: usize, index: usize) -> f64 {
        let this = &self.layers[layer];
        let over = (this.usage[index] + 1).saturating_sub(this.capacity[index]);
        (1.0 + self.history[layer][index]) * (1.0 + self.pressure * f64::from(over))
    }

    /// Join `ends` (places, the first joined first) by cheapest ways,
    /// inside the box `within` (columns and rows, inclusive)
    fn join(
        &mut self,
        ends: &[Place],
        within: (usize, usize, usize, usize),
    ) -> Vec<(Place, Place)> {
        let mut steps: Vec<(Place, Place)> = Vec::new();
        let mut tree: Vec<usize> = vec![self.node(ends[0])];
        let mut wanted: Vec<usize> = ends[1..].iter().map(|end| self.node(*end)).collect();
        wanted.retain(|node| *node != tree[0]);
        wanted.sort_unstable();
        wanted.dedup();
        let (c0, c1, r0, r1) = within;
        while !wanted.is_empty() {
            self.search += 1;
            let search = self.search;
            let mut heap: BinaryHeap<(Reverse<Cost>, Reverse<usize>)> = BinaryHeap::new();
            for &node in &tree {
                self.cost[node] = 0.0;
                self.from[node] = u32::MAX;
                self.stamp[node] = search;
                heap.push((Reverse(Cost(0.0)), Reverse(node)));
            }
            let mut reached = None;
            while let Some((Reverse(Cost(cost)), Reverse(node))) = heap.pop() {
                if cost > self.cost[node] {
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
                            next[slot] = (Some((layer, to.0, to.1)), self.step(layer, index));
                        }
                    }
                }
                // Through a via: up, and down as far as the cells' own
                // layers (a pin may be on one)
                if layer + 1 < self.layers.len() {
                    next[2] = (Some((layer + 1, column, row)), self.options.via);
                }
                if layer > 0 {
                    next[3] = (Some((layer - 1, column, row)), self.options.via);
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
                    let total = cost + price;
                    if self.stamp[to_node] != search || total < self.cost[to_node] {
                        self.stamp[to_node] = search;
                        self.cost[to_node] = total;
                        self.from[to_node] = node as u32;
                        heap.push((Reverse(Cost(total)), Reverse(to_node)));
                    }
                }
            }
            let Some(mut node) = reached else {
                // Nothing reaches the rest inside the box: the caller
                // widens it
                return Vec::new();
            };
            wanted.retain(|w| *w != node);
            while self.from[node] != u32::MAX {
                let before = self.from[node] as usize;
                steps.push((self.place(before), self.place(node)));
                tree.push(node);
                node = before;
            }
        }
        steps
    }

    /// Count a net's steps on the crossings they go over, or take them off
    fn count(&mut self, steps: &[(Place, Place)], on: bool) {
        for (a, b) in steps {
            if a.0 != b.0 {
                continue;
            }
            let horizontal = self.layers[a.0].horizontal;
            let index = crossing(horizontal, self.columns, (a.1, a.2), (b.1, b.2));
            let usage = &mut self.layers[a.0].usage[index];
            if on {
                *usage += 1;
            } else {
                *usage -= 1;
            }
        }
    }

    /// Whether any of a net's steps goes over a crossing that is over
    fn is_over(&self, steps: &[(Place, Place)]) -> bool {
        steps.iter().any(|(a, b)| {
            a.0 == b.0 && {
                let this = &self.layers[a.0];
                let index = crossing(this.horizontal, self.columns, (a.1, a.2), (b.1, b.2));
                this.usage[index] > this.capacity[index]
            }
        })
    }
}

/// Route every net of a placed design over the grid
pub fn route(design: &Design, lef: &Lef, options: &RouteOptions) -> Result<Routed> {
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
            // Crossings: the tracks free between the two cells' middles
            let (along, across) = if is_horizontal {
                (columns, rows)
            } else {
                (rows, columns)
            };
            let (along_origin, across_origin) = if is_horizontal { (x0, y0) } else { (y0, x0) };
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

    // Every net's ends on the grid
    let terminals = Terminals::of(design, lef);
    let column_of = |x: i64| ((x - x0).div_euclid(side)).clamp(0, columns as i64 - 1) as usize;
    let row_of = |y: i64| ((y - y0).div_euclid(side)).clamp(0, rows as i64 - 1) as usize;
    let mut ends: Vec<Vec<(usize, Place)>> = Vec::with_capacity(design.nets.len());
    for (net, its) in design.nets.iter().zip(&terminals.nets) {
        let mut found = Vec::with_capacity(its.len());
        for (pin, terminal) in net.pins.iter().zip(its) {
            let (x, y) = terminals.position(design, terminal);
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
            // A pin below the routed layers is left through vias at once
            found.push((pin_layer, (pin_layer.max(lowest), column_of(x), row_of(y))));
        }
        ends.push(found);
    }

    let nodes = layers.len() * rows * columns;
    let mut router = Router {
        options,
        columns,
        rows,
        history: layers.iter().map(|l| vec![0.0; l.capacity.len()]).collect(),
        layers,
        pressure: 0.5,
        cost: vec![0.0; nodes],
        from: vec![u32::MAX; nodes],
        stamp: vec![0; nodes],
        search: 0,
    };

    // Short nets first: they have the least choice of way
    let mut order: Vec<usize> = (0..design.nets.len())
        .filter(|&net| ends[net].len() >= 2)
        .collect();
    order.sort_by_key(|&net| (terminals.net_hpwl(design, net), net));
    let mut routes: Vec<Option<NetRoute>> = vec![None; design.nets.len()];
    let route_net = |router: &mut Router, net: usize, widen: usize| -> Vec<(Place, Place)> {
        let places: Vec<Place> = ends[net].iter().map(|(_, place)| *place).collect();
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
            let steps = router.join(&places, within);
            if !steps.is_empty() || within == (0, columns - 1, 0, rows - 1) {
                return steps;
            }
            margin = columns.max(rows);
        }
    };
    for &net in &order {
        let steps = route_net(&mut router, net, 0);
        router.count(&steps, true);
        routes[net] = Some(NetRoute {
            steps,
            ends: ends[net].clone(),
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
                    .is_some_and(|r| router.is_over(&r.steps))
            })
            .collect();
        if over.is_empty() {
            break;
        }
        rounds += 1;
        // What is over now is remembered against the crossing
        for (layer, history) in router.layers.iter().zip(router.history.iter_mut()) {
            for (index, past) in history.iter_mut().enumerate() {
                let beyond = layer.usage[index].saturating_sub(layer.capacity[index]);
                if beyond > 0 {
                    *past += f64::from(beyond) / f64::from(layer.capacity[index].max(1));
                }
            }
        }
        router.pressure *= 1.5;
        for net in over {
            let old = routes[net].take().expect("the net was routed");
            router.count(&old.steps, false);
            let steps = route_net(&mut router, net, rounds);
            router.count(&steps, true);
            routes[net] = Some(NetRoute {
                steps,
                ends: old.ends,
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
                    usage[a.0]
                        [crossing(layer.horizontal, routed.columns, (a.1, a.2), (b.1, b.2))] += 1;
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
        let (design, _) = place(&mesh(8), &lef, &with_taps()).expect("the mesh places");
        let routed = route(&design, &lef, &RouteOptions::default()).expect("the mesh routes");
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
}
