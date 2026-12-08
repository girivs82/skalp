//! Router lookahead: the cost of reaching a tile from a wire, learned from
//! the routing graph by wire class.
//!
//! The displacement bound ([`RoutingGraph::cost_lower_bound`]) counts each
//! PIP by how far it moves a wire's home tile, and a long wire's home is one
//! end of it, so a single PIP can move the home a dozen tiles. On a Nexus
//! device that made the bound three PIPs for paths costing nine to twelve,
//! and the search expanded far more than it needed. Like VPR's lookahead,
//! this measures instead: for each class of wire (the same wire in every
//! tile, such as the tracks of the 6-tile horizontal wires), the least cost
//! of reaching a tile from a wire of the class, by the wire's displacement
//! from the tile. A wire of that class anywhere else is estimated by its
//! displacement to the sink's tile.
//!
//! One search measures every class at once: backwards from all the wires of
//! a tile near the middle of the device, over the wires within the radius.
//! Each wire it reaches gives the cost from its class at its displacement.
//! (A search forwards from one wire of each class, to every tile around it,
//! took 27 s on four cores for the 166 classes of a 100k-LUT device, on
//! every run: a third of the run time of a small design.)
//!
//! The same searches, run over the PIPs' timing terms instead of their base
//! costs, give the least delay to each tile, which a timing-driven search
//! adds (scaled by the net's timing weight) the way it adds the base cost
//! estimate. Each table is minimised on its own, so their weighted sum never
//! exceeds the cost of a path that minimises the sum.
//!
//! The fabric repeats, but not perfectly (block RAM and DSP columns, IO
//! edges), so the estimate is not a strict bound everywhere: it is the
//! least over the wires of the class around two sample tiles, and the
//! router uses it for speed the way VPR does.

use super::graph::RoutingGraph;
use crate::device::WireId;
use std::cmp::Reverse;
use std::collections::BinaryHeap;

/// Tiles around a sample wire whose costs are measured, along each axis
pub(super) const RADIUS: i32 = 20;

const SIDE: usize = (2 * RADIUS + 1) as usize;

/// Least cost and least delay from a wire of each class to each tile
/// within [`RADIUS`]
#[derive(Debug, Clone, Default)]
pub struct Lookahead {
    /// Per class, `SIDE * SIDE` costs indexed by displacement (infinite
    /// where no path was found), or none for a class too rare to measure
    tables: Vec<Option<Box<[f32]>>>,
    /// The same for the PIPs' timing terms
    delays: Vec<Option<Box<[f32]>>>,
}

/// What a lookahead search adds up along a path
#[derive(Clone, Copy)]
enum Measure {
    /// The PIPs' base costs
    Cost,
    /// The PIPs' timing terms
    Delay,
}

impl Lookahead {
    /// Measure every class with a wire in a good share of the tiles
    pub(super) fn build(graph: &RoutingGraph, class: &[u32], class_count: usize) -> Self {
        let n = graph.wire_count();
        let fabric = |w: usize| {
            let wire = WireId(w as u32);
            graph.tile(wire).filter(|_| !graph.is_global(wire))
        };
        let (width, height) = (0..n)
            .filter_map(|w| graph.tile(WireId(w as u32)))
            .fold((0, 0), |(a, b), (x, y)| (a.max(x + 1), b.max(y + 1)));
        let tiles = (width as usize * height as usize).max(1);
        // A class present in a good share of the tiles is part of the
        // repeating fabric; the rest (hard block pins) keep the plain bound
        let min_count = (tiles / 8).max(16);
        let mut members = vec![0usize; class_count];
        for &c in class {
            members[c as usize] += 1;
        }

        // The sample tiles: tiles of the commonest kind (by their number of
        // fabric wires), nearest the middle of the device and a little off
        // it, so that a block RAM column or an empty tile is never one
        let mut per_tile = vec![0u32; tiles];
        for w in 0..n {
            if let Some((x, y)) = fabric(w) {
                per_tile[y as usize * width as usize + x as usize] += 1;
            }
        }
        let mut kinds: std::collections::BTreeMap<u32, usize> = std::collections::BTreeMap::new();
        for &wires in per_tile.iter().filter(|&&wires| wires > 0) {
            *kinds.entry(wires).or_default() += 1;
        }
        let commonest = kinds
            .iter()
            .max_by_key(|&(&wires, &tiles)| (tiles, wires))
            .map(|(&wires, _)| wires);
        let centre = (width as i64 / 2, height as i64 / 2);
        let mut samples: Vec<(u32, u32)> = Vec::new();
        for (sx, sy) in [
            centre,
            (centre.0 + RADIUS as i64 / 2, centre.1 + RADIUS as i64 / 3),
        ] {
            let nearest = (0..height)
                .flat_map(|y| (0..width).map(move |x| (x, y)))
                .filter(|&(x, y)| {
                    Some(per_tile[y as usize * width as usize + x as usize]) == commonest
                        && !samples.contains(&(x, y))
                })
                .min_by_key(|&(x, y)| ((x as i64 - sx).abs() + (y as i64 - sy).abs(), y, x));
            samples.extend(nearest);
        }

        // A graph without delays has nothing to measure
        let timed = (0..n).any(|w| graph.edges(WireId(w as u32)).iter().any(|e| e.timing > 0.0));
        let empty = || -> Vec<Option<Box<[f32]>>> {
            members
                .iter()
                .map(|&count| {
                    (count >= min_count)
                        .then(|| vec![f32::INFINITY; SIDE * SIDE].into_boxed_slice())
                })
                .collect()
        };
        let mut tables = empty();
        let mut delays = if timed { empty() } else { Vec::new() };
        // The searches run on threads of their own, not the rayon pool. The
        // lookahead is built on first use, from inside the router's parallel
        // net searches; a rayon worker waiting here for a part of the build
        // that another worker took would run other searches meanwhile, and a
        // search that asks for a lookahead still being built (this one, or
        // another router's whose builder is waiting in the same way) blocks
        // that worker for good.
        let measured: Vec<(Region, Vec<f32>, Option<Vec<f32>>)> = std::thread::scope(|scope| {
            let searches: Vec<_> = samples
                .iter()
                .map(|&sample| {
                    scope.spawn(move || {
                        let region = Region::around(graph, sample);
                        let (cost, delay) = std::thread::scope(|inner| {
                            let delay =
                                timed.then(|| inner.spawn(|| region.measure(Measure::Delay)));
                            let cost = region.measure(Measure::Cost);
                            (
                                cost,
                                delay.map(|d| d.join().expect("lookahead search panicked")),
                            )
                        });
                        (region, cost, delay)
                    })
                })
                .collect();
            searches
                .into_iter()
                .map(|search| search.join().expect("lookahead search panicked"))
                .collect()
        });
        for (region, cost, delay) in &measured {
            region.lower(cost, class, &mut tables);
            if let Some(delay) = delay {
                region.lower(delay, class, &mut delays);
            }
        }
        let measured = tables.iter().filter(|t| t.is_some()).count();
        log::debug!(
            "router lookahead: {measured} of {class_count} wire classes measured around {samples:?}{}",
            if timed { ", with delays" } else { "" }
        );
        Self { tables, delays }
    }

    /// Least measured cost from a wire of class `class` to a tile `dx`, `dy`
    /// away, if the class was measured and the tile is within the radius
    /// and was reached
    pub(super) fn cost(&self, class: u32, dx: i32, dy: i32) -> Option<f64> {
        Self::lookup(&self.tables, class, dx, dy)
    }

    /// Least measured sum of timing terms from a wire of class `class` to a
    /// tile `dx`, `dy` away, as [`Self::cost`] gives the base cost
    pub(super) fn delay(&self, class: u32, dx: i32, dy: i32) -> Option<f64> {
        Self::lookup(&self.delays, class, dx, dy)
    }

    fn lookup(tables: &[Option<Box<[f32]>>], class: u32, dx: i32, dy: i32) -> Option<f64> {
        if dx.abs() > RADIUS || dy.abs() > RADIUS {
            return None;
        }
        let table = tables.get(class as usize)?.as_ref()?;
        let index = (dy + RADIUS) as usize * SIDE + (dx + RADIUS) as usize;
        let value = table[index];
        value.is_finite().then_some(value as f64)
    }
}

/// The fabric wires within a little more than the radius of a sample tile,
/// with the PIPs between them listed by the wire they drive
struct Region {
    /// The sample tile
    tile: (u32, u32),
    /// The wires, and each one's tile
    wires: Vec<(WireId, (u32, u32))>,
    /// `drivers[offsets[i]..offsets[i + 1]]` drive wire `i`: the driving
    /// wire's index, the PIP's base cost and its timing term
    offsets: Vec<u32>,
    drivers: Vec<(u32, f32, f32)>,
}

impl Region {
    fn around(graph: &RoutingGraph, tile: (u32, u32)) -> Self {
        let reach = (RADIUS + 2) as u32;
        let n = graph.wire_count();
        let mut index = vec![u32::MAX; n];
        let mut wires = Vec::new();
        for (w, slot) in index.iter_mut().enumerate() {
            let wire = WireId(w as u32);
            let Some((x, y)) = graph.tile(wire).filter(|_| !graph.is_global(wire)) else {
                continue;
            };
            if x.abs_diff(tile.0) <= reach && y.abs_diff(tile.1) <= reach {
                *slot = wires.len() as u32;
                wires.push((wire, (x, y)));
            }
        }
        let inside = |wire: WireId| {
            index
                .get(wire.0 as usize)
                .copied()
                .filter(|&i| i != u32::MAX)
        };
        let mut offsets = vec![0u32; wires.len() + 1];
        for &(wire, _) in &wires {
            for to in graph.edges(wire).iter().filter_map(|e| inside(e.dst)) {
                offsets[to as usize + 1] += 1;
            }
        }
        for i in 0..wires.len() {
            offsets[i + 1] += offsets[i];
        }
        let mut fill = offsets.clone();
        let mut drivers = vec![(0u32, 0.0f32, 0.0f32); offsets[wires.len()] as usize];
        for (from, &(wire, _)) in wires.iter().enumerate() {
            for e in graph.edges(wire) {
                if let Some(to) = inside(e.dst) {
                    drivers[fill[to as usize] as usize] = (from as u32, e.cost, e.timing);
                    fill[to as usize] += 1;
                }
            }
        }
        Self {
            tile,
            wires,
            offsets,
            drivers,
        }
    }

    /// For each wire of the region, the least sum of the PIPs' base costs
    /// or timing terms on a path from it, inside the region, to any wire of
    /// the sample tile (infinite from a wire with no such path)
    fn measure(&self, measure: Measure) -> Vec<f32> {
        let mut dist = vec![f32::INFINITY; self.wires.len()];
        let mut heap = BinaryHeap::new();
        for (i, &(_, tile)) in self.wires.iter().enumerate() {
            if tile == self.tile {
                dist[i] = 0.0;
                heap.push(Reverse((Cost(0.0), i as u32)));
            }
        }
        while let Some(Reverse((Cost(d), w))) = heap.pop() {
            if d > dist[w as usize] {
                continue;
            }
            let (a, b) = (self.offsets[w as usize], self.offsets[w as usize + 1]);
            for &(from, cost, timing) in &self.drivers[a as usize..b as usize] {
                let nd = d + match measure {
                    Measure::Cost => cost,
                    Measure::Delay => timing,
                };
                if nd < dist[from as usize] {
                    dist[from as usize] = nd;
                    heap.push(Reverse((Cost(nd), from)));
                }
            }
        }
        dist
    }

    /// Lower each measured class's entry for a wire's displacement from the
    /// sample tile to the wire's distance `dist`
    fn lower(&self, dist: &[f32], class: &[u32], tables: &mut [Option<Box<[f32]>>]) {
        for (&(wire, (x, y)), &d) in self.wires.iter().zip(dist) {
            let (dx, dy) = (self.tile.0 as i32 - x as i32, self.tile.1 as i32 - y as i32);
            if dx.abs() > RADIUS || dy.abs() > RADIUS {
                continue;
            }
            let Some(table) = class
                .get(wire.0 as usize)
                .and_then(|&c| tables.get_mut(c as usize))
                .and_then(|t| t.as_mut())
            else {
                continue;
            };
            let index = (dy + RADIUS) as usize * SIDE + (dx + RADIUS) as usize;
            table[index] = table[index].min(d);
        }
    }
}

/// An `f32` cost ordered for the search heap
#[derive(Clone, Copy, PartialEq)]
struct Cost(f32);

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

/// The class of a wire, from its name: the same wire in every tile shares
/// it. Tile coordinates (`R12C40`) and the trailing number of each part
/// (the track or the slot: `H06E0003` is a track of the 6-tile wires
/// heading east, `JF1_SLICEC` a slice output) are dropped.
pub(super) fn class_key(name: &str) -> String {
    let mut key = String::with_capacity(name.len());
    for part in name.split('_') {
        if is_tile_coordinate(part) {
            continue;
        }
        let stem = part.trim_end_matches(|c: char| c.is_ascii_digit());
        if !key.is_empty() {
            key.push('_');
        }
        key.push_str(stem);
    }
    key
}

/// `R<row>C<column>`
fn is_tile_coordinate(part: &str) -> bool {
    let Some(rest) = part.strip_prefix('R') else {
        return false;
    };
    let Some((row, column)) = rest.split_once('C') else {
        return false;
    };
    !row.is_empty()
        && !column.is_empty()
        && row.bytes().all(|b| b.is_ascii_digit())
        && column.bytes().all(|b| b.is_ascii_digit())
}

#[cfg(test)]
mod tests {
    use super::*;
    use rayon::prelude::*;

    #[test]
    fn class_key_drops_tile_and_track() {
        assert_eq!(class_key("R2C97_H06E0003"), "H06E");
        assert_eq!(class_key("R13C9_JF1_SLICEC"), "JF_SLICEC");
        assert_eq!(class_key("R13C9_JF0_SLICEC"), class_key("R40C2_JF7_SLICEC"));
        assert_ne!(class_key("R2C97_H06E0003"), class_key("R2C97_H02E0003"));
        assert_eq!(class_key("sp4_h_r_3"), "sp_h_r_");
    }

    /// One search backwards from a sample tile measures every fabric class:
    /// nothing to reach the tile a wire is in, more the further away, and
    /// the same tables each time
    #[test]
    fn a_search_from_the_sample_tiles_measures_every_fabric_class() {
        use crate::device::ice40::{Ice40Device, Ice40Variant};
        let device = Ice40Device::new(Ice40Variant::Hx1k);
        let graph = RoutingGraph::build(&device, None);
        let lookahead = graph.lookahead();
        let measured: Vec<u32> = (0..lookahead.tables.len() as u32)
            .filter(|&c| lookahead.tables[c as usize].is_some())
            .collect();
        assert!(!measured.is_empty(), "no class was measured");
        let (mut near, mut far) = (0, 0);
        for &class in &measured {
            if let Some(cost) = lookahead.cost(class, 0, 0) {
                assert_eq!(cost, 0.0);
                near += 1;
            }
            for (dx, dy) in [(3, 0), (0, 3), (-3, 2), (2, -4)] {
                if let Some(cost) = lookahead.cost(class, dx, dy) {
                    assert!(cost > 0.0, "class {class} reaches ({dx}, {dy}) for nothing");
                    far += 1;
                }
            }
        }
        assert!(near > 0, "no class has a wire in a sample tile");
        assert!(far > 0, "no class reaches another tile");
        let again = RoutingGraph::build(&device, None);
        assert_eq!(again.lookahead().tables, lookahead.tables);
    }

    /// Routers on several threads (the tests of a test binary) share the
    /// rayon pool, and each asks for its graph's lookahead from many net
    /// searches at once while it is still unbuilt. The build must not wait
    /// on the pool: a worker waiting there for its own part of a build
    /// steals another search, which asks for a lookahead still being built
    /// (its own, or another router's whose builder waits in turn), and the
    /// workers wait on each other forever.
    #[test]
    fn lookaheads_build_while_parallel_searches_ask_for_them() {
        use crate::device::ice40::{Ice40Device, Ice40Variant};
        use std::sync::Arc;
        let device = Arc::new(Ice40Device::new(Ice40Variant::Hx1k));
        let expected = Arc::new(
            RoutingGraph::build(&*device, None)
                .lookahead()
                .tables
                .clone(),
        );
        let pool = Arc::new(
            rayon::ThreadPoolBuilder::new()
                .num_threads(4)
                .build()
                .unwrap(),
        );
        let (done_tx, done_rx) = std::sync::mpsc::channel();
        for _ in 0..4 {
            let (device, expected, pool, done_tx) = (
                device.clone(),
                expected.clone(),
                pool.clone(),
                done_tx.clone(),
            );
            std::thread::spawn(move || {
                for _ in 0..40 {
                    let graph = RoutingGraph::build(&*device, None);
                    pool.install(|| {
                        // Fewer searches than workers leaves workers idle,
                        // free to steal part of a build
                        (0..3).into_par_iter().for_each(|_| {
                            assert_eq!(graph.lookahead().tables, *expected);
                        });
                    });
                }
                done_tx.send(()).unwrap();
            });
        }
        for _ in 0..4 {
            done_rx
                .recv_timeout(std::time::Duration::from_secs(120))
                .expect("the lookahead builds deadlocked under parallel searches");
        }
    }
}
