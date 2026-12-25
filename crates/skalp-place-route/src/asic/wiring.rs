//! Detailed routing: the wires themselves
//!
//! Global routing says which way each net goes over a coarse grid and
//! that the ways fit ([`super::route`]). This module draws the wires:
//! every net as pieces of metal on the routing layers' tracks, joined by
//! the vias the LEF defines, from pin to pin, with every piece far
//! enough from every other net's metal.
//!
//! - **Where wires may lie.** A layer's wires run along its tracks (the
//!   floorplan's `TRACKS`). On a track a wire may end or change layers
//!   where a track of the layer above or below crosses it: those
//!   crossings are the places a net moves between (a graph of them, per
//!   layer). A via joins two layers where their tracks cross.
//! - **Pins.** A pin on a routing layer is reached by a wire on a track
//!   that passes through its metal. A pin one layer below the lowest
//!   routing layer (the cells' local interconnect) is reached through a
//!   via whose lower metal lies inside the pin: on a track of the lowest
//!   routing layer where one passes over the pin, with a short piece of
//!   wire to the next crossing if the via is between two; and otherwise
//!   with a second via stacked on it, up to a track of the layer above
//!   that passes over the pin.
//! - **Room.** Nothing is assumed about what fits beside what: every
//!   piece of wire and every pad of a via is a rectangle, and before it
//!   is laid it is measured against the metal already there on its
//!   layer (other nets' wires and pads, the cells' own metal, the power
//!   grid) with the layer's spacing rule: the distance wanted between
//!   two shapes by the width of the wider and by how far they run side
//!   by side, as the LEF's table gives it. Cuts are measured against
//!   cuts the same way.
//! - **One net's own metal.** Pieces of one net that touch are one
//!   shape. Two that do not touch and lie nearer than the rule allows
//!   leave a gap in the net's own metal, which the rule forbids like
//!   any other: a notch between two pads on neighbouring tracks, a pad
//!   beside a pad with a thin wire between. Such a gap is closed with
//!   metal (the space between the edges that face each other; a bar
//!   of the layer's least width through the gap where two shapes lie
//!   corner to corner), which is measured and priced like any shape,
//!   and so is whatever gap that metal would leave in turn. A gap
//!   between two edges that face each other counts as closed only
//!   where one piece lies across all of it: several pieces that cover
//!   it together are one shape too, but a checker that measures piece
//!   by piece (OpenROAD's `drt::check_drc`) reports the two edges. The
//!   metal that fills an enclosed space closes the gaps beside it the
//!   same way. Two cuts of one net keep the cut spacing.
//! - **A pin's only way up.** Where a pin can be reached through one
//!   via only, the room of that via is the pin's from the start, like
//!   the pin's own metal: another net's wire there would have to go
//!   again as soon as the pin's net is routed.
//! - **A way held for every other pin.** A pin with several ways up
//!   can lose them all to wires laid before its net is routed, which
//!   then have to go again. So before anything is routed, one way up
//!   that is clear of everything is held for each pin (the pins with
//!   the fewest ways first): its metal lies there as the net's. It is
//!   not fixed like a pin's only way: another net's wire may cross it
//!   at the price of crowding that net, and then another way is held
//!   for the pin while one is free. When the net is routed its held
//!   ways go, and its pins are reached by whichever way is cheapest
//!   then ([`WiringOptions::hold`]).
//! - **Ways.** A net's global route is a tree from the pin that drives
//!   it, and the wire is drawn as that tree: the pins are joined going
//!   outward from the driver, each by the cheapest way (A* over the
//!   crossings) from what is drawn of the net in the grid cells its
//!   global route leads through from the driver to it, inside those
//!   cells and the ones beside them (and only if there is no way
//!   there, from anything of the net inside its whole global route).
//!   A way meets nothing of its net but what it starts from: through
//!   a place of another branch it would close a ring of wire.
//!   In each grid cell the net goes no higher than its global route is
//!   there (but on the second routing layer at least, and around a pin
//!   as high as the way onto it ends): the global route counted the
//!   room on every layer, and a wire lifted where it was not planned
//!   takes room that was given to others. A net with no way there may
//!   go anywhere, and so may one that has been taken up as often as
//!   there are rounds: where more nets need a way than fit inside
//!   their plans, each would go on finding one by taking up another
//!   ([`Wired::astray`] lists the nets whose wires left their plan).
//!   So may a net taken up by one it took up itself: the two have
//!   shown that they do not both fit where they meet (two pins whose
//!   pads lie on neighbouring tracks), and would take turns there
//!   until both had been taken up as often as there are rounds.
//!   A step costs its length and a
//!   via a fixed length. Metal that
//!   never moves blocks a step. Another net's wire does not: stepping
//!   too near it costs a price, and a net that does so takes the other
//!   up, which is then routed again. A net's pins are joined one after
//!   the other, each to what is drawn of the net already, so the net
//!   is a tree of parts, one for each pin joined ([`Part`]). What must
//!   go is the part that is in the way, the parts that hang on it, and
//!   the parts laid later so near one of those that they may have
//!   counted on its metal: the rest stays, and only the pins of the
//!   parts that went are joined again ([`Wired::in_part`]). Wires kept
//!   from an earlier run are taken up the same way where their parts
//!   are known ([`Keep::parts`]). Each time a net
//!   is taken up the
//!   price of crowding it rises, and the places fought over get dearer
//!   for everyone. When that has gone on for long enough, other nets'
//!   wires block like any metal, and a net with no way left is reported
//!   as not routed.
//! - **Diodes.** An antenna diode on a net (a cell of the LEF's class
//!   `CORE ANTENNACELL`) stands for the gate nearest it, and relieves
//!   that gate only from the layer on that joins the two (see
//!   [`antenna`](super::antenna)). Its pin is joined right after the
//!   gate's, from the wire that ends on the gate as far back as that
//!   keeps to the lowest routing layer, by a way on that layer alone
//!   through the grid cells of the two and those beside them;
//!   with no such way, the same with the layer above; and failing
//!   that, like any pin. Its pin is met by any via whose cut stands on
//!   it.
//! - **Smallest shapes.** A piece of metal that stands alone on a layer
//!   (the pads of a via stack with no wire) may be smaller than the
//!   layer allows; it is then lengthened along the layer's direction,
//!   where there is room.
//! - **Enclosed spaces.** A space with one net's metal all around it
//!   (a wire that steps to the next track and back between two pads)
//!   may be smaller than the layer allows (`MINENCLOSEDAREA`); it is
//!   then filled with metal.
//!
//! The result is checked once more as a whole ([`Wired::violations`]):
//! shapes of different nets too near each other, gaps in one net's
//! metal, shapes and enclosed spaces too small, nets in more than one
//! piece.
//!
//! On the lowest routing layer a wire may also step across from a
//! track to the one beside it, where a track of the layer above
//! passes: one track, no further, since a longer piece across would
//! lie in the way of every track it crosses. Without it such a step
//! takes two vias and a piece of the layer above.
//!
//! Not done: longer wires across a layer's direction,
//! rules beyond width, spacing, cut spacing, least area and least
//! enclosed area and the antenna rules (end-of-line spacing, minimum
//! step), timing as a cost.

use super::design::{Design, NetPin, Terminals};
use super::lef::{Direction, Lef, MacroPin, PinUse, Rect};
use super::route::{Place, Routed};
use super::wires::{driver_of, power_metal, LaidWire, Link, Run};
use super::{AsicError, Result};
use crate::collections::{HashMap, HashSet};
use std::cmp::Reverse;
use std::collections::hash_map::Entry;
use std::collections::{BinaryHeap, VecDeque};
use std::fmt::Write as _;

/// A rectangle in database units: x0, y0, x1, y1
pub type Box = (i64, i64, i64, i64);

/// Metal of no net: it never moves and nothing may come near it
const NONE: u32 = u32::MAX;
/// A shape that was taken up
const GONE: u32 = u32::MAX - 1;

/// How the wires are drawn
#[derive(Debug, Clone, Copy, PartialEq)]
pub struct WiringOptions {
    /// How often, for each net of the design, a net may be taken up and
    /// routed again before other nets' wires block like fixed metal;
    /// and how often one net may be before it is free to leave the grid
    /// cells and layers of its global route
    pub rounds: usize,
    /// Grid cells of the global route beside a net's own that its wires
    /// may use
    pub margin: usize,
    /// What a via costs, in pitches of the lowest routing layer
    pub via: f64,
    /// Whether one way onto every pin is held free for its net until
    /// the net is routed: a wire of another net may cross it only at
    /// the price of crowding that net
    pub hold: bool,
    /// Whether a net taken up by a net it took up itself is free of
    /// its global route's grid cells and layers at once: the two do
    /// not both fit where they meet, and would take each other up in
    /// turn until each had been as often as there are rounds
    pub give_way: bool,
    /// Whether the nets of gates that bear more of a layer's metal than
    /// the antenna rules allow are routed again with a stretch of that
    /// layer kept free of them (see [`antenna`](super::antenna))
    pub antennas: bool,
    /// Whether the take-ups allowed before wires block (`rounds` for
    /// each net) count only the nets this pass routes itself, not those
    /// whose wires it keeps: for a pass that tries a change of a few
    /// nets and is given up if they find no way, where the whole
    /// design's allowance would be spent on taking kept wires up in turn
    pub sparing: bool,
}

impl Default for WiringOptions {
    fn default() -> Self {
        WiringOptions {
            rounds: 8,
            margin: 1,
            via: 2.0,
            hold: true,
            give_way: true,
            antennas: true,
            sparing: false,
        }
    }
}

/// A straight piece of wire of its layer's width, from the middle of
/// one end to the middle of the other (the metal reaches half a width
/// beyond each)
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Segment {
    /// Index of the layer in [`Lef::layers`]
    pub layer: usize,
    pub from: (i64, i64),
    pub to: (i64, i64),
}

impl NetWiring {
    /// Note a via, unless the net has that very via already: a way may
    /// lead over what is drawn of its net
    fn add_via(&mut self, via: ViaAt) {
        if !self.vias.contains(&via) {
            self.vias.push(via);
        }
    }

    /// Note a piece of wire, less what the net's wire covers of it
    /// already on the same line
    fn add_segment(&mut self, segment: Segment) {
        let along_x = segment.from.1 == segment.to.1;
        let span = |s: &Segment| {
            if along_x {
                (s.from.0.min(s.to.0), s.from.0.max(s.to.0))
            } else {
                (s.from.1.min(s.to.1), s.from.1.max(s.to.1))
            }
        };
        let line = |s: &Segment| if along_x { s.from.1 } else { s.from.0 };
        let (lo, hi) = span(&segment);
        if lo == hi {
            if !self.segments.contains(&segment) {
                self.segments.push(segment);
            }
            return;
        }
        let mut covered: Vec<(i64, i64)> = self
            .segments
            .iter()
            .filter(|s| {
                s.layer == segment.layer
                    && s.from != s.to
                    && (s.from.1 == s.to.1) == along_x
                    && line(s) == line(&segment)
            })
            .map(span)
            .filter(|&(a, b)| a < hi && b > lo)
            .collect();
        covered.sort_unstable();
        let mut at = lo;
        let mut pieces: Vec<(i64, i64)> = Vec::new();
        for (a, b) in covered {
            if a > at {
                pieces.push((at, a));
            }
            at = at.max(b);
        }
        if at < hi {
            pieces.push((at, hi));
        }
        for (a, b) in pieces {
            let (from, to) = if along_x {
                ((a, segment.from.1), (b, segment.from.1))
            } else {
                ((segment.from.0, a), (segment.from.0, b))
            };
            self.segments.push(Segment {
                layer: segment.layer,
                from,
                to,
            });
        }
    }
}

/// A via and where its middle is
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct ViaAt {
    /// Index into [`Wired::vias`]
    pub via: usize,
    pub at: (i64, i64),
}

/// Where a net's wires meet one of its pins
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct PinAt {
    /// Index into the net's pins
    pub pin: usize,
    /// Index of the pin's layer in [`Lef::layers`]
    pub layer: usize,
    pub at: (i64, i64),
}

/// One net's wires
#[derive(Debug, Clone, Default, PartialEq)]
pub struct NetWiring {
    pub segments: Vec<Segment>,
    pub vias: Vec<ViaAt>,
    /// Where the wires meet each pin: under the first via of the way up
    /// from a pin below the routing layers, else on the wire's track
    /// inside the pin
    pub pins: Vec<PinAt>,
    /// Metal added to bring a shape to the layer's least area: layer
    /// and rectangle
    pub patches: Vec<(usize, Box)>,
}

/// What is wrong with the wires as drawn
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ViolationKind {
    /// Shapes of two nets touch or overlap
    Short,
    /// Shapes of two nets are nearer than the layer's rule allows
    Spacing,
    /// A net's metal is narrower than the layer allows where two of
    /// its pieces touch
    Width,
    /// A shape is smaller than the layer allows
    Area,
    /// A space wholly enclosed by a net's metal is smaller than the
    /// layer allows
    Hole,
    /// A net's wires are in more than one piece
    Open,
}

/// One thing wrong: what, on which layer, where, and the nets it is
/// about
#[derive(Debug, Clone, PartialEq)]
pub struct Violation {
    pub kind: ViolationKind,
    pub layer: String,
    pub at: Box,
    pub nets: Vec<String>,
}

/// A design's nets as wires
#[derive(Debug, Clone)]
pub struct Wired {
    /// The names of the vias used, as the LEF defines them
    pub vias: Vec<String>,
    /// Per net of the design; `None` for a net with fewer than two ends
    /// and for one that could not be routed
    pub nets: Vec<Option<NetWiring>>,
    /// Per net with wires: the parts they were drawn in, one for each
    /// pin joined, in the order they were laid, where that is known
    /// (not for wires kept from a run that did not say)
    pub parts: Vec<Option<Vec<Part>>>,
    /// Nets with two ends or more that have no wires: no way was left
    /// for them, or a pin of theirs cannot be reached
    pub unrouted: Vec<usize>,
    /// Nets with wires outside the grid cells or above the layers of
    /// their global route: they found no way there, or none that other
    /// nets let them keep, and were routed wherever there was room
    pub astray: Vec<usize>,
    /// What the check of the finished wires found
    pub violations: Vec<Violation>,
    /// How often a net was taken up and routed again
    pub reroutes: usize,
    /// How often of those only a part of it was: the parts in the way
    /// and the ones that hang on them went, the others stayed
    pub in_part: usize,
    /// Nets whose wires are those of an earlier run ([`wire_keeping`])
    pub kept: usize,
    /// How often a net was routed again with part of a layer kept free
    /// of it, for a gate that bore too much of that layer's metal (see
    /// [`antenna`](super::antenna)), and the nets that could not be
    /// routed so and have their wires without
    pub for_antennas: usize,
    pub antennas_left: Vec<usize>,
    /// How often a pin's way was searched for over the whole chip, from
    /// all its net had drawn: no way was left for it near its own
    /// stretch of the net's global route
    pub searched_anywhere: usize,
    dbu: i64,
    layers: Vec<String>,
    /// Per via: the layer of its lower metal
    via_layers: Vec<usize>,
}

impl Wired {
    /// The nets' wires as drawn, for weighing ([`WireModel::laid_wires`]):
    /// the driver's pin first, every place where the wire ends, turns,
    /// branches or changes layer a point, every piece of wire between
    /// two points on its own track, every via its cut's resistance.
    /// `None` for a net that has no wires or no driver.
    ///
    /// [`WireModel::laid_wires`]: super::wires::WireModel::laid_wires
    pub fn wires(&self, design: &Design, lef: &Lef) -> Vec<Option<LaidWire>> {
        design
            .nets
            .iter()
            .zip(&self.nets)
            .map(|(net, wiring)| {
                let wiring = wiring.as_ref()?;
                let driver = driver_of(design, lef, net)?;
                self.wire_of(design, lef, wiring, driver, net.pins.len())
            })
            .collect()
    }

    fn wire_of(
        &self,
        design: &Design,
        lef: &Lef,
        wiring: &NetWiring,
        driver: usize,
        pins: usize,
    ) -> Option<LaidWire> {
        type Point = (usize, i64, i64);
        let mut ends: Vec<usize> = vec![driver];
        ends.extend((0..pins).filter(|&pin| pin != driver));
        // The points: the pins in the order of `ends`, then whatever
        // else the wires meet at
        let mut index: HashMap<Point, usize> = HashMap::default();
        let mut points: Vec<Point> = Vec::new();
        // Two pins met at one point are joined by nothing
        let mut same: Vec<(usize, usize)> = Vec::new();
        for (place, &pin) in ends.iter().enumerate() {
            let met = wiring.pins.iter().find(|met| met.pin == pin)?;
            let point = (met.layer, met.at.0, met.at.1);
            if let Some(&first) = index.get(&point) {
                same.push((first, place));
            } else {
                index.insert(point, place);
            }
            points.push(point);
        }
        let mut node = |point: Point, points: &mut Vec<Point>| -> usize {
            *index.entry(point).or_insert_with(|| {
                points.push(point);
                points.len() - 1
            })
        };
        // Where anything meets a layer: the ends of its pieces of wire,
        // the vias, the pins
        let mut meets: Vec<Point> = points.clone();
        for segment in &wiring.segments {
            meets.push((segment.layer, segment.from.0, segment.from.1));
            meets.push((segment.layer, segment.to.0, segment.to.1));
        }
        // What joins two points: a piece of wire, or a via's ohms
        let mut joins: Vec<(usize, usize, Option<Run>, f64)> = Vec::new();
        for via in &wiring.vias {
            let lower = self.via_layers[via.via];
            let ohm = lef.layers[lower]
                .cut_above
                .as_ref()
                .map_or(0.0, |cut| cut.resistance_ohm);
            meets.push((lower, via.at.0, via.at.1));
            meets.push((lower + 1, via.at.0, via.at.1));
            let a = node((lower, via.at.0, via.at.1), &mut points);
            let b = node((lower + 1, via.at.0, via.at.1), &mut points);
            joins.push((a, b, None, ohm));
        }
        let mut seen: HashSet<(usize, usize)> = HashSet::default();
        for segment in &wiring.segments {
            let horizontal = segment.from.1 == segment.to.1;
            let split = |(x, y): (i64, i64)| if horizontal { (y, x) } else { (x, y) };
            let (at, a) = split(segment.from);
            let (_, b) = split(segment.to);
            let (lo, hi) = (a.min(b), a.max(b));
            // The piece is cut wherever something meets it
            let mut cuts: Vec<i64> = meets
                .iter()
                .filter(|(layer, _, _)| *layer == segment.layer)
                .map(|&(_, x, y)| split((x, y)))
                .filter(|&(across, along)| across == at && along >= lo && along <= hi)
                .map(|(_, along)| along)
                .collect();
            cuts.sort_unstable();
            cuts.dedup();
            for pair in cuts.windows(2) {
                let place = |along: i64| {
                    if horizontal {
                        (segment.layer, along, at)
                    } else {
                        (segment.layer, at, along)
                    }
                };
                let a = node(place(pair[0]), &mut points);
                let b = node(place(pair[1]), &mut points);
                // Pieces laid over each other are one piece of metal
                if !seen.insert((a.min(b), a.max(b))) {
                    continue;
                }
                let run = Run {
                    layer: segment.layer,
                    horizontal,
                    at,
                    from: pair[0],
                    to: pair[1],
                    weight: 1.0,
                    within: None,
                };
                joins.push((a, b, Some(run), 0.0));
            }
        }
        for &(a, b) in &same {
            joins.push((a, b, None, 0.0));
        }
        // From the driver outward: each connection after the one that
        // leads to it
        let mut beside: Vec<Vec<usize>> = vec![Vec::new(); points.len()];
        for (j, &(a, b, _, _)) in joins.iter().enumerate() {
            beside[a].push(j);
            beside[b].push(j);
        }
        let mut reached = vec![false; points.len()];
        reached[0] = true;
        let mut queue = VecDeque::from([0usize]);
        let mut links = Vec::with_capacity(joins.len());
        while let Some(from) = queue.pop_front() {
            for &j in &beside[from] {
                let (a, b, run, ohm) = joins[j];
                let to = if a == from { b } else { a };
                if reached[to] {
                    continue;
                }
                reached[to] = true;
                queue.push_back(to);
                // A piece runs from the point nearer the driver
                let runs = run
                    .map(|run| {
                        let along = |point: Point| if run.horizontal { point.1 } else { point.2 };
                        Run {
                            from: along(points[from]),
                            to: along(points[to]),
                            ..run
                        }
                    })
                    .into_iter()
                    .collect();
                links.push(Link {
                    from,
                    to,
                    runs,
                    via_ohm: ohm,
                });
            }
        }
        // Wires that do not reach a pin are no wire to weigh
        if reached[..ends.len()].iter().any(|r| !r) {
            return None;
        }
        // Metal the driver does not reach is not the net's wire; the
        // points are numbered without it
        let mut number = vec![usize::MAX; points.len()];
        let mut count = 0;
        for (point, &is_reached) in reached.iter().enumerate() {
            if is_reached {
                number[point] = count;
                count += 1;
            }
        }
        for link in &mut links {
            link.from = number[link.from];
            link.to = number[link.to];
        }
        // A piece of wire is drawn half its width beyond each of its
        // ends, and that metal is the piece's as the rest of it is: it
        // weighs with it and is in the way from one point to the next.
        // So it is for every piece between two points, although the
        // metal of two pieces that meet lies there twice: that is how
        // an extractor takes a net apart (it cuts the DEF's pieces
        // where a via stands on them or another piece ends, and takes
        // each part as it would be drawn), and the rules the wires are
        // weighed by are its own. The vias' pads and the patches, which
        // reach a little further still, it gives no weight, and so they
        // have none here.
        for run in links.iter_mut().flat_map(|link| &mut link.runs) {
            let half = design.to_dbu(lef.layers[run.layer].width) / 2;
            if run.from == run.to {
                continue;
            }
            let outward = if run.to > run.from { half } else { -half };
            run.from -= outward;
            run.to += outward;
        }
        Some(LaidWire {
            joints: count - ends.len(),
            ends,
            links,
            drawn: true,
        })
    }

    /// The name of the layer a via's lower metal is on
    pub fn via_layer(&self, via: usize) -> &str {
        &self.layers[self.via_layers[via]]
    }

    /// Wire on each layer in microns (middle line of the segments), by
    /// layer name, for the layers that carry any
    pub fn wire_um(&self) -> Vec<(String, f64)> {
        let mut length = vec![0i64; self.layers.len()];
        for net in self.nets.iter().flatten() {
            for s in &net.segments {
                length[s.layer] += (s.to.0 - s.from.0).abs() + (s.to.1 - s.from.1).abs();
            }
        }
        self.layers
            .iter()
            .zip(length)
            .filter(|(_, length)| *length > 0)
            .map(|(name, length)| (name.clone(), length as f64 / self.dbu as f64))
            .collect()
    }

    /// How the wires as drawn fill the crossings of the global routes'
    /// grid, per routed layer with wire on it: a wire that runs from
    /// one grid cell into the next along its layer's direction takes a
    /// track of the crossing between them, as the global routes count
    /// it. Wire across a layer's direction, and a net's second wire on
    /// a track it has one on already, take none. Nor does one wire of
    /// a net over a crossing beside a landing of its own whose track
    /// is clear ([`super::route::NetRoute::own`]): that track is the
    /// landing's, which the global routes took out of the crossing's
    /// tracks before any net was routed, and the net's route over it
    /// is not counted there either.
    pub fn crossing_use(&self, routed: &Routed) -> Vec<DrawnUse> {
        let mut uses = Vec::new();
        for (index, grid) in routed.layers.iter().enumerate() {
            if !grid.routed {
                continue;
            }
            let Some(layer) = self.layers.iter().position(|name| *name == grid.name) else {
                continue;
            };
            // Per crossing, the tracks with wire of a net over it
            let mut over: Vec<HashSet<(usize, i64)>> =
                vec![HashSet::default(); grid.capacity.len()];
            let cell = |v: i64, origin: i64, count: usize| -> usize {
                (((v - origin) / routed.side.max(1)).max(0) as usize).min(count.saturating_sub(1))
            };
            for (net, wiring) in self.nets.iter().enumerate() {
                let Some(wiring) = wiring else { continue };
                for s in wiring.segments.iter().filter(|s| s.layer == layer) {
                    let along_x = s.from.1 == s.to.1;
                    if along_x != grid.horizontal || s.from == s.to {
                        continue;
                    }
                    if grid.horizontal {
                        let row = cell(s.from.1, routed.origin.1, routed.rows);
                        let (a, b) = (s.from.0.min(s.to.0), s.from.0.max(s.to.0));
                        for column in 0..routed.columns.saturating_sub(1) {
                            let line = routed.origin.0 + (column as i64 + 1) * routed.side;
                            if a < line && line <= b {
                                over[row * (routed.columns - 1) + column].insert((net, s.from.1));
                            }
                        }
                    } else {
                        let column = cell(s.from.0, routed.origin.0, routed.columns);
                        let (a, b) = (s.from.1.min(s.to.1), s.from.1.max(s.to.1));
                        for row in 0..routed.rows.saturating_sub(1) {
                            let line = routed.origin.1 + (row as i64 + 1) * routed.side;
                            if a < line && line <= b {
                                over[row * routed.columns + column].insert((net, s.from.0));
                            }
                        }
                    }
                }
            }
            // The wire that runs on from a net's own landing
            for (net, route) in routed.nets.iter().enumerate() {
                for &(layer, crossing) in route.iter().flat_map(|route| &route.own) {
                    if layer != index {
                        continue;
                    }
                    let first = over[crossing]
                        .iter()
                        .filter(|(other, _)| *other == net)
                        .min()
                        .copied();
                    if let Some(first) = first {
                        over[crossing].remove(&first);
                    }
                }
            }
            let mut used = DrawnUse {
                name: grid.name.clone(),
                capacity: 0,
                usage: 0,
                over: 0,
                beyond: 0,
                fullest: 0.0,
            };
            for (wires, &capacity) in over.iter().zip(&grid.capacity) {
                let wires = wires.len() as u64;
                used.capacity += u64::from(capacity);
                used.usage += wires;
                if wires > u64::from(capacity) {
                    used.over += 1;
                    used.beyond += wires - u64::from(capacity);
                }
                if wires > 0 {
                    let full = if capacity == 0 {
                        f64::INFINITY
                    } else {
                        wires as f64 / f64::from(capacity)
                    };
                    used.fullest = used.fullest.max(full);
                }
            }
            if used.usage > 0 {
                uses.push(used);
            }
        }
        uses
    }

    /// Vias of each kind, by name, for the kinds in use
    pub fn via_counts(&self) -> Vec<(String, usize)> {
        let mut count = vec![0usize; self.vias.len()];
        for net in self.nets.iter().flatten() {
            for via in &net.vias {
                count[via.via] += 1;
            }
        }
        self.vias
            .iter()
            .cloned()
            .zip(count)
            .filter(|(_, count)| *count > 0)
            .collect()
    }

    /// The name of a layer of a [`Segment`] or patch
    pub fn layer_name(&self, layer: usize) -> &str {
        &self.layers[layer]
    }

    /// A report of the wires: length by layer, vias by kind, how they
    /// fill the crossings of the global routes' grid, what could not be
    /// routed and what the check found
    pub fn text(&self, design: &Design, routes: &Routed) -> String {
        let mut out = String::new();
        let routed = self.nets.iter().flatten().count();
        let _ = writeln!(
            out,
            "Detailed routing: {routed} nets, {} taken up and routed again ({} of them in \
             part)",
            self.reroutes, self.in_part
        );
        for (layer, um) in self.wire_um() {
            let _ = writeln!(out, "  {layer:<8} {um:>12.3} um");
        }
        for (via, count) in self.via_counts() {
            let _ = writeln!(out, "  {via:<12} {count:>8}");
        }
        let _ = writeln!(
            out,
            "Crossings of the global routes' grid (wires over them, tracks, crossings with more \
             wires than tracks, wires beyond the tracks there, fullest):"
        );
        for layer in self.crossing_use(routes) {
            let _ = writeln!(
                out,
                "  {:<8} {:>8} {:>8} {:>6} {:>6} {:>7.0}%",
                layer.name,
                layer.usage,
                layer.capacity,
                layer.over,
                layer.beyond,
                100.0 * layer.fullest
            );
        }
        let _ = writeln!(out, "Outside their global route: {}", self.astray.len());
        for &net in &self.astray {
            let _ = writeln!(out, "  {}", design.nets[net].name);
        }
        let _ = writeln!(out, "Not routed: {}", self.unrouted.len());
        for &net in &self.unrouted {
            let _ = writeln!(out, "  {}", design.nets[net].name);
        }
        let _ = writeln!(out, "Violations: {}", self.violations.len());
        let um = |v: i64| v as f64 / self.dbu as f64;
        for v in &self.violations {
            let _ = writeln!(
                out,
                "  {:?} on {} at ( {:.3} {:.3} ) ( {:.3} {:.3} ): {}",
                v.kind,
                v.layer,
                um(v.at.0),
                um(v.at.1),
                um(v.at.2),
                um(v.at.3),
                v.nets.join(", ")
            );
        }
        out
    }
}

/// How the wires as drawn fill one layer's crossings of the global
/// routes' grid ([`Wired::crossing_use`])
#[derive(Debug, Clone, PartialEq)]
pub struct DrawnUse {
    pub name: String,
    /// Tracks over all crossings, as the global routes count them, and
    /// the wires drawn over all crossings (but those that run on from
    /// their nets' own landings, whose tracks are not among them)
    pub capacity: u64,
    pub usage: u64,
    /// Crossings with more wires over them than the global routes count
    /// tracks there, and the wires beyond the tracks over all of those
    pub over: usize,
    pub beyond: u64,
    /// The fullest crossing: wires over tracks
    pub fullest: f64,
}

/// One routing layer's tracks and the places on them
#[derive(Clone)]
struct Grid {
    /// Index of the layer in [`Lef::layers`]
    layer: usize,
    horizontal: bool,
    /// Where the tracks are, across the layer's direction, rising
    tracks: Vec<i64>,
    /// Where on a track a wire may end or change layers, rising: the
    /// tracks of the layers below and above
    stops: Vec<i64>,
    /// The first place's number; a place is `base + track * stops + stop`
    base: u32,
    /// Half the wire's width
    half: i64,
    /// Per stop: the track of the layer above (below) that is there
    stop_up: Vec<u32>,
    stop_down: Vec<u32>,
    /// Per track: the stop of the layer above (below) that it is
    track_up: Vec<u32>,
    track_down: Vec<u32>,
}

impl Grid {
    fn place(&self, track: usize, stop: usize) -> u32 {
        self.base + (track * self.stops.len() + stop) as u32
    }

    fn point(&self, track: usize, stop: usize) -> (i64, i64) {
        if self.horizontal {
            (self.stops[stop], self.tracks[track])
        } else {
            (self.tracks[track], self.stops[stop])
        }
    }

    /// A point as (across the direction, along it)
    fn split(&self, (x, y): (i64, i64)) -> (i64, i64) {
        if self.horizontal {
            (y, x)
        } else {
            (x, y)
        }
    }

    /// The metal of a wire on a track at `across` from `a` to `b` along
    fn wire(&self, across: i64, a: i64, b: i64) -> Box {
        let (lo, hi) = (a.min(b) - self.half, a.max(b) + self.half);
        if self.horizontal {
            (lo, across - self.half, hi, across + self.half)
        } else {
            (across - self.half, lo, across + self.half, hi)
        }
    }
}

/// A via as the LEF defines it, in database units about its middle
#[derive(Clone)]
struct ViaKind {
    name: String,
    /// Slots of the metal below, the cut and the metal above
    slots: [usize; 3],
    shapes: [Box; 3],
}

/// A layer's spacing rule in database units
#[derive(Clone, Default)]
struct Rule {
    lengths: Vec<i64>,
    rows: Vec<(i64, Vec<i64>)>,
    /// The largest distance the rule ever asks for
    reach: i64,
    /// A cut layer: cuts of one net keep the distance too
    cut: bool,
    /// The least width of metal on the layer
    least: i64,
}

impl Rule {
    fn between(&self, width: i64, side_by_side: i64) -> i64 {
        let Some((_, row)) = self
            .rows
            .iter()
            .rev()
            .find(|(from, _)| width >= *from)
            .or(self.rows.first())
        else {
            return 0;
        };
        let column = self
            .lengths
            .iter()
            .rposition(|from| side_by_side >= *from)
            .unwrap_or(0);
        row.get(column).or(row.last()).copied().unwrap_or(0)
    }
}

#[derive(Clone)]
struct Shape {
    rect: Box,
    net: u32,
    slot: u16,
}

/// Every shape on every layer, findable by where it is
#[derive(Clone)]
struct Shapes {
    bin: i64,
    rules: Vec<Rule>,
    /// Per slot, per bin (rows of `across` bins over the chip, from
    /// `corner`): the shapes that reach into it
    bins: Vec<Vec<Vec<u32>>>,
    corner: (i64, i64),
    across: usize,
    up: usize,
    all: Vec<Shape>,
    /// How many of the shapes, the first, never move: cells' and the
    /// power grid's metal, pins, and the one way onto a pin that has
    /// no other
    permanent: u32,
}

/// How two rectangles lie: the gap in x and in y (negative where they
/// overlap in that direction)
fn gaps(a: Box, b: Box) -> (i64, i64) {
    ((a.0 - b.2).max(b.0 - a.2), (a.1 - b.3).max(b.1 - a.3))
}

/// The space between two rectangles that face each other: across the
/// gap, and as far along as both reach (a corner's box where neither
/// reaches along the other)
fn between(a: Box, b: Box) -> Box {
    let order = |p: i64, q: i64| (p.min(q), p.max(q));
    let (x0, x1) = order(a.2.min(b.2), a.0.max(b.0));
    let (y0, y1) = order(a.3.min(b.3), a.1.max(b.1));
    (x0, y0, x1, y1)
}

fn narrow(r: Box) -> i64 {
    (r.2 - r.0).min(r.3 - r.1)
}

impl Shapes {
    /// The bins a rectangle reaches into (those at the chip's edge
    /// hold what lies beyond it)
    fn bins_of(&self, r: Box) -> impl Iterator<Item = usize> {
        let column =
            |x: i64| ((x - self.corner.0).div_euclid(self.bin)).clamp(0, self.across as i64 - 1);
        let row = |y: i64| ((y - self.corner.1).div_euclid(self.bin)).clamp(0, self.up as i64 - 1);
        let (x0, x1) = (column(r.0), column(r.2));
        let (y0, y1) = (row(r.1), row(r.3));
        let across = self.across;
        (y0..=y1).flat_map(move |y| (x0..=x1).map(move |x| y as usize * across + x as usize))
    }

    fn add(&mut self, slot: usize, rect: Box, net: u32) -> u32 {
        let id = self.all.len() as u32;
        self.all.push(Shape {
            rect,
            net,
            slot: slot as u16,
        });
        let keys: Vec<usize> = self.bins_of(rect).collect();
        for key in keys {
            self.bins[slot][key].push(id);
        }
        id
    }

    fn remove(&mut self, id: u32) {
        let (slot, rect) = {
            let shape = &mut self.all[id as usize];
            shape.net = GONE;
            (shape.slot as usize, shape.rect)
        };
        let keys: Vec<usize> = self.bins_of(rect).collect();
        for key in keys {
            self.bins[slot][key].retain(|other| *other != id);
        }
    }

    /// Whether `b` is nearer to `a` than the slot's rule allows:
    /// `Some(true)` when they touch or overlap
    fn too_near(&self, slot: usize, a: Box, b: Box) -> Option<bool> {
        let (dx, dy) = gaps(a, b);
        if dx <= 0 && dy <= 0 {
            return Some(true);
        }
        let rule = &self.rules[slot];
        let side_by_side = if dx > 0 && dy > 0 {
            0
        } else if dx > 0 {
            -dy
        } else {
            -dx
        };
        let wanted = rule.between(narrow(a).max(narrow(b)), side_by_side);
        let near = if dx > 0 && dy > 0 {
            dx * dx + dy * dy < wanted * wanted
        } else {
            dx.max(dy) < wanted
        };
        near.then_some(false)
    }

    /// Whether two shapes of different nets, or two cuts, may not lie
    /// as they do: `Some(true)` when they touch or overlap,
    /// `Some(false)` when they are nearer than the slot's rule allows.
    /// Two cuts of one net keep their distance too, unless they are the
    /// same cut; metal of one net is measured with what lies between
    /// (see [`Shapes::open_between`]).
    fn clash(&self, slot: usize, a: Box, b: Box, one_net: bool) -> Option<bool> {
        if one_net && (!self.rules[slot].cut || a == b) {
            return None;
        }
        self.too_near(slot, a, b)
    }

    /// Whether two pieces of one net's metal are too near each other
    /// with open space between them: they do not touch, the slot's
    /// rule wants them farther apart, and the space between the edges
    /// that face each other is not one piece of the net's metal
    /// (`own`). Metal of one net is one shape where it is joined; where
    /// a gap is left in it, the gap is measured like any other. Corner
    /// to corner, the space counts as closed when the net's metal
    /// covers it, in however many pieces.
    ///
    /// Two pieces that do touch can leave the net's metal too narrow
    /// between them instead: see [`Shapes::necked`].
    fn open_between(&self, slot: usize, a: Box, b: Box, own: &[Box]) -> bool {
        let (dx, dy) = gaps(a, b);
        if dx <= 0 && dy <= 0 {
            return self.necked(slot, a, b, own);
        }
        if self.too_near(slot, a, b).is_none() {
            return false;
        }
        let (x0, y0, x1, y1) = between(a, b);
        let clipped: Vec<Box> = own
            .iter()
            .map(|r| (r.0.max(x0), r.1.max(y0), r.2.min(x1), r.3.min(y1)))
            .filter(|r| r.0 < r.2 && r.1 < r.3)
            .collect();
        if dx > 0 && dy > 0 {
            if area_of(&clipped) == (x1 - x0) * (y1 - y0) {
                return false;
            }
            // Corner to corner: measured only where both corners stand
            // out of the net's metal. With metal of the net on the
            // inside of one, the outline steps there and has no corner
            // to measure from.
            let rising = (a.2 <= b.0) == (a.3 <= b.1);
            let corners = if rising {
                [(x0, y0, x0 + 1, y0 + 1), (x1 - 1, y1 - 1, x1, y1)]
            } else {
                [(x0, y1 - 1, x0 + 1, y1), (x1 - 1, y0, x1, y0 + 1)]
            };
            return corners.iter().all(|c| {
                !clipped
                    .iter()
                    .any(|r| r.0 <= c.0 && r.1 <= c.1 && r.2 >= c.2 && r.3 >= c.3)
            });
        }
        if x0 == x1 || y0 == y1 {
            // Corner to corner with one edge of each on one line: the
            // corners are as far apart as the two are, with no space
            // between that metal could cover. Closed by a piece of the
            // net's metal that reaches from the one corner to the other
            return !own.iter().any(|r| {
                r.0 < r.2 && r.1 < r.3 && r.0 <= x0 && r.1 <= y0 && r.2 >= x1 && r.3 >= y1
            });
        }
        // Face to face: closed by one piece of the net's metal from
        // edge to edge. Several pieces that cover the space between
        // them only together are one shape as well, but a checker that
        // measures piece by piece (OpenROAD's) reports the space, so
        // such a gap counts as open and gets one piece across it.
        !clipped.contains(&(x0, y0, x1, y1))
    }

    /// Whether two pieces of one net's metal that touch are joined
    /// over less than the layer's least width: each stands out past the
    /// other both ways (they overlap at a corner, or meet along part of
    /// an edge), the outline turns inward at the two far corners of
    /// what they share, and from one of those to the other is less
    /// than the least width (and more than nothing). The metal is one shape there, and too
    /// narrow a one (IHP's M2.a on a pad lengthened beside another pad
    /// of its net: joined over 0.16 um where 0.20 are wanted). Not so
    /// where other metal of the net (`own`) lies in either corner.
    fn necked(&self, slot: usize, a: Box, b: Box, own: &[Box]) -> bool {
        let least = self.rules[slot].least;
        let past =
            |a0: i64, a1: i64, b0: i64, b1: i64| (a0 < b0 && a1 < b1) || (b0 < a0 && b1 < a1);
        if least <= 0 || !past(a.0, a.2, b.0, b.2) || !past(a.1, a.3, b.1, b.3) {
            return false;
        }
        // What the two share: a box, or a stretch of an edge, or a point
        let (x0, y0, x1, y1) = (a.0.max(b.0), a.1.max(b.1), a.2.min(b.2), a.3.min(b.3));
        // (two that meet in a point only share nothing)
        let (across, along) = (x1 - x0, y1 - y0);
        if (across == 0 && along == 0) || across * across + along * along >= least * least {
            return false;
        }
        // The one to the left is the lower one, or the upper
        let rising = (a.0 < b.0) == (a.1 < b.1);
        let corners = if rising {
            [(x0 - 1, y1, x0, y1 + 1), (x1, y0 - 1, x1 + 1, y0)]
        } else {
            [(x0 - 1, y0 - 1, x0, y0), (x1, y1, x1 + 1, y1 + 1)]
        };
        corners.iter().all(|c| {
            !own.iter()
                .any(|r| r.0 <= c.0 && r.1 <= c.1 && r.2 >= c.2 && r.3 >= c.3)
        })
    }

    /// A net's metal on a slot that reaches into a neighbourhood
    fn metal_of(&self, slot: usize, around: Box, net: u32) -> Vec<Box> {
        let mut ids: Vec<u32> = Vec::new();
        for key in self.bins_of(around) {
            for &id in &self.bins[slot][key] {
                if self.all[id as usize].net == net && !ids.contains(&id) {
                    ids.push(id);
                }
            }
        }
        ids.iter().map(|id| self.all[*id as usize].rect).collect()
    }

    /// What a shape of `net` at `rect` would be too near to: `Err` when
    /// that is metal that never moves, else the nets, each once, added
    /// to `nets` (its own among them where a cut would be too near a
    /// cut of its own)
    fn probe(
        &self,
        slot: usize,
        rect: Box,
        net: u32,
        nets: &mut Vec<u32>,
    ) -> std::result::Result<(), ()> {
        self.probe_shapes(slot, rect, net, nets, None)
    }

    /// [`Shapes::probe`], with the shapes of other nets that are too
    /// near added to `ids`
    fn probe_shapes(
        &self,
        slot: usize,
        rect: Box,
        net: u32,
        nets: &mut Vec<u32>,
        mut ids: Option<&mut Vec<u32>>,
    ) -> std::result::Result<(), ()> {
        let r = self.rules[slot].reach;
        let around = (rect.0 - r, rect.1 - r, rect.2 + r, rect.3 + r);
        for key in self.bins_of(around) {
            for &id in &self.bins[slot][key] {
                let other = &self.all[id as usize];
                if self
                    .clash(slot, rect, other.rect, other.net == net)
                    .is_none()
                {
                    continue;
                }
                if other.net == NONE || id < self.permanent {
                    return Err(());
                }
                if !nets.contains(&other.net) {
                    nets.push(other.net);
                }
                if other.net != net {
                    if let Some(ids) = ids.as_deref_mut() {
                        ids.push(id);
                    }
                }
            }
        }
        Ok(())
    }
}

/// The wires that join one pin of a net to what was drawn of the net
/// before it: a net's wires are drawn pin by pin, each pin joined to
/// what is there already, so the net is a tree of these parts, and one
/// can be taken up with the parts that hang on it while the rest stay
#[derive(Debug, Clone, Default, PartialEq)]
pub struct Part {
    /// The pin joined: its index among the net's pins
    pub pin: usize,
    /// Its wires alone; those of the first pin joined begin with the
    /// driver's way onto the tracks
    pub wiring: NetWiring,
    /// The places its way leads over, from where it leaves what was
    /// drawn before (or from the driver, for the first)
    places: Vec<u32>,
    /// Whether it starts at the driver, not on another part
    first: bool,
    /// Whether its way leaves the net's plan
    outside: bool,
    /// Where its ways onto pins stand as two vias on each other, with
    /// a pad between them on the lowest routing layer that is on no
    /// place of the grid
    stacks: Vec<(i64, i64)>,
}

/// A part with its shapes: all those laid from the first to before the
/// second
#[derive(Clone)]
struct Laid {
    part: Part,
    ids: (u32, u32),
}

/// A net's wires as they were drawn, part by part in the order they
/// were laid: each lies as it may beside the ones before it
#[derive(Clone, Default)]
struct Drawn {
    parts: Vec<Laid>,
    /// The shapes of the metal that brought the finished net's shapes
    /// to their least area and closed its holes (a net kept from an
    /// earlier run has them): they belong to no part, and go when any
    /// part goes
    finish: Vec<u32>,
}

/// A net's parts as one list of wires, as [`NetWiring`] notes them
fn flat<'a>(parts: impl Iterator<Item = &'a Part>) -> NetWiring {
    let mut wiring = NetWiring::default();
    for part in parts {
        for segment in &part.wiring.segments {
            wiring.add_segment(*segment);
        }
        for via in &part.wiring.vias {
            wiring.add_via(*via);
        }
        wiring.pins.extend(part.wiring.pins.iter().copied());
        wiring.patches.extend(part.wiring.patches.iter().copied());
    }
    wiring
}

/// A piece of wire along a track: the grid it is on, from where, to
/// where
type Piece = (usize, (i64, i64), (i64, i64));

/// A way onto the tracks from a pin: the place it leads to and the
/// metal between the pin and that place
#[derive(Clone)]
struct Stub {
    place: u32,
    vias: Vec<(usize, (i64, i64))>,
    wire: Option<Piece>,
    /// Metal that makes a pad between two stacked vias as large as its
    /// layer wants a shape: the layer and the rectangle
    pad: Option<(usize, Box)>,
    /// The first via's metal on the pin's layer, where the pin is too
    /// small to hold it and it reaches beyond: it is measured for room
    /// like any other metal of the way
    below: Option<(usize, Box)>,
    cost: i64,
}

/// How many tracks of the layer above, beyond either end of a pin with
/// no place of the grid on it, the pin may be drawn on to
const BEYOND: usize = 3;

/// Per net whose port sits on a pad: the metal of the pad's pin there,
/// layer and box
type PadPins = HashMap<u32, Vec<(usize, Box)>>;

/// Where a search step came from
const FROM_TREE: u32 = u32::MAX;
const FROM_STUB: u32 = 1 << 31;

/// Where a pin of a net is searched for before the net's whole ground
#[derive(Clone, Copy, PartialEq, Eq)]
enum Near {
    /// In its own cells of the net's plan: the cells of its stretch of
    /// the global route, on the layers the plan allows there
    InPlan,
    /// In those cells on every layer: for a net let go of its plan
    OnEveryLayer,
    /// Not near the pin at all
    Nowhere,
}

/// What a run of the router's searches came to, for its debug line
#[derive(Clone, Default)]
struct Effort {
    /// Searches within the cells of a pin's own stretch of the global
    /// route, within the net's whole plan, and anywhere
    near: usize,
    planned: usize,
    wide: usize,
    /// The searches anywhere that found no way, and what all of them
    /// took
    wide_failed: usize,
    wide_time: std::time::Duration,
    /// Places taken off the heap: by all searches, and by those anywhere
    places: u64,
    wide_places: u64,
    /// The net one routing of which took longest
    slowest: Option<(usize, std::time::Duration)>,
}

impl Effort {
    fn slowest(&mut self, net: usize, time: std::time::Duration) {
        if self.slowest.is_none_or(|(_, longest)| time > longest) {
            self.slowest = Some((net, time));
        }
    }
}

#[derive(Clone)]
struct Router<'a> {
    design: &'a Design,
    /// With a pad ring: what the ring leaves free inside, and per net
    /// the metal of the pad pin its port sits on (layer and box).
    /// Outside the first a net's metal lies only inside the second.
    ring: Option<(Box, PadPins)>,
    /// Per routing layer, how far its metal is kept from other metal at
    /// the least: that near a ring cell a net's metal lies only in
    /// line with its pad's pin
    ring_room: Vec<i64>,
    lef: &'a Lef,
    options: WiringOptions,
    lowest: usize,
    grids: Vec<Grid>,
    vias: Vec<ViaKind>,
    /// The via from each grid to the next above
    up: Vec<Option<usize>>,
    /// The via from the layer below the lowest grid, where pins are
    pin_vias: Vec<usize>,
    shapes: Shapes,
    /// Per net: its shapes
    owned: Vec<Vec<u32>>,
    /// Per net: how often it was taken up
    taken_up: Vec<u32>,
    /// Per net whose parts are known: its wires part by part, so that
    /// one part can be taken up without the others
    drawn: Vec<Option<Drawn>>,
    /// Per net not routed yet: the ways onto its pins that are held
    /// free for it (the pin's index among the net's, and the shapes
    /// that hold the way)
    held: Vec<Vec<(usize, Vec<u32>)>>,
    /// The shapes of other nets that the net being routed was laid too
    /// near to
    hit: Vec<u32>,
    /// Per place: how often nets fought over it
    history: Vec<u16>,
    /// The global route's grid
    origin: (i64, i64),
    side: i64,
    columns: usize,
    rows: usize,
    grain: i64,
    pitch: i64,
    via_cost: i64,
    /// Other nets' wires block like fixed metal
    hard: bool,
    /// Per net: where it may lay no wire along a layer's tracks (layer
    /// and rectangle), so that a gate of it bears less of that layer's
    /// metal (see [`antenna_bar`])
    bars: Vec<Vec<(usize, Box)>>,
    /// What the searches have come to
    effort: Effort,
    /// Per net with antenna diodes on it: each diode's pin and the pin
    /// of the gate nearest it, as the net counts its pins (see
    /// [`gates_of_diodes`])
    diodes: Vec<Vec<(usize, usize)>>,
    /// Per net: whether its vias onto pins may reach beyond them on the
    /// pins' layer, because it found no way with every pad inside its
    /// pin (see [`Router::access_with`])
    reach: Vec<bool>,
    // Search state, kept between searches
    best: Vec<i64>,
    from: Vec<u32>,
    stamp: Vec<u32>,
    now: u32,
}

/// A cell's shape as placed
pub(super) fn placed(design: &Design, component: usize, rect: &Rect) -> Box {
    let c = &design.components[component];
    c.placed((
        design.to_dbu(rect.x0),
        design.to_dbu(rect.y0),
        design.to_dbu(rect.x1),
        design.to_dbu(rect.y1),
    ))
}

/// The largest rectangles that lie inside the metal `rects` cover
/// together: every rectangle inside it lies inside one of these. A pin
/// drawn as a polygon comes as several rectangles, and a via's pad that
/// fits in none of them may fit where two of them meet.
fn largest_within(rects: &[Box]) -> Vec<Box> {
    let mut xs: Vec<i64> = rects.iter().flat_map(|r| [r.0, r.2]).collect();
    xs.sort_unstable();
    xs.dedup();
    // Per slab between two neighbouring x: the spans in y that are metal
    let slabs: Vec<Vec<(i64, i64)>> = xs
        .windows(2)
        .map(|x| {
            let mut spans: Vec<(i64, i64)> = rects
                .iter()
                .filter(|r| r.0 <= x[0] && r.2 >= x[1] && r.1 < r.3)
                .map(|r| (r.1, r.3))
                .collect();
            spans.sort_unstable();
            let mut joined: Vec<(i64, i64)> = Vec::new();
            for (lo, hi) in spans {
                match joined.last_mut() {
                    Some(last) if lo <= last.1 => last.1 = last.1.max(hi),
                    _ => joined.push((lo, hi)),
                }
            }
            joined
        })
        .collect();
    let mut found: Vec<Box> = Vec::new();
    for first in 0..slabs.len() {
        let mut common = slabs[first].clone();
        for last in first..slabs.len() {
            if last > first {
                let mut both = Vec::new();
                for &(a, b) in &common {
                    for &(c, d) in &slabs[last] {
                        let (lo, hi) = (a.max(c), b.min(d));
                        if lo < hi {
                            both.push((lo, hi));
                        }
                    }
                }
                common = both;
            }
            if common.is_empty() {
                break;
            }
            found.extend(
                common
                    .iter()
                    .map(|&(lo, hi)| (xs[first], lo, xs[last + 1], hi)),
            );
        }
    }
    let inside = |a: &Box, b: &Box| a.0 >= b.0 && a.1 >= b.1 && a.2 <= b.2 && a.3 <= b.3;
    let mut largest: Vec<Box> = Vec::new();
    for (i, a) in found.iter().enumerate() {
        let covered = found
            .iter()
            .enumerate()
            .any(|(j, b)| j != i && inside(a, b) && (a != b || j < i));
        if !covered {
            largest.push(*a);
        }
    }
    largest
}

fn is_rail(pin: &MacroPin, width: f64) -> bool {
    matches!(pin.pin_use, PinUse::Power | PinUse::Ground)
        && pin
            .shapes
            .iter()
            .any(|(_, rect)| rect.x0 <= 0.0 && rect.x1 >= width)
}

impl<'a> Router<'a> {
    fn new(
        design: &'a Design,
        lef: &'a Lef,
        routed: &Routed,
        options: WiringOptions,
    ) -> Result<Self> {
        let used = design
            .components
            .iter()
            .filter(|c| !c.physical_only)
            .map(|c| c.cell.as_str());
        let Some((h, v)) = lef.route_layers(used) else {
            return Err(AsicError::Design(
                "the LEF files have no horizontal and vertical routing layer above the cells' \
                 pins to route on"
                    .into(),
            ));
        };
        let lowest = h.min(v);
        let dbu = |um: f64| design.to_dbu(um);
        let layers = lef.layers.len();

        // The vias between neighbouring layers: of those the LEF defines
        // for signal wires, the one whose metal reaches least across
        // each layer's tracks
        let mut vias: Vec<ViaKind> = Vec::new();
        let mut vias_between = |lower: usize, every: bool| -> Vec<usize> {
            let Some(below) = lef.layers.get(lower) else {
                return Vec::new();
            };
            let Some(above) = lef.layers.get(lower + 1) else {
                return Vec::new();
            };
            let Some(cut) = below.cut_above.as_ref() else {
                return Vec::new();
            };
            let across = |layer: &super::lef::Layer, r: Box| {
                if layer.direction == Direction::Horizontal {
                    r.3 - r.1
                } else {
                    r.2 - r.0
                }
            };
            let mut found: Vec<(i64, &str, [Box; 3])> = Vec::new();
            for via in lef.vias.values().filter(|via| via.default) {
                let on = |name: &str| -> Option<Box> {
                    let mut all = via.shapes.iter().filter(|(layer, _)| layer == name);
                    let (_, r) = all.next()?;
                    // One shape a layer: an array of cuts is no via for
                    // a signal wire's single track
                    all.next()
                        .is_none()
                        .then(|| (dbu(r.x0), dbu(r.y0), dbu(r.x1), dbu(r.y1)))
                };
                if via.shapes.len() != 3 {
                    continue;
                }
                let (Some(b), Some(c), Some(a)) = (on(&below.name), on(&cut.name), on(&above.name))
                else {
                    continue;
                };
                found.push((
                    across(below, b) + across(above, a),
                    via.name.as_str(),
                    [b, c, a],
                ));
            }
            found.sort_by(|a, b| (a.0, a.1).cmp(&(b.0, b.1)));
            if !every {
                found.truncate(1);
            }
            found
                .into_iter()
                .map(|(_, name, shapes)| {
                    vias.push(ViaKind {
                        name: name.to_string(),
                        slots: [lower, layers + lower, lower + 1],
                        shapes,
                    });
                    vias.len() - 1
                })
                .collect()
        };

        // The layers with tracks, from the lowest up while each crosses
        // the one before and a via joins them
        let tracks_of = |index: usize| -> Option<Vec<i64>> {
            let layer = &lef.layers[index];
            let at_x = layer.direction == Direction::Vertical;
            let t = design
                .tracks
                .iter()
                .find(|t| t.layer == layer.name && t.at_x == at_x)?;
            Some((0..t.count).map(|i| t.start + i * t.step).collect())
        };
        let mut stack: Vec<(usize, Vec<i64>)> = Vec::new();
        let mut up: Vec<Option<usize>> = Vec::new();
        for index in lowest..layers {
            let Some(tracks) = tracks_of(index) else {
                break;
            };
            if tracks.is_empty() {
                break;
            }
            if let Some((before, _)) = stack.last() {
                if lef.layers[*before].direction == lef.layers[index].direction {
                    break;
                }
                let Some(via) = vias_between(*before, false).first().copied() else {
                    break;
                };
                up.push(Some(via));
            }
            stack.push((index, tracks));
        }
        up.push(None);
        if stack.len() < 2 {
            return Err(AsicError::Design(
                "detailed routing needs two routing layers above the cells' pins that cross, \
                 with tracks, and a via the LEF defines between them"
                    .into(),
            ));
        }
        // Onto a pin below the lowest routing layer: every such via,
        // the one that reaches least across the tracks first. A pin too
        // narrow for the lower metal of that one takes the next that
        // fits (gf180mcu's pins are strips of the first metal 0.365 um
        // wide, and a via's pad there is 0.38 by 0.26 um or 0.26 by
        // 0.38 um)
        let pin_vias = lowest
            .checked_sub(1)
            .map(|below| vias_between(below, true))
            .unwrap_or_default();

        let mut grids: Vec<Grid> = Vec::new();
        let mut base = 0u32;
        for (g, (index, tracks)) in stack.iter().enumerate() {
            let layer = &lef.layers[*index];
            let mut stops: Vec<i64> = Vec::new();
            if g > 0 {
                stops.extend(&stack[g - 1].1);
            }
            if let Some((_, above)) = stack.get(g + 1) {
                stops.extend(above);
            }
            stops.sort_unstable();
            stops.dedup();
            let find = |list: &[i64], value: i64| {
                list.binary_search(&value).map_or(u32::MAX, |i| i as u32)
            };
            let none: &[i64] = &[];
            let below = if g > 0 { &stack[g - 1].1[..] } else { none };
            let above = stack.get(g + 1).map_or(none, |(_, t)| &t[..]);
            let grid = Grid {
                layer: *index,
                horizontal: layer.direction == Direction::Horizontal,
                stop_up: stops.iter().map(|s| find(above, *s)).collect(),
                stop_down: stops.iter().map(|s| find(below, *s)).collect(),
                track_up: Vec::new(),
                track_down: Vec::new(),
                tracks: tracks.clone(),
                base,
                half: dbu(layer.width) / 2,
                stops,
            };
            base += (grid.tracks.len() * grid.stops.len()) as u32;
            grids.push(grid);
        }
        for g in 0..grids.len() {
            let find = |other: Option<&Grid>, value: i64| {
                other.map_or(u32::MAX, |o| {
                    o.stops.binary_search(&value).map_or(u32::MAX, |i| i as u32)
                })
            };
            let track_up: Vec<u32> = grids[g]
                .tracks
                .iter()
                .map(|t| find(grids.get(g + 1), *t))
                .collect();
            let track_down: Vec<u32> = grids[g]
                .tracks
                .iter()
                .map(|t| find(g.checked_sub(1).map(|b| &grids[b]), *t))
                .collect();
            grids[g].track_up = track_up;
            grids[g].track_down = track_down;
        }

        // The rules, and the metal that is there before any wire
        let mut rules: Vec<Rule> = Vec::new();
        for layer in &lef.layers {
            let rows: Vec<(i64, Vec<i64>)> = layer
                .spacing
                .rows
                .iter()
                .map(|(width, row)| (dbu(*width), row.iter().map(|s| dbu(*s)).collect()))
                .collect();
            rules.push(Rule {
                lengths: layer.spacing.lengths.iter().map(|l| dbu(*l)).collect(),
                reach: rows
                    .iter()
                    .flat_map(|(_, row)| row.iter().copied())
                    .max()
                    .unwrap_or(0),
                rows,
                cut: false,
                least: dbu(layer.width),
            });
        }
        for layer in &lef.layers {
            let spacing = layer.cut_above.as_ref().map_or(0, |cut| dbu(cut.spacing));
            rules.push(Rule {
                lengths: vec![0],
                rows: vec![(0, vec![spacing])],
                reach: spacing,
                cut: true,
                least: 0,
            });
        }
        let pitch_of = |index: usize| {
            let layer = &lef.layers[index];
            dbu(if layer.direction == Direction::Horizontal {
                layer.pitch.1
            } else {
                layer.pitch.0
            })
        };
        let pitch = pitch_of(lowest).max(1);
        let mut shapes = Shapes {
            bin: 4 * pitch,
            rules,
            bins: Vec::new(),
            corner: (design.die.0, design.die.1),
            across: (((design.die.2 - design.die.0) / (4 * pitch)).max(0) + 1) as usize,
            up: (((design.die.3 - design.die.1) / (4 * pitch)).max(0) + 1) as usize,
            all: Vec::new(),
            permanent: 0,
        };
        shapes.bins = vec![vec![Vec::new(); shapes.across * shapes.up]; 2 * layers];
        let slot_of: HashMap<&str, usize> = lef
            .layers
            .iter()
            .enumerate()
            .map(|(i, layer)| (layer.name.as_str(), i))
            .collect();
        for (layer, rect) in power_metal(design, lef) {
            if let Some(&slot) = slot_of.get(layer) {
                shapes.add(slot, rect, NONE);
            }
        }
        let mut net_of: HashMap<(usize, &str), u32> = HashMap::default();
        for (n, net) in design.nets.iter().enumerate() {
            for pin in &net.pins {
                if let NetPin::Cell { component, pin } = pin {
                    net_of.insert((*component, pin.as_str()), n as u32);
                }
            }
        }
        let in_a_row = |y: i64| design.rows.iter().any(|row| row.y == y);
        for (index, c) in design.components.iter().enumerate() {
            let Some(cell) = lef.macros.get(&c.cell) else {
                continue;
            };
            for pin in cell.pins.values() {
                // The rows' rails are in the power grid's metal
                if is_rail(pin, cell.width) && in_a_row(c.y) {
                    continue;
                }
                let net = net_of
                    .get(&(index, pin.name.as_str()))
                    .copied()
                    .unwrap_or(NONE);
                for (layer, rect) in &pin.shapes {
                    if let Some(&slot) = slot_of.get(layer.as_str()) {
                        shapes.add(slot, placed(design, index, rect), net);
                    }
                }
            }
            for (layer, rect) in &cell.obstructions {
                if let Some(&slot) = slot_of.get(layer.as_str()) {
                    shapes.add(slot, placed(design, index, rect), NONE);
                }
            }
        }
        let mut pad_pins = PadPins::default();
        // The pad ring's cells: metal to keep off, but for the pin a
        // port sits on, which is its net's
        if let Some(ring) = &design.ring {
            for (index, c) in ring.cells.iter().enumerate() {
                let Some(cell) = lef.macros.get(&c.cell) else {
                    continue;
                };
                let lies = |rect: &Rect| {
                    c.placed((dbu(rect.x0), dbu(rect.y0), dbu(rect.x1), dbu(rect.y1)))
                };
                // The metal of the pins ports sit on, by layer
                let mut seated: Vec<(usize, Box, u32)> = Vec::new();
                for pin in cell.pins.values() {
                    let net = ring
                        .ports
                        .iter()
                        .find(|seat| seat.cell == index && seat.core_pin == pin.name)
                        .map_or(NONE, |seat| design.pins[seat.port].net as u32);
                    for (layer, rect) in &pin.shapes {
                        if let Some(&slot) = slot_of.get(layer.as_str()) {
                            shapes.add(slot, lies(rect), net);
                            if net != NONE {
                                seated.push((slot, lies(rect), net));
                                pad_pins.entry(net).or_default().push((slot, lies(rect)));
                            }
                        }
                    }
                }
                // A sheet of blocked metal over such a pin is the pin's
                // as far round it as the layer keeps metal apart
                for (layer, rect) in &cell.obstructions {
                    // Where the cell blocks the cuts between two layers
                    // no via of those may stand
                    // (a blocked sheet is as many cuts side by side as
                    // any rule counts: it is kept the most such a rule
                    // asks away)
                    if let Some((lower, cut)) =
                        lef.layers.iter().enumerate().find_map(|(lower, below)| {
                            below
                                .cut_above
                                .as_ref()
                                .filter(|cut| cut.name == *layer)
                                .map(|cut| (lower, cut))
                        })
                    {
                        let more = dbu(cut.most_spacing - cut.spacing).max(0);
                        let (x0, y0, x1, y1) = lies(rect);
                        shapes.add(
                            layers + lower,
                            (x0 - more, y0 - more, x1 + more, y1 + more),
                            NONE,
                        );
                    }
                    let Some(&slot) = slot_of.get(layer.as_str()) else {
                        continue;
                    };
                    let clearance = dbu(lef.layers[slot].spacing.farthest());
                    let mut rest = vec![lies(rect)];
                    for &(_, pin, net) in seated.iter().filter(|(on, ..)| *on == slot) {
                        let mut left = Vec::new();
                        for piece in rest {
                            let (keep, with_pin) =
                                super::pads::sheet_round_pins(piece, &[pin], clearance);
                            left.extend(keep);
                            for own in with_pin {
                                shapes.add(slot, own, net);
                            }
                        }
                        rest = left;
                    }
                    for piece in rest {
                        shapes.add(slot, piece, NONE);
                    }
                }
            }
        }
        for port in &design.pins {
            if let Some(&slot) = slot_of.get(port.layer.as_str()) {
                let (a, b, c, d) = port.shape;
                shapes.add(
                    slot,
                    (port.x + a, port.y + b, port.x + c, port.y + d),
                    port.net as u32,
                );
            }
        }

        let places = base as usize;
        let ring = design.ring.as_ref().map(|ring| (ring.inside, pad_pins));
        let ring_room: Vec<i64> = lef
            .layers
            .iter()
            .map(|layer| dbu(layer.spacing.least()))
            .collect();
        Ok(Router {
            design,
            ring,
            ring_room,
            lef,
            options,
            lowest,
            grids,
            vias,
            up,
            pin_vias,
            shapes,
            owned: vec![Vec::new(); design.nets.len()],
            taken_up: vec![0; design.nets.len()],
            drawn: vec![None; design.nets.len()],
            held: vec![Vec::new(); design.nets.len()],
            hit: Vec::new(),
            history: vec![0; places],
            origin: routed.origin,
            side: routed.side,
            columns: routed.columns,
            rows: routed.rows,
            grain: design.to_dbu(lef.manufacturing_grid.unwrap_or(0.0)).max(1),
            pitch,
            via_cost: (options.via * pitch as f64).round() as i64,
            hard: false,
            bars: vec![Vec::new(); design.nets.len()],
            effort: Effort::default(),
            diodes: gates_of_diodes(design, lef),
            reach: vec![false; design.nets.len()],
            best: vec![0; places],
            from: vec![0; places],
            stamp: vec![0; places],
            now: 0,
        })
    }

    /// The grid, track and stop of a place
    fn at(&self, place: u32) -> (usize, usize, usize) {
        let g = self
            .grids
            .iter()
            .rposition(|grid| grid.base <= place)
            .unwrap_or(0);
        let grid = &self.grids[g];
        let rest = (place - grid.base) as usize;
        (g, rest / grid.stops.len(), rest % grid.stops.len())
    }

    fn point(&self, place: u32) -> (i64, i64) {
        let (g, t, s) = self.at(place);
        self.grids[g].point(t, s)
    }

    /// The grid cell of the global route a point is in
    fn cell(&self, (x, y): (i64, i64)) -> usize {
        let column = ((x - self.origin.0).div_euclid(self.side)).clamp(0, self.columns as i64 - 1);
        let row = ((y - self.origin.1).div_euclid(self.side)).clamp(0, self.rows as i64 - 1);
        row as usize * self.columns + column as usize
    }

    /// The piece of wire between two places of one layer: along a
    /// track, or across from a track to the next
    fn piece(&self, a: u32, b: u32) -> (usize, Box) {
        let grid = &self.grids[self.at(a).0];
        let ((ax, ay), (bx, by)) = (self.point(a), self.point(b));
        (
            grid.layer,
            (
                ax.min(bx) - grid.half,
                ay.min(by) - grid.half,
                ax.max(bx) + grid.half,
                ay.max(by) + grid.half,
            ),
        )
    }

    /// What laying a shape costs a net: `None` when it may not be laid
    fn price(&self, slot: usize, rect: Box, net: u32, scratch: &mut Vec<u32>) -> Option<i64> {
        // In a pad ring's cells a net has no metal but inside the pad
        // pin its port sits on: what a pad's LEF blocks round its pins
        // is the pad's own metal, whatever room is measured to it. And
        // nearer the ring's cells than its layer keeps metal apart, a
        // net's metal lies only in line with that pin: beside the pin
        // the pad's metal reaches to the pad's edge.
        if let Some((inside, pins)) = &self.ring {
            let within = |a: Box, b: Box| a.0 >= b.0 && a.1 >= b.1 && a.2 <= b.2 && a.3 <= b.3;
            let room = self.ring_room.get(slot).copied().unwrap_or(0);
            let (x0, y0, x1, y1) = rect;
            let near = (x0 - room, y0 - room, x1 + room, y1 + room);
            if !within(near, *inside) {
                // What of the shape, with that room on towards the ring,
                // lies in the ring: all of it, unless it reaches in over
                // one side of the inside only
                let over = [
                    near.0 < inside.0,
                    near.1 < inside.1,
                    near.2 > inside.2,
                    near.3 > inside.3,
                ];
                let in_ring = match over {
                    [true, false, false, false] => (near.0, y0, near.2.min(inside.0), y1),
                    [false, true, false, false] => (x0, near.1, x1, near.3.min(inside.1)),
                    [false, false, true, false] => (near.0.max(inside.2), y0, near.2, y1),
                    [false, false, false, true] => (x0, near.1.max(inside.3), x1, near.3),
                    _ => near,
                };
                let on_its_pin = pins.get(&net).is_some_and(|pins| {
                    pins.iter()
                        .any(|&(layer, pin)| layer == slot && within(in_ring, pin))
                });
                if !on_its_pin {
                    return None;
                }
            }
        }
        scratch.clear();
        self.shapes.probe(slot, rect, net, scratch).ok()?;
        // Too near a cut of its own, or other nets' wires when those
        // block
        if scratch.contains(&net) || (self.hard && !scratch.is_empty()) {
            return None;
        }
        Some(
            scratch
                .iter()
                .map(|other| 8 * self.pitch * (1 + self.taken_up[*other as usize] as i64))
                .sum(),
        )
    }

    /// How many other pads' nets have metal on the two tracks to either
    /// side of a piece of wire of a pad's net (none for any other net).
    ///
    /// The wires between a pad ring and its core are the longest of a
    /// chip, and they leave the ring side by side: on tracks next to
    /// each other for a millimetre or two, each bears more than twice
    /// what it would alone (IHP's Metal2 and Metal3: 0.08 fF a micron
    /// alone, up to 0.22 between two neighbours), which is what puts
    /// an input pad over the load its library allows. With two tracks
    /// free between them they weigh within a tenth of a wire alone,
    /// and the space between ring and core has the room. So a piece
    /// beside another pad's wire costs its length again for each: the
    /// later of two nets steps aside where it can, and still runs
    /// beside the other where it has no other way.
    fn pads_beside(&self, g: usize, track: usize, rect: Box, net: u32) -> i64 {
        let Some((_, pins)) = &self.ring else {
            return 0;
        };
        if !pins.contains_key(&net) {
            return 0;
        }
        let grid = &self.grids[g];
        let tracks = &grid.tracks;
        let low = tracks[track.saturating_sub(2)] - grid.half;
        let high = tracks[(track + 2).min(tracks.len() - 1)] + grid.half;
        let around = if grid.horizontal {
            (rect.0, low, rect.2, high)
        } else {
            (low, rect.1, high, rect.3)
        };
        let mut others: Vec<u32> = Vec::new();
        for key in self.shapes.bins_of(around) {
            for &id in &self.shapes.bins[grid.layer][key] {
                let other = &self.shapes.all[id as usize];
                if id < self.shapes.permanent
                    || other.net == net
                    || others.contains(&other.net)
                    || !pins.contains_key(&other.net)
                {
                    continue;
                }
                let (dx, dy) = gaps(around, other.rect);
                if dx < 0 && dy < 0 {
                    others.push(other.net);
                }
            }
        }
        others.len() as i64
    }

    fn via_shapes(&self, via: usize, (x, y): (i64, i64)) -> [(usize, Box); 3] {
        let kind = &self.vias[via];
        let at = |i: usize| {
            let (a, b, c, d) = kind.shapes[i];
            (kind.slots[i], (x + a, y + b, x + c, y + d))
        };
        [at(0), at(1), at(2)]
    }

    /// The shapes of a via that are measured: not the metal below the
    /// lowest routing layer, which lies inside a pin
    fn via_price(
        &self,
        via: usize,
        at: (i64, i64),
        net: u32,
        scratch: &mut Vec<u32>,
    ) -> Option<i64> {
        let mut total = 0;
        for (slot, rect) in self.via_shapes(via, at) {
            if slot < self.lowest {
                continue;
            }
            total += self.price(slot, rect, net, scratch)?;
        }
        Some(total)
    }

    fn stub_shapes(&self, stub: &Stub) -> Vec<(usize, Box)> {
        let mut shapes = Vec::new();
        for &(via, at) in &stub.vias {
            shapes.extend(
                self.via_shapes(via, at)
                    .into_iter()
                    .filter(|(slot, _)| *slot >= self.lowest),
            );
        }
        if let Some((g, from, to)) = stub.wire {
            let grid = &self.grids[g];
            let (across, a) = grid.split(from);
            let (_, b) = grid.split(to);
            shapes.push((grid.layer, grid.wire(across, a, b)));
        }
        shapes.extend(stub.pad);
        shapes.extend(stub.below);
        shapes
    }

    fn stub_price(&self, stub: &Stub, net: u32, scratch: &mut Vec<u32>) -> Option<i64> {
        let mut total = stub.cost;
        for (slot, rect) in self.stub_shapes(stub) {
            total += self.price(slot, rect, net, scratch)?;
        }
        Some(total)
    }

    /// The ways onto the tracks from one end of a net
    fn access(&self, pin: &NetPin) -> Vec<Stub> {
        self.access_with(pin, false)
    }

    /// [`Router::access`], with `reach` also where a via's metal has to
    /// reach beyond the pin for it (see `beyond` below): for a net that
    /// found no way without
    fn access_with(&self, pin: &NetPin, reach: bool) -> Vec<Stub> {
        let mut shapes: Vec<(usize, Box)> = Vec::new();
        // A port that sits on a pad's pin
        let pad: Option<Box> = match (pin, &self.design.ring) {
            (NetPin::Port(index), Some(ring)) => ring
                .ports
                .iter()
                .find(|seat| seat.port == *index)
                .map(|seat| ring.cells[seat.cell].covers()),
            _ => None,
        };
        let on_a_pad = pad.is_some();
        match pin {
            NetPin::Port(index) => {
                let port = &self.design.pins[*index];
                if let Some(layer) = self.lef.layers.iter().position(|l| l.name == port.layer) {
                    let (a, b, c, d) = port.shape;
                    shapes.push((layer, (port.x + a, port.y + b, port.x + c, port.y + d)));
                }
            }
            NetPin::Cell { component, pin } => {
                let cell = self
                    .lef
                    .macros
                    .get(&self.design.components[*component].cell);
                if let Some(pin) = cell.and_then(|cell| cell.pins.get(pin)) {
                    for (layer, rect) in &pin.shapes {
                        if let Some(layer) = self.lef.layers.iter().position(|l| l.name == *layer) {
                            shapes.push((layer, placed(self.design, *component, rect)));
                        }
                    }
                }
            }
        }
        // A pin below the routing layers none of whose rectangles takes
        // a via's pad: the pad may fit where they meet
        let fits = |rect: &Box| {
            self.pin_vias.iter().any(|&via| {
                let (bx0, by0, bx1, by1) = self.vias[via].shapes[0];
                rect.0 - bx0 <= rect.2 - bx1 && rect.1 - by0 <= rect.3 - by1
            })
        };
        let below: Vec<Box> = shapes
            .iter()
            .filter(|(layer, _)| layer + 1 == self.lowest)
            .map(|(_, rect)| *rect)
            .collect();
        if below.len() > 1 && !below.iter().any(fits) {
            let layer = self.lowest - 1;
            shapes.extend(
                largest_within(&below)
                    .into_iter()
                    .filter(fits)
                    .map(|rect| (layer, rect)),
            );
        }
        // A pin with no room for any via's pad, wherever its rectangles
        // lie together (IHP's sg13g2 draws pins 0.16 um wide, narrower
        // than a cut): the cut stands inside the pin, and the via's metal
        // on the pin's layer reaches beyond it. Every via that can is a
        // way of its own there, since what lies around the pin decides
        // which pad has room.
        let cut_fits = |rect: &Box| {
            self.pin_vias.iter().any(|&via| {
                let (bx0, by0, bx1, by1) = self.vias[via].shapes[1];
                rect.0 - bx0 <= rect.2 - bx1 && rect.1 - by0 <= rect.3 - by1
            })
        };
        let beyond = !below.is_empty()
            && (reach
                || !shapes
                    .iter()
                    .any(|(layer, rect)| layer + 1 == self.lowest && fits(rect)));
        if beyond && below.len() > 1 && !below.iter().any(cut_fits) {
            let layer = self.lowest - 1;
            shapes.extend(
                largest_within(&below)
                    .into_iter()
                    .filter(cut_fits)
                    .map(|rect| (layer, rect)),
            );
        }
        // Which of a via's shapes has to lie inside the pin
        let inside = usize::from(beyond);
        let pin_metal = shapes.clone();
        let mut stubs: Vec<Stub> = Vec::new();
        let within = |list: &[i64], lo: i64, hi: i64| {
            let first = list.partition_point(|v| *v < lo);
            let end = list.partition_point(|v| *v <= hi);
            first..end.max(first)
        };
        for (layer, rect) in shapes {
            if layer >= self.lowest {
                // A wire on a track through the pin's metal
                let Some(g) = self.grids.iter().position(|grid| grid.layer == layer) else {
                    continue;
                };
                let grid = &self.grids[g];
                let (lo, a) = grid.split((rect.0, rect.1));
                let (hi, b) = grid.split((rect.2, rect.3));
                let mut tracks = within(&grid.tracks, lo + grid.half, hi - grid.half);
                if tracks.is_empty() {
                    tracks = within(&grid.tracks, lo, hi);
                }
                let mut stops = within(&grid.stops, a + grid.half, b - grid.half);
                if stops.is_empty() {
                    stops = within(&grid.stops, a, b);
                }
                // On a pad a wire lies inside the pin with its whole
                // width, or not in the pad at all: beside the pin is the
                // pad's own metal
                if on_a_pad {
                    tracks = within(&grid.tracks, lo + grid.half, hi - grid.half);
                }
                let on_the_grid = !tracks.is_empty() && !stops.is_empty();
                for t in tracks.clone() {
                    for s in stops.clone() {
                        stubs.push(Stub {
                            place: grid.place(t, s),
                            vias: Vec::new(),
                            wire: None,
                            pad: None,
                            below: None,
                            cost: 0,
                        });
                    }
                }
                // A pad's pin lies under the pad's own blocked metal, up
                // to the pad's edge. On a pad at the chip's left or right
                // it lies across its layer's tracks, and a wire along
                // any of them stays inside the pad: the pin is drawn on
                // across the tracks to one of the next beyond either end,
                // at a stop of the grid on it, or else at its middle
                // with a piece of wire along that track to either stop
                // beside
                if on_a_pad {
                    let middle = (a + b) / 2;
                    let middle = (middle + self.grain / 2).div_euclid(self.grain) * self.grain;
                    // (a wire at a stop must lie inside the pin with its
                    // whole width: beside the pin is the pad's metal)
                    let whole = within(&grid.stops, a + grid.half, b - grid.half);
                    let at: Vec<(i64, Option<usize>)> = if whole.is_empty() {
                        vec![(middle, None)]
                    } else {
                        whole.map(|s| (grid.stops[s], Some(s))).collect()
                    };
                    let before = grid.tracks.partition_point(|v| *v < lo);
                    let after = grid.tracks.partition_point(|v| *v <= hi);
                    let outside = (before.saturating_sub(BEYOND)..before)
                        .chain(after..(after + BEYOND).min(grid.tracks.len()));
                    for t in outside {
                        let across = grid.tracks[t];
                        let (from, to) = if across > hi {
                            ((hi - grid.half).max(lo), across + grid.half)
                        } else {
                            (across - grid.half, (lo + grid.half).min(hi))
                        };
                        let join = |across: i64, along: i64| {
                            if grid.horizontal {
                                (along, across)
                            } else {
                                (across, along)
                            }
                        };
                        for &(along, stop) in &at {
                            let (low, high) =
                                (join(from, along - grid.half), join(to, along + grid.half));
                            let drawn = Some((layer, (low.0, low.1, high.0, high.1)));
                            let reach = (to - from).abs();
                            if let Some(s) = stop {
                                stubs.push(Stub {
                                    place: grid.place(t, s),
                                    vias: Vec::new(),
                                    wire: None,
                                    pad: drawn,
                                    below: None,
                                    cost: reach,
                                });
                                continue;
                            }
                            let next = grid.stops.partition_point(|v| *v < along);
                            for s in [
                                next.checked_sub(1),
                                (next < grid.stops.len()).then_some(next),
                            ]
                            .into_iter()
                            .flatten()
                            {
                                stubs.push(Stub {
                                    place: grid.place(t, s),
                                    vias: Vec::new(),
                                    wire: Some((
                                        g,
                                        join(across, along),
                                        join(across, grid.stops[s]),
                                    )),
                                    pad: drawn,
                                    below: None,
                                    cost: reach + (grid.stops[s] - along).abs(),
                                });
                            }
                        }
                    }
                }
                // (a cell's pin is left with the ways it has: drawn on
                // like this, a pin made of several pieces can be met
                // corner to corner, narrower than its layer allows)
                if on_the_grid || !on_a_pad {
                    continue;
                }
                // A pad's pin with no place of the grid on it (it is a
                // strip a quarter of a micron thin, wherever the tracks
                // lie). A point of the strip's middle line, on the
                // manufacturing grid
                let snap = |v: i64, lo: i64, hi: i64| {
                    let s = (v + self.grain / 2).div_euclid(self.grain) * self.grain;
                    if s < lo {
                        s + self.grain
                    } else if s > hi {
                        s - self.grain
                    } else {
                        s
                    }
                };
                // Where a track of its own layer crosses it between two
                // stops: a piece of wire along the track to either
                for t in tracks {
                    let across = grid.tracks[t];
                    let along = snap((a + b) / 2, a, b);
                    if along < a || along > b {
                        continue;
                    }
                    let join = |across: i64, along: i64| {
                        if grid.horizontal {
                            (along, across)
                        } else {
                            (across, along)
                        }
                    };
                    let next = grid.stops.partition_point(|v| *v < along);
                    for s in [
                        next.checked_sub(1),
                        (next < grid.stops.len()).then_some(next),
                    ]
                    .into_iter()
                    .flatten()
                    {
                        stubs.push(Stub {
                            place: grid.place(t, s),
                            vias: Vec::new(),
                            wire: Some((g, join(across, along), join(across, grid.stops[s]))),
                            pad: None,
                            below: None,
                            cost: (grid.stops[s] - along).abs(),
                        });
                    }
                }
                // Where a track of the layer above crosses it: a via
                // on the strip's middle line there, and a piece of wire
                // along that track to either stop beside it
                let (Some(via), Some(upper)) =
                    (self.up.get(g).copied().flatten(), self.grids.get(g + 1))
                else {
                    continue;
                };
                let (lo, a) = upper.split((rect.0, rect.1));
                let (hi, b) = upper.split((rect.2, rect.3));
                let along = snap((a + b) / 2, a, b);
                if along < a || along > b {
                    continue;
                }
                let join = |across: i64, along: i64| {
                    if upper.horizontal {
                        (along, across)
                    } else {
                        (across, along)
                    }
                };
                for t in within(&upper.tracks, lo, hi) {
                    let across = upper.tracks[t];
                    let next = upper.stops.partition_point(|v| *v < along);
                    for s in [
                        next.checked_sub(1),
                        (next < upper.stops.len()).then_some(next),
                    ]
                    .into_iter()
                    .flatten()
                    {
                        stubs.push(Stub {
                            place: upper.place(t, s),
                            vias: vec![(via, join(across, along))],
                            wire: Some((g + 1, join(across, along), join(across, upper.stops[s]))),
                            pad: None,
                            below: None,
                            cost: self.via_cost + (upper.stops[s] - along).abs(),
                        });
                    }
                }
                // Where no via may stand on the strip (a pad blocks the
                // layer above over its own pins, up to its edge): the
                // strip drawn on along its own layer, off the tracks,
                // to one of the next tracks of the layer above beyond
                // either end, and the via there
                let before = upper.tracks.partition_point(|v| *v < lo);
                let after = upper.tracks.partition_point(|v| *v <= hi);
                let outside = (before.saturating_sub(BEYOND)..before)
                    .chain(after..(after + BEYOND).min(upper.tracks.len()));
                for t in outside {
                    let across = upper.tracks[t];
                    // From inside the strip's end to the via's middle
                    let (from, to) = if across > hi {
                        ((hi - grid.half).max(lo), across)
                    } else {
                        (across, (lo + grid.half).min(hi))
                    };
                    let drawn = if upper.horizontal {
                        (along - grid.half, from, along + grid.half, to)
                    } else {
                        (from, along - grid.half, to, along + grid.half)
                    };
                    let next = upper.stops.partition_point(|v| *v < along);
                    for s in [
                        next.checked_sub(1),
                        (next < upper.stops.len()).then_some(next),
                    ]
                    .into_iter()
                    .flatten()
                    {
                        stubs.push(Stub {
                            place: upper.place(t, s),
                            vias: vec![(via, join(across, along))],
                            wire: Some((g + 1, join(across, along), join(across, upper.stops[s]))),
                            pad: Some((layer, drawn)),
                            below: None,
                            cost: self.via_cost + (upper.stops[s] - along).abs() + (to - from),
                        });
                    }
                }
                continue;
            }
            if layer + 1 != self.lowest {
                continue;
            }
            // Where the via's middle may be for its lower metal to lie
            // inside the pin: of the first via that can stand on a track
            // of the lowest layer there, or else of the first that fits
            // there at all
            let windows: Vec<(usize, Box)> = self
                .pin_vias
                .iter()
                .filter_map(|&via| {
                    let (bx0, by0, bx1, by1) = self.vias[via].shapes[inside];
                    let window = (rect.0 - bx0, rect.1 - by0, rect.2 - bx1, rect.3 - by1);
                    (window.0 <= window.2 && window.1 <= window.3).then_some((via, window))
                })
                .collect();
            let on_a_track = |window: &Box| {
                let grid = &self.grids[0];
                let (lo, _) = grid.split((window.0, window.1));
                let (hi, _) = grid.split((window.2, window.3));
                !within(&grid.tracks, lo, hi).is_empty()
            };
            let chosen: Vec<(usize, Box)> = if beyond {
                windows.clone()
            } else {
                windows
                    .iter()
                    .find(|(_, window)| on_a_track(window))
                    .or(windows.first())
                    .into_iter()
                    .copied()
                    .collect()
            };
            for (via, (wx0, wy0, wx1, wy1)) in chosen {
                // The via's metal on the pin's layer, where it reaches beyond
                let reach = |at: (i64, i64)| {
                    beyond.then(|| {
                        let (a, b, c, d) = self.vias[via].shapes[0];
                        (
                            self.vias[via].slots[0],
                            (at.0 + a, at.1 + b, at.0 + c, at.1 + d),
                        )
                    })
                };
                let grid = &self.grids[0];
                let (lo, a) = grid.split((wx0, wy0));
                let (hi, b) = grid.split((wx1, wy1));
                let snap = |v: i64, lo: i64, hi: i64| {
                    let s = (v + self.grain / 2).div_euclid(self.grain) * self.grain;
                    if s < lo {
                        s + self.grain
                    } else if s > hi {
                        s - self.grain
                    } else {
                        s
                    }
                };
                let join = |across: i64, along: i64| {
                    if grid.horizontal {
                        (along, across)
                    } else {
                        (across, along)
                    }
                };
                // On a track of the lowest layer that passes over the pin
                let tracks = within(&grid.tracks, lo, hi);
                for t in tracks.clone() {
                    let across = grid.tracks[t];
                    let stops = within(&grid.stops, a, b);
                    if !stops.is_empty() {
                        for s in stops {
                            stubs.push(Stub {
                                place: grid.place(t, s),
                                vias: vec![(via, join(across, grid.stops[s]))],
                                wire: None,
                                pad: None,
                                below: reach(join(across, grid.stops[s])),
                                cost: self.via_cost,
                            });
                        }
                        continue;
                    }
                    // Between two stops: a piece of wire to either
                    let along = snap((a + b) / 2, a, b);
                    if along < a || along > b {
                        continue;
                    }
                    let next = grid.stops.partition_point(|v| *v < along);
                    for s in [
                        next.checked_sub(1),
                        (next < grid.stops.len()).then_some(next),
                    ]
                    .into_iter()
                    .flatten()
                    {
                        stubs.push(Stub {
                            place: grid.place(t, s),
                            vias: vec![(via, join(across, along))],
                            wire: Some((0, join(across, along), join(across, grid.stops[s]))),
                            pad: None,
                            below: reach(join(across, along)),
                            cost: self.via_cost + (grid.stops[s] - along).abs(),
                        });
                    }
                }
                // No track of the lowest layer passes over it: straight up
                // through a second via to a track of the next layer that
                // does
                let (Some(second), true) = (self.up[0], tracks.is_empty()) else {
                    continue;
                };
                let upper = &self.grids[1];
                let across = snap((lo + hi) / 2, lo, hi);
                if across < lo || across > hi {
                    continue;
                }
                // Between the two vias nothing lies on the lowest layer but
                // their pads. Where those are less than the layer wants a
                // shape to be, the way carries the metal that makes them
                // enough, along the layer's direction to either side or to
                // both: it is measured for room with the way itself, and a
                // way with no room for it is not taken (when the net is
                // drawn there may be none left; see [`Router::fill_out`])
                let pads = |at: (i64, i64)| -> Vec<Option<(usize, Box)>> {
                    let slot = grid.layer;
                    let dbu = self.design.dbu as f64;
                    let Some(least) = self.lef.layers[slot]
                        .min_area
                        .map(|a| (a * dbu * dbu).ceil() as i64)
                    else {
                        return vec![None];
                    };
                    let here = |r: Box| (r.0 + at.0, r.1 + at.1, r.2 + at.0, r.3 + at.1);
                    let own = [
                        here(self.vias[via].shapes[2]),
                        here(self.vias[second].shapes[0]),
                    ];
                    if area_of(&own) >= least {
                        return vec![None];
                    }
                    let seed = *own
                        .iter()
                        .max_by_key(|r| ((r.2 - r.0) * (r.3 - r.1), std::cmp::Reverse(**r)))
                        .expect("two pads");
                    let (lo, hi, wide) = if grid.horizontal {
                        (seed.0, seed.2, seed.3 - seed.1)
                    } else {
                        (seed.1, seed.3, seed.2 - seed.0)
                    };
                    let grain = self.grain;
                    let length = ((least + wide - 1) / wide.max(1) + grain - 1) / grain * grain;
                    let more = (length - (hi - lo)).max(0);
                    let half = (more / 2 + grain - 1) / grain * grain;
                    [(half, more - half.min(more)), (more, 0), (0, more)]
                        .into_iter()
                        .map(|(before, after)| {
                            Some((
                                slot,
                                if grid.horizontal {
                                    (lo - before, seed.1, hi + after, seed.3)
                                } else {
                                    (seed.0, lo - before, seed.2, hi + after)
                                },
                            ))
                        })
                        .collect()
                };
                for t in within(&upper.tracks, a, b) {
                    let along = upper.tracks[t];
                    let at = join(across, along);
                    let next = upper.stops.partition_point(|v| *v < across);
                    for s in [
                        next.checked_sub(1),
                        (next < upper.stops.len()).then_some(next),
                    ]
                    .into_iter()
                    .flatten()
                    {
                        for pad in pads(at) {
                            stubs.push(Stub {
                                place: upper.place(t, s),
                                vias: vec![(via, at), (second, at)],
                                wire: Some((1, at, upper.point(t, s))),
                                pad,
                                below: reach(at),
                                cost: 2 * self.via_cost + (upper.stops[s] - across).abs(),
                            });
                        }
                    }
                }
            }
        }
        // On a pad no metal of a way lies in the pad but inside the pin
        // itself: what the pad's LEF blocks there is the pad's own
        // metal, whatever the room measured to it
        if let Some(pad) = pad {
            let layers = self.lef.layers.len();
            stubs.retain(|stub| {
                self.stub_shapes(stub).into_iter().all(|(slot, metal)| {
                    let within = (
                        metal.0.max(pad.0),
                        metal.1.max(pad.1),
                        metal.2.min(pad.2),
                        metal.3.min(pad.3),
                    );
                    slot >= layers
                        || within.0 >= within.2
                        || within.1 >= within.3
                        || pin_metal.iter().any(|&(layer, pin)| {
                            layer == slot
                                && within.0 >= pin.0
                                && within.1 >= pin.1
                                && within.2 <= pin.2
                                && within.3 <= pin.3
                        })
                })
            });
        }
        stubs
    }

    /// Keep for every pin that can be reached through one via only
    /// the room that via takes: whatever its net's wires do, that via
    /// will stand there, and metal of another net laid too near it
    /// would have to go again
    fn claim(&mut self) {
        for (net, wires) in self.design.nets.iter().enumerate() {
            if wires.pins.len() < 2 {
                continue;
            }
            for pin in &wires.pins {
                let stubs = self.access(pin);
                let Some(first) = stubs.first().and_then(|stub| stub.vias.first()).copied() else {
                    continue;
                };
                if stubs.iter().any(|stub| stub.vias.first() != Some(&first)) {
                    continue;
                }
                for (slot, rect) in self.via_shapes(first.0, first.1) {
                    if slot >= self.lowest {
                        self.shapes.add(slot, rect, net as u32);
                    }
                }
            }
        }
    }

    /// Hold one way onto a pin free for its net, if one is: the metal
    /// of the first of the pin's ways up that is clear of everything
    /// laid and held so far lies there as the net's, until the net is
    /// routed. Another net's wire may cross it at the price of crowding
    /// that net, and then another way is held, while there is one.
    /// A pin with one way up has it for good ([`Router::claim`]); a
    /// pin on the routing layers needs none.
    fn hold(&mut self, net: usize, pin: usize) {
        let stubs = self.access(&self.design.nets[net].pins[pin]);
        let Some(first) = stubs.first().and_then(|stub| stub.vias.first()) else {
            return;
        };
        if stubs.iter().all(|stub| stub.vias.first() == Some(first)) {
            return;
        }
        let mut near = Vec::new();
        let free = stubs.iter().find_map(|stub| {
            let shapes: Vec<(usize, Box)> = self
                .stub_shapes(stub)
                .into_iter()
                .filter(|(slot, _)| *slot >= self.lowest)
                .collect();
            near.clear();
            shapes
                .iter()
                .all(|(slot, rect)| {
                    self.shapes
                        .probe(*slot, *rect, net as u32, &mut near)
                        .is_ok()
                        && near.is_empty()
                })
                .then_some(shapes)
        });
        if let Some(shapes) = free {
            let ids = shapes
                .into_iter()
                .map(|(slot, rect)| self.shapes.add(slot, rect, net as u32))
                .collect();
            self.held[net].push((pin, ids));
        }
    }

    /// Give up the ways held for a net: all of them, or with `hit` the
    /// ones that have one of those shapes, for which others are held
    /// where there are any
    fn release(&mut self, net: usize, hit: Option<&[u32]>) {
        let held = std::mem::take(&mut self.held[net]);
        let mut again = Vec::new();
        for (pin, ids) in held {
            if hit.is_some_and(|hit| !ids.iter().any(|id| hit.contains(id))) {
                self.held[net].push((pin, ids));
                continue;
            }
            for id in ids {
                self.shapes.remove(id);
            }
            again.push(pin);
        }
        if hit.is_some() {
            for pin in again {
                self.hold(net, pin);
            }
        }
    }

    /// Take a net's wires up
    fn take_up(&mut self, net: usize) {
        self.drawn[net] = None;
        for id in std::mem::take(&mut self.owned[net]) {
            self.shapes.remove(id);
        }
    }

    /// Take up as much of a net as must go for the shapes `hit` (of any
    /// nets) to go: the parts that have one of them, the parts that
    /// hang on those, and the parts laid after one of those so near it
    /// that they may have counted on its metal (a gap between two shapes
    /// of a net is none where the net's own metal fills it). Every
    /// other part stays, and the net is whole again once
    /// [`Router::route_net`] has joined the pins of the parts taken up.
    /// A net whose parts are not known (its wires were kept from a run
    /// that did not say) is taken up whole, and so is one whose first
    /// part must go: all others hang on it. Whether a part of it
    /// stayed.
    fn take_up_for(&mut self, net: usize, hit: &[u32]) -> bool {
        let Some(drawn) = self.drawn[net].as_ref() else {
            self.take_up(net);
            return false;
        };
        let mine: Vec<u32> = hit
            .iter()
            .copied()
            .filter(|id| self.shapes.all[*id as usize].net == net as u32)
            .collect();
        let mut found = mine.iter().any(|id| drawn.finish.contains(id));
        let mut gone = vec![false; drawn.parts.len()];
        let mut staying: HashSet<u32> = HashSet::default();
        let mut leaving: Vec<(usize, Box)> = Vec::new();
        for (index, laid) in drawn.parts.iter().enumerate() {
            let shapes = || {
                (laid.ids.0..laid.ids.1)
                    .map(|id| &self.shapes.all[id as usize])
                    .filter(|shape| shape.net == net as u32)
            };
            let in_the_way = mine.iter().any(|id| (laid.ids.0..laid.ids.1).contains(id));
            found |= in_the_way;
            let hangs = !laid.part.first
                && laid
                    .part
                    .places
                    .first()
                    .is_none_or(|root| !staying.contains(root));
            let counted_on = || {
                shapes().any(|shape| {
                    let slot = shape.slot as usize;
                    !self.shapes.rules[slot].cut
                        && leaving.iter().any(|(other, rect)| {
                            *other == slot
                                && self.shapes.too_near(slot, shape.rect, *rect).is_some()
                        })
                })
            };
            if in_the_way || hangs || counted_on() {
                gone[index] = true;
                leaving.extend(shapes().map(|shape| (shape.slot as usize, shape.rect)));
            } else {
                staying.extend(&laid.part.places);
            }
        }
        if !found || gone.first().is_none_or(|first| *first) {
            self.take_up(net);
            return false;
        }
        let drawn = self.drawn[net].as_mut().expect("the net is drawn");
        let mut dead = std::mem::take(&mut drawn.finish);
        let mut index = 0;
        drawn.parts.retain(|laid| {
            index += 1;
            if gone[index - 1] {
                dead.extend(laid.ids.0..laid.ids.1);
            }
            !gone[index - 1]
        });
        for id in dead {
            if self.shapes.all[id as usize].net == net as u32 {
                self.shapes.remove(id);
            }
        }
        let all = &self.shapes.all;
        self.owned[net].retain(|id| all[*id as usize].net == net as u32);
        true
    }

    fn lay(&mut self, net: usize, slot: usize, rect: Box) {
        let id = self.shapes.add(slot, rect, net as u32);
        self.owned[net].push(id);
    }
}

/// More pieces of metal than this to close the gaps one shape leaves:
/// the shape may not lie there
const MOST_FILLS: usize = 8;

/// The same for a shape of a way that is being laid, which lies where
/// the search put it whatever its own pieces before it left there
const MOST_FILLS_LAID: usize = 64;

/// A way found for one connection: the places from where it starts to
/// where it ends, and the stubs at its ends
struct Way {
    places: Vec<u32>,
    source: Option<usize>,
    target: usize,
}

const FINISH: u32 = 0xC000_0000;

/// What of its own net a way keeps off, or it would be joined to the
/// net twice and close a ring of wire
#[derive(Clone, Copy, Default)]
struct KeepOff<'a> {
    /// The places of the net's other branches (sorted)
    places: &'a [u32],
    /// The points where the net has two vias on each other already: no
    /// wire of the way runs through one on the layer between them (see
    /// `over_a_stack` in [`Router::search_clear_of`])
    stacks: &'a [(i64, i64)],
}

impl Router<'_> {
    /// The cheapest way for `net` from its tree (or, with none yet,
    /// from one of `sources`) to one of `targets`, through the grid
    /// cells and layers `high` allows (per grid cell the highest grid;
    /// below zero for a cell it may not use)
    fn search(
        &mut self,
        net: u32,
        tree: &[u32],
        sources: &[Stub],
        targets: &[Stub],
        high: &[i8],
        off: KeepOff,
    ) -> Option<Way> {
        // A way onto the target that has cuts of its own (two vias on
        // each other) cannot follow a way that came through a via whose
        // cut lies beside them, and the search keeps one way to a
        // place, the cheapest. Where that left the target without any
        // way, the search is made again with no via of the way there.
        //
        // The same holds for a way onto the target that is two vias on
        // each other when the cheapest way to its place ends under it,
        // on the layer of the pad between the two: followed by the
        // stack it would be joined there a second time and close a
        // ring. Where that left the target without any way, the search
        // is made again with no wire of the way through where those
        // stacks stand, so that it comes to their place from the side
        // or from above.
        let mut ends: Vec<(usize, Box)> = Vec::new();
        let mut rings: Vec<(i64, i64)> = off.stacks.to_vec();
        loop {
            let mut refused: Vec<(usize, Box)> = Vec::new();
            let mut ringed: Vec<(i64, i64)> = Vec::new();
            let way = self.search_clear_of(
                net,
                tree,
                sources,
                targets,
                high,
                KeepOff {
                    places: off.places,
                    stacks: &rings,
                },
                &ends,
                &mut refused,
                &mut ringed,
            );
            if way.is_some() {
                return way;
            }
            refused.sort_unstable();
            refused.dedup();
            refused.retain(|cut| !ends.contains(cut));
            ringed.sort_unstable();
            ringed.dedup();
            ringed.retain(|stack| !rings.contains(stack));
            // The cuts first, by themselves: the stacks only where that
            // found no way either
            if !refused.is_empty() {
                ends.extend(refused);
            } else if !ringed.is_empty() {
                rings.extend(ringed);
            } else {
                return None;
            }
        }
    }

    /// [`Router::search`] with no via of the way where its cut would
    /// lie beside one of `ends`. The cuts of the ways onto the target
    /// that the way found to their place could not be followed by are
    /// added to `refused`, and to `ringed` where the stacks stand that
    /// it could not be followed by.
    #[allow(clippy::too_many_arguments)]
    fn search_clear_of(
        &mut self,
        net: u32,
        tree: &[u32],
        sources: &[Stub],
        targets: &[Stub],
        high: &[i8],
        off: KeepOff,
        ends: &[(usize, Box)],
        refused: &mut Vec<(usize, Box)>,
        ringed: &mut Vec<(i64, i64)>,
    ) -> Option<Way> {
        let KeepOff {
            places: barred,
            stacks,
        } = off;
        // Where the net keeps a layer free of its wires for its gates
        let bars = self.bars[net as usize].clone();
        let kept_free = |layer: usize, rect: Box| {
            bars.iter().any(|(barred, bar)| {
                *barred == layer
                    && rect.0 < bar.2
                    && bar.0 < rect.2
                    && rect.1 < bar.3
                    && bar.1 < rect.3
            })
        };
        self.now += 1;
        let now = self.now;
        let mut best = std::mem::take(&mut self.best);
        let mut from = std::mem::take(&mut self.from);
        let mut stamp = std::mem::take(&mut self.stamp);
        let mut scratch: Vec<u32> = Vec::new();
        let mut heap: BinaryHeap<Reverse<(i64, i64, u32)>> = BinaryHeap::new();

        // How far a place is from the target at least
        let mut bounds: Option<Box> = None;
        let mut target_at: HashMap<u32, Vec<usize>> = HashMap::default();
        for (i, stub) in targets.iter().enumerate() {
            let (x, y) = self.point(stub.place);
            bounds = Some(match bounds {
                None => (x, y, x, y),
                Some(b) => (b.0.min(x), b.1.min(y), b.2.max(x), b.3.max(y)),
            });
            target_at.entry(stub.place).or_default().push(i);
        }
        let bounds = bounds?;
        let ahead = |(x, y): (i64, i64)| {
            (bounds.0 - x).max(x - bounds.2).max(0) + (bounds.1 - y).max(y - bounds.3).max(0)
        };

        {
            let mut seed = |place: u32, cost: i64, origin: u32, this: &Self| {
                let p = place as usize;
                if stamp[p] != now || cost < best[p] {
                    stamp[p] = now;
                    best[p] = cost;
                    from[p] = origin;
                    heap.push(Reverse((cost + ahead(this.point(place)), cost, place)));
                }
            };
            for &place in tree {
                seed(place, 0, FROM_TREE, self);
            }
            if tree.is_empty() {
                for (i, stub) in sources.iter().enumerate() {
                    if let Some(cost) = self.stub_price(stub, net, &mut scratch) {
                        seed(stub.place, cost, FROM_STUB | i as u32, self);
                    }
                }
            }
        }

        let stacked_source = tree.is_empty() && sources.iter().any(|stub| stub.vias.len() == 2);
        let mut finish: Vec<(i64, u32)> = vec![(i64::MAX, 0); targets.len()];
        let mut found: Option<usize> = None;
        let mut popped = 0u64;
        while let Some(Reverse((_, cost, id))) = heap.pop() {
            popped += 1;
            if id >= FINISH {
                found = Some((id - FINISH) as usize);
                break;
            }
            let p = id as usize;
            if stamp[p] != now || best[p] < cost {
                continue;
            }
            // The cuts of the way that led here, as far back as matters:
            // a via laid next must keep its distance from them too
            let behind = self.shapes_behind(id, &from, sources, 8);
            let mut filling: Vec<u32> = Vec::new();
            let mut apart = |this: &Self, slot: usize, rect: Box| {
                this.own_price(slot, rect, net, &behind, &mut filling)
            };
            if let Some(stubs) = target_at.get(&id) {
                for &i in stubs {
                    let shapes = self.stub_shapes(&targets[i]);
                    // Two vias on each other join the way where it
                    // ends, on the layer above their pads between. A
                    // way whose wire on the layer between runs through
                    // where they stand would be joined to them there as
                    // well, and close a ring
                    if let [_, (_, stack)] = targets[i].vias[..] {
                        let slot = self.grids[0].layer;
                        let whole = self.shapes_behind(id, &from, sources, usize::MAX);
                        if whole.iter().any(|&(on, laid)| {
                            on == slot
                                && laid.0 <= stack.0
                                && stack.0 <= laid.2
                                && laid.1 <= stack.1
                                && stack.1 <= laid.3
                        }) {
                            ringed.push(stack);
                            continue;
                        }
                    }
                    let Some(fill) = shapes
                        .iter()
                        .map(|&(slot, rect)| apart(self, slot, rect))
                        .sum::<Option<i64>>()
                    else {
                        refused.extend(shapes.into_iter().filter(|&(slot, rect)| {
                            self.shapes.rules[slot].cut
                                && self.own_gaps(slot, rect, net, &behind).is_none()
                        }));
                        continue;
                    };
                    if let Some(price) = self
                        .stub_price(&targets[i], net, &mut scratch)
                        .map(|price| price + fill)
                    {
                        if cost + price < finish[i].0 {
                            finish[i] = (cost + price, id);
                            heap.push(Reverse((cost + price, cost + price, FINISH + i as u32)));
                        }
                    }
                }
            }
            let (g, t, s) = self.at(id);
            let grid = &self.grids[g];
            let mut moves: Vec<(u32, i64)> = Vec::new();
            // Two vias on each other have a pad between them on the
            // lowest routing layer, where no place of the grid is. A
            // wire of the way through that spot would be joined to the
            // net there a second time and close a ring: through the
            // stack the way itself began with, or one the net has
            let began_on = if g == 0 && stacked_source {
                let mut at = id;
                loop {
                    let origin = from[at as usize];
                    if origin == FROM_TREE {
                        break None;
                    }
                    if origin & FROM_STUB != 0 {
                        break match sources[(origin & !FROM_STUB) as usize].vias[..] {
                            [_, (_, stack)] => Some(stack),
                            _ => None,
                        };
                    }
                    at = origin;
                }
            } else {
                None
            };
            let over_a_stack = |rect: Box| {
                stacks.iter().chain(&began_on).any(|stack| {
                    rect.0 <= stack.0 && stack.0 <= rect.2 && rect.1 <= stack.1 && stack.1 <= rect.3
                })
            };
            // Along the track
            for s2 in [
                s.checked_sub(1),
                (s + 1 < grid.stops.len()).then_some(s + 1),
            ]
            .into_iter()
            .flatten()
            {
                let rect = grid.wire(grid.tracks[t], grid.stops[s], grid.stops[s2]);
                if g == 0 && over_a_stack(rect) {
                    continue;
                }
                if kept_free(grid.layer, rect) {
                    continue;
                }
                let Some(fill) = apart(self, grid.layer, rect) else {
                    continue;
                };
                if let Some(price) = self.price(grid.layer, rect, net, &mut scratch) {
                    let length = (grid.stops[s2] - grid.stops[s]).abs();
                    let beside = self.pads_beside(g, t, rect, net);
                    moves.push((grid.place(t, s2), length * (1 + beside) + price + fill));
                }
            }
            // Across to the next track, on the lowest layer: there the
            // pins are, and a step to the track beside would otherwise
            // take two vias and a piece of the layer above
            // One track only: a longer piece across would lie in the way
            // of every track it crosses
            let came_across = {
                let origin = from[p];
                origin != FROM_TREE && origin & FROM_STUB == 0 && {
                    let (g0, t0, _) = self.at(origin);
                    g0 == g && t0 != t
                }
            };
            if g == 0 && !came_across {
                for t2 in [
                    t.checked_sub(1),
                    (t + 1 < grid.tracks.len()).then_some(t + 1),
                ]
                .into_iter()
                .flatten()
                {
                    let next = grid.place(t2, s);
                    let (slot, rect) = self.piece(id, next);
                    if over_a_stack(rect) || kept_free(slot, rect) {
                        continue;
                    }
                    let Some(fill) = apart(self, slot, rect) else {
                        continue;
                    };
                    if let Some(price) = self.price(slot, rect, net, &mut scratch) {
                        let length = (grid.tracks[t2] - grid.tracks[t]).abs();
                        moves.push((next, length + price + fill));
                    }
                }
            }
            // Through a via, up and down
            let at = grid.point(t, s);
            let mut through = |via: Option<usize>, next: u32| {
                let Some(via) = via else {
                    return;
                };
                if self.via_shapes(via, at).into_iter().any(|(slot, rect)| {
                    ends.iter().any(|&(other, cut)| {
                        other == slot
                            && cut != rect
                            && self.shapes.clash(slot, rect, cut, true).is_some()
                    })
                }) {
                    return;
                }
                let Some(fill) = self
                    .via_shapes(via, at)
                    .into_iter()
                    .filter(|(slot, _)| *slot >= self.lowest)
                    .map(|(slot, rect)| apart(self, slot, rect))
                    .sum::<Option<i64>>()
                else {
                    return;
                };
                if let Some(price) = self.via_price(via, at, net, &mut scratch) {
                    moves.push((next, self.via_cost + price + fill));
                }
            };
            if grid.stop_up[s] != u32::MAX && grid.track_up[t] != u32::MAX {
                through(
                    self.up[g],
                    self.grids[g + 1].place(grid.stop_up[s] as usize, grid.track_up[t] as usize),
                );
            }
            if g > 0 && grid.stop_down[s] != u32::MAX && grid.track_down[t] != u32::MAX {
                through(
                    self.up[g - 1],
                    self.grids[g - 1]
                        .place(grid.stop_down[s] as usize, grid.track_down[t] as usize),
                );
            }
            for (next, step) in moves {
                let n = next as usize;
                let point = self.point(next);
                if (high[self.cell(point)] as i64) < self.at(next).0 as i64 {
                    continue;
                }
                if barred.binary_search(&next).is_ok() {
                    continue;
                }
                let total = cost + step + self.history[n] as i64 * self.pitch;
                if stamp[n] != now || total < best[n] {
                    stamp[n] = now;
                    best[n] = total;
                    from[n] = id;
                    heap.push(Reverse((total + ahead(point), total, next)));
                }
            }
        }

        let way = found.map(|target| {
            let mut places = vec![finish[target].1];
            let source = loop {
                let origin = from[*places.last().expect("a place") as usize];
                if origin == FROM_TREE {
                    break None;
                }
                if origin & FROM_STUB != 0 {
                    break Some((origin & !FROM_STUB) as usize);
                }
                places.push(origin);
            };
            places.reverse();
            Way {
                places,
                source,
                target,
            }
        });
        self.best = best;
        self.from = from;
        self.stamp = stamp;
        self.effort.places += popped;
        way
    }

    /// The metal and cuts of the way that led to a place in a search,
    /// some steps back (slot and rectangle): the wires and vias between
    /// its places and the stub it began with. They are not laid yet,
    /// and what is laid next must be joined to them or keep its
    /// distance as from any metal.
    fn shapes_behind(
        &self,
        place: u32,
        from: &[u32],
        sources: &[Stub],
        steps: usize,
    ) -> Vec<(usize, Box)> {
        let mut shapes = Vec::new();
        let mut at = place;
        for _ in 0..steps {
            let origin = from[at as usize];
            if origin == FROM_TREE {
                break;
            }
            if origin & FROM_STUB != 0 {
                shapes.extend(self.stub_shapes(&sources[(origin & !FROM_STUB) as usize]));
                break;
            }
            let (ga, gb) = (self.at(origin).0, self.at(at).0);
            if ga == gb {
                shapes.push(self.piece(origin, at));
            } else if let Some(via) = self.up[ga.min(gb)] {
                shapes.extend(self.via_shapes(via, self.point(at)));
            }
            at = origin;
        }
        shapes
    }

    /// What a shape of a net needs to lie where it would beside the
    /// net's own metal and cuts (what is laid already, and `behind`,
    /// the way being searched that leads to it): `None` when it may
    /// not lie there, else the pieces of metal that close the gaps it
    /// would leave open to the net's metal across from it. A gap too
    /// narrow for the layer's rule is filled, as the rule asks of any
    /// one shape; only across a corner there is nothing to fill that
    /// would join the two.
    fn own_gaps(
        &self,
        slot: usize,
        rect: Box,
        net: u32,
        behind: &[(usize, Box)],
    ) -> Option<Vec<Box>> {
        self.gaps_closed(slot, rect, net, behind, MOST_FILLS)
    }

    /// [`Router::own_gaps`] with at most `most` pieces to close the gaps
    fn gaps_closed(
        &self,
        slot: usize,
        rect: Box,
        net: u32,
        behind: &[(usize, Box)],
        most: usize,
    ) -> Option<Vec<Box>> {
        let mut own: Vec<Box> = behind
            .iter()
            .filter(|(other, _)| *other == slot)
            .map(|(_, shape)| *shape)
            .collect();
        if self.shapes.rules[slot].cut {
            // Laid cuts are measured where shapes are priced
            return own
                .iter()
                .all(|cut| self.shapes.clash(slot, rect, *cut, true).is_none())
                .then(Vec::new);
        }
        let r = 2 * self.shapes.rules[slot].reach;
        own.extend(self.shapes.metal_of(
            slot,
            (rect.0 - r, rect.1 - r, rect.2 + r, rect.3 + r),
            net,
        ));
        // The metal that closes a gap can leave one itself
        let mut fills: Vec<Box> = Vec::new();
        let mut open = vec![rect];
        while let Some(shape) = open.pop() {
            own.push(shape);
            for at in 0..own.len() - 1 {
                let other = own[at];
                if !self.shapes.open_between(slot, shape, other, &own) {
                    continue;
                }
                // Where the two face each other over less than the
                // layer's least width, the space between is too narrow
                // a piece of metal by itself: like two that lie corner
                // to corner, they are joined by a bar
                // (and so are two that touch over less than that)
                let (dx, dy) = gaps(shape, other);
                let facing = if dx > 0 { -dy } else { -dx };
                let least = self.design.to_dbu(self.lef.layers[slot].width);
                let fill = if (dx > 0 && dy > 0) || (dx <= 0 && dy <= 0) || facing < least {
                    self.bar(slot, shape, other)
                } else {
                    between(shape, other)
                };
                // The same piece closes the gap to every copy of a
                // shape (a pad two vias share): it is one piece, laid
                // once. (One that is among the net's metal already
                // and left the gap open is no such copy.)
                if open.contains(&fill) {
                    continue;
                }
                if fills.len() == most {
                    return None;
                }
                fills.push(fill);
                open.push(fill);
            }
        }
        Some(fills)
    }

    /// The metal that joins two shapes lying corner to corner: a bar
    /// through the corner's gap as wide as the layer's least width,
    /// reaching into both, as long as the two together. Of the bar
    /// across and the bar along, the smaller.
    fn bar(&self, slot: usize, a: Box, b: Box) -> Box {
        let least = self.design.to_dbu(self.lef.layers[slot].width);
        let (x0, y0, x1, y1) = between(a, b);
        let widened = |lo: i64, hi: i64| {
            let more = (least - (hi - lo)).max(0);
            let half = (more / 2 + self.grain - 1) / self.grain * self.grain;
            (lo - half, hi + half)
        };
        let (wx0, wx1) = widened(x0, x1);
        let (wy0, wy1) = widened(y0, y1);
        let upright = (wx0, a.1.min(b.1), wx1, a.3.max(b.3));
        let level = (a.0.min(b.0), wy0, a.2.max(b.2), wy1);
        let area = |r: Box| (r.2 - r.0) * (r.3 - r.1);
        if area(upright) <= area(level) {
            upright
        } else {
            level
        }
    }

    /// What a shape costs a net beside its own metal: the price of the
    /// metal that closes the gaps it would leave
    fn own_price(
        &self,
        slot: usize,
        rect: Box,
        net: u32,
        behind: &[(usize, Box)],
        scratch: &mut Vec<u32>,
    ) -> Option<i64> {
        let mut total = 0;
        for fill in self.own_gaps(slot, rect, net, behind)? {
            total += self.price(slot, fill, net, scratch)?;
        }
        Some(total)
    }

    /// Lay a shape of a net with the metal that closes the gaps it
    /// leaves to the net's own, noting the nets they are too near to
    fn lay_joined(
        &mut self,
        net: usize,
        slot: usize,
        rect: Box,
        wiring: &mut NetWiring,
        victims: &mut Vec<u32>,
    ) {
        if slot < self.lef.layers.len() {
            // The search took this shape for one that few pieces join
            // to the net's metal, as that lay then. What the way laid
            // since (its own pieces before this one, and theirs) can
            // ask more of it: it is laid all the same, and joined
            // with as many pieces as that takes
            let fills = self
                .gaps_closed(slot, rect, net as u32, &[], MOST_FILLS_LAID)
                .unwrap_or_default();
            // A piece that lies wholly inside another of them adds
            // nothing: the larger closes its gap from edge to edge too
            let within = |a: &Box, b: &Box| b.0 <= a.0 && b.1 <= a.1 && a.2 <= b.2 && a.3 <= b.3;
            for (at, fill) in fills.iter().enumerate() {
                if fills
                    .iter()
                    .enumerate()
                    .any(|(other, larger)| other != at && fill != larger && within(fill, larger))
                {
                    continue;
                }
                self.lay_noting(net, slot, *fill, victims);
                wiring.patches.push((slot, *fill));
            }
        }
        self.lay_noting(net, slot, rect, victims);
    }

    /// Lay a shape of a net, noting the nets it is too near to
    fn lay_noting(&mut self, net: usize, slot: usize, rect: Box, victims: &mut Vec<u32>) {
        let mut hit = std::mem::take(&mut self.hit);
        let _ = self
            .shapes
            .probe_shapes(slot, rect, net as u32, victims, Some(&mut hit));
        self.hit = hit;
        victims.retain(|other| *other != net as u32);
        self.lay(net, slot, rect);
    }

    fn lay_stub(
        &mut self,
        net: usize,
        pin: usize,
        stub: &Stub,
        wiring: &mut NetWiring,
        victims: &mut Vec<u32>,
    ) {
        let met = match stub.vias.first() {
            Some(&(via, at)) => (self.vias[via].slots[0], at),
            None => (
                self.grids[self.at(stub.place).0].layer,
                self.point(stub.place),
            ),
        };
        wiring.pins.push(PinAt {
            pin,
            layer: met.0,
            at: met.1,
        });
        for (slot, rect) in self.stub_shapes(stub) {
            self.lay_joined(net, slot, rect, wiring, victims);
        }
        for &(via, at) in &stub.vias {
            wiring.add_via(ViaAt { via, at });
        }
        wiring.patches.extend(stub.pad);
        if let Some((g, from, to)) = stub.wire {
            if from != to {
                wiring.add_segment(Segment {
                    layer: self.grids[g].layer,
                    from,
                    to,
                });
            }
        }
    }

    /// Route one net. `Some` with its wires and the nets they crowd, or
    /// `None` when a pin cannot be reached or no way is left.
    /// With `wide` the net may use the whole chip and every layer, not
    /// only what is near its global route.
    /// Before that each of its pins is searched for near the pin, as
    /// `first` says.
    fn route_net(
        &mut self,
        net: usize,
        routed: &Routed,
        wide: bool,
        first: Near,
    ) -> Option<(NetWiring, Vec<u32>, bool)> {
        // The ways held for its pins were held for now: its own wires
        // are measured against its own metal, and nothing of it may lie
        // where no wire of it ends
        self.release(net, None);
        let pins = &self.design.nets[net].pins;
        let reach = self.reach[net];
        // A diode is to be met on the lowest layer: by any via whose cut
        // stands on its pin
        let diodes = self.diodes[net].clone();
        let stubs: Vec<Vec<Stub>> = pins
            .iter()
            .enumerate()
            .map(|(k, pin)| {
                self.access_with(pin, reach || diodes.iter().any(|(diode, _)| *diode == k))
            })
            .collect();
        if let Some(k) = stubs.iter().position(|s| s.is_empty()) {
            log::debug!(
                "net {}: no way onto its pin {k} (pads that reach beyond the pin: {reach})",
                self.design.nets[net].name
            );
            return None;
        }
        // The grid cells the net may use, and how high in each: the
        // layers its global route is on there, the layer its way onto a
        // pin ends on, and the second routing layer at least, which
        // every way between two tracks of the first needs. The cells
        // beside them may be used as high as they are.
        let cells = self.columns * self.rows;
        let highest = (self.grids.len() - 1) as i8;
        let mut high: Vec<i8> = vec![-1; cells];
        {
            let mut raise = |cell: usize, grid: usize| {
                high[cell] = high[cell].max((grid.max(1) as i8).min(highest));
            };
            if let Some(route) = routed.nets.get(net).and_then(|r| r.as_ref()) {
                for &(a, b) in &route.steps {
                    for (layer, column, row) in [a, b] {
                        raise(
                            row * self.columns + column,
                            layer.saturating_sub(self.lowest),
                        );
                    }
                }
            }
            for stub in stubs.iter().flatten() {
                raise(self.cell(self.point(stub.place)), self.at(stub.place).0);
            }
            for _ in 0..self.options.margin {
                let before = high.clone();
                for row in 0..self.rows {
                    for column in 0..self.columns {
                        let here = before[row * self.columns + column];
                        if here < 0 {
                            continue;
                        }
                        for (dc, dr) in [
                            (-1i64, 0i64),
                            (1, 0),
                            (0, -1),
                            (0, 1),
                            (-1, -1),
                            (1, 1),
                            (-1, 1),
                            (1, -1),
                        ] {
                            let (c, r) = (column as i64 + dc, row as i64 + dr);
                            if c >= 0
                                && r >= 0
                                && (c as usize) < self.columns
                                && (r as usize) < self.rows
                            {
                                let beside = &mut high[r as usize * self.columns + c as usize];
                                *beside = (*beside).max(here);
                            }
                        }
                    }
                }
            }
        }

        // A stretch of a layer kept free of the net's wires has to be
        // crossed on another layer that runs the same way: the second
        // above. The plan reaches that high where the stretch lies and
        // one cell round it, where the wire goes up and comes down.
        for &(layer, bar) in &self.bars[net] {
            let Some(g) = self.grids.iter().position(|grid| grid.layer == layer) else {
                continue;
            };
            let over = ((g + 2).min(self.grids.len() - 1)) as i8;
            for row in 0..self.rows {
                for column in 0..self.columns {
                    let x = self.origin.0 + column as i64 * self.side;
                    let y = self.origin.1 + row as i64 * self.side;
                    let near = x - self.side < bar.2
                        && bar.0 < x + 2 * self.side
                        && y - self.side < bar.3
                        && bar.1 < y + 2 * self.side;
                    let cell = &mut high[row * self.columns + column];
                    if near && *cell >= 0 {
                        *cell = (*cell).max(over);
                    }
                }
            }
        }

        // That is the net's plan; with `wide` it may go beyond it
        let plan = high;
        let high = if wide {
            vec![highest; cells]
        } else {
            plan.clone()
        };
        // Round the net: `None` where that is the whole chip
        let around: Option<Vec<i8>> = wide
            .then(|| {
                let (mut c0, mut r0, mut c1, mut r1) = (usize::MAX, usize::MAX, 0, 0);
                for stub in stubs.iter().flatten() {
                    let cell = self.cell(self.point(stub.place));
                    let (column, row) = (cell % self.columns, cell / self.columns);
                    (c0, r0) = (c0.min(column), r0.min(row));
                    (c1, r1) = (c1.max(column), r1.max(row));
                }
                let (c0, r0) = (c0.saturating_sub(AROUND), r0.saturating_sub(AROUND));
                let (c1, r1) = (c1 + AROUND, r1 + AROUND);
                if c0 == 0 && r0 == 0 && c1 + 1 >= self.columns && r1 + 1 >= self.rows {
                    return None;
                }
                Some(
                    (0..cells)
                        .map(|cell| {
                            let (column, row) = (cell % self.columns, cell / self.columns);
                            if (c0..=c1).contains(&column) && (r0..=r1).contains(&row) {
                                highest
                            } else {
                                -1
                            }
                        })
                        .collect(),
                )
            })
            .flatten();

        // The net's global route is a tree from its driver, and the
        // wire is drawn as that tree: the pins are joined going outward
        // from the driver, each through the grid cells its global route
        // leads through from the driver to it, to what is drawn there.
        // Joined to whatever of the net lies nearest, a pin beside its
        // driver could hang on a branch that left the driver the other
        // way and came round, behind all the wire of that branch.
        let driver = driver_of(self.design, self.lef, &self.design.nets[net]).unwrap_or(0);
        let route = routed.nets.get(net).and_then(|r| r.as_ref());
        let mut depth: Vec<usize> = vec![0; pins.len()];
        let mut through: Vec<Vec<usize>> = vec![Vec::new(); pins.len()];
        if let Some(route) = route.filter(|route| route.ends.len() == pins.len()) {
            let mut beside: HashMap<Place, Vec<Place>> = HashMap::default();
            for &(a, b) in &route.steps {
                beside.entry(a).or_default().push(b);
                beside.entry(b).or_default().push(a);
            }
            let root = route.ends[driver].1;
            let mut back: HashMap<Place, (Place, usize)> = HashMap::default();
            back.insert(root, (root, 0));
            let mut queue = VecDeque::from([root]);
            while let Some(place) = queue.pop_front() {
                let steps = back[&place].1;
                for &next in beside.get(&place).into_iter().flatten() {
                    if let Entry::Vacant(entry) = back.entry(next) {
                        entry.insert((place, steps + 1));
                        queue.push_back(next);
                    }
                }
            }
            for (k, (_, end)) in route.ends.iter().enumerate() {
                let Some(&(_, steps)) = back.get(end) else {
                    continue;
                };
                depth[k] = steps;
                let mut place = *end;
                loop {
                    through[k].push(place.2 * self.columns + place.1);
                    if place == root {
                        break;
                    }
                    place = back[&place].0;
                }
                through[k].dedup();
            }
        }
        let middle: Vec<(i64, i64)> = stubs.iter().map(|s| self.point(s[0].place)).collect();
        let far = |k: usize| {
            (middle[k].0 - middle[driver].0).abs() + (middle[k].1 - middle[driver].1).abs()
        };
        let mut order: Vec<usize> = (0..pins.len()).filter(|&k| k != driver).collect();
        order.sort_by_key(|&k| (depth[k], far(k), k));
        // A diode is joined right after its gate, and to the gate's wire
        let beside: Vec<(usize, usize)> = diodes
            .iter()
            .copied()
            .filter(|(_, gate)| *gate != driver)
            .collect();
        if !beside.is_empty() {
            let gates = std::mem::take(&mut order);
            for k in gates {
                if beside.iter().any(|(diode, _)| *diode == k) {
                    continue;
                }
                order.push(k);
                order.extend(
                    beside
                        .iter()
                        .filter(|(_, gate)| *gate == k)
                        .map(|(diode, _)| *diode),
                );
            }
        }

        // What is drawn of the net already stays: the parts that were
        // not taken up. The pins of the others are joined to them.
        let Drawn { mut parts, finish } = self.drawn[net].take().unwrap_or_default();
        debug_assert!(finish.is_empty(), "a net taken up in part has no finish");
        let mut tree: Vec<u32> = Vec::new();
        let mut joined = vec![false; pins.len()];
        // Where the net has two vias on each other
        let mut stacks: Vec<(i64, i64)> = Vec::new();
        for laid in &parts {
            tree.extend(&laid.part.places);
            joined[laid.part.pin] = true;
            stacks.extend(&laid.part.stacks);
        }
        let mut victims: Vec<u32> = Vec::new();
        self.hit.clear();
        for &k in order.iter().filter(|&&k| !joined[k]) {
            let begun = self.shapes.all.len() as u32;
            let mut wiring = NetWiring::default();
            // The pin's own cells: those of its global route back to the
            // driver and of the ways onto the two pins, with the cells
            // beside them to move in. What is drawn of the net in the
            // cells beside may belong to another branch, so the way
            // starts from what is drawn in the cells themselves.
            let mut way = None;
            // A diode: from the wire that ends on its gate, as far back
            // from the gate as that keeps to the lowest layer, by a way
            // on that layer alone; where there is none, the same with
            // the layer above
            let gate = beside
                .iter()
                .find(|(diode, _)| *diode == k)
                .and_then(|(_, gate)| parts.iter().find(|laid| laid.part.pin == *gate));
            if let Some(gate) = gate {
                for cap in 0..=1i8 {
                    let from: Vec<u32> = gate
                        .part
                        .places
                        .iter()
                        .rev()
                        .take_while(|&&place| self.at(place).0 as i8 <= cap)
                        .copied()
                        .collect();
                    if from.is_empty() {
                        continue;
                    }
                    let mut other: Vec<u32> = tree
                        .iter()
                        .copied()
                        .filter(|place| !from.contains(place))
                        .collect();
                    other.sort_unstable();
                    other.dedup();
                    // Near the two only: the grid cells of the gate's
                    // end of its wire and of the ways onto the diode,
                    // those between them and one more all round. A
                    // diode further off than that is no relief worth a
                    // search of the whole net's ground
                    let (mut c0, mut r0, mut c1, mut r1) = (usize::MAX, usize::MAX, 0, 0);
                    for place in from
                        .first()
                        .copied()
                        .into_iter()
                        .chain(stubs[k].iter().map(|stub| stub.place))
                    {
                        let cell = self.cell(self.point(place));
                        let (column, row) = (cell % self.columns, cell / self.columns);
                        (c0, r0) = (c0.min(column), r0.min(row));
                        (c1, r1) = (c1.max(column), r1.max(row));
                    }
                    let low: Vec<i8> = high
                        .iter()
                        .enumerate()
                        .map(|(cell, &high)| {
                            let (column, row) = (cell % self.columns, cell / self.columns);
                            let near = column + 1 >= c0
                                && column <= c1 + 1
                                && row + 1 >= r0
                                && row <= r1 + 1;
                            if near {
                                high.min(cap)
                            } else {
                                -1
                            }
                        })
                        .collect();
                    way = self.search(
                        net as u32,
                        &from,
                        &stubs[driver],
                        &stubs[k],
                        &low,
                        KeepOff {
                            places: &other,
                            stacks: &stacks,
                        },
                    );
                    if way.is_some() {
                        break;
                    }
                }
            }
            // A net that may go anywhere does so pin by pin, and near
            // the pin first. One that found no way in its plan
            // ([`Near::InPlan`]): each pin that has a way within its own
            // cells of the plan takes it. One taken up too often to
            // keep to its plan: each pin is searched for in its own
            // cells on every layer. Only the pins left without are
            // searched for over the whole chip, from all the net has
            // drawn. (All of a clock net's hundred pins searched for
            // so took minutes, each time the net was routed again.)
            if way.is_none() && first != Near::Nowhere && !through[k].is_empty() {
                let mut own = vec![false; cells];
                for &cell in &through[k] {
                    own[cell] = true;
                }
                for stub in stubs[driver].iter().chain(&stubs[k]) {
                    own[self.cell(self.point(stub.place))] = true;
                }
                let mut near = own.clone();
                for _ in 0..self.options.margin {
                    let before = near.clone();
                    for row in 0..self.rows {
                        for column in 0..self.columns {
                            if !before[row * self.columns + column] {
                                continue;
                            }
                            for r in row.saturating_sub(1)..(row + 2).min(self.rows) {
                                for c in column.saturating_sub(1)..(column + 2).min(self.columns) {
                                    near[r * self.columns + c] = true;
                                }
                            }
                        }
                    }
                }
                let within: Vec<i8> = plan
                    .iter()
                    .zip(&near)
                    .map(|(&planned, &beside)| match beside {
                        true if first == Near::OnEveryLayer => highest,
                        true => planned,
                        false => -1,
                    })
                    .collect();
                let (from, mut other): (Vec<u32>, Vec<u32>) = tree
                    .iter()
                    .copied()
                    .partition(|&place| own[self.cell(self.point(place))]);
                // The way begins on what it starts from and meets
                // nothing else of the net: through a place of another
                // branch it would close a ring of wire with it
                other.sort_unstable();
                other.dedup();
                if tree.is_empty() || !from.is_empty() {
                    self.effort.near += 1;
                    way = self.search(
                        net as u32,
                        &from,
                        &stubs[driver],
                        &stubs[k],
                        &within,
                        KeepOff {
                            places: &other,
                            stacks: &stacks,
                        },
                    );
                }
            }
            if way.is_none() {
                let from_here = std::time::Instant::now();
                let places = self.effort.places;
                // Anywhere is first anywhere round the net: the cells
                // its pins lie in, those between them and some more
                // all round ([`AROUND`]). A net that keeps a stretch of
                // a layer free for a gate has to find its way there:
                // the stretch is not worth a search of the whole chip,
                // which on a large one takes a minute to find nothing.
                // Any other net with no way there is searched for over
                // all of it.
                let ground = match &around {
                    Some(around) if wide && first != Near::Nowhere => around,
                    _ => &high,
                };
                way = self.search(
                    net as u32,
                    &tree,
                    &stubs[driver],
                    &stubs[k],
                    ground,
                    KeepOff {
                        places: &[],
                        stacks: &stacks,
                    },
                );
                if way.is_none()
                    && wide
                    && first != Near::Nowhere
                    && around.is_some()
                    && self.bars[net].is_empty()
                {
                    way = self.search(
                        net as u32,
                        &tree,
                        &stubs[driver],
                        &stubs[k],
                        &high,
                        KeepOff {
                            places: &[],
                            stacks: &stacks,
                        },
                    );
                }
                if wide {
                    self.effort.wide += 1;
                    self.effort.wide_places += self.effort.places - places;
                    self.effort.wide_time += from_here.elapsed();
                    self.effort.wide_failed += usize::from(way.is_none());
                } else {
                    self.effort.planned += 1;
                }
            }
            let Some(way) = way else {
                log::debug!(
                    "net {}: no way to its pin {k} from {} places drawn and {} ways onto its \
                     driver, over {} ways onto the pin (anywhere: {wide}, {} stretches of a layer \
                     kept free)",
                    self.design.nets[net].name,
                    tree.len(),
                    stubs[driver].len(),
                    stubs[k].len(),
                    self.bars[net].len()
                );
                self.take_up(net);
                return None;
            };
            if let Some(source) = way.source {
                self.lay_stub(
                    net,
                    driver,
                    &stubs[driver][source],
                    &mut wiring,
                    &mut victims,
                );
            }
            // The way itself: wires along tracks, vias between layers
            let mut run: Option<(usize, u32, u32)> = None;
            let close = |run: &mut Option<(usize, u32, u32)>,
                         this: &mut Self,
                         wiring: &mut NetWiring,
                         victims: &mut Vec<u32>| {
                if let Some((g, a, b)) = run.take() {
                    if a != b {
                        let (from, to) = (this.point(a), this.point(b));
                        let (slot, rect) = this.piece(a, b);
                        debug_assert_eq!(this.grids[g].layer, slot);
                        this.lay_joined(net, slot, rect, wiring, victims);
                        wiring.add_segment(Segment {
                            layer: slot,
                            from,
                            to,
                        });
                    }
                }
            };
            for pair in way.places.windows(2) {
                let (a, b) = (pair[0], pair[1]);
                let (ga, ta, _) = self.at(a);
                let (gb, tb, _) = self.at(b);
                let before = victims.len();
                if ga == gb {
                    let (slot, rect) = self.piece(a, b);
                    let _ = self.shapes.probe(slot, rect, net as u32, &mut victims);
                    victims.retain(|other| *other != net as u32);
                    // A run goes on while it keeps its way: along the
                    // track or across the tracks
                    let along = ta == tb;
                    match run {
                        Some((g, start, end))
                            if g == ga && (self.at(start).1 == self.at(end).1) == along =>
                        {
                            run = Some((g, start, b));
                        }
                        _ => {
                            close(&mut run, self, &mut wiring, &mut victims);
                            run = Some((ga, a, b));
                        }
                    }
                } else {
                    close(&mut run, self, &mut wiring, &mut victims);
                    let via = self.up[ga.min(gb)].expect("a via between the layers");
                    let at = self.point(a);
                    for (slot, rect) in self.via_shapes(via, at) {
                        self.lay_joined(net, slot, rect, &mut wiring, &mut victims);
                    }
                    wiring.add_via(ViaAt { via, at });
                }
                if victims.len() > before {
                    let h = &mut self.history[b as usize];
                    *h = h.saturating_add(1);
                }
            }
            close(&mut run, self, &mut wiring, &mut victims);
            self.lay_stub(net, k, &stubs[k][way.target], &mut wiring, &mut victims);
            let outside = way.places.iter().any(|&place| {
                (plan[self.cell(self.point(place))] as i64) < self.at(place).0 as i64
            });
            tree.extend(&way.places);
            let own: Vec<(i64, i64)> = way
                .source
                .map(|source| &stubs[driver][source])
                .into_iter()
                .chain([&stubs[k][way.target]])
                .filter_map(|stub| match stub.vias[..] {
                    [_, (_, stack)] => Some(stack),
                    _ => None,
                })
                .collect();
            stacks.extend(&own);
            parts.push(Laid {
                part: Part {
                    pin: k,
                    wiring,
                    places: way.places,
                    first: way.source.is_some(),
                    outside,
                    stacks: own,
                },
                ids: (begun, self.shapes.all.len() as u32),
            });
        }
        let wiring = flat(parts.iter().map(|laid| &laid.part));
        let outside = parts.iter().any(|laid| laid.part.outside);
        self.drawn[net] = Some(Drawn {
            parts,
            finish: Vec::new(),
        });
        Some((wiring, victims, outside))
    }
}

/// Sets of things joined together
struct Joined(Vec<usize>);

impl Joined {
    fn new(count: usize) -> Self {
        Joined((0..count).collect())
    }

    fn find(&mut self, mut a: usize) -> usize {
        while self.0[a] != a {
            self.0[a] = self.0[self.0[a]];
            a = self.0[a];
        }
        a
    }

    fn join(&mut self, a: usize, b: usize) {
        let (a, b) = (self.find(a), self.find(b));
        self.0[a] = b;
    }
}

/// The area rectangles cover together
fn area_of(rects: &[Box]) -> i64 {
    let mut xs: Vec<i64> = rects.iter().flat_map(|r| [r.0, r.2]).collect();
    xs.sort_unstable();
    xs.dedup();
    let mut area = 0;
    for pair in xs.windows(2) {
        let mut spans: Vec<(i64, i64)> = rects
            .iter()
            .filter(|r| r.0 <= pair[0] && r.2 >= pair[1])
            .map(|r| (r.1, r.3))
            .collect();
        spans.sort_unstable();
        let mut covered = 0;
        let mut end = i64::MIN;
        for (lo, hi) in spans {
            if hi > end {
                covered += hi - lo.max(end);
                end = hi;
            }
        }
        area += covered * (pair[1] - pair[0]);
    }
    area
}

/// Whether two rectangles share more than a corner
fn joined(a: Box, b: Box) -> bool {
    let (dx, dy) = gaps(a, b);
    dx <= 0 && dy <= 0 && (dx < 0 || dy < 0)
}

/// The spaces that the metal of rectangles encloses on all sides: each
/// as rectangles that cover it exactly, without overlap
fn holes_of(rects: &[Box]) -> Vec<Vec<Box>> {
    // Only metal in one piece can enclose anything
    let mut order: Vec<usize> = (0..rects.len()).collect();
    order.sort_by_key(|&i| rects[i]);
    let mut sets = Joined::new(rects.len());
    for (at, &a) in order.iter().enumerate() {
        for &b in &order[at + 1..] {
            if rects[b].0 > rects[a].2 {
                break;
            }
            if joined(rects[a], rects[b]) {
                sets.join(a, b);
            }
        }
    }
    let mut pieces: HashMap<usize, Vec<Box>> = HashMap::default();
    for &i in &order {
        pieces.entry(sets.find(i)).or_default().push(rects[i]);
    }
    let mut pieces: Vec<Vec<Box>> = pieces.into_values().filter(|p| p.len() >= 4).collect();
    pieces.sort();
    let mut holes = Vec::new();
    for piece in pieces {
        // The plane cut at every edge of the piece, with a ring of
        // cells around it that is outside for certain
        let mut xs: Vec<i64> = piece.iter().flat_map(|r| [r.0, r.2]).collect();
        let mut ys: Vec<i64> = piece.iter().flat_map(|r| [r.1, r.3]).collect();
        for cuts in [&mut xs, &mut ys] {
            cuts.sort_unstable();
            cuts.dedup();
            cuts.insert(0, cuts[0] - 1);
            cuts.push(cuts[cuts.len() - 1] + 1);
        }
        let (wide, tall) = (xs.len() - 1, ys.len() - 1);
        let mut filled = vec![false; wide * tall];
        for rect in &piece {
            let (c0, c1) = (
                xs.partition_point(|x| *x < rect.0),
                xs.partition_point(|x| *x < rect.2),
            );
            let (r0, r1) = (
                ys.partition_point(|y| *y < rect.1),
                ys.partition_point(|y| *y < rect.3),
            );
            for row in r0..r1 {
                filled[row * wide + c0..row * wide + c1].fill(true);
            }
        }
        // What can be reached from the ring is outside; the rest that
        // is not metal is enclosed
        let spread = |start: usize, filled: &mut Vec<bool>| -> Vec<usize> {
            let mut reached = vec![start];
            filled[start] = true;
            let mut next = 0;
            while next < reached.len() {
                let cell = reached[next];
                next += 1;
                let (row, column) = (cell / wide, cell % wide);
                let mut step = |cell: usize| {
                    if !filled[cell] {
                        filled[cell] = true;
                        reached.push(cell);
                    }
                };
                if column > 0 {
                    step(cell - 1);
                }
                if column + 1 < wide {
                    step(cell + 1);
                }
                if row > 0 {
                    step(cell - wide);
                }
                if row + 1 < tall {
                    step(cell + wide);
                }
            }
            reached
        };
        spread(0, &mut filled);
        for start in 0..wide * tall {
            if filled[start] {
                continue;
            }
            let mut cells = spread(start, &mut filled);
            cells.sort_unstable();
            // Cells side by side in a row make one rectangle
            let mut hole: Vec<Box> = Vec::new();
            for cell in cells {
                let (row, column) = (cell / wide, cell % wide);
                let rect = (xs[column], ys[row], xs[column + 1], ys[row + 1]);
                match hole.last_mut() {
                    Some(last) if last.1 == rect.1 && last.2 == rect.0 => last.2 = rect.2,
                    _ => hole.push(rect),
                }
            }
            holes.push(hole);
        }
    }
    holes
}

/// The rectangle around rectangles
fn around(rects: &[Box]) -> Box {
    rects.iter().fold(rects[0], |a, b| {
        (a.0.min(b.0), a.1.min(b.1), a.2.max(b.2), a.3.max(b.3))
    })
}

impl Router<'_> {
    /// A net's metal on a layer: what is laid for it and its pins'
    fn metal_on(&self, net: usize, slot: usize, fixed: &[u32]) -> Vec<Box> {
        self.owned[net]
            .iter()
            .chain(fixed)
            .map(|id| &self.shapes.all[*id as usize])
            .filter(|shape| shape.slot as usize == slot && shape.net == net as u32)
            .map(|shape| shape.rect)
            .collect()
    }

    /// The smallest space a layer lets one shape enclose, in database
    /// units squared
    fn least_hole(&self, slot: usize) -> Option<i64> {
        let dbu = self.design.dbu as f64;
        self.lef.layers[slot]
            .min_enclosed_area
            .map(|area| (area * dbu * dbu).ceil() as i64)
    }

    /// Fill the spaces a net's metal encloses that are smaller than
    /// their layer allows: a wire that steps to the next track and back
    /// between two vias' pads leaves one. What cannot be filled is
    /// reported.
    fn close_holes(
        &mut self,
        net: usize,
        fixed: &[u32],
        wiring: &mut NetWiring,
        violations: &mut Vec<Violation>,
    ) {
        for grid in 0..self.grids.len() {
            let slot = self.grids[grid].layer;
            let Some(least) = self.least_hole(slot) else {
                continue;
            };
            for hole in holes_of(&self.metal_on(net, slot, fixed)) {
                if hole.iter().map(|r| (r.2 - r.0) * (r.3 - r.1)).sum::<i64>() >= least {
                    continue;
                }
                // One rectangle over all of it if that is in nobody's
                // way: where the space has a corner, that covers metal
                // of the net or more of the space around it
                let mut scratch = Vec::new();
                let whole = vec![around(&hole)];
                let fills = [&whole, &hole].into_iter().find(|fills| {
                    fills.iter().all(|rect| {
                        scratch.clear();
                        self.shapes
                            .probe(slot, *rect, net as u32, &mut scratch)
                            .is_ok()
                            && scratch.is_empty()
                    })
                });
                match fills {
                    Some(fills) => {
                        for &rect in fills {
                            // What fills the space lies against the
                            // metal around it, and across a slot from
                            // metal beyond: each slot gets one piece
                            let joins = self
                                .own_gaps(slot, rect, net as u32, &[])
                                .unwrap_or_default();
                            for join in joins {
                                scratch.clear();
                                if self
                                    .shapes
                                    .probe(slot, join, net as u32, &mut scratch)
                                    .is_ok()
                                    && scratch.is_empty()
                                {
                                    self.lay(net, slot, join);
                                    wiring.patches.push((slot, join));
                                }
                            }
                            self.lay(net, slot, rect);
                            wiring.patches.push((slot, rect));
                        }
                    }
                    None => violations.push(Violation {
                        kind: ViolationKind::Hole,
                        layer: self.lef.layers[slot].name.clone(),
                        at: whole[0],
                        nets: vec![self.design.nets[net].name.clone()],
                    }),
                }
            }
        }
    }

    /// Lengthen the shapes of a net that stand alone and are smaller
    /// than their layer allows; what cannot be lengthened is reported
    fn fill_out(
        &mut self,
        net: usize,
        fixed: &[u32],
        wiring: &mut NetWiring,
        violations: &mut Vec<Violation>,
    ) {
        let dbu = self.design.dbu as f64;
        for grid in 0..self.grids.len() {
            let slot = self.grids[grid].layer;
            let layer = &self.lef.layers[slot];
            let Some(least) = layer.min_area.map(|a| (a * dbu * dbu).ceil() as i64) else {
                continue;
            };
            let horizontal = self.grids[grid].horizontal;
            let on_slot = |ids: &[u32], shapes: &Shapes| -> Vec<Box> {
                ids.iter()
                    .map(|id| &shapes.all[*id as usize])
                    .filter(|shape| shape.slot as usize == slot && shape.net == net as u32)
                    .map(|shape| shape.rect)
                    .collect()
            };
            let own = on_slot(&self.owned[net], &self.shapes);
            let pins = on_slot(fixed, &self.shapes);
            let all: Vec<Box> = own.iter().chain(&pins).copied().collect();
            let mut sets = Joined::new(all.len());
            for a in 0..all.len() {
                for b in a + 1..all.len() {
                    if joined(all[a], all[b]) {
                        sets.join(a, b);
                    }
                }
            }
            let mut islands: HashMap<usize, Vec<usize>> = HashMap::default();
            for i in 0..all.len() {
                islands.entry(sets.find(i)).or_default().push(i);
            }
            let mut islands: Vec<Vec<usize>> = islands.into_values().collect();
            islands.sort();
            for island in islands {
                // A pin's own metal is the library's
                if island.iter().any(|i| *i >= own.len()) {
                    continue;
                }
                let rects: Vec<Box> = island.iter().map(|i| all[*i]).collect();
                if area_of(&rects) >= least {
                    continue;
                }
                // The largest piece, made long enough by itself
                let seed = *rects
                    .iter()
                    .max_by_key(|r| ((r.2 - r.0) * (r.3 - r.1), std::cmp::Reverse(**r)))
                    .expect("an island has a shape");
                let (lo, hi, across) = if horizontal {
                    (seed.0, seed.2, seed.3 - seed.1)
                } else {
                    (seed.1, seed.3, seed.2 - seed.0)
                };
                let grain = self.grain;
                let up = |value: i64| (value + grain - 1) / grain * grain;
                // In the middle, to one side, to the other, and then
                // every split between, the evenest first: where metal
                // lies near on both sides only one of them may have room
                let splits = |more: i64| -> Vec<(i64, i64)> {
                    let half = up(more / 2).min(more);
                    let mut splits = vec![(half, more - half), (more, 0), (0, more)];
                    let mut step = grain;
                    while step < more {
                        for before in [half - step, half + step] {
                            if (0..=more).contains(&before)
                                && !splits.contains(&(before, more - before))
                            {
                                splits.push((before, more - before));
                            }
                        }
                        step += grain;
                    }
                    splits.dedup();
                    splits
                };
                let length = up((least + across - 1) / across.max(1));
                let more = (length - (hi - lo)).max(0);
                let mut scratch = Vec::new();
                let mut clear = |rect: &Box| {
                    scratch.clear();
                    self.shapes
                        .probe(slot, *rect, net as u32, &mut scratch)
                        .is_ok()
                        && scratch.is_empty()
                        && self
                            .own_gaps(slot, *rect, net as u32, &[])
                            .is_some_and(|fills| fills.is_empty())
                };
                // Longer along its layer's way as far as there is room,
                // the whole way if it can be: where wires lie near on
                // both sides of it on its track (pads of neighbouring
                // nets one pitch apart, each lengthened already), what
                // length there is room for is taken and the rest of the
                // area is made up across, into the space between the
                // tracks, as little of it as will do
                let mut laid = None;
                let mut longer = more;
                'grown: loop {
                    let long = hi - lo + longer;
                    let wide = up((least + long - 1) / long.max(1)).max(across);
                    for (before, after) in splits(longer) {
                        for (below, above) in splits(wide - across) {
                            let rect = if horizontal {
                                (lo - before, seed.1 - below, hi + after, seed.3 + above)
                            } else {
                                (seed.0 - below, lo - before, seed.2 + above, hi + after)
                            };
                            if clear(&rect) {
                                laid = Some(rect);
                                break 'grown;
                            }
                        }
                    }
                    if longer == 0 {
                        break;
                    }
                    longer = (longer - grain).max(0);
                }
                match laid {
                    Some(rect) => {
                        self.lay(net, slot, rect);
                        wiring.patches.push((slot, rect));
                    }
                    None => violations.push(Violation {
                        kind: ViolationKind::Area,
                        layer: layer.name.clone(),
                        at: seed,
                        nets: vec![self.design.nets[net].name.clone()],
                    }),
                }
            }
        }
    }

    /// Measure everything laid once more: nets too near each other, and
    /// nets in pieces
    fn check(&self, fixed: usize, fixed_of: &[Vec<u32>], violations: &mut Vec<Violation>) {
        let layers = self.lef.layers.len();
        let name_of = |slot: usize| {
            if slot < layers {
                self.lef.layers[slot].name.clone()
            } else {
                self.lef.layers[slot - layers]
                    .cut_above
                    .as_ref()
                    .map_or(String::new(), |cut| cut.name.clone())
            }
        };
        let net_name = |net: u32| {
            if net == NONE {
                "fixed metal".to_string()
            } else {
                self.design.nets[net as usize].name.clone()
            }
        };
        for (id, shape) in self.shapes.all.iter().enumerate().skip(fixed) {
            if shape.net == GONE {
                continue;
            }
            let slot = shape.slot as usize;
            let rule = &self.shapes.rules[slot];
            let r = rule.reach;
            let (a, b, c, d) = shape.rect;
            let mut seen: Vec<u32> = Vec::new();
            for key in self.shapes.bins_of((a - r, b - r, c + r, d + r)) {
                for &other_id in &self.shapes.bins[slot][key] {
                    // Each pair once; fixed metal against the wires only
                    if (other_id as usize >= fixed && other_id as usize >= id)
                        || seen.contains(&other_id)
                    {
                        continue;
                    }
                    seen.push(other_id);
                    let other = &self.shapes.all[other_id as usize];
                    if let Some(touch) =
                        self.shapes
                            .clash(slot, shape.rect, other.rect, other.net == shape.net)
                    {
                        violations.push(Violation {
                            kind: if touch && other.net != shape.net {
                                ViolationKind::Short
                            } else {
                                ViolationKind::Spacing
                            },
                            layer: name_of(slot),
                            at: (
                                a.min(other.rect.0),
                                b.min(other.rect.1),
                                c.max(other.rect.2),
                                d.max(other.rect.3),
                            ),
                            nets: vec![net_name(shape.net), net_name(other.net)],
                        });
                    }
                }
            }
        }
        // A net's own metal: no gap in it narrower than the layer's rule
        for (net, ids) in self.owned.iter().enumerate() {
            let mut by_slot: HashMap<usize, Vec<Box>> = HashMap::default();
            for id in ids.iter().chain(&fixed_of[net]) {
                let shape = &self.shapes.all[*id as usize];
                if (shape.slot as usize) < layers && shape.net == net as u32 {
                    by_slot
                        .entry(shape.slot as usize)
                        .or_default()
                        .push(shape.rect);
                }
            }
            let mut slots: Vec<usize> = by_slot.keys().copied().collect();
            slots.sort_unstable();
            for slot in slots {
                let own = &by_slot[&slot];
                if let Some(least) = self.least_hole(slot) {
                    for hole in holes_of(own) {
                        if hole.iter().map(|r| (r.2 - r.0) * (r.3 - r.1)).sum::<i64>() < least {
                            violations.push(Violation {
                                kind: ViolationKind::Hole,
                                layer: name_of(slot),
                                at: around(&hole),
                                nets: vec![net_name(net as u32)],
                            });
                        }
                    }
                }
                // The wires' own shapes come first: a pin's metal
                // against the same pin's is the library's
                let wires = ids
                    .iter()
                    .filter(|id| self.shapes.all[**id as usize].slot as usize == slot)
                    .count();
                for (i, a) in own.iter().enumerate().take(wires) {
                    for b in &own[i + 1..] {
                        if self.shapes.open_between(slot, *a, *b, own) {
                            let (dx, dy) = gaps(*a, *b);
                            violations.push(Violation {
                                kind: if dx <= 0 && dy <= 0 {
                                    ViolationKind::Width
                                } else {
                                    ViolationKind::Spacing
                                },
                                layer: name_of(slot),
                                at: (a.0.min(b.0), a.1.min(b.1), a.2.max(b.2), a.3.max(b.3)),
                                nets: vec![net_name(net as u32), net_name(net as u32)],
                            });
                        }
                    }
                }
            }
        }
        // Each net's wires in one piece: metal joins metal it overlaps
        // on its layer, a cut the metal over and under it
        for (net, ids) in self.owned.iter().enumerate() {
            if ids.is_empty() {
                continue;
            }
            let mut sets = Joined::new(ids.len());
            for (i, a) in ids.iter().enumerate() {
                let a = &self.shapes.all[*a as usize];
                for (j, b) in ids.iter().enumerate().skip(i + 1) {
                    let b = &self.shapes.all[*b as usize];
                    let (sa, sb) = (a.slot as usize, b.slot as usize);
                    let through = |cut: usize, metal: usize| {
                        cut >= layers && (metal == cut - layers || metal == cut - layers + 1)
                    };
                    let (dx, dy) = gaps(a.rect, b.rect);
                    let touch = dx <= 0 && dy <= 0;
                    if touch && (sa == sb || through(sa, sb) || through(sb, sa)) {
                        sets.join(i, j);
                    }
                }
            }
            let first = sets.find(0);
            if let Some(apart) = (1..ids.len()).find(|i| sets.find(*i) != first) {
                let shape = &self.shapes.all[ids[apart] as usize];
                violations.push(Violation {
                    kind: ViolationKind::Open,
                    layer: name_of(shape.slot as usize),
                    at: shape.rect,
                    nets: vec![self.design.nets[net].name.clone()],
                });
            }
        }
    }
}

/// Every net's wire for weighing: as drawn where `wired` has it, else as
/// its global route lays it
pub fn laid_wires(
    design: &Design,
    lef: &Lef,
    terminals: &Terminals,
    routed: &Routed,
    wired: Option<&Wired>,
) -> Vec<Option<LaidWire>> {
    let mut laid = routed.wires(design, lef, terminals);
    if let Some(wired) = wired {
        for (net, wire) in wired.wires(design, lef).into_iter().enumerate() {
            if wire.is_some() {
                laid[net] = wire;
            }
        }
    }
    laid
}

/// Wires of an earlier run to keep where they still hold
/// ([`wire_keeping`])
#[derive(Debug, Clone, Default)]
pub struct Keep {
    /// The earlier run's vias ([`Wired::vias`]), which the wires name by
    /// index
    pub vias: Vec<String>,
    /// Per net of the design now: the wires it had, where its pins are
    /// where they were and its global route is the same
    pub nets: Vec<Option<NetWiring>>,
    /// Per net: whether those wires were outside its global route
    pub astray: Vec<bool>,
    /// Per net, where known: the parts its wires were drawn in
    /// ([`Wired::parts`]). With them a net that must make way later
    /// gives up only the parts in the way; without, all its wires.
    /// May be shorter than `nets`.
    pub parts: Vec<Option<Vec<Part>>>,
}

impl Router<'_> {
    /// The shapes of wires as an earlier run noted them: `None` where
    /// they name a layer or via this run does not have
    fn shapes_of(&self, net: usize, wiring: &NetWiring) -> Option<Vec<(usize, Box)>> {
        let mut shapes: Vec<(usize, Box)> = Vec::new();
        for segment in &wiring.segments {
            let grid = self.grids.iter().find(|g| g.layer == segment.layer)?;
            let ((ax, ay), (bx, by)) = (segment.from, segment.to);
            shapes.push((
                grid.layer,
                (
                    ax.min(bx) - grid.half,
                    ay.min(by) - grid.half,
                    ax.max(bx) + grid.half,
                    ay.max(by) + grid.half,
                ),
            ));
        }
        for via in &wiring.vias {
            if via.via >= self.vias.len() {
                return None;
            }
            shapes.extend(
                self.via_shapes(via.via, via.at)
                    .into_iter()
                    .filter(|(slot, rect)| {
                        *slot >= self.lowest || self.beyond_its_pin(net, *slot, *rect)
                    }),
            );
        }
        shapes.extend(wiring.patches.iter().copied());
        Some(shapes)
    }

    /// Whether a via's metal on the layer of the cells' pins reaches
    /// beyond the pin of `net` it stands on (see [`Router::access`]):
    /// only then is it metal of its own
    fn beyond_its_pin(&self, net: usize, slot: usize, rect: Box) -> bool {
        let name = &self.lef.layers[slot].name;
        let mut under: Vec<Box> = Vec::new();
        for pin in &self.design.nets[net].pins {
            let NetPin::Cell { component, pin } = pin else {
                continue;
            };
            let cell = self
                .lef
                .macros
                .get(&self.design.components[*component].cell);
            let Some(pin) = cell.and_then(|cell| cell.pins.get(pin)) else {
                continue;
            };
            under.extend(
                pin.shapes
                    .iter()
                    .filter(|(layer, _)| layer == name)
                    .map(|(_, shape)| placed(self.design, *component, shape))
                    .filter(|r| r.0 < rect.2 && rect.0 < r.2 && r.1 < rect.3 && rect.1 < r.3),
            );
        }
        !largest_within(&under)
            .iter()
            .any(|r| r.0 <= rect.0 && r.1 <= rect.1 && rect.2 <= r.2 && rect.3 <= r.3)
    }

    /// Lay a net's wires as an earlier run drew them, if every piece of
    /// them may lie there now: clear of the cells' metal, of the room
    /// kept for other nets' pins and of what is laid already. With the
    /// `parts` they were drawn in, where those are the same wires, the
    /// net can later be taken up part by part.
    fn keep(&mut self, net: usize, wiring: &NetWiring, parts: Option<&[Part]>) -> bool {
        let Some(shapes) = self.shapes_of(net, wiring) else {
            return false;
        };
        let mut near = Vec::new();
        for &(slot, rect) in &shapes {
            near.clear();
            if self
                .shapes
                .probe(slot, rect, net as u32, &mut near)
                .is_err()
                || !near.is_empty()
            {
                return false;
            }
        }
        // The parts are these wires when, put together, they are them
        // but for the metal that finished the net; and they are of this
        // net as it is now when each joins a pin of its own over places
        // the tracks have
        let pins = self.design.nets[net].pins.len();
        let places = self.history.len() as u32;
        let parts = parts.filter(|parts| {
            let whole = flat(parts.iter());
            let mut joined = vec![false; pins];
            whole.segments == wiring.segments
                && whole.vias == wiring.vias
                && whole.pins == wiring.pins
                && wiring.patches.starts_with(&whole.patches)
                && parts.first().is_some_and(|part| part.first)
                && parts.iter().all(|part| {
                    part.pin < pins
                        && !std::mem::replace(&mut joined[part.pin], true)
                        && !part.places.is_empty()
                        && part.places.iter().all(|place| *place < places)
                })
        });
        let Some(parts) = parts else {
            for (slot, rect) in shapes {
                self.lay(net, slot, rect);
            }
            return true;
        };
        let mut drawn = Drawn::default();
        let mut finished = 0;
        for part in parts {
            let begun = self.shapes.all.len() as u32;
            for (slot, rect) in self.shapes_of(net, &part.wiring).unwrap_or_default() {
                self.lay(net, slot, rect);
            }
            finished += part.wiring.patches.len();
            drawn.parts.push(Laid {
                part: part.clone(),
                ids: (begun, self.shapes.all.len() as u32),
            });
        }
        for &(slot, rect) in &wiring.patches[finished..] {
            drawn.finish.push(self.shapes.all.len() as u32);
            self.lay(net, slot, rect);
        }
        self.drawn[net] = Some(drawn);
        true
    }
}

/// Per net of a design, its antenna diodes with the gate each stands
/// for: the pin of the diode and the pin of the gate nearest it, as the
/// net counts its pins.
///
/// A diode relieves a gate from the layer on that joins the two: one
/// that hangs on its net by a wire of the third layer leaves the gate
/// alone with its metal while the first two are made. So a diode is
/// joined to the wire of its gate, on the lowest layer where it can be
/// (see [`Router::route_net`]).
fn gates_of_diodes(design: &Design, lef: &Lef) -> Vec<Vec<(usize, usize)>> {
    use super::lef::MacroClass;
    let cell_pin = |pin: &NetPin| match pin {
        NetPin::Cell { component, pin } => {
            let cell = lef.macros.get(&design.components[*component].cell)?;
            Some((*component, cell, cell.pins.get(pin)?))
        }
        NetPin::Port(_) => None,
    };
    // The middle of a pin's metal as it lies
    let middle = |component: usize, pin: &MacroPin| {
        pin.shapes
            .iter()
            .map(|(_, rect)| placed(design, component, rect))
            .reduce(|a, b| (a.0.min(b.0), a.1.min(b.1), a.2.max(b.2), a.3.max(b.3)))
            .map(|b| ((b.0 + b.2) / 2, (b.1 + b.3) / 2))
    };
    design
        .nets
        .iter()
        .map(|net| {
            let at: Vec<Option<(bool, (i64, i64))>> = net
                .pins
                .iter()
                .map(|pin| {
                    let (component, cell, pin) = cell_pin(pin)?;
                    let diode = cell.class == MacroClass::Antenna;
                    (diode || pin.gate_area > 0.0)
                        .then(|| Some((diode, middle(component, pin)?)))
                        .flatten()
                })
                .collect();
            let mut pairs = Vec::new();
            for (k, pin) in at.iter().enumerate() {
                let Some((true, (x, y))) = *pin else {
                    continue;
                };
                let nearest = at
                    .iter()
                    .enumerate()
                    .filter_map(|(g, pin)| match pin {
                        Some((false, (gx, gy))) => Some(((gx - x).abs() + (gy - y).abs(), g)),
                        _ => None,
                    })
                    .min();
                if let Some((_, gate)) = nearest {
                    pairs.push((k, gate));
                }
            }
            pairs
        })
        .collect()
}

/// How many grid cells of the global routes beyond the cells of its
/// pins a net that may go anywhere is searched for first: far enough to
/// go round whatever is in its way, and on a large chip a small part
/// of it
const AROUND: usize = 16;

/// How often the gates are measured against the antenna rules and the
/// nets of those that bear too much routed again
const ANTENNA_ROUNDS: usize = 6;

/// Of the metal a gate may bear, what a net routed again for it is to
/// come to: what is drawn later (patches for the least area) adds a
/// little
const ANTENNA_AIM: f64 = 0.9;

/// Where a net is to lay no wire along the tracks of `layer`, so that a
/// gate of it that bears too much of the layer's metal bears `share` of
/// it (the limit over the ratio found) or less: a band across the
/// layer's direction from the far end of the net's wires on the layer,
/// as wide as holds the rest of them. What crosses the band has to do so
/// on another layer, whose metal is measured by itself. `None` where
/// the net has no wire along the layer's tracks.
fn antenna_bar(wiring: &NetWiring, layer: usize, horizontal: bool, share: f64) -> Option<Box> {
    // The stretches along the layer's direction
    let runs: Vec<(i64, i64)> = wiring
        .segments
        .iter()
        .filter(|segment| segment.layer == layer)
        .map(|segment| match horizontal {
            true => (segment.from.0, segment.to.0),
            false => (segment.from.1, segment.to.1),
        })
        .map(|(a, b)| (a.min(b), a.max(b)))
        .filter(|(a, b)| a < b)
        .collect();
    let total: i64 = runs.iter().map(|(a, b)| b - a).sum();
    let end = runs.iter().map(|(_, b)| *b).max()?;
    let start = runs.iter().map(|(a, _)| *a).min()?;
    let wanted = (total as f64 * (1.0 - ANTENNA_AIM * share).clamp(0.0, 1.0)).ceil() as i64;
    let beyond = |from: i64| -> i64 { runs.iter().map(|(a, b)| (b - (*a).max(from)).max(0)).sum() };
    // The band's near edge: the farthest that leaves `wanted` beyond it
    let (mut low, mut high) = (start, end);
    while low < high {
        let middle = low + (high - low + 1) / 2;
        if beyond(middle) >= wanted {
            low = middle;
        } else {
            high = middle - 1;
        }
    }
    const FAR: i64 = i64::MAX / 4;
    Some(match horizontal {
        true => (low, -FAR, end, FAR),
        false => (-FAR, low, FAR, end),
    })
}

/// Whether a net that keeps the stretches `bars` (layer and band) free
/// of its wires would have no layer left to cross `bar` on: every one
/// of `same_way`, the other routing layers that run as the bar's does,
/// is kept free of the net somewhere in the bar already. With no other
/// layer that runs the same way there never was one, and the bar is
/// for the router to try.
fn no_layer_left(bars: &[(usize, Box)], bar: Box, same_way: &[usize]) -> bool {
    !same_way.is_empty()
        && same_way.iter().all(|other| {
            bars.iter().any(|(barred, old)| {
                barred == other && old.0 < bar.2 && bar.0 < old.2 && old.1 < bar.3 && bar.1 < old.3
            })
        })
}

/// Draw the wires of a design whose nets have their global routes
pub fn wire(design: &Design, lef: &Lef, routed: &Routed, options: &WiringOptions) -> Result<Wired> {
    wire_keeping(design, lef, routed, options, None)
}

/// [`wire`], keeping what an earlier run drew for nearly the same
/// design: a net of `keep` has its wires laid as they were where every
/// piece of them is still clear of everything else, and only the other
/// nets are routed. They are routed as ever: a net that finds no way
/// past kept wires takes them up, and their net is routed again too:
/// all of it, or with [`Keep::parts`] only the parts in the way.
pub fn wire_keeping(
    design: &Design,
    lef: &Lef,
    routed: &Routed,
    options: &WiringOptions,
    keep: Option<&Keep>,
) -> Result<Wired> {
    let mut router = Router::new(design, lef, routed, *options)?;
    let mut fixed_of: Vec<Vec<u32>> = vec![Vec::new(); design.nets.len()];
    for (id, shape) in router.shapes.all.iter().enumerate() {
        if shape.net != NONE {
            fixed_of[shape.net as usize].push(id as u32);
        }
    }
    router.claim();
    let fixed = router.shapes.all.len();
    router.shapes.permanent = fixed as u32;

    // Short nets first: they have the fewest ways to go
    let reach = |net: usize| -> i64 {
        let mut bounds: Option<Box> = None;
        for pin in &design.nets[net].pins {
            let (x, y) = match pin {
                NetPin::Port(index) => (design.pins[*index].x, design.pins[*index].y),
                NetPin::Cell { component, .. } => {
                    let c = &design.components[*component];
                    (c.x + c.width / 2, c.y + c.height / 2)
                }
            };
            bounds = Some(match bounds {
                None => (x, y, x, y),
                Some(b) => (b.0.min(x), b.1.min(y), b.2.max(x), b.3.max(y)),
            });
        }
        bounds.map_or(0, |b| b.2 - b.0 + b.3 - b.1)
    };
    let mut order: Vec<usize> = (0..design.nets.len())
        .filter(|net| design.nets[*net].pins.len() >= 2)
        .collect();
    order.sort_by_key(|net| (reach(*net), *net));
    let mut budget = options.rounds * order.len();
    let mut nets: Vec<Option<NetWiring>> = vec![None; design.nets.len()];
    let mut unrouted: Vec<usize> = Vec::new();
    let mut astray = vec![false; design.nets.len()];
    // The earlier wires that may stay, before anything is routed
    let mut kept = vec![false; design.nets.len()];
    let keep = keep.filter(|keep| {
        keep.nets.len() == design.nets.len()
            && keep.vias.len() == router.vias.len()
            && keep
                .vias
                .iter()
                .zip(&router.vias)
                .all(|(a, b)| *a == b.name)
    });
    if let Some(keep) = keep {
        for &net in &order {
            if let Some(wiring) = &keep.nets[net] {
                let parts = keep.parts.get(net).and_then(|parts| parts.as_deref());
                if router.keep(net, wiring, parts) {
                    nets[net] = Some(wiring.clone());
                    astray[net] = keep.astray.get(net).copied().unwrap_or(false);
                    kept[net] = true;
                }
            }
        }
    }
    if let Some(keep) = keep {
        log::debug!(
            "wires kept as drawn: {} of the {} offered",
            kept.iter().filter(|kept| **kept).count(),
            keep.nets.iter().flatten().count()
        );
    }
    order.retain(|net| !kept[*net]);
    if options.sparing {
        budget = options.rounds * order.len();
    }
    // A way onto every pin of the nets to route is held free for it,
    // the pins with the fewest ways first: a wire laid over all the
    // ways onto a pin has to go again when the pin's net is routed
    if options.hold {
        let mut pins: Vec<(usize, usize, usize)> = Vec::new();
        for &net in &order {
            for (pin, end) in design.nets[net].pins.iter().enumerate() {
                pins.push((router.access(end).len(), net, pin));
            }
        }
        pins.sort_unstable();
        for (_, net, pin) in pins {
            router.hold(net, pin);
        }
    }
    // Which net took which up, and the nets that were taken up by one
    // they had taken up themselves
    let mut took: HashSet<(usize, usize)> = HashSet::default();
    let mut turns = vec![false; design.nets.len()];
    let mut queue: VecDeque<usize> = order.into();
    let mut reroutes = 0usize;
    let mut in_part = 0usize;
    // How often nets were routed again for the antenna rules, and the
    // nets that found no way with a layer kept free
    let mut for_antennas = 0usize;
    let mut antenna_rounds = 0usize;
    let mut no_bars = vec![false; design.nets.len()];
    /// The wires as they lay before a round of routing for the antenna
    /// rules
    struct Before<'a> {
        router: Router<'a>,
        nets: Vec<Option<NetWiring>>,
        unrouted: Vec<usize>,
        astray: Vec<bool>,
        kept: Vec<bool>,
        reroutes: usize,
        in_part: usize,
        for_antennas: usize,
    }
    let mut before: Option<Before> = None;
    loop {
        while let Some(net) = queue.pop_front() {
            if reroutes >= budget && !router.hard {
                // Wires block from now on, and what is only held must not
                for other in 0..design.nets.len() {
                    router.release(other, None);
                }
            }
            router.hard = reroutes >= budget;
            // A net with no way near its global route may go anywhere. So
            // may one that has been taken up as often as there are rounds:
            // where more nets need a way than fit inside their plans, each
            // finds one by taking up another, at any price, and none would
            // ever leave. And so may one taken up by a net it took up: the
            // two do not both fit where they meet, and would take turns
            let began = std::time::Instant::now();
            let in_plan = (router.taken_up[net] as usize) < options.rounds && !turns[net];
            let planned = if in_plan {
                router.route_net(net, routed, false, Near::InPlan)
            } else {
                None
            };
            let near = if in_plan {
                Near::InPlan
            } else {
                Near::OnEveryLayer
            };
            let mut way = planned.or_else(|| router.route_net(net, routed, true, near));
            // The ways its first pins took near themselves may leave a
            // later pin none at all (they are the net's own metal, and
            // its wires keep their distance from that too). Such a net
            // is routed as one, every pin searched for over the whole
            // chip from all that is drawn. Not for a stretch of a layer
            // kept free: that net has its way without the stretch.
            if way.is_none() && router.bars[net].is_empty() {
                way = router.route_net(net, routed, true, Near::Nowhere);
            }
            let spent = began.elapsed();
            router.effort.slowest(net, spent);
            if spent.as_secs() >= 5 {
                log::debug!(
                    "net {}: {:.1} s to route ({} pins, {} stretches of a layer kept free, {})",
                    design.nets[net].name,
                    spent.as_secs_f64(),
                    design.nets[net].pins.len(),
                    router.bars[net].len(),
                    if way.is_some() { "routed" } else { "no way" }
                );
            }
            match way {
                Some((wiring, victims, outside)) => {
                    nets[net] = Some(wiring);
                    astray[net] = outside;
                    let hit = std::mem::take(&mut router.hit);
                    for victim in victims {
                        let victim = victim as usize;
                        router.release(victim, Some(&hit));
                        if router.owned[victim].is_empty() {
                            // Not routed yet: only a way held for it was
                            // in the way
                            continue;
                        }
                        in_part += usize::from(router.take_up_for(victim, &hit));
                        router.taken_up[victim] += 1;
                        took.insert((net, victim));
                        turns[victim] |= options.give_way && took.contains(&(victim, net));
                        nets[victim] = None;
                        kept[victim] = false;
                        reroutes += 1;
                        if !queue.contains(&victim) {
                            queue.push_back(victim);
                        }
                    }
                }
                // A net that had a way before part of a layer was kept
                // free of it has it again without
                None if !router.bars[net].is_empty() => {
                    router.bars[net].clear();
                    no_bars[net] = true;
                    queue.push_back(net);
                }
                // A net with no way while every via's pad lies inside
                // its pin tries once more with pads that reach beyond
                None if !router.reach[net] => {
                    router.reach[net] = true;
                    queue.push_back(net);
                }
                None => unrouted.push(net),
            }
        }
        // Routing nets again for their gates must cost no net its way:
        // where one is left without after a round, the wires are those
        // of before the round, and its nets stay as they were
        if let Some(before) = before.take() {
            if unrouted.len() > before.unrouted.len() {
                for (left, (now, then)) in no_bars
                    .iter_mut()
                    .zip(router.bars.iter().zip(&before.router.bars))
                {
                    *left |= now.len() > then.len();
                }
                router = before.router;
                nets = before.nets;
                unrouted = before.unrouted;
                astray = before.astray;
                kept = before.kept;
                reroutes = before.reroutes;
                in_part = before.in_part;
                for_antennas = before.for_antennas;
                break;
            }
        }
        // The gates that bear too much of a layer's metal as the wires
        // lie: their nets are routed again with a stretch of that layer
        // kept free of them, until none is left or it stops helping
        if !options.antennas || antenna_rounds >= ANTENNA_ROUNDS {
            break;
        }
        antenna_rounds += 1;
        let names: Vec<String> = router.vias.iter().map(|via| via.name.clone()).collect();
        let found = super::antenna::check_nets(design, lef, &names, &nets);
        let mut over: Vec<(usize, usize, f64)> = Vec::new();
        for finding in &found.findings {
            // What has added up over the layers is no less with a
            // stretch on another of them
            if finding.cumulative {
                continue;
            }
            let Some(layer) = lef.layers.iter().position(|l| l.name == finding.layer) else {
                // Too much cut area: no other layer takes that
                continue;
            };
            let share = finding.limit / finding.ratio;
            match over.iter_mut().find(|o| (o.0, o.1) == (finding.net, layer)) {
                Some(known) => known.2 = known.2.min(share),
                None => over.push((finding.net, layer, share)),
            }
        }
        over.retain(|(net, _, _)| !no_bars[*net] && nets[*net].is_some());
        if over.is_empty() {
            break;
        }
        before = Some(Before {
            router: router.clone(),
            nets: nets.clone(),
            unrouted: unrouted.clone(),
            astray: astray.clone(),
            kept: kept.clone(),
            reroutes,
            in_part,
            for_antennas,
        });
        for (net, layer, share) in over {
            let Some(wiring) = nets[net].as_ref() else {
                continue;
            };
            let horizontal = lef.layers[layer].direction == super::lef::Direction::Horizontal;
            let Some(bar) = antenna_bar(wiring, layer, horizontal, share) else {
                continue;
            };
            // The stretch is crossed on another layer that runs the
            // same way. Where the net keeps every one of those free
            // there already, it has none left to cross on: its wires
            // would find no way, or one far from its plan at any price.
            // The net stays as it is, and its gate is reported.
            let same_way: Vec<usize> = router
                .grids
                .iter()
                .map(|grid| grid.layer)
                .filter(|other| {
                    *other != layer && lef.layers[*other].direction == lef.layers[layer].direction
                })
                .collect();
            let closed = no_layer_left(&router.bars[net], bar, &same_way);
            if closed {
                no_bars[net] = true;
                continue;
            }
            router.bars[net].push((layer, bar));
            if nets[net].is_some() {
                router.take_up(net);
                nets[net] = None;
                kept[net] = false;
                for_antennas += 1;
                queue.push_back(net);
            }
        }
        if queue.is_empty() {
            break;
        }
    }
    {
        let effort = &router.effort;
        log::debug!(
            "searches: {} near a pin's own cells, {} in the net's plan, {} anywhere ({:.1} s, {} \
             found no way); {} places taken off the heap, {} of them anywhere; the slowest net: \
             {} ({:.1} s)",
            effort.near,
            effort.planned,
            effort.wide,
            effort.wide_time.as_secs_f64(),
            effort.wide_failed,
            effort.places,
            effort.wide_places,
            effort
                .slowest
                .map_or("none", |(net, _)| design.nets[net].name.as_str()),
            effort.slowest.map_or(0.0, |(_, time)| time.as_secs_f64())
        );
    }
    unrouted.sort_unstable();
    unrouted.dedup();
    for net in 0..design.nets.len() {
        router.release(net, None);
    }

    let mut violations = Vec::new();
    for net in 0..design.nets.len() {
        if let Some(mut wiring) = nets[net].take() {
            router.fill_out(net, &fixed_of[net], &mut wiring, &mut violations);
            router.close_holes(net, &fixed_of[net], &mut wiring, &mut violations);
            nets[net] = Some(wiring);
        }
    }
    router.check(fixed, &fixed_of, &mut violations);
    let parts = (0..design.nets.len())
        .map(|net| {
            let drawn = router.drawn[net].as_ref().filter(|_| nets[net].is_some())?;
            Some(drawn.parts.iter().map(|laid| laid.part.clone()).collect())
        })
        .collect();
    Ok(Wired {
        parts,
        vias: router.vias.iter().map(|via| via.name.clone()).collect(),
        astray: (0..design.nets.len())
            .filter(|&net| astray[net] && nets[net].is_some())
            .collect(),
        nets,
        unrouted,
        violations,
        reroutes,
        in_part,
        kept: kept.iter().filter(|kept| **kept).count(),
        for_antennas,
        antennas_left: (0..design.nets.len()).filter(|net| no_bars[*net]).collect(),
        searched_anywhere: router.effort.wide,
        dbu: design.dbu,
        layers: lef.layers.iter().map(|layer| layer.name.clone()).collect(),
        via_layers: router.vias.iter().map(|via| via.slots[0]).collect(),
    })
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_stretch_with_no_layer_left_to_cross_it_on_is_not_kept_free() {
        const FAR: i64 = i64::MAX / 4;
        // Five routing layers, 1 to 5, the even ones upright. A band
        // across the upright layers from y 100 to 300
        let band = |low: i64, high: i64| (-FAR, low, FAR, high);
        let strip = |low: i64, high: i64| (low, -FAR, high, FAR);
        // Nothing kept free yet: layer 4 is there to cross on
        assert!(!no_layer_left(&[], band(100, 300), &[4]));
        // Layer 4 kept free somewhere in the band: none is left
        assert!(no_layer_left(&[(4, band(250, 400))], band(100, 300), &[4]));
        // ... but beside the band it is no matter, nor is a strip of a
        // layer that runs the other way
        assert!(!no_layer_left(&[(4, band(300, 400))], band(100, 300), &[4]));
        assert!(!no_layer_left(
            &[(3, strip(0, 50)), (5, strip(0, 50))],
            band(100, 300),
            &[4]
        ));
        // Of the three level layers one is left while one is free
        let bars = [(3, strip(0, 200))];
        assert!(!no_layer_left(&bars, strip(100, 300), &[3, 5]));
        let bars = [(3, strip(0, 200)), (5, strip(150, 160))];
        assert!(no_layer_left(&bars, strip(100, 300), &[3, 5]));
        // No other layer runs the same way: the router is left to try
        assert!(!no_layer_left(&bars, strip(100, 300), &[]));
    }

    #[test]
    fn the_largest_rectangles_within_metal_reach_over_its_pieces() {
        // One rectangle is its own
        assert_eq!(largest_within(&[(0, 0, 4, 2)]), [(0, 0, 4, 2)]);
        // Strips side by side are one rectangle
        let strips = [(0, 0, 2, 10), (2, 0, 4, 10), (4, 0, 6, 10)];
        assert_eq!(largest_within(&strips), [(0, 0, 6, 10)]);
        // An L: its two arms, each as long as the metal goes
        let mut bent = largest_within(&[(0, 0, 2, 10), (2, 0, 10, 2)]);
        bent.sort_unstable();
        assert_eq!(bent, [(0, 0, 2, 10), (0, 0, 10, 2)]);
        // A step: the low part, the high part, and what they share over
        // the whole width
        let mut step = largest_within(&[(0, 0, 4, 6), (4, 2, 8, 10)]);
        step.sort_unstable();
        assert_eq!(step, [(0, 0, 4, 6), (0, 2, 8, 6), (4, 2, 8, 10)]);
        // Pieces that do not touch stay apart
        let mut apart = largest_within(&[(0, 0, 2, 2), (5, 0, 7, 2)]);
        apart.sort_unstable();
        assert_eq!(apart, [(0, 0, 2, 2), (5, 0, 7, 2)]);
        // Pieces over each other in one slab are joined
        assert_eq!(
            largest_within(&[(0, 0, 2, 3), (0, 3, 2, 8)]),
            [(0, 0, 2, 8)]
        );
    }

    #[test]
    fn a_space_is_a_hole_only_where_metal_is_all_around_it() {
        // Three sides of a square
        let open = [(0, 0, 10, 2), (0, 0, 2, 10), (8, 0, 10, 10)];
        assert!(holes_of(&open).is_empty());
        // The fourth side closes it
        let mut ring = open.to_vec();
        ring.push((0, 8, 10, 10));
        assert_eq!(holes_of(&ring), [vec![(2, 2, 8, 8)]]);
        // Metal that only meets at a corner is not one piece
        let apart = [
            (0, 0, 10, 2),
            (0, 2, 2, 10),
            (8, 2, 10, 10),
            (10, 10, 20, 12),
        ];
        assert!(holes_of(&apart).is_empty());
        // A space with a corner is covered row by row
        let mut bent = ring.clone();
        bent.push((2, 2, 5, 5));
        assert_eq!(holes_of(&bent), [vec![(5, 2, 8, 5), (2, 5, 8, 8)]]);
        // Two spaces in one piece of metal
        let mut two = ring.clone();
        two.push((4, 0, 6, 10));
        assert_eq!(holes_of(&two), [vec![(2, 2, 4, 8)], vec![(6, 2, 8, 8)]]);
    }

    #[test]
    fn a_gap_in_a_nets_metal_is_closed_by_one_piece_across_it() {
        let shapes = Shapes {
            bin: 1000,
            rules: vec![Rule {
                lengths: vec![0],
                rows: vec![(0, vec![140])],
                reach: 140,
                cut: false,
                least: 140,
            }],
            bins: vec![Vec::new()],
            corner: (0, 0),
            across: 1,
            up: 1,
            all: Vec::new(),
            permanent: 0,
        };
        // A wire, and a patch 45 below it over 230 of its length
        let wire = (0, 200, 470, 340);
        let patch = (140, 0, 370, 155);
        assert!(shapes.open_between(0, wire, patch, &[wire, patch]));
        // Two pads that cover the space between them only together
        // leave it open: a checker that measures piece by piece finds
        // the two 45 apart
        let pads = [(100, 155, 255, 400), (255, 100, 500, 200)];
        let mut own = vec![wire, patch];
        own.extend(pads);
        assert!(shapes.open_between(0, wire, patch, &own));
        // One piece from edge to edge closes it, a wider one too
        own.push((140, 155, 370, 200));
        assert!(!shapes.open_between(0, wire, patch, &own));
        assert!(!shapes.open_between(0, wire, patch, &[wire, patch, (0, 100, 470, 250)]));
        // A piece over part of it does not
        assert!(shapes.open_between(0, wire, patch, &[wire, patch, (140, 155, 300, 200)]));
        // Two that only share an edge's line have nothing between them
        let beside = (470, 60, 700, 200);
        assert!(!shapes.open_between(0, wire, beside, &[wire, beside]));
        // Two pads corner to corner, an edge of each on one line, 95
        // apart: their corners are too near, though no space lies
        // between them. A piece of the net's metal from corner to
        // corner joins them; one beside the line does not
        let (low, high) = ((0, 0, 320, 260), (320, 355, 610, 585));
        assert!(shapes.open_between(0, low, high, &[low, high]));
        assert!(shapes.open_between(0, high, low, &[low, high]));
        assert!(!shapes.open_between(0, low, high, &[low, high, (250, 0, 390, 585)]));
        assert!(shapes.open_between(0, low, high, &[low, high, (20, 0, 160, 340)]));
        let (left, right) = ((0, 0, 260, 320), (355, 320, 585, 610));
        assert!(shapes.open_between(0, left, right, &[left, right]));
        assert!(!shapes.open_between(0, left, right, &[left, right, (0, 250, 585, 390)]));
        // Far enough apart, nothing is asked
        let far = (140, -200, 370, 60);
        assert!(!shapes.open_between(0, wire, far, &[wire, far]));
        // Two pads that overlap at a corner over 100 by 50: from one
        // inward corner of the outline to the other is 112, less than
        // the least width of 140. Not so where they share 130 by 60
        // (143), where one reaches past the other one way only, or
        // where other metal of the net lies in one of the corners
        let pad = (0, 0, 200, 300);
        let other = (100, 250, 300, 550);
        assert!(shapes.open_between(0, pad, other, &[pad, other]));
        assert!(shapes.open_between(0, other, pad, &[pad, other]));
        let more = (70, 240, 270, 540);
        assert!(!shapes.open_between(0, pad, more, &[pad, more]));
        let over = (0, 250, 300, 550);
        assert!(!shapes.open_between(0, pad, over, &[pad, over]));
        let corner = (0, 250, 150, 400);
        assert!(!shapes.open_between(0, pad, other, &[pad, other, corner]));
        // The same turned over, and two that meet along 100 of an edge
        let turned = (100, -250, 300, 50);
        assert!(shapes.open_between(0, pad, turned, &[pad, turned]));
        let meets = (100, 300, 300, 600);
        assert!(shapes.open_between(0, pad, meets, &[pad, meets]));
    }
    /// A placed mesh of gates with its global routes: ground for a
    /// router whose shapes the tests lay by hand
    fn bench() -> (Design, Lef, Routed) {
        use super::super::tests::{demo_lef, mesh, with_taps};
        let lef = demo_lef();
        let (design, _) =
            super::super::place(&mesh(6), &lef, &with_taps()).expect("the mesh places");
        let routed = super::super::route::route(&design, &lef, &Default::default())
            .expect("the mesh routes");
        (design, lef, routed)
    }

    /// The fixture's second routing layer, where nothing of the cells
    /// lies: its grid, and a spot in the middle of the die on a track
    fn met2(router: &Router) -> (usize, usize, (i64, i64)) {
        let slot = router
            .lef
            .layers
            .iter()
            .position(|layer| layer.name == "met2")
            .expect("the fixture's second routing layer");
        let g = router
            .grids
            .iter()
            .position(|grid| grid.layer == slot)
            .expect("its grid");
        let grid = &router.grids[g];
        assert!(!grid.horizontal);
        let at = grid.point(grid.tracks.len() / 2, grid.stops.len() / 2);
        (slot, g, at)
    }

    #[test]
    fn a_shape_too_small_grows_across_its_track_where_it_cannot_grow_along() {
        let (design, lef, routed) = bench();
        let router = Router::new(&design, &lef, &routed, WiringOptions::default()).unwrap();
        let (slot, _, (x, y)) = met2(&router);
        // 0.0676 um2 wanted of a shape 0.14 um wide: 0.485 um of length
        let least = 67_600;
        let seed = (x - 70, y, x + 70, y + 200);
        let grown = |router: &mut Router| {
            router.lay(0, slot, seed);
            let (mut wiring, mut violations) = (NetWiring::default(), Vec::new());
            router.fill_out(0, &[], &mut wiring, &mut violations);
            assert_eq!(violations, Vec::new());
            let [(on, patch)] = wiring.patches[..] else {
                panic!("one patch: {:?}", wiring.patches);
            };
            assert_eq!(on, slot);
            assert!(
                patch.0 <= seed.0 && patch.1 <= seed.1 && seed.2 <= patch.2 && seed.3 <= patch.3
            );
            assert!(
                (patch.2 - patch.0) * (patch.3 - patch.1) >= least,
                "{patch:?}"
            );
            patch
        };
        // With room along its track it is made longer, and no wider
        let mut free = router.clone();
        let patch = grown(&mut free);
        assert_eq!((patch.2 - patch.0, patch.3 - patch.1), (140, 485));
        // Other nets' metal on the same track, as near as leaves it
        // 0.04 um more each way (the layer keeps metal 0.14 um apart):
        // 0.28 um of length is all there is, and the rest of the area
        // is made up across the track, no more of it than it takes
        let mut tight = router.clone();
        let (below, above) = (
            (x - 70, y - 480, x + 70, y - 180),
            (x - 70, y + 380, x + 70, y + 680),
        );
        tight.lay(1, slot, below);
        tight.lay(2, slot, above);
        let patch = grown(&mut tight);
        assert_eq!((patch.1, patch.3), (y - 40, y + 240));
        assert_eq!(patch.2 - patch.0, 245, "{patch:?}");
        // and it is as far from the others as the layer asks
        for other in [below, above] {
            assert!(tight.shapes.clash(slot, patch, other, false).is_none());
        }
    }

    #[test]
    fn a_shape_being_laid_is_joined_to_its_nets_metal_whatever_that_takes() {
        let (design, lef, routed) = bench();
        let mut router = Router::new(&design, &lef, &routed, WiringOptions::default()).unwrap();
        let (slot, _, (x, y)) = met2(&router);
        // The same pad three times (vias that share it), and a wire
        // 0.06 um from it where the layer wants 0.14: the one piece
        // between them closes the gap to all three, and is one piece
        let pad = (x, y, x + 300, y + 300);
        for _ in 0..3 {
            router.lay(0, slot, pad);
        }
        let wire = (x, y + 360, x + 300, y + 500);
        assert_eq!(
            router.own_gaps(slot, wire, 0, &[]),
            Some(vec![(x, y + 300, x + 300, y + 360)])
        );
        // Nine pads as near under one wire take nine pieces. A search
        // refuses such a place for a wire (more than MOST_FILLS)
        let (x, y) = (x - 1800, y + 2000);
        let pads: Vec<Box> = (0..9)
            .map(|k| (x + k * 400, y, x + k * 400 + 250, y + 140))
            .collect();
        for pad in &pads {
            router.lay(0, slot, *pad);
        }
        let wire = (x, y + 200, x + 3450, y + 340);
        assert_eq!(router.own_gaps(slot, wire, 0, &[]), None);
        // but a wire that is laid there, by a way found before the
        // pads were, is joined to every one of them: no gap is left
        // open in the net's metal
        let (mut wiring, mut victims) = (NetWiring::default(), Vec::new());
        router.lay_joined(0, slot, wire, &mut wiring, &mut victims);
        let fills: Vec<Box> = pads
            .iter()
            .map(|pad| (pad.0, pad.3, pad.2, wire.1))
            .collect();
        let mut laid: Vec<Box> = wiring.patches.iter().map(|(_, rect)| *rect).collect();
        laid.sort_unstable();
        assert_eq!(laid, fills);
        let own = router
            .shapes
            .metal_of(slot, (x - 500, y - 500, x + 4000, y + 1000), 0);
        assert_eq!(own.len(), 19);
        for (i, a) in own.iter().enumerate() {
            for b in &own[i + 1..] {
                assert!(
                    !router.shapes.open_between(slot, *a, *b, &own),
                    "{a:?} {b:?}"
                );
            }
        }
        // Two pads under one wire, one of them reaching less far to
        // either side: the piece over the wider closes the gap over
        // the narrower as well, and the piece for that one is not laid
        let (x, y) = (x, y + 2000);
        let (wide, narrow) = (
            (x, y, x + 300, y + 140),
            (x + 50, y - 100, x + 250, y + 140),
        );
        router.lay(0, slot, wide);
        router.lay(0, slot, narrow);
        let wire = (x, y + 200, x + 300, y + 340);
        let mut both = router.own_gaps(slot, wire, 0, &[]).expect("two pieces");
        both.sort_unstable();
        assert_eq!(
            both,
            [
                (x, y + 140, x + 300, y + 200),
                (x + 50, y + 140, x + 250, y + 200)
            ]
        );
        let (mut wiring, mut victims) = (NetWiring::default(), Vec::new());
        router.lay_joined(0, slot, wire, &mut wiring, &mut victims);
        assert_eq!(wiring.patches, [(slot, (x, y + 140, x + 300, y + 200))]);
        let own = router
            .shapes
            .metal_of(slot, (x - 500, y - 500, x + 800, y + 800), 0);
        for (i, a) in own.iter().enumerate() {
            for b in &own[i + 1..] {
                assert!(
                    !router.shapes.open_between(slot, *a, *b, &own),
                    "{a:?} {b:?}"
                );
            }
        }
    }

    #[test]
    fn a_pin_under_two_vias_is_reached_from_the_side_when_the_way_from_below_is_a_ring() {
        let (design, lef, routed) = bench();
        let mut router = Router::new(&design, &lef, &routed, WiringOptions::default()).unwrap();
        let cells = router.columns * router.rows;
        let high = vec![(router.grids.len() - 1) as i8; cells];
        let none = KeepOff {
            places: &[],
            stacks: &[],
        };
        let stub = |place: u32, vias: Vec<(usize, (i64, i64))>| Stub {
            place,
            vias,
            wire: None,
            pad: None,
            below: None,
            cost: 0,
        };
        let (pin_via, up) = (router.pin_vias[0], router.up[0].expect("a via up"));
        // Two places four stops apart on a track of the lowest layer,
        // the second under a place of the layer above, with a way
        // between them along the track for a net that is not there yet
        let mut found = None;
        let (tracks, stops) = (router.grids[0].tracks.len(), router.grids[0].stops.len());
        'places: for t in tracks / 3..tracks {
            for s in stops / 3..stops - 4 {
                let grid = &router.grids[0];
                let (s1, t_up, s_up) = (s + 4, grid.track_up[t], grid.stop_up[s + 4]);
                if t_up == u32::MAX || s_up == u32::MAX {
                    continue;
                }
                let at = grid.point(t, s1);
                let source = stub(grid.place(t, s), Vec::new());
                let single = stub(grid.place(t, s1), vec![(pin_via, at)]);
                let above = router.grids[1].place(s_up as usize, t_up as usize);
                let stack = stub(above, vec![(pin_via, at), (up, at)]);
                let along: Vec<u32> = (s..=s1).map(|stop| grid.place(t, stop)).collect();
                let straight = router.search(
                    0,
                    &[],
                    std::slice::from_ref(&source),
                    std::slice::from_ref(&single),
                    &high,
                    none,
                );
                if straight.is_some_and(|way| way.places == along) {
                    found = Some((t, s1, at, source, stack));
                    break 'places;
                }
            }
        }
        let (t, s1, at, source, stack) = found.expect("a free stretch of track");
        let under = router.grids[0].place(t, s1);
        // Onto the pin by two vias on each other only: the cheapest way
        // to their place comes up from right under it, where their pad
        // between them lies, and they cannot follow it (it would be
        // joined to the pad as well: a ring). Kept as the one way to
        // that place, it leaves the pin without any
        let (mut refused, mut ringed) = (Vec::new(), Vec::new());
        let first = router.search_clear_of(
            0,
            &[],
            std::slice::from_ref(&source),
            std::slice::from_ref(&stack),
            &high,
            none,
            &[],
            &mut refused,
            &mut ringed,
        );
        assert!(first.is_none());
        assert_eq!((refused, ringed), (Vec::new(), vec![at]));
        // So the search is made again with no wire through that spot,
        // and comes to the place from the side or from above
        let way = router
            .search(
                0,
                &[],
                std::slice::from_ref(&source),
                std::slice::from_ref(&stack),
                &high,
                none,
            )
            .expect("a way to the pin");
        assert_eq!(way.places.last(), Some(&stack.place));
        assert!(!way.places.contains(&under), "{:?}", way.places);
        for pair in way.places.windows(2) {
            if router.at(pair[0]).0 == 0 && router.at(pair[1]).0 == 0 {
                let (_, wire) = router.piece(pair[0], pair[1]);
                assert!(
                    !(wire.0 <= at.0 && at.0 <= wire.2 && wire.1 <= at.1 && at.1 <= wire.3),
                    "{wire:?} through {at:?}"
                );
            }
        }
    }
}
