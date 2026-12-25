//! Detailed routing on a placed netlist
//!
//! A design is placed on the cells of `tests/fixtures/pdk/demo_sc.lib`,
//! its nets are routed over the grid and then drawn as wires. The tests
//! measure the wires themselves, with their own arithmetic and not the
//! router's: every net in one piece from pin to pin, every piece on a
//! track, and no two nets' metal nearer than the layer's rule.

use super::test_pdk_clock_tree::{build_on, Built, LEF, LIBERTY, SHIFT};
use skalp_lir::liberty::{import_liberty_keeping, import_liberty_with, parse_liberty, Kept};
use skalp_place_route::asic::design::{Design, NetPin};
use skalp_place_route::asic::lef::Direction;
use skalp_place_route::asic::route::{route, RouteOptions, Routed};
use skalp_place_route::asic::wiring::{wire, ViolationKind, Wired, WiringOptions};
use skalp_place_route::asic::{def, Lef};
use std::collections::HashMap;

type Box = (i64, i64, i64, i64);

fn lef() -> Lef {
    let mut lef = Lef::default();
    lef.read_text(LEF, "demo_sc.lef")
        .expect("the fixture reads");
    lef.finish().expect("the fixture is complete")
}

/// Two signals that each choose for every bit of a word: nets with
/// many pins all over the design
const CHOICE: &str = r#"
entity Choice<'clk: 100MHz> {
    in clk: clock<'clk>
    in s: bit
    in t: bit
    in a: bit[48]
    in b: bit[48]
    out q: bit[48]
}

impl Choice {
    signal r: bit[48] = 0

    on(clk.rise) {
        r = t ? (s ? (a ^ b) : (a & b)) : (s ? (a | b) : r)
    }
    q = r
}
"#;

/// The shift register placed with its clock tree, and its wires
pub(super) fn wired() -> (Built, Wired) {
    wired_of(SHIFT)
}

/// A design placed with its clock tree, and its wires
fn wired_of(source: &str) -> (Built, Wired) {
    let liberty = parse_liberty(LIBERTY).expect("the library parses");
    let clock_buffers = vec!["demo_sc__buf_4".to_string(), "demo_sc__buf_8".to_string()];
    let library = import_liberty_with(&liberty, &clock_buffers, &clock_buffers, &[])
        .expect("the library imports")
        .0;
    let built = build_on(library, lef(), source, None);
    let design = &built.placed.design;
    let routed = route(design, &built.lef, &RouteOptions::default()).expect("the nets route");
    assert_eq!(routed.overflow(), 0);
    let wired =
        wire(design, &built.lef, &routed, &WiringOptions::default()).expect("the wires are drawn");
    (built, wired)
}

/// A design placed with its clock tree on the cells of another LEF, and
/// its wires
fn wired_on(lef_text: &str, source: &str) -> (Built, Wired) {
    let mut lef = Lef::default();
    lef.read_text(lef_text, "demo_sc.lef")
        .expect("the LEF reads");
    let lef = lef.finish().expect("the LEF is complete");
    let liberty = parse_liberty(LIBERTY).expect("the library parses");
    let clock_buffers = vec!["demo_sc__buf_4".to_string(), "demo_sc__buf_8".to_string()];
    let library = import_liberty_with(&liberty, &clock_buffers, &clock_buffers, &[])
        .expect("the library imports")
        .0;
    let built = build_on(library, lef, source, None);
    let design = &built.placed.design;
    let routed = route(design, &built.lef, &RouteOptions::default()).expect("the nets route");
    let wired =
        wire(design, &built.lef, &routed, &WiringOptions::default()).expect("the wires are drawn");
    (built, wired)
}

/// The fixture's LEF with the metal of every cell's signal pins (one
/// rectangle of the cells' own layer each) drawn anew
fn with_pins(redraw: impl Fn([f64; 4]) -> Vec<[f64; 4]>) -> String {
    let (head, cells) = LEF.split_at(LEF.find("MACRO ").expect("the fixture has cells"));
    let mut text = head.to_string();
    let mut on_li1 = false;
    for line in cells.lines() {
        let words: Vec<&str> = line.split_whitespace().collect();
        match words.as_slice() {
            ["RECT", x0, y0, x1, y1, ";"] if on_li1 => {
                let old = [x0, y0, x1, y1].map(|v| v.parse::<f64>().expect("a number"));
                for [x0, y0, x1, y1] in redraw(old) {
                    text.push_str(&format!("        RECT {x0:.3} {y0:.3} {x1:.3} {y1:.3} ;\n"));
                }
            }
            _ => {
                on_li1 = words.as_slice() == ["LAYER", "li1", ";"];
                text.push_str(line);
                text.push('\n');
            }
        }
    }
    text
}

/// A cell's shape where the cell is placed
pub(super) fn placed(
    design: &Design,
    component: usize,
    r: &skalp_place_route::asic::lef::Rect,
) -> Box {
    let c = &design.components[component];
    let (mut x0, mut x1) = (design.to_dbu(r.x0), design.to_dbu(r.x1));
    let (mut y0, mut y1) = (design.to_dbu(r.y0), design.to_dbu(r.y1));
    if c.orient.is_mirrored() {
        (x0, x1) = (c.width - x1, c.width - x0);
    }
    if c.orient.is_upside_down() {
        (y0, y1) = (c.height - y1, c.height - y0);
    }
    (c.x + x0, c.y + y0, c.x + x1, c.y + y1)
}

/// One net's metal: layer name and rectangle, and its vias as the
/// rectangles each joins (lower metal, upper metal)
pub(super) struct Metal {
    pub(super) shapes: Vec<(String, Box)>,
    joins: Vec<(usize, usize)>,
    /// Of a via's two pads (by their place in `shapes`): its cuts
    cuts: HashMap<usize, Vec<Box>>,
}

pub(super) fn metal_of(built: &Built, wired: &Wired, net: usize) -> Metal {
    let design = &built.placed.design;
    let lef = &built.lef;
    let wiring = wired.nets[net].as_ref().expect("the net has wires");
    let mut metal = Metal {
        shapes: Vec::new(),
        joins: Vec::new(),
        cuts: HashMap::new(),
    };
    for s in &wiring.segments {
        let layer = &lef.layers[s.layer];
        let half = design.to_dbu(layer.width) / 2;
        metal.shapes.push((
            layer.name.clone(),
            (
                s.from.0.min(s.to.0) - half,
                s.from.1.min(s.to.1) - half,
                s.from.0.max(s.to.0) + half,
                s.from.1.max(s.to.1) + half,
            ),
        ));
    }
    for (layer, rect) in &wiring.patches {
        metal.shapes.push((lef.layers[*layer].name.clone(), *rect));
    }
    for via in &wiring.vias {
        let kind = &lef.vias[&wired.vias[via.via]];
        let routing: Vec<(String, Box)> = kind
            .shapes
            .iter()
            .filter(|(layer, _)| lef.layers.iter().any(|l| l.name == *layer))
            .map(|(layer, r)| {
                (
                    layer.clone(),
                    (
                        via.at.0 + design.to_dbu(r.x0),
                        via.at.1 + design.to_dbu(r.y0),
                        via.at.0 + design.to_dbu(r.x1),
                        via.at.1 + design.to_dbu(r.y1),
                    ),
                )
            })
            .collect();
        assert_eq!(routing.len(), 2, "a via joins two routing layers");
        let cuts: Vec<Box> = kind
            .shapes
            .iter()
            .filter(|(layer, _)| !lef.layers.iter().any(|l| l.name == *layer))
            .map(|(_, r)| {
                (
                    via.at.0 + design.to_dbu(r.x0),
                    via.at.1 + design.to_dbu(r.y0),
                    via.at.0 + design.to_dbu(r.x1),
                    via.at.1 + design.to_dbu(r.y1),
                )
            })
            .collect();
        let first = metal.shapes.len();
        metal.shapes.extend(routing);
        metal.joins.push((first, first + 1));
        metal.cuts.insert(first, cuts.clone());
        metal.cuts.insert(first + 1, cuts);
    }
    metal
}

/// A piece of a net's wire between two points (layer, x, y)
type Step = ((usize, i64, i64), (usize, i64, i64));

/// The rings a net's wires close (the piece that closes each), measured on the wires as
/// drawn: their middle lines, cut wherever another of them or a via
/// ends on them, and the vias between the layers. A net that is a tree
/// has as many pieces between those points as points, less one.
fn rings(built: &Built, wired: &Wired, net: usize) -> Vec<Step> {
    let lef = &built.lef;
    let wiring = wired.nets[net].as_ref().expect("the net has wires");
    let mut points: Vec<(usize, i64, i64)> = Vec::new();
    for s in &wiring.segments {
        points.push((s.layer, s.from.0, s.from.1));
        points.push((s.layer, s.to.0, s.to.1));
    }
    let mut steps: Vec<Step> = Vec::new();
    for via in &wiring.vias {
        let kind = &lef.vias[&wired.vias[via.via]];
        let layers: Vec<usize> = kind
            .shapes
            .iter()
            .filter_map(|(layer, _)| lef.layers.iter().position(|l| l.name == *layer))
            .collect();
        assert_eq!(layers.len(), 2, "a via joins two routing layers");
        let ends = (
            (layers[0], via.at.0, via.at.1),
            (layers[1], via.at.0, via.at.1),
        );
        points.extend([ends.0, ends.1]);
        steps.push((ends.0.min(ends.1), ends.0.max(ends.1)));
    }
    points.sort_unstable();
    points.dedup();
    for s in &wiring.segments {
        let (x0, x1) = (s.from.0.min(s.to.0), s.from.0.max(s.to.0));
        let (y0, y1) = (s.from.1.min(s.to.1), s.from.1.max(s.to.1));
        let on: Vec<(usize, i64, i64)> = points
            .iter()
            .copied()
            .filter(|&(layer, x, y)| layer == s.layer && x0 <= x && x <= x1 && y0 <= y && y <= y1)
            .collect();
        steps.extend(on.windows(2).map(|pair| (pair[0], pair[1])));
    }
    steps.sort_unstable();
    steps.dedup();
    let mut sets: Vec<usize> = (0..points.len()).collect();
    let mut closed = Vec::new();
    for step in steps {
        let a = points.binary_search(&step.0).expect("an end of the step");
        let b = points.binary_search(&step.1).expect("an end of the step");
        let (a, b) = (find(&mut sets, a), find(&mut sets, b));
        if a == b {
            closed.push(step);
        } else {
            sets[a] = b;
        }
    }
    closed
}

fn overlap(a: Box, b: Box) -> bool {
    a.0 <= b.2 && b.0 <= a.2 && a.1 <= b.3 && b.1 <= a.3
}

/// Whether rectangles cover all of another between them
fn covered(inner: Box, by: &[Box]) -> bool {
    let mut xs: Vec<i64> = vec![inner.0, inner.2];
    let mut ys: Vec<i64> = vec![inner.1, inner.3];
    for r in by {
        xs.extend(
            [r.0, r.2]
                .into_iter()
                .filter(|x| *x > inner.0 && *x < inner.2),
        );
        ys.extend(
            [r.1, r.3]
                .into_iter()
                .filter(|y| *y > inner.1 && *y < inner.3),
        );
    }
    xs.sort_unstable();
    ys.sort_unstable();
    xs.windows(2).all(|x| {
        ys.windows(2).all(|y| {
            x[0] == x[1]
                || y[0] == y[1]
                || by
                    .iter()
                    .any(|r| r.0 <= x[0] && r.2 >= x[1] && r.1 <= y[0] && r.3 >= y[1])
        })
    })
}

fn inside(inner: Box, outer: Box) -> bool {
    inner.0 >= outer.0 && inner.1 >= outer.1 && inner.2 <= outer.2 && inner.3 <= outer.3
}

fn find(sets: &mut [usize], mut a: usize) -> usize {
    while sets[a] != a {
        sets[a] = sets[sets[a]];
        a = sets[a];
    }
    a
}

#[test]
fn every_net_is_one_piece_of_metal_from_pin_to_pin() {
    let (built, wired) = wired();
    assert!(wired.violations.is_empty(), "{:?}", wired.violations);
    let checked = in_one_piece(&built, &wired);
    assert!(checked > 200, "{checked} nets");
}

// A pin is joined to what is drawn of its net in the grid cells of its
// own branch of the global route. Its way may not run through a place
// of another branch on the way to its pin: the two would close a ring
// of wire, which no rule forbids but which is no tree to time or to
// extract (OpenRCX left pins behind such a ring without resistance).
#[test]
fn a_net_is_a_tree_of_wire_however_its_branches_meet() {
    let mut branched = 0;
    for source in [SHIFT, CHOICE] {
        let (built, wired) = wired_of(source);
        let design = &built.placed.design;
        assert_eq!(wired.unrouted, Vec::<usize>::new());
        for (net, wiring) in wired.nets.iter().enumerate() {
            if wiring.is_none() {
                continue;
            }
            if design.nets[net].pins.len() > 2 {
                branched += 1;
            }
            assert_eq!(rings(&built, &wired, net), [], "{}", design.nets[net].name);
        }
    }
    assert!(branched > 50, "{branched} nets with more than two pins");
}

/// Whether every net's wires are one piece of metal that is on every
/// pin of the net, measured on the shapes themselves: how many nets
pub(super) fn in_one_piece(built: &Built, wired: &Wired) -> usize {
    let design = &built.placed.design;
    assert!(wired.unrouted.is_empty(), "{:?}", wired.unrouted);
    let mut checked = 0;
    for (n, net) in design.nets.iter().enumerate() {
        if net.pins.len() < 2 {
            assert!(wired.nets[n].is_none());
            continue;
        }
        let metal = metal_of(built, wired, n);
        let mut sets: Vec<usize> = (0..metal.shapes.len()).collect();
        for a in 0..metal.shapes.len() {
            for b in a + 1..metal.shapes.len() {
                if metal.shapes[a].0 == metal.shapes[b].0
                    && overlap(metal.shapes[a].1, metal.shapes[b].1)
                {
                    let (a, b) = (find(&mut sets, a), find(&mut sets, b));
                    sets[a] = b;
                }
            }
        }
        for &(a, b) in &metal.joins {
            let (a, b) = (find(&mut sets, a), find(&mut sets, b));
            sets[a] = b;
        }
        // Every pin has the net's metal on it: inside the pin's own
        // shape where a via comes down to it, over it where a wire
        // passes on the pin's layer
        let mut pieces: Vec<usize> = Vec::new();
        for pin in &net.pins {
            let shapes: Vec<(String, Box)> = match pin {
                NetPin::Port(index) => {
                    let port = &design.pins[*index];
                    let (a, b, c, d) = port.shape;
                    vec![(
                        port.layer.clone(),
                        (port.x + a, port.y + b, port.x + c, port.y + d),
                    )]
                }
                NetPin::Cell { component, pin } => {
                    built.lef.macros[&design.components[*component].cell].pins[pin]
                        .shapes
                        .iter()
                        .map(|(layer, r)| (layer.clone(), placed(design, *component, r)))
                        .collect()
                }
            };
            let on = (0..metal.shapes.len()).find(|&i| {
                let (layer, rect) = &metal.shapes[i];
                if built.lef.layers[0].name == *layer {
                    // On the cells' own layer: all of it on the pin's
                    // metal, which may be several rectangles; of a
                    // via whose pad reaches beyond a pin too small
                    // for it, every cut
                    let of_pin: Vec<Box> = shapes
                        .iter()
                        .filter(|(pin_layer, _)| pin_layer == layer)
                        .map(|(_, pin_rect)| *pin_rect)
                        .collect();
                    covered(*rect, &of_pin)
                        || metal.cuts.get(&i).is_some_and(|cuts| {
                            !cuts.is_empty() && cuts.iter().all(|cut| covered(*cut, &of_pin))
                        })
                } else {
                    shapes.iter().any(|(pin_layer, pin_rect)| {
                        pin_layer == layer && overlap(*rect, *pin_rect)
                    })
                }
            });
            let on = on.unwrap_or_else(|| panic!("net {} does not reach {pin:?}", net.name));
            pieces.push(find(&mut sets, on));
        }
        assert!(
            pieces.iter().all(|piece| *piece == pieces[0]),
            "net {} is in pieces",
            net.name
        );
        let whole = find(&mut sets, 0);
        for i in 0..metal.shapes.len() {
            assert_eq!(
                find(&mut sets, i),
                whole,
                "net {} has loose metal",
                net.name
            );
        }
        checked += 1;
    }
    checked
}

#[test]
fn wires_lie_on_their_layers_tracks() {
    let (built, wired) = wired();
    let design = &built.placed.design;
    let lowest = wired
        .nets
        .iter()
        .flatten()
        .flat_map(|wiring| &wiring.segments)
        .map(|segment| segment.layer)
        .min()
        .expect("wires are drawn");
    let tracks_of = |layer: usize| {
        let layer = &built.lef.layers[layer];
        let vertical = layer.direction == Direction::Vertical;
        design
            .tracks
            .iter()
            .find(|t| t.layer == layer.name && t.at_x == vertical)
            .expect("the layer has tracks")
    };
    let on_track = |layer: usize, at: i64| {
        let tracks = tracks_of(layer);
        let steps = (at - tracks.start) / tracks.step;
        (at - tracks.start) % tracks.step == 0 && steps >= 0 && steps < tracks.count
    };
    let (mut along, mut across) = (0, 0);
    for wiring in wired.nets.iter().flatten() {
        for s in &wiring.segments {
            let layer = &built.lef.layers[s.layer];
            let vertical = layer.direction == Direction::Vertical;
            let split = |(x, y): (i64, i64)| if vertical { (x, y) } else { (y, x) };
            let ((at, a), (to, b)) = (split(s.from), split(s.to));
            if at == to {
                assert!(
                    on_track(s.layer, at),
                    "{} at {at} is on no track",
                    layer.name
                );
                along += 1;
                continue;
            }
            // Across its layer's way a wire only steps from a track to
            // the one beside it, on the lowest layer, where a track of
            // the layer above passes
            assert_eq!(s.layer, lowest, "a wire on {} runs across", layer.name);
            assert_eq!(a, b, "{:?} to {:?} on {}", s.from, s.to, layer.name);
            assert!(on_track(s.layer, at) && on_track(s.layer, to));
            assert_eq!(
                (at - to).abs(),
                tracks_of(s.layer).step,
                "{:?} to {:?}",
                s.from,
                s.to
            );
            assert!(on_track(s.layer + 1, a), "{:?} to {:?}", s.from, s.to);
            across += 1;
        }
    }
    assert!(along > 200, "{along} pieces along their tracks");
    assert!(across > 0, "no wire steps to the track beside it");
}

#[test]
fn no_metal_is_nearer_to_other_metal_than_the_layers_rule() {
    let (built, wired) = wired();
    let (pairs, closed, patches) = apart(&built, &wired);
    assert!(pairs > 1000, "{pairs} pairs measured");
    assert!(patches > 0);
    // The design has places where a net's pads would leave such a gap
    assert!(closed > 0, "no gap in a net's metal had to be closed");
}

/// Whether no two pieces of the wires' metal are nearer than their
/// layer's rule, measured on the shapes themselves, and no patch is a
/// sliver: the pairs measured, the gaps in one net's metal found
/// closed, and the patches
fn apart(built: &Built, wired: &Wired) -> (u64, u64, usize) {
    let design = &built.placed.design;
    let lef = &built.lef;
    // Every net's metal, by layer
    let mut by_layer: std::collections::BTreeMap<String, Vec<(usize, Box)>> = Default::default();
    for n in 0..design.nets.len() {
        if wired.nets[n].is_none() {
            continue;
        }
        for (layer, rect) in metal_of(built, wired, n).shapes {
            by_layer.entry(layer).or_default().push((n, rect));
        }
    }
    let mut pairs = 0u64;
    let mut closed = 0u64;
    for (name, mut shapes) in by_layer {
        let layer = lef.layers.iter().find(|l| l.name == name).unwrap();
        // The cells' local interconnect carries only the vias' lower
        // metal, inside the pins
        if name == lef.layers[0].name {
            continue;
        }
        shapes.sort_by_key(|(_, r)| r.0);
        for (i, &(net, a)) in shapes.iter().enumerate() {
            for &(other, b) in &shapes[i + 1..] {
                let dx = (a.0 - b.2).max(b.0 - a.2);
                // Sorted by their left edge: nothing further on is near
                if dx > design.to_dbu(1.0) {
                    break;
                }
                let dy = (a.1 - b.3).max(b.1 - a.3);
                // Metal of one net may be joined; a gap in it is
                // measured like any other, unless the net's own metal
                // fills the space between
                if net == other && dx <= 0 && dy <= 0 {
                    continue;
                }
                let filled = net == other && {
                    let (x0, x1) = (
                        a.2.min(b.2).min(a.0.max(b.0)),
                        a.2.min(b.2).max(a.0.max(b.0)),
                    );
                    let (y0, y1) = (
                        a.3.min(b.3).min(a.1.max(b.1)),
                        a.3.min(b.3).max(a.1.max(b.1)),
                    );
                    let own: Vec<Box> = shapes
                        .iter()
                        .filter(|(n, _)| *n == net)
                        .map(|(_, r)| *r)
                        .collect();
                    // Every point of the space between, a database unit
                    // inside each piece the net's edges cut it into
                    let cuts = |lo: i64, hi: i64, edges: Vec<i64>| {
                        let mut at: Vec<i64> = edges
                            .into_iter()
                            .filter(|e| *e > lo && *e < hi)
                            .chain([lo, hi])
                            .collect();
                        at.sort_unstable();
                        at.dedup();
                        at
                    };
                    let xs = cuts(x0, x1, own.iter().flat_map(|r| [r.0, r.2]).collect());
                    let ys = cuts(y0, y1, own.iter().flat_map(|r| [r.1, r.3]).collect());
                    let metal = |x0: i64, y0: i64, x1: i64, y1: i64| {
                        own.iter()
                            .any(|r| r.0 <= x0 && r.2 >= x1 && r.1 <= y0 && r.3 >= y1)
                    };
                    let all = xs
                        .windows(2)
                        .all(|x| ys.windows(2).all(|y| metal(x[0], y[0], x[1], y[1])));
                    // Corner to corner there is something to measure
                    // only where both corners stand out of the net's
                    // metal: with metal on the inside of one, the
                    // outline has a step there, not a corner
                    let step = dx > 0 && dy > 0 && {
                        let rising = (a.2 <= b.0) == (a.3 <= b.1);
                        let (low, high) = if rising { (y0, y1 - 1) } else { (y1 - 1, y0) };
                        metal(x0, low, x0 + 1, low + 1) || metal(x1 - 1, high, x1, high + 1)
                    };
                    all || step
                };
                let width = |r: Box| (r.2 - r.0).min(r.3 - r.1) as f64 / design.dbu as f64;
                let beside = if dx > 0 && dy > 0 {
                    0
                } else if dx > 0 {
                    -dy
                } else {
                    -dx
                };
                let wanted = design.to_dbu(
                    layer
                        .spacing
                        .between(width(a).max(width(b)), beside as f64 / design.dbu as f64),
                );
                assert!(wanted > 0, "{name} has a spacing rule");
                let apart = if dx > 0 && dy > 0 {
                    dx * dx + dy * dy >= wanted * wanted
                } else {
                    dx.max(dy) >= wanted
                };
                assert!(
                    apart || filled,
                    "{name}: {} at {a:?} and {} at {b:?}",
                    design.nets[net].name,
                    design.nets[other].name
                );
                closed += u64::from(!apart);
                pairs += 1;
            }
        }
    }
    // No patch is a sliver: each is as long one way as the layer's wires
    // are wide at least
    let mut patches = 0;
    for wiring in wired.nets.iter().flatten() {
        for &(layer, r) in &wiring.patches {
            let least = design.to_dbu(lef.layers[layer].width);
            assert!(
                (r.2 - r.0).max(r.3 - r.1) >= least,
                "a patch of {r:?} on {}",
                lef.layers[layer].name
            );
            patches += 1;
        }
    }
    (pairs, closed, patches)
}

/// The slowest transition on a net that is no clock's, as timed
fn slowest(design: &Design, timing: &skalp_place_route::asic::TimingReport) -> f64 {
    design
        .nets
        .iter()
        .zip(&timing.net_slew_ps)
        .filter(|(net, _)| !net.is_clock)
        .filter_map(|(_, slew)| Some((*slew)?.slowest_ps))
        .fold(0.0, f64::max)
}

#[test]
fn an_unchanged_design_keeps_every_route_and_every_wire() {
    use skalp_place_route::asic::route::route_keeping;
    use skalp_place_route::asic::wiring::{wire_keeping, Keep};
    let (built, wired) = wired_of(CHOICE);
    let design = &built.placed.design;
    let options = RouteOptions::default();
    let routed = route(design, &built.lef, &options).expect("the nets route");
    // Routed again with the first routing to keep: every net's ends are
    // where they were, and every net has the way it had
    let same: Vec<Option<usize>> = (0..design.nets.len()).map(Some).collect();
    let again = route_keeping(design, &built.lef, &options, Some((&routed, &same)))
        .expect("the nets route");
    assert_eq!(again.rounds, 0);
    assert_eq!(again.nets, routed.nets);
    // A routing of other nets is no help: told that every net was
    // another one then, each is kept only if its ends were that net's
    let other: Vec<Option<usize>> = (0..design.nets.len())
        .map(|net| Some((net + 1) % design.nets.len()))
        .collect();
    let astray = route_keeping(design, &built.lef, &options, Some((&routed, &other)))
        .expect("the nets route");
    for (net, route) in astray.nets.iter().enumerate() {
        let Some(route) = route else { continue };
        let ends: Vec<_> = route.ends.iter().map(|end| end.1).collect();
        // Its way starts and ends at its own ends
        assert!(
            route.steps.is_empty()
                || ends
                    .iter()
                    .all(|end| route.steps.iter().any(|(a, b)| a == end || b == end)),
            "net {} is not joined at its ends",
            design.nets[net].name
        );
    }

    // Drawn again with the first wires to keep: all of them stay
    let routable = design.nets.iter().filter(|net| net.pins.len() >= 2).count();
    let keep = Keep {
        vias: wired.vias.clone(),
        nets: wired.nets.clone(),
        astray: vec![false; design.nets.len()],
        parts: wired.parts.clone(),
    };
    let again = wire_keeping(
        design,
        &built.lef,
        &routed,
        &WiringOptions::default(),
        Some(&keep),
    )
    .expect("the wires are drawn");
    assert_eq!((again.kept, again.reroutes), (routable, 0));
    assert_eq!(again.nets, wired.nets);
    assert!(again.violations.is_empty(), "{:?}", again.violations);
    // Wires of another LEF's vias are not kept at all
    let foreign = Keep {
        vias: wired
            .vias
            .iter()
            .cloned()
            .chain(["ANOTHER_VIA".to_string()])
            .collect(),
        ..keep.clone()
    };
    let anew = wire_keeping(
        design,
        &built.lef,
        &routed,
        &WiringOptions::default(),
        Some(&foreign),
    )
    .expect("the wires are drawn");
    assert_eq!(anew.kept, 0);
    assert_eq!(anew.nets, wired.nets);
}

#[test]
fn wires_kept_through_a_repair_are_as_sound_as_new_ones() {
    use skalp_place_route::asic::{self, RepairOptions, TimingOptions};
    let liberty = parse_liberty(LIBERTY).expect("the library parses");
    let clock_buffers = vec!["demo_sc__buf_4".to_string(), "demo_sc__buf_8".to_string()];
    let build = || {
        let library = import_liberty_with(&liberty, &clock_buffers, &clock_buffers, &[])
            .expect("the library imports")
            .0;
        build_on(library, lef(), CHOICE, None)
    };
    // Routed and drawn with nothing to repair: how slow the slowest net
    // is on its wires
    let mut built = build();
    let options = TimingOptions {
        rules: Some(&built.rules),
        paths: 1,
        propagated: true,
        hold_short_of_ps: None,
        ..Default::default()
    };
    let wires = asic::route_and_repair(
        &mut built.netlist,
        &built.library,
        &built.lef,
        &mut built.placed,
        None,
        None,
        &built.constraints,
        &options,
        true,
    )
    .expect("the design routes");
    let first = wires.wired.as_ref().expect("the wires were drawn");
    assert_eq!(first.kept, 0);
    // Drawn once, and that is what is reported
    assert_eq!(wires.passes.len(), 1);
    assert_eq!(
        (wires.passes[0].kept, wires.passes[0].reroutes),
        (0, first.reroutes)
    );
    let cells = built.netlist.cells.len();
    let slow = slowest(&built.placed.design, wires.timing.as_ref().unwrap());

    // The same design held to a little less than that: the slowest net
    // is repaired once its wires are there, and the design routed again
    let mut built = build();
    let repair = RepairOptions {
        max_slew_ps: Some(slow - 1.0),
        rules: Some(built.rules.clone()),
        ..Default::default()
    };
    let options = TimingOptions {
        rules: Some(&built.rules),
        paths: 1,
        propagated: true,
        hold_short_of_ps: None,
        ..Default::default()
    };
    let wires = asic::route_and_repair(
        &mut built.netlist,
        &built.library,
        &built.lef,
        &mut built.placed,
        Some(&repair),
        None,
        &built.constraints,
        &options,
        true,
    )
    .expect("the design routes");
    let repaired = wires
        .repair
        .clone()
        .expect("the routed design was measured");
    assert!(repaired.slow >= 1 && repaired.rounds >= 1, "{repaired:?}");
    assert!(built.netlist.cells.len() >= cells);
    let design = &built.placed.design;
    let wired = wires.wired.as_ref().expect("the wires were drawn");
    // Most nets have the wires they had before the repair; the ones the
    // repair touched, and whatever those pushed aside, are new
    let routable = design.nets.iter().filter(|net| net.pins.len() >= 2).count();
    assert!(
        wired.kept > routable / 2 && wired.kept < routable,
        "{} of {routable} kept",
        wired.kept
    );
    assert_eq!(wires.routed.overflow(), 0);
    assert!(wired.violations.is_empty(), "{:?}", wired.violations);
    assert_eq!(wired.nets.len(), design.nets.len());
    // Every time the wires were drawn is reported, in order: all of
    // them at first, then once for each round of the repair, the last
    // of which left the wires the design has
    assert_eq!(wires.passes.len(), 1 + repaired.rounds);
    let (start, last) = (wires.passes[0], wires.passes[wires.passes.len() - 1]);
    assert_eq!(start.kept, 0);
    assert!(start.seconds > 0.0 && start.nets <= routable);
    assert_eq!(
        (last.kept, last.reroutes, last.in_part, last.unrouted),
        (
            wired.kept,
            wired.reroutes,
            wired.in_part,
            wired.unrouted.len()
        )
    );
    assert_eq!(last.nets, wired.nets.iter().flatten().count());
    let report = wires.wiring_text(design).expect("the wires were drawn");
    let mut lines = report.lines();
    assert_eq!(
        lines.next(),
        Some(format!("Passes of detailed routing: {}", wires.passes.len()).as_str())
    );
    for (index, pass) in wires.passes.iter().enumerate() {
        assert_eq!(
            lines.next(),
            Some(format!("  {}: {}", index + 1, pass.text()).as_str())
        );
    }
    assert!(report.ends_with(&wired.text(design, &wires.routed)));
    // Kept or new, measured on the shapes: every net in one piece on all
    // its pins as the cells stand now, and nothing too near anything
    assert!(wired.violations.is_empty(), "{:?}", wired.violations);
    let checked = in_one_piece(&built, wired);
    assert_eq!(checked, routable);
    let (pairs, _, _) = apart(&built, wired);
    assert!(pairs > 1000, "{pairs} pairs measured");
}

#[test]
fn a_net_just_within_the_transition_limit_is_repaired_with_a_margin() {
    use skalp_place_route::asic::{self, RepairOptions, TimingOptions};
    let liberty = parse_liberty(LIBERTY).expect("the library parses");
    let clock_buffers = vec!["demo_sc__buf_4".to_string(), "demo_sc__buf_8".to_string()];
    let build = || {
        let library = import_liberty_with(&liberty, &clock_buffers, &clock_buffers, &[])
            .expect("the library imports")
            .0;
        build_on(library, lef(), CHOICE, None)
    };
    let routed = |built: &mut Built, repair: Option<&RepairOptions>| {
        let rules = built.rules.clone();
        let options = TimingOptions {
            rules: Some(&rules),
            paths: 1,
            propagated: true,
            hold_short_of_ps: None,
            ..Default::default()
        };
        asic::route_and_repair(
            &mut built.netlist,
            &built.library,
            &built.lef,
            &mut built.placed,
            repair,
            None,
            &built.constraints,
            &options,
            true,
        )
        .expect("the design routes")
    };
    // How slow the slowest net is on its wires
    let mut built = build();
    let wires = routed(&mut built, None);
    let slow = slowest(&built.placed.design, wires.timing.as_ref().unwrap());
    let cells = built.netlist.cells.len();

    // Held to a little more than that, nothing is repaired on the wires
    let limit = slow + 1.0;
    let mut built = build();
    let exact = RepairOptions {
        max_slew_ps: Some(limit),
        rules: Some(built.rules.clone()),
        ..Default::default()
    };
    let wires = routed(&mut built, Some(&exact));
    let report = wires
        .repair
        .clone()
        .expect("the routed design was measured");
    assert_eq!((report.slow, report.rounds), (0, 0), "{report:?}");
    assert_eq!(report.repaired_to_ps, limit);
    assert_eq!(built.netlist.cells.len(), cells);

    // With a margin of 2% the net is slower than what the loads are
    // repaired to, and is repaired: it ends within the limit less the
    // margin, and nothing is reported against the limit itself
    let mut built = build();
    let margin = RepairOptions {
        margin: 0.02,
        ..exact.clone()
    };
    let wires = routed(&mut built, Some(&margin));
    let report = wires
        .repair
        .clone()
        .expect("the routed design was measured");
    assert_eq!(report.max_slew_ps, limit);
    assert!((report.repaired_to_ps - 0.98 * limit).abs() < 1e-9);
    assert!(report.slow >= 1 && report.rounds >= 1, "{report:?}");
    assert!(report.resized + report.buffers >= 1, "{report:?}");
    assert!(report.still_slow.is_empty(), "{report:?}");
    assert_eq!(wires.passes.len(), 1 + report.rounds);
    let after = slowest(&built.placed.design, wires.timing.as_ref().unwrap());
    assert!(after <= 0.98 * limit, "{after} ps of {limit}");
    let wired = wires.wired.as_ref().expect("the wires were drawn");
    assert!(wired.violations.is_empty(), "{:?}", wired.violations);

    // A margin of all the limit or more is refused
    let mut built = build();
    let all = RepairOptions {
        margin: 1.0,
        ..exact.clone()
    };
    let options = TimingOptions {
        rules: None,
        paths: 1,
        propagated: true,
        hold_short_of_ps: None,
        ..Default::default()
    };
    assert!(asic::route_and_repair(
        &mut built.netlist,
        &built.library,
        &built.lef,
        &mut built.placed,
        Some(&all),
        None,
        &built.constraints,
        &options,
        true,
    )
    .is_err());
}

#[test]
fn the_drawn_wires_are_counted_over_the_crossings_of_the_grid() {
    let (built, wired) = wired_of(CHOICE);
    let design = &built.placed.design;
    let routed = route(design, &built.lef, &RouteOptions::default()).expect("the nets route");
    let uses = wired.crossing_use(&routed);
    assert!(uses.len() >= 2, "{uses:?}");
    for used in &uses {
        let grid = routed
            .layers
            .iter()
            .find(|grid| grid.name == used.name)
            .expect("a layer of the grid");
        let layer = (0..built.lef.layers.len())
            .find(|layer| wired.layer_name(*layer) == used.name)
            .expect("a layer of the wires");
        // Counted here from the wires as written: a wire along its
        // layer from a to b is over the lines between grid cells from
        // the one after a's cell to b's, and a net's wires on one track
        // over one line are one
        let mut over: std::collections::BTreeMap<
            (usize, usize),
            std::collections::BTreeSet<(usize, i64)>,
        > = std::collections::BTreeMap::new();
        for (net, wiring) in wired.nets.iter().enumerate() {
            for s in wiring.iter().flat_map(|wiring| &wiring.segments) {
                if s.layer != layer || s.from == s.to || (s.from.1 == s.to.1) != grid.horizontal {
                    continue;
                }
                let (along, across, origin, cells, lanes) = if grid.horizontal {
                    (
                        (s.from.0, s.to.0),
                        s.from.1,
                        routed.origin,
                        routed.columns,
                        routed.rows,
                    )
                } else {
                    (
                        (s.from.1, s.to.1),
                        s.from.0,
                        (routed.origin.1, routed.origin.0),
                        routed.rows,
                        routed.columns,
                    )
                };
                let (a, b) = (along.0.min(along.1), along.0.max(along.1));
                let lane =
                    (((across - origin.1).div_euclid(routed.side)).max(0) as usize).min(lanes - 1);
                let first = (a - origin.0).div_euclid(routed.side) + 1;
                let last = (b - origin.0).div_euclid(routed.side);
                for line in first.max(1)..=last.min(cells as i64 - 1) {
                    over.entry((lane, line as usize))
                        .or_default()
                        .insert((net, across));
                }
            }
        }
        // A net's wire that runs on from its own landing rides the
        // landing's track, which is not among the crossing's: one wire
        // less for each such crossing the net is drawn over
        let index = routed
            .layers
            .iter()
            .position(|other| other.name == grid.name)
            .expect("a layer of the grid");
        let mut rides = 0;
        for (net, route) in routed.nets.iter().enumerate() {
            for &(on, crossing) in route.iter().flat_map(|route| &route.own) {
                if on != index {
                    continue;
                }
                let at = if grid.horizontal {
                    (
                        crossing / (routed.columns - 1),
                        crossing % (routed.columns - 1) + 1,
                    )
                } else {
                    (crossing % routed.columns, crossing / routed.columns + 1)
                };
                if let Some(wires) = over.get_mut(&at) {
                    let first = wires.iter().find(|(other, _)| *other == net).copied();
                    if let Some(first) = first {
                        wires.remove(&first);
                        rides += 1;
                    }
                }
            }
        }
        if index == routed.layers.iter().position(|grid| grid.routed).unwrap() {
            assert!(rides > 0, "no net runs on from a landing of its own");
        }
        let usage: u64 = over.values().map(|wires| wires.len() as u64).sum();
        assert!(usage > 0);
        assert_eq!(used.usage, usage, "{}", used.name);
        assert_eq!(
            used.capacity,
            grid.capacity
                .iter()
                .map(|tracks| u64::from(*tracks))
                .sum::<u64>()
        );
        // No crossing has more wires than the layer has tracks across a
        // grid cell, whatever the global routes left of them
        let most = over.values().map(|wires| wires.len()).max().unwrap_or(0);
        let pitch = built.lef.layers[layer].pitch;
        let pitch = if grid.horizontal { pitch.1 } else { pitch.0 };
        let pitch = (pitch * design.dbu as f64).round() as i64;
        assert!(
            most as i64 <= routed.side / pitch + 1,
            "{most} wires over a crossing"
        );
        assert!(used.fullest > 0.0);
        assert_eq!(used.over == 0, used.beyond == 0);
        assert_eq!(used.over == 0, used.fullest <= 1.0);
    }
    // The report says the same
    let text = wired.text(design, &routed);
    for used in &uses {
        assert!(
            text.lines().any(|line| {
                let words: Vec<&str> = line.split_whitespace().collect();
                words.len() == 6
                    && words[0] == used.name
                    && words[1] == used.usage.to_string()
                    && words[2] == used.capacity.to_string()
                    && words[3] == used.over.to_string()
                    && words[4] == used.beyond.to_string()
            }),
            "{} is not in the report",
            used.name
        );
    }
}

#[test]
fn a_net_in_the_way_keeps_the_wires_of_the_pins_joined_before() {
    // The nets with many pins all over the design are in each other's
    // way: most of the times one is taken up, part of it stays
    let (built, wired) = wired_of(CHOICE);
    assert!(wired.reroutes > 0);
    assert!(
        wired.in_part > 0 && wired.in_part <= wired.reroutes,
        "{} of {} in part",
        wired.in_part,
        wired.reroutes
    );
    // What stayed and what was joined again are one net's wires like
    // any
    sound(&built, &wired);
}

/// What every drawn design must be, however its nets were taken up
/// and joined again: every net routed, every pin met once, the metal
/// of a net one piece from pin to pin and clear of other nets', and
/// the parts the nets were drawn in one for each pin joined
fn sound(built: &Built, wired: &Wired) {
    assert!(wired.violations.is_empty(), "{:?}", wired.violations);
    whole(built, wired);
}

/// Every net is routed, each as one tree of parts that meets all its
/// pins, whatever the rules say of the metal
fn whole(built: &Built, wired: &Wired) {
    let design = &built.placed.design;
    assert_eq!(wired.unrouted, Vec::<usize>::new());
    for (net, wiring) in wired.nets.iter().enumerate() {
        let Some(wiring) = wiring else {
            continue;
        };
        let name = &design.nets[net].name;
        let pins = design.nets[net].pins.len();
        let mut met: Vec<usize> = wiring.pins.iter().map(|pin| pin.pin).collect();
        met.sort_unstable();
        assert_eq!(met, (0..pins).collect::<Vec<_>>(), "{name}");
        let parts = wired.parts[net].as_ref().expect("its parts are known");
        let mut joined: Vec<usize> = parts.iter().map(|part| part.pin).collect();
        joined.sort_unstable();
        joined.dedup();
        assert_eq!((parts.len(), joined.len()), (pins - 1, pins - 1), "{name}");
        // The parts are the net's wires: nothing of them is missing
        // from it, and no pin is met by two
        let of_parts: usize = parts.iter().map(|part| part.wiring.pins.len()).sum();
        assert_eq!(of_parts, pins, "{name}");
        for part in parts {
            for via in &part.wiring.vias {
                assert!(wiring.vias.contains(via), "{name}");
            }
        }
    }
    assert!(in_one_piece(built, wired) > 100);
    // Each a tree: no way of a pin runs through another branch
    for (net, wiring) in wired.nets.iter().enumerate() {
        if wiring.is_some() {
            assert_eq!(rings(built, wired, net), [], "{}", design.nets[net].name);
        }
    }
    let (pairs, _, _) = apart(built, wired);
    assert!(pairs > 1000, "{pairs} pairs measured");
}

/// The pins of a net in the order its parts were laid
fn laid_order(wired: &Wired, net: usize) -> Vec<usize> {
    wired.parts[net]
        .iter()
        .flatten()
        .map(|part| part.pin)
        .collect()
}

#[test]
fn a_net_in_the_way_gives_up_only_the_parts_that_hang_on_what_is_in_the_way() {
    use skalp_place_route::asic::wiring::{wire_keeping, Keep};
    let (built, wired) = wired_of(CHOICE);
    let design = &built.placed.design;
    let routed = route(design, &built.lef, &RouteOptions::default()).expect("the nets route");
    sound(&built, &wired);
    // A net drawn in one go has its pins joined in one order, the same
    // every time. So has one of which only the last pins were taken up
    // and joined again. Where a pin in the middle was joined again and
    // later ones stayed, it comes after them. The order of one go is
    // had by drawing the net alone, among the wires of all the others.
    let mut many: Vec<usize> = (0..design.nets.len())
        .filter(|net| wired.nets[*net].is_some())
        .collect();
    many.sort_by_key(|net| (std::cmp::Reverse(design.nets[*net].pins.len()), *net));
    let out_of_order = many.iter().take(10).any(|&net| {
        let mut nets = wired.nets.clone();
        nets[net] = None;
        let keep = Keep {
            vias: wired.vias.clone(),
            nets,
            astray: vec![false; design.nets.len()],
            parts: wired.parts.clone(),
        };
        let alone = wire_keeping(
            design,
            &built.lef,
            &routed,
            &WiringOptions::default(),
            Some(&keep),
        )
        .expect("the wires are drawn");
        let (first, again) = (laid_order(&wired, net), laid_order(&alone, net));
        let sorted = |order: &[usize]| {
            let mut order = order.to_vec();
            order.sort_unstable();
            order
        };
        assert_eq!(sorted(&first), sorted(&again));
        first != again
    });
    assert!(
        out_of_order,
        "no net with many pins had a part in the middle joined again"
    );
}

#[test]
fn a_way_onto_every_pin_is_held_free_until_its_net_is_routed() {
    // A wire laid over every way onto a pin of a net not routed yet
    // has to go again when that net is. With one way onto each pin
    // held for its net, others cross it only where going round costs
    // more than crowding the net, and far fewer nets are taken up
    for source in [SHIFT, CHOICE] {
        let liberty = parse_liberty(LIBERTY).expect("the library parses");
        let clock_buffers = vec!["demo_sc__buf_4".to_string(), "demo_sc__buf_8".to_string()];
        let library = import_liberty_with(&liberty, &clock_buffers, &clock_buffers, &[])
            .expect("the library imports")
            .0;
        let built = build_on(library, lef(), source, None);
        let design = &built.placed.design;
        let routed = route(design, &built.lef, &RouteOptions::default()).expect("the nets route");
        let drawn = |hold: bool| {
            let options = WiringOptions {
                hold,
                ..WiringOptions::default()
            };
            wire(design, &built.lef, &routed, &options).expect("the wires are drawn")
        };
        let (free, held) = (drawn(false), drawn(true));
        assert!(free.reroutes > 0);
        assert!(
            2 * held.reroutes <= free.reroutes,
            "{} nets taken up with ways held, {} without",
            held.reroutes,
            free.reroutes
        );
        // Nothing that was held is left in the wires: they are the
        // nets' own, whole and apart, and no longer for it
        sound(&built, &held);
        let length = |wired: &Wired| wired.wire_um().iter().map(|(_, um)| um).sum::<f64>();
        assert!(length(&held) < 1.02 * length(&free));
    }
}

#[test]
fn a_kept_net_in_the_way_gives_up_only_a_part_too() {
    use skalp_place_route::asic::wiring::{wire_keeping, Keep};
    // Drawn with no way onto the pins held free for their nets, here
    // and below: held ways keep most nets out of each other's way.
    // And with every net kept to its plan: one that leaves it finds
    // room where it is in nobody's way
    let crowding = WiringOptions {
        hold: false,
        give_way: false,
        ..WiringOptions::default()
    };
    let (built, _) = wired_of(CHOICE);
    let design = &built.placed.design;
    let routed = route(design, &built.lef, &RouteOptions::default()).expect("the nets route");
    let wired = wire(design, &built.lef, &routed, &crowding).expect("the wires are drawn");
    // Every tenth net loses its wires and is drawn again among the
    // wires of the others. Drawn in another order than at first, some
    // take other ways and are in the way of nets that were kept.
    let mut nets = wired.nets.clone();
    for net in (5..nets.len()).step_by(10) {
        nets[net] = None;
    }
    let offered = (0..nets.len())
        .filter(|net| nets[*net].is_some() && design.nets[*net].pins.len() >= 2)
        .count();
    let run = |parts: Vec<Option<Vec<skalp_place_route::asic::wiring::Part>>>| {
        let keep = Keep {
            vias: wired.vias.clone(),
            nets: nets.clone(),
            astray: vec![false; design.nets.len()],
            parts,
        };
        wire_keeping(design, &built.lef, &routed, &crowding, Some(&keep))
            .expect("the wires are drawn")
    };
    // A kept net whose parts are not known is taken up whole the first
    // time it is in the way: of all the times a net was taken up, as
    // many as there are kept nets that lost their wires were whole
    let whole = run(Vec::new());
    let lost = offered - whole.kept;
    assert!(lost > 0, "no kept net was in the way");
    assert!(whole.in_part + lost <= whole.reroutes);
    // With their parts, more were taken up in part than that allows:
    // kept nets among them
    let again = run(wired.parts.clone());
    let lost = offered - again.kept;
    assert!(
        lost > 0 && again.in_part + lost > again.reroutes,
        "{} of {} in part, {lost} kept nets taken up",
        again.in_part,
        again.reroutes
    );
    sound(&built, &again);
    // The nets left alone have the very wires they had
    let same = (0..nets.len())
        .filter(|net| nets[*net].is_some() && again.nets[*net] == wired.nets[*net])
        .count();
    assert!(same >= again.kept);
}

#[test]
fn a_sparing_pass_takes_nets_up_only_as_often_as_it_has_nets_of_its_own() {
    use skalp_place_route::asic::wiring::{wire_keeping, Keep};
    // Crowded as above, and with one take-up allowed for each net
    let crowding = WiringOptions {
        hold: false,
        give_way: false,
        rounds: 1,
        ..WiringOptions::default()
    };
    let (built, _) = wired_of(CHOICE);
    let design = &built.placed.design;
    let routed = route(design, &built.lef, &RouteOptions::default()).expect("the nets route");
    let wired = wire(design, &built.lef, &routed, &crowding).expect("the wires are drawn");
    // One net loses its wires and is drawn again among the wires of the
    // others, which are kept
    let run = |net: usize, sparing: bool| {
        let mut nets = wired.nets.clone();
        nets[net] = None;
        let keep = Keep {
            vias: wired.vias.clone(),
            nets,
            astray: vec![false; design.nets.len()],
            parts: wired.parts.clone(),
        };
        let options = WiringOptions {
            sparing,
            ..crowding
        };
        wire_keeping(design, &built.lef, &routed, &options, Some(&keep))
            .expect("the wires are drawn")
    };
    // The first net that finds its way again only by taking up a net
    // that takes up another in turn. The pass may take nets up as often
    // as the whole design has nets, and all of them are routed
    let (net, plain) = (0..wired.nets.len())
        .filter(|net| wired.nets[*net].is_some() && design.nets[*net].pins.len() >= 2)
        .map(|net| (net, run(net, false)))
        .find(|(_, drawn)| drawn.reroutes > 1)
        .expect("a net that is in the way of two when drawn again");
    assert_eq!(plain.unrouted, Vec::<usize>::new());
    sound(&built, &plain);
    // Sparing, the pass may as often as it has nets to route itself:
    // once. After that wires block, and the net with no way among them
    // is left unrouted, for whoever tried the change to give it up
    let sparing = run(net, true);
    assert_eq!(sparing.reroutes, 1);
    assert_eq!(sparing.unrouted.len(), 1);
    assert!(sparing.kept >= plain.kept);
}

/// The nets with a wire or a via where their global route does not plan
/// one, and how many places were measured. Measured from the wires as
/// written: a net is planned in the grid cells its route passes, as
/// high in each as the route is there (the second routing layer at
/// least, which the way onto a pin needs, or the pin's own), and it may
/// use the cells beside those as high as they are.
fn beyond_their_plan(built: &Built, wired: &Wired, routed: &Routed) -> (Vec<usize>, usize) {
    let layer_of = |name: &str| {
        built
            .lef
            .layers
            .iter()
            .position(|l| l.name == name)
            .unwrap()
    };
    let lowest = wired
        .nets
        .iter()
        .flatten()
        .flat_map(|wiring| &wiring.segments)
        .map(|segment| segment.layer)
        .min()
        .expect("wires are drawn");
    let cell = |(x, y): (i64, i64)| {
        let column =
            ((x - routed.origin.0).div_euclid(routed.side)).clamp(0, routed.columns as i64 - 1);
        let row = ((y - routed.origin.1).div_euclid(routed.side)).clamp(0, routed.rows as i64 - 1);
        (column, row)
    };
    let mut measured = 0;
    let mut beyond = Vec::new();
    for (net, wiring) in wired.nets.iter().enumerate() {
        let (Some(wiring), Some(way)) = (wiring, &routed.nets[net]) else {
            continue;
        };
        let mut plan: std::collections::BTreeMap<(i64, i64), usize> = Default::default();
        let mut raise = |at: (i64, i64), layer: usize| {
            let high = plan.entry(at).or_insert(0);
            *high = (*high).max(layer);
        };
        for &(a, b) in &way.steps {
            for (layer, column, row) in [a, b] {
                raise((column as i64, row as i64), layer.max(lowest + 1));
            }
        }
        for met in &wiring.pins {
            let (column, row) = cell(met.at);
            for dc in -1..=1 {
                for dr in -1..=1 {
                    raise((column + dc, row + dr), met.layer.max(lowest + 1));
                }
            }
        }
        let planned = plan.clone();
        let allowed = |at: (i64, i64)| {
            let (column, row) = cell(at);
            (-1..=1)
                .flat_map(|dc| (-1..=1).map(move |dr| (column + dc, row + dr)))
                .filter_map(|beside| planned.get(&beside).copied())
                .max()
        };
        let mut within = true;
        let mut check = |at: (i64, i64), layer: usize| {
            within &= allowed(at).is_some_and(|high| layer <= high);
            measured += 1;
        };
        for segment in &wiring.segments {
            check(segment.from, segment.layer);
            check(segment.to, segment.layer);
        }
        for via in &wiring.vias {
            check(via.at, layer_of(wired.via_layer(via.via)) + 1);
        }
        if !within {
            beyond.push(net);
        }
    }
    (beyond, measured)
}

#[test]
fn wires_keep_to_the_layers_of_their_global_route() {
    let (built, wired) = wired();
    let design = &built.placed.design;
    let routed = route(design, &built.lef, &RouteOptions::default()).expect("the nets route");
    // The shift register has room: every net finds its way where its
    // global route goes
    assert!(wired.astray.is_empty(), "{:?}", wired.astray);
    let (beyond, measured) = beyond_their_plan(&built, &wired, &routed);
    let names: Vec<&str> = beyond
        .iter()
        .map(|&net| design.nets[net].name.as_str())
        .collect();
    assert!(beyond.is_empty(), "outside their global route: {names:?}");
    assert!(measured > 500, "{measured} places measured");
}

#[test]
fn a_net_taken_up_too_often_may_leave_its_plan() {
    let (built, _) = wired_of(CHOICE);
    let routed =
        route(&built.placed.design, &built.lef, &RouteOptions::default()).expect("the nets route");
    // Nets that take each other up in turn are not let go early here:
    // only how often a net was taken up counts
    let patient = WiringOptions {
        give_way: false,
        ..WiringOptions::default()
    };
    let patient =
        wire(&built.placed.design, &built.lef, &routed, &patient).expect("the wires are drawn");
    // With eight rounds no net of this design is taken up so often
    // that it is let go: all keep to their plans
    assert!(patient.reroutes > 0);
    assert!(patient.astray.is_empty(), "{:?}", patient.astray);
    assert_eq!(
        beyond_their_plan(&built, &patient, &routed).0,
        Vec::<usize>::new()
    );

    // With one round a net that another took up once is free of its
    // plan the next time it is routed: some then find their way
    // outside it, and they are the ones reported
    let options = WiringOptions {
        rounds: 1,
        give_way: false,
        ..WiringOptions::default()
    };
    let wired =
        wire(&built.placed.design, &built.lef, &routed, &options).expect("the wires are drawn");
    let (beyond, _) = beyond_their_plan(&built, &wired, &routed);
    assert!(!beyond.is_empty(), "no net left its plan");
    // Each of them found its way near its own stretch of its global
    // route, on a layer above its plan's: none had to be searched for
    // over the whole chip (111 searches were, when a net let go was
    // searched for there at once)
    assert_eq!(wired.searched_anywhere, 0);
    for net in &beyond {
        assert!(
            wired.astray.contains(net),
            "{} is outside its global route and not reported",
            built.placed.design.nets[*net].name
        );
    }
    // Only nets that were routed more than once are let go
    assert!(wired.astray.len() <= wired.reroutes);

    // Their wires are as sound as any: every net in one piece from pin
    // to pin, and no metal too near another net's
    assert_eq!(wired.unrouted, Vec::<usize>::new());
    assert!(wired.violations.is_empty(), "{:?}", wired.violations);
    assert!(wired.violations.is_empty(), "{:?}", wired.violations);
    assert!(in_one_piece(&built, &wired) > 100);
    let (pairs, _, _) = apart(&built, &wired);
    assert!(pairs > 1000, "{pairs} pairs measured");
}

#[test]
fn a_net_taken_up_by_one_it_took_up_may_leave_its_plan_at_once() {
    let (built, _) = wired_of(CHOICE);
    let design = &built.placed.design;
    let routed = route(design, &built.lef, &RouteOptions::default()).expect("the nets route");
    let drawn = |give_way: bool| {
        let options = WiringOptions {
            give_way,
            ..WiringOptions::default()
        };
        wire(design, &built.lef, &routed, &options).expect("the wires are drawn")
    };
    // Two nets that do not both fit where they meet inside their plans
    // take each other up in turn, and every turn may take up others.
    // Kept to their plans until each has been taken up eight times,
    // none of this design's nets leaves its plan
    let turns = drawn(false);
    assert!(turns.reroutes > 0);
    assert!(turns.astray.is_empty(), "{:?}", turns.astray);
    // Free to go where there is room the first time one is taken up by
    // a net it took up itself, some do, and fewer nets are taken up
    let yielding = drawn(true);
    assert!(
        4 * yielding.reroutes <= 3 * turns.reroutes,
        "{} nets taken up giving way, {} taking turns",
        yielding.reroutes,
        turns.reroutes
    );
    assert!(!yielding.astray.is_empty());
    // ... near their own stretches of their global routes, with no
    // search over the whole chip
    assert_eq!(yielding.searched_anywhere, 0);
    // Only a net that was taken up is let go, and those outside their
    // plans are the ones reported
    assert!(yielding.astray.len() <= yielding.reroutes);
    let (beyond, _) = beyond_their_plan(&built, &yielding, &routed);
    for net in &beyond {
        assert!(
            yielding.astray.contains(net),
            "{} is outside its global route and not reported",
            design.nets[*net].name
        );
    }
    // Their wires are as sound as any, and no longer
    sound(&built, &yielding);
    let length = |wired: &Wired| wired.wire_um().iter().map(|(_, um)| um).sum::<f64>();
    assert!(length(&yielding) < 1.01 * length(&turns));
}

/// How far along its wire each pin of a net is from the net's driver
/// (the first of `ends`), in database units: from point to point, so
/// without the half width a drawn piece reaches beyond each of its ends
/// (`beyond` gives the two together for a layer)
fn along(
    wire: &skalp_place_route::asic::wires::LaidWire,
    beyond: impl Fn(usize) -> i64,
) -> Vec<f64> {
    let mut far = vec![f64::NAN; wire.ends.len() + wire.joints];
    far[0] = 0.0;
    for link in &wire.links {
        let length: f64 = link
            .runs
            .iter()
            .map(|run| {
                let ends = if wire.drawn && run.to != run.from {
                    beyond(run.layer)
                } else {
                    0
                };
                run.weight * ((run.to - run.from).abs() - ends) as f64
            })
            .sum();
        far[link.to] = far[link.from] + length;
    }
    far.truncate(wire.ends.len());
    far
}

/// How much of a design's wire is drawn twice: vias of one net that
/// are the same via at the same point, and the length of wire of one
/// net that lies on other wire of the net along the same line
fn drawn_twice(wired: &Wired) -> (usize, i64) {
    let (mut vias, mut length) = (0, 0);
    for wiring in wired.nets.iter().flatten() {
        for (i, a) in wiring.vias.iter().enumerate() {
            vias += wiring.vias[i + 1..].iter().filter(|b| *b == a).count();
        }
        for (i, a) in wiring.segments.iter().enumerate() {
            for b in &wiring.segments[i + 1..] {
                if a.layer != b.layer {
                    continue;
                }
                let flat = |s: &skalp_place_route::asic::wiring::Segment| s.from.1 == s.to.1;
                let upright = |s: &skalp_place_route::asic::wiring::Segment| s.from.0 == s.to.0;
                if flat(a) && flat(b) && a.from.1 == b.from.1 {
                    let lo = a.from.0.min(a.to.0).max(b.from.0.min(b.to.0));
                    let hi = a.from.0.max(a.to.0).min(b.from.0.max(b.to.0));
                    length += (hi - lo).max(0);
                } else if upright(a) && upright(b) && a.from.0 == b.from.0 {
                    let lo = a.from.1.min(a.to.1).max(b.from.1.min(b.to.1));
                    let hi = a.from.1.max(a.to.1).min(b.from.1.max(b.to.1));
                    length += (hi - lo).max(0);
                }
            }
        }
    }
    (vias, length)
}

#[test]
fn a_pin_is_as_far_from_its_driver_along_the_wire_as_its_global_route_has_it() {
    let (built, wired) = wired_of(CHOICE);
    let design = &built.placed.design;
    let lef = &built.lef;
    let routed = route(design, lef, &RouteOptions::default()).expect("the nets route");
    let terminals = skalp_place_route::asic::Terminals::of(design, lef);
    let planned = routed.wires(design, lef, &terminals);
    let drawn = wired.wires(design, lef);
    let (mut pins, mut sum) = (0, (0.0, 0.0));
    for n in 0..design.nets.len() {
        let (Some(planned), Some(drawn)) = (&planned[n], &drawn[n]) else {
            continue;
        };
        assert_eq!(planned.ends, drawn.ends);
        let beyond = |layer: usize| 2 * (design.to_dbu(lef.layers[layer].width) / 2);
        let (planned, drawn) = (along(planned, beyond), along(drawn, beyond));
        for k in 1..planned.len() {
            pins += 1;
            sum = (sum.0 + planned[k], sum.1 + drawn[k]);
            let more = drawn[k] - planned[k];
            // A drawn wire may leave its route's grid cells by one to
            // either side and come back, here and there: a few grid
            // cells' sides. Much more than that, and the pin hangs on
            // another branch than the one planned for it (joined
            // nearest first from any pin, pins here are up to twelve
            // sides further from their driver than planned).
            assert!(
                more <= 6.0 * routed.side as f64,
                "pin {k} of {} is {} from its driver along the wire, {} along its global route",
                design.nets[n].name,
                drawn[k],
                planned[k]
            );
        }
    }
    assert!(pins > 100, "{pins} pins");
    // A way that leads over what is drawn of its net already draws
    // nothing there again
    assert_eq!(drawn_twice(&wired), (0, 0));
    // And all together no further than planned, within a hundredth
    assert!(sum.1 <= 1.01 * sum.0, "{} drawn, {} planned", sum.1, sum.0);
}

#[test]
fn no_net_encloses_a_space_smaller_than_its_layer_allows() {
    let (built, wired) = wired();
    let design = &built.placed.design;
    let lef = &built.lef;
    assert_eq!(
        lef.layers
            .iter()
            .map(|l| (l.name.as_str(), l.min_enclosed_area))
            .collect::<Vec<_>>(),
        [
            ("li1", None),
            ("met1", Some(0.14)),
            ("met2", Some(0.14)),
            ("met3", None)
        ]
    );
    let mut rings = 0;
    for n in 0..design.nets.len() {
        if wired.nets[n].is_none() {
            continue;
        }
        let mut by_layer: std::collections::BTreeMap<String, Vec<Box>> = Default::default();
        for (layer, rect) in metal_of(&built, &wired, n).shapes {
            by_layer.entry(layer).or_default().push(rect);
        }
        for (name, rects) in by_layer {
            let layer = lef.layers.iter().find(|l| l.name == name).unwrap();
            let Some(least) = layer.min_enclosed_area else {
                continue;
            };
            // The plane cut at every edge of the net's metal, with a
            // border beyond it. Free cells side by side are one space;
            // the space of the border's corner is the outside.
            let cuts = |edges: Vec<i64>| {
                let mut at = edges;
                at.sort_unstable();
                at.dedup();
                at.insert(0, at[0] - 10);
                at.push(at[at.len() - 1] + 10);
                at
            };
            let xs = cuts(rects.iter().flat_map(|r| [r.0, r.2]).collect());
            let ys = cuts(rects.iter().flat_map(|r| [r.1, r.3]).collect());
            let (wide, tall) = (xs.len() - 1, ys.len() - 1);
            let metal = |column: usize, row: usize| {
                rects.iter().any(|r| {
                    r.0 <= xs[column]
                        && r.2 >= xs[column + 1]
                        && r.1 <= ys[row]
                        && r.3 >= ys[row + 1]
                })
            };
            let free: Vec<bool> = (0..wide * tall)
                .map(|cell| !metal(cell % wide, cell / wide))
                .collect();
            let mut sets: Vec<usize> = (0..wide * tall).collect();
            for cell in 0..wide * tall {
                if !free[cell] {
                    continue;
                }
                if cell % wide + 1 < wide && free[cell + 1] {
                    let (a, b) = (find(&mut sets, cell), find(&mut sets, cell + 1));
                    sets[a] = b;
                }
                if cell + wide < wide * tall && free[cell + wide] {
                    let (a, b) = (find(&mut sets, cell), find(&mut sets, cell + wide));
                    sets[a] = b;
                }
            }
            let outside = find(&mut sets, 0);
            let mut area: std::collections::BTreeMap<usize, (i64, i64, i64)> = Default::default();
            for (cell, &is_free) in free.iter().enumerate() {
                let space = find(&mut sets, cell);
                if is_free && space != outside {
                    let (column, row) = (cell % wide, cell / wide);
                    let entry = area.entry(space).or_insert((0, xs[column], ys[row]));
                    entry.0 += (xs[column + 1] - xs[column]) * (ys[row + 1] - ys[row]);
                }
            }
            for (um2, x, y) in area.into_values() {
                rings += 1;
                let um2 = um2 as f64 / (design.dbu as f64 * design.dbu as f64);
                assert!(
                    um2 >= least,
                    "net {} encloses {um2} um2 of {name} at ({x}, {y}), less than {least}",
                    design.nets[n].name
                );
            }
        }
    }
    // Spaces large enough to stay open may or may not occur
    let _ = rings;
}

#[test]
fn the_lef_gives_spacing_rules_and_vias() {
    let lef = lef();
    let met1 = lef.layers.iter().find(|l| l.name == "met1").unwrap();
    assert_eq!(met1.spacing.least(), 0.14);
    assert_eq!(met1.spacing.between(0.14, 0.0), 0.14);
    assert_eq!(met1.spacing.between(0.48, 100.0), 0.14);
    assert_eq!(met1.spacing.between(3.0, 0.0), 0.28);
    // A plain SPACING is a table of one entry
    let li1 = lef.layers.iter().find(|l| l.name == "li1").unwrap();
    assert_eq!(li1.spacing.between(5.0, 5.0), 0.17);
    let via = &lef.vias["M1M2_PR"];
    assert!(via.default);
    let layers: Vec<&str> = via.shapes.iter().map(|(layer, _)| layer.as_str()).collect();
    assert_eq!(layers, ["met1", "via", "met2"]);
    let (_, cut) = &via.shapes[1];
    assert_eq!(
        (cut.x0, cut.y0, cut.x1, cut.y1),
        (-0.075, -0.075, 0.075, 0.075)
    );
    assert!(lef.vias.contains_key("L1M1_PR") && lef.vias.contains_key("M2M3_PR"));
}

#[test]
fn the_routed_def_carries_the_wires_and_reads_back() {
    let (built, wired) = wired();
    let design = &built.placed.design;
    let text = def::write_routed_def(design, &wired);
    let routed = text.matches("+ ROUTED").count();
    // Every wired net, and the power nets' own
    let wired_nets = wired.nets.iter().flatten().count();
    let power = design.power.as_ref().map_or(0, |grid| grid.nets.len());
    assert_eq!(routed, wired_nets + power, "{routed} routed nets");
    assert!(text.contains(" L1M1_PR") && text.contains(" M1M2_PR"));
    // The same design comes back: the wires are skipped by this reader
    let back = def::read_def(&text, "routed.def", &built.lef).expect("the routed DEF reads");
    assert_eq!(back.nets.len(), design.nets.len());
    for (a, b) in back.nets.iter().zip(&design.nets) {
        assert_eq!(a.name, b.name);
        assert_eq!(a.pins, b.pins);
    }
    // Without wires the DEF is the placed one
    assert_eq!(def::write_def(&back), def::write_def(design));
}

/// The metal of the cells' own layer under each cell pin's via, as
/// (net, pin of the net, the via's name, the pad)
fn pads_on_pins(built: &Built, wired: &Wired) -> Vec<(usize, usize, String, Box)> {
    let design = &built.placed.design;
    let lef = &built.lef;
    let mut pads = Vec::new();
    for (net, wiring) in wired.nets.iter().enumerate() {
        let Some(wiring) = wiring else {
            continue;
        };
        for met in &wiring.pins {
            if !matches!(design.nets[net].pins[met.pin], NetPin::Cell { .. }) {
                continue;
            }
            let layer = &lef.layers[met.layer].name;
            let via = wiring
                .vias
                .iter()
                .find(|via| {
                    via.at == met.at
                        && lef.vias[&wired.vias[via.via]]
                            .shapes
                            .iter()
                            .any(|(on, _)| on == layer)
                })
                .unwrap_or_else(|| {
                    panic!("no via on pin {} of {}", met.pin, design.nets[net].name)
                });
            let name = wired.vias[via.via].clone();
            let (_, r) = lef.vias[&name]
                .shapes
                .iter()
                .find(|(on, _)| on == layer)
                .expect("the via has metal on the pin's layer");
            pads.push((
                net,
                met.pin,
                name,
                (
                    met.at.0 + design.to_dbu(r.x0),
                    met.at.1 + design.to_dbu(r.y0),
                    met.at.0 + design.to_dbu(r.x1),
                    met.at.1 + design.to_dbu(r.y1),
                ),
            ));
        }
    }
    pads
}

/// The rectangles of a cell pin where its cell is placed
fn pin_metal(built: &Built, net: usize, pin: usize) -> Vec<Box> {
    let design = &built.placed.design;
    let NetPin::Cell { component, pin } = &design.nets[net].pins[pin] else {
        panic!("a cell's pin");
    };
    built.lef.macros[&design.components[*component].cell].pins[pin]
        .shapes
        .iter()
        .map(|(_, rect)| placed(design, *component, rect))
        .collect()
}

// A PDK may define several vias between two layers that differ in how
// their pads lie (gf180mcu: 0.38 by 0.26 um and 0.26 by 0.38 um on the
// first metal, where the cells' pins are strips 0.365 um wide). The one
// that reaches least across the tracks is the router's first choice,
// and a pin that one does not fit in takes another.
#[test]
fn a_pin_too_small_for_one_via_takes_another() {
    // A second via whose pad on the cells' layer is longer than any pin
    // (0.80 um; the pins are 0.68 um long), as wide across the tracks as
    // the fixture's own, and before it by name: the first choice
    let tall = "VIA L1M1_A DEFAULT\n  LAYER li1 ;\n    RECT -0.085 -0.4 0.085 0.4 ;\n  LAYER mcon ;\n    \
                RECT -0.085 -0.085 0.085 0.085 ;\n  LAYER met1 ;\n    RECT -0.145 -0.115 0.145 0.115 ;\n\
                END L1M1_A\n\n";
    let at = LEF.find("VIA L1M1_PR DEFAULT").expect("the fixture's via");
    let both = format!("{}{tall}{}", &LEF[..at], &LEF[at..]);
    let (built, wired) = wired_on(&both, SHIFT);
    sound(&built, &wired);
    let pads = pads_on_pins(&built, &wired);
    assert!(pads.len() > 300, "{} pins", pads.len());
    for (net, pin, via, pad) in &pads {
        assert_eq!(via, "L1M1_PR");
        let metal = pin_metal(&built, *net, *pin);
        assert!(
            metal.iter().any(|rect| inside(*pad, *rect)),
            "{pad:?} {metal:?}"
        );
    }
}

// A pin may be too small for the pad of any via (IHP's sg13g2 draws pins
// 0.16 um wide, narrower than a cut's 0.19 um, and others 0.275 by 0.26
// um for a pad of 0.29 by 0.21). The cut then stands inside the pin and
// the pad reaches beyond it, as metal of the net that keeps its distance
// from everything else on the cells' layer.
#[test]
fn a_pin_too_small_for_any_pad_is_met_by_a_via_whose_pad_reaches_beyond_it() {
    // The fixture's via replaced by one whose pad on the cells' layer is
    // longer than any pin (0.80 um; the pins are 0.68 um long): it is
    // the only way onto them
    let tall = "VIA L1M1_A DEFAULT\n  LAYER li1 ;\n    RECT -0.085 -0.4 0.085 0.4 ;\n  LAYER mcon ;\n    \
                RECT -0.085 -0.085 0.085 0.085 ;\n  LAYER met1 ;\n    RECT -0.145 -0.115 0.145 0.115 ;\n\
                END L1M1_A";
    let at = LEF.find("VIA L1M1_PR DEFAULT").expect("the fixture's via");
    let end = LEF[at..].find("END L1M1_PR").expect("the via ends") + at + "END L1M1_PR".len();
    let alone = format!("{}{tall}{}", &LEF[..at], &LEF[end..]);
    let (built, wired) = wired_on(&alone, SHIFT);
    sound(&built, &wired);
    let design = &built.placed.design;
    let pads = pads_on_pins(&built, &wired);
    assert!(pads.len() > 300, "{} pins", pads.len());
    // The metal of every cell's pin on the cells' layer, with its net
    let mut metal: Vec<(usize, Box)> = Vec::new();
    for (net, wires) in design.nets.iter().enumerate() {
        for (pin, of) in wires.pins.iter().enumerate() {
            if matches!(of, NetPin::Cell { .. }) {
                metal.extend(pin_metal(&built, net, pin).into_iter().map(|r| (net, r)));
            }
        }
    }
    // (the fixture's SPACING on that layer)
    let spacing = design.to_dbu(0.17);
    let cut = design.to_dbu(0.085);
    for (net, pin, via, pad) in &pads {
        assert_eq!(via, "L1M1_A");
        let own = pin_metal(&built, *net, *pin);
        // The pad fits in no rectangle of the pin; the cut lies in one
        assert!(!own.iter().any(|rect| inside(*pad, *rect)), "{pad:?}");
        let middle = ((pad.0 + pad.2) / 2, (pad.1 + pad.3) / 2);
        let hole = (
            middle.0 - cut,
            middle.1 - cut,
            middle.0 + cut,
            middle.1 + cut,
        );
        assert!(
            own.iter().any(|rect| inside(hole, *rect)),
            "{hole:?} {own:?}"
        );
        // and what reaches beyond keeps the layer's spacing from the
        // pins of every other net
        for (other, rect) in &metal {
            if other == net {
                continue;
            }
            let apart = (rect.0 - pad.2)
                .max(pad.0 - rect.2)
                .max(rect.1 - pad.3)
                .max(pad.1 - rect.3);
            assert!(
                apart >= spacing,
                "{} at {pad:?}: {} at {rect:?}",
                design.nets[*net].name,
                design.nets[*other].name
            );
        }
    }
    // from one another too
    for (a, (net, _, _, pad)) in pads.iter().enumerate() {
        for (other, _, _, rect) in &pads[a + 1..] {
            if other == net {
                continue;
            }
            let apart = (rect.0 - pad.2)
                .max(pad.0 - rect.2)
                .max(rect.1 - pad.3)
                .max(pad.1 - rect.3);
            assert!(apart >= spacing, "{pad:?} {rect:?}");
        }
    }
}

// A pin drawn as a polygon comes as several rectangles in the LEF, and
// a via's pad may fit in none of them alone but where they lie together
// (gf180mcu: strips of the first metal 0.23 um wide, a pad of 0.26 um).
#[test]
fn a_via_stands_where_the_rectangles_of_a_pin_lie_together() {
    // Every pin cut along into strips of 0.10 um: the via's pad on that
    // layer is 0.17 um square
    let strips = with_pins(|[x0, y0, x1, y1]| {
        let count = ((y1 - y0) / 0.1).round() as usize;
        (0..count)
            .map(|i| {
                let top = if i + 1 == count {
                    y1
                } else {
                    y0 + 0.1 * (i + 1) as f64
                };
                [x0, y0 + 0.1 * i as f64, x1, top]
            })
            .collect()
    });
    let (built, wired) = wired_on(&strips, SHIFT);
    let dbu = |um: f64| built.placed.design.to_dbu(um);
    sound(&built, &wired);
    let pads = pads_on_pins(&built, &wired);
    assert!(pads.len() > 300, "{} pins", pads.len());
    for (net, pin, _, pad) in &pads {
        let metal = pin_metal(&built, *net, *pin);
        assert!(metal.len() >= 6, "{metal:?}");
        // No strip holds the pad, and the strips together do: they
        // touch, so their outline is one rectangle
        assert!(metal.iter().all(|rect| rect.3 - rect.1 < dbu(0.17)));
        let outline = metal.iter().fold(metal[0], |a, b| {
            (a.0.min(b.0), a.1.min(b.1), a.2.max(b.2), a.3.max(b.3))
        });
        let covered: i64 = metal.iter().map(|r| (r.2 - r.0) * (r.3 - r.1)).sum();
        assert_eq!(covered, (outline.2 - outline.0) * (outline.3 - outline.1));
        assert!(inside(*pad, outline), "{pad:?} {outline:?}");
    }
}

// A pin no track of the lowest routing layer passes over is reached
// through two vias, one on the other. Nothing of the net lies on the
// layer between them but their two pads, which may be less metal than
// that layer wants a shape to be (gf180mcu: 0.28 by 0.38 um, of
// 0.1444 um2 wanted). The way then carries metal that makes them enough.
#[test]
fn two_vias_on_each_other_carry_the_metal_their_layer_wants() {
    // The second pin of every cell (and every third after it) 0.20 um
    // long between two tracks of the first routing layer (they lie
    // 0.34 um apart from 0.17 um, in every row), and that layer
    // wanting 0.12 um2: the two pads cover 0.0832 um2. No two such pins
    // lie beside each other, also where a cell is mirrored
    let short = with_pins(|[x0, y0, x1, y1]| {
        let column = ((x0 + x1) / 2.0 / 0.46).floor() as usize;
        if column % 3 == 1 {
            vec![[x0, 1.26, x1, 1.46]]
        } else {
            vec![[x0, y0, x1, y1]]
        }
    })
    .replace("AREA 0.083 ;", "AREA 0.12 ;");
    assert!(short.contains("AREA 0.12 ;"));
    let (built, wired) = wired_on(&short, SHIFT);
    let design = &built.placed.design;
    whole(&built, &wired);
    let met1 = built
        .lef
        .layers
        .iter()
        .position(|layer| layer.name == "met1")
        .expect("the fixture's first routing layer");
    let least = (0.12 * (design.dbu * design.dbu) as f64).ceil() as i64;
    // Between two tracks: 0.17 um from the one below
    let between = |y: i64| (y - design.to_dbu(0.17)).rem_euclid(design.to_dbu(0.34)) != 0;
    let mut pads: Vec<(i64, i64, i64, i64)> = Vec::new();
    for wiring in wired.nets.iter().flatten() {
        // The cells' pins, not the ports
        for met in wiring
            .pins
            .iter()
            .filter(|met| met.layer + 1 == met1 && between(met.at.1))
        {
            let here: Vec<&str> = wiring
                .vias
                .iter()
                .filter(|via| via.at == met.at)
                .map(|via| wired.vias[via.via].as_str())
                .collect();
            assert!(
                here == ["L1M1_PR", "M1M2_PR"] || here == ["M1M2_PR", "L1M1_PR"],
                "{:?} {here:?}",
                met.at
            );
            // The metal with the two pads on it: one rectangle that
            // holds both and is large enough
            let pad = (
                met.at.0 - design.to_dbu(0.16),
                met.at.1 - design.to_dbu(0.13),
                met.at.0 + design.to_dbu(0.16),
                met.at.1 + design.to_dbu(0.13),
            );
            assert!(
                wiring.patches.iter().any(|(layer, rect)| {
                    *layer == met1
                        && inside(pad, *rect)
                        && (rect.2 - rect.0) * (rect.3 - rect.1) >= least
                }),
                "{:?} {:?}",
                met.at,
                wiring.patches
            );
            pads.push(pad);
        }
    }
    let stacks = pads.len();
    // The fixture's cells are drawn for 0.083 um2, which a via down
    // onto a pin under a track covers: with more wanted, some of those
    // find no room to be lengthened after their net is routed. That is
    // all the checker finds, and none of it at two vias on each other
    for violation in &wired.violations {
        assert!(
            violation.kind == ViolationKind::Area
                && violation.layer == "met1"
                && !pads.iter().any(|pad| inside(violation.at, *pad)),
            "{violation:?}"
        );
    }
    assert!(stacks > 100, "{stacks} pins reached through two vias");
}

#[test]
fn a_way_that_begins_on_two_vias_does_not_come_back_under_them() {
    // The first pin of every cell (and every third after it) 0.20 um
    // long between two tracks of the first routing layer, near the top
    // of the cell: reached through two vias on each other, whose pad
    // between them is on no place of the grid. A net's first way
    // begins on its driver's two vias, on the layer above; coming down
    // again beside them and along the track through where they stand,
    // it would meet their pad and close a ring
    let short = with_pins(|[x0, y0, x1, y1]| {
        let column = ((x0 + x1) / 2.0 / 0.46).floor() as usize;
        if column.is_multiple_of(3) {
            vec![[x0, 1.60, x1, 1.80]]
        } else {
            vec![[x0, y0, x1, y1]]
        }
    });
    let (built, wired) = wired_on(&short, SHIFT);
    // No net left out, every net one piece and a tree
    assert!(wired.nets.iter().all(Option::is_some));
    whole(&built, &wired);
    assert_eq!(wired.violations, Vec::new());
    // and no wire of the layer between two such vias through the spot
    // they stand on, however near its middle line passes
    let design = &built.placed.design;
    let met1 = built
        .lef
        .layers
        .iter()
        .position(|layer| layer.name == "met1")
        .expect("the fixture's first routing layer");
    let half = design.to_dbu(built.lef.layers[met1].width) / 2;
    // Between two tracks: 0.17 um from the one below (two vias on a
    // track are a place of the grid, where a wire may begin)
    let between = |y: i64| (y - design.to_dbu(0.17)).rem_euclid(design.to_dbu(0.34)) != 0;
    let mut stacks = 0;
    for wiring in wired.nets.iter().flatten() {
        for met in wiring
            .pins
            .iter()
            .filter(|met| met.layer + 1 == met1 && between(met.at.1))
        {
            let above = wiring
                .vias
                .iter()
                .filter(|via| via.at == met.at)
                .any(|via| wired.vias[via.via] == "M1M2_PR");
            if !above {
                continue;
            }
            stacks += 1;
            for segment in wiring.segments.iter().filter(|s| s.layer == met1) {
                let wire = (
                    segment.from.0.min(segment.to.0) - half,
                    segment.from.1.min(segment.to.1) - half,
                    segment.from.0.max(segment.to.0) + half,
                    segment.from.1.max(segment.to.1) + half,
                );
                assert!(
                    !inside((met.at.0, met.at.1, met.at.0, met.at.1), wire),
                    "{segment:?} through the two vias at {:?}",
                    met.at
                );
            }
        }
    }
    assert!(stacks > 100, "{stacks} pins reached through two vias");
}

/// The fixture's LEF with antenna rules: every routing layer 0.35 um
/// thick and allowed `limit` times a gate's area in the area of its
/// wires' sides (far more once a diffusion is on the metal), every
/// input pin a gate of 0.1 square microns and every output a diffusion
fn with_antenna_rules(limit: f64) -> String {
    LEF.replace(
        "  TYPE ROUTING ;",
        &format!(
            "  TYPE ROUTING ;\n  THICKNESS 0.35 ;\n  ANTENNADIFFSIDEAREARATIO PWL ( ( 0 {limit} ) \
             ( 0.01 {limit} ) ( 0.02 100000 ) ( 20 200000 ) ) ;"
        ),
    )
    .replace(
        "DIRECTION INPUT ;",
        "DIRECTION INPUT ;\n    ANTENNAGATEAREA 0.1 ;",
    )
    .replace(
        "DIRECTION OUTPUT ;",
        "DIRECTION OUTPUT ;\n    ANTENNADIFFAREA 0.4 ;",
    )
}

/// [`CHOICE`] wired on the fixture's library with antenna rules of
/// `limit`, its nets routed again for their gates or not
fn wired_under(limit: f64, antennas: bool) -> (Built, Wired) {
    wired_with_rules(&with_antenna_rules(limit), antennas)
}

/// [`CHOICE`] wired on a LEF text with antenna rules
fn wired_with_rules(lef_text: &str, antennas: bool) -> (Built, Wired) {
    let mut lef = Lef::default();
    lef.read_text(lef_text, "demo_sc.lef")
        .expect("the LEF reads");
    let lef = lef.finish().expect("the LEF is complete");
    let liberty = parse_liberty(LIBERTY).expect("the library parses");
    let clock_buffers = vec!["demo_sc__buf_4".to_string(), "demo_sc__buf_8".to_string()];
    let library = import_liberty_with(&liberty, &clock_buffers, &clock_buffers, &[])
        .expect("the library imports")
        .0;
    let built = build_on(library, lef, CHOICE, None);
    let design = &built.placed.design;
    let routed = route(design, &built.lef, &RouteOptions::default()).expect("the nets route");
    let options = WiringOptions {
        antennas,
        ..Default::default()
    };
    let wired = wire(design, &built.lef, &routed, &options).expect("the wires are drawn");
    (built, wired)
}

#[test]
fn a_gate_with_too_much_of_a_layers_metal_on_it_is_found() {
    use skalp_place_route::asic::antenna;
    // Wires drawn with no regard for the rules
    let (built, wired) = wired_under(150.0, false);
    let design = &built.placed.design;
    assert_eq!((wired.for_antennas, &wired.antennas_left), (0, &Vec::new()));
    let found = antenna::check(design, &built.lef, &wired);
    assert!(found.rules);
    // Every input pin of a cell is a gate
    let gates = design
        .nets
        .iter()
        .enumerate()
        .filter(|(net, _)| wired.nets[*net].is_some())
        .flat_map(|(_, net)| &net.pins)
        .filter(|pin| match pin {
            NetPin::Cell { component, pin } => {
                let cell = &built.lef.macros[&design.components[*component].cell];
                cell.pins.get(pin).is_some_and(|p| p.gate_area > 0.0)
            }
            NetPin::Port(_) => false,
        })
        .count();
    assert_eq!(found.gates, gates);
    assert!(!found.findings.is_empty());
    for finding in &found.findings {
        // The rule is one of the sides of a routing layer's metal, and
        // is 150 only while no diffusion is on the metal. That is so on
        // every layer for a net of an input port; a net a cell drives
        // is found only on a layer below the one that joins the gate
        // to its driver, whose output would allow a thousand times more
        assert!(finding.sides, "{finding:?}");
        assert_eq!(finding.limit, 150.0, "{finding:?}");
        assert!(finding.ratio > finding.limit, "{finding:?}");
        let net = &design.nets[finding.net];
        assert_eq!(net.name, finding.name);
        // The gate is a pin of the net
        assert!(
            net.pins
                .iter()
                .any(|pin| matches!(pin, NetPin::Cell { component, pin }
                if design.components[*component].name == finding.component && *pin == finding.pin)),
            "{finding:?}"
        );
        // and its net has wires on the layer
        let layer = built
            .lef
            .layers
            .iter()
            .position(|layer| layer.name == finding.layer)
            .expect("a routing layer");
        let wiring = wired.nets[finding.net].as_ref().expect("it has wires");
        assert!(
            wiring.segments.iter().any(|segment| segment.layer == layer),
            "{finding:?}"
        );
    }
    // The clock's port is on nothing but gates
    assert!(found.findings.iter().any(|finding| {
        let pins = &design.nets[finding.net].pins;
        finding.name == "clk" && pins.iter().any(|pin| matches!(pin, NetPin::Port(_)))
    }));
    // The furthest over first
    assert!(found
        .findings
        .windows(2)
        .all(|pair| pair[0].ratio / pair[0].limit >= pair[1].ratio / pair[1].limit));
    // The report names each
    let text = found.text();
    for finding in &found.findings {
        assert!(text.contains(&finding.name) && text.contains(&finding.component));
    }
}

#[test]
fn a_net_with_too_much_of_a_layer_on_a_gate_is_routed_again_over_others() {
    use skalp_place_route::asic::antenna;
    let (built, plain) = wired_under(150.0, false);
    let design = &built.placed.design;
    let before = antenna::check(design, &built.lef, &plain);
    assert!(!before.findings.is_empty());
    // The same design with the router minding the rules: no gate is
    // left over, and the wires are as sound as before
    let (again, wired) = wired_under(150.0, true);
    let found = antenna::check(&again.placed.design, &again.lef, &wired);
    assert_eq!(found.findings, Vec::new());
    assert_eq!(found.gates, before.gates);
    assert!(wired.for_antennas > 0);
    assert_eq!(wired.antennas_left, Vec::<usize>::new());
    assert!(wired.nets.iter().all(Option::is_some));
    whole(&again, &wired);
    assert_eq!(wired.violations, Vec::new());
    // The nets found before have less of their layer now, and what was
    // taken off it lies on another
    let length = |wired: &Wired, net: usize, layer: usize| -> i64 {
        wired.nets[net]
            .as_ref()
            .expect("it has wires")
            .segments
            .iter()
            .filter(|segment| segment.layer == layer)
            .map(|s| (s.to.0 - s.from.0).abs() + (s.to.1 - s.from.1).abs())
            .sum()
    };
    let mut seen: Vec<(usize, usize)> = Vec::new();
    for finding in &before.findings {
        let layer = built
            .lef
            .layers
            .iter()
            .position(|layer| layer.name == finding.layer)
            .expect("a routing layer");
        if seen.contains(&(finding.net, layer)) {
            continue;
        }
        seen.push((finding.net, layer));
        assert!(
            length(&wired, finding.net, layer) < length(&plain, finding.net, layer),
            "{finding:?}"
        );
    }
    // With rules that nothing breaks the router does nothing for them
    let (_, loose) = wired_under(600.0, true);
    let (_, unminded) = wired_under(600.0, false);
    assert_eq!(loose.for_antennas, 0);
    assert_eq!(loose.nets, unminded.nets);
}

#[test]
fn routing_again_for_the_gates_costs_no_net_its_way() {
    use skalp_place_route::asic::antenna;
    // A rule tighter than every net can keep here: some find no way
    // with a layer kept free of them where they are too long on it.
    // Those have their wires without, and every net still has its own
    let (plain_built, plain) = wired_under(90.0, false);
    let before = antenna::check(&plain_built.placed.design, &plain_built.lef, &plain);
    let (built, wired) = wired_under(90.0, true);
    assert!(wired.for_antennas > 0);
    assert!(!wired.antennas_left.is_empty());
    assert!(wired.nets.iter().all(Option::is_some));
    whole(&built, &wired);
    assert_eq!(wired.violations, Vec::new());
    // The nets left are measured as they lie (one may happen to keep
    // the rule on its second way), and fewer gates are over
    // than with wires drawn with no regard for the rule
    let found = antenna::check(&built.placed.design, &built.lef, &wired);
    assert!(!found.findings.is_empty());
    assert!(
        found.findings.len() < before.findings.len(),
        "{} {}",
        found.findings.len(),
        before.findings.len()
    );
}

/// The fixture's LEF with rules for the area of a gate's metal: every
/// routing layer allowed `limit` times the gate's area with no diffusion
/// on the metal, either of each layer by itself (`ANTENNAAREARATIO`) or
/// of all the layers so far added up (`ANTENNACUMAREARATIO`, IHP's way)
fn with_area_rules(limit: f64, added_up: bool) -> String {
    let cum = if added_up { "CUM" } else { "" };
    LEF.replace(
        "  TYPE ROUTING ;",
        &format!(
            "  TYPE ROUTING ;\n  THICKNESS 0.35 ;\n  ANTENNA{cum}AREARATIO {limit} ;\n  \
             ANTENNA{cum}DIFFAREARATIO PWL ( ( 0 {limit} ) ( 0.01 {limit} ) ( 0.02 100000 ) \
             ( 20 200000 ) ) ;"
        ),
    )
    .replace(
        "DIRECTION INPUT ;",
        "DIRECTION INPUT ;\n    ANTENNAGATEAREA 0.1 ;",
    )
    .replace(
        "DIRECTION OUTPUT ;",
        "DIRECTION OUTPUT ;\n    ANTENNADIFFAREA 0.4 ;",
    )
}

#[test]
fn what_a_gate_bears_is_added_up_over_the_layers_where_the_rule_says_so() {
    use skalp_place_route::asic::antenna;
    const LIMIT: f64 = 20.0;
    // The same wires measured layer by layer, and with the layers added
    // up (the router moves no stretch for either here)
    let (built, wired) = wired_with_rules(&with_area_rules(LIMIT, false), false);
    let each = antenna::check(&built.placed.design, &built.lef, &wired);
    let (summed, again) = wired_with_rules(&with_area_rules(LIMIT, true), false);
    assert_eq!(again.nets, wired.nets);
    let sums = antenna::check(&summed.placed.design, &summed.lef, &again);
    assert!(!each.findings.is_empty() && !sums.findings.is_empty());
    assert!(each.findings.iter().all(|f| !f.cumulative && !f.sides));
    assert!(sums.findings.iter().all(|f| f.cumulative && !f.sides));
    assert_eq!(each.gates, sums.gates);
    // A gate over on one layer by itself is over there with the layers
    // below added, by no less
    for one in &each.findings {
        let all = sums
            .findings
            .iter()
            .find(|f| {
                (f.net, &f.component, &f.pin, &f.layer)
                    == (one.net, &one.component, &one.pin, &one.layer)
            })
            .unwrap_or_else(|| panic!("{one:?}"));
        assert!(all.ratio >= one.ratio - 1e-9, "{one:?} {all:?}");
    }
    // and some gate is over only once its layers are added up
    assert!(sums.findings.len() > each.findings.len());
    // On a gate's lowest layer of wires there is nothing to add: up a
    // net's layers the sum never falls
    let level = |name: &str| built.lef.layers.iter().position(|l| l.name == name);
    for a in &sums.findings {
        for b in &sums.findings {
            if (a.net, &a.component, &a.pin) == (b.net, &b.component, &b.pin)
                && level(&a.layer) < level(&b.layer)
            {
                assert!(a.ratio <= b.ratio + 1e-9, "{a:?} {b:?}");
            }
        }
    }
    // The report says which kind
    assert!(sums.text().contains("cumulative area ratio"));
    assert!(!each.text().contains("cumulative"));
    // Moving a stretch to another layer lowers no sum: the router does
    // not try, and reports the gates
    let (_, minded) = wired_with_rules(&with_area_rules(LIMIT, true), true);
    assert_eq!(minded.for_antennas, 0);
    assert_eq!(minded.nets, again.nets);
}

/// The fixture's LEF with rules that add up over the layers (see
/// [`with_area_rules`]) and an antenna diode two sites wide, and the
/// fixture's library with the diode's cell
fn with_a_diode(limit: f64) -> (String, String) {
    const MACRO: &str = "MACRO demo_sc__diode_2\n  CLASS CORE ANTENNACELL ;\n  FOREIGN \
        demo_sc__diode_2 ;\n  ORIGIN 0.000 0.000 ;\n  SIZE 0.920 BY 2.720 ;\n  SYMMETRY X Y R90 \
        ;\n  SITE demo_core ;\n  PIN DIODE\n    DIRECTION INPUT ;\n    USE SIGNAL ;\n    \
        ANTENNADIFFAREA 0.4 ;\n    PORT\n      LAYER li1 ;\n        RECT 0.145 0.650 0.315 1.330 \
        ;\n    END\n  END DIODE\n  PIN VGND\n    DIRECTION INOUT ;\n    USE GROUND ;\n    SHAPE \
        ABUTMENT ;\n    PORT\n      LAYER met1 ;\n        RECT 0.000 -0.240 0.920 0.240 ;\n    \
        END\n  END VGND\n  PIN VPWR\n    DIRECTION INOUT ;\n    USE POWER ;\n    SHAPE ABUTMENT \
        ;\n    PORT\n      LAYER met1 ;\n        RECT 0.000 2.480 0.920 2.960 ;\n    END\n  END \
        VPWR\nEND demo_sc__diode_2\n\n";
    const CELL: &str = "    cell (\"demo_sc__diode_2\") {\n        area : 2.5;\n        pin \
        (\"DIODE\") { direction : \"input\"; capacitance : 0.0009; }\n    }\n";
    let lef = with_area_rules(limit, true).replace("END LIBRARY", &format!("{MACRO}END LIBRARY"));
    let before = LIBERTY
        .find("    cell (\"demo_sc__conb_1\")")
        .expect("the fixture has its tie cell");
    let liberty = format!("{}{CELL}{}", &LIBERTY[..before], &LIBERTY[before..]);
    (lef, liberty)
}

/// [`CHOICE`] placed, routed and repaired on [`with_a_diode`]'s files,
/// the diode's cell read as one or not
fn routed_with_a_diode(limit: f64, named: bool) -> (Built, skalp_place_route::asic::Wires) {
    use skalp_place_route::asic::{self, TimingOptions};
    let (lef_text, liberty_text) = with_a_diode(limit);
    let mut lef = Lef::default();
    lef.read_text(&lef_text, "demo_sc.lef")
        .expect("the LEF reads");
    let lef = lef.finish().expect("the LEF is complete");
    let liberty = parse_liberty(&liberty_text).expect("the library parses");
    let clock_buffers = vec!["demo_sc__buf_4".to_string(), "demo_sc__buf_8".to_string()];
    let diodes = vec!["demo_sc__diode_*".to_string()];
    let kept = Kept {
        clock_buffers: &clock_buffers,
        delay_buffers: &[],
        diodes: if named { &diodes } else { &[] },
    };
    let library = import_liberty_keeping(&liberty, &clock_buffers, &kept)
        .expect("the library imports")
        .0;
    let mut built = build_on(library, lef, CHOICE, None);
    let options = TimingOptions {
        rules: Some(&built.rules),
        paths: 1,
        propagated: true,
        hold_short_of_ps: None,
        ..Default::default()
    };
    let wires = asic::route_and_repair(
        &mut built.netlist,
        &built.library,
        &built.lef,
        &mut built.placed,
        None,
        None,
        &built.constraints,
        &options,
        true,
    )
    .expect("the design routes");
    (built, wires)
}

#[test]
fn a_gate_no_other_way_relieves_gets_a_diode_beside_it() {
    use skalp_lir::tech_library::CellFunction;
    use skalp_place_route::asic::{antenna, check};
    const LIMIT: f64 = 20.0;
    // With no diode to put there, the gates that have borne too much
    // over the layers are found and stay (see
    // `what_a_gate_bears_is_added_up_over_the_layers_where_the_rule_says_so`)
    let (plain, wires) = routed_with_a_diode(LIMIT, false);
    assert_eq!(wires.antennas, None);
    let wired = wires.wired.as_ref().expect("the wires were drawn");
    let over = antenna::check(&plain.placed.design, &plain.lef, wired);
    assert!(over.findings.len() > 3, "{}", over.text());
    assert!(over.findings.iter().all(|f| f.cumulative));
    let cells = plain.netlist.cells.len();

    // With the library's diode: one beside each gate, or one for the
    // gates that are on the same metal
    let (built, wires) = routed_with_a_diode(LIMIT, true);
    let done = wires.antennas.as_ref().expect("the gates were measured");
    assert_eq!(done.over, over.over());
    assert!(done.rounds >= 1 && !done.no_room, "{done:?}");
    assert!(
        done.diodes >= 1 && done.diodes <= done.rounds * done.over,
        "{done:?}"
    );
    let design = &built.placed.design;
    let diodes: Vec<&skalp_lir::gate_netlist::Cell> = built
        .netlist
        .cells
        .iter()
        .filter(|cell| cell.function == Some(CellFunction::Diode))
        .collect();
    assert_eq!(diodes.len(), done.diodes);
    assert_eq!(built.netlist.cells.len(), cells + done.diodes);
    for diode in &diodes {
        // On a net, and on nothing else
        assert_eq!(
            (diode.inputs.len(), diode.outputs.len(), diode.clock),
            (1, 0, None)
        );
        assert_eq!(diode.cell_type, "demo_sc__diode_2");
    }
    // They stand in the rows like any cell, and the wires meet them
    assert_eq!(check::check(design, &built.lef), Vec::<String>::new());
    let wired = wires.wired.as_ref().expect("the wires were drawn");
    sound(&built, wired);
    let on_diodes: Vec<usize> = design
        .nets
        .iter()
        .enumerate()
        .filter(|(_, net)| {
            net.pins.iter().any(|pin| match pin {
                NetPin::Cell { component, .. } => {
                    design.components[*component].cell == "demo_sc__diode_2"
                }
                NetPin::Port(_) => false,
            })
        })
        .map(|(index, _)| index)
        .collect();
    assert!(!on_diodes.is_empty() && on_diodes.len() <= done.diodes);
    // After each round the nets with a new diode were routed again,
    // and what they pushed aside: most wires stayed as they lay
    assert_eq!(wires.passes.len(), 1 + done.rounds);
    for pass in &wires.passes[1..] {
        assert!(2 * pass.kept > pass.nets, "{pass:?}");
    }
    // No gate is over now: the diffusion is on each gate's metal from
    // the lowest layer of wires on
    let now = antenna::check(design, &built.lef, wired);
    assert_eq!(now.findings, [], "{}", now.text());
    // which it is not when the diode hangs on the net like any pin: a
    // diode is joined to its gate's wire on the first routing layer,
    // or where there is no way there with the second as well
    let lowest = built
        .lef
        .layers
        .iter()
        .position(|layer| layer.name == "met1")
        .expect("the fixture has met1");
    let (mut on_the_first, mut joined) = (0, 0);
    for &net in &on_diodes {
        let wiring = wired.nets[net].as_ref().expect("the net has wires");
        for (pin, end) in design.nets[net].pins.iter().enumerate() {
            let NetPin::Cell { component, .. } = end else {
                continue;
            };
            if design.components[*component].cell != "demo_sc__diode_2" {
                continue;
            }
            let part = wired.parts[net]
                .as_ref()
                .expect("its parts are known")
                .iter()
                .find(|part| part.pin == pin)
                .expect("the diode is joined");
            let highest = part
                .wiring
                .segments
                .iter()
                .map(|segment| segment.layer)
                .max()
                .unwrap_or(lowest);
            assert!(
                highest <= lowest + 1,
                "{} {:?}",
                design.nets[net].name,
                part.wiring.segments
            );
            on_the_first += usize::from(highest == lowest);
            joined += 1;
            assert!(wiring.pins.iter().any(|met| met.pin == pin));
        }
    }
    assert_eq!(joined, done.diodes);
    assert!(2 * on_the_first > joined, "{on_the_first} of {joined}");
    // The design is timed with them: a diode is a load on its net
    assert!(wires.timing.is_some());
}

/// The fixture's LEF with fill cells added: `demo_sc__fill_1` and
/// `demo_sc__fill_2` (one and two sites, no metal but their rails), and
/// `demo_sc__cap_2` and `demo_sc__plate_2` (two sites) and
/// `demo_sc__cap_1` (one), each with a bar of met1 that is no pin
/// across its middle, as a decoupling cell has its plates
fn lef_with_fill() -> Lef {
    let cell = |name: &str, sites: usize, bar: Option<[f64; 4]>| {
        let width = 0.46 * sites as f64;
        let obs = bar.map_or(String::new(), |[x0, y0, x1, y1]| {
            format!(
                "  OBS\n    LAYER met1 ;\n      RECT {x0:.3} {y0:.3} {x1:.3} {y1:.3} ;\n  END\n"
            )
        });
        format!(
            "MACRO {name}\n  CLASS CORE SPACER ;\n  FOREIGN {name} ;\n  ORIGIN 0.000 0.000 ;\n  \
             SIZE {width:.3} BY 2.720 ;\n  SYMMETRY X Y R90 ;\n  SITE demo_core ;\n  PIN VGND\n    \
             DIRECTION INOUT ;\n    USE GROUND ;\n    SHAPE ABUTMENT ;\n    PORT\n      LAYER \
             met1 ;\n        RECT 0.000 -0.240 {width:.3} 0.240 ;\n    END\n  END VGND\n  PIN \
             VPWR\n    DIRECTION INOUT ;\n    USE POWER ;\n    SHAPE ABUTMENT ;\n    PORT\n      \
             LAYER met1 ;\n        RECT 0.000 2.480 {width:.3} 2.960 ;\n    END\n  END \
             VPWR\n{obs}END {name}\n\n"
        )
    };
    let end = LEF.rfind("END LIBRARY").expect("the fixture ends");
    let text = format!(
        "{}{}{}{}{}{}{}",
        &LEF[..end],
        cell("demo_sc__cap_1", 1, Some(SMALL_BAR)),
        cell("demo_sc__fill_1", 1, None),
        cell("demo_sc__fill_2", 2, None),
        cell("demo_sc__cap_2", 2, Some(CAP_BAR)),
        cell("demo_sc__plate_2", 2, Some(CAP_BAR)),
        &LEF[end..]
    );
    let mut lef = Lef::default();
    lef.read_text(&text, "with_fill.lef")
        .expect("the LEF reads");
    lef.finish().expect("the LEF is complete")
}

/// The bar of met1 in the fixture's decoupling cells of two sites and
/// of one, in microns
const CAP_BAR: [f64; 4] = [0.07, 0.6, 0.85, 2.1];
const SMALL_BAR: [f64; 4] = [0.07, 0.6, 0.39, 2.1];

/// Every piece of met1 the nets' wires have: segments, patches and the
/// vias' pads
fn drawn_on_met1(built: &Built, wired: &Wired) -> Vec<Box> {
    let design = &built.placed.design;
    let lef = &built.lef;
    let mut shapes = Vec::new();
    for wiring in wired.nets.iter().flatten() {
        for s in &wiring.segments {
            let layer = &lef.layers[s.layer];
            if layer.name != "met1" {
                continue;
            }
            let half = design.to_dbu(layer.width) / 2;
            shapes.push((
                s.from.0.min(s.to.0) - half,
                s.from.1.min(s.to.1) - half,
                s.from.0.max(s.to.0) + half,
                s.from.1.max(s.to.1) + half,
            ));
        }
        for (layer, patch) in &wiring.patches {
            if lef.layers[*layer].name == "met1" {
                shapes.push(*patch);
            }
        }
        for via in &wiring.vias {
            for (layer, r) in &lef.vias[&wired.vias[via.via]].shapes {
                if layer == "met1" {
                    shapes.push((
                        via.at.0 + design.to_dbu(r.x0),
                        via.at.1 + design.to_dbu(r.y0),
                        via.at.0 + design.to_dbu(r.x1),
                        via.at.1 + design.to_dbu(r.y1),
                    ));
                }
            }
        }
    }
    shapes
}

#[test]
fn a_fill_cell_with_metal_goes_only_where_its_metal_is_clear_of_the_wires() {
    use skalp_place_route::asic::floorplan::fill;
    let (built, wired) = wired_of(CHOICE);
    let design = &built.placed.design;
    let lef = lef_with_fill();
    let names =
        |patterns: &[&str]| -> Vec<String> { patterns.iter().map(|p| p.to_string()).collect() };
    let met1 = drawn_on_met1(&built, &wired);
    assert!(!met1.is_empty());
    // The fixture's met1 keeps 0.14 um from other met1 (its shapes here
    // are all narrower than the 3 um the wider rule begins at): whether
    // the bar of a decoupling cell standing at a place in a row is that
    // far from every piece of the wires
    let spacing = 140i64;
    let bar_of = |bar: [f64; 4], x: i64, y: i64, width: i64, height: i64, orient: &str| -> Box {
        let [x0, y0, x1, y1] = bar.map(|um| (um * 1000.0).round() as i64);
        let (x0, x1) = match orient {
            "FN" | "S" => (width - x1, width - x0),
            _ => (x0, x1),
        };
        let (y0, y1) = match orient {
            "FS" | "S" => (height - y1, height - y0),
            _ => (y0, y1),
        };
        (x + x0, y + y0, x + x1, y + y1)
    };
    let bar_at = |x: i64, y: i64, width: i64, height: i64, orient: &str| {
        bar_of(CAP_BAR, x, y, width, height, orient)
    };
    let clear = |bar: Box| {
        met1.iter().all(|wire| {
            let dx = (bar.0.max(wire.0) - bar.2.min(wire.2)).max(0);
            let dy = (bar.1.max(wire.1) - bar.3.min(wire.3)).max(0);
            // Apart by the rule: beside each other across a gap, or
            // corner to corner along the diagonal
            (dx * dx + dy * dy) as f64 >= (spacing * spacing) as f64
        })
    };

    // Decoupling cells first, plain fill where they do not fit
    let (filled, done) = fill(
        design,
        &lef,
        &names(&["demo_sc__cap_2", "demo_sc__fill_*"]),
        Some(&wired),
    )
    .expect("the rows are filled");
    assert_eq!(done.sites_left, 0, "a plain fill cell fits anywhere");
    let added = &filled.components[design.components.len()..];
    assert_eq!(added.len(), done.cells);
    let count = |cell: &str| added.iter().filter(|c| c.cell == cell).count();
    let (caps, twos, ones) = (
        count("demo_sc__cap_2"),
        count("demo_sc__fill_2"),
        count("demo_sc__fill_1"),
    );
    assert_eq!(caps + twos + ones, done.cells);
    assert!(caps > 0, "some places are clear of met1");
    assert!(twos > 0, "and over some a wire runs");
    // Every decoupling cell's bar is clear, and wherever a plain cell
    // of two sites stands instead, the bar would not have been
    for c in added {
        let bar = bar_at(c.x, c.y, c.width, c.height, c.orient.name());
        match c.cell.as_str() {
            "demo_sc__cap_2" => assert!(clear(bar), "{} at {} {}", c.name, c.x, c.y),
            "demo_sc__fill_2" => assert!(!clear(bar), "{} at {} {}", c.name, c.x, c.y),
            _ => {}
        }
    }
    // The rows are full: with the fill cells every site is some cell's
    let sites = |components: &[skalp_place_route::asic::design::Component]| -> i64 {
        components.iter().map(|c| c.width).sum()
    };
    let room: i64 = design.rows.iter().map(|r| r.sites * r.step).sum();
    assert_eq!(sites(&filled.components), room);

    // Without the wires every place is clear
    let (unwired, blind) = fill(
        design,
        &lef,
        &names(&["demo_sc__cap_2", "demo_sc__fill_*"]),
        None,
    )
    .unwrap();
    assert_eq!((blind.sites_left, blind.cells), (0, done.cells));
    let unwired = &unwired.components[design.components.len()..];
    assert_eq!(
        unwired
            .iter()
            .filter(|c| c.cell == "demo_sc__cap_2")
            .count(),
        caps + twos
    );

    // Of two cells as wide, the one named first is taken
    for (first, second) in [
        ("demo_sc__cap_2", "demo_sc__plate_2"),
        ("demo_sc__plate_2", "demo_sc__cap_2"),
    ] {
        let (filled, _) = fill(
            design,
            &lef,
            &names(&[first, second, "demo_sc__fill_*"]),
            Some(&wired),
        )
        .unwrap();
        let added = &filled.components[design.components.len()..];
        assert_eq!(added.iter().filter(|c| c.cell == first).count(), caps);
        assert_eq!(added.iter().filter(|c| c.cell == second).count(), 0);
    }

    // With decoupling cells alone the sites a wire's metal comes too
    // near stay free, and the count says so: none is put where it
    // would short a wire
    let (filled, alone) = fill(design, &lef, &names(&["demo_sc__cap_1"]), Some(&wired)).unwrap();
    assert!(alone.sites_left > 0 && alone.cells > 0, "{alone:?}");
    let added = &filled.components[design.components.len()..];
    assert!(added.iter().all(|c| {
        c.cell == "demo_sc__cap_1"
            && clear(bar_of(
                SMALL_BAR,
                c.x,
                c.y,
                c.width,
                c.height,
                c.orient.name(),
            ))
    }));
    assert_eq!(
        sites(&filled.components) + alone.sites_left as i64 * design.rows[0].step,
        room
    );
    // Each site left free is one where the cell's bar would not be
    // clear
    for row in &design.rows {
        for site in 0..row.sites {
            let x = row.x + site * row.step;
            let taken = filled
                .components
                .iter()
                .any(|c| c.y == row.y && c.x <= x && x < c.x + c.width);
            if !taken {
                let bar = bar_of(SMALL_BAR, x, row.y, row.step, row.height, row.orient.name());
                assert!(!clear(bar), "the site at {x} {} is free", row.y);
            }
        }
    }

    // A cell with a pin that is not power or ground is no fill cell
    let error = fill(design, &lef, &names(&["demo_sc__inv_1"]), Some(&wired))
        .unwrap_err()
        .to_string();
    assert!(error.contains("cannot be a fill cell"), "{error}");
}

#[test]
fn a_net_kept_off_a_layer_for_its_gate_crosses_it_within_its_plan() {
    use skalp_place_route::asic::antenna;
    // A net with too much of a layer on a gate keeps a stretch of the
    // layer free of its wires and crosses it on the layer that runs the
    // same way above. Its plan has to reach that high there: with the
    // layers of its global route alone it finds no way in its plan,
    // and is routed wherever there is room, at any price to the others
    for limit in [120.0, 150.0] {
        let (built, plain) = wired_under(limit, false);
        let before = antenna::check(&built.placed.design, &built.lef, &plain);
        assert!(!before.findings.is_empty());
        let (_, wired) = wired_under(limit, true);
        assert!(wired.for_antennas > 0);
        let mut again: Vec<usize> = before.findings.iter().map(|f| f.net).collect();
        again.sort_unstable();
        again.dedup();
        let left_its_plan: Vec<&str> = again
            .iter()
            .filter(|net| wired.astray.contains(net) && !plain.astray.contains(net))
            .map(|net| built.placed.design.nets[*net].name.as_str())
            .collect();
        // One does at either limit, the clock; seven of the twelve
        // found at the tighter limit do with plans as the global routes
        // gave them
        assert!(left_its_plan.len() <= 1, "limit {limit}: {left_its_plan:?}");
    }
}

#[test]
fn a_net_left_without_a_way_pin_by_pin_is_routed_as_one() {
    // A net let go of its plan is searched for pin by pin, near each
    // pin first. The ways its first pins take there are the net's own
    // metal, which its later wires keep their distance from too, and
    // may leave a later pin no way at all. Such a net is routed once
    // more as one, every pin searched for over the whole chip from all
    // that is drawn.
    //
    // With a third of the tracks on two layers many nets of this
    // design have no way at all; one of them, `n98_inv_buf0`, has one
    // only when it is routed as one.
    let text = LEF
        .replace("PITCH 0.46 ;", "PITCH 1.38 ;")
        .replace("PITCH 0.68 ;", "PITCH 1.36 ;");
    let mut lef = Lef::default();
    lef.read_text(&text, "demo_sc.lef").expect("the LEF reads");
    let lef = lef.finish().expect("the LEF is complete");
    let liberty = parse_liberty(LIBERTY).expect("the library parses");
    let clock_buffers = vec!["demo_sc__buf_4".to_string(), "demo_sc__buf_8".to_string()];
    let library = import_liberty_with(&liberty, &clock_buffers, &clock_buffers, &[])
        .expect("the library imports")
        .0;
    let built = build_on(library, lef, CHOICE, None);
    let design = &built.placed.design;
    let routed = route(design, &built.lef, &RouteOptions::default()).expect("the nets route");
    let wired =
        wire(design, &built.lef, &routed, &WiringOptions::default()).expect("the wires are drawn");
    // The tracks are too few for the design
    assert!(!wired.unrouted.is_empty());
    let net = design
        .nets
        .iter()
        .position(|net| net.name == "n98_inv_buf0")
        .expect("the net is in the design");
    assert!(design.nets[net].pins.len() > 2);
    assert!(wired.nets[net].is_some(), "{:?}", wired.unrouted);
    assert!(!wired.unrouted.contains(&net));
    // What is drawn breaks no rule
    assert!(wired.violations.is_empty(), "{:?}", wired.violations);
}
