//! Detailed routing on a placed netlist
//!
//! A design is placed on the cells of `tests/fixtures/pdk/demo_sc.lib`,
//! its nets are routed over the grid and then drawn as wires. The tests
//! measure the wires themselves, with their own arithmetic and not the
//! router's: every net in one piece from pin to pin, every piece on a
//! track, and no two nets' metal nearer than the layer's rule.

use super::test_pdk_clock_tree::{build_on, Built, LEF, LIBERTY, SHIFT};
use skalp_lir::liberty::{import_liberty_with, parse_liberty};
use skalp_place_route::asic::design::{Design, NetPin};
use skalp_place_route::asic::lef::Direction;
use skalp_place_route::asic::route::{route, RouteOptions};
use skalp_place_route::asic::wiring::{wire, Wired, WiringOptions};
use skalp_place_route::asic::{def, Lef};

type Box = (i64, i64, i64, i64);

fn lef() -> Lef {
    let mut lef = Lef::default();
    lef.read_text(LEF, "demo_sc.lef")
        .expect("the fixture reads");
    lef.finish().expect("the fixture is complete")
}

/// The shift register placed with its clock tree, and its wires
fn wired() -> (Built, Wired) {
    let liberty = parse_liberty(LIBERTY).expect("the library parses");
    let clock_buffers = vec!["demo_sc__buf_4".to_string(), "demo_sc__buf_8".to_string()];
    let library = import_liberty_with(&liberty, &[], &clock_buffers, &[])
        .expect("the library imports")
        .0;
    let built = build_on(library, lef(), SHIFT, None);
    let design = &built.placed.design;
    let routed = route(design, &built.lef, &RouteOptions::default()).expect("the nets route");
    assert_eq!(routed.overflow(), 0);
    let wired =
        wire(design, &built.lef, &routed, &WiringOptions::default()).expect("the wires are drawn");
    (built, wired)
}

/// A cell's shape where the cell is placed
fn placed(design: &Design, component: usize, r: &skalp_place_route::asic::lef::Rect) -> Box {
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
struct Metal {
    shapes: Vec<(String, Box)>,
    joins: Vec<(usize, usize)>,
}

fn metal_of(built: &Built, wired: &Wired, net: usize) -> Metal {
    let design = &built.placed.design;
    let lef = &built.lef;
    let wiring = wired.nets[net].as_ref().expect("the net has wires");
    let mut metal = Metal {
        shapes: Vec::new(),
        joins: Vec::new(),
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
        let first = metal.shapes.len();
        metal.shapes.extend(routing);
        metal.joins.push((first, first + 1));
    }
    metal
}

fn overlap(a: Box, b: Box) -> bool {
    a.0 <= b.2 && b.0 <= a.2 && a.1 <= b.3 && b.1 <= a.3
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
    let design = &built.placed.design;
    assert!(wired.unrouted.is_empty(), "{:?}", wired.unrouted);
    assert!(wired.violations.is_empty(), "{:?}", wired.violations);
    let mut checked = 0;
    for (n, net) in design.nets.iter().enumerate() {
        if net.pins.len() < 2 {
            assert!(wired.nets[n].is_none());
            continue;
        }
        let metal = metal_of(&built, &wired, n);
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
                shapes.iter().any(|(pin_layer, pin_rect)| {
                    pin_layer == layer
                        && if built.lef.layers[0].name == *layer {
                            inside(*rect, *pin_rect)
                        } else {
                            overlap(*rect, *pin_rect)
                        }
                })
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
    assert!(checked > 200, "{checked} nets");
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
    let design = &built.placed.design;
    let lef = &built.lef;
    // Every net's metal, by layer
    let mut by_layer: std::collections::BTreeMap<String, Vec<(usize, Box)>> = Default::default();
    for n in 0..design.nets.len() {
        if wired.nets[n].is_none() {
            continue;
        }
        for (layer, rect) in metal_of(&built, &wired, n).shapes {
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
    assert!(pairs > 1000, "{pairs} pairs measured");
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
    assert!(patches > 0);
    // The design has places where a net's pads would leave such a gap
    assert!(closed > 0, "no gap in a net's metal had to be closed");
}

#[test]
fn wires_keep_to_the_layers_of_their_global_route() {
    let (built, wired) = wired();
    let design = &built.placed.design;
    let routed = route(design, &built.lef, &RouteOptions::default()).expect("the nets route");
    // The shift register has room: every net finds its way where its
    // global route goes
    assert!(wired.astray.is_empty(), "{:?}", wired.astray);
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
    for (net, wiring) in wired.nets.iter().enumerate() {
        let (Some(wiring), Some(way)) = (wiring, &routed.nets[net]) else {
            continue;
        };
        // How high the net is planned in each grid cell: the layers of
        // its route there, and around each pin the second routing layer
        // (or the pin's own, if higher), which the way onto the pin
        // needs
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
        // The cells beside those may be used as high as they
        let planned = plan.clone();
        let allowed = |at: (i64, i64)| {
            let (column, row) = cell(at);
            (-1..=1)
                .flat_map(|dc| (-1..=1).map(move |dr| (column + dc, row + dr)))
                .filter_map(|beside| planned.get(&beside).copied())
                .max()
        };
        let mut check = |at: (i64, i64), layer: usize| {
            let high = allowed(at);
            assert!(
                high.is_some_and(|high| layer <= high),
                "{} is on {} at {at:?}, where its route allows {:?}",
                design.nets[net].name,
                built.lef.layers[layer].name,
                high.map(|high| &built.lef.layers[high].name)
            );
            measured += 1;
        };
        for segment in &wiring.segments {
            check(segment.from, segment.layer);
            check(segment.to, segment.layer);
        }
        for via in &wiring.vias {
            check(via.at, layer_of(wired.via_layer(via.via)) + 1);
        }
    }
    assert!(measured > 500, "{measured} places measured");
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
