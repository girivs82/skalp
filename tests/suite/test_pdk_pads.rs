//! A design inside a pad ring
//!
//! A small design is placed on the cells of `tests/fixtures/pdk/demo_sc.lib`
//! inside a ring of the made-up pads of `tests/fixtures/pdk/demo_io.lef`,
//! and routed. The tests measure the result with their own arithmetic:
//! the ring closed round the core, every port's net drawn to its pad's
//! pin, and no wire nearer the pads' metal than the layer's rule.

use super::test_pdk_clock_tree::{build_with, Built, LEF, LIBERTY, RULES};
use super::test_pdk_detailed_route::{in_one_piece, metal_of};
use super::test_pdk_gds::{cell_file, instances, map, read, NANOMETRES};
use skalp_lir::liberty::{import_liberty_with, parse_liberty};
use skalp_place_route::asic::def::write_routed_def;
use skalp_place_route::asic::floorplan::FloorplanOptions;
use skalp_place_route::asic::gds::{write_gds, Cells};
use skalp_place_route::asic::netlist::powered_verilog;
use skalp_place_route::asic::pads::{bond_name, PadRingOptions, PadSpec};
use skalp_place_route::asic::power::PowerOptions;
use skalp_place_route::asic::route::{route, RouteOptions};
use skalp_place_route::asic::wiring::{wire, Wired, WiringOptions};
use skalp_place_route::asic::Lef;

type Box = (i64, i64, i64, i64);

const PADS: &str = include_str!("../fixtures/pdk/demo_io.lef");
/// The two thick layers the pads' supply rails are reached from
const TOP: &str = include_str!("../fixtures/pdk/demo_top.lef");
const TOP_RULES: &str = include_str!("../fixtures/pdk/demo_top.rules");

/// Four bits added up over the clock's edges
const SUM: &str = r#"
entity Sum<'clk: 100MHz> {
    in clk: clock<'clk>
    in a: bit[4]
    out q: bit[4]
}

impl Sum {
    signal r: bit[4] = 0

    on(clk.rise) {
        r = r + a
    }
    q = r
}
"#;

fn lef() -> Lef {
    let mut lef = Lef::default();
    lef.read_text(LEF, "demo_sc.lef").expect("the cells read");
    lef.read_text(TOP, "demo_top.lef")
        .expect("the top layers read");
    lef.read_text(PADS, "demo_io.lef").expect("the pads read");
    lef.finish().expect("the LEF is complete")
}

/// The ring of `Sum`: its inputs west, its outputs east, the clock and
/// a supply pad south, the other supply pad north
fn pads() -> PadRingOptions {
    let pad = |name: &str, cell: &str, port: Option<String>| PadSpec {
        name: name.to_string(),
        cell: format!("demo_io__{cell}"),
        port,
        pin: None,
    };
    PadRingOptions {
        site: "demo_io".into(),
        corner_site: "demo_io_corner".into(),
        corner: "demo_io__corner".into(),
        fillers: vec![
            "demo_io__fill_20".into(),
            "demo_io__fill_5".into(),
            "demo_io__fill_1".into(),
        ],
        edge_spacing_um: 140.0,
        core_power_pin: Some("vdd".into()),
        core_ground_pin: Some("vss".into()),
        south: vec![
            pad("u_clk", "in", Some("clk".into())),
            pad("u_vdd", "vdd", None),
        ],
        north: vec![pad("u_vss", "vss", None)],
        west: (0..4)
            .map(|i| pad(&format!("u_a_{i}"), "in", Some(format!("a[{i}]"))))
            .collect(),
        east: (0..4)
            .map(|i| pad(&format!("u_q_{i}"), "out", Some(format!("q[{i}]"))))
            .collect(),
    }
}

/// `Sum` placed inside its ring with its clock tree, and its wires
fn chip() -> (Built, Wired) {
    chip_in(pads())
}

/// `Sum` placed inside a ring with its clock tree, and its wires
fn chip_in(pads: PadRingOptions) -> (Built, Wired) {
    let liberty = parse_liberty(LIBERTY).expect("the library parses");
    let clock_buffers = vec!["demo_sc__buf_4".to_string(), "demo_sc__buf_8".to_string()];
    let library = import_liberty_with(&liberty, &clock_buffers, &clock_buffers, &[])
        .expect("the library imports")
        .0;
    let floorplan = FloorplanOptions {
        utilization: 0.5,
        tap: Some(("demo_sc__tap_1".to_string(), 13.0)),
        power: Some(PowerOptions::default()),
        pads: Some(pads),
        ..Default::default()
    };
    // The cells' extraction rules, with tables for the two layers
    // more
    let rules = format!(
        "{}\n{TOP_RULES}",
        RULES.replace("LayerCount 4", "LayerCount 6")
    );
    let built = build_with(library, lef(), &rules, SUM, None, floorplan);
    let design = &built.placed.design;
    let routed = route(design, &built.lef, &RouteOptions::default()).expect("the nets route");
    let wired =
        wire(design, &built.lef, &routed, &WiringOptions::default()).expect("the wires are drawn");
    (built, wired)
}

/// The ring's metal as it lies, with the port whose pin it is
fn ring_metal(built: &Built) -> Vec<(String, Box, Option<usize>, usize)> {
    let design = &built.placed.design;
    let ring = design.ring.as_ref().expect("the design has its ring");
    let mut metal = Vec::new();
    for (index, c) in ring.cells.iter().enumerate() {
        let cell = &built.lef.macros[&c.cell];
        // By this test's own turn of the cell: a pad on the west lies
        // with its depth along x from the chip's edge, on the east
        // towards it, on the north upside down
        let (w, h) = (c.width, c.height);
        let lies = |r: &skalp_place_route::asic::lef::Rect| -> Box {
            let (x0, y0, x1, y1) = (
                design.to_dbu(r.x0),
                design.to_dbu(r.y0),
                design.to_dbu(r.x1),
                design.to_dbu(r.y1),
            );
            let (a, b, c2, d) = match c.orient.name() {
                "N" => (x0, y0, x1, y1),
                "FS" => (x0, h - y1, x1, h - y0),
                "FW" => (y0, x0, y1, x1),
                "W" => (h - y1, x0, h - y0, x1),
                "FN" => (w - x1, y0, w - x0, y1),
                "S" => (w - x1, h - y1, w - x0, h - y0),
                other => panic!("a ring cell turned {other}"),
            };
            (c.x + a, c.y + b, c.x + c2, c.y + d)
        };
        for pin in cell.pins.values() {
            let port = ring
                .ports
                .iter()
                .find(|seat| seat.cell == index && seat.core_pin == pin.name)
                .map(|seat| seat.port);
            for (layer, rect) in &pin.shapes {
                metal.push((layer.clone(), lies(rect), port, index));
            }
        }
        for (layer, rect) in &cell.obstructions {
            metal.push((layer.clone(), lies(rect), None, index));
        }
    }
    metal
}

/// What the tests ask of a chip's wires at its pads, measured on the
/// wires as drawn
fn joined_to_its_pads(built: &Built, wired: &Wired) {
    let design = &built.placed.design;
    let ring = design.ring.as_ref().expect("the design has its ring");
    // Every net is drawn, in one piece, onto every pin: a port's pin is
    // its pad's
    let unrouted: Vec<&str> = wired
        .unrouted
        .iter()
        .map(|&net| design.nets[net].name.as_str())
        .collect();
    assert!(unrouted.is_empty(), "{unrouted:?}");
    assert!(wired.violations.is_empty(), "{:?}", wired.violations);
    assert!(in_one_piece(built, wired) >= 9);
    for seat in &ring.ports {
        let pin = &design.pins[seat.port];
        let pad = &ring.cells[seat.cell];
        let (x, y) = (pin.x, pin.y);
        let b = pad.covers();
        assert!(
            x > b.0 && x < b.2 && y > b.1 && y < b.3,
            "{} is not on {}",
            pin.name,
            pad.name
        );
        assert!(wired.nets[pin.net].is_some(), "{} has no wires", pin.name);
    }

    // No wire lies on the ring's metal or nearer than the layer's least
    // spacing, but a port's own net at its pad's pin. A pad blocks whole
    // layers over its own pins, as IHP's do: there the port's net may
    // lie in the blocked sheet only inside the pin itself, and near the
    // sheet only as the piece that leaves the pin.
    let metal = ring_metal(built);
    let inside = |a: Box, b: Box| a.0 >= b.0 && a.1 >= b.1 && a.2 <= b.2 && a.3 <= b.3;
    let (mut measured, mut on_a_pin) = (0u64, 0u64);
    for (n, net) in design.nets.iter().enumerate() {
        if wired.nets[n].is_none() {
            continue;
        }
        for (layer, a) in metal_of(built, wired, n).shapes {
            let rule = built
                .lef
                .layers
                .iter()
                .find(|l| l.name == layer)
                .map_or(0, |l| design.to_dbu(l.spacing.least()));
            for (other, b, port, cell) in &metal {
                if *other != layer || port.is_some_and(|port| design.pins[port].net == n) {
                    continue;
                }
                let dx = (a.0 - b.2).max(b.0 - a.2);
                let dy = (a.1 - b.3).max(b.1 - a.3);
                measured += 1;
                if dx >= rule || dy >= rule {
                    continue;
                }
                // The net's own pin on this cell and layer, which the
                // piece must touch, and hold what of it lies in the sheet
                let pins: Vec<Box> = metal
                    .iter()
                    .filter(|(l, _, port, c)| {
                        l == &layer && c == cell && port.is_some_and(|p| design.pins[p].net == n)
                    })
                    .map(|(_, pin, ..)| *pin)
                    .collect();
                let within = (a.0.max(b.0), a.1.max(b.1), a.2.min(b.2), a.3.min(b.3));
                let in_the_sheet = within.0 < within.2 && within.1 < within.3;
                // ... and be in line with it: what of the piece, with
                // the layer's spacing round it, reaches into the sheet
                // lies no farther from the pin than that spacing (a
                // piece outside the pad that touches the pad's edge
                // beside the pin is against the pad's own metal there)
                let near = (
                    (a.0 - rule).max(b.0),
                    (a.1 - rule).max(b.1),
                    (a.2 + rule).min(b.2),
                    (a.3 + rule).min(b.3),
                );
                assert!(
                    pins.iter().any(|pin| {
                        let touches = a.0 <= pin.2 && pin.0 <= a.2 && a.1 <= pin.3 && pin.1 <= a.3;
                        let round = (pin.0 - rule, pin.1 - rule, pin.2 + rule, pin.3 + rule);
                        touches && (!in_the_sheet || inside(within, *pin)) && inside(near, round)
                    }),
                    "net {} on {layer} at {a:?} is {} from the ring's metal at {b:?}",
                    net.name,
                    dx.max(dy)
                );
                on_a_pin += 1;
            }
        }
    }
    assert!(measured > 1000);
    // (each of the nine ports' nets leaves its pin through the sheet)
    assert!(on_a_pin >= 9, "{on_a_pin}");

    // No via stands where a pad blocks the cuts between two layers
    let mut vias = 0;
    for wiring in wired.nets.iter().flatten() {
        for via in &wiring.vias {
            let kind = &built.lef.vias[&wired.vias[via.via]];
            vias += 1;
            for (layer, _) in &kind.shapes {
                assert!(
                    !metal.iter().any(|(blocked, b, port, _)| {
                        port.is_none()
                            && blocked == layer
                            && !built.lef.layers.iter().any(|l| l.name == *layer)
                            && via.at.0 >= b.0
                            && via.at.0 <= b.2
                            && via.at.1 >= b.1
                            && via.at.1 <= b.3
                    }),
                    "a {} at {:?} stands in a pad's blocked cuts",
                    kind.name,
                    via.at
                );
            }
        }
    }
    assert!(vias > 20);
}

/// The same design with its thin-pinned input pads at the bottom and
/// its outputs at the top: there a pad's pin runs along its layer's
/// tracks, and a track beside the pin lies in the pad's own metal. (On
/// IHP's pads a wire on such a track, joined to the pin by a piece of
/// metal inside the pad, left a notch beside the pin narrower than the
/// layer's spacing.)
#[test]
fn pads_at_the_bottom_and_top_are_joined_inside_their_pins() {
    let pad = |name: &str, cell: &str, port: Option<String>| PadSpec {
        name: name.to_string(),
        cell: format!("demo_io__{cell}"),
        port,
        pin: None,
    };
    let mut ring = pads();
    ring.south = (0..4)
        .map(|i| pad(&format!("u_a_{i}"), "in", Some(format!("a[{i}]"))))
        .chain([pad("u_clk", "in", Some("clk".into()))])
        .collect();
    ring.north = (0..4)
        .map(|i| pad(&format!("u_q_{i}"), "out", Some(format!("q[{i}]"))))
        .collect();
    ring.west = vec![pad("u_vdd", "vdd", None)];
    ring.east = vec![pad("u_vss", "vss", None)];
    let (built, wired) = chip_in(ring);
    let design = &built.placed.design;
    // Five pads of 80 um south make the inside 400 um wide
    assert_eq!(design.die, (0, 0, 1_040_000, 720_000));
    joined_to_its_pads(&built, &wired);
}

#[test]
fn a_design_in_a_pad_ring_is_routed_to_its_pads() {
    let (built, wired) = chip();
    let design = &built.placed.design;
    let ring = design.ring.as_ref().expect("the design has its ring");

    // The ring: four pads of 80 um west and east make the inside 320 um
    // high; two south make it 160 um wide
    assert_eq!(ring.inside, (320_000, 320_000, 480_000, 640_000));
    assert_eq!(design.die, (0, 0, 800_000, 960_000));
    assert_eq!(ring.ports.len(), 9);
    // Every cell of the design lies inside the ring, clear of it
    for c in &design.components {
        let b = c.covers();
        assert!(b.0 >= 320_000 && b.1 >= 320_000 && b.2 <= 480_000 && b.3 <= 640_000);
    }

    joined_to_its_pads(&built, &wired);

    // The rows stand on the grid the tracks are laid from the chip's
    // corner, so the cells' pins lie on tracks as without a ring
    assert!(design
        .rows
        .iter()
        .all(|row| row.x % row.step == 0 && row.y % row.height == 0));
}

/// The lines of one section of a DEF file, each statement on one line
fn section<'t>(def: &'t str, name: &str) -> Vec<String> {
    let begin = def
        .find(&format!("\n{name} "))
        .unwrap_or_else(|| panic!("the DEF has a {name} section"));
    let end = def[begin..]
        .find(&format!("\nEND {name}"))
        .expect("the section ends");
    let _: &'t str = def;
    def[begin..begin + end]
        .split(" ;\n")
        .skip(1)
        .map(|statement| {
            let words = statement.split_whitespace().collect::<Vec<_>>().join(" ");
            // The last statement's end is the section's
            words.strip_suffix(" ;").unwrap_or(&words).to_string()
        })
        .filter(|statement| !statement.is_empty())
        .collect()
}

#[test]
fn the_def_has_the_ring_with_each_port_through_its_pad() {
    let (built, wired) = chip();
    let design = &built.placed.design;
    let ring = design.ring.as_ref().expect("the design has its ring");
    let grid = design.power.as_ref().expect("the design has its grid");
    let def = write_routed_def(design, &wired);

    // Every cell of the ring where it lies: the pads as cells of the
    // chip, the corners and fillers as cells put in
    let components = section(&def, "COMPONENTS");
    assert_eq!(components.len(), design.components.len() + ring.cells.len());
    assert!(def.contains(&format!("\nCOMPONENTS {} ;", components.len())));
    let pads: Vec<usize> = ring.pads.iter().flatten().copied().collect();
    assert_eq!(pads.len(), 11);
    for (index, c) in ring.cells.iter().enumerate() {
        let source = if pads.contains(&index) {
            ""
        } else {
            " + SOURCE DIST"
        };
        let line = format!(
            "- {} {}{source} + FIXED ( {} {} ) {}",
            c.name,
            c.cell,
            c.x,
            c.y,
            c.orient.name()
        );
        assert!(components.contains(&line), "{line}");
    }

    // A port's net is on its pad's pin on the core's side and on no pin
    // of the chip; the chip's pin is on a net of its own with the
    // pad's bond pin, under the port's name outside
    let nets = section(&def, "NETS");
    assert_eq!(nets.len(), design.nets.len() + 9);
    let pins = section(&def, "PINS");
    assert_eq!(pins.len(), 9 + grid.pins.len());
    for seat in &ring.ports {
        let port = &design.pins[seat.port];
        let pad = &ring.cells[seat.cell];
        let outside = bond_name(&port.name);
        assert!(nets.contains(&format!(
            "- {outside} ( PIN {outside} ) ( {} pad ) + USE SIGNAL",
            pad.name
        )));
        let net = &design.nets[port.net].name;
        let line = nets
            .iter()
            .find(|line| line.starts_with(&format!("- {net} ")))
            .unwrap_or_else(|| panic!("net {net} is in the DEF"));
        assert!(
            line.contains(&format!("( {} {} )", pad.name, seat.core_pin)),
            "{line}"
        );
        assert!(!line.contains("( PIN "), "{line}");
        assert!(line.contains("+ ROUTED"), "{line}");

        // The chip's pin: the pad's bond metal, 70 um by 3 um along the
        // ring's outer edge, on the third layer
        let direction = if port.is_input { "INPUT" } else { "OUTPUT" };
        let b = pad.covers();
        let (middle, along_x) = match pad.orient.name() {
            "N" => (((b.0 + b.2) / 2, b.1 + 1_500), true),
            "FS" => (((b.0 + b.2) / 2, b.3 - 1_500), true),
            "FW" => ((b.0 + 1_500, (b.1 + b.3) / 2), false),
            _ => ((b.2 - 1_500, (b.1 + b.3) / 2), false),
        };
        let half = if along_x {
            (35_000, 1_500)
        } else {
            (1_500, 35_000)
        };
        let line = format!(
            "- {outside} + NET {outside} + DIRECTION {direction} + USE SIGNAL + PORT + LAYER met3 \
             ( -{} -{} ) ( {} {} ) + FIXED ( {} {} ) N",
            half.0, half.1, half.0, half.1, middle.0, middle.1
        );
        assert!(pins.contains(&line), "{line}\n{pins:#?}");
    }
    assert_eq!(bond_name("a[3]"), "a_PAD[3]");
    assert_eq!(bond_name("clk"), "clk_PAD");

    // The core's supply pins of the ring's cells are on the grid's nets
    let special = section(&def, "SPECIALNETS");
    assert_eq!(special.len(), 2);
    for net in &grid.nets {
        let pin = if net.ground { "vss" } else { "vdd" };
        let line = special
            .iter()
            .find(|line| line.starts_with(&format!("- {} ", net.name)))
            .expect("the grid's net is in the DEF");
        assert!(line.contains(&format!("( * {pin} )")), "{line}");
    }
}

#[test]
fn the_netlist_for_lvs_has_the_pads_between_the_chips_ports_and_the_core() {
    let (built, _) = chip();
    let design = &built.placed.design;
    let ring = design.ring.as_ref().expect("the design has its ring");
    let grid = design.power.as_ref().expect("the design has its grid");
    let text = powered_verilog(design, &built.lef).expect("it is written");

    // The chip's ports are the supplies and the bond sides, in the
    // order of the design's ports; the design's ports are wires
    let (power, ground) = (
        &grid.nets.iter().find(|n| !n.ground).unwrap().name,
        &grid.nets.iter().find(|n| n.ground).unwrap().name,
    );
    let head = text.split(");").next().expect("the module has ports");
    let ports: Vec<&str> = head
        .split('(')
        .nth(1)
        .expect("the port list")
        .split(',')
        .map(str::trim)
        .collect();
    assert_eq!(
        ports,
        [power.as_str(), ground.as_str(), "a_PAD", "clk_PAD", "q_PAD"]
    );
    for line in [
        "  input clk_PAD;",
        "  wire clk;",
        "  input [3:0] a_PAD;",
        "  wire [3:0] a;",
        "  output [3:0] q_PAD;",
        "  wire [3:0] q;",
    ] {
        assert!(text.lines().any(|l| l == line), "{line}\n{text}");
    }

    // An instance for every component and every cell of the ring
    let found = instances(&text);
    assert_eq!(found.len(), design.components.len() + ring.cells.len());
    let of = |name: &str| {
        found
            .iter()
            .find(|(instance, _, _)| instance == name)
            .unwrap_or_else(|| panic!("{name} is in the netlist"))
    };
    let pins = |list: &[(&str, &str)]| -> Vec<(String, String)> {
        list.iter()
            .map(|(pin, net)| (pin.to_string(), net.to_string()))
            .collect()
    };
    // In the order the LEF has the pins
    let (_, cell, on) = of("u_clk");
    assert_eq!(cell, "demo_io__in");
    assert_eq!(
        *on,
        pins(&[
            ("pad", "clk_PAD"),
            ("p2c", "clk"),
            ("vdd", power),
            ("vss", ground)
        ])
    );
    let (_, cell, on) = of("u_a_2");
    assert_eq!(cell, "demo_io__in");
    assert_eq!(
        *on,
        pins(&[
            ("pad", "a_PAD[2]"),
            ("p2c", "a[2]"),
            ("vdd", power),
            ("vss", ground)
        ])
    );
    let (_, cell, on) = of("u_q_3");
    assert_eq!(cell, "demo_io__out");
    assert_eq!(
        *on,
        pins(&[
            ("c2p", "q[3]"),
            ("pad", "q_PAD[3]"),
            ("vdd", power),
            ("vss", ground)
        ])
    );
    // A supply pad, a corner and a filler carry the supplies only
    for name in ["u_vdd", "u_vss", "IO_CORNER_SOUTH_WEST_INST"] {
        assert_eq!(
            of(name).2,
            pins(&[("vdd", power), ("vss", ground)]),
            "{name}"
        );
    }
    let fillers = found
        .iter()
        .filter(|(name, _, on)| {
            name.starts_with("IO_FILL_") && *on == pins(&[("vdd", power), ("vss", ground)])
        })
        .count();
    assert_eq!(fillers, ring.cells.len() - 11 - 4);
    // The core's cells read and drive the wires, never the chip's ports
    for (name, _, on) in &found {
        if design.components.iter().any(|c| c.name == *name) {
            assert!(on.iter().all(|(_, net)| !net.contains("_PAD")), "{name}");
        }
    }
}

#[test]
fn the_layout_has_the_rings_cells_and_the_chips_pins_on_the_bond_side() {
    let (built, wired) = chip();
    let (design, lef) = (&built.placed.design, &built.lef);
    let ring = design.ring.as_ref().expect("the design has its ring");
    let mut cells = Cells::default();
    let cell_bytes = cell_file(lef, NANOMETRES, 1);
    cells.read(&cell_bytes, "demo.gds").expect("the cells read");
    let (bytes, report) = write_gds(design, &wired, lef, &map(), &cells).expect("it is written");
    let file = read(&bytes);
    let top = &file.structures[&design.name];

    // Every cell of the ring is in the layout once, turned as it lies:
    // a reference's origin is where the cell's own origin comes to lie
    assert_eq!(top.refs.len(), design.components.len() + ring.cells.len());
    assert_eq!(report.references, top.refs.len());
    for c in &ring.cells {
        let b = c.covers();
        let expected = match c.orient.name() {
            "N" => (false, 0, (b.0, b.1)),
            "FS" => (true, 0, (b.0, b.3)),
            "FN" => (true, 180, (b.2, b.1)),
            "S" => (false, 180, (b.2, b.3)),
            "W" => (false, 90, (b.2, b.1)),
            "FW" => (true, 90, (b.0, b.1)),
            other => panic!("a ring cell turned {other}"),
        };
        let found: Vec<_> = top
            .refs
            .iter()
            .filter(|(cell, _, _, at)| *cell == c.cell && *at == expected.2)
            .collect();
        assert_eq!(found.len(), 1, "{} at {:?}", c.name, expected.2);
        assert_eq!(
            (found[0].1, found[0].2),
            (expected.0, expected.1),
            "{}",
            c.name
        );
    }
    for cell in [
        "demo_io__in",
        "demo_io__out",
        "demo_io__vdd",
        "demo_io__corner",
    ] {
        assert!(file.structures.contains_key(cell), "{cell}");
    }

    // The chip's pins: a label with the port's name outside on its
    // pad's bond metal, and none with the port's own name
    let labels: Vec<&str> = top.texts.iter().map(|(_, _, text)| text.as_str()).collect();
    for seat in &ring.ports {
        let port = &design.pins[seat.port];
        let outside = bond_name(&port.name);
        let (_, at, _) = top
            .texts
            .iter()
            .find(|(layer, _, text)| *text == outside && *layer == (70, 5))
            .unwrap_or_else(|| panic!("{outside} is labelled on the third layer: {labels:?}"));
        let (_, lies) = seat.bond.as_ref().expect("the pad has bond metal");
        assert!(at.0 >= lies.0 && at.0 <= lies.2 && at.1 >= lies.1 && at.1 <= lies.3);
        assert!(top.boxes.contains(&((70, 16), *lies)), "{outside}");
        assert!(!labels.contains(&port.name.as_str()), "{}", port.name);
    }
}
