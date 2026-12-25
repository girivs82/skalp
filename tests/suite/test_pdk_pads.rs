//! A design inside a pad ring
//!
//! A small design is placed on the cells of `tests/fixtures/pdk/demo_sc.lib`
//! inside a ring of the made-up pads of `tests/fixtures/pdk/demo_io.lef`,
//! and routed. The tests measure the result with their own arithmetic:
//! the ring closed round the core, every port's net drawn to its pad's
//! pin, and no wire nearer the pads' metal than the layer's rule.

use super::test_pdk_clock_tree::{build_repaired, Built, LEF, LIBERTY, RULES};
use super::test_pdk_detailed_route::{in_one_piece, metal_of};
use super::test_pdk_gds::{cell_file, instances, map, read, NANOMETRES};
use skalp_lir::liberty::{import_liberty_with, parse_liberty};
use skalp_place_route::asic::def::write_routed_def;
use skalp_place_route::asic::floorplan::FloorplanOptions;
use skalp_place_route::asic::gds::{write_gds, Cells};
use skalp_place_route::asic::netlist::powered_verilog;
use skalp_place_route::asic::pads::{bond_name, BondSpec, PadRingOptions, PadSpec};
use skalp_place_route::asic::power::PowerOptions;
use skalp_place_route::asic::route::{route, RouteOptions};
use skalp_place_route::asic::wiring::{wire, Wired, WiringOptions};
use skalp_place_route::asic::Lef;
use skalp_place_route::asic::RepairOptions;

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
        bond_pad: None,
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
    chip_repaired(pads, Default::default())
}

/// The same with load repair as the caller has it
fn chip_repaired(pads: PadRingOptions, repair: RepairOptions) -> (Built, Wired) {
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
    let built = build_repaired(library, lef(), &rules, SUM, None, floorplan, repair);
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

#[test]
fn a_chip_with_bond_pads_has_them_in_its_def_its_netlist_and_its_layout() {
    // A bond pad of 70 um on every pad's bond edge, 5 um from the pad's
    // side
    let (built, wired) = chip_in(PadRingOptions {
        bond_pad: Some(BondSpec {
            cell: "demo_io__bond".into(),
            x_um: 5.0,
            y_um: -70.0,
        }),
        ..pads()
    });
    let (design, lef) = (&built.placed.design, &built.lef);
    let ring = design.ring.as_ref().expect("the design has its ring");
    // The chip is as large as without them, its nets routed as before
    assert_eq!(design.die, (0, 0, 800_000, 960_000));
    joined_to_its_pads(&built, &wired);
    // Eleven pads, eleven bond pads, each wholly between its pad and
    // the chip's edge
    assert_eq!(ring.bonds.len(), 11);
    for bond in &ring.bonds {
        let (b, p) = (
            ring.cells[bond.cell].covers(),
            ring.cells[bond.pad].covers(),
        );
        assert!(b.0 >= 0 && b.1 >= 0 && b.2 <= 800_000 && b.3 <= 960_000);
        let outside = b.2 <= p.0 || b.0 >= p.2 || b.3 <= p.1 || b.1 >= p.3;
        assert!(outside, "{} lies over its pad", ring.cells[bond.cell].name);
        assert_eq!((b.2 - b.0, b.3 - b.1), (70_000, 70_000));
    }

    // The DEF: the bond pads as cells, a port's on the net that leaves
    // the chip, a supply pad's on its supply, and the chip's pin on the
    // bond pad's metal
    let def = write_routed_def(design, &wired);
    let clk = ring
        .cells
        .iter()
        .find(|c| c.name == "IO_BOND_u_clk")
        .expect("the clock's pad has a bond pad");
    let (x, y) = (clk.x + 35_000, clk.y + 35_000);
    for line in [
        format!(
            "- IO_BOND_u_clk demo_io__bond + SOURCE DIST + FIXED ( {} {} ) N ;",
            clk.x, clk.y
        ),
        "- clk_PAD ( PIN clk_PAD ) ( u_clk pad ) ( IO_BOND_u_clk pad ) + USE SIGNAL ;".to_string(),
        "- q_PAD[2] ( PIN q_PAD[2] ) ( u_q_2 pad ) ( IO_BOND_u_q_2 pad ) + USE SIGNAL ;"
            .to_string(),
        format!(
            "- clk_PAD + NET clk_PAD + DIRECTION INPUT + USE SIGNAL\n      + PORT\n        + LAYER \
             met3 ( -35000 -35000 ) ( 35000 35000 )\n        + FIXED ( {x} {y} ) N ;"
        ),
    ] {
        assert!(def.contains(&line), "the DEF lacks `{line}`");
    }
    let nets = &def[def.find("\nSPECIALNETS ").expect("special nets")..];
    for (net, bond) in [("VPWR", "IO_BOND_u_vdd"), ("VGND", "IO_BOND_u_vss")] {
        let begin = nets
            .find(&format!("\n    - {net} "))
            .unwrap_or_else(|| panic!("no special net {net}"));
        let end = begin + nets[begin..].find(" + USE ").expect("the net's use");
        assert!(
            nets[begin..end].contains(&format!("( {bond} pad )")),
            "{}",
            &nets[begin..end]
        );
        // ... and no other bond pad
        assert_eq!(nets[begin..end].matches("IO_BOND_").count(), 1);
    }

    // The netlist for LVS: every bond pad an instance on its pad's net
    let text = powered_verilog(design, lef).expect("it is written");
    for line in [
        "demo_io__bond IO_BOND_u_clk (.pad(clk_PAD));",
        "demo_io__bond IO_BOND_u_q_2 (.pad(q_PAD[2]));",
        "demo_io__bond IO_BOND_u_vdd (.pad(VPWR));",
        "demo_io__bond IO_BOND_u_vss (.pad(VGND));",
    ] {
        assert!(text.contains(line), "the netlist lacks `{line}`:\n{text}");
    }
    assert_eq!(text.matches("demo_io__bond ").count(), 11);

    // The layout: the bond pad's cell, referenced once for each, and
    // each port's label on its bond pad
    let mut cells = Cells::default();
    let cell_bytes = cell_file(lef, NANOMETRES, 1);
    cells.read(&cell_bytes, "demo.gds").expect("the cells read");
    let (bytes, _) = write_gds(design, &wired, lef, &map(), &cells).expect("it is written");
    let file = read(&bytes);
    let top = &file.structures[&design.name];
    assert!(file.structures.contains_key("demo_io__bond"));
    assert_eq!(
        top.refs
            .iter()
            .filter(|(cell, ..)| *cell == "demo_io__bond")
            .count(),
        11
    );
    // The bond pad's layout is drawn round its centre: each is referred
    // to by the middle of the place it stands on, and its metal, 35 um
    // each way from there, covers that place whichever way it is turned
    assert!(file.structures["demo_io__bond"]
        .boxes
        .contains(&((70, 20), (-35_000, -35_000, 35_000, 35_000))));
    for bond in &ring.bonds {
        let (x0, y0, x1, y1) = ring.cells[bond.cell].covers();
        let middle = ((x0 + x1) / 2, (y0 + y1) / 2);
        assert!(
            top.refs
                .iter()
                .any(|(cell, _, _, at)| cell == "demo_io__bond" && *at == middle),
            "{} is not referred to at its middle",
            ring.cells[bond.cell].name
        );
    }
    for seat in &ring.ports {
        let outside = bond_name(&design.pins[seat.port].name);
        let bond = ring
            .bonds
            .iter()
            .find(|bond| bond.pad == seat.cell)
            .expect("the port's pad has a bond pad");
        let covers = ring.cells[bond.cell].covers();
        let (_, at, _) = top
            .texts
            .iter()
            .find(|(layer, _, text)| *text == outside && *layer == (70, 5))
            .unwrap_or_else(|| panic!("{outside} is labelled on the third layer"));
        assert!(at.0 >= covers.0 && at.0 <= covers.2 && at.1 >= covers.1 && at.1 <= covers.3);
        assert!(top.boxes.contains(&((70, 16), covers)), "{outside}");
    }
}

/// A pad library for the fixture's two signal pads, its tables straight
/// lines: an input pad's delay `in_ns` and an output pad's
/// `out_ns + out_ns_per_pf x load`, both whatever the edge that comes
/// in; edges leave as steps; the output pad's pin loads its net with
/// `pin_pf`
fn pad_library(name: &str, in_ns: f64, out_ns: f64, out_ns_per_pf: f64, pin_pf: f64) -> String {
    let table = |kind: &str, at_0: f64, at_10: f64| {
        format!(
            "{kind} (\"del\") {{ index_1(\"0, 10\"); index_2(\"0, 10\"); \
             values(\"{at_0}, {at_10}\", \"{at_0}, {at_10}\"); }}"
        )
    };
    let arc = |from: &str, at_0: f64, at_10: f64| {
        format!(
            "timing () {{ related_pin : \"{from}\"; timing_sense : positive_unate; {} {} {} {} }}",
            table("cell_rise", at_0, at_10),
            table("cell_fall", at_0, at_10),
            table("rise_transition", 0.0, 0.0),
            table("fall_transition", 0.0, 0.0),
        )
    };
    format!(
        r#"library ("{name}") {{
    delay_model : "table_lookup";
    time_unit : "1ns";
    capacitive_load_unit(1.0, "pf");
    lu_table_template ("del") {{
        variable_1 : "input_net_transition";
        variable_2 : "total_output_net_capacitance";
        index_1("0, 10");
        index_2("0, 10");
    }}
    cell ("demo_io__in") {{
        pad_cell : true;
        dont_use : true;
        pin ("pad") {{ direction : "input"; is_pad : true; capacitance : 1.0; }}
        pin ("p2c") {{ direction : "output"; function : "pad"; {into} }}
    }}
    cell ("demo_io__out") {{
        pad_cell : true;
        dont_use : true;
        pin ("c2p") {{ direction : "input"; capacitance : {pin_pf}; }}
        pin ("pad") {{ direction : "output"; is_pad : true; function : "c2p"; {out} }}
    }}
    cell ("demo_io__vdd") {{ pad_cell : true; }}
}}"#,
        into = arc("pad", in_ns, in_ns),
        out = arc("c2p", out_ns, out_ns + 10.0 * out_ns_per_pf),
    )
}

/// A pad library that measures its transition times between `lower` and
/// `upper` percent of the swing. Its output pad takes `per_ns` for
/// every nanosecond of the edge that comes in, by that measure, and
/// its bond pad's edge takes 4 ns, where the library allows 3.5 ns and
/// the pad's pin inside a picosecond; its input pad adds nothing.
fn pad_library_by_edge(name: &str, (lower, upper): (u32, u32), per_ns: f64) -> String {
    let table = |kind: &str, at_0: f64, at_10: f64| {
        format!(
            "{kind} (\"del\") {{ index_1(\"0, 10\"); index_2(\"0, 10\"); \
             values(\"{at_0}, {at_0}\", \"{at_10}, {at_10}\"); }}"
        )
    };
    let arc = |from: &str, delay: f64, edge: f64| {
        format!(
            "timing () {{ related_pin : \"{from}\"; timing_sense : positive_unate; {} {} {} {} }}",
            table("cell_rise", 0.0, delay),
            table("cell_fall", 0.0, delay),
            table("rise_transition", edge, edge),
            table("fall_transition", edge, edge),
        )
    };
    format!(
        r#"library ("{name}") {{
    delay_model : "table_lookup";
    time_unit : "1ns";
    capacitive_load_unit(1.0, "pf");
    default_max_transition : 3.5;
    slew_lower_threshold_pct_rise : {lower};
    slew_upper_threshold_pct_rise : {upper};
    slew_lower_threshold_pct_fall : {lower};
    slew_upper_threshold_pct_fall : {upper};
    lu_table_template ("del") {{
        variable_1 : "input_net_transition";
        variable_2 : "total_output_net_capacitance";
        index_1("0, 10");
        index_2("0, 10");
    }}
    cell ("demo_io__in") {{
        pad_cell : true;
        dont_use : true;
        pin ("pad") {{ direction : "input"; is_pad : true; capacitance : 1.0; }}
        pin ("p2c") {{ direction : "output"; function : "pad"; {into} }}
    }}
    cell ("demo_io__out") {{
        pad_cell : true;
        dont_use : true;
        pin ("c2p") {{ direction : "input"; capacitance : 0.0; max_transition : 0.001; }}
        pin ("pad") {{ direction : "output"; is_pad : true; function : "c2p"; {out} }}
    }}
    cell ("demo_io__vdd") {{ pad_cell : true; }}
}}"#,
        into = arc("pad", 0.0, 0.0),
        out = arc("c2p", 10.0 * per_ns, 4.0),
    )
}

// With the pads' own library a path begins at an input's bond pad and
// ends at an output's: the input pad's delay comes before the port's
// net, the output pad's pin loads the port's net, and its delay into
// what the bond pad drives comes after. Pads that add nothing (no
// delay, no load) time as the chip does without their library.
#[test]
fn with_the_pads_library_paths_run_from_bond_pad_to_bond_pad() {
    use skalp_lir::liberty::import_pad_library;
    use skalp_lir::pdk_netlist::TimedDesign;
    use skalp_place_route::asic::timing::{analyze, PadTiming, TimingOptions, TimingReport};
    let (built, _) = chip();
    let design = &built.placed.design;
    let timed = TimedDesign::of(&built.netlist, &built.constraints)
        .expect("the constraints settle")
        .expect("the design has a clock");
    let time = |pads: Option<(&str, f64)>| -> TimingReport {
        let library = pads.map(|(text, _)| {
            let (library, report) =
                import_pad_library(&parse_liberty(text).expect("the pad library parses"))
                    .expect("the pad library imports");
            // The two signal pads are read, the supply pad is none
            let read: Vec<&str> = report.imported.iter().map(|(n, _)| n.as_str()).collect();
            assert_eq!(read, ["demo_io__in", "demo_io__out"]);
            library
        });
        let libraries: Vec<_> = library.iter().map(|pads| (&built.library, pads)).collect();
        let timing = PadTiming {
            libraries: &libraries,
            load_ff: pads.map_or(0.0, |(_, load_ff)| load_ff),
        };
        analyze(
            &built.netlist,
            &built.library,
            design,
            &built.lef,
            &timed,
            &TimingOptions {
                rules: Some(&built.rules),
                paths: usize::MAX,
                propagated: true,
                pads: pads.map(|_| &timing),
                ..Default::default()
            },
        )
        .expect("the chip is timed")
    };
    // The latest arrival at each end, by its name
    let ends = |report: &TimingReport| -> std::collections::BTreeMap<String, f64> {
        report
            .setup
            .ends
            .iter()
            .map(|end| (end.pin.clone(), end.arrival_ps))
            .collect()
    };
    let plain = ends(&time(None));
    let outputs: Vec<&String> = plain.keys().filter(|pin| pin.starts_with("q[")).collect();
    let inner: Vec<&String> = plain.keys().filter(|pin| !pin.starts_with("q[")).collect();
    assert_eq!(outputs.len(), 4, "{plain:?}");
    assert!(!inner.is_empty());

    // Pads that add nothing
    let nothing = pad_library("none", 0.0, 0.0, 0.0, 0.0);
    assert_eq!(ends(&time(Some((&nothing, 0.0)))), plain);

    // An output pad's delay comes after the port: 1.5 ns, and 0.2 ns a
    // picofarad of what the bond pad drives
    let out = pad_library("out", 0.0, 1.5, 0.2, 0.0);
    let (unloaded, loaded) = (
        ends(&time(Some((&out, 0.0)))),
        ends(&time(Some((&out, 5000.0)))),
    );
    for pin in &outputs {
        assert!(
            (unloaded[*pin] - plain[*pin] - 1500.0).abs() < 1e-6,
            "{pin}"
        );
        assert!((loaded[*pin] - plain[*pin] - 2500.0).abs() < 1e-6, "{pin}");
    }
    for pin in &inner {
        assert_eq!(unloaded[*pin], plain[*pin], "{pin}");
    }

    // The pad's pin is a load on the port's net: the gate that drives
    // it is slower, and nothing else is
    let heavy = ends(&time(Some((
        &pad_library("heavy", 0.0, 0.0, 0.0, 0.05),
        0.0,
    ))));
    for pin in &outputs {
        assert!(
            heavy[*pin] > plain[*pin] + 1.0,
            "{pin}: {} {}",
            heavy[*pin],
            plain[*pin]
        );
    }

    // An input pad's delay comes before the port's net: the ends the
    // inputs reach are later by it, and the clock, which comes through
    // a pad of the same kind, reaches the flip-flops later by it too
    let into = time(Some((&pad_library("in", 0.7, 0.0, 0.0, 0.0), 0.0)));
    let before = time(None);
    let latency = |report: &TimingReport| report.clocks[0].latency_ps.expect("propagated");
    assert!((latency(&into).0 - latency(&before).0 - 700.0).abs() < 1e-6);
    assert!((latency(&into).1 - latency(&before).1 - 700.0).abs() < 1e-6);
    let into = ends(&into);
    for pin in &outputs {
        // Launched by a clock 0.7 ns later at its flip-flop
        assert!((into[*pin] - plain[*pin] - 700.0).abs() < 1e-6, "{pin}");
    }

    // The paths say so: an output's ends at its bond pad, after the
    // port, with the pad's delay between; an input's begins at its
    // bond pad, the pad's delay before the port
    let report = time(Some((&pad_library("both", 0.7, 1.5, 0.0, 0.0), 0.0)));
    let mut began_at_a_pad = 0;
    for end in &report.setup.ends {
        let (first, last) = (&end.path[0], &end.path[end.path.len() - 1]);
        if end.pin.starts_with("q[") {
            let before = &end.path[end.path.len() - 2];
            assert_eq!(last.pin, end.pin.replace("q[", "q_PAD["));
            assert_eq!(last.cell, "demo_io__out");
            assert_eq!(before.pin, end.pin);
            assert!((last.arrival_ps - before.arrival_ps - 1500.0).abs() < 1e-6);
            assert!((last.arrival_ps - end.arrival_ps).abs() < 1e-6);
        }
        assert!(!first.pin.starts_with("a["), "{} begins at a port", end.pin);
        if first.pin.starts_with("a_PAD[") {
            began_at_a_pad += 1;
            let port = &end.path[1];
            assert_eq!(port.pin, first.pin.replace("a_PAD[", "a["));
            assert_eq!(first.cell, "demo_io__in");
            assert!((port.arrival_ps - first.arrival_ps - 700.0).abs() < 1e-6);
        }
    }
    let from_ports = time(None)
        .setup
        .ends
        .iter()
        .filter(|end| end.path[0].pin.starts_with("a["))
        .count();
    assert_eq!(began_at_a_pad, from_ports);

    // A pad library may measure an edge between other points of the
    // swing than the cells' library (which says 20% to 80%). An edge
    // that reaches an output's pad is then read in the pad's tables by
    // the pads' measure: from 10% to 90% it takes 4/3 as long, and so
    // does a pad's delay that grows with it. The limits the pads'
    // library sets on the edges at a pad's pins are checked in that
    // measure too.
    let (as_cells, wider) = (
        time(Some((&pad_library_by_edge("same", (20, 80), 0.5), 0.0))),
        time(Some((&pad_library_by_edge("wider", (10, 90), 0.5), 0.0))),
    );
    let step = |report: &TimingReport, pin: &str| -> f64 {
        let end = report
            .setup
            .ends
            .iter()
            .find(|end| end.pin == pin)
            .expect("the output is an end");
        end.path[end.path.len() - 1].arrival_ps - end.path[end.path.len() - 2].arrival_ps
    };
    let slow = |report: &TimingReport, pin: &str| -> (f64, f64) {
        let pads = report.pads.as_ref().expect("the pads are timed");
        let found: Vec<_> = pads.slow.iter().filter(|(name, ..)| name == pin).collect();
        assert_eq!(found.len(), 1, "{pin}: {:?}", pads.slow);
        (found[0].1, found[0].2)
    };
    for pin in &outputs {
        let (same, more) = (step(&as_cells, pin), step(&wider, pin));
        assert!(same > 1.0, "{pin}: {same}");
        assert!(
            (more - same * 4.0 / 3.0).abs() < 1e-6,
            "{pin}: {same} {more}"
        );
        // The edge inside, slower than the pad's pin allows: half a
        // nanosecond of delay for each of its nanoseconds
        let (inside, most) = slow(&as_cells, pin);
        assert!((inside * 0.5 - same).abs() < 1e-6 && most == 1.0, "{pin}");
        let (inside, most) = slow(&wider, pin);
        assert!((inside * 0.5 - more).abs() < 1e-6 && most == 1.0, "{pin}");
        // The bond pad's edge is the table's own 4 ns in either measure
        let bond = pin.replace("q[", "q_PAD[");
        for report in [&as_cells, &wider] {
            let (outside, most) = slow(report, &bond);
            assert!((outside - 4000.0).abs() < 1e-6 && most == 3500.0, "{bond}");
        }
    }
    // The pads timed before set no such limit and break none
    assert_eq!(report.pads.as_ref().expect("timed").slow, []);

    // A corner timed without its pads' library is refused
    let other = built.library.clone();
    let (pads, _) =
        import_pad_library(&parse_liberty(&nothing).expect("it parses")).expect("it imports");
    let libraries = [(&other, &pads)];
    let timing = PadTiming {
        libraries: &libraries,
        load_ff: 0.0,
    };
    let error = analyze(
        &built.netlist,
        &built.library,
        design,
        &built.lef,
        &timed,
        &TimingOptions {
            rules: Some(&built.rules),
            pads: Some(&timing),
            ..Default::default()
        },
    )
    .expect_err("no pad library goes with this one");
    assert!(
        error.to_string().contains("no pad library goes with"),
        "{error}"
    );
}

// Load repair takes an input's pad as what drives the port's net, with
// the most the pads' library lets it drive. A net heavier than that
// gets one buffer where the pad's wire enters the core, all its
// readers behind it, and the pad is then within its limit; a net on
// which such a buffer would take little off the pad (the wire to the
// core is most of what the pad drives) is left as it is and named.
// Pads that may drive anything change nothing.
#[test]
fn a_net_too_heavy_for_its_input_pad_gets_one_buffer_at_the_cores_edge() {
    use skalp_lir::liberty::import_pad_library;
    use skalp_lir::pdk_netlist::TimedDesign;
    use skalp_place_route::asic::pads::pad_drivers;
    use skalp_place_route::asic::timing::{analyze, PadTiming, TimingOptions};
    use skalp_place_route::asic::NetPin;
    let cells = {
        let liberty = parse_liberty(LIBERTY).expect("the library parses");
        let clock_buffers = vec!["demo_sc__buf_4".to_string(), "demo_sc__buf_8".to_string()];
        import_liberty_with(&liberty, &clock_buffers, &clock_buffers, &[])
            .expect("the library imports")
            .0
    };
    // An input pad that may drive `limit_pf`
    let pads_allowing = |limit_pf: f64| {
        let text = pad_library("limited", 0.1, 0.0, 0.0, 0.0).replace(
            "function : \"pad\";",
            &format!("function : \"pad\"; max_capacitance : {limit_pf};"),
        );
        import_pad_library(&parse_liberty(&text).expect("the pad library parses"))
            .expect("the pad library imports")
            .0
    };
    // The chip built with load repair knowing the pads or not, and
    // what each input pad over its limit drives, in femtofarads
    let build = |pads_library: &skalp_lir::TechLibrary, known: bool| {
        let repair = RepairOptions {
            pads: if known {
                pad_drivers(&cells, pads_library)
            } else {
                Default::default()
            },
            ..Default::default()
        };
        let (built, _) = chip_repaired(pads(), repair);
        let timed = TimedDesign::of(&built.netlist, &built.constraints)
            .expect("the constraints settle")
            .expect("the design has a clock");
        let libraries = [(&built.library, pads_library)];
        let timing = PadTiming {
            libraries: &libraries,
            load_ff: 0.0,
        };
        let report = analyze(
            &built.netlist,
            &built.library,
            &built.placed.design,
            &built.lef,
            &timed,
            &TimingOptions {
                rules: Some(&built.rules),
                propagated: true,
                pads: Some(&timing),
                ..Default::default()
            },
        )
        .expect("the chip is timed");
        let over: std::collections::BTreeMap<String, f64> = report
            .pads
            .expect("the pads are timed")
            .overloaded
            .into_iter()
            .map(|(pin, load_ff, _)| (pin, load_ff))
            .collect();
        (built, over)
    };
    // The cell pins that read a net
    let readers = |built: &Built, net: &str| -> Vec<(String, String)> {
        let design = &built.placed.design;
        let net = design
            .nets
            .iter()
            .find(|n| n.name == net)
            .expect("the net is in the design");
        net.pins
            .iter()
            .filter_map(|pin| match pin {
                NetPin::Cell { component, pin } => {
                    Some((design.components[*component].cell.clone(), pin.clone()))
                }
                NetPin::Port(_) => None,
            })
            .collect()
    };
    let inputs = ["a[0]", "a[1]", "a[2]", "a[3]"];

    // Pads that may drive anything: the chip is the one built without
    // them
    let any = pads_allowing(1000.0);
    let (plain, over) = build(&any, false);
    assert!(over.is_empty(), "{over:?}");
    let (same, over) = build(&any, true);
    assert!(over.is_empty(), "{over:?}");
    assert_eq!(same.netlist.cells.len(), plain.netlist.cells.len());
    for net in inputs {
        assert_eq!(readers(&same, net), readers(&plain, net), "{net}");
    }

    // Pads that may drive 15 fF, less than any input's net weighs
    let few = pads_allowing(0.015);
    let (before, heavy) = build(&few, false);
    for net in inputs {
        assert!(heavy[net] > 15.0, "{net}: {heavy:?}");
        assert_eq!(readers(&before, net), readers(&plain, net), "{net}");
    }
    let (after, left) = build(&few, true);
    let mut buffered = 0;
    for net in inputs {
        let (was, now) = (readers(&before, net), readers(&after, net));
        if now == was {
            // Left alone: still too heavy, and said so
            assert!(left[net] > 15.0, "{net}: {left:?}");
            let unrepaired = &after.placed.repair.as_ref().expect("repaired").unrepaired;
            assert!(unrepaired.iter().any(|name| name == net), "{net}");
            continue;
        }
        // One buffer on the pad's net, with what the net's readers were
        // behind it and nothing else
        buffered += 1;
        assert_eq!(now.len(), 1, "{net}: {now:?}");
        assert!(now[0].0.starts_with("demo_sc__buf_"), "{net}: {now:?}");
        let design = &after.placed.design;
        let at = |name: &str| {
            design
                .nets
                .iter()
                .position(|n| n.name == name)
                .expect("the net is in the design")
        };
        let buffer = design.nets[at(net)]
            .pins
            .iter()
            .find_map(|pin| match pin {
                NetPin::Cell { component, .. } => Some(*component),
                NetPin::Port(_) => None,
            })
            .expect("the buffer reads the net");
        let behind: Vec<(String, String)> = design
            .nets
            .iter()
            .enumerate()
            .filter(|(n, _)| *n != at(net))
            .filter(|(_, n)| {
                n.pins.iter().any(
                    |pin| matches!(pin, NetPin::Cell { component, .. } if *component == buffer),
                )
            })
            .flat_map(|(_, n)| &n.pins)
            .filter_map(|pin| match pin {
                NetPin::Cell { component, pin } if *component != buffer => {
                    Some((design.components[*component].cell.clone(), pin.clone()))
                }
                _ => None,
            })
            .collect();
        assert_eq!(behind, was, "{net}");
        // The pad is within its limit, and lighter by a tenth at least
        assert!(!left.contains_key(net), "{net}: {left:?}");
        // The buffer stands in the core's column nearest the pads of
        // the inputs, which are on the west
        let (x0, _, x1, _) = design.core();
        let buffer = &design.components[buffer];
        assert!(
            buffer.x - x0 < (x1 - x0) / 2,
            "{net}: the buffer at {} in a core from {x0} to {x1}",
            buffer.x
        );
    }
    // Both happen on this chip: the two lighter nets are repaired, and
    // on the two whose wire is most of the load nothing is added
    assert_eq!(buffered, 2, "{left:?}");
    assert_eq!(
        after.netlist.cells.len(),
        before.netlist.cells.len() + buffered
    );

    // Pads that may drive next to nothing: no net can be brought
    // within the limit, and still a net gets one buffer at most, not
    // one more in every round of repair
    let none = pads_allowing(0.000001);
    let (least, left) = build(&none, true);
    let changed = inputs
        .iter()
        .filter(|net| readers(&least, net) != readers(&before, net))
        .count();
    assert!(changed >= 2, "{left:?}");
    assert_eq!(
        least.netlist.cells.len(),
        before.netlist.cells.len() + changed
    );
    for net in inputs {
        assert!(left.contains_key(net), "{net}: {left:?}");
    }
}

// After routing a pad's wire can weigh far more than it was taken to
// as placed. Repair then goes by what the analysis measured: a pad's
// net within its limit by the wire as placed and over it as measured
// gets its buffer; and where a buffer stands at the core's edge
// already and its pin is what puts the pad over, a buffer of the same
// kind with a lighter pin takes its place.
#[test]
fn a_pad_measured_over_its_limit_is_repaired_by_that_measure() {
    use skalp_lir::liberty::import_pad_library;
    use skalp_lir::pdk_netlist::{physical_netlist, TimedDesign};
    use skalp_place_route::asic::pads::pad_drivers;
    use skalp_place_route::asic::repair::repair_round;
    use skalp_place_route::asic::timing::{analyze, NetSlew, PadTiming, TimingOptions};
    // The cells with a light pin on one buffer: 0.5 fF where every
    // other buffer's weighs 2 fF
    let cells_with_light = |buffer: &str| -> skalp_lir::TechLibrary {
        let head = format!("cell (\"{buffer}\") {{");
        let at = LIBERTY.find(&head).expect("the buffer is in the library");
        let pin = "capacitance : 0.002;";
        let within = LIBERTY[at..].find(pin).expect("the buffer has its pin") + at;
        let text = format!(
            "{}capacitance : 0.0005;{}",
            &LIBERTY[..within],
            &LIBERTY[within + pin.len()..]
        );
        let clock_buffers = vec!["demo_sc__buf_4".to_string(), "demo_sc__buf_8".to_string()];
        import_liberty_with(
            &parse_liberty(&text).expect("the library parses"),
            &clock_buffers,
            &clock_buffers,
            &[],
        )
        .expect("the library imports")
        .0
    };
    let pads_allowing = |limit_pf: f64| {
        let text = pad_library("limited", 0.1, 0.0, 0.0, 0.0).replace(
            "function : \"pad\";",
            &format!("function : \"pad\"; max_capacitance : {limit_pf};"),
        );
        import_pad_library(&parse_liberty(&text).expect("the pad library parses"))
            .expect("the pad library imports")
            .0
    };
    // What the analysis measures on a chip, with the pads' library
    let measure = |built: &Built, pads_library: &skalp_lir::TechLibrary| {
        let timed = TimedDesign::of(&built.netlist, &built.constraints)
            .expect("the constraints settle")
            .expect("the design has a clock");
        let libraries = [(&built.library, pads_library)];
        let timing = PadTiming {
            libraries: &libraries,
            load_ff: 0.0,
        };
        analyze(
            &built.netlist,
            &built.library,
            &built.placed.design,
            &built.lef,
            &timed,
            &TimingOptions {
                rules: Some(&built.rules),
                propagated: true,
                pads: Some(&timing),
                ..Default::default()
            },
        )
        .expect("the chip is timed")
        .net_slew_ps
    };
    // One round of repair on a chip, by what was measured, with one
    // net's measured load said to be another
    let round = |built: &Built,
                 cells: &skalp_lir::TechLibrary,
                 pads_library: &skalp_lir::TechLibrary,
                 said: Option<(&str, f64)>| {
        let design = &built.placed.design;
        let mut measured: Vec<Option<NetSlew>> = measure(built, pads_library);
        if let Some((net, load_ff)) = said {
            let n = design
                .nets
                .iter()
                .position(|n| n.name == net)
                .expect("the net is in the design");
            measured[n].as_mut().expect("the net is measured").load_ff = load_ff;
        }
        let mut netlist = built.netlist.clone();
        let view = physical_netlist(&netlist, cells).expect("the netlist can be placed");
        let options = RepairOptions {
            rules: Some(built.rules.clone()),
            pads: pad_drivers(cells, pads_library),
            ..Default::default()
        };
        let round = repair_round(
            &mut netlist,
            cells,
            &view,
            design,
            &built.lef,
            &options,
            Some(&measured),
        )
        .expect("the round runs");
        (round, netlist)
    };
    // The cells that read a net of the netlist
    let reads = |netlist: &skalp_lir::GateNetlist, net: &str| -> Vec<String> {
        let id = netlist
            .nets
            .iter()
            .find(|n| n.name == net)
            .expect("the net is in the netlist")
            .id;
        netlist
            .cells
            .iter()
            .filter(|cell| cell.inputs.contains(&id))
            .map(|cell| cell.cell_type.clone())
            .collect()
    };

    // A chip built with no pad known to repair, and pads that may
    // drive 20 fF: `a[2]` weighs less as placed, and nothing is done
    // to it; measured at 30 fF it gets one buffer before all it drove
    let roomy = pads_allowing(0.020);
    let (plain, _) = chip();
    let was = reads(&plain.netlist, "a[2]");
    let (as_placed, netlist) = round(&plain, &plain.library, &roomy, None);
    assert!(!as_placed.overloaded.iter().any(|net| net == "a[2]"));
    assert_eq!(reads(&netlist, "a[2]"), was);
    let (as_measured, netlist) = round(&plain, &plain.library, &roomy, Some(("a[2]", 30.0)));
    assert!(as_measured.overloaded.iter().any(|net| net == "a[2]"));
    assert_eq!(as_measured.buffers, as_placed.buffers + 1);
    let now = reads(&netlist, "a[2]");
    assert_eq!(now.len(), 1, "{now:?}");
    assert!(now[0].starts_with("demo_sc__buf_"), "{now:?}");

    // A chip built with pads that may drive 15 fF: `a[1]` has its
    // buffer at the core's edge and its pad is within the limit.
    // Measured 1 fF over it, the buffer's pin of 2 fF is what puts it
    // over: with a pin of 0.5 fF on another buffer that drives the
    // same in time, that one takes its place
    let few = pads_allowing(0.015);
    let (buffered, _) = chip_repaired(
        pads(),
        RepairOptions {
            pads: pad_drivers(&plain.library, &few),
            ..Default::default()
        },
    );
    let stands = reads(&buffered.netlist, "a[1]");
    assert_eq!(stands.len(), 1, "{stands:?}");
    let lighter = if stands[0] == "demo_sc__buf_1" {
        "demo_sc__buf_2"
    } else {
        "demo_sc__buf_1"
    };
    let cells = cells_with_light(lighter);
    let (as_it_is, netlist) = round(&buffered, &cells, &few, None);
    assert_eq!(as_it_is.resized, 0, "{as_it_is:?}");
    assert_eq!(reads(&netlist, "a[1]"), stands);
    let (over, netlist) = round(&buffered, &cells, &few, Some(("a[1]", 16.0)));
    assert!(over.overloaded.iter().any(|net| net == "a[1]"));
    assert_eq!(
        (over.resized, over.buffers),
        (1, as_it_is.buffers),
        "{over:?}"
    );
    assert_eq!(reads(&netlist, "a[1]"), [lighter]);
    // With every pin as heavy as the one that stands, nothing is to
    // be gained and nothing is changed
    let (same, netlist) = round(&buffered, &buffered.library, &few, Some(("a[1]", 16.0)));
    assert_eq!(same.resized, 0, "{same:?}");
    assert_eq!(reads(&netlist, "a[1]"), stands);
}

/// How far the wires of different pads run beside each other with
/// fewer than two tracks free between them: by layer, over every pair
/// of pads' nets, the length two pieces along the layer's tracks share
/// where the tracks they lie on are one or two apart
fn side_by_side(built: &Built, wired: &Wired) -> i64 {
    let design = &built.placed.design;
    let ring = design.ring.as_ref().expect("the design has its ring");
    let of_pads: Vec<usize> = ring
        .ports
        .iter()
        .map(|seat| design.pins[seat.port].net)
        .collect();
    // Layer, whether along x, the track, and the reach along it
    let mut pieces: Vec<(usize, usize, bool, i64, i64, i64)> = Vec::new();
    for &net in &of_pads {
        for s in &wired.nets[net].as_ref().expect("the net is drawn").segments {
            let along_x = s.from.1 == s.to.1;
            let (track, a, b) = if along_x {
                (s.from.1, s.from.0, s.to.0)
            } else {
                (s.from.0, s.from.1, s.to.1)
            };
            pieces.push((net, s.layer, along_x, track, a.min(b), a.max(b)));
        }
    }
    let step = |layer: usize, along_x: bool| {
        let name = &built.lef.layers[layer].name;
        design
            .tracks
            .iter()
            .find(|tracks| &tracks.layer == name && tracks.at_x != along_x)
            .map(|tracks| tracks.step)
    };
    let mut shared = 0;
    for (i, a) in pieces.iter().enumerate() {
        for b in &pieces[i + 1..] {
            if a.0 == b.0 || a.1 != b.1 || a.2 != b.2 {
                continue;
            }
            // Pieces across a layer's direction lie on no tracks of it
            let Some(step) = step(a.1, a.2) else {
                continue;
            };
            let apart = (a.3 - b.3).abs();
            if apart == 0 || apart > 2 * step {
                continue;
            }
            shared += (a.5.min(b.5) - a.4.max(b.4)).max(0);
        }
    }
    shared
}

#[test]
fn the_wires_of_two_pads_keep_two_tracks_between_them() {
    // What the router lets through: a few microns where two wires pass
    // on their ways to pins. Measured with the router's price for a
    // pad's wire beside another pad's left out, the wires of this chip
    // ran side by side for 90 um, and those of the chip below for
    // 263 um; with it for 2.3 um and 3.4 um
    let passing = 10_000;

    // Four inputs on the west, four outputs on the east
    let (built, wired) = chip();
    joined_to_its_pads(&built, &wired);
    let shared = side_by_side(&built, &wired);
    assert!(shared < passing, "{shared}");

    // The inputs on the south beside the clock's pad: six pads in a row
    // of 480 um whose wires all turn towards a core far narrower, on
    // the same few tracks above the ring unless they are kept apart
    let mut gathered = pads();
    let inputs = std::mem::take(&mut gathered.west);
    gathered.south.splice(0..0, inputs);
    let (built, wired) = chip_in(gathered);
    joined_to_its_pads(&built, &wired);
    let shared = side_by_side(&built, &wired);
    assert!(shared < passing, "{shared}");
}
