//! Tests of placement on standard cells, on the made-up cells of
//! `tests/fixtures/pdk/demo_sc.lef`

use super::design::{Design, NetPin, Orient, Status, Terminals};
use super::floorplan::{floorplan, FloorplanOptions};
use super::lef::{Direction, Lef, MacroClass, PinUse};
use super::{check, def, legalize, place, place_design, AsicError};
use skalp_lir::pdk_netlist::{PhysicalInstance, PhysicalNetlist, PhysicalPort};

const LEF: &str = include_str!("../../../../tests/fixtures/pdk/demo_sc.lef");

pub(super) fn demo_lef() -> Lef {
    let mut lef = Lef::default();
    lef.read_text(LEF, "demo_sc.lef")
        .expect("the fixture reads");
    lef.finish().expect("the fixture is complete")
}

pub(super) fn with_taps() -> FloorplanOptions {
    FloorplanOptions {
        tap: Some(("demo_sc__tap_1".to_string(), 13.0)),
        ..Default::default()
    }
}

/// A `side` by `side` mesh of NAND gates: each drives the gate to its
/// right and the gate above it; the left column is fed by input ports and
/// the right column drives output ports. Its best placement is the mesh
/// itself.
pub(super) fn mesh(side: usize) -> PhysicalNetlist {
    let mut netlist = PhysicalNetlist {
        name: "mesh".to_string(),
        nets: Vec::new(),
        net_ids: Vec::new(),
        ports: Vec::new(),
        instances: Vec::new(),
    };
    let net = |name: String, netlist: &mut PhysicalNetlist| {
        netlist.nets.push(name);
        netlist.nets.len() - 1
    };
    // Net driven by gate (row, column); column 0 inputs come from ports
    let mut out: Vec<Vec<usize>> = Vec::new();
    let mut from_port: Vec<usize> = Vec::new();
    for row in 0..side {
        let input = net(format!("in[{row}]"), &mut netlist);
        netlist.ports.push(PhysicalPort {
            name: format!("in[{row}]"),
            is_input: true,
            net: input,
        });
        from_port.push(input);
        let mut driven = Vec::new();
        for column in 0..side {
            driven.push(if column + 1 == side {
                let n = net(format!("out[{row}]"), &mut netlist);
                netlist.ports.push(PhysicalPort {
                    name: format!("out[{row}]"),
                    is_input: false,
                    net: n,
                });
                n
            } else {
                net(format!("n_{row}_{column}"), &mut netlist)
            });
        }
        out.push(driven);
    }
    for row in 0..side {
        for column in 0..side {
            let a = if column == 0 {
                from_port[row]
            } else {
                out[row][column - 1]
            };
            let b = if row == 0 { a } else { out[row - 1][column] };
            netlist.instances.push(PhysicalInstance {
                name: format!("U{}", row * side + column),
                cell: "demo_sc__nand2_1".to_string(),
                connections: vec![
                    ("A".to_string(), a),
                    ("B".to_string(), b),
                    ("Y".to_string(), out[row][column]),
                ],
                clock: None,
            });
        }
    }
    netlist
}

#[test]
fn the_lef_reader_keeps_what_placement_uses() {
    let lef = demo_lef();
    assert_eq!(lef.dbu_per_micron, 1000);
    assert_eq!(lef.manufacturing_grid, Some(0.005));
    let site = &lef.sites["demo_core"];
    assert_eq!((site.width, site.height, site.is_core), (0.46, 2.72, true));

    // Routing layers only, lowest first, with their tracks
    let names: Vec<&str> = lef.layers.iter().map(|l| l.name.as_str()).collect();
    assert_eq!(names, ["li1", "met1", "met2", "met3"]);
    let li1 = &lef.layers[0];
    assert_eq!(li1.direction, Direction::Vertical);
    assert_eq!((li1.pitch, li1.offset), ((0.46, 0.34), (0.23, 0.17)));
    let met3 = &lef.layers[3];
    assert_eq!(met3.direction, Direction::Horizontal);
    assert_eq!((met3.pitch, met3.offset), ((0.68, 0.68), (0.34, 0.34)));
    assert_eq!((met3.width, met3.min_area), (0.3, Some(0.24)));

    let flop = &lef.macros["demo_sc__dfxtp_1"];
    assert_eq!((flop.width, flop.height), (7.36, 2.72));
    assert_eq!(flop.class, MacroClass::Core);
    assert_eq!(flop.site.as_deref(), Some("demo_core"));
    assert_eq!(flop.pins["CLK"].pin_use, PinUse::Clock);
    assert_eq!(flop.pins["VPWR"].pin_use, PinUse::Power);
    let (x, y) = flop.pins["D"].center().unwrap();
    assert!(
        (x - 0.69).abs() < 1e-9 && (y - 1.33).abs() < 1e-9,
        "{x} {y}"
    );
    assert_eq!(lef.macros["demo_sc__tap_1"].class, MacroClass::WellTap);

    // Pins go above the layers the cells use: li1 and met1
    let (horizontal, vertical) = lef.pin_layers(["demo_sc__dfxtp_1"]).unwrap();
    assert_eq!(
        (horizontal.name.as_str(), vertical.name.as_str()),
        ("met3", "met2")
    );
}

#[test]
fn the_lef_reader_reads_polygons_and_skips_what_it_does_not_use() {
    let text = r#"
        VERSION 5.8 ;
        UNITS
          CAPACITANCE PICOFARADS 1 ;
          DATABASE MICRONS 2000 ;
        END UNITS
        PROPERTYDEFINITIONS
          LAYER LEF58_TYPE STRING ;
        END PROPERTYDEFINITIONS
        SITE core SYMMETRY Y ; CLASS CORE ; SIZE 0.2 BY 1.4 ; END core
        LAYER poly TYPE MASTERSLICE ; PROPERTY LEF58_TYPE "TYPE X ; END poly" ; END poly
        LAYER M1 TYPE ROUTING ; DIRECTION HORIZONTAL ; PITCH 0.2 ;
          SPACINGTABLE PARALLELRUNLENGTH 0 WIDTH 0 0.1 ; END M1
        VIARULE via1 GENERATE
          LAYER M1 ; ENCLOSURE 0.01 0.01 ;
        END via1
        MACRO odd
          CLASS CORE TIEHIGH ;
          SIZE 0.4 BY 1.4 ;
          SITE core ;
          PIN Z
            DIRECTION OUTPUT ;
            PORT
              LAYER M1 ;
                POLYGON 0.1 0.1 0.3 0.1 0.3 0.5 0.2 0.5 0.2 0.3 0.1 0.3 ;
                RECT MASK 1 0.0 1.0 0.1 1.2 ;
            END
          END Z
          OBS
            LAYER M2 ;
              RECT 0 0 0.4 1.4 ;
          END
        END odd
        END LIBRARY
    "#;
    let mut lef = Lef::default();
    lef.read_text(text, "odd.lef").unwrap();
    let lef = lef.finish().unwrap();
    assert_eq!(lef.dbu_per_micron, 2000);
    assert_eq!(lef.layers.len(), 1);
    // No OFFSET: the first track is half a pitch in
    assert_eq!(lef.layers[0].offset, (0.1, 0.1));
    let odd = &lef.macros["odd"];
    assert_eq!(odd.class, MacroClass::Tie);
    assert_eq!(odd.layers_used, ["M1", "M2"]);
    let shapes = &odd.pins["Z"].shapes;
    assert_eq!(shapes.len(), 2);
    assert_eq!(
        (
            shapes[0].1.x0,
            shapes[0].1.y0,
            shapes[0].1.x1,
            shapes[0].1.y1
        ),
        (0.1, 0.1, 0.3, 0.5)
    );
    assert_eq!(shapes[1].1.x1, 0.1);
    assert_eq!(lef.dbu(0.2), 400);
}

// A cell's shapes are drawn from its point of origin, which `ORIGIN`
// may put off the outline's corner (a bond pad drawn round its centre).
// The pin and the blocked metal are kept from the corner, where every
// other cell's are; an ORIGIN after the shapes counts as one before
#[test]
fn the_lef_reader_takes_a_cells_shapes_from_its_outlines_corner() {
    let text = r#"
        VERSION 5.8 ;
        UNITS DATABASE MICRONS 1000 ; END UNITS
        SITE core SYMMETRY Y ; CLASS CORE ; SIZE 0.2 BY 1.4 ; END core
        LAYER M1 TYPE ROUTING ; DIRECTION HORIZONTAL ; PITCH 0.2 ; WIDTH 0.1 ; END M1
        MACRO bond
          CLASS COVER BUMP ;
          ORIGIN 35 30 ;
          SIZE 70 BY 60 ;
          PIN pad
            DIRECTION INOUT ;
            PORT
              LAYER M1 ;
                RECT -35 -30 35 30 ;
            END
          END pad
          OBS
            LAYER M1 ;
              RECT -10 -5 10 5 ;
          END
        END bond
        MACRO late
          CLASS COVER ;
          SIZE 4 BY 2 ;
          PIN a PORT LAYER M1 ; RECT 0 -1 1 0 ; END END a
          ORIGIN 1 1 ;
        END late
        MACRO plain
          SIZE 0.4 BY 1.4 ;
          SITE core ;
          PIN a PORT LAYER M1 ; RECT 0.1 0.1 0.2 0.2 ; END END a
        END plain
        END LIBRARY
    "#;
    let mut lef = Lef::default();
    lef.read_text(text, "bond.lef").unwrap();
    let lef = lef.finish().unwrap();
    let corners = |r: &super::lef::Rect| (r.x0, r.y0, r.x1, r.y1);
    let bond = &lef.macros["bond"];
    assert_eq!(bond.origin, (35.0, 30.0));
    assert_eq!(
        corners(&bond.pins["pad"].shapes[0].1),
        (0.0, 0.0, 70.0, 60.0)
    );
    assert_eq!(corners(&bond.obstructions[0].1), (25.0, 25.0, 45.0, 35.0));
    let late = &lef.macros["late"];
    assert_eq!(corners(&late.pins["a"].shapes[0].1), (1.0, 0.0, 2.0, 1.0));
    let plain = &lef.macros["plain"];
    assert_eq!(plain.origin, (0.0, 0.0));
    assert_eq!(corners(&plain.pins["a"].shapes[0].1), (0.1, 0.1, 0.2, 0.2));
}

// gf180mcu's technology LEF writes its site's class in lower case
#[test]
fn the_lef_reader_takes_a_class_in_either_case() {
    let text = r#"
        VERSION 5.8 ;
        UNITS DATABASE MICRONS 2000 ; END UNITS
        SITE unit SYMMETRY Y ; CLASS core ; SIZE 0.56 BY 3.92 ; END unit
        LAYER Metal2 TYPE ROUTING ; DIRECTION VERTICAL ; PITCH 0.56 ; WIDTH 0.28 ; END Metal2
        MACRO tap CLASS core WELLTAP ; SIZE 1.12 BY 3.92 ; SITE unit ; END tap
        MACRO gate CLASS Core ; SIZE 1.12 BY 3.92 ; SITE unit ; END gate
        END LIBRARY
    "#;
    let mut lef = Lef::default();
    lef.read_text(text, "lower.lef").unwrap();
    let lef = lef
        .finish()
        .expect("a site of class core is the cells' site");
    assert_eq!(lef.macros["tap"].class, MacroClass::WellTap);
    assert_eq!(lef.macros["gate"].class, MacroClass::Core);
}

#[test]
fn the_lef_reader_keeps_the_antenna_rules_of_layers_and_pins() {
    use super::lef::Antenna;
    // The two ways PDKs state them: sky130 with tables by the area of
    // the diffusion, gf180mcu with plain numbers
    let text = r#"
        VERSION 5.8 ;
        UNITS DATABASE MICRONS 1000 ; END UNITS
        SITE unit SYMMETRY Y ; CLASS CORE ; SIZE 0.46 BY 2.72 ; END unit
        LAYER met1 TYPE ROUTING ; DIRECTION HORIZONTAL ; PITCH 0.34 ; WIDTH 0.14 ;
          THICKNESS 0.35 ;
          ANTENNAMODEL OXIDE1 ;
          ANTENNADIFFSIDEAREARATIO PWL ( ( 0 400 ) ( 0.0125 400 ) ( 0.0225 2609 ) ( 22.5 11600 ) ) ;
        END met1
        LAYER via TYPE CUT ; WIDTH 0.15 ; SPACING 0.17 ;
          ANTENNADIFFAREARATIO PWL ( ( 0 6 ) ( 0.0125 6 ) ( 0.0225 6.81 ) ( 22.5 816 ) ) ;
        END via
        LAYER met2 TYPE ROUTING ; DIRECTION VERTICAL ; PITCH 0.46 ; WIDTH 0.14 ;
          THICKNESS 0.54 ;
          ANTENNASIDEAREARATIO 400 ;
          ANTENNADIFFSIDEAREARATIO 450 ;
          ANTENNAGATEPLUSDIFF 2 ;
          ANTENNASIDEAREAFACTOR 1.5 DIFFUSEONLY ;
        END met2
        MACRO gate CLASS CORE ; SIZE 0.92 BY 2.72 ; SITE unit ;
          PIN A DIRECTION INPUT ; ANTENNAGATEAREA 0.126 ;
            PORT LAYER met1 ; RECT 0.1 0.1 0.2 0.2 ; END END A
          PIN Y DIRECTION OUTPUT ; ANTENNADIFFAREA 0.4347 ; ANTENNADIFFAREA 0.2 LAYER met1 ;
            PORT LAYER met1 ; RECT 0.5 0.1 0.6 0.2 ; END END Y
        END gate
        END LIBRARY
    "#;
    let mut lef = Lef::default();
    lef.read_text(text, "antenna.lef").unwrap();
    let lef = lef.finish().unwrap();
    let (met1, met2) = (&lef.layers[0], &lef.layers[1]);
    assert_eq!((met1.thickness, met2.thickness), (0.35, 0.54));
    assert_eq!(met1.antenna.side_ratio, None);
    assert_eq!(
        met1.antenna.diff_side_ratio,
        [
            (0.0, 400.0),
            (0.0125, 400.0),
            (0.0225, 2609.0),
            (22.5, 11600.0)
        ]
    );
    assert!(met1.antenna.any() && met1.antenna.diff_area_ratio.is_empty());
    assert_eq!(met1.antenna.side_factor, (1.0, false));
    let cut = met1.cut_above.as_ref().expect("the cut layer is read");
    assert_eq!(cut.antenna.diff_area_ratio.len(), 4);
    assert_eq!(cut.antenna.diff_side_ratio, Vec::new());
    assert_eq!(met2.antenna.side_ratio, Some(400.0));
    assert_eq!(met2.antenna.diff_side_ratio, [(0.0, 450.0)]);
    assert_eq!(met2.antenna.gate_plus_diff, 2.0);
    assert_eq!(met2.antenna.side_factor, (1.5, true));
    let gate = &lef.macros["gate"];
    assert_eq!(
        (gate.pins["A"].gate_area, gate.pins["A"].diff_area),
        (0.126, 0.0)
    );
    assert_eq!(
        (gate.pins["Y"].gate_area, gate.pins["Y"].diff_area),
        (0.0, 0.4347)
    );

    // A table is read along its lines: level to its first point, and
    // on along its last line beyond the last
    let table = &met1.antenna.diff_side_ratio;
    assert_eq!(Antenna::at(table, 0.0), Some(400.0));
    assert_eq!(Antenna::at(table, 0.0125), Some(400.0));
    let middle = Antenna::at(table, 0.0175).unwrap();
    assert!((middle - 1504.5).abs() < 1e-6, "{middle}");
    let diode = Antenna::at(table, 0.4347).unwrap();
    let expected = 2609.0 + (11600.0 - 2609.0) * (0.4347 - 0.0225) / (22.5 - 0.0225);
    assert!((diode - expected).abs() < 1e-6, "{diode}");
    let beyond = Antenna::at(table, 45.0).unwrap();
    assert!(beyond > 20000.0 && beyond < 21000.0, "{beyond}");
    assert_eq!(Antenna::at(&met2.antenna.diff_side_ratio, 3.0), Some(450.0));
    assert_eq!(Antenna::at(&[], 3.0), None);
}

#[test]
fn a_tracks_file_says_where_the_tracks_of_a_layer_lie() {
    let mut lef = Lef::default();
    lef.read_text(LEF, "demo_sc.lef").unwrap();
    let before: Vec<_> = lef
        .layers
        .iter()
        .map(|layer| (layer.name.clone(), layer.offset, layer.pitch))
        .collect();
    lef.read_tracks(
        "# layer axis offset pitch\n\nmet1 X 0.28 0.56\nmet1 Y 0.14 0.42\nmet2 x 0.3 0.6\n",
        "tracks.info",
    )
    .unwrap();
    for (name, offset, pitch) in before {
        let layer = lef.layers.iter().find(|l| l.name == name).unwrap();
        let expected = match name.as_str() {
            "met1" => ((0.28, 0.14), (0.56, 0.42)),
            "met2" => ((0.3, offset.1), (0.6, pitch.1)),
            _ => (offset, pitch),
        };
        assert_eq!((layer.offset, layer.pitch), expected, "{name}");
    }

    // What is wrong in it is named with its file and line
    for (text, expected) in [
        ("met1 X 0.28\n", "t:1: `met1 X 0.28` is not four words"),
        (
            "\nmet1 X a 0.56\n",
            "t:2: `a` and `0.56` are not both numbers",
        ),
        (
            "met1 X 0.28 0\n",
            "t:1: an offset of 0.28 and a pitch of 0 are not tracks",
        ),
        (
            "met1 X -0.1 0.56\n",
            "t:1: an offset of -0.1 and a pitch of 0.56 are not tracks",
        ),
        (
            "# one\nmet9 X 0.28 0.56\n",
            "t:2: the LEF files have no routing layer `met9`",
        ),
        ("met1 Z 0.28 0.56\n", "t:1: `Z` is neither X nor Y"),
    ] {
        let error = lef.read_tracks(text, "t").unwrap_err();
        assert_eq!(
            error.to_string(),
            format!("{expected} (expected `<layer> X|Y <offset> <pitch>`)")
        );
    }
}

#[test]
fn a_lef_error_names_its_file_and_line() {
    let mut lef = Lef::default();
    let error = lef
        .read_text(
            "VERSION 5.8 ;\nSITE core\n  SIZE 0.2 0.4 ;\nEND core\n",
            "bad.lef",
        )
        .unwrap_err();
    assert_eq!(
        error.to_string(),
        "bad.lef:3: expected `SIZE <width> BY <height>`"
    );

    // A cell LEF alone has no units and no site
    let mut cells_only = Lef::default();
    cells_only
        .read_text("MACRO a SIZE 1 BY 1 ; END a\n", "cells.lef")
        .unwrap();
    let error = cells_only.finish().unwrap_err();
    assert!(error.to_string().contains("technology LEF"), "{error}");
}

#[test]
fn the_floorplan_has_rows_taps_and_tracks() {
    let lef = demo_lef();
    let netlist = mesh(12);
    let design = floorplan(&netlist, &lef, &with_taps()).unwrap();

    // Rows of whole sites, stacked, turned alternately
    assert!(design.rows.len() > 4);
    for (i, row) in design.rows.iter().enumerate() {
        assert_eq!((row.step, row.height), (460, 2720));
        assert_eq!(row.y, design.rows[0].y + i as i64 * 2720);
        assert_eq!(row.x, design.rows[0].x);
        assert_eq!(row.orient, if i % 2 == 0 { Orient::N } else { Orient::FS });
    }
    let core = design.core();
    assert!(core.0 >= 4 * 2720 && core.1 >= 4 * 2720, "{core:?}");
    assert_eq!(design.die.2 - core.2, core.0);
    assert_eq!(design.die.3 - core.3, core.1);

    // The cells fill no more than half of the room the taps leave
    let utilization = design.utilization();
    assert!(utilization <= 0.5 && utilization > 0.4, "{utilization}");

    // Every point of every row is within 13 um of a tap in its own row or
    // the next
    let taps: Vec<_> = design
        .components
        .iter()
        .filter(|c| c.status == Status::Fixed)
        .collect();
    assert!(taps
        .iter()
        .all(|t| t.physical_only && t.cell == "demo_sc__tap_1"));
    for row in &design.rows {
        let mut x = row.x;
        while x < row.end() {
            let near = taps.iter().any(|t| {
                (t.y - row.y).abs() <= 2720
                    && (t.x - x).abs().min((t.x + t.width - x).abs()) <= 13_000
            });
            assert!(near, "no tap near x {x} of {}", row.name);
            x += 460;
        }
        // and each row ends in a tap
        assert!(taps.iter().any(|t| t.y == row.y && t.x == row.x));
        assert!(taps
            .iter()
            .any(|t| t.y == row.y && t.x + t.width == row.end()));
    }

    // Tracks of every routing layer in both directions, inside the die
    assert_eq!(design.tracks.len(), 8);
    for tracks in &design.tracks {
        let extent = if tracks.at_x {
            design.die.2
        } else {
            design.die.3
        };
        let last = tracks.start + (tracks.count - 1) * tracks.step;
        assert!(last < extent && last + tracks.step >= extent, "{tracks:?}");
    }
    let met2 = design
        .tracks
        .iter()
        .find(|t| t.layer == "met2" && t.at_x)
        .unwrap();
    assert_eq!((met2.start, met2.step), (230, 460));
}

#[test]
fn the_floorplan_refuses_what_it_cannot_build() {
    let lef = demo_lef();
    let netlist = mesh(3);
    let message = |options: FloorplanOptions| match floorplan(&netlist, &lef, &options) {
        Err(AsicError::Design(message)) => message,
        other => panic!("expected an error, got {other:?}"),
    };
    assert!(message(FloorplanOptions {
        utilization: 1.5,
        ..Default::default()
    })
    .contains("not between 0 and 1"));
    assert!(message(FloorplanOptions {
        tap: Some(("demo_sc__nand2_1".into(), 13.0)),
        ..Default::default()
    })
    .contains("is not a well tap"));
    assert!(message(FloorplanOptions {
        tap: Some(("nope".into(), 13.0)),
        ..Default::default()
    })
    .contains("no tap cell `nope`"));

    let mut unknown = mesh(2);
    unknown.instances[0].cell = "demo_sc__missing_1".into();
    unknown.instances[1].connections[0].0 = "Q".into();
    let error = floorplan(&unknown, &lef, &FloorplanOptions::default()).unwrap_err();
    let text = error.to_string();
    assert!(
        text.contains("no cell named `demo_sc__missing_1`"),
        "{text}"
    );
    assert!(
        text.contains("cell `demo_sc__nand2_1` has no pin `Q`"),
        "{text}"
    );
}

#[test]
fn a_placed_mesh_is_legal_and_short_of_wire() {
    let lef = demo_lef();
    let netlist = mesh(16);
    let (design, report) = place(&netlist, &lef, &with_taps()).unwrap();
    assert!(check::check(&design, &lef).is_empty());
    assert_eq!(report.cells, 256);
    assert!(report.taps > 0 && report.rows == design.rows.len());
    let measured = design.hpwl(&lef) as f64 / 1000.0;
    assert!((report.hpwl_um - measured).abs() < 1e-6);

    // Every cell is on a row, turned as its row, and placed
    for c in &design.components {
        let row = design.rows.iter().find(|r| r.y == c.y).expect("on a row");
        assert_ne!(c.status, Status::Unplaced);
        assert_eq!(c.orient.is_upside_down(), row.orient.is_upside_down());
    }
    // Every pin is on a track of its layer at the die's edge
    for pin in &design.pins {
        assert!(pin.placed);
        let (at_x, edge_distance) = if pin.layer == "met2" {
            (true, pin.y.min(design.die.3 - pin.y))
        } else {
            assert_eq!(pin.layer, "met3");
            (false, pin.x.min(design.die.2 - pin.x))
        };
        let tracks = design
            .tracks
            .iter()
            .find(|t| t.layer == pin.layer && t.at_x == at_x)
            .unwrap();
        let along = if at_x { pin.x } else { pin.y };
        assert_eq!((along - tracks.start) % tracks.step, 0, "{}", pin.name);
        // flush with the edge
        let half_length = (pin.shape.2 - pin.shape.0).max(pin.shape.3 - pin.shape.1) / 2;
        assert_eq!(edge_distance, half_length, "{}", pin.name);
    }

    // Far shorter than the same cells in the same places in another order:
    // rotate which cell sits where by a third of the design
    let mut shuffled = design.clone();
    let movable: Vec<usize> = (0..design.components.len())
        .filter(|&i| design.components[i].status == Status::Placed)
        .collect();
    for (k, &i) in movable.iter().enumerate() {
        let from = &design.components[movable[(k * 97 + 31) % movable.len()]];
        let c = &mut shuffled.components[i];
        (c.x, c.y, c.orient) = (from.x, from.y, from.orient);
    }
    assert!(check::check(&shuffled, &lef).is_empty());
    let scrambled = shuffled.hpwl(&lef);
    assert!(
        design.hpwl(&lef) * 3 < scrambled,
        "placed {} against scrambled {scrambled}",
        design.hpwl(&lef)
    );
    // And near what the mesh needs: each gate beside the ones it drives
    // costs about one cell pitch per net end
    let ends: usize = design.nets.iter().map(|n| n.pins.len() - 1).sum();
    let pitch = (1380.0 * 2720.0_f64 / 0.5).sqrt();
    let per_end = design.hpwl(&lef) as f64 / ends as f64;
    assert!(
        per_end < 2.5 * pitch,
        "{per_end} per net end, pitch {pitch}"
    );

    // The same input gives the same placement
    let (again, _) = place(&netlist, &lef, &with_taps()).unwrap();
    assert!(
        def::write_def(&design) == def::write_def(&again),
        "two runs differ"
    );
}

#[test]
fn a_placement_survives_def() {
    let lef = demo_lef();
    let (design, _) = place(&mesh(6), &lef, &with_taps()).unwrap();
    let text = def::write_def(&design);
    assert!(text.contains("DESIGN mesh ;"), "{text}");
    assert!(text.contains("UNITS DISTANCE MICRONS 1000 ;"));
    assert!(text.contains("- U0 demo_sc__nand2_1 + PLACED ("));
    assert!(text.contains("demo_sc__tap_1 + SOURCE DIST + FIXED ("));
    assert!(text.contains("- in[0] + NET in[0] + DIRECTION INPUT + USE SIGNAL"));
    assert!(text.contains("- in[0] ( PIN in[0] ) ( U0 A ) ( U0 B ) + USE SIGNAL ;"));

    let read = def::read_def(&text, "mesh.def", &lef).unwrap();
    assert!(
        def::write_def(&read) == text,
        "the DEF changed on the way through"
    );
    assert_eq!(read.hpwl(&lef), design.hpwl(&lef));
    assert!(check::check(&read, &lef).is_empty());
}

/// A floorplan as OpenROAD writes one: sections placement does not use,
/// pins fixed and turned, components unplaced
const FOREIGN_DEF: &str = r#"
VERSION 5.8 ;
DIVIDERCHAR "/" ;
BUSBITCHARS "[]" ;
DESIGN pair ;
UNITS DISTANCE MICRONS 1000 ;
PROPERTYDEFINITIONS
    COMPONENTPIN ACCESSPOINT STRING ;
END PROPERTYDEFINITIONS
DIEAREA ( 0 0 ) ( 20000 16320 ) ;
ROW ROW_0 demo_core 4600 5440 N DO 24 BY 1 STEP 460 0 ;
ROW ROW_1 demo_core 4600 8160 FS DO 24 BY 1 STEP 460 0 ;
TRACKS X 230 DO 43 STEP 460 LAYER met2 ;
TRACKS Y 340 DO 24 STEP 680 LAYER met3 ;
GCELLGRID X 0 DO 3 STEP 6900 ;
VIAS 1 ;
    - via_x + VIARULE M1M2_PR + CUTSIZE 150 150 + LAYERS met1 via met2 ;
END VIAS
COMPONENTS 4 ;
    - PHY_0 demo_sc__tap_1 + SOURCE DIST + FIXED ( 4600 5440 ) N ;
    - PHY_1 demo_sc__tap_1 + SOURCE DIST + FIXED ( 15180 8160 ) FS ;
    - _1_ demo_sc__nand2_1 ;
    - _2_ demo_sc__dfxtp_1 + PLACED ( 5060 8160 ) FS ;
END COMPONENTS
PINS 5 ;
    - VPWR + NET VPWR + SPECIAL + DIRECTION INOUT + USE POWER
      + PORT
        + LAYER met3 ( -800 -240 ) ( 800 240 )
        + FIXED ( 800 6800 ) N ;
    - a + NET a + DIRECTION INPUT + USE SIGNAL
      + PORT
        + LAYER met3 ( -400 -150 ) ( 400 150 )
        + FIXED ( 400 6460 ) N ;
    - clk + NET clk + DIRECTION INPUT + USE SIGNAL
      + PORT
        + LAYER met2 ( -70 -400 ) ( 70 400 )
        + FIXED ( 9890 400 ) N ;
    - q + NET q + DIRECTION OUTPUT + USE SIGNAL
      + PORT
        + LAYER met2 ( -70 -100 ) ( 70 700 )
        + PLACED ( 10350 15620 ) S ;
    - b + NET a + DIRECTION INPUT + USE SIGNAL ;
END PINS
SPECIALNETS 1 ;
    - VPWR ( * VPWR ) + USE POWER
      + ROUTED met1 480 + SHAPE FOLLOWPIN ( 4600 8160 ) ( 15640 8160 ) ;
END SPECIALNETS
NETS 4 ;
    - a ( PIN a ) ( PIN b ) ( _1_ A ) ( _1_ B ) + USE SIGNAL ;
    - clk ( PIN clk ) ( _2_ CLK ) + USE SIGNAL ;
    - d ( _1_ Y ) ( _2_ D ) + USE SIGNAL
      + ROUTED met1 140 ( 6000 6800 ) ( 7000 * ) ;
    - q ( _2_ Q ) ( PIN q ) + USE SIGNAL ;
END NETS
END DESIGN
"#;

#[test]
fn another_tools_floorplan_is_read_and_placed_into() {
    let lef = demo_lef();
    let mut design = def::read_def(FOREIGN_DEF, "pair.def", &lef).unwrap();
    assert_eq!(design.name, "pair");
    assert_eq!(design.die, (0, 0, 20000, 16320));
    assert_eq!(design.rows.len(), 2);
    assert_eq!((design.rows[1].sites, design.rows[1].height), (24, 2720));
    assert_eq!(design.tracks.len(), 2);
    assert_eq!(design.components.len(), 4);
    assert_eq!(design.components[0].status, Status::Fixed);
    assert!(design.components[0].physical_only);
    assert_eq!(design.components[2].status, Status::Unplaced);
    assert_eq!(design.components[3].width, 7360);
    // The power pin is no end of a signal net
    let names: Vec<&str> = design.pins.iter().map(|p| p.name.as_str()).collect();
    assert_eq!(names, ["a", "clk", "q", "b"]);
    // A turned pin's shape is turned with it
    assert_eq!(design.pins[2].shape, (-70, -700, 70, 100));
    assert!(!design.pins[3].placed);
    assert_eq!(design.nets.len(), 4);
    assert!(design.nets[1].is_clock);
    assert_eq!(
        design.nets[0].pins,
        [
            NetPin::Port(0),
            NetPin::Port(3),
            NetPin::Cell {
                component: 2,
                pin: "A".into()
            },
            NetPin::Cell {
                component: 2,
                pin: "B".into()
            },
        ]
    );
    assert!(check::check(&design, &lef)
        .iter()
        .any(|v| v == "`_1_` is not placed"));

    // Without `move_pins` only the pin that has no place gets one
    let before: Vec<(i64, i64)> = design.pins.iter().map(|p| (p.x, p.y)).collect();
    let fixed: Vec<(i64, i64)> = design.components[..2].iter().map(|c| (c.x, c.y)).collect();
    let report = place_design(&mut design, &lef, false).unwrap();
    assert_eq!((report.cells, report.taps), (2, 2));
    assert!(check::check(&design, &lef).is_empty());
    let after: Vec<(i64, i64)> = design.components[..2].iter().map(|c| (c.x, c.y)).collect();
    assert_eq!(fixed, after);
    assert!(design.pins.iter().all(|p| p.placed));
    // (pins are placed anew when any lacks a place)
    assert_ne!(before[3], (design.pins[3].x, design.pins[3].y));
}

#[test]
fn a_def_error_names_its_file_and_line() {
    let lef = demo_lef();
    let bad = FOREIGN_DEF.replace("- _1_ demo_sc__nand2_1 ;", "- _1_ demo_sc__nope_1 ;");
    let error = def::read_def(&bad, "pair.def", &lef).unwrap_err();
    assert_eq!(
        error.to_string(),
        "pair.def:22: component `_1_` is a `demo_sc__nope_1`, which the LEF files do not describe"
    );
    let bad = FOREIGN_DEF.replace("( _2_ D )", "( _9_ D )");
    let error = def::read_def(&bad, "pair.def", &lef).unwrap_err();
    assert!(
        error
            .to_string()
            .contains("net `d` connects component `_9_`"),
        "{error}"
    );
}

/// A floorplan of the mesh with every cell dropped at one point of it
fn piled(side: usize, at: (i64, i64)) -> (Design, Lef) {
    let lef = demo_lef();
    let mut design = floorplan(&mesh(side), &lef, &with_taps()).unwrap();
    super::floorplan::spread_pins(&mut design, &lef).unwrap();
    for c in &mut design.components {
        if c.status != Status::Fixed {
            (c.x, c.y, c.status) = (at.0, at.1, Status::Placed);
        }
    }
    (design, lef)
}

#[test]
fn legalization_untangles_a_pile_around_the_taps() {
    let (mut design, lef) = piled(10, (30_000, 30_000));
    assert!(!check::check(&design, &lef).is_empty());
    let taps: Vec<(i64, i64)> = design
        .components
        .iter()
        .filter(|c| c.status == Status::Fixed)
        .map(|c| (c.x, c.y))
        .collect();
    let moved = legalize::legalize(&mut design).unwrap();
    assert_eq!(check::check(&design, &lef), Vec::<String>::new());
    assert!(moved > 0);
    let after: Vec<(i64, i64)> = design
        .components
        .iter()
        .filter(|c| c.status == Status::Fixed)
        .map(|c| (c.x, c.y))
        .collect();
    assert_eq!(taps, after);
    // The pile stays a pile: no cell far from where they all were
    let farthest = design
        .components
        .iter()
        .filter(|c| c.status == Status::Placed)
        .map(|c| (c.x - 30_000).abs() + (c.y - 30_000).abs())
        .max()
        .unwrap();
    assert!(farthest < 25_000, "{farthest}");
}

#[test]
fn legalization_moves_a_legal_placement_nowhere() {
    let lef = demo_lef();
    let (mut design, _) = place(&mesh(8), &lef, &with_taps()).unwrap();
    let before = def::write_def(&design);
    assert_eq!(legalize::legalize(&mut design).unwrap(), 0);
    assert!(
        def::write_def(&design) == before,
        "legalization changed a legal placement"
    );
}

#[test]
fn legalization_says_when_the_rows_are_full() {
    let lef = demo_lef();
    let mut design = floorplan(&mesh(4), &lef, &FloorplanOptions::default()).unwrap();
    // Keep one row of the floorplan: 16 cells of 3 sites do not fit it
    design.rows.truncate(1);
    assert!(design.rows[0].sites < 48);
    match legalize::legalize(&mut design) {
        Err(AsicError::Full(message)) => {
            assert!(
                message.starts_with("the rows have no room left for `U"),
                "{message}"
            )
        }
        other => panic!("expected an error, got {other:?}"),
    }
}

#[test]
fn the_check_finds_each_kind_of_defect() {
    let lef = demo_lef();
    let (design, _) = place(&mesh(6), &lef, &with_taps()).unwrap();
    let first = design
        .components
        .iter()
        .position(|c| c.status == Status::Placed)
        .unwrap();
    let broken = |change: &dyn Fn(&mut Design)| {
        let mut copy = design.clone();
        change(&mut copy);
        check::check(&copy, &lef)
    };

    let off_site = broken(&|d| d.components[first].x += 100);
    assert!(
        off_site.iter().any(|v| v.contains("is not on a site")),
        "{off_site:?}"
    );

    let off_row = broken(&|d| d.components[first].y += 100);
    assert!(
        off_row.iter().any(|v| v.contains("is not within a row")),
        "{off_row:?}"
    );

    let upside_down = broken(&|d| {
        let c = &mut d.components[first];
        c.orient = if c.orient.is_upside_down() {
            Orient::N
        } else {
            Orient::FS
        };
    });
    assert!(
        upside_down.iter().any(|v| v.contains("is turned")),
        "{upside_down:?}"
    );

    // Mirrored left to right is allowed: the cells are symmetric about Y
    assert!(
        broken(&|d| d.components[first].orient = d.components[first].orient.mirrored()).is_empty()
    );

    let overlap = broken(&|d| {
        let (x, y, orient) = {
            let c = &d.components[first];
            (c.x, c.y, c.orient)
        };
        let other = d
            .components
            .iter_mut()
            .enumerate()
            .find(|(i, c)| *i != first && c.status == Status::Placed)
            .unwrap()
            .1;
        (other.x, other.y, other.orient) = (x + 460, y, orient);
    });
    assert!(
        overlap.iter().any(|v| v.contains("overlap in ROW_")),
        "{overlap:?}"
    );

    let pins = broken(&|d| {
        d.pins[1].x = d.pins[0].x;
        d.pins[1].y = d.pins[0].y;
        d.pins[1].layer = d.pins[0].layer.clone();
        d.pins[1].shape = d.pins[0].shape;
        d.pins[2].x = -5000;
    });
    assert!(pins.iter().any(|v| v.contains("overlap")), "{pins:?}");
    assert!(
        pins.iter().any(|v| v.contains("reaches outside the die")),
        "{pins:?}"
    );

    // Many defects of a kind are counted, not all spelled out
    let many = broken(&|d| {
        for c in &mut d.components {
            c.status = Status::Unplaced;
        }
    });
    assert_eq!(many.len(), 21);
    assert!(many[20].ends_with("more unplaced cells"), "{}", many[20]);
}

#[test]
fn pins_end_up_beside_the_cells_they_connect() {
    let lef = demo_lef();
    let (design, _) = place(&mesh(16), &lef, &with_taps()).unwrap();
    let terminals = Terminals::of(&design, &lef);
    // The wire from each pin to its cells is a fraction of the die
    let reach = (design.die.2 + design.die.3) / 2;
    let mean: i64 = design
        .pins
        .iter()
        .map(|pin| terminals.net_hpwl(&design, pin.net))
        .sum::<i64>()
        / design.pins.len() as i64;
    assert!(
        mean < reach / 3,
        "pin nets average {mean} on a die of {reach}"
    );
}

#[test]
fn a_net_that_weighs_more_is_placed_shorter() {
    let lef = demo_lef();
    let (design, _) = place(&mesh(12), &lef, &with_taps()).unwrap();
    let terminals = Terminals::of(&design, &lef);
    // The longest nets between gates of the placement for wirelength
    let mut inner: Vec<usize> = (0..design.nets.len())
        .filter(|&n| design.nets[n].name.starts_with("n_"))
        .collect();
    inner.sort_by_key(|&n| (std::cmp::Reverse(terminals.net_hpwl(&design, n)), n));
    let heavy = &inner[..12];
    let length = |design: &Design, nets: &[usize]| -> i64 {
        let terminals = Terminals::of(design, &lef);
        nets.iter().map(|&n| terminals.net_hpwl(design, n)).sum()
    };

    // Placed again as it is, nothing changes; with those nets ten times
    // as heavy they come out shorter and the placement is still legal
    let mut again = design.clone();
    place_design(&mut again, &lef, false).unwrap();
    assert_eq!(length(&again, heavy), length(&design, heavy));
    let mut weighed = design.clone();
    for &n in heavy {
        weighed.nets[n].weight = 10.0;
    }
    place_design(&mut weighed, &lef, false).unwrap();
    assert_eq!(check::check(&weighed, &lef), Vec::<String>::new());
    assert!(
        (length(&weighed, heavy) as f64) < 0.8 * length(&design, heavy) as f64,
        "{} against {}",
        length(&weighed, heavy),
        length(&design, heavy)
    );
    // The pins stay where the floorplan has them
    for (a, b) in weighed.pins.iter().zip(&design.pins) {
        assert_eq!((a.x, a.y), (b.x, b.y));
    }
}

#[test]
fn a_placement_carried_over_keeps_its_weights() {
    let lef = demo_lef();
    let view = mesh(12);
    let (design, _) = place(&view, &lef, &with_taps()).unwrap();
    let terminals = Terminals::of(&design, &lef);
    let mut inner: Vec<usize> = (0..design.nets.len())
        .filter(|&n| design.nets[n].name.starts_with("n_"))
        .collect();
    inner.sort_by_key(|&n| (std::cmp::Reverse(terminals.net_hpwl(&design, n)), n));
    let heavy = &inner[..12];
    let length = |design: &Design, nets: &[usize]| -> i64 {
        let terminals = Terminals::of(design, &lef);
        nets.iter().map(|&n| terminals.net_hpwl(design, n)).sum()
    };
    // Placed with twelve nets ten times as heavy, as a placement for
    // timing leaves it
    let mut weighed = design.clone();
    for &n in heavy {
        weighed.nets[n].weight = 10.0;
    }
    place_design(&mut weighed, &lef, false).unwrap();

    // The same netlist carried over to it, as a repair does with a
    // changed one: the design is built anew and refined for shorter
    // wires. The nets weigh what they did, and the heavy ones are no
    // longer for it
    let none = crate::collections::HashMap::default();
    let carried = super::carry_over(&view, &lef, &weighed, &none, &[], false).unwrap();
    assert_eq!(check::check(&carried, &lef), Vec::<String>::new());
    for (net, old) in carried.nets.iter().zip(&weighed.nets) {
        assert_eq!((&net.name, net.weight), (&old.name, old.weight));
    }
    assert!(carried.nets.iter().filter(|net| net.weight == 10.0).count() == 12);
    assert!(
        length(&carried, heavy) <= length(&weighed, heavy),
        "{} against {}",
        length(&carried, heavy),
        length(&weighed, heavy)
    );

    // Without the weights the same refinement gives the heavy nets'
    // shortness away for less wire in all
    let mut unweighed = weighed.clone();
    for net in &mut unweighed.nets {
        net.weight = 1.0;
    }
    let refined = super::carry_over(&view, &lef, &unweighed, &none, &[], false).unwrap();
    assert!(
        length(&refined, heavy) > length(&carried, heavy),
        "{} against {}",
        length(&refined, heavy),
        length(&carried, heavy)
    );
}

#[test]
fn the_metal_on_a_gate_is_measured_around_its_pieces_taken_together() {
    use super::antenna::outline;
    // One piece: its area and the length around it
    assert_eq!(outline(&[(0, 0, 1000, 140)]), (140_000.0, 2280.0));
    // Two that overlap at a corner are one shape (an L): what lies
    // inside the other counts neither as area nor as side
    let bend = [(0, 0, 1000, 140), (860, 0, 1000, 800)];
    assert_eq!(outline(&bend), (232_400.0, 3600.0));
    // The same piece twice is the piece once
    assert_eq!(outline(&[bend[0], bend[0]]), outline(&bend[..1]));
    // Two that only touch along an edge have no side between them
    assert_eq!(
        outline(&[(0, 0, 500, 140), (500, 0, 1000, 140)]),
        (140_000.0, 2280.0)
    );
    // A ring has a side inside too
    let ring = [
        (0, 0, 1000, 100),
        (0, 900, 1000, 1000),
        (0, 0, 100, 1000),
        (900, 0, 1000, 1000),
    ];
    assert_eq!(outline(&ring), (360_000.0, 4000.0 + 3200.0));
    // Pieces apart add up
    assert_eq!(
        outline(&[(0, 0, 100, 100), (500, 500, 600, 600)]),
        (20_000.0, 800.0)
    );
}

#[test]
fn a_gates_metal_is_held_against_the_rule_that_applies_to_it() {
    use super::antenna::against;
    use super::lef::Antenna;
    // sky130's way: a table by the diffusion's area, which serves a
    // gate with no diffusion at its first point
    let table = vec![
        (0.0, 400.0),
        (0.0125, 400.0),
        (0.0225, 2609.0),
        (22.5, 11600.0),
    ];
    let rule = Antenna {
        diff_side_ratio: table.clone(),
        ..Default::default()
    };
    let one = (1.0, false);
    assert_eq!(
        against(&rule, 50.0, 0.1, 0.0, None, &table, one),
        Some((500.0, 400.0))
    );
    // A diode's diffusion on the same metal: the same ratio, allowed
    // far more (between the table's last two points)
    let (ratio, limit) = against(&rule, 50.0, 0.1, 0.4347, None, &table, one).unwrap();
    assert_eq!(ratio, 500.0);
    let between = 2609.0 + (0.4347 - 0.0225) / (22.5 - 0.0225) * (11600.0 - 2609.0);
    assert!((limit - between).abs() < 1e-9, "{limit} {between}");
    // gf180mcu's way: a plain number without a diffusion; with one the
    // diffusion counts as gate, twice its area
    let rule = Antenna {
        side_ratio: Some(400.0),
        diff_side_ratio: vec![(0.0, 400.0)],
        gate_plus_diff: 2.0,
        ..Default::default()
    };
    assert_eq!(
        against(
            &rule,
            50.0,
            0.1,
            0.0,
            rule.side_ratio,
            &rule.diff_side_ratio,
            one
        ),
        Some((500.0, 400.0))
    );
    let (ratio, limit) = against(
        &rule,
        50.0,
        0.1,
        0.2,
        rule.side_ratio,
        &rule.diff_side_ratio,
        one,
    )
    .unwrap();
    assert!(
        (ratio - 100.0).abs() < 1e-9 && limit == 400.0,
        "{ratio} {limit}"
    );
    // A factor for diffusions only is 1 without one, and the
    // diffusion's area times `area_minus_diff` comes off the metal
    let rule = Antenna {
        diff_area_ratio: vec![(0.0, 20.0)],
        area_minus_diff: 10.0,
        ..Default::default()
    };
    let only = (3.0, true);
    assert_eq!(
        against(&rule, 2.0, 0.1, 0.0, None, &rule.diff_area_ratio, only),
        Some((20.0, 20.0))
    );
    let (ratio, _) = against(&rule, 2.0, 0.1, 0.5, None, &rule.diff_area_ratio, only).unwrap();
    assert!((ratio - 10.0).abs() < 1e-9, "{ratio}");
    // No rule that applies: nothing to hold it against
    assert_eq!(
        against(&Antenna::default(), 50.0, 0.1, 0.0, None, &[], one),
        None
    );
}

#[test]
fn the_lef_reader_takes_a_technology_file_written_ihps_way() {
    // What IHP's sg13g2 does that sky130 and gf180mcu do not: keywords
    // in mixed case, a cut layer that leaves the cuts' size to the vias,
    // and antenna ratios for what adds up over the layers
    let text = r#"
        VERSION 5.8 ;
        UNITS DATABASE MICRONS 1000 ; END UNITS
        SITE CoreSite CLASS CORE ; SYMMETRY Y ; SIZE 0.48 BY 3.78 ; END CoreSite
        LAYER Metal1 TYPE ROUTING ; DIRECTION HORIZONTAL ; PITCH 0.48 0.42 ; WIDTH 0.16 ;
          THICKNESS 0.40 ;
          ANTENNACUMAREARATIO 200 ;
          ANTENNACUMDIFFAREARATIO PWL ( ( 0 200 ) ( 0.159 200 ) ( 0.16 3200 ) ( 100 2000000 ) ) ;
        END Metal1
        LAYER Via1 TYPE CUT ; SPACING 0.22 ;
          ENCLOSURE BELOW 0.010 0.05 ; ENCLOSURE ABOVE 0.005 0.05 ;
          ANTENNAAREARATIO 20 ;
        END Via1
        LAYER Metal2 TYPE ROUTING ; DIRECTION VERTICAL ; PITCH 0.48 0.42 ; WIDTH 0.20 ;
          THICKNESS 0.45 ;
          ANTENNACUMSIDEAREARATIO 300 ;
          ANTENNACUMDIFFSIDEAREARATIO 500 ;
        END Metal2
        LAYER Via2 TYPE CUT ; SPACING 0.22 ; END Via2
        LAYER Metal3 TYPE ROUTING ; DIRECTION HORIZONTAL ; PITCH 0.48 0.42 ; WIDTH 0.20 ;
        END Metal3
        Via  Via1_XX DEFAULT
          LAYER Metal1 ; RECT -0.145 -0.105 0.145 0.105 ;
          LAYER Via1 ; RECT -0.095 -0.095 0.095 0.095 ;
          LAYER Metal2 ; RECT -0.145 -0.1 0.145 0.1 ;
        END Via1_XX
        Via  Via1_DC DEFAULT
          LAYER Metal1 ; RECT -0.145 -0.345 0.145 0.345 ;
          LAYER Via1 ; RECT -0.095 -0.335 0.095 0.335 ;
          LAYER Metal2 ; RECT -0.145 -0.34 0.145 0.34 ;
        END Via1_DC
        ViaRULE via1Array GENERATE
          LAYER Metal1 ; ENCLOSURE 0.010 0.050 ;
          LAYER Metal2 ; ENCLOSURE 0.005 0.050 ;
          LAYER Via1 ; RECT -0.095 -0.095 0.095 0.095 ; SPACING 0.48 BY 0.48 ;
        END via1Array
        MACRO gate CLASS CORE ; SIZE 0.96 BY 3.78 ; SITE CoreSite ;
          PIN A DIRECTION INPUT ; USE SIGNAL ;
            ANTENNAMODEL OXIDE1 ; ANTENNAGATEAREA 0.2418 LAYER Metal1 ;
            PORT LAYER Metal1 ; RECT 0.1 0.1 0.26 0.8 ; END END A
          PIN Y DIRECTION OUTPUT ; USE SIGNAL ; ANTENNADIFFAREA 0.6324 LAYER Metal1 ;
            PORT LAYER Metal1 ; RECT 0.5 0.1 0.66 0.8 ; END END Y
        END gate
        END LIBRARY
    "#;
    let mut lef = Lef::default();
    lef.read_text(text, "ihp.lef").unwrap();
    let lef = lef.finish().unwrap();
    let names: Vec<&str> = lef.layers.iter().map(|l| l.name.as_str()).collect();
    assert_eq!(names, ["Metal1", "Metal2", "Metal3"]);
    // The vias are read, and nothing after the rule that generates
    // them is lost
    assert!(lef.vias.contains_key("Via1_XX") && lef.vias["Via1_XX"].default);
    assert!(lef.macros.contains_key("gate"));
    // A cut of Via1 is as large as the smallest cut of the vias through
    // it; the layer's own statements are kept
    let cut = lef.layers[0].cut_above.as_ref().expect("Via1 is a layer");
    assert!((cut.width - 0.19).abs() < 1e-9, "{}", cut.width);
    assert_eq!(cut.spacing, 0.22);
    assert_eq!((cut.below, cut.above), ((0.010, 0.05), (0.005, 0.05)));
    assert_eq!(cut.antenna.area_ratio, Some(20.0));
    // No via tells the size of a Via2 cut: there is no cutting through
    assert!(lef.layers[1].cut_above.is_none());
    // What adds up over the layers
    let (m1, m2, m3) = (
        &lef.layers[0].antenna,
        &lef.layers[1].antenna,
        &lef.layers[2].antenna,
    );
    assert_eq!(m1.cum_area_ratio, Some(200.0));
    assert_eq!(
        m1.cum_diff_area_ratio,
        [
            (0.0, 200.0),
            (0.159, 200.0),
            (0.16, 3200.0),
            (100.0, 2_000_000.0)
        ]
    );
    assert_eq!((m1.area_ratio, m1.side_ratio), (None, None));
    assert!(m1.any() && m1.cumulative());
    assert_eq!(m2.cum_side_ratio, Some(300.0));
    assert_eq!(m2.cum_diff_side_ratio, [(0.0, 500.0)]);
    assert!(!m3.any() && !m3.cumulative());
    assert!(!cut.antenna.cumulative());
    // A pin's areas are read with a layer named after them
    let gate = &lef.macros["gate"];
    assert_eq!(gate.pins["A"].gate_area, 0.2418);
    assert_eq!(gate.pins["Y"].diff_area, 0.6324);
}

// OpenROAD takes the metal of a net's own pins out of its wires before
// it measures them: a via's pad that lies inside the pin it comes down
// on adds nothing, one that reaches beyond the pin adds what reaches
// beyond. On IHP's sg13g2, whose rules add up over the layers, the pad
// counted in full made every sum higher than OpenROAD's by that pad.
#[test]
fn metal_on_a_nets_own_pin_is_none_of_its_wire() {
    use super::antenna::{outline, outside};
    let pad = (0, 0, 290, 210);
    // Inside the pin: nothing is left
    assert!(outside(&[pad], &[(-50, -50, 400, 300)]).is_empty());
    // A pin narrower than the pad, through its middle: a strip on each
    // side, 65 by 210 each
    let left = outside(&[pad], &[(65, -100, 225, 400)]);
    assert_eq!(
        outline(&left),
        (2.0 * 65.0 * 210.0, 2.0 * 2.0 * (65.0 + 210.0))
    );
    // A pin over one corner: an L of the rest
    let left = outside(&[pad], &[(200, 100, 500, 500)]);
    assert_eq!(outline(&left).0, 290.0 * 210.0 - 90.0 * 110.0);
    assert_eq!(outline(&left).1, 2.0 * (290.0 + 210.0));
    // Two pins, and metal that touches neither
    let both = outside(
        &[pad, (1000, 0, 1100, 100)],
        &[(0, 0, 100, 210), (190, 0, 290, 210)],
    );
    assert_eq!(outline(&both).0, 90.0 * 210.0 + 100.0 * 100.0);
}

#[test]
fn what_a_gate_has_borne_adds_up_over_the_layers() {
    use super::antenna::{added_up, ratios};
    use super::lef::Antenna;
    let one = (1.0, false);
    let plain = Antenna::default();
    // No diffusion: both ratios are the metal over the gate
    assert_eq!(ratios(&plain, 30.0, 0.25, 0.0, one), (120.0, 120.0));
    // With one, the second counts it as the rule says: its area times
    // `gate_plus_diff` with the gate, times `area_minus_diff` off the
    // metal
    let rule = Antenna {
        gate_plus_diff: 2.0,
        area_minus_diff: 10.0,
        ..Default::default()
    };
    let (without, with) = ratios(&rule, 30.0, 0.25, 0.5, one);
    assert_eq!(without, 120.0);
    assert!((with - (30.0 - 5.0) / 1.25).abs() < 1e-9, "{with}");
    // A factor for diffusions only is 1 without one
    assert_eq!(ratios(&plain, 30.0, 0.25, 0.0, (3.0, true)), (120.0, 120.0));
    assert_eq!(ratios(&plain, 30.0, 0.25, 0.5, (3.0, true)).0, 360.0);

    // The sums against IHP's rule: 200 with no diffusion, by the table
    // with one
    let table = [
        (0.0, 200.0),
        (0.159, 200.0),
        (0.16, 3200.0),
        (100.0, 2_000_000.0),
    ];
    assert_eq!(
        added_up((250.0, 260.0), 0.0, Some(200.0), &table),
        Some((250.0, 200.0))
    );
    let (ratio, limit) = added_up((250.0, 260.0), 0.6324, Some(200.0), &table).unwrap();
    assert_eq!(ratio, 260.0);
    assert!(limit > 3200.0 && limit < 20000.0, "{limit}");
    // Only a table: it serves a gate with no diffusion at its first point
    assert_eq!(
        added_up((250.0, 260.0), 0.0, None, &table),
        Some((260.0, 200.0))
    );
    // No rule for what adds up
    assert_eq!(added_up((250.0, 260.0), 0.0, None, &[]), None);
}

#[test]
fn a_net_is_a_clock_where_the_library_says_a_cell_is_clocked_on_it() {
    // IHP's LEF gives every pin `USE SIGNAL`: the clock pin is known
    // from the library alone
    let lef = demo_lef();
    let mut netlist = mesh(2);
    assert_eq!(
        lef.macros["demo_sc__nand2_1"].pins["A"].pin_use,
        PinUse::Signal
    );
    let plain = Design::from_netlist(&netlist, &lef).unwrap();
    assert!(plain.nets.iter().all(|net| !net.is_clock));
    netlist.instances[3].clock = Some("A".to_string());
    let clocked = netlist.instances[3]
        .connections
        .iter()
        .find(|(pin, _)| pin == "A")
        .unwrap()
        .1;
    let design = Design::from_netlist(&netlist, &lef).unwrap();
    for (index, net) in design.nets.iter().enumerate() {
        assert_eq!(net.is_clock, index == clocked, "{}", net.name);
    }
}

#[test]
fn a_nets_weight_for_timing_does_not_follow_the_last_digit_of_its_slack() {
    use super::criticality;
    // The worst path's nets are wholly critical, those with a path's
    // delay to spare and those no check looks at not at all
    assert_eq!(criticality(Some(-800.0), -800.0, 4000.0), 1.0);
    assert_eq!(criticality(Some(3200.0), -800.0, 4000.0), 0.0);
    assert_eq!(criticality(Some(9000.0), -800.0, 4000.0), 0.0);
    assert_eq!(criticality(None, -800.0, 4000.0), 0.0);
    // Between, by the share of the longest path's delay, in steps of a
    // part in 1024
    assert_eq!(criticality(Some(1200.0), -800.0, 4000.0), 0.5);
    assert_eq!(criticality(Some(1201.0), -800.0, 4000.0), 0.5);
    assert_eq!(criticality(Some(1203.0), -800.0, 4000.0), 511.0 / 1024.0);
    // Timing worked out on another machine differs in the last digit of
    // a slack, of the worst slack and of the longest path: the weights
    // made from it must not, or the placement made from them is another
    let (mut off_step, mut nets) = (0, 0);
    for k in 0..4000 {
        // Slacks all over a path's delay, none of them a round number
        let slack = -800.0 + k as f64 * 1.000_123_456 + 0.123_456_789;
        let (worst, longest) = (-800.000_123, 4_000.000_456);
        let here = criticality(Some(slack), worst, longest);
        assert_eq!(here, (here * 1024.0).round() / 1024.0);
        nets += 1;
        for (s, w, l) in [
            (slack.next_up(), worst, longest),
            (slack.next_down(), worst, longest),
            (slack, worst.next_up(), longest),
            (slack, worst.next_down(), longest),
            (slack, worst, longest.next_up()),
            (slack, worst, longest.next_down()),
            (slack.next_up(), worst.next_down(), longest.next_up()),
        ] {
            off_step += usize::from(criticality(Some(s), w, l) != here);
        }
        // and what is made of it is the same arithmetic everywhere
        let weight = crate::analytic::weight_of(here, 4.0, 4);
        assert_eq!(weight, 1.0 + 4.0 * here * here * here * here);
    }
    assert_eq!((off_step, nets), (0, 4000));
}
