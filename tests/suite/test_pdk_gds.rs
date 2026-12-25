//! The routed design written as GDS
//!
//! The fixture design is placed and routed, and written as GDS with a
//! cell file made here: for every cell of the LEF a structure with one
//! rectangle for each shape of its pins. The tests read the file back
//! with a reader of their own, lay the cells out where the references
//! put them, and compare with the design: a cell's pins must lie where
//! the placement has them, and the wires, vias and pins where the
//! router drew them.

use super::test_pdk_detailed_route::{placed, wired};
use skalp_place_route::asic::design::Orient;
use skalp_place_route::asic::gds::{write_gds, Cells, LayerMap};
use std::collections::{BTreeMap, BTreeSet};

type Box = (i64, i64, i64, i64);
type Layer = (i16, i16);

/// The fixture's layers as a PDK's stream-out map has them
pub(super) const MAP: &str = "\
li1    NET,SPNET,VIA      67 20
li1    PIN,LEFPIN         67 16
NAME   li1/PIN            67 5
mcon   VIA                67 44
met1   NET,SPNET,PIN,VIA  68 20
met1   PIN,LEFPIN         68 16
NAME   met1/PIN           68 5
via    VIA                68 44
met2   NET,SPNET,PIN,VIA  69 20
met2   PIN,LEFPIN         69 16
NAME   met2/PIN           69 5
via2   VIA                69 44
met3   NET,SPNET,PIN,VIA  70 20
met3   PIN,LEFPIN         70 16
NAME   met3/PIN           70 5
via3   VIA                70 44
met4   NET,SPNET,PIN,VIA  71 20
met4   PIN,LEFPIN         71 16
NAME   met4/PIN           71 5
via4   VIA                71 44
met5   NET,SPNET,PIN,VIA  72 20
met5   PIN,LEFPIN         72 16
NAME   met5/PIN           72 5
DIEAREA ALL               235 4
";

/// The GDS layer the cell file made here has the cells' pins on, by the
/// LEF layer they are on
fn cell_layer(layer: &str) -> Layer {
    match layer {
        "li1" => (67, 20),
        "met1" => (68, 20),
        "met2" => (69, 20),
        "met3" => (70, 20),
        // The two thick layers of demo_top.lef, which the pads have
        // rails on
        "met4" => (71, 20),
        "met5" => (72, 20),
        other => panic!("the fixture's cells have pins on {other}"),
    }
}

fn record(out: &mut Vec<u8>, kind: u16, data: &[u8]) {
    out.extend_from_slice(&((data.len() + 4) as u16).to_be_bytes());
    out.extend_from_slice(&kind.to_be_bytes());
    out.extend_from_slice(data);
}

fn name(text: &str) -> Vec<u8> {
    let mut bytes = text.as_bytes().to_vec();
    if bytes.len() % 2 == 1 {
        bytes.push(0);
    }
    bytes
}

/// 1e-3 and 1e-9 as GDS writes them: a user unit of a micron, a database
/// unit of a nanometre
pub(super) const NANOMETRES: [u8; 16] = [
    0x3e, 0x41, 0x89, 0x37, 0x4b, 0xc6, 0xa7, 0xf0, 0x39, 0x44, 0xb8, 0x2f, 0xa0, 0x9b, 0x5a, 0x54,
];
/// 1e-3 and 5e-10: half nanometres
const HALF_NANOMETRES: [u8; 16] = [
    0x3e, 0x41, 0x89, 0x37, 0x4b, 0xc6, 0xa7, 0xf0, 0x39, 0x22, 0x5c, 0x17, 0xd0, 0x4d, 0xad, 0x2a,
];

/// A cell file for the LEF's cells: each a structure of its pins'
/// shapes, in `per_nm` database units a nanometre, and one more
/// structure no design uses. Every cell refers to one structure they
/// share, a mark at its origin.
pub(super) fn cell_file(
    lef: &skalp_place_route::asic::Lef,
    units: [u8; 16],
    per_nm: i64,
) -> Vec<u8> {
    let mut out = Vec::new();
    record(&mut out, 0x0002, &600i16.to_be_bytes());
    record(&mut out, 0x0102, &[0; 24]);
    record(&mut out, 0x0206, &name("demo_sc"));
    record(&mut out, 0x0305, &units);
    let structure =
        |out: &mut Vec<u8>, cell: &str, shapes: &[(Layer, Box)], refers: Option<&str>| {
            record(out, 0x0502, &[0; 24]);
            record(out, 0x0606, &name(cell));
            for ((layer, datatype), (x0, y0, x1, y1)) in shapes {
                record(out, 0x0800, &[]);
                record(out, 0x0D02, &layer.to_be_bytes());
                record(out, 0x0E02, &datatype.to_be_bytes());
                let mut xy = Vec::new();
                for (x, y) in [(x0, y0), (x1, y0), (x1, y1), (x0, y1), (x0, y0)] {
                    xy.extend_from_slice(&((x * per_nm) as i32).to_be_bytes());
                    xy.extend_from_slice(&((y * per_nm) as i32).to_be_bytes());
                }
                record(out, 0x1003, &xy);
                record(out, 0x1100, &[]);
            }
            if let Some(below) = refers {
                record(out, 0x0A00, &[]);
                record(out, 0x1206, &name(below));
                record(out, 0x1003, &[0; 8]);
                record(out, 0x1100, &[]);
            }
            record(out, 0x0700, &[]);
        };
    // A structure the cells share: a mark on a layer of its own at each
    // cell's origin
    structure(&mut out, "demo_sc__mark", &[((1, 0), (0, 0, 10, 20))], None);
    for (cell, makro) in &lef.macros {
        let shapes: Vec<(Layer, Box)> = makro
            .pins
            .values()
            .flat_map(|pin| pin.shapes.iter())
            .map(|(layer, r)| {
                // A cell's layout is drawn from its own point of origin
                let nm = |um: f64| (um * 1000.0).round() as i64;
                let (x, y) = makro.origin;
                (
                    cell_layer(layer),
                    (nm(r.x0 - x), nm(r.y0 - y), nm(r.x1 - x), nm(r.y1 - y)),
                )
            })
            .collect();
        structure(&mut out, cell, &shapes, Some("demo_sc__mark"));
    }
    structure(&mut out, "demo_sc__unused", &[((2, 0), (0, 0, 5, 5))], None);
    record(&mut out, 0x0400, &[]);
    out
}

/// A GDS file as this test reads it
#[derive(Default)]
pub(super) struct Read {
    units: Vec<u8>,
    /// Structures in the order they stand in the file
    order: Vec<String>,
    pub(super) structures: BTreeMap<String, Structure>,
    /// The bytes of each structure, from its beginning to its end
    bytes: BTreeMap<String, Vec<u8>>,
}

#[derive(Default)]
pub(super) struct Structure {
    pub(super) boxes: Vec<(Layer, Box)>,
    pub(super) texts: Vec<(Layer, (i64, i64), String)>,
    /// Name, mirrored about the x axis first, turned by degrees, origin
    pub(super) refs: Vec<(String, bool, i64, (i64, i64))>,
}

pub(super) fn read(bytes: &[u8]) -> Read {
    let mut file = Read::default();
    let mut at = 0;
    let mut began = 0;
    let mut current = String::new();
    let (mut element, mut layer, mut kind, mut mirrored, mut angle) = (0u16, 0i16, 0i16, false, 0);
    let mut points: Vec<(i64, i64)> = Vec::new();
    let mut string = String::new();
    let text = |data: &[u8]| {
        String::from_utf8(data.iter().copied().take_while(|b| *b != 0).collect()).unwrap()
    };
    while at < bytes.len() {
        let length = u16::from_be_bytes([bytes[at], bytes[at + 1]]) as usize;
        let record = u16::from_be_bytes([bytes[at + 2], bytes[at + 3]]);
        let data = &bytes[at + 4..at + length];
        let short = || i16::from_be_bytes([data[0], data[1]]);
        match record {
            0x0305 => file.units = data.to_vec(),
            0x0502 => began = at,
            0x0606 => {
                current = text(data);
                assert!(
                    !file.structures.contains_key(&current),
                    "{current} is in the file twice"
                );
                file.order.push(current.clone());
                file.structures
                    .insert(current.clone(), Structure::default());
            }
            0x0700 => {
                file.bytes
                    .insert(current.clone(), bytes[began..at + length].to_vec());
            }
            0x0800 | 0x0A00 | 0x0C00 => {
                element = record;
                (mirrored, angle) = (false, 0);
                points.clear();
            }
            0x0900 | 0x0B00 => panic!("a path or an array, which Skalp does not write"),
            0x0D02 => layer = short(),
            0x0E02 | 0x1602 => kind = short(),
            0x1A01 => mirrored = data[0] & 0x80 != 0,
            0x1C05 => {
                // Whole degrees: the first fraction byte and the
                // exponent are enough to tell 90, 180 and 270 apart
                angle = match (data[0], data[1]) {
                    (0x42, 0x5a) => 90,
                    (0x42, 0xb4) => 180,
                    (0x43, 0x10) => 270,
                    other => panic!("an angle of {other:x?}"),
                };
            }
            0x1003 => {
                points = data
                    .chunks(8)
                    .map(|p| {
                        (
                            i64::from(i32::from_be_bytes([p[0], p[1], p[2], p[3]])),
                            i64::from(i32::from_be_bytes([p[4], p[5], p[6], p[7]])),
                        )
                    })
                    .collect();
            }
            0x1206 | 0x1906 => string = text(data),
            0x1100 => {
                let structure = file.structures.get_mut(&current).unwrap();
                match element {
                    0x0800 => {
                        assert_eq!(points.len(), 5, "a rectangle is five points");
                        assert_eq!(points[0], points[4], "a boundary ends where it began");
                        let xs: BTreeSet<i64> = points.iter().map(|p| p.0).collect();
                        let ys: BTreeSet<i64> = points.iter().map(|p| p.1).collect();
                        assert_eq!((xs.len(), ys.len()), (2, 2), "a rectangle: {points:?}");
                        structure.boxes.push((
                            (layer, kind),
                            (
                                *xs.first().unwrap(),
                                *ys.first().unwrap(),
                                *xs.last().unwrap(),
                                *ys.last().unwrap(),
                            ),
                        ));
                    }
                    0x0A00 => structure
                        .refs
                        .push((string.clone(), mirrored, angle, points[0])),
                    _ => structure
                        .texts
                        .push(((layer, kind), points[0], string.clone())),
                }
            }
            _ => {}
        }
        at += length;
    }
    file
}

/// A point of a structure where a reference puts it, by the format's
/// rule: mirrored about the x axis, then turned, then moved
fn through((mirrored, angle, at): (bool, i64, (i64, i64)), (x, y): (i64, i64)) -> (i64, i64) {
    let y = if mirrored { -y } else { y };
    let (x, y) = match angle {
        0 => (x, y),
        90 => (-y, x),
        180 => (-x, -y),
        270 => (y, -x),
        _ => unreachable!(),
    };
    (at.0 + x, at.1 + y)
}

fn moved(by: (bool, i64, (i64, i64)), (x0, y0, x1, y1): Box) -> Box {
    let (a, b) = (through(by, (x0, y0)), through(by, (x1, y1)));
    (a.0.min(b.0), a.1.min(b.1), a.0.max(b.0), a.1.max(b.1))
}

pub(super) fn map() -> LayerMap {
    LayerMap::read(MAP, "demo.map").expect("the map reads")
}

#[test]
fn the_layout_has_every_cell_where_it_is_placed_and_every_wire_as_drawn() {
    let (built, wired) = wired();
    let (design, lef) = (&built.placed.design, &built.lef);
    let mut cells = Cells::default();
    let cell_bytes = cell_file(lef, NANOMETRES, 1);
    cells
        .read(&cell_bytes, "demo_sc.gds")
        .expect("the cells read");
    assert_eq!(cells.len(), lef.macros.len() + 2);
    let (bytes, report) = write_gds(design, &wired, lef, &map(), &cells).expect("it is written");
    let file = read(&bytes);
    let source = read(&cell_bytes);

    // The units are the cells' own, and so are the cells: those in use,
    // what they refer to, and no other, each as it stands in the PDK's
    // file
    assert_eq!(file.units, NANOMETRES);
    assert_eq!(design.dbu, 1000, "the fixture is in nanometres");
    let used: BTreeSet<&str> = design.components.iter().map(|c| c.cell.as_str()).collect();
    let mut expected: BTreeSet<&str> = used.clone();
    expected.insert("demo_sc__mark");
    expected.insert(design.name.as_str());
    assert_eq!(
        file.order
            .iter()
            .map(String::as_str)
            .collect::<BTreeSet<_>>(),
        expected
    );
    assert_eq!(file.order.last(), Some(&design.name), "the top is last");
    for cell in &used {
        assert_eq!(file.bytes[*cell], source.bytes[*cell], "{cell}");
    }
    assert_eq!(report.cells, used.len() + 1);
    assert_eq!(report.references, design.components.len());
    assert!(report.pins_left_out.is_empty());

    // Every component is one reference, and through it each pin of the
    // cell lies where the placement has it; so does the cell's origin
    // mark, which no symmetry of the pins could hide a wrong turn of
    let top = &file.structures[&design.name];
    assert_eq!(top.refs.len(), design.components.len());
    let mut orients: BTreeSet<&str> = BTreeSet::new();
    for (index, (component, (cell, mirrored, angle, at))) in
        design.components.iter().zip(&top.refs).enumerate()
    {
        assert_eq!(cell, &component.cell);
        orients.insert(component.orient.name());
        let by = (*mirrored, *angle, *at);
        let laid: BTreeSet<(Layer, Box)> = file.structures[cell]
            .boxes
            .iter()
            .map(|(layer, shape)| (*layer, moved(by, *shape)))
            .collect();
        let wanted: BTreeSet<(Layer, Box)> = lef.macros[cell]
            .pins
            .values()
            .flat_map(|pin| pin.shapes.iter())
            .map(|(layer, r)| (cell_layer(layer), placed(design, index, r)))
            .collect();
        assert_eq!(laid, wanted, "{} ({cell})", component.name);
        let (below, _, _, origin) = &file.structures[cell].refs[0];
        let mark = moved(
            by,
            moved((false, 0, *origin), file.structures[below].boxes[0].1),
        );
        let (w, h) = (component.width, component.height);
        let corner = match component.orient {
            Orient::N => (component.x, component.y, component.x + 10, component.y + 20),
            Orient::FN => (
                component.x + w - 10,
                component.y,
                component.x + w,
                component.y + 20,
            ),
            Orient::FS => (
                component.x,
                component.y + h - 20,
                component.x + 10,
                component.y + h,
            ),
            Orient::S => (
                component.x + w - 10,
                component.y + h - 20,
                component.x + w,
                component.y + h,
            ),
            other => panic!("a cell in a row stands {}", other.name()),
        };
        assert_eq!(
            mark,
            corner,
            "{} {}",
            component.name,
            component.orient.name()
        );
    }
    assert!(orients.len() >= 2, "rows alternate: {orients:?}");

    // The top's own rectangles are the wires, vias, patches, pins and
    // the die, each on the layers the map gives, and nothing else
    let mut wanted: Vec<(Layer, Box)> = vec![((235, 4), design.die)];
    let metal = |layer: &str| match layer {
        "li1" => 67,
        "met1" => 68,
        "met2" => 69,
        "met3" => 70,
        other => panic!("metal on {other}"),
    };
    let cut = |layer: &str| match layer {
        "mcon" => Some(67),
        "via" => Some(68),
        "via2" => Some(69),
        _ => None,
    };
    let mut vias = 0;
    for wiring in wired.nets.iter().flatten() {
        for s in &wiring.segments {
            let layer = &lef.layers[s.layer];
            let half = design.to_dbu(layer.width) / 2;
            wanted.push((
                (metal(&layer.name), 20),
                (
                    s.from.0.min(s.to.0) - half,
                    s.from.1.min(s.to.1) - half,
                    s.from.0.max(s.to.0) + half,
                    s.from.1.max(s.to.1) + half,
                ),
            ));
        }
        for (layer, patch) in &wiring.patches {
            wanted.push(((metal(&lef.layers[*layer].name), 20), *patch));
        }
        for via in &wiring.vias {
            vias += 1;
            for (layer, r) in &lef.vias[&wired.vias[via.via]].shapes {
                let to = match cut(layer) {
                    Some(number) => (number, 44),
                    None => (metal(layer), 20),
                };
                wanted.push((
                    to,
                    (
                        via.at.0 + design.to_dbu(r.x0),
                        via.at.1 + design.to_dbu(r.y0),
                        via.at.0 + design.to_dbu(r.x1),
                        via.at.1 + design.to_dbu(r.y1),
                    ),
                ));
            }
        }
    }
    assert!(vias > 0 && wanted.len() > 100, "{vias} vias");
    let mut names: Vec<(Layer, (i64, i64), String)> = Vec::new();
    let mut pin = |layer: &str, shape: Box, name: &str| {
        wanted.push(((metal(layer), 20), shape));
        wanted.push(((metal(layer), 16), shape));
        names.push((
            (metal(layer), 5),
            ((shape.0 + shape.2) / 2, (shape.1 + shape.3) / 2),
            name.to_string(),
        ));
    };
    let mut ports = 0;
    for port in design.pins.iter().filter(|pin| pin.placed) {
        ports += 1;
        let (x0, y0, x1, y1) = port.shape;
        pin(
            &port.layer,
            (port.x + x0, port.y + y0, port.x + x1, port.y + y1),
            &port.name,
        );
    }
    assert!(ports > 0);
    if let Some(grid) = &design.power {
        for (net, layer, shape) in &grid.pins {
            pin(layer, *shape, &grid.nets[*net].name);
        }
        for wire in &grid.wires {
            wanted.push(((metal(&wire.layer), 20), wire.shape));
        }
        for join in &grid.joins {
            for (layer, (x0, y0, x1, y1)) in &grid.vias[join.via].shapes {
                let to = match cut(layer) {
                    Some(number) => (number, 44),
                    None => (metal(layer), 20),
                };
                let (x, y) = join.at;
                wanted.push((to, (x + x0, y + y0, x + x1, y + y1)));
            }
        }
    }
    let mut found = top.boxes.clone();
    found.sort_unstable();
    wanted.sort_unstable();
    assert_eq!(found.len(), wanted.len());
    assert_eq!(found, wanted);
    assert_eq!(report.shapes, wanted.len());
    let mut texts = top.texts.clone();
    texts.sort();
    names.sort();
    assert_eq!(texts, names);
    assert_eq!(report.labels, names.len());

    // The same design gives the same file
    let again = write_gds(design, &wired, lef, &map(), &cells).expect("it is written");
    assert_eq!(again.0, bytes);
}

#[test]
fn cells_in_a_finer_unit_take_the_design_to_their_unit() {
    let (built, wired) = wired();
    let (design, lef) = (&built.placed.design, &built.lef);
    let mut coarse = Cells::default();
    coarse
        .read(&cell_file(lef, NANOMETRES, 1), "demo_sc.gds")
        .unwrap();
    let mut fine = Cells::default();
    fine.read(&cell_file(lef, HALF_NANOMETRES, 2), "demo_sc.gds")
        .unwrap();
    let one = read(&write_gds(design, &wired, lef, &map(), &coarse).unwrap().0);
    let two = read(&write_gds(design, &wired, lef, &map(), &fine).unwrap().0);
    assert_eq!(two.units, HALF_NANOMETRES);
    let (one, two) = (&one.structures[&design.name], &two.structures[&design.name]);
    assert_eq!(one.boxes.len(), two.boxes.len());
    for ((layer, a), (other, b)) in one.boxes.iter().zip(&two.boxes) {
        assert_eq!(layer, other);
        assert_eq!((a.0 * 2, a.1 * 2, a.2 * 2, a.3 * 2), *b);
    }
    for (a, b) in one.refs.iter().zip(&two.refs) {
        assert_eq!((a.3 .0 * 2, a.3 .1 * 2), b.3);
    }
    for (a, b) in one.texts.iter().zip(&two.texts) {
        assert_eq!((a.1 .0 * 2, a.1 .1 * 2), b.1);
    }

    // Cells in a coarser unit than the design's (gf180mcu's DEF is in
    // half nanometres, its cells in nanometres) take a design whose
    // every point is on their grid, and no other
    let mut halved = design.clone();
    halved.dbu = 2000;
    let double = |(a, b, c, d): Box| (a * 2, b * 2, c * 2, d * 2);
    halved.die = double(halved.die);
    for c in &mut halved.components {
        (c.x, c.y, c.width, c.height) = (c.x * 2, c.y * 2, c.width * 2, c.height * 2);
    }
    for pin in &mut halved.pins {
        (pin.x, pin.y, pin.shape) = (pin.x * 2, pin.y * 2, double(pin.shape));
    }
    if let Some(grid) = &mut halved.power {
        for wire in &mut grid.wires {
            wire.shape = double(wire.shape);
        }
        for via in &mut grid.vias {
            for (_, shape) in &mut via.shapes {
                *shape = double(*shape);
            }
        }
        for join in &mut grid.joins {
            join.at = (join.at.0 * 2, join.at.1 * 2);
        }
        for (_, _, shape) in &mut grid.pins {
            *shape = double(*shape);
        }
    }
    let mut doubled = wired.clone();
    for wiring in doubled.nets.iter_mut().flatten() {
        for s in &mut wiring.segments {
            (s.from, s.to) = ((s.from.0 * 2, s.from.1 * 2), (s.to.0 * 2, s.to.1 * 2));
        }
        for via in &mut wiring.vias {
            via.at = (via.at.0 * 2, via.at.1 * 2);
        }
        for (_, patch) in &mut wiring.patches {
            *patch = double(*patch);
        }
    }
    let same = write_gds(&halved, &doubled, lef, &map(), &coarse)
        .unwrap()
        .0;
    assert_eq!(
        same,
        write_gds(design, &wired, lef, &map(), &coarse).unwrap().0
    );
    halved.components[0].x += 1;
    let error = write_gds(&halved, &doubled, lef, &map(), &coarse)
        .unwrap_err()
        .to_string();
    assert!(
        error.contains("in units of 1/2000 micron, has a point that is not a whole number"),
        "{error}"
    );

    // Cells in two units cannot go into one file
    let error = fine
        .read(&cell_file(lef, NANOMETRES, 1), "other.gds")
        .unwrap_err()
        .to_string();
    assert!(
        error.starts_with("other.gds:") && error.contains("different units"),
        "{error}"
    );
}

#[test]
fn a_layout_that_would_lack_cells_or_metal_is_not_written() {
    let (built, wired) = wired();
    let (design, lef) = (&built.placed.design, &built.lef);
    let mut cells = Cells::default();
    let bytes = cell_file(lef, NANOMETRES, 1);
    cells.read(&bytes, "demo_sc.gds").unwrap();

    // No cell file at all
    let error = write_gds(design, &wired, lef, &map(), &Cells::default())
        .unwrap_err()
        .to_string();
    assert!(error.contains("no cell GDS was read"), "{error}");

    // A map without the layer of a via's cuts, and one without a
    // metal's wires
    let without = |line: &str| {
        let text: String = MAP
            .lines()
            .filter(|l| !l.starts_with(line))
            .map(|l| format!("{l}\n"))
            .collect();
        assert_ne!(text, MAP);
        write_gds(
            design,
            &wired,
            lef,
            &LayerMap::read(&text, "demo.map").unwrap(),
            &cells,
        )
    };
    let error = without("via ").unwrap_err().to_string();
    assert!(
        error.contains("no GDS layer for the shapes of vias on via (`via VIA`)"),
        "{error}"
    );
    let error = without("met2   NET").unwrap_err().to_string();
    assert!(
        error.contains("the wires of signal nets on met2 (`met2 NET`)"),
        "{error}"
    );
    // Without a layer for the pins' names the layout is written, and
    // says what it lacks
    let pin_layer = design.pins.iter().find(|p| p.placed).unwrap().layer.clone();
    let (_, report) = without(&format!("NAME   {pin_layer}/PIN")).expect("it is written");
    assert_eq!(report.pins_left_out, [pin_layer]);

    // A cell file that lacks a cell of the design: cut the file off
    // before the first cell in use and end it there
    let first = read(&bytes)
        .order
        .iter()
        .find(|name| design.components.iter().any(|c| &c.cell == *name))
        .unwrap()
        .clone();
    let mut at = 0;
    let mut began = 0;
    loop {
        let length = u16::from_be_bytes([bytes[at], bytes[at + 1]]) as usize;
        match u16::from_be_bytes([bytes[at + 2], bytes[at + 3]]) {
            0x0502 => began = at,
            0x0606 if bytes[at + 4..at + length].starts_with(first.as_bytes()) => break,
            _ => {}
        }
        at += length;
    }
    let mut short = bytes[..began].to_vec();
    let mut lacking = Cells::default();
    let error = lacking.read(&short, "cut.gds").unwrap_err().to_string();
    assert!(error.contains("cut short"), "{error}");
    record(&mut short, 0x0400, &[]);
    let mut lacking = Cells::default();
    lacking.read(&short, "cut.gds").unwrap();
    let error = write_gds(design, &wired, lef, &map(), &lacking)
        .unwrap_err()
        .to_string();
    assert!(
        error.contains("the cell GDS has no layout for") && error.contains(&format!("`{first}`")),
        "{error}"
    );

    // What is no GDS at all
    let error = Cells::default()
        .read(b"VERSION 5.8 ;\nDESIGN x ;\n", "design.def")
        .unwrap_err()
        .to_string();
    assert!(
        error.starts_with("design.def:") && error.contains("no GDS file"),
        "{error}"
    );
}

#[test]
fn a_cell_turned_any_of_the_eight_ways_is_laid_out_that_way() {
    let (built, wired) = wired();
    let lef = &built.lef;
    let mut design = built.placed.design.clone();
    let ways = [
        Orient::N,
        Orient::S,
        Orient::W,
        Orient::E,
        Orient::FN,
        Orient::FS,
        Orient::FW,
        Orient::FE,
    ];
    for (component, orient) in design.components.iter_mut().zip(ways) {
        component.orient = orient;
    }
    let mut cells = Cells::default();
    cells
        .read(&cell_file(lef, NANOMETRES, 1), "demo_sc.gds")
        .unwrap();
    let file = read(&write_gds(&design, &wired, lef, &map(), &cells).unwrap().0);
    let top = &file.structures[&design.name];
    for (component, (cell, mirrored, angle, at)) in design.components.iter().zip(&top.refs).take(8)
    {
        // The mark at the cell's origin is 10 wide and 20 high. Turned
        // each way, the cell's outline (as wide as the cell is high
        // when it lies on its side) has its lower left corner where the
        // component is placed. The eight cases are as KLayout's
        // stream-out of a DEF lays a cell of each of the three PDKs.
        let (x, y, w, h) = (component.x, component.y, component.width, component.height);
        let wanted = match component.orient {
            Orient::N => (x, y, x + 10, y + 20),
            Orient::S => (x + w - 10, y + h - 20, x + w, y + h),
            Orient::W => (x + h - 20, y, x + h, y + 10),
            Orient::E => (x, y + w - 10, x + 20, y + w),
            Orient::FN => (x + w - 10, y, x + w, y + 20),
            Orient::FS => (x, y + h - 20, x + 10, y + h),
            // Mirrored top to bottom first, then turned as W and E are:
            // the origin stays, or ends at the upper right
            Orient::FW => (x, y, x + 20, y + 10),
            Orient::FE => (x + h - 20, y + w - 10, x + h, y + w),
        };
        let (below, _, _, origin) = &file.structures[cell].refs[0];
        let mark = moved(
            (*mirrored, *angle, *at),
            moved((false, 0, *origin), file.structures[below].boxes[0].1),
        );
        assert_eq!(mark, wanted, "{}", component.orient.name());
    }
}

/// An instance: its name, its cell, and each pin with what it is on
pub(super) type Instance = (String, String, Vec<(String, String)>);

/// The instances of a structural Verilog module as this test reads
/// them: name, cell, and each pin with what it is on
pub(super) fn instances(text: &str) -> Vec<Instance> {
    text.lines()
        .filter_map(|line| {
            let line = line.trim().strip_suffix(");")?;
            let (head, pins) = line.split_once(" (")?;
            let (cell, name) = head.split_once(' ')?;
            if cell == "module" {
                return None;
            }
            let pins = pins
                .split(", ")
                .filter(|pin| !pin.is_empty())
                .map(|pin| {
                    let (pin, net) = pin
                        .strip_prefix('.')
                        .and_then(|pin| pin.strip_suffix(')'))
                        .and_then(|pin| pin.split_once('('))
                        .unwrap_or_else(|| panic!("a pin: `{pin}`"));
                    (pin.to_string(), net.to_string())
                })
                .collect();
            Some((name.trim().to_string(), cell.to_string(), pins))
        })
        .collect()
}

#[test]
fn the_netlist_for_lvs_has_every_cell_of_the_layout_with_its_power() {
    use skalp_place_route::asic::design::NetPin;
    use skalp_place_route::asic::lef::PinUse;
    use skalp_place_route::asic::netlist::powered_verilog;
    use skalp_place_route::asic::power::{PowerGrid, PowerNet};

    let (built, _) = wired();
    let lef = &built.lef;
    let mut design = built.placed.design.clone();

    // Without a power grid there is nothing to put the power pins on
    design.power = None;
    let error = powered_verilog(&design, lef).unwrap_err().to_string();
    assert!(error.contains("no power grid"), "{error}");

    // Two nets, and the cells' power pins on them
    let mut grid = PowerGrid {
        nets: vec![
            PowerNet {
                name: "VPWR".to_string(),
                ground: false,
                pins: Vec::new(),
            },
            PowerNet {
                name: "VGND".to_string(),
                ground: true,
                pins: Vec::new(),
            },
        ],
        ..PowerGrid::default()
    };
    grid.connect(&design.components, lef);
    design.power = Some(grid);

    let text = powered_verilog(&design, lef).expect("it is written");
    let found = instances(&text);

    // One instance for each component, physical-only ones too, in their
    // order, of its cell
    assert_eq!(found.len(), design.components.len());
    assert!(design.components.iter().any(|c| c.physical_only) || design.components.len() > 10);
    // A name that is no plain identifier is written escaped: a
    // backslash before it and a space after. The design's own names
    // have DEF's backslash before each bracket, which is not part of
    // the name.
    let escaped = |name: &str| -> String {
        let name = name.replace('\\', "");
        if name.chars().all(|c| c.is_ascii_alphanumeric() || c == '_') {
            name
        } else {
            format!("\\{name} ")
        }
    };
    let name_of = |net: usize| -> String {
        // A net with a pin of the design on it goes by that pin
        match design.pins.iter().find(|pin| pin.net == net) {
            Some(pin) => pin.name.clone(),
            None => escaped(&design.nets[net].name),
        }
    };
    assert!(
        design.nets.iter().any(|net| net.name.contains('\\')),
        "the fixture has a net with a bracket in its name"
    );
    let mut power_pins = 0;
    for (index, (component, (name, cell, pins))) in design.components.iter().zip(&found).enumerate()
    {
        assert_eq!((name, cell), (&component.name, &component.cell));
        // What the design says its pins are on: the nets, and for the
        // power and ground pins the grid's net of that kind
        let mut wanted: Vec<(String, String)> = Vec::new();
        for (pin_name, pin) in &lef.macros[&component.cell].pins {
            match pin.pin_use {
                PinUse::Power => wanted.push((pin_name.clone(), "VPWR".to_string())),
                PinUse::Ground => wanted.push((pin_name.clone(), "VGND".to_string())),
                _ => {
                    let net = design.nets.iter().position(|net| {
                        net.pins.iter().any(|p| {
                            matches!(p, NetPin::Cell { component: c, pin: n }
                                if *c == index && n == pin_name)
                        })
                    });
                    if let Some(net) = net {
                        wanted.push((pin_name.clone(), name_of(net)));
                    }
                }
            }
        }
        power_pins += wanted
            .iter()
            .filter(|(_, net)| net == "VPWR" || net == "VGND")
            .count();
        assert_eq!(pins, &wanted, "{name}");
    }
    assert_eq!(power_pins, 2 * design.components.len());

    // The module has the power nets and the design's pins as its ports,
    // a bus where every bit of a name is there
    let header: String = text
        .lines()
        .skip_while(|line| !line.starts_with("module "))
        .take_while(|line| !line.starts_with(");"))
        .skip(1)
        .map(|line| line.trim().trim_end_matches(',').to_string() + " ")
        .collect();
    let ports: Vec<&str> = header.split_whitespace().collect();
    assert_eq!(&ports[..2], ["VPWR", "VGND"]);
    assert!(text.contains(&format!("module {} (", design.name)));
    assert!(text.contains("  inout VPWR;\n  inout VGND;\n"));
    for pin in &design.pins {
        let base = pin.name.split('[').next().unwrap();
        assert!(ports.contains(&base), "{} in {ports:?}", pin.name);
        let direction = if pin.is_input { "input" } else { "output" };
        assert!(
            text.lines().any(|line| {
                line.starts_with(&format!("  {direction} ")) && line.ends_with(&format!(" {base};"))
            }),
            "{direction} {base}"
        );
    }
    let buses = design.pins.iter().filter(|p| p.name.contains('[')).count();
    assert!(buses > 0, "the fixture has a bus");
    assert_eq!(
        ports.len(),
        2 + design.pins.len() - buses
            + design
                .pins
                .iter()
                .filter(|p| p.name.ends_with("[0]"))
                .count()
    );
    // Every net that is no port and has pins is a wire, once
    for (index, net) in design.nets.iter().enumerate() {
        let wires = text
            .lines()
            .filter(|line| *line == format!("  wire {};", escaped(&net.name)))
            .count();
        let port = design.pins.iter().any(|pin| pin.net == index);
        assert_eq!(
            wires,
            usize::from(!port && !net.pins.is_empty()),
            "{}",
            net.name
        );
    }
    assert!(text.ends_with("endmodule\n"));
}
