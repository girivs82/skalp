//! A design mapped onto a PDK-style library is placed into standard cell
//! rows, and the placement names what the netlist names
//!
//! Each test compiles a design onto the cells of
//! `tests/fixtures/pdk/demo_sc.lib`, places it with the outlines of
//! `tests/fixtures/pdk/demo_sc.lef`, and compares the placement (as DEF, the
//! file the PDK's own tools read) with the structural Verilog written for
//! the same netlist: a tool that reads both must find every instance, pin
//! and net of one in the other.

use skalp_frontend::parse_and_build_hir;
use skalp_lir::liberty::{import_liberty, parse_liberty};
use skalp_lir::pdk_netlist::{
    fit_to_library, physical_netlist, write_structural_verilog, PhysicalNetlist,
};
use skalp_lir::{lower_mir_module_to_lir, synthesize, SynthPreset};
use skalp_mir::MirCompiler;
use skalp_place_route::asic::{self, def, FloorplanOptions, Lef, NetPin, Status};
use std::collections::{BTreeMap, BTreeSet};

const LIBERTY: &str = include_str!("../fixtures/pdk/demo_sc.lib");
const LEF: &str = include_str!("../fixtures/pdk/demo_sc.lef");

const COUNTER: &str = r#"
entity Counter {
    in clk: clock
    in rst: reset
    in enable: bit
    in step: bit[8]
    out count: bit[8]
    out wrapped: bit
}

impl Counter {
    signal c: bit[8] = 0
    signal w: bit = 0
    on(clk.rise) {
        if (rst) {
            c = 0
            w = 0
        } else if (enable) {
            c = c + step
            w = (c + step) < c
        }
    }
    count = c
    wrapped = w
}
"#;

/// Compile `source` onto the demo library: the Verilog written for it and
/// the netlist as placement sees it
fn build(source: &str) -> (String, PhysicalNetlist) {
    let liberty = parse_liberty(LIBERTY).expect("the fixture library parses");
    let (library, _) = import_liberty(&liberty, &[]).expect("the fixture library imports");
    let hir = parse_and_build_hir(source).expect("the design parses");
    let mir = MirCompiler::new()
        .compile(&hir)
        .expect("the design compiles");
    let module = mir.modules.first().expect("the design has a module");
    let lir = lower_mir_module_to_lir(module);
    let mut netlist = synthesize(&lir.lir, &library, SynthPreset::Balanced).netlist;
    fit_to_library(&mut netlist, &library).expect("the netlist fits the library");
    let verilog = write_structural_verilog(&netlist, &library).expect("the netlist is written");
    let view = physical_netlist(&netlist, &library).expect("the netlist can be placed");
    (verilog, view)
}

fn demo_lef() -> Lef {
    let mut lef = Lef::default();
    lef.read_text(LEF, "demo_sc.lef")
        .expect("the fixture reads");
    lef.finish().expect("the fixture is complete")
}

/// The instances of a structural Verilog text: name to (cell, pin to net)
fn verilog_instances(verilog: &str) -> BTreeMap<String, (String, BTreeMap<String, String>)> {
    let mut instances: BTreeMap<String, (String, BTreeMap<String, String>)> = BTreeMap::new();
    let mut current = String::new();
    let mut in_body = false;
    for line in verilog.lines() {
        let line = line.trim();
        if line == ");" {
            in_body = true;
        } else if let Some(rest) = line.strip_prefix('.') {
            let (pin, net) = rest.split_once('(').expect("a pin connection");
            let net = net.trim_end_matches(',').strip_suffix(')').unwrap().trim();
            instances
                .get_mut(&current)
                .expect("a connection follows an instance")
                .1
                .insert(pin.to_string(), net.to_string());
        } else if in_body && line.ends_with('(') {
            let mut words = line.split_whitespace();
            let cell = words.next().unwrap().to_string();
            current = words.next().unwrap().to_string();
            instances.insert(current.clone(), (cell, BTreeMap::new()));
        }
    }
    instances
}

#[test]
fn the_placement_view_names_what_the_verilog_names() {
    let (verilog, view) = build(COUNTER);
    let instances = verilog_instances(&verilog);
    assert!(instances.len() > 20, "{verilog}");
    assert_eq!(view.name, "Counter");
    assert_eq!(view.instances.len(), instances.len());
    for instance in &view.instances {
        let (cell, pins) = &instances[&instance.name];
        assert_eq!(&instance.cell, cell, "{}", instance.name);
        let connections: BTreeMap<String, String> = instance
            .connections
            .iter()
            .map(|(pin, net)| (pin.clone(), view.nets[*net].clone()))
            .collect();
        assert_eq!(&connections, pins, "{}", instance.name);
    }

    // One port per bit, named as the Verilog's bus bits are
    let ports: Vec<(&str, bool)> = view
        .ports
        .iter()
        .map(|p| (p.name.as_str(), p.is_input))
        .collect();
    assert_eq!(ports.len(), 20);
    assert!(ports.contains(&("clk", true)));
    assert!(ports.contains(&("step[7]", true)));
    assert!(ports.contains(&("count[0]", false)));
    assert!(ports.contains(&("wrapped", false)));
    for port in &view.ports {
        assert_eq!(view.nets[port.net], port.name);
    }
    // Net names are unique
    let unique: BTreeSet<&String> = view.nets.iter().collect();
    assert_eq!(unique.len(), view.nets.len());
}

#[test]
fn a_synthesized_design_is_placed_legally() {
    let (verilog, view) = build(COUNTER);
    let lef = demo_lef();
    let options = FloorplanOptions {
        utilization: 0.6,
        tap: Some(("demo_sc__tap_1".to_string(), 13.0)),
        ..Default::default()
    };
    let (design, report) = asic::place(&view, &lef, &options).expect("the design places");
    assert_eq!(asic::check::check(&design, &lef), Vec::<String>::new());
    assert_eq!(report.cells, view.instances.len());
    assert!(
        report.utilization <= 0.6 && report.utilization > 0.45,
        "{report:?}"
    );
    assert!(
        report.hpwl_um > 0.0 && report.hpwl_um <= report.hpwl_legal_um,
        "{report:?}"
    );

    // The DEF holds every instance of the Verilog on the same cell, and
    // every net with the same ends
    let text = def::write_def(&design);
    let read = def::read_def(&text, "counter.def", &lef).expect("the DEF reads back");
    let instances = verilog_instances(&verilog);
    let placed: BTreeMap<&str, &str> = read
        .components
        .iter()
        .filter(|c| !c.physical_only)
        .map(|c| (c.name.as_str(), c.cell.as_str()))
        .collect();
    assert_eq!(placed.len(), instances.len());
    for (name, (cell, _)) in &instances {
        assert_eq!(placed[name.as_str()], cell, "{name}");
    }
    let mut ends: BTreeMap<(String, String), String> = BTreeMap::new();
    for net in &read.nets {
        for pin in &net.pins {
            if let NetPin::Cell { component, pin } = pin {
                let name = read.components[*component].name.clone();
                assert!(ends.insert((name, pin.clone()), net.name.clone()).is_none());
            }
        }
    }
    for (name, (_, pins)) in &instances {
        for (pin, net) in pins {
            assert_eq!(&ends[&(name.clone(), pin.clone())], net, "{name}.{pin}");
        }
    }
    // The clock net is marked, and every port has a pin at the edge
    assert!(text.contains("- clk ( PIN clk )"), "{text}");
    let clock = read.nets.iter().find(|n| n.name == "clk").unwrap();
    assert!(clock.is_clock);
    assert_eq!(read.pins.len(), 20);
    assert!(read.pins.iter().all(|p| p.placed));
    // Well taps are fixed, and the only cells not in the netlist
    assert!(read
        .components
        .iter()
        .all(|c| c.physical_only == (c.status == Status::Fixed)
            && c.physical_only == (c.cell == "demo_sc__tap_1")));
}

// ---------------------------------------------------------------------
// Load repair: drivers sized up and buffers added for the placed loads
// ---------------------------------------------------------------------

use skalp_lir::gate_netlist::{Cell, CellId, GateNetId, GateNetlist};
use skalp_lir::TechLibrary;
use skalp_place_route::asic::repair::{repair_round, slew_target_ps};
use skalp_place_route::asic::RepairOptions;

fn demo_library() -> TechLibrary {
    let liberty = parse_liberty(LIBERTY).expect("the fixture library parses");
    import_liberty(&liberty, &[])
        .expect("the fixture library imports")
        .0
}

fn tapped(utilization: f64) -> FloorplanOptions {
    FloorplanOptions {
        utilization,
        tap: Some(("demo_sc__tap_1".to_string(), 13.0)),
        ..Default::default()
    }
}

fn comb(netlist: &mut GateNetlist, cell: &str, path: String, inputs: &[GateNetId], out: GateNetId) {
    netlist.add_cell(Cell::new_comb(
        CellId(0),
        format!("demo_sc__{cell}"),
        "demo_sc_tt".to_string(),
        0.0,
        path,
        inputs.to_vec(),
        vec![out],
    ));
}

/// Input `a` through one `driver` cell onto net `heavy`, read by `readers`
/// inverters that each drive an output
fn fan(driver: &str, readers: usize, library: &TechLibrary) -> GateNetlist {
    let mut netlist = GateNetlist::new("Fan".to_string(), library.name.clone());
    let a = netlist.add_input("a".to_string());
    let heavy = netlist.add_net(skalp_lir::gate_netlist::GateNet::new(
        GateNetId(0),
        "heavy".to_string(),
    ));
    comb(&mut netlist, driver, "fan.driver".to_string(), &[a], heavy);
    for i in 0..readers {
        let y = netlist.add_output(format!("y{i}"));
        comb(&mut netlist, "inv_1", format!("fan.r{i}"), &[heavy], y);
    }
    netlist.rebuild_net_connectivity();
    fit_to_library(&mut netlist, library).expect("the netlist fits the library");
    netlist
}

/// Whether the Verilog and the placement name the same instances on the
/// same cells with the same nets on every pin
fn assert_placement_is_of(design: &asic::Design, netlist: &GateNetlist, library: &TechLibrary) {
    let verilog = write_structural_verilog(netlist, library).expect("the netlist is written");
    let instances = verilog_instances(&verilog);
    let mut placed = 0;
    for c in design.components.iter().filter(|c| !c.physical_only) {
        assert_eq!(instances[&c.name].0, c.cell, "{}", c.name);
        placed += 1;
    }
    assert_eq!(placed, instances.len());
    let view = physical_netlist(netlist, library).expect("the netlist can be placed");
    let mut ends: BTreeMap<(String, String), String> = BTreeMap::new();
    for net in &design.nets {
        for pin in &net.pins {
            if let NetPin::Cell { component, pin } = pin {
                let name = design.components[*component].name.clone();
                assert!(ends.insert((name, pin.clone()), net.name.clone()).is_none());
            }
        }
    }
    for instance in &view.instances {
        for (pin, net) in &instance.connections {
            assert_eq!(
                ends[&(instance.name.clone(), pin.clone())],
                view.nets[*net],
                "{}.{pin}",
                instance.name
            );
        }
    }
}

/// The nets a further round of repair still finds over their driver's load
fn still_overloaded(
    netlist: &GateNetlist,
    library: &TechLibrary,
    design: &asic::Design,
    lef: &Lef,
    slew_ps: f64,
) -> Vec<String> {
    let view = physical_netlist(netlist, library).expect("the netlist can be placed");
    let mut scratch = netlist.clone();
    repair_round(
        &mut scratch,
        library,
        &view,
        design,
        lef,
        &RepairOptions {
            max_slew_ps: Some(slew_ps),
            ..Default::default()
        },
        None,
    )
    .expect("the round runs")
    .overloaded
}

#[test]
fn the_library_says_what_each_cell_drives() {
    let library = demo_library();
    assert_eq!(library.max_transition_ps, Some(1500.0));
    let close = |a: f64, b: f64| (a - b).abs() < 1e-6 * b.abs().max(1.0);

    let inv = library.get_cell("demo_sc__inv_1").unwrap();
    let drive = inv.drive.as_ref().expect("the inverter is characterized");
    // The slower edge (rising): 40 ps into nothing, 30 ps per femtofarad
    assert!(close(drive.slew_base_ps, 40.0), "{drive:?}");
    assert!(close(drive.slew_ps_per_ff, 30.0), "{drive:?}");
    assert_eq!(drive.max_capacitance_ff, Some(50.0));
    assert!(close(drive.pin_capacitance_ff["A"], 2.0), "{drive:?}");
    assert!(close(drive.slew_ps(10.0), 340.0));
    // 750 ps is reached at 23.67 fF; a slow enough target leaves the
    // library's own limit on the load
    assert!(close(drive.load_limit_ff(750.0), 710.0 / 30.0));
    assert!(close(drive.load_limit_ff(3000.0), 50.0));
    assert_eq!(drive.load_limit_ff(10.0), 0.0);

    let strong = library.get_cell("demo_sc__inv_4").unwrap();
    let strong = strong.drive.as_ref().unwrap();
    assert!(close(strong.slew_ps_per_ff, 7.5), "{strong:?}");
    assert!(close(strong.pin_capacitance_ff["A"], 8.0), "{strong:?}");

    let flop = library.get_cell("demo_sc__dfrtp_1").unwrap();
    let pins = &flop.drive.as_ref().unwrap().pin_capacitance_ff;
    assert_eq!(
        pins.keys().map(String::as_str).collect::<Vec<_>>(),
        ["D", "CLK", "RESET_B"]
    );
    // A tie cell has no arcs and no limit: nothing is known of its drive
    assert!(library
        .get_cell("demo_sc__conb_1:HI")
        .unwrap()
        .drive
        .is_none());

    // The target is half the library's limit unless one is given
    let target = |max_slew_ps| {
        slew_target_ps(
            &library,
            &RepairOptions {
                max_slew_ps,
                ..Default::default()
            },
        )
    };
    assert_eq!(target(None).unwrap(), 750.0);
    assert_eq!(target(Some(300.0)).unwrap(), 300.0);
    let error = target(Some(0.0)).unwrap_err().to_string();
    assert!(error.contains("is not positive"), "{error}");
    let mut unlimited = library.clone();
    unlimited.max_transition_ps = None;
    let error = slew_target_ps(&unlimited, &RepairOptions::default())
        .unwrap_err()
        .to_string();
    assert!(error.contains("gives no transition limit"), "{error}");

    // Wire capacitance comes from the LEF's layers: plate and two edges
    let lef = demo_lef();
    let met2 = lef.layers.iter().find(|l| l.name == "met2").unwrap();
    assert!(close(
        met2.wire_ff_per_um(),
        1e3 * (0.0000175 * 0.14 + 2.0 * 0.0000378)
    ));
    assert_eq!(met2.sheet_resistance, 0.125);
}

#[test]
fn a_driver_over_its_load_is_sized_up() {
    let library = demo_library();
    let lef = demo_lef();
    // Fourteen inverter inputs are 28 fF before any wire; the smallest
    // inverter reaches 750 ps at 23.7 fF, the next size at 47.3 fF
    let mut netlist = fan("inv_1", 14, &library);
    let before = netlist.cells.len();
    let (design, report, repaired) = asic::place_and_repair(
        &mut netlist,
        &library,
        &lef,
        &tapped(0.5),
        &RepairOptions::default(),
    )
    .expect("the design places");
    assert_eq!(repaired.max_slew_ps, 750.0);
    assert_eq!(
        (repaired.overloaded, repaired.resized, repaired.buffers),
        (1, 1, 0),
        "{repaired:?}"
    );
    assert_eq!(repaired.unrepaired, Vec::<String>::new());
    assert_eq!(netlist.cells.len(), before);
    assert_eq!(netlist.cells[0].cell_type, "demo_sc__inv_2");
    assert!(netlist.cells[1..]
        .iter()
        .all(|c| c.cell_type == "demo_sc__inv_1"));
    assert_eq!(asic::check::check(&design, &lef), Vec::<String>::new());
    assert_eq!(report.cells, before);
    assert_placement_is_of(&design, &netlist, &library);
    assert!(still_overloaded(&netlist, &library, &design, &lef, 750.0).is_empty());

    // A design within its limits is left as it was
    let mut light = fan("inv_1", 4, &library);
    let untouched = write_structural_verilog(&light, &library).unwrap();
    let (_, _, repaired) = asic::place_and_repair(
        &mut light,
        &library,
        &lef,
        &tapped(0.5),
        &RepairOptions::default(),
    )
    .expect("the design places");
    assert_eq!(
        (repaired.overloaded, repaired.resized, repaired.buffers),
        (0, 0, 0)
    );
    assert_eq!(
        write_structural_verilog(&light, &library).unwrap(),
        untouched
    );
}

/// The library and the cells with one buffer more: as strong as `buf_2`
/// and smaller, and `later_ps` later than it into any load
fn with_a_second_buffer(later_ps: u32) -> (TechLibrary, Lef) {
    let (mut library, mut lef) = (demo_library(), demo_lef());
    let mut cell = library.get_cell("demo_sc__buf_2").unwrap().clone();
    cell.name = "demo_sc__bufbuf_2".to_string();
    cell.area = Some(5.0);
    for arc in cell.timing.as_mut().unwrap().arcs.values_mut() {
        arc.rise_base_ps += later_ps;
        arc.fall_base_ps += later_ps;
    }
    let mut shape = lef.macros["demo_sc__buf_1"].clone();
    shape.name = cell.name.clone();
    lef.macros.insert(cell.name.clone(), shape);
    library.add_cell(cell);
    (library, lef)
}

#[test]
fn a_driver_is_not_replaced_by_a_slower_cell() {
    // Fourteen inverter inputs are too much for the smallest buffer and
    // within what the next drives. The smallest cell that will do is the
    // added one, and it is taken while it is no slower than the driver
    let sized_up_to = |later_ps: u32| {
        let (library, lef) = with_a_second_buffer(later_ps);
        let mut netlist = fan("buf_1", 14, &library);
        let (design, _, repaired) = asic::place_and_repair(
            &mut netlist,
            &library,
            &lef,
            &tapped(0.5),
            &RepairOptions::default(),
        )
        .expect("the design places");
        assert_eq!(
            (repaired.overloaded, repaired.resized, repaired.buffers),
            (1, 1, 0),
            "{repaired:?}"
        );
        assert_eq!(repaired.unrepaired, Vec::<String>::new());
        assert_eq!(asic::check::check(&design, &lef), Vec::<String>::new());
        assert!(still_overloaded(&netlist, &library, &design, &lef, 750.0).is_empty());
        netlist.cells[0].cell_type.clone()
    };
    assert_eq!(sized_up_to(0), "demo_sc__bufbuf_2");
    // A second stage inside makes it later than the driver it would
    // replace, into the same load: then the next size of the driver's own
    // kind is taken, though it is larger
    assert_eq!(sized_up_to(1000), "demo_sc__buf_2");
}

#[test]
fn a_net_no_size_of_its_driver_can_drive_is_buffered() {
    let library = demo_library();
    let lef = demo_lef();
    // 120 inverter inputs are 240 fF: beyond the largest inverter (94.7 fF)
    // and beyond one of the largest buffer (189.3 fF)
    let mut netlist = fan("inv_1", 120, &library);
    let (design, report, repaired) = asic::place_and_repair(
        &mut netlist,
        &library,
        &lef,
        &tapped(0.5),
        &RepairOptions::default(),
    )
    .expect("the design places");
    assert_eq!(repaired.overloaded, 1, "{repaired:?}");
    assert!(repaired.buffers >= 2, "{repaired:?}");
    assert_eq!(repaired.unrepaired, Vec::<String>::new());
    assert_eq!(netlist.cells.len(), 121 + repaired.buffers);
    assert_eq!(report.cells, netlist.cells.len());
    assert_eq!(asic::check::check(&design, &lef), Vec::<String>::new());
    assert_placement_is_of(&design, &netlist, &library);
    assert!(still_overloaded(&netlist, &library, &design, &lef, 750.0).is_empty());

    // Every reader is behind a buffer or still on the driver's net, the
    // buffers read the driver's net, and each is named after it
    let view = physical_netlist(&netlist, &library).unwrap();
    let buffers: Vec<&_> = view
        .instances
        .iter()
        .filter(|i| i.cell.starts_with("demo_sc__buf_"))
        .collect();
    assert_eq!(buffers.len(), repaired.buffers);
    let mut behind: BTreeSet<&str> = BTreeSet::new();
    for buffer in &buffers {
        let pins: BTreeMap<&str, &str> = buffer
            .connections
            .iter()
            .map(|(pin, net)| (pin.as_str(), view.nets[*net].as_str()))
            .collect();
        assert_eq!(pins["A"], "heavy", "{}", buffer.name);
        assert!(pins["X"].starts_with("heavy_buf"), "{}", buffer.name);
        assert!(behind.insert(pins["X"]));
    }
    let mut readers = 0;
    for instance in view.instances.iter().filter(|i| i.cell == "demo_sc__inv_1") {
        let (_, net) = instance.connections.iter().find(|c| c.0 == "A").unwrap();
        let net = view.nets[*net].as_str();
        if net != "a" {
            assert!(net == "heavy" || behind.contains(net), "{net}");
            readers += 1;
        }
    }
    assert_eq!(readers, 120);

    // Each buffer sits among the cells it drives: within the box around them
    let at: BTreeMap<&str, (i64, i64)> = design
        .components
        .iter()
        .map(|c| (c.name.as_str(), (c.x, c.y)))
        .collect();
    for net in design
        .nets
        .iter()
        .filter(|n| n.name.starts_with("heavy_buf"))
    {
        let cells: Vec<(&str, &str)> = net
            .pins
            .iter()
            .filter_map(|p| match p {
                NetPin::Cell { component, pin } => {
                    Some((design.components[*component].name.as_str(), pin.as_str()))
                }
                NetPin::Port(_) => None,
            })
            .collect();
        let driver = cells.iter().find(|c| c.1 == "X").unwrap().0;
        let read: Vec<(i64, i64)> = cells
            .iter()
            .filter(|c| c.1 == "A")
            .map(|c| at[c.0])
            .collect();
        let slack = 5 * design.rows[0].height;
        let (x, y) = at[driver];
        assert!(
            x >= read.iter().map(|p| p.0).min().unwrap() - slack
                && x <= read.iter().map(|p| p.0).max().unwrap() + slack
                && y >= read.iter().map(|p| p.1).min().unwrap() - slack
                && y <= read.iter().map(|p| p.1).max().unwrap() + slack,
            "{driver} at {x},{y} drives {read:?}"
        );
    }

    // The same run again gives the same netlist and placement
    let mut again = fan("inv_1", 120, &library);
    let (design_again, _, _) = asic::place_and_repair(
        &mut again,
        &library,
        &lef,
        &tapped(0.5),
        &RepairOptions::default(),
    )
    .unwrap();
    assert!(
        def::write_def(&design_again) == def::write_def(&design),
        "repair is not deterministic"
    );
}

/// The cells of a placed design that drive the nets split off `heavy`
fn buffers_behind_heavy(netlist: &GateNetlist, library: &TechLibrary) -> Vec<String> {
    let view = physical_netlist(netlist, library).expect("the netlist can be placed");
    view.instances
        .iter()
        .filter(|instance| {
            instance
                .connections
                .iter()
                .any(|(pin, net)| pin == "X" && view.nets[*net].starts_with("heavy_buf"))
        })
        .map(|instance| instance.cell.clone())
        .collect()
}

#[test]
fn a_group_is_put_behind_the_buffer_that_reaches_it_soonest() {
    // One buffer more: as strong as the strongest and smaller. While it
    // is as quick, it is the one taken where the strongest would be
    let (mut library, mut lef) = (demo_library(), demo_lef());
    let mut cell = library.get_cell("demo_sc__buf_8").unwrap().clone();
    cell.name = "demo_sc__dly_8".to_string();
    cell.area = Some(5.0);
    let mut shape = lef.macros["demo_sc__buf_1"].clone();
    shape.name = cell.name.clone();
    lef.macros.insert(cell.name.clone(), shape);
    let buffered_with = |library: &TechLibrary| {
        let mut netlist = fan("inv_1", 120, library);
        let (design, _, repaired) = asic::place_and_repair(
            &mut netlist,
            library,
            &lef,
            &tapped(0.5),
            &RepairOptions::default(),
        )
        .expect("the design places");
        assert!(repaired.buffers >= 2, "{repaired:?}");
        assert_eq!(repaired.unrepaired, Vec::<String>::new());
        assert_eq!(asic::check::check(&design, &lef), Vec::<String>::new());
        assert!(still_overloaded(&netlist, library, &design, &lef, 750.0).is_empty());
        let cells = buffers_behind_heavy(&netlist, library);
        assert_eq!(cells.len(), repaired.buffers);
        cells
    };
    let mut as_quick = library.clone();
    as_quick.add_cell(cell.clone());
    let cells = buffered_with(&as_quick);
    assert!(
        cells.iter().any(|i: &String| i == "demo_sc__dly_8"),
        "{cells:?}"
    );
    assert!(
        !cells.iter().any(|i: &String| i == "demo_sc__buf_8"),
        "{cells:?}"
    );

    // A delay cell is such a one: it drives the load within the slew
    // target, small, and late. It is the smallest that will do, and it
    // is not taken: the readers would get their edge a nanosecond later
    for arc in cell.timing.as_mut().unwrap().arcs.values_mut() {
        arc.rise_base_ps += 1000;
        arc.fall_base_ps += 1000;
    }
    library.add_cell(cell);
    let cells = buffered_with(&library);
    assert!(
        !cells.iter().any(|i: &String| i == "demo_sc__dly_8"),
        "{cells:?}"
    );
    assert!(cells.iter().all(|c| c.starts_with("demo_sc__buf_")));
}

#[test]
fn buffers_named_for_clocks_buffer_a_heavy_net_where_nothing_bars_them() {
    use skalp_lir::liberty::import_liberty_with;
    let liberty = parse_liberty(LIBERTY).expect("the fixture library parses");
    let lef = demo_lef();
    // A library with no cells of its own for clock trees: every buffer is
    // named for them
    let named = vec!["demo_sc__buf_*".to_string()];
    let repaired_with = |exclude: &[String]| {
        let library = import_liberty_with(&liberty, exclude, &named, &[])
            .expect("the fixture library imports")
            .0;
        let mut netlist = fan("inv_1", 120, &library);
        let (design, _, repaired) = asic::place_and_repair(
            &mut netlist,
            &library,
            &lef,
            &tapped(0.5),
            &RepairOptions::default(),
        )
        .expect("the design places");
        assert_eq!(asic::check::check(&design, &lef), Vec::<String>::new());
        let cells = buffers_behind_heavy(&netlist, &library);
        let left = still_overloaded(&netlist, &library, &design, &lef, 750.0);
        (repaired, cells, left)
    };
    // The heavy net is buffered with them as with any buffer
    let (repaired, cells, left) = repaired_with(&[]);
    assert!(repaired.buffers >= 2, "{repaired:?}");
    assert_eq!(repaired.unrepaired, Vec::<String>::new());
    assert_eq!(cells.len(), repaired.buffers);
    assert!(cells.iter().all(|c| c.starts_with("demo_sc__buf_")));
    assert!(left.is_empty(), "{left:?}");
    // Where the PDK bars its clock cells from logic they stay with the
    // clocks: the net has no buffer to go behind, and is said to be left
    let (repaired, cells, _) = repaired_with(&named);
    assert_eq!(repaired.buffers, 0, "{repaired:?}");
    assert_eq!(cells, Vec::<String>::new());
    assert_eq!(repaired.unrepaired, ["heavy"]);
}

/// Input `a` through an inverter onto `mid`, through a second onto
/// `heavy`, read by `readers` inverters that each drive an output:
/// placed, with the loads within what the cells drive
fn placed_chain(readers: usize, library: &TechLibrary, lef: &Lef) -> (GateNetlist, asic::Design) {
    let mut netlist = GateNetlist::new("Chain".to_string(), library.name.clone());
    let a = netlist.add_input("a".to_string());
    let mut net = |name: &str| {
        netlist.add_net(skalp_lir::gate_netlist::GateNet::new(
            GateNetId(0),
            name.to_string(),
        ))
    };
    let (mid, heavy) = (net("mid"), net("heavy"));
    comb(&mut netlist, "inv_1", "chain.first".to_string(), &[a], mid);
    comb(
        &mut netlist,
        "inv_1",
        "chain.second".to_string(),
        &[mid],
        heavy,
    );
    for i in 0..readers {
        let y = netlist.add_output(format!("y{i}"));
        comb(&mut netlist, "inv_1", format!("chain.r{i}"), &[heavy], y);
    }
    netlist.rebuild_net_connectivity();
    fit_to_library(&mut netlist, library).expect("the netlist fits the library");
    let (design, _, repaired) = asic::place_and_repair(
        &mut netlist,
        library,
        lef,
        &tapped(0.5),
        &RepairOptions::default(),
    )
    .expect("the design places");
    assert_eq!(
        (repaired.overloaded, repaired.resized, repaired.buffers),
        (0, 0, 0)
    );
    (netlist, design)
}

#[test]
fn a_driver_on_a_failing_path_is_replaced_by_the_cell_the_path_is_soonest_through() {
    use skalp_place_route::asic::repair::speed_round;
    // The fixture's inverters are all as quick as one another. Two
    // more that are quicker the larger they are, as a PDK's are: half
    // and a quarter of the delay for each femtofarad, with two and four
    // times the input
    let (mut library, mut lef) = (demo_library(), demo_lef());
    for (size, share) in [("2", 0.5), ("4", 0.25)] {
        let mut cell = library
            .get_cell(&format!("demo_sc__inv_{size}"))
            .unwrap()
            .clone();
        cell.name = format!("demo_sc__invq_{size}");
        for arc in cell.timing.as_mut().unwrap().arcs.values_mut() {
            arc.rise_slope_ps_per_ff *= share;
            arc.fall_slope_ps_per_ff *= share;
        }
        let mut shape = lef.macros[&format!("demo_sc__inv_{size}")].clone();
        shape.name = cell.name.clone();
        lef.macros.insert(cell.name.clone(), shape);
        library.add_cell(cell);
    }
    // Four inverter inputs and their wire: within what the smallest
    // inverter drives in time, so load repair leaves the net alone
    let (netlist, design) = placed_chain(4, &library, &lef);
    let view = physical_netlist(&netlist, &library).expect("the netlist can be placed");
    // The two inverters after a round of sizing, with these slacks on
    // `mid` and `heavy` and paths sized that are below `below_ps`
    let sized = |mid: Option<f64>, heavy: Option<f64>, below_ps: f64| {
        let slack: Vec<Option<f64>> = design
            .nets
            .iter()
            .map(|net| match net.name.as_str() {
                "mid" => mid,
                "heavy" => heavy,
                _ => None,
            })
            .collect();
        let mut changed = netlist.clone();
        let round = speed_round(
            &mut changed,
            &library,
            &view,
            &design,
            &lef,
            &RepairOptions::default(),
            &slack,
            below_ps,
        )
        .expect("the round runs");
        assert_eq!(round.buffers, 0);
        let cells: Vec<String> = changed.cells[..2]
            .iter()
            .map(|cell| cell.cell_type.trim_start_matches("demo_sc__").to_string())
            .collect();
        assert_eq!(
            round.resized,
            cells.iter().filter(|cell| *cell != "inv_1").count()
        );
        (cells[0].clone(), cells[1].clone())
    };
    let cells = |first: &str, second: &str| (first.to_string(), second.to_string());
    // A net that meets its timing keeps its driver, and so does one
    // that fails by less than the paths this round is for
    assert_eq!(
        sized(Some(100.0), Some(100.0), 0.0),
        cells("inv_1", "inv_1")
    );
    assert_eq!(
        sized(Some(-100.0), Some(-100.0), -200.0),
        cells("inv_1", "inv_1")
    );
    // The driver of a failing net gets the cell quickest into its load:
    // the largest, where what drives it has time to spare
    assert_eq!(sized(None, Some(-100.0), 0.0), cells("inv_1", "invq_4"));
    assert_eq!(sized(Some(-100.0), None, 0.0), cells("invq_4", "inv_1"));
    assert_eq!(
        sized(Some(-100.0), Some(-300.0), -200.0),
        cells("inv_1", "invq_4")
    );
    // Where the net before it fails too, a cell's heavier input costs
    // the same path what it loads the cell before (5 ps for each
    // femtofarad on the first inverter): the largest would gain 3.75 ps
    // for each femtofarad of the net and cost 30, the middle one gains
    // 2.5 and costs 10, which is more on four inverters' inputs
    assert_eq!(
        sized(Some(-100.0), Some(-100.0), 0.0),
        cells("invq_4", "invq_2")
    );
}

#[test]
fn readers_a_failing_net_does_not_wait_for_go_behind_a_buffer() {
    use skalp_place_route::asic::repair::part_round;
    let (library, lef) = (demo_library(), demo_lef());
    // Eight inverter inputs on `heavy`, within what its driver drives
    // in time: load repair leaves the net alone
    let (netlist, design) = placed_chain(8, &library, &lef);
    let view = physical_netlist(&netlist, &library).expect("the netlist can be placed");
    let heavy = design.nets.iter().position(|n| n.name == "heavy").unwrap();
    // A round of buffers with this slack on `heavy`, its readers
    // `r0..` having these picoseconds to spare over it, in this
    // library: the cells added, and the readers left on the net
    let parted = |library: &TechLibrary, lef: &Lef, slack: f64, spare: &[f64], below_ps: f64| {
        let net_slack: Vec<Option<f64>> = (0..design.nets.len())
            .map(|n| (n == heavy).then_some(slack))
            .collect();
        let pin_slack: Vec<Vec<Option<f64>>> = design
            .nets
            .iter()
            .enumerate()
            .map(|(n, net)| {
                net.pins
                    .iter()
                    .map(|pin| match pin {
                        asic::NetPin::Cell { component, .. } if n == heavy => {
                            // The cells are the design's first
                            // components, in the netlist's order
                            let reader = component.checked_sub(2);
                            Some(slack + reader.map_or(0.0, |k| spare[k]))
                        }
                        _ => None,
                    })
                    .collect()
            })
            .collect();
        let mut changed = netlist.clone();
        let round = part_round(
            &mut changed,
            library,
            &view,
            &design,
            lef,
            &RepairOptions::default(),
            &net_slack,
            &pin_slack,
            below_ps,
        )
        .expect("the round runs");
        assert_eq!(round.resized, 0);
        let added: Vec<String> = changed.cells[netlist.cells.len()..]
            .iter()
            .map(|cell| cell.cell_type.trim_start_matches("demo_sc__").to_string())
            .collect();
        assert_eq!(round.buffers, added.len());
        assert_eq!(round.hints.len(), added.len());
        let source = changed.nets.iter().find(|n| n.name == "heavy").unwrap().id;
        let left: Vec<usize> = (0..8)
            .filter(|k| changed.cells[2 + k].inputs == [source])
            .collect();
        (added, left)
    };
    let all: Vec<usize> = (0..8).collect();
    let none = (Vec::<String>::new(), all.clone());
    let waits = [0.0; 8];
    let mut six = [10_000.0; 8];
    (six[2], six[5]) = (0.0, 0.0);
    // A net that meets its timing keeps its readers, and so does one
    // that fails by less than the paths this round is for
    assert_eq!(parted(&library, &lef, 100.0, &six, 0.0), none);
    assert_eq!(parted(&library, &lef, -100.0, &six, -200.0), none);
    // Readers that all wait for the net stay on it: behind a buffer
    // no quicker than the driver they would only be later
    assert_eq!(parted(&library, &lef, -100.0, &waits, 0.0), none);
    // Six with time to spare go behind one buffer, and the two the
    // net waits for stay with the driver
    let (added, left) = parted(&library, &lef, -100.0, &six, 0.0);
    assert_eq!(added.len(), 1, "{added:?}");
    assert!(added[0].starts_with("buf_"), "{added:?}");
    assert_eq!(left, [2, 5]);
    // Less to spare than a buffer takes is none
    let mut little = six;
    little.iter_mut().for_each(|spare| *spare = spare.min(1.0));
    assert_eq!(parted(&library, &lef, -100.0, &little, 0.0), none);
    // One reader behind a buffer loads the driver with the buffer
    // instead: nothing gained
    let mut one = waits;
    one[3] = 10_000.0;
    assert_eq!(parted(&library, &lef, -100.0, &one, 0.0), none);
    // With a buffer much quicker into a load than the driver is, the
    // readers that all wait go behind it together: the driver into
    // the buffer and the buffer into them is sooner
    let (mut quick, mut quick_lef) = (library.clone(), lef.clone());
    let mut cell = quick.get_cell("demo_sc__buf_4").unwrap().clone();
    cell.name = "demo_sc__bufq_4".to_string();
    for arc in cell.timing.as_mut().unwrap().arcs.values_mut() {
        arc.rise_slope_ps_per_ff *= 0.05;
        arc.fall_slope_ps_per_ff *= 0.05;
    }
    let mut shape = quick_lef.macros["demo_sc__buf_4"].clone();
    shape.name = cell.name.clone();
    quick_lef.macros.insert(cell.name.clone(), shape);
    quick.add_cell(cell);
    assert_eq!(
        parted(&quick, &quick_lef, -100.0, &waits, 0.0),
        (vec!["bufq_4".to_string()], vec![])
    );
}

#[test]
fn an_input_port_is_buffered_and_a_clock_is_left_for_its_tree() {
    let library = demo_library();
    let lef = demo_lef();
    // 120 flip-flops read one input and one clock: 240 fF on each
    let mut netlist = GateNetlist::new("Bank".to_string(), library.name.clone());
    let clk = netlist.add_input("clk".to_string());
    netlist.clocks.push(clk);
    netlist.nets[clk.0 as usize].is_clock = true;
    let d = netlist.add_input("d".to_string());
    for i in 0..120 {
        let q = netlist.add_output(format!("q{i}"));
        netlist.add_cell(Cell::new_seq(
            CellId(0),
            "demo_sc__dfxtp_1".to_string(),
            library.name.clone(),
            0.0,
            format!("bank.r{i}"),
            vec![d],
            vec![q],
            clk,
            None,
        ));
    }
    netlist.rebuild_net_connectivity();
    fit_to_library(&mut netlist, &library).expect("the netlist fits the library");

    let (design, _, repaired) = asic::place_and_repair(
        &mut netlist,
        &library,
        &lef,
        &tapped(0.5),
        &RepairOptions::default(),
    )
    .expect("the design places");
    assert_eq!(repaired.overloaded, 1, "{repaired:?}");
    assert!(
        repaired.buffers >= 2 && repaired.resized == 0,
        "{repaired:?}"
    );
    assert_eq!(repaired.unrepaired, Vec::<String>::new());
    assert_eq!(asic::check::check(&design, &lef), Vec::<String>::new());
    assert_placement_is_of(&design, &netlist, &library);

    // All 120 clock pins are still on the port's own net
    let clock = design.nets.iter().find(|n| n.name == "clk").unwrap();
    assert!(clock.is_clock);
    assert_eq!(clock.pins.len(), 121);
    // and no flip-flop reads `d` past more than a buffer
    let data = design.nets.iter().find(|n| n.name == "d").unwrap();
    assert!(data.pins.len() < 121, "{}", data.pins.len());
}

#[test]
fn an_input_port_drives_what_its_driving_cell_can() {
    let library = demo_library();
    let lef = demo_lef();
    // 40 flip-flops read one input: 80 fF and its wire, which the
    // library's strongest buffer drives and its weakest does not
    let bank = || {
        let mut netlist = GateNetlist::new("Bank".to_string(), library.name.clone());
        let clk = netlist.add_input("clk".to_string());
        netlist.clocks.push(clk);
        netlist.nets[clk.0 as usize].is_clock = true;
        let d = netlist.add_input("d".to_string());
        for i in 0..40 {
            let q = netlist.add_output(format!("q{i}"));
            netlist.add_cell(Cell::new_seq(
                CellId(0),
                "demo_sc__dfxtp_1".to_string(),
                library.name.clone(),
                0.0,
                format!("bank.r{i}"),
                vec![d],
                vec![q],
                clk,
                None,
            ));
        }
        netlist.rebuild_net_connectivity();
        fit_to_library(&mut netlist, &library).expect("the netlist fits the library");
        netlist
    };
    let readers = |design: &asic::Design| {
        let data = design.nets.iter().find(|n| n.name == "d").unwrap();
        data.pins.len()
    };

    // Nothing said about the port: it is taken to drive what the
    // strongest buffer does, and its net is left alone
    let mut netlist = bank();
    let (design, _, repaired) = asic::place_and_repair(
        &mut netlist,
        &library,
        &lef,
        &tapped(0.5),
        &RepairOptions::default(),
    )
    .expect("the design places");
    assert_eq!((repaired.overloaded, repaired.buffers), (0, 0));
    assert_eq!(readers(&design), 41);

    // Driven by the weakest buffer, the port's net is over what such a
    // cell drives, and is buffered until it is not
    let options = RepairOptions {
        driving_cell: Some("demo_sc__buf_1".to_string()),
        ..Default::default()
    };
    let mut netlist = bank();
    let (design, _, repaired) =
        asic::place_and_repair(&mut netlist, &library, &lef, &tapped(0.5), &options)
            .expect("the design places");
    assert_eq!(repaired.overloaded, 1, "{repaired:?}");
    assert!(
        repaired.buffers >= 1 && repaired.resized == 0,
        "{repaired:?}"
    );
    assert_eq!(repaired.unrepaired, Vec::<String>::new());
    assert_eq!(asic::check::check(&design, &lef), Vec::<String>::new());
    assert_placement_is_of(&design, &netlist, &library);
    assert!(readers(&design) < 41, "{}", readers(&design));
    // What is left on the port is within the driving cell's limit
    let slew = slew_target_ps(&library, &options).expect("the library has a limit");
    let limit = library
        .get_cell("demo_sc__buf_1")
        .and_then(|cell| cell.drive.as_ref())
        .expect("the buffer says what it drives")
        .load_limit_ff(slew);
    let on_port: f64 = (readers(&design) - 1) as f64 * 2.0;
    assert!(on_port < limit, "{on_port} fF against {limit}");
}

#[test]
fn a_tighter_limit_repairs_a_synthesized_design_and_the_files_agree() {
    let library = demo_library();
    let lef = demo_lef();
    let synthesized = || {
        let hir = parse_and_build_hir(COUNTER).expect("the design parses");
        let mir = MirCompiler::new()
            .compile(&hir)
            .expect("the design compiles");
        let lir = lower_mir_module_to_lir(mir.modules.first().unwrap());
        let mut netlist = synthesize(&lir.lir, &library, SynthPreset::Balanced).netlist;
        fit_to_library(&mut netlist, &library).expect("the netlist fits the library");
        netlist
    };

    // At the library's own target the counter needs nothing
    let mut netlist = synthesized();
    let cells = netlist.cells.len();
    let (_, _, repaired) = asic::place_and_repair(
        &mut netlist,
        &library,
        &lef,
        &tapped(0.6),
        &RepairOptions::default(),
    )
    .expect("the design places");
    assert_eq!(
        (repaired.overloaded, repaired.resized, repaired.buffers),
        (0, 0, 0),
        "{repaired:?}"
    );
    assert_eq!(netlist.cells.len(), cells);

    // At 250 ps the smallest cells drive 7 fF: three inputs and their wire
    let mut netlist = synthesized();
    let options = RepairOptions {
        max_slew_ps: Some(250.0),
        ..Default::default()
    };
    let (design, report, repaired) =
        asic::place_and_repair(&mut netlist, &library, &lef, &tapped(0.6), &options)
            .expect("the design places");
    assert!(repaired.overloaded > 0, "{repaired:?}");
    assert!(repaired.resized + repaired.buffers > 0, "{repaired:?}");
    assert_eq!(repaired.unrepaired, Vec::<String>::new());
    assert_eq!(netlist.cells.len(), cells + repaired.buffers);
    assert_eq!(report.cells, netlist.cells.len());
    assert_eq!(asic::check::check(&design, &lef), Vec::<String>::new());
    assert_placement_is_of(&design, &netlist, &library);
    assert!(still_overloaded(&netlist, &library, &design, &lef, 250.0).is_empty());
    // The clock still reaches every flip-flop directly
    let clock = design.nets.iter().find(|n| n.name == "clk").unwrap();
    assert_eq!(clock.pins.len(), 10);
}

const RULES: &str = include_str!("../fixtures/pdk/demo_sc.rules");

#[test]
fn extraction_rules_weigh_the_wires_among_their_neighbours() {
    use skalp_place_route::asic::{ExtractionRules, Terminals, WireModel};
    let library = demo_library();
    let lef = demo_lef();
    let rules = ExtractionRules::read_text(RULES, "demo_sc.rules").expect("the rules read");

    // The same placement weighed both ways: among neighbours every net's
    // wire is heavier than alone, and as long
    let netlist = fan("inv_1", 10, &library);
    let view = physical_netlist(&netlist, &library).unwrap();
    let (design, _) = asic::place(&view, &lef, &tapped(0.5)).unwrap();
    let terminals = Terminals::of(&design, &lef);
    let alone = WireModel::new(&design, &lef, &terminals, None).unwrap();
    let among = WireModel::new(&design, &lef, &terminals, Some(&rules)).unwrap();
    let mut heavy = (0.0, 0.0);
    for (n, net) in design.nets.iter().enumerate() {
        let points: Vec<(i64, i64)> = terminals.nets[n]
            .iter()
            .map(|t| terminals.position(&design, t))
            .collect();
        let own = among.footprint(&points);
        let (a, b) = (
            alone.estimate(&points, Some(&own)),
            among.estimate(&points, Some(&own)),
        );
        assert_eq!(a.length_um(), b.length_um(), "{}", net.name);
        if a.length_um() > 0.0 {
            assert!(b.capacitance_ff > a.capacitance_ff, "{}", net.name);
        }
        if net.name == "heavy" {
            heavy = (a.capacitance_ff, b.capacitance_ff);
        }
    }
    assert!(heavy.0 > 0.0 && heavy.1 > 1.1 * heavy.0, "{heavy:?}");

    // A limit between what the smallest inverter reaches with the wire
    // alone and among its neighbours (ten inputs of 2 fF and the wire, at
    // 40 ps and 30 ps per femtofarad): only the rules call for a repair
    let slew = |wire: f64| 40.0 + 30.0 * (20.0 + wire);
    let between = Some((slew(heavy.0) + slew(heavy.1)) / 2.0);
    let repair = |rules: Option<ExtractionRules>| {
        let mut netlist = fan("inv_1", 10, &library);
        let options = RepairOptions {
            max_slew_ps: between,
            rules,
            driving_cell: None,
            margin: 0.0,
            ..Default::default()
        };
        let (design, _, repaired) =
            asic::place_and_repair(&mut netlist, &library, &lef, &tapped(0.5), &options)
                .expect("the design places");
        assert_eq!(asic::check::check(&design, &lef), Vec::<String>::new());
        assert_eq!(repaired.unrepaired, Vec::<String>::new());
        (
            repaired.overloaded,
            repaired.resized,
            netlist.cells[0].cell_type.clone(),
        )
    };
    assert_eq!(repair(None), (0, 0, "demo_sc__inv_1".to_string()));
    assert_eq!(repair(Some(rules)), (1, 1, "demo_sc__inv_2".to_string()));
}

// ---------------------------------------------------------------------
// Load repair against measured transitions
// ---------------------------------------------------------------------

use skalp_lir::timing_constraints::{PortConstraint, TimingConstraints};
use skalp_place_route::asic::{Placed, TimingOptions, TimingReport};

/// Input `d`, whose edge takes a nanosecond, through one `driver` cell
/// onto net `b`, read by `readers` flip-flops
fn slow_bank(driver: &str, readers: usize, library: &TechLibrary) -> GateNetlist {
    let mut netlist = GateNetlist::new("Slow".to_string(), library.name.clone());
    let clk = netlist.add_input("clk".to_string());
    netlist.clocks.push(clk);
    netlist.nets[clk.0 as usize].is_clock = true;
    let d = netlist.add_input("d".to_string());
    let b = netlist.add_net(skalp_lir::gate_netlist::GateNet::new(
        GateNetId(0),
        "b".to_string(),
    ));
    comb(&mut netlist, driver, "slow.driver".to_string(), &[d], b);
    for i in 0..readers {
        let q = netlist.add_output(format!("q{i}"));
        netlist.add_cell(Cell::new_seq(
            CellId(0),
            "demo_sc__dfxtp_1".to_string(),
            library.name.clone(),
            0.0,
            format!("slow.r{i}"),
            vec![b],
            vec![q],
            clk,
            None,
        ));
    }
    netlist.rebuild_net_connectivity();
    fit_to_library(&mut netlist, library).expect("the netlist fits the library");
    netlist
}

fn slow_input() -> TimingConstraints {
    let mut constraints = TimingConstraints::uniform(10_000.0);
    constraints.ports.insert(
        "d".to_string(),
        PortConstraint {
            input_transition_ps: Some(1000.0),
            ..Default::default()
        },
    );
    constraints
}

const NO_RULES: TimingOptions = TimingOptions {
    rules: None,
    paths: 1,
    propagated: false,
    hold_short_of_ps: None,
    setup_library: None,
    hold_libraries: &[],
    pads: None,
};

/// The slowest transition on any net of a timed design that is no
/// clock's, with the net's name
fn slowest_net(design: &asic::Design, timing: &TimingReport) -> (String, f64) {
    assert_eq!(timing.net_slew_ps.len(), design.nets.len());
    design
        .nets
        .iter()
        .zip(&timing.net_slew_ps)
        .filter(|(net, _)| !net.is_clock)
        .filter_map(|(net, slew)| Some((net, (*slew)?)))
        // A declared edge is as slow as it is declared
        .filter(|(_, slew)| !slew.stated)
        .map(|(net, slew)| (net.name.clone(), slew.slowest_ps))
        .max_by(|a, b| a.1.total_cmp(&b.1))
        .expect("the design has a net with an edge on it")
}

/// The cells of a netlist that read net `from`, by kind
fn cells_reading(netlist: &GateNetlist, from: &str, kind: &str) -> usize {
    let net = netlist.nets.iter().position(|n| n.name == from).unwrap();
    netlist
        .cells
        .iter()
        .filter(|cell| cell.cell_type == kind)
        .filter(|cell| cell.inputs.iter().any(|input| input.0 as usize == net))
        .count()
}

fn placed_for(
    netlist: &mut GateNetlist,
    library: &TechLibrary,
    lef: &Lef,
    repair: Option<&RepairOptions>,
) -> Placed {
    asic::place_for_timing(
        netlist,
        library,
        lef,
        &tapped(0.5),
        repair,
        &slow_input(),
        &NO_RULES,
        false,
    )
    .expect("the design places")
}

#[test]
fn a_driver_behind_a_slow_edge_is_repaired_by_what_timing_measures() {
    let library = demo_library();
    let lef = demo_lef();
    let options = RepairOptions {
        max_slew_ps: Some(750.0),
        ..Default::default()
    };
    // The weakest buffer and eight flip-flops: 16 fF and a little wire,
    // which the buffer's table gives a transition near 0.6 ns for a
    // sharp edge at its input. Nothing is over its load by that
    let mut netlist = slow_bank("buf_1", 8, &library);
    let placed = placed_for(&mut netlist, &library, &lef, Some(&options));
    let by_load = placed.repair.clone().expect("the loads were looked at");
    assert_eq!(
        (by_load.overloaded, by_load.resized, by_load.buffers),
        (0, 0, 0)
    );
    assert_eq!(netlist.cells.len(), 9);
    // But the edge at the buffer's input takes a nanosecond, and the
    // buffer's output is slower for it than the target
    let before = slowest_net(&placed.design, placed.timing.as_ref().unwrap());
    assert_eq!(before.0, "b");
    assert!(before.1 > 800.0 && before.1 < 900.0, "{before:?}");

    let placed = asic::repair_measured(
        &mut netlist,
        &library,
        &lef,
        placed,
        &options,
        &slow_input(),
        &NO_RULES,
    )
    .expect("the repair runs");
    let measured = placed.measured.clone().expect("the design was measured");
    assert_eq!(measured.slow, 1, "{measured:?}");
    // A stronger buffer does it: no cell is added
    assert_eq!(
        (measured.resized, measured.buffers, measured.rounds),
        (1, 0, 1),
        "{measured:?}"
    );
    assert_eq!(measured.still_slow, Vec::new());
    assert_eq!(netlist.cells.len(), 9);
    assert_eq!(cells_reading(&netlist, "d", "demo_sc__buf_1"), 0);
    // The timing that comes back is of the repaired design, and nothing
    // on it is slower than the target
    let after = slowest_net(&placed.design, placed.timing.as_ref().unwrap());
    assert!(after.1 <= 750.0, "{after:?}");
    assert_eq!(
        asic::check::check(&placed.design, &lef),
        Vec::<String>::new()
    );
    assert_placement_is_of(&placed.design, &netlist, &library);

    // With a sharp edge at the input the same design is left alone
    let mut netlist = slow_bank("buf_1", 8, &library);
    let sharp = TimingConstraints::uniform(10_000.0);
    let placed = asic::place_for_timing(
        &mut netlist,
        &library,
        &lef,
        &tapped(0.5),
        Some(&options),
        &sharp,
        &NO_RULES,
        false,
    )
    .expect("the design places");
    let placed = asic::repair_measured(
        &mut netlist,
        &library,
        &lef,
        placed,
        &options,
        &sharp,
        &NO_RULES,
    )
    .expect("the repair runs");
    let measured = placed.measured.expect("the design was measured");
    assert_eq!((measured.slow, measured.rounds), (0, 0), "{measured:?}");
    assert_eq!(cells_reading(&netlist, "d", "demo_sc__buf_1"), 1);
}

#[test]
fn a_slow_buffer_with_none_stronger_gets_a_copy_beside_it() {
    let library = demo_library();
    let lef = demo_lef();
    let options = RepairOptions {
        max_slew_ps: Some(800.0),
        ..Default::default()
    };
    // The strongest buffer and eighty flip-flops: within its load for a
    // sharp edge at its input, a full nanosecond slow behind this one
    let mut netlist = slow_bank("buf_8", 80, &library);
    let placed = placed_for(&mut netlist, &library, &lef, Some(&options));
    let by_load = placed.repair.clone().expect("the loads were looked at");
    assert_eq!((by_load.overloaded, by_load.buffers), (0, 0));
    let before = slowest_net(&placed.design, placed.timing.as_ref().unwrap());
    assert_eq!(before.0, "b");
    assert!(before.1 > 950.0, "{before:?}");
    // What the path from `d` to a flip-flop takes before
    let arrival = |placed: &Placed| {
        let timing = placed.timing.as_ref().unwrap();
        timing
            .setup
            .ends
            .iter()
            .map(|end| end.arrival_ps)
            .fold(f64::NEG_INFINITY, f64::max)
    };
    let took = arrival(&placed);

    let placed = asic::repair_measured(
        &mut netlist,
        &library,
        &lef,
        placed,
        &options,
        &slow_input(),
        &NO_RULES,
    )
    .expect("the repair runs");
    let measured = placed.measured.clone().expect("the design was measured");
    assert_eq!(measured.slow, 1, "{measured:?}");
    assert!(
        measured.resized == 0 && measured.copies >= 1 && measured.copies == measured.buffers,
        "{measured:?}"
    );
    assert_eq!(measured.still_slow, Vec::new());
    // The copies read `d` as the first does, each drives a net of its
    // own, and every flip-flop still reads one of them: no path has a
    // cell more on it than before
    assert_eq!(
        cells_reading(&netlist, "d", "demo_sc__buf_8"),
        1 + measured.copies
    );
    assert_eq!(netlist.cells.len(), 81 + measured.copies);
    let read: usize = netlist
        .nets
        .iter()
        .filter(|net| net.name == "b" || net.name.starts_with("b_copy"))
        .map(|net| cells_reading(&netlist, &net.name, "demo_sc__dfxtp_1"))
        .sum();
    assert_eq!(read, 80);
    assert_eq!(cells_reading(&netlist, "b", "demo_sc__buf_8"), 0);
    let after = slowest_net(&placed.design, placed.timing.as_ref().unwrap());
    assert!(after.1 <= 800.0, "{after:?}");
    // and the data is there sooner, not later
    assert!(arrival(&placed) < took, "{} after {took}", arrival(&placed));
    assert_eq!(
        asic::check::check(&placed.design, &lef),
        Vec::<String>::new()
    );
    assert_placement_is_of(&placed.design, &netlist, &library);
}

#[test]
fn a_net_slower_on_its_routed_wires_is_repaired_and_routed_again() {
    let library = demo_library();
    let lef = demo_lef();
    let build = || {
        let mut netlist = slow_bank("buf_8", 80, &library);
        let placed = placed_for(&mut netlist, &library, &lef, None);
        (netlist, placed)
    };
    // As placed, and as routed with nothing repaired: the wires as drawn
    // weigh more than the estimate, and `b` is slower on them
    let (mut netlist, mut placed) = build();
    let estimated = slowest_net(&placed.design, placed.timing.as_ref().unwrap());
    let wires = asic::route_and_repair(
        &mut netlist,
        &library,
        &lef,
        &mut placed,
        None,
        None,
        &slow_input(),
        &NO_RULES,
        true,
    )
    .expect("the design routes");
    assert_eq!(wires.repair, None);
    let drawn = slowest_net(&placed.design, wires.timing.as_ref().unwrap());
    assert_eq!((estimated.0.as_str(), drawn.0.as_str()), ("b", "b"));
    assert!(drawn.1 > estimated.1 + 5.0, "{drawn:?} after {estimated:?}");
    assert_eq!(netlist.cells.len(), 81);

    // A target between the two: nothing is slow until the wires are there
    let options = RepairOptions {
        max_slew_ps: Some((estimated.1 + drawn.1) / 2.0),
        ..Default::default()
    };
    let target = options.max_slew_ps.unwrap();
    let (mut netlist, placed) = build();
    let mut placed = asic::repair_measured(
        &mut netlist,
        &library,
        &lef,
        placed,
        &options,
        &slow_input(),
        &NO_RULES,
    )
    .expect("the repair runs");
    assert_eq!(placed.measured.as_ref().map(|m| m.slow), Some(0));
    assert_eq!(netlist.cells.len(), 81);
    let wires = asic::route_and_repair(
        &mut netlist,
        &library,
        &lef,
        &mut placed,
        Some(&options),
        None,
        &slow_input(),
        &NO_RULES,
        true,
    )
    .expect("the design routes");
    let repair = wires
        .repair
        .clone()
        .expect("the routed design was measured");
    assert_eq!(repair.slow, 1, "{repair:?}");
    assert!(repair.rounds >= 1 && repair.copies >= 1, "{repair:?}");
    assert_eq!(repair.still_slow, Vec::new());
    assert_eq!(netlist.cells.len(), 81 + repair.buffers);
    // What comes back is the repaired design with its own wires: every
    // net of it routed and drawn, the timing of those wires, and nothing
    // on them slower than the target
    let wired = wires.wired.as_ref().expect("the wires were drawn");
    assert_eq!(wired.nets.len(), placed.design.nets.len());
    assert_eq!(wired.unrouted, Vec::<usize>::new());
    let timing = wires.timing.as_ref().expect("the design is timed");
    assert!(timing.drawn);
    let after = slowest_net(&placed.design, timing);
    assert!(after.1 <= target, "{after:?} against {target}");
    assert!(placed.design.nets.iter().any(|net| net.name == "b_copy0"));
    assert_eq!(
        asic::check::check(&placed.design, &lef),
        Vec::<String>::new()
    );
    assert_placement_is_of(&placed.design, &netlist, &library);
    // The estimate that comes back is of the same design
    assert_eq!(
        placed.timing.as_ref().unwrap().net_slew_ps.len(),
        placed.design.nets.len()
    );
}

#[test]
fn a_net_measured_slow_has_its_readers_parted_behind_buffers() {
    use skalp_place_route::asic::timing::NetSlew;
    let library = demo_library();
    let lef = demo_lef();
    // A driver that is no buffer or inverter: here a port, with twelve
    // inverters on it
    let port_fan = || {
        let mut netlist = GateNetlist::new("Fan".to_string(), library.name.clone());
        let a = netlist.add_input("a".to_string());
        for i in 0..12 {
            let y = netlist.add_output(format!("y{i}"));
            comb(&mut netlist, "inv_1", format!("fan.r{i}"), &[a], y);
        }
        netlist.rebuild_net_connectivity();
        fit_to_library(&mut netlist, &library).expect("the netlist fits the library");
        netlist
    };
    let options = RepairOptions {
        max_slew_ps: Some(750.0),
        ..Default::default()
    };
    let run = |slowest_ps: Option<f64>, stated: bool| {
        let mut netlist = port_fan();
        let view = physical_netlist(&netlist, &library).expect("the netlist can be placed");
        let (design, _) = asic::place(&view, &lef, &tapped(0.5)).expect("the design places");
        let measured: Vec<Option<NetSlew>> = design
            .nets
            .iter()
            .map(|net| {
                let slowest_ps = slowest_ps.filter(|_| net.name == "a")?;
                Some(NetSlew {
                    driver_ps: if stated { slowest_ps } else { 0.0 },
                    slowest_ps,
                    stated,
                    load_ff: 0.0,
                    pad_most_ff: None,
                })
            })
            .collect();
        let round = repair_round(
            &mut netlist,
            &library,
            &view,
            &design,
            &lef,
            &options,
            slowest_ps.map(|_| measured.as_slice()),
        )
        .expect("the round runs");
        (round, netlist)
    };

    // By its load the port's net is fine, and measured within the target
    // it is as fine
    for measured in [None, Some(700.0)] {
        let (round, netlist) = run(measured, false);
        assert_eq!(round.overloaded, Vec::<String>::new(), "{measured:?}");
        assert!(!round.changed());
        assert_eq!(netlist.cells.len(), 12);
    }
    // Measured slower than the target, its readers are parted behind
    // buffers that read the port: nothing can be copied beside a port
    let (round, netlist) = run(Some(900.0), false);
    assert_eq!(round.overloaded, ["a"]);
    assert!(round.buffers >= 2 && round.copies == 0, "{round:?}");
    assert_eq!(netlist.cells.len(), 12 + round.buffers);
    let buffers = netlist
        .cells
        .iter()
        .filter(|cell| cell.cell_type.starts_with("demo_sc__buf_"))
        .count();
    assert_eq!(buffers, round.buffers);
    let behind: usize = netlist
        .nets
        .iter()
        .filter(|net| net.name.starts_with("a_buf"))
        .map(|net| cells_reading(&netlist, &net.name, "demo_sc__inv_1"))
        .sum();
    assert_eq!(behind + cells_reading(&netlist, "a", "demo_sc__inv_1"), 12);
    assert!(behind >= 6, "{behind}");
    // An edge the port declares that slow is not the net's doing
    let (round, _) = run(Some(900.0), true);
    assert!(!round.changed(), "{round:?}");
}
