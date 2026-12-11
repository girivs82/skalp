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
        slew_ps,
        &RepairOptions::default(),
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
