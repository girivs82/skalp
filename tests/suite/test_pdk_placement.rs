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
