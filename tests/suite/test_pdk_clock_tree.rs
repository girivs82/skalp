//! Clock trees on a placed netlist
//!
//! A design with enough flip-flops for a tree of several levels is placed
//! on the cells of `tests/fixtures/pdk/demo_sc.lib`, with two of the
//! fixture's buffers kept for clocks. The tests check what a tree
//! promises: every flip-flop behind the same buffers, the buffers placed
//! legally, and timing that follows the clock through them.

use skalp_frontend::parse_and_build_hir;
use skalp_lir::gate_netlist::{GateNetId, GateNetlist};
use skalp_lir::liberty::{import_liberty_with, parse_liberty};
use skalp_lir::pdk_netlist::fit_to_library;
use skalp_lir::tech_library::CellFunction;
use skalp_lir::timing_constraints::TimingConstraints;
use skalp_lir::{lower_mir_module_to_lir, synthesize, SynthPreset, TechLibrary};
use skalp_mir::MirCompiler;
use skalp_place_route::asic::timing::TimingOptions;
use skalp_place_route::asic::wires::ExtractionRules;
use skalp_place_route::asic::{self, FloorplanOptions, Lef, Placed};

pub(crate) const LIBERTY: &str = include_str!("../fixtures/pdk/demo_sc.lib");
pub(crate) const LEF: &str = include_str!("../fixtures/pdk/demo_sc.lef");
const RULES: &str = include_str!("../fixtures/pdk/demo_sc.rules");

/// The buffers kept for clock trees
const CLOCK_BUFFERS: [&str; 2] = ["demo_sc__buf_4", "demo_sc__buf_8"];

/// The fixture library with `CLOCK_BUFFERS` as its clock buffers
fn library() -> TechLibrary {
    let liberty = parse_liberty(LIBERTY).expect("the fixture library parses");
    let clock_buffers: Vec<String> = CLOCK_BUFFERS.iter().map(|s| s.to_string()).collect();
    import_liberty_with(&liberty, &[], &clock_buffers, &[])
        .expect("the fixture library imports")
        .0
}

fn lef() -> Lef {
    let mut lef = Lef::default();
    lef.read_text(LEF, "demo_sc.lef")
        .expect("the fixture reads");
    lef.finish().expect("the fixture is complete")
}

/// Ninety-six flip-flops on one clock: three registers in a row
const PIPELINE: &str = r#"
entity Pipeline<'clk: 100MHz> {
    in clk: clock<'clk>
    in a: bit[32]
    in b: bit[32]
    out q: bit[32]
}

impl Pipeline {
    signal s0: bit[32] = 0
    signal s1: bit[32] = 0
    signal s2: bit[32] = 0

    on(clk.rise) {
        s0 = a ^ b
        s1 = s0 & a
        s2 = s1 | s0
    }
    q = s2
}
"#;

/// A design placed, with its clock tree built to `clock_slew_ps`
pub(crate) struct Built {
    pub(crate) library: TechLibrary,
    pub(crate) lef: Lef,
    pub(crate) netlist: GateNetlist,
    pub(crate) placed: Placed,
    pub(crate) constraints: TimingConstraints,
    pub(crate) rules: ExtractionRules,
}

fn build(clock_slew_ps: Option<f64>) -> Built {
    build_of(PIPELINE, clock_slew_ps)
}

fn build_of(source: &str, clock_slew_ps: Option<f64>) -> Built {
    build_on(library(), lef(), source, clock_slew_ps)
}

/// `source` placed on a library's cells, with its clock trees
pub(crate) fn build_on(
    library: TechLibrary,
    lef: Lef,
    source: &str,
    clock_slew_ps: Option<f64>,
) -> Built {
    let rules = ExtractionRules::read_text(RULES, "demo_sc.rules").expect("the rules read");
    let hir = parse_and_build_hir(source).expect("the design parses");
    let mir = MirCompiler::new()
        .compile(&hir)
        .expect("the design compiles");
    let module = mir.modules.first().expect("the design has a module");
    let constraints = TimingConstraints::from_module(module, None);
    let lir = lower_mir_module_to_lir(module).lir;
    let mut netlist = synthesize(&lir, &library, SynthPreset::Balanced).netlist;
    fit_to_library(&mut netlist, &library).expect("the netlist fits the library");
    let options = TimingOptions {
        rules: Some(&rules),
        paths: usize::MAX,
        propagated: false,
        hold_short_of_ps: None,
    };
    let repair = asic::RepairOptions {
        rules: Some(rules.clone()),
        ..Default::default()
    };
    let floorplan = FloorplanOptions {
        utilization: 0.5,
        tap: Some(("demo_sc__tap_1".to_string(), 13.0)),
        ..Default::default()
    };
    let placed = asic::place_for_timing(
        &mut netlist,
        &library,
        &lef,
        &floorplan,
        Some(&repair),
        &constraints,
        &options,
        true,
    )
    .expect("the design places");
    assert!(placed.clock_trees.is_none());
    let placed = asic::build_clock_trees(
        &mut netlist,
        &library,
        &lef,
        placed,
        &repair,
        clock_slew_ps,
        &constraints,
        &options,
    )
    .expect("the clock trees are built");
    Built {
        library,
        lef,
        netlist,
        placed,
        constraints,
        rules,
    }
}

/// The cells between a flip-flop's clock pin and the clock's source, from
/// the flip-flop up
fn buffers_above(netlist: &GateNetlist, mut net: GateNetId) -> Vec<String> {
    let mut cells = Vec::new();
    while let Some(driver) = netlist.nets[net.0 as usize].driver {
        let cell = &netlist.cells[driver.0 as usize];
        cells.push(cell.cell_type.clone());
        net = cell.inputs[0];
    }
    cells
}

/// A clock slew limit under which the tree has more than one level: the
/// tightest of these at which the library's buffers still do
fn tight() -> Built {
    [400.0, 300.0, 200.0, 150.0, 100.0]
        .into_iter()
        .map(|slew_ps| build(Some(slew_ps)))
        .find(|built| {
            let trees = &built.placed.clock_trees.as_ref().unwrap().trees;
            trees.len() == 1 && trees[0].levels.len() >= 2 && !trees[0].overloaded
        })
        .expect("a slew limit that takes a tree of two levels")
}

#[test]
fn clock_buffers_are_read_from_the_library_for_clocks_alone() {
    let liberty = parse_liberty(LIBERTY).unwrap();
    let exclude = vec!["demo_sc__buf_*".to_string()];
    let clock_buffers = vec![
        "demo_sc__buf_4".to_string(),
        "demo_sc__buf_8".to_string(),
        "demo_sc__inv_1".to_string(),
    ];
    let (library, report) = import_liberty_with(&liberty, &exclude, &clock_buffers, &[]).unwrap();
    // Named for clocks: read although the exclusion names them, and no
    // cell for logic
    for name in CLOCK_BUFFERS {
        let cell = library.get_cell(name).unwrap_or_else(|| panic!("{name}"));
        assert_eq!(cell.function, CellFunction::ClkBuf);
        assert!(cell.tables.is_some() && cell.drive.is_some());
    }
    assert!(library
        .find_cells_by_function(&CellFunction::Buf)
        .is_empty());
    assert!(library.get_cell("demo_sc__buf_1").is_none());
    // An inverter is no clock buffer, and the report says so
    let reason = |cell: &str| {
        report
            .skipped
            .iter()
            .find(|(name, _)| name == cell)
            .map(|(_, reason)| reason.clone())
            .unwrap_or_default()
    };
    assert!(reason("demo_sc__inv_1").contains("no buffer"));
    assert!(reason("demo_sc__buf_1").contains("excluded"));
    assert!(library.get_cell("demo_sc__inv_1").is_none());
}

/// How far the buffer a clock's port drives is from the middle of the pins
/// that buffer drives, in rows' heights: its name, across and up
fn off_its_middle(built: &Built) -> Vec<(String, f64, f64)> {
    let design = &built.placed.design;
    let row = design.rows[0].height as f64;
    let cells_of = |net: &asic::Net| -> Vec<(usize, String)> {
        net.pins
            .iter()
            .filter_map(|pin| match pin {
                asic::NetPin::Cell { component, pin } => Some((*component, pin.clone())),
                asic::NetPin::Port(_) => None,
            })
            .collect()
    };
    let mut off = Vec::new();
    for from_port in design.nets.iter().filter(|net| {
        net.is_clock
            && net
                .pins
                .iter()
                .any(|pin| matches!(pin, asic::NetPin::Port(_)))
    }) {
        for (buffer, _) in cells_of(from_port) {
            let buffer = &design.components[buffer];
            assert!(CLOCK_BUFFERS.contains(&buffer.cell.as_str()));
            let driven: Vec<&asic::Component> = design
                .nets
                .iter()
                .map(cells_of)
                .find(|cells| {
                    cells
                        .iter()
                        .any(|(c, pin)| design.components[*c].name == buffer.name && pin == "X")
                })
                .expect("the buffer drives a net")
                .into_iter()
                .map(|(c, _)| &design.components[c])
                .filter(|c| c.name != buffer.name)
                .collect();
            let middle = |of: &dyn Fn(&asic::Component) -> i64| {
                driven.iter().map(|c| of(c)).sum::<i64>() as f64 / driven.len() as f64
            };
            let x = |c: &asic::Component| c.x + c.width / 2;
            let y = |c: &asic::Component| c.y + c.height / 2;
            off.push((
                buffer.name.clone(),
                (x(buffer) as f64 - middle(&x)).abs() / row,
                (y(buffer) as f64 - middle(&y)).abs() / row,
            ));
        }
    }
    off
}

#[test]
fn the_buffer_a_clock_port_drives_stays_in_the_middle_of_its_pins() {
    // A tree is built for buffers at the middles of their groups. Placing
    // them moves each to a legal place nearby, and the wires of the rest
    // are then made shorter by moving cells. The buffer the port drives
    // would go with them all the way to the port, at the edge of the die:
    // the box around the net it drives is the same wherever in it the
    // buffer is, and the net from the port has no other pin
    for built in [build(None), tight()] {
        let off = off_its_middle(&built);
        assert_eq!(off.len(), 1);
        for (name, across, up) in &off {
            assert!(
                *across <= 2.0 && *up <= 2.0,
                "{name} is {across:.1} rows' heights across and {up:.1} up from the middle of its pins"
            );
        }
    }
}

#[test]
fn every_flip_flop_is_behind_the_same_buffers() {
    let built = tight();
    let report = built.placed.clock_trees.as_ref().unwrap();
    let tree = &report.trees[0];
    assert_eq!(tree.sinks, 96);

    // From each flip-flop up to the port: the cells of the tree's levels,
    // in order, and nothing else
    let levels: Vec<String> = tree.levels.iter().map(|(cell, _)| cell.clone()).collect();
    let mut flip_flops = 0;
    for cell in &built.netlist.cells {
        let Some(clock) = cell.clock else {
            continue;
        };
        flip_flops += 1;
        assert_eq!(
            buffers_above(&built.netlist, clock),
            levels,
            "{}",
            cell.path
        );
    }
    assert_eq!(flip_flops, 96);
    // The levels narrow towards the source, which drives one buffer
    let counts: Vec<usize> = tree.levels.iter().map(|(_, count)| *count).collect();
    assert!(
        counts.windows(2).all(|pair| pair[0] > pair[1]),
        "{counts:?}"
    );
    assert_eq!(counts.last(), Some(&1));
    // As many buffers in the netlist as the report counts, all of them
    // clock buffers
    let in_netlist: Vec<&str> = built
        .netlist
        .cells
        .iter()
        .filter(|cell| cell.function == Some(CellFunction::ClkBuf))
        .map(|cell| cell.cell_type.as_str())
        .collect();
    assert_eq!(in_netlist.len(), tree.buffers());
    assert!(in_netlist.iter().all(|cell| CLOCK_BUFFERS.contains(cell)));
    // Groups of a level hold the same number of pins to within one
    let mut driven: std::collections::HashMap<GateNetId, usize> = Default::default();
    for cell in &built.netlist.cells {
        if let Some(clock) = cell.clock {
            *driven.entry(clock).or_default() += 1;
        }
    }
    let (least, most) = driven.values().fold((usize::MAX, 0), |(least, most), &n| {
        (least.min(n), most.max(n))
    });
    assert!(most - least <= 1, "{least} to {most} flip-flops a buffer");
    assert_eq!(driven.len(), counts[0]);
}

#[test]
fn the_tree_is_placed_legally_and_its_nets_are_clock_nets() {
    let built = tight();
    assert_eq!(
        asic::check::check(&built.placed.design, &built.lef),
        Vec::<String>::new()
    );
    let tree = &built.placed.clock_trees.as_ref().unwrap().trees[0];
    // Every buffer has a place in the design, and every net of the tree
    // is marked as a clock's
    let buffers = built
        .placed
        .design
        .components
        .iter()
        .filter(|c| CLOCK_BUFFERS.contains(&c.cell.as_str()))
        .count();
    assert_eq!(buffers, tree.buffers());
    let clock_nets = built
        .placed
        .design
        .nets
        .iter()
        .filter(|net| net.is_clock)
        .count();
    assert_eq!(clock_nets, tree.buffers() + 1);
    assert_eq!(
        built.placed.placement.hpwl_um,
        built.placed.design.hpwl(&built.lef) as f64 / built.placed.design.dbu as f64
    );
    // The same library has no ordinary buffer left that is a clock's
    assert!(built
        .library
        .find_cells_by_function(&CellFunction::Buf)
        .iter()
        .all(|cell| !CLOCK_BUFFERS.contains(&cell.name.as_str())));
}

#[test]
fn timing_follows_the_clock_through_its_tree() {
    let built = tight();
    let report = built.placed.clock_trees.as_ref().unwrap();
    let ideal = report.ideal.as_ref().expect("timed before the tree");
    let timing = built.placed.timing.as_ref().expect("timed with the tree");
    assert!(!ideal.propagated && timing.propagated);
    assert_eq!(ideal.clocks[0].latency_ps, None);

    // The edge takes the tree's delay to reach the flip-flops, and
    // reaches them nearly together
    let (least, most) = timing.clocks[0].latency_ps.expect("the clock is followed");
    assert_eq!(timing.clocks[0].registers, 96);
    assert!(least > 50.0, "{least}");
    assert!(
        most >= least && most - least < 0.25 * least,
        "{least} to {most}"
    );
    assert!(timing.text().contains("skew"));

    let end = |report: &asic::TimingReport, pin: &str| {
        report
            .setup
            .ends
            .iter()
            .find(|end| end.pin == pin)
            .unwrap_or_else(|| panic!("no end {pin}"))
            .clone()
    };
    // Between flip-flops both ends move with the clock: data leaves
    // later by the tree's delay, and is read later by as much, give or
    // take the skew and what the clock's slower edge costs the cells
    let between = timing
        .setup
        .ends
        .iter()
        .find(|end| end.pin.ends_with("/D") && end.path[0].pin.ends_with("/CLK"))
        .expect("a path between flip-flops");
    let before = end(ideal, &between.pin);
    // The path starts with the clock's edge at the launching flip-flop
    let starts = between.path[0].arrival_ps;
    assert!(starts >= least && starts <= most, "{starts}");
    assert_eq!(before.path[0].arrival_ps, 0.0);
    let left_later = between.path[1].arrival_ps - before.path[1].arrival_ps;
    assert!(
        left_later >= least && left_later < most + 200.0,
        "{left_later} against {least} to {most}"
    );
    let read_later = between.required_ps - before.required_ps;
    assert!(
        read_later > least - 200.0 && read_later <= most,
        "{read_later} against {least} to {most}"
    );
    // A port is timed against the clock at its source: data from an
    // input arrives when it did, and is read later, so it gains the
    // tree's delay; an output is required when it was, and leaves later
    let from_port = timing
        .setup
        .ends
        .iter()
        .find(|end| end.pin.ends_with("/D") && !end.path[0].pin.contains('/'))
        .expect("a path from an input");
    let before = end(ideal, &from_port.pin);
    assert_eq!(from_port.path[0].arrival_ps, before.path[0].arrival_ps);
    assert!(from_port.slack_ps > before.slack_ps + least - 200.0);
    let to_port = timing
        .setup
        .ends
        .iter()
        .find(|end| !end.pin.contains('/'))
        .expect("a path to an output");
    let before = end(ideal, &to_port.pin);
    assert_eq!(to_port.required_ps, before.required_ps);
    assert!(to_port.slack_ps < before.slack_ps - least + 1.0);
}

#[test]
fn a_looser_limit_takes_a_shallower_tree() {
    // From a limit one buffer meets for all ninety-six flip-flops, down
    // to one that takes three levels: the tree never gets smaller as the
    // limit tightens, and ends up deeper
    let limits = [2000.0, 400.0, 150.0];
    let built: Vec<Built> = limits
        .into_iter()
        .map(|slew_ps| build(Some(slew_ps)))
        .collect();
    let tree = |built: &Built| built.placed.clock_trees.as_ref().unwrap().trees[0].clone();
    let trees: Vec<_> = built.iter().map(tree).collect();
    assert_eq!(trees[0].levels.len(), 1);
    assert_eq!(trees[0].buffers(), 1);
    for pair in trees.windows(2) {
        assert!(pair[0].levels.len() <= pair[1].levels.len());
        assert!(pair[0].buffers() < pair[1].buffers());
    }
    assert!(trees[0].levels.len() < trees[2].levels.len());
    for ((built, tree), limit) in built.iter().zip(&trees).zip(limits) {
        // Either way the port drives one buffer, and no buffer is asked
        // for more than the limit allows
        assert_eq!(tree.levels.last().map(|(_, count)| *count), Some(1));
        assert!(!tree.overloaded);
        // The limit is the one the report names, and the clock reaches
        // every flip-flop within it
        let report = built.placed.clock_trees.as_ref().unwrap();
        let timing = built.placed.timing.as_ref().unwrap();
        assert!(timing.propagated);
        assert_eq!(timing.clocks[0].registers, 96);
        assert_eq!(report.max_slew_ps, limit);
        // ... measured on the tree as placed, at the flip-flop the
        // edge is slowest at: not sharp, and no slower than asked
        let slowest = timing.clocks[0].slew_ps.expect("the edge is followed");
        assert!(
            slowest > 0.0 && slowest <= limit,
            "{slowest} against {limit}"
        );
        assert!(timing.text().contains("its transition there at most"));
    }
    // Without a limit of its own a clock takes the one data nets are
    // repaired to
    let default = build(None);
    let report = default.placed.clock_trees.as_ref().unwrap();
    assert_eq!(
        report.max_slew_ps,
        default
            .library
            .max_transition_ps
            .expect("the fixture has a limit")
            / 2.0
    );
}

pub(crate) const SHIFT: &str = r#"
entity Shift<'clk: 400MHz> {
    in clk: clock<'clk>
    in a: bit[64]
    out q: bit[64]
}

impl Shift {
    signal s0: bit[64] = 0
    signal s1: bit[64] = 0
    signal s2: bit[64] = 0
    signal s3: bit[64] = 0

    on(clk.rise) {
        s0 = a
        s1 = s0
        s2 = s1
        s3 = s2
    }
    q = s3
}
"#;

#[test]
fn trees_are_built_tighter_only_when_a_check_fails_with_them() {
    // A shift register at 400 MHz under a loose limit. The lightest tree
    // brings the clock so late that the outputs miss their time and the
    // inputs change before the edge they are meant for has read them:
    // the tree is built again to half its transition until that is over
    let built = build_of(SHIFT, Some(2000.0));
    let report = built.placed.clock_trees.as_ref().unwrap();
    let timing = built.placed.timing.as_ref().unwrap();
    let before = report.tightened.expect("the first tree fails its timing");
    assert!(before.rounds >= 1 && before.kept >= 1 && before.kept <= before.rounds);
    assert!(before.setup_ps < 0.0 && before.hold_ps < 0.0, "{before:?}");
    let (setup, hold) = (
        timing.setup.worst_ps.unwrap(),
        timing.hold.worst_ps.unwrap(),
    );
    assert!(setup >= 0.0 && hold >= 0.0, "{setup} {hold}");
    // The tree kept is the deeper one, sharper than the limit asks, and
    // it is the one in the netlist and the placement
    let tree = &report.trees[0];
    assert!(
        tree.levels.len() >= 2 && !tree.overloaded,
        "{:?}",
        tree.levels
    );
    assert!(timing.clocks[0].slew_ps.unwrap() < 1000.0);
    let in_netlist = built
        .netlist
        .cells
        .iter()
        .filter(|cell| cell.function == Some(CellFunction::ClkBuf))
        .count();
    assert_eq!(in_netlist, tree.buffers());
    assert_eq!(
        asic::check::check(&built.placed.design, &built.lef),
        Vec::<String>::new()
    );
    assert_eq!(report.max_slew_ps, 2000.0);

    // The pipeline at 100 MHz meets its timing with its first tree, and
    // keeps it
    let met = build(Some(2000.0));
    let report = met.placed.clock_trees.as_ref().unwrap();
    assert_eq!(report.tightened, None);
    assert_eq!(report.trees[0].buffers(), 1);
}
