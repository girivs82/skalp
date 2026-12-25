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
use skalp_lir::pdk_netlist::{fit_to_library, instance_name};
use skalp_lir::tech_library::{ArcSense, CellFunction};
use skalp_lir::timing_constraints::TimingConstraints;
use skalp_lir::{lower_mir_module_to_lir, synthesize, SynthPreset, TechLibrary};
use skalp_mir::MirCompiler;
use skalp_place_route::asic::timing::TimingOptions;
use skalp_place_route::asic::wires::ExtractionRules;
use skalp_place_route::asic::{self, FloorplanOptions, Lef, Placed};

pub(crate) const LIBERTY: &str = include_str!("../fixtures/pdk/demo_sc.lib");
pub(crate) const LEF: &str = include_str!("../fixtures/pdk/demo_sc.lef");
pub(crate) const RULES: &str = include_str!("../fixtures/pdk/demo_sc.rules");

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
    let floorplan = FloorplanOptions {
        utilization: 0.5,
        tap: Some(("demo_sc__tap_1".to_string(), 13.0)),
        ..Default::default()
    };
    build_in(library, lef, source, clock_slew_ps, floorplan)
}

/// `source` placed in a floorplan on a library's cells, with its clock
/// trees
pub(crate) fn build_in(
    library: TechLibrary,
    lef: Lef,
    source: &str,
    clock_slew_ps: Option<f64>,
    floorplan: FloorplanOptions,
) -> Built {
    build_with(library, lef, RULES, source, clock_slew_ps, floorplan)
}

/// The same with extraction rules of the caller's: those of a LEF with
/// more layers than `demo_sc.lef` has
pub(crate) fn build_with(
    library: TechLibrary,
    lef: Lef,
    rules: &str,
    source: &str,
    clock_slew_ps: Option<f64>,
    floorplan: FloorplanOptions,
) -> Built {
    build_repaired(
        library,
        lef,
        rules,
        source,
        clock_slew_ps,
        floorplan,
        asic::RepairOptions::default(),
    )
}

/// The same with load repair as the caller has it (the extraction
/// rules are set here)
pub(crate) fn build_repaired(
    library: TechLibrary,
    lef: Lef,
    rules: &str,
    source: &str,
    clock_slew_ps: Option<f64>,
    floorplan: FloorplanOptions,
    repair: asic::RepairOptions,
) -> Built {
    let rules = ExtractionRules::read_text(rules, "demo_sc.rules").expect("the rules read");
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
        ..Default::default()
    };
    let repair = asic::RepairOptions {
        rules: Some(rules.clone()),
        ..repair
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
        // and, barred from logic by the exclusion, no buffer for a
        // heavy net either
        assert!(!cell.buffers_loads, "{name}");
    }
    assert!(library
        .find_cells_by_function(&CellFunction::Buf)
        .is_empty());
    // Named for clocks and barred by nothing (a library with no cells of
    // its own for clock trees): still no cell for logic, and a buffer for
    // a heavy net. The buffers not named stay what they were
    let (free, _) = import_liberty_with(&liberty, &[], &clock_buffers, &[]).unwrap();
    for name in CLOCK_BUFFERS {
        let cell = free.get_cell(name).unwrap_or_else(|| panic!("{name}"));
        assert_eq!(cell.function, CellFunction::ClkBuf);
        assert!(cell.buffers_loads, "{name}");
    }
    let plain = free.get_cell("demo_sc__buf_1").expect("an ordinary buffer");
    assert_eq!(plain.function, CellFunction::Buf);
    assert!(!plain.buffers_loads);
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
        // The tree was built to that limit by the edge timing follows:
        // what its lowest level was built to bring to the flip-flops
        // is what timing then finds there, to a few parts in a hundred
        // (the buffers land beside where they were meant and stay
        // there, and each level was built on the transition the level
        // above brings it)
        assert!(
            tree.built_to_ps > 0.0 && tree.built_to_ps <= limit,
            "built to {} against {limit}",
            tree.built_to_ps
        );
        assert!(
            (slowest - tree.built_to_ps).abs() <= 0.04 * slowest,
            "{slowest} against {} built to",
            tree.built_to_ps
        );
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

#[test]
fn a_tighter_tree_its_source_cannot_drive_is_not_taken() {
    // The shift register at 1 GHz: no tree brings the clock evenly
    // enough for the inputs of the first flip-flops, and each tree
    // built for it is built again to half its transition. Where no
    // buffer drives more than two of the level below within that, the
    // tree is a buffer for every other flip-flop with levels of them
    // above, and still not one the port drives with one pin. Such a
    // tree is not taken, whatever its checks say: the one before it
    // stands, and the early data is left to hold repair
    let built = build_of(&SHIFT.replace("400MHz", "1000MHz"), Some(2000.0));
    let report = built.placed.clock_trees.as_ref().unwrap();
    let timing = built.placed.timing.as_ref().unwrap();
    let tightened = report.tightened.expect("the first tree fails its timing");
    assert!(
        tightened.kept >= 1 && tightened.kept < tightened.rounds,
        "{tightened:?}"
    );
    let tree = &report.trees[0];
    assert!(!tree.overloaded, "{:?}", tree.levels);
    assert_eq!(tree.levels.last().map(|(_, count)| *count), Some(1));
    assert!(tree.buffers() < tree.sinks / 4, "{:?}", tree.levels);
    assert!(timing.hold.worst_ps.unwrap() < 0.0);
    let in_netlist = built
        .netlist
        .cells
        .iter()
        .filter(|cell| cell.function == Some(CellFunction::ClkBuf))
        .count();
    assert_eq!(in_netlist, tree.buffers());
}

#[test]
fn a_buffer_below_the_top_sits_on_the_side_of_its_pins_that_faces_the_buffer_above() {
    // A level is built with each buffer in the middle of what it
    // drives. The buffers below the top are then moved toward the
    // buffer above as far as they still drive their pins within the
    // limit, and stay there when the wires of the rest are made
    // shorter: none is farther from the buffer above than the middle
    // of its pins is, and some are nearer
    let built = [150.0, 100.0]
        .into_iter()
        .map(|slew_ps| build(Some(slew_ps)))
        .find(|built| {
            let trees = &built.placed.clock_trees.as_ref().unwrap().trees;
            trees.len() == 1 && trees[0].levels.len() >= 3 && !trees[0].overloaded
        })
        .expect("a slew limit that takes a tree of three levels");
    let design = &built.placed.design;
    let row = design.rows[0].height as f64;
    let centre = |c: &asic::Component| {
        (
            (c.x + c.width / 2) as f64 / row,
            (c.y + c.height / 2) as f64 / row,
        )
    };
    let cells_of = |net: &asic::Net| -> Vec<(usize, String)> {
        net.pins
            .iter()
            .filter_map(|pin| match pin {
                asic::NetPin::Cell { component, pin } => Some((*component, pin.clone())),
                asic::NetPin::Port(_) => None,
            })
            .collect()
    };
    let is_buffer = |c: usize| CLOCK_BUFFERS.contains(&design.components[c].cell.as_str());
    let (mut below_the_top, mut nearer) = (0, 0);
    for net in design.nets.iter().filter(|net| net.is_clock) {
        let cells = cells_of(net);
        // A net one tree buffer drives and others read
        let Some(&(above, _)) = cells.iter().find(|(c, pin)| is_buffer(*c) && pin == "X") else {
            continue;
        };
        let above = centre(&design.components[above]);
        for (buffer, _) in cells.iter().filter(|(c, pin)| is_buffer(*c) && pin == "A") {
            let driven: Vec<(f64, f64)> = design
                .nets
                .iter()
                .map(cells_of)
                .find(|cells| cells.iter().any(|(c, pin)| c == buffer && pin == "X"))
                .expect("the buffer drives a net")
                .into_iter()
                .filter(|(c, _)| c != buffer)
                .map(|(c, _)| centre(&design.components[c]))
                .collect();
            let n = driven.len() as f64;
            let middle = (
                driven.iter().map(|at| at.0).sum::<f64>() / n,
                driven.iter().map(|at| at.1).sum::<f64>() / n,
            );
            let apart = |a: (f64, f64), b: (f64, f64)| (a.0 - b.0).abs() + (a.1 - b.1).abs();
            let at = centre(&design.components[*buffer]);
            // (a legal place is up to a row or two beside the planned one)
            assert!(
                apart(at, above) <= apart(middle, above) + 2.0,
                "{} is {:.1} rows' heights from the buffer above, the middle of its pins {:.1}",
                design.components[*buffer].name,
                apart(at, above),
                apart(middle, above)
            );
            below_the_top += 1;
            if apart(at, above) < apart(middle, above) - 2.0 {
                nearer += 1;
            }
        }
    }
    assert!(below_the_top >= 4, "{below_the_top}");
    assert!(nearer >= 1, "{nearer} of {below_the_top}");
}

/// The slowest transition on a net of the clock trees, with the net
fn slowest_clock_net(design: &asic::Design, timing: &asic::TimingReport) -> (String, f64) {
    design
        .nets
        .iter()
        .zip(&timing.net_slew_ps)
        .filter(|(net, _)| net.is_clock)
        .filter_map(|(net, slew)| Some((net.name.clone(), (*slew)?.slowest_ps)))
        .fold((String::new(), 0.0), |slowest, net| {
            if net.1 > slowest.1 {
                net
            } else {
                slowest
            }
        })
}

/// A design with its trees routed, the wires drawn, and the trees mended
/// on them to `aim_ps` (not at all without one): the netlist and the
/// placement as they are then, and the wires
fn on_wires(built: &Built, aim_ps: Option<f64>) -> (GateNetlist, Placed, asic::Wires) {
    let options = TimingOptions {
        rules: Some(&built.rules),
        paths: usize::MAX,
        propagated: false,
        hold_short_of_ps: None,
        ..Default::default()
    };
    let limit_ps = built.placed.clock_trees.as_ref().unwrap().max_slew_ps;
    let repair = aim_ps.map(|aim_ps| asic::RepairOptions {
        rules: Some(built.rules.clone()),
        margin: 1.0 - aim_ps / limit_ps,
        ..Default::default()
    });
    let (mut netlist, mut placed) = (built.netlist.clone(), built.placed.clone());
    let wires = asic::route_and_repair(
        &mut netlist,
        &built.library,
        &built.lef,
        &mut placed,
        repair.as_ref(),
        None,
        &built.constraints,
        &options,
        true,
    )
    .expect("the design routes");
    (netlist, placed, wires)
}

/// What every mended tree must still be: each flip-flop behind the cells
/// of the report's levels, the clock's port on one buffer, every net of
/// the tree a clock net with wires, the placement legal, and no cell
/// that was there before moved
fn assert_a_sound_tree(built: &Built, netlist: &GateNetlist, placed: &Placed, wires: &asic::Wires) {
    let tree = &placed.clock_trees.as_ref().unwrap().trees[0];
    let levels: Vec<String> = tree.levels.iter().map(|(cell, _)| cell.clone()).collect();
    let mut flip_flops = 0;
    for cell in &netlist.cells {
        let Some(clock) = cell.clock else {
            continue;
        };
        flip_flops += 1;
        assert_eq!(buffers_above(netlist, clock), levels, "{}", cell.path);
    }
    assert_eq!(flip_flops, tree.sinks);
    let buffers: Vec<&skalp_lir::gate_netlist::Cell> = netlist
        .cells
        .iter()
        .filter(|cell| cell.function == Some(CellFunction::ClkBuf))
        .collect();
    assert_eq!(buffers.len(), tree.buffers(), "{:?}", tree.levels);
    // As many buffers of each cell as the report says
    for (cell, _) in &tree.levels {
        let reported: usize = tree
            .levels
            .iter()
            .filter(|(other, _)| other == cell)
            .map(|(_, count)| count)
            .sum();
        let there = buffers.iter().filter(|b| b.cell_type == *cell).count();
        assert_eq!(there, reported, "{cell}: {:?}", tree.levels);
    }
    let port = netlist
        .nets
        .iter()
        .find(|net| net.name == tree.net)
        .expect("the clock's own net");
    assert_eq!(
        netlist
            .cells
            .iter()
            .filter(|cell| cell.inputs.contains(&port.id) || cell.clock == Some(port.id))
            .count(),
        1
    );
    for cell in &buffers {
        let name = &netlist.nets[cell.outputs[0].0 as usize].name;
        let net = placed
            .design
            .nets
            .iter()
            .find(|net| net.name == *name)
            .unwrap_or_else(|| panic!("{name} is in the design"));
        assert!(net.is_clock, "{name}");
    }
    let wired = wires.wired.as_ref().expect("the wires were drawn");
    assert_eq!(wired.nets.len(), placed.design.nets.len());
    assert_eq!(wired.unrouted, Vec::<usize>::new());
    assert_eq!(
        asic::check::check(&placed.design, &built.lef),
        Vec::<String>::new()
    );
    let now = placed.design.component_index();
    for before in &built.placed.design.components {
        let after = &placed.design.components[now[before.name.as_str()]];
        if after.cell == before.cell {
            assert_eq!(
                (after.x, after.y, after.orient),
                (before.x, before.y, before.orient),
                "{}",
                before.name
            );
        }
    }
}

#[test]
fn a_tree_slower_on_its_wires_than_built_to_gets_a_stronger_buffer() {
    // One buffer for a pipeline of seventy-two flip-flops, the smaller
    // of the two: its net is slower on the wires as drawn than on those
    // the tree was built on
    let built = build_of(&PIPELINE.replace("bit[32]", "bit[24]"), Some(2000.0));
    let tree = built.placed.clock_trees.as_ref().unwrap().trees[0].clone();
    assert_eq!(tree.sinks, 72);
    assert_eq!(tree.levels, [("demo_sc__buf_4".to_string(), 1)]);
    let estimated = slowest_clock_net(&built.placed.design, built.placed.timing.as_ref().unwrap());
    let (_, placed, wires) = on_wires(&built, None);
    assert_eq!(wires.clocks, None);
    let drawn = slowest_clock_net(&placed.design, wires.timing.as_ref().unwrap());
    assert_eq!(
        (estimated.0.as_str(), drawn.0.as_str()),
        ("clk_tree0", "clk_tree0")
    );
    assert!(drawn.1 > estimated.1, "{drawn:?} after {estimated:?}");

    // Mended to no less than it has there, the tree is left as it is
    let (netlist, placed, wires) = on_wires(&built, Some(drawn.1 + 1.0));
    let mended = wires.clocks.clone().expect("the trees were measured");
    assert_eq!(
        (mended.slow, mended.rounds, mended.resized, mended.copies),
        (0, 0, 0, 0)
    );
    assert_eq!(mended.still_slow, Vec::new());
    assert_eq!(netlist.cells.len(), built.netlist.cells.len());
    assert_eq!(placed.clock_trees.as_ref().unwrap().trees[0], tree);

    // To a little less, the buffer is changed for the stronger one where
    // it stands, the two nets on it are routed again, and the clock is
    // within the aim on the new wires
    let aim = (estimated.1 + drawn.1) / 2.0;
    let (netlist, placed, wires) = on_wires(&built, Some(aim));
    let mended = wires.clocks.clone().expect("the trees were measured");
    assert_eq!(
        (
            mended.slow,
            mended.rounds,
            mended.resized,
            mended.copies,
            mended.added
        ),
        (1, 1, 1, 0, 0),
        "{mended:?}"
    );
    assert!((mended.repaired_to_ps - aim).abs() < 1e-6 && mended.max_slew_ps == 2000.0);
    assert_eq!(mended.still_slow, Vec::new());
    assert_eq!(netlist.cells.len(), built.netlist.cells.len());
    let after = &placed.clock_trees.as_ref().unwrap().trees[0];
    assert_eq!(after.levels, [("demo_sc__buf_8".to_string(), 1)]);
    let timing = wires.timing.as_ref().expect("the design is timed");
    assert!(timing.drawn && timing.propagated);
    let now = slowest_clock_net(&placed.design, timing);
    assert!(now.1 <= aim, "{now:?} against {aim}");
    assert_eq!(wires.passes.len(), 2);
    assert_eq!(
        wires.passes[1].kept,
        wires.passes[1].nets - 2,
        "{:?}",
        wires.passes
    );
    assert_a_sound_tree(&built, &netlist, &placed, &wires);
    // The estimate that comes back is of the same design
    assert_eq!(
        placed.timing.as_ref().unwrap().net_slew_ps.len(),
        placed.design.nets.len()
    );
}

#[test]
fn a_tree_with_no_stronger_buffer_is_split_once_more_where_it_is_slow() {
    // Eight of the strongest buffer under one more: no cell is stronger
    // (at 300 ps four under a weaker one are just within the limit)
    let built = build(Some(250.0));
    let tree = built.placed.clock_trees.as_ref().unwrap().trees[0].clone();
    let strongest = "demo_sc__buf_8".to_string();
    assert_eq!(
        tree.levels,
        [(strongest.clone(), 8), (strongest.clone(), 1)]
    );
    let (_, placed, wires) = on_wires(&built, None);
    let drawn = slowest_clock_net(&placed.design, wires.timing.as_ref().unwrap());

    // Slower by a hundredth than it may be, on one of the eight nets or
    // more: each of the eight buffers gets a copy that takes half of its
    // flip-flops. The buffer over them would be too slow with sixteen to
    // drive and is split the same way in the same round, and since it is
    // the clock's first, it and its copy get one buffer over them: the
    // port drives one pin as before
    let aim = 0.99 * drawn.1;
    let (netlist, placed, wires) = on_wires(&built, Some(aim));
    let mended = wires.clocks.clone().expect("the trees were measured");
    assert!(mended.slow >= 1 && mended.slow <= 8, "{mended:?}");
    assert_eq!(
        (mended.rounds, mended.resized, mended.copies, mended.added),
        (1, 0, 9, 1),
        "{mended:?}"
    );
    assert_eq!(mended.still_slow, Vec::new());
    assert_eq!(netlist.cells.len(), built.netlist.cells.len() + 10);
    let after = &placed.clock_trees.as_ref().unwrap().trees[0];
    assert_eq!(after.levels.len(), 3);
    assert_eq!(after.levels[0], (strongest.clone(), 16));
    assert_eq!(after.levels[1], (strongest, 2));
    assert_eq!(after.levels[2].1, 1);
    let now = slowest_clock_net(&placed.design, wires.timing.as_ref().unwrap());
    assert!(now.1 <= aim, "{now:?} against {aim}");
    assert_a_sound_tree(&built, &netlist, &placed, &wires);
    // Sixteen groups of six flip-flops, eight buffers under each of two
    let mut driven: std::collections::HashMap<GateNetId, usize> = Default::default();
    for cell in &netlist.cells {
        if let Some(clock) = cell.clock {
            *driven.entry(clock).or_default() += 1;
        }
        if cell.function == Some(CellFunction::ClkBuf) {
            *driven.entry(cell.inputs[0]).or_default() += 1;
        }
    }
    let mut counts: Vec<usize> = driven.into_values().collect();
    counts.sort_unstable();
    let mut wanted = vec![1, 2, 8, 8];
    wanted.resize(20, 6);
    wanted.sort_unstable();
    assert_eq!(counts, wanted);
}

/// The fixture library with a range of capacitance on every flip-flop's
/// clock pin and on the input of the clock buffers, as IHP's library
/// gives its pins: a clock's edge is then at a pin of its tree later
/// with the most than with the least
///
/// The fixture does not say which way its buffers pass an edge on. With
/// `unate` they say it, as the PDKs' libraries do.
///
/// Without `ranged` only the second is done: every pin has its one
/// capacitance.
fn library_with_clock_pins_of_a_range(ranged: bool, unate: bool) -> TechLibrary {
    const RANGE: &str =
        " rise_capacitance_range (0.0010, 0.0024); fall_capacitance_range (0.0010, 0.0024); }";
    const CLOCK_PIN: &str =
        r#"pin ("CLK") { direction : "input"; capacitance : 0.002; clock : "true"; }"#;
    const INPUT: &str = r#"pin ("A") { direction : "input"; capacitance : 0.002; }"#;
    let with_range = |pin: &str| {
        if ranged {
            format!("{}{RANGE}", pin.strip_suffix(" }").unwrap())
        } else {
            pin.to_string()
        }
    };
    let mut said = LIBERTY.replace(CLOCK_PIN, &with_range(CLOCK_PIN));
    assert_eq!(said != LIBERTY, ranged);
    for buffer in CLOCK_BUFFERS {
        let cell = said
            .find(&format!("cell (\"{buffer}\")"))
            .expect("the buffer is in the library");
        let pin = cell + said[cell..].find(INPUT).expect("the buffer's input");
        said.replace_range(pin..pin + INPUT.len(), &with_range(INPUT));
        if unate {
            const ARC: &str = "related_pin : \"A\";";
            let arc = cell + said[cell..].find(ARC).expect("the buffer's delay");
            said.insert_str(arc + ARC.len(), " timing_sense : \"positive_unate\";");
        }
    }
    let clock_buffers: Vec<String> = CLOCK_BUFFERS.iter().map(|s| s.to_string()).collect();
    let library = import_liberty_with(
        &parse_liberty(&said).expect("the library parses"),
        &[],
        &clock_buffers,
        &[],
    )
    .expect("the library imports")
    .0;
    for buffer in CLOCK_BUFFERS {
        let tables = library.get_cell(buffer).unwrap().tables.as_ref().unwrap();
        assert_eq!(
            tables.pin_capacitance_range_ff.get("A"),
            ranged.then_some(&[(1.0, 2.4); 2])
        );
        let sense = if unate {
            ArcSense::Same
        } else {
            ArcSense::Either
        };
        assert!(tables.delays.iter().all(|arc| arc.sense == sense));
    }
    library
}

// The edge that launches data and the edge that reads it come the same
// way through the clock's tree as far as the last buffer above both
// flip-flops. Whatever makes the latest edge later than the earliest on
// that part is one and the same for both, so a check that sets the
// latest of one against the earliest of the other counts a difference
// there that cannot be. OpenSTA takes it out (its `Crpr.cc`): against
// it, hold slack on IHP's FIFO was 14.5 ps too strict, all of it this.
#[test]
fn a_check_leaves_out_how_far_apart_the_clock_can_be_on_the_way_both_edges_share() {
    for unate in [true, false] {
        shared_clock_is_left_out(unate);
    }

    // Where a clock's edge is at each pin at one moment only, there is
    // nothing to take out
    let plain = build_on(
        library_with_clock_pins_of_a_range(false, true),
        lef(),
        PIPELINE,
        Some(200.0),
    );
    let timing = plain.placed.timing.as_ref().unwrap();
    assert!(timing.propagated && timing.clocks[0].latency_ps.unwrap().0 > 50.0);
    for end in timing.setup.ends.iter().chain(&timing.hold.ends) {
        assert_eq!(end.shared_clock_ps, 0.0, "{}", end.pin);
    }
    assert!(!timing.text().contains("taken out"));
}

fn shared_clock_is_left_out(unate: bool) {
    let built = [400.0, 300.0, 200.0, 150.0, 100.0]
        .into_iter()
        .map(|slew_ps| {
            build_on(
                library_with_clock_pins_of_a_range(true, unate),
                lef(),
                PIPELINE,
                Some(slew_ps),
            )
        })
        .find(|built| {
            let trees = &built.placed.clock_trees.as_ref().unwrap().trees;
            trees.len() == 1 && trees[0].levels.len() >= 2 && !trees[0].overloaded
        })
        .expect("a slew limit that takes a tree of two levels");
    let timing = built.placed.timing.as_ref().expect("timed with the tree");
    assert!(timing.propagated);

    // Where each flip-flop hangs on the tree
    let hangs_on: std::collections::HashMap<String, GateNetId> = built
        .netlist
        .cells
        .iter()
        .filter_map(|cell| Some((instance_name(cell), cell.clock?)))
        .collect();
    assert_eq!(hangs_on.len(), 96);
    let instance = |pin: &str| pin.split('/').next().unwrap().to_string();

    // How far apart the clock's edge can be at each clock pin: the
    // latest launches the data of a setup check, the earliest that of a
    // hold check
    let starts = |ends: &[asic::timing::Endpoint]| -> std::collections::HashMap<String, f64> {
        ends.iter()
            .filter(|end| end.path[0].pin.ends_with("/CLK"))
            .map(|end| (instance(&end.path[0].pin), end.path[0].arrival_ps))
            .collect()
    };
    let (latest, earliest) = (starts(&timing.setup.ends), starts(&timing.hold.ends));
    // (known of a flip-flop that starts the worst path of an end of
    // each kind)
    let apart = |flip_flop: &str| Some(latest.get(flip_flop)? - earliest.get(flip_flop)?);
    let mut known = 0;
    for flip_flop in latest.keys() {
        if let Some(apart) = apart(flip_flop) {
            assert!(apart > 0.5, "{flip_flop}: {apart}");
            known += 1;
        }
    }
    assert!(known > 8, "{known}");

    for ends in [&timing.setup.ends, &timing.hold.ends] {
        let between: Vec<(String, String, f64)> = ends
            .iter()
            .filter(|end| end.pin.ends_with("/D") && end.path[0].pin.ends_with("/CLK"))
            .map(|end| {
                (
                    instance(&end.path[0].pin),
                    instance(&end.pin),
                    end.shared_clock_ps,
                )
            })
            .collect();
        // Behind the same last buffer the two share everything up to
        // that buffer's output: one figure for all on it, and nearly all
        // of how far apart the clock is at their own pins (the rest is
        // the wire from the buffer to each)
        let mut of_buffer: std::collections::HashMap<GateNetId, f64> = Default::default();
        let mut measured = 0;
        for (launch, capture, shared) in &between {
            if hangs_on[launch] != hangs_on[capture] {
                continue;
            }
            let known = *of_buffer.entry(hangs_on[launch]).or_insert(*shared);
            assert!((known - shared).abs() < 1e-6, "{known} and {shared}");
            assert!(*shared > 0.0, "{launch} to {capture}");
            for at_pin in [apart(launch), apart(capture)].into_iter().flatten() {
                measured += 1;
                assert!(
                    *shared > 0.8 * at_pin && *shared <= at_pin + 1e-6,
                    "{launch} to {capture}: {shared} of {at_pin}"
                );
            }
        }
        assert!(!of_buffer.is_empty(), "no path behind one buffer");
        assert!(measured > 0, "no path behind one buffer with a known pin");
        // Behind different last buffers they part further up, where the
        // clock is less far apart than below either buffer
        let mut apart_earlier = 0;
        for (launch, capture, shared) in &between {
            if hangs_on[launch] == hangs_on[capture] {
                continue;
            }
            apart_earlier += 1;
            assert!(*shared > 0.0, "{launch} to {capture}");
            for buffer in [hangs_on[launch], hangs_on[capture]] {
                if let Some(below) = of_buffer.get(&buffer) {
                    assert!(shared < below, "{launch} to {capture}: {shared}, {below}");
                }
            }
        }
        assert!(apart_earlier > 0, "no path between two buffers");
        // A port is timed against the clock at its source: nothing shared
        for end in ends.iter() {
            if !end.pin.contains('/') || !end.path[0].pin.contains('/') {
                assert_eq!(end.shared_clock_ps, 0.0, "{}", end.pin);
            }
        }
    }
    // The check is that much easier, and says so
    for (ends, eases) in [(&timing.setup.ends, 1.0), (&timing.hold.ends, -1.0)] {
        for end in ends.iter() {
            let slack = eases * (end.required_ps - end.arrival_ps);
            assert!((slack - end.slack_ps).abs() < 1e-6);
        }
    }
    assert!(timing.text().contains("of the clock's spread taken out"));
}

/// Thirty-two flip-flops that read their own output and another's, and
/// thirty-two that read only another's
const OWN: &str = r#"
entity Own<'clk: 100MHz> {
    in clk: clock<'clk>
    in a: bit[32]
    out q: bit[32]
}

impl Own {
    signal s: bit[32] = 0
    signal acc: bit[32] = 0
    signal t: bit[32] = 0

    on(clk.rise) {
        s = a
        acc = acc ^ s
        t = s
    }
    q = acc ^ t
}
"#;

// A flip-flop that reads its own data is clocked for both by one and
// the same pin: launch and reading share the clock's whole way, the
// wire from the last buffer to the pin too, where data of another
// flip-flop behind the same buffer shares it only as far as the buffer.
// Taken as far as the buffer for both, the checks of such ends on IHP's
// FIFO were up to 3.3 ps stricter than OpenSTA's.
#[test]
fn a_flip_flop_that_reads_its_own_data_shares_its_clock_down_to_its_pin() {
    let built = build_on(
        library_with_clock_pins_of_a_range(true, true),
        lef(),
        OWN,
        Some(200.0),
    );
    let trees = &built.placed.clock_trees.as_ref().unwrap().trees;
    assert!(trees.len() == 1 && !trees[0].overloaded);
    let timing = built.placed.timing.as_ref().expect("timed with the tree");
    let hangs_on: std::collections::HashMap<String, GateNetId> = built
        .netlist
        .cells
        .iter()
        .filter_map(|cell| Some((instance_name(cell), cell.clock?)))
        .collect();
    assert_eq!(hangs_on.len(), 96);
    let instance = |pin: &str| pin.split('/').next().unwrap().to_string();
    let starts = |ends: &[asic::timing::Endpoint]| -> std::collections::HashMap<String, f64> {
        ends.iter()
            .filter(|end| end.path[0].pin.ends_with("/CLK"))
            .map(|end| (instance(&end.path[0].pin), end.path[0].arrival_ps))
            .collect()
    };
    let (latest, earliest) = (starts(&timing.setup.ends), starts(&timing.hold.ends));

    // Over the checks of both kinds: the ends whose flip-flop's clock is
    // known late and early (it starts a worst path of each kind), and
    // those with another's data behind the same buffer to compare with
    let (mut at_pin, mut beside) = (0, 0);
    for ends in [&timing.setup.ends, &timing.hold.ends] {
        let between = |own: bool| -> Vec<(String, f64)> {
            ends.iter()
                .filter(|end| end.pin.ends_with("/D") && end.path[0].pin.ends_with("/CLK"))
                .filter(|end| (instance(&end.path[0].pin) == instance(&end.pin)) == own)
                .map(|end| (instance(&end.pin), end.shared_clock_ps))
                .collect()
        };
        // What data of another flip-flop behind the same buffer shares
        let of_buffer: std::collections::HashMap<GateNetId, f64> = ends
            .iter()
            .filter(|end| end.pin.ends_with("/D") && end.path[0].pin.ends_with("/CLK"))
            .filter(|end| {
                let (launch, capture) = (instance(&end.path[0].pin), instance(&end.pin));
                launch != capture && hangs_on[&launch] == hangs_on[&capture]
            })
            .map(|end| (hangs_on[&instance(&end.pin)], end.shared_clock_ps))
            .collect();
        let own = between(true);
        assert!(!own.is_empty(), "no end whose worst data is its own");
        for (flip_flop, shared) in &own {
            // All of how far apart the clock is at its pin
            if let (Some(late), Some(early)) = (latest.get(flip_flop), earliest.get(flip_flop)) {
                at_pin += 1;
                assert!(
                    (shared - (late - early)).abs() < 1e-6,
                    "{flip_flop}: {shared} of {}",
                    late - early
                );
            }
            // which is more than as far as the buffer
            if let Some(as_far_as_buffer) = of_buffer.get(&hangs_on[flip_flop]) {
                beside += 1;
                assert!(shared > as_far_as_buffer, "{flip_flop}: {shared}");
            }
        }
    }
    assert!(at_pin > 0 && beside > 0, "{at_pin}, {beside}");
}

#[test]
fn tighter_trees_the_rows_have_no_room_for_leave_the_trees_that_fit() {
    // The shift register at 400 MHz again, whose first tree fails its
    // checks and is built again tighter, with more buffers each time,
    // in rows filled further and further. Where the buffers of a
    // tighter tree find no room, the trees there was room for stand:
    // that is said, and it is no reason to stop the build
    let library = library();
    let lef = lef();
    let rules = ExtractionRules::read_text(RULES, "demo_sc.rules").expect("the rules read");
    let hir = parse_and_build_hir(SHIFT).expect("the design parses");
    let mir = MirCompiler::new()
        .compile(&hir)
        .expect("the design compiles");
    let module = mir.modules.first().expect("the design has a module");
    let constraints = TimingConstraints::from_module(module, None);
    let lir = lower_mir_module_to_lir(module).lir;
    let mut mapped = synthesize(&lir, &library, SynthPreset::Balanced).netlist;
    fit_to_library(&mut mapped, &library).expect("the netlist fits the library");
    let options = TimingOptions {
        rules: Some(&rules),
        paths: usize::MAX,
        propagated: false,
        hold_short_of_ps: None,
        ..Default::default()
    };
    let repair = asic::RepairOptions {
        rules: Some(rules.clone()),
        ..Default::default()
    };
    let (mut full, mut tightened) = (0, 0);
    for percent in 66..=82 {
        let floorplan = FloorplanOptions {
            utilization: percent as f64 / 100.0,
            tap: Some(("demo_sc__tap_1".to_string(), 13.0)),
            ..Default::default()
        };
        let mut netlist = mapped.clone();
        // Rows too full for the design itself are another matter
        let Ok(placed) = asic::place_for_timing(
            &mut netlist,
            &library,
            &lef,
            &floorplan,
            Some(&repair),
            &constraints,
            &options,
            true,
        ) else {
            continue;
        };
        let built = asic::build_clock_trees(
            &mut netlist,
            &library,
            &lef,
            placed,
            &repair,
            Some(2000.0),
            &constraints,
            &options,
        );
        let placed = match built {
            Ok(placed) => placed,
            // (the first trees fit wherever this design does)
            Err(error) => panic!("at {percent}%: {error}"),
        };
        let report = placed.clock_trees.as_ref().unwrap();
        // The trees kept are the ones in the netlist and the placement
        let in_netlist = netlist
            .cells
            .iter()
            .filter(|cell| cell.function == Some(CellFunction::ClkBuf))
            .count();
        assert_eq!(in_netlist, report.trees[0].buffers());
        assert_eq!(
            asic::check::check(&placed.design, &lef),
            Vec::<String>::new()
        );
        if report.no_room {
            full += 1;
            // Tighter trees were being built when the room ran out
            assert!(report.tightened.is_some_and(|before| before.rounds >= 1));
        }
        tightened += usize::from(report.tightened.is_some());
    }
    assert!(tightened > 0 && full > 0, "{tightened} {full}");
}
