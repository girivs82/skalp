//! Hold repair on a placed netlist
//!
//! A shift register at 1 GHz is placed on the cells of
//! `tests/fixtures/pdk/demo_sc.lib` with a loose clock limit: even the
//! tightest tree the flow settles on brings the clock to the first
//! flip-flops after their inputs have changed again. The tests check
//! what hold repair promises: the early data delayed until its checks are
//! met, no setup check failed for it, the new cells placed legally, and
//! delay cells used where the library is read with some.

use super::test_pdk_clock_tree::{build_on, Built, LEF, LIBERTY, SHIFT};
use skalp_lir::liberty::{import_liberty_with, parse_liberty};
use skalp_lir::tech_library::CellFunction;
use skalp_lir::TechLibrary;
use skalp_place_route::asic::timing::TimingOptions;
use skalp_place_route::asic::{self, HoldOptions, Lef, Placed};
use std::collections::HashMap;

/// The buffers kept for clock trees
const CLOCK_BUFFERS: [&str; 2] = ["demo_sc__buf_4", "demo_sc__buf_8"];

/// A cell made to be slow: a PDK's delay cell
const DELAY_CELL: &str = "demo_sc__dly_1";

const DELAY_LIBERTY: &str = r#"
    cell ("demo_sc__dly_1") {
        area : 5.00;
        pin ("A") { direction : "input"; capacitance : 0.002; }
        pin ("X") {
            direction : "output";
            function : "A";
            max_capacitance : 0.050;
            timing () {
                related_pin : "A";
                cell_rise ("del_1_3_3") {
                    index_1("0.01, 0.1, 1.0");
                    index_2("0.001, 0.011, 0.021");
                    values("0.33, 0.37, 0.41", "0.35, 0.40, 0.45", "0.5, 0.6, 0.7");
                }
                cell_fall ("del_1_3_3") {
                    index_1("0.01, 0.1, 1.0");
                    index_2("0.001, 0.011, 0.021");
                    values("0.33, 0.36, 0.39", "0.34, 0.37, 0.40", "0.5, 0.6, 0.7");
                }
                rise_transition ("del_1_3_3") {
                    index_1("0.01, 0.1, 1.0");
                    index_2("0.001, 0.011, 0.021");
                    values("0.060, 0.360, 0.660", "0.070, 0.370, 0.670", "0.270, 0.570, 0.870");
                }
                fall_transition ("del_1_3_3") {
                    index_1("0.01, 0.1, 1.0");
                    index_2("0.001, 0.011, 0.021");
                    values("0.050, 0.350, 0.650", "0.060, 0.360, 0.660", "0.260, 0.560, 0.860");
                }
            }
        }
    }
"#;

const DELAY_LEF: &str = r#"
MACRO demo_sc__dly_1
  CLASS CORE ;
  FOREIGN demo_sc__dly_1 ;
  ORIGIN 0.000 0.000 ;
  SIZE 1.840 BY 2.720 ;
  SYMMETRY X Y R90 ;
  SITE demo_core ;
  PIN A
    DIRECTION INPUT ;
    USE SIGNAL ;
    PORT
      LAYER li1 ;
        RECT 0.145 0.650 0.315 1.330 ;
    END
  END A
  PIN X
    DIRECTION OUTPUT ;
    USE SIGNAL ;
    PORT
      LAYER li1 ;
        RECT 1.065 0.990 1.235 1.670 ;
    END
  END X
  PIN VGND
    DIRECTION INOUT ;
    USE GROUND ;
    SHAPE ABUTMENT ;
    PORT
      LAYER met1 ;
        RECT 0.000 -0.240 1.840 0.240 ;
    END
  END VGND
  PIN VPWR
    DIRECTION INOUT ;
    USE POWER ;
    SHAPE ABUTMENT ;
    PORT
      LAYER met1 ;
        RECT 0.000 2.480 1.840 2.960 ;
    END
  END VPWR
END demo_sc__dly_1
"#;

/// The fixture library, with the delay cell in it when `with_delay_cell`:
/// then read as PDK flows have it, on a list of cells not to build logic
/// from and named as a cell to add delay with
fn library(with_delay_cell: bool) -> TechLibrary {
    library_at(with_delay_cell, 1.0)
}

/// [`library`] as it would be at another corner: every delay and
/// transition time `times` as long, but for the clock buffers, so that
/// the clocks reach the flip-flops as far apart as they did while the
/// data between them takes another time
fn library_at(with_delay_cell: bool, times: f64) -> TechLibrary {
    let text = if with_delay_cell {
        let end = LIBERTY.rfind('}').expect("the library group closes");
        format!("{}{}{}", &LIBERTY[..end], DELAY_LIBERTY, &LIBERTY[end..])
    } else {
        LIBERTY.to_string()
    };
    let mut liberty = parse_liberty(&text).expect("the library parses");
    if times != 1.0 {
        liberty.args = vec![format!("demo_sc_x{times}")];
        for cell in &mut liberty.groups {
            if !CLOCK_BUFFERS.contains(&cell.name()) {
                super::test_pdk_timing::scale_tables(cell, times);
            }
        }
    }
    let clock_buffers: Vec<String> = CLOCK_BUFFERS.iter().map(|s| s.to_string()).collect();
    let delay: Vec<String> = if with_delay_cell {
        vec![DELAY_CELL.to_string()]
    } else {
        Vec::new()
    };
    // The buffers named for clock trees stay with the clocks, as they do in
    // a PDK that bars its clock cells from logic
    let barred: Vec<String> = delay.iter().chain(&clock_buffers).cloned().collect();
    import_liberty_with(&liberty, &barred, &clock_buffers, &delay)
        .expect("the library imports")
        .0
}

fn lef(with_delay_cell: bool) -> Lef {
    let text = if with_delay_cell {
        LEF.replace("END LIBRARY", &format!("{DELAY_LEF}\nEND LIBRARY"))
    } else {
        LEF.to_string()
    };
    let mut lef = Lef::default();
    lef.read_text(&text, "demo_sc.lef")
        .expect("the fixture reads");
    lef.finish().expect("the fixture is complete")
}

/// The shift register at 1 GHz, placed, with the clock tree the flow
/// keeps under a limit of 2 ns: the design before hold repair
fn early(with_delay_cell: bool) -> Built {
    build_on(
        library(with_delay_cell),
        lef(with_delay_cell),
        &SHIFT
            .replace("400MHz", "1000MHz")
            .replace("bit[64]", "bit[48]"),
        Some(2000.0),
    )
}

/// `built` with its early data delayed to `margin_ps`
fn repaired(built: &mut Built, margin_ps: f64) -> Placed {
    let options = TimingOptions {
        rules: Some(&built.rules),
        paths: 3,
        propagated: false,
        hold_short_of_ps: None,
        ..Default::default()
    };
    asic::repair_hold(
        &mut built.netlist,
        &built.library,
        &built.lef,
        built.placed.clone(),
        &HoldOptions {
            margin_ps,
            max_slew_ps: None,
        },
        &built.constraints,
        &options,
    )
    .expect("hold is repaired")
}

/// The cells hold repair added: those that drive a net it named
fn added(built: &Built) -> Vec<&skalp_lir::gate_netlist::Cell> {
    built
        .netlist
        .cells
        .iter()
        .filter(|cell| {
            cell.outputs
                .first()
                .is_some_and(|net| built.netlist.nets[net.0 as usize].name.contains("_hold"))
        })
        .collect()
}

#[test]
fn early_data_is_delayed_until_its_hold_checks_are_met() {
    let mut built = early(false);
    let before = built.placed.timing.clone().expect("the design is timed");
    assert!(before.propagated);
    assert!(
        before.hold.worst_ps.unwrap() < 0.0 && before.hold.violations > 0,
        "the design fails hold before repair: {:?}",
        before.hold.worst_ps
    );
    assert!(before.setup.worst_ps.unwrap() >= 0.0);
    let cells_before = built.netlist.cells.len();
    let clock_nets_before: Vec<String> = built
        .placed
        .design
        .nets
        .iter()
        .filter(|net| net.is_clock)
        .map(|net| net.name.clone())
        .collect();

    let placed = repaired(&mut built, 0.0);
    let report = placed.hold.as_ref().expect("hold repair reports");
    let after = placed.timing.as_ref().expect("the design is timed");

    // What was short is met, and no setup check paid for it
    assert_eq!(report.short, before.hold.violations);
    assert_eq!(report.worst_before_ps, before.hold.worst_ps);
    assert!(after.propagated);
    assert_eq!(after.hold.violations, 0, "{:?}", after.hold.worst_ps);
    assert!(after.hold.worst_ps.unwrap() >= 0.0);
    assert_eq!(after.setup.violations, 0, "{:?}", after.setup.worst_ps);
    assert!(report.unrepaired.is_empty() && report.held_by_setup == 0);
    assert!(after.hold_short.is_empty());

    // The cells counted are in the netlist: buffers, each driving a net
    // named for it, and nothing else changed
    assert!(report.rounds >= 1 && report.added() > 0);
    let new = added(&built);
    assert_eq!(new.len(), report.added());
    assert_eq!(built.netlist.cells.len(), cells_before + report.added());
    for cell in &new {
        assert_eq!(cell.function, Some(CellFunction::Buf));
        assert!(
            report.cells.iter().any(|(kind, _)| *kind == cell.cell_type),
            "{}",
            cell.cell_type
        );
        assert!(!CLOCK_BUFFERS.contains(&cell.cell_type.as_str()));
    }

    // They are placed legally, and the clocks are as they were: the same
    // nets, with no delay cell on any
    assert_eq!(
        asic::check::check(&placed.design, &built.lef),
        Vec::<String>::new()
    );
    let clock_nets: Vec<String> = placed
        .design
        .nets
        .iter()
        .filter(|net| net.is_clock)
        .map(|net| net.name.clone())
        .collect();
    assert_eq!(clock_nets, clock_nets_before);
    assert!(clock_nets.iter().all(|name| !name.contains("_hold")));
    let (before_clock, after_clock) = (&before.clocks[0], &after.clocks[0]);
    assert_eq!(before_clock.registers, after_clock.registers);
    let (least, most) = after_clock.latency_ps.unwrap();
    let (least_before, most_before) = before_clock.latency_ps.unwrap();
    // Cells moved aside for the new ones shift the clock's wires a little
    assert!((least - least_before).abs() < 20.0 && (most - most_before).abs() < 20.0);

    // A design that meets its hold checks is left alone
    let mut met = build_on(library(false), lef(false), SHIFT, Some(2000.0));
    let cells = met.netlist.cells.len();
    let placed = repaired(&mut met, 0.0);
    let report = placed.hold.as_ref().unwrap();
    assert_eq!((report.short, report.added(), report.rounds), (0, 0, 0));
    assert_eq!(met.netlist.cells.len(), cells);
    assert_eq!(
        asic::def::write_def(&placed.design),
        asic::def::write_def(&met.placed.design)
    );
}

#[test]
fn timing_lists_the_short_ends_and_where_delay_could_go() {
    let built = early(false);
    let timed = skalp_lir::pdk_netlist::TimedDesign::of(&built.netlist, &built.constraints)
        .expect("the constraints fit")
        .expect("the design has a clock");
    let margin = 150.0;
    let timing = asic::timing::analyze(
        &built.netlist,
        &built.library,
        &built.placed.design,
        &built.lef,
        &timed,
        &TimingOptions {
            rules: Some(&built.rules),
            paths: 0,
            propagated: true,
            hold_short_of_ps: Some(margin),
            ..Default::default()
        },
    )
    .expect("the design is timed");

    // Every end under the margin, the worst first, short by what it
    // lacks to the margin
    let under: Vec<(&str, f64)> = timing
        .hold
        .ends
        .iter()
        .filter(|end| end.slack_ps < margin)
        .map(|end| (end.pin.as_str(), margin - end.slack_ps))
        .collect();
    assert!(!under.is_empty() && under.len() < timing.hold.ends.len());
    let listed: Vec<(&str, f64)> = timing
        .hold_short
        .iter()
        .map(|end| (end.end.as_str(), end.short_ps))
        .collect();
    assert_eq!(listed, under);

    for short in &timing.hold_short {
        // The path's last input is the end itself when a cell reads it
        let last = short.pins.last().expect("a cell input on the path");
        let component = &built.placed.design.components[last.component];
        if short.end.contains('/') {
            assert_eq!(format!("{}/{}", component.name, last.pin), short.end);
            // What the end has to spare against setup is its setup slack
            let setup = timing
                .setup
                .ends
                .iter()
                .find(|end| end.pin == short.end)
                .expect("the end has a setup check");
            assert!(
                (last.setup_slack_ps - setup.slack_ps).abs() < 1e-6,
                "{} {}",
                last.setup_slack_ps,
                setup.slack_ps
            );
        }
        for pin in &short.pins {
            // Inputs, each on the net the design has it on
            let net = &built.placed.design.nets[pin.net];
            assert!(net.pins.iter().any(|on| matches!(
                on,
                asic::NetPin::Cell { component, pin: name }
                    if *component == pin.component && *name == pin.pin
            )));
            assert!(pin.slew_ps.is_finite() && pin.slew_ps > 0.0);
            assert!(pin.gain_ps >= 0.0);
        }
        // Delay at the end itself is in the way of all its data; further
        // back it gains no more than nearer the end
        assert!(last.gain_ps.is_infinite());
        assert!(short
            .pins
            .windows(2)
            .all(|pair| pair[0].gain_ps <= pair[1].gain_ps));
    }

    // Without the option nothing is listed
    let plain = asic::timing::analyze(
        &built.netlist,
        &built.library,
        &built.placed.design,
        &built.lef,
        &timed,
        &TimingOptions {
            rules: Some(&built.rules),
            paths: 0,
            propagated: true,
            hold_short_of_ps: None,
            ..Default::default()
        },
    )
    .unwrap();
    assert!(plain.hold_short.is_empty());
    assert_eq!(plain.hold, timing.hold);
}

#[test]
fn delay_cells_are_kept_for_hold_repair_and_take_fewer_cells() {
    // Named as a delay cell, the cell is read although the list of cells
    // not to use names it too, as a cell logic is never mapped onto
    let with = library(true);
    let cell = with.get_cell(DELAY_CELL).expect("the delay cell is read");
    assert_eq!(cell.function, CellFunction::DelayBuf);
    assert!(library(false).get_cell(DELAY_CELL).is_none());

    let margin = 150.0;
    let mut plain = early(false);
    let by_buffers = repaired(&mut plain, margin);
    let mut built = early(true);
    assert!(
        built
            .netlist
            .cells
            .iter()
            .all(|cell| cell.cell_type != DELAY_CELL),
        "no delay cell before hold repair"
    );
    let by_delay_cells = repaired(&mut built, margin);

    for placed in [&by_buffers, &by_delay_cells] {
        let timing = placed.timing.as_ref().unwrap();
        let report = placed.hold.as_ref().unwrap();
        assert!(report.unrepaired.is_empty(), "{:?}", report.unrepaired);
        assert!(timing.hold.worst_ps.unwrap() >= margin);
        assert_eq!(timing.setup.violations, 0);
        assert_eq!(report.margin_ps, margin);
    }
    let (buffers, delay_cells) = (
        by_buffers.hold.as_ref().unwrap(),
        by_delay_cells.hold.as_ref().unwrap(),
    );
    assert!(buffers.cells.iter().all(|(kind, _)| kind != DELAY_CELL));
    let used = delay_cells
        .cells
        .iter()
        .find(|(kind, _)| kind == DELAY_CELL)
        .map_or(0, |(_, count)| *count);
    assert!(used > 0, "{:?}", delay_cells.cells);
    assert!(
        delay_cells.added() < buffers.added(),
        "{} with delay cells, {} with buffers",
        delay_cells.added(),
        buffers.added()
    );
    // The cells are in the netlist as buffers, of the delay cell's kind
    let in_netlist = added(&built)
        .iter()
        .filter(|cell| cell.cell_type == DELAY_CELL)
        .inspect(|cell| assert_eq!(cell.function, Some(CellFunction::Buf)))
        .count();
    assert_eq!(in_netlist, used);
    assert_eq!(
        asic::check::check(&by_delay_cells.design, &built.lef),
        Vec::<String>::new()
    );
}

#[test]
fn no_setup_check_is_failed_to_meet_a_hold_check() {
    // A margin of more than the clock's period: no path can be that slow
    // and still be in time
    let mut built = early(false);
    let before = built.placed.timing.clone().unwrap();
    assert_eq!(before.setup.violations, 0);
    let placed = repaired(&mut built, 1500.0);
    let report = placed.hold.as_ref().unwrap();
    let after = placed.timing.as_ref().unwrap();
    // Delay was added as far as setup allowed, and no further
    assert!(report.added() > 0);
    assert!(after.hold.worst_ps.unwrap() > before.hold.worst_ps.unwrap());
    // The checks that failed outright came first, and are met
    assert!(before.hold.violations > 0);
    assert_eq!(after.hold.violations, 0, "{:?}", after.hold.worst_ps);
    assert_eq!(after.setup.violations, 0, "{:?}", after.setup.worst_ps);
    assert!(!report.unrepaired.is_empty());
    assert!(report.held_by_setup > 0 && report.held_by_setup <= report.unrepaired.len());
    assert_eq!(report.unrepaired.len(), after.hold_short.len());
    assert_eq!(
        asic::check::check(&placed.design, &built.lef),
        Vec::<String>::new()
    );
}

#[test]
fn delay_cells_take_no_more_room_than_the_rows_have() {
    // A margin that takes more buffers than the rows have room for: the
    // repair goes as far as the room does, and no further than helps
    // (cells pushed aside to make room change the clocks too). The
    // report says so though the last rounds, held to fewer cells than
    // the rows would take, are not themselves short of room
    let mut built = early(false);
    let before = built.placed.timing.clone().unwrap();
    let placed = repaired(&mut built, 400.0);
    let report = placed.hold.as_ref().unwrap();
    let after = placed.timing.as_ref().unwrap();
    assert!(report.added() > 0);
    assert!(
        report.no_room && !report.unrepaired.is_empty(),
        "{report:?}"
    );
    assert!(after.hold.worst_ps.unwrap() > before.hold.worst_ps.unwrap());
    assert_eq!(after.hold.violations, 0, "{:?}", after.hold.worst_ps);
    assert_eq!(after.setup.violations, 0);
    assert_eq!(
        asic::check::check(&placed.design, &built.lef),
        Vec::<String>::new()
    );
    let utilization = placed.design.utilization();
    assert!(utilization <= 1.0, "{utilization}");
    assert_eq!(added(&built).len(), report.added());
}

/// One register read by 24 flip-flops, each through a gate whose other
/// input comes from a port, later than the register's output does
const FANOUT: &str = r#"
entity Fanout<'clk: 100MHz> {
    in clk: clock<'clk>
    in x: bit
    in a: bit[24]
    out q: bit[24]
}

impl Fanout {
    signal r: bit = 0
    signal s: bit[24] = 0

    on(clk.rise) {
        r = x
        s = (r ? 0xFFFFFF : 0) ^ a
    }
    q = s
}
"#;

#[test]
fn ends_behind_one_net_share_a_row_of_delay_cells() {
    // All 24 ends have their earliest data from the one register, and
    // the way from the ports is later by more than the margin asks: the
    // delay goes on the register's net, once for all of them
    let mut built = build_on(library(false), lef(false), FANOUT, None);
    let before = built.placed.timing.clone().unwrap();
    let margin = before.hold.worst_ps.unwrap() + 100.0;
    let cells_before = built.netlist.cells.len();
    let placed = repaired(&mut built, margin);
    let report = placed.hold.as_ref().unwrap();
    let after = placed.timing.as_ref().unwrap();
    assert_eq!(report.short, 24);
    assert!(report.unrepaired.is_empty(), "{:?}", report.unrepaired);
    assert!(after.hold.worst_ps.unwrap() >= margin);
    assert_eq!(after.setup.violations, 0);
    assert!(
        report.added() > 0 && report.added() < report.short / 2,
        "{} cells for {} ends",
        report.added(),
        report.short
    );
    assert_eq!(built.netlist.cells.len(), cells_before + report.added());
    // A row's last cell drives more than one reader
    let shared = added(&built)
        .iter()
        .filter(|cell| built.netlist.nets[cell.outputs[0].0 as usize].fanout.len() > 1)
        .count();
    assert!(shared > 0);
    assert_eq!(
        asic::check::check(&placed.design, &built.lef),
        Vec::<String>::new()
    );
}

/// The transition of the earliest edge at every cell input on the
/// earliest paths into the ends that are within `margin_ps` of their
/// hold checks, by cell and pin
fn edges(
    built: &Built,
    design: &asic::design::Design,
    margin_ps: f64,
) -> std::collections::HashMap<(usize, String), (f64, String)> {
    let timed = skalp_lir::pdk_netlist::TimedDesign::of(&built.netlist, &built.constraints)
        .expect("the constraints fit")
        .expect("the design has a clock");
    let timing = asic::timing::analyze(
        &built.netlist,
        &built.library,
        design,
        &built.lef,
        &timed,
        &TimingOptions {
            rules: Some(&built.rules),
            paths: 0,
            propagated: true,
            hold_short_of_ps: Some(margin_ps),
            ..Default::default()
        },
    )
    .expect("the design is timed");
    timing
        .hold_short
        .iter()
        .flat_map(|short| &short.pins)
        .map(|pin| {
            (
                (pin.component, pin.pin.clone()),
                (pin.slew_ps, design.nets[pin.net].name.clone()),
            )
        })
        .collect()
}

#[test]
fn a_shared_row_hands_its_readers_an_edge_no_slower_than_they_had() {
    // What timing says of the readers, their room against setup and how
    // much delay helps, holds for the edge they have: the row's last
    // cell is one that drives them all as sharply, and the delay comes
    // from the row's cells, not from a small cell slowed by 24 inputs
    let mut built = build_on(library(false), lef(false), FANOUT, None);
    let before = built.placed.timing.clone().unwrap();
    let margin = before.hold.worst_ps.unwrap() + 100.0;
    let had = edges(&built, &built.placed.design, margin);
    let placed = repaired(&mut built, margin);
    assert!(placed.hold.as_ref().unwrap().unrepaired.is_empty());
    let has = edges(&built, &placed.design, margin + 1000.0);
    let mut readers = 0;
    for ((component, pin), (slew_ps, net)) in &has {
        let shared = placed
            .design
            .nets
            .iter()
            .find(|n| n.name == *net)
            .is_some_and(|n| n.name.contains("_hold") && n.pins.len() > 2);
        if !shared {
            continue;
        }
        let (had_ps, _) = had
            .get(&(*component, pin.clone()))
            .expect("the reader was on a short end's path");
        assert!(
            *slew_ps <= *had_ps + 1e-6,
            "{pin} of cell {component}: {slew_ps} ps after {had_ps} ps"
        );
        readers += 1;
    }
    assert!(readers > 1, "{readers} readers behind a shared row");
}

/// A register of five bits decoded into 24 flip-flops: each of them
/// reads several of the same five nets through a gate or two
const DECODER: &str = r#"
entity Decoder<'clk: 100MHz> {
    in clk: clock<'clk>
    in k: bit[5]
    out q: bit[24]
}

impl Decoder {
    signal r: bit[5] = 0
    signal s: bit[24] = 0

    on(clk.rise) {
        r = k
        s = 1 << r
    }
    q = s
}
"#;

#[test]
fn delay_goes_where_no_other_way_into_the_end_is_as_early() {
    // Every end's earliest data comes from one bit of the register, and
    // nearly as early from another: delay on one bit's net would leave
    // the end as early by the other. The delay goes in front of each
    // end instead, and one round does it, but for an end that the
    // cells, once they have their places, leave a few picoseconds
    // short
    let mut built = build_on(library(false), lef(false), DECODER, None);
    let before = built.placed.timing.clone().unwrap();
    let margin = before.hold.worst_ps.unwrap() + 300.0;
    let placed = repaired(&mut built, margin);
    let report = placed.hold.as_ref().unwrap();
    let after = placed.timing.as_ref().unwrap();
    assert!(report.unrepaired.is_empty(), "{:?}", report.unrepaired);
    assert!(after.hold.worst_ps.unwrap() >= margin);
    assert!(report.rounds <= 2, "{} rounds", report.rounds);
    for cell in added(&built) {
        assert_eq!(
            built.netlist.nets[cell.outputs[0].0 as usize].fanout.len(),
            1
        );
    }
}

/// `built` routed and drawn, with hold repair on the wires when `hold`
fn routed(built: &mut Built, hold: Option<&HoldOptions>) -> asic::Wires {
    let options = TimingOptions {
        rules: Some(&built.rules),
        paths: 3,
        propagated: true,
        hold_short_of_ps: None,
        ..Default::default()
    };
    asic::route_and_repair(
        &mut built.netlist,
        &built.library,
        &built.lef,
        &mut built.placed,
        None,
        hold,
        &built.constraints,
        &options,
        true,
    )
    .expect("the design routes")
}

/// A design with its wires is settled: a repair there adds cells, and
/// every cell that was there before stays exactly where it was. One
/// flip-flop pushed a site aside to make room would have its clock net
/// routed again, and the other flip-flops on that net their clock, and
/// with it their hold checks, a little off what the repair was sized on.
#[test]
fn cells_with_wires_stay_where_they_are_when_hold_is_repaired_on_them() {
    let mut built = early(false);
    let before: HashMap<String, (i64, i64, String)> = built
        .placed
        .design
        .components
        .iter()
        .map(|c| (c.name.clone(), (c.x, c.y, c.orient.name().to_string())))
        .collect();
    let wires = routed(
        &mut built,
        Some(&HoldOptions {
            margin_ps: 0.0,
            max_slew_ps: None,
        }),
    );
    let held = wires.hold.as_ref().expect("hold repair reports");
    assert!(held.added() > 0, "{held:?}");
    let design = &built.placed.design;
    assert_eq!(design.components.len(), before.len() + held.added());
    let moved: Vec<&str> = design
        .components
        .iter()
        .filter(|c| {
            before
                .get(&c.name)
                .is_some_and(|was| *was != (c.x, c.y, c.orient.name().to_string()))
        })
        .map(|c| c.name.as_str())
        .collect();
    assert_eq!(moved, Vec::<&str>::new());
    assert_eq!(asic::check::check(design, &built.lef), Vec::<String>::new());
}

#[test]
fn data_too_early_on_its_routed_wires_is_delayed_there() {
    const NO_MARGIN: HoldOptions = HoldOptions {
        margin_ps: 0.0,
        max_slew_ps: None,
    };
    // Routed as it is, the design fails hold on its wires as it did on
    // the estimate
    let mut plain = early(false);
    let cells_before = plain.netlist.cells.len();
    let before = routed(&mut plain, None);
    assert_eq!(before.hold, None);
    let failing = before.timing.as_ref().expect("the design is timed");
    assert!(failing.drawn && failing.hold.violations > 0);
    assert_eq!(plain.netlist.cells.len(), cells_before);

    // With hold repair the same routing is where it starts from
    let mut built = early(false);
    let wires = routed(&mut built, Some(&NO_MARGIN));
    let held = wires.hold.as_ref().expect("hold repair reports");
    assert_eq!(held.short, failing.hold.violations);
    assert_eq!(held.worst_before_ps, failing.hold.worst_ps);
    assert!(held.rounds >= 1 && held.added() > 0, "{held:?}");
    assert!(held.unrepaired.is_empty(), "{:?}", held.unrepaired);
    assert_eq!(added(&built).len(), held.added());
    assert_eq!(built.netlist.cells.len(), cells_before + held.added());

    // The timing reported is of the design as it is now, on the wires
    // it has now: no end fails either check
    let after = wires.timing.as_ref().expect("the design is timed");
    assert!(after.drawn);
    assert_eq!(after.hold.violations, 0, "{:?}", after.hold.worst_ps);
    assert_eq!(after.setup.violations, 0, "{:?}", after.setup.worst_ps);
    let wired = wires.wired.as_ref().expect("the wires were drawn");
    let again = asic::time_wired(
        &built.netlist,
        &built.library,
        &built.lef,
        &built.placed.design,
        &wires.routed,
        wired,
        &built.constraints,
        &TimingOptions {
            rules: Some(&built.rules),
            paths: 3,
            propagated: true,
            hold_short_of_ps: None,
            ..Default::default()
        },
    )
    .expect("the design is timed")
    .expect("it has a clock");
    assert_eq!(again.hold.worst_ps, after.hold.worst_ps);
    assert_eq!(again.setup.worst_ps, after.setup.worst_ps);

    // The cells are placed legally, every net is routed and drawn (the
    // new ones too), and the nets the repair left alone kept their wires
    let design = &built.placed.design;
    assert_eq!(asic::check::check(design, &built.lef), Vec::<String>::new());
    assert_eq!(wires.routed.overflow(), 0);
    assert!(wired.violations.is_empty(), "{:?}", wired.violations);
    assert_eq!(wired.unrouted, Vec::<usize>::new());
    for (net, drawn) in design.nets.iter().zip(&wired.nets) {
        assert_eq!(net.pins.len() >= 2, drawn.is_some(), "{}", net.name);
    }
    assert!(wired.kept > 0, "no net kept its wires");
    // The placement's own estimate is of the same design
    let estimate = built.placed.timing.as_ref().expect("the design is timed");
    assert!(!estimate.drawn && !estimate.routed);
    assert_eq!(estimate.hold.ends.len(), after.hold.ends.len());
}

#[test]
fn a_design_that_meets_hold_on_its_wires_is_routed_once() {
    let margin = HoldOptions {
        margin_ps: 0.0,
        max_slew_ps: None,
    };
    let build = || build_on(library(false), lef(false), SHIFT, Some(2000.0));
    let mut plain = build();
    let without = routed(&mut plain, None);
    let mut built = build();
    let cells = built.netlist.cells.len();
    let with = routed(&mut built, Some(&margin));
    let held = with.hold.as_ref().expect("hold repair reports");
    assert_eq!((held.short, held.added(), held.rounds), (0, 0, 0));
    assert_eq!(built.netlist.cells.len(), cells);
    let wired = with.wired.as_ref().expect("the wires were drawn");
    assert_eq!(wired.kept, 0);
    assert_eq!(
        asic::def::write_routed_def(&built.placed.design, wired),
        asic::def::write_routed_def(&plain.placed.design, without.wired.as_ref().unwrap())
    );
    assert_eq!(
        with.timing.as_ref().unwrap().hold.worst_ps,
        without.timing.as_ref().unwrap().hold.worst_ps
    );
}

/// Hold repair with the hold checks timed at a fast corner adds delay
/// where data is too early there, which the design's own library does
/// not see
#[test]
fn early_data_is_delayed_for_the_corner_hold_is_checked_at() {
    let fast = library_at(false, 0.5);
    let at_fast = |built: &Built, placed: &Placed| {
        asic::time_at_corner(
            &built.netlist,
            &built.library,
            &fast,
            &built.lef,
            &placed.design,
            None,
            &built.constraints,
            &TimingOptions {
                rules: Some(&built.rules),
                paths: 3,
                propagated: true,
                ..Default::default()
            },
        )
        .expect("the design is timed")
        .expect("the design has a clock")
    };

    // Repaired with its own library alone, the design has its margin
    // there, and not with cells twice as fast between clocks that are
    // as far apart
    let margin = 0.0;
    let mut own = early(false);
    let placed_own = repaired(&mut own, margin);
    let after_own = placed_own.timing.as_ref().unwrap();
    assert!(after_own.hold.worst_ps.unwrap() >= margin);
    assert_eq!(after_own.corners, None);
    let own_at_fast = at_fast(&own, &placed_own);
    assert!(
        own_at_fast.hold.worst_ps.unwrap() < margin - 20.0 && own_at_fast.hold.violations > 0,
        "{:?}",
        own_at_fast.hold.worst_ps
    );

    // Repaired with the hold checks at the fast corner
    let mut built = early(false);
    let options = TimingOptions {
        rules: Some(&built.rules),
        paths: 3,
        propagated: false,
        hold_libraries: &[&fast],
        pads: None,
        ..Default::default()
    };
    let placed = asic::repair_hold(
        &mut built.netlist,
        &built.library,
        &built.lef,
        built.placed.clone(),
        &HoldOptions {
            margin_ps: margin,
            max_slew_ps: None,
        },
        &built.constraints,
        &options,
    )
    .expect("hold is repaired");
    let report = placed.hold.as_ref().expect("hold repair reports");
    let after = placed.timing.as_ref().expect("the design is timed");
    assert_eq!(
        after.corners,
        Some((built.library.name.clone(), "demo_sc_x0.5".to_string()))
    );
    // What it reports of hold is the fast corner's: what was short
    // there before, and met there now
    let before = early(false);
    let before_at_fast = at_fast(&before, &before.placed);
    let short = |timing: &asic::timing::TimingReport| {
        timing
            .hold
            .ends
            .iter()
            .filter(|end| end.slack_ps < margin)
            .count()
    };
    assert_eq!(report.short, short(&before_at_fast));
    assert_eq!(report.worst_before_ps, before_at_fast.hold.worst_ps);
    assert!(
        after.hold.worst_ps.unwrap() >= margin,
        "{:?} after {report:?}; own {:?}",
        after.hold.worst_ps,
        placed_own.hold
    );
    assert!(report.unrepaired.is_empty() && report.held_by_setup == 0);
    // ... as the design timed at that corner alone says too
    let alone = at_fast(&built, &placed);
    assert_eq!(alone.hold.worst_ps, after.hold.worst_ps);
    assert_eq!(short(&alone), 0);
    // No setup check of the design's own library paid for it, and
    // those are the setup figures reported
    assert_eq!(after.setup.violations, 0, "{:?}", after.setup.worst_ps);
    assert_ne!(after.setup.worst_ps, alone.setup.worst_ps);
    // More data is too early with faster cells, and takes more delay
    assert!(
        report.short >= placed_own.hold.as_ref().unwrap().short,
        "{} against {}",
        report.short,
        placed_own.hold.as_ref().unwrap().short
    );
    assert!(
        added(&built).len() > added(&own).len(),
        "{} against {}",
        added(&built).len(),
        added(&own).len()
    );
    assert_eq!(
        asic::check::check(&placed.design, &built.lef),
        Vec::<String>::new()
    );
}

/// A round of repair on the wires adds cells among wires that are
/// drawn. Where the tracks are few, the wires of a round's cells may
/// find no way among them: such a round is taken back and tried with
/// fewer cells, so that the design ends with every wire it had, rather
/// than with hold checks met on wires that are not there. (Without
/// that, this design has the same round, one net of it without a way,
/// drawn four times over.)
#[test]
fn a_round_on_the_wires_whose_wires_find_no_way_is_taken_back() {
    // The tracks of the second and the third layer further apart
    let mut lef = Lef::default();
    lef.read_text(
        &LEF.replace("PITCH 0.46 ;", "PITCH 1.84 ;")
            .replace("PITCH 0.68 ;", "PITCH 1.36 ;"),
        "demo_sc.lef",
    )
    .expect("the fixture reads");
    let lef = lef.finish().expect("the fixture is complete");
    let mut built = build_on(
        library(false),
        lef,
        &SHIFT
            .replace("400MHz", "1000MHz")
            .replace("bit[64]", "bit[24]"),
        Some(2000.0),
    );
    let wires = routed(
        &mut built,
        Some(&HoldOptions {
            margin_ps: 300.0,
            max_slew_ps: None,
        }),
    );
    // As routed first, every net has its wires
    assert_eq!(wires.passes[0].unrouted, 0, "{:?}", wires.passes);
    // A round was drawn that left nets without a way, and the round
    // drawn after each such has fewer nets
    let nets = |pass: &asic::WiringPass| pass.nets + pass.unrouted;
    let mut without_a_way = 0;
    for pair in wires.passes.windows(2) {
        if pair[0].unrouted > 0 {
            without_a_way += 1;
            assert!(nets(&pair[1]) < nets(&pair[0]), "{:?}", wires.passes);
        }
    }
    assert!(without_a_way > 0, "{:?}", wires.passes);
    // None of those is the design: that has all its wires, and they
    // break no rule
    let wired = wires.wired.as_ref().expect("the wires were drawn");
    assert_eq!(wired.unrouted, Vec::<usize>::new());
    assert!(wired.violations.is_empty(), "{:?}", wired.violations);
    let design = &built.placed.design;
    for (net, drawn) in design.nets.iter().zip(&wired.nets) {
        assert_eq!(net.pins.len() >= 2, drawn.is_some(), "{}", net.name);
    }
    assert_eq!(asic::check::check(design, &built.lef), Vec::<String>::new());
    // Rounds with fewer cells fitted, and are kept
    let held = wires.hold.as_ref().expect("hold repair reports");
    assert!(held.rounds >= 1 && held.added() > 0, "{held:?}");
    assert_eq!(added(&built).len(), held.added());
}

/// An end whose data is too early at two corners is one end: in the
/// count of the ends that were short, of those nothing could delay
/// without a setup check failing, and of those left short. Two corners
/// with the same library say of every end what one of them says.
#[test]
fn an_end_short_at_two_corners_is_counted_once() {
    let (fast, twin) = (library_at(false, 0.5), library_at(false, 0.5));
    // A margin of twice the clock's period: more than any setup check
    // leaves room for
    let repair = |corners: &[&TechLibrary]| {
        let mut built = early(false);
        let options = TimingOptions {
            rules: Some(&built.rules),
            paths: 3,
            propagated: false,
            hold_libraries: corners,
            pads: None,
            ..Default::default()
        };
        asic::repair_hold(
            &mut built.netlist,
            &built.library,
            &built.lef,
            built.placed.clone(),
            &HoldOptions {
                margin_ps: 2000.0,
                max_slew_ps: None,
            },
            &built.constraints,
            &options,
        )
        .expect("hold is repaired as far as it can be")
    };
    let (one, two) = (repair(&[&fast]), repair(&[&fast, &twin]));
    let (at_one, at_two) = (
        one.timing.as_ref().expect("the design is timed"),
        two.timing.as_ref().expect("the design is timed"),
    );
    // Each end short of the margin is listed for each corner ...
    assert!(!at_one.hold_short.is_empty());
    assert_eq!(at_two.hold_short.len(), 2 * at_one.hold_short.len());
    // ... and counted as the one end it is
    let (one, two) = (
        one.hold.as_ref().expect("hold repair reports"),
        two.hold.as_ref().expect("hold repair reports"),
    );
    assert!(one.held_by_setup > 0, "{one:?}");
    assert_eq!(two.short, one.short);
    assert_eq!(two.held_by_setup, one.held_by_setup);
    assert_eq!(two.unrepaired, one.unrepaired);
    assert_eq!(two.cells, one.cells);
}
