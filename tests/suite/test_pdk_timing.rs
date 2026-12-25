//! A placed netlist is timed from the library's tables and its wires
//!
//! Each test places a design on the cells of
//! `tests/fixtures/pdk/demo_sc.lib` and times it. The first works one
//! path out by hand, from the numbers in the fixture and the wire model's
//! resistance and capacitance; the others check which paths are checked
//! against what, for the clocks, port delays and exceptions a source
//! declares.

use skalp_frontend::parse_and_build_hir;
use skalp_lir::gate_netlist::{Cell, CellId, GateNet, GateNetId, GateNetlist};
use skalp_lir::liberty::{import_liberty, parse_liberty};
use skalp_lir::pdk_netlist::{fit_to_library, physical_netlist, TimedDesign};
use skalp_lir::timing_constraints::{PortConstraint, TimingConstraints};
use skalp_lir::{lower_mir_module_to_lir, synthesize, SynthPreset, TechLibrary};
use skalp_mir::MirCompiler;
use skalp_place_route::asic::route::{route, RouteOptions};
use skalp_place_route::asic::timing::{analyze, Endpoint, Inputs, TimingOptions, TimingReport};
use skalp_place_route::asic::wires::{net_wires, ExtractionRules, WireModel};
use skalp_place_route::asic::{self, Design, FloorplanOptions, Lef, Terminals};

const LIBERTY: &str = include_str!("../fixtures/pdk/demo_sc.lib");
const LEF: &str = include_str!("../fixtures/pdk/demo_sc.lef");
const RULES: &str = include_str!("../fixtures/pdk/demo_sc.rules");

fn library() -> TechLibrary {
    let liberty = parse_liberty(LIBERTY).expect("the fixture library parses");
    import_liberty(&liberty, &[])
        .expect("the fixture library imports")
        .0
}

fn lef() -> Lef {
    let mut lef = Lef::default();
    lef.read_text(LEF, "demo_sc.lef")
        .expect("the fixture reads");
    lef.finish().expect("the fixture is complete")
}

fn rules() -> ExtractionRules {
    ExtractionRules::read_text(RULES, "demo_sc.rules").expect("the fixture rules read")
}

fn floorplan() -> FloorplanOptions {
    FloorplanOptions {
        utilization: 0.5,
        tap: Some(("demo_sc__tap_1".to_string(), 13.0)),
        ..Default::default()
    }
}

/// A design placed and timed
struct Timed {
    netlist: GateNetlist,
    library: TechLibrary,
    constraints: TimingConstraints,
    lef: Lef,
    design: Design,
    report: TimingReport,
}

fn time(mut netlist: GateNetlist, library: TechLibrary, constraints: &TimingConstraints) -> Timed {
    let lef = lef();
    let view = physical_netlist(&netlist, &library).expect("the netlist can be placed");
    let (design, _) = asic::place(&view, &lef, &floorplan()).expect("the design places");
    netlist.rebuild_net_connectivity();
    let timed = TimedDesign::of(&netlist, constraints)
        .expect("the constraints settle")
        .expect("the design has a clock");
    let rules = rules();
    let report = analyze(
        &netlist,
        &library,
        &design,
        &lef,
        &timed,
        &TimingOptions {
            rules: Some(&rules),
            paths: usize::MAX,
            propagated: false,
            hold_short_of_ps: None,
            ..Default::default()
        },
    )
    .expect("the design is timed");
    // The net with the least time to spare is on the path of the end
    // with the least
    let least = report
        .net_slack_ps
        .iter()
        .flatten()
        .copied()
        .fold(f64::INFINITY, f64::min);
    let worst = report.setup.worst_ps.expect("something is checked");
    assert!((least - worst).abs() < 1e-6, "{least} against {worst}");
    assert_eq!(report.net_slack_ps.len(), design.nets.len());
    Timed {
        netlist,
        library,
        constraints: constraints.clone(),
        lef,
        design,
        report,
    }
}

/// Compile `source` onto the demo library, place it and time it
fn time_source(source: &str) -> Timed {
    let library = library();
    let hir = parse_and_build_hir(source).expect("the design parses");
    let mir = MirCompiler::new()
        .compile(&hir)
        .expect("the design compiles");
    let module = mir.modules.first().expect("the design has a module");
    let constraints = TimingConstraints::from_module(module, None);
    let mut lir = lower_mir_module_to_lir(module).lir;
    let made = skalp_lir::clock_dividers::settle(&mut lir).expect("the dividers settle");
    let mut netlist = synthesize(&lir, &library, SynthPreset::Balanced).netlist;
    fit_to_library(&mut netlist, &library).expect("the netlist fits the library");
    time(netlist, library, &constraints.with_made_clocks(&made))
}

/// A table of the fixture, read as Liberty reads it: straight lines
/// between and beyond its points. Axes and values in the file's units
/// (ns; pF for a load).
fn table(first: [f64; 3], second: [f64; 3], values: [[f64; 3]; 3], x: f64, y: f64) -> f64 {
    let span = |axis: [f64; 3], v: f64| {
        let i = if v <= axis[1] { 0 } else { 1 };
        (i, (v - axis[i]) / (axis[i + 1] - axis[i]))
    };
    let (i, ti) = span(first, x);
    let (j, tj) = span(second, y);
    let along = |row: [f64; 3]| row[j] + tj * (row[j + 1] - row[j]);
    along(values[i]) + ti * (along(values[i + 1]) - along(values[i]))
}

/// The capacitances a driver's delay and transition tables are read at,
/// by hand: `near` at its pin and `far` behind `ohm`. The far part counts
/// by how far it follows a ramp as long as the driver's own transition
/// (20% to 80%, read at the second figure): up to the ramp's middle for
/// the delay, from 20% to 80% of it for the transition. Picofarads and
/// nanoseconds.
fn seen(near: f64, far: f64, ohm: f64, transition: impl Fn(f64) -> f64) -> (f64, f64) {
    let tau = ohm * far * 1e-3;
    // The far capacitor's voltage when a ramp `ramp` long is at `share`
    let follows = |ramp: f64, share: f64| {
        let t = share * ramp;
        (t - tau * (1.0 - (-t / tau).exp())) / ramp
    };
    let mut for_slew = near + far;
    for _ in 0..200 {
        let ramp = transition(for_slew) / 0.6;
        for_slew = near + far * (follows(ramp, 0.8) - follows(ramp, 0.2)) / 0.6;
    }
    let ramp = transition(for_slew) / 0.6;
    (near + far * follows(ramp, 0.5) / 0.5, for_slew)
}

/// The transition time of a driver's output on a wire with resistance,
/// by hand: `near` at its pin and `far` behind `ohm`, where the net is
/// `at` to the driver (the second figure of [`seen`]). The driver is the
/// ramp behind a resistor that, into a plain capacitor, has the table's
/// transition at `at` and its growth from there to a twentieth more; that
/// source and the net are then stepped through time, and the pin's
/// voltage is read at 20% and 80%. Picofarads and nanoseconds.
fn leaves(near: f64, far: f64, ohm: f64, at: f64, transition: impl Fn(f64) -> f64) -> f64 {
    // A ramp `x` time constants long into a capacitor: the transition
    // that comes out, in time constants
    let shape = |x: f64| {
        let level = |t: f64| {
            if x <= 0.0 {
                1.0 - (-t).exp()
            } else if t < x {
                (t - (1.0 - (-t).exp())) / x
            } else {
                1.0 - (1.0 - (x - (1.0 - (-x).exp())) / x) * (-(t - x)).exp()
            }
        };
        let crossing = |share: f64| {
            let (mut low, mut high) = (0.0, x + 60.0);
            for _ in 0..100 {
                let middle = (low + high) / 2.0;
                if level(middle) < share {
                    low = middle;
                } else {
                    high = middle;
                }
            }
            low
        };
        crossing(0.8) - crossing(0.2)
    };
    let here = transition(at);
    let growth = transition(at * 1.05) / here;
    let grows = |x: f64| 1.05 * shape(x / 1.05) / shape(x);
    assert!(growth > 1.0 && growth < 1.05, "{growth}");
    let (mut low, mut high) = (0.0, 1e4);
    for _ in 0..100 {
        let middle = (low + high) / 2.0;
        if grows(middle) > growth {
            low = middle;
        } else {
            high = middle;
        }
    }
    let x = low;
    let tau = here / shape(x);
    let (ramp, kilohm, wire) = (x * tau, tau / at, ohm * 1e-3);
    // A hundredth of a femtosecond a step: a wire's vias and a pin
    // make a time constant of some tens of femtoseconds
    let dt = 1e-8;
    let (mut t, mut at_pin, mut beyond) = (0.0_f64, 0.0_f64, 0.0_f64);
    let mut at_20 = None;
    loop {
        let drive = if ramp > 0.0 { (t / ramp).min(1.0) } else { 1.0 };
        let through_wire = (at_pin - beyond) / wire;
        let next = at_pin + dt * ((drive - at_pin) / kilohm - through_wire) / near;
        beyond += dt * through_wire / far;
        for (share, crossed) in [(0.2, at_20.is_none()), (0.8, true)] {
            if crossed && at_pin < share && next >= share {
                let when = t + dt * (share - at_pin) / (next - at_pin);
                match at_20 {
                    None => at_20 = Some(when),
                    Some(start) => return when - start,
                }
            }
        }
        at_pin = next;
        t += dt;
    }
}

/// A ramp with transition time `slew` (20% to 80%) through one time
/// constant, by hand: the delay between the two edges' middles and the
/// transition time that comes out
fn through(tau: f64, slew: f64) -> (f64, f64) {
    let ramp = slew / 0.6;
    // The far end while the ramp rises, and after it has ended
    let rising = |t: f64| (t - tau * (1.0 - (-t / tau).exp())) / ramp;
    let settling = |t: f64| 1.0 - (1.0 - rising(ramp)) * (-(t - ramp) / tau).exp();
    let level = |t: f64| if t < ramp { rising(t) } else { settling(t) };
    // Stepping in femtoseconds is fine enough for a part in a million
    let crossing = |share: f64| {
        let mut t = 0.0;
        while level(t + 1e-6) < share {
            t += 1e-6;
        }
        // and a straight line across the last step
        t + 1e-6 * (share - level(t)) / (level(t + 1e-6) - level(t))
    };
    (crossing(0.5) - ramp / 2.0, crossing(0.8) - crossing(0.2))
}

const SLEWS: [f64; 3] = [0.01, 0.1, 1.0];
const LOADS: [f64; 3] = [0.001, 0.011, 0.021];

fn end<'a>(ends: &'a [Endpoint], pin: &str) -> &'a Endpoint {
    ends.iter()
        .find(|end| end.pin == pin)
        .unwrap_or_else(|| panic!("no end `{pin}` among {:?}", names(ends)))
}

fn names(ends: &[Endpoint]) -> Vec<&str> {
    ends.iter().map(|end| end.pin.as_str()).collect()
}

/// To five parts in a million: the by-hand figures take an edge behind a
/// wire as a straight ramp through one time constant, and the analysis
/// follows the edge its cell makes in steps of time. With a wire's vias
/// in its resistance the two are that far apart on the fixture's short
/// wires (three ten-thousandths of a picosecond).
fn close(found: f64, expected: f64, what: &str) {
    assert!(
        (found - expected).abs() < 5e-6 * expected.abs().max(1.0),
        "{what}: found {found}, expected {expected}"
    );
}

/// clk -> r0 -> inverter -> r1 -> q on a library's cells: the netlist
/// and its two flip-flops
fn pair(library: &TechLibrary) -> (GateNetlist, CellId, CellId) {
    let mut netlist = GateNetlist::new("Pair".to_string(), library.name.clone());
    let clk = netlist.add_input("clk".to_string());
    netlist.clocks.push(clk);
    netlist.nets[clk.0 as usize].is_clock = true;
    let d = netlist.add_input("d".to_string());
    let q = netlist.add_output("q".to_string());
    let a = netlist.add_net(GateNet::new(GateNetId(0), "a".to_string()));
    let b = netlist.add_net(GateNet::new(GateNetId(0), "b".to_string()));
    let flop = |netlist: &mut GateNetlist, path: &str, from: GateNetId, to: GateNetId| {
        netlist.add_cell(Cell::new_seq(
            CellId(0),
            "demo_sc__dfxtp_1".to_string(),
            library.name.clone(),
            0.0,
            path.to_string(),
            vec![from],
            vec![to],
            clk,
            None,
        ))
    };
    let r0 = flop(&mut netlist, "pair.r0", d, a);
    netlist.add_cell(Cell::new_comb(
        CellId(0),
        "demo_sc__inv_1".to_string(),
        library.name.clone(),
        0.0,
        "pair.inv".to_string(),
        vec![a],
        vec![b],
    ));
    let r1 = flop(&mut netlist, "pair.r1", b, q);
    netlist.rebuild_net_connectivity();
    fit_to_library(&mut netlist, library).expect("the netlist fits the library");
    (netlist, r0, r1)
}

#[test]
fn a_path_is_timed_from_the_tables_and_the_wires() {
    // clk -> r0 -> inverter -> r1 -> q
    let library = library();
    let (netlist, r0, r1) = pair(&library);
    let run = time(netlist, library, &TimingConstraints::uniform(10_000.0));

    // The wires of nets `a` and `b`: one branch each, driver to reader
    let terminals = Terminals::of(&run.design, &run.lef);
    let rules = rules();
    let model = WireModel::new(&run.design, &run.lef, &terminals, Some(&rules)).unwrap();
    let wires = net_wires(&run.design, &run.lef, &terminals, &model);
    let wire = |name: &str| {
        let net = run.design.nets.iter().position(|n| n.name == name).unwrap();
        let wire = wires[net].as_ref().expect("the net has a driver");
        assert_eq!(wire.branches.len(), 1, "{name}");
        // Ohms, and picofarads as the library counts
        (
            wire.branches[0].resistance_ohm,
            wire.branches[0].capacitance_ff / 1e3,
        )
    };
    let (r_a, c_a) = wire("a");
    let (r_b, c_b) = wire("b");
    assert!(r_a > 0.0 && c_a > 0.0 && r_b > 0.0 && c_b > 0.0);

    // By hand, in nanoseconds. r0's output rises a table's delay after
    // the clock (whose own edge is sharp), against the half of the wire
    // at its pin and as much of the rest (the other half and the
    // inverter's pin, behind the wire's resistance) as charges while the
    // output moves
    const Q_RISE: [[f64; 3]; 3] = [[0.30, 0.34, 0.38], [0.31, 0.35, 0.39], [0.4, 0.5, 0.6]];
    const Q_RISE_SLEW: [[f64; 3]; 3] = [
        [0.060, 0.360, 0.660],
        [0.070, 0.370, 0.670],
        [0.270, 0.570, 0.870],
    ];
    const Y_FALL: [[f64; 3]; 3] = [[0.03, 0.06, 0.09], [0.04, 0.07, 0.10], [0.2, 0.3, 0.4]];
    const Y_FALL_SLEW: [[f64; 3]; 3] = [
        [0.050, 0.350, 0.650],
        [0.060, 0.360, 0.660],
        [0.260, 0.560, 0.860],
    ];
    let load_a = seen(c_a / 2.0, c_a / 2.0 + 0.002, r_a, |load| {
        table(SLEWS, LOADS, Q_RISE_SLEW, 0.0, load)
    });
    // Less of the far part has followed by the middle of the edge (on a
    // wire this short nearly all of it has either way)
    let whole = c_a + 0.002;
    assert!(c_a / 2.0 < load_a.0 && load_a.0 <= load_a.1 * (1.0 + 1e-9));
    assert!(load_a.1 <= whole * (1.0 + 1e-9), "{load_a:?} of {whole}");
    let clock_to_q = table(SLEWS, LOADS, Q_RISE, 0.0, load_a.0);
    // The output's transition: the table's where the net loads it, and
    // a little slower for the tail through the wire
    let slew_q = leaves(c_a / 2.0, c_a / 2.0 + 0.002, r_a, load_a.1, |load| {
        table(SLEWS, LOADS, Q_RISE_SLEW, 0.0, load)
    });
    let at_table = table(SLEWS, LOADS, Q_RISE_SLEW, 0.0, load_a.1);
    assert!(
        slew_q > at_table && slew_q < 1.01 * at_table,
        "{slew_q} against {at_table}"
    );
    // Ohms times picofarads are picoseconds: the wire's time constant,
    // and the output's ramp through it
    let (wire_a, slew_a) = through(r_a * (c_a / 2.0 + 0.002) * 1e-3, slew_q);
    // The inverter's output falls into r1's data pin, which loads a
    // falling net with 1.9 fF
    let load_b = seen(c_b / 2.0, c_b / 2.0 + 0.0019, r_b, |load| {
        table(SLEWS, LOADS, Y_FALL_SLEW, slew_a, load)
    });
    let through_inverter = table(SLEWS, LOADS, Y_FALL, slew_a, load_b.0);
    let slew_y = leaves(c_b / 2.0, c_b / 2.0 + 0.0019, r_b, load_b.1, |load| {
        table(SLEWS, LOADS, Y_FALL_SLEW, slew_a, load)
    });
    let (wire_b, slew_d) = through(r_b * (c_b / 2.0 + 0.0019) * 1e-3, slew_y);
    // (the second wire is too short to slow the edge by anything a
    // number can hold)
    assert!(wire_a > 0.0 && wire_b > 0.0 && slew_d >= slew_y);
    let arrival = clock_to_q + wire_a + through_inverter + wire_b;
    // Falling data must be steady this long before the clock's sharp edge
    let setup = table(
        SLEWS,
        SLEWS,
        [[0.08, 0.10, 0.24], [0.07, 0.09, 0.23], [0.04, 0.06, 0.20]],
        0.0,
        slew_d,
    );

    let d1 = format!("U{}/D", r1.0);
    let found = end(&run.report.setup.ends, &d1);
    // The falling edge into r1 is the later one
    assert!(!found.rising, "{found:?}");
    {
        close(found.arrival_ps, arrival * 1e3, "arrival");
        close(found.required_ps, 10_000.0 - setup * 1e3, "required");
        close(
            found.slack_ps,
            10_000.0 - setup * 1e3 - arrival * 1e3,
            "slack",
        );
        // The path names every pin on the way
        let pins: Vec<&str> = found.path.iter().map(|step| step.pin.as_str()).collect();
        let (q0, inv) = (format!("U{}", r0.0), "U1");
        assert_eq!(
            pins,
            [
                format!("{q0}/CLK"),
                format!("{q0}/Q"),
                format!("{inv}/A"),
                format!("{inv}/Y"),
                d1.clone()
            ]
        );
        close(found.path[1].arrival_ps, clock_to_q * 1e3, "at Q");
        close(
            found.path[2].arrival_ps,
            (clock_to_q + wire_a) * 1e3,
            "at A",
        );
    }

    // The same data must not reach r1 before the edge that launched it
    // has been read: the earliest arrival against the hold time
    let hold = end(&run.report.hold.ends, &d1);
    assert!(hold.required_ps < 0.0, "{hold:?}");
    assert!(hold.slack_ps > 0.0 && hold.arrival_ps <= found.arrival_ps);
    assert_eq!(
        (hold.launch.as_str(), hold.capture.as_str()),
        ("clk", "clk")
    );

    // `d` comes a fifth of the period after the clock, `q` is needed a
    // fifth before the next edge
    let d0 = end(&run.report.setup.ends, &format!("U{}/D", r0.0));
    assert_eq!(d0.path[0].pin, "d");
    close(d0.path[0].arrival_ps, 2_000.0, "input delay");
    let out = end(&run.report.setup.ends, "q");
    close(out.required_ps, 8_000.0, "output required");
    assert_eq!(run.report.setup.ends.len(), 3);
    assert_eq!(run.report.setup.violations, 0);
    assert_eq!(run.report.unreached, 0);
    assert_eq!(run.report.looped, 0);
    assert_eq!(run.report.clocks[0].registers, 2);
    assert!(run.report.text().contains("Setup: worst slack"));
    assert_eq!(
        run.report.ends_csv().lines().count(),
        1 + run.report.setup.ends.len() + run.report.hold.ends.len()
    );
}

// A cell is taken as the ramp behind a resistor only where its tables
// say no more. A resistor's delay grows half as fast with its load as
// its transition (20% to 80%); a transistor that stays saturated for
// most of the edge has a delay that grows nearly as fast as the
// transition (0.83 of it for a steady current), and ends its edge
// sooner behind a wire than a resistor would. The library says which
// its cell is, by the two tables side by side.
#[test]
fn a_cell_whose_delay_grows_with_its_transition_is_no_resistor() {
    const Q_RISE_SLEW: [[f64; 3]; 3] = [
        [0.060, 0.360, 0.660],
        [0.070, 0.370, 0.670],
        [0.270, 0.570, 0.870],
    ];
    // The fixture's flip-flop: 0.04 ns more delay for 10 fF more, where
    // its transition has 0.30 ns more. Less than half: a resistor
    let fixture = library();
    // The same cell with 0.21 ns more delay for those 10 fF: 0.7 of what
    // its transition grows by
    let grown = LIBERTY.replacen(
        r#"values("0.30, 0.34, 0.38", "0.31, 0.35, 0.39", "0.4, 0.5, 0.6");"#,
        r#"values("0.30, 0.51, 0.72", "0.31, 0.52, 0.73", "0.4, 0.61, 0.82");"#,
        1,
    );
    assert_ne!(grown, LIBERTY);
    let saturated = import_liberty(&parse_liberty(&grown).expect("the library parses"), &[])
        .expect("the library imports")
        .0;

    // What r0's output is on net `a`, and the table's own value where
    // the net loads it (the delay table has no part in that)
    let on_a = |library: TechLibrary| {
        let (netlist, ..) = pair(&library);
        let run = time(netlist, library, &TimingConstraints::uniform(10_000.0));
        let net = run.design.nets.iter().position(|n| n.name == "a").unwrap();
        let terminals = Terminals::of(&run.design, &run.lef);
        let rules = rules();
        let model = WireModel::new(&run.design, &run.lef, &terminals, Some(&rules)).unwrap();
        let wires = net_wires(&run.design, &run.lef, &terminals, &model);
        let wire = wires[net].as_ref().expect("the net has a driver");
        let (ohm, pf) = (
            wire.branches[0].resistance_ohm,
            wire.branches[0].capacitance_ff / 1e3,
        );
        let slew = run.report.net_slew_ps[net].expect("the net has an edge");
        (slew.driver_ps, (ohm, pf))
    };
    let (as_resistor, wire) = on_a(fixture);
    let (as_it_is, same) = on_a(saturated);
    assert_eq!(wire, same, "the placement is the same");
    let (ohm, pf) = wire;
    let transition = |load: f64| table(SLEWS, LOADS, Q_RISE_SLEW, 0.0, load);
    let load = seen(pf / 2.0, pf / 2.0 + 0.002, ohm, transition);
    let at_table = transition(load.1) * 1e3;
    // The resistor's edge is the one worked out by hand
    let by_hand = leaves(pf / 2.0, pf / 2.0 + 0.002, ohm, load.1, transition) * 1e3;
    close(as_resistor, by_hand, "as a resistor");
    // Both are slower than the table says, for the tail the wire draws
    // out of the edge; the cell that is no resistor by less
    let (long_tail, short_tail) = (as_resistor - at_table, as_it_is - at_table);
    assert!(short_tail > 0.0, "{as_it_is} against {at_table}");
    assert!(
        short_tail < 0.8 * long_tail,
        "{short_tail} ps against {long_tail} ps over {at_table}"
    );
}

/// `d` into one flip-flop, timed with `constraints`: the run, the wire
/// from the port to the flip-flop (ohms, picofarads) and the name of the
/// flip-flop's data pin
fn one_input(constraints: TimingConstraints) -> (Timed, (f64, f64), String) {
    one_input_on(library(), constraints)
}

fn one_input_on(
    library: TechLibrary,
    constraints: TimingConstraints,
) -> (Timed, (f64, f64), String) {
    let mut netlist = GateNetlist::new("One".to_string(), library.name.clone());
    let clk = netlist.add_input("clk".to_string());
    netlist.clocks.push(clk);
    netlist.nets[clk.0 as usize].is_clock = true;
    let d = netlist.add_input("d".to_string());
    let q = netlist.add_output("q".to_string());
    let register = netlist.add_cell(Cell::new_seq(
        CellId(0),
        "demo_sc__dfxtp_1".to_string(),
        library.name.clone(),
        0.0,
        "one.r".to_string(),
        vec![d],
        vec![q],
        clk,
        None,
    ));
    netlist.rebuild_net_connectivity();
    fit_to_library(&mut netlist, &library).expect("the netlist fits the library");
    let run = time(netlist, library, &constraints);
    let terminals = Terminals::of(&run.design, &run.lef);
    let rules = rules();
    let model = WireModel::new(&run.design, &run.lef, &terminals, Some(&rules)).unwrap();
    let wires = net_wires(&run.design, &run.lef, &terminals, &model);
    let net = run.design.nets.iter().position(|n| n.name == "d").unwrap();
    let wire = wires[net].as_ref().expect("the port drives the net");
    assert_eq!(wire.branches.len(), 1);
    let wire = (
        wire.branches[0].resistance_ohm,
        wire.branches[0].capacitance_ff / 1e3,
    );
    assert!(wire.0 > 0.0 && wire.1 > 0.0);
    (run, wire, format!("U{}/D", register.0))
}

#[test]
fn an_input_is_as_sharp_and_as_late_as_what_drives_it() {
    // What the flip-flop's data pin loads a rising and a falling net
    // with, and how long before the clock each must be steady, by the
    // edge's transition time there (the clock's own edge is sharp)
    const PIN: [f64; 2] = [0.0021, 0.0019];
    const SETUP: [[[f64; 3]; 3]; 2] = [
        [[0.06, 0.08, 0.20], [0.05, 0.07, 0.19], [0.02, 0.04, 0.16]],
        [[0.08, 0.10, 0.24], [0.07, 0.09, 0.23], [0.04, 0.06, 0.20]],
    ];
    let edge_of = |end: &Endpoint| if end.rising { 0 } else { 1 };
    let check = |run: &Timed, pin: &str, at_port: f64, at_pin: f64, slew: f64, what: &str| {
        let found = end(&run.report.setup.ends, pin);
        let edge = edge_of(found);
        assert_eq!(found.path[0].pin, "d", "{what}");
        close(found.path[0].arrival_ps, at_port * 1e3, what);
        close(found.arrival_ps, at_pin * 1e3, what);
        let setup = table(SLEWS, SLEWS, SETUP[edge], 0.0, slew);
        close(found.required_ps, 10_000.0 - setup * 1e3, what);
    };

    // Nothing said: the port is a perfect source. Its edge is a clean
    // step a fifth of the period after the clock, and the wire's time
    // constant is all that shapes it
    let (ideal, (ohm, wire), pin) = one_input(TimingConstraints::uniform(10_000.0));
    let edge = edge_of(end(&ideal.report.setup.ends, &pin));
    let tau = ohm * (wire / 2.0 + PIN[edge]) * 1e-3;
    // A step through one time constant: half way after ln 2 of it, and
    // from a fifth to four fifths in ln 4
    let (step, step_slew) = (tau * 2.0_f64.ln(), tau * 4.0_f64.ln());
    check(&ideal, &pin, 2.0, 2.0 + step, step_slew, "ideal");
    assert_eq!(
        ideal.report.inputs,
        Inputs {
            ideal: 1,
            ..Default::default()
        }
    );
    assert!(!ideal.report.text().contains("Inputs:"));

    // An edge said to take 0.3 ns: as late at the port, slower at the pin
    let mut stated = TimingConstraints::uniform(10_000.0);
    stated.ports.insert(
        "d".to_string(),
        PortConstraint {
            input_transition_ps: Some(300.0),
            ..Default::default()
        },
    );
    let (stated, same, _) = one_input(stated);
    assert_eq!(same, (ohm, wire), "the placement is the same");
    let edge = edge_of(end(&stated.report.setup.ends, &pin));
    let tau = ohm * (wire / 2.0 + PIN[edge]) * 1e-3;
    let (through_wire, at_pin) = through(tau, 0.3);
    assert!(at_pin > 0.3 && through_wire > 0.0);
    check(&stated, &pin, 2.0, 2.0 + through_wire, at_pin, "stated");
    assert!(
        stated
            .report
            .text()
            .contains("Inputs: 1 with the edge they declare.\n"),
        "{}",
        stated.report.text()
    );

    // A buffer of the library outside the design: its edge is the one
    // its tables give with this net for its load, and it comes later
    // than the port's delay says by what the net adds to the buffer's
    // delay with nothing to drive (which is part of the port's delay)
    const X_DELAY: [[[f64; 3]; 3]; 2] = [
        [[0.03, 0.07, 0.11], [0.05, 0.10, 0.15], [0.2, 0.3, 0.4]],
        [[0.03, 0.06, 0.09], [0.04, 0.07, 0.10], [0.2, 0.3, 0.4]],
    ];
    const X_SLEW: [[[f64; 3]; 3]; 2] = [
        [
            [0.060, 0.360, 0.660],
            [0.070, 0.370, 0.670],
            [0.270, 0.570, 0.870],
        ],
        [
            [0.050, 0.350, 0.650],
            [0.060, 0.360, 0.660],
            [0.260, 0.560, 0.860],
        ],
    ];
    let driven =
        TimingConstraints::uniform(10_000.0).with_driving_cell(Some("demo_sc__buf_1".to_string()));
    let (driven, same, _) = one_input(driven);
    assert_eq!(same, (ohm, wire), "the placement is the same");
    let edge = edge_of(end(&driven.report.setup.ends, &pin));
    let (near, far) = (wire / 2.0, wire / 2.0 + PIN[edge]);
    let transition = |load: f64| table(SLEWS, LOADS, X_SLEW[edge], 0.0, load);
    let load = seen(near, far, ohm, transition);
    let added = table(SLEWS, LOADS, X_DELAY[edge], 0.0, load.0)
        - table(SLEWS, LOADS, X_DELAY[edge], 0.0, 0.0);
    let at_port = leaves(near, far, ohm, load.1, transition);
    let (through_wire, at_pin) = through(ohm * far * 1e-3, at_port);
    // Tens of picoseconds of edge and several of delay where the perfect
    // source had next to none
    assert!(added > 0.005 && at_port > 0.05, "{added} {at_port}");
    assert!(at_port > 100.0 * step_slew, "{at_port} against {step_slew}");
    check(
        &driven,
        &pin,
        2.0 + added,
        2.0 + added + through_wire,
        at_pin,
        "driven",
    );

    assert!(
        driven
            .report
            .text()
            .contains("Inputs: 1 driven by a demo_sc__buf_1.\n"),
        "{}",
        driven.report.text()
    );

    // A port that says how sharp it is keeps its word beside a driving
    // cell
    let mut both =
        TimingConstraints::uniform(10_000.0).with_driving_cell(Some("demo_sc__buf_1".to_string()));
    both.ports.insert(
        "d".to_string(),
        PortConstraint {
            input_transition_ps: Some(300.0),
            ..Default::default()
        },
    );
    let (both, _, _) = one_input(both);
    let (one, other) = (
        end(&both.report.setup.ends, &pin),
        end(&stated.report.setup.ends, &pin),
    );
    close(one.arrival_ps, other.arrival_ps, "a stated edge wins");
    close(one.required_ps, other.required_ps, "a stated edge wins");

    // A cell that is no buffer or inverter cannot stand for the driver
    let library = library();
    let refused =
        skalp_lir::pdk_netlist::driving_pins(&library, "demo_sc__nand2_1").expect_err("two inputs");
    assert!(refused.contains("one of each"), "{refused}");
}

/// Three clocks: `clk_div` is made from `clk`, `aux_clk` is unrelated
const LINK: &str = r#"
entity Link<'fast: 200MHz, 'slow: 'fast / 2, 'aux: 12.5MHz> {
    in clk: clock<'fast>
    in clk_div: clock<'slow>
    in aux_clk: clock<'aux>
    in rst: reset
    in d: bit[8]<'fast> @ { input_delay: 0.5ns..2ns }
    in mode: bit[2] @ { static }
    in a: bit<'aux>
    out q: bit[8]<'slow> @ { output_delay: 3ns }
    out flag: bit<'aux>

    constraint timing { io_delay: 25% }
}

impl Link {
    signal stage: bit[8]<'fast> = 0
    signal held: bit[8]<'slow> = 0
    signal seen: bit<'aux> = 0

    on(clk.rise) {
        if (rst) {
            stage = 0
        } else if (mode == 1) {
            stage = d + 1
        } else {
            stage = d
        }
    }
    on(clk_div.rise) {
        held = stage
    }
    on(aux_clk.rise) {
        seen = a
    }
    q = held
    flag = seen
}
"#;

// A library may state its transition times as the time measured
// between its two thresholds divided by a factor
// (`slew_derate_from_library`; gf180mcu measures from 30% to 70% and
// divides by 0.5). Its tables are read with such figures, so an edge a
// wire has shaped is stated the same way before a table is read with it.
#[test]
fn a_transition_time_is_stated_as_the_library_states_its_own() {
    const PIN: [f64; 2] = [0.0021, 0.0019];
    const SETUP: [[[f64; 3]; 3]; 2] = [
        [[0.06, 0.08, 0.20], [0.05, 0.07, 0.19], [0.02, 0.04, 0.16]],
        [[0.08, 0.10, 0.24], [0.07, 0.09, 0.23], [0.04, 0.06, 0.20]],
    ];
    // The fixture's wire is short, and its time constant a few
    // picoseconds: a factor of a hundredth makes what it does to an edge
    // count in the flip-flop's setup time
    const FACTOR: f64 = 0.01;
    // The file says it, and the fixture, which does not, is read as before
    assert_eq!(library().slew_derate, None);
    let said = LIBERTY.replacen(
        "slew_lower_threshold_pct_rise",
        "slew_derate_from_library : 0.01;\n    slew_lower_threshold_pct_rise",
        1,
    );
    assert_ne!(said, LIBERTY);
    let derated = import_liberty(&parse_liberty(&said).expect("the library parses"), &[])
        .expect("the library imports")
        .0;
    assert_eq!(derated.slew_derate, Some(FACTOR));
    assert_eq!(derated.slew_thresholds, Some((0.2, 0.8)));

    let edge_of = |end: &Endpoint| if end.rising { 0 } else { 1 };
    let check = |run: &Timed, pin: &str, at_pin: f64, slew: f64, what: &str| {
        let found = end(&run.report.setup.ends, pin);
        close(found.arrival_ps, at_pin * 1e3, what);
        let setup = table(SLEWS, SLEWS, SETUP[edge_of(found)], 0.0, slew);
        close(found.required_ps, 10_000.0 - setup * 1e3, what);
    };
    let required = |run: &Timed, pin: &str| end(&run.report.setup.ends, pin).required_ps;

    // A perfect source: the step comes through the wire's time constant
    // as on any library, half way after ln 2 of it, and takes ln 4 of it
    // from a fifth to four fifths. This library states that as a hundred
    // times as much, and the flip-flop's setup time is read there
    let (ideal, (ohm, wire), pin) =
        one_input_on(derated.clone(), TimingConstraints::uniform(10_000.0));
    let edge = edge_of(end(&ideal.report.setup.ends, &pin));
    let tau = ohm * (wire / 2.0 + PIN[edge]) * 1e-3;
    let measured = tau * 4.0_f64.ln();
    check(
        &ideal,
        &pin,
        2.0 + tau * 2.0_f64.ln(),
        measured / FACTOR,
        "ideal",
    );
    // On the fixture as it is, the measured time itself. The two are
    // much further apart than `close` allows for
    let (plain, same, _) = one_input(TimingConstraints::uniform(10_000.0));
    assert_eq!(same, (ohm, wire), "the placement is the same");
    check(&plain, &pin, 2.0 + tau * 2.0_f64.ln(), measured, "plain");
    let apart = required(&plain, &pin) - required(&ideal, &pin);
    assert!(apart > 0.5, "{apart} ps");

    // An edge said to take 0.3 ns is said as the library says its own:
    // 0.003 ns between the thresholds. It goes through the wire as that
    // edge, and what comes out is stated again (so short a wire leaves
    // it as it was: this agrees with the hand's figure on either reading)
    let mut stated = TimingConstraints::uniform(10_000.0);
    stated.ports.insert(
        "d".to_string(),
        PortConstraint {
            input_transition_ps: Some(300.0),
            ..Default::default()
        },
    );
    let (stated, same, _) = one_input_on(derated, stated);
    assert_eq!(same, (ohm, wire), "the placement is the same");
    let edge = edge_of(end(&stated.report.setup.ends, &pin));
    let tau = ohm * (wire / 2.0 + PIN[edge]) * 1e-3;
    let (through_wire, measured) = through(tau, 0.3 * FACTOR);
    check(
        &stated,
        &pin,
        2.0 + through_wire,
        measured / FACTOR,
        "stated",
    );
}

// A pin's capacitance moves with the state of the cell's other pins,
// and a library may give the range it moves in
// (`rise_capacitance_range`, `fall_capacitance_range`; IHP's sg13g2
// does, for every pin). The latest data is then timed against the most
// the pins on its nets can be, the earliest against the least: with the
// one figure between them, setup slack on IHP's ALU was 0.45 ns better
// than OpenSTA's on the same wires.
#[test]
fn a_pin_with_a_range_of_capacitance_is_timed_at_both_ends_of_it() {
    const PIN: [f64; 2] = [0.0021, 0.0019];
    // (least, most) on a rising and on a falling net, in pF
    const RANGE: [(f64, f64); 2] = [(0.0002, 0.0300), (0.0001, 0.0250)];
    let said = LIBERTY.replacen(
        "rise_capacitance : 0.0021;",
        "rise_capacitance : 0.0021;\n            rise_capacitance_range (0.0002, 0.0300);\n            \
         fall_capacitance_range (0.0001, 0.0250);",
        1,
    );
    assert_ne!(said, LIBERTY);
    let ranged = import_liberty(&parse_liberty(&said).expect("the library parses"), &[])
        .expect("the library imports")
        .0;
    let flop = ranged.get_cell("demo_sc__dfxtp_1").unwrap();
    let tables = flop.tables.as_ref().unwrap();
    assert_eq!(tables.pin_capacitance_ff["D"], (2.1, 1.9));
    for (found, said) in tables.pin_capacitance_range_ff["D"].iter().zip(RANGE) {
        close(found.0, said.0 * 1e3, "the least");
        close(found.1, said.1 * 1e3, "the most");
    }
    assert!(!tables.pin_capacitance_range_ff.contains_key("CLK"));
    // The limits on a net are kept with the most the pin can be
    close(
        flop.drive.as_ref().unwrap().pin_capacitance_ff["D"],
        30.0,
        "for the limits",
    );
    let plain_flop = library();
    let plain_flop = plain_flop.get_cell("demo_sc__dfxtp_1").unwrap();
    assert!(plain_flop
        .tables
        .as_ref()
        .unwrap()
        .pin_capacitance_range_ff
        .is_empty());
    assert_eq!(
        plain_flop.drive.as_ref().unwrap().pin_capacitance_ff["D"],
        2.0
    );

    // A perfect source into the flip-flop through one wire: the step is
    // half way there after ln 2 of the wire's time constant, which the
    // pin at its far end is part of
    let edge_of = |end: &Endpoint| if end.rising { 0 } else { 1 };
    let (plain, (ohm, wire), pin) = one_input(TimingConstraints::uniform(10_000.0));
    let (ranged, same, _) = one_input_on(ranged, TimingConstraints::uniform(10_000.0));
    assert_eq!(same, (ohm, wire), "the placement is the same");
    let after = |pin_pf: f64| ohm * (wire / 2.0 + pin_pf) * 2.0_f64.ln();
    let ends = |run: &Timed| -> [(f64, usize); 2] {
        let setup = end(&run.report.setup.ends, &pin);
        let hold = end(&run.report.hold.ends, &pin);
        [
            (setup.arrival_ps, edge_of(setup)),
            (hold.arrival_ps, edge_of(hold)),
        ]
    };
    let [(late, late_edge), (early, early_edge)] = ends(&plain);
    // When the edge leaves the port, by the run that has one figure
    let leaves = [late - after(PIN[late_edge]), early - after(PIN[early_edge])];
    let [(late, late_edge), (early, early_edge)] = ends(&ranged);
    close(late, leaves[0] + after(RANGE[late_edge].1), "the latest");
    close(
        early,
        leaves[1] + after(RANGE[early_edge].0),
        "the earliest",
    );
    // and the two runs are apart by more than `close` allows for
    assert!(after(RANGE[late_edge].1) - after(PIN[late_edge]) > 0.01);
    assert!(after(PIN[early_edge]) - after(RANGE[early_edge].0) > 0.01);
}

#[test]
fn each_path_is_checked_against_the_clocks_at_its_two_ends() {
    let run = time_source(LINK);
    let periods: Vec<(&str, f64)> = run
        .report
        .clocks
        .iter()
        .map(|c| (c.name.as_str(), c.period_ps))
        .collect();
    assert_eq!(
        periods,
        [
            ("aux_clk", 80_000.0),
            ("clk", 5_000.0),
            ("clk_div", 10_000.0)
        ]
    );
    let registers: Vec<usize> = run.report.clocks.iter().map(|c| c.registers).collect();
    assert_eq!(registers, [1, 8, 8]);

    let setup = &run.report.setup.ends;
    let hold = &run.report.hold.ends;
    let mut crossings = 0;
    for end in setup {
        let starts_at = end.path.first().expect("every path is traced");
        let from_port = !starts_at.pin.contains('/');
        match (end.launch.as_str(), end.capture.as_str()) {
            // `d` changes up to 2 ns after `clk`
            ("clk", "clk") if from_port => {
                assert!(starts_at.pin.starts_with("d["), "{end:?}");
                close(starts_at.arrival_ps, 2_000.0, "latest input");
                assert!(end.required_ps > 4_500.0 && end.required_ps < 5_000.0);
            }
            // From the fast clock to the one made from it: the next edge
            // of the slow clock is one fast period away
            ("clk", "clk_div") => {
                crossings += 1;
                assert!(starts_at.pin.ends_with("/CLK"), "{end:?}");
                assert!(
                    end.required_ps > 4_500.0 && end.required_ps < 5_000.0,
                    "{end:?}"
                );
            }
            // `q` is needed 3 ns before the slow clock's next edge
            ("clk_div", "clk_div") => {
                assert!(end.pin.starts_with("q["), "{end:?}");
                close(end.required_ps, 7_000.0, "output required");
            }
            // The entity's default: a quarter of the period on each side
            ("aux_clk", "aux_clk") if from_port => {
                assert_eq!(starts_at.pin, "a");
                close(starts_at.arrival_ps, 20_000.0, "default input delay");
            }
            ("aux_clk", "aux_clk") => {
                assert_eq!(end.pin, "flag");
                close(end.required_ps, 60_000.0, "default output delay");
            }
            // `rst` has no domain: timed against the clock it reaches
            ("clk", "clk") => panic!("no register of clk reads another: {end:?}"),
            other => panic!("nothing is timed between unrelated clocks: {other:?} {end:?}"),
        }
        // A port that never changes starts no path
        assert!(
            end.path.iter().all(|step| !step.pin.starts_with("mode")),
            "{end:?}"
        );
    }
    assert_eq!(crossings, 8);
    // The earliest `d` is 0.5 ns after the clock
    let early = hold
        .iter()
        .find(|end| end.path.first().is_some_and(|s| s.pin.starts_with("d[")))
        .expect("a hold check of a path from d");
    close(early.path[0].arrival_ps, 500.0, "earliest input");
    // Data from the fast clock must not reach the slow clock's register
    // before the edge that launched it
    let crossing = hold
        .iter()
        .find(|end| end.launch == "clk" && end.capture == "clk_div")
        .expect("a hold check from clk to clk_div");
    assert!(crossing.required_ps.abs() < 200.0, "{crossing:?}");
    assert_eq!(run.report.unreached, 0);
}

const EXCEPTIONS: &str = r#"
entity Acc<'clk: 100MHz> {
    in clk: clock<'clk>
    in rst: reset
    in a: bit[4]
    in b: bit[4]
    in cfg: bit[2]
    out q: bit[8]
    out c: bit[2]
    out m: bit[4]
}

impl Acc {
    signal a_r: bit[4] = 0
    MULTICYCLE
    signal prod: bit[8] = 0
    FALSE_PATH
    signal cfg_r: bit[2] = 0
    MAX_DELAY
    signal sum: bit[4] = 0

    on(clk.rise) {
        if (rst) {
            a_r = 0
            prod = 0
            cfg_r = 0
            sum = 0
        } else {
            a_r = a
            prod = a_r * b
            cfg_r = cfg
            sum = a_r ^ b
        }
    }
    q = prod
    c = cfg_r
    m = sum
}
"#;

/// Required times of the setup checks at flip-flop data pins, by the
/// register each flip-flop is of
fn required_by_register(run: &Timed) -> Vec<(String, f64)> {
    let mut found = Vec::new();
    for end in &run.report.setup.ends {
        let Some((instance, _)) = end.pin.split_once('/') else {
            continue;
        };
        let index: usize = instance[1..].parse().expect("an instance is U<number>");
        let cell = &run.netlist.cells[index];
        let net = &run.netlist.nets[cell.outputs[0].0 as usize].name;
        found.push((net.clone(), end.required_ps));
    }
    found
}

#[test]
fn a_registers_exception_changes_what_its_paths_are_checked_against() {
    let plain = EXCEPTIONS
        .replace("MULTICYCLE", "")
        .replace("FALSE_PATH", "")
        .replace("MAX_DELAY", "");
    let excepted = EXCEPTIONS
        .replace("MULTICYCLE", "#[multicycle(2)]")
        .replace("FALSE_PATH", "#[false_path]")
        .replace("MAX_DELAY", "#[max_delay(3.5ns)]");
    let (plain, excepted) = (time_source(&plain), time_source(&excepted));
    let of = |run: &Timed, register: &str| -> Vec<f64> {
        required_by_register(run)
            .into_iter()
            // A register a port reads is named after the port
            .filter(|(net, _)| net.starts_with(register))
            .map(|(_, required)| required)
            .collect()
    };
    // One period, less the flip-flop's setup time: `prod` is read by
    // `q`, `cfg_r` by `c` and `sum` by `m`
    for register in ["q[", "c[", "m[", "a_r["] {
        let required = of(&plain, register);
        assert!(
            !required.is_empty(),
            "{register}: {:?}",
            required_by_register(&plain)
        );
        for ps in required {
            assert!(ps > 9_500.0 && ps < 10_000.0, "{register}: {ps}");
        }
    }
    // Two periods
    let prod = of(&excepted, "q[");
    assert_eq!(prod.len(), 8);
    assert!(
        prod.iter().all(|ps| *ps > 19_500.0 && *ps < 20_000.0),
        "{prod:?}"
    );
    // Not checked at all, for setup or for hold
    assert_eq!(of(&excepted, "c["), Vec::<f64>::new());
    assert_eq!(
        excepted.report.hold.ends.len() + 2,
        plain.report.hold.ends.len()
    );
    // 3.5 ns from the clock edge, whatever the period
    let sum = of(&excepted, "m[");
    assert_eq!(sum.len(), 4);
    assert!(
        sum.iter().all(|ps| *ps > 3_000.0 && *ps < 3_500.0),
        "{sum:?}"
    );
    // And the register beside them as before
    assert_eq!(of(&excepted, "a_r["), of(&plain, "a_r["));
    // A register left out on purpose is not one that nothing reaches
    assert_eq!(excepted.report.unreached, 0);
}

const DIVIDED: &str = r#"
entity Div<'fast: 200MHz, 'slow: 'fast / 2> {
    in clk: clock<'fast>
    in rst: reset
    in d: bit[4]<'fast>
    out q: bit[4]
}
impl Div {
    signal half: clock<'slow>
    signal toggle: bit = 0
    signal stage: bit[4]<'fast> = 0
    signal held: bit[4] = 0
    signal back: bit[4]<'fast> = 0
    on(clk.rise) {
        if (rst) {
            toggle = 0
        } else {
            toggle = !toggle
        }
        stage = d
        back = held
    }
    half = toggle as clock
    on(half.rise) {
        held = stage
    }
    q = back
}
"#;

#[test]
fn a_clock_a_register_makes_times_the_registers_it_clocks() {
    let run = time_source(DIVIDED);
    let clocks: Vec<(&str, f64, usize)> = run
        .report
        .clocks
        .iter()
        .map(|c| (c.name.as_str(), c.period_ps, c.registers))
        .collect();
    // The divider and the eight registers of `clk`; four of `half`
    assert_eq!(clocks, [("clk", 5_000.0, 9), ("half", 10_000.0, 4)]);
    let between = |launch: &str, capture: &str| -> Vec<&Endpoint> {
        run.report
            .setup
            .ends
            .iter()
            .filter(|end| end.launch == launch && end.capture == capture)
            .collect()
    };
    // Both ways the nearest pair of edges is one fast period apart
    for (launch, capture) in [("clk", "half"), ("half", "clk")] {
        let ends = between(launch, capture);
        assert_eq!(ends.len(), 4, "{launch} to {capture}");
        for end in ends {
            assert!(
                end.required_ps > 4_500.0 && end.required_ps < 5_000.0,
                "{end:?}"
            );
        }
    }
    assert_eq!(run.report.unreached, 0);
}

#[test]
fn the_estimated_wires_are_written_for_other_tools() {
    let run = time_source(LINK);
    let terminals = Terminals::of(&run.design, &run.lef);
    let rules = rules();
    let model = WireModel::new(&run.design, &run.lef, &terminals, Some(&rules)).unwrap();
    let spef = asic::spef::write_spef(&run.design, &run.lef, &model);
    let wires = net_wires(&run.design, &run.lef, &terminals, &model);

    // One net per wire, with the wire's capacitance
    let mut nets = 0;
    let mut sections = spef.split("\n*D_NET ");
    let header = sections.next().unwrap();
    for unit in ["*T_UNIT 1 PS", "*C_UNIT 1 FF", "*R_UNIT 1 OHM"] {
        assert!(header.contains(unit), "{header}");
    }
    for section in sections {
        nets += 1;
        let mut lines = section.lines();
        let mut first = lines.next().unwrap().split_whitespace();
        let (name, total): (&str, f64) = (
            first.next().unwrap(),
            first.next().unwrap().parse().unwrap(),
        );
        let index = run
            .design
            .nets
            .iter()
            .position(|net| net.name == name)
            .unwrap_or_else(|| panic!("net `{name}`"));
        let wire = wires[index].as_ref().expect("a net written has a wire");
        assert!((total - wire.capacitance_ff()).abs() < 1e-5, "{name}");
        let part = |from: &str, to: &str| -> Vec<&str> {
            let body = section.split_once(from).unwrap().1;
            body.split_once(to).unwrap().0.lines().skip(1).collect()
        };
        // Every pin of the net, exactly one driving it
        let pins = part("*CONN", "*CAP");
        assert_eq!(pins.len(), run.design.nets[index].pins.len(), "{name}");
        let drivers = pins
            .iter()
            .filter(|line| {
                line.starts_with("*P ") && line.ends_with(" I")
                    || line.ends_with(" O") && line.starts_with("*I ")
            })
            .count();
        assert_eq!(drivers, 1, "{name}: {pins:?}");
        // Capacitance at the pins adds up to the net's; a resistor per
        // connection
        let at_pins: f64 = part("*CAP", "*RES")
            .iter()
            .map(|line| line.rsplit(' ').next().unwrap().parse::<f64>().unwrap())
            .sum();
        assert!((at_pins - total).abs() < 1e-4, "{name}");
        assert_eq!(part("*RES", "*END").len(), wire.branches.len(), "{name}");
    }
    assert_eq!(nets, wires.iter().flatten().count());
    assert!(nets > 20);
}

#[test]
fn a_design_with_drawn_wires_is_timed_with_them() {
    use skalp_place_route::asic::wiring::{wire, WiringOptions};
    let run = time_source(LINK);
    let routed = route(&run.design, &run.lef, &RouteOptions::default()).expect("the design routes");
    let wired = wire(&run.design, &run.lef, &routed, &WiringOptions::default())
        .expect("the wires are drawn");
    assert!(wired.unrouted.is_empty() && wired.violations.is_empty());
    let rules = rules();
    let options = TimingOptions {
        rules: Some(&rules),
        paths: usize::MAX,
        propagated: false,
        hold_short_of_ps: None,
        ..Default::default()
    };
    let time = |wired| {
        match wired {
            Some(wired) => asic::time_wired(
                &run.netlist,
                &run.library,
                &run.lef,
                &run.design,
                &routed,
                wired,
                &run.constraints,
                &options,
            ),
            None => asic::time_routed(
                &run.netlist,
                &run.library,
                &run.lef,
                &run.design,
                &routed,
                &run.constraints,
                &options,
            ),
        }
        .expect("the design is timed")
        .expect("the design has a clock")
    };
    let (report, global) = (time(Some(&wired)), time(None));
    assert!(report.drawn && report.routed && global.routed && !global.drawn);
    assert!(report.text().starts_with("Timing after detailed routing\n"));
    assert!(report.text().contains("wires are as they are drawn"));
    assert_eq!(report.unreached, 0);
    assert_eq!(report.setup.ends.len(), global.setup.ends.len());
    // Other wires, other figures
    assert_ne!(report.setup.worst_ps, global.setup.worst_ps);

    // Every net's drawn wire, measured from what was drawn
    let laid = wired.wires(&run.design, &run.lef);
    let dbu = run.design.dbu as f64;
    let layer_of = |name: &str| run.lef.layers.iter().position(|l| l.name == name).unwrap();
    let mut nets = 0;
    for ((net, wiring), laid) in run.design.nets.iter().zip(&wired.nets).zip(&laid) {
        let Some(wiring) = wiring else {
            assert!(laid.is_none(), "{}", net.name);
            continue;
        };
        let laid = laid
            .as_ref()
            .unwrap_or_else(|| panic!("{} is weighed", net.name));
        nets += 1;
        // Its pins, the driver first, each once
        let mut ends = laid.ends.clone();
        ends.sort_unstable();
        assert_eq!(
            ends,
            (0..net.pins.len()).collect::<Vec<_>>(),
            "{}",
            net.name
        );
        // A tree from the driver: every other point is led to once, from
        // a point led to before
        let points = laid.ends.len() + laid.joints;
        assert_eq!(laid.links.len(), points - 1, "{}", net.name);
        let mut reached = vec![false; points];
        reached[0] = true;
        for link in &laid.links {
            assert!(reached[link.from] && !reached[link.to], "{}", net.name);
            reached[link.to] = true;
        }
        // Each via's cut once at most, and one at least below every pin
        // of a cell
        let cut = |via: usize| {
            run.lef.layers[layer_of(wired.via_layer(via))]
                .cut_above
                .as_ref()
                .unwrap()
                .resistance_ohm
        };
        let all_cuts: f64 = wiring.vias.iter().map(|via| cut(via.via)).sum();
        let on_the_way: f64 = laid.links.iter().map(|link| link.via_ohm).sum();
        assert!(on_the_way <= all_cuts + 1e-9, "{}", net.name);
        assert!(on_the_way > 0.0, "{}", net.name);
        // Nothing hangs on the tree that leads nowhere: every point that
        // is no pin is on the way to another (a piece's metal beyond its
        // ends is the piece's, and its resistance is on the way)
        for point in laid.ends.len()..points {
            assert!(
                laid.links.iter().any(|link| link.from == point),
                "{}: point {point} leads nowhere",
                net.name
            );
        }
        // The wire the pieces drawn cover on their tracks, and for every
        // piece between two points what it is drawn beyond its ends:
        // half its layer's width at each. Nothing for the vias' pads
        // and the patches.
        let mut tracks: std::collections::BTreeMap<(usize, i64), Vec<(i64, i64)>> =
            Default::default();
        for segment in &wiring.segments {
            let (at, a, b) = if segment.from.1 == segment.to.1 {
                (segment.from.1, segment.from.0, segment.to.0)
            } else {
                (segment.from.0, segment.from.1, segment.to.1)
            };
            tracks
                .entry((segment.layer, at))
                .or_default()
                .push((a.min(b), a.max(b)));
        }
        let mut drawn = 0i64;
        for spans in tracks.values_mut() {
            spans.sort_unstable();
            let mut end = i64::MIN;
            for &(lo, hi) in spans.iter() {
                if hi > end {
                    drawn += hi - lo.max(end);
                    end = hi;
                }
            }
        }
        let pieces = || laid.links.iter().flat_map(|link| &link.runs);
        let weighed: i64 = pieces().map(|piece| (piece.to - piece.from).abs()).sum();
        let ends: i64 = pieces()
            .map(|piece| 2 * (run.design.to_dbu(run.lef.layers[piece.layer].width) / 2))
            .sum();
        assert!(ends > 0, "{}", net.name);
        assert_eq!(
            weighed,
            drawn + ends,
            "{}: {} um weighed, {} um drawn",
            net.name,
            weighed as f64 / dbu,
            drawn as f64 / dbu
        );
    }
    assert!(nets > 20);
}

#[test]
fn a_routed_design_is_timed_with_the_wires_its_routes_lay() {
    let run = time_source(LINK);
    let routed = route(&run.design, &run.lef, &RouteOptions::default()).expect("the design routes");
    let rules = rules();
    let options = TimingOptions {
        rules: Some(&rules),
        paths: usize::MAX,
        propagated: false,
        hold_short_of_ps: None,
        ..Default::default()
    };
    let report = asic::time_routed(
        &run.netlist,
        &run.library,
        &run.lef,
        &run.design,
        &routed,
        &run.constraints,
        &options,
    )
    .expect("the routed design is timed")
    .expect("the design has a clock");

    // The same checks at the same ends as before routing, now on the
    // routed wires
    assert!(report.routed && !run.report.routed);
    assert!(report.text().starts_with("Timing after global routing\n"));
    assert!(run.report.text().starts_with("Timing after placement\n"));
    assert_eq!(report.unreached, 0);
    let sorted = |ends: &[Endpoint]| {
        let mut names: Vec<String> = names(ends).into_iter().map(String::from).collect();
        names.sort();
        names
    };
    assert_eq!(sorted(&report.setup.ends), sorted(&run.report.setup.ends));
    assert_eq!(sorted(&report.hold.ends), sorted(&run.report.hold.ends));

    // Each wire's resistance is that of its pieces, by their layers'
    // sheet resistance and width, and of its vias
    let terminals = Terminals::of(&run.design, &run.lef);
    let laid = routed.wires(&run.design, &run.lef, &terminals);
    let model =
        WireModel::with_wires(&run.design, &run.lef, &terminals, Some(&rules), &laid).unwrap();
    let wires = model.laid_wires(&laid);
    let dbu = run.design.dbu as f64;
    let (mut with_vias, mut with_joints) = (0, 0);
    for ((net, laid), wire) in run.design.nets.iter().zip(&laid).zip(&wires) {
        let (Some(laid), Some(wire)) = (laid, wire) else {
            assert!(laid.is_none() && wire.is_none(), "{}", net.name);
            continue;
        };
        assert_eq!(wire.ends, laid.ends, "{}", net.name);
        assert_eq!(wire.joints, laid.joints, "{}", net.name);
        assert_eq!(wire.branches.len(), laid.links.len(), "{}", net.name);
        for (branch, link) in wire.branches.iter().zip(&laid.links) {
            assert_eq!((branch.from, branch.to), (link.from, link.to));
            let ohm: f64 = link.via_ohm
                + link
                    .runs
                    .iter()
                    .map(|piece| {
                        let layer = &run.lef.layers[piece.layer];
                        piece.weight * (piece.to - piece.from).abs() as f64 / dbu
                            * layer.sheet_resistance
                            / layer.width
                    })
                    .sum::<f64>();
            close(branch.resistance_ohm, ohm, &net.name);
            // Wire has capacitance, a via is taken to have none
            assert_eq!(
                branch.capacitance_ff > 0.0,
                link.runs.iter().any(|piece| piece.from != piece.to),
                "{}: {link:?}",
                net.name
            );
        }
        with_vias += usize::from(laid.links.iter().any(|link| link.via_ohm > 0.0));
        with_joints += usize::from(laid.joints > 0);
    }
    // The cells' pins are on li1 and routes start on met1: every net
    // goes through contacts, and has points that are no pin
    assert!(with_vias > 20 && with_joints > 20);

    // Written for other tools: every point of a wire a node of its net,
    // the capacitance at the nodes adding up to the net's, a resistor
    // for every connection
    let spef = asic::spef::write_routed_spef(&run.design, &wires);
    let mut nets = 0;
    for section in spef.split("\n*D_NET ").skip(1) {
        nets += 1;
        let mut first = section.lines().next().unwrap().split_whitespace();
        let (name, total): (&str, f64) = (
            first.next().unwrap(),
            first.next().unwrap().parse().unwrap(),
        );
        let index = run
            .design
            .nets
            .iter()
            .position(|net| net.name == name)
            .unwrap_or_else(|| panic!("net `{name}`"));
        let wire = wires[index].as_ref().expect("a net written has a wire");
        let part = |from: &str, to: &str| -> Vec<&str> {
            let body = section.split_once(from).unwrap().1;
            body.split_once(to).unwrap().0.lines().skip(1).collect()
        };
        assert_eq!(part("*CONN", "*CAP").len(), wire.ends.len(), "{name}");
        let nodes = part("*CAP", "*RES");
        assert_eq!(nodes.len(), wire.ends.len() + wire.joints, "{name}");
        for joint in 1..=wire.joints {
            assert!(
                nodes
                    .iter()
                    .any(|line| line.split(' ').nth(1) == Some(&format!("{name}:{joint}"))),
                "{name}:{joint} in {nodes:?}"
            );
        }
        let at_nodes: f64 = nodes
            .iter()
            .map(|line| line.rsplit(' ').next().unwrap().parse::<f64>().unwrap())
            .sum();
        assert!((at_nodes - total).abs() < 1e-4, "{name}");
        assert!((total - wire.capacitance_ff()).abs() < 1e-5, "{name}");
        assert_eq!(part("*RES", "*END").len(), wire.branches.len(), "{name}");
    }
    assert_eq!(nets, wires.iter().flatten().count());

    // The contacts and vias are resistance that the estimate before
    // routing does not have: more of it on the routed wires in all
    let before: f64 = net_wires(
        &run.design,
        &run.lef,
        &terminals,
        &WireModel::new(&run.design, &run.lef, &terminals, Some(&rules)).unwrap(),
    )
    .iter()
    .flatten()
    .flat_map(|wire| &wire.branches)
    .map(|branch| branch.resistance_ohm)
    .sum();
    let after: f64 = wires
        .iter()
        .flatten()
        .flat_map(|wire| &wire.branches)
        .map(|branch| branch.resistance_ohm)
        .sum();
    assert!(after > before, "{after} against {before}");
}

#[test]
fn the_library_gives_what_timing_reads() {
    use skalp_lir::tech_library::{ArcSense, CheckKind};
    let library = library();
    // Transitions are measured between 20% and 80% of the swing
    assert_eq!(library.slew_thresholds, Some((0.2, 0.8)));

    // A pin's load on a rising and on a falling net, in femtofarads
    let plain = library.get_cell("demo_sc__dfxtp_1").unwrap();
    let tables = plain.tables.as_ref().unwrap();
    assert_eq!(tables.pin_capacitance_ff["D"], (2.1, 1.9));
    assert_eq!(tables.pin_capacitance_ff["CLK"], (2.0, 2.0));
    let kinds: Vec<CheckKind> = tables.checks.iter().map(|c| c.kind).collect();
    assert_eq!(kinds, [CheckKind::Setup, CheckKind::Hold]);
    // Against the clock's transition, then the data's: 0.06 ns at the
    // first point of both, 0.08 at the data's second
    let setup = tables.checks[0].rise_constraint.as_ref().unwrap();
    assert_eq!(setup.at(10.0, 10.0), 60.0);
    assert_eq!(setup.at(10.0, 100.0), 80.0);
    assert_eq!(setup.at(100.0, 10.0), 50.0);

    // An asynchronous reset pulls the output low like a gate's input, and
    // its release is checked against the clock
    let reset = library.get_cell("demo_sc__dfrtp_1").unwrap();
    let tables = reset.tables.as_ref().unwrap();
    let clear = tables
        .delays
        .iter()
        .find(|arc| arc.from == "RESET_B")
        .expect("the reset's arc");
    assert_eq!((clear.sense, clear.clock_rising), (ArcSense::Same, None));
    assert!(clear.cell_fall.is_some() && clear.cell_rise.is_none());
    let on_reset: Vec<CheckKind> = tables
        .checks
        .iter()
        .filter(|c| c.pin == "RESET_B")
        .map(|c| c.kind)
        .collect();
    assert_eq!(on_reset, [CheckKind::Recovery, CheckKind::Removal]);
    assert!(tables
        .checks
        .iter()
        .all(|c| c.clock == "CLK" && c.clock_rising));
}

#[test]
fn the_release_of_an_asynchronous_reset_is_checked() {
    let library = library();
    let mut netlist = GateNetlist::new("Held".to_string(), library.name.clone());
    let clk = netlist.add_input("clk".to_string());
    netlist.clocks.push(clk);
    netlist.nets[clk.0 as usize].is_clock = true;
    let rst = netlist.add_input("rst".to_string());
    let d = netlist.add_input("d".to_string());
    let q = netlist.add_output("q".to_string());
    netlist.add_cell(Cell::new_seq(
        CellId(0),
        "demo_sc__dfrtp_1".to_string(),
        library.name.clone(),
        0.0,
        "held.r".to_string(),
        vec![d],
        vec![q],
        clk,
        Some(rst),
    ));
    netlist.rebuild_net_connectivity();
    fit_to_library(&mut netlist, &library).expect("the netlist fits the library");
    let run = time(netlist, library, &TimingConstraints::uniform(10_000.0));

    // The reset reaches the flip-flop's active-low pin through an
    // inverter; its release there is checked as data is: recovery before
    // the next clock edge, removal after this one
    let recovery = run
        .report
        .setup
        .ends
        .iter()
        .find(|end| end.pin.ends_with("/RESET_B"))
        .unwrap_or_else(|| panic!("{:?}", names(&run.report.setup.ends)));
    assert_eq!(recovery.path[0].pin, "rst");
    close(recovery.path[0].arrival_ps, 2_000.0, "reset's input delay");
    assert!(recovery.required_ps > 9_500.0 && recovery.required_ps < 10_000.0);
    assert!(run
        .report
        .hold
        .ends
        .iter()
        .any(|end| end.pin.ends_with("/RESET_B")));
    // The reset also pulls `q` low without the clock: its fall from there
    // is timed to the port, and arrives later than the clocked one
    let out = end(&run.report.setup.ends, "q");
    assert!(!out.rising, "{out:?}");
    assert_eq!(out.path[0].pin, "rst");
    assert_eq!(run.report.unreached, 0);
}

#[test]
fn placing_for_timing_keeps_the_best_placement_it_measures() {
    let library = library();
    let lef = lef();
    let rules = rules();
    let source = EXCEPTIONS
        .replace("MULTICYCLE", "")
        .replace("FALSE_PATH", "")
        .replace("MAX_DELAY", "");
    let hir = parse_and_build_hir(&source).expect("the design parses");
    let mir = MirCompiler::new()
        .compile(&hir)
        .expect("the design compiles");
    let module = mir.modules.first().expect("the design has a module");
    let lir = lower_mir_module_to_lir(module).lir;
    let mut mapped = synthesize(&lir, &library, SynthPreset::Balanced).netlist;
    fit_to_library(&mut mapped, &library).expect("the netlist fits the library");
    let options = TimingOptions {
        rules: Some(&rules),
        paths: 0,
        propagated: false,
        hold_short_of_ps: None,
        ..Default::default()
    };
    let repair = asic::RepairOptions {
        rules: Some(rules.clone()),
        ..Default::default()
    };
    let place = |constraints: &TimingConstraints, timing_driven: bool| {
        let mut netlist = mapped.clone();
        let placed = asic::place_for_timing(
            &mut netlist,
            &library,
            &lef,
            &floorplan(),
            Some(&repair),
            constraints,
            &options,
            timing_driven,
        )
        .expect("the design places");
        (netlist, placed)
    };
    // At 100 MHz the design meets its timing, and is left as placed for
    // the least wire
    let relaxed = TimingConstraints::uniform(10_000.0);
    let (_, easy) = place(&relaxed, true);
    assert_eq!(easy.for_timing.rounds, 0);
    assert_eq!((easy.for_timing.sized, easy.for_timing.sized_ps), (0, None));
    let easy = easy.timing.unwrap();
    assert!(easy.setup.worst_ps.unwrap() > 0.0);
    // With a period its longest path does not fit, timing is worth wire:
    // the first of these periods that still fails a setup check once
    // buffers have taken what load they can off the failing paths (the
    // longest path starts at a port, a fifth of the period late)
    let logic = easy.longest_path_ps - 2_000.0;
    assert!(logic > 100.0, "{logic}");
    let (constraints, plain, netlist, timed) = [1.4, 1.3, 1.2, 1.1, 1.0, 0.9, 0.8]
        .iter()
        .find_map(|factor| {
            let period = (factor * logic).round();
            let constraints = TimingConstraints::uniform(period);
            let (_, plain) = place(&constraints, false);
            let (netlist, timed) = place(&constraints, true);
            let worst = timed.for_timing.sized_ps.or(timed.for_timing.before_ps)?.0;
            (worst < 0.0).then_some((constraints, plain, netlist, timed))
        })
        .expect("a period the design does not meet");
    // The fixture's sizes of a cell are all as quick as one another:
    // no cell was sized
    assert_eq!(timed.for_timing.sized, 0);
    let cells = timed.for_timing.sized_ps.map(|f| f.0);

    // Without it: the placement for the least wire, timed
    assert_eq!(plain.for_timing.rounds, 0);
    assert_eq!(plain.for_timing.before_ps, plain.for_timing.after_ps);
    let before = plain.timing.as_ref().unwrap().setup.worst_ps.unwrap();
    // With it: the search starts from that placement and returns the
    // best it measured, which is never worse
    assert_eq!(timed.for_timing.before_ps.map(|f| f.0), Some(before));
    let after = timed.timing.as_ref().unwrap().setup.worst_ps.unwrap();
    assert_eq!(timed.for_timing.after_ps.map(|f| f.0), Some(after));
    if timed.for_timing.rounds == 0 {
        assert_eq!(after, cells.unwrap_or(before));
    } else {
        assert!(
            after > cells.unwrap_or(before),
            "{after} after {cells:?}, {before}"
        );
    }
    // What comes back is a legal placement of the netlist that comes
    // back, timed as reported. The weights it was placed with are still
    // on its nets: the nets on the paths with the least time weigh more
    assert_eq!(
        asic::check::check(&timed.design, &lef),
        Vec::<String>::new()
    );
    assert!(timed.for_timing.rounds > 0);
    assert!(timed.design.nets.iter().all(|net| net.weight >= 1.0));
    assert!(timed.design.nets.iter().any(|net| net.weight > 1.0));
    assert!(plain.design.nets.iter().all(|net| net.weight == 1.0));
    let settled = TimedDesign::of(&netlist, &constraints).unwrap().unwrap();
    let again = analyze(&netlist, &library, &timed.design, &lef, &settled, &options).unwrap();
    assert_eq!(again.setup.worst_ps, Some(after));
    assert_eq!(
        timed.placement.hpwl_um,
        timed.design.hpwl(&lef) as f64 / timed.design.dbu as f64
    );
    assert!(timed.for_timing.wirelength_before_um > 0.0);
}

/// The fixture library with its larger sizes made quicker, as a PDK's
/// are (in the fixture every size of a cell is as quick as the
/// smallest): in the delay tables of a cell named `..._2`, `..._4` or
/// `..._8`, what the load adds to the delay is a half, a quarter or an
/// eighth of what it was
fn library_with_quicker_sizes() -> TechLibrary {
    library_with_sizes(1.0)
}

/// The same, and the edges the larger sizes drive are `edges` times as
/// slow as the smallest size's: quicker through themselves, by the
/// library's lines, and slower for the cells behind them
fn library_with_sizes(edges: f64) -> TechLibrary {
    let mut text = String::new();
    let (mut size, mut delay) = (1.0, false);
    let mut edge = false;
    for line in LIBERTY.lines() {
        let trimmed = line.trim_start();
        if let Some(name) = trimmed.strip_prefix("cell (\"") {
            let name = name.split('"').next().unwrap();
            size = name
                .rsplit('_')
                .next()
                .and_then(|n| n.parse::<f64>().ok())
                .unwrap_or(1.0);
        }
        if trimmed.contains(" (\"del_") || trimmed.contains(" (\"") && trimmed.ends_with('{') {
            delay = trimmed.starts_with("cell_rise") || trimmed.starts_with("cell_fall");
            edge = trimmed.starts_with("rise_transition") || trimmed.starts_with("fall_transition");
        }
        match trimmed.strip_prefix("values(") {
            Some(rest) if delay && size > 1.0 => {
                let rows: Vec<String> = rest
                    .trim_end_matches(");")
                    .split('"')
                    .filter(|row| row.contains(|c: char| c.is_ascii_digit()))
                    .map(|row| {
                        let values: Vec<f64> =
                            row.split(',').map(|v| v.trim().parse().unwrap()).collect();
                        let quicker: Vec<String> = values
                            .iter()
                            .map(|v| format!("{:.6}", values[0] + (v - values[0]) / size))
                            .collect();
                        format!("\"{}\"", quicker.join(", "))
                    })
                    .collect();
                text.push_str(&format!("values({});\n", rows.join(", ")));
            }
            Some(rest) if edge && size > 1.0 && edges != 1.0 => {
                let rows: Vec<String> = rest
                    .trim_end_matches(");")
                    .split('"')
                    .filter(|row| row.contains(|c: char| c.is_ascii_digit()))
                    .map(|row| {
                        let slower: Vec<String> = row
                            .split(',')
                            .map(|v| format!("{:.6}", edges * v.trim().parse::<f64>().unwrap()))
                            .collect();
                        format!("\"{}\"", slower.join(", "))
                    })
                    .collect();
                text.push_str(&format!("values({});\n", rows.join(", ")));
            }
            _ => {
                text.push_str(line);
                text.push('\n');
            }
        }
    }
    assert_ne!(text.trim_end(), LIBERTY.trim_end());
    let liberty = parse_liberty(&text).expect("the changed library parses");
    import_liberty(&liberty, &[])
        .expect("the changed library imports")
        .0
}

#[test]
fn cells_on_failing_paths_are_sized_for_timing_before_any_is_moved() {
    let library = library_with_quicker_sizes();
    let lef = lef();
    let rules = rules();
    let source = EXCEPTIONS
        .replace("MULTICYCLE", "")
        .replace("FALSE_PATH", "")
        .replace("MAX_DELAY", "");
    let hir = parse_and_build_hir(&source).expect("the design parses");
    let mir = MirCompiler::new()
        .compile(&hir)
        .expect("the design compiles");
    let module = mir.modules.first().expect("the design has a module");
    let lir = lower_mir_module_to_lir(module).lir;
    let mut mapped = synthesize(&lir, &library, SynthPreset::Balanced).netlist;
    fit_to_library(&mut mapped, &library).expect("the netlist fits the library");
    let options = TimingOptions {
        rules: Some(&rules),
        paths: 0,
        propagated: false,
        hold_short_of_ps: None,
        ..Default::default()
    };
    let repair = asic::RepairOptions {
        rules: Some(rules.clone()),
        ..Default::default()
    };
    let place = |constraints: &TimingConstraints, timing_driven: bool| {
        let mut netlist = mapped.clone();
        let placed = asic::place_for_timing(
            &mut netlist,
            &library,
            &lef,
            &floorplan(),
            Some(&repair),
            constraints,
            &options,
            timing_driven,
        )
        .expect("the design places");
        (netlist, placed)
    };
    let cells_of = |netlist: &GateNetlist| -> Vec<String> {
        netlist.cells.iter().map(|c| c.cell_type.clone()).collect()
    };
    // A design that meets its timing keeps its cells: slack it does not
    // need is not worth the area
    let relaxed = TimingConstraints::uniform(10_000.0);
    let (netlist, easy) = place(&relaxed, true);
    assert_eq!((easy.for_timing.sized, easy.for_timing.sized_ps), (0, None));
    assert_eq!(cells_of(&netlist), cells_of(&place(&relaxed, false).0));
    let easy = easy.timing.unwrap();
    // The first of these periods that fails a setup check
    let logic = easy.longest_path_ps - 2_000.0;
    let (constraints, plain_netlist, plain) = [1.4, 1.3, 1.2, 1.1, 1.0, 0.9, 0.8]
        .iter()
        .find_map(|factor| {
            let constraints = TimingConstraints::uniform((factor * logic).round());
            let (netlist, plain) = place(&constraints, false);
            let worst = plain.timing.as_ref().unwrap().setup.worst_ps.unwrap();
            (worst < 0.0).then_some((constraints, netlist, plain))
        })
        .expect("a period the design does not meet");
    // Not asked to work for timing, nothing is sized
    assert_eq!(
        (plain.for_timing.sized, plain.for_timing.sized_ps),
        (0, None)
    );
    let before = plain.for_timing.before_ps.unwrap();

    let (netlist, timed) = place(&constraints, true);
    let report = &timed.for_timing;
    assert_eq!(report.before_ps, Some(before));
    // Cells were replaced, each by another of its kind, and nothing
    // else about the netlist changed
    assert!(report.sized > 0 && !report.no_room, "{report:?}");
    let (was, is) = (cells_of(&plain_netlist), cells_of(&netlist));
    assert_eq!(was.len(), is.len());
    let kind = |cell: &str| cell.rsplit_once('_').unwrap().0.to_string();
    let changed: Vec<(&String, &String)> = was.iter().zip(&is).filter(|(a, b)| a != b).collect();
    assert!(!changed.is_empty() && changed.len() <= report.sized);
    for (was, is) in &changed {
        assert_eq!(kind(was), kind(is));
        // Quicker here means larger
        let size = |cell: &str| cell.rsplit_once('_').unwrap().1.parse::<u32>().unwrap();
        assert!(size(is) > size(was), "{was} became {is}");
    }
    // Every round kept was measured better than what it began from, and
    // placement for timing went on from there
    let sized = report.sized_ps.unwrap();
    assert!(
        sized.0 > before.0 || (sized.0 == before.0 && sized.1 > before.1),
        "{sized:?} after {before:?}"
    );
    let after = report.after_ps.unwrap();
    assert!(after.0 >= sized.0, "{after:?} after {sized:?}");
    // What comes back is a legal placement of the netlist that comes
    // back, timed as reported
    assert_eq!(
        asic::check::check(&timed.design, &lef),
        Vec::<String>::new()
    );
    let settled = TimedDesign::of(&netlist, &constraints).unwrap().unwrap();
    let again = analyze(&netlist, &library, &timed.design, &lef, &settled, &options).unwrap();
    assert_eq!(again.setup.worst_ps, Some(after.0));
    // Here the faster cells are enough: timing is met, and no cell was
    // moved for it
    assert!(sized.0 >= 0.0, "{report:?}");
    assert_eq!(report.rounds, 0);
    assert!(timed.design.nets.iter().all(|net| net.weight == 1.0));
}

#[test]
fn readers_with_slack_to_spare_are_buffered_for_timing() {
    // The fixture's sizes of a cell are all as quick as one another:
    // sizing has nothing to offer here, and what a failing path can
    // gain is a lighter load on its cells
    let library = library();
    let lef = lef();
    let rules = rules();
    let source = EXCEPTIONS
        .replace("MULTICYCLE", "")
        .replace("FALSE_PATH", "")
        .replace("MAX_DELAY", "");
    let hir = parse_and_build_hir(&source).expect("the design parses");
    let mir = MirCompiler::new()
        .compile(&hir)
        .expect("the design compiles");
    let module = mir.modules.first().expect("the design has a module");
    let lir = lower_mir_module_to_lir(module).lir;
    let mut mapped = synthesize(&lir, &library, SynthPreset::Balanced).netlist;
    fit_to_library(&mut mapped, &library).expect("the netlist fits the library");
    let options = TimingOptions {
        rules: Some(&rules),
        paths: 0,
        propagated: false,
        hold_short_of_ps: None,
        ..Default::default()
    };
    let repair = asic::RepairOptions {
        rules: Some(rules.clone()),
        ..Default::default()
    };
    let place = |constraints: &TimingConstraints, timing_driven: bool| {
        let mut netlist = mapped.clone();
        let placed = asic::place_for_timing(
            &mut netlist,
            &library,
            &lef,
            &floorplan(),
            Some(&repair),
            constraints,
            &options,
            timing_driven,
        )
        .expect("the design places");
        (netlist, placed)
    };
    // A design that meets its timing gets no buffer
    let relaxed = TimingConstraints::uniform(10_000.0);
    let (netlist, easy) = place(&relaxed, true);
    assert_eq!(
        (easy.for_timing.parted, easy.for_timing.sized_ps),
        (0, None)
    );
    assert_eq!(netlist.cells.len(), place(&relaxed, false).0.cells.len());
    let easy = easy.timing.unwrap();
    // The first of these periods that fails a setup check
    let logic = easy.longest_path_ps - 2_000.0;
    let (constraints, plain_netlist, plain) = [1.4, 1.3, 1.2, 1.1, 1.0, 0.9, 0.8]
        .iter()
        .find_map(|factor| {
            let constraints = TimingConstraints::uniform((factor * logic).round());
            let (netlist, plain) = place(&constraints, false);
            let worst = plain.timing.as_ref().unwrap().setup.worst_ps.unwrap();
            (worst < 0.0).then_some((constraints, netlist, plain))
        })
        .expect("a period the design does not meet");
    // Not asked to work for timing, nothing is buffered for it
    assert_eq!(plain.for_timing.parted, 0);
    let before = plain.for_timing.before_ps.unwrap();

    let (netlist, timed) = place(&constraints, true);
    let report = &timed.for_timing;
    assert_eq!(report.before_ps, Some(before));
    assert!(report.parted > 0 && !report.no_room, "{report:?}");
    assert_eq!(report.sized, 0, "{report:?}");
    // The cells there were are as they were; each one more is a buffer
    // that reads a net the design had and drives a net of its own,
    // which cells that read the first net before now read
    let was = plain_netlist.cells.len();
    assert_eq!(netlist.cells.len(), was + report.parted);
    for (old, new) in plain_netlist.cells.iter().zip(&netlist.cells) {
        assert_eq!(
            (&old.cell_type, &old.outputs),
            (&new.cell_type, &new.outputs)
        );
    }
    let nets = plain_netlist.nets.len();
    for buffer in &netlist.cells[was..] {
        assert!(buffer.cell_type.starts_with("demo_sc__buf_"), "{buffer:?}");
        let (reads, drives) = (buffer.inputs[0], buffer.outputs[0]);
        assert!((drives.0 as usize) >= nets, "{buffer:?}");
        let moved: Vec<usize> = (0..was)
            .filter(|c| netlist.cells[*c].inputs.contains(&drives))
            .collect();
        assert!(!moved.is_empty(), "{buffer:?}");
        // Through any buffers put before this one, the net those cells
        // read before
        let mut source = reads;
        while (source.0 as usize) >= nets {
            let before = netlist.cells[was..]
                .iter()
                .find(|cell| cell.outputs[0] == source)
                .expect("a new net is a buffer's");
            source = before.inputs[0];
        }
        for cell in moved {
            let slots: Vec<usize> = (0..netlist.cells[cell].inputs.len())
                .filter(|slot| netlist.cells[cell].inputs[*slot] == drives)
                .collect();
            for slot in slots {
                assert_eq!(plain_netlist.cells[cell].inputs[slot], source);
            }
        }
    }
    // Every round kept was measured better than what it began from
    let parted = report.sized_ps.unwrap();
    assert!(
        parted.0 > before.0 || (parted.0 == before.0 && parted.1 > before.1),
        "{parted:?} after {before:?}"
    );
    let after = report.after_ps.unwrap();
    assert!(after.0 >= parted.0, "{after:?} after {parted:?}");
    // What comes back is a legal placement of the netlist that comes
    // back, timed as reported
    assert_eq!(
        asic::check::check(&timed.design, &lef),
        Vec::<String>::new()
    );
    let settled = TimedDesign::of(&netlist, &constraints).unwrap().unwrap();
    let again = analyze(&netlist, &library, &timed.design, &lef, &settled, &options).unwrap();
    assert_eq!(again.setup.worst_ps, Some(after.0));
    // Here the buffers are enough: timing is met, and no cell was
    // moved for it
    assert!(parted.0 >= 0.0, "{report:?}");
    assert_eq!(report.rounds, 0);
    assert!(timed.design.nets.iter().all(|net| net.weight == 1.0));
    // A reader's slack is told beside its net's: the net's own at its
    // driver, and no reader with less than that (but for the last
    // digit of the sums)
    let plain_timing = plain.timing.unwrap();
    assert_eq!(plain_timing.pin_slack_ps.len(), plain.design.nets.len());
    for ((net, slack), pins) in plain
        .design
        .nets
        .iter()
        .zip(&plain_timing.net_slack_ps)
        .zip(&plain_timing.pin_slack_ps)
    {
        assert_eq!(pins.len(), net.pins.len());
        if let Some(slack) = slack {
            assert!(pins.contains(&Some(*slack)), "{}", net.name);
            let least = pins.iter().flatten().copied().fold(f64::INFINITY, f64::min);
            assert!(least > *slack - 1e-6, "{}: {least} under {slack}", net.name);
        }
    }
}

#[test]
fn a_placement_for_timing_whose_wires_do_not_fit_the_tracks_is_not_kept() {
    let library = library();
    let rules = rules();
    let source = EXCEPTIONS
        .replace("MULTICYCLE", "")
        .replace("FALSE_PATH", "")
        .replace("MAX_DELAY", "");
    let hir = parse_and_build_hir(&source).expect("the design parses");
    let mir = MirCompiler::new()
        .compile(&hir)
        .expect("the design compiles");
    let module = mir.modules.first().expect("the design has a module");
    let lir = lower_mir_module_to_lir(module).lir;
    let mut mapped = synthesize(&lir, &library, SynthPreset::Balanced).netlist;
    fit_to_library(&mut mapped, &library).expect("the netlist fits the library");
    let options = TimingOptions {
        rules: Some(&rules),
        paths: 0,
        propagated: false,
        hold_short_of_ps: None,
        ..Default::default()
    };
    let repair = asic::RepairOptions {
        rules: Some(rules.clone()),
        ..Default::default()
    };
    let plan = FloorplanOptions {
        utilization: 0.6,
        ..floorplan()
    };
    // A period the design fails by a little with all that sizing and
    // buffers do for it
    let constraints = TimingConstraints::uniform(1_650.0);
    let place = |lef: &Lef| {
        let mut netlist = mapped.clone();
        let placed = asic::place_for_timing(
            &mut netlist,
            &library,
            lef,
            &plan,
            Some(&repair),
            &constraints,
            &options,
            true,
        )
        .expect("the design places");
        let over = asic::route::route(&placed.design, lef, &asic::route::RouteOptions::default())
            .expect("the design routes")
            .overflow();
        (placed, over)
    };
    // On the fixture's tracks there is room: the design is placed
    // again for timing, and that placement is kept
    let (roomy, over) = place(&lef());
    let report = &roomy.for_timing;
    assert!(report.rounds > 0 && !report.crowded, "{report:?}");
    assert_eq!(over, 0);
    assert!(report.after_ps.unwrap().0 > report.sized_ps.unwrap().0);
    assert!(roomy.design.nets.iter().any(|net| net.weight > 1.0));
    // With a third of the tracks the wires do not all fit as it is,
    // and less with what placing for timing adds to them: every
    // placement that times better is refused, and the design stays as
    // the cells' sizes and the buffers left it
    let text = LEF
        .replace("PITCH 0.34 ;", "PITCH 1.02 ;")
        .replace("PITCH 0.46 ;", "PITCH 1.38 ;")
        .replace("PITCH 0.68 ;", "PITCH 2.04 ;");
    assert_ne!(text, LEF);
    let mut coarse = Lef::default();
    coarse
        .read_text(&text, "demo_sc.lef")
        .expect("the fixture reads");
    let coarse = coarse.finish().expect("the fixture is complete");
    let (tight, over) = place(&coarse);
    let report = &tight.for_timing;
    assert!(over > 0);
    assert!(report.crowded, "{report:?}");
    assert_eq!(report.rounds, 0);
    assert_eq!(report.after_ps, report.sized_ps);
    assert!(report.after_ps.unwrap().0 < 0.0, "{report:?}");
    assert!(tight.design.nets.iter().all(|net| net.weight == 1.0));
    assert_eq!(
        asic::check::check(&tight.design, &coarse),
        Vec::<String>::new()
    );
}

#[test]
fn cells_for_timing_that_leave_no_room_to_place_again_are_taken_back() {
    // Buffers for timing fill the rows. Where they leave no room to
    // place the design again, and the design placed again without the
    // last of them times better than with them all as it stands, the
    // last of them are taken back
    let library = library();
    let lef = lef();
    let rules = rules();
    let source = EXCEPTIONS
        .replace("MULTICYCLE", "")
        .replace("FALSE_PATH", "")
        .replace("MAX_DELAY", "");
    let hir = parse_and_build_hir(&source).expect("the design parses");
    let mir = MirCompiler::new()
        .compile(&hir)
        .expect("the design compiles");
    let module = mir.modules.first().expect("the design has a module");
    let lir = lower_mir_module_to_lir(module).lir;
    let mut mapped = synthesize(&lir, &library, SynthPreset::Balanced).netlist;
    fit_to_library(&mut mapped, &library).expect("the netlist fits the library");
    let options = TimingOptions {
        rules: Some(&rules),
        paths: 0,
        propagated: false,
        hold_short_of_ps: None,
        ..Default::default()
    };
    let repair = asic::RepairOptions {
        rules: Some(rules.clone()),
        ..Default::default()
    };
    // A period the design fails by far, in rows three quarters full
    let constraints = TimingConstraints::uniform(1_100.0);
    let mut taken = 0;
    for utilization in [0.76, 0.78] {
        let plan = FloorplanOptions {
            utilization,
            ..floorplan()
        };
        let place = |timing_driven: bool| {
            let mut netlist = mapped.clone();
            let placed = asic::place_for_timing(
                &mut netlist,
                &library,
                &lef,
                &plan,
                Some(&repair),
                &constraints,
                &options,
                timing_driven,
            )
            .expect("the design places");
            (netlist, placed)
        };
        let (plain_netlist, _) = place(false);
        let (netlist, placed) = place(true);
        let report = &placed.for_timing;
        let (sized, buffers) = report.taken_back;
        // The fixture's sizes of a cell are all as quick as one
        // another: nothing is sized, and nothing sized taken back
        assert_eq!((report.sized, sized), (0, 0), "{report:?}");
        assert!(buffers > 0 && report.no_room, "{report:?}");
        taken += buffers;
        // The buffers that stayed are in the netlist, and no other
        // (but what repairing the loads of the new placement added,
        // which is a buffer too)
        assert!(report.parted > 0, "{report:?}");
        let was = plain_netlist.cells.len();
        assert!(netlist.cells.len() >= was + report.parted);
        for cell in &netlist.cells[was..] {
            assert!(cell.cell_type.starts_with("demo_sc__buf_"), "{cell:?}");
        }
        // The design was placed again, which it could not be with
        // them all, and that gained over the buffers that stayed
        assert!(report.rounds > 0, "{report:?}");
        let (after, cells) = (report.after_ps.unwrap(), report.sized_ps.unwrap());
        assert!(after.0 > cells.0, "{after:?} after {cells:?}");
        assert!(placed.design.nets.iter().any(|net| net.weight > 1.0));
        // What comes back is a legal placement of the netlist that
        // comes back, timed as reported
        assert_eq!(
            asic::check::check(&placed.design, &lef),
            Vec::<String>::new()
        );
        let settled = TimedDesign::of(&netlist, &constraints).unwrap().unwrap();
        let again = analyze(&netlist, &library, &placed.design, &lef, &settled, &options).unwrap();
        assert_eq!(again.setup.worst_ps, Some(after.0));
    }
    assert!(taken > 0);
}

#[test]
fn placing_for_timing_in_rows_with_no_room_keeps_the_placement_that_fits() {
    // Cells sized for timing are wider, and a placement made anew for
    // timing has to seat them all again and repair its loads: in rows
    // that are nearly full there is no room for one of the two. That
    // ends the work for timing, not the build: wherever the design can
    // be placed at all, placing it for timing gives a legal placement
    let library = library_with_quicker_sizes();
    let lef = lef();
    let rules = rules();
    let source = EXCEPTIONS
        .replace("MULTICYCLE", "")
        .replace("FALSE_PATH", "")
        .replace("MAX_DELAY", "");
    let hir = parse_and_build_hir(&source).expect("the design parses");
    let mir = MirCompiler::new()
        .compile(&hir)
        .expect("the design compiles");
    let module = mir.modules.first().expect("the design has a module");
    let lir = lower_mir_module_to_lir(module).lir;
    let mut mapped = synthesize(&lir, &library, SynthPreset::Balanced).netlist;
    fit_to_library(&mut mapped, &library).expect("the netlist fits the library");
    let options = TimingOptions {
        rules: Some(&rules),
        paths: 0,
        propagated: false,
        hold_short_of_ps: None,
        ..Default::default()
    };
    let repair = asic::RepairOptions {
        rules: Some(rules.clone()),
        ..Default::default()
    };
    let place = |constraints: &TimingConstraints, utilization: f64, timing_driven: bool| {
        let mut netlist = mapped.clone();
        let floorplan = FloorplanOptions {
            utilization,
            ..floorplan()
        };
        asic::place_for_timing(
            &mut netlist,
            &library,
            &lef,
            &floorplan,
            Some(&repair),
            constraints,
            &options,
            timing_driven,
        )
        .map(|placed| (netlist, placed))
    };
    // A period the design fails by far, so that every round has work
    let relaxed = TimingConstraints::uniform(10_000.0);
    let easy = place(&relaxed, 0.5, false).expect("the design places").1;
    let logic = easy.timing.unwrap().longest_path_ps - 2_000.0;
    let constraints = TimingConstraints::uniform((0.6 * logic).round());
    let mut full = 0;
    for percent in (70..=99).step_by(1) {
        let utilization = percent as f64 / 100.0;
        // Rows too full for the design as it is are another matter
        if place(&constraints, utilization, false).is_err() {
            continue;
        }
        let (netlist, placed) = match place(&constraints, utilization, true) {
            Ok(placed) => placed,
            Err(error) => panic!("at {percent}%: {error}"),
        };
        assert_eq!(
            asic::check::check(&placed.design, &lef),
            Vec::<String>::new()
        );
        let settled = TimedDesign::of(&netlist, &constraints).unwrap().unwrap();
        let again = analyze(&netlist, &library, &placed.design, &lef, &settled, &options).unwrap();
        let report = &placed.for_timing;
        assert_eq!(again.setup.worst_ps, report.after_ps.map(|after| after.0));
        full += usize::from(report.no_room);
    }
    assert!(full > 0, "no utilization left the rows without room");
}

#[test]
fn cells_on_paths_that_fail_on_their_wires_are_sized_again() {
    let library = library_with_quicker_sizes();
    let lef = lef();
    let rules = rules();
    let source = EXCEPTIONS
        .replace("MULTICYCLE", "")
        .replace("FALSE_PATH", "")
        .replace("MAX_DELAY", "");
    let hir = parse_and_build_hir(&source).expect("the design parses");
    let mir = MirCompiler::new()
        .compile(&hir)
        .expect("the design compiles");
    let module = mir.modules.first().expect("the design has a module");
    let lir = lower_mir_module_to_lir(module).lir;
    let mut mapped = synthesize(&lir, &library, SynthPreset::Balanced).netlist;
    fit_to_library(&mut mapped, &library).expect("the netlist fits the library");
    let options = TimingOptions {
        rules: Some(&rules),
        paths: 0,
        propagated: false,
        hold_short_of_ps: None,
        ..Default::default()
    };
    let repair = asic::RepairOptions {
        rules: Some(rules.clone()),
        ..Default::default()
    };
    // Placed for a clock it meets with room: no cell is sized there
    let relaxed = TimingConstraints::uniform(10_000.0);
    let mut placed_netlist = mapped.clone();
    let placed = asic::place_for_timing(
        &mut placed_netlist,
        &library,
        &lef,
        &floorplan(),
        Some(&repair),
        &relaxed,
        &options,
        true,
    )
    .expect("the design places");
    assert!(placed.for_timing.timing_driven);
    assert_eq!(placed.for_timing.sized, 0);
    let logic = placed.timing.as_ref().unwrap().longest_path_ps - 2_000.0;
    // Routed, and timed on its wires against `constraints`: as a design
    // placed for timing, or as one that was not
    let route = |constraints: &TimingConstraints, timing_driven: bool| {
        let mut netlist = placed_netlist.clone();
        let mut placed = placed.clone();
        placed.for_timing.timing_driven = timing_driven;
        let wires = asic::route_and_repair(
            &mut netlist,
            &library,
            &lef,
            &mut placed,
            Some(&repair),
            None,
            constraints,
            &options,
            true,
        )
        .expect("the design routes");
        (netlist, placed, wires)
    };
    let cells_of = |netlist: &GateNetlist| -> Vec<String> {
        netlist.cells.iter().map(|c| c.cell_type.clone()).collect()
    };
    // A design that meets its timing on its wires keeps its cells
    let (netlist, _, wires) = route(&relaxed, true);
    assert_eq!(wires.sized, None);
    assert_eq!(cells_of(&netlist), cells_of(&placed_netlist));
    // The first of these periods that fails a setup check on the wires
    let (constraints, plain_netlist, plain) = [1.4, 1.3, 1.2, 1.1, 1.0, 0.9, 0.8]
        .iter()
        .find_map(|factor| {
            let constraints = TimingConstraints::uniform((factor * logic).round());
            let (netlist, _, wires) = route(&constraints, false);
            let worst = wires.timing.as_ref().unwrap().setup.worst_ps.unwrap();
            (worst < 0.0).then_some((constraints, netlist, wires))
        })
        .expect("a period the design does not meet");
    // Not placed for timing, it is not sized for timing either
    assert_eq!(plain.sized, None);
    assert_eq!(cells_of(&plain_netlist), cells_of(&placed_netlist));
    let before = plain.timing.as_ref().unwrap();
    let before = (
        before.setup.worst_ps.unwrap(),
        before.setup.total_negative_ps,
    );

    let (netlist, routed, wires) = route(&constraints, true);
    let sized = wires.sized.as_ref().expect("the cells were looked at");
    assert_eq!(sized.before_ps, before);
    assert!(sized.rounds > 0 && sized.sized > 0, "{sized:?}");
    assert!(!sized.no_room, "{sized:?}");
    // Every round kept was measured better on its wires than what it
    // began from
    assert!(
        sized.after_ps.0 > before.0
            || (sized.after_ps.0 == before.0 && sized.after_ps.1 > before.1),
        "{sized:?}"
    );
    // The wires that come back are those of the netlist that comes back,
    // and its timing is the one reported
    let timing = wires.timing.as_ref().unwrap();
    assert_eq!(
        (
            timing.setup.worst_ps.unwrap(),
            timing.setup.total_negative_ps
        ),
        sized.after_ps
    );
    let drawn = wires.wired.as_ref().unwrap();
    assert_eq!(drawn.unrouted, Vec::<usize>::new());
    assert_eq!(drawn.nets.len(), routed.design.nets.len());
    // Each pass after the first drew only what a round touched
    assert_eq!(wires.passes.len(), 1 + sized.rounds + sized.not_kept);
    assert!(wires.passes[1..].iter().all(|pass| pass.kept > 0));
    // Cells were replaced, each by a larger one of its kind, and nothing
    // else about the netlist changed
    let (was, is) = (cells_of(&plain_netlist), cells_of(&netlist));
    assert_eq!(was.len(), is.len());
    let changed: Vec<(&String, &String)> = was.iter().zip(&is).filter(|(a, b)| a != b).collect();
    assert!(!changed.is_empty() && changed.len() <= sized.sized);
    for (was, is) in &changed {
        let kind = |cell: &str| cell.rsplit_once('_').unwrap().0.to_string();
        let size = |cell: &str| cell.rsplit_once('_').unwrap().1.parse::<u32>().unwrap();
        assert_eq!(kind(was), kind(is));
        assert!(size(is) > size(was), "{was} became {is}");
    }
    // The placement is legal, and no cell that kept its width moved
    assert_eq!(
        asic::check::check(&routed.design, &lef),
        Vec::<String>::new()
    );
    let then = placed.design.component_index();
    for c in &routed.design.components {
        let old = &placed.design.components[then[c.name.as_str()]];
        if c.width == old.width {
            assert_eq!(
                (c.x, c.y, c.orient),
                (old.x, old.y, old.orient),
                "{}",
                c.name
            );
        }
    }
}

#[test]
fn a_round_of_sizing_the_estimate_times_worse_is_not_routed() {
    // Larger sizes that are quicker through themselves, by the
    // library's lines, and drive edges twice as slow: the cells behind
    // one are the slower for it, which the lines do not say and timing
    // analysis does
    let library = library_with_sizes(2.0);
    let lef = lef();
    let rules = rules();
    let source = EXCEPTIONS
        .replace("MULTICYCLE", "")
        .replace("FALSE_PATH", "")
        .replace("MAX_DELAY", "");
    let hir = parse_and_build_hir(&source).expect("the design parses");
    let mir = MirCompiler::new()
        .compile(&hir)
        .expect("the design compiles");
    let module = mir.modules.first().expect("the design has a module");
    let lir = lower_mir_module_to_lir(module).lir;
    let mut mapped = synthesize(&lir, &library, SynthPreset::Balanced).netlist;
    fit_to_library(&mut mapped, &library).expect("the netlist fits the library");
    let options = TimingOptions {
        rules: Some(&rules),
        paths: 0,
        propagated: false,
        hold_short_of_ps: None,
        ..Default::default()
    };
    let repair = asic::RepairOptions {
        rules: Some(rules.clone()),
        ..Default::default()
    };
    let relaxed = TimingConstraints::uniform(10_000.0);
    let mut placed_netlist = mapped.clone();
    let placed = asic::place_for_timing(
        &mut placed_netlist,
        &library,
        &lef,
        &floorplan(),
        Some(&repair),
        &relaxed,
        &options,
        true,
    )
    .expect("the design places");
    let logic = placed.timing.as_ref().unwrap().longest_path_ps - 2_000.0;
    // Routed against a clock it fails on its wires
    let constraints = TimingConstraints::uniform((1.2 * logic).round());
    let route = |timing_driven: bool| {
        let mut netlist = placed_netlist.clone();
        let mut placed = placed.clone();
        placed.for_timing.timing_driven = timing_driven;
        let wires = asic::route_and_repair(
            &mut netlist,
            &library,
            &lef,
            &mut placed,
            Some(&repair),
            None,
            &constraints,
            &options,
            true,
        )
        .expect("the design routes");
        (netlist, placed, wires)
    };
    let (_, plain_placed, plain) = route(false);
    let before = plain.timing.as_ref().unwrap();
    assert!(before.setup.worst_ps.unwrap() < 0.0);
    assert_eq!(plain.passes.len(), 1);

    let (netlist, routed, wires) = route(true);
    // Rounds of faster cells were looked at, on fewer paths each time,
    // and none was routed: the wires were drawn once
    let sized = wires.sized.as_ref().expect("the cells were looked at");
    assert!(sized.not_routed > 0, "{sized:?}");
    assert_eq!((sized.rounds, sized.sized, sized.not_kept), (0, 0, 0));
    assert_eq!(sized.before_ps, sized.after_ps);
    assert_eq!(wires.passes.len(), 1);
    // The design is as it was routed without them
    let cells_of = |netlist: &GateNetlist| -> Vec<String> {
        netlist.cells.iter().map(|c| c.cell_type.clone()).collect()
    };
    assert_eq!(cells_of(&netlist), cells_of(&placed_netlist));
    let place_of = |placed: &asic::Placed| -> Vec<(String, i64, i64)> {
        placed
            .design
            .components
            .iter()
            .map(|c| (c.name.clone(), c.x, c.y))
            .collect()
    };
    assert_eq!(place_of(&routed), place_of(&plain_placed));
    let after = wires.timing.as_ref().unwrap();
    assert_eq!(after.setup.worst_ps, before.setup.worst_ps);
    assert_eq!(
        wires.wired.as_ref().unwrap().nets,
        plain.wired.as_ref().unwrap().nets
    );
}

/// Every delay and every transition time of a Liberty group `times` as
/// long: the cells as they would be at another corner
pub(super) fn scale_tables(group: &mut skalp_lir::liberty::Group, times: f64) {
    use skalp_lir::liberty::Value;
    let table = [
        "cell_rise",
        "cell_fall",
        "rise_transition",
        "fall_transition",
    ];
    if table.contains(&group.kind.as_str()) {
        for (name, value) in &mut group.attributes {
            if let (true, Value::Complex(rows)) = (name == "values", value) {
                for row in rows {
                    let scaled: Vec<String> = row
                        .split(',')
                        .map(|v| format!("{:.6}", v.trim().parse::<f64>().unwrap() * times))
                        .collect();
                    *row = scaled.join(", ");
                }
            }
        }
    }
    for inner in &mut group.groups {
        scale_tables(inner, times);
    }
}

/// The fixture library as it would be at another corner: every delay
/// and every transition time `times` as long, and whatever else `alter`
/// does to the cells
fn corner(times: f64, alter: impl Fn(&mut Vec<skalp_lir::liberty::Group>)) -> TechLibrary {
    let mut liberty = parse_liberty(LIBERTY).expect("the fixture library parses");
    liberty.args = vec![format!("demo_sc_x{times}")];
    scale_tables(&mut liberty, times);
    alter(&mut liberty.groups);
    import_liberty(&liberty, &[])
        .expect("the corner's library imports")
        .0
}

#[test]
fn a_finished_design_is_timed_again_with_a_corners_library() {
    use skalp_place_route::asic::wiring::{wire, WiringOptions};
    let run = time_source(LINK);
    let routed = route(&run.design, &run.lef, &RouteOptions::default()).expect("the design routes");
    let wired = wire(&run.design, &run.lef, &routed, &WiringOptions::default())
        .expect("the wires are drawn");
    let rules = rules();
    let options = TimingOptions {
        rules: Some(&rules),
        paths: usize::MAX,
        propagated: false,
        hold_short_of_ps: None,
        ..Default::default()
    };
    let at = |library: &TechLibrary, wires| {
        asic::time_at_corner(
            &run.netlist,
            &run.library,
            library,
            &run.lef,
            &run.design,
            wires,
            &run.constraints,
            &options,
        )
    };
    let timed = |library: &TechLibrary, wires| {
        at(library, wires)
            .expect("the design is timed")
            .expect("the design has a clock")
    };
    let drawn = Some((&routed, Some(&wired)));

    // With the library it was built with, the corner is the design's
    // own timing: on the wires as drawn, as routed, and as estimated
    let own = asic::time_wired(
        &run.netlist,
        &run.library,
        &run.lef,
        &run.design,
        &routed,
        &wired,
        &run.constraints,
        &options,
    )
    .unwrap()
    .unwrap();
    let same = timed(&run.library, drawn);
    assert!(same.drawn);
    assert_eq!(same.text(), own.text());
    assert_eq!(same.ends_csv(), own.ends_csv());
    let global = timed(&run.library, Some((&routed, None)));
    assert!(global.routed && !global.drawn);
    let estimated = timed(&run.library, None);
    assert!(!estimated.routed);
    assert_eq!(estimated.text(), run.report.text());

    // Cells half as fast: the data comes later at every end, the latest
    // of it (checked for setup) and the earliest (checked for hold);
    // cells twice as fast, sooner. The clocks are ideal here, so no
    // clock moves; what a check asks moves only with the data's edge.
    let (slow, fast) = (corner(2.0, |_| ()), corner(0.5, |_| ()));
    let (slower, faster) = (timed(&slow, drawn), timed(&fast, drawn));
    assert!(slower.drawn && faster.drawn);
    for (corner, ends, own_ends, later) in [
        (&slower, &slower.setup.ends, &own.setup.ends, true),
        (&slower, &slower.hold.ends, &own.hold.ends, true),
        (&faster, &faster.setup.ends, &own.setup.ends, false),
        (&faster, &faster.hold.ends, &own.hold.ends, false),
    ] {
        assert_eq!(corner.unreached, 0);
        assert_eq!(names(ends), {
            let mut both = names(ends);
            both.retain(|name| names(own_ends).contains(name));
            both
        });
        assert_eq!(ends.len(), own_ends.len());
        let mut moved = 0;
        for there in ends {
            let here = end(own_ends, &there.pin);
            // The same check between the same clocks
            assert_eq!(
                (&there.launch, &there.capture),
                (&here.launch, &here.capture),
                "{}",
                there.pin
            );
            if later {
                assert!(there.arrival_ps >= here.arrival_ps - 1e-6, "{}", there.pin);
            } else {
                assert!(there.arrival_ps <= here.arrival_ps + 1e-6, "{}", there.pin);
            }
            moved += usize::from((there.arrival_ps - here.arrival_ps).abs() > 1.0);
        }
        assert!(moved * 2 > ends.len(), "{moved} of {}", ends.len());
    }
    assert!(slower.setup.worst_ps < own.setup.worst_ps);
    assert!(faster.hold.worst_ps < own.hold.worst_ps);

    // A library that is not of the same cells cannot say how this
    // design fares: one of its cells missing, or with other pins
    let used = |inputs: usize| {
        run.netlist
            .cells
            .iter()
            .map(|cell| cell.cell_type.clone())
            .find(|name| {
                run.library
                    .get_cell(name)
                    .is_some_and(|cell| cell.inputs.len() >= inputs && cell.tables.is_some())
            })
            .expect("the design has such a cell")
    };
    let gone = used(1);
    let without = corner(2.0, |cells| {
        cells.retain(|cell| !(cell.kind == "cell" && cell.name() == gone));
    });
    let error = at(&without, drawn).unwrap_err().to_string();
    assert!(
        error.contains(&format!("has no cell {gone}")) && error.contains("demo_sc_x2"),
        "{error}"
    );
    // (another cell under its name, as a library of another release
    // of the cells might have)
    let turned = used(2);
    let pins = |name: &str| run.library.get_cell(name).unwrap().inputs.clone();
    let other = run
        .library
        .iter_cells()
        .find(|(_, cell)| cell.tables.is_some() && cell.inputs.len() > pins(&turned).len())
        .map(|(name, _)| name.clone())
        .expect("the library has a cell with more inputs");
    let other_pins = corner(2.0, |cells| {
        let mut copy = cells
            .iter()
            .find(|cell| cell.kind == "cell" && cell.name() == other)
            .unwrap()
            .clone();
        copy.args = vec![turned.clone()];
        cells.retain(|cell| !(cell.kind == "cell" && cell.name() == turned));
        cells.push(copy);
    });
    assert_ne!(other_pins.get_cell(&turned).unwrap().inputs, pins(&turned));
    let error = at(&other_pins, drawn).unwrap_err().to_string();
    assert!(
        error.contains(&format!("cell {turned} has other pins")),
        "{error}"
    );
}

#[test]
fn each_kind_of_check_is_timed_with_the_library_named_for_it() {
    use skalp_place_route::asic::design::NetPin;
    let run = time_source(LINK);
    let routed = route(&run.design, &run.lef, &RouteOptions::default()).expect("the design routes");
    let rules = rules();
    let (slow, fast) = (corner(2.0, |_| ()), corner(0.5, |_| ()));
    // A margin that leaves ends short of their hold checks, to list
    let margin = run.report.hold.worst_ps.unwrap() + 400.0;
    let plain = TimingOptions {
        rules: Some(&rules),
        paths: usize::MAX,
        propagated: false,
        hold_short_of_ps: Some(margin),
        ..Default::default()
    };
    let time = |library: &TechLibrary, options: &TimingOptions| {
        asic::time_routed(
            &run.netlist,
            library,
            &run.lef,
            &run.design,
            &routed,
            &run.constraints,
            options,
        )
    };
    let timed = |library: &TechLibrary, options: &TimingOptions| {
        time(library, options)
            .expect("the design is timed")
            .expect("the design has a clock")
    };
    let (at_slow, at_fast) = (timed(&slow, &plain), timed(&fast, &plain));
    let own = timed(&run.library, &plain);
    assert_eq!(own.corners, None);
    assert!(!own.text().contains("timed with library"));

    // Setup at the slow corner and hold at the fast one: what is of the
    // latest data is the slow library's, what is of the earliest the
    // fast one's
    let both = timed(
        &run.library,
        &TimingOptions {
            setup_library: Some(&slow),
            hold_libraries: &[&fast],
            pads: None,
            ..plain
        },
    );
    assert_eq!(both.setup, at_slow.setup);
    assert_eq!(both.net_slack_ps, at_slow.net_slack_ps);
    assert_eq!(both.pin_slack_ps, at_slow.pin_slack_ps);
    assert_eq!(both.net_slew_ps, at_slow.net_slew_ps);
    assert_eq!(both.clocks, at_slow.clocks);
    assert_eq!(both.longest_path_ps, at_slow.longest_path_ps);
    assert_eq!(both.hold, at_fast.hold);
    assert_ne!(both.setup, own.setup);
    assert_ne!(both.hold, own.hold);
    assert_eq!(
        both.corners,
        Some(("demo_sc_x2".to_string(), "demo_sc_x0.5".to_string()))
    );
    assert!(
        both.text().contains(
            "\nSetup checks are timed with library demo_sc_x2, hold checks with library \
             demo_sc_x0.5.\n"
        ),
        "{}",
        both.text()
    );

    // The ends short of their hold checks are the fast corner's, and so
    // is the way to each; what an input on the way has to spare against
    // setup is what it has at the slow corner
    assert!(!both.hold_short.is_empty());
    assert_eq!(both.hold_short.len(), at_fast.hold_short.len());
    let mut tighter = 0;
    for (short, fast_short) in both.hold_short.iter().zip(&at_fast.hold_short) {
        assert_eq!(
            (&short.end, short.short_ps),
            (&fast_short.end, fast_short.short_ps)
        );
        assert_eq!(short.pins.len(), fast_short.pins.len());
        for (at, fast_at) in short.pins.iter().zip(&fast_short.pins) {
            assert_eq!(
                (at.component, &at.pin, at.net, at.slew_ps, at.gain_ps),
                (
                    fast_at.component,
                    &fast_at.pin,
                    fast_at.net,
                    fast_at.slew_ps,
                    fast_at.gain_ps
                )
            );
            let index = run.design.nets[at.net]
                .pins
                .iter()
                .position(|pin| {
                    matches!(pin, NetPin::Cell { component, pin }
                        if *component == at.component && *pin == at.pin)
                })
                .expect("the pin is on its net");
            let spare = at_slow.pin_slack_ps[at.net][index].unwrap_or(f64::INFINITY);
            assert_eq!(at.setup_slack_ps, spare, "{}", short.end);
            tighter += usize::from(at.setup_slack_ps < fast_at.setup_slack_ps - 1.0);
        }
    }
    assert!(tighter > 0, "slow cells leave less to spare against setup");

    // One library named for both is that library's own timing
    let all_slow = timed(
        &run.library,
        &TimingOptions {
            setup_library: Some(&slow),
            hold_libraries: &[&slow],
            pads: None,
            ..plain
        },
    );
    assert_eq!(
        all_slow.corners,
        Some(("demo_sc_x2".to_string(), "demo_sc_x2".to_string()))
    );
    assert!(all_slow
        .text()
        .contains("\nThe cells are timed with library demo_sc_x2.\n"));
    assert_eq!(
        TimingReport {
            corners: None,
            ..all_slow
        },
        at_slow
    );
    // Only one named: the other kind stays with the design's own
    let hold_only = timed(
        &run.library,
        &TimingOptions {
            hold_libraries: &[&fast],
            pads: None,
            ..plain
        },
    );
    assert_eq!(hold_only.setup, own.setup);
    assert_eq!(hold_only.hold, at_fast.hold);

    // Hold at two corners: each end as it is where it has the least to
    // spare, and short by the most it is short anywhere. The second is
    // one where the flip-flops are much faster and the gates are not,
    // so that each is the worse one for some end.
    let other = corner(1.0, |cells| {
        for cell in cells.iter_mut() {
            if cell.kind == "cell" && cell.name().contains("df") {
                scale_tables(cell, 0.1);
            }
        }
    });
    let at_other = timed(&other, &plain);
    let hold_at_two = timed(
        &run.library,
        &TimingOptions {
            setup_library: Some(&slow),
            hold_libraries: &[&fast, &other, &fast],
            pads: None,
            ..plain
        },
    );
    assert_eq!(hold_at_two.setup, at_slow.setup);
    assert_eq!(hold_at_two.pin_slack_ps, at_slow.pin_slack_ps);
    assert_eq!(
        hold_at_two.corners,
        Some((
            "demo_sc_x2".to_string(),
            "demo_sc_x0.5, demo_sc_x1".to_string()
        ))
    );
    assert!(hold_at_two.text().contains(
        "hold checks with libraries demo_sc_x0.5, demo_sc_x1 (each end as it is where it has \
         the least to spare).\n"
    ));
    assert_eq!(hold_at_two.hold.ends.len(), at_fast.hold.ends.len());
    let (mut from_fast, mut from_slow) = (0, 0);
    for there in &hold_at_two.hold.ends {
        let (fast_end, slow_end) = (
            end(&at_fast.hold.ends, &there.pin),
            end(&at_other.hold.ends, &there.pin),
        );
        let worse = if slow_end.slack_ps < fast_end.slack_ps {
            from_slow += 1;
            slow_end
        } else {
            from_fast += 1;
            fast_end
        };
        assert_eq!(there, worse, "{}", there.pin);
    }
    // In this design each corner is the worse one for some end
    assert!(from_fast > 0 && from_slow > 0, "{from_fast}, {from_slow}");
    let slacks: Vec<f64> = hold_at_two.hold.ends.iter().map(|e| e.slack_ps).collect();
    assert!(slacks.windows(2).all(|pair| pair[0] <= pair[1]));
    assert_eq!(hold_at_two.hold.worst_ps, slacks.first().copied());
    assert_eq!(
        hold_at_two.hold.violations,
        slacks.iter().filter(|slack| **slack < 0.0).count()
    );
    // An end short of its check is listed for each corner it is short
    // at, with the way to it there: the earliest way is not the same
    // at every corner
    let mut listed = hold_at_two.hold_short.clone();
    let mut each: Vec<_> = at_fast
        .hold_short
        .iter()
        .chain(&at_other.hold_short)
        .cloned()
        .collect();
    assert!(!at_other.hold_short.is_empty() && each.len() > at_fast.hold_short.len());
    for short in listed.iter_mut().chain(&mut each) {
        // (what its inputs have to spare against setup is the setup
        // library's, checked above)
        for at in &mut short.pins {
            at.setup_slack_ps = 0.0;
        }
    }
    let order = |a: &asic::timing::HoldShort, b: &asic::timing::HoldShort| {
        b.short_ps
            .total_cmp(&a.short_ps)
            .then(a.end.cmp(&b.end))
            .then(a.pins.len().cmp(&b.pins.len()))
    };
    each.sort_by(order);
    assert!(hold_at_two
        .hold_short
        .windows(2)
        .all(|pair| pair[0].short_ps >= pair[1].short_ps));
    listed.sort_by(order);
    assert_eq!(listed, each);

    // A library of other cells times nothing
    let gone = run.netlist.cells[0].cell_type.clone();
    let without = corner(0.5, |cells| {
        cells.retain(|cell| !(cell.kind == "cell" && cell.name() == gone));
    });
    let error = time(
        &run.library,
        &TimingOptions {
            hold_libraries: &[&without],
            pads: None,
            ..plain
        },
    )
    .unwrap_err()
    .to_string();
    assert!(error.contains(&format!("has no cell {gone}")), "{error}");
}
