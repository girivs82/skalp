//! Timing constraints declared in the source reach the SDC file
//!
//! A clock's period comes from its domain, clocks made from one another
//! are timed together, and a port's delay outside the design comes from
//! its `@ { ... }` block or the entity's `constraint timing` default. What
//! cannot be honoured is refused when the design is compiled.

use skalp_frontend::hir::{ClockRelation, DelayAmount, HirType, IoDelay};
use skalp_frontend::parse_and_build_hir;
use skalp_lir::liberty::{import_liberty, parse_liberty};
use skalp_lir::pdk_netlist::{fit_to_library, write_sdc};
use skalp_lir::timing_constraints::TimingConstraints;
use skalp_lir::{lower_mir_module_to_lir, synthesize, SynthPreset};
use skalp_mir::cdc_analysis::CdcAnalyzer;
use skalp_mir::MirCompiler;

const LIBERTY: &str = include_str!("../fixtures/pdk/demo_sc.lib");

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

/// The SDC file of `source`, mapped onto the demo library; clocks that
/// declare no frequency take `fallback_mhz`
fn sdc_of(source: &str, fallback_mhz: Option<f64>) -> Result<Option<String>, String> {
    let liberty = parse_liberty(LIBERTY).expect("the fixture library parses");
    let (library, _) = import_liberty(&liberty, &[]).expect("the fixture library imports");
    let hir = parse_and_build_hir(source).expect("the design parses");
    let mir = MirCompiler::new()
        .compile(&hir)
        .expect("the design compiles");
    let module = mir.modules.first().expect("the design has a module");
    let constraints = TimingConstraints::from_module(module, fallback_mhz.map(|mhz| 1e6 / mhz));
    let mut lir = lower_mir_module_to_lir(module).lir;
    let made = skalp_lir::clock_dividers::settle(&mut lir).map_err(|p| p.join("\n"))?;
    let mut netlist = synthesize(&lir, &library, SynthPreset::Balanced).netlist;
    fit_to_library(&mut netlist, &library).expect("the netlist fits the library");
    write_sdc(&netlist, &library, &constraints.with_made_clocks(&made))
}

/// As [`sdc_of`], with `cell` named as what drives the inputs
fn sdc_driven_by(source: &str, cell: &str) -> Result<Option<String>, String> {
    let liberty = parse_liberty(LIBERTY).expect("the fixture library parses");
    let (library, _) = import_liberty(&liberty, &[]).expect("the fixture library imports");
    let hir = parse_and_build_hir(source).expect("the design parses");
    let mir = MirCompiler::new()
        .compile(&hir)
        .expect("the design compiles");
    let module = mir.modules.first().expect("the design has a module");
    let constraints =
        TimingConstraints::from_module(module, None).with_driving_cell(Some(cell.to_string()));
    let lir = lower_mir_module_to_lir(module).lir;
    let mut netlist = synthesize(&lir, &library, SynthPreset::Balanced).netlist;
    fit_to_library(&mut netlist, &library).expect("the netlist fits the library");
    write_sdc(&netlist, &library, &constraints)
}

/// The message `source` is refused with
fn refusal(source: &str) -> String {
    match parse_and_build_hir(source) {
        Ok(_) => panic!("the design must be refused:\n{source}"),
        Err(error) => format!("{error:#}"),
    }
}

/// A one-clock entity whose ports are `ports`
fn one_clock(generics: &str, ports: &str) -> String {
    format!(
        "entity T{generics} {{\n    in clk: clock<'clk>\n{ports}\n}}\n\
         impl T {{\n    signal r: bit = 0\n    on(clk.rise) {{ r = d }}\n    q = r\n}}\n"
    )
}

#[test]
fn a_domain_gives_its_clock_a_frequency_or_the_clock_it_is_made_from() {
    let hir = parse_and_build_hir(LINK).expect("the design parses");
    let entity = &hir.entities[0];
    let domain = |name: &str| {
        entity
            .clock_domains
            .iter()
            .find(|d| d.name == name)
            .unwrap_or_else(|| panic!("domain '{name}"))
    };
    assert_eq!(domain("fast").frequency_hz, Some(200_000_000));
    assert_eq!(domain("fast").derived_from, None);
    // Half of 'fast
    assert_eq!(domain("slow").frequency_hz, Some(100_000_000));
    assert_eq!(
        domain("slow").derived_from,
        Some(ClockRelation {
            source: "fast".into(),
            multiply: 1,
            divide: 2,
        })
    );
    // A frequency may have a fraction
    assert_eq!(domain("aux").frequency_hz, Some(12_500_000));

    // A clock can be faster than its source, and a chain of them resolves
    let hir = parse_and_build_hir(
        "entity Pll<'ref: 25MHz, 'vco: 'ref * 16, 'bit: 'vco / 5, 'same: 'bit> {\n\
             in a: clock<'ref>\n    in b: clock<'bit>\n    in c: clock<'same>\n    out q: bit\n}\n\
         impl Pll { q = 0 }\n",
    )
    .expect("the design parses");
    let frequency = |name: &str| {
        hir.entities[0]
            .clock_domains
            .iter()
            .find(|d| d.name == name)
            .and_then(|d| d.frequency_hz)
    };
    assert_eq!(frequency("bit"), Some(80_000_000));
    assert_eq!(frequency("same"), Some(80_000_000));
}

#[test]
fn a_bound_of_one_entity_does_not_reach_the_next() {
    // Domains are known by name: 'clk of the second entity has no frequency
    let hir = parse_and_build_hir(
        "entity A<'clk: 100MHz> {\n    in c: clock<'clk>\n    out q: bit\n}\nimpl A { q = 0 }\n\
         entity B<'clk> {\n    in c: clock<'clk>\n    out q: bit\n}\nimpl B { q = 0 }\n",
    )
    .expect("the design parses");
    let frequencies: Vec<Option<u64>> = hir
        .entities
        .iter()
        .map(|e| e.clock_domains[0].frequency_hz)
        .collect();
    assert_eq!(frequencies, [Some(100_000_000), None]);
}

#[test]
fn ports_carry_their_delays_and_the_entity_default_fills_the_rest() {
    let hir = parse_and_build_hir(LINK).expect("the design parses");
    let timing = |name: &str| {
        hir.entities[0]
            .ports
            .iter()
            .find(|p| p.name == name)
            .and_then(|p| p.physical_constraints.as_ref())
            .and_then(|c| c.timing.clone())
    };
    let quarter = IoDelay::exactly(DelayAmount::ShareOfPeriod(0.25));

    let d = timing("d").expect("d has timing");
    assert_eq!(
        d.input_delay,
        Some(IoDelay {
            min: DelayAmount::Picoseconds(500.0),
            max: DelayAmount::Picoseconds(2000.0),
        })
    );
    assert_eq!(d.output_delay, None);
    let q = timing("q").expect("q has timing");
    assert_eq!(
        q.output_delay,
        Some(IoDelay::exactly(DelayAmount::Picoseconds(3000.0)))
    );
    // `static` takes no delay, the default included
    let mode = timing("mode").expect("mode has timing");
    assert!(mode.is_static);
    assert_eq!(mode.input_delay, None);
    // Ports that say nothing take the entity's default, by direction
    assert_eq!(timing("a").expect("a").input_delay, Some(quarter));
    assert_eq!(timing("rst").expect("rst").input_delay, Some(quarter));
    assert_eq!(timing("flag").expect("flag").output_delay, Some(quarter));
    // A clock has none
    assert_eq!(timing("clk"), None);
}

#[test]
fn the_constraints_file_follows_the_declarations() {
    assert_eq!(
        sdc_of(LINK, None).unwrap().unwrap(),
        "# Generated by SKALP: timing constraints\n\
         create_clock -name {aux_clk} -period 80 [get_ports {aux_clk}]\n\
         create_clock -name {clk} -period 5 [get_ports {clk}]\n\
         create_clock -name {clk_div} -period 10 [get_ports {clk_div}]\n\
         set_clock_groups -asynchronous -group {aux_clk} -group {clk clk_div}\n\
         set_input_delay 20 -clock {aux_clk} [get_ports {a}]\n\
         set_input_delay -min 0.5 -clock {clk} [get_ports {d[0] d[1] d[2] d[3] d[4] d[5] d[6] d[7]}]\n\
         set_input_delay -max 2 -clock {clk} [get_ports {d[0] d[1] d[2] d[3] d[4] d[5] d[6] d[7]}]\n\
         set_input_delay 0 -clock {clk} [get_ports {mode[0] mode[1]}]\n\
         set_input_delay 1.25 -clock {clk} [get_ports {rst}]\n\
         set_false_path -from [get_ports {mode[0] mode[1]}]\n\
         set_output_delay 3 -clock {clk_div} [get_ports {q[0] q[1] q[2] q[3] q[4] q[5] q[6] q[7]}]\n\
         set_output_delay 20 -clock {aux_clk} [get_ports {flag}]\n"
    );
}

/// `reset<'clk>` names the clock a reset is released against, as
/// `bit<'clk>` does for data: with two clocks, its delay needs one
#[test]
fn a_reset_carries_its_domain() {
    let two_clocks = |reset: &str| {
        r#"
entity Two<'a: 100MHz, 'b: 40MHz> {
    in clk_a: clock<'a>
    in clk_b: clock<'b>
    in rst: RESET @ { input_delay: 1ns }
    in d: bit<'b>
    out q: bit<'b>
    out alive: bit<'a>
}

impl Two {
    signal r: bit<'b> = 0
    signal s: bit<'a> = 0

    on(clk_b.rise) {
        if (rst) {
            r = 0
        } else {
            r = d
        }
    }
    on(clk_a.rise) {
        s = ~s
    }
    q = r
    alive = s
}
"#
        .replace("RESET", reset)
    };

    for reset in ["reset<'b>", "reset(active_high)<'b>"] {
        let hir = parse_and_build_hir(&two_clocks(reset)).expect("the design parses");
        let rst = hir.entities[0]
            .ports
            .iter()
            .find(|p| p.name == "rst")
            .expect("rst");
        assert_eq!(rst.clock_domain_name.as_deref(), Some("b"), "{reset}");
        assert!(
            matches!(
                rst.port_type,
                HirType::Reset {
                    clock_domain: Some(_),
                    ..
                }
            ),
            "{reset}: {:?}",
            rst.port_type
        );

        let sdc = sdc_of(&two_clocks(reset), None).unwrap().unwrap();
        assert!(
            sdc.contains("set_input_delay 1 -clock {clk_b} [get_ports {rst}]"),
            "{reset}:\n{sdc}"
        );
    }

    // Without a domain there is no telling which of the two clocks is meant
    let problem = refusal(&two_clocks("reset"));
    assert!(
        problem.contains("`rst` has a delay, but no clock to measure it against"),
        "{problem}"
    );
}

#[test]
fn a_port_that_declares_nothing_keeps_a_fifth_of_its_clocks_period() {
    let source = one_clock("<'clk: 50MHz>", "    in d: bit\n    out q: bit");
    assert_eq!(
        sdc_of(&source, None).unwrap().unwrap(),
        "# Generated by SKALP: timing constraints\n\
         create_clock -name {clk} -period 20 [get_ports {clk}]\n\
         set_input_delay 4 -clock {clk} [get_ports {d}]\n\
         set_output_delay 4 -clock {clk} [get_ports {q}]\n"
    );
}

#[test]
fn the_command_line_frequency_is_for_clocks_that_declare_none() {
    // Declared: the fallback is not used
    let declared = one_clock("<'clk: 50MHz>", "    in d: bit\n    out q: bit");
    let sdc = sdc_of(&declared, Some(400.0)).unwrap().unwrap();
    assert!(
        sdc.contains("create_clock -name {clk} -period 20 "),
        "{sdc}"
    );

    // Not declared: the fallback is its period
    let undeclared = one_clock("<'clk>", "    in d: bit\n    out q: bit");
    let sdc = sdc_of(&undeclared, Some(400.0)).unwrap().unwrap();
    assert!(
        sdc.contains("create_clock -name {clk} -period 2.5 "),
        "{sdc}"
    );

    // Neither: there is nothing to write a clock from
    assert_eq!(
        sdc_of(&undeclared, None).unwrap_err(),
        "clock `clk` has no frequency: give its domain one (`'clk: 100MHz`) or pass \
         --library-frequency"
    );
}

#[test]
fn the_logic_is_fitted_to_the_fastest_clock() {
    let hir = parse_and_build_hir(LINK).expect("the design parses");
    let mir = MirCompiler::new()
        .compile(&hir)
        .expect("the design compiles");
    let constraints = TimingConstraints::from_module(&mir.modules[0], Some(1_000.0));
    assert_eq!(constraints.tightest_period_ps(), Some(5_000.0));
    assert!(constraints.fallback_is_unused());

    let source = one_clock("<'clk>", "    in d: bit\n    out q: bit");
    let hir = parse_and_build_hir(&source).expect("the design parses");
    let mir = MirCompiler::new()
        .compile(&hir)
        .expect("the design compiles");
    let constraints = TimingConstraints::from_module(&mir.modules[0], Some(1_000.0));
    assert_eq!(constraints.tightest_period_ps(), Some(1_000.0));
    assert!(!constraints.fallback_is_unused());
    let constraints = TimingConstraints::from_module(&mir.modules[0], None);
    assert_eq!(constraints.tightest_period_ps(), None);
}

#[test]
fn clocks_made_from_one_another_are_one_domain_to_the_crossing_check() {
    let crossings = |source: &str| {
        let hir = parse_and_build_hir(source).expect("the design parses");
        let mir = MirCompiler::new()
            .compile(&hir)
            .expect("the design compiles");
        CdcAnalyzer::new().analyze_module(&mir.modules[0]).len()
    };
    // 'fast to 'slow is timed, not a crossing
    assert_eq!(crossings(LINK), 0);
    // The same design with 'slow unrelated to 'fast crosses domains
    let unrelated = LINK.replace("'slow: 'fast / 2", "'slow: 100MHz");
    assert_eq!(crossings(&unrelated), 1);
}

#[test]
fn a_delay_must_fit_its_port() {
    let cases = [
        (
            "    in d: bit<'clk>\n    out q: bit<'clk> @ { input_delay: 1ns }",
            "`q` is an output: it takes `output_delay`, not `input_delay`",
        ),
        (
            "    in d: bit<'clk> @ { output_delay: 1ns }\n    out q: bit",
            "`d` is an input: it takes `input_delay`, not `output_delay`",
        ),
        (
            "    in d: bit<'clk> @ { static, input_delay: 1ns }\n    out q: bit",
            "`d` is `static`, so no path through it is timed: it takes no delay",
        ),
        (
            "    in d: bit<'clk> @ { static: true }\n    out q: bit",
            "`static` takes no value",
        ),
        (
            "    in d: bit<'clk> @ { input_delay: 3ns..1ns }\n    out q: bit",
            "a range runs from the earliest delay to the latest",
        ),
        (
            "    in d: bit<'clk> @ { input_delay: 1ns..20% }\n    out q: bit",
            "both ends of a range are times, or both are shares of the period",
        ),
        (
            "    in d: bit<'clk> @ { input_delay: 3 }\n    out q: bit",
            "a delay needs a unit",
        ),
        (
            "    in d: bit<'clk> @ { input_delay: 3furlongs }\n    out q: bit",
            "`furlongs` is not a unit of a delay",
        ),
        (
            "    in d: bit<'clk> @ { input_delay: 1ns, input_delay: 2ns }\n    out q: bit",
            "`input_delay` is given twice",
        ),
        (
            "    in d: bit<'clk> @ { io_delay: 10% }\n    out q: bit",
            "`io_delay` is an entity's default",
        ),
        (
            "    in d: bit<'clk>\n    out q: bit\n    in gate: clock @ { input_delay: 1ns }",
            "`gate` is a clock",
        ),
        (
            "    in d: bit<'other> @ { input_delay: 1ns }\n    out q: bit",
            "`d` has a delay against the clock of 'other, but the entity has no clock port of \
             that domain",
        ),
        (
            "    in d: bit\n    out q: bit\n    constraint timing { hold: 1ns }",
            "`hold` is not a timing setting of an entity",
        ),
        (
            "    in d: bit\n    out q: bit\n    constraint timing { io_delay: 10% }\n    \
             constraint timing { io_delay: 20% }",
            "an entity has one `constraint timing` block",
        ),
    ];
    for (ports, expected) in cases {
        let message = refusal(&one_clock("<'clk: 100MHz>", ports));
        assert!(
            message.contains(expected),
            "{ports}\nexpected: {expected}\ngot: {message}"
        );
    }
}

#[test]
fn a_delay_needs_a_clock_to_be_measured_against() {
    // With one clock, a port of no domain is measured against it
    let one = one_clock(
        "<'clk: 100MHz>",
        "    in d: bit @ { input_delay: 2ns }\n    out q: bit @ { output_delay: 10%..40% }",
    );
    assert_eq!(
        sdc_of(&one, None).unwrap().unwrap(),
        "# Generated by SKALP: timing constraints\n\
         create_clock -name {clk} -period 10 [get_ports {clk}]\n\
         set_input_delay 2 -clock {clk} [get_ports {d}]\n\
         set_output_delay -min 1 -clock {clk} [get_ports {q}]\n\
         set_output_delay -max 4 -clock {clk} [get_ports {q}]\n"
    );

    // With two, the port must say which
    let two = "entity T<'a: 100MHz, 'b: 50MHz> {\n    in ca: clock<'a>\n    in cb: clock<'b>\n    \
               in d: bit @ { input_delay: 2ns }\n    out q: bit\n}\nimpl T { q = d }\n";
    let message = refusal(two);
    assert!(
        message.contains(
            "`d` has a delay, but no clock to measure it against: the entity has 2 clock ports"
        ),
        "{message}"
    );
}

#[test]
fn a_clock_bound_must_make_sense() {
    let cases = [
        ("<'clk: 'clk / 2>", "clock 'clk cannot be made from itself"),
        (
            "<'clk: 'nope * 2>",
            "clock 'clk is made from 'nope, which is not a clock domain declared before it",
        ),
        (
            "<'clk: 5parsecs>",
            "`parsecs` is not a unit of clock frequency",
        ),
        (
            "<'ref: 10MHz, 'clk: 'ref / 0>",
            "a clock made from 'ref needs a whole ratio of at least 1 after `/`",
        ),
    ];
    for (generics, expected) in cases {
        let message = refusal(&one_clock(generics, "    in d: bit\n    out q: bit"));
        assert!(
            message.contains(expected),
            "{generics}\nexpected: {expected}\ngot: {message}"
        );
    }
}

#[test]
fn a_negative_delay_is_kept() {
    // An input that changes before its clock edge arrives
    let source = one_clock(
        "<'clk: 100MHz>",
        "    in d: bit @ { input_delay: -0.25ns..1ns }\n    out q: bit",
    );
    let sdc = sdc_of(&source, None).unwrap().unwrap();
    assert!(
        sdc.contains("set_input_delay -min -0.25 -clock {clk} [get_ports {d}]\n"),
        "{sdc}"
    );
}

/// Inputs that say how sharp their edges are, one that leaves it to the
/// entity, and one that never changes
const DRIVEN: &str = r#"
entity Driven<'clk: 100MHz> {
    in clk: clock<'clk>
    in a: bit[2] @ { input_transition: 0.35ns }
    in b: bit @ { input_delay: 1ns }
    in mode: bit @ { static }
    out q: bit[2]

    constraint timing { input_transition: 120ps }
}

impl Driven {
    signal r: bit[2] = 0

    on(clk.rise) {
        r = mode ? a : {b, b}
    }
    q = r
}
"#;

#[test]
fn an_input_says_how_sharp_its_edge_is_or_takes_the_entitys_word() {
    let sdc = sdc_of(DRIVEN, None).unwrap().unwrap();
    let transitions: Vec<&str> = sdc
        .lines()
        .filter(|line| line.starts_with("set_input_transition"))
        .collect();
    // Each port its own, the rest the entity's; nothing on the port that
    // never changes, on the clock or on an output
    assert_eq!(
        transitions,
        [
            "set_input_transition 0.35 [get_ports {a[0] a[1]}]",
            "set_input_transition 0.12 [get_ports {b}]",
        ],
        "{sdc}"
    );
    assert!(!sdc.contains("set_driving_cell"), "{sdc}");

    // The entity's two settings stand together
    let both = DRIVEN.replace(
        "{ input_transition: 120ps }",
        "{ io_delay: 25%, input_transition: 120ps }",
    );
    let sdc = sdc_of(&both, None).unwrap().unwrap();
    assert!(
        sdc.contains("set_input_transition 0.12 [get_ports {b}]\n")
            && sdc.contains("set_output_delay 2.5 -clock {clk} [get_ports {q[0] q[1]}]\n"),
        "{sdc}"
    );
}

#[test]
fn a_driving_cell_stands_for_what_drives_the_inputs_that_do_not_say() {
    let plain = one_clock(
        "<'clk: 100MHz>",
        "    in d: bit
    out q: bit",
    );
    // Nothing said: no word of it in the constraints
    let sdc = sdc_of(&plain, None).unwrap().unwrap();
    assert!(
        !sdc.contains("set_driving_cell") && !sdc.contains("set_input_transition"),
        "{sdc}"
    );
    let sdc = sdc_driven_by(&plain, "demo_sc__buf_1").unwrap().unwrap();
    assert!(
        sdc.contains("set_driving_cell -lib_cell demo_sc__buf_1 -pin X [get_ports {d}]\n"),
        "{sdc}"
    );
    // An input that says how sharp its edge is keeps its own word
    let sdc = sdc_driven_by(DRIVEN, "demo_sc__buf_1").unwrap().unwrap();
    assert!(
        !sdc.contains("set_driving_cell") && sdc.contains("set_input_transition 0.12"),
        "{sdc}"
    );
    // A cell with more than one input cannot say which pin is meant
    let message = sdc_driven_by(&plain, "demo_sc__nand2_1").unwrap_err();
    assert!(
        message.contains("has 2 inputs and 1 outputs")
            && message.contains("a buffer or an inverter"),
        "{message}"
    );
    let message = sdc_driven_by(&plain, "no_such_cell").unwrap_err();
    assert!(
        message.contains("the library has no cell `no_such_cell`"),
        "{message}"
    );
}

#[test]
fn an_input_transition_must_be_a_time_on_an_input() {
    let cases = [
        (
            "    in d: bit\n    out q: bit @ { input_transition: 0.2ns }",
            "`q` is an output: `input_transition` is how sharp an input's edge is",
        ),
        (
            "    in d: bit @ { input_transition: 10% }\n    out q: bit",
            "input_transition: give a time, as `0.2ns`, not a share of the clock period",
        ),
        (
            "    in d: bit @ { input_transition: 0.1ns..0.2ns }\n    out q: bit",
            "input_transition: give one time, as `0.2ns`, not a range",
        ),
        (
            "    in d: bit @ { input_transition: 0ns }\n    out q: bit",
            "input_transition: an edge takes some time",
        ),
        (
            "    in d: bit @ { input_transition: 0.1ns, input_transition: 0.2ns }\n    out q: bit",
            "`input_transition` is given twice",
        ),
        (
            "    in d: bit\n    out q: bit\n    constraint timing { input_transition: 5% }",
            "input_transition: give a time",
        ),
        (
            "    in d: bit\n    out q: bit\n    constraint timing { drive: 1ns }",
            "`drive` is not a timing setting of an entity: it has `io_delay` and \
             `input_transition`",
        ),
    ];
    for (ports, expected) in cases {
        let message = refusal(&one_clock("<'clk: 100MHz>", ports));
        assert!(message.contains(expected), "{ports}\n{message}");
    }
}

#[test]
fn timing_defaults_belong_to_an_entity() {
    let message = refusal(
        "constraint timing { io_delay: 10% }\n\
         entity T {\n    in clk: clock\n    out q: bit\n}\nimpl T { q = 0 }\n",
    );
    assert!(
        message.contains("`constraint timing` gives one entity's defaults"),
        "{message}"
    );
}

/// A product that is read every other cycle, a configuration register no
/// timed path ends at, and a sum with a fixed time of its own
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
    #[multicycle(2)]
    signal prod: bit[8] = 0
    #[false_path]
    signal cfg_r: bit[2] = 0
    #[max_delay(3.5ns)]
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

/// The pins a command of the SDC file names: the one line that starts
/// with `command`
fn pins_of<'a>(sdc: &'a str, command: &str) -> Vec<&'a str> {
    let lines: Vec<&str> = sdc.lines().filter(|l| l.starts_with(command)).collect();
    assert_eq!(lines.len(), 1, "one `{command}` line in:\n{sdc}");
    let (_, pins) = lines[0]
        .split_once("[get_pins {")
        .unwrap_or_else(|| panic!("`{}` names pins", lines[0]));
    pins.trim_end_matches("}]").split(' ').collect()
}

/// Every pin is the data pin of a flip-flop instance, each named once
fn assert_data_pins(pins: &[&str], count: usize, sdc: &str) {
    assert_eq!(pins.len(), count, "{pins:?}\n{sdc}");
    let unique: std::collections::HashSet<_> = pins.iter().collect();
    assert_eq!(unique.len(), count, "{pins:?}");
    for pin in pins {
        let instance = pin.strip_suffix("/D").unwrap_or_else(|| panic!("{pin}"));
        let number = instance
            .strip_prefix('U')
            .unwrap_or_else(|| panic!("{pin}"));
        assert!(number.parse::<u32>().is_ok(), "{pin}");
    }
}

#[test]
fn a_registers_timing_exception_is_written_on_its_flip_flops() {
    let sdc = sdc_of(EXCEPTIONS, None).unwrap().unwrap();

    // Two periods to arrive, and held only past the edge that launched it
    let setup = pins_of(&sdc, "set_multicycle_path 2 -setup -to ");
    assert_data_pins(&setup, 8, &sdc);
    assert_eq!(setup, pins_of(&sdc, "set_multicycle_path 1 -hold -to "));

    let untimed = pins_of(&sdc, "set_false_path -to ");
    assert_data_pins(&untimed, 2, &sdc);

    let bounded = pins_of(&sdc, "set_max_delay 3.5 -to ");
    assert_data_pins(&bounded, 4, &sdc);

    // `a_r` has no exception: 14 of the 18 flip-flops are named, each once
    let all: std::collections::HashSet<_> = setup.iter().chain(&untimed).chain(&bounded).collect();
    assert_eq!(all.len(), 14, "{sdc}");
}

/// The exceptions hold where the register is declared in an entity the
/// top one instantiates, built as `skalp build` builds it (one netlist of
/// the whole design, the standard library behind the operators)
#[test]
fn a_timing_exception_below_the_top_entity_is_kept() {
    use skalp_lir::gate_netlist::{ff_timing_exception, TimingException};

    let source = r#"
        entity Top<'clk: 100MHz> {
            in clk: clock<'clk>
            in a: bit[4]
            in b: bit[4]
            out q: bit[4]
        }
        impl Top {
            signal first: bit[4] = 0
            on(clk.rise) {
                first = a
            }
            inst slow = Slow { clk: clk, a: first, b: b }
            q = slow.q
        }
        entity Slow<'clk: 100MHz> {
            in clk: clock<'clk>
            in a: bit[4]
            in b: bit[4]
            out q: bit[4]
        }
        impl Slow {
            #[multicycle(3)]
            signal total: bit[4] = 5
            on(clk.rise) {
                total = a + b
            }
            q = total
        }
    "#;
    let dir = tempfile::TempDir::new().expect("a scratch directory");
    let path = dir.path().join("design.sk");
    std::fs::write(&path, source).expect("the design is written");
    let context = skalp_frontend::parse_and_build_compilation_context(&path)
        .expect("the design parses with the standard library");
    let mir = MirCompiler::new()
        .compile_to_mir_with_modules(&context.main_hir, &context.module_hirs)
        .expect("the design compiles");
    // A clock lifetime is no generic argument: `Slow` is hardware as it
    // stands, and there is one of it. (A second copy was once made for the
    // instance; the first, instantiated by nothing, could then be taken
    // for the top of the design, and was a second module of the same name
    // in the SystemVerilog.)
    let named = |name: &str| mir.modules.iter().filter(|m| m.name == name).count();
    assert_eq!((named("Top"), named("Slow")), (1, 1));
    assert_eq!(mir.top_module().map(|m| m.name.as_str()), Some("Top"));

    let liberty = parse_liberty(LIBERTY).expect("the fixture library parses");
    let (library, _) = import_liberty(&liberty, &[]).expect("the fixture library imports");
    let (hierarchy, _) = skalp_lir::lower_mir_hierarchical_for_optimize_first(&mir);
    let flat = hierarchy.flatten();

    // Flattening keeps what the source says of the register
    let total = flat
        .signals
        .iter()
        .find(|s| s.name.ends_with("total") && s.timing_exception.is_some())
        .unwrap_or_else(|| panic!("`total` keeps its exception"));
    assert_eq!(total.timing_exception, Some(TimingException::Multicycle(3)));
    assert_eq!(total.initial, Some(5));

    let mut netlist = synthesize(&flat, &library, SynthPreset::Balanced).netlist;
    fit_to_library(&mut netlist, &library).expect("the netlist fits the library");
    let with = |exception| {
        netlist
            .cells
            .iter()
            .filter(|c| ff_timing_exception(c) == exception)
            .filter(|c| c.clock.is_some())
            .count()
    };
    assert_eq!(with(Some(TimingException::Multicycle(3))), 4);
    assert_eq!(with(None), 4, "`first` is timed as usual");

    let top = mir
        .modules
        .iter()
        .find(|m| m.name == "Top")
        .expect("the top module");
    let constraints = TimingConstraints::from_module(top, None);
    let sdc = write_sdc(&netlist, &library, &constraints)
        .unwrap()
        .unwrap();
    assert_data_pins(&pins_of(&sdc, "set_multicycle_path 3 -setup -to "), 4, &sdc);
    assert_data_pins(&pins_of(&sdc, "set_multicycle_path 2 -hold -to "), 4, &sdc);
}

#[test]
fn a_timing_exception_that_cannot_be_honoured_is_refused() {
    let design = |attribute: &str, declaration: &str| {
        format!(
            "entity T<'clk: 100MHz> {{\n    in clk: clock<'clk>\n    in d: bit\n    out q: bit\n}}\n\
             impl T {{\n    {attribute}\n    {declaration}\n    signal other: bit = 0\n    \
             on(clk.rise) {{ r = d\n other = r }}\n    q = other\n}}\n"
        )
    };
    let register = "signal r: bit = 0";
    let cases = [
        (
            "#[multicycle(1)]",
            "the number of clock periods must be 2 or more",
        ),
        (
            "#[multicycle]",
            "#[multicycle(N)] takes the number of clock periods",
        ),
        ("#[false_path(2)]", "#[false_path] takes no argument"),
        ("#[max_delay(3)]", "a delay needs a unit"),
        ("#[max_delay(0ns)]", "the time must be more than zero"),
        ("#[max_delay]", "#[max_delay(T)] takes the time"),
    ];
    for (attribute, expected) in cases {
        let message = refusal(&design(attribute, register));
        assert!(
            message.contains(expected),
            "{attribute}\nexpected: {expected}\ngot: {message}"
        );
        assert_eq!(message.matches(expected).count(), 1, "said once: {message}");
    }

    // On a port there is no register to end at
    let on_a_port = "entity T<'clk: 100MHz> {\n    in clk: clock<'clk>\n    #[false_path]\n    \
                     in d: bit\n    out q: bit\n}\nimpl T {\n    signal r: bit = 0\n    \
                     on(clk.rise) { r = d }\n    q = r\n}\n";
    let message = refusal(on_a_port);
    assert!(
        message.contains("#[false_path] belongs on the declaration of the register"),
        "{message}"
    );

    // A signal that is only a wire ends no timed path
    let on_a_wire = "entity T<'clk: 100MHz> {\n    in clk: clock<'clk>\n    in d: bit\n    \
                     out q: bit\n}\nimpl T {\n    #[multicycle(2)]\n    signal w: bit\n    \
                     signal r: bit = 0\n    w = !d\n    on(clk.rise) { r = w }\n    q = r\n}\n";
    let hir = parse_and_build_hir(on_a_wire).expect("the design parses");
    let message = MirCompiler::new()
        .compile(&hir)
        .expect_err("an exception on a wire is refused");
    assert!(
        message.contains("#[multicycle(2)] on signal `w` of `T`: the signal is not a register"),
        "{message}"
    );
}

/// A register of an async entity loads when its block's matched delay has
/// covered the paths into it: there is no clock period for an exception
/// to change, and each one is refused, saying so.
#[test]
fn an_exception_on_a_register_of_an_async_entity_is_refused() {
    for (attribute, named) in [
        ("#[false_path]", "#[false_path]"),
        ("#[multicycle(2)]", "#[multicycle(2)]"),
        ("#[max_delay(3ns)]", "#[max_delay(3000ps)]"),
    ] {
        let source = format!(
            "async entity Starter {{\n    in i: stream<bit[8]>\n    out o: stream<bit[8]>\n}}\n\
             impl Starter {{\n    {attribute}\n    signal primed: bit = 0\n    on() {{\n        \
             if primed == 0 {{\n            o.send(8'h01)\n            primed = 1\n        \
             }} else {{\n            let v: bit[8] = i.recv()\n            primed = 0\n        \
             }}\n    }}\n}}\n"
        );
        let hir = parse_and_build_hir(&source).expect("the design parses");
        let message = MirCompiler::new()
            .compile(&hir)
            .expect_err("an exception in an async entity is refused");
        assert!(
            message.contains(&format!(
                "{named} on signal `primed` of the async entity `Starter`: a self-timed \
                 block has no clock period for the attribute to change."
            )),
            "{attribute}: {message}"
        );
        assert!(!message.contains("is not a register"), "{message}");
    }
    // The same entity without the attribute compiles
    let plain = "async entity Starter {\n    in i: stream<bit[8]>\n    out o: stream<bit[8]>\n}\n\
                 impl Starter {\n    signal primed: bit = 0\n    on() {\n        \
                 if primed == 0 {\n            o.send(8'h01)\n            primed = 1\n        \
                 } else {\n            let v: bit[8] = i.recv()\n            primed = 0\n        \
                 }\n    }\n}\n";
    let hir = parse_and_build_hir(plain).expect("the design parses");
    MirCompiler::new()
        .compile(&hir)
        .expect("the entity compiles without an exception");
}

/// A register of the `'fast` side makes the clock `half` of the slow
/// side. `relation` is the slow domain's bound, `slow_clock` the type of
/// `half`, and `divider` what makes it: a register that toggles, bit 2 of
/// a counter, or a register that toggles when the port `en` says.
fn divided(relation: &str, slow_clock: &str, divider: &str) -> String {
    let (state, next, tap) = match divider {
        "toggle" => ("signal toggle: bit = 0", "toggle = !toggle", "toggle"),
        "counter" => ("signal count: bit[3] = 0", "count = count + 1", "count[2]"),
        "enabled" => (
            "signal toggle: bit = 0",
            "if (en) {\n                toggle = !toggle\n            }",
            "toggle",
        ),
        other => panic!("divider {other}"),
    };
    let reset = state.split([' ', ':']).nth(1).expect("the register's name");
    format!(
        r#"
entity Div<'fast: 200MHz{relation}, 'aux: 10MHz> {{
    in clk: clock<'fast>
    in aux_clk: clock<'aux>
    in rst: reset
    in en: bit<'fast>
    in d: bit[4]<'fast>
    in a: bit<'aux>
    out q: bit[4]
    out flag: bit<'aux>
}}
impl Div {{
    signal half: {slow_clock}
    {state}
    signal stage: bit[4]<'fast> = 0
    signal held: bit[4] = 0
    signal seen: bit<'aux> = 0
    on(clk.rise) {{
        if (rst) {{
            {reset} = 0
        }} else {{
            {next}
        }}
        stage = d ^ {{en, en, en, en}}
    }}
    half = {tap} as clock
    on(half.rise) {{
        held = stage
    }}
    on(aux_clk.rise) {{
        seen = a
    }}
    q = held
    flag = seen
}}
"#
    )
}

/// The one line of the SDC file that starts with `command`
fn line_of<'a>(sdc: &'a str, command: &str) -> &'a str {
    let lines: Vec<&str> = sdc.lines().filter(|l| l.starts_with(command)).collect();
    assert_eq!(lines.len(), 1, "one `{command}` line in:\n{sdc}");
    lines[0]
}

/// A clock made inside the design by a divider register is declared at
/// that register's output, under the name the source gives the clock: the
/// tools time nothing on a clock they are not told of. Its ratio is the
/// one the divider has, counted on its logic. It is timed together with
/// the clock it is made from, and the ports whose registers it clocks are
/// measured against it.
#[test]
fn a_clock_made_by_a_divider_register_is_declared() {
    for (relation, slow_clock, divider, ratio) in [
        (", 'slow: 'fast / 2", "clock<'slow>", "toggle", 2),
        (", 'slow: 'fast / 8", "clock<'slow>", "counter", 8),
        // Nothing declared: what the divider does
        ("", "clock", "toggle", 2),
        ("", "clock", "counter", 8),
        // A divider that waits for a port cannot be counted: what the
        // source declares, and half the clock where it declares nothing
        (", 'slow: 'fast / 6", "clock<'slow>", "enabled", 6),
        ("", "clock", "enabled", 2),
    ] {
        let case = format!("{divider} {relation}");
        let source = divided(relation, slow_clock, divider);
        let sdc = sdc_of(&source, None).unwrap().unwrap();
        let generated = line_of(&sdc, "create_generated_clock ");
        let pins = generated
            .strip_prefix("create_generated_clock -name {half} -source ")
            .unwrap_or_else(|| panic!("{case}: {generated}"));
        // From the divider's clock pin to its output pin
        let parts: Vec<&str> = pins.split(' ').collect();
        assert_eq!(parts.len(), 6, "{generated}");
        assert_eq!(
            (parts[0], parts[2]),
            ("[get_pins", "-divide_by"),
            "{generated}"
        );
        assert_eq!(parts[3], ratio.to_string(), "{case}: {generated}");
        let instance = parts[1]
            .strip_prefix('{')
            .and_then(|pin| pin.strip_suffix("/CLK}]"))
            .unwrap_or_else(|| panic!("{generated}"));
        assert_eq!(parts[5], format!("{{{instance}/Q}}]"), "{generated}");

        // After the clock it divides, and in its group
        let clock = sdc
            .find("create_clock -name {clk} -period 5 ")
            .expect("clk");
        assert!(clock < sdc.find(generated).unwrap(), "{sdc}");
        let groups = line_of(&sdc, "set_clock_groups ");
        assert!(
            groups.contains(" -group {clk half}") && groups.contains(" -group {aux_clk}"),
            "{sdc}"
        );
        // `q` leaves registers on the divided clock: a fifth of its period
        assert!(
            sdc.contains(&format!(
                "set_output_delay {} -clock {{half}} [get_ports {{q[0] q[1] q[2] q[3]}}]\n",
                f64::from(ratio)
            )),
            "{case}: {sdc}"
        );
    }
}

/// A declared ratio the divider does not have is refused: a made clock
/// declared slower than it is would let every path on it pass a check it
/// fails in the circuit.
#[test]
fn a_declared_ratio_the_divider_does_not_have_is_refused() {
    for (relation, divider, register, has) in [
        (", 'slow: 'fast / 4", "toggle", "toggle", 2),
        (", 'slow: 'fast / 4", "counter", "count[2]", 8),
        (", 'slow: 'fast / 16", "counter", "count[2]", 8),
    ] {
        let declared = relation.rsplit(' ').next().unwrap();
        let refusal = sdc_of(&divided(relation, "clock<'slow>", divider), None).unwrap_err();
        assert_eq!(
            refusal,
            format!(
                "the clock `half` is declared {declared} times slower than the clock of the \
                 register `{register}` that makes it, but that register divides its clock by \
                 {has}: declare the clock's domain as that clock `/ {has}`, or build the \
                 divider for {declared}"
            )
        );
    }
}
