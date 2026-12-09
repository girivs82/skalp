//! Timing constraints declared in the source reach the SDC file
//!
//! A clock's period comes from its domain, clocks made from one another
//! are timed together, and a port's delay outside the design comes from
//! its `@ { ... }` block or the entity's `constraint timing` default. What
//! cannot be honoured is refused when the design is compiled.

use skalp_frontend::hir::{ClockRelation, DelayAmount, IoDelay};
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
    let lir = lower_mir_module_to_lir(module);
    let mut netlist = synthesize(&lir.lir, &library, SynthPreset::Balanced).netlist;
    fit_to_library(&mut netlist, &library).expect("the netlist fits the library");
    write_sdc(&netlist, &constraints)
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
