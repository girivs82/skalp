//! Designs mapped onto a PDK-style Liberty library behave as written
//!
//! Each test compiles a design, maps it onto the cells of
//! `tests/fixtures/pdk/demo_sc.lib` (pin names and function strings in the
//! style of sky130_fd_sc_hd), writes the structural Verilog a place and
//! route flow would read, and then simulates *that text*: every instance is
//! evaluated from its cell's Liberty `function`, `ff` and `latch`
//! description, by pin name. The simulator below knows nothing of how the
//! mapper orders pins or treats resets, so a pin connected in the wrong
//! order, a reset of the wrong polarity or a wrong cell shows up as wrong
//! behaviour.

use skalp_frontend::parse_and_build_hir;
use skalp_lir::liberty::{import_liberty, parse_liberty, BoolExpr, Group};
use skalp_lir::pdk_netlist::{fit_to_library, write_structural_verilog};
use skalp_lir::{lower_mir_module_to_lir, synthesize, SynthPreset};
use skalp_mir::MirCompiler;
use std::collections::HashMap;

const LIBERTY: &str = include_str!("../fixtures/pdk/demo_sc.lib");

/// Compile `source` and write its netlist on the demo library's cells
fn build(source: &str, preset: SynthPreset) -> String {
    let liberty = parse_liberty(LIBERTY).expect("the fixture library parses");
    let (library, _) = import_liberty(&liberty, &[]).expect("the fixture library imports");
    let hir = parse_and_build_hir(source).expect("the design parses");
    let mir = MirCompiler::new()
        .compile(&hir)
        .expect("the design compiles");
    let module = mir.modules.first().expect("the design has a module");
    let lir = lower_mir_module_to_lir(module);
    let mut netlist = synthesize(&lir.lir, &library, preset).netlist;
    fit_to_library(&mut netlist, &library).expect("the netlist fits the library");
    write_structural_verilog(&netlist, &library).expect("the netlist can be written")
}

/// One instance of the written netlist
struct Instance {
    cell: String,
    /// Pin name to net name
    pins: HashMap<String, String>,
}

/// A gate-level simulator driven by the Liberty file alone
struct LibertySim {
    liberty: Group,
    instances: Vec<Instance>,
    nets: HashMap<String, bool>,
    /// Stored value of each flip-flop or latch, by instance index
    state: HashMap<usize, bool>,
}

impl LibertySim {
    fn new(verilog: &str) -> Self {
        let mut instances: Vec<Instance> = Vec::new();
        let mut in_body = false;
        for line in verilog.lines() {
            let line = line.trim();
            if line == ");" {
                in_body = true;
            } else if let Some(rest) = line.strip_prefix('.') {
                // .PIN(net) or .PIN(net),
                let (pin, net) = rest.split_once('(').expect("a pin connection");
                let net = net
                    .trim_end_matches(',')
                    .strip_suffix(')')
                    .expect("a closed connection");
                instances
                    .last_mut()
                    .expect("a connection follows an instance")
                    .pins
                    .insert(pin.to_string(), net.trim().to_string());
            } else if in_body && line.ends_with('(') {
                let cell = line.split_whitespace().next().expect("a cell name");
                instances.push(Instance {
                    cell: cell.to_string(),
                    pins: HashMap::new(),
                });
            }
        }
        assert!(!instances.is_empty(), "no instances in:\n{verilog}");
        Self {
            liberty: parse_liberty(LIBERTY).unwrap(),
            instances,
            nets: HashMap::new(),
            state: HashMap::new(),
        }
    }

    fn cell(&self, instance: &Instance) -> &Group {
        self.liberty
            .groups_of("cell")
            .find(|c| c.name() == instance.cell)
            .unwrap_or_else(|| {
                panic!(
                    "the netlist uses `{}`, which the library lacks",
                    instance.cell
                )
            })
    }

    /// Value of a cell expression: pins read their nets, and the state
    /// variable reads the instance's stored value
    fn eval(&self, index: usize, text: &str) -> bool {
        let instance = &self.instances[index];
        BoolExpr::parse(text).unwrap().eval(&|name| {
            if name == "IQ" {
                return self.state.get(&index).copied().unwrap_or(false);
            }
            let net = instance
                .pins
                .get(name)
                .unwrap_or_else(|| panic!("pin {name} of a {} is not connected", instance.cell));
            self.nets.get(net).copied().unwrap_or(false)
        })
    }

    /// Let combinational logic, latches and asynchronous clears settle
    fn settle(&mut self) {
        for _ in 0..1000 {
            let mut changed = false;
            for index in 0..self.instances.len() {
                let cell = self.cell(&self.instances[index]).clone();
                let stateful = cell.group("ff").or_else(|| cell.group("latch"));
                if let Some(clear) = stateful.and_then(|g| g.simple("clear")) {
                    if self.eval(index, clear) && self.state.insert(index, false) != Some(false) {
                        changed = true;
                    }
                }
                if let Some(latch) = cell.group("latch") {
                    if self.eval(index, latch.simple("enable").unwrap()) {
                        let data = self.eval(index, latch.simple("data_in").unwrap());
                        if self.state.insert(index, data) != Some(data) {
                            changed = true;
                        }
                    }
                }
                for pin in cell.groups_of("pin") {
                    let (Some(function), Some(net)) = (
                        pin.simple("function"),
                        self.instances[index].pins.get(pin.name()),
                    ) else {
                        continue;
                    };
                    let value = self.eval(index, function);
                    if self.nets.insert(net.clone(), value) != Some(value) {
                        changed = true;
                    }
                }
            }
            if !changed {
                return;
            }
        }
        panic!("the netlist does not settle");
    }

    fn set(&mut self, net: &str, value: bool) {
        self.nets.insert(net.to_string(), value);
    }

    fn set_bus(&mut self, name: &str, width: usize, value: u64) {
        for bit in 0..width {
            self.set(&format!("{name}[{bit}]"), (value >> bit) & 1 == 1);
        }
    }

    fn get(&self, net: &str) -> bool {
        *self
            .nets
            .get(net)
            .unwrap_or_else(|| panic!("no net `{net}`"))
    }

    fn get_bus(&self, name: &str, width: usize) -> u64 {
        (0..width).fold(0, |acc, bit| {
            acc | (self.get(&format!("{name}[{bit}]")) as u64) << bit
        })
    }

    /// A rising edge on `clock`: every flip-flop on it loads at once
    fn rising_edge(&mut self, clock: &str) {
        self.set(clock, false);
        self.settle();
        let mut loads = Vec::new();
        for index in 0..self.instances.len() {
            let cell = self.cell(&self.instances[index]).clone();
            let Some(ff) = cell.group("ff") else { continue };
            let clock_pin = ff.simple("clocked_on").unwrap();
            if self.instances[index]
                .pins
                .get(clock_pin)
                .map(String::as_str)
                == Some(clock)
            {
                loads.push((index, self.eval(index, ff.simple("next_state").unwrap())));
            }
        }
        for (index, value) in loads {
            self.state.insert(index, value);
        }
        self.set(clock, true);
        self.settle();
    }

    fn count(&self, cell: &str) -> usize {
        self.instances.iter().filter(|i| i.cell == cell).count()
    }
}

#[test]
fn combinational_logic_matches_on_every_input() {
    let source = r#"
        entity Alu {
            in a: bit[4]
            in b: bit[4]
            in op: bit[2]
            out y: bit[4]
            out zero: bit
        }
        impl Alu {
            signal r: bit[4]
            r = match op {
                0 => a + b,
                1 => a - b,
                2 => a & b,
                _ => a ^ b
            }
            y = r
            zero = if r == 0 { 1 } else { 0 }
        }
    "#;
    for preset in [SynthPreset::Quick, SynthPreset::Balanced] {
        let mut sim = LibertySim::new(&build(source, preset));
        for a in 0..16u64 {
            for b in 0..16u64 {
                for op in 0..4u64 {
                    sim.set_bus("a", 4, a);
                    sim.set_bus("b", 4, b);
                    sim.set_bus("op", 2, op);
                    sim.settle();
                    let want = match op {
                        0 => (a + b) & 15,
                        1 => a.wrapping_sub(b) & 15,
                        2 => a & b,
                        _ => a ^ b,
                    };
                    assert_eq!(
                        sim.get_bus("y", 4),
                        want,
                        "a={a} b={b} op={op} ({preset:?})"
                    );
                    assert_eq!(
                        sim.get("zero"),
                        want == 0,
                        "a={a} b={b} op={op} ({preset:?})"
                    );
                }
            }
        }
    }
}

#[test]
fn a_counter_with_enable_and_synchronous_reset_counts() {
    let source = r#"
        entity Counter {
            in clk: clock
            in rst: reset
            in en: bit
            out count: bit[4]
        }
        impl Counter {
            signal c: bit[4] = 0
            on(clk.rise) {
                if (rst) {
                    c = 0
                } else if (en) {
                    c = c + 1
                }
            }
            count = c
        }
    "#;
    let mut sim = LibertySim::new(&build(source, SynthPreset::Balanced));
    sim.set("rst", true);
    sim.set("en", false);
    sim.rising_edge("clk");
    assert_eq!(sim.get_bus("count", 4), 0);

    let mut want = 0u64;
    sim.set("rst", false);
    // Count past the wrap, with the enable dropping now and then
    for step in 0..40 {
        let en = step % 5 != 3;
        sim.set("en", en);
        sim.rising_edge("clk");
        if en {
            want = (want + 1) & 15;
        }
        assert_eq!(sim.get_bus("count", 4), want, "step {step}");
    }
    sim.set("rst", true);
    sim.rising_edge("clk");
    assert_eq!(sim.get_bus("count", 4), 0);
}

#[test]
fn an_active_high_asynchronous_reset_reaches_the_active_low_pin_inverted() {
    let source = r#"
        entity Reg {
            in clk: clock
            in rst: reset(active_high)
            in d: bit[3]
            out q: bit[3]
        }
        impl Reg {
            signal r: bit[3] = 0
            on(clk.rise, rst.active) {
                if (rst) {
                    r = 0
                } else {
                    r = d
                }
            }
            q = r
        }
    "#;
    let verilog = build(source, SynthPreset::Balanced);
    let mut sim = LibertySim::new(&verilog);
    assert_eq!(sim.count("demo_sc__dfrtp_1"), 3, "{verilog}");

    sim.set("rst", false);
    sim.set_bus("d", 3, 0b101);
    sim.rising_edge("clk");
    assert_eq!(sim.get_bus("q", 3), 0b101);

    // The reset takes effect with no clock edge
    sim.set("rst", true);
    sim.settle();
    assert_eq!(sim.get_bus("q", 3), 0);
    // and holds through one
    sim.set_bus("d", 3, 0b111);
    sim.rising_edge("clk");
    assert_eq!(sim.get_bus("q", 3), 0);

    sim.set("rst", false);
    sim.rising_edge("clk");
    assert_eq!(sim.get_bus("q", 3), 0b111);
}

#[test]
fn an_active_low_asynchronous_reset_drives_the_pin_directly() {
    let source = r#"
        entity Reg {
            in clk: clock
            in rst_n: reset(active_low)
            in d: bit[2]
            out q: bit[2]
        }
        impl Reg {
            signal r: bit[2] = 0
            on(clk.rise, rst_n.active) {
                if (!rst_n) {
                    r = 0
                } else {
                    r = d
                }
            }
            q = r
        }
    "#;
    let verilog = build(source, SynthPreset::Balanced);
    // No inverter pair between the port and the pin
    assert_eq!(verilog.matches(".RESET_B(rst_n)").count(), 2, "{verilog}");
    assert!(!verilog.contains("demo_sc__inv_1"), "{verilog}");

    let mut sim = LibertySim::new(&verilog);
    sim.set("rst_n", true);
    sim.set_bus("d", 2, 0b11);
    sim.rising_edge("clk");
    assert_eq!(sim.get_bus("q", 2), 0b11);
    sim.set("rst_n", false);
    sim.settle();
    assert_eq!(sim.get_bus("q", 2), 0);
    sim.set("rst_n", true);
    sim.set_bus("d", 2, 0b10);
    sim.rising_edge("clk");
    assert_eq!(sim.get_bus("q", 2), 0b10);
}

#[test]
fn a_register_that_resets_to_ones_reads_back_ones() {
    let source = r#"
        entity Ones {
            in clk: clock
            in rst: reset(active_high)
            in d: bit[2]
            out q: bit[2]
        }
        impl Ones {
            signal r: bit[2] = 3
            on(clk.rise, rst.active) {
                if (rst) {
                    r = 3
                } else {
                    r = d
                }
            }
            q = r
        }
    "#;
    let mut sim = LibertySim::new(&build(source, SynthPreset::Balanced));
    sim.set("rst", true);
    sim.set_bus("d", 2, 0);
    sim.settle();
    assert_eq!(sim.get_bus("q", 2), 3);
    sim.set("rst", false);
    for d in [0b01, 0b10, 0b00, 0b11] {
        sim.set_bus("d", 2, d);
        sim.rising_edge("clk");
        assert_eq!(sim.get_bus("q", 2), d);
    }
}

/// The register's data already holds the synchronous reset (`!rst & next`),
/// so no reset multiplexer follows it: one flop per bit, and no multiplexer
/// or tie cell at all in a free-running counter.
#[test]
fn a_synchronous_reset_is_applied_once() {
    let source = r#"
        entity Counter {
            in clk: clock
            in rst: reset
            out count: bit[8]
        }
        impl Counter {
            signal c: bit[8] = 0
            on(clk.rise) {
                if (rst) {
                    c = 0
                } else {
                    c = c + 1
                }
            }
            count = c
        }
    "#;
    for preset in [SynthPreset::Quick, SynthPreset::Balanced] {
        let mut sim = LibertySim::new(&build(source, preset));
        assert_eq!(sim.count("demo_sc__dfxtp_1"), 8, "{preset:?}");
        assert_eq!(sim.count("demo_sc__mux2_1"), 0, "{preset:?}");
        assert_eq!(sim.count("demo_sc__conb_1"), 0, "{preset:?}");

        sim.set("rst", true);
        sim.rising_edge("clk");
        assert_eq!(sim.get_bus("count", 8), 0, "{preset:?}");
        sim.set("rst", false);
        for want in 1..=300u64 {
            sim.rising_edge("clk");
            assert_eq!(sim.get_bus("count", 8), want & 255, "{preset:?}");
        }
        // The reset wins from any count
        sim.set("rst", true);
        sim.rising_edge("clk");
        assert_eq!(sim.get_bus("count", 8), 0, "{preset:?}");
    }
}

/// The reset pin of the flop overrides its data, so the data is not gated
/// with the reset as well: the reset reaches the reset pins and nothing else.
#[test]
fn an_asynchronous_reset_reaches_only_the_reset_pins() {
    let source = r#"
        entity Counter {
            in clk: clock
            in rst_n: reset(active_low)
            in load: bit
            in d: bit[8]
            out count: bit[8]
        }
        impl Counter {
            signal c: bit[8]
            on(clk.rise, rst_n.active) {
                if (!rst_n) {
                    c = 0
                } else if (load) {
                    c = d
                } else {
                    c = c + 1
                }
            }
            count = c
        }
    "#;
    for preset in [SynthPreset::Quick, SynthPreset::Balanced] {
        let verilog = build(source, preset);
        assert_eq!(
            verilog.matches(".RESET_B(rst_n)").count(),
            8,
            "{preset:?}\n{verilog}"
        );
        assert_eq!(
            verilog.matches("(rst_n)").count(),
            8,
            "{preset:?}: the reset feeds logic\n{verilog}"
        );

        let mut sim = LibertySim::new(&verilog);
        sim.set("load", false);
        sim.set_bus("d", 8, 0);
        sim.set("rst_n", false);
        sim.settle();
        assert_eq!(sim.get_bus("count", 8), 0, "{preset:?}");
        // A clock edge in reset loads nothing
        sim.set("load", true);
        sim.set_bus("d", 8, 0xa5);
        sim.rising_edge("clk");
        assert_eq!(sim.get_bus("count", 8), 0, "{preset:?}");

        sim.set("rst_n", true);
        sim.rising_edge("clk");
        assert_eq!(sim.get_bus("count", 8), 0xa5, "{preset:?}");
        sim.set("load", false);
        let mut want = 0xa5u64;
        for _ in 0..300 {
            sim.rising_edge("clk");
            want = (want + 1) & 255;
            assert_eq!(sim.get_bus("count", 8), want, "{preset:?}");
        }
        // The reset clears it without a clock
        sim.set("rst_n", false);
        sim.settle();
        assert_eq!(sim.get_bus("count", 8), 0, "{preset:?}");
    }
}

/// Cells the named gates do not describe (an AND-OR, a NAND with an
/// inverted input) are mapped by their truth tables, each pin taking the
/// right signal.
#[test]
fn compound_cells_are_used_for_the_functions_they_compute() {
    let source = r#"
        entity Compound {
            in a: bit
            in b: bit
            in c: bit
            out and_or: bit
            out majority: bit
            out nand_b: bit
        }
        impl Compound {
            and_or = (b & c) | a
            majority = (a & b) | (b & c) | (a & c)
            nand_b = ~(~c & a)
        }
    "#;
    for preset in [SynthPreset::Quick, SynthPreset::Balanced] {
        let verilog = build(source, preset);
        let mut sim = LibertySim::new(&verilog);
        // One cell each for the AND-OR and the NAND; the majority is one
        // maj3 or two AND-OR cells, as the optimizer left it
        assert!(sim.count("demo_sc__a21o_1") >= 1, "{preset:?}\n{verilog}");
        assert_eq!(sim.count("demo_sc__nand2b_1"), 1, "{preset:?}\n{verilog}");
        assert!(sim.instances.len() <= 4, "{preset:?}\n{verilog}");
        assert_eq!(sim.count("demo_sc__inv_1"), 0, "{preset:?}\n{verilog}");
        // (b & c) | a: the OR input is the cell's B1
        assert!(verilog.contains(".B1(a)"), "{preset:?}\n{verilog}");
        // ~(~c & a) = c | ~a: the inverted pin takes c
        assert!(verilog.contains(".A_N(c)"), "{preset:?}\n{verilog}");

        for row in 0..8u64 {
            let (a, b, c) = (row & 1 == 1, row & 2 == 2, row & 4 == 4);
            sim.set("a", a);
            sim.set("b", b);
            sim.set("c", c);
            sim.settle();
            assert_eq!(sim.get("and_or"), (b && c) || a, "{preset:?} row {row}");
            assert_eq!(
                sim.get("majority"),
                (a && b) || (b && c) || (a && c),
                "{preset:?} row {row}"
            );
            assert_eq!(sim.get("nand_b"), !(!c && a), "{preset:?} row {row}");
        }
    }
}

/// The equivalence checker and the gate-level primitive evaluator read a
/// truth-table cell as the function its Liberty entry gives: a netlist that
/// uses such cells is proven equal to the design it was made from.
#[test]
fn a_netlist_with_compound_cells_is_proven_equivalent() {
    use skalp_formal::{check_sequential_equivalence_sat, GateNetlistToAig, LirToAig};
    use skalp_lir::tech_library::CellFunction;

    let source = r#"
        entity Alu {
            in clk: clock
            in a: bit[4]
            in b: bit[4]
            in op: bit[2]
            out y: bit[4]
        }
        impl Alu {
            signal r: bit[4]
            on(clk.rise) {
                r = match op {
                    0 => a + b,
                    1 => a - b,
                    2 => (a & b) | ~r,
                    _ => a ^ b
                }
            }
            y = r
        }
    "#;
    let liberty = parse_liberty(LIBERTY).expect("the fixture library parses");
    let (library, _) = import_liberty(&liberty, &[]).expect("the fixture library imports");
    let hir = parse_and_build_hir(source).expect("the design parses");
    let mir = MirCompiler::new()
        .compile(&hir)
        .expect("the design compiles");
    let lir = lower_mir_module_to_lir(mir.modules.first().expect("a module"));
    for preset in [SynthPreset::Quick, SynthPreset::Balanced] {
        let netlist = synthesize(&lir.lir, &library, preset).netlist;
        let tables = netlist
            .cells
            .iter()
            .filter(|c| matches!(c.function, Some(CellFunction::Table { .. })))
            .count();
        // The quick preset maps for speed alone, which simple gates in
        // either polarity give; with area recovery the compound cells win
        if matches!(preset, SynthPreset::Balanced) {
            assert!(tables > 0, "{preset:?}: no truth-table cell was used");
        }

        let lir_aig = LirToAig::new().convert_sequential(&lir.lir);
        let gate_aig = GateNetlistToAig::new().convert_sequential(&netlist);
        let result =
            check_sequential_equivalence_sat(&lir_aig, &gate_aig, false).expect("the check runs");
        assert!(result.equivalent, "{preset:?}: the netlist differs");
    }
}

/// With the library's own delays, the clock period decides how fast the
/// logic has to be: without one the mapper builds the smallest netlist, and
/// a period too short to meet gets the fastest, which is no smaller. Both
/// compute the same function.
#[test]
fn the_clock_period_trades_area_for_speed() {
    use skalp_formal::{check_sequential_equivalence_sat, GateNetlistToAig, LirToAig};

    let source = r#"
        entity Sum {
            in clk: clock
            in a: bit[8]
            in b: bit[8]
            in c: bit[8]
            out y: bit[8]
        }
        impl Sum {
            signal r: bit[8]
            on(clk.rise) {
                r = a + b + c
            }
            y = r
        }
    "#;
    let liberty = parse_liberty(LIBERTY).expect("the fixture library parses");
    let (mut library, _) = import_liberty(&liberty, &[]).expect("the fixture library imports");
    let hir = parse_and_build_hir(source).expect("the design parses");
    let mir = MirCompiler::new()
        .compile(&hir)
        .expect("the design compiles");
    let lir = lower_mir_module_to_lir(mir.modules.first().expect("a module"));
    let lir_aig = LirToAig::new().convert_sequential(&lir.lir);

    let mut area_at = |period_ps: Option<f64>| {
        library.mapping_clock_period_ps = period_ps;
        let netlist = synthesize(&lir.lir, &library, SynthPreset::Balanced).netlist;
        let gate_aig = GateNetlistToAig::new().convert_sequential(&netlist);
        let result =
            check_sequential_equivalence_sat(&lir_aig, &gate_aig, false).expect("the check runs");
        assert!(
            result.equivalent,
            "period {period_ps:?}: the netlist differs"
        );
        netlist
            .cells
            .iter()
            .map(|cell| {
                library
                    .get_cell(&cell.cell_type)
                    .and_then(|c| c.area)
                    .unwrap_or_else(|| panic!("{} has no area", cell.cell_type))
            })
            .sum::<f64>()
    };
    let smallest = area_at(None);
    let relaxed = area_at(Some(1e9));
    let fastest = area_at(Some(1.0));
    assert_eq!(
        smallest, relaxed,
        "a period any logic meets asks for nothing"
    );
    assert!(
        smallest <= fastest,
        "area alone gave {smallest}, the fastest mapping {fastest}"
    );
}

/// The paths into a register have the time its declaration gives them. At
/// a clock period no cover meets, a register that takes two periods or
/// that no path is timed into does not have its logic built for speed: a
/// `#[false_path]` register's logic is the smallest there is, as with no
/// clock at all, and a `#[multicycle(N)]` one's is what a clock `N` times
/// slower would get.
#[test]
fn a_registers_exception_relaxes_the_logic_before_it() {
    use skalp_formal::{check_sequential_equivalence_sat, GateNetlistToAig, LirToAig};

    let liberty = parse_liberty(LIBERTY).expect("the fixture library parses");
    let (mut library, _) = import_liberty(&liberty, &[]).expect("the fixture library imports");
    let mut area_of = |attribute: &str, period_ps: Option<f64>| {
        let source = format!(
            r#"
            entity Sum {{
                in clk: clock
                in a: bit[8]
                in b: bit[8]
                in c: bit[8]
                out y: bit[8]
            }}
            impl Sum {{
                {attribute}
                signal r: bit[8] = 0
                on(clk.rise) {{
                    r = a + b + c
                }}
                y = r
            }}
        "#
        );
        let hir = parse_and_build_hir(&source).expect("the design parses");
        let mir = MirCompiler::new()
            .compile(&hir)
            .expect("the design compiles");
        let lir = lower_mir_module_to_lir(mir.modules.first().expect("a module"));
        let lir_aig = LirToAig::new().convert_sequential(&lir.lir);
        library.mapping_clock_period_ps = period_ps;
        let netlist = synthesize(&lir.lir, &library, SynthPreset::Balanced).netlist;
        let gate_aig = GateNetlistToAig::new().convert_sequential(&netlist);
        let result =
            check_sequential_equivalence_sat(&lir_aig, &gate_aig, false).expect("the check runs");
        assert!(result.equivalent, "{attribute} at {period_ps:?} differs");
        netlist
            .cells
            .iter()
            .map(|cell| {
                library
                    .get_cell(&cell.cell_type)
                    .and_then(|c| c.area)
                    .unwrap_or_else(|| panic!("{} has no area", cell.cell_type))
            })
            .sum::<f64>()
    };
    // A period of 1 ps: every single-cycle path is built as fast as it goes
    let tight = Some(1.0);
    let smallest = area_of("", None);
    let fastest = area_of("", tight);
    let untimed = area_of("#[false_path]", tight);
    let own_time = area_of("#[max_delay(1ms)]", tight);
    assert!(
        smallest < fastest,
        "the test needs a design whose fastest logic is larger: {smallest} and {fastest}"
    );
    assert_eq!(untimed, smallest, "no timed path ends at the register");
    assert_eq!(own_time, smallest, "a millisecond is met by any logic");

    // Four periods of a clock are one period of a clock four times slower
    let mut relaxed_somewhere = false;
    for period_ps in [200.0, 1000.0, 5000.0] {
        let single = area_of("", Some(period_ps));
        let four = area_of("#[multicycle(4)]", Some(period_ps));
        assert_eq!(
            four,
            area_of("", Some(4.0 * period_ps)),
            "four periods of {period_ps} ps"
        );
        assert!(four <= single, "{period_ps} ps: {four} against {single}");
        relaxed_somewhere |= four < single;
    }
    assert!(
        relaxed_somewhere,
        "no period at which four periods saved area"
    );
}

/// A multiplexer in the logic graph is an AND node whose value is the
/// complement of the selected input, so each stage of a chain reads the
/// complement of the one before. The mapper builds each signal in the
/// polarity its readers take: the chain is one multiplexer cell a stage,
/// with no inverters and no AND-OR gates in between.
#[test]
fn a_chain_of_multiplexers_is_one_cell_a_stage() {
    let source = r#"
        entity Pick {
            in a: bit[4]
            in b: bit[4]
            in c: bit[4]
            in s: bit[2]
            out y: bit[4]
        }
        impl Pick {
            signal q: bit[4]
            q = if s[0] { a } else { b }
            y = if s[1] { q } else { c }
        }
    "#;
    for preset in [SynthPreset::Balanced, SynthPreset::Area] {
        let verilog = build(source, preset);
        let mut sim = LibertySim::new(&verilog);
        assert_eq!(sim.count("demo_sc__mux2_1"), 8, "{preset:?}\n{verilog}");
        assert_eq!(sim.instances.len(), 8, "{preset:?}\n{verilog}");

        for row in 0..(1u64 << 8) {
            let (s, a) = (row & 3, (row >> 2) & 0xF);
            let (b, c) = (a ^ ((row >> 4) & 0xF), !a & 0xF);
            sim.set_bus("s", 2, s);
            sim.set_bus("a", 4, a);
            sim.set_bus("b", 4, b);
            sim.set_bus("c", 4, c);
            sim.settle();
            let expected = match s {
                3 => a,
                2 => b,
                _ => c,
            };
            assert_eq!(sim.get_bus("y", 4), expected, "{preset:?} row {row}");
        }
    }
}

/// A signal read only complemented is built complemented: the NAND of a
/// library that has one, not an AND and an inverter. A signal read both
/// ways is one cell and one inverter.
#[test]
fn a_signal_is_built_in_the_polarity_its_readers_take() {
    let source = r#"
        entity Polarity {
            in a: bit
            in b: bit
            in c: bit
            out both: bit
            out either: bit
        }
        impl Polarity {
            signal n: bit
            n = a & b
            both = ~n | c
            either = n ^ c
        }
    "#;
    let verilog = build(source, SynthPreset::Balanced);
    let mut sim = LibertySim::new(&verilog);
    // n as a NAND (which `both` reads through an AND-OR-invert or NAND
    // cell) or as an AND, and at most one inverter for its other polarity
    assert!(sim.count("demo_sc__inv_1") <= 1, "{verilog}");
    assert!(sim.instances.len() <= 4, "{verilog}");
    for row in 0..8u64 {
        let (a, b, c) = (row & 1 == 1, row & 2 == 2, row & 4 == 4);
        sim.set("a", a);
        sim.set("b", b);
        sim.set("c", c);
        sim.settle();
        assert_eq!(sim.get("both"), !(a && b) || c, "row {row}");
        assert_eq!(sim.get("either"), (a && b) ^ c, "row {row}");
    }
}

/// Compile `source` to LIR, synthesize it on the demo library and prove the
/// netlist equal to the design. Returns the number of adders shared between
/// an addition and a subtraction (with the comparisons that ride along),
/// and the netlist's area.
fn shared_adders_and_area(source: &str) -> (Vec<usize>, f64) {
    use skalp_formal::{check_sequential_equivalence_sat, GateNetlistToAig, LirToAig};
    use skalp_lir::synth::arith_share::find_shared_add_sub;

    let liberty = parse_liberty(LIBERTY).expect("the fixture library parses");
    let (library, _) = import_liberty(&liberty, &[]).expect("the fixture library imports");
    let hir = parse_and_build_hir(source).expect("the design parses");
    let mir = MirCompiler::new()
        .compile(&hir)
        .expect("the design compiles");
    let lir = lower_mir_module_to_lir(mir.modules.first().expect("a module"));
    let shared: Vec<usize> = find_shared_add_sub(&lir.lir, |_| true)
        .iter()
        .map(|adder| adder.compares.len())
        .collect();

    let netlist = synthesize(&lir.lir, &library, SynthPreset::Balanced).netlist;
    // The reference is the formal crate's own reading of the LIR, which
    // builds every addition, subtraction and comparison on its own
    let lir_aig = LirToAig::new().convert_sequential(&lir.lir);
    let gate_aig = GateNetlistToAig::new().convert_sequential(&netlist);
    let result =
        check_sequential_equivalence_sat(&lir_aig, &gate_aig, false).expect("the check runs");
    assert!(result.equivalent, "the netlist differs:\n{source}");
    let area = netlist
        .cells
        .iter()
        .map(|cell| {
            library
                .get_cell(&cell.cell_type)
                .and_then(|c| c.area)
                .unwrap_or_else(|| panic!("{} has no area", cell.cell_type))
        })
        .sum::<f64>();
    (shared, area)
}

/// `if sub { a - b } else { a + b }` is one adder: the subtraction is the
/// addition of the complement with a carry in, and only one result is used
/// at a time. A comparison of the same operands that is read only while
/// subtracting is that adder's carry out.
#[test]
fn an_addition_and_a_subtraction_behind_one_select_share_an_adder() {
    let design = |body: &str| {
        format!(
            r#"
        entity AddSub {{
            in clk: clock
            in a: bit[8]
            in b: bit[8]
            in sub: bit
            out y: bit[8]
            out flag: bit
        }}
        impl AddSub {{
            signal r: bit[8]
            signal f: bit
            on(clk.rise) {{
                {body}
            }}
            y = r
            flag = f
        }}
    "#
        )
    };

    let (add_only, add_area) = shared_adders_and_area(&design("r = a + b\n f = 0"));
    assert!(add_only.is_empty());

    // Either way round, with and without a comparison riding along
    let (shared, area) =
        shared_adders_and_area(&design("r = if sub { a - b } else { a + b }\n f = 0"));
    assert_eq!(shared, [0]);
    // One adder, the XORs that complement b, and no multiplexer: well
    // under the two adders it replaces
    assert!(
        area < 1.6 * add_area,
        "shared {area} against one adder {add_area}"
    );

    let (shared, _) =
        shared_adders_and_area(&design("r = if sub { a + b } else { a - b }\n f = 0"));
    assert_eq!(shared, [0]);

    for compare in ["a < b", "b > a", "a >= b", "b <= a"] {
        let (shared, compare_area) = shared_adders_and_area(&design(&format!(
            "r = if sub {{ a - b }} else {{ a + b }}\n f = if sub {{ if {compare} {{ 1 }} else {{ 0 }} }} else {{ 0 }}"
        )));
        assert_eq!(shared, [1], "{compare}");
        assert!(
            compare_area < area + 0.4 * add_area,
            "{compare}: {compare_area} against {area} without it"
        );
    }
}

/// Results that can be seen at the same time each get their own logic: a
/// subtraction that is also an output, selects that differ, or a
/// comparison read while adding.
#[test]
fn results_seen_together_are_not_shared() {
    let design = |body: &str| {
        format!(
            r#"
        entity Apart {{
            in clk: clock
            in a: bit[8]
            in b: bit[8]
            in sub: bit
            in other: bit
            out y: bit[8]
            out z: bit[8]
            out flag: bit
        }}
        impl Apart {{
            signal r: bit[8]
            signal d: bit[8]
            signal f: bit
            on(clk.rise) {{
                {body}
            }}
            y = r
            z = d
            flag = f
        }}
    "#
        )
    };

    // The difference is registered whatever `sub` is
    let (shared, _) = shared_adders_and_area(&design(
        "r = if sub { a - b } else { a + b }\n d = a - b\n f = 0",
    ));
    assert!(shared.is_empty());

    // Two selects: both results can be in use
    let (shared, _) = shared_adders_and_area(&design(
        "r = if sub { 0 } else { a + b }\n d = if other { a - b } else { 0 }\n f = 0",
    ));
    assert!(shared.is_empty());

    // The comparison is read while adding: the adder is shared, the
    // comparison keeps its own borrow chain
    let (shared, _) = shared_adders_and_area(&design(
        "r = if sub { a - b } else { a + b }\n d = 0\n f = if a < b { 1 } else { 0 }",
    ));
    assert_eq!(shared, [0]);
}

/// A design of several entities becomes one netlist on a standard-cell
/// library, synthesized as a whole: an output of a sub-entity that nothing
/// reads costs no cells, and logic is shared across entity boundaries.
/// The netlist computes what the entities describe.
#[test]
fn entities_are_synthesized_as_one_netlist() {
    use skalp_lir::{lower_mir_hierarchical_for_optimize_first, synthesize_hierarchical};

    let source = r#"
        entity Compare {
            in a: bit[4]
            in b: bit[4]
            out lt: bit
            out eq: bit
            out gt: bit
        }
        impl Compare {
            lt = if a < b { 1 } else { 0 }
            eq = if a == b { 1 } else { 0 }
            gt = if a > b { 1 } else { 0 }
        }

        entity Sum {
            in a: bit[4]
            in b: bit[4]
            out sum: bit[4]
        }
        impl Sum {
            sum = a + b
        }

        entity Top {
            in clk: clock
            in a: bit[4]
            in b: bit[4]
            in op: bit[2]
            out y: bit[4]
        }
        impl Top {
            signal r: bit[4]
            signal total: bit[4]
            signal less: bit
            inst sum = Sum { a: a, b: b }
            total = sum.sum
            inst compare = Compare { a: a, b: b }
            less = compare.lt
            on(clk.rise) {
                r = match op {
                    0 => total,
                    1 => a - b,
                    2 => if less { 1 } else { 0 },
                    _ => a ^ b
                }
            }
            y = r
        }
    "#;
    let liberty = parse_liberty(LIBERTY).expect("the fixture library parses");
    let (library, _) = import_liberty(&liberty, &[]).expect("the fixture library imports");
    let hir = parse_and_build_hir(source).expect("the design parses");
    let mir = MirCompiler::new()
        .compile(&hir)
        .expect("the design compiles");
    let (hierarchy, has_async) = lower_mir_hierarchical_for_optimize_first(&mir);
    assert!(!has_async);
    assert_eq!(hierarchy.instances.len(), 3);

    let mut whole = synthesize(&hierarchy.flatten(), &library, SynthPreset::Balanced).netlist;
    let apart = synthesize_hierarchical(&hierarchy, &library, SynthPreset::Balanced)
        .flatten_for_library(&library);
    let area = |netlist: &skalp_lir::GateNetlist| {
        netlist
            .cells
            .iter()
            .filter_map(|cell| library.get_cell(&cell.cell_type).and_then(|c| c.area))
            .sum::<f64>()
    };
    assert!(
        area(&whole) < 0.95 * area(&apart),
        "as one netlist {} um2, entity by entity {} um2",
        area(&whole),
        area(&apart)
    );

    fit_to_library(&mut whole, &library).expect("the netlist fits the library");
    let verilog = write_structural_verilog(&whole, &library).expect("the netlist can be written");
    let mut sim = LibertySim::new(&verilog);
    for row in 0..(1u64 << 10) {
        let (a, b, op) = (row & 0xF, (row >> 4) & 0xF, row >> 8);
        sim.set_bus("a", 4, a);
        sim.set_bus("b", 4, b);
        sim.set_bus("op", 2, op);
        sim.settle();
        sim.rising_edge("clk");
        let expected = match op {
            0 => (a + b) & 0xF,
            1 => a.wrapping_sub(b) & 0xF,
            2 => (a < b) as u64,
            _ => a ^ b,
        };
        assert_eq!(
            sim.get_bus("y", 4),
            expected,
            "a {a} b {b} op {op}\n{verilog}"
        );
    }
}

/// Compile `source` the way `skalp build` does, with the standard library
/// behind its operators (`+` is an instance of `std_adder`), and write the
/// whole design as one netlist on the demo library's cells
fn build_with_stdlib(source: &str) -> String {
    use skalp_lir::lower_mir_hierarchical_for_optimize_first;

    let dir = tempfile::TempDir::new().expect("a scratch directory");
    let path = dir.path().join("design.sk");
    std::fs::write(&path, source).expect("the design is written");
    let context = skalp_frontend::parse_and_build_compilation_context(&path)
        .expect("the design parses with the standard library");
    let mir = MirCompiler::new()
        .compile_to_mir_with_modules(&context.main_hir, &context.module_hirs)
        .expect("the design compiles");

    let liberty = parse_liberty(LIBERTY).expect("the fixture library parses");
    let (library, _) = import_liberty(&liberty, &[]).expect("the fixture library imports");
    let (hierarchy, _) = lower_mir_hierarchical_for_optimize_first(&mir);
    let mut netlist = synthesize(&hierarchy.flatten(), &library, SynthPreset::Balanced).netlist;
    fit_to_library(&mut netlist, &library).expect("the netlist fits the library");
    write_structural_verilog(&netlist, &library).expect("the netlist can be written")
}

/// An entity whose only generic parameters are clock-domain lifetimes is
/// hardware as it stands, not a template waiting to be specialized. Taken
/// for a template, it did not keep the modules it instantiates alive: the
/// adder behind `d + 1` was removed as unused, and the register was fed a
/// constant 0 with no error.
#[test]
fn an_entity_with_clock_lifetimes_keeps_the_logic_it_instantiates() {
    let source = r#"
        entity Next<'f: 100MHz> {
            in clk: clock<'f>
            in d: bit[8]<'f>
            in e: bit[8]<'f>
            out q: bit[8]<'f>
            out diff: bit[8]<'f>
        }
        impl Next {
            signal r: bit[8]<'f> = 0
            on(clk.rise) {
                r = d + 1
            }
            q = r
            diff = d - e
        }
    "#;
    let verilog = build_with_stdlib(source);
    let mut sim = LibertySim::new(&verilog);
    for d in 0..256u64 {
        let e = (d * 37 + 11) & 0xFF;
        sim.set_bus("d", 8, d);
        sim.set_bus("e", 8, e);
        sim.settle();
        sim.rising_edge("clk");
        assert_eq!(sim.get_bus("q", 8), (d + 1) & 0xFF, "d {d}\n{verilog}");
        assert_eq!(
            sim.get_bus("diff", 8),
            d.wrapping_sub(e) & 0xFF,
            "d {d} e {e}\n{verilog}"
        );
    }
}

/// The standard library's adder is `{0, a} + {0, b} + carry_in`, and its
/// subtraction the same on `~b` with a carry in of 1. Read back as a plain
/// addition and subtraction, the two behind one select share an adder with
/// the comparison, as they do when written without the library; a carry
/// out that is used, and a carry in that is not constant, still compute
/// what they say.
#[test]
fn library_adders_are_built_as_the_arithmetic_they_compute() {
    let source = r#"
        entity Calc {
            in a: bit[8]
            in b: bit[8]
            in c: bit
            in op: bit[2]
            out y: bit[8]
            out wide: bit[9]
            out with_carry: bit[8]
            out no_borrow: bit
        }
        impl Calc {
            y = match op {
                0 => a + b,
                1 => a - b,
                2 => a ^ b,
                _ => if a < b { 1 } else { 0 }
            }
            // The library adder's own form, with the carry out in use,
            // as a subtraction, and with a carry in that is not constant
            signal zero: bit
            signal one: bit
            zero = 0
            one = 1
            wide = {zero, a} + {zero, b} + zero
            signal borrow: bit[9]
            borrow = {zero, a} + {zero, ~b} + one
            signal chained: bit[9]
            chained = {zero, a} + {zero, b} + c
            with_carry = chained[7:0] ^ borrow[7:0]
            no_borrow = borrow[8]
        }
    "#;
    let verilog = build_with_stdlib(source);
    let mut sim = LibertySim::new(&verilog);
    for row in 0..(1u64 << 12) {
        let a = (row * 73 + 5) & 0xFF;
        let b = (row * 151 + 29) & 0xFF;
        let (op, c) = (row & 3, (row >> 2) & 1);
        sim.set_bus("a", 8, a);
        sim.set_bus("b", 8, b);
        sim.set_bus("op", 2, op);
        sim.set("c", c == 1);
        sim.settle();
        let expected = match op {
            0 => (a + b) & 0xFF,
            1 => a.wrapping_sub(b) & 0xFF,
            2 => a ^ b,
            _ => (a < b) as u64,
        };
        assert_eq!(sim.get_bus("y", 8), expected, "a {a} b {b} op {op}");
        assert_eq!(sim.get_bus("wide", 9), a + b, "a {a} b {b}");
        assert_eq!(
            sim.get_bus("with_carry", 8),
            ((a + b + c) ^ a.wrapping_sub(b)) & 0xFF,
            "a {a} b {b} c {c}"
        );
        assert_eq!(sim.get("no_borrow"), a >= b, "a {a} b {b}");
    }
}

/// The rewrite itself: two library adders behind one select come out as
/// one shared adder, where they were four chains before.
#[test]
fn library_add_and_subtract_behind_one_select_share_an_adder() {
    use skalp_lir::lower_mir_hierarchical_for_optimize_first;
    use skalp_lir::synth::adder_forms::plain_arithmetic;
    use skalp_lir::synth::arith_share::find_shared_add_sub;

    let source = "entity T {\n    in a: bit[16]\n    in b: bit[16]\n    in sub: bit\n    \
                  out y: bit[16]\n}\nimpl T {\n    y = if sub { a - b } else { a + b }\n}\n";
    let dir = tempfile::TempDir::new().expect("a scratch directory");
    let path = dir.path().join("design.sk");
    std::fs::write(&path, source).expect("the design is written");
    let context = skalp_frontend::parse_and_build_compilation_context(&path)
        .expect("the design parses with the standard library");
    let mir = MirCompiler::new()
        .compile_to_mir_with_modules(&context.main_hir, &context.module_hirs)
        .expect("the design compiles");
    let (hierarchy, _) = lower_mir_hierarchical_for_optimize_first(&mir);
    let written = hierarchy.flatten();
    assert!(
        find_shared_add_sub(&written, |_| true).is_empty(),
        "as written, the library's adders are not a plain pair"
    );
    let plain = plain_arithmetic(&written).expect("the library adders are recognised");
    assert_eq!(find_shared_add_sub(&plain, |_| true).len(), 1);
}
