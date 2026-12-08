// Test FP32 operations at gate level in NCL mode
// This isolates the FP32 logic from a full design

use skalp_frontend::parse_and_build_compilation_context;
use skalp_lir::{get_stdlib_library, lower_mir_hierarchical, synthesize_hierarchical};
use skalp_mir::MirCompiler;
use skalp_sim::{CircuitMode, HwAccel, SimLevel, UnifiedSimConfig, UnifiedSimulator};

// Minimal FP32 add test
const FP32_ADD_MWE: &str = r#"
async entity FP32AddMWE {
    in a: bit[32]
    in b: bit[32]
    out result: bit[32]
}

impl FP32AddMWE {
    let a_fp = a as fp32;
    let b_fp = b as fp32;
    let sum = a_fp + b_fp;
    result = sum as bit[32]
}
"#;

// Simpler: just passthrough to test dual-rail encoding/decoding
const PASSTHROUGH: &str = r#"
async entity Passthrough {
    in a: bit[32]
    out result: bit[32]
}

impl Passthrough {
    result = a
}
"#;

// Integer add for comparison
const INT_ADD: &str = r#"
async entity IntAdd {
    in a: bit[32]
    in b: bit[32]
    out result: bit[32]
}

impl IntAdd {
    result = a + b
}
"#;

fn compile_and_simulate(source: &str, name: &str) -> Option<skalp_lir::GateNetlist> {
    println!("\n=== Compiling {} ===\n", name);

    // Compiled as a file, so the standard library is loaded: `fp32 + fp32`
    // lowers through `impl Add for fp32`. Built from the source string alone
    // there was no standard library, and the add compiled as an integer add
    // of the encodings, which this test printed as "UNEXPECTED" and passed.
    let dir = tempfile::tempdir().expect("temp dir");
    let path = dir.path().join(format!("{name}.sk"));
    std::fs::write(&path, source).expect("write source");
    let context = parse_and_build_compilation_context(&path).expect("Failed to parse");
    let mir_compiler = MirCompiler::new();
    let mir = mir_compiler
        .compile_to_mir_with_modules(&context.main_hir, &context.module_hirs)
        .expect("Failed to compile to MIR");

    let hier_lir = lower_mir_hierarchical(&mir);
    let library = get_stdlib_library("generic_asic").expect("lib");
    let hier_result =
        synthesize_hierarchical(&hier_lir, &library, skalp_lir::synth::SynthPreset::Quick);
    let netlist = hier_result.flatten();

    println!(
        "Netlist: {} cells, {} nets",
        netlist.cells.len(),
        netlist.nets.len()
    );

    // Print some sample cells
    let fp_cells: Vec<_> = netlist
        .cells
        .iter()
        .filter(|c| c.cell_type.contains("FP32") || c.cell_type.contains("fp"))
        .take(5)
        .collect();
    if !fp_cells.is_empty() {
        println!("FP32 cells found:");
        for cell in fp_cells {
            println!(
                "  {} ({}) - {} inputs, {} outputs",
                cell.path,
                cell.cell_type,
                cell.inputs.len(),
                cell.outputs.len()
            );
        }
    }

    Some(netlist)
}

#[tokio::test]
async fn test_passthrough() {
    let netlist = compile_and_simulate(PASSTHROUGH, "Passthrough").unwrap();

    let config = UnifiedSimConfig {
        level: SimLevel::GateLevel,
        circuit_mode: CircuitMode::Ncl,
        hw_accel: HwAccel::Auto,
        max_iterations: 1000,
        ncl_debug: false,
        ..Default::default()
    };

    let mut sim = UnifiedSimulator::new(config).expect("Failed to create simulator");
    sim.load_ncl_gate_level(netlist)
        .expect("Failed to load NCL netlist");

    // Test: input = 0x12345678, expect same output
    sim.set_ncl_input("top.a", 0x12345678, 32);

    let result = sim.run_until_stable().await;
    println!(
        "Iterations: {}, Stable: {}",
        result.iterations, result.is_stable
    );

    match sim.get_ncl_output("top.result", 32) {
        Some(value) => {
            println!("Result: 0x{:08X} (expected 0x12345678)", value);
            assert_eq!(value, 0x12345678, "Passthrough should preserve value");
        }
        None => {
            println!("Result: NULL");
            panic!("Result should not be NULL");
        }
    }
}

#[tokio::test]
async fn test_int_add_gate_level() {
    let netlist = compile_and_simulate(INT_ADD, "IntAdd").unwrap();

    let config = UnifiedSimConfig {
        level: SimLevel::GateLevel,
        circuit_mode: CircuitMode::Ncl,
        hw_accel: HwAccel::Auto,
        max_iterations: 1000,
        ncl_debug: false,
        ..Default::default()
    };

    let mut sim = UnifiedSimulator::new(config).expect("Failed to create simulator");
    sim.load_ncl_gate_level(netlist)
        .expect("Failed to load NCL netlist");

    // Test: 10 + 5 = 15
    sim.set_ncl_input("top.a", 10, 32);
    sim.set_ncl_input("top.b", 5, 32);

    let result = sim.run_until_stable().await;
    println!(
        "Iterations: {}, Stable: {}",
        result.iterations, result.is_stable
    );

    match sim.get_ncl_output("top.result", 32) {
        Some(value) => {
            println!("Result: {} (expected 15)", value);
            assert_eq!(value, 15, "10 + 5 should equal 15");
        }
        None => {
            println!("Result: NULL");
            panic!("Result should not be NULL");
        }
    }
}

#[tokio::test]
async fn test_fp32_add_gate_level() {
    let netlist = compile_and_simulate(FP32_ADD_MWE, "FP32AddMWE").unwrap();

    // Equal exponents (the exponent subtractor's carry-in matters most
    // there: without it 1 + 1 gave 1), unequal exponents both ways, a zero
    // operand and a negative one
    let cases = [
        (2.0_f32, 3.0_f32),
        (1.0, 1.0),
        (1.0, 2.0),
        (4.0, 1.0),
        (0.0, 3.0),
        (3.0, 0.0),
        (1.5, -0.25),
    ];
    for (a, b) in cases {
        let config = UnifiedSimConfig {
            level: SimLevel::GateLevel,
            circuit_mode: CircuitMode::Ncl,
            hw_accel: HwAccel::Auto,
            max_iterations: 100_000,
            ncl_debug: false,
            ..Default::default()
        };
        let mut sim = UnifiedSimulator::new(config).expect("Failed to create simulator");
        sim.load_ncl_gate_level(netlist.clone())
            .expect("Failed to load NCL netlist");

        sim.set_ncl_input("top.a", a.to_bits() as u64, 32);
        sim.set_ncl_input("top.b", b.to_bits() as u64, 32);
        let result = sim.run_until_stable().await;
        assert!(result.is_stable, "{a} + {b}: did not settle");

        let value = sim
            .get_ncl_output("top.result", 32)
            .expect("result must be DATA, not NULL");
        let expected = (a + b).to_bits() as u64;
        assert_eq!(
            value,
            expected,
            "{a} + {b}: got 0x{value:08X} = {}, expected {}",
            f32::from_bits(value as u32),
            a + b
        );
    }
}
