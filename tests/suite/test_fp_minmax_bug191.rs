//! BUG #191: FP min/max picked the wrong operand in an async (NCL) design.
//!
//! `fp_min(-10.0, 10.0)` returned 10.0. Three things stacked:
//!
//! 1. The test pointed `SKALP_STDLIB_PATH` at a directory of its own modules
//!    only, so the standard library was not loaded and `<` on `fp32` had no
//!    `impl PartialOrd for fp32`. The operator then fell through to an
//!    unsigned integer compare of the encodings, where every negative number
//!    is larger than every positive one. Any compile without the standard
//!    library on disk (a release binary) did the same. The compiler now falls
//!    back to the standard library built into it, and an FP operator with no
//!    implementation is an error instead of an integer operation.
//! 2. With the comparator lowered properly, its one-bit `lt` output never
//!    reached the parent: flattening stitched multi-bit ports rail by rail but
//!    skipped a one-bit port, whose single net carries no bit index. The mux
//!    select was an undriven net.
//! 3. The test read the outputs as soon as they all held DATA. The design's
//!    logic is single-rail between NCL boundaries, so outputs hold DATA as
//!    soon as the request arrives, before the comparison has settled. The
//!    test now advances a full wavefront, which runs until no net changes.

use skalp_frontend::parse_and_build_compilation_context;
use skalp_lir::{get_stdlib_library, lower_mir_hierarchical, synthesize_hierarchical};
use skalp_mir::MirCompiler;
use skalp_sim::{CircuitMode, HwAccel, SimLevel, UnifiedSimConfig, UnifiedSimulator};
use std::sync::OnceLock;
use tempfile::TempDir;

const FP_OPS: &str = r#"
/// FP32 Min
pub fn fp_min(a: bit[32], b: bit[32]) -> bit[32] {
    let a_fp = a as fp32;
    let b_fp = b as fp32;
    let result = if a_fp < b_fp { a_fp } else { b_fp };
    return result as bit[32]
}

/// FP32 Max
pub fn fp_max(a: bit[32], b: bit[32]) -> bit[32] {
    let a_fp = a as fp32;
    let b_fp = b as fp32;
    let result = if a_fp > b_fp { a_fp } else { b_fp };
    return result as bit[32]
}
"#;

const MAIN: &str = r#"
use shared_fp_ops::*;

async entity FpMinMaxTest {
    in a: bit[32]
    in b: bit[32]
    out min_result: bit[32]
    out max_result: bit[32]
}

impl FpMinMaxTest {
    min_result = fp_min(a, b)
    max_result = fp_max(a, b)
}
"#;

/// The design compiled once. `SKALP_STDLIB_PATH` names only the directory of
/// the design's own module, as before: the standard library comes from the
/// copy built into the compiler.
fn netlist() -> &'static skalp_lir::gate_netlist::GateNetlist {
    static NETLIST: OnceLock<skalp_lir::gate_netlist::GateNetlist> = OnceLock::new();
    NETLIST.get_or_init(|| {
        let dir = TempDir::new().expect("temp dir");
        std::fs::write(dir.path().join("shared_fp_ops.sk"), FP_OPS).unwrap();
        let main_path = dir.path().join("main.sk");
        std::fs::write(&main_path, MAIN).unwrap();
        std::env::set_var("SKALP_STDLIB_PATH", dir.path());

        let context = parse_and_build_compilation_context(&main_path).expect("parse");
        let mir = MirCompiler::new()
            .compile_to_mir_with_modules(&context.main_hir, &context.module_hirs)
            .expect("MIR");
        let hier_lir = lower_mir_hierarchical(&mir);
        let library = get_stdlib_library("generic_asic").expect("library");
        synthesize_hierarchical(&hier_lir, &library, skalp_lir::synth::SynthPreset::Quick).flatten()
    })
}

fn min_max(a: f32, b: f32) -> (f32, f32) {
    let config = UnifiedSimConfig {
        level: SimLevel::GateLevel,
        circuit_mode: CircuitMode::Ncl,
        hw_accel: HwAccel::Cpu,
        max_iterations: 100_000,
        ..Default::default()
    };
    let mut sim = UnifiedSimulator::new(config).expect("simulator");
    sim.load_ncl_gate_level(netlist().clone()).expect("load");
    sim.set_ncl_input("top.a", u64::from(a.to_bits()), 32);
    sim.set_ncl_input("top.b", u64::from(b.to_bits()), 32);
    assert!(sim.advance_wavefront(), "DATA wavefront must settle");
    let read = |sim: &UnifiedSimulator, name: &str| {
        let bits = sim
            .get_ncl_output(name, 32)
            .unwrap_or_else(|| panic!("{name} is not DATA"));
        f32::from_bits(bits as u32)
    };
    (read(&sim, "top.min_result"), read(&sim, "top.max_result"))
}

#[test]
fn fp_min_max_ncl_every_sign_combination() {
    for (a, b) in [
        (-10.0f32, 10.0f32),
        (10.0, -10.0),
        (1.0, 2.0),
        (2.0, 1.0),
        (-1.0, -2.0),
        (-2.0, -1.0),
        (-0.5, 0.25),
        (3.5, 3.5),
    ] {
        let (min, max) = min_max(a, b);
        assert_eq!(min, a.min(b), "fp_min({a}, {b})");
        assert_eq!(max, a.max(b), "fp_max({a}, {b})");
    }
}

/// Without the standard library's trait implementations, an FP operator is a
/// compile error. It used to compile as the integer operator on the bits.
#[test]
fn fp_operator_without_its_implementation_is_an_error() {
    let source = r#"
entity T {
    in a: fp32
    in b: fp32
    out lt: bit
    out s: fp32
}
impl T {
    lt = a < b
    s = a + b
}
"#;
    // HIR built from the source alone: no module, so no standard library.
    let tree = skalp_frontend::parse::parse(source);
    let hir = skalp_frontend::hir_builder::build_hir(&tree).expect("HIR");
    let err = MirCompiler::new()
        .compile_to_mir(&hir)
        .expect_err("FP operators without their trait impls must not compile");
    assert!(
        err.contains("`<` on `fp32` operands needs `impl PartialOrd for fp32`"),
        "{err}"
    );
    assert!(
        err.contains("`+` on `fp32` operands needs `impl Add for fp32`"),
        "{err}"
    );
}
