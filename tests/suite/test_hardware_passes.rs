//! `MirCompiler::hardware_passes` names the MIR passes that added hardware
//! the HIR does not describe, so a HIR-based backend (sv-hir) knows when it
//! would leave hardware out (issue #24).

use skalp_mir::{HardwarePass, MirCompiler};

fn root(rel: &str) -> std::path::PathBuf {
    std::path::Path::new(env!("CARGO_MANIFEST_DIR")).join(rel)
}

fn passes(rel: &str) -> Vec<HardwarePass> {
    let ctx = skalp_frontend::parse_and_build_compilation_context(&root(rel)).unwrap();
    let compiler = MirCompiler::new();
    compiler
        .compile_to_mir_with_modules(&ctx.main_hir, &ctx.module_hirs)
        .unwrap();
    compiler.hardware_passes()
}

#[test]
fn plain_clocked_design_has_no_hardware_passes() {
    assert_eq!(passes("examples/counter.sk"), vec![]);
}

#[test]
fn ncl_handshake_bridge_is_not_a_mir_pass() {
    // The bridge to async instances runs on HIR (skalp_frontend::ncl_bridge)
    assert_eq!(passes("examples/ncl/ncl_inverter.sk"), vec![]);
    assert_eq!(passes("tests/fixtures/ncl_bundled_handshake.sk"), vec![]);
}

#[test]
fn coalesced_step_clock_is_reported() {
    let found = passes("tests/fixtures/ncl_streams_child_condition.sk");
    assert!(
        found
            .iter()
            .any(|p| matches!(p, HardwarePass::NclStepCoalesced { .. })),
        "{found:?}"
    );
}

#[test]
fn pipeline_attribute_reports_the_stages_it_adds() {
    let found = passes("tests/fixtures/pipeline_retime_check.sk");
    assert!(
        found.iter().any(|p| matches!(
            p,
            HardwarePass::PipelineStages { entity, before: 2, after: 6 } if entity == "MulAddNormPiped"
        )),
        "{found:?}"
    );
}

#[test]
fn operators_on_custom_types_are_reported() {
    // `fp32 * fp32` is lowered by inlining fp32's Mul trait in MIR; HIR
    // still holds the bare `*`
    let found = passes("tests/fixtures/fpmul_debug.sk");
    assert!(
        found.iter().any(|p| matches!(
            p,
            HardwarePass::TraitOperator { entity, type_name }
                if entity == "TestMul" && type_name == "fp32"
        )),
        "{found:?}"
    );
}

#[test]
fn bit_operators_through_traits_are_not_reported() {
    // `+` on bit<N> also goes through `impl Add for bit<N>`, but it lowers to
    // an instance of std_adder that HIR emits the same way
    assert_eq!(passes("examples/adder.sk"), vec![]);
}

#[test]
fn passes_are_reset_for_each_compile() {
    let ncl = skalp_frontend::parse_and_build_compilation_context(&root(
        "tests/fixtures/ncl_streams_child_condition.sk",
    ))
    .unwrap();
    let plain =
        skalp_frontend::parse_and_build_compilation_context(&root("examples/counter.sk")).unwrap();
    let compiler = MirCompiler::new();
    compiler
        .compile_to_mir_with_modules(&ncl.main_hir, &ncl.module_hirs)
        .unwrap();
    assert!(!compiler.hardware_passes().is_empty());
    compiler
        .compile_to_mir_with_modules(&plain.main_hir, &plain.module_hirs)
        .unwrap();
    assert!(compiler.hardware_passes().is_empty());
}
