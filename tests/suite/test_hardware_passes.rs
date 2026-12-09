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
fn async_design_reports_the_ncl_bridge() {
    assert_eq!(
        passes("examples/ncl/ncl_inverter.sk"),
        vec![HardwarePass::NclBridge {
            async_modules: vec!["NclInverter".to_string()]
        }]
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
fn passes_are_reset_for_each_compile() {
    let ncl =
        skalp_frontend::parse_and_build_compilation_context(&root("examples/ncl/ncl_inverter.sk"))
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
