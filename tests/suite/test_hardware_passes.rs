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
fn coalesced_step_clock_is_added_on_hir() {
    let ctx = skalp_frontend::parse_and_build_compilation_context(&root(
        "tests/fixtures/ncl_streams_child_condition.sk",
    ))
    .unwrap();
    let compiler = MirCompiler::new();
    compiler
        .compile_to_mir_with_modules(&ctx.main_hir, &ctx.module_hirs)
        .unwrap();
    assert_eq!(compiler.hardware_passes(), vec![]);
    let prepared = compiler.prepared_hir().unwrap();
    // CcToggle is coalesced into the self-timed CcProducer
    let toggle = prepared
        .entities
        .iter()
        .find(|e| e.name == "CcToggle")
        .unwrap();
    for port in [
        skalp_frontend::ncl_bridge::NCL_STEP_TICK_PORT,
        skalp_frontend::ncl_bridge::NCL_STEP_EN_PORT,
    ] {
        assert!(
            toggle.ports.iter().any(|p| p.name == port),
            "CcToggle lacks {port}"
        );
    }
}

#[test]
fn pipeline_stages_are_added_on_hir() {
    // The stages run on HIR (skalp_frontend::pipeline_stages), so the HIR
    // the compile lowered has the wrapper and its core
    let ctx = skalp_frontend::parse_and_build_compilation_context(&root(
        "tests/fixtures/pipeline_retime_check.sk",
    ))
    .unwrap();
    let compiler = MirCompiler::new();
    let mir = compiler
        .compile_to_mir_with_modules(&ctx.main_hir, &ctx.module_hirs)
        .unwrap();
    assert_eq!(compiler.hardware_passes(), vec![]);
    let prepared = compiler.prepared_hir().unwrap();
    let wrapper = prepared
        .entities
        .iter()
        .find(|e| e.name == "MulAddNormPiped")
        .unwrap();
    let core = prepared
        .entities
        .iter()
        .find(|e| e.name == "MulAddNormPiped__core")
        .unwrap();
    assert!(core.pipeline_config.is_none());
    let wrapper_impl = prepared
        .implementations
        .iter()
        .find(|i| i.entity == wrapper.id)
        .unwrap();
    assert_eq!(wrapper_impl.instances.len(), 1);
    assert_eq!(wrapper_impl.instances[0].entity, core.id);
    // rst, in_valid, a, b, c delayed by 6 - 2 = 4 stages
    assert_eq!(
        wrapper_impl
            .signals
            .iter()
            .filter(|s| s.name.contains("__stage"))
            .count(),
        20
    );
    // and MIR measures the latency asked for
    let module = mir
        .modules
        .iter()
        .find(|m| m.name == "MulAddNormPiped")
        .unwrap();
    assert_eq!(skalp_mir::pipelining::module_latency(&mir, module), Some(6));
}

#[test]
fn operators_on_custom_types_are_expanded_on_hir() {
    // `fp32 * fp32` becomes an instance of `impl Mul for fp32`'s FpMul_fp32
    // on HIR (skalp_frontend::trait_operators), so MIR inlines nothing
    let ctx =
        skalp_frontend::parse_and_build_compilation_context(&root("tests/fixtures/fpmul_debug.sk"))
            .unwrap();
    let compiler = MirCompiler::new();
    compiler
        .compile_to_mir_with_modules(&ctx.main_hir, &ctx.module_hirs)
        .unwrap();
    assert_eq!(compiler.hardware_passes(), vec![]);
    let prepared = compiler.prepared_hir().unwrap();
    let top = prepared
        .entities
        .iter()
        .find(|e| e.name == "TestMul")
        .unwrap();
    let mul = prepared
        .entities
        .iter()
        .find(|e| e.name == "FpMul_fp32")
        .unwrap();
    let imp = prepared
        .implementations
        .iter()
        .find(|i| i.entity == top.id)
        .unwrap();
    let inst = imp.instances.iter().find(|i| i.entity == mul.id).unwrap();
    let ports: Vec<&str> = inst.connections.iter().map(|c| c.port.as_str()).collect();
    for port in ["a", "b", "result", "flags"] {
        assert!(ports.contains(&port), "{ports:?}");
    }
}

#[test]
fn trait_calls_by_name_are_not_reported() {
    // `sqrt(x)` on fp32 instantiates `FpSqrt_fp32`, whose generic
    // `fast_sqrt<F>` / `cordic_sqrt_fp<F>` are inlined on HIR for fp32's
    // format; the `CordicSqrt` they instantiate is copied into the design,
    // where its fp32 operators are expanded too. Nothing is left to MIR.
    assert_eq!(passes("tests/fixtures/fp_trait_method_calls.sk"), vec![]);
}

#[test]
fn operators_in_functions_matching_tuples_are_reported() {
    // A function that matches on a tuple stays a call: MIR
    // inlines it and expands its fp32 operators
    let found = passes("tests/fixtures/fp_tuple_match.sk");
    assert!(
        found.iter().any(|p| matches!(
            p,
            HardwarePass::TraitOperator { entity, type_name }
                if entity == "FpTupleMatch" && type_name == "fp32"
        )),
        "{found:?}"
    );
}

#[test]
fn operators_in_functions_with_returns_matches_and_loops_are_not_reported() {
    // Early returns (from an `if`, a `match` arm or a loop), `match` (on a
    // computed value, binding it in an arm too) and `for` over a constant
    // range are inlined on HIR
    assert_eq!(passes("tests/fixtures/fp_control_flow.sk"), vec![]);
}

#[test]
fn operators_in_functions_with_mutable_variables_are_not_reported() {
    // `let mut` and `if` statements in a function body are inlined on HIR
    assert_eq!(passes("tests/fixtures/fp_mutable_function.sk"), vec![]);
}

#[test]
fn trait_methods_on_vector_elements_are_not_reported() {
    // `a[i].sub(b[i])` in `VecSub<fp32, 3>`'s generate loop, `T::ZERO` in
    // a specialization and `fp<F>::ZERO`: all expanded or resolved on HIR
    assert_eq!(passes("examples/stdlib_showcase.sk"), vec![]);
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
        "tests/fixtures/fp_tuple_match.sk",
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
