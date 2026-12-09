//! Timing exceptions on registers (`#[cdc]`, `#[cdc(cdc_type = quasi_static)]`,
//! `#[multicycle(N)]`, `#[false_path]`, `#[max_delay(T)]`).
//!
//! Synthesis must keep them: the flip-flops of a quasi-static register carry
//! `FF_TIMING_PARAM = UNTIMED_FROM`, the first stage of a synchronizer
//! `UNTIMED_TO`, through hierarchy and every optimisation pass.

use skalp_lir::gate_netlist::{ff_timing_exception, TimingException};
use skalp_lir::GateNetlist;

fn synthesize(preset: skalp_lir::synth::SynthPreset) -> GateNetlist {
    let path = std::path::PathBuf::from(format!(
        "{}/tests/fixtures/timing_exceptions.sk",
        env!("CARGO_MANIFEST_DIR")
    ));
    synthesize_file(&path, preset)
}

/// The design in `path`, mapped onto the Nexus library as one netlist
fn synthesize_file(path: &std::path::Path, preset: skalp_lir::synth::SynthPreset) -> GateNetlist {
    let ctx = skalp_frontend::parse_and_build_compilation_context(path).unwrap();
    let mir = skalp_mir::MirCompiler::new()
        .with_optimization_level(skalp_mir::OptimizationLevel::None)
        .compile_to_mir_with_modules(&ctx.main_hir, &ctx.module_hirs)
        .unwrap();
    let (hier, _) = skalp_lir::lower_mir_hierarchical_for_optimize_first(&mir);
    let library = skalp_lir::get_stdlib_library("nexus").unwrap();
    skalp_lir::synthesize_hierarchical(&hier, &library, preset).flatten()
}

/// Four `mode` flip-flops are untimed-from, the one `meta` flip-flop is
/// untimed-to, and `count` and `held` carry no exception
#[test]
fn timing_exceptions_survive_synthesis() {
    for preset in [
        skalp_lir::synth::SynthPreset::Quick,
        skalp_lir::synth::SynthPreset::Balanced,
        skalp_lir::synth::SynthPreset::Full,
        skalp_lir::synth::SynthPreset::Timing,
    ] {
        let net = synthesize(preset);
        let flip_flops: Vec<_> = net.cells.iter().filter(|c| c.clock.is_some()).collect();
        assert_eq!(flip_flops.len(), 10, "{preset:?}: {flip_flops:#?}");
        let count = |e: TimingException| {
            flip_flops
                .iter()
                .filter(|c| ff_timing_exception(c) == Some(e))
                .count()
        };
        assert_eq!(count(TimingException::UntimedFrom), 4, "{preset:?}: mode");
        assert_eq!(count(TimingException::UntimedTo), 1, "{preset:?}: meta");
    }
}

/// The exceptions a register's own attribute declares reach its flip-flops
/// in an FPGA netlist too, where the built-in timing analysis reads them:
/// eight `product` flip-flops with two periods, two `seen` that no path is
/// timed into, four `total` with 2.5 ns, and four `first` timed as usual.
#[test]
fn declared_exceptions_survive_synthesis() {
    let source = r#"
        entity Declared {
            in clk: clock
            in a: bit[4]
            in b: bit[4]
            in cfg: bit[2]
            out p: bit[8]
            out s: bit[2]
            out t: bit[4]
        }
        impl Declared {
            signal first: bit[4] = 0
            #[multicycle(2)]
            signal product: bit[8] = 0
            #[false_path]
            signal seen: bit[2] = 0
            #[max_delay(2.5ns)]
            signal total: bit[4] = 0
            on(clk.rise) {
                first = a
                product = first * b
                seen = cfg
                total = first ^ b
            }
            p = product
            s = seen
            t = total
        }
    "#;
    let dir = tempfile::TempDir::new().unwrap();
    let path = dir.path().join("declared.sk");
    std::fs::write(&path, source).unwrap();
    for preset in [
        skalp_lir::synth::SynthPreset::Quick,
        skalp_lir::synth::SynthPreset::Balanced,
        skalp_lir::synth::SynthPreset::Full,
        skalp_lir::synth::SynthPreset::Timing,
    ] {
        let net = synthesize_file(&path, preset);
        let count = |e: Option<TimingException>| {
            net.cells
                .iter()
                .filter(|c| c.clock.is_some() && ff_timing_exception(c) == e)
                .count()
        };
        assert_eq!(count(Some(TimingException::Multicycle(2))), 8, "{preset:?}");
        assert_eq!(count(Some(TimingException::UntimedTo)), 2, "{preset:?}");
        assert_eq!(
            count(Some(TimingException::MaxDelay(2500))),
            4,
            "{preset:?}"
        );
        assert_eq!(count(None), 4, "{preset:?}");
    }
}
