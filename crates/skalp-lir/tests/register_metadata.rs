//! What synthesis keeps of a design's registers: their power-up values
//! through flattening, and their names on the flip-flops it makes.

use skalp_lir::synth::SynthPreset;
use skalp_lir::{get_stdlib_library, lower_mir_hierarchical_with_top};
use skalp_mir::{Mir, MirCompiler};

fn compile(source: &str) -> Mir {
    let dir = tempfile::tempdir().unwrap();
    let path = dir.path().join("t.sk");
    std::fs::write(&path, source).unwrap();
    let context = skalp_frontend::parse_and_build_compilation_context(&path).unwrap();
    MirCompiler::new()
        .compile_to_mir_with_modules(&context.main_hir, &context.module_hirs)
        .unwrap()
}

/// `Inner` holds a register that powers up at 5 and feeds an output only
/// through logic (so no output port names its flip-flops)
const DESIGN: &str = "
entity Inner {
    in clk: clock
    in d: bit[4]
    out q: bit[4]
}
impl Inner {
    signal held: bit[4] = 5
    on(clk.rise) {
        held = d
    }
    q = held ^ d
}

entity Top {
    in clk: clock
    in d: bit[4]
    out q: bit[4]
}
impl Top {
    inst u = Inner { clk: clk, d: d }
    q = u.q
}
";

#[test]
fn flattening_keeps_power_up_values() {
    let mir = compile(DESIGN);
    let lir = lower_mir_hierarchical_with_top(&mir, Some("Top")).flatten();
    let held: Vec<_> = lir
        .signals
        .iter()
        .filter(|s| s.name.ends_with("held"))
        .collect();
    assert_eq!(held.len(), 1, "one flattened `held`: {:?}", lir.signals);
    assert_eq!(held[0].initial, Some(5));
}

#[test]
fn flip_flops_are_named_after_their_registers() {
    let mir = compile(DESIGN);
    let lir = lower_mir_hierarchical_with_top(&mir, Some("Top")).flatten();
    let library = get_stdlib_library("nexus").unwrap();
    let netlist = skalp_lir::synthesize(&lir, &library, SynthPreset::Compress2).netlist;
    let mut names: Vec<String> = netlist
        .cells
        .iter()
        .filter(|c| c.is_sequential())
        .filter_map(|c| c.outputs.first())
        .map(|q| netlist.nets[q.0 as usize].name.clone())
        .collect();
    names.sort();
    assert_eq!(names.len(), 4, "four flip-flops: {names:?}");
    for (bit, name) in names.iter().enumerate() {
        assert!(
            name.ends_with(&format!("held[{bit}]")),
            "flip-flop {bit} is named {name}"
        );
    }
}
