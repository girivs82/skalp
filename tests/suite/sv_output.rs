//! The SystemVerilog `skalp build -t sv` writes for a design, for tests
//! that check it: emitted from the HIR the MIR compile prepared

use skalp_mir::{Mir, MirCompiler};

/// `mir`'s design (compiled by `compiler`) as one SystemVerilog file
pub fn systemverilog(compiler: &MirCompiler, mir: &Mir) -> anyhow::Result<String> {
    let prepared = compiler
        .prepared_hir()
        .ok_or_else(|| anyhow::anyhow!("the MIR compile kept no prepared HIR"))?;
    let mir_only: Vec<String> = compiler
        .hardware_passes()
        .iter()
        .map(|p| p.to_string())
        .collect();
    skalp_hir_codegen::generate_systemverilog_design(
        &prepared,
        &compiler.reachable_modules(),
        &mir.name,
        &mir_only,
    )
}
