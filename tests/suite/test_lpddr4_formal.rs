//! Formal equivalence of the LPDDR4 DFI controller and the Nexus DFI PHY
//! against their netlists, as the gate-level simulations of
//! `test_lpddr4_dfi_nexus_sim` build them: the same fixture, device,
//! specialization and synthesis (`skalp_testing::gate_level`). Each pull
//! request runs these; the gate-level simulations themselves run nightly.
//!
//! The check is the one `skalp ec` runs. Both sides become sequential AIGs
//! with registers paired by name (synthesis names each flip-flop after its
//! register) and by structure. Every output, and every input pin of a vendor
//! primitive, must be proven equal by SAT for any values of the paired
//! registers; a difference that needs register values other than their
//! power-up values is set aside as unreachable. Next-state functions are
//! proven where SAT resolves them within its budget. Vendor primitives are
//! black boxes on both sides: what drives their inputs is compared, and
//! their outputs are the same free inputs to both. Every netlist cell must
//! have a model: one without would be a free input, hiding what it computes.

use skalp_formal::equivalence::{
    check_sequential_equivalence_sat, Aig, AigNode, GateNetlistToAig, MirToAig,
};
use skalp_lir::synth::SynthPreset;
use skalp_mir::{Mir, MirCompiler};

use super::test_lpddr4_dfi_nexus_sim::{combined_source, DEVICE, TOP};

/// The generics of the fixture that reach the controller and the PHY, as
/// both gate-level simulations set them
const DUT_GENERICS: &[(&str, u64)] = &[
    ("WR_ADJ", 3),
    ("VREF_REPS", 1),
    ("BIT_DESKEW", 0),
    ("DQS_OUT_DELAY", 0),
    ("DQS_AUTO", 0),
    ("WR_PRE_TOGGLE", 1),
];

/// The fixture's MIR, built as the gate-level simulations build it (each
/// test writes the source to a directory of its own: they run at once)
fn fixture_mir() -> Mir {
    let dir = tempfile::tempdir().expect("temp dir");
    let file = dir.path().join("lpddr4_formal.sk");
    std::fs::write(&file, combined_source(DUT_GENERICS)).expect("write source");
    let context =
        skalp_frontend::parse_and_build_compilation_context_for_top(&file, Some(DEVICE), TOP)
            .expect("parse the fixture");
    MirCompiler::new()
        .compile_to_mir_with_modules(&context.main_hir, &context.module_hirs)
        .expect("compile the fixture to MIR")
}

/// Check the fixture's one instance of `entity` against its netlist
fn check_entity(entity: &str) {
    let mir = fixture_mir();
    let instantiated: std::collections::HashSet<_> = mir
        .modules
        .iter()
        .flat_map(|m| m.instances.iter().map(|i| i.module))
        .collect();
    let modules: Vec<_> = mir
        .modules
        .iter()
        .filter(|m| {
            instantiated.contains(&m.id)
                && (m.name == entity || m.specialization_of.as_deref() == Some(entity))
        })
        .collect();
    assert_eq!(modules.len(), 1, "one specialization of {entity} in {TOP}");
    let module = modules[0];

    let netlist = skalp_testing::gate_level::synthesize_for_device(
        &mir,
        &module.name,
        DEVICE,
        SynthPreset::Compress2,
    )
    .expect("synthesize");

    let mir_aig = MirToAig::new_with_mir(&mir, module).convert_sequential_hierarchical();
    let gate_aig = GateNetlistToAig::new().convert_sequential(&netlist);
    assert_no_unmodeled_cells(&gate_aig, entity);
    let result = check_sequential_equivalence_sat(&mir_aig, &gate_aig, false).expect("SAT check");
    assert!(
        result.equivalent,
        "{entity}: the netlist differs from the RTL at {:?}",
        result
            .counterexample
            .as_ref()
            .and_then(|ce| ce.differing_signal.clone())
    );
    let unresolved_outputs: Vec<_> = result
        .unresolved_gates
        .iter()
        .filter(|(_, name)| name.starts_with("diff_output["))
        .map(|(_, name)| name.clone())
        .collect();
    assert!(
        unresolved_outputs.is_empty(),
        "{entity}: outputs SAT could not resolve: {unresolved_outputs:?}"
    );
}

/// Every cell of the netlist has a model in the AIG: a cell the converter
/// does not know would become a free input and hide whatever it computes.
fn assert_no_unmodeled_cells(gate_aig: &Aig, entity: &str) {
    let unknown: Vec<_> = gate_aig
        .nodes
        .iter()
        .filter_map(|node| match node {
            AigNode::Input { name } if name.ends_with("_unknown") => Some(name.clone()),
            _ => None,
        })
        .collect();
    assert!(
        unknown.is_empty(),
        "{entity}: {} netlist nets have no model in the AIG, e.g. {:?}",
        unknown.len(),
        &unknown[..unknown.len().min(10)]
    );
}

#[test]
fn lpddr4_dfi_controller_netlist_equivalent() {
    check_entity("Lpddr4DfiController");
}

#[test]
fn dfi_lpddr4_nexus_phy_netlist_equivalent() {
    check_entity("DfiLpddr4NexusPhy");
}
