#![allow(dead_code, unused_variables, unused_imports)]

//! SKALP MIR - Mid-level Intermediate Representation
//!
//! This crate handles:
//! - HIR to MIR transformation
//! - Process generation (always blocks)
//! - Optimization passes
//! - Preparation for code generation

pub mod bindings;
pub mod cdc_analysis;
pub mod compiler;
pub mod fpga_power;
pub mod hir_to_mir;
pub mod mir;
pub mod mir_validation;
pub mod monomorphize;
pub mod ncl_bridge;
pub mod optimize;
pub mod path_exceptions;
pub mod pipelining;
pub mod sim_clocks;
pub mod ssa_conversion;
pub mod timing;
pub mod transform;
pub mod undriven;
pub mod upf;

// Shared utility modules for consistent transformations
pub mod debug_scan_reader;
pub mod logic_analyzer;
pub mod memory_ports;
pub mod name_registry;
pub mod signal_naming;
pub mod type_flattening;
pub mod type_width;

// Re-export main types
pub use cdc_analysis::{CdcAnalyzer, CdcSeverity, CdcViolation, CdcViolationType};
pub use compiler::{
    debug_scan_layout, DebugScanOptions, HardwarePass, MirCompiler, OptimizationLevel,
};
pub use hir_to_mir::HirToMir;
pub use mir::{
    Assignment, AssignmentKind, BinaryOp, Block, CaseStatement, ConditionalCase, ContinuousAssign,
    DataType, EdgeSensitivity, EdgeType, EnumType, EnumVariant, Expression, ExpressionKind,
    GenerateBlock, GenerateBlockId, GenerateBlockKind, GenerateBody, GenerateCase, GenerateCaseArm,
    GenerateFor, GenerateIf, GenericParameter, GenericParameterType, IfStatement, LValue,
    LoopStatement, Mir, Module, ModuleId, ModuleInstance, MuxTree, NclBoundaryMode, ParallelCase,
    ParallelMux, Port, PortDirection, PortId, PriorityMux, Process, ProcessId, ProcessKind,
    ReduceOp, SafetyContext, SensitivityList, Signal, SignalId, Statement, StructField, StructType,
    UnaryOp, UnionType, Value, Variable, VariableId,
};
pub use mir_validation::{validate_mir, ValidationError};
pub use monomorphize::Monomorphizer;
pub use name_registry::{NameEntry, NameKind, NameRegistry, NameResolver, ResolvedName};
pub use optimize::{ConstantFolding, DeadCodeElimination, OptimizationPass};
pub use ssa_conversion::apply_ssa_conversion;

use anyhow::Result;
use skalp_frontend::Hir;

// Re-export Type from frontend for use in MIR Expression typing
pub use skalp_frontend::types::Type;

/// Lower HIR to MIR
pub fn lower_to_mir(hir: &Hir) -> Result<Mir> {
    // Phase 1: Monomorphize generic functions
    // This replaces generic functions with specialized (monomorphic) versions
    let mut monomorphizer = Monomorphizer::new();
    let monomorphic_hir = monomorphizer.monomorphize(hir);

    // Phase 2: Transform HIR to MIR
    let mut transformer = HirToMir::new();
    let mir = transformer.transform(&monomorphic_hir);

    // Validate MIR invariants
    // This catches bugs early if type flattening isn't complete
    if let Err(e) = validate_mir(&mir) {
        anyhow::bail!("MIR validation failed: {}", e);
    }

    Ok(mir)
}
