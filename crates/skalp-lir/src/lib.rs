#![allow(dead_code, unused_variables, unused_imports)]
//! SKALP LIR - Low-level Intermediate Representation
//!
//! Word-level and gate-level representations for hardware designs. The compilation flow is:
//!
//! ```text
//! HIR → MIR → Lir → synthesize() → GateNetlist → SIR (for simulation)
//! ```
//!
//! Key types:
//! - [`Lir`] - Word-level IR preserving multi-bit operations
//! - [`LirOp`] - Word-level operations (Add, Mux2, Reg, etc.)
//! - [`GateNetlist`] - Gate-level netlist from technology mapping
//! - [`PrimitiveType`] - Type of gate primitive (AND, OR, DFF, MUX2, etc.)
//! - [`CompiledIp`] - Precompiled IP binary format for distribution
//!
//! # Example
//!
//! ```ignore
//! use skalp_lir::{lower_mir_module_to_lir, synthesize, get_stdlib_library, SynthPreset};
//!
//! let mir = compile_to_mir(source)?;
//! let lir_result = lower_mir_module_to_lir(&mir.modules[0]);
//! let library = get_stdlib_library("generic_asic")?;
//! let result = synthesize(&lir_result.lir, &library, SynthPreset::Balanced);
//! println!("Cells: {}", result.netlist.cells.len());
//! ```

pub mod async_sta;
pub mod async_sta_fix;
pub mod carry_chain;
pub mod clock_dividers;
pub mod compiled_ip;
pub mod delay_calibration;
pub mod floorplan;
pub mod gate_lut_opt;
pub mod gate_netlist;
pub mod gate_optimizer;
pub mod glob;
pub mod hier_constants;
pub mod hierarchical_netlist;
pub mod known_bits;
pub mod latch_inference;
pub mod liberty;
pub mod lir;
pub mod mir_to_lir;
pub mod ncl_bundle;
pub mod ncl_constraints;
pub mod ncl_detect;
pub mod ncl_expand;
pub mod ncl_measure;
pub mod ncl_optimizer;
pub mod ncl_timing_closure;
pub mod ncl_wants;
pub mod netlist;
pub mod netlist_to_skalp;
pub mod path_rings;
pub mod pattern_detector;
pub mod pdk_netlist;
pub mod pipeline_annotations;
pub mod pipeline_choice;
pub mod primitive_eval;
pub mod primitives;
pub mod retime;
pub mod signal_trace;
pub mod switching_energy;
pub mod synth;
pub mod synth_cache;
pub mod tech_library;
pub mod tech_mapper;
pub mod technology;
pub mod timed_sim;
pub mod timing_constraints;

// Core primitive types (used by SIR for simulation)
pub use lir::{FitOverrides, HierarchyNode, LirSafetyInfo, NetId, PrimitiveId, PrimitiveType};

// LIR types (word-level, input to technology mapping)
pub use lir::{Lir, LirNode, LirNodeId, LirOp, LirSignal, LirSignalId, LirStats, NclSignalKind};

// Backward-compatible type aliases
pub use lir::{WordLir, WordLirStats, WordNode, WordNodeId, WordOp, WordSignal, WordSignalId};

// MIR to LIR transformation
pub use mir_to_lir::{
    lower_mir_module_to_lir, lower_mir_module_to_lir_skip_ncl, lower_mir_module_to_lir_with_bram,
    lower_mir_module_to_lir_with_context, MirToLirResult,
};

// Backward-compatible aliases for MIR to LIR
pub use mir_to_lir::{lower_mir_module_to_word_lir, MirToWordLirResult};

// Hierarchical MIR to LIR transformation
pub use mir_to_lir::{
    data_type_width, lower_mir_hierarchical, lower_mir_hierarchical_for_optimize_first,
    lower_mir_hierarchical_for_optimize_first_with_top, lower_mir_hierarchical_with_top,
    HierarchicalMirToLirResult, InstanceLirResult, PortConnectionInfo,
};

// Gate-level netlist (output of technology mapping)
pub use gate_netlist::{
    Cell, CellFailureMode, CellId, CellSafetyClassification, FaultType, GateNet, GateNetId,
    GateNetlist, GateNetlistStats,
};

// Technology library
pub use tech_library::{
    arrhenius_acceleration_factor, get_stdlib_library, list_stdlib_libraries,
    process_corner_factor, voltage_acceleration_factor, CellFunction, ClkBufCellInfo,
    ClkDivCellInfo, DecompConnectivity, DecompSource, DecompositionRule, DeratingFactors,
    DeratingPreset, DspCellInfo, DspPinMap, IoCellInfo, IoPinMap, LibraryCell,
    LibraryDeratingSummary, LibraryFailureMode, LibraryLoadError, OperatingConditions, PllCellInfo,
    PllPinMap, ProcessCorner, TechLibrary, TimingCorner,
};

// Synthesis
pub use tech_mapper::{
    insert_clock_buffers, insert_io_buffers, synthesize, synthesize_balanced, synthesize_for_area,
    synthesize_for_timing, synthesize_hierarchical, synthesize_hierarchical_cached,
};

// Structural pattern detection for safety mechanisms
pub use pattern_detector::{
    DetectedPatterns, DmrPattern, PatternDetector, TmrPattern, VoterPattern, VoterType,
    WatchdogPattern,
};

// Gate optimizer
pub use gate_optimizer::{GateOptimizer, OptimizationStats, PassStats};

// Signal tracer
pub use signal_trace::{SignalTrace, SignalTracer, TraceDirection, TraceError, TraceNode};

// NCL optimizer
pub use ncl_optimizer::{NclOptConfig, NclOptStats, NclOptimizer};

// NCL expansion
pub use ncl_expand::{
    apply_boundary_ncl_to_hierarchy, check_step_conditions, expand_to_ncl, expand_to_ncl_boundary,
    latch_candidates, step_condition_errors, AsyncState, LatchCandidate, NclConfig,
    NclExpandResult,
};

// Hierarchical netlist (for per-entity synthesis)
pub use hierarchical_netlist::{
    HierarchicalNetlist, HierarchicalSynthResult, InstanceNetlist, InstancePath, PortConnection,
};

// Synthesis engine (AIG-based optimization)
pub use synth::{
    Aig, AigBuilder, AigLit, AigNode, AigNodeId, AigSafetyInfo, AigStats, AigWriter, SynthConfig,
    SynthEngine, SynthPreset, SynthResult,
};

// Other exports
pub use netlist::Netlist;

// Compiled IP format
pub use compiled_ip::{
    generate_header, CompiledIp, CompiledIpHeader, CompiledPortDirection, CompiledPortInfo,
    GenericValue, SKB_MAGIC, SKB_VERSION,
};

// Async STA for NCL circuits
pub use async_sta::{
    analyze_async_timing, analyze_async_timing_multi_corner,
    analyze_async_timing_with_oscillations, AsyncSta, AsyncStaConfig, AsyncStaResult,
    AsyncStaStats, CompletionViolation, ForkViolation, MultiCornerStaResult, ViolationSeverity,
};

// Async STA fix (buffer insertion)
pub use async_sta_fix::{
    fix_fork_violations, fix_fork_violations_multi_corner, run_iterative_sta_fix,
    AsyncStaFixConfig, AsyncStaFixResult, FixStrategy, ForkFix, IterationResult,
    IterativeStaResult,
};

// NCL routing constraints (isochronic fork enforcement)
pub use ncl_constraints::{
    generate_ncl_constraints, CompletionGuard, MatchedDelayGroup, NclConstraintConfig,
    NclRoutingConstraints, ProximityGroup,
};

// NCL iterative timing closure (STA → PnR → STA loop)
pub use ncl_timing_closure::{
    post_pnr_iteration, pre_pnr_analysis, run_timing_closure, wire_delays_from_route_map,
    ClosureAction, ClosureIteration, ConvergenceReason, TimingClosureConfig, TimingClosureResult,
};
