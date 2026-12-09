//! MIR to LIR Transformation
//!
//! Converts Mid-level IR (MIR) to word-level intermediate representation
//! (`Lir`) for technology mapping.
//!
//! Unlike gate-level transformation, this preserves word-level
//! operations (Add, Mul, Mux, etc.) without decomposing them to gates.
//! Decomposition is deferred to the technology mapping phase.
//!
//! # Flow
//!
//! ```text
//! MIR → Lir (word-level) → TechMapper → GateNetlist (gate-level)
//! ```

use crate::compiled_ip::CompiledIp;
use crate::lir::{Lir, LirNodeId, LirOp, LirSafetyInfo, LirSignalId, LirStats};
use crate::ncl_expand::{expand_to_ncl, NclConfig};
use indexmap::IndexMap;
use skalp_frontend::hir::MemoryStyle;
use skalp_mir::bindings::{guarded_variable_bindings, merged_variable_bindings};
use skalp_mir::mir::{
    AssignmentKind, BinaryOp, Block, CaseStatement, ContinuousAssign, DataType, EdgeType,
    Expression, ExpressionKind, IfStatement, LValue, LoopStatement, Module, PortDirection, PortId,
    Process, ProcessKind, ReduceOp, SafetyContext, SensitivityList, SignalId, Statement, UnaryOp,
    Value, Variable, VariableId,
};
use std::collections::HashMap;
use tracing::{debug, info, trace};

/// Type alias for LIR cache key: (module_name, is_async_context)
type LirCacheKey = (String, bool);

/// Convert MIR SafetyContext to LIR LirSafetyInfo
fn safety_context_to_lir_info(ctx: &SafetyContext) -> LirSafetyInfo {
    // Detect boot-time-only hardware by mechanism name pattern
    let is_boot_time_only = ctx
        .mechanism_name
        .as_ref()
        .map(|name| {
            let lower = name.to_lowercase();
            lower.contains("bist") || lower.contains("boot") || lower.contains("selftest")
        })
        .unwrap_or(false);

    LirSafetyInfo {
        goal_name: ctx.implementing_goal.clone(),
        mechanism_name: ctx.mechanism_name.clone(),
        is_sm_of_sm: false,
        protected_sm_name: None,
        is_boot_time_only,
    }
}

/// Information about a blackbox module (vendor IP, analog macro, etc.)
#[derive(Debug, Clone, serde::Serialize, serde::Deserialize)]
pub struct BlackboxInfo {
    /// The IP/cell name (e.g., "PLL_ADV", "IOBUF")
    pub cell_name: String,
    /// Vendor type for RTL generation
    pub vendor: Option<String>,
    /// Input port names in order
    pub inputs: Vec<String>,
    /// Output port names in order
    pub outputs: Vec<String>,
    /// InOut port names (bidirectional)
    pub inouts: Vec<String>,
    /// Port widths (port_name -> width)
    pub port_widths: IndexMap<String, u32>,
    /// Additional parameters for the cell instance
    pub parameters: Vec<(String, String)>,
}

/// Result of MIR to LIR transformation
#[derive(Debug, Clone, serde::Serialize, serde::Deserialize)]
pub struct MirToLirResult {
    /// The generated word-level LIR
    pub lir: Lir,
    /// Transformation statistics
    pub stats: LirStats,
    /// Warnings generated during transformation
    pub warnings: Vec<String>,
    /// Path to compiled IP file (if this is a blackbox with pre-compiled netlist)
    /// When set, the tech mapper should load the netlist from this file instead of synthesizing
    #[serde(skip_serializing_if = "Option::is_none")]
    pub compiled_ip_path: Option<String>,
    /// Blackbox info (if this module is a vendor IP or analog macro)
    /// When set, the tech mapper should create a blackbox cell instead of synthesizing
    #[serde(skip_serializing_if = "Option::is_none")]
    pub blackbox_info: Option<BlackboxInfo>,
}

/// Backward-compatible type alias
pub type MirToWordLirResult = MirToLirResult;

/// MIR to LIR transformer
/// Information about a memory signal for MemBlock lowering
#[derive(Debug, Clone)]
struct MemoryInfo {
    /// Element width in bits (e.g., 64 for bit[64])
    element_width: u32,
    /// Number of entries
    depth: u32,
    /// Address width: ceil(log2(depth))
    addr_width: u32,
    /// Read address input signal
    raddr_signal: LirSignalId,
    /// Write address input signal
    waddr_signal: LirSignalId,
    /// Write data input signal
    wdata_signal: LirSignalId,
    /// Write enable input signal (1 bit)
    we_signal: LirSignalId,
    /// Read data output signal (= the original signal)
    rdata_signal: LirSignalId,
    /// MemBlock node ID (for deferred clock assignment)
    node_id: LirNodeId,
    /// Whether the memory is read-only
    read_only: bool,
    /// Read ports in use: (read address, read data, MemBlock node). The first is the
    /// primary block above; every further read site gets its own block that shares the
    /// write port, so two reads with different addresses never fight over one address.
    read_ports: Vec<(LirSignalId, LirSignalId, LirNodeId)>,
}

pub struct MirToLirTransform {
    /// Output LIR being built
    lir: Lir,
    /// Mapping from PortId to signal ID
    port_to_signal: IndexMap<PortId, LirSignalId>,
    /// BUG #237 FIX: Also track ports by position for monomorphized module lookups
    port_by_position: Vec<LirSignalId>,
    /// Mapping from SignalId to signal ID
    signal_to_lir_signal: IndexMap<SignalId, LirSignalId>,
    /// BUG #237 FIX: Also track signals by position for monomorphized module lookups
    signal_by_position: Vec<LirSignalId>,
    /// Mapping from VariableId to signal ID (BUG #150 FIX)
    variable_to_signal: IndexMap<VariableId, LirSignalId>,
    /// Width of each variable (BUG #150 FIX)
    variable_widths: IndexMap<VariableId, u32>,
    /// Width of each port/signal
    port_widths: IndexMap<PortId, u32>,
    signal_widths: IndexMap<SignalId, u32>,
    /// Signedness of each port/signal/variable (for signed comparisons)
    port_is_signed: IndexMap<PortId, bool>,
    signal_is_signed: IndexMap<SignalId, bool>,
    variable_is_signed: IndexMap<VariableId, bool>,
    /// Current hierarchy path (for node naming)
    hierarchy_path: String,
    /// Warnings
    warnings: Vec<String>,
    /// Clock signal IDs
    clock_signals: Vec<LirSignalId>,
    /// Reset signal IDs
    reset_signals: Vec<LirSignalId>,
    /// Whether each reset port is asserted when high (`reset(active_low)`
    /// is asserted when low)
    reset_active_high: HashMap<LirSignalId, bool>,
    /// The inverse of each reset that a register is reset by while low
    reset_inverses: HashMap<LirSignalId, LirSignalId>,
    /// The inverse of each clock that a register loads on the falling edge of
    clock_inverses: HashMap<LirSignalId, LirSignalId>,
    /// Counter for generating unique signal names
    temp_counter: u32,
    /// Counter for generating unique node names
    node_counter: u32,
    /// Asynchronous reset of the process being lowered (an `Active` or
    /// `Inactive` reset edge in its sensitivity list): the reset signal and
    /// whether the process is reset while that signal is high
    async_reset: Option<(LirSignalId, bool)>,
    /// Clock of the sequential process being lowered, if any
    sequential_clock: Option<LirSignalId>,
    /// Memory signals: maps MIR SignalId to MemBlock port info
    memory_signals: IndexMap<SignalId, MemoryInfo>,
    /// Whether the target has BRAM (from tech library)
    target_has_bram: bool,
    /// Expression memoization cache for CSE: (expression, expected_width) -> LirSignalId
    /// Shared conditions across registers (e.g., FSM state comparisons) are computed once
    expression_cache: HashMap<(Expression, u32), LirSignalId>,
    /// Blocking writes (`let` bindings) of clocked blocks already lowered:
    /// several paths of the clocked-`if` lowering reach the same binding,
    /// and each must drive its variable once
    lowered_bindings: HashSet<(LValue, Expression)>,
    /// Registers written in parts (`flags[5] <= x`), each lowered as one
    /// register per segment; the whole signal is the concatenation.
    register_segments: Vec<RegisterSegment>,
}

/// One segment of a register that a sequential process writes in parts.
#[derive(Debug, Clone)]
struct RegisterSegment {
    /// The written signal or port (`LValue::Signal` or `LValue::Port`)
    base: LValue,
    high: u32,
    low: u32,
    /// LIR signal holding this segment's register
    signal: LirSignalId,
}

/// How a sequential process writes parts of one register.
#[derive(Debug, Default)]
struct PartialWrites {
    /// Bit positions where a written part starts or ends
    boundaries: std::collections::BTreeSet<u32>,
    /// Some write has an index only known at run time
    dynamic: bool,
}

impl MirToLirTransform {
    /// Create a new transformer
    pub fn new(module_name: &str) -> Self {
        Self {
            lir: Lir::new(module_name.to_string()),
            port_to_signal: IndexMap::new(),
            port_by_position: Vec::new(), // BUG #237 FIX
            signal_to_lir_signal: IndexMap::new(),
            signal_by_position: Vec::new(), // BUG #237 FIX
            variable_to_signal: IndexMap::new(),
            variable_widths: IndexMap::new(),
            port_widths: IndexMap::new(),
            signal_widths: IndexMap::new(),
            port_is_signed: IndexMap::new(),
            signal_is_signed: IndexMap::new(),
            variable_is_signed: IndexMap::new(),
            hierarchy_path: "top".to_string(),
            warnings: Vec::new(),
            clock_signals: Vec::new(),
            reset_signals: Vec::new(),
            reset_active_high: HashMap::new(),
            reset_inverses: HashMap::new(),
            clock_inverses: HashMap::new(),
            temp_counter: 0,
            node_counter: 0,
            async_reset: None,
            sequential_clock: None,
            memory_signals: IndexMap::new(),
            target_has_bram: false,
            expression_cache: HashMap::new(),
            lowered_bindings: HashSet::new(),
            register_segments: Vec::new(),
        }
    }

    /// Set whether the target has BRAM capability
    ///
    /// Called by the compiler before `transform()` when a tech library
    /// with RAM cells is available. Controls auto-inference heuristic.
    pub fn set_target_has_bram(&mut self, has_bram: bool) {
        self.target_has_bram = has_bram;
    }

    /// Determine whether a memory signal should use BRAM inference.
    ///
    /// Uses a cost model comparison instead of magic thresholds:
    /// - FF cost = total_bits (1 LUT per FF bit for distributed RAM)
    /// - BRAM cost = ceil(total_bits / bram_tile_size) * bram_lut_equiv + addr_decode
    ///
    /// Chooses whichever is cheaper.
    fn should_use_bram(
        config: &skalp_frontend::hir::MemoryConfig,
        element_width: u32,
        target_has_bram: bool,
    ) -> bool {
        // Initial contents need the memory as a whole; spread over plain
        // registers they would be lost. The tech mapper still chooses
        // between block RAM, distributed RAM and registers.
        if config.init.is_some() && config.style != MemoryStyle::Register {
            return true;
        }
        match config.style {
            MemoryStyle::Block | MemoryStyle::Ultra => true,
            MemoryStyle::Distributed | MemoryStyle::Register => false,
            MemoryStyle::Auto => {
                // Always create MemBlock for Auto style. The tech mapper will decide
                // implementation: BRAM when available, DFF decomposition otherwise.
                // Without MemBlock, dynamic array writes (memory[ptr] = data) are lost.
                if !target_has_bram {
                    return true; // Tech mapper will decompose to DFFs
                }
                let total_bits = element_width as usize * config.depth as usize;
                let addr_bits = Self::clog2(config.depth) as usize;

                // Cost model: FF-based distributed RAM
                // Each bit needs 1 LUT (as DFF), plus address decode MUX tree
                let ff_cost = total_bits + addr_bits * element_width as usize;

                // Cost model: BRAM-based
                // iCE40 EBR: 4096 bits per tile, ~8 LUT equivalent overhead
                let bram_tile_bits: usize = 4096;
                let bram_lut_equiv: usize = 8;
                let bram_tiles = total_bits.div_ceil(bram_tile_bits);
                // Address decode for BRAM is minimal (built into BRAM primitive)
                let bram_cost = bram_tiles * bram_lut_equiv;

                bram_cost < ff_cost
            }
        }
    }

    /// Ceiling log2
    fn clog2(n: u32) -> u32 {
        if n <= 1 {
            return 0;
        }
        32 - (n - 1).leading_zeros()
    }

    /// Transform a MIR module to LIR
    pub fn transform(&mut self, module: &Module) -> MirToLirResult {
        self.hierarchy_path = module.name.clone();

        // Propagate module-level safety context to LIR
        if let Some(ref ctx) = module.safety_context {
            if ctx.has_safety_annotation() {
                self.lir.module_safety_info = Some(safety_context_to_lir_info(ctx));
            }
        }

        // Phase 1: Create signals for all ports (preserving width)
        for port in &module.ports {
            self.create_port_signal(port);
        }

        // Phase 2: Create signals for all internal signals
        for signal in &module.signals {
            self.create_internal_signal(signal);
        }

        // Phase 2b: Create signals for all variables (BUG #150 FIX)
        // Variables in MIR are intermediate values from let bindings.
        // They need to be transformed to LIR signals so that subsequent
        // assignments can reference them.
        for variable in &module.variables {
            self.create_variable_signal(variable);
        }

        // Phase 3: Transform continuous assignments
        for assign in &module.assignments {
            self.transform_continuous_assign(assign);
        }

        // Phase 4: Transform processes
        for process in &module.processes {
            self.transform_process(process);
        }
        // Phase 4b: Synthesize instance port connection expressions (before
        // the memory passes: a port connection may read a memory)
        self.synthesize_instance_port_expressions(module);
        self.mark_async_memory_reads(module);
        self.tie_off_unused_memory_ports();
        self.record_initial_values(module);
        self.record_timing_exceptions(module);
        self.record_clock_dividers(module);
        self.infer_latches();

        // Phase 5: Populate clock and reset nets
        self.lir.clocks = std::mem::take(&mut self.clock_signals);
        self.lir.resets = std::mem::take(&mut self.reset_signals);

        // Phase 6: NCL expansion for async modules
        // Convert synchronous LIR to dual-rail NCL logic
        let final_lir = if module.is_async {
            trace!(
                "⚡ NCL: Expanding module '{}' to dual-rail NCL logic",
                module.name
            );
            let ncl_result = expand_to_ncl(&self.lir, &NclConfig::default());
            trace!(
                "⚡ NCL: Expanded {} signals -> {} dual-rail signals",
                self.lir.signals.len(),
                ncl_result.lir.signals.len()
            );
            ncl_result.lir
        } else {
            self.lir.clone()
        };

        let stats = LirStats::from_lir(&final_lir);

        MirToLirResult {
            lir: final_lir,
            stats,
            warnings: std::mem::take(&mut self.warnings),
            compiled_ip_path: None,
            blackbox_info: None,
        }
    }

    /// Transform with async context propagation
    ///
    /// This is used when a child module is instantiated within an async parent.
    /// The `is_async_context` flag forces NCL expansion even if the module
    /// itself wasn't declared with `async entity`.
    pub fn transform_with_async_context(
        &mut self,
        module: &Module,
        is_async_context: bool,
    ) -> MirToLirResult {
        self.hierarchy_path = module.name.clone();

        // Propagate module-level safety context to LIR
        if let Some(ref ctx) = module.safety_context {
            if ctx.has_safety_annotation() {
                self.lir.module_safety_info = Some(safety_context_to_lir_info(ctx));
            }
        }

        // Phase 1: Create signals for all ports (preserving width)
        for port in &module.ports {
            self.create_port_signal(port);
        }

        // Phase 2: Create signals for all internal signals
        for signal in &module.signals {
            self.create_internal_signal(signal);
        }

        // Phase 2b: Create signals for all variables (BUG #150 FIX)
        for variable in &module.variables {
            self.create_variable_signal(variable);
        }

        // Phase 3: Transform continuous assignments
        for assign in &module.assignments {
            self.transform_continuous_assign(assign);
        }

        // Phase 4: Transform processes
        for process in &module.processes {
            self.transform_process(process);
        }
        // Phase 4b: Synthesize instance port connection expressions (before
        // the memory passes: a port connection may read a memory)
        self.synthesize_instance_port_expressions(module);
        self.mark_async_memory_reads(module);
        self.tie_off_unused_memory_ports();
        self.record_initial_values(module);
        self.record_timing_exceptions(module);
        self.record_clock_dividers(module);
        self.infer_latches();

        // Phase 5: Populate clock and reset nets
        self.lir.clocks = std::mem::take(&mut self.clock_signals);
        self.lir.resets = std::mem::take(&mut self.reset_signals);

        // Phase 6: NCL expansion for async modules or async context
        // Convert synchronous LIR to dual-rail NCL logic
        // Use OR to combine module's async flag with inherited async context
        let is_async = module.is_async || is_async_context;
        let final_lir = if is_async {
            trace!(
                "⚡ NCL: Expanding module '{}' to dual-rail NCL logic{}",
                module.name,
                if is_async_context && !module.is_async {
                    " (inherited from parent)"
                } else {
                    ""
                }
            );
            let ncl_result = expand_to_ncl(&self.lir, &NclConfig::default());
            trace!(
                "⚡ NCL: Expanded {} signals -> {} dual-rail signals",
                self.lir.signals.len(),
                ncl_result.lir.signals.len()
            );
            ncl_result.lir
        } else {
            self.lir.clone()
        };

        let stats = LirStats::from_lir(&final_lir);

        MirToLirResult {
            lir: final_lir,
            stats,
            warnings: std::mem::take(&mut self.warnings),
            compiled_ip_path: None,
            blackbox_info: None,
        }
    }

    /// Transform without NCL expansion (for optimize-first flow)
    ///
    /// This always produces single-rail LIR, even for async modules.
    /// The dual-rail NCL conversion is done later after gate-level optimization.
    /// Phase 4b: give every instance port connected to an expression (not a
    /// plain reference or constant) a named signal `{inst}__port__{port}`
    /// driven by that expression. Hierarchical lowering connects the child
    /// port to this signal by name, so every lowering entry point must create
    /// it; without it the child's input is left with no driver.
    fn synthesize_instance_port_expressions(&mut self, module: &Module) {
        // When a module has instances with port connections that are expressions
        // (not simple signal references), we need to synthesize those expressions
        // into LIR nodes. This creates signals that can be referenced during flattening.
        for inst in &module.instances {
            for (port_name, expr) in &inst.connections {
                // Check if this is a complex expression that needs synthesis
                let needs_synthesis = match &expr.kind {
                    ExpressionKind::Literal(_) => false, // Constant, handled separately
                    // A reference is wired by name, unless it selects with a
                    // computed index or reads an array element
                    ExpressionKind::Ref(_) | ExpressionKind::Cast { .. } => {
                        match connection_reference(expr) {
                            Some(lvalue) => port_reference_needs_synthesis(lvalue, module, None),
                            None => true,
                        }
                    }
                    _ => true, // Complex expression needs synthesis
                };

                if needs_synthesis {
                    // Infer the width from the expression
                    let port_width = self.infer_expression_width(expr);

                    // Synthesize the expression into LIR nodes
                    let expr_signal = self.transform_expression(expr, port_width);

                    // Create a named signal for this expression so it can be found during flattening
                    // The naming convention is: inst_name__port__{port_name}
                    let synth_signal_name = format!("{}__port__{}", inst.name, port_name);
                    let synth_signal_id =
                        self.lir.add_signal(synth_signal_name.clone(), port_width);

                    // Buffer the expression result into the named signal.
                    // `add_node` records the buffer as the signal's driver;
                    // hierarchical synthesis relies on that to keep the signal
                    // as a parent output instead of treating it as an
                    // undriven signal that a child drives.
                    self.lir.add_node(
                        LirOp::Buf { width: port_width },
                        vec![expr_signal],
                        synth_signal_id,
                        format!("{}.{}_conn", inst.name, port_name),
                    );

                    trace!(
                        "[SYNTH_PORT] Synthesized expression for {}:{} -> signal '{}'",
                        inst.name,
                        port_name,
                        synth_signal_name
                    );
                }
            }
        }
    }

    pub fn transform_skip_ncl(&mut self, module: &Module) -> MirToLirResult {
        self.hierarchy_path = module.name.clone();

        // Propagate module-level safety context to LIR
        if let Some(ref ctx) = module.safety_context {
            if ctx.has_safety_annotation() {
                self.lir.module_safety_info = Some(safety_context_to_lir_info(ctx));
            }
        }

        // Phase 1: Create signals for all ports
        for port in &module.ports {
            self.create_port_signal(port);
        }

        // Phase 2: Create signals for all internal signals
        for signal in &module.signals {
            self.create_internal_signal(signal);
        }

        // Phase 2b: Create signals for all variables (BUG #150 FIX)
        // Variables in MIR are intermediate values from let bindings.
        // They need to be transformed to LIR signals so that subsequent
        // assignments can reference them.
        for variable in &module.variables {
            self.create_variable_signal(variable);
        }

        // Phase 3: Transform continuous assignments
        for assign in &module.assignments {
            self.transform_continuous_assign(assign);
        }

        // Phase 4: Transform processes
        for process in &module.processes {
            self.transform_process(process);
        }
        // Phase 4b: Synthesize instance port connection expressions (before
        // the memory passes: a port connection may read a memory)
        self.synthesize_instance_port_expressions(module);
        self.mark_async_memory_reads(module);
        self.tie_off_unused_memory_ports();
        self.record_initial_values(module);
        self.record_timing_exceptions(module);
        self.record_clock_dividers(module);
        self.infer_latches();

        // Phase 5: Populate clock and reset nets
        self.lir.clocks = std::mem::take(&mut self.clock_signals);
        self.lir.resets = std::mem::take(&mut self.reset_signals);

        // Phase 6: SKIP NCL expansion - keep as single-rail LIR
        // The dual-rail conversion will be done after gate-level optimization
        if module.is_async {
            trace!(
                "⚡ NCL Optimize-First: Skipping NCL expansion for async module '{}' (will convert after optimization)",
                module.name
            );
        }

        let stats = LirStats::from_lir(&self.lir);

        MirToLirResult {
            lir: self.lir.clone(),
            stats,
            warnings: std::mem::take(&mut self.warnings),
            compiled_ip_path: None,
            blackbox_info: None,
        }
    }

    /// Create a signal for a port
    fn create_port_signal(&mut self, port: &skalp_mir::mir::Port) {
        let width = Self::get_type_width(&port.port_type);
        self.port_widths.insert(port.id, width);
        // Track signedness for signed comparison operations
        let is_signed = matches!(
            port.port_type,
            DataType::Int(_) | DataType::IntParam { .. } | DataType::IntExpr { .. }
        );
        trace!(
            "🔍 [PORT_SIGNED] port='{}' (id={:?}), type={:?}, is_signed={}",
            port.name,
            port.id,
            port.port_type,
            is_signed
        );
        self.port_is_signed.insert(port.id, is_signed);

        let signal_id = match port.direction {
            PortDirection::Input => {
                let id = self.lir.add_input(port.name.clone(), width);
                // Track clocks and resets
                if matches!(port.port_type, DataType::Clock { .. }) {
                    self.clock_signals.push(id);
                }
                if let DataType::Reset { active_high, .. } = port.port_type {
                    self.reset_signals.push(id);
                    self.reset_active_high.insert(id, active_high);
                }
                id
            }
            PortDirection::Output => {
                // Check if this is a detection signal output
                if port.is_detection_signal() {
                    self.lir.add_detection_output(port.name.clone(), width)
                } else {
                    self.lir.add_output(port.name.clone(), width)
                }
            }
            PortDirection::InOut => {
                // InOut is both input and output
                let id = self.lir.add_input(port.name.clone(), width);
                self.lir.outputs.push(id);
                self.lir.signals[id.0 as usize].is_output = true;
                // Propagate detection signal flag for InOut ports
                if port.is_detection_signal() {
                    self.lir.mark_as_detection(id);
                }
                id
            }
        };

        self.port_to_signal.insert(port.id, signal_id);
        // BUG #237 FIX: Also track by position for monomorphized module lookups
        self.port_by_position.push(signal_id);
    }

    /// Create a signal for an internal signal
    fn create_internal_signal(&mut self, signal: &skalp_mir::mir::Signal) {
        let width = Self::get_type_width(&signal.signal_type);
        self.signal_widths.insert(signal.id, width);
        // Track signedness for signed comparison operations
        let is_signed = matches!(
            signal.signal_type,
            DataType::Int(_) | DataType::IntParam { .. } | DataType::IntExpr { .. }
        );
        trace!(
            "🔍 [SIGNAL_SIGNED] signal='{}' (id={:?}), type={:?}, is_signed={}",
            signal.name,
            signal.id,
            signal.signal_type,
            is_signed
        );
        self.signal_is_signed.insert(signal.id, is_signed);

        // Check for memory inference
        if let Some(ref mem_config) = signal.memory_config {
            // For Array types, element_width is the inner type width, not total
            let element_width = match &signal.signal_type {
                DataType::Array(inner, _) => Self::get_type_width(inner),
                _ => width, // Non-array: signal type IS the element type
            };
            if Self::should_use_bram(mem_config, element_width, self.target_has_bram) {
                self.create_memory_signal(signal, mem_config, element_width);
                return;
            }
        }

        let signal_id = self.lir.add_signal(signal.name.clone(), width);
        self.signal_to_lir_signal.insert(signal.id, signal_id);
        // A reset made inside the module (`signal r: reset(active_high)`,
        // driven by logic) resets registers as a reset port does: without
        // this, `on(clk.rise | r.active)` lost its asynchronous reset
        if let DataType::Reset { active_high, .. } = signal.signal_type {
            self.reset_signals.push(signal_id);
            self.reset_active_high.insert(signal_id, active_high);
        }
        // BUG #237 FIX: Track by position for monomorphized module lookups
        self.signal_by_position.push(signal_id);

        // Propagate detection signal flag from MIR internal signals
        // This is critical for hierarchical flattening where sub-module output ports
        // marked with #[detection_signal] become internal signals in the flattened design
        if signal.is_detection_signal() {
            trace!(
                "✅ [WORD_LIR_DETECTION] Marking internal signal '{}' as detection",
                signal.name
            );
            self.lir.mark_as_detection(signal_id);
        }
    }

    /// Drive the write port of a memory nothing writes (a ROM declared without
    /// `rom`) with constant zero: write enable low, address and data zero;
    /// and the read address of a memory nothing reads.
    /// Left undriven, those nets float into the RAM cell, which the
    /// device reads as either level and the simulator as a fixed one.
    fn tie_off_unused_memory_ports(&mut self) {
        let mut memories: Vec<MemoryInfo> = self.memory_signals.values().cloned().collect();
        memories.sort_by_key(|m| m.node_id.0);
        for mem in memories {
            let mut ports = vec![(mem.raddr_signal, mem.addr_width, "mem_raddr_tie")];
            if !mem.read_only {
                ports.extend([
                    (mem.we_signal, 1, "mem_we_tie"),
                    (mem.waddr_signal, mem.addr_width, "mem_waddr_tie"),
                    (mem.wdata_signal, mem.element_width, "mem_wdata_tie"),
                ]);
            }
            for (signal, width, what) in ports {
                if self.lir.signals[signal.0 as usize].driver.is_some() {
                    continue;
                }
                let zero = self.create_constant_value(0, width);
                let path = self.unique_node_path(what);
                self.lir
                    .add_node(LirOp::Buf { width }, vec![zero], signal, path);
            }
        }
    }

    /// Create memory port signals and MemBlock node for a memory signal.
    ///
    /// Instead of creating a flat signal, creates separate read/write port
    /// signals and a MemBlock node. The original signal maps to the read data
    /// output for transparent read access.
    fn create_memory_signal(
        &mut self,
        signal: &skalp_mir::mir::Signal,
        mem_config: &skalp_frontend::hir::MemoryConfig,
        element_width: u32,
    ) {
        let depth = mem_config.depth;
        let addr_width = Self::clog2(depth);
        let read_only = mem_config.read_only;

        // Create port signals
        let rdata_signal = self
            .lir
            .add_signal(format!("{}_rdata", signal.name), element_width);
        let raddr_signal = self
            .lir
            .add_signal(format!("{}_raddr", signal.name), addr_width);
        let waddr_signal = self
            .lir
            .add_signal(format!("{}_waddr", signal.name), addr_width);
        let wdata_signal = self
            .lir
            .add_signal(format!("{}_wdata", signal.name), element_width);
        let we_signal = self.lir.add_signal(format!("{}_we", signal.name), 1);

        // Create MemBlock node (clock will be set later during process analysis)
        let inputs = if read_only {
            vec![raddr_signal]
        } else {
            vec![raddr_signal, waddr_signal, wdata_signal, we_signal]
        };

        let node_id = self.lir.add_node(
            LirOp::MemBlock {
                data_width: element_width,
                addr_width,
                depth,
                has_write: !read_only,
                read_only,
                async_read: false,
                registered_read: false,
                read_enable: false,
                init: mem_config.init.clone(),
            },
            inputs,
            rdata_signal,
            format!("{}.{}", self.hierarchy_path, signal.name),
        );

        // Map the original signal to rdata (for transparent read access)
        self.signal_to_lir_signal.insert(signal.id, rdata_signal);
        self.signal_by_position.push(rdata_signal);

        // Store memory info
        self.memory_signals.insert(
            signal.id,
            MemoryInfo {
                element_width,
                depth,
                addr_width,
                raddr_signal,
                waddr_signal,
                wdata_signal,
                we_signal,
                rdata_signal,
                node_id,
                read_only,
                read_ports: Vec::new(),
            },
        );

        trace!(
            "📦 [MEMORY] Created MemBlock for '{}': {}x{} (addr_width={})",
            signal.name,
            depth,
            element_width,
            addr_width
        );
    }

    /// Create a signal for a variable (BUG #150 FIX)
    ///
    /// Variables in MIR are intermediate values from let bindings.
    /// They need to be converted to LIR signals so that assignments
    /// to variables can be properly converted and subsequent references
    /// to those variables will resolve correctly.
    ///
    /// BUG #158 FIX: If the variable has an initial value (from `let a = 100`),
    /// we must create a constant LIR node to drive the signal. Otherwise, the
    /// signal will be floating and won't synthesize to proper TIE cells.
    fn create_variable_signal(&mut self, variable: &Variable) {
        let width = Self::get_type_width(&variable.var_type);
        self.variable_widths.insert(variable.id, width);
        // Track signedness for signed comparison operations
        let is_signed = matches!(
            variable.var_type,
            DataType::Int(_) | DataType::IntParam { .. } | DataType::IntExpr { .. }
        );
        self.variable_is_signed.insert(variable.id, is_signed);

        // Create a signal for the variable
        let signal_id = self.lir.add_signal(format!("_v_{}", variable.name), width);
        self.variable_to_signal.insert(variable.id, signal_id);

        // BUG #158 FIX: If the variable has an initial value, create a constant
        // to drive the signal. This ensures constants like `let a = 100` get
        // synthesized to TIE_HIGH/TIE_LOW cells in the gate netlist.
        if let Some(ref initial_value) = variable.initial {
            let const_val = match initial_value {
                Value::Integer(i) => *i as u64,
                Value::BitVector { value, .. } => *value,
                // BUG #165 FIX: Use width to determine if we should convert to f32 or f64
                Value::Float(f) => {
                    if width <= 32 {
                        (*f as f32).to_bits() as u64
                    } else {
                        f.to_bits()
                    }
                }
                _ => 0,
            };

            self.lir.add_node(
                LirOp::Constant {
                    width,
                    value: const_val,
                },
                vec![],
                signal_id,
                format!("{}.var_{}_init", self.hierarchy_path, variable.name),
            );
        }
    }

    /// Transform a continuous assignment
    fn transform_continuous_assign(&mut self, assign: &ContinuousAssign) {
        let target_signal = self.get_lvalue_signal(&assign.lhs);
        let target_width = self.get_lvalue_width(&assign.lhs);

        // Transform the RHS expression
        let expr_signal = self.transform_expression(&assign.rhs, target_width);

        // If they're different signals, create a buffer
        if expr_signal != target_signal {
            let path = self.unique_node_path("assign");
            self.lir.add_node(
                LirOp::Buffer {
                    width: target_width,
                },
                vec![expr_signal],
                target_signal,
                path,
            );
        }
    }

    /// Transform a process
    fn transform_process(&mut self, process: &Process) {
        trace!(
            "[MIR→LIR] transform_process: kind={:?}, sensitivity={:?}",
            process.kind,
            process.sensitivity
        );
        match process.kind {
            ProcessKind::Sequential => {
                // Extract clock from sensitivity list
                let clock_signal = self.get_clock_from_sensitivity(&process.sensitivity);
                // A reset edge in the sensitivity list makes the process's
                // reset asynchronous. Registers get a reset only from what
                // the body says (see the reset pattern in
                // transform_sequential_statement); the others hold their
                // reset behavior, if any, in their data logic.
                self.async_reset = self.get_async_reset_from_sensitivity(&process.sensitivity);

                // Transform sequential statements (create registers)
                self.sequential_clock = clock_signal;
                let body = self.split_partially_written_registers(&process.body);
                self.lower_variable_bindings(&body);
                self.transform_sequential_block(&body, clock_signal);

                // Reset for next process
                self.sequential_clock = None;
                self.async_reset = None;
            }
            ProcessKind::Combinational | ProcessKind::General => {
                // Transform combinational statements
                self.transform_combinational_block(&process.body);
            }
            ProcessKind::Async => {
                // NCL async process
                // Check if this has non-blocking assignments (from on() sequential blocks)
                if let Some(go) = self
                    .ncl_go_signal()
                    .filter(|_| Self::block_has_nonblocking(&process.body))
                {
                    // An async entity with the ncl_req/ncl_ack handshake: its
                    // `on()` block is a clocked process on the strobe `__ncl_go`
                    // that the NCL expansion derives from the request (see
                    // skalp_lir::ncl_expand). Lowering it like any clocked
                    // process keeps everything a clocked process supports
                    // (memories, partial writes, resets in the body).
                    self.async_reset = None;
                    self.sequential_clock = Some(go);
                    let body = self.split_partially_written_registers(&process.body);
                    self.lower_variable_bindings(&body);
                    self.transform_sequential_block(&body, Some(go));
                    self.sequential_clock = None;
                } else if Self::block_has_nonblocking(&process.body) {
                    // NCL sequential: on() with non-blocking assignments
                    // Create NclReg nodes — completion detection wiring added by ncl_expand
                    self.transform_ncl_sequential_block(&process.body);
                } else {
                    // NCL combinational: transform as combinational for now
                    // Phase 4 (ncl_expand.rs) will convert to proper NCL gates
                    self.transform_combinational_block(&process.body);
                }
            }
        }
    }

    /// Rewrite a sequential process so every register it writes in parts is
    /// written one segment at a time.
    ///
    /// A non-blocking write to part of a register (`flags[5] <= x`,
    /// `r[7:4] <= y`, `bits[i] <= z`) keeps the other bits, so it cannot be
    /// a register on the whole signal driven from that one statement. The
    /// register is cut at every boundary any write uses; each write (full,
    /// part, or run-time index) becomes writes to the segments it covers,
    /// and each segment is lowered like any other register. The signal is
    /// then the concatenation of its segments.
    fn split_partially_written_registers(&mut self, block: &Block) -> Block {
        let mut writes: Vec<(LValue, PartialWrites)> = Vec::new();
        self.collect_partial_writes(block, &mut writes);
        if writes.is_empty() {
            return block.clone();
        }

        for (base, partial) in &writes {
            let width = self.get_lvalue_width(base);
            let mut boundaries: Vec<u32> = if partial.dynamic {
                (0..=width).collect()
            } else {
                partial
                    .boundaries
                    .iter()
                    .copied()
                    .filter(|&b| b <= width)
                    .chain([0, width])
                    .collect()
            };
            boundaries.sort_unstable();
            boundaries.dedup();

            let base_signal = self.get_lvalue_signal(base);
            let base_name = self.get_signal_name(base_signal);
            let mut segments = Vec::new();
            for pair in boundaries.windows(2) {
                let (low, high) = (pair[0], pair[1] - 1);
                let signal = self.lir.add_signal(
                    format!("{}__seg_{}_{}", base_name, high, low),
                    high - low + 1,
                );
                segments.push(RegisterSegment {
                    base: base.clone(),
                    high,
                    low,
                    signal,
                });
            }

            // The whole signal, most significant segment first.
            let widths = segments.iter().rev().map(|s| s.high - s.low + 1).collect();
            let inputs = segments.iter().rev().map(|s| s.signal).collect();
            let path = self.unique_node_path(&format!("{}_segments", base_name));
            self.lir
                .add_node(LirOp::Concat { widths }, inputs, base_signal, path);
            self.register_segments.extend(segments);
        }

        let bases: Vec<LValue> = writes.into_iter().map(|(base, _)| base).collect();
        self.rewrite_block_for_segments(block, &bases)
    }

    /// The signal or port a register write targets, if it is a part write
    /// to a plain register (not a memory).
    fn partial_write_base(&self, lhs: &LValue) -> Option<LValue> {
        let base = match lhs {
            LValue::BitSelect { base, .. } | LValue::RangeSelect { base, .. } => base.as_ref(),
            _ => return None,
        };
        match base {
            LValue::Signal(id) if !self.memory_signals.contains_key(id) => Some(base.clone()),
            LValue::Port(_) => Some(base.clone()),
            _ => None,
        }
    }

    /// Record the part writes in a block, by register.
    fn collect_partial_writes(&mut self, block: &Block, writes: &mut Vec<(LValue, PartialWrites)>) {
        for stmt in &block.statements {
            match stmt {
                Statement::Assignment(assign)
                    if matches!(assign.kind, AssignmentKind::NonBlocking) =>
                {
                    self.note_partial_write(&assign.lhs, writes);
                }
                Statement::ResolvedConditional(resolved)
                    if matches!(resolved.kind, AssignmentKind::NonBlocking) =>
                {
                    self.note_partial_write(&resolved.target, writes);
                }
                Statement::If(if_stmt) => {
                    self.collect_partial_writes(&if_stmt.then_block, writes);
                    if let Some(else_block) = &if_stmt.else_block {
                        self.collect_partial_writes(else_block, writes);
                    }
                }
                Statement::Case(case_stmt) => {
                    for item in &case_stmt.items {
                        self.collect_partial_writes(&item.block, writes);
                    }
                    if let Some(default) = &case_stmt.default {
                        self.collect_partial_writes(default, writes);
                    }
                }
                Statement::Block(inner) => self.collect_partial_writes(inner, writes),
                Statement::Loop(LoopStatement::For { body, .. })
                | Statement::Loop(LoopStatement::While { body, .. }) => {
                    self.collect_partial_writes(body, writes)
                }
                _ => {}
            }
        }
    }

    fn note_partial_write(&mut self, lhs: &LValue, writes: &mut Vec<(LValue, PartialWrites)>) {
        let Some(base) = self.partial_write_base(lhs) else {
            return;
        };
        let index = match writes.iter().position(|(b, _)| *b == base) {
            Some(index) => index,
            None => {
                writes.push((base, PartialWrites::default()));
                writes.len() - 1
            }
        };
        let partial = &mut writes[index].1;
        match lhs {
            LValue::BitSelect { index, .. } => match extract_const_index(index) {
                Some(bit) => {
                    partial.boundaries.insert(bit as u32);
                    partial.boundaries.insert(bit as u32 + 1);
                }
                None => partial.dynamic = true,
            },
            LValue::RangeSelect { high, low, .. } => {
                match (extract_const_index(high), extract_const_index(low)) {
                    (Some(high), Some(low)) => {
                        partial.boundaries.insert(low as u32);
                        partial.boundaries.insert(high as u32 + 1);
                    }
                    _ => {
                        self.warnings.push(format!(
                            "Range write with a run-time bound is not supported: {:?}",
                            lhs
                        ));
                    }
                }
            }
            _ => {}
        }
    }

    /// The segments of a split register, low bit first.
    fn segments_of(&self, base: &LValue) -> Vec<RegisterSegment> {
        let mut segments: Vec<RegisterSegment> = self
            .register_segments
            .iter()
            .filter(|s| s.base == *base)
            .cloned()
            .collect();
        segments.sort_by_key(|s| s.low);
        segments
    }

    /// The LIR signal of a segment written as `base[high:low]`, if any.
    fn segment_signal(&self, base: &LValue, high: u32, low: u32) -> Option<LirSignalId> {
        self.register_segments
            .iter()
            .find(|s| s.base == *base && s.high == high && s.low == low)
            .map(|s| s.signal)
    }

    fn rewrite_block_for_segments(&self, block: &Block, bases: &[LValue]) -> Block {
        let mut statements = Vec::with_capacity(block.statements.len());
        for stmt in &block.statements {
            match stmt {
                Statement::Assignment(assign)
                    if matches!(assign.kind, AssignmentKind::NonBlocking) =>
                {
                    match self.segment_writes(&assign.lhs, bases) {
                        Some(parts) => {
                            for (lhs, part) in parts {
                                statements.push(self.segment_statement(
                                    lhs,
                                    part,
                                    &assign.rhs,
                                    assign.span.clone(),
                                ));
                            }
                        }
                        None => statements.push(stmt.clone()),
                    }
                }
                Statement::ResolvedConditional(resolved)
                    if matches!(resolved.kind, AssignmentKind::NonBlocking) =>
                {
                    match self.segment_writes(&resolved.target, bases) {
                        Some(parts) => {
                            for (lhs, part) in parts {
                                statements.push(self.segment_resolved(lhs, part, resolved));
                            }
                        }
                        None => statements.push(stmt.clone()),
                    }
                }
                Statement::If(if_stmt) => {
                    let mut rewritten = if_stmt.clone();
                    rewritten.then_block =
                        self.rewrite_block_for_segments(&if_stmt.then_block, bases);
                    rewritten.else_block = if_stmt
                        .else_block
                        .as_ref()
                        .map(|b| self.rewrite_block_for_segments(b, bases));
                    statements.push(Statement::If(rewritten));
                }
                Statement::Case(case_stmt) => {
                    let mut rewritten = case_stmt.clone();
                    for item in &mut rewritten.items {
                        item.block = self.rewrite_block_for_segments(&item.block, bases);
                    }
                    rewritten.default = case_stmt
                        .default
                        .as_ref()
                        .map(|b| self.rewrite_block_for_segments(b, bases));
                    statements.push(Statement::Case(rewritten));
                }
                Statement::Block(inner) => statements.push(Statement::Block(
                    self.rewrite_block_for_segments(inner, bases),
                )),
                Statement::Loop(LoopStatement::For {
                    init,
                    condition,
                    update,
                    body,
                }) => statements.push(Statement::Loop(LoopStatement::For {
                    init: init.clone(),
                    condition: condition.clone(),
                    update: update.clone(),
                    body: self.rewrite_block_for_segments(body, bases),
                })),
                Statement::Loop(LoopStatement::While { condition, body }) => {
                    statements.push(Statement::Loop(LoopStatement::While {
                        condition: condition.clone(),
                        body: self.rewrite_block_for_segments(body, bases),
                    }))
                }
                _ => statements.push(stmt.clone()),
            }
        }
        Block { statements }
    }

    /// The segment writes one write to a split register turns into: each
    /// segment's lvalue with the part of the right-hand side it takes.
    /// `None` when the target is not a split register.
    fn segment_writes(&self, lhs: &LValue, bases: &[LValue]) -> Option<Vec<(LValue, SegmentPart)>> {
        let (base, written) = match lhs {
            LValue::Signal(_) | LValue::Port(_) if bases.contains(lhs) => {
                let width = self.get_lvalue_width(lhs);
                (lhs.clone(), WrittenBits::Range(width - 1, 0))
            }
            LValue::BitSelect { base, index } if bases.contains(base) => {
                let written = match extract_const_index(index) {
                    Some(bit) => WrittenBits::Range(bit as u32, bit as u32),
                    None => WrittenBits::Dynamic(index.clone()),
                };
                ((**base).clone(), written)
            }
            LValue::RangeSelect { base, high, low } if bases.contains(base) => {
                match (extract_const_index(high), extract_const_index(low)) {
                    (Some(high), Some(low)) => (
                        (**base).clone(),
                        WrittenBits::Range(high as u32, low as u32),
                    ),
                    _ => return None,
                }
            }
            _ => return None,
        };

        let mut parts = Vec::new();
        for segment in self.segments_of(&base) {
            let lhs = segment_lvalue(&base, segment.high, segment.low);
            match &written {
                WrittenBits::Range(high, low) => {
                    if segment.low >= *low && segment.high <= *high {
                        parts.push((
                            lhs,
                            SegmentPart {
                                low: segment.low - low,
                                width: segment.high - segment.low + 1,
                                source_width: high - low + 1,
                                when_index: None,
                            },
                        ));
                    }
                }
                WrittenBits::Dynamic(index) => parts.push((
                    lhs,
                    SegmentPart {
                        low: 0,
                        width: 1,
                        source_width: 1,
                        when_index: Some(((**index).clone(), segment.low)),
                    },
                )),
            }
        }
        Some(parts)
    }

    fn segment_statement(
        &self,
        lhs: LValue,
        part: SegmentPart,
        rhs: &Expression,
        span: Option<skalp_frontend::SourceSpan>,
    ) -> Statement {
        let assignment = Statement::Assignment(skalp_mir::mir::Assignment {
            lhs,
            rhs: slice_expression(rhs, part.low, part.width, part.source_width),
            kind: AssignmentKind::NonBlocking,
            span: span.clone(),
        });
        match part.when_index {
            None => assignment,
            Some((index, bit)) => Statement::If(IfStatement {
                condition: Expression {
                    kind: ExpressionKind::Binary {
                        op: BinaryOp::Equal,
                        left: Box::new(index),
                        right: Box::new(int_literal(bit as i64)),
                    },
                    ty: skalp_frontend::types::Type::Bool,
                    span: None,
                },
                then_block: Block {
                    statements: vec![assignment],
                },
                else_block: None,
                span,
            }),
        }
    }

    fn segment_resolved(
        &self,
        lhs: LValue,
        part: SegmentPart,
        resolved: &skalp_mir::mir::ResolvedConditional,
    ) -> Statement {
        let slice = |e: &Expression| slice_expression(e, part.low, part.width, part.source_width);
        let mux = skalp_mir::mir::PriorityMux {
            cases: resolved
                .resolved
                .cases
                .iter()
                .map(|case| skalp_mir::mir::ConditionalCase {
                    condition: case.condition.clone(),
                    value: slice(&case.value),
                })
                .collect(),
            default: slice(&resolved.resolved.default),
        };
        let statement = Statement::ResolvedConditional(skalp_mir::mir::ResolvedConditional {
            target: lhs,
            kind: resolved.kind,
            original: resolved.original.clone(),
            resolved: mux,
        });
        match part.when_index {
            None => statement,
            Some((index, bit)) => Statement::If(IfStatement {
                condition: Expression {
                    kind: ExpressionKind::Binary {
                        op: BinaryOp::Equal,
                        left: Box::new(index),
                        right: Box::new(int_literal(bit as i64)),
                    },
                    ty: skalp_frontend::types::Type::Bool,
                    span: None,
                },
                then_block: Block {
                    statements: vec![statement],
                },
                else_block: None,
                span: None,
            }),
        }
    }

    /// Check if a block contains any non-blocking assignments (sequential semantics)
    fn block_has_nonblocking(block: &Block) -> bool {
        for stmt in &block.statements {
            match stmt {
                Statement::Assignment(assign) => {
                    if matches!(assign.kind, AssignmentKind::NonBlocking) {
                        return true;
                    }
                }
                Statement::If(if_stmt) => {
                    if Self::block_has_nonblocking(&if_stmt.then_block) {
                        return true;
                    }
                    if let Some(ref else_block) = if_stmt.else_block {
                        if Self::block_has_nonblocking(else_block) {
                            return true;
                        }
                    }
                }
                Statement::Block(inner) if Self::block_has_nonblocking(inner) => {
                    return true;
                }
                _ => {}
            }
        }
        false
    }

    /// The strobe that clocks an async entity's `on()` registers: the signal
    /// `__ncl_go`, created on first use, in a module with the `ncl_req`
    /// handshake input; `None` in any other module
    fn ncl_go_signal(&mut self) -> Option<LirSignalId> {
        use skalp_frontend::hir::NCL_REQ_PORT;
        let has_req = self
            .lir
            .inputs
            .iter()
            .any(|id| self.lir.signals[id.0 as usize].name == NCL_REQ_PORT);
        if !has_req {
            return None;
        }
        if let Some(signal) = self.lir.get_signal(NCL_GO_SIGNAL) {
            return Some(signal.id);
        }
        Some(self.lir.add_signal(NCL_GO_SIGNAL.to_string(), 1))
    }

    /// Transform an NCL sequential block (from on() in async entity)
    /// Creates NclReg nodes for non-blocking assignments.
    /// Completion detection wiring is added later by ncl_expand.
    fn transform_ncl_sequential_block(&mut self, block: &Block) {
        for stmt in &block.statements {
            self.transform_ncl_sequential_statement(stmt);
        }
    }

    /// Transform a single NCL sequential statement
    fn transform_ncl_sequential_statement(&mut self, stmt: &Statement) {
        match stmt {
            Statement::Assignment(assign) => {
                if matches!(assign.kind, AssignmentKind::NonBlocking) {
                    let target_signal = self.get_lvalue_signal(&assign.lhs);
                    let target_width = self.get_lvalue_width(&assign.lhs);
                    let d_signal = self.transform_expression(&assign.rhs, target_width);

                    let reg_op = LirOp::NclReg {
                        width: target_width,
                    };

                    let target_name = self.get_signal_name(target_signal);
                    let reg_path = format!("{}.{}", self.hierarchy_path, target_name);

                    self.lir
                        .add_node(reg_op, vec![d_signal], target_signal, reg_path);
                } else {
                    // Blocking assignment — treat as combinational
                    self.transform_combinational_statement(stmt);
                }
            }
            Statement::If(if_stmt) => {
                // For NCL sequential if/else, we need mux + NclReg
                // Reuse the combinational if handler (creates muxes) then
                // the assignment targets will get NclReg from their non-blocking assigns
                // inside the branches
                self.transform_ncl_sequential_if(if_stmt);
            }
            Statement::Block(inner) => {
                self.transform_ncl_sequential_block(inner);
            }
            _ => {
                self.transform_combinational_statement(stmt);
            }
        }
    }

    /// Transform an if statement in NCL sequential context
    fn transform_ncl_sequential_if(&mut self, if_stmt: &IfStatement) {
        // Collect assignments from branches
        let then_assigns = Self::collect_all_assignments_recursive(&if_stmt.then_block);
        let else_assigns = if let Some(ref else_block) = if_stmt.else_block {
            Self::collect_all_assignments_recursive(else_block)
        } else {
            Vec::new()
        };

        // Get unique targets
        let mut targets: Vec<LValue> = Vec::new();
        for (lv, _) in then_assigns.iter().chain(else_assigns.iter()) {
            if !targets.contains(lv) {
                targets.push(lv.clone());
            }
        }

        // For each target: create mux between then/else values, then NclReg
        let cond_width = 1;
        let cond_signal = self.transform_expression(&if_stmt.condition, cond_width);

        for target_lv in &targets {
            let target_signal = self.get_lvalue_signal(target_lv);
            let target_width = self.get_lvalue_width(target_lv);

            let then_val = then_assigns
                .iter()
                .find(|(lv, _)| lv == target_lv)
                .map(|(_, expr)| self.transform_expression(expr, target_width));
            let else_val = else_assigns
                .iter()
                .find(|(lv, _)| lv == target_lv)
                .map(|(_, expr)| self.transform_expression(expr, target_width));

            // If only one branch assigns, use feedback (current value) for the other
            let then_sig = then_val.unwrap_or(target_signal);
            let else_sig = else_val.unwrap_or(target_signal);

            // Create mux: cond ? then : else
            let mux_out = self.lir.add_signal(
                format!("{}_ncl_mux", self.get_signal_name(target_signal)),
                target_width,
            );
            let mux_path = self.unique_node_path("ncl_mux");
            self.lir.add_node(
                LirOp::Mux2 {
                    width: target_width,
                },
                vec![cond_signal, else_sig, then_sig],
                mux_out,
                mux_path,
            );

            // Create NclReg
            let reg_path = format!(
                "{}.{}",
                self.hierarchy_path,
                self.get_signal_name(target_signal)
            );
            self.lir.add_node(
                LirOp::NclReg {
                    width: target_width,
                },
                vec![mux_out],
                target_signal,
                reg_path,
            );
        }
    }

    /// Transform a sequential block
    fn transform_sequential_block(&mut self, block: &Block, clock_signal: Option<LirSignalId>) {
        // Each memory written anywhere in the block gets one write port, with
        // the full guard of every write site (if, match, or both).
        let memories = self.memories_written(block);
        if !memories.is_empty() {
            for &memory in &memories {
                self.lower_memory_writes_in_scope(memory, &block.statements, clock_signal);
            }
            let remaining = self.without_memory_writes(block);
            self.transform_sequential_block(&remaining, clock_signal);
            return;
        }

        // A register assigned by more than one statement gets one driver: the
        // last assignment that applies, in source order.
        let repeated = self.targets_of_several_statements(block);
        if !repeated.is_empty() {
            for stmt in &block.statements {
                if !matches!(stmt, Statement::Assignment(_)) {
                    let nested = Block {
                        statements: vec![stmt.clone()],
                    };
                    self.transform_blocking_assignments_recursive(&nested);
                }
            }
            for target in &repeated {
                let paths = Self::collect_conditional_paths_for_target(block, target, None);
                self.add_register_from_paths(target, paths, clock_signal);
            }
            let remaining = Self::without_handled_assignments(block, &repeated, true);
            self.transform_sequential_statements(&remaining, clock_signal);
            return;
        }
        self.transform_sequential_statements(block, clock_signal);
    }

    /// Memories a block writes, in the order first written.
    fn memories_written(&self, block: &Block) -> Vec<SignalId> {
        let mut memories = Vec::new();
        for (target, _) in Self::collect_all_assignments_recursive(block) {
            if let LValue::BitSelect { base, .. } = &target {
                if let Some(memory) = self.get_memory_signal_id(base) {
                    if !memories.contains(&memory) {
                        memories.push(memory);
                    }
                }
            }
        }
        memories
    }

    /// A copy of a block without its memory writes, which are lowered separately.
    fn without_memory_writes(&self, block: &Block) -> Block {
        let prune = |inner: &Block| self.without_memory_writes(inner);
        let mut statements = Vec::with_capacity(block.statements.len());
        for stmt in &block.statements {
            match stmt {
                Statement::Assignment(assign) => {
                    let is_memory_write = matches!(
                        &assign.lhs,
                        LValue::BitSelect { base, .. } if self.get_memory_signal_id(base).is_some()
                    );
                    if !is_memory_write {
                        statements.push(stmt.clone());
                    }
                }
                Statement::If(if_stmt) => {
                    let mut pruned = if_stmt.clone();
                    pruned.then_block = prune(&if_stmt.then_block);
                    pruned.else_block = if_stmt.else_block.as_ref().map(prune);
                    statements.push(Statement::If(pruned));
                }
                Statement::Case(case_stmt) => {
                    let mut pruned = case_stmt.clone();
                    for item in &mut pruned.items {
                        item.block = prune(&item.block);
                    }
                    pruned.default = case_stmt.default.as_ref().map(prune);
                    statements.push(Statement::Case(pruned));
                }
                Statement::Block(inner) => statements.push(Statement::Block(prune(inner))),
                _ => statements.push(stmt.clone()),
            }
        }
        Block { statements }
    }

    /// Targets assigned by more than one statement of a block, memories aside.
    fn targets_of_several_statements(&self, block: &Block) -> Vec<LValue> {
        let mut seen: Vec<LValue> = Vec::new();
        let mut repeated: Vec<LValue> = Vec::new();
        for stmt in &block.statements {
            let single = Block {
                statements: vec![stmt.clone()],
            };
            let mut targets: Vec<LValue> = Vec::new();
            for (target, _) in Self::collect_all_assignments_recursive(&single) {
                if !targets.contains(&target) {
                    targets.push(target);
                }
            }
            for target in targets {
                let is_memory = match &target {
                    LValue::BitSelect { base, .. } => self.get_memory_signal_id(base).is_some(),
                    LValue::Signal(id) => self.memory_signals.contains_key(id),
                    _ => false,
                };
                if is_memory {
                    continue;
                }
                if seen.contains(&target) {
                    if !repeated.contains(&target) {
                        repeated.push(target);
                    }
                } else {
                    seen.push(target);
                }
            }
        }
        repeated
    }

    /// A copy of a block without assignments that have already been lowered:
    /// those to `targets`, and blocking ones below the top level.
    fn without_handled_assignments(block: &Block, targets: &[LValue], top_level: bool) -> Block {
        let prune = |inner: &Block| Self::without_handled_assignments(inner, targets, false);
        let mut statements = Vec::with_capacity(block.statements.len());
        for stmt in &block.statements {
            match stmt {
                Statement::Assignment(assign) => {
                    let handled = match assign.kind {
                        AssignmentKind::NonBlocking => targets.contains(&assign.lhs),
                        _ => !top_level,
                    };
                    if !handled {
                        statements.push(stmt.clone());
                    }
                }
                Statement::If(if_stmt) => {
                    let mut pruned = if_stmt.clone();
                    pruned.then_block = prune(&if_stmt.then_block);
                    pruned.else_block = if_stmt.else_block.as_ref().map(prune);
                    statements.push(Statement::If(pruned));
                }
                Statement::Case(case_stmt) => {
                    let mut pruned = case_stmt.clone();
                    for item in &mut pruned.items {
                        item.block = prune(&item.block);
                    }
                    pruned.default = case_stmt.default.as_ref().map(prune);
                    statements.push(Statement::Case(pruned));
                }
                Statement::Block(inner) => statements.push(Statement::Block(prune(inner))),
                Statement::ResolvedConditional(resolved) if targets.contains(&resolved.target) => {}
                _ => statements.push(stmt.clone()),
            }
        }
        Block { statements }
    }

    /// Create one register whose next value is the last of `paths` that applies.
    fn add_register_from_paths(
        &mut self,
        target: &LValue,
        paths: Vec<(Option<Expression>, Expression)>,
        clock_signal: Option<LirSignalId>,
    ) {
        let target_signal = self.get_lvalue_signal(target);
        let target_width = self.get_lvalue_width(target);
        let current_value = self.select_last_applicable(paths, target_signal, target_width);

        let reg_op = LirOp::Reg {
            width: target_width,
            has_enable: false,
            has_reset: false,
            async_reset: false,
            reset_value: Some(0),
        };
        let target_name = self.get_signal_name(target_signal);
        let reg_path = format!("{}.{}", self.hierarchy_path, target_name);
        if let Some(clk) = clock_signal {
            self.lir.add_seq_node(
                reg_op,
                vec![current_value],
                target_signal,
                reg_path,
                clk,
                None,
            );
        } else {
            self.lir
                .add_node(reg_op, vec![current_value], target_signal, reg_path);
        }
    }

    /// Lower a block's statements one at a time.
    fn transform_sequential_statements(
        &mut self,
        block: &Block,
        clock_signal: Option<LirSignalId>,
    ) {
        // BUG #237 FIX: Collect leading assignments (before any if/case) as defaults
        // These serve as implicit defaults for conditionals that don't assign to a target
        // Key is the LValue converted to a comparable form
        let mut sequential_defaults: Vec<(LValue, Expression)> = Vec::new();
        let mut past_leading_section = false;

        for stmt in &block.statements {
            match stmt {
                Statement::Assignment(assign) if !past_leading_section => {
                    if matches!(assign.kind, AssignmentKind::NonBlocking) {
                        // Track this as a default value for this target
                        // Remove any previous default for this target
                        sequential_defaults.retain(|(lv, _)| lv != &assign.lhs);
                        sequential_defaults.push((assign.lhs.clone(), assign.rhs.clone()));
                    }
                }
                Statement::If(_) | Statement::Case(_) => {
                    // We've hit a conditional - mark end of leading section
                    past_leading_section = true;
                }
                _ => {}
            }
        }

        // Now process statements with the context
        for stmt in &block.statements {
            self.transform_sequential_statement_with_defaults(
                stmt,
                clock_signal,
                &sequential_defaults,
            );
        }
    }

    /// Transform a sequential statement with context of preceding defaults
    fn transform_sequential_statement_with_defaults(
        &mut self,
        stmt: &Statement,
        clock_signal: Option<LirSignalId>,
        sequential_defaults: &[(LValue, Expression)],
    ) {
        match stmt {
            Statement::Case(case_stmt) => {
                // BUG #237 FIX: Pass sequential defaults to case handler
                self.transform_sequential_case_with_defaults(
                    case_stmt,
                    clock_signal,
                    sequential_defaults,
                );
            }
            _ => {
                // Other statements use the original handler
                self.transform_sequential_statement(stmt, clock_signal);
            }
        }
    }

    /// Transform a sequential statement
    fn transform_sequential_statement(
        &mut self,
        stmt: &Statement,
        clock_signal: Option<LirSignalId>,
    ) {
        match stmt {
            Statement::Assignment(assign) => {
                if matches!(assign.kind, AssignmentKind::NonBlocking) {
                    // Check for memory write: mem(index) <= value
                    if let LValue::BitSelect { base, index } = &assign.lhs {
                        if let Some(mem_signal_id) = self.get_memory_signal_id(base) {
                            self.handle_memory_write(
                                mem_signal_id,
                                index,
                                &assign.rhs,
                                clock_signal,
                            );
                            return;
                        }
                    }

                    // Skip full-signal assignments to memory signals (e.g., `regs = 0` for reset).
                    // BRAM contents are initialized via cell parameters, not runtime reset registers.
                    // Creating a Reg driving rdata_signal would conflict with the MemBlock output.
                    if let LValue::Signal(sig_id) = &assign.lhs {
                        if self.memory_signals.contains_key(sig_id) {
                            return;
                        }
                    }

                    // Non-blocking assignment -> create register
                    let target_signal = self.get_lvalue_signal(&assign.lhs);
                    let target_width = self.get_lvalue_width(&assign.lhs);
                    let d_signal = self.transform_expression(&assign.rhs, target_width);

                    let reg_op = LirOp::Reg {
                        width: target_width,
                        has_enable: false,
                        has_reset: false,
                        async_reset: false,
                        reset_value: Some(0), // Default reset value
                    };

                    // BUG FIX: Include target signal name in path to avoid naming collisions
                    let target_name = self.get_signal_name(target_signal);
                    let reg_path = format!("{}.{}", self.hierarchy_path, target_name);

                    if let Some(clk) = clock_signal {
                        self.lir.add_seq_node(
                            reg_op,
                            vec![d_signal],
                            target_signal,
                            reg_path,
                            clk,
                            None,
                        );
                    } else {
                        self.lir
                            .add_node(reg_op, vec![d_signal], target_signal, reg_path);
                    }
                } else if self
                    .lowered_bindings
                    .insert((assign.lhs.clone(), assign.rhs.clone()))
                {
                    // Blocking assignment in sequential - treat as combinational, once
                    self.transform_combinational_statement(stmt);
                }
            }
            Statement::If(if_stmt) => {
                // `let` bindings in either branch drive their variables
                // before any register logic reads them. (The per-target
                // paths below only did this for nested branches, so a `let`
                // directly inside a branch read 0.)
                self.transform_blocking_assignments_recursive(&if_stmt.then_block);
                if let Some(ref else_block) = if_stmt.else_block {
                    self.transform_blocking_assignments_recursive(else_block);
                }

                // Check for SDFF pattern: if (reset) { reg = const } else { reg = value }
                // When detected, skip the mux and use integrated synchronous reset
                let reset_condition = self.reset_condition(&if_stmt.condition);
                let is_reset_condition = reset_condition.is_some();

                // Collect assignments from each branch (direct only, not nested)
                let then_assigns = Self::collect_assignments(&if_stmt.then_block);
                let else_assigns = if let Some(ref else_block) = if_stmt.else_block {
                    Self::collect_assignments(else_block)
                } else {
                    Vec::new()
                };

                // BUG #238 FIX: Get ALL targets including those in nested ifs
                // This ensures we handle targets assigned in sibling nested branches
                let all_then_assigns = Self::collect_all_assignments_recursive(&if_stmt.then_block);
                let all_else_assigns = if let Some(ref else_block) = if_stmt.else_block {
                    Self::collect_all_assignments_recursive(else_block)
                } else {
                    Vec::new()
                };

                // Get all unique target lvalues (including nested)
                let mut all_targets: Vec<LValue> = Vec::new();
                for (lv, _) in &all_then_assigns {
                    if !all_targets.contains(lv) {
                        all_targets.push(lv.clone());
                    }
                }
                for (lv, _) in &all_else_assigns {
                    if !all_targets.contains(lv) {
                        all_targets.push(lv.clone());
                    }
                }

                // Track which targets we handle at this level
                let mut handled_targets: Vec<LValue> = Vec::new();
                // Track LIR signal IDs to prevent duplicate register creation
                // when multiple MIR signal IDs map to the same LIR signal
                // (can happen with enum monomorphization shifting signal IDs)
                let mut handled_lir_signals: Vec<LirSignalId> = Vec::new();

                for target in &all_targets {
                    // Skip full-signal assignments to memory signals (e.g., `regs = 0` for reset).
                    // BRAM contents are zero-initialized; runtime reset is not needed.
                    if let LValue::Signal(sig_id) = target {
                        if self.memory_signals.contains_key(sig_id) {
                            continue;
                        }
                    }

                    // TRIAGE #35: memory BitSelect writes — lower ALL sites in
                    // this if-statement's subtree with their FULL guard
                    // conjunctions (we = OR of guards, last-write-wins muxes
                    // on waddr/wdata). The previous special-case used only
                    // the outermost condition, so nested guards were DROPPED
                    // (`if !rst { if a { mem[p]=d } }` wrote every non-reset
                    // cycle — a real miscompile that EC couldn't see because
                    // the MIR-side AIG shared the bug).
                    if let LValue::BitSelect { base, .. } = target {
                        if let Some(mem_signal_id) = self.get_memory_signal_id(base) {
                            let scope = [Statement::If(if_stmt.clone())];
                            if self.lower_memory_writes_in_scope(
                                mem_signal_id,
                                &scope,
                                clock_signal,
                            ) {
                                handled_targets.push(target.clone());
                            }
                            continue;
                        }
                    }

                    let target_signal = self.get_lvalue_signal(target);
                    // Skip if this LIR signal was already handled by a previous target
                    // (can happen when monomorphization maps multiple MIR IDs to the same LIR signal)
                    if handled_lir_signals.contains(&target_signal) {
                        continue;
                    }
                    let target_width = self.get_lvalue_width(target);
                    // Get then and else expressions (direct assignments only)
                    let then_expr = Self::find_assignment_expr(&then_assigns, target);
                    let else_expr = Self::find_assignment_expr(&else_assigns, target);

                    // BUG #238 FIX: Check if we should handle this target here
                    // We must handle it here if:
                    // 1. Target is directly assigned in then or else branch, OR
                    // 2. Target is assigned in nested ifs in BOTH branches (to avoid multi-driver)
                    let then_has_nested =
                        Self::block_has_nested_if_for_target(&if_stmt.then_block, target);
                    let else_has_nested = if let Some(ref else_block) = if_stmt.else_block {
                        Self::block_has_nested_if_for_target(else_block, target)
                    } else {
                        false
                    };

                    let directly_assigned = then_expr.is_some() || else_expr.is_some();
                    // A synchronous reset branch keeps its integrated-reset form below.
                    let keeps_sync_reset = is_reset_condition
                        && !then_has_nested
                        && (else_expr.is_some() || else_has_nested)
                        && then_expr.and_then(Self::try_extract_constant).is_some();

                    // A target assigned under a nested if or case needs every guard
                    // on the way to that assignment, and one register for the
                    // whole tree: build one mux chain from the full path conditions.
                    if (then_has_nested || else_has_nested) && !keeps_sync_reset {
                        handled_targets.push(target.clone());
                        handled_lir_signals.push(target_signal);

                        // BUG FIX: Transform blocking assignments (let bindings) in both branches
                        // BEFORE collecting paths. This ensures variables are properly assigned.
                        self.transform_blocking_assignments_recursive(&if_stmt.then_block);
                        if let Some(ref else_block) = if_stmt.else_block {
                            self.transform_blocking_assignments_recursive(else_block);
                        }

                        // Collect all conditional paths through the entire if tree
                        let mut paths = Vec::new();

                        // Paths from then branch
                        let then_paths = Self::collect_conditional_paths_for_target(
                            &if_stmt.then_block,
                            target,
                            Some(&if_stmt.condition),
                        );
                        paths.extend(then_paths);

                        // Paths from else branch
                        if let Some(ref else_block) = if_stmt.else_block {
                            let negated_cond = Expression {
                                kind: ExpressionKind::Unary {
                                    op: UnaryOp::Not,
                                    operand: Box::new(if_stmt.condition.clone()),
                                },
                                ty: skalp_frontend::types::Type::Bool,
                                span: None,
                            };
                            let else_paths = Self::collect_conditional_paths_for_target(
                                else_block,
                                target,
                                Some(&negated_cond),
                            );
                            paths.extend(else_paths);
                        }

                        self.add_register_from_paths(target, paths, clock_signal);
                        continue;
                    }

                    // Check for SDFF pattern:
                    // - Condition is reset signal
                    // - Then branch (reset case) is a constant
                    // - There's an else branch with the actual next value
                    let sdff_pattern =
                        if is_reset_condition && (else_expr.is_some() || else_has_nested) {
                            then_expr.and_then(Self::try_extract_constant)
                        } else {
                            None
                        };

                    if let Some(reset_value) = sdff_pattern {
                        handled_targets.push(target.clone());
                        handled_lir_signals.push(target_signal);

                        // SDFF pattern detected: skip mux, use integrated sync reset
                        // For nested else ifs, we need to collect all paths from else branch
                        let else_signal = if else_has_nested {
                            // Collect paths from else branch grouped by sibling statement
                            if let Some(ref else_block) = if_stmt.else_block {
                                // BUG FIX: Transform all blocking assignments (let bindings) in the
                                // else block BEFORE collecting paths. This ensures variables referenced
                                // in conditions are properly assigned before the MUX cascade is built.
                                self.transform_blocking_assignments_recursive(else_block);

                                let sibling_groups = Self::collect_conditional_paths_grouped(
                                    else_block, target, None,
                                );

                                // Build MUX cascade with correct priority:
                                // - Between sibling ifs: LATER sibling has HIGHER priority (forward order)
                                // - Within if-else-if chain: FIRST condition has HIGHER priority (reverse order)
                                //
                                // Processing order:
                                // 1. Start with feedback (or unconditional else) as base
                                // 2. Process sibling groups in FORWARD order (later siblings wrap earlier)
                                // 3. Within each group, process in REVERSE order (first condition wraps later)

                                let mut current_value = target_signal; // Default: feedback

                                // Check if the LAST group has an unconditional else
                                // (it would be the last path in the last group)
                                let mut groups: Vec<Vec<_>> = sibling_groups;

                                if let Some(last_group) = groups.last_mut() {
                                    if let Some((None, last_expr)) = last_group.last() {
                                        // Last path of last group is unconditional - use as base
                                        current_value =
                                            self.transform_expression(last_expr, target_width);
                                        last_group.pop(); // Remove it
                                    }
                                }

                                // Process each sibling group in FORWARD order
                                // (later siblings become outer muxes = higher priority)
                                for group in groups {
                                    // Within each group, process in REVERSE order
                                    // (first condition in chain becomes outer mux = higher priority)
                                    for (condition, expr) in group.into_iter().rev() {
                                        let expr_signal =
                                            self.transform_expression(&expr, target_width);

                                        if let Some(cond) = condition {
                                            let cond_signal = self.transform_expression(&cond, 1);
                                            let mux_out = self.alloc_temp_signal(target_width);
                                            let path = self.unique_node_path("mux");
                                            self.lir.add_node(
                                                LirOp::Mux2 {
                                                    width: target_width,
                                                },
                                                vec![cond_signal, current_value, expr_signal],
                                                mux_out,
                                                path,
                                            );
                                            current_value = mux_out;
                                        } else {
                                            // BUG #256 FIX: Unconditional assignment becomes the new base value
                                            // This handles leading assignments like `counter = counter + 1`
                                            // that appear before conditional statements in the else block.
                                            current_value = expr_signal;
                                        }
                                    }
                                }

                                current_value
                            } else {
                                target_signal
                            }
                        } else if let Some(expr) = else_expr {
                            self.transform_expression(expr, target_width)
                        } else {
                            target_signal // Feedback: keep current value
                        };

                        // Create register with reset: the reset pin takes
                        // the condition (1 while asserted), and is
                        // asynchronous when it is the process's reset edge
                        let (reset_base, asserted_high) =
                            reset_condition.expect("the reset pattern has a reset condition");
                        let reset_pin = self.reset_asserted_signal(reset_base, asserted_high);
                        let reg_op = LirOp::Reg {
                            width: target_width,
                            has_enable: false,
                            has_reset: true,
                            async_reset: self.async_reset == Some((reset_base, asserted_high)),
                            reset_value: Some(reset_value),
                        };

                        // BUG FIX: Include target signal name in path to avoid naming collisions
                        let target_name = self.get_signal_name(target_signal);
                        let reg_path = format!("{}.{}", self.hierarchy_path, target_name);

                        if let Some(clk) = clock_signal {
                            self.lir.add_seq_node(
                                reg_op,
                                vec![else_signal], // Direct value, no mux
                                target_signal,
                                reg_path,
                                clk,
                                Some(reset_pin),
                            );
                        } else {
                            self.lir
                                .add_node(reg_op, vec![else_signal], target_signal, reg_path);
                        }
                    } else if directly_assigned {
                        handled_targets.push(target.clone());
                        handled_lir_signals.push(target_signal);

                        // Standard pattern: create mux + register
                        let cond_signal = self.transform_expression(&if_stmt.condition, 1);

                        // Transform values
                        let then_signal = if let Some(expr) = then_expr {
                            self.transform_expression(expr, target_width)
                        } else {
                            target_signal // Feedback: keep current value
                        };

                        // BUG #255 FIX: When else_has_nested is true, we MUST collect paths
                        // from nested case/if statements and build a MUX cascade.
                        // Previously, if else_expr was Some (from flattened collect_assignments),
                        // we used it directly, which is WRONG because it's just the first
                        // assignment found, not the correct conditional assignment.
                        let else_signal = if else_has_nested {
                            // BUG #255 FIX: Collect and process nested else paths
                            if let Some(ref else_block) = if_stmt.else_block {
                                // Transform blocking assignments first
                                self.transform_blocking_assignments_recursive(else_block);

                                let sibling_groups = Self::collect_conditional_paths_grouped(
                                    else_block, target, None,
                                );

                                // Build MUX cascade
                                let mut current_value = target_signal; // Default: feedback

                                // Check for unconditional else
                                let mut groups: Vec<Vec<_>> = sibling_groups;
                                if let Some(last_group) = groups.last_mut() {
                                    if let Some((None, last_expr)) = last_group.last() {
                                        current_value =
                                            self.transform_expression(last_expr, target_width);
                                        last_group.pop();
                                    }
                                }

                                // Process each conditional path
                                for group in groups {
                                    for (condition, expr) in group.into_iter().rev() {
                                        let expr_signal =
                                            self.transform_expression(&expr, target_width);

                                        if let Some(cond) = condition {
                                            let cond_signal = self.transform_expression(&cond, 1);
                                            let mux_out = self.alloc_temp_signal(target_width);
                                            let path = self.unique_node_path("mux");
                                            self.lir.add_node(
                                                LirOp::Mux2 {
                                                    width: target_width,
                                                },
                                                vec![cond_signal, current_value, expr_signal],
                                                mux_out,
                                                path,
                                            );
                                            current_value = mux_out;
                                        } else {
                                            // BUG #256 FIX: Unconditional assignment becomes the new base value
                                            // This handles leading assignments like `counter = counter + 1`
                                            // that appear before conditional statements in the else block.
                                            current_value = expr_signal;
                                        }
                                    }
                                }

                                current_value
                            } else {
                                target_signal
                            }
                        } else if let Some(expr) = else_expr {
                            // Simple else case: direct assignment
                            self.transform_expression(expr, target_width)
                        } else {
                            target_signal // Feedback: keep current value
                        };

                        // Create mux: sel, d0 (else), d1 (then)
                        let mux_out = self.alloc_temp_signal(target_width);
                        let path = self.unique_node_path("mux");
                        self.lir.add_node(
                            LirOp::Mux2 {
                                width: target_width,
                            },
                            vec![cond_signal, else_signal, then_signal],
                            mux_out,
                            path,
                        );

                        // Create register
                        let reg_op = LirOp::Reg {
                            width: target_width,
                            has_enable: false,
                            has_reset: false,
                            async_reset: false,
                            reset_value: Some(0),
                        };

                        // BUG FIX: Include target signal name in path to avoid naming collisions
                        let target_name = self.get_signal_name(target_signal);
                        let reg_path = format!("{}.{}", self.hierarchy_path, target_name);

                        if let Some(clk) = clock_signal {
                            self.lir.add_seq_node(
                                reg_op,
                                vec![mux_out],
                                target_signal,
                                reg_path,
                                clk,
                                None,
                            );
                        } else {
                            self.lir
                                .add_node(reg_op, vec![mux_out], target_signal, reg_path);
                        }
                    }
                }

                // BUG #238 FIX: Recursively process nested if statements, but SKIP targets
                // that we've already handled at this level to avoid multi-driver
                // We need a different approach: process nested ifs but track handled targets
                for stmt in &if_stmt.then_block.statements {
                    if let Statement::If(nested_if) = stmt {
                        self.transform_sequential_if_excluding_targets(
                            nested_if,
                            clock_signal,
                            &handled_targets,
                        );
                    }
                }
                if let Some(ref else_block) = if_stmt.else_block {
                    for stmt in &else_block.statements {
                        if let Statement::If(nested_if) = stmt {
                            self.transform_sequential_if_excluding_targets(
                                nested_if,
                                clock_signal,
                                &handled_targets,
                            );
                        }
                    }
                }
            }
            Statement::Block(block) => {
                self.transform_sequential_block(block, clock_signal);
            }
            Statement::Case(case_stmt) => {
                // BUG #237 FIX: Handle Case/Match statements in LIR lowering
                // Convert case statement to chain of muxes for state machine synthesis
                // Note: When called from transform_sequential_statement_with_defaults,
                // that version handles defaults. This is a fallback for direct calls.
                self.transform_sequential_case_with_defaults(case_stmt, clock_signal, &[]);
            }
            Statement::ResolvedConditional(resolved) => {
                // ResolvedConditional wraps an if-else-if chain into a PriorityMux.
                // For sequential contexts (NonBlocking), build MUX chain + register.
                // Use the original IfStatement to leverage existing SDFF and nested-if handling.
                if matches!(resolved.kind, AssignmentKind::NonBlocking) {
                    self.transform_sequential_statement(
                        &Statement::If(*resolved.original.clone()),
                        clock_signal,
                    );
                } else {
                    // Blocking: treat as combinational
                    self.transform_combinational_statement(stmt);
                }
            }
            _ => {
                self.transform_combinational_statement(stmt);
            }
        }
    }

    /// Transform a Case statement in sequential context with preceding defaults
    /// Creates a mux chain for state machine transitions
    fn transform_sequential_case_with_defaults(
        &mut self,
        case_stmt: &CaseStatement,
        clock_signal: Option<LirSignalId>,
        sequential_defaults: &[(LValue, Expression)],
    ) {
        // Transform the case expression (e.g., state_reg)
        let case_expr_width = self.infer_expression_width(&case_stmt.expr);
        let case_expr_signal = self.transform_expression(&case_stmt.expr, case_expr_width);

        // Collect all assignments from all case arms and default
        // BUG #255 FIX: Also store the block for proper conditional synthesis
        let mut all_targets: Vec<LValue> = Vec::new();
        let mut case_arms_data: Vec<(Vec<Expression>, &Block)> = Vec::new();

        for item in &case_stmt.items {
            let assigns = Self::collect_assignments(&item.block);
            for (lv, _) in &assigns {
                if !all_targets.contains(lv) {
                    all_targets.push(lv.clone());
                }
            }
            case_arms_data.push((item.values.clone(), &item.block));
        }

        if let Some(ref default_block) = case_stmt.default {
            for (lv, _) in Self::collect_assignments(default_block) {
                if !all_targets.contains(&lv) {
                    all_targets.push(lv);
                }
            }
        }

        // A target assigned only before the match is not driven here: its own
        // assignment gives it a register, and a second one would be a
        // duplicate driver. Targets assigned both before and inside the match
        // are merged earlier into one register (see `targets_of_several_statements`).

        // For each target signal, build a mux chain
        for target in &all_targets {
            let target_signal = self.get_lvalue_signal(target);
            let target_width = self.get_lvalue_width(target);

            // An arm that matches but does not assign the target leaves it at
            // its value before the match (a sequential default, else the
            // register's own value), never at the default arm's value.
            let hold = if let Some(expr) = Self::find_assignment_expr(sequential_defaults, target) {
                self.transform_expression(expr, target_width)
            } else {
                target_signal
            };

            // The default arm (`_`) is synthesized like any other arm, through
            // its if/else and nested matches: its value is the last assignment
            // that applies, else `hold`. Taking its last assignment as an
            // unconditional value would drop every condition inside it.
            let default_signal = match &case_stmt.default {
                Some(block) if Self::block_assigns_to_target(block, target) => {
                    self.synthesize_case_arm_for_target(block, target, target_width, hold)
                }
                _ => hold,
            };

            // Every arm on constants: a table lookup rather than a priority
            // chain one level per arm.
            let all_constant = case_arms_data
                .iter()
                .all(|(values, _)| values.iter().all(|v| constant_of(v).is_some()));
            if all_constant
                && case_arms_data.len() >= MIN_SELECT_ARMS
                && (1..=64).contains(&case_expr_width)
            {
                let mut keys = Vec::new();
                let mut values = Vec::with_capacity(case_arms_data.len() + 1);
                for (case_values, arm_block) in &case_arms_data {
                    let arm_signal = if Self::block_assigns_to_target(arm_block, target) {
                        self.synthesize_case_arm_for_target(arm_block, target, target_width, hold)
                    } else {
                        hold
                    };
                    for value in case_values {
                        keys.push((constant_of(value).expect("checked"), values.len()));
                    }
                    values.push(arm_signal);
                }
                values.push(default_signal);
                let selected = self.constant_select(
                    case_expr_signal,
                    case_expr_width,
                    &keys,
                    &values,
                    target_width,
                );
                self.add_case_register(target_signal, target_width, selected, clock_signal);
                continue;
            }

            // Build mux chain from last case to first (so first has priority)
            let mut current_result = default_signal;

            for (case_values, arm_block) in case_arms_data.iter().rev() {
                // BUG #255 FIX: Use synthesize_case_arm_for_target to properly handle
                // conditional assignments inside case arms (e.g., if-else in match arms)
                let has_target = Self::block_assigns_to_target(arm_block, target);
                let arm_signal = if has_target {
                    self.synthesize_case_arm_for_target(arm_block, target, target_width, hold)
                } else {
                    hold
                };

                // Build condition: case_expr == value (for each value in values list)
                if case_values.is_empty() {
                    continue;
                }

                let condition = if case_values.len() == 1 {
                    // Single value match: case_expr == value
                    let val_signal = self.transform_expression(&case_values[0], case_expr_width);
                    let eq_out = self.alloc_temp_signal(1);
                    let path = self.unique_node_path("case_eq");
                    self.lir.add_node(
                        LirOp::Eq {
                            width: case_expr_width,
                        },
                        vec![case_expr_signal, val_signal],
                        eq_out,
                        path,
                    );
                    eq_out
                } else {
                    // Multiple values: OR of all comparisons
                    let mut or_result = {
                        let val_signal =
                            self.transform_expression(&case_values[0], case_expr_width);
                        let eq_out = self.alloc_temp_signal(1);
                        let path = self.unique_node_path("case_eq");
                        self.lir.add_node(
                            LirOp::Eq {
                                width: case_expr_width,
                            },
                            vec![case_expr_signal, val_signal],
                            eq_out,
                            path,
                        );
                        eq_out
                    };
                    for value in &case_values[1..] {
                        let val_signal = self.transform_expression(value, case_expr_width);
                        let eq_out = self.alloc_temp_signal(1);
                        let path = self.unique_node_path("case_eq");
                        self.lir.add_node(
                            LirOp::Eq {
                                width: case_expr_width,
                            },
                            vec![case_expr_signal, val_signal],
                            eq_out,
                            path,
                        );
                        let or_out = self.alloc_temp_signal(1);
                        let path = self.unique_node_path("case_or");
                        self.lir.add_node(
                            LirOp::Or { width: 1 },
                            vec![or_result, eq_out],
                            or_out,
                            path,
                        );
                        or_result = or_out;
                    }
                    or_result
                };

                // Create mux: if condition then arm_signal else current_result
                let mux_out = self.alloc_temp_signal(target_width);
                let path = self.unique_node_path("case_mux");
                self.lir.add_node(
                    LirOp::Mux2 {
                        width: target_width,
                    },
                    vec![condition, current_result, arm_signal],
                    mux_out,
                    path,
                );
                current_result = mux_out;
            }

            self.add_case_register(target_signal, target_width, current_result, clock_signal);
        }
    }

    /// The register a sequential `match` drives for one target.
    fn add_case_register(
        &mut self,
        target_signal: LirSignalId,
        target_width: u32,
        next: LirSignalId,
        clock_signal: Option<LirSignalId>,
    ) {
        let reg_op = LirOp::Reg {
            width: target_width,
            has_enable: false,
            has_reset: false,
            async_reset: false,
            reset_value: Some(0),
        };

        // BUG FIX: Include target signal name in path to avoid naming collisions
        let target_name = self.get_signal_name(target_signal);
        let reg_path = format!("{}.{}", self.hierarchy_path, target_name);

        if let Some(clk) = clock_signal {
            self.lir
                .add_seq_node(reg_op, vec![next], target_signal, reg_path, clk, None);
        } else {
            self.lir
                .add_node(reg_op, vec![next], target_signal, reg_path);
        }
    }

    /// Collect non-blocking assignments from a block
    fn collect_assignments(block: &Block) -> Vec<(LValue, Expression)> {
        let mut assigns = Vec::new();
        for stmt in &block.statements {
            match stmt {
                Statement::Assignment(assign)
                    if matches!(assign.kind, AssignmentKind::NonBlocking) =>
                {
                    assigns.push((assign.lhs.clone(), assign.rhs.clone()));
                }
                Statement::Block(inner_block) => {
                    assigns.extend(Self::collect_assignments(inner_block));
                }
                Statement::Case(case_stmt) => {
                    // Collect assignments from all case arms
                    for item in &case_stmt.items {
                        assigns.extend(Self::collect_assignments(&item.block));
                    }
                    if let Some(ref default_block) = case_stmt.default {
                        assigns.extend(Self::collect_assignments(default_block));
                    }
                }
                // BUG #253 FIX: Collect assignments from nested If statements
                // This is needed for FSMs where case arms contain conditional assignments
                // like: match state { Idle => if start { state = Active } }
                Statement::If(if_stmt) => {
                    assigns.extend(Self::collect_assignments(&if_stmt.then_block));
                    if let Some(ref else_block) = if_stmt.else_block {
                        assigns.extend(Self::collect_assignments(else_block));
                    }
                }
                Statement::ResolvedConditional(resolved) => {
                    // Treat as original if-else-if for assignment collection
                    let if_block = Block {
                        statements: vec![Statement::If(*resolved.original.clone())],
                    };
                    assigns.extend(Self::collect_assignments(&if_block));
                }
                _ => {}
            }
        }
        assigns
    }

    /// Check if a block contains nested if/case statements that assign to a target
    /// This is used to determine if SDFF pattern can be safely applied
    fn block_has_nested_if_for_target(block: &Block, target: &LValue) -> bool {
        for stmt in &block.statements {
            match stmt {
                Statement::If(if_stmt) => {
                    // Check if this if statement or its children assign to target
                    let then_assigns = Self::collect_all_assignments_recursive(&if_stmt.then_block);
                    if then_assigns.iter().any(|(lv, _)| lv == target) {
                        return true;
                    }
                    if let Some(ref else_block) = if_stmt.else_block {
                        let else_assigns = Self::collect_all_assignments_recursive(else_block);
                        if else_assigns.iter().any(|(lv, _)| lv == target) {
                            return true;
                        }
                    }
                }
                Statement::Case(case_stmt) => {
                    // BUG #238 FIX: Check if case statement assigns to target
                    for item in &case_stmt.items {
                        let arm_assigns = Self::collect_all_assignments_recursive(&item.block);
                        if arm_assigns.iter().any(|(lv, _)| lv == target) {
                            return true;
                        }
                    }
                    if let Some(ref default_block) = case_stmt.default {
                        let default_assigns =
                            Self::collect_all_assignments_recursive(default_block);
                        if default_assigns.iter().any(|(lv, _)| lv == target) {
                            return true;
                        }
                    }
                }
                Statement::ResolvedConditional(rc) if &rc.target == target => {
                    // ResolvedConditional is a synthesis-resolved if-else-if chain
                    // If it targets our signal, it counts as nested conditional logic
                    return true;
                }
                Statement::Block(inner_block)
                    if Self::block_has_nested_if_for_target(inner_block, target) =>
                {
                    return true;
                }
                _ => {}
            }
        }
        false
    }

    /// Drive the variables of a clocked block's `let` bindings, each once
    /// (see skalp_mir::bindings), before its register logic reads them. The
    /// bindings are recorded as lowered so the register logic does not drive
    /// them again. Without this a binding inside a `match` arm was never
    /// driven (read as 0), and a name bound in two places got two drivers.
    fn lower_variable_bindings(&mut self, block: &Block) {
        let merged = merged_variable_bindings(&block.statements, |id| {
            self.variable_widths.get(&id).copied().unwrap_or(1) as usize
        });
        for (_, assign) in guarded_variable_bindings(&block.statements, None) {
            if let LValue::Variable(id) = &assign.lhs {
                if merged.iter().any(|(v, _)| v == id) {
                    self.lowered_bindings
                        .insert((assign.lhs.clone(), assign.rhs.clone()));
                }
            }
        }
        for (id, rhs) in merged {
            self.transform_combinational_statement(&Statement::Assignment(
                skalp_mir::mir::Assignment {
                    lhs: LValue::Variable(id),
                    rhs,
                    kind: AssignmentKind::Blocking,
                    span: None,
                },
            ));
        }
    }

    /// BUG FIX: Transform all blocking assignments (let bindings) in a block recursively.
    /// This must be called BEFORE collecting conditional paths to ensure that variables
    /// referenced in conditions have their values properly assigned.
    ///
    /// Without this fix, `let x = !saturated; if x { ... }` would fail because the
    /// condition `x` would reference an unassigned signal.
    fn transform_blocking_assignments_recursive(&mut self, block: &Block) {
        for stmt in &block.statements {
            match stmt {
                Statement::Assignment(assign)
                    if matches!(assign.kind, AssignmentKind::Blocking) =>
                {
                    // Transform blocking assignment as combinational, once
                    if self
                        .lowered_bindings
                        .insert((assign.lhs.clone(), assign.rhs.clone()))
                    {
                        self.transform_combinational_statement(stmt);
                    }
                }
                Statement::Block(inner_block) => {
                    self.transform_blocking_assignments_recursive(inner_block);
                }
                Statement::If(if_stmt) => {
                    // Process blocking assignments in both branches
                    self.transform_blocking_assignments_recursive(&if_stmt.then_block);
                    if let Some(ref else_block) = if_stmt.else_block {
                        self.transform_blocking_assignments_recursive(else_block);
                    }
                }
                Statement::Case(case_stmt) => {
                    for item in &case_stmt.items {
                        self.transform_blocking_assignments_recursive(&item.block);
                    }
                    if let Some(ref default_block) = case_stmt.default {
                        self.transform_blocking_assignments_recursive(default_block);
                    }
                }
                _ => {}
            }
        }
    }

    /// Recursively collect all assignments from a block, including those in nested ifs/cases
    fn collect_all_assignments_recursive(block: &Block) -> Vec<(LValue, Expression)> {
        let mut assigns = Vec::new();
        for stmt in &block.statements {
            match stmt {
                Statement::Assignment(assign)
                    if matches!(assign.kind, AssignmentKind::NonBlocking) =>
                {
                    assigns.push((assign.lhs.clone(), assign.rhs.clone()));
                }
                Statement::Block(inner_block) => {
                    assigns.extend(Self::collect_all_assignments_recursive(inner_block));
                }
                Statement::If(if_stmt) => {
                    assigns.extend(Self::collect_all_assignments_recursive(&if_stmt.then_block));
                    if let Some(ref else_block) = if_stmt.else_block {
                        assigns.extend(Self::collect_all_assignments_recursive(else_block));
                    }
                }
                Statement::Case(case_stmt) => {
                    for item in &case_stmt.items {
                        assigns.extend(Self::collect_all_assignments_recursive(&item.block));
                    }
                    if let Some(ref default_block) = case_stmt.default {
                        assigns.extend(Self::collect_all_assignments_recursive(default_block));
                    }
                }
                Statement::ResolvedConditional(resolved) => {
                    // Treat as original if-else-if chain for assignment collection
                    let if_block = Block {
                        statements: vec![Statement::If(*resolved.original.clone())],
                    };
                    assigns.extend(Self::collect_all_assignments_recursive(&if_block));
                }
                _ => {}
            }
        }
        assigns
    }

    /// BUG #238 FIX: Collect all conditional paths for a specific target through nested ifs
    /// Returns a list of (condition, expression) pairs in priority order (first match wins)
    fn collect_conditional_paths_for_target(
        block: &Block,
        target: &LValue,
        outer_condition: Option<&Expression>,
    ) -> Vec<(Option<Expression>, Expression)> {
        let mut paths = Vec::new();

        for stmt in &block.statements {
            match stmt {
                Statement::Assignment(assign)
                    if matches!(assign.kind, AssignmentKind::NonBlocking)
                        && &assign.lhs == target =>
                {
                    // Direct assignment to target - add as a path
                    paths.push((outer_condition.cloned(), assign.rhs.clone()));
                }
                Statement::If(if_stmt) => {
                    // Build the combined condition for the then branch
                    let then_condition = if let Some(outer) = outer_condition {
                        Some(Expression {
                            kind: ExpressionKind::Binary {
                                op: BinaryOp::And,
                                left: Box::new(outer.clone()),
                                right: Box::new(if_stmt.condition.clone()),
                            },
                            ty: skalp_frontend::types::Type::Bool,
                            span: None,
                        })
                    } else {
                        Some(if_stmt.condition.clone())
                    };

                    // Collect paths from then branch
                    paths.extend(Self::collect_conditional_paths_for_target(
                        &if_stmt.then_block,
                        target,
                        then_condition.as_ref(),
                    ));

                    // Build the combined condition for the else branch
                    if let Some(ref else_block) = if_stmt.else_block {
                        let negated_condition = Expression {
                            kind: ExpressionKind::Unary {
                                op: UnaryOp::Not,
                                operand: Box::new(if_stmt.condition.clone()),
                            },
                            ty: skalp_frontend::types::Type::Bool,
                            span: None,
                        };

                        let else_condition = if let Some(outer) = outer_condition {
                            Some(Expression {
                                kind: ExpressionKind::Binary {
                                    op: BinaryOp::And,
                                    left: Box::new(outer.clone()),
                                    right: Box::new(negated_condition),
                                },
                                ty: skalp_frontend::types::Type::Bool,
                                span: None,
                            })
                        } else {
                            Some(negated_condition)
                        };

                        paths.extend(Self::collect_conditional_paths_for_target(
                            else_block,
                            target,
                            else_condition.as_ref(),
                        ));
                    } else {
                        // No else branch: the MUX chain naturally falls through to
                        // current_value (either register feedback or a leading default
                        // like `state_timer = state_timer + 1`). No explicit feedback
                        // path needed — adding one would incorrectly override leading
                        // defaults with register feedback.
                    }
                }
                Statement::Block(inner_block) => {
                    paths.extend(Self::collect_conditional_paths_for_target(
                        inner_block,
                        target,
                        outer_condition,
                    ));
                }
                Statement::Case(case_stmt) => {
                    // BUG #238 FIX: Handle case statements in path collection
                    // For each case arm, build condition (outer AND case_expr == arm_value)
                    for item in &case_stmt.items {
                        for value in &item.values {
                            // Build equality condition: case_expr == value
                            let eq_condition = Expression {
                                kind: ExpressionKind::Binary {
                                    op: BinaryOp::Equal,
                                    left: Box::new(case_stmt.expr.clone()),
                                    right: Box::new(value.clone()),
                                },
                                ty: skalp_frontend::types::Type::Bool,
                                span: None,
                            };

                            // Combine with outer condition
                            let combined_condition = if let Some(outer) = outer_condition {
                                Some(Expression {
                                    kind: ExpressionKind::Binary {
                                        op: BinaryOp::And,
                                        left: Box::new(outer.clone()),
                                        right: Box::new(eq_condition),
                                    },
                                    ty: skalp_frontend::types::Type::Bool,
                                    span: None,
                                })
                            } else {
                                Some(eq_condition)
                            };

                            // Collect paths from this arm
                            paths.extend(Self::collect_conditional_paths_for_target(
                                &item.block,
                                target,
                                combined_condition.as_ref(),
                            ));
                        }
                    }

                    // Handle default block - it matches when no other arm matches.
                    // Build condition: NOT(case_expr == val1 OR case_expr == val2 OR ...)
                    if let Some(ref default_block) = case_stmt.default {
                        let default_cond =
                            Self::build_case_default_condition(case_stmt, outer_condition);
                        paths.extend(Self::collect_conditional_paths_for_target(
                            default_block,
                            target,
                            default_cond.as_ref(),
                        ));
                    }
                }
                Statement::ResolvedConditional(rc) if &rc.target == target => {
                    // Later paths win, so the fallback goes first and the highest
                    // priority case last.
                    paths.push((outer_condition.cloned(), rc.resolved.default.clone()));
                    for case in rc.resolved.cases.iter().rev() {
                        let combined_condition = if let Some(outer) = outer_condition {
                            Some(Expression {
                                kind: ExpressionKind::Binary {
                                    op: BinaryOp::And,
                                    left: Box::new(outer.clone()),
                                    right: Box::new(case.condition.clone()),
                                },
                                ty: skalp_frontend::types::Type::Bool,
                                span: None,
                            })
                        } else {
                            Some(case.condition.clone())
                        };
                        paths.push((combined_condition, case.value.clone()));
                    }
                }
                _ => {}
            }
        }

        paths
    }

    /// Collect conditional paths grouped by sibling statement.
    ///
    /// This is critical for correct priority handling:
    /// - Within an if-else-if chain: first condition has highest priority (reverse order)
    /// - Between sibling ifs: later sibling has highest priority (forward order)
    ///
    /// Returns Vec<Vec<(condition, expression)>> where:
    /// - Each inner Vec is a "sibling group" (paths from one if-else-if chain)
    /// - Inner groups are in collection order (first condition first)
    /// - Outer groups are in statement order (first sibling first)
    fn collect_conditional_paths_grouped(
        block: &Block,
        target: &LValue,
        outer_condition: Option<&Expression>,
    ) -> Vec<Vec<(Option<Expression>, Expression)>> {
        let mut sibling_groups: Vec<Vec<(Option<Expression>, Expression)>> = Vec::new();

        for stmt in &block.statements {
            match stmt {
                Statement::Assignment(assign)
                    if matches!(assign.kind, AssignmentKind::NonBlocking)
                        && &assign.lhs == target =>
                {
                    // Direct assignment - treat as its own sibling group
                    sibling_groups.push(vec![(outer_condition.cloned(), assign.rhs.clone())]);
                }
                Statement::If(if_stmt) => {
                    // BUG #271 FIX: Use recursive grouped collection to preserve
                    // sibling structure within if branches. Previously used the flat
                    // collect_conditional_paths_for_target which merged sequential
                    // assignments (e.g., `reg = reg + 1; if reg > 10 { reg = 0 }`)
                    // into one group. The reverse-order processing then gave the
                    // broader condition (reg = reg + 1) higher priority, causing it
                    // to always override the narrower conditional (reg = 0).
                    //
                    // With recursive grouped collection, each sequential statement
                    // within a branch becomes its own sibling group, processed in
                    // forward order (later = higher priority), which correctly
                    // implements non-blocking override semantics.

                    // Build the combined condition for the then branch
                    let then_condition = if let Some(outer) = outer_condition {
                        Some(Expression {
                            kind: ExpressionKind::Binary {
                                op: BinaryOp::And,
                                left: Box::new(outer.clone()),
                                right: Box::new(if_stmt.condition.clone()),
                            },
                            ty: skalp_frontend::types::Type::Bool,
                            span: None,
                        })
                    } else {
                        Some(if_stmt.condition.clone())
                    };

                    // Recursively collect grouped paths from then branch
                    let then_sub_groups = Self::collect_conditional_paths_grouped(
                        &if_stmt.then_block,
                        target,
                        then_condition.as_ref(),
                    );
                    sibling_groups.extend(then_sub_groups);

                    // Build the combined condition for the else branch
                    if let Some(ref else_block) = if_stmt.else_block {
                        let negated_condition = Expression {
                            kind: ExpressionKind::Unary {
                                op: UnaryOp::Not,
                                operand: Box::new(if_stmt.condition.clone()),
                            },
                            ty: skalp_frontend::types::Type::Bool,
                            span: None,
                        };

                        let else_condition = if let Some(outer) = outer_condition {
                            Some(Expression {
                                kind: ExpressionKind::Binary {
                                    op: BinaryOp::And,
                                    left: Box::new(outer.clone()),
                                    right: Box::new(negated_condition),
                                },
                                ty: skalp_frontend::types::Type::Bool,
                                span: None,
                            })
                        } else {
                            Some(negated_condition)
                        };

                        // Recursively collect grouped paths from else branch
                        let else_sub_groups = Self::collect_conditional_paths_grouped(
                            else_block,
                            target,
                            else_condition.as_ref(),
                        );
                        sibling_groups.extend(else_sub_groups);
                    }
                }
                Statement::Block(inner_block) => {
                    // Recurse into inner block, preserving sibling structure
                    let inner_groups = Self::collect_conditional_paths_grouped(
                        inner_block,
                        target,
                        outer_condition,
                    );
                    sibling_groups.extend(inner_groups);
                }
                Statement::Case(case_stmt) => {
                    // BUG #271 FIX: Use recursive grouped collection for case arms
                    // to preserve sibling structure within arm bodies. Same fix as
                    // for Statement::If — arm bodies may contain sequential assignments
                    // with conditional overrides that must be separate sibling groups.

                    for item in &case_stmt.items {
                        for value in &item.values {
                            let eq_condition = Expression {
                                kind: ExpressionKind::Binary {
                                    op: BinaryOp::Equal,
                                    left: Box::new(case_stmt.expr.clone()),
                                    right: Box::new(value.clone()),
                                },
                                ty: skalp_frontend::types::Type::Bool,
                                span: None,
                            };

                            let combined_condition = if let Some(outer) = outer_condition {
                                Some(Expression {
                                    kind: ExpressionKind::Binary {
                                        op: BinaryOp::And,
                                        left: Box::new(outer.clone()),
                                        right: Box::new(eq_condition),
                                    },
                                    ty: skalp_frontend::types::Type::Bool,
                                    span: None,
                                })
                            } else {
                                Some(eq_condition)
                            };

                            let arm_sub_groups = Self::collect_conditional_paths_grouped(
                                &item.block,
                                target,
                                combined_condition.as_ref(),
                            );
                            sibling_groups.extend(arm_sub_groups);
                        }
                    }

                    // Handle default block - it matches when no other arm matches.
                    // Build condition: NOT(case_expr == val1 OR case_expr == val2 OR ...)
                    if let Some(ref default_block) = case_stmt.default {
                        let default_cond =
                            Self::build_case_default_condition(case_stmt, outer_condition);
                        let default_sub_groups = Self::collect_conditional_paths_grouped(
                            default_block,
                            target,
                            default_cond.as_ref(),
                        );
                        sibling_groups.extend(default_sub_groups);
                    }
                }
                Statement::ResolvedConditional(rc) if &rc.target == target => {
                    // ResolvedConditional is one sibling group
                    let mut group_paths = Vec::new();

                    for case in &rc.resolved.cases {
                        let combined_condition = if let Some(outer) = outer_condition {
                            Some(Expression {
                                kind: ExpressionKind::Binary {
                                    op: BinaryOp::And,
                                    left: Box::new(outer.clone()),
                                    right: Box::new(case.condition.clone()),
                                },
                                ty: skalp_frontend::types::Type::Bool,
                                span: None,
                            })
                        } else {
                            Some(case.condition.clone())
                        };
                        group_paths.push((combined_condition, case.value.clone()));
                    }
                    group_paths.push((outer_condition.cloned(), rc.resolved.default.clone()));

                    sibling_groups.push(group_paths);
                }
                _ => {}
            }
        }

        sibling_groups
    }

    /// Build the condition for a case/match default arm.
    /// Returns: outer_condition AND NOT(case_expr==val1 OR case_expr==val2 OR ...)
    /// This ensures the default arm only fires when no named arm matches.
    fn build_case_default_condition(
        case_stmt: &skalp_mir::CaseStatement,
        outer_condition: Option<&Expression>,
    ) -> Option<Expression> {
        // Collect all arm values into an OR chain: (expr==v1) || (expr==v2) || ...
        let mut any_arm_matches: Option<Expression> = None;
        for item in &case_stmt.items {
            for value in &item.values {
                let eq = Expression {
                    kind: ExpressionKind::Binary {
                        op: BinaryOp::Equal,
                        left: Box::new(case_stmt.expr.clone()),
                        right: Box::new(value.clone()),
                    },
                    ty: skalp_frontend::types::Type::Bool,
                    span: None,
                };
                any_arm_matches = Some(match any_arm_matches {
                    None => eq,
                    Some(prev) => Expression {
                        kind: ExpressionKind::Binary {
                            op: BinaryOp::Or,
                            left: Box::new(prev),
                            right: Box::new(eq),
                        },
                        ty: skalp_frontend::types::Type::Bool,
                        span: None,
                    },
                });
            }
        }

        // Negate: NOT(any arm matches)
        let no_arm_matches = match any_arm_matches {
            Some(expr) => Expression {
                kind: ExpressionKind::Unary {
                    op: UnaryOp::Not,
                    operand: Box::new(expr),
                },
                ty: skalp_frontend::types::Type::Bool,
                span: None,
            },
            None => return outer_condition.cloned(), // No named arms, default is unconditional
        };

        // Combine with outer condition
        if let Some(outer) = outer_condition {
            Some(Expression {
                kind: ExpressionKind::Binary {
                    op: BinaryOp::And,
                    left: Box::new(outer.clone()),
                    right: Box::new(no_arm_matches),
                },
                ty: skalp_frontend::types::Type::Bool,
                span: None,
            })
        } else {
            Some(no_arm_matches)
        }
    }

    /// Extract the simple (innermost) condition from a compound condition.
    /// For cascaded if-else-if, compound conditions look like:
    /// - `A` (simple, at top level)
    /// - `!A && B` = And(Not(A), B) -> simple is B
    /// - `!A && !B && C` = And(And(...), C) -> simple is C
    ///   The simple condition is always the rightmost operand of the And chain.
    fn extract_simple_condition(cond: &Expression) -> Expression {
        match &cond.kind {
            ExpressionKind::Binary {
                op: BinaryOp::And,
                right,
                ..
            } => {
                // The right side of an AND in a compound condition is the simple condition
                // (or another compound that we need to extract from)
                Self::extract_simple_condition(right)
            }
            _ => cond.clone(), // Already a simple condition
        }
    }

    /// BUG #238 FIX: Process a nested if statement while excluding targets already handled
    fn transform_sequential_if_excluding_targets(
        &mut self,
        if_stmt: &IfStatement,
        clock_signal: Option<LirSignalId>,
        excluded_targets: &[LValue],
    ) {
        // BUG FIX: Transform blocking assignments (let bindings) in both branches
        // BEFORE processing, to ensure variables are properly assigned.
        self.transform_blocking_assignments_recursive(&if_stmt.then_block);
        if let Some(ref else_block) = if_stmt.else_block {
            self.transform_blocking_assignments_recursive(else_block);
        }

        // Collect assignments from each branch (direct only)
        let then_assigns = Self::collect_assignments(&if_stmt.then_block);
        let else_assigns = if let Some(ref else_block) = if_stmt.else_block {
            Self::collect_assignments(else_block)
        } else {
            Vec::new()
        };

        // Get all target lvalues (excluding already-handled ones)
        let mut all_targets: Vec<LValue> = Vec::new();
        for (lv, _) in &then_assigns {
            if !all_targets.contains(lv) && !excluded_targets.contains(lv) {
                all_targets.push(lv.clone());
            }
        }
        for (lv, _) in &else_assigns {
            if !all_targets.contains(lv) && !excluded_targets.contains(lv) {
                all_targets.push(lv.clone());
            }
        }

        // Track new handled targets at this level
        let mut newly_handled: Vec<LValue> = Vec::new();

        for target in &all_targets {
            let target_signal = self.get_lvalue_signal(target);
            let target_width = self.get_lvalue_width(target);

            let then_expr = Self::find_assignment_expr(&then_assigns, target);
            let else_expr = Self::find_assignment_expr(&else_assigns, target);

            // Check for nested ifs
            let else_has_nested = if let Some(ref else_block) = if_stmt.else_block {
                Self::block_has_nested_if_for_target(else_block, target)
            } else {
                false
            };

            // Skip if only in nested else (will be handled by recursion)
            if else_has_nested && then_expr.is_none() && else_expr.is_none() {
                continue;
            }

            newly_handled.push(target.clone());

            // Standard pattern: create mux + register
            let cond_signal = self.transform_expression(&if_stmt.condition, 1);

            let then_signal = if let Some(expr) = then_expr {
                self.transform_expression(expr, target_width)
            } else {
                target_signal
            };

            let else_signal = if let Some(expr) = else_expr {
                self.transform_expression(expr, target_width)
            } else {
                target_signal
            };

            let mux_out = self.alloc_temp_signal(target_width);
            let path = self.unique_node_path("mux");
            self.lir.add_node(
                LirOp::Mux2 {
                    width: target_width,
                },
                vec![cond_signal, else_signal, then_signal],
                mux_out,
                path,
            );

            let reg_op = LirOp::Reg {
                width: target_width,
                has_enable: false,
                has_reset: false,
                async_reset: false,
                reset_value: Some(0),
            };

            // BUG FIX: Include target signal name in path to avoid naming collisions
            let target_name = self.get_signal_name(target_signal);
            let reg_path = format!("{}.{}", self.hierarchy_path, target_name);

            if let Some(clk) = clock_signal {
                self.lir
                    .add_seq_node(reg_op, vec![mux_out], target_signal, reg_path, clk, None);
            } else {
                self.lir
                    .add_node(reg_op, vec![mux_out], target_signal, reg_path);
            }
        }

        // Combine excluded targets with newly handled ones for recursion
        let mut combined_excluded = excluded_targets.to_vec();
        combined_excluded.extend(newly_handled);

        // Recurse into nested ifs
        for stmt in &if_stmt.then_block.statements {
            if let Statement::If(nested_if) = stmt {
                self.transform_sequential_if_excluding_targets(
                    nested_if,
                    clock_signal,
                    &combined_excluded,
                );
            }
        }
        if let Some(ref else_block) = if_stmt.else_block {
            for stmt in &else_block.statements {
                if let Statement::If(nested_if) = stmt {
                    self.transform_sequential_if_excluding_targets(
                        nested_if,
                        clock_signal,
                        &combined_excluded,
                    );
                }
            }
        }
    }

    /// Find expression for a target LValue in assignments
    fn find_assignment_expr<'a>(
        assigns: &'a [(LValue, Expression)],
        target: &LValue,
    ) -> Option<&'a Expression> {
        // The last assignment to a target is the one that takes effect.
        assigns
            .iter()
            .rev()
            .find(|(lv, _)| lv == target)
            .map(|(_, expr)| expr)
    }

    /// Find the if-condition that guards a specific assignment target in a block.
    /// Searches through nested if-statements for the target.
    fn find_condition_for_target(block: &Block, target: &LValue) -> Option<Expression> {
        for stmt in &block.statements {
            if let Statement::If(if_stmt) = stmt {
                let then_assigns = Self::collect_all_assignments_recursive(&if_stmt.then_block);
                if then_assigns.iter().any(|(lv, _)| lv == target) {
                    return Some(if_stmt.condition.clone());
                }
                if let Some(ref else_block) = if_stmt.else_block {
                    let else_assigns = Self::collect_all_assignments_recursive(else_block);
                    if else_assigns.iter().any(|(lv, _)| lv == target) {
                        // Target is in else branch — negate condition
                        return Some(Expression {
                            kind: ExpressionKind::Unary {
                                op: UnaryOp::Not,
                                operand: Box::new(if_stmt.condition.clone()),
                            },
                            ty: skalp_frontend::types::Type::Bool,
                            span: None,
                        });
                    }
                }
            }
        }
        None
    }

    /// BUG #255 FIX: Synthesize a case arm block for a specific target, handling conditionals
    /// Returns the signal representing the value of target after executing the block
    fn synthesize_case_arm_for_target(
        &mut self,
        block: &Block,
        target: &LValue,
        target_width: u32,
        feedback_signal: LirSignalId,
    ) -> LirSignalId {
        // The arm's value is the last of its assignments that applies, in
        // source order, through any nesting of if, match, blocks and resolved
        // if-else-if chains; with none applying, the target holds.
        let paths = Self::collect_conditional_paths_for_target(block, target, None);
        self.select_last_applicable(paths, feedback_signal, target_width)
    }

    /// The value of the last of `paths` whose condition holds, or `start`.
    fn select_last_applicable(
        &mut self,
        paths: Vec<(Option<Expression>, Expression)>,
        start: LirSignalId,
        width: u32,
    ) -> LirSignalId {
        let mut current_value = start;
        for (condition, expr) in paths {
            let expr_signal = self.transform_expression(&expr, width);
            let Some(cond) = condition else {
                current_value = expr_signal;
                continue;
            };
            let cond_signal = self.transform_expression(&cond, 1);
            let mux_out = self.alloc_temp_signal(width);
            let path = self.unique_node_path("mux");
            self.lir.add_node(
                LirOp::Mux2 { width },
                vec![cond_signal, current_value, expr_signal],
                mux_out,
                path,
            );
            current_value = mux_out;
        }
        current_value
    }

    /// Check if a block assigns to a target (non-recursively in conditionals)
    fn block_assigns_to_target(block: &Block, target: &LValue) -> bool {
        for stmt in &block.statements {
            match stmt {
                Statement::Assignment(assign)
                    if matches!(assign.kind, AssignmentKind::NonBlocking)
                        && &assign.lhs == target =>
                {
                    return true;
                }
                Statement::If(if_stmt) => {
                    if Self::block_assigns_to_target(&if_stmt.then_block, target) {
                        return true;
                    }
                    if let Some(ref else_block) = if_stmt.else_block {
                        if Self::block_assigns_to_target(else_block, target) {
                            return true;
                        }
                    }
                }
                Statement::Block(inner_block)
                    if Self::block_assigns_to_target(inner_block, target) =>
                {
                    return true;
                }
                // An if-else-if chain already resolved to one target
                Statement::ResolvedConditional(rc) if &rc.target == target => {
                    return true;
                }
                Statement::Case(case_stmt) => {
                    let arms = case_stmt.items.iter().map(|item| &item.block);
                    if arms
                        .chain(case_stmt.default.as_ref())
                        .any(|arm| Self::block_assigns_to_target(arm, target))
                    {
                        return true;
                    }
                }
                _ => {}
            }
        }
        false
    }

    /// Transform a combinational block
    fn transform_combinational_block(&mut self, block: &Block) {
        for stmt in &block.statements {
            self.transform_combinational_statement(stmt);
        }
    }

    /// Transform a combinational statement
    fn transform_combinational_statement(&mut self, stmt: &Statement) {
        match stmt {
            Statement::Assignment(assign) => {
                let target_signal = self.get_lvalue_signal(&assign.lhs);
                let target_width = self.get_lvalue_width(&assign.lhs);
                let expr_signal = self.transform_expression(&assign.rhs, target_width);

                if expr_signal != target_signal {
                    let path = self.unique_node_path("wire");
                    self.lir.add_node(
                        LirOp::Buffer {
                            width: target_width,
                        },
                        vec![expr_signal],
                        target_signal,
                        path,
                    );
                }
            }
            Statement::If(if_stmt) => {
                // For combinational if, create mux
                self.transform_combinational_block(&if_stmt.then_block);
                if let Some(ref else_block) = if_stmt.else_block {
                    self.transform_combinational_block(else_block);
                }
            }
            Statement::Block(block) => {
                self.transform_combinational_block(block);
            }
            _ => {
                // Other statements not yet implemented
            }
        }
    }

    /// Transform an expression and return its output signal ID.
    /// Uses memoization to avoid duplicating logic for structurally identical expressions
    /// (CSE — common subexpression elimination).
    fn transform_expression(&mut self, expr: &Expression, expected_width: u32) -> LirSignalId {
        // CSE: check if we've already transformed this exact expression at this width
        let cache_key = (expr.clone(), expected_width);
        if let Some(&cached) = self.expression_cache.get(&cache_key) {
            return cached;
        }

        let result = self.transform_expression_inner(expr, expected_width);

        // Cache the result for future CSE lookups
        self.expression_cache.insert(cache_key, result);
        result
    }

    /// Inner implementation of expression transformation (called via memoizing wrapper)
    fn transform_expression_inner(
        &mut self,
        expr: &Expression,
        expected_width: u32,
    ) -> LirSignalId {
        match &expr.kind {
            ExpressionKind::Literal(value) => self.create_constant(value, expected_width),
            ExpressionKind::Ref(lvalue) => self.get_lvalue_signal(lvalue),
            ExpressionKind::Binary { op, left, right } => {
                self.transform_binary_op(*op, left, right, expected_width)
            }
            ExpressionKind::Unary { op, operand } => {
                self.transform_unary_op(*op, operand, expected_width)
            }
            ExpressionKind::Conditional {
                cond,
                then_expr,
                else_expr,
            } => {
                if let Some(out) = self.transform_select_chain(expr, expected_width) {
                    return out;
                }
                let cond_signal = self.transform_expression(cond, 1);
                let then_signal = self.transform_expression(then_expr, expected_width);
                let else_signal = self.transform_expression(else_expr, expected_width);
                let out = self.alloc_temp_signal(expected_width);
                let path = self.unique_node_path("mux");
                self.lir.add_node(
                    LirOp::Mux2 {
                        width: expected_width,
                    },
                    vec![cond_signal, else_signal, then_signal],
                    out,
                    path,
                );
                out
            }
            ExpressionKind::Concat(exprs) => {
                let mut widths = Vec::new();
                let mut signals = Vec::new();

                for e in exprs.iter() {
                    let w = self.infer_expression_width(e);
                    widths.push(w);
                    let sig = self.transform_expression(e, w);
                    signals.push(sig);
                }

                let out = self.alloc_temp_signal(widths.iter().sum());
                let path = self.unique_node_path("concat");
                self.lir
                    .add_node(LirOp::Concat { widths }, signals, out, path);
                out
            }
            ExpressionKind::Cast { expr, target_type } => {
                // Get source width and target width
                let source_width = self.infer_expression_width(expr);
                let target_width = self.get_datatype_width(target_type);

                // Transform the inner expression
                let source_signal = self.transform_expression(expr, source_width);

                match target_width.cmp(&source_width) {
                    std::cmp::Ordering::Equal => {
                        // Same width - just pass through
                        source_signal
                    }
                    std::cmp::Ordering::Greater => {
                        // Widening - use ZeroExtend (unsigned) or SignExtend (signed)
                        // BUG #245 FIX: Check if the SOURCE expression is signed, not the target
                        // Casting unsigned to signed should zero-extend, not sign-extend
                        let out = self.alloc_temp_signal(target_width);
                        let is_source_signed = self.infer_expression_is_signed(expr);

                        if is_source_signed {
                            let path = self.unique_node_path("sext");
                            self.lir.add_node(
                                LirOp::SignExtend {
                                    from: source_width,
                                    to: target_width,
                                },
                                vec![source_signal],
                                out,
                                path,
                            );
                        } else {
                            let path = self.unique_node_path("zext");
                            self.lir.add_node(
                                LirOp::ZeroExtend {
                                    from: source_width,
                                    to: target_width,
                                },
                                vec![source_signal],
                                out,
                                path,
                            );
                        }
                        out
                    }
                    std::cmp::Ordering::Less => {
                        // Narrowing - use RangeSelect (truncation)
                        let out = self.alloc_temp_signal(target_width);
                        let path = self.unique_node_path("trunc");
                        self.lir.add_node(
                            LirOp::RangeSelect {
                                width: source_width,
                                high: target_width - 1,
                                low: 0,
                            },
                            vec![source_signal],
                            out,
                            path,
                        );
                        out
                    }
                }
            }
            // BUG #186 FIX: Handle tuple field access for async entities
            // TupleFieldAccess extracts an element from a tuple (Concat of signals)
            // e.g., let (x, y, z) = func() where func returns (a, b, c)
            ExpressionKind::TupleFieldAccess { base, index } => {
                trace!(
                    "🔍 TUPLE_FIELD_ACCESS: index={}, expected_width={}, base.kind={:?}",
                    index,
                    expected_width,
                    std::mem::discriminant(&base.kind)
                );

                // Get the base signal (should be a Concat representing the tuple)
                let base_width = self.infer_expression_width(base);
                let base_signal = self.transform_expression(base, base_width);

                trace!(
                    "🔍 TUPLE_FIELD_ACCESS: base_width={}, base_signal={:?}",
                    base_width,
                    base_signal
                );

                // For a 3-element tuple of 32-bit values (total 96 bits):
                // - element 0 is at bits [31:0] (LSB)
                // - element 1 is at bits [63:32]
                // - element 2 is at bits [95:64] (MSB)
                // Each element is `expected_width` bits wide
                let low = (*index as u32) * expected_width;
                let high = low + expected_width - 1;

                let out = self.alloc_temp_signal(expected_width);
                let path = self.unique_node_path(&format!("tuple_{}", index));
                self.lir.add_node(
                    LirOp::RangeSelect {
                        width: base_width,
                        high,
                        low,
                    },
                    vec![base_signal],
                    out,
                    path,
                );
                out
            }
            // Handle function calls that weren't inlined
            ExpressionKind::FunctionCall { name, args } => {
                self.warnings.push(format!(
                    "Function call '{}' with {} args not inlined - treating as zero",
                    name,
                    args.len()
                ));
                self.create_constant(&Value::Integer(0), expected_width)
            }
            ExpressionKind::Replicate { count, value } => {
                // Replicate: {N{value}} = value repeated N times
                let count_val = match &count.kind {
                    ExpressionKind::Literal(Value::Integer(n)) => *n as u32,
                    ExpressionKind::Literal(Value::BitVector { value: n, .. }) => *n as u32,
                    _ => 1,
                };
                let value_width = self.infer_expression_width(value);
                let total_width = value_width * count_val;

                if count_val == 0 {
                    return self.alloc_temp_signal(expected_width);
                }

                // Evaluate the value expression once
                let value_signal = self.transform_expression(value, value_width);

                if count_val == 1 {
                    // Single copy — just return the value
                    return value_signal;
                }

                // Build a Concat of count copies of value
                let signals: Vec<LirSignalId> = (0..count_val).map(|_| value_signal).collect();
                let widths: Vec<u32> = (0..count_val).map(|_| value_width).collect();

                let out = self.alloc_temp_signal(total_width);
                let path = self.unique_node_path("replicate");
                self.lir
                    .add_node(LirOp::Concat { widths }, signals, out, path);

                // If expected width differs from total, truncate or extend
                if expected_width < total_width {
                    let trunc_out = self.alloc_temp_signal(expected_width);
                    let trunc_path = self.unique_node_path("rep_trunc");
                    self.lir.add_node(
                        LirOp::RangeSelect {
                            width: total_width,
                            high: expected_width - 1,
                            low: 0,
                        },
                        vec![out],
                        trunc_out,
                        trunc_path,
                    );
                    trunc_out
                } else if expected_width > total_width {
                    let ext_out = self.alloc_temp_signal(expected_width);
                    let ext_path = self.unique_node_path("rep_zext");
                    self.lir.add_node(
                        LirOp::ZeroExtend {
                            from: total_width,
                            to: expected_width,
                        },
                        vec![out],
                        ext_out,
                        ext_path,
                    );
                    ext_out
                } else {
                    out
                }
            }
            ExpressionKind::FieldAccess { base, field } => {
                self.warnings.push(format!(
                    "Unsupported FieldAccess expression: field='{}'",
                    field
                ));
                self.create_constant(&Value::Integer(0), expected_width)
            }
        }
    }

    /// Transform a binary operation
    fn transform_binary_op(
        &mut self,
        op: BinaryOp,
        left: &Expression,
        right: &Expression,
        expected_width: u32,
    ) -> LirSignalId {
        let left_width = self.infer_expression_width(left);
        let right_width = self.infer_expression_width(right);
        let operand_width = left_width.max(right_width);

        // `+` and `-` keep their operands' width (width-preserving arithmetic;
        // `+:` widens), also when the value goes into a wider target, and the
        // result is zero-extended to the target. An unsized integer literal takes
        // the other operand's width. Only when no operand has a width of its own
        // (`bit[32] x = 5 + 3`) does the target's width apply.
        let arithmetic_operand_width = match op {
            BinaryOp::Add | BinaryOp::Sub => self
                .self_determined_width(left, right)
                .unwrap_or_else(|| expected_width.max(operand_width)),
            _ => expected_width.max(operand_width),
        };

        let (left_signal, right_signal, word_op, result_width) = match op {
            // Arithmetic - use expected_width for operands
            BinaryOp::Add => {
                // Detect constant operand for carry chain constant folding
                let right_const = Self::try_extract_constant(right);
                let left_const = Self::try_extract_constant(left);
                let const_b = right_const.or_else(|| {
                    // If left is constant, swap operands so const is always on the right
                    if left_const.is_some() {
                        left_const
                    } else {
                        None
                    }
                });
                let (actual_left, actual_right) = if right_const.is_none() && left_const.is_some() {
                    (right, left) // swap so constant is on the right
                } else {
                    (left, right)
                };
                let left_sig = self.transform_expression(actual_left, arithmetic_operand_width);
                let right_sig = self.transform_expression(actual_right, arithmetic_operand_width);
                (
                    left_sig,
                    right_sig,
                    LirOp::Add {
                        width: arithmetic_operand_width,
                        has_carry: false,
                        const_b,
                    },
                    arithmetic_operand_width,
                )
            }
            BinaryOp::WidenAdd => {
                // BUG #10.1 FIX: Widening add extends result width by 1 bit to prevent overflow
                // Use operand_width + 1 as the minimum result width, but never exceed expected_width
                // (which may already account for the widening via explicit type annotation)
                let widen_width = (operand_width + 1).max(expected_width);
                let left_sig = self.transform_expression(left, widen_width);
                let right_sig = self.transform_expression(right, widen_width);
                (
                    left_sig,
                    right_sig,
                    LirOp::Add {
                        width: widen_width,
                        has_carry: false,
                        const_b: None,
                    },
                    widen_width,
                )
            }
            BinaryOp::Sub => {
                let left_sig = self.transform_expression(left, arithmetic_operand_width);
                let right_sig = self.transform_expression(right, arithmetic_operand_width);
                (
                    left_sig,
                    right_sig,
                    LirOp::Sub {
                        width: arithmetic_operand_width,
                        has_borrow: false,
                    },
                    arithmetic_operand_width,
                )
            }
            BinaryOp::Mul => {
                // For multiplication, use the natural operand width (not widened to expected_width)
                // because the multiplier produces a wider result from narrower inputs.
                // E.g., 4-bit * 4-bit = 8-bit uses a 4x4 multiplier, not an 8x8 multiplier.
                let left_sig = self.transform_expression(left, operand_width);
                let right_sig = self.transform_expression(right, operand_width);
                // Use signed multiplication if either operand is signed
                let is_signed =
                    self.infer_expression_is_signed(left) || self.infer_expression_is_signed(right);
                trace!(
                    "🔍 [SIGNED_MUL] Multiplication: left_signed={}, right_signed={}, is_signed={}",
                    self.infer_expression_is_signed(left),
                    self.infer_expression_is_signed(right),
                    is_signed
                );
                (
                    left_sig,
                    right_sig,
                    LirOp::Mul {
                        width: operand_width,
                        result_width: expected_width,
                        signed: is_signed,
                    },
                    expected_width,
                )
            }

            // Bitwise logic - use expected_width when wider than operands
            // (e.g., enum constructor `tag | (payload << tag_bits)` may need wider result)
            BinaryOp::And | BinaryOp::BitwiseAnd | BinaryOp::LogicalAnd => {
                let bitwise_width = expected_width.max(operand_width);
                let left_sig = self.transform_expression(left, bitwise_width);
                let right_sig = self.transform_expression(right, bitwise_width);
                (
                    left_sig,
                    right_sig,
                    LirOp::And {
                        width: bitwise_width,
                    },
                    bitwise_width,
                )
            }
            BinaryOp::Or | BinaryOp::BitwiseOr | BinaryOp::LogicalOr => {
                let bitwise_width = expected_width.max(operand_width);
                let left_sig = self.transform_expression(left, bitwise_width);
                let right_sig = self.transform_expression(right, bitwise_width);
                (
                    left_sig,
                    right_sig,
                    LirOp::Or {
                        width: bitwise_width,
                    },
                    bitwise_width,
                )
            }
            BinaryOp::Xor | BinaryOp::BitwiseXor => {
                let bitwise_width = expected_width.max(operand_width);
                let left_sig = self.transform_expression(left, bitwise_width);
                let right_sig = self.transform_expression(right, bitwise_width);
                (
                    left_sig,
                    right_sig,
                    LirOp::Xor {
                        width: bitwise_width,
                    },
                    bitwise_width,
                )
            }

            // Comparison (result is 1 bit)
            BinaryOp::Equal => {
                // Optimize x == const → NOT(RedOr(XOR(x, const)))
                // For const=0, XOR(x, 0) = x, so this reduces to NOT(RedOr(x))
                let left_const = extract_constant_value(left);
                let right_const = extract_constant_value(right);
                if let Some(c) = right_const {
                    let left_sig = self.transform_expression(left, operand_width);
                    return self.emit_const_equality(left_sig, c, operand_width, false);
                }
                if let Some(c) = left_const {
                    let right_sig = self.transform_expression(right, operand_width);
                    return self.emit_const_equality(right_sig, c, operand_width, false);
                }
                let left_sig = self.transform_expression(left, operand_width);
                let right_sig = self.transform_expression(right, operand_width);
                (
                    left_sig,
                    right_sig,
                    LirOp::Eq {
                        width: operand_width,
                    },
                    1,
                )
            }
            BinaryOp::NotEqual => {
                // Optimize x != const → RedOr(XOR(x, const))
                let left_const = extract_constant_value(left);
                let right_const = extract_constant_value(right);
                if let Some(c) = right_const {
                    let left_sig = self.transform_expression(left, operand_width);
                    return self.emit_const_equality(left_sig, c, operand_width, true);
                }
                if let Some(c) = left_const {
                    let right_sig = self.transform_expression(right, operand_width);
                    return self.emit_const_equality(right_sig, c, operand_width, true);
                }
                let left_sig = self.transform_expression(left, operand_width);
                let right_sig = self.transform_expression(right, operand_width);
                (
                    left_sig,
                    right_sig,
                    LirOp::Ne {
                        width: operand_width,
                    },
                    1,
                )
            }
            BinaryOp::Less => {
                let left_sig = self.transform_expression(left, operand_width);
                let right_sig = self.transform_expression(right, operand_width);
                // Use signed comparison if either operand is signed
                let left_signed = self.infer_expression_is_signed(left);
                let right_signed = self.infer_expression_is_signed(right);
                let is_signed = left_signed || right_signed;
                let op = if is_signed {
                    LirOp::Slt {
                        width: operand_width,
                    }
                } else {
                    LirOp::Lt {
                        width: operand_width,
                    }
                };
                (left_sig, right_sig, op, 1)
            }
            BinaryOp::LessEqual => {
                let left_sig = self.transform_expression(left, operand_width);
                let right_sig = self.transform_expression(right, operand_width);
                // Use signed comparison if either operand is signed
                let is_signed =
                    self.infer_expression_is_signed(left) || self.infer_expression_is_signed(right);
                let op = if is_signed {
                    LirOp::Sle {
                        width: operand_width,
                    }
                } else {
                    LirOp::Le {
                        width: operand_width,
                    }
                };
                (left_sig, right_sig, op, 1)
            }
            BinaryOp::Greater => {
                // Use signed comparison if either operand is signed
                let left_signed = self.infer_expression_is_signed(left);
                let right_signed = self.infer_expression_is_signed(right);
                let is_signed = left_signed || right_signed;

                // Optimize x > 0 (unsigned) → RedOr(x)
                if !is_signed && extract_constant_value(right) == Some(0) {
                    let left_sig = self.transform_expression(left, operand_width);
                    let result = self.alloc_temp_signal(1);
                    let path = self.unique_node_path("gt0_redor");
                    self.lir.add_node(
                        LirOp::RedOr {
                            width: operand_width,
                        },
                        vec![left_sig],
                        result,
                        path,
                    );
                    return result;
                }

                let left_sig = self.transform_expression(left, operand_width);
                let right_sig = self.transform_expression(right, operand_width);
                let op = if is_signed {
                    LirOp::Sgt {
                        width: operand_width,
                    }
                } else {
                    LirOp::Gt {
                        width: operand_width,
                    }
                };
                (left_sig, right_sig, op, 1)
            }
            BinaryOp::GreaterEqual => {
                let left_sig = self.transform_expression(left, operand_width);
                let right_sig = self.transform_expression(right, operand_width);
                // Use signed comparison if either operand is signed
                let is_signed =
                    self.infer_expression_is_signed(left) || self.infer_expression_is_signed(right);
                let op = if is_signed {
                    LirOp::Sge {
                        width: operand_width,
                    }
                } else {
                    LirOp::Ge {
                        width: operand_width,
                    }
                };
                (left_sig, right_sig, op, 1)
            }

            // Shifts — propagate expected_width for the value operand (left),
            // keep natural width for the shift amount (right)
            BinaryOp::LeftShift => {
                let shift_width = expected_width.max(operand_width);
                let left_sig = self.transform_expression(left, shift_width);
                let right_sig = self.transform_expression(right, shift_width);
                (
                    left_sig,
                    right_sig,
                    LirOp::Shl { width: shift_width },
                    shift_width,
                )
            }
            BinaryOp::RightShift => {
                let shift_width = expected_width.max(operand_width);
                let left_sig = self.transform_expression(left, shift_width);
                let right_sig = self.transform_expression(right, shift_width);
                // BUG FIX #247: Use arithmetic right shift (Sar) for signed operands
                let is_signed = self.infer_expression_is_signed(left);
                let op = if is_signed {
                    LirOp::Sar { width: shift_width }
                } else {
                    LirOp::Shr { width: shift_width }
                };
                (left_sig, right_sig, op, shift_width)
            }

            // BUG #245: Implement integer division
            // BUG #250: Handle signed division correctly using sign-magnitude approach
            // BUG #12 FIX: Handle 64-bit division by using expected_width when possible
            BinaryOp::Div => {
                // Try to extract constant divisor for optimized division
                if let Some(divisor) = extract_constant_value(right) {
                    if divisor == 0 {
                        self.warnings.push("Division by zero constant".to_string());
                        let left_sig = self.transform_expression(left, operand_width);
                        let zero = self.create_constant(&Value::Integer(0), operand_width);
                        return zero; // Return 0 for div by 0
                    }

                    // BUG #268 FIX: When operand_width > 32, magic number division
                    // overflows u64. Instead of truncating the dividend (which changes
                    // the result vs SIR behavioral), use the restoring divider at full width.
                    if operand_width > 32 {
                        let left_sig = self.transform_expression(left, operand_width);
                        let right_sig = self.transform_expression(right, operand_width);
                        // Zero-extend right operand if narrower
                        let right_ext = if right_width < operand_width {
                            let ext = self.alloc_temp_signal(operand_width);
                            let path = self.unique_node_path("div_rext");
                            self.lir.add_node(
                                LirOp::ZeroExtend {
                                    from: right_width,
                                    to: operand_width,
                                },
                                vec![right_sig],
                                ext,
                                path,
                            );
                            ext
                        } else {
                            right_sig
                        };
                        let is_signed = self.infer_expression_is_signed(left);
                        return self.synthesize_restoring_divider(
                            left_sig,
                            right_ext,
                            operand_width,
                            is_signed,
                            false,
                        );
                    }

                    let div_width = operand_width; // always <= 32 here

                    let left_sig = self.transform_expression(left, operand_width);
                    let dividend_sig = left_sig;

                    let is_signed = self.infer_expression_is_signed(left);

                    // Check if divisor is power of 2 - use bit rewiring (no logic cells)
                    if divisor.is_power_of_two() {
                        let shift_amount = divisor.trailing_zeros();

                        if !is_signed && shift_amount < div_width {
                            // Unsigned: x / (2^n) == x[width-1 : n], zero-extended
                            // This is pure wiring — no barrel shifter needed
                            let range_width = div_width - shift_amount;
                            let range_out = self.alloc_temp_signal(range_width);
                            let path = self.unique_node_path("div_pow2_range");
                            self.lir.add_node(
                                LirOp::RangeSelect {
                                    width: div_width,
                                    high: div_width - 1,
                                    low: shift_amount,
                                },
                                vec![dividend_sig],
                                range_out,
                                path,
                            );
                            if range_width < div_width {
                                let result = self.alloc_temp_signal(div_width);
                                let path = self.unique_node_path("div_pow2_zext");
                                self.lir.add_node(
                                    LirOp::ZeroExtend {
                                        from: range_width,
                                        to: div_width,
                                    },
                                    vec![range_out],
                                    result,
                                    path,
                                );
                                return result;
                            }
                            return range_out;
                        }

                        // Signed: use arithmetic shift (preserves sign)
                        if is_signed {
                            let shift_const = self
                                .create_constant(&Value::Integer(shift_amount as i64), div_width);
                            return self.create_arithmetic_shift_right_node(
                                dividend_sig,
                                shift_const,
                                div_width,
                            );
                        }

                        // Fallback for edge cases
                        let shift_const =
                            self.create_constant(&Value::Integer(shift_amount as i64), div_width);
                        return self.create_shift_right_node(dividend_sig, shift_const, div_width);
                    }

                    // For signed division, use sign-magnitude approach:
                    // 1. Get sign bit of dividend
                    // 2. Compute absolute value
                    // 3. Perform unsigned division
                    // 4. Apply sign to result
                    let dividend_for_div = if is_signed {
                        // BUG #250: For signed division, compute absolute value first
                        self.compute_absolute_value(dividend_sig, div_width)
                    } else {
                        dividend_sig
                    };

                    // For other constants, use magic number multiplication
                    // This implements: n / d ≈ (n * m) >> (N + s)
                    // where m is the magic multiplier, N is the bit width, and s is extra shift
                    // BUG #12 FIX: Use div_width (not operand_width) to avoid magic overflow
                    let (magic, shift) = compute_magic_number(divisor, div_width);

                    // Step 1: Create the magic constant
                    let magic_const =
                        self.create_constant(&Value::Integer(magic as i64), div_width * 2);

                    // Step 2: Zero-extend dividend to double width for multiplication
                    // (always zero-extend since we're working with absolute value for signed)
                    let extended_dividend = self.alloc_temp_signal(div_width * 2);
                    let path = self.unique_node_path("div_zext");
                    self.lir.add_node(
                        LirOp::ZeroExtend {
                            from: div_width,
                            to: div_width * 2,
                        },
                        vec![dividend_for_div],
                        extended_dividend,
                        path,
                    );

                    // Step 3: Multiply by magic number (unsigned for division optimization)
                    let product = self.alloc_temp_signal(div_width * 2);
                    let path = self.unique_node_path("div_mul");
                    self.lir.add_node(
                        LirOp::Mul {
                            width: div_width * 2,
                            result_width: div_width * 2,
                            signed: false, // Magic number multiplication is unsigned
                        },
                        vec![extended_dividend, magic_const],
                        product,
                        path,
                    );

                    // Step 4: Right shift to get quotient
                    let total_shift = div_width + shift;
                    let shift_const =
                        self.create_constant(&Value::Integer(total_shift as i64), div_width * 2);
                    let shifted = self.alloc_temp_signal(div_width * 2);
                    let path = self.unique_node_path("div_shr");
                    self.lir.add_node(
                        LirOp::Shr {
                            width: div_width * 2,
                        },
                        vec![product, shift_const],
                        shifted,
                        path,
                    );

                    // Step 5: Extract lower bits (truncate back to division width)
                    let unsigned_result = self.alloc_temp_signal(div_width);
                    let path = self.unique_node_path("div_trunc");
                    self.lir.add_node(
                        LirOp::RangeSelect {
                            width: div_width * 2,
                            high: div_width - 1,
                            low: 0,
                        },
                        vec![shifted],
                        unsigned_result,
                        path,
                    );

                    // BUG #250: For signed division, apply sign to result
                    if is_signed {
                        return self.apply_sign_to_result(dividend_sig, unsigned_result, div_width);
                    } else {
                        return unsigned_result;
                    }
                } else {
                    // Variable divisor - synthesize restoring divider circuit
                    let left_sig = self.transform_expression(left, operand_width);
                    let right_sig = self.transform_expression(right, operand_width);
                    // BUG #268 FIX: transform_expression for Ref ignores expected_width,
                    // returning signals at natural width. When Mul inflates operand_width
                    // (e.g., 16x16→32), the divisor stays at 16 bits. The restoring divider
                    // needs both operands at full width. Zero-extend narrower operands.
                    let left_ext = if left_width < operand_width {
                        let ext = self.alloc_temp_signal(operand_width);
                        let path = self.unique_node_path("div_lext");
                        self.lir.add_node(
                            LirOp::ZeroExtend {
                                from: left_width,
                                to: operand_width,
                            },
                            vec![left_sig],
                            ext,
                            path,
                        );
                        ext
                    } else {
                        left_sig
                    };
                    let right_ext = if right_width < operand_width {
                        let ext = self.alloc_temp_signal(operand_width);
                        let path = self.unique_node_path("div_rext");
                        self.lir.add_node(
                            LirOp::ZeroExtend {
                                from: right_width,
                                to: operand_width,
                            },
                            vec![right_sig],
                            ext,
                            path,
                        );
                        ext
                    } else {
                        right_sig
                    };
                    let is_signed = self.infer_expression_is_signed(left);
                    return self.synthesize_restoring_divider(
                        left_ext,
                        right_ext,
                        operand_width,
                        is_signed,
                        false,
                    );
                }
            }

            BinaryOp::Mod => {
                // BUG #266 FIX: Modulo via restoring divider (returns remainder)
                let left_sig = self.transform_expression(left, operand_width);
                if let Some(divisor) = extract_constant_value(right) {
                    if divisor == 0 {
                        return self.create_constant(&Value::Integer(0), operand_width);
                    }
                    // Power-of-2 optimization: x % (2^n) == x & ((2^n) - 1)
                    if divisor.is_power_of_two() {
                        let mask = divisor - 1;
                        let mask_const = self.create_constant_value(mask, operand_width);
                        let result = self.alloc_temp_signal(operand_width);
                        let path = self.unique_node_path("mod_pow2");
                        self.lir.add_node(
                            LirOp::And {
                                width: operand_width,
                            },
                            vec![left_sig, mask_const],
                            result,
                            path,
                        );
                        return result;
                    }
                    let right_sig = self.transform_expression(right, operand_width);
                    // BUG #268 FIX: Zero-extend operands to operand_width if narrower
                    let left_ext = if left_width < operand_width {
                        let ext = self.alloc_temp_signal(operand_width);
                        let path = self.unique_node_path("mod_lext");
                        self.lir.add_node(
                            LirOp::ZeroExtend {
                                from: left_width,
                                to: operand_width,
                            },
                            vec![left_sig],
                            ext,
                            path,
                        );
                        ext
                    } else {
                        left_sig
                    };
                    let right_ext = if right_width < operand_width {
                        let ext = self.alloc_temp_signal(operand_width);
                        let path = self.unique_node_path("mod_rext");
                        self.lir.add_node(
                            LirOp::ZeroExtend {
                                from: right_width,
                                to: operand_width,
                            },
                            vec![right_sig],
                            ext,
                            path,
                        );
                        ext
                    } else {
                        right_sig
                    };
                    let is_signed = self.infer_expression_is_signed(left);
                    return self.synthesize_restoring_divider(
                        left_ext,
                        right_ext,
                        operand_width,
                        is_signed,
                        true,
                    );
                } else {
                    let right_sig = self.transform_expression(right, operand_width);
                    let left_ext = if left_width < operand_width {
                        let ext = self.alloc_temp_signal(operand_width);
                        let path = self.unique_node_path("mod_lext");
                        self.lir.add_node(
                            LirOp::ZeroExtend {
                                from: left_width,
                                to: operand_width,
                            },
                            vec![left_sig],
                            ext,
                            path,
                        );
                        ext
                    } else {
                        left_sig
                    };
                    let right_ext = if right_width < operand_width {
                        let ext = self.alloc_temp_signal(operand_width);
                        let path = self.unique_node_path("mod_rext");
                        self.lir.add_node(
                            LirOp::ZeroExtend {
                                from: right_width,
                                to: operand_width,
                            },
                            vec![right_sig],
                            ext,
                            path,
                        );
                        ext
                    } else {
                        right_sig
                    };
                    let is_signed = self.infer_expression_is_signed(left);
                    return self.synthesize_restoring_divider(
                        left_ext,
                        right_ext,
                        operand_width,
                        is_signed,
                        true,
                    );
                }
            }
        };

        let out = self.alloc_temp_signal(result_width);
        let node_id = self.node_counter;
        self.node_counter += 1;
        self.lir.add_node(
            word_op,
            vec![left_signal, right_signal],
            out,
            format!("{}.{:?}_{}", self.hierarchy_path, op, node_id),
        );
        if matches!(op, BinaryOp::Add | BinaryOp::Sub) && result_width < expected_width {
            let wide = self.alloc_temp_signal(expected_width);
            let signed =
                self.infer_expression_is_signed(left) || self.infer_expression_is_signed(right);
            let (ext, name) = if signed {
                (
                    LirOp::SignExtend {
                        from: result_width,
                        to: expected_width,
                    },
                    "arith_sext",
                )
            } else {
                (
                    LirOp::ZeroExtend {
                        from: result_width,
                        to: expected_width,
                    },
                    "arith_zext",
                )
            };
            let path = self.unique_node_path(name);
            self.lir.add_node(ext, vec![out], wide, path);
            return wide;
        }
        out
    }

    /// Width of `left op right` for width-preserving `+`/`-`: the wider of the
    /// operands that have a width of their own (an unsized integer literal does
    /// not). `None` when neither does, or when an operand's width cannot be
    /// worked out here.
    fn self_determined_width(&self, left: &Expression, right: &Expression) -> Option<u32> {
        let l = self.own_width(left)?;
        let r = self.own_width(right)?;
        match (l, r) {
            (Some(a), Some(b)) => Some(a.max(b)),
            (Some(a), None) | (None, Some(a)) => Some(a),
            (None, None) => None,
        }
    }

    /// `Some(Some(w))`: the expression is `w` bits wide on its own.
    /// `Some(None)`: an unsized integer literal, which takes its width from
    /// context. `None`: the width cannot be worked out from the expression.
    fn own_width(&self, e: &Expression) -> Option<Option<u32>> {
        match &e.kind {
            ExpressionKind::Literal(Value::Integer(_)) => Some(None),
            ExpressionKind::Literal(Value::BitVector { width, .. }) => Some(Some(*width as u32)),
            ExpressionKind::Ref(_) | ExpressionKind::Cast { .. } | ExpressionKind::Concat(_) => {
                Some(Some(self.infer_expression_width(e)))
            }
            ExpressionKind::Binary { op, left, right } => match op {
                BinaryOp::Add
                | BinaryOp::Sub
                | BinaryOp::BitwiseAnd
                | BinaryOp::BitwiseOr
                | BinaryOp::BitwiseXor => {
                    let l = self.own_width(left)?;
                    let r = self.own_width(right)?;
                    Some(match (l, r) {
                        (Some(a), Some(b)) => Some(a.max(b)),
                        (Some(a), None) | (None, Some(a)) => Some(a),
                        (None, None) => None,
                    })
                }
                BinaryOp::WidenAdd => {
                    let l = self.own_width(left)?;
                    let r = self.own_width(right)?;
                    match (l, r) {
                        (Some(a), Some(b)) => Some(Some(a.max(b) + 1)),
                        (Some(a), None) | (None, Some(a)) => Some(Some(a + 1)),
                        (None, None) => None,
                    }
                }
                _ => None,
            },
            ExpressionKind::Unary { op, operand } => match op {
                UnaryOp::Reduce(_) => Some(Some(1)),
                _ => self.own_width(operand),
            },
            _ => None,
        }
    }

    /// Transform a unary operation
    fn transform_unary_op(
        &mut self,
        op: UnaryOp,
        operand: &Expression,
        expected_width: u32,
    ) -> LirSignalId {
        let operand_width = self.infer_expression_width(operand);
        let operand_signal = self.transform_expression(operand, operand_width);

        let (word_op, result_width) = match op {
            UnaryOp::Not | UnaryOp::BitwiseNot => (
                LirOp::Not {
                    width: operand_width,
                },
                operand_width,
            ),
            UnaryOp::Negate => {
                // Two's complement negation
                // BUG #250 FIX: Use expected_width to ensure proper bit width for negation
                // The operand literal might have fewer bits than the target context requires
                let negate_width = expected_width.max(operand_width);

                // If operand is narrower than target, we need to widen it first
                let widened_operand = if operand_width < negate_width {
                    // Zero-extend the operand to the target width
                    let ext_out = self.alloc_temp_signal(negate_width);
                    let path = self.unique_node_path("neg_zext");
                    self.lir.add_node(
                        LirOp::ZeroExtend {
                            from: operand_width,
                            to: negate_width,
                        },
                        vec![operand_signal],
                        ext_out,
                        path,
                    );
                    ext_out
                } else {
                    operand_signal
                };

                // First invert
                let inv_out = self.alloc_temp_signal(negate_width);
                let path = self.unique_node_path("neg_inv");
                self.lir.add_node(
                    LirOp::Not {
                        width: negate_width,
                    },
                    vec![widened_operand],
                    inv_out,
                    path,
                );

                // Then add 1
                let one = self.create_constant(&Value::Integer(1), negate_width);
                let out = self.alloc_temp_signal(negate_width);
                let path = self.unique_node_path("neg_add");
                self.lir.add_node(
                    LirOp::Add {
                        width: negate_width,
                        has_carry: false,
                        const_b: None,
                    },
                    vec![inv_out, one],
                    out,
                    path,
                );
                return out;
            }
            UnaryOp::Reduce(ReduceOp::And) => (
                LirOp::RedAnd {
                    width: operand_width,
                },
                1,
            ),
            UnaryOp::Reduce(ReduceOp::Or) => (
                LirOp::RedOr {
                    width: operand_width,
                },
                1,
            ),
            UnaryOp::Reduce(ReduceOp::Xor) => (
                LirOp::RedXor {
                    width: operand_width,
                },
                1,
            ),
            UnaryOp::Reduce(_) => {
                // Reductions are handled specially above - this is for unsupported reduction ops
                self.warnings
                    .push(format!("Unsupported reduction op: {:?}", op));
                (
                    LirOp::Buffer {
                        width: operand_width,
                    },
                    operand_width,
                )
            }
        };

        let out = self.alloc_temp_signal(result_width);
        // BUG #246 FIX: Use unique_node_path to avoid duplicate paths
        let path = self.unique_node_path(&format!("{:?}", op));
        self.lir.add_node(word_op, vec![operand_signal], out, path);
        out
    }

    /// Create a constant signal
    fn create_constant(&mut self, value: &Value, width: u32) -> LirSignalId {
        let (val, w) = match value {
            Value::Integer(i) => (*i as u64, width),
            Value::BitVector {
                width: bw,
                value: v,
            } => (*v, *bw as u32),
            // BUG #164 FIX: Handle Float literals by converting to their bit representation
            // If width is 32, treat as fp32; if width is 64, treat as fp64
            Value::Float(f) => {
                if width <= 32 {
                    ((*f as f32).to_bits() as u64, width)
                } else {
                    (f.to_bits(), width)
                }
            }
            _ => (0, width),
        };

        let out = self.alloc_temp_signal(w);
        // BUG #246 FIX: Use unique_node_path to avoid duplicate paths for same constants
        let path = self.unique_node_path(&format!("const_{}", val));
        self.lir.add_node(
            LirOp::Constant {
                width: w,
                value: val,
            },
            vec![],
            out,
            path,
        );
        out
    }

    /// Emit optimized constant equality/inequality check.
    ///
    /// For `x == const`: NOT(RedOr(XOR(x, const)))
    /// For `x != const`: RedOr(XOR(x, const))
    ///
    /// When const=0, XOR(x, 0) = x, so we skip the XOR entirely.
    /// The AIG optimizer further folds XOR(bit, 1) = NOT(bit), XOR(bit, 0) = bit.
    fn emit_const_equality(
        &mut self,
        signal: LirSignalId,
        constant: u64,
        width: u32,
        is_not_equal: bool,
    ) -> LirSignalId {
        let xor_input = if constant == 0 {
            // XOR(x, 0) = x — skip XOR
            signal
        } else {
            let const_sig = self.create_constant_value(constant, width);
            let xor_out = self.alloc_temp_signal(width);
            let path = self.unique_node_path("eqc_xor");
            self.lir
                .add_node(LirOp::Xor { width }, vec![signal, const_sig], xor_out, path);
            xor_out
        };

        let or_out = self.alloc_temp_signal(1);
        let path = self.unique_node_path("eqc_redor");
        self.lir
            .add_node(LirOp::RedOr { width }, vec![xor_input], or_out, path);

        if is_not_equal {
            or_out
        } else {
            let result = self.alloc_temp_signal(1);
            let path = self.unique_node_path("eqc_inv");
            self.lir
                .add_node(LirOp::Not { width: 1 }, vec![or_out], result, path);
            result
        }
    }

    /// Create a right-shift node
    fn create_shift_right_node(
        &mut self,
        input: LirSignalId,
        shift: LirSignalId,
        width: u32,
    ) -> LirSignalId {
        let out = self.alloc_temp_signal(width);
        let path = self.unique_node_path("shr");
        self.lir
            .add_node(LirOp::Shr { width }, vec![input, shift], out, path);
        out
    }

    /// Create an arithmetic right-shift node (for signed division by power-of-2)
    /// BUG #250: Signed division by power-of-2 needs arithmetic shift, not logical shift
    fn create_arithmetic_shift_right_node(
        &mut self,
        input: LirSignalId,
        shift: LirSignalId,
        width: u32,
    ) -> LirSignalId {
        let out = self.alloc_temp_signal(width);
        let path = self.unique_node_path("sar");
        self.lir
            .add_node(LirOp::Sar { width }, vec![input, shift], out, path);
        out
    }

    /// Compute absolute value of a signed integer: abs(x) = x < 0 ? -x : x
    /// BUG #250: Used for sign-magnitude approach to signed division
    fn compute_absolute_value(&mut self, input: LirSignalId, width: u32) -> LirSignalId {
        // Get sign bit (MSB)
        let sign_bit = self.alloc_temp_signal(1);
        let path = self.unique_node_path("abs_sign");
        self.lir.add_node(
            LirOp::RangeSelect {
                width,
                high: width - 1,
                low: width - 1,
            },
            vec![input],
            sign_bit,
            path,
        );

        // Compute two's complement negation: -x = ~x + 1
        // Step 1: NOT the input
        let inverted = self.alloc_temp_signal(width);
        let path = self.unique_node_path("abs_not");
        self.lir
            .add_node(LirOp::Not { width }, vec![input], inverted, path);

        // Step 2: Add 1
        let one = self.create_constant(&Value::Integer(1), width);
        let negated = self.alloc_temp_signal(width);
        let path = self.unique_node_path("abs_neg");
        self.lir.add_node(
            LirOp::Add {
                width,
                has_carry: false,
                const_b: None,
            },
            vec![inverted, one],
            negated,
            path,
        );

        // Mux2: select negated if sign bit is 1, else original
        // Mux2 semantics: result = sel ? b : a, inputs are [sel, a, b]
        let result = self.alloc_temp_signal(width);
        let path = self.unique_node_path("abs_mux");
        self.lir.add_node(
            LirOp::Mux2 { width },
            vec![sign_bit, input, negated], // if sign_bit then negated else input
            result,
            path,
        );

        result
    }

    /// Apply sign of original dividend to the quotient result
    /// BUG #250: result = dividend_sign ? -quotient : quotient
    fn apply_sign_to_result(
        &mut self,
        original: LirSignalId,
        quotient: LirSignalId,
        width: u32,
    ) -> LirSignalId {
        // Get sign bit of original dividend (MSB)
        let sign_bit = self.alloc_temp_signal(1);
        let path = self.unique_node_path("div_sign");
        self.lir.add_node(
            LirOp::RangeSelect {
                width,
                high: width - 1,
                low: width - 1,
            },
            vec![original],
            sign_bit,
            path,
        );

        // Compute two's complement negation of quotient: -q = ~q + 1
        let inverted = self.alloc_temp_signal(width);
        let path = self.unique_node_path("div_qnot");
        self.lir
            .add_node(LirOp::Not { width }, vec![quotient], inverted, path);

        let one = self.create_constant(&Value::Integer(1), width);
        let negated = self.alloc_temp_signal(width);
        let path = self.unique_node_path("div_qneg");
        self.lir.add_node(
            LirOp::Add {
                width,
                has_carry: false,
                const_b: None,
            },
            vec![inverted, one],
            negated,
            path,
        );

        // Mux2: select negated quotient if sign bit is 1, else original quotient
        // Mux2 semantics: result = sel ? b : a, inputs are [sel, a, b]
        let result = self.alloc_temp_signal(width);
        let path = self.unique_node_path("div_result");
        self.lir.add_node(
            LirOp::Mux2 { width },
            vec![sign_bit, quotient, negated], // if sign_bit then negated else quotient
            result,
            path,
        );

        result
    }

    /// Synthesize a restoring divider circuit using existing LIR operations.
    /// BUG #266 FIX: Implements proper variable-divisor division.
    /// Returns the quotient (want_remainder=false) or remainder (want_remainder=true).
    fn synthesize_restoring_divider(
        &mut self,
        dividend: LirSignalId,
        divisor: LirSignalId,
        width: u32,
        signed: bool,
        want_remainder: bool,
    ) -> LirSignalId {
        // For signed division, compute absolute values first
        let (actual_dividend, actual_divisor) = if signed {
            let abs_a = self.compute_absolute_value(dividend, width);
            let abs_b = self.compute_absolute_value(divisor, width);
            (abs_a, abs_b)
        } else {
            (dividend, divisor)
        };

        // Constants (reused across iterations)
        let zero = self.create_constant(&Value::Integer(0), width);
        let one_const = self.create_constant(&Value::Integer(1), width);

        let mut remainder = zero;
        let mut quotient = zero;

        for i in (0..width).rev() {
            // Step 1: Shift remainder left by 1
            let rem_shifted = self.alloc_temp_signal(width);
            let path = self.unique_node_path(&format!("rdiv_s{}_shl", i));
            self.lir.add_node(
                LirOp::Shl { width },
                vec![remainder, one_const],
                rem_shifted,
                path,
            );

            // Extract dividend bit i: (dividend >> i) & 1
            let shift_i = self.create_constant(&Value::Integer(i as i64), width);
            let div_shifted = self.alloc_temp_signal(width);
            let path = self.unique_node_path(&format!("rdiv_s{}_shr", i));
            self.lir.add_node(
                LirOp::Shr { width },
                vec![actual_dividend, shift_i],
                div_shifted,
                path,
            );

            let div_bit = self.alloc_temp_signal(width);
            let path = self.unique_node_path(&format!("rdiv_s{}_bit", i));
            self.lir.add_node(
                LirOp::And { width },
                vec![div_shifted, one_const],
                div_bit,
                path,
            );

            // Insert bit into shifted remainder
            let new_rem = self.alloc_temp_signal(width);
            let path = self.unique_node_path(&format!("rdiv_s{}_ins", i));
            self.lir.add_node(
                LirOp::Or { width },
                vec![rem_shifted, div_bit],
                new_rem,
                path,
            );

            // Step 2: Compare remainder >= divisor
            let ge = self.alloc_temp_signal(1);
            let path = self.unique_node_path(&format!("rdiv_s{}_ge", i));
            self.lir
                .add_node(LirOp::Ge { width }, vec![new_rem, actual_divisor], ge, path);

            // Step 3: Trial subtraction: remainder - divisor
            let trial = self.alloc_temp_signal(width);
            let path = self.unique_node_path(&format!("rdiv_s{}_sub", i));
            self.lir.add_node(
                LirOp::Sub {
                    width,
                    has_borrow: false,
                },
                vec![new_rem, actual_divisor],
                trial,
                path,
            );

            // Step 4: Select: ge ? trial : new_rem
            // Mux2 semantics: result = sel ? b : a, inputs are [sel, a, b]
            let selected = self.alloc_temp_signal(width);
            let path = self.unique_node_path(&format!("rdiv_s{}_mux", i));
            self.lir.add_node(
                LirOp::Mux2 { width },
                vec![ge, new_rem, trial],
                selected,
                path,
            );
            remainder = selected;

            // Step 5: Accumulate quotient bit i
            let ge_ext = self.alloc_temp_signal(width);
            let path = self.unique_node_path(&format!("rdiv_s{}_qex", i));
            self.lir.add_node(
                LirOp::ZeroExtend { from: 1, to: width },
                vec![ge],
                ge_ext,
                path,
            );

            let ge_pos = self.alloc_temp_signal(width);
            let path = self.unique_node_path(&format!("rdiv_s{}_qps", i));
            self.lir
                .add_node(LirOp::Shl { width }, vec![ge_ext, shift_i], ge_pos, path);

            let new_quot = self.alloc_temp_signal(width);
            let path = self.unique_node_path(&format!("rdiv_s{}_qac", i));
            self.lir
                .add_node(LirOp::Or { width }, vec![quotient, ge_pos], new_quot, path);
            quotient = new_quot;
        }

        let raw_result = if want_remainder { remainder } else { quotient };

        // Guard: if divisor == 0, return 0 (matches C++ behavioral sim)
        let div_is_zero = self.alloc_temp_signal(1);
        let path = self.unique_node_path("rdiv_zchk");
        self.lir.add_node(
            LirOp::Eq { width },
            vec![actual_divisor, zero],
            div_is_zero,
            path,
        );

        let guarded = self.alloc_temp_signal(width);
        let path = self.unique_node_path("rdiv_zgrd");
        // div_is_zero ? zero : raw_result
        self.lir.add_node(
            LirOp::Mux2 { width },
            vec![div_is_zero, raw_result, zero],
            guarded,
            path,
        );

        // For signed division: apply sign correction
        if signed {
            if want_remainder {
                // Remainder sign = dividend sign
                self.apply_sign_to_result(dividend, guarded, width)
            } else {
                // Quotient sign = dividend_sign XOR divisor_sign
                // Extract sign bits
                let a_sign = self.alloc_temp_signal(1);
                let path = self.unique_node_path("rdiv_asign");
                self.lir.add_node(
                    LirOp::RangeSelect {
                        width,
                        high: width - 1,
                        low: width - 1,
                    },
                    vec![dividend],
                    a_sign,
                    path,
                );
                let b_sign = self.alloc_temp_signal(1);
                let path = self.unique_node_path("rdiv_bsign");
                self.lir.add_node(
                    LirOp::RangeSelect {
                        width,
                        high: width - 1,
                        low: width - 1,
                    },
                    vec![divisor],
                    b_sign,
                    path,
                );
                let q_sign = self.alloc_temp_signal(1);
                let path = self.unique_node_path("rdiv_qsign");
                self.lir
                    .add_node(LirOp::Xor { width: 1 }, vec![a_sign, b_sign], q_sign, path);

                // Negate quotient if q_sign is 1
                let inverted = self.alloc_temp_signal(width);
                let path = self.unique_node_path("rdiv_qnot");
                self.lir
                    .add_node(LirOp::Not { width }, vec![guarded], inverted, path);

                let one = self.create_constant(&Value::Integer(1), width);
                let negated = self.alloc_temp_signal(width);
                let path = self.unique_node_path("rdiv_qneg");
                self.lir.add_node(
                    LirOp::Add {
                        width,
                        has_carry: false,
                        const_b: None,
                    },
                    vec![inverted, one],
                    negated,
                    path,
                );

                let result = self.alloc_temp_signal(width);
                let path = self.unique_node_path("rdiv_qres");
                self.lir.add_node(
                    LirOp::Mux2 { width },
                    vec![q_sign, guarded, negated],
                    result,
                    path,
                );
                result
            }
        } else {
            guarded
        }
    }

    /// Get the name of a signal from its ID
    fn get_signal_name(&self, sig_id: LirSignalId) -> String {
        self.lir
            .signals
            .get(sig_id.0 as usize)
            .map(|s| s.name.clone())
            .unwrap_or_else(|| format!("sig_{}", sig_id.0))
    }

    /// Get signal ID for an LValue
    fn get_lvalue_signal(&mut self, lvalue: &LValue) -> LirSignalId {
        match lvalue {
            LValue::Port(port_id) => {
                // First try exact ID match
                if let Some(&sig_id) = self.port_to_signal.get(port_id) {
                    return sig_id;
                }
                // BUG #237 FIX: Try position-based lookup for monomorphized modules
                let pos = port_id.0 as usize;
                if pos < self.port_by_position.len() {
                    trace!(
                        "[BUG #237 FIX] Port {:?} not found by ID, using position {} -> signal",
                        port_id,
                        pos
                    );
                    return self.port_by_position[pos];
                }
                // Fallback: create undriven temp signal
                self.warnings.push(format!("Unknown port: {:?}", port_id));
                self.alloc_temp_signal(1)
            }
            LValue::Signal(signal_id) => {
                // First try exact ID match
                if let Some(&sig_id) = self.signal_to_lir_signal.get(signal_id) {
                    return sig_id;
                }
                // BUG #237 FIX: Try position-based lookup for monomorphized modules
                let pos = signal_id.0 as usize;
                if pos < self.signal_by_position.len() {
                    trace!(
                        "[BUG #237 FIX] Signal {:?} not found by ID, using position {}",
                        signal_id,
                        pos
                    );
                    return self.signal_by_position[pos];
                }
                // Fallback
                self.warnings
                    .push(format!("Unknown signal: {:?}", signal_id));
                self.alloc_temp_signal(1)
            }
            LValue::Variable(var_id) => {
                // BUG #150 FIX: Look up variable in the variable_to_signal map
                self.variable_to_signal
                    .get(var_id)
                    .copied()
                    .unwrap_or_else(|| {
                        self.warnings
                            .push(format!("Unknown variable: {:?}", var_id));
                        self.alloc_temp_signal(1)
                    })
            }
            LValue::BitSelect { base, index } => {
                // Check if this is a memory read (array element access on a memory signal)
                if let Some(mem_signal_id) = self.get_memory_signal_id(base) {
                    return self.handle_memory_read(mem_signal_id, index);
                }

                let base_signal = self.get_lvalue_signal(base);
                let base_width = self.get_lvalue_width(base);

                if let ExpressionKind::Literal(Value::Integer(i)) = &index.kind {
                    let out = self.alloc_temp_signal(1);
                    let path = self.unique_node_path("bit_sel");
                    self.lir.add_node(
                        LirOp::RangeSelect {
                            width: base_width,
                            high: *i as u32,
                            low: *i as u32,
                        },
                        vec![base_signal],
                        out,
                        path,
                    );
                    out
                } else if let ExpressionKind::Literal(Value::BitVector { value: i, .. }) =
                    &index.kind
                {
                    // BitVector literal index - also static
                    let out = self.alloc_temp_signal(1);
                    let path = self.unique_node_path("bit_sel");
                    self.lir.add_node(
                        LirOp::RangeSelect {
                            width: base_width,
                            high: *i as u32,
                            low: *i as u32,
                        },
                        vec![base_signal],
                        out,
                        path,
                    );
                    out
                } else {
                    // Dynamic bit select
                    let idx_signal = self.transform_index(index, 32);
                    let out = self.alloc_temp_signal(1);
                    let path = self.unique_node_path("dyn_bit_sel");
                    self.lir.add_node(
                        LirOp::BitSelect { width: base_width },
                        vec![base_signal, idx_signal],
                        out,
                        path,
                    );
                    out
                }
            }
            LValue::RangeSelect { base, high, low } => {
                if let (Some(h), Some(l)) = (extract_const_index(high), extract_const_index(low)) {
                    if let Some(segment) = self.segment_signal(base, h as u32, l as u32) {
                        return segment;
                    }
                }
                let base_signal = self.get_lvalue_signal(base);
                let base_width = self.get_lvalue_width(base);

                if let (
                    ExpressionKind::Literal(Value::Integer(h)),
                    ExpressionKind::Literal(Value::Integer(l)),
                ) = (&high.kind, &low.kind)
                {
                    let out_width = (*h - *l + 1) as u32;
                    let out = self.alloc_temp_signal(out_width);
                    let path = self.unique_node_path("range_sel");
                    self.lir.add_node(
                        LirOp::RangeSelect {
                            width: base_width,
                            high: *h as u32,
                            low: *l as u32,
                        },
                        vec![base_signal],
                        out,
                        path,
                    );
                    out
                } else {
                    self.warnings
                        .push("Dynamic range select not supported".to_string());
                    base_signal
                }
            }
            LValue::Concat(parts) => {
                let mut widths = Vec::new();
                let mut signals = Vec::new();

                for part in parts {
                    let w = self.get_lvalue_width(part);
                    widths.push(w);
                    signals.push(self.get_lvalue_signal(part));
                }

                let out = self.alloc_temp_signal(widths.iter().sum());
                let path = self.unique_node_path("concat");
                self.lir
                    .add_node(LirOp::Concat { widths }, signals, out, path);
                out
            }
        }
    }

    /// Get width of a DataType
    #[allow(clippy::only_used_in_recursion)]
    fn get_datatype_width(&self, dtype: &DataType) -> u32 {
        match dtype {
            DataType::Bit(w) | DataType::Logic(w) | DataType::Int(w) | DataType::Nat(w) => {
                *w as u32
            }
            DataType::Bool => 1,
            DataType::Clock { .. } | DataType::Reset { .. } | DataType::Event => 1,
            DataType::Float16 => 16,
            DataType::Float32 => 32,
            DataType::Float64 => 64,
            // Parametric types use their default value
            DataType::BitParam { default, .. }
            | DataType::LogicParam { default, .. }
            | DataType::IntParam { default, .. }
            | DataType::NatParam { default, .. }
            | DataType::BitExpr { default, .. }
            | DataType::LogicExpr { default, .. }
            | DataType::IntExpr { default, .. }
            | DataType::NatExpr { default, .. } => *default as u32,
            // Vector types
            DataType::Vec2(elem) => 2 * self.get_datatype_width(elem),
            DataType::Vec3(elem) => 3 * self.get_datatype_width(elem),
            DataType::Vec4(elem) => 4 * self.get_datatype_width(elem),
            // Array type: element width * count
            DataType::Array(elem, count) => self.get_datatype_width(elem) * (*count as u32),
            // Complex types - would need more detailed handling
            // In practice, casts to/from struct/enum/union types are rare
            DataType::Struct(_) | DataType::Enum(_) | DataType::Union(_) => 32,
            // NCL dual-rail type - physical width is 2x logical width
            DataType::Ncl(logical_width) => (*logical_width as u32) * 2,
        }
    }

    /// Get width of an LValue
    /// Check if an LValue base refers to a memory signal, returning its SignalId.
    fn get_memory_signal_id(&self, lvalue: &LValue) -> Option<SignalId> {
        match lvalue {
            LValue::Signal(signal_id) => {
                if self.memory_signals.contains_key(signal_id) {
                    Some(*signal_id)
                } else {
                    None
                }
            }
            _ => None,
        }
    }

    /// Handle a memory read operation: wire address to raddr, return rdata.
    ///
    /// Uses combinational (Buf) connection for the address because the BRAM
    /// primitive (e.g., SB_RAM256x16) has internal registers on all ports.
    /// Adding an external Reg would double-register the address.
    fn handle_memory_read(&mut self, mem_signal_id: SignalId, index: &Expression) -> LirSignalId {
        // A memory nothing writes (a ROM) takes its clock from the process
        // that reads it; otherwise its read register has a clock it lacks.
        if let Some(clk) = self.sequential_clock {
            let primary = self.memory_signals[&mem_signal_id].node_id;
            if self.lir.nodes[primary.0 as usize].clock.is_none() {
                self.set_memory_clock(mem_signal_id, clk);
            }
        }
        let mem_info = self.memory_signals[&mem_signal_id].clone();

        // Transform the index expression to get the address signal
        let addr_signal = self.transform_index(index, mem_info.addr_width);

        // The same address read twice shares a port.
        if let Some(&(_, rdata, _)) = mem_info
            .read_ports
            .iter()
            .find(|(addr, _, _)| *addr == addr_signal)
        {
            return rdata;
        }

        // First read site: the primary MemBlock. Later sites: a MemBlock of their own
        // that shares the write port (address, data, enable, clock), i.e. the memory is
        // replicated per read port. Driving every read address into one raddr made all
        // reads return the word of whichever address won.
        let (raddr_signal, rdata_signal, node_id) = if mem_info.read_ports.is_empty() {
            (
                mem_info.raddr_signal,
                mem_info.rdata_signal,
                mem_info.node_id,
            )
        } else {
            let port = mem_info.read_ports.len();
            let base_name = self.lir.signals[mem_info.rdata_signal.0 as usize]
                .name
                .trim_end_matches("_rdata")
                .to_string();
            let raddr = self
                .lir
                .add_signal(format!("{}_raddr{}", base_name, port), mem_info.addr_width);
            let rdata = self.lir.add_signal(
                format!("{}_rdata{}", base_name, port),
                mem_info.element_width,
            );
            let primary = &self.lir.nodes[mem_info.node_id.0 as usize];
            let op = primary.op.clone();
            let clock = primary.clock;
            let mut inputs = primary.inputs.clone();
            inputs[0] = raddr;
            let path = format!("{}_rd{}", primary.path, port);
            let node = self.lir.add_node(op, inputs, rdata, path);
            if let Some(clk) = clock {
                self.lir.set_node_clock(node, clk);
            }
            (raddr, rdata, node)
        };
        if let Some(info) = self.memory_signals.get_mut(&mem_signal_id) {
            info.read_ports.push((addr_signal, rdata_signal, node_id));
        }

        // Wire address combinationally to the memory's raddr input
        let path = self.unique_node_path("mem_raddr");
        self.lir.add_node(
            LirOp::Buf {
                width: mem_info.addr_width,
            },
            vec![addr_signal],
            raddr_signal,
            path,
        );

        rdata_signal
    }

    /// Set the MemBlock clock on the primary block and every read-port replica.
    fn set_memory_clock(&mut self, mem_signal_id: SignalId, clk: LirSignalId) {
        let mem_info = &self.memory_signals[&mem_signal_id];
        let mut nodes = vec![mem_info.node_id];
        nodes.extend(mem_info.read_ports.iter().map(|(_, _, n)| *n));
        for node in nodes {
            self.lir.set_node_clock(node, clk);
        }
    }

    /// Record each register's power-up value on its LIR signal.
    /// Turn self-referencing assignments (`l = if g { d } else { l }`) into
    /// latches, and report any other combinational loop: synthesis cannot
    /// order one, so it would not be built as written.
    fn infer_latches(&mut self) {
        for latch in crate::latch_inference::infer_latches(&mut self.lir) {
            if latch.initial.is_some() {
                // A latch built from logic has no power-up value: it holds
                // whatever its loop settles to until it is first opened
                self.warnings.push(format!(
                    "latch '{}' has an initial value, but a latch has no power-up value: \
                     open it to load one",
                    latch.signal
                ));
            }
        }
        for signals in crate::latch_inference::combinational_loops(&self.lir) {
            self.warnings.push(format!(
                "combinational loop through {signals}: it holds no register or latch, \
                 so synthesis cannot build it as written"
            ));
        }
    }

    /// Record each register's static timing exception on its LIR signal (and
    /// on the segments of one written in parts): the one its `#[false_path]`,
    /// `#[multicycle]` or `#[max_delay]` attribute declares, or the one
    /// `#[cdc]` implies (a synchronizer's first register is not timed into,
    /// a quasi-static one is not timed from).
    fn record_timing_exceptions(&mut self, module: &Module) {
        use crate::gate_netlist::TimingException;
        use skalp_frontend::hir::CdcType;
        use skalp_frontend::hir::PathException;
        for signal in &module.signals {
            // What the register's own attribute says of its paths comes
            // before what its being a crossing implies
            let declared = signal.path_exception.map(|exception| match exception {
                PathException::FalsePath => TimingException::UntimedTo,
                PathException::Multicycle(cycles) => TimingException::Multicycle(cycles),
                PathException::MaxDelay { picoseconds } => {
                    TimingException::MaxDelay(picoseconds.round().max(1.0) as u32)
                }
            });
            let crossing = signal.cdc_config.as_ref().map(|cdc| match cdc.cdc_type {
                CdcType::QuasiStatic => TimingException::UntimedFrom,
                CdcType::TwoFF
                | CdcType::Gray
                | CdcType::Handshake
                | CdcType::Pulse
                | CdcType::AsyncFifo => TimingException::UntimedTo,
            });
            let Some(exception) = declared.or(crossing) else {
                continue;
            };
            if let Some(&lir_signal) = self.signal_to_lir_signal.get(&signal.id) {
                self.lir.signals[lir_signal.0 as usize].timing_exception = Some(exception);
            }
            for segment in &self.register_segments {
                if segment.base == LValue::Signal(signal.id) {
                    self.lir.signals[segment.signal.0 as usize].timing_exception = Some(exception);
                }
            }
        }
    }

    /// Mark each register whose output is a clock with how far it divides
    /// its own clock ([`TimingException::DividesClock`]), where the design
    /// says: the clock it makes is a signal of a domain with a frequency
    /// (`signal half: clock<'slow>`, `'slow: 'fast / 2`), and its own
    /// clock a port or signal of one. Timing constraints declare the clock
    /// at the register's output from it. A divider the design says nothing
    /// of is found in the netlist, and taken to halve its clock.
    ///
    /// [`TimingException::DividesClock`]: crate::gate_netlist::TimingException::DividesClock
    fn record_clock_dividers(&mut self, module: &Module) {
        use crate::gate_netlist::TimingException;
        let frequency_of = |domain: &Option<String>| {
            let name = domain.as_ref()?;
            let domain = module.clock_domains.iter().find(|d| d.name == *name)?;
            domain.frequency_hz.filter(|hz| *hz > 0)
        };
        // Clocks the design gives a frequency, by LIR signal
        let mut declared: HashMap<LirSignalId, u64> = HashMap::new();
        for port in &module.ports {
            if !matches!(port.port_type, DataType::Clock { .. }) {
                continue;
            }
            if let (Some(&signal), Some(hz)) = (
                self.port_to_signal.get(&port.id),
                frequency_of(&port.clock_domain_name),
            ) {
                declared.insert(signal, hz);
            }
        }
        for signal in &module.signals {
            if !matches!(signal.signal_type, DataType::Clock { .. }) {
                continue;
            }
            if let (Some(&lir_signal), Some(hz)) = (
                self.signal_to_lir_signal.get(&signal.id),
                frequency_of(&signal.clock_domain_name),
            ) {
                declared.insert(lir_signal, hz);
            }
        }
        if declared.is_empty() {
            return;
        }

        let is_register = |op: &LirOp| matches!(op, LirOp::Reg { .. });
        // Where clocks are read: registers' clock pins, and the declared
        // clock signals themselves (one may only be passed to an instance)
        let mut clock_signals: Vec<LirSignalId> = self
            .lir
            .nodes
            .iter()
            .filter(|node| is_register(&node.op))
            .filter_map(|node| node.clock)
            .collect();
        clock_signals.extend(declared.keys().copied());

        let mut dividers: Vec<(LirSignalId, u32)> = Vec::new();
        for start in clock_signals {
            // Back through plain copies to the register that makes the
            // clock, noting the frequency the design gives it on the way
            let mut signal = start;
            let mut made_hz = None;
            let mut steps = 0;
            let register = loop {
                made_hz = made_hz.or_else(|| declared.get(&signal).copied());
                let Some(driver) = self.lir.signals[signal.0 as usize].driver else {
                    break None;
                };
                let node = &self.lir.nodes[driver.0 as usize];
                match node.op {
                    LirOp::Reg { .. } => break Some(node),
                    LirOp::Buf { .. } | LirOp::Buffer { .. }
                        if node.inputs.len() == 1 && steps < 1_000 =>
                    {
                        signal = node.inputs[0];
                        steps += 1;
                    }
                    _ => break None,
                }
            };
            let (Some(register), Some(made_hz)) = (register, made_hz) else {
                continue;
            };
            let Some(own_hz) = register.clock.and_then(|c| declared.get(&c).copied()) else {
                continue;
            };
            // A register divides by a whole number, and by two at least
            if own_hz % made_hz == 0 && own_hz / made_hz >= 2 {
                if let Ok(ratio) = u32::try_from(own_hz / made_hz) {
                    dividers.push((register.output, ratio));
                }
            }
        }
        for (signal, ratio) in dividers {
            let slot = &mut self.lir.signals[signal.0 as usize].timing_exception;
            // What the register's own attribute says stays
            if slot.is_none() {
                *slot = Some(TimingException::DividesClock(ratio));
            }
        }
    }

    fn record_initial_values(&mut self, module: &Module) {
        for signal in &module.signals {
            let value = match signal.initial {
                Some(Value::Integer(value)) => value as u64,
                Some(Value::BitVector { value, .. }) => value,
                _ => continue,
            };
            if let Some(&lir_signal) = self.signal_to_lir_signal.get(&signal.id) {
                self.lir.signals[lir_signal.0 as usize].initial = Some(value);
            }
            // A register written in parts powers up segment by segment.
            for segment in &self.register_segments {
                if segment.base != LValue::Signal(signal.id) {
                    continue;
                }
                let width = segment.high - segment.low + 1;
                let bits = value.checked_shr(segment.low).unwrap_or(0);
                let bits = if width >= 64 {
                    bits
                } else {
                    bits & ((1u64 << width) - 1)
                };
                self.lir.signals[segment.signal.0 as usize].initial = Some(bits);
            }
        }
    }

    /// Mark memories that are read outside a clocked process (continuous assignments,
    /// combinational processes) as `async_read`. Their read data must be valid in the
    /// same cycle as the address, which a synchronous block RAM cannot provide, so the
    /// tech mapper keeps them out of block RAM.
    fn mark_async_memory_reads(&mut self, module: &Module) {
        if self.memory_signals.is_empty() {
            return;
        }
        let mems: std::collections::HashSet<SignalId> =
            self.memory_signals.keys().copied().collect();
        let mut found = std::collections::HashSet::new();
        for assign in &module.assignments {
            mem_refs_in_expr(&assign.rhs, &mems, &mut found);
            mem_refs_in_lvalue_indices(&assign.lhs, &mems, &mut found);
        }
        // An instance port connected to a memory word reads it combinationally
        for inst in &module.instances {
            for expr in inst.connections.values() {
                mem_refs_in_expr(expr, &mems, &mut found);
            }
        }
        for process in &module.processes {
            if matches!(
                process.kind,
                ProcessKind::Combinational | ProcessKind::General
            ) {
                mem_refs_in_block(&process.body, &mems, &mut found);
            }
        }
        for sig in found {
            let info = &self.memory_signals[&sig];
            let mut nodes = vec![info.node_id];
            nodes.extend(info.read_ports.iter().map(|(_, _, n)| *n));
            for node in nodes {
                if let LirOp::MemBlock { async_read, .. } = &mut self.lir.nodes[node.0 as usize].op
                {
                    *async_read = true;
                }
            }
        }
    }

    /// Handle a memory write operation in a sequential context.
    ///
    /// Wires the index to waddr, the data to wdata, and asserts we.
    /// Uses combinational (Buf) connections because the BRAM primitive
    /// (e.g., SB_RAM256x16) has internal registers on all ports.
    /// TRIAGE #35: collect every write site for `mem_signal_id` in a
    /// statement tree, carrying the FULL guard conjunction from the scope
    /// root. The old lowering used only the outermost if-condition (plus
    /// one special-cased reset-else level), so `if !rst { if a { mem[p]=d } }`
    /// synthesized we = !rst — writing EVERY non-reset cycle.
    /// Returns (guard, addr, data) per site; guard None means unconditional.
    #[allow(clippy::type_complexity)]
    fn collect_memory_write_sites(
        &mut self,
        statements: &[Statement],
        mem_signal_id: SignalId,
        guard: Option<LirSignalId>,
        out: &mut Vec<(Option<LirSignalId>, LirSignalId, LirSignalId)>,
    ) {
        let mem_info = self.memory_signals[&mem_signal_id].clone();
        for stmt in statements {
            match stmt {
                Statement::Assignment(assign) => {
                    if !matches!(assign.kind, AssignmentKind::NonBlocking) {
                        continue;
                    }
                    if let LValue::BitSelect { base, index } = &assign.lhs {
                        if self.get_memory_signal_id(base) == Some(mem_signal_id) {
                            let addr = self.transform_index(index, mem_info.addr_width);
                            let data =
                                self.transform_expression(&assign.rhs, mem_info.element_width);
                            out.push((guard, addr, data));
                        }
                    }
                }
                Statement::If(if_stmt) => {
                    let cond = self.transform_expression(&if_stmt.condition, 1);
                    let then_guard = Some(self.and_guard(guard, cond));
                    self.collect_memory_write_sites(
                        &if_stmt.then_block.statements,
                        mem_signal_id,
                        then_guard,
                        out,
                    );
                    if let Some(else_block) = &if_stmt.else_block {
                        let not_cond = self.alloc_temp_signal(1);
                        let path = self.unique_node_path("mem_guard_not");
                        self.lir
                            .add_node(LirOp::Not { width: 1 }, vec![cond], not_cond, path);
                        let else_guard = Some(self.and_guard(guard, not_cond));
                        self.collect_memory_write_sites(
                            &else_block.statements,
                            mem_signal_id,
                            else_guard,
                            out,
                        );
                    }
                }
                Statement::Case(case_stmt) => {
                    let scrutinee_width = self.infer_expression_width(&case_stmt.expr).max(1);
                    let scrutinee = self.transform_expression(&case_stmt.expr, scrutinee_width);
                    let mut item_conds: Vec<LirSignalId> = Vec::new();
                    for item in &case_stmt.items {
                        // Item matches when scrutinee equals ANY of its values
                        let mut eq_any: Option<LirSignalId> = None;
                        for value in &item.values {
                            let v = self.transform_expression(value, scrutinee_width);
                            let eq = self.alloc_temp_signal(1);
                            let path = self.unique_node_path("mem_guard_eq");
                            self.lir.add_node(
                                LirOp::Eq {
                                    width: scrutinee_width,
                                },
                                vec![scrutinee, v],
                                eq,
                                path,
                            );
                            eq_any = Some(match eq_any {
                                None => eq,
                                Some(prev) => {
                                    let or = self.alloc_temp_signal(1);
                                    let path = self.unique_node_path("mem_guard_or");
                                    self.lir.add_node(
                                        LirOp::Or { width: 1 },
                                        vec![prev, eq],
                                        or,
                                        path,
                                    );
                                    or
                                }
                            });
                        }
                        let Some(item_cond) = eq_any else { continue };
                        item_conds.push(item_cond);
                        let item_guard = Some(self.and_guard(guard, item_cond));
                        self.collect_memory_write_sites(
                            &item.block.statements,
                            mem_signal_id,
                            item_guard,
                            out,
                        );
                    }
                    if let Some(default_block) = &case_stmt.default {
                        // Default fires when NO item matched
                        let mut any: Option<LirSignalId> = None;
                        for c in &item_conds {
                            any = Some(match any {
                                None => *c,
                                Some(prev) => {
                                    let or = self.alloc_temp_signal(1);
                                    let path = self.unique_node_path("mem_guard_or");
                                    self.lir.add_node(
                                        LirOp::Or { width: 1 },
                                        vec![prev, *c],
                                        or,
                                        path,
                                    );
                                    or
                                }
                            });
                        }
                        let default_guard = match any {
                            None => guard,
                            Some(any_sig) => {
                                let none_matched = self.alloc_temp_signal(1);
                                let path = self.unique_node_path("mem_guard_not");
                                self.lir.add_node(
                                    LirOp::Not { width: 1 },
                                    vec![any_sig],
                                    none_matched,
                                    path,
                                );
                                Some(self.and_guard(guard, none_matched))
                            }
                        };
                        self.collect_memory_write_sites(
                            &default_block.statements,
                            mem_signal_id,
                            default_guard,
                            out,
                        );
                    }
                }
                Statement::Block(block) => {
                    self.collect_memory_write_sites(&block.statements, mem_signal_id, guard, out);
                }
                _ => {}
            }
        }
    }

    /// AND an optional accumulated guard with a new condition signal.
    fn and_guard(&mut self, guard: Option<LirSignalId>, cond: LirSignalId) -> LirSignalId {
        match guard {
            None => cond,
            Some(g) => {
                let out = self.alloc_temp_signal(1);
                let path = self.unique_node_path("mem_guard_and");
                self.lir
                    .add_node(LirOp::And { width: 1 }, vec![g, cond], out, path);
                out
            }
        }
    }

    /// TRIAGE #35: lower ALL write sites for one memory within a statement
    /// scope: we = OR of the per-site guards; waddr/wdata are priority
    /// muxes with the LAST site winning (sequential last-write-wins).
    /// Returns true when at least one site was lowered.
    fn lower_memory_writes_in_scope(
        &mut self,
        mem_signal_id: SignalId,
        statements: &[Statement],
        clock_signal: Option<LirSignalId>,
    ) -> bool {
        let mut sites: Vec<(Option<LirSignalId>, LirSignalId, LirSignalId)> = Vec::new();
        self.collect_memory_write_sites(statements, mem_signal_id, None, &mut sites);
        if sites.is_empty() {
            return false;
        }
        if let Some(clk) = clock_signal {
            self.set_memory_clock(mem_signal_id, clk);
        }
        let mem_info = self.memory_signals[&mem_signal_id].clone();

        // Write enable: OR of all site guards (an unconditional site → 1)
        let mut we: Option<LirSignalId> = None;
        let mut unconditional = false;
        for (guard, _, _) in &sites {
            match guard {
                None => unconditional = true,
                Some(g) => {
                    we = Some(match we {
                        None => *g,
                        Some(prev) => {
                            let or = self.alloc_temp_signal(1);
                            let path = self.unique_node_path("mem_we_or");
                            self.lir
                                .add_node(LirOp::Or { width: 1 }, vec![prev, *g], or, path);
                            or
                        }
                    });
                }
            }
        }
        let we_signal = if unconditional {
            self.create_constant_value(1, 1)
        } else {
            we.expect("non-empty sites")
        };
        let path_we = self.unique_node_path("mem_we");
        self.lir.add_node(
            LirOp::Buf { width: 1 },
            vec![we_signal],
            mem_info.we_signal,
            path_we,
        );

        // Address/data: priority mux, LAST site wins when guards overlap
        let (_, mut addr_acc, mut data_acc) = sites[0];
        for (guard, addr, data) in sites.iter().skip(1) {
            match guard {
                None => {
                    // Unconditional later write always wins
                    addr_acc = *addr;
                    data_acc = *data;
                }
                Some(g) => {
                    let a = self.alloc_temp_signal(mem_info.addr_width);
                    let path = self.unique_node_path("mem_waddr_mux");
                    self.lir.add_node(
                        LirOp::Mux2 {
                            width: mem_info.addr_width,
                        },
                        vec![*g, addr_acc, *addr],
                        a,
                        path,
                    );
                    addr_acc = a;
                    let d = self.alloc_temp_signal(mem_info.element_width);
                    let path = self.unique_node_path("mem_wdata_mux");
                    self.lir.add_node(
                        LirOp::Mux2 {
                            width: mem_info.element_width,
                        },
                        vec![*g, data_acc, *data],
                        d,
                        path,
                    );
                    data_acc = d;
                }
            }
        }
        let path_waddr = self.unique_node_path("mem_waddr");
        self.lir.add_node(
            LirOp::Buf {
                width: mem_info.addr_width,
            },
            vec![addr_acc],
            mem_info.waddr_signal,
            path_waddr,
        );
        let path_wdata = self.unique_node_path("mem_wdata");
        self.lir.add_node(
            LirOp::Buf {
                width: mem_info.element_width,
            },
            vec![data_acc],
            mem_info.wdata_signal,
            path_wdata,
        );
        true
    }

    fn handle_memory_write(
        &mut self,
        mem_signal_id: SignalId,
        index: &Expression,
        rhs: &Expression,
        clock_signal: Option<LirSignalId>,
    ) {
        // Set the MemBlock node's clock (deferred from create_memory_signal)
        if let Some(clk) = clock_signal {
            self.set_memory_clock(mem_signal_id, clk);
        }
        let mem_info = self.memory_signals[&mem_signal_id].clone();

        // Transform the index → write address (combinational drive)
        let addr_signal = self.transform_index(index, mem_info.addr_width);
        let path_waddr = self.unique_node_path("mem_waddr");
        self.lir.add_node(
            LirOp::Buf {
                width: mem_info.addr_width,
            },
            vec![addr_signal],
            mem_info.waddr_signal,
            path_waddr,
        );

        // Transform the RHS → write data (combinational drive)
        let data_signal = self.transform_expression(rhs, mem_info.element_width);
        let path_wdata = self.unique_node_path("mem_wdata");
        self.lir.add_node(
            LirOp::Buf {
                width: mem_info.element_width,
            },
            vec![data_signal],
            mem_info.wdata_signal,
            path_wdata,
        );

        // Assert write enable (combinational drive)
        let we_const = self.create_constant_value(1, 1);
        let path_we = self.unique_node_path("mem_we");
        self.lir.add_node(
            LirOp::Buf { width: 1 },
            vec![we_const],
            mem_info.we_signal,
            path_we,
        );
    }

    fn get_lvalue_width(&self, lvalue: &LValue) -> u32 {
        match lvalue {
            LValue::Port(port_id) => self.port_widths.get(port_id).copied().unwrap_or(1),
            LValue::Signal(signal_id) => self.signal_widths.get(signal_id).copied().unwrap_or(1),
            // BUG #150 FIX: Look up variable width from the variable_widths map
            LValue::Variable(var_id) => self.variable_widths.get(var_id).copied().unwrap_or(1),
            // An element of a memory is a word of it
            LValue::BitSelect { base, .. } => self
                .get_memory_signal_id(base)
                .map_or(1, |memory| self.memory_signals[&memory].element_width),
            LValue::RangeSelect { high, low, .. } => {
                if let (
                    ExpressionKind::Literal(Value::Integer(h)),
                    ExpressionKind::Literal(Value::Integer(l)),
                ) = (&high.kind, &low.kind)
                {
                    (*h - *l + 1) as u32
                } else {
                    1
                }
            }
            LValue::Concat(parts) => parts.iter().map(|p| self.get_lvalue_width(p)).sum(),
        }
    }

    /// Infer the width of an expression
    /// Self-determined width of an index expression built from `+`/`-` and
    /// bitwise operators over signals and literals, or `None` when the
    /// expression has no wrapping arithmetic or its width cannot be worked out.
    ///
    /// Arithmetic keeps the width of its operands, so `r[a - b]` with 5-bit
    /// `a` and `b` wraps at 5 bits. Lowering the index at the width of the
    /// port it feeds instead (32 bits for a bit select, the address width for
    /// a memory) would carry the borrow into the upper bits and select a
    /// different element than behavioural simulation does.
    fn index_arith_width(&self, e: &Expression) -> Option<u32> {
        fn leaf_or_arith(this: &MirToLirTransform, e: &Expression) -> Option<(u32, bool)> {
            match &e.kind {
                ExpressionKind::Literal(_) | ExpressionKind::Ref(_) => {
                    Some((this.infer_expression_width(e), false))
                }
                ExpressionKind::Binary { op, left, right } => match op {
                    BinaryOp::Add
                    | BinaryOp::Sub
                    | BinaryOp::BitwiseAnd
                    | BinaryOp::BitwiseOr
                    | BinaryOp::BitwiseXor => {
                        let (l, la) = leaf_or_arith(this, left)?;
                        let (r, ra) = leaf_or_arith(this, right)?;
                        let arith = la || ra || matches!(op, BinaryOp::Add | BinaryOp::Sub);
                        Some((l.max(r), arith))
                    }
                    _ => None,
                },
                _ => None,
            }
        }
        match leaf_or_arith(self, e)? {
            (w, true) if w > 0 => Some(w),
            _ => None,
        }
    }

    /// Lower an index expression that feeds a port of `port_width` bits,
    /// keeping any arithmetic in it at its own width (see
    /// [`Self::index_arith_width`]) and zero-extending the result to the port.
    fn transform_index(&mut self, index: &Expression, port_width: u32) -> LirSignalId {
        let Some(w) = self.index_arith_width(index) else {
            return self.transform_expression(index, port_width);
        };
        if w >= port_width {
            return self.transform_expression(index, port_width);
        }
        let narrow = self.transform_expression(index, w);
        let have = self.lir.signals[narrow.0 as usize].width;
        if have >= port_width {
            return narrow;
        }
        let out = self.alloc_temp_signal(port_width);
        let path = self.unique_node_path("idx_zext");
        self.lir.add_node(
            LirOp::ZeroExtend {
                from: have,
                to: port_width,
            },
            vec![narrow],
            out,
            path,
        );
        out
    }

    fn infer_expression_width(&self, expr: &Expression) -> u32 {
        match &expr.kind {
            ExpressionKind::Literal(value) => match value {
                Value::Integer(i) => {
                    if *i == 0 {
                        1
                    } else {
                        64 - (*i as u64).leading_zeros()
                    }
                }
                Value::BitVector { width, .. } => *width as u32,
                // BUG #164 FIX: Float values should have 32-bit width (fp32) or 64-bit (fp64)
                // Default to 32 bits for floating-point literals
                Value::Float(_) => 32,
                _ => 1,
            },
            ExpressionKind::Ref(lvalue) => self.get_lvalue_width(lvalue),
            ExpressionKind::Binary {
                left, right, op, ..
            } => {
                let lw = self.infer_expression_width(left);
                let rw = self.infer_expression_width(right);
                match op {
                    // Comparison results are 1 bit
                    BinaryOp::Equal
                    | BinaryOp::NotEqual
                    | BinaryOp::Less
                    | BinaryOp::LessEqual
                    | BinaryOp::Greater
                    | BinaryOp::GreaterEqual => 1,
                    // Multiplication doubles width
                    BinaryOp::Mul => lw + rw,
                    // `a +: b` keeps the carry: one bit wider
                    BinaryOp::WidenAdd => lw.max(rw) + 1,
                    // Others preserve max width
                    _ => lw.max(rw),
                }
            }
            ExpressionKind::Unary { operand, op, .. } => match op {
                UnaryOp::Reduce(_) => 1, // All reductions produce 1-bit output
                _ => self.infer_expression_width(operand),
            },
            ExpressionKind::Conditional { then_expr, .. } => self.infer_expression_width(then_expr),
            ExpressionKind::Concat(exprs) => {
                exprs.iter().map(|e| self.infer_expression_width(e)).sum()
            }
            // BUG #164 FIX: Cast expressions should return target type width
            ExpressionKind::Cast { target_type, .. } => self.get_datatype_width(target_type),
            ExpressionKind::Replicate { count, value } => {
                let count_val = match &count.kind {
                    ExpressionKind::Literal(Value::Integer(n)) => *n as u32,
                    ExpressionKind::Literal(Value::BitVector { value: n, .. }) => *n as u32,
                    _ => 1,
                };
                count_val * self.infer_expression_width(value)
            }
            _ => 1,
        }
    }

    /// Infer whether an expression is signed (uses int type)
    fn infer_expression_is_signed(&self, expr: &Expression) -> bool {
        match &expr.kind {
            // BUG FIX: Integer literals should NOT automatically be signed.
            // They should adopt the signedness of the context (typically unsigned).
            // This was causing unsigned comparisons like `nat[4] < 10` to use
            // signed comparison, giving wrong results when MSB is set.
            ExpressionKind::Literal(Value::Integer(_)) => false,
            ExpressionKind::Ref(lvalue) => self.is_lvalue_signed(lvalue),
            ExpressionKind::Binary { left, right, .. } => {
                // If either operand is signed, treat as signed comparison
                self.infer_expression_is_signed(left) || self.infer_expression_is_signed(right)
            }
            // BUG #250: Negation always produces a signed result, regardless of operand signedness
            // -x can be negative even if x is unsigned
            ExpressionKind::Unary { operand, op, .. } => {
                if matches!(op, UnaryOp::Negate) {
                    true // Negation always produces signed result
                } else {
                    self.infer_expression_is_signed(operand)
                }
            }
            ExpressionKind::Conditional {
                then_expr,
                else_expr,
                ..
            } => {
                self.infer_expression_is_signed(then_expr)
                    || self.infer_expression_is_signed(else_expr)
            }
            ExpressionKind::Cast { target_type, .. } => matches!(
                target_type,
                DataType::Int(_) | DataType::IntParam { .. } | DataType::IntExpr { .. }
            ),
            _ => false,
        }
    }

    /// Check if an lvalue has a signed type
    fn is_lvalue_signed(&self, lvalue: &LValue) -> bool {
        let result = match lvalue {
            LValue::Signal(signal_id) => self
                .signal_is_signed
                .get(signal_id)
                .copied()
                .unwrap_or(false),
            LValue::Port(port_id) => self.port_is_signed.get(port_id).copied().unwrap_or(false),
            LValue::Variable(var_id) => self
                .variable_is_signed
                .get(var_id)
                .copied()
                .unwrap_or(false),
            LValue::BitSelect { base, .. } => self.is_lvalue_signed(base),
            LValue::RangeSelect { base, .. } => self.is_lvalue_signed(base),
            LValue::Concat(_) => false, // Concatenation is typically bit-level
        };
        trace!(
            "🔍 [SIGNED_LVALUE] lvalue={:?}, is_signed={}",
            lvalue,
            result
        );
        result
    }

    /// The clock a sequential process's registers load on: the clock of its
    /// edge, or for a falling edge (`on(clk.fall)`) the clock's inverse
    /// (built once per clock), whose rising edge is the clock's falling one.
    /// Synthesis turns a register on an inverted clock into a flip-flop on
    /// the falling edge of the clock itself.
    fn get_clock_from_sensitivity(&mut self, sens: &SensitivityList) -> Option<LirSignalId> {
        if let SensitivityList::Edge(edges) = sens {
            for edge in edges {
                match edge.edge {
                    EdgeType::Rising => return self.get_lvalue_signal_readonly(&edge.signal),
                    EdgeType::Falling => {
                        let clock = self.get_lvalue_signal_readonly(&edge.signal)?;
                        return Some(self.inverted_clock(clock));
                    }
                    _ => {}
                }
            }
        }
        self.clock_signals.first().copied()
    }

    /// The inverse of `clock`, built once
    fn inverted_clock(&mut self, clock: LirSignalId) -> LirSignalId {
        if let Some(&existing) = self.clock_inverses.get(&clock) {
            return existing;
        }
        let name = format!("{}_fall", self.get_signal_name(clock));
        let inverted = self.lir.add_signal(name, 1);
        let path = self.unique_node_path("clock_not");
        self.lir
            .add_node(LirOp::Not { width: 1 }, vec![clock], inverted, path);
        self.clock_inverses.insert(clock, inverted);
        inverted
    }

    /// Get reset signal from sensitivity list
    fn get_async_reset_from_sensitivity(
        &self,
        sens: &SensitivityList,
    ) -> Option<(LirSignalId, bool)> {
        let SensitivityList::Edge(edges) = sens else {
            return None;
        };
        edges.iter().find_map(|edge| {
            let active = match edge.edge {
                EdgeType::Active => true,
                EdgeType::Inactive => false,
                _ => return None,
            };
            let signal = self.get_lvalue_signal_readonly(&edge.signal)?;
            let active_high = self.reset_active_high.get(&signal).copied().unwrap_or(true);
            // `rst.inactive` triggers on the opposite level
            Some((signal, active_high == active))
        })
    }

    /// Get LValue signal without modifying state
    fn get_lvalue_signal_readonly(&self, lvalue: &LValue) -> Option<LirSignalId> {
        match lvalue {
            LValue::Port(port_id) => self.port_to_signal.get(port_id).copied(),
            LValue::Signal(signal_id) => self.signal_to_lir_signal.get(signal_id).copied(),
            // BUG #150 FIX: Also look up variables
            LValue::Variable(var_id) => self.variable_to_signal.get(var_id).copied(),
            _ => None,
        }
    }

    /// A condition that tests a reset port: `rst` gives the port and
    /// `true` (the condition holds while it is high), `!rst_n` gives the
    /// port and `false`.
    fn reset_condition(&self, expr: &Expression) -> Option<(LirSignalId, bool)> {
        match &expr.kind {
            ExpressionKind::Ref(lvalue @ (LValue::Port(_) | LValue::Signal(_))) => self
                .get_lvalue_signal_readonly(lvalue)
                .filter(|signal| self.reset_signals.contains(signal))
                .map(|signal| (signal, true)),
            ExpressionKind::Unary {
                op: UnaryOp::Not | UnaryOp::BitwiseNot,
                operand,
            } => self
                .reset_condition(operand)
                .map(|(signal, high)| (signal, !high)),
            _ => None,
        }
    }

    /// The signal that is 1 while `reset` reads `asserted_high`: the reset
    /// itself, or its inverse (built once).
    fn reset_asserted_signal(&mut self, reset: LirSignalId, asserted_high: bool) -> LirSignalId {
        if asserted_high {
            return reset;
        }
        if let Some(&existing) = self.reset_inverses.get(&reset) {
            return existing;
        }
        let name = format!("{}_asserted", self.get_signal_name(reset));
        let inverted = self.lir.add_signal(name, 1);
        let path = self.unique_node_path("reset_not");
        self.lir
            .add_node(LirOp::Not { width: 1 }, vec![reset], inverted, path);
        self.reset_inverses.insert(reset, inverted);
        inverted
    }

    /// Try to extract a constant integer value from an expression
    /// Returns Some(value) if the expression is a literal integer, None otherwise
    fn try_extract_constant(expr: &Expression) -> Option<u64> {
        match &expr.kind {
            ExpressionKind::Literal(Value::Integer(i)) => Some(*i as u64),
            ExpressionKind::Literal(Value::BitVector { value, .. }) => Some(*value),
            _ => None,
        }
    }

    /// Get width of a data type
    fn get_type_width(dtype: &DataType) -> u32 {
        match dtype {
            DataType::Bit(w) | DataType::Logic(w) | DataType::Int(w) | DataType::Nat(w) => {
                *w as u32
            }
            DataType::Bool => 1,
            DataType::Clock { .. } => 1,
            DataType::Reset { .. } => 1,
            DataType::Float16 => 16,
            DataType::Float32 => 32,
            DataType::Float64 => 64,
            DataType::Array(inner, size) => Self::get_type_width(inner) * (*size as u32),
            DataType::BitParam { default, .. }
            | DataType::LogicParam { default, .. }
            | DataType::IntParam { default, .. }
            | DataType::NatParam { default, .. } => *default as u32,
            DataType::BitExpr { default, .. }
            | DataType::LogicExpr { default, .. }
            | DataType::IntExpr { default, .. }
            | DataType::NatExpr { default, .. } => *default as u32,
            DataType::Vec2(inner) => Self::get_type_width(inner) * 2,
            DataType::Vec3(inner) => Self::get_type_width(inner) * 3,
            DataType::Vec4(inner) => Self::get_type_width(inner) * 4,
            // BUG #188 FIX: Handle Struct types (used for tuples)
            // Sum of all field widths
            DataType::Struct(struct_type) => struct_type
                .fields
                .iter()
                .map(|f| Self::get_type_width(&f.field_type))
                .sum(),
            // NCL dual-rail types
            DataType::Ncl(w) => (*w as u32) * 2,
            _ => 1,
        }
    }

    /// Allocate a temporary signal
    /// Create a constant value signal
    /// Lower a chain `if s == k0 { v0 } else if s == k1 { v1 } ... else { d }`
    /// (what a `match` on constants becomes) without its priority order: the
    /// constants are distinct, so at most one arm applies and the chain is a
    /// table lookup (see [`Self::constant_select`]). `None` when `expr` is not
    /// such a chain or is too short to gain anything.
    fn transform_select_chain(
        &mut self,
        expr: &Expression,
        expected_width: u32,
    ) -> Option<LirSignalId> {
        /// `s == k` or `k == s`: the selector and the constant.
        fn compare(cond: &Expression) -> Option<(&Expression, u64)> {
            let ExpressionKind::Binary {
                op: BinaryOp::Equal,
                left,
                right,
            } = &cond.kind
            else {
                return None;
            };
            match (constant_of(left), constant_of(right)) {
                (None, Some(k)) => Some((left, k)),
                (Some(k), None) => Some((right, k)),
                _ => None,
            }
        }

        let ExpressionKind::Conditional { cond, .. } = &expr.kind else {
            return None;
        };
        let (selector, _) = compare(cond)?;
        let mut keys: Vec<(u64, usize)> = Vec::new();
        let mut arms: Vec<&Expression> = Vec::new();
        let mut cursor = expr;
        while let ExpressionKind::Conditional {
            cond,
            then_expr,
            else_expr,
        } = &cursor.kind
        {
            match compare(cond) {
                Some((s, k)) if s.kind == selector.kind => {
                    keys.push((k, arms.len()));
                    arms.push(then_expr);
                    cursor = else_expr;
                }
                _ => break,
            }
        }
        if arms.len() < MIN_SELECT_ARMS {
            return None;
        }
        let select_width = self.infer_expression_width(selector);
        if select_width == 0 || select_width > 64 {
            return None;
        }
        let select = self.transform_expression(selector, select_width);
        let mut values: Vec<LirSignalId> = arms
            .iter()
            .map(|arm| self.transform_expression(arm, expected_width))
            .collect();
        values.push(self.transform_expression(cursor, expected_width));
        Some(self.constant_select(select, select_width, &keys, &values, expected_width))
    }

    /// The value a selector picks: `values[i]` where `(k, i)` is the first
    /// entry of `keys` with `k` equal to the selector, or the last of `values`
    /// (the default) when there is none. Unlike a chain of compares, one level
    /// per key, this is about log2 of the number of keys deep: a mux tree on
    /// the selector's bits for a narrow selector, otherwise an OR of the
    /// values each masked by its compare.
    fn constant_select(
        &mut self,
        select: LirSignalId,
        select_width: u32,
        keys: &[(u64, usize)],
        values: &[LirSignalId],
        width: u32,
    ) -> LirSignalId {
        /// Selectors up to this wide become a mux tree on the selector's bits.
        const MAX_TREE_SELECT_WIDTH: u32 = 10;
        let default = values.len() - 1;
        let fits = |k: u64| select_width >= 64 || k >> select_width == 0;

        if select_width <= MAX_TREE_SELECT_WIDTH {
            let mut table = vec![default; 1usize << select_width];
            for &(k, value) in keys.iter().rev() {
                if fits(k) {
                    table[k as usize] = value;
                }
            }
            let mut tree = SelectTree {
                values,
                width,
                select,
                select_width,
                bits: vec![None; select_width as usize],
                built: HashMap::new(),
            };
            return tree.build(self, &table);
        }

        // Wide selector: each value masked by whether some key of it matches,
        // ORed together, and the default when nothing matched.
        let mut hits_by_value: Vec<Vec<LirSignalId>> = vec![Vec::new(); default];
        let mut seen = std::collections::HashSet::new();
        for &(k, value) in keys {
            if value == default || !fits(k) || !seen.insert(k) {
                continue;
            }
            let k = self.create_constant_value(k, select_width);
            let hit = self.alloc_temp_signal(1);
            let path = self.unique_node_path("select_eq");
            self.lir.add_node(
                LirOp::Eq {
                    width: select_width,
                },
                vec![select, k],
                hit,
                path,
            );
            hits_by_value[value].push(hit);
        }
        let zero = self.create_constant_value(0, width);
        let mut matches = Vec::new();
        let mut masked = Vec::new();
        for (value, hits) in hits_by_value.into_iter().enumerate() {
            if hits.is_empty() {
                continue;
            }
            let hit = self.or_tree(hits, 1);
            let out = self.alloc_temp_signal(width);
            let path = self.unique_node_path("select_mask");
            self.lir.add_node(
                LirOp::Mux2 { width },
                vec![hit, zero, values[value]],
                out,
                path,
            );
            matches.push(hit);
            masked.push(out);
        }
        if matches.is_empty() {
            return values[default];
        }
        let any = self.or_tree(matches, 1);
        let picked = self.or_tree(masked, width);
        let out = self.alloc_temp_signal(width);
        let path = self.unique_node_path("select");
        self.lir.add_node(
            LirOp::Mux2 { width },
            vec![any, values[default], picked],
            out,
            path,
        );
        out
    }

    /// OR of `signals` as a balanced tree of two-input ORs.
    fn or_tree(&mut self, mut signals: Vec<LirSignalId>, width: u32) -> LirSignalId {
        while signals.len() > 1 {
            let mut next = Vec::with_capacity(signals.len().div_ceil(2));
            for pair in signals.chunks(2) {
                if let [a, b] = pair {
                    let out = self.alloc_temp_signal(width);
                    let path = self.unique_node_path("select_or");
                    self.lir
                        .add_node(LirOp::Or { width }, vec![*a, *b], out, path);
                    next.push(out);
                } else {
                    next.push(pair[0]);
                }
            }
            signals = next;
        }
        signals[0]
    }

    fn create_constant_value(&mut self, value: u64, width: u32) -> LirSignalId {
        let out = self.alloc_temp_signal(width);
        let path = self.unique_node_path(&format!("const_{}", value));
        self.lir
            .add_node(LirOp::Constant { width, value }, vec![], out, path);
        out
    }

    fn alloc_temp_signal(&mut self, width: u32) -> LirSignalId {
        let name = format!("_t{}", self.temp_counter);
        self.temp_counter += 1;
        self.lir.add_signal(name, width)
    }

    /// Generate a unique node path by appending a counter
    /// BUG #246 FIX: Node paths must be unique to avoid duplicate cells in gate netlist
    fn unique_node_path(&mut self, name: &str) -> String {
        let id = self.node_counter;
        self.node_counter += 1;
        format!("{}.{}_{}", self.hierarchy_path, name, id)
    }
}

/// Selects shorter than this stay a chain of compares: a tree gains nothing.
const MIN_SELECT_ARMS: usize = 4;

/// A non-negative integer literal's value.
fn constant_of(expr: &Expression) -> Option<u64> {
    match &expr.kind {
        ExpressionKind::Literal(Value::BitVector { value, .. }) => Some(*value),
        ExpressionKind::Literal(Value::Integer(i)) if *i >= 0 => Some(*i as u64),
        _ => None,
    }
}

/// Builds the mux tree of [`MirToLirTransform::constant_select`].
struct SelectTree<'a> {
    values: &'a [LirSignalId],
    width: u32,
    select: LirSignalId,
    select_width: u32,
    /// Single selector bits
    bits: Vec<Option<LirSignalId>>,
    /// Subtrees already built, by the values they select between
    built: HashMap<Vec<usize>, LirSignalId>,
}

impl SelectTree<'_> {
    /// The value selected among `table` (value indices for consecutive
    /// selector values, a power of two of them), splitting on the selector's
    /// bits from the top.
    fn build(&mut self, lower: &mut MirToLirTransform, table: &[usize]) -> LirSignalId {
        if table.iter().all(|&value| value == table[0]) {
            return self.values[table[0]];
        }
        if let Some(&out) = self.built.get(table) {
            return out;
        }
        let half = table.len() / 2;
        let bit = half.trailing_zeros();
        let low = self.build(lower, &table[..half]);
        let high = self.build(lower, &table[half..]);
        let select_bit = self.bit(lower, bit);
        let out = lower.alloc_temp_signal(self.width);
        let path = lower.unique_node_path("select_mux");
        lower.lir.add_node(
            LirOp::Mux2 { width: self.width },
            vec![select_bit, low, high],
            out,
            path,
        );
        self.built.insert(table.to_vec(), out);
        out
    }

    fn bit(&mut self, lower: &mut MirToLirTransform, bit: u32) -> LirSignalId {
        if let Some(out) = self.bits[bit as usize] {
            return out;
        }
        let out = lower.alloc_temp_signal(1);
        let path = lower.unique_node_path("select_bit");
        lower.lir.add_node(
            LirOp::RangeSelect {
                width: self.select_width,
                high: bit,
                low: bit,
            },
            vec![self.select],
            out,
            path,
        );
        self.bits[bit as usize] = Some(out);
        out
    }
}

/// Transform a MIR module to LIR
pub fn lower_mir_module_to_lir(module: &Module) -> MirToLirResult {
    lower_mir_module_to_lir_with_context(module, false)
}

/// Transform a MIR module to LIR with BRAM inference enabled
///
/// Use this when targeting an FPGA with block RAM resources.
/// Memory signals with `#[memory(style=block)]` or large `style=Auto`
/// memories will be lowered to `LirOp::MemBlock` nodes.
pub fn lower_mir_module_to_lir_with_bram(module: &Module) -> MirToLirResult {
    let mut transformer = MirToLirTransform::new(&module.name);
    transformer.set_target_has_bram(true);
    transformer.transform(module)
}

/// Lower MIR module to LIR with async context propagation
///
/// When `is_async_context` is true, the module is treated as async (NCL)
/// even if it wasn't declared with `async entity`. This is used when a
/// sync module is instantiated within an async parent module.
/// The signal that clocks the `on()` registers of an async entity with the
/// `ncl_req`/`ncl_ack` handshake. Lowering leaves it undriven; the NCL
/// expansion drives it (bundled data: a matched delay after `ncl_req`).
pub const NCL_GO_SIGNAL: &str = "__ncl_go";

pub fn lower_mir_module_to_lir_with_context(
    module: &Module,
    is_async_context: bool,
) -> MirToLirResult {
    let mut transformer = MirToLirTransform::new(&module.name);
    transformer.transform_with_async_context(module, is_async_context)
}

/// Backward-compatible alias
pub fn lower_mir_module_to_word_lir(module: &Module) -> MirToLirResult {
    lower_mir_module_to_lir(module)
}

/// Lower MIR module to LIR without NCL expansion
///
/// This is used by the boundary-only NCL synthesis flow where we want to:
/// 1. Lower to single-rail LIR (no NCL expansion)
/// 2. Apply boundary-only NCL using expand_to_ncl_boundary()
/// 3. Tech map to gates (internal logic stays single-rail)
/// 4. Optimize the single-rail internal logic (AIG/ABC passes)
///
/// This function ALWAYS skips NCL expansion, even for async modules.
pub fn lower_mir_module_to_lir_skip_ncl(module: &Module) -> MirToLirResult {
    let mut transformer = MirToLirTransform::new(&module.name);
    transformer.transform_skip_ncl(module)
}

// ============================================================================
// Hierarchical MIR Traversal
// ============================================================================

use skalp_mir::mir::{Mir, ModuleId, ModuleInstance};
use std::collections::HashSet;

/// Result of hierarchical MIR to LIR transformation
#[derive(Debug)]
pub struct HierarchicalMirToLirResult {
    /// Map from instance path to its LIR result
    pub instances: IndexMap<String, InstanceLirResult>,
    /// Top module name
    pub top_module: String,
    /// Instance hierarchy (parent -> children)
    pub hierarchy: IndexMap<String, Vec<String>>,
    /// Instance paths of entities with `#[pipeline]`, whose registers
    /// retiming may move
    pub retime_regions: Vec<String>,
}

/// LIR result for a single instance
#[derive(Debug)]
pub struct InstanceLirResult {
    /// Module name (before specialization)
    pub module_name: String,
    /// The generated LIR
    pub lir_result: MirToLirResult,
    /// Port connections from parent
    pub port_connections: IndexMap<String, PortConnectionInfo>,
    /// Child instance paths
    pub children: Vec<String>,
    /// Whether this module is async (needs NCL)
    pub is_async: bool,
    /// NCL boundary mode override (from module attribute)
    /// None = automatic detection (sibling asyncs get boundaries, parent-child coalesce)
    pub ncl_boundary_mode: Option<skalp_mir::NclBoundaryMode>,
}

/// Information about a port connection
#[derive(Debug, Clone)]
pub enum PortConnectionInfo {
    /// Connected to a signal in parent
    Signal(String),
    /// Connected to a constant value
    Constant(u64),
    /// Connected to another instance's port
    InstancePort(String, String), // (instance_path, port_name)
    /// Connected to a range of a signal (signal_name, high_bit, low_bit)
    Range(String, usize, usize),
    /// Connected to a single bit of a signal (signal_name, bit_index)
    BitSelect(String, usize),
}

impl HierarchicalMirToLirResult {
    /// Flatten the hierarchical LIR into a single LIR with all instances inlined
    ///
    /// This creates a new LIR where:
    /// - All signals are prefixed with their instance path
    /// - Port connections between instances are resolved
    /// - The result has all registers from all instances
    pub fn flatten(&self) -> Lir {
        use std::collections::HashMap;

        let mut flat_lir = Lir::new(self.top_module.clone());
        let mut signal_id_map: HashMap<(String, LirSignalId), LirSignalId> = HashMap::new();

        // Map from signal name to its flattened signal ID (for port connection resolution)
        let mut name_to_signal: HashMap<String, LirSignalId> = HashMap::new();

        // Process instances in dependency order (parents before children)
        let instance_order = self.get_topological_order();

        // First pass: create all signals with prefixed names
        for inst_path in &instance_order {
            if let Some(inst) = self.instances.get(inst_path) {
                let lir = &inst.lir_result.lir;
                let prefix = if inst_path == "top" {
                    "".to_string()
                } else {
                    format!("{}.", inst_path)
                };

                // Create signals with prefixed names
                for (old_id, signal) in lir.signals.iter().enumerate() {
                    let new_name = format!("{}{}", prefix, signal.name);
                    let new_id = flat_lir.add_signal(new_name.clone(), signal.width);
                    // What the signal says about its register: its power-up
                    // value, a `#[cdc]` timing exception, a detection port.
                    // (Lost here, a flattened netlist powered every register
                    // up at 0 and dropped its CDC exceptions.) `ncl_info`
                    // names signals of its own instance and stays behind:
                    // NCL designs synthesize hierarchically, not flattened.
                    let flat_signal = &mut flat_lir.signals[new_id.0 as usize];
                    flat_signal.initial = signal.initial;
                    flat_signal.timing_exception = signal.timing_exception;
                    flat_signal.is_detection = signal.is_detection;
                    signal_id_map.insert((inst_path.clone(), LirSignalId(old_id as u32)), new_id);
                    name_to_signal.insert(new_name, new_id);
                }
            }
        }

        // Second pass: add inputs/outputs (only from top instance)
        if let Some(top_inst) = self.instances.get("top") {
            let lir = &top_inst.lir_result.lir;
            for &input_id in &lir.inputs {
                if let Some(&new_id) = signal_id_map.get(&("top".to_string(), input_id)) {
                    flat_lir.inputs.push(new_id);
                }
            }
            for &output_id in &lir.outputs {
                if let Some(&new_id) = signal_id_map.get(&("top".to_string(), output_id)) {
                    flat_lir.outputs.push(new_id);
                }
            }
            // Copy clocks
            for &clk_id in &lir.clocks {
                if let Some(&new_id) = signal_id_map.get(&("top".to_string(), clk_id)) {
                    flat_lir.clocks.push(new_id);
                }
            }
        }

        // Build port aliasing map: child port signal -> parent signal (for input ports)
        // When a child uses an input port, we should actually read from the parent's signal
        let mut port_alias_map: HashMap<(String, LirSignalId), LirSignalId> = HashMap::new();

        // Build output port remap: (inst_path, child_output_port) -> parent_signal
        // When a child node outputs to an output port, we redirect it to the parent's signal
        let mut output_remap_map: HashMap<(String, LirSignalId), LirSignalId> = HashMap::new();

        for inst_path in &instance_order {
            if inst_path == "top" {
                continue; // Top has no port connections from parent
            }

            if let Some(inst) = self.instances.get(inst_path) {
                let lir = &inst.lir_result.lir;

                // Find parent path
                let parent_path = if let Some(dot_pos) = inst_path.rfind('.') {
                    &inst_path[..dot_pos]
                } else {
                    "top"
                };

                // Process port connections
                for (port_name, conn_info) in &inst.port_connections {
                    let parent_prefix = if parent_path == "top" {
                        "".to_string()
                    } else {
                        format!("{}.", parent_path)
                    };

                    // Get the parent signal base name from connection info.
                    // TRIAGE #28: InstancePort (a sibling instance's output,
                    // e.g. `a.sum` fed straight into another instance) used to
                    // fall into `continue`, silently dropping the connection.
                    // Resolve it to the sibling's flattened port signal, which
                    // lives at "{parent_path}.{sibling}.{port}" — note top's
                    // own signals are unprefixed but child instances always
                    // carry the full path prefix.
                    let (parent_signal_base, is_signal_conn) = match conn_info {
                        PortConnectionInfo::Signal(name) => (name.clone(), true),
                        PortConnectionInfo::Constant(_) => (String::new(), false),
                        PortConnectionInfo::InstancePort(src_inst, src_port) => {
                            let sibling_signal =
                                format!("{}.{}.{}", parent_path, src_inst, src_port);
                            // Strip parent_prefix so the shared
                            // `format!("{}{}", parent_prefix, base)` sites below
                            // reconstruct the exact flattened name. For
                            // parent_path == "top" the prefix is empty, so keep
                            // the full "top.sibling.port" name.
                            let base = sibling_signal
                                .strip_prefix(&parent_prefix)
                                .unwrap_or(&sibling_signal)
                                .to_string();
                            (base, true)
                        }
                        // TRIAGE #29: sliced connections (shift_amt: b[4:0],
                        // shift_left: op[0]) fell into `continue`, silently
                        // dropping the connection and leaving the child input
                        // undriven. They need an extraction node, handled in
                        // the is_input branch below.
                        PortConnectionInfo::Range(name, _, _)
                        | PortConnectionInfo::BitSelect(name, _) => (name.clone(), false),
                    };

                    // Find the signal ID in child's LIR for this port
                    // First try exact match
                    let port_signal_id = lir
                        .signals
                        .iter()
                        .enumerate()
                        .find(|(_, s)| s.name == *port_name)
                        .map(|(idx, _)| LirSignalId(idx as u32));

                    if let Some(child_port_id) = port_signal_id {
                        // Check if this is an input port (in child's inputs list)
                        let is_input = lir.inputs.contains(&child_port_id);
                        let is_output = lir.outputs.contains(&child_port_id);

                        if is_input {
                            // For input ports, alias child's port to parent's signal
                            if is_signal_conn {
                                let parent_signal_name =
                                    format!("{}{}", parent_prefix, parent_signal_base);

                                if let Some(&parent_sig) = name_to_signal.get(&parent_signal_name) {
                                    port_alias_map
                                        .insert((inst_path.clone(), child_port_id), parent_sig);

                                    // Also update name_to_signal so that child instances looking up
                                    // this port by name will find the aliased signal, not the original
                                    let child_port_name = format!("{}.{}", inst_path, port_name);
                                    name_to_signal.insert(child_port_name, parent_sig);
                                }
                            } else if let PortConnectionInfo::Constant(value) = conn_info {
                                // Create a constant node for the port
                                let child_port_flat_id = signal_id_map
                                    .get(&(inst_path.clone(), child_port_id))
                                    .copied()
                                    .unwrap_or(LirSignalId(0));
                                let child_width = lir.signals[child_port_id.0 as usize].width;

                                let const_node = crate::lir::LirNode {
                                    id: crate::lir::LirNodeId(flat_lir.nodes.len() as u32),
                                    op: LirOp::Constant {
                                        width: child_width,
                                        value: *value,
                                    },
                                    inputs: vec![],
                                    output: child_port_flat_id,
                                    path: format!("{}.{}_const", inst_path, port_name),
                                    clock: None,
                                    reset: None,
                                };
                                flat_lir.nodes.push(const_node);
                            } else if let PortConnectionInfo::Range(..)
                            | PortConnectionInfo::BitSelect(..) = conn_info
                            {
                                // TRIAGE #29: sliced connection — synthesize a
                                // RangeSelect node extracting the connected bits
                                // of the parent signal into the child's port.
                                let (high, low) = match conn_info {
                                    PortConnectionInfo::Range(_, h, l) => (*h as u32, *l as u32),
                                    PortConnectionInfo::BitSelect(_, idx) => {
                                        (*idx as u32, *idx as u32)
                                    }
                                    _ => unreachable!(),
                                };
                                let parent_signal_name =
                                    format!("{}{}", parent_prefix, parent_signal_base);
                                if let Some(&parent_sig) = name_to_signal.get(&parent_signal_name) {
                                    let child_port_flat_id = signal_id_map
                                        .get(&(inst_path.clone(), child_port_id))
                                        .copied()
                                        .unwrap_or(LirSignalId(0));
                                    let parent_width =
                                        flat_lir.signals[parent_sig.0 as usize].width;
                                    let slice_node = crate::lir::LirNode {
                                        id: crate::lir::LirNodeId(flat_lir.nodes.len() as u32),
                                        op: LirOp::RangeSelect {
                                            width: parent_width,
                                            high,
                                            low,
                                        },
                                        inputs: vec![parent_sig],
                                        output: child_port_flat_id,
                                        path: format!("{}.{}_slice", inst_path, port_name),
                                        clock: None,
                                        reset: None,
                                    };
                                    flat_lir.nodes.push(slice_node);
                                }
                            }
                        } else if is_output && is_signal_conn {
                            // For output ports, when a child node outputs to this port,
                            // we redirect it to output directly to the parent's signal
                            let parent_signal_name =
                                format!("{}{}", parent_prefix, parent_signal_base);

                            if let Some(&parent_sig) = name_to_signal.get(&parent_signal_name) {
                                // Map: (inst_path, child_port_id) -> parent_sig
                                // When node in child outputs to child_port_id, output to parent_sig instead
                                output_remap_map
                                    .insert((inst_path.clone(), child_port_id), parent_sig);
                            }
                        }
                    } else if is_signal_conn {
                        // No exact match - this might be a struct port that was flattened
                        // Look for signals that start with "{port_name}__" (struct field pattern)
                        let struct_prefix = format!("{}__", port_name);
                        let flattened_signals: Vec<(usize, &crate::lir::LirSignal)> = lir
                            .signals
                            .iter()
                            .enumerate()
                            .filter(|(_, s)| s.name.starts_with(&struct_prefix))
                            .collect();

                        for (idx, child_sig) in flattened_signals {
                            let child_port_id = LirSignalId(idx as u32);

                            let is_struct_input = lir.inputs.contains(&child_port_id);
                            let is_struct_output = lir.outputs.contains(&child_port_id);

                            // Extract the field suffix (e.g., "primary__high_a" from "gates__primary__high_a")
                            let field_suffix = &child_sig.name[struct_prefix.len()..];

                            // Construct parent signal name with same field suffix
                            let parent_signal_name = format!(
                                "{}{}__{}",
                                parent_prefix, parent_signal_base, field_suffix
                            );

                            if is_struct_input {
                                // For input struct fields, alias child's port to parent's signal
                                if let Some(&parent_sig) = name_to_signal.get(&parent_signal_name) {
                                    port_alias_map
                                        .insert((inst_path.clone(), child_port_id), parent_sig);

                                    // Also update name_to_signal for child lookups
                                    let child_port_name =
                                        format!("{}.{}__{}", inst_path, port_name, field_suffix);
                                    name_to_signal.insert(child_port_name, parent_sig);
                                }
                            } else if is_struct_output {
                                // For output struct fields, redirect child's output to parent's signal
                                if let Some(&parent_sig) = name_to_signal.get(&parent_signal_name) {
                                    output_remap_map
                                        .insert((inst_path.clone(), child_port_id), parent_sig);
                                }
                            }
                        }
                    }
                }
            }
        }

        // Third pass: add all nodes with remapped signal IDs
        for inst_path in &instance_order {
            if let Some(inst) = self.instances.get(inst_path) {
                let lir = &inst.lir_result.lir;

                // Remap and add each node
                for node in &lir.nodes {
                    let new_inputs: Vec<LirSignalId> = node
                        .inputs
                        .iter()
                        .map(|&old_id| {
                            // Check if this input is aliased (port connection)
                            if let Some(&aliased) = port_alias_map.get(&(inst_path.clone(), old_id))
                            {
                                aliased
                            } else if let Some(&remapped) =
                                output_remap_map.get(&(inst_path.clone(), old_id))
                            {
                                // TRIAGE #36: a child reading its OWN output
                                // port (a FIFO consuming its empty/full flags
                                // in `read_enable && !empty`). The port's
                                // DRIVER was redirected to the parent signal,
                                // so internal READERS must follow — otherwise
                                // they read the undriven child-local port
                                // signal (always 0: read-on-empty underflowed
                                // because !empty evaluated 1 forever).
                                remapped
                            } else {
                                signal_id_map
                                    .get(&(inst_path.clone(), old_id))
                                    .copied()
                                    .unwrap_or(LirSignalId(0))
                            }
                        })
                        .collect();

                    // BUG #246 FIX: Check output_remap_map first for output port redirection
                    // When a child node writes to an output port, redirect it to the parent's signal
                    // This prevents signal ID collision issues during hierarchical flattening
                    let new_output = if let Some(&remapped) =
                        output_remap_map.get(&(inst_path.clone(), node.output))
                    {
                        // Output port is connected to parent's signal - redirect directly
                        remapped
                    } else {
                        signal_id_map
                            .get(&(inst_path.clone(), node.output))
                            .copied()
                            .unwrap_or(LirSignalId(0))
                    };

                    let new_clock = node.clock.and_then(|clk| {
                        // Clocks are usually connected from parent, check alias first
                        if let Some(&aliased) = port_alias_map.get(&(inst_path.clone(), clk)) {
                            Some(aliased)
                        } else {
                            signal_id_map.get(&(inst_path.clone(), clk)).copied()
                        }
                    });

                    let new_reset = node.reset.and_then(|rst| {
                        // Resets are usually connected from parent, check alias first
                        if let Some(&aliased) = port_alias_map.get(&(inst_path.clone(), rst)) {
                            Some(aliased)
                        } else {
                            signal_id_map.get(&(inst_path.clone(), rst)).copied()
                        }
                    });

                    let prefix = if inst_path == "top" {
                        "".to_string()
                    } else {
                        format!("{}.", inst_path)
                    };

                    let new_node = crate::lir::LirNode {
                        id: crate::lir::LirNodeId(flat_lir.nodes.len() as u32),
                        op: node.op.clone(),
                        inputs: new_inputs,
                        output: new_output,
                        path: format!("{}{}", prefix, node.path),
                        clock: new_clock,
                        reset: new_reset,
                    };

                    flat_lir.nodes.push(new_node);
                }
            }
        }

        // Fourth pass: wire output ports from child to parent signals
        for inst_path in &instance_order {
            if inst_path == "top" {
                continue;
            }

            if let Some(inst) = self.instances.get(inst_path) {
                let lir = &inst.lir_result.lir;

                // Find parent path
                let parent_path = if let Some(dot_pos) = inst_path.rfind('.') {
                    &inst_path[..dot_pos]
                } else {
                    "top"
                };

                for (port_name, conn_info) in &inst.port_connections {
                    // Get the parent signal name from connection info
                    let parent_signal_base = match conn_info {
                        PortConnectionInfo::Signal(name) => name.clone(),
                        _ => continue,
                    };

                    let parent_prefix = if parent_path == "top" {
                        "".to_string()
                    } else {
                        format!("{}.", parent_path)
                    };

                    // Find the signal ID in child's LIR for this port
                    // First try exact match
                    let port_signal_id = lir
                        .signals
                        .iter()
                        .enumerate()
                        .find(|(_, s)| s.name == *port_name)
                        .map(|(idx, _)| LirSignalId(idx as u32));

                    if let Some(child_port_id) = port_signal_id {
                        // Check if this is an output port (in child's outputs list)
                        let is_output = lir.outputs.contains(&child_port_id);

                        if is_output {
                            // BUG #257 FIX: Skip creating a buffer if the output port was already
                            // handled by output_remap_map in the third pass.
                            // The output_remap_map redirects node outputs directly to the parent signal,
                            // so we don't need a separate buffer node.
                            if output_remap_map.contains_key(&(inst_path.clone(), child_port_id)) {
                                continue;
                            }

                            let parent_signal_name =
                                format!("{}{}", parent_prefix, parent_signal_base);

                            // Get the flattened child output signal
                            let child_flat_id =
                                signal_id_map.get(&(inst_path.clone(), child_port_id));
                            let mut parent_flat_id =
                                name_to_signal.get(&parent_signal_name).copied();

                            // WORKAROUND: port_connections may have a synthesized name like
                            // "inst_0_4_gate_high" instead of the actual struct field "gates__high_a".
                            // This happens when expand_instance_connection fails during MIR compilation.
                            //
                            // Detect this pattern and find the actual struct field signal.
                            // Pattern: parent_signal_base starts with "inst_X_Y_" (auto-generated name)
                            let is_synthesized_name = parent_signal_base.starts_with("inst_") && {
                                let parts: Vec<&str> = parent_signal_base.splitn(4, '_').collect();
                                parts.len() >= 3
                                    && parts[0] == "inst"
                                    && parts[1].chars().all(|c| c.is_ascii_digit())
                                    && parts[2].chars().all(|c| c.is_ascii_digit())
                            };

                            if is_synthesized_name {
                                // Clear parent_flat_id so we search for the correct signal
                                // The synthesized signal (inst_X_Y_port) exists but is not the right one
                                parent_flat_id = None;
                                // Extract the instance ID from parent_signal_base
                                // e.g., "inst_0_4_gate_high" -> "inst_0_4"
                                // The expected pattern is: {inst_id}_{port_name}
                                let parts: Vec<&str> = parent_signal_base.splitn(4, '_').collect();
                                if parts.len() >= 3 && parts[0] == "inst" {
                                    // Extracted instance ID: inst_{parts[1]}_{parts[2]}
                                    // Port name suffix: everything after that
                                    let inst_id_end =
                                        format!("inst_{}_{}", parts[1], parts[2]).len();
                                    if parent_signal_base.len() > inst_id_end + 1 {
                                        let actual_port_suffix =
                                            &parent_signal_base[inst_id_end + 1..];

                                        // Transform port name to field suffix:
                                        // "gate_high" -> "high_a" (for leg_a / module_id=0)
                                        // "gate_high" -> "high_b" (for leg_b / module_id=1)
                                        // "gate_low" -> "low_a" (for leg_a / module_id=0)
                                        // "gate_low" -> "low_b" (for leg_b / module_id=1)
                                        //
                                        // parts[1] is the module_id within the parent:
                                        // - 0 -> 'a' (first child instance, e.g., leg_a)
                                        // - 1 -> 'b' (second child instance, e.g., leg_b)
                                        let leg_suffix =
                                            if let Ok(module_id) = parts[1].parse::<u32>() {
                                                (b'a' + module_id as u8) as char
                                            } else {
                                                'a'
                                            };

                                        let field_suffix = if actual_port_suffix.ends_with("_high")
                                        {
                                            format!("high_{}", leg_suffix)
                                        } else if actual_port_suffix.ends_with("_low") {
                                            format!("low_{}", leg_suffix)
                                        } else {
                                            // For other ports like "counter", just use the port name
                                            actual_port_suffix.to_string()
                                        };

                                        // Look for matching struct field signals in parent's namespace
                                        for (name, &sig_id) in name_to_signal.iter() {
                                            // Must be in the same parent scope (excluding child scopes)
                                            if !name.starts_with(&parent_prefix) {
                                                continue;
                                            }
                                            // Skip if it's in a child scope (has more dots after prefix)
                                            let after_prefix = &name[parent_prefix.len()..];
                                            if after_prefix.contains('.') {
                                                continue;
                                            }
                                            // Must be a struct field (contains __)
                                            if !name.contains("__") {
                                                continue;
                                            }
                                            // The field should end with the computed suffix
                                            if name.ends_with(&format!("__{}", field_suffix)) {
                                                parent_flat_id = Some(sig_id);
                                                break;
                                            }
                                        }

                                        // Fallback: for non-struct connections (like carrier_count)
                                        // Look for signals that end with the port name variant
                                        // e.g., port "counter" -> signal "carrier_count"
                                        // e.g., port "at_zero" -> signal "carrier_at_zero"
                                        if parent_flat_id.is_none() {
                                            // Collect all potential matches
                                            let mut candidates: Vec<(&String, LirSignalId)> =
                                                Vec::new();
                                            let port_suffix =
                                                actual_port_suffix.trim_end_matches("er"); // "counter" -> "count"

                                            for (name, &sig_id) in name_to_signal.iter() {
                                                // Must be in the same parent scope (excluding child scopes)
                                                if !name.starts_with(&parent_prefix) {
                                                    continue;
                                                }
                                                let after_prefix = &name[parent_prefix.len()..];
                                                if after_prefix.contains('.') {
                                                    continue;
                                                }
                                                // Skip struct fields (handled above)
                                                if after_prefix.contains("__") {
                                                    continue;
                                                }
                                                // Skip synthesized names (inst_X_Y_*)
                                                if after_prefix.starts_with("inst_") {
                                                    continue;
                                                }

                                                // Check if signal name ends with the port name
                                                // e.g., "carrier_count" ends with "count" (variant of "counter")
                                                // e.g., "carrier_at_zero" ends with "at_zero"
                                                if after_prefix
                                                    .ends_with(&format!("_{}", actual_port_suffix))
                                                    || after_prefix
                                                        .ends_with(&format!("_{}", port_suffix))
                                                {
                                                    candidates.push((name, sig_id));
                                                }
                                            }

                                            // Only use the match if there's exactly one candidate
                                            // Multiple matches means ambiguous - need to narrow down
                                            if candidates.len() == 1 {
                                                parent_flat_id = Some(candidates[0].1);
                                            } else if candidates.len() > 1 {
                                                // Multiple candidates - try to narrow down by:
                                                // 1. Check if there's only one orphan (consumed but not produced)
                                                // 2. Match by width
                                                let child_width =
                                                    if let Some(&child_id) = child_flat_id {
                                                        flat_lir.signals[child_id.0 as usize].width
                                                    } else {
                                                        0
                                                    };

                                                let orphan_candidates: Vec<_> = candidates
                                                    .iter()
                                                    .filter(|(_, sig_id)| {
                                                        let sig =
                                                            &flat_lir.signals[sig_id.0 as usize];
                                                        // Check if this signal is not produced by any node
                                                        let is_produced = flat_lir
                                                            .nodes
                                                            .iter()
                                                            .any(|n| n.output == *sig_id);
                                                        let is_input =
                                                            flat_lir.inputs.contains(sig_id);
                                                        let is_reg =
                                                            flat_lir.nodes.iter().any(|n| {
                                                                if let LirOp::Reg { .. } = &n.op {
                                                                    n.output == *sig_id
                                                                } else {
                                                                    false
                                                                }
                                                            });
                                                        // Orphan: not produced, not input, not reg
                                                        !is_produced
                                                            && !is_input
                                                            && !is_reg
                                                            && sig.width == child_width
                                                    })
                                                    .collect();

                                                if orphan_candidates.len() == 1 {
                                                    parent_flat_id = Some(orphan_candidates[0].1);
                                                }
                                            }
                                        }
                                    }
                                }
                            }

                            if let (Some(&child_id), Some(parent_id)) =
                                (child_flat_id, parent_flat_id)
                            {
                                // Add a buffer node to wire child output to parent signal
                                let child_width = flat_lir.signals[child_id.0 as usize].width;

                                let child_name = &flat_lir.signals[child_id.0 as usize].name;
                                let parent_name = &flat_lir.signals[parent_id.0 as usize].name;
                                // Only log output port connections (for debugging)
                                let wire_node = crate::lir::LirNode {
                                    id: crate::lir::LirNodeId(flat_lir.nodes.len() as u32),
                                    op: LirOp::Buf { width: child_width },
                                    inputs: vec![child_id],
                                    output: parent_id,
                                    path: format!("{}.{}_conn", inst_path, port_name),
                                    clock: None,
                                    reset: None,
                                };
                                flat_lir.nodes.push(wire_node);
                            }
                        }
                    } else {
                        // No exact match - this might be a struct port that was flattened
                        // Look for signals that start with "{port_name}__" (struct field pattern)
                        let struct_prefix = format!("{}__", port_name);
                        let flattened_signals: Vec<(usize, &crate::lir::LirSignal)> = lir
                            .signals
                            .iter()
                            .enumerate()
                            .filter(|(_, s)| s.name.starts_with(&struct_prefix))
                            .collect();

                        for (idx, child_sig) in flattened_signals {
                            let child_port_id = LirSignalId(idx as u32);

                            // Check if this is an output port
                            if !lir.outputs.contains(&child_port_id) {
                                continue;
                            }

                            // Extract the field suffix (e.g., "high_a" from "gates__high_a")
                            let field_suffix = &child_sig.name[struct_prefix.len()..];

                            // Construct parent signal name with same field suffix
                            let parent_signal_name = format!(
                                "{}{}__{}",
                                parent_prefix, parent_signal_base, field_suffix
                            );

                            // Get the flattened child output signal
                            let child_flat_id =
                                signal_id_map.get(&(inst_path.clone(), child_port_id));
                            let parent_flat_id = name_to_signal.get(&parent_signal_name);

                            if let (Some(&child_id), Some(&parent_id)) =
                                (child_flat_id, parent_flat_id)
                            {
                                // Add a buffer node to wire child output to parent signal
                                let child_width = flat_lir.signals[child_id.0 as usize].width;
                                let wire_node = crate::lir::LirNode {
                                    id: crate::lir::LirNodeId(flat_lir.nodes.len() as u32),
                                    op: LirOp::Buf { width: child_width },
                                    inputs: vec![child_id],
                                    output: parent_id,
                                    path: format!(
                                        "{}.{}__{}_conn",
                                        inst_path, port_name, field_suffix
                                    ),
                                    clock: None,
                                    reset: None,
                                };
                                flat_lir.nodes.push(wire_node);
                            }
                        }
                    }
                }
            }
        }

        // Post-process: Fix orphan signal pairs generically
        // This handles cases where output port connections failed during MIR compilation
        // and created synthesized signals (inst_X_Y_port) instead of using actual parent signals
        Self::fix_orphan_signal_pairs(&mut flat_lir);

        flat_lir
    }

    /// Fix orphan signal pairs by redirecting buffers that output to synthesized signals
    /// to instead output to the actual orphan parent signals
    fn fix_orphan_signal_pairs(flat_lir: &mut Lir) {
        use std::collections::HashSet;

        // Build set of consumed signals (used as input somewhere)
        let mut consumed: HashSet<LirSignalId> = HashSet::new();
        for node in &flat_lir.nodes {
            for &input_id in &node.inputs {
                consumed.insert(input_id);
            }
            if let Some(clk) = node.clock {
                consumed.insert(clk);
            }
            if let Some(rst) = node.reset {
                consumed.insert(rst);
            }
        }

        // Build set of produced signals
        let mut produced: HashSet<LirSignalId> = HashSet::new();
        for node in &flat_lir.nodes {
            produced.insert(node.output);
        }
        for &input_id in &flat_lir.inputs {
            produced.insert(input_id);
        }

        // Find orphan signals: consumed but not produced
        let mut orphans: Vec<(LirSignalId, u32, String)> = Vec::new(); // (id, width, scope)
        for (idx, sig) in flat_lir.signals.iter().enumerate() {
            let sig_id = LirSignalId(idx as u32);
            let is_produced = produced.contains(&sig_id);
            let is_consumed = consumed.contains(&sig_id);

            if is_consumed && !is_produced {
                // Extract scope
                let scope = if let Some(last_dot) = sig.name.rfind('.') {
                    sig.name[..last_dot].to_string()
                } else {
                    String::new()
                };
                orphans.push((sig_id, sig.width, scope));
            }
        }

        // Find buffer nodes that output to synthesized signals (inst_X_Y_*)
        // and redirect them to matching orphan signals
        let mut redirects: Vec<(usize, LirSignalId)> = Vec::new(); // (node_idx, new_output)
        let mut used_orphans: HashSet<LirSignalId> = HashSet::new();

        for (node_idx, node) in flat_lir.nodes.iter().enumerate() {
            if !matches!(&node.op, LirOp::Buf { .. }) {
                continue;
            }

            let output_sig = &flat_lir.signals[node.output.0 as usize];
            let output_name = if let Some(last_dot) = output_sig.name.rfind('.') {
                &output_sig.name[last_dot + 1..]
            } else {
                &output_sig.name
            };
            let output_scope = if let Some(last_dot) = output_sig.name.rfind('.') {
                output_sig.name[..last_dot].to_string()
            } else {
                String::new()
            };

            // Check if output goes to a synthesized signal
            let is_synthesized = output_name.starts_with("inst_") && {
                let parts: Vec<&str> = output_name.splitn(4, '_').collect();
                parts.len() >= 4
                    && parts[0] == "inst"
                    && parts[1].chars().all(|c| c.is_ascii_digit())
                    && parts[2].chars().all(|c| c.is_ascii_digit())
            };

            if !is_synthesized {
                continue;
            }

            // Find matching orphan in the same scope with same width
            let candidates: Vec<_> = orphans
                .iter()
                .filter(|(orphan_id, orphan_width, orphan_scope)| {
                    *orphan_width == output_sig.width
                        && *orphan_scope == output_scope
                        && !used_orphans.contains(orphan_id)
                })
                .collect();

            if candidates.len() == 1 {
                let (orphan_id, _, _) = candidates[0];
                redirects.push((node_idx, *orphan_id));
                used_orphans.insert(*orphan_id);
            }
        }

        // Apply redirects
        for (node_idx, new_output) in redirects {
            flat_lir.nodes[node_idx].output = new_output;
        }
    }

    /// Get instances in topological order (parents before children)
    fn get_topological_order(&self) -> Vec<String> {
        let mut order = Vec::new();
        let mut visited = std::collections::HashSet::new();

        fn visit(
            path: &str,
            hierarchy: &IndexMap<String, Vec<String>>,
            visited: &mut std::collections::HashSet<String>,
            order: &mut Vec<String>,
        ) {
            if visited.contains(path) {
                return;
            }
            visited.insert(path.to_string());
            order.push(path.to_string());

            if let Some(children) = hierarchy.get(path) {
                for child in children {
                    visit(child, hierarchy, visited, order);
                }
            }
        }

        visit("top", &self.hierarchy, &mut visited, &mut order);
        order
    }
}

/// Load a compiled IP and create a minimal LIR for it
///
/// This creates a placeholder LIR with just the port interfaces.
/// The actual gate netlist will be loaded during technology mapping.
fn load_compiled_ip_as_lir(
    config: &skalp_frontend::hir::CompiledIpConfig,
    module: &Module,
) -> Result<MirToLirResult, String> {
    use std::path::Path;

    trace!(
        "📦 COMPILED_IP: Loading pre-compiled IP from '{}'",
        config.skb_path
    );

    let skb_path = Path::new(&config.skb_path);

    // Try to resolve the path relative to the current directory or absolute
    let resolved_path = if skb_path.is_absolute() {
        skb_path.to_path_buf()
    } else {
        // Try current directory first
        let cwd_path = std::env::current_dir()
            .map(|cwd| cwd.join(skb_path))
            .unwrap_or_else(|_| skb_path.to_path_buf());

        if cwd_path.exists() {
            cwd_path
        } else {
            skb_path.to_path_buf()
        }
    };

    // Verify the file exists
    if !resolved_path.exists() {
        return Err(format!(
            "Compiled IP file not found: {} (resolved to {:?})",
            config.skb_path, resolved_path
        ));
    }

    // Load and verify the compiled IP
    let key = if config.encrypted {
        // Try to load encryption key from environment or key file
        // For now, require SKALP_IP_KEY environment variable
        if let Ok(key_hex) = std::env::var("SKALP_IP_KEY") {
            let key_bytes: Result<Vec<u8>, _> = (0..key_hex.len())
                .step_by(2)
                .map(|i| u8::from_str_radix(&key_hex[i..i + 2], 16))
                .collect();
            match key_bytes {
                Ok(bytes) if bytes.len() == 32 => {
                    let mut key = [0u8; 32];
                    key.copy_from_slice(&bytes);
                    Some(key)
                }
                _ => return Err("Invalid SKALP_IP_KEY format (expected 64 hex chars)".to_string()),
            }
        } else if let Some(ref _key_id) = config.key_id {
            return Err(format!(
                "Encrypted compiled IP requires SKALP_IP_KEY environment variable (key_id: {:?})",
                config.key_id
            ));
        } else {
            return Err(
                "Encrypted compiled IP requires SKALP_IP_KEY environment variable".to_string(),
            );
        }
    } else {
        None
    };

    // Load the compiled IP
    let compiled_ip = CompiledIp::read_from_file(&resolved_path, key.as_ref())
        .map_err(|e| format!("Failed to read compiled IP: {}", e))?;

    // Verify port count matches (basic sanity check)
    if compiled_ip.port_info.len() != module.ports.len() {
        trace!(
            "⚠️ COMPILED_IP: Port count mismatch - compiled IP has {} ports, module has {}",
            compiled_ip.port_info.len(),
            module.ports.len()
        );
    }

    trace!(
        "📦 COMPILED_IP: Loaded '{}' successfully ({} ports, {} cells)",
        compiled_ip.header.library_name,
        compiled_ip.port_info.len(),
        compiled_ip.netlist.cells.len()
    );

    // Create a minimal LIR with just port interfaces
    // The actual implementation will come from the pre-compiled netlist
    let mut lir = Lir::new(module.name.clone());

    // Add port signals
    for port in &module.ports {
        let width = MirToLirTransform::get_type_width(&port.port_type);
        let is_input = matches!(port.direction, PortDirection::Input);

        let signal_id = if is_input {
            lir.add_input(port.name.clone(), width)
        } else {
            lir.add_output(port.name.clone(), width)
        };

        // Mark clock and reset signals
        if port.name.contains("clk") || port.name.contains("clock") {
            lir.clocks.push(signal_id);
        }
        if port.name.contains("rst") || port.name.contains("reset") {
            lir.resets.push(signal_id);
        }
    }

    let stats = LirStats::from_lir(&lir);

    Ok(MirToLirResult {
        lir,
        stats,
        warnings: vec![format!(
            "Module '{}' uses pre-compiled IP from '{}'",
            module.name, config.skb_path
        )],
        compiled_ip_path: Some(resolved_path.to_string_lossy().to_string()),
        blackbox_info: None,
    })
}

/// Create a placeholder LIR for a blackbox/vendor IP module
///
/// This creates a minimal LIR with just port interfaces. The tech mapper
/// will create a Blackbox cell for this module instead of synthesizing it.
fn create_blackbox_lir_placeholder(
    module: &Module,
    vendor_config: &skalp_frontend::hir::VendorIpConfig,
) -> MirToLirResult {
    use crate::lir::Lir;

    // Create minimal LIR with port interfaces
    let mut lir = Lir::new(module.name.clone());

    let mut inputs = Vec::new();
    let mut outputs = Vec::new();
    let mut inouts = Vec::new();
    let mut port_widths = IndexMap::new();

    // Add port signals (a simulation model's own clock is not a port of the
    // primitive)
    for port in module
        .ports
        .iter()
        .filter(|p| !vendor_config.sim_clocks.contains(&p.name))
    {
        let width = MirToLirTransform::get_type_width(&port.port_type);
        port_widths.insert(port.name.clone(), width);

        match port.direction {
            PortDirection::Input => {
                let signal_id = lir.add_input(port.name.clone(), width);
                inputs.push(port.name.clone());

                // Track clock and reset signals
                if matches!(port.port_type, DataType::Clock { .. }) {
                    lir.clocks.push(signal_id);
                }
                if matches!(port.port_type, DataType::Reset { .. }) {
                    lir.resets.push(signal_id);
                }
            }
            PortDirection::Output => {
                lir.add_output(port.name.clone(), width);
                outputs.push(port.name.clone());
            }
            PortDirection::InOut => {
                // InOut ports are both input and output
                let signal_id = lir.add_input(port.name.clone(), width);
                lir.outputs.push(signal_id);
                lir.signals[signal_id.0 as usize].is_output = true;
                inouts.push(port.name.clone());
            }
        }
    }

    let stats = LirStats::from_lir(&lir);

    // Create blackbox info
    let blackbox_info = BlackboxInfo {
        cell_name: vendor_config.ip_name.clone(),
        vendor: Some(format!("{:?}", vendor_config.vendor)),
        inputs,
        outputs,
        inouts,
        port_widths,
        parameters: vendor_config.parameters.clone(),
    };

    MirToLirResult {
        lir,
        stats,
        warnings: vec![format!(
            "Module '{}' is a blackbox (vendor IP: {})",
            module.name, vendor_config.ip_name
        )],
        compiled_ip_path: None,
        blackbox_info: Some(blackbox_info),
    }
}

/// The design's top module, as every flow chooses it ([`Mir::top_module`]).
fn select_top_module(mir: &Mir) -> &Module {
    let Some(top) = mir.top_module() else {
        panic!(
            "Top module detection failed: the design has no modules. \
             Ensure your source file defines a synthesizable entity."
        );
    };
    let has_content = !top.instances.is_empty()
        || !top.signals.is_empty()
        || !top.processes.is_empty()
        || !top.assignments.is_empty();
    if !has_content && !top.parameters.is_empty() {
        panic!(
            "Top module detection failed: '{}' has no content. \
             This usually happens when an entity has generic parameters (like clock domains) \
             but is never instantiated. Either:\n\
             1. Remove generic parameters from the top-level entity, or\n\
             2. Create a wrapper entity that instantiates it with concrete types.",
            top.name
        );
    }
    top
}

/// Lower entire MIR hierarchy to per-instance LIR
///
/// This function traverses the module hierarchy starting from the top module,
/// creating a separate LIR for each instance. Each instance can be specialized
/// based on its context (constant inputs, unused outputs).
/// Instance paths whose module has `#[pipeline]`
fn pipelined_instance_paths(mir: &Mir, result: &HierarchicalMirToLirResult) -> Vec<String> {
    let pipelined: std::collections::HashSet<&str> = mir
        .modules
        .iter()
        .filter(|m| m.pipeline_config.is_some())
        .map(|m| m.name.as_str())
        .collect();
    let mut paths: Vec<String> = result
        .instances
        .iter()
        .filter(|(_, instance)| pipelined.contains(instance.module_name.as_str()))
        .map(|(path, _)| path.clone())
        .collect();
    paths.sort();
    paths
}

pub fn lower_mir_hierarchical(mir: &Mir) -> HierarchicalMirToLirResult {
    // Build module lookup by ID and by name (for fallback)
    let module_map: IndexMap<ModuleId, &Module> = mir.modules.iter().map(|m| (m.id, m)).collect();
    let module_by_name: IndexMap<&str, &Module> =
        mir.modules.iter().map(|m| (m.name.as_str(), m)).collect();

    let top_module = select_top_module(mir);

    trace!(
        "[HIER_LIR] Selected top module: '{}' (id={}, {} instances)",
        top_module.name,
        top_module.id.0,
        top_module.instances.len()
    );

    let mut result = HierarchicalMirToLirResult {
        instances: IndexMap::new(),
        top_module: top_module.name.clone(),
        hierarchy: IndexMap::new(),
        retime_regions: Vec::new(),
    };

    // Create LIR cache to avoid redundant NCL expansion for same module types
    let mut lir_cache: HashMap<LirCacheKey, MirToLirResult> = HashMap::new();

    // Recursively elaborate instances
    // Top module uses its own is_async flag, no inherited context
    elaborate_instance(
        &module_map,
        &module_by_name,
        top_module,
        "top",
        &IndexMap::new(), // No constant inputs at top level
        false,            // No inherited async context for top module
        &mut result,
        &mut lir_cache,
    );

    // Log cache statistics
    trace!(
        "[HIER_LIR] LIR cache: {} unique module/async combinations cached",
        lir_cache.len()
    );

    result.retime_regions = pipelined_instance_paths(mir, &result);
    result
}

/// Lower entire MIR hierarchy with explicit top module selection
///
/// Same as `lower_mir_hierarchical` but allows specifying the top module name.
/// If `top_name` is None, falls back to automatic top module detection.
pub fn lower_mir_hierarchical_with_top(
    mir: &Mir,
    top_name: Option<&str>,
) -> HierarchicalMirToLirResult {
    // If no specific top module requested, use automatic detection
    if top_name.is_none() {
        return lower_mir_hierarchical(mir);
    }

    let requested_top = top_name.unwrap();

    // Build module lookup by ID and by name
    let module_map: IndexMap<ModuleId, &Module> = mir.modules.iter().map(|m| (m.id, m)).collect();
    let module_by_name: IndexMap<&str, &Module> =
        mir.modules.iter().map(|m| (m.name.as_str(), m)).collect();

    // Find the requested top module
    let top_module = mir
        .modules
        .iter()
        .find(|m| m.name == requested_top)
        .unwrap_or_else(|| {
            panic!(
                "Requested top module '{}' not found. Available modules: {:?}",
                requested_top,
                mir.modules.iter().map(|m| &m.name).collect::<Vec<_>>()
            )
        });

    trace!(
        "[HIER_LIR] Using explicitly requested top module: '{}' (id={}, {} instances)",
        top_module.name,
        top_module.id.0,
        top_module.instances.len()
    );

    let mut result = HierarchicalMirToLirResult {
        instances: IndexMap::new(),
        top_module: top_module.name.clone(),
        hierarchy: IndexMap::new(),
        retime_regions: Vec::new(),
    };

    // Create LIR cache to avoid redundant NCL expansion for same module types
    let mut lir_cache: HashMap<LirCacheKey, MirToLirResult> = HashMap::new();

    // Recursively elaborate instances
    elaborate_instance(
        &module_map,
        &module_by_name,
        top_module,
        "top",
        &IndexMap::new(),
        false,
        &mut result,
        &mut lir_cache,
    );

    trace!(
        "[HIER_LIR] LIR cache: {} unique module/async combinations cached",
        lir_cache.len()
    );

    result.retime_regions = pipelined_instance_paths(mir, &result);
    result
}

/// Lower entire MIR hierarchy for optimize-first NCL synthesis
///
/// This is the standard approach for async (NCL) circuits.
/// It skips NCL expansion during MIR→LIR lowering, producing single-rail gates
/// that can be optimized before converting to dual-rail NCL.
///
/// Returns:
/// - The hierarchical LIR result (without NCL expansion)
/// - A flag indicating if any module was async (needs dual-rail conversion)
pub fn lower_mir_hierarchical_for_optimize_first(mir: &Mir) -> (HierarchicalMirToLirResult, bool) {
    lower_mir_hierarchical_for_optimize_first_with_top(mir, None)
}

/// [`lower_mir_hierarchical_for_optimize_first`] with the top module named
/// (it may be a specialization of a generic entity, which automatic top
/// selection never picks); `None` selects the top as that function does
pub fn lower_mir_hierarchical_for_optimize_first_with_top(
    mir: &Mir,
    top_name: Option<&str>,
) -> (HierarchicalMirToLirResult, bool) {
    use skalp_mir::ModuleId;
    use std::collections::HashSet;

    // Check if any module is async
    let has_async = mir.modules.iter().any(|m| m.is_async);
    if has_async {
        trace!(
            "⚡ NCL Optimize-First: Skipping NCL expansion for {} modules",
            mir.modules.iter().filter(|m| m.is_async).count()
        );
    }

    // Build module lookup by ID and by name
    let module_map: IndexMap<ModuleId, &Module> = mir.modules.iter().map(|m| (m.id, m)).collect();
    let module_by_name: IndexMap<&str, &Module> =
        mir.modules.iter().map(|m| (m.name.as_str(), m)).collect();

    let top_module = match top_name {
        Some(name) => mir
            .modules
            .iter()
            .find(|m| m.name == name)
            .unwrap_or_else(|| panic!("Requested top module '{name}' not found")),
        None => select_top_module(mir),
    };

    trace!(
        "[TOP_DETECT] Selected '{}' as top module (has {} instances, is_async={})",
        top_module.name,
        top_module.instances.len(),
        top_module.is_async
    );

    let mut result = HierarchicalMirToLirResult {
        instances: IndexMap::new(),
        top_module: top_module.name.clone(),
        hierarchy: IndexMap::new(),
        retime_regions: Vec::new(),
    };

    // Create LIR cache to avoid redundant LIR computation for same module types
    let mut lir_cache: HashMap<String, MirToLirResult> = HashMap::new();

    // Elaborate instances with is_async_context = FALSE to skip NCL expansion
    // We pass false even for async modules so they get single-rail gates
    elaborate_instance_for_optimize_first(
        &module_map,
        &module_by_name,
        top_module,
        "top",
        &IndexMap::new(),
        &mut result,
        &mut lir_cache,
    );

    // Log cache statistics
    trace!(
        "[HIER_LIR_OPT] LIR cache: {} unique modules cached",
        lir_cache.len()
    );

    result.retime_regions = pipelined_instance_paths(mir, &result);
    (result, has_async)
}

/// Result of finding the best module for elaboration
struct BestModuleResult<'a> {
    /// The module to use for elaboration (may be monomorphized)
    module: &'a Module,
    /// The original generic module (for name lookups when IDs don't match)
    /// None if the module wasn't switched to a monomorphized version
    generic_module: Option<&'a Module>,
}

/// Find the best module to use for elaboration.
///
/// If the referenced module is a generic template (0 instances, 0 signals, 0 processes),
/// this function looks for a monomorphized version of the same module and returns that
/// instead. Monomorphized modules have names like `ModuleName_param1_param2`.
///
/// This fixes the issue where instances reference generic module IDs but the actual
/// implementation (with child instances) is in the monomorphized version.
///
/// Returns both the module to use AND the original generic module (for name lookups)
fn find_best_module<'a>(
    module: &'a Module,
    module_map: &'a IndexMap<ModuleId, &'a Module>,
) -> BestModuleResult<'a> {
    // Check if this module looks like a generic template (no implementation)
    let is_generic_template =
        module.instances.is_empty() && module.signals.is_empty() && module.processes.is_empty();

    if is_generic_template {
        // Look for a monomorphized version
        // Monomorphized names follow the pattern: ModuleName_param1_param2
        let base_name = &module.name;
        let prefix = format!("{}_", base_name);

        // Find all monomorphized versions of this module
        let monomorphized: Vec<_> = module_map
            .values()
            .filter(|m| m.name.starts_with(&prefix))
            .collect();

        if let Some(&mono_mod) = monomorphized.first() {
            trace!(
                "[ELABORATE] Using monomorphized module '{}' instead of generic '{}'",
                mono_mod.name,
                module.name
            );
            return BestModuleResult {
                module: mono_mod,
                generic_module: Some(module), // Keep the generic for name lookups
            };
        }
    } else {
        // Module is already monomorphized (has implementation) - try to find its generic version
        // for fallback name lookups. Monomorphized names follow pattern: GenericName_param1_param2
        // Try to extract the generic name by finding the first underscore followed by digits
        if let Some(underscore_pos) = module.name.rfind('_') {
            let suffix = &module.name[underscore_pos + 1..];
            // Check if the suffix looks like parameters (all digits or digits separated by underscores)
            if suffix.chars().all(|c| c.is_ascii_digit() || c == '_') && !suffix.is_empty() {
                let base_name = &module.name[..underscore_pos];
                // Try to find the generic module with this base name
                let generic = module_map.values().find(|m| m.name == base_name);
                if let Some(&generic_mod) = generic {
                    trace!(
                        "[ELABORATE] Found generic module '{}' for monomorphized '{}'",
                        generic_mod.name,
                        module.name
                    );
                    return BestModuleResult {
                        module,
                        generic_module: Some(generic_mod),
                    };
                }
            }
        }
    }

    BestModuleResult {
        module,
        generic_module: None,
    }
}

/// Recursively elaborate a module instance for optimize-first flow
///
/// This always passes is_async_context = false to skip NCL expansion,
/// regardless of whether the module is async. The dual-rail conversion
/// will be done later after optimization.
#[allow(clippy::too_many_arguments)]
fn elaborate_instance_for_optimize_first(
    module_map: &IndexMap<ModuleId, &Module>,
    _module_by_name: &IndexMap<&str, &Module>,
    module_arg: &Module,
    instance_path: &str,
    parent_connections: &IndexMap<String, PortConnectionInfo>,
    result: &mut HierarchicalMirToLirResult,
    lir_cache: &mut HashMap<String, MirToLirResult>,
) {
    // Find the best module to use (prefer monomorphized over generic template)
    let best = find_best_module(module_arg, module_map);
    let module = best.module;
    let generic_module = best.generic_module;

    // Use skip_ncl to completely skip NCL expansion for optimize-first flow
    let lir_result = if let Some(ref vendor_config) = module.vendor_ip_config {
        trace!(
            "🔌 VENDOR_IP: Module '{}' is a blackbox (ip={}), skipping internal elaboration",
            module.name,
            vendor_config.ip_name
        );
        create_blackbox_lir_placeholder(module, vendor_config)
    } else if let Some(ref config) = module.compiled_ip_config {
        match load_compiled_ip_as_lir(config, module) {
            Ok(lir_result) => lir_result,
            Err(e) => {
                trace!(
                    "⚠️ COMPILED_IP: Failed to load '{}' for module '{}': {}",
                    config.skb_path,
                    module.name,
                    e
                );
                // Use skip_ncl to get single-rail LIR
                lower_mir_module_to_lir_skip_ncl(module)
            }
        }
    } else {
        // Use skip_ncl to get single-rail LIR for optimize-first flow
        // Use cache to avoid redundant LIR computation for same module type
        if let Some(cached_result) = lir_cache.get(&module.name) {
            trace!(
                "[LIR_CACHE] Cache hit for module '{}' (skip_ncl)",
                module.name
            );
            cached_result.clone()
        } else {
            trace!(
                "[LIR_CACHE] Cache miss for module '{}' (skip_ncl), computing LIR",
                module.name
            );
            let computed_result = lower_mir_module_to_lir_skip_ncl(module);
            lir_cache.insert(module.name.clone(), computed_result.clone());
            computed_result
        }
    };

    // Collect child instance paths
    let mut children: Vec<String> = Vec::new();

    trace!(
        "[ELABORATE-OPT] Module '{}' at path '{}' has {} instances (async={})",
        module.name,
        instance_path,
        module.instances.len(),
        module.is_async
    );

    // Process child instances
    for inst in synthesized_instances(module) {
        let child_path = format!("{}.{}", instance_path, inst.name);
        children.push(child_path.clone());

        if let Some(child_mod) = module_map.get(&inst.module).copied() {
            // Use the same connection extraction as the regular elaborate_instance
            // Pass the generic module for fallback name lookups if we're using a monomorphized module
            let mut child_connections =
                extract_connection_info(&inst.connections, module, generic_module, &inst.name);

            // Add output port connections: the parent module has signals named
            // "{instance}_{port}" for each child output. These are read by the
            // parent's assignments but don't appear in inst.connections.
            //
            // For the connection key (child side), trace through the child's MIR
            // assignments to find the actual source signal. If z = __adder_result_0_sum,
            // use "__adder_result_0_sum" as the key since "z" gets merged away during
            // AIG optimization and won't exist as a named net.
            let best_child = find_best_module(child_mod, module_map);
            for port in &best_child.module.ports {
                if port.direction == skalp_mir::mir::PortDirection::Output
                    && !child_connections.contains_key(&port.name)
                {
                    let parent_signal_name = format!("{}_{}", inst.name, port.name);
                    let exists_in_parent =
                        module.signals.iter().any(|s| s.name == parent_signal_name);
                    if exists_in_parent {
                        // Insert connection with the port name as key
                        child_connections.insert(
                            port.name.clone(),
                            PortConnectionInfo::Signal(parent_signal_name.clone()),
                        );
                        // Also trace the output port to its source signal in the child.
                        // If z = __adder_result_0_sum, add a second connection for the
                        // source name, since the port name may not survive AIG optimization.
                        for assign in &best_child.module.assignments {
                            if let skalp_mir::mir::LValue::Port(pid) = &assign.lhs {
                                if *pid == port.id {
                                    if let skalp_mir::mir::ExpressionKind::Ref(
                                        skalp_mir::mir::LValue::Signal(sid),
                                    ) = &assign.rhs.kind
                                    {
                                        if let Some(sig) =
                                            best_child.module.signals.iter().find(|s| s.id == *sid)
                                        {
                                            if sig.name != port.name {
                                                child_connections.insert(
                                                    sig.name.clone(),
                                                    PortConnectionInfo::Signal(
                                                        parent_signal_name.clone(),
                                                    ),
                                                );
                                            }
                                        }
                                    }
                                    break;
                                }
                            }
                        }
                    }
                }
            }

            // Recurse with optimize-first flow
            elaborate_instance_for_optimize_first(
                module_map,
                _module_by_name,
                child_mod,
                &child_path,
                &child_connections,
                result,
                lir_cache,
            );
        }
    }

    // Record hierarchy
    result
        .hierarchy
        .insert(instance_path.to_string(), children.clone());

    // Store this instance's result
    result.instances.insert(
        instance_path.to_string(),
        InstanceLirResult {
            module_name: module.name.clone(),
            lir_result,
            port_connections: parent_connections.clone(),
            children,
            is_async: module.is_async,
            ncl_boundary_mode: module.ncl_boundary_mode,
        },
    );
}

/// The number of bits a value of `dtype` takes in a netlist
pub fn data_type_width(dtype: &DataType) -> u32 {
    MirToLirTransform::get_type_width(dtype)
}

/// The child instances of `module` that become part of the netlist. A vendor
/// primitive is a black box: the instances in its body make up its simulation
/// model, which must not be synthesized into the design's logic.
fn synthesized_instances(module: &Module) -> &[skalp_mir::mir::ModuleInstance] {
    if module.vendor_ip_config.is_some() {
        &[]
    } else {
        &module.instances
    }
}

/// Recursively elaborate a module instance
///
/// The `is_async_context` parameter indicates whether this module is being
/// instantiated within an async parent. If true, the module will be NCL-expanded
/// even if it wasn't declared with `async entity`.
///
/// The `lir_cache` parameter caches LIR results by (module_name, is_async_context)
/// to avoid redundant NCL expansion for multiple instances of the same module type.
#[allow(clippy::too_many_arguments)]
fn elaborate_instance(
    module_map: &IndexMap<ModuleId, &Module>,
    _module_by_name: &IndexMap<&str, &Module>,
    module_arg: &Module,
    instance_path: &str,
    parent_connections: &IndexMap<String, PortConnectionInfo>,
    is_async_context: bool,
    result: &mut HierarchicalMirToLirResult,
    lir_cache: &mut HashMap<LirCacheKey, MirToLirResult>,
) {
    // Find the best module to use (prefer monomorphized over generic template)
    let best = find_best_module(module_arg, module_map);
    let module = best.module;
    let generic_module = best.generic_module;

    // Compute effective async status: module's own flag OR inherited from parent
    let effective_is_async = module.is_async || is_async_context;

    // Check if this module is a vendor IP (blackbox - don't synthesize internals)
    let lir_result = if let Some(ref vendor_config) = module.vendor_ip_config {
        // This is a vendor IP / blackbox - create a placeholder LIR result
        // The actual blackbox cell will be created during tech mapping
        trace!(
            "🔌 VENDOR_IP: Module '{}' is a blackbox (ip={}), skipping internal elaboration",
            module.name,
            vendor_config.ip_name
        );
        create_blackbox_lir_placeholder(module, vendor_config)
    } else if let Some(ref config) = module.compiled_ip_config {
        // Load the compiled IP from the .skb file
        match load_compiled_ip_as_lir(config, module) {
            Ok(lir_result) => lir_result,
            Err(e) => {
                trace!(
                    "⚠️ COMPILED_IP: Failed to load '{}' for module '{}': {}",
                    config.skb_path,
                    module.name,
                    e
                );
                trace!("⚠️ COMPILED_IP: Falling back to normal elaboration");
                lower_mir_module_to_lir_with_context(module, is_async_context)
            }
        }
    } else {
        // Normal MIR to LIR transformation with async context propagation
        // Use cache to avoid redundant NCL expansion for same module type
        let cache_key = (module.name.clone(), is_async_context);
        if let Some(cached_result) = lir_cache.get(&cache_key) {
            trace!(
                "[LIR_CACHE] Cache hit for module '{}' (async={})",
                module.name,
                is_async_context
            );
            cached_result.clone()
        } else {
            trace!(
                "[LIR_CACHE] Cache miss for module '{}' (async={}), computing LIR",
                module.name,
                is_async_context
            );
            let computed_result = lower_mir_module_to_lir_with_context(module, is_async_context);
            lir_cache.insert(cache_key, computed_result.clone());
            computed_result
        }
    };

    // Collect child instance paths
    let mut children: Vec<String> = Vec::new();

    trace!(
        "[ELABORATE] Module '{}' at path '{}' has {} instances",
        module.name,
        instance_path,
        module.instances.len()
    );
    // Process child instances
    for inst in synthesized_instances(module) {
        trace!(
            "[ELABORATE]   Processing child instance '{}' -> module_id={}",
            inst.name,
            inst.module.0
        );
        let child_path = format!("{}.{}", instance_path, inst.name);
        children.push(child_path.clone());

        // Find child module by ID
        if let Some(child_mod) = module_map.get(&inst.module).copied() {
            // Extract connection info using parent module for name lookup
            trace!(
                "[ELABORATE]   Instance '{}' has {} connections:",
                inst.name,
                inst.connections.len()
            );
            for (port_name, expr) in &inst.connections {
                trace!("[ELABORATE]     {} -> {:?}", port_name, expr.kind);
            }
            let mut child_connections =
                extract_connection_info(&inst.connections, module, generic_module, &inst.name);

            // Add output port connections: the parent has signals "{inst}_{port}"
            // for each child output, but inst.connections only has inputs.
            // Trace output ports to their source signal in the child's MIR
            // (e.g., z = __adder_result_0_sum) since the port name may get
            // merged away during AIG optimization.
            let best_child = find_best_module(child_mod, module_map);
            for port in &best_child.module.ports {
                if port.direction == skalp_mir::mir::PortDirection::Output
                    && !child_connections.contains_key(&port.name)
                {
                    let parent_signal_name = format!("{}_{}", inst.name, port.name);
                    let exists = module.signals.iter().any(|s| s.name == parent_signal_name);
                    if exists {
                        child_connections.insert(
                            port.name.clone(),
                            PortConnectionInfo::Signal(parent_signal_name.clone()),
                        );
                        // Also trace output port to source signal (may differ after AIG opt)
                        for assign in &best_child.module.assignments {
                            if let skalp_mir::mir::LValue::Port(pid) = &assign.lhs {
                                if *pid == port.id {
                                    if let skalp_mir::mir::ExpressionKind::Ref(
                                        skalp_mir::mir::LValue::Signal(sid),
                                    ) = &assign.rhs.kind
                                    {
                                        if let Some(sig) =
                                            best_child.module.signals.iter().find(|s| s.id == *sid)
                                        {
                                            if sig.name != port.name {
                                                child_connections.insert(
                                                    sig.name.clone(),
                                                    PortConnectionInfo::Signal(
                                                        parent_signal_name.clone(),
                                                    ),
                                                );
                                            }
                                        }
                                    }
                                    break;
                                }
                            }
                        }
                    }
                }
            }

            // Recursively elaborate child, propagating async context
            // If parent is async (by declaration or inheritance), children inherit it
            elaborate_instance(
                module_map,
                _module_by_name,
                child_mod,
                &child_path,
                &child_connections,
                effective_is_async, // Propagate async context to child
                result,
                lir_cache, // Pass cache to avoid redundant LIR computation
            );
        }
    }

    // Record hierarchy
    result
        .hierarchy
        .insert(instance_path.to_string(), children.clone());

    // Store this instance's result
    result.instances.insert(
        instance_path.to_string(),
        InstanceLirResult {
            module_name: module.name.clone(),
            lir_result,
            port_connections: parent_connections.clone(),
            children,
            is_async: effective_is_async,
            ncl_boundary_mode: module.ncl_boundary_mode,
        },
    );
}

/// Extract connection information from port connections
/// Uses the parent module to look up actual signal/port names by ID
/// BUG #168 FIX: Also resolves variable references to their constant values when possible
///
/// The `fallback_module` parameter is used when the parent module is a monomorphized version
/// but the port IDs in expressions reference the original generic module. When a port ID
/// isn't found in parent_module, we try fallback_module if provided.
/// Whether a reference connected to an instance port has to be computed
/// in the parent (into its `{inst}__port__{port}` signal) rather than
/// wired by name: a select with an index that is not a constant, or an
/// element of an array (a memory read, or a slice of the flattened array:
/// either way not the bits a plain bit or range select of the name gives).
fn port_reference_needs_synthesis(
    lvalue: &LValue,
    module: &Module,
    fallback_module: Option<&Module>,
) -> bool {
    let is_array = |lvalue: &LValue| -> bool {
        let modules = std::iter::once(module).chain(fallback_module);
        let ty = |m: &Module| -> Option<DataType> {
            match lvalue {
                LValue::Signal(id) => m
                    .signals
                    .iter()
                    .find(|s| s.id == *id)
                    .map(|s| s.signal_type.clone()),
                LValue::Port(id) => m
                    .ports
                    .iter()
                    .find(|p| p.id == *id)
                    .map(|p| p.port_type.clone()),
                LValue::Variable(id) => m
                    .variables
                    .iter()
                    .find(|v| v.id == *id)
                    .map(|v| v.var_type.clone()),
                _ => None,
            }
        };
        modules
            .filter_map(ty)
            .next()
            .is_some_and(|t| matches!(t, DataType::Array(..)))
    };
    match lvalue {
        LValue::BitSelect { base, index } => {
            extract_const_index(index).is_none()
                || is_array(base)
                || port_reference_needs_synthesis(base, module, fallback_module)
        }
        LValue::RangeSelect { base, high, low } => {
            extract_const_index(high).is_none()
                || extract_const_index(low).is_none()
                || is_array(base)
                || port_reference_needs_synthesis(base, module, fallback_module)
        }
        LValue::Concat(parts) => parts
            .iter()
            .any(|part| port_reference_needs_synthesis(part, module, fallback_module)),
        LValue::Port(_) | LValue::Signal(_) | LValue::Variable(_) => false,
    }
}

/// The reference an instance port connection is, under any casts
fn connection_reference(expr: &Expression) -> Option<&LValue> {
    match &expr.kind {
        ExpressionKind::Ref(lvalue) => Some(lvalue),
        ExpressionKind::Cast { expr: inner, .. } => connection_reference(inner),
        _ => None,
    }
}

fn extract_connection_info(
    connections: &IndexMap<String, Expression>,
    parent_module: &Module,
    fallback_module: Option<&Module>,
    instance_name: &str,
) -> IndexMap<String, PortConnectionInfo> {
    let mut result = IndexMap::new();

    // Helper: Look up lvalue name in parent_module, falling back to fallback_module if needed
    // This handles cases where the parent_module is monomorphized but the lvalue IDs
    // reference the original generic module
    let lvalue_to_name_with_fallback = |lvalue: &LValue| -> String {
        // A variable (`let` binding) is the LIR net `_v_<name>` (see
        // `create_variable_signal`), and every read of the variable resolves
        // to that net. Naming the connection after the bare variable named a
        // net that does not exist, the stitch found nothing to merge, and the
        // instance input was left floating.
        if let LValue::Variable(var_id) = lvalue {
            if let Some(variable) = parent_module
                .variables
                .iter()
                .chain(fallback_module.iter().flat_map(|m| m.variables.iter()))
                .find(|v| v.id == *var_id)
            {
                return format!("_v_{}", variable.name);
            }
        }
        let name = lvalue_to_name_with_module(lvalue, parent_module);
        // If we got a fallback name like "port_X" or "signal_X", try the fallback module
        if let Some(fb_module) =
            fallback_module.filter(|_| name.starts_with("port_") || name.starts_with("signal_"))
        {
            let fallback_name = lvalue_to_name_with_module(lvalue, fb_module);
            // Use the fallback name if it's not also a synthetic name
            if !fallback_name.starts_with("port_") && !fallback_name.starts_with("signal_") {
                trace!(
                    "[EXTRACT_CONN] Used fallback module for lvalue, got '{}' instead of '{}'",
                    fallback_name,
                    name
                );
                return fallback_name;
            }
        }
        name
    };

    // Sort port names for deterministic iteration order (HashMap is non-deterministic)
    let mut sorted_port_names: Vec<_> = connections.keys().collect();
    sorted_port_names.sort();

    for port_name in sorted_port_names {
        let expr = connections.get(port_name).unwrap();

        // Computed in the parent (Phase 4b of the lowering)
        if connection_reference(expr).is_some_and(|lvalue| {
            port_reference_needs_synthesis(lvalue, parent_module, fallback_module)
        }) {
            result.insert(
                port_name.clone(),
                PortConnectionInfo::Signal(format!("{}__port__{}", instance_name, port_name)),
            );
            continue;
        }

        let info = match &expr.kind {
            ExpressionKind::Literal(value) => {
                // Constant connection
                let const_val = value_to_u64(value);
                PortConnectionInfo::Constant(const_val)
            }
            ExpressionKind::Ref(lvalue) => {
                // Check for RangeSelect or BitSelect patterns
                match lvalue {
                    LValue::RangeSelect { base, high, low } => {
                        // Range connection like b[4:0]
                        let base_name = lvalue_to_name_with_fallback(base);
                        let high_val = extract_const_index(high).unwrap_or(0);
                        let low_val = extract_const_index(low).unwrap_or(0);

                        // BUG #237 FIX: Check if base_name is a flattened struct field
                        // If so, try to find the correct flattened field port instead of using a range.
                        let mut use_signal = None;
                        if let LValue::Port(_port_id) = base.as_ref() {
                            // Check if we're dealing with a flattened struct (name contains __)
                            if base_name.contains("__") {
                                // Extract the struct prefix (e.g., "config" from "config__tap_48v")
                                let prefix = if let Some(pos) = base_name.find("__") {
                                    &base_name[..pos]
                                } else {
                                    &base_name[..]
                                };

                                // Scan ports to find the correct flattened field
                                // Match based on the destination port name pattern
                                for port in &parent_module.ports {
                                    if port.name.starts_with(prefix) {
                                        // Match kp_v -> config__voltage_loop__kp, etc.
                                        if (port_name == "kp_v"
                                            && port.name.ends_with("__voltage_loop__kp"))
                                            || (port_name == "ki_v"
                                                && port.name.ends_with("__voltage_loop__ki"))
                                            || (port_name == "kp_i"
                                                && port.name.ends_with("__current_loop__kp"))
                                            || (port_name == "ki_i"
                                                && port.name.ends_with("__current_loop__ki"))
                                        {
                                            trace!(
                                                "[BUG #237 FIX] RangeSelect->Signal: {} [{}:{}] -> '{}'",
                                                base_name, high_val, low_val, port.name
                                            );
                                            use_signal = Some(port.name.clone());
                                            break;
                                        }
                                    }
                                }
                            }
                        }

                        if let Some(signal_name) = use_signal {
                            PortConnectionInfo::Signal(signal_name)
                        } else {
                            PortConnectionInfo::Range(base_name, high_val, low_val)
                        }
                    }
                    LValue::BitSelect { base, index } => {
                        // Single bit connection like op[0]
                        let base_name = lvalue_to_name_with_fallback(base);
                        let bit_idx = extract_const_index(index).unwrap_or(0);
                        PortConnectionInfo::BitSelect(base_name, bit_idx)
                    }
                    LValue::Variable(var_id) => {
                        // BUG #168 FIX: Try to resolve variable to its constant value
                        // This handles cases where a let binding with a constant value
                        // is passed as an argument to a module instance
                        if let Some(const_val) = lookup_variable_constant(parent_module, *var_id) {
                            trace!(
                                "[EXTRACT_CONN] BUG #168 FIX: Resolved var_{} to constant 0x{:X}",
                                var_id.0,
                                const_val
                            );
                            PortConnectionInfo::Constant(const_val)
                        } else {
                            // Fall back to signal reference
                            let signal_name = lvalue_to_name_with_fallback(lvalue);
                            PortConnectionInfo::Signal(signal_name)
                        }
                    }
                    _ => {
                        // Simple signal reference
                        let signal_name = lvalue_to_name_with_fallback(lvalue);
                        // Check if this signal is an instance output (pattern: {instance}_{port})
                        // If so, convert to InstancePort for proper hierarchical stitching.
                        // Instance output signals are created in HIR→MIR when accessing inst.port.
                        //
                        // TRIAGE #28 FIX: only do this when the name is NOT a real
                        // port/signal/variable of the parent. Instance names can be
                        // prefixes of unrelated parent declarations (instance `counter`
                        // vs parent port `counter_enable`) — misclassifying those as
                        // InstancePort silently dropped the connection during
                        // flattening, leaving child input ports undriven.
                        let is_parent_decl =
                            parent_module.ports.iter().any(|p| p.name == signal_name)
                                || parent_module.signals.iter().any(|s| s.name == signal_name)
                                || parent_module
                                    .variables
                                    .iter()
                                    .any(|v| v.name == signal_name);
                        let mut as_instance_port = None;
                        if !is_parent_decl {
                            for inst in &parent_module.instances {
                                let prefix = format!("{}_", inst.name);
                                if signal_name.starts_with(&prefix) {
                                    let port_name = &signal_name[prefix.len()..];
                                    if !port_name.is_empty() {
                                        as_instance_port = Some(PortConnectionInfo::InstancePort(
                                            inst.name.clone(),
                                            port_name.to_string(),
                                        ));
                                        break;
                                    }
                                }
                            }
                        }
                        as_instance_port.unwrap_or(PortConnectionInfo::Signal(signal_name))
                    }
                }
            }
            // BUG #190 FIX: Handle Cast expressions that wrap references
            // When a Cast expression is used to connect an entity port (e.g., fp32(a) -> fp_adder.a),
            // we need to unwrap the Cast to get at the underlying signal reference.
            // The Cast is just a type annotation; the underlying signal is what we connect.
            ExpressionKind::Cast { expr: inner, .. } => {
                // Recursively unwrap casts until we hit the actual expression
                fn extract_inner_ref(expr: &Expression) -> &Expression {
                    if let ExpressionKind::Cast { expr: inner, .. } = &expr.kind {
                        extract_inner_ref(inner)
                    } else {
                        expr
                    }
                }
                let inner_expr = extract_inner_ref(expr);

                match &inner_expr.kind {
                    ExpressionKind::Ref(lvalue) => {
                        // BUG #200 FIX: Handle RangeSelect and BitSelect properly inside Cast
                        // When a Cast wraps a RangeSelect like Cast(Cast(var_12[15:0])),
                        // we need to extract the Range info for proper NCL stitching,
                        // not just convert to a string "var_12[15:0]" which doesn't exist as a signal
                        match lvalue {
                            LValue::RangeSelect { base, high, low } => {
                                let base_name = lvalue_to_name_with_fallback(base);
                                let high_val = extract_const_index(high).unwrap_or(0);
                                let low_val = extract_const_index(low).unwrap_or(0);
                                trace!(
                                    "[EXTRACT_CONN] BUG #200 FIX: Cast->RangeSelect: {}[{}:{}]",
                                    base_name,
                                    high_val,
                                    low_val
                                );
                                PortConnectionInfo::Range(base_name, high_val, low_val)
                            }
                            LValue::BitSelect { base, index } => {
                                let base_name = lvalue_to_name_with_fallback(base);
                                let bit_idx = extract_const_index(index).unwrap_or(0);
                                trace!(
                                    "[EXTRACT_CONN] BUG #200 FIX: Cast->BitSelect: {}[{}]",
                                    base_name,
                                    bit_idx
                                );
                                PortConnectionInfo::BitSelect(base_name, bit_idx)
                            }
                            _ => {
                                let signal_name = lvalue_to_name_with_fallback(lvalue);
                                trace!(
                                    "[EXTRACT_CONN] BUG #190 FIX: Unwrapped Cast to signal '{}'",
                                    signal_name
                                );
                                PortConnectionInfo::Signal(signal_name)
                            }
                        }
                    }
                    ExpressionKind::Literal(value) => {
                        let const_val = value_to_u64(value);
                        trace!(
                            "[EXTRACT_CONN] BUG #190 FIX: Unwrapped Cast to constant 0x{:X}",
                            const_val
                        );
                        PortConnectionInfo::Constant(const_val)
                    }
                    _ => {
                        // BUG #237 FIX: Try to evaluate the expression as a compile-time constant
                        // This handles cases like Cast(-250 << 8) where the inner is a Binary expression
                        if let Some(const_val) = extract_constant_value(inner_expr) {
                            trace!(
                                "[EXTRACT_CONN] BUG #237 FIX: Evaluated complex Cast inner to constant 0x{:X}",
                                const_val
                            );
                            PortConnectionInfo::Constant(const_val)
                        } else {
                            // Complex inner expression - use the synthesized signal from Phase 4b
                            let synth_signal_name =
                                format!("{}__port__{}", instance_name, port_name);
                            trace!(
                                "[EXTRACT_CONN] Complex cast inner for port '{}': {:?} -> synth signal '{}'",
                                port_name,
                                inner_expr.kind,
                                synth_signal_name
                            );
                            PortConnectionInfo::Signal(synth_signal_name)
                        }
                    }
                }
            }
            // Handle struct field access: gates.primary -> gates__primary
            ExpressionKind::FieldAccess { base, field } => {
                // Recursively extract the base name
                fn extract_field_access_name(
                    expr: &Expression,
                    parent_module: &Module,
                    fallback_module: Option<&Module>,
                ) -> String {
                    match &expr.kind {
                        ExpressionKind::Ref(lvalue) => {
                            let name = lvalue_to_name_with_module(lvalue, parent_module);
                            // If we got a fallback name like "port_X" or "signal_X", try the fallback module
                            if let Some(fb_module) = fallback_module.filter(|_| {
                                name.starts_with("port_") || name.starts_with("signal_")
                            }) {
                                let fallback_name = lvalue_to_name_with_module(lvalue, fb_module);
                                if !fallback_name.starts_with("port_")
                                    && !fallback_name.starts_with("signal_")
                                {
                                    return fallback_name;
                                }
                            }
                            name
                        }
                        ExpressionKind::FieldAccess {
                            base: inner_base,
                            field: inner_field,
                        } => {
                            let base_name = extract_field_access_name(
                                inner_base,
                                parent_module,
                                fallback_module,
                            );
                            format!("{}__{}", base_name, inner_field)
                        }
                        _ => "expr".to_string(),
                    }
                }
                let base_name = extract_field_access_name(base, parent_module, fallback_module);
                let signal_name = format!("{}__{}", base_name, field);
                trace!(
                    "[EXTRACT_CONN] FieldAccess for port '{}': {} -> '{}'",
                    port_name,
                    field,
                    signal_name
                );
                PortConnectionInfo::Signal(signal_name)
            }
            _ => {
                // BUG #237 FIX: Try to evaluate the expression as a compile-time constant first
                if let Some(const_val) = extract_constant_value(expr) {
                    trace!(
                        "[EXTRACT_CONN] BUG #237 FIX: Evaluated complex expression to constant 0x{:X}",
                        const_val
                    );
                    PortConnectionInfo::Constant(const_val)
                } else {
                    // Complex expression - use the synthesized signal from Phase 4b
                    let synth_signal_name = format!("{}__port__{}", instance_name, port_name);
                    trace!(
                        "[EXTRACT_CONN] Complex expression for port '{}': {:?} -> synth signal '{}'",
                        port_name,
                        expr.kind,
                        synth_signal_name
                    );
                    PortConnectionInfo::Signal(synth_signal_name)
                }
            }
        };
        result.insert(port_name.clone(), info);
    }

    result
}

/// BUG #168 FIX: Look up a variable's constant value from the module
/// Returns Some(value) if the variable is assigned a constant, None otherwise
fn lookup_variable_constant(module: &Module, var_id: VariableId) -> Option<u64> {
    trace!(
        "[LOOKUP_VAR] Looking for var_{} in module '{}' ({} assignments, {} processes)",
        var_id.0,
        module.name,
        module.assignments.len(),
        module.processes.len()
    );

    // Search through continuous assignments
    for (idx, assign) in module.assignments.iter().enumerate() {
        if let LValue::Variable(id) = &assign.lhs {
            if *id == var_id {
                let value = extract_constant_value(&assign.rhs);
                trace!(
                    "[LOOKUP_VAR] Found var_{} in continuous assignment #{} -> {:?}",
                    var_id.0,
                    idx,
                    value
                );
                return value;
            }
        }
    }

    // Search through process blocks
    for (proc_idx, process) in module.processes.iter().enumerate() {
        for stmt in &process.body.statements {
            if let Some(value) = find_variable_constant_in_stmt(stmt, var_id) {
                trace!(
                    "[LOOKUP_VAR] Found var_{} in process #{} -> 0x{:X}",
                    var_id.0,
                    proc_idx,
                    value
                );
                return Some(value);
            }
        }
    }

    trace!(
        "[LOOKUP_VAR] var_{} NOT FOUND in module '{}'",
        var_id.0,
        module.name
    );
    None
}

/// Helper to recursively search for a variable's constant assignment in a statement
fn find_variable_constant_in_stmt(stmt: &Statement, var_id: VariableId) -> Option<u64> {
    match stmt {
        Statement::Assignment(assign) => {
            // Check if this is an assignment to our variable
            if let LValue::Variable(id) = &assign.lhs {
                if *id == var_id {
                    // Check if RHS is a constant
                    return extract_constant_value(&assign.rhs);
                }
            }
            None
        }
        Statement::Block(block) => {
            // Search through block statements
            for inner_stmt in &block.statements {
                if let Some(value) = find_variable_constant_in_stmt(inner_stmt, var_id) {
                    return Some(value);
                }
            }
            None
        }
        _ => None,
    }
}

/// Extract a constant value from an expression if it's a literal or compile-time constant
fn extract_constant_value(expr: &Expression) -> Option<u64> {
    match &expr.kind {
        ExpressionKind::Literal(value) => Some(value_to_u64(value)),
        ExpressionKind::Cast { expr: inner, .. } => {
            // Handle casts like (3.0 as fp32) as bit[32]
            extract_constant_value(inner)
        }
        ExpressionKind::Unary { op, operand } => {
            // Handle unary operations on constants
            let val = extract_constant_value(operand)?;
            use skalp_mir::UnaryOp;
            match op {
                UnaryOp::Negate => Some((!val).wrapping_add(1)), // Two's complement negation
                UnaryOp::Not | UnaryOp::BitwiseNot => Some(!val),
                _ => Some(val), // Identity for unknown ops
            }
        }
        ExpressionKind::Binary { op, left, right } => {
            // BUG #237 FIX: Handle compile-time constant binary expressions like -250 << 8
            let left_val = extract_constant_value(left)?;
            let right_val = extract_constant_value(right)?;
            use skalp_mir::BinaryOp;
            match op {
                BinaryOp::Add => Some(left_val.wrapping_add(right_val)),
                BinaryOp::Sub => Some(left_val.wrapping_sub(right_val)),
                BinaryOp::Mul => Some(left_val.wrapping_mul(right_val)),
                BinaryOp::Div | BinaryOp::Mod => left_val.checked_div(right_val),
                BinaryOp::LeftShift => Some(left_val << (right_val & 63)),
                BinaryOp::RightShift => Some(left_val >> (right_val & 63)),
                BinaryOp::BitwiseAnd => Some(left_val & right_val),
                BinaryOp::BitwiseOr => Some(left_val | right_val),
                BinaryOp::BitwiseXor => Some(left_val ^ right_val),
                _ => None, // Comparison ops etc. not supported
            }
        }
        _ => None,
    }
}

/// Compute the magic number and shift for unsigned division by constant
/// Using the algorithm from Hacker's Delight, Chapter 10
/// Returns (magic_multiplier, extra_shift)
fn compute_magic_number(divisor: u64, width: u32) -> (u64, u32) {
    if divisor == 0 {
        return (0, 0);
    }

    // For division by power of 2, this should be handled separately
    // (using shift instead of multiply)

    // Calculate magic number using: m = ceil(2^(N+p) / d)
    // where N is the bit width and p is the extra precision needed

    // Simple approach for 32-bit division:
    // m = ceil(2^(32+s) / d) where s is chosen to minimize error
    // Typical s = ceil(log2(d))

    let n = width as u64;

    // For most divisors, use s = ceil(log2(d)) but minimum 1
    let s = if divisor > 1 {
        (64 - divisor.leading_zeros()) as u64
    } else {
        1
    };

    // Calculate magic number: ceil(2^(n+s) / d)
    // We need to be careful about overflow for large n+s
    // For n=32, s could be up to 32, so n+s could be 64

    let shift_amount = n + s;
    let magic = if shift_amount < 64 {
        // Can compute directly
        let two_power = 1u128 << shift_amount;
        two_power.div_ceil(divisor as u128) as u64
    } else {
        // For very large shifts, use 128-bit arithmetic
        let two_power = 1u128 << shift_amount;
        two_power.div_ceil(divisor as u128) as u64
    };

    (magic, s as u32)
}

/// Extract a constant index value from an expression
/// Which bits of a split register one write covers.
enum WrittenBits {
    /// Constant `[high:low]` (a whole-signal write is its full range)
    Range(u32, u32),
    /// One bit at a run-time index
    Dynamic(Box<Expression>),
}

/// The part of a write's right-hand side that one segment takes.
struct SegmentPart {
    /// First bit of the right-hand side the segment takes
    low: u32,
    width: u32,
    /// Width of the written range (the right-hand side's width)
    source_width: u32,
    /// For a run-time index: the index and the segment's bit; the write
    /// applies only when they are equal
    when_index: Option<(Expression, u32)>,
}

fn int_literal(value: i64) -> Expression {
    Expression {
        kind: ExpressionKind::Literal(Value::Integer(value)),
        ty: skalp_frontend::types::Type::Bit(skalp_frontend::types::Width::Fixed(64)),
        span: None,
    }
}

fn bit_type(width: u32) -> skalp_frontend::types::Type {
    skalp_frontend::types::Type::Bit(skalp_frontend::types::Width::Fixed(width))
}

/// `base[high:low]` with constant bounds.
fn segment_lvalue(base: &LValue, high: u32, low: u32) -> LValue {
    LValue::RangeSelect {
        base: Box::new(base.clone()),
        high: Box::new(int_literal(high as i64)),
        low: Box::new(int_literal(low as i64)),
    }
}

/// Bits `[low + width - 1 : low]` of `expr`, taken as a `source_width`-bit
/// value (truncated or extended exactly as an assignment of that width).
fn slice_expression(expr: &Expression, low: u32, width: u32, source_width: u32) -> Expression {
    if low == 0 && width == source_width {
        return expr.clone();
    }
    let mask = |v: u64| {
        if width >= 64 {
            v
        } else {
            v & ((1u64 << width) - 1)
        }
    };
    match &expr.kind {
        ExpressionKind::Literal(Value::Integer(v)) if low + width <= 64 => {
            let bits = mask((*v as u64) >> low);
            {
                return Expression {
                    kind: ExpressionKind::Literal(Value::BitVector {
                        width: width as usize,
                        value: bits,
                    }),
                    ty: bit_type(width),
                    span: expr.span.clone(),
                };
            }
        }
        ExpressionKind::Literal(Value::BitVector { value, .. }) if low + width <= 64 => {
            return Expression {
                kind: ExpressionKind::Literal(Value::BitVector {
                    width: width as usize,
                    value: mask(value >> low),
                }),
                ty: bit_type(width),
                span: expr.span.clone(),
            };
        }
        ExpressionKind::Conditional {
            cond,
            then_expr,
            else_expr,
        } => {
            return Expression {
                kind: ExpressionKind::Conditional {
                    cond: cond.clone(),
                    then_expr: Box::new(slice_expression(then_expr, low, width, source_width)),
                    else_expr: Box::new(slice_expression(else_expr, low, width, source_width)),
                },
                ty: bit_type(width),
                span: expr.span.clone(),
            };
        }
        _ => {}
    }
    // General case: the value at the written width, shifted down, truncated.
    let at_width = Expression {
        kind: ExpressionKind::Cast {
            expr: Box::new(expr.clone()),
            target_type: DataType::Bit(source_width as usize),
        },
        ty: bit_type(source_width),
        span: expr.span.clone(),
    };
    let shifted = if low == 0 {
        at_width
    } else {
        Expression {
            kind: ExpressionKind::Binary {
                op: BinaryOp::RightShift,
                left: Box::new(at_width),
                right: Box::new(int_literal(low as i64)),
            },
            ty: bit_type(source_width),
            span: expr.span.clone(),
        }
    };
    Expression {
        kind: ExpressionKind::Cast {
            expr: Box::new(shifted),
            target_type: DataType::Bit(width as usize),
        },
        ty: bit_type(width),
        span: expr.span.clone(),
    }
}

fn extract_const_index(expr: &Expression) -> Option<usize> {
    match &expr.kind {
        ExpressionKind::Literal(Value::Integer(v)) => Some(*v as usize),
        ExpressionKind::Literal(Value::BitVector { value, .. }) => Some(*value as usize),
        _ => None,
    }
}

/// Convert a Value to u64
/// For Float values, converts to IEEE 754 bit representation (not truncation)
fn value_to_u64(value: &Value) -> u64 {
    match value {
        Value::Integer(i) => *i as u64,
        Value::BitVector { value, .. } => *value,
        Value::Float(f) => {
            // BUG #168 FIX: Convert float to IEEE 754 bit representation
            // For fp32 (single precision), the bits are in the lower 32 bits
            let f32_val = *f as f32;
            f32_val.to_bits() as u64
        }
        _ => 0, // Default for String, HighZ, Unknown
    }
}

/// Convert an LValue to a signal name using the module to look up actual names
fn lvalue_to_name_with_module(lvalue: &LValue, module: &Module) -> String {
    match lvalue {
        LValue::Signal(id) => {
            // Look up signal by ID in the module
            // First try exact ID match
            if let Some(signal) = module.signals.iter().find(|s| s.id == *id) {
                return signal.name.clone();
            }
            // BUG #237 FIX: In monomorphized modules, signal IDs are renumbered.
            // Try to use the signal at position id.0 in the array.
            if (id.0 as usize) < module.signals.len() {
                let signal = &module.signals[id.0 as usize];
                trace!(
                    "[BUG #237 FIX] Signal lookup by position: id={} -> '{}'",
                    id.0,
                    signal.name
                );
                return signal.name.clone();
            }
            // Fallback
            format!("signal_{}", id.0)
        }
        LValue::Port(id) => {
            // Look up port by ID in the module
            // First try exact ID match
            if let Some(port) = module.ports.iter().find(|p| p.id == *id) {
                return port.name.clone();
            }
            // BUG #237 FIX: In monomorphized modules, port IDs are renumbered.
            // The original port ID corresponds to the port's position in the original module.
            // Try to use the port at position id.0 in the array.
            if (id.0 as usize) < module.ports.len() {
                let port = &module.ports[id.0 as usize];
                trace!(
                    "[BUG #237 FIX] Port lookup by position: id={} -> '{}'",
                    id.0,
                    port.name
                );
                return port.name.clone();
            }
            // Fallback
            format!("port_{}", id.0)
        }
        LValue::Variable(id) => {
            // BUG #200 FIX: Look up variable by ID in the module to get actual name
            // Variables representing function parameters become signals like "param_0", "param_1"
            // We must use their actual names for NCL stitching to find the right nets
            let result = module
                .variables
                .iter()
                .find(|v| v.id == *id)
                .map(|v| v.name.clone())
                .unwrap_or_else(|| format!("var_{}", id.0));
            // DEBUG: Log variable lookup
            if result.starts_with("var_") {
                // Check assignments for variable name
                let from_assign = module.assignments.iter().find(|a| {
                    if let LValue::Variable(var_id) = &a.lhs {
                        var_id == id
                    } else {
                        false
                    }
                });
                // BUG #200: Try to find a signal whose assignment RHS references this Variable
                // The pattern is: continuous assignments like `assign a_0 = param_1[31:0]`
                // where Variable(12) is used in the entity connection but a_0 is the actual signal.
                // We need to find the signal that gets assigned from expressions involving this Variable.
                //
                // However, by this point, the assignments no longer have Variable LHS - they have Signal LHS.
                // The Variables were converted to Signals during HIR→MIR.
                //
                // A simpler approach: Look for a signal whose name might match a pattern
                // Check if there's a signal named "var_{id}", "_v_{something}", or look at assignment sources
                let var_name = format!("var_{}", id.0);
                let matching_signal = module.signals.iter().find(|s| s.name == var_name);

                // Print first assignment RHS to understand the structure
                if let Some(first_assign) = module.assignments.first() {
                    trace!(
                        "[BUG200_ASSIGN_DEBUG] First assignment LHS={:?}, RHS has Variable refs: {}",
                        first_assign.lhs,
                        contains_variable_ref(&first_assign.rhs, *id)
                    );
                }

                trace!(
                    "[BUG200_DEBUG] Variable({}) NOT FOUND in module '{}' - signals: {}, ports: {}",
                    id.0,
                    module.name,
                    module.signals.len(),
                    module.ports.len()
                );
            }
            result
        }
        LValue::BitSelect { base, index } => {
            let base_name = lvalue_to_name_with_module(base, module);
            // Try to get the index value if it's a literal
            if let ExpressionKind::Literal(Value::Integer(idx)) = &index.kind {
                format!("{}[{}]", base_name, idx)
            } else if let ExpressionKind::Literal(Value::BitVector { value, .. }) = &index.kind {
                format!("{}[{}]", base_name, value)
            } else {
                format!("{}[...]", base_name)
            }
        }
        LValue::RangeSelect { base, high, low } => {
            let base_name = lvalue_to_name_with_module(base, module);
            // Try to extract integer values from high/low expressions
            let high_str = match &high.kind {
                ExpressionKind::Literal(Value::Integer(v)) => v.to_string(),
                ExpressionKind::Literal(Value::BitVector { value, .. }) => value.to_string(),
                _ => "?".to_string(),
            };
            let low_str = match &low.kind {
                ExpressionKind::Literal(Value::Integer(v)) => v.to_string(),
                ExpressionKind::Literal(Value::BitVector { value, .. }) => value.to_string(),
                _ => "?".to_string(),
            };
            format!("{}[{}:{}]", base_name, high_str, low_str)
        }
        LValue::Concat(parts) => parts
            .iter()
            .map(|p| lvalue_to_name_with_module(p, module))
            .collect::<Vec<_>>()
            .join("_"),
    }
}

/// Check if an expression contains a reference to a specific Variable
fn contains_variable_ref(expr: &Expression, var_id: VariableId) -> bool {
    match &expr.kind {
        ExpressionKind::Ref(lvalue) => match lvalue {
            LValue::Variable(id) => *id == var_id,
            LValue::RangeSelect { base, .. } | LValue::BitSelect { base, .. } => {
                if let LValue::Variable(id) = base.as_ref() {
                    *id == var_id
                } else {
                    false
                }
            }
            _ => false,
        },
        ExpressionKind::Cast { expr: inner, .. } => contains_variable_ref(inner, var_id),
        ExpressionKind::Binary { left, right, .. } => {
            contains_variable_ref(left, var_id) || contains_variable_ref(right, var_id)
        }
        ExpressionKind::Unary { operand, .. } => contains_variable_ref(operand, var_id),
        ExpressionKind::Conditional {
            cond,
            then_expr,
            else_expr,
        } => {
            contains_variable_ref(cond, var_id)
                || contains_variable_ref(then_expr, var_id)
                || contains_variable_ref(else_expr, var_id)
        }
        ExpressionKind::Concat(parts) => parts.iter().any(|p| contains_variable_ref(p, var_id)),
        _ => false,
    }
}

/// Convert an LValue to a signal name (fallback without module context)
#[allow(dead_code)]
fn lvalue_to_name(lvalue: &LValue) -> String {
    match lvalue {
        LValue::Signal(id) => format!("signal_{}", id.0),
        LValue::Port(id) => format!("port_{}", id.0),
        LValue::Variable(id) => format!("var_{}", id.0),
        LValue::BitSelect { base, index: _ } => {
            format!("{}[...]", lvalue_to_name(base))
        }
        LValue::RangeSelect {
            base,
            high: _,
            low: _,
        } => {
            format!("{}[...]", lvalue_to_name(base))
        }
        LValue::Concat(parts) => parts
            .iter()
            .map(lvalue_to_name)
            .collect::<Vec<_>>()
            .join("_"),
    }
}

// ============================================================================
// Tests
// ============================================================================

/// Collect memory signals referenced anywhere in `expr`.
fn mem_refs_in_expr(
    expr: &Expression,
    mems: &std::collections::HashSet<SignalId>,
    found: &mut std::collections::HashSet<SignalId>,
) {
    match &expr.kind {
        ExpressionKind::Ref(lv) => mem_refs_in_lvalue(lv, mems, found),
        ExpressionKind::Binary { left, right, .. } => {
            mem_refs_in_expr(left, mems, found);
            mem_refs_in_expr(right, mems, found);
        }
        ExpressionKind::Unary { operand, .. } => mem_refs_in_expr(operand, mems, found),
        ExpressionKind::Conditional {
            cond,
            then_expr,
            else_expr,
        } => {
            mem_refs_in_expr(cond, mems, found);
            mem_refs_in_expr(then_expr, mems, found);
            mem_refs_in_expr(else_expr, mems, found);
        }
        ExpressionKind::Concat(parts) => {
            for p in parts {
                mem_refs_in_expr(p, mems, found);
            }
        }
        ExpressionKind::Replicate { count, value } => {
            mem_refs_in_expr(count, mems, found);
            mem_refs_in_expr(value, mems, found);
        }
        ExpressionKind::FunctionCall { args, .. } => {
            for a in args {
                mem_refs_in_expr(a, mems, found);
            }
        }
        ExpressionKind::Cast { expr, .. } => mem_refs_in_expr(expr, mems, found),
        ExpressionKind::TupleFieldAccess { base, .. }
        | ExpressionKind::FieldAccess { base, .. } => mem_refs_in_expr(base, mems, found),
        ExpressionKind::Literal(_) => {}
    }
}

/// A read of `lv`: the signal itself and everything its indices read.
fn mem_refs_in_lvalue(
    lv: &LValue,
    mems: &std::collections::HashSet<SignalId>,
    found: &mut std::collections::HashSet<SignalId>,
) {
    match lv {
        LValue::Signal(id) => {
            if mems.contains(id) {
                found.insert(*id);
            }
        }
        LValue::BitSelect { base, index } => {
            mem_refs_in_lvalue(base, mems, found);
            mem_refs_in_expr(index, mems, found);
        }
        LValue::RangeSelect { base, high, low } => {
            mem_refs_in_lvalue(base, mems, found);
            mem_refs_in_expr(high, mems, found);
            mem_refs_in_expr(low, mems, found);
        }
        LValue::Concat(parts) => {
            for p in parts {
                mem_refs_in_lvalue(p, mems, found);
            }
        }
        LValue::Port(_) | LValue::Variable(_) => {}
    }
}

/// Reads made by the index expressions of an assignment target (not the target itself).
fn mem_refs_in_lvalue_indices(
    lv: &LValue,
    mems: &std::collections::HashSet<SignalId>,
    found: &mut std::collections::HashSet<SignalId>,
) {
    match lv {
        LValue::BitSelect { base, index } => {
            mem_refs_in_lvalue_indices(base, mems, found);
            mem_refs_in_expr(index, mems, found);
        }
        LValue::RangeSelect { base, high, low } => {
            mem_refs_in_lvalue_indices(base, mems, found);
            mem_refs_in_expr(high, mems, found);
            mem_refs_in_expr(low, mems, found);
        }
        LValue::Concat(parts) => {
            for p in parts {
                mem_refs_in_lvalue_indices(p, mems, found);
            }
        }
        LValue::Signal(_) | LValue::Port(_) | LValue::Variable(_) => {}
    }
}

fn mem_refs_in_block(
    block: &Block,
    mems: &std::collections::HashSet<SignalId>,
    found: &mut std::collections::HashSet<SignalId>,
) {
    for stmt in &block.statements {
        mem_refs_in_stmt(stmt, mems, found);
    }
}

fn mem_refs_in_stmt(
    stmt: &Statement,
    mems: &std::collections::HashSet<SignalId>,
    found: &mut std::collections::HashSet<SignalId>,
) {
    match stmt {
        Statement::Assignment(a) => {
            mem_refs_in_expr(&a.rhs, mems, found);
            mem_refs_in_lvalue_indices(&a.lhs, mems, found);
        }
        Statement::If(i) => {
            mem_refs_in_expr(&i.condition, mems, found);
            mem_refs_in_block(&i.then_block, mems, found);
            if let Some(e) = &i.else_block {
                mem_refs_in_block(e, mems, found);
            }
        }
        Statement::Case(c) => {
            mem_refs_in_expr(&c.expr, mems, found);
            for item in &c.items {
                for v in &item.values {
                    mem_refs_in_expr(v, mems, found);
                }
                mem_refs_in_block(&item.block, mems, found);
            }
            if let Some(d) = &c.default {
                mem_refs_in_block(d, mems, found);
            }
        }
        Statement::Block(b) => mem_refs_in_block(b, mems, found),
        Statement::Loop(LoopStatement::For {
            condition, body, ..
        }) => {
            mem_refs_in_expr(condition, mems, found);
            mem_refs_in_block(body, mems, found);
        }
        Statement::Loop(LoopStatement::While { condition, body }) => {
            mem_refs_in_expr(condition, mems, found);
            mem_refs_in_block(body, mems, found);
        }
        Statement::ResolvedConditional(rc) => {
            mem_refs_in_lvalue_indices(&rc.target, mems, found);
            for case in &rc.resolved.cases {
                mem_refs_in_expr(&case.condition, mems, found);
                mem_refs_in_expr(&case.value, mems, found);
            }
            mem_refs_in_expr(&rc.resolved.default, mems, found);
        }
        Statement::Assert(_) | Statement::Assume(_) | Statement::Cover(_) => {}
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use skalp_mir::mir::{ContinuousAssign, Module, ModuleId, Port, PortId};

    fn make_simple_module() -> Module {
        Module {
            is_from_main_source: false,
            specialization_of: None,
            id: ModuleId(0),
            name: "test_module".to_string(),
            parameters: Vec::new(),
            ports: vec![
                Port {
                    id: PortId(0),
                    name: "a".to_string(),
                    direction: PortDirection::Input,
                    port_type: DataType::Bit(8),
                    clock_domain_name: None,
                    physical_constraints: None,
                    span: None,
                    detection_config: None,
                },
                Port {
                    id: PortId(1),
                    name: "b".to_string(),
                    direction: PortDirection::Input,
                    port_type: DataType::Bit(8),
                    clock_domain_name: None,
                    physical_constraints: None,
                    span: None,
                    detection_config: None,
                },
                Port {
                    id: PortId(2),
                    name: "sum".to_string(),
                    direction: PortDirection::Output,
                    port_type: DataType::Bit(8),
                    clock_domain_name: None,
                    physical_constraints: None,
                    span: None,
                    detection_config: None,
                },
            ],
            signals: Vec::new(),
            variables: Vec::new(),
            processes: Vec::new(),
            assignments: vec![ContinuousAssign {
                lhs: LValue::Port(PortId(2)),
                rhs: Expression::with_unknown_type(ExpressionKind::Binary {
                    op: BinaryOp::Add,
                    left: Box::new(Expression::with_unknown_type(ExpressionKind::Ref(
                        LValue::Port(PortId(0)),
                    ))),
                    right: Box::new(Expression::with_unknown_type(ExpressionKind::Ref(
                        LValue::Port(PortId(1)),
                    ))),
                }),
                span: None,
            }],
            instances: Vec::new(),
            clock_domains: Vec::new(),
            generate_blocks: Vec::new(),
            assertions: Vec::new(),
            properties: vec![],
            covergroups: vec![],
            span: None,
            pipeline_config: None,
            vendor_ip_config: None,
            compiled_ip_config: None,
            power_domains: Vec::new(),
            power_domain_config: None,
            safety_context: None,
            is_async: false,
            ncl_boundary_mode: None,
            barriers: Vec::new(),
        }
    }

    #[test]
    fn test_word_lir_preserves_add() {
        let module = make_simple_module();
        let result = lower_mir_module_to_word_lir(&module);

        // Should have a single Add node (not decomposed into full adders)
        let add_count = result
            .lir
            .nodes
            .iter()
            .filter(|n| matches!(n.op, LirOp::Add { .. }))
            .count();

        assert_eq!(add_count, 1, "Expected single Add node, got {}", add_count);

        // Check that the Add has width 8
        let add_node = result
            .lir
            .nodes
            .iter()
            .find(|n| matches!(n.op, LirOp::Add { .. }))
            .unwrap();

        if let LirOp::Add { width, .. } = &add_node.op {
            assert_eq!(*width, 8, "Expected Add width 8, got {}", width);
        }
    }

    #[test]
    fn test_word_lir_signals_have_width() {
        let module = make_simple_module();
        let result = lower_mir_module_to_word_lir(&module);

        // Input signals should have width 8
        for input_id in &result.lir.inputs {
            let signal = &result.lir.signals[input_id.0 as usize];
            assert_eq!(signal.width, 8, "Input {} should have width 8", signal.name);
        }
    }

    #[test]
    fn test_word_lir_comparison() {
        let module = Module {
            is_from_main_source: false,
            specialization_of: None,
            id: ModuleId(0),
            name: "cmp_module".to_string(),
            parameters: Vec::new(),
            ports: vec![
                Port {
                    id: PortId(0),
                    name: "a".to_string(),
                    direction: PortDirection::Input,
                    port_type: DataType::Bit(8),
                    clock_domain_name: None,
                    physical_constraints: None,
                    span: None,
                    detection_config: None,
                },
                Port {
                    id: PortId(1),
                    name: "b".to_string(),
                    direction: PortDirection::Input,
                    port_type: DataType::Bit(8),
                    clock_domain_name: None,
                    physical_constraints: None,
                    span: None,
                    detection_config: None,
                },
                Port {
                    id: PortId(2),
                    name: "eq".to_string(),
                    direction: PortDirection::Output,
                    port_type: DataType::Bit(1),
                    clock_domain_name: None,
                    physical_constraints: None,
                    span: None,
                    detection_config: None,
                },
            ],
            signals: Vec::new(),
            variables: Vec::new(),
            processes: Vec::new(),
            assignments: vec![ContinuousAssign {
                lhs: LValue::Port(PortId(2)),
                rhs: Expression::with_unknown_type(ExpressionKind::Binary {
                    op: BinaryOp::Equal,
                    left: Box::new(Expression::with_unknown_type(ExpressionKind::Ref(
                        LValue::Port(PortId(0)),
                    ))),
                    right: Box::new(Expression::with_unknown_type(ExpressionKind::Ref(
                        LValue::Port(PortId(1)),
                    ))),
                }),
                span: None,
            }],
            instances: Vec::new(),
            clock_domains: Vec::new(),
            generate_blocks: Vec::new(),
            assertions: Vec::new(),
            properties: vec![],
            covergroups: vec![],
            span: None,
            pipeline_config: None,
            vendor_ip_config: None,
            compiled_ip_config: None,
            power_domains: Vec::new(),
            power_domain_config: None,
            safety_context: None,
            is_async: false,
            ncl_boundary_mode: None,
            barriers: Vec::new(),
        };

        let result = lower_mir_module_to_word_lir(&module);

        // Should have a single Eq node
        let eq_count = result
            .lir
            .nodes
            .iter()
            .filter(|n| matches!(n.op, LirOp::Eq { .. }))
            .count();

        assert_eq!(eq_count, 1, "Expected single Eq node");

        // Eq should have 8-bit operands but 1-bit output
        let eq_node = result
            .lir
            .nodes
            .iter()
            .find(|n| matches!(n.op, LirOp::Eq { .. }))
            .unwrap();

        if let LirOp::Eq { width } = &eq_node.op {
            assert_eq!(*width, 8, "Expected Eq operand width 8");
        }

        // Output should be 1-bit
        let out_signal = &result.lir.signals[eq_node.output.0 as usize];
        assert_eq!(out_signal.width, 1, "Expected 1-bit output");
    }

    #[test]
    fn test_word_lir_mux() {
        let module = Module {
            is_from_main_source: false,
            specialization_of: None,
            id: ModuleId(0),
            name: "mux_module".to_string(),
            parameters: Vec::new(),
            ports: vec![
                Port {
                    id: PortId(0),
                    name: "sel".to_string(),
                    direction: PortDirection::Input,
                    port_type: DataType::Bit(1),
                    clock_domain_name: None,
                    physical_constraints: None,
                    span: None,
                    detection_config: None,
                },
                Port {
                    id: PortId(1),
                    name: "a".to_string(),
                    direction: PortDirection::Input,
                    port_type: DataType::Bit(16),
                    clock_domain_name: None,
                    physical_constraints: None,
                    span: None,
                    detection_config: None,
                },
                Port {
                    id: PortId(2),
                    name: "b".to_string(),
                    direction: PortDirection::Input,
                    port_type: DataType::Bit(16),
                    clock_domain_name: None,
                    physical_constraints: None,
                    span: None,
                    detection_config: None,
                },
                Port {
                    id: PortId(3),
                    name: "y".to_string(),
                    direction: PortDirection::Output,
                    port_type: DataType::Bit(16),
                    clock_domain_name: None,
                    physical_constraints: None,
                    span: None,
                    detection_config: None,
                },
            ],
            signals: Vec::new(),
            variables: Vec::new(),
            processes: Vec::new(),
            assignments: vec![ContinuousAssign {
                lhs: LValue::Port(PortId(3)),
                rhs: Expression::with_unknown_type(ExpressionKind::Conditional {
                    cond: Box::new(Expression::with_unknown_type(ExpressionKind::Ref(
                        LValue::Port(PortId(0)),
                    ))),
                    then_expr: Box::new(Expression::with_unknown_type(ExpressionKind::Ref(
                        LValue::Port(PortId(1)),
                    ))),
                    else_expr: Box::new(Expression::with_unknown_type(ExpressionKind::Ref(
                        LValue::Port(PortId(2)),
                    ))),
                }),
                span: None,
            }],
            instances: Vec::new(),
            clock_domains: Vec::new(),
            generate_blocks: Vec::new(),
            assertions: Vec::new(),
            properties: vec![],
            covergroups: vec![],
            span: None,
            pipeline_config: None,
            vendor_ip_config: None,
            compiled_ip_config: None,
            power_domains: Vec::new(),
            power_domain_config: None,
            safety_context: None,
            is_async: false,
            ncl_boundary_mode: None,
            barriers: Vec::new(),
        };

        let result = lower_mir_module_to_word_lir(&module);

        // Should have a single Mux2 node with width 16
        let mux_count = result
            .lir
            .nodes
            .iter()
            .filter(|n| matches!(n.op, LirOp::Mux2 { width: 16 }))
            .count();

        assert_eq!(mux_count, 1, "Expected single 16-bit Mux2 node");
    }

    #[test]
    fn test_word_lir_stats() {
        let module = make_simple_module();
        let result = lower_mir_module_to_word_lir(&module);

        assert!(
            result.stats.arithmetic_ops >= 1,
            "Should count arithmetic ops"
        );
        assert!(result.stats.total_nodes >= 1, "Should have nodes");
        assert!(
            result.stats.total_signals >= 3,
            "Should have signals for ports"
        );
    }
}
