//! LIR to Synthesis AIG Converter
//!
//! Converts word-level LIR directly to the synthesis AIG representation,
//! bypassing the intermediate GateNetlist stage. This is the canonical path
//! for synthesis: all combinational and sequential logic goes through AIG
//! optimization before technology mapping.
//!
//! Adapted from the formal equivalence checker's LirToAig (in skalp-formal)
//! but targets the synthesis AIG which has safety info, clock/reset tracking,
//! and structural hashing.

use crate::gate_netlist::GateNetId;
use crate::known_bits::LeadingZeros;
use crate::lir::{Lir, LirNode, LirOp, LirSignalId};
use crate::tech_mapper::{dsp_tile_count, mul_operand_widths, MAX_DSP_TILES};

use super::aig::{Aig, AigLit, AigNodeId, AigSafetyInfo};
use super::arith_share::{find_shared_add_sub, SharedAddSub};

use std::collections::{BTreeMap, HashMap, HashSet, VecDeque};

/// Converts word-level LIR to synthesis AIG.
///
/// All combinational logic (arithmetic, comparisons, shifts, MUX, reductions)
/// is decomposed into AIG AND/INV nodes. Sequential elements (Reg) become
/// AIG latches with clock/reset metadata. Memory blocks and NCL ops are
/// returned separately as "physical" nodes for special handling.
pub struct LirToSynthAig<'a> {
    lir: &'a Lir,
    aig: Aig,
    /// Map from (signal_id, bit_index) to AIG literal
    signal_map: BTreeMap<(u32, u32), AigLit>,
    /// LIR node indices that cannot be represented in AIG (MemBlock, NCL, etc.)
    physical_nodes: Vec<usize>,
    /// DSP block operand width (0 = no DSP). A Mul whose significant
    /// operand bits tile onto at most `MAX_DSP_TILES` blocks becomes
    /// physical; a wider one stays in the AIG.
    dsp_max_width: u32,
    /// Known-zero top bits of signals (sizes multiplies for DSP tiling)
    leading_zeros: LeadingZeros<'a>,
    /// Narrowest add/sub/compare mapped onto the target's carry chain
    /// (None = the target has no carry chain; arithmetic stays in the AIG).
    carry_chain_min_width: Option<u32>,
    /// Outputs of carry-chain candidates that AIG logic reads: if the
    /// operation stays on the carry chain, its output becomes an AIG
    /// pseudo-input
    carry_consumed: HashSet<u32>,
    /// Additions built as one adder with a subtraction, by `Add` node index
    shared_adders: HashMap<usize, SharedAddSub>,
    /// The subtraction and comparisons of each such adder, which are built
    /// with it: node index to the `Add` node's
    shared_members: HashMap<usize, usize>,
}

/// Result of LIR-to-AIG conversion
pub struct LirToAigResult {
    /// The synthesized AIG
    pub aig: Aig,
    /// Indices into lir.nodes for nodes that need special handling (BRAM, NCL, DSP)
    pub physical_node_indices: Vec<usize>,
    /// Names of AIG outputs that only export a physical node's input signal so
    /// optimization keeps it. They are not module ports: once the physical
    /// cells are merged they must be dropped from the netlist's outputs.
    pub internal_exports: Vec<String>,
}

impl<'a> LirToSynthAig<'a> {
    pub fn new(lir: &'a Lir) -> Self {
        Self {
            lir,
            aig: Aig::new(lir.name.clone()),
            signal_map: BTreeMap::new(),
            physical_nodes: Vec::new(),
            dsp_max_width: 0,
            leading_zeros: LeadingZeros::new(lir),
            carry_chain_min_width: None,
            carry_consumed: HashSet::new(),
            shared_adders: HashMap::new(),
            shared_members: HashMap::new(),
        }
    }

    /// Map add/sub/compare operations at least `min_width` bits wide onto the
    /// target's carry chain: they become physical nodes, mapped by
    /// [`crate::carry_chain::map_carry_chain`].
    pub fn with_carry_chain_min_width(mut self, min_width: Option<u32>) -> Self {
        self.carry_chain_min_width = min_width;
        self
    }

    /// Enable DSP inference with the given operand width per block. A Mul
    /// goes to DSP blocks when its significant operand bits tile onto at most
    /// `MAX_DSP_TILES` of them; a wider one goes through the AIG.
    pub fn with_dsp_max_width(mut self, max_width: u32) -> Self {
        self.dsp_max_width = max_width;
        self
    }

    /// Build the AIG from LIR
    pub fn build(self) -> LirToAigResult {
        self.build_with_signal_lits().0
    }

    /// [`Self::build`], also returning the AIG literal of each built
    /// `(signal, bit)`
    fn build_with_signal_lits(mut self) -> (LirToAigResult, BTreeMap<(u32, u32), AigLit>) {
        // Phase 1: Find register and physical nodes
        let mut register_indices: Vec<usize> = Vec::new();
        for (idx, node) in self.lir.nodes.iter().enumerate() {
            if matches!(node.op, LirOp::Reg { .. }) {
                register_indices.push(idx);
            } else if self.is_fixed_physical(node) {
                self.physical_nodes.push(idx);
            }
        }

        // Phase 1.5: Register physical node outputs as AIG pseudo-inputs.
        // Physical ops (NCL, memory, etc.) are tech-mapped directly from LIR,
        // but combinational AIG nodes may depend on their outputs (e.g., an Add
        // that reads from NclDecode). Without this, get_input_bit() can't find
        // these signals and collapses them to false → all downstream logic becomes
        // constant tie cells.
        //
        // IMPORTANT: Only create pseudo-inputs for physical outputs that are
        // actually consumed by non-physical AIG nodes. Unused pseudo-inputs
        // (e.g., NclEncode outputs that are only module outputs) can confuse
        // the AIG optimizer — it treats them as independent inputs and may use
        // them as divisors in resubstitution, creating incorrect simplifications
        // when the pseudo-input is actually dependent on computed outputs.
        let phys_output_set: HashSet<u32> = self
            .physical_nodes
            .iter()
            .map(|&idx| self.lir.nodes[idx].output.0)
            .collect();
        // Carry-chain candidates are decided once their operands are built:
        // arithmetic on constants is folded, the rest goes on the chain
        let carry_outputs: HashSet<u32> = self
            .lir
            .nodes
            .iter()
            .filter(|n| self.is_carry_chain_op(&n.op))
            .map(|n| n.output.0)
            .collect();
        let mut consumed_phys_outputs: HashSet<u32> = HashSet::new();
        let mut carry_consumed: HashSet<u32> = HashSet::new();
        for node in &self.lir.nodes {
            // A register's data input counts: `counter <= counter + 1` reads
            // the carry chain only through the register. So does a carry
            // candidate's, since it may end up in the AIG.
            if !self.is_fixed_physical(node) {
                // A register's clock or reset counts too: a register clocked
                // by a physical cell's output (the matched delay of an async
                // block) otherwise had no clock net and was wired to net 0
                let reads = node
                    .inputs
                    .iter()
                    .copied()
                    .chain([node.clock, node.reset].into_iter().flatten());
                for input_id in reads {
                    if phys_output_set.contains(&input_id.0) {
                        consumed_phys_outputs.insert(input_id.0);
                    }
                    if carry_outputs.contains(&input_id.0) {
                        carry_consumed.insert(input_id.0);
                    }
                }
            }
        }
        // Physical outputs that are module outputs are also "consumed" —
        // they need to survive synthesis even if no internal node reads them
        // (they're consumed externally by children via port connections).
        for &output_id in &self.lir.outputs {
            if phys_output_set.contains(&output_id.0) {
                consumed_phys_outputs.insert(output_id.0);
            }
            if carry_outputs.contains(&output_id.0) {
                carry_consumed.insert(output_id.0);
            }
        }
        self.carry_consumed = carry_consumed;

        tracing::trace!(
            "[LIR_TO_AIG] physical_nodes={}, consumed_phys={}, phys_output_set={}",
            self.physical_nodes.len(),
            consumed_phys_outputs.len(),
            phys_output_set.len()
        );
        for &phys_idx in &self.physical_nodes {
            let node = &self.lir.nodes[phys_idx];
            let sig_name = &self.lir.signals[node.output.0 as usize].name;
            let consumed = consumed_phys_outputs.contains(&node.output.0);
            tracing::trace!(
                "[LIR_TO_AIG] phys node '{}' op={:?} output={}({}), consumed={}",
                sig_name,
                std::mem::discriminant(&node.op),
                node.output.0,
                sig_name,
                consumed
            );
            // Skip if this physical output is not consumed by any AIG node
            if !consumed {
                continue;
            }
            let signal = &self.lir.signals[node.output.0 as usize];
            for bit in 0..signal.width {
                // Use actual signal name (no __phys_ prefix) with is_physical flag
                let name = if signal.width == 1 {
                    signal.name.clone()
                } else {
                    format!("{}[{}]", signal.name, bit)
                };
                let node_id = self.aig.add_physical_input(name);
                let lit = AigLit::new(node_id);
                self.signal_map.insert((node.output.0, bit), lit);
            }
        }

        // Phase 2: Add primary inputs (skip clocks/resets — tracked separately)
        let clock_signals: HashSet<u32> = self.lir.clocks.iter().map(|s| s.0).collect();
        let reset_signals: HashSet<u32> = self.lir.resets.iter().map(|s| s.0).collect();

        for &input_id in &self.lir.inputs {
            let signal = &self.lir.signals[input_id.0 as usize];
            let is_clock = clock_signals.contains(&input_id.0);
            let is_reset = reset_signals.contains(&input_id.0);

            for bit in 0..signal.width {
                let name = if signal.width == 1 {
                    signal.name.clone()
                } else {
                    format!("{}[{}]", signal.name, bit)
                };
                let node_id = self.aig.add_input(name, None);
                let lit = AigLit::new(node_id);
                self.signal_map.insert((input_id.0, bit), lit);

                if is_clock {
                    self.aig.clock_inputs.insert(node_id);
                }
                if is_reset {
                    self.aig.reset_inputs.insert(node_id);
                }
            }
        }

        // Phase 3: Pre-create latch outputs (needed for feedback loops)
        // Registers' outputs must exist before combinational logic that reads them
        let mut latch_node_ids: HashMap<(u32, u32), AigNodeId> = HashMap::new();
        for &reg_idx in &register_indices {
            let node = &self.lir.nodes[reg_idx];
            if let LirOp::Reg {
                width,
                reset_value,
                has_reset,
                async_reset,
                ..
            } = &node.op
            {
                // A register with no reset starts at its power-up value.
                let reset_val = if *has_reset {
                    reset_value.unwrap_or(0)
                } else {
                    self.lir.signals[node.output.0 as usize]
                        .initial
                        .unwrap_or(0)
                };
                for bit in 0..*width {
                    let init_value = if bit < 64 {
                        (reset_val >> bit) & 1 != 0
                    } else {
                        false
                    };
                    // Pre-create with false_lit as placeholder data
                    let (clock_node, clock_falling) = self.find_clock_node(node);
                    let reset_node = self.find_reset_node(node);
                    let latch_id = self.aig.add_latch(
                        AigLit::false_lit(),
                        Some(init_value),
                        clock_node,
                        reset_node,
                    );
                    if clock_falling {
                        self.aig.mark_latch_clock_falling(latch_id);
                    }
                    self.aig.set_latch_timing(
                        latch_id,
                        self.lir.signals[node.output.0 as usize].timing_exception,
                    );
                    let signal = &self.lir.signals[node.output.0 as usize].name;
                    self.aig.set_latch_name(
                        latch_id,
                        if *width == 1 {
                            signal.clone()
                        } else {
                            format!("{signal}[{bit}]")
                        },
                    );
                    // AUDIT-2 #4: a SYNC reset must not use the DFFR async
                    // reset pin — mark it so the writer folds it into D.
                    if *has_reset && !*async_reset {
                        self.aig.mark_latch_sync_reset(latch_id);
                    }
                    let lit = AigLit::new(latch_id);
                    self.signal_map.insert((node.output.0, bit), lit);
                    latch_node_ids.insert((node.output.0, bit), latch_id);
                }
            }
        }

        // Collect register output signals so we can skip combinational nodes
        // that would overwrite latch outputs (e.g., initial-value Buffers).
        let register_outputs: HashSet<u32> = register_indices
            .iter()
            .map(|&idx| self.lir.nodes[idx].output.0)
            .collect();

        // Phase 4: Topologically sort and process combinational nodes
        for shared in find_shared_add_sub(self.lir, |node| {
            !self.is_carry_chain_op(&node.op) && !self.is_fixed_physical(node)
        }) {
            self.shared_members.insert(shared.sub, shared.add);
            for &(compare, _) in &shared.compares {
                self.shared_members.insert(compare, shared.add);
            }
            self.shared_adders.insert(shared.add, shared);
        }
        let sorted = self.topological_sort();
        for idx in sorted {
            let node = &self.lir.nodes[idx];
            if self.shared_members.contains_key(&idx) {
                continue; // Built with its adder
            }
            if let Some(shared) = self.shared_adders.get(&idx).cloned() {
                self.build_shared_add_sub(&shared);
                continue;
            }
            if matches!(node.op, LirOp::Reg { .. } | LirOp::Latch { .. }) {
                continue; // Handled separately
            }
            if self.is_fixed_physical(node) {
                continue; // Handled by physical partition
            }
            if self.is_carry_chain_op(&node.op)
                && !self.operands_constant(node)
                && !self.adds_only_zero(node)
            {
                // On the carry chain: AIG logic reads its output as an input
                self.physical_nodes.push(idx);
                if self.carry_consumed.contains(&node.output.0) {
                    let signal = &self.lir.signals[node.output.0 as usize];
                    for bit in 0..signal.width {
                        let name = if signal.width == 1 {
                            signal.name.clone()
                        } else {
                            format!("{}[{}]", signal.name, bit)
                        };
                        let lit = AigLit::new(self.aig.add_physical_input(name));
                        self.signal_map.insert((node.output.0, bit), lit);
                    }
                }
                continue;
            }
            // Skip combinational nodes that output to a register signal —
            // these are initial-value assignments (e.g., Buffer of constant)
            // that would overwrite the latch output created in Phase 3.
            if register_outputs.contains(&node.output.0) {
                continue;
            }
            self.convert_node(node);
        }

        // Phase 5: Connect latch data inputs (now that combinational logic is built)
        for &reg_idx in &register_indices {
            let node = &self.lir.nodes[reg_idx];
            if let LirOp::Reg {
                width,
                has_reset,
                reset_value,
                has_enable,
                ..
            } = &node.op
            {
                let d_input = node.inputs.first().copied().unwrap_or(LirSignalId(0));
                let d_width = self
                    .lir
                    .signals
                    .get(d_input.0 as usize)
                    .map(|s| s.width)
                    .unwrap_or(*width);
                let reset_val = reset_value.unwrap_or(0);

                for bit in 0..*width {
                    let latch_id = latch_node_ids[&(node.output.0, bit)];

                    // Get D input with zero-extension
                    let d_lit = if bit < d_width {
                        self.get_input_bit(d_input, bit)
                    } else {
                        AigLit::false_lit()
                    };

                    // Handle enable: en ? d : q (hold current value when disabled)
                    let d_after_enable = if *has_enable {
                        if let Some(en_id) = node.inputs.get(1).copied() {
                            let en_lit = self.get_input_bit(en_id, 0);
                            let q_lit = AigLit::new(latch_id); // Current latch output
                                                               // en ? d : q
                            self.aig.add_mux(en_lit, d_lit, q_lit)
                        } else {
                            d_lit
                        }
                    } else {
                        d_lit
                    };

                    // Handle synchronous reset: rst ? reset_val : d
                    let next_lit = if *has_reset {
                        if let Some(rst_id) = node.reset {
                            let rst_lit = self.get_input_bit(rst_id, 0);
                            let reset_bit = if bit < 64 {
                                (reset_val >> bit) & 1 != 0
                            } else {
                                false
                            };
                            if reset_bit {
                                // rst ? 1 : d = rst | d
                                self.aig.add_or(rst_lit, d_after_enable)
                            } else {
                                // rst ? 0 : d = !rst & d
                                self.aig.add_and(rst_lit.invert(), d_after_enable)
                            }
                        } else {
                            d_after_enable
                        }
                    } else {
                        d_after_enable
                    };

                    self.aig.update_latch_data(latch_id, next_lit);
                    // A clock or reset computed by logic (such as a signal
                    // that renames a child instance's output) did not exist
                    // when the latch was pre-created
                    let (clock_node, clock_falling) = self.find_clock_node(node);
                    let reset_node = self.find_reset_node(node);
                    let had_clock = matches!(
                        self.aig.get_node(latch_id),
                        Some(super::aig::AigNode::Latch { clock: Some(_), .. })
                    );
                    self.aig
                        .complete_latch_controls(latch_id, clock_node, reset_node);
                    if !had_clock && clock_falling {
                        self.aig.mark_latch_clock_falling(latch_id);
                    }
                }
            }
        }

        // Carry chains decided in phase 4 are physical nodes too
        let phys_output_set: HashSet<u32> = self
            .physical_nodes
            .iter()
            .map(|&idx| self.lir.nodes[idx].output.0)
            .collect();
        for &idx in &self.physical_nodes {
            let output = self.lir.nodes[idx].output.0;
            if self.carry_consumed.contains(&output) {
                consumed_phys_outputs.insert(output);
            }
        }

        // Phase 6: Add primary outputs
        // Skip outputs that are physical node outputs without pseudo-inputs
        // (they'll be connected by merge_physical_nodes_into_netlist)
        for &output_id in &self.lir.outputs {
            // If this output is a physical node output that wasn't given a
            // pseudo-input, skip it — the physical merge step will create
            // the output net and drive it.
            if phys_output_set.contains(&output_id.0)
                && !consumed_phys_outputs.contains(&output_id.0)
            {
                continue;
            }
            let signal = &self.lir.signals[output_id.0 as usize];
            for bit in 0..signal.width {
                let name = if signal.width == 1 {
                    signal.name.clone()
                } else {
                    format!("{}[{}]", signal.name, bit)
                };
                let lit = self
                    .signal_map
                    .get(&(output_id.0, bit))
                    .copied()
                    .unwrap_or(AigLit::false_lit());
                self.aig.add_output(name, lit);
            }
        }

        // Phase 6.5: Export physical-node INPUT signals as AIG outputs.
        // A physical op's inputs (e.g. a MemBlock's raddr/waddr/wdata/we) are
        // driven by ordinary LIR logic, but that logic is dead from the AIG's
        // point of view — nothing else consumes it — so optimization would
        // sweep it and the merge step would wire the physical cell to
        // undriven nets. Naming matches merge_physical_nodes_into_netlist's
        // resolve_signal lookups ("name" / "name[bit]").
        let mut internal_exports = Vec::new();
        {
            let exported: std::collections::HashSet<u32> =
                self.lir.outputs.iter().map(|s| s.0).collect();
            let lir_input_set: std::collections::HashSet<u32> =
                self.lir.inputs.iter().map(|s| s.0).collect();
            // Signals driven by a constant: a carry chain folds those into its
            // truth tables and needs no net for them.
            let constant_signals: std::collections::HashSet<u32> = self
                .lir
                .nodes
                .iter()
                .filter(|n| matches!(n.op, LirOp::Constant { .. }))
                .map(|n| n.output.0)
                .collect();
            let mut done: std::collections::HashSet<u32> = std::collections::HashSet::new();
            for &phys_idx in &self.physical_nodes {
                let phys_node = &self.lir.nodes[phys_idx];
                let folds_constants = self.is_carry_chain_op(&phys_node.op);
                for &input_sig in &phys_node.inputs {
                    if folds_constants && constant_signals.contains(&input_sig.0) {
                        continue;
                    }
                    if exported.contains(&input_sig.0)
                        || lir_input_set.contains(&input_sig.0)
                        || phys_output_set.contains(&input_sig.0)
                        || !done.insert(input_sig.0)
                    {
                        // Already a primary output, a primary input (net exists
                        // in the netlist), another physical node's output (the
                        // merge step wires those directly), or already exported.
                        continue;
                    }
                    let signal = &self.lir.signals[input_sig.0 as usize];
                    for bit in 0..signal.width {
                        let Some(&lit) = self.signal_map.get(&(input_sig.0, bit)) else {
                            continue;
                        };
                        let name = if signal.width == 1 {
                            signal.name.clone()
                        } else {
                            format!("{}[{}]", signal.name, bit)
                        };
                        internal_exports.push(name.clone());
                        self.aig.add_output(name, lit);
                    }
                }
            }
        }

        let result = LirToAigResult {
            aig: self.aig,
            physical_node_indices: self.physical_nodes.clone(),
            internal_exports,
        };
        (result, self.signal_map)
    }

    /// Whether `op` is arithmetic mapped onto the target's carry chain.
    fn is_carry_chain_op(&self, op: &LirOp) -> bool {
        self.carry_chain_min_width
            .is_some_and(|w| crate::carry_chain::is_carry_chain_op(op, w))
    }

    /// Whether a multiply maps onto DSP hard blocks: the target has them,
    /// and the operands' significant bits tile onto few enough blocks.
    fn mul_uses_dsp(&self, node: &LirNode) -> bool {
        if self.dsp_max_width == 0 {
            return false;
        }
        // A constant factor with at most two set bits is a shift, or a shift
        // and one add, in gate logic: the partial products of its zero bits
        // fold away. A DSP block for it only adds its delay (`i * 8`, an
        // index scaled to a bit offset, became a 4 ns multiplier).
        if node.inputs.iter().take(2).any(|&input| {
            self.leading_zeros
                .constant_value(input)
                .is_some_and(|v| v.count_ones() <= 2)
        }) {
            return false;
        }
        match mul_operand_widths(&self.leading_zeros, node) {
            Some((a_bits, b_bits)) => {
                a_bits > 0
                    && b_bits > 0
                    && dsp_tile_count(a_bits, b_bits, self.dsp_max_width) <= MAX_DSP_TILES
            }
            None => false,
        }
    }

    /// Whether every operand bit of `node` is built and constant: arithmetic
    /// on constants (a latency plus an adjustment, both from generics) folds
    /// in the AIG instead of becoming carry-chain cells
    fn operands_constant(&self, node: &LirNode) -> bool {
        node.inputs.iter().all(|&input| {
            let width = self
                .lir
                .signals
                .get(input.0 as usize)
                .map_or(0, |s| s.width);
            (0..width).all(|bit| {
                self.signal_map
                    .get(&(input.0, bit))
                    .is_some_and(|lit| lit.is_const())
            })
        })
    }

    /// Whether an add or subtract leaves its one non-constant operand as it
    /// is: every other operand is constant 0 (`x + 0`, `x - 0`, the carry-in
    /// of an adder instance given `carry_in: 0`). Built in the AIG it is a
    /// copy of that operand, with no carry chain.
    fn adds_only_zero(&self, node: &LirNode) -> bool {
        let zero = |input: &LirSignalId| {
            let width = self
                .lir
                .signals
                .get(input.0 as usize)
                .map_or(0, |s| s.width);
            (0..width).all(|bit| {
                self.signal_map
                    .get(&(input.0, bit))
                    .is_some_and(|lit| lit.const_value() == Some(false))
            })
        };
        match node.op {
            LirOp::Add { const_b, .. } => {
                node.inputs.len() >= 2
                    && const_b.unwrap_or(0) == 0
                    && node.inputs.iter().filter(|i| !zero(i)).count() <= 1
            }
            // `a - 0`; `0 - b` negates
            LirOp::Sub { .. } => node.inputs.iter().skip(1).all(zero),
            _ => false,
        }
    }

    /// Whether a LIR node cannot be represented in the AIG whatever its
    /// operands are (carry-chain arithmetic is decided in phase 4, see
    /// [`Self::operands_constant`])
    fn is_fixed_physical(&self, node: &LirNode) -> bool {
        match &node.op {
            LirOp::Mul { .. } => self.mul_uses_dsp(node),
            LirOp::MemBlock { .. }
            | LirOp::MemRead { .. }
            | LirOp::MemWrite { .. }
            | LirOp::Th12 { .. }
            | LirOp::Th22 { .. }
            | LirOp::NclEncode { .. }
            | LirOp::NclDecode { .. }
            | LirOp::NclAnd { .. }
            | LirOp::NclOr { .. }
            | LirOp::NclXor { .. }
            | LirOp::NclNot { .. }
            | LirOp::NclAdd { .. }
            | LirOp::NclSub { .. }
            | LirOp::NclMul { .. }
            | LirOp::NclLt { .. }
            | LirOp::NclEq { .. }
            | LirOp::NclShl { .. }
            | LirOp::NclShr { .. }
            | LirOp::NclMux2 { .. }
            | LirOp::NclReg { .. }
            | LirOp::NclComplete { .. }
            | LirOp::NclNull { .. }
            | LirOp::NclMatchedDelay { .. }
            | LirOp::NclStepControl
            | LirOp::NclArbiter { .. }
            | LirOp::NclTake { .. }
            | LirOp::NclExclusive { .. }
            // A level-sensitive latch is one cell per bit whose output feeds
            // back into it: kept out of the AIG, which would see a loop
            | LirOp::Latch { .. }
            | LirOp::Tristate { .. } => true,
            _ => false,
        }
    }

    /// Find the AIG clock node for a register
    ///
    /// A register on the falling edge of a clock (`on(clk.fall)`) has the
    /// clock's inverse as its clock: this follows inverters (and buffers)
    /// back to the clock itself and returns whether the register loads on
    /// its falling edge. Latches are built before the combinational logic,
    /// so the inverse has no AIG literal yet.
    fn find_clock_node(&self, node: &LirNode) -> (Option<AigNodeId>, bool) {
        let Some(mut clock) = node.clock else {
            return (None, false);
        };
        let mut falling = false;
        loop {
            if let Some(lit) = self.signal_map.get(&(clock.0, 0)) {
                return (Some(lit.node), falling != lit.inverted);
            }
            let driver = self.lir.signals[clock.0 as usize]
                .driver
                .map(|d| &self.lir.nodes[d.0 as usize]);
            match driver {
                Some(d) if matches!(d.op, LirOp::Not { width: 1 }) && d.inputs.len() == 1 => {
                    falling = !falling;
                    clock = d.inputs[0];
                }
                Some(d) if matches!(d.op, LirOp::Buffer { width: 1 }) && d.inputs.len() == 1 => {
                    clock = d.inputs[0];
                }
                _ => return (None, false),
            }
        }
    }

    /// Find the AIG reset node for a register
    /// The literal that is 1 while the register is in reset. It keeps its
    /// inversion: an active-low reset arrives as an inverted literal.
    fn find_reset_node(&self, node: &LirNode) -> Option<AigLit> {
        node.reset
            .and_then(|rst_id| self.signal_map.get(&(rst_id.0, 0)).copied())
    }

    /// Combine `lits` pairwise, level by level, so a reduction over `n` bits
    /// is about log2(n) gates deep rather than `n`. `empty` for no bits.
    fn reduce_tree(
        &mut self,
        mut lits: Vec<AigLit>,
        empty: AigLit,
        combine: fn(&mut Aig, AigLit, AigLit) -> AigLit,
    ) -> AigLit {
        if lits.is_empty() {
            return empty;
        }
        while lits.len() > 1 {
            let next = lits
                .chunks(2)
                .map(|pair| match pair {
                    [a, b] => combine(&mut self.aig, *a, *b),
                    _ => pair[0],
                })
                .collect();
            lits = next;
        }
        lits[0]
    }

    fn and_tree(&mut self, lits: Vec<AigLit>) -> AigLit {
        self.reduce_tree(lits, AigLit::true_lit(), Aig::add_and)
    }

    fn or_tree(&mut self, lits: Vec<AigLit>) -> AigLit {
        self.reduce_tree(lits, AigLit::false_lit(), Aig::add_or)
    }

    fn xor_tree(&mut self, lits: Vec<AigLit>) -> AigLit {
        self.reduce_tree(lits, AigLit::false_lit(), Aig::add_xor)
    }

    fn get_input_bit(&self, signal_id: LirSignalId, bit: u32) -> AigLit {
        self.signal_map
            .get(&(signal_id.0, bit))
            .copied()
            .unwrap_or_else(|| {
                let sig_name = self.lir.signals.get(signal_id.0 as usize)
                    .map(|s| s.name.as_str()).unwrap_or("???");
                tracing::trace!(
                    "[LIR_SYNTH_AIG] Missing signal lookup: signal_id={} ({}), bit={}, signal_width={}",
                    signal_id.0, sig_name, bit,
                    self.lir.signals.get(signal_id.0 as usize).map(|s| s.width).unwrap_or(0)
                );
                AigLit::false_lit()
            })
    }

    fn set_output_bit(&mut self, signal_id: LirSignalId, bit: u32, lit: AigLit) {
        self.signal_map.insert((signal_id.0, bit), lit);
    }

    /// Topologically sort LIR nodes (Kahn's algorithm)
    fn topological_sort(&self) -> Vec<usize> {
        // Registers and physical ops (memories, carry chains, DSPs) produce
        // nothing the combinational order must wait for: their outputs are
        // AIG inputs created before this sort. Counting them would make a
        // memory whose write data is computed from its own read data (a
        // read-modify-write) look like a combinational loop.
        let mut signal_producer: HashMap<u32, usize> = HashMap::new();
        for (idx, node) in self.lir.nodes.iter().enumerate() {
            if matches!(node.op, LirOp::Reg { .. } | LirOp::Latch { .. })
                || self.is_fixed_physical(node)
            {
                continue;
            }
            signal_producer.insert(node.output.0, idx);
        }

        let n = self.lir.nodes.len();
        let mut dependencies: Vec<HashSet<usize>> = vec![HashSet::new(); n];
        for (idx, node) in self.lir.nodes.iter().enumerate() {
            for &input_id in &node.inputs {
                if let Some(&producer_idx) = signal_producer.get(&input_id.0) {
                    if producer_idx != idx {
                        dependencies[idx].insert(producer_idx);
                    }
                }
            }
            // An adder shared with a subtraction reads the select between
            // them, and gives the subtraction's and comparisons' results
            if let Some(shared) = self.shared_adders.get(&idx) {
                if let Some(&producer_idx) = signal_producer.get(&shared.select.0) {
                    dependencies[idx].insert(producer_idx);
                }
            }
            if let Some(&adder) = self.shared_members.get(&idx) {
                dependencies[idx].insert(adder);
            }
            if let Some(clk) = node.clock {
                if let Some(&p) = signal_producer.get(&clk.0) {
                    if p != idx {
                        dependencies[idx].insert(p);
                    }
                }
            }
            if let Some(rst) = node.reset {
                if let Some(&p) = signal_producer.get(&rst.0) {
                    if p != idx {
                        dependencies[idx].insert(p);
                    }
                }
            }
        }

        let mut in_degree: Vec<usize> = dependencies.iter().map(|d| d.len()).collect();
        let mut dependents: Vec<Vec<usize>> = vec![Vec::new(); n];
        for (idx, deps) in dependencies.iter().enumerate() {
            for &dep in deps {
                dependents[dep].push(idx);
            }
        }

        let mut queue: VecDeque<usize> = in_degree
            .iter()
            .enumerate()
            .filter(|(_, &d)| d == 0)
            .map(|(i, _)| i)
            .collect();

        let mut sorted = Vec::with_capacity(n);
        while let Some(idx) = queue.pop_front() {
            sorted.push(idx);
            for &dep in &dependents[idx] {
                in_degree[dep] -= 1;
                if in_degree[dep] == 0 {
                    queue.push_back(dep);
                }
            }
        }

        if sorted.len() != n {
            let stuck: Vec<String> = (0..n)
                .filter(|&i| in_degree[i] > 0)
                .take(12)
                .map(|i| {
                    let node = &self.lir.nodes[i];
                    let name = |s: &LirSignalId| {
                        self.lir
                            .signals
                            .get(s.0 as usize)
                            .map(|s| s.name.clone())
                            .unwrap_or_default()
                    };
                    let op = format!("{:?}", node.op);
                    let op = op.split([' ', '{', '(']).next().unwrap_or_default();
                    format!(
                        "{} {} [{}] -> {}",
                        node.path,
                        op,
                        node.inputs.iter().map(name).collect::<Vec<_>>().join(", "),
                        name(&node.output)
                    )
                })
                .collect();
            tracing::warn!(
                "[LIR_SYNTH_AIG] Cycle detected in topological sort, using original order; {} nodes unsorted, e.g. {:#?}",
                n - sorted.len(),
                stuck
            );
            (0..n).collect()
        } else {
            sorted
        }
    }

    /// Convert a single LIR node to AIG gates
    fn convert_node(&mut self, node: &LirNode) {
        match &node.op {
            LirOp::Constant { width, value } => {
                for bit in 0..*width {
                    let lit = if bit < 64 && (value >> bit) & 1 == 1 {
                        AigLit::true_lit()
                    } else {
                        AigLit::false_lit()
                    };
                    self.set_output_bit(node.output, bit, lit);
                }
            }

            LirOp::Buf { width } | LirOp::Buffer { width } => {
                let input = node.inputs[0];
                for bit in 0..*width {
                    let lit = self.get_input_bit(input, bit);
                    self.set_output_bit(node.output, bit, lit);
                }
            }

            LirOp::Not { width } => {
                let input = node.inputs[0];
                for bit in 0..*width {
                    let input_lit = self.get_input_bit(input, bit);
                    let lit = input_lit.invert();
                    self.set_output_bit(node.output, bit, lit);
                }
            }

            LirOp::And { width } => {
                let (a, b) = (node.inputs[0], node.inputs[1]);
                for bit in 0..*width {
                    let result = self
                        .aig
                        .add_and(self.get_input_bit(a, bit), self.get_input_bit(b, bit));
                    self.set_output_bit(node.output, bit, result);
                }
            }

            LirOp::Or { width } => {
                let (a, b) = (node.inputs[0], node.inputs[1]);
                for bit in 0..*width {
                    let result = self
                        .aig
                        .add_or(self.get_input_bit(a, bit), self.get_input_bit(b, bit));
                    self.set_output_bit(node.output, bit, result);
                }
            }

            LirOp::Xor { width } => {
                let (a, b) = (node.inputs[0], node.inputs[1]);
                for bit in 0..*width {
                    let result = self
                        .aig
                        .add_xor(self.get_input_bit(a, bit), self.get_input_bit(b, bit));
                    self.set_output_bit(node.output, bit, result);
                }
            }

            LirOp::Nand { width } => {
                let (a, b) = (node.inputs[0], node.inputs[1]);
                for bit in 0..*width {
                    let result = self
                        .aig
                        .add_and(self.get_input_bit(a, bit), self.get_input_bit(b, bit))
                        .invert();
                    self.set_output_bit(node.output, bit, result);
                }
            }

            LirOp::Nor { width } => {
                let (a, b) = (node.inputs[0], node.inputs[1]);
                for bit in 0..*width {
                    let result = self
                        .aig
                        .add_or(self.get_input_bit(a, bit), self.get_input_bit(b, bit))
                        .invert();
                    self.set_output_bit(node.output, bit, result);
                }
            }

            LirOp::Mux2 { width } => {
                // Inputs: [sel, else_value, then_value]
                let sel = node.inputs[0];
                let else_val = node.inputs[1];
                let then_val = node.inputs[2];
                let sel_lit = self.get_input_bit(sel, 0);

                for bit in 0..*width {
                    let else_lit = self.get_input_bit(else_val, bit);
                    let then_lit = self.get_input_bit(then_val, bit);
                    let result = self.aig.add_mux(sel_lit, then_lit, else_lit);
                    self.set_output_bit(node.output, bit, result);
                }
            }

            LirOp::MuxN { width, ways } => {
                // N-way MUX: inputs[0] = selector, inputs[1..] = data
                // Build as tree of 2-way MUXes
                if node.inputs.len() < 2 {
                    for bit in 0..*width {
                        self.set_output_bit(node.output, bit, AigLit::false_lit());
                    }
                    return;
                }
                let sel = node.inputs[0];
                let data_inputs: Vec<LirSignalId> = node.inputs[1..].to_vec();
                let sel_width = self
                    .lir
                    .signals
                    .get(sel.0 as usize)
                    .map(|s| s.width)
                    .unwrap_or(1);

                for bit in 0..*width {
                    let mut values: Vec<AigLit> = data_inputs
                        .iter()
                        .map(|&d| self.get_input_bit(d, bit))
                        .collect();

                    // Pad to power of 2 with false
                    while values.len() < (1 << sel_width) as usize {
                        values.push(AigLit::false_lit());
                    }

                    // Build binary MUX tree
                    for stage in 0..sel_width {
                        let sel_bit = self.get_input_bit(sel, stage);
                        let mut next = Vec::new();
                        for pair in values.chunks(2) {
                            let lo = pair[0];
                            let hi = pair.get(1).copied().unwrap_or(AigLit::false_lit());
                            next.push(self.aig.add_mux(sel_bit, hi, lo));
                        }
                        values = next;
                    }

                    self.set_output_bit(node.output, bit, values[0]);
                }
            }

            LirOp::Eq { width } => {
                let (a, b) = (node.inputs[0], node.inputs[1]);
                let bits: Vec<AigLit> = (0..*width)
                    .map(|bit| {
                        self.aig
                            .add_xor(self.get_input_bit(a, bit), self.get_input_bit(b, bit))
                            .invert()
                    })
                    .collect();
                let result = self.and_tree(bits);
                self.set_output_bit(node.output, 0, result);
            }

            LirOp::Ne { width } => {
                let (a, b) = (node.inputs[0], node.inputs[1]);
                let bits: Vec<AigLit> = (0..*width)
                    .map(|bit| {
                        self.aig
                            .add_xor(self.get_input_bit(a, bit), self.get_input_bit(b, bit))
                    })
                    .collect();
                let result = self.or_tree(bits);
                self.set_output_bit(node.output, 0, result);
            }

            LirOp::Add {
                width, has_carry, ..
            } => {
                let (a, b) = (node.inputs[0], node.inputs[1]);
                let mut carry = AigLit::false_lit();

                for bit in 0..*width {
                    let a_lit = self.get_input_bit(a, bit);
                    let b_lit = self.get_input_bit(b, bit);

                    let a_xor_b = self.aig.add_xor(a_lit, b_lit);
                    let sum = self.aig.add_xor(a_xor_b, carry);
                    self.set_output_bit(node.output, bit, sum);

                    let a_and_b = self.aig.add_and(a_lit, b_lit);
                    let cin_and_xor = self.aig.add_and(carry, a_xor_b);
                    carry = self.aig.add_or(a_and_b, cin_and_xor);
                }

                if *has_carry {
                    self.set_output_bit(node.output, *width, carry);
                }
            }

            LirOp::Sub { width, has_borrow } => {
                let (a, b) = (node.inputs[0], node.inputs[1]);
                let mut borrow = AigLit::false_lit();

                for bit in 0..*width {
                    let a_lit = self.get_input_bit(a, bit);
                    let b_lit = self.get_input_bit(b, bit);

                    let a_xor_b = self.aig.add_xor(a_lit, b_lit);
                    let diff = self.aig.add_xor(a_xor_b, borrow);
                    self.set_output_bit(node.output, bit, diff);

                    let not_a_and_b = self.aig.add_and(a_lit.invert(), b_lit);
                    let borrow_and_eq = self.aig.add_and(borrow, a_xor_b.invert());
                    borrow = self.aig.add_or(not_a_and_b, borrow_and_eq);
                }

                if *has_borrow {
                    self.set_output_bit(node.output, *width, borrow);
                }
            }

            LirOp::Lt { width } => {
                let (a, b) = (node.inputs[0], node.inputs[1]);
                let borrow = self.unsigned_lt_borrow(a, b, *width);
                self.set_output_bit(node.output, 0, borrow);
            }

            LirOp::Le { width } => {
                // a <= b is !(b < a)
                let (a, b) = (node.inputs[0], node.inputs[1]);
                let borrow = self.unsigned_lt_borrow(b, a, *width);
                self.set_output_bit(node.output, 0, borrow.invert());
            }

            LirOp::Gt { width } => {
                // a > b is b < a
                let (a, b) = (node.inputs[0], node.inputs[1]);
                let borrow = self.unsigned_lt_borrow(b, a, *width);
                self.set_output_bit(node.output, 0, borrow);
            }

            LirOp::Ge { width } => {
                // a >= b is !(a < b)
                let (a, b) = (node.inputs[0], node.inputs[1]);
                let borrow = self.unsigned_lt_borrow(a, b, *width);
                self.set_output_bit(node.output, 0, borrow.invert());
            }

            LirOp::Slt { width } => {
                let (a, b) = (node.inputs[0], node.inputs[1]);
                let borrow = self.signed_lt_borrow(a, b, *width);
                self.set_output_bit(node.output, 0, borrow);
            }

            LirOp::Sle { width } => {
                let (a, b) = (node.inputs[0], node.inputs[1]);
                let borrow = self.signed_lt_borrow(b, a, *width);
                self.set_output_bit(node.output, 0, borrow.invert());
            }

            LirOp::Sgt { width } => {
                let (a, b) = (node.inputs[0], node.inputs[1]);
                let borrow = self.signed_lt_borrow(b, a, *width);
                self.set_output_bit(node.output, 0, borrow);
            }

            LirOp::Sge { width } => {
                let (a, b) = (node.inputs[0], node.inputs[1]);
                let borrow = self.signed_lt_borrow(a, b, *width);
                self.set_output_bit(node.output, 0, borrow.invert());
            }

            LirOp::Shl { width } => {
                self.build_barrel_shifter(node, *width, ShiftDir::Left, false);
            }

            LirOp::Shr { width } => {
                self.build_barrel_shifter(node, *width, ShiftDir::Right, false);
            }

            LirOp::Sar { width } => {
                self.build_barrel_shifter(node, *width, ShiftDir::Right, true);
            }

            LirOp::Mul {
                width,
                result_width,
                signed,
            } if !self.mul_uses_dsp(node) => {
                let a = node.inputs[0];
                let b = node.inputs[1];

                let result = if *signed {
                    let a_w = self.lir.signals[a.0 as usize].width;
                    let b_w = self.lir.signals[b.0 as usize].width;
                    self.build_signed_mul(a, b, *width, *result_width, a_w, b_w)
                } else {
                    self.build_unsigned_mul(a, b, *width, *result_width)
                };

                for (bit, lit) in result.into_iter().enumerate() {
                    self.set_output_bit(node.output, bit as u32, lit);
                }
            }

            LirOp::RedAnd { width } => {
                let input = node.inputs[0];
                let bits: Vec<AigLit> = (0..*width)
                    .map(|bit| self.get_input_bit(input, bit))
                    .collect();
                let result = self.and_tree(bits);
                self.set_output_bit(node.output, 0, result);
            }

            LirOp::RedOr { width } => {
                let input = node.inputs[0];
                let bits: Vec<AigLit> = (0..*width)
                    .map(|bit| self.get_input_bit(input, bit))
                    .collect();
                let result = self.or_tree(bits);
                self.set_output_bit(node.output, 0, result);
            }

            LirOp::RedXor { width } => {
                let input = node.inputs[0];
                let bits: Vec<AigLit> = (0..*width)
                    .map(|bit| self.get_input_bit(input, bit))
                    .collect();
                let result = self.xor_tree(bits);
                self.set_output_bit(node.output, 0, result);
            }

            LirOp::Concat { widths } => {
                // LIR Concat follows Verilog {a, b, ...} semantics: the FIRST
                // operand is the MSB side (see the convention note in
                // ncl_expand.rs and the SIR codegen, which packs operands in
                // reverse order). Pack from the LAST operand upward — packing
                // list-order-at-LSB silently byte-swapped every concat, e.g.
                // sr = {sr[6:0], din} became sr | (din << 7)
                // (tests/fixtures/ec_shift_reg.sk).
                let mut out_bit = 0u32;
                for (i, &w) in widths.iter().enumerate().rev() {
                    let input = node.inputs[i];
                    for bit in 0..w {
                        let lit = self.get_input_bit(input, bit);
                        self.set_output_bit(node.output, out_bit, lit);
                        out_bit += 1;
                    }
                }
            }

            LirOp::BitSelect { width } => {
                // For constant index (common case), direct bit selection
                // For variable index, build MUX tree
                let data = node.inputs[0];
                let index = node.inputs[1];
                let data_width = self
                    .lir
                    .signals
                    .get(data.0 as usize)
                    .map(|s| s.width)
                    .unwrap_or(1);

                // Build MUX tree for variable bit select
                let mut values: Vec<AigLit> = (0..data_width)
                    .map(|bit| self.get_input_bit(data, bit))
                    .collect();

                let sel_width = self
                    .lir
                    .signals
                    .get(index.0 as usize)
                    .map(|s| s.width)
                    .unwrap_or(1);

                // Only the low clog2(data_width) index bits pick a bit; any higher
                // index bit set means out of range, which reads 0. Building the
                // tree over the full index width allocated 2^sel_width entries
                // (a 32-bit index ran the machine out of memory).
                let mut tree_bits = 0u32;
                while (1usize << tree_bits) < values.len() {
                    tree_bits += 1;
                }
                let tree_bits = tree_bits.min(sel_width);
                let mut in_range = AigLit::true_lit();
                for stage in tree_bits..sel_width {
                    let bit = self.get_input_bit(index, stage);
                    in_range = self.aig.add_and(in_range, bit.invert());
                }

                // Pad to power of 2
                while values.len() < (1usize << tree_bits) {
                    values.push(AigLit::false_lit());
                }

                for stage in 0..tree_bits {
                    let sel_bit = self.get_input_bit(index, stage);
                    let mut next = Vec::new();
                    for pair in values.chunks(2) {
                        let lo = pair[0];
                        let hi = pair.get(1).copied().unwrap_or(AigLit::false_lit());
                        next.push(self.aig.add_mux(sel_bit, hi, lo));
                    }
                    values = next;
                }

                let selected = self.aig.add_and(values[0], in_range);
                self.set_output_bit(node.output, 0, selected);
            }

            LirOp::RangeSelect { high, low, .. } => {
                let data = node.inputs[0];
                for bit in *low..=*high {
                    let lit = self.get_input_bit(data, bit);
                    self.set_output_bit(node.output, bit - low, lit);
                }
            }

            LirOp::ZeroExtend { from, to } => {
                let input = node.inputs[0];
                for bit in 0..*from {
                    let lit = self.get_input_bit(input, bit);
                    self.set_output_bit(node.output, bit, lit);
                }
                for bit in *from..*to {
                    self.set_output_bit(node.output, bit, AigLit::false_lit());
                }
            }

            LirOp::SignExtend { from, to } => {
                let input = node.inputs[0];
                for bit in 0..*from {
                    let lit = self.get_input_bit(input, bit);
                    self.set_output_bit(node.output, bit, lit);
                }
                let sign_bit = self.get_input_bit(input, from - 1);
                for bit in *from..*to {
                    self.set_output_bit(node.output, bit, sign_bit);
                }
            }

            // Reg/Latch handled in build(), skip here
            LirOp::Reg { .. } | LirOp::Latch { .. } => {}

            // Physical ops handled separately
            _ if self.is_fixed_physical(node) || self.is_carry_chain_op(&node.op) => {}

            // Unimplemented ops: create placeholder false outputs
            _ => {
                let width = node.op.output_width();
                for bit in 0..width {
                    self.set_output_bit(node.output, bit, AigLit::false_lit());
                }
                eprintln!(
                    "[LIR_SYNTH_AIG] Unimplemented op {:?} at {}, using false",
                    std::mem::discriminant(&node.op),
                    node.path
                );
            }
        }
    }

    /// One adder for `a + b` and `a - b`, of which the select says which is
    /// in use: `b` complemented and a carry in while it is the subtraction.
    /// The carry out is then the complement of the borrow, `a >= b`.
    fn build_shared_add_sub(&mut self, shared: &SharedAddSub) {
        let add = &self.lir.nodes[shared.add];
        let sub_output = self.lir.nodes[shared.sub].output;
        let LirOp::Add { width, .. } = add.op else {
            return;
        };
        let (a, b) = (add.inputs[0], add.inputs[1]);
        let select = self.get_input_bit(shared.select, 0);
        let subtract = if shared.subtract_when {
            select
        } else {
            select.invert()
        };

        let mut carry = subtract;
        for bit in 0..width {
            let a_lit = self.get_input_bit(a, bit);
            let b_lit = self.get_input_bit(b, bit);
            let b_lit = self.aig.add_xor(b_lit, subtract);

            let a_xor_b = self.aig.add_xor(a_lit, b_lit);
            let sum = self.aig.add_xor(a_xor_b, carry);
            self.set_output_bit(add.output, bit, sum);
            self.set_output_bit(sub_output, bit, sum);

            let a_and_b = self.aig.add_and(a_lit, b_lit);
            let cin_and_xor = self.aig.add_and(carry, a_xor_b);
            carry = self.aig.add_or(a_and_b, cin_and_xor);
        }

        // While subtracting, no carry out means a borrow: a < b
        let less = carry.invert();
        for &(compare, complemented) in &shared.compares {
            let output = self.lir.nodes[compare].output;
            let value = if complemented { less.invert() } else { less };
            self.set_output_bit(output, 0, value);
        }
    }

    /// Compute unsigned a < b using subtraction borrow chain
    fn unsigned_lt_borrow(&mut self, a: LirSignalId, b: LirSignalId, width: u32) -> AigLit {
        let mut borrow = AigLit::false_lit();
        for bit in 0..width {
            let a_lit = self.get_input_bit(a, bit);
            let b_lit = self.get_input_bit(b, bit);
            let not_a_and_b = self.aig.add_and(a_lit.invert(), b_lit);
            let a_xor_b = self.aig.add_xor(a_lit, b_lit);
            let borrow_and_eq = self.aig.add_and(borrow, a_xor_b.invert());
            borrow = self.aig.add_or(not_a_and_b, borrow_and_eq);
        }
        borrow
    }

    /// Compute signed a < b (flip MSB, then unsigned comparison)
    fn signed_lt_borrow(&mut self, a: LirSignalId, b: LirSignalId, width: u32) -> AigLit {
        let mut borrow = AigLit::false_lit();
        for bit in 0..width {
            let mut a_lit = self.get_input_bit(a, bit);
            let mut b_lit = self.get_input_bit(b, bit);
            if bit == width - 1 {
                a_lit = a_lit.invert();
                b_lit = b_lit.invert();
            }
            let not_a_and_b = self.aig.add_and(a_lit.invert(), b_lit);
            let a_xor_b = self.aig.add_xor(a_lit, b_lit);
            let borrow_and_eq = self.aig.add_and(borrow, a_xor_b.invert());
            borrow = self.aig.add_or(not_a_and_b, borrow_and_eq);
        }
        borrow
    }

    /// Build barrel shifter for shift operations
    fn build_barrel_shifter(
        &mut self,
        node: &LirNode,
        width: u32,
        dir: ShiftDir,
        arithmetic: bool,
    ) {
        let data = node.inputs[0];
        let amount = node.inputs[1];
        let fill_bit = if arithmetic {
            self.get_input_bit(data, width - 1)
        } else {
            AigLit::false_lit()
        };

        let mut current: Vec<AigLit> = (0..width)
            .map(|bit| self.get_input_bit(data, bit))
            .collect();

        let stages = if width <= 1 {
            1
        } else {
            (width as f32).log2().ceil() as u32
        };
        for stage in 0..stages {
            let shift_bit = self.get_input_bit(amount, stage);
            let shift_amount = 1u32 << stage;
            let mut next = vec![AigLit::false_lit(); width as usize];

            for bit in 0..width {
                let orig = current[bit as usize];
                let shifted = match dir {
                    ShiftDir::Left => {
                        if bit >= shift_amount {
                            current[(bit - shift_amount) as usize]
                        } else {
                            AigLit::false_lit()
                        }
                    }
                    ShiftDir::Right => {
                        if bit + shift_amount < width {
                            current[(bit + shift_amount) as usize]
                        } else {
                            fill_bit
                        }
                    }
                };
                next[bit as usize] = self.aig.add_mux(shift_bit, shifted, orig);
            }
            current = next;
        }

        for bit in 0..width {
            self.set_output_bit(node.output, bit, current[bit as usize]);
        }
    }

    /// Grade-school unsigned multiplier
    fn build_unsigned_mul(
        &mut self,
        a: LirSignalId,
        b: LirSignalId,
        width: u32,
        result_width: u32,
    ) -> Vec<AigLit> {
        let mut result: Vec<AigLit> = vec![AigLit::false_lit(); result_width as usize];

        for i in 0..width {
            let b_bit = self.get_input_bit(b, i);
            let mut carry = AigLit::false_lit();

            for j in 0..width {
                let out_idx = (i + j) as usize;
                if out_idx >= result_width as usize {
                    break;
                }

                let a_bit = self.get_input_bit(a, j);
                let gated = self.aig.add_and(a_bit, b_bit);

                let sum_ab = self.aig.add_xor(result[out_idx], gated);
                let sum = self.aig.add_xor(sum_ab, carry);

                let ab = self.aig.add_and(result[out_idx], gated);
                let ac = self.aig.add_and(result[out_idx], carry);
                let bc = self.aig.add_and(gated, carry);
                let ab_or_ac = self.aig.add_or(ab, ac);
                carry = self.aig.add_or(ab_or_ac, bc);

                result[out_idx] = sum;
            }
            let mut idx = (i + width) as usize;
            while idx < result_width as usize {
                let sum = self.aig.add_xor(result[idx], carry);
                carry = self.aig.add_and(result[idx], carry);
                result[idx] = sum;
                if carry == AigLit::false_lit() {
                    break;
                }
                idx += 1;
            }
        }

        result
    }

    /// Signed multiplication using sign-magnitude approach
    fn build_signed_mul(
        &mut self,
        a: LirSignalId,
        b: LirSignalId,
        width: u32,
        result_width: u32,
        a_actual_width: u32,
        b_actual_width: u32,
    ) -> Vec<AigLit> {
        let a_sign = self.get_input_bit(a, a_actual_width - 1);
        let b_sign = self.get_input_bit(b, b_actual_width - 1);
        let result_sign = self.aig.add_xor(a_sign, b_sign);

        // Sign-extend inputs
        let a_bits: Vec<AigLit> = (0..width)
            .map(|i| {
                if i < a_actual_width {
                    self.get_input_bit(a, i)
                } else {
                    a_sign
                }
            })
            .collect();
        let b_bits: Vec<AigLit> = (0..width)
            .map(|i| {
                if i < b_actual_width {
                    self.get_input_bit(b, i)
                } else {
                    b_sign
                }
            })
            .collect();

        // Get magnitudes
        let a_neg = self.negate_vector(&a_bits);
        let a_mag = self.mux_vectors(a_sign, &a_neg, &a_bits);
        let b_neg = self.negate_vector(&b_bits);
        let b_mag = self.mux_vectors(b_sign, &b_neg, &b_bits);

        // Unsigned multiply magnitudes
        let unsigned_result = self.unsigned_mul_vectors(&a_mag, &b_mag, result_width);

        // Conditionally negate
        let neg_result = self.negate_vector(&unsigned_result);
        self.mux_vectors(result_sign, &neg_result, &unsigned_result)
    }

    fn unsigned_mul_vectors(
        &mut self,
        a: &[AigLit],
        b: &[AigLit],
        result_width: u32,
    ) -> Vec<AigLit> {
        let width = a.len() as u32;
        let mut result: Vec<AigLit> = vec![AigLit::false_lit(); result_width as usize];

        for i in 0..width {
            let b_bit = b.get(i as usize).copied().unwrap_or(AigLit::false_lit());
            let mut carry = AigLit::false_lit();

            for j in 0..width {
                let out_idx = (i + j) as usize;
                if out_idx >= result_width as usize {
                    break;
                }

                let a_bit = a.get(j as usize).copied().unwrap_or(AigLit::false_lit());
                let gated = self.aig.add_and(a_bit, b_bit);

                let sum_ab = self.aig.add_xor(result[out_idx], gated);
                let sum = self.aig.add_xor(sum_ab, carry);

                let ab = self.aig.add_and(result[out_idx], gated);
                let ac = self.aig.add_and(result[out_idx], carry);
                let bc = self.aig.add_and(gated, carry);
                let ab_or_ac = self.aig.add_or(ab, ac);
                carry = self.aig.add_or(ab_or_ac, bc);

                result[out_idx] = sum;
            }
            let mut idx = (i + width) as usize;
            while idx < result_width as usize {
                let sum = self.aig.add_xor(result[idx], carry);
                carry = self.aig.add_and(result[idx], carry);
                result[idx] = sum;
                if carry == AigLit::false_lit() {
                    break;
                }
                idx += 1;
            }
        }
        result
    }

    fn negate_vector(&mut self, x: &[AigLit]) -> Vec<AigLit> {
        let mut result = Vec::with_capacity(x.len());
        let mut carry = AigLit::true_lit();
        for &bit in x {
            let inv = bit.invert();
            let sum = self.aig.add_xor(inv, carry);
            carry = self.aig.add_and(inv, carry);
            result.push(sum);
        }
        result
    }

    fn mux_vectors(&mut self, sel: AigLit, a: &[AigLit], b: &[AigLit]) -> Vec<AigLit> {
        let width = a.len().max(b.len());
        (0..width)
            .map(|i| {
                let a_bit = a.get(i).copied().unwrap_or(AigLit::false_lit());
                let b_bit = b.get(i).copied().unwrap_or(AigLit::false_lit());
                self.aig.add_mux(sel, a_bit, b_bit)
            })
            .collect()
    }
}

#[derive(Clone, Copy)]
enum ShiftDir {
    Left,
    Right,
}

/// The value of each of `signals` that is the same whatever the module's
/// inputs and registers hold: its bits fold to constants when the logic is
/// built (a signal read before any assignment, or wider than 64 bits, is
/// `None`). Arithmetic is built in the AIG here, not left to a carry chain,
/// so it folds too.
pub fn constant_signal_values(lir: &Lir, signals: &[LirSignalId]) -> Vec<Option<u64>> {
    // A signal nothing drives reads as 0 while the logic is built; here its
    // value is unknown, so it becomes an input
    let mut lir = lir.clone();
    let driven: HashSet<u32> = lir.nodes.iter().map(|n| n.output.0).collect();
    let inputs: HashSet<u32> = lir.inputs.iter().map(|s| s.0).collect();
    let undriven: Vec<LirSignalId> = (0..lir.signals.len() as u32)
        .filter(|id| !driven.contains(id) && !inputs.contains(id))
        .map(LirSignalId)
        .collect();
    lir.inputs.extend(undriven);
    let (_, lits) = LirToSynthAig::new(&lir).build_with_signal_lits();
    signals
        .iter()
        .map(|&sig| {
            let width = lir.signals.get(sig.0 as usize)?.width;
            if width == 0 || width > 64 {
                return None;
            }
            (0..width).try_fold(0u64, |value, bit| {
                let bit_value = lits.get(&(sig.0, bit))?.const_value()?;
                Some(value | (u64::from(bit_value) << bit))
            })
        })
        .collect()
}
