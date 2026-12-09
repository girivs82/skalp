//! NCL (Null Convention Logic) Expansion Pass
//!
//! This module transforms synchronous boolean logic into NCL dual-rail logic.
//! It is the core transformation for asynchronous circuit synthesis.
//!
//! # NCL Basics
//!
//! NCL uses dual-rail encoding:
//! - Each logical bit is represented by two wires: (t, f) for true and false rails
//! - NULL state: t=0, f=0 (spacer between data)
//! - DATA_0: t=0, f=1 (logical 0)
//! - DATA_1: t=1, f=0 (logical 1)
//! - INVALID: t=1, f=1 (never occurs in valid NCL)
//!
//! # Threshold Gates (THmn)
//!
//! THmn gate: output = 1 when ≥m of n inputs are 1, output = 0 when all inputs are 0
//! Key gates:
//! - TH12: 1-of-2 (OR with hysteresis)
//! - TH22: 2-of-2 (C-element, AND with hysteresis)
//!
//! # NCL Gate Mappings
//!
//! | Boolean Op | True Rail           | False Rail          |
//! |------------|---------------------|---------------------|
//! | AND(a,b)   | TH22(a_t, b_t)      | TH12(a_f, b_f)      |
//! | OR(a,b)    | TH12(a_t, b_t)      | TH22(a_f, b_f)      |
//! | NOT(a)     | a_f                 | a_t                 |
//! | XOR(a,b)   | complex (see impl)  | complex (see impl)  |

use crate::lir::{Lir, LirNode, LirNodeId, LirOp, LirSignal, LirSignalId, NclSignalKind};
use indexmap::IndexMap;
use serde::{Deserialize, Serialize};
use tracing::trace;

/// Configuration for NCL expansion
///
/// Note: NCL synthesis now always uses the optimize-first approach:
/// 1. Map to single-rail Boolean gates (AND, OR, NOT, etc.)
/// 2. Apply standard gate optimization (constant folding, DCE, etc.)
/// 3. Convert optimized netlist to dual-rail NCL
/// 4. Add minimal completion detection only at primary outputs
///
/// This approach typically reduces gate count by 50-80% compared to
/// direct NCL expansion.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct NclConfig {
    /// Use weak completion (only monitor outputs) vs strong (monitor all signals)
    pub use_weak_completion: bool,
    /// Maximum depth for completion detection tree (None = automatic)
    pub completion_tree_depth: Option<u32>,
    /// Insert NULL generator at inputs
    pub generate_null_wavefront: bool,
    /// Use opaque NCL arithmetic ops (NclAdd, NclSub) instead of bit-level expansion.
    /// This reduces LIR size by ~12x for arithmetic operations and lets tech_mapper
    /// handle the gate-level expansion directly.
    pub use_opaque_arithmetic: bool,
    /// Boundary-only NCL: Keep internal logic as combinational (single-rail),
    /// only encode/decode at module boundaries. This dramatically reduces gate count
    /// since internal signals don't need dual-rail encoding.
    ///
    /// Architecture:
    /// - Inputs: NCL dual-rail → decode → single-rail
    /// - Internal: Pure combinational logic (unchanged)
    /// - Outputs: single-rail → encode → NCL dual-rail
    /// - Completion detection on outputs
    pub boundary_only: bool,
    /// Where a bundled-data block keeps its state (see [`AsyncState`])
    pub async_state: AsyncState,
    /// The blocks (instance paths) that keep their state as `async_state`
    /// says; the others keep flip-flops. `None`: every block does. See
    /// [`latch_candidates`].
    pub latch_blocks: Option<std::collections::BTreeSet<String>>,
    /// Read a self-timed block's `ready` from registers: the parts of it
    /// computed from the block's own state get registers loaded with the
    /// next state's value (see [`crate::ncl_wants`])
    #[serde(default)]
    pub registered_wants: bool,
}

/// Where a bundled-data async block keeps its state. A flip-flop's clock
/// pin is reachable only from the device's clock network on some FPGAs,
/// which has room for a limited number of strobes; latches built from logic
/// need none. See [`expand_to_ncl_bridged_with`].
#[derive(Debug, Clone, Copy, PartialEq, Eq, Default, Serialize, Deserialize)]
pub enum AsyncState {
    /// Flip-flops clocked by the block's step strobe `go`
    #[default]
    FlipFlop,
    /// Master-slave pairs of latches (two per bit), opened by two enables
    /// made from `go` that are never high together
    MasterSlaveLatch,
    /// One latch per bit, opened by a short pulse at the start of each
    /// step; a register whose output feeds the block's own state gets a
    /// slave as well (see [`expand_to_ncl_bridged_with`])
    PulseLatch,
    /// Master-slave pairs whose masters are open only for a short pulse at
    /// the start of each step (closed while the block waits, so they pass
    /// no glitches), the slaves copying them once they have closed
    PulsedMasterSlave,
}

impl Default for NclConfig {
    fn default() -> Self {
        Self {
            use_weak_completion: true,
            completion_tree_depth: None,
            generate_null_wavefront: true,
            use_opaque_arithmetic: true, // Enable by default for performance
            boundary_only: true, // Boundary-only NCL for efficiency (simulation needs hybrid mode)
            async_state: AsyncState::FlipFlop,
            latch_blocks: None,
            registered_wants: false,
        }
    }
}

/// Result of NCL expansion
#[derive(Debug)]
pub struct NclExpandResult {
    /// The transformed NCL LIR
    pub lir: Lir,
    /// Mapping from original signals to their dual-rail pairs (t, f)
    pub dual_rail_map: IndexMap<LirSignalId, DualRailPair>,
    /// Completion signals for each barrier stage
    pub stage_completions: Vec<LirSignalId>,
}

/// A signal representing dual-rail encoding.
///
/// For a W-bit logical signal, this is a 2W-bit signal where:
/// - Bits [0, 2, 4, ...] are the true rails
/// - Bits [1, 3, 5, ...] are the false rails
///
/// This allows the tech_mapper to correctly map NCL operations.
#[derive(Debug, Clone, Copy)]
pub struct DualRailSignal {
    /// The combined dual-rail signal ID
    pub id: LirSignalId,
    /// The original logical width (actual signal width is 2x this)
    pub logical_width: u32,
}

/// Legacy pair representation (for backward compatibility during transition)
#[derive(Debug, Clone, Copy)]
pub struct DualRailPair {
    /// True rail signal ID
    pub t: LirSignalId,
    /// False rail signal ID
    pub f: LirSignalId,
}

/// NCL expansion context
struct NclExpander {
    /// The LIR being built
    lir: Lir,
    /// Next signal ID
    next_signal_id: u32,
    /// Next node ID
    next_node_id: u32,
    /// Mapping from original signal to dual-rail pair
    dual_rail_map: IndexMap<LirSignalId, DualRailPair>,
    /// Configuration
    config: NclConfig,
}

impl NclExpander {
    fn new(original_name: &str, config: NclConfig) -> Self {
        Self {
            lir: Lir::new(format!("{}_ncl", original_name)),
            next_signal_id: 0,
            next_node_id: 0,
            dual_rail_map: IndexMap::new(),
            config,
        }
    }

    /// Allocate a new signal
    fn alloc_signal(&mut self, name: String, width: u32) -> LirSignalId {
        let id = LirSignalId(self.next_signal_id);
        self.next_signal_id += 1;
        self.lir.signals.push(LirSignal {
            id,
            name,
            width,
            driver: None,
            is_input: false,
            is_output: false,
            is_detection: false,
            ncl_info: None,
            initial: None,
            timing_exception: None,
            is_clock: false,
            clock_hz: None,
        });
        id
    }

    /// Allocate a new node
    fn alloc_node(
        &mut self,
        op: LirOp,
        inputs: Vec<LirSignalId>,
        output: LirSignalId,
    ) -> LirNodeId {
        self.alloc_node_with_path(op, inputs, output, String::new())
    }

    fn alloc_node_with_path(
        &mut self,
        op: LirOp,
        inputs: Vec<LirSignalId>,
        output: LirSignalId,
        path: String,
    ) -> LirNodeId {
        let id = LirNodeId(self.next_node_id);
        self.next_node_id += 1;
        self.lir.nodes.push(LirNode {
            id,
            op,
            inputs,
            output,
            path,
            clock: None,
            reset: None,
        });
        id
    }

    /// Create dual-rail signals for an original signal
    fn create_dual_rail(&mut self, original: &LirSignal) -> DualRailPair {
        let t = self.alloc_signal(format!("{}_t", original.name), original.width);
        let f = self.alloc_signal(format!("{}_f", original.name), original.width);
        DualRailPair { t, f }
    }

    /// Expand a single-rail AND to NCL dual-rail
    /// AND(a,b): t = TH22(a_t, b_t), f = TH12(a_f, b_f)
    ///
    /// Uses TH22 for true rail (C-element: both inputs must be high)
    /// Uses TH12 for false rail (OR: either input high)
    fn expand_and(&mut self, a: DualRailPair, b: DualRailPair, dest: DualRailPair, width: u32) {
        // NCL AND:
        // - True rail: TH22(a_t, b_t) - C-element, output 1 when both 1, output 0 when both 0
        // - False rail: TH12(a_f, b_f) - OR with hysteresis, output 1 when any 1, output 0 when both 0
        //
        // We use LirOp::Th22 and LirOp::Th12 which are proper NCL threshold gates
        // with hysteresis behavior - they hold their previous value during transitions.
        self.alloc_node(LirOp::Th22 { width }, vec![a.t, b.t], dest.t);
        self.alloc_node(LirOp::Th12 { width }, vec![a.f, b.f], dest.f);
    }

    /// Expand a single-rail OR to NCL dual-rail
    /// OR(a,b): t = TH12(a_t, b_t), f = TH22(a_f, b_f)
    ///
    /// Uses TH12 for true rail (OR: either input high)
    /// Uses TH22 for false rail (C-element: both inputs must be high)
    fn expand_or(&mut self, a: DualRailPair, b: DualRailPair, dest: DualRailPair, width: u32) {
        // NCL OR:
        // - True rail: TH12(a_t, b_t) - OR with hysteresis, output 1 when any 1
        // - False rail: TH22(a_f, b_f) - C-element, output 1 when both 1
        self.alloc_node(LirOp::Th12 { width }, vec![a.t, b.t], dest.t);
        self.alloc_node(LirOp::Th22 { width }, vec![a.f, b.f], dest.f);
    }

    /// Expand a single-rail NOT to NCL dual-rail
    /// NOT(a): t = a_f, f = a_t (just swap rails)
    /// Uses the destination dual-rail pair to ensure proper signal connectivity
    fn expand_not(&mut self, a: DualRailPair, dest: DualRailPair, width: u32) {
        // NCL NOT just swaps rails: dest.t gets a.f, dest.f gets a.t
        // Create two buffer operations to implement the swap
        // dest.t = buffer(a.f)
        self.alloc_node(LirOp::Buf { width }, vec![a.f], dest.t);
        // dest.f = buffer(a.t)
        self.alloc_node(LirOp::Buf { width }, vec![a.t], dest.f);
    }

    /// Expand a buffer (identity) to NCL dual-rail
    /// BUF(a): t = a_t, f = a_f (copy both rails)
    /// Uses the destination dual-rail pair to ensure proper signal connectivity
    fn expand_buf(&mut self, a: DualRailPair, dest: DualRailPair, width: u32) {
        // NCL buffer copies both rails: dest.t gets a.t, dest.f gets a.f
        // dest.t = buffer(a.t)
        self.alloc_node(LirOp::Buf { width }, vec![a.t], dest.t);
        // dest.f = buffer(a.f)
        self.alloc_node(LirOp::Buf { width }, vec![a.f], dest.f);
    }

    /// Expand XOR to NCL dual-rail
    /// XOR in dual-rail (using threshold gates for proper NCL behavior):
    /// - True rail: TH12(TH22(a_t, b_f), TH22(a_f, b_t))
    /// - False rail: TH12(TH22(a_t, b_t), TH22(a_f, b_f))
    fn expand_xor(&mut self, a: DualRailPair, b: DualRailPair, dest: DualRailPair, width: u32) {
        // Intermediate signals
        let at_bf = self.alloc_signal(format!("xor_at_bf_{}", self.next_signal_id), width);
        let af_bt = self.alloc_signal(format!("xor_af_bt_{}", self.next_signal_id), width);
        let at_bt = self.alloc_signal(format!("xor_at_bt_{}", self.next_signal_id), width);
        let af_bf = self.alloc_signal(format!("xor_af_bf_{}", self.next_signal_id), width);

        // TH22(a_t, b_f) - C-element for a_t AND b_f
        self.alloc_node(LirOp::Th22 { width }, vec![a.t, b.f], at_bf);
        // TH22(a_f, b_t) - C-element for a_f AND b_t
        self.alloc_node(LirOp::Th22 { width }, vec![a.f, b.t], af_bt);
        // True rail: TH12(at_bf, af_bt) - OR with hysteresis
        self.alloc_node(LirOp::Th12 { width }, vec![at_bf, af_bt], dest.t);

        // TH22(a_t, b_t) - C-element for a_t AND b_t
        self.alloc_node(LirOp::Th22 { width }, vec![a.t, b.t], at_bt);
        // TH22(a_f, b_f) - C-element for a_f AND b_f
        self.alloc_node(LirOp::Th22 { width }, vec![a.f, b.f], af_bf);
        // False rail: TH12(at_bt, af_bf) - OR with hysteresis
        self.alloc_node(LirOp::Th12 { width }, vec![at_bt, af_bf], dest.f);
    }

    /// Create completion detection for a set of dual-rail signals
    fn create_completion(&mut self, signals: &[DualRailPair]) -> LirSignalId {
        let completion = self.alloc_signal(format!("completion_{}", self.next_signal_id), 1);

        // Collect all t and f rails
        let mut inputs = Vec::new();
        for pair in signals {
            inputs.push(pair.t);
            inputs.push(pair.f);
        }

        let width = signals.len() as u32;
        self.alloc_node(LirOp::NclComplete { width }, inputs, completion);

        completion
    }

    /// Expand an NCL adder using proper ripple-carry chain
    /// NCL full adder: sum = a XOR b XOR cin, cout = majority(a,b,cin)
    /// Uses TH12/TH22 gates with bit-by-bit carry propagation
    fn expand_add(&mut self, a: DualRailPair, b: DualRailPair, dest: DualRailPair, width: u32) {
        // Build ripple-carry NCL adder bit-by-bit
        // For each bit: sum = XOR(XOR(a, b), cin), cout = MAJ(a, b, cin)

        let id = self.next_signal_id;
        self.next_signal_id += 1;

        // Collect sum bits for final concatenation
        let mut sum_t_bits: Vec<LirSignalId> = Vec::with_capacity(width as usize);
        let mut sum_f_bits: Vec<LirSignalId> = Vec::with_capacity(width as usize);

        // Initialize carry to 0 (dual-rail: t=0, f=1)
        let carry_init_t = self.alloc_signal(format!("add_cin_t_{}", id), 1);
        let carry_init_f = self.alloc_signal(format!("add_cin_f_{}", id), 1);
        let const_zero = self.alloc_signal(format!("add_zero_{}", id), 1);
        let const_one = self.alloc_signal(format!("add_one_{}", id), 1);
        self.alloc_node(LirOp::Constant { width: 1, value: 0 }, vec![], const_zero);
        self.alloc_node(LirOp::Constant { width: 1, value: 1 }, vec![], const_one);
        self.alloc_node(LirOp::Buf { width: 1 }, vec![const_zero], carry_init_t);
        self.alloc_node(LirOp::Buf { width: 1 }, vec![const_one], carry_init_f);

        let mut carry_t = carry_init_t;
        let mut carry_f = carry_init_f;

        for i in 0..width {
            // Extract bit i from a and b
            let a_t_i = self.alloc_signal(format!("add_a_t_{}_{}", id, i), 1);
            let a_f_i = self.alloc_signal(format!("add_a_f_{}_{}", id, i), 1);
            let b_t_i = self.alloc_signal(format!("add_b_t_{}_{}", id, i), 1);
            let b_f_i = self.alloc_signal(format!("add_b_f_{}_{}", id, i), 1);

            self.alloc_node(
                LirOp::RangeSelect {
                    width,
                    high: i,
                    low: i,
                },
                vec![a.t],
                a_t_i,
            );
            self.alloc_node(
                LirOp::RangeSelect {
                    width,
                    high: i,
                    low: i,
                },
                vec![a.f],
                a_f_i,
            );
            self.alloc_node(
                LirOp::RangeSelect {
                    width,
                    high: i,
                    low: i,
                },
                vec![b.t],
                b_t_i,
            );
            self.alloc_node(
                LirOp::RangeSelect {
                    width,
                    high: i,
                    low: i,
                },
                vec![b.f],
                b_f_i,
            );

            // XOR(a, b) for this bit
            let xor_ab_t = self.alloc_signal(format!("add_xor_ab_t_{}_{}", id, i), 1);
            let xor_ab_f = self.alloc_signal(format!("add_xor_ab_f_{}_{}", id, i), 1);

            // NCL XOR: t = TH12(TH22(a_t,b_f), TH22(a_f,b_t))
            //          f = TH12(TH22(a_t,b_t), TH22(a_f,b_f))
            let at_bf = self.alloc_signal(format!("add_at_bf_{}_{}", id, i), 1);
            let af_bt = self.alloc_signal(format!("add_af_bt_{}_{}", id, i), 1);
            self.alloc_node(LirOp::Th22 { width: 1 }, vec![a_t_i, b_f_i], at_bf);
            self.alloc_node(LirOp::Th22 { width: 1 }, vec![a_f_i, b_t_i], af_bt);
            self.alloc_node(LirOp::Th12 { width: 1 }, vec![at_bf, af_bt], xor_ab_t);

            let at_bt = self.alloc_signal(format!("add_at_bt_{}_{}", id, i), 1);
            let af_bf = self.alloc_signal(format!("add_af_bf_{}_{}", id, i), 1);
            self.alloc_node(LirOp::Th22 { width: 1 }, vec![a_t_i, b_t_i], at_bt);
            self.alloc_node(LirOp::Th22 { width: 1 }, vec![a_f_i, b_f_i], af_bf);
            self.alloc_node(LirOp::Th12 { width: 1 }, vec![at_bt, af_bf], xor_ab_f);

            // XOR(xor_ab, cin) for sum
            let sum_t_i = self.alloc_signal(format!("add_sum_t_{}_{}", id, i), 1);
            let sum_f_i = self.alloc_signal(format!("add_sum_f_{}_{}", id, i), 1);

            let xor_ct = self.alloc_signal(format!("add_xor_ct_{}_{}", id, i), 1);
            let xor_cf = self.alloc_signal(format!("add_xor_cf_{}_{}", id, i), 1);
            self.alloc_node(LirOp::Th22 { width: 1 }, vec![xor_ab_t, carry_f], xor_ct);
            self.alloc_node(LirOp::Th22 { width: 1 }, vec![xor_ab_f, carry_t], xor_cf);
            self.alloc_node(LirOp::Th12 { width: 1 }, vec![xor_ct, xor_cf], sum_t_i);

            let xor_dt = self.alloc_signal(format!("add_xor_dt_{}_{}", id, i), 1);
            let xor_df = self.alloc_signal(format!("add_xor_df_{}_{}", id, i), 1);
            self.alloc_node(LirOp::Th22 { width: 1 }, vec![xor_ab_t, carry_t], xor_dt);
            self.alloc_node(LirOp::Th22 { width: 1 }, vec![xor_ab_f, carry_f], xor_df);
            self.alloc_node(LirOp::Th12 { width: 1 }, vec![xor_dt, xor_df], sum_f_i);

            sum_t_bits.push(sum_t_i);
            sum_f_bits.push(sum_f_i);

            // Carry out = MAJ(a, b, cin) = OR(AND(a,b), AND(b,cin), AND(a,cin))
            // NCL AND: t = TH22(a_t, b_t), f = TH12(a_f, b_f)
            // NCL OR:  t = TH12(a_t, b_t), f = TH22(a_f, b_f)

            // AND(a, b)
            let and_ab_t = self.alloc_signal(format!("add_and_ab_t_{}_{}", id, i), 1);
            let and_ab_f = self.alloc_signal(format!("add_and_ab_f_{}_{}", id, i), 1);
            self.alloc_node(LirOp::Th22 { width: 1 }, vec![a_t_i, b_t_i], and_ab_t);
            self.alloc_node(LirOp::Th12 { width: 1 }, vec![a_f_i, b_f_i], and_ab_f);

            // AND(b, cin)
            let and_bc_t = self.alloc_signal(format!("add_and_bc_t_{}_{}", id, i), 1);
            let and_bc_f = self.alloc_signal(format!("add_and_bc_f_{}_{}", id, i), 1);
            self.alloc_node(LirOp::Th22 { width: 1 }, vec![b_t_i, carry_t], and_bc_t);
            self.alloc_node(LirOp::Th12 { width: 1 }, vec![b_f_i, carry_f], and_bc_f);

            // AND(a, cin)
            let and_ac_t = self.alloc_signal(format!("add_and_ac_t_{}_{}", id, i), 1);
            let and_ac_f = self.alloc_signal(format!("add_and_ac_f_{}_{}", id, i), 1);
            self.alloc_node(LirOp::Th22 { width: 1 }, vec![a_t_i, carry_t], and_ac_t);
            self.alloc_node(LirOp::Th12 { width: 1 }, vec![a_f_i, carry_f], and_ac_f);

            // OR of all three ANDs for carry true rail
            let or_ab_bc_t = self.alloc_signal(format!("add_or_ab_bc_t_{}_{}", id, i), 1);
            self.alloc_node(
                LirOp::Th12 { width: 1 },
                vec![and_ab_t, and_bc_t],
                or_ab_bc_t,
            );
            let new_carry_t = self.alloc_signal(format!("add_cout_t_{}_{}", id, i), 1);
            self.alloc_node(
                LirOp::Th12 { width: 1 },
                vec![or_ab_bc_t, and_ac_t],
                new_carry_t,
            );

            // AND of all three ORs for carry false rail (De Morgan: NOT(OR(...)) = AND(NOT(...)))
            let or_ab_bc_f = self.alloc_signal(format!("add_or_ab_bc_f_{}_{}", id, i), 1);
            self.alloc_node(
                LirOp::Th22 { width: 1 },
                vec![and_ab_f, and_bc_f],
                or_ab_bc_f,
            );
            let new_carry_f = self.alloc_signal(format!("add_cout_f_{}_{}", id, i), 1);
            self.alloc_node(
                LirOp::Th22 { width: 1 },
                vec![or_ab_bc_f, and_ac_f],
                new_carry_f,
            );

            carry_t = new_carry_t;
            carry_f = new_carry_f;
        }

        // Concatenate sum bits into final result
        // Note: Concat uses {a, b, ...} convention where first element is MSB
        // We need to reverse since sum_t_bits[0] is bit 0 (LSB)
        if width == 1 {
            self.alloc_node(LirOp::Buf { width: 1 }, vec![sum_t_bits[0]], dest.t);
            self.alloc_node(LirOp::Buf { width: 1 }, vec![sum_f_bits[0]], dest.f);
        } else {
            let widths: Vec<u32> = vec![1; width as usize];
            // Reverse to put MSB first in concat
            let sum_t_reversed: Vec<_> = sum_t_bits.into_iter().rev().collect();
            let sum_f_reversed: Vec<_> = sum_f_bits.into_iter().rev().collect();
            self.alloc_node(
                LirOp::Concat {
                    widths: widths.clone(),
                },
                sum_t_reversed,
                dest.t,
            );
            self.alloc_node(LirOp::Concat { widths }, sum_f_reversed, dest.f);
        }
    }

    /// Expand an NCL subtractor using proper two's complement: a - b = a + (~b) + 1
    /// Uses ripple-carry chain with carry-in = 1
    fn expand_sub(&mut self, a: DualRailPair, b: DualRailPair, dest: DualRailPair, width: u32) {
        // Subtraction: a - b = a + (~b) + 1
        // In NCL, inverting b means swapping t and f rails
        // We use the same ripple-carry but with carry-in = 1

        let id = self.next_signal_id;
        self.next_signal_id += 1;

        // Invert b by swapping rails (NCL NOT)
        let b_inv = DualRailPair { t: b.f, f: b.t };

        // Collect difference bits for final concatenation
        let mut diff_t_bits: Vec<LirSignalId> = Vec::with_capacity(width as usize);
        let mut diff_f_bits: Vec<LirSignalId> = Vec::with_capacity(width as usize);

        // Initialize carry to 1 (dual-rail: t=1, f=0) for two's complement
        let carry_init_t = self.alloc_signal(format!("sub_cin_t_{}", id), 1);
        let carry_init_f = self.alloc_signal(format!("sub_cin_f_{}", id), 1);
        let const_zero = self.alloc_signal(format!("sub_zero_{}", id), 1);
        let const_one = self.alloc_signal(format!("sub_one_{}", id), 1);
        self.alloc_node(LirOp::Constant { width: 1, value: 0 }, vec![], const_zero);
        self.alloc_node(LirOp::Constant { width: 1, value: 1 }, vec![], const_one);
        self.alloc_node(LirOp::Buf { width: 1 }, vec![const_one], carry_init_t);
        self.alloc_node(LirOp::Buf { width: 1 }, vec![const_zero], carry_init_f);

        let mut carry_t = carry_init_t;
        let mut carry_f = carry_init_f;

        for i in 0..width {
            // Extract bit i from a and inverted b
            let a_t_i = self.alloc_signal(format!("sub_a_t_{}_{}", id, i), 1);
            let a_f_i = self.alloc_signal(format!("sub_a_f_{}_{}", id, i), 1);
            let binv_t_i = self.alloc_signal(format!("sub_binv_t_{}_{}", id, i), 1);
            let binv_f_i = self.alloc_signal(format!("sub_binv_f_{}_{}", id, i), 1);

            self.alloc_node(
                LirOp::RangeSelect {
                    width,
                    high: i,
                    low: i,
                },
                vec![a.t],
                a_t_i,
            );
            self.alloc_node(
                LirOp::RangeSelect {
                    width,
                    high: i,
                    low: i,
                },
                vec![a.f],
                a_f_i,
            );
            self.alloc_node(
                LirOp::RangeSelect {
                    width,
                    high: i,
                    low: i,
                },
                vec![b_inv.t],
                binv_t_i,
            );
            self.alloc_node(
                LirOp::RangeSelect {
                    width,
                    high: i,
                    low: i,
                },
                vec![b_inv.f],
                binv_f_i,
            );

            // XOR(a, ~b) for this bit
            let xor_ab_t = self.alloc_signal(format!("sub_xor_ab_t_{}_{}", id, i), 1);
            let xor_ab_f = self.alloc_signal(format!("sub_xor_ab_f_{}_{}", id, i), 1);

            let at_bf = self.alloc_signal(format!("sub_at_bf_{}_{}", id, i), 1);
            let af_bt = self.alloc_signal(format!("sub_af_bt_{}_{}", id, i), 1);
            self.alloc_node(LirOp::Th22 { width: 1 }, vec![a_t_i, binv_f_i], at_bf);
            self.alloc_node(LirOp::Th22 { width: 1 }, vec![a_f_i, binv_t_i], af_bt);
            self.alloc_node(LirOp::Th12 { width: 1 }, vec![at_bf, af_bt], xor_ab_t);

            let at_bt = self.alloc_signal(format!("sub_at_bt_{}_{}", id, i), 1);
            let af_bf = self.alloc_signal(format!("sub_af_bf_{}_{}", id, i), 1);
            self.alloc_node(LirOp::Th22 { width: 1 }, vec![a_t_i, binv_t_i], at_bt);
            self.alloc_node(LirOp::Th22 { width: 1 }, vec![a_f_i, binv_f_i], af_bf);
            self.alloc_node(LirOp::Th12 { width: 1 }, vec![at_bt, af_bf], xor_ab_f);

            // XOR(xor_ab, cin) for difference
            let diff_t_i = self.alloc_signal(format!("sub_diff_t_{}_{}", id, i), 1);
            let diff_f_i = self.alloc_signal(format!("sub_diff_f_{}_{}", id, i), 1);

            let xor_ct = self.alloc_signal(format!("sub_xor_ct_{}_{}", id, i), 1);
            let xor_cf = self.alloc_signal(format!("sub_xor_cf_{}_{}", id, i), 1);
            self.alloc_node(LirOp::Th22 { width: 1 }, vec![xor_ab_t, carry_f], xor_ct);
            self.alloc_node(LirOp::Th22 { width: 1 }, vec![xor_ab_f, carry_t], xor_cf);
            self.alloc_node(LirOp::Th12 { width: 1 }, vec![xor_ct, xor_cf], diff_t_i);

            let xor_dt = self.alloc_signal(format!("sub_xor_dt_{}_{}", id, i), 1);
            let xor_df = self.alloc_signal(format!("sub_xor_df_{}_{}", id, i), 1);
            self.alloc_node(LirOp::Th22 { width: 1 }, vec![xor_ab_t, carry_t], xor_dt);
            self.alloc_node(LirOp::Th22 { width: 1 }, vec![xor_ab_f, carry_f], xor_df);
            self.alloc_node(LirOp::Th12 { width: 1 }, vec![xor_dt, xor_df], diff_f_i);

            diff_t_bits.push(diff_t_i);
            diff_f_bits.push(diff_f_i);

            // Carry out = MAJ(a, ~b, cin)
            let and_ab_t = self.alloc_signal(format!("sub_and_ab_t_{}_{}", id, i), 1);
            let and_ab_f = self.alloc_signal(format!("sub_and_ab_f_{}_{}", id, i), 1);
            self.alloc_node(LirOp::Th22 { width: 1 }, vec![a_t_i, binv_t_i], and_ab_t);
            self.alloc_node(LirOp::Th12 { width: 1 }, vec![a_f_i, binv_f_i], and_ab_f);

            let and_bc_t = self.alloc_signal(format!("sub_and_bc_t_{}_{}", id, i), 1);
            let and_bc_f = self.alloc_signal(format!("sub_and_bc_f_{}_{}", id, i), 1);
            self.alloc_node(LirOp::Th22 { width: 1 }, vec![binv_t_i, carry_t], and_bc_t);
            self.alloc_node(LirOp::Th12 { width: 1 }, vec![binv_f_i, carry_f], and_bc_f);

            let and_ac_t = self.alloc_signal(format!("sub_and_ac_t_{}_{}", id, i), 1);
            let and_ac_f = self.alloc_signal(format!("sub_and_ac_f_{}_{}", id, i), 1);
            self.alloc_node(LirOp::Th22 { width: 1 }, vec![a_t_i, carry_t], and_ac_t);
            self.alloc_node(LirOp::Th12 { width: 1 }, vec![a_f_i, carry_f], and_ac_f);

            let or_ab_bc_t = self.alloc_signal(format!("sub_or_ab_bc_t_{}_{}", id, i), 1);
            self.alloc_node(
                LirOp::Th12 { width: 1 },
                vec![and_ab_t, and_bc_t],
                or_ab_bc_t,
            );
            let new_carry_t = self.alloc_signal(format!("sub_cout_t_{}_{}", id, i), 1);
            self.alloc_node(
                LirOp::Th12 { width: 1 },
                vec![or_ab_bc_t, and_ac_t],
                new_carry_t,
            );

            let or_ab_bc_f = self.alloc_signal(format!("sub_or_ab_bc_f_{}_{}", id, i), 1);
            self.alloc_node(
                LirOp::Th22 { width: 1 },
                vec![and_ab_f, and_bc_f],
                or_ab_bc_f,
            );
            let new_carry_f = self.alloc_signal(format!("sub_cout_f_{}_{}", id, i), 1);
            self.alloc_node(
                LirOp::Th22 { width: 1 },
                vec![or_ab_bc_f, and_ac_f],
                new_carry_f,
            );

            carry_t = new_carry_t;
            carry_f = new_carry_f;
        }

        // Concatenate difference bits into final result
        // Note: Concat uses {a, b, ...} convention where first element is MSB
        // We need to reverse since diff_t_bits[0] is bit 0 (LSB)
        if width == 1 {
            self.alloc_node(LirOp::Buf { width: 1 }, vec![diff_t_bits[0]], dest.t);
            self.alloc_node(LirOp::Buf { width: 1 }, vec![diff_f_bits[0]], dest.f);
        } else {
            let widths: Vec<u32> = vec![1; width as usize];
            // Reverse to put MSB first in concat
            let diff_t_reversed: Vec<_> = diff_t_bits.into_iter().rev().collect();
            let diff_f_reversed: Vec<_> = diff_f_bits.into_iter().rev().collect();
            self.alloc_node(
                LirOp::Concat {
                    widths: widths.clone(),
                },
                diff_t_reversed,
                dest.t,
            );
            self.alloc_node(LirOp::Concat { widths }, diff_f_reversed, dest.f);
        }
    }

    /// Expand an NCL adder using opaque NclAdd operation (LIR optimization).
    ///
    /// This emits a single LirOp::NclAdd instead of bit-by-bit ripple-carry expansion.
    /// The tech_mapper handles the gate-level expansion directly.
    ///
    /// For a W-bit adder, this reduces LIR from ~25*W nodes to ~2*W+3 nodes (12x reduction).
    /// The output is interleaved format [t0, f0, t1, f1, ...] which we deinterleave.
    fn expand_add_opaque(
        &mut self,
        a: DualRailPair,
        b: DualRailPair,
        dest: DualRailPair,
        width: u32,
    ) {
        let id = self.next_signal_id;
        self.next_signal_id += 1;

        // Create interleaved output signal (2 * width bits)
        let interleaved = self.alloc_signal(format!("ncl_add_interleaved_{}", id), width * 2);

        // Emit NclAdd: inputs are a_t, a_f, b_t, b_f (each width bits)
        // Output is interleaved: [t0, f0, t1, f1, ...]
        // Use unique path to avoid cell name collisions when multiple ADD ops exist
        self.alloc_node_with_path(
            LirOp::NclAdd { width },
            vec![a.t, a.f, b.t, b.f],
            interleaved,
            format!("ncl_add_{}", id),
        );

        // Deinterleave: extract t and f rails from interleaved output
        self.deinterleave_to_pair(interleaved, dest, width);
    }

    /// Expand an NCL subtractor using opaque NclSub operation (LIR optimization).
    ///
    /// Similar to expand_add_opaque but for subtraction.
    /// Note: NclSub expects the inverted b rails (swapped), so we pass b.f as the "true" rail
    /// and b.t as the "false" rail to implement a - b = a + (~b) + 1.
    fn expand_sub_opaque(
        &mut self,
        a: DualRailPair,
        b: DualRailPair,
        dest: DualRailPair,
        width: u32,
    ) {
        let id = self.next_signal_id;
        self.next_signal_id += 1;

        // Create interleaved output signal (2 * width bits)
        let interleaved = self.alloc_signal(format!("ncl_sub_interleaved_{}", id), width * 2);

        // Emit NclSub: inputs are a_t, a_f, ~b_t (=b_f), ~b_f (=b_t)
        // The inversion of b (swap rails) implements two's complement: a + (~b) + 1
        // Output is interleaved: [t0, f0, t1, f1, ...]
        // Use unique path to avoid cell name collisions when multiple SUB ops exist
        self.alloc_node_with_path(
            LirOp::NclSub { width },
            vec![a.t, a.f, b.f, b.t], // Note: b rails are swapped for inversion
            interleaved,
            format!("ncl_sub_{}", id),
        );

        // Deinterleave: extract t and f rails from interleaved output
        self.deinterleave_to_pair(interleaved, dest, width);
    }

    /// Helper to deinterleave an interleaved signal [t0, f0, t1, f1, ...] into a DualRailPair.
    fn deinterleave_to_pair(&mut self, interleaved: LirSignalId, dest: DualRailPair, width: u32) {
        let id = self.next_signal_id;
        self.next_signal_id += 1;

        if width == 1 {
            // Special case: width 1, just use RangeSelect
            self.alloc_node(
                LirOp::RangeSelect {
                    width: 2,
                    high: 0,
                    low: 0,
                },
                vec![interleaved],
                dest.t,
            );
            self.alloc_node(
                LirOp::RangeSelect {
                    width: 2,
                    high: 1,
                    low: 1,
                },
                vec![interleaved],
                dest.f,
            );
        } else {
            // Extract individual bits and concatenate
            let mut t_bits: Vec<LirSignalId> = Vec::with_capacity(width as usize);
            let mut f_bits: Vec<LirSignalId> = Vec::with_capacity(width as usize);

            for i in 0..width {
                let t_bit = self.alloc_signal(format!("deint_t{}_{}", i, id), 1);
                let f_bit = self.alloc_signal(format!("deint_f{}_{}", i, id), 1);

                // t_bit[i] = interleaved[2*i]
                self.alloc_node(
                    LirOp::RangeSelect {
                        width: width * 2,
                        high: 2 * i,
                        low: 2 * i,
                    },
                    vec![interleaved],
                    t_bit,
                );
                // f_bit[i] = interleaved[2*i + 1]
                self.alloc_node(
                    LirOp::RangeSelect {
                        width: width * 2,
                        high: 2 * i + 1,
                        low: 2 * i + 1,
                    },
                    vec![interleaved],
                    f_bit,
                );

                t_bits.push(t_bit);
                f_bits.push(f_bit);
            }

            // Concatenate bits into dest.t and dest.f
            // Reverse because Concat puts first element as MSB
            let widths: Vec<u32> = vec![1; width as usize];
            let t_reversed: Vec<_> = t_bits.into_iter().rev().collect();
            let f_reversed: Vec<_> = f_bits.into_iter().rev().collect();

            self.alloc_node(
                LirOp::Concat {
                    widths: widths.clone(),
                },
                t_reversed,
                dest.t,
            );
            self.alloc_node(LirOp::Concat { widths }, f_reversed, dest.f);
        }
    }

    /// Expand an NCL multiplier using opaque NclMul operation.
    ///
    /// Uses the same opaque approach as expand_add_opaque for proper NULL/DATA handling.
    /// The NclMul operation takes all 4 dual-rail inputs (a_t, a_f, b_t, b_f) and
    /// produces properly-encoded interleaved output that respects NCL phase transitions.
    fn expand_mul(
        &mut self,
        a: DualRailPair,
        b: DualRailPair,
        dest: DualRailPair,
        input_width: u32,
        result_width: u32,
    ) {
        let id = self.next_signal_id;
        self.next_signal_id += 1;

        // Create interleaved output signal (2 * result_width bits)
        let interleaved =
            self.alloc_signal(format!("ncl_mul_interleaved_{}", id), result_width * 2);

        // Emit NclMul: inputs are a_t, a_f, b_t, b_f (each input_width bits)
        // Output is interleaved: [t0, f0, t1, f1, ...] for result_width bits
        // Use unique path to avoid cell name collisions when multiple MUL ops exist
        self.alloc_node_with_path(
            LirOp::NclMul {
                input_width,
                result_width,
            },
            vec![a.t, a.f, b.t, b.f],
            interleaved,
            format!("ncl_mul_{}", id),
        );

        // Deinterleave: extract t and f rails from interleaved output
        self.deinterleave_to_pair(interleaved, dest, result_width);
    }

    /// Expand an NCL less-than comparator using opaque NclLt operation.
    /// The opaque approach takes all dual-rail inputs and produces properly-encoded output
    /// that respects NULL/DATA phase transitions.
    fn expand_lt(&mut self, a: DualRailPair, b: DualRailPair, dest: DualRailPair, width: u32) {
        let id = self.next_signal_id;
        self.next_signal_id += 1;

        // Create interleaved output signal (2 bits: t, f for 1-bit result)
        let interleaved = self.alloc_signal(format!("ncl_lt_interleaved_{}", id), 2);

        // Emit NclLt: inputs are a_t, a_f, b_t, b_f (each width bits)
        // Output is interleaved: [t, f] for 1-bit result
        // Use unique path to avoid net name collision during flattening
        self.alloc_node_with_path(
            LirOp::NclLt { width },
            vec![a.t, a.f, b.t, b.f],
            interleaved,
            format!("ncl_lt_{}", id),
        );

        // Deinterleave: extract t and f rails from interleaved output
        self.alloc_node(
            LirOp::RangeSelect {
                width: 2,
                high: 0,
                low: 0,
            },
            vec![interleaved],
            dest.t,
        );
        self.alloc_node(
            LirOp::RangeSelect {
                width: 2,
                high: 1,
                low: 1,
            },
            vec![interleaved],
            dest.f,
        );
    }

    /// Expand signed less-than comparison to NCL
    /// For signed comparison:
    /// - If a_sign=1 and b_sign=0: a is negative, b is positive -> a < b (true)
    /// - If a_sign=0 and b_sign=1: a is positive, b is negative -> a > b (false)
    /// - If signs are equal: use unsigned comparison
    ///
    /// Formula: result = (a_sign AND NOT b_sign) OR ((a_sign XNOR b_sign) AND (a < b unsigned))
    fn expand_signed_lt(
        &mut self,
        a: DualRailPair,
        b: DualRailPair,
        dest: DualRailPair,
        width: u32,
    ) {
        let id = self.next_signal_id;
        self.next_signal_id += 1;

        // Extract sign bits (MSB)
        let a_sign_t = self.alloc_signal(format!("slt_asign_t_{}", id), 1);
        let a_sign_f = self.alloc_signal(format!("slt_asign_f_{}", id), 1);
        let b_sign_t = self.alloc_signal(format!("slt_bsign_t_{}", id), 1);
        let b_sign_f = self.alloc_signal(format!("slt_bsign_f_{}", id), 1);

        self.alloc_node(
            LirOp::RangeSelect {
                width,
                high: width - 1,
                low: width - 1,
            },
            vec![a.t],
            a_sign_t,
        );
        self.alloc_node(
            LirOp::RangeSelect {
                width,
                high: width - 1,
                low: width - 1,
            },
            vec![a.f],
            a_sign_f,
        );
        self.alloc_node(
            LirOp::RangeSelect {
                width,
                high: width - 1,
                low: width - 1,
            },
            vec![b.t],
            b_sign_t,
        );
        self.alloc_node(
            LirOp::RangeSelect {
                width,
                high: width - 1,
                low: width - 1,
            },
            vec![b.f],
            b_sign_f,
        );

        let a_sign = DualRailPair {
            t: a_sign_t,
            f: a_sign_f,
        };
        let b_sign = DualRailPair {
            t: b_sign_t,
            f: b_sign_f,
        };

        // Case 1: a_sign=1 and b_sign=0 (a negative, b positive) -> a < b is TRUE
        // NCL AND: a_sign_t AND b_sign_f
        let neg_pos_t = self.alloc_signal(format!("slt_negpos_t_{}", id), 1);
        let neg_pos_f = self.alloc_signal(format!("slt_negpos_f_{}", id), 1);
        self.alloc_node(
            LirOp::Th22 { width: 1 },
            vec![a_sign.t, b_sign.f],
            neg_pos_t,
        );
        self.alloc_node(
            LirOp::Th12 { width: 1 },
            vec![a_sign.f, b_sign.t],
            neg_pos_f,
        );

        // Case 2: a_sign=0 and b_sign=1 (a positive, b negative) -> a < b is FALSE
        // This contributes to the false rail

        // Case 3: Signs equal (same_sign) - use unsigned comparison
        // same_sign = (a_sign XNOR b_sign) = (a_sign_t AND b_sign_t) OR (a_sign_f AND b_sign_f)
        // Actually, for NCL we need:
        // same_sign_t = TH12(TH22(a_sign_t, b_sign_t), TH22(a_sign_f, b_sign_f))
        // same_sign_f = TH12(TH22(a_sign_t, b_sign_f), TH22(a_sign_f, b_sign_t))
        let both_true = self.alloc_signal(format!("slt_bothtrue_{}", id), 1);
        let both_false = self.alloc_signal(format!("slt_bothfalse_{}", id), 1);
        let same_sign_t = self.alloc_signal(format!("slt_same_t_{}", id), 1);
        let same_sign_f = self.alloc_signal(format!("slt_same_f_{}", id), 1);

        self.alloc_node(
            LirOp::Th22 { width: 1 },
            vec![a_sign.t, b_sign.t],
            both_true,
        );
        self.alloc_node(
            LirOp::Th22 { width: 1 },
            vec![a_sign.f, b_sign.f],
            both_false,
        );
        self.alloc_node(
            LirOp::Th12 { width: 1 },
            vec![both_true, both_false],
            same_sign_t,
        );

        let diff_ab = self.alloc_signal(format!("slt_diffab_{}", id), 1);
        let diff_ba = self.alloc_signal(format!("slt_diffba_{}", id), 1);
        self.alloc_node(LirOp::Th22 { width: 1 }, vec![a_sign.t, b_sign.f], diff_ab);
        self.alloc_node(LirOp::Th22 { width: 1 }, vec![a_sign.f, b_sign.t], diff_ba);
        self.alloc_node(
            LirOp::Th12 { width: 1 },
            vec![diff_ab, diff_ba],
            same_sign_f,
        );

        let same_sign = DualRailPair {
            t: same_sign_t,
            f: same_sign_f,
        };

        // Unsigned comparison result
        let unsigned_lt_t = self.alloc_signal(format!("slt_ult_t_{}", id), 1);
        let unsigned_lt_f = self.alloc_signal(format!("slt_ult_f_{}", id), 1);
        let unsigned_lt = DualRailPair {
            t: unsigned_lt_t,
            f: unsigned_lt_f,
        };
        self.expand_lt(a, b, unsigned_lt, width);

        // (same_sign AND unsigned_lt)
        let same_and_lt_t = self.alloc_signal(format!("slt_same_and_lt_t_{}", id), 1);
        let same_and_lt_f = self.alloc_signal(format!("slt_same_and_lt_f_{}", id), 1);
        self.alloc_node(
            LirOp::Th22 { width: 1 },
            vec![same_sign.t, unsigned_lt.t],
            same_and_lt_t,
        );
        self.alloc_node(
            LirOp::Th12 { width: 1 },
            vec![same_sign.f, unsigned_lt.f],
            same_and_lt_f,
        );

        // Final result: neg_pos OR (same_sign AND unsigned_lt)
        // true rail: TH12(neg_pos_t, same_and_lt_t)
        // false rail: TH22(neg_pos_f, same_and_lt_f)
        self.alloc_node(
            LirOp::Th12 { width: 1 },
            vec![neg_pos_t, same_and_lt_t],
            dest.t,
        );
        self.alloc_node(
            LirOp::Th22 { width: 1 },
            vec![neg_pos_f, same_and_lt_f],
            dest.f,
        );
    }

    /// Expand an NCL equality comparator using proper dual-rail encoding
    /// For multi-bit equality: all bits must be equal for overall equality
    /// 1. Per-bit equality using TH22/TH12
    /// 2. AND-reduce eq_t bits (all must be equal)
    /// 3. OR-reduce eq_f bits (any difference means not equal)
    fn expand_eq(&mut self, a: DualRailPair, b: DualRailPair, dest: DualRailPair, width: u32) {
        if width == 1 {
            // Single-bit equality - simpler case
            // eq_t = TH12(TH22(a_t, b_t), TH22(a_f, b_f)) - both same
            // eq_f = TH12(TH22(a_t, b_f), TH22(a_f, b_t)) - different
            let both_true = self.alloc_signal(format!("eq_both_true_{}", self.next_signal_id), 1);
            let both_false = self.alloc_signal(format!("eq_both_false_{}", self.next_signal_id), 1);
            self.alloc_node(LirOp::Th22 { width: 1 }, vec![a.t, b.t], both_true);
            self.alloc_node(LirOp::Th22 { width: 1 }, vec![a.f, b.f], both_false);
            self.alloc_node(
                LirOp::Th12 { width: 1 },
                vec![both_true, both_false],
                dest.t,
            );

            let diff_tf = self.alloc_signal(format!("eq_diff_tf_{}", self.next_signal_id), 1);
            let diff_ft = self.alloc_signal(format!("eq_diff_ft_{}", self.next_signal_id), 1);
            self.alloc_node(LirOp::Th22 { width: 1 }, vec![a.t, b.f], diff_tf);
            self.alloc_node(LirOp::Th22 { width: 1 }, vec![a.f, b.t], diff_ft);
            self.alloc_node(LirOp::Th12 { width: 1 }, vec![diff_tf, diff_ft], dest.f);
        } else {
            // Multi-bit equality - compute per-bit then reduce
            // Per-bit equality signals (width bits each)
            let per_bit_eq_t =
                self.alloc_signal(format!("eq_perbit_t_{}", self.next_signal_id), width);
            let per_bit_eq_f =
                self.alloc_signal(format!("eq_perbit_f_{}", self.next_signal_id), width);

            // Intermediate signals for per-bit equality
            let both_true =
                self.alloc_signal(format!("eq_both_true_{}", self.next_signal_id), width);
            let both_false =
                self.alloc_signal(format!("eq_both_false_{}", self.next_signal_id), width);
            let diff_tf = self.alloc_signal(format!("eq_diff_tf_{}", self.next_signal_id), width);
            let diff_ft = self.alloc_signal(format!("eq_diff_ft_{}", self.next_signal_id), width);

            // Per-bit: eq_t[i] = TH12(TH22(a_t[i], b_t[i]), TH22(a_f[i], b_f[i]))
            self.alloc_node(LirOp::Th22 { width }, vec![a.t, b.t], both_true);
            self.alloc_node(LirOp::Th22 { width }, vec![a.f, b.f], both_false);
            self.alloc_node(
                LirOp::Th12 { width },
                vec![both_true, both_false],
                per_bit_eq_t,
            );

            // Per-bit: eq_f[i] = TH12(TH22(a_t[i], b_f[i]), TH22(a_f[i], b_t[i]))
            self.alloc_node(LirOp::Th22 { width }, vec![a.t, b.f], diff_tf);
            self.alloc_node(LirOp::Th22 { width }, vec![a.f, b.t], diff_ft);
            self.alloc_node(LirOp::Th12 { width }, vec![diff_tf, diff_ft], per_bit_eq_f);

            // Reduce using NCL threshold gates for proper hysteresis:
            // - AND reduction uses TH22 chain (C-element chain)
            // - OR reduction uses TH12 chain
            // Note: dest is 1-bit dual-rail output
            self.reduce_with_th22_chain(per_bit_eq_t, dest.t, width);
            self.reduce_with_th12_chain(per_bit_eq_f, dest.f, width);
        }
    }

    /// Reduce a multi-bit signal to 1-bit using TH22 chain (NCL AND reduction)
    fn reduce_with_th22_chain(&mut self, signal: LirSignalId, output: LirSignalId, width: u32) {
        if width == 1 {
            // Just buffer
            self.alloc_node(LirOp::Buf { width: 1 }, vec![signal], output);
        } else if width == 2 {
            // Extract bits and TH22 them
            let bit0 = self.alloc_signal(format!("red_and_b0_{}", self.next_signal_id), 1);
            let bit1 = self.alloc_signal(format!("red_and_b1_{}", self.next_signal_id), 1);
            self.alloc_node(
                LirOp::RangeSelect {
                    width,
                    high: 0,
                    low: 0,
                },
                vec![signal],
                bit0,
            );
            self.alloc_node(
                LirOp::RangeSelect {
                    width,
                    high: 1,
                    low: 1,
                },
                vec![signal],
                bit1,
            );
            self.alloc_node(LirOp::Th22 { width: 1 }, vec![bit0, bit1], output);
        } else {
            // Chain: reduce pairs with TH22, then recursively reduce the result
            let half = width / 2;
            let remaining = width - half;

            // Extract and reduce first half
            let first_half =
                self.alloc_signal(format!("red_and_half0_{}", self.next_signal_id), half);
            self.alloc_node(
                LirOp::RangeSelect {
                    width,
                    high: (half - 1),
                    low: 0,
                },
                vec![signal],
                first_half,
            );
            let first_reduced =
                self.alloc_signal(format!("red_and_h0r_{}", self.next_signal_id), 1);
            self.reduce_with_th22_chain(first_half, first_reduced, half);

            // Extract and reduce second half
            let second_half =
                self.alloc_signal(format!("red_and_half1_{}", self.next_signal_id), remaining);
            self.alloc_node(
                LirOp::RangeSelect {
                    width,
                    high: (width - 1),
                    low: half,
                },
                vec![signal],
                second_half,
            );
            let second_reduced =
                self.alloc_signal(format!("red_and_h1r_{}", self.next_signal_id), 1);
            self.reduce_with_th22_chain(second_half, second_reduced, remaining);

            // TH22 the two halves
            self.alloc_node(
                LirOp::Th22 { width: 1 },
                vec![first_reduced, second_reduced],
                output,
            );
        }
    }

    /// Reduce a multi-bit signal to 1-bit using TH12 chain (NCL OR reduction)
    fn reduce_with_th12_chain(&mut self, signal: LirSignalId, output: LirSignalId, width: u32) {
        if width == 1 {
            // Just buffer
            self.alloc_node(LirOp::Buf { width: 1 }, vec![signal], output);
        } else if width == 2 {
            // Extract bits and TH12 them
            let bit0 = self.alloc_signal(format!("red_or_b0_{}", self.next_signal_id), 1);
            let bit1 = self.alloc_signal(format!("red_or_b1_{}", self.next_signal_id), 1);
            self.alloc_node(
                LirOp::RangeSelect {
                    width,
                    high: 0,
                    low: 0,
                },
                vec![signal],
                bit0,
            );
            self.alloc_node(
                LirOp::RangeSelect {
                    width,
                    high: 1,
                    low: 1,
                },
                vec![signal],
                bit1,
            );
            self.alloc_node(LirOp::Th12 { width: 1 }, vec![bit0, bit1], output);
        } else {
            // Chain: reduce pairs with TH12, then recursively reduce the result
            let half = width / 2;
            let remaining = width - half;

            // Extract and reduce first half
            let first_half =
                self.alloc_signal(format!("red_or_half0_{}", self.next_signal_id), half);
            self.alloc_node(
                LirOp::RangeSelect {
                    width,
                    high: (half - 1),
                    low: 0,
                },
                vec![signal],
                first_half,
            );
            let first_reduced = self.alloc_signal(format!("red_or_h0r_{}", self.next_signal_id), 1);
            self.reduce_with_th12_chain(first_half, first_reduced, half);

            // Extract and reduce second half
            let second_half =
                self.alloc_signal(format!("red_or_half1_{}", self.next_signal_id), remaining);
            self.alloc_node(
                LirOp::RangeSelect {
                    width,
                    high: (width - 1),
                    low: half,
                },
                vec![signal],
                second_half,
            );
            let second_reduced =
                self.alloc_signal(format!("red_or_h1r_{}", self.next_signal_id), 1);
            self.reduce_with_th12_chain(second_half, second_reduced, remaining);

            // TH12 the two halves
            self.alloc_node(
                LirOp::Th12 { width: 1 },
                vec![first_reduced, second_reduced],
                output,
            );
        }
    }

    /// Expand a single-rail ReduceOr to NCL dual-rail
    /// RedOr(a): checks if ANY bit of a is true
    /// - True rail: TH12 chain of all bit t rails (result true if any bit true)
    /// - False rail: TH22 chain of all bit f rails (result false only if ALL bits false)
    fn expand_reduce_or(&mut self, a: DualRailPair, dest: DualRailPair, width: u32) {
        if width == 1 {
            // Single bit: just buffer - OR of 1 bit is that bit
            self.alloc_node(LirOp::Buf { width: 1 }, vec![a.t], dest.t);
            self.alloc_node(LirOp::Buf { width: 1 }, vec![a.f], dest.f);
        } else {
            // Multi-bit: extract all bits and reduce
            // True rail: OR all t rails with TH12 chain
            // False rail: AND all f rails with TH22 chain
            self.reduce_with_th12_chain(a.t, dest.t, width);
            self.reduce_with_th22_chain(a.f, dest.f, width);
        }
    }

    /// Expand a single-rail ReduceAnd to NCL dual-rail
    /// RedAnd(a): checks if ALL bits of a are true
    /// - True rail: TH22 chain of all bit t rails (result true only if ALL bits true)
    /// - False rail: TH12 chain of all bit f rails (result false if any bit false)
    fn expand_reduce_and(&mut self, a: DualRailPair, dest: DualRailPair, width: u32) {
        if width == 1 {
            // Single bit: just buffer - AND of 1 bit is that bit
            self.alloc_node(LirOp::Buf { width: 1 }, vec![a.t], dest.t);
            self.alloc_node(LirOp::Buf { width: 1 }, vec![a.f], dest.f);
        } else {
            // Multi-bit: extract all bits and reduce
            // True rail: AND all t rails with TH22 chain
            // False rail: OR all f rails with TH12 chain
            self.reduce_with_th22_chain(a.t, dest.t, width);
            self.reduce_with_th12_chain(a.f, dest.f, width);
        }
    }

    /// Expand a single-rail ReduceXor (parity) to NCL dual-rail
    /// RedXor(a): XOR of all bits (parity)
    /// Uses XOR reduction tree: XOR pairs, then XOR the results, etc.
    fn expand_reduce_xor(&mut self, a: DualRailPair, dest: DualRailPair, width: u32) {
        if width == 1 {
            // Single bit: just buffer - XOR of 1 bit is that bit
            self.alloc_node(LirOp::Buf { width: 1 }, vec![a.t], dest.t);
            self.alloc_node(LirOp::Buf { width: 1 }, vec![a.f], dest.f);
        } else {
            // Build XOR reduction tree
            self.reduce_xor_tree(a, dest, width);
        }
    }

    /// Build a XOR reduction tree for parity calculation
    fn reduce_xor_tree(&mut self, a: DualRailPair, dest: DualRailPair, width: u32) {
        if width == 1 {
            self.alloc_node(LirOp::Buf { width: 1 }, vec![a.t], dest.t);
            self.alloc_node(LirOp::Buf { width: 1 }, vec![a.f], dest.f);
        } else if width == 2 {
            // XOR two bits: extract bits 0 and 1, then XOR them
            let bit0_t = self.alloc_signal(format!("red_xor_b0t_{}", self.next_signal_id), 1);
            let bit0_f = self.alloc_signal(format!("red_xor_b0f_{}", self.next_signal_id), 1);
            let bit1_t = self.alloc_signal(format!("red_xor_b1t_{}", self.next_signal_id), 1);
            let bit1_f = self.alloc_signal(format!("red_xor_b1f_{}", self.next_signal_id), 1);

            self.alloc_node(
                LirOp::RangeSelect {
                    width,
                    high: 0,
                    low: 0,
                },
                vec![a.t],
                bit0_t,
            );
            self.alloc_node(
                LirOp::RangeSelect {
                    width,
                    high: 0,
                    low: 0,
                },
                vec![a.f],
                bit0_f,
            );
            self.alloc_node(
                LirOp::RangeSelect {
                    width,
                    high: 1,
                    low: 1,
                },
                vec![a.t],
                bit1_t,
            );
            self.alloc_node(
                LirOp::RangeSelect {
                    width,
                    high: 1,
                    low: 1,
                },
                vec![a.f],
                bit1_f,
            );

            let bit0 = DualRailPair {
                t: bit0_t,
                f: bit0_f,
            };
            let bit1 = DualRailPair {
                t: bit1_t,
                f: bit1_f,
            };
            self.expand_xor(bit0, bit1, dest, 1);
        } else {
            // Divide and conquer: split in half, reduce each half, XOR results
            let half = width / 2;
            let remaining = width - half;

            // Extract first half
            let first_half_t =
                self.alloc_signal(format!("red_xor_h0t_{}", self.next_signal_id), half);
            let first_half_f =
                self.alloc_signal(format!("red_xor_h0f_{}", self.next_signal_id), half);
            self.alloc_node(
                LirOp::RangeSelect {
                    width,
                    high: half - 1,
                    low: 0,
                },
                vec![a.t],
                first_half_t,
            );
            self.alloc_node(
                LirOp::RangeSelect {
                    width,
                    high: half - 1,
                    low: 0,
                },
                vec![a.f],
                first_half_f,
            );

            // Extract second half
            let second_half_t =
                self.alloc_signal(format!("red_xor_h1t_{}", self.next_signal_id), remaining);
            let second_half_f =
                self.alloc_signal(format!("red_xor_h1f_{}", self.next_signal_id), remaining);
            self.alloc_node(
                LirOp::RangeSelect {
                    width,
                    high: width - 1,
                    low: half,
                },
                vec![a.t],
                second_half_t,
            );
            self.alloc_node(
                LirOp::RangeSelect {
                    width,
                    high: width - 1,
                    low: half,
                },
                vec![a.f],
                second_half_f,
            );

            // Reduce each half
            let first_reduced_t =
                self.alloc_signal(format!("red_xor_h0rt_{}", self.next_signal_id), 1);
            let first_reduced_f =
                self.alloc_signal(format!("red_xor_h0rf_{}", self.next_signal_id), 1);
            let first_half = DualRailPair {
                t: first_half_t,
                f: first_half_f,
            };
            let first_reduced = DualRailPair {
                t: first_reduced_t,
                f: first_reduced_f,
            };
            self.reduce_xor_tree(first_half, first_reduced, half);

            let second_reduced_t =
                self.alloc_signal(format!("red_xor_h1rt_{}", self.next_signal_id), 1);
            let second_reduced_f =
                self.alloc_signal(format!("red_xor_h1rf_{}", self.next_signal_id), 1);
            let second_half = DualRailPair {
                t: second_half_t,
                f: second_half_f,
            };
            let second_reduced = DualRailPair {
                t: second_reduced_t,
                f: second_reduced_f,
            };
            self.reduce_xor_tree(second_half, second_reduced, remaining);

            // XOR the two reduced values
            self.expand_xor(first_reduced, second_reduced, dest, 1);
        }
    }

    /// Expand an NCL 2:1 multiplexer using threshold gates
    /// MUX(sel, a, b) = (sel AND b) OR (NOT(sel) AND a)
    /// In NCL dual-rail:
    ///   y_t = TH12(TH22(sel_t, b_t), TH22(sel_f, a_t))
    ///   y_f = TH12(TH22(sel_t, b_f), TH22(sel_f, a_f))
    ///
    /// Note: sel may be 1-bit while data (a, b) may be multi-bit.
    /// When sel is 1-bit and data is wider, we process bit-by-bit.
    fn expand_mux2(
        &mut self,
        sel: DualRailPair,
        a: DualRailPair,
        b: DualRailPair,
        dest: DualRailPair,
        width: u32,
    ) {
        // Get the width of the select signal
        let sel_width = self.lir.signals[sel.t.0 as usize].width;

        // If select is 1-bit and data is multi-bit, use bit-by-bit MUX with 1-bit select
        if sel_width == 1 && width > 1 {
            // Create intermediate signals for gathering per-bit results
            let mut t_bits = Vec::with_capacity(width as usize);
            let mut f_bits = Vec::with_capacity(width as usize);

            for i in 0..width {
                // Extract bit i from a and b
                let a_t_bit =
                    self.alloc_signal(format!("mux_a_t_bit_{}_{}", self.next_signal_id, i), 1);
                let a_f_bit =
                    self.alloc_signal(format!("mux_a_f_bit_{}_{}", self.next_signal_id, i), 1);
                let b_t_bit =
                    self.alloc_signal(format!("mux_b_t_bit_{}_{}", self.next_signal_id, i), 1);
                let b_f_bit =
                    self.alloc_signal(format!("mux_b_f_bit_{}_{}", self.next_signal_id, i), 1);

                self.alloc_node(
                    LirOp::RangeSelect {
                        width,
                        high: i,
                        low: i,
                    },
                    vec![a.t],
                    a_t_bit,
                );
                self.alloc_node(
                    LirOp::RangeSelect {
                        width,
                        high: i,
                        low: i,
                    },
                    vec![a.f],
                    a_f_bit,
                );
                self.alloc_node(
                    LirOp::RangeSelect {
                        width,
                        high: i,
                        low: i,
                    },
                    vec![b.t],
                    b_t_bit,
                );
                self.alloc_node(
                    LirOp::RangeSelect {
                        width,
                        high: i,
                        low: i,
                    },
                    vec![b.f],
                    b_f_bit,
                );

                // Create 1-bit MUX for this bit
                let bit_t =
                    self.alloc_signal(format!("mux_bit_t_{}_{}", self.next_signal_id, i), 1);
                let bit_f =
                    self.alloc_signal(format!("mux_bit_f_{}_{}", self.next_signal_id, i), 1);

                // Intermediate signals for 1-bit MUX
                let sel_b_t =
                    self.alloc_signal(format!("mux1_sel_b_t_{}_{}", self.next_signal_id, i), 1);
                let nsel_a_t =
                    self.alloc_signal(format!("mux1_nsel_a_t_{}_{}", self.next_signal_id, i), 1);
                let sel_b_f =
                    self.alloc_signal(format!("mux1_sel_b_f_{}_{}", self.next_signal_id, i), 1);
                let nsel_a_f =
                    self.alloc_signal(format!("mux1_nsel_a_f_{}_{}", self.next_signal_id, i), 1);

                // TH22(sel_t, b_t[i]) for true rail
                self.alloc_node(LirOp::Th22 { width: 1 }, vec![sel.t, b_t_bit], sel_b_t);
                self.alloc_node(LirOp::Th22 { width: 1 }, vec![sel.f, a_t_bit], nsel_a_t);
                self.alloc_node(LirOp::Th12 { width: 1 }, vec![sel_b_t, nsel_a_t], bit_t);

                // TH22(sel_t, b_f[i]) for false rail
                self.alloc_node(LirOp::Th22 { width: 1 }, vec![sel.t, b_f_bit], sel_b_f);
                self.alloc_node(LirOp::Th22 { width: 1 }, vec![sel.f, a_f_bit], nsel_a_f);
                self.alloc_node(LirOp::Th12 { width: 1 }, vec![sel_b_f, nsel_a_f], bit_f);

                t_bits.push(bit_t);
                f_bits.push(bit_f);
            }

            // Concatenate all bits back together
            // Note: Concat expects inputs in MSB-first order (last input becomes LSB)
            // So we reverse the bit vectors to get correct bit ordering
            let widths: Vec<u32> = vec![1; width as usize];
            let t_bits_rev: Vec<_> = t_bits.into_iter().rev().collect();
            let f_bits_rev: Vec<_> = f_bits.into_iter().rev().collect();
            self.alloc_node(
                LirOp::Concat {
                    widths: widths.clone(),
                },
                t_bits_rev,
                dest.t,
            );
            self.alloc_node(LirOp::Concat { widths }, f_bits_rev, dest.f);
        } else {
            // Same-width case: use direct TH22/TH12 on full width
            // Intermediate signals for true rail
            let sel_b_t = self.alloc_signal(format!("mux_sel_b_t_{}", self.next_signal_id), width);
            let nsel_a_t =
                self.alloc_signal(format!("mux_nsel_a_t_{}", self.next_signal_id), width);

            // TH22(sel_t, b_t) - select high AND b true
            self.alloc_node(LirOp::Th22 { width }, vec![sel.t, b.t], sel_b_t);
            // TH22(sel_f, a_t) - select low AND a true (sel_f is NOT sel in dual-rail)
            self.alloc_node(LirOp::Th22 { width }, vec![sel.f, a.t], nsel_a_t);
            // True rail: TH12(sel_b_t, nsel_a_t) - OR with hysteresis
            self.alloc_node(LirOp::Th12 { width }, vec![sel_b_t, nsel_a_t], dest.t);

            // Intermediate signals for false rail
            let sel_b_f = self.alloc_signal(format!("mux_sel_b_f_{}", self.next_signal_id), width);
            let nsel_a_f =
                self.alloc_signal(format!("mux_nsel_a_f_{}", self.next_signal_id), width);

            // TH22(sel_t, b_f) - select high AND b false
            self.alloc_node(LirOp::Th22 { width }, vec![sel.t, b.f], sel_b_f);
            // TH22(sel_f, a_f) - select low AND a false
            self.alloc_node(LirOp::Th22 { width }, vec![sel.f, a.f], nsel_a_f);
            // False rail: TH12(sel_b_f, nsel_a_f) - OR with hysteresis
            self.alloc_node(LirOp::Th12 { width }, vec![sel_b_f, nsel_a_f], dest.f);
        }
    }

    /// Expand a register to NCL register (NULL/DATA latch)
    /// Simplified approach: use regular register, both rails get same input treated as t/f
    fn expand_reg(&mut self, d: DualRailPair, dest: DualRailPair, width: u32) {
        // Simplified approach: register both rails separately
        // This is an approximation - proper NCL register needs special handling
        self.alloc_node(
            LirOp::Reg {
                width,
                has_enable: false,
                has_reset: false,
                async_reset: false,
                reset_value: None,
            },
            vec![d.t],
            dest.t,
        );
        self.alloc_node(
            LirOp::Reg {
                width,
                has_enable: false,
                has_reset: false,
                async_reset: false,
                reset_value: None,
            },
            vec![d.f],
            dest.f,
        );
    }

    /// Expand a constant to NCL dual-rail encoding
    /// For constant value v with width w:
    /// - t rail has bits set where v has 1s (DATA_TRUE)
    /// - f rail has bits set where v has 0s (DATA_FALSE)
    fn expand_constant(&mut self, value: u64, dest: DualRailPair, width: u32) {
        // Compute the mask for the width
        let mask = if width >= 64 {
            u64::MAX
        } else {
            (1u64 << width) - 1
        };

        // t rail: bits that are 1 in the constant
        self.alloc_node(LirOp::Constant { width, value }, vec![], dest.t);

        // f rail: bits that are 0 in the constant (inverted)
        let f_value = (!value) & mask;
        self.alloc_node(
            LirOp::Constant {
                width,
                value: f_value,
            },
            vec![],
            dest.f,
        );
    }

    /// BUG #184 FIX: Expand ZeroExtend to NCL dual-rail encoding
    /// Lower bits are copied from input, upper bits are padded with NCL DATA_FALSE (t=0, f=1)
    fn expand_zero_extend(&mut self, input: DualRailPair, dest: DualRailPair, from: u32, to: u32) {
        // Lower `from` bits: use RangeSelect to extract and buffer
        if from > 0 {
            // Extract lower bits from true rail
            let low_t = self.alloc_signal(format!("zext_low_t_{}", self.next_signal_id), from);
            self.alloc_node(
                LirOp::RangeSelect {
                    width: from,
                    high: from - 1,
                    low: 0,
                },
                vec![input.t],
                low_t,
            );

            // Extract lower bits from false rail
            let low_f = self.alloc_signal(format!("zext_low_f_{}", self.next_signal_id), from);
            self.alloc_node(
                LirOp::RangeSelect {
                    width: from,
                    high: from - 1,
                    low: 0,
                },
                vec![input.f],
                low_f,
            );

            // Upper bits: NCL DATA_FALSE (t=0, f=1)
            let upper_width = to - from;
            let upper_t =
                self.alloc_signal(format!("zext_upper_t_{}", self.next_signal_id), upper_width);
            let upper_f =
                self.alloc_signal(format!("zext_upper_f_{}", self.next_signal_id), upper_width);
            self.alloc_node(
                LirOp::Constant {
                    width: upper_width,
                    value: 0,
                },
                vec![],
                upper_t,
            );
            // For NCL DATA_FALSE, f rail should be all 1s
            let upper_f_mask = if upper_width >= 64 {
                u64::MAX
            } else {
                (1u64 << upper_width) - 1
            };
            self.alloc_node(
                LirOp::Constant {
                    width: upper_width,
                    value: upper_f_mask,
                },
                vec![],
                upper_f,
            );

            // Concatenate: [upper, lower] for both rails
            let widths = vec![upper_width, from];
            self.alloc_node(
                LirOp::Concat {
                    widths: widths.clone(),
                },
                vec![upper_t, low_t],
                dest.t,
            );
            self.alloc_node(LirOp::Concat { widths }, vec![upper_f, low_f], dest.f);
        } else {
            // from == 0: All bits are zero-padded (just a constant 0)
            self.alloc_node(
                LirOp::Constant {
                    width: to,
                    value: 0,
                },
                vec![],
                dest.t,
            );
            let f_mask = if to >= 64 { u64::MAX } else { (1u64 << to) - 1 };
            self.alloc_node(
                LirOp::Constant {
                    width: to,
                    value: f_mask,
                },
                vec![],
                dest.f,
            );
        }
    }

    /// BUG #184 FIX: Expand SignExtend to NCL dual-rail encoding
    /// Lower bits are copied from input, upper bits replicate the sign bit
    fn expand_sign_extend(&mut self, input: DualRailPair, dest: DualRailPair, from: u32, to: u32) {
        if from > 0 {
            // Extract lower bits from both rails
            let low_t = self.alloc_signal(format!("sext_low_t_{}", self.next_signal_id), from);
            self.alloc_node(
                LirOp::RangeSelect {
                    width: from,
                    high: from - 1,
                    low: 0,
                },
                vec![input.t],
                low_t,
            );

            let low_f = self.alloc_signal(format!("sext_low_f_{}", self.next_signal_id), from);
            self.alloc_node(
                LirOp::RangeSelect {
                    width: from,
                    high: from - 1,
                    low: 0,
                },
                vec![input.f],
                low_f,
            );

            // Extract sign bit (highest bit of input)
            let sign_bit_t = self.alloc_signal(format!("sext_sign_t_{}", self.next_signal_id), 1);
            self.alloc_node(
                LirOp::RangeSelect {
                    width: from,
                    high: from - 1,
                    low: from - 1,
                },
                vec![input.t],
                sign_bit_t,
            );

            let sign_bit_f = self.alloc_signal(format!("sext_sign_f_{}", self.next_signal_id), 1);
            self.alloc_node(
                LirOp::RangeSelect {
                    width: from,
                    high: from - 1,
                    low: from - 1,
                },
                vec![input.f],
                sign_bit_f,
            );

            // Replicate sign bit for upper bits
            let upper_width = to - from;
            let mut upper_t_bits = Vec::new();
            let mut upper_f_bits = Vec::new();

            for _ in 0..upper_width {
                upper_t_bits.push(sign_bit_t);
                upper_f_bits.push(sign_bit_f);
            }

            // If upper_width > 1, we need to concat the replicated sign bits
            if upper_width > 0 {
                let upper_t =
                    self.alloc_signal(format!("sext_upper_t_{}", self.next_signal_id), upper_width);
                let upper_f =
                    self.alloc_signal(format!("sext_upper_f_{}", self.next_signal_id), upper_width);

                let widths: Vec<u32> = vec![1; upper_width as usize];
                self.alloc_node(
                    LirOp::Concat {
                        widths: widths.clone(),
                    },
                    upper_t_bits,
                    upper_t,
                );
                self.alloc_node(LirOp::Concat { widths }, upper_f_bits, upper_f);

                // Concatenate: [upper, lower] for both rails
                let final_widths = vec![upper_width, from];
                self.alloc_node(
                    LirOp::Concat {
                        widths: final_widths.clone(),
                    },
                    vec![upper_t, low_t],
                    dest.t,
                );
                self.alloc_node(
                    LirOp::Concat {
                        widths: final_widths,
                    },
                    vec![upper_f, low_f],
                    dest.f,
                );
            } else {
                // No extension needed, just copy
                self.alloc_node(LirOp::Buf { width: from }, vec![low_t], dest.t);
                self.alloc_node(LirOp::Buf { width: from }, vec![low_f], dest.f);
            }
        } else {
            // from == 0: All bits are zero (undefined behavior, just output zeros)
            self.alloc_node(
                LirOp::Constant {
                    width: to,
                    value: 0,
                },
                vec![],
                dest.t,
            );
            let f_mask = if to >= 64 { u64::MAX } else { (1u64 << to) - 1 };
            self.alloc_node(
                LirOp::Constant {
                    width: to,
                    value: f_mask,
                },
                vec![],
                dest.f,
            );
        }
    }

    /// Expand a left shift to NCL using THmn-based barrel shifter
    /// Each stage uses NCL mux chains with proper dual-rail encoding
    fn expand_shl(&mut self, a: DualRailPair, shamt: DualRailPair, dest: DualRailPair, width: u32) {
        // Calculate number of shift stages (log2 of width)
        let shift_bits = if width <= 1 {
            1
        } else {
            (32 - (width - 1).leading_zeros()) as usize
        };

        // Create constant 0 dual-rail pair for filling in shifted bits
        // In NCL, 0 = (t=0, f=1), so we use a constant signal
        let const_0_t = self.alloc_signal(format!("shl_const0_t_{}", self.next_signal_id), 1);
        let const_0_f = self.alloc_signal(format!("shl_const0_f_{}", self.next_signal_id), 1);
        self.alloc_node(LirOp::Constant { width: 1, value: 0 }, vec![], const_0_t);
        self.alloc_node(LirOp::Constant { width: 1, value: 1 }, vec![], const_0_f);
        let zero_pair = DualRailPair {
            t: const_0_t,
            f: const_0_f,
        };

        // Start with input bits
        let mut current: Vec<DualRailPair> = (0..width)
            .map(|i| {
                let bit_t = self.alloc_signal(format!("shl_in_t_{}_{}", self.next_signal_id, i), 1);
                let bit_f = self.alloc_signal(format!("shl_in_f_{}_{}", self.next_signal_id, i), 1);
                // Extract bit i from a.t and a.f
                self.alloc_node(
                    LirOp::RangeSelect {
                        width,
                        high: i,
                        low: i,
                    },
                    vec![a.t],
                    bit_t,
                );
                self.alloc_node(
                    LirOp::RangeSelect {
                        width,
                        high: i,
                        low: i,
                    },
                    vec![a.f],
                    bit_f,
                );
                DualRailPair { t: bit_t, f: bit_f }
            })
            .collect();

        // Build barrel shifter with cascaded NCL mux stages
        for stage in 0..shift_bits {
            let shift_amount = 1usize << stage;

            // Extract shift amount bit for this stage
            let sel_t =
                self.alloc_signal(format!("shl_sel_t_{}_{}", self.next_signal_id, stage), 1);
            let sel_f =
                self.alloc_signal(format!("shl_sel_f_{}_{}", self.next_signal_id, stage), 1);

            // Get the shift amount bit (or use 0 if beyond width)
            let shamt_width = self.lir.signals[shamt.t.0 as usize].width;
            if (stage as u32) < shamt_width {
                self.alloc_node(
                    LirOp::RangeSelect {
                        width: shamt_width,
                        high: stage as u32,
                        low: stage as u32,
                    },
                    vec![shamt.t],
                    sel_t,
                );
                self.alloc_node(
                    LirOp::RangeSelect {
                        width: shamt_width,
                        high: stage as u32,
                        low: stage as u32,
                    },
                    vec![shamt.f],
                    sel_f,
                );
            } else {
                // Beyond shift amount width, shift bit is 0
                self.alloc_node(LirOp::Constant { width: 1, value: 0 }, vec![], sel_t);
                self.alloc_node(LirOp::Constant { width: 1, value: 1 }, vec![], sel_f);
            }
            let sel_pair = DualRailPair { t: sel_t, f: sel_f };

            let mut next_stage: Vec<DualRailPair> = Vec::with_capacity(width as usize);

            for bit in 0..width as usize {
                // Calculate source bit for shifted value
                // Left shift: when sel=1, bit[i] gets bit[i-shift_amount] (or 0)
                let unshifted = current[bit];
                let shifted = if bit >= shift_amount {
                    current[bit - shift_amount]
                } else {
                    zero_pair
                };

                // Create output for this bit at this stage
                let out_t = self.alloc_signal(
                    format!("shl_s{}_b{}_t_{}", stage, bit, self.next_signal_id),
                    1,
                );
                let out_f = self.alloc_signal(
                    format!("shl_s{}_b{}_f_{}", stage, bit, self.next_signal_id),
                    1,
                );
                let out_pair = DualRailPair { t: out_t, f: out_f };

                // NCL MUX: sel=0 -> unshifted, sel=1 -> shifted
                self.expand_mux2_1bit(sel_pair, unshifted, shifted, out_pair);

                next_stage.push(out_pair);
            }

            current = next_stage;
        }

        // Concatenate final bits back to output
        let t_bits: Vec<LirSignalId> = current.iter().rev().map(|p| p.t).collect();
        let f_bits: Vec<LirSignalId> = current.iter().rev().map(|p| p.f).collect();
        let widths: Vec<u32> = vec![1; width as usize];
        self.alloc_node(
            LirOp::Concat {
                widths: widths.clone(),
            },
            t_bits,
            dest.t,
        );
        self.alloc_node(LirOp::Concat { widths }, f_bits, dest.f);
    }

    /// Expand a right shift to NCL using THmn-based barrel shifter
    fn expand_shr(&mut self, a: DualRailPair, shamt: DualRailPair, dest: DualRailPair, width: u32) {
        // Calculate number of shift stages (log2 of width)
        let shift_bits = if width <= 1 {
            1
        } else {
            (32 - (width - 1).leading_zeros()) as usize
        };

        // Create constant 0 dual-rail pair for filling in shifted bits
        let const_0_t = self.alloc_signal(format!("shr_const0_t_{}", self.next_signal_id), 1);
        let const_0_f = self.alloc_signal(format!("shr_const0_f_{}", self.next_signal_id), 1);
        self.alloc_node(LirOp::Constant { width: 1, value: 0 }, vec![], const_0_t);
        self.alloc_node(LirOp::Constant { width: 1, value: 1 }, vec![], const_0_f);
        let zero_pair = DualRailPair {
            t: const_0_t,
            f: const_0_f,
        };

        // Start with input bits
        let mut current: Vec<DualRailPair> = (0..width)
            .map(|i| {
                let bit_t = self.alloc_signal(format!("shr_in_t_{}_{}", self.next_signal_id, i), 1);
                let bit_f = self.alloc_signal(format!("shr_in_f_{}_{}", self.next_signal_id, i), 1);
                self.alloc_node(
                    LirOp::RangeSelect {
                        width,
                        high: i,
                        low: i,
                    },
                    vec![a.t],
                    bit_t,
                );
                self.alloc_node(
                    LirOp::RangeSelect {
                        width,
                        high: i,
                        low: i,
                    },
                    vec![a.f],
                    bit_f,
                );
                DualRailPair { t: bit_t, f: bit_f }
            })
            .collect();

        // Build barrel shifter with cascaded NCL mux stages
        for stage in 0..shift_bits {
            let shift_amount = 1usize << stage;

            // Extract shift amount bit for this stage
            let sel_t =
                self.alloc_signal(format!("shr_sel_t_{}_{}", self.next_signal_id, stage), 1);
            let sel_f =
                self.alloc_signal(format!("shr_sel_f_{}_{}", self.next_signal_id, stage), 1);

            let shamt_width = self.lir.signals[shamt.t.0 as usize].width;
            if (stage as u32) < shamt_width {
                self.alloc_node(
                    LirOp::RangeSelect {
                        width: shamt_width,
                        high: stage as u32,
                        low: stage as u32,
                    },
                    vec![shamt.t],
                    sel_t,
                );
                self.alloc_node(
                    LirOp::RangeSelect {
                        width: shamt_width,
                        high: stage as u32,
                        low: stage as u32,
                    },
                    vec![shamt.f],
                    sel_f,
                );
            } else {
                self.alloc_node(LirOp::Constant { width: 1, value: 0 }, vec![], sel_t);
                self.alloc_node(LirOp::Constant { width: 1, value: 1 }, vec![], sel_f);
            }
            let sel_pair = DualRailPair { t: sel_t, f: sel_f };

            let mut next_stage: Vec<DualRailPair> = Vec::with_capacity(width as usize);

            for bit in 0..width as usize {
                // Right shift: when sel=1, bit[i] gets bit[i+shift_amount] (or 0)
                let unshifted = current[bit];
                let shifted = if bit + shift_amount < width as usize {
                    current[bit + shift_amount]
                } else {
                    zero_pair
                };

                let out_t = self.alloc_signal(
                    format!("shr_s{}_b{}_t_{}", stage, bit, self.next_signal_id),
                    1,
                );
                let out_f = self.alloc_signal(
                    format!("shr_s{}_b{}_f_{}", stage, bit, self.next_signal_id),
                    1,
                );
                let out_pair = DualRailPair { t: out_t, f: out_f };

                // NCL MUX: sel=0 -> unshifted, sel=1 -> shifted
                self.expand_mux2_1bit(sel_pair, unshifted, shifted, out_pair);

                next_stage.push(out_pair);
            }

            current = next_stage;
        }

        // Concatenate final bits back to output
        let t_bits: Vec<LirSignalId> = current.iter().rev().map(|p| p.t).collect();
        let f_bits: Vec<LirSignalId> = current.iter().rev().map(|p| p.f).collect();
        let widths: Vec<u32> = vec![1; width as usize];
        self.alloc_node(
            LirOp::Concat {
                widths: widths.clone(),
            },
            t_bits,
            dest.t,
        );
        self.alloc_node(LirOp::Concat { widths }, f_bits, dest.f);
    }

    /// 1-bit NCL MUX using THmn gates
    /// y = (sel AND b) OR (NOT sel AND a)
    /// In NCL dual-rail:
    ///   y_t = TH12(TH22(sel_t, b_t), TH22(sel_f, a_t))
    ///   y_f = TH12(TH22(sel_t, b_f), TH22(sel_f, a_f))
    fn expand_mux2_1bit(
        &mut self,
        sel: DualRailPair,
        a: DualRailPair,
        b: DualRailPair,
        dest: DualRailPair,
    ) {
        // Intermediate signals for true rail
        let sel_b_t = self.alloc_signal(format!("mux1_sel_b_t_{}", self.next_signal_id), 1);
        let nsel_a_t = self.alloc_signal(format!("mux1_nsel_a_t_{}", self.next_signal_id), 1);

        // TH22(sel_t, b_t) - select high AND b true
        self.alloc_node(LirOp::Th22 { width: 1 }, vec![sel.t, b.t], sel_b_t);
        // TH22(sel_f, a_t) - select low AND a true
        self.alloc_node(LirOp::Th22 { width: 1 }, vec![sel.f, a.t], nsel_a_t);
        // True rail: TH12(sel_b_t, nsel_a_t) - OR with hysteresis
        self.alloc_node(LirOp::Th12 { width: 1 }, vec![sel_b_t, nsel_a_t], dest.t);

        // Intermediate signals for false rail
        let sel_b_f = self.alloc_signal(format!("mux1_sel_b_f_{}", self.next_signal_id), 1);
        let nsel_a_f = self.alloc_signal(format!("mux1_nsel_a_f_{}", self.next_signal_id), 1);

        // TH22(sel_t, b_f) - select high AND b false
        self.alloc_node(LirOp::Th22 { width: 1 }, vec![sel.t, b.f], sel_b_f);
        // TH22(sel_f, a_f) - select low AND a false
        self.alloc_node(LirOp::Th22 { width: 1 }, vec![sel.f, a.f], nsel_a_f);
        // False rail: TH12(sel_b_f, nsel_a_f) - OR with hysteresis
        self.alloc_node(LirOp::Th12 { width: 1 }, vec![sel_b_f, nsel_a_f], dest.f);
    }

    /// Encode a single-rail input to dual-rail
    fn encode_input(&mut self, signal: LirSignalId, width: u32) -> DualRailPair {
        let t = self.alloc_signal(
            format!("{}_t", self.lir.signals[signal.0 as usize].name),
            width,
        );
        let f = self.alloc_signal(
            format!("{}_f", self.lir.signals[signal.0 as usize].name),
            width,
        );

        self.alloc_node(LirOp::NclEncode { width }, vec![signal], t);

        DualRailPair { t, f }
    }

    /// Decode dual-rail to single-rail output
    fn decode_output(&mut self, pair: DualRailPair, width: u32) -> LirSignalId {
        let output = self.alloc_signal(format!("decoded_{}", self.next_signal_id), width);

        self.alloc_node(LirOp::NclDecode { width }, vec![pair.t, pair.f], output);

        output
    }
}

/// Expand a synchronous LIR to NCL dual-rail logic
///
/// # Arguments
/// * `lir` - The synchronous LIR to transform
/// * `config` - NCL expansion configuration
///
/// # Returns
/// * `NclExpandResult` containing the transformed NCL LIR
pub fn expand_to_ncl(lir: &Lir, config: &NclConfig) -> NclExpandResult {
    // Dispatch to boundary-only expansion if configured
    if config.boundary_only {
        return expand_to_ncl_boundary(lir, config);
    }

    let mut expander = NclExpander::new(&lir.name, config.clone());

    // Debug: print original LIR structure
    trace!("=== NCL Expand (Full Dual-Rail): Original LIR ===");
    trace!("Signals ({}):", lir.signals.len());
    for sig in &lir.signals {
        trace!(
            "  {:?} '{}' w={} in={} out={}",
            sig.id,
            sig.name,
            sig.width,
            sig.is_input,
            sig.is_output
        );
    }
    trace!("Nodes ({}):", lir.nodes.len());
    for node in &lir.nodes {
        trace!(
            "  {:?} op={:?} inputs={:?} output={:?}",
            node.id,
            node.op,
            node.inputs,
            node.output
        );
    }
    trace!("Inputs: {:?}", lir.inputs);
    trace!("Outputs: {:?}", lir.outputs);
    trace!("================================");

    // Step 1: Create dual-rail signals for all original signals
    for signal in &lir.signals {
        let pair = expander.create_dual_rail(signal);
        expander.dual_rail_map.insert(signal.id, pair);
    }

    // Step 2: Mark inputs and create encoders if needed
    for &input_id in &lir.inputs {
        if let Some(&pair) = expander.dual_rail_map.get(&input_id) {
            // Mark both rails as inputs
            expander.lir.signals[pair.t.0 as usize].is_input = true;
            expander.lir.signals[pair.f.0 as usize].is_input = true;
            expander.lir.inputs.push(pair.t);
            expander.lir.inputs.push(pair.f);
        }
    }

    // Step 3: Process each node and expand to NCL equivalent
    for node in &lir.nodes {
        let output_pair = expander.dual_rail_map.get(&node.output).copied();

        match &node.op {
            LirOp::And { width } if node.inputs.len() >= 2 => {
                let a = expander.dual_rail_map.get(&node.inputs[0]).copied();
                let b = expander.dual_rail_map.get(&node.inputs[1]).copied();
                if let (Some(a), Some(b), Some(dest)) = (a, b, output_pair) {
                    expander.expand_and(a, b, dest, *width);
                }
            }
            LirOp::Or { width } if node.inputs.len() >= 2 => {
                let a = expander.dual_rail_map.get(&node.inputs[0]).copied();
                let b = expander.dual_rail_map.get(&node.inputs[1]).copied();
                if let (Some(a), Some(b), Some(dest)) = (a, b, output_pair) {
                    expander.expand_or(a, b, dest, *width);
                }
            }
            LirOp::Not { width } if !node.inputs.is_empty() => {
                let a = expander.dual_rail_map.get(&node.inputs[0]).copied();
                if let (Some(a), Some(dest)) = (a, output_pair) {
                    // Use the existing output dual-rail pair as destination
                    expander.expand_not(a, dest, *width);
                    // No need to update dual_rail_map - dest is already the output's pair
                }
            }
            LirOp::Xor { width } if node.inputs.len() >= 2 => {
                let a = expander.dual_rail_map.get(&node.inputs[0]).copied();
                let b = expander.dual_rail_map.get(&node.inputs[1]).copied();
                if let (Some(a), Some(b), Some(dest)) = (a, b, output_pair) {
                    expander.expand_xor(a, b, dest, *width);
                }
            }
            LirOp::Add { width, .. } if node.inputs.len() >= 2 => {
                let a = expander.dual_rail_map.get(&node.inputs[0]).copied();
                let b = expander.dual_rail_map.get(&node.inputs[1]).copied();
                if let (Some(a), Some(b), Some(dest)) = (a, b, output_pair) {
                    if expander.config.use_opaque_arithmetic {
                        expander.expand_add_opaque(a, b, dest, *width);
                    } else {
                        expander.expand_add(a, b, dest, *width);
                    }
                }
            }
            LirOp::Sub { width, .. } if node.inputs.len() >= 2 => {
                let a = expander.dual_rail_map.get(&node.inputs[0]).copied();
                let b = expander.dual_rail_map.get(&node.inputs[1]).copied();
                if let (Some(a), Some(b), Some(dest)) = (a, b, output_pair) {
                    if expander.config.use_opaque_arithmetic {
                        expander.expand_sub_opaque(a, b, dest, *width);
                    } else {
                        expander.expand_sub(a, b, dest, *width);
                    }
                }
            }
            LirOp::Mul { result_width, .. } if node.inputs.len() >= 2 => {
                let a = expander.dual_rail_map.get(&node.inputs[0]).copied();
                let b = expander.dual_rail_map.get(&node.inputs[1]).copied();
                // Get actual input width from the input signals
                let input_width = lir.signals[node.inputs[0].0 as usize].width;
                if let (Some(a), Some(b), Some(dest)) = (a, b, output_pair) {
                    expander.expand_mul(a, b, dest, input_width, *result_width);
                }
            }
            LirOp::Lt { width } if node.inputs.len() >= 2 => {
                let a = expander.dual_rail_map.get(&node.inputs[0]).copied();
                let b = expander.dual_rail_map.get(&node.inputs[1]).copied();
                if let (Some(a), Some(b), Some(dest)) = (a, b, output_pair) {
                    expander.expand_lt(a, b, dest, *width);
                }
            }
            LirOp::Eq { width } if node.inputs.len() >= 2 => {
                let a = expander.dual_rail_map.get(&node.inputs[0]).copied();
                let b = expander.dual_rail_map.get(&node.inputs[1]).copied();
                if let (Some(a), Some(b), Some(dest)) = (a, b, output_pair) {
                    expander.expand_eq(a, b, dest, *width);
                }
            }
            LirOp::Mux2 { width } if node.inputs.len() >= 3 => {
                let sel = expander.dual_rail_map.get(&node.inputs[0]).copied();
                let a = expander.dual_rail_map.get(&node.inputs[1]).copied();
                let b = expander.dual_rail_map.get(&node.inputs[2]).copied();
                if let (Some(sel), Some(a), Some(b), Some(dest)) = (sel, a, b, output_pair) {
                    expander.expand_mux2(sel, a, b, dest, *width);
                }
            }
            LirOp::Reg { width, .. } if !node.inputs.is_empty() => {
                let d = expander.dual_rail_map.get(&node.inputs[0]).copied();
                if let (Some(d), Some(dest)) = (d, output_pair) {
                    expander.expand_reg(d, dest, *width);
                }
            }
            // Buffer operations - just copy dual-rail signals
            LirOp::Buf { width } | LirOp::Buffer { width } if !node.inputs.is_empty() => {
                let a = expander.dual_rail_map.get(&node.inputs[0]).copied();
                if let (Some(a), Some(dest)) = (a, output_pair) {
                    // Buffer copies both rails from input to output
                    expander.expand_buf(a, dest, *width);
                }
            }
            // Constants - create dual-rail encoding
            LirOp::Constant { width, value } => {
                if let Some(dest) = output_pair {
                    expander.expand_constant(*value, dest, *width);
                }
            }
            // Shifts - use THmn-based barrel shifter for proper NCL dual-rail semantics
            LirOp::Shl { width } if node.inputs.len() >= 2 => {
                let a = expander.dual_rail_map.get(&node.inputs[0]).copied();
                let shamt = expander.dual_rail_map.get(&node.inputs[1]).copied();
                if let (Some(a), Some(shamt), Some(dest)) = (a, shamt, output_pair) {
                    expander.expand_shl(a, shamt, dest, *width);
                }
            }
            LirOp::Shr { width } if node.inputs.len() >= 2 => {
                let a = expander.dual_rail_map.get(&node.inputs[0]).copied();
                let shamt = expander.dual_rail_map.get(&node.inputs[1]).copied();
                if let (Some(a), Some(shamt), Some(dest)) = (a, shamt, output_pair) {
                    expander.expand_shr(a, shamt, dest, *width);
                }
            }
            // RangeSelect - extract a range of bits from a signal
            LirOp::RangeSelect { width, high, low } if !node.inputs.is_empty() => {
                let a = expander.dual_rail_map.get(&node.inputs[0]).copied();
                if let (Some(a), Some(dest)) = (a, output_pair) {
                    // For dual-rail, RangeSelect extracts range from both rails
                    // Since we're using simplified NCL with interleaved bits, we pass through
                    expander.alloc_node(
                        LirOp::RangeSelect {
                            width: *width,
                            high: *high,
                            low: *low,
                        },
                        vec![a.t],
                        dest.t,
                    );
                    expander.alloc_node(
                        LirOp::RangeSelect {
                            width: *width,
                            high: *high,
                            low: *low,
                        },
                        vec![a.f],
                        dest.f,
                    );
                }
            }
            // Concat - concatenate multiple signals
            LirOp::Concat { widths } => {
                // Get input pairs for all inputs
                let input_pairs: Vec<Option<DualRailPair>> = node
                    .inputs
                    .iter()
                    .map(|id| expander.dual_rail_map.get(id).copied())
                    .collect();

                if input_pairs.iter().all(|p| p.is_some()) {
                    if let Some(dest) = output_pair {
                        // Collect true rails and false rails
                        let t_inputs: Vec<LirSignalId> = input_pairs
                            .iter()
                            .filter_map(|p| p.map(|pair| pair.t))
                            .collect();
                        let f_inputs: Vec<LirSignalId> = input_pairs
                            .iter()
                            .filter_map(|p| p.map(|pair| pair.f))
                            .collect();

                        expander.alloc_node(
                            LirOp::Concat {
                                widths: widths.clone(),
                            },
                            t_inputs,
                            dest.t,
                        );
                        expander.alloc_node(
                            LirOp::Concat {
                                widths: widths.clone(),
                            },
                            f_inputs,
                            dest.f,
                        );
                    }
                }
            }
            // Greater than or equal: ge = NOT(lt) - swap lt outputs
            // ge_t = lt_f (a >= b when NOT a < b)
            // ge_f = lt_t (a < b)
            LirOp::Ge { width } if node.inputs.len() >= 2 => {
                let a = expander.dual_rail_map.get(&node.inputs[0]).copied();
                let b = expander.dual_rail_map.get(&node.inputs[1]).copied();
                if let (Some(a), Some(b), Some(dest)) = (a, b, output_pair) {
                    // Swap output rails: ge = NOT(lt)
                    let swapped_dest = DualRailPair {
                        t: dest.f,
                        f: dest.t,
                    };
                    expander.expand_lt(a, b, swapped_dest, *width);
                }
            }
            // Greater than: gt = lt with swapped inputs (a > b is b < a)
            LirOp::Gt { width } if node.inputs.len() >= 2 => {
                let a = expander.dual_rail_map.get(&node.inputs[0]).copied();
                let b = expander.dual_rail_map.get(&node.inputs[1]).copied();
                if let (Some(a), Some(b), Some(dest)) = (a, b, output_pair) {
                    // Swap inputs: gt(a, b) = lt(b, a)
                    expander.expand_lt(b, a, dest, *width);
                }
            }
            // Less than or equal: le = NOT(gt) = NOT(lt with swapped inputs)
            // le_t = gt_f = lt(b,a)_f
            // le_f = gt_t = lt(b,a)_t
            LirOp::Le { width } if node.inputs.len() >= 2 => {
                let a = expander.dual_rail_map.get(&node.inputs[0]).copied();
                let b = expander.dual_rail_map.get(&node.inputs[1]).copied();
                if let (Some(a), Some(b), Some(dest)) = (a, b, output_pair) {
                    // Swap both inputs and outputs: le(a, b) = NOT(lt(b, a))
                    let swapped_dest = DualRailPair {
                        t: dest.f,
                        f: dest.t,
                    };
                    expander.expand_lt(b, a, swapped_dest, *width);
                }
            }
            // Not equal: ne = NOT(eq) - swap eq outputs
            LirOp::Ne { width } if node.inputs.len() >= 2 => {
                let a = expander.dual_rail_map.get(&node.inputs[0]).copied();
                let b = expander.dual_rail_map.get(&node.inputs[1]).copied();
                if let (Some(a), Some(b), Some(dest)) = (a, b, output_pair) {
                    // Swap output rails: ne = NOT(eq)
                    let swapped_dest = DualRailPair {
                        t: dest.f,
                        f: dest.t,
                    };
                    expander.expand_eq(a, b, swapped_dest, *width);
                }
            }
            // Signed less than: Slt
            // For signed comparison: compare sign bits, then use unsigned comparison
            LirOp::Slt { width } if node.inputs.len() >= 2 => {
                let a = expander.dual_rail_map.get(&node.inputs[0]).copied();
                let b = expander.dual_rail_map.get(&node.inputs[1]).copied();
                if let (Some(a), Some(b), Some(dest)) = (a, b, output_pair) {
                    expander.expand_signed_lt(a, b, dest, *width);
                }
            }
            // Signed greater than or equal: Sge = NOT(Slt)
            LirOp::Sge { width } if node.inputs.len() >= 2 => {
                let a = expander.dual_rail_map.get(&node.inputs[0]).copied();
                let b = expander.dual_rail_map.get(&node.inputs[1]).copied();
                if let (Some(a), Some(b), Some(dest)) = (a, b, output_pair) {
                    // Sge = NOT(Slt), swap output rails
                    let swapped_dest = DualRailPair {
                        t: dest.f,
                        f: dest.t,
                    };
                    expander.expand_signed_lt(a, b, swapped_dest, *width);
                }
            }
            // Signed greater than: Sgt(a, b) = Slt(b, a)
            LirOp::Sgt { width } if node.inputs.len() >= 2 => {
                let a = expander.dual_rail_map.get(&node.inputs[0]).copied();
                let b = expander.dual_rail_map.get(&node.inputs[1]).copied();
                if let (Some(a), Some(b), Some(dest)) = (a, b, output_pair) {
                    // Swap inputs: Sgt(a, b) = Slt(b, a)
                    expander.expand_signed_lt(b, a, dest, *width);
                }
            }
            // Signed less than or equal: Sle(a, b) = NOT(Sgt(a, b)) = NOT(Slt(b, a))
            LirOp::Sle { width } if node.inputs.len() >= 2 => {
                let a = expander.dual_rail_map.get(&node.inputs[0]).copied();
                let b = expander.dual_rail_map.get(&node.inputs[1]).copied();
                if let (Some(a), Some(b), Some(dest)) = (a, b, output_pair) {
                    // Swap both inputs and outputs: Sle(a, b) = NOT(Slt(b, a))
                    let swapped_dest = DualRailPair {
                        t: dest.f,
                        f: dest.t,
                    };
                    expander.expand_signed_lt(b, a, swapped_dest, *width);
                }
            }
            // BUG #184 FIX: ZeroExtend - copy lower bits, pad upper bits with NCL DATA_FALSE (t=0, f=1)
            LirOp::ZeroExtend { from, to } if !node.inputs.is_empty() => {
                let input = expander.dual_rail_map.get(&node.inputs[0]).copied();
                if let (Some(input), Some(dest)) = (input, output_pair) {
                    expander.expand_zero_extend(input, dest, *from, *to);
                }
            }
            // BUG #184 FIX: SignExtend - copy lower bits, replicate sign bit to upper bits
            LirOp::SignExtend { from, to } if !node.inputs.is_empty() => {
                let input = expander.dual_rail_map.get(&node.inputs[0]).copied();
                if let (Some(input), Some(dest)) = (input, output_pair) {
                    expander.expand_sign_extend(input, dest, *from, *to);
                }
            }
            // Reduction OR: result = |a (any bit true)
            // NCL: true rail is TH12 chain (OR of all input t rails)
            // false rail is TH22 chain (AND of all input f rails)
            LirOp::RedOr { width } if !node.inputs.is_empty() => {
                let a = expander.dual_rail_map.get(&node.inputs[0]).copied();
                if let (Some(a), Some(dest)) = (a, output_pair) {
                    expander.expand_reduce_or(a, dest, *width);
                }
            }
            // Reduction AND: result = &a (all bits true)
            // NCL: true rail is TH22 chain (AND of all input t rails)
            // false rail is TH12 chain (OR of all input f rails)
            LirOp::RedAnd { width } if !node.inputs.is_empty() => {
                let a = expander.dual_rail_map.get(&node.inputs[0]).copied();
                if let (Some(a), Some(dest)) = (a, output_pair) {
                    expander.expand_reduce_and(a, dest, *width);
                }
            }
            // Reduction XOR: result = ^a (parity)
            // NCL: XOR reduction tree using NCL XOR gates
            LirOp::RedXor { width } if !node.inputs.is_empty() => {
                let a = expander.dual_rail_map.get(&node.inputs[0]).copied();
                if let (Some(a), Some(dest)) = (a, output_pair) {
                    expander.expand_reduce_xor(a, dest, *width);
                }
            }
            // Handle other operations by passing through or generating placeholders
            _ => {
                // For unsupported operations, create pass-through
                // This will be expanded in later phases
            }
        }
    }

    // Step 4: Mark outputs
    for &output_id in &lir.outputs {
        if let Some(&pair) = expander.dual_rail_map.get(&output_id) {
            expander.lir.signals[pair.t.0 as usize].is_output = true;
            expander.lir.signals[pair.f.0 as usize].is_output = true;
            expander.lir.outputs.push(pair.t);
            expander.lir.outputs.push(pair.f);
        }
    }

    // Step 5: Create completion detection for outputs (weak completion)
    let mut stage_completions = Vec::new();
    if config.use_weak_completion {
        let output_pairs: Vec<DualRailPair> = lir
            .outputs
            .iter()
            .filter_map(|id| expander.dual_rail_map.get(id).copied())
            .collect();

        if !output_pairs.is_empty() {
            let completion = expander.create_completion(&output_pairs);
            // Mark completion signal for STA fix (ready signal delay strategy)
            expander.lir.mark_as_detection(completion);
            stage_completions.push(completion);
        }
    }

    // Mark the LIR as NCL - this is the source of truth for NCL detection
    expander.lir.is_ncl = true;

    NclExpandResult {
        lir: expander.lir,
        dual_rail_map: expander.dual_rail_map,
        stage_completions,
    }
}

/// Boundary-only NCL expansion: Keep internal logic combinatorial (single-rail),
/// only add NCL encode/decode at module boundaries.
///
/// This dramatically reduces gate count compared to full dual-rail expansion
/// because internal signals don't need to be doubled.
///
/// Architecture:
/// ```text
/// NCL Inputs (dual-rail) → [NclDecode] → Combinational Logic → [NclEncode] → NCL Outputs (dual-rail)
///                                              ↑                                      ↑
///                                        Single-rail                          Completion detection
///                                        (original LIR)
/// ```
pub fn expand_to_ncl_boundary(lir: &Lir, config: &NclConfig) -> NclExpandResult {
    trace!("=== NCL Expand (Boundary-Only): {} ===", lir.name);
    trace!(
        "Original: {} signals, {} nodes",
        lir.signals.len(),
        lir.nodes.len()
    );

    // Create a new LIR
    let mut new_lir = Lir::new(lir.name.clone());
    new_lir.is_ncl = true;

    // Mapping from original signal IDs to new signal IDs
    let mut signal_map: IndexMap<LirSignalId, LirSignalId> = IndexMap::new();
    // Mapping from original signal IDs to their dual-rail pairs (for inputs/outputs)
    let mut dual_rail_map: IndexMap<LirSignalId, DualRailPair> = IndexMap::new();

    // Step 1: Process inputs - create dual-rail ports and decode nodes
    for &orig_input_id in &lir.inputs {
        let orig_sig = &lir.signals[orig_input_id.0 as usize];
        let width = orig_sig.width;

        // Create dual-rail input signals (t and f rails) with NCL metadata
        let t_id = new_lir.add_input(format!("{}_t", orig_sig.name), width);
        new_lir.signals[t_id.0 as usize].ncl_info = Some(NclSignalKind::TrueRail {
            origin_port: orig_sig.name.clone(),
        });
        let f_id = new_lir.add_input(format!("{}_f", orig_sig.name), width);
        new_lir.signals[f_id.0 as usize].ncl_info = Some(NclSignalKind::FalseRail {
            origin_port: orig_sig.name.clone(),
        });

        // Create single-rail decoded signal for internal use
        let decoded_id = new_lir.add_signal(format!("{}_dec", orig_sig.name), width);
        new_lir.signals[decoded_id.0 as usize].ncl_info = Some(NclSignalKind::Decoded {
            origin_port: orig_sig.name.clone(),
        });

        // Add decode node: NclDecode(t, f) -> decoded
        new_lir.add_node(
            LirOp::NclDecode { width },
            vec![t_id, f_id],
            decoded_id,
            format!("ncl_decode_{}", orig_sig.name),
        );

        // Map original input to decoded signal for internal logic
        signal_map.insert(orig_input_id, decoded_id);
        dual_rail_map.insert(orig_input_id, DualRailPair { t: t_id, f: f_id });
    }

    // Step 2: Copy internal signals (non-input, non-output)
    for orig_sig in &lir.signals {
        if !lir.inputs.contains(&orig_sig.id) && !lir.outputs.contains(&orig_sig.id) {
            let new_id = new_lir.add_signal(orig_sig.name.clone(), orig_sig.width);
            signal_map.insert(orig_sig.id, new_id);
        }
    }

    // Step 3: Create output signals (will be encoded to dual-rail later)
    // Note: Use a different name for internal single-rail signal to avoid collision
    // with the dual-rail output signals (which will be named <name>_t and <name>_f)
    for &orig_output_id in &lir.outputs {
        let orig_sig = &lir.signals[orig_output_id.0 as usize];
        // If output is also an input, it's already mapped
        // Use _sr suffix (single-rail) to distinguish from _t/_f rails
        signal_map.entry(orig_output_id).or_insert_with(|| {
            let sr_id = new_lir.add_signal(format!("{}_sr", orig_sig.name), orig_sig.width);
            new_lir.signals[sr_id.0 as usize].ncl_info = Some(NclSignalKind::SingleRailSource {
                origin_port: orig_sig.name.clone(),
            });
            sr_id
        });
    }

    // Step 3.5: If there are NclReg nodes, create input completion detection
    // The completion signal fires when all inputs have arrived (DATA phase)
    // and acts as the clock for internal NCL registers.
    // The `on()` block's strobe, when lowering clocked its registers with it
    let orig_go = lir
        .get_signal(crate::mir_to_lir::NCL_GO_SIGNAL)
        .filter(|s| s.driver.is_none())
        .map(|s| s.id)
        .filter(|go| lir.nodes.iter().any(|n| n.clock == Some(*go)));
    let has_ncl_regs = orig_go.is_some()
        || lir
            .nodes
            .iter()
            .any(|n| matches!(n.op, LirOp::NclReg { .. }));
    let input_completion_id = if has_ncl_regs && !dual_rail_map.is_empty() {
        let completion_id = new_lir.add_signal("__ncl_input_complete".to_string(), 1);
        let mut completion_inputs: Vec<LirSignalId> = Vec::new();
        let total_width: u32 = dual_rail_map
            .values()
            .map(|pair| new_lir.signals[pair.t.0 as usize].width)
            .sum();
        for pair in dual_rail_map.values() {
            completion_inputs.push(pair.t);
            completion_inputs.push(pair.f);
        }
        new_lir.add_node(
            LirOp::NclComplete { width: total_width },
            completion_inputs,
            completion_id,
            "ncl_input_completion".to_string(),
        );
        Some(completion_id)
    } else {
        None
    };

    // Step 4: Copy all internal nodes with remapped signals
    // NclReg nodes are converted to standard Reg with completion clock
    for orig_node in &lir.nodes {
        let new_inputs: Vec<LirSignalId> = orig_node
            .inputs
            .iter()
            .map(|&id| *signal_map.get(&id).unwrap_or(&id))
            .collect();
        let new_output = *signal_map
            .get(&orig_node.output)
            .unwrap_or(&orig_node.output);

        if let LirOp::NclReg { width } = &orig_node.op {
            // Convert NclReg to standard Reg clocked by input completion detection
            let reg_op = LirOp::Reg {
                width: *width,
                has_enable: false,
                has_reset: false,
                async_reset: false,
                reset_value: Some(0),
            };
            if let Some(clk) = input_completion_id {
                new_lir.add_seq_node(
                    reg_op,
                    new_inputs,
                    new_output,
                    orig_node.path.clone(),
                    clk,
                    None,
                );
            } else {
                // No inputs → no completion signal; just copy as-is (degenerate case)
                new_lir.add_node(
                    orig_node.op.clone(),
                    new_inputs,
                    new_output,
                    orig_node.path.clone(),
                );
            }
        } else if let Some(clock) = orig_node.clock {
            // A clocked node keeps its clock (and reset)
            let clock = *signal_map.get(&clock).unwrap_or(&clock);
            let reset = orig_node.reset.map(|r| *signal_map.get(&r).unwrap_or(&r));
            new_lir.add_seq_node(
                orig_node.op.clone(),
                new_inputs,
                new_output,
                orig_node.path.clone(),
                clock,
                reset,
            );
        } else {
            new_lir.add_node(
                orig_node.op.clone(),
                new_inputs,
                new_output,
                orig_node.path.clone(),
            );
        }
    }

    // The `on()` block's strobe is the input completion here
    if let (Some(go), Some(completion)) = (orig_go, input_completion_id) {
        let go = *signal_map.get(&go).unwrap_or(&go);
        new_lir.add_node(
            LirOp::Buffer { width: 1 },
            vec![completion],
            go,
            "ncl_go_from_completion".to_string(),
        );
    }

    // Step 5: Encode outputs to dual-rail and add completion detection
    let mut output_pairs: Vec<DualRailPair> = Vec::new();

    for &orig_output_id in &lir.outputs {
        let orig_sig = &lir.signals[orig_output_id.0 as usize];
        let width = orig_sig.width;
        let single_rail_id = *signal_map.get(&orig_output_id).unwrap();

        // Create dual-rail output signals with NCL metadata
        let t_id = new_lir.add_output(format!("{}_t", orig_sig.name), width);
        new_lir.signals[t_id.0 as usize].ncl_info = Some(NclSignalKind::TrueRail {
            origin_port: orig_sig.name.clone(),
        });
        let f_id = new_lir.add_output(format!("{}_f", orig_sig.name), width);
        new_lir.signals[f_id.0 as usize].ncl_info = Some(NclSignalKind::FalseRail {
            origin_port: orig_sig.name.clone(),
        });

        // Add encode node: NclEncode(single_rail) -> t
        // For boundary NCL, t-rail = value (when DATA), f-rail = !value
        new_lir.add_node(
            LirOp::NclEncode { width },
            vec![single_rail_id],
            t_id,
            format!("ncl_encode_{}_t", orig_sig.name),
        );

        // Add NOT node to generate f-rail: f = !single_rail
        new_lir.add_node(
            LirOp::Not { width },
            vec![single_rail_id],
            f_id,
            format!("ncl_encode_{}_f", orig_sig.name),
        );

        let pair = DualRailPair { t: t_id, f: f_id };
        output_pairs.push(pair);
        dual_rail_map.insert(orig_output_id, pair);
    }

    // Step 6: Add completion detection for outputs
    let mut stage_completions = Vec::new();
    if config.use_weak_completion && !output_pairs.is_empty() {
        // Calculate total logical width for completion
        let total_width: u32 = output_pairs
            .iter()
            .map(|p| new_lir.signals[p.t.0 as usize].width)
            .sum();

        // Create completion signal
        let completion_id = new_lir.add_detection_output("ncl_complete".to_string(), 1);

        // Collect all t and f rails for completion check
        let mut completion_inputs: Vec<LirSignalId> = Vec::new();
        for pair in &output_pairs {
            completion_inputs.push(pair.t);
            completion_inputs.push(pair.f);
        }

        // Add completion node
        new_lir.add_node(
            LirOp::NclComplete { width: total_width },
            completion_inputs,
            completion_id,
            "ncl_completion".to_string(),
        );

        stage_completions.push(completion_id);
    }

    trace!(
        "Boundary NCL: {} signals, {} nodes (was {} signals, {} nodes)",
        new_lir.signals.len(),
        new_lir.nodes.len(),
        lir.signals.len(),
        lir.nodes.len()
    );
    trace!("=== NCL Expand (Boundary-Only) Complete ===");

    NclExpandResult {
        lir: new_lir,
        dual_rail_map,
        stage_completions,
    }
}

/// Bundled-data lowering of an async instance driven by a clocked parent.
///
/// The parent drives the instance with a four-phase handshake on the
/// implicit `ncl_req`/`ncl_ack` ports (see `skalp_mir::ncl_bridge`): it holds
/// the data inputs stable from before it raises `ncl_req` until `ncl_ack`
/// falls again. The data ports therefore stay single-rail and `ncl_req` is
/// the bundling signal:
///
/// ```text
/// go      = ncl_req & delay(ncl_req)   // rises after the data paths settle,
///                                      // falls as soon as the request does
/// regs   <= next state   on go rising  // `on()` registers of the block
/// ncl_ack = go & delay(go)             // with registers: after their outputs
/// ncl_ack = go                         // without registers
/// ```
///
/// Each `x & delay(x)` is a [`LirOp::NclMatchedDelay`], sized after mapping
/// to cover the block's data paths.
pub fn expand_to_ncl_bridged(lir: &Lir) -> NclExpandResult {
    expand_to_ncl_bridged_with(lir, false, &[], AsyncState::FlipFlop, false)
}

/// [`expand_to_ncl_bridged`] for a block whose coalesced async children have
/// registers of their own (`children_have_regs`): those are clocked by this
/// block's `go` strobe too, so the acknowledge must wait for them.
///
/// With [`AsyncState::MasterSlaveLatch`], the block's registers become
/// master-slave pairs of latches (`LirOp::Latch`, one LUT per bit on an
/// FPGA) opened by two enables made from `go` that are never high together:
///
/// * `master_open = !go & delay(!go)`: the masters follow the next state
///   while the block waits and close as `go` rises (the edge a flip-flop
///   would capture on). They reopen only a matched delay after `go` falls,
///   once every slave has closed;
/// * `slave_open = go & delay(go)`: the slaves copy the masters a matched
///   delay after `go` rises, once every master has closed, and close as
///   `go` falls.
///
/// So no value passes a master and its slave at once, and the step behaves
/// as one edge of flip-flops. `done` then follows `slave_open` by the matched
/// delay the next state needs. The masters are open while the block waits,
/// so they pass every glitch of the logic in front of them.
///
/// With [`AsyncState::PulseLatch`], each register becomes one latch, open
/// only for a short pulse as `go` rises: `pulse_end = go & delay(go)` and
/// `pulse = go & !pulse_end`. The pulse must be long enough for every latch
/// to take its data, and a latch's new value must not come back round to
/// a latch of the block while that is still open: so a register whose
/// output feeds the block's own state (an accumulator, a counter, a shift
/// register) gets a slave too, opened by `slave_open = go & delay(go)` once
/// the pulse has closed every latch. The others (pipeline registers, whose
/// outputs only leave the block) keep one latch. `done` follows
/// `slave_open`, or `pulse_end` when no register needs a slave.
///
/// With [`AsyncState::PulsedMasterSlave`], the masters take that pulse as
/// their enable and the slaves `slave_open = go & delay(go)`, rising once
/// every master has closed. The masters read only the slaves' old outputs
/// while they are open, so nothing races through, and they are closed
/// while the logic in front of them settles. `done` follows `slave_open`.
///
/// Storage has no defined power-up value (an ASIC latch or flip-flop, a
/// LUT fed back into itself), so a block whose parent drives its reset
/// (`NCL_RST_PORT`, held high from power-up until the block is idle, its
/// request low meanwhile) gives every latch that reset, which clears it: a
/// bit that must start at 1 is stored inverted. The flip-flops left take
/// the reset asynchronously, to their start values. A step the step control
/// came up deciding runs out while the reset holds the state, and the
/// reset is only released once the block is idle. Registers with an enable
/// or reset, and blocks whose coalesced children have registers (clocked by
/// `go` themselves), keep flip-flops.
///
/// `child_inputs` names the block's signals that its child instances read
/// (a library adder, say). What a child does with them is not visible here,
/// so a register whose value reaches one is taken to feed the block's own
/// state.
///
/// With `registered_wants`, the parts of a self-timed block's `ready`
/// computed from its own state are read from registers loaded with the next
/// state's value, so `ready` cannot glitch while the block waits (see
/// [`crate::ncl_wants`]).
pub fn expand_to_ncl_bridged_with(
    lir: &Lir,
    children_have_regs: bool,
    child_inputs: &[String],
    async_state: AsyncState,
    registered_wants: bool,
) -> NclExpandResult {
    use skalp_frontend::hir::{NCL_ACK_PORT, NCL_REQ_PORT, NCL_RST_PORT};

    let mut new_lir = lir.clone();
    new_lir.is_ncl = true;

    let find = |ids: &[LirSignalId], name: &str| {
        ids.iter()
            .copied()
            .find(|id| new_lir.signals[id.0 as usize].name == name)
    };
    let (Some(req), Some(ack)) = (
        find(&new_lir.inputs, NCL_REQ_PORT),
        find(&new_lir.outputs, NCL_ACK_PORT),
    ) else {
        // Not an async entity with the handshake ports (cannot happen for a
        // frontend-built design); leave it untouched.
        return NclExpandResult {
            lir: new_lir,
            dual_rail_map: IndexMap::new(),
            stage_completions: Vec::new(),
        };
    };

    // The block's reset (see `NCL_RST_PORT`), when its parent drives one
    let rst = find(&new_lir.inputs, NCL_RST_PORT);
    if let Some(rst) = rst {
        if !new_lir.resets.contains(&rst) {
            new_lir.resets.push(rst);
        }
    }

    // A block with stream ports is self-timed (`skalp_frontend::ncl_streams`):
    // it steps whenever `__ncl_ready` says the channels of its next step are
    // ready, while `ncl_req` (the run enable) is high.
    let ready = new_lir
        .get_signal(skalp_frontend::ncl_streams::NCL_READY_SIGNAL)
        .filter(|s| s.driver.is_some())
        .map(|s| s.id);
    // Arbiters (`match arbitrate(..)` in the block): the behavioural
    // fixed-priority grant becomes a mutual-exclusion element. Its requests
    // are released while each step finishes (see below), so it decides
    // afresh for every step.
    let mut arbiters: Vec<(LirNodeId, Option<LirSignalId>)> = Vec::new();
    if ready.is_some() {
        use skalp_frontend::ncl_streams::NCL_ARBITER_PREFIX;
        for k in 0.. {
            let req_name = format!("{NCL_ARBITER_PREFIX}{k}_req");
            let gnt_name = format!("{NCL_ARBITER_PREFIX}{k}_gnt");
            let (Some(req_sig), Some(gnt_sig)) =
                (new_lir.get_signal(&req_name), new_lir.get_signal(&gnt_name))
            else {
                break;
            };
            let (req_id, gnt_id, width) = (req_sig.id, gnt_sig.id, gnt_sig.width);
            // the arm granted last (see `NclArbiter`)
            let last = new_lir
                .get_signal(&format!("{NCL_ARBITER_PREFIX}{k}_last"))
                .filter(|s| s.width == width)
                .map(|s| s.id);
            match gnt_sig.driver {
                Some(driver) => {
                    let node = &mut new_lir.nodes[driver.0 as usize];
                    node.op = LirOp::NclArbiter { width };
                    node.inputs = vec![req_id];
                    node.clock = None;
                    node.reset = None;
                    arbiters.push((driver, last));
                }
                None => {
                    let node = new_lir.add_node(
                        LirOp::NclArbiter { width },
                        vec![req_id],
                        gnt_id,
                        format!("ncl_bundle.arbiter{k}"),
                    );
                    arbiters.push((node, last));
                }
            }
        }
    }

    // Exclusive merges (`match exclusive(..)`): no arbiter, each grant is
    // its request, through kept buffers (`LirOp::NclExclusive`) that keep
    // the grants visible to the timed simulation's exclusivity check
    let mut exclusives = 0usize;
    if ready.is_some() {
        use skalp_frontend::ncl_streams::NCL_EXCLUSIVE_PREFIX;
        for k in 0.. {
            let (Some(req_sig), Some(gnt_sig)) = (
                new_lir.get_signal(&format!("{NCL_EXCLUSIVE_PREFIX}{k}_req")),
                new_lir.get_signal(&format!("{NCL_EXCLUSIVE_PREFIX}{k}_gnt")),
            ) else {
                break;
            };
            let (req_id, gnt_id, width) = (req_sig.id, gnt_sig.id, gnt_sig.width);
            match gnt_sig.driver {
                Some(driver) => {
                    let node = &mut new_lir.nodes[driver.0 as usize];
                    node.op = LirOp::NclExclusive { width };
                    node.inputs = vec![req_id];
                    node.clock = None;
                    node.reset = None;
                }
                None => {
                    new_lir.add_node(
                        LirOp::NclExclusive { width },
                        vec![req_id],
                        gnt_id,
                        format!("ncl_bundle.exclusive{k}"),
                    );
                }
            }
            exclusives += 1;
        }
    }

    // Grants that the step's send/recv conditions depend on: "some arm
    // granted" (`__ncl_arb<k>_any`) reaches `ready` only a matched delay
    // after it rises, once what the grant decides has settled ("grant
    // settle" check, see `ncl_bundle`), so `ready` never glitches up for a
    // step whose channel is not ready. It falls at once with the grant.
    if ready.is_some() {
        use skalp_frontend::ncl_streams::{
            NCL_ARBITER_PREFIX, NCL_EXCLUSIVE_PREFIX, NCL_GRANT_ANY_SUFFIX,
        };
        let merges = (0..arbiters.len())
            .map(|k| (NCL_ARBITER_PREFIX, k))
            .chain((0..exclusives).map(|k| (NCL_EXCLUSIVE_PREFIX, k)));
        for (prefix, k) in merges {
            let Some(any) = new_lir
                .get_signal(&format!("{prefix}{k}{NCL_GRANT_ANY_SUFFIX}"))
                .map(|s| s.id)
            else {
                continue;
            };
            let settled = new_lir.add_signal(format!("{prefix}{k}_settled"), 1);
            for node in new_lir.nodes.iter_mut() {
                for input in node.inputs.iter_mut() {
                    if *input == any {
                        *input = settled;
                    }
                }
            }
            // (one delay per merge: the matched-delay names must differ)
            let name = if prefix == NCL_ARBITER_PREFIX {
                format!("{}{k}", crate::ncl_bundle::GRANT_SETTLE_DELAY_PATH)
            } else {
                format!("{}_excl{k}", crate::ncl_bundle::GRANT_SETTLE_DELAY_PATH)
            };
            new_lir.add_node(
                LirOp::NclMatchedDelay { width: 1 },
                vec![any],
                settled,
                name,
            );
        }
    }

    // What the arbiters took (`taken(s)`): each stream input read through
    // an `NclTake` gate of its arm's grant, in place of the behavioural mux
    if ready.is_some() {
        use skalp_frontend::ncl_streams::NCL_TAKE_PREFIX;
        let inputs: Vec<(LirSignalId, String)> = new_lir
            .inputs
            .iter()
            .map(|id| (*id, new_lir.signals[id.0 as usize].name.clone()))
            .collect();
        for (data, name) in inputs {
            let value_name = format!("{NCL_TAKE_PREFIX}_{name}");
            let (Some(value), Some(grant)) = (
                new_lir.get_signal(&value_name),
                new_lir.get_signal(&format!("{value_name}_gnt")),
            ) else {
                continue;
            };
            let (value_id, grant_id, width, driver) =
                (value.id, grant.id, value.width, value.driver);
            match driver {
                Some(driver) => {
                    let node = &mut new_lir.nodes[driver.0 as usize];
                    node.op = LirOp::NclTake { width };
                    node.inputs = vec![data, grant_id];
                    node.clock = None;
                    node.reset = None;
                }
                None => {
                    new_lir.add_node(
                        LirOp::NclTake { width },
                        vec![data, grant_id],
                        value_id,
                        format!("ncl_bundle.take_{name}"),
                    );
                }
            }
        }
    }

    // The request that starts a step: `ncl_req` itself, or the block's own
    // step request
    let step_req = match ready {
        Some(_) => new_lir.add_signal("__ncl_step_req".to_string(), 1),
        None => req,
    };

    // go = step_req & delay(step_req). Lowering made `__ncl_go` the clock of
    // the `on()` block's registers and memories.
    let go = match new_lir.get_signal(crate::mir_to_lir::NCL_GO_SIGNAL) {
        Some(signal) if signal.driver.is_none() => signal.id,
        _ => new_lir.add_signal(crate::mir_to_lir::NCL_GO_SIGNAL.to_string(), 1),
    };
    new_lir.add_node(
        LirOp::NclMatchedDelay { width: 1 },
        vec![step_req],
        go,
        "ncl_bundle.go".to_string(),
    );

    // `on()` registers update when `go` rises
    let mut has_regs = children_have_regs || new_lir.nodes.iter().any(|n| n.clock == Some(go));
    for node in new_lir.nodes.iter_mut() {
        if let LirOp::NclReg { width } = node.op {
            has_regs = true;
            node.op = LirOp::Reg {
                width,
                has_enable: false,
                has_reset: false,
                async_reset: false,
                reset_value: Some(0),
            };
            node.clock = Some(go);
        }
    }

    // The parts of `ready` computed from the block's state, read from
    // registers of their own (before latching, so they become latches too)
    let ready = match ready {
        Some(ready) if registered_wants => {
            let (ready, wants) = crate::ncl_wants::register_wants(&mut new_lir, ready, go);
            if wants > 0 {
                has_regs = true;
            }
            Some(ready)
        }
        other => other,
    };

    // Registers as latches: `done` then times from the strobe that opens
    // them last
    let state_strobe = if async_state != AsyncState::FlipFlop && !children_have_regs {
        latch_registers(&mut new_lir, go, rst, child_inputs, async_state).unwrap_or(go)
    } else {
        go
    };

    // The registers left (flip-flops clocked by `go`) take the reset
    // asynchronously, to their start values
    if let Some(rst) = rst {
        reset_registers(&mut new_lir, go, rst);
    }

    // done = go & delay(go): the registers' new outputs have settled
    let done = if has_regs || ready.is_some() {
        let done = new_lir.add_signal("__ncl_done".to_string(), 1);
        new_lir.add_node(
            LirOp::NclMatchedDelay { width: 1 },
            vec![state_strobe],
            done,
            "ncl_bundle.done".to_string(),
        );
        done
    } else {
        go
    };

    // Self-timed step loop:
    //
    //   step_req = !release & ((ncl_req & ready) | step_req)   (a latch)
    //   ncl_ack  = ncl_req | step_req | go | release
    //
    // where `release` is `done`, held up a while longer in a block that
    // arbitrates (below).
    //
    // While the block waits (step_req, go and done low), `ready` can only
    // rise: the channel phases it reads change only at the other end, and
    // what the next step uses comes from registers that do not change until
    // `go`. Once set, the step request holds itself until `done`, whatever
    // the new state does to `ready` and whenever the parent drops `ncl_req`:
    // a step that has begun always runs its full length, so `go` is never
    // a runt. `ncl_req` falling just as `ready` rises can leave the latch
    // undecided for a while; the matched delay to `go` covers that like an
    // arbiter's wait (see `ncl_bundle`). `done` ends the step and the
    // request falls. The next step starts when `done` has fallen and
    // `ready` is up again (the next-state check times `ready` against
    // `done`; in a block that arbitrates, the release check times it
    // against `release`). The acknowledge stays up from the moment a step is decided
    // until it has finished, so a parent that drops `ncl_req` sees it fall
    // once the block has stopped.
    let done = if let Some(ready) = ready {
        // Arbiter requests drop between steps: the step has latched what
        // its grant chose, and the next step arbitrates again. A tree of
        // mutual-exclusion elements whose side keeps some request up would
        // otherwise never let the other side in.
        //
        // `done` itself is far too short for that: it falls three gates
        // after it rises (the step request, `go` and `done` fall in turn),
        // while dropping the requests takes the whole arbiter, its grants
        // and `ready` to reach the step latch. A step latch freed by `done`
        // alone would start the next step from the stale `ready` of the
        // grant the arbiter is about to withdraw, and the grant could then
        // change under that step, after its matched delay had begun. So a
        // block that arbitrates holds the release up for a matched delay
        // after `done` falls, `release = !(!done & delay(!done))`: it rises
        // with `done` and falls once the dropped requests have cleared
        // `ready` (the "release" check, see `ncl_bundle`). The next step
        // then only starts from a fresh decision.
        let release = if arbiters.is_empty() {
            done
        } else {
            let not_done = new_lir.add_signal("__ncl_not_done".to_string(), 1);
            new_lir.add_node(
                LirOp::Not { width: 1 },
                vec![done],
                not_done,
                "ncl_bundle.release_n".to_string(),
            );
            let rearmed = new_lir.add_signal("__ncl_rearmed".to_string(), 1);
            new_lir.add_node(
                LirOp::NclMatchedDelay { width: 1 },
                vec![not_done],
                rearmed,
                crate::ncl_bundle::RELEASE_DELAY_PATH.to_string(),
            );
            let release = new_lir.add_signal("__ncl_release".to_string(), 1);
            new_lir.add_node(
                LirOp::Not { width: 1 },
                vec![rearmed],
                release,
                "ncl_bundle.release_out".to_string(),
            );
            release
        };
        for &(node, last) in &arbiters {
            let inputs = &mut new_lir.nodes[node.0 as usize].inputs;
            inputs.push(release);
            inputs.extend(last);
        }
        new_lir.add_node(
            LirOp::NclStepControl,
            vec![req, release, ready],
            step_req,
            "ncl_bundle.step".to_string(),
        );
        let started = new_lir.add_signal("__ncl_started".to_string(), 1);
        new_lir.add_node(
            LirOp::Or { width: 1 },
            vec![step_req, go],
            started,
            "ncl_bundle.started".to_string(),
        );
        let stepping = new_lir.add_signal("__ncl_stepping".to_string(), 1);
        new_lir.add_node(
            LirOp::Or { width: 1 },
            vec![started, release],
            stepping,
            "ncl_bundle.stepping".to_string(),
        );
        let busy = new_lir.add_signal("__ncl_busy".to_string(), 1);
        new_lir.add_node(
            LirOp::Or { width: 1 },
            vec![req, stepping],
            busy,
            "ncl_bundle.busy".to_string(),
        );
        busy
    } else {
        done
    };

    // ncl_ack follows `done` instead of the behavioural `ncl_ack = ncl_req`
    match new_lir.signals[ack.0 as usize].driver {
        Some(driver) => {
            let node = &mut new_lir.nodes[driver.0 as usize];
            node.op = LirOp::Buffer { width: 1 };
            node.inputs = vec![done];
            node.clock = None;
            node.reset = None;
        }
        None => {
            new_lir.add_node(
                LirOp::Buffer { width: 1 },
                vec![done],
                ack,
                "ncl_bundle.ack".to_string(),
            );
        }
    }

    NclExpandResult {
        lir: new_lir,
        dual_rail_map: IndexMap::new(),
        stage_completions: Vec::new(),
    }
}

/// Turn the registers clocked by `go` into latches (master-slave pairs or
/// pulsed latches, see [`expand_to_ncl_bridged_with`]). Returns the strobe
/// `done` follows (the slaves' enable, or the pulse's end), or `None` when
/// no register could be turned (none, or only ones with an enable or
/// reset), in which case nothing changes.
fn latch_registers(
    lir: &mut Lir,
    go: LirSignalId,
    rst: Option<LirSignalId>,
    child_inputs: &[String],
    state: AsyncState,
) -> Option<LirSignalId> {
    let regs: Vec<usize> = (0..lir.nodes.len())
        .filter(|&i| {
            let n = &lir.nodes[i];
            n.clock == Some(go)
                && n.inputs.len() == 1
                && matches!(
                    n.op,
                    LirOp::Reg {
                        has_enable: false,
                        has_reset: false,
                        ..
                    }
                )
        })
        .collect();
    if regs.is_empty() {
        return None;
    }
    if state == AsyncState::PulseLatch {
        let (pulse_end, pulse) = make_pulse(lir, go);
        let feedback = registers_feeding_state(lir, &regs, go, child_inputs);
        let slave_open = (!feedback.is_empty()).then(|| {
            let slave_open = lir.add_signal("__ncl_slave_open".to_string(), 1);
            lir.add_node(
                LirOp::NclMatchedDelay { width: 1 },
                vec![go],
                slave_open,
                crate::ncl_bundle::SLAVE_OPEN_PATH.to_string(),
            );
            slave_open
        });
        for &idx in &regs {
            match slave_open.filter(|_| feedback.contains(&idx)) {
                Some(so) => replace_register_with_latches(
                    lir,
                    idx,
                    &[(pulse, "master"), (so, "slave")],
                    rst,
                ),
                None => replace_register_with_latches(lir, idx, &[(pulse, "latch")], rst),
            }
        }
        return Some(slave_open.unwrap_or(pulse_end));
    }
    if state == AsyncState::PulsedMasterSlave {
        let (_, pulse) = make_pulse(lir, go);
        let slave_open = lir.add_signal("__ncl_slave_open".to_string(), 1);
        lir.add_node(
            LirOp::NclMatchedDelay { width: 1 },
            vec![go],
            slave_open,
            crate::ncl_bundle::SLAVE_OPEN_PATH.to_string(),
        );
        for &idx in &regs {
            replace_register_with_latches(
                lir,
                idx,
                &[(pulse, "master"), (slave_open, "slave")],
                rst,
            );
        }
        return Some(slave_open);
    }
    let not_go = lir.add_signal("__ncl_go_n".to_string(), 1);
    lir.add_node(
        LirOp::Not { width: 1 },
        vec![go],
        not_go,
        "ncl_bundle.go_n".to_string(),
    );
    let master_open = lir.add_signal("__ncl_master_open".to_string(), 1);
    lir.add_node(
        LirOp::NclMatchedDelay { width: 1 },
        vec![not_go],
        master_open,
        crate::ncl_bundle::MASTER_OPEN_PATH.to_string(),
    );
    let slave_open = lir.add_signal("__ncl_slave_open".to_string(), 1);
    lir.add_node(
        LirOp::NclMatchedDelay { width: 1 },
        vec![go],
        slave_open,
        crate::ncl_bundle::SLAVE_OPEN_PATH.to_string(),
    );
    for idx in regs {
        replace_register_with_latches(
            lir,
            idx,
            &[(master_open, "master"), (slave_open, "slave")],
            rst,
        );
    }
    Some(slave_open)
}

/// Turn the plain register at node `idx` into a chain of latches, one per
/// `(enable, name)` in `stages`: the first takes the register's data, the
/// last drives its output. Every latch takes the reset `rst` (see
/// `LirOp::Latch`), which clears it: bits that start at 1 are stored
/// inverted, so the reset gives each bit its start value.
fn replace_register_with_latches(
    lir: &mut Lir,
    idx: usize,
    stages: &[(LirSignalId, &str)],
    rst: Option<LirSignalId>,
) {
    let q = lir.nodes[idx].output;
    let d = lir.nodes[idx].inputs[0];
    let path = lir.nodes[idx].path.clone();
    let width = lir.signals[q.0 as usize].width;
    let mask = if width >= 64 {
        u64::MAX
    } else {
        (1u64 << width) - 1
    };
    let init = lir.signals[q.0 as usize].initial.unwrap_or(0) & mask;
    let name = lir.signals[q.0 as usize].name.clone();
    let constant = |lir: &mut Lir, suffix: &str| {
        let c = lir.add_signal(format!("{name}__{suffix}"), width);
        lir.add_node(
            LirOp::Constant { width, value: init },
            vec![],
            c,
            format!("{path}.{suffix}"),
        );
        c
    };
    let mut data = if init != 0 {
        let c = constant(lir, "init_d");
        let x = lir.add_signal(format!("{name}__d_stored"), width);
        lir.add_node(
            LirOp::Xor { width },
            vec![d, c],
            x,
            format!("{path}.d_stored"),
        );
        x
    } else {
        d
    };
    for (k, &(enable, stage)) in stages.iter().enumerate() {
        let last = k + 1 == stages.len();
        let out = if last && init == 0 {
            q
        } else {
            lir.add_signal(format!("{name}__{stage}"), width)
        };
        if k == 0 {
            // The register's node becomes the first latch
            let node = &mut lir.nodes[idx];
            node.op = LirOp::Latch { width };
            node.inputs = [enable, data].into_iter().chain(rst).collect();
            node.output = out;
            node.clock = None;
            node.reset = None;
            node.path = format!("{path}.{stage}");
            lir.signals[out.0 as usize].driver = Some(LirNodeId(idx as u32));
        } else {
            lir.add_node(
                LirOp::Latch { width },
                [enable, data].into_iter().chain(rst).collect(),
                out,
                format!("{path}.{stage}"),
            );
        }
        data = out;
    }
    if init != 0 {
        let c = constant(lir, "init_q");
        lir.add_node(LirOp::Xor { width }, vec![data, c], q, format!("{path}.q"));
    }
}

/// Give the registers clocked by `go` the asynchronous reset `rst`, to
/// their start values (the power-up values the source gives them; 0 where
/// it gives none). A register that has an asynchronous reset already takes
/// either; a synchronous reset becomes logic in front of the register. Storage has no defined value at power-up (an ASIC flip-flop, or
/// any flip-flop where the start values come from a reset), so the block's
/// reset sets every bit of its state.
fn reset_registers(lir: &mut Lir, go: LirSignalId, rst: LirSignalId) {
    for idx in 0..lir.nodes.len() {
        if lir.nodes[idx].clock != Some(go) {
            continue;
        }
        let LirOp::Reg {
            width,
            has_reset,
            async_reset,
            ..
        } = lir.nodes[idx].op
        else {
            continue;
        };
        let q = lir.nodes[idx].output;
        if has_reset && !async_reset {
            // A synchronous reset acts only on a step, and no step runs
            // while the block is held in reset: make it part of the data
            // (the register loads its reset value on a step that sees it),
            // and give the register the block's reset below
            fold_sync_reset(lir, idx);
        }
        let LirOp::Reg {
            has_enable,
            has_reset,
            ..
        } = lir.nodes[idx].op
        else {
            continue;
        };
        if has_reset {
            let Some(old) = lir.nodes[idx].reset else {
                continue;
            };
            let path = lir.nodes[idx].path.clone();
            let name = lir.signals[q.0 as usize].name.clone();
            let either = lir.add_signal(format!("{name}__rst_any"), 1);
            lir.add_node(
                LirOp::Or { width: 1 },
                vec![old, rst],
                either,
                format!("{path}.rst_any"),
            );
            lir.nodes[idx].reset = Some(either);
            continue;
        }
        let mask = if width >= 64 {
            u64::MAX
        } else {
            (1u64 << width) - 1
        };
        let init = lir.signals[q.0 as usize].initial.unwrap_or(0) & mask;
        let node = &mut lir.nodes[idx];
        node.op = LirOp::Reg {
            width,
            has_enable,
            has_reset: true,
            async_reset: true,
            reset_value: Some(init),
        };
        node.reset = Some(rst);
    }
}

/// Turn the synchronous reset of register node `idx` into logic in front
/// of it: the data is the reset value while the reset is asserted, and a
/// register with an enable also loads while it is. The register is left with
/// no reset.
fn fold_sync_reset(lir: &mut Lir, idx: usize) {
    let LirOp::Reg {
        width,
        has_enable,
        reset_value,
        ..
    } = lir.nodes[idx].op
    else {
        return;
    };
    let Some(srst) = lir.nodes[idx].reset else {
        return;
    };
    let path = lir.nodes[idx].path.clone();
    let name = lir.signals[lir.nodes[idx].output.0 as usize].name.clone();
    let value = lir.add_signal(format!("{name}__srst_value"), width);
    lir.add_node(
        LirOp::Constant {
            width,
            value: reset_value.unwrap_or(0),
        },
        Vec::new(),
        value,
        format!("{path}.srst_value"),
    );
    let d = lir.nodes[idx].inputs[0];
    let data = lir.add_signal(format!("{name}__srst_d"), width);
    lir.add_node(
        LirOp::Mux2 { width },
        vec![srst, d, value],
        data,
        format!("{path}.srst_d"),
    );
    lir.nodes[idx].inputs[0] = data;
    if has_enable {
        if let Some(&en) = lir.nodes[idx].inputs.get(1) {
            let load = lir.add_signal(format!("{name}__srst_en"), 1);
            lir.add_node(
                LirOp::Or { width: 1 },
                vec![en, srst],
                load,
                format!("{path}.srst_en"),
            );
            lir.nodes[idx].inputs[1] = load;
        }
    }
    let node = &mut lir.nodes[idx];
    node.op = LirOp::Reg {
        width,
        has_enable,
        has_reset: false,
        async_reset: false,
        reset_value,
    };
    node.reset = None;
}

/// The registers among `regs` (node indices) whose outputs reach, through
/// logic, an input of a state-holding node of the block (another register,
/// a latch, a memory), of something clocked by `go`, or of a child instance
/// (`child_inputs`, by signal name: its insides are not visible here, and
/// its outputs may come back to the block's state)
fn registers_feeding_state(
    lir: &Lir,
    regs: &[usize],
    go: LirSignalId,
    child_inputs: &[String],
) -> std::collections::HashSet<usize> {
    use std::collections::{HashMap, HashSet};
    let mut readers: HashMap<LirSignalId, Vec<usize>> = HashMap::new();
    for (i, node) in lir.nodes.iter().enumerate() {
        for &input in &node.inputs {
            readers.entry(input).or_default().push(i);
        }
    }
    let holds_state = |node: &LirNode| node.op.is_sequential() || node.clock == Some(go);
    let to_child: Option<HashSet<LirSignalId>> = child_inputs
        .iter()
        .map(|name| lir.get_signal(name).map(|s| s.id))
        .collect();
    // A child reads something not found here: assume every register may
    // reach it
    let Some(to_child) = to_child else {
        return regs.iter().copied().collect();
    };
    let mut result = HashSet::new();
    for &idx in regs {
        let mut seen: HashSet<LirSignalId> = HashSet::new();
        let mut stack = vec![lir.nodes[idx].output];
        'walk: while let Some(signal) = stack.pop() {
            if !seen.insert(signal) {
                continue;
            }
            if to_child.contains(&signal) {
                result.insert(idx);
                break 'walk;
            }
            for &reader in readers.get(&signal).map_or(&[][..], |v| v.as_slice()) {
                let node = &lir.nodes[reader];
                if holds_state(node) {
                    result.insert(idx);
                    break 'walk;
                }
                stack.push(node.output);
            }
        }
    }
    result
}

/// The pulse `go & !pulse_end` with `pulse_end = go & delay(go)` (see
/// [`expand_to_ncl_bridged_with`]); returns `(pulse_end, pulse)`
fn make_pulse(lir: &mut Lir, go: LirSignalId) -> (LirSignalId, LirSignalId) {
    let pulse_end = lir.add_signal("__ncl_pulse_end".to_string(), 1);
    lir.add_node(
        LirOp::NclMatchedDelay { width: 1 },
        vec![go],
        pulse_end,
        crate::ncl_bundle::PULSE_END_PATH.to_string(),
    );
    let not_end = lir.add_signal("__ncl_pulse_end_n".to_string(), 1);
    lir.add_node(
        LirOp::Not { width: 1 },
        vec![pulse_end],
        not_end,
        "ncl_bundle.pulse_end_n".to_string(),
    );
    let pulse = lir.add_signal("__ncl_pulse".to_string(), 1);
    lir.add_node(
        LirOp::And { width: 1 },
        vec![go, not_end],
        pulse,
        crate::ncl_bundle::PULSE_PATH.to_string(),
    );
    (pulse_end, pulse)
}

/// Check the step conditions of every self-timed async block in `hier_lir`
/// (see [`step_condition_errors`]); one message per offending signal. The
/// design is flattened first, so that a condition computed by an async
/// child coalesced into the block is followed into it.
pub fn check_step_conditions(hier_lir: &crate::HierarchicalMirToLirResult) -> Vec<String> {
    use skalp_frontend::ncl_streams::NCL_READY_SIGNAL;
    let blocks: Vec<(&String, &str)> = hier_lir
        .instances
        .iter()
        .filter(|(_, inst)| {
            inst.is_async
                && inst
                    .lir_result
                    .lir
                    .get_signal(NCL_READY_SIGNAL)
                    .is_some_and(|s| s.driver.is_some())
        })
        .map(|(path, inst)| (path, inst.module_name.as_str()))
        .collect();
    if blocks.is_empty() {
        return Vec::new();
    }
    let flat = hier_lir.flatten();
    blocks
        .into_iter()
        .flat_map(|(path, module)| step_condition_errors(&flat, path, module))
        .collect()
}

/// Whether a self-timed block's next step uses each channel is decided by
/// the conditions around its `send`/`recv` calls (`__ncl_ready`,
/// `skalp_frontend::ncl_streams`). The step latch reads that signal at any
/// moment, not at a clock edge, so it must only change when the block's own
/// strobe or a channel's phase bit does: the conditions may read the
/// registers and memories of the block (and of async children coalesced
/// into it), constants, the phase bits of its streams and what its arbiters
/// took (a stream's value through its grant, `LirOp::NclTake`), nothing
/// else. A
/// data port, the parent's run request or anything else from outside can
/// change at any time (a stream's value even changes while the sender
/// writes it), and the step latch would see a glitch as a ready channel.
///
/// `flat` is the flattened design, `path` the block's instance path and
/// `module` its entity. Returns one message per signal from outside the
/// block that the conditions read.
pub fn step_condition_errors(flat: &Lir, path: &str, module: &str) -> Vec<String> {
    use skalp_frontend::ncl_streams::{
        NCL_ARBITER_PREFIX, NCL_READY_SIGNAL, STREAM_ACK_SUFFIX, STREAM_REQ_SUFFIX,
    };
    use std::collections::{BTreeSet, HashMap, HashSet};
    let prefix = format!("{path}.");
    let take_prefix = format!("{prefix}{}_", skalp_frontend::ncl_streams::NCL_TAKE_PREFIX);
    let Some(ready) = flat.get_signal(&format!("{prefix}{NCL_READY_SIGNAL}")) else {
        return Vec::new();
    };
    let phase = |name: &str| name.ends_with(STREAM_REQ_SUFFIX) || name.ends_with(STREAM_ACK_SUFFIX);
    // Flattening does not keep `LirSignal::driver`: index the drivers here
    let drivers: HashMap<LirSignalId, &LirNode> =
        flat.nodes.iter().map(|n| (n.output, n)).collect();
    let mut outside: BTreeSet<String> = BTreeSet::new();
    let mut seen: HashSet<LirSignalId> = HashSet::new();
    let mut stack = vec![ready.id];
    while let Some(id) = stack.pop() {
        if !seen.insert(id) {
            continue;
        }
        let signal = &flat.signals[id.0 as usize];
        // What an arbiter took (`LirOp::NclTake`): the stream's value gated
        // by its arm's grant changes only when the grant does, since the
        // sender holds the value still while the grant can be high
        if signal.name.starts_with(&take_prefix) {
            if let Some(grant) = flat.get_signal(&format!("{}_gnt", signal.name)) {
                stack.push(grant.id);
                continue;
            }
        }
        match drivers.get(&id) {
            Some(node) => {
                if !node.path.starts_with(&prefix) {
                    // Crossing into the block: only a stream's phase bit
                    if !phase(&signal.name) {
                        outside.insert(signal.name.clone());
                    }
                    continue;
                }
                // State of the block: changes only when its strobe rises
                if node.clock.is_some() {
                    continue;
                }
                stack.extend(node.inputs.iter().copied());
            }
            // An arbiter's grant, before synthesis gives it its
            // mutual-exclusion element: decided from its requests
            None if signal
                .name
                .starts_with(&format!("{prefix}{NCL_ARBITER_PREFIX}"))
                && signal.name.ends_with("_gnt") =>
            {
                let req = format!("{}_req", signal.name.trim_end_matches("_gnt"));
                stack.extend(flat.get_signal(&req).map(|s| s.id));
            }
            None if phase(&signal.name) => {}
            None => {
                outside.insert(signal.name.clone());
            }
        }
    }
    outside
        .into_iter()
        .map(|name| {
            format!(
                "async block `{module}` ({path}): whether its next step sends or receives depends on `{name}`, from outside the block; send/recv conditions may only read the block's own registers (anything else can change at any time, and the block would see the change as a ready channel)"
            )
        })
        .collect()
}

/// The signals of instance `path` that its child instances read: the
/// parent signal each child input port is connected to
fn child_inputs(hier_lir: &crate::HierarchicalMirToLirResult, path: &str) -> Vec<String> {
    use crate::mir_to_lir::PortConnectionInfo;
    let mut names = Vec::new();
    for child in hier_lir.hierarchy.get(path).into_iter().flatten() {
        let Some(inst) = hier_lir.instances.get(child) else {
            continue;
        };
        let lir = &inst.lir_result.lir;
        for &input in &lir.inputs {
            let port = &lir.signals[input.0 as usize].name;
            match inst.port_connections.get(port) {
                Some(PortConnectionInfo::Signal(name))
                | Some(PortConnectionInfo::Range(name, _, _))
                | Some(PortConnectionInfo::BitSelect(name, _)) => names.push(name.clone()),
                // Driven by a constant, or by another child's output (which
                // the walk reaches through that child's own inputs)
                Some(PortConnectionInfo::Constant(_))
                | Some(PortConnectionInfo::InstancePort(..)) => {}
                // Not connected: nothing of the block reaches it
                None => {}
            }
        }
    }
    names
}

/// An async block whose step strobe stops clocking anything once its
/// registers become latches (see [`latch_candidates`])
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct LatchCandidate {
    /// Instance path of the block
    pub path: String,
    /// Latch bits it would take (two per register bit for a master-slave
    /// pair)
    pub latch_bits: u64,
}

/// The async blocks that would need no clock-network entry for their step
/// strobe if their registers were kept as `state` latches, fewest latch
/// bits first (ties by path). A block stays off the list when anything
/// would still be clocked by its strobe: registers with an enable or a
/// reset, memories, or the registers of coalesced child blocks.
///
/// A device whose flip-flop clock pins are reachable only from its clock
/// network has room there for a limited number of strobes. Moving the
/// smallest blocks to latches first keeps flip-flops, which are cheaper in
/// energy and delay on such a device, where they hold the most state.
pub fn latch_candidates(
    hier_lir: &crate::HierarchicalMirToLirResult,
    state: AsyncState,
) -> Vec<LatchCandidate> {
    if state == AsyncState::FlipFlop {
        return Vec::new();
    }
    let latched = apply_boundary_ncl_to_hierarchy(
        hier_lir,
        &NclConfig {
            async_state: state,
            latch_blocks: None,
            registered_wants: false,
            ..NclConfig::default()
        },
    );
    let mut candidates: Vec<LatchCandidate> = latched
        .instances
        .iter()
        .filter_map(|(path, inst)| {
            let lir = &inst.lir_result.lir;
            let go = lir.get_signal(crate::mir_to_lir::NCL_GO_SIGNAL)?.id;
            let mut bits = 0u64;
            for node in &lir.nodes {
                if node.clock == Some(go) {
                    return None;
                }
                if let LirOp::Latch { width } = node.op {
                    bits += u64::from(width);
                }
            }
            // A block whose coalesced children have registers keeps its
            // own as flip-flops too, so it never gets here
            (bits > 0).then(|| LatchCandidate {
                path: path.clone(),
                latch_bits: bits,
            })
        })
        .collect();
    candidates.sort_by(|a, b| {
        a.latch_bits
            .cmp(&b.latch_bits)
            .then_with(|| a.path.cmp(&b.path))
    });
    candidates
}

/// Apply boundary-only NCL to async modules in a hierarchical LIR result.
///
/// Uses approach 3 for NCL boundary detection:
/// - Sibling async modules (same parent, connected) → NCL boundaries between them
/// - Parent-child async modules (one contains the other) → coalesce, no internal NCL
///
/// The rule is: only add NCL boundary when parent is sync (or at top level).
/// This way, async modules inside an async parent are coalesced together.
///
/// Respects override attributes:
/// - `NclBoundaryMode::ForceBoundary` - always add NCL boundary
/// - `NclBoundaryMode::ForceCoalesce` - never add NCL boundary (even if parent is sync)
pub fn apply_boundary_ncl_to_hierarchy(
    hier_lir: &crate::HierarchicalMirToLirResult,
    config: &NclConfig,
) -> crate::HierarchicalMirToLirResult {
    use crate::mir_to_lir::PortConnectionInfo;
    use crate::{HierarchicalMirToLirResult, InstanceLirResult, MirToLirResult};
    use skalp_mir::NclBoundaryMode;

    // Build child -> parent reverse mapping
    // Sort keys for deterministic iteration order (HashMap order is non-deterministic)
    let mut child_to_parent: IndexMap<&str, &str> = IndexMap::new();
    let mut sorted_hierarchy_keys: Vec<_> = hier_lir.hierarchy.keys().collect();
    sorted_hierarchy_keys.sort();
    for parent in sorted_hierarchy_keys {
        let children = hier_lir.hierarchy.get(parent).unwrap();
        for child in children {
            child_to_parent.insert(child.as_str(), parent.as_str());
        }
    }

    // Helper: check if parent instance is async
    let parent_is_async = |path: &str| -> bool {
        if let Some(parent_path) = child_to_parent.get(path) {
            if let Some(parent_inst) = hier_lir.instances.get(*parent_path) {
                return parent_inst.is_async;
            }
        }
        false // No parent or parent not found → treat as sync parent
    };

    // Async instances inside an async parent coalesce into the parent's
    // block: their `on()` registers are clocked by the parent's `go` strobe.
    // `go_users`: instances whose block needs that strobe, for their own
    // registers or for those of coalesced descendants.
    let coalesces = |path: &str, inst: &InstanceLirResult| -> bool {
        inst.is_async
            && parent_is_async(path)
            && inst.ncl_boundary_mode != Some(NclBoundaryMode::ForceBoundary)
    };
    let mut go_users: std::collections::HashSet<String> = hier_lir
        .instances
        .iter()
        .filter(|(_, inst)| {
            inst.is_async
                && inst
                    .lir_result
                    .lir
                    .get_signal(crate::mir_to_lir::NCL_GO_SIGNAL)
                    .is_some_and(|s| s.driver.is_none())
        })
        .map(|(path, _)| path.clone())
        .collect();
    // Deepest first, so a user's parent is added before its own parent is checked
    let mut by_depth: Vec<&String> = hier_lir.instances.keys().collect();
    by_depth.sort_by_key(|p| std::cmp::Reverse(p.matches('.').count()));
    for path in by_depth {
        let inst = &hier_lir.instances[path];
        if go_users.contains(path) && coalesces(path, inst) {
            if let Some(parent) = child_to_parent.get(path.as_str()) {
                go_users.insert((*parent).to_string());
            }
        }
    }
    // Whether a coalesced child of `path` uses the strobe
    let children_use_go = |path: &str| -> bool {
        hier_lir.hierarchy.get(path).is_some_and(|children| {
            children.iter().any(|c| {
                go_users.contains(c)
                    && hier_lir
                        .instances
                        .get(c)
                        .is_some_and(|inst| coalesces(c, inst))
            })
        })
    };

    let mut new_instances = IndexMap::new();

    // Track which instances got NCL boundary applied, so we can update children's port_connections
    let mut ncl_boundary_instances: Vec<String> = Vec::new();

    // Sort instance paths for deterministic iteration order
    let mut sorted_instance_paths: Vec<_> = hier_lir.instances.keys().collect();
    sorted_instance_paths.sort();

    for path in sorted_instance_paths {
        let instance = hier_lir.instances.get(path).unwrap();
        // Determine if this instance needs NCL boundary
        let needs_ncl_boundary = if let Some(mode) = instance.ncl_boundary_mode {
            // Override specified - respect it
            match mode {
                NclBoundaryMode::ForceBoundary => {
                    trace!("🔧 NCL override: '{}' forced to have boundary", path);
                    true
                }
                NclBoundaryMode::ForceCoalesce => {
                    trace!(
                        "🔧 NCL override: '{}' forced to coalesce (no boundary)",
                        path
                    );
                    false
                }
            }
        } else {
            // Automatic detection (approach 3):
            // NCL boundary only if: async AND parent is sync (or no parent)
            instance.is_async && !parent_is_async(path)
        };

        // Under a clocked parent the instance is driven through its
        // `ncl_req`/`ncl_ack` handshake (bundled data, single-rail ports);
        // the top of the design keeps dual-rail ports.
        let bridged = needs_ncl_boundary
            && instance.is_async
            && child_to_parent.contains_key(path.as_str())
            && !parent_is_async(path);

        if bridged {
            let async_state = match &config.latch_blocks {
                Some(blocks) if !blocks.contains(path.as_str()) => AsyncState::FlipFlop,
                _ => config.async_state,
            };
            let ncl_result = expand_to_ncl_bridged_with(
                &instance.lir_result.lir,
                children_use_go(path),
                &child_inputs(hier_lir, path),
                async_state,
                config.registered_wants,
            );
            new_instances.insert(
                path.clone(),
                InstanceLirResult {
                    module_name: instance.module_name.clone(),
                    lir_result: MirToLirResult {
                        lir: ncl_result.lir,
                        stats: instance.lir_result.stats.clone(),
                        warnings: instance.lir_result.warnings.clone(),
                        compiled_ip_path: instance.lir_result.compiled_ip_path.clone(),
                        blackbox_info: instance.lir_result.blackbox_info.clone(),
                    },
                    port_connections: instance.port_connections.clone(),
                    children: instance.children.clone(),
                    is_async: instance.is_async,
                    ncl_boundary_mode: instance.ncl_boundary_mode,
                },
            );
        } else if needs_ncl_boundary {
            ncl_boundary_instances.push(path.clone());

            // Apply boundary NCL
            let ncl_result = expand_to_ncl_boundary(&instance.lir_result.lir, config);
            trace!(
                "⚡ NCL boundary for '{}': {} -> {} signals, {} -> {} nodes (parent is sync)",
                path,
                instance.lir_result.lir.signals.len(),
                ncl_result.lir.signals.len(),
                instance.lir_result.lir.nodes.len(),
                ncl_result.lir.nodes.len()
            );

            let new_lir_result = MirToLirResult {
                lir: ncl_result.lir,
                stats: instance.lir_result.stats.clone(),
                warnings: instance.lir_result.warnings.clone(),
                compiled_ip_path: instance.lir_result.compiled_ip_path.clone(),
                blackbox_info: instance.lir_result.blackbox_info.clone(),
            };

            new_instances.insert(
                path.clone(),
                InstanceLirResult {
                    module_name: instance.module_name.clone(),
                    lir_result: new_lir_result,
                    port_connections: instance.port_connections.clone(),
                    children: instance.children.clone(),
                    is_async: instance.is_async,
                    ncl_boundary_mode: instance.ncl_boundary_mode,
                },
            );
        } else {
            // Coalesce - keep as single-rail (no NCL boundary)
            if instance.is_async {
                trace!(
                    "🔗 NCL coalesce '{}': keeping single-rail (parent is async)",
                    path
                );
            }
            let mut lir = instance.lir_result.lir.clone();
            let mut port_connections = instance.port_connections.clone();
            if go_users.contains(path) && coalesces(path, instance) {
                // Take the parent's strobe through a port named after it
                let go_name = crate::mir_to_lir::NCL_GO_SIGNAL;
                let go = match lir.get_signal(go_name) {
                    Some(signal) => signal.id,
                    None => lir.add_signal(go_name.to_string(), 1),
                };
                if !lir.inputs.contains(&go) {
                    lir.inputs.push(go);
                }
                port_connections.insert(
                    go_name.to_string(),
                    PortConnectionInfo::Signal(go_name.to_string()),
                );
            }
            new_instances.insert(
                path.clone(),
                InstanceLirResult {
                    module_name: instance.module_name.clone(),
                    lir_result: MirToLirResult {
                        lir,
                        stats: instance.lir_result.stats.clone(),
                        warnings: instance.lir_result.warnings.clone(),
                        compiled_ip_path: instance.lir_result.compiled_ip_path.clone(),
                        blackbox_info: instance.lir_result.blackbox_info.clone(),
                    },
                    port_connections,
                    children: instance.children.clone(),
                    is_async: instance.is_async,
                    ncl_boundary_mode: instance.ncl_boundary_mode,
                },
            );
        }
    }

    // Post-process: when a parent instance got NCL boundary applied, its internal
    // signal names change (inputs: X → X_dec, outputs: X → X_sr). Children's
    // port_connections reference the OLD names, so we need to update them.
    for parent_path in &ncl_boundary_instances {
        // Get the ORIGINAL (pre-NCL) parent LIR to identify input/output port names
        let original_parent = hier_lir.instances.get(parent_path).unwrap();
        let original_lir = &original_parent.lir_result.lir;

        let input_names: std::collections::HashSet<String> = original_lir
            .inputs
            .iter()
            .map(|&id| original_lir.signals[id.0 as usize].name.clone())
            .collect();
        let output_names: std::collections::HashSet<String> = original_lir
            .outputs
            .iter()
            .map(|&id| original_lir.signals[id.0 as usize].name.clone())
            .collect();

        // Update each child's port_connections
        if let Some(children) = hier_lir.hierarchy.get(parent_path) {
            for child_path in children {
                if let Some(child) = new_instances.get_mut(child_path) {
                    for (_port_name, conn) in child.port_connections.iter_mut() {
                        let signal_name = match conn {
                            PortConnectionInfo::Signal(ref mut name) => Some(name),
                            PortConnectionInfo::Range(ref mut name, _, _) => Some(name),
                            PortConnectionInfo::BitSelect(ref mut name, _) => Some(name),
                            _ => None,
                        };
                        if let Some(name) = signal_name {
                            if input_names.contains(name.as_str()) {
                                // Decoded input signals: named {name}_dec in NCL LIR.
                                // Bug B promotes them to outputs, so the tech mapper
                                // renames __phys_{name}_dec → {name}_dec.
                                *name = format!("{}_dec", name);
                            } else if output_names.contains(name.as_str()) {
                                *name = format!("{}_sr", name);
                            }
                        }
                    }
                }
            }
        }
    }

    HierarchicalMirToLirResult {
        instances: new_instances,
        top_module: hier_lir.top_module.clone(),
        hierarchy: hier_lir.hierarchy.clone(),
        retime_regions: hier_lir.retime_regions.clone(),
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn test_ncl_config_default() {
        let config = NclConfig::default();
        assert!(config.use_weak_completion);
        assert!(config.completion_tree_depth.is_none());
        assert!(config.generate_null_wavefront);
    }

    #[test]
    fn test_dual_rail_creation() {
        let config = NclConfig::default();
        let mut expander = NclExpander::new("test", config);

        let original = LirSignal {
            id: LirSignalId(0),
            name: "data".to_string(),
            width: 8,
            driver: None,
            is_input: true,
            is_output: false,
            is_detection: false,
            ncl_info: None,
            initial: None,
            timing_exception: None,
            is_clock: false,
            clock_hz: None,
        };

        let pair = expander.create_dual_rail(&original);

        // Check that two signals were created
        assert_eq!(expander.lir.signals.len(), 2);
        assert_eq!(expander.lir.signals[pair.t.0 as usize].name, "data_t");
        assert_eq!(expander.lir.signals[pair.f.0 as usize].name, "data_f");
        assert_eq!(expander.lir.signals[pair.t.0 as usize].width, 8);
        assert_eq!(expander.lir.signals[pair.f.0 as usize].width, 8);
    }

    #[test]
    fn test_expand_simple_and() {
        let config = NclConfig::default();
        let mut expander = NclExpander::new("test", config);

        // Create two input signals
        let a = DualRailPair {
            t: expander.alloc_signal("a_t".to_string(), 1),
            f: expander.alloc_signal("a_f".to_string(), 1),
        };
        let b = DualRailPair {
            t: expander.alloc_signal("b_t".to_string(), 1),
            f: expander.alloc_signal("b_f".to_string(), 1),
        };
        // Create destination signals
        let dest = DualRailPair {
            t: expander.alloc_signal("out_t".to_string(), 1),
            f: expander.alloc_signal("out_f".to_string(), 1),
        };

        expander.expand_and(a, b, dest, 1);

        // Check that two nodes were created (Th22 for t, Th12 for f)
        assert_eq!(expander.lir.nodes.len(), 2);
        assert!(matches!(expander.lir.nodes[0].op, LirOp::Th22 { width: 1 }));
        assert!(matches!(expander.lir.nodes[1].op, LirOp::Th12 { width: 1 }));
    }

    #[test]
    fn test_expand_not_swaps_rails() {
        let config = NclConfig::default();
        let mut expander = NclExpander::new("test", config);

        let a = DualRailPair {
            t: expander.alloc_signal("a_t".to_string(), 1),
            f: expander.alloc_signal("a_f".to_string(), 1),
        };
        // Create destination signals
        let dest = DualRailPair {
            t: expander.alloc_signal("out_t".to_string(), 1),
            f: expander.alloc_signal("out_f".to_string(), 1),
        };

        expander.expand_not(a, dest, 1);

        // NOT should create two buffer nodes that swap the rails
        assert_eq!(expander.lir.nodes.len(), 2);
        assert!(matches!(expander.lir.nodes[0].op, LirOp::Buf { width: 1 }));
        assert!(matches!(expander.lir.nodes[1].op, LirOp::Buf { width: 1 }));
        // First buffer: a.f -> dest.t
        assert_eq!(expander.lir.nodes[0].inputs[0], a.f);
        assert_eq!(expander.lir.nodes[0].output, dest.t);
        // Second buffer: a.t -> dest.f
        assert_eq!(expander.lir.nodes[1].inputs[0], a.t);
        assert_eq!(expander.lir.nodes[1].output, dest.f);
    }

    #[test]
    fn test_completion_detection() {
        let config = NclConfig::default();
        let mut expander = NclExpander::new("test", config);

        let signals = vec![
            DualRailPair {
                t: expander.alloc_signal("sig0_t".to_string(), 1),
                f: expander.alloc_signal("sig0_f".to_string(), 1),
            },
            DualRailPair {
                t: expander.alloc_signal("sig1_t".to_string(), 1),
                f: expander.alloc_signal("sig1_f".to_string(), 1),
            },
        ];

        let completion = expander.create_completion(&signals);

        // Check that completion signal was created
        assert!(expander.lir.signals[completion.0 as usize]
            .name
            .contains("completion"));
        assert_eq!(expander.lir.signals[completion.0 as usize].width, 1);

        // Check that completion node was created
        assert_eq!(expander.lir.nodes.len(), 1);
        assert!(matches!(
            expander.lir.nodes[0].op,
            LirOp::NclComplete { width: 2 }
        ));
    }

    /// End-to-end test: build simple AND gate → boundary NCL expand → tech map → validate netlist
    /// Pulsed latches: a register feeding the block's own state (an
    /// accumulator) gets a slave; one whose output only leaves the block
    /// keeps a single latch
    #[test]
    fn pulsed_latches_get_slaves_only_where_they_feed_state() {
        let mut lir = crate::lir::Lir::new("pulse".to_string());
        let go = lir.add_input("go".to_string(), 1);
        let a = lir.add_input("a".to_string(), 4);
        let out = lir.add_output("out".to_string(), 4);
        let acc = lir.add_signal("acc".to_string(), 4);
        let sum = lir.add_signal("sum".to_string(), 4);
        let reg = |op_width| LirOp::Reg {
            width: op_width,
            has_enable: false,
            has_reset: false,
            async_reset: false,
            reset_value: None,
        };
        lir.add_node(
            LirOp::Add {
                width: 4,
                has_carry: false,
                const_b: None,
            },
            vec![acc, a],
            sum,
            "add".into(),
        );
        lir.add_node(reg(4), vec![sum], acc, "acc_reg".into());
        let acc_reg = lir.nodes.len() - 1;
        lir.add_node(reg(4), vec![a], out, "out_reg".into());
        let out_reg = lir.nodes.len() - 1;
        for idx in [acc_reg, out_reg] {
            lir.nodes[idx].clock = Some(go);
        }

        let strobe = latch_registers(&mut lir, go, None, &[], AsyncState::PulseLatch);
        let latches = |prefix: &str| -> Vec<String> {
            lir.nodes
                .iter()
                .filter(|n| matches!(n.op, LirOp::Latch { .. }) && n.path.starts_with(prefix))
                .map(|n| n.path.clone())
                .collect()
        };
        assert_eq!(latches("acc_reg"), ["acc_reg.master", "acc_reg.slave"]);
        assert_eq!(latches("out_reg"), ["out_reg.latch"]);
        // `done` follows the slaves' enable
        let strobe = strobe.expect("registers turned into latches");
        assert_eq!(lir.signals[strobe.0 as usize].name, "__ncl_slave_open");
        assert!(lir.nodes.iter().all(|n| n.clock.is_none()));
    }

    /// With a reset, every latch of a register takes it, and a bit that
    /// starts at 1 is stored inverted (the reset clears the latches); the
    /// flip-flops left reset asynchronously to their start values
    #[test]
    fn latches_and_registers_take_the_block_reset() {
        let mut lir = crate::lir::Lir::new("rst".to_string());
        let go = lir.add_input("go".to_string(), 1);
        let rst = lir.add_input("ncl_rst".to_string(), 1);
        let a = lir.add_input("a".to_string(), 4);
        let en = lir.add_input("en".to_string(), 1);
        let out = lir.add_output("out".to_string(), 4);
        let kept = lir.add_output("kept".to_string(), 4);
        lir.signals[out.0 as usize].initial = Some(0b0101);
        lir.signals[kept.0 as usize].initial = Some(0b0011);
        let reg = |has_enable| LirOp::Reg {
            width: 4,
            has_enable,
            has_reset: false,
            async_reset: false,
            reset_value: None,
        };
        lir.add_node(reg(false), vec![a], out, "out_reg".into());
        lir.add_node(reg(true), vec![a, en], kept, "kept_reg".into());
        for node in lir.nodes.iter_mut() {
            node.clock = Some(go);
        }

        latch_registers(&mut lir, go, Some(rst), &[], AsyncState::PulseLatch);
        reset_registers(&mut lir, go, rst);

        // The plain register became a reset latch, stored inverted where it
        // starts at 1: q = latch ^ 0b0101
        let latch = lir
            .nodes
            .iter()
            .find(|n| matches!(n.op, LirOp::Latch { .. }))
            .expect("a latch");
        assert_eq!(latch.inputs.len(), 3);
        assert_eq!(latch.inputs[2], rst);
        let q_driver = &lir.nodes[lir.signals[out.0 as usize].driver.unwrap().0 as usize];
        assert!(matches!(q_driver.op, LirOp::Xor { width: 4 }));

        // The register with an enable stays a flip-flop, reset to 0b0011
        let ff = &lir.nodes[lir.signals[kept.0 as usize].driver.unwrap().0 as usize];
        assert_eq!(ff.clock, Some(go));
        assert_eq!(ff.reset, Some(rst));
        assert!(matches!(
            ff.op,
            LirOp::Reg {
                has_enable: true,
                has_reset: true,
                async_reset: true,
                reset_value: Some(0b0011),
                ..
            }
        ));
    }

    /// A register with a synchronous reset loads its reset value on a step
    /// that sees that reset, and takes the block's reset asynchronously, to
    /// its start value
    #[test]
    fn a_synchronous_reset_becomes_data_and_the_block_reset_is_added() {
        let mut lir = crate::lir::Lir::new("srst".to_string());
        let go = lir.add_input("go".to_string(), 1);
        let rst = lir.add_input("ncl_rst".to_string(), 1);
        let clear = lir.add_input("clear".to_string(), 1);
        let a = lir.add_input("a".to_string(), 4);
        let en = lir.add_input("en".to_string(), 1);
        let out = lir.add_output("out".to_string(), 4);
        lir.signals[out.0 as usize].initial = Some(0b1001);
        lir.add_seq_node(
            LirOp::Reg {
                width: 4,
                has_enable: true,
                has_reset: true,
                async_reset: false,
                reset_value: Some(0b0110),
            },
            vec![a, en],
            out,
            "out_reg".into(),
            go,
            Some(clear),
        );

        reset_registers(&mut lir, go, rst);

        let ff = &lir.nodes[lir.signals[out.0 as usize].driver.unwrap().0 as usize];
        assert_eq!(ff.reset, Some(rst));
        assert!(matches!(
            ff.op,
            LirOp::Reg {
                has_enable: true,
                has_reset: true,
                async_reset: true,
                reset_value: Some(0b1001),
                ..
            }
        ));
        // d = clear ? 0b0110 : a, loaded when en or clear
        let mux = &lir.nodes[lir.signals[ff.inputs[0].0 as usize].driver.unwrap().0 as usize];
        assert!(matches!(mux.op, LirOp::Mux2 { width: 4 }));
        assert_eq!(mux.inputs[0], clear);
        assert_eq!(mux.inputs[1], a);
        let value = &lir.nodes[lir.signals[mux.inputs[2].0 as usize].driver.unwrap().0 as usize];
        assert!(matches!(
            value.op,
            LirOp::Constant {
                width: 4,
                value: 0b0110
            }
        ));
        let load = &lir.nodes[lir.signals[ff.inputs[1].0 as usize].driver.unwrap().0 as usize];
        assert!(matches!(load.op, LirOp::Or { width: 1 }));
        assert_eq!(load.inputs, vec![en, clear]);
    }

    /// A register whose value goes into a child instance (a library adder,
    /// say) may come back from it: that register gets a slave too, and so
    /// does every register when a child reads a signal the block lacks
    #[test]
    fn registers_read_by_a_child_instance_feed_state() {
        let mut lir = crate::lir::Lir::new("child".to_string());
        let go = lir.add_input("go".to_string(), 1);
        let a = lir.add_input("a".to_string(), 4);
        let sum = lir.add_input("sum".to_string(), 4); // the child's output
        let out = lir.add_output("out".to_string(), 4);
        let acc = lir.add_signal("acc".to_string(), 4);
        let reg = LirOp::Reg {
            width: 4,
            has_enable: false,
            has_reset: false,
            async_reset: false,
            reset_value: None,
        };
        lir.add_node(reg.clone(), vec![sum], acc, "acc_reg".into());
        lir.add_node(reg, vec![a], out, "out_reg".into());
        for idx in [0, 1] {
            lir.nodes[idx].clock = Some(go);
        }
        let feeding = registers_feeding_state(&lir, &[0, 1], go, &["acc".to_string()]);
        assert_eq!(feeding, [0].into_iter().collect());
        assert!(registers_feeding_state(&lir, &[0, 1], go, &[]).is_empty());
        let all = registers_feeding_state(&lir, &[0, 1], go, &["missing".to_string()]);
        assert_eq!(all, [0, 1].into_iter().collect());
    }

    #[test]
    fn test_ncl_boundary_end_to_end_and_gate() {
        use crate::tech_mapper::synthesize;

        // Step 1: Build a simple 1-bit AND gate in single-rail LIR
        let mut lir = crate::lir::Lir::new("test_and".to_string());
        let a = lir.add_input("a".to_string(), 1);
        let b = lir.add_input("b".to_string(), 1);
        let q = lir.add_output("q".to_string(), 1);
        lir.add_node(
            LirOp::And { width: 1 },
            vec![a, b],
            q,
            "and_gate".to_string(),
        );

        // Step 2: Expand with boundary-only NCL
        let config = NclConfig::default();
        assert!(config.boundary_only); // default is boundary-only
        let ncl_result = expand_to_ncl(&lir, &config);
        let ncl_lir = &ncl_result.lir;

        // Verify: inputs are dual-rail (a_t, a_f, b_t, b_f)
        let input_names: Vec<&str> = ncl_lir
            .inputs
            .iter()
            .map(|&id| ncl_lir.signals[id.0 as usize].name.as_str())
            .collect();
        assert!(
            input_names.contains(&"a_t"),
            "missing a_t input, got: {:?}",
            input_names
        );
        assert!(
            input_names.contains(&"a_f"),
            "missing a_f input, got: {:?}",
            input_names
        );
        assert!(
            input_names.contains(&"b_t"),
            "missing b_t input, got: {:?}",
            input_names
        );
        assert!(
            input_names.contains(&"b_f"),
            "missing b_f input, got: {:?}",
            input_names
        );

        // Verify: outputs are dual-rail (q_t, q_f) + completion
        let output_names: Vec<&str> = ncl_lir
            .outputs
            .iter()
            .map(|&id| ncl_lir.signals[id.0 as usize].name.as_str())
            .collect();
        assert!(
            output_names.contains(&"q_t"),
            "missing q_t output, got: {:?}",
            output_names
        );
        assert!(
            output_names.contains(&"q_f"),
            "missing q_f output, got: {:?}",
            output_names
        );
        assert!(
            output_names.iter().any(|n| n.contains("complete")),
            "missing completion output, got: {:?}",
            output_names
        );

        // Verify: internal AND node is preserved (boundary-only keeps internals single-rail)
        let has_and = ncl_lir
            .nodes
            .iter()
            .any(|n| matches!(n.op, LirOp::And { .. }));
        assert!(
            has_and,
            "boundary-only mode should preserve internal AND gate"
        );

        // Verify: NCL encode/decode nodes exist
        let has_decode = ncl_lir
            .nodes
            .iter()
            .any(|n| matches!(n.op, LirOp::NclDecode { .. }));
        let has_encode = ncl_lir
            .nodes
            .iter()
            .any(|n| matches!(n.op, LirOp::NclEncode { .. }));
        let has_complete = ncl_lir
            .nodes
            .iter()
            .any(|n| matches!(n.op, LirOp::NclComplete { .. }));
        assert!(has_decode, "should have NclDecode nodes at inputs");
        assert!(has_encode, "should have NclEncode nodes at outputs");
        assert!(
            has_complete,
            "should have NclComplete node for completion detection"
        );

        // Step 3: Tech-map to nexus library
        let library =
            crate::tech_library::get_stdlib_library("nexus").expect("nexus library should load");
        let synth_result = synthesize(ncl_lir, &library, crate::synth::SynthPreset::Quick);
        let netlist = &synth_result.netlist;

        // Verify: netlist has cells
        assert!(
            !netlist.cells.is_empty(),
            "netlist should have cells after synthesis"
        );

        // Verify: netlist is marked as NCL
        assert!(netlist.is_ncl, "netlist should be marked as NCL");

        // Step 4: Validate JSON output
        let json = netlist.to_nextpnr_json();
        assert!(
            json.contains("OXIDE_COMB"),
            "JSON should contain OXIDE_COMB cells"
        );

        // Check for reasonable cell count — 1-bit boundary NCL AND should produce:
        // - 2 decode buffers (a, b inputs)
        // - 1 AND gate (internal logic)
        // - 1 encode buffer (q_t)
        // - 1 NOT (q_f)
        // - completion detection tree
        let cell_count = netlist.cells.len();
        assert!(
            cell_count >= 4,
            "expected at least 4 cells, got {}",
            cell_count
        );
        assert!(
            cell_count <= 20,
            "expected at most 20 cells for 1-bit AND, got {}",
            cell_count
        );
    }

    /// End-to-end: XOR gate through full NCL boundary pipeline
    #[test]
    fn test_ncl_boundary_end_to_end_xor_gate() {
        use crate::tech_mapper::synthesize;

        let mut lir = crate::lir::Lir::new("test_xor".to_string());
        let a = lir.add_input("a".to_string(), 1);
        let b = lir.add_input("b".to_string(), 1);
        let q = lir.add_output("q".to_string(), 1);
        lir.add_node(
            LirOp::Xor { width: 1 },
            vec![a, b],
            q,
            "xor_gate".to_string(),
        );

        let config = NclConfig::default();
        let ncl_result = expand_to_ncl(&lir, &config);
        let ncl_lir = &ncl_result.lir;

        // Tech-map to ice40 to verify cross-library support
        let library =
            crate::tech_library::get_stdlib_library("ice40").expect("ice40 library should load");
        let synth_result = synthesize(ncl_lir, &library, crate::synth::SynthPreset::Quick);
        let netlist = &synth_result.netlist;

        assert!(!netlist.cells.is_empty(), "netlist should have cells");
        assert!(netlist.is_ncl, "netlist should be NCL");

        let json = netlist.to_nextpnr_json();
        assert!(
            json.contains("SB_LUT4"),
            "JSON should contain SB_LUT4 cells for ice40"
        );
    }

    /// End-to-end: multi-bit adder through boundary NCL pipeline
    #[test]
    fn test_ncl_boundary_end_to_end_4bit_adder() {
        use crate::tech_mapper::synthesize;

        let mut lir = crate::lir::Lir::new("test_add4".to_string());
        let a = lir.add_input("a".to_string(), 4);
        let b = lir.add_input("b".to_string(), 4);
        let sum = lir.add_output("sum".to_string(), 4);
        lir.add_node(
            LirOp::Add {
                width: 4,
                const_b: None,
                has_carry: false,
            },
            vec![a, b],
            sum,
            "adder".to_string(),
        );

        let config = NclConfig::default();
        let ncl_result = expand_to_ncl(&lir, &config);
        let ncl_lir = &ncl_result.lir;

        // Verify dual-rail ports are 4-bit each
        for &id in &ncl_lir.inputs {
            let sig = &ncl_lir.signals[id.0 as usize];
            assert_eq!(sig.width, 4, "dual-rail input {} should be 4-bit", sig.name);
        }

        // Tech-map to ecp5
        let library =
            crate::tech_library::get_stdlib_library("ecp5").expect("ecp5 library should load");
        let synth_result = synthesize(ncl_lir, &library, crate::synth::SynthPreset::Quick);
        let netlist = &synth_result.netlist;

        assert!(!netlist.cells.is_empty(), "netlist should have cells");
        assert!(netlist.is_ncl, "netlist should be NCL");

        let json = netlist.to_nextpnr_json();
        assert!(
            json.contains("TRELLIS"),
            "JSON should contain TRELLIS cells for ecp5"
        );
    }
}
