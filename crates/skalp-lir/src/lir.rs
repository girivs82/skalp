//! LIR - Low-level Intermediate Representation
//!
//! This module provides the word-level intermediate representation for hardware designs,
//! preserving multi-bit operations for smarter technology mapping.
//!
//! The compilation flow is: HIR → MIR → Lir → TechMapper → GateNetlist → SIR
//!
//! Key types:
//! - `Lir` - Word-level IR preserving multi-bit operations
//! - `LirOp` - Word-level operations (Add, Mux2, Reg, etc.)
//! - `PrimitiveType` - Gate-level primitive types (AND, OR, DFF, etc.)
//! - `PrimitiveId`, `NetId` - Numeric IDs for efficient lookup
//!
//! # Why Word-Level?
//!
//! - Technology libraries may have compound cells (ADDER8, MUX4, AOI22)
//! - Eager decomposition loses information needed for optimal mapping
//! - Decomposition decisions are technology-dependent

use indexmap::IndexMap;
use serde::{Deserialize, Serialize};

// ============================================================================
// IDs
// ============================================================================

/// Primitive ID for unique identification within a design
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Serialize, Deserialize)]
pub struct PrimitiveId(pub u32);

/// Net ID for unique identification within a design
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Serialize, Deserialize)]
pub struct NetId(pub u32);

// ============================================================================
// Primitive Types
// ============================================================================

/// Extended gate types for technology-independent synthesis and fault simulation.
///
/// These primitives cover all basic digital logic elements needed for
/// gate-level simulation without requiring external foundry PDKs.
#[derive(Debug, Clone, PartialEq, Eq, Hash, Serialize, Deserialize)]
pub enum PrimitiveType {
    // === Combinational Logic ===
    /// N-input AND gate
    And { inputs: u8 },
    /// N-input OR gate
    Or { inputs: u8 },
    /// N-input NAND gate
    Nand { inputs: u8 },
    /// N-input NOR gate
    Nor { inputs: u8 },
    /// 2-input XOR gate
    Xor,
    /// 2-input XNOR gate
    Xnor,
    /// Inverter
    Inv,
    /// Buffer (non-inverting)
    Buf,
    /// Tri-state buffer
    Tribuf {
        /// Enable is active high if true
        enable_active_high: bool,
    },
    /// AND-NOT gate (inputs: [a, b], output: a & ~b)
    AndNot,
    /// OR-NOT gate (inputs: [a, b], output: a | ~b)
    OrNot,
    /// AND-OR-Invert 2-1 (inputs: [a, b, c], output: ~((a & b) | c))
    Aoi21,
    /// AND-OR-Invert 2-2 (inputs: [a, b, c, d], output: ~((a & b) | (c & d)))
    Aoi22,
    /// OR-AND-Invert 2-1 (inputs: [a, b, c], output: ~((a | b) & c))
    Oai21,
    /// OR-AND-Invert 2-2 (inputs: [a, b, c, d], output: ~((a | b) & (c | d)))
    Oai22,
    /// 2:1 Multiplexer (inputs: [sel, d0, d1], output: sel ? d1 : d0)
    Mux2,
    /// 4:1 Multiplexer (inputs: [sel0, sel1, d0, d1, d2, d3])
    Mux4,
    /// N:1 Multiplexer (general case)
    MuxN {
        /// Number of select bits (2^n inputs)
        select_bits: u8,
    },

    // === Sequential Logic ===
    /// D Flip-Flop (rising edge, async active-high reset)
    DffP,
    /// D Flip-Flop (rising edge, async active-low reset)
    DffN,
    /// D Flip-Flop (falling edge triggered)
    DffNeg,
    /// D Flip-Flop with clock enable (inputs: [clk, d, en, rst])
    DffE,
    /// D Flip-Flop with async reset (inputs: [clk, d, rst])
    DffAR,
    /// D Flip-Flop with async set (inputs: [clk, d, set])
    DffAS,
    /// D Flip-Flop with synchronous reset to 0 (inputs: [d])
    /// Reset is handled by the SequentialBlock's reset spec, not a cell input.
    /// On clock edge: if reset active, Q=0; else Q=D.
    DffSR,
    /// D Flip-Flop with scan (inputs: [clk, d, scan_in, scan_en, rst])
    DffScan,
    /// D Latch (level-sensitive, inputs: [en, d])
    Dlatch,
    /// SR Latch (inputs: [s, r])
    SRlatch,

    // === Arithmetic (for accurate FIT estimation) ===
    /// Half adder (inputs: [a, b], outputs: [sum, carry])
    HalfAdder,
    /// Full adder (inputs: [a, b, cin], outputs: [sum, cout])
    FullAdder,
    /// Carry cell for FPGA carry chains (inputs: [i0, i1, ci], output: co)
    /// CO = (I0 & I1) | ((I0 | I1) & CI)
    CarryCell,
    /// Comparator bit (inputs: [a, b, lt_in, eq_in], outputs: [lt_out, eq_out])
    CompBit,

    // === Floating-Point (soft macros for IEEE 754) ===
    /// FP32 addition (inputs: [a[0..31], b[0..31]], outputs: [result[0..31]])
    Fp32Add,
    /// FP32 subtraction (inputs: [a[0..31], b[0..31]], outputs: [result[0..31]])
    Fp32Sub,
    /// FP32 multiplication (inputs: [a[0..31], b[0..31]], outputs: [result[0..31]])
    Fp32Mul,
    /// FP32 division (inputs: [a[0..31], b[0..31]], outputs: [result[0..31]])
    Fp32Div,
    /// FP32 less-than comparison (inputs: [a[0..31], b[0..31]], outputs: [result[0]])
    Fp32Lt,
    /// FP32 greater-than comparison (inputs: [a[0..31], b[0..31]], outputs: [result[0]])
    Fp32Gt,
    /// FP32 less-than-or-equal comparison (inputs: [a[0..31], b[0..31]], outputs: [result[0]])
    Fp32Le,
    /// FP32 greater-than-or-equal comparison (inputs: [a[0..31], b[0..31]], outputs: [result[0]])
    Fp32Ge,

    // === Memory Elements (for SRAM/register file modeling) ===
    /// Single-bit memory cell (higher SEU susceptibility)
    MemCell,
    /// Register file cell
    RegCell,
    /// RAM block (multi-bit synchronous read/write memory)
    /// Inputs: [raddr[0..aw], RCLK, RCLKE, RE, wdata[0..dw], waddr[0..aw], WCLK, WCLKE, WE, ...]
    /// Outputs: [rdata[0..dw]]
    RamBlock {
        /// Number of address bits
        addr_width: u8,
        /// Number of data bits
        data_width: u8,
    },
    /// Write port of a distributed RAM with an asynchronous read port
    /// (`CellFunction::DistRam16x4`). Sequential: on the clock edge with WE
    /// high, `mem[waddr] = wdata`.
    /// Inputs: [wdata[0..dw], waddr[0..aw], WE]; no outputs.
    /// Pairs with the [`PrimitiveType::DistRamRead`] that has the same `ram`.
    DistRamWrite {
        /// Memory this port writes (shared with its read port)
        ram: u32,
        /// Number of address bits
        addr_width: u8,
        /// Number of data bits
        data_width: u8,
    },
    /// Combinational hard multiplier. Inputs: A, then B, then the unused C bus,
    /// then the A and B sign controls; the product comes out first.
    Multiplier {
        /// Bits on the A input
        a_width: u8,
        /// Bits on the B input
        b_width: u8,
        /// Bits of the product
        p_width: u8,
    },
    /// Asynchronous read port of a distributed RAM: `rdata = mem[raddr]`,
    /// combinationally. Inputs: [raddr[0..aw]]; outputs: [rdata[0..dw]].
    DistRamRead {
        /// Memory this port reads (shared with its write port)
        ram: u32,
        /// Number of address bits
        addr_width: u8,
        /// Number of data bits
        data_width: u8,
    },

    // === Special ===
    /// Clock buffer (special timing properties)
    ClkBuf,
    /// Constant driver (outputs constant 0 or 1)
    Constant {
        /// Value to drive
        value: bool,
    },

    // === Programmable Logic (FPGA LUTs) ===
    /// 4-input Look-Up Table (16-bit truth table)
    /// Used in most FPGAs (iCE40, Xilinx 7-series, etc.)
    /// The init value encodes the truth table: output = (init >> input_addr) & 1
    Lut4 {
        /// 16-bit initialization value (truth table)
        init: u16,
    },
    /// 6-input Look-Up Table (64-bit truth table)
    /// Used in larger FPGAs (Xilinx UltraScale, Intel Stratix)
    Lut6 {
        /// 64-bit initialization value (truth table)
        init: u64,
    },
    /// Lattice two-bit carry cell (Nexus `CCU2`, ECP5 `CCU2C`), `INJECT = "NO"`.
    ///
    /// Inputs: [A0, B0, C0, D0, A1, B1, C1, D1, CIN]; outputs: [S0, S1, COUT].
    /// Half `i`: `P = init_i(A, B, C, D)`, `G = init_i[3:0](A, B)`,
    /// `S_i = P ^ c_i`, `c_(i+1) = P ? c_i : G`, with `c_0 = CIN`, `COUT = c_2`.
    Ccu2 {
        /// INIT0: truth table of the low half
        init0: u16,
        /// INIT1: truth table of the high half
        init1: u16,
    },

    // === Power Infrastructure ===
    /// Level shifter for voltage domain crossing
    LevelShifter {
        /// Source voltage domain (stored as mV)
        from_voltage: u16,
        /// Target voltage domain (stored as mV)
        to_voltage: u16,
    },
    /// Isolation cell for power gating
    IsolationCell {
        /// Clamp value when isolated (0, 1, or 2 for hold-last-value)
        clamp_value: u8,
        /// Enable signal is active high if true
        enable_active_high: bool,
    },
    /// Retention flip-flop for state preservation during power-down
    RetentionDff {
        /// Has async reset
        has_reset: bool,
    },
    /// Power switch (header or footer cell)
    PowerSwitch {
        /// True for PMOS header (VDD side), false for NMOS footer (VSS side)
        is_header: bool,
    },
    /// Always-on buffer for control signal routing
    AlwaysOnBuf,

    // === NCL (Null Convention Logic) Threshold Gates ===
    /// TH12: 1-of-2 threshold gate (OR with hysteresis)
    /// Output = 1 when ≥1 of 2 inputs are 1
    /// Output = 0 when all inputs are 0
    /// Otherwise holds previous value
    Th12,
    /// TH22: 2-of-2 threshold gate (Muller C-element)
    /// Output = 1 when all 2 inputs are 1
    /// Output = 0 when all inputs are 0
    /// Otherwise holds previous value
    Th22,
    /// TH13: 1-of-3 threshold gate
    Th13,
    /// TH23: 2-of-3 threshold gate
    Th23,
    /// TH33: 3-of-3 threshold gate
    Th33,
    /// TH14: 1-of-4 threshold gate
    Th14,
    /// TH24: 2-of-4 threshold gate
    Th24,
    /// TH34: 3-of-4 threshold gate
    Th34,
    /// TH44: 4-of-4 threshold gate
    Th44,
    /// THmn: General m-of-n threshold gate
    Thmn {
        /// Threshold value (output = 1 when ≥m inputs are 1)
        m: u8,
        /// Number of inputs
        n: u8,
    },
    /// THmnW: Weighted threshold gate
    /// Output = 1 when weighted sum of inputs ≥ threshold
    ThmnW {
        /// Threshold value
        m: u8,
        /// Number of inputs
        n: u8,
        /// Weights for each input (length must equal n)
        weights: Vec<u8>,
    },
    /// NCL completion detection tree
    /// Detects when all dual-rail signals are in DATA or all are in NULL
    NclCompletion {
        /// Number of dual-rail signals to monitor
        width: u32,
    },
}

impl PrimitiveType {
    /// Returns true if this primitive is sequential (state-holding)
    pub fn is_sequential(&self) -> bool {
        matches!(
            self,
            PrimitiveType::DffP
                | PrimitiveType::DffN
                | PrimitiveType::DffNeg
                | PrimitiveType::DffE
                | PrimitiveType::DffAR
                | PrimitiveType::DffAS
                | PrimitiveType::DffSR
                | PrimitiveType::DffScan
                | PrimitiveType::Dlatch
                | PrimitiveType::SRlatch
                | PrimitiveType::MemCell
                | PrimitiveType::RegCell
                | PrimitiveType::RamBlock { .. }
                | PrimitiveType::DistRamWrite { .. }
                | PrimitiveType::RetentionDff { .. }
                // NCL threshold gates are state-holding (hysteresis behavior)
                | PrimitiveType::Th12
                | PrimitiveType::Th22
                | PrimitiveType::Th13
                | PrimitiveType::Th23
                | PrimitiveType::Th33
                | PrimitiveType::Th14
                | PrimitiveType::Th24
                | PrimitiveType::Th34
                | PrimitiveType::Th44
                | PrimitiveType::Thmn { .. }
                | PrimitiveType::ThmnW { .. }
        )
    }

    /// Returns true if this primitive is power infrastructure
    pub fn is_power_infrastructure(&self) -> bool {
        matches!(
            self,
            PrimitiveType::LevelShifter { .. }
                | PrimitiveType::IsolationCell { .. }
                | PrimitiveType::RetentionDff { .. }
                | PrimitiveType::PowerSwitch { .. }
                | PrimitiveType::AlwaysOnBuf
        )
    }

    /// Returns the number of input pins for this primitive type
    pub fn input_count(&self) -> u8 {
        match self {
            PrimitiveType::And { inputs } => *inputs,
            PrimitiveType::Or { inputs } => *inputs,
            PrimitiveType::Nand { inputs } => *inputs,
            PrimitiveType::Nor { inputs } => *inputs,
            PrimitiveType::Xor => 2,
            PrimitiveType::Xnor => 2,
            PrimitiveType::AndNot => 2,
            PrimitiveType::OrNot => 2,
            PrimitiveType::Aoi21 | PrimitiveType::Oai21 => 3,
            PrimitiveType::Aoi22 | PrimitiveType::Oai22 => 4,
            PrimitiveType::Inv => 1,
            PrimitiveType::Buf => 1,
            PrimitiveType::Tribuf { .. } => 2,
            PrimitiveType::Mux2 => 3,
            PrimitiveType::Mux4 => 6,
            PrimitiveType::MuxN { select_bits } => *select_bits + (1 << *select_bits),
            PrimitiveType::DffP => 3,
            PrimitiveType::DffN => 3,
            PrimitiveType::DffNeg => 3,
            PrimitiveType::DffE => 4,
            PrimitiveType::DffAR => 3,
            PrimitiveType::DffAS => 3,
            PrimitiveType::DffSR => 1, // D input only; reset is block-level
            PrimitiveType::DffScan => 5,
            PrimitiveType::Dlatch => 2,
            PrimitiveType::SRlatch => 2,
            PrimitiveType::HalfAdder => 2,
            PrimitiveType::FullAdder => 3,
            PrimitiveType::CarryCell => 3,
            PrimitiveType::Ccu2 { .. } => 9,
            PrimitiveType::CompBit => 4,
            PrimitiveType::MemCell => 3,
            PrimitiveType::RegCell => 3,
            PrimitiveType::RamBlock {
                addr_width,
                data_width,
            } => {
                // raddr[aw] + RCLK + RCLKE + RE + wdata[dw] + waddr[aw] + WCLK + WCLKE + WE
                *addr_width * 2 + *data_width + 6
            }
            PrimitiveType::DistRamWrite {
                addr_width,
                data_width,
                ..
            } => *data_width + *addr_width + 1,
            PrimitiveType::DistRamRead { addr_width, .. } => *addr_width,
            PrimitiveType::Multiplier {
                a_width, b_width, ..
            } => *a_width + *b_width,
            PrimitiveType::ClkBuf => 1,
            PrimitiveType::Constant { .. } => 0,
            PrimitiveType::Lut4 { .. } => 4,
            PrimitiveType::Lut6 { .. } => 6,
            PrimitiveType::LevelShifter { .. } => 1,
            PrimitiveType::IsolationCell { .. } => 2,
            PrimitiveType::RetentionDff { has_reset } => {
                if *has_reset {
                    5
                } else {
                    4
                }
            }
            PrimitiveType::PowerSwitch { .. } => 1,
            PrimitiveType::AlwaysOnBuf => 1,
            // FP32 operations: 32 bits for A + 32 bits for B = 64 inputs
            PrimitiveType::Fp32Add
            | PrimitiveType::Fp32Sub
            | PrimitiveType::Fp32Mul
            | PrimitiveType::Fp32Div
            | PrimitiveType::Fp32Lt
            | PrimitiveType::Fp32Gt
            | PrimitiveType::Fp32Le
            | PrimitiveType::Fp32Ge => 64,
            // NCL threshold gates
            PrimitiveType::Th12 | PrimitiveType::Th22 => 2,
            PrimitiveType::Th13 | PrimitiveType::Th23 | PrimitiveType::Th33 => 3,
            PrimitiveType::Th14
            | PrimitiveType::Th24
            | PrimitiveType::Th34
            | PrimitiveType::Th44 => 4,
            PrimitiveType::Thmn { n, .. } | PrimitiveType::ThmnW { n, .. } => *n,
            PrimitiveType::NclCompletion { width } => *width as u8 * 2, // 2 rails per logical signal
        }
    }

    /// Returns the number of output pins for this primitive type
    pub fn output_count(&self) -> u8 {
        match self {
            PrimitiveType::HalfAdder => 2,
            PrimitiveType::FullAdder => 2,
            PrimitiveType::Ccu2 { .. } => 3,
            PrimitiveType::CompBit => 2,
            PrimitiveType::RamBlock { data_width, .. } => *data_width,
            PrimitiveType::DistRamWrite { .. } => 0,
            PrimitiveType::DistRamRead { data_width, .. } => *data_width,
            PrimitiveType::Multiplier { p_width, .. } => *p_width,
            PrimitiveType::PowerSwitch { .. } => 0,
            // FP32 arithmetic operations have 32 output bits
            PrimitiveType::Fp32Add
            | PrimitiveType::Fp32Sub
            | PrimitiveType::Fp32Mul
            | PrimitiveType::Fp32Div => 32,
            // FP32 comparisons have 1 output bit
            PrimitiveType::Fp32Lt
            | PrimitiveType::Fp32Gt
            | PrimitiveType::Fp32Le
            | PrimitiveType::Fp32Ge => 1,
            _ => 1,
        }
    }

    /// Returns the technology-independent base FIT rate for this primitive.
    pub fn base_fit(&self) -> f64 {
        match self {
            PrimitiveType::And { .. }
            | PrimitiveType::Or { .. }
            | PrimitiveType::Nand { .. }
            | PrimitiveType::Nor { .. } => 0.1,
            PrimitiveType::Xor | PrimitiveType::Xnor => 0.15,
            PrimitiveType::AndNot | PrimitiveType::OrNot => 0.12,
            PrimitiveType::Aoi21 | PrimitiveType::Oai21 => 0.2,
            PrimitiveType::Aoi22 | PrimitiveType::Oai22 => 0.25,
            PrimitiveType::Inv | PrimitiveType::Buf => 0.05,
            PrimitiveType::Tribuf { .. } => 0.2,
            PrimitiveType::Mux2 => 0.2,
            PrimitiveType::Mux4 => 0.4,
            PrimitiveType::MuxN { select_bits } => 0.2 * (1 << *select_bits) as f64,
            PrimitiveType::DffP
            | PrimitiveType::DffN
            | PrimitiveType::DffNeg
            | PrimitiveType::DffAR
            | PrimitiveType::DffAS
            | PrimitiveType::DffSR => 1.0,
            PrimitiveType::DffE => 1.2,
            PrimitiveType::DffScan => 1.5,
            PrimitiveType::Dlatch | PrimitiveType::SRlatch => 0.8,
            PrimitiveType::HalfAdder => 0.2,
            PrimitiveType::FullAdder => 0.3,
            PrimitiveType::CarryCell => 0.1, // Simpler than full adder
            PrimitiveType::Ccu2 { .. } => 1.2, // two LUT4s + two carry muxes
            PrimitiveType::CompBit => 0.15,
            PrimitiveType::MemCell => 2.0,
            PrimitiveType::RegCell => 1.5,
            PrimitiveType::RamBlock {
                addr_width,
                data_width,
            } => {
                // FIT scales with memory size
                2.0 * (1u64 << *addr_width) as f64 * (*data_width as f64)
            }
            // The storage FIT sits on the write port (it holds the state)
            PrimitiveType::DistRamWrite {
                addr_width,
                data_width,
                ..
            } => 2.0 * (1u64 << *addr_width) as f64 * (*data_width as f64),
            PrimitiveType::DistRamRead { .. } => 0.1,
            PrimitiveType::Multiplier { .. } => 0.4,
            PrimitiveType::ClkBuf => 0.1,
            PrimitiveType::Constant { .. } => 0.0,
            // FPGA LUTs - SRAM-based configuration memory
            PrimitiveType::Lut4 { .. } => 0.5, // 16 SRAM cells
            PrimitiveType::Lut6 { .. } => 1.0, // 64 SRAM cells
            PrimitiveType::LevelShifter { .. } => 0.3,
            PrimitiveType::IsolationCell { .. } => 0.15,
            PrimitiveType::RetentionDff { .. } => 1.5,
            PrimitiveType::PowerSwitch { .. } => 0.5,
            PrimitiveType::AlwaysOnBuf => 0.1,
            // FP32 operations are complex - high FIT rate
            PrimitiveType::Fp32Add => 100.0,
            PrimitiveType::Fp32Sub => 100.0,
            PrimitiveType::Fp32Mul => 150.0,
            PrimitiveType::Fp32Div => 200.0,
            // FP32 comparisons are simpler than arithmetic
            PrimitiveType::Fp32Lt
            | PrimitiveType::Fp32Gt
            | PrimitiveType::Fp32Le
            | PrimitiveType::Fp32Ge => 50.0,
            // NCL threshold gates - state-holding with hysteresis
            // TH22 (C-element) is foundational for NCL, similar FIT to latches
            PrimitiveType::Th12 | PrimitiveType::Th22 => 0.5,
            PrimitiveType::Th13 | PrimitiveType::Th23 | PrimitiveType::Th33 => 0.6,
            PrimitiveType::Th14
            | PrimitiveType::Th24
            | PrimitiveType::Th34
            | PrimitiveType::Th44 => 0.8,
            PrimitiveType::Thmn { n, .. } => 0.1 * (*n as f64), // Scales with inputs
            PrimitiveType::ThmnW { n, .. } => 0.15 * (*n as f64), // Weighted gates more complex
            PrimitiveType::NclCompletion { width } => 0.2 * (*width as f64), // Scales with monitored signals
        }
    }

    /// Returns true if this primitive type represents memory
    pub fn is_memory(&self) -> bool {
        matches!(
            self,
            PrimitiveType::MemCell
                | PrimitiveType::RegCell
                | PrimitiveType::RamBlock { .. }
                | PrimitiveType::DistRamWrite { .. }
                | PrimitiveType::DistRamRead { .. }
        )
    }

    /// Returns the short name for this primitive type
    pub fn short_name(&self) -> &'static str {
        match self {
            PrimitiveType::And { .. } => "AND",
            PrimitiveType::Or { .. } => "OR",
            PrimitiveType::Nand { .. } => "NAND",
            PrimitiveType::Nor { .. } => "NOR",
            PrimitiveType::Xor => "XOR",
            PrimitiveType::Xnor => "XNOR",
            PrimitiveType::AndNot => "ANDNOT",
            PrimitiveType::OrNot => "ORNOT",
            PrimitiveType::Aoi21 => "AOI21",
            PrimitiveType::Aoi22 => "AOI22",
            PrimitiveType::Oai21 => "OAI21",
            PrimitiveType::Oai22 => "OAI22",
            PrimitiveType::Inv => "INV",
            PrimitiveType::Buf => "BUF",
            PrimitiveType::Tribuf { .. } => "TRIBUF",
            PrimitiveType::Mux2 => "MUX2",
            PrimitiveType::Mux4 => "MUX4",
            PrimitiveType::MuxN { .. } => "MUXN",
            PrimitiveType::DffP => "DFFP",
            PrimitiveType::DffN => "DFFN",
            PrimitiveType::DffNeg => "DFFNEG",
            PrimitiveType::DffE => "DFFE",
            PrimitiveType::DffAR => "DFFAR",
            PrimitiveType::DffAS => "DFFAS",
            PrimitiveType::DffSR => "DFFSR",
            PrimitiveType::DffScan => "DFFSCAN",
            PrimitiveType::Dlatch => "DLATCH",
            PrimitiveType::SRlatch => "SRLATCH",
            PrimitiveType::HalfAdder => "HA",
            PrimitiveType::FullAdder => "FA",
            PrimitiveType::CarryCell => "CARRY",
            PrimitiveType::Ccu2 { .. } => "CCU2",
            PrimitiveType::CompBit => "COMP",
            PrimitiveType::MemCell => "MEM",
            PrimitiveType::RegCell => "REG",
            PrimitiveType::RamBlock { .. } => "RAM",
            PrimitiveType::DistRamWrite { .. } => "DPRAM_W",
            PrimitiveType::DistRamRead { .. } => "DPRAM_R",
            PrimitiveType::Multiplier { .. } => "MULT",
            PrimitiveType::ClkBuf => "CLKBUF",
            PrimitiveType::Constant { .. } => "CONST",
            PrimitiveType::Lut4 { .. } => "LUT4",
            PrimitiveType::Lut6 { .. } => "LUT6",
            PrimitiveType::LevelShifter { .. } => "LVLSHIFT",
            PrimitiveType::IsolationCell { .. } => "ISO",
            PrimitiveType::RetentionDff { .. } => "RETDFF",
            PrimitiveType::PowerSwitch { .. } => "PWRSW",
            PrimitiveType::AlwaysOnBuf => "AONBUF",
            PrimitiveType::Fp32Add => "FP32ADD",
            PrimitiveType::Fp32Sub => "FP32SUB",
            PrimitiveType::Fp32Mul => "FP32MUL",
            PrimitiveType::Fp32Div => "FP32DIV",
            PrimitiveType::Fp32Lt => "FP32LT",
            PrimitiveType::Fp32Gt => "FP32GT",
            PrimitiveType::Fp32Le => "FP32LE",
            PrimitiveType::Fp32Ge => "FP32GE",
            // NCL threshold gates
            PrimitiveType::Th12 => "TH12",
            PrimitiveType::Th22 => "TH22",
            PrimitiveType::Th13 => "TH13",
            PrimitiveType::Th23 => "TH23",
            PrimitiveType::Th33 => "TH33",
            PrimitiveType::Th14 => "TH14",
            PrimitiveType::Th24 => "TH24",
            PrimitiveType::Th34 => "TH34",
            PrimitiveType::Th44 => "TH44",
            PrimitiveType::Thmn { .. } => "THmn",
            PrimitiveType::ThmnW { .. } => "THmnW",
            PrimitiveType::NclCompletion { .. } => "NCLCOMP",
        }
    }
}

impl std::fmt::Display for PrimitiveType {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            PrimitiveType::And { inputs } => write!(f, "AND{}", inputs),
            PrimitiveType::Or { inputs } => write!(f, "OR{}", inputs),
            PrimitiveType::Nand { inputs } => write!(f, "NAND{}", inputs),
            PrimitiveType::Nor { inputs } => write!(f, "NOR{}", inputs),
            PrimitiveType::MuxN { select_bits } => write!(f, "MUX{}:1", 1 << select_bits),
            PrimitiveType::Tribuf { enable_active_high } => {
                if *enable_active_high {
                    write!(f, "TRIBUF")
                } else {
                    write!(f, "TRIBUFN")
                }
            }
            PrimitiveType::Constant { value } => write!(f, "CONST{}", if *value { 1 } else { 0 }),
            PrimitiveType::Lut4 { init } => write!(f, "LUT4[{:#06x}]", init),
            PrimitiveType::Ccu2 { init0, init1 } => {
                write!(f, "CCU2[{:#06x},{:#06x}]", init0, init1)
            }
            PrimitiveType::Lut6 { init } => write!(f, "LUT6[{:#018x}]", init),
            PrimitiveType::LevelShifter {
                from_voltage,
                to_voltage,
            } => {
                write!(f, "LVLSHIFT_{}mV_{}mV", from_voltage, to_voltage)
            }
            PrimitiveType::IsolationCell { clamp_value, .. } => {
                let clamp = match clamp_value {
                    0 => "LO",
                    1 => "HI",
                    _ => "HOLD",
                };
                write!(f, "ISO_{}", clamp)
            }
            PrimitiveType::RetentionDff { has_reset } => {
                if *has_reset {
                    write!(f, "RETDFFR")
                } else {
                    write!(f, "RETDFF")
                }
            }
            PrimitiveType::PowerSwitch { is_header } => {
                if *is_header {
                    write!(f, "PWRSW_HDR")
                } else {
                    write!(f, "PWRSW_FTR")
                }
            }
            PrimitiveType::Thmn { m, n } => write!(f, "TH{}{}", m, n),
            PrimitiveType::ThmnW { m, n, .. } => write!(f, "TH{}{}W", m, n),
            PrimitiveType::NclCompletion { width } => write!(f, "NCLCOMP{}", width),
            PrimitiveType::RamBlock {
                addr_width,
                data_width,
            } => {
                write!(f, "RAM{}x{}", 1u64 << addr_width, data_width)
            }
            _ => write!(f, "{}", self.short_name()),
        }
    }
}

// ============================================================================
// Safety Info
// ============================================================================

/// Safety information for primitives/cells
/// Used to propagate safety context from MIR to gate-level cells
#[derive(Debug, Clone, Default, Serialize, Deserialize)]
pub struct LirSafetyInfo {
    /// Safety goal this primitive helps implement
    pub goal_name: Option<String>,
    /// Name of the safety mechanism
    pub mechanism_name: Option<String>,
    /// True if this is a safety mechanism of another safety mechanism
    pub is_sm_of_sm: bool,
    /// Protected mechanism name (for SM-of-SM)
    pub protected_sm_name: Option<String>,
    /// True if this hardware is only active during boot/test mode
    #[serde(default)]
    pub is_boot_time_only: bool,
}

// ============================================================================
// Hierarchy
// ============================================================================

/// Hierarchy node for traceability back to RTL.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct HierarchyNode {
    /// Instance path (e.g., "top.cpu.alu")
    pub path: String,
    /// Original RTL module name
    pub module: String,
    /// Primitive ID range [start, end) belonging to this instance
    pub primitive_range: (u32, u32),
    /// Parent node index (None for top)
    pub parent: Option<usize>,
    /// Child node indices
    pub children: Vec<usize>,
}

// ============================================================================
// FIT Overrides
// ============================================================================

/// Configuration for FIT rate overrides.
#[derive(Debug, Clone, Default, Serialize, Deserialize)]
pub struct FitOverrides {
    /// Override FIT for specific primitive types (e.g., "DFFP" => 0.8)
    pub primitive_overrides: IndexMap<String, f64>,
    /// Global scaling factor (e.g., 0.7 for hardened process)
    pub global_scale: f64,
    /// Temperature derating factor
    pub temperature_factor: f64,
    /// Voltage derating factor
    pub voltage_factor: f64,
}

impl FitOverrides {
    /// Create default overrides (no modifications)
    pub fn none() -> Self {
        Self {
            primitive_overrides: IndexMap::new(),
            global_scale: 1.0,
            temperature_factor: 1.0,
            voltage_factor: 1.0,
        }
    }

    /// Get the effective FIT rate for a primitive type
    pub fn effective_fit(&self, ptype: &PrimitiveType) -> f64 {
        let base = ptype.base_fit();
        let name = ptype.short_name();
        let type_fit = self.primitive_overrides.get(name).copied().unwrap_or(base);
        type_fit * self.global_scale * self.temperature_factor * self.voltage_factor
    }
}

// ============================================================================
// Tests
// ============================================================================

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn test_primitive_type_properties() {
        assert!(PrimitiveType::DffP.is_sequential());
        assert!(PrimitiveType::Dlatch.is_sequential());
        assert!(PrimitiveType::MemCell.is_sequential());
        assert!(!PrimitiveType::And { inputs: 2 }.is_sequential());
        assert!(!PrimitiveType::Mux2.is_sequential());
    }

    #[test]
    fn test_primitive_type_pin_counts() {
        assert_eq!(PrimitiveType::And { inputs: 4 }.input_count(), 4);
        assert_eq!(PrimitiveType::Inv.input_count(), 1);
        assert_eq!(PrimitiveType::Mux2.input_count(), 3);
        assert_eq!(PrimitiveType::DffP.input_count(), 3);
        assert_eq!(PrimitiveType::And { inputs: 4 }.output_count(), 1);
        assert_eq!(PrimitiveType::FullAdder.output_count(), 2);
    }

    #[test]
    fn test_primitive_type_fit() {
        assert!(PrimitiveType::DffP.base_fit() > PrimitiveType::And { inputs: 2 }.base_fit());
        assert!(PrimitiveType::MemCell.base_fit() > PrimitiveType::DffP.base_fit());
        assert_eq!(PrimitiveType::Constant { value: true }.base_fit(), 0.0);
    }

    #[test]
    fn test_primitive_type_display() {
        assert_eq!(format!("{}", PrimitiveType::And { inputs: 3 }), "AND3");
        assert_eq!(
            format!("{}", PrimitiveType::MuxN { select_bits: 3 }),
            "MUX8:1"
        );
        assert_eq!(format!("{}", PrimitiveType::DffP), "DFFP");
    }

    #[test]
    fn test_fit_overrides() {
        let mut overrides = FitOverrides::none();
        overrides
            .primitive_overrides
            .insert("DFFP".to_string(), 0.5);
        overrides.global_scale = 0.8;

        let dff_fit = overrides.effective_fit(&PrimitiveType::DffP);
        assert_eq!(dff_fit, 0.5 * 0.8);

        let and_fit = overrides.effective_fit(&PrimitiveType::And { inputs: 2 });
        assert_eq!(and_fit, 0.1 * 0.8);
    }
}

// ============================================================================
// Word-Level LIR Types
// ============================================================================

/// Word-level operation types.
///
/// These represent multi-bit operations that will be decomposed
/// during technology mapping based on available library cells.
#[derive(Debug, Clone, PartialEq, Eq, Hash, Serialize, Deserialize)]
pub enum LirOp {
    // === Arithmetic ===
    /// Addition: result = a + b (with optional carry-out)
    /// If `const_b` is Some, operand b is a known constant — the carry chain can
    /// fold the constant into LUT INITs and avoid creating separate TIE cells.
    Add {
        width: u32,
        has_carry: bool,
        const_b: Option<u64>,
    },
    /// Subtraction: result = a - b (with optional borrow-out)
    Sub { width: u32, has_borrow: bool },
    /// Multiplication: result = a * b
    /// For signed multiplication, the Baugh-Wooley algorithm is used.
    Mul {
        width: u32,
        result_width: u32,
        signed: bool,
    },

    // === Bitwise Logic ===
    /// Bitwise AND
    And { width: u32 },
    /// Bitwise OR
    Or { width: u32 },
    /// Bitwise XOR
    Xor { width: u32 },
    /// Bitwise NOT (invert)
    Not { width: u32 },
    /// Bitwise NAND
    Nand { width: u32 },
    /// Bitwise NOR
    Nor { width: u32 },
    /// Buffer (identity): result = a
    /// Used for wire connections and NCL rail swapping
    Buf { width: u32 },

    // === Comparison ===
    /// Equality: result = (a == b)
    Eq { width: u32 },
    /// Not equal: result = (a != b)
    Ne { width: u32 },
    /// Less than (unsigned): result = (a < b)
    Lt { width: u32 },
    /// Less than or equal (unsigned): result = (a <= b)
    Le { width: u32 },
    /// Greater than (unsigned): result = (a > b)
    Gt { width: u32 },
    /// Greater than or equal (unsigned): result = (a >= b)
    Ge { width: u32 },
    /// Less than (signed)
    Slt { width: u32 },
    /// Less than or equal (signed)
    Sle { width: u32 },
    /// Greater than (signed)
    Sgt { width: u32 },
    /// Greater than or equal (signed)
    Sge { width: u32 },

    // === Multiplexing ===
    /// 2:1 Multiplexer: result = sel ? b : a
    Mux2 { width: u32 },
    /// N:1 Multiplexer
    MuxN { width: u32, ways: u32 },

    // === Shift ===
    /// Logical left shift
    Shl { width: u32 },
    /// Logical right shift
    Shr { width: u32 },
    /// Arithmetic right shift (sign-extend)
    Sar { width: u32 },
    /// Rotate left
    Rol { width: u32 },
    /// Rotate right
    Ror { width: u32 },

    // === Reduction ===
    /// Reduction AND: result = &a (all bits ANDed)
    RedAnd { width: u32 },
    /// Reduction OR: result = |a (all bits ORed)
    RedOr { width: u32 },
    /// Reduction XOR: result = ^a (all bits XORed, parity)
    RedXor { width: u32 },

    // === Bit Manipulation ===
    /// Concatenation: result = {a, b, ...}
    Concat { widths: Vec<u32> },
    /// Bit select: result = a[index]
    BitSelect { width: u32 },
    /// Range select: result = a[high:low]
    RangeSelect { width: u32, high: u32, low: u32 },
    /// Zero extend
    ZeroExtend { from: u32, to: u32 },
    /// Sign extend
    SignExtend { from: u32, to: u32 },

    // === Sequential ===
    /// Register (D flip-flop array)
    Reg {
        width: u32,
        has_enable: bool,
        has_reset: bool,
        async_reset: bool,
        reset_value: Option<u64>,
    },
    /// Latch array, `q = en ? d : q` per bit; inputs `[en, d]`, or
    /// `[en, d, rst]` for a latch with an asynchronous reset (one bit):
    /// `q = rst ? 0 : (en ? d : q)`. Storage has no defined power-up value
    /// (an ASIC latch, a LUT fed back into itself), so a latch whose start
    /// value matters takes a reset.
    Latch { width: u32 },

    // === Memory ===
    /// Memory read port
    MemRead { data_width: u32, addr_width: u32 },
    /// Memory write port
    MemWrite { data_width: u32, addr_width: u32 },
    /// Combined memory block (read + optional write)
    ///
    /// Technology-independent representation: "I need a memory with these dimensions."
    /// The tech mapper decides how to implement it (BRAM, LUT-RAM, etc.).
    ///
    /// Inputs: [raddr, waddr, wdata, we] (subset for read_only: [raddr])
    /// Output: rdata
    MemBlock {
        data_width: u32,
        addr_width: u32,
        depth: u32,
        has_write: bool,
        read_only: bool,
        /// Read outside a clocked process: read data must follow the address in the
        /// same cycle, so the memory cannot live in a synchronous-read block RAM.
        #[serde(default)]
        async_read: bool,
        /// Read data appears on the output a cycle after the address, as from a
        /// block RAM's own register: the design's read register has been merged
        /// into the memory.
        #[serde(default)]
        registered_read: bool,
        /// The last input enables the read register.
        #[serde(default)]
        read_enable: bool,
        /// Contents at power-up, one word per address from 0; later words
        /// start at zero.
        #[serde(default, skip_serializing_if = "Option::is_none")]
        init: Option<Vec<u64>>,
    },

    // === Special ===
    /// Constant value
    Constant { width: u32, value: u64 },
    /// Buffer (for fanout or pipeline)
    Buffer { width: u32 },
    /// Tristate buffer
    Tristate { width: u32 },

    // === NCL (Null Convention Logic) Threshold Gates ===
    /// TH12: 1-of-2 threshold gate (OR with hysteresis)
    /// Output = 1 when ≥1 of 2 inputs are 1
    /// Output = 0 when all inputs are 0
    /// Otherwise holds previous value (for simulation)
    Th12 { width: u32 },
    /// TH22: 2-of-2 threshold gate (Muller C-element / AND with hysteresis)
    /// Output = 1 when all 2 inputs are 1
    /// Output = 0 when all inputs are 0
    /// Otherwise holds previous value (for simulation)
    Th22 { width: u32 },

    // === NCL (Null Convention Logic) Dual-Rail Operations ===
    /// Encode single-rail to dual-rail NCL
    /// Input: N bits, Output: 2N bits (pairs of t,f rails)
    NclEncode { width: u32 },
    /// Decode dual-rail NCL to single-rail
    /// Input: 2N bits, Output: N bits
    NclDecode { width: u32 },
    /// NCL AND (dual-rail)
    /// t = TH22(a_t, b_t), f = TH12(a_f, b_f)
    NclAnd { width: u32 },
    /// NCL OR (dual-rail)
    /// t = TH12(a_t, b_t), f = TH22(a_f, b_f)
    NclOr { width: u32 },
    /// NCL XOR (dual-rail)
    NclXor { width: u32 },
    /// NCL NOT (dual-rail: swap t and f rails)
    NclNot { width: u32 },
    /// NCL ripple-carry adder
    NclAdd { width: u32 },
    /// NCL subtractor
    NclSub { width: u32 },
    /// NCL array multiplier
    /// input_width: width of each operand, result_width: width of output (typically 2*input_width)
    NclMul { input_width: u32, result_width: u32 },
    /// NCL less-than comparator
    NclLt { width: u32 },
    /// NCL equality comparator
    NclEq { width: u32 },
    /// NCL shift left
    NclShl { width: u32 },
    /// NCL shift right
    NclShr { width: u32 },
    /// NCL 2:1 multiplexer
    NclMux2 { width: u32 },
    /// NCL register (NULL/DATA latch)
    /// Holds value during phase transitions
    NclReg { width: u32 },
    /// NCL completion detection
    /// Outputs 1 when all inputs are in same phase (all DATA or all NULL)
    NclComplete { width: u32 },
    /// NCL NULL generator
    /// Outputs all-zeros dual-rail (NULL spacer)
    NclNull { width: u32 },
    /// Matched delay of a bundled-data async block: the output rises a
    /// matched delay after the input rises, and falls as soon as the input
    /// falls (`out = in & delay(in)`). Physical: a chain of buffer cells and
    /// an AND that synthesis keeps; the chain is sized after mapping, and
    /// checked after routing, against the data paths the output times.
    NclMatchedDelay { width: u32 },
    /// Step request of a self-timed bundled-data async block (stream ports):
    /// a latch, `out = !done & ((req & ready) | out)`, inputs
    /// `[req, done, ready]`. Once set, only `done` clears it, so dropping
    /// `req` never cuts a step short (a cut step would clock the block's
    /// registers with a runt pulse). Where `req` falls just as `ready` rises
    /// the latch may take a while to decide; the matched delay to `go`
    /// covers that (see `skalp_lir::ncl_bundle`). Physical: one kept 4-input
    /// LUT with its output fed back (`st_latch`) where the library has LUTs,
    /// so the deciding loop is as short as it can be; otherwise kept gates,
    /// each input read once.
    NclStepControl,
    /// Arbiter of a self-timed block: grants (one-hot, or none) at most one
    /// of its requests, and keeps a grant while that request stays up.
    /// Inputs: the requests, then a release bit (while it is high every
    /// request counts as low), then optionally the one-hot arm granted last
    /// (a register): each request then reaches the mutual exclusion later
    /// the closer it comes after that arm, so requests that are all waiting
    /// are served in turn (round robin). Output: the grants,
    /// same width as the requests. Physical: a tree of mutual-exclusion
    /// elements (cross-coupled gates), kept.
    NclArbiter { width: u32 },
    /// What an arbiter of a self-timed block took: inputs `[data, grant]`,
    /// output `data` while `grant` is high and 0 otherwise. A step may read
    /// a stream's value in the same step its arbiter takes it (`taken(s)`
    /// in `skalp_frontend::ncl_streams`); the sender only holds the value
    /// still while the channel is full, so the step's logic reads it
    /// through this gate, which changes only with the grant. Physical: one
    /// kept AND per bit, so no optimization merges the data into logic in
    /// which its changes could glitch while the grant is low.
    NclTake { width: u32 },
    /// Exclusive merge of a self-timed block (`match exclusive(..)` in
    /// `skalp_frontend::ncl_streams`): the design promises that at most one
    /// of the merged channels holds a value at a time, so no arbiter is
    /// needed and each grant is its request. Input: the requests. Output:
    /// the grants, same width. Physical: one kept buffer per bit, so the
    /// grants stay visible (the timed simulation reports any moment two of
    /// them are high: the promise broken).
    NclExclusive { width: u32 },
}

impl LirOp {
    /// Returns the output width of this operation
    pub fn output_width(&self) -> u32 {
        match self {
            LirOp::Add {
                width, has_carry, ..
            } => {
                if *has_carry {
                    width + 1
                } else {
                    *width
                }
            }
            LirOp::Sub { width, has_borrow } => {
                if *has_borrow {
                    width + 1
                } else {
                    *width
                }
            }
            LirOp::Mul { result_width, .. } => *result_width,
            LirOp::And { width }
            | LirOp::Or { width }
            | LirOp::Xor { width }
            | LirOp::Not { width }
            | LirOp::Nand { width }
            | LirOp::Nor { width }
            | LirOp::Buf { width } => *width,
            LirOp::Eq { .. }
            | LirOp::Ne { .. }
            | LirOp::Lt { .. }
            | LirOp::Le { .. }
            | LirOp::Gt { .. }
            | LirOp::Ge { .. }
            | LirOp::Slt { .. }
            | LirOp::Sle { .. }
            | LirOp::Sgt { .. }
            | LirOp::Sge { .. } => 1, // Comparison results are 1-bit
            LirOp::Mux2 { width } => *width,
            LirOp::MuxN { width, .. } => *width,
            LirOp::Shl { width }
            | LirOp::Shr { width }
            | LirOp::Sar { width }
            | LirOp::Rol { width }
            | LirOp::Ror { width } => *width,
            LirOp::RedAnd { .. } | LirOp::RedOr { .. } | LirOp::RedXor { .. } => 1,
            LirOp::Concat { widths } => widths.iter().sum(),
            LirOp::BitSelect { .. } => 1,
            LirOp::RangeSelect { high, low, .. } => high - low + 1,
            LirOp::ZeroExtend { to, .. } | LirOp::SignExtend { to, .. } => *to,
            LirOp::Reg { width, .. } | LirOp::Latch { width } => *width,
            LirOp::MemRead { data_width, .. } => *data_width,
            LirOp::MemWrite { .. } => 0, // Write has no data output
            LirOp::MemBlock { data_width, .. } => *data_width,
            LirOp::Constant { width, .. } | LirOp::Buffer { width } | LirOp::Tristate { width } => {
                *width
            }
            // NCL threshold gates - single-rail output
            LirOp::Th12 { width } | LirOp::Th22 { width } => *width,
            LirOp::NclMatchedDelay { width } => *width,
            LirOp::NclStepControl => 1,
            LirOp::NclArbiter { width } => *width,
            LirOp::NclTake { width } => *width,
            LirOp::NclExclusive { width } => *width,
            // NCL dual-rail operations - output width is 2x logical width
            LirOp::NclEncode { width } => width * 2, // N bits -> 2N dual-rail bits
            LirOp::NclDecode { width } => *width,    // 2N dual-rail -> N single-rail
            LirOp::NclAnd { width }
            | LirOp::NclOr { width }
            | LirOp::NclXor { width }
            | LirOp::NclNot { width }
            | LirOp::NclAdd { width }
            | LirOp::NclSub { width }
            | LirOp::NclShl { width }
            | LirOp::NclShr { width }
            | LirOp::NclMux2 { width }
            | LirOp::NclReg { width }
            | LirOp::NclNull { width } => width * 2, // Dual-rail width
            LirOp::NclMul { result_width, .. } => result_width * 2, // Dual-rail output width
            LirOp::NclLt { .. } | LirOp::NclEq { .. } => 2, // 1-bit result, dual-rail = 2 bits
            LirOp::NclComplete { .. } => 1,          // Single-bit completion signal
        }
    }

    /// Returns the number of input operands
    pub fn input_count(&self) -> usize {
        match self {
            LirOp::Not { .. }
            | LirOp::Buf { .. }
            | LirOp::RedAnd { .. }
            | LirOp::RedOr { .. }
            | LirOp::RedXor { .. } => 1,
            LirOp::Add { .. }
            | LirOp::Sub { .. }
            | LirOp::Mul { .. }
            | LirOp::And { .. }
            | LirOp::Or { .. }
            | LirOp::Xor { .. }
            | LirOp::Nand { .. }
            | LirOp::Nor { .. }
            | LirOp::Eq { .. }
            | LirOp::Ne { .. }
            | LirOp::Lt { .. }
            | LirOp::Le { .. }
            | LirOp::Gt { .. }
            | LirOp::Ge { .. }
            | LirOp::Slt { .. }
            | LirOp::Sle { .. }
            | LirOp::Sgt { .. }
            | LirOp::Sge { .. }
            | LirOp::Shl { .. }
            | LirOp::Shr { .. }
            | LirOp::Sar { .. }
            | LirOp::Rol { .. }
            | LirOp::Ror { .. } => 2,
            LirOp::Mux2 { .. } => 3,                        // sel, a, b
            LirOp::MuxN { ways, .. } => 1 + *ways as usize, // sel + inputs
            LirOp::Concat { widths } => widths.len(),
            LirOp::BitSelect { .. } => 2,   // data, index
            LirOp::RangeSelect { .. } => 1, // data (range is fixed)
            LirOp::ZeroExtend { .. } | LirOp::SignExtend { .. } => 1,
            LirOp::Reg {
                has_enable,
                has_reset,
                ..
            } => {
                1 + if *has_enable { 1 } else { 0 } + if *has_reset { 1 } else { 0 }
                // d + optional en + optional rst
            }
            LirOp::Latch { .. } => 2,    // en, d (and an optional rst)
            LirOp::MemRead { .. } => 1,  // addr
            LirOp::MemWrite { .. } => 3, // addr, data, we
            LirOp::MemBlock {
                has_write,
                read_enable,
                ..
            } => {
                // [raddr, waddr, wdata, we] or [raddr], then the read enable
                let ports = if *has_write { 4 } else { 1 };
                ports + usize::from(*read_enable)
            }
            LirOp::Constant { .. } => 0,
            LirOp::Buffer { .. } => 1,
            LirOp::Tristate { .. } => 2, // data, enable
            // NCL threshold gates - 2 inputs
            LirOp::Th12 { .. } | LirOp::Th22 { .. } => 2,
            // NCL dual-rail operations
            LirOp::NclEncode { .. } | LirOp::NclDecode { .. } | LirOp::NclNot { .. } => 1,
            LirOp::NclMatchedDelay { .. } => 1,
            LirOp::NclStepControl => 3,
            LirOp::NclArbiter { .. } => 3,
            LirOp::NclTake { .. } => 2,
            LirOp::NclExclusive { .. } => 1,
            LirOp::NclAnd { .. }
            | LirOp::NclOr { .. }
            | LirOp::NclXor { .. }
            | LirOp::NclLt { .. }
            | LirOp::NclEq { .. }
            | LirOp::NclShl { .. }
            | LirOp::NclShr { .. } => 2,
            // NclAdd/Sub/Mul take 4 separate inputs: a_t, a_f, b_t, b_f
            LirOp::NclAdd { .. } | LirOp::NclSub { .. } | LirOp::NclMul { .. } => 4,
            LirOp::NclMux2 { .. } => 3,     // sel, a, b (all dual-rail)
            LirOp::NclReg { .. } => 1,      // data (dual-rail)
            LirOp::NclComplete { .. } => 1, // dual-rail signals to check
            LirOp::NclNull { .. } => 0,     // no inputs, generates NULL
        }
    }

    /// Returns true if this operation is sequential (state-holding)
    pub fn is_sequential(&self) -> bool {
        matches!(
            self,
            LirOp::Reg { .. }
                | LirOp::Latch { .. }
                | LirOp::MemRead { .. }
                | LirOp::MemWrite { .. }
                | LirOp::MemBlock { .. }
                | LirOp::NclReg { .. } // NCL register holds state between phases
        )
    }
}

// ============================================================================
// Word-Level Netlist
// ============================================================================

/// Unique identifier for a LIR node
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Serialize, Deserialize)]
pub struct LirNodeId(pub u32);

/// Unique identifier for a LIR signal
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Serialize, Deserialize)]
pub struct LirSignalId(pub u32);

/// A node in the LIR netlist (an operation instance)
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct LirNode {
    /// Unique ID
    pub id: LirNodeId,
    /// Operation type
    pub op: LirOp,
    /// Input signal IDs
    pub inputs: Vec<LirSignalId>,
    /// Output signal ID
    pub output: LirSignalId,
    /// Hierarchical path for traceability
    pub path: String,
    /// Clock signal (for sequential ops)
    pub clock: Option<LirSignalId>,
    /// Reset signal (for sequential ops)
    pub reset: Option<LirSignalId>,
}

/// A signal in the LIR netlist
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct LirSignal {
    /// Unique ID
    pub id: LirSignalId,
    /// Signal name
    pub name: String,
    /// Bit width
    pub width: u32,
    /// Driver node (None for primary inputs)
    pub driver: Option<LirNodeId>,
    /// Is this a primary input?
    pub is_input: bool,
    /// Is this a primary output?
    pub is_output: bool,
    /// Is this a detection signal (for safety analysis)?
    /// Set via #[detection_signal] attribute on port
    #[serde(default)]
    pub is_detection: bool,
    /// NCL signal classification — set during NCL expansion.
    /// Replaces name-based suffix matching (_t/_f/_dec/_sr) with structured metadata.
    #[serde(default)]
    pub ncl_info: Option<NclSignalKind>,
    /// Value of a register at power-up, when the source gives one
    #[serde(default)]
    pub initial: Option<u64>,
    /// Static timing exception on a register's flip-flops (from `#[cdc]`,
    /// `#[false_path]`, `#[multicycle]` or `#[max_delay]`)
    #[serde(default)]
    pub timing_exception: Option<crate::gate_netlist::TimingException>,
    /// The source types this signal as a clock
    #[serde(default)]
    pub is_clock: bool,
    /// The frequency the source declares for this clock, in hertz
    #[serde(default)]
    pub clock_hz: Option<u64>,
}

/// NCL signal classification at LIR level.
///
/// Tracks the role of each signal created during NCL boundary expansion,
/// linking it back to the original (pre-NCL) signal by name. This metadata
/// propagates through synthesis to the gate netlist, where the stitcher uses
/// it instead of fragile name-suffix conventions (`_t`, `_f`, `_dec`, `_sr`).
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub enum NclSignalKind {
    /// True rail of a dual-rail pair.
    /// `origin_port`: the pre-NCL port name this rail encodes.
    TrueRail { origin_port: String },
    /// False rail of a dual-rail pair.
    /// `origin_port`: the pre-NCL port name this rail encodes.
    FalseRail { origin_port: String },
    /// Decoded single-rail signal (output of NclDecode).
    /// `origin_port`: the pre-NCL input port this was decoded from.
    Decoded { origin_port: String },
    /// Single-rail source feeding into NclEncode for output.
    /// `origin_port`: the pre-NCL output port.
    SingleRailSource { origin_port: String },
}

/// Backward-compatible alias for code that still references the old enum.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize)]
pub enum NclRail {
    True,
    False,
}

/// Low-level Intermediate Representation (word-level)
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct Lir {
    /// Design name
    pub name: String,
    /// All nodes (operations)
    pub nodes: Vec<LirNode>,
    /// All signals
    pub signals: Vec<LirSignal>,
    /// Primary input signal IDs
    pub inputs: Vec<LirSignalId>,
    /// Primary output signal IDs
    pub outputs: Vec<LirSignalId>,
    /// Clock signals
    pub clocks: Vec<LirSignalId>,
    /// Reset signals
    pub resets: Vec<LirSignalId>,
    /// Detection signals (for safety analysis)
    /// These are output signals marked with #[detection_signal]
    #[serde(default)]
    pub detection_signals: Vec<LirSignalId>,
    /// True if this LIR uses NCL (Null Convention Logic) dual-rail encoding.
    /// Set by `expand_to_ncl()` and propagated to GateNetlist.
    #[serde(default)]
    pub is_ncl: bool,
    /// Signal name to ID mapping
    signal_map: IndexMap<String, LirSignalId>,
    /// Module-level safety information (from MIR SafetyContext)
    /// Propagated to all cells during technology mapping
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub module_safety_info: Option<LirSafetyInfo>,
}

impl Lir {
    /// Create a new empty LIR
    pub fn new(name: String) -> Self {
        Self {
            name,
            nodes: Vec::new(),
            signals: Vec::new(),
            inputs: Vec::new(),
            outputs: Vec::new(),
            clocks: Vec::new(),
            resets: Vec::new(),
            detection_signals: Vec::new(),
            is_ncl: false,
            signal_map: IndexMap::new(),
            module_safety_info: None,
        }
    }

    /// Add a signal and return its ID
    pub fn add_signal(&mut self, name: String, width: u32) -> LirSignalId {
        let id = LirSignalId(self.signals.len() as u32);
        self.signal_map.insert(name.clone(), id);
        self.signals.push(LirSignal {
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

    /// Add a primary input signal
    pub fn add_input(&mut self, name: String, width: u32) -> LirSignalId {
        let id = self.add_signal(name, width);
        self.signals[id.0 as usize].is_input = true;
        self.inputs.push(id);
        id
    }

    /// Add a primary output signal
    pub fn add_output(&mut self, name: String, width: u32) -> LirSignalId {
        let id = self.add_signal(name, width);
        self.signals[id.0 as usize].is_output = true;
        self.outputs.push(id);
        id
    }

    /// Add a detection signal output (for safety analysis)
    pub fn add_detection_output(&mut self, name: String, width: u32) -> LirSignalId {
        let id = self.add_output(name, width);
        self.signals[id.0 as usize].is_detection = true;
        self.detection_signals.push(id);
        id
    }

    /// Mark an existing signal as a detection signal
    pub fn mark_as_detection(&mut self, id: LirSignalId) {
        if let Some(signal) = self.signals.get_mut(id.0 as usize) {
            signal.is_detection = true;
            if !self.detection_signals.contains(&id) {
                self.detection_signals.push(id);
            }
        }
    }

    /// Add a node (operation) and return its ID
    pub fn add_node(
        &mut self,
        op: LirOp,
        inputs: Vec<LirSignalId>,
        output: LirSignalId,
        path: String,
    ) -> LirNodeId {
        let id = LirNodeId(self.nodes.len() as u32);
        self.signals[output.0 as usize].driver = Some(id);
        self.nodes.push(LirNode {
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

    /// Add a sequential node with clock and reset
    pub fn add_seq_node(
        &mut self,
        op: LirOp,
        inputs: Vec<LirSignalId>,
        output: LirSignalId,
        path: String,
        clock: LirSignalId,
        reset: Option<LirSignalId>,
    ) -> LirNodeId {
        let id = LirNodeId(self.nodes.len() as u32);
        self.signals[output.0 as usize].driver = Some(id);
        self.nodes.push(LirNode {
            id,
            op,
            inputs,
            output,
            path,
            clock: Some(clock),
            reset,
        });
        id
    }

    /// Set the clock signal on a node (used for deferred clock assignment)
    pub fn set_node_clock(&mut self, node_id: LirNodeId, clock: LirSignalId) {
        if let Some(node) = self.nodes.get_mut(node_id.0 as usize) {
            node.clock = Some(clock);
        }
    }

    /// Get a signal by name
    pub fn get_signal(&self, name: &str) -> Option<&LirSignal> {
        self.signal_map
            .get(name)
            .map(|id| &self.signals[id.0 as usize])
    }

    /// Get total number of operations
    pub fn node_count(&self) -> usize {
        self.nodes.len()
    }

    /// Get total number of signals
    pub fn signal_count(&self) -> usize {
        self.signals.len()
    }

    /// Calculate total bit-width of all signals (for statistics)
    pub fn total_bits(&self) -> u32 {
        self.signals.iter().map(|s| s.width).sum()
    }
}

// ============================================================================
// Statistics
// ============================================================================

/// Statistics for LIR
#[derive(Debug, Clone, Default, Serialize, Deserialize)]
pub struct LirStats {
    /// Total nodes
    pub total_nodes: usize,
    /// Total signals
    pub total_signals: usize,
    /// Total bits
    pub total_bits: u32,
    /// Arithmetic ops
    pub arithmetic_ops: usize,
    /// Logic ops
    pub logic_ops: usize,
    /// Comparison ops
    pub comparison_ops: usize,
    /// Mux ops
    pub mux_ops: usize,
    /// Sequential ops
    pub sequential_ops: usize,
}

impl LirStats {
    /// Calculate statistics from a Lir
    pub fn from_lir(lir: &Lir) -> Self {
        let mut stats = Self {
            total_nodes: lir.nodes.len(),
            total_signals: lir.signals.len(),
            total_bits: lir.total_bits(),
            ..Default::default()
        };

        for node in &lir.nodes {
            match &node.op {
                LirOp::Add { .. } | LirOp::Sub { .. } | LirOp::Mul { .. } => {
                    stats.arithmetic_ops += 1;
                }
                LirOp::And { .. }
                | LirOp::Or { .. }
                | LirOp::Xor { .. }
                | LirOp::Not { .. }
                | LirOp::Nand { .. }
                | LirOp::Nor { .. } => {
                    stats.logic_ops += 1;
                }
                LirOp::Eq { .. }
                | LirOp::Ne { .. }
                | LirOp::Lt { .. }
                | LirOp::Le { .. }
                | LirOp::Gt { .. }
                | LirOp::Ge { .. }
                | LirOp::Slt { .. }
                | LirOp::Sle { .. }
                | LirOp::Sgt { .. }
                | LirOp::Sge { .. } => {
                    stats.comparison_ops += 1;
                }
                LirOp::Mux2 { .. } | LirOp::MuxN { .. } => {
                    stats.mux_ops += 1;
                }
                LirOp::Reg { .. } | LirOp::Latch { .. } => {
                    stats.sequential_ops += 1;
                }
                _ => {}
            }
        }

        stats
    }
}

// ============================================================================
// Backward Compatibility Type Aliases
// ============================================================================

/// Type alias for backward compatibility
pub type WordLir = Lir;
/// Type alias for backward compatibility
pub type WordOp = LirOp;
/// Type alias for backward compatibility
pub type WordNode = LirNode;
/// Type alias for backward compatibility
pub type WordSignal = LirSignal;
/// Type alias for backward compatibility
pub type WordNodeId = LirNodeId;
/// Type alias for backward compatibility
pub type WordSignalId = LirSignalId;
/// Type alias for backward compatibility
pub type WordLirStats = LirStats;

// ============================================================================
// LIR Tests
// ============================================================================

#[cfg(test)]
mod lir_tests {
    use super::*;

    #[test]
    fn test_lir_op_output_width() {
        assert_eq!(
            LirOp::Add {
                width: 8,
                has_carry: false,
                const_b: None,
            }
            .output_width(),
            8
        );
        assert_eq!(
            LirOp::Add {
                width: 8,
                has_carry: true,
                const_b: None,
            }
            .output_width(),
            9
        );
        assert_eq!(LirOp::Eq { width: 32 }.output_width(), 1);
        assert_eq!(LirOp::Mux2 { width: 16 }.output_width(), 16);
    }

    #[test]
    fn test_lir_creation() {
        let mut lir = Lir::new("test".to_string());

        let a = lir.add_input("a".to_string(), 8);
        let b = lir.add_input("b".to_string(), 8);
        let sum = lir.add_signal("sum".to_string(), 8);
        let out = lir.add_output("out".to_string(), 8);

        lir.add_node(
            LirOp::Add {
                width: 8,
                has_carry: false,
                const_b: None,
            },
            vec![a, b],
            sum,
            "add".to_string(),
        );

        lir.add_node(
            LirOp::Buffer { width: 8 },
            vec![sum],
            out,
            "out_buf".to_string(),
        );

        assert_eq!(lir.node_count(), 2);
        assert_eq!(lir.signal_count(), 4);
        assert_eq!(lir.inputs.len(), 2);
        assert_eq!(lir.outputs.len(), 1);
    }

    #[test]
    fn test_lir_op_is_sequential() {
        assert!(LirOp::Reg {
            width: 8,
            has_enable: false,
            has_reset: true,
            async_reset: false,
            reset_value: Some(0)
        }
        .is_sequential());
        assert!(!LirOp::Add {
            width: 8,
            has_carry: false,
            const_b: None,
        }
        .is_sequential());
    }
}
