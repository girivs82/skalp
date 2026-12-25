//! Technology Library
//!
//! Defines library cells with FIT rates and decomposition rules for
//! mapping word-level operations to gate-level primitives.
//!
//! # Library Format
//!
//! Libraries can be loaded from TOML files or created programmatically.
//! The format supports:
//! - Cell definitions with FIT rates and failure modes
//! - Decomposition rules for word-level operations
//! - Built-in libraries for common technologies (generic_asic, fpga)
//!
//! # Example TOML
//!
//! ```toml
//! [library]
//! name = "generic_asic"
//! process_node = 7
//!
//! [[cells]]
//! name = "NAND2_X1"
//! function = "nand2"
//! fit = 0.1
//! inputs = ["a", "b"]
//! outputs = ["y"]
//! ```

use indexmap::IndexMap;
use serde::{Deserialize, Serialize};
use std::fs;
use std::path::Path;

use crate::gate_netlist::FaultType;
use crate::lir::LirOp;

// ============================================================================
// Library Cell Types
// ============================================================================

/// A cell in the technology library
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct LibraryCell {
    /// Cell name (e.g., "NAND2_X1", "FA_X1")
    pub name: String,
    /// Cell function
    pub function: CellFunction,
    /// Base FIT rate
    pub fit: f64,
    /// Area in square micrometers (optional)
    pub area: Option<f64>,
    /// Transistor count (optional)
    pub transistor_count: Option<u32>,
    /// Input pin names
    pub inputs: Vec<String>,
    /// Output pin names
    pub outputs: Vec<String>,
    /// Failure modes with FIT breakdown
    pub failure_modes: Vec<LibraryFailureMode>,
    // === Drive Strength Characteristics ===
    /// Drive strength multiplier (1 = X1, 2 = X2, 4 = X4, etc.)
    #[serde(default = "default_drive_strength")]
    pub drive_strength: u8,
    /// Maximum output current in microamps (µA)
    #[serde(default)]
    pub max_output_current_ua: Option<u32>,
    /// Output capacitance in femtofarads (fF)
    #[serde(default)]
    pub output_capacitance_ff: Option<u32>,
    /// Input capacitance per pin in femtofarads (fF)
    #[serde(default)]
    pub input_capacitance_ff: Option<u32>,
    /// Maximum fanout (number of standard loads)
    #[serde(default)]
    pub max_fanout: Option<u32>,

    // === Voltage Margin Characteristics (for power domain simulation) ===
    /// Minimum operating voltage in millivolts (mV)
    /// Below this voltage, the cell will fail (output stuck-at-0)
    #[serde(default)]
    pub min_voltage_mv: Option<u16>,
    /// Nominal operating voltage in millivolts (mV)
    #[serde(default)]
    pub nominal_voltage_mv: Option<u16>,
    /// Voltage at which timing starts degrading (mV)
    /// Between min_voltage and timing_margin_voltage, delay increases
    #[serde(default)]
    pub timing_margin_voltage_mv: Option<u16>,
    /// Delay increase coefficient (% delay increase per 100mV drop below timing margin)
    /// e.g., 0.15 means 15% delay increase per 100mV drop
    #[serde(default)]
    pub voltage_delay_coefficient: Option<f64>,
    /// Cell voltage sensitivity ranking (1 = most sensitive, fails first in brownout)
    /// Used for progressive brownout simulation ordering
    #[serde(default)]
    pub voltage_sensitivity: Option<u8>,

    // === Timing Characteristics ===
    /// Timing arcs for combinational cells (input -> output delays)
    #[serde(default)]
    pub timing: Option<CellTiming>,

    /// Setup time in picoseconds (for sequential cells)
    #[serde(default)]
    pub setup_ps: Option<u32>,

    /// Hold time in picoseconds (for sequential cells)
    #[serde(default)]
    pub hold_ps: Option<u32>,

    /// Clock-to-Q delay in picoseconds (for sequential cells)
    #[serde(default)]
    pub clk_to_q_ps: Option<u32>,

    /// RAM cell capability metadata (only for cells with function = Ram)
    #[serde(default)]
    pub ram_info: Option<RamCellInfo>,

    /// DSP cell capability metadata (only for cells with function = Dsp)
    #[serde(default)]
    pub dsp_info: Option<DspCellInfo>,

    /// PLL cell capability metadata (only for cells with function = Pll)
    #[serde(default)]
    pub pll_info: Option<PllCellInfo>,

    /// Clock buffer cell capability metadata (only for cells with function = ClkBuf)
    #[serde(default)]
    pub clk_buf_info: Option<ClkBufCellInfo>,

    /// Clock divider cell capability metadata (only for cells with function = ClkDiv)
    #[serde(default)]
    pub clk_div_info: Option<ClkDivCellInfo>,

    /// IO cell capability metadata (only for cells with IO pad functions)
    #[serde(default)]
    pub io_info: Option<IoCellInfo>,

    /// LUT initialization value for FPGA cells.
    /// For LUT4: 16-bit truth table. For LUT6: 64-bit truth table.
    /// This is the technology-specific encoding of the cell's Boolean function.
    /// The synthesizer reads this from the library rather than hardcoding INIT values.
    #[serde(default)]
    pub lut_init: Option<u64>,

    /// Index of the feedback input pin (for cells with combinational feedback loops).
    /// For example, a C-element implemented as LUT4 with output→input feedback
    /// uses this to indicate which input pin receives the feedback connection.
    /// `None` means no feedback (normal combinational cell).
    #[serde(default)]
    pub feedback_input: Option<usize>,

    /// How this entry connects to a physical library cell whose pins are
    /// not the conventional ones (a cell read from a PDK's Liberty file).
    /// `None` for the built-in libraries, whose netlists use generic pin
    /// names.
    #[serde(default)]
    pub pins: Option<CellPins>,

    /// What the cell's output can drive and what its inputs load, as a
    /// PDK's Liberty file characterizes them. `None` for the built-in
    /// libraries.
    #[serde(default)]
    pub drive: Option<CellDrive>,

    /// The cell's delay, transition, setup and hold tables, as a PDK's
    /// Liberty file gives them. `None` for the built-in libraries.
    #[serde(default)]
    pub tables: Option<CellTables>,

    /// For a buffer kept for clock trees ([`CellFunction::ClkBuf`]):
    /// whether it may stand behind an ordinary net's driver too, because
    /// only its being named for clocks keeps it from logic (no list of
    /// cells to leave out names it, and the library does not bar it)
    #[serde(default)]
    pub buffers_loads: bool,
}

/// The electrical side of a physical library cell: how fast its output
/// switches into a load, and how much each input loads its net
#[derive(Debug, Clone, Default, Serialize, Deserialize)]
pub struct CellDrive {
    /// Output transition time into no load, in picoseconds (the slower of
    /// rising and falling, over all arcs)
    pub slew_base_ps: f64,
    /// Added transition time per femtofarad of load
    pub slew_ps_per_ff: f64,
    /// The largest load the library allows on the output, in femtofarads
    pub max_capacitance_ff: Option<f64>,
    /// Capacitance of each input pin (clock and reset pins too), in
    /// femtofarads: the most it can be where the library gives a range
    pub pin_capacitance_ff: IndexMap<String, f64>,
}

impl CellDrive {
    /// Output transition time into a load, in picoseconds
    pub fn slew_ps(&self, load_ff: f64) -> f64 {
        self.slew_base_ps + self.slew_ps_per_ff * load_ff
    }

    /// The largest load, in femtofarads, the output drives with a
    /// transition no slower than `slew_ps` and within the library's own
    /// limit
    pub fn load_limit_ff(&self, slew_ps: f64) -> f64 {
        let by_slew = if self.slew_ps_per_ff > 0.0 {
            ((slew_ps - self.slew_base_ps) / self.slew_ps_per_ff).max(0.0)
        } else {
            f64::INFINITY
        };
        by_slew.min(self.max_capacitance_ff.unwrap_or(f64::INFINITY))
    }
}

/// A table of a Liberty timing model: a time against two variables, with
/// values between and beyond the tabulated points on straight lines
#[derive(Debug, Clone, Default, PartialEq, Serialize, Deserialize)]
pub struct LookupTable {
    /// The first variable's points, rising, in picoseconds: the
    /// transition time at the input of a delay arc, or at the clock pin
    /// of a check
    pub slew_ps: Vec<f64>,
    /// The second variable's points, rising: the load on the output of a
    /// delay arc in femtofarads, or the transition time at the data pin
    /// of a check in picoseconds
    pub other: Vec<f64>,
    /// `values_ps[i][j]` is the time at `slew_ps[i]`, `other[j]`; an axis
    /// with no points has one row or column
    pub values_ps: Vec<Vec<f64>>,
}

impl LookupTable {
    /// The time at a transition and a load (or second transition), in
    /// picoseconds: on the straight lines through the two nearest points
    /// along each axis, also beyond the table's ends
    pub fn at(&self, slew_ps: f64, other: f64) -> f64 {
        // The two points to draw the line through, and how far along
        let span = |axis: &[f64], x: f64| -> (usize, usize, f64) {
            if axis.len() < 2 {
                return (0, 0, 0.0);
            }
            let upper = axis[1..axis.len() - 1]
                .iter()
                .position(|point| x <= *point)
                .map_or(axis.len() - 1, |i| i + 1);
            let (a, b) = (axis[upper - 1], axis[upper]);
            let t = if b > a { (x - a) / (b - a) } else { 0.0 };
            (upper - 1, upper, t)
        };
        let (i0, i1, ti) = span(&self.slew_ps, slew_ps);
        let (j0, j1, tj) = span(&self.other, other);
        let value = |i: usize, j: usize| {
            self.values_ps
                .get(i)
                .and_then(|row| row.get(j))
                .copied()
                .unwrap_or(0.0)
        };
        let low = value(i0, j0) + tj * (value(i0, j1) - value(i0, j0));
        let high = value(i1, j0) + tj * (value(i1, j1) - value(i1, j0));
        low + ti * (high - low)
    }
}

/// Which way an output moves when the input of a delay arc does
#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize)]
pub enum ArcSense {
    /// The same way (`positive_unate`)
    Same,
    /// The other way (`negative_unate`)
    Inverted,
    /// Either way, by the state of the other inputs (`non_unate`)
    Either,
}

/// A delay through a cell, as its Liberty `timing` group tabulates it
#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub struct DelayArc {
    /// The input (or clock) pin the delay is measured from
    pub from: String,
    /// The output pin
    pub to: String,
    pub sense: ArcSense,
    /// For an output that changes on a clock edge: whether the rising
    /// edge. `None` for a combinational arc.
    pub clock_rising: Option<bool>,
    /// The condition on the other inputs the tables hold for (`when`),
    /// as Liberty writes it
    pub when: Option<String>,
    /// Delay to a rising and to a falling output
    pub cell_rise: Option<LookupTable>,
    pub cell_fall: Option<LookupTable>,
    /// Transition time of a rising and of a falling output
    pub rise_transition: Option<LookupTable>,
    pub fall_transition: Option<LookupTable>,
}

/// Whether data must be steady before a clock edge or after it
#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize)]
pub enum CheckKind {
    Setup,
    Hold,
    /// An asynchronous reset or set must be released this long before the
    /// clock edge (checked as setup is)
    Recovery,
    /// Or stay this long after it (checked as hold is)
    Removal,
}

impl CheckKind {
    /// Checked against the latest arrival (the earliest otherwise)
    pub fn is_late(self) -> bool {
        matches!(self, CheckKind::Setup | CheckKind::Recovery)
    }
}

/// A setup or hold requirement of a sequential cell
#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub struct CheckArc {
    /// The data pin
    pub pin: String,
    /// The clock pin
    pub clock: String,
    pub kind: CheckKind,
    /// Whether the requirement is against the clock's rising edge
    pub clock_rising: bool,
    /// The time required for rising and for falling data, against the
    /// clock's transition (first variable) and the data's (second)
    pub rise_constraint: Option<LookupTable>,
    pub fall_constraint: Option<LookupTable>,
}

/// A cell's timing as its Liberty file tabulates it, for timing analysis
/// (the mapper works from the straight-line fits in [`CellTiming`])
#[derive(Debug, Clone, Default, PartialEq, Serialize, Deserialize)]
pub struct CellTables {
    pub delays: Vec<DelayArc>,
    pub checks: Vec<CheckArc>,
    /// What each input pin (clock and reset pins too) adds to the load of
    /// a net that rises and of one that falls, in femtofarads
    #[serde(default)]
    pub pin_capacitance_ff: IndexMap<String, (f64, f64)>,
    /// Where the library gives a range for it (`rise_capacitance_range`,
    /// `fall_capacitance_range`: the pin's capacitance moves with the
    /// state of the cell's other pins): the least and the most a pin
    /// adds to a net that rises, and to one that falls. The latest
    /// arrivals are timed with the most, the earliest with the least
    #[serde(default)]
    pub pin_capacitance_range_ff: IndexMap<String, [(f64, f64); 2]>,
    /// The slowest edge the library allows at an input pin that states
    /// one of its own (`max_transition`), in picoseconds
    #[serde(default)]
    pub pin_max_transition_ps: IndexMap<String, f64>,
}

/// The pins of a physical library cell, for an entry read from a PDK
///
/// The entry's `inputs` and `outputs` already name the cell's data pins in
/// the order a netlist cell lists its connections (a flip-flop's are `[D]`,
/// or `[D, E]` with an enable). This adds what that order cannot say.
#[derive(Debug, Clone, Default, PartialEq, Eq, Serialize, Deserialize)]
pub struct CellPins {
    /// The cell to instantiate, when it is not the entry's name: a cell
    /// with two useful outputs (a tie cell with a high and a low output)
    /// is one entry per output, both instantiating the same cell.
    #[serde(default)]
    pub physical_cell: Option<String>,
    /// Clock pin of a flip-flop, or gate pin of a latch
    #[serde(default)]
    pub clock: Option<String>,
    /// Asynchronous reset pin
    #[serde(default)]
    pub reset: Option<String>,
    /// The reset pin resets the cell when low. A netlist cell's reset net
    /// is active high, so the net reaches such a pin through an inverter.
    #[serde(default)]
    pub reset_active_low: bool,
}

/// RAM cell capabilities — technology-specific, queried by tech mapper
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct RamCellInfo {
    /// Total bits per block (e.g., 4096 for iCE40, 18432 for ECP5, 36864 for Xilinx)
    pub block_bits: u32,
    /// Supported aspect ratios: (depth, data_width) pairs
    /// e.g., [(256,16), (512,8), (1024,4), (2048,2)] for SB_RAM40_4K
    pub aspect_ratios: Vec<(u32, u32)>,
    /// True dual-port (independent R+W with separate clocks)
    pub true_dual_port: bool,
    /// Has per-bit or per-byte write mask
    pub has_write_mask: bool,
    /// Write mask granularity in bits (1 = per-bit, 8 = per-byte, 0 = none)
    pub write_mask_granularity: u32,
    /// Has output register (adds 1 cycle read latency, improves timing)
    pub has_output_register: bool,
    /// Port pin names for tech mapper wiring (technology-specific)
    pub pin_map: RamPinMap,
}

/// Maps logical memory port functions to physical cell pin names
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct RamPinMap {
    pub read_data: String,
    pub read_addr: String,
    pub read_clk: String,
    pub read_en: String,
    pub read_clk_en: String,
    pub write_data: String,
    pub write_addr: String,
    pub write_clk: String,
    pub write_en: String,
    pub write_clk_en: String,
    #[serde(default)]
    pub write_mask: Option<String>,
}

/// DSP cell capabilities — technology-specific, queried by tech mapper
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct DspCellInfo {
    /// Max A-input width (e.g., 18 for MULT18X18D)
    pub a_width: u32,
    /// Max B-input width (e.g., 18 for MULT18X18D)
    pub b_width: u32,
    /// Product output width (e.g., 36 for MULT18X18D)
    pub p_width: u32,
    /// Has native signed mode (via SIGNEDA/SIGNEDB pins)
    pub supports_signed: bool,
    /// Has input pipeline register stage
    pub has_input_register: bool,
    /// Has internal pipeline register stage
    pub has_pipeline_register: bool,
    /// Has output pipeline register stage
    pub has_output_register: bool,
    /// Port pin names for tech mapper wiring (technology-specific)
    pub pin_map: DspPinMap,
}

/// Maps logical DSP port functions to physical cell pin names
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct DspPinMap {
    /// A-input bus base name (e.g., "A" → A0, A1, ..., A17)
    pub a_input: String,
    /// B-input bus base name (e.g., "B" → B0, B1, ..., B17)
    pub b_input: String,
    /// Product output bus base name (e.g., "P" → P0, P1, ..., P35)
    pub product: String,
    /// Signed-A control pin (e.g., "SIGNEDA")
    #[serde(default)]
    pub signed_a: Option<String>,
    /// Signed-B control pin (e.g., "SIGNEDB")
    #[serde(default)]
    pub signed_b: Option<String>,
    /// Clock pin (e.g., "CLK0")
    #[serde(default)]
    pub clock: Option<String>,
    /// Clock enable pin (e.g., "CE0")
    #[serde(default)]
    pub clock_enable: Option<String>,
    /// Reset pin (e.g., "RST0")
    #[serde(default)]
    pub reset: Option<String>,
    /// Source-A mode pin (e.g., "SOURCEA")
    #[serde(default)]
    pub source_a: Option<String>,
    /// Source-B mode pin (e.g., "SOURCEB")
    #[serde(default)]
    pub source_b: Option<String>,
}

/// PLL cell capabilities — technology-specific, queried by tech mapper
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct PllCellInfo {
    /// Minimum reference clock frequency in MHz
    pub min_input_freq_mhz: f64,
    /// Maximum reference clock frequency in MHz
    pub max_input_freq_mhz: f64,
    /// Minimum output clock frequency in MHz
    pub min_output_freq_mhz: f64,
    /// Maximum output clock frequency in MHz
    pub max_output_freq_mhz: f64,
    /// Number of clock outputs
    pub num_outputs: u32,
    /// Whether the PLL supports external feedback
    pub supports_feedback: bool,
    /// Port pin names for tech mapper wiring
    pub pin_map: PllPinMap,
}

/// Maps logical PLL port functions to physical cell pin names
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct PllPinMap {
    /// Reference clock input (e.g., "REFERENCECLK" / "CLKI")
    pub ref_clk: String,
    /// Primary output clock (e.g., "PLLOUTCORE" / "CLKOP")
    pub out_clk: String,
    /// Lock indicator output (e.g., "LOCK")
    pub lock: String,
    /// Reset input (e.g., "RESETB" / "RST")
    #[serde(default)]
    pub reset: Option<String>,
    /// Bypass input (e.g., "BYPASS")
    #[serde(default)]
    pub bypass: Option<String>,
    /// Feedback clock input (e.g., "CLKFB")
    #[serde(default)]
    pub feedback: Option<String>,
    /// Secondary output clocks (e.g., ["CLKOS", "CLKOS2", "CLKOS3"])
    #[serde(default)]
    pub secondary_outputs: Vec<String>,
    /// Global output (e.g., "PLLOUTGLOBAL" for iCE40)
    #[serde(default)]
    pub global_out: Option<String>,
}

/// Clock buffer cell capabilities
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct ClkBufCellInfo {
    /// Clock input pin name (e.g., "USER_SIGNAL_TO_GLOBAL_BUFFER" / "CLKI")
    pub input: String,
    /// Clock output pin name (e.g., "GLOBAL_BUFFER_OUTPUT" / "CLKO")
    pub output: String,
    /// Whether the buffer has a clock enable pin
    pub has_enable: bool,
    /// Clock enable pin name (e.g., "CE" for DCCA)
    #[serde(default)]
    pub enable: Option<String>,
}

/// Clock divider cell capabilities
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct ClkDivCellInfo {
    /// Clock input pin name (e.g., "CLKI")
    pub clk_input: String,
    /// Clock output pin name (e.g., "CDIVX")
    pub clk_output: String,
    /// Reset pin name (e.g., "RST")
    #[serde(default)]
    pub reset: Option<String>,
    /// Supported clock division ratios
    pub supported_dividers: Vec<f64>,
}

/// IO cell capabilities — technology-specific, queried by tech mapper
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct IoCellInfo {
    /// Supported IO standards (e.g., ["LVCMOS33", "SB_LVCMOS"])
    #[serde(default)]
    pub supported_standards: Vec<String>,
    /// Maximum drive strength in milliamps
    #[serde(default)]
    pub max_drive_strength_ma: Option<u32>,
    /// Supports DDR (double data rate) mode
    #[serde(default)]
    pub supports_ddr: bool,
    /// Supports tristate (output enable) mode
    #[serde(default)]
    pub supports_tristate: bool,
    /// Supports differential signaling (e.g., LVDS)
    #[serde(default)]
    pub supports_differential: bool,
    /// Has input register stage
    #[serde(default)]
    pub has_input_register: bool,
    /// Has output register stage
    #[serde(default)]
    pub has_output_register: bool,
    /// Port pin names for tech mapper wiring (technology-specific)
    pub pin_map: IoPinMap,
}

/// Maps logical IO port functions to physical cell pin names
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct IoPinMap {
    /// Data input from pad (e.g., "D_IN_0", "O")
    #[serde(default)]
    pub data_in: Option<String>,
    /// DDR data input from pad (e.g., "D_IN_1")
    #[serde(default)]
    pub data_in_ddr: Option<String>,
    /// Data output to pad (e.g., "D_OUT_0", "I")
    #[serde(default)]
    pub data_out: Option<String>,
    /// DDR data output to pad (e.g., "D_OUT_1")
    #[serde(default)]
    pub data_out_ddr: Option<String>,
    /// Output enable control (e.g., "OUTPUT_ENABLE", "T")
    #[serde(default)]
    pub output_enable: Option<String>,
    /// Package pin / pad connection (e.g., "PACKAGE_PIN", "B")
    #[serde(default)]
    pub pad: Option<String>,
    /// Input clock for registered IO (e.g., "INPUT_CLK")
    #[serde(default)]
    pub input_clk: Option<String>,
    /// Output clock for registered IO (e.g., "OUTPUT_CLK")
    #[serde(default)]
    pub output_clk: Option<String>,
    /// Clock enable (e.g., "CLOCK_ENABLE")
    #[serde(default)]
    pub clock_enable: Option<String>,
    /// Latch input value (e.g., "LATCH_INPUT_VALUE")
    #[serde(default)]
    pub latch_input: Option<String>,
}

/// Timing characteristics for a cell
#[derive(Debug, Clone, Default, Serialize, Deserialize)]
pub struct CellTiming {
    /// Timing arcs: maps "input_pin->output_pin" to timing arc (typical/default corner)
    #[serde(default)]
    pub arcs: IndexMap<String, TimingArc>,
    /// Corner-specific timing overrides
    #[serde(default)]
    pub corners: IndexMap<TimingCorner, CornerTiming>,
}

/// Corner-specific timing data
#[derive(Debug, Clone, Default, Serialize, Deserialize)]
pub struct CornerTiming {
    /// Operating conditions for this corner
    #[serde(default)]
    pub conditions: Option<CornerConditions>,
    /// Timing arcs for this corner (overrides default arcs)
    #[serde(default)]
    pub arcs: IndexMap<String, TimingArc>,
    /// Setup time override (for sequential cells)
    #[serde(default)]
    pub setup_ps: Option<u32>,
    /// Hold time override (for sequential cells)
    #[serde(default)]
    pub hold_ps: Option<u32>,
    /// Clock-to-Q override (for sequential cells)
    #[serde(default)]
    pub clk_to_q_ps: Option<u32>,
}

/// Operating conditions for a timing corner
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct CornerConditions {
    /// Temperature in Celsius
    pub temperature_c: f64,
    /// Voltage in volts
    pub voltage_v: f64,
}

/// Timing corner enumeration (SPICE-style naming)
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Serialize, Deserialize)]
pub enum TimingCorner {
    /// Typical-Typical (nominal)
    #[serde(rename = "tt")]
    TT,
    /// Slow-Slow (worst case for setup, high temperature)
    #[serde(rename = "ss")]
    SS,
    /// Fast-Fast (worst case for hold, low temperature)
    #[serde(rename = "ff")]
    FF,
    /// Slow NMOS, Fast PMOS
    #[serde(rename = "sf")]
    SF,
    /// Fast NMOS, Slow PMOS
    #[serde(rename = "fs")]
    FS,
    /// Slow-Slow at low voltage (ultra-worst case)
    #[serde(rename = "ss_lv")]
    SSLV,
    /// Fast-Fast at high voltage
    #[serde(rename = "ff_hv")]
    FFHV,
}

impl TimingCorner {
    /// Get default operating conditions for this corner
    pub fn default_conditions(&self) -> CornerConditions {
        match self {
            TimingCorner::TT => CornerConditions {
                temperature_c: 25.0,
                voltage_v: 1.0,
            },
            TimingCorner::SS => CornerConditions {
                temperature_c: 125.0,
                voltage_v: 0.9,
            },
            TimingCorner::FF => CornerConditions {
                temperature_c: -40.0,
                voltage_v: 1.1,
            },
            TimingCorner::SF => CornerConditions {
                temperature_c: 25.0,
                voltage_v: 1.0,
            },
            TimingCorner::FS => CornerConditions {
                temperature_c: 25.0,
                voltage_v: 1.0,
            },
            TimingCorner::SSLV => CornerConditions {
                temperature_c: 125.0,
                voltage_v: 0.81,
            },
            TimingCorner::FFHV => CornerConditions {
                temperature_c: -40.0,
                voltage_v: 1.21,
            },
        }
    }

    /// Get corner name as string
    pub fn as_str(&self) -> &'static str {
        match self {
            TimingCorner::TT => "tt",
            TimingCorner::SS => "ss",
            TimingCorner::FF => "ff",
            TimingCorner::SF => "sf",
            TimingCorner::FS => "fs",
            TimingCorner::SSLV => "ss_lv",
            TimingCorner::FFHV => "ff_hv",
        }
    }

    /// Is this a setup-critical corner (slow)?
    pub fn is_setup_critical(&self) -> bool {
        matches!(self, TimingCorner::SS | TimingCorner::SSLV)
    }

    /// Is this a hold-critical corner (fast)?
    pub fn is_hold_critical(&self) -> bool {
        matches!(self, TimingCorner::FF | TimingCorner::FFHV)
    }
}

impl std::str::FromStr for TimingCorner {
    type Err = String;

    fn from_str(s: &str) -> Result<Self, Self::Err> {
        match s.to_lowercase().as_str() {
            "tt" | "typical" => Ok(TimingCorner::TT),
            "ss" | "slow" => Ok(TimingCorner::SS),
            "ff" | "fast" => Ok(TimingCorner::FF),
            "sf" => Ok(TimingCorner::SF),
            "fs" => Ok(TimingCorner::FS),
            "ss_lv" | "sslv" => Ok(TimingCorner::SSLV),
            "ff_hv" | "ffhv" => Ok(TimingCorner::FFHV),
            _ => Err(format!("Unknown timing corner: {}", s)),
        }
    }
}

/// A timing arc from input to output
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct TimingArc {
    /// Rise delay: base_ps + (slope_ps_per_ff * load_capacitance_ff)
    pub rise_base_ps: u32,
    pub rise_slope_ps_per_ff: f64,

    /// Fall delay: base_ps + (slope_ps_per_ff * load_capacitance_ff)
    pub fall_base_ps: u32,
    pub fall_slope_ps_per_ff: f64,
}

impl TimingArc {
    /// Create a symmetric timing arc (same rise/fall)
    pub fn symmetric(base_ps: u32, slope_ps_per_ff: f64) -> Self {
        Self {
            rise_base_ps: base_ps,
            rise_slope_ps_per_ff: slope_ps_per_ff,
            fall_base_ps: base_ps,
            fall_slope_ps_per_ff: slope_ps_per_ff,
        }
    }

    /// Calculate rise delay for a given load capacitance
    pub fn rise_delay_ps(&self, load_ff: f64) -> f64 {
        self.rise_base_ps as f64 + self.rise_slope_ps_per_ff * load_ff
    }

    /// Calculate fall delay for a given load capacitance
    pub fn fall_delay_ps(&self, load_ff: f64) -> f64 {
        self.fall_base_ps as f64 + self.fall_slope_ps_per_ff * load_ff
    }

    /// Calculate average delay for a given load capacitance
    pub fn avg_delay_ps(&self, load_ff: f64) -> f64 {
        (self.rise_delay_ps(load_ff) + self.fall_delay_ps(load_ff)) / 2.0
    }

    /// Scale timing arc by a factor (for derating)
    pub fn scaled(&self, factor: f64) -> Self {
        Self {
            rise_base_ps: (self.rise_base_ps as f64 * factor) as u32,
            rise_slope_ps_per_ff: self.rise_slope_ps_per_ff * factor,
            fall_base_ps: (self.fall_base_ps as f64 * factor) as u32,
            fall_slope_ps_per_ff: self.fall_slope_ps_per_ff * factor,
        }
    }
}

impl CellTiming {
    /// Get timing arc for a specific corner
    ///
    /// Returns corner-specific timing if available, otherwise falls back to default.
    pub fn get_arc(&self, arc_name: &str, corner: Option<TimingCorner>) -> Option<&TimingArc> {
        if let Some(c) = corner {
            // Try corner-specific first
            if let Some(corner_timing) = self.corners.get(&c) {
                if let Some(arc) = corner_timing.arcs.get(arc_name) {
                    return Some(arc);
                }
            }
        }
        // Fall back to default
        self.arcs.get(arc_name)
    }

    /// Get all timing arcs for a specific corner
    pub fn get_arcs(&self, corner: Option<TimingCorner>) -> &IndexMap<String, TimingArc> {
        if let Some(c) = corner {
            if let Some(corner_timing) = self.corners.get(&c) {
                if !corner_timing.arcs.is_empty() {
                    return &corner_timing.arcs;
                }
            }
        }
        &self.arcs
    }

    /// Get list of available corners (including default TT)
    pub fn available_corners(&self) -> Vec<TimingCorner> {
        let mut corners: Vec<TimingCorner> = self.corners.keys().copied().collect();
        if !corners.contains(&TimingCorner::TT) && !self.arcs.is_empty() {
            corners.insert(0, TimingCorner::TT);
        }
        corners.sort_by_key(|c| c.as_str());
        corners
    }

    /// Check if timing data exists for a specific corner
    pub fn has_corner(&self, corner: TimingCorner) -> bool {
        self.corners.contains_key(&corner) || (corner == TimingCorner::TT && !self.arcs.is_empty())
    }
}

fn default_drive_strength() -> u8 {
    1
}

impl LibraryCell {
    /// Create a simple combinational cell
    pub fn new_comb(name: &str, function: CellFunction, fit: f64) -> Self {
        let (inputs, outputs) = function.default_pins();
        Self {
            name: name.to_string(),
            function,
            fit,
            area: None,
            transistor_count: None,
            inputs,
            outputs,
            failure_modes: Vec::new(),
            drive_strength: 1,
            max_output_current_ua: None,
            output_capacitance_ff: None,
            input_capacitance_ff: None,
            max_fanout: None,
            min_voltage_mv: None,
            nominal_voltage_mv: None,
            timing_margin_voltage_mv: None,
            voltage_delay_coefficient: None,
            voltage_sensitivity: None,
            timing: None,
            setup_ps: None,
            hold_ps: None,
            clk_to_q_ps: None,
            drive: None,
            tables: None,
            buffers_loads: false,
            ram_info: None,
            dsp_info: None,
            pll_info: None,
            clk_buf_info: None,
            clk_div_info: None,
            io_info: None,
            lut_init: None,
            feedback_input: None,
            pins: None,
        }
    }

    /// The name of the cell a netlist instantiates for this entry
    pub fn physical_name(&self) -> &str {
        self.pins
            .as_ref()
            .and_then(|p| p.physical_cell.as_deref())
            .unwrap_or(&self.name)
    }

    /// Create a cell with specified drive strength
    pub fn with_drive_strength(mut self, strength: u8) -> Self {
        self.drive_strength = strength;
        // Scale max fanout and current with drive strength
        if let Some(fanout) = self.max_fanout {
            self.max_fanout = Some(fanout * strength as u32);
        }
        if let Some(current) = self.max_output_current_ua {
            self.max_output_current_ua = Some(current * strength as u32);
        }
        self
    }

    /// Set electrical characteristics
    pub fn with_electrical(
        mut self,
        max_current_ua: u32,
        input_cap_ff: u32,
        output_cap_ff: u32,
        max_fanout: u32,
    ) -> Self {
        self.max_output_current_ua = Some(max_current_ua);
        self.input_capacitance_ff = Some(input_cap_ff);
        self.output_capacitance_ff = Some(output_cap_ff);
        self.max_fanout = Some(max_fanout);
        self
    }

    /// Set voltage margin characteristics for power domain simulation
    ///
    /// # Arguments
    /// * `nominal_mv` - Nominal operating voltage (e.g., 1000 for 1.0V)
    /// * `min_mv` - Minimum operating voltage (cell fails below this)
    /// * `timing_margin_mv` - Voltage below which timing degrades
    /// * `delay_coeff` - Delay increase per 100mV drop (e.g., 0.15 = 15%)
    /// * `sensitivity` - Brownout sensitivity (1 = fails first, 10 = most robust)
    pub fn with_voltage_margins(
        mut self,
        nominal_mv: u16,
        min_mv: u16,
        timing_margin_mv: u16,
        delay_coeff: f64,
        sensitivity: u8,
    ) -> Self {
        self.nominal_voltage_mv = Some(nominal_mv);
        self.min_voltage_mv = Some(min_mv);
        self.timing_margin_voltage_mv = Some(timing_margin_mv);
        self.voltage_delay_coefficient = Some(delay_coeff);
        self.voltage_sensitivity = Some(sensitivity);
        self
    }

    /// Check if the cell will fail at a given voltage
    pub fn will_fail_at_voltage(&self, voltage_mv: u16) -> bool {
        if let Some(min) = self.min_voltage_mv {
            voltage_mv < min
        } else {
            // Default: assume cell needs at least 70% of nominal
            let nominal = self.nominal_voltage_mv.unwrap_or(1000);
            voltage_mv < (nominal * 70 / 100)
        }
    }

    /// Calculate delay multiplier at a given voltage
    /// Returns 1.0 at nominal voltage, increases as voltage drops
    pub fn delay_multiplier_at_voltage(&self, voltage_mv: u16) -> f64 {
        let nominal = self.nominal_voltage_mv.unwrap_or(1000);
        let timing_margin = self.timing_margin_voltage_mv.unwrap_or(nominal * 90 / 100);
        let coeff = self.voltage_delay_coefficient.unwrap_or(0.15);

        if voltage_mv >= timing_margin {
            1.0 // No delay increase above timing margin
        } else if voltage_mv < self.min_voltage_mv.unwrap_or(nominal * 70 / 100) {
            f64::INFINITY // Cell fails - infinite delay
        } else {
            // Linear delay increase between timing margin and min voltage
            let drop_mv = (timing_margin - voltage_mv) as f64;
            1.0 + (drop_mv / 100.0) * coeff
        }
    }

    /// Get voltage sensitivity for brownout ordering (lower = more sensitive)
    pub fn get_voltage_sensitivity(&self) -> u8 {
        self.voltage_sensitivity.unwrap_or(5) // Default mid-range sensitivity
    }

    /// Calculate maximum fanout based on load capacitance
    /// Returns number of loads this cell can drive
    pub fn calculate_max_fanout(&self, load_cap_per_pin_ff: u32) -> u32 {
        // If we have explicit max fanout, use it
        if let Some(fanout) = self.max_fanout {
            return fanout;
        }
        // Otherwise estimate from current capability
        // Typical: 4 loads per X1 cell at 10fF per load
        let base_fanout = 4u32;
        base_fanout * self.drive_strength as u32
    }

    /// Create a cell with default stuck-at failure modes
    pub fn with_default_failure_modes(mut self) -> Self {
        self.failure_modes = vec![
            LibraryFailureMode::new("stuck_at_0", self.fit * 0.5, FaultType::StuckAt0),
            LibraryFailureMode::new("stuck_at_1", self.fit * 0.5, FaultType::StuckAt1),
        ];
        self
    }

    /// Calculate derated FIT rate for specific operating conditions
    ///
    /// Applies Arrhenius temperature acceleration, voltage stress,
    /// and process corner factors to the base FIT rate.
    ///
    /// # Arguments
    /// * `conditions` - Target operating conditions
    /// * `ref_temp_c` - Library reference temperature (default 25°C if None)
    /// * `ref_voltage_v` - Library reference voltage (default 1.0V if None)
    pub fn derated_fit(
        &self,
        conditions: &OperatingConditions,
        ref_temp_c: Option<f64>,
        ref_voltage_v: Option<f64>,
    ) -> f64 {
        let ref_temp = ref_temp_c.unwrap_or(25.0);
        let ref_voltage = ref_voltage_v.unwrap_or(1.0);
        let factors = DeratingFactors::calculate(conditions, ref_temp, ref_voltage);
        self.fit * factors.combined_factor
    }

    /// Calculate derated FIT with derating factors struct
    pub fn derated_fit_with_factors(&self, factors: &DeratingFactors) -> f64 {
        self.fit * factors.combined_factor
    }

    /// Calculate derated failure modes for specific operating conditions
    ///
    /// Returns failure modes with FIT rates adjusted for operating conditions.
    pub fn derated_failure_modes(
        &self,
        conditions: &OperatingConditions,
        ref_temp_c: Option<f64>,
        ref_voltage_v: Option<f64>,
    ) -> Vec<LibraryFailureMode> {
        let ref_temp = ref_temp_c.unwrap_or(25.0);
        let ref_voltage = ref_voltage_v.unwrap_or(1.0);
        let factors = DeratingFactors::calculate(conditions, ref_temp, ref_voltage);

        self.failure_modes
            .iter()
            .map(|fm| {
                let mut derated = fm.clone();
                derated.fit *= factors.combined_factor;
                derated
            })
            .collect()
    }
}

/// Cell function type
#[derive(Debug, Clone, PartialEq, Eq, Hash, Serialize, Deserialize)]
pub enum CellFunction {
    // Basic gates
    Inv,
    Nand2,
    Nand3,
    Nand4,
    Nor2,
    Nor3,
    Nor4,
    And2,
    And3,
    And4,
    Or2,
    Or3,
    Or4,
    Xor2,
    Xnor2,
    Buf,
    AndNot, // a & ~b
    OrNot,  // a | ~b

    // Complex gates
    Aoi21, // AND-OR-Invert: ~((a & b) | c)
    Aoi22, // ~((a & b) | (c & d))
    Oai21, // OR-AND-Invert: ~((a | b) & c)
    Oai22, // ~((a | b) & (c | d))

    // Lookup tables (FPGA)
    /// 4-input lookup table — implements ANY Boolean function of up to 4 inputs
    Lut4,
    /// 5-input lookup table — ANY Boolean function of up to 5 inputs. On
    /// devices whose logic slice pairs two 4-input LUTs with a mux (Lattice
    /// PFUMX, Nexus WIDEFN9), it is that pair: one LUT per value of the
    /// fifth input.
    Lut5,
    /// 6-input lookup table — implements ANY Boolean function of up to 6 inputs
    Lut6,

    // Multiplexers
    Mux2,
    Mux4,

    /// A single-output combinational cell given by its truth table, for
    /// the cells of a standard cell library that none of the named gates
    /// describes (`a21o`, `o211ai`, `nand2b`, `mux2i`, ...). Bit `r` of
    /// `table` is the output at input row `r`, where bit `k` of `r` is the
    /// cell's input `k` in the order the library lists its pins. At most 6
    /// inputs.
    Table {
        inputs: u8,
        table: u64,
    },

    // Arithmetic
    HalfAdder,
    FullAdder,
    Adder(u32), // N-bit adder
    /// Dedicated carry propagation cell (FPGA carry chain)
    /// Inputs: a, b, cin; Output: cout
    /// Used with LUT4 that computes sum = a XOR b XOR cin
    Carry,
    /// Lattice two-bit carry cell (Nexus `CCU2`, ECP5 `CCU2C`).
    ///
    /// Inputs: A0, B0, C0, D0, A1, B1, C1, D1, CIN; outputs: S0, S1, COUT.
    /// Each half `i` has a LUT4 `P_i = INITi(Ai, Bi, Ci, Di)` (propagate) and a
    /// LUT3 `G_i = INITi[7:0](Ai, Bi, Ci)` (generate). With `INJECT = "NO"`:
    /// `S_i = P_i ^ c_i`, `c_{i+1} = P_i ? c_i : G_i`, `c_0 = CIN`, `COUT = c_2`.
    /// The truth tables live in the cell's `INIT0` / `INIT1` parameters.
    Ccu2,

    // Floating-Point (IEEE 754 soft macros)
    /// FP32 Adder: result = a + b
    FpAdd32,
    /// FP32 Subtractor: result = a - b
    FpSub32,
    /// FP32 Multiplier: result = a * b
    FpMul32,
    /// FP32 Divider: result = a / b
    FpDiv32,
    /// FP32 Less-than: result = a < b (1-bit output)
    FpLt32,
    /// FP32 Greater-than: result = a > b (1-bit output)
    FpGt32,
    /// FP32 Less-than-or-equal: result = a <= b (1-bit output)
    FpLe32,
    /// FP32 Greater-than-or-equal: result = a >= b (1-bit output)
    FpGe32,

    // Sequential
    Dff,
    DffR,  // DFF with reset
    DffE,  // DFF with enable
    DffRE, // DFF with reset and enable
    Latch,

    // Memory
    /// RAM/BRAM cell (vendor-specific block RAM primitive)
    Ram,
    /// 16-word × 4-bit distributed (LUT) RAM with a synchronous write port
    /// and an asynchronous read port (Lattice Nexus `DPR16X4`, ECP5
    /// `DPR16X4C`).
    ///
    /// Inputs: DI0..DI3, WAD0..WAD3, WRE, RAD0..RAD3; output: DO0..DO3; the
    /// write clock WCK is the cell's clock. On a rising WCK edge with WRE
    /// high, `mem[WAD] = DI`; `DO = mem[RAD]` at all times.
    DistRam16x4,

    /// DSP/multiplier hard block (vendor-specific DSP primitive)
    Dsp,

    // Clock infrastructure
    /// Global clock buffer (SB_GB on iCE40, DCCA on ECP5)
    ClkBuf,
    /// A buffer a PDK keeps for adding delay (hold repair): logic is never
    /// mapped onto it
    DelayBuf,
    /// An antenna diode of a PDK: one pin, on a diffusion, and no output.
    /// Put on a net beside a gate after routing, where the net's metal
    /// would otherwise charge the gate while the chip is made; no logic
    Diode,
    /// Phase-locked loop (SB_PLL40_CORE on iCE40, EHXPLLL on ECP5)
    Pll,
    /// Clock divider (CLKDIVF on ECP5)
    ClkDiv,

    // Tristate
    Tristate,

    // Power infrastructure
    /// Level shifter: Low-to-High voltage translation
    LevelShifterLH,
    /// Level shifter: High-to-Low voltage translation
    LevelShifterHL,
    /// Isolation cell with AND (clamps to 0)
    IsolationAnd,
    /// Isolation cell with OR (clamps to 1)
    IsolationOr,
    /// Isolation cell with latch (holds last value)
    IsolationLatch,
    /// Retention flip-flop (with balloon latch)
    RetentionDff,
    /// Retention flip-flop with reset
    RetentionDffR,
    /// Power switch header (PMOS, VDD side)
    PowerSwitchHeader,
    /// Power switch footer (NMOS, VSS side)
    PowerSwitchFooter,
    /// Always-on buffer
    AlwaysOnBuf,

    // Tie cells (constant outputs)
    /// Tie-high cell: outputs constant 1
    TieHigh,
    /// Tie-low cell: outputs constant 0
    TieLow,

    // I/O Pads - Digital
    /// Input pad: external → core (with ESD protection)
    InputPad,
    /// Output pad: core → external (with ESD protection)
    OutputPad,
    /// Bidirectional pad: both directions with enable
    BidirPad,
    /// Clock input pad: low-jitter clock input with ESD
    ClockPad,

    // I/O Pads - Power
    /// Power pad: VDD with ESD protection
    PowerPad,
    /// Ground pad: VSS with ESD protection
    GroundPad,

    // I/O Pads - Analog
    /// Analog pad: analog pass-through with ESD
    AnalogPad,

    // I/O Pads - Integrated LDO
    /// Power pad with integrated Low Dropout Regulator
    PowerPadLdo,

    // === NCL (Null Convention Logic) ===
    /// C-element (Muller gate): Q = (A&B) | (Q & (A|B))
    /// On FPGA, implemented as a LUT with output-to-input feedback.
    /// The library cell carries the lut_init and feedback_input fields
    /// so the mapper doesn't need to know the LUT encoding.
    CElement,

    // NCL Threshold Gates
    /// TH12: 1-of-2 threshold gate (OR with hysteresis)
    Th12,
    /// TH22: 2-of-2 threshold gate (C-element/Muller gate)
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
        /// Threshold value
        m: u8,
        /// Number of inputs
        n: u8,
    },
    /// NCL Completion detection tree
    NclCompletion {
        /// Width (number of dual-rail signals)
        width: u32,
    },

    // Custom/vendor-specific
    Custom(String),

    /// Blackbox cell (vendor IP, analog macro, etc.)
    /// Contains the cell name and port information
    Blackbox {
        /// The blackbox cell/module name
        name: String,
        /// Input port names
        inputs: Vec<String>,
        /// Output port names
        outputs: Vec<String>,
    },
}

impl CellFunction {
    /// Returns true if this cell function can be represented in an AIG.
    ///
    /// Physical/technology-specific cells (RAM, DSP, PLL, clock infrastructure),
    /// NCL threshold gates, and blackbox cells cannot be decomposed into
    /// AND-inverter graphs and must be extracted before AIG optimization.
    pub fn is_aig_compatible(&self) -> bool {
        match self {
            // Physical/technology cells — panic in AigBuilder
            CellFunction::ClkBuf
            | CellFunction::DelayBuf
            | CellFunction::Diode
            | CellFunction::Pll
            | CellFunction::ClkDiv
            | CellFunction::Ram
            | CellFunction::DistRam16x4
            | CellFunction::Dsp
            | CellFunction::Blackbox { .. } => false,

            // NCL threshold gates — stateful (hysteresis), not representable in AIG
            CellFunction::CElement
            | CellFunction::Th12
            | CellFunction::Th22
            | CellFunction::Th13
            | CellFunction::Th23
            | CellFunction::Th33
            | CellFunction::Th14
            | CellFunction::Th24
            | CellFunction::Th34
            | CellFunction::Th44
            | CellFunction::Thmn { .. }
            | CellFunction::NclCompletion { .. } => false,

            // FP soft macros — AigBuilder passes them through (lossy), extract instead
            CellFunction::FpAdd32
            | CellFunction::FpSub32
            | CellFunction::FpMul32
            | CellFunction::FpDiv32
            | CellFunction::FpLt32
            | CellFunction::FpGt32
            | CellFunction::FpLe32
            | CellFunction::FpGe32 => false,

            // LUT cells — FPGA output primitives, not decomposable into AIG
            CellFunction::Lut4 | CellFunction::Lut5 | CellFunction::Lut6 => false,

            // Arithmetic primitives — preserve carry chain structure, optimize via datapath pass
            CellFunction::FullAdder
            | CellFunction::HalfAdder
            | CellFunction::Carry
            | CellFunction::Ccu2 => false,

            // I/O pads — physical interface cells, not representable in AIG
            CellFunction::InputPad
            | CellFunction::OutputPad
            | CellFunction::BidirPad
            | CellFunction::ClockPad => false,

            // Tie cells — constant generators, must be preserved
            CellFunction::TieHigh | CellFunction::TieLow => false,

            // Tristate — has high-impedance state, not AIG-representable
            CellFunction::Tristate => false,

            // Custom — unknown to AIG decomposition, AigBuilder would destroy the logic
            CellFunction::Custom(_) => false,

            // Everything else: basic gates, complex gates, muxes, arithmetic,
            // sequential, power infrastructure, etc.
            _ => true,
        }
    }

    /// Get default input/output pin names for this function
    pub fn default_pins(&self) -> (Vec<String>, Vec<String>) {
        match self {
            CellFunction::Inv => (vec!["a".into()], vec!["y".into()]),
            CellFunction::Buf => (vec!["a".into()], vec!["y".into()]),
            CellFunction::Nand2
            | CellFunction::Nor2
            | CellFunction::And2
            | CellFunction::Or2
            | CellFunction::Xor2
            | CellFunction::Xnor2
            | CellFunction::AndNot
            | CellFunction::OrNot => (vec!["a".into(), "b".into()], vec!["y".into()]),
            CellFunction::Nand3 | CellFunction::Nor3 | CellFunction::And3 | CellFunction::Or3 => {
                (vec!["a".into(), "b".into(), "c".into()], vec!["y".into()])
            }
            CellFunction::Nand4 | CellFunction::Nor4 | CellFunction::And4 | CellFunction::Or4 => (
                vec!["a".into(), "b".into(), "c".into(), "d".into()],
                vec!["y".into()],
            ),
            CellFunction::Aoi21 | CellFunction::Oai21 => {
                (vec!["a".into(), "b".into(), "c".into()], vec!["y".into()])
            }
            CellFunction::Aoi22 | CellFunction::Oai22 => (
                vec!["a".into(), "b".into(), "c".into(), "d".into()],
                vec!["y".into()],
            ),
            CellFunction::Lut4 => (
                vec!["I0".into(), "I1".into(), "I2".into(), "I3".into()],
                vec!["O".into()],
            ),
            CellFunction::Lut5 => (
                vec![
                    "I0".into(),
                    "I1".into(),
                    "I2".into(),
                    "I3".into(),
                    "I4".into(),
                ],
                vec!["O".into()],
            ),
            CellFunction::Lut6 => (
                vec![
                    "I0".into(),
                    "I1".into(),
                    "I2".into(),
                    "I3".into(),
                    "I4".into(),
                    "I5".into(),
                ],
                vec!["O".into()],
            ),
            CellFunction::Mux2 => (
                vec!["sel".into(), "d0".into(), "d1".into()],
                vec!["y".into()],
            ),
            CellFunction::Table { inputs, .. } => (
                (0..*inputs).map(|i| format!("i{i}")).collect(),
                vec!["y".into()],
            ),
            CellFunction::Mux4 => (
                vec![
                    "sel0".into(),
                    "sel1".into(),
                    "d0".into(),
                    "d1".into(),
                    "d2".into(),
                    "d3".into(),
                ],
                vec!["y".into()],
            ),
            CellFunction::HalfAdder => (
                vec!["a".into(), "b".into()],
                vec!["sum".into(), "cout".into()],
            ),
            CellFunction::FullAdder => (
                vec!["a".into(), "b".into(), "cin".into()],
                vec!["sum".into(), "cout".into()],
            ),
            CellFunction::Carry => (
                vec!["a".into(), "b".into(), "cin".into()],
                vec!["cout".into()],
            ),
            CellFunction::Ccu2 => (
                vec![
                    "A0".into(),
                    "B0".into(),
                    "C0".into(),
                    "D0".into(),
                    "A1".into(),
                    "B1".into(),
                    "C1".into(),
                    "D1".into(),
                    "CIN".into(),
                ],
                vec!["S0".into(), "S1".into(), "COUT".into()],
            ),
            CellFunction::Adder(n) => {
                let mut inputs = Vec::new();
                for i in 0..*n {
                    inputs.push(format!("a{}", i));
                    inputs.push(format!("b{}", i));
                }
                inputs.push("cin".into());
                let mut outputs = Vec::new();
                for i in 0..*n {
                    outputs.push(format!("sum{}", i));
                }
                outputs.push("cout".into());
                (inputs, outputs)
            }
            CellFunction::Dff => (vec!["clk".into(), "d".into()], vec!["q".into()]),
            CellFunction::DffR => (
                vec!["clk".into(), "d".into(), "rst".into()],
                vec!["q".into()],
            ),
            CellFunction::DffE => (
                vec!["clk".into(), "d".into(), "en".into()],
                vec!["q".into()],
            ),
            CellFunction::DffRE => (
                vec!["clk".into(), "d".into(), "rst".into(), "en".into()],
                vec!["q".into()],
            ),
            CellFunction::Latch => (vec!["en".into(), "d".into()], vec!["q".into()]),
            CellFunction::DistRam16x4 => {
                let mut inputs: Vec<String> = (0..4).map(|i| format!("DI{}", i)).collect();
                inputs.extend((0..4).map(|i| format!("WAD{}", i)));
                inputs.push("WRE".into());
                inputs.extend((0..4).map(|i| format!("RAD{}", i)));
                (inputs, (0..4).map(|i| format!("DO{}", i)).collect())
            }
            CellFunction::Ram => {
                // Default RAM pins — overridden by library cell's explicit pin lists
                (
                    vec![
                        "RADDR".into(),
                        "RCLK".into(),
                        "RCLKE".into(),
                        "RE".into(),
                        "WDATA".into(),
                        "WADDR".into(),
                        "WCLK".into(),
                        "WCLKE".into(),
                        "WE".into(),
                    ],
                    vec!["RDATA".into()],
                )
            }
            CellFunction::Dsp => {
                // Default DSP pins — overridden by library cell's explicit pin lists
                (
                    vec!["A".into(), "B".into(), "SIGNEDA".into(), "SIGNEDB".into()],
                    vec!["P".into()],
                )
            }
            CellFunction::ClkBuf => (vec!["clk_in".into()], vec!["clk_out".into()]),
            CellFunction::DelayBuf => (vec!["a".into()], vec!["y".into()]),
            CellFunction::Diode => (vec!["a".into()], vec![]),
            CellFunction::Pll => (
                vec!["ref_clk".into(), "reset".into()],
                vec!["out_clk".into(), "lock".into()],
            ),
            CellFunction::ClkDiv => (vec!["clk_in".into(), "rst".into()], vec!["clk_out".into()]),
            CellFunction::Tristate => (vec!["a".into(), "en".into()], vec!["y".into()]),
            // Power infrastructure
            CellFunction::LevelShifterLH | CellFunction::LevelShifterHL => {
                (vec!["a".into()], vec!["y".into()])
            }
            CellFunction::IsolationAnd | CellFunction::IsolationOr => {
                (vec!["a".into(), "iso_en".into()], vec!["y".into()])
            }
            CellFunction::IsolationLatch => (vec!["a".into(), "iso_en".into()], vec!["y".into()]),
            CellFunction::RetentionDff => (
                vec!["clk".into(), "d".into(), "save".into(), "restore".into()],
                vec!["q".into()],
            ),
            CellFunction::RetentionDffR => (
                vec![
                    "clk".into(),
                    "d".into(),
                    "rst".into(),
                    "save".into(),
                    "restore".into(),
                ],
                vec!["q".into()],
            ),
            CellFunction::PowerSwitchHeader | CellFunction::PowerSwitchFooter => {
                (vec!["en".into()], Vec::new()) // Controls power rail, no logic output
            }
            CellFunction::AlwaysOnBuf => (vec!["a".into()], vec!["y".into()]),
            // Tie cells have no inputs, just output
            CellFunction::TieHigh | CellFunction::TieLow => (Vec::new(), vec!["y".into()]),
            // I/O Pads
            CellFunction::InputPad => (vec!["pad".into()], vec!["core".into()]),
            CellFunction::OutputPad => (vec!["core".into(), "oe".into()], vec!["pad".into()]),
            CellFunction::BidirPad => (
                vec!["core_out".into(), "oe".into()],
                vec!["pad".into(), "core_in".into()],
            ),
            CellFunction::ClockPad => (vec!["pad".into()], vec!["core_clk".into()]),
            CellFunction::PowerPad => (vec!["pad_vdd".into()], vec!["core_vdd".into()]),
            CellFunction::GroundPad => (vec!["pad_vss".into()], vec!["core_vss".into()]),
            CellFunction::AnalogPad => (vec!["pad".into()], vec!["core".into()]),
            CellFunction::PowerPadLdo => (
                vec!["pad_vin".into(), "enable".into()],
                vec!["core_vout".into(), "pgood".into()],
            ),
            CellFunction::Custom(_) => (Vec::new(), Vec::new()),
            CellFunction::Blackbox {
                inputs, outputs, ..
            } => (inputs.clone(), outputs.clone()),
            // Floating-Point soft macros: 64 inputs (a0-a31, b0-b31), 32 outputs (y0-y31)
            CellFunction::FpAdd32
            | CellFunction::FpSub32
            | CellFunction::FpMul32
            | CellFunction::FpDiv32 => {
                let mut inputs = Vec::with_capacity(64);
                for i in 0..32 {
                    inputs.push(format!("a{}", i));
                }
                for i in 0..32 {
                    inputs.push(format!("b{}", i));
                }
                let outputs: Vec<String> = (0..32).map(|i| format!("y{}", i)).collect();
                (inputs, outputs)
            }
            // FP32 Comparisons: 64 inputs (a0-a31, b0-b31), 1 output
            CellFunction::FpLt32
            | CellFunction::FpGt32
            | CellFunction::FpLe32
            | CellFunction::FpGe32 => {
                let mut inputs = Vec::with_capacity(64);
                for i in 0..32 {
                    inputs.push(format!("a{}", i));
                }
                for i in 0..32 {
                    inputs.push(format!("b{}", i));
                }
                (inputs, vec!["y".into()])
            }
            // NCL Threshold Gates
            CellFunction::Th12 => (vec!["a".into(), "b".into()], vec!["y".into()]),
            CellFunction::CElement => (vec!["a".into(), "b".into()], vec!["q".into()]),
            CellFunction::Th22 => (vec!["a".into(), "b".into()], vec!["y".into()]),
            CellFunction::Th13 => (vec!["a".into(), "b".into(), "c".into()], vec!["y".into()]),
            CellFunction::Th23 => (vec!["a".into(), "b".into(), "c".into()], vec!["y".into()]),
            CellFunction::Th33 => (vec!["a".into(), "b".into(), "c".into()], vec!["y".into()]),
            CellFunction::Th14 => (
                vec!["a".into(), "b".into(), "c".into(), "d".into()],
                vec!["y".into()],
            ),
            CellFunction::Th24 => (
                vec!["a".into(), "b".into(), "c".into(), "d".into()],
                vec!["y".into()],
            ),
            CellFunction::Th34 => (
                vec!["a".into(), "b".into(), "c".into(), "d".into()],
                vec!["y".into()],
            ),
            CellFunction::Th44 => (
                vec!["a".into(), "b".into(), "c".into(), "d".into()],
                vec!["y".into()],
            ),
            CellFunction::Thmn { m: _, n } => {
                let inputs: Vec<String> = (0..*n).map(|i| format!("a{}", i)).collect();
                (inputs, vec!["y".into()])
            }
            CellFunction::NclCompletion { width } => {
                // Completion detector: dual-rail inputs (t0,f0,t1,f1,...) and single output
                let mut inputs = Vec::with_capacity((*width * 2) as usize);
                for i in 0..*width {
                    inputs.push(format!("t{}", i));
                    inputs.push(format!("f{}", i));
                }
                (inputs, vec!["complete".into()])
            }
        }
    }

    /// Check if this is a sequential cell
    pub fn is_sequential(&self) -> bool {
        matches!(
            self,
            CellFunction::Dff
                | CellFunction::DffR
                | CellFunction::DffE
                | CellFunction::DffRE
                | CellFunction::Latch
                | CellFunction::Ram
                | CellFunction::DistRam16x4
                | CellFunction::RetentionDff
                | CellFunction::RetentionDffR
                | CellFunction::IsolationLatch
        )
    }

    /// Check if this is a power infrastructure cell
    pub fn is_power_infrastructure(&self) -> bool {
        matches!(
            self,
            CellFunction::LevelShifterLH
                | CellFunction::LevelShifterHL
                | CellFunction::IsolationAnd
                | CellFunction::IsolationOr
                | CellFunction::IsolationLatch
                | CellFunction::RetentionDff
                | CellFunction::RetentionDffR
                | CellFunction::PowerSwitchHeader
                | CellFunction::PowerSwitchFooter
                | CellFunction::AlwaysOnBuf
        )
    }

    /// Check if this is an I/O pad cell
    pub fn is_io_pad(&self) -> bool {
        matches!(
            self,
            CellFunction::InputPad
                | CellFunction::OutputPad
                | CellFunction::BidirPad
                | CellFunction::ClockPad
                | CellFunction::PowerPad
                | CellFunction::GroundPad
                | CellFunction::AnalogPad
                | CellFunction::PowerPadLdo
        )
    }

    /// Check if this is an LDO (Low Dropout Regulator) pad
    pub fn is_ldo_pad(&self) -> bool {
        matches!(self, CellFunction::PowerPadLdo)
    }

    /// Check if this is a clock infrastructure cell
    pub fn is_clock_infrastructure(&self) -> bool {
        matches!(
            self,
            CellFunction::ClkBuf | CellFunction::Pll | CellFunction::ClkDiv
        )
    }
}

/// Failure mode in a library cell
///
/// This structure supports detailed failure mode characterization from foundry data.
/// The optional fields can be populated with technology-specific information when available.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct LibraryFailureMode {
    /// Failure mode name (e.g., "stuck_at_0", "transient", "timing_violation")
    pub name: String,
    /// FIT contribution for this failure mode
    pub fit: f64,
    /// Fault type for simulation
    pub fault_type: FaultType,

    // === Extended fields for detailed characterization ===
    /// Physical failure mechanism (e.g., "oxide_breakdown", "electromigration", "radiation_seu")
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub mechanism: Option<String>,

    /// Detection method for this failure mode (e.g., "logic_bist", "parity_check", "comparator")
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub detection_method: Option<String>,

    /// Recovery time in nanoseconds (for transient faults)
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub recovery_time_ns: Option<f64>,

    /// Soft error cross-section in cm²/bit (for radiation-induced upsets)
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub soft_error_cross_section: Option<f64>,

    /// Affected nets/pins for this failure mode
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub affected_pins: Vec<String>,
}

impl LibraryFailureMode {
    /// Create a simple failure mode with just name, FIT, and fault type
    pub fn new(name: &str, fit: f64, fault_type: FaultType) -> Self {
        Self {
            name: name.to_string(),
            fit,
            fault_type,
            mechanism: None,
            detection_method: None,
            recovery_time_ns: None,
            soft_error_cross_section: None,
            affected_pins: Vec::new(),
        }
    }

    /// Builder: set physical mechanism
    pub fn with_mechanism(mut self, mechanism: &str) -> Self {
        self.mechanism = Some(mechanism.to_string());
        self
    }

    /// Builder: set detection method
    pub fn with_detection_method(mut self, method: &str) -> Self {
        self.detection_method = Some(method.to_string());
        self
    }

    /// Builder: set recovery time for transient faults
    pub fn with_recovery_time_ns(mut self, ns: f64) -> Self {
        self.recovery_time_ns = Some(ns);
        self
    }

    /// Builder: set soft error cross-section
    pub fn with_soft_error_cross_section(mut self, cross_section: f64) -> Self {
        self.soft_error_cross_section = Some(cross_section);
        self
    }
}

// ============================================================================
// Operating Conditions and Derating
// ============================================================================

/// Operating conditions for FIT derating calculations
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct OperatingConditions {
    /// Operating temperature in Celsius
    pub temperature_c: f64,
    /// Operating voltage in volts
    pub voltage_v: f64,
    /// Process corner
    pub corner: ProcessCorner,
}

impl Default for OperatingConditions {
    fn default() -> Self {
        Self {
            temperature_c: 25.0, // Room temperature
            voltage_v: 1.0,      // Nominal voltage
            corner: ProcessCorner::Typical,
        }
    }
}

impl OperatingConditions {
    /// Create operating conditions for junction temperature and supply voltage
    pub fn new(temperature_c: f64, voltage_v: f64, corner: ProcessCorner) -> Self {
        Self {
            temperature_c,
            voltage_v,
            corner,
        }
    }

    /// Automotive junction temperature (125°C)
    pub fn automotive_junction() -> Self {
        Self {
            temperature_c: 125.0,
            voltage_v: 1.0,
            corner: ProcessCorner::Worst,
        }
    }

    /// Industrial conditions (85°C)
    pub fn industrial() -> Self {
        Self {
            temperature_c: 85.0,
            voltage_v: 1.0,
            corner: ProcessCorner::Typical,
        }
    }

    /// Consumer electronics (70°C)
    pub fn consumer() -> Self {
        Self {
            temperature_c: 70.0,
            voltage_v: 1.0,
            corner: ProcessCorner::Typical,
        }
    }
}

/// Process corner for manufacturing variations
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Serialize, Deserialize)]
pub enum ProcessCorner {
    /// Best case (fast process)
    Best,
    /// Typical (nominal process)
    Typical,
    /// Worst case (slow process)
    Worst,
}

/// Derating factors calculated for specific operating conditions
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct DeratingFactors {
    /// Temperature acceleration factor (Arrhenius model)
    pub temperature_factor: f64,
    /// Voltage stress factor
    pub voltage_factor: f64,
    /// Process variation factor (±3σ)
    pub process_factor: f64,
    /// Combined derating factor (product of all factors)
    pub combined_factor: f64,
}

impl DeratingFactors {
    /// Calculate derating factors from operating conditions
    ///
    /// # Arguments
    /// * `conditions` - Target operating conditions
    /// * `ref_temp_c` - Reference temperature (typically 25°C or 55°C)
    /// * `ref_voltage_v` - Reference voltage (typically nominal)
    pub fn calculate(
        conditions: &OperatingConditions,
        ref_temp_c: f64,
        ref_voltage_v: f64,
    ) -> Self {
        let temperature_factor =
            arrhenius_acceleration_factor(conditions.temperature_c, ref_temp_c);
        let voltage_factor = voltage_acceleration_factor(conditions.voltage_v, ref_voltage_v);
        let process_factor = process_corner_factor(conditions.corner);

        Self {
            temperature_factor,
            voltage_factor,
            process_factor,
            combined_factor: temperature_factor * voltage_factor * process_factor,
        }
    }

    /// Calculate derating with default reference conditions (25°C, 1.0V)
    pub fn calculate_from_defaults(conditions: &OperatingConditions) -> Self {
        Self::calculate(conditions, 25.0, 1.0)
    }
}

/// Calculate temperature acceleration factor using Arrhenius equation
///
/// The Arrhenius equation models failure rate acceleration with temperature:
/// AF = exp(Ea/k × (1/T_ref - 1/T_op))
///
/// # Arguments
/// * `operating_temp_c` - Operating temperature in Celsius
/// * `reference_temp_c` - Reference temperature in Celsius
///
/// # Returns
/// Temperature acceleration factor (1.0 at reference temperature)
pub fn arrhenius_acceleration_factor(operating_temp_c: f64, reference_temp_c: f64) -> f64 {
    // Activation energy (Ea) in eV - typical value for CMOS
    // Oxide breakdown: ~0.3-0.4 eV
    // Electromigration: ~0.7-0.8 eV
    // Using conservative average for general CMOS failure mechanisms
    const ACTIVATION_ENERGY_EV: f64 = 0.7;

    // Boltzmann constant in eV/K
    const BOLTZMANN_EV_PER_K: f64 = 8.617e-5;

    // Convert to Kelvin
    let t_op_k = operating_temp_c + 273.15;
    let t_ref_k = reference_temp_c + 273.15;

    // Arrhenius equation: AF = exp(Ea/k × (1/T_ref - 1/T_op))
    let exponent = (ACTIVATION_ENERGY_EV / BOLTZMANN_EV_PER_K) * (1.0 / t_ref_k - 1.0 / t_op_k);

    exponent.exp()
}

/// Calculate voltage acceleration factor
///
/// Higher voltage increases stress on gate oxide and accelerates failure.
/// Using exponential model: AF = exp(γ × (V_op - V_ref) / V_ref)
///
/// # Arguments
/// * `operating_voltage_v` - Operating voltage in volts
/// * `reference_voltage_v` - Reference (nominal) voltage in volts
///
/// # Returns
/// Voltage acceleration factor (1.0 at reference voltage)
pub fn voltage_acceleration_factor(operating_voltage_v: f64, reference_voltage_v: f64) -> f64 {
    // Voltage acceleration coefficient (typical range: 2-4)
    const VOLTAGE_ACCELERATION_COEFFICIENT: f64 = 3.0;

    if reference_voltage_v <= 0.0 {
        return 1.0;
    }

    let voltage_ratio = operating_voltage_v / reference_voltage_v;

    // Exponential model for voltage stress
    // Factor > 1 for overvoltage, < 1 for undervoltage
    (VOLTAGE_ACCELERATION_COEFFICIENT * (voltage_ratio - 1.0)).exp()
}

/// Get process corner factor
///
/// Returns multiplier for FIT rate based on process variation:
/// - Best corner (fast process): Lower defect density, fewer failures
/// - Typical: Nominal process, baseline FIT
/// - Worst corner (slow process): Higher defect density, more failures
pub fn process_corner_factor(corner: ProcessCorner) -> f64 {
    match corner {
        ProcessCorner::Best => 0.7,    // -30% FIT
        ProcessCorner::Typical => 1.0, // Nominal
        ProcessCorner::Worst => 1.5,   // +50% FIT
    }
}

/// Convenience struct for common derating scenarios
#[derive(Debug, Clone, Copy)]
pub struct DeratingPreset {
    /// Preset name
    pub name: &'static str,
    /// Temperature in Celsius
    pub temperature_c: f64,
    /// Process corner
    pub corner: ProcessCorner,
}

impl DeratingPreset {
    /// ISO 26262 automotive grade (ASIL D worst case)
    pub const AUTOMOTIVE_ASILD: DeratingPreset = DeratingPreset {
        name: "automotive_asild",
        temperature_c: 150.0, // Junction at max automotive grade 0
        corner: ProcessCorner::Worst,
    };

    /// ISO 26262 automotive grade (typical)
    pub const AUTOMOTIVE_TYPICAL: DeratingPreset = DeratingPreset {
        name: "automotive_typical",
        temperature_c: 105.0, // Junction at automotive grade 1
        corner: ProcessCorner::Typical,
    };

    /// Industrial application
    pub const INDUSTRIAL: DeratingPreset = DeratingPreset {
        name: "industrial",
        temperature_c: 85.0,
        corner: ProcessCorner::Typical,
    };

    /// Consumer electronics
    pub const CONSUMER: DeratingPreset = DeratingPreset {
        name: "consumer",
        temperature_c: 70.0,
        corner: ProcessCorner::Typical,
    };

    /// Data center / server
    pub const DATACENTER: DeratingPreset = DeratingPreset {
        name: "datacenter",
        temperature_c: 55.0,
        corner: ProcessCorner::Best,
    };

    /// Convert to operating conditions with nominal voltage
    pub fn to_operating_conditions(self, voltage_v: f64) -> OperatingConditions {
        OperatingConditions::new(self.temperature_c, voltage_v, self.corner)
    }
}

// ============================================================================
// Technology Library
// ============================================================================

/// A technology library containing cells and decomposition rules
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct TechLibrary {
    /// Library name
    pub name: String,
    /// Process node in nm (e.g., 7, 28)
    pub process_node: Option<u32>,
    /// Library version
    pub version: Option<String>,
    /// Reference temperature in Celsius
    pub reference_temperature: Option<f64>,
    /// Reference voltage in volts
    pub reference_voltage: Option<f64>,
    /// LUT size for FPGA libraries (e.g., 4 for LUT4, 6 for LUT6)
    /// When set, the synthesis engine uses this for cut enumeration.
    /// For ASIC libraries, this should be None.
    pub lut_size: Option<u32>,
    /// Clock period (ps) of the design being mapped onto this library, when
    /// the build knows it. With real cell delays the mapper then builds the
    /// smallest logic that fits the period, instead of the fastest it can.
    /// A constraint of the run, not a property of the cells: never saved.
    #[serde(skip)]
    pub mapping_clock_period_ps: Option<f64>,
    /// The slowest transition the library allows on any pin, in
    /// picoseconds (a Liberty file's `default_max_transition`)
    #[serde(default)]
    pub max_transition_ps: Option<f64>,
    /// The two points of a swing between which the library measures a
    /// transition time, as shares of the swing (`slew_lower_threshold_pct`
    /// and upper; 0.2 and 0.8 when the library does not say)
    #[serde(default)]
    pub slew_thresholds: Option<(f64, f64)>,
    /// What the time between those two points was divided by to give
    /// the library's transition times (`slew_derate_from_library`; 1
    /// when the library does not say): every transition time in the
    /// library, on its tables' axes and in them, is the measured time
    /// over this
    #[serde(default)]
    pub slew_derate: Option<f64>,
    /// All library cells indexed by name
    cells: IndexMap<String, LibraryCell>,
    /// Cells indexed by function
    cells_by_function: IndexMap<CellFunction, Vec<String>>,
    /// Decomposition rules
    pub decomposition_rules: Vec<DecompositionRule>,
}

impl TechLibrary {
    /// Create a new empty library
    pub fn new(name: &str) -> Self {
        Self {
            name: name.to_string(),
            process_node: None,
            version: None,
            reference_temperature: None,
            reference_voltage: None,
            lut_size: None,
            mapping_clock_period_ps: None,
            max_transition_ps: None,
            slew_thresholds: None,
            slew_derate: None,
            cells: IndexMap::new(),
            cells_by_function: IndexMap::new(),
            decomposition_rules: Vec::new(),
        }
    }

    /// Check if this is an FPGA library (has LUT-based cells)
    pub fn is_fpga(&self) -> bool {
        self.lut_size.is_some()
    }

    /// Get the LUT size for FPGA libraries, or default (4) for unknown
    pub fn get_lut_size(&self) -> usize {
        self.lut_size.map(|s| s as usize).unwrap_or(4)
    }

    /// Most inputs one logic cell of an FPGA library takes: the LUT size, or
    /// more where the library has a wider LUT cell (a [`CellFunction::Lut5`]
    /// built from two LUT4s and a mux). The mapper cuts the logic this wide.
    pub fn max_lut_inputs(&self) -> usize {
        let widest = self
            .cells
            .values()
            .filter_map(|c| match c.function {
                CellFunction::Lut4 => Some(4),
                CellFunction::Lut5 => Some(5),
                CellFunction::Lut6 => Some(6),
                _ => None,
            })
            .max()
            .unwrap_or(0);
        self.get_lut_size().max(widest)
    }

    /// Add a cell to the library
    pub fn add_cell(&mut self, cell: LibraryCell) {
        let name = cell.name.clone();
        let function = cell.function.clone();
        self.cells.insert(name.clone(), cell);
        self.cells_by_function
            .entry(function)
            .or_default()
            .push(name);
    }

    /// Get a cell by name
    pub fn get_cell(&self, name: &str) -> Option<&LibraryCell> {
        self.cells.get(name)
    }

    /// Find cells by function
    pub fn find_cells_by_function(&self, function: &CellFunction) -> Vec<&LibraryCell> {
        self.cells_by_function
            .get(function)
            .map(|names| names.iter().filter_map(|n| self.cells.get(n)).collect())
            .unwrap_or_default()
    }

    /// Find the best cell for a function (smallest FIT)
    pub fn find_best_cell(&self, function: &CellFunction) -> Option<&LibraryCell> {
        self.find_cells_by_function(function)
            .into_iter()
            .min_by(|a, b| {
                a.fit
                    .partial_cmp(&b.fit)
                    .unwrap_or(std::cmp::Ordering::Equal)
            })
    }

    /// Check if the library has a cell for a function
    pub fn has_function(&self, function: &CellFunction) -> bool {
        self.cells_by_function.contains_key(function)
    }

    /// Add a decomposition rule
    pub fn add_decomposition_rule(&mut self, rule: DecompositionRule) {
        self.decomposition_rules.push(rule);
    }

    /// Find a decomposition rule for a LirOp
    pub fn find_decomposition(&self, op: &LirOp) -> Option<&DecompositionRule> {
        self.decomposition_rules.iter().find(|r| r.matches(op))
    }

    /// Find the RAM cell in the library along with its capability metadata.
    ///
    /// Returns `None` if the library has no cell with `CellFunction::Ram` or
    /// if the cell lacks `ram_info`. The tech mapper calls this — it never
    /// hardcodes cell names like "SB_RAM40_4K".
    pub fn find_ram_cell(&self) -> Option<(&LibraryCell, &RamCellInfo)> {
        self.find_best_cell(&CellFunction::Ram)
            .and_then(|cell| cell.ram_info.as_ref().map(|info| (cell, info)))
    }

    /// The RAM cell that holds a `data_width` x `depth` memory in the fewest
    /// bits of silicon (blocks needed times bits per block), so a memory goes
    /// into a large RAM only when that wastes less than tiling block RAMs.
    /// Ties go to the cell [`Self::find_ram_cell`] would pick.
    pub fn find_ram_cell_for(
        &self,
        data_width: u32,
        depth: u32,
    ) -> Option<(&LibraryCell, &RamCellInfo)> {
        let preferred = self.find_ram_cell()?;
        let cost = |info: &RamCellInfo| -> u64 {
            info.aspect_ratios
                .iter()
                .map(|&(d, w)| u64::from(data_width.div_ceil(w)) * u64::from(depth.div_ceil(d)))
                .min()
                .map_or(u64::MAX, |blocks| blocks * u64::from(info.block_bits))
        };
        let mut best = preferred;
        let mut best_cost = cost(preferred.1);
        for cell in self.find_cells_by_function(&CellFunction::Ram) {
            let Some(info) = cell.ram_info.as_ref() else {
                continue;
            };
            let c = cost(info);
            if c < best_cost {
                best = (cell, info);
                best_cost = c;
            }
        }
        Some(best)
    }

    /// Find a DSP cell in the library
    ///
    /// Returns the DSP cell and its capability metadata, or None if no DSP cell exists.
    pub fn find_dsp_cell(&self) -> Option<(&LibraryCell, &DspCellInfo)> {
        self.find_best_cell(&CellFunction::Dsp)
            .and_then(|cell| cell.dsp_info.as_ref().map(|info| (cell, info)))
    }

    /// Find a PLL cell in the library
    ///
    /// Returns the PLL cell and its capability metadata, or None if no PLL cell exists.
    pub fn find_pll_cell(&self) -> Option<(&LibraryCell, &PllCellInfo)> {
        self.find_best_cell(&CellFunction::Pll)
            .and_then(|cell| cell.pll_info.as_ref().map(|info| (cell, info)))
    }

    /// Find a global clock buffer cell in the library
    ///
    /// Returns the clock buffer cell and its metadata, or None if none exists.
    pub fn find_clk_buf_cell(&self) -> Option<(&LibraryCell, &ClkBufCellInfo)> {
        self.find_best_cell(&CellFunction::ClkBuf)
            .and_then(|cell| cell.clk_buf_info.as_ref().map(|info| (cell, info)))
    }

    /// Find a clock divider cell in the library
    ///
    /// Returns the clock divider cell and its metadata, or None if none exists.
    pub fn find_clk_div_cell(&self) -> Option<(&LibraryCell, &ClkDivCellInfo)> {
        self.find_best_cell(&CellFunction::ClkDiv)
            .and_then(|cell| cell.clk_div_info.as_ref().map(|info| (cell, info)))
    }

    /// Find a bidirectional IO cell in the library
    ///
    /// Returns the IO cell and its capability metadata, or None if no IO cell exists.
    pub fn find_io_cell(&self) -> Option<(&LibraryCell, &IoCellInfo)> {
        self.find_best_cell(&CellFunction::BidirPad)
            .and_then(|cell| cell.io_info.as_ref().map(|info| (cell, info)))
    }

    /// Find an input pad cell in the library
    ///
    /// Prefers cells with `InputPad` function; falls back to `BidirPad`
    /// (e.g., iCE40 only has SB_IO for all IO directions).
    pub fn find_input_pad(&self) -> Option<(&LibraryCell, &IoCellInfo)> {
        self.find_best_cell(&CellFunction::InputPad)
            .and_then(|cell| cell.io_info.as_ref().map(|info| (cell, info)))
            .or_else(|| self.find_io_cell())
    }

    /// Find an output pad cell in the library
    ///
    /// Prefers cells with `OutputPad` function; falls back to `BidirPad`
    /// (e.g., iCE40 only has SB_IO for all IO directions).
    pub fn find_output_pad(&self) -> Option<(&LibraryCell, &IoCellInfo)> {
        self.find_best_cell(&CellFunction::OutputPad)
            .and_then(|cell| cell.io_info.as_ref().map(|info| (cell, info)))
            .or_else(|| self.find_io_cell())
    }

    /// Iterate over all cells in the library
    pub fn iter_cells(&self) -> impl Iterator<Item = (&String, &LibraryCell)> {
        self.cells.iter()
    }

    /// Get all cell names
    pub fn cell_names(&self) -> Vec<&str> {
        self.cells.keys().map(|s| s.as_str()).collect()
    }

    /// Get the number of cells in the library
    pub fn cell_count(&self) -> usize {
        self.cells.len()
    }

    // ====== Derating Methods ======

    /// Set reference conditions for the library
    pub fn with_reference_conditions(mut self, temp_c: f64, voltage_v: f64) -> Self {
        self.reference_temperature = Some(temp_c);
        self.reference_voltage = Some(voltage_v);
        self
    }

    /// Calculate derating factors for operating conditions relative to library reference
    pub fn calculate_derating(&self, conditions: &OperatingConditions) -> DeratingFactors {
        let ref_temp = self.reference_temperature.unwrap_or(25.0);
        let ref_voltage = self.reference_voltage.unwrap_or(1.0);
        DeratingFactors::calculate(conditions, ref_temp, ref_voltage)
    }

    /// Get derated FIT for a cell under specific operating conditions
    pub fn get_derated_fit(
        &self,
        cell_name: &str,
        conditions: &OperatingConditions,
    ) -> Option<f64> {
        let cell = self.cells.get(cell_name)?;
        Some(cell.derated_fit(
            conditions,
            self.reference_temperature,
            self.reference_voltage,
        ))
    }

    /// Calculate total derated FIT for all cells in the library
    pub fn total_derated_fit(&self, conditions: &OperatingConditions) -> f64 {
        let factors = self.calculate_derating(conditions);
        self.cells
            .values()
            .map(|c| c.fit * factors.combined_factor)
            .sum()
    }

    /// Get summary of FIT derating across the library
    pub fn derating_summary(&self, conditions: &OperatingConditions) -> LibraryDeratingSummary {
        let factors = self.calculate_derating(conditions);
        let base_total_fit: f64 = self.cells.values().map(|c| c.fit).sum();
        let derated_total_fit = base_total_fit * factors.combined_factor;

        LibraryDeratingSummary {
            library_name: self.name.clone(),
            reference_temperature_c: self.reference_temperature.unwrap_or(25.0),
            reference_voltage_v: self.reference_voltage.unwrap_or(1.0),
            operating_conditions: conditions.clone(),
            derating_factors: factors,
            base_total_fit,
            derated_total_fit,
            cell_count: self.cells.len(),
        }
    }

    // ====== File I/O Methods ======

    /// Load a technology library from a .skalib TOML file
    ///
    /// # Example
    /// ```no_run
    /// use skalp_lir::tech_library::TechLibrary;
    /// let lib = TechLibrary::load_from_file("my_library.skalib").unwrap();
    /// ```
    pub fn load_from_file<P: AsRef<Path>>(path: P) -> Result<Self, LibraryLoadError> {
        let content = fs::read_to_string(path.as_ref())
            .map_err(|e| LibraryLoadError::IoError(e.to_string()))?;

        Self::from_toml(&content)
    }

    /// Parse a technology library from a TOML string
    pub fn from_toml(content: &str) -> Result<Self, LibraryLoadError> {
        let toml_lib: TomlLibrary =
            toml::from_str(content).map_err(|e| LibraryLoadError::ParseError(e.to_string()))?;

        toml_lib.into_tech_library()
    }

    /// Save the library to a .skalib TOML file
    pub fn save_to_file<P: AsRef<Path>>(&self, path: P) -> Result<(), LibraryLoadError> {
        let toml_lib = TomlLibrary::from_tech_library(self);
        let content = toml::to_string_pretty(&toml_lib)
            .map_err(|e| LibraryLoadError::SerializeError(e.to_string()))?;

        fs::write(path, content).map_err(|e| LibraryLoadError::IoError(e.to_string()))
    }

    /// Serialize the library to a TOML string
    pub fn to_toml(&self) -> Result<String, LibraryLoadError> {
        let toml_lib = TomlLibrary::from_tech_library(self);
        toml::to_string_pretty(&toml_lib)
            .map_err(|e| LibraryLoadError::SerializeError(e.to_string()))
    }
}

// ============================================================================
// Multi-Corner Library Set
// ============================================================================

/// A set of technology libraries for multi-corner analysis
///
/// Supports two usage patterns:
/// 1. Single library file with embedded corner-specific timing
/// 2. Multiple library files (one per corner) via .sklibset manifest
///
/// # Example .sklibset manifest:
/// ```toml
/// [library_set]
/// name = "sky130_fd_sc_hd"
/// process = "sky130"
///
/// [corners.tt]
/// file = "sky130_tt.sklib"
/// temperature_c = 25.0
/// voltage_v = 1.8
///
/// [corners.ss]
/// file = "sky130_ss.sklib"
/// temperature_c = 125.0
/// voltage_v = 1.62
/// ```
#[derive(Debug, Clone)]
pub struct LibrarySet {
    /// Library set name
    pub name: String,
    /// Process technology name
    pub process: Option<String>,
    /// Base library (contains all cells, with default/typical timing)
    base_library: TechLibrary,
    /// Corner-specific libraries (may be loaded from separate files)
    corner_libraries: IndexMap<TimingCorner, TechLibrary>,
    /// Corner operating conditions
    corner_conditions: IndexMap<TimingCorner, CornerConditions>,
}

impl LibrarySet {
    /// Create a new library set from a base library
    pub fn new(base: TechLibrary) -> Self {
        Self {
            name: base.name.clone(),
            process: None,
            base_library: base,
            corner_libraries: IndexMap::new(),
            corner_conditions: IndexMap::new(),
        }
    }

    /// Create a library set from a single library with embedded corner data
    pub fn from_single_library(library: TechLibrary) -> Self {
        let mut set = Self::new(library);
        // Extract available corners from cell timing data
        set.extract_embedded_corners();
        set
    }

    /// Extract corner information from embedded cell timing data
    fn extract_embedded_corners(&mut self) {
        let mut corners_found: std::collections::HashSet<TimingCorner> =
            std::collections::HashSet::new();

        for cell in self.base_library.cells.values() {
            if let Some(timing) = &cell.timing {
                for corner in timing.corners.keys() {
                    corners_found.insert(*corner);
                }
            }
        }

        // Set default conditions for found corners
        for corner in corners_found {
            self.corner_conditions
                .insert(corner, corner.default_conditions());
        }
    }

    /// Load a library set from a .sklibset manifest file
    pub fn load_from_manifest<P: AsRef<Path>>(path: P) -> Result<Self, LibraryLoadError> {
        let content = fs::read_to_string(path.as_ref())
            .map_err(|e| LibraryLoadError::IoError(e.to_string()))?;

        let manifest: TomlLibrarySetManifest =
            toml::from_str(&content).map_err(|e| LibraryLoadError::ParseError(e.to_string()))?;

        let base_dir = path.as_ref().parent().unwrap_or(Path::new("."));
        manifest.into_library_set(base_dir)
    }

    /// Add a corner-specific library
    pub fn add_corner(
        &mut self,
        corner: TimingCorner,
        library: TechLibrary,
        conditions: CornerConditions,
    ) {
        self.corner_libraries.insert(corner, library);
        self.corner_conditions.insert(corner, conditions);
    }

    /// Get the base (typical) library
    pub fn base(&self) -> &TechLibrary {
        &self.base_library
    }

    /// Get a library for a specific corner
    ///
    /// Returns the corner-specific library if available, otherwise the base library.
    pub fn library_for_corner(&self, corner: TimingCorner) -> &TechLibrary {
        self.corner_libraries
            .get(&corner)
            .unwrap_or(&self.base_library)
    }

    /// Get operating conditions for a corner
    pub fn conditions_for_corner(&self, corner: TimingCorner) -> Option<&CornerConditions> {
        self.corner_conditions.get(&corner)
    }

    /// Get available corners
    pub fn available_corners(&self) -> Vec<TimingCorner> {
        let mut corners: Vec<TimingCorner> = self.corner_conditions.keys().copied().collect();
        if corners.is_empty() {
            corners.push(TimingCorner::TT);
        }
        corners.sort_by_key(|c| c.as_str());
        corners
    }

    /// Check if library set has data for a specific corner
    pub fn has_corner(&self, corner: TimingCorner) -> bool {
        self.corner_libraries.contains_key(&corner)
            || self.corner_conditions.contains_key(&corner)
            || corner == TimingCorner::TT
    }

    /// Get cell timing for a specific corner
    ///
    /// Looks up corner-specific timing, falling back through:
    /// 1. Corner-specific library (if separate file loaded)
    /// 2. Embedded corner timing in base library cell
    /// 3. Default timing from base library
    pub fn get_cell_timing(
        &self,
        cell_name: &str,
        corner: TimingCorner,
    ) -> Option<CellTimingView<'_>> {
        // First try corner-specific library
        if let Some(corner_lib) = self.corner_libraries.get(&corner) {
            if let Some(cell) = corner_lib.get_cell(cell_name) {
                return Some(CellTimingView {
                    cell,
                    corner: Some(corner),
                    is_from_corner_lib: true,
                });
            }
        }

        // Fall back to base library (possibly with embedded corner data)
        if let Some(cell) = self.base_library.get_cell(cell_name) {
            return Some(CellTimingView {
                cell,
                corner: Some(corner),
                is_from_corner_lib: false,
            });
        }

        None
    }

    /// Get timing arc delay for a specific corner
    pub fn get_arc_delay(
        &self,
        cell_name: &str,
        arc_name: &str,
        corner: TimingCorner,
        load_ff: f64,
    ) -> Option<(f64, f64)> {
        let view = self.get_cell_timing(cell_name, corner)?;
        let timing = view.cell.timing.as_ref()?;

        let arc = if view.is_from_corner_lib {
            // From separate corner library - use default arcs
            timing.arcs.get(arc_name)?
        } else {
            // From base library - try corner-specific first
            timing.get_arc(arc_name, Some(corner))?
        };

        Some((arc.rise_delay_ps(load_ff), arc.fall_delay_ps(load_ff)))
    }

    /// Run multi-corner timing check
    ///
    /// Returns worst-case delays across specified corners.
    pub fn worst_case_delay(
        &self,
        cell_name: &str,
        arc_name: &str,
        corners: &[TimingCorner],
        load_ff: f64,
    ) -> Option<MultiCornerDelay> {
        let mut worst_rise = 0.0f64;
        let mut worst_fall = 0.0f64;
        let mut best_rise = f64::MAX;
        let mut best_fall = f64::MAX;
        let mut worst_rise_corner = TimingCorner::TT;
        let mut worst_fall_corner = TimingCorner::TT;
        let mut best_rise_corner = TimingCorner::TT;
        let mut best_fall_corner = TimingCorner::TT;

        for &corner in corners {
            if let Some((rise, fall)) = self.get_arc_delay(cell_name, arc_name, corner, load_ff) {
                if rise > worst_rise {
                    worst_rise = rise;
                    worst_rise_corner = corner;
                }
                if fall > worst_fall {
                    worst_fall = fall;
                    worst_fall_corner = corner;
                }
                if rise < best_rise {
                    best_rise = rise;
                    best_rise_corner = corner;
                }
                if fall < best_fall {
                    best_fall = fall;
                    best_fall_corner = corner;
                }
            }
        }

        if worst_rise > 0.0 {
            Some(MultiCornerDelay {
                worst_rise,
                worst_fall,
                best_rise,
                best_fall,
                worst_rise_corner,
                worst_fall_corner,
                best_rise_corner,
                best_fall_corner,
            })
        } else {
            None
        }
    }
}

/// View into cell timing for a specific corner
pub struct CellTimingView<'a> {
    /// Reference to the cell
    pub cell: &'a LibraryCell,
    /// Corner being viewed
    pub corner: Option<TimingCorner>,
    /// Whether timing comes from separate corner library file
    pub is_from_corner_lib: bool,
}

/// Multi-corner delay analysis result
#[derive(Debug, Clone)]
pub struct MultiCornerDelay {
    /// Worst-case rise delay
    pub worst_rise: f64,
    /// Worst-case fall delay
    pub worst_fall: f64,
    /// Best-case rise delay
    pub best_rise: f64,
    /// Best-case fall delay
    pub best_fall: f64,
    /// Corner with worst rise delay
    pub worst_rise_corner: TimingCorner,
    /// Corner with worst fall delay
    pub worst_fall_corner: TimingCorner,
    /// Corner with best rise delay
    pub best_rise_corner: TimingCorner,
    /// Corner with best fall delay
    pub best_fall_corner: TimingCorner,
}

impl MultiCornerDelay {
    /// Get worst-case delay (max of rise and fall)
    pub fn worst(&self) -> f64 {
        self.worst_rise.max(self.worst_fall)
    }

    /// Get best-case delay (min of rise and fall)
    pub fn best(&self) -> f64 {
        self.best_rise.min(self.best_fall)
    }

    /// Get delay spread (worst - best)
    pub fn spread(&self) -> f64 {
        self.worst() - self.best()
    }
}

// ============================================================================
// TOML Schema for .sklibset manifest files
// ============================================================================

/// TOML representation of a library set manifest
#[derive(Debug, Clone, Serialize, Deserialize)]
struct TomlLibrarySetManifest {
    library_set: TomlLibrarySetMeta,
    #[serde(default)]
    corners: IndexMap<String, TomlCornerDef>,
}

/// Library set metadata
#[derive(Debug, Clone, Serialize, Deserialize)]
struct TomlLibrarySetMeta {
    name: String,
    #[serde(default)]
    process: Option<String>,
    #[serde(default)]
    base_file: Option<String>,
}

/// Corner definition in manifest
#[derive(Debug, Clone, Serialize, Deserialize)]
struct TomlCornerDef {
    file: String,
    #[serde(default)]
    temperature_c: Option<f64>,
    #[serde(default)]
    voltage_v: Option<f64>,
}

impl TomlLibrarySetManifest {
    fn into_library_set(self, base_dir: &Path) -> Result<LibrarySet, LibraryLoadError> {
        // Load base library (first corner or explicit base_file)
        let base_lib = if let Some(base_file) = &self.library_set.base_file {
            TechLibrary::load_from_file(base_dir.join(base_file))?
        } else if let Some((_, first_corner)) = self.corners.iter().next() {
            TechLibrary::load_from_file(base_dir.join(&first_corner.file))?
        } else {
            return Err(LibraryLoadError::ValidationError(
                "No base library or corners specified".to_string(),
            ));
        };

        let mut set = LibrarySet::new(base_lib);
        set.name = self.library_set.name;
        set.process = self.library_set.process;

        // Load corner-specific libraries
        for (corner_name, corner_def) in self.corners {
            let corner: TimingCorner = corner_name.parse().map_err(|_| {
                LibraryLoadError::ValidationError(format!("Unknown corner: {}", corner_name))
            })?;

            let lib = TechLibrary::load_from_file(base_dir.join(&corner_def.file))?;
            let conditions = CornerConditions {
                temperature_c: corner_def
                    .temperature_c
                    .unwrap_or(corner.default_conditions().temperature_c),
                voltage_v: corner_def
                    .voltage_v
                    .unwrap_or(corner.default_conditions().voltage_v),
            };

            set.add_corner(corner, lib, conditions);
        }

        Ok(set)
    }
}

// ============================================================================
// TOML Schema for .skalib files
// ============================================================================

/// Error type for library loading/saving operations
#[derive(Debug, Clone)]
pub enum LibraryLoadError {
    IoError(String),
    ParseError(String),
    SerializeError(String),
    ValidationError(String),
    NotFound(String),
}

impl std::fmt::Display for LibraryLoadError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            LibraryLoadError::IoError(s) => write!(f, "I/O error: {}", s),
            LibraryLoadError::ParseError(s) => write!(f, "Parse error: {}", s),
            LibraryLoadError::SerializeError(s) => write!(f, "Serialization error: {}", s),
            LibraryLoadError::ValidationError(s) => write!(f, "Validation error: {}", s),
            LibraryLoadError::NotFound(s) => write!(f, "Library not found: {}", s),
        }
    }
}

// ============================================================================
// Standard Library Access
// ============================================================================

// Embed standard library files at compile time for distribution
const GENERIC_ASIC_SKLIB: &str = include_str!("../../skalp-stdlib/libraries/generic_asic.sklib");
const ASIC_7NM_SKLIB: &str = include_str!("../../skalp-stdlib/libraries/asic_7nm.sklib");
const ASIC_28NM_SKLIB: &str = include_str!("../../skalp-stdlib/libraries/asic_28nm.sklib");
const FPGA_LUT4_SKLIB: &str = include_str!("../../skalp-stdlib/libraries/fpga_lut4.sklib");
const FPGA_LUT6_SKLIB: &str = include_str!("../../skalp-stdlib/libraries/fpga_lut6.sklib");
const ICE40_SKLIB: &str = include_str!("../../skalp-stdlib/libraries/ice40.sklib");
const ECP5_SKLIB: &str = include_str!("../../skalp-stdlib/libraries/ecp5.sklib");
const NEXUS_SKLIB: &str = include_str!("../../skalp-stdlib/libraries/nexus.sklib");

/// List all available standard library names
pub fn list_stdlib_libraries() -> Vec<&'static str> {
    vec![
        "generic_asic",
        "asic_7nm",
        "asic_28nm",
        "fpga_lut4",
        "fpga_lut6",
        "ice40",
        "ecp5",
        "nexus",
    ]
}

/// Get a standard technology library by name
///
/// This function looks for libraries in two locations:
/// 1. `$SKALP_STDLIB_PATH/libraries/{name}.sklib` - for custom/development libraries
/// 2. Embedded libraries bundled with the binary - for distribution
///
/// Available libraries:
/// - `generic_asic` (aliases: `generic`, `default`) - Generic 28nm ASIC
/// - `asic_7nm` (alias: `7nm`) - 7nm process node
/// - `asic_28nm` (alias: `28nm`) - 28nm process node
/// - `fpga_lut4` (alias: `fpga`) - FPGA with 4-input LUTs
/// - `fpga_lut6` - FPGA with 6-input LUTs
/// - `ice40` (aliases: `lattice`, `lattice_ice40`) - Lattice iCE40 FPGA
/// - `ecp5` (alias: `lattice_ecp5`) - Lattice ECP5 FPGA (with DSP blocks)
/// - `nexus` (aliases: `certuspro_nx`, `lattice_nexus`, `certuspro`) - Lattice CertusPro-NX FPGA
pub fn get_stdlib_library(name: &str) -> Result<TechLibrary, LibraryLoadError> {
    // Normalize name to canonical form
    let canonical_name = match name {
        "generic_asic" | "generic" | "default" => "generic_asic",
        "asic_7nm" | "7nm" => "asic_7nm",
        "asic_28nm" | "28nm" => "asic_28nm",
        "fpga_lut4" | "fpga" => "fpga_lut4",
        "fpga_lut6" => "fpga_lut6",
        "ice40" | "lattice" | "lattice_ice40" => "ice40",
        "ecp5" | "lattice_ecp5" => "ecp5",
        "nexus" | "certuspro_nx" | "lattice_nexus" | "certuspro" => "nexus",
        _ => {
            return Err(LibraryLoadError::NotFound(format!(
                "Unknown library '{}'. Available: {}",
                name,
                list_stdlib_libraries().join(", ")
            )))
        }
    };

    // Check for SKALP_STDLIB_PATH environment variable first
    if let Ok(stdlib_path) = std::env::var("SKALP_STDLIB_PATH") {
        let lib_path = std::path::Path::new(&stdlib_path)
            .join("libraries")
            .join(format!("{}.sklib", canonical_name));

        if lib_path.exists() {
            return TechLibrary::load_from_file(&lib_path);
        }
    }

    // Fall back to embedded libraries
    let content = match canonical_name {
        "generic_asic" => GENERIC_ASIC_SKLIB,
        "asic_7nm" => ASIC_7NM_SKLIB,
        "asic_28nm" => ASIC_28NM_SKLIB,
        "fpga_lut4" => FPGA_LUT4_SKLIB,
        "fpga_lut6" => FPGA_LUT6_SKLIB,
        "ice40" => ICE40_SKLIB,
        "ecp5" => ECP5_SKLIB,
        "nexus" => NEXUS_SKLIB,
        _ => unreachable!(), // Already validated above
    };

    TechLibrary::from_toml(content)
}

impl std::error::Error for LibraryLoadError {}

/// TOML representation of a technology library
#[derive(Debug, Clone, Serialize, Deserialize)]
struct TomlLibrary {
    /// Library metadata
    library: TomlLibraryMeta,
    /// Library cells
    #[serde(default)]
    cells: Vec<TomlCell>,
}

/// Library metadata in TOML format
#[derive(Debug, Clone, Serialize, Deserialize)]
struct TomlLibraryMeta {
    name: String,
    #[serde(default)]
    version: Option<String>,
    #[serde(default)]
    process_node_nm: Option<u32>,
    #[serde(default)]
    reference_temperature_c: Option<f64>,
    #[serde(default)]
    reference_voltage_v: Option<f64>,
    /// LUT size for FPGA libraries (e.g., 4 for LUT4, 6 for LUT6)
    #[serde(default)]
    lut_size: Option<u32>,
}

/// Cell definition in TOML format
#[derive(Debug, Clone, Serialize, Deserialize)]
struct TomlCell {
    name: String,
    function: String,
    #[serde(default)]
    fit: f64,
    #[serde(default)]
    area_um2: Option<f64>,
    #[serde(default)]
    transistor_count: Option<u32>,
    #[serde(default)]
    inputs: Vec<String>,
    #[serde(default)]
    outputs: Vec<String>,
    #[serde(default)]
    drive_strength: Option<u8>,
    #[serde(default)]
    input_capacitance_ff: Option<u32>,
    #[serde(default)]
    output_capacitance_ff: Option<u32>,
    #[serde(default)]
    max_fanout: Option<u32>,
    // Voltage margins
    #[serde(default)]
    nominal_voltage_mv: Option<u16>,
    #[serde(default)]
    min_voltage_mv: Option<u16>,
    // Timing (combinational)
    #[serde(default)]
    timing: Option<TomlCellTiming>,
    // Timing (sequential)
    #[serde(default)]
    setup_ps: Option<u32>,
    #[serde(default)]
    hold_ps: Option<u32>,
    #[serde(default)]
    clk_to_q_ps: Option<u32>,
    // RAM capability metadata (for cells with function = "ram")
    #[serde(default)]
    ram_info: Option<TomlRamInfo>,
    // DSP capability metadata (for cells with function = "dsp")
    #[serde(default)]
    dsp_info: Option<TomlDspInfo>,
    // PLL capability metadata (for cells with function = "pll")
    #[serde(default)]
    pll_info: Option<TomlPllInfo>,
    // Clock buffer capability metadata (for cells with function = "clk_buf")
    #[serde(default)]
    clk_buf_info: Option<TomlClkBufInfo>,
    // Clock divider capability metadata (for cells with function = "clk_div")
    #[serde(default)]
    clk_div_info: Option<TomlClkDivInfo>,
    // IO cell capability metadata (for cells with IO pad functions)
    #[serde(default)]
    io_info: Option<TomlIoCellInfo>,
    // Failure modes
    #[serde(default)]
    failure_modes: Vec<TomlFailureMode>,
    // LUT initialization value (hex string, e.g. "0xEE88")
    #[serde(default)]
    lut_init: Option<String>,
    // Feedback input pin index (for C-elements / LUTs with combinational feedback)
    #[serde(default)]
    feedback_input: Option<usize>,
    // Pins of the physical cell (for cells read from a PDK)
    #[serde(default)]
    pins: Option<CellPins>,
}

/// Timing information in TOML format
#[derive(Debug, Clone, Serialize, Deserialize)]
struct TomlCellTiming {
    /// Default/typical timing arcs
    #[serde(default)]
    arcs: Vec<TomlTimingArc>,
    /// Corner-specific timing overrides
    #[serde(default)]
    corners: IndexMap<String, TomlCornerTiming>,
}

/// Corner-specific timing in TOML format
#[derive(Debug, Clone, Serialize, Deserialize)]
struct TomlCornerTiming {
    /// Temperature for this corner (optional, uses default if not specified)
    #[serde(default)]
    temperature_c: Option<f64>,
    /// Voltage for this corner (optional, uses default if not specified)
    #[serde(default)]
    voltage_v: Option<f64>,
    /// Timing arcs for this corner
    #[serde(default)]
    arcs: Vec<TomlTimingArc>,
    /// Setup time override
    #[serde(default)]
    setup_ps: Option<u32>,
    /// Hold time override
    #[serde(default)]
    hold_ps: Option<u32>,
    /// Clock-to-Q override
    #[serde(default)]
    clk_to_q_ps: Option<u32>,
}

/// Timing arc in TOML format
#[derive(Debug, Clone, Serialize, Deserialize)]
struct TomlTimingArc {
    /// Arc name: "a->y" format
    arc: String,
    /// Rise delay base in picoseconds
    rise_base_ps: u32,
    /// Rise delay slope in ps/fF
    #[serde(default)]
    rise_slope_ps_per_ff: f64,
    /// Fall delay base in picoseconds
    fall_base_ps: u32,
    /// Fall delay slope in ps/fF
    #[serde(default)]
    fall_slope_ps_per_ff: f64,
}

/// Failure mode in TOML format
#[derive(Debug, Clone, Serialize, Deserialize)]
struct TomlFailureMode {
    name: String,
    fit: f64,
    #[serde(default = "default_fault_type")]
    fault_type: String,
    #[serde(default)]
    mechanism: Option<String>,
    #[serde(default)]
    detection_method: Option<String>,
}

fn default_fault_type() -> String {
    "stuck_at_0".to_string()
}

/// RAM capability metadata in TOML format
#[derive(Debug, Clone, Serialize, Deserialize)]
struct TomlRamInfo {
    block_bits: u32,
    aspect_ratios: Vec<(u32, u32)>,
    #[serde(default)]
    true_dual_port: bool,
    #[serde(default)]
    has_write_mask: bool,
    #[serde(default)]
    write_mask_granularity: u32,
    #[serde(default)]
    has_output_register: bool,
    pin_map: TomlRamPinMap,
}

/// RAM pin map in TOML format
#[derive(Debug, Clone, Serialize, Deserialize)]
struct TomlRamPinMap {
    read_data: String,
    read_addr: String,
    read_clk: String,
    read_en: String,
    read_clk_en: String,
    write_data: String,
    write_addr: String,
    write_clk: String,
    write_en: String,
    write_clk_en: String,
    #[serde(default)]
    write_mask: Option<String>,
}

/// DSP capability metadata in TOML format
#[derive(Debug, Clone, Serialize, Deserialize)]
struct TomlDspInfo {
    a_width: u32,
    b_width: u32,
    p_width: u32,
    #[serde(default)]
    supports_signed: bool,
    #[serde(default)]
    has_input_register: bool,
    #[serde(default)]
    has_pipeline_register: bool,
    #[serde(default)]
    has_output_register: bool,
    pin_map: TomlDspPinMap,
}

/// DSP pin map in TOML format
#[derive(Debug, Clone, Serialize, Deserialize)]
struct TomlDspPinMap {
    a_input: String,
    b_input: String,
    product: String,
    #[serde(default)]
    signed_a: Option<String>,
    #[serde(default)]
    signed_b: Option<String>,
    #[serde(default)]
    clock: Option<String>,
    #[serde(default)]
    clock_enable: Option<String>,
    #[serde(default)]
    reset: Option<String>,
    #[serde(default)]
    source_a: Option<String>,
    #[serde(default)]
    source_b: Option<String>,
}

/// PLL capability metadata in TOML format
#[derive(Debug, Clone, Serialize, Deserialize)]
struct TomlPllInfo {
    min_input_freq_mhz: f64,
    max_input_freq_mhz: f64,
    min_output_freq_mhz: f64,
    max_output_freq_mhz: f64,
    #[serde(default = "default_num_outputs")]
    num_outputs: u32,
    #[serde(default)]
    supports_feedback: bool,
    pin_map: TomlPllPinMap,
}

fn default_num_outputs() -> u32 {
    1
}

/// PLL pin map in TOML format
#[derive(Debug, Clone, Serialize, Deserialize)]
struct TomlPllPinMap {
    ref_clk: String,
    out_clk: String,
    lock: String,
    #[serde(default)]
    reset: Option<String>,
    #[serde(default)]
    bypass: Option<String>,
    #[serde(default)]
    feedback: Option<String>,
    #[serde(default)]
    secondary_outputs: Vec<String>,
    #[serde(default)]
    global_out: Option<String>,
}

/// Clock buffer capability metadata in TOML format
#[derive(Debug, Clone, Serialize, Deserialize)]
struct TomlClkBufInfo {
    input: String,
    output: String,
    #[serde(default)]
    has_enable: bool,
    #[serde(default)]
    enable: Option<String>,
}

/// Clock divider capability metadata in TOML format
#[derive(Debug, Clone, Serialize, Deserialize)]
struct TomlClkDivInfo {
    clk_input: String,
    clk_output: String,
    #[serde(default)]
    reset: Option<String>,
    #[serde(default)]
    supported_dividers: Vec<f64>,
}

/// IO cell capability metadata in TOML format
#[derive(Debug, Clone, Serialize, Deserialize)]
struct TomlIoCellInfo {
    #[serde(default)]
    supported_standards: Vec<String>,
    #[serde(default)]
    max_drive_strength_ma: Option<u32>,
    #[serde(default)]
    supports_ddr: bool,
    #[serde(default)]
    supports_tristate: bool,
    #[serde(default)]
    supports_differential: bool,
    #[serde(default)]
    has_input_register: bool,
    #[serde(default)]
    has_output_register: bool,
    pin_map: TomlIoPinMap,
}

/// IO pin map in TOML format
#[derive(Debug, Clone, Serialize, Deserialize)]
struct TomlIoPinMap {
    #[serde(default)]
    data_in: Option<String>,
    #[serde(default)]
    data_in_ddr: Option<String>,
    #[serde(default)]
    data_out: Option<String>,
    #[serde(default)]
    data_out_ddr: Option<String>,
    #[serde(default)]
    output_enable: Option<String>,
    #[serde(default)]
    pad: Option<String>,
    #[serde(default)]
    input_clk: Option<String>,
    #[serde(default)]
    output_clk: Option<String>,
    #[serde(default)]
    clock_enable: Option<String>,
    #[serde(default)]
    latch_input: Option<String>,
}

impl TomlLibrary {
    /// Convert TOML representation to TechLibrary
    fn into_tech_library(self) -> Result<TechLibrary, LibraryLoadError> {
        let mut lib = TechLibrary::new(&self.library.name);
        lib.process_node = self.library.process_node_nm;
        lib.version = self.library.version;
        lib.reference_temperature = self.library.reference_temperature_c;
        lib.reference_voltage = self.library.reference_voltage_v;
        lib.lut_size = self.library.lut_size;

        for cell in self.cells {
            let library_cell = cell.into_library_cell()?;
            lib.add_cell(library_cell);
        }

        Ok(lib)
    }

    /// Create TOML representation from TechLibrary
    fn from_tech_library(lib: &TechLibrary) -> Self {
        let cells: Vec<TomlCell> = lib
            .cells
            .values()
            .map(TomlCell::from_library_cell)
            .collect();

        TomlLibrary {
            library: TomlLibraryMeta {
                name: lib.name.clone(),
                version: lib.version.clone(),
                process_node_nm: lib.process_node,
                reference_temperature_c: lib.reference_temperature,
                reference_voltage_v: lib.reference_voltage,
                lut_size: lib.lut_size,
            },
            cells,
        }
    }
}

impl TomlCell {
    /// Convert TOML cell to LibraryCell
    fn into_library_cell(self) -> Result<LibraryCell, LibraryLoadError> {
        let function = parse_cell_function(&self.function)?;

        // Use provided pins or default
        let (default_inputs, default_outputs) = function.default_pins();
        let inputs = if self.inputs.is_empty() {
            default_inputs
        } else {
            self.inputs
        };
        let outputs = if self.outputs.is_empty() {
            default_outputs
        } else {
            self.outputs
        };

        // Parse timing arcs
        let timing = self.timing.map(|t| {
            // Parse default/typical arcs
            let mut arcs = IndexMap::new();
            for arc in t.arcs {
                arcs.insert(
                    arc.arc,
                    TimingArc {
                        rise_base_ps: arc.rise_base_ps,
                        rise_slope_ps_per_ff: arc.rise_slope_ps_per_ff,
                        fall_base_ps: arc.fall_base_ps,
                        fall_slope_ps_per_ff: arc.fall_slope_ps_per_ff,
                    },
                );
            }

            // Parse corner-specific timing
            let mut corners = IndexMap::new();
            for (corner_name, corner_data) in t.corners {
                if let Ok(corner) = corner_name.parse::<TimingCorner>() {
                    let mut corner_arcs = IndexMap::new();
                    for arc in corner_data.arcs {
                        corner_arcs.insert(
                            arc.arc,
                            TimingArc {
                                rise_base_ps: arc.rise_base_ps,
                                rise_slope_ps_per_ff: arc.rise_slope_ps_per_ff,
                                fall_base_ps: arc.fall_base_ps,
                                fall_slope_ps_per_ff: arc.fall_slope_ps_per_ff,
                            },
                        );
                    }

                    let conditions =
                        if corner_data.temperature_c.is_some() || corner_data.voltage_v.is_some() {
                            Some(CornerConditions {
                                temperature_c: corner_data
                                    .temperature_c
                                    .unwrap_or(corner.default_conditions().temperature_c),
                                voltage_v: corner_data
                                    .voltage_v
                                    .unwrap_or(corner.default_conditions().voltage_v),
                            })
                        } else {
                            None
                        };

                    corners.insert(
                        corner,
                        CornerTiming {
                            conditions,
                            arcs: corner_arcs,
                            setup_ps: corner_data.setup_ps,
                            hold_ps: corner_data.hold_ps,
                            clk_to_q_ps: corner_data.clk_to_q_ps,
                        },
                    );
                }
            }

            CellTiming { arcs, corners }
        });

        // Parse failure modes
        let failure_modes: Vec<LibraryFailureMode> = self
            .failure_modes
            .into_iter()
            .map(|fm| {
                let fault_type = parse_fault_type(&fm.fault_type);
                let mut mode = LibraryFailureMode::new(&fm.name, fm.fit, fault_type);
                if let Some(m) = fm.mechanism {
                    mode = mode.with_mechanism(&m);
                }
                if let Some(d) = fm.detection_method {
                    mode = mode.with_detection_method(&d);
                }
                mode
            })
            .collect();

        Ok(LibraryCell {
            name: self.name,
            function,
            fit: self.fit,
            area: self.area_um2,
            transistor_count: self.transistor_count,
            inputs,
            outputs,
            failure_modes,
            drive_strength: self.drive_strength.unwrap_or(1),
            max_output_current_ua: None,
            output_capacitance_ff: self.output_capacitance_ff,
            input_capacitance_ff: self.input_capacitance_ff,
            max_fanout: self.max_fanout,
            min_voltage_mv: self.min_voltage_mv,
            nominal_voltage_mv: self.nominal_voltage_mv,
            timing_margin_voltage_mv: None,
            voltage_delay_coefficient: None,
            voltage_sensitivity: None,
            timing,
            setup_ps: self.setup_ps,
            hold_ps: self.hold_ps,
            clk_to_q_ps: self.clk_to_q_ps,
            drive: None,
            tables: None,
            buffers_loads: false,
            ram_info: self.ram_info.map(|ri| RamCellInfo {
                block_bits: ri.block_bits,
                aspect_ratios: ri.aspect_ratios,
                true_dual_port: ri.true_dual_port,
                has_write_mask: ri.has_write_mask,
                write_mask_granularity: ri.write_mask_granularity,
                has_output_register: ri.has_output_register,
                pin_map: RamPinMap {
                    read_data: ri.pin_map.read_data,
                    read_addr: ri.pin_map.read_addr,
                    read_clk: ri.pin_map.read_clk,
                    read_en: ri.pin_map.read_en,
                    read_clk_en: ri.pin_map.read_clk_en,
                    write_data: ri.pin_map.write_data,
                    write_addr: ri.pin_map.write_addr,
                    write_clk: ri.pin_map.write_clk,
                    write_en: ri.pin_map.write_en,
                    write_clk_en: ri.pin_map.write_clk_en,
                    write_mask: ri.pin_map.write_mask,
                },
            }),
            dsp_info: self.dsp_info.map(|di| DspCellInfo {
                a_width: di.a_width,
                b_width: di.b_width,
                p_width: di.p_width,
                supports_signed: di.supports_signed,
                has_input_register: di.has_input_register,
                has_pipeline_register: di.has_pipeline_register,
                has_output_register: di.has_output_register,
                pin_map: DspPinMap {
                    a_input: di.pin_map.a_input,
                    b_input: di.pin_map.b_input,
                    product: di.pin_map.product,
                    signed_a: di.pin_map.signed_a,
                    signed_b: di.pin_map.signed_b,
                    clock: di.pin_map.clock,
                    clock_enable: di.pin_map.clock_enable,
                    reset: di.pin_map.reset,
                    source_a: di.pin_map.source_a,
                    source_b: di.pin_map.source_b,
                },
            }),
            pll_info: self.pll_info.map(|pi| PllCellInfo {
                min_input_freq_mhz: pi.min_input_freq_mhz,
                max_input_freq_mhz: pi.max_input_freq_mhz,
                min_output_freq_mhz: pi.min_output_freq_mhz,
                max_output_freq_mhz: pi.max_output_freq_mhz,
                num_outputs: pi.num_outputs,
                supports_feedback: pi.supports_feedback,
                pin_map: PllPinMap {
                    ref_clk: pi.pin_map.ref_clk,
                    out_clk: pi.pin_map.out_clk,
                    lock: pi.pin_map.lock,
                    reset: pi.pin_map.reset,
                    bypass: pi.pin_map.bypass,
                    feedback: pi.pin_map.feedback,
                    secondary_outputs: pi.pin_map.secondary_outputs,
                    global_out: pi.pin_map.global_out,
                },
            }),
            clk_buf_info: self.clk_buf_info.map(|ci| ClkBufCellInfo {
                input: ci.input,
                output: ci.output,
                has_enable: ci.has_enable,
                enable: ci.enable,
            }),
            clk_div_info: self.clk_div_info.map(|di| ClkDivCellInfo {
                clk_input: di.clk_input,
                clk_output: di.clk_output,
                reset: di.reset,
                supported_dividers: di.supported_dividers,
            }),
            io_info: self.io_info.map(|ii| IoCellInfo {
                supported_standards: ii.supported_standards,
                max_drive_strength_ma: ii.max_drive_strength_ma,
                supports_ddr: ii.supports_ddr,
                supports_tristate: ii.supports_tristate,
                supports_differential: ii.supports_differential,
                has_input_register: ii.has_input_register,
                has_output_register: ii.has_output_register,
                pin_map: IoPinMap {
                    data_in: ii.pin_map.data_in,
                    data_in_ddr: ii.pin_map.data_in_ddr,
                    data_out: ii.pin_map.data_out,
                    data_out_ddr: ii.pin_map.data_out_ddr,
                    output_enable: ii.pin_map.output_enable,
                    pad: ii.pin_map.pad,
                    input_clk: ii.pin_map.input_clk,
                    output_clk: ii.pin_map.output_clk,
                    clock_enable: ii.pin_map.clock_enable,
                    latch_input: ii.pin_map.latch_input,
                },
            }),
            lut_init: self.lut_init.and_then(|s| {
                let s = s.trim();
                if let Some(hex) = s.strip_prefix("0x").or_else(|| s.strip_prefix("0X")) {
                    u64::from_str_radix(hex, 16).ok()
                } else {
                    s.parse::<u64>().ok()
                }
            }),
            feedback_input: self.feedback_input,
            pins: self.pins,
        })
    }

    /// Create TOML cell from LibraryCell
    fn from_library_cell(cell: &LibraryCell) -> Self {
        let timing = cell.timing.as_ref().map(|t| {
            // Convert default arcs
            let arcs: Vec<TomlTimingArc> = t
                .arcs
                .iter()
                .map(|(arc, ta)| TomlTimingArc {
                    arc: arc.clone(),
                    rise_base_ps: ta.rise_base_ps,
                    rise_slope_ps_per_ff: ta.rise_slope_ps_per_ff,
                    fall_base_ps: ta.fall_base_ps,
                    fall_slope_ps_per_ff: ta.fall_slope_ps_per_ff,
                })
                .collect();

            // Convert corner-specific timing
            let corners: IndexMap<String, TomlCornerTiming> = t
                .corners
                .iter()
                .map(|(corner, ct)| {
                    let corner_arcs: Vec<TomlTimingArc> = ct
                        .arcs
                        .iter()
                        .map(|(arc, ta)| TomlTimingArc {
                            arc: arc.clone(),
                            rise_base_ps: ta.rise_base_ps,
                            rise_slope_ps_per_ff: ta.rise_slope_ps_per_ff,
                            fall_base_ps: ta.fall_base_ps,
                            fall_slope_ps_per_ff: ta.fall_slope_ps_per_ff,
                        })
                        .collect();

                    (
                        corner.as_str().to_string(),
                        TomlCornerTiming {
                            temperature_c: ct.conditions.as_ref().map(|c| c.temperature_c),
                            voltage_v: ct.conditions.as_ref().map(|c| c.voltage_v),
                            arcs: corner_arcs,
                            setup_ps: ct.setup_ps,
                            hold_ps: ct.hold_ps,
                            clk_to_q_ps: ct.clk_to_q_ps,
                        },
                    )
                })
                .collect();

            TomlCellTiming { arcs, corners }
        });

        let failure_modes: Vec<TomlFailureMode> = cell
            .failure_modes
            .iter()
            .map(|fm| TomlFailureMode {
                name: fm.name.clone(),
                fit: fm.fit,
                fault_type: format_fault_type(&fm.fault_type),
                mechanism: fm.mechanism.clone(),
                detection_method: fm.detection_method.clone(),
            })
            .collect();

        TomlCell {
            name: cell.name.clone(),
            function: format_cell_function(&cell.function),
            fit: cell.fit,
            area_um2: cell.area,
            transistor_count: cell.transistor_count,
            inputs: cell.inputs.clone(),
            outputs: cell.outputs.clone(),
            drive_strength: Some(cell.drive_strength),
            input_capacitance_ff: cell.input_capacitance_ff,
            output_capacitance_ff: cell.output_capacitance_ff,
            max_fanout: cell.max_fanout,
            nominal_voltage_mv: cell.nominal_voltage_mv,
            min_voltage_mv: cell.min_voltage_mv,
            timing,
            setup_ps: cell.setup_ps,
            hold_ps: cell.hold_ps,
            clk_to_q_ps: cell.clk_to_q_ps,
            ram_info: cell.ram_info.as_ref().map(|ri| TomlRamInfo {
                block_bits: ri.block_bits,
                aspect_ratios: ri.aspect_ratios.clone(),
                true_dual_port: ri.true_dual_port,
                has_write_mask: ri.has_write_mask,
                write_mask_granularity: ri.write_mask_granularity,
                has_output_register: ri.has_output_register,
                pin_map: TomlRamPinMap {
                    read_data: ri.pin_map.read_data.clone(),
                    read_addr: ri.pin_map.read_addr.clone(),
                    read_clk: ri.pin_map.read_clk.clone(),
                    read_en: ri.pin_map.read_en.clone(),
                    read_clk_en: ri.pin_map.read_clk_en.clone(),
                    write_data: ri.pin_map.write_data.clone(),
                    write_addr: ri.pin_map.write_addr.clone(),
                    write_clk: ri.pin_map.write_clk.clone(),
                    write_en: ri.pin_map.write_en.clone(),
                    write_clk_en: ri.pin_map.write_clk_en.clone(),
                    write_mask: ri.pin_map.write_mask.clone(),
                },
            }),
            dsp_info: cell.dsp_info.as_ref().map(|di| TomlDspInfo {
                a_width: di.a_width,
                b_width: di.b_width,
                p_width: di.p_width,
                supports_signed: di.supports_signed,
                has_input_register: di.has_input_register,
                has_pipeline_register: di.has_pipeline_register,
                has_output_register: di.has_output_register,
                pin_map: TomlDspPinMap {
                    a_input: di.pin_map.a_input.clone(),
                    b_input: di.pin_map.b_input.clone(),
                    product: di.pin_map.product.clone(),
                    signed_a: di.pin_map.signed_a.clone(),
                    signed_b: di.pin_map.signed_b.clone(),
                    clock: di.pin_map.clock.clone(),
                    clock_enable: di.pin_map.clock_enable.clone(),
                    reset: di.pin_map.reset.clone(),
                    source_a: di.pin_map.source_a.clone(),
                    source_b: di.pin_map.source_b.clone(),
                },
            }),
            pll_info: cell.pll_info.as_ref().map(|pi| TomlPllInfo {
                min_input_freq_mhz: pi.min_input_freq_mhz,
                max_input_freq_mhz: pi.max_input_freq_mhz,
                min_output_freq_mhz: pi.min_output_freq_mhz,
                max_output_freq_mhz: pi.max_output_freq_mhz,
                num_outputs: pi.num_outputs,
                supports_feedback: pi.supports_feedback,
                pin_map: TomlPllPinMap {
                    ref_clk: pi.pin_map.ref_clk.clone(),
                    out_clk: pi.pin_map.out_clk.clone(),
                    lock: pi.pin_map.lock.clone(),
                    reset: pi.pin_map.reset.clone(),
                    bypass: pi.pin_map.bypass.clone(),
                    feedback: pi.pin_map.feedback.clone(),
                    secondary_outputs: pi.pin_map.secondary_outputs.clone(),
                    global_out: pi.pin_map.global_out.clone(),
                },
            }),
            clk_buf_info: cell.clk_buf_info.as_ref().map(|ci| TomlClkBufInfo {
                input: ci.input.clone(),
                output: ci.output.clone(),
                has_enable: ci.has_enable,
                enable: ci.enable.clone(),
            }),
            clk_div_info: cell.clk_div_info.as_ref().map(|di| TomlClkDivInfo {
                clk_input: di.clk_input.clone(),
                clk_output: di.clk_output.clone(),
                reset: di.reset.clone(),
                supported_dividers: di.supported_dividers.clone(),
            }),
            io_info: cell.io_info.as_ref().map(|ii| TomlIoCellInfo {
                supported_standards: ii.supported_standards.clone(),
                max_drive_strength_ma: ii.max_drive_strength_ma,
                supports_ddr: ii.supports_ddr,
                supports_tristate: ii.supports_tristate,
                supports_differential: ii.supports_differential,
                has_input_register: ii.has_input_register,
                has_output_register: ii.has_output_register,
                pin_map: TomlIoPinMap {
                    data_in: ii.pin_map.data_in.clone(),
                    data_in_ddr: ii.pin_map.data_in_ddr.clone(),
                    data_out: ii.pin_map.data_out.clone(),
                    data_out_ddr: ii.pin_map.data_out_ddr.clone(),
                    output_enable: ii.pin_map.output_enable.clone(),
                    pad: ii.pin_map.pad.clone(),
                    input_clk: ii.pin_map.input_clk.clone(),
                    output_clk: ii.pin_map.output_clk.clone(),
                    clock_enable: ii.pin_map.clock_enable.clone(),
                    latch_input: ii.pin_map.latch_input.clone(),
                },
            }),
            failure_modes,
            lut_init: cell.lut_init.map(|v| format!("0x{:X}", v)),
            feedback_input: cell.feedback_input,
            pins: cell.pins.clone(),
        }
    }
}

/// Parse a function name string to CellFunction
fn parse_cell_function(s: &str) -> Result<CellFunction, LibraryLoadError> {
    let lower = s.to_lowercase();
    // `table3:e8`: a truth table over that many inputs, in hexadecimal
    if let Some((inputs, table)) = lower
        .strip_prefix("table")
        .and_then(|rest| rest.split_once(':'))
    {
        if let (Ok(inputs @ 1..=6), Ok(table)) =
            (inputs.parse::<u8>(), u64::from_str_radix(table, 16))
        {
            return Ok(CellFunction::Table { inputs, table });
        }
    }
    match lower.as_str() {
        "inv" | "not" => Ok(CellFunction::Inv),
        "buf" | "buffer" => Ok(CellFunction::Buf),
        "nand2" => Ok(CellFunction::Nand2),
        "nand3" => Ok(CellFunction::Nand3),
        "nand4" => Ok(CellFunction::Nand4),
        "nor2" => Ok(CellFunction::Nor2),
        "nor3" => Ok(CellFunction::Nor3),
        "nor4" => Ok(CellFunction::Nor4),
        "and2" => Ok(CellFunction::And2),
        "and3" => Ok(CellFunction::And3),
        "and4" => Ok(CellFunction::And4),
        "or2" => Ok(CellFunction::Or2),
        "or3" => Ok(CellFunction::Or3),
        "or4" => Ok(CellFunction::Or4),
        "xor2" => Ok(CellFunction::Xor2),
        "xnor2" => Ok(CellFunction::Xnor2),
        "andnot" | "and_not" => Ok(CellFunction::AndNot),
        "ornot" | "or_not" => Ok(CellFunction::OrNot),
        "aoi21" => Ok(CellFunction::Aoi21),
        "aoi22" => Ok(CellFunction::Aoi22),
        "oai21" => Ok(CellFunction::Oai21),
        "oai22" => Ok(CellFunction::Oai22),
        "lut4" | "sb_lut4" => Ok(CellFunction::Lut4),
        "lut5" => Ok(CellFunction::Lut5),
        "lut6" | "lut6_2" => Ok(CellFunction::Lut6),
        "mux2" => Ok(CellFunction::Mux2),
        "mux4" => Ok(CellFunction::Mux4),
        "ha" | "half_adder" | "halfadder" => Ok(CellFunction::HalfAdder),
        "fa" | "full_adder" | "fulladder" => Ok(CellFunction::FullAdder),
        "carry" | "carry_chain" => Ok(CellFunction::Carry),
        "ccu2" | "ccu2c" => Ok(CellFunction::Ccu2),
        "dff" => Ok(CellFunction::Dff),
        "dffr" | "dff_r" => Ok(CellFunction::DffR),
        "dffe" | "dff_e" => Ok(CellFunction::DffE),
        "dffre" | "dff_re" => Ok(CellFunction::DffRE),
        "latch" => Ok(CellFunction::Latch),
        "ram" | "bram" | "sram" => Ok(CellFunction::Ram),
        "dpr16x4" | "dist_ram16x4" => Ok(CellFunction::DistRam16x4),
        "dsp" | "multiplier" | "mult" => Ok(CellFunction::Dsp),
        "clk_buf" | "clkbuf" | "global_buffer" | "gb" => Ok(CellFunction::ClkBuf),
        "delay_buf" | "delaybuf" => Ok(CellFunction::DelayBuf),
        "diode" => Ok(CellFunction::Diode),
        "pll" | "phase_locked_loop" => Ok(CellFunction::Pll),
        "clk_div" | "clkdiv" | "clock_divider" => Ok(CellFunction::ClkDiv),
        "tristate" | "tri" => Ok(CellFunction::Tristate),
        // Power infrastructure
        "level_shifter_lh" | "lslh" => Ok(CellFunction::LevelShifterLH),
        "level_shifter_hl" | "lshl" => Ok(CellFunction::LevelShifterHL),
        "isolation_and" | "iso_and" => Ok(CellFunction::IsolationAnd),
        "isolation_or" | "iso_or" => Ok(CellFunction::IsolationOr),
        "isolation_latch" | "iso_latch" => Ok(CellFunction::IsolationLatch),
        "retention_dff" | "ret_dff" => Ok(CellFunction::RetentionDff),
        "retention_dffr" | "ret_dffr" => Ok(CellFunction::RetentionDffR),
        "power_switch_header" | "psh" => Ok(CellFunction::PowerSwitchHeader),
        "power_switch_footer" | "psf" => Ok(CellFunction::PowerSwitchFooter),
        "always_on_buf" | "aob" => Ok(CellFunction::AlwaysOnBuf),
        "tie_high" | "tieh" => Ok(CellFunction::TieHigh),
        "tie_low" | "tiel" => Ok(CellFunction::TieLow),
        // NCL
        "c_element" | "celement" | "muller" => Ok(CellFunction::CElement),
        "th12" => Ok(CellFunction::Th12),
        "th22" => Ok(CellFunction::Th22),
        "th13" => Ok(CellFunction::Th13),
        "th23" => Ok(CellFunction::Th23),
        "th33" => Ok(CellFunction::Th33),
        "th14" => Ok(CellFunction::Th14),
        "th24" => Ok(CellFunction::Th24),
        "th34" => Ok(CellFunction::Th34),
        "th44" => Ok(CellFunction::Th44),
        // I/O Pads
        "input_pad" | "ipad" => Ok(CellFunction::InputPad),
        "output_pad" | "opad" => Ok(CellFunction::OutputPad),
        "bidir_pad" | "iopad" => Ok(CellFunction::BidirPad),
        "clock_pad" | "clkpad" => Ok(CellFunction::ClockPad),
        "power_pad" | "vddpad" => Ok(CellFunction::PowerPad),
        "ground_pad" | "vsspad" | "gndpad" => Ok(CellFunction::GroundPad),
        "analog_pad" | "apad" => Ok(CellFunction::AnalogPad),
        "power_pad_ldo" | "vddpad_ldo" | "ldopad" => Ok(CellFunction::PowerPadLdo),
        // Legacy FPGA IO function name → BidirPad
        "io" => Ok(CellFunction::BidirPad),
        _ => {
            // Check for adder with width
            if lower.starts_with("adder") {
                if let Some(width_str) = lower.strip_prefix("adder") {
                    if let Ok(width) = width_str.parse::<u32>() {
                        return Ok(CellFunction::Adder(width));
                    }
                }
            }
            // Default to custom
            Ok(CellFunction::Custom(s.to_string()))
        }
    }
}

/// Format CellFunction to string for TOML
fn format_cell_function(f: &CellFunction) -> String {
    match f {
        CellFunction::Inv => "inv".to_string(),
        CellFunction::Buf => "buf".to_string(),
        CellFunction::Nand2 => "nand2".to_string(),
        CellFunction::Nand3 => "nand3".to_string(),
        CellFunction::Nand4 => "nand4".to_string(),
        CellFunction::Nor2 => "nor2".to_string(),
        CellFunction::Nor3 => "nor3".to_string(),
        CellFunction::Nor4 => "nor4".to_string(),
        CellFunction::And2 => "and2".to_string(),
        CellFunction::And3 => "and3".to_string(),
        CellFunction::And4 => "and4".to_string(),
        CellFunction::Or2 => "or2".to_string(),
        CellFunction::Or3 => "or3".to_string(),
        CellFunction::Or4 => "or4".to_string(),
        CellFunction::Xor2 => "xor2".to_string(),
        CellFunction::Xnor2 => "xnor2".to_string(),
        CellFunction::AndNot => "andnot".to_string(),
        CellFunction::OrNot => "ornot".to_string(),
        CellFunction::Aoi21 => "aoi21".to_string(),
        CellFunction::Aoi22 => "aoi22".to_string(),
        CellFunction::Oai21 => "oai21".to_string(),
        CellFunction::Oai22 => "oai22".to_string(),
        CellFunction::Lut4 => "lut4".to_string(),
        CellFunction::Lut5 => "lut5".to_string(),
        CellFunction::Lut6 => "lut6".to_string(),
        CellFunction::Mux2 => "mux2".to_string(),
        CellFunction::Mux4 => "mux4".to_string(),
        CellFunction::Table { inputs, table } => format!("table{inputs}:{table:x}"),
        CellFunction::HalfAdder => "half_adder".to_string(),
        CellFunction::FullAdder => "full_adder".to_string(),
        CellFunction::Carry => "carry".to_string(),
        CellFunction::Ccu2 => "ccu2".to_string(),
        CellFunction::Adder(n) => format!("adder{}", n),
        CellFunction::Dff => "dff".to_string(),
        CellFunction::DffR => "dffr".to_string(),
        CellFunction::DffE => "dffe".to_string(),
        CellFunction::DffRE => "dffre".to_string(),
        CellFunction::Latch => "latch".to_string(),
        CellFunction::Ram => "ram".to_string(),
        CellFunction::DistRam16x4 => "dpr16x4".to_string(),
        CellFunction::Dsp => "dsp".to_string(),
        CellFunction::ClkBuf => "clk_buf".to_string(),
        CellFunction::DelayBuf => "delay_buf".to_string(),
        CellFunction::Diode => "diode".to_string(),
        CellFunction::Pll => "pll".to_string(),
        CellFunction::ClkDiv => "clk_div".to_string(),
        CellFunction::Tristate => "tristate".to_string(),
        CellFunction::LevelShifterLH => "level_shifter_lh".to_string(),
        CellFunction::LevelShifterHL => "level_shifter_hl".to_string(),
        CellFunction::IsolationAnd => "isolation_and".to_string(),
        CellFunction::IsolationOr => "isolation_or".to_string(),
        CellFunction::IsolationLatch => "isolation_latch".to_string(),
        CellFunction::RetentionDff => "retention_dff".to_string(),
        CellFunction::RetentionDffR => "retention_dffr".to_string(),
        CellFunction::PowerSwitchHeader => "power_switch_header".to_string(),
        CellFunction::PowerSwitchFooter => "power_switch_footer".to_string(),
        CellFunction::AlwaysOnBuf => "always_on_buf".to_string(),
        CellFunction::TieHigh => "tie_high".to_string(),
        CellFunction::TieLow => "tie_low".to_string(),
        // I/O Pads
        CellFunction::InputPad => "input_pad".to_string(),
        CellFunction::OutputPad => "output_pad".to_string(),
        CellFunction::BidirPad => "bidir_pad".to_string(),
        CellFunction::ClockPad => "clock_pad".to_string(),
        CellFunction::PowerPad => "power_pad".to_string(),
        CellFunction::GroundPad => "ground_pad".to_string(),
        CellFunction::AnalogPad => "analog_pad".to_string(),
        CellFunction::PowerPadLdo => "power_pad_ldo".to_string(),
        CellFunction::Custom(s) => s.clone(),
        CellFunction::Blackbox { name, .. } => format!("blackbox:{}", name),
        // Floating-Point soft macros
        CellFunction::FpAdd32 => "fp_add32".to_string(),
        CellFunction::FpSub32 => "fp_sub32".to_string(),
        CellFunction::FpMul32 => "fp_mul32".to_string(),
        CellFunction::FpDiv32 => "fp_div32".to_string(),
        CellFunction::FpLt32 => "fp_lt32".to_string(),
        CellFunction::FpGt32 => "fp_gt32".to_string(),
        CellFunction::FpLe32 => "fp_le32".to_string(),
        CellFunction::FpGe32 => "fp_ge32".to_string(),
        // NCL Threshold Gates
        CellFunction::Th12 => "th12".to_string(),
        CellFunction::CElement => "c_element".to_string(),
        CellFunction::Th22 => "th22".to_string(),
        CellFunction::Th13 => "th13".to_string(),
        CellFunction::Th23 => "th23".to_string(),
        CellFunction::Th33 => "th33".to_string(),
        CellFunction::Th14 => "th14".to_string(),
        CellFunction::Th24 => "th24".to_string(),
        CellFunction::Th34 => "th34".to_string(),
        CellFunction::Th44 => "th44".to_string(),
        CellFunction::Thmn { m, n } => format!("th{}{}", m, n),
        CellFunction::NclCompletion { width } => format!("ncl_completion{}", width),
    }
}

/// Parse fault type string
fn parse_fault_type(s: &str) -> FaultType {
    match s.to_lowercase().as_str() {
        "stuck_at_0" | "sa0" => FaultType::StuckAt0,
        "stuck_at_1" | "sa1" => FaultType::StuckAt1,
        "transient" | "seu" => FaultType::Transient,
        "delay" => FaultType::Delay,
        "bridge" => FaultType::Bridge,
        "timing" | "setup_hold" => FaultType::Timing,
        "open" | "open_circuit" => FaultType::Open,
        "data_retention" | "retention" => FaultType::DataRetention,
        "clock_path" | "clock" => FaultType::ClockPath,
        "reset_path" | "reset" => FaultType::ResetPath,
        _ => FaultType::StuckAt0, // Default
    }
}

/// Format fault type to string
fn format_fault_type(f: &FaultType) -> String {
    match f {
        FaultType::StuckAt0 => "stuck_at_0".to_string(),
        FaultType::StuckAt1 => "stuck_at_1".to_string(),
        FaultType::Transient => "transient".to_string(),
        FaultType::Delay => "delay".to_string(),
        FaultType::Bridge => "bridge".to_string(),
        FaultType::Timing => "timing".to_string(),
        FaultType::Open => "open".to_string(),
        FaultType::DataRetention => "data_retention".to_string(),
        FaultType::ClockPath => "clock_path".to_string(),
        FaultType::ResetPath => "reset_path".to_string(),
    }
}

/// Summary of derating calculations for a library
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct LibraryDeratingSummary {
    /// Library name
    pub library_name: String,
    /// Reference temperature
    pub reference_temperature_c: f64,
    /// Reference voltage
    pub reference_voltage_v: f64,
    /// Operating conditions used
    pub operating_conditions: OperatingConditions,
    /// Calculated derating factors
    pub derating_factors: DeratingFactors,
    /// Total FIT at reference conditions
    pub base_total_fit: f64,
    /// Total FIT at operating conditions
    pub derated_total_fit: f64,
    /// Number of cells in library
    pub cell_count: usize,
}

impl LibraryDeratingSummary {
    /// Format a human-readable summary
    pub fn format_report(&self) -> String {
        let mut output = String::new();
        output.push_str(&format!(
            "FIT Derating Summary for: {}\n",
            self.library_name
        ));
        output.push_str("═══════════════════════════════════════════════════════════════\n\n");

        output.push_str("Reference Conditions:\n");
        output.push_str(&format!(
            "  Temperature: {:.1}°C\n",
            self.reference_temperature_c
        ));
        output.push_str(&format!("  Voltage: {:.2}V\n\n", self.reference_voltage_v));

        output.push_str("Operating Conditions:\n");
        output.push_str(&format!(
            "  Temperature: {:.1}°C\n",
            self.operating_conditions.temperature_c
        ));
        output.push_str(&format!(
            "  Voltage: {:.2}V\n",
            self.operating_conditions.voltage_v
        ));
        output.push_str(&format!(
            "  Process Corner: {:?}\n\n",
            self.operating_conditions.corner
        ));

        output.push_str("Derating Factors:\n");
        output.push_str(&format!(
            "  Temperature (Arrhenius): {:.3}×\n",
            self.derating_factors.temperature_factor
        ));
        output.push_str(&format!(
            "  Voltage stress: {:.3}×\n",
            self.derating_factors.voltage_factor
        ));
        output.push_str(&format!(
            "  Process corner: {:.3}×\n",
            self.derating_factors.process_factor
        ));
        output.push_str(&format!(
            "  Combined: {:.3}×\n\n",
            self.derating_factors.combined_factor
        ));

        output.push_str(&format!("Library: {} cells\n", self.cell_count));
        output.push_str(&format!(
            "Base Total FIT (at ref): {:.4} FIT\n",
            self.base_total_fit
        ));
        output.push_str(&format!(
            "Derated Total FIT (at op): {:.4} FIT\n",
            self.derated_total_fit
        ));

        output
    }
}

// ============================================================================
// Decomposition Rules
// ============================================================================

/// Rule for decomposing word-level operations to library cells
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct DecompositionRule {
    /// Name/description of the rule
    pub name: String,
    /// Source operation type
    pub source: DecompSource,
    /// Target cell functions
    pub targets: Vec<CellFunction>,
    /// How to wire the decomposed cells
    pub connectivity: DecompConnectivity,
    /// FIT multiplier (for adjusting shared failure modes)
    pub fit_multiplier: f64,
}

impl DecompositionRule {
    /// Check if this rule matches a LirOp
    pub fn matches(&self, op: &LirOp) -> bool {
        matches!(
            (&self.source, op),
            (DecompSource::Xor, LirOp::Xor { .. })
                | (DecompSource::And, LirOp::And { .. })
                | (DecompSource::Or, LirOp::Or { .. })
                | (DecompSource::Not, LirOp::Not { .. })
                | (DecompSource::Mux2, LirOp::Mux2 { .. })
                | (DecompSource::Add, LirOp::Add { .. })
                | (DecompSource::Sub, LirOp::Sub { .. })
                | (DecompSource::Eq, LirOp::Eq { .. })
                | (DecompSource::Lt, LirOp::Lt { .. })
                | (DecompSource::Reg, LirOp::Reg { .. })
        )
    }
}

/// Source operation for decomposition
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub enum DecompSource {
    // Basic logic
    And,
    Or,
    Xor,
    Not,
    Nand,
    Nor,

    // Mux
    Mux2,
    MuxN,

    // Arithmetic
    Add,
    Sub,
    Mul,

    // Comparison
    Eq,
    Ne,
    Lt,
    Le,
    Gt,
    Ge,

    // Sequential
    Reg,
    Latch,

    // Reduction
    RedAnd,
    RedOr,
    RedXor,

    // Shift
    Shl,
    Shr,
}

/// How to connect decomposed cells
#[derive(Debug, Clone, Serialize, Deserialize)]
pub enum DecompConnectivity {
    /// Simple chain (output of one feeds next)
    Chain,
    /// Parallel with reduction (e.g., bit-slice operations)
    ParallelReduce,
    /// Tree structure (e.g., for wide AND/OR)
    Tree,
    /// Ripple carry (for adders)
    RippleCarry,
    /// Custom connectivity pattern
    Custom(String),
}

// ============================================================================
// Tests
// ============================================================================

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn test_library_creation() {
        let mut lib = TechLibrary::new("test_lib");

        lib.add_cell(LibraryCell::new_comb("INV_X1", CellFunction::Inv, 0.05));
        lib.add_cell(LibraryCell::new_comb("NAND2_X1", CellFunction::Nand2, 0.1));

        assert_eq!(lib.cell_count(), 2);
        assert!(lib.get_cell("INV_X1").is_some());
        assert!(lib.get_cell("NAND2_X1").is_some());
        assert!(lib.get_cell("NONEXISTENT").is_none());
    }

    #[test]
    fn test_find_by_function() {
        let mut lib = TechLibrary::new("test_lib");

        lib.add_cell(LibraryCell::new_comb("NAND2_X1", CellFunction::Nand2, 0.1));
        lib.add_cell(LibraryCell::new_comb("NAND2_X2", CellFunction::Nand2, 0.15));

        let nand_cells = lib.find_cells_by_function(&CellFunction::Nand2);
        assert_eq!(nand_cells.len(), 2);
    }

    #[test]
    fn test_find_best_cell() {
        let mut lib = TechLibrary::new("test_lib");

        lib.add_cell(LibraryCell::new_comb("NAND2_X2", CellFunction::Nand2, 0.15));
        lib.add_cell(LibraryCell::new_comb("NAND2_X1", CellFunction::Nand2, 0.1));

        let best = lib.find_best_cell(&CellFunction::Nand2).unwrap();
        assert_eq!(best.name, "NAND2_X1");
        assert!((best.fit - 0.1).abs() < 0.001);
    }

    #[test]
    fn test_cell_with_failure_modes() {
        let cell = LibraryCell::new_comb("NAND2_X1", CellFunction::Nand2, 0.1)
            .with_default_failure_modes();

        assert_eq!(cell.failure_modes.len(), 2);
        let total_fit: f64 = cell.failure_modes.iter().map(|f| f.fit).sum();
        assert!((total_fit - 0.1).abs() < 0.001);
    }

    #[test]
    fn test_decomposition_rule() {
        let rule = DecompositionRule {
            name: "xor_to_nand".to_string(),
            source: DecompSource::Xor,
            targets: vec![
                CellFunction::Nand2,
                CellFunction::Nand2,
                CellFunction::Nand2,
                CellFunction::Nand2,
            ],
            connectivity: DecompConnectivity::Custom("xor_nand_pattern".to_string()),
            fit_multiplier: 0.9,
        };

        assert!(rule.matches(&LirOp::Xor { width: 1 }));
        assert!(!rule.matches(&LirOp::And { width: 1 }));
    }

    #[test]
    fn test_cell_function_pins() {
        let (inputs, outputs) = CellFunction::FullAdder.default_pins();
        assert_eq!(inputs.len(), 3); // a, b, cin
        assert_eq!(outputs.len(), 2); // sum, cout

        let (inputs, outputs) = CellFunction::Dff.default_pins();
        assert_eq!(inputs.len(), 2); // clk, d
        assert_eq!(outputs.len(), 1); // q
    }

    #[test]
    fn test_sequential_detection() {
        assert!(CellFunction::Dff.is_sequential());
        assert!(CellFunction::DffR.is_sequential());
        assert!(CellFunction::Latch.is_sequential());
        assert!(!CellFunction::Nand2.is_sequential());
        assert!(!CellFunction::FullAdder.is_sequential());
    }

    // ======================================================================
    // Derating Tests
    // ======================================================================

    #[test]
    fn test_arrhenius_at_reference() {
        // At reference temperature, factor should be 1.0
        let factor = arrhenius_acceleration_factor(25.0, 25.0);
        assert!((factor - 1.0).abs() < 0.001);
    }

    #[test]
    fn test_arrhenius_higher_temp() {
        // At higher temperature, factor should be > 1
        let factor = arrhenius_acceleration_factor(85.0, 25.0);
        assert!(factor > 1.0);

        // At automotive junction temperature (125°C), should be significantly higher
        let auto_factor = arrhenius_acceleration_factor(125.0, 25.0);
        assert!(auto_factor > factor);
    }

    #[test]
    fn test_arrhenius_lower_temp() {
        // At lower temperature, factor should be < 1
        let factor = arrhenius_acceleration_factor(0.0, 25.0);
        assert!(factor < 1.0);
    }

    #[test]
    fn test_voltage_at_reference() {
        // At reference voltage, factor should be 1.0
        let factor = voltage_acceleration_factor(1.0, 1.0);
        assert!((factor - 1.0).abs() < 0.001);
    }

    #[test]
    fn test_voltage_overvoltage() {
        // At 10% overvoltage, factor should be > 1
        let factor = voltage_acceleration_factor(1.1, 1.0);
        assert!(factor > 1.0);
    }

    #[test]
    fn test_voltage_undervoltage() {
        // At undervoltage, factor should be < 1
        let factor = voltage_acceleration_factor(0.9, 1.0);
        assert!(factor < 1.0);
    }

    #[test]
    fn test_process_corner_factors() {
        assert!((process_corner_factor(ProcessCorner::Best) - 0.7).abs() < 0.001);
        assert!((process_corner_factor(ProcessCorner::Typical) - 1.0).abs() < 0.001);
        assert!((process_corner_factor(ProcessCorner::Worst) - 1.5).abs() < 0.001);
    }

    #[test]
    fn test_derating_factors_combined() {
        let conditions = OperatingConditions::new(85.0, 1.0, ProcessCorner::Typical);
        let factors = DeratingFactors::calculate(&conditions, 25.0, 1.0);

        // Combined should be product of individual factors
        let expected = factors.temperature_factor * factors.voltage_factor * factors.process_factor;
        assert!((factors.combined_factor - expected).abs() < 0.001);
    }

    #[test]
    fn test_cell_derated_fit() {
        let cell = LibraryCell::new_comb("NAND2_X1", CellFunction::Nand2, 1.0);

        // At reference conditions, derated FIT should equal base FIT
        let ref_conditions = OperatingConditions::default();
        let derated = cell.derated_fit(&ref_conditions, Some(25.0), Some(1.0));
        assert!((derated - 1.0).abs() < 0.001);

        // At elevated temperature, derated FIT should be higher
        let hot_conditions = OperatingConditions::new(85.0, 1.0, ProcessCorner::Typical);
        let derated_hot = cell.derated_fit(&hot_conditions, Some(25.0), Some(1.0));
        assert!(derated_hot > 1.0);
    }

    #[test]
    fn test_library_derating() {
        let mut lib = TechLibrary::new("test_lib").with_reference_conditions(25.0, 1.0);

        lib.add_cell(LibraryCell::new_comb("INV_X1", CellFunction::Inv, 0.05));
        lib.add_cell(LibraryCell::new_comb("NAND2_X1", CellFunction::Nand2, 0.1));

        let conditions = OperatingConditions::automotive_junction();
        let derated_inv = lib.get_derated_fit("INV_X1", &conditions).unwrap();

        // Should be higher than base FIT (0.05) due to elevated temp
        assert!(derated_inv > 0.05);
    }

    #[test]
    fn test_library_total_derated_fit() {
        let mut lib = TechLibrary::new("test_lib").with_reference_conditions(25.0, 1.0);

        lib.add_cell(LibraryCell::new_comb("INV_X1", CellFunction::Inv, 0.05));
        lib.add_cell(LibraryCell::new_comb("NAND2_X1", CellFunction::Nand2, 0.1));

        // At reference, total should be 0.15
        let ref_conditions = OperatingConditions::default();
        let ref_total = lib.total_derated_fit(&ref_conditions);
        assert!((ref_total - 0.15).abs() < 0.001);

        // At elevated temp, should be higher
        let hot_conditions = OperatingConditions::industrial();
        let hot_total = lib.total_derated_fit(&hot_conditions);
        assert!(hot_total > ref_total);
    }

    #[test]
    fn test_derating_presets() {
        // Test that presets produce expected relative ordering
        let automotive = DeratingPreset::AUTOMOTIVE_ASILD.to_operating_conditions(1.0);
        let consumer = DeratingPreset::CONSUMER.to_operating_conditions(1.0);

        let auto_factors = DeratingFactors::calculate_from_defaults(&automotive);
        let consumer_factors = DeratingFactors::calculate_from_defaults(&consumer);

        // Automotive should have higher derating factor than consumer
        assert!(auto_factors.combined_factor > consumer_factors.combined_factor);
    }

    #[test]
    fn test_derating_summary() {
        let mut lib = TechLibrary::new("test_lib").with_reference_conditions(25.0, 1.0);

        lib.add_cell(LibraryCell::new_comb("NAND2_X1", CellFunction::Nand2, 0.1));

        let conditions = OperatingConditions::industrial();
        let summary = lib.derating_summary(&conditions);

        assert_eq!(summary.library_name, "test_lib");
        assert_eq!(summary.cell_count, 1);
        assert!((summary.base_total_fit - 0.1).abs() < 0.001);
        assert!(summary.derated_total_fit > summary.base_total_fit);
    }

    #[test]
    fn test_derating_report_format() {
        let mut lib = TechLibrary::new("test_lib").with_reference_conditions(25.0, 1.0);

        lib.add_cell(LibraryCell::new_comb("NAND2_X1", CellFunction::Nand2, 0.1));

        let summary = lib.derating_summary(&OperatingConditions::automotive_junction());
        let report = summary.format_report();

        assert!(report.contains("FIT Derating Summary"));
        assert!(report.contains("test_lib"));
        assert!(report.contains("Temperature (Arrhenius)"));
        assert!(report.contains("Combined:"));
    }

    #[test]
    fn test_cell_derated_failure_modes() {
        let cell = LibraryCell::new_comb("NAND2_X1", CellFunction::Nand2, 0.1)
            .with_default_failure_modes();

        let hot_conditions = OperatingConditions::new(100.0, 1.0, ProcessCorner::Worst);
        let derated_modes = cell.derated_failure_modes(&hot_conditions, Some(25.0), Some(1.0));

        // Should have same number of failure modes
        assert_eq!(derated_modes.len(), cell.failure_modes.len());

        // Each derated mode should be higher than base
        for (base, derated) in cell.failure_modes.iter().zip(derated_modes.iter()) {
            assert!(derated.fit > base.fit);
        }
    }

    // ======================================================================
    // TOML Parsing Tests
    // ======================================================================

    #[test]
    fn test_toml_parse_simple_library() {
        let toml_content = r#"
            [library]
            name = "test_lib"
            version = "1.0"
            process_node_nm = 7
            reference_temperature_c = 25.0
            reference_voltage_v = 1.0

            [[cells]]
            name = "INV_X1"
            function = "inv"
            fit = 0.05
        "#;

        let lib = TechLibrary::from_toml(toml_content).expect("Failed to parse TOML");

        assert_eq!(lib.name, "test_lib");
        assert_eq!(lib.process_node, Some(7));
        assert_eq!(lib.cell_count(), 1);

        let inv = lib.get_cell("INV_X1").expect("INV_X1 not found");
        assert_eq!(inv.function, CellFunction::Inv);
        assert!((inv.fit - 0.05).abs() < 0.001);
    }

    #[test]
    fn test_toml_parse_with_timing() {
        let toml_content = r#"
            [library]
            name = "timing_test"

            [[cells]]
            name = "NAND2_X1"
            function = "nand2"
            fit = 0.10

            [cells.timing]
            arcs = [
                { arc = "a->y", rise_base_ps = 20, rise_slope_ps_per_ff = 0.5, fall_base_ps = 18, fall_slope_ps_per_ff = 0.4 },
                { arc = "b->y", rise_base_ps = 22, rise_slope_ps_per_ff = 0.6, fall_base_ps = 19, fall_slope_ps_per_ff = 0.5 }
            ]
        "#;

        let lib = TechLibrary::from_toml(toml_content).expect("Failed to parse TOML");
        let cell = lib.get_cell("NAND2_X1").expect("NAND2_X1 not found");

        let timing = cell.timing.as_ref().expect("No timing data");
        assert_eq!(timing.arcs.len(), 2);

        let arc_a = timing.arcs.get("a->y").expect("arc a->y not found");
        assert_eq!(arc_a.rise_base_ps, 20);
        assert!((arc_a.rise_slope_ps_per_ff - 0.5).abs() < 0.001);
    }

    #[test]
    fn test_toml_parse_with_failure_modes() {
        let toml_content = r#"
            [library]
            name = "failure_test"

            [[cells]]
            name = "DFFE_X1"
            function = "dffe"
            fit = 0.25
            setup_ps = 50
            hold_ps = 20
            clk_to_q_ps = 80

            [[cells.failure_modes]]
            name = "stuck_at_0"
            fit = 0.05
            fault_type = "stuck_at_0"

            [[cells.failure_modes]]
            name = "setup_violation"
            fit = 0.05
            fault_type = "timing"
            mechanism = "setup_slack_violation"
        "#;

        let lib = TechLibrary::from_toml(toml_content).expect("Failed to parse TOML");
        let cell = lib.get_cell("DFFE_X1").expect("DFFE_X1 not found");

        assert_eq!(cell.setup_ps, Some(50));
        assert_eq!(cell.hold_ps, Some(20));
        assert_eq!(cell.clk_to_q_ps, Some(80));

        assert_eq!(cell.failure_modes.len(), 2);
        assert_eq!(cell.failure_modes[0].name, "stuck_at_0");
        assert_eq!(cell.failure_modes[1].fault_type, FaultType::Timing);
    }

    #[test]
    fn test_toml_roundtrip() {
        // Create a library programmatically
        let mut lib = TechLibrary::new("roundtrip_test");
        lib.version = Some("1.0".to_string());
        lib.process_node = Some(7);
        lib.reference_temperature = Some(25.0);
        lib.reference_voltage = Some(1.0);

        lib.add_cell(
            LibraryCell::new_comb("NAND2_X1", CellFunction::Nand2, 0.1)
                .with_default_failure_modes(),
        );

        // Convert to TOML and back
        let toml_str = lib.to_toml().expect("Failed to serialize");
        let lib2 = TechLibrary::from_toml(&toml_str).expect("Failed to parse");

        assert_eq!(lib2.name, "roundtrip_test");
        assert_eq!(lib2.cell_count(), 1);

        let cell = lib2.get_cell("NAND2_X1").expect("NAND2_X1 not found");
        assert!((cell.fit - 0.1).abs() < 0.001);
        assert_eq!(cell.failure_modes.len(), 2);
    }

    #[test]
    fn test_parse_cell_function() {
        // Test various function name formats
        assert_eq!(parse_cell_function("inv").unwrap(), CellFunction::Inv);
        assert_eq!(parse_cell_function("NOT").unwrap(), CellFunction::Inv);
        assert_eq!(parse_cell_function("nand2").unwrap(), CellFunction::Nand2);
        assert_eq!(parse_cell_function("NAND2").unwrap(), CellFunction::Nand2);
        assert_eq!(parse_cell_function("xor2").unwrap(), CellFunction::Xor2);
        assert_eq!(parse_cell_function("dff").unwrap(), CellFunction::Dff);
        assert_eq!(parse_cell_function("dffe").unwrap(), CellFunction::DffE);
        assert_eq!(
            parse_cell_function("level_shifter_lh").unwrap(),
            CellFunction::LevelShifterLH
        );
        assert_eq!(
            parse_cell_function("iso_and").unwrap(),
            CellFunction::IsolationAnd
        );
    }

    #[test]
    fn test_generic_asic_has_ncl_cells() {
        let lib = get_stdlib_library("generic_asic").expect("Failed to load generic_asic library");

        // Verify TH22 (C-element) is present
        let th22 = lib.find_best_cell(&CellFunction::Th22);
        assert!(
            th22.is_some(),
            "TH22 cell should be present in generic_asic library"
        );
        let th22 = th22.unwrap();
        assert_eq!(th22.name, "TH22_X1");

        // Verify TH12 is present
        let th12 = lib.find_best_cell(&CellFunction::Th12);
        assert!(
            th12.is_some(),
            "TH12 cell should be present in generic_asic library"
        );
        let th12 = th12.unwrap();
        assert_eq!(th12.name, "TH12_X1");
    }

    #[test]
    fn test_ice40_library_loads() {
        let lib = get_stdlib_library("ice40").expect("Failed to load ice40 library");
        assert_eq!(lib.name, "ice40");

        // Verify basic gates are present
        let inv = lib.find_best_cell(&CellFunction::Inv);
        assert!(inv.is_some(), "INV cell should be present in ice40 library");
        assert!(
            inv.unwrap().name.starts_with("SB_LUT4"),
            "ice40 INV should be an SB_LUT4 variant"
        );

        let and2 = lib.find_best_cell(&CellFunction::And2);
        assert!(
            and2.is_some(),
            "AND2 cell should be present in ice40 library"
        );

        let or2 = lib.find_best_cell(&CellFunction::Or2);
        assert!(or2.is_some(), "OR2 cell should be present in ice40 library");

        let xor2 = lib.find_best_cell(&CellFunction::Xor2);
        assert!(
            xor2.is_some(),
            "XOR2 cell should be present in ice40 library"
        );
    }

    #[test]
    fn test_ice40_has_sequential_cells() {
        let lib = get_stdlib_library("ice40").expect("Failed to load ice40 library");

        // Verify DFF is present
        let dff = lib.find_best_cell(&CellFunction::Dff);
        assert!(dff.is_some(), "DFF cell should be present in ice40 library");
        assert_eq!(dff.unwrap().name, "SB_DFF");

        // Verify DFF with enable
        let dffe = lib.find_best_cell(&CellFunction::DffE);
        assert!(
            dffe.is_some(),
            "DFF with enable should be present in ice40 library"
        );
        assert_eq!(dffe.unwrap().name, "SB_DFFE");
    }

    #[test]
    fn test_ice40_aliases() {
        // Test that aliases work correctly
        let ice40 = get_stdlib_library("ice40").expect("Failed to load ice40");
        let lattice = get_stdlib_library("lattice").expect("Failed to load lattice alias");
        let lattice_ice40 =
            get_stdlib_library("lattice_ice40").expect("Failed to load lattice_ice40 alias");

        assert_eq!(ice40.name, lattice.name);
        assert_eq!(ice40.name, lattice_ice40.name);
    }

    #[test]
    fn test_nexus_library_loads() {
        let lib = get_stdlib_library("nexus").expect("Failed to load nexus library");
        assert_eq!(lib.name, "nexus");

        // Verify basic gates (OXIDE_COMB variants)
        let inv = lib.find_best_cell(&CellFunction::Inv);
        assert!(inv.is_some(), "INV cell should be present in nexus library");
        assert!(
            inv.unwrap().name.starts_with("OXIDE_COMB"),
            "nexus INV should be an OXIDE_COMB variant"
        );

        let and2 = lib.find_best_cell(&CellFunction::And2);
        assert!(
            and2.is_some(),
            "AND2 cell should be present in nexus library"
        );

        let or2 = lib.find_best_cell(&CellFunction::Or2);
        assert!(or2.is_some(), "OR2 cell should be present in nexus library");

        let xor2 = lib.find_best_cell(&CellFunction::Xor2);
        assert!(
            xor2.is_some(),
            "XOR2 cell should be present in nexus library"
        );

        // Verify LUT4 primitive
        let lut4 = lib.find_best_cell(&CellFunction::Lut4);
        assert!(
            lut4.is_some(),
            "LUT4 cell should be present in nexus library"
        );
        assert_eq!(lut4.unwrap().name, "OXIDE_COMB");
    }

    #[test]
    fn test_nexus_has_sequential_cells() {
        let lib = get_stdlib_library("nexus").expect("Failed to load nexus library");

        let dff = lib.find_best_cell(&CellFunction::Dff);
        assert!(dff.is_some(), "DFF cell should be present in nexus library");
        assert_eq!(dff.unwrap().name, "OXIDE_FF");

        let dff_r = lib.find_best_cell(&CellFunction::DffR);
        assert!(
            dff_r.is_some(),
            "DFF with reset should be present in nexus library"
        );

        let dff_e = lib.find_best_cell(&CellFunction::DffE);
        assert!(
            dff_e.is_some(),
            "DFF with enable should be present in nexus library"
        );

        let dff_re = lib.find_best_cell(&CellFunction::DffRE);
        assert!(
            dff_re.is_some(),
            "DFF with reset+enable should be present in nexus library"
        );
    }

    #[test]
    fn test_nexus_has_hard_blocks() {
        let lib = get_stdlib_library("nexus").expect("Failed to load nexus library");

        // BRAM
        let ram = lib.find_best_cell(&CellFunction::Ram);
        assert!(ram.is_some(), "RAM cell should be present in nexus library");
        let ram = ram.unwrap();
        assert_eq!(ram.name, "DP16K");
        assert!(ram.ram_info.is_some());
        let ram_info = ram.ram_info.as_ref().unwrap();
        assert_eq!(ram_info.block_bits, 18432);
        assert!(ram_info.true_dual_port);

        // DSP
        let dsp = lib.find_best_cell(&CellFunction::Dsp);
        assert!(dsp.is_some(), "DSP cell should be present in nexus library");
        let dsp = dsp.unwrap();
        assert_eq!(dsp.name, "MULT18X18");
        assert!(dsp.dsp_info.is_some());

        // PLL
        let pll = lib.find_best_cell(&CellFunction::Pll);
        assert!(pll.is_some(), "PLL cell should be present in nexus library");
        assert_eq!(pll.unwrap().name, "PLLA");

        // Clock buffer
        let clk = lib.find_best_cell(&CellFunction::ClkBuf);
        assert!(
            clk.is_some(),
            "ClkBuf cell should be present in nexus library"
        );
        assert_eq!(clk.unwrap().name, "DCC");
    }

    #[test]
    fn test_nexus_aliases() {
        let nexus = get_stdlib_library("nexus").expect("Failed to load nexus");
        let certuspro = get_stdlib_library("certuspro").expect("Failed to load certuspro alias");
        let certuspro_nx =
            get_stdlib_library("certuspro_nx").expect("Failed to load certuspro_nx alias");
        let lattice_nexus =
            get_stdlib_library("lattice_nexus").expect("Failed to load lattice_nexus alias");

        assert_eq!(nexus.name, certuspro.name);
        assert_eq!(nexus.name, certuspro_nx.name);
        assert_eq!(nexus.name, lattice_nexus.name);
    }

    #[test]
    fn test_nexus_has_io_cells() {
        let lib = get_stdlib_library("nexus").expect("Failed to load nexus library");

        // Should have bidirectional IO
        let bidir_cells: Vec<_> = lib
            .cells
            .iter()
            .filter(|(_, c)| matches!(c.function, CellFunction::BidirPad))
            .collect();
        assert!(
            bidir_cells.len() >= 2,
            "nexus should have SEIO18 and SEIO33 bidirectional pads"
        );

        // Should have input-only and output-only
        let input_cells: Vec<_> = lib
            .cells
            .iter()
            .filter(|(_, c)| matches!(c.function, CellFunction::InputPad))
            .collect();
        assert!(input_cells.len() >= 2, "nexus should have input-only pads");

        let output_cells: Vec<_> = lib
            .cells
            .iter()
            .filter(|(_, c)| matches!(c.function, CellFunction::OutputPad))
            .collect();
        assert!(
            output_cells.len() >= 2,
            "nexus should have output-only pads"
        );
    }
}
