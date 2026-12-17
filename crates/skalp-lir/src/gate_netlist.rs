//! Gate-Level Netlist - Output of Technology Mapping
//!
//! This module provides a gate-level representation of hardware designs,
//! where each cell is a library primitive with associated FIT rates.
//!
//! # Flow
//!
//! ```text
//! WordLir (word-level) → TechMapper → GateNetlist (gate-level with library cells)
//!                                          ↓
//!                              Fault Simulation / FMEDA
//! ```
//!
//! Unlike `Lir` (technology-independent), `GateNetlist` uses specific library
//! cells with known FIT rates and failure modes from the technology library.

use crate::lir::LirSafetyInfo;
use crate::tech_library::CellFunction;
use indexmap::IndexMap;
use serde::{Deserialize, Serialize};
use skalp_frontend::hir::DetectionConfig;
use std::collections::HashMap;

// ============================================================================
// Cell Types
// ============================================================================

/// Unique identifier for a cell in the netlist
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Serialize, Deserialize)]
pub struct CellId(pub u32);

/// Unique identifier for a net (wire)
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Serialize, Deserialize)]
pub struct GateNetId(pub u32);

/// A cell instance in the gate netlist
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct Cell {
    /// Unique identifier
    pub id: CellId,
    /// Library cell type name (e.g., "NAND2_X1", "FA_X1", "DFF_X1")
    pub cell_type: String,
    /// Library name this cell comes from
    pub library: String,
    /// Cell function (from library) - used for simulation primitive mapping
    pub function: Option<CellFunction>,
    /// FIT rate for this cell (from library)
    pub fit: f64,
    /// Failure modes with their FIT contributions
    pub failure_modes: Vec<CellFailureMode>,
    /// Input net IDs
    pub inputs: Vec<GateNetId>,
    /// Output net IDs
    pub outputs: Vec<GateNetId>,
    /// Hierarchical path for traceability (e.g., "top.counter.adder.bit3")
    pub path: String,
    /// Clock net (for sequential cells)
    pub clock: Option<GateNetId>,
    /// Reset net (for sequential cells with reset)
    pub reset: Option<GateNetId>,
    /// Source WordLir operation this came from (for debug/traceability)
    pub source_op: Option<String>,
    /// Safety classification: Functional vs SafetyMechanism
    /// Used for ISO 26262 FMEDA to track λSM (safety mechanism failure rate)
    pub safety_classification: CellSafetyClassification,
    /// LUT initialization value (for FPGA LUT cells)
    /// For LUT4: 16-bit truth table, For LUT6: 64-bit truth table
    pub lut_init: Option<u64>,
    /// Vendor-specific parameters (e.g., READ_MODE, WRITE_MODE for BRAM cells)
    #[serde(default)]
    pub parameters: IndexMap<String, String>,
}

/// Parameter on an output pad: why it may drive a pin the board does not list as safe.
pub const DRIVE_OVERRIDE_PARAM: &str = "DRIVE_OVERRIDE";

/// Parameter set to "1" on a bidirectional pad whose second input is a
/// tristate control (high = the pad does not drive, as a vendor IO buffer's
/// `T` pin) rather than an output enable (high = the pad drives).
pub const OE_ACTIVE_LOW_PARAM: &str = "OE_ACTIVE_LOW";

/// Cell parameter holding a memory cell's initial contents: one hexadecimal
/// word per address, in address order, separated by spaces. Addresses past
/// the last word start as zero.
pub const MEMORY_INIT_PARAM: &str = "MEMORY_INIT";

/// Parameter set to "1" on a flip-flop that powers up high.
pub const FF_INIT_PARAM: &str = "INIT";

/// Parameter naming another cell (by its path) that a cell is to be placed
/// next to when it is placed around an earlier placement: a copy of a
/// design's cell (a replica of one of its paths) then sees wires like the
/// original's
pub const PLACE_NEAR_PARAM: &str = "PLACE_NEAR";

/// Parameter set to "1" on a flip-flop that is never reset but is built
/// from a cell with a reset pin, because its library has no flip-flop
/// without one: its reset net is the constant that keeps the reset off,
/// and `pdk_netlist::fit_to_library` gives the pin a tie cell of its own.
pub const FF_RESET_HELD_PARAM: &str = "RESET_HELD";

/// Parameter naming the clock edge a flip-flop loads on: absent for the
/// rising edge, [`FF_CLOCK_FALLING`] for the falling edge (an `on(clk.fall)`
/// register). Its clock pin is still wired to the clock itself.
pub const FF_CLOCK_EDGE_PARAM: &str = "CLK_EDGE";

/// [`FF_CLOCK_EDGE_PARAM`] value of a flip-flop that loads on the falling edge
pub const FF_CLOCK_FALLING: &str = "FALL";

/// Parameter naming a flip-flop's static timing exception (see
/// [`TimingException`]): absent for a flip-flop timed as usual.
pub const FF_TIMING_PARAM: &str = "TIMING";

/// How static timing treats a flip-flop, when not as usual: as the design
/// says of its register's paths (`#[cdc]`, `#[false_path]`,
/// `#[multicycle(N)]`, `#[max_delay(T)]`), or because its output is a
/// clock.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Serialize, Deserialize)]
pub enum TimingException {
    /// No path from it is timed: it changes only while every clock that
    /// reads it is stopped or held (`#[cdc(cdc_type = quasi_static)]`)
    UntimedFrom,
    /// No path into it is timed: the first register of a synchronizer, whose
    /// input changes with no relation to its clock (`#[cdc]`), or a register
    /// declared `#[false_path]`
    UntimedTo,
    /// The paths into it have this many clock periods (`#[multicycle(N)]`)
    Multicycle(u32),
    /// The paths into it have this long, in picoseconds, whatever the clock
    /// (`#[max_delay(T)]`)
    MaxDelay(u32),
    /// Its output is a clock, made by dividing its own clock by this much:
    /// a divider register that other registers are clocked from. Static
    /// timing needs the clock declared at its output, and it stays where
    /// it is like any register with an exception.
    DividesClock(u32),
}

impl TimingException {
    /// Its [`FF_TIMING_PARAM`] value
    pub fn param(self) -> String {
        match self {
            TimingException::UntimedFrom => "UNTIMED_FROM".to_string(),
            TimingException::UntimedTo => "UNTIMED_TO".to_string(),
            TimingException::Multicycle(cycles) => format!("MULTICYCLE_{cycles}"),
            TimingException::MaxDelay(picoseconds) => format!("MAX_DELAY_PS_{picoseconds}"),
            TimingException::DividesClock(ratio) => format!("CLOCK_DIVIDE_{ratio}"),
        }
    }

    /// The exception a [`FF_TIMING_PARAM`] value names
    pub fn from_param(value: &str) -> Option<Self> {
        match value {
            "UNTIMED_FROM" => Some(TimingException::UntimedFrom),
            "UNTIMED_TO" => Some(TimingException::UntimedTo),
            _ => {
                if let Some(cycles) = value.strip_prefix("MULTICYCLE_") {
                    cycles.parse().ok().map(TimingException::Multicycle)
                } else if let Some(ratio) = value.strip_prefix("CLOCK_DIVIDE_") {
                    ratio.parse().ok().map(TimingException::DividesClock)
                } else {
                    let picoseconds = value.strip_prefix("MAX_DELAY_PS_")?;
                    picoseconds.parse().ok().map(TimingException::MaxDelay)
                }
            }
        }
    }
}

/// The static timing exception on flip-flop `cell`, if it has one
pub fn ff_timing_exception(cell: &Cell) -> Option<TimingException> {
    cell.parameters
        .get(FF_TIMING_PARAM)
        .and_then(|v| TimingException::from_param(v))
}

/// Whether flip-flop `cell` loads on the falling edge of its clock
pub fn ff_clock_falling(cell: &Cell) -> bool {
    cell.parameters.get(FF_CLOCK_EDGE_PARAM).map(String::as_str) == Some(FF_CLOCK_FALLING)
}

/// `source_op` of the buffer cells that make up a matched delay of a
/// bundled-data async block (`LirOp::NclMatchedDelay`). Their delay is the
/// point of them, so no optimization may remove or merge them.
pub const MATCHED_DELAY_OP: &str = "NclMatchedDelay";

/// `source_op` of the gates of a self-timed async block's step control
/// (`LirOp::NclStepControl`). Merging them could make the step request
/// glitch, so no optimization may touch them.
pub const STEP_CONTROL_OP: &str = "NclStepControl";

/// `source_op` of the encoder of a measured net inside a bundled-data
/// block (see `ncl_measure`): one rail of the net, set once the block's
/// encode delay has risen and held until it falls. Each rail holds its
/// value through its own feedback, so no optimization may touch it.
pub const MEASURE_ENCODE_OP: &str = "NclMeasureEncode";

/// `source_op` of the completion detection of a block's measured nets (see
/// `ncl_measure`): an OR of each net's rails and the AND tree over them.
/// It is part of the block's timing, like a matched delay, so no
/// optimization may touch it.
pub const MEASURE_OP: &str = "NclMeasure";

/// `source_op` of the late-arrival detectors of a bundled-data block and
/// their governor (see `ncl_detect`): canary registers, the compare tree,
/// the error register and the step-time selector. No optimization may
/// touch them: they read nets only to watch them.
pub const DETECT_OP: &str = "NclDetect";

/// Inputs of the single-LUT step latch (`<block>.st_latch`, built where the
/// library has a 4-input LUT): `[req, done, ready, out]`, input `k` being
/// bit `k` of the LUT address. `out` is the latch's own output, fed back.
pub const STEP_LATCH_READY_PIN: usize = 2;

/// Truth table of the single-LUT step latch, `out = !done & ((req & ready) |
/// out)` over the inputs `[req, done, ready, out]`
pub const STEP_LATCH_INIT: u64 = 0x3320;

/// `source_op` of the cells of a level-sensitive latch (`LirOp::Latch`).
/// A latch built from a LUT or gates holds its value through its own
/// feedback, so no optimization may merge, split or remove them.
pub const LATCH_OP: &str = "Latch";

/// Inputs of a single-LUT latch bit (`<latch>.lat<i>`): `[d, en, q]`, input
/// `k` being bit `k` of the LUT address, `q` its own output fed back. The
/// fourth input, when connected, is the latch's reset (see
/// [`LATCH_RST_LUT_INIT`]).
pub const LATCH_D_PIN: usize = 0;
/// See [`LATCH_D_PIN`]
pub const LATCH_EN_PIN: usize = 1;
/// See [`LATCH_D_PIN`]
pub const LATCH_Q_PIN: usize = 2;
/// See [`LATCH_D_PIN`]
pub const LATCH_RST_PIN: usize = 3;

/// Truth table of a single-LUT latch bit, `q = en ? d : q` over the inputs
/// `[d, en, q, -]`
pub const LATCH_LUT_INIT: u64 = latch_lut_init();

/// Truth table of a single-LUT latch bit with a reset, `q = rst ? 0 : (en ?
/// d : q)` over the inputs `[d, en, q, rst]`: 0 while `rst` is high,
/// whatever the loop held before, then a plain latch
pub const LATCH_RST_LUT_INIT: u64 = latch_rst_lut_init();

const fn latch_lut_init() -> u64 {
    let mut init = 0u64;
    let mut a = 0;
    while a < 16 {
        let d = (a >> LATCH_D_PIN) & 1;
        let en = (a >> LATCH_EN_PIN) & 1;
        let q = (a >> LATCH_Q_PIN) & 1;
        if (en == 1 && d == 1) || (en == 0 && q == 1) {
            init |= 1 << a;
        }
        a += 1;
    }
    init
}

const fn latch_rst_lut_init() -> u64 {
    let mut init = 0u64;
    let mut a = 0;
    while a < 16 {
        if (a >> LATCH_RST_PIN) & 1 == 0 {
            init |= ((LATCH_LUT_INIT >> a) & 1) << a;
        }
        a += 1;
    }
    init
}

/// Truth table of the single-LUT state of a two-way mutual exclusion
/// (`<block>.arb_mutex<n>`, built where the library has a 4-input LUT), over
/// the inputs `[r0, r1, w, w]`: `w` is the latch's own output, fed back to
/// both upper inputs. `w` turns to the side that requests alone (0 for `r0`,
/// 1 for `r1`) and holds while both or neither request; the grants are
/// `r0 & !w` and `r1 & w`.
pub const ARBITER_MUTEX_INIT: u64 = 0xd4d4;

/// `source_op` of the gates of an arbiter of a self-timed async block
/// (`LirOp::NclArbiter`): mutual-exclusion elements, cross-coupled gates
/// that optimization must not touch.
pub const ARBITER_OP: &str = "NclArbiter";

/// `source_op` of the AND gates through which a self-timed block reads what
/// its arbiter took (`LirOp::NclTake`): merging them into other logic could
/// let a stream's changing value glitch it while the grant is low.
pub const TAKE_OP: &str = "NclTake";

/// `source_op` of the buffers that carry the grants of an exclusive merge
/// of a self-timed block (`LirOp::NclExclusive`), one per arm, each cell's
/// path ending in `.excl<arm>`: kept, so the grants stay visible to the
/// timed simulation, which reports any moment two of one merge are high.
pub const EXCLUSIVE_OP: &str = "NclExclusive";

/// Prefix of a blackbox cell's `source_op`, before the vendor cell's name
pub const BLACKBOX_SOURCE_OP_PREFIX: &str = "blackbox:";

/// The path of the blackbox cell for vendor cell `cell_name` in the netlist
/// synthesis makes of module `module_name` (one cell); the instance's path
/// goes in front when the netlist is flattened into its parent's
/// ([`Cell::blackbox_instance_path`] undoes both).
pub fn blackbox_cell_path(module_name: &str, cell_name: &str) -> String {
    format!("{module_name}.{cell_name}")
}

/// Parameter naming a blackbox cell's input pins, comma-separated in
/// `inputs` order (a bus bit as `NAME[i]`).
pub const BLACKBOX_INPUTS_PARAM: &str = "BLACKBOX_INPUTS";

/// Pad cell parameter: the level of the internal input reference the pad
/// compares against (a port's `vref` or `vref_code` setting, written by
/// `VrefSetting::to_param`), for the backend to set up on the pad's bank.
pub const VREF_LEVEL_PARAM: &str = "VREF_LEVEL";

/// Pad cell parameter: the on-die termination of the pad's input, in ohms
/// (a port's `odt` setting).
pub const ODT_OHMS_PARAM: &str = "ODT_OHMS";

/// Parameter naming a blackbox cell's output pins, as
/// [`BLACKBOX_INPUTS_PARAM`] does its inputs.
pub const BLACKBOX_OUTPUTS_PARAM: &str = "BLACKBOX_OUTPUTS";

/// Parameter holding a block RAM cell's address width in bits.
pub const RAM_ADDR_BITS_PARAM: &str = "RAM_ADDR_BITS";
/// Parameter holding a block RAM cell's data width in bits.
pub const RAM_DATA_BITS_PARAM: &str = "RAM_DATA_BITS";
/// Parameter set to "1" on a RAM cell the design never writes (a ROM): its
/// write port's inputs are all tied off, so a backend may run the block as a
/// single-port RAM.
pub const RAM_READ_ONLY_PARAM: &str = "RAM_READ_ONLY";
/// Parameter holding the index of the first input a place-and-route backend
/// added after a hard block's own inputs (pins its device needs driven low),
/// so the cell's own port layout stays as synthesis made it.
pub const EXTRA_INPUTS_PARAM: &str = "EXTRA_INPUTS_FROM";

/// Parameter holding a hard multiplier's A operand width in bits.
pub const DSP_A_BITS_PARAM: &str = "DSP_A_WIDTH";
/// Parameter holding a hard multiplier's B operand width in bits.
pub const DSP_B_BITS_PARAM: &str = "DSP_B_WIDTH";
/// Parameter holding a hard multiplier's product width in bits.
pub const DSP_P_BITS_PARAM: &str = "DSP_P_WIDTH";
/// Bits of the third operand bus every hard multiplier cell carries.
pub const DSP_C_BITS: usize = 18;

/// Where each function of a hard multiplier cell sits in its input list.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct DspPorts {
    /// A operand, least significant bit first
    pub a: std::ops::Range<usize>,
    /// B operand, least significant bit first
    pub b: std::ops::Range<usize>,
    /// A operand sign control
    pub signed_a: usize,
    /// B operand sign control
    pub signed_b: usize,
    /// Width of the product, which comes first in the outputs
    pub product_width: usize,
}

/// Where each function of a block RAM cell sits in its input list.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct RamPorts {
    /// Read address, least significant bit first
    pub read_addr: std::ops::Range<usize>,
    /// Read clock
    pub read_clk: usize,
    /// Read clock enable
    pub read_clk_en: usize,
    /// Read enable
    pub read_en: usize,
    /// Write data, least significant bit first
    pub write_data: std::ops::Range<usize>,
    /// Write address, least significant bit first
    pub write_addr: std::ops::Range<usize>,
    /// Write clock
    pub write_clk: usize,
    /// Write clock enable
    pub write_clk_en: usize,
    /// Write enable
    pub write_en: usize,
    /// Per-bit write mask, empty if the cell has none
    pub write_mask: std::ops::Range<usize>,
}

impl RamPorts {
    /// Data width of the block.
    pub fn data_width(&self) -> usize {
        self.write_data.len()
    }
}

impl Cell {
    /// Whether optimization must leave this cell as it is (the buffers of a
    /// matched delay: removing or merging them would shorten the delay; the
    /// gates of a step control: merging them could make it glitch)
    pub fn is_kept(&self) -> bool {
        matches!(
            self.source_op.as_deref(),
            Some(MATCHED_DELAY_OP)
                | Some(STEP_CONTROL_OP)
                | Some(ARBITER_OP)
                | Some(TAKE_OP)
                | Some(EXCLUSIVE_OP)
                | Some(LATCH_OP)
                | Some(MEASURE_ENCODE_OP)
                | Some(MEASURE_OP)
                | Some(DETECT_OP)
        )
    }

    /// Number of variables of this cell's truth table, if it is a LUT whose
    /// table can be rewritten (at most 6 inputs). LUT4-sized cells with fewer
    /// inputs keep a 4-variable table, with the unused inputs as don't-cares.
    pub fn lut_variables(&self) -> Option<usize> {
        (self.lut_init.is_some() && self.inputs.len() <= 6).then(|| self.inputs.len().max(4))
    }

    /// The input layout of a hard multiplier cell, or `None` for any other cell.
    pub fn dsp_ports(&self) -> Option<DspPorts> {
        let bits = |name: &str| self.parameters.get(name)?.parse::<usize>().ok();
        let a_width = bits(DSP_A_BITS_PARAM)?;
        let b_width = bits(DSP_B_BITS_PARAM)?;
        let a = 0..a_width;
        let b = a.end..a.end + b_width;
        let signed_a = b.end + DSP_C_BITS;
        Some(DspPorts {
            a,
            b,
            signed_a,
            signed_b: signed_a + 1,
            product_width: bits(DSP_P_BITS_PARAM)?,
        })
    }

    /// Whether this is a vendor block with no model here: a blackbox cell
    /// (a vendor primitive or IP block the netlist instantiates as it is)
    /// that no function, truth table or hard-block port map describes.
    pub fn is_blackbox(&self) -> bool {
        (self.cell_type.starts_with("BLACKBOX_")
            || self.parameters.contains_key(BLACKBOX_OUTPUTS_PARAM))
            && self.function.is_none()
            && self.lut_init.is_none()
            && self.dsp_ports().is_none()
    }

    /// The path of the instance a blackbox cell stands for: its path less
    /// the `<module>.<cell>` that [`blackbox_cell_path`] gave it inside the
    /// module's own netlist (`top.lane0.dqs_odl` for the cell
    /// `top.lane0.dqs_odl.OUTDELAYA.OUTDELAYA`). A blackbox cell made
    /// otherwise keeps its whole path.
    pub fn blackbox_instance_path(&self) -> &str {
        let Some(name) = self
            .source_op
            .as_deref()
            .and_then(|op| op.strip_prefix(BLACKBOX_SOURCE_OP_PREFIX))
        else {
            return &self.path;
        };
        self.path
            .strip_suffix(name)
            .and_then(|p| p.strip_suffix('.'))
            .and_then(|p| p.rsplit_once('.'))
            .map_or(&self.path, |(instance, _module)| instance)
    }

    /// The name of a blackbox cell's `index`-th input or output pin
    /// ([`BLACKBOX_INPUTS_PARAM`]).
    pub fn blackbox_pin(&self, output: bool, index: usize) -> Option<&str> {
        let param = if output {
            BLACKBOX_OUTPUTS_PARAM
        } else {
            BLACKBOX_INPUTS_PARAM
        };
        self.parameters
            .get(param)?
            .split(',')
            .filter(|name| !name.is_empty())
            .nth(index)
    }

    /// A memory cell's initial contents, one word per address from address 0
    /// ([`MEMORY_INIT_PARAM`]); `None` if it has none, or they don't parse.
    pub fn memory_init(&self) -> Option<Vec<u64>> {
        self.parameters
            .get(MEMORY_INIT_PARAM)?
            .split_whitespace()
            .map(|word| u64::from_str_radix(word, 16).ok())
            .collect()
    }

    /// Set a memory cell's initial contents ([`Self::memory_init`]).
    pub fn set_memory_init(&mut self, words: &[u64]) {
        let text: Vec<String> = words.iter().map(|w| format!("{w:x}")).collect();
        self.parameters
            .insert(MEMORY_INIT_PARAM.to_string(), text.join(" "));
    }

    /// The input layout of a block RAM cell, or `None` for any other cell.
    pub fn ram_ports(&self) -> Option<RamPorts> {
        let bits = |name: &str| self.parameters.get(name)?.parse::<usize>().ok();
        let addr = bits(RAM_ADDR_BITS_PARAM)?;
        let data = bits(RAM_DATA_BITS_PARAM)?;
        let read_clk = addr;
        let write_data = read_clk + 3..read_clk + 3 + data;
        let write_addr = write_data.end..write_data.end + addr;
        let write_clk = write_addr.end;
        let write_en = write_clk + 2;
        Some(RamPorts {
            read_addr: 0..addr,
            read_clk,
            read_clk_en: read_clk + 1,
            read_en: read_clk + 2,
            write_data,
            write_addr,
            write_clk,
            write_clk_en: write_clk + 1,
            write_en,
            write_mask: write_en + 1..self.own_input_count(),
        })
    }

    /// Number of the cell's own inputs: all of them, unless a backend added
    /// inputs after them (see [`EXTRA_INPUTS_PARAM`]).
    pub fn own_input_count(&self) -> usize {
        self.parameters
            .get(EXTRA_INPUTS_PARAM)
            .and_then(|v| v.parse::<usize>().ok())
            .map_or(self.inputs.len(), |first| first.min(self.inputs.len()))
    }

    /// Create a new combinational cell
    pub fn new_comb(
        id: CellId,
        cell_type: String,
        library: String,
        fit: f64,
        path: String,
        inputs: Vec<GateNetId>,
        outputs: Vec<GateNetId>,
    ) -> Self {
        Self {
            id,
            cell_type,
            library,
            function: None,
            fit,
            failure_modes: Vec::new(),
            inputs,
            outputs,
            path,
            clock: None,
            reset: None,
            source_op: None,
            safety_classification: CellSafetyClassification::default(),
            lut_init: None,
            parameters: IndexMap::new(),
        }
    }

    /// Create a new combinational LUT cell with initialization value
    #[allow(clippy::too_many_arguments)]
    pub fn new_lut(
        id: CellId,
        cell_type: String,
        library: String,
        fit: f64,
        path: String,
        inputs: Vec<GateNetId>,
        outputs: Vec<GateNetId>,
        init: u64,
    ) -> Self {
        Self {
            id,
            cell_type,
            library,
            function: None,
            fit,
            failure_modes: Vec::new(),
            inputs,
            outputs,
            path,
            clock: None,
            reset: None,
            source_op: None,
            safety_classification: CellSafetyClassification::default(),
            lut_init: Some(init),
            parameters: IndexMap::new(),
        }
    }

    /// Create a new sequential cell
    #[allow(clippy::too_many_arguments)]
    pub fn new_seq(
        id: CellId,
        cell_type: String,
        library: String,
        fit: f64,
        path: String,
        inputs: Vec<GateNetId>,
        outputs: Vec<GateNetId>,
        clock: GateNetId,
        reset: Option<GateNetId>,
    ) -> Self {
        Self {
            id,
            cell_type,
            library,
            function: None,
            fit,
            failure_modes: Vec::new(),
            inputs,
            outputs,
            path,
            clock: Some(clock),
            reset,
            source_op: None,
            safety_classification: CellSafetyClassification::default(),
            lut_init: None,
            parameters: IndexMap::new(),
        }
    }

    /// Create a new sequential cell with enable input (e.g., SDFFE)
    ///
    /// The inputs are ordered as [data, enable] to match standard cell conventions.
    #[allow(clippy::too_many_arguments)]
    pub fn new_seq_with_enable(
        id: CellId,
        cell_type: String,
        library: String,
        fit: f64,
        path: String,
        data: GateNetId,
        enable: GateNetId,
        output: GateNetId,
        clock: GateNetId,
        reset: Option<GateNetId>,
    ) -> Self {
        Self {
            id,
            cell_type,
            library,
            function: None,
            fit,
            failure_modes: Vec::new(),
            inputs: vec![data, enable], // [D, E] ordering
            outputs: vec![output],
            path,
            clock: Some(clock),
            reset,
            source_op: None,
            safety_classification: CellSafetyClassification::default(),
            lut_init: None,
            parameters: IndexMap::new(),
        }
    }

    /// Set the safety classification for this cell
    pub fn with_safety_classification(mut self, classification: CellSafetyClassification) -> Self {
        self.safety_classification = classification;
        self
    }

    /// Set the cell function (from library)
    pub fn with_function(mut self, function: CellFunction) -> Self {
        self.function = Some(function);
        self
    }

    /// Check if this cell is part of a safety mechanism
    pub fn is_safety_mechanism(&self) -> bool {
        self.safety_classification.is_safety_mechanism()
    }

    /// Check if this is a sequential cell
    pub fn is_sequential(&self) -> bool {
        self.clock.is_some()
    }
}

/// Failure mode for a cell
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct CellFailureMode {
    /// Name of the failure mode (e.g., "stuck_at_0", "stuck_at_1", "transient")
    pub name: String,
    /// FIT contribution for this failure mode
    pub fit: f64,
    /// Fault type for simulation
    pub fault_type: FaultType,
}

/// Types of faults for simulation
///
/// These fault types align with ISO 26262 failure mode categories for FMEDA analysis.
/// Each fault type has different implications for safety:
/// - Permanent faults (StuckAt, Open, Bridge) require hardware safety mechanisms
/// - Transient faults (Transient, Delay) may be masked by temporal redundancy
#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize)]
pub enum FaultType {
    /// Output stuck at 0 (permanent)
    StuckAt0,
    /// Output stuck at 1 (permanent)
    StuckAt1,
    /// Single-cycle transient glitch (soft error)
    Transient,
    /// Timing violation (setup/hold failure)
    Timing,
    /// Bridge fault (short between nets, permanent)
    Bridge,
    /// Open circuit fault (high impedance, permanent)
    Open,
    /// Delay fault (signal arrives late but correct value)
    Delay,
    /// Data retention failure (sequential cells)
    DataRetention,
    /// Clock path failure (sequential cells)
    ClockPath,
    /// Reset path failure (sequential cells with reset)
    ResetPath,
}

// ============================================================================
// Safety Classification
// ============================================================================

/// Classification of a cell's role in the safety architecture
///
/// Used for ISO 26262 FMEDA to distinguish between:
/// - Functional logic cells (contribute to λSPF or λRF)
/// - Safety mechanism cells (contribute to λSM)
///
/// Safety mechanism failures must be tracked separately because:
/// 1. SM hardware can fail (voter gate stuck, watchdog FF fails)
/// 2. SM failure eliminates protection for covered functional logic
/// 3. SM failure combined with functional fault = hazard (dependent failure)
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize, Default)]
pub enum CellSafetyClassification {
    /// Functional logic cell (not part of any safety mechanism)
    /// Failures contribute to λSPF (if unprotected) or λRF (if protected)
    #[default]
    Functional,

    /// Safety mechanism cell
    /// Failures contribute to λSM in PMHF calculation
    SafetyMechanism {
        /// Safety goal this mechanism implements (e.g., "BrakingSafety")
        goal_name: String,
        /// Mechanism name within the goal (e.g., "TmrVoting")
        mechanism_name: String,
    },

    /// Safety mechanism protecting another safety mechanism
    /// Used for hierarchical SM structures (e.g., watchdog monitoring a TMR voter)
    SafetyMechanismOfSm {
        /// The SM being protected
        protected_sm_name: String,
        /// Safety goal of the protecting mechanism
        goal_name: String,
        /// Mechanism name of the protector
        mechanism_name: String,
    },
}

impl CellSafetyClassification {
    /// Check if this cell is part of a safety mechanism
    pub fn is_safety_mechanism(&self) -> bool {
        !matches!(self, CellSafetyClassification::Functional)
    }

    /// Get the mechanism name if this is an SM cell
    pub fn mechanism_name(&self) -> Option<&str> {
        match self {
            CellSafetyClassification::SafetyMechanism { mechanism_name, .. } => {
                Some(mechanism_name)
            }
            CellSafetyClassification::SafetyMechanismOfSm { mechanism_name, .. } => {
                Some(mechanism_name)
            }
            CellSafetyClassification::Functional => None,
        }
    }

    /// Get the goal name if this is an SM cell
    pub fn goal_name(&self) -> Option<&str> {
        match self {
            CellSafetyClassification::SafetyMechanism { goal_name, .. } => Some(goal_name),
            CellSafetyClassification::SafetyMechanismOfSm { goal_name, .. } => Some(goal_name),
            CellSafetyClassification::Functional => None,
        }
    }

    /// Create CellSafetyClassification from LirSafetyInfo
    /// Used during technology mapping to propagate safety annotations from LIR to gate-level cells
    pub fn from_lir_safety_info(info: &LirSafetyInfo) -> Self {
        // If this is a safety mechanism of another SM
        if info.is_sm_of_sm {
            if let (Some(goal), Some(mechanism), Some(protected)) = (
                info.goal_name.as_ref(),
                info.mechanism_name.as_ref(),
                info.protected_sm_name.as_ref(),
            ) {
                return CellSafetyClassification::SafetyMechanismOfSm {
                    protected_sm_name: protected.clone(),
                    goal_name: goal.clone(),
                    mechanism_name: mechanism.clone(),
                };
            }
        }

        // If this has a mechanism name, it's a safety mechanism
        // Note: goal_name may be None for standalone safety mechanisms not yet associated with a goal
        if let Some(mechanism) = info.mechanism_name.as_ref() {
            return CellSafetyClassification::SafetyMechanism {
                // Use goal_name if provided, otherwise use a placeholder for standalone SMs
                goal_name: info
                    .goal_name
                    .clone()
                    .unwrap_or_else(|| "unassigned".to_string()),
                mechanism_name: mechanism.clone(),
            };
        }

        // If this has a goal_name but no mechanism, it's still a safety mechanism
        // (e.g., signals marked with #[implements(GoalName)])
        if let Some(goal) = info.goal_name.as_ref() {
            return CellSafetyClassification::SafetyMechanism {
                goal_name: goal.clone(),
                mechanism_name: "unspecified".to_string(),
            };
        }

        // Default to Functional if no safety information
        CellSafetyClassification::Functional
    }
}

// ============================================================================
// Net Types
// ============================================================================

/// A net (wire) in the gate netlist
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct GateNet {
    /// Unique identifier
    pub id: GateNetId,
    /// Net name
    pub name: String,
    /// Driver cell (None for primary inputs)
    pub driver: Option<CellId>,
    /// Driver output pin index
    pub driver_pin: Option<usize>,
    /// Fan-out cells (list of (cell_id, input_pin_index))
    pub fanout: Vec<(CellId, usize)>,
    /// Is this a primary input?
    pub is_input: bool,
    /// Is this a primary output?
    pub is_output: bool,
    /// Is this a clock net?
    pub is_clock: bool,
    /// Is this a reset net?
    pub is_reset: bool,
    /// Is this a detection signal (for safety analysis)?
    /// Set via #[detection_signal] attribute on port
    pub is_detection: bool,
    /// Detection signal configuration (temporal mode for safety analysis)
    /// Includes mode (continuous/boot/periodic) and optional interval
    /// Note: Not using skip_serializing_if because bincode uses positional encoding
    pub detection_config: Option<DetectionConfig>,
    /// If this net is an alias for another net (e.g., after buffer removal),
    /// this points to the canonical net that holds the actual value.
    /// Used by NCL simulation to resolve net lookups.
    #[serde(default)]
    pub alias_of: Option<GateNetId>,
    /// NCL metadata — identifies this net's role in dual-rail encoding.
    /// Set during synthesis from LIR signal metadata. Used by the hierarchical
    /// stitcher to detect NCL boundary crossings without relying on name suffixes.
    #[serde(default)]
    pub ncl_info: Option<GateNetNclInfo>,
}

/// NCL metadata on a gate-level net.
///
/// Replaces fragile name-suffix conventions (`_t`, `_f`, `__phys_`) with
/// structured metadata for identifying NCL dual-rail signals.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct GateNetNclInfo {
    /// What kind of NCL signal this is.
    pub kind: GateNetNclKind,
    /// The original (pre-NCL expansion) port name this derives from.
    /// For hierarchical stitching, this is the key identifier that links
    /// dual-rail child nets to single-rail parent nets.
    pub origin_port: String,
    /// Bit index within the original port (0 for single-bit signals).
    pub bit_index: usize,
}

/// Result of metadata-based NCL net lookup.
/// Each entry is (bit_index, net_id, net_name).
#[derive(Debug, Clone, Default)]
pub struct NclNetsByMetadata {
    pub true_rails: Vec<(usize, GateNetId, String)>,
    pub false_rails: Vec<(usize, GateNetId, String)>,
    pub decoded: Vec<(usize, GateNetId, String)>,
    pub single_rail: Vec<(usize, GateNetId, String)>,
}

impl NclNetsByMetadata {
    pub fn has_dual_rail(&self) -> bool {
        !self.true_rails.is_empty() || !self.false_rails.is_empty()
    }
    pub fn is_empty(&self) -> bool {
        self.true_rails.is_empty()
            && self.false_rails.is_empty()
            && self.decoded.is_empty()
            && self.single_rail.is_empty()
    }
}

/// Classification of an NCL net's role.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize)]
pub enum GateNetNclKind {
    /// True rail (data=1 → rail=1).
    TrueRail,
    /// False rail (data=0 → rail=1, i.e., complement of true rail).
    FalseRail,
    /// Decoded single-rail (output of NclDecode, drives internal logic).
    Decoded,
    /// Single-rail source (internal logic output, feeds into NclEncode).
    SingleRailSource,
    /// Physical node output (replaces `__phys_` prefix convention).
    PhysicalNodeOutput,
}

impl GateNet {
    /// Create a new internal net
    pub fn new(id: GateNetId, name: String) -> Self {
        Self {
            id,
            name,
            driver: None,
            driver_pin: None,
            fanout: Vec::new(),
            is_input: false,
            is_output: false,
            is_clock: false,
            is_reset: false,
            is_detection: false,
            detection_config: None,
            alias_of: None,
            ncl_info: None,
        }
    }

    /// Create a new primary input net
    pub fn new_input(id: GateNetId, name: String) -> Self {
        Self {
            id,
            name,
            driver: None,
            driver_pin: None,
            fanout: Vec::new(),
            is_input: true,
            is_output: false,
            is_clock: false,
            is_reset: false,
            is_detection: false,
            detection_config: None,
            alias_of: None,
            ncl_info: None,
        }
    }

    /// Create a new primary output net
    pub fn new_output(id: GateNetId, name: String) -> Self {
        Self {
            id,
            name,
            driver: None,
            driver_pin: None,
            fanout: Vec::new(),
            is_input: false,
            is_output: true,
            is_clock: false,
            is_reset: false,
            is_detection: false,
            detection_config: None,
            alias_of: None,
            ncl_info: None,
        }
    }

    /// Create a new detection signal output net
    pub fn new_detection_output(id: GateNetId, name: String) -> Self {
        Self {
            id,
            name,
            driver: None,
            driver_pin: None,
            fanout: Vec::new(),
            is_input: false,
            is_output: true,
            is_clock: false,
            is_reset: false,
            is_detection: true,
            detection_config: Some(DetectionConfig::default()), // Default to continuous mode
            alias_of: None,
            ncl_info: None,
        }
    }

    /// Create a new detection signal output net with specific config
    pub fn new_detection_output_with_config(
        id: GateNetId,
        name: String,
        config: DetectionConfig,
    ) -> Self {
        Self {
            id,
            name,
            driver: None,
            driver_pin: None,
            fanout: Vec::new(),
            is_input: false,
            is_output: true,
            is_clock: false,
            is_reset: false,
            is_detection: true,
            detection_config: Some(config),
            alias_of: None,
            ncl_info: None,
        }
    }
}

// ============================================================================
// Gate Netlist
// ============================================================================

/// Gate-level netlist with library cells
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct GateNetlist {
    /// Design name
    pub name: String,
    /// Technology library used
    pub library_name: String,
    /// All cells
    pub cells: Vec<Cell>,
    /// All nets
    pub nets: Vec<GateNet>,
    /// Primary input net IDs
    pub inputs: Vec<GateNetId>,
    /// Primary output net IDs
    pub outputs: Vec<GateNetId>,
    /// Clock net IDs
    pub clocks: Vec<GateNetId>,
    /// Reset net IDs
    pub resets: Vec<GateNetId>,
    /// True if this is an NCL (Null Convention Logic) asynchronous circuit.
    /// Set by tech_mapper when dual-rail signals are detected.
    #[serde(default)]
    pub is_ncl: bool,
    /// NCL routing constraints (flows forward into PnR).
    /// Attached by `generate_ncl_constraints` / timing closure; consumed by placer/router.
    #[serde(skip, default)]
    pub ncl_constraints: Option<crate::ncl_constraints::NclRoutingConstraints>,
    /// Per-net wire delays from PnR (flows back from router for iterative timing closure).
    /// Map: net_id → delay in picoseconds. Populated by PnR, consumed by `post_pnr_iteration`.
    #[serde(skip, default)]
    pub ncl_wire_delays: Option<IndexMap<GateNetId, f64>>,
    /// Net name to ID mapping (skipped during serialization - rebuilt from nets)
    #[serde(skip, default)]
    net_map: IndexMap<String, GateNetId>,
    /// Statistics (skipped during serialization - rebuilt from cells/nets)
    #[serde(skip, default)]
    pub stats: GateNetlistStats,
    // ===== Prefix Index for Fast Net Lookups =====
    /// Index for bit-indexed nets: prefix -> [(bit_index, full_name), ...]
    /// E.g., "signal" -> [(0, "signal[0]"), (1, "signal[1]"), ...]
    #[serde(skip, default)]
    bit_index: HashMap<String, Vec<(usize, String)>>,
    /// Instance paths whose registers retiming may move: the entities with
    /// `#[pipeline]`. Kept with the netlist so place and route can retime
    /// again with the device's delays.
    #[serde(default)]
    pub retime_regions: Vec<String>,
    /// For a settle-time measurement build only: every arbiter and
    /// step-decision wait is sized to this length, in picoseconds, instead
    /// of from the device family's settle time (see
    /// `ncl_bundle::ArbiterTiming::sized_for_wait`). Kept with the netlist
    /// so place and route sizes the same way. (Always written: compiled IP
    /// stores netlists in a format that cannot skip fields.)
    #[serde(default)]
    pub settle_wait_ps: Option<i64>,
    /// The source's floorplan regions and what each holds
    /// (`constraint physical { floorplan { ... } }`). Kept with the netlist
    /// so a later place and route of it places the same. (Always written,
    /// as above.)
    #[serde(default)]
    pub floorplan: Vec<crate::floorplan::FloorplanRegion>,
}

impl GateNetlist {
    /// Create a new empty gate netlist
    pub fn new(name: String, library_name: String) -> Self {
        Self {
            name,
            library_name,
            cells: Vec::new(),
            nets: Vec::new(),
            inputs: Vec::new(),
            outputs: Vec::new(),
            clocks: Vec::new(),
            resets: Vec::new(),
            is_ncl: false,
            settle_wait_ps: None,
            floorplan: Vec::new(),
            ncl_constraints: None,
            ncl_wire_delays: None,
            net_map: IndexMap::new(),
            stats: GateNetlistStats::default(),
            bit_index: HashMap::new(),
            retime_regions: Vec::new(),
        }
    }

    /// Rebuild the net_map and stats after deserialization.
    /// Must be called after deserializing a GateNetlist since these fields
    /// are skipped during serialization for deterministic checksums.
    pub fn rebuild_cache(&mut self) {
        // Rebuild net_map from nets
        self.net_map.clear();
        self.bit_index.clear();

        for net in &self.nets {
            self.net_map.insert(net.name.clone(), net.id);
            Self::index_bit_from_name(&net.name, &mut self.bit_index);
        }

        // Sort bit index entries for consistent ordering
        for entries in self.bit_index.values_mut() {
            entries.sort_by_key(|(idx, _)| *idx);
        }

        // Rebuild stats
        self.stats = GateNetlistStats::from_netlist(self);
    }

    /// Parse a net name and add it to the bit index.
    /// NCL indexing is done later via rebuild_cache from metadata only.
    fn index_net_name(&mut self, name: &str) {
        Self::index_bit_from_name(name, &mut self.bit_index);
    }

    /// Index a net's bit position from its name (prefix[N] pattern).
    /// Only adds to bit_index, not NCL indexes.
    fn index_bit_from_name(name: &str, bit_index: &mut HashMap<String, Vec<(usize, String)>>) {
        if let Some(bracket_pos) = name.rfind('[') {
            if name.ends_with(']') {
                let prefix = &name[..bracket_pos];
                let idx_str = &name[bracket_pos + 1..name.len() - 1];
                if let Ok(idx) = idx_str.parse::<usize>() {
                    bit_index
                        .entry(prefix.to_string())
                        .or_default()
                        .push((idx, name.to_string()));
                }
            }
        }
    }

    /// Add a net and return its ID
    pub fn add_net(&mut self, mut net: GateNet) -> GateNetId {
        let id = GateNetId(self.nets.len() as u32);
        net.id = id;
        self.net_map.insert(net.name.clone(), id);
        // Index the net name for fast prefix lookups
        self.index_net_name(&net.name);
        self.nets.push(net);
        id
    }

    /// Add an input net
    pub fn add_input(&mut self, name: String) -> GateNetId {
        let id = self.add_net(GateNet::new_input(GateNetId(0), name));
        self.inputs.push(id);
        id
    }

    /// Add an output net
    pub fn add_output(&mut self, name: String) -> GateNetId {
        let id = self.add_net(GateNet::new_output(GateNetId(0), name));
        self.outputs.push(id);
        id
    }

    /// Add a clock net
    pub fn add_clock(&mut self, name: String) -> GateNetId {
        let mut net = GateNet::new_input(GateNetId(0), name);
        net.is_clock = true;
        let id = self.add_net(net);
        self.inputs.push(id);
        self.clocks.push(id);
        id
    }

    /// Add a reset net
    pub fn add_reset(&mut self, name: String) -> GateNetId {
        let mut net = GateNet::new_input(GateNetId(0), name);
        net.is_reset = true;
        let id = self.add_net(net);
        self.inputs.push(id);
        self.resets.push(id);
        id
    }

    /// Add a cell and return its ID
    pub fn add_cell(&mut self, mut cell: Cell) -> CellId {
        debug_assert!(
            self.cells
                .last()
                .is_none_or(|last| last.id.0 as usize + 1 == self.cells.len()),
            "cell ids out of step with their indices: a pass removed cells \
             without calling rebuild_net_connectivity"
        );
        let id = CellId(self.cells.len() as u32);
        cell.id = id;

        // Update net connectivity
        for (pin, &net_id) in cell.outputs.iter().enumerate() {
            if let Some(net) = self.nets.get_mut(net_id.0 as usize) {
                net.driver = Some(id);
                net.driver_pin = Some(pin);
            }
        }
        for (pin, &net_id) in cell.inputs.iter().enumerate() {
            if let Some(net) = self.nets.get_mut(net_id.0 as usize) {
                net.fanout.push((id, pin));
            }
        }

        self.cells.push(cell);
        id
    }

    /// Get a net by name
    pub fn get_net(&self, name: &str) -> Option<&GateNet> {
        self.net_map.get(name).map(|id| &self.nets[id.0 as usize])
    }

    /// Get a net ID by name
    pub fn get_net_id(&self, name: &str) -> Option<GateNetId> {
        self.net_map.get(name).copied()
    }

    /// Rename a net, updating both the net struct and the lookup map.
    pub fn rename_net(&mut self, net_id: GateNetId, new_name: String) {
        if let Some(net) = self.nets.get_mut(net_id.0 as usize) {
            // Remove old name from map (best-effort: only if it still points to this net)
            if self.net_map.get(&net.name) == Some(&net_id) {
                self.net_map.swap_remove(&net.name);
            }
            net.name = new_name.clone();
        }
        self.net_map.insert(new_name, net_id);
    }

    /// Rebuild driver and fanout information from cells
    /// Useful after net merging to ensure connectivity is accurate
    ///
    /// A cell's id is its index in `cells` ([`Self::get_cell`] and
    /// [`Self::add_cell`] rely on it). A pass that removes cells from `cells`
    /// directly calls this afterwards, which gives every cell the id of its
    /// index again before recording drivers and fanouts. Without that, the next
    /// `add_cell` reuses the id of a surviving cell, and a later pass that
    /// removes cells by id deletes both.
    pub fn rebuild_net_connectivity(&mut self) {
        for (index, cell) in self.cells.iter_mut().enumerate() {
            cell.id = CellId(index as u32);
        }

        // Clear all existing driver/fanout info
        for net in &mut self.nets {
            net.driver = None;
            net.driver_pin = None;
            net.fanout.clear();
        }

        // Rebuild from cells
        for cell in &self.cells {
            // Update drivers
            for (pin, &net_id) in cell.outputs.iter().enumerate() {
                if let Some(net) = self.nets.get_mut(net_id.0 as usize) {
                    net.driver = Some(cell.id);
                    net.driver_pin = Some(pin);
                }
            }
            // Update fanout
            for (pin, &net_id) in cell.inputs.iter().enumerate() {
                if let Some(net) = self.nets.get_mut(net_id.0 as usize) {
                    net.fanout.push((cell.id, pin));
                }
            }
        }
    }

    /// Get a mutable net by ID
    pub fn get_net_mut(&mut self, id: GateNetId) -> Option<&mut GateNet> {
        self.nets.get_mut(id.0 as usize)
    }

    /// Get a cell by ID
    pub fn get_cell(&self, id: CellId) -> Option<&Cell> {
        self.cells.get(id.0 as usize)
    }

    /// Nets that feed a cell input but have no driver and are not primary inputs.
    ///
    /// Such a net is a floating input in hardware: simulation gives it some
    /// fixed value while the device may read it as either level, so the two
    /// silently disagree. It always means a pass lost the net's driver.
    /// Connectivity is recomputed from the cells, so stale `driver`/`fanout`
    /// fields cannot hide one.
    /// Nets that more than one cell drives
    pub fn multiply_driven_nets(&self) -> Vec<GateNetId> {
        let mut drivers = vec![0u32; self.nets.len()];
        for cell in &self.cells {
            for net in &cell.outputs {
                if let Some(count) = drivers.get_mut(net.0 as usize) {
                    *count += 1;
                }
            }
        }
        drivers
            .iter()
            .enumerate()
            .filter(|(_, &count)| count > 1)
            .map(|(index, _)| GateNetId(index as u32))
            .collect()
    }

    pub fn undriven_nets_with_fanout(&self) -> Vec<GateNetId> {
        let mut driven = vec![false; self.nets.len()];
        let mut loaded = vec![false; self.nets.len()];
        for cell in &self.cells {
            for net in &cell.outputs {
                if let Some(flag) = driven.get_mut(net.0 as usize) {
                    *flag = true;
                }
            }
            for net in cell
                .inputs
                .iter()
                .chain(cell.clock.iter())
                .chain(cell.reset.iter())
            {
                if let Some(flag) = loaded.get_mut(net.0 as usize) {
                    *flag = true;
                }
            }
        }
        self.nets
            .iter()
            .enumerate()
            .filter(|(index, net)| loaded[*index] && !driven[*index] && !net.is_input)
            .map(|(index, _)| GateNetId(index as u32))
            .collect()
    }

    /// Remove dead cells whose outputs have no fanout and aren't primary outputs
    ///
    /// This is useful for cleaning up redundant cells that were created during
    /// technology mapping but whose outputs are never used.
    ///
    /// Note: Blackbox cells and sequential cells are never considered dead.
    pub fn remove_dead_cells(&mut self) -> usize {
        use std::collections::HashSet;

        // Identify output nets that must be preserved: primary outputs, and
        // clock and reset nets, whose loads are not in `fanout` (it lists
        // data input pins only)
        let output_nets: HashSet<GateNetId> = self
            .outputs
            .iter()
            .copied()
            .chain(
                self.cells
                    .iter()
                    .flat_map(|cell| cell.clock.iter().chain(cell.reset.iter()).copied()),
            )
            .collect();

        // Identify cells that are dead (all outputs have no fanout and aren't primary outputs)
        let dead_cells: HashSet<CellId> = self
            .cells
            .iter()
            .filter(|cell| {
                // A cell is dead if all its outputs have no fanout and aren't primary outputs
                // Sequential cells (latches/FFs) are never considered dead
                if cell.clock.is_some() {
                    return false;
                }

                // Blackbox cells (vendor IP) are never considered dead
                // They represent external IP that must be preserved
                if cell.cell_type.starts_with("BLACKBOX_")
                    || cell
                        .source_op
                        .as_ref()
                        .is_some_and(|op| op.starts_with("blackbox:"))
                {
                    return false;
                }

                // TIE cells (constant generators) must be preserved
                // They drive constant values to child module ports
                if cell.cell_type.starts_with("TIE") {
                    return false;
                }

                // I/O pad cells must be preserved — they represent physical pins
                if matches!(
                    cell.function,
                    Some(CellFunction::InputPad)
                        | Some(CellFunction::OutputPad)
                        | Some(CellFunction::BidirPad)
                        | Some(CellFunction::ClockPad)
                ) {
                    return false;
                }

                cell.outputs.iter().all(|&out_net| {
                    // Check if this output net is a primary output
                    if output_nets.contains(&out_net) {
                        return false;
                    }
                    // Check if this output net has any fanout
                    if let Some(net) = self.nets.get(out_net.0 as usize) {
                        net.fanout.is_empty()
                    } else {
                        true // Net doesn't exist, treat as dead
                    }
                })
            })
            .map(|cell| cell.id)
            .collect();

        if dead_cells.is_empty() {
            return 0;
        }

        let removed_count = dead_cells.len();

        // Remove dead cells by filtering
        self.cells.retain(|cell| !dead_cells.contains(&cell.id));

        // Re-assign cell IDs and update net references
        let mut old_to_new: IndexMap<CellId, CellId> = IndexMap::new();
        for (new_idx, cell) in self.cells.iter_mut().enumerate() {
            old_to_new.insert(cell.id, CellId(new_idx as u32));
            cell.id = CellId(new_idx as u32);
        }

        // Update net driver references
        for net in &mut self.nets {
            if let Some(old_driver) = net.driver {
                if let Some(&new_driver) = old_to_new.get(&old_driver) {
                    net.driver = Some(new_driver);
                } else {
                    // Driver was removed
                    net.driver = None;
                    net.driver_pin = None;
                }
            }
            // Update fanout references
            net.fanout
                .retain(|(cell_id, _)| old_to_new.contains_key(cell_id));
            for (cell_id, _) in &mut net.fanout {
                if let Some(&new_id) = old_to_new.get(cell_id) {
                    *cell_id = new_id;
                }
            }
        }

        removed_count
    }

    /// Ensure `is_output` flags on individual nets are consistent with `self.outputs`.
    ///
    /// Post-processing passes (buffer elimination, LUT merging, DCE) update
    /// `self.outputs` when rewiring nets but may forget to transfer the
    /// `is_output` flag.  This method clears stale flags and sets the correct
    /// ones, preventing orphan output nets that confuse gate-level simulation
    /// and equivalence checking.
    pub fn sync_output_flags(&mut self) {
        // Clear all is_output flags
        for net in &mut self.nets {
            net.is_output = false;
        }
        // Set is_output on nets that are actually in self.outputs
        for &out_id in &self.outputs {
            if let Some(net) = self.nets.get_mut(out_id.0 as usize) {
                net.is_output = true;
            }
        }
    }

    /// Update statistics
    pub fn update_stats(&mut self) {
        self.stats = GateNetlistStats::from_netlist(self);
    }

    /// Total cell count
    pub fn cell_count(&self) -> usize {
        self.cells.len()
    }

    /// Total net count
    pub fn net_count(&self) -> usize {
        self.nets.len()
    }

    /// Total FIT
    pub fn total_fit(&self) -> f64 {
        self.cells.iter().map(|c| c.fit).sum()
    }

    /// Generate structural Verilog from this gate netlist
    pub fn to_verilog(&self) -> String {
        let mut output = String::new();

        // Module header
        output.push_str(&format!(
            "// Generated by SKALP - Gate-level netlist\n// Library: {}\n\n",
            self.library_name
        ));

        // Collect port names
        let input_names: Vec<_> = self
            .inputs
            .iter()
            .map(|id| self.nets[id.0 as usize].name.clone())
            .collect();
        let output_names: Vec<_> = self
            .outputs
            .iter()
            .map(|id| self.nets[id.0 as usize].name.clone())
            .collect();

        // Module declaration
        output.push_str(&format!("module {} (\n", self.name));

        // Input ports
        for (i, name) in input_names.iter().enumerate() {
            let comma = if i < input_names.len() - 1 || !output_names.is_empty() {
                ","
            } else {
                ""
            };
            output.push_str(&format!("    input wire {}{}\n", name, comma));
        }

        // Output ports
        for (i, name) in output_names.iter().enumerate() {
            let comma = if i < output_names.len() - 1 { "," } else { "" };
            output.push_str(&format!("    output wire {}{}\n", name, comma));
        }

        output.push_str(");\n\n");

        // Internal wires
        output.push_str("    // Internal wires\n");
        for net in &self.nets {
            // Skip ports
            if net.is_input || net.is_output {
                continue;
            }
            output.push_str(&format!("    wire {};\n", net.name));
        }
        output.push('\n');

        // Cell instantiations
        output.push_str("    // Cell instances\n");
        for cell in &self.cells {
            // For blackbox cells, use the original IP name without BLACKBOX_ prefix
            let cell_type_display = if cell.cell_type.starts_with("BLACKBOX_") {
                // Strip the BLACKBOX_ prefix for cleaner output
                &cell.cell_type["BLACKBOX_".len()..]
            } else {
                &cell.cell_type
            };
            if cell.parameters.is_empty() {
                output.push_str(&format!("    {} U{} (\n", cell_type_display, cell.id.0));
            } else {
                // Vendor parameters (e.g. a CCU2's INIT0/INIT1/INJECT)
                let params: Vec<String> = cell
                    .parameters
                    .iter()
                    .map(|(k, v)| format!(".{}(\"{}\")", k, v))
                    .collect();
                output.push_str(&format!(
                    "    {} #({}) U{} (\n",
                    cell_type_display,
                    params.join(", "),
                    cell.id.0
                ));
            }

            // Collect all port connections
            let mut connections = Vec::new();

            // Lattice distributed RAM: vector ports, write clock WCK
            if cell.function == Some(CellFunction::DistRam16x4) {
                let bus = |ids: &[GateNetId]| -> String {
                    let names: Vec<&str> = ids
                        .iter()
                        .rev()
                        .map(|id| self.nets[id.0 as usize].name.as_str())
                        .collect();
                    format!("{{{}}}", names.join(", "))
                };
                let ins = &cell.inputs;
                if ins.len() == 13 {
                    connections.push(format!("        .DI({})", bus(&ins[0..4])));
                    connections.push(format!("        .WAD({})", bus(&ins[4..8])));
                    connections.push(format!(
                        "        .WRE({})",
                        self.nets[ins[8].0 as usize].name
                    ));
                    connections.push(format!("        .RAD({})", bus(&ins[9..13])));
                    if let Some(clk) = cell.clock {
                        connections
                            .push(format!("        .WCK({})", self.nets[clk.0 as usize].name));
                    }
                    connections.push(format!("        .DO({})", bus(&cell.outputs)));
                    for (i, conn) in connections.iter().enumerate() {
                        let comma = if i < connections.len() - 1 { "," } else { "" };
                        output.push_str(&format!("{}{}\n", conn, comma));
                    }
                    output.push_str("    );\n\n");
                    continue;
                }
            }

            // Add input connections
            for (i, input_id) in cell.inputs.iter().enumerate() {
                let net_name = &self.nets[input_id.0 as usize].name;
                // For blackbox cells, derive pin name from net name
                let pin_name = get_input_pin_name_with_net(&cell.cell_type, i, Some(net_name));
                connections.push(format!("        .{}({})", pin_name, net_name));
            }

            // Add output connections
            for (i, output_id) in cell.outputs.iter().enumerate() {
                let net_name = &self.nets[output_id.0 as usize].name;
                // For blackbox cells, derive pin name from net name
                let pin_name = get_output_pin_name_with_net(&cell.cell_type, i, Some(net_name));
                connections.push(format!("        .{}({})", pin_name, net_name));
            }

            // Add clock if sequential
            if let Some(clk_id) = cell.clock {
                let clk_name = &self.nets[clk_id.0 as usize].name;
                connections.push(format!("        .CLK({})", clk_name));
            }

            // Add reset if present
            if let Some(rst_id) = cell.reset {
                let rst_name = &self.nets[rst_id.0 as usize].name;
                connections.push(format!("        .RST({})", rst_name));
            }

            // Write connections
            for (i, conn) in connections.iter().enumerate() {
                let comma = if i < connections.len() - 1 { "," } else { "" };
                output.push_str(&format!("{}{}\n", conn, comma));
            }

            output.push_str("    );\n\n");
        }

        output.push_str("endmodule\n");

        // Generate NCL cell library definitions if NCL cells are used
        let ncl_lib = self.generate_ncl_library();
        if !ncl_lib.is_empty() {
            output.push_str("\n// ============================================\n");
            output.push_str("// NCL (Null Convention Logic) Cell Library\n");
            output.push_str("// ============================================\n\n");
            output.push_str(&ncl_lib);
        }

        output
    }

    /// Generate iCE40-specific structural Verilog with proper Lattice primitives
    ///
    /// This outputs Verilog that uses Lattice iCE40 primitive instantiation syntax,
    /// including:
    /// - SB_LUT4 with INIT parameters
    /// - SB_CARRY for carry chain cells
    /// - SB_DFF/SB_DFFE/etc. for flip-flops
    /// - SB_IO for I/O cells
    pub fn to_ice40_verilog(&self) -> String {
        let mut output = String::new();

        // Module header
        output.push_str(
            "// Generated by SKALP - iCE40 Gate-level netlist\n// Target: Lattice iCE40\n\n",
        );

        // Collect port names
        let input_names: Vec<_> = self
            .inputs
            .iter()
            .map(|id| self.nets[id.0 as usize].name.clone())
            .collect();
        let output_names: Vec<_> = self
            .outputs
            .iter()
            .map(|id| self.nets[id.0 as usize].name.clone())
            .collect();

        // Module declaration
        output.push_str(&format!("module {} (\n", self.name));

        // Input ports
        for (i, name) in input_names.iter().enumerate() {
            let comma = if i < input_names.len() - 1 || !output_names.is_empty() {
                ","
            } else {
                ""
            };
            output.push_str(&format!("    input wire {}{}\n", name, comma));
        }

        // Output ports
        for (i, name) in output_names.iter().enumerate() {
            let comma = if i < output_names.len() - 1 { "," } else { "" };
            output.push_str(&format!("    output wire {}{}\n", name, comma));
        }

        output.push_str(");\n\n");

        // Internal wires
        output.push_str("    // Internal wires\n");
        for net in &self.nets {
            // Skip ports
            if net.is_input || net.is_output {
                continue;
            }
            output.push_str(&format!("    wire {};\n", net.name));
        }
        output.push('\n');

        // Cell instantiations
        output.push_str("    // Cell instances\n");
        for cell in &self.cells {
            // Determine the actual Lattice primitive type
            let (prim_type, needs_init) = self.get_ice40_primitive_type(&cell.cell_type);

            output.push_str(&format!("    {} ", prim_type));

            // Add parameters for LUT4 cells
            if needs_init {
                // The cell's own truth table wins: passes that fold inverters
                // or merge LUTs rewrite it without renaming the cell.
                let init = cell
                    .lut_init
                    .map(|t| (t & 0xFFFF) as u16)
                    .or_else(|| self.compute_lut4_init(&cell.cell_type));
                if let Some(init) = init {
                    output.push_str(&format!("#(.LUT_INIT(16'h{:04X})) ", init));
                }
            }

            output.push_str(&format!("U{} (\n", cell.id.0));

            // Collect all port connections with iCE40-specific pin names
            let mut connections = Vec::new();

            // Handle different cell types
            if prim_type == "SB_LUT4" {
                // SB_LUT4 has inputs I0, I1, I2, I3 and output O
                for (i, input_id) in cell.inputs.iter().enumerate() {
                    let net_name = &self.nets[input_id.0 as usize].name;
                    let pin_name = format!("I{}", i);
                    connections.push(format!("        .{}({})", pin_name, net_name));
                }
                // Unused inputs should be tied to ground
                for i in cell.inputs.len()..4 {
                    connections.push(format!("        .I{}(1'b0)", i));
                }
                if let Some(&output_id) = cell.outputs.first() {
                    let net_name = &self.nets[output_id.0 as usize].name;
                    connections.push(format!("        .O({})", net_name));
                }
            } else if prim_type == "SB_CARRY" {
                // SB_CARRY has inputs I0, I1, CI and output CO
                if cell.inputs.len() >= 3 {
                    let i0_name = &self.nets[cell.inputs[0].0 as usize].name;
                    let i1_name = &self.nets[cell.inputs[1].0 as usize].name;
                    let ci_name = &self.nets[cell.inputs[2].0 as usize].name;
                    connections.push(format!("        .I0({})", i0_name));
                    connections.push(format!("        .I1({})", i1_name));
                    connections.push(format!("        .CI({})", ci_name));
                }
                if let Some(&output_id) = cell.outputs.first() {
                    let net_name = &self.nets[output_id.0 as usize].name;
                    connections.push(format!("        .CO({})", net_name));
                }
            } else if prim_type.starts_with("SB_DFF") {
                // SB_DFF variants have D, Q, and optionally C (clock), E (enable), R (reset)
                if let Some(&input_id) = cell.inputs.first() {
                    let net_name = &self.nets[input_id.0 as usize].name;
                    connections.push(format!("        .D({})", net_name));
                }
                if let Some(&output_id) = cell.outputs.first() {
                    let net_name = &self.nets[output_id.0 as usize].name;
                    connections.push(format!("        .Q({})", net_name));
                }
                if let Some(clk_id) = cell.clock {
                    let clk_name = &self.nets[clk_id.0 as usize].name;
                    connections.push(format!("        .C({})", clk_name));
                }
                // Add enable for DFFE variants
                if prim_type.contains("E") && cell.inputs.len() > 1 {
                    let en_name = &self.nets[cell.inputs[1].0 as usize].name;
                    connections.push(format!("        .E({})", en_name));
                }
                // Add reset for DFFR variants
                if let Some(rst_id) = cell
                    .reset
                    .filter(|_| prim_type.contains("R") || prim_type.contains("S"))
                {
                    let rst_name = &self.nets[rst_id.0 as usize].name;
                    connections.push(format!("        .R({})", rst_name));
                }
            } else {
                // Generic handling for other cells
                for (i, input_id) in cell.inputs.iter().enumerate() {
                    let net_name = &self.nets[input_id.0 as usize].name;
                    let pin_name = get_input_pin_name(&cell.cell_type, i);
                    connections.push(format!("        .{}({})", pin_name, net_name));
                }
                for (i, output_id) in cell.outputs.iter().enumerate() {
                    let net_name = &self.nets[output_id.0 as usize].name;
                    let pin_name = get_output_pin_name(&cell.cell_type, i);
                    connections.push(format!("        .{}({})", pin_name, net_name));
                }
                if let Some(clk_id) = cell.clock {
                    let clk_name = &self.nets[clk_id.0 as usize].name;
                    connections.push(format!("        .CLK({})", clk_name));
                }
                if let Some(rst_id) = cell.reset {
                    let rst_name = &self.nets[rst_id.0 as usize].name;
                    connections.push(format!("        .RST({})", rst_name));
                }
            }

            // Write connections
            for (i, conn) in connections.iter().enumerate() {
                let comma = if i < connections.len() - 1 { "," } else { "" };
                output.push_str(&format!("{}{}\n", conn, comma));
            }

            output.push_str("    );\n\n");
        }

        output.push_str("endmodule\n");

        output
    }

    /// Map a cell type to the corresponding iCE40 primitive
    ///
    /// Returns (primitive_type, needs_init_param)
    fn get_ice40_primitive_type(&self, cell_type: &str) -> (&'static str, bool) {
        // Check for Lattice SB_ prefix (already native)
        if cell_type.starts_with("SB_LUT4") {
            return ("SB_LUT4", true);
        }
        if cell_type == "SB_CARRY" {
            return ("SB_CARRY", false);
        }
        if cell_type.starts_with("SB_DFF") {
            // Return the exact DFF variant
            match cell_type {
                "SB_DFF" => return ("SB_DFF", false),
                "SB_DFFE" => return ("SB_DFFE", false),
                "SB_DFFR" => return ("SB_DFFR", false),
                "SB_DFFER" => return ("SB_DFFER", false),
                "SB_DFFSR" => return ("SB_DFFSR", false),
                "SB_DFFESR" => return ("SB_DFFESR", false),
                _ => return ("SB_DFF", false),
            }
        }
        if cell_type == "SB_IO" {
            return ("SB_IO", false);
        }
        if cell_type == "SB_GB" {
            return ("SB_GB", false);
        }

        // Map generic cell types to LUT4
        if cell_type.contains("INV")
            || cell_type.contains("BUF")
            || cell_type.contains("AND")
            || cell_type.contains("OR")
            || cell_type.contains("XOR")
            || cell_type.contains("NAND")
            || cell_type.contains("NOR")
            || cell_type.contains("MUX")
        {
            return ("SB_LUT4", true);
        }

        // Map generic DFF to SB_DFF
        if cell_type.contains("DFF") {
            if cell_type.contains("RE") || cell_type.contains("ER") {
                return ("SB_DFFER", false);
            }
            if cell_type.contains("E") {
                return ("SB_DFFE", false);
            }
            if cell_type.contains("R") || cell_type.contains("S") {
                return ("SB_DFFR", false);
            }
            return ("SB_DFF", false);
        }

        // Default to keeping the original type
        ("SB_LUT4", false)
    }

    /// Generate nextpnr-compatible JSON netlist for FPGA place-and-route
    ///
    /// This format is compatible with nextpnr-ice40, nextpnr-ecp5, and other
    /// nextpnr backends. The JSON format describes the netlist in terms of
    /// cells, nets, and ports.
    pub fn to_nextpnr_json(&self) -> String {
        use serde_json::{json, Map, Value};

        // Build net index mapping (net_id -> JSON index)
        // Net indices start from 2 (0 and 1 are reserved for constants)
        let mut net_indices: std::collections::HashMap<GateNetId, u32> =
            std::collections::HashMap::new();
        for (next_index, net) in (2u32..).zip(self.nets.iter()) {
            net_indices.insert(net.id, next_index);
        }

        // Build cells object
        let mut cells = Map::new();
        for cell in &self.cells {
            let cell_name = format!("{}_{}", cell.cell_type, cell.id.0);

            // Build connections map
            let mut connections = Map::new();

            // Input connections
            for (i, &input_id) in cell.inputs.iter().enumerate() {
                let pin_name = get_input_pin_name(&cell.cell_type, i);
                let net_idx = net_indices.get(&input_id).copied().unwrap_or(0);
                connections.insert(pin_name, json!([net_idx]));
            }

            // Output connections
            for (i, &output_id) in cell.outputs.iter().enumerate() {
                let pin_name = get_output_pin_name(&cell.cell_type, i);
                let net_idx = net_indices.get(&output_id).copied().unwrap_or(0);
                connections.insert(pin_name, json!([net_idx]));
            }

            // Clock connection
            if let Some(clk_id) = cell.clock {
                let net_idx = net_indices.get(&clk_id).copied().unwrap_or(0);
                connections.insert("CLK".to_string(), json!([net_idx]));
            }

            // Reset connection
            if let Some(rst_id) = cell.reset {
                let net_idx = net_indices.get(&rst_id).copied().unwrap_or(0);
                connections.insert("RST".to_string(), json!([net_idx]));
            }

            // Build port directions
            let mut port_directions = Map::new();
            for (i, _) in cell.inputs.iter().enumerate() {
                let pin_name = get_input_pin_name(&cell.cell_type, i);
                port_directions.insert(pin_name, json!("input"));
            }
            for (i, _) in cell.outputs.iter().enumerate() {
                let pin_name = get_output_pin_name(&cell.cell_type, i);
                port_directions.insert(pin_name, json!("output"));
            }
            if cell.clock.is_some() {
                port_directions.insert("CLK".to_string(), json!("input"));
            }
            if cell.reset.is_some() {
                port_directions.insert("RST".to_string(), json!("input"));
            }

            // Build parameters (for LUTs, include the INIT parameter)
            let mut parameters = Map::new();
            if let Some(init) = cell.lut_init {
                // Use explicitly set LUT init (e.g., C-element FPGA mapping)
                parameters.insert("INIT".to_string(), json!(format!("{:04X}", init)));
            } else if cell.cell_type.contains("LUT4") {
                // Extract LUT function from cell type and compute INIT value
                if let Some(init) = self.compute_lut4_init(&cell.cell_type) {
                    parameters.insert("INIT".to_string(), json!(format!("{:04X}", init)));
                }
            }
            // Include vendor-specific parameters
            for (key, value) in &cell.parameters {
                parameters.insert(key.clone(), json!(value));
            }

            // Build cell object
            let cell_obj = json!({
                "type": cell.cell_type,
                "parameters": parameters,
                "attributes": {},
                "port_directions": port_directions,
                "connections": connections
            });

            cells.insert(cell_name, cell_obj);
        }

        // Build netnames object
        let mut netnames = Map::new();
        for net in &self.nets {
            let net_idx = net_indices.get(&net.id).copied().unwrap_or(0);
            let net_obj = json!({
                "bits": [net_idx],
                "attributes": {}
            });
            netnames.insert(net.name.clone(), net_obj);
        }

        // Build ports object
        let mut ports = Map::new();
        for &input_id in &self.inputs {
            let net = &self.nets[input_id.0 as usize];
            let net_idx = net_indices.get(&input_id).copied().unwrap_or(0);
            let port_obj = json!({
                "direction": "input",
                "bits": [net_idx]
            });
            ports.insert(net.name.clone(), port_obj);
        }
        for &output_id in &self.outputs {
            let net = &self.nets[output_id.0 as usize];
            let net_idx = net_indices.get(&output_id).copied().unwrap_or(0);
            let port_obj = json!({
                "direction": "output",
                "bits": [net_idx]
            });
            ports.insert(net.name.clone(), port_obj);
        }

        // Build the top-level JSON
        let module_obj = json!({
            "cells": cells,
            "netnames": netnames,
            "ports": ports,
            "attributes": {
                "generator": "SKALP",
                "library": self.library_name
            }
        });

        let mut modules = Map::new();
        modules.insert(self.name.clone(), module_obj);

        let top_obj = json!({
            "creator": "SKALP HDL Compiler",
            "modules": modules
        });

        serde_json::to_string_pretty(&top_obj).unwrap_or_else(|_| "{}".to_string())
    }

    /// Legacy fallback: compute LUT4 INIT value from cell type name.
    ///
    /// Prefer `cell.lut_init` (set from the library's `lut_init` field via
    /// `LibraryCellInfo::apply_to_cell`). This function is only used as a
    /// fallback when `cell.lut_init` is not set — e.g., for netlists created
    /// before the library carried INIT values.
    pub(crate) fn compute_lut4_init(&self, cell_type: &str) -> Option<u16> {
        match cell_type {
            // Inverter: Y = ~I0
            s if s.contains("INV") => Some(0x5555), // NOT pattern
            // Buffer: Y = I0
            s if s.contains("BUF") => Some(0xAAAA), // BUFFER pattern
            // 2-input XNOR: Y = ~(I0 ^ I1) - must come before NOR2 and OR2
            s if s.contains("XNOR2") => Some(0x9999), // XNOR2 pattern
            // 2-input XOR: Y = I0 ^ I1 - must come before OR2
            s if s.contains("XOR2") => Some(0x6666), // XOR2 pattern
            // 2-input NOR: Y = ~(I0 | I1) - must come before OR2
            s if s.contains("NOR2") => Some(0x1111), // NOR2 pattern
            // 2-input NAND: Y = ~(I0 & I1) - must come before AND2
            s if s.contains("NAND2") => Some(0x7777), // NAND2 pattern
            // 4-input AND: Y = I0 & I1 & I2 & I3 - must come before AND3/AND2
            s if s.contains("AND4") => Some(0x8000), // AND4 pattern
            // 3-input AND: Y = I0 & I1 & I2 - must come before AND2
            s if s.contains("AND3") => Some(0x8080), // AND3 pattern
            // 2-input AND: Y = I0 & I1
            s if s.contains("AND2") => Some(0x8888), // AND2 pattern
            // 4-input OR: Y = I0 | I1 | I2 | I3 - must come before OR3/OR2
            s if s.contains("OR4") => Some(0xFFFE), // OR4 pattern
            // 3-input OR: Y = I0 | I1 | I2 - must come before OR2
            s if s.contains("OR3") => Some(0xFEFE), // OR3 pattern
            // 2-input OR: Y = I0 | I1
            s if s.contains("OR2") => Some(0xEEEE), // OR2 pattern
            // MUX2: Y = I2 ? I1 : I0 (sel=I2, d0=I0, d1=I1)
            s if s.contains("MUX2") => Some(0xCACA), // MUX2 pattern
            _ => None,
        }
    }

    /// Generate NCL cell library Verilog definitions for THmn gates used in this netlist
    fn generate_ncl_library(&self) -> String {
        use std::collections::HashSet;

        let mut output = String::new();
        let mut generated: HashSet<String> = HashSet::new();

        for cell in &self.cells {
            let cell_type = &cell.cell_type;

            // Check for THmn gates (e.g., TH12, TH22, TH23, TH33, TH44)
            if cell_type.starts_with("TH")
                && cell_type.len() >= 4
                && cell_type[2..].chars().all(|c| c.is_ascii_digit())
            {
                if generated.contains(cell_type) {
                    continue;
                }
                generated.insert(cell_type.clone());

                // Parse m and n from THmn
                let m = cell_type[2..3].parse::<u8>().unwrap_or(1);
                let n = cell_type[3..4].parse::<u8>().unwrap_or(2);

                output.push_str(&generate_thmn_module(m, n));
                output.push('\n');
            }

            // NCL completion detection
            if cell_type == "NCL_COMPLETION" && !generated.contains(cell_type) {
                generated.insert(cell_type.clone());
                output.push_str(&generate_ncl_completion_module(cell.inputs.len()));
                output.push('\n');
            }

            // NCL register
            if cell_type == "NCL_REG" && !generated.contains(cell_type) {
                generated.insert(cell_type.clone());
                output.push_str(&generate_ncl_reg_module());
                output.push('\n');
            }
        }

        output
    }

    // =========================================================================
    // Hierarchical Synthesis Support
    // =========================================================================

    /// Add a net with a specific name and return its ID
    pub fn add_net_with_name(&mut self, name: String) -> GateNetId {
        // Check if net already exists
        if let Some(&existing_id) = self.net_map.get(&name) {
            return existing_id;
        }

        let id = GateNetId(self.nets.len() as u32);
        let net = GateNet {
            id,
            name: name.clone(),
            driver: None,
            driver_pin: None,
            fanout: Vec::new(),
            is_input: false,
            is_output: false,
            is_clock: false,
            is_reset: false,
            is_detection: false,
            detection_config: None,
            alias_of: None,
            ncl_info: None,
        };
        self.net_map.insert(name.clone(), id);
        // Index the net name for fast prefix lookups
        self.index_net_name(&name);
        self.nets.push(net);
        id
    }

    /// Resolve a net ID to its canonical net ID, following alias chains.
    /// Returns the original ID if no alias is set.
    pub fn resolve_alias(&self, net_id: GateNetId) -> GateNetId {
        let mut current = net_id;
        let mut depth = 0;
        const MAX_DEPTH: usize = 100; // Prevent infinite loops

        while let Some(net) = self.nets.get(current.0 as usize) {
            if let Some(alias) = net.alias_of {
                if alias == current || depth >= MAX_DEPTH {
                    break;
                }
                current = alias;
                depth += 1;
            } else {
                break;
            }
        }
        current
    }

    /// Merge two nets by name (for stitching hierarchical boundaries)
    /// All connections to net2 are redirected to net1
    pub fn merge_nets_by_name(&mut self, net1_name: &str, net2_name: &str) {
        let net1_id = match self.net_map.get(net1_name) {
            Some(&id) => id,
            None => return, // Net doesn't exist
        };
        let net2_id = match self.net_map.get(net2_name) {
            Some(&id) => id,
            None => return, // Net doesn't exist
        };

        if net1_id == net2_id {
            return; // Same net, nothing to do
        }

        // Update all cells that reference net2 to use net1
        for cell in &mut self.cells {
            for input in &mut cell.inputs {
                if *input == net2_id {
                    *input = net1_id;
                }
            }
            for output in &mut cell.outputs {
                if *output == net2_id {
                    *output = net1_id;
                }
            }
            if cell.clock == Some(net2_id) {
                cell.clock = Some(net1_id);
            }
            if cell.reset == Some(net2_id) {
                cell.reset = Some(net1_id);
            }
        }

        // Merge fanout from net2 into net1
        let net2_fanout = self.nets[net2_id.0 as usize].fanout.clone();
        self.nets[net1_id.0 as usize].fanout.extend(net2_fanout);

        // If net2 has a driver, transfer it to net1 if net1 doesn't have one
        if self.nets[net1_id.0 as usize].driver.is_none() {
            self.nets[net1_id.0 as usize].driver = self.nets[net2_id.0 as usize].driver;
            self.nets[net1_id.0 as usize].driver_pin = self.nets[net2_id.0 as usize].driver_pin;
        }

        // Mark net2 as merged (clear its connections)
        self.nets[net2_id.0 as usize].fanout.clear();
        self.nets[net2_id.0 as usize].driver = None;

        // Update net_map so lookups for net2_name now resolve to net1
        // This is important for correct I/O determination after stitching
        self.net_map.insert(net2_name.to_string(), net1_id);
    }

    /// Merge multiple net pairs efficiently in a single pass through all cells.
    ///
    /// This is O(P + M) where P = number of pairs, M = number of cells,
    /// compared to O(P * M) for calling `merge_nets_by_name` P times.
    ///
    /// Each pair is (survivor_name, merged_name) where merged_name's connections
    /// will be redirected to survivor_name.
    pub fn merge_nets_batched(&mut self, pairs: &[(&str, &str)]) {
        if pairs.is_empty() {
            return;
        }

        // Phase 1: Collect all net IDs and build union-find structure
        // parent[id] = id means id is a root, parent[id] = other means id points to other
        let num_nets = self.nets.len();
        let mut parent: Vec<u32> = (0..num_nets as u32).collect();

        // Helper function: find with path compression (iterative)
        fn find(parent: &mut [u32], mut x: u32) -> u32 {
            let mut root = x;
            while parent[root as usize] != root {
                root = parent[root as usize];
            }
            // Path compression
            while parent[x as usize] != root {
                let next = parent[x as usize];
                parent[x as usize] = root;
                x = next;
            }
            root
        }

        // Helper function: union (by making net2 point to net1)
        fn union(parent: &mut [u32], net1: u32, net2: u32) {
            let root1 = find(parent, net1);
            let root2 = find(parent, net2);
            if root1 != root2 {
                parent[root2 as usize] = root1;
            }
        }

        // Process all pairs, building the union-find structure
        let mut net_names_to_update: Vec<(String, u32)> = Vec::with_capacity(pairs.len());

        for (survivor_name, merged_name) in pairs {
            let net1_id = match self.net_map.get(*survivor_name) {
                Some(&id) => id,
                None => {
                    continue;
                }
            };
            let net2_id = match self.net_map.get(*merged_name) {
                Some(&id) => id,
                None => {
                    continue;
                }
            };

            if net1_id == net2_id {
                continue;
            }

            union(&mut parent, net1_id.0, net2_id.0);
            net_names_to_update.push((merged_name.to_string(), net1_id.0));
        }

        // Phase 2: Build final mapping from each net to its canonical representative
        let mut remap: HashMap<u32, u32> = HashMap::with_capacity(num_nets / 4);
        for i in 0..num_nets as u32 {
            let root = find(&mut parent, i);
            if root != i {
                remap.insert(i, root);
            }
        }

        if remap.is_empty() {
            return;
        }

        // Phase 3: Update all cells in a single pass
        for cell in &mut self.cells {
            for input in &mut cell.inputs {
                if let Some(&new_id) = remap.get(&input.0) {
                    *input = GateNetId(new_id);
                }
            }
            for output in &mut cell.outputs {
                if let Some(&new_id) = remap.get(&output.0) {
                    *output = GateNetId(new_id);
                }
            }
            if let Some(clock_id) = cell.clock {
                if let Some(&new_id) = remap.get(&clock_id.0) {
                    cell.clock = Some(GateNetId(new_id));
                }
            }
            if let Some(reset_id) = cell.reset {
                if let Some(&new_id) = remap.get(&reset_id.0) {
                    cell.reset = Some(GateNetId(new_id));
                }
            }
        }

        // Phase 4: Update net metadata, set alias_of, and update net_map
        for (old_id, new_id) in &remap {
            let old_idx = *old_id as usize;
            let new_idx = *new_id as usize;

            // Merge fanout
            let old_fanout = std::mem::take(&mut self.nets[old_idx].fanout);
            self.nets[new_idx].fanout.extend(old_fanout);

            // Transfer driver if new net doesn't have one
            if self.nets[new_idx].driver.is_none() {
                self.nets[new_idx].driver = self.nets[old_idx].driver;
                self.nets[new_idx].driver_pin = self.nets[old_idx].driver_pin;
            }

            // Clear old net driver
            self.nets[old_idx].driver = None;

            // BUG #246 FIX: Set alias_of so resolve_alias() works for batched merges.
            // This is critical for SIR conversion - cells call resolve_alias() to find
            // the canonical net ID, and without alias_of set, merged nets appear as
            // separate signals in the SIR, breaking EC input propagation.
            self.nets[old_idx].alias_of = Some(GateNetId(*new_id));
        }

        // Update net_map for merged names to point to CANONICAL root (not immediate survivor)
        // BUG #246 FIX: Use remap to get the canonical root for transitive merges.
        // Example: If A→B→C (A merges into B, B merges into C), then:
        //   - net_names_to_update has ("A", B_id)
        //   - But remap[B_id] = C_id (the canonical root)
        //   - So we must look up remap to get C_id, not use B_id directly
        for (merged_name, survivor_id) in net_names_to_update {
            let canonical_id = remap.get(&survivor_id).copied().unwrap_or(survivor_id);
            self.net_map.insert(merged_name, GateNetId(canonical_id));
        }
    }

    /// Add a tie cell for a constant value
    pub fn add_tie_cell(&mut self, net_name: &str, value: u64) {
        let net_id = match self.net_map.get(net_name) {
            Some(&id) => id,
            None => self.add_net_with_name(net_name.to_string()),
        };

        let (cell_type, func) = if value == 0 {
            ("TIE0_X1".to_string(), CellFunction::TieLow)
        } else {
            ("TIE1_X1".to_string(), CellFunction::TieHigh)
        };

        let cell_id = CellId(self.cells.len() as u32);
        let mut cell = Cell::new_comb(
            cell_id,
            cell_type,
            self.library_name.clone(),
            0.0, // Tie cells have negligible FIT
            format!("tie_{}", net_name),
            vec![],
            vec![net_id],
        );
        cell.function = Some(func);
        self.cells.push(cell);

        // Update net driver
        self.nets[net_id.0 as usize].driver = Some(cell_id);
        self.nets[net_id.0 as usize].driver_pin = Some(0);
    }

    /// Find all bit-indexed nets matching a prefix (e.g., "signal" matches "signal[0]", "signal[1]", etc.)
    /// Returns a sorted list of (bit_index, net_name) pairs.
    /// Uses O(1) prefix index lookup instead of O(n) scan.
    pub fn find_bit_indexed_nets(&self, prefix: &str) -> Vec<(usize, String)> {
        // O(1) lookup in the prefix index
        self.bit_index.get(prefix).cloned().unwrap_or_default()
    }

    /// Find NCL nets by metadata.
    ///
    /// Given a hierarchical net name prefix (e.g., "top.pipe.a"), finds all nets
    /// whose `ncl_info.origin_port` matches when combined with the instance path.
    /// Returns (true_rails, false_rails, decoded, single_rail_source) grouped by bit index.
    ///
    /// The `instance_prefix` is the instance path (e.g., "top.pipe") and `port_name`
    /// is the original port (e.g., "a"). This is more robust than suffix matching.
    #[allow(clippy::type_complexity)]
    pub fn find_ncl_nets_by_metadata(
        &self,
        instance_prefix: &str,
        port_name: &str,
    ) -> NclNetsByMetadata {
        let mut result = NclNetsByMetadata::default();
        for net in &self.nets {
            if let Some(ref info) = net.ncl_info {
                // Check if this net belongs to the right instance and port.
                // The net name must start with the instance prefix AND the remaining
                // part (after prefix) must not contain another '.' before the port-related
                // suffix — this prevents matching nested child instance nets.
                if info.origin_port == port_name && net.name.starts_with(instance_prefix) {
                    // Verify no nested '.' in the suffix (excluding bracket indexing)
                    let suffix = &net.name[instance_prefix.len()..];
                    let before_bracket = suffix.split('[').next().unwrap_or(suffix);
                    if before_bracket.contains('.') {
                        continue; // This net belongs to a nested child, skip
                    }
                    let entry = (info.bit_index, net.id, net.name.clone());
                    match info.kind {
                        GateNetNclKind::TrueRail => result.true_rails.push(entry),
                        GateNetNclKind::FalseRail => result.false_rails.push(entry),
                        GateNetNclKind::Decoded => result.decoded.push(entry),
                        GateNetNclKind::SingleRailSource => result.single_rail.push(entry),
                        GateNetNclKind::PhysicalNodeOutput => result.decoded.push(entry),
                    }
                }
            }
        }
        result.true_rails.sort_by_key(|e| e.0);
        result.false_rails.sort_by_key(|e| e.0);
        result.decoded.sort_by_key(|e| e.0);
        result.single_rail.sort_by_key(|e| e.0);
        result
    }

    /// Get a map of nets driven by constant (TIE) cells.
    ///
    /// Returns net_id → constant value (false = 0, true = 1).
    pub fn get_constant_nets(&self) -> IndexMap<GateNetId, bool> {
        let mut constant_nets: IndexMap<GateNetId, bool> = IndexMap::new();
        for cell in &self.cells {
            if cell.cell_type.starts_with("TIE0") {
                for &output in &cell.outputs {
                    constant_nets.insert(output, false);
                }
            } else if cell.cell_type.starts_with("TIE1") {
                for &output in &cell.outputs {
                    constant_nets.insert(output, true);
                }
            }
        }
        constant_nets
    }

    /// Propagate constants through the netlist (lightweight optimization)
    pub fn propagate_constants(&mut self) {
        let _constant_nets = self.get_constant_nets();
        // For now, just record constants - full propagation would require
        // evaluating each cell type's truth table
        // This is a placeholder for more sophisticated constant propagation
    }
}

/// Get input pin name for a cell type
fn get_input_pin_name(cell_type: &str, index: usize) -> String {
    get_input_pin_name_with_net(cell_type, index, None)
}

/// Get input pin name, optionally using the net name for blackbox cells
fn get_input_pin_name_with_net(cell_type: &str, index: usize, net_name: Option<&str>) -> String {
    // For BLACKBOX cells, extract the port name from the net name
    if cell_type.starts_with("BLACKBOX_") {
        if let Some(name) = net_name {
            // Net names are like "top.pll.clk_ref" - extract the last component
            if let Some(port_name) = name.rsplit('.').next() {
                // Strip any bit index like [0]
                let port_name = port_name.split('[').next().unwrap_or(port_name);
                return port_name.to_string();
            }
        }
        // Fallback: use generic names
        return format!("I{}", index);
    }

    // Lattice carry cells (Nexus CCU2, ECP5 CCU2C)
    if cell_type == "CCU2" || cell_type == "CCU2C" {
        const PINS: [&str; 9] = ["A0", "B0", "C0", "D0", "A1", "B1", "C1", "D1", "CIN"];
        return PINS
            .get(index)
            .map(|p| p.to_string())
            .unwrap_or_else(|| format!("I{}", index));
    }

    // Nexus FPGA primitives (OXIDE_COMB, OXIDE_FF, etc.)
    if cell_type.starts_with("OXIDE_COMB") {
        return match index {
            0 => "A".to_string(),
            1 => "B".to_string(),
            2 => "C".to_string(),
            _ => "D".to_string(),
        };
    }
    if cell_type.starts_with("OXIDE_FF") {
        return match index {
            0 => "DI".to_string(),
            1 => {
                if cell_type.contains("RST") {
                    "LSR".to_string()
                } else {
                    "CE".to_string()
                }
            }
            _ => "CE".to_string(),
        };
    }

    // Common naming conventions for standard cells
    let base = cell_type.split('_').next().unwrap_or(cell_type);

    match base {
        "INV" | "BUF" => "A".to_string(),
        "AND2" | "OR2" | "NAND2" | "NOR2" | "XOR2" | "XNOR2" => {
            if index == 0 {
                "A".to_string()
            } else {
                "B".to_string()
            }
        }
        "AND3" | "OR3" | "NAND3" | "NOR3" => match index {
            0 => "A".to_string(),
            1 => "B".to_string(),
            _ => "C".to_string(),
        },
        "AND4" | "OR4" | "NAND4" | "NOR4" => match index {
            0 => "A".to_string(),
            1 => "B".to_string(),
            2 => "C".to_string(),
            _ => "D".to_string(),
        },
        // MUX2: Y = (S ? B : A), inputs are [sel, d0, d1]
        // so index 0 is sel -> S, index 1 is d0 -> A, index 2 is d1 -> B
        "MUX2" => match index {
            0 => "S".to_string(),
            1 => "A".to_string(),
            _ => "B".to_string(),
        },
        "DFF" | "DFFR" | "DFFS" => "D".to_string(),
        // SDFFE and DFFE have two inputs: D (data) and E (enable)
        // Also handle Yosys-style names like SDFFE_PP0P
        s if s.starts_with("SDFFE") || s.starts_with("DFFE") => match index {
            0 => "D".to_string(),
            _ => "E".to_string(),
        },
        "AOI21" | "OAI21" => match index {
            0 => "A1".to_string(),
            1 => "A2".to_string(),
            _ => "B".to_string(),
        },
        // NCL threshold gates (TH12, TH22, TH23, etc.)
        s if s.starts_with("TH") && s.len() >= 4 && s[2..].chars().all(|c| c.is_ascii_digit()) => {
            // THmn gates use A, B, C, D naming for inputs
            match index {
                0 => "A".to_string(),
                1 => "B".to_string(),
                2 => "C".to_string(),
                3 => "D".to_string(),
                _ => format!("I{}", index),
            }
        }
        // NCL completion detection
        "NCL_COMPLETION" => format!("I{}", index),
        // NCL register (DATA/NULL latch)
        "NCL_REG" => match index {
            0 => "D".to_string(),  // Data input
            _ => "Ki".to_string(), // Acknowledge input
        },
        _ => format!("I{}", index),
    }
}

/// Get output pin name for a cell type
fn get_output_pin_name(cell_type: &str, index: usize) -> String {
    get_output_pin_name_with_net(cell_type, index, None)
}

/// Get output pin name, optionally using the net name for blackbox cells
fn get_output_pin_name_with_net(cell_type: &str, index: usize, net_name: Option<&str>) -> String {
    // For BLACKBOX cells, extract the port name from the net name
    if cell_type.starts_with("BLACKBOX_") {
        if let Some(name) = net_name {
            // Net names are like "top.pll.clk_out" - extract the last component
            if let Some(port_name) = name.rsplit('.').next() {
                // Strip any bit index like [0]
                let port_name = port_name.split('[').next().unwrap_or(port_name);
                return port_name.to_string();
            }
        }
        // Fallback: use generic names
        if index == 0 {
            return "Y".to_string();
        } else {
            return format!("Y{}", index);
        }
    }

    // Lattice carry cells (Nexus CCU2, ECP5 CCU2C)
    if cell_type == "CCU2" || cell_type == "CCU2C" {
        return match index {
            0 => "S0".to_string(),
            1 => "S1".to_string(),
            _ => "COUT".to_string(),
        };
    }

    // Nexus FPGA primitives
    if cell_type.starts_with("OXIDE_COMB") {
        return "F".to_string();
    }
    if cell_type.starts_with("OXIDE_FF") {
        return "Q".to_string();
    }

    let base = cell_type.split('_').next().unwrap_or(cell_type);

    match base {
        "DFF" | "DFFR" | "DFFS" => {
            if index == 0 {
                "Q".to_string()
            } else {
                "QN".to_string()
            }
        }
        // NCL register (DATA/NULL latch)
        "NCL_REG" => match index {
            0 => "Q".to_string(),  // Data output
            _ => "Ko".to_string(), // Acknowledge output
        },
        // NCL completion detection
        "NCL_COMPLETION" => "Y".to_string(),
        // NCL threshold gates use Y for output
        _ => {
            if index == 0 {
                "Y".to_string()
            } else {
                format!("Y{}", index)
            }
        }
    }
}

// ============================================================================
// Statistics
// ============================================================================

/// Statistics for a gate netlist
#[derive(Debug, Clone, Default, Serialize, Deserialize)]
pub struct GateNetlistStats {
    /// Total cells
    pub total_cells: usize,
    /// Total nets
    pub total_nets: usize,
    /// Total FIT
    pub total_fit: f64,
    /// Sequential cells
    pub sequential_cells: usize,
    /// Combinational cells
    pub combinational_cells: usize,
    /// Cell type distribution
    pub cell_types: IndexMap<String, usize>,
    /// Library distribution
    pub libraries: IndexMap<String, usize>,
    // ===== Safety Mechanism Statistics (ISO 26262) =====
    /// Number of cells classified as safety mechanisms
    pub sm_cell_count: usize,
    /// Number of cells classified as functional logic
    pub functional_cell_count: usize,
    /// Total FIT for safety mechanism cells (contributes to λSM)
    pub sm_fit: f64,
    /// Total FIT for functional cells (contributes to λSPF or λRF)
    pub functional_fit: f64,
    /// Breakdown of SM cells by mechanism name
    pub sm_by_mechanism: IndexMap<String, usize>,
    /// FIT breakdown by mechanism name
    pub sm_fit_by_mechanism: IndexMap<String, f64>,
}

impl GateNetlistStats {
    /// Calculate statistics from a gate netlist
    pub fn from_netlist(netlist: &GateNetlist) -> Self {
        let mut stats = Self {
            total_cells: netlist.cells.len(),
            total_nets: netlist.nets.len(),
            total_fit: netlist.total_fit(),
            ..Default::default()
        };

        for cell in &netlist.cells {
            // Sequential vs combinational
            if cell.is_sequential() {
                stats.sequential_cells += 1;
            } else {
                stats.combinational_cells += 1;
            }

            // Cell type and library distribution
            *stats.cell_types.entry(cell.cell_type.clone()).or_insert(0) += 1;
            *stats.libraries.entry(cell.library.clone()).or_insert(0) += 1;

            // Safety mechanism vs functional classification
            if cell.safety_classification.is_safety_mechanism() {
                stats.sm_cell_count += 1;
                stats.sm_fit += cell.fit;

                // Track per-mechanism breakdown
                if let Some(mech_name) = cell.safety_classification.mechanism_name() {
                    *stats
                        .sm_by_mechanism
                        .entry(mech_name.to_string())
                        .or_insert(0) += 1;
                    *stats
                        .sm_fit_by_mechanism
                        .entry(mech_name.to_string())
                        .or_insert(0.0) += cell.fit;
                }
            } else {
                stats.functional_cell_count += 1;
                stats.functional_fit += cell.fit;
            }
        }

        stats
    }
}

// ============================================================================
// NCL Cell Library Generation
// ============================================================================

/// Generate Verilog module for a THmn (m-of-n threshold) gate
/// These are state-holding gates with hysteresis behavior:
/// - Output goes HIGH when at least m of n inputs are HIGH
/// - Output goes LOW when all inputs are LOW
/// - Output holds previous value otherwise (hysteresis)
fn generate_thmn_module(m: u8, n: u8) -> String {
    let inputs: Vec<String> = (0..n)
        .map(|i| {
            let c = (b'A' + i) as char;
            c.to_string()
        })
        .collect();
    let input_list = inputs.join(", ");

    let mut verilog = String::new();

    // Module header
    verilog.push_str(&format!(
        "// TH{}{} - {}-of-{} threshold gate (NCL)\n",
        m, n, m, n
    ));
    verilog.push_str(&format!(
        "// Output HIGH when >= {} inputs HIGH, LOW when all inputs LOW, else hold\n",
        m
    ));
    verilog.push_str(&format!(
        "module TH{}{} (input {}, output reg Y);\n",
        m, n, input_list
    ));

    // Generate threshold logic
    verilog.push_str(&format!("    wire [{n}:0] sum = "));
    let sum_terms: Vec<String> = inputs
        .iter()
        .map(|s| format!("{{{}'b0, {}}}", n, s))
        .collect();
    verilog.push_str(&sum_terms.join(" + "));
    verilog.push_str(";\n");

    // All-low detection
    let all_low = inputs
        .iter()
        .map(|s| format!("~{}", s))
        .collect::<Vec<_>>()
        .join(" & ");

    verilog.push_str(&format!("    always @({}) begin\n", input_list));
    verilog.push_str(&format!(
        "        if (sum >= {}'d{}) Y <= 1'b1;\n",
        n + 1,
        m
    ));
    verilog.push_str(&format!("        else if ({}) Y <= 1'b0;\n", all_low));
    verilog.push_str("        // else hold previous value (hysteresis)\n");
    verilog.push_str("    end\n");
    verilog.push_str("endmodule\n");

    verilog
}

/// Generate Verilog module for NCL completion detection
/// Monitors dual-rail signals to detect when all are either DATA or all are NULL
fn generate_ncl_completion_module(width: usize) -> String {
    let mut verilog = String::new();

    verilog.push_str("// NCL_COMPLETION - Completion detection for dual-rail signals\n");
    verilog
        .push_str("// Output HIGH when all inputs are DATA (01 or 10), LOW when all NULL (00)\n");
    verilog.push_str(&format!(
        "module NCL_COMPLETION #(parameter WIDTH = {}) (\n",
        width
    ));
    verilog.push_str("    input [WIDTH-1:0] I,\n");
    verilog.push_str("    output reg Y\n");
    verilog.push_str(");\n");
    verilog.push_str(
        "    // For dual-rail: bit pairs should be (01) or (10) for DATA, (00) for NULL\n",
    );
    verilog.push_str("    // This detects when all pairs are valid DATA\n");
    verilog.push_str("    wire all_null = (I == {WIDTH{1'b0}});\n");
    verilog.push_str("    // Check each bit pair is not 11 (invalid) and not 00 (null)\n");
    verilog.push_str("    integer i;\n");
    verilog.push_str("    reg all_data;\n");
    verilog.push_str("    always @(*) begin\n");
    verilog.push_str("        all_data = 1'b1;\n");
    verilog.push_str("        for (i = 0; i < WIDTH/2; i = i + 1) begin\n");
    verilog.push_str("            if (I[2*i +: 2] == 2'b00 || I[2*i +: 2] == 2'b11)\n");
    verilog.push_str("                all_data = 1'b0;\n");
    verilog.push_str("        end\n");
    verilog.push_str("        if (all_data) Y = 1'b1;\n");
    verilog.push_str("        else if (all_null) Y = 1'b0;\n");
    verilog.push_str("        // else hold\n");
    verilog.push_str("    end\n");
    verilog.push_str("endmodule\n");

    verilog
}

/// Generate Verilog module for NCL register (DATA/NULL latch)
/// A transparent latch that passes DATA when acknowledged, and resets to NULL
fn generate_ncl_reg_module() -> String {
    let mut verilog = String::new();

    verilog.push_str("// NCL_REG - NCL register (DATA/NULL latch) with handshaking\n");
    verilog.push_str("// Captures DATA when Ki (acknowledge input) is high\n");
    verilog.push_str("// Outputs NULL when Ki is low (requesting next DATA)\n");
    verilog.push_str("module NCL_REG (\n");
    verilog.push_str("    input D,     // Dual-rail data input\n");
    verilog.push_str("    input Ki,    // Acknowledge input from downstream\n");
    verilog.push_str("    output reg Q, // Dual-rail data output\n");
    verilog.push_str("    output Ko    // Acknowledge output to upstream\n");
    verilog.push_str(");\n");
    verilog.push_str("    // NCL latch behavior:\n");
    verilog.push_str("    // When Ki=1 (downstream ready), pass DATA through\n");
    verilog.push_str("    // When Ki=0 (downstream not ready), output NULL\n");
    verilog.push_str("    always @(*) begin\n");
    verilog.push_str("        if (Ki)\n");
    verilog.push_str("            Q = D;  // Pass data\n");
    verilog.push_str("        else\n");
    verilog.push_str("            Q = 1'b0; // Output NULL\n");
    verilog.push_str("    end\n");
    verilog.push_str("    // Acknowledge propagates when we have valid output\n");
    verilog.push_str("    assign Ko = Q;\n");
    verilog.push_str("endmodule\n");

    verilog
}

// ============================================================================
// Tests
// ============================================================================

/// The bits of a truth table over `variables` inputs (at most 6).
pub fn truth_table_mask(variables: usize) -> u64 {
    if variables >= 6 {
        u64::MAX
    } else {
        (1u64 << (1usize << variables)) - 1
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_timing_exception_is_read_back_from_its_parameter() {
        for exception in [
            TimingException::UntimedFrom,
            TimingException::UntimedTo,
            TimingException::Multicycle(2),
            TimingException::Multicycle(16),
            TimingException::MaxDelay(3500),
            TimingException::DividesClock(2),
        ] {
            assert_eq!(
                TimingException::from_param(&exception.param()),
                Some(exception)
            );
        }
        for not_one in [
            "",
            "MULTICYCLE_",
            "MULTICYCLE_two",
            "MAX_DELAY_PS_-1",
            "UNTIMED",
        ] {
            assert_eq!(TimingException::from_param(not_one), None, "{not_one}");
        }
    }

    /// The mutual exclusion's state `w` turns to the side that requests
    /// alone and holds otherwise, over the inputs `[r0, r1, w, w]`; with the
    /// grants `r0 & !w` and `r1 & w` at most one side is ever granted
    #[test]
    fn arbiter_mutex_init_is_the_mutex() {
        for a in 0..16u64 {
            let bit = |k: u32| (a >> k) & 1 == 1;
            let (r0, r1, w, w2) = (bit(0), bit(1), bit(2), bit(3));
            let next = (ARBITER_MUTEX_INIT >> a) & 1 == 1;
            let want = if r0 && !r1 {
                false
            } else if r1 && !r0 {
                true
            } else {
                w
            };
            if w == w2 {
                assert_eq!(next, want, "address {a:04b}");
            }
            // the two feedback inputs carry the same net; the other half of
            // the table is filled the same way, so a stray read of it is
            // harmless
            assert_eq!(next, want, "address {a:04b} (unused half)");
            let (g0, g1) = (r0 && !next, r1 && next);
            assert!(!(g0 && g1), "both granted at {a:04b}");
        }
    }

    /// The step latch's truth table is `!done & ((req & ready) | out)` over
    /// the inputs `[req, done, ready, out]`
    #[test]
    fn step_latch_init_is_the_latch() {
        for a in 0..16u64 {
            let bit = |k: u32| (a >> k) & 1 == 1;
            let (req, done, ready, out) = (bit(0), bit(1), bit(2), bit(3));
            let want = !done && ((req && ready) || out);
            assert_eq!((STEP_LATCH_INIT >> a) & 1 == 1, want, "address {a:04b}");
        }
        assert_eq!(STEP_LATCH_READY_PIN, 2);
    }

    /// A latch bit's truth table is `en ? d : q` over `[d, en, q, -]`, the
    /// unused input a don't-care
    #[test]
    fn blackbox_cell_knows_its_instance() {
        let mut cell = Cell::new_comb(
            CellId(0),
            "BLACKBOX_OUTDELAYA".to_string(),
            "blackbox".to_string(),
            0.0,
            format!(
                "top.lane0.dqs_odl.{}",
                blackbox_cell_path("OUTDELAYA_3", "OUTDELAYA")
            ),
            vec![],
            vec![],
        );
        cell.source_op = Some(format!("{BLACKBOX_SOURCE_OP_PREFIX}OUTDELAYA"));
        assert_eq!(cell.blackbox_instance_path(), "top.lane0.dqs_odl");
        // made some other way: its own path
        cell.source_op = None;
        assert_eq!(
            cell.blackbox_instance_path(),
            "top.lane0.dqs_odl.OUTDELAYA_3.OUTDELAYA"
        );
    }

    #[test]
    fn latch_lut_init_is_the_latch() {
        assert_eq!(LATCH_LUT_INIT, 0xb8b8);
        for a in 0..16u64 {
            let bit = |k: usize| (a >> k) & 1 == 1;
            let (d, en, q) = (bit(LATCH_D_PIN), bit(LATCH_EN_PIN), bit(LATCH_Q_PIN));
            assert_eq!((LATCH_LUT_INIT >> a) & 1 == 1, if en { d } else { q });
        }
    }

    /// With `rst` high a latch bit is 0 whatever its other inputs; with it
    /// low, the plain latch
    #[test]
    fn latch_rst_lut_init_is_a_resettable_latch() {
        assert_eq!(LATCH_RST_LUT_INIT, 0x00b8);
        for a in 0..16u64 {
            let bit = |k: usize| (a >> k) & 1 == 1;
            let (d, en, q, rst) = (
                bit(LATCH_D_PIN),
                bit(LATCH_EN_PIN),
                bit(LATCH_Q_PIN),
                bit(LATCH_RST_PIN),
            );
            let want = !rst && if en { d } else { q };
            assert_eq!((LATCH_RST_LUT_INIT >> a) & 1 == 1, want, "address {a:04b}");
        }
    }

    fn inverter_chain() -> (GateNetlist, Vec<GateNetId>) {
        let mut netlist = GateNetlist::new("chain".to_string(), "generic_asic".to_string());
        let a = netlist.add_input("a".to_string());
        let n1 = netlist.add_net(GateNet::new(GateNetId(0), "n1".to_string()));
        let n2 = netlist.add_net(GateNet::new(GateNetId(0), "n2".to_string()));
        let y = netlist.add_output("y".to_string());
        for (index, (input, output)) in [(a, n1), (n1, n2), (n2, y)].into_iter().enumerate() {
            netlist.add_cell(Cell::new_comb(
                CellId(0),
                "INV_X1".to_string(),
                "generic_asic".to_string(),
                0.1,
                format!("top.inv{}", index),
                vec![input],
                vec![output],
            ));
        }
        (netlist, vec![a, n1, n2, y])
    }

    #[test]
    fn test_rebuild_connectivity_renumbers_cells_after_removal() {
        let (mut netlist, nets) = inverter_chain();
        // A pass removes the middle inverter and wires its input through.
        netlist.cells.remove(1);
        netlist.cells[1].inputs = vec![nets[1]];
        netlist.rebuild_net_connectivity();
        for (index, cell) in netlist.cells.iter().enumerate() {
            assert_eq!(
                cell.id,
                CellId(index as u32),
                "{} keeps a stale id",
                cell.path
            );
        }
        // A cell added afterwards gets a fresh id, not one already in use.
        let added = netlist.add_cell(Cell::new_comb(
            CellId(0),
            "BUF_X1".to_string(),
            "generic_asic".to_string(),
            0.1,
            "top.buf".to_string(),
            vec![nets[3]],
            vec![nets[2]],
        ));
        assert_eq!(added, CellId(2));
        let driver = netlist.nets[nets[3].0 as usize].driver.unwrap();
        assert_eq!(netlist.cells[driver.0 as usize].path, "top.inv2");
        assert!(netlist.undriven_nets_with_fanout().is_empty());
    }

    #[test]
    fn test_net_with_two_drivers_is_reported() {
        let (mut netlist, nets) = inverter_chain();
        assert!(netlist.multiply_driven_nets().is_empty());
        // A second cell on n2, which inv1 already drives
        netlist.add_cell(Cell::new_comb(
            CellId(0),
            "BUF_X1".to_string(),
            "generic_asic".to_string(),
            0.1,
            "top.buf".to_string(),
            vec![nets[0]],
            vec![nets[2]],
        ));
        assert_eq!(netlist.multiply_driven_nets(), vec![nets[2]]);
    }

    #[test]
    fn test_undriven_net_with_fanout_is_reported() {
        let (mut netlist, nets) = inverter_chain();
        assert!(netlist.undriven_nets_with_fanout().is_empty());
        // Drop the first inverter without rewiring: n1 still feeds inv1.
        netlist.cells.remove(0);
        netlist.rebuild_net_connectivity();
        assert_eq!(netlist.undriven_nets_with_fanout(), vec![nets[1]]);
    }

    #[test]
    fn test_gate_netlist_creation() {
        let mut netlist = GateNetlist::new("test".to_string(), "generic_asic".to_string());

        // Add inputs
        let a = netlist.add_input("a".to_string());
        let b = netlist.add_input("b".to_string());

        // Add internal net
        let and_out = netlist.add_net(GateNet::new(GateNetId(0), "and_out".to_string()));

        // Add output
        let y = netlist.add_output("y".to_string());

        // Add AND gate
        let and_cell = Cell::new_comb(
            CellId(0),
            "NAND2_X1".to_string(),
            "generic_asic".to_string(),
            0.1,
            "top.and".to_string(),
            vec![a, b],
            vec![and_out],
        );
        netlist.add_cell(and_cell);

        // Add buffer
        let buf_cell = Cell::new_comb(
            CellId(0),
            "BUF_X1".to_string(),
            "generic_asic".to_string(),
            0.05,
            "top.buf".to_string(),
            vec![and_out],
            vec![y],
        );
        netlist.add_cell(buf_cell);

        assert_eq!(netlist.cell_count(), 2);
        assert_eq!(netlist.net_count(), 4);
        assert_eq!(netlist.inputs.len(), 2);
        assert_eq!(netlist.outputs.len(), 1);
    }

    #[test]
    fn test_gate_netlist_fit() {
        let mut netlist = GateNetlist::new("test".to_string(), "generic_asic".to_string());

        let a = netlist.add_input("a".to_string());
        let y = netlist.add_output("y".to_string());

        let cell = Cell::new_comb(
            CellId(0),
            "INV_X1".to_string(),
            "generic_asic".to_string(),
            0.05,
            "top.inv".to_string(),
            vec![a],
            vec![y],
        );
        netlist.add_cell(cell);

        assert!((netlist.total_fit() - 0.05).abs() < 0.001);
    }

    #[test]
    fn test_sequential_cell() {
        let mut netlist = GateNetlist::new("test".to_string(), "generic_asic".to_string());

        let clk = netlist.add_clock("clk".to_string());
        let d = netlist.add_input("d".to_string());
        let q = netlist.add_output("q".to_string());

        let dff = Cell::new_seq(
            CellId(0),
            "DFF_X1".to_string(),
            "generic_asic".to_string(),
            0.2,
            "top.dff".to_string(),
            vec![d],
            vec![q],
            clk,
            None,
        );
        netlist.add_cell(dff);

        assert!(netlist.cells[0].is_sequential());
        assert_eq!(netlist.clocks.len(), 1);
    }

    #[test]
    fn test_netlist_stats() {
        let mut netlist = GateNetlist::new("test".to_string(), "generic_asic".to_string());

        let a = netlist.add_input("a".to_string());
        let b = netlist.add_input("b".to_string());
        let out = netlist.add_output("out".to_string());

        let cell1 = Cell::new_comb(
            CellId(0),
            "NAND2_X1".to_string(),
            "generic_asic".to_string(),
            0.1,
            "top.nand".to_string(),
            vec![a, b],
            vec![out],
        );
        netlist.add_cell(cell1);

        netlist.update_stats();

        assert_eq!(netlist.stats.total_cells, 1);
        assert_eq!(netlist.stats.combinational_cells, 1);
        assert_eq!(netlist.stats.sequential_cells, 0);
        assert_eq!(netlist.stats.cell_types.get("NAND2_X1"), Some(&1));
    }

    #[test]
    fn test_failure_modes() {
        let mut cell = Cell::new_comb(
            CellId(0),
            "NAND2_X1".to_string(),
            "generic_asic".to_string(),
            0.1,
            "top.nand".to_string(),
            vec![GateNetId(0), GateNetId(1)],
            vec![GateNetId(2)],
        );

        cell.failure_modes.push(CellFailureMode {
            name: "stuck_at_0".to_string(),
            fit: 0.05,
            fault_type: FaultType::StuckAt0,
        });

        cell.failure_modes.push(CellFailureMode {
            name: "stuck_at_1".to_string(),
            fit: 0.05,
            fault_type: FaultType::StuckAt1,
        });

        assert_eq!(cell.failure_modes.len(), 2);
        let total_failure_fit: f64 = cell.failure_modes.iter().map(|f| f.fit).sum();
        assert!((total_failure_fit - 0.1).abs() < 0.001);
    }

    #[test]
    fn test_safety_classification_default() {
        let cell = Cell::new_comb(
            CellId(0),
            "NAND2_X1".to_string(),
            "generic_asic".to_string(),
            0.1,
            "top.nand".to_string(),
            vec![GateNetId(0)],
            vec![GateNetId(1)],
        );

        // Default classification should be Functional
        assert_eq!(
            cell.safety_classification,
            CellSafetyClassification::Functional
        );
        assert!(!cell.is_safety_mechanism());
    }

    #[test]
    fn test_safety_classification_sm() {
        let cell = Cell::new_comb(
            CellId(0),
            "NAND2_X1".to_string(),
            "generic_asic".to_string(),
            0.1,
            "top.tmr_voter.nand".to_string(),
            vec![GateNetId(0)],
            vec![GateNetId(1)],
        )
        .with_safety_classification(CellSafetyClassification::SafetyMechanism {
            goal_name: "BrakingSafety".to_string(),
            mechanism_name: "TmrVoting".to_string(),
        });

        assert!(cell.is_safety_mechanism());
        assert_eq!(
            cell.safety_classification.mechanism_name(),
            Some("TmrVoting")
        );
        assert_eq!(
            cell.safety_classification.goal_name(),
            Some("BrakingSafety")
        );
    }

    #[test]
    fn test_safety_classification_sm_of_sm() {
        let cell = Cell::new_comb(
            CellId(0),
            "NAND2_X1".to_string(),
            "generic_asic".to_string(),
            0.1,
            "top.watchdog.nand".to_string(),
            vec![GateNetId(0)],
            vec![GateNetId(1)],
        )
        .with_safety_classification(CellSafetyClassification::SafetyMechanismOfSm {
            protected_sm_name: "TmrVoting".to_string(),
            goal_name: "BrakingSafety".to_string(),
            mechanism_name: "Watchdog".to_string(),
        });

        assert!(cell.is_safety_mechanism());
        assert_eq!(
            cell.safety_classification.mechanism_name(),
            Some("Watchdog")
        );
    }

    #[test]
    fn test_netlist_stats_with_sm() {
        let mut netlist = GateNetlist::new("test".to_string(), "generic_asic".to_string());

        let a = netlist.add_input("a".to_string());
        let b = netlist.add_input("b".to_string());
        let c = netlist.add_input("c".to_string());
        let out = netlist.add_output("out".to_string());

        // Add functional cell (FIT = 0.1)
        let functional_cell = Cell::new_comb(
            CellId(0),
            "NAND2_X1".to_string(),
            "generic_asic".to_string(),
            0.1,
            "top.functional.nand".to_string(),
            vec![a, b],
            vec![GateNetId(10)],
        );
        netlist.add_cell(functional_cell);

        // Add SM cell (FIT = 0.2)
        let sm_cell = Cell::new_comb(
            CellId(0),
            "NAND3_X1".to_string(),
            "generic_asic".to_string(),
            0.2,
            "top.tmr.nand".to_string(),
            vec![GateNetId(10), c],
            vec![out],
        )
        .with_safety_classification(CellSafetyClassification::SafetyMechanism {
            goal_name: "BrakingSafety".to_string(),
            mechanism_name: "TmrVoting".to_string(),
        });
        netlist.add_cell(sm_cell);

        netlist.update_stats();

        // Check SM statistics
        assert_eq!(netlist.stats.total_cells, 2);
        assert_eq!(netlist.stats.functional_cell_count, 1);
        assert_eq!(netlist.stats.sm_cell_count, 1);
        assert!((netlist.stats.functional_fit - 0.1).abs() < 0.001);
        assert!((netlist.stats.sm_fit - 0.2).abs() < 0.001);
        assert_eq!(netlist.stats.sm_by_mechanism.get("TmrVoting"), Some(&1));
        assert!((netlist.stats.sm_fit_by_mechanism.get("TmrVoting").unwrap() - 0.2).abs() < 0.001);
    }

    #[test]
    fn test_nextpnr_json_export() {
        let mut netlist = GateNetlist::new("test_adder".to_string(), "ice40".to_string());

        // Create a simple netlist with LUT4 and carry cells
        let a = netlist.add_input("a".to_string());
        let b = netlist.add_input("b".to_string());
        let sum = netlist.add_output("sum".to_string());

        // Add an XOR cell (LUT4)
        let cell1 = Cell::new_comb(
            CellId(0),
            "SB_LUT4_XOR2".to_string(),
            "ice40".to_string(),
            0.2,
            "top.xor".to_string(),
            vec![a, b],
            vec![sum],
        );
        netlist.add_cell(cell1);

        // Generate JSON
        let json = netlist.to_nextpnr_json();

        // Verify JSON structure
        let parsed: serde_json::Value = serde_json::from_str(&json).expect("JSON should be valid");

        // Check top-level structure
        assert!(parsed.get("creator").is_some());
        assert!(parsed.get("modules").is_some());

        // Check module exists
        let modules = parsed.get("modules").unwrap();
        assert!(modules.get("test_adder").is_some());

        let module = modules.get("test_adder").unwrap();

        // Check cells exist
        assert!(module.get("cells").is_some());
        let cells = module.get("cells").unwrap();
        assert!(!cells.as_object().unwrap().is_empty());

        // Check ports exist
        assert!(module.get("ports").is_some());
        let ports = module.get("ports").unwrap();
        assert!(ports.get("a").is_some());
        assert!(ports.get("b").is_some());
        assert!(ports.get("sum").is_some());

        // Check input port direction
        let port_a = ports.get("a").unwrap();
        assert_eq!(port_a.get("direction").unwrap(), "input");

        // Check output port direction
        let port_sum = ports.get("sum").unwrap();
        assert_eq!(port_sum.get("direction").unwrap(), "output");

        // Check netnames exist
        assert!(module.get("netnames").is_some());
    }

    #[test]
    fn test_lut4_init_values() {
        let netlist = GateNetlist::new("test".to_string(), "ice40".to_string());

        // Test known LUT4 INIT values
        assert_eq!(netlist.compute_lut4_init("SB_LUT4_INV"), Some(0x5555));
        assert_eq!(netlist.compute_lut4_init("SB_LUT4_BUF"), Some(0xAAAA));
        assert_eq!(netlist.compute_lut4_init("SB_LUT4_AND2"), Some(0x8888));
        assert_eq!(netlist.compute_lut4_init("SB_LUT4_OR2"), Some(0xEEEE));
        assert_eq!(netlist.compute_lut4_init("SB_LUT4_XOR2"), Some(0x6666));
        assert_eq!(netlist.compute_lut4_init("SB_LUT4_NAND2"), Some(0x7777));
        assert_eq!(netlist.compute_lut4_init("SB_LUT4_NOR2"), Some(0x1111));

        // Unknown cell type should return None
        assert_eq!(netlist.compute_lut4_init("SB_CARRY"), None);
    }

    #[test]
    fn test_ice40_verilog_output() {
        let mut netlist = GateNetlist::new("test_ice40".to_string(), "ice40".to_string());

        // Create a simple netlist with iCE40 cells
        let a = netlist.add_input("a".to_string());
        let b = netlist.add_input("b".to_string());
        let sum = netlist.add_output("sum".to_string());
        let cout = netlist.add_net_with_name("cout".to_string());

        // Add a LUT4 XOR cell
        let cell1 = Cell::new_comb(
            CellId(0),
            "SB_LUT4_XOR2".to_string(),
            "ice40".to_string(),
            0.2,
            "top.xor".to_string(),
            vec![a, b],
            vec![sum],
        );
        netlist.add_cell(cell1);

        // Add a carry cell
        let cell2 = Cell::new_comb(
            CellId(1),
            "SB_CARRY".to_string(),
            "ice40".to_string(),
            0.1,
            "top.carry".to_string(),
            vec![a, b, GateNetId(0)], // Using a as cin for simplicity
            vec![cout],
        );
        netlist.add_cell(cell2);

        // Generate iCE40 Verilog
        let verilog = netlist.to_ice40_verilog();

        // Verify module declaration
        assert!(verilog.contains("module test_ice40"));

        // Verify SB_LUT4 instantiation with INIT parameter
        assert!(verilog.contains("SB_LUT4"));
        assert!(verilog.contains("LUT_INIT"));
        assert!(verilog.contains("16'h6666")); // XOR INIT value

        // Verify SB_CARRY instantiation
        assert!(verilog.contains("SB_CARRY"));
        assert!(verilog.contains(".I0("));
        assert!(verilog.contains(".I1("));
        assert!(verilog.contains(".CI("));
        assert!(verilog.contains(".CO("));

        // Verify I/O ports
        assert!(verilog.contains("input wire a"));
        assert!(verilog.contains("input wire b"));
        assert!(verilog.contains("output wire sum"));
    }
}
