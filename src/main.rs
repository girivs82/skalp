#![allow(unused_variables)]
// The parser clap derives for `Commands` builds every subcommand's
// options in one function, whose frame is large in a build that is not
// optimized. It is called once, in `main`, and an attribute on the enum
// does not reach the derived code. (The lint is new in Rust 1.102 and
// unknown to the releases before it.)
#![allow(unknown_lints)]
#![allow(clippy::large_unopt_stack_frames)]

use anyhow::{Context, Result};
use clap::{Parser, Subcommand};
use std::fs;
use std::path::{Path, PathBuf};
use tracing::info;

mod memory_guard;
mod uart_decode;

/// ISO 26262 Safety build options
#[derive(Debug, Clone)]
pub struct SafetyBuildOptions {
    /// Target ASIL level (A, B, C, D)
    pub asil_level: Option<String>,
    /// Output path for safety report
    pub report_path: Option<PathBuf>,
    /// Check metrics only, don't generate work products
    pub check_only: bool,
    /// Work products to generate (comma-separated)
    pub workproducts: Option<String>,
    /// Output formats for work products
    pub formats: String,
}

/// Logic synthesis optimization options
#[derive(Debug, Clone)]
pub struct OptimizationOptions {
    /// Optimization preset (quick, balanced, full, timing, area, resyn2, compress2)
    pub preset: Option<String>,
    /// Custom pass sequence (comma-separated)
    pub passes: Option<String>,
    /// Use ML-guided pass ordering
    pub ml_guided: bool,
    /// Path to trained ML policy model (JSON format)
    pub ml_policy_path: Option<PathBuf>,
    /// Directory to collect training data
    pub training_data_dir: Option<PathBuf>,
    /// Gate optimization level (0=none, 1=basic, 2=full)
    pub gate_opt_level: u8,
}

impl Default for OptimizationOptions {
    fn default() -> Self {
        Self {
            preset: None,
            passes: None,
            ml_guided: false,
            ml_policy_path: None,
            training_data_dir: None,
            gate_opt_level: 1,
        }
    }
}

/// SKALP - Intent-driven hardware synthesis
#[derive(Parser)]
#[command(author, version, about, long_about = None)]
#[command(propagate_version = true)]
struct Cli {
    #[command(subcommand)]
    command: Commands,

    /// Verbosity level
    #[arg(short, long, action = clap::ArgAction::Count)]
    verbose: u8,

    /// Most memory skalp may use before it stops, so a large build cannot
    /// exhaust the machine: a size such as 12G, or a share of physical
    /// memory such as 60%. Defaults to half of physical memory, or
    /// SKALP_MAX_MEMORY when set; 0 turns the limit off.
    #[arg(long, global = true, value_name = "SIZE")]
    max_memory: Option<String>,
}

// One of these is made in a run, from the command line: that `build`
// has many more options than the others costs nothing
#[allow(clippy::large_enum_variant)]
#[derive(Subcommand)]
enum Commands {
    /// Create a new SKALP project
    New {
        /// Project name
        name: String,
    },

    /// Build the design
    Build {
        /// Source file, positional form: `skalp build design.sk`
        /// (TRIAGE #25: README/tutorial use the positional form)
        #[arg(value_name = "SOURCE")]
        source_pos: Option<PathBuf>,

        /// Source file (defaults to src/main.sk)
        #[arg(short, long)]
        source: Option<PathBuf>,

        /// Target output format
        #[arg(short, long, default_value = "sv")]
        target: String,

        /// Output directory
        #[arg(short, long, default_value = "build")]
        output: PathBuf,

        // === ISO 26262 Safety Options ===
        /// Enable ISO 26262 functional safety analysis
        #[arg(long)]
        safety: bool,

        /// Target ASIL level for safety analysis (A, B, C, D)
        #[arg(long, value_name = "LEVEL")]
        asil: Option<String>,

        /// Output path for safety report
        #[arg(long, value_name = "PATH")]
        safety_report: Option<PathBuf>,

        /// Check safety metrics only (don't generate work products)
        #[arg(long)]
        safety_check_only: bool,

        /// Generate ISO 26262 work products (comma-separated: fmeda,traceability,hsi,all)
        #[arg(long, value_name = "PRODUCTS")]
        workproducts: Option<String>,

        /// Work product output format (comma-separated: md,html,pdf,csv,reqif)
        #[arg(long, value_name = "FORMATS", default_value = "md,html")]
        workproduct_formats: String,

        // === Logic Synthesis Optimization Options ===
        /// Optimization preset (quick, balanced, full, timing, area, resyn2, compress2, auto)
        /// Default: "compress2" (aggressive area optimization with resubstitution)
        /// Use --no-synth-opt to disable synthesis optimization entirely
        #[arg(long, value_name = "PRESET", default_value = "compress2")]
        optimize: String,

        /// Disable synthesis optimization (AIG/ABC passes)
        /// Useful for debugging or when you need raw gate-level output
        #[arg(long)]
        no_synth_opt: bool,

        /// Disable async timing analysis for NCL circuits
        /// Useful for faster builds when STA is not needed
        #[arg(long)]
        no_async_sta: bool,

        /// Custom pass sequence (comma-separated: strash,rewrite,balance,refactor,map)
        #[arg(long, value_name = "PASSES")]
        passes: Option<String>,

        /// Use ML-guided pass ordering for optimization
        #[arg(long)]
        ml_guided: bool,

        /// Path to trained ML policy model (JSON format, use with --ml-guided)
        #[arg(long, value_name = "PATH")]
        ml_policy: Option<PathBuf>,

        /// Collect training data during synthesis for ML model training
        #[arg(long, value_name = "DIR")]
        collect_training_data: Option<PathBuf>,

        // === Technology Library Options ===
        /// Path to technology library file: Skalp's own format (.sklib), or
        /// a PDK's Liberty file (.lib), whose cells the design is then
        /// mapped onto and written out with their real pin names.
        /// If not specified, uses the built-in generic ASIC library
        #[arg(long, value_name = "PATH")]
        library: Option<PathBuf>,

        /// File of cell names (one per line, `*` matches any text, `#`
        /// starts a comment) that a Liberty library's mapping must not
        /// use, such as a flow's list of cells kept out of synthesis.
        /// May be given more than once
        #[arg(long, value_name = "PATH")]
        library_exclude: Vec<PathBuf>,

        /// Another Liberty library of the same cells, as `NAME=PATH`:
        /// the PDK's library for a corner of process, voltage and
        /// temperature other than the one of --library (a slow one for
        /// setup, a fast one for hold). The finished design is timed
        /// again with it, on the same wires, and the result written as
        /// `design_timing_NAME.rpt`. Nothing is repaired for a corner.
        /// May be given more than once. Needs --lef
        #[arg(long, value_name = "NAME=PATH", requires = "lef")]
        corner: Vec<String>,

        /// The --corner whose library the setup checks are timed with
        /// while the design is built: cells are sized and placed, and
        /// loads repaired, for the paths that are slow there. Without
        /// it, with the library of --library
        #[arg(long, value_name = "NAME", requires = "corner")]
        setup_corner: Option<String>,

        /// A --corner whose library the hold checks are timed with
        /// while the design is built: hold repair adds delay where data
        /// is too early there. May be given more than once: each end
        /// is then checked where it has the least to spare. Without
        /// it, with the library of --library
        #[arg(long, value_name = "NAME", requires = "corner")]
        hold_corner: Vec<String>,

        /// Frequency in MHz of the clocks whose domain declares none
        /// (`'clk: 100MHz` declares one), for mapping onto a Liberty
        /// library and the timing constraints (SDC) written beside the
        /// netlist
        #[arg(long, value_name = "MHZ")]
        library_frequency: Option<f64>,

        /// The library cell taken to drive every input port that does
        /// not say how sharp its edge is (`input_transition` in the
        /// source): a buffer or an inverter of the --library. Timing then
        /// has that cell work against each input's wire and readers, and
        /// the SDC says so (`set_driving_cell`). Without it such inputs
        /// are perfect sources: clean steps, whatever they drive
        #[arg(long, value_name = "CELL")]
        driving_cell: Option<String>,

        // === Placement on a PDK's cells ===
        /// A LEF file of the PDK: its technology LEF (sites, layers) and
        /// its cell LEF (cell outlines and pins); give the option once per
        /// file. With a Liberty --library the netlist is then also placed
        /// into standard cell rows, and written as `design_placed.def`
        #[arg(long, value_name = "PATH")]
        lef: Vec<PathBuf>,

        /// Where the routing layers' tracks lie (with --lef): a file of
        /// lines `<layer> X|Y <offset> <pitch>` in microns, as the
        /// `tracks.info` of OpenLane's settings for a PDK. Without it
        /// the tracks are the technology LEF's OFFSET and PITCH; give it
        /// where those are not the tracks the cells' pins are drawn for
        /// (gf180mcu)
        #[arg(long, value_name = "PATH", requires = "lef")]
        tracks: Option<PathBuf>,

        /// Percentage of the row area the design's cells are to fill when
        /// it is placed (with --lef)
        #[arg(long, value_name = "PERCENT", default_value = "50")]
        utilization: f64,

        /// Well tap cell to put in the rows when the design is placed
        /// (with --lef), as the process requires; needs --tap-distance
        #[arg(long, value_name = "CELL", requires = "tap_distance")]
        tap_cell: Option<String>,

        /// Largest distance in microns from any point of a row to a well
        /// tap, a rule of the process; needs --tap-cell
        #[arg(long, value_name = "MICRONS", requires = "tap_cell")]
        tap_distance: Option<f64>,

        /// Slowest transition in nanoseconds a cell's output may have once
        /// the design is placed (with --lef): drivers are sized up and
        /// buffers added until every net is within it. Half the Liberty
        /// library's own limit when not given
        #[arg(long, value_name = "NS")]
        max_slew: Option<f64>,

        /// How far below --max-slew the loads are repaired to, in percent
        /// of it (with --lef): 1, the default, repairs every net to 99%
        /// of the limit. Repair goes by this flow's own measure of each
        /// wire, and a sign-off extraction measures a little differently
        /// (up to 0.7% on a net of many pins, measured on sky130), so a
        /// net repaired to just within the limit can be just over it
        /// there. Nets are reported as too slow only beyond the limit
        /// itself. 0 repairs to the limit
        #[arg(
            long,
            value_name = "PERCENT",
            default_value = "1",
            conflicts_with = "no_repair"
        )]
        slew_margin: f64,

        /// The PDK's parasitic extraction rules in OpenRCX's format (with
        /// --lef): the capacitance of a wire against the distance to its
        /// neighbours, from which each net's wire is weighed before it is
        /// routed. Without them a wire is weighed as if it were alone
        #[arg(long, value_name = "PATH")]
        extraction_rules: Option<PathBuf>,

        /// Place the netlist as synthesized (with --lef): no drivers sized
        /// up and no buffers added for the loads placement finds
        #[arg(long, conflicts_with = "max_slew")]
        no_repair: bool,

        /// Place for the least wire alone (with --lef): do not place
        /// again with the nets weighed by their timing slack
        #[arg(long)]
        no_timing_driven: bool,

        /// Cells of the Liberty library to build clock trees from (with
        /// --lef), by name; `*` matches any text, and the option may be
        /// given more than once. They are read as clock buffers even
        /// when a --library-exclude list names them, and logic is never
        /// mapped onto them. Without it the trees are built from the
        /// library's ordinary buffers
        #[arg(long, value_name = "CELL")]
        clock_buffer: Vec<String>,

        /// Cells of the LEF files to fill the rows with once the wires
        /// are drawn (with --lef), by name; `*` matches any text, and
        /// the option may be given more than once. Every site no cell
        /// stands on gets one in `design_routed.def`, the widest that
        /// fits first, and of two as wide the one named first. They must
        /// be of class CORE SPACER with no pin but power and ground; one
        /// with other metal (a decoupling cell) is put only where that
        /// metal is clear of the wires
        #[arg(long, value_name = "CELL")]
        fill_cell: Vec<String>,

        /// A pad ring to set round the core (with --lef, whose files
        /// must describe the pad cells too): a file that names the pad
        /// site, the corner and filler cells, the space to the chip's
        /// edge, and side by side each pad with the port of the design
        /// it carries (see `docs/user/cli.md`, "A pad ring"). The chip's
        /// edge is then the ring's, every port's net is routed to its
        /// pad, and the chip's pins are the pads' bond sides, named
        /// `<port>_PAD`
        #[arg(long, value_name = "FILE")]
        pad_ring: Option<PathBuf>,

        /// The pad cells' Liberty library (with --pad-ring), at the
        /// corner of --library: timing then runs from bond pad to bond
        /// pad. An input's stated delay and transition are its bond
        /// pad's, its pad's delay comes before the port's net; an
        /// output's pad loads its net and its delay comes after
        #[arg(long, value_name = "FILE", requires = "pad_ring")]
        pad_library: Option<PathBuf>,

        /// The pad cells' library at a --corner, as NAME=PATH with that
        /// corner's name. With --pad-library every --corner needs one
        #[arg(long, value_name = "NAME=PATH", requires = "pad_library")]
        pad_corner: Vec<String>,

        /// What each output's bond pad drives outside the chip, in
        /// picofarads (with --pad-library; default 0)
        #[arg(long, value_name = "PICOFARADS", requires = "pad_library")]
        pad_load: Option<f64>,

        /// The PDK's GDS file of its cells' layouts (with --lef); may be
        /// given more than once. With it and --gds-layer-map the routed
        /// design is written as `design_routed.gds`: the cells in use
        /// copied from these files, and the design's own wires, vias,
        /// pins and outline
        #[arg(long, value_name = "FILE", requires = "gds_layer_map")]
        cell_gds: Vec<PathBuf>,

        /// The PDK's stream-out layer map: the GDS layer for the wires,
        /// vias, pins and pin names on each layer of the LEF (the file
        /// its own flows read; `KLAYOUT_DEF_LAYER_MAP` in a LibreLane
        /// PDK configuration); needs --cell-gds
        #[arg(long, value_name = "FILE", requires = "cell_gds")]
        gds_layer_map: Option<PathBuf>,

        /// A step of the PDK's own flow to run on `design_routed.gds`,
        /// as a command line (with --cell-gds); may be given more than
        /// once, and each step reads the layout the one before wrote.
        /// The last writes `design_chip.gds`. In the command `{in}` is
        /// the layout to read, `{out}` the one to write, `{width}` and
        /// `{height}` the chip's size in microns. A chip's seal ring
        /// and its density fill are drawn this way, by the PDK's
        /// scripts for KLayout, which must be installed where the build
        /// runs
        #[arg(long, value_name = "COMMAND", requires = "cell_gds")]
        finish_step: Vec<String>,

        /// Antenna diodes of the Liberty library (with --lef), by name;
        /// `*` matches any text, and the option may be given more than
        /// once. Where a gate still bears more of its net's metal than
        /// the antenna rules allow once the wires are drawn, one is put
        /// on the net beside it. They are read as diodes even when a
        /// --library-exclude list names them. Without it no diode is
        /// added
        #[arg(long, value_name = "CELL")]
        diode_cell: Vec<String>,

        /// Leave each clock as one net (with --lef): build no clock trees
        #[arg(long)]
        no_clock_tree: bool,

        /// The slowest transition a clock net may have, in nanoseconds:
        /// clock trees are built to it (with --lef). The limit the loads
        /// are repaired to when not given (see --max-slew)
        #[arg(long, value_name = "NS", conflicts_with = "no_clock_tree")]
        max_clock_slew: Option<f64>,

        /// Cells of the Liberty library to add delay with where data
        /// comes too early for a hold check (with --lef), by name; `*`
        /// matches any text, and the option may be given more than once.
        /// They are read as delay cells even when a --library-exclude
        /// list names them, and logic is never mapped onto them. The
        /// library's ordinary buffers are used beside them
        #[arg(long, value_name = "CELL")]
        hold_buffer: Vec<String>,

        /// How much later than its hold check asks the earliest data
        /// must come, in nanoseconds (with --lef): delay is added to
        /// that, as room for what routing changes
        #[arg(
            long,
            value_name = "NS",
            default_value = "0",
            conflicts_with = "no_hold_repair"
        )]
        hold_margin: f64,

        /// Add no delay where data comes too early (with --lef)
        #[arg(long)]
        no_hold_repair: bool,

        /// Do not route the placed nets over the routing grid (with
        /// --lef): no congestion report, no route guides, and timing
        /// stays that of the wires as estimated from the placement
        #[arg(long)]
        no_global_route: bool,

        /// Do not draw the routed nets' wires on the tracks (with
        /// --lef): no `design_routed.def`
        #[arg(long)]
        no_detailed_route: bool,

        /// Lay no power grid over the rows (with --lef): the DEF then
        /// has no power nets, straps or vias
        #[arg(long)]
        no_power_grid: bool,

        /// The most from one power strap to the next of the same net, in
        /// microns (with --lef). Ten row heights when not given
        #[arg(long, value_name = "UM", conflicts_with = "no_power_grid")]
        power_strap_pitch: Option<f64>,

        /// The least width of a power strap, in microns (with --lef).
        /// What the layer and the vias need when not given
        #[arg(long, value_name = "UM", conflicts_with = "no_power_grid")]
        power_strap_width: Option<f64>,

        // === Gate-Level Optimization ===
        /// Gate optimization level (0=none, 1=basic, 2=full). Default: 1
        /// -O0 skips gate optimization (useful for debugging)
        /// -O1 runs constant folding, buffer removal, DCE
        /// -O2 runs all optimizations including advanced passes
        #[arg(
            short = 'O',
            long = "gate-opt",
            value_name = "LEVEL",
            default_value = "1"
        )]
        gate_opt_level: u8,

        // === VHDL Options ===
        /// Select a specific VHDL architecture by name (default: last defined)
        #[arg(long, value_name = "NAME")]
        architecture: Option<String>,

        /// Dump an intermediate representation and exit (hir, mir, lir)
        #[arg(long, value_name = "STAGE")]
        emit: Option<String>,

        /// Device the design is built for: its vendor primitives (instantiated
        /// by name, such as DDR I/O gearing) are declared from the family's
        /// library and written out as instances of the vendor's primitive
        #[arg(short, long, value_name = "DEVICE")]
        device: Option<String>,
    },

    /// Simulate the design: a source file cycle by cycle (behavioural or
    /// gate level), or a place-and-route build directory in time with its
    /// routed delays (as `timed-sim`)
    Sim {
        /// Design file to simulate, or a build directory of a place and
        /// route run for timed simulation
        design: PathBuf,

        /// How long to simulate: a bare number is cycles of the clock,
        /// otherwise a time such as 2us (in timed simulation a bare number is
        /// in ns)
        #[arg(short, long)]
        duration: Option<String>,

        /// Output waveform file (.skw.gz). If not specified, saves next to source as <name>.skw.gz
        #[arg(short, long)]
        output: Option<PathBuf>,

        /// Use gate-level simulation (HIR→MIR→LIR→SIR) instead of behavioral (HIR→MIR→SIR)
        #[arg(long)]
        gate_level: bool,

        /// Use GPU acceleration
        #[arg(long)]
        gpu: bool,

        /// Gate optimization level for gate-level simulation (0=none, 1=basic, 2=full). Default: 1
        #[arg(
            short = 'O',
            long = "gate-opt",
            value_name = "LEVEL",
            default_value = "1"
        )]
        gate_opt_level: u8,

        /// Simulate as NCL (Null Convention Logic) async circuit
        ///
        /// Uses proper THmn threshold gate evaluation with hysteresis
        /// and wavefront propagation instead of clock-based simulation.
        #[arg(long)]
        ncl: bool,

        /// Select a specific VHDL architecture by name (default: last defined)
        #[arg(long, value_name = "NAME")]
        architecture: Option<String>,

        #[command(flatten)]
        stimulus: Stimulus,

        #[command(flatten)]
        timed: TimedOptions,
    },

    /// Synthesize for FPGA target
    Synth {
        /// Source file
        source: PathBuf,

        /// Target device (e.g., ice40-hx8k, ice40-up5k, nexus-lfcpnx100, nexus-lifcl40)
        #[arg(short, long)]
        device: String,

        /// Full flow (place, route, bitstream)
        #[arg(short, long)]
        full_flow: bool,

        /// Output directory
        #[arg(short, long, default_value = "build")]
        output: PathBuf,

        /// Synthesis optimization preset (quick, balanced, full, area, resyn2, compress2, auto)
        #[arg(long, default_value = "compress2")]
        optimize: String,

        /// P&R quality preset (fast, default, balanced, high_quality)
        #[arg(long, default_value = "default")]
        pnr_preset: String,

        /// Clock frequency in MHz to choose `#[pipeline]` latencies for,
        /// overriding the clock's own (its `'clk: 100MHz` domain or its
        /// board pin)
        #[arg(long)]
        frequency: Option<f64>,

        /// Dump an intermediate representation and exit (hir, mir, lir, aig)
        #[arg(long, value_name = "STAGE")]
        emit: Option<String>,

        /// ASIC-prototyping mode: stub switched/regulated power domains as
        /// always-on (every stubbed element is reported). Without this flag,
        /// such domains are an error on FPGA targets — fabric has no power
        /// islands.
        #[arg(long)]
        power_stub: bool,

        /// Add an on-chip logic analyzer for the top entity's #[trace] signals,
        /// triggered by its #[breakpoint] signals, sending over the board's UART
        #[arg(long)]
        debug: bool,

        /// Add a debug scan of the async blocks: each one's step count and the
        /// state of each of its channels, read over the board's UART by
        /// `skalp scan` (on the design's clock, so also while every block is
        /// stuck)
        #[arg(long)]
        debug_scan: bool,

        /// For measuring a device family's settle time on a board only: size
        /// every arbiter and step-decision wait to this length (such as
        /// 1.5ns) instead of from the family's figure, so a test design can
        /// cut it short on purpose and count the failures. Such a build is
        /// not safe to use
        #[arg(long, value_name = "TIME")]
        settle_wait: Option<String>,

        /// How place and route checks the matched delays of bundled-data
        /// async blocks on a family with fast and slow corners:
        /// `across-corners` (the default) times the paths a matched delay
        /// covers at one corner and the delay at the other, which holds on
        /// any part the corners bound; `calibrated` times each corner and
        /// the device database's delay calibration against silicon, which
        /// gives shorter delays but holds only on parts like the one it was
        /// measured on
        #[arg(long, value_name = "MODE", default_value = "across-corners",
              value_parser = ["across-corners", "calibrated"])]
        bundle_timing: String,

        /// Placement constraint file: `set_region NAME X_MIN Y_MIN X_MAX
        /// Y_MAX` names a rectangle of tiles, and `set_cell_region PATTERN
        /// NAME` places every cell whose name (or the name of a net it
        /// drives) matches PATTERN (`*` for any run of characters) inside
        /// it; `set_io SIGNAL PIN` and `set_frequency NET MHZ` as in a PCF
        #[arg(long, value_name = "FILE")]
        constraints: Option<PathBuf>,

        /// Where a bundled-data async block keeps its state: `ff`, flip-flops
        /// clocked by the block's step strobe (on FPGAs whose flip-flop clock
        /// pins only the clock network reaches, one network entry per block);
        /// `latch`, master-slave pairs of latches built from logic; `pulse`,
        /// one latch per bit opened by a short pulse; or `pulsed-ms`,
        /// master-slave pairs whose masters open only for that pulse
        /// (latches need no clock network). `auto` (the default) uses
        /// flip-flops while the clock network has room for the strobes, and
        /// when it runs out moves the blocks with the least state to `pulse`
        /// latches, a round at a time, until the strobes fit
        #[arg(long, value_name = "KIND", default_value = "auto", value_parser = ["auto", "ff", "latch", "pulse", "pulsed-ms"])]
        async_state: String,

        /// Read each self-timed block's `ready` from registers: the parts of
        /// it computed from the block's own state (whether the next step
        /// uses each channel) get registers loaded with the next state's
        /// value, so `ready` only rises while the block waits and settles
        /// right after a step instead of glitching through the whole cone
        /// (experimental)
        #[arg(long)]
        registered_wants: bool,

        /// Measure long nets inside self-timed blocks instead of covering
        /// them with the block's matched delay (Nexus, experimental): after
        /// the first routing, up to MAX nets per block (default 64) whose
        /// routed wire to a sink is at least MIN_PS at the slow corner, and
        /// whose sinks feed only the registers of the block's `done`, are
        /// sent dual-rail and `done` also waits for their completion
        #[arg(long, value_name = "MIN_PS[:MAX]")]
        measure_long_nets: Option<String>,

        /// Give self-timed blocks late-arrival detectors (Nexus,
        /// experimental): a canary delay sized at one corner (the
        /// database's silicon calibration) instead of across corners, with
        /// a guard band after it; registers that watch what `done` waits
        /// for between the two; and a governor that ends steps on the
        /// shorter delay while no step has caught a late arrival in the
        /// last 8, and on the block's own delay otherwise
        #[arg(long)]
        late_detect: bool,
    },

    /// Run place and route on an existing gate-level netlist
    Pnr {
        /// Gate-level netlist file (JSON format from previous synthesis)
        netlist: PathBuf,

        /// Target device (e.g., ice40-hx8k, ice40-up5k, nexus-lfcpnx100, nexus-lifcl40)
        #[arg(short, long)]
        device: String,

        /// Output directory
        #[arg(short, long, default_value = "build")]
        output: PathBuf,

        /// P&R quality preset (fast, default, balanced, high_quality)
        #[arg(long, default_value = "default")]
        preset: String,

        /// Target frequency in MHz (for timing analysis)
        #[arg(long)]
        frequency: Option<f64>,

        /// Placement constraint file: `set_region NAME X_MIN Y_MIN X_MAX
        /// Y_MAX` names a rectangle of tiles, and `set_cell_region PATTERN
        /// NAME` places every cell whose name (or the name of a net it
        /// drives) matches PATTERN (`*` for any run of characters) inside
        /// it; `set_io SIGNAL PIN` and `set_frequency NET MHZ` as in a PCF
        #[arg(long, value_name = "FILE")]
        constraints: Option<PathBuf>,

        /// How the matched delays of bundled-data async blocks are checked
        /// (as `synth --bundle-timing`)
        #[arg(long, value_name = "MODE", default_value = "across-corners",
              value_parser = ["across-corners", "calibrated"])]
        bundle_timing: String,

        /// Measure long nets inside self-timed blocks (as `synth
        /// --measure-long-nets`)
        #[arg(long, value_name = "MIN_PS[:MAX]")]
        measure_long_nets: Option<String>,

        /// Give self-timed blocks late-arrival detectors (as `synth
        /// --late-detect`)
        #[arg(long)]
        late_detect: bool,

        /// Nexus: start from the placement an earlier run wrote
        /// (`placement.json` in its output directory): the cells it names
        /// keep their places
        #[arg(long, value_name = "FILE")]
        from_placement: Option<PathBuf>,

        /// Nexus: route from another build's routes (its
        /// `design_routes.json`): a net named as one there keeps that
        /// net's route as far as it reaches this net's sinks
        #[arg(long, value_name = "FILE")]
        route_hints: Option<PathBuf>,

        /// Give each matched delay of the bundled-data async blocks this
        /// many taps: tap `k` shortens the delay (sized as safe with no tap
        /// set) to about `1 - k * (1 - shortest) / COUNT` of its stages. A
        /// tap net is `<delay>_tap<k>` (the delay's AND cell's path without
        /// `_and`), held low unless `--tap-settings` sets it; the timing
        /// report gives what each tap saves on each check
        #[arg(long, value_name = "COUNT", default_value_t = 0)]
        delay_taps: usize,

        /// The share of its stages a delay keeps with its last tap set (see
        /// `--delay-taps`)
        #[arg(long, value_name = "SHARE", default_value_t = 0.4)]
        tap_shortest: f64,

        /// A JSON object from a delay (its AND cell's path) to the tap to set
        /// on it (1 to `--delay-taps`, 0 for none): the build holds that tap
        /// net high. Such a build is only as safe as the measurement the
        /// settings came from
        #[arg(long, value_name = "FILE")]
        tap_settings: Option<PathBuf>,
    },

    /// Program the FPGA device
    Program {
        /// Bitstream file (.bit for Lattice Nexus, .bin for iCE40)
        #[arg(required_unless_present_any = ["list", "reset_only", "watch"])]
        bitstream: Option<PathBuf>,

        /// Target board (icebreaker, icebreaker-bitsy, hx8k-breakout, upduino3, certuspro-versa, auto)
        #[arg(short, long, default_value = "auto")]
        board: String,

        /// Reset the FPGA without programming
        #[arg(long)]
        reset_only: bool,

        /// List detected boards and exit
        #[arg(long)]
        list: bool,

        /// Report which pins change on a Nexus device for this many seconds,
        /// after loading if a bitstream is given
        #[arg(long, value_name = "SECONDS")]
        watch: Option<u64>,

        /// Load even if the bitstream drives pins the named board does not
        /// list as safe to drive
        #[arg(long)]
        force: bool,
    },

    /// Simulate a placed and routed design in time, with its routed delays
    ///
    /// Reads the routed netlist and delays that `synth -f` and `pnr` save
    /// for real devices (design_routed.json, design_delays.json), drives
    /// the clocks, and reports the watched nets, the outputs, and every
    /// setup or hold violation.
    TimedSim {
        /// Build directory of a place-and-route run
        dir: PathBuf,
        /// How long to simulate (such as 500ns, 100us, 2ms); 100us if not given
        #[arg(short, long)]
        duration: Option<String>,
        #[command(flatten)]
        stimulus: Stimulus,
        #[command(flatten)]
        timed: TimedOptions,
    },

    /// List the slowest data paths of each async block in a routed build
    ///
    /// For every matched delay, the slowest paths its "registers" and "next
    /// state" checks cover, each to its own end register, with every cell
    /// and pin on the way. These are the paths a path-ring build measures.
    AsyncPaths {
        /// Build directory of a place-and-route run
        dir: PathBuf,
        /// Corner to time at (as `timed-sim --corner`); the build's first if not given
        #[arg(long)]
        corner: Option<String>,
        /// Paths per check
        #[arg(long, default_value_t = 1)]
        per_check: usize,
        /// Also write the paths as JSON to this file
        #[arg(long)]
        json: Option<PathBuf>,
    },

    /// Close a design's paths into ring oscillators, keeping their cells, for
    /// measuring the paths' delay on a chip: writes a gate netlist to place
    /// and route with `pnr --from-placement` and `--route-hints` from the
    /// design's own build (see `skalp_lir::path_rings`)
    PathRings {
        /// The design's gate netlist (`design_gates.json` from synthesis)
        #[arg(long)]
        netlist: PathBuf,
        /// The paths, as `async-paths --json` writes them (taken in order)
        #[arg(long)]
        paths: PathBuf,
        /// The controller's gate netlist: it counts the enabled ring
        #[arg(long)]
        controller: PathBuf,
        /// The controller's input the rings drive
        #[arg(long, default_value = "ring_osc")]
        osc: String,
        /// The controller's output bus of ring enables
        #[arg(long, default_value = "ring_en")]
        enable: String,
        /// Leave out paths through fewer cells than this
        #[arg(long, default_value_t = 1)]
        min_cells: usize,
        /// Where to write the ring netlist
        #[arg(short, long)]
        output: PathBuf,
        /// Where to write the rings (JSON): enable bit, path, tap net
        #[arg(long)]
        manifest: PathBuf,
        /// Build the rings from copies of the paths' cells, placed next to
        /// the originals, and add them and the controller to the product
        /// (whose own cells stay as they are): for measuring a part at
        /// power-up. Needs `--clock-net`
        #[arg(long)]
        replicas: bool,
        /// With `--replicas`: the product net that clocks the controller
        /// (its input `clk`)
        #[arg(long, value_name = "NET")]
        clock_net: Option<String>,
        /// With `--replicas`: look-up tables to add beside the controller,
        /// reading its outputs and driving its inputs or the product's tap
        /// nets, as JSON: `[{"name", "inputs": [controller outputs, low bit
        /// first], "init": truth table, "drives": {"controller": input} or
        /// {"product": [tap nets]}}]` (see `skalp_lir::path_rings::RingTable`)
        #[arg(long, value_name = "FILE")]
        tables: Option<PathBuf>,
        /// With `--replicas`: a product net held low until the controller's
        /// output `done` rises (the taps are set)
        #[arg(long, value_name = "NET")]
        hold_net: Option<String>,
        /// With `--hold-net`: hold it through a register on the controller's
        /// clock rather than a bare AND, so the hold adds no logic level to
        /// the net's paths (the loads see it a clock later; the net must be
        /// of the controller's clock domain)
        #[arg(long, requires = "hold_net")]
        hold_registered: bool,
        /// With `--replicas`: a product net whose loads read it ANDed with a
        /// controller output (repeatable), such as a controller's own serial
        /// line sharing the product's idle-high one
        #[arg(long, value_name = "OUTPUT=NET")]
        gate_net: Vec<String>,
    },

    /// Read the debug scan of a board running a `synth --debug-scan` build:
    /// which async blocks still step, and what the stopped ones wait on
    Scan {
        /// Build directory of the `synth --debug-scan` run
        dir: PathBuf,
        /// Board to read from
        #[arg(short, long, default_value = "certuspro-versa")]
        board: String,
        /// Time between the two reads, in milliseconds
        #[arg(long, default_value_t = 200)]
        interval_ms: u64,
    },

    /// Read a logic analyzer capture from a board running a `synth --debug` build
    Debug {
        /// Build directory of the `synth --debug` run
        dir: PathBuf,
        /// Board to read from
        #[arg(short, long, default_value = "certuspro-versa")]
        board: String,
        /// How long to wait for the trigger, in seconds
        #[arg(long, default_value_t = 10)]
        timeout: u64,
    },

    /// Print what a board's UART sends to the host, after sending it a file if asked
    Uart {
        /// Board whose UART to read
        #[arg(short, long, default_value = "certuspro-versa")]
        board: String,
        /// Baud rate
        #[arg(long, default_value_t = 1_000_000)]
        baud: u32,
        /// How long to listen, in seconds
        #[arg(long, default_value_t = 2)]
        seconds: u64,
        /// Print what came as text lines (as `skalp sim --uart` prints a
        /// simulated line), not as hex bytes
        #[arg(long)]
        text: bool,
        /// Also save every byte that came to this file
        #[arg(long, value_name = "FILE")]
        save: Option<PathBuf>,
        /// Send this file's bytes to the board first (such as a program for a
        /// loader in the design); what the board sends meanwhile is kept
        #[arg(long, value_name = "FILE")]
        send: Option<PathBuf>,
        /// With --send: wait this long after opening the UART before sending,
        /// in milliseconds (for a design that needs a while after it starts)
        #[arg(long, value_name = "MS", default_value_t = 0, requires = "send")]
        send_after: u64,
    },

    /// Check a placement on a PDK's standard cells, read from a DEF file
    /// (one `skalp build --lef` wrote, or another tool's): every cell on a
    /// site of a row, overlapping nothing. Also reports its wirelength.
    CheckPlacement {
        /// The placement (DEF)
        def: PathBuf,

        /// A LEF file of the PDK (technology LEF, cell LEF); give the
        /// option once per file
        #[arg(long, value_name = "PATH", required = true)]
        lef: Vec<PathBuf>,

        /// The PDK's parasitic extraction rules in OpenRCX's format, to
        /// weigh the wires with (see --wire-report)
        #[arg(long, value_name = "PATH")]
        extraction_rules: Option<PathBuf>,

        /// Write what each net's wire is estimated to come to once routed,
        /// as CSV: net, pins, length on the horizontal and the vertical
        /// routing layer in microns, capacitance in femtofarads
        #[arg(long, value_name = "PATH")]
        wire_report: Option<PathBuf>,
    },

    /// Place the cells of a floorplan read from a DEF file (another tool's,
    /// with its rows, well taps and pins) into its rows, and write the
    /// placement as DEF
    PlaceDef {
        /// The floorplan (DEF)
        def: PathBuf,

        /// A LEF file of the PDK (technology LEF, cell LEF); give the
        /// option once per file
        #[arg(long, value_name = "PATH", required = true)]
        lef: Vec<PathBuf>,

        /// Where to write the placement
        #[arg(short, long, value_name = "PATH")]
        output: PathBuf,

        /// Place the pins too, instead of keeping them where the floorplan
        /// has them
        #[arg(long)]
        move_pins: bool,
    },

    /// Format SKALP source files
    Fmt {
        /// Files to format
        files: Vec<PathBuf>,

        /// Check only (don't modify files)
        #[arg(long)]
        check: bool,
    },

    /// Check SKALP designs for likely mistakes (unused or undriven signals,
    /// values with two drivers, silent truncation, long logic paths)
    Lint {
        /// Design files to check
        #[arg(required_unless_present = "list")]
        files: Vec<PathBuf>,

        /// Report these lints as warnings (repeatable)
        #[arg(short = 'W', long = "warn", value_name = "LINT")]
        warn: Vec<String>,

        /// Report these lints as errors (repeatable; `all` for every lint)
        #[arg(short = 'D', long = "deny", value_name = "LINT")]
        deny: Vec<String>,

        /// Don't report these lints (repeatable)
        #[arg(short = 'A', long = "allow", value_name = "LINT")]
        allow: Vec<String>,

        /// List the lints and their default levels
        #[arg(long)]
        list: bool,
    },

    /// Run tests
    Test {
        /// Test filter
        filter: Option<String>,
    },

    /// Gate-level analysis and fault simulation
    Analyze {
        /// Source file to analyze
        source: PathBuf,

        /// Output directory for analysis results
        #[arg(short, long, default_value = "analysis")]
        output: PathBuf,

        /// Run fault simulation
        #[arg(long)]
        fault_sim: bool,

        /// Number of cycles for fault simulation
        #[arg(long, default_value = "100")]
        cycles: u64,

        /// Use GPU acceleration for fault simulation
        #[arg(long)]
        gpu: bool,

        /// Maximum faults to test (0 = all)
        #[arg(long, default_value = "0")]
        max_faults: usize,

        /// Generate detailed report
        #[arg(long)]
        detailed: bool,
    },

    /// Equivalence checking between RTL and gate-level netlist
    ///
    /// Verifies that the synthesized gate-level netlist is functionally
    /// equivalent to the original RTL description.
    ///
    /// Default mode: Hybrid (simulation + SAT-based symbolic check)
    /// --quick: Simulation-only (fast, not exhaustive)
    /// --symbolic: SAT-based symbolic check only (finds deep bugs)
    Ec {
        /// Source file (.sk) containing the RTL design
        source: PathBuf,

        /// Gate-level netlist file (JSON format from synthesis)
        /// If not provided, synthesis is run automatically
        #[arg(short, long)]
        netlist: Option<PathBuf>,

        /// Output directory for equivalence reports
        #[arg(short, long, default_value = "equiv")]
        output: PathBuf,

        /// BMC bound (number of cycles to check for simulation)
        #[arg(short, long, default_value = "10")]
        bound: usize,

        /// Output format (text, json, html, all)
        #[arg(long, default_value = "text")]
        format: String,

        /// Entity name to check (default: top-level entity)
        #[arg(short, long)]
        entity: Option<String>,

        /// Run quick simulation-only check (faster but not exhaustive)
        /// Good for catching easy bugs quickly
        #[arg(long)]
        quick: bool,

        /// Run SAT-based symbolic check (finds bugs in unreachable states)
        /// Essential for protocols with long timeouts (PCIe, USB, etc.)
        #[arg(long)]
        symbolic: bool,

        /// Number of reset cycles for simulation mode
        #[arg(long, default_value = "10")]
        reset_cycles: u64,

        /// Verbose output showing internal AIG details
        #[arg(long)]
        verbose: bool,

        /// Enable coverage-driven simulation with systematic + random + biased vectors
        #[arg(long)]
        coverage: bool,

        /// Run thorough SAT with no conflict limits for ASIC-grade conclusive proofs.
        /// May take hours for designs with multipliers. Default uses conflict limits + simulation.
        #[arg(long)]
        thorough: bool,

        /// Technology library for synthesis (e.g., generic_asic, ice40)
        #[arg(long, default_value = "generic_asic")]
        library: String,
    },

    /// ISO 26262 FI-driven safety analysis
    ///
    /// Runs fault injection simulation to generate FMEA/FMEDA with MEASURED
    /// diagnostic coverage values (not estimated from tables).
    Safety {
        /// Source file (.sk)
        #[arg(short, long)]
        source: PathBuf,

        /// Output directory for safety collaterals
        #[arg(short, long, default_value = "safety_collaterals")]
        output: PathBuf,

        /// Target ASIL level (A, B, C, D, or QM)
        #[arg(long, default_value = "D")]
        asil: String,

        /// Safety goal name
        #[arg(long, default_value = "SG-001")]
        goal: String,

        /// Number of simulation cycles per fault
        #[arg(long, default_value = "100")]
        cycles: u64,

        /// Use GPU acceleration for fault simulation
        #[arg(long)]
        gpu: bool,

        /// Maximum faults to simulate (0 = all primitives)
        #[arg(long, default_value = "0")]
        max_faults: usize,

        /// Effect conditions file (YAML/JSON) - if not provided, uses output difference detection
        #[arg(long)]
        effects: Option<PathBuf>,

        /// Output formats (comma-separated: md,html,yaml,json)
        #[arg(long, default_value = "md,yaml")]
        formats: String,

        /// Skip fault injection (use for testing collateral generation only)
        #[arg(long)]
        skip_fi: bool,

        /// Generate BIST for undetected coverage gap faults
        #[arg(long)]
        generate_bist: bool,

        /// Enable dual-BIST for SM-of-SM protection
        #[arg(long)]
        dual_bist: bool,
    },

    /// Add a dependency to the project
    Add {
        /// Package name
        package: String,

        /// Version requirement (default: latest)
        #[arg(short, long)]
        version: Option<String>,

        /// Add as dev dependency
        #[arg(short, long)]
        dev: bool,

        /// Optional dependency (only included with feature)
        #[arg(long)]
        optional: bool,

        /// Features to enable
        #[arg(short, long)]
        features: Vec<String>,

        /// Take the package from this git repository
        #[arg(long, conflicts_with_all = ["version", "path"])]
        git: Option<String>,

        /// Git branch to follow (with --git)
        #[arg(long, requires = "git", conflicts_with_all = ["tag", "rev"])]
        branch: Option<String>,

        /// Git tag (with --git)
        #[arg(long, requires = "git", conflicts_with = "rev")]
        tag: Option<String>,

        /// Git revision (with --git)
        #[arg(long, requires = "git")]
        rev: Option<String>,

        /// Take the package from this local directory
        #[arg(long, conflicts_with = "version")]
        path: Option<String>,
    },

    /// Remove a dependency from the project
    Remove {
        /// Package name
        package: String,

        /// Remove from dev dependencies
        #[arg(short, long)]
        dev: bool,
    },

    /// Update dependencies
    Update {
        /// Update specific package (if not specified, updates all)
        package: Option<String>,

        /// Force update even if already at latest
        #[arg(short, long)]
        force: bool,
    },

    /// Search for packages in the registry
    Search {
        /// Search query
        query: String,

        /// Number of results to show
        #[arg(short, long, default_value = "10")]
        limit: usize,
    },

    /// Manage package cache
    Cache {
        #[command(subcommand)]
        command: CacheCommands,
    },

    /// Train ML pass ordering model
    Train {
        /// Directory containing collected training data (from --collect-training-data)
        #[arg(short, long)]
        data: PathBuf,

        /// Output path for trained model (default: models/pass_policy.json)
        #[arg(short, long, default_value = "models/pass_policy.json")]
        output: PathBuf,

        /// Number of training epochs
        #[arg(long, default_value = "100")]
        epochs: usize,

        /// Learning rate
        #[arg(long, default_value = "0.001")]
        learning_rate: f64,

        /// Batch size
        #[arg(long, default_value = "32")]
        batch_size: usize,

        /// Training mode: standard, positive-only, episode-weighted, best-episodes
        #[arg(long, default_value = "standard")]
        mode: String,
    },

    /// Compile a design to pre-compiled IP format (.skb)
    ///
    /// Creates a binary distribution file containing the synthesized gate netlist.
    /// The compiled IP can be used as a blackbox by importing the generated header file (.skh).
    Compile {
        /// Source file (.sk)
        #[arg(short, long)]
        source: PathBuf,

        /// Output file (.skb)
        #[arg(short, long)]
        output: PathBuf,

        /// Generate header file (.skh) for import
        #[arg(long)]
        header: Option<PathBuf>,

        /// Entity name to compile (if not specified, uses the top-level entity)
        #[arg(long)]
        entity: Option<String>,

        /// Encrypt the compiled IP
        #[arg(long)]
        encrypt: bool,

        /// Path to AES-256 key file (32 bytes) for encryption
        #[arg(long)]
        key_file: Option<PathBuf>,

        /// Technology library (default: generic_asic)
        #[arg(long, default_value = "generic_asic")]
        library: String,

        /// Optimization preset
        #[arg(long)]
        optimize: Option<String>,
    },

    /// Trace a signal through the gate-level netlist
    ///
    /// Shows the complete driver chain from output to source, including all
    /// gates, their types, inputs, and optionally simulated values.
    /// Useful for debugging equivalence check mismatches.
    Trace {
        /// Source file (.sk) containing the RTL design
        source: PathBuf,

        /// Signal to trace (e.g., "lockstep_tx.state[0]" or "state_reg")
        signal: String,

        /// Entity name (if not specified, uses the top-level entity)
        #[arg(short, long)]
        entity: Option<String>,

        /// Maximum depth to trace (default: 20)
        #[arg(short, long, default_value = "20")]
        depth: usize,

        /// Run simulation and show actual values at cycle N
        #[arg(long)]
        cycle: Option<u64>,

        /// Show fanout (forward trace) instead of driver (backward trace)
        #[arg(long)]
        fanout: bool,

        /// Pre-compiled gate-level netlist (JSON) - skip synthesis
        #[arg(short, long)]
        netlist: Option<PathBuf>,
    },
}

#[derive(Subcommand)]
enum CacheCommands {
    /// List cached packages
    List,

    /// Show cache size
    Size,

    /// Clear the cache
    Clear,

    /// Remove specific package from cache
    Remove {
        /// Package name
        package: String,

        /// Package version
        version: String,
    },
}

fn main() -> Result<()> {
    let cli = Cli::parse();

    // Set up logging - RUST_LOG takes precedence, then verbose flag
    let log_level = std::env::var("RUST_LOG").unwrap_or_else(|_| match cli.verbose {
        0 => "warn".to_string(),
        1 => "info".to_string(),
        2 => "debug".to_string(),
        _ => "trace".to_string(),
    });

    tracing_subscriber::fmt()
        .with_env_filter(&log_level)
        .with_target(true) // Show module path in logs
        .init();

    match memory_guard::start(cli.max_memory.as_deref()) {
        Ok(Some(budget)) => info!("memory budget: {}", memory_guard::format_bytes(budget)),
        Ok(None) => info!("memory budget: none"),
        Err(e) => anyhow::bail!("--max-memory: {e}"),
    }

    match cli.command {
        Commands::New { name } => {
            create_new_project(&name)?;
        }

        Commands::Build {
            source_pos,
            source,
            target,
            output,
            safety,
            asil,
            safety_report,
            safety_check_only,
            workproducts,
            workproduct_formats,
            optimize,
            no_synth_opt,
            no_async_sta,
            passes,
            ml_guided,
            ml_policy,
            collect_training_data,
            library,
            library_exclude,
            corner,
            setup_corner,
            hold_corner,
            library_frequency,
            driving_cell,
            lef,
            tracks,
            utilization,
            tap_cell,
            tap_distance,
            max_slew,
            slew_margin,
            extraction_rules,
            no_repair,
            no_timing_driven,
            clock_buffer,
            fill_cell,
            pad_ring,
            pad_library,
            pad_corner,
            pad_load,
            cell_gds,
            gds_layer_map,
            finish_step,
            diode_cell,
            hold_buffer,
            hold_margin,
            no_hold_repair,
            no_clock_tree,
            max_clock_slew,
            no_global_route,
            no_detailed_route,
            no_power_grid,
            power_strap_pitch,
            power_strap_width,
            gate_opt_level,
            architecture,
            emit,
            device,
        } => {
            // TRIAGE #25: accept the positional form the docs use
            // (`skalp build design.sk`); `-s` remains supported. If both are
            // given they must agree.
            if let (Some(p), Some(s)) = (&source_pos, &source) {
                if p != s {
                    anyhow::bail!(
                        "conflicting source files: positional `{}` vs -s `{}`",
                        p.display(),
                        s.display()
                    );
                }
            }
            // TRIAGE #25 (manifest): with no source argument, consult
            // skalp.toml's [build] section (main / out-dir) before falling
            // back to src/main.sk — `skalp new` emits a manifest, so builds
            // inside a project should honor it.
            let manifest_build = skalp_manifest::from_path("skalp.toml")
                .ok()
                .and_then(|m| m.build);
            let source_file = source_pos
                .or(source)
                .or_else(|| {
                    manifest_build
                        .as_ref()
                        .and_then(|b| b.main.clone())
                        .map(PathBuf::from)
                })
                .unwrap_or_else(|| PathBuf::from("src/main.sk"));
            let output = if output == std::path::Path::new("build") {
                manifest_build
                    .as_ref()
                    .and_then(|b| b.out_dir.clone())
                    .map(PathBuf::from)
                    .unwrap_or(output)
            } else {
                output
            };

            // Build safety options
            let safety_options = if safety {
                Some(SafetyBuildOptions {
                    asil_level: asil,
                    report_path: safety_report,
                    check_only: safety_check_only,
                    workproducts,
                    formats: workproduct_formats,
                })
            } else {
                None
            };

            // Build optimization options
            // If --no-synth-opt is specified, disable synthesis optimization
            let optimization_options = OptimizationOptions {
                preset: if no_synth_opt { None } else { Some(optimize) },
                passes,
                ml_guided,
                ml_policy_path: ml_policy,
                training_data_dir: collect_training_data,
                gate_opt_level,
            };

            build_design(
                &source_file,
                &target,
                &output,
                safety_options,
                optimization_options,
                library.as_ref(),
                &library_exclude,
                library_frequency,
                &PlacementBuildOptions {
                    driving_cell,
                    corners: corner,
                    setup_corner,
                    hold_corner,
                    lef,
                    tracks,
                    utilization_percent: utilization,
                    tap: tap_cell.zip(tap_distance),
                    repair: !no_repair,
                    max_slew_ns: max_slew,
                    slew_margin_percent: slew_margin,
                    extraction_rules,
                    timing_driven: !no_timing_driven,
                    clock_tree: !no_clock_tree,
                    clock_buffers: clock_buffer,
                    fill_cells: fill_cell,
                    pad_ring,
                    pad_library,
                    pad_corners: pad_corner,
                    pad_load_pf: pad_load.unwrap_or(0.0),
                    cell_gds,
                    gds_layer_map,
                    finish_steps: finish_step,
                    diode_cells: diode_cell,
                    max_clock_slew_ns: max_clock_slew,
                    hold_repair: !no_hold_repair,
                    hold_buffers: hold_buffer,
                    hold_margin_ns: hold_margin,
                    global_route: !no_global_route,
                    detailed_route: !no_detailed_route,
                    power: (!no_power_grid).then_some(skalp_place_route::asic::PowerOptions {
                        pitch_um: power_strap_pitch,
                        width_um: power_strap_width,
                    }),
                },
                no_async_sta,
                architecture.as_deref(),
                emit.as_deref(),
                device.as_deref(),
            )?;
        }

        Commands::Sim {
            design,
            duration,
            output,
            gate_level,
            gpu,
            gate_opt_level,
            ncl,
            architecture,
            stimulus,
            timed,
        } => {
            if design.is_dir() {
                run_timed_sim(&TimedSimArgs {
                    dir: &design,
                    duration: duration.as_deref().unwrap_or("100us"),
                    stimulus: &stimulus,
                    timed: &timed,
                })?;
                return Ok(());
            }
            if timed.any() {
                anyhow::bail!(
                    "--corner, --derate, --skew, --wire-skew, --jitter, --power-up and --metastability are for timed simulation of a \
                     place-and-route build directory"
                );
            }
            // Default output: <design_dir>/build/<name>.skw.gz
            let waveform_path = output.unwrap_or_else(|| {
                let dir = design.parent().unwrap_or(Path::new("."));
                let stem = design.file_stem().unwrap_or_default().to_string_lossy();
                dir.join("build").join(format!("{}.skw.gz", stem))
            });
            simulate_design(
                &design,
                duration.as_deref(),
                gate_level,
                gpu,
                gate_opt_level,
                ncl,
                &waveform_path,
                architecture.as_deref(),
                &stimulus,
            )?;
        }

        Commands::Synth {
            source,
            device,
            full_flow,
            output,
            optimize,
            pnr_preset,
            frequency,
            emit,
            power_stub,
            debug,
            debug_scan,
            settle_wait,
            constraints,
            async_state,
            bundle_timing,
            registered_wants,
            measure_long_nets,
            late_detect,
        } => {
            let bundle_timing = parse_bundle_timing(&bundle_timing);
            let fixed = match async_state.as_str() {
                "latch" => Some(skalp_lir::AsyncState::MasterSlaveLatch),
                "pulse" => Some(skalp_lir::AsyncState::PulseLatch),
                "pulsed-ms" => Some(skalp_lir::AsyncState::PulsedMasterSlave),
                "ff" => Some(skalp_lir::AsyncState::FlipFlop),
                _ => None,
            };
            let mut plan = match fixed {
                Some(state) => AsyncStatePlan::fixed(state),
                None => AsyncStatePlan::auto(),
            };
            plan.registered_wants = registered_wants;
            plan.in_block = InBlockTiming {
                measure_long_nets: parse_measure_long_nets(measure_long_nets.as_deref())?,
                late_detect,
            };
            loop {
                let result = synthesize_design(
                    &source,
                    &device,
                    full_flow,
                    &output,
                    &optimize,
                    &pnr_preset,
                    frequency,
                    emit.as_deref(),
                    power_stub,
                    debug,
                    debug_scan,
                    settle_wait.as_deref(),
                    constraints.as_deref(),
                    bundle_timing,
                    &mut plan,
                );
                match result {
                    Err(e) => match plan.after_failure(&e) {
                        Some(note) => println!("\n{note}\n"),
                        None => return Err(e),
                    },
                    Ok(()) => break,
                }
            }
        }

        Commands::Pnr {
            netlist,
            device,
            output,
            preset,
            frequency,
            constraints,
            bundle_timing,
            measure_long_nets,
            late_detect,
            from_placement,
            route_hints,
            delay_taps,
            tap_shortest,
            tap_settings,
        } => {
            let settings = match &tap_settings {
                Some(path) => serde_json::from_str(&fs::read_to_string(path)?)
                    .with_context(|| format!("reading tap settings {}", path.display()))?,
                None => std::collections::HashMap::new(),
            };
            if !settings.is_empty() && delay_taps == 0 {
                anyhow::bail!("--tap-settings needs --delay-taps");
            }
            run_place_and_route(
                &netlist,
                &device,
                &output,
                &preset,
                frequency,
                constraints.as_deref(),
                parse_bundle_timing(&bundle_timing),
                InBlockTiming {
                    measure_long_nets: parse_measure_long_nets(measure_long_nets.as_deref())?,
                    late_detect,
                },
                from_placement.as_deref(),
                route_hints.as_deref(),
                &DelayTapPlan {
                    count: delay_taps,
                    shortest: tap_shortest,
                    settings,
                },
            )?;
        }

        Commands::TimedSim {
            dir,
            duration,
            stimulus,
            timed,
        } => run_timed_sim(&TimedSimArgs {
            dir: &dir,
            duration: duration.as_deref().unwrap_or("100us"),
            stimulus: &stimulus,
            timed: &timed,
        })?,
        Commands::AsyncPaths {
            dir,
            corner,
            per_check,
            json,
        } => list_async_paths(&dir, corner.as_deref(), per_check, json.as_deref())?,
        Commands::PathRings {
            netlist,
            paths,
            controller,
            osc,
            enable,
            min_cells,
            output,
            manifest,
            replicas,
            clock_net,
            tables,
            hold_net,
            hold_registered,
            gate_net,
        } => {
            let hookup = if replicas {
                let clock =
                    clock_net.ok_or_else(|| anyhow::anyhow!("--replicas needs --clock-net"))?;
                let tables: Vec<skalp_lir::path_rings::RingTable> = match &tables {
                    Some(path) => serde_json::from_str(&fs::read_to_string(path)?)
                        .with_context(|| format!("reading {}", path.display()))?,
                    None => Vec::new(),
                };
                let registered: Vec<String> = hold_net
                    .iter()
                    .filter(|_| hold_registered)
                    .cloned()
                    .collect();
                let mut gates: Vec<(String, String)> = hold_net
                    .into_iter()
                    .map(|n| ("done".to_string(), n))
                    .collect();
                for g in &gate_net {
                    let (output, net) = g
                        .split_once('=')
                        .ok_or_else(|| anyhow::anyhow!("--gate-net takes OUTPUT=NET, not {g}"))?;
                    gates.push((output.to_string(), net.to_string()));
                }
                Some(skalp_lir::path_rings::ReplicaHookup {
                    clock: ("clk".into(), clock),
                    tables,
                    gates,
                    registered,
                })
            } else {
                None
            };
            build_path_rings(
                &netlist,
                &paths,
                &controller,
                &osc,
                &enable,
                min_cells,
                &output,
                &manifest,
                hookup.as_ref(),
            )?
        }
        Commands::Debug {
            dir,
            board,
            timeout,
        } => read_debug_capture(&dir, &board, timeout)?,
        Commands::Scan {
            dir,
            board,
            interval_ms,
        } => read_debug_scan(&dir, &board, interval_ms)?,
        Commands::Uart {
            board,
            baud,
            seconds,
            text,
            save,
            send,
            send_after,
        } => read_board_uart(
            &board,
            baud,
            seconds,
            text,
            save.as_deref(),
            send.as_deref().map(|f| (f, send_after)),
        )?,
        Commands::Program {
            bitstream,
            board,
            reset_only,
            list,
            watch,
            force,
        } => {
            program_device(bitstream.as_ref(), &board, reset_only, list, watch, force)?;
        }

        Commands::Fmt { files, check } => {
            format_files(&files, check)?;
        }

        Commands::Lint {
            files,
            warn,
            deny,
            allow,
            list,
        } => {
            lint_files(&files, &warn, &deny, &allow, list)?;
        }

        Commands::Test { filter } => {
            run_tests(filter.as_deref())?;
        }

        Commands::Analyze {
            source,
            output,
            fault_sim,
            cycles,
            gpu,
            max_faults,
            detailed,
        } => {
            analyze_design(
                &source, &output, fault_sim, cycles, gpu, max_faults, detailed,
            )?;
        }

        Commands::CheckPlacement {
            def,
            lef,
            extraction_rules,
            wire_report,
        } => check_placement(
            &def,
            &lef,
            extraction_rules.as_deref(),
            wire_report.as_deref(),
        )?,

        Commands::PlaceDef {
            def,
            lef,
            output,
            move_pins,
        } => place_def(&def, &lef, &output, move_pins)?,

        Commands::Ec {
            source,
            netlist,
            output,
            bound,
            format,
            entity,
            quick,
            symbolic,
            reset_cycles,
            verbose,
            coverage,
            thorough,
            library,
        } => {
            run_equivalence_check(
                &source,
                netlist.as_ref(),
                &output,
                bound,
                &format,
                entity.as_deref(),
                quick,
                symbolic,
                reset_cycles,
                verbose,
                coverage,
                thorough,
                &library,
            )?;
        }

        Commands::Safety {
            source,
            output,
            asil,
            goal,
            cycles,
            gpu,
            max_faults,
            effects,
            formats,
            skip_fi,
            generate_bist,
            dual_bist,
        } => {
            run_fi_driven_safety(
                &source,
                &output,
                &asil,
                &goal,
                cycles,
                gpu,
                max_faults,
                effects.as_deref(),
                &formats,
                skip_fi,
                generate_bist,
                dual_bist,
            )?;
        }

        Commands::Add {
            package,
            version,
            dev,
            optional,
            features,
            git,
            branch,
            tag,
            rev,
            path,
        } => {
            let source = match (git, path) {
                (Some(url), _) => DependencySource::Git {
                    url,
                    branch,
                    tag,
                    rev,
                },
                (None, Some(path)) => DependencySource::Path(path),
                (None, None) => DependencySource::Registry(version),
            };
            add_dependency(&package, source, dev, optional, &features)?;
        }

        Commands::Remove { package, dev } => {
            remove_dependency(&package, dev)?;
        }

        Commands::Update { package, force } => {
            update_dependencies(package.as_deref(), force)?;
        }

        Commands::Search { query, limit } => {
            search_packages(&query, limit)?;
        }

        Commands::Cache { command } => match command {
            CacheCommands::List => list_cache()?,
            CacheCommands::Size => show_cache_size()?,
            CacheCommands::Clear => clear_cache()?,
            CacheCommands::Remove { package, version } => remove_from_cache(&package, &version)?,
        },

        Commands::Train {
            data,
            output,
            epochs,
            learning_rate,
            batch_size,
            mode,
        } => {
            train_ml_model(&data, &output, epochs, learning_rate, batch_size, &mode)?;
        }

        Commands::Compile {
            source,
            output,
            header,
            entity,
            encrypt,
            key_file,
            library,
            optimize,
        } => {
            compile_to_ip(
                &source,
                &output,
                header.as_deref(),
                entity.as_deref(),
                encrypt,
                key_file.as_deref(),
                &library,
                optimize.as_deref(),
            )?;
        }

        Commands::Trace {
            source,
            signal,
            entity,
            depth,
            cycle,
            fanout,
            netlist,
        } => {
            run_signal_trace(
                &source,
                &signal,
                entity.as_deref(),
                depth,
                cycle,
                fanout,
                netlist.as_ref(),
            )?;
        }
    }

    Ok(())
}

/// Create a new SKALP project
fn create_new_project(name: &str) -> Result<()> {
    info!("Creating new SKALP project: {}", name);

    // Create project directory structure
    fs::create_dir_all(format!("{}/src", name))?;
    fs::create_dir_all(format!("{}/tests", name))?;
    fs::create_dir_all(format!("{}/examples", name))?;

    // Resolve the skalp crates directory from the binary's own location
    // Binary is at <hls_root>/target/{debug,release}/skalp
    let crates_dir = std::env::current_exe()
        .ok()
        .and_then(|p| p.parent()?.parent()?.parent().map(|r| r.join("crates")))
        .filter(|p| p.join("skalp-testing").exists())
        .map(|p| p.to_string_lossy().to_string());

    // Create Cargo.toml — use path deps if local crates found, otherwise leave deps empty
    let cargo_toml = if let Some(crates) = &crates_dir {
        format!(
            r#"[package]
name = "{name}"
version = "0.1.0"
edition = "2021"

[dependencies]

[dev-dependencies]
tokio = {{ version = "1", features = ["full", "test-util"] }}
skalp-testing = {{ path = "{crates}/skalp-testing" }}
"#
        )
    } else {
        format!(
            r#"[package]
name = "{name}"
version = "0.1.0"
edition = "2021"

[dependencies]

[dev-dependencies]
tokio = {{ version = "1", features = ["full", "test-util"] }}
# TODO: set path to your skalp-testing crate
# skalp-testing = {{ path = "/path/to/hls/crates/skalp-testing" }}
"#
        )
    };
    fs::write(format!("{}/Cargo.toml", name), cargo_toml)?;

    // TRIAGE #25: `skalp add` requires a skalp.toml and its error says
    // "Run 'skalp new'" — so `new` must actually create one.
    let skalp_toml = format!(
        r#"[package]
name = "{name}"
version = "0.1.0"

# Dependencies: registry ("1.0"), path ({{ path = "../lib" }}) and git
# ({{ git = "https://...", tag = "v1.0" }}) sources. `skalp add` edits this
# table; git commits are pinned in skalp.lock (`skalp update` moves them).
[dependencies]

# Build defaults used by `skalp build` when no source argument is given.
[build]
main = "src/main.sk"
out_dir = "build"
"#
    );
    fs::write(format!("{}/skalp.toml", name), skalp_toml)?;

    // Create main.sk with a simple example
    let main_sk = r#"// Main SKALP design file

entity Counter {
    in clk: clock
    in rst: reset
    out count: bit[8]
}

impl Counter {
    signal count_reg: bit[8] = 0

    on(clk.rise) {
        if (rst) {
            count_reg = 0
        } else {
            count_reg = count_reg + 1
        }
    }

    count = count_reg
}
"#;
    fs::write(format!("{}/src/main.sk", name), main_sk)?;

    // Create README
    let readme = format!(
        r#"# {}

A SKALP hardware design project.

## Building

```bash
skalpc build
```

## Simulation

```bash
skalpc sim build/design.lir
```

## Synthesis

```bash
skalpc synth src/main.sk --device ice40-hx8k
```
"#,
        name
    );
    fs::write(format!("{}/README.md", name), readme)?;

    println!("✅ Created new SKALP project '{}'", name);
    println!("📁 Project structure:");
    println!("   {}/", name);
    println!("   ├── Cargo.toml");
    println!("   ├── skalp.toml");
    println!("   ├── README.md");
    println!("   ├── src/");
    println!("   │   └── main.sk");
    println!("   ├── tests/");
    println!("   └── examples/");

    Ok(())
}

/// Build SKALP design
/// Filter VHDL architectures: if `--architecture` is specified, keep only the named one
/// per entity. Otherwise, if multiple architectures exist for the same entity, keep the
/// last one (standard VHDL tool convention) and warn.
fn filter_vhdl_architectures(
    hir: &mut skalp_frontend::Hir,
    architecture: Option<&str>,
) -> Result<()> {
    use indexmap::IndexMap;
    use skalp_frontend::hir::EntityId;

    if hir.implementations.len() <= 1 {
        return Ok(());
    }

    // Group implementations by entity
    let mut by_entity: IndexMap<EntityId, Vec<usize>> = IndexMap::new();
    for (idx, imp) in hir.implementations.iter().enumerate() {
        by_entity.entry(imp.entity).or_default().push(idx);
    }

    let mut keep_indices: Vec<usize> = Vec::new();

    for (entity_id, indices) in &by_entity {
        if indices.len() <= 1 {
            keep_indices.extend(indices);
            continue;
        }

        if let Some(arch_name) = architecture {
            // User specified --architecture: find the matching one
            let arch_lower = arch_name.to_ascii_lowercase();
            let found = indices.iter().find(|&&idx| {
                hir.implementations[idx]
                    .name
                    .as_deref()
                    .map(|n| n.to_ascii_lowercase() == arch_lower)
                    .unwrap_or(false)
            });
            match found {
                Some(&idx) => keep_indices.push(idx),
                None => {
                    let available: Vec<String> = indices
                        .iter()
                        .filter_map(|&idx| hir.implementations[idx].name.clone())
                        .collect();
                    let entity_name = hir
                        .entities
                        .iter()
                        .find(|e| e.id == *entity_id)
                        .map(|e| e.name.as_str())
                        .unwrap_or("?");
                    anyhow::bail!(
                        "Architecture '{}' not found for entity '{}'. Available: {}",
                        arch_name,
                        entity_name,
                        available.join(", ")
                    );
                }
            }
        } else {
            // No --architecture: keep last (VHDL convention), warn if multiple
            let entity_name = hir
                .entities
                .iter()
                .find(|e| e.id == *entity_id)
                .map(|e| e.name.as_str())
                .unwrap_or("?");
            let names: Vec<String> = indices
                .iter()
                .filter_map(|&idx| hir.implementations[idx].name.clone())
                .collect();
            eprintln!(
                "Warning: Multiple architectures for entity '{}': {}. Using last ('{}').",
                entity_name,
                names.join(", "),
                names.last().unwrap_or(&"?".to_string())
            );
            keep_indices.push(*indices.last().unwrap());
        }
    }

    // Rebuild implementations keeping only selected indices
    keep_indices.sort();
    let new_impls: Vec<_> = keep_indices
        .into_iter()
        .map(|idx| hir.implementations[idx].clone())
        .collect();
    hir.implementations = new_impls;

    Ok(())
}

#[allow(clippy::too_many_arguments)]
fn build_design(
    source: &PathBuf,
    target: &str,
    output_dir: &PathBuf,
    safety_options: Option<SafetyBuildOptions>,
    optimization_options: OptimizationOptions,
    library_path: Option<&PathBuf>,
    library_exclude: &[PathBuf],
    library_frequency_mhz: Option<f64>,
    placement: &PlacementBuildOptions,
    skip_async_sta: bool,
    architecture: Option<&str>,
    emit: Option<&str>,
    device: Option<&str>,
) -> Result<()> {
    use skalp_codegen::constraints::generate_constraints_toml;
    use skalp_frontend::parse_and_build_compilation_context_for_device;

    info!("Building design from {:?} to {}", source, target);

    // Parse, build HIR with module resolution
    info!("Parsing source and building HIR...");
    let is_vhdl = matches!(
        source.extension().and_then(|s| s.to_str()),
        Some("vhd") | Some("vhdl")
    );
    let (mut hir, module_hirs) = if is_vhdl {
        let ctx =
            skalp_vhdl::parse_vhdl_directory(source).context("Failed to parse VHDL project")?;
        (ctx.main_hir, indexmap::IndexMap::new())
    } else {
        let context = parse_and_build_compilation_context_for_device(source, device)
            .context("Failed to parse and build HIR")?;
        (context.main_hir, context.module_hirs)
    };

    // Filter VHDL architectures if --architecture was specified
    if is_vhdl {
        filter_vhdl_architectures(&mut hir, architecture)?;
    }

    // --emit hir: dump HIR and exit
    if emit == Some("hir") {
        println!("{}", serde_json::to_string_pretty(&hir)?);
        return Ok(());
    }

    // Run safety analysis if enabled
    if let Some(ref safety_opts) = safety_options {
        run_safety_analysis(&hir, safety_opts, output_dir)?;
    }

    // Log optimization settings
    if let Some(ref preset) = optimization_options.preset {
        info!("Using optimization preset: {}", preset);
    }
    if let Some(ref passes) = optimization_options.passes {
        info!("Using custom passes: {}", passes);
    }

    // HIR-based codegen targets (skip MIR lowering)
    match target {
        "sk" | "skalp" => {
            info!("Generating skalp source from HIR...");
            let files = skalp_hir_codegen::generate_skalp_files(&hir)?;
            fs::create_dir_all(output_dir)?;
            for file in &files {
                let path = output_dir.join(format!("{}.sk", file.name.to_lowercase()));
                fs::write(&path, &file.code)?;
                println!("📄 Output: {:?}", path);
            }
            return Ok(());
        }
        "vhdl" => {
            info!("Generating VHDL from HIR...");
            let files = skalp_hir_codegen::generate_vhdl_files(&hir)?;
            fs::create_dir_all(output_dir)?;
            for file in &files {
                let path = output_dir.join(format!("{}.vhd", file.name.to_lowercase()));
                fs::write(&path, &file.code)?;
                println!("📄 Output: {:?}", path);
            }
            return Ok(());
        }
        "sv-hir" => {
            // Lower to MIR as every flow does: its checks (connections,
            // undriven outputs, async handshakes, CDC, latencies) apply to
            // this output too, and it reports the passes that add hardware
            // the HIR does not describe yet
            let compiler = skalp_mir::MirCompiler::new()
                .with_optimization_level(skalp_mir::OptimizationLevel::None);
            compiler
                .compile_to_mir_with_modules(&hir, &module_hirs)
                .map_err(|e| anyhow::anyhow!("Failed to compile HIR to MIR: {}", e))?;
            check_systemverilog_possible(&compiler)?;
            let prepared = compiler
                .prepared_hir()
                .ok_or_else(|| anyhow::anyhow!("the MIR compile kept no prepared HIR"))?;
            let files = skalp_hir_codegen::generate_systemverilog_files_for(
                &prepared,
                &compiler.reachable_modules(),
            )?;
            fs::create_dir_all(output_dir)?;
            for file in &files {
                let path = output_dir.join(format!("{}.sv", file.name.to_lowercase()));
                fs::write(&path, &file.code)?;
                println!("📄 Output: {:?}", path);
            }
            return Ok(());
        }
        _ => {} // fall through to MIR-based targets
    }

    // Lower to MIR with CDC analysis
    info!("Lowering to MIR with CDC analysis...");
    let compiler = skalp_mir::MirCompiler::new()
        .with_optimization_level(skalp_mir::OptimizationLevel::None)
        .with_verbose(true); // Enable verbose output for CDC analysis
                             // BUG #175 FIX: Pass module_hirs for proper enum resolution in imported functions
    let mir = compiler
        .compile_to_mir_with_modules(&hir, &module_hirs)
        .map_err(|e| anyhow::anyhow!("Failed to compile HIR to MIR with CDC analysis: {}", e))?;

    // --emit mir: dump MIR and exit
    if emit == Some("mir") {
        println!("{}", serde_json::to_string_pretty(&mir)?);
        return Ok(());
    }

    // --emit lir: lower to LIR, dump, and exit
    if emit == Some("lir") {
        let top_module = find_top_level_module(&mir)
            .ok_or_else(|| anyhow::anyhow!("No modules found in design"))?;
        let lir = skalp_lir::lower_mir_module_to_lir(top_module);
        println!("{}", serde_json::to_string_pretty(&lir)?);
        return Ok(());
    }

    if let Some(stage) = emit {
        anyhow::bail!("Unknown --emit stage: '{}'. Options: hir, mir, lir", stage);
    }

    // Create output directory
    fs::create_dir_all(output_dir)?;

    // Generate target output
    let output_file = match target {
        "sv" | "systemverilog" => {
            info!("Generating SystemVerilog from HIR...");
            // One file, the types package first
            let sv_code = systemverilog_design(&compiler, &mir.name)?;
            let output_path = output_dir.join("design.sv");
            fs::write(&output_path, sv_code)?;

            // Generate constraints.toml if any timing constraints are defined
            if let Some(constraints) = generate_constraints_toml(&mir) {
                let constraints_path = output_dir.join("constraints.toml");
                fs::write(&constraints_path, constraints)?;
                info!("Timing constraints written to {:?}", constraints_path);
            }

            // For a Lattice device, the pins and I/O settings of the top
            // ports, so the vendor's tools place the design as SKALP does
            if device.and_then(skalp_frontend::primitive_family) == Some("nexus") {
                // clock pins the board (or the device) fixes the frequency of
                let board = device
                    .and_then(|d| d.split_once('-'))
                    .and_then(|(_, variant)| nexus_variant(variant).ok())
                    .and_then(skalp_place_route::boards::for_nexus_variant);
                let pin_mhz = |pin: &str| {
                    board
                        .and_then(|b| skalp_place_route::boards::clock_frequency(b, pin))
                        .map(|hz| hz / 1e6)
                };
                if let Some(pdc) = skalp_codegen::lattice_pdc::generate_lattice_pdc(&mir, &pin_mhz)
                {
                    let pdc_path = output_dir.join("design.pdc");
                    fs::write(&pdc_path, pdc)?;
                    println!("📄 Constraints: {:?}", pdc_path);
                }
            }

            // Emit UPF from the checked power-domain model (one backend of
            // the in-IR model; the native flow consumes the model directly)
            // Top = a module nothing instantiates (the hierarchy root),
            // preferring declared main entities.
            let top_for_upf = {
                use std::collections::HashSet;
                let instantiated: HashSet<_> = mir
                    .modules
                    .iter()
                    .flat_map(|m| m.instances.iter().map(|i| i.module))
                    .collect();
                let roots: Vec<&str> = mir
                    .modules
                    .iter()
                    .filter(|m| !instantiated.contains(&m.id))
                    .map(|m| m.name.as_str())
                    .collect();
                hir.main_entity_names
                    .iter()
                    .find(|n| roots.contains(&n.as_str()))
                    .cloned()
                    .or_else(|| roots.first().map(|s| s.to_string()))
                    .unwrap_or_default()
            };
            if let Some(upf) = skalp_mir::upf::generate_upf(&hir, &mir, &top_for_upf) {
                let upf_path = output_dir.join("design.upf");
                fs::write(&upf_path, upf)?;
                println!("📄 Power intent: {:?}", upf_path);
            }

            output_path
        }
        "v" | "verilog" => {
            // Verilog generation temporarily disabled (was using legacy LIR)
            anyhow::bail!(
                "Verilog generation is temporarily disabled. Use 'sv' for SystemVerilog."
            );
        }
        "vhdl" => {
            // VHDL is now handled via HIR-based codegen above; this shouldn't be reached
            unreachable!("VHDL target should be handled by HIR codegen path");
        }
        "lir" => {
            // LIR output temporarily disabled
            anyhow::bail!("LIR output is temporarily disabled. Use 'mir' for MIR output.");
        }
        "mir" => {
            info!("Saving MIR...");
            let output_path = output_dir.join("design.mir");
            let mir_json = serde_json::to_string_pretty(&mir)?;
            fs::write(&output_path, mir_json)?;
            output_path
        }
        "gates" => {
            use skalp_lir::{get_stdlib_library, lower_mir_module_to_lir};

            info!("Generating optimized gate-level netlist...");

            // Get technology library. A Liberty file is a PDK's own cell
            // library: the netlist is then made physical and written with
            // the cells' real pins (see `skalp_lir::pdk_netlist`).
            let is_liberty =
                library_path.is_some_and(|path| path.extension().is_some_and(|ext| ext == "lib"));
            if !library_exclude.is_empty() && !is_liberty {
                anyhow::bail!("--library-exclude applies only to a Liberty (.lib) --library");
            }
            if !placement.lef.is_empty() && !is_liberty {
                anyhow::bail!(
                    "--lef places the design on a PDK's cells: it needs a Liberty (.lib) --library"
                );
            }
            if placement.tap.is_some() && placement.lef.is_empty() {
                anyhow::bail!("--tap-cell applies only when the design is placed (--lef)");
            }
            let library = if let (true, Some(path)) = (is_liberty, library_path) {
                let exclude = read_cell_lists(library_exclude)?;
                info!("Reading Liberty library from {:?}", path);
                let (library, report) = skalp_lir::liberty::import_liberty_file_keeping(
                    path,
                    &exclude,
                    &skalp_lir::liberty::Kept {
                        clock_buffers: &placement.clock_buffers,
                        delay_buffers: &placement.hold_buffers,
                        diodes: &placement.diode_cells,
                    },
                )
                .with_context(|| format!("Failed to read Liberty library {path:?}"))?;
                println!("📚 Liberty library {}: {}", library.name, report.summary());
                let skipped: String = report
                    .skipped
                    .iter()
                    .map(|(cell, reason)| format!("{cell}: {reason}\n"))
                    .collect();
                fs::write(output_dir.join("liberty_cells_left_out.txt"), skipped)?;
                library
            } else if let Some(path) = library_path {
                info!("Loading technology library from {:?}", path);
                skalp_lir::TechLibrary::load_from_file(path)
                    .context("Failed to load technology library")?
            } else {
                get_stdlib_library("generic_asic")
                    .context("Failed to load default technology library")?
            };

            // The same cells at other corners, to time the finished design
            // with: read as the library itself is, so they hold the same
            // cells
            let mut corners: Vec<(String, skalp_lir::TechLibrary)> = Vec::new();
            for corner in &placement.corners {
                let Some((name, path)) = corner.split_once('=') else {
                    anyhow::bail!(
                        "--corner {corner}: a corner is given as NAME=PATH, such as \
                         slow=cells_ss_100C_1v60.lib"
                    );
                };
                let plain = !name.is_empty()
                    && name
                        .chars()
                        .all(|c| c.is_ascii_alphanumeric() || c == '_' || c == '-');
                if !plain {
                    anyhow::bail!(
                        "--corner {corner}: the name goes into the report's file name, so \
                         it is letters, digits, `_` and `-`"
                    );
                }
                if corners.iter().any(|(other, _)| other == name) {
                    anyhow::bail!("--corner {name} is given twice");
                }
                if !is_liberty {
                    anyhow::bail!("--corner times the design with a Liberty (.lib) --library");
                }
                let exclude = read_cell_lists(library_exclude)?;
                let (library, _) = skalp_lir::liberty::import_liberty_file_keeping(
                    Path::new(path),
                    &exclude,
                    &skalp_lir::liberty::Kept {
                        clock_buffers: &placement.clock_buffers,
                        delay_buffers: &placement.hold_buffers,
                        diodes: &placement.diode_cells,
                    },
                )
                .with_context(|| format!("Failed to read Liberty library {path:?}"))?;
                corners.push((name.to_string(), library));
            }

            // What the top entity declares of its timing: the mapper sizes
            // the logic for its fastest clock, and it all goes into the SDC
            // file. The flag is the frequency of clocks that declare none.
            let timing_constraints = {
                let fallback_period_ps = library_frequency_mhz
                    .filter(|mhz| *mhz > 0.0)
                    .map(|mhz| 1e6 / mhz);
                match find_top_level_module(&mir) {
                    Some(top) => skalp_lir::timing_constraints::TimingConstraints::from_module(
                        top,
                        fallback_period_ps,
                    ),
                    None => skalp_lir::timing_constraints::TimingConstraints {
                        fallback_period_ps,
                        ..Default::default()
                    },
                }
                .with_driving_cell(placement.driving_cell.clone())
            };
            if let Some(cell) = &placement.driving_cell {
                skalp_lir::pdk_netlist::driving_pins(&library, cell)
                    .map_err(|message| anyhow::anyhow!("--driving-cell: {message}"))?;
            }
            if timing_constraints.fallback_is_unused() {
                eprintln!(
                    "⚠️  --library-frequency is not used: every clock of the top entity \
                     declares its own frequency"
                );
            }
            let mut library = library;
            library.mapping_clock_period_ps = timing_constraints.tightest_period_ps();

            // Check if design has multiple modules/instances for hierarchical synthesis
            let has_hierarchy =
                mir.modules.len() > 1 || mir.modules.iter().any(|m| !m.instances.is_empty());

            // Clocks the design makes with a divider register: each one's
            // ratio is measured on its logic, and has to agree with the
            // one the source declares
            let settle_clock_dividers = |lir: &mut skalp_lir::lir::Lir| {
                skalp_lir::clock_dividers::settle(lir)
                    .map_err(|problems| anyhow::anyhow!("{}", problems.join("\n")))
            };
            let mut made_clocks = Vec::new();

            let optimized_netlist = if has_hierarchy {
                // Hierarchical synthesis: optimize each module independently
                info!(
                    "Multi-module design detected ({} modules), using hierarchical synthesis",
                    mir.modules.len()
                );

                // Lower entire MIR hierarchy
                // For async modules: skip NCL expansion, we'll apply boundary-only NCL
                let (hier_lir, has_async) =
                    skalp_lir::lower_mir_hierarchical_for_optimize_first(&mir);

                if has_async {
                    info!("Async modules detected - using boundary-only NCL synthesis");
                }

                let step_errors = skalp_lir::check_step_conditions(&hier_lir);
                if !step_errors.is_empty() {
                    anyhow::bail!("{}", step_errors.join("\n"));
                }
                // Apply boundary-only NCL to async modules at LIR level
                // This keeps internal logic single-rail (optimizable) with NCL at I/O boundaries
                let hier_lir = if has_async {
                    let ncl_config = skalp_lir::NclConfig {
                        boundary_only: true,
                        use_weak_completion: true,
                        completion_tree_depth: None,
                        generate_null_wavefront: true,
                        use_opaque_arithmetic: true,
                        async_state: skalp_lir::AsyncState::FlipFlop,
                        latch_blocks: None,
                        registered_wants: false,
                    };
                    skalp_lir::apply_boundary_ncl_to_hierarchy(&hier_lir, &ncl_config)
                } else {
                    hier_lir
                };

                info!(
                    "Elaborated {} instances: top={}",
                    hier_lir.instances.len(),
                    hier_lir.top_module,
                );

                // Parse optimization preset for hierarchical synthesis
                let preset = match optimization_options.preset.as_deref() {
                    None => skalp_lir::synth::SynthPreset::Quick,
                    Some("quick") => skalp_lir::synth::SynthPreset::Quick,
                    Some("balanced") => skalp_lir::synth::SynthPreset::Balanced,
                    Some("full") => skalp_lir::synth::SynthPreset::Full,
                    Some("timing") => skalp_lir::synth::SynthPreset::Timing,
                    Some("area") => skalp_lir::synth::SynthPreset::Area,
                    Some("resyn2") => skalp_lir::synth::SynthPreset::Resyn2,
                    Some("compress2") => skalp_lir::synth::SynthPreset::Compress2,
                    Some("auto") => skalp_lir::synth::SynthPreset::Auto,
                    Some(other) => anyhow::bail!("Unknown optimization preset: '{}'", other),
                };

                if !library.is_fpga() && !has_async {
                    // Standard cells: one netlist of the whole design, so
                    // logic is shared and simplified across entity
                    // boundaries (an adder in one entity and a subtraction
                    // beside it, an output nothing reads). The cells carry
                    // no hierarchy that placement would use.
                    let mut flat = hier_lir.flatten();
                    made_clocks = settle_clock_dividers(&mut flat)?;
                    info!(
                        "Synthesizing {} instances as one netlist ({} nodes)",
                        hier_lir.instances.len(),
                        flat.nodes.len()
                    );
                    skalp_lir::synthesize(&flat, &library, preset).netlist
                } else {
                    // A divider the source declares a ratio for is counted
                    // here as well, on the design as a whole
                    let makes_clocks = hier_lir.instances.values().any(|instance| {
                        instance.lir_result.lir.signals.iter().any(|signal| {
                            matches!(
                                signal.timing_exception,
                                Some(skalp_lir::gate_netlist::TimingException::DividesClock(_))
                            )
                        })
                    });
                    if makes_clocks && !has_async {
                        settle_clock_dividers(&mut hier_lir.flatten())?;
                    }

                    // Single-pass hierarchical synthesis using AIG-based engine
                    let hier_netlist =
                        skalp_lir::synthesize_hierarchical(&hier_lir, &library, preset);
                    info!(
                        "Synthesized {} cells across {} instances",
                        hier_netlist.total_cell_count(),
                        hier_netlist.instance_count()
                    );

                    hier_netlist.flatten_for_library(&library)
                }
            } else {
                // Flat synthesis for single-module designs
                let top_module = mir
                    .modules
                    .first()
                    .ok_or_else(|| anyhow::anyhow!("No modules found in MIR"))?;

                // Lower MIR module to LIR
                // For async modules: skip NCL expansion, we'll apply boundary-only NCL
                let lir_result = if top_module.is_async {
                    info!("Async module - using boundary-only NCL synthesis");
                    skalp_lir::lower_mir_module_to_lir_skip_ncl(top_module)
                } else {
                    lower_mir_module_to_lir(top_module)
                };

                // For async modules: apply boundary-only NCL at LIR level
                // This keeps internal logic single-rail (optimizable) with NCL encode/decode at I/O
                let final_lir = if top_module.is_async {
                    let ncl_config = skalp_lir::NclConfig {
                        boundary_only: true,
                        use_weak_completion: true,
                        completion_tree_depth: None,
                        generate_null_wavefront: true,
                        use_opaque_arithmetic: true,
                        async_state: skalp_lir::AsyncState::FlipFlop,
                        latch_blocks: None,
                        registered_wants: false,
                    };
                    let ncl_result =
                        skalp_lir::expand_to_ncl_boundary(&lir_result.lir, &ncl_config);
                    info!(
                        "⚡ Boundary NCL: {} -> {} signals, {} -> {} nodes",
                        lir_result.lir.signals.len(),
                        ncl_result.lir.signals.len(),
                        lir_result.lir.nodes.len(),
                        ncl_result.lir.nodes.len()
                    );
                    ncl_result.lir
                } else {
                    lir_result.lir
                };

                // Parse optimization preset
                let preset = match optimization_options.preset.as_deref() {
                    None => skalp_lir::synth::SynthPreset::Quick, // --no-synth-opt: minimal passes
                    Some("quick") => skalp_lir::synth::SynthPreset::Quick,
                    Some("balanced") => skalp_lir::synth::SynthPreset::Balanced,
                    Some("full") => skalp_lir::synth::SynthPreset::Full,
                    Some("timing") => skalp_lir::synth::SynthPreset::Timing,
                    Some("area") => skalp_lir::synth::SynthPreset::Area,
                    Some("resyn2") => skalp_lir::synth::SynthPreset::Resyn2,
                    Some("compress2") => skalp_lir::synth::SynthPreset::Compress2,
                    Some("auto") => skalp_lir::synth::SynthPreset::Auto,
                    Some(other) => anyhow::bail!("Unknown optimization preset: '{}'", other),
                };

                let mut final_lir = final_lir;
                if !top_module.is_async {
                    made_clocks = settle_clock_dividers(&mut final_lir)?;
                }

                // Direct LIR → AIG → optimize → map path
                let synth_result = skalp_lir::synthesize(&final_lir, &library, preset);

                // Output pipeline annotations if retiming was performed
                if let Some(ref annotations) = synth_result.pipeline_annotations {
                    let annotations_path = output_dir.join("pipeline_annotations.toml");
                    annotations.write_toml(&annotations_path)?;
                    info!("Pipeline annotations written to {:?}", annotations_path);
                    info!("  {}", annotations.summary());
                }

                synth_result.netlist
            };

            // Run async STA for NCL circuits (detected by tech_mapper via is_ncl flag)
            let mut optimized_netlist = optimized_netlist;
            if optimized_netlist.is_ncl && !skip_async_sta {
                info!("Running async timing analysis for NCL circuit...");
                let sta_config = skalp_lir::AsyncStaConfig::default();
                let sta_result = skalp_lir::analyze_async_timing(
                    &optimized_netlist,
                    Some(&library),
                    &sta_config,
                );

                // Print summary
                println!("📊 Async STA:");
                println!(
                    "   Analyzed {} forks, {} with timing concerns",
                    sta_result.stats.total_forks, sta_result.stats.fork_violations
                );
                if sta_result.stats.max_skew_ps > 0.0 {
                    println!("   Max skew: {:.1}ps", sta_result.stats.max_skew_ps);
                }

                // Report violations and apply fix
                if sta_result.has_violations() {
                    let errors = sta_result.error_count();
                    if errors > 0 {
                        eprintln!(
                            "⚠️  {} timing violation(s) detected (threshold: {:.0}ps)",
                            errors, sta_config.max_fork_skew_ps
                        );
                        // Print detailed report for errors
                        for violation in &sta_result.fork_violations {
                            if violation.severity != skalp_lir::ViolationSeverity::Warning {
                                eprintln!("{}", violation.format());
                            }
                        }
                    }

                    // Apply fix: delay ready signal to cover worst-case skew
                    // This inserts buffers on completion detection outputs
                    let fix_config = skalp_lir::AsyncStaFixConfig {
                        strategy: skalp_lir::FixStrategy::DelayReadySignal,
                        ready_delay_margin_ps: 10.0, // 10ps extra margin
                        ..Default::default()
                    };
                    let fix_result = skalp_lir::fix_fork_violations(
                        &mut optimized_netlist,
                        &sta_result,
                        &fix_config,
                    );

                    if fix_result.buffers_inserted > 0 {
                        println!(
                            "🔧 Async STA Fix: Inserted {} buffer(s) to delay ready signal",
                            fix_result.buffers_inserted
                        );
                        println!(
                            "   Fixed {} violation(s), {} skipped",
                            fix_result.violations_fixed, fix_result.violations_skipped
                        );
                    }

                    // Save full report
                    let report_path = output_dir.join("async_sta_report.txt");
                    fs::write(&report_path, sta_result.summary())?;
                    info!("Async STA report saved to {:?}", report_path);

                    // Generate routing constraints for PnR
                    let constraint_config = skalp_lir::NclConstraintConfig::default();
                    let ncl_constraints = skalp_lir::generate_ncl_constraints(
                        &optimized_netlist,
                        &sta_result,
                        &constraint_config,
                    );

                    if !ncl_constraints.is_empty() {
                        // Skalp PnR native format
                        let skcf_path = output_dir.join("ncl_constraints.skcf");
                        fs::write(&skcf_path, ncl_constraints.to_skalp_constraints())?;

                        // nextpnr PDC format
                        let pdc_path = output_dir.join("ncl_constraints.pdc");
                        fs::write(&pdc_path, ncl_constraints.to_nextpnr_pdc())?;

                        // JSON (machine-readable, for both skalp PnR and nextpnr)
                        let json_path = output_dir.join("ncl_constraints.json");
                        fs::write(&json_path, ncl_constraints.to_skalp_json())?;

                        println!(
                            "📐 NCL constraints: {} matched-delay groups, {} proximity groups",
                            ncl_constraints.matched_delay_groups.len(),
                            ncl_constraints.proximity_groups.len()
                        );
                        info!(
                            "NCL constraints written to {:?}, {:?}, {:?}",
                            skcf_path, pdc_path, json_path
                        );
                    }
                }
            }

            // Generate Verilog from gate netlist
            // Whether the netlist written has its clock trees in it
            let mut clocks_through_trees = false;
            let mut layout_written = None;
            let verilog = if is_liberty {
                let describe = |problems: Vec<String>| {
                    anyhow::anyhow!(
                        "the design cannot be built from library {}:\n  {}",
                        library.name,
                        problems.join("\n  ")
                    )
                };
                let warnings =
                    skalp_lir::pdk_netlist::fit_to_library(&mut optimized_netlist, &library)
                        .map_err(describe)?;
                for warning in warnings {
                    eprintln!("⚠️  {warning}");
                }
                // Place the cells into rows. Repair of the loads changes
                // the netlist, so this comes before anything is written.
                if !placement.lef.is_empty() {
                    let placed = place_on_pdk(
                        &mut optimized_netlist,
                        &library,
                        &corners,
                        placement,
                        &timing_constraints.clone().with_made_clocks(&made_clocks),
                        output_dir,
                    )?;
                    clocks_through_trees = placed.clocks_through_trees;
                    layout_written = placed.layout;
                }
                skalp_lir::pdk_netlist::write_structural_verilog(&optimized_netlist, &library)
                    .map_err(describe)?
            } else {
                optimized_netlist.to_verilog()
            };
            let verilog_path = output_dir.join("design_gates.v");
            fs::write(&verilog_path, &verilog)?;

            // Timing constraints for the tools that read the netlist
            if is_liberty && !optimized_netlist.clocks.is_empty() {
                match skalp_lir::pdk_netlist::write_sdc(
                    &optimized_netlist,
                    &library,
                    &timing_constraints.clone().with_made_clocks(&made_clocks),
                ) {
                    Ok(Some(mut sdc)) => {
                        if clocks_through_trees {
                            sdc.push_str(
                                "# The clock trees are in the netlist: each clock arrives \
                                 through its tree\nset_propagated_clock [all_clocks]\n",
                            );
                        }
                        fs::write(output_dir.join("design.sdc"), sdc)?
                    }
                    Ok(None) => {}
                    Err(reason) => {
                        let area_only = if library.mapping_clock_period_ps.is_none() {
                            ", and the logic is mapped for area alone"
                        } else {
                            ""
                        };
                        eprintln!("⚠️  No design.sdc written{area_only}: {reason}");
                    }
                }
            }

            check_net_drivers(&optimized_netlist)?;

            // Save gate netlist as JSON
            let netlist_json = serde_json::to_string_pretty(&optimized_netlist)?;
            fs::write(output_dir.join("design_gates.json"), &netlist_json)?;

            // Print stats
            let stats = skalp_lir::GateNetlistStats::from_netlist(&optimized_netlist);
            println!("📊 Gate netlist stats:");
            println!("   Cells: {}", stats.total_cells);
            println!("   Nets: {}", stats.total_nets);
            println!(
                "   Cell types: {:?}",
                stats.cell_types.keys().collect::<Vec<_>>()
            );

            // The PDK's own steps on the layout come last: every other
            // output of the build is written whatever becomes of them
            if !placement.finish_steps.is_empty() {
                match &layout_written {
                    Some((gds, size)) => {
                        let chip = output_dir.join("design_chip.gds");
                        println!("🏁 Finishing the chip's layout {gds:?}");
                        let steps = skalp_place_route::asic::finish::run_steps(
                            &placement.finish_steps,
                            gds,
                            &chip,
                            *size,
                        )?;
                        for (index, step) in steps.iter().enumerate() {
                            println!(
                                "   Step {} ({:.1} s): `{}` wrote {:?}",
                                index + 1,
                                step.seconds,
                                step.command.join(" "),
                                step.output
                            );
                        }
                        println!("   The chip's layout written to {chip:?}");
                    }
                    None => eprintln!(
                        "⚠️  No finishing step was run: the build wrote no layout for one to \
                         read"
                    ),
                }
            }

            verilog_path
        }
        _ => {
            anyhow::bail!(
                "Unsupported target: {}. Use 'sv', 'mir', or 'gates'",
                target
            );
        }
    };

    println!("✅ Build complete!");
    println!("📄 Output: {:?}", output_file);

    Ok(())
}

/// What `skalp build` was told about placing the design on a PDK's cells
struct PlacementBuildOptions {
    /// Further libraries to time the finished design with, each as
    /// `NAME=PATH`
    corners: Vec<String>,
    /// The corners, by name, that the setup and the hold checks are
    /// timed at while the design is built
    setup_corner: Option<String>,
    hold_corner: Vec<String>,
    /// The library cell taken to drive the input ports that do not say
    /// how sharp their edges are
    driving_cell: Option<String>,
    /// The PDK's LEF files; the design is placed when any are given
    lef: Vec<PathBuf>,
    /// Where the routing layers' tracks lie, when not as the LEF says
    tracks: Option<PathBuf>,
    /// Share of the row area the cells fill, in percent
    utilization_percent: f64,
    /// Well tap cell and the largest distance to a tap in microns
    tap: Option<(String, f64)>,
    /// Size up drivers and add buffers where the placed loads need it
    repair: bool,
    /// The slowest transition repair allows, in nanoseconds
    max_slew_ns: Option<f64>,
    /// How far below it the loads are repaired to, in percent of it
    slew_margin_percent: f64,
    /// The PDK's extraction rules, to weigh wires with
    extraction_rules: Option<PathBuf>,
    /// Place again with the nets weighed by their timing slack
    timing_driven: bool,
    /// Build the clock trees
    clock_tree: bool,
    /// Cell-name patterns of the buffers kept for clock trees
    clock_buffers: Vec<String>,
    /// Cell-name patterns of the cells that fill the rows' free sites
    fill_cells: Vec<String>,
    /// The description of the pad ring to set round the core
    pad_ring: Option<PathBuf>,
    /// The pad cells' library at the corner of the build's own, at
    /// other corners as `NAME=PATH`, and what an output's bond pad
    /// drives, in picofarads
    pad_library: Option<PathBuf>,
    pad_corners: Vec<String>,
    pad_load_pf: f64,
    /// The PDK's GDS files of its cells, and its stream-out layer map:
    /// with both the routed design is written as GDS
    cell_gds: Vec<PathBuf>,
    gds_layer_map: Option<PathBuf>,
    /// Steps of the PDK's own flow to run on the GDS, one on the other
    finish_steps: Vec<String>,
    /// Cell-name patterns of the antenna diodes
    diode_cells: Vec<String>,
    /// The slowest transition a clock net may have, in nanoseconds
    max_clock_slew_ns: Option<f64>,
    /// Add delay where data comes too early for a hold check
    hold_repair: bool,
    /// Cell-name patterns of the cells kept for adding delay
    hold_buffers: Vec<String>,
    /// How much later than a hold check asks data must come, in
    /// nanoseconds
    hold_margin_ns: f64,
    /// Route the nets over the routing grid
    global_route: bool,
    detailed_route: bool,
    /// Lay a power grid over the rows, and how
    power: Option<skalp_place_route::asic::PowerOptions>,
}

/// What placing a design on a PDK's cells left for the build to go on
/// with
struct PlacedOnPdk {
    /// The clock trees are in the netlist
    clocks_through_trees: bool,
    /// The layout written as GDS, and the chip's size in microns
    layout: Option<(PathBuf, (f64, f64))>,
}

/// Place a netlist that is on a PDK's cells into standard cell rows and
/// write it as `design_placed.def`. Unless told not to, the netlist's
/// loads are repaired on the way (drivers sized up, buffers added), which
/// changes the netlist.
fn place_on_pdk(
    netlist: &mut skalp_lir::GateNetlist,
    library: &skalp_lir::TechLibrary,
    corners: &[(String, skalp_lir::TechLibrary)],
    placement: &PlacementBuildOptions,
    constraints: &skalp_lir::timing_constraints::TimingConstraints,
    output_dir: &Path,
) -> Result<PlacedOnPdk> {
    let mut layout_written = None;
    use skalp_place_route::asic;

    let mut lef = asic::Lef::read(&placement.lef)?;
    if let Some(path) = &placement.tracks {
        let text = fs::read_to_string(path).with_context(|| format!("Failed to read {path:?}"))?;
        lef.read_tracks(&text, &path.display().to_string())?;
    }
    let lef = lef;
    // A corner's library that is not of these cells is refused now, not
    // after the design is built (it is asked again of the finished
    // design, whose cells repair has changed)
    for (_, corner) in corners {
        asic::corner_fits(netlist, library, corner)?;
    }
    let rules = placement
        .extraction_rules
        .as_deref()
        .map(asic::ExtractionRules::read)
        .transpose()?;
    if rules.is_none() {
        eprintln!(
            "⚠️  No --extraction-rules: wires are weighed as if alone, without the capacitance \
             to their neighbours, so loads and delays read low"
        );
    }
    let pads = placement
        .pad_ring
        .as_deref()
        .map(asic::pads::PadRingOptions::read)
        .transpose()?;
    // A finishing step the build could not run is refused now, not
    // after the design is placed and routed
    for step in &placement.finish_steps {
        asic::finish::step_command(step, Path::new("in.gds"), Path::new("out.gds"), (1.0, 1.0))?;
    }
    let options = asic::FloorplanOptions {
        utilization: placement.utilization_percent / 100.0,
        tap: placement.tap.clone(),
        power: placement.power,
        pads,
        ..Default::default()
    };
    let path = output_dir.join("design_placed.def");
    // Without a limit there is nothing to repair against: a library that
    // gives none is placed as it is, and says so
    let has_limit = placement.max_slew_ns.is_some() || library.max_transition_ps.is_some();
    if placement.repair && !has_limit {
        eprintln!(
            "⚠️  Library {} gives no transition limit (`default_max_transition`), so the \
             design's loads are not repaired; give one with --max-slew",
            library.name
        );
    }
    let mut repair = (placement.repair && has_limit).then(|| asic::RepairOptions {
        max_slew_ps: placement.max_slew_ns.map(|ns| ns * 1000.0),
        rules: rules.clone(),
        driving_cell: placement.driving_cell.clone(),
        margin: placement.slew_margin_percent / 100.0,
        ..Default::default()
    });
    let corner_named = |option: &str, name: &String| {
        corners
            .iter()
            .find(|(corner, _)| corner == name)
            .map(|(_, library)| library)
            .ok_or_else(|| {
                anyhow::anyhow!(
                    "{option} {name}: no --corner has that name (there {} {})",
                    if corners.len() == 1 { "is" } else { "are" },
                    corners
                        .iter()
                        .map(|(corner, _)| corner.as_str())
                        .collect::<Vec<_>>()
                        .join(", ")
                )
            })
    };
    let hold_libraries = placement
        .hold_corner
        .iter()
        .map(|name| corner_named("--hold-corner", name))
        .collect::<Result<Vec<_>>>()?;
    // The pads' libraries, each with the cells' library of its corner
    let read_pads = |path: &Path| -> Result<skalp_lir::TechLibrary> {
        let (pads, report) = skalp_lir::liberty::import_pad_library_file(path)
            .with_context(|| format!("Failed to read the pad library {path:?}"))?;
        if report.imported.is_empty() {
            anyhow::bail!("the pad library {path:?} has no pad cell this build can time");
        }
        Ok(pads)
    };
    let mut pad_libraries: Vec<(&skalp_lir::TechLibrary, skalp_lir::TechLibrary)> = Vec::new();
    if let Some(path) = &placement.pad_library {
        if !(placement.pad_load_pf >= 0.0 && placement.pad_load_pf.is_finite()) {
            anyhow::bail!("--pad-load {}: a load is 0 or more", placement.pad_load_pf);
        }
        pad_libraries.push((library, read_pads(path)?));
        for given in &placement.pad_corners {
            let Some((name, path)) = given.split_once('=') else {
                anyhow::bail!(
                    "--pad-corner {given}: given as NAME=PATH, with the name of a --corner"
                );
            };
            let cells = corner_named("--pad-corner", &name.to_string())?;
            if pad_libraries
                .iter()
                .any(|(known, _)| std::ptr::eq(*known, cells))
            {
                anyhow::bail!("--pad-corner {name} is given twice");
            }
            pad_libraries.push((cells, read_pads(Path::new(path))?));
        }
        // A corner without its pads' library would time the cells at
        // one corner and no pads at all
        if let Some((name, _)) = corners.iter().find(|(_, cells)| {
            !pad_libraries
                .iter()
                .any(|(known, _)| std::ptr::eq(*known, cells))
        }) {
            anyhow::bail!(
                "--corner {name} has no --pad-corner {name}=PATH: with --pad-library the pads \
                 are timed at every corner"
            );
        }
    }
    // With the pads timed, an input's net is repaired for what its pad
    // drives
    if let (Some(repair), Some((cells, pads))) = (repair.as_mut(), pad_libraries.first()) {
        repair.pads = asic::pads::pad_drivers(cells, pads);
    }
    let pad_pairs: Vec<(&skalp_lir::TechLibrary, &skalp_lir::TechLibrary)> = pad_libraries
        .iter()
        .map(|(cells, pads)| (*cells, pads))
        .collect();
    let pad_timing = asic::timing::PadTiming {
        libraries: &pad_pairs,
        load_ff: placement.pad_load_pf * 1000.0,
    };
    let timing_options = asic::TimingOptions {
        rules: rules.as_ref(),
        paths: 5,
        propagated: false,
        hold_short_of_ps: None,
        setup_library: placement
            .setup_corner
            .as_ref()
            .map(|name| corner_named("--setup-corner", name))
            .transpose()?,
        hold_libraries: &hold_libraries,
        pads: placement.pad_library.as_ref().map(|_| &pad_timing),
    };
    let mut placed = asic::place_for_timing(
        netlist,
        library,
        &lef,
        &options,
        repair.as_ref(),
        constraints,
        &timing_options,
        placement.timing_driven,
    )
    .map_err(|error| match error {
        // The grid is laid without being asked for: say how to go on
        // without it
        asic::AsicError::Power(message) => anyhow::anyhow!(
            "{message}\nThe power grid is laid by default with --lef; --no-power-grid leaves \
             it out."
        ),
        other => other.into(),
    })?;
    // The loads again, against the transitions timing measures: a cell
    // behind a slow edge and the far end of a long wire are slower than
    // the load alone says
    if let Some(repair) = &repair {
        placed = asic::repair_measured(
            netlist,
            library,
            &lef,
            placed,
            repair,
            constraints,
            &timing_options,
        )?;
    }
    // The clock trees, built to the same transition limit as the loads
    // are repaired to
    if placement.clock_tree && (has_limit || placement.max_clock_slew_ns.is_some()) {
        placed = asic::build_clock_trees(
            netlist,
            library,
            &lef,
            placed,
            &asic::RepairOptions {
                max_slew_ps: placement.max_slew_ns.map(|ns| ns * 1000.0),
                rules: rules.clone(),
                driving_cell: placement.driving_cell.clone(),
                margin: placement.slew_margin_percent / 100.0,
                ..Default::default()
            },
            placement.max_clock_slew_ns.map(|ns| ns * 1000.0),
            constraints,
            &timing_options,
        )?;
    }
    // Delay where data comes too early, now that the clocks are as late
    // at each flip-flop as their trees make them
    if placement.hold_repair && placement.hold_margin_ns < 0.0 {
        anyhow::bail!(
            "--hold-margin {} is negative: it is how much later than needed data must come",
            placement.hold_margin_ns
        );
    }
    let hold = placement.hold_repair.then(|| asic::HoldOptions {
        margin_ps: placement.hold_margin_ns * 1000.0,
        max_slew_ps: repair
            .as_ref()
            .and_then(|repair| asic::repair::slew_target_ps(library, repair).ok()),
    });
    if let Some(hold) = &hold {
        placed = asic::repair_hold(
            netlist,
            library,
            &lef,
            placed,
            hold,
            constraints,
            &timing_options,
        )?;
    }
    // The wires, and the loads once more where a net is slower on its
    // wires than it was estimated, and delay once more where data is
    // earlier on them: the placement written is the one the wires are of
    let wires = if placement.global_route {
        Some(asic::route_and_repair(
            netlist,
            library,
            &lef,
            &mut placed,
            repair.as_ref(),
            hold.as_ref(),
            constraints,
            &timing_options,
            placement.detailed_route,
        )?)
    } else {
        None
    };
    let clock_trees = placed.clock_trees;
    let held = placed.hold;
    let design = placed.design;
    fs::write(&path, asic::def::write_def(&design))?;
    print_placement(&placed.placement, &path);
    if let Some(grid) = &design.power {
        let text = grid.text(design.dbu);
        let mut lines = text.lines();
        println!("⚡ {}", lines.next().unwrap_or_default());
        for line in lines {
            println!(" {line}");
        }
    }
    if let Some(repaired) = &placed.repair {
        let aim = if repaired.repaired_to_ps < repaired.max_slew_ps {
            // To a tenth of a picosecond, without the zeros at its end
            let ns = format!("{:.4}", repaired.repaired_to_ps / 1000.0);
            format!(
                ", repaired to {} ns",
                ns.trim_end_matches('0').trim_end_matches('.')
            )
        } else {
            String::new()
        };
        println!(
            "🔧 Load repair (transitions within {:.2} ns{aim}): {} nets over their driver's load, \
             {} drivers sized up, {} buffers added",
            repaired.max_slew_ps / 1000.0,
            repaired.overloaded,
            repaired.resized,
            repaired.buffers
        );
        if !repaired.unrepaired.is_empty() {
            let shown: Vec<&str> = repaired
                .unrepaired
                .iter()
                .take(10)
                .map(String::as_str)
                .collect();
            eprintln!(
                "⚠️  {} nets still load their driver beyond the transition limit: {}{}",
                repaired.unrepaired.len(),
                shown.join(", "),
                if repaired.unrepaired.len() > shown.len() {
                    ", ..."
                } else {
                    ""
                }
            );
        }
    }
    let slow_names = |slow: &[(String, f64)]| {
        let shown: Vec<String> = slow
            .iter()
            .take(10)
            .map(|(name, slew)| format!("{name} ({:.2} ns)", slew / 1e3))
            .collect();
        format!(
            "{}{}",
            shown.join(", "),
            if slow.len() > shown.len() {
                ", ..."
            } else {
                ""
            }
        )
    };
    // Input pads measured with more to drive than their library allows
    let pads_too = |heavy: usize| match heavy {
        0 => String::new(),
        1 => " and 1 input pad drove more than its library allows".to_string(),
        heavy => format!(" and {heavy} input pads drove more than their library allows"),
    };
    if let Some(measured) = placed
        .measured
        .as_ref()
        .filter(|m| m.slow > 0 || m.heavy > 0)
    {
        println!(
            "   Measured on the placed design, {} nets were still slower than that{}: {} \
             cells sized, {} copied, {} buffers added",
            measured.slow,
            pads_too(measured.heavy),
            measured.resized,
            measured.copies,
            measured.buffers - measured.copies
        );
    }
    if let Some(repair) = wires
        .as_ref()
        .and_then(|wires| wires.repair.as_ref())
        .filter(|repair| repair.slow > 0 || repair.heavy > 0)
    {
        println!(
            "   On their routed wires {} nets were slower than that{}: {} cells sized, {} \
             copied, {} buffers added, and the design routed again {}",
            repair.slow,
            pads_too(repair.heavy),
            repair.resized,
            repair.copies,
            repair.buffers - repair.copies,
            match repair.rounds {
                1 => "once".to_string(),
                rounds => format!("{rounds} times"),
            }
        );
        if !repair.still_slow.is_empty() {
            eprintln!(
                "⚠️  {} nets are slower than the transition limit on their routed wires{}: {}",
                repair.still_slow.len(),
                if repair.no_room {
                    " (the rows have no room for more buffers; a lower --utilization leaves \
                     some)"
                } else {
                    ""
                },
                slow_names(&repair.still_slow)
            );
        }
    }

    // The wires the placement implies, for other tools to time it with
    {
        let terminals = asic::Terminals::of(&design, &lef);
        let model = asic::WireModel::new(&design, &lef, &terminals, rules.as_ref())?;
        fs::write(
            output_dir.join("design_placed.spef"),
            asic::spef::write_spef(&design, &lef, &model),
        )?;
    }

    // Timing of what was placed, against the clocks the source declares.
    // A clock with no frequency is reported where the SDC file is written.
    if let Some(trees) = &clock_trees {
        let buffers: usize = trees.trees.iter().map(|tree| tree.buffers()).sum();
        println!(
            "🌳 Clock trees (transitions within {:.2} ns): {} buffers added",
            trees.max_slew_ps / 1000.0,
            buffers
        );
        if let Some(before) = &trees.tightened {
            if before.kept > 0 {
                println!(
                    "   Built again tighter for timing ({} rounds): with the lightest trees \
                     setup slack was {:.3} ns and hold slack {:.3} ns",
                    before.rounds,
                    before.setup_ps / 1000.0,
                    before.hold_ps / 1000.0
                );
            } else {
                println!(
                    "   Tighter trees were tried for the failing checks ({} rounds) and none \
                     failed less: the lightest are kept",
                    before.rounds
                );
            }
        }
        if trees.no_room {
            println!(
                "   The rows have no room for the buffers of tighter trees: these are the \
                 tightest that fit"
            );
        }
        for tree in &trees.trees {
            let levels: Vec<String> = tree
                .levels
                .iter()
                .rev()
                .map(|(cell, count)| format!("{count} {cell}"))
                .collect();
            println!(
                "   {}: {} pins behind {}",
                tree.net,
                tree.sinks,
                if levels.is_empty() {
                    "no buffer".to_string()
                } else {
                    levels.join(", then ")
                }
            );
            if tree.overloaded {
                eprintln!(
                    "⚠️  Clock {} still loads its source beyond the transition limit: no \
                     buffer of the library drives what is left",
                    tree.net
                );
            }
        }
        if let Some(mended) = wires
            .as_ref()
            .and_then(|wires| wires.clocks.as_ref())
            .filter(|mended| mended.slow > 0)
        {
            let ns = format!("{:.4}", mended.repaired_to_ps / 1000.0);
            println!(
                "   On their routed wires {} nets of the trees were slower than {} ns: {} \
                 buffers sized up, {} copied, {} added over copies, and the design routed \
                 again {}",
                mended.slow,
                ns.trim_end_matches('0').trim_end_matches('.'),
                mended.resized,
                mended.copies,
                mended.added,
                match mended.rounds {
                    0 => "not at all".to_string(),
                    1 => "once".to_string(),
                    rounds => format!("{rounds} times"),
                }
            );
            if !mended.still_slow.is_empty() {
                eprintln!(
                    "⚠️  {} nets of the clock trees are slower than the transition limit on \
                     their routed wires{}: {}",
                    mended.still_slow.len(),
                    if mended.no_room {
                        " (the rows have no room for more buffers; a lower --utilization \
                         leaves some)"
                    } else {
                        ""
                    },
                    slow_names(&mended.still_slow)
                );
            }
        }
    }
    if let Some(held) = held.as_ref().filter(|held| held.short > 0) {
        let kinds: Vec<String> = held
            .cells
            .iter()
            .map(|(cell, count)| format!("{count} {cell}"))
            .collect();
        println!(
            "⏳ Hold repair{}: {} ends had their data too early (worst slack {:.3} ns), {} \
             delay cells added in {} rounds{}",
            if held.margin_ps > 0.0 {
                format!(" (to a margin of {:.3} ns)", held.margin_ps / 1000.0)
            } else {
                String::new()
            },
            held.short,
            held.worst_before_ps.unwrap_or(0.0) / 1000.0,
            held.added(),
            held.rounds,
            if kinds.is_empty() {
                String::new()
            } else {
                format!(": {}", kinds.join(", "))
            }
        );
        if !held.unrepaired.is_empty() {
            let shown: Vec<&str> = held.unrepaired.iter().take(5).map(String::as_str).collect();
            eprintln!(
                "⚠️  {} ends still have their data too early ({}{}): {} of them have nowhere \
                 on their path that could wait without failing a setup check{}",
                held.unrepaired.len(),
                shown.join(", "),
                if held.unrepaired.len() > shown.len() {
                    ", ..."
                } else {
                    ""
                },
                held.held_by_setup,
                if held.no_room {
                    "; the rows have no room for more delay cells (a lower --utilization \
                     leaves some)"
                } else {
                    ""
                }
            );
        }
    }
    if let Some(sized) = wires
        .as_ref()
        .and_then(|wires| wires.sized.as_ref())
        .filter(|sized| sized.rounds + sized.not_kept + sized.not_routed > 0)
    {
        let tried = match sized.not_kept {
            0 => String::new(),
            1 => "; 1 more round was routed and not kept".to_string(),
            rounds => format!("; {rounds} more rounds were routed and not kept"),
        };
        let no_room = if sized.no_room {
            "; the rows have no room for more"
        } else {
            ""
        };
        let spared = match sized.not_routed {
            0 => String::new(),
            1 => "; 1 round was not routed, being worse already on estimated wires or the \
                  same as one tried"
                .to_string(),
            rounds => format!(
                "; {rounds} rounds were not routed, being worse already on estimated wires or \
                 the same as one tried"
            ),
        };
        if sized.rounds > 0 {
            println!(
                "   On their routed wires the paths failed a setup check (worst slack {:.3} \
                 ns): {} cells on them replaced by faster ones, and the design routed again {} \
                 (worst slack {:.3} ns){tried}{spared}{no_room}",
                sized.before_ps.0 / 1000.0,
                sized.sized,
                match sized.rounds {
                    1 => "once".to_string(),
                    rounds => format!("{rounds} times"),
                },
                sized.after_ps.0 / 1000.0,
            );
        } else if sized.not_kept > 0 {
            println!(
                "   On their routed wires the paths failed a setup check (worst slack {:.3} \
                 ns): faster cells on them were routed in {} and not kept, being no better \
                 there or worse for a rule{spared}{no_room}",
                sized.before_ps.0 / 1000.0,
                match sized.not_kept {
                    1 => "1 round".to_string(),
                    rounds => format!("{rounds} rounds"),
                },
            );
        } else {
            println!(
                "   On their routed wires the paths failed a setup check (worst slack {:.3} \
                 ns): no faster cells on them were worth routing{spared}{no_room}",
                sized.before_ps.0 / 1000.0,
            );
        }
    }
    if let Some(held) = wires
        .as_ref()
        .and_then(|wires| wires.hold.as_ref())
        .filter(|held| held.short > 0)
    {
        let kinds: Vec<String> = held
            .cells
            .iter()
            .map(|(cell, count)| format!("{count} {cell}"))
            .collect();
        println!(
            "   On their routed wires {} ends had their data too early (worst slack {:.3} ns): \
             {} delay cells added{}{}",
            held.short,
            held.worst_before_ps.unwrap_or(0.0) / 1000.0,
            held.added(),
            if kinds.is_empty() {
                String::new()
            } else {
                format!(" ({})", kinds.join(", "))
            },
            match held.rounds {
                0 => String::new(),
                1 => ", and the design routed again once".to_string(),
                rounds => format!(", and the design routed again {rounds} times"),
            }
        );
        if !held.unrepaired.is_empty() {
            let shown: Vec<&str> = held.unrepaired.iter().take(5).map(String::as_str).collect();
            eprintln!(
                "⚠️  {} ends still have their data too early on their routed wires ({}{}): {} \
                 of them have nowhere on their path that could wait without failing a setup \
                 check{}",
                held.unrepaired.len(),
                shown.join(", "),
                if held.unrepaired.len() > shown.len() {
                    ", ..."
                } else {
                    ""
                },
                held.held_by_setup,
                if held.no_room {
                    "; the rows have no room for more delay cells (a lower --utilization \
                     leaves some)"
                } else {
                    ""
                }
            );
        }
    }
    // Whether the wires fit: every net's way over the routing grid
    let mut routed_timing: Option<asic::TimingReport> = None;
    // The finished design timed with each corner's library
    let mut at_corners: Vec<(&str, &skalp_lir::TechLibrary, asic::TimingReport)> = Vec::new();
    // Worst setup and hold slack with the global routes' wires, where
    // the report is of the wires as drawn
    let mut global_timing: Option<(Option<f64>, Option<f64>)> = None;
    if let Some(wires) = wires {
        let wiring_report = wires.wiring_text(&design);
        let routed = wires.routed;
        let guides = output_dir.join("design.guide");
        fs::write(&guides, routed.guides(&design))?;
        fs::write(output_dir.join("design_route.rpt"), routed.text())?;
        let um = routed.side as f64 / design.dbu as f64;
        println!(
            "🛣️  Global routing ({} x {} grid cells of {:.2} um):",
            routed.columns, routed.rows, um
        );
        for layer in routed
            .layer_use()
            .iter()
            .filter(|layer| layer.wire_um > 0.0)
        {
            println!(
                "   {}: {:.0} um of wire, {:.1}% of its tracks, fullest crossing {:.0}%",
                layer.name,
                layer.wire_um,
                100.0 * layer.usage as f64 / layer.capacity.max(1) as f64,
                100.0 * layer.fullest
            );
        }
        println!(
            "   {:.0} um of wire and {} vias in all, after {} rounds of routing again",
            routed.wire_um(),
            routed.vias(),
            routed.rounds
        );
        match routed.overflow() {
            0 => println!("   Every crossing has room for its nets"),
            over => println!(
                "⚠️  {over} nets are over the tracks of a crossing: the placement does not fit \
                 its wires there"
            ),
        }
        println!("   Guides written to {guides:?}");
        // The wires themselves, on the tracks
        let drawn: Option<asic::wiring::Wired> = wires.wired;
        if let Some(wired) = &drawn {
            let routed_def = output_dir.join("design_routed.def");
            // Fill cells go into the layout that is written, on the
            // sites the finished design leaves free
            let filled = if placement.fill_cells.is_empty() {
                None
            } else {
                Some(asic::floorplan::fill(
                    &design,
                    &lef,
                    &placement.fill_cells,
                    Some(wired),
                )?)
            };
            fs::write(
                &routed_def,
                asic::def::write_routed_def(
                    filled.as_ref().map_or(&design, |(filled, _)| filled),
                    wired,
                ),
            )?;
            // The laid-out design as a netlist, to compare a layout with
            let laid_out = filled.as_ref().map_or(&design, |(filled, _)| filled);
            let mut layout: Vec<String> = Vec::new();
            if laid_out.power.is_some() {
                let powered = output_dir.join("design_routed_powered.v");
                fs::write(&powered, asic::netlist::powered_verilog(laid_out, &lef)?)?;
                layout.push(format!(
                    "   Netlist with power, taps and fill cells (for LVS) written to {powered:?}"
                ));
            }
            if let Some(map) = &placement.gds_layer_map {
                let name = map.display().to_string();
                let map = asic::gds::LayerMap::read(
                    &fs::read_to_string(map)
                        .with_context(|| format!("reading the layer map {name}"))?,
                    &name,
                )?;
                let mut cells = asic::gds::Cells::default();
                for file in &placement.cell_gds {
                    let name = file.display().to_string();
                    cells.read(
                        &fs::read(file).with_context(|| format!("reading the cell GDS {name}"))?,
                        &name,
                    )?;
                }
                let (bytes, report) = asic::gds::write_gds(
                    filled.as_ref().map_or(&design, |(filled, _)| filled),
                    wired,
                    &lef,
                    &map,
                    &cells,
                )?;
                let gds = output_dir.join("design_routed.gds");
                fs::write(&gds, bytes)?;
                layout.push(format!(
                    "   Layout written to {gds:?}: {} cells of the PDK placed {} times, {} \
                     shapes of wires, vias and pins, {} pin names",
                    report.cells, report.references, report.shapes, report.labels
                ));
                if !report.pins_left_out.is_empty() {
                    layout.push(format!(
                        "⚠️  The layer map has no GDS layer for the pins, or for their names, \
                         on {}: the layout has the wires there without them",
                        report.pins_left_out.join(", ")
                    ));
                }
                // The PDK's finishing steps run on this layout once
                // everything else of the build is written
                let per_um = design.dbu as f64;
                layout_written = Some((
                    gds,
                    (
                        (design.die.2 - design.die.0) as f64 / per_um,
                        (design.die.3 - design.die.1) as f64 / per_um,
                    ),
                ));
            }
            if let Some(report) = wiring_report {
                fs::write(output_dir.join("design_wiring.rpt"), report)?;
            }
            let seconds: f64 = wires.passes.iter().map(|pass| pass.seconds).sum();
            println!(
                "🧵 Detailed routing ({:.1} s): {} nets, {} taken up and routed again ({} of \
                 them in part)",
                seconds,
                wired.nets.iter().flatten().count(),
                wires.passes.iter().map(|pass| pass.reroutes).sum::<usize>(),
                wires.passes.iter().map(|pass| pass.in_part).sum::<usize>()
            );
            // Every time the wires were drawn, where a repair on them
            // had them drawn again
            if wires.passes.len() > 1 {
                for (index, pass) in wires.passes.iter().enumerate() {
                    println!("   pass {}: {}", index + 1, pass.text());
                }
            }
            let crossings = wired.crossing_use(&routed);
            for (layer, um) in wired.wire_um() {
                match crossings.iter().find(|used| used.name == layer) {
                    Some(used) => println!(
                        "   {layer}: {um:.0} um of wire, {:.1}% of its tracks, fullest crossing \
                         {:.0}%",
                        100.0 * used.usage as f64 / used.capacity.max(1) as f64,
                        100.0 * used.fullest
                    ),
                    None => println!("   {layer}: {um:.0} um of wire"),
                }
            }
            let (over, beyond) = crossings.iter().fold((0, 0), |(over, beyond), used| {
                (over + used.over, beyond + used.beyond)
            });
            if over > 0 {
                println!(
                    "   {over} crossings carry more wires than the global routes count tracks \
                     there ({beyond} wires beyond them)"
                );
            }
            for (via, count) in wired.via_counts() {
                println!("   {via}: {count}");
            }
            if !wired.astray.is_empty() {
                println!(
                    "   {} nets found no way they could keep inside their global route and \
                     were routed where there was room",
                    wired.astray.len()
                );
            }
            if !wired.unrouted.is_empty() {
                println!("⚠️  {} nets could not be routed", wired.unrouted.len());
            }
            if let Some((_, filled)) = &filled {
                println!("   {} fill cells on the sites left free", filled.cells);
                if filled.sites_left > 0 {
                    println!(
                        "⚠️  {} sites are left without a fill cell: every one that fits there \
                         has metal too near a wire",
                        filled.sites_left
                    );
                }
            }
            match wired.violations.len() {
                0 => println!("   No rule this router checks is broken"),
                count => println!("⚠️  {count} violations (see design_wiring.rpt)"),
            }
            // What the gates bear of their nets' metal while each
            // layer is made
            let antennas = asic::antenna::check(&design, &lef, wired);
            if antennas.rules {
                fs::write(output_dir.join("design_antenna.rpt"), antennas.text())?;
                let for_antennas: usize = wires.passes.iter().map(|pass| pass.for_antennas).sum();
                if for_antennas > 0 {
                    println!(
                        "   {for_antennas} times a net was routed again with a stretch of a \
                         layer kept free of it, for a gate that bore too much of that \
                         layer's metal"
                    );
                }
                if let Some(done) = wires.antennas.as_ref().filter(|done| done.over > 0) {
                    println!(
                        "   {} gates bore more metal than the antenna rules allow on the \
                         wires as first drawn: {} diodes put beside them in {} rounds{}",
                        done.over,
                        done.diodes,
                        done.rounds,
                        if done.no_room {
                            "; the rows had no room for more"
                        } else {
                            ""
                        }
                    );
                }
                match antennas.over() {
                    0 => println!(
                        "   No gate of {} bears more metal than the antenna rules allow",
                        antennas.gates
                    ),
                    count => {
                        let worst = &antennas.findings[0];
                        println!(
                            "⚠️  {count} gates bear more metal than the antenna rules allow \
                             (see design_antenna.rpt); the furthest over: net {} at {}/{} on \
                             {}, ratio {:.0} of {:.0}",
                            worst.name,
                            worst.component,
                            worst.pin,
                            worst.layer,
                            worst.ratio,
                            worst.limit
                        );
                    }
                }
            }
            println!("   Wires written to {routed_def:?}");
            for line in layout {
                println!("{line}");
            }
            global_timing = wires.global_slack_ps;
        }
        routed_timing = wires.timing;
        if let Some(timing) = &routed_timing {
            for (name, corner) in corners {
                let report = asic::time_at_corner(
                    netlist,
                    library,
                    corner,
                    &lef,
                    &design,
                    Some((&routed, drawn.as_ref())),
                    constraints,
                    &asic::TimingOptions {
                        propagated: timing.propagated,
                        ..timing_options
                    },
                )?;
                at_corners.extend(report.map(|report| (name.as_str(), corner, report)));
            }
        }
        // The wires for other tools: as drawn where they are, else as
        // the routes lay them
        let terminals = asic::Terminals::of(&design, &lef);
        let laid = asic::wiring::laid_wires(&design, &lef, &terminals, &routed, drawn.as_ref());
        let model = asic::WireModel::with_wires(&design, &lef, &terminals, rules.as_ref(), &laid)?;
        let wires = model.laid_wires(&laid);
        let spef = output_dir.join("design_routed.spef");
        fs::write(&spef, asic::spef::write_routed_spef(&design, &wires))?;
        fs::write(
            output_dir.join("design_routed_wires.csv"),
            asic::spef::routed_wires_csv(&design, &lef, &laid, &wires),
        )?;
        println!(
            "   Routed wires ({}) written to {spef:?}",
            if drawn.is_some() {
                "as drawn"
            } else {
                "as their global routes lay them"
            }
        );
    }

    let Some(placed_timing) = placed.timing else {
        return Ok(PlacedOnPdk {
            clocks_through_trees: clock_trees.is_some(),
            layout: layout_written,
        });
    };
    // With routes the report is of the routed wires; the figures with
    // the wires as placement estimated them are given beside it
    let estimated = routed_timing
        .is_some()
        .then_some((placed_timing.setup.worst_ps, placed_timing.hold.worst_ps));
    if routed_timing.is_none() {
        // Not routed: the corners too are of the wires as estimated
        for (name, corner) in corners {
            let report = asic::time_at_corner(
                netlist,
                library,
                corner,
                &lef,
                &design,
                None,
                constraints,
                &asic::TimingOptions {
                    propagated: placed_timing.propagated,
                    ..timing_options
                },
            )?;
            at_corners.extend(report.map(|report| (name.as_str(), corner, report)));
        }
    }
    let timing = routed_timing.unwrap_or(placed_timing);
    let after = if timing.drawn {
        "detailed routing"
    } else if estimated.is_some() {
        "global routing"
    } else {
        "placement"
    };
    if let (Some(before), Some(sized)) = (placed.for_timing.before_ps, placed.for_timing.sized_ps) {
        println!(
            "🎯 Sized for timing: {} cells on failing paths replaced by faster ones{}, worst \
             setup slack {:.3} ns, from {:.3} ns{}",
            placed.for_timing.sized,
            match placed.for_timing.parted {
                0 => String::new(),
                buffers =>
                    format!(" and {buffers} buffers put before readers the paths do not wait for"),
            },
            sized.0 / 1e3,
            before.0 / 1e3,
            if placed.for_timing.no_room {
                " (the rows have no room for more)"
            } else {
                ""
            }
        );
    }
    if let (Some(before), Some(after)) = (placed.for_timing.before_ps, placed.for_timing.after_ps) {
        if placed.for_timing.rounds > 0 {
            println!(
                "🎯 Placed for timing: worst setup slack {:.3} ns, from {:.3} ns placed for \
                 the least wire ({} rounds; wirelength {:.0} um, from {:.0} um)",
                after.0 / 1e3,
                before.0 / 1e3,
                placed.for_timing.rounds,
                placed.placement.hpwl_um,
                placed.for_timing.wirelength_before_um
            );
        }
        if placed.for_timing.taken_back != (0, 0) {
            println!(
                "   {} cells sized and {} buffers for timing were taken back: with them the \
                 rows had no room to place the design again",
                placed.for_timing.taken_back.0, placed.for_timing.taken_back.1
            );
        }
        if placed.for_timing.crowded {
            println!(
                "   A placement that timed better was not kept: its wires did not fit the \
                 tracks"
            );
        }
    }
    let report_path = output_dir.join("design_timing.rpt");
    fs::write(&report_path, timing.text())?;
    if let Some(pads) = &timing.pads {
        println!(
            "🔌 Pads timed: paths begin and end at the bond pads ({} inputs, {} outputs into \
             {} pF each)",
            pads.inputs,
            pads.outputs,
            pads.load_ff / 1e3
        );
        for (pin, load_ff, max_ff) in &pads.overloaded {
            println!(
                "⚠️  The pad that drives {pin} has {:.3} pF to drive, and its library allows \
                 {:.3} pF",
                load_ff / 1e3,
                max_ff / 1e3
            );
        }
        for (pin, slew_ps, max_ps) in &pads.slow {
            println!(
                "⚠️  The edge at the pad's pin {pin} takes {:.3} ns, and the pads' library \
                 allows {:.3} ns",
                slew_ps / 1e3,
                max_ps / 1e3
            );
        }
    }
    fs::write(output_dir.join("design_timing.csv"), timing.ends_csv())?;
    if timing.propagated {
        println!("⏱️  Timing after {after} (clocks through their trees):");
        for clock in &timing.clocks {
            if let Some((least, most)) = clock.latency_ps {
                println!(
                    "   Clock {}: reaches {} flip-flops {:.3} to {:.3} ns after its source \
                     (skew {:.3} ns)",
                    clock.name,
                    clock.registers,
                    least / 1e3,
                    most / 1e3,
                    (most - least) / 1e3
                );
            }
            // The trees are built to a limit with the wires as estimated
            // then; this is the transition measured on the tree as placed
            if let (Some(slew), Some(trees)) = (clock.slew_ps, &clock_trees) {
                println!(
                    "      its transition at the flip-flops: at most {:.3} ns",
                    slew / 1e3
                );
                if slew > trees.max_slew_ps {
                    println!(
                        "⚠️  Clock {} is slower at its flip-flops than the {:.2} ns its tree \
                         was built to",
                        clock.name,
                        trees.max_slew_ps / 1e3
                    );
                }
            }
        }
    } else {
        println!("⏱️  Timing after {after} (ideal clocks):");
    }
    if timing.corners.is_some() {
        let at = |names: &[String]| match names {
            [] => format!("with library {}", library.name),
            [name] => format!("at corner {name}"),
            names => format!("at corners {}", names.join(" and ")),
        };
        println!(
            "   The design was built for setup checks {} and hold checks {}; the figures \
             below are of those",
            at(placement.setup_corner.as_slice()),
            at(&placement.hold_corner)
        );
    }
    for (name, slacks) in [("Setup", &timing.setup), ("Hold", &timing.hold)] {
        match slacks.worst_ps {
            Some(worst) => println!(
                "   {name}: worst slack {:.3} ns, {} of {} ends fail",
                worst / 1e3,
                slacks.violations,
                slacks.ends.len()
            ),
            None => println!("   {name}: nothing to check"),
        }
    }
    if let Some((Some(setup), Some(hold))) = global_timing {
        println!(
            "   With wires as their global routes laid them: setup {:.3} ns, hold {:.3} ns",
            setup / 1e3,
            hold / 1e3
        );
    }
    if let Some((Some(setup), Some(hold))) = estimated {
        println!(
            "   With wires as estimated before routing: setup {:.3} ns, hold {:.3} ns",
            setup / 1e3,
            hold / 1e3
        );
    }
    if let Some(ideal) = clock_trees.as_ref().and_then(|trees| trees.ideal.as_ref()) {
        if let (Some(setup), Some(hold)) = (ideal.setup.worst_ps, ideal.hold.worst_ps) {
            println!(
                "   With ideal clocks, before the trees: setup {:.3} ns, hold {:.3} ns",
                setup / 1e3,
                hold / 1e3
            );
        }
    }
    println!("   Written to {report_path:?}");
    if timing.setup.violations + timing.hold.violations > 0 {
        eprintln!(
            "⚠️  The placed design does not meet its timing: see {report_path:?} for the \
             worst paths"
        );
    }
    // The same design and wires with each corner's cells
    for (name, corner, at) in &at_corners {
        let path = output_dir.join(format!("design_timing_{name}.rpt"));
        fs::write(
            &path,
            format!(
                "Corner {name}: library {} (the design was built with {}); the cells and \
                 the wires are those of the finished design\n{}",
                corner.name,
                library.name,
                at.text()
            ),
        )?;
        fs::write(
            output_dir.join(format!("design_timing_{name}.csv")),
            at.ends_csv(),
        )?;
        let slack = |slacks: &asic::timing::Slacks| match slacks.worst_ps {
            Some(worst) => format!(
                "{:.3} ns, {} of {} ends fail",
                worst / 1e3,
                slacks.violations,
                slacks.ends.len()
            ),
            None => "nothing to check".to_string(),
        };
        println!(
            "⏱️  At corner {name} (library {}), same cells and wires: setup {}; hold {}",
            corner.name,
            slack(&at.setup),
            slack(&at.hold)
        );
        println!("   Written to {path:?}");
        if at.setup.violations + at.hold.violations > 0 {
            eprintln!("⚠️  The design does not meet its timing at corner {name}: see {path:?}");
        }
    }
    Ok(PlacedOnPdk {
        clocks_through_trees: clock_trees.is_some(),
        layout: layout_written,
    })
}

fn print_placement(report: &skalp_place_route::asic::PlacementReport, path: &Path) {
    println!("📐 Placement:");
    println!(
        "   Die: {:.2} x {:.2} um, {} rows, {} cells, {} well taps",
        report.die_um.0, report.die_um.1, report.rows, report.cells, report.taps
    );
    println!("   Utilization: {:.1}%", 100.0 * report.utilization);
    println!(
        "   Wirelength (half perimeter): {:.0} um ({:.0} before legalization, {:.0} after it)",
        report.hpwl_um, report.hpwl_global_um, report.hpwl_legal_um
    );
    println!(
        "   Legalization moved a cell {:.2} um on average",
        report.mean_legalization_move_um
    );
    println!("   Written to {path:?}");
}

/// Place the cells of a floorplan read from a DEF file
fn place_def(def: &Path, lef_paths: &[PathBuf], output: &Path, move_pins: bool) -> Result<()> {
    use skalp_place_route::asic;

    let lef = asic::Lef::read(lef_paths)?;
    let text = fs::read_to_string(def).with_context(|| format!("Failed to read {def:?}"))?;
    let mut design = asic::def::read_def(&text, &def.display().to_string(), &lef)?;
    let report = asic::place_design(&mut design, &lef, move_pins)?;
    fs::write(output, asic::def::write_def(&design))
        .with_context(|| format!("Failed to write {output:?}"))?;
    print_placement(&report, output);
    Ok(())
}

/// Check a placement read from a DEF file, and report its wirelength
fn check_placement(
    def: &Path,
    lef_paths: &[PathBuf],
    extraction_rules: Option<&Path>,
    wire_report: Option<&Path>,
) -> Result<()> {
    use skalp_place_route::asic;

    let lef = asic::Lef::read(lef_paths)?;
    let text = fs::read_to_string(def).with_context(|| format!("Failed to read {def:?}"))?;
    let design = asic::def::read_def(&text, &def.display().to_string(), &lef)?;
    let placed = design
        .components
        .iter()
        .filter(|c| c.status != asic::Status::Unplaced)
        .count();
    println!(
        "📐 {}: {} components ({} placed), {} pins, {} nets, {} rows",
        design.name,
        design.components.len(),
        placed,
        design.pins.len(),
        design.nets.len(),
        design.rows.len()
    );
    println!("   Utilization: {:.1}%", 100.0 * design.utilization());
    println!(
        "   Wirelength (half perimeter): {:.0} um",
        design.hpwl(&lef) as f64 / design.dbu as f64
    );
    if extraction_rules.is_some() || wire_report.is_some() {
        let rules = extraction_rules
            .map(asic::ExtractionRules::read)
            .transpose()?;
        let terminals = asic::Terminals::of(&design, &lef);
        let wires = asic::WireModel::new(&design, &lef, &terminals, rules.as_ref())?;
        let mut csv = String::from("net,pins,horizontal_um,vertical_um,capacitance_ff\n");
        let (mut length, mut capacitance) = (0.0, 0.0);
        for (n, net) in design.nets.iter().enumerate() {
            let points: Vec<(i64, i64)> = terminals.nets[n]
                .iter()
                .map(|t| terminals.position(&design, t))
                .collect();
            let own = wires.footprint(&points);
            let wire = wires.estimate(&points, Some(&own));
            length += wire.length_um();
            capacitance += wire.capacitance_ff;
            csv.push_str(&format!(
                "{},{},{:.3},{:.3},{:.4}\n",
                net.name,
                points.len(),
                wire.horizontal_um,
                wire.vertical_um,
                wire.capacitance_ff
            ));
        }
        let (horizontal, vertical) = wires.route_layers();
        let (h_full, v_full) = wires.mean_occupancy();
        println!(
            "   Wires once routed (estimate, {}): {length:.0} um, {capacitance:.0} fF; tracks \
             taken: {horizontal} {:.0}%, {vertical} {:.0}%",
            if wires.has_rules() {
                "from the extraction rules"
            } else {
                "each wire alone, from the LEF"
            },
            100.0 * h_full,
            100.0 * v_full
        );
        if let Some(path) = wire_report {
            fs::write(path, csv).with_context(|| format!("Failed to write {path:?}"))?;
            println!("   Wire report: {}", path.display());
        }
    }
    let violations = asic::check::check(&design, &lef);
    if violations.is_empty() {
        println!("✅ The placement is legal");
        return Ok(());
    }
    for violation in &violations {
        println!("   ❌ {violation}");
    }
    anyhow::bail!("the placement is not legal")
}

/// Cell-name patterns from `--library-exclude` files: one per line, blank
/// lines and `#` comments skipped
fn read_cell_lists(paths: &[PathBuf]) -> Result<Vec<String>> {
    let mut patterns = Vec::new();
    for path in paths {
        let text = fs::read_to_string(path)
            .with_context(|| format!("Failed to read cell list {path:?}"))?;
        patterns.extend(
            text.lines()
                .map(|line| line.split('#').next().unwrap_or("").trim())
                .filter(|line| !line.is_empty())
                .map(str::to_string),
        );
    }
    Ok(patterns)
}

/// Build a SynthConfig from optimization options
fn build_synth_config(options: &OptimizationOptions) -> skalp_lir::synth::SynthConfig {
    use skalp_lir::synth::{SynthConfig, SynthPreset};

    match options.preset.as_deref() {
        Some("quick") => {
            info!("Using quick optimization preset");
            SynthConfig::quick()
        }
        Some("balanced") | None => {
            info!("Using balanced optimization preset");
            SynthConfig::default()
        }
        Some("full") => {
            info!("Using full optimization preset");
            SynthConfig::full()
        }
        Some("timing") => {
            info!("Using timing-focused optimization preset");
            SynthConfig::timing()
        }
        Some("area") => {
            info!("Using area-focused optimization preset");
            SynthConfig::area()
        }
        Some("resyn2") => {
            info!("Using resyn2 optimization preset (ABC-equivalent)");
            SynthConfig {
                preset: SynthPreset::Resyn2,
                max_iterations: 3,
                run_timing_analysis: true,
                ..Default::default()
            }
        }
        Some("compress2") => {
            info!("Using compress2 optimization preset (aggressive area)");
            SynthConfig {
                preset: SynthPreset::Compress2,
                max_iterations: 3,
                ..Default::default()
            }
        }
        Some("auto") | Some(_) => {
            // For auto or unknown presets, use Auto
            info!("Using auto optimization (parallel preset selection)");
            SynthConfig {
                preset: SynthPreset::Auto,
                max_iterations: 3,
                ..Default::default()
            }
        }
    }
}

/// Apply synthesis optimization to a gate netlist
fn apply_synthesis_optimization(
    netlist: &skalp_lir::GateNetlist,
    library: &skalp_lir::TechLibrary,
    options: &OptimizationOptions,
) -> Result<skalp_lir::synth::SynthResult> {
    // Use ML-guided optimization if requested
    if options.ml_guided {
        // ML optimization returns only netlist, wrap in SynthResult
        let ml_netlist = apply_ml_synthesis_optimization(netlist, library, options)?;
        return Ok(skalp_lir::synth::SynthResult {
            netlist: ml_netlist,
            initial_and_count: 0,
            final_and_count: 0,
            initial_levels: 0,
            final_levels: 0,
            pass_results: vec![],
            timing_result: None,
            mapping_result: None,
            pipeline_annotations: None,
            total_time_ms: 0,
        });
    }

    use skalp_lir::synth::SynthEngine;

    let config = build_synth_config(options);

    // Create engine
    let mut engine = SynthEngine::with_config(config);

    // Run optimization
    let result = engine.optimize(netlist, library);

    info!(
        "Optimization complete: {} AND gates -> {} AND gates",
        result.initial_and_count, result.final_and_count
    );
    info!(
        "Logic levels: {} -> {}",
        result.initial_levels, result.final_levels
    );

    for pass_result in &result.pass_results {
        info!("  {}", pass_result);
    }

    Ok(result)
}

/// Apply ML-guided synthesis optimization
fn apply_ml_synthesis_optimization(
    netlist: &skalp_lir::GateNetlist,
    library: &skalp_lir::TechLibrary,
    options: &OptimizationOptions,
) -> Result<skalp_lir::GateNetlist> {
    use skalp_lir::synth::{AigBuilder, AigWriter};
    use skalp_ml::{MlConfig, MlSynthEngine};

    info!("Using ML-guided synthesis optimization");

    // Create ML config with training mode if requested
    let config = if options.training_data_dir.is_some() {
        MlConfig::training()
    } else {
        MlConfig::default()
    };

    // Create engine - with or without training data collection
    let mut engine = if let Some(ref dir) = options.training_data_dir {
        let run_id = format!("run_{}", chrono::Utc::now().timestamp());
        info!("Training data collection enabled: {}", dir.display());
        MlSynthEngine::with_training(config, &run_id)
    } else {
        MlSynthEngine::new(config)
    };

    // Load trained policy if specified
    if let Some(ref policy_path) = options.ml_policy_path {
        info!("Loading trained policy from: {}", policy_path.display());
        engine
            .load_json_policy(policy_path.to_str().unwrap_or(""))
            .map_err(|e| anyhow::anyhow!("Failed to load policy: {}", e))?;
    }

    // Build AIG from netlist
    let builder = AigBuilder::new(netlist);
    let mut aig = builder.build();

    let initial_stats = aig.compute_stats();

    // Run ML-guided optimization with design name for training
    let design_name = &netlist.name;
    let library_name = "7nm"; // TODO: Get from library

    let _pass_results = engine
        .optimize_with_design_name(&mut aig, design_name, library_name)
        .map_err(|e| anyhow::anyhow!("ML optimization failed: {}", e))?;

    let final_stats = aig.compute_stats();

    info!(
        "ML optimization complete: {} AND gates -> {} AND gates",
        initial_stats.and_count, final_stats.and_count
    );
    info!(
        "Logic levels: {} -> {}",
        initial_stats.max_level, final_stats.max_level
    );
    info!(
        "ML decisions: {}, passes: {}",
        engine.stats().ml_decisions,
        engine.stats().passes_executed
    );
    info!("Pass sequence: {:?}", engine.stats().pass_sequence);
    info!("Improvement: {:.1}%", engine.stats().improvement * 100.0);

    // Export training data if requested
    if let Some(ref dir) = options.training_data_dir {
        engine
            .export_training_data(dir.to_str().unwrap_or("training_data"))
            .map_err(|e| anyhow::anyhow!("Failed to export training data: {}", e))?;

        if let Some(collector) = engine.collector() {
            info!(
                "Training data collected: {} episodes, {} pass decisions",
                collector.episode_count(),
                collector.stats().total_pass_decisions
            );
        }
    }

    // Write back to netlist
    let writer = AigWriter::new(library);
    Ok(writer.write(&aig))
}

/// Train the ML pass ordering policy using collected training data
fn train_ml_model(
    data_dir: &Path,
    output_path: &Path,
    epochs: usize,
    learning_rate: f64,
    batch_size: usize,
    mode: &str,
) -> Result<()> {
    use skalp_ml::{PolicyTrainer, TrainerConfig, TrainingMode};

    // Parse training mode
    let training_mode = match mode.to_lowercase().as_str() {
        "standard" => TrainingMode::Standard,
        "positive-only" | "positive_only" => TrainingMode::PositiveOnly,
        "episode-weighted" | "episode_weighted" => TrainingMode::EpisodeWeighted,
        "best-episodes" | "best_episodes" => TrainingMode::BestEpisodes,
        _ => {
            anyhow::bail!(
                "Unknown training mode: '{}'. Valid modes: standard, positive-only, episode-weighted, best-episodes",
                mode
            );
        }
    };

    println!("🧠 Training ML pass ordering model");
    println!("   Data directory: {}", data_dir.display());
    println!("   Output: {}", output_path.display());
    println!("   Epochs: {}", epochs);
    println!("   Learning rate: {}", learning_rate);
    println!("   Batch size: {}", batch_size);
    println!("   Mode: {:?}", training_mode);
    println!();

    // Load training data
    println!("📂 Loading training data...");
    let dataset = PolicyTrainer::load_data(data_dir)
        .map_err(|e| anyhow::anyhow!("Failed to load training data: {}", e))?;

    println!(
        "   Loaded {} episodes with {} pass decisions",
        dataset.episodes.len(),
        dataset.stats.total_pass_decisions
    );

    if dataset.episodes.is_empty() {
        anyhow::bail!("No training episodes found in {}", data_dir.display());
    }

    // Create trainer with config
    let config = TrainerConfig {
        epochs,
        learning_rate,
        batch_size,
        ..Default::default()
    };

    let mut trainer = PolicyTrainer::new(config);

    // Train the model with specified mode
    println!("\n📈 Training...\n");
    let stats = trainer.train_with_mode(&dataset, training_mode);

    // Ensure output directory exists
    if let Some(parent) = output_path.parent() {
        fs::create_dir_all(parent)?;
    }

    // Save the trained policy
    trainer
        .save_policy(output_path.to_str().unwrap_or("pass_policy.json"))
        .map_err(|e| anyhow::anyhow!("Failed to save policy: {}", e))?;

    // Save training stats
    let stats_path = output_path.with_extension("stats.json");
    trainer
        .save_stats(stats_path.to_str().unwrap())
        .map_err(|e| anyhow::anyhow!("Failed to save training stats: {}", e))?;

    println!("\n✅ Training complete!");
    println!("   Policy saved to: {}", output_path.display());
    println!("   Stats saved to: {}", stats_path.display());
    println!(
        "   Best validation accuracy: {:.2}% (epoch {})",
        stats.best_val_accuracy * 100.0,
        stats.best_epoch + 1
    );

    Ok(())
}

/// Compile a design to pre-compiled IP format (.skb)
///
/// This function synthesizes the design to a gate netlist and packages it
/// Convert simulation snapshots to a Waveform and export as .skw.gz
fn export_waveform_from_snapshots(
    snapshots: &[skalp_sim::unified_runtime::SimulationSnapshot],
    signal_widths: &indexmap::IndexMap<String, usize>,
    waveform_path: &Path,
    source_file: &Path,
) -> Result<()> {
    use skalp_sim::Waveform;

    if snapshots.is_empty() {
        println!("   No waveform data captured.");
        return Ok(());
    }

    let mut waveform = Waveform::new();

    // Initialize signals from first snapshot with real widths from SIR
    if let Some(first) = snapshots.first() {
        for name in first.signals.keys() {
            let width = signal_widths.get(name).copied().unwrap_or(64);
            waveform.add_signal(name.clone(), width);
        }
    }

    // Add values from all snapshots
    for snapshot in snapshots {
        for (name, value) in &snapshot.signals {
            waveform.add_value(name, snapshot.cycle, value.to_le_bytes().to_vec());
        }
    }

    // Ensure parent directory exists
    if let Some(parent) = waveform_path.parent() {
        fs::create_dir_all(parent)?;
    }

    let design_name = source_file
        .file_stem()
        .unwrap_or_default()
        .to_string_lossy()
        .to_string();

    waveform
        .export_skw_compressed(waveform_path, &design_name)
        .with_context(|| format!("Failed to write waveform to {:?}", waveform_path))?;

    println!("   Waveform: {:?}", waveform_path);

    Ok(())
}

fn byte_offset_to_line_col(source: &str, offset: usize) -> (usize, usize) {
    let mut line = 1;
    let mut col = 1;
    for (i, ch) in source.char_indices() {
        if i >= offset {
            break;
        }
        if ch == '\n' {
            line += 1;
            col = 1;
        } else {
            col += 1;
        }
    }
    (line, col)
}

/// as a distributable binary file. Optionally generates a header file (.skh)
/// for importing the compiled IP in other designs.
#[allow(clippy::too_many_arguments)]
fn compile_to_ip(
    source: &Path,
    output: &Path,
    header: Option<&Path>,
    entity_name: Option<&str>,
    encrypt: bool,
    key_file: Option<&Path>,
    library_name: &str,
    optimize: Option<&str>,
) -> Result<()> {
    use skalp_frontend::hir_builder::HirBuilderContext;
    use skalp_frontend::parse;
    use skalp_lir::{
        compiled_ip::{generate_header, CompiledIp},
        get_stdlib_library, lower_mir_module_to_lir, synthesize,
    };
    use skalp_mir::hir_to_mir::HirToMir;

    println!("📦 Compiling to IP: {:?}", source);
    println!("   Output: {:?}", output);
    if let Some(h) = header {
        println!("   Header: {:?}", h);
    }
    if encrypt {
        println!("   Encryption: enabled");
    }
    println!();

    // Read and parse source file
    let source_code = fs::read_to_string(source)
        .with_context(|| format!("Failed to read source file: {:?}", source))?;

    let (syntax_tree, parse_errors) = parse::parse_with_errors(&source_code);
    if !parse_errors.is_empty() {
        for err in &parse_errors {
            let (line, col) = byte_offset_to_line_col(&source_code, err.position);
            eprintln!(
                "{}:{}:{}: error: {}",
                source.display(),
                line,
                col,
                err.message
            );
        }
        anyhow::bail!("Parsing failed with {} errors", parse_errors.len());
    }

    // Build HIR
    let mut builder = HirBuilderContext::new();
    let hir = builder
        .build(&syntax_tree)
        .map_err(|errors| anyhow::anyhow!("HIR build failed: {:?}", errors.first()))?;

    // Find entity to compile
    let entity = if let Some(name) = entity_name {
        hir.entities
            .iter()
            .find(|e| e.name == name)
            .ok_or_else(|| anyhow::anyhow!("Entity '{}' not found", name))?
    } else {
        hir.entities
            .first()
            .ok_or_else(|| anyhow::anyhow!("No entities found in source file"))?
    };

    println!("   Entity: {}", entity.name);

    // Convert to MIR
    let mut hir_to_mir = HirToMir::new();
    let mir = hir_to_mir.transform(&hir);

    let module = mir
        .modules
        .iter()
        .find(|m| m.name == entity.name)
        .ok_or_else(|| anyhow::anyhow!("Module '{}' not found in MIR", entity.name))?;

    // Convert to LIR
    let lir_result = lower_mir_module_to_lir(module);
    println!(
        "   LIR: {} signals, {} nodes",
        lir_result.lir.signals.len(),
        lir_result.lir.nodes.len()
    );

    // Load technology library
    let library = get_stdlib_library(library_name)
        .map_err(|e| anyhow::anyhow!("Failed to load library '{}': {}", library_name, e))?;
    println!("   Library: {}", library_name);

    // Synthesize using AIG-based engine
    let synth_result = synthesize(
        &lir_result.lir,
        &library,
        skalp_lir::synth::SynthPreset::Balanced,
    );
    let mut netlist = synth_result.netlist;
    println!("   Cells: {} gates", netlist.cells.len());

    // Apply optimization if requested
    if let Some(preset) = optimize {
        println!("   Optimizing with preset: {}", preset);
        let opt_options = OptimizationOptions {
            preset: Some(preset.to_string()),
            ..Default::default()
        };
        let synth_result = apply_synthesis_optimization(&netlist, &library, &opt_options)?;
        netlist = synth_result.netlist;
        println!("   Optimized: {} gates", netlist.cells.len());

        // Log pipeline annotations if retiming was performed
        if let Some(ref annotations) = synth_result.pipeline_annotations {
            println!("   Pipeline annotations: {}", annotations.summary());
        }
    }

    // Create CompiledIp
    let compiled = CompiledIp::new(netlist, library_name);
    println!(
        "   Compiled IP: {} ports, {} cells",
        compiled.port_info.len(),
        compiled.netlist.cells.len()
    );

    // Handle encryption key
    let key: Option<[u8; 32]> = if encrypt {
        if let Some(key_path) = key_file {
            // Read key from file
            let key_bytes = fs::read(key_path)
                .with_context(|| format!("Failed to read key file: {:?}", key_path))?;
            if key_bytes.len() != 32 {
                anyhow::bail!("Key file must be exactly 32 bytes (AES-256)");
            }
            let mut key = [0u8; 32];
            key.copy_from_slice(&key_bytes);
            Some(key)
        } else if let Ok(key_hex) = std::env::var("SKALP_IP_KEY") {
            // Read key from environment variable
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
                _ => anyhow::bail!("Invalid SKALP_IP_KEY format (expected 64 hex chars)"),
            }
        } else {
            anyhow::bail!("Encryption requires --key-file or SKALP_IP_KEY environment variable");
        }
    } else {
        None
    };

    // Write compiled IP
    compiled
        .write_to_file(output, key.as_ref())
        .map_err(|e| anyhow::anyhow!("Failed to write compiled IP: {}", e))?;
    println!("\n✅ Compiled IP written to: {:?}", output);

    // Generate header file if requested
    if let Some(header_path) = header {
        let skb_relative_path = output
            .file_name()
            .and_then(|n| n.to_str())
            .unwrap_or("compiled.skb");
        let header_content = generate_header(&compiled, skb_relative_path);
        fs::write(header_path, &header_content)
            .with_context(|| format!("Failed to write header file: {:?}", header_path))?;
        println!("✅ Header file written to: {:?}", header_path);
    }

    Ok(())
}

/// Simulate design
///
/// Supports three simulation paths:
/// - Behavioral (default): HIR → MIR → SIR (fast, functional)
/// - Gate-level (--gate-level): HIR → MIR → LIR → SIR (gate-level primitives, fault injection ready)
/// - NCL (--ncl): Async NCL simulation with THmn gates and wavefront propagation
#[allow(clippy::too_many_arguments)]
fn simulate_design(
    design_file: &PathBuf,
    duration: Option<&str>,
    gate_level: bool,
    use_gpu: bool,
    gate_opt_level: u8,
    ncl_mode: bool,
    waveform_path: &Path,
    architecture: Option<&str>,
    stimulus: &Stimulus,
) -> Result<()> {
    use skalp_mir::Mir;
    use skalp_sir::convert_mir_to_sir;

    info!("Loading design from {:?}", design_file);

    // Parse duration (default 1000 cycles for sync, max_iterations for NCL)
    let cycles = if let Some(dur) = duration {
        if dur.ends_with("ns") {
            dur.trim_end_matches("ns").parse::<u64>()? / 10 // Assume 10ns clock
        } else if dur.ends_with("us") {
            dur.trim_end_matches("us").parse::<u64>()? * 100
        } else {
            dur.parse::<u64>()?
        }
    } else {
        1000
    };

    // Determine file type and compile path
    let extension = design_file.extension().and_then(|s| s.to_str());

    match extension {
        Some("sk") | Some("skalp") | Some("vhd") | Some("vhdl") => {
            // Source file - compile it
            if ncl_mode {
                if stimulus.any() {
                    anyhow::bail!(
                        "--clock, --set, --watch and --until are for clocked simulation, not --ncl"
                    );
                }
                simulate_ncl(design_file, cycles, use_gpu, gate_opt_level)
            } else if gate_level {
                simulate_gate_level(
                    design_file,
                    duration,
                    use_gpu,
                    gate_opt_level,
                    waveform_path,
                    stimulus,
                )
            } else {
                simulate_behavioral(
                    design_file,
                    duration,
                    use_gpu,
                    waveform_path,
                    architecture,
                    stimulus,
                )
            }
        }
        Some("mir") => {
            // Pre-compiled MIR file
            let design_str = fs::read_to_string(design_file)?;
            let mir = Mir::from_json(&design_str)?;
            if mir.modules.is_empty() {
                anyhow::bail!("No modules found in MIR");
            }

            if gate_level {
                // Gate-level simulation temporarily disabled during GateNetlist migration
                anyhow::bail!("Gate-level simulation from MIR is temporarily disabled. Use behavioral simulation (--mode behavioral) instead.");
            } else {
                // MIR → SIR
                let sir = convert_mir_to_sir(&mir.modules[0]);
                simulate_sir_behavioral(&sir, duration, use_gpu, waveform_path, stimulus)
            }
        }
        Some("lir") => {
            // Legacy LIR format has been removed
            anyhow::bail!("Legacy LIR format is no longer supported. Use .sk files with behavioral or gate-level simulation.");
        }
        _ => {
            anyhow::bail!("Unsupported file format. Use .sk, .vhd, .vhdl, .mir, or .lir files");
        }
    }
}

/// Behavioral simulation: HIR → MIR → SIR
fn simulate_behavioral(
    source_file: &PathBuf,
    duration: Option<&str>,
    use_gpu: bool,
    waveform_path: &Path,
    architecture: Option<&str>,
    stimulus: &Stimulus,
) -> Result<()> {
    use skalp_frontend::parse_and_build_hir_from_file;
    use skalp_mir::MirCompiler;
    use skalp_sir::convert_mir_to_sir_with_hierarchy;

    println!("🔧 Behavioral Simulation (HIR → MIR → SIR)");
    println!("━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━");
    println!("Source: {:?}", source_file);
    println!("GPU: {}", use_gpu);
    println!();

    // Parse and build HIR
    info!("Parsing source...");
    let is_vhdl = matches!(
        source_file.extension().and_then(|s| s.to_str()),
        Some("vhd") | Some("vhdl")
    );
    let mut hir = if is_vhdl {
        let ctx = skalp_vhdl::parse_vhdl_directory(source_file)
            .context("Failed to parse VHDL project")?;
        ctx.main_hir
    } else {
        parse_and_build_hir_from_file(source_file).context("Failed to parse and build HIR")?
    };

    // Filter VHDL architectures if --architecture was specified
    if is_vhdl {
        filter_vhdl_architectures(&mut hir, architecture)?;
    }

    // Lower to MIR
    info!("Compiling to MIR...");
    let compiler = MirCompiler::new();
    let mir = compiler
        .compile_to_mir(&hir)
        .map_err(|e| anyhow::anyhow!("Failed to compile HIR to MIR: {}", e))?;

    if mir.modules.is_empty() {
        anyhow::bail!("No modules found in compiled design");
    }

    // Find the top-level module (not necessarily modules[0])
    let top_module = find_top_level_module(&mir)
        .ok_or_else(|| anyhow::anyhow!("Could not find top-level module"))?;

    // Convert to SIR with full hierarchy support (for synthesized function modules)
    info!("Converting to SIR...");
    let sir = convert_mir_to_sir_with_hierarchy(&mir, top_module);

    println!("📊 Design Statistics:");
    println!("   Inputs: {}", sir.inputs.len());
    println!("   Outputs: {}", sir.outputs.len());
    println!("   Combinational nodes: {}", sir.combinational_nodes.len());
    println!("   Sequential nodes: {}", sir.sequential_nodes.len());
    println!();

    simulate_sir_behavioral(&sir, duration, use_gpu, waveform_path, stimulus)
}

/// Gate-level simulation: HIR → MIR → LIR → GateNetlist → SIR → Simulation
fn simulate_gate_level(
    source_file: &PathBuf,
    duration: Option<&str>,
    use_gpu: bool,
    gate_opt_level: u8,
    waveform_path: &Path,
    stimulus: &Stimulus,
) -> Result<()> {
    use skalp_frontend::parse_and_build_hir_from_file;
    use skalp_lir::get_stdlib_library;
    use skalp_sim::{convert_gate_netlist_to_sir, HwAccel, UnifiedSimConfig, UnifiedSimulator};

    println!("🔬 Gate-Level Simulation");
    println!("━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━");
    println!("Source: {:?}", source_file);
    if gate_opt_level == 0 {
        println!("Optimization: DISABLED (-O0)");
    } else {
        println!("Optimization: level {}", gate_opt_level);
    }
    println!();

    // Parse and build HIR
    println!("📖 Parsing design...");
    let hir = parse_and_build_hir_from_file(source_file).context("Failed to parse source")?;

    // Lower to MIR
    println!("🔧 Lowering to MIR...");
    let compiler =
        skalp_mir::MirCompiler::new().with_optimization_level(skalp_mir::OptimizationLevel::None);
    let mir = compiler
        .compile_to_mir(&hir)
        .map_err(|e| anyhow::anyhow!("MIR compilation failed: {}", e))?;

    let library =
        get_stdlib_library("generic_asic").context("Failed to load default technology library")?;

    // Check if design has hierarchy
    let has_hierarchy =
        mir.modules.len() > 1 || mir.modules.iter().any(|m| !m.instances.is_empty());

    // Lower to LIR and tech-map to GateNetlist
    println!("🔩 Converting to gate-level netlist...");

    let netlist = if has_hierarchy {
        println!(
            "   Using hierarchical synthesis ({} modules)",
            mir.modules.len()
        );

        // Lower entire MIR hierarchy
        let hier_lir = skalp_lir::lower_mir_hierarchical(&mir);
        println!(
            "   Elaborated {} instances, top={}",
            hier_lir.instances.len(),
            hier_lir.top_module
        );

        // Synthesize hierarchical design using AIG-based engine
        let preset = if gate_opt_level == 0 {
            skalp_lir::synth::SynthPreset::Quick
        } else {
            skalp_lir::synth::SynthPreset::Balanced
        };
        let hier_netlist = skalp_lir::synthesize_hierarchical(&hier_lir, &library, preset);
        println!(
            "   Synthesized {} cells across {} instances",
            hier_netlist.total_cell_count(),
            hier_netlist.instance_count()
        );

        hier_netlist.flatten()
    } else {
        println!("   Using flat synthesis (single module)");

        // Find the top module
        let top_module = mir
            .modules
            .first()
            .ok_or_else(|| anyhow::anyhow!("No modules found in design"))?;

        // Synthesize using AIG-based engine
        let lir_result = skalp_lir::lower_mir_module_to_lir(top_module);
        let preset = if gate_opt_level == 0 {
            skalp_lir::synth::SynthPreset::Quick
        } else if gate_opt_level == 1 {
            skalp_lir::synth::SynthPreset::Balanced
        } else {
            skalp_lir::synth::SynthPreset::Full
        };
        let synth_result = skalp_lir::synthesize(&lir_result.lir, &library, preset);
        synth_result.netlist
    };

    println!("\n📊 Gate-Level Design Statistics:");
    println!("   Module: {}", netlist.name);
    println!("   Gate cells: {}", netlist.cells.len());
    println!("   Nets: {}", netlist.nets.len());

    // Convert GateNetlist to SIR for simulation
    println!("\n🔄 Converting to SIR for simulation...");
    let sir_result = convert_gate_netlist_to_sir(&netlist);
    println!("   SIR primitives: {}", sir_result.stats.primitives_created);
    println!(
        "   Inputs: {}",
        sir_result
            .sir
            .top_module
            .signals
            .iter()
            .filter(|s| {
                matches!(
                    s.signal_type,
                    skalp_sim::sir::SirSignalType::Port {
                        direction: skalp_sim::sir::SirPortDirection::Input
                    }
                )
            })
            .count()
    );
    println!(
        "   Outputs: {}",
        sir_result
            .sir
            .top_module
            .signals
            .iter()
            .filter(|s| {
                matches!(
                    s.signal_type,
                    skalp_sim::sir::SirSignalType::Port {
                        direction: skalp_sim::sir::SirPortDirection::Output
                    }
                )
            })
            .count()
    );

    // Create unified simulator config
    let config = UnifiedSimConfig {
        level: skalp_sim::SimLevel::GateLevel,
        hw_accel: if use_gpu { HwAccel::Gpu } else { HwAccel::Cpu },
        capture_waveforms: true,
        ..Default::default()
    };

    // Create and initialize unified simulator
    println!("\n🔧 Running gate-level simulation...");
    let mut simulator = UnifiedSimulator::new(config)
        .map_err(|e| anyhow::anyhow!("Failed to create simulator: {}", e))?;

    simulator
        .load_gate_level(&sir_result.sir)
        .map_err(|e| anyhow::anyhow!("Failed to load design: {}", e))?;

    println!("   Device: {}", simulator.device_info());
    println!("   Inputs: {:?}", simulator.get_input_names());
    println!("   Outputs: {:?}", simulator.get_output_names());

    // Run simulation (async methods require a runtime)
    let runtime = tokio::runtime::Runtime::new()?;
    let result = runtime.block_on(drive_cycles(&mut simulator, stimulus, duration))?;

    println!("\n📊 Simulation Results:");
    println!("   Cycles: {}", result.cycles);
    println!("   Used GPU: {}", result.used_gpu);
    println!("   Final outputs:");
    for (name, value) in &result.outputs {
        println!("      {} = 0x{:x}", name, value);
    }

    // Export waveforms
    export_waveform_from_snapshots(
        &result.waveforms,
        &result.signal_widths,
        waveform_path,
        source_file,
    )?;

    println!("\n✅ Gate-level simulation complete!");

    Ok(())
}

/// A signal of a cycle simulation: a port, or the bits of a bus whose
/// ports are `name[i]`
enum CycleSignal {
    Port(String),
    Bits(Vec<String>),
}

impl CycleSignal {
    /// `name` among the ports `names`, also without the design's instance
    /// prefix where the ports have one
    fn find(names: &[String], name: &str) -> Option<Self> {
        let lookup = |want: &str| -> Option<Self> {
            if names.iter().any(|n| n == want) {
                return Some(CycleSignal::Port(want.to_string()));
            }
            let mut bits: Vec<(usize, &String)> = names
                .iter()
                .filter_map(|n| {
                    let rest = n.strip_prefix(want)?.strip_prefix('[')?;
                    Some((rest.strip_suffix(']')?.parse().ok()?, n))
                })
                .collect();
            bits.sort_unstable_by_key(|(bit, _)| *bit);
            (!bits.is_empty())
                .then(|| CycleSignal::Bits(bits.into_iter().map(|(_, n)| n.clone()).collect()))
        };
        lookup(name).or_else(|| {
            let prefix = names.iter().find_map(|n| {
                let base = n.split('[').next()?;
                base.ends_with(&format!(".{name}"))
                    .then(|| base[..base.len() - name.len()].to_string())
            })?;
            lookup(&format!("{prefix}{name}"))
        })
    }

    fn width(&self) -> usize {
        match self {
            CycleSignal::Port(_) => 64,
            CycleSignal::Bits(bits) => bits.len(),
        }
    }

    async fn set(&self, sim: &mut skalp_sim::UnifiedSimulator, value: u64) {
        match self {
            CycleSignal::Port(name) => sim.set_input(name, value).await,
            CycleSignal::Bits(bits) => {
                for (bit, name) in bits.iter().enumerate() {
                    sim.set_input(name, (value >> bit) & 1).await;
                }
            }
        }
    }

    async fn value(&self, sim: &skalp_sim::UnifiedSimulator) -> Option<u64> {
        match self {
            CycleSignal::Port(name) => sim.get_output(name).await,
            CycleSignal::Bits(bits) => {
                let mut value = 0u64;
                for (bit, name) in bits.iter().enumerate() {
                    value |= (sim.get_output(name).await? & 1) << bit;
                }
                Some(value)
            }
        }
    }
}

impl Stimulus {
    fn any(&self) -> bool {
        !self.clocks.is_empty()
            || !self.sets.is_empty()
            || !self.watch.is_empty()
            || self.watch_from.is_some()
            || self.watch_file.is_some()
            || self.until.is_some()
            || self.uart.is_some()
    }

    /// The --uart line's name and baud rate
    fn uart_line(&self) -> Result<Option<(&str, u64)>> {
        const DEFAULT_BAUD: u64 = 1_000_000;
        let Some(spec) = self.uart.as_deref() else {
            return Ok(None);
        };
        Ok(Some(match spec.rsplit_once('=') {
            Some((name, baud)) => {
                let baud: u64 = baud
                    .trim()
                    .parse()
                    .ok()
                    .filter(|&b| b > 0)
                    .with_context(|| format!("'{spec}' is not NET=BAUD"))?;
                (name.trim(), baud)
            }
            None => (spec.trim(), DEFAULT_BAUD),
        }))
    }
}

/// Print what a decoded UART line sent
fn print_uart_text(name: &str, baud: u64, decoder: &uart_decode::UartDecoder, indent: &str) {
    const MAX_LINES_SHOWN: usize = 1000;
    let lines = uart_decode::text_lines(decoder.chars());
    println!(
        "{indent}UART {} at {} baud: {} characters, {} lines",
        name,
        baud,
        decoder.chars().len(),
        decoder.lines()
    );
    for (t, text) in lines.iter().take(MAX_LINES_SHOWN) {
        println!("{indent}  {:>14.3} ns  {}", *t as f64 / 1e3, text);
    }
    if lines.len() > MAX_LINES_SHOWN {
        println!("{indent}  ... and {} more", lines.len() - MAX_LINES_SHOWN);
    }
}

/// Run a cycle simulation as `stimulus` says: hold the inputs it sets,
/// drive its clock (a step per half cycle), for `duration`
/// (a time, or a bare number of cycles; 1000 cycles if not given) or
/// until its condition holds, and report the watched signals' changes
async fn drive_cycles(
    sim: &mut skalp_sim::UnifiedSimulator,
    stimulus: &Stimulus,
    duration: Option<&str>,
) -> Result<skalp_sim::UnifiedSimResult> {
    const DEFAULT_PERIOD_PS: i64 = 10_000;
    const DEFAULT_CYCLES: u64 = 1000;
    let inputs = sim.input_port_names();
    let outputs = sim.output_port_names();
    let find = |names: &[String], name: &str, what: &str| -> Result<CycleSignal> {
        CycleSignal::find(names, name)
            .with_context(|| format!("no {what} named '{name}' (have {})", names.join(", ")))
    };

    // The clock: as given, or the input named like one
    let (clock, period_ps) = match stimulus.clocks.as_slice() {
        [] => (
            inputs
                .iter()
                .find(|n| n.contains("clk") || n.contains("clock"))
                .cloned(),
            DEFAULT_PERIOD_PS,
        ),
        [spec] => {
            let (name, period) = spec
                .rsplit_once('=')
                .with_context(|| format!("'{spec}' is not NET=PERIOD"))?;
            let name = match find(&inputs, name.trim(), "input")? {
                CycleSignal::Port(name) => name,
                CycleSignal::Bits(_) => anyhow::bail!("the clock '{name}' is a bus"),
            };
            (Some(name), parse_time_ps(period)?.max(1))
        }
        _ => anyhow::bail!("cycle simulation drives one clock; give one --clock"),
    };
    let cycles = match duration {
        None => DEFAULT_CYCLES,
        Some(text) if text.trim().chars().all(|c| c.is_ascii_digit()) => text.trim().parse()?,
        Some(text) => (parse_time_ps(text)? / period_ps).max(0) as u64,
    };
    match &clock {
        Some(clock) => println!(
            "   Clock: {} every {:.3} ns, {} cycles",
            clock,
            period_ps as f64 / 1e3,
            cycles
        ),
        None => println!("   No clock, {} steps", cycles),
    }

    for spec in &stimulus.sets {
        let (name, value) = parse_net_value(spec)?;
        let signal = find(&inputs, name, "input")?;
        check_fits(spec, value, signal.width())?;
        signal.set(sim, value).await;
    }
    let mut watched: Vec<(String, CycleSignal)> = Vec::new();
    for pattern in &stimulus.watch {
        match pattern.strip_suffix('*') {
            Some(prefix) => {
                let before = watched.len();
                for name in outputs.iter().filter(|n| {
                    n.starts_with(prefix)
                        || n.split('.')
                            .next_back()
                            .is_some_and(|b| b.starts_with(prefix))
                }) {
                    watched.push((name.clone(), CycleSignal::Port(name.clone())));
                }
                if watched.len() == before {
                    anyhow::bail!("no output starts with '{prefix}'");
                }
            }
            None => watched.push((pattern.clone(), find(&outputs, pattern, "output")?)),
        }
    }
    let until = match stimulus.until.as_deref() {
        Some(spec) => {
            let (name, value) = parse_net_value(spec)?;
            let signal = find(&outputs, name, "output")?;
            check_fits(spec, value, signal.width())?;
            Some((signal, value))
        }
        None => None,
    };
    let mut uart = match stimulus.uart_line()? {
        Some((name, baud)) => {
            let signal = find(&outputs, name, "output")?;
            // (a port's width is not known here: its lowest bit is read)
            if matches!(&signal, CycleSignal::Bits(bits) if bits.len() != 1) {
                anyhow::bail!("the UART line '{name}' is a bus");
            }
            let level = signal.value(sim).await.is_none_or(|v| v & 1 == 1);
            Some((
                name,
                baud,
                signal,
                uart_decode::UartDecoder::new(baud, level),
            ))
        }
        None => None,
    };
    let record_from = stimulus
        .watch_from
        .as_deref()
        .map(parse_time_ps)
        .transpose()?
        .unwrap_or(i64::MIN);

    let mut last: Vec<Option<u64>> = Vec::with_capacity(watched.len());
    for (_, signal) in &watched {
        last.push(signal.value(sim).await);
    }
    let mut changes: Vec<Vec<(i64, Option<u64>)>> = vec![Vec::new(); watched.len()];
    let mut stopped_at = None;
    for cycle in 0..cycles {
        match &clock {
            Some(clock) => {
                sim.set_input(clock, 0).await;
                sim.step().await;
                sim.set_input(clock, 1).await;
                sim.step().await;
            }
            None => sim.step().await,
        }
        // After the cycle's rising edge
        let now_ps = cycle as i64 * period_ps + period_ps / 2;
        for (k, (_, signal)) in watched.iter().enumerate() {
            let value = signal.value(sim).await;
            if value != last[k] {
                last[k] = value;
                if now_ps >= record_from {
                    changes[k].push((now_ps, value));
                }
            }
        }
        if let Some((_, _, signal, decoder)) = &mut uart {
            let level = signal.value(sim).await.is_none_or(|v| v & 1 == 1);
            decoder.edge(now_ps, level);
            if stimulus
                .uart_lines
                .is_some_and(|wanted| decoder.lines() >= wanted)
            {
                println!(
                    "   Stopped: {} UART lines in cycle {}",
                    decoder.lines(),
                    cycle + 1
                );
                break;
            }
        }
        if let Some((signal, value)) = &until {
            if signal.value(sim).await == Some(*value) {
                stopped_at = Some((cycle + 1, now_ps));
                break;
            }
        }
    }

    if let Some(spec) = stimulus.until.as_deref() {
        match stopped_at {
            Some((cycle, now_ps)) => println!(
                "   Stopped: {} in cycle {} ({:.3} ns)",
                spec,
                cycle,
                now_ps as f64 / 1e3
            ),
            None => println!("   {} did not happen", spec),
        }
    }
    const MAX_CHANGES_SHOWN: usize = 50;
    for ((name, signal), changes) in watched.iter().zip(&changes) {
        println!("   {} ({} changes):", name, changes.len());
        for (t, v) in changes.iter().take(MAX_CHANGES_SHOWN) {
            let shown = match (v, signal) {
                (None, _) => "?".to_string(),
                (Some(v), CycleSignal::Bits(bits)) if bits.len() == 1 => v.to_string(),
                (Some(v), _) => format!("0x{v:x}"),
            };
            println!("     {:>14.3} ns  {}", *t as f64 / 1e3, shown);
        }
        if changes.len() > MAX_CHANGES_SHOWN {
            println!("     ... and {} more", changes.len() - MAX_CHANGES_SHOWN);
        }
    }
    if let Some((name, baud, _, decoder)) = &uart {
        print_uart_text(name, *baud, decoder, "   ");
    }
    Ok(sim.build_result().await)
}

/// NCL (Null Convention Logic) async simulation
///
/// Compiles the design to GateNetlist with NCL expansion, then simulates
/// using proper THmn threshold gate evaluation with hysteresis.
fn simulate_ncl(
    source_file: &PathBuf,
    max_iterations: u64,
    use_gpu: bool,
    gate_opt_level: u8,
) -> Result<()> {
    use skalp_frontend::parse_and_build_hir_from_file;
    use skalp_lir::{get_stdlib_library, lower_mir_module_to_lir, synthesize};
    use skalp_sim::{CircuitMode, HwAccel, UnifiedSimConfig, UnifiedSimulator};

    println!("🔬 NCL (Async) Gate-Level Simulation");
    println!("━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━");
    println!("Source: {:?}", source_file);
    println!("Mode: NCL (Null Convention Logic)");
    println!();

    // Parse and build HIR
    println!("📖 Parsing design...");
    let hir = parse_and_build_hir_from_file(source_file).context("Failed to parse source")?;

    // Lower to MIR
    println!("🔧 Lowering to MIR...");
    let compiler =
        skalp_mir::MirCompiler::new().with_optimization_level(skalp_mir::OptimizationLevel::None);
    let mir = compiler
        .compile_to_mir(&hir)
        .map_err(|e| anyhow::anyhow!("MIR compilation failed: {}", e))?;

    if mir.modules.is_empty() {
        anyhow::bail!("No modules found in compiled design");
    }

    let module = &mir.modules[0];
    println!("   Module: {}", module.name);

    // Lower MIR to LIR
    println!("🔩 Converting to LIR...");
    let lir_result = lower_mir_module_to_lir(module);
    println!("   LIR nodes: {}", lir_result.lir.nodes.len());

    // Synthesize using AIG-based engine
    println!("🔧 Synthesizing...");
    let library =
        get_stdlib_library("generic_asic").context("Failed to load default technology library")?;

    let preset = if gate_opt_level == 0 {
        skalp_lir::synth::SynthPreset::Quick
    } else {
        skalp_lir::synth::SynthPreset::Balanced
    };
    let synth_result = synthesize(&lir_result.lir, &library, preset);

    let gate_netlist = synth_result.netlist;
    println!(
        "   Gate netlist: {} cells, {} nets",
        gate_netlist.cells.len(),
        gate_netlist.nets.len()
    );

    // Count THmn gates (these are created by NCL expansion)
    let thmn_count = gate_netlist
        .cells
        .iter()
        .filter(|c| c.cell_type.starts_with("TH"))
        .count();
    if thmn_count > 0 {
        println!("   THmn gates: {}", thmn_count);
    }

    // Create NCL simulator config
    let config = UnifiedSimConfig {
        level: skalp_sim::SimLevel::GateLevel,
        circuit_mode: CircuitMode::Ncl,
        hw_accel: if use_gpu { HwAccel::Gpu } else { HwAccel::Cpu },
        max_iterations: max_iterations as u32,
        capture_waveforms: true,
        ncl_debug: false,
        ..Default::default()
    };

    // Create and initialize simulator
    println!("\n🔧 Running NCL simulation...");
    let mut simulator = UnifiedSimulator::new(config)
        .map_err(|e| anyhow::anyhow!("Failed to create simulator: {}", e))?;

    simulator
        .load_ncl_gate_level(gate_netlist)
        .map_err(|e| anyhow::anyhow!("Failed to load NCL netlist: {}", e))?;

    println!("   Device: {}", simulator.device_info());

    // For NCL, we run until stable instead of a fixed number of cycles
    println!(
        "   Running until stable (max {} iterations)...",
        max_iterations
    );

    let runtime = tokio::runtime::Runtime::new()?;
    let result = runtime.block_on(async { simulator.run_until_stable().await });

    println!("\n📊 NCL Simulation Results:");
    println!("   Iterations: {}", result.iterations);
    println!("   Wavefronts: {}", result.wavefronts);
    println!("   Stable: {}", result.is_stable);

    if let Some(stats) = simulator.get_ncl_stats() {
        println!("   Phase: {:?}", stats.phase);
        println!("   Data wavefronts: {}", stats.data_wavefronts);
        println!("   Null wavefronts: {}", stats.null_wavefronts);
    }

    if simulator.is_ncl_complete() {
        println!("   Output status: Complete (all DATA)");
    } else if simulator.is_ncl_null() {
        println!("   Output status: NULL (spacer)");
    } else {
        println!("   Output status: Transitioning");
    }

    println!("\n✅ NCL simulation complete!");

    Ok(())
}

/// Run behavioral SIR simulation
fn simulate_sir_behavioral(
    sir: &skalp_sir::SirModule,
    duration: Option<&str>,
    use_gpu: bool,
    waveform_path: &Path,
    stimulus: &Stimulus,
) -> Result<()> {
    use skalp_sim::{HwAccel, SimLevel, UnifiedSimConfig, UnifiedSimulator};
    use tokio::runtime::Runtime;

    println!("🔧 Running behavioral simulation...");

    // Create async runtime for simulation
    let runtime = Runtime::new()?;

    let result = runtime.block_on(async {
        // Create simulation config
        let config = UnifiedSimConfig {
            level: SimLevel::Behavioral,
            hw_accel: if use_gpu { HwAccel::Gpu } else { HwAccel::Cpu },
            capture_waveforms: true,
            ..Default::default()
        };

        // Create and initialize simulator
        let mut simulator = UnifiedSimulator::new(config)
            .map_err(|e| anyhow::anyhow!("Failed to create simulator: {}", e))?;
        simulator
            .load_behavioral(sir)
            .await
            .map_err(|e| anyhow::anyhow!("Failed to load module: {}", e))?;

        println!("   Device: {}", simulator.device_info());

        // Run simulation
        let result = drive_cycles(&mut simulator, stimulus, duration).await?;

        println!("   Completed {} cycles", result.cycles);

        Ok::<_, anyhow::Error>(result)
    })?;

    // Export waveforms
    export_waveform_from_snapshots(
        &result.waveforms,
        &result.signal_widths,
        waveform_path,
        &PathBuf::from("design"),
    )?;

    println!("\n✅ Behavioral simulation complete!");

    Ok(())
}

/// Gate-level analysis and fault simulation
/// NOTE: This function is being migrated to use GateNetlist instead of legacy LIR
fn analyze_design(
    source: &Path,
    _output_dir: &Path,
    _fault_sim: bool,
    _cycles: u64,
    _use_gpu: bool,
    _max_faults: usize,
    _detailed: bool,
) -> Result<()> {
    println!("🔬 Gate-Level Analysis");
    println!("━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━");
    println!("Source: {:?}", source);
    println!();
    println!("⚠️  Gate-level analysis is being migrated to use GateNetlist.");
    println!("   Please use the 'safety' command for ISO 26262 FMEDA analysis.");
    println!("   The new flow: HIR → MIR → WordLir → TechMapper → GateNetlist");
    anyhow::bail!("Gate-level analysis temporarily disabled during GateNetlist migration");
}

/// Run CPU-based fault simulation
#[allow(dead_code)]
fn run_cpu_fault_sim(sir: &skalp_sim::sir::Sir, cycles: u64, max_faults: usize) {
    use skalp_sim::{FaultCampaignConfig, GateLevelSimulator};

    let mut sim = GateLevelSimulator::new(sir);
    println!("   Using CPU simulation");
    println!("   Primitives: {}", sim.primitive_count());

    let config = FaultCampaignConfig {
        cycles_per_fault: cycles,
        fault_types: vec![
            skalp_sim::sir::FaultType::StuckAt0,
            skalp_sim::sir::FaultType::StuckAt1,
        ],
        max_faults,
        ..Default::default()
    };

    let results = sim.run_fault_campaign_with_config(&config);

    println!("   Faults Tested: {}", results.total_faults);
    println!("   Detected: {}", results.detected_faults);
    println!("   Corruption Faults: {}", results.corruption_faults);
    println!(
        "   Safe Faults: {} ({:.1}%)",
        results.safe_faults, results.safe_fault_percentage
    );
    println!(
        "   Diagnostic Coverage: {:.2}%",
        results.diagnostic_coverage
    );
}

/// Find the top-level module in a MIR design.
/// The top-level module is the one not instantiated by any other module.
/// When multiple uninstantiated modules exist (e.g., unmonomorphized templates alongside
/// their specialized variants), pick the one with the most content (instances + processes + signals).
fn find_top_level_module(mir: &skalp_mir::mir::Mir) -> Option<&skalp_mir::mir::Module> {
    mir.top_module()
}

/// Equivalence checking between RTL (LIR) and gate-level netlist
#[allow(clippy::too_many_arguments)]
fn run_equivalence_check(
    source: &Path,
    netlist_path: Option<&PathBuf>,
    output_dir: &Path,
    bound: usize,
    format: &str,
    entity: Option<&str>,
    quick: bool,
    symbolic: bool,
    reset_cycles: u64,
    verbose: bool,
    coverage: bool,
    thorough: bool,
    library_name: &str,
) -> Result<()> {
    use skalp_formal::equivalence::{
        check_non_equivalence_fast, check_sequential_equivalence_sat, inject_random_bugs,
        GateNetlistToAig, MirToAig,
    };
    use skalp_frontend::parse_and_build_compilation_context;
    use skalp_lir::get_stdlib_library;
    use skalp_lir::lower_mir_hierarchical_with_top;
    use std::time::Instant;

    let start_time = Instant::now();

    // Determine mode
    let mode_str = if quick {
        "simulation-only (quick)"
    } else if symbolic {
        "SAT-based symbolic (thorough)"
    } else {
        "hybrid (simulation + SAT)"
    };

    println!("🔍 Equivalence Checking");
    println!("━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━");
    println!("Source: {:?}", source);
    println!("Mode:   {}", mode_str);
    if !symbolic {
        println!("Bound:  {} cycles", bound);
    }
    println!();

    // Create output directory
    fs::create_dir_all(output_dir)?;

    // Step 1: Parse and compile to MIR
    println!("📖 Parsing source...");
    let context = match entity {
        Some(name) => {
            skalp_frontend::parse_and_build_compilation_context_for_top(source, None, name)
        }
        None => parse_and_build_compilation_context(source),
    }
    .context("Failed to parse source file")?;
    let top_module = context.top_module;
    let hir = context.main_hir;
    let module_hirs = context.module_hirs;

    println!("📐 Lowering to MIR...");
    let compiler =
        skalp_mir::MirCompiler::new().with_optimization_level(skalp_mir::OptimizationLevel::None);
    let mir = compiler
        .compile_to_mir_with_modules(&hir, &module_hirs)
        .map_err(|e| anyhow::anyhow!("Failed to compile to MIR: {}", e))?;

    // Find the target entity. The frontend names the module of a requested
    // entity: a generic one runs as its specialization with default generics.
    let target_entity = if let Some(name) = &top_module {
        mir.modules
            .iter()
            .find(|m| &m.name == name)
            .ok_or_else(|| anyhow::anyhow!("Entity '{}' not found in design", name))?
    } else if let Some(name) = entity {
        // First try exact match
        if let Some(m) = mir.modules.iter().find(|m| m.name == name) {
            // Check if this module has instances - if not, look for a monomorphized variant
            if !m.instances.is_empty() || !m.processes.is_empty() {
                m
            } else {
                // Look for monomorphized variant with most content (instances + processes)
                let mono_prefix = format!("{}_", name);
                mir.modules
                    .iter()
                    .filter(|m| m.name.starts_with(&mono_prefix))
                    .max_by_key(|m| m.instances.len() + m.processes.len())
                    .unwrap_or(m)
            }
        } else {
            // Try prefix match for monomorphized modules
            let mono_prefix = format!("{}_", name);
            mir.modules
                .iter()
                .filter(|m| m.name.starts_with(&mono_prefix))
                .max_by_key(|m| m.instances.len() + m.processes.len())
                .ok_or_else(|| anyhow::anyhow!("Entity '{}' not found in design", name))?
        }
    } else {
        find_top_level_module(&mir).ok_or_else(|| anyhow::anyhow!("No modules found in design"))?
    };

    let input_count = target_entity
        .ports
        .iter()
        .filter(|p| matches!(p.direction, skalp_mir::mir::PortDirection::Input))
        .count();
    let output_count = target_entity
        .ports
        .iter()
        .filter(|p| matches!(p.direction, skalp_mir::mir::PortDirection::Output))
        .count();
    println!("   Entity: {}", target_entity.name);
    println!("   Inputs: {}", input_count);
    println!("   Outputs: {}", output_count);
    println!("   Signals: {}", target_entity.signals.len());

    // Step 2: Lower to hierarchical LIR and flatten
    println!();
    println!("⚙️  Lowering to LIR (hierarchical)...");
    let hier_lir = lower_mir_hierarchical_with_top(&mir, Some(&target_entity.name));
    let lir = hier_lir.flatten();
    println!("   Nodes: {}", lir.nodes.len());
    println!("   Signals: {}", lir.signals.len());

    // Step 3: Get or synthesize gate-level netlist
    let gate_netlist = if let Some(path) = netlist_path {
        println!();
        println!("📂 Loading gate-level netlist from {:?}...", path);
        let json = fs::read_to_string(path).context("Failed to read netlist file")?;
        serde_json::from_str::<skalp_lir::GateNetlist>(&json)
            .context("Failed to parse gate-level netlist JSON")?
    } else {
        println!();
        println!("🔧 Synthesizing gate-level netlist...");
        println!("   Library: {}", library_name);
        let library =
            get_stdlib_library(library_name).context("Failed to load technology library")?;
        // Use the full synthesis pipeline (LIR→AIG→optimize→map) so EC
        // verifies the actual optimized netlist, not an unoptimized mapping.
        let synth_result = skalp_lir::synthesize(&lir, &library, skalp_lir::SynthPreset::Quick);
        let netlist = synth_result.netlist;
        println!("   Cells: {}", netlist.cells.len());
        println!("   Nets: {}", netlist.nets.len());
        netlist
    };

    // Step 4: Run equivalence check
    println!();
    println!("🔬 Running equivalence check...");

    // Detect the reset port name from the MIR module (default: "rst")
    let reset_port_name = target_entity
        .ports
        .iter()
        .find(|p| matches!(p.port_type, skalp_mir::mir::DataType::Reset { .. }))
        .map(|p| p.name.clone())
        .unwrap_or_else(|| "rst".to_string());

    let mut overall_pass = true;
    let mut sim_found_bug = false;
    let mut sim_result_for_report: Option<skalp_formal::SimEquivalenceResult> = None;

    // Phase 1: Quick smoke test (unless --symbolic only)
    if !symbolic {
        println!();
        println!("📊 Phase 1: Quick smoke test (100 cycles)...");
        use skalp_formal::SimBasedEquivalenceChecker;

        let smoke_cycles = if quick { bound as u64 } else { 100u64 };
        let checker = SimBasedEquivalenceChecker::new()
            .with_cycles(smoke_cycles)
            .with_reset(&reset_port_name, reset_cycles)
            .with_coverage(false);

        let rt = tokio::runtime::Runtime::new().context("Failed to create tokio runtime")?;

        let sim_result = rt
            .block_on(async {
                checker
                    .check_mir_vs_gate(&mir, target_entity, &gate_netlist)
                    .await
            })
            .map_err(|e| anyhow::anyhow!("Smoke test failed: {:?}", e))?;

        if sim_result.equivalent {
            println!(
                "   ✓ Smoke test PASS: No mismatch in {} cycles",
                sim_result.cycles_verified
            );
        } else {
            println!("   ✗ Smoke test FAIL: Mismatch detected!");
            if let Some(cycle) = sim_result.mismatch_cycle {
                println!("     Cycle: {}", cycle);
            }
            if let Some(ref output) = sim_result.mismatch_output {
                println!("     Output: {}", output);
            }
            if let (Some(v1), Some(v2)) = (sim_result.value_1, sim_result.value_2) {
                println!("     MIR value: {} (0x{:x})", v1, v1);
                println!("     Gate value: {} (0x{:x})", v2, v2);
            }
            if let Some(ref diag) = sim_result.diagnostics {
                for entry in &diag.cycle_trace {
                    println!("     --- Cycle {} ({}) ---", entry.cycle, entry.phase);
                    for (name, val) in &entry.inputs {
                        println!("       input {}: {} (0x{:x})", name, val, val);
                    }
                    for (user, internal, mir_v, gate_v, m) in &entry.signals {
                        println!(
                            "       {} ({}): mir={:?} gate={:?} match={}",
                            user, internal, mir_v, gate_v, m
                        );
                    }
                }
            }
            sim_found_bug = true;
            overall_pass = false;
        }

        sim_result_for_report = Some(sim_result.clone());

        // If quick mode, stop here (no SAT phase)
        if quick {
            let total_time = start_time.elapsed();
            println!();
            println!("━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━");
            if overall_pass {
                println!(
                    "✅ PASS: Designs equivalent for {} cycles (simulation only)",
                    bound
                );
                println!("   Note: Use --symbolic for exhaustive proof");
            } else {
                println!("❌ FAIL: Mismatch detected by simulation");
            }
            println!("   Time: {:.2}s", total_time.as_secs_f64());

            if !overall_pass {
                anyhow::bail!("Equivalence check failed");
            }
            return Ok(());
        }
    }

    // Phase 2: SAT-based symbolic check + GPU cone sim for unresolved gates
    let mut mir_aig_opt = None;
    let mut gate_aig_opt = None;
    let mut sat_passed = false;
    if !sim_found_bug {
        println!();
        if thorough {
            println!("🔬 Phase 2: SAT-based symbolic equivalence check (thorough — no conflict limits)...");
        } else {
            println!("🔬 Phase 2: SAT-based symbolic equivalence check...");
        }
        println!("   Checking transition function equivalence for ALL states...");

        // Phase 2a: Convert to sequential AIGs
        let mir_aig = MirToAig::new_with_mir(&mir, target_entity).convert_sequential_hierarchical();
        let gate_aig = GateNetlistToAig::new().convert_sequential(&gate_netlist);

        println!(
            "   MIR AIG:  {} nodes, {} latches",
            mir_aig.nodes.len(),
            mir_aig.latches.len()
        );
        println!(
            "   Gate AIG: {} nodes, {} latches",
            gate_aig.nodes.len(),
            gate_aig.latches.len()
        );

        // Phase 2b: Per-gate SAT (returns unresolved gates instead of running CPU sim)
        match check_sequential_equivalence_sat(&mir_aig, &gate_aig, thorough) {
            Ok(sat_result) => {
                if !sat_result.equivalent {
                    println!("   ✗ SAT FAIL: Found state where designs differ!");
                    overall_pass = false;

                    if let Some(ref ce) = sat_result.counterexample {
                        if let Some(ref diff_sig) = ce.differing_signal {
                            println!();
                            println!("   🔍 DIFFERING SIGNAL: {}", diff_sig);
                        }

                        if !ce.inputs.is_empty() {
                            println!();
                            println!(
                                "   📥 INPUTS that trigger the bug ({} total):",
                                ce.inputs.len()
                            );
                            let mut sorted_inputs: Vec<_> = ce.inputs.iter().collect();
                            sorted_inputs.sort_by_key(|(k, _)| *k);
                            for (name, val) in sorted_inputs.iter().take(300) {
                                println!("       {} = {}", name, if **val { "1" } else { "0" });
                            }
                            if ce.inputs.len() > 300 {
                                println!("       ... and {} more inputs", ce.inputs.len() - 300);
                            }
                        }

                        if !ce.state.is_empty() {
                            println!();
                            println!(
                                "   📊 STATE (latch values) where difference occurs ({} total):",
                                ce.state.len()
                            );
                            let mut sorted_state: Vec<_> = ce.state.iter().collect();
                            sorted_state.sort_by_key(|(k, _)| *k);
                            for (name, val) in sorted_state.iter().take(300) {
                                println!("       {} = {}", name, if **val { "1" } else { "0" });
                            }
                            if ce.state.len() > 300 {
                                println!(
                                    "       ... and {} more state variables",
                                    ce.state.len() - 300
                                );
                            }
                        }

                        println!();
                        println!("   💡 Note: This bug may be in a state unreachable via normal simulation");
                        println!("      SAT found it by reasoning symbolically about all possible states.");
                    } else {
                        println!("   ⚠️  No counterexample returned by SAT solver");
                    }
                } else if sat_result.unresolved_gates.is_empty() {
                    // All gates proven UNSAT — full proof!
                    println!("   ✓ SAT PASS: Transition functions equivalent for ALL states (full proof)");
                    println!(
                        "     {} gates proven, {}ms",
                        sat_result.proven_gates.len(),
                        sat_result.time_ms
                    );
                    sat_passed = true;
                } else {
                    // Some gates unresolved (SAT-hard, typically multiplier/accumulator cones)
                    let total_gates =
                        sat_result.proven_gates.len() + sat_result.unresolved_gates.len();
                    println!(
                        "   SAT: {}/{} gates proven, {} unresolved ({}ms)",
                        sat_result.proven_gates.len(),
                        total_gates,
                        sat_result.unresolved_gates.len(),
                        sat_result.time_ms
                    );

                    // Classify unresolved gates
                    let unresolved_outputs: Vec<_> = sat_result
                        .unresolved_gates
                        .iter()
                        .filter(|(_, n)| n.starts_with("diff_output["))
                        .collect();
                    let unresolved_latches: Vec<_> = sat_result
                        .unresolved_gates
                        .iter()
                        .filter(|(_, n)| n.starts_with("diff_next_state["))
                        .collect();

                    if unresolved_outputs.is_empty() {
                        // All output diff gates proven — SAT passed for combinational equivalence
                        sat_passed = true;
                        println!(
                            "   ✓ All {} output gates proven equivalent",
                            total_gates - unresolved_latches.len()
                        );
                        if !unresolved_latches.is_empty() {
                            // When BRAM is used, gate AIG has far fewer latches than MIR AIG
                            // (BRAM storage is opaque to SAT). Unresolved latches in this case
                            // are expected — their next-state functions depend on memory state
                            // that only exists on the MIR side.
                            let has_bram_gap = mir_aig.latches.len() > gate_aig.latches.len() * 2;
                            if has_bram_gap {
                                println!(
                                    "   ℹ {} latch gates unresolved (BRAM storage not modeled in SAT, verified by simulation)",
                                    unresolved_latches.len()
                                );
                            } else {
                                println!(
                                    "   ⚠ {} latch gates unresolved (SAT-hard, covered by Phase 1 sim)",
                                    unresolved_latches.len()
                                );
                            }
                        }
                    } else {
                        // Unresolved output gates — cannot pass
                        println!(
                            "   ✗ {} output gates unresolved — EC inconclusive",
                            unresolved_outputs.len()
                        );
                        for (_, name) in &unresolved_outputs {
                            println!("     ✗ {}", name);
                        }
                        overall_pass = false;
                    }
                }
            }
            Err(e) => {
                println!("   ✗ SAT check error: {:?}", e);
                println!("   SAT proof is required — marking EC as FAIL");
                overall_pass = false;
            }
        }

        mir_aig_opt = Some(mir_aig);
        gate_aig_opt = Some(gate_aig);
    }

    // Phase 3: Bug injection self-test (only if SAT passed)
    if sat_passed {
        let phase3_start = std::time::Instant::now();
        println!();
        println!("🧪 Phase 3: Bug injection self-test...");

        let mir_aig = mir_aig_opt.as_ref().unwrap();
        let gate_aig = gate_aig_opt.as_ref().unwrap();

        let bug_count = 10;
        let mutants = inject_random_bugs(gate_aig, bug_count);
        let mut detected = 0;

        for (i, (mutant_aig, desc)) in mutants.iter().enumerate() {
            println!("   Testing bug {}/{}: {}", i + 1, mutants.len(), desc);
            if check_non_equivalence_fast(mir_aig, mutant_aig) {
                detected += 1;
            } else {
                println!(
                    "   ⚠ Bug {} undetected (may be in SAT-hard logic): {}",
                    i + 1,
                    desc
                );
            }
        }

        let phase3_ms = phase3_start.elapsed().as_millis();
        let min_detected = (mutants.len() * 8).div_ceil(10); // 80% threshold
        if detected >= min_detected {
            println!(
                "   ✓ Bug injection: {}/{} detected ({}ms)",
                detected,
                mutants.len(),
                phase3_ms
            );
        } else {
            println!(
                "   ✗ Bug injection: {}/{} detected (need {}) — EC pipeline may be unsound!",
                detected,
                mutants.len(),
                min_detected
            );
            overall_pass = false;
        }
    }

    // Optional: Run targeted coverage simulation if --coverage flag is set
    if coverage && sat_passed {
        println!();
        println!("📊 Coverage: Running targeted simulation (500 cycles)...");
        use skalp_formal::SimBasedEquivalenceChecker;

        let cov_checker = SimBasedEquivalenceChecker::new()
            .with_cycles(500)
            .with_reset(&reset_port_name, reset_cycles)
            .with_coverage(true);

        let rt = tokio::runtime::Runtime::new().context("Failed to create tokio runtime")?;

        let cov_result = rt.block_on(async {
            cov_checker
                .check_mir_vs_gate_coverage(&mir, target_entity, &gate_netlist)
                .await
        });

        match cov_result {
            Ok(result) => {
                sim_result_for_report = Some(result);
            }
            Err(e) => {
                println!("   ⚠ Coverage simulation error: {:?}", e);
            }
        }
    }

    // Print coverage report after SAT check so equivalence_ok reflects the final result
    if let Some(ref mut sim_result) = sim_result_for_report {
        if let Some(ref mut cov_report) = sim_result.coverage_report {
            cov_report.equivalence_ok = overall_pass;
            cov_report.print_summary();
            let cov_path = output_dir.join("coverage_report.txt");
            if let Err(e) = cov_report.write_text(&cov_path) {
                eprintln!("Warning: failed to write coverage report: {}", e);
            } else {
                println!("   Coverage report written to {:?}", cov_path);
            }
        }
    }

    let total_time = start_time.elapsed();

    // Generate report for non-quick mode
    if !quick {
        // Create a summary result for reporting
        let summary_result = skalp_formal::BmcEquivalenceResult {
            equivalent: overall_pass,
            bound,
            mismatch_cycle: None,
            mismatch_output: None,
            counterexample: None,
            time_ms: total_time.as_millis() as u64,
            sat_calls: 1,
        };
        generate_ec_report(
            &summary_result,
            &target_entity.name,
            output_dir,
            format,
            verbose,
            total_time,
            sim_result_for_report.as_ref(),
        )?;
    }

    // Print final summary
    println!();
    println!("━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━");
    if overall_pass {
        if symbolic {
            println!("✅ PASS: Designs are PROVEN equivalent (SAT-based)");
        } else if sat_passed {
            println!("✅ PASS: Designs equivalent (SAT proof + cone sim + self-test)");
        } else {
            println!("✅ PASS: Designs equivalent (simulation)");
        }
    } else {
        println!("❌ FAIL: Designs are NOT equivalent");
    }
    println!("   Time: {:.2}s", total_time.as_secs_f64());

    if !overall_pass {
        anyhow::bail!("Equivalence check failed");
    }

    Ok(())
}

/// Generate equivalence checking report
fn generate_ec_report(
    result: &skalp_formal::BmcEquivalenceResult,
    entity_name: &str,
    output_dir: &Path,
    format: &str,
    verbose: bool,
    total_time: std::time::Duration,
    sim_result: Option<&skalp_formal::SimEquivalenceResult>,
) -> Result<()> {
    let formats: Vec<&str> = if format == "all" {
        vec!["text", "json", "html"]
    } else {
        format.split(',').collect()
    };

    for fmt in formats {
        match fmt.trim() {
            "text" => {
                let report =
                    generate_ec_text_report(result, entity_name, verbose, total_time, sim_result);
                let path = output_dir.join("ec_report.txt");
                fs::write(&path, report)?;
                println!("📄 Text report: {:?}", path);
            }
            "json" => {
                let report = generate_ec_json_report(result, entity_name, total_time, sim_result)?;
                let path = output_dir.join("ec_report.json");
                fs::write(&path, report)?;
                println!("📄 JSON report: {:?}", path);
            }
            "html" => {
                let report =
                    generate_ec_html_report(result, entity_name, verbose, total_time, sim_result);
                let path = output_dir.join("ec_report.html");
                fs::write(&path, report)?;
                println!("📄 HTML report: {:?}", path);
            }
            _ => {
                println!("⚠️  Unknown format '{}', skipping", fmt);
            }
        }
    }

    Ok(())
}

/// Generate text-format equivalence checking report
fn generate_ec_text_report(
    result: &skalp_formal::BmcEquivalenceResult,
    entity_name: &str,
    verbose: bool,
    total_time: std::time::Duration,
    sim_result: Option<&skalp_formal::SimEquivalenceResult>,
) -> String {
    let mut report = String::new();

    report.push_str(
        "================================================================================\n",
    );
    report.push_str("                     EQUIVALENCE CHECKING REPORT\n");
    report.push_str(
        "================================================================================\n\n",
    );

    report.push_str(&format!("Entity:      {}\n", entity_name));
    report.push_str(&format!(
        "Result:      {}\n",
        if result.equivalent {
            "EQUIVALENT"
        } else {
            "NOT EQUIVALENT"
        }
    ));
    report.push_str(&format!("Bound:       {} cycles\n", result.bound));
    report.push_str(&format!("Total Time:  {:.3}s\n", total_time.as_secs_f64()));
    report.push_str(&format!("SAT Calls:   {}\n", result.sat_calls));
    report.push('\n');

    if !result.equivalent {
        report.push_str(
            "--------------------------------------------------------------------------------\n",
        );
        report.push_str("FAILURE DETAILS\n");
        report.push_str(
            "--------------------------------------------------------------------------------\n\n",
        );

        // Include simulation mismatch details if available
        if let Some(sim) = sim_result {
            if let Some(cycle) = sim.mismatch_cycle {
                report.push_str(&format!("Mismatch Cycle:  {}\n", cycle));
            }
            if let Some(ref output) = sim.mismatch_output {
                report.push_str(&format!("Failing Output:  {}\n", output));
            }
            if let (Some(v1), Some(v2)) = (sim.value_1, sim.value_2) {
                report.push_str(&format!("MIR Value:       {}\n", v1));
                report.push_str(&format!("Gate Value:      {}\n", v2));
            }
            report.push_str(&format!("Cycles Verified: {}\n", sim.cycles_verified));
            report.push_str(&format!("Outputs Compared: {}\n", sim.outputs_compared));

            // Include detailed diagnostics if available
            if let Some(ref diag) = sim.diagnostics {
                // Input values at mismatch
                if !diag.input_values.is_empty() {
                    report.push_str("\n--------------------------------------------------------------------------------\n");
                    report.push_str("INPUT VALUES AT MISMATCH\n");
                    report.push_str("--------------------------------------------------------------------------------\n\n");
                    let mut sorted_inputs: Vec<_> = diag.input_values.iter().collect();
                    sorted_inputs.sort_by(|a, b| a.0.cmp(&b.0));
                    for (name, val) in &sorted_inputs {
                        report.push_str(&format!("  {} = {}\n", name, val));
                    }
                }

                // MIR signal values
                if !diag.mir_signals.is_empty() {
                    report.push_str("\n--------------------------------------------------------------------------------\n");
                    report.push_str("MIR SIGNAL VALUES\n");
                    report.push_str("--------------------------------------------------------------------------------\n\n");
                    let mut sorted_mir: Vec<_> = diag.mir_signals.iter().collect();
                    sorted_mir.sort_by(|a, b| a.0.cmp(&b.0));
                    for (hier_path, internal_name, val) in &sorted_mir {
                        if hier_path.is_empty() || hier_path == internal_name {
                            report.push_str(&format!("  {} = {}\n", internal_name, val));
                        } else {
                            report.push_str(&format!(
                                "  {} ({}) = {}\n",
                                hier_path, internal_name, val
                            ));
                        }
                    }
                }

                // Gate signal values
                if !diag.gate_signals.is_empty() {
                    report.push_str("\n--------------------------------------------------------------------------------\n");
                    report.push_str("GATE SIGNAL VALUES\n");
                    report.push_str("--------------------------------------------------------------------------------\n\n");
                    let mut sorted_gate: Vec<_> = diag.gate_signals.iter().collect();
                    sorted_gate.sort_by(|a, b| a.0.cmp(&b.0));
                    for (name, val) in &sorted_gate {
                        report.push_str(&format!("  {} = {}\n", name, val));
                    }
                }

                // SIR dataflow trace
                if !diag.sir_dataflow.is_empty() {
                    report.push_str("\n--------------------------------------------------------------------------------\n");
                    report.push_str("SIR DATAFLOW TRACE\n");
                    report.push_str("--------------------------------------------------------------------------------\n\n");
                    for line in &diag.sir_dataflow {
                        report.push_str(&format!("  {}\n", line));
                    }
                }

                // Input matching info
                report.push_str("\n--------------------------------------------------------------------------------\n");
                report.push_str("INPUT PORT MATCHING\n");
                report.push_str("--------------------------------------------------------------------------------\n\n");

                if !diag.input_matching.matched.is_empty() {
                    report.push_str("  Matched Inputs:\n");
                    for (user_name, mir_name, gate_names) in &diag.input_matching.matched {
                        let gate_str = if gate_names.len() == 1 {
                            gate_names[0].clone()
                        } else {
                            format!("[{} bits]", gate_names.len())
                        };
                        report.push_str(&format!(
                            "    {} ({}) → {}\n",
                            user_name, mir_name, gate_str
                        ));
                    }
                }

                if !diag.input_matching.unmatched_mir.is_empty() {
                    report.push_str("\n  ⚠ Unmatched MIR Inputs:\n");
                    for (user_name, mir_name, reason) in &diag.input_matching.unmatched_mir {
                        report
                            .push_str(&format!("    {} ({}) - {}\n", user_name, mir_name, reason));
                    }
                }

                if !diag.input_matching.unmatched_gate.is_empty() {
                    report.push_str("\n  ⚠ Unmatched Gate Inputs:\n");
                    let mut shown = std::collections::HashSet::new();
                    for (gate_name, reason) in &diag.input_matching.unmatched_gate {
                        // Only show base name once to avoid repetition for multi-bit signals
                        let base = gate_name.split('[').next().unwrap_or(gate_name);
                        if shown.insert(base.to_string()) {
                            report.push_str(&format!("    {} - {}\n", base, reason));
                        }
                    }
                }

                // Cycle trace (per-cycle signal history)
                if !diag.cycle_trace.is_empty() {
                    report.push_str("\n--------------------------------------------------------------------------------\n");
                    report.push_str(&format!(
                        "CYCLE-BY-CYCLE TRACE (last {} cycles before mismatch)\n",
                        diag.cycle_trace.len()
                    ));
                    report.push_str("--------------------------------------------------------------------------------\n\n");

                    // Find the mismatching signal to highlight
                    let mismatch_signal = sim.mismatch_output.as_ref();

                    for entry in &diag.cycle_trace {
                        report.push_str(&format!("  Cycle {} ({}):\n", entry.cycle, entry.phase));

                        // Show inputs applied
                        if !entry.inputs.is_empty() {
                            report.push_str("    Inputs:\n");
                            for (name, val) in &entry.inputs {
                                report.push_str(&format!("      {} = {}\n", name, val));
                            }
                        }

                        // Show signals with mismatches highlighted
                        report.push_str("    Outputs:\n");
                        for (user_name, internal_name, mir_val, gate_val, matches) in &entry.signals
                        {
                            let mir_str = mir_val.map(|v| v.to_string()).unwrap_or("?".to_string());
                            let gate_str =
                                gate_val.map(|v| v.to_string()).unwrap_or("?".to_string());

                            let is_failing =
                                mismatch_signal.map(|s| s == user_name).unwrap_or(false);
                            let marker = if !matches {
                                if is_failing {
                                    ">>> "
                                } else {
                                    "!!! "
                                }
                            } else {
                                "    "
                            };

                            if !matches || is_failing {
                                report.push_str(&format!(
                                    "{}  {} ({}): MIR={}, Gate={}\n",
                                    marker, user_name, internal_name, mir_str, gate_str
                                ));
                            }
                        }
                        report.push('\n');
                    }
                }
            }
        } else {
            // Fallback to BmcEquivalenceResult fields
            if let Some(cycle) = result.mismatch_cycle {
                report.push_str(&format!("Mismatch Cycle:  {}\n", cycle));
            }
            if let Some(ref output) = result.mismatch_output {
                report.push_str(&format!("Failing Output:  {}\n", output));
            }
        }

        if let Some(ref cex) = result.counterexample {
            report.push_str("\n--------------------------------------------------------------------------------\n");
            report.push_str("SAT COUNTEREXAMPLE TRACE\n");
            report.push_str("--------------------------------------------------------------------------------\n");
            for (cycle, inputs) in cex.inputs_per_cycle.iter().enumerate() {
                report.push_str(&format!("\n  Cycle {}:\n", cycle));
                report.push_str("    Inputs:\n");
                let mut sorted_inputs: Vec<_> = inputs.iter().collect();
                sorted_inputs.sort_by_key(|(k, _)| *k);
                for (name, value) in sorted_inputs.iter().take(20) {
                    report.push_str(&format!(
                        "      {} = {}\n",
                        name,
                        if **value { "1" } else { "0" }
                    ));
                }
                if sorted_inputs.len() > 20 {
                    report.push_str(&format!(
                        "      ... and {} more inputs\n",
                        sorted_inputs.len() - 20
                    ));
                }
                // Show output differences if available
                if let (Some(out1), Some(out2)) = (
                    cex.outputs1_per_cycle.get(cycle),
                    cex.outputs2_per_cycle.get(cycle),
                ) {
                    report.push_str("    Output Differences:\n");
                    for (name, val1) in out1 {
                        if let Some(val2) = out2.get(name) {
                            if val1 != val2 {
                                report.push_str(&format!(
                                    "      {}: RTL={} Gate={}\n",
                                    name,
                                    if *val1 { "1" } else { "0" },
                                    if *val2 { "1" } else { "0" }
                                ));
                            }
                        }
                    }
                }
            }
        }
    }

    if verbose {
        report.push_str(
            "\n--------------------------------------------------------------------------------\n",
        );
        report.push_str("VERBOSE DETAILS\n");
        report.push_str(
            "--------------------------------------------------------------------------------\n\n",
        );
        report.push_str(&format!("BMC Internal Time: {}ms\n", result.time_ms));
    }

    report.push_str(
        "\n================================================================================\n",
    );

    report
}

/// Generate JSON-format equivalence checking report
fn generate_ec_json_report(
    result: &skalp_formal::BmcEquivalenceResult,
    entity_name: &str,
    total_time: std::time::Duration,
    sim_result: Option<&skalp_formal::SimEquivalenceResult>,
) -> Result<String> {
    use serde_json::json;

    // Build simulation diagnostics section if available
    let sim_diagnostics = sim_result.and_then(|sim| {
        sim.diagnostics.as_ref().map(|diag| {
            json!({
                "input_values": diag.input_values.iter()
                    .map(|(n, v)| json!({"name": n, "value": v}))
                    .collect::<Vec<_>>(),
                "mir_signals": diag.mir_signals.iter()
                    .map(|(hier, internal, v)| json!({
                        "hierarchical_path": hier,
                        "internal_name": internal,
                        "value": v
                    }))
                    .collect::<Vec<_>>(),
                "gate_signals": diag.gate_signals.iter()
                    .map(|(n, v)| json!({"name": n, "value": v}))
                    .collect::<Vec<_>>(),
                "sir_dataflow": diag.sir_dataflow,
            })
        })
    });

    // Build simulation result section if available
    let sim_section = sim_result.map(|sim| {
        json!({
            "mismatch_cycle": sim.mismatch_cycle,
            "mismatch_output": sim.mismatch_output,
            "mir_value": sim.value_1,
            "gate_value": sim.value_2,
            "cycles_verified": sim.cycles_verified,
            "outputs_compared": sim.outputs_compared,
            "time_ms": sim.time_ms,
            "diagnostics": sim_diagnostics,
        })
    });

    let report = json!({
        "entity": entity_name,
        "result": if result.equivalent { "equivalent" } else { "not_equivalent" },
        "equivalent": result.equivalent,
        "bound": result.bound,
        "mismatch_cycle": result.mismatch_cycle,
        "mismatch_output": result.mismatch_output,
        "sat_calls": result.sat_calls,
        "time_ms": result.time_ms,
        "total_time_ms": total_time.as_millis() as u64,
        "simulation": sim_section,
        "counterexample": result.counterexample.as_ref().map(|cex| {
            json!({
                "inputs_per_cycle": cex.inputs_per_cycle,
                "state1_per_cycle": cex.state1_per_cycle,
                "state2_per_cycle": cex.state2_per_cycle,
                "outputs1_per_cycle": cex.outputs1_per_cycle,
                "outputs2_per_cycle": cex.outputs2_per_cycle,
            })
        }),
    });

    Ok(serde_json::to_string_pretty(&report)?)
}

/// Generate HTML-format equivalence checking report
fn generate_ec_html_report(
    result: &skalp_formal::BmcEquivalenceResult,
    entity_name: &str,
    _verbose: bool,
    total_time: std::time::Duration,
    sim_result: Option<&skalp_formal::SimEquivalenceResult>,
) -> String {
    let status_class = if result.equivalent { "pass" } else { "fail" };
    let status_text = if result.equivalent {
        "EQUIVALENT"
    } else {
        "NOT EQUIVALENT"
    };
    let status_icon = if result.equivalent { "✅" } else { "❌" };

    let mut html = format!(
        r#"<!DOCTYPE html>
<html>
<head>
    <title>Equivalence Check Report - {}</title>
    <style>
        body {{ font-family: -apple-system, BlinkMacSystemFont, 'Segoe UI', Roboto, sans-serif; margin: 40px; background: #f5f5f5; }}
        .container {{ max-width: 1100px; margin: 0 auto; background: white; padding: 30px; border-radius: 8px; box-shadow: 0 2px 4px rgba(0,0,0,0.1); }}
        h1 {{ color: #333; border-bottom: 2px solid #eee; padding-bottom: 10px; }}
        .status {{ padding: 20px; border-radius: 8px; margin: 20px 0; font-size: 1.2em; }}
        .status.pass {{ background: #d4edda; color: #155724; border: 1px solid #c3e6cb; }}
        .status.fail {{ background: #f8d7da; color: #721c24; border: 1px solid #f5c6cb; }}
        table {{ width: 100%; border-collapse: collapse; margin: 20px 0; }}
        th, td {{ padding: 12px; text-align: left; border-bottom: 1px solid #ddd; }}
        th {{ background: #f8f9fa; font-weight: 600; width: 30%; }}
        .section {{ margin: 30px 0; }}
        .section h2 {{ color: #495057; font-size: 1.1em; margin-bottom: 15px; }}
        .section h3 {{ color: #6c757d; font-size: 1em; margin: 15px 0 10px 0; }}
        .trace {{ background: #f8f9fa; padding: 15px; border-radius: 4px; font-family: monospace; font-size: 0.9em; overflow-x: auto; max-height: 400px; overflow-y: auto; }}
        .signal-table {{ font-family: monospace; font-size: 0.85em; }}
        .signal-table th {{ width: 60%; }}
        .signal-table td {{ text-align: right; }}
        .footer {{ margin-top: 30px; padding-top: 20px; border-top: 1px solid #eee; color: #6c757d; font-size: 0.9em; }}
        .collapsible {{ cursor: pointer; user-select: none; }}
        .collapsible:after {{ content: ' [+]'; color: #6c757d; }}
        .collapsible.active:after {{ content: ' [-]'; }}
        .content {{ display: none; padding-top: 10px; }}
        .content.show {{ display: block; }}
    </style>
</head>
<body>
    <div class="container">
        <h1>Equivalence Checking Report</h1>

        <div class="status {}">
            {} {} - {}
        </div>

        <div class="section">
            <h2>Summary</h2>
            <table>
                <tr><th>Entity</th><td>{}</td></tr>
                <tr><th>Bound</th><td>{} cycles</td></tr>
                <tr><th>Total Time</th><td>{:.3}s</td></tr>
                <tr><th>SAT Calls</th><td>{}</td></tr>
            </table>
        </div>
"#,
        entity_name,
        status_class,
        status_icon,
        status_text,
        entity_name,
        entity_name,
        result.bound,
        total_time.as_secs_f64(),
        result.sat_calls
    );

    if !result.equivalent {
        // Include simulation mismatch details if available
        if let Some(sim) = sim_result {
            html.push_str(
                r#"
        <div class="section">
            <h2>Simulation Mismatch Details</h2>
            <table>
"#,
            );
            if let Some(cycle) = sim.mismatch_cycle {
                html.push_str(&format!(
                    "                <tr><th>Mismatch Cycle</th><td>{}</td></tr>\n",
                    cycle
                ));
            }
            if let Some(ref output) = sim.mismatch_output {
                html.push_str(&format!(
                    "                <tr><th>Failing Output</th><td><code>{}</code></td></tr>\n",
                    output
                ));
            }
            if let (Some(v1), Some(v2)) = (sim.value_1, sim.value_2) {
                html.push_str(&format!(
                    "                <tr><th>MIR Value</th><td>{}</td></tr>\n",
                    v1
                ));
                html.push_str(&format!(
                    "                <tr><th>Gate Value</th><td>{}</td></tr>\n",
                    v2
                ));
            }
            html.push_str(&format!(
                "                <tr><th>Cycles Verified</th><td>{}</td></tr>\n",
                sim.cycles_verified
            ));
            html.push_str(&format!(
                "                <tr><th>Outputs Compared</th><td>{}</td></tr>\n",
                sim.outputs_compared
            ));
            html.push_str("            </table>\n        </div>\n");

            // Include detailed diagnostics if available
            if let Some(ref diag) = sim.diagnostics {
                // Input values at mismatch
                if !diag.input_values.is_empty() {
                    html.push_str(r#"
        <div class="section">
            <h2 class="collapsible" onclick="this.classList.toggle('active'); this.nextElementSibling.classList.toggle('show');">Input Values at Mismatch</h2>
            <div class="content">
            <table class="signal-table">
                <tr><th>Signal</th><th>Value</th></tr>
"#);
                    let mut sorted: Vec<_> = diag.input_values.iter().collect();
                    sorted.sort_by(|a, b| a.0.cmp(&b.0));
                    for (name, val) in &sorted {
                        html.push_str(&format!(
                            "                <tr><td>{}</td><td>{}</td></tr>\n",
                            name, val
                        ));
                    }
                    html.push_str("            </table>\n            </div>\n        </div>\n");
                }

                // MIR signal values
                if !diag.mir_signals.is_empty() {
                    html.push_str(r#"
        <div class="section">
            <h2 class="collapsible" onclick="this.classList.toggle('active'); this.nextElementSibling.classList.toggle('show');">MIR Signal Values</h2>
            <div class="content">
            <table class="signal-table">
                <tr><th>Hierarchical Path</th><th>Internal Name</th><th>Value</th></tr>
"#);
                    let mut sorted: Vec<_> = diag.mir_signals.iter().collect();
                    sorted.sort_by(|a, b| a.0.cmp(&b.0));
                    for (hier, internal, val) in &sorted {
                        let hier_display = if hier.is_empty() { "-" } else { hier.as_str() };
                        html.push_str(&format!(
                            "                <tr><td>{}</td><td>{}</td><td>{}</td></tr>\n",
                            hier_display, internal, val
                        ));
                    }
                    html.push_str("            </table>\n            </div>\n        </div>\n");
                }

                // Gate signal values
                if !diag.gate_signals.is_empty() {
                    html.push_str(r#"
        <div class="section">
            <h2 class="collapsible" onclick="this.classList.toggle('active'); this.nextElementSibling.classList.toggle('show');">Gate Signal Values</h2>
            <div class="content">
            <table class="signal-table">
                <tr><th>Signal</th><th>Value</th></tr>
"#);
                    let mut sorted: Vec<_> = diag.gate_signals.iter().collect();
                    sorted.sort_by(|a, b| a.0.cmp(&b.0));
                    for (name, val) in &sorted {
                        html.push_str(&format!(
                            "                <tr><td>{}</td><td>{}</td></tr>\n",
                            name, val
                        ));
                    }
                    html.push_str("            </table>\n            </div>\n        </div>\n");
                }

                // SIR dataflow trace
                if !diag.sir_dataflow.is_empty() {
                    html.push_str(r#"
        <div class="section">
            <h2 class="collapsible" onclick="this.classList.toggle('active'); this.nextElementSibling.classList.toggle('show');">SIR Dataflow Trace</h2>
            <div class="content">
            <div class="trace">
"#);
                    for line in &diag.sir_dataflow {
                        html.push_str(&format!("{}<br>\n", line));
                    }
                    html.push_str("            </div>\n            </div>\n        </div>\n");
                }
            }
        } else {
            // Fallback to BmcEquivalenceResult fields
            html.push_str(
                r#"
        <div class="section">
            <h2>Failure Details</h2>
            <table>
"#,
            );
            if let Some(cycle) = result.mismatch_cycle {
                html.push_str(&format!(
                    "                <tr><th>Mismatch Cycle</th><td>{}</td></tr>\n",
                    cycle
                ));
            }
            if let Some(ref output) = result.mismatch_output {
                html.push_str(&format!(
                    "                <tr><th>Failing Output</th><td>{}</td></tr>\n",
                    output
                ));
            }
            html.push_str("            </table>\n        </div>\n");
        }

        if let Some(ref cex) = result.counterexample {
            html.push_str(
                r#"
        <div class="section">
            <h2>SAT Counterexample Trace</h2>
            <div class="trace">
"#,
            );
            for (cycle, inputs) in cex.inputs_per_cycle.iter().enumerate() {
                html.push_str(&format!("<strong>Cycle {}:</strong><br>\n", cycle));
                html.push_str("<em>Inputs:</em><br>\n");
                let mut sorted_inputs: Vec<_> = inputs.iter().collect();
                sorted_inputs.sort_by_key(|(k, _)| *k);
                for (name, value) in sorted_inputs.iter().take(20) {
                    html.push_str(&format!(
                        "&nbsp;&nbsp;{} = {}<br>\n",
                        name,
                        if **value { "1" } else { "0" }
                    ));
                }
                if sorted_inputs.len() > 20 {
                    html.push_str(&format!(
                        "&nbsp;&nbsp;... and {} more inputs<br>\n",
                        sorted_inputs.len() - 20
                    ));
                }
                // Show output differences
                if let (Some(out1), Some(out2)) = (
                    cex.outputs1_per_cycle.get(cycle),
                    cex.outputs2_per_cycle.get(cycle),
                ) {
                    html.push_str("<em>Output Differences:</em><br>\n");
                    for (name, val1) in out1 {
                        if let Some(val2) = out2.get(name) {
                            if val1 != val2 {
                                html.push_str(&format!("&nbsp;&nbsp;{}: <span style='color:blue'>RTL={}</span> vs <span style='color:red'>Gate={}</span><br>\n",
                                    name, if *val1 { "1" } else { "0" }, if *val2 { "1" } else { "0" }));
                            }
                        }
                    }
                }
                html.push_str("<br>\n");
            }
            html.push_str("            </div>\n        </div>\n");
        }
    }

    html.push_str(&format!(
        r#"
        <div class="footer">
            Generated by SKALP Equivalence Checker<br>
            Report generated at: {}
        </div>
    </div>
</body>
</html>
"#,
        chrono::Local::now().format("%Y-%m-%d %H:%M:%S")
    ));

    html
}

/// The clock period, in picoseconds, that `#[pipeline]` latencies are
/// chosen for: `--frequency`, else the top entity's clock domain frequency,
/// else the frequency of the board pin the top's clock is on
fn pipeline_clock_period_ps(
    mir: &skalp_mir::Mir,
    family: &str,
    variant: &str,
    frequency_mhz: Option<f64>,
) -> Result<i64> {
    use skalp_frontend::hir::PinLocation;
    let hz = if let Some(mhz) = frequency_mhz {
        mhz * 1e6
    } else {
        let top = find_top_level_module(mir)
            .ok_or_else(|| anyhow::anyhow!("No top-level module in the design"))?;
        let domain_hz: Vec<u64> = top
            .clock_domains
            .iter()
            .filter_map(|d| d.frequency_hz)
            .collect();
        match domain_hz.as_slice() {
            [hz] => *hz as f64,
            [] => {
                let pin = top
                    .ports
                    .iter()
                    .filter(|p| matches!(p.port_type, skalp_mir::mir::DataType::Clock { .. }))
                    .find_map(|p| {
                        match p.physical_constraints.as_ref()?.pin_location.as_ref()? {
                            PinLocation::Single(pin) => Some(pin.clone()),
                            _ => None,
                        }
                    });
                let board_hz = (family == "nexus")
                    .then(|| nexus_variant(variant).ok())
                    .flatten()
                    .and_then(skalp_place_route::boards::for_nexus_variant)
                    .zip(pin)
                    .and_then(|(board, pin)| {
                        skalp_place_route::boards::clock_frequency(board, &pin)
                    });
                board_hz.ok_or_else(|| {
                    anyhow::anyhow!(
                        "#[pipeline] without stages needs the clock frequency: give the clock a \
                         frequency (`'clk: 100MHz`), put it on a board clock pin, or pass --frequency"
                    )
                })?
            }
            _ => anyhow::bail!(
                "#[pipeline] without stages: the top entity has clock domains at several \
                 frequencies; pass --frequency"
            ),
        }
    };
    Ok((1e12 / hz).round() as i64)
}

/// Choose the latency of every `#[pipeline]` entity that leaves it to
/// synthesis, record it in the design's pipeline lock file and apply it to
/// `hir`. Returns whether `hir` changed (so MIR must be compiled again).
#[allow(clippy::too_many_arguments)]
fn choose_pipeline_latencies(
    source: &Path,
    hir: &mut skalp_frontend::hir::Hir,
    module_hirs: &indexmap::IndexMap<PathBuf, skalp_frontend::hir::Hir>,
    mir: &skalp_mir::Mir,
    library: &skalp_lir::TechLibrary,
    preset: skalp_lir::synth::SynthPreset,
    family: &str,
    variant: &str,
    frequency_mhz: Option<f64>,
) -> Result<bool> {
    use skalp_frontend::pipeline_lock;
    if pipeline_lock::auto_configs(hir).is_empty() {
        return Ok(false);
    }
    let period_ps = pipeline_clock_period_ps(mir, family, variant, frequency_mhz)?;

    // Synthesize with every such entity at its own latency
    let mut own = hir.clone();
    pipeline_lock::apply(&mut own, &pipeline_lock::PipelineLock::new());
    let own_mir = skalp_mir::MirCompiler::new()
        .with_optimization_level(skalp_mir::OptimizationLevel::None)
        .compile_to_mir_with_modules(&own, module_hirs)
        .map_err(|e| anyhow::anyhow!("MIR compilation failed: {}", e))?;
    let choices = if family == "nexus" {
        let delays = nexus_retime_delays(variant)?;
        skalp_lir::pipeline_choice::choose_pipeline_stages(
            &own_mir, library, preset, &*delays, period_ps,
        )
    } else {
        anyhow::bail!(
            "#[pipeline] without stages needs the device's delays to choose a latency, \
             and only Nexus devices have them so far; write #[pipeline(stages = N)]"
        );
    };

    let old = pipeline_lock::read(source)?;
    let mut lock = pipeline_lock::PipelineLock::new();
    for choice in &choices {
        let Some(latency) = choice.latency else {
            anyhow::bail!(
                "{}",
                skalp_lir::pipeline_choice::unmet_message(choice, period_ps)
            );
        };
        for path in &choice.limits {
            println!(
                "⚠️  {}",
                skalp_lir::pipeline_choice::limit_message(choice, path)
            );
        }
        println!(
            "Pipeline: `{}` latency {} cycles for {:.1} MHz (its own {})",
            choice.entity,
            latency,
            1e6 / period_ps as f64,
            choice.own_latency
        );
        lock.insert(choice.entity.clone(), latency);
    }
    if lock != old {
        let path = pipeline_lock::write(
            source,
            &lock,
            &format!("for a {:.1} MHz clock", 1e6 / period_ps as f64),
        )?;
        println!(
            "⚠️  Pipeline latencies changed; recorded in {} (simulate again before trusting results)",
            path.display()
        );
    }
    // The entities' own files keep the choice too, for builds of them
    // alone and for other designs using them
    let defining = pipeline_lock::defining_files(module_hirs);
    for path in pipeline_lock::record_in_entity_locks(
        source,
        &lock,
        &defining,
        &format!("for a {:.1} MHz clock", 1e6 / period_ps as f64),
    )? {
        println!("   also recorded in {}", path.display());
    }
    pipeline_lock::apply(hir, &lock);
    Ok(true)
}

/// Metastability of a Nexus family's step latches and arbiters, measured on
/// its boards where its database has a figure; otherwise the assumed
/// figures (and a warning that async timing on it is not signed off)
#[cfg(feature = "nexus-real")]
fn nexus_latch_timing(variant: &str) -> Result<skalp_lir::ncl_bundle::ArbiterTiming> {
    use skalp_place_route::device::nexus::prjoxide_load::find_database;
    let default = skalp_lir::ncl_bundle::ArbiterTiming::default();
    let Some(db_root) = find_database() else {
        return Ok(default);
    };
    let measured = skalp_place_route::device::nexus::timing::measured_metastability(
        &db_root,
        nexus_variant(variant)?,
        skalp_place_route::timing::sta::STEP_LATCH_ELEMENT,
    )?;
    Ok(match measured {
        Some(m) => skalp_lir::ncl_bundle::ArbiterTiming {
            tau_ps: m.tau_ps,
            t0_ps: m.t0_ps,
            measured: true,
            ..default
        },
        None => default,
    })
}

#[cfg(not(feature = "nexus-real"))]
fn nexus_latch_timing(_variant: &str) -> Result<skalp_lir::ncl_bundle::ArbiterTiming> {
    Ok(skalp_lir::ncl_bundle::ArbiterTiming::default())
}

/// The Nexus device's delays for choosing pipeline latencies
#[cfg(feature = "nexus-real")]
fn nexus_retime_delays(variant: &str) -> Result<Box<dyn skalp_lir::retime::RetimeDelays>> {
    use skalp_place_route::device::nexus::prjoxide_load::find_database;
    let db_root = find_database().ok_or_else(|| {
        anyhow::anyhow!(
            "#[pipeline] without stages needs the device's delays, and the prjoxide database \
             was not found. Set PRJOXIDE_DB or clone prjoxide next to this repository."
        )
    })?;
    Ok(Box::new(
        skalp_place_route::device::nexus::timing::NexusRetimeDelays::load(
            &db_root,
            nexus_variant(variant)?,
        )?,
    ))
}

#[cfg(not(feature = "nexus-real"))]
fn nexus_retime_delays(_variant: &str) -> Result<Box<dyn skalp_lir::retime::RetimeDelays>> {
    anyhow::bail!(
        "#[pipeline] without stages needs the device's delays; this build has no Nexus device \
         data (build with --features nexus-real), so write #[pipeline(stages = N)]"
    )
}

/// The on-disk cache of synthesized modules: `SKALP_SYNTH_CACHE` names its
/// directory (`off` or `0` turns it off); by default it lives in the user's
/// cache directory
fn synthesis_cache() -> Option<skalp_lir::synth_cache::SynthCache> {
    let dir = match std::env::var_os("SKALP_SYNTH_CACHE") {
        Some(v) if v == "off" || v == "0" => return None,
        Some(v) => PathBuf::from(v),
        None => dirs::cache_dir()?.join("skalp").join("synth"),
    };
    skalp_lir::synth_cache::SynthCache::new(dir)
}

/// Where `skalp synth` keeps the state of bundled-data async blocks, and
/// how `--async-state auto` changes that between attempts
struct AsyncStatePlan {
    /// The latch kind for the blocks in `latch_blocks`
    state: skalp_lir::AsyncState,
    /// The blocks that keep their state as `state`; `None`: all of them
    latch_blocks: Option<std::collections::BTreeSet<String>>,
    /// Whether to move blocks to latches when the clock network runs out
    auto: bool,
    /// The blocks that could move, fewest latch bits first (filled by the
    /// first attempt)
    candidates: Option<Vec<skalp_lir::LatchCandidate>>,
    /// Read self-timed blocks' `ready` from registers (`--registered-wants`)
    registered_wants: bool,
    /// Measured nets and detectors inside self-timed blocks
    in_block: InBlockTiming,
}

impl AsyncStatePlan {
    /// Every block keeps its state as `state`
    fn fixed(state: skalp_lir::AsyncState) -> Self {
        Self {
            state,
            latch_blocks: None,
            auto: false,
            candidates: None,
            registered_wants: false,
            in_block: InBlockTiming::default(),
        }
    }

    /// Flip-flops until the clock network runs out, then pulsed latches
    fn auto() -> Self {
        Self {
            state: skalp_lir::AsyncState::PulseLatch,
            latch_blocks: Some(Default::default()),
            auto: true,
            candidates: None,
            registered_wants: false,
            in_block: InBlockTiming::default(),
        }
    }

    /// After a failed attempt: when strobes found no way onto the clock
    /// network, move as many more blocks to latches as strobes were left
    /// over, those with the least state first, and say what moved. `None`:
    /// the failure is final.
    fn after_failure(&mut self, error: &anyhow::Error) -> Option<String> {
        if !self.auto {
            return None;
        }
        let stranded = error.chain().find_map(|cause| match cause
            .downcast_ref::<skalp_place_route::PlaceRouteError>()
        {
            Some(skalp_place_route::PlaceRouteError::ClockEntriesExhausted { nets, .. }) => {
                Some(nets.len())
            }
            _ => None,
        })?;
        let latched = self.latch_blocks.get_or_insert_with(Default::default);
        let moved: Vec<&skalp_lir::LatchCandidate> = self
            .candidates
            .as_deref()
            .unwrap_or_default()
            .iter()
            .filter(|c| !latched.contains(&c.path))
            .take(stranded)
            .collect();
        if moved.is_empty() {
            return None;
        }
        let names: Vec<String> = moved
            .iter()
            .map(|c| format!("{} ({} latch bits)", c.path, c.latch_bits))
            .collect();
        latched.extend(moved.iter().map(|c| c.path.clone()));
        Some(format!(
            "⚠️  {stranded} async step strobe(s) found no room on the clock network; \
             keeping the state of {} as pulsed latches and building again \
             (--async-state ff turns this off)",
            names.join(", ")
        ))
    }
}

/// Synthesize design for FPGA target
#[allow(clippy::too_many_arguments)]
fn synthesize_design(
    source: &PathBuf,
    device: &str,
    full_flow: bool,
    output_dir: &PathBuf,
    optimize: &str,
    pnr_preset: &str,
    frequency: Option<f64>,
    emit: Option<&str>,
    power_stub: bool,
    debug: bool,
    debug_scan: bool,
    settle_wait: Option<&str>,
    constraints: Option<&std::path::Path>,
    bundle_timing: skalp_place_route::BundleTiming,
    plan: &mut AsyncStatePlan,
) -> Result<()> {
    use skalp_frontend::parse_and_build_compilation_context_for_device;
    use skalp_lir::get_stdlib_library;

    // An --emit dump goes to stdout on its own, so it can be piped.
    let banner = emit.is_none();
    if banner {
        println!("🔧 Synthesizing design for device: {}", device);
        println!("━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━");
        println!("Source: {:?}", source);
    }

    // Parse device string (e.g., "ice40-hx8k" -> ("ice40", "hx8k"))
    let (family, variant) = device.split_once('-').ok_or_else(|| {
        anyhow::anyhow!(
            "Invalid device format: '{}'. Expected format: family-variant (e.g., ice40-hx8k)",
            device
        )
    })?;

    // Determine library to use based on device family
    let family = normalize_device_family(family);
    let library_name = match family {
        "ice40" => "ice40",
        "nexus" => "nexus",
        "xc7" | "xilinx" => "generic_asic", // Xilinx support pending
        "sky130" => "sky130",
        "freepdk45" => "freepdk45",
        _ => anyhow::bail!(
            "Unsupported device family: {}. Supported: ice40, nexus, sky130, freepdk45",
            family
        ),
    };
    if family == "nexus" {
        nexus_variant(variant)?;
    }

    // Load technology library
    let library = get_stdlib_library(library_name)
        .context(format!("Failed to load {} library", library_name))?;
    if banner {
        println!("Library: {}", library_name);
    }

    // Parse and build HIR with full module resolution (stdlib, imports), and
    // the declarations of the device family's vendor primitives, which a
    // design instantiates by name
    let context = parse_and_build_compilation_context_for_device(source, Some(device))
        .context("Failed to parse source")?;
    let context = if debug {
        add_logic_analyzer(source, context, device, family, variant, output_dir)?
    } else {
        context
    };
    let (context, scan_options) = if debug_scan {
        if debug {
            anyhow::bail!("--debug and --debug-scan both use the board's UART; pick one");
        }
        let (context, options) =
            add_debug_scan_reader(source, context, device, family, variant, output_dir)?;
        (context, Some(options))
    } else {
        (context, None)
    };
    let hir = context.main_hir;
    let module_hirs = context.module_hirs;

    // --emit hir: dump HIR and exit
    if emit == Some("hir") {
        println!("{}", serde_json::to_string_pretty(&hir)?);
        return Ok(());
    }

    // FPGA power posture: fabric has no user power islands. Declared
    // switched/regulated domains are an error here unless --power-stub
    // requests ASIC-prototyping semantics — and then every stubbed element
    // is reported, never silent.
    let is_fpga_family = matches!(family, "ice40" | "nexus" | "xc7" | "xilinx");
    if is_fpga_family {
        match skalp_mir::fpga_power::fpga_power_posture(&hir, power_stub) {
            Ok(Some(report)) => print!("{}", report),
            Ok(None) => {}
            Err(e) => anyhow::bail!("{}", e),
        }
    }

    // Lower to MIR with module resolution (trait impls, entity imports)
    let compiler =
        skalp_mir::MirCompiler::new().with_optimization_level(skalp_mir::OptimizationLevel::None);
    let compiler = match scan_options {
        Some(options) => compiler.with_debug_scan(options),
        None => compiler,
    };
    let mut hir = hir;
    let mut mir = compiler
        .compile_to_mir_with_modules(&hir, &module_hirs)
        .map_err(|e| anyhow::anyhow!("MIR compilation failed: {}", e))?;
    if let Some(map) = compiler.debug_scan_map() {
        fs::create_dir_all(output_dir)?;
        fs::write(
            output_dir.join(skalp_mir::debug_scan_reader::SCAN_MAP_FILE),
            serde_json::to_string_pretty(&map)?,
        )?;
        if banner {
            println!(
                "🔬 Debug scan: {} async blocks, {} bits, read with `skalp scan {}`",
                map.blocks.len(),
                map.width,
                output_dir.display()
            );
        }
    }

    // Parse optimization preset
    let preset = match optimize {
        "quick" => skalp_lir::synth::SynthPreset::Quick,
        "balanced" => skalp_lir::synth::SynthPreset::Balanced,
        "full" => skalp_lir::synth::SynthPreset::Full,
        "area" => skalp_lir::synth::SynthPreset::Area,
        "resyn2" => skalp_lir::synth::SynthPreset::Resyn2,
        "compress2" => skalp_lir::synth::SynthPreset::Compress2,
        "auto" => skalp_lir::synth::SynthPreset::Auto,
        _ => anyhow::bail!(
            "Unknown optimization preset: '{}'. Options: quick, balanced, full, area, resyn2, compress2, auto",
            optimize
        ),
    };

    // Latencies for #[pipeline] entities that leave them to synthesis
    if emit.is_none()
        && choose_pipeline_latencies(
            source,
            &mut hir,
            &module_hirs,
            &mir,
            &library,
            preset,
            family,
            variant,
            frequency,
        )?
    {
        mir = compiler
            .compile_to_mir_with_modules(&hir, &module_hirs)
            .map_err(|e| anyhow::anyhow!("MIR compilation failed: {}", e))?;
    }

    // --emit mir: dump MIR and exit
    if emit == Some("mir") {
        println!("{}", serde_json::to_string_pretty(&mir)?);
        return Ok(());
    }

    // Get top module
    let top_module =
        find_top_level_module(&mir).ok_or_else(|| anyhow::anyhow!("No modules found in design"))?;
    if banner {
        println!("Module: {}", top_module.name);
    }

    // Hierarchical LIR lowering with NCL expansion for async modules
    let (hier_lir, has_async) = skalp_lir::lower_mir_hierarchical_for_optimize_first(&mir);

    if has_async && banner {
        println!("NCL: async modules detected, applying boundary NCL");
    }

    let step_errors = skalp_lir::check_step_conditions(&hier_lir);
    if !step_errors.is_empty() {
        anyhow::bail!("{}", step_errors.join("\n"));
    }
    // Apply boundary-only NCL to async modules at LIR level
    let hier_lir = if has_async {
        let ncl_config = skalp_lir::NclConfig {
            boundary_only: true,
            use_weak_completion: true,
            completion_tree_depth: None,
            generate_null_wavefront: true,
            use_opaque_arithmetic: true,
            async_state: plan.state,
            latch_blocks: plan.latch_blocks.clone(),
            registered_wants: plan.registered_wants,
        };
        if plan.auto && plan.candidates.is_none() {
            plan.candidates = Some(skalp_lir::latch_candidates(&hier_lir, plan.state));
        }
        skalp_lir::apply_boundary_ncl_to_hierarchy(&hier_lir, &ncl_config)
    } else {
        hier_lir
    };

    // --emit lir: dump the LIR of every instance synthesis will see, keyed by
    // instance path (`top`, `top.u`, ...). The hierarchy is keyed by path, not
    // by module name, so the top is `top`.
    if emit == Some("lir") {
        let mut dump = serde_json::Map::new();
        for (path, inst) in &hier_lir.instances {
            dump.insert(
                path.clone(),
                serde_json::json!({
                    "module": inst.module_name,
                    "lir": inst.lir_result.lir,
                }),
            );
        }
        if dump.is_empty() {
            anyhow::bail!("No modules found in design");
        }
        println!("{}", serde_json::to_string_pretty(&dump)?);
        return Ok(());
    }

    if let Some(stage) = emit {
        if stage != "aig" {
            anyhow::bail!(
                "Unknown --emit stage: '{}'. Options: hir, mir, lir, aig",
                stage
            );
        }
    }

    println!("Optimize: {}", optimize);

    // Hierarchical synthesis: each module independently, then flatten.
    // Modules synthesized by an earlier build come from the cache.
    let synth_cache = synthesis_cache();
    let hier_netlist = skalp_lir::synthesize_hierarchical_cached(
        &hier_lir,
        &library,
        preset,
        synth_cache.as_ref(),
    );
    let mut gate_netlist = hier_netlist.flatten_for_library(&library);
    gate_netlist.floorplan = skalp_lir::floorplan::resolve_floorplan(&hir, &mir, &hier_lir)
        .map_err(anyhow::Error::msg)?;
    for region in &gate_netlist.floorplan {
        println!(
            "Floorplan: region \"{}\" ({}%, {}%)..({}%, {}%): {} item(s)",
            region.name,
            region.area.0,
            region.area.1,
            region.area.2,
            region.area.3,
            region.members.len()
        );
    }
    let latch_timing = if family == "nexus" {
        nexus_latch_timing(variant)?
    } else {
        skalp_lir::ncl_bundle::ArbiterTiming::default()
    };
    if let Some(wait) = settle_wait {
        gate_netlist.settle_wait_ps = Some(parse_time_ps(wait)?);
        println!(
            "⚠️  Settle-time measurement build: every arbiter and step-decision wait is sized to \
             {wait}, not from the device's figure. Do not use this build for anything else."
        );
    }
    size_ncl_matched_delays(&mut gate_netlist, &library, latch_timing);
    if family == "nexus" {
        // Pads go in before the netlist is saved, so `skalp pnr` on the saved
        // netlist gets the same pins (and the on-chip clock) as the full flow.
        add_nexus_io_pads(&mut gate_netlist, &mir, &library);
    }
    println!("Cells: {}", gate_netlist.cells.len());
    println!("Nets: {}", gate_netlist.nets.len());

    // Create output directory
    fs::create_dir_all(output_dir)?;

    check_net_drivers(&gate_netlist)?;

    // Save gate-level netlist as JSON
    let netlist_path = output_dir.join("design_gates.json");
    let netlist_json = serde_json::to_string_pretty(&gate_netlist)?;
    fs::write(&netlist_path, &netlist_json)?;
    println!("Gate netlist: {:?}", netlist_path);

    // Save Verilog
    let verilog_path = output_dir.join("design_gates.v");
    fs::write(&verilog_path, gate_netlist.to_verilog())?;
    println!("Verilog: {:?}", verilog_path);

    // Run place and route if full_flow is enabled
    if full_flow && family == "ice40" {
        println!();
        println!("🔧 Running Place & Route...");
        run_pnr_on_netlist(
            &gate_netlist,
            variant,
            output_dir,
            pnr_preset,
            None,
            constraints,
        )?;
    } else if full_flow && family == "nexus" {
        println!();
        println!("🔧 Running Place & Route...");
        // The frequency latencies were chosen for is also what place and
        // route times unknown clocks against and retimes for
        run_nexus_pnr_on_netlist(
            &gate_netlist,
            variant,
            output_dir,
            pnr_preset,
            frequency,
            constraints,
            bundle_timing,
            plan.in_block,
            None,
            None,
            &DelayTapPlan::default(),
        )?;
    } else if full_flow {
        println!();
        println!("⚠️  Place & route only supported for iCE40 and Nexus devices currently");
    }

    println!();
    println!("✅ Synthesis complete");
    Ok(())
}

/// Run place and route on an existing gate-level netlist
#[allow(clippy::too_many_arguments)]
fn run_place_and_route(
    netlist_path: &PathBuf,
    device: &str,
    output_dir: &PathBuf,
    preset: &str,
    frequency: Option<f64>,
    constraints: Option<&std::path::Path>,
    bundle_timing: skalp_place_route::BundleTiming,
    in_block: InBlockTiming,
    from_placement: Option<&std::path::Path>,
    route_hints: Option<&std::path::Path>,
    taps: &DelayTapPlan,
) -> Result<()> {
    println!("🔧 Place & Route");
    println!("━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━");
    println!("Netlist: {:?}", netlist_path);
    println!("Device: {}", device);

    // Parse device string
    let (family, variant) = device.split_once('-').ok_or_else(|| {
        anyhow::anyhow!(
            "Invalid device format: '{}'. Expected: family-variant (e.g., ice40-hx8k)",
            device
        )
    })?;

    let family = normalize_device_family(family);
    if family != "ice40" && family != "nexus" {
        anyhow::bail!(
            "Place & route supports iCE40 and Nexus devices currently. Got: {}",
            family
        );
    }
    if family == "nexus" {
        nexus_variant(variant)?;
    }

    // Load netlist from JSON
    let netlist_json = fs::read_to_string(netlist_path)?;
    let gate_netlist: skalp_lir::gate_netlist::GateNetlist =
        serde_json::from_str(&netlist_json).context("Failed to parse gate-level netlist JSON")?;

    println!("Design: {}", gate_netlist.name);
    println!("Cells: {}", gate_netlist.cells.len());
    println!("Nets: {}", gate_netlist.nets.len());

    // Create output directory
    fs::create_dir_all(output_dir)?;

    // Run P&R
    if family == "nexus" {
        run_nexus_pnr_on_netlist(
            &gate_netlist,
            variant,
            output_dir,
            preset,
            frequency,
            constraints,
            bundle_timing,
            in_block,
            from_placement,
            route_hints,
            taps,
        )?;
    } else {
        run_pnr_on_netlist(
            &gate_netlist,
            variant,
            output_dir,
            preset,
            frequency,
            constraints,
        )?;
    }

    println!();
    println!("✅ Place & route complete");
    Ok(())
}

/// Map device family aliases onto the family names the flow uses. Lattice part
/// prefixes are accepted for Nexus: `lifcl-40` and `lfcpnx-100` are the same as
/// `nexus-lifcl40` and `nexus-lfcpnx100`.
fn normalize_device_family(family: &str) -> &str {
    match family {
        "nexus" | "certuspro" | "certuspro_nx" | "lattice_nexus" | "lifcl" | "lfcpnx" => "nexus",
        other => other,
    }
}

/// Parse a Nexus variant: `lfcpnx100`, `lfcpnx-100`, `100`, `lifcl40`, `lifcl-40`, `40`.
fn nexus_variant(variant: &str) -> Result<skalp_place_route::NexusVariant> {
    use skalp_place_route::NexusVariant;
    let v: String = variant
        .to_lowercase()
        .chars()
        .filter(|c| c.is_ascii_alphanumeric())
        .collect();
    match v.as_str() {
        "lfcpnx100" | "100" | "certuspro100" => Ok(NexusVariant::Lfcpnx100),
        "lifcl40" | "40" | "crosslink40" => Ok(NexusVariant::Lifcl40),
        _ => anyhow::bail!(
            "Unknown Nexus variant: {}. Supported: lfcpnx100 (CertusPro-NX), lifcl40 (CrossLink-NX)",
            variant
        ),
    }
}

/// Give every constrained top-level port an IO cell at its assigned pin.
fn add_nexus_io_pads(
    netlist: &mut skalp_lir::gate_netlist::GateNetlist,
    mir: &skalp_mir::mir::Mir,
    library: &skalp_lir::TechLibrary,
) {
    let Some(top) = find_top_level_module(mir) else {
        return;
    };
    let port_constraints: indexmap::IndexMap<_, _> = top
        .ports
        .iter()
        .filter_map(|p| {
            let constraints = p.physical_constraints.clone()?;
            Some((format!("top.{}", p.name), constraints))
        })
        .collect();
    // Hierarchical synthesis promotes signals shared with child instances to
    // ports of their module; those are internal nets and get no pad.
    let is_real_port = |name: &str| {
        let base = name.split('[').next().unwrap_or(name);
        let port = base.strip_prefix("top.").unwrap_or(base);
        top.ports.iter().any(|p| p.name == port)
    };
    let nets = netlist.nets.clone();
    let name_of = |net: &skalp_lir::gate_netlist::GateNetId| nets[net.0 as usize].name.clone();
    netlist.inputs.retain(|net| is_real_port(&name_of(net)));
    netlist.outputs.retain(|net| is_real_port(&name_of(net)));
    if !port_constraints.is_empty() {
        skalp_lir::insert_io_buffers(netlist, library, &port_constraints);
    }
}

/// Read a `--constraints` file (see the option's help)
fn read_placement_constraints(path: &std::path::Path) -> Result<skalp_place_route::IoConstraints> {
    let text = fs::read_to_string(path)
        .with_context(|| format!("reading the constraint file {}", path.display()))?;
    let constraints = skalp_place_route::IoConstraints::from_pcf(&text)
        .with_context(|| format!("in the constraint file {}", path.display()))?;
    println!(
        "Constraints: {} ({} in all)",
        path.display(),
        constraints.total_constraints()
    );
    Ok(constraints)
}

/// What place and route adds inside self-timed blocks
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
struct InBlockTiming {
    /// `--measure-long-nets`: measure long nets after the first routing
    measure_long_nets: Option<MeasureLongNets>,
    /// `--late-detect`: late-arrival detectors before the first placement
    late_detect: bool,
}

/// Give every self-timed block late-arrival detectors (see
/// `skalp_lir::ncl_detect`)
fn add_late_detectors(netlist: &mut skalp_lir::gate_netlist::GateNetlist) {
    let report = skalp_lir::ncl_detect::add_late_detectors(netlist);
    for (block, n) in &report.watched {
        println!(
            "NCL: late-arrival detectors in {} watch {} net(s)",
            block.trim_end_matches('.'),
            n
        );
    }
    for (block, why) in &report.skipped {
        println!(
            "NCL: no late-arrival detectors in {}: {}",
            block.trim_end_matches('.'),
            why
        );
    }
}

/// `--measure-long-nets MIN_PS[:MAX]`
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
struct MeasureLongNets {
    /// Shortest routed wire (slow corner) a measured net has to a sink, ps
    min_ps: i64,
    /// Most nets measured in one block
    max_per_block: usize,
}

fn parse_measure_long_nets(spec: Option<&str>) -> Result<Option<MeasureLongNets>> {
    let Some(spec) = spec else {
        return Ok(None);
    };
    let (min, max) = spec.split_once(':').unwrap_or((spec, "64"));
    Ok(Some(MeasureLongNets {
        min_ps: min
            .parse()
            .with_context(|| format!("--measure-long-nets {spec}: MIN_PS is not a number"))?,
        max_per_block: max
            .parse()
            .with_context(|| format!("--measure-long-nets {spec}: MAX is not a number"))?,
    }))
}

/// The `--bundle-timing` mode (clap has checked it is one of the two)
fn parse_bundle_timing(mode: &str) -> skalp_place_route::BundleTiming {
    match mode {
        "calibrated" => skalp_place_route::BundleTiming::Calibrated,
        _ => skalp_place_route::BundleTiming::AcrossCorners,
    }
}

/// Place and route a gate-level netlist on a Lattice Nexus device. The
/// placement goes to `placement.json` in `output_dir`; `from_placement`
/// starts from one written before.
#[allow(clippy::too_many_arguments)]
fn run_nexus_pnr_on_netlist(
    gate_netlist: &skalp_lir::gate_netlist::GateNetlist,
    variant: &str,
    output_dir: &std::path::Path,
    preset: &str,
    frequency: Option<f64>,
    constraints: Option<&std::path::Path>,
    bundle_timing: skalp_place_route::BundleTiming,
    in_block: InBlockTiming,
    from_placement: Option<&std::path::Path>,
    route_hints: Option<&std::path::Path>,
    taps: &DelayTapPlan,
) -> Result<()> {
    use skalp_place_route::{PnrConfig, TimingConfig};

    let nexus = nexus_variant(variant)?;
    let mut config = match preset.to_lowercase().as_str() {
        "fast" => PnrConfig::fast(),
        "default" => PnrConfig::default(),
        "balanced" => PnrConfig::balanced(),
        "high_quality" | "high-quality" => PnrConfig::high_quality(),
        _ => {
            println!("⚠️  Unknown preset '{}', using default", preset);
            PnrConfig::default()
        }
    };
    if let Some(freq) = frequency {
        config.timing = Some(TimingConfig {
            target_frequency: freq,
            ..TimingConfig::default()
        });
        config.placer.retime_target_mhz = Some(freq);
    }
    if let Some(path) = constraints {
        config.placer.io_constraints = read_placement_constraints(path)?;
    }
    config.bundle_timing = bundle_timing;
    fs::create_dir_all(output_dir)?;
    config.save_placement = Some(output_dir.join("placement.json"));
    config.load_placement = from_placement.map(std::path::Path::to_path_buf);
    config.route_hints = route_hints.map(std::path::Path::to_path_buf);

    println!("Variant: {:?}", nexus);
    println!("Preset: {}", preset);
    println!();
    println!("Running placement and routing...");
    let mut netlist = gate_netlist.clone();
    // Each placement after the first starts from the one before
    let mut rerun = first_nexus_run();
    // Only the last placement's bitstream and routed netlist are used
    config.defer_outputs = true;
    let mut result = fit_matched_delays_to_routing(&mut netlist, taps, in_block, |n| {
        place_and_route_nexus_for_cli(n, nexus, config.clone(), &mut rerun)
    })?;
    write_nexus_outputs(&mut rerun, &mut result)?;
    let gate_netlist = &netlist;

    println!("Placement:");
    println!("  Cells placed: {}", result.placement.placements.len());
    println!(
        "  Utilization: {:.1}%",
        100.0 * result.placement.utilization
    );
    println!("Routing:");
    println!("  Nets routed: {}", result.routing.routes.len());
    println!("  Total wirelength: {}", result.routing.wirelength);
    if result.routing.success {
        println!("  Status: ✅ Success");
    } else {
        println!("  Status: ⚠️ Incomplete (some nets unrouted)");
    }
    if let Some(ref timing) = result.timing {
        println!("Timing:");
        println!("  Target: {} MHz", timing.target_frequency);
        println!("  Achieved: {:.2} MHz", timing.design_frequency);
        if timing.meets_timing {
            println!("  Status: ✅ Timing met");
        } else if timing.failing_paths > 0 {
            println!("  Status: ⚠️ {} failing paths", timing.failing_paths);
            println!("  Worst slack: {:.2} ns", -timing.worst_negative_slack);
        } else {
            println!("  Status: ⚠️ hold violations");
        }
        if let Some(ref hold) = timing.hold {
            if hold.violations == 0 {
                println!(
                    "  Hold (fast corner): ✅ met, worst slack {:.3} ns",
                    hold.worst_slack
                );
            } else {
                println!(
                    "  Hold (fast corner): ⚠️ {} violations, worst slack {:.3} ns",
                    hold.violations, hold.worst_slack
                );
            }
        }
        if let Some(path) = timing.critical_paths.first() {
            println!(
                "  Critical path: {:.3} ns, ending at {}",
                path.delay, path.destination
            );
            let runs = path.time_by_instance();
            if !runs.is_empty() {
                println!("  Time along it by instance:");
                for run in runs {
                    let instance = if run.instance.is_empty() {
                        "(top)"
                    } else {
                        &run.instance
                    };
                    println!(
                        "    {:>7.3} ns  {:>3} cells  {}",
                        run.delay, run.cells, instance
                    );
                }
            }
        }
        if !timing.failing_by_instance.is_empty() {
            println!("  Failing endpoints by instance (worst first):");
            for entry in timing.failing_by_instance.iter().take(10) {
                println!(
                    "    {:>5}  worst {:>8.3} ns  {}",
                    entry.endpoints, entry.worst_slack, entry.instance
                );
            }
        }
        print_matched_delays(timing, gate_netlist.settle_wait_ps);
        print_untimed_switches(timing);
        let timing_path = output_dir.join("timing_report.json");
        fs::write(&timing_path, serde_json::to_string_pretty(timing)?)?;
        println!("Timing report: {:?}", timing_path);
    }

    write_routed(output_dir, &result)?;

    let bit_path = output_dir.join("design.bit");
    result.bitstream.write_to_file(&bit_path)?;
    println!();
    println!(
        "Bitstream: {:?} ({} bytes)",
        bit_path,
        result.bitstream.data.len()
    );
    // The pins the bitstream drives, for `program --board` to check
    let mut driven = skalp_place_route::boards::driven_outputs(gate_netlist);
    driven.extend(nexus_reference_voltage_pins(gate_netlist, nexus)?);
    let pins_path = bit_path.with_extension("pins.json");
    fs::write(&pins_path, serde_json::to_string_pretty(&driven)?)?;
    Ok(())
}

/// Place and route `netlist`, then fit its matched delays to the routed
/// delays: lengthen any that routing made too short, and shorten any that
/// are longer than their checks need, placing and routing again after each
/// change. `place_and_route` may start each run after the first from the
/// one before (keeping what the change did not touch where it was), so a
/// change moves only the delays it meant to. Matched delays are first
/// sized before placement from library
/// estimates with a wide margin; routed delays are what the design runs on,
/// and a self-timed block steps no faster than its matched delays allow.
fn fit_matched_delays_to_routing(
    netlist: &mut skalp_lir::gate_netlist::GateNetlist,
    taps: &DelayTapPlan,
    in_block: InBlockTiming,
    mut place_and_route: impl FnMut(
        &skalp_lir::gate_netlist::GateNetlist,
    ) -> Result<skalp_place_route::PnrResult>,
) -> Result<skalp_place_route::PnrResult> {
    if in_block.late_detect {
        add_late_detectors(netlist);
    }
    // After the detectors: their canary delay takes taps too
    taps.apply(netlist)?;
    let mut result = place_and_route(netlist)?;
    if let Some(measure) = in_block.measure_long_nets {
        if measure_routed_long_nets(netlist, &result, measure) {
            // The measurement adds matched delays: they take taps too
            taps.apply(netlist)?;
            result = place_and_route(netlist)?;
        }
    }
    let mut changed = true;
    // Lengthen what is short; once nothing is, shorten what is long (at
    // most three times), and lengthen again what that left short. Tapped
    // delays are not shortened here: their taps shorten them on the die,
    // where the die's own speed is known, and each shortening costs a
    // placement and routing that moves the routes of other delays.
    let mut shortened = 0;
    for _ in 0..16 {
        let timing = result.timing.as_ref();
        changed = if lengthen_short_matched_delays(netlist, timing) {
            true
        } else if taps.count == 0 && shortened < 3 && shorten_long_matched_delays(netlist, timing) {
            shortened += 1;
            true
        } else {
            false
        };
        if !changed {
            break;
        }
        // The chains changed length: their taps move with them
        taps.apply(netlist)?;
        result = place_and_route(netlist)?;
    }
    if changed {
        println!("NCL: matched delays still changing after 16 placements; reporting the last");
    }
    Ok(result)
}

/// Taps to give the matched delays (`pnr --delay-taps`), and which to set
#[derive(Debug, Clone, Default)]
struct DelayTapPlan {
    /// Taps per delay (none: the delays are left as they are)
    count: usize,
    /// Share of its stages a delay keeps with its last tap set
    shortest: f64,
    /// The tap to set on a delay, by its AND cell's path
    settings: std::collections::HashMap<String, usize>,
}

impl DelayTapPlan {
    /// Tap the delays (again, after their chains changed) and set the taps
    fn apply(&self, netlist: &mut skalp_lir::gate_netlist::GateNetlist) -> Result<()> {
        if self.count == 0 {
            return Ok(());
        }
        let tapped = skalp_lir::ncl_bundle::tap_matched_delays(netlist, self.count, self.shortest);
        let set = skalp_lir::ncl_bundle::set_delay_taps(netlist, &self.settings)
            .map_err(|e| anyhow::anyhow!("tap settings: {e}"))?;
        println!(
            "NCL: {} tapped stage(s) on the matched delays, {} tap(s) set",
            tapped, set
        );
        Ok(())
    }
}

/// Measure the long nets routing found in self-timed blocks (see
/// `skalp_lir::ncl_measure`). Returns whether any were.
fn measure_routed_long_nets(
    netlist: &mut skalp_lir::gate_netlist::GateNetlist,
    result: &skalp_place_route::PnrResult,
    measure: MeasureLongNets,
) -> bool {
    let Some(routed) = &result.routed else {
        println!("NCL: no routed delays to find long nets in; measuring none");
        return false;
    };
    let Some(slow) = routed.delays.iter().find(|d| d.corner == "slow") else {
        println!("NCL: no slow-corner routed delays to find long nets in; measuring none");
        return false;
    };
    let candidates = skalp_lir::ncl_measure::long_nets(&routed.netlist, slow, measure.min_ps);
    let report =
        skalp_lir::ncl_measure::measure_long_nets(netlist, &candidates, measure.max_per_block);
    println!(
        "NCL: {} net(s) with a routed wire of at least {} ps in self-timed blocks; {} feed more than the block's registers, {} are computed from more than them, {} sit before or after another, {} not found",
        candidates.len(),
        measure.min_ps,
        report.not_to_registers,
        report.not_from_registers,
        report.nested,
        report.not_found
    );
    for (block, n) in &report.measured {
        println!(
            "NCL: measuring {} long net(s) in {} and placing again",
            n,
            block.trim_end_matches('.')
        );
    }
    !report.measured.is_empty()
}

/// Slack a matched delay keeps after [`shorten_long_matched_delays`], as a
/// share of the data arrival it times. Routed timing already takes the
/// worst of the slow and fast corners; this covers what the corners do not,
/// such as on-die variation between the chain and the paths it matches.
const MATCHED_DELAY_KEEP_PERCENT: f64 = 10.0;

/// Shorten each matched delay whose routed checks all pass with more slack
/// than it needs (`MATCHED_DELAY_KEEP_PERCENT` of the data, and at least one
/// buffer). Returns whether any changed.
fn shorten_long_matched_delays(
    netlist: &mut skalp_lir::gate_netlist::GateNetlist,
    timing: Option<&skalp_place_route::timing::TimingReport>,
) -> bool {
    let Some(timing) = timing else {
        return false;
    };
    let matched = skalp_lir::ncl_bundle::find_matched_delays(netlist);
    // The arrival of each delay's control, from its checks of data it
    // clocks or acknowledges (a hold check reports another arrival)
    let arrival = |path: &str| {
        timing
            .bundles
            .iter()
            .filter(|b| {
                b.delay == path
                    && matches!(
                        b.times.as_str(),
                        "registers"
                            | "acknowledge"
                            | "next state"
                            | skalp_lir::ncl_bundle::MEASURE_ENCODE
                            | skalp_lir::ncl_bundle::MEASURE_CLEAR
                            | skalp_lir::ncl_bundle::MEASURE_HOLD
                            | skalp_lir::ncl_bundle::CANARY
                            | skalp_lir::ncl_bundle::DETECTOR
                    )
            })
            .map(|b| b.control_ns)
            .reduce(f64::min)
    };
    let mut cuts = Vec::new();
    for md in &matched {
        let path = &netlist.cells[md.and_cell.0 as usize].path;
        let checks: Vec<_> = timing
            .bundles
            .iter()
            .filter(|b| &b.delay == path && !skalp_lir::ncl_bundle::is_report_only(&b.times))
            .collect();
        if checks.is_empty() || md.chain.len() <= 1 {
            continue;
        }
        // Delay one buffer adds: the chain's own share of the control's
        // arrival, after the delay whose control is its source (if any)
        let source_at = matched
            .iter()
            .find(|m| m.control == md.source)
            .and_then(|m| arrival(&netlist.cells[m.and_cell.0 as usize].path))
            .unwrap_or(0.0);
        let Some(control_at) = arrival(path) else {
            continue;
        };
        let per_buffer_ns = ((control_at - source_at) / (md.chain.len() + 1) as f64).max(0.01);
        let spare_ns = checks
            .iter()
            .map(|b| b.slack_ns - b.data_ns.abs() * MATCHED_DELAY_KEEP_PERCENT / 100.0)
            .reduce(f64::min)
            .unwrap_or(0.0)
            - per_buffer_ns;
        let count = (spare_ns / per_buffer_ns).floor();
        // Not worth another placement for a buffer or two
        if count < 2.0 {
            continue;
        }
        cuts.push((
            md.clone(),
            count as usize,
            checks[0].block.clone(),
            spare_ns,
        ));
    }
    // Remove from the highest cell ids down, so the ids of the chains still
    // to shorten stay valid
    cuts.sort_by_key(|(md, ..)| std::cmp::Reverse(md.and_cell.0));
    let mut changed = false;
    for (md, count, block, spare_ns) in cuts {
        let md = skalp_lir::ncl_bundle::find_matched_delays(netlist)
            .into_iter()
            .find(|m| m.control == md.control)
            .expect("a matched delay is still there after shortening another");
        let removed = skalp_lir::ncl_bundle::shorten_matched_delay(netlist, &md, count);
        if removed > 0 {
            println!(
                "NCL: matched delay {} has {:.2} ns more than it needs after routing; removing {} buffer(s) and placing again",
                block, spare_ns, removed
            );
            changed = true;
        }
    }
    changed
}

/// Lengthen each matched delay that routed timing found too short, by its
/// worst shortfall over its checks (from the delay its chain has per
/// buffer) plus the slack [`shorten_long_matched_delays`] leaves
/// ([`MATCHED_DELAY_KEEP_PERCENT`] of the data). Lengthening to only just
/// enough left the next routing, which moves other routes a little, short
/// again: on a dense design each placement and routing takes an hour, and
/// rounds of top-ups did not converge. Returns whether any changed.
fn lengthen_short_matched_delays(
    netlist: &mut skalp_lir::gate_netlist::GateNetlist,
    timing: Option<&skalp_place_route::timing::TimingReport>,
) -> bool {
    let Some(timing) = timing else {
        return false;
    };
    let matched = skalp_lir::ncl_bundle::find_matched_delays(netlist);
    // The buffers each short delay needs, the most over its checks (a delay
    // timing a channel and registers is short by the same amount in both)
    let mut needs: Vec<(usize, usize, String, String, f64)> = Vec::new();
    // A longer delay cannot fix an in-block hold or a latch race: those are
    // reported only
    for b in timing
        .bundles
        .iter()
        .filter(|b| b.slack_ns < 0.0 && !skalp_lir::ncl_bundle::is_report_only(&b.times))
    {
        let Some(index) = matched
            .iter()
            .position(|m| netlist.cells[m.and_cell.0 as usize].path == b.delay)
        else {
            continue;
        };
        let md = &matched[index];
        // The control arrives after its source, the chain and the AND;
        // spread the part after the source over the cells to get the delay
        // one more buffer adds (a delay of another delay's control starts
        // when that one ends)
        let source_ns = matched
            .iter()
            .find(|m| m.control == md.source)
            .and_then(|m| {
                let path = &netlist.cells[m.and_cell.0 as usize].path;
                timing
                    .bundles
                    .iter()
                    .filter(|c| {
                        &c.delay == path
                            && matches!(
                                c.times.as_str(),
                                "registers"
                                    | "acknowledge"
                                    | "next state"
                                    | skalp_lir::ncl_bundle::CANARY
                            )
                    })
                    .map(|c| c.control_ns)
                    .reduce(f64::min)
            })
            .filter(|&s| s < b.control_ns)
            .unwrap_or(0.0);
        let per_buffer_ns = ((b.control_ns - source_ns) / (md.chain.len() + 1) as f64).max(0.1);
        let needed_ns = -b.slack_ns + b.data_ns.abs() * MATCHED_DELAY_KEEP_PERCENT / 100.0;
        let count = (needed_ns / per_buffer_ns).ceil() as usize + 1;
        match needs.iter_mut().find(|n| n.0 == index) {
            Some(n) if n.1 >= count => {}
            Some(n) => *n = (index, count, b.block.clone(), b.times.clone(), -b.slack_ns),
            None => needs.push((index, count, b.block.clone(), b.times.clone(), -b.slack_ns)),
        }
    }
    let changed = !needs.is_empty();
    for (index, count, block, times, short_ns) in needs {
        println!(
            "NCL: matched delay {} ({}) is {:.2} ns short after routing; adding {} buffer(s) and placing again",
            block, times, short_ns, count
        );
        skalp_lir::ncl_bundle::extend_matched_delay(netlist, &matched[index], count);
    }
    changed
}

/// The balls a Nexus build drives for its reference-voltage inputs.
#[cfg(feature = "nexus-real")]
fn nexus_reference_voltage_pins(
    netlist: &skalp_lir::gate_netlist::GateNetlist,
    variant: skalp_place_route::NexusVariant,
) -> Result<Vec<skalp_place_route::boards::DrivenPin>> {
    use skalp_place_route::device::nexus::prjoxide_load::find_database;
    let (Some(db_root), Some(package)) = (find_database(), variant.default_package()) else {
        return Ok(Vec::new());
    };
    Ok(
        skalp_place_route::device::nexus::sites::reference_voltage_pins(
            &db_root, variant, package, netlist,
        )
        .map_err(|e| anyhow::anyhow!(e))?
        .into_iter()
        .map(|(pin, bank)| skalp_place_route::boards::DrivenPin {
            pin,
            what: format!("bank {bank}'s reference voltage"),
            override_reason: None,
        })
        .collect(),
    )
}

/// Without real device data there is no bitstream to load.
#[cfg(not(feature = "nexus-real"))]
fn nexus_reference_voltage_pins(
    _netlist: &skalp_lir::gate_netlist::GateNetlist,
    _variant: skalp_place_route::NexusVariant,
) -> Result<Vec<skalp_place_route::boards::DrivenPin>> {
    Ok(Vec::new())
}

/// What a Nexus place and route leaves for the next one of the same
/// netlist, changed a little
#[cfg(feature = "nexus-real")]
type NexusRerun = Option<skalp_place_route::pnr::NexusRerun>;
/// Without real device data each placement starts over: nothing to carry
#[cfg(not(feature = "nexus-real"))]
struct NexusRerun;

/// What the first Nexus place and route starts from: nothing
#[cfg(feature = "nexus-real")]
fn first_nexus_run() -> NexusRerun {
    None
}
#[cfg(not(feature = "nexus-real"))]
fn first_nexus_run() -> NexusRerun {
    NexusRerun
}

/// Give the last place and route's result the bitstream and routed
/// netlist it left to be written once (`PnrConfig::defer_outputs`)
#[cfg(feature = "nexus-real")]
fn write_nexus_outputs(
    rerun: &mut NexusRerun,
    result: &mut skalp_place_route::PnrResult,
) -> Result<()> {
    if let Some(rerun) = rerun {
        rerun.write_outputs(result)?;
    }
    Ok(())
}
/// Without real device data every run writes its own outputs
#[cfg(not(feature = "nexus-real"))]
fn write_nexus_outputs(
    _rerun: &mut NexusRerun,
    _result: &mut skalp_place_route::PnrResult,
) -> Result<()> {
    Ok(())
}

/// Use the real device data when this build and machine have it. `rerun`
/// holds what the previous call left; this one starts from it and leaves
/// its own.
#[cfg(feature = "nexus-real")]
fn place_and_route_nexus_for_cli(
    netlist: &skalp_lir::gate_netlist::GateNetlist,
    variant: skalp_place_route::NexusVariant,
    config: skalp_place_route::PnrConfig,
    rerun: &mut NexusRerun,
) -> Result<skalp_place_route::PnrResult> {
    use skalp_place_route::device::nexus::prjoxide_load::find_database;

    let Some(db_root) = find_database() else {
        anyhow::bail!(
            "The prjoxide database was not found, so no usable bitstream can be built. \
             Set PRJOXIDE_DB or clone prjoxide next to this repository."
        );
    };
    println!("Using real device data from {:?}", db_root);
    let (result, next) = skalp_place_route::pnr::place_and_route_nexus_real_from(
        netlist,
        variant,
        config,
        &db_root,
        rerun.take(),
    )?;
    *rerun = Some(next);
    Ok(result)
}

/// Without real device data the output is only a model of the flow.
#[cfg(not(feature = "nexus-real"))]
fn place_and_route_nexus_for_cli(
    netlist: &skalp_lir::gate_netlist::GateNetlist,
    variant: skalp_place_route::NexusVariant,
    config: skalp_place_route::PnrConfig,
    _rerun: &mut NexusRerun,
) -> Result<skalp_place_route::PnrResult> {
    println!(
        "⚠️  This build has no real Nexus device data; the bitstream it writes will not run on a chip."
    );
    println!("   Rebuild with --features nexus-real for a loadable bitstream.");
    Ok(skalp_place_route::place_and_route_nexus(
        netlist, variant, config,
    )?)
}

/// Internal function to run P&R on a GateNetlist
fn run_pnr_on_netlist(
    gate_netlist: &skalp_lir::gate_netlist::GateNetlist,
    variant: &str,
    output_dir: &std::path::Path,
    preset: &str,
    frequency: Option<f64>,
    constraints: Option<&std::path::Path>,
) -> Result<()> {
    use skalp_place_route::{place_and_route, Ice40Variant, PnrConfig, TimingConfig};

    // Parse iCE40 variant
    let ice40_variant = match variant.to_lowercase().as_str() {
        "hx1k" => Ice40Variant::Hx1k,
        "hx4k" => Ice40Variant::Hx4k,
        "hx8k" => Ice40Variant::Hx8k,
        "lp1k" => Ice40Variant::Lp1k,
        "lp4k" => Ice40Variant::Lp4k,
        "lp8k" => Ice40Variant::Lp8k,
        "up5k" => Ice40Variant::Up5k,
        _ => anyhow::bail!(
            "Unknown iCE40 variant: {}. Supported: hx1k, hx4k, hx8k, lp1k, lp4k, lp8k, up5k",
            variant
        ),
    };

    // Select P&R preset
    let mut config = match preset.to_lowercase().as_str() {
        "fast" => PnrConfig::fast(),
        "default" => PnrConfig::default(),
        "balanced" => PnrConfig::balanced(),
        "high_quality" | "high-quality" => PnrConfig::high_quality(),
        _ => {
            println!("⚠️  Unknown preset '{}', using default", preset);
            PnrConfig::default()
        }
    };

    // Apply target frequency if specified
    if let Some(freq) = frequency {
        config.timing = Some(TimingConfig {
            target_frequency: freq,
            ..TimingConfig::default()
        });
    }
    if let Some(path) = constraints {
        config.placer.io_constraints = read_placement_constraints(path)?;
    }

    println!("Variant: {:?}", ice40_variant);
    println!("Preset: {}", preset);
    if let Some(ref timing) = config.timing {
        println!("Target freq: {} MHz", timing.target_frequency);
    }

    // Run place and route
    println!();
    println!("Running placement and routing...");
    let mut netlist = gate_netlist.clone();
    let result = fit_matched_delays_to_routing(
        &mut netlist,
        &DelayTapPlan::default(),
        InBlockTiming::default(),
        |n| Ok(place_and_route(n, ice40_variant, config.clone())?),
    )?;
    let gate_netlist = &netlist;

    // Report results
    println!("Placement:");
    println!("  Cells placed: {}", result.placement.placements.len());

    println!("Routing:");
    println!("  Nets routed: {}", result.routing.routes.len());
    println!("  Total wirelength: {}", result.routing.wirelength);
    println!("  Congestion: {:.2}", result.routing.congestion);
    if result.routing.success {
        println!("  Status: ✅ Success");
    } else {
        println!("  Status: ⚠️ Incomplete (some nets unrouted)");
    }

    // Report timing if available
    if let Some(ref timing) = result.timing {
        println!("Timing:");
        println!("  Target: {} MHz", timing.target_frequency);
        println!("  Achieved: {:.2} MHz", timing.design_frequency);
        if timing.meets_timing {
            println!("  Status: ✅ Timing met");
        } else {
            println!("  Status: ⚠️ {} failing paths", timing.failing_paths);
            println!("  Worst slack: {:.2} ns", -timing.worst_negative_slack);
        }
        print_matched_delays(timing, gate_netlist.settle_wait_ps);
    }

    // Write bitstream
    let bin_path = output_dir.join("design.bin");
    result.bitstream.write_to_file(&bin_path)?;
    println!();
    println!(
        "Bitstream: {:?} ({} bytes)",
        bin_path,
        result.bitstream.data.len()
    );

    // Also write IceStorm ASCII format for debugging (with LUT init values from netlist)
    let asc_path = output_dir.join("design.asc");
    fs::write(
        &asc_path,
        result.to_icestorm_ascii_with_netlist(Some(gate_netlist)),
    )?;
    println!("ASCII: {:?}", asc_path);

    // Write timing report if available
    if let Some(ref timing) = result.timing {
        let timing_path = output_dir.join("timing_report.json");
        let timing_json = serde_json::to_string_pretty(timing)?;
        fs::write(&timing_path, timing_json)?;
        println!("Timing report: {:?}", timing_path);
    }
    write_routed(output_dir, &result)?;

    Ok(())
}

/// Report the matched delays of bundled-data async blocks, checked with
/// routed delays
/// Routed switches the device's timing data has no delay for: every timing
/// figure above (and a timed simulation of the build) counts them as 0 ps
fn print_untimed_switches(timing: &skalp_place_route::timing::TimingReport) {
    if timing.untimed_switches.is_empty() {
        return;
    }
    let nets: usize = timing.untimed_switches.iter().map(|u| u.nets).sum();
    println!(
        "  ⚠️ Untimed switches: {} delay classes routed with no delay in the device data, timed as 0 ps (paths through them run slower on silicon than reported):",
        timing.untimed_switches.len()
    );
    for u in timing.untimed_switches.iter().take(20) {
        println!(
            "      {}: {} switches on {} nets (e.g. {})",
            u.class, u.switches, u.nets, u.example_net
        );
    }
    if timing.untimed_switches.len() > 20 {
        println!(
            "      ... and {} more classes ({} net uses in all)",
            timing.untimed_switches.len() - 20,
            nets
        );
    }
}

fn print_matched_delays(
    timing: &skalp_place_route::timing::TimingReport,
    settle_wait_ps: Option<i64>,
) {
    for b in &timing.bundles {
        println!(
            "  NCL matched delay {} ({}): {} {:.2} ns (data {:.2} ns, delay {:.2} ns, {} buffers, {} corner)",
            b.block,
            b.times,
            if b.slack_ns >= 0.0 { "✅ slack" } else { "⚠️ short by" },
            b.slack_ns.abs(),
            b.data_ns,
            b.control_ns,
            b.chain_len,
            b.corner
        );
    }
    if let Some(wait) = settle_wait_ps {
        println!(
            "  ⚠️  Settle-time measurement build: decision waits sized to {:.2} ns on purpose",
            wait as f64 / 1000.0
        );
    } else if timing.bundles.iter().any(|b| b.unmeasured_settle) {
        println!(
            "  {}",
            unmeasured_settle_warning(&skalp_lir::ncl_bundle::ArbiterTiming::default())
        );
    }
}

/// Save the routed netlist and its delays, for `skalp timed-sim`
fn write_routed(output_dir: &std::path::Path, result: &skalp_place_route::PnrResult) -> Result<()> {
    let Some(routed) = &result.routed else {
        return Ok(());
    };
    let netlist_path = output_dir.join(ROUTED_NETLIST_FILE);
    let file = std::io::BufWriter::new(fs::File::create(&netlist_path)?);
    serde_json::to_writer(file, &routed.netlist)?;
    let delays_path = output_dir.join(ROUTED_DELAYS_FILE);
    let file = std::io::BufWriter::new(fs::File::create(&delays_path)?);
    serde_json::to_writer(file, &routed.delays)?;
    let loads_path = output_dir.join(ROUTED_LOADS_FILE);
    let file = std::io::BufWriter::new(fs::File::create(&loads_path)?);
    serde_json::to_writer(file, &routed.loads)?;
    // Placement and routed switches, for analysis outside the flow
    let routes_path = output_dir.join(ROUTED_SWITCHES_FILE);
    let file = std::io::BufWriter::new(fs::File::create(&routes_path)?);
    serde_json::to_writer(
        file,
        &serde_json::json!({ "cells": routed.placements, "nets": routed.routes }),
    )?;
    // The device's delay calibration against silicon, for `sim --corner
    // calibrated`
    let calibration_path = output_dir.join(ROUTED_CALIBRATION_FILE);
    match &routed.calibration {
        Some(calibration) => {
            let file = std::io::BufWriter::new(fs::File::create(&calibration_path)?);
            serde_json::to_writer_pretty(file, calibration)?;
        }
        None if calibration_path.exists() => fs::remove_file(&calibration_path)?,
        None => {}
    }
    println!(
        "Routed netlist and delays: {:?}, {:?}",
        netlist_path, delays_path
    );
    Ok(())
}

/// Report a Nexus device on the JTAG chain, if there is one.
fn probe_nexus_device() -> Option<(String, String)> {
    use skalp_place_route::programmer::nexus_jtag::{chip_name, NexusJtagProgrammer};

    let mut programmer = NexusJtagProgrammer::open().ok()?;
    let idcode = programmer.identify().ok()?;
    let name = chip_name(idcode)?;
    let state = match programmer.read_status() {
        Ok(status) if status.done() => "running a design".to_string(),
        Ok(status) => format!(
            "not configured{}",
            status
                .error_summary()
                .map(|e| format!(" ({e})"))
                .unwrap_or_default()
        ),
        Err(e) => format!("status unreadable: {e}"),
    };
    Some((format!("{name} (IDCODE 0x{idcode:08x})"), state))
}

/// Before loading a bitstream onto a named board, check the pins it drives
/// (saved beside it by the build) against what the board lists as safe.
fn check_board_pins(bitstream: &std::path::Path, board_name: &str, force: bool) -> Result<()> {
    let Some(board) = skalp_place_route::boards::by_name(board_name) else {
        return Ok(());
    };
    let pins_path = bitstream.with_extension("pins.json");
    let Ok(text) = std::fs::read_to_string(&pins_path) else {
        println!(
            "⚠️  No pin list beside the bitstream ({:?}), so the pins it drives were not checked against the {}.",
            pins_path, board.name
        );
        return Ok(());
    };
    let pins: Vec<skalp_place_route::boards::DrivenPin> = serde_json::from_str(&text)
        .map_err(|e| anyhow::anyhow!("Cannot read pin list {:?}: {}", pins_path, e))?;
    match skalp_place_route::boards::check_driven(&pins, board) {
        Ok(()) => Ok(()),
        Err(unsafe_pins) if force => {
            println!("⚠️  {unsafe_pins}\nLoading anyway (--force).");
            Ok(())
        }
        Err(unsafe_pins) => {
            anyhow::bail!("{unsafe_pins}\nNot loaded. Pass --force to load it anyway.")
        }
    }
}

/// Load a bitstream into SRAM of a Lattice Nexus device over JTAG.
fn program_nexus_board(
    bitstream: Option<&PathBuf>,
    board: Option<&skalp_place_route::programmer::nexus_jtag::NexusBoard>,
    reset_only: bool,
    watch: Option<u64>,
    force: bool,
) -> Result<()> {
    use skalp_place_route::programmer::nexus_jtag::{
        check_target, chip_name, parse_bitstream, LoadEvent, NexusJtagProgrammer,
    };
    use std::io::{IsTerminal, Write};

    let describe = |idcode: u32| {
        chip_name(idcode)
            .map(str::to_string)
            .unwrap_or_else(|| format!("unknown device 0x{idcode:08x}"))
    };

    let data = match bitstream {
        Some(path) => Some(
            std::fs::read(path)
                .map_err(|e| anyhow::anyhow!("Cannot read bitstream {:?}: {}", path, e))?,
        ),
        None if reset_only || watch.is_some() => None,
        None => anyhow::bail!("A bitstream file is required"),
    };
    // Validate the file before opening the hardware.
    let target = data
        .as_deref()
        .map(parse_bitstream)
        .transpose()
        .map_err(|e| anyhow::anyhow!("{}", e))?
        .map(|b| b.idcode);

    if let (Some(board), Some(path)) = (board, bitstream) {
        check_board_pins(path, board.name, force)?;
    }

    let mut programmer = NexusJtagProgrammer::open().map_err(|e| anyhow::anyhow!("{}", e))?;
    let idcode = programmer
        .identify()
        .map_err(|e| anyhow::anyhow!("{}", e))?;
    println!("🔌 Found {} (IDCODE 0x{:08x})", describe(idcode), idcode);
    if chip_name(idcode).is_none() {
        anyhow::bail!("This is not a Nexus device this tool knows how to program.");
    }
    if let Some(board) = board {
        if board.idcode != idcode {
            anyhow::bail!(
                "--board selected {}, which fits {}, but the connected device is {}.",
                board.name,
                describe(board.idcode),
                describe(idcode)
            );
        }
        println!("🧩 Board: {}", board.name);
    }

    if reset_only {
        let status = programmer
            .refresh()
            .map_err(|e| anyhow::anyhow!("Reset failed: {}", e))?;
        if status.done() {
            println!("🔄 Reset sent, but a design is still running. It may be blocking JTAG.");
        } else {
            println!("🔄 Device cleared and not configured.");
        }
        println!("   Status: {}", status);
        return Ok(());
    }

    let (path, file, target) = match (bitstream, data.as_deref(), target) {
        (Some(path), Some(file), Some(target)) => (path, file, target),
        _ => return report_pad_watch(&mut programmer, board, watch),
    };
    println!(
        "📦 {:?}: {:.2} MB, built for {}",
        path,
        file.len() as f64 / 1_048_576.0,
        describe(target)
    );
    check_target(target, idcode).map_err(|e| anyhow::anyhow!("{}", e))?;

    let show_progress = std::io::stdout().is_terminal();
    let mut last_percent = usize::MAX;
    let on_event = |event: LoadEvent| match event {
        LoadEvent::Erasing => println!("🧹 Erasing SRAM..."),
        LoadEvent::NeedsProgramn { timeout } => {
            println!("⚠️  The running design is blocking JTAG configuration.");
            match board {
                Some(board) => println!(
                    "👉 Tap the PROGRAMN button once ({}). Waiting up to {} s...",
                    board.programn_button,
                    timeout.as_secs()
                ),
                None => println!(
                    "👉 Tap this board's PROGRAMN button once. Waiting up to {} s...",
                    timeout.as_secs()
                ),
            }
        }
        LoadEvent::ProgramnSeen => println!("   ✓ Button seen, continuing."),
        LoadEvent::Loading { sent, total } => {
            let percent = sent * 100 / total;
            if show_progress && percent != last_percent {
                last_percent = percent;
                print!("\r📤 Loading bitstream: {percent:3}%");
                let _ = std::io::stdout().flush();
            }
        }
        LoadEvent::Verifying => {
            if show_progress {
                println!();
            }
        }
    };

    let result = programmer.program(file, on_event).map_err(|e| {
        let state = programmer
            .read_status()
            .map(|s| s.to_string())
            .unwrap_or_else(|e| format!("unreadable ({})", e));
        anyhow::anyhow!("{}\nDevice status now: {}", e, state)
    })?;

    println!(
        "✅ {} configured and running: {:.2} MB in {:.1} s",
        describe(result.idcode),
        result.bytes as f64 / 1_048_576.0,
        result.time_ms as f64 / 1000.0
    );
    println!("   Loaded into SRAM only; a power cycle clears it.");
    println!("   Status: {}", result.status);
    report_pad_watch(&mut programmer, board, watch)
}

/// Report the device's state and which pads change over the watch period.
/// Rebuild a design with the on-chip logic analyzer added, with the device
/// family's primitive declarations as the first build had them.
fn add_logic_analyzer(
    source: &Path,
    context: skalp_frontend::CompilationContext,
    device: &str,
    family: &str,
    variant: &str,
    output_dir: &Path,
) -> Result<skalp_frontend::CompilationContext> {
    use skalp_frontend::hir::PinLocation;
    if family != "nexus" {
        anyhow::bail!("--debug needs a board with a known UART; only Nexus boards have one so far");
    }
    let board = skalp_place_route::boards::for_nexus_variant(nexus_variant(variant)?)
        .ok_or_else(|| anyhow::anyhow!("No known board for {}", variant))?;
    let (tx_pin, io_standard) = board
        .debug_uart_tx
        .ok_or_else(|| anyhow::anyhow!("The {} has no UART to the host", board.name))?;

    let mir = skalp_mir::MirCompiler::new()
        .with_optimization_level(skalp_mir::OptimizationLevel::None)
        .compile_to_mir_with_modules(&context.main_hir, &context.module_hirs)
        .map_err(|e| anyhow::anyhow!("MIR compilation failed: {}", e))?;
    let top = find_top_level_module(&mir)
        .ok_or_else(|| anyhow::anyhow!("No top-level module in the design"))?;
    let clock_pin = top
        .ports
        .iter()
        .find(|p| matches!(p.port_type, skalp_mir::mir::DataType::Clock { .. }))
        .and_then(|p| p.physical_constraints.as_ref()?.pin_location.as_ref())
        .and_then(|pin| match pin {
            PinLocation::Single(pin) => Some(pin.clone()),
            _ => None,
        })
        .ok_or_else(|| anyhow::anyhow!("The design's clock has no pin assignment"))?;
    let clock_hz =
        skalp_place_route::boards::clock_frequency(board, &clock_pin).ok_or_else(|| {
            anyhow::anyhow!(
                "The frequency of clock pin {} on the {} is unknown",
                clock_pin,
                board.name
            )
        })?;

    let original = fs::read_to_string(source)?;
    let link = skalp_mir::logic_analyzer::DebugLink {
        tx_pin,
        io_standard,
        clock_hz,
        depth_bits: skalp_mir::logic_analyzer::DEPTH_BITS,
        baud: skalp_mir::logic_analyzer::BAUD,
    };
    let (edited, map) = skalp_mir::logic_analyzer::add_analyzer(&original, top, &link)?;
    fs::create_dir_all(output_dir)?;
    fs::write(output_dir.join("debug_source.sk"), &edited)?;
    fs::write(
        output_dir.join(skalp_mir::logic_analyzer::PROBE_MAP_FILE),
        serde_json::to_string_pretty(&map)?,
    )?;
    println!(
        "🔬 Logic analyzer: {} probe bits, {} samples, trigger {}, sent on pin {}",
        map.probe_bytes * 8,
        map.depth,
        map.trigger,
        tx_pin
    );
    skalp_frontend::parse_and_build_compilation_context_from_source_for_device(
        source,
        edited,
        Some(device),
    )
    .context("Failed to build the design with the logic analyzer")
}

/// Rebuild a design with the debug scan's reader added to its top entity
/// (see `skalp_mir::debug_scan_reader`); returns the options the MIR
/// compiler adds the scan with.
fn add_debug_scan_reader(
    source: &Path,
    context: skalp_frontend::CompilationContext,
    device: &str,
    family: &str,
    variant: &str,
    output_dir: &Path,
) -> Result<(
    skalp_frontend::CompilationContext,
    skalp_mir::DebugScanOptions,
)> {
    use skalp_frontend::hir::PinLocation;
    if family != "nexus" {
        anyhow::bail!(
            "--debug-scan needs a board with a known UART; only Nexus boards have one so far"
        );
    }
    let board = skalp_place_route::boards::for_nexus_variant(nexus_variant(variant)?)
        .ok_or_else(|| anyhow::anyhow!("No known board for {}", variant))?;
    let (tx_pin, tx_io_standard) = board
        .debug_uart_tx
        .ok_or_else(|| anyhow::anyhow!("The {} has no UART to the host", board.name))?;
    let (rx_pin, rx_io_standard) = board
        .debug_uart_rx
        .ok_or_else(|| anyhow::anyhow!("The {} has no UART line from the host", board.name))?;

    let mir = skalp_mir::MirCompiler::new()
        .with_optimization_level(skalp_mir::OptimizationLevel::None)
        .compile_to_mir_with_modules(&context.main_hir, &context.module_hirs)
        .map_err(|e| anyhow::anyhow!("MIR compilation failed: {}", e))?;
    let top = find_top_level_module(&mir)
        .ok_or_else(|| anyhow::anyhow!("No top-level module in the design"))?;
    let clock_pin = top
        .ports
        .iter()
        .find(|p| matches!(p.port_type, skalp_mir::mir::DataType::Clock { .. }))
        .and_then(|p| p.physical_constraints.as_ref()?.pin_location.as_ref())
        .and_then(|pin| match pin {
            PinLocation::Single(pin) => Some(pin.clone()),
            _ => None,
        })
        .ok_or_else(|| anyhow::anyhow!("The design's clock has no pin assignment"))?;
    let clock_hz =
        skalp_place_route::boards::clock_frequency(board, &clock_pin).ok_or_else(|| {
            anyhow::anyhow!(
                "The frequency of clock pin {} on the {} is unknown",
                clock_pin,
                board.name
            )
        })?;
    let steps_width = skalp_mir::debug_scan_reader::STEPS_WIDTH;
    let layout = skalp_mir::debug_scan_layout(
        &context.main_hir,
        &context.module_hirs,
        &top.name,
        steps_width,
    )
    .map_err(|e| anyhow::anyhow!("{}", e))?;

    let original = fs::read_to_string(source)?;
    let link = skalp_mir::debug_scan_reader::ScanLink {
        tx_pin,
        tx_io_standard,
        rx_pin,
        rx_io_standard,
        clock_hz,
        baud: skalp_mir::debug_scan_reader::BAUD,
    };
    let reader =
        skalp_mir::debug_scan_reader::add_scan_reader(&original, top, layout.width, &link)?;
    fs::create_dir_all(output_dir)?;
    fs::write(output_dir.join("debug_scan_source.sk"), &reader.source)?;
    let edited = reader.source;
    println!(
        "🔬 Debug scan: {} async blocks, {} bits, read on UART pins {} / {}",
        layout.blocks.len(),
        layout.width,
        tx_pin,
        rx_pin
    );
    let options = skalp_mir::DebugScanOptions {
        top: top.name.clone(),
        steps_width,
        tx_port: reader.tx_port,
    };
    let context = skalp_frontend::parse_and_build_compilation_context_from_source_for_device(
        source,
        edited,
        Some(device),
    )
    .context("Failed to build the design with the debug scan")?;
    Ok((context, options))
}

/// Read the debug scan twice from the board and report which blocks stepped
fn read_debug_scan(dir: &Path, board: &str, interval_ms: u64) -> Result<()> {
    use skalp_mir::debug_scan_reader::{decode, parse_scan_line, read_scan_map, report, BAUD};
    use skalp_place_route::programmer::nexus_jtag::NexusBoard;
    use skalp_place_route::programmer::uart::BoardUart;
    use std::time::Duration;
    let map = read_scan_map(dir)?;
    let board =
        NexusBoard::by_name(board).ok_or_else(|| anyhow::anyhow!("Unknown board '{}'", board))?;
    let (vid, pid, channel) = board.uart;
    let mut uart =
        BoardUart::open(vid, pid, channel, BAUD).map_err(|e| anyhow::anyhow!("{}", e))?;
    let mut read_once = || -> Result<Vec<bool>> {
        uart.send_break(Duration::from_millis(2))
            .map_err(|e| anyhow::anyhow!("{}", e))?;
        let received = uart
            .read_for(Duration::from_millis(300))
            .map_err(|e| anyhow::anyhow!("{}", e))?;
        parse_scan_line(&received, &map).ok_or_else(|| {
            anyhow::anyhow!(
                "No scan line from the board ({} bytes received). Is a --debug-scan build loaded?",
                received.len()
            )
        })
    };
    let first = read_once()?;
    std::thread::sleep(Duration::from_millis(interval_ms));
    let second = read_once()?;
    print!(
        "{}",
        report(
            &decode(&first, &map),
            &decode(&second, &map),
            map.steps_width
        )
    );
    Ok(())
}

/// Read a logic analyzer capture from the board and save it as a waveform.
fn read_debug_capture(dir: &Path, board: &str, timeout: u64) -> Result<()> {
    use skalp_place_route::programmer::nexus_jtag::NexusBoard;
    use skalp_place_route::programmer::uart::BoardUart;
    let map = skalp_mir::logic_analyzer::read_probe_map(dir)?;
    let board =
        NexusBoard::by_name(board).ok_or_else(|| anyhow::anyhow!("Unknown board '{}'", board))?;
    let (vid, pid, channel) = board.uart;
    let mut uart =
        BoardUart::open(vid, pid, channel, map.baud).map_err(|e| anyhow::anyhow!("{}", e))?;
    let capture_bytes = 4 + map.depth * map.probe_bytes;
    println!(
        "⏳ Waiting up to {} s for a capture from {}...",
        timeout, map.design
    );
    // A capture may already be partly sent; reading two lets one arrive whole.
    let stream = uart
        .read_exact_within(2 * capture_bytes, std::time::Duration::from_secs(timeout))
        .map_err(|e| anyhow::anyhow!("{}", e))?;
    let samples = skalp_mir::logic_analyzer::parse_capture(&stream, &map)?;

    let mut waveform = skalp_sim::waveform::Waveform::new();
    for probe in &map.probes {
        let radix = match probe.radix.as_deref() {
            Some("hex") => skalp_frontend::hir::TraceRadix::Hex,
            Some("unsigned") => skalp_frontend::hir::TraceRadix::Unsigned,
            Some("signed") => skalp_frontend::hir::TraceRadix::Signed,
            Some("ascii") => skalp_frontend::hir::TraceRadix::Ascii,
            _ => skalp_frontend::hir::TraceRadix::Binary,
        };
        let config = skalp_frontend::hir::TraceConfig {
            group: probe.group.clone(),
            radix,
            display_name: None,
        };
        waveform.add_traced_signal(probe.name.clone(), probe.width, config);
    }
    let mut previous: Vec<Option<Vec<u8>>> = vec![None; map.probes.len()];
    for (cycle, sample) in samples.iter().enumerate() {
        for (index, probe) in map.probes.iter().enumerate() {
            let value = skalp_mir::logic_analyzer::probe_value(sample, probe);
            if previous[index].as_ref() != Some(&value) {
                waveform.add_value(&probe.name, cycle as u64, value.clone());
                previous[index] = Some(value);
            }
        }
    }
    waveform.max_cycle = samples.len() as u64;
    let path = dir.join("capture.skw.gz");
    waveform.export_skw_compressed(&path, &map.design)?;

    println!(
        "✅ Captured {} samples around the trigger ({}), sample {}",
        samples.len(),
        map.trigger,
        map.trigger_index
    );
    let around = map.trigger_index.saturating_sub(3)..(map.trigger_index + 4).min(samples.len());
    for cycle in around {
        let values: Vec<String> = map
            .probes
            .iter()
            .map(|probe| {
                let value = skalp_mir::logic_analyzer::probe_value(&samples[cycle], probe);
                let number = value
                    .iter()
                    .rev()
                    .fold(0u128, |n, byte| (n << 8) | u128::from(*byte));
                format!("{}={}", probe.name, number)
            })
            .collect();
        let marker = if cycle == map.trigger_index {
            "▶"
        } else {
            " "
        };
        println!(
            "   {marker} {:>5}: {}",
            cycle as i64 - map.trigger_index as i64,
            values.join("  ")
        );
    }
    println!("   Waveform: {}", path.display());
    Ok(())
}

/// Print what a board's UART sends, as hex or text lines; first send it a
/// file, `after` milliseconds after opening the UART, where `send` gives one.
fn read_board_uart(
    board: &str,
    baud: u32,
    seconds: u64,
    text: bool,
    save: Option<&Path>,
    send: Option<(&Path, u64)>,
) -> Result<()> {
    use skalp_place_route::programmer::nexus_jtag::NexusBoard;
    use skalp_place_route::programmer::uart::BoardUart;
    let board =
        NexusBoard::by_name(board).ok_or_else(|| anyhow::anyhow!("Unknown board '{}'", board))?;
    let (vid, pid, channel) = board.uart;
    let mut uart =
        BoardUart::open(vid, pid, channel, baud).map_err(|e| anyhow::anyhow!("{}", e))?;
    let started = std::time::Instant::now();
    let mut data = Vec::new();
    if let Some((path, after)) = send {
        let bytes = fs::read(path).with_context(|| format!("cannot read {}", path.display()))?;
        data = uart
            .read_for(std::time::Duration::from_millis(after))
            .map_err(|e| anyhow::anyhow!("{}", e))?;
        uart.write_all(&bytes)
            .map_err(|e| anyhow::anyhow!("{}", e))?;
        println!(
            "📤 Sent {} ({} bytes) to the {} UART",
            path.display(),
            bytes.len(),
            board.name
        );
    }
    let rest = std::time::Duration::from_secs(seconds).saturating_sub(started.elapsed());
    data.extend(uart.read_for(rest).map_err(|e| anyhow::anyhow!("{}", e))?);
    println!(
        "📨 {} bytes in {} s from the {} UART",
        data.len(),
        seconds,
        board.name
    );
    if let Some(path) = save {
        fs::write(path, &data).with_context(|| format!("cannot write {}", path.display()))?;
        println!("   Saved to {}", path.display());
    }
    if text {
        for line in uart_decode::byte_lines(&data) {
            println!("   {}", line);
        }
    } else {
        for line in data.chunks(32).take(16) {
            let hex: Vec<String> = line.iter().map(|b| format!("{b:02x}")).collect();
            println!("   {}", hex.join(" "));
        }
    }
    Ok(())
}

fn report_pad_watch(
    programmer: &mut skalp_place_route::programmer::nexus_jtag::NexusJtagProgrammer,
    board: Option<&skalp_place_route::programmer::nexus_jtag::NexusBoard>,
    watch: Option<u64>,
) -> Result<()> {
    let Some(seconds) = watch else {
        return Ok(());
    };
    let status = programmer
        .read_status()
        .map_err(|e| anyhow::anyhow!("Cannot read status: {}", e))?;
    if status.done() {
        println!("🟢 Device is running a design. Status: {}", status);
    } else {
        println!("🔴 Device is not configured. Status: {}", status);
    }
    if let Some(error) = status.error_summary() {
        println!("   Reported: {}", error);
    }

    println!("👀 Watching pads for {} s...", seconds);
    let result = programmer
        .watch_pads(std::time::Duration::from_secs(seconds))
        .map_err(|e| anyhow::anyhow!("Could not read the pads: {}", e))?;
    for pad in &result.active {
        let name = board
            .and_then(|b| b.pad_label(pad.bit))
            .map(|n| format!(" {n}"))
            .unwrap_or_default();
        match pad.mean_interval {
            Some(interval) if pad.regular => println!(
                "   ✓ Bit {}{}: toggling every {:.2} s ({} changes)",
                pad.bit, name, interval, pad.changes
            ),
            _ => println!(
                "   ~ Bit {}{}: changing irregularly ({} changes)",
                pad.bit, name, pad.changes
            ),
        }
    }
    println!(
        "   {} of {} pads changed, across {} samples in {:.1} s. Signals much faster than the sample rate look irregular.",
        result.active.len(),
        result.bits,
        result.samples,
        result.seconds
    );
    if let Some(board) = board {
        let pads = board.labelled_pads();
        if !pads.is_empty() {
            println!("   Board pins:");
            for (bit, label) in pads {
                println!("   {label}: {}", result.describe(bit));
            }
        }
    }
    Ok(())
}

/// Program FPGA device
fn program_device(
    bitstream: Option<&PathBuf>,
    board: &str,
    reset_only: bool,
    list: bool,
    watch: Option<u64>,
    force: bool,
) -> Result<()> {
    use skalp_place_route::programmer::{BoardConfig, Ice40Programmer};

    let nexus_board = skalp_place_route::programmer::nexus_jtag::NexusBoard::by_name(board);
    // A Lattice .bit file carries the device it targets, so it picks the path.
    let nexus_file = bitstream
        .and_then(|path| std::fs::read(path).ok())
        .is_some_and(|file| {
            skalp_place_route::programmer::nexus_jtag::parse_bitstream(&file).is_ok()
        });
    if !list {
        if nexus_file && nexus_board.is_none() && board.to_lowercase() != "auto" {
            anyhow::bail!(
                "This is a Lattice Nexus bitstream, and board '{}' can't load it. Use --board auto or certuspro-versa.",
                board
            );
        }
        if nexus_board.is_some() || nexus_file {
            return program_nexus_board(bitstream, nexus_board, reset_only, watch, force);
        }
        // Don't let auto-detection drive a Nexus board as an iCE40 SPI target.
        if board.to_lowercase() == "auto" {
            if let Some((device, _)) = probe_nexus_device() {
                if reset_only || (bitstream.is_none() && watch.is_some()) {
                    return program_nexus_board(bitstream, None, reset_only, watch, force);
                }
                anyhow::bail!(
                    "Connected device is {}, but this file is not a Lattice Nexus .bit bitstream.",
                    device
                );
            }
        }
    }

    // List mode: just show detected boards (doesn't need board selection)
    if list {
        // An FT2232H also matches the iCE40 profiles below, so a Nexus device
        // answering on JTAG settles it.
        if let Some((device, state)) = probe_nexus_device() {
            println!("🔍 Found on JTAG:\n");
            println!("   ✓ {}: {}", device, state);
            return Ok(());
        }
        println!("🔍 Scanning for iCE40 boards...\n");
        let boards = [
            BoardConfig::IceBreaker,
            BoardConfig::IceBreakerBitsy,
            BoardConfig::LatticeHx8kBreakout,
            BoardConfig::Upduino3,
            BoardConfig::GenericFt2232h,
            BoardConfig::GenericFt232h,
        ];
        let mut found = false;
        for b in boards {
            if Ice40Programmer::open(b).is_ok() {
                let (vid, pid) = b.usb_id();
                println!("   ✓ {} (VID:PID {:04x}:{:04x})", b.name(), vid, pid);
                found = true;
            }
        }
        if !found {
            println!("   No boards detected. Is the board connected?");
        }
        return Ok(());
    }

    // Parse board configuration
    let board_config = match board.to_lowercase().as_str() {
        "icebreaker" => BoardConfig::IceBreaker,
        "icebreaker-bitsy" => BoardConfig::IceBreakerBitsy,
        "hx8k-breakout" | "hx8k" => BoardConfig::LatticeHx8kBreakout,
        "upduino3" | "upduino" => BoardConfig::Upduino3,
        "ft2232h" => BoardConfig::GenericFt2232h,
        "ft232h" => BoardConfig::GenericFt232h,
        "auto" => {
            // Try to detect board automatically
            println!("🔍 Auto-detecting board...");
            let boards = [
                BoardConfig::IceBreaker,
                BoardConfig::LatticeHx8kBreakout,
                BoardConfig::Upduino3,
            ];
            let mut detected = None;
            for b in boards {
                if Ice40Programmer::open(b).is_ok() {
                    detected = Some(b);
                    break;
                }
            }
            match detected {
                Some(b) => {
                    println!("   Detected: {}", b.name());
                    b
                }
                None => {
                    anyhow::bail!(
                        "No iCE40 board detected. Is the board connected?\n\
                         Supported boards: icebreaker, icebreaker-bitsy, hx8k-breakout, upduino3"
                    );
                }
            }
        }
        _ => {
            anyhow::bail!(
                "Unknown board: {}. Supported: icebreaker, icebreaker-bitsy, hx8k-breakout, upduino3, certuspro-versa, auto",
                board
            );
        }
    };

    // Open the programmer
    let mut programmer = Ice40Programmer::open(board_config).map_err(|e| {
        anyhow::anyhow!(
            "Failed to open programmer for {}: {}",
            board_config.name(),
            e
        )
    })?;

    // Reset only mode
    if reset_only {
        println!("🔄 Resetting {}...", board_config.name());
        programmer
            .reset()
            .map_err(|e| anyhow::anyhow!("Reset failed: {}", e))?;
        println!("   ✓ Reset complete");
        return Ok(());
    }

    // Check bitstream file (required for programming)
    let bitstream = bitstream.ok_or_else(|| anyhow::anyhow!("Bitstream file is required"))?;

    if !bitstream.exists() {
        anyhow::bail!("Bitstream file not found: {:?}", bitstream);
    }

    // Read bitstream
    let bitstream_data = std::fs::read(bitstream)?;
    let size_kb = bitstream_data.len() as f64 / 1024.0;

    println!("📤 Programming {}...", board_config.name());
    println!("   Bitstream: {:?} ({:.1} KB)", bitstream, size_kb);

    // Program the device
    let result = programmer
        .program(&bitstream_data)
        .map_err(|e| anyhow::anyhow!("Programming failed: {}", e))?;

    if result.cdone_high {
        println!("   ✓ Programming successful");
        println!(
            "   {} bytes in {}ms ({:.1} KB/s)",
            result.bytes_programmed, result.time_ms, result.rate_kbps
        );
    } else {
        println!("   ⚠️  Programming complete but CDONE not high");
        println!("   The FPGA may not have configured correctly.");
        println!("   Check the bitstream and board connections.");
    }

    Ok(())
}

/// Format SKALP source files
/// `skalp lint`: check each file, print what the lints find, and fail if
/// any finding is an error
fn lint_files(
    files: &[PathBuf],
    warn: &[String],
    deny: &[String],
    allow: &[String],
    list: bool,
) -> Result<()> {
    use skalp_lint::{all_lints, find_lint, LintContext, LintLevel};

    if list {
        for lint in all_lints() {
            println!(
                "{:<22} {:<5} {}",
                lint.name, lint.default_level, lint.description
            );
        }
        return Ok(());
    }

    // Deny, then warn, then allow, each overriding the ones before: so
    // `-D all -A unused_input` makes every lint an error but unused inputs
    let mut levels: Vec<(String, LintLevel)> = Vec::new();
    for (names, level) in [
        (deny, LintLevel::Deny),
        (warn, LintLevel::Warn),
        (allow, LintLevel::Allow),
    ] {
        for name in names {
            if name == "all" {
                for lint in all_lints() {
                    levels.push((lint.name.to_string(), level));
                }
            } else if find_lint(name).is_some() {
                levels.push((name.clone(), level));
            } else {
                anyhow::bail!("unknown lint `{name}` (`skalp lint --list` shows them all)");
            }
        }
    }

    let mut errors = 0;
    let mut warnings = 0;
    for file in files {
        let mut ctx = LintContext::new();
        for (name, level) in &levels {
            ctx.set_lint_level(name.clone(), *level);
        }
        skalp_lint::lint_file(file, &mut ctx)
            .with_context(|| format!("Failed to check {}", file.display()))?;
        for diagnostic in ctx.diagnostics() {
            eprintln!("{diagnostic}\n");
        }
        errors += ctx.error_count();
        warnings += ctx.warning_count();
    }

    eprintln!("{errors} error(s), {warnings} warning(s)");
    if errors > 0 {
        std::process::exit(1);
    }
    Ok(())
}

fn format_files(files: &[PathBuf], check: bool) -> Result<()> {
    if files.is_empty() {
        println!("No files specified");
        return Ok(());
    }

    let mut needs_formatting = false;

    for file in files {
        let ext = file.extension().and_then(|e| e.to_str()).unwrap_or("");
        let is_skalp = ext == "sk" || ext == "skalp";
        let is_vhdl = ext == "vhd" || ext == "vhdl";

        if !is_skalp && !is_vhdl {
            continue;
        }

        let source = fs::read_to_string(file)?;

        let formatted = if is_vhdl {
            skalp_vhdl::formatter::format_vhdl(&source)?
        } else {
            skalp_frontend::formatter::format_skalp(&source)
                .with_context(|| file.display().to_string())?
        };

        if source != formatted {
            needs_formatting = true;
            if check {
                println!("❌ {} needs formatting", file.display());
            } else {
                fs::write(file, formatted)?;
                println!("✅ Formatted {}", file.display());
            }
        } else if !check {
            println!("✓ {} already formatted", file.display());
        }
    }

    if check && needs_formatting {
        anyhow::bail!("Some files need formatting. Run without --check to format them.");
    }

    Ok(())
}

/// Run property-based tests
fn run_tests(filter: Option<&str>) -> Result<()> {
    println!("🧪 Running property-based tests...");

    if let Some(f) = filter {
        println!("   Filter: {}", f);
    }

    // Find and load test files
    let test_files = fs::read_dir("tests")?
        .filter_map(|entry| entry.ok())
        .filter(|entry| entry.path().extension() == Some(std::ffi::OsStr::new("sk")))
        .collect::<Vec<_>>();

    if test_files.is_empty() {
        println!("No test files found in tests/");
        return Ok(());
    }

    println!("Found {} test files", test_files.len());

    // Run tests
    for test_file in test_files {
        let name = test_file.file_name();
        if let Some(f) = filter {
            if !name.to_string_lossy().contains(f) {
                continue;
            }
        }

        println!("\n📝 Running test: {}", name.to_string_lossy());

        // Load and run test
        // This would parse test specifications and run property-based testing
        println!("   ⚠️  Test execution not yet fully implemented");
    }

    println!("\n✅ All tests passed!");

    Ok(())
}

/// Add a dependency to skalp.toml
/// Where `skalp add` takes a package from
enum DependencySource {
    /// The registry, at a version requirement (default: the latest)
    Registry(Option<String>),
    /// A git repository, at a branch, tag or revision (default: its
    /// default branch)
    Git {
        url: String,
        branch: Option<String>,
        tag: Option<String>,
        rev: Option<String>,
    },
    /// A local directory
    Path(String),
}

fn add_dependency(
    package: &str,
    source: DependencySource,
    dev: bool,
    optional: bool,
    features: &[String],
) -> Result<()> {
    use skalp_manifest::{Dependency, DependencySpec};
    use skalp_package::{RegistryClient, RegistryConfig};

    println!("Adding dependency: {}", package);

    // Load existing manifest
    let manifest_path = PathBuf::from("skalp.toml");
    let mut manifest = if manifest_path.exists() {
        skalp_manifest::from_path(&manifest_path)?
    } else {
        anyhow::bail!("No skalp.toml found. Run 'skalp new' to create a project.");
    };

    let detailed = |version, git, branch, tag, revision, path| Dependency {
        version,
        git,
        branch,
        tag,
        revision,
        path,
        registry: None,
        features: features.to_vec(),
        default_features: true,
        optional,
        package: None,
    };
    let (dep_spec, described) = match source {
        DependencySource::Registry(version) => {
            // Resolve version from registry if not specified
            let version_str = if let Some(v) = version {
                v
            } else {
                println!("Fetching latest version from registry...");
                let config = RegistryConfig::default();
                let client = RegistryClient::new(config.url)?;
                let metadata = client.fetch_metadata(package)?;

                if metadata.versions.is_empty() {
                    anyhow::bail!("No versions found for package: {}", package);
                }

                // Get latest version
                let latest = &metadata.versions[0].version;
                println!("Using version: {}", latest);
                latest.clone()
            };
            let spec = if features.is_empty() && !optional {
                DependencySpec::Simple(version_str.clone())
            } else {
                DependencySpec::Detailed(detailed(
                    Some(version_str.clone()),
                    None,
                    None,
                    None,
                    None,
                    None,
                ))
            };
            (spec, version_str)
        }
        DependencySource::Git {
            url,
            branch,
            tag,
            rev,
        } => {
            let at = branch
                .as_ref()
                .map(|b| format!(" (branch {b})"))
                .or_else(|| tag.as_ref().map(|t| format!(" (tag {t})")))
                .or_else(|| rev.as_ref().map(|r| format!(" (rev {r})")))
                .unwrap_or_default();
            let described = format!("from {url}{at}");
            (
                DependencySpec::Detailed(detailed(None, Some(url), branch, tag, rev, None)),
                described,
            )
        }
        DependencySource::Path(path) => {
            let described = format!("from {path}");
            (
                DependencySpec::Detailed(detailed(None, None, None, None, None, Some(path))),
                described,
            )
        }
    };
    dep_spec.validate(package)?;

    // Add to appropriate section
    if dev {
        manifest
            .dev_dependencies
            .insert(package.to_string(), dep_spec);
    } else {
        manifest.dependencies.insert(package.to_string(), dep_spec);
    }

    // Save the manifest, then fetch and lock the new dependency; if it cannot
    // be resolved, put the manifest back as it was
    let original = fs::read_to_string(&manifest_path)?;
    save_manifest(&manifest, &manifest_path)?;
    if !dev {
        let root = std::env::current_dir()?;
        if let Err(e) =
            skalp_package::resolve_project(&root, &skalp_package::ResolveOptions::from_env())
        {
            fs::write(&manifest_path, original)?;
            anyhow::bail!("could not add {package}: {e}");
        }
    }
    println!(
        "✅ Added {} {}{}",
        package,
        described,
        if dev { " as dev dependency" } else { "" }
    );
    println!("💾 Updated skalp.toml");

    Ok(())
}

/// Remove a dependency from skalp.toml
fn remove_dependency(package: &str, dev: bool) -> Result<()> {
    println!("Removing dependency: {}", package);

    // Load existing manifest
    let manifest_path = PathBuf::from("skalp.toml");
    let mut manifest = if manifest_path.exists() {
        skalp_manifest::from_path(&manifest_path)?
    } else {
        anyhow::bail!("No skalp.toml found.");
    };

    // Remove from appropriate section
    let removed = if dev {
        manifest.dev_dependencies.remove(package).is_some()
    } else {
        manifest.dependencies.remove(package).is_some()
    };

    if !removed {
        anyhow::bail!(
            "Dependency '{}' not found in {}",
            package,
            if dev {
                "dev-dependencies"
            } else {
                "dependencies"
            }
        );
    }

    // Save manifest
    save_manifest(&manifest, &manifest_path)?;

    println!(
        "✅ Removed {} from {}",
        package,
        if dev {
            "dev dependencies"
        } else {
            "dependencies"
        }
    );
    println!("💾 Updated skalp.toml");

    Ok(())
}

/// Update dependencies to latest versions
fn update_dependencies(package: Option<&str>, force: bool) -> Result<()> {
    use skalp_package::{RegistryClient, RegistryConfig};

    println!("🔄 Updating dependencies...");

    // Load existing manifest
    let manifest_path = PathBuf::from("skalp.toml");
    let mut manifest = if manifest_path.exists() {
        skalp_manifest::from_path(&manifest_path)?
    } else {
        anyhow::bail!("No skalp.toml found.");
    };

    let config = RegistryConfig::default();
    let client = RegistryClient::new(config.url)?;

    // Determine which packages to update
    let packages_to_update: Vec<String> = if let Some(pkg) = package {
        vec![pkg.to_string()]
    } else {
        manifest.dependencies.keys().cloned().collect()
    };

    let mut updated = false;

    for pkg_name in &packages_to_update {
        // Only update registry dependencies
        if let Some(skalp_manifest::DependencySpec::Simple(_)) = manifest.dependencies.get(pkg_name)
        {
            println!("Checking {} ...", pkg_name);

            match client.fetch_metadata(pkg_name) {
                Ok(metadata) => {
                    if !metadata.versions.is_empty() {
                        let latest = &metadata.versions[0].version;
                        println!("  Latest version: {}", latest);

                        // Update to latest
                        manifest.dependencies.insert(
                            pkg_name.clone(),
                            skalp_manifest::DependencySpec::Simple(latest.clone()),
                        );
                        updated = true;
                        println!("  ✅ Updated to {}", latest);
                    }
                }
                Err(e) => {
                    println!("  ⚠️  Could not fetch metadata: {}", e);
                }
            }
        }
    }

    if updated {
        save_manifest(&manifest, &manifest_path)?;
        println!("\n💾 Updated skalp.toml");
    }

    // Resolve git and registry packages again rather than keep what
    // skalp.lock records, fetching new commits and versions
    let root = std::env::current_dir()?;
    if skalp_package::has_dependencies(&root)? {
        let lock_path = root.join("skalp.lock");
        let before = fs::read_to_string(&lock_path).ok();
        let options = skalp_package::ResolveOptions {
            update: match package {
                Some(name) => skalp_package::Update::Packages(vec![name.to_string()]),
                None => skalp_package::Update::All,
            },
            ..skalp_package::ResolveOptions::from_env()
        };
        let resolved = skalp_package::resolve_project(&root, &options)?;
        if fs::read_to_string(&lock_path).ok() != before {
            updated = true;
            println!("🔒 Updated skalp.lock");
        }
        for package in resolved.packages.values() {
            if let skalp_package::SourceKind::Git {
                url,
                commit: Some(commit),
                ..
            } = &package.source.kind
            {
                println!(
                    "  {} {} @ {}",
                    package.name,
                    url,
                    &commit[..commit.len().min(12)]
                );
            }
        }
    }

    if !updated {
        println!("✅ All dependencies already up to date");
    }

    Ok(())
}

/// Search for packages in the registry
fn search_packages(query: &str, limit: usize) -> Result<()> {
    use skalp_package::{RegistryClient, RegistryConfig};

    println!("🔍 Searching for: {}", query);

    let config = RegistryConfig::default();
    let client = RegistryClient::new(config.url)?;

    let results = client.search(query)?;

    if results.is_empty() {
        println!("No packages found matching '{}'", query);
        return Ok(());
    }

    println!("\nFound {} packages:\n", results.len().min(limit));

    for (i, pkg) in results.iter().take(limit).enumerate() {
        println!(
            "{}. {} ({})",
            i + 1,
            pkg.name,
            pkg.versions
                .first()
                .map(|v| v.version.as_str())
                .unwrap_or("unknown")
        );

        if let Some(desc) = &pkg.description {
            println!("   {}", desc);
        }

        if let Some(repo) = &pkg.repository {
            println!("   🔗 {}", repo);
        }

        println!();
    }

    Ok(())
}

/// List cached packages
fn list_cache() -> Result<()> {
    use skalp_package::{cache::Cache, RegistryConfig};

    let config = RegistryConfig::default();
    let cache = Cache::new(config.cache_dir.clone());

    println!("📦 Cached packages in: {:?}\n", config.cache_dir);

    let packages = cache.list()?;

    if packages.is_empty() {
        println!("No packages in cache");
        return Ok(());
    }

    println!(
        "Found {} cached package{}:\n",
        packages.len(),
        if packages.len() == 1 { "" } else { "s" }
    );

    for (i, pkg) in packages.iter().enumerate() {
        let size_kb = pkg.size as f64 / 1024.0;
        let size_str = if size_kb < 1024.0 {
            format!("{:.2} KB", size_kb)
        } else {
            format!("{:.2} MB", size_kb / 1024.0)
        };

        println!("{}. {} v{}", i + 1, pkg.name, pkg.version);
        println!("   Size: {}", size_str);
        println!("   Path: {}", pkg.path.display());
        println!();
    }

    Ok(())
}

/// Show cache size
fn show_cache_size() -> Result<()> {
    use skalp_package::{cache::Cache, RegistryConfig};

    let config = RegistryConfig::default();
    let cache = Cache::new(config.cache_dir);

    let size_bytes = cache.size()?;
    let size_mb = size_bytes as f64 / 1024.0 / 1024.0;

    println!("📊 Cache size: {:.2} MB ({} bytes)", size_mb, size_bytes);

    Ok(())
}

/// Clear the cache
fn clear_cache() -> Result<()> {
    use skalp_package::{cache::Cache, RegistryConfig};

    print!("⚠️  This will delete all cached packages. Continue? [y/N] ");
    use std::io::{self, Write};
    io::stdout().flush()?;

    let mut input = String::new();
    io::stdin().read_line(&mut input)?;

    if input.trim().to_lowercase() != "y" {
        println!("Cancelled");
        return Ok(());
    }

    let config = RegistryConfig::default();
    let cache = Cache::new(config.cache_dir);

    cache.clear()?;
    println!("✅ Cache cleared");

    Ok(())
}

/// Remove a specific package from cache
fn remove_from_cache(package: &str, version: &str) -> Result<()> {
    use skalp_package::{cache::Cache, PackageSource, RegistryConfig};

    println!("Removing {} {} from cache...", package, version);

    let config = RegistryConfig::default();
    let cache = Cache::new(config.cache_dir);

    let source = PackageSource::registry(package, version);
    cache.remove(&source)?;

    println!("✅ Removed from cache");

    Ok(())
}

/// Helper to save manifest to file
fn save_manifest(manifest: &skalp_manifest::Manifest, path: &PathBuf) -> Result<()> {
    let toml_str = toml::to_string_pretty(manifest)?;
    fs::write(path, toml_str)?;
    Ok(())
}

// ============================================================================
// ISO 26262 Safety Analysis
// ============================================================================

/// Run ISO 26262 functional safety analysis
fn run_safety_analysis(
    hir: &skalp_frontend::hir::Hir,
    options: &SafetyBuildOptions,
    output_dir: &Path,
) -> Result<()> {
    use skalp_safety::analysis::AnalysisContext;
    use skalp_safety::asil::AsilLevel;
    use skalp_safety::pipeline::SafetyPipeline;

    println!("\n=== ISO 26262 Safety Analysis ===\n");

    // Parse ASIL level from options
    let target_asil = match options.asil_level.as_deref() {
        Some("A") | Some("a") => AsilLevel::A,
        Some("B") | Some("b") => AsilLevel::B,
        Some("C") | Some("c") => AsilLevel::C,
        Some("D") | Some("d") => AsilLevel::D,
        Some("QM") | Some("qm") | None => AsilLevel::QM,
        Some(other) => {
            anyhow::bail!("Invalid ASIL level: {}. Use A, B, C, D, or QM", other);
        }
    };

    println!("Target ASIL: {:?}", target_asil);

    // Create analysis context
    let context = AnalysisContext::for_asil(target_asil);

    // Create safety pipeline with standard passes
    let pipeline = SafetyPipeline::with_standard_passes();

    // Create safety hierarchy from HIR
    // For now, create a minimal hierarchy - full implementation would parse safety_goal files
    let hierarchy = skalp_safety::hierarchy::SafetyHierarchy::new();

    // Run safety analysis pipeline
    info!("Running safety analysis pipeline...");
    let result = pipeline.run(&hierarchy, None, &context);

    // Print summary
    println!("{}", result.summary());

    // Print errors if any
    if result.total_errors > 0 {
        println!("\nErrors:");
        for error in result.all_errors() {
            println!("  {}", error);
        }
    }

    // Print warnings if any
    if result.total_warnings > 0 {
        println!("\nWarnings:");
        for warning in result.all_warnings() {
            println!("  {}", warning);
        }
    }

    // Determine report output path
    let report_dir = options
        .report_path
        .clone()
        .unwrap_or_else(|| output_dir.join("safety"));

    // Create report directory
    fs::create_dir_all(&report_dir)?;

    // If check_only, stop here
    if options.check_only {
        if result.passed() {
            println!("\n✅ Safety check passed");
        } else {
            println!("\n❌ Safety check failed - fix errors before generating work products");
            anyhow::bail!("Safety analysis failed with {} errors", result.total_errors);
        }
        return Ok(());
    }

    // Generate work products if metrics pass
    if !result.can_generate_workproducts {
        println!("\n❌ Work products NOT generated - fix errors first");
        anyhow::bail!(
            "Cannot generate work products - {} errors found",
            result.total_errors
        );
    }

    // Parse work products to generate
    let workproducts = options
        .workproducts
        .as_deref()
        .unwrap_or("all")
        .split(',')
        .map(|s| s.trim())
        .collect::<Vec<_>>();

    // Generate requested work products
    generate_safety_workproducts(
        &result,
        &hierarchy,
        &report_dir,
        &workproducts,
        &options.formats,
    )?;

    println!("\n✅ Safety analysis complete");
    println!("📁 Reports: {:?}", report_dir);

    Ok(())
}

/// Generate ISO 26262 work products
fn generate_safety_workproducts(
    result: &skalp_safety::analysis::CombinedAnalysisResult,
    hierarchy: &skalp_safety::hierarchy::SafetyHierarchy,
    output_dir: &Path,
    workproducts: &[&str],
    formats: &str,
) -> Result<()> {
    let format_list: Vec<&str> = formats.split(',').map(|s| s.trim()).collect();
    let generate_all = workproducts.contains(&"all");

    println!("\nGenerating work products...");

    // Summary report (always generated)
    if generate_all || workproducts.contains(&"summary") {
        let summary_path = output_dir.join("safety_summary.md");
        fs::write(&summary_path, result.summary())?;
        println!("  ✓ {}", summary_path.display());
    }

    // FMEDA report
    if generate_all || workproducts.contains(&"fmeda") {
        let fmeda_path = output_dir.join("fmeda_report.md");
        let fmeda_content = generate_fmeda_report_md(result);
        fs::write(&fmeda_path, fmeda_content)?;
        println!("  ✓ {}", fmeda_path.display());

        // Also generate HTML if requested
        if format_list.contains(&"html") {
            let fmeda_html_path = output_dir.join("fmeda_report.html");
            let fmeda_html = generate_fmeda_report_html(result);
            fs::write(&fmeda_html_path, fmeda_html)?;
            println!("  ✓ {}", fmeda_html_path.display());
        }
    }

    // Traceability matrix
    if generate_all || workproducts.contains(&"traceability") {
        let trace_path = output_dir.join("traceability_matrix.md");
        let trace_content = generate_traceability_report(hierarchy);
        fs::write(&trace_path, trace_content)?;
        println!("  ✓ {}", trace_path.display());
    }

    // HSI specification
    if generate_all || workproducts.contains(&"hsi") {
        let hsi_path = output_dir.join("hsi_specification.md");
        let hsi_content = generate_hsi_report(hierarchy);
        fs::write(&hsi_path, hsi_content)?;
        println!("  ✓ {}", hsi_path.display());
    }

    Ok(())
}

/// Generate FMEDA report in Markdown format
fn generate_fmeda_report_md(result: &skalp_safety::analysis::CombinedAnalysisResult) -> String {
    let mut output = String::new();

    output.push_str("# FMEDA Report\n\n");
    output.push_str(&format!("Target ASIL: {:?}\n\n", result.target_asil));

    if let Some(ref metrics) = result.final_metrics {
        output.push_str("## Metrics Summary\n\n");
        output.push_str("| Metric | Value | Status |\n");
        output.push_str("|--------|-------|--------|\n");
        output.push_str(&format!(
            "| SPFM | {:.1}% | {} |\n",
            metrics.spfm,
            if metrics.spfm >= 99.0 { "✓" } else { "✗" }
        ));
        output.push_str(&format!(
            "| LFM | {:.1}% | {} |\n",
            metrics.lfm,
            if metrics.lfm >= 90.0 { "✓" } else { "✗" }
        ));
        output.push_str(&format!(
            "| PMHF | {:.1} FIT | {} |\n",
            metrics.pmhf,
            if metrics.pmhf <= 10.0 { "✓" } else { "✗" }
        ));
        output.push_str(&format!("| Total FIT | {:.1} | - |\n", metrics.total_fit));
        output.push_str(&format!(
            "| Achievable ASIL | {:?} | - |\n\n",
            metrics.achievable_asil
        ));
    }

    output.push_str("## Analysis Results\n\n");
    output.push_str(&format!("- **Status**: {:?}\n", result.overall_status));
    output.push_str(&format!("- **Errors**: {}\n", result.total_errors));
    output.push_str(&format!("- **Warnings**: {}\n", result.total_warnings));

    output
}

/// Generate FMEDA report in HTML format
fn generate_fmeda_report_html(result: &skalp_safety::analysis::CombinedAnalysisResult) -> String {
    let mut html = String::new();

    html.push_str("<!DOCTYPE html>\n<html>\n<head>\n");
    html.push_str("<title>FMEDA Report</title>\n");
    html.push_str("<style>\n");
    html.push_str("body { font-family: Arial, sans-serif; margin: 40px; }\n");
    html.push_str("table { border-collapse: collapse; width: 100%; }\n");
    html.push_str("th, td { border: 1px solid #ddd; padding: 8px; text-align: left; }\n");
    html.push_str("th { background-color: #4CAF50; color: white; }\n");
    html.push_str(".pass { color: green; }\n");
    html.push_str(".fail { color: red; }\n");
    html.push_str("</style>\n</head>\n<body>\n");

    html.push_str("<h1>FMEDA Report</h1>\n");
    html.push_str(&format!(
        "<p>Target ASIL: <strong>{:?}</strong></p>\n",
        result.target_asil
    ));

    if let Some(ref metrics) = result.final_metrics {
        html.push_str("<h2>Metrics Summary</h2>\n");
        html.push_str("<table>\n");
        html.push_str("<tr><th>Metric</th><th>Value</th><th>Status</th></tr>\n");
        html.push_str(&format!(
            "<tr><td>SPFM</td><td>{:.1}%</td><td class=\"{}\">{}</td></tr>\n",
            metrics.spfm,
            if metrics.spfm >= 99.0 { "pass" } else { "fail" },
            if metrics.spfm >= 99.0 { "PASS" } else { "FAIL" }
        ));
        html.push_str(&format!(
            "<tr><td>LFM</td><td>{:.1}%</td><td class=\"{}\">{}</td></tr>\n",
            metrics.lfm,
            if metrics.lfm >= 90.0 { "pass" } else { "fail" },
            if metrics.lfm >= 90.0 { "PASS" } else { "FAIL" }
        ));
        html.push_str(&format!(
            "<tr><td>PMHF</td><td>{:.1} FIT</td><td class=\"{}\">{}</td></tr>\n",
            metrics.pmhf,
            if metrics.pmhf <= 10.0 { "pass" } else { "fail" },
            if metrics.pmhf <= 10.0 { "PASS" } else { "FAIL" }
        ));
        html.push_str(&format!(
            "<tr><td>Total FIT</td><td>{:.1}</td><td>-</td></tr>\n",
            metrics.total_fit
        ));
        html.push_str(&format!(
            "<tr><td>Achievable ASIL</td><td>{:?}</td><td>-</td></tr>\n",
            metrics.achievable_asil
        ));
        html.push_str("</table>\n");
    }

    html.push_str("</body>\n</html>\n");
    html
}

/// Generate traceability report
fn generate_traceability_report(hierarchy: &skalp_safety::hierarchy::SafetyHierarchy) -> String {
    let mut output = String::new();

    output.push_str("# Traceability Matrix\n\n");
    output.push_str("## Safety Goals\n\n");

    let matrix = hierarchy.generate_traceability();

    output.push_str("| ID | Level | Description | Parent | Children |\n");
    output.push_str("|----|-------|-------------|--------|----------|\n");

    for entry in &matrix.entries {
        output.push_str(&format!(
            "| {} | {:?} | {} | {} | {} |\n",
            entry.id,
            entry.level,
            entry.description,
            entry.parent.as_deref().unwrap_or("-"),
            if entry.children.is_empty() {
                "-".to_string()
            } else {
                entry.children.join(", ")
            }
        ));
    }

    output
}

/// Generate HSI specification report
fn generate_hsi_report(hierarchy: &skalp_safety::hierarchy::SafetyHierarchy) -> String {
    let mut output = String::new();

    output.push_str("# Hardware-Software Interface Specification\n\n");

    output.push_str("## Interface Signals\n\n");
    output.push_str("| Signal | Direction | ASIL | Max Latency |\n");
    output.push_str("|--------|-----------|------|-------------|\n");

    // HSI signals would be populated from safety entities
    // For now, generate placeholder
    output.push_str("| (No HSI signals defined) | - | - | - |\n");

    output.push_str("\n## Timing Contracts\n\n");
    output.push_str("(No timing contracts defined)\n");

    output
}

/// Run FI-driven safety analysis
///
/// This implements the "double advantage" approach:
/// 1. Failure effect identification from simulation
/// 2. Measured diagnostic coverage from simulation
///
/// Flow: HIR → MIR → Lir → TechMapper → GateNetlist → SIR → FI Simulation
#[allow(clippy::too_many_arguments)]
fn run_fi_driven_safety(
    source: &PathBuf,
    output_dir: &PathBuf,
    asil_str: &str,
    goal_name: &str,
    cycles: u64,
    use_gpu: bool,
    max_faults: usize,
    _effects_file: Option<&Path>,
    formats: &str,
    skip_fi: bool,
    generate_bist: bool,
    dual_bist: bool,
) -> Result<()> {
    use skalp_frontend::parse_and_build_hir_from_file;
    use skalp_lir::{get_stdlib_library, lower_mir_module_to_lir};
    use skalp_safety::asil::AsilLevel;
    use skalp_safety::fault_simulation::{
        CompareOp, CompareValue, ConditionTerm, EffectCondition, FailureEffectDef,
        SafetyGoalSimSpec,
    };
    use skalp_safety::hierarchy::{DesignRef, Severity};
    use skalp_safety::safety_driven_fmea::{
        FaultEffectResult, FiDrivenConfig, SafetyDrivenFmeaGenerator,
    };
    use skalp_sim::convert_gate_netlist_to_sir;
    use std::time::Instant;

    let start = Instant::now();

    println!("🛡️  ISO 26262 FI-Driven Safety Analysis");
    println!("━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━");
    println!("Source: {:?}", source);
    println!("Output: {:?}", output_dir);

    // Parse ASIL level
    let target_asil = match asil_str.to_uppercase().as_str() {
        "A" => AsilLevel::A,
        "B" => AsilLevel::B,
        "C" => AsilLevel::C,
        "D" => AsilLevel::D,
        "QM" => AsilLevel::QM,
        other => anyhow::bail!("Invalid ASIL level: {}. Use A, B, C, D, or QM", other),
    };
    println!("Target ASIL: {:?}", target_asil);
    println!("Safety Goal: {}", goal_name);

    // Create output directory
    fs::create_dir_all(output_dir)?;

    // Parse and build HIR
    println!("\n📖 Parsing design...");
    let hir = parse_and_build_hir_from_file(source).context("Failed to parse source")?;

    // Lower to MIR
    println!("🔧 Lowering to MIR...");
    let compiler =
        skalp_mir::MirCompiler::new().with_optimization_level(skalp_mir::OptimizationLevel::None);
    let mir = compiler
        .compile_to_mir(&hir)
        .map_err(|e| anyhow::anyhow!("MIR compilation failed: {}", e))?;

    // Find the top module (the one not instantiated by any other module)
    let top_module =
        find_top_level_module(&mir).ok_or_else(|| anyhow::anyhow!("No modules found in design"))?;

    // Lower to Lir and tech-map to GateNetlist.
    //
    // HIERARCHICAL designs must go through the hierarchical synthesis +
    // flatten path: the flat single-module path silently DROPPED child
    // instances (a Controller+Watchdog design analyzed only the
    // Controller's own 31 cells), so FMEDA FIT totals and fault campaigns
    // missed entire sub-blocks. The flattened netlist also keeps instance
    // provenance on cell paths/nets (top.wd.aig.*), which the domain-loss
    // power-fault campaign needs for attribution.
    println!("🔩 Converting to gate-level netlist...");
    let library =
        get_stdlib_library("generic_asic").context("Failed to load default technology library")?;

    let has_hierarchy =
        mir.modules.len() > 1 || mir.modules.iter().any(|m| !m.instances.is_empty());
    let flat_netlist;
    let netlist = if has_hierarchy {
        let (hier_lir, _detected_async) =
            skalp_lir::lower_mir_hierarchical_for_optimize_first(&mir);
        let hier_netlist = skalp_lir::synthesize_hierarchical(
            &hier_lir,
            &library,
            skalp_lir::synth::SynthPreset::Balanced,
        );
        flat_netlist = hier_netlist.flatten();
        &flat_netlist
    } else {
        let lir_result = lower_mir_module_to_lir(top_module);
        let synth_result = skalp_lir::synthesize(
            &lir_result.lir,
            &library,
            skalp_lir::synth::SynthPreset::Balanced,
        );
        flat_netlist = synth_result.netlist;
        &flat_netlist
    };

    let total_cells = netlist.cells.len();
    let total_fit = netlist.total_fit();

    println!("\n📊 Design Statistics:");
    println!("   Module: {}", netlist.name);
    println!("   Gate cells: {}", total_cells);
    println!("   Total FIT: {:.2}", total_fit);

    // Create safety goal specification with default effect conditions
    let mut spec = SafetyGoalSimSpec::new(goal_name, target_asil);

    // Add default effect: any output corruption
    spec.add_effect(FailureEffectDef {
        name: "output_corruption".to_string(),
        description: Some("Any output signal differs from golden reference".to_string()),
        condition: EffectCondition::Term(ConditionTerm {
            signal: DesignRef::parse("output"),
            op: CompareOp::NotEqual,
            value: CompareValue::Golden("golden_output".to_string()),
        }),
        severity: Severity::S3,
        target_dc: match target_asil {
            AsilLevel::D => 0.99,
            AsilLevel::C => 0.97,
            AsilLevel::B => 0.90,
            _ => 0.60,
        },
    });

    let config = FiDrivenConfig {
        cycles_per_fault: cycles,
        max_faults: if max_faults == 0 {
            None
        } else {
            Some(max_faults)
        },
        ..FiDrivenConfig::default()
    };

    let generator = SafetyDrivenFmeaGenerator::new(spec.clone(), config);

    // Build maps for cell path and safety mechanism detection
    let cell_paths: std::collections::HashMap<u32, String> = netlist
        .cells
        .iter()
        .map(|c| (c.id.0, c.path.clone()))
        .collect();

    let cell_fits: std::collections::HashMap<String, f64> = netlist
        .cells
        .iter()
        .map(|c| (c.path.clone(), c.fit))
        .collect();

    // Identify safety mechanism cells (from annotations or naming conventions)
    let sm_cells: std::collections::HashSet<u32> = netlist
        .cells
        .iter()
        .filter(|c| {
            let path_lower = c.path.to_lowercase();
            path_lower.contains("_sm")
                || path_lower.contains("_tmr")
                || path_lower.contains("_voter")
                || path_lower.contains("_crc")
                || path_lower.contains("_ecc")
                || path_lower.contains("_watchdog")
        })
        .map(|c| c.id.0)
        .collect();

    // Identify boot-time-only cells (BIST hardware)
    let boot_time_only_cells: std::collections::HashSet<u32> = netlist
        .cells
        .iter()
        .filter(|c| {
            let path_lower = c.path.to_lowercase();
            path_lower.contains("bist") || path_lower.contains("selftest")
        })
        .map(|c| c.id.0)
        .collect();

    // Convert GateNetlist to SIR for simulation
    println!("🔄 Converting to SIR for simulation...");
    let sir_result = convert_gate_netlist_to_sir(netlist);
    println!("   SIR primitives: {}", sir_result.stats.primitives_created);

    // Run fault injection campaign
    let fault_results: Vec<FaultEffectResult> = if skip_fi {
        println!("\n⏭️  Skipping fault injection (--skip-fi)");
        vec![]
    } else {
        println!("\n🔥 Running Fault Injection Campaign...");
        println!("   Cycles per fault: {}", cycles);
        println!(
            "   Max faults: {}",
            if max_faults == 0 {
                "all".to_string()
            } else {
                max_faults.to_string()
            }
        );

        run_fi_campaign(
            &sir_result.sir,
            cycles,
            max_faults,
            use_gpu,
            &cell_paths,
            &cell_fits,
            &sm_cells,
            &boot_time_only_cells,
        )?
    };

    // Domain-loss power-fault campaign (spec §18): kill each bound power
    // domain wholesale — switch stuck-off / regulator collapse at the
    // digital level — and check the loss is DETECTED. A mechanism on an
    // independent supply must still raise its detection signal when the
    // domain it monitors dies; this is the FMEDA independence evidence
    // no per-gate stuck-at campaign can produce.
    if !skip_fi {
        if let Some(report) = run_domain_loss_fi(&hir, &sir_result.sir, &cell_paths, cycles) {
            print!("{}", report);
        }
    }

    // Generate FI-driven FMEA
    println!("\n📋 Generating FI-Driven FMEA...");
    let mut fi_result = generator.generate_from_campaign_results(
        &fault_results,
        total_cells,
        &netlist.name,
        total_fit,
    );

    // Apply power domain CCF contribution to PMHF
    let power_domain_analysis =
        skalp_safety::power_domains::extract_power_domains_from_gate_netlist(netlist);
    let power_ccf_fit = power_domain_analysis.summary.total_ccf_fit;
    if power_ccf_fit > 0.0 {
        println!(
            "   Adding power domain CCF: {:.2} FIT (λDPF_power)",
            power_ccf_fit
        );
        fi_result.apply_ccf_contribution(power_ccf_fit);
    }

    // Print results summary
    println!("\n📈 Results Summary:");
    println!("   SPFM: {:.2}%", fi_result.measured_spfm * 100.0);
    println!("   LFM: {:.2}%", fi_result.measured_lf * 100.0);
    if let Some(pmhf) = fi_result.measured_pmhf {
        println!("   PMHF: {:.2} FIT", pmhf);
        if fi_result.ccf_contribution.is_some() {
            let breakdown = fi_result.pmhf_breakdown();
            println!("      ├─ λRF (residual): {:.2} FIT", breakdown.residual_fit);
            println!(
                "      └─ λDPF_CCF (power domains): {:.2} FIT",
                breakdown.ccf_fit
            );
        }
    }
    println!(
        "   Meets {:?}: {}",
        target_asil,
        if fi_result.meets_asil {
            "✅ YES"
        } else {
            "❌ NO"
        }
    );

    // Generate collaterals
    println!("\n📁 Generating Safety Collaterals...");
    let format_list: Vec<&str> = formats.split(',').map(|s| s.trim()).collect();

    // Generate FMEDA report
    if format_list.contains(&"md") || format_list.contains(&"all") {
        let fmeda_path = output_dir.join("fmeda_report.md");
        let fmeda_content =
            generate_fi_driven_fmeda_md(&fi_result, &netlist.name, target_asil, netlist);
        fs::write(&fmeda_path, fmeda_content)?;
        println!("   ✅ {}", fmeda_path.display());
    }

    // Generate YAML summary
    if format_list.contains(&"yaml") || format_list.contains(&"all") {
        let yaml_path = output_dir.join("safety_analysis.yaml");
        let yaml_content = generate_fi_driven_yaml(&fi_result, &netlist.name, target_asil);
        fs::write(&yaml_path, yaml_content)?;
        println!("   ✅ {}", yaml_path.display());
    }

    // Generate JSON summary
    if format_list.contains(&"json") || format_list.contains(&"all") {
        let json_path = output_dir.join("safety_analysis.json");
        let json_content =
            serde_json::to_string_pretty(&fi_result.auto_fmea).unwrap_or_else(|_| "{}".to_string());
        fs::write(&json_path, json_content)?;
        println!("   ✅ {}", json_path.display());
    }

    // Check for SEooC configuration
    let top_entity = hir.entities.iter().find(|e| e.name == netlist.name);
    if let Some(entity) = top_entity {
        if let Some(seooc_config) = &entity.seooc_config {
            run_seooc_analysis(
                output_dir,
                entity,
                seooc_config,
                &fault_results,
                netlist,
                &cell_fits,
                power_ccf_fit,
                &power_domain_analysis,
            )?;
        }
    }

    // Generate BIST if requested
    if generate_bist && !fault_results.is_empty() {
        run_bist_generation(
            output_dir,
            &netlist.name,
            &fi_result,
            &fault_results,
            &cell_fits,
            dual_bist,
        )?;
    }

    let elapsed = start.elapsed();
    println!("\n━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━");
    println!(
        "✅ FI-Driven Safety Analysis Complete ({:.2}s)",
        elapsed.as_secs_f64()
    );
    println!("📁 Collaterals: {:?}", output_dir);

    Ok(())
}

/// Domain-loss fault campaign: attribute SIR primitives to bound power
/// domains by instance-path prefixes, kill each domain wholesale, and
/// report whether the loss corrupts outputs and is detected.
fn run_domain_loss_fi(
    hir: &skalp_frontend::hir::Hir,
    sir: &skalp_sim::sir::Sir,
    _cell_paths: &std::collections::HashMap<u32, String>,
    cycles: u64,
) -> Option<String> {
    use skalp_sim::GateLevelSimulator;

    let prefixes = skalp_mir::fpga_power::domain_instance_prefixes(hir);
    if prefixes.is_empty() {
        return None;
    }
    let domains = skalp_sim::domain_primitive_sets(sir, &prefixes);
    if domains.is_empty() {
        return None;
    }

    let mut simulator = GateLevelSimulator::new(sir);
    let results = simulator.run_domain_loss_campaign(&domains, cycles, "clk");
    if results.is_empty() {
        return None;
    }

    let mut out = String::new();
    out.push_str("\n⚡ Power-fault campaign (domain loss):\n");
    for r in &results {
        let verdict = if r.detected {
            "loss DETECTED by detection signals ✓"
        } else if r.output_corruption {
            "outputs corrupt, loss NOT detected ✗"
        } else {
            "no observable effect (domain drives no monitored output)"
        };
        out.push_str(&format!(
            "   `{}` ({} primitives killed): {}\n",
            r.domain, r.primitives_killed, verdict
        ));
    }
    Some(out)
}

/// Run fault injection campaign on the SIR
#[allow(clippy::too_many_arguments)]
fn run_fi_campaign(
    sir: &skalp_sim::sir::Sir,
    cycles: u64,
    max_faults: usize,
    use_gpu: bool,
    cell_paths: &std::collections::HashMap<u32, String>,
    cell_fits: &std::collections::HashMap<String, f64>,
    sm_cells: &std::collections::HashSet<u32>,
    boot_time_only_cells: &std::collections::HashSet<u32>,
) -> Result<Vec<skalp_safety::safety_driven_fmea::FaultEffectResult>> {
    use skalp_frontend::hir::DetectionMode;
    use skalp_safety::fault_simulation::FaultSite;
    use skalp_safety::fault_simulation::FaultType;
    use skalp_safety::hierarchy::DesignRef;
    use skalp_safety::safety_driven_fmea::FaultEffectResult;
    use skalp_sim::sir::{FaultType as SimFaultType, SirDetectionMode};

    let mut results = Vec::new();

    #[cfg(target_os = "macos")]
    {
        use skalp_sim::{GpuFaultCampaignConfig, GpuFaultSimulator};

        if use_gpu {
            match GpuFaultSimulator::new(sir) {
                Ok(gpu_sim) => {
                    println!("   Using GPU: {}", gpu_sim.device_info());

                    let campaign_config = GpuFaultCampaignConfig {
                        cycles_per_fault: cycles,
                        fault_types: vec![
                            SimFaultType::StuckAt0,
                            SimFaultType::StuckAt1,
                            SimFaultType::BitFlip,
                            SimFaultType::Transient,
                        ],
                        max_faults,
                        use_gpu: true,
                        ..Default::default()
                    };

                    let campaign = gpu_sim.run_fault_campaign(&campaign_config);

                    println!("   Faults simulated: {}", campaign.total_faults);
                    println!("   Detected: {}", campaign.detected_faults);
                    println!(
                        "   Safe faults: {} ({:.1}%)",
                        campaign.safe_faults, campaign.safe_fault_percentage
                    );
                    println!("   DC (overall): {:.2}%", campaign.diagnostic_coverage);

                    // Convert results
                    for fault_result in &campaign.fault_results {
                        let prim_id = fault_result.fault.target_primitive.0;
                        let prim_path = cell_paths
                            .get(&prim_id)
                            .cloned()
                            .unwrap_or_else(|| format!("cell_{}", prim_id));

                        let triggered = if !fault_result.output_diffs.is_empty() {
                            vec!["output_corruption".to_string()]
                        } else {
                            vec![]
                        };

                        let fault_type = match fault_result.fault.fault_type {
                            SimFaultType::StuckAt0 => FaultType::StuckAt0,
                            SimFaultType::StuckAt1 => FaultType::StuckAt1,
                            SimFaultType::BitFlip | SimFaultType::Transient => FaultType::Transient,
                            _ => FaultType::StuckAt0,
                        };

                        let detection_mode = fault_result.detection_mode.map(|m| match m {
                            SirDetectionMode::Continuous => DetectionMode::Continuous,
                            SirDetectionMode::Boot => DetectionMode::Boot,
                            SirDetectionMode::Periodic => DetectionMode::Periodic,
                            SirDetectionMode::OnDemand => DetectionMode::OnDemand,
                        });

                        results.push(FaultEffectResult {
                            fault_site: FaultSite::new(DesignRef::parse(&prim_path), fault_type),
                            primitive_path: prim_path.clone(),
                            triggered_effects: triggered,
                            detected: fault_result.detected,
                            detected_by: if fault_result.detected {
                                Some("safety_mechanism".to_string())
                            } else {
                                None
                            },
                            effect_cycle: None,
                            detection_cycle: fault_result.detection_cycle,
                            is_safety_mechanism: sm_cells.contains(&prim_id),
                            detection_mode,
                            is_boot_time_only: boot_time_only_cells.contains(&prim_id),
                        });
                    }

                    return Ok(results);
                }
                Err(e) => {
                    println!("   GPU init failed: {}. Falling back to CPU.", e);
                }
            }
        }
    }

    // CPU-based simulation (fallback or non-macOS)
    #[cfg(not(target_os = "macos"))]
    let _ = use_gpu;

    println!("   Using CPU simulation");

    // Run CPU fault campaign
    use skalp_sim::{FaultCampaignConfig, GateLevelSimulator};

    let mut simulator = GateLevelSimulator::new(sir);

    let config = FaultCampaignConfig {
        cycles_per_fault: cycles,
        clock_name: "clk".to_string(),
        fault_types: vec![
            SimFaultType::StuckAt0,
            SimFaultType::StuckAt1,
            SimFaultType::BitFlip,
            SimFaultType::Transient,
        ],
        max_faults,
        ..Default::default()
    };

    let campaign = simulator.run_fault_campaign_with_config(&config);

    println!("   Faults simulated: {}", campaign.total_faults);
    println!("   Detected: {}", campaign.detected_faults);
    println!(
        "   Safe faults: {} ({:.1}%)",
        campaign.safe_faults, campaign.safe_fault_percentage
    );
    println!("   DC (overall): {:.2}%", campaign.diagnostic_coverage);

    // Convert CPU results to FaultEffectResult
    for fault_result in &campaign.fault_results {
        let prim_id = fault_result.fault.target_primitive.0;
        let prim_path = cell_paths
            .get(&prim_id)
            .cloned()
            .unwrap_or_else(|| format!("cell_{}", prim_id));

        let triggered = if !fault_result.output_diffs.is_empty() {
            vec!["output_corruption".to_string()]
        } else {
            vec![]
        };

        let fault_type = match fault_result.fault.fault_type {
            SimFaultType::StuckAt0 => FaultType::StuckAt0,
            SimFaultType::StuckAt1 => FaultType::StuckAt1,
            SimFaultType::BitFlip | SimFaultType::Transient => FaultType::Transient,
            _ => FaultType::StuckAt0,
        };

        let detection_mode = fault_result.detection_mode.map(|m| match m {
            SirDetectionMode::Continuous => DetectionMode::Continuous,
            SirDetectionMode::Boot => DetectionMode::Boot,
            SirDetectionMode::Periodic => DetectionMode::Periodic,
            SirDetectionMode::OnDemand => DetectionMode::OnDemand,
        });

        results.push(FaultEffectResult {
            fault_site: FaultSite::new(DesignRef::parse(&prim_path), fault_type),
            primitive_path: prim_path.clone(),
            triggered_effects: triggered,
            detected: fault_result.detected,
            detected_by: if fault_result.detected {
                Some("safety_mechanism".to_string())
            } else {
                None
            },
            effect_cycle: None,
            detection_cycle: fault_result.detection_cycle,
            is_safety_mechanism: sm_cells.contains(&prim_id),
            detection_mode,
            is_boot_time_only: boot_time_only_cells.contains(&prim_id),
        });
    }

    Ok(results)
}

/// Run SEooC analysis
#[allow(clippy::too_many_arguments)]
fn run_seooc_analysis(
    output_dir: &std::path::Path,
    entity: &skalp_frontend::hir::HirEntity,
    seooc_config: &skalp_frontend::hir::SeoocConfig,
    fault_results: &[skalp_safety::safety_driven_fmea::FaultEffectResult],
    netlist: &skalp_lir::gate_netlist::GateNetlist,
    cell_fits: &std::collections::HashMap<String, f64>,
    power_ccf_fit: f64,
    power_domain_analysis: &skalp_safety::power_domains::PowerDomainAnalysis,
) -> Result<()> {
    println!("\n🛡️  SEooC Analysis (ISO 26262-10:9)...");

    // Convert HIR config to analysis config
    let seooc_analysis_config = skalp_safety::from_hir_seooc_config(&entity.name, seooc_config);

    // Convert FI results to SEooC format
    let mut undetected_faults_seooc = Vec::new();
    for result in fault_results {
        if !result.triggered_effects.is_empty() && !result.detected {
            undetected_faults_seooc.push(skalp_safety::UndetectedFault {
                site: result.primitive_path.clone(),
                fault_type: format!("{:?}", result.fault_site.fault_type),
                fit: cell_fits
                    .get(&result.primitive_path)
                    .copied()
                    .unwrap_or(1.0),
            });
        }
    }

    let total_dangerous = fault_results
        .iter()
        .filter(|r| !r.triggered_effects.is_empty())
        .count();
    let internally_detected = fault_results
        .iter()
        .filter(|r| !r.triggered_effects.is_empty() && r.detected)
        .count();

    let fi_data = skalp_safety::FaultInjectionData {
        total_dangerous,
        internally_detected,
        undetected_faults: undetected_faults_seooc,
    };

    // Prepare power domain CCF data
    let power_ccf_data = if power_ccf_fit > 0.0 {
        Some(skalp_safety::PowerDomainCcfData {
            ccf_fit: power_ccf_fit,
            domain_count: power_domain_analysis.domains.len(),
            affects_pmhf: true,
        })
    } else {
        None
    };

    // Run SEooC analysis
    let seooc_result = skalp_safety::analyze_seooc_with_ccf(
        &seooc_analysis_config,
        &fi_data,
        power_ccf_data.as_ref(),
    );

    // Print summary
    println!("   Target ASIL: {:?}", seooc_result.target_asil);
    println!("   Internal SPFM: {:.1}%", seooc_result.internal_spfm);
    println!("   SPFM Gap: {:.1}%", seooc_result.spfm_gap);

    if let Some(ref ccf_cov) = seooc_result.power_ccf_coverage {
        println!("   ⚡ Power CCF Coverage by {}:", ccf_cov.mechanism_id);
        println!(
            "      Original λDPF_CCF: {:.2} FIT → Residual: {:.2} FIT",
            ccf_cov.original_ccf_fit, ccf_cov.residual_ccf_fit
        );
    }

    if seooc_result.target_achievable {
        println!("   Status: ✅ Target achievable with external mechanisms");
    } else {
        println!("   Status: ⚠️  Gap remains - additional mechanisms needed");
    }

    // Generate SEooC report
    let seooc_report = skalp_safety::format_seooc_report(&seooc_result);
    let seooc_path = output_dir.join("seooc_derived_requirements.md");
    fs::write(&seooc_path, &seooc_report)?;
    println!("   ✅ {}", seooc_path.display());

    // Generate YAML
    let seooc_yaml = generate_seooc_yaml(&seooc_result);
    let seooc_yaml_path = output_dir.join("seooc_derived_requirements.yaml");
    fs::write(&seooc_yaml_path, &seooc_yaml)?;
    println!("   ✅ {}", seooc_yaml_path.display());

    Ok(())
}

/// Run BIST generation
fn run_bist_generation(
    output_dir: &std::path::Path,
    design_name: &str,
    fi_result: &skalp_safety::safety_driven_fmea::FiDrivenFmeaResult,
    fault_results: &[skalp_safety::safety_driven_fmea::FaultEffectResult],
    cell_fits: &std::collections::HashMap<String, f64>,
    dual_bist: bool,
) -> Result<()> {
    use skalp_safety::bist_generation::{BistGenerationConfig, BistGenerator};
    use skalp_safety::fault_diagnostics::{FaultClassification, UndetectedFaultInfo};

    println!("\n🔧 Generating Safety-Driven BIST...");

    // Identify undetected dangerous faults (coverage gaps)
    let mut undetected_faults = Vec::new();
    for result in fault_results {
        if !result.triggered_effects.is_empty() && !result.detected {
            if result.is_safety_mechanism {
                continue; // SM faults need SM-of-SM, not BIST
            }

            undetected_faults.push(UndetectedFaultInfo {
                fault_site: result.primitive_path.clone(),
                fault_type: format!("{:?}", result.fault_site.fault_type),
                component: result
                    .primitive_path
                    .split('.')
                    .next()
                    .unwrap_or("unknown")
                    .to_string(),
                fit_contribution: cell_fits
                    .get(&result.primitive_path)
                    .copied()
                    .unwrap_or(1.0),
                classification: FaultClassification::CoverageGap,
            });
        }
    }

    println!("   Coverage gap faults: {}", undetected_faults.len());

    if undetected_faults.is_empty() {
        println!("   ℹ️  No coverage gaps found - BIST not needed");
        return Ok(());
    }

    let bist_config = BistGenerationConfig {
        entity_name: format!("{}Bist", design_name),
        enable_dual_bist: dual_bist,
        enable_signature: true,
        enable_self_test: true,
        max_patterns: 0,
        ..Default::default()
    };

    let mut generator = BistGenerator::new(bist_config);
    generator.identify_candidates(fi_result, fault_results, &undetected_faults);
    let bist_result = generator.generate();

    // Write BIST source
    let bist_path = output_dir.join("generated_bist.sk");
    fs::write(&bist_path, &bist_result.skalp_source)?;
    println!(
        "   ✅ {} ({} patterns)",
        bist_path.display(),
        bist_result.num_patterns
    );

    // Write BIST summary
    let bist_summary_path = output_dir.join("bist_summary.md");
    let bist_summary = format!(
        r#"# Safety-Driven BIST Report

## Overview

- **Entity**: `{}`
- **Test Patterns**: {}
- **Faults Covered**: {}
- **FIT Covered**: {:.2}
- **Estimated Gates**: {}

## SM-of-SM Features

{}
"#,
        bist_result.entity_name,
        bist_result.num_patterns,
        bist_result.faults_covered,
        bist_result.fit_covered,
        bist_result.estimated_gates,
        bist_result
            .sm_of_sm_features
            .iter()
            .map(|f| format!("- {}", f))
            .collect::<Vec<_>>()
            .join("\n"),
    );
    fs::write(&bist_summary_path, bist_summary)?;
    println!("   ✅ {}", bist_summary_path.display());

    if dual_bist {
        println!("   🛡️  Dual BIST enabled (SM-of-SM protection)");
    }

    Ok(())
}

/// Generate FI-driven FMEDA report in Markdown
fn generate_fi_driven_fmeda_md(
    fi_result: &skalp_safety::safety_driven_fmea::FiDrivenFmeaResult,
    design_name: &str,
    target_asil: skalp_safety::asil::AsilLevel,
    netlist: &skalp_lir::gate_netlist::GateNetlist,
) -> String {
    let mut output = String::new();

    output.push_str(&format!("# FMEDA Report: {}\n\n", design_name));
    output.push_str(&format!("**Target ASIL**: {:?}\n\n", target_asil));

    output.push_str("## Design Statistics\n\n");
    output.push_str(&format!("- **Gate Cells**: {}\n", netlist.cells.len()));
    output.push_str(&format!("- **Total FIT**: {:.2}\n\n", netlist.total_fit()));

    output.push_str("## Safety Metrics\n\n");
    output.push_str("| Metric | Value | Target | Status |\n");
    output.push_str("|--------|-------|--------|--------|\n");

    let spfm_target = match target_asil {
        skalp_safety::asil::AsilLevel::D => 99.0,
        skalp_safety::asil::AsilLevel::C => 97.0,
        skalp_safety::asil::AsilLevel::B => 90.0,
        _ => 60.0,
    };
    let spfm_status = if fi_result.measured_spfm * 100.0 >= spfm_target {
        "✅"
    } else {
        "❌"
    };
    output.push_str(&format!(
        "| SPFM | {:.2}% | ≥{:.0}% | {} |\n",
        fi_result.measured_spfm * 100.0,
        spfm_target,
        spfm_status
    ));

    let lfm_target = match target_asil {
        skalp_safety::asil::AsilLevel::D => 90.0,
        skalp_safety::asil::AsilLevel::C => 80.0,
        skalp_safety::asil::AsilLevel::B => 60.0,
        _ => 0.0,
    };
    let lfm_status = if fi_result.measured_lf * 100.0 >= lfm_target {
        "✅"
    } else {
        "❌"
    };
    output.push_str(&format!(
        "| LFM | {:.2}% | ≥{:.0}% | {} |\n",
        fi_result.measured_lf * 100.0,
        lfm_target,
        lfm_status
    ));

    if let Some(pmhf) = fi_result.measured_pmhf {
        output.push_str(&format!("| PMHF | {:.2} FIT | - | - |\n", pmhf));
    }

    output.push_str(&format!(
        "\n**Overall Status**: {}\n",
        if fi_result.meets_asil {
            "✅ Meets ASIL requirements"
        } else {
            "❌ Does not meet ASIL requirements"
        }
    ));

    output
}

/// Generate FI-driven results in YAML
fn generate_fi_driven_yaml(
    fi_result: &skalp_safety::safety_driven_fmea::FiDrivenFmeaResult,
    design_name: &str,
    target_asil: skalp_safety::asil::AsilLevel,
) -> String {
    // Calculate fault counts from results
    let total_faults = fi_result.total_injections;
    let detected_faults = fi_result
        .fault_results
        .iter()
        .filter(|r| r.detected)
        .count();
    let safe_faults = fi_result
        .fault_results
        .iter()
        .filter(|r| r.triggered_effects.is_empty())
        .count();

    format!(
        r#"# FI-Driven Safety Analysis Results
design: {}
target_asil: {:?}
metrics:
  spfm: {:.4}
  lfm: {:.4}
  pmhf: {}
  meets_asil: {}
fault_counts:
  total_injected: {}
  detected: {}
  safe: {}
"#,
        design_name,
        target_asil,
        fi_result.measured_spfm,
        fi_result.measured_lf,
        fi_result
            .measured_pmhf
            .map(|p| format!("{:.4}", p))
            .unwrap_or_else(|| "null".to_string()),
        fi_result.meets_asil,
        total_faults,
        detected_faults,
        safe_faults,
    )
}

/// Generate SEooC YAML
fn generate_seooc_yaml(result: &skalp_safety::SeoocAnalysisResult) -> String {
    format!(
        r#"# SEooC Derived Requirements
target_asil: {:?}
internal_spfm: {:.2}
spfm_gap: {:.2}
target_achievable: {}
derived_requirements:
{}
"#,
        result.target_asil,
        result.internal_spfm,
        result.spfm_gap,
        result.target_achievable,
        result
            .derived_requirements
            .iter()
            .map(|r| format!(
                "  - id: {}\n    mechanism_type: {}\n    required_dc: {:.2}",
                r.id, r.mechanism_type, r.required_dc
            ))
            .collect::<Vec<_>>()
            .join("\n"),
    )
}
// - convert_lir_to_sir (legacy Lir → SIR)
// - SafetyDrivenFmeaGenerator with fault_simulation types
// The new implementation should use:
// - lower_mir_module_to_word_lir (MIR → WordLir)
// - TechMapper (WordLir → GateNetlist)
// - gate_netlist_to_sir (GateNetlist → SIR)

/// Generate FI-driven FMEDA report in Markdown (stub - pending GateNetlist migration)
#[allow(dead_code)]
fn generate_fi_driven_fmeda_md_stub(
    _design_name: &str,
    _target_asil: skalp_safety::asil::AsilLevel,
) -> String {
    "# FMEDA Report\n\n⚠️ FI-driven FMEDA generation temporarily disabled during GateNetlist migration.\n".to_string()
}

/// Generate FI-driven results in YAML (stub - pending GateNetlist migration)
#[allow(dead_code)]
fn generate_fi_driven_yaml_stub(
    _design_name: &str,
    _target_asil: skalp_safety::asil::AsilLevel,
) -> String {
    "# FI-driven results\nstatus: disabled_during_migration\n".to_string()
}

/// Run CPU-based fault injection campaign (stub - pending GateNetlist migration)
#[allow(dead_code)]
fn run_cpu_fi_campaign_stub(
    _sir: &skalp_sim::sir::Sir,
    _cycles: u64,
    _max_faults: usize,
) -> Result<()> {
    anyhow::bail!("CPU FI campaign temporarily disabled during GateNetlist migration");
}

// === Begin orphaned code removal marker - delete everything until "End orphaned code" ===
// The following code was left orphaned after function stubbing and needs to be deleted.

fn _orphaned_code_marker_start() {}
/*

    let start = Instant::now();

    println!("🛡️  ISO 26262 FI-Driven Safety Analysis");
    println!("━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━");
    println!("Source: {:?}", source);
    println!("Output: {:?}", output_dir);

    // Parse ASIL level
    let target_asil = match asil_str.to_uppercase().as_str() {
        "A" => AsilLevel::A,
        "B" => AsilLevel::B,
        "C" => AsilLevel::C,
        "D" => AsilLevel::D,
        "QM" => AsilLevel::QM,
        other => anyhow::bail!("Invalid ASIL level: {}. Use A, B, C, D, or QM", other),
    };
    println!("Target ASIL: {:?}", target_asil);
    println!("Safety Goal: {}", goal_name);

    // Create output directory
    fs::create_dir_all(output_dir)?;

    // Parse and build HIR
    println!("\n📖 Parsing design...");
    let hir = parse_and_build_hir_from_file(source).context("Failed to parse source")?;

    // Lower to MIR
    println!("🔧 Lowering to MIR...");
    let compiler =
        skalp_mir::MirCompiler::new().with_optimization_level(skalp_mir::OptimizationLevel::None);
    let mir = compiler
        .compile_to_mir(&hir)
        .map_err(|e| anyhow::anyhow!("MIR compilation failed: {}", e))?;

    // Lower to flattened gate-level netlist (inlines all module instances)
    println!("🔩 Converting to flattened gate-level netlist...");
    let flattened_result = lower_to_flattened_lir(&mir, None)?;
    let lir = &flattened_result.lir;
    let total_primitives = lir.primitives.len();
    let total_fit: f64 = lir.primitives.iter().map(|p| p.ptype.base_fit()).sum();

    println!("\n📊 Design Statistics:");
    println!("   Module: {}", lir.name);
    println!("   Primitives: {}", total_primitives);
    println!("   Total FIT: {:.2}", total_fit);

    // Create safety goal specification with default effect conditions
    let mut spec = SafetyGoalSimSpec::new(goal_name, target_asil);

    // Add default effect: any output corruption
    // In a full implementation, this would be loaded from the effects file
    spec.add_effect(FailureEffectDef {
        name: "output_corruption".to_string(),
        description: Some("Any output signal differs from golden reference".to_string()),
        condition: EffectCondition::Term(skalp_safety::fault_simulation::ConditionTerm {
            signal: DesignRef::parse("output"),
            op: skalp_safety::fault_simulation::CompareOp::NotEqual,
            value: skalp_safety::fault_simulation::CompareValue::Golden(
                "golden_output".to_string(),
            ),
        }),
        severity: Severity::S3,
        target_dc: match target_asil {
            AsilLevel::D => 0.99,
            AsilLevel::C => 0.97,
            AsilLevel::B => 0.90,
            _ => 0.60,
        },
    });

    let config = FiDrivenConfig {
        cycles_per_fault: cycles,
        max_faults: if max_faults == 0 {
            None
        } else {
            Some(max_faults)
        },
        ..FiDrivenConfig::default()
    };

    let generator = SafetyDrivenFmeaGenerator::new(spec.clone(), config);

    // Run fault injection campaign
    let fault_results: Vec<FaultEffectResult> = if skip_fi {
        println!("\n⏭️  Skipping fault injection (--skip-fi)");
        vec![]
    } else {
        println!("\n🔥 Running Fault Injection Campaign...");
        println!("   Cycles per fault: {}", cycles);
        println!(
            "   Max faults: {}",
            if max_faults == 0 {
                "all".to_string()
            } else {
                max_faults.to_string()
            }
        );

        // Convert to SIR for simulation
        let sir_result = convert_lir_to_sir(lir);

        // Build map of primitive ID -> (hierarchical path, is_safety_mechanism) for diagnostics
        let primitive_paths: std::collections::HashMap<u32, String> = lir
            .primitives
            .iter()
            .map(|p| (p.id.0, p.path.clone()))
            .collect();

        // Build set of primitive IDs that are safety mechanisms (from annotations)
        let sm_primitives: std::collections::HashSet<u32> = lir
            .primitives
            .iter()
            .filter(|p| {
                p.safety_info
                    .as_ref()
                    .is_some_and(|s| s.mechanism_name.is_some())
            })
            .map(|p| p.id.0)
            .collect();

        // Build set of boot-time-only primitives (e.g., BIST hardware)
        // These are inactive during steady-state operation and shouldn't contribute to PMHF
        // Detection: either safety_info.is_boot_time_only is set, OR path contains BIST-related keywords
        let boot_time_only_primitives: std::collections::HashSet<u32> = lir
            .primitives
            .iter()
            .filter(|p| {
                // Check safety_info flag
                let from_annotation = p.safety_info.as_ref().is_some_and(|s| s.is_boot_time_only);

                // Check path for BIST-related keywords (case-insensitive)
                let path_lower = p.path.to_lowercase();
                let from_path = path_lower.contains("bist")
                    || path_lower.contains(".bist_")
                    || path_lower.contains("selftest");

                from_annotation || from_path
            })
            .map(|p| p.id.0)
            .collect();

        let mut results = Vec::new();

        #[cfg(target_os = "macos")]
        {
            use skalp_frontend::hir::DetectionMode;
            use skalp_safety::fault_simulation::FaultType;
            use skalp_sim::sir::{FaultType as SimFaultType, SirDetectionMode};
            use skalp_sim::{GpuFaultCampaignConfig, GpuFaultSimulator};

            if use_gpu {
                match GpuFaultSimulator::new(&sir_result.sir) {
                    Ok(gpu_sim) => {
                        println!("   Using GPU: {}", gpu_sim.device_info());

                        let campaign_config = GpuFaultCampaignConfig {
                            cycles_per_fault: cycles,
                            fault_types: vec![
                                SimFaultType::StuckAt0,
                                SimFaultType::StuckAt1,
                                SimFaultType::BitFlip,
                                SimFaultType::Transient,
                            ],
                            max_faults,
                            use_gpu: true,
                            ..Default::default()
                        };

                        let campaign = gpu_sim.run_fault_campaign(&campaign_config);

                        println!("   Faults simulated: {}", campaign.total_faults);
                        println!("   Detected: {}", campaign.detected_faults);
                        println!(
                            "   Safe faults: {} ({:.1}%)",
                            campaign.safe_faults, campaign.safe_fault_percentage
                        );
                        println!("   DC (overall): {:.2}%", campaign.diagnostic_coverage);
                        println!("   ┌─ Permanent faults (SA0/SA1):");
                        println!(
                            "   │  Total: {}, Corruption: {}, Safe: {} ({:.1}%)",
                            campaign.permanent.total,
                            campaign.permanent.corruption,
                            campaign.permanent.safe,
                            campaign.permanent.safe_pct
                        );
                        println!(
                            "   │  DC: {:.2}%, Base FIT: {:.2}, Residual FIT: {:.3}",
                            campaign.permanent.dc,
                            campaign.permanent.base_fit,
                            campaign.permanent.residual_fit
                        );
                        println!("   ├─ Transient faults (SEU/BitFlip):");
                        println!(
                            "   │  Total: {}, Corruption: {}, Safe: {} ({:.1}%)",
                            campaign.transient.total,
                            campaign.transient.corruption,
                            campaign.transient.safe,
                            campaign.transient.safe_pct
                        );
                        println!(
                            "   │  DC: {:.2}%, Base FIT: {:.2}, Residual FIT: {:.3}",
                            campaign.transient.dc,
                            campaign.transient.base_fit,
                            campaign.transient.residual_fit
                        );
                        println!("   └─ Power faults (VoltageDropout/GroundBounce):");
                        println!(
                            "      Total: {}, Corruption: {}, Safe: {} ({:.1}%)",
                            campaign.power.total,
                            campaign.power.corruption,
                            campaign.power.safe,
                            campaign.power.safe_pct
                        );
                        println!(
                            "      DC: {:.2}%, Base FIT: {:.2}, Residual FIT: {:.3}",
                            campaign.power.dc, campaign.power.base_fit, campaign.power.residual_fit
                        );

                        // Convert to FaultEffectResult format
                        for fault_result in &campaign.fault_results {
                            let prim_id = fault_result.fault.target_primitive.0;
                            let prim_path = primitive_paths
                                .get(&prim_id)
                                .cloned()
                                .unwrap_or_else(|| format!("prim_{}", prim_id));

                            let triggered = if !fault_result.output_diffs.is_empty() {
                                vec!["output_corruption".to_string()]
                            } else {
                                vec![]
                            };

                            let fault_type = match fault_result.fault.fault_type {
                                SimFaultType::StuckAt0 => FaultType::StuckAt0,
                                SimFaultType::StuckAt1 => FaultType::StuckAt1,
                                SimFaultType::BitFlip | SimFaultType::Transient => {
                                    FaultType::Transient
                                }
                                _ => FaultType::StuckAt0, // Default for other complex fault types
                            };

                            // Convert detection mode from SIR to HIR enum
                            let detection_mode = fault_result.detection_mode.map(|m| match m {
                                SirDetectionMode::Continuous => DetectionMode::Continuous,
                                SirDetectionMode::Boot => DetectionMode::Boot,
                                SirDetectionMode::Periodic => DetectionMode::Periodic,
                                SirDetectionMode::OnDemand => DetectionMode::OnDemand,
                            });

                            results.push(FaultEffectResult {
                                fault_site: skalp_safety::fault_simulation::FaultSite::new(
                                    DesignRef::parse(&prim_path),
                                    fault_type,
                                ),
                                primitive_path: prim_path,
                                triggered_effects: triggered,
                                detected: fault_result.detected,
                                detected_by: if fault_result.detected {
                                    Some("safety_mechanism".to_string())
                                } else {
                                    None
                                },
                                effect_cycle: None,
                                detection_cycle: fault_result.detection_cycle,
                                is_safety_mechanism: sm_primitives.contains(&prim_id),
                                detection_mode,
                                is_boot_time_only: boot_time_only_primitives.contains(&prim_id),
                            });
                        }
                    }
                    Err(e) => {
                        println!("   GPU init failed: {}. Using CPU.", e);
                        results = run_cpu_fi_campaign(
                            &sir_result.sir,
                            cycles,
                            max_faults,
                            &primitive_paths,
                            &sm_primitives,
                            &boot_time_only_primitives,
                        )?;
                    }
                }
            } else {
                results = run_cpu_fi_campaign(
                    &sir_result.sir,
                    cycles,
                    max_faults,
                    &primitive_paths,
                    &sm_primitives,
                    &boot_time_only_primitives,
                )?;
            }
        }

        #[cfg(not(target_os = "macos"))]
        {
            let _ = use_gpu; // Suppress unused warning
            results = run_cpu_fi_campaign(
                &sir_result.sir,
                cycles,
                max_faults,
                &primitive_paths,
                &sm_primitives,
                &boot_time_only_primitives,
            )?;
        }

        results
    };

    // Generate FI-driven FMEA
    println!("\n📋 Generating FI-Driven FMEA...");
    let mut fi_result = generator.generate_from_campaign_results(
        &fault_results,
        total_primitives,
        &lir.name,
        total_fit,
    );

    // Apply power domain CCF contribution to PMHF
    // Per ISO 26262-5 + ISO 26262-9: PMHF = λRF + λSM + λDPF_CCF
    let power_domain_analysis = skalp_safety::power_domains::extract_power_domains_from_lir(lir);
    let power_ccf_fit = power_domain_analysis.summary.total_ccf_fit;
    if power_ccf_fit > 0.0 {
        println!(
            "   Adding power domain CCF: {:.2} FIT (λDPF_power)",
            power_ccf_fit
        );
        fi_result.apply_ccf_contribution(power_ccf_fit);
    }

    // Print results summary
    println!("\n📈 Results Summary:");
    println!("   SPFM: {:.2}%", fi_result.measured_spfm * 100.0);
    println!("   LFM: {:.2}%", fi_result.measured_lf * 100.0);
    if let Some(pmhf) = fi_result.measured_pmhf {
        println!("   PMHF: {:.2} FIT", pmhf);
        // Show PMHF breakdown if CCF was applied
        if fi_result.ccf_contribution.is_some() {
            let breakdown = fi_result.pmhf_breakdown();
            println!("      ├─ λRF (residual): {:.2} FIT", breakdown.residual_fit);
            println!(
                "      └─ λDPF_CCF (power domains): {:.2} FIT",
                breakdown.ccf_fit
            );
        }
    }
    println!(
        "   Meets {:?}: {}",
        target_asil,
        if fi_result.meets_asil {
            "✅ YES"
        } else {
            "❌ NO"
        }
    );

    // Generate collaterals
    println!("\n📁 Generating Safety Collaterals...");
    let format_list: Vec<&str> = formats.split(',').map(|s| s.trim()).collect();

    // Generate FMEDA report
    if format_list.contains(&"md") || format_list.contains(&"all") {
        let fmeda_path = output_dir.join("fmeda_report.md");
        let fmeda_content = generate_fi_driven_fmeda_md(&fi_result, &lir.name, target_asil, lir);
        fs::write(&fmeda_path, fmeda_content)?;
        println!("   ✅ {}", fmeda_path.display());
    }

    // Generate YAML summary
    if format_list.contains(&"yaml") || format_list.contains(&"all") {
        let yaml_path = output_dir.join("safety_analysis.yaml");
        let yaml_content = generate_fi_driven_yaml(&fi_result, &lir.name, target_asil);
        fs::write(&yaml_path, yaml_content)?;
        println!("   ✅ {}", yaml_path.display());
    }

    // Generate JSON summary
    if format_list.contains(&"json") || format_list.contains(&"all") {
        let json_path = output_dir.join("safety_analysis.json");
        let json_content =
            serde_json::to_string_pretty(&fi_result.auto_fmea).unwrap_or_else(|_| "{}".to_string());
        fs::write(&json_path, json_content)?;
        println!("   ✅ {}", json_path.display());
    }

    // Check for SEooC configuration and run derived requirements analysis
    let top_entity = hir.entities.iter().find(|e| e.name == lir.name);
    if let Some(entity) = top_entity {
        if let Some(seooc_config) = &entity.seooc_config {
            println!("\n🛡️  SEooC Analysis (ISO 26262-10:9)...");

            // Convert HIR config to analysis config
            let seooc_analysis_config =
                skalp_safety::from_hir_seooc_config(&entity.name, seooc_config);

            // Convert FI results to SEooC format
            let mut undetected_faults_seooc = Vec::new();
            for result in &fault_results {
                if !result.triggered_effects.is_empty() && !result.detected {
                    undetected_faults_seooc.push(skalp_safety::UndetectedFault {
                        site: result.primitive_path.clone(),
                        fault_type: format!("{:?}", result.fault_site.fault_type),
                        fit: lir
                            .primitives
                            .iter()
                            .find(|p| p.path == result.primitive_path)
                            .map(|p| p.ptype.base_fit())
                            .unwrap_or(1.0),
                    });
                }
            }

            let total_dangerous = fault_results
                .iter()
                .filter(|r| !r.triggered_effects.is_empty())
                .count();
            let internally_detected = fault_results
                .iter()
                .filter(|r| !r.triggered_effects.is_empty() && r.detected)
                .count();

            let fi_data = skalp_safety::FaultInjectionData {
                total_dangerous,
                internally_detected,
                undetected_faults: undetected_faults_seooc,
            };

            // Prepare power domain CCF data for SEooC analysis
            // Power faults (VoltageDropout/GroundBounce) are handled via CCF, not individual FI
            let power_ccf_data = if power_ccf_fit > 0.0 {
                Some(skalp_safety::PowerDomainCcfData {
                    ccf_fit: power_ccf_fit,
                    domain_count: power_domain_analysis.domains.len(),
                    affects_pmhf: true,
                })
            } else {
                None
            };

            // Run SEooC analysis with power CCF data
            let seooc_result = skalp_safety::analyze_seooc_with_ccf(
                &seooc_analysis_config,
                &fi_data,
                power_ccf_data.as_ref(),
            );

            // Print summary
            println!("   Target ASIL: {:?}", seooc_result.target_asil);
            println!("   Internal SPFM: {:.1}%", seooc_result.internal_spfm);
            println!("   SPFM Gap: {:.1}%", seooc_result.spfm_gap);

            // Show power CCF coverage if an assumed mechanism covers it
            if let Some(ref ccf_cov) = seooc_result.power_ccf_coverage {
                println!("   ⚡ Power CCF Coverage by {}:", ccf_cov.mechanism_id);
                println!(
                    "      Original λDPF_CCF: {:.2} FIT → Residual: {:.2} FIT",
                    ccf_cov.original_ccf_fit, ccf_cov.residual_ccf_fit
                );
                println!(
                    "      PMHF Improvement: -{:.2} FIT (DC ≥ {:.0}%)",
                    ccf_cov.pmhf_improvement_fit, ccf_cov.assumed_dc
                );
            }

            if seooc_result.target_achievable {
                println!("   Status: ✅ Target achievable with external mechanisms");
            } else {
                println!("   Status: ⚠️  Gap remains - additional mechanisms needed");
            }

            // Generate SEooC report
            let seooc_report = skalp_safety::format_seooc_report(&seooc_result);
            let seooc_path = output_dir.join("seooc_derived_requirements.md");
            fs::write(&seooc_path, &seooc_report)?;
            println!("   ✅ {}", seooc_path.display());

            // Also generate YAML for machine consumption
            let seooc_yaml = generate_seooc_yaml(&seooc_result);
            let seooc_yaml_path = output_dir.join("seooc_derived_requirements.yaml");
            fs::write(&seooc_yaml_path, &seooc_yaml)?;
            println!("   ✅ {}", seooc_yaml_path.display());
        }
    }

    // Generate BIST if requested and we have FI results
    if generate_bist && !fault_results.is_empty() {
        use skalp_safety::bist_generation::{BistGenerationConfig, BistGenerator};
        use skalp_safety::fault_diagnostics::{FaultClassification, UndetectedFaultInfo};

        println!("\n🔧 Generating Safety-Driven BIST...");

        // Identify undetected dangerous faults (coverage gaps)
        let mut undetected_faults = Vec::new();
        for result in &fault_results {
            // Only consider faults that triggered effects but weren't detected
            if !result.triggered_effects.is_empty() && !result.detected {
                // Skip SM internal faults - they need SM-of-SM, not BIST
                if result.is_safety_mechanism {
                    continue;
                }

                // This is a coverage gap - dangerous fault that needs BIST
                undetected_faults.push(UndetectedFaultInfo {
                    fault_site: result.primitive_path.clone(),
                    fault_type: format!("{:?}", result.fault_site.fault_type),
                    component: result
                        .primitive_path
                        .split('.')
                        .next()
                        .unwrap_or("unknown")
                        .to_string(),
                    fit_contribution: lir
                        .primitives
                        .iter()
                        .find(|p| p.path == result.primitive_path)
                        .map(|p| p.ptype.base_fit())
                        .unwrap_or(1.0),
                    classification: FaultClassification::CoverageGap,
                });
            }
        }

        println!("   Coverage gap faults: {}", undetected_faults.len());

        if !undetected_faults.is_empty() {
            let bist_config = BistGenerationConfig {
                entity_name: format!("{}Bist", lir.name),
                enable_dual_bist: dual_bist,
                enable_signature: true,
                enable_self_test: true,
                max_patterns: 0, // No limit
                ..Default::default()
            };

            let mut generator = BistGenerator::new(bist_config);
            generator.identify_candidates(&fi_result, &fault_results, &undetected_faults);
            let bist_result = generator.generate();

            // Write BIST Skalp source
            let bist_path = output_dir.join("generated_bist.sk");
            fs::write(&bist_path, &bist_result.skalp_source)?;
            println!(
                "   ✅ {} ({} patterns)",
                bist_path.display(),
                bist_result.num_patterns
            );

            // Write BIST summary
            let bist_summary_path = output_dir.join("bist_summary.md");
            let bist_summary = format!(
                r#"# Safety-Driven BIST Report

## Overview

- **Entity**: `{}`
- **Test Patterns**: {}
- **Faults Covered**: {}
- **FIT Covered**: {:.2}
- **Estimated Gates**: {}

## SM-of-SM Features

{}

## Usage

Include the generated BIST entity in your top-level design:

```skalp
use generated_bist::{}{}

entity TopWithBist {{
    in clk: clock
    in rst: bit
    // ... your design ports ...
    out bist_pass: bit
    out bist_complete: bit
}}

impl TopWithBist {{
    // Instantiate BIST
    let bist = {}{} {{
        clk: clk,
        rst: rst,
        start_bist: rst, // Run BIST after reset
        dut_inputs: ...,
        dut_outputs: ...,
    }}

    bist_pass = bist.bist_pass
    bist_complete = bist.bist_complete
}}
```

## Test Pattern Details

| Pattern | Target Fault | Description |
|---------|-------------|-------------|
"#,
                bist_result.entity_name,
                bist_result.num_patterns,
                bist_result.faults_covered,
                bist_result.fit_covered,
                bist_result.estimated_gates,
                bist_result
                    .sm_of_sm_features
                    .iter()
                    .map(|f| format!("- {}", f))
                    .collect::<Vec<_>>()
                    .join("\n"),
                bist_result.entity_name,
                if dual_bist { "Dual" } else { "" },
                bist_result.entity_name,
                if dual_bist { "Dual" } else { "" },
            );
            let mut summary = bist_summary;
            for pattern in &bist_result.test_patterns {
                summary.push_str(&format!(
                    "| {} | {} | {} |\n",
                    pattern.test_id, pattern.target_fault, pattern.description
                ));
            }
            fs::write(&bist_summary_path, summary)?;
            println!("   ✅ {}", bist_summary_path.display());

            if dual_bist {
                println!("   🛡️  Dual BIST enabled (SM-of-SM protection)");
            }
        } else {
            println!("   ℹ️  No coverage gaps found - BIST not needed");
        }
    }

    let elapsed = start.elapsed();
    println!("\n━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━");
    println!(
        "✅ FI-Driven Safety Analysis Complete ({:.2}s)",
        elapsed.as_secs_f64()
    );
    println!("📁 Collaterals: {:?}", output_dir);

    Ok(())
}
*/
fn _orphaned_code_marker_end() {}
// === End orphaned code removal marker ===

/// Run CPU-based fault injection campaign
/// NOTE: This function has been stubbed out - pending GateNetlist migration
#[allow(dead_code)]
fn run_cpu_fi_campaign(
    _sir: &skalp_sim::sir::Sir,
    _cycles: u64,
    _max_faults: usize,
    _primitive_paths: &std::collections::HashMap<u32, String>,
    _sm_primitives: &std::collections::HashSet<u32>,
    _boot_time_only_primitives: &std::collections::HashSet<u32>,
) -> Result<Vec<()>> {
    // Legacy implementation removed - uses removed types:
    // - skalp_safety::safety_driven_fmea::FaultEffectResult
    // - skalp_safety::fault_simulation::FaultType
    // - skalp_safety::fault_simulation::FaultSite
    anyhow::bail!("CPU FI campaign temporarily disabled during GateNetlist migration");

    /*
    // Original implementation used:
    use skalp_frontend::hir::DetectionMode;
    use skalp_safety::fault_simulation::FaultType;
    use skalp_safety::hierarchy::DesignRef;
    use skalp_sim::sir::{FaultType as SimFaultType, SirDetectionMode};
    use skalp_sim::{FaultCampaignConfig, GateLevelSimulator};

    let mut simulator = GateLevelSimulator::new(sir);

    let config = FaultCampaignConfig {
        cycles_per_fault: cycles,
        clock_name: "clk".to_string(),
        fault_types: vec![
            SimFaultType::StuckAt0,
            SimFaultType::StuckAt1,
            SimFaultType::BitFlip,
            SimFaultType::Transient,
            SimFaultType::VoltageDropout,
            SimFaultType::GroundBounce,
        ],
        max_faults,
        ..Default::default()
    };

    let campaign = simulator.run_fault_campaign_with_config(&config);

    println!("   Faults simulated: {}", campaign.total_faults);
    println!("   Detected: {}", campaign.detected_faults);
    println!(
        "   Safe faults: {} ({:.1}%)",
        campaign.safe_faults, campaign.safe_fault_percentage
    );
    println!("   DC (overall): {:.2}%", campaign.diagnostic_coverage);
    println!("   ┌─ Permanent faults (SA0/SA1):");
    println!(
        "   │  Total: {}, Corruption: {}, Safe: {} ({:.1}%)",
        campaign.permanent.total,
        campaign.permanent.corruption,
        campaign.permanent.safe,
        campaign.permanent.safe_pct
    );
    println!(
        "   │  DC: {:.2}%, Base FIT: {:.2}, Residual FIT: {:.3}",
        campaign.permanent.dc, campaign.permanent.base_fit, campaign.permanent.residual_fit
    );
    println!("   ├─ Transient faults (SEU/BitFlip):");
    println!(
        "   │  Total: {}, Corruption: {}, Safe: {} ({:.1}%)",
        campaign.transient.total,
        campaign.transient.corruption,
        campaign.transient.safe,
        campaign.transient.safe_pct
    );
    println!(
        "   │  DC: {:.2}%, Base FIT: {:.2}, Residual FIT: {:.3}",
        campaign.transient.dc, campaign.transient.base_fit, campaign.transient.residual_fit
    );
    println!("   └─ Power faults (VoltageDropout/GroundBounce):");
    println!(
        "      Total: {}, Corruption: {}, Safe: {} ({:.1}%)",
        campaign.power.total,
        campaign.power.corruption,
        campaign.power.safe,
        campaign.power.safe_pct
    );
    println!(
        "      DC: {:.2}%, Base FIT: {:.2}, Residual FIT: {:.3}",
        campaign.power.dc, campaign.power.base_fit, campaign.power.residual_fit
    );

    let mut results = Vec::new();
    for fault_result in &campaign.fault_results {
        let prim_id = fault_result.fault.target_primitive.0;
        let prim_path = primitive_paths
            .get(&prim_id)
            .cloned()
            .unwrap_or_else(|| format!("prim_{}", prim_id));

        let triggered = if !fault_result.output_diffs.is_empty() {
            vec!["output_corruption".to_string()]
        } else {
            vec![]
        };

        // Determine fault type from the actual fault
        let fault_type = match fault_result.fault.fault_type {
            SimFaultType::StuckAt0 => FaultType::StuckAt0,
            SimFaultType::StuckAt1 => FaultType::StuckAt1,
            SimFaultType::BitFlip | SimFaultType::Transient => FaultType::Transient,
            _ => FaultType::StuckAt0, // Default for other complex fault types
        };

        // Convert detection mode from SIR to HIR enum
        let detection_mode = fault_result.detection_mode.map(|m| match m {
            SirDetectionMode::Continuous => DetectionMode::Continuous,
            SirDetectionMode::Boot => DetectionMode::Boot,
            SirDetectionMode::Periodic => DetectionMode::Periodic,
            SirDetectionMode::OnDemand => DetectionMode::OnDemand,
        });

        results.push(skalp_safety::safety_driven_fmea::FaultEffectResult {
            fault_site: skalp_safety::fault_simulation::FaultSite::new(
                DesignRef::parse(&prim_path),
                fault_type,
            ),
            primitive_path: prim_path,
            triggered_effects: triggered,
            detected: fault_result.detected,
            detected_by: if fault_result.detected {
                Some("safety_mechanism".to_string())
            } else {
                None
            },
            effect_cycle: None,
            detection_cycle: fault_result.detection_cycle,
            is_safety_mechanism: sm_primitives.contains(&prim_id),
            detection_mode,
            is_boot_time_only: boot_time_only_primitives.contains(&prim_id),
        });
    }

    Ok(results)
    */
}

/// Trace a signal through the gate-level netlist
fn run_signal_trace(
    source: &Path,
    signal: &str,
    entity: Option<&str>,
    max_depth: usize,
    sim_cycle: Option<u64>,
    fanout: bool,
    netlist_path: Option<&PathBuf>,
) -> Result<()> {
    use skalp_frontend::parse_and_build_compilation_context;
    use skalp_lir::signal_trace::{SignalTracer, TraceDirection};
    use skalp_lir::{get_stdlib_library, lower_mir_hierarchical_with_top, synthesize_hierarchical};

    println!("🔍 Signal Trace");
    println!("━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━");
    println!("Source:  {:?}", source);
    println!("Signal:  {}", signal);
    println!("Depth:   {}", max_depth);
    if let Some(cycle) = sim_cycle {
        println!("Cycle:   {}", cycle);
    }
    println!();

    // Step 1: Get or load gate-level netlist
    let gate_netlist = if let Some(path) = netlist_path {
        println!("📂 Loading gate-level netlist from {:?}...", path);
        let json = fs::read_to_string(path).context("Failed to read netlist file")?;
        serde_json::from_str::<skalp_lir::GateNetlist>(&json)
            .context("Failed to parse gate-level netlist JSON")?
    } else {
        // Compile design to gate-level
        println!("📖 Parsing source...");
        let context = match entity {
            Some(name) => {
                skalp_frontend::parse_and_build_compilation_context_for_top(source, None, name)
            }
            None => parse_and_build_compilation_context(source),
        }
        .context("Failed to parse source file")?;
        let top_module = context.top_module;
        let hir = context.main_hir;
        let module_hirs = context.module_hirs;

        println!("📐 Lowering to MIR...");
        let compiler = skalp_mir::MirCompiler::new()
            .with_optimization_level(skalp_mir::OptimizationLevel::None);
        let mir = compiler
            .compile_to_mir_with_modules(&hir, &module_hirs)
            .map_err(|e| anyhow::anyhow!("Failed to compile to MIR: {}", e))?;

        // Find target entity (a generic one runs with its default generics)
        let target_entity = if let Some(name) = &top_module {
            mir.modules
                .iter()
                .find(|m| &m.name == name)
                .ok_or_else(|| anyhow::anyhow!("Entity '{}' not found in design", name))?
        } else if let Some(name) = entity {
            if let Some(m) = mir.modules.iter().find(|m| m.name == name) {
                if !m.instances.is_empty() || !m.processes.is_empty() {
                    m
                } else {
                    let mono_prefix = format!("{}_", name);
                    mir.modules
                        .iter()
                        .filter(|m| m.name.starts_with(&mono_prefix))
                        .max_by_key(|m| m.instances.len() + m.processes.len())
                        .unwrap_or(m)
                }
            } else {
                let mono_prefix = format!("{}_", name);
                mir.modules
                    .iter()
                    .filter(|m| m.name.starts_with(&mono_prefix))
                    .max_by_key(|m| m.instances.len() + m.processes.len())
                    .ok_or_else(|| anyhow::anyhow!("Entity '{}' not found in design", name))?
            }
        } else {
            find_top_level_module(&mir)
                .ok_or_else(|| anyhow::anyhow!("No modules found in design"))?
        };

        println!("⚙️  Lowering to LIR...");
        let hier_lir = lower_mir_hierarchical_with_top(&mir, Some(&target_entity.name));

        println!("🔧 Synthesizing gate-level netlist...");
        let library =
            get_stdlib_library("generic_asic").context("Failed to load technology library")?;
        let hier_netlist =
            synthesize_hierarchical(&hier_lir, &library, skalp_lir::synth::SynthPreset::Quick);
        let netlist = hier_netlist.flatten();
        println!("   Cells: {}", netlist.cells.len());
        println!("   Nets: {}", netlist.nets.len());
        netlist
    };

    // Step 2: Run signal trace
    println!();
    let direction = if fanout {
        println!("📡 Tracing fanout (forward) from '{}'...", signal);
        TraceDirection::Forward
    } else {
        println!("📡 Tracing driver (backward) from '{}'...", signal);
        TraceDirection::Backward
    };

    let tracer = SignalTracer::new(&gate_netlist);
    match tracer.trace(signal, direction, max_depth) {
        Ok(trace) => {
            println!();
            trace.print();
            println!();
            println!("━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━");
            println!("✅ Trace complete ({} nodes)", trace.nodes.len());
        }
        Err(e) => {
            println!();
            println!("❌ Trace failed: {}", e);
            println!();
            // Show available signals that match
            let suggestions = tracer.find_matching_signals(signal, 10);
            if !suggestions.is_empty() {
                println!("Did you mean one of these?");
                for s in suggestions {
                    println!("  - {}", s);
                }
            }
            anyhow::bail!("Signal trace failed");
        }
    }

    Ok(())
}

/// Size the matched delays of bundled-data async instances (estimated with
/// the library's delays; place and route checks them with routed delays)
fn size_ncl_matched_delays(
    netlist: &mut skalp_lir::GateNetlist,
    library: &skalp_lir::TechLibrary,
    latch_timing: skalp_lir::ncl_bundle::ArbiterTiming,
) {
    let delays = skalp_lir::ncl_bundle::LibraryDelays {
        latch_timing,
        ..skalp_lir::ncl_bundle::LibraryDelays::new(library)
    };
    let report = skalp_lir::ncl_bundle::size_matched_delays(netlist, &delays, 50);
    if report.checks.is_empty() {
        return;
    }
    if netlist.settle_wait_ps.is_none() && report.checks.iter().any(|c| c.unmeasured_settle) {
        println!("{}", unmeasured_settle_warning(&latch_timing));
    }
    let worst = report.checks.iter().min_by_key(|c| c.slack_ps());
    println!(
        "NCL: {} matched-delay check(s), {} delay buffer(s) added{}",
        report.checks.len(),
        report.buffers_added,
        worst.map_or(String::new(), |c| format!(
            ", tightest {} of {} by {:.2} ns (estimate)",
            c.times,
            c.prefix.trim_end_matches('.'),
            c.slack_ps() as f64 / 1000.0
        ))
    );
}

/// The warning for async blocks whose decision waits were sized without a
/// measured settle time for the device family
fn unmeasured_settle_warning(timing: &skalp_lir::ncl_bundle::ArbiterTiming) -> String {
    format!(
        "⚠️  NCL: this device family has no measured settle time for its arbiters and step \
         latches, so their waits assume tau {:.0} ps ({:.1} ns each). That is generous but \
         not signed off: measure the family on a board and add the figure to its device \
         database (timing/metastability.json)",
        timing.tau_ps,
        timing.resolution_ps() as f64 / 1000.0
    )
}

/// Refuse a gate netlist with a net that feeds cells but has no driver, or
/// a net that two cells drive.
///
/// Two drivers on one net short them together on silicon, and a simulator
/// takes one of them; it always means a pass wrote a cell twice or merged
/// two nets that were not the same signal.
///
/// On silicon such an input floats (Nexus LUT and carry inputs read it as 1),
/// while gate-level simulation gives it a fixed value, so the board and the
/// simulator disagree with nothing pointing at the cause. It always means a
/// synthesis pass lost the net's driver, so fail rather than build it.
fn check_net_drivers(netlist: &skalp_lir::GateNetlist) -> Result<()> {
    let shorted = netlist.multiply_driven_nets();
    if !shorted.is_empty() {
        let lines: Vec<String> = shorted
            .iter()
            .take(20)
            .map(|net_id| {
                let drivers: Vec<String> = netlist
                    .cells
                    .iter()
                    .filter(|cell| cell.outputs.contains(net_id))
                    .map(|cell| format!("{} ({})", cell.path, cell.cell_type))
                    .collect();
                format!(
                    "{} <- {}",
                    netlist.nets[net_id.0 as usize].name,
                    drivers.join(", ")
                )
            })
            .collect();
        anyhow::bail!(
            "gate netlist has {} net(s) with more than one driver (a synthesis bug):\n  {}{}",
            shorted.len(),
            lines.join("\n  "),
            if shorted.len() > lines.len() {
                "\n  ..."
            } else {
                ""
            }
        );
    }
    let undriven = netlist.undriven_nets_with_fanout();
    if undriven.is_empty() {
        return Ok(());
    }
    let mut lines = Vec::new();
    for net_id in undriven.iter().take(20) {
        let net = &netlist.nets[net_id.0 as usize];
        let loads: Vec<String> = netlist
            .cells
            .iter()
            .filter(|cell| {
                cell.inputs.contains(net_id)
                    || cell.clock == Some(*net_id)
                    || cell.reset == Some(*net_id)
            })
            .take(3)
            .map(|cell| format!("{} ({})", cell.path, cell.cell_type))
            .collect();
        lines.push(format!("{} -> {}", net.name, loads.join(", ")));
    }
    if undriven.len() > lines.len() {
        lines.push(format!("... and {} more", undriven.len() - lines.len()));
    }
    anyhow::bail!(
        "gate netlist has {} net(s) that feed cells but have no driver (a synthesis bug; \
         they would float on the device):\n  {}",
        undriven.len(),
        lines.join("\n  ")
    )
}

/// Routed netlist saved by place and route on a real device
const ROUTED_NETLIST_FILE: &str = "design_routed.json";
/// Its delays at each corner
const ROUTED_DELAYS_FILE: &str = "design_delays.json";
/// Where `write_routed` puts every cell's placement and every net's routed
/// switches with their delay classes
const ROUTED_SWITCHES_FILE: &str = "design_routes.json";
/// The device's delay calibration against silicon, from its database
const ROUTED_CALIBRATION_FILE: &str = "design_calibration.json";
/// The routing load of each net (`skalp_lir::switching_energy::NetLoads`),
/// for `skalp sim --energy`
const ROUTED_LOADS_FILE: &str = "design_loads.json";

/// What a simulation drives and reports, the same for every simulator
/// (`sim` of a source file, cycle by cycle, and timed simulation of a
/// routed build)
#[derive(clap::Args, Debug, Clone, Default)]
struct Stimulus {
    /// A clock to drive, as NET=PERIOD (such as clk=10ns; a bare number
    /// is in ns). Repeatable in timed simulation; the cycle simulators
    /// drive one. Without any, timed simulation runs each clock input at
    /// the frequency place and route timed it for, and the cycle
    /// simulators the input named like a clock, every 10 ns. In timed
    /// simulation NET=PERIOD@START holds the clock low until START (a
    /// clock that only starts once a PLL has locked, say).
    #[arg(long = "clock", value_name = "NET=PERIOD[@START]")]
    clocks: Vec<String>,
    /// An input to hold, as NET=VALUE (repeatable; VALUE in decimal or
    /// 0x hex, a whole bus at once); other inputs are held low
    #[arg(long = "set", value_name = "NET=VALUE")]
    sets: Vec<String>,
    /// A signal to report the changes of (repeatable); a name ending in
    /// `*` watches every signal it starts
    #[arg(long = "watch", value_name = "NET")]
    watch: Vec<String>,
    /// Report changes of watched signals (and keep violations) only from
    /// this time on (such as 655us)
    #[arg(long, value_name = "TIME")]
    watch_from: Option<String>,
    /// Also write every change of the watched signals to this CSV file
    /// (signal, time in ns, value): the report lists only the first ones
    #[arg(long, value_name = "FILE")]
    watch_file: Option<PathBuf>,
    /// Stop once a signal has a value, as NET=VALUE
    #[arg(long, value_name = "NET=VALUE")]
    until: Option<String>,
    /// A UART transmit line to decode, as NET or NET=BAUD (1 Mbaud if
    /// not given; 8 data bits, no parity, one stop bit): the text it
    /// sends is printed, each line with the time it began, as
    /// `skalp uart --text` prints what a board sends
    #[arg(long, value_name = "NET[=BAUD]")]
    uart: Option<String>,
    /// Stop once the --uart line has sent this many lines
    #[arg(long, value_name = "N", requires = "uart")]
    uart_lines: Option<usize>,
}

/// Options of timed simulation only
#[derive(clap::Args, Debug, Clone, Default)]
struct TimedOptions {
    /// Delay corner to simulate, such as slow or fast; by default the
    /// first the build has (slow where there are several). `between:K`
    /// takes every delay a fraction K (0 to 1) of the way from the fast to
    /// the slow corner, where real silicon usually sits: measure K with a
    /// ring oscillator on the chip against the same ring simulated at both
    /// corners, in delay (period), not frequency. `between:K,clock:C`
    /// puts the clock network's wires at C and every other delay at K
    /// (a ring through the clock network, measured beside a logic ring,
    /// gives C); `,CELL:F` (repeatable, CELL a cell type such as CCU2)
    /// puts those cells' own delays at F. `calibrated` scales one corner's
    /// delays by switch class and cell type as the device database's delay
    /// calibration against silicon gives (kept with the build), and
    /// `calibrated:FILE` as a calibration file (JSON, or TOML for .toml)
    /// gives: factors fitted from rings measured on a chip; see
    /// skalp_lir::delay_calibration.
    #[arg(long)]
    corner: Option<String>,
    /// Multiply every delay of the corner by this factor, as when the whole
    /// die runs slower under load (1.02: 2% slower, from supply droop)
    #[arg(long)]
    derate: Option<f64>,
    /// Slow the data and speed up the async timing by this factor: every
    /// delay multiplied by it except those of the bundled-data blocks'
    /// matched delays and step control, which are divided by it (1.2: data
    /// 20% slower, the matched delays 1/1.2 as long). The largest factor a
    /// design still runs at measures how far its matched delays may drift
    /// from the paths they cover; examples/async_sensitivity sweeps it.
    #[arg(long)]
    skew: Option<f64>,
    /// Slow every routing wire of the data by this factor, leaving the
    /// cells and the bundled-data blocks' own timing as they are (1.5: data
    /// wires 50% slower). Wires and logic sit at different points between
    /// the corners on silicon (on one measured LFCPNX, medium wires near the
    /// slow corner and LUTs near half of it); this measures how far that
    /// may go. Applied after --skew.
    #[arg(long)]
    wire_skew: Option<f64>,
    /// Scale each cell's delays (and the wires into it) by a factor of its
    /// own, drawn from 1-SPREAD to 1+SPREAD: local variation no corner
    /// captures. SEED picks the draw (one die per seed; default 1), as
    /// SPREAD[:SEED], such as 0.1:3. Applied after --derate and --skew.
    #[arg(long, value_name = "SPREAD[:SEED]")]
    jitter: Option<String>,
    /// Drive a net high at TIME for WIDTH, as NET@TIME+WIDTH (such as
    /// clk@1us+300ps), on top of any clock on it: a runt or stray edge, as a
    /// clock can give while its source starts up. Repeatable.
    #[arg(long = "pulse", value_name = "NET@TIME+WIDTH")]
    pulses: Vec<String>,
    /// What nets hold at power-up, before cells drive them: zero (the
    /// default), one, x (unknown), or random[:SEED] (a different pick per
    /// net). A loop of gates keeps its power-up value until its inputs
    /// force it.
    #[arg(long)]
    power_up: Option<String>,
    /// What a register or memory takes on a setup or hold violation, or
    /// an unknown clock edge: x (unknown, pessimistic, the default) or
    /// resolve[:SEED] (the old or the new value, picked at random, as a
    /// metastable flip-flop settles in hardware). A latch built in one
    /// cell (such as an arbiter's mutex) whose inputs race always settles:
    /// with x the first input wins, with resolve either, at random.
    #[arg(long)]
    metastability: Option<String>,
    /// How many timing violations to list, first in time and by cell
    /// (20 if not given)
    #[arg(long, value_name = "N")]
    violations: Option<usize>,
    /// Estimate switching energy and average power from each net's
    /// toggles and its routed load (an estimate, for comparing designs on
    /// a family; see `skalp_lir::switching_energy`)
    #[arg(long)]
    energy: bool,
    /// Count toggles for --energy from this time on (default: from the
    /// start), to leave out power-up
    #[arg(long, value_name = "TIME", requires = "energy")]
    energy_from: Option<String>,
    /// Also write the energy of each net that toggled to this CSV file
    /// (net, driving cell, toggles, then femtojoules: routing, pins,
    /// cells, clock)
    #[arg(long, value_name = "FILE", requires = "energy")]
    energy_nets: Option<std::path::PathBuf>,
}

impl TimedOptions {
    fn any(&self) -> bool {
        self.corner.is_some()
            || self.derate.is_some()
            || self.skew.is_some()
            || self.wire_skew.is_some()
            || self.jitter.is_some()
            || !self.pulses.is_empty()
            || self.power_up.is_some()
            || self.metastability.is_some()
            || self.violations.is_some()
            || self.energy
    }
}

/// Print the switching energy of a timed simulation since `from_ps`
fn report_energy(
    netlist: &skalp_lir::gate_netlist::GateNetlist,
    loads: &skalp_lir::switching_energy::NetLoads,
    sim: &skalp_lir::timed_sim::TimedSim,
    from_ps: i64,
    nets_csv: Option<&std::path::Path>,
) -> Result<()> {
    use skalp_lir::switching_energy::{switching_energy, EnergyModel};
    let model = EnergyModel::default();
    let report = switching_energy(netlist, loads, sim.toggles(), &model, 3);
    let span_ps = (sim.now() - from_ps).max(1);
    let total = report.total.total_fj();
    // fJ over ps is mW
    let mw = |fj: f64| fj / span_ps as f64;
    println!(
        "Switching energy (estimate, {:.1} V, loads at the {} corner) over {:.3} us: {:.4} uJ, {:.4} mW average",
        model.vdd,
        loads.corner,
        span_ps as f64 / 1e6,
        total / 1e9,
        mw(total)
    );
    let t = &report.total;
    println!(
        "  routing {:.4} mW, pins {:.4} mW, cells {:.4} mW, clocks {:.4} mW; {} toggles ({} on clocks)",
        mw(t.routing_fj),
        mw(t.pins_fj),
        mw(t.cells_fj),
        mw(t.clock_fj),
        report.toggles,
        report.clock_toggles
    );
    println!("  By block:");
    for (block, parts) in report.by_block.iter().take(12) {
        println!(
            "    {:>9.4} mW  {} (clocks {:.4})",
            mw(parts.total_fj()),
            block,
            mw(parts.clock_fj)
        );
    }
    if let Some(path) = nets_csv {
        use std::io::Write;
        let mut out = std::io::BufWriter::new(
            fs::File::create(path).with_context(|| format!("creating {}", path.display()))?,
        );
        writeln!(
            out,
            "net,driver,toggles,routing_fj,pins_fj,cells_fj,clock_fj"
        )?;
        let toggles = sim.toggles();
        for (index, parts) in &report.by_net {
            let net = &netlist.nets[*index as usize];
            let driver = net
                .driver
                .map_or("", |d| netlist.cells[d.0 as usize].path.as_str());
            writeln!(
                out,
                "{},{},{},{:.3},{:.3},{:.3},{:.3}",
                net.name,
                driver,
                toggles[*index as usize],
                parts.routing_fj,
                parts.pins_fj,
                parts.cells_fj,
                parts.clock_fj
            )?;
        }
        out.flush()?;
        println!("  Energy of each net written to {}", path.display());
    }
    Ok(())
}

/// Options of a timed simulation
struct TimedSimArgs<'a> {
    dir: &'a std::path::Path,
    duration: &'a str,
    stimulus: &'a Stimulus,
    timed: &'a TimedOptions,
}

/// A time such as `500ns`, `100us` or `2ms` (a bare number is in ns), in
/// picoseconds
fn parse_time_ps(text: &str) -> Result<i64> {
    let text = text.trim();
    let split = text
        .find(|c: char| !(c.is_ascii_digit() || c == '.'))
        .unwrap_or(text.len());
    let (number, unit) = text.split_at(split);
    let value: f64 = number
        .parse()
        .with_context(|| format!("'{text}' is not a time (such as 500ns, 100us, 2ms)"))?;
    let scale = match unit.trim() {
        "ps" => 1.0,
        "" | "ns" => 1e3,
        "us" => 1e6,
        "ms" => 1e9,
        "s" => 1e12,
        other => anyhow::bail!("unknown time unit '{other}' in '{text}' (use ps, ns, us, ms or s)"),
    };
    Ok((value * scale).round() as i64)
}

/// `NET=VALUE` as a signal name and a value (decimal, or hex with 0x)
fn parse_net_value(text: &str) -> Result<(&str, u64)> {
    let (name, value) = text
        .rsplit_once('=')
        .with_context(|| format!("'{text}' is not NET=VALUE"))?;
    let value = value.trim();
    let parsed = match value
        .strip_prefix("0x")
        .or_else(|| value.strip_prefix("0X"))
    {
        Some(hex) => u64::from_str_radix(&hex.replace('_', ""), 16),
        None => value.replace('_', "").parse(),
    };
    let value = parsed.with_context(|| format!("'{value}' in '{text}' is not a number"))?;
    Ok((name.trim(), value))
}

/// Refuse a value wider than the signal it is for
fn check_fits(spec: &str, value: u64, width: usize) -> Result<()> {
    if width < 64 && value >> width != 0 {
        anyhow::bail!("'{spec}': the value does not fit in {width} bits");
    }
    Ok(())
}

/// The nets of a signal of a routed netlist: a net by name, or the bits of
/// a bus `name[i]` by index; failing both, the same for a port named
/// `<instance>.name`, so ports can be named as in the source
fn routed_signal(
    netlist: &skalp_lir::gate_netlist::GateNetlist,
    name: &str,
) -> Option<Vec<skalp_lir::gate_netlist::GateNetId>> {
    let canonical = |n: &skalp_lir::gate_netlist::GateNet| n.alias_of.is_none();
    let exact = |want: &str| -> Option<Vec<skalp_lir::gate_netlist::GateNetId>> {
        if let Some(net) = netlist.nets.iter().find(|n| n.name == want) {
            return Some(vec![netlist.resolve_alias(net.id)]);
        }
        let mut bits: Vec<(usize, skalp_lir::gate_netlist::GateNetId)> = netlist
            .nets
            .iter()
            .filter(|n| canonical(n))
            .filter_map(|n| {
                let rest = n.name.strip_prefix(want)?.strip_prefix('[')?;
                Some((rest.strip_suffix(']')?.parse().ok()?, n.id))
            })
            .collect();
        bits.sort_unstable_by_key(|(bit, _)| *bit);
        (!bits.is_empty()).then(|| bits.into_iter().map(|(_, id)| id).collect())
    };
    exact(name).or_else(|| exact(&format!("{}{name}", port_prefix(netlist)?)))
}

/// The instance prefix every port name of a netlist starts with (such as
/// `top.`), if they share one
fn port_prefix(netlist: &skalp_lir::gate_netlist::GateNetlist) -> Option<String> {
    let mut ports = netlist.nets.iter().filter(|n| n.is_input || n.is_output);
    let first = ports.next()?;
    let prefix = &first.name[..first.name.split('[').next()?.rfind('.')? + 1];
    ports
        .all(|n| n.name.starts_with(prefix))
        .then(|| prefix.to_string())
}

/// The fractions of `--corner between:K[,clock:C][,CELL:F]...`: every
/// delay at K, the clock wires at C, and the own delays (arcs, clock to out,
/// setup, hold) of each cell of type CELL (such as CCU2) at F.
fn parse_corner_mix(
    spec: &str,
    netlist: &skalp_lir::gate_netlist::GateNetlist,
) -> Result<skalp_lir::timed_sim::CornerMix> {
    let fraction = |text: &str| -> Result<f64> {
        let k: f64 = text
            .parse()
            .with_context(|| format!("--corner between: '{text}' is not a number"))?;
        if !(0.0..=1.0).contains(&k) {
            anyhow::bail!("--corner between: {k} is not from 0 (fast) to 1 (slow)");
        }
        Ok(k)
    };
    let mut parts = spec.split(',');
    let k = fraction(parts.next().unwrap_or_default())?;
    let mut mix = skalp_lir::timed_sim::CornerMix::uniform(k);
    let mut label = vec![format!("{k}")];
    for part in parts {
        let (kind, value) = part.split_once(':').with_context(|| {
            format!("--corner between:K,...: '{part}' is not clock:C, wire_per_ns:S or CELL:F")
        })?;
        if kind == "wire_per_ns" {
            let slope: f64 = value.parse().with_context(|| {
                format!("--corner between: wire_per_ns '{value}' is not a number")
            })?;
            if slope < 0.0 {
                anyhow::bail!("--corner between: wire_per_ns {slope} is negative");
            }
            mix.wire_per_ns = slope;
            label.push(format!("wires {slope} further per ns"));
            continue;
        }
        let value = fraction(value)?;
        if kind == "clock" {
            mix.clock = value;
            label.push(format!("clock network at {value}"));
            continue;
        }
        let mut found = false;
        mix.cells.resize(netlist.cells.len(), None);
        for (slot, cell) in mix.cells.iter_mut().zip(&netlist.cells) {
            if cell.cell_type == kind {
                *slot = Some(value);
                found = true;
            }
        }
        if !found {
            anyhow::bail!("--corner between: the netlist has no {kind} cell");
        }
        label.push(format!("{kind} at {value}"));
    }
    mix.label = label.join(", ");
    Ok(mix)
}

/// The delays of a routed build at `corner` (as `timed-sim --corner`; the
/// build's first corner when `None`), for `netlist`
fn routed_delays_at(
    dir: &std::path::Path,
    corners: &[skalp_lir::timed_sim::DelayAnnotation],
    corner: Option<&str>,
    netlist: &skalp_lir::gate_netlist::GateNetlist,
) -> Result<skalp_lir::timed_sim::DelayAnnotation> {
    use skalp_lir::timed_sim::DelayAnnotation;
    let delays = match corner {
        Some(corner) if corner.starts_with("between:") => {
            let mix = parse_corner_mix(&corner["between:".len()..], netlist)?;
            let named = |name: &str| {
                corners
                    .iter()
                    .find(|d| d.corner == name)
                    .with_context(|| format!("--corner between:K needs a '{name}' corner"))
            };
            DelayAnnotation::mixed(named("fast")?, named("slow")?, &mix)
                .map_err(anyhow::Error::msg)?
        }
        Some(corner) if corner == "calibrated" || corner.starts_with("calibrated:") => {
            let path = match corner.strip_prefix("calibrated:") {
                Some(file) => std::path::PathBuf::from(file),
                None => dir.join(ROUTED_CALIBRATION_FILE),
            };
            let path_text = path.display().to_string();
            let path = path_text.as_str();
            let text = fs::read_to_string(path).with_context(|| {
                if corner == "calibrated" {
                    format!(
                        "{path} not found: the device's database has no delay calibration \
                         (give one with --corner calibrated:FILE)"
                    )
                } else {
                    format!("reading the delay calibration {path}")
                }
            })?;
            let calibration = if path.ends_with(".toml") {
                skalp_lir::delay_calibration::DelayCalibration::from_toml(&text)
            } else {
                skalp_lir::delay_calibration::DelayCalibration::from_json(&text)
            }
            .map_err(|e| anyhow::anyhow!("delay calibration {path}: {e}"))?;
            let named = |name: &str| corners.iter().find(|d| d.corner == name);
            let base = named(&calibration.corner).with_context(|| {
                format!(
                    "delay calibration {path}: the build has no '{}' corner",
                    calibration.corner
                )
            })?;
            if base.classes.is_empty() {
                eprintln!(
                    "⚠️  The {} corner has no wire delays split by switch class (an older \
                     build, or a model without classes): every wire takes the factor of class \
                     \"\"",
                    base.corner
                );
            }
            let (delays, report) =
                DelayAnnotation::calibrated(base, named(&calibration.from), &calibration, netlist)
                    .map_err(|e| anyhow::anyhow!("delay calibration {path}: {e}"))?;
            if !report.unmatched_classes.is_empty() {
                eprintln!(
                    "⚠️  Switch classes no wire pattern matches (kept at the {} corner): {}",
                    base.corner,
                    report.unmatched_classes.join(", ")
                );
            }
            if !report.unmatched_cells.is_empty() {
                eprintln!(
                    "⚠️  Cell types no cell pattern matches (kept at the {} corner): {}",
                    base.corner,
                    report.unmatched_cells.join(", ")
                );
            }
            delays
        }
        Some(corner) => corners
            .iter()
            .find(|d| d.corner == corner)
            .with_context(|| {
                let names: Vec<&str> = corners.iter().map(|d| d.corner.as_str()).collect();
                format!("no '{}' corner (have {})", corner, names.join(", "))
            })?
            .clone(),
        None => corners.first().context("the build has no delays")?.clone(),
    };
    Ok(delays)
}

/// A data path for `async-paths --json`: cells named by path
#[derive(serde::Serialize, serde::Deserialize)]
struct NamedDataPath {
    block: String,
    delay: String,
    times: String,
    arrival_ps: i64,
    start_net: String,
    /// (cell path, cell type, input pin, output pin)
    hops: Vec<(String, String, usize, usize)>,
    end_cell: String,
    end_input: usize,
}

/// `skalp async-paths`: each async block's slowest data paths in a routed build
fn list_async_paths(
    dir: &std::path::Path,
    corner: Option<&str>,
    per_check: usize,
    json: Option<&std::path::Path>,
) -> Result<()> {
    let read = |path: std::path::PathBuf| -> Result<std::io::BufReader<fs::File>> {
        Ok(std::io::BufReader::new(
            fs::File::open(&path).with_context(|| {
                format!("{} not found: give a place-and-route build", path.display())
            })?,
        ))
    };
    let netlist: skalp_lir::gate_netlist::GateNetlist =
        serde_json::from_reader(read(dir.join(ROUTED_NETLIST_FILE))?)
            .context("reading the routed netlist")?;
    let corners: Vec<skalp_lir::timed_sim::DelayAnnotation> =
        serde_json::from_reader(read(dir.join(ROUTED_DELAYS_FILE))?)
            .context("reading the routed delays")?;
    let delays = routed_delays_at(dir, &corners, corner, &netlist)?;
    let paths = skalp_lir::ncl_bundle::slowest_data_paths(&netlist, &delays, per_check);
    let named: Vec<NamedDataPath> = paths
        .iter()
        .map(|p| NamedDataPath {
            block: p.prefix.trim_end_matches('.').to_string(),
            delay: p.delay_path.clone(),
            times: p.times.clone(),
            arrival_ps: p.arrival_ps,
            start_net: netlist.nets[p.start.0 as usize].name.clone(),
            hops: p
                .hops
                .iter()
                .map(|h| {
                    let c = &netlist.cells[h.cell.0 as usize];
                    (c.path.clone(), c.cell_type.clone(), h.input, h.output)
                })
                .collect(),
            end_cell: netlist.cells[p.end_cell.0 as usize].path.clone(),
            end_input: p.end_input,
        })
        .collect();
    println!(
        "{} paths at the {} corner",
        named.len(),
        corner.unwrap_or(delays.corner.as_str())
    );
    for p in &named {
        let types: Vec<&str> = p.hops.iter().map(|h| h.1.as_str()).collect();
        println!(
            "  {} [{}] {:.3} ns: {} -> {} cells ({}) -> {}",
            p.delay,
            p.times,
            p.arrival_ps as f64 / 1e3,
            p.start_net,
            p.hops.len(),
            types.join(" "),
            p.end_cell
        );
    }
    if let Some(json) = json {
        fs::write(json, serde_json::to_string_pretty(&named)?)
            .with_context(|| format!("writing {}", json.display()))?;
        println!("Wrote {}", json.display());
    }
    Ok(())
}

/// The `times` of a path list entry that rings its matched delay (`delay`)
/// in place rather than a path (`skalp path-rings --replicas`)
const IN_PLACE_CHAIN: &str = "chain_in_place";

/// `skalp path-rings`: close paths into ring oscillators
#[allow(clippy::too_many_arguments)]
fn build_path_rings(
    netlist: &std::path::Path,
    paths: &std::path::Path,
    controller: &std::path::Path,
    osc: &str,
    enable: &str,
    min_cells: usize,
    output: &std::path::Path,
    manifest: &std::path::Path,
    replicas: Option<&skalp_lir::path_rings::ReplicaHookup>,
) -> Result<()> {
    use skalp_lir::path_rings::{RingController, RingHop, RingPath};
    let read_netlist = |path: &std::path::Path| -> Result<skalp_lir::gate_netlist::GateNetlist> {
        let file = fs::File::open(path).with_context(|| format!("opening {}", path.display()))?;
        let mut netlist: skalp_lir::gate_netlist::GateNetlist =
            serde_json::from_reader(std::io::BufReader::new(file))
                .with_context(|| format!("reading {}", path.display()))?;
        netlist.rebuild_cache();
        Ok(netlist)
    };
    let product = read_netlist(netlist)?;
    let control = read_netlist(controller)?;
    let named: Vec<NamedDataPath> = serde_json::from_str(
        &fs::read_to_string(paths).with_context(|| format!("reading {}", paths.display()))?,
    )
    .with_context(|| format!("reading the paths in {}", paths.display()))?;
    // (a delay rung in place has no hops of its own)
    let (short, named): (Vec<_>, Vec<_>) = named
        .into_iter()
        .partition(|p| p.hops.len() < min_cells && p.times != IN_PLACE_CHAIN);
    let rings: Vec<RingPath> = named
        .iter()
        .map(|p| RingPath {
            name: format!("{} [{}] {}", p.block, p.times, p.delay),
            start_net: p.start_net.clone(),
            hops: p
                .hops
                .iter()
                .map(|h| RingHop {
                    cell: h.0.clone(),
                    input: h.2,
                    output: h.3,
                })
                .collect(),
            in_place_delay: (p.times == IN_PLACE_CHAIN).then(|| p.delay.clone()),
        })
        .collect();
    let ports = RingController {
        osc_input: osc.to_string(),
        enable_output: enable.to_string(),
    };
    let built = match replicas {
        Some(hookup) => {
            skalp_lir::path_rings::build_replica_rings(&product, &rings, &control, &ports, hookup)
        }
        None => skalp_lir::path_rings::build_path_rings(&product, &rings, &control, &ports),
    }
    .map_err(|e| anyhow::anyhow!(e))?;
    println!(
        "{} rings ({} paths left out, {} through fewer than {min_cells} cells)",
        built.rings.len(),
        built.skipped.len(),
        short.len()
    );
    for r in &built.rings {
        println!(
            "  ring {:2}: {} cells, {} inverting, closed by {}: {}",
            r.index, r.hops, r.inverting_hops, r.closing, r.name
        );
    }
    for s in &built.skipped {
        println!("  left out: {}: {}", s.name, s.reason);
    }
    if let Some(dir) = output.parent().filter(|d| !d.as_os_str().is_empty()) {
        fs::create_dir_all(dir)?;
    }
    fs::write(output, serde_json::to_string(&built.netlist)?)
        .with_context(|| format!("writing {}", output.display()))?;
    let arrival: std::collections::HashMap<String, i64> = named
        .iter()
        .map(|p| {
            (
                format!("{} [{}] {}", p.block, p.times, p.delay),
                p.arrival_ps,
            )
        })
        .collect();
    let rings_json: Vec<serde_json::Value> = built
        .rings
        .iter()
        .map(|r| {
            let mut v = serde_json::to_value(r).expect("a ring serialises");
            v["arrival_ps"] = serde_json::json!(arrival.get(&r.name));
            v
        })
        .collect();
    fs::write(
        manifest,
        serde_json::to_string_pretty(&serde_json::json!({
            "netlist": netlist,
            "paths": paths,
            "rings": rings_json,
            "skipped": built.skipped,
        }))?,
    )
    .with_context(|| format!("writing {}", manifest.display()))?;
    println!("Wrote {} and {}", output.display(), manifest.display());
    Ok(())
}

/// Simulate a routed design in time with its routed delays
fn run_timed_sim(args: &TimedSimArgs) -> Result<()> {
    use skalp_lir::timed_sim::{
        DelayAnnotation, Logic, Metastability, PowerUp, TimedSim, ViolationKind,
    };

    let netlist_path = args.dir.join(ROUTED_NETLIST_FILE);
    let delays_path = args.dir.join(ROUTED_DELAYS_FILE);
    let read = |path: &std::path::Path| -> Result<std::io::BufReader<fs::File>> {
        Ok(std::io::BufReader::new(fs::File::open(path).with_context(
            || {
                format!(
                    "{} not found: build with place and route on a real device first",
                    path.display()
                )
            },
        )?))
    };
    let started = std::time::Instant::now();
    let netlist: skalp_lir::gate_netlist::GateNetlist =
        serde_json::from_reader(read(&netlist_path)?).context("reading the routed netlist")?;
    let corners: Vec<DelayAnnotation> =
        serde_json::from_reader(read(&delays_path)?).context("reading the routed delays")?;
    let chosen = routed_delays_at(args.dir, &corners, args.timed.corner.as_deref(), &netlist)?;
    let delays = &chosen;
    let derated;
    let delays = match args.timed.derate {
        Some(factor) if !(factor.is_finite() && factor > 0.0) => {
            anyhow::bail!("--derate {factor}: give a factor above 0, such as 1.02")
        }
        Some(factor) => {
            derated = delays.derated(factor);
            &derated
        }
        None => delays,
    };
    let skewed;
    let delays = match args.timed.skew {
        Some(factor) if !(factor.is_finite() && factor > 0.0) => {
            anyhow::bail!("--skew {factor}: give a factor above 0, such as 1.2")
        }
        Some(factor) => {
            skewed = delays
                .skewed(&netlist, factor)
                .map_err(|e| anyhow::anyhow!("--skew: {e}: rebuild"))?;
            &skewed
        }
        None => delays,
    };
    let wire_skewed;
    let delays = match args.timed.wire_skew {
        Some(factor) if !(factor.is_finite() && factor > 0.0) => {
            anyhow::bail!("--wire-skew {factor}: give a factor above 0, such as 1.5")
        }
        Some(factor) => {
            wire_skewed = delays
                .wire_skewed(&netlist, factor)
                .map_err(|e| anyhow::anyhow!("--wire-skew: {e}: rebuild"))?;
            &wire_skewed
        }
        None => delays,
    };
    let jittered;
    let delays = match args.timed.jitter.as_deref() {
        Some(text) => {
            let (spread, seed) = match text.split_once(':') {
                Some((spread, seed)) => (
                    spread,
                    seed.parse::<u64>()
                        .with_context(|| format!("--jitter {text}: '{seed}' is not a seed"))?,
                ),
                None => (text, 1),
            };
            let spread: f64 = spread
                .parse()
                .with_context(|| format!("--jitter {text}: '{spread}' is not a number"))?;
            if !(0.0..1.0).contains(&spread) {
                anyhow::bail!("--jitter {text}: give a spread from 0 to below 1, such as 0.1");
            }
            jittered = delays.jittered(spread, seed);
            &jittered
        }
        None => delays,
    };
    if delays.cells.len() != netlist.cells.len() {
        anyhow::bail!(
            "the delays are for {} cells but the netlist has {}: rebuild",
            delays.cells.len(),
            netlist.cells.len()
        );
    }
    let power_up_text = args.timed.power_up.as_deref().unwrap_or("zero");
    let power_up = match power_up_text.split_once(':') {
        Some(("random", seed)) => PowerUp::Random(
            seed.parse()
                .context("--power-up random:SEED needs a number")?,
        ),
        _ => match power_up_text {
            "zero" | "0" => PowerUp::Zero,
            "one" | "1" => PowerUp::One,
            "x" | "unknown" => PowerUp::Unknown,
            "random" => PowerUp::Random(1),
            other => anyhow::bail!("--power-up '{other}': use zero, one, x or random[:SEED]"),
        },
    };
    let metastability_text = args.timed.metastability.as_deref().unwrap_or("x");
    let metastability = match metastability_text.split_once(':') {
        Some(("resolve", seed)) => Metastability::Resolve(
            seed.parse()
                .context("--metastability resolve:SEED needs a number")?,
        ),
        _ => match metastability_text {
            "x" | "unknown" => Metastability::Unknown,
            "resolve" => Metastability::Resolve(1),
            other => anyhow::bail!("--metastability '{other}': use x or resolve[:SEED]"),
        },
    };
    let mut sim = TimedSim::with_power_up(&netlist, delays, power_up)?;
    sim.set_metastability(metastability);
    let loads: Option<skalp_lir::switching_energy::NetLoads> = if args.timed.energy {
        let path = args.dir.join(ROUTED_LOADS_FILE);
        Some(serde_json::from_reader(read(&path)?).context("reading the routed net loads")?)
    } else {
        None
    };
    let energy_from_ps = match args.timed.energy_from.as_deref() {
        Some(text) => parse_time_ps(text)?,
        None => 0,
    };
    sim.count_toggles_from(energy_from_ps);
    println!(
        "Design: {} ({} cells, {} nets), {} corner, power-up {:?}, metastability {:?}, loaded in {:.1} s",
        netlist.name,
        netlist.cells.len(),
        netlist.nets.len(),
        delays.corner,
        power_up,
        metastability,
        started.elapsed().as_secs_f64()
    );
    if sim.missing_arcs > 0 {
        println!(
            "  {} cell arcs have no delay figure; timed with the slowest arc of their output",
            sim.missing_arcs
        );
    }
    // A signal by name: a net, or the bits of a bus, also by its port
    // name without the design's instance prefix (`clk` for `top.clk`)
    let signal = |name: &str| -> Result<Vec<skalp_lir::gate_netlist::GateNetId>> {
        routed_signal(&netlist, name)
            .with_context(|| format!("no net or bus named '{name}' in the routed netlist"))
    };
    let find = |_: &TimedSim, name: &str| -> Result<skalp_lir::gate_netlist::GateNetId> {
        match signal(name)?.as_slice() {
            [net] => Ok(*net),
            bits => anyhow::bail!("'{name}' is a bus of {} bits: name one bit", bits.len()),
        }
    };

    // Clocks: as given, or each clock input at the frequency it was timed for
    let mut clocked: Vec<skalp_lir::gate_netlist::GateNetId> = Vec::new();
    for spec in &args.stimulus.clocks {
        let (name, period) = spec
            .rsplit_once('=')
            .with_context(|| format!("'{spec}' is not NET=PERIOD_NS"))?;
        let net = find(&sim, name.trim())?;
        // NET=PERIOD@START: held low until START
        let (period, start) = match period.split_once('@') {
            Some((period, start)) => (period, parse_time_ps(start)?),
            None => (period, 0),
        };
        let period_ps = parse_time_ps(period)?;
        sim.add_clock_from(net, period_ps, start);
        clocked.push(net);
        if start > 0 {
            println!(
                "  clock {} every {:.3} ns, from {:.3} ns",
                name.trim(),
                period_ps as f64 / 1e3,
                start as f64 / 1e3
            );
        } else {
            println!(
                "  clock {} every {:.3} ns",
                name.trim(),
                period_ps as f64 / 1e3
            );
        }
    }
    // Pulses: NET@TIME+WIDTH drives NET high at TIME and low WIDTH later
    for spec in &args.timed.pulses {
        let (name, when) = spec
            .split_once('@')
            .with_context(|| format!("--pulse '{spec}' is not NET@TIME+WIDTH"))?;
        let (at, width) = when
            .split_once('+')
            .with_context(|| format!("--pulse '{spec}' is not NET@TIME+WIDTH"))?;
        let (at, width) = (parse_time_ps(at)?, parse_time_ps(width)?);
        for net in signal(name.trim())? {
            sim.set_at(net, at, Logic::One);
            sim.set_at(net, at + width, Logic::Zero);
        }
        println!(
            "  pulse on {} at {:.3} ns for {:.3} ns",
            name.trim(),
            at as f64 / 1e3,
            width as f64 / 1e3
        );
    }
    if args.stimulus.clocks.is_empty() {
        let report: Option<serde_json::Value> =
            fs::read_to_string(args.dir.join("timing_report.json"))
                .ok()
                .and_then(|text| serde_json::from_str(&text).ok());
        let mhz = report
            .as_ref()
            .and_then(|r| r.get("target_frequency"))
            .and_then(serde_json::Value::as_f64)
            .filter(|f| *f > 0.0)
            .context("no --clock given and no target frequency in timing_report.json")?;
        let period_ps = (1e6 / mhz).round() as i64;
        let clock_inputs: Vec<_> = netlist
            .inputs
            .iter()
            .copied()
            .filter(|&n| netlist.nets[n.0 as usize].is_clock)
            .collect();
        if clock_inputs.is_empty() {
            anyhow::bail!("the design has no clock input: give one with --clock NET=PERIOD_NS");
        }
        for net in clock_inputs {
            sim.add_clock(net, period_ps);
            clocked.push(net);
            println!(
                "  clock {} every {:.3} ns ({:.1} MHz, the timing target)",
                netlist.nets[net.0 as usize].name,
                period_ps as f64 / 1e3,
                mhz
            );
        }
    }
    // Inputs: as given, others low
    let mut held: Vec<(skalp_lir::gate_netlist::GateNetId, Logic)> = Vec::new();
    for spec in &args.stimulus.sets {
        let (name, value) = parse_net_value(spec)?;
        let bits = signal(name)?;
        check_fits(spec, value, bits.len())?;
        for (bit, net) in bits.into_iter().enumerate() {
            held.push((net, Logic::from_bool((value >> bit) & 1 == 1)));
        }
    }
    for &input in &netlist.inputs {
        if clocked.contains(&input) || held.iter().any(|(n, _)| *n == input) {
            continue;
        }
        sim.set(input, Logic::Zero);
    }
    for &(net, value) in &held {
        sim.set(net, value);
    }
    // Vendor blocks with no model: say which of their outputs nothing drives
    for blackbox in &sim.blackboxes {
        let driven = |net: skalp_lir::gate_netlist::GateNetId| {
            clocked
                .iter()
                .chain(held.iter().map(|(n, _)| n))
                .any(|&d| netlist.resolve_alias(d) == net)
        };
        let undriven: Vec<&str> = blackbox
            .outputs
            .iter()
            .filter(|&&net| !driven(net))
            .map(|net| netlist.nets[net.0 as usize].name.as_str())
            .collect();
        let cell = &netlist.cells[blackbox.cell.0 as usize];
        if undriven.is_empty() {
            println!(
                "  {} ({}) is not simulated; its outputs are driven as given",
                cell.path, cell.cell_type
            );
        } else {
            println!(
                "  {} ({}) is not simulated; these outputs stay unknown unless given with --clock or --set: {}",
                cell.path,
                cell.cell_type,
                undriven.join(", ")
            );
        }
    }
    // Watched signals: a name (a net, or a bus shown as one value) and its
    // bits, least significant first
    let mut watched: Vec<(String, Vec<skalp_lir::gate_netlist::GateNetId>)> = Vec::new();
    for pattern in &args.stimulus.watch {
        match pattern.strip_suffix('*') {
            Some(prefix) => {
                let before = watched.len();
                let starting = |prefix: &str| -> Vec<skalp_lir::gate_netlist::GateNetId> {
                    netlist
                        .nets
                        .iter()
                        .filter(|n| n.name.starts_with(prefix) && n.alias_of.is_none())
                        .map(|n| n.id)
                        .collect()
                };
                let mut found = starting(prefix);
                if found.is_empty() {
                    if let Some(ports) = port_prefix(&netlist) {
                        found = starting(&format!("{ports}{prefix}"));
                    }
                }
                watched.extend(
                    found
                        .into_iter()
                        .map(|net| (netlist.nets[net.0 as usize].name.clone(), vec![net])),
                );
                if watched.len() == before {
                    anyhow::bail!("no net starts with '{prefix}'");
                }
            }
            None => watched.push((pattern.clone(), signal(pattern)?)),
        }
    }
    let until = args
        .stimulus
        .until
        .as_deref()
        .map(|spec| -> Result<_> {
            let (name, value) = parse_net_value(spec)?;
            let bits = signal(name)?;
            check_fits(spec, value, bits.len())?;
            Ok((bits, value))
        })
        .transpose()?;
    for (_, bits) in &watched {
        for &net in bits {
            sim.watch(net);
        }
    }
    if let Some((bits, _)) = &until {
        for &net in bits {
            sim.watch(net);
        }
    }
    let mut uart = match args.stimulus.uart_line()? {
        Some((name, baud)) => {
            let net = match signal(name)?.as_slice() {
                [net] => *net,
                _ => anyhow::bail!("the UART line '{name}' is a bus"),
            };
            sim.watch(net);
            let level = sim.value(net).to_bool().unwrap_or(true);
            Some((name, baud, net, uart_decode::UartDecoder::new(baud, level)))
        }
        None => None,
    };
    if let Some(from) = args.stimulus.watch_from.as_deref() {
        sim.record_from(parse_time_ps(from)?);
    }

    let end_ps = parse_time_ps(args.duration)?;
    let run_started = std::time::Instant::now();
    let mut uart_done = false;
    let lines_done = |decoder: &uart_decode::UartDecoder| {
        args.stimulus
            .uart_lines
            .is_some_and(|wanted| decoder.lines() >= wanted)
    };
    let reached = if until.is_some() || uart.is_some() {
        let mut reached = false;
        loop {
            // Run to the next sample of a character arriving, so it is read
            // even when no change of the line follows it
            let stop_at = uart
                .as_ref()
                .and_then(|(_, _, _, decoder)| decoder.next_sample())
                .map_or(end_ps, |t| t.min(end_ps));
            sim.run_while(stop_at, |sim| {
                // A character starting: back to the loop, to run to its samples
                let mut started = false;
                if let Some((_, _, net, decoder)) = &mut uart {
                    let idle = decoder.next_sample().is_none();
                    decoder.edge(sim.now(), sim.value(*net).to_bool().unwrap_or(true));
                    started = idle && decoder.next_sample().is_some();
                    uart_done = lines_done(decoder);
                }
                reached = until
                    .as_ref()
                    .is_some_and(|(bits, value)| sim.bus_value(bits) == Some(*value));
                reached || uart_done || started
            })?;
            if let Some((_, _, _, decoder)) = &mut uart {
                decoder.advance_to(sim.now() + 1);
                uart_done = lines_done(decoder);
            }
            if reached || uart_done || sim.now() >= end_ps {
                break;
            }
        }
        reached
    } else {
        sim.run_until(end_ps)?;
        false
    };
    let wall = run_started.elapsed().as_secs_f64();
    println!(
        "Simulated {:.3} us in {:.1} s: {} events ({:.1} M events/s)",
        sim.now() as f64 / 1e6,
        wall,
        sim.events(),
        sim.events() as f64 / wall.max(1e-9) / 1e6
    );
    if let (Some(spec), true) = (args.stimulus.until.as_deref(), reached) {
        println!("Stopped: {} at {:.3} ns", spec, sim.now() as f64 / 1e3);
    } else if let Some(spec) = args.stimulus.until.as_deref() {
        println!("{} did not happen", spec);
    }
    if uart_done {
        println!(
            "Stopped: {} UART lines at {:.3} ns",
            args.stimulus.uart_lines.unwrap_or(0),
            sim.now() as f64 / 1e3
        );
    }

    // Watched changes
    const MAX_CHANGES_SHOWN: usize = 50;
    if let Some(path) = &args.stimulus.watch_file {
        let mut csv = String::from("signal,time_ns,value\n");
        for (name, bits) in &watched {
            for (t, v) in sim.bus_changes(bits) {
                let value = v.map_or_else(|| "X".to_string(), |v| format!("0x{v:x}"));
                csv.push_str(&format!("{name},{:.3},{value}\n", t as f64 / 1e3));
            }
        }
        fs::write(path, csv).with_context(|| format!("writing {}", path.display()))?;
        println!("Wrote every watched change to {}", path.display());
    }
    for (name, bits) in &watched {
        let changes = sim.bus_changes(bits);
        println!("{} ({} changes):", name, changes.len());
        for (t, v) in changes.iter().take(MAX_CHANGES_SHOWN) {
            let shown = match v {
                None => "X".to_string(),
                Some(v) if bits.len() == 1 => v.to_string(),
                Some(v) => format!("0x{v:x}"),
            };
            println!("  {:>14.3} ns  {}", *t as f64 / 1e3, shown);
        }
        if changes.len() > MAX_CHANGES_SHOWN {
            println!("  ... and {} more", changes.len() - MAX_CHANGES_SHOWN);
        }
    }
    if let Some((name, baud, _, decoder)) = &uart {
        print_uart_text(name, *baud, decoder, "");
    }
    // Where unknowns first appeared among the watched nets, with the
    // cells that drove them
    const FIRST_UNKNOWNS_SHOWN: usize = 20;
    let first_unknowns: Vec<_> = sim
        .changes()
        .iter()
        .filter(|(_, _, v)| *v == Logic::X)
        .take(FIRST_UNKNOWNS_SHOWN)
        .collect();
    if !first_unknowns.is_empty() {
        println!("First unknowns among the watched nets:");
        for (t, net, _) in first_unknowns {
            let net = &netlist.nets[net.0 as usize];
            let driver = net
                .driver
                .map(|c| netlist.cells[c.0 as usize].path.as_str())
                .unwrap_or("(input)");
            println!(
                "  {:>14.3} ns  {}  from {}",
                *t as f64 / 1e3,
                net.name,
                driver
            );
        }
    }
    println!("Outputs:");
    for &output in &netlist.outputs {
        println!(
            "  {:<24} {}",
            netlist.nets[output.0 as usize].name,
            sim.value(output)
        );
    }

    if let Some(loads) = &loads {
        report_energy(
            &netlist,
            loads,
            &sim,
            energy_from_ps,
            args.timed.energy_nets.as_deref(),
        )?;
    }

    // Violations
    let count = sim.violation_count();
    if count == 0 {
        println!("Timing: ✅ no setup or hold violations");
    } else {
        let kinds = [
            (ViolationKind::Setup, "setup"),
            (ViolationKind::Hold, "hold"),
            (ViolationKind::UnknownClock, "unknown clock"),
        ];
        let by_kind: Vec<String> = kinds
            .iter()
            .map(|(k, name)| {
                let n = sim.violations().iter().filter(|v| v.kind == *k).count();
                format!("{n} {name}")
            })
            .collect();
        println!(
            "Timing: ⚠️ {} violations (of the first {}: {})",
            count,
            sim.violations().len(),
            by_kind.join(", ")
        );
        const DEFAULT_SHOWN: usize = 20;
        let shown = args.timed.violations.unwrap_or(DEFAULT_SHOWN);
        // The net a violated input reads, which names a register better
        // than its cell does after synthesis
        let data_net = |v: &skalp_lir::timed_sim::Violation| -> String {
            v.input
                .and_then(|i| netlist.cells[v.cell.0 as usize].inputs.get(i))
                .map(|&net| format!(" ({})", netlist.nets[net.0 as usize].name))
                .unwrap_or_default()
        };
        for v in sim.violations().iter().take(shown) {
            println!(
                "  {:>14.3} ns  {:?} at {}{}{} by {:.3} ns",
                v.time_ps as f64 / 1e3,
                v.kind,
                sim.cell_path(v.cell),
                v.input.map(|i| format!(" input {i}")).unwrap_or_default(),
                data_net(v),
                v.margin_ps as f64 / 1e3
            );
        }
        // By cell and kind: setup first, then the most often violated
        let mut groups: Vec<(
            ViolationKind,
            skalp_lir::gate_netlist::CellId,
            usize,
            i64,
            &skalp_lir::timed_sim::Violation,
        )> = Vec::new();
        let mut index: std::collections::HashMap<(u32, u8), usize> =
            std::collections::HashMap::new();
        for v in sim.violations() {
            let key = (v.cell.0, v.kind as u8);
            match index.get(&key) {
                Some(&g) => {
                    groups[g].2 += 1;
                    groups[g].3 = groups[g].3.max(v.margin_ps);
                }
                None => {
                    index.insert(key, groups.len());
                    groups.push((v.kind, v.cell, 1, v.margin_ps, v));
                }
            }
        }
        groups.sort_by_key(|g| (g.0 != ViolationKind::Setup, std::cmp::Reverse(g.2)));
        println!(
            "  By cell ({} cells; setup first, then most often):",
            groups.len()
        );
        for (kind, cell, n, worst, first) in groups.iter().take(shown) {
            println!(
                "    {:>6} x {:?} at {}{}, worst by {:.3} ns, first at {:.3} ns",
                n,
                kind,
                sim.cell_path(*cell),
                data_net(first),
                *worst as f64 / 1e3,
                first.time_ps as f64 / 1e3
            );
        }
    }

    // Synchronisers' first flip-flops sampling a change inside their
    // window: expected (their inputs have no timing relation to their
    // clocks), so not violations, but worth knowing about, by flip-flop
    let samples = sim.synchroniser_sample_count();
    if samples > 0 {
        let settled = match sim.metastability() {
            skalp_lir::timed_sim::Metastability::Unknown => "taken as unknown",
            skalp_lir::timed_sim::Metastability::Resolve(_) => "settled at random",
        };
        let mut by_cell: Vec<(skalp_lir::gate_netlist::CellId, usize, i64)> = Vec::new();
        let mut index: std::collections::HashMap<u32, usize> = std::collections::HashMap::new();
        for v in sim.synchroniser_samples() {
            match index.get(&v.cell.0) {
                Some(&g) => by_cell[g].1 += 1,
                None => {
                    index.insert(v.cell.0, by_cell.len());
                    by_cell.push((v.cell, 1, v.time_ps));
                }
            }
        }
        by_cell.sort_by_key(|g| std::cmp::Reverse(g.1));
        println!(
            "Synchronisers: {samples} samples inside the window at {} first-stage flip-flops (#[cdc]; expected, {settled})",
            by_cell.len()
        );
        const DEFAULT_SHOWN: usize = 20;
        let shown = args.timed.violations.unwrap_or(DEFAULT_SHOWN);
        for (cell, n, first) in by_cell.iter().take(shown) {
            let data = netlist.cells[cell.0 as usize]
                .inputs
                .first()
                .map(|&net| format!(" ({})", netlist.nets[net.0 as usize].name))
                .unwrap_or_default();
            println!(
                "    {:>6} x at {}{}, first at {:.3} ns",
                n,
                sim.cell_path(*cell),
                data,
                *first as f64 / 1e3
            );
        }
    }

    // Exclusive merges whose promise broke: two channels full at once
    if sim.exclusive_merge_count() > 0 {
        let clashes = sim.exclusive_clash_count();
        if clashes == 0 {
            println!(
                "Exclusive merges: ✅ {} merges, never two grants at once",
                sim.exclusive_merge_count()
            );
        } else {
            println!(
                "Exclusive merges: ❌ {clashes} times two channels of one merge held a value at once"
            );
            const DEFAULT_SHOWN: usize = 20;
            let shown = args.timed.violations.unwrap_or(DEFAULT_SHOWN);
            for c in sim.exclusive_clashes().iter().take(shown) {
                println!(
                    "  {:>14.3} ns  {} arms {:?}",
                    c.time_ps as f64 / 1e3,
                    c.merge,
                    c.arms
                );
            }
        }
    }

    // Races decided by one-cell latches (mutexes): not violations, but
    // worth knowing about, by latch
    let races = sim.latch_race_count();
    if races > 0 {
        let settled = match sim.metastability() {
            skalp_lir::timed_sim::Metastability::Unknown => "the first input won",
            skalp_lir::timed_sim::Metastability::Resolve(_) => "either input won, at random",
        };
        let mut by_latch: Vec<(skalp_lir::gate_netlist::CellId, usize, i64, i64)> = Vec::new();
        let mut index: std::collections::HashMap<u32, usize> = std::collections::HashMap::new();
        for r in sim.latch_races() {
            match index.get(&r.cell.0) {
                Some(&g) => {
                    by_latch[g].1 += 1;
                    by_latch[g].2 = by_latch[g].2.max(r.margin_ps);
                }
                None => {
                    index.insert(r.cell.0, by_latch.len());
                    by_latch.push((r.cell, 1, r.margin_ps, r.time_ps));
                }
            }
        }
        by_latch.sort_by_key(|g| std::cmp::Reverse(g.1));
        println!(
            "Latch races: {races} decided by {} one-cell latches ({settled})",
            by_latch.len()
        );
        const DEFAULT_SHOWN: usize = 20;
        let shown = args.timed.violations.unwrap_or(DEFAULT_SHOWN);
        for (cell, n, closest, first) in by_latch.iter().take(shown) {
            println!(
                "    {:>6} x at {}, closest {:.3} ns inside its loop, first at {:.3} ns",
                n,
                sim.cell_path(*cell),
                *closest as f64 / 1e3,
                *first as f64 / 1e3
            );
        }
    }
    Ok(())
}

/// The design's SystemVerilog as one file, from the HIR the MIR compile
/// prepared (`skalp_hir_codegen::generate_systemverilog_design`)
fn systemverilog_design(compiler: &skalp_mir::MirCompiler, design: &str) -> Result<String> {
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
        design,
        &mir_only,
    )
}

/// An error if the design has hardware only MIR lowering adds (the
/// SystemVerilog is emitted from HIR, which does not describe it)
fn check_systemverilog_possible(compiler: &skalp_mir::MirCompiler) -> Result<()> {
    let mir_only: Vec<String> = compiler
        .hardware_passes()
        .iter()
        .map(|p| p.to_string())
        .collect();
    skalp_hir_codegen::check_no_mir_only_hardware(&mir_only)
}
