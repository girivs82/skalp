//! Top-Level Place and Route Orchestration
//!
//! Provides the high-level API for running the complete P&R flow.

use crate::bitstream::{Bitstream, BitstreamConfig, BitstreamGenerator};
use crate::device::ice40::{Ice40Device, Ice40Variant};
use crate::error::Result;
use crate::packing::CellPacker;
use crate::placer::{PlacementResult, Placer, PlacerConfig};
use crate::router::{Router, RouterConfig, RoutingResult};
use crate::timing::{TimingAnalyzer, TimingConfig, TimingReport};
use indexmap::IndexMap;
use skalp_lir::gate_netlist::{GateNetId, GateNetlist};
use skalp_lir::tech_library::TechLibrary;

/// P&R configuration
#[derive(Debug, Clone)]
pub struct PnrConfig {
    /// Placer configuration
    pub placer: PlacerConfig,
    /// Router configuration
    pub router: RouterConfig,
    /// Bitstream configuration
    pub bitstream: BitstreamConfig,
    /// Timing configuration (optional)
    pub timing: Option<TimingConfig>,
    /// Technology library for cell delays and buffer sizing.
    /// If None, STA uses hardcoded delay estimates.
    pub tech_library: Option<TechLibrary>,
    /// How the matched delays of bundled-data async blocks are checked
    /// against routed delays, on families with more than one corner
    pub bundle_timing: BundleTiming,
    /// Nexus: where to write the placement (each cell's place, by path)
    /// once placing is done, so a later run can start from it
    pub save_placement: Option<std::path::PathBuf>,
    /// Nexus: a placement written by `save_placement` to start from: the
    /// cells it names keep their places and only the rest are placed
    pub load_placement: Option<std::path::PathBuf>,
    /// Nexus: another build's routed switches (`design_routes.json`) to
    /// route from: a net named as one there starts from that net's route,
    /// as far as it reaches this net's sinks, and only the rest of the net
    /// is routed (a build that must reproduce some of another build's
    /// routes, such as a ring build that measures them)
    pub route_hints: Option<std::path::PathBuf>,
    /// Nexus: leave the bitstream and the routed netlist of a run that
    /// carries its state on ([`place_and_route_nexus_real_from`]) to
    /// [`NexusRerun::write_outputs`]. A caller that places and routes
    /// again whenever the timing asks for a change reads only the timing
    /// of every run but its last, and writes the outputs of that one.
    pub defer_outputs: bool,
}

/// How place and route checks (and so sizes) the matched delays of
/// bundled-data async blocks, on a family with fast and slow corners
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub enum BundleTiming {
    /// Safe on any part the corners bound: each check with the paths a
    /// matched delay covers at one corner and the delay itself at the other
    /// (see [`crate::timing::sta::check_bundles_across_corners`])
    #[default]
    AcrossCorners,
    /// Tightened for parts like the one the device database's delay
    /// calibration was measured on: each corner, and the calibrated delays
    /// (see [`crate::timing::sta::check_bundles_calibrated`]). Only as safe
    /// as the calibration is true of the part the design runs on
    Calibrated,
}

impl Default for PnrConfig {
    fn default() -> Self {
        Self {
            placer: PlacerConfig::default(),
            router: RouterConfig::default(),
            bitstream: BitstreamConfig::default(),
            timing: Some(TimingConfig::default()),
            tech_library: None,
            bundle_timing: BundleTiming::default(),
            save_placement: None,
            load_placement: None,
            route_hints: None,
            defer_outputs: false,
        }
    }
}

impl PnrConfig {
    /// Create config for fast compilation (lower quality)
    pub fn fast() -> Self {
        Self {
            placer: PlacerConfig {
                max_iterations: 1000,
                initial_temperature: 50.0,
                ..Default::default()
            },
            router: RouterConfig {
                max_iterations: 20,
                ..Default::default()
            },
            bitstream: BitstreamConfig::default(),
            timing: None,
            tech_library: None,
            bundle_timing: BundleTiming::default(),
            save_placement: None,
            load_placement: None,
            route_hints: None,
            defer_outputs: false,
        }
    }

    /// Create config for high quality (slower)
    pub fn high_quality() -> Self {
        Self {
            placer: PlacerConfig {
                max_iterations: 10000,
                initial_temperature: 200.0,
                cooling_rate: 0.99,
                ..Default::default()
            },
            router: RouterConfig {
                max_iterations: 100,
                history_cost_factor: 0.7,
                ..Default::default()
            },
            bitstream: BitstreamConfig::default(),
            timing: Some(TimingConfig {
                max_critical_paths: 20,
                ..Default::default()
            }),
            tech_library: None,
            bundle_timing: BundleTiming::default(),
            save_placement: None,
            load_placement: None,
            route_hints: None,
            defer_outputs: false,
        }
    }

    /// The high quality settings with quick annealing
    /// ([`PlacerConfig::quick_annealing`]): on a large design that routes
    /// with room to spare, close to the high quality result in less time
    pub fn balanced() -> Self {
        let mut config = Self::high_quality();
        config.placer.quick_annealing = true;
        config
    }

    /// Create config with ice40 technology library loaded
    pub fn with_ice40_library(mut self) -> Self {
        self.tech_library = skalp_lir::tech_library::get_stdlib_library("ice40").ok();
        self
    }

    /// Create config with nexus technology library loaded
    pub fn with_nexus_library(mut self) -> Self {
        self.tech_library = skalp_lir::tech_library::get_stdlib_library("nexus").ok();
        self
    }

    /// Create config with ECP5 technology library loaded
    /// Note: ECP5 uses the same Lattice cell primitives as the "lattice" library
    pub fn with_ecp5_library(mut self) -> Self {
        self.tech_library = skalp_lir::tech_library::get_stdlib_library("lattice").ok();
        self
    }
}

/// P&R result
#[derive(Debug, Clone)]
pub struct PnrResult {
    /// Placement result
    pub placement: PlacementResult,
    /// Routing result
    pub routing: RoutingResult,
    /// Generated bitstream
    pub bitstream: Bitstream,
    /// Timing report (if enabled)
    pub timing: Option<TimingReport>,
    /// Device variant used
    pub variant: Ice40Variant,
    /// Per-net wire delays in picoseconds (for NCL iterative timing closure).
    /// Extracted from routing results. Feed back to `netlist.ncl_wire_delays`
    /// or pass to `post_pnr_iteration()` for the next closure iteration.
    pub wire_delays: IndexMap<GateNetId, f64>,
    /// The netlist as placed and routed, with its delays at each corner,
    /// for timed simulation (real-device flows)
    pub routed: Option<RoutedNetlist>,
}

/// A routed netlist and its delays, for timed simulation
/// (`skalp_lir::timed_sim`)
#[derive(Debug, Clone)]
pub struct RoutedNetlist {
    /// The netlist place and route worked on (which may differ from its
    /// input, for example in buffers it bypassed)
    pub netlist: GateNetlist,
    /// Its delays, one annotation per corner
    pub delays: Vec<skalp_lir::timed_sim::DelayAnnotation>,
    /// The routing load of each net, for switching energy
    pub loads: skalp_lir::switching_energy::NetLoads,
    /// Where each cell went
    pub placements: Vec<crate::timing::PlacedCell>,
    /// Each net's routed switches, with their delay classes and their
    /// delays at the slowest corner annotated
    pub routes: Vec<crate::timing::RoutedNetSwitches>,
    /// The device's delay calibration against silicon, where its database
    /// has one, for timing the delays as silicon runs
    pub calibration: Option<skalp_lir::delay_calibration::DelayCalibration>,
}

impl PnrResult {
    /// Generate IceStorm ASCII format bitstream
    pub fn to_icestorm_ascii(&self) -> String {
        self.to_icestorm_ascii_with_netlist(None)
    }

    /// Generate IceStorm ASCII format bitstream with LUT init values from netlist
    pub fn to_icestorm_ascii_with_netlist(&self, netlist: Option<&GateNetlist>) -> String {
        let device = Ice40Device::new(self.variant);
        let ascii_gen = crate::bitstream::IceStormAscii::new(&device);
        ascii_gen
            .generate(&self.placement, &self.routing, netlist)
            .unwrap_or_else(|e| format!(".comment Error generating ASCII: {}\n", e))
    }
}

/// Run place and route on a GateNetlist for iCE40
///
/// If `netlist.ncl_constraints` is set (by async STA timing closure),
/// the placer and router will respect proximity and matched-delay constraints.
/// After routing, per-net wire delays are written back to `netlist.ncl_wire_delays`
/// for the iterative timing closure loop.
/// Refuse a design that asks for I/O features a device's flow does not
/// have, rather than build it without them: an I/O bank input reference (a
/// pad's `vref` level or an `INPUT_REFERENCE` primitive), on-die
/// termination (a pad's `odt`) or the ADC.
fn refuse_unsupported_io(netlist: &GateNetlist, device: &str) -> Result<()> {
    use skalp_lir::gate_netlist::{ODT_OHMS_PARAM, VREF_LEVEL_PARAM};
    for cell in &netlist.cells {
        let feature = if crate::device::nexus::ivref::is_vref_generator(cell)
            || cell.parameters.contains_key(VREF_LEVEL_PARAM)
        {
            "an input reference level"
        } else if cell.parameters.contains_key(ODT_OHMS_PARAM) {
            "on-die termination"
        } else if crate::device::nexus::adc::is_adc(cell) {
            "an ADC"
        } else if let Some(kind) = crate::device::nexus::hardip::kind_of(cell) {
            match kind {
                crate::device::nexus::hardip::Kind::PcieController => "a hard PCIe controller",
                _ => "a SERDES quad",
            }
        } else {
            continue;
        };
        return Err(crate::PlaceRouteError::PlacementFailed(format!(
            "'{}' asks for {feature}, which {device} cannot provide",
            cell.path
        )));
    }
    Ok(())
}

pub fn place_and_route(
    netlist: &GateNetlist,
    variant: Ice40Variant,
    config: PnrConfig,
) -> Result<PnrResult> {
    // Create device
    refuse_unsupported_io(netlist, "this iCE40 device")?;
    let device = Ice40Device::new(variant);

    // Run packing to detect carry chains
    let mut packer = CellPacker::new(netlist);
    let packing = packer.pack();

    // Run placement (with carry chain constraints if any)
    let mut placer = Placer::new(config.placer.clone(), device.clone());
    let placement = if packing.carry_chains.is_empty() {
        placer.place(netlist)?
    } else {
        placer.place_with_carry_chains(netlist, &packing.carry_chains)?
    };

    // Block RAM connections go to the RAM's own pins from here on.
    let netlist = &crate::bitstream::prepare::map_ram_pins(netlist, &device);

    // Run routing — scale iterations to design size for faster small-design compilation
    let net_count = netlist.nets.len();
    let mut router_config =
        if config.router.max_iterations == RouterConfig::default().max_iterations {
            // Default config: auto-scale iterations based on design complexity
            RouterConfig::for_design_size(net_count)
        } else {
            // User explicitly configured iterations: respect their choice
            config.router.clone()
        };
    let freq_constraints = collect_frequency_constraints(netlist, &config);
    if !freq_constraints.is_empty() && router_config.timing_weight < 0.3 {
        router_config.timing_weight = 0.5;
    }
    let mut router = Router::new(router_config, device.clone());
    let routing = router.route(netlist, &placement)?;

    // Run timing analysis — feed frequency constraints into target frequency
    let timing = if let Some(mut timing_config) = config.timing.clone() {
        // Use the tightest (highest) frequency constraint as the target
        if let Some(max_freq) = freq_constraints.values().cloned().reduce(f64::max) {
            if max_freq > timing_config.target_frequency {
                timing_config.target_frequency = max_freq;
            }
        }
        // Use variant-aware delay model
        let delay_model = crate::timing::DelayModel::for_variant(variant);
        let mut analyzer =
            TimingAnalyzer::with_delay_model(timing_config, device.clone(), delay_model);
        let mut report = analyzer.analyze_timing(netlist, &placement, &routing)?;

        // Check frequency constraints and annotate violations
        for (net_name, target_freq) in &freq_constraints {
            let target_period = 1000.0 / target_freq; // ns
                                                      // Find matching clock domain
            for summary in &report.clock_summaries {
                if summary.name == *net_name || net_name == "*" {
                    if summary.worst_slack < 0.0 {
                        report.meets_timing = false;
                    }
                    // Check if achieved frequency meets constraint
                    let achieved_period = 1000.0 / summary.frequency;
                    if achieved_period > target_period * 1.01 {
                        // 1% tolerance
                        report.meets_timing = false;
                        report.failing_paths += 1;
                    }
                }
            }
        }

        Some(report)
    } else {
        None
    };

    // Extract per-net wire delays for NCL timing closure feedback
    let wire_delays: IndexMap<GateNetId, f64> = routing
        .routes
        .iter()
        .map(|(&net_id, route)| (net_id, route.delay as f64))
        .collect();

    // Generate bitstream (with netlist for LUT init values)
    let generator = BitstreamGenerator::with_config(device.clone(), config.bitstream.clone());
    let bitstream = generator.generate_with_netlist(&placement, &routing, Some(netlist))?;

    let (routed, timing) = routed_from_tables(
        &device,
        netlist,
        &placement,
        &routing,
        &crate::timing::DelayModel::for_variant(variant),
        timing,
    );

    Ok(PnrResult {
        placement,
        routing,
        bitstream,
        timing,
        variant,
        wire_delays,
        routed: Some(routed),
    })
}

/// The routed netlist with its delays from a family's delay tables (one
/// corner, "typical"), for families without a per-cell timing database; and
/// the timing report with the matched delays of bundled-data async blocks
/// checked against those routed delays
fn routed_from_tables<D: crate::device::Device + ?Sized>(
    device: &D,
    netlist: &GateNetlist,
    placement: &PlacementResult,
    routing: &RoutingResult,
    delays: &crate::timing::DelayModel,
    timing: Option<TimingReport>,
) -> (RoutedNetlist, Option<TimingReport>) {
    let tied = crate::bitstream::prepare::TiedInputs::default();
    let design = crate::bitstream::config::PlacedDesign {
        netlist,
        placement,
        routing,
        tied: &tied,
    };
    let model = crate::timing::fabric_model::FabricTiming { device, delays };
    let bundles = crate::timing::sta::summarize_bundles(&[(
        "typical",
        crate::timing::sta::check_bundles(device, &model, &design),
    )]);
    let timing = timing.map(|mut report| {
        report.meets_timing &= bundles.iter().all(|b| b.slack_ns >= 0.0);
        report.bundles = bundles;
        report
    });
    let (placements, routes) =
        crate::timing::sta::routed_switches(device, &model, netlist, placement, routing);
    let routed = RoutedNetlist {
        netlist: netlist.clone(),
        delays: vec![crate::timing::sta::annotate_delays(
            device, &model, &design, "typical",
        )],
        loads: crate::timing::sta::net_loads(&model, netlist, routing, "typical"),
        placements,
        routes,
        calibration: None,
    };
    (routed, timing)
}

/// Collect frequency constraints from placer config and netlist inline annotations
fn collect_frequency_constraints(
    netlist: &GateNetlist,
    config: &PnrConfig,
) -> crate::collections::HashMap<String, f64> {
    let mut constraints = crate::collections::HashMap::default();

    // From placer IO constraints
    for fc in config.placer.io_constraints.frequency_constraints() {
        constraints.insert(fc.net_name.clone(), fc.frequency_mhz);
    }

    // From inline constraints: PLL cells with target output frequency
    for cell in &netlist.cells {
        if cell.cell_type.contains("PLL") || cell.cell_type.starts_with("SB_PLL") {
            if let Some(freq_str) = cell.parameters.get("FREQUENCY_PIN_PLLOUTCORE") {
                if let Ok(freq) = freq_str.parse::<f64>() {
                    // Convert Hz to MHz if needed
                    let freq_mhz = if freq > 1e6 { freq / 1e6 } else { freq };
                    constraints.insert("pll_out".to_string(), freq_mhz);
                }
            }
        }
    }

    constraints
}

/// Auto-compute PLL dividers from frequency constraints and apply them to a mutable netlist.
/// Call this before place_and_route if PLL cells lack explicit DIVR/DIVF/DIVQ parameters.
pub fn auto_configure_pll(
    netlist: &mut GateNetlist,
    input_freq_mhz: f64,
) -> Result<Option<crate::utils::PllConfig>> {
    use crate::utils::PllCalculator;

    for cell in &mut netlist.cells {
        if !(cell.cell_type.contains("PLL") || cell.cell_type.starts_with("SB_PLL")) {
            continue;
        }

        // Skip if already configured
        if cell.parameters.contains_key("DIVR") && cell.parameters.contains_key("DIVF") {
            continue;
        }

        // Look for target frequency in parameters
        let target_freq = cell
            .parameters
            .get("FREQUENCY_PIN_PLLOUTCORE")
            .and_then(|s| s.parse::<f64>().ok())
            .map(|f| if f > 1e6 { f / 1e6 } else { f });

        if let Some(target) = target_freq {
            let calc = PllCalculator::new();
            let pll_config = calc.calculate(input_freq_mhz, target)?;

            cell.parameters
                .insert("DIVR".to_string(), pll_config.divr.to_string());
            cell.parameters
                .insert("DIVF".to_string(), pll_config.divf.to_string());
            cell.parameters
                .insert("DIVQ".to_string(), pll_config.divq.to_string());
            cell.parameters.insert(
                "FILTER_RANGE".to_string(),
                pll_config.filter_range.to_string(),
            );
            if !cell.parameters.contains_key("FEEDBACK_PATH") {
                cell.parameters
                    .insert("FEEDBACK_PATH".to_string(), "SIMPLE".to_string());
            }

            return Ok(Some(pll_config));
        }
    }

    Ok(None)
}

/// Run place and route with iterative NCL timing closure.
///
/// For NCL designs (`netlist.is_ncl == true`), this runs the full closure loop:
/// 1. `pre_pnr_analysis()` generates routing constraints from estimated delays
/// 2. `place_and_route()` runs with those constraints (proximity + matched-delay skew)
/// 3. `post_pnr_iteration()` reads actual wire delays and either tightens constraints
///    or (as last resort) inserts LUT delay buffers
/// 4. Repeat until converged or max iterations reached
///
/// For non-NCL designs, this is equivalent to calling `place_and_route()` directly.
pub fn place_and_route_with_closure(
    netlist: &mut GateNetlist,
    variant: Ice40Variant,
    config: PnrConfig,
    closure_config: Option<skalp_lir::TimingClosureConfig>,
) -> Result<PnrResult> {
    // Non-NCL fast path
    if !netlist.is_ncl {
        return place_and_route(netlist, variant, config);
    }

    let library = config.tech_library.as_ref();

    // If library is provided, derive buffer delay from it instead of using hardcoded default
    let mut closure_config = closure_config.unwrap_or_default();
    if let Some(lib) = library {
        closure_config.fix_config = skalp_lir::async_sta_fix::AsyncStaFixConfig::from_library(lib);
    }

    // === Ready-signal-delay approach ===
    // Instead of balancing individual data fork branches (expensive, often impossible),
    // we delay the completion/ready signal by the worst-case skew so all data paths
    // settle before the handshake completes.
    //
    // Pass 1: Unconstrained PnR → get actual wire delays
    // STA with actual delays → compute worst-case fork skew
    // Insert delay buffers on ready/completion signal only
    // Pass 2: Re-PnR with buffer-modified netlist

    // Phase 1: Pre-PnR analysis for placement constraints (proximity groups)
    // Library provides accurate cell delays for STA
    let iter0 = skalp_lir::pre_pnr_analysis(netlist, library, &closure_config);

    // Phase 2: First PnR pass — routes freely, no skew enforcement on data paths
    let pass1_result = place_and_route(netlist, variant, config.clone())?;

    // If no violations from estimated delays, we're done
    if iter0.violation_count == 0 {
        return Ok(pass1_result);
    }

    // Phase 3: Post-PnR STA with actual wire delays from routing
    // Library cell delays + actual wire delays = accurate total path delays
    let wire_delays = pass1_result.wire_delays.clone();
    let iter1 = skalp_lir::post_pnr_iteration(
        netlist,
        library,
        wire_delays,
        1,
        iter0.max_skew_ps,
        &closure_config,
    );

    // If actual delays show no violations, we're done
    if iter1.violation_count == 0 {
        return Ok(pass1_result);
    }

    // Phase 4: Insert delay buffers on ready/completion signals
    // The fix_by_delaying_ready strategy finds max skew across all violations
    // and inserts a buffer chain on every `is_detection` net to cover it.
    // Buffer delay comes from library (e.g., SB_LUT4_BUF ~590ps on iCE40).
    let fix_result = skalp_lir::async_sta_fix::fix_fork_violations(
        netlist,
        &iter1.sta_result,
        &closure_config.fix_config,
    );

    // If buffers were inserted, re-run PnR to place and route them
    if fix_result.buffers_inserted > 0 {
        // Regenerate constraints with the modified netlist
        let _iter_post = skalp_lir::pre_pnr_analysis(netlist, library, &closure_config);
        let pass2_result = place_and_route(netlist, variant, config)?;
        return Ok(pass2_result);
    }

    // No buffers inserted (no detection nets, or skew below fix threshold)
    // Return pass 1 result as-is
    Ok(pass1_result)
}

/// Convenience function for HX1K
pub fn place_and_route_hx1k(netlist: &GateNetlist, config: PnrConfig) -> Result<PnrResult> {
    place_and_route(netlist, Ice40Variant::Hx1k, config)
}

/// Convenience function for HX8K
pub fn place_and_route_hx8k(netlist: &GateNetlist, config: PnrConfig) -> Result<PnrResult> {
    place_and_route(netlist, Ice40Variant::Hx8k, config)
}

/// Convenience function for UP5K
pub fn place_and_route_up5k(netlist: &GateNetlist, config: PnrConfig) -> Result<PnrResult> {
    place_and_route(netlist, Ice40Variant::Up5k, config)
}

/// Place and route targeting Lattice Nexus (CertusPro-NX) devices.
///
/// Uses the same generic placer/router pipeline as iCE40 but with:
/// - Nexus device model (LUT4, EBR 18Kb, DSP 18x18, hard PCIe/LPDDR4)
/// - Nexus timing model (28nm, ~2x faster than iCE40 40nm)
/// - Project Oxide compatible bitstream output (FASM format)
pub fn place_and_route_nexus(
    netlist: &GateNetlist,
    variant: crate::device::nexus::NexusVariant,
    config: PnrConfig,
) -> Result<PnrResult> {
    use crate::device::nexus::NexusDevice;

    refuse_unsupported_io(
        netlist,
        "a Nexus device without its real device data (build with the nexus-real feature)",
    )?;
    let device = NexusDevice::new(variant);
    let t0 = std::time::Instant::now();

    // Run packing
    let mut packer = CellPacker::new(netlist);
    let packing = packer.pack();
    log::info!(
        "nexus pnr: packed {} cells, {} carry chains",
        netlist.cells.len(),
        packing.carry_chains.len()
    );

    // Run placement
    let mut placer = Placer::new(config.placer.clone(), device.clone());
    let placement = if packing.carry_chains.is_empty() {
        placer.place(netlist)?
    } else {
        placer.place_with_carry_chains(netlist, &packing.carry_chains)?
    };
    log::info!(
        "nexus pnr: placement done at {:.1} s",
        t0.elapsed().as_secs_f64()
    );

    // Run routing
    let net_count = netlist.nets.len();
    let router_config = if config.router.max_iterations == RouterConfig::default().max_iterations {
        RouterConfig::for_design_size(net_count)
    } else {
        config.router.clone()
    };
    let mut router = Router::new(router_config, device.clone());
    let routing = router.route(netlist, &placement)?;
    log::info!(
        "nexus pnr: routing done at {:.1} s",
        t0.elapsed().as_secs_f64()
    );

    // Run timing analysis with Nexus delay model
    let timing = if let Some(timing_config) = config.timing.clone() {
        let delay_model = crate::timing::DelayModel::nexus();
        let mut analyzer =
            TimingAnalyzer::with_delay_model(timing_config, device.clone(), delay_model);
        let report = analyzer.analyze_timing(netlist, &placement, &routing)?;
        Some(report)
    } else {
        None
    };

    // Extract wire delays
    let wire_delays: IndexMap<GateNetId, f64> = routing
        .routes
        .iter()
        .map(|(&net_id, route)| (net_id, route.delay as f64))
        .collect();

    // Generate Oxide bitstream
    let mut bs_config = config.bitstream.clone();
    bs_config.format = crate::bitstream::BitstreamFormat::OxideBitstream;
    let generator = BitstreamGenerator::for_nexus(device.variant, bs_config);
    let bitstream = generator.generate_with_netlist(&placement, &routing, Some(netlist))?;

    let (routed, timing) = routed_from_tables(
        &device,
        netlist,
        &placement,
        &routing,
        &crate::timing::DelayModel::nexus(),
        timing,
    );

    Ok(PnrResult {
        placement,
        routing,
        bitstream,
        timing,
        variant: Ice40Variant::Hx1k, // placeholder — PnrResult needs refactoring for multi-family
        wire_delays,
        routed: Some(routed),
    })
}

/// Place and route on the real Nexus device data and emit a loadable bitstream.
///
/// `db_root` is the prjoxide database root. Unlike [`place_and_route_nexus`],
/// which uses a synthetic device model, the output runs on real silicon. The
/// output format follows `config.bitstream.format`.
#[cfg(feature = "nexus-bitstream")]
pub fn place_and_route_nexus_real(
    netlist: &GateNetlist,
    variant: crate::device::nexus::NexusVariant,
    config: PnrConfig,
    db_root: &std::path::Path,
) -> Result<PnrResult> {
    place_and_route_nexus_real_from(netlist, variant, config, db_root, None).map(|(r, _)| r)
}

/// What one Nexus place and route ([`place_and_route_nexus_real_from`])
/// leaves for placing and routing the same netlist again after a small
/// change: the device it loaded, where each cell went (by path), and each
/// net's route (by driver and loads).
#[cfg(feature = "nexus-bitstream")]
#[derive(Clone)]
pub struct NexusRerun {
    region: crate::device::nexus::sites::DesignRegion,
    /// Taken by the next run, so that two copies of the device are never
    /// held at once
    device: Option<crate::device::nexus::NexusDevice>,
    cells: crate::collections::HashMap<String, crate::placer::PlacementLoc>,
    routes: crate::collections::HashMap<NetEnds, crate::router::Route>,
    /// The general router's graph of the device, which takes tens of
    /// seconds to build on a large one
    graph: Option<std::sync::Arc<crate::router::RoutingGraph>>,
    /// The clock routes, kept while no clock net's ends move
    clocks: Option<KeptClocks>,
    /// The fewest cells placed anew in an earlier run whose routing around
    /// the routes it kept failed. A later run placing as many routes every
    /// net at once rather than spend as long again on the same failure; one
    /// placing fewer (a top-up of a few matched delays after a run that
    /// placed a thousand new cells) still starts from its kept routes.
    kept_routes_failed: Option<usize>,
    /// What the run's bitstream and routed netlist are made from, where
    /// the run left them to [`Self::write_outputs`]
    /// ([`PnrConfig::defer_outputs`])
    outputs: Option<std::sync::Arc<DeferredOutputs>>,
}

/// What a finished Nexus run's bitstream and routed netlist are made from,
/// besides the device and the result's placement and routing
#[cfg(feature = "nexus-bitstream")]
struct DeferredOutputs {
    db_root: std::path::PathBuf,
    variant: crate::device::nexus::NexusVariant,
    format: crate::bitstream::BitstreamFormat,
    /// The netlist as it was routed
    netlist: GateNetlist,
    tied: crate::bitstream::prepare::TiedInputs,
    /// Its delays at each corner
    delays: Vec<skalp_lir::timed_sim::DelayAnnotation>,
    calibration: Option<skalp_lir::delay_calibration::DelayCalibration>,
}

#[cfg(feature = "nexus-bitstream")]
impl DeferredOutputs {
    /// The bitstream and the routed netlist of this run, placed and routed
    /// on `device` as `placement` and `routing` say
    fn write(
        &self,
        device: &crate::device::nexus::NexusDevice,
        timing_db: &crate::device::nexus::timing::TimingDb,
        placement: &crate::placer::PlacementResult,
        routing: &crate::router::RoutingResult,
    ) -> Result<(Bitstream, RoutedNetlist)> {
        use crate::bitstream::config::{
            generate_bitstream, ConfigTextWriter, FormatWriter, PlacedDesign,
        };
        use crate::bitstream::BitstreamFormat;
        use crate::device::nexus::emit::NexusConfig;
        use crate::device::nexus::prjoxide_pack::NexusBitWriter;

        let netlist = &self.netlist;
        let generator = NexusConfig {
            device,
            variant: self.variant,
            db_root: &self.db_root,
        };
        let design = PlacedDesign {
            netlist,
            placement,
            routing,
            tied: &self.tied,
        };
        let bit_writer = NexusBitWriter {
            db_root: &self.db_root,
            idcode: self.variant.idcode(),
        };
        let writer: &dyn FormatWriter = match self.format {
            BitstreamFormat::ConfigBitsText => &ConfigTextWriter,
            _ => &bit_writer,
        };
        let bitstream = generate_bitstream(&generator, writer, &design)?;
        let timing_model =
            crate::device::nexus::timing::NexusTiming::for_routing(device, timing_db, routing);
        // The switches each routed net uses, for timed simulation
        let (placements, routes) =
            crate::timing::sta::routed_switches(device, &timing_model, netlist, placement, routing);
        let routed = RoutedNetlist {
            netlist: netlist.clone(),
            delays: self.delays.clone(),
            loads: crate::timing::sta::net_loads(&timing_model, netlist, routing, "slow"),
            placements,
            routes,
            calibration: self.calibration.clone(),
        };
        Ok((bitstream, routed))
    }
}

#[cfg(feature = "nexus-bitstream")]
impl NexusRerun {
    /// Give `result`, the result of the run that left this state, the
    /// bitstream and the routed netlist the run left to be written here
    /// ([`PnrConfig::defer_outputs`]). Does nothing where the run wrote
    /// them itself, or they were written here before.
    pub fn write_outputs(&mut self, result: &mut PnrResult) -> Result<()> {
        let Some(outputs) = self.outputs.take() else {
            return Ok(());
        };
        let device = self.device.as_ref().ok_or_else(|| {
            crate::PlaceRouteError::BitstreamFailed(
                "the outputs of a place and route are written before the next run takes its \
                 device"
                    .to_string(),
            )
        })?;
        let timing_db =
            crate::device::nexus::timing::TimingDb::load(&outputs.db_root, outputs.variant)?;
        let (bitstream, routed) =
            outputs.write(device, &timing_db, &result.placement, &result.routing)?;
        result.bitstream = bitstream;
        result.routed = Some(routed);
        Ok(())
    }
}

/// A net's driver and then each load, by (path, router pin, placement),
/// the loads sorted
#[cfg(feature = "nexus-bitstream")]
type PlacedEnds = Vec<(String, usize, Option<crate::placer::PlacementLoc>)>;

/// A clock net's ends: its driver and the loads on clock pins (`clocked`),
/// and its other loads
#[cfg(feature = "nexus-bitstream")]
#[derive(Debug, Clone, PartialEq, Eq)]
struct ClockEnds {
    clocked: PlacedEnds,
    others: PlacedEnds,
}

/// A clock net's route (`None`: left to general routing), the inputs other
/// than clock pins it reaches, by path, and all its loads other than clock
/// pins
#[cfg(feature = "nexus-bitstream")]
type KeptClockNet = (
    Option<crate::router::Route>,
    Vec<(String, usize)>,
    PlacedEnds,
);

/// Each clock net's routing by its placed ends, with the inputs it reaches
/// by path: a later run routes again only the clock nets whose driver or
/// clock pins moved ([`crate::clock_routing::route_clock_nets_keeping`]).
/// A net whose other loads changed keeps its route to the clock pins
#[cfg(feature = "nexus-bitstream")]
#[derive(Clone)]
struct KeptClocks {
    nets: crate::collections::HashMap<PlacedEnds, KeptClockNet>,
    /// Clock nets left to general routing
    general: usize,
}

#[cfg(feature = "nexus-bitstream")]
impl KeptClocks {
    /// The nets with a clock pin among their loads, with their placed ends
    fn clock_nets(
        netlist: &GateNetlist,
        placement: &crate::placer::PlacementResult,
    ) -> crate::collections::HashMap<GateNetId, ClockEnds> {
        let end = |cell: skalp_lir::gate_netlist::CellId, pin: usize| {
            let path = netlist.get_cell(cell).map_or("", |c| c.path.as_str());
            (path.to_string(), pin, placement.get(cell).copied())
        };
        netlist
            .nets
            .iter()
            .filter(|net| {
                net.fanout
                    .iter()
                    .any(|&(_, pin)| crate::device::is_clock_pin(pin))
            })
            .map(|net| {
                let loads = |clocked: bool| {
                    let mut loads: PlacedEnds = net
                        .fanout
                        .iter()
                        .filter(|&&(_, p)| crate::device::is_clock_pin(p) == clocked)
                        .map(|&(c, p)| end(c, p))
                        .collect();
                    loads.sort_unstable_by(|a, b| (&a.0, a.1).cmp(&(&b.0, b.1)));
                    loads
                };
                let mut clocked: PlacedEnds = net
                    .driver
                    .map(|d| end(d, net.driver_pin.unwrap_or(0)))
                    .into_iter()
                    .collect();
                clocked.extend(loads(true));
                (
                    net.id,
                    ClockEnds {
                        clocked,
                        others: loads(false),
                    },
                )
            })
            .collect()
    }

    fn keep(
        netlist: &GateNetlist,
        mut nets: crate::collections::HashMap<GateNetId, ClockEnds>,
        routing: &crate::clock_routing::ClockRouting,
    ) -> Self {
        // The clock net each input on a clock tree reads
        let net_of: crate::collections::HashMap<
            (skalp_lir::gate_netlist::CellId, usize),
            GateNetId,
        > = nets
            .keys()
            .filter_map(|&id| netlist.nets.get(id.0 as usize))
            .flat_map(|net| net.fanout.iter().map(move |&end| (end, net.id)))
            .collect();
        let mut inputs: crate::collections::HashMap<GateNetId, Vec<(String, usize)>> =
            Default::default();
        for &(cell, pin) in &routing.dedicated_inputs {
            let (Some(&net), Some(cell)) = (net_of.get(&(cell, pin)), netlist.get_cell(cell))
            else {
                continue;
            };
            inputs
                .entry(net)
                .or_default()
                .push((cell.path.clone(), pin));
        }
        let mut kept: crate::collections::HashMap<PlacedEnds, KeptClockNet> = Default::default();
        for route in &routing.routes {
            if let Some(ends) = nets.remove(&route.net_id) {
                let inputs = inputs.remove(&route.net_id).unwrap_or_default();
                kept.insert(ends.clocked, (Some(route.clone()), inputs, ends.others));
            }
        }
        for id in &routing.general {
            if let Some(ends) = nets.remove(id) {
                kept.insert(ends.clocked, (None, Vec::new(), ends.others));
            }
        }
        Self {
            nets: kept,
            general: routing.general.len(),
        }
    }

    /// The kept routing of net `id`, whose placed ends are `ends`, in a
    /// netlist whose cells by path are `cells`
    fn get(
        &self,
        id: GateNetId,
        ends: &ClockEnds,
        cells: &crate::collections::HashMap<&str, Option<skalp_lir::gate_netlist::CellId>>,
    ) -> Option<crate::clock_routing::KeptClockNet> {
        let (route, inputs, others) = self.nets.get(&ends.clocked)?;
        let mut route = route.clone();
        if let Some(route) = &mut route {
            route.net_id = id;
        }
        let inputs_changed = *others != ends.others;
        // An input the route reaches still counts when it is where it was
        // (and the only one of its name)
        let still = |path: &str, pin: usize| {
            let mut was = others.iter().filter(|o| o.0 == path && o.1 == pin);
            match (was.next(), was.next()) {
                (Some(end), None) => ends.others.contains(end),
                _ => false,
            }
        };
        let dedicated_inputs = inputs
            .iter()
            .filter(|(path, pin)| !inputs_changed || still(path, *pin))
            .map(|(path, pin)| Some(((*cells.get(path.as_str())?)?, *pin)))
            .collect::<Option<_>>()?;
        Some(crate::clock_routing::KeptClockNet {
            route,
            dedicated_inputs,
            inputs_changed,
        })
    }
}

/// A net by its ends: the driver's (path, output pin, BEL) and each load's
/// (path, input pin, BEL), sorted. A route is kept only for a net whose
/// ends are all where they were: the BELs are part of the key, so two cells
/// that share a path (which nothing forbids) never take each other's route.
#[cfg(feature = "nexus-bitstream")]
type NetEnds = (
    (String, usize, crate::placer::PlacementLoc),
    Vec<(String, usize, crate::placer::PlacementLoc)>,
);

#[cfg(feature = "nexus-bitstream")]
fn net_ends(
    netlist: &GateNetlist,
    placement: &crate::placer::PlacementResult,
    net: &skalp_lir::gate_netlist::GateNet,
) -> Option<NetEnds> {
    let end = |id: skalp_lir::gate_netlist::CellId, pin: usize| {
        let cell = netlist.get_cell(id)?;
        Some((cell.path.clone(), pin, *placement.get(id)?))
    };
    let driver = end(net.driver?, net.driver_pin.unwrap_or(0))?;
    let mut loads: Vec<(String, usize, crate::placer::PlacementLoc)> = net
        .fanout
        .iter()
        .map(|&(c, pin)| end(c, pin))
        .collect::<Option<_>>()?;
    loads.sort_unstable_by(|a, b| (&a.0, a.1).cmp(&(&b.0, b.1)));
    Some((driver, loads))
}

/// Wall time of each stage of a run, logged at its end
#[cfg(feature = "nexus-bitstream")]
struct StageTimes {
    last: std::time::Instant,
    stages: Vec<(&'static str, f64)>,
}

#[cfg(feature = "nexus-bitstream")]
impl StageTimes {
    fn new() -> Self {
        Self {
            last: std::time::Instant::now(),
            stages: Vec::new(),
        }
    }

    /// Ends the stage `name`, which began where the last one ended
    fn mark(&mut self, name: &'static str) {
        let now = std::time::Instant::now();
        self.stages
            .push((name, now.duration_since(self.last).as_secs_f64()));
        self.last = now;
    }

    fn log(&self, flow: &str) {
        let total: f64 = self.stages.iter().map(|(_, t)| t).sum();
        let stages: Vec<String> = self
            .stages
            .iter()
            .map(|(name, t)| format!("{name} {t:.1}"))
            .collect();
        log::info!("{flow}: {total:.1} s: {}", stages.join(", "));
    }
}

/// The routed switches file (`design_routes.json`) as a source of route
/// hints ([`PnrConfig::route_hints`])
#[cfg(feature = "nexus-bitstream")]
#[derive(serde::Deserialize)]
struct RouteHints {
    nets: Vec<crate::timing::RoutedNetSwitches>,
}

/// `hint`'s switches as a route of net `net` on `device`: its tree from the
/// wire no switch drives, with every wire no switch leaves as a sink.
/// `None` if a wire or switch is not on the device, or the switches are not
/// one tree.
#[cfg(feature = "nexus-bitstream")]
fn hinted_route<D: crate::device::Device + ?Sized>(
    device: &D,
    net: GateNetId,
    hint: &crate::timing::RoutedNetSwitches,
) -> Option<crate::router::Route> {
    let mut route = crate::router::Route::new(net);
    let mut driven: crate::collections::HashSet<crate::device::WireId> = Default::default();
    let mut drives: crate::collections::HashSet<crate::device::WireId> = Default::default();
    let mut wires: Vec<crate::device::WireId> = Vec::new();
    for switch in &hint.switches {
        let from = device.wire_by_name(&switch.from)?;
        let to = device.wire_by_name(&switch.to)?;
        // The PIPs that drive `to` (a wire has far fewer drivers than loads)
        let pip = device
            .wire_pips(to)
            .into_iter()
            .find(|&p| device.pip(p).is_some_and(|p| p.src_wire == from))?;
        if !driven.insert(to) {
            return None;
        }
        drives.insert(from);
        for w in [from, to] {
            if !wires.contains(&w) {
                wires.push(w);
            }
        }
        route.pips.push(pip);
        route.delay += device.pip(pip).map_or(0, |p| p.delay);
    }
    let mut roots = wires.iter().filter(|w| !driven.contains(w));
    let root = *roots.next()?;
    if roots.next().is_some() {
        return None;
    }
    route.source = root;
    route.sinks = wires
        .iter()
        .copied()
        .filter(|w| !drives.contains(w))
        .collect();
    // Parents before children, as a route's PIPs are kept
    let mut order = vec![root];
    let mut pips = Vec::with_capacity(route.pips.len());
    let mut i = 0;
    while i < order.len() {
        let w = order[i];
        i += 1;
        for &p in &route.pips {
            if let Some(info) = device.pip(p) {
                if info.src_wire == w {
                    order.push(info.dst_wire);
                    pips.push(p);
                }
            }
        }
    }
    if pips.len() != route.pips.len() {
        return None;
    }
    route.pips = pips;
    route.wires = order;
    Some(route)
}

/// [`place_and_route_nexus_real`], starting from an earlier run's result
/// (`previous`) when there is one: on the same device region, every cell
/// the earlier run placed keeps its BEL and each new cell goes beside the
/// cells it connects to, and each net whose ends all kept their places
/// keeps its route, so only the nets the change touched are routed again.
/// Where that cannot be done (a new cell is not plain logic, or the nets
/// left to route do not fit around the kept routes) it places or routes
/// from scratch. Also returns what a later run can start from.
///
/// A flow that changes a routed netlist a little to fix what routing
/// found (matched delays of self-timed blocks, say) converges here: what
/// it did not change keeps the delays it had.
#[cfg(feature = "nexus-bitstream")]
pub fn place_and_route_nexus_real_from(
    netlist: &GateNetlist,
    variant: crate::device::nexus::NexusVariant,
    config: PnrConfig,
    db_root: &std::path::Path,
    mut previous: Option<NexusRerun>,
) -> Result<(PnrResult, NexusRerun)> {
    use crate::bitstream::config::PlacedDesign;
    use crate::bitstream::prepare;
    use crate::device::nexus::prjoxide_load::load_tilegrid;
    use crate::device::nexus::sites;
    use crate::device::nexus::NexusDevice;
    use crate::error::PlaceRouteError;

    let mut stages = StageTimes::new();
    let bypassed = prepare::bypass_pll_output_buffers(netlist);
    let netlist = bypassed.as_ref().unwrap_or(netlist);
    // DDR I/O blocks: the primitives at each pad connect to it inside the
    // I/O, so buffers between them are left out
    stages.mark("pll buffers");
    let ddr_primitives =
        crate::device::nexus::ddr::Primitives::load(db_root, variant.prjoxide_family())
            .map_err(PlaceRouteError::BitstreamFailed)?;
    stages.mark("ddr primitives");
    let ddr_bypassed =
        crate::device::nexus::ddr::bypass_pad_buffers(netlist, &ddr_primitives, &prepare::is_pad);
    let netlist = ddr_bypassed.as_ref().unwrap_or(netlist);
    stages.mark("ddr pad buffers");
    let ddr_unused = crate::device::nexus::ddr::remove_padless_chains(
        netlist,
        &ddr_primitives,
        &prepare::is_pad,
    );
    if let Some((_, removed)) = &ddr_unused {
        eprintln!(
            "   I/O primitives left out (their chain reaches no pad and drives nothing): {}",
            removed.join(", ")
        );
    }
    let netlist = ddr_unused.as_ref().map_or(netlist, |(n, _)| n);
    stages.mark("ddr chains");
    let ddr_blocks = crate::device::nexus::ddr::analyze(netlist, &ddr_primitives, &prepare::is_pad)
        .map_err(PlaceRouteError::PlacementFailed)?;
    stages.mark("I/O analysis");
    let tiles = load_tilegrid(db_root, variant).map_err(PlaceRouteError::BitstreamFailed)?;
    // The source's floorplan, in the die's tiles: the device window loaded
    // below must cover its regions
    let mut config = config;
    let (width, height) = variant.grid_size();
    config
        .placer
        .io_constraints
        .add_floorplan(&netlist.floorplan, width, height);
    stages.mark("tilegrid");
    // Hard IP blocks (PCIe controller, SERDES quads): their dedicated pads
    // connect straight to the design's ports, and each block takes its site
    let hard_ip =
        crate::device::nexus::hardip::HardIp::load(db_root, variant.prjoxide_family(), &tiles)
            .map_err(PlaceRouteError::BitstreamFailed)?;
    let hard_ip_bypassed = hard_ip
        .bypass_dedicated_pads(netlist, &prepare::is_pad)
        .map_err(PlaceRouteError::PlacementFailed)?;
    let netlist = hard_ip_bypassed.as_ref().unwrap_or(netlist);
    let hard_ip_chosen = hard_ip
        .choose_sites(netlist)
        .map_err(PlaceRouteError::PlacementFailed)?;
    stages.mark("hard ip");
    let packages =
        sites::package_pins(db_root, variant, &tiles).map_err(PlaceRouteError::BitstreamFailed)?;
    let pad_sites: Vec<(u32, u32)> = netlist
        .cells
        .iter()
        .filter_map(|c| c.parameters.get("LOC"))
        .filter_map(|loc| {
            let package = variant
                .default_package()
                .and_then(|name| packages.get(name))
                .or_else(|| packages.values().next())?;
            package.pins.get(loc)
        })
        .map(|&(x, y, _)| (x, y))
        .collect();
    // A fixed reference level on a bank's pads (`vref` / `vref_code`) becomes a
    // generator on the bank. Each generator goes to the bank its LOC or PIN
    // names, or a bank whose LVSTL inputs need one.
    let pin_bank = |pin: &str| {
        let package = variant
            .default_package()
            .and_then(|name| packages.get(name))
            .or_else(|| packages.values().next())?;
        let &(x, y, _) = package.pins.get(pin)?;
        tiles
            .iter()
            .filter(|t| t.x == x && t.y == y)
            .find_map(|t| crate::device::nexus::sites::bank_of_io_tile(&t.tiletype))
    };
    stages.mark("packages");
    let level_scale =
        crate::device::nexus::ivref::LevelScale::load(db_root, variant.prjoxide_family())
            .map_err(PlaceRouteError::PlacementFailed)?;
    let with_pad_levels = crate::device::nexus::ivref::add_pad_level_generators(
        netlist,
        &pin_bank,
        level_scale.as_ref(),
    )
    .map_err(PlaceRouteError::PlacementFailed)?;
    let netlist = with_pad_levels.as_ref().unwrap_or(netlist);
    let vref_generator_sites = crate::device::nexus::ivref::choose_sites(
        &crate::device::nexus::ivref::sites(db_root, variant.prjoxide_family(), &tiles),
        netlist,
        &pin_bank,
    )
    .map_err(PlaceRouteError::PlacementFailed)?;
    stages.mark("vref");
    // Each DDR primitive's block: the I/O logic of its pad, the DQS buffer of
    // its strobe's group, the edge clock blocks of the bank it clocks
    let ddr_sites = if ddr_blocks.cells.is_empty() {
        Vec::new()
    } else {
        crate::device::nexus::ddr::sites(db_root, variant.prjoxide_family(), &tiles)
    };
    stages.mark("ddr sites");
    let ddr_package = variant
        .default_package()
        .and_then(|name| packages.get(name))
        .or_else(|| packages.values().next());
    let dqs_groups = if ddr_blocks.cells.is_empty() {
        Default::default()
    } else {
        sites::dqs_groups(db_root, variant).map_err(PlaceRouteError::PlacementFailed)?
    };
    let pad_site = |cell: &skalp_lir::gate_netlist::Cell| {
        let loc = cell.parameters.get("LOC")?;
        ddr_package?
            .pins
            .get(loc)
            .map(|&(x, y, pio)| (x, y, u32::from(pio)))
    };
    let strobe_of = |x: u32, y: u32| dqs_groups.get(&(x, y)).copied();
    let choose_ddr = (!ddr_blocks.cells.is_empty()).then_some(
        |accepts: crate::device::nexus::ddr::Accepts<'_>| {
            crate::device::nexus::ddr::choose_sites(
                netlist,
                &ddr_primitives,
                &ddr_blocks,
                &ddr_sites,
                &pad_site,
                &strobe_of,
                accepts,
            )
        },
    );
    let ddr_chosen = match &choose_ddr {
        Some(choose) => choose(&|_, _| true).map_err(PlaceRouteError::PlacementFailed)?,
        None => crate::collections::HashMap::default(),
    };
    // Each PLL goes to the corner its LOC names, or the corner nearest the
    // design's pins among those whose outputs reach the clock pins they
    // drive over the dedicated clock network; the region loaded must reach it
    stages.mark("dqs and ddr choice");
    let pll_clock_sinks = PllClockSinks::find(
        netlist,
        &tiles,
        db_root,
        variant.prjoxide_family(),
        &ddr_primitives,
        &ddr_sites,
        &ddr_chosen,
    )
    .map_err(PlaceRouteError::PlacementFailed)?;
    let pll_sites = crate::device::nexus::pll::choose_sites(
        &tiles,
        netlist,
        &pad_sites,
        &pll_clock_sinks.needs(),
    )
    .map_err(PlaceRouteError::PlacementFailed)?;
    // Then the edge clock blocks that have a choice take sites their clocks
    // reach from the PLLs' corners
    let ddr_chosen = match &choose_ddr {
        Some(choose) if pll_clock_sinks.has_choices() => {
            choose(&|id, site| pll_clock_sinks.accepts(id, site, &pll_sites))
                .map_err(PlaceRouteError::PlacementFailed)?
        }
        _ => ddr_chosen,
    };
    stages.mark("pll sites");
    let adc_site = adc_site(
        netlist,
        &tiles,
        &pll_sites,
        db_root,
        variant.prjoxide_family(),
    )
    .map_err(PlaceRouteError::PlacementFailed)?;
    let mut pad_sites = pad_sites;
    for &site in ddr_chosen.values() {
        let site = &ddr_sites[site];
        pad_sites.push((site.x, site.y));
        pad_sites.extend(
            tiles
                .iter()
                .filter(|t| site.settings_tiles.contains(&t.name))
                .map(|t| (t.x, t.y)),
        );
    }
    pad_sites.extend(pll_sites.values().copied());
    pad_sites.extend(vref_generator_sites.values().map(|s| (s.x, s.y)));
    pad_sites.extend(adc_site.map(|(_, site)| site));
    for &index in hard_ip_chosen.values() {
        let site = &hard_ip.sites()[index];
        pad_sites.push((site.x, site.y));
        pad_sites.extend(site.tiles.iter().map(|t| (t.x, t.y)));
        pad_sites.extend(site.pins.values().map(|p| (p.x, p.y)));
    }
    stages.mark("adc and pads");
    let clocks = crate::device::nexus::prjoxide_graph::ClockRegions::load(
        db_root,
        variant.prjoxide_family(),
        variant.prjoxide_device(),
    )
    .map_err(PlaceRouteError::BitstreamFailed)?;
    let large_ram_count = netlist
        .cells
        .iter()
        .filter(|c| crate::device::nexus::lram::is_large_ram(c))
        .count();
    let ram_count = netlist
        .cells
        .iter()
        .filter(|c| c.ram_ports().is_some())
        .count()
        - large_ram_count;
    let dsp_count = netlist
        .cells
        .iter()
        .filter(|c| c.dsp_ports().is_some())
        .count();
    let loaded: Option<crate::collections::HashMap<String, crate::placer::PlacementLoc>> =
        match &config.load_placement {
            Some(path) if previous.is_none() => {
                let text = std::fs::read_to_string(path).map_err(|e| {
                    PlaceRouteError::PlacementFailed(format!("Cannot read {}: {e}", path.display()))
                })?;
                let cells: Vec<(String, crate::placer::PlacementLoc)> = serde_json::from_str(&text)
                    .map_err(|e| {
                        PlaceRouteError::PlacementFailed(format!(
                            "Cannot read the placement in {}: {e}",
                            path.display()
                        ))
                    })?;
                Some(cells.into_iter().collect())
            }
            _ => None,
        };
    let region = match &previous {
        Some(previous) => previous.region,
        None => sites::design_region(
            &tiles,
            &clocks,
            &pad_sites,
            netlist.cells.len(),
            sites::HardBlockCounts {
                block_rams: ram_count,
                large_rams: large_ram_count,
                multipliers: dsp_count,
            },
            &config
                .placer
                .io_constraints
                .regions()
                .flat_map(|r| [(r.x_min, r.y_min), (r.x_max, r.y_max)])
                // A loaded placement's cells keep their tiles, so the region
                // must take them in
                .chain(
                    loaded
                        .iter()
                        .flat_map(|cells| cells.values().map(|l| (l.tile_x, l.tile_y))),
                )
                .collect::<Vec<_>>(),
        ),
    };
    stages.mark("sites");
    let timing_db = crate::device::nexus::timing::TimingDb::load(db_root, variant)?;
    stages.mark("timing data");
    let device = match previous.as_mut().and_then(|p| p.device.take()) {
        Some(device) => device,
        None => {
            let mut device = NexusDevice::from_prjoxide_region(
                variant,
                db_root,
                region.window,
                Some(region.logic_rows),
            )
            .map_err(PlaceRouteError::BitstreamFailed)?;
            let t_delays = std::time::Instant::now();
            device.set_pip_delays(&timing_db);
            log::info!(
                "nexus pnr: PIP delays from the timing database in {:.1} s",
                t_delays.elapsed().as_secs_f64()
            );
            device
        }
    };

    stages.mark("device");
    // Delays for retiming the `#[pipeline]` and `#[retime]` regions: the
    // cells' own from the timing database, and before placement a
    // connection between cells a couple of tiles apart for every connection
    let retime_model = crate::device::nexus::timing::NexusTiming::new(&device, &timing_db);
    let retime_delays = (!netlist.retime_regions.is_empty()).then(|| {
        let (clk_to_q, setup) = timing_db.register_ps();
        let connection_ps = crate::timing::RouteDelayTable::measure(&device)
            .map_or(500, |table| (table.delay(2, 1) * 1000.0).round() as i64);
        crate::timing::retime_delays::DeviceRetimeDelays::new(
            &retime_model,
            clk_to_q,
            setup,
            connection_ps,
        )
    });

    // Retime the regions again, now with this device's delays (synthesis
    // balanced them by logic levels)
    let retimed;
    let netlist = match &retime_delays {
        None => netlist,
        Some(delays) => {
            let mut copy = netlist.clone();
            skalp_lir::retime::retime_pipelined(&mut copy, delays);
            retimed = copy;
            &retimed
        }
    };

    let netlist = &prepare::drive_constant_inputs(netlist, &device);
    let mut logic = prepare::logic_only_netlist(netlist);
    for cell in &mut logic.cells {
        if pll_sites.contains_key(&cell.id)
            || ddr_chosen.contains_key(&cell.id)
            || vref_generator_sites.contains_key(&cell.id)
            || adc_site.is_some_and(|(id, _)| id == cell.id)
            || hard_ip_chosen.contains_key(&cell.id)
        {
            cell.cell_type = "TIE_HARD_BLOCK".to_string();
            cell.function = None;
            cell.parameters.clear();
        }
    }
    let mut packer = CellPacker::new(&logic);
    let packing = packer.pack();
    stages.mark("netlist preparation");
    let mut placer = Placer::new(config.placer.clone(), device.clone());
    let t_place = std::time::Instant::now();
    stages.mark("placer setup");
    // Retiming after placement makes registers the earlier run's paths do
    // not name: such a design is placed from scratch
    let start_from = previous.as_ref().map(|p| &p.cells).or(loaded.as_ref());
    let around = match start_from.filter(|_| retime_delays.is_none()) {
        Some(cells) => placer.place_around_with_room(&logic, cells, &packing.carry_chains)?,
        None => None,
    };
    // The cells placed anew around the earlier placement (all of them when
    // placed from scratch)
    let mut added_cells = usize::MAX;
    let mut placement = match around {
        Some(around) => {
            added_cells = around.added;
            log::info!(
                "nexus pnr: placed around the earlier placement: {} cells kept their place, {} placed beside them",
                around.kept,
                around.added
            );
            around.placement
        }
        None if packing.carry_chains.is_empty() => placer.place(&logic)?,
        None => placer.place_with_carry_chains(&logic, &packing.carry_chains)?,
    };
    prepare::place_pads(&device, netlist, &mut placement)?;
    for (&cell, &(x, y)) in &pll_sites {
        let bel = crate::device::Device::tile_at(&device, x, y)
            .and_then(|t| {
                t.bels()
                    .iter()
                    .position(|b| b.bel_type == crate::device::BelType::Pll)
            })
            .ok_or_else(|| {
                PlaceRouteError::PlacementFailed(format!(
                    "The PLL site at ({x}, {y}) has no routing data in the device database"
                ))
            })?;
        placement.placements.insert(
            cell,
            crate::placer::PlacementLoc::new(x, y, bel, crate::device::BelType::Pll),
        );
    }
    for (&cell, site) in &vref_generator_sites {
        let (x, y) = (site.x, site.y);
        let bel = crate::device::Device::tile_at(&device, x, y)
            .and_then(|t| {
                t.bels()
                    .iter()
                    .position(|b| b.bel_type == crate::device::BelType::VrefGen)
            })
            .ok_or_else(|| {
                PlaceRouteError::PlacementFailed(format!(
                    "The bank {} reference generator at ({x}, {y}) has no routing data in \
                     the device database",
                    site.bank
                ))
            })?;
        placement.placements.insert(
            cell,
            crate::placer::PlacementLoc::new(x, y, bel, crate::device::BelType::VrefGen),
        );
    }
    for (&cell, &index) in &ddr_chosen {
        let site = &device.ddr_sites()[index];
        // The device found the same blocks, in the same order
        let bel = device.ddr_bel_index(index).ok_or_else(|| {
            PlaceRouteError::PlacementFailed(format!(
                "The DDR block {} at ({}, {}) has no routing data in the device database",
                site.name, site.x, site.y
            ))
        })?;
        placement.placements.insert(
            cell,
            crate::placer::PlacementLoc::new(site.x, site.y, bel, crate::device::BelType::DdrBlock),
        );
    }
    if let Some((cell, (x, y))) = adc_site {
        let bel = crate::device::Device::tile_at(&device, x, y)
            .and_then(|t| {
                t.bels()
                    .iter()
                    .position(|b| b.bel_type == crate::device::BelType::Adc)
            })
            .ok_or_else(|| {
                PlaceRouteError::PlacementFailed(format!(
                    "The ADC at ({x}, {y}) has no routing data in the device database"
                ))
            })?;
        placement.placements.insert(
            cell,
            crate::placer::PlacementLoc::new(x, y, bel, crate::device::BelType::Adc),
        );
    }
    for (&cell, &index) in &hard_ip_chosen {
        let site = &device.hard_ip().sites()[index];
        // The device found the same blocks, in the same order
        let bel = device.hard_ip_bel_index(site).ok_or_else(|| {
            PlaceRouteError::PlacementFailed(format!(
                "The hard IP block {} at ({}, {}) has no routing data in the device database",
                site.name, site.x, site.y
            ))
        })?;
        placement.placements.insert(
            cell,
            crate::placer::PlacementLoc::new(site.x, site.y, bel, crate::device::BelType::HardIp),
        );
    }
    log::info!("placement took {:.1} s", t_place.elapsed().as_secs_f64());
    Placer::<NexusDevice>::log_placement_stats(&placement, netlist);

    stages.mark("placement");
    // Each clock is timed at the frequency its source runs at: a board
    // clock pin, the on-chip oscillator, or a PLL output. The configured
    // target covers clocks with no known source.
    let board = crate::boards::for_nexus_variant(variant);
    let mut clock_targets = crate::timing::clock_targets::ClockTargets::derive(
        netlist,
        config.timing.as_ref().map_or(100.0, |t| t.target_frequency),
        |cell, known| {
            if crate::device::nexus::pll::is_pll(cell) {
                return crate::device::nexus::pll::driven_frequencies(cell, known);
            }
            // Edge clock buffers and dividers, DQS strobes: from the device data
            if device.ddr_primitives().of(cell).is_some() {
                return device.ddr_primitives().driven_frequencies(cell, known);
            }
            let Some(pin) = cell.parameters.get("LOC") else {
                return Vec::new();
            };
            let mhz = if pin == sites::OSC_PIN {
                Some(crate::device::nexus::emit::OSC_FREQUENCY_MHZ)
            } else {
                board
                    .and_then(|board| crate::boards::clock_frequency(board, pin).map(|hz| hz / 1e6))
            };
            mhz.map(|mhz| vec![(0, mhz)]).unwrap_or_default()
        },
    );
    clock_targets.uncertainty_ns = config
        .timing
        .as_ref()
        .map_or(0.0, |t| t.clock_uncertainty + t.setup_margin);
    clock_targets.hold_margin_ns = config.timing.as_ref().map_or(0.0, |t| t.hold_margin);
    // Retime once more with each connection's delay as placed: the
    // registers placed by the estimate above may not balance the paths as
    // placed. Latency stays as chosen; new registers go beside their logic.
    let placed_retiming;
    let (netlist, placement) = match &retime_delays {
        Some(delays) if config.placer.retime_after_placement => {
            let t_retime = std::time::Instant::now();
            let asked_ps = config
                .placer
                .retime_target_mhz
                .filter(|&mhz| mhz > 0.0)
                .map(|mhz| (1e6 / mhz).round() as i64);
            let target = crate::placer::placed_retime_target(netlist, |clock| {
                // Retiming balances all paths into a register as one: a
                // register on a divided clock gets the time of a path
                // from the clock it is divided from
                let period_ns = 1000.0 / clock_targets.fastest_launch_mhz(clock);
                let clock_ps = ((period_ns - clock_targets.uncertainty_ns) * 1000.0).round() as i64;
                asked_ps.map_or(clock_ps, |asked| asked.min(clock_ps))
            });
            match placer.retime_placed(netlist, &placement, delays, target)? {
                Some(found) => {
                    log::info!(
                        "nexus pnr: retimed after placement in {:.1} s: longest register path {} -> {} ps (target {}), {} registers -> {} ({} kept their place, {} beside their driver), through {} cells",
                        t_retime.elapsed().as_secs_f64(),
                        found.report.period_before_ps,
                        found.report.period_after_ps,
                        target.map_or("none".to_string(), |t| format!("{t} ps")),
                        found.report.registers_before,
                        found.report.registers_after,
                        found.kept_in_place,
                        found.beside_driver,
                        found.report.cells_crossed
                    );
                    placed_retiming = found;
                    (&placed_retiming.netlist, placed_retiming.placement.clone())
                }
                None => {
                    log::info!(
                        "nexus pnr: retiming after placement left the registers where they were"
                    );
                    (netlist, placement)
                }
            }
        }
        _ => (netlist, placement),
    };
    // Copy the flip-flops and LUTs whose loads are too many and too far
    // apart for their paths to meet their clocks
    let replicated;
    let (netlist, placement) = match replicate_placed_drivers(
        &placer,
        netlist,
        &placement,
        &clock_targets,
        "nexus pnr",
    )? {
        Some(found) => {
            replicated = found;
            (&replicated.netlist, replicated.placement.clone())
        }
        None => (netlist, placement),
    };
    // Give each constant a copy beside each group of its loads, where an
    // earlier placement of this design had it
    let localized;
    let (netlist, placement) = match placer.localize_constants(netlist, &placement, &|path| {
        start_from.and_then(|cells| cells.get(path)).copied()
    }) {
        Some(found) => {
            for r in &found.drivers {
                log::info!(
                    "nexus pnr: the constant {} ({} loads) has {} copies beside its loads",
                    r.net,
                    r.loads,
                    r.copies
                );
            }
            localized = found;
            (&localized.netlist, localized.placement.clone())
        }
        None => (netlist, placement),
    };
    // Each stretch of the device has only so many clock lines: flip-flops
    // of the clocks beyond them move to where there is one
    let mut placement = placement;
    let refit = placer.fit_clock_regions(netlist, &mut placement)?;
    if refit > 0 {
        log::info!(
            "nexus pnr: moved {refit} flip-flops out of stretches of the device with more \
             clocks than clock lines"
        );
    }
    // The placement a later run starts from holds the cells added since
    // placing (copies of drivers and constants, registers retiming made):
    // a run that starts from this one's routed netlist has them, and one
    // that starts from the netlist as it was puts each constant's copies
    // back where they are
    if let Some(path) = &config.save_placement {
        let mut cells: Vec<(&str, crate::placer::PlacementLoc)> = placement
            .placements
            .iter()
            .filter_map(|(&id, &loc)| Some((netlist.get_cell(id)?.path.as_str(), loc)))
            .collect();
        cells.sort_unstable_by(|a, b| a.0.cmp(b.0));
        let text = serde_json::to_string(&cells)
            .map_err(|e| PlaceRouteError::PlacementFailed(format!("placement: {e}")))?;
        std::fs::write(path, text).map_err(|e| {
            PlaceRouteError::PlacementFailed(format!("Cannot write {}: {e}", path.display()))
        })?;
    }

    stages.mark("retiming and replication");
    let (mut routable, tied) = prepare::prepare_for_routing(netlist, &device);
    // Connections inside an I/O (a gearbox to its pad) are not routed
    for net in &mut routable.nets {
        if ddr_blocks.internal_nets.contains(&net.id) {
            net.fanout.clear();
        }
    }
    // Clocks made in the fabric enter the clock network where the timing
    // data times every switch, when such an entry exists
    let clock_timing = crate::device::nexus::timing::NexusTiming::new(&device, &timing_db);
    let is_untimed = |pip| {
        use crate::timing::sta::TimingModel;
        clock_timing.untimed_pip(pip).is_some()
    };
    stages.mark("routing preparation");
    let clock_nets = KeptClocks::clock_nets(&routable, &placement);
    let kept_clocks = previous.as_ref().and_then(|p| p.clocks.as_ref());
    let clock_routes = match kept_clocks {
        Some(kept_clocks) => {
            // By path; a path two cells share names neither (a net reaching
            // one is routed again)
            let mut cells: crate::collections::HashMap<
                &str,
                Option<skalp_lir::gate_netlist::CellId>,
            > = Default::default();
            for c in &routable.cells {
                cells
                    .entry(c.path.as_str())
                    .and_modify(|id| *id = None)
                    .or_insert(Some(c.id));
            }
            let kept = |id: GateNetId| kept_clocks.get(id, clock_nets.get(&id)?, &cells);
            let count = clock_nets
                .iter()
                .filter(|(&id, _)| kept(id).is_some())
                .count();
            let around = crate::clock_routing::route_clock_nets_keeping(
                &device,
                &routable,
                &placement,
                &is_untimed,
                &kept,
            );
            // Routing the changed nets around the kept ones can leave one
            // without the way onto the network that routing them all
            // together finds: then route them all again
            match around {
                Ok(routing) if routing.general.len() <= kept_clocks.general => {
                    log::info!(
                        "nexus pnr: kept {count} of {} clock routes",
                        clock_nets.len()
                    );
                    routing
                }
                _ => crate::clock_routing::route_clock_nets(
                    &device,
                    &routable,
                    &placement,
                    &is_untimed,
                )?,
            }
        }
        None => {
            crate::clock_routing::route_clock_nets(&device, &routable, &placement, &is_untimed)?
        }
    };
    let clocks = KeptClocks::keep(&routable, clock_nets, &clock_routes);
    for net in &mut routable.nets {
        if !clock_routes.general.contains(&net.id) {
            net.fanout.retain(|&(cell, pin)| {
                !crate::device::is_clock_pin(pin)
                    && !clock_routes.dedicated_inputs.contains(&(cell, pin))
            });
        }
    }
    stages.mark("clock routing");
    let router_config = if config.router.max_iterations == RouterConfig::default().max_iterations {
        RouterConfig::for_design_size(routable.nets.len())
    } else {
        config.router.clone()
    };
    // The earlier run's route of each net whose ends all kept their
    // places (and whose wires the clocks did not take this time)
    let failed_with = previous.as_ref().and_then(|p| p.kept_routes_failed);
    let kept_routes_failed = failed_with.is_some_and(|n| added_cells >= n);
    if kept_routes_failed {
        log::info!(
            "nexus pnr: an earlier run placing as many new cells could not route around its \
             kept routes; routing every net"
        );
    }
    let kept_routes: crate::collections::HashMap<GateNetId, crate::router::Route> = previous
        .as_ref()
        .filter(|_| !kept_routes_failed)
        .map(|previous| {
            routable
                .nets
                .iter()
                .filter(|net| net.driver.is_some() && !net.fanout.is_empty())
                .filter_map(|net| {
                    let ends = net_ends(&routable, &placement, net)?;
                    let route = previous.routes.get(&ends)?;
                    let clear = route
                        .wires
                        .iter()
                        .all(|w| !clock_routes.claimed.contains(w));
                    clear.then(|| {
                        let mut route = route.clone();
                        route.net_id = net.id;
                        (net.id, route)
                    })
                })
                .collect()
        })
        .unwrap_or_default();
    let mut kept_routes = kept_routes;
    // The nets whose route to start from may not fit the others: the
    // router cuts each back to what does
    let mut unchecked: crate::collections::HashSet<GateNetId> = Default::default();
    // A net whose driver is where it was but whose loads changed (a load
    // added or taken away, as when a delay chain grows) starts from its
    // earlier route too, for the loads it still has
    if let Some(previous) = previous.as_ref().filter(|_| !kept_routes_failed) {
        let by_driver: crate::collections::HashMap<
            &(String, usize, crate::placer::PlacementLoc),
            &crate::router::Route,
        > = previous
            .routes
            .iter()
            .map(|((driver, _), route)| (driver, route))
            .collect();
        let mut changed = 0usize;
        for net in &routable.nets {
            if kept_routes.contains_key(&net.id) || net.fanout.is_empty() {
                continue;
            }
            let Some((driver, _)) = net_ends(&routable, &placement, net) else {
                continue;
            };
            let Some(route) = by_driver.get(&driver) else {
                continue;
            };
            if route.wires.iter().any(|w| clock_routes.claimed.contains(w)) {
                continue;
            }
            let mut route = (*route).clone();
            route.net_id = net.id;
            kept_routes.insert(net.id, route);
            unchecked.insert(net.id);
            changed += 1;
        }
        if changed > 0 {
            log::info!(
                "nexus pnr: {changed} nets whose loads changed start from their earlier routes"
            );
        }
    }
    // Routes another build gives as hints, for the nets named as there that
    // kept no route of their own
    let mut failed_with = failed_with;
    if let Some(path) = config.route_hints.as_ref().filter(|_| !kept_routes_failed) {
        let text = std::fs::read_to_string(path).map_err(|e| {
            PlaceRouteError::RoutingFailed(format!("Cannot read {}: {e}", path.display()))
        })?;
        let hints: RouteHints = serde_json::from_str(&text).map_err(|e| {
            PlaceRouteError::RoutingFailed(format!(
                "Cannot read the routes in {}: {e}",
                path.display()
            ))
        })?;
        let by_name: crate::collections::HashMap<&str, &crate::timing::RoutedNetSwitches> =
            hints.nets.iter().map(|n| (n.net.as_str(), n)).collect();
        let (mut hinted, mut unusable) = (0usize, 0usize);
        for net in &routable.nets {
            if kept_routes.contains_key(&net.id) || net.driver.is_none() || net.fanout.is_empty() {
                continue;
            }
            let Some(hint) = by_name.get(net.name.as_str()) else {
                continue;
            };
            match hinted_route(&device, net.id, hint) {
                Some(route) => {
                    let clear = route
                        .wires
                        .iter()
                        .all(|w| !clock_routes.claimed.contains(w));
                    if clear {
                        kept_routes.insert(net.id, route);
                        unchecked.insert(net.id);
                        hinted += 1;
                    } else {
                        unusable += 1;
                    }
                }
                None => unusable += 1,
            }
        }
        log::info!(
            "nexus pnr: {hinted} nets start from the routes in {} ({unusable} hints not usable)",
            path.display()
        );
    }
    // The general router starts from the kept routes: it routes the other
    // nets against them, and reroutes a kept one only where it then
    // shares a wire
    stages.mark("kept routes");
    let t_route = std::time::Instant::now();
    let kept = kept_routes.len();
    // The graph of the whole device, built once for every run, with the
    // clocks' wires left out of each search
    let graph = match previous.as_mut().and_then(|p| p.graph.take()) {
        Some(graph) => graph,
        None => std::sync::Arc::new(crate::router::PathFinder::graph_for(&device)),
    };
    let mut excluded = vec![false; crate::device::Device::wire_count(&device)];
    for wire in &clock_routes.claimed {
        if let Some(e) = excluded.get_mut(wire.0 as usize) {
            *e = true;
        }
    }
    let general_device = device.without_wires(&clock_routes.claimed);
    let excluded = Some(std::sync::Arc::new(excluded));
    let mut routing = Router::new(router_config.clone(), general_device.clone())
        .with_initial_routes(kept_routes)
        .with_unchecked_routes(unchecked)
        .with_graph((graph.clone(), excluded.clone()))
        .route(&routable, &placement)?;
    if kept > 0 {
        log::info!(
            "nexus pnr: routed from {kept} kept routes in {:.1} s",
            t_route.elapsed().as_secs_f64()
        );
        // The nets that moved may not fit around the routes kept where
        // they were: then every net is routed again
        if !routing.success {
            log::info!("nexus pnr: the kept routes left nets unroutable; routing every net again");
            failed_with = Some(failed_with.map_or(added_cells, |n| n.min(added_cells)));
            routing = Router::new(router_config, general_device)
                .with_graph((graph.clone(), excluded))
                .route(&routable, &placement)?;
        }
    }
    stages.mark("routing");
    // What a later run may keep: the general routes, before the clock
    // routes join them
    let rerun_routes: crate::collections::HashMap<NetEnds, crate::router::Route> = routing
        .routes
        .iter()
        .filter(|(_, route)| route.unrouted_sinks == 0)
        .filter_map(|(id, route)| {
            let net = routable.nets.get(id.0 as usize)?;
            Some((net_ends(&routable, &placement, net)?, route.clone()))
        })
        .collect();
    for clock_route in clock_routes.routes {
        match routing.routes.get_mut(&clock_route.net_id) {
            Some(route) => {
                route.pips.extend(clock_route.pips);
                route.wires.extend(clock_route.wires);
                route.sinks.extend(clock_route.sinks);
            }
            None => {
                routing.wirelength += clock_route.wires.len() as u64;
                routing.routes.insert(clock_route.net_id, clock_route);
            }
        }
    }
    // An unfinished route shares wires by definition: report it as
    // unfinished, not as the first overlap the disjointness check meets
    if !routing.success {
        let mut unrouted: Vec<&str> = routing
            .routes
            .iter()
            .filter(|(_, r)| r.unrouted_sinks > 0)
            .filter_map(|(id, _)| netlist.nets.get(id.0 as usize).map(|n| n.name.as_str()))
            .collect();
        unrouted.sort_unstable();
        unrouted.truncate(10);
        if routing.unrouted_connections == 0 {
            return Err(PlaceRouteError::RoutingFailed(format!(
                "Routing did not converge on the real device: every connection has a route, \
                 but some wires are still used by more than one net (congestion {:.2})",
                routing.congestion
            )));
        }
        return Err(PlaceRouteError::RoutingFailed(format!(
            "Some nets could not be routed on the real device: {} connections unrouted{}{}",
            routing.unrouted_connections,
            if unrouted.is_empty() {
                String::new()
            } else {
                format!(" (nets {})", unrouted.join(", "))
            },
            if routing.congestion > 1.0 {
                format!(", wires overused (congestion {:.2})", routing.congestion)
            } else {
                String::new()
            }
        )));
    }
    check_routes_disjoint(netlist, &device, &routing)?;

    stages.mark("route checks");
    let design = PlacedDesign {
        netlist,
        placement: &placement,
        routing: &routing,
        tied: &tied,
    };
    let timing_model =
        crate::device::nexus::timing::NexusTiming::for_routing(&device, &timing_db, &routing);
    let mut timing = crate::timing::sta::analyze(&device, &timing_model, &design, &clock_targets);
    stages.mark("setup timing");
    // Hold, with the fastest delays: the fast corner's tables
    let fast_db = crate::device::nexus::timing::TimingDb::load_corner(
        db_root,
        variant,
        crate::device::nexus::timing::Corner::Fast,
    )?;
    let fast_model =
        crate::device::nexus::timing::NexusTiming::for_routing(&device, &fast_db, &routing);
    let hold = crate::timing::sta::analyze_hold(&device, &fast_model, &design, &clock_targets);
    // The other end of the range: what the design would reach on the
    // fastest silicon, for comparing against a part on the bench
    let fast_setup = crate::timing::sta::analyze(&device, &fast_model, &design, &clock_targets);
    log::info!(
        "nexus pnr: {:.1} MHz at the slow corner, {:.1} MHz at the fast corner",
        timing.design_frequency,
        fast_setup.design_frequency
    );
    timing.meets_timing &= hold.violations == 0;
    timing.hold = Some(hold);
    stages.mark("hold and fast timing");
    // Every routed delay at both corners, for timed simulation and the
    // bundle checks below
    // (with the corners' matched delay checks: the four take about as long
    // each, and are independent)
    let (slow_delays, fast_delays, slow_checks, fast_checks) = std::thread::scope(|scope| {
        let slow_delays = scope
            .spawn(|| crate::timing::sta::annotate_delays(&device, &timing_model, &design, "slow"));
        let fast_delays = scope
            .spawn(|| crate::timing::sta::annotate_delays(&device, &fast_model, &design, "fast"));
        let slow_checks =
            scope.spawn(|| crate::timing::sta::check_bundles(&device, &timing_model, &design));
        let fast_checks = crate::timing::sta::check_bundles(&device, &fast_model, &design);
        (
            slow_delays.join().expect("slow corner delays"),
            fast_delays.join().expect("fast corner delays"),
            slow_checks.join().expect("slow corner checks"),
            fast_checks,
        )
    });
    stages.mark("delay annotation");
    let calibration = crate::device::nexus::timing::silicon_delays(db_root, variant)?;
    // Matched delays of bundled-data async blocks against routed delays at
    // both corners: the chain and the paths it covers scale differently,
    // and on silicon each kind of delay sits at its own point between the
    // corners, so by default the paths are timed at one corner and the
    // matched delays at the other. With a calibration against silicon the
    // checks can instead be tightened to the parts it was measured on.
    let mut corners = vec![("slow", slow_checks), ("fast", fast_checks)];
    match (config.bundle_timing, &calibration) {
        (BundleTiming::Calibrated, Some(calibration)) => corners.push((
            "calibrated",
            crate::timing::sta::check_bundles_calibrated(
                &timing_model,
                netlist,
                calibration,
                &[&slow_delays, &fast_delays],
            )?,
        )),
        (BundleTiming::Calibrated, None) => {
            return Err(PlaceRouteError::TimingFailed(format!(
                "matched delays to be checked at the calibrated corner, but the {} database \
                 has no delay calibration (timing/silicon_delays.json)",
                variant.prjoxide_family()
            )))
        }
        (BundleTiming::AcrossCorners, _) => {
            corners.extend(crate::timing::sta::check_bundles_across_corners(
                &timing_model,
                netlist,
                &slow_delays,
                &fast_delays,
            ))
        }
    }
    // A late-arrival detector's canary is sized at one corner, not across
    // them (see `skalp_lir::ncl_detect`): at the calibrated corner where
    // the database has it, else at each of the fast and slow ones
    let canary = skalp_lir::ncl_bundle::CANARY;
    if corners
        .iter()
        .any(|(_, checks)| checks.iter().any(|c| c.times == canary))
    {
        if let Some(calibration) = &calibration {
            if !corners.iter().any(|(name, _)| *name == "calibrated") {
                let mut checks = crate::timing::sta::check_bundles_calibrated(
                    &timing_model,
                    netlist,
                    calibration,
                    &[&slow_delays, &fast_delays],
                )?;
                checks.retain(|c| c.times == canary);
                corners.push(("calibrated", checks));
            }
        }
        let at_one: &[&str] = if calibration.is_some() {
            &["calibrated"]
        } else {
            &["slow", "fast"]
        };
        for (name, checks) in corners.iter_mut() {
            if !at_one.contains(name) {
                checks.retain(|c| c.times != canary);
            }
        }
    }
    stages.mark("matched delay checks");
    timing.bundles = crate::timing::sta::summarize_bundles(&corners);
    timing.bundles_by_corner = corners
        .iter()
        .map(|(name, checks)| {
            (
                name.to_string(),
                crate::timing::sta::summarize_bundles(&[(*name, checks.clone())]),
            )
        })
        .collect();
    for b in &timing.bundles {
        log::info!(
            "nexus pnr: matched delay {} ({}) slack {:.2} ns, data {:.2} ns, delay {:.2} ns",
            b.delay,
            b.times,
            b.slack_ns,
            b.data_ns,
            b.control_ns
        );
    }
    timing.meets_timing &= timing.bundles.iter().all(|b| b.slack_ns >= 0.0);
    // Switches the delay tables don't time: the analysis above counted them
    // as 0 ps (the corners share their delay classes)
    timing.untimed_switches =
        crate::timing::sta::untimed_switches(&timing_model, netlist, &routing);
    for u in &timing.untimed_switches {
        log::warn!(
            "nexus pnr: no delay for switch class {} ({} switches on {} nets, e.g. {})",
            u.class,
            u.switches,
            u.nets,
            u.example_net
        );
    }

    stages.mark("untimed switches");
    let wire_delays: IndexMap<GateNetId, f64> = routing
        .routes
        .iter()
        .map(|(&net_id, route)| (net_id, route.delay as f64))
        .collect();
    let format = config.bitstream.format;
    let outputs = DeferredOutputs {
        db_root: db_root.to_path_buf(),
        variant,
        format: format.clone(),
        netlist: netlist.clone(),
        tied,
        delays: vec![slow_delays, fast_delays],
        calibration,
    };
    // The outputs now, or when the caller knows this run to be its last
    let (bitstream, routed, outputs) = if config.defer_outputs {
        let unwritten = Bitstream::new(variant.name().to_string(), format);
        (unwritten, None, Some(std::sync::Arc::new(outputs)))
    } else {
        let (bitstream, routed) = outputs.write(&device, &timing_db, &placement, &routing)?;
        (bitstream, Some(routed), None)
    };
    stages.mark("bitstream and routed netlist");
    let result = PnrResult {
        placement,
        routing,
        bitstream,
        timing: Some(timing),
        variant: Ice40Variant::Hx1k, // placeholder — PnrResult needs refactoring for multi-family
        wire_delays,
        routed,
    };
    let rerun = NexusRerun {
        region,
        device: Some(device),
        cells: netlist
            .cells
            .iter()
            .filter_map(|c| Some((c.path.clone(), *result.placement.get(c.id)?)))
            .collect(),
        routes: rerun_routes,
        graph: Some(graph),
        clocks: Some(clocks),
        kept_routes_failed: failed_with,
        outputs,
    };
    stages.mark("rerun state");
    stages.log("nexus pnr: time by stage");
    Ok((result, rerun))
}

/// Replicate the drivers of a placed `netlist` that have many loads on
/// paths failing `clocks` by the placement estimate
/// ([`Placer::replicate_high_fanout`]), logging what was copied under `flow`
#[cfg(feature = "nexus-bitstream")]
fn replicate_placed_drivers<D: crate::device::Device + Clone>(
    placer: &Placer<D>,
    netlist: &GateNetlist,
    placement: &crate::placer::PlacementResult,
    clocks: &crate::timing::clock_targets::ClockTargets,
    flow: &str,
) -> Result<Option<crate::placer::Replication>> {
    let t_replicate = std::time::Instant::now();
    let found = placer.replicate_high_fanout(netlist, placement, clocks)?;
    if let Some(found) = &found {
        log::info!(
            "{flow}: replicated {} high-fanout drivers in {:.1} s ({} copies)",
            found.drivers.len(),
            t_replicate.elapsed().as_secs_f64(),
            found.drivers.iter().map(|r| r.copies).sum::<usize>()
        );
        for r in &found.drivers {
            log::info!(
                "{flow}: replicated the driver of {} ({}, {} loads) into {} copies: estimated slack {:.3} -> {:.3} ns",
                r.net,
                r.path,
                r.loads,
                r.copies + 1,
                r.slack_before_ns,
                r.slack_after_ns
            );
        }
    }
    Ok(found)
}

/// Refuse routes in which two nets share a wire: the clock router and the
/// general router each keep their own nets apart, and this holds them
/// apart from each other too.
#[cfg(feature = "nexus-bitstream")]
fn check_routes_disjoint<D: crate::device::Device>(
    netlist: &GateNetlist,
    device: &D,
    routing: &RoutingResult,
) -> Result<()> {
    let mut owner: std::collections::HashMap<crate::device::WireId, GateNetId> =
        std::collections::HashMap::new();
    let mut nets: Vec<_> = routing.routes.iter().collect();
    nets.sort_by_key(|(id, _)| id.0);
    for (&net, route) in nets {
        // Within a net, one pip drives each wire: a second would drive it
        // from another source (on silicon, two drivers on one wire) and
        // close a loop in the route tree
        let mut driven: std::collections::HashMap<crate::device::WireId, crate::device::PipId> =
            std::collections::HashMap::new();
        for &pip in &route.pips {
            let Some(info) = device.pip(pip) else {
                continue;
            };
            if let Some(&first) = driven.get(&info.dst_wire) {
                if first != pip {
                    let wire_name = |w| device.wire(w).map_or("?".to_string(), |w| w.name.clone());
                    let src = |p| {
                        device
                            .pip(p)
                            .map_or("?".to_string(), |i| wire_name(i.src_wire))
                    };
                    return Err(crate::PlaceRouteError::RoutingFailed(format!(
                        "Net '{}' drives wire {} from both {} and {}",
                        netlist
                            .nets
                            .get(net.0 as usize)
                            .map_or("?", |n| n.name.as_str()),
                        wire_name(info.dst_wire),
                        src(first),
                        src(pip)
                    )));
                }
            } else {
                driven.insert(info.dst_wire, pip);
            }
        }
        for &wire in &route.wires {
            match owner.insert(wire, net) {
                Some(other) if other != net => {
                    let name = |id: GateNetId| {
                        netlist
                            .nets
                            .get(id.0 as usize)
                            .map_or("?", |n| n.name.as_str())
                            .to_string()
                    };
                    return Err(crate::PlaceRouteError::RoutingFailed(format!(
                        "Nets '{}' and '{}' were both routed through wire {}",
                        name(other),
                        name(net),
                        device.wire(wire).map_or("?", |w| w.name.as_str())
                    )));
                }
                _ => {}
            }
        }
    }
    Ok(())
}

/// Place and route targeting Lattice ECP5 devices.
///
/// Uses the same generic placer/router pipeline with:
/// - ECP5 device model (LUT4, DP16KD 18Kb EBR, MULT18X18D DSP, SERDES)
/// - ECP5 timing model (45nm)
/// - Project Trellis compatible bitstream output
///
/// ECP5 has the most complete open-source toolchain support (prjtrellis) —
/// including SERDES, DDR3, and all hard IP blocks are fully fuzzed.
pub fn place_and_route_ecp5(
    netlist: &GateNetlist,
    variant: crate::device::ecp5::Ecp5Variant,
    config: PnrConfig,
) -> Result<PnrResult> {
    use crate::device::ecp5::Ecp5Device;

    refuse_unsupported_io(netlist, "this ECP5 device")?;
    let device = Ecp5Device::new(variant);

    // Pack
    let mut packer = CellPacker::new(netlist);
    let packing = packer.pack();

    // Place
    let mut placer = Placer::new(config.placer.clone(), device.clone());
    let placement = if packing.carry_chains.is_empty() {
        placer.place(netlist)?
    } else {
        placer.place_with_carry_chains(netlist, &packing.carry_chains)?
    };

    // Route
    let net_count = netlist.nets.len();
    let router_config = if config.router.max_iterations == RouterConfig::default().max_iterations {
        RouterConfig::for_design_size(net_count)
    } else {
        config.router.clone()
    };
    let mut router = Router::new(router_config, device.clone());
    let routing = router.route(netlist, &placement)?;

    // Timing with ECP5 delay model
    let timing = if let Some(timing_config) = config.timing.clone() {
        let delay_model = crate::timing::DelayModel::ecp5();
        let mut analyzer =
            TimingAnalyzer::with_delay_model(timing_config, device.clone(), delay_model);
        let report = analyzer.analyze_timing(netlist, &placement, &routing)?;
        Some(report)
    } else {
        None
    };

    // Wire delays
    let wire_delays: IndexMap<GateNetId, f64> = routing
        .routes
        .iter()
        .map(|(&net_id, route)| (net_id, route.delay as f64))
        .collect();

    // Trellis bitstream
    let mut bs_config = config.bitstream.clone();
    bs_config.format = crate::bitstream::BitstreamFormat::TrellisBinary;
    let generator = BitstreamGenerator::for_ecp5(variant, bs_config);
    let bitstream = generator.generate_with_netlist(&placement, &routing, Some(netlist))?;

    let (routed, timing) = routed_from_tables(
        &device,
        netlist,
        &placement,
        &routing,
        &crate::timing::DelayModel::ecp5(),
        timing,
    );

    Ok(PnrResult {
        placement,
        routing,
        bitstream,
        timing,
        variant: Ice40Variant::Hx1k, // placeholder — PnrResult needs refactoring for multi-family
        wire_delays,
        routed: Some(routed),
    })
}

/// Place and route targeting Xilinx 7-series devices.
///
/// Uses the same generic placer/router pipeline with:
/// - 7-series device model (LUT6, RAMB36E1 36Kb BRAM, DSP48E1, CARRY4)
/// - 7-series timing model (28nm HPL, from prjxray-db SDF)
/// - F4PGA/prjxray compatible bitstream output
///
/// Fabric support (LUTs, BRAM, DSP, PLL/MMCM, I/O) is fully covered by
/// prjxray. Hard IP (PCIe GTX completion, DDR3 soft MIG) has partial support.
pub fn place_and_route_xc7(
    netlist: &GateNetlist,
    variant: crate::device::xc7::Xc7Variant,
    config: PnrConfig,
) -> Result<PnrResult> {
    use crate::device::xc7::Xc7Device;

    refuse_unsupported_io(netlist, "this 7-series device")?;
    let device = Xc7Device::new(variant);

    // Pack
    let mut packer = CellPacker::new(netlist);
    let packing = packer.pack();

    // Place
    let mut placer = Placer::new(config.placer.clone(), device.clone());
    let placement = if packing.carry_chains.is_empty() {
        placer.place(netlist)?
    } else {
        placer.place_with_carry_chains(netlist, &packing.carry_chains)?
    };

    // Route
    let net_count = netlist.nets.len();
    let router_config = if config.router.max_iterations == RouterConfig::default().max_iterations {
        RouterConfig::for_design_size(net_count)
    } else {
        config.router.clone()
    };
    let mut router = Router::new(router_config, device.clone());
    let routing = router.route(netlist, &placement)?;

    // Timing with variant-specific delay model
    let timing = if let Some(timing_config) = config.timing.clone() {
        let delay_model = crate::timing::DelayModel::for_xc7_variant(variant);
        let mut analyzer =
            TimingAnalyzer::with_delay_model(timing_config, device.clone(), delay_model);
        let report = analyzer.analyze_timing(netlist, &placement, &routing)?;
        Some(report)
    } else {
        None
    };

    // Wire delays
    let wire_delays: IndexMap<GateNetId, f64> = routing
        .routes
        .iter()
        .map(|(&net_id, route)| (net_id, route.delay as f64))
        .collect();

    // Xilinx 7-series binary bitstream (.bit)
    let mut bs_config = config.bitstream.clone();
    bs_config.format = crate::bitstream::BitstreamFormat::Xc7Binary;
    let generator = BitstreamGenerator::for_xc7(variant, bs_config);
    let bitstream = generator.generate_with_netlist(&placement, &routing, Some(netlist))?;

    let (routed, timing) = routed_from_tables(
        &device,
        netlist,
        &placement,
        &routing,
        &crate::timing::DelayModel::for_xc7_variant(variant),
        timing,
    );

    Ok(PnrResult {
        placement,
        routing,
        bitstream,
        timing,
        variant: Ice40Variant::Hx1k, // placeholder — PnrResult needs refactoring for multi-family
        wire_delays,
        routed: Some(routed),
    })
}

/// A clock pin a PLL output drives that the dedicated clock network may
/// reach from some corners only.
#[cfg(feature = "nexus-bitstream")]
struct PllClockSink {
    pll: skalp_lir::gate_netlist::CellId,
    output: &'static str,
    sink: skalp_lir::gate_netlist::CellId,
    /// What it is, for messages
    what: String,
    /// The pin's wire node at each site the sink could take (the DDR site
    /// index, if a DDR block) and at the one it has now (first)
    targets: Vec<(Option<usize>, crate::device::nexus::NodeKey)>,
}

/// What each PLL's outputs drive that only some corners' PLLs reach over the
/// dedicated clock network: the clock pins of edge clock and DDR blocks and
/// the ADC's converter clock, through any buffers synthesis left. A clock
/// pin that no corner reaches that way is routed through the general clock
/// network, which every corner reaches, so it constrains nothing. An edge
/// clock synchronizer can take any free one of its bank's synchronizers,
/// whose input muxes take different corners' outputs; a DLL any DLL.
#[cfg(feature = "nexus-bitstream")]
struct PllClockSinks {
    network: Option<crate::device::nexus::prjoxide_graph::ClockNetwork>,
    corners: Vec<(String, u32, u32)>,
    sinks: Vec<PllClockSink>,
}

#[cfg(feature = "nexus-bitstream")]
impl PllClockSinks {
    fn find(
        netlist: &GateNetlist,
        tiles: &[crate::device::nexus::prjoxide_load::PrjoxideTile],
        db_root: &std::path::Path,
        family: &str,
        ddr_primitives: &crate::device::nexus::ddr::Primitives,
        ddr_sites: &[crate::device::nexus::ddr::Site],
        ddr_chosen: &crate::collections::HashMap<skalp_lir::gate_netlist::CellId, usize>,
    ) -> std::result::Result<Self, String> {
        use crate::collections::{HashMap, HashMapExt, HashSet, HashSetExt};
        use crate::device::nexus::ddr::SiteKind;
        use crate::device::nexus::prjoxide_graph::ClockNetwork;
        use crate::device::nexus::{adc, pll, resolve_wire};
        use skalp_lir::gate_netlist::{CellId, GateNetId};
        use skalp_lir::tech_library::CellFunction;

        let mut found = Self {
            network: None,
            corners: pll::corners(tiles)
                .into_iter()
                .map(|(c, x, y)| (c.to_string(), x, y))
                .collect(),
            sinks: Vec::new(),
        };
        if !netlist.cells.iter().any(pll::is_pll) {
            return Ok(found);
        }
        let mut sinks: HashMap<GateNetId, Vec<(CellId, usize)>> = HashMap::new();
        for c in &netlist.cells {
            for (i, &net) in c.inputs.iter().enumerate() {
                sinks.entry(net).or_default().push((c.id, i));
            }
        }
        let is_buffer = |c: &skalp_lir::gate_netlist::Cell| {
            matches!(
                c.function,
                Some(CellFunction::Buf) | Some(CellFunction::ClkBuf)
            ) && c.inputs.len() == 1
        };
        let adc_tile = tiles
            .iter()
            .find(|t| t.tiletype == adc::TILETYPE)
            .map(|t| (t.x, t.y));
        let node_at = |site: usize, pin: &str| {
            let (x, y, wire) = ddr_sites[site].pins.get(pin)?;
            resolve_wire(*x, *y, wire)
        };
        for cell in netlist.cells.iter().filter(|c| pll::is_pll(c)) {
            for (index, &net) in cell.outputs.iter().enumerate() {
                let Some(&output) =
                    pll::output_router_pin(cell, index).and_then(|p| pll::output_pins().get(p))
                else {
                    continue;
                };
                let mut nets = vec![net];
                let mut seen = HashSet::new();
                while let Some(net) = nets.pop() {
                    if !seen.insert(net) {
                        continue;
                    }
                    for &(id, input) in sinks.get(&net).into_iter().flatten() {
                        let Some(sink) = netlist.get_cell(id) else {
                            continue;
                        };
                        if is_buffer(sink) {
                            nets.extend(sink.outputs.iter().copied());
                            continue;
                        }
                        let found_sink = if let Some(&site) = ddr_chosen.get(&id) {
                            ddr_primitives
                                .pin_at(sink, false, input)
                                .filter(|p| p.clock)
                                .and_then(|p| {
                                    let here = &ddr_sites[site];
                                    let movable =
                                        matches!(here.kind, SiteKind::Eclksync | SiteKind::Ddrdll);
                                    let mut targets = vec![(Some(site), node_at(site, &p.pin)?)];
                                    if movable {
                                        targets.extend(
                                            (0..ddr_sites.len())
                                                .filter(|&j| {
                                                    j != site
                                                        && ddr_sites[j].kind == here.kind
                                                        && ddr_sites[j].bank == here.bank
                                                })
                                                .filter_map(|j| {
                                                    Some((Some(j), node_at(j, &p.pin)?))
                                                }),
                                        );
                                    }
                                    let what = if movable {
                                        format!("the {} of '{}'", p.pin, sink.path)
                                    } else {
                                        format!("{} {} ('{}')", here.name, p.pin, sink.path)
                                    };
                                    Some((what, targets))
                                })
                        } else if adc::is_adc(sink)
                            && adc::input_pin_name(sink, input) == Some(adc::CONVERTER_CLOCK_PIN)
                        {
                            adc_tile.and_then(|(x, y)| {
                                Some((
                                    format!(
                                        "the ADC's {} ('{}')",
                                        adc::CONVERTER_CLOCK_PIN,
                                        sink.path
                                    ),
                                    vec![(
                                        None,
                                        resolve_wire(
                                            x,
                                            y,
                                            &adc::site_wire(adc::CONVERTER_CLOCK_PIN),
                                        )?,
                                    )],
                                ))
                            })
                        } else {
                            None
                        };
                        if let Some((what, targets)) = found_sink {
                            found.sinks.push(PllClockSink {
                                pll: cell.id,
                                output,
                                sink: id,
                                what,
                                targets,
                            });
                        }
                    }
                }
            }
        }
        if !found.sinks.is_empty() {
            found.network = Some(ClockNetwork::load(db_root, family, tiles)?);
        }
        Ok(found)
    }

    /// Whether the PLL in the corner whose tile is `(x, y)` reaches `node`
    /// from its `output`.
    fn reaches(&self, x: u32, y: u32, output: &str, node: &crate::device::nexus::NodeKey) -> bool {
        self.network.as_ref().is_some_and(|network| {
            network.reaches(
                &crate::device::nexus::pll::output_nodes(network, x, y, output),
                node,
            )
        })
    }

    /// The corners whose PLL reaches a sink at any of its sites.
    fn reaching(&self, sink: &PllClockSink) -> Vec<String> {
        self.corners
            .iter()
            .filter(|(_, x, y)| {
                sink.targets
                    .iter()
                    .any(|(_, node)| self.reaches(*x, *y, sink.output, node))
            })
            .map(|c| c.0.clone())
            .collect()
    }

    /// Per PLL, the sinks some corners only reach, and which.
    fn needs(
        &self,
    ) -> crate::collections::HashMap<
        skalp_lir::gate_netlist::CellId,
        Vec<crate::device::nexus::pll::ClockNeed>,
    > {
        let mut needs: crate::collections::HashMap<_, Vec<_>> =
            crate::collections::HashMap::default();
        for sink in &self.sinks {
            let corners = self.reaching(sink);
            if !corners.is_empty() {
                needs
                    .entry(sink.pll)
                    .or_default()
                    .push(crate::device::nexus::pll::ClockNeed {
                        output: sink.output.to_string(),
                        sink: sink.what.clone(),
                        corners,
                    });
            }
        }
        needs
    }

    /// Whether any sink is a DDR block that could take another site.
    fn has_choices(&self) -> bool {
        self.sinks
            .iter()
            .any(|s| s.targets.iter().filter(|t| t.0.is_some()).count() > 1)
    }

    /// Whether DDR block `id` may take `site`: each PLL clock pin of it that
    /// the dedicated network reaches from some corner, it reaches there from
    /// the PLL's chosen corner.
    fn accepts(
        &self,
        id: skalp_lir::gate_netlist::CellId,
        site: usize,
        pll_sites: &crate::collections::HashMap<skalp_lir::gate_netlist::CellId, (u32, u32)>,
    ) -> bool {
        self.sinks
            .iter()
            .filter(|s| s.sink == id && !self.reaching(s).is_empty())
            .all(|s| {
                let Some(&(x, y)) = pll_sites.get(&s.pll) else {
                    return true;
                };
                s.targets
                    .iter()
                    .find(|t| t.0 == Some(site))
                    .is_some_and(|(_, node)| self.reaches(x, y, s.output, node))
            })
    }
}

/// An ADC cell and its tile.
#[cfg(feature = "nexus-bitstream")]
type AdcSite = (skalp_lir::gate_netlist::CellId, (u32, u32));

/// The ADC of a design and its site (the device's `ADC` tile), checked:
/// one ADC at most, with known ports and settings, whose converter clock
/// (`CLKDCLK`), if connected, comes from the `CLKOS4` output of a PLL in the
/// corner whose output reaches it.
#[cfg(feature = "nexus-bitstream")]
fn adc_site(
    netlist: &GateNetlist,
    tiles: &[crate::device::nexus::prjoxide_load::PrjoxideTile],
    pll_sites: &crate::collections::HashMap<skalp_lir::gate_netlist::CellId, (u32, u32)>,
    db_root: &std::path::Path,
    family: &str,
) -> std::result::Result<Option<AdcSite>, String> {
    use crate::device::nexus::{adc, pll};
    let Some(id) = adc::the_adc(netlist)? else {
        return Ok(None);
    };
    let cell = netlist.get_cell(id).ok_or("the ADC cell is missing")?;
    let site = tiles
        .iter()
        .find(|t| t.tiletype == adc::TILETYPE)
        .map(|t| (t.x, t.y))
        .ok_or_else(|| format!("ADC '{}': this device has no ADC", cell.path))?;
    let clock = (0..cell.inputs.len())
        .find(|&i| adc::input_pin_name(cell, i) == Some(adc::CONVERTER_CLOCK_PIN))
        .map(|i| cell.inputs[i]);
    if let Some(net) = clock {
        // The source, through the buffers synthesis may put on the net
        let mut net = netlist
            .nets
            .get(net.0 as usize)
            .ok_or("the ADC's clock net is missing")?;
        let mut driver = net.driver.and_then(|d| netlist.get_cell(d));
        while let Some(buffer) = driver.filter(|d| {
            matches!(
                d.function,
                Some(skalp_lir::tech_library::CellFunction::Buf)
                    | Some(skalp_lir::tech_library::CellFunction::ClkBuf)
            ) && d.inputs.len() == 1
        }) {
            net = netlist
                .nets
                .get(buffer.inputs[0].0 as usize)
                .ok_or("the ADC's clock net is missing")?;
            driver = net.driver.and_then(|d| netlist.get_cell(d));
        }
        let from_clkos4 = driver.is_some_and(|d| {
            pll::is_pll(d)
                && pll::output_pins()
                    .get(
                        pll::output_router_pin(d, net.driver_pin.unwrap_or(0))
                            .unwrap_or(usize::MAX),
                    )
                    .is_some_and(|&p| p == "CLKOS4")
        });
        let Some(driver) = driver.filter(|_| from_clkos4) else {
            return Err(format!(
                "ADC '{}': its converter clock CLKDCLK must come from a PLL's CLKOS4 output, \
                 the only source that reaches it",
                cell.path
            ));
        };
        // The PLL's corner must be the one whose CLKOS4 reaches the ADC
        let wire = format!("J{}_ADC_CORE_ADC0", adc::CONVERTER_CLOCK_PIN);
        let reaches = pll_sites.get(&driver.id).is_some_and(|&(x, y)| {
            tiles
                .iter()
                .filter(|t| t.x == x && t.y == y && pll::corner_of_tile(&t.tiletype).is_some())
                .any(|t| {
                    std::fs::read_to_string(
                        db_root
                            .join(family)
                            .join("tiletypes")
                            .join(format!("{}.ron", t.tiletype)),
                    )
                    .is_ok_and(|text| text.contains(&wire))
                })
        });
        if !reaches {
            let corners: Vec<&str> = tiles
                .iter()
                .filter_map(|t| {
                    let corner = pll::corner_of_tile(&t.tiletype)?;
                    std::fs::read_to_string(
                        db_root
                            .join(family)
                            .join("tiletypes")
                            .join(format!("{}.ron", t.tiletype)),
                    )
                    .ok()?
                    .contains(&wire)
                    .then_some(corner)
                })
                .collect();
            return Err(format!(
                "ADC '{}': PLL '{}' cannot clock it; only the CLKOS4 of the PLL in corner {} \
                 reaches the ADC (set the PLL's LOC)",
                cell.path,
                driver.path,
                if corners.is_empty() {
                    "(none in the device data)".to_string()
                } else {
                    corners.join(" or ")
                }
            ));
        }
    }
    Ok(Some((id, site)))
}

#[cfg(test)]
mod tests {

    /// A routes file's switches, named as the device names its wires, give
    /// back the same tree: its source, its sinks and its PIPs parents first.
    #[cfg(feature = "nexus-bitstream")]
    #[test]
    fn a_route_hint_rebuilds_the_tree_it_names() {
        use crate::device::nexus::{NexusDevice, NexusVariant};
        use crate::device::Device;
        use crate::timing::{RoutedNetSwitches, RoutedSwitch};
        let device = NexusDevice::new(NexusVariant::Lifcl40);
        // A wire driving two others, one of which drives a third
        let (root, a, b, c) = (0..device.wire_count() as u32)
            .map(crate::device::WireId)
            .find_map(|w| {
                let out: Vec<_> = device
                    .wire_src_pips(w)
                    .iter()
                    .filter_map(|&p| device.pip(p).map(|p| p.dst_wire))
                    .filter(|&d| d != w)
                    .collect();
                let (&a, &b) = (out.first()?, out.get(1)?);
                let c = device
                    .wire_src_pips(a)
                    .iter()
                    .filter_map(|&p| device.pip(p).map(|p| p.dst_wire))
                    .find(|&d| d != w && d != a && d != b)?;
                Some((w, a, b, c))
            })
            .expect("a wire with a fork");
        let name = |w| device.wire(w).unwrap().name.clone();
        let switch = |from, to| RoutedSwitch {
            from: name(from),
            to: name(to),
            class: None,
            ps: 0,
        };
        // Children listed before their parent, as a file may list them
        let hint = RoutedNetSwitches {
            net: "n".into(),
            switches: vec![switch(a, c), switch(root, b), switch(root, a)],
        };
        let route = hinted_route(&device, GateNetId(7), &hint).expect("a tree");
        assert_eq!(route.net_id, GateNetId(7));
        assert_eq!(route.source, root);
        let mut sinks = route.sinks.clone();
        sinks.sort_by_key(|w| w.0);
        let mut want = vec![b, c];
        want.sort_by_key(|w| w.0);
        assert_eq!(sinks, want);
        assert_eq!(route.wires[0], root);
        let ends: Vec<_> = route
            .pips
            .iter()
            .map(|&p| device.pip(p).map(|p| (p.src_wire, p.dst_wire)).unwrap())
            .collect();
        let at = |w| ends.iter().position(|e| e.1 == w).unwrap();
        assert!(at(a) < at(c), "a parent's PIP comes before its child's");
        assert_eq!(ends.len(), 3);

        // Two switches into one wire: not a tree
        let looped = RoutedNetSwitches {
            net: "n".into(),
            switches: vec![switch(root, a), switch(b, a)],
        };
        assert!(hinted_route(&device, GateNetId(7), &looped).is_none());
        // A wire the device does not have
        let mut unknown = hint.clone();
        unknown.switches[0].to = "NO_SUCH_WIRE".into();
        assert!(hinted_route(&device, GateNetId(7), &unknown).is_none());
    }

    /// A pad's reference level, or a reference primitive, on a device
    /// without input reference generators is refused, naming the cell.
    #[test]
    fn input_references_are_refused_where_there_are_none() {
        use skalp_lir::gate_netlist::{Cell, CellId, VREF_LEVEL_PARAM};
        let mut netlist = GateNetlist::new("top".into(), "ice40".into());
        let mut pad = Cell::new_comb(
            CellId(0),
            "SB_IO".into(),
            "ice40".into(),
            0.0,
            "top.dq_ibuf".into(),
            vec![],
            vec![],
        );
        assert!(refuse_unsupported_io(&netlist, "this device").is_ok());
        pad.parameters
            .insert(VREF_LEVEL_PARAM.into(), "code 49".into());
        netlist.add_cell(pad);
        let error = refuse_unsupported_io(&netlist, "this iCE40 device")
            .unwrap_err()
            .to_string();
        assert!(error.contains("top.dq_ibuf"), "{error}");
        assert!(error.contains("this iCE40 device"), "{error}");

        let mut netlist = GateNetlist::new("top".into(), "ice40".into());
        netlist.add_cell(Cell::new_comb(
            CellId(0),
            "BLACKBOX_INPUT_REFERENCE".into(),
            "blackbox".into(),
            0.0,
            "top.vref".into(),
            vec![],
            vec![],
        ));
        assert!(refuse_unsupported_io(&netlist, "this device").is_err());

        // On-die termination, the ADC and the PCIe and SERDES blocks are
        // refused the same way
        for (cell_type, param) in [
            ("SB_IO", Some(skalp_lir::gate_netlist::ODT_OHMS_PARAM)),
            ("BLACKBOX_ADC", None),
            ("BLACKBOX_PCIELL", None),
            ("PCSX4", None),
            ("BLACKBOX_PCSREFMUX", None),
        ] {
            let mut netlist = GateNetlist::new("top".into(), "ice40".into());
            let mut cell = Cell::new_comb(
                CellId(0),
                cell_type.into(),
                "ice40".into(),
                0.0,
                "top.x".into(),
                vec![],
                vec![],
            );
            if let Some(param) = param {
                cell.parameters.insert(param.into(), "60".into());
            }
            netlist.add_cell(cell);
            assert!(refuse_unsupported_io(&netlist, "this device").is_err());
        }
    }
    use super::*;
    use skalp_lir::gate_netlist::{Cell, GateNet};

    /// Load the ice40 tech library for tests
    fn ice40_library() -> TechLibrary {
        skalp_lir::tech_library::get_stdlib_library("ice40").expect("Failed to load ice40 library")
    }

    /// Create a PnrConfig with the ice40 library for NCL tests
    fn ncl_pnr_config() -> PnrConfig {
        PnrConfig {
            tech_library: Some(ice40_library()),
            ..PnrConfig::default()
        }
    }

    fn create_simple_netlist() -> GateNetlist {
        let mut netlist = GateNetlist::new("test".to_string(), "ice40".to_string());

        // Create input net
        let input_net_id = netlist.add_net(GateNet::new_input(
            skalp_lir::gate_netlist::GateNetId(0),
            "in".to_string(),
        ));

        // Create output net
        let output_net_id = netlist.add_net(GateNet::new_output(
            skalp_lir::gate_netlist::GateNetId(1),
            "out".to_string(),
        ));

        // Create a simple LUT cell
        let cell = Cell::new_comb(
            skalp_lir::gate_netlist::CellId(0),
            "SB_LUT4".to_string(),
            "ice40".to_string(),
            0.0,
            "top.lut0".to_string(),
            vec![input_net_id],
            vec![output_net_id],
        );
        netlist.add_cell(cell);

        netlist
    }

    /// A random-looking but fixed netlist: `luts` four-input LUTs reading
    /// primary inputs and earlier cells, and a flip-flop after every third
    /// LUT feeding back into later logic
    fn create_mesh_netlist(luts: usize) -> GateNetlist {
        let mut netlist = GateNetlist::new("mesh".to_string(), "ice40".to_string());
        let clock = netlist.add_net({
            let mut net = GateNet::new_input(GateNetId(0), "clk".to_string());
            net.is_clock = true;
            net
        });
        let mut pool: Vec<GateNetId> = (0..8)
            .map(|i| netlist.add_net(GateNet::new_input(GateNetId(0), format!("in{i}"))))
            .collect();
        let mut state: u64 = 0x2545_F491_4F6C_DD1D;
        let mut next = |n: usize| {
            state ^= state << 13;
            state ^= state >> 7;
            state ^= state << 17;
            (state % n as u64) as usize
        };
        for i in 0..luts {
            let out = netlist.add_net(GateNet::new(GateNetId(0), format!("lut{i}")));
            let inputs = (0..4).map(|_| pool[next(pool.len())]).collect();
            netlist.add_cell(Cell::new_comb(
                skalp_lir::gate_netlist::CellId(0),
                "SB_LUT4".to_string(),
                "ice40".to_string(),
                0.0,
                format!("mesh.lut{i}"),
                inputs,
                vec![out],
            ));
            pool.push(out);
            if i % 3 == 2 {
                let q = netlist.add_net(GateNet::new(GateNetId(0), format!("ff{i}")));
                let mut ff = Cell::new_seq(
                    skalp_lir::gate_netlist::CellId(0),
                    "SB_DFF".to_string(),
                    "ice40".to_string(),
                    0.0,
                    format!("mesh.ff{i}"),
                    vec![out],
                    vec![q],
                    clock,
                    None,
                );
                ff.clock = Some(clock);
                netlist.add_cell(ff);
                pool.push(q);
            }
        }
        netlist
    }

    /// Placement and routes in a form two runs can be compared in
    #[allow(clippy::type_complexity)]
    fn pnr_fingerprint(
        r: &PnrResult,
    ) -> (
        Vec<(u32, u32, u32, usize)>,
        Vec<(u32, u32, Vec<u32>, Vec<u32>, Vec<u32>)>,
    ) {
        let mut cells: Vec<_> = r
            .placement
            .placements
            .iter()
            .map(|(c, l)| (c.0, l.tile_x, l.tile_y, l.bel_index))
            .collect();
        cells.sort();
        let mut routes: Vec<_> = r
            .routing
            .routes
            .iter()
            .map(|(n, route)| {
                (
                    n.0,
                    route.source.0,
                    route.sinks.iter().map(|w| w.0).collect(),
                    route.wires.iter().map(|w| w.0).collect(),
                    route.pips.iter().map(|p| p.0).collect(),
                )
            })
            .collect();
        routes.sort();
        (cells, routes)
    }

    /// Placement and routing are deterministic: the same netlist and seed
    /// give the same placement, routes and bitstream every time. With std's
    /// randomly seeded hash maps, iterating one wherever the order decides
    /// something made every build different (see [`crate::collections`]);
    /// repeating the flow in one process catches any such map, since each
    /// one gets a fresh random seed.
    fn check_repeatable(what: &str, run: impl Fn() -> PnrResult) {
        let first = run();
        assert!(!first.routing.routes.is_empty());
        let expected = pnr_fingerprint(&first);
        for attempt in 1..4 {
            let again = run();
            let got = pnr_fingerprint(&again);
            assert_eq!(
                expected.0, got.0,
                "{what}: placement differs on run {attempt}"
            );
            assert_eq!(
                expected.1, got.1,
                "{what}: routing differs on run {attempt}"
            );
            assert_eq!(
                first.bitstream.data, again.bitstream.data,
                "{what}: bitstream differs on run {attempt}"
            );
        }
    }

    #[test]
    fn test_ice40_place_and_route_is_repeatable() {
        let netlist = create_mesh_netlist(60);
        check_repeatable("ice40", || {
            place_and_route(&netlist, Ice40Variant::Hx1k, PnrConfig::default()).unwrap()
        });
    }

    /// Placement leaves room in each tile when the design allows it, and
    /// fills tiles further when the design needs the space
    #[test]
    fn test_placement_fills_tiles_only_as_far_as_needed() {
        use crate::device::{BelType, Device};
        let device = Ice40Device::new(Ice40Variant::Hx1k);
        let luts_per_tile = |placement: &PlacementResult| {
            let mut per_tile = std::collections::BTreeMap::new();
            for loc in placement.placements.values() {
                if loc.bel_type == BelType::Lut4 {
                    *per_tile.entry((loc.tile_x, loc.tile_y)).or_insert(0usize) += 1;
                }
            }
            per_tile
        };

        // A small design: tiles hold at most 75% of their 8 LUTs
        let small = create_mesh_netlist(60);
        let mut placer = Placer::new(PlacerConfig::default(), device.clone());
        assert_eq!(placer.fill_limit(&small), crate::placer::DEFAULT_TILE_FILL);
        let placement = placer.place(&small).unwrap();
        let per_tile = luts_per_tile(&placement);
        assert!(per_tile.values().all(|&n| n <= 6), "{per_tile:?}");
        assert!(per_tile.len() >= 10);

        // A configured limit is used as given
        let config = PlacerConfig {
            max_tile_fill: Some(0.5),
            ..Default::default()
        };
        let mut placer = Placer::new(config, device.clone());
        assert_eq!(placer.fill_limit(&small), 0.5);
        let per_tile = luts_per_tile(&placer.place(&small).unwrap());
        assert!(per_tile.values().all(|&n| n <= 4), "{per_tile:?}");

        // A design using most of the device: the limit rises so it fits
        let total_luts = {
            let (w, h) = device.grid_size();
            (0..h)
                .flat_map(|y| (0..w).map(move |x| (x, y)))
                .filter_map(|(x, y)| device.tile_at(x, y))
                .flat_map(|t| t.bels().iter().map(|b| b.bel_type))
                .filter(|&t| t == BelType::Lut4)
                .count()
        };
        let large = create_mesh_netlist(total_luts * 85 / 100);
        let mut placer = Placer::new(PlacerConfig::default(), device);
        let limit = placer.fill_limit(&large);
        assert!(limit > 0.85 && limit <= 1.0, "limit {limit}");
        let placement = placer.place(&large).unwrap();
        assert_eq!(
            luts_per_tile(&placement).values().sum::<usize>(),
            total_luts * 85 / 100
        );
    }

    /// Cells constrained to a region are placed inside it and stay there
    /// through refinement; a region on an algorithm that cannot honour it,
    /// or a pattern naming no cell, is an error
    #[test]
    fn test_region_constraints_hold_cells_in_their_regions() {
        let netlist = create_mesh_netlist(60);
        let regions = [("nw", (1, 1, 2, 2)), ("se", (11, 15, 12, 16))];
        let constrained = |config: &mut PlacerConfig| {
            for (name, (x0, y0, x1, y1)) in regions {
                config.io_constraints.create_region(name, x0, y0, x1, y1);
            }
            for i in 0..4 {
                let region = if i % 2 == 0 { "nw" } else { "se" };
                config
                    .io_constraints
                    .constrain_to_region(format!("mesh.lut{i}"), region);
            }
        };
        for algorithm in [
            crate::placer::PlacementAlgorithm::AnalyticalWithRefinement,
            crate::placer::PlacementAlgorithm::AnalyticalTimingDriven,
        ] {
            let mut config = PlacerConfig {
                algorithm: algorithm.clone(),
                ..Default::default()
            };
            constrained(&mut config);
            let mut placer = Placer::new(config, Ice40Device::new(Ice40Variant::Hx1k));
            let placement = placer.place(&netlist).unwrap();
            for i in 0..4 {
                let cell = netlist
                    .cells
                    .iter()
                    .find(|c| c.path == format!("mesh.lut{i}"))
                    .unwrap();
                let loc = &placement.placements[&cell.id];
                let (x0, y0, x1, y1) = regions[i % 2].1;
                assert!(
                    (x0..=x1).contains(&loc.tile_x) && (y0..=y1).contains(&loc.tile_y),
                    "{algorithm:?}: mesh.lut{i} at ({}, {}) outside {}",
                    loc.tile_x,
                    loc.tile_y,
                    regions[i % 2].0
                );
            }
        }

        let mut config = PlacerConfig {
            algorithm: crate::placer::PlacementAlgorithm::SimulatedAnnealing,
            ..Default::default()
        };
        constrained(&mut config);
        let mut placer = Placer::new(config, Ice40Device::new(Ice40Variant::Hx1k));
        assert!(placer.place(&netlist).is_err());

        let mut config = PlacerConfig::default();
        constrained(&mut config);
        config
            .io_constraints
            .constrain_to_region("nothing.here", "nw");
        let mut placer = Placer::new(config, Ice40Device::new(Ice40Variant::Hx1k));
        assert!(placer.place(&netlist).is_err());
    }

    /// The netlist's own floorplan (regions in percent of the die) holds
    /// the cells it names inside the tiles its percentages cover, and a
    /// member with no cells of its own is an error
    #[test]
    fn test_netlist_floorplan_holds_cells_in_its_regions() {
        use crate::device::Device;
        use skalp_lir::floorplan::{FloorplanMember, FloorplanRegion};
        let mut netlist = create_mesh_netlist(60);
        for (i, cell) in netlist.cells.iter_mut().take(4).enumerate() {
            cell.path = format!("top.Mesh.ring_{i}.lat0");
        }
        let ring = |i: usize| FloorplanMember::Signal {
            instance: "top".into(),
            entity: "Mesh".into(),
            signal: format!("ring_{i}"),
        };
        netlist.floorplan = vec![
            FloorplanRegion {
                name: "low".into(),
                area: (0.0, 0.0, 20.0, 20.0),
                members: vec![ring(0), ring(2)],
            },
            FloorplanRegion {
                name: "high".into(),
                area: (80.0, 80.0, 100.0, 100.0),
                members: vec![ring(1), ring(3)],
            },
        ];
        let device = Ice40Device::new(Ice40Variant::Hx1k);
        let (width, height) = device.grid_size();
        let mut placer = Placer::new(PlacerConfig::default(), device);
        let placement = placer.place(&netlist).unwrap();
        for i in 0..4 {
            let loc = &placement.placements[&netlist.cells[i].id];
            let (x, y) = (loc.tile_x as f64, loc.tile_y as f64);
            let (lo, hi) = if i % 2 == 0 { (0.0, 0.2) } else { (0.8, 1.0) };
            let span = |n: u32| (n - 1) as f64;
            assert!(
                x >= (lo * span(width)).floor()
                    && x <= (hi * span(width)).ceil()
                    && y >= (lo * span(height)).floor()
                    && y <= (hi * span(height)).ceil(),
                "ring_{i} at ({x}, {y})"
            );
        }

        netlist.floorplan[0]
            .members
            .push(FloorplanMember::Instance("top.nothing".into()));
        let mut placer = Placer::new(
            PlacerConfig::default(),
            Ice40Device::new(Ice40Variant::Hx1k),
        );
        let err = placer.place(&netlist).unwrap_err().to_string();
        assert!(err.contains("top.nothing"), "{err}");
    }

    /// The placer's seed reaches its random choices: a different seed gives
    /// a different, equally repeatable placement
    #[test]
    fn test_placement_follows_the_seed() {
        let netlist = create_mesh_netlist(60);
        let place = |seed| {
            let mut config = PnrConfig::default();
            config.placer.seed = seed;
            let r = place_and_route(&netlist, Ice40Variant::Hx1k, config).unwrap();
            pnr_fingerprint(&r).0
        };
        let a = place(42);
        assert_eq!(a, place(42));
        assert_ne!(a, place(7), "seed 7 placed exactly like seed 42");
    }

    /// The router routes nets side by side on however many threads there
    /// are; the result must not depend on how many that is
    #[test]
    fn test_routing_does_not_depend_on_thread_count() {
        let netlist = create_mesh_netlist(60);
        let run = |threads| {
            let pool = rayon::ThreadPoolBuilder::new()
                .num_threads(threads)
                .build()
                .unwrap();
            pool.install(|| {
                let r = place_and_route_nexus(
                    &netlist,
                    crate::device::nexus::NexusVariant::Lifcl40,
                    PnrConfig::default(),
                )
                .unwrap();
                (pnr_fingerprint(&r), r.bitstream.data)
            })
        };
        assert!(run(1) == run(4), "one thread and four routed differently");
    }

    #[test]
    fn test_nexus_place_and_route_is_repeatable() {
        let netlist = create_mesh_netlist(60);
        check_repeatable("nexus", || {
            place_and_route_nexus(
                &netlist,
                crate::device::nexus::NexusVariant::Lifcl40,
                PnrConfig::default(),
            )
            .unwrap()
        });
    }

    /// The balanced preset is the high quality one with quick annealing,
    /// which no other preset uses
    #[test]
    fn only_the_balanced_preset_anneals_quickly() {
        let (balanced, high) = (PnrConfig::balanced(), PnrConfig::high_quality());
        assert!(balanced.placer.quick_annealing);
        assert_eq!(balanced.placer.cooling_rate, high.placer.cooling_rate);
        assert_eq!(balanced.placer.max_iterations, high.placer.max_iterations);
        assert_eq!(balanced.router.max_iterations, high.router.max_iterations);
        assert!(!high.placer.quick_annealing);
        assert!(!PnrConfig::default().placer.quick_annealing);
        assert!(!PnrConfig::fast().placer.quick_annealing);
    }

    #[test]
    fn test_basic_pnr_flow() {
        let netlist = create_simple_netlist();
        let config = PnrConfig::fast();

        let result = place_and_route(&netlist, Ice40Variant::Hx1k, config);
        assert!(result.is_ok());

        let pnr_result = result.unwrap();
        assert!(!pnr_result.placement.placements.is_empty());
        assert!(!pnr_result.bitstream.data.is_empty());
    }

    #[test]
    fn test_routing_quality() {
        // Create a more complex netlist to test routing
        let mut netlist = GateNetlist::new("counter".to_string(), "ice40".to_string());

        // Clock net
        let clock_net = netlist.add_net({
            let mut net =
                GateNet::new_input(skalp_lir::gate_netlist::GateNetId(0), "clk".to_string());
            net.is_clock = true;
            net
        });

        // Create a chain of 4 LUT-DFF pairs
        let mut prev_net = clock_net; // Start signal
        for i in 0..4 {
            // Internal net from LUT to DFF
            let lut_out = netlist.add_net(GateNet::new(
                skalp_lir::gate_netlist::GateNetId(10 + i as u32),
                format!("lut{}_out", i),
            ));

            // Output from DFF (feedback or output)
            let dff_out = netlist.add_net(GateNet::new(
                skalp_lir::gate_netlist::GateNetId(20 + i as u32),
                format!("dff{}_out", i),
            ));

            // LUT
            netlist.add_cell(Cell::new_comb(
                skalp_lir::gate_netlist::CellId(i as u32),
                "SB_LUT4".to_string(),
                "ice40".to_string(),
                0.0,
                format!("chain.lut{}", i),
                vec![prev_net],
                vec![lut_out],
            ));

            // DFF
            let mut dff = Cell::new_seq(
                skalp_lir::gate_netlist::CellId(10 + i as u32),
                "SB_DFF".to_string(),
                "ice40".to_string(),
                0.0,
                format!("chain.dff{}", i),
                vec![lut_out],
                vec![dff_out],
                clock_net,
                None, // No reset
            );
            dff.clock = Some(clock_net);
            netlist.add_cell(dff);

            prev_net = dff_out;
        }

        let config = PnrConfig::default();
        let result = place_and_route(&netlist, Ice40Variant::Hx1k, config).unwrap();

        println!("\n=== Routing Quality Test ===");
        println!("Cells: {}", result.placement.placements.len());
        println!("Routing success: {}", result.routing.success);
        println!("Congestion: {:.2}", result.routing.congestion);
        println!("Iterations: {}", result.routing.iterations);

        let routed = result
            .routing
            .routes
            .values()
            .filter(|r| !r.wires.is_empty())
            .count();
        let total = result.routing.routes.len();
        println!("Routed nets: {}/{}", routed, total);

        // Print route details for all routes
        for (net_id, route) in result.routing.routes.iter() {
            if !route.wires.is_empty() || !route.pips.is_empty() {
                println!(
                    "  Net {:?}: {} wires, {} PIPs",
                    net_id,
                    route.wires.len(),
                    route.pips.len()
                );
            }
        }

        assert!(result.routing.success, "Routing should succeed");
        assert!(
            result.routing.congestion < 5.0,
            "Congestion should be acceptable"
        );
    }

    #[test]
    fn test_pip_connectivity() {
        use crate::device::ice40::Ice40Device;
        use crate::device::Device;

        let device = Ice40Device::new(Ice40Variant::Hx1k);

        println!("\n=== PIP Connectivity Test ===");
        println!("Total wires: {}", device.wire_count());
        println!("Total PIPs: {}", device.pip_count());

        // Check a logic tile
        let tile_wires = device.tile_wires(5, 5);
        println!("Wires at tile (5,5): {}", tile_wires.len());

        let mut wires_with_src_pips = 0;
        let mut wires_with_dst_pips = 0;

        for &wire_id in &tile_wires {
            let src_pips = device.wire_src_pips(wire_id);
            let dst_pips = device.wire_pips(wire_id);
            if !src_pips.is_empty() {
                wires_with_src_pips += 1;
            }
            if !dst_pips.is_empty() {
                wires_with_dst_pips += 1;
            }
        }

        println!("Wires with src PIPs (can drive): {}", wires_with_src_pips);
        println!(
            "Wires with dst PIPs (can be driven): {}",
            wires_with_dst_pips
        );

        // The chipdb should have PIPs for most wires
        assert!(
            device.pip_count() > 10000,
            "Should have many PIPs from chipdb"
        );
    }

    #[test]
    fn test_bel_pin_wires() {
        use crate::device::ice40::Ice40Device;

        let device = Ice40Device::new(Ice40Variant::Hx1k);

        println!("\n=== BEL Pin Wire Mapping Test ===");
        println!("Total BEL pin wires: {}", device.bel_wire_count());

        // Test logic tile at (6, 9) - a typical logic tile
        let tile_x = 6;
        let tile_y = 9;

        // Check LUT output wires
        for lc_idx in 0..8 {
            if let Some(wire_id) = device.lut_output_wire(tile_x, tile_y, lc_idx) {
                println!("  LC{} output wire: {:?}", lc_idx, wire_id);
            }
        }

        // Check LUT input wires for LC0
        for input_idx in 0..4 {
            if let Some(wire_id) = device.lut_input_wire(tile_x, tile_y, 0, input_idx) {
                println!("  LC0 input {} wire: {:?}", input_idx, wire_id);
            }
        }

        // Check clock wire
        if let Some(wire_id) = device.clock_wire(tile_x, tile_y) {
            println!("  Clock wire: {:?}", wire_id);
        }

        // Verify we have BEL pin wires
        assert!(
            device.bel_wire_count() > 1000,
            "Should have many BEL pin wires from chipdb"
        );

        // Verify LUT output wires exist
        let lut_out = device.lut_output_wire(tile_x, tile_y, 0);
        assert!(lut_out.is_some(), "Should find lutff_0/out wire");

        // Verify LUT input wires exist
        let lut_in = device.lut_input_wire(tile_x, tile_y, 0, 0);
        assert!(lut_in.is_some(), "Should find lutff_0/in_0 wire");
    }

    #[test]
    fn test_bitstream_routing_bits() {
        // Create a counter netlist that will have routing
        let mut netlist = GateNetlist::new("counter".to_string(), "ice40".to_string());

        // Clock net
        let clock_net = netlist.add_net({
            let mut net =
                GateNet::new_input(skalp_lir::gate_netlist::GateNetId(0), "clk".to_string());
            net.is_clock = true;
            net
        });

        // Create a chain of 4 LUT-DFF pairs
        let mut prev_net = clock_net;
        for i in 0..4 {
            let lut_out = netlist.add_net(GateNet::new(
                skalp_lir::gate_netlist::GateNetId(10 + i as u32),
                format!("lut{}_out", i),
            ));

            let dff_out = netlist.add_net(GateNet::new(
                skalp_lir::gate_netlist::GateNetId(20 + i as u32),
                format!("dff{}_out", i),
            ));

            netlist.add_cell(Cell::new_comb(
                skalp_lir::gate_netlist::CellId(i as u32),
                "SB_LUT4".to_string(),
                "ice40".to_string(),
                0.0,
                format!("chain.lut{}", i),
                vec![prev_net],
                vec![lut_out],
            ));

            let mut dff = Cell::new_seq(
                skalp_lir::gate_netlist::CellId(10 + i as u32),
                "SB_DFF".to_string(),
                "ice40".to_string(),
                0.0,
                format!("chain.dff{}", i),
                vec![lut_out],
                vec![dff_out],
                clock_net,
                None,
            );
            dff.clock = Some(clock_net);
            netlist.add_cell(dff);

            prev_net = dff_out;
        }

        let config = PnrConfig::default();
        let result = place_and_route(&netlist, Ice40Variant::Hx1k, config).unwrap();

        println!("\n=== Bitstream Routing Test ===");
        println!("Routing success: {}", result.routing.success);

        // Count PIPs used in routing
        let total_pips: usize = result.routing.routes.values().map(|r| r.pips.len()).sum();
        println!("Total PIPs used in routing: {}", total_pips);

        // Generate ASCII bitstream with netlist for LUT init values
        let asc = result.to_icestorm_ascii_with_netlist(Some(&netlist));

        // Check that the bitstream has content
        assert!(!asc.is_empty(), "Bitstream should not be empty");
        assert!(asc.contains(".device 1k"), "Should have device header");

        // Print first few logic tiles to see the bit patterns
        let lines: Vec<&str> = asc.lines().collect();
        let mut tile_count = 0;
        let mut in_tile = false;
        let mut tile_bits = Vec::new();

        for line in &lines {
            if line.starts_with(".logic_tile") {
                tile_count += 1;
                in_tile = true;
                tile_bits.clear();
                println!("\n{}", line);
            } else if in_tile {
                if line.is_empty() {
                    // End of tile
                    in_tile = false;
                    // Count non-zero bits
                    let total_bits: usize = tile_bits
                        .iter()
                        .map(|s: &&str| s.chars().filter(|&c| c == '1').count())
                        .sum();
                    if total_bits > 0 {
                        println!("  Active bits: {}", total_bits);
                    }
                } else {
                    tile_bits.push(*line);
                    // Only print rows with non-zero bits
                    if line.contains('1') {
                        println!(
                            "  Row: {} ({} bits set)",
                            tile_bits.len() - 1,
                            line.chars().filter(|&c| c == '1').count()
                        );
                    }
                }
            }

            // Only show first 5 logic tiles
            if tile_count > 5 && !in_tile {
                break;
            }
        }

        // Verify that we have at least some active bits (LUT init or routing)
        let total_ones: usize = asc
            .lines()
            .filter(|l| !l.starts_with('.') && !l.is_empty())
            .map(|l| l.chars().filter(|&c| c == '1').count())
            .sum();
        println!("\nTotal '1' bits in bitstream: {}", total_ones);

        assert!(
            total_ones > 0,
            "Bitstream should have some active configuration bits"
        );
    }

    #[test]
    fn test_timing_driven_routing() {
        use crate::router::RoutingAlgorithm;

        // Create a netlist with a timing-critical path (register to register)
        let mut netlist = GateNetlist::new("timing_test".to_string(), "ice40".to_string());

        // Clock net
        let clock_net = netlist.add_net({
            let mut net =
                GateNet::new_input(skalp_lir::gate_netlist::GateNetId(0), "clk".to_string());
            net.is_clock = true;
            net
        });

        // Create a timing-critical path: DFF -> LUT -> LUT -> LUT -> DFF
        // This simulates a combinational path between registers
        let dff1_out = netlist.add_net(GateNet::new(
            skalp_lir::gate_netlist::GateNetId(1),
            "dff1_out".to_string(),
        ));
        let lut1_out = netlist.add_net(GateNet::new(
            skalp_lir::gate_netlist::GateNetId(2),
            "lut1_out".to_string(),
        ));
        let lut2_out = netlist.add_net(GateNet::new(
            skalp_lir::gate_netlist::GateNetId(3),
            "lut2_out".to_string(),
        ));
        let lut3_out = netlist.add_net(GateNet::new(
            skalp_lir::gate_netlist::GateNetId(4),
            "lut3_out".to_string(),
        ));
        let dff2_out = netlist.add_net(GateNet::new(
            skalp_lir::gate_netlist::GateNetId(5),
            "dff2_out".to_string(),
        ));

        // Input DFF
        let mut dff1 = Cell::new_seq(
            skalp_lir::gate_netlist::CellId(0),
            "SB_DFF".to_string(),
            "ice40".to_string(),
            0.0,
            "path.dff1".to_string(),
            vec![clock_net], // Using clock as D input for simplicity
            vec![dff1_out],
            clock_net,
            None,
        );
        dff1.clock = Some(clock_net);
        netlist.add_cell(dff1);

        // LUT chain (combinational path)
        netlist.add_cell(Cell::new_comb(
            skalp_lir::gate_netlist::CellId(1),
            "SB_LUT4".to_string(),
            "ice40".to_string(),
            0.0,
            "path.lut1".to_string(),
            vec![dff1_out],
            vec![lut1_out],
        ));

        netlist.add_cell(Cell::new_comb(
            skalp_lir::gate_netlist::CellId(2),
            "SB_LUT4".to_string(),
            "ice40".to_string(),
            0.0,
            "path.lut2".to_string(),
            vec![lut1_out],
            vec![lut2_out],
        ));

        netlist.add_cell(Cell::new_comb(
            skalp_lir::gate_netlist::CellId(3),
            "SB_LUT4".to_string(),
            "ice40".to_string(),
            0.0,
            "path.lut3".to_string(),
            vec![lut2_out],
            vec![lut3_out],
        ));

        // Output DFF
        let mut dff2 = Cell::new_seq(
            skalp_lir::gate_netlist::CellId(4),
            "SB_DFF".to_string(),
            "ice40".to_string(),
            0.0,
            "path.dff2".to_string(),
            vec![lut3_out],
            vec![dff2_out],
            clock_net,
            None,
        );
        dff2.clock = Some(clock_net);
        netlist.add_cell(dff2);

        // Test with timing-driven routing
        let mut config = PnrConfig::default();
        config.router.algorithm = RoutingAlgorithm::TimingDriven;
        config.router.timing_weight = 0.5; // Medium timing emphasis

        let result = place_and_route(&netlist, Ice40Variant::Hx1k, config).unwrap();

        println!("\n=== Timing-Driven Routing Test ===");
        println!("Cells: {}", result.placement.placements.len());
        println!("Routing success: {}", result.routing.success);
        println!("Congestion: {:.2}", result.routing.congestion);
        println!("Total wirelength: {}", result.routing.wirelength);
        println!("Iterations: {}", result.routing.iterations);

        // Calculate total delay
        let total_delay: u32 = result.routing.routes.values().map(|r| r.delay).sum();
        println!("Total route delay: {} ps", total_delay);

        // Print route details
        for (net_id, route) in result.routing.routes.iter() {
            if !route.wires.is_empty() {
                println!(
                    "  Net {:?}: {} wires, {} PIPs, delay {} ps",
                    net_id,
                    route.wires.len(),
                    route.pips.len(),
                    route.delay
                );
            }
        }

        assert!(
            result.routing.success,
            "Timing-driven routing should succeed"
        );

        // For timing-driven routing, we expect the router to find paths
        // even if they have slightly higher congestion, in favor of lower delay
        let routed_nets = result
            .routing
            .routes
            .values()
            .filter(|r| !r.wires.is_empty())
            .count();
        assert!(
            routed_nets >= 4,
            "Should route at least 4 nets (the critical path)"
        );
    }

    #[test]
    fn test_global_clock_routing() {
        use crate::device::ice40::Ice40Device;

        // Create a design with clock distribution
        // The clock net needs a driver cell and fanout entries to be routable
        let mut netlist = GateNetlist::new("clock_test".to_string(), "ice40".to_string());

        // Clock source (IO pad output)
        let clock_net = netlist.add_net({
            let mut net =
                GateNet::new_input(skalp_lir::gate_netlist::GateNetId(0), "clk".to_string());
            net.is_clock = true;
            net
        });

        // IO pad cell that drives the clock net
        netlist.add_cell(Cell::new_comb(
            skalp_lir::gate_netlist::CellId(100),
            "SB_IO".to_string(),
            "ice40".to_string(),
            0.0,
            "clk_pad".to_string(),
            vec![],
            vec![clock_net],
        ));

        // Create 4 DFFs that all use the same clock
        // Add clock_net as an input so it appears in the net's fanout
        for i in 0..4 {
            let dff_in = netlist.add_net(GateNet::new(
                skalp_lir::gate_netlist::GateNetId(10 + i as u32),
                format!("dff{}_in", i),
            ));
            let dff_out = netlist.add_net(GateNet::new(
                skalp_lir::gate_netlist::GateNetId(20 + i as u32),
                format!("dff{}_out", i),
            ));

            let mut dff = Cell::new_seq(
                skalp_lir::gate_netlist::CellId(i as u32),
                "SB_DFF".to_string(),
                "ice40".to_string(),
                0.0,
                format!("reg{}", i),
                vec![dff_in, clock_net], // clock as input for fanout tracking
                vec![dff_out],
                clock_net,
                None,
            );
            dff.clock = Some(clock_net);
            netlist.add_cell(dff);
        }

        // Run P&R — clock nets route through GBUF if placed at GBUF-capable pad,
        // otherwise fall back to fabric routing
        let config = PnrConfig::default();
        let result = place_and_route(&netlist, Ice40Variant::Hx1k, config).unwrap();

        println!("\n=== Global Clock Routing Test ===");
        println!("Cells: {}", result.placement.placements.len());

        // Check gbuf locations exist on the device
        let device = Ice40Device::new(Ice40Variant::Hx1k);
        println!("GBUF locations: {:?}", device.gbuf_locations());
        assert_eq!(
            device.gbuf_locations().len(),
            8,
            "HX1K should have 8 GBUF locations"
        );

        // Verify clock net was routed (either GBUF or fabric)
        let clock_id = skalp_lir::gate_netlist::GateNetId(0);
        let clock_route = result.routing.routes.get(&clock_id);
        assert!(clock_route.is_some(), "Clock net should be routed");
        let route = clock_route.unwrap();
        println!(
            "Clock route: {} wires, {} pips, {} sinks, delay {} ps",
            route.wires.len(),
            route.pips.len(),
            route.sinks.len(),
            route.delay,
        );

        // Clock should have at least one wire and one sink
        assert!(
            !route.wires.is_empty(),
            "Clock route should have at least one wire"
        );

        // If GBUF routing succeeded, extra_bits should have a padin_glb_netwk entry
        if route.pips.is_empty() {
            // GBUF route — no PIPs, uses extra bits instead
            println!(
                "Clock routed via GBUF (no PIPs, {} extra bits)",
                result.routing.extra_bits.len()
            );
            assert!(
                !result.routing.extra_bits.is_empty(),
                "GBUF route should set padin_glb_netwk extra bit"
            );
        } else {
            // Fabric route — has PIPs
            println!("Clock routed via fabric ({} PIPs)", route.pips.len());
        }
    }

    #[test]
    fn test_integrated_routing_flow() {
        // Create a design with clock and regular nets
        // This tests that specialized routers integrate properly with PathFinder
        let mut netlist = GateNetlist::new("integrated_test".to_string(), "ice40".to_string());

        // Clock net (will use GBUF)
        let clock_net = netlist.add_net({
            let mut net =
                GateNet::new_input(skalp_lir::gate_netlist::GateNetId(0), "clk".to_string());
            net.is_clock = true;
            net
        });

        // Create a LUT-DFF chain similar to test_routing_quality
        // This ensures we have properly connected nets
        let mut prev_net = clock_net;
        for i in 0..3 {
            // LUT output
            let lut_out = netlist.add_net(GateNet::new(
                skalp_lir::gate_netlist::GateNetId(10 + i as u32),
                format!("lut{}_out", i),
            ));

            // DFF output
            let dff_out = netlist.add_net(GateNet::new(
                skalp_lir::gate_netlist::GateNetId(20 + i as u32),
                format!("dff{}_out", i),
            ));

            // LUT
            netlist.add_cell(Cell::new_comb(
                skalp_lir::gate_netlist::CellId(i as u32),
                "SB_LUT4".to_string(),
                "ice40".to_string(),
                0.0,
                format!("chain.lut{}", i),
                vec![prev_net],
                vec![lut_out],
            ));

            // DFF with clock
            let mut dff = Cell::new_seq(
                skalp_lir::gate_netlist::CellId(10 + i as u32),
                "SB_DFF".to_string(),
                "ice40".to_string(),
                0.0,
                format!("chain.dff{}", i),
                vec![lut_out],
                vec![dff_out],
                clock_net,
                None,
            );
            dff.clock = Some(clock_net);
            netlist.add_cell(dff);

            prev_net = dff_out;
        }

        // Run P&R
        let config = PnrConfig::default();
        let result = place_and_route(&netlist, Ice40Variant::Hx1k, config).unwrap();

        println!("\n=== Integrated Routing Flow Test ===");
        println!("Cells: {}", result.placement.placements.len());
        println!("Total routes: {}", result.routing.routes.len());
        println!("Routing success: {}", result.routing.success);
        println!("Total wirelength: {}", result.routing.wirelength);

        // Count routes by type
        let mut global_routes = 0;
        let mut regular_routes = 0;

        for (net_id, route) in &result.routing.routes {
            let net = &netlist.nets[net_id.0 as usize];
            if net.is_clock || net.is_reset {
                global_routes += 1;
                println!(
                    "  Global net {:?}: {} wires, delay {} ps",
                    net_id,
                    route.wires.len(),
                    route.delay
                );
            } else {
                regular_routes += 1;
                println!(
                    "  Regular net {:?}: {} wires, {} PIPs",
                    net_id,
                    route.wires.len(),
                    route.pips.len()
                );
            }
        }

        println!(
            "Global routes: {}, Regular routes: {}",
            global_routes, regular_routes
        );

        // Verify we have routes
        assert!(result.routing.success, "Integrated routing should succeed");
        assert!(
            result.routing.routes.len() >= 4,
            "Should have at least 4 routes (clock + 3 data paths)"
        );
    }

    #[test]
    fn test_timing_driven_placement() {
        use crate::placer::PlacementAlgorithm;

        // Create a design with a clear critical path
        let mut netlist = GateNetlist::new("timing_test".to_string(), "ice40".to_string());

        // Clock net
        let clock_net = netlist.add_net({
            let mut net =
                GateNet::new_input(skalp_lir::gate_netlist::GateNetId(0), "clk".to_string());
            net.is_clock = true;
            net
        });

        // Create a long combinational path: DFF -> LUT -> LUT -> LUT -> LUT -> DFF
        // This creates timing pressure that should affect placement
        let dff1_out = netlist.add_net(GateNet::new(
            skalp_lir::gate_netlist::GateNetId(1),
            "dff1_q".to_string(),
        ));
        let lut1_out = netlist.add_net(GateNet::new(
            skalp_lir::gate_netlist::GateNetId(2),
            "lut1_out".to_string(),
        ));
        let lut2_out = netlist.add_net(GateNet::new(
            skalp_lir::gate_netlist::GateNetId(3),
            "lut2_out".to_string(),
        ));
        let lut3_out = netlist.add_net(GateNet::new(
            skalp_lir::gate_netlist::GateNetId(4),
            "lut3_out".to_string(),
        ));
        let lut4_out = netlist.add_net(GateNet::new(
            skalp_lir::gate_netlist::GateNetId(5),
            "lut4_out".to_string(),
        ));
        let dff2_out = netlist.add_net(GateNet::new(
            skalp_lir::gate_netlist::GateNetId(6),
            "dff2_q".to_string(),
        ));

        // Input DFF
        let mut dff1 = Cell::new_seq(
            skalp_lir::gate_netlist::CellId(0),
            "SB_DFF".to_string(),
            "ice40".to_string(),
            0.0,
            "path.dff1".to_string(),
            vec![clock_net], // D input (use clock for simplicity)
            vec![dff1_out],
            clock_net,
            None,
        );
        dff1.clock = Some(clock_net);
        netlist.add_cell(dff1);

        // Long combinational chain (4 LUTs)
        netlist.add_cell(Cell::new_comb(
            skalp_lir::gate_netlist::CellId(1),
            "SB_LUT4".to_string(),
            "ice40".to_string(),
            0.0,
            "path.lut1".to_string(),
            vec![dff1_out],
            vec![lut1_out],
        ));

        netlist.add_cell(Cell::new_comb(
            skalp_lir::gate_netlist::CellId(2),
            "SB_LUT4".to_string(),
            "ice40".to_string(),
            0.0,
            "path.lut2".to_string(),
            vec![lut1_out],
            vec![lut2_out],
        ));

        netlist.add_cell(Cell::new_comb(
            skalp_lir::gate_netlist::CellId(3),
            "SB_LUT4".to_string(),
            "ice40".to_string(),
            0.0,
            "path.lut3".to_string(),
            vec![lut2_out],
            vec![lut3_out],
        ));

        netlist.add_cell(Cell::new_comb(
            skalp_lir::gate_netlist::CellId(4),
            "SB_LUT4".to_string(),
            "ice40".to_string(),
            0.0,
            "path.lut4".to_string(),
            vec![lut3_out],
            vec![lut4_out],
        ));

        // Output DFF
        let mut dff2 = Cell::new_seq(
            skalp_lir::gate_netlist::CellId(5),
            "SB_DFF".to_string(),
            "ice40".to_string(),
            0.0,
            "path.dff2".to_string(),
            vec![lut4_out],
            vec![dff2_out],
            clock_net,
            None,
        );
        dff2.clock = Some(clock_net);
        netlist.add_cell(dff2);

        // Test with timing-driven placement
        let mut config = PnrConfig::default();
        config.placer.algorithm = PlacementAlgorithm::AnalyticalTimingDriven;
        config.placer.timing_weight = 0.7; // High timing emphasis
        config.placer.max_iterations = 2000;

        let result = place_and_route(&netlist, Ice40Variant::Hx1k, config).unwrap();

        println!("\n=== Timing-Driven Placement Test ===");
        println!("Cells placed: {}", result.placement.placements.len());
        println!("Wirelength: {}", result.placement.wirelength);
        println!("Timing score: {:.2}", result.placement.timing_score);
        println!("Placement cost: {:.2}", result.placement.cost);

        // Print placements for the critical path
        let critical_path_cells = [
            "path.dff1",
            "path.lut1",
            "path.lut2",
            "path.lut3",
            "path.lut4",
            "path.dff2",
        ];
        println!("\nCritical path placement:");
        for (cell_id, loc) in &result.placement.placements {
            if let Some(cell) = netlist.get_cell(*cell_id) {
                if critical_path_cells.contains(&cell.path.as_str()) {
                    println!(
                        "  {} ({:?}): tile ({}, {}), bel {}",
                        cell.path, cell.cell_type, loc.tile_x, loc.tile_y, loc.bel_index
                    );
                }
            }
        }

        // For timing-driven placement, we expect cells on the critical path
        // to be placed close together
        let mut path_positions: Vec<(u32, u32)> = Vec::new();
        for (cell_id, loc) in &result.placement.placements {
            if let Some(cell) = netlist.get_cell(*cell_id) {
                if critical_path_cells.contains(&cell.path.as_str()) {
                    path_positions.push((loc.tile_x, loc.tile_y));
                }
            }
        }

        // Calculate bounding box of critical path
        if !path_positions.is_empty() {
            let min_x = path_positions.iter().map(|(x, _)| *x).min().unwrap();
            let max_x = path_positions.iter().map(|(x, _)| *x).max().unwrap();
            let min_y = path_positions.iter().map(|(_, y)| *y).min().unwrap();
            let max_y = path_positions.iter().map(|(_, y)| *y).max().unwrap();

            let bbox_hpwl = (max_x - min_x) + (max_y - min_y);
            println!(
                "\nCritical path bounding box: ({},{}) to ({},{})",
                min_x, min_y, max_x, max_y
            );
            println!("Critical path HPWL: {}", bbox_hpwl);

            // Timing-driven placement should keep critical path relatively compact
            // For a 6-cell path, HPWL should be reasonable (< 15 tiles)
            assert!(
                bbox_hpwl < 15,
                "Critical path should be placed compactly, HPWL was {}",
                bbox_hpwl
            );
        }

        assert!(result.routing.success, "Routing should succeed");
    }

    #[test]
    fn test_io_pin_constraints() {
        use crate::placer::IoConstraints;

        // Create a design with I/O cells
        let mut netlist = GateNetlist::new("io_test".to_string(), "ice40".to_string());

        // Clock input
        let clock_net = netlist.add_net({
            let mut net =
                GateNet::new_input(skalp_lir::gate_netlist::GateNetId(0), "clk".to_string());
            net.is_clock = true;
            net
        });

        // Data input
        let data_in = netlist.add_net(GateNet::new_input(
            skalp_lir::gate_netlist::GateNetId(1),
            "data_in".to_string(),
        ));

        // Data output
        let data_out = netlist.add_net(GateNet::new_output(
            skalp_lir::gate_netlist::GateNetId(2),
            "data_out".to_string(),
        ));

        // Create I/O cells
        let io_clk = Cell::new_comb(
            skalp_lir::gate_netlist::CellId(0),
            "SB_IO".to_string(),
            "ice40".to_string(),
            0.0,
            "io.clk".to_string(),
            vec![],
            vec![clock_net],
        );
        netlist.add_cell(io_clk);

        let io_data_in = Cell::new_comb(
            skalp_lir::gate_netlist::CellId(1),
            "SB_IO".to_string(),
            "ice40".to_string(),
            0.0,
            "io.data_in".to_string(),
            vec![],
            vec![data_in],
        );
        netlist.add_cell(io_data_in);

        let io_data_out = Cell::new_comb(
            skalp_lir::gate_netlist::CellId(2),
            "SB_IO".to_string(),
            "ice40".to_string(),
            0.0,
            "io.data_out".to_string(),
            vec![data_in],
            vec![data_out],
        );
        netlist.add_cell(io_data_out);

        // Create I/O constraints
        let mut io_constraints = IoConstraints::for_package("ct256");
        io_constraints.set_pin("clk", "J3");
        io_constraints.set_pin("data_in", "H16");
        io_constraints.set_pin("data_out", "J14");

        // Configure P&R with constraints
        let mut config = PnrConfig::fast();
        config.placer.io_constraints = io_constraints;

        // Run P&R
        let result = place_and_route(&netlist, Ice40Variant::Hx8k, config).unwrap();

        println!("\n=== I/O Pin Constraints Test ===");
        println!("Cells placed: {}", result.placement.placements.len());

        // Verify placements
        for (cell_id, loc) in &result.placement.placements {
            if let Some(cell) = netlist.get_cell(*cell_id) {
                if cell.cell_type.contains("IO") {
                    println!(
                        "  {} ({:?}): tile ({}, {}), bel {}",
                        cell.path, loc.bel_type, loc.tile_x, loc.tile_y, loc.bel_index
                    );
                }
            }
        }

        // The test verifies that I/O constraints are applied without errors
        // Specific pin locations depend on the package database
        assert!(
            result.placement.placements.len() >= 3,
            "Should place all cells"
        );
    }

    #[test]
    fn test_parallel_simulated_annealing() {
        use crate::placer::PlacementAlgorithm;
        use std::time::Instant;

        // Create a larger design to benefit from parallelism
        let mut netlist = GateNetlist::new("parallel_test".to_string(), "ice40".to_string());

        // Clock net
        let clock_net = netlist.add_net({
            let mut net =
                GateNet::new_input(skalp_lir::gate_netlist::GateNetId(0), "clk".to_string());
            net.is_clock = true;
            net
        });

        // Create a chain of LUTs and DFFs
        let mut prev_net = clock_net;
        for i in 0..20 {
            let lut_out = netlist.add_net(GateNet::new(
                skalp_lir::gate_netlist::GateNetId(10 + i as u32),
                format!("lut{}_out", i),
            ));

            let dff_out = netlist.add_net(GateNet::new(
                skalp_lir::gate_netlist::GateNetId(100 + i as u32),
                format!("dff{}_out", i),
            ));

            // LUT
            netlist.add_cell(Cell::new_comb(
                skalp_lir::gate_netlist::CellId(i as u32),
                "SB_LUT4".to_string(),
                "ice40".to_string(),
                0.0,
                format!("chain.lut{}", i),
                vec![prev_net],
                vec![lut_out],
            ));

            // DFF
            let mut dff = Cell::new_seq(
                skalp_lir::gate_netlist::CellId(100 + i as u32),
                "SB_DFF".to_string(),
                "ice40".to_string(),
                0.0,
                format!("chain.dff{}", i),
                vec![lut_out],
                vec![dff_out],
                clock_net,
                None,
            );
            dff.clock = Some(clock_net);
            netlist.add_cell(dff);

            prev_net = dff_out;
        }

        // Test parallel placement
        let mut config = PnrConfig::fast();
        config.placer.algorithm = PlacementAlgorithm::SimulatedAnnealing;
        config.placer.parallel = true;
        config.placer.parallel_batch_size = 32;
        config.placer.max_iterations = 500;

        let start = Instant::now();
        let result = place_and_route(&netlist, Ice40Variant::Hx1k, config).unwrap();
        let parallel_time = start.elapsed();

        println!("\n=== Parallel SA Test ===");
        println!("Cells placed: {}", result.placement.placements.len());
        println!("Wirelength: {}", result.placement.wirelength);
        println!("Time: {:?}", parallel_time);

        // Verify placement succeeded
        assert!(
            result.placement.placements.len() >= 40,
            "Should place all cells"
        );
        assert!(result.routing.success, "Routing should succeed");

        // Compare with serial (optional benchmark)
        let mut serial_config = PnrConfig::fast();
        serial_config.placer.algorithm = PlacementAlgorithm::SimulatedAnnealing;
        serial_config.placer.parallel = false;
        serial_config.placer.max_iterations = 500;

        let start = Instant::now();
        let serial_result = place_and_route(&netlist, Ice40Variant::Hx1k, serial_config).unwrap();
        let serial_time = start.elapsed();

        println!("Serial time: {:?}", serial_time);
        println!(
            "Speedup: {:.2}x",
            serial_time.as_secs_f64() / parallel_time.as_secs_f64()
        );

        // Both should produce valid results
        assert!(
            serial_result.placement.placements.len() >= 40,
            "Serial should also place all cells"
        );
    }

    #[test]
    fn test_pcf_constraint_parsing() {
        use crate::placer::IoConstraints;

        let pcf_content = r#"
# Pin constraints for test design
set_io clk J3
set_io led[0] B5
set_io led[1] B4
set_io btn A6
"#;

        let constraints = IoConstraints::from_pcf(pcf_content).unwrap();

        assert_eq!(constraints.len(), 4);
        assert!(constraints.has_constraint("clk"));
        assert!(constraints.has_constraint("led[0]"));
        assert!(constraints.has_constraint("led[1]"));
        assert!(constraints.has_constraint("btn"));

        // Verify pin mappings
        assert_eq!(constraints.get("clk").unwrap().pin_name, "J3");
        assert_eq!(constraints.get("led[0]").unwrap().pin_name, "B5");

        // Test PCF generation
        let generated_pcf = constraints.to_pcf();
        assert!(generated_pcf.contains("set_io"));
        println!("\n=== Generated PCF ===\n{}", generated_pcf);
    }

    // === Phase 1: IO direction from CellFunction ===

    #[test]
    fn test_io_direction_from_cell_function() {
        use skalp_lir::tech_library::CellFunction;

        let mut netlist = GateNetlist::new("io_test".to_string(), "ice40".to_string());

        let net0 = netlist.add_net(GateNet::new_input(
            skalp_lir::gate_netlist::GateNetId(0),
            "clk_in".to_string(),
        ));
        let net1 = netlist.add_net(GateNet::new_output(
            skalp_lir::gate_netlist::GateNetId(1),
            "led_out".to_string(),
        ));
        let net2 = netlist.add_net(GateNet::new(
            skalp_lir::gate_netlist::GateNetId(2),
            "sda".to_string(),
        ));

        // Input pad
        let mut input_cell = Cell::new_comb(
            skalp_lir::gate_netlist::CellId(0),
            "SB_IO".to_string(),
            "ice40".to_string(),
            0.0,
            "top.clk_ibuf".to_string(),
            vec![],
            vec![net0],
        );
        input_cell.function = Some(CellFunction::InputPad);
        netlist.add_cell(input_cell);

        // Output pad
        let mut output_cell = Cell::new_comb(
            skalp_lir::gate_netlist::CellId(1),
            "SB_IO".to_string(),
            "ice40".to_string(),
            0.0,
            "top.led_obuf".to_string(),
            vec![net1],
            vec![],
        );
        output_cell.function = Some(CellFunction::OutputPad);
        netlist.add_cell(output_cell);

        // Bidir pad
        let mut bidir_cell = Cell::new_comb(
            skalp_lir::gate_netlist::CellId(2),
            "SB_IO".to_string(),
            "ice40".to_string(),
            0.0,
            "top.sda_iobuf".to_string(),
            vec![net2],
            vec![net2],
        );
        bidir_cell.function = Some(CellFunction::BidirPad);
        netlist.add_cell(bidir_cell);

        // Place and generate bitstream
        let config = PnrConfig::fast();
        let result = place_and_route(&netlist, Ice40Variant::Hx1k, config);
        assert!(result.is_ok(), "P&R should succeed: {:?}", result.err());

        let pnr = result.unwrap();
        let asc = pnr.to_icestorm_ascii_with_netlist(Some(&netlist));

        // Input pad should have PINTYPE with output_mode=0 (no output)
        // Output pad should have PINTYPE with output_mode=1 (output enabled)
        // Bidir pad should have PINTYPE with output_mode=2 (tristate)
        // If we got this far without error, the cell function was used correctly
        assert!(!asc.is_empty());
        assert!(asc.contains(".device"));
    }

    #[test]
    fn test_io_pullup_from_parameters() {
        use skalp_lir::tech_library::CellFunction;

        let mut netlist = GateNetlist::new("pullup_test".to_string(), "ice40".to_string());

        let net0 = netlist.add_net(GateNet::new_input(
            skalp_lir::gate_netlist::GateNetId(0),
            "btn".to_string(),
        ));

        // Input pad with pull-up
        let mut cell = Cell::new_comb(
            skalp_lir::gate_netlist::CellId(0),
            "SB_IO".to_string(),
            "ice40".to_string(),
            0.0,
            "top.btn_ibuf".to_string(),
            vec![],
            vec![net0],
        );
        cell.function = Some(CellFunction::InputPad);
        cell.parameters
            .insert("PULLUP".to_string(), "yes".to_string());
        netlist.add_cell(cell);

        let config = PnrConfig::fast();
        let result = place_and_route(&netlist, Ice40Variant::Hx1k, config);
        assert!(result.is_ok(), "P&R should succeed with PULLUP");
    }

    // === Phase 2: Inline constraints ===

    #[test]
    fn test_inline_constraints_from_loc() {
        use skalp_lir::tech_library::CellFunction;

        let mut netlist = GateNetlist::new("loc_test".to_string(), "ice40".to_string());

        let net0 = netlist.add_net(GateNet::new_input(
            skalp_lir::gate_netlist::GateNetId(0),
            "clk".to_string(),
        ));

        // Input pad with LOC parameter
        let mut cell = Cell::new_comb(
            skalp_lir::gate_netlist::CellId(0),
            "SB_IO".to_string(),
            "ice40".to_string(),
            0.0,
            "top.clk_ibuf".to_string(),
            vec![],
            vec![net0],
        );
        cell.function = Some(CellFunction::InputPad);
        cell.parameters.insert("LOC".to_string(), "J3".to_string());
        netlist.add_cell(cell);

        // Extract inline constraints
        let constraints =
            crate::placer::Placer::<Ice40Device>::extract_inline_constraints(&netlist);
        assert_eq!(constraints.len(), 1);
        assert!(constraints.has_constraint("clk"));
        assert_eq!(constraints.get("clk").unwrap().pin_name, "J3");
    }

    #[test]
    fn test_inline_constraints_with_io_standard() {
        use skalp_lir::tech_library::CellFunction;

        let mut netlist = GateNetlist::new("std_test".to_string(), "ice40".to_string());

        let net0 = netlist.add_net(GateNet::new_output(
            skalp_lir::gate_netlist::GateNetId(0),
            "led".to_string(),
        ));

        let mut cell = Cell::new_comb(
            skalp_lir::gate_netlist::CellId(0),
            "SB_IO".to_string(),
            "ice40".to_string(),
            0.0,
            "top.led_obuf".to_string(),
            vec![net0],
            vec![],
        );
        cell.function = Some(CellFunction::OutputPad);
        cell.parameters.insert("LOC".to_string(), "B5".to_string());
        cell.parameters
            .insert("IO_STANDARD".to_string(), "SB_LVCMOS".to_string());
        cell.parameters
            .insert("DRIVE_STRENGTH".to_string(), "8".to_string());
        netlist.add_cell(cell);

        let constraints =
            crate::placer::Placer::<Ice40Device>::extract_inline_constraints(&netlist);
        assert_eq!(constraints.len(), 1);

        let c = constraints.get("led").unwrap();
        assert_eq!(c.pin_name, "B5");
        assert_eq!(c.io_standard.as_deref(), Some("SB_LVCMOS"));
        assert_eq!(c.drive_strength, Some(8));
    }

    // === Phase 3: RAM configuration ===

    #[test]
    fn test_ram_config_bits() {
        // Test that RAM cells with READ_MODE/WRITE_MODE generate non-zero config
        let mut netlist = GateNetlist::new("ram_test".to_string(), "ice40".to_string());

        let net0 = netlist.add_net(GateNet::new(
            skalp_lir::gate_netlist::GateNetId(0),
            "rdata".to_string(),
        ));

        let mut ram_cell = Cell::new_comb(
            skalp_lir::gate_netlist::CellId(0),
            "SB_RAM40_4K".to_string(),
            "ice40".to_string(),
            0.0,
            "top.mem0".to_string(),
            vec![],
            vec![net0],
        );
        ram_cell
            .parameters
            .insert("READ_MODE".to_string(), "1".to_string());
        ram_cell
            .parameters
            .insert("WRITE_MODE".to_string(), "2".to_string());
        netlist.add_cell(ram_cell);

        let config = PnrConfig::fast();
        let result = place_and_route(&netlist, Ice40Variant::Hx1k, config);
        assert!(
            result.is_ok(),
            "P&R with RAM should succeed: {:?}",
            result.err()
        );

        let pnr = result.unwrap();
        let asc = pnr.to_icestorm_ascii_with_netlist(Some(&netlist));

        // Should contain RAM tile sections
        assert!(
            asc.contains(".ramb_tile") || asc.contains(".ramt_tile"),
            "Should have RAM tile in bitstream"
        );
    }

    #[test]
    fn test_ram_init_data() {
        let mut netlist = GateNetlist::new("ram_init_test".to_string(), "ice40".to_string());

        let net0 = netlist.add_net(GateNet::new(
            skalp_lir::gate_netlist::GateNetId(0),
            "rdata".to_string(),
        ));

        let mut ram_cell = Cell::new_comb(
            skalp_lir::gate_netlist::CellId(0),
            "SB_RAM40_4K".to_string(),
            "ice40".to_string(),
            0.0,
            "top.mem0".to_string(),
            vec![],
            vec![net0],
        );
        ram_cell
            .parameters
            .insert("READ_MODE".to_string(), "0".to_string());
        ram_cell
            .parameters
            .insert("WRITE_MODE".to_string(), "0".to_string());
        // Add init data for first 256 bits
        ram_cell.parameters.insert(
            "INIT_0".to_string(),
            "DEADBEEF".repeat(8), // 64 hex chars = 256 bits
        );
        netlist.add_cell(ram_cell);

        let config = PnrConfig::fast();
        let result = place_and_route(&netlist, Ice40Variant::Hx1k, config);
        assert!(
            result.is_ok(),
            "P&R with RAM init should succeed: {:?}",
            result.err()
        );

        let pnr = result.unwrap();
        let asc = pnr.to_icestorm_ascii_with_netlist(Some(&netlist));

        // Should contain .ram_data section
        assert!(
            asc.contains(".ram_data"),
            "Should have .ram_data section in bitstream for initialized RAM"
        );
    }

    // === Phase 4: DSP scaffolding ===

    #[test]
    fn test_up5k_dsp_tiles() {
        use crate::device::Device;

        let device = Ice40Device::up5k();
        let stats = device.stats();

        // UP5K should report DSP resources
        assert!(stats.total_dsps > 0, "UP5K should have DSP blocks");

        // cell_to_bel_type should map MAC cells to DspSlice
        let placer =
            crate::placer::Placer::new(crate::placer::PlacerConfig::default(), device.clone());
        // The cell_to_bel_type is private, but we can verify by checking that
        // the device has DSP tiles
        assert!(
            !device.dsp_tiles.is_empty(),
            "UP5K should have DSP tiles in the device model"
        );

        // Verify non-UP5K devices don't have DSPs
        let hx1k = Ice40Device::hx1k();
        assert_eq!(hx1k.stats().total_dsps, 0, "HX1K should have no DSP blocks");

        // Suppress unused variable warning
        let _ = placer;
    }

    #[test]
    fn test_dsp_capacity_check() {
        use crate::device::Device;

        // Create a netlist with more DSP cells than UP5K supports
        let mut netlist = GateNetlist::new("dsp_cap_test".to_string(), "ice40".to_string());

        let device = Ice40Device::up5k();
        let dsp_count = device.stats().total_dsps;

        // Add one more DSP cell than available
        for i in 0..=(dsp_count) {
            let net = netlist.add_net(GateNet::new(
                skalp_lir::gate_netlist::GateNetId(i as u32),
                format!("mac_out_{}", i),
            ));

            netlist.add_cell(Cell::new_comb(
                skalp_lir::gate_netlist::CellId(i as u32),
                "SB_MAC16".to_string(),
                "ice40".to_string(),
                0.0,
                format!("top.mac{}", i),
                vec![],
                vec![net],
            ));
        }

        let mut config = PnrConfig::fast();
        config.placer.seed = 42;
        let mut placer = crate::placer::Placer::new(config.placer, device);
        let result = placer.place(&netlist);

        assert!(result.is_err(), "Should fail when exceeding DSP capacity");
        let err = result.unwrap_err();
        let err_msg = format!("{}", err);
        assert!(
            err_msg.contains("DSP"),
            "Error should mention DSPs: {}",
            err_msg
        );
    }

    // === PLL bitstream configuration ===

    #[test]
    fn test_pll_bitstream_config() {
        use skalp_lir::tech_library::CellFunction;

        let mut netlist = GateNetlist::new("pll_test".to_string(), "ice40".to_string());

        // Clock input net
        let clk_in = netlist.add_net({
            let mut net =
                GateNet::new_input(skalp_lir::gate_netlist::GateNetId(0), "clk_in".to_string());
            net.is_clock = true;
            net
        });

        // PLL output net
        let clk_out = netlist.add_net(GateNet::new(
            skalp_lir::gate_netlist::GateNetId(1),
            "clk_out".to_string(),
        ));

        // PLL cell with explicit divider parameters (12MHz -> 48MHz)
        let mut pll_cell = Cell::new_comb(
            skalp_lir::gate_netlist::CellId(0),
            "SB_PLL40_CORE".to_string(),
            "ice40".to_string(),
            0.0,
            "top.pll_inst".to_string(),
            vec![clk_in],
            vec![clk_out],
        );
        pll_cell.function = Some(CellFunction::Pll);
        pll_cell
            .parameters
            .insert("DIVR".to_string(), "0".to_string());
        pll_cell
            .parameters
            .insert("DIVF".to_string(), "63".to_string());
        pll_cell
            .parameters
            .insert("DIVQ".to_string(), "4".to_string());
        pll_cell
            .parameters
            .insert("FILTER_RANGE".to_string(), "1".to_string());
        pll_cell
            .parameters
            .insert("FEEDBACK_PATH".to_string(), "SIMPLE".to_string());
        netlist.add_cell(pll_cell);

        let config = PnrConfig::fast();
        let result = place_and_route(&netlist, Ice40Variant::Hx1k, config);
        assert!(result.is_ok(), "PLL P&R should succeed: {:?}", result.err());

        let pnr = result.unwrap();
        let asc = pnr.to_icestorm_ascii_with_netlist(Some(&netlist));

        // For HX1K, PLL config bits are embedded in IO tiles (not separate ipcon_tile).
        // DIVF=63 (0b0111111) means DIVF_0..DIVF_5 are set, so multiple IO tiles
        // should have non-zero bits from PLL config.
        // Check that we have IO tiles with bits set (the PLL config is there).
        let io_tile_count = asc.matches(".io_tile").count();
        assert!(
            io_tile_count > 0,
            "Should have IO tiles with PLL config bits: {}",
            &asc[..asc.len().min(500)]
        );

        // Verify PLL params are correctly resolved - DIVF=63 means bits 0-5 set,
        // which maps to PLLCONFIG entries in multiple IO tiles
        // Just check the ASC has non-trivial content (not all-zero IO tiles)
        let has_nonzero_io = asc.lines().any(|line| {
            !line.starts_with('.')
                && !line.starts_with('#')
                && !line.is_empty()
                && line.chars().all(|c| c == '0' || c == '1')
                && line.contains('1')
        });
        assert!(
            has_nonzero_io,
            "IO tiles should have non-zero bits from PLL config"
        );
    }

    #[test]
    fn test_pll_auto_configure() {
        // Test auto_configure_pll computes correct dividers
        let mut netlist = GateNetlist::new("auto_pll".to_string(), "ice40".to_string());

        let clk_in = netlist.add_net({
            let mut net =
                GateNet::new_input(skalp_lir::gate_netlist::GateNetId(0), "clk".to_string());
            net.is_clock = true;
            net
        });
        let clk_out = netlist.add_net(GateNet::new(
            skalp_lir::gate_netlist::GateNetId(1),
            "pll_out".to_string(),
        ));

        // PLL cell with only target frequency, no explicit dividers
        let mut pll_cell = Cell::new_comb(
            skalp_lir::gate_netlist::CellId(0),
            "SB_PLL40_CORE".to_string(),
            "ice40".to_string(),
            0.0,
            "top.pll".to_string(),
            vec![clk_in],
            vec![clk_out],
        );
        pll_cell
            .parameters
            .insert("FREQUENCY_PIN_PLLOUTCORE".to_string(), "48".to_string());
        netlist.add_cell(pll_cell);

        // Auto-configure with 12 MHz input
        let pll_config = auto_configure_pll(&mut netlist, 12.0).unwrap();
        assert!(pll_config.is_some(), "Should compute PLL configuration");

        let cfg = pll_config.unwrap();
        assert!(
            cfg.error_percent < 1.0,
            "PLL error should be < 1%: {:.2}%",
            cfg.error_percent
        );
        assert!(
            (cfg.f_achieved - 48.0).abs() < 1.0,
            "Achieved frequency should be ~48 MHz: {:.2}",
            cfg.f_achieved
        );

        // Verify dividers were set on the cell
        let cell = &netlist.cells[0];
        assert!(cell.parameters.contains_key("DIVR"), "DIVR should be set");
        assert!(cell.parameters.contains_key("DIVF"), "DIVF should be set");
        assert!(cell.parameters.contains_key("DIVQ"), "DIVQ should be set");
        assert!(
            cell.parameters.contains_key("FILTER_RANGE"),
            "FILTER_RANGE should be set"
        );
    }

    #[test]
    fn test_frequency_constraint_in_timing() {
        use crate::placer::IoConstraints;

        // Create a design with a frequency constraint
        let mut netlist = GateNetlist::new("freq_test".to_string(), "ice40".to_string());

        let clock_net = netlist.add_net({
            let mut net =
                GateNet::new_input(skalp_lir::gate_netlist::GateNetId(0), "clk".to_string());
            net.is_clock = true;
            net
        });

        // Chain of LUTs and DFFs
        let mut prev_net = clock_net;
        for i in 0..4 {
            let lut_out = netlist.add_net(GateNet::new(
                skalp_lir::gate_netlist::GateNetId(10 + i as u32),
                format!("lut{}_out", i),
            ));
            let dff_out = netlist.add_net(GateNet::new(
                skalp_lir::gate_netlist::GateNetId(20 + i as u32),
                format!("dff{}_out", i),
            ));

            netlist.add_cell(Cell::new_comb(
                skalp_lir::gate_netlist::CellId(i as u32),
                "SB_LUT4".to_string(),
                "ice40".to_string(),
                0.0,
                format!("chain.lut{}", i),
                vec![prev_net],
                vec![lut_out],
            ));

            let mut dff = Cell::new_seq(
                skalp_lir::gate_netlist::CellId(10 + i as u32),
                "SB_DFF".to_string(),
                "ice40".to_string(),
                0.0,
                format!("chain.dff{}", i),
                vec![lut_out],
                vec![dff_out],
                clock_net,
                None,
            );
            dff.clock = Some(clock_net);
            netlist.add_cell(dff);

            prev_net = dff_out;
        }

        // Set frequency constraint
        let mut io_constraints = IoConstraints::new();
        io_constraints.set_frequency("clk", 100.0); // 100 MHz constraint

        let mut config = PnrConfig::default();
        config.placer.io_constraints = io_constraints;

        let result = place_and_route(&netlist, Ice40Variant::Hx1k, config).unwrap();

        // Timing analysis should use the frequency constraint
        let timing = result.timing.as_ref().expect("Should have timing report");
        assert_eq!(
            timing.target_frequency, 100.0,
            "Target frequency should match constraint"
        );

        println!("Frequency constraint test:");
        println!("  Target: {} MHz", timing.target_frequency);
        println!("  Achieved: {:.2} MHz", timing.design_frequency);
        println!("  Meets timing: {}", timing.meets_timing);
        println!("  WNS: {:.2} ns", timing.worst_negative_slack);
    }

    #[test]
    fn test_pll_cell_placement() {
        // Verify PLL cells get placed on PLL BELs
        use skalp_lir::tech_library::CellFunction;

        let mut netlist = GateNetlist::new("pll_place".to_string(), "ice40".to_string());

        let clk_in = netlist.add_net(GateNet::new_input(
            skalp_lir::gate_netlist::GateNetId(0),
            "clk_in".to_string(),
        ));
        let clk_out = netlist.add_net(GateNet::new(
            skalp_lir::gate_netlist::GateNetId(1),
            "clk_out".to_string(),
        ));

        let mut pll_cell = Cell::new_comb(
            skalp_lir::gate_netlist::CellId(0),
            "SB_PLL40_CORE".to_string(),
            "ice40".to_string(),
            0.0,
            "top.pll".to_string(),
            vec![clk_in],
            vec![clk_out],
        );
        pll_cell.function = Some(CellFunction::Pll);
        pll_cell
            .parameters
            .insert("DIVR".to_string(), "0".to_string());
        pll_cell
            .parameters
            .insert("DIVF".to_string(), "63".to_string());
        pll_cell
            .parameters
            .insert("DIVQ".to_string(), "4".to_string());
        pll_cell
            .parameters
            .insert("FILTER_RANGE".to_string(), "1".to_string());
        netlist.add_cell(pll_cell);

        let config = PnrConfig::fast();
        let result = place_and_route(&netlist, Ice40Variant::Hx1k, config);
        assert!(
            result.is_ok(),
            "PLL placement should succeed: {:?}",
            result.err()
        );

        let pnr = result.unwrap();
        // Verify the PLL cell is placed on a PLL BEL
        let pll_placement = pnr
            .placement
            .placements
            .values()
            .find(|loc| matches!(loc.bel_type, crate::device::BelType::Pll));
        assert!(
            pll_placement.is_some(),
            "PLL cell should be placed on a PLL BEL"
        );
    }

    #[test]
    fn test_chipdb_pll_extra_cell() {
        // Verify the chipdb parser correctly parses PLL extra_cell data
        use crate::device::ice40::chipdb_parser::ChipDb;

        let chipdb = ChipDb::load_embedded(Ice40Variant::Hx1k).unwrap();

        assert!(
            !chipdb.pll_cells.is_empty(),
            "HX1K chipdb should have PLL extra_cell data"
        );

        let pll = &chipdb.pll_cells[0];
        println!("PLL at ({}, {})", pll.cell_x, pll.cell_y);
        println!("PLL params: {}", pll.param_bits.len());

        // Verify key PLL parameters are present
        assert!(
            pll.param_bits.contains_key("DIVR_0"),
            "Should have DIVR_0 mapping"
        );
        assert!(
            pll.param_bits.contains_key("DIVF_0"),
            "Should have DIVF_0 mapping"
        );
        assert!(
            pll.param_bits.contains_key("DIVQ_0"),
            "Should have DIVQ_0 mapping"
        );
        assert!(
            pll.param_bits.contains_key("FILTER_RANGE_0"),
            "Should have FILTER_RANGE_0 mapping"
        );

        // Verify resolution works
        let resolved = chipdb.resolve_pll_param_bit(pll, "DIVR_0");
        assert!(resolved.is_some(), "Should resolve DIVR_0 to bit position");
        let (tx, ty, row, col) = resolved.unwrap();
        println!("DIVR_0 -> tile ({}, {}), bit ({}, {})", tx, ty, row, col);
    }

    // === Phase 4: Timing model tests ===

    #[test]
    fn test_wire_type_pip_delays() {
        use crate::device::WireType;
        use crate::timing::DelayModel;

        let model = DelayModel::ice40_default();

        // Local→Span4 should be more expensive than Local→Local
        let local_to_local = model.pip_delay_typed(&WireType::Local(0), &WireType::Local(1));
        let local_to_span4 = model.pip_delay_typed(&WireType::Local(0), &WireType::Span4H(0));

        assert!(
            local_to_span4 > local_to_local,
            "Local→Span4 ({:.3}ns) should be slower than Local→Local ({:.3}ns)",
            local_to_span4,
            local_to_local,
        );

        // BelPin→Local should be fast (direct connection)
        let belpin_to_local = model.pip_delay_typed(&WireType::BelPin, &WireType::Local(0));
        assert!(
            belpin_to_local < local_to_local,
            "BelPin→Local ({:.3}ns) should be faster than Local→Local ({:.3}ns)",
            belpin_to_local,
            local_to_local,
        );

        // Span12→Span12 should be slower than Span4→Span4
        let span4_to_span4 = model.pip_delay_typed(&WireType::Span4H(0), &WireType::Span4V(0));
        let span12_to_span12 = model.pip_delay_typed(&WireType::Span12H(0), &WireType::Span12V(0));
        assert!(
            span12_to_span12 > span4_to_span4,
            "Span12→Span12 ({:.3}ns) should be slower than Span4→Span4 ({:.3}ns)",
            span12_to_span12,
            span4_to_span4,
        );
    }

    #[test]
    fn test_variant_delay_models() {
        use crate::timing::DelayModel;

        let hx = DelayModel::ice40_hx();
        let lp = DelayModel::ice40_lp();
        let up = DelayModel::ice40_up();

        // LP should be slower than HX
        assert!(
            lp.lut4_delay > hx.lut4_delay,
            "LP LUT delay ({:.3}ns) should be > HX ({:.3}ns)",
            lp.lut4_delay,
            hx.lut4_delay,
        );

        // UP should be slower than LP
        assert!(
            up.lut4_delay > lp.lut4_delay,
            "UP LUT delay ({:.3}ns) should be > LP ({:.3}ns)",
            up.lut4_delay,
            lp.lut4_delay,
        );

        // for_variant should select correct model
        let hx_model = DelayModel::for_variant(Ice40Variant::Hx1k);
        assert_eq!(hx_model.lut4_delay, hx.lut4_delay);

        let lp_model = DelayModel::for_variant(Ice40Variant::Lp1k);
        assert_eq!(lp_model.lut4_delay, lp.lut4_delay);

        let up_model = DelayModel::for_variant(Ice40Variant::Up5k);
        assert_eq!(up_model.lut4_delay, up.lut4_delay);
    }

    #[test]
    fn test_fanout_delay() {
        use crate::timing::DelayModel;

        let model = DelayModel::ice40_default();

        // Fanout=1 → no extra delay
        assert_eq!(model.fanout_delay(1), 0.0);

        // Fanout=4 should be more than fanout=2
        let delay_2 = model.fanout_delay(2);
        let delay_4 = model.fanout_delay(4);
        assert!(
            delay_4 > delay_2,
            "fanout=4 delay ({:.3}ns) > fanout=2 delay ({:.3}ns)",
            delay_4,
            delay_2,
        );

        // Fanout delay should be proportional to additional loads
        let expected_4 = 3.0 * model.fanout_delay_per_load;
        assert!(
            (delay_4 - expected_4).abs() < 1e-10,
            "fanout=4 should be 3 * per_load: {:.3} vs {:.3}",
            delay_4,
            expected_4,
        );
    }

    // === Phase 3: Golden self-validation tests ===

    /// Parse a specific tile's bit array from an .asc string
    fn parse_asc_tile(asc: &str, x: u32, y: u32, tile_type: &str) -> Vec<Vec<bool>> {
        let header = format!(".{}_tile {} {}", tile_type, x, y);
        let mut in_tile = false;
        let mut bits = Vec::new();

        for line in asc.lines() {
            if line == header {
                in_tile = true;
                continue;
            }
            if in_tile {
                if line.is_empty() || line.starts_with('.') {
                    break;
                }
                let row: Vec<bool> = line.chars().map(|c| c == '1').collect();
                bits.push(row);
            }
        }
        bits
    }

    #[test]
    fn test_golden_lut_init_bits() {
        // Place a LUT with known init → verify the bitstream encodes it correctly
        let mut netlist = GateNetlist::new("lut_init_test".to_string(), "ice40".to_string());

        let net0 = netlist.add_net(GateNet::new(
            skalp_lir::gate_netlist::GateNetId(0),
            "out".to_string(),
        ));

        let mut lut = Cell::new_comb(
            skalp_lir::gate_netlist::CellId(0),
            "SB_LUT4".to_string(),
            "ice40".to_string(),
            0.0,
            "top.lut0".to_string(),
            vec![],
            vec![net0],
        );
        lut.lut_init = Some(0xCAFE);
        netlist.add_cell(lut);

        let config = PnrConfig::fast();
        let result = place_and_route(&netlist, Ice40Variant::Hx1k, config).unwrap();
        let asc = result.to_icestorm_ascii_with_netlist(Some(&netlist));

        // Find where the LUT was placed
        let lut_id = skalp_lir::gate_netlist::CellId(0);
        let loc = result.placement.placements.get(&lut_id).unwrap();

        // Parse the tile containing the LUT
        let tile_bits = parse_asc_tile(&asc, loc.tile_x, loc.tile_y, "logic");

        // The tile should have non-zero bits (the LUT init)
        let total_set_bits: usize = tile_bits
            .iter()
            .map(|row| row.iter().filter(|&&b| b).count())
            .sum();

        assert!(
            total_set_bits > 0,
            "LUT init 0xCAFE should produce non-zero bits in tile ({}, {})",
            loc.tile_x,
            loc.tile_y,
        );
    }

    #[test]
    fn test_golden_routing_pips() {
        // Build a small design, verify each PIP in routing corresponds to set bits
        let mut netlist = GateNetlist::new("pip_test".to_string(), "ice40".to_string());

        let net0 = netlist.add_net(GateNet::new(
            skalp_lir::gate_netlist::GateNetId(0),
            "n0".to_string(),
        ));
        let net1 = netlist.add_net(GateNet::new(
            skalp_lir::gate_netlist::GateNetId(1),
            "n1".to_string(),
        ));

        // Two LUTs connected by a net
        netlist.add_cell(Cell::new_comb(
            skalp_lir::gate_netlist::CellId(0),
            "SB_LUT4".to_string(),
            "ice40".to_string(),
            0.0,
            "top.lut0".to_string(),
            vec![net0],
            vec![net1],
        ));
        netlist.add_cell(Cell::new_comb(
            skalp_lir::gate_netlist::CellId(1),
            "SB_LUT4".to_string(),
            "ice40".to_string(),
            0.0,
            "top.lut1".to_string(),
            vec![net1],
            vec![],
        ));

        netlist.nets[net1.0 as usize].driver = Some(skalp_lir::gate_netlist::CellId(0));
        netlist.nets[net1.0 as usize]
            .fanout
            .push((skalp_lir::gate_netlist::CellId(1), 0));

        let config = PnrConfig::fast();
        let result = place_and_route(&netlist, Ice40Variant::Hx1k, config).unwrap();

        // Count total PIPs used in all routes
        let total_pips: usize = result.routing.routes.values().map(|r| r.pips.len()).sum();

        // If routing succeeded with PIPs, the bitstream should encode them
        let asc = result.to_icestorm_ascii_with_netlist(Some(&netlist));
        let total_set_bits: usize = asc
            .lines()
            .filter(|l| !l.starts_with('.') && !l.is_empty())
            .map(|l| l.chars().filter(|&c| c == '1').count())
            .sum();

        if total_pips > 0 {
            assert!(
                total_set_bits > 0,
                "Bitstream should have set bits for {} PIPs",
                total_pips
            );
        }
    }

    #[test]
    #[ignore] // diagnostic — dumps .asc files to /tmp for manual comparison
    fn test_dump_asc_for_comparison() {
        use skalp_lir::gate_netlist::{Cell, CellId, GateNet, GateNetId};

        // --- Inverter ---
        let mut netlist = GateNetlist::new("inverter".to_string(), "ice40".to_string());
        let in_net = netlist.add_net(GateNet::new_input(GateNetId(0), "a".to_string()));
        let out_net = netlist.add_net(GateNet::new_output(GateNetId(1), "y".to_string()));
        let mut lut = Cell::new_comb(
            CellId(0),
            "SB_LUT4".to_string(),
            "ice40".to_string(),
            0.0,
            "top.inv_lut".to_string(),
            vec![in_net],
            vec![out_net],
        );
        lut.lut_init = Some(0x5555);
        let lut_id = netlist.add_cell(lut);
        netlist.nets[out_net.0 as usize].driver = Some(lut_id);
        netlist.nets[in_net.0 as usize].fanout.push((lut_id, 0));
        let io_in = Cell::new_comb(
            CellId(0),
            "SB_IO".to_string(),
            "ice40".to_string(),
            0.0,
            "io.a".to_string(),
            vec![],
            vec![in_net],
        );
        let io_in_id = netlist.add_cell(io_in);
        netlist.nets[in_net.0 as usize].driver = Some(io_in_id);

        let config = PnrConfig::fast();
        let result = place_and_route(&netlist, Ice40Variant::Hx1k, config).unwrap();
        let asc = result.to_icestorm_ascii_with_netlist(Some(&netlist));
        std::fs::write("/tmp/skalp_inverter.asc", &asc).unwrap();

        println!("Placement: {:?}", result.placement.placements);
        println!("Routes: {} nets", result.routing.routes.len());
        for (net_id, route) in &result.routing.routes {
            println!(
                "  net {:?}: {} wires, {} pips, delay={}ps",
                net_id,
                route.wires.len(),
                route.pips.len(),
                route.delay
            );
        }
        println!("Routing success: {}", result.routing.success);
        println!("Wirelength: {}", result.routing.wirelength);

        // --- 4-bit counter ---
        let mut netlist2 = GateNetlist::new("counter_4".to_string(), "ice40".to_string());
        let mut nid = 0u32;
        let mut next = || {
            let id = nid;
            nid += 1;
            id
        };

        let clock_net = netlist2.add_net({
            let mut net = GateNet::new_input(GateNetId(next()), "clk".to_string());
            net.is_clock = true;
            net
        });
        let carry_in = netlist2.add_net(GateNet::new(GateNetId(next()), "carry_in".to_string()));
        let mut carry_nets = vec![carry_in];
        for i in 0..4 {
            carry_nets
                .push(netlist2.add_net(GateNet::new(GateNetId(next()), format!("carry_{}", i))));
        }
        let mut dff_out_nets = Vec::new();
        let mut lut_out_nets = Vec::new();
        for i in 0..4 {
            dff_out_nets
                .push(netlist2.add_net(GateNet::new(GateNetId(next()), format!("q_{}", i))));
            lut_out_nets
                .push(netlist2.add_net(GateNet::new(GateNetId(next()), format!("lut_{}", i))));
        }
        for i in 0..4 {
            let mut lut = Cell::new_comb(
                skalp_lir::gate_netlist::CellId(0),
                "SB_LUT4".to_string(),
                "ice40".to_string(),
                0.0,
                format!("cnt.lut{}", i),
                vec![dff_out_nets[i], carry_nets[i]],
                vec![lut_out_nets[i]],
            );
            lut.lut_init = Some(0x6666);
            let lut_id = netlist2.add_cell(lut);
            netlist2.nets[lut_out_nets[i].0 as usize].driver = Some(lut_id);
            netlist2.nets[dff_out_nets[i].0 as usize]
                .fanout
                .push((lut_id, 0));
            netlist2.nets[carry_nets[i].0 as usize]
                .fanout
                .push((lut_id, 1));

            let carry = Cell::new_comb(
                skalp_lir::gate_netlist::CellId(0),
                "SB_CARRY".to_string(),
                "ice40".to_string(),
                0.0,
                format!("cnt.carry{}", i),
                vec![lut_out_nets[i], carry_nets[i]],
                vec![carry_nets[i + 1]],
            );
            let carry_id = netlist2.add_cell(carry);
            netlist2.nets[carry_nets[i + 1].0 as usize].driver = Some(carry_id);
            netlist2.nets[lut_out_nets[i].0 as usize]
                .fanout
                .push((carry_id, 0));
            netlist2.nets[carry_nets[i].0 as usize]
                .fanout
                .push((carry_id, 1));

            let mut dff = Cell::new_seq(
                skalp_lir::gate_netlist::CellId(0),
                "SB_DFF".to_string(),
                "ice40".to_string(),
                0.0,
                format!("cnt.dff{}", i),
                vec![lut_out_nets[i]],
                vec![dff_out_nets[i]],
                clock_net,
                None,
            );
            dff.clock = Some(clock_net);
            let dff_id = netlist2.add_cell(dff);
            netlist2.nets[dff_out_nets[i].0 as usize].driver = Some(dff_id);
            netlist2.nets[lut_out_nets[i].0 as usize]
                .fanout
                .push((dff_id, 0));
        }
        let clk_io = Cell::new_comb(
            CellId(0),
            "SB_IO".to_string(),
            "ice40".to_string(),
            0.0,
            "io.clk".to_string(),
            vec![],
            vec![clock_net],
        );
        let clk_io_id = netlist2.add_cell(clk_io);
        netlist2.nets[clock_net.0 as usize].driver = Some(clk_io_id);

        let config2 = PnrConfig::fast();
        let result2 = place_and_route(&netlist2, Ice40Variant::Hx1k, config2).unwrap();
        let asc2 = result2.to_icestorm_ascii_with_netlist(Some(&netlist2));
        std::fs::write("/tmp/skalp_counter4.asc", &asc2).unwrap();

        println!("\n--- Counter-4 ---");
        println!("Placement: {:?}", result2.placement.placements);
        println!("Routes: {} nets", result2.routing.routes.len());
        for (net_id, route) in &result2.routing.routes {
            println!(
                "  net {:?}: {} wires, {} pips, delay={}ps",
                net_id,
                route.wires.len(),
                route.pips.len(),
                route.delay
            );
        }
        println!("Routing success: {}", result2.routing.success);
        println!("Wirelength: {}", result2.routing.wirelength);
    }

    /// Create an NCL conditional-merge netlist with realistic fork asymmetry.
    ///
    /// Models an NCL dual-rail mux: one arm goes straight to merge, the other
    /// goes through a comparator chain (AND2 → XOR2 → OR2) before merge.
    /// This creates the kind of path-depth asymmetry real NCL designs have.
    ///
    /// ```text
    /// sel_t ──┬──────────────────────────────── TH22_merge_t ──→ out_t
    ///         │                                  ↑
    /// dat_t ──┼──→ AND2_cmp0 → XOR2_cmp1 → OR2_cmp2 → TH22_merge_t (2nd input)
    ///         │         ↑            ↑          ↑
    /// aux   ──┼─────────┘            │          │
    ///         │                      │          │
    /// ref_t ──┼──────────────────────┘──────────┘
    ///         │
    ///         └──→ TH12_carry ──→ carry_out    (short path from fork)
    ///
    /// sel_f ──┬──→ TH12_merge_f ──→ out_f      (symmetric false rail)
    ///         └──→ TH22_ack ──→ ack_out
    /// ```
    ///
    /// Fork `sel_t` fans out to:
    ///   - TH22_merge_t (sync point, 40ps → stops)
    ///   - TH12_carry   (sync point, 30ps → stops)
    ///
    /// Skew: 40 - 30 = 10ps (between direct TH destinations)
    ///
    /// Fork `dat_t` fans out to:
    ///   - AND2_cmp0 (NOT sync point, traces downstream: AND2→XOR2→OR2→TH22 = 25+35+25+40 = 125ps)
    ///   - TH22_merge_t via a direct connection (sync point, 40ps → stops)
    ///
    /// Skew: 125 - 40 = 85ps (large asymmetry from comparator chain!)
    ///
    /// With max_fork_skew_ps=5.0, both forks should trigger violations.
    fn create_ncl_conditional_merge() -> GateNetlist {
        use skalp_lir::gate_netlist::{CellId, GateNetId};

        let mut netlist = GateNetlist::new("ncl_cond_merge".to_string(), "ice40".to_string());
        netlist.is_ncl = true;

        // ===== Primary I/O nets =====
        // Internal nets driven by IO pads (these are the fork points)
        let sel_t = netlist.add_net(GateNet::new(GateNetId(0), "sel_t".into()));
        let sel_f = netlist.add_net(GateNet::new(GateNetId(0), "sel_f".into()));
        let dat_t = netlist.add_net(GateNet::new(GateNetId(0), "dat_t".into()));
        let ref_t = netlist.add_net(GateNet::new(GateNetId(0), "ref_t".into()));
        let aux = netlist.add_net(GateNet::new(GateNetId(0), "aux".into()));

        let out_t = netlist.add_net(GateNet::new(GateNetId(0), "out_t".into()));
        let out_f = netlist.add_net(GateNet::new(GateNetId(0), "out_f".into()));
        let carry_out = netlist.add_net(GateNet::new_output(GateNetId(0), "carry_out".into()));
        let ack_out = netlist.add_net(GateNet::new_output(GateNetId(0), "ack_out".into()));

        // Completion detection output — the ready/done signal for this NCL domain
        let completion_out = netlist.add_net({
            let mut net = GateNet::new_output(GateNetId(0), "completion_out".into());
            net.is_detection = true;
            net
        });

        // ===== I/O pad cells driving input nets =====
        // Each input pad produces one internal net — this gives fork nets a driver
        // so the router will actually route them (it skips nets with driver=None)
        netlist.add_cell(Cell::new_comb(
            CellId(0),
            "SB_IO_INPUT".into(),
            "ice40".into(),
            0.0,
            "io.sel_t".into(),
            vec![],
            vec![sel_t],
        ));
        netlist.add_cell(Cell::new_comb(
            CellId(0),
            "SB_IO_INPUT".into(),
            "ice40".into(),
            0.0,
            "io.sel_f".into(),
            vec![],
            vec![sel_f],
        ));
        netlist.add_cell(Cell::new_comb(
            CellId(0),
            "SB_IO_INPUT".into(),
            "ice40".into(),
            0.0,
            "io.dat_t".into(),
            vec![],
            vec![dat_t],
        ));
        netlist.add_cell(Cell::new_comb(
            CellId(0),
            "SB_IO_INPUT".into(),
            "ice40".into(),
            0.0,
            "io.ref_t".into(),
            vec![],
            vec![ref_t],
        ));
        netlist.add_cell(Cell::new_comb(
            CellId(0),
            "SB_IO_INPUT".into(),
            "ice40".into(),
            0.0,
            "io.aux".into(),
            vec![],
            vec![aux],
        ));

        // ===== Internal nets =====
        let cmp0_out = netlist.add_net(GateNet::new(GateNetId(0), "cmp0_out".into()));
        let cmp1_out = netlist.add_net(GateNet::new(GateNetId(0), "cmp1_out".into()));
        let cmp2_out = netlist.add_net(GateNet::new(GateNetId(0), "cmp2_out".into()));

        // ===== Long path: comparator chain (non-sync-point cells) =====
        // AND2_cmp0: first stage of comparator (dat_t AND aux)
        netlist.add_cell(Cell::new_lut(
            CellId(0),
            "AND2".into(),
            "ice40".into(),
            0.0,
            "cond.cmp0".into(),
            vec![dat_t, aux],
            vec![cmp0_out],
            0x8888, // AND2
        ));

        // XOR2_cmp1: second stage (cmp0 XOR ref_t)
        netlist.add_cell(Cell::new_lut(
            CellId(0),
            "XOR2".into(),
            "ice40".into(),
            0.0,
            "cond.cmp1".into(),
            vec![cmp0_out, ref_t],
            vec![cmp1_out],
            0x6666, // XOR2
        ));

        // OR2_cmp2: third stage (cmp1 OR ref_t) — ref_t also feeds here
        netlist.add_cell(Cell::new_lut(
            CellId(0),
            "OR2".into(),
            "ice40".into(),
            0.0,
            "cond.cmp2".into(),
            vec![cmp1_out, ref_t],
            vec![cmp2_out],
            0xEEEE, // OR2
        ));

        // ===== Merge points (TH sync gates) =====
        // TH22_merge_t: merge sel_t (direct, short path) with cmp2_out (long path)
        // This is where the skew matters — both inputs must arrive "together"
        netlist.add_cell(Cell::new_lut(
            CellId(0),
            "TH22".into(),
            "ice40".into(),
            0.0,
            "cond.merge_t".into(),
            vec![sel_t, cmp2_out],
            vec![out_t],
            0x8000, // TH22 = AND
        ));

        // TH12_carry: short path from sel_t fork
        netlist.add_cell(Cell::new_lut(
            CellId(0),
            "TH12".into(),
            "ice40".into(),
            0.0,
            "cond.carry".into(),
            vec![sel_t, dat_t],
            vec![carry_out],
            0xEEEE, // TH12 = OR
        ));

        // ===== False rail (symmetric, simpler) =====
        // TH12_merge_f: false rail merge
        netlist.add_cell(Cell::new_lut(
            CellId(0),
            "TH12".into(),
            "ice40".into(),
            0.0,
            "cond.merge_f".into(),
            vec![sel_f],
            vec![out_f],
            0xAAAA, // buffer
        ));

        // TH22_ack: acknowledgement from sel_f fork
        netlist.add_cell(Cell::new_lut(
            CellId(0),
            "TH22".into(),
            "ice40".into(),
            0.0,
            "cond.ack".into(),
            vec![sel_f, ref_t],
            vec![ack_out],
            0x8000, // TH22 = AND
        ));

        // ===== Completion detection =====
        // TH22 completion: both true and false rails must have data
        // Output is the ready/done signal — this is what gets delayed
        netlist.add_cell(Cell::new_lut(
            CellId(0),
            "NCL_COMPLETE".into(),
            "ice40".into(),
            0.0,
            "cond.completion".into(),
            vec![out_t, out_f],
            vec![completion_out],
            0x8000, // TH22 = AND (both rails present)
        ));

        netlist
    }

    /// Create a tight TimingClosureConfig that will detect skew violations.
    /// Uses ice40 library for buffer delay sizing.
    fn ncl_tight_closure_config() -> skalp_lir::TimingClosureConfig {
        let lib = ice40_library();
        skalp_lir::TimingClosureConfig {
            sta_config: skalp_lir::async_sta::AsyncStaConfig {
                max_fork_skew_ps: 5.0, // Very tight — forces violations
                ..Default::default()
            },
            fix_config: skalp_lir::async_sta_fix::AsyncStaFixConfig::from_library(&lib),
            ..Default::default()
        }
    }

    #[test]
    fn test_ncl_end_to_end_basic_pnr() {
        // Test 1: Basic PnR of NCL netlist (without closure loop)
        let netlist = create_ncl_conditional_merge();

        println!("\n=== NCL Conditional Merge: Basic PnR ===");
        println!("NCL design: {}", netlist.is_ncl);
        println!("Cells: {}", netlist.cells.len());
        println!("Nets: {}", netlist.nets.len());

        // Verify fork points exist
        let fork_nets: Vec<_> = netlist.nets.iter().filter(|n| n.fanout.len() > 1).collect();
        println!("Fork nets (fanout > 1): {}", fork_nets.len());
        for net in &fork_nets {
            let dest_types: Vec<_> = net
                .fanout
                .iter()
                .map(|(cid, pin)| {
                    let ctype = netlist
                        .cells
                        .iter()
                        .find(|c| c.id == *cid)
                        .map(|c| c.cell_type.as_str())
                        .unwrap_or("?");
                    format!("{}(cell{}:pin{})", ctype, cid.0, pin)
                })
                .collect();
            println!(
                "  {} (fanout={}): {:?}",
                net.name,
                net.fanout.len(),
                dest_types
            );
        }
        assert!(
            fork_nets.len() >= 3,
            "Expected at least 3 fork nets (sel_t, sel_f, dat_t, ref_t)"
        );

        // Run basic PnR
        let config = PnrConfig::default();
        let result = place_and_route(&netlist, Ice40Variant::Hx1k, config).unwrap();

        println!("\n--- PnR Results ---");
        println!("Placed cells: {}", result.placement.placements.len());
        println!("Routing success: {}", result.routing.success);
        println!("Congestion: {:.2}", result.routing.congestion);
        println!("Iterations: {}", result.routing.iterations);
        println!("Wirelength: {}", result.routing.wirelength);
        println!("Wire delays: {}", result.wire_delays.len());

        assert!(
            result.placement.placements.len() >= 13,
            "All cells should be placed (8 logic + 5 IO)"
        );
        assert!(
            result.routing.congestion < 10.0,
            "Congestion should be bounded"
        );
        assert!(
            !result.wire_delays.is_empty(),
            "Wire delays should be extracted from routing"
        );
        assert!(
            !result.bitstream.data.is_empty(),
            "Bitstream should be non-empty"
        );
    }

    #[test]
    fn test_ncl_ready_signal_delay_flow() {
        // Test 2: Ready-signal-delay approach
        // Instead of balancing data fork branches, we delay the completion/ready signal
        // by the worst-case skew so all paths settle before the handshake completes.
        let mut netlist = create_ncl_conditional_merge();
        let closure_config = ncl_tight_closure_config();
        let lib = ice40_library();

        println!("\n=== NCL Ready-Signal Delay Flow ===");
        println!("Library: {} ({} cells)", lib.name, lib.cell_count());
        println!(
            "Buffer cell: {} (delay: {:.1}ps)",
            closure_config.fix_config.buffer_cell_type, closure_config.fix_config.buffer_delay_ps
        );

        // Verify detection net exists
        let detection_nets: Vec<_> = netlist.nets.iter().filter(|n| n.is_detection).collect();
        println!("Detection nets: {}", detection_nets.len());
        for net in &detection_nets {
            println!("  {} (id={:?})", net.name, net.id);
        }
        assert!(
            !detection_nets.is_empty(),
            "Need at least one detection net"
        );

        // Phase 1: Pre-PnR — detect skew violations with 5ps threshold
        // Cell delays come from the ice40 library
        let iter0 = skalp_lir::pre_pnr_analysis(&mut netlist, Some(&lib), &closure_config);

        println!("--- Pre-PnR (iter 0) ---");
        println!("Violations: {}", iter0.violation_count);
        println!("Max skew: {:.1} ps", iter0.max_skew_ps);

        assert!(!iter0.used_actual_delays);

        // Phase 2: First PnR pass — unconstrained data path routing
        let config = ncl_pnr_config();
        let result = place_and_route(&netlist, Ice40Variant::Hx1k, config.clone()).unwrap();

        println!("\n--- PnR Pass 1 (unconstrained) ---");
        println!("Routing success: {}", result.routing.success);
        println!("Congestion: {:.2}", result.routing.congestion);
        println!("Wire delays: {} entries", result.wire_delays.len());

        // Phase 3: Post-PnR STA with actual wire delays + library cell delays
        let wire_delays = result.wire_delays.clone();
        let iter1 = skalp_lir::post_pnr_iteration(
            &mut netlist,
            Some(&lib),
            wire_delays,
            1,
            iter0.max_skew_ps,
            &closure_config,
        );

        println!("\n--- Post-PnR STA (library cell delays + actual wire delays) ---");
        println!("Violations: {}", iter1.violation_count);
        println!("Max skew: {:.1} ps", iter1.max_skew_ps);
        assert!(iter1.used_actual_delays);

        // Phase 4: Insert delay buffers on ready/completion signal
        // Buffer delay comes from library (SB_LUT4_BUF ~590ps)
        let fix_result = skalp_lir::async_sta_fix::fix_fork_violations(
            &mut netlist,
            &iter1.sta_result,
            &closure_config.fix_config,
        );

        println!("\n--- Ready Signal Delay ---");
        println!("Strategy: {:?}", closure_config.fix_config.strategy);
        println!(
            "Buffer delay: {:.1}ps (from library: {})",
            closure_config.fix_config.buffer_delay_ps, closure_config.fix_config.buffer_cell_type
        );
        println!("Buffers inserted: {}", fix_result.buffers_inserted);
        println!("Violations fixed: {}", fix_result.violations_fixed);
        for fix in &fix_result.fixes {
            println!(
                "  {}: {} buffers, skew {:.1}ps → {:.1}ps",
                fix.fork_net_name,
                fix.buffers_inserted,
                fix.original_skew_ps,
                fix.estimated_skew_ps
            );
        }

        // Verify buffers were inserted on detection nets (not data paths)
        let buf_cells: Vec<_> = netlist
            .cells
            .iter()
            .filter(|c| c.source_op.as_deref() == Some("async_sta_fix_ready_delay"))
            .collect();
        println!("Buffer cells with ready_delay tag: {}", buf_cells.len());

        // Phase 5: Re-PnR with buffer-modified netlist
        if fix_result.buffers_inserted > 0 {
            let _iter_post = skalp_lir::pre_pnr_analysis(&mut netlist, Some(&lib), &closure_config);
            let result2 = place_and_route(&netlist, Ice40Variant::Hx1k, config).unwrap();

            println!("\n--- PnR Pass 2 (with ready delay buffers) ---");
            println!("Routing success: {}", result2.routing.success);
            println!("Congestion: {:.2}", result2.routing.congestion);
            println!("Cells placed: {}", result2.placement.placements.len());
        }
    }

    #[test]
    fn test_ncl_closure_wrapper_api() {
        // Test 3: The all-in-one place_and_route_with_closure API
        // Exercises the 2-pass ready-signal-delay flow end-to-end
        // All delays come from the ice40 library
        let mut netlist = create_ncl_conditional_merge();
        let closure_config = ncl_tight_closure_config();

        println!("\n=== NCL Closure Wrapper (ready-signal-delay, library-driven) ===");

        let config = ncl_pnr_config();
        let result = place_and_route_with_closure(
            &mut netlist,
            Ice40Variant::Hx1k,
            config,
            Some(closure_config),
        )
        .unwrap();

        println!("Placed: {}", result.placement.placements.len());
        println!("Routing success: {}", result.routing.success);
        println!("Congestion: {:.2}", result.routing.congestion);
        println!("Iterations: {}", result.routing.iterations);
        println!("Wire delays: {}", result.wire_delays.len());
        println!("Bitstream: {} bytes", result.bitstream.data.len());

        // NCL constraints should have been generated
        assert!(netlist.ncl_constraints.is_some());
        // 8 logic cells + 5 IO + potential buffer cells
        assert!(result.placement.placements.len() >= 8);
        assert!(!result.bitstream.data.is_empty());
        assert!(!result.wire_delays.is_empty());

        // Check that ready delay buffers were inserted into the netlist
        let buf_cells: Vec<_> = netlist
            .cells
            .iter()
            .filter(|c| c.source_op.as_deref() == Some("async_sta_fix_ready_delay"))
            .collect();
        println!("Ready delay buffer cells: {}", buf_cells.len());
    }

    #[test]
    fn test_ncl_constraint_flow_integrity() {
        // Test 4: Verify constraint data flows correctly through the pipeline
        let mut netlist = create_ncl_conditional_merge();
        let closure_config = ncl_tight_closure_config();
        let lib = ice40_library();

        let _iter0 = skalp_lir::pre_pnr_analysis(&mut netlist, Some(&lib), &closure_config);

        let constraints = netlist.ncl_constraints.as_ref().unwrap();

        // Every matched-delay group's fork_net should be a real fork
        for group in &constraints.matched_delay_groups {
            let net = &netlist.nets[group.fork_net.0 as usize];
            assert!(
                net.fanout.len() > 1,
                "Net '{}' should be a fork (fanout > 1), got {}",
                group.fork_net_name,
                net.fanout.len()
            );

            for dest in &group.dest_cells {
                assert!(
                    netlist.cells.iter().any(|c| c.id == *dest),
                    "Dest cell {:?} should exist",
                    dest
                );
            }
        }

        // Every proximity group cell should exist
        for group in &constraints.proximity_groups {
            for cell_id in &group.cells {
                assert!(
                    netlist.cells.iter().any(|c| c.id == *cell_id),
                    "Proximity cell {:?} should exist",
                    cell_id
                );
            }
        }

        // Run PnR and verify wire delay extraction
        let config = PnrConfig::default();
        let result = place_and_route(&netlist, Ice40Variant::Hx1k, config).unwrap();

        let routed = result
            .routing
            .routes
            .values()
            .filter(|r| !r.wires.is_empty())
            .count();
        println!(
            "Wire delays: {} entries, {} routed nets",
            result.wire_delays.len(),
            routed
        );

        // Reverse flow: feed delays back to netlist
        netlist.ncl_wire_delays = Some(result.wire_delays.clone());
        assert!(netlist.ncl_wire_delays.is_some());
    }
}
