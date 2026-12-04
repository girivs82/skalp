//! FPGA Placement Engine
//!
//! Implements placement algorithms for FPGA designs:
//! - Analytical placement using quadratic wirelength minimization
//! - Legalization to valid BEL sites
//! - Simulated annealing refinement
//! - I/O pin constraints

mod analytical;
mod annealing;
mod clock_regions;
mod congestion;
mod constraints;
pub mod control_sets;
mod detail;
mod incremental;
mod legalization;
mod replicate;
mod retime;
mod site_map;
mod sites;
mod spreading;
pub(crate) mod timing_estimate;

pub use analytical::AnalyticalPlacer;
pub use annealing::SimulatedAnnealing;
pub use constraints::{
    BelConstraint, FrequencyConstraint, IoConstraints, PinConstraint, PlacementRegion,
    PullResistor, PullType, RegionConstraint,
};
pub use incremental::PlacedAround;
pub use legalization::Legalizer;
pub use replicate::{ReplicatedDriver, Replication, ReplicationConfig, REPLICA_OF_PARAM};
pub use retime::{placed_retime_target, PlacedRetimeDelays, PlacedRetiming};

use crate::collections::{HashMap, HashMapExt};
use crate::device::{BelType, Device, TileType};
use crate::error::{PlaceRouteError, Result};
use crate::packing::CarryChain;
use serde::{Deserialize, Serialize};
use skalp_lir::gate_netlist::{CellId, GateNet, GateNetlist};
use skalp_lir::tech_library::CellFunction;

/// Routing overflow ([`congestion::CongestionMap::total`]) past which a
/// placement is annealed again with congestion weighing more. Calibrated
/// on Nexus (LFCPNX-100): a 60,000-cell design that annealing left at
/// 2,081 (busiest bins 1.19 of their capacity, a block of them where one
/// part of the design had nets of 150 to 720 loads) stayed at 150 to 400
/// shared wires however long it routed; at 144 (busiest 1.06) it routes in
/// 15 passes. A 48,800-cell design at 123 (busiest 1.05) routes in 20.
const CONGESTED_OVERFLOW: f64 = 500.0;

/// Factor by which congestion's weight against wirelength grows each time
/// a placement over [`CONGESTED_OVERFLOW`] is annealed again, and the most
/// times it is. (Four times the weight took that design's overflow from
/// 2,081 to 144 for 0.5% more wire.)
const CONGESTION_WEIGHT_STEP: f64 = 4.0;
const CONGESTION_PASSES: usize = 2;

/// Whether a net is wired through the routing fabric, so placement should
/// count its wire. A net driven by a constant cell is not: the constant cell
/// is never placed, and the inputs it feeds are tied in the device's
/// configuration instead (on Nexus a 1,216-input tie-low net per CPU core
/// would otherwise pull every carry chain of the core together).
pub(crate) fn is_routed_net(net: &GateNet, netlist: &GateNetlist) -> bool {
    !net.driver
        .and_then(|d| netlist.get_cell(d))
        .is_some_and(|c| is_constant_cell(&c.cell_type))
}

/// Check if a cell is a constant driver (TIE_HIGH/TIE_LOW/GND/VCC).
/// These don't need physical placement on FPGA — the fabric has hardwired VCC/GND.
pub fn is_constant_cell(cell_type: &str) -> bool {
    cell_type.starts_with("TIE_")
        || cell_type.starts_with("TIE0")
        || cell_type.starts_with("TIE1")
        || cell_type.starts_with("TIEH")
        || cell_type.starts_with("TIEL")
        || cell_type == "SB_GND"
        || cell_type == "SB_VCC"
        || cell_type == "GND"
        || cell_type == "VCC"
}

/// Whether a cell type is a large RAM block (Lattice Nexus LRAM, whose
/// primitives are named for their 512 Kbit size).
pub(crate) fn is_large_ram_type(cell_type: &str) -> bool {
    matches!(cell_type, "PDPSC512K" | "SP512K" | "DPSC512K" | "LRAM_CORE")
}

/// The BEL type a cell needs.
///
/// Vendor primitive names are matched first (iCE40 `SB_*`, generic `LUT4`,
/// `DFFE`, ...). Names that say nothing (Nexus `OXIDE_FF`, `OXIDE_COMB_MUX2`,
/// `CCU2`, `DP16K`) fall back to the cell's library function, so a flip-flop
/// is never placed on a LUT BEL just because its name lacks "DFF".
pub(crate) fn cell_bel_type(cell: &skalp_lir::gate_netlist::Cell) -> BelType {
    let t = cell.cell_type.as_str();
    if is_large_ram_type(t) {
        BelType::LargeRam
    } else if cell.function == Some(CellFunction::DistRam16x4) {
        BelType::DistRam
    } else if cell.function == Some(CellFunction::Lut5) {
        BelType::WideLut
    } else if t.contains("LUT") {
        BelType::Lut4
    } else if t.contains("DFFE") || t.starts_with("SB_SDFFE") {
        BelType::DffE
    } else if t.contains("DFFSR") {
        BelType::DffSr
    } else if t.contains("DFF") {
        BelType::Dff
    } else if t.contains("CARRY") {
        BelType::Carry
    } else if t.contains("IO") {
        BelType::IoCell
    } else if t.contains("RAM") {
        BelType::RamSlice
    } else if t.contains("GB") {
        BelType::GlobalBuf
    } else if t.contains("PLL") {
        BelType::Pll
    } else if t.contains("MAC") || t.contains("MULT") {
        BelType::DspSlice
    } else {
        match cell.function {
            Some(CellFunction::Dff) => BelType::Dff,
            Some(CellFunction::DffE) => BelType::DffE,
            Some(CellFunction::DffR) => BelType::DffSr,
            Some(CellFunction::DffRE) => BelType::DffSrE,
            Some(CellFunction::Carry) | Some(CellFunction::Ccu2) => BelType::Carry,
            Some(CellFunction::Ram) => BelType::RamSlice,
            Some(CellFunction::Dsp) => BelType::DspSlice,
            Some(CellFunction::Pll) => BelType::Pll,
            Some(CellFunction::ClkBuf) => BelType::GlobalBuf,
            Some(
                CellFunction::InputPad
                | CellFunction::OutputPad
                | CellFunction::BidirPad
                | CellFunction::ClockPad,
            ) => BelType::IoCell,
            // Everything else is combinational logic in a LUT
            _ => BelType::Lut4,
        }
    }
}

/// Placement algorithm selection
#[derive(Debug, Clone, PartialEq, Eq, Default)]
pub enum PlacementAlgorithm {
    /// Random placement (baseline)
    Random,
    /// Analytical placement using quadratic wirelength
    Analytical,
    /// Force-directed placement
    ForceDirected,
    /// Simulated annealing (highest quality)
    SimulatedAnnealing,
    /// Analytical with simulated annealing refinement
    #[default]
    AnalyticalWithRefinement,
    /// Timing-driven simulated annealing
    TimingDriven,
    /// Analytical with timing-driven refinement
    AnalyticalTimingDriven,
}

/// Placer configuration
#[derive(Debug, Clone)]
pub struct PlacerConfig {
    /// Placement algorithm
    pub algorithm: PlacementAlgorithm,
    /// Maximum iterations for iterative algorithms
    pub max_iterations: usize,
    /// Initial temperature for simulated annealing
    pub initial_temperature: f64,
    /// Cooling rate for simulated annealing
    pub cooling_rate: f64,
    /// Weight for timing cost
    pub timing_weight: f64,
    /// Weight for wirelength cost
    pub wirelength_weight: f64,
    /// Weight for congestion cost
    pub congestion_weight: f64,
    /// Random seed for reproducibility
    pub seed: u64,
    /// I/O pin constraints
    pub io_constraints: IoConstraints,
    /// Enable parallel move evaluation in simulated annealing
    pub parallel: bool,
    /// Batch size for parallel move evaluation
    pub parallel_batch_size: usize,
    /// Simulated annealing: cool fast once few accepted moves still
    /// change the cost. Moves between places that cost the same are always
    /// accepted, and otherwise hold the cooling at `cooling_rate` for
    /// hundreds of steps more. On a large design annealing then ends in
    /// half the steps, at a placement cost a few percent higher: worth it
    /// only where that cost still routes as easily.
    pub quick_annealing: bool,
    /// Share (0..=1) of each tile's BELs of a type placement may fill.
    /// `None`: [`DEFAULT_TILE_FILL`], or more if the design needs it to fit
    /// ([`Placer::fill_limit`]).
    pub max_tile_fill: Option<f64>,
    /// Retime the `#[pipeline]` and `#[retime]` regions again once cells are
    /// placed, with each connection's placed delay ([`Placer::retime_placed`])
    pub retime_after_placement: bool,
    /// Clock frequency (MHz) retiming after placement aims at, when it is
    /// faster than what the regions' clock is timed at (the frequency
    /// `#[pipeline]` latencies were chosen for, say)
    pub retime_target_mhz: Option<f64>,
    /// Copy registers whose many loads make them start failing paths, once
    /// cells are placed ([`Placer::replicate_high_fanout`])
    pub replication: ReplicationConfig,
}

/// How full placement fills a tile's BELs of each type when the design
/// leaves room. Packing every tile full left the busiest part of a design
/// needing more signals in and out of each tile than the local routing
/// carries (a 15K-cell processor core on the LFCPNX-100 never finished routing).
pub const DEFAULT_TILE_FILL: f64 = 0.75;

/// Room above the fill a design needs at the least, so the nearest-site
/// search still finds BELs near where the cells want to be
const FILL_HEADROOM: f64 = 1.15;

impl Default for PlacerConfig {
    fn default() -> Self {
        Self {
            algorithm: PlacementAlgorithm::AnalyticalTimingDriven,
            max_iterations: 5000,
            initial_temperature: 100.0,
            cooling_rate: 0.95,
            timing_weight: 0.5,
            wirelength_weight: 0.4,
            congestion_weight: 0.1,
            seed: 42,
            io_constraints: IoConstraints::new(),
            parallel: false, // Default to serial for determinism
            parallel_batch_size: 64,
            quick_annealing: false,
            max_tile_fill: None,
            retime_after_placement: true,
            retime_target_mhz: None,
            replication: ReplicationConfig::default(),
        }
    }
}

/// Location of a placed cell
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Serialize, Deserialize)]
pub struct PlacementLoc {
    /// Tile X coordinate
    pub tile_x: u32,
    /// Tile Y coordinate
    pub tile_y: u32,
    /// BEL index within the tile
    pub bel_index: usize,
    /// BEL type
    pub bel_type: BelType,
}

impl PlacementLoc {
    /// Create a new placement location
    pub fn new(tile_x: u32, tile_y: u32, bel_index: usize, bel_type: BelType) -> Self {
        Self {
            tile_x,
            tile_y,
            bel_index,
            bel_type,
        }
    }

    /// Get coordinates as (x, y)
    pub fn coords(&self) -> (u32, u32) {
        (self.tile_x, self.tile_y)
    }
}

/// Placement result
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct PlacementResult {
    /// Cell placements: CellId -> PlacementLoc
    pub placements: HashMap<CellId, PlacementLoc>,
    /// Estimated wirelength
    pub wirelength: u64,
    /// Timing score (lower is better)
    pub timing_score: f64,
    /// Device utilization (0.0 - 1.0)
    pub utilization: f64,
    /// Placement cost (combined metric)
    pub cost: f64,
}

impl PlacementResult {
    /// Create an empty placement result
    pub fn new() -> Self {
        Self {
            placements: HashMap::new(),
            wirelength: 0,
            timing_score: 0.0,
            utilization: 0.0,
            cost: 0.0,
        }
    }

    /// Get placement for a cell
    pub fn get(&self, cell_id: CellId) -> Option<&PlacementLoc> {
        self.placements.get(&cell_id)
    }

    /// Check if a cell is placed
    pub fn is_placed(&self, cell_id: CellId) -> bool {
        self.placements.contains_key(&cell_id)
    }

    /// Get all placed cells
    pub fn cells(&self) -> impl Iterator<Item = (&CellId, &PlacementLoc)> {
        self.placements.iter()
    }

    /// Get number of placed cells
    pub fn cell_count(&self) -> usize {
        self.placements.len()
    }
}

impl Default for PlacementResult {
    fn default() -> Self {
        Self::new()
    }
}

/// Main placer struct
pub struct Placer<D: Device> {
    /// Configuration
    config: PlacerConfig,
    /// Target device
    device: D,
    /// Connection delays measured on the device's routing graph, the first
    /// time timing-driven placement needs them
    route_delays: std::sync::OnceLock<Option<std::sync::Arc<crate::timing::RouteDelayTable>>>,
}

impl<D: Device + Clone> Placer<D> {
    /// Create a new placer
    pub fn new(config: PlacerConfig, device: D) -> Self {
        Self {
            config,
            device,
            route_delays: std::sync::OnceLock::new(),
        }
    }

    /// Delays for timing-driven placement on this device: the family's cell
    /// delays, and connection delays measured on the device's own routing
    /// graph where it has PIP delays (see [`crate::timing::RouteDelayTable`]).
    fn delay_model(&self) -> crate::timing::DelayModel {
        let table = self.route_delays.get_or_init(|| {
            let start = std::time::Instant::now();
            let table = crate::timing::RouteDelayTable::measure(&self.device);
            if let Some(t) = &table {
                log::info!(
                    "placer: measured connection delays in {:.1} s (1 tile {:.3} ns, 6 tiles {:.3} ns, 12 tiles {:.3} ns)",
                    start.elapsed().as_secs_f64(),
                    t.delay(1, 0),
                    t.delay(6, 0),
                    t.delay(12, 0)
                );
            }
            table.map(std::sync::Arc::new)
        });
        crate::timing::DelayModel::for_family(self.device.family()).with_route_delays(table.clone())
    }

    /// Place a design with carry chain constraints
    pub fn place_with_carry_chains(
        &mut self,
        netlist: &GateNetlist,
        carry_chains: &[CarryChain],
    ) -> Result<PlacementResult> {
        // Check device capacity
        self.check_capacity(netlist)?;
        self.check_clock_edges(netlist)?;
        // The source's floorplan, in this device's tiles
        let (width, height) = self.device.grid_size();
        self.config
            .io_constraints
            .add_floorplan(&netlist.floorplan, width, height);
        let fill_limit = self.fill_limit(netlist);
        log::info!(
            "placer: filling tiles to at most {:.0}%",
            fill_limit * 100.0
        );

        // Extract inline constraints
        let inline_constraints = Self::extract_inline_constraints(netlist);
        if !inline_constraints.is_empty() {
            for constraint in inline_constraints.all() {
                if !self
                    .config
                    .io_constraints
                    .has_constraint(&constraint.signal_name)
                {
                    self.config.io_constraints.add(constraint.clone());
                }
            }
        }

        // Validate and resolve I/O constraints
        let resolved_constraints = if !self.config.io_constraints.is_empty() {
            self.config.io_constraints.validate(&self.device)?;
            self.config.io_constraints.resolve(&self.device)?
        } else {
            HashMap::new()
        };

        let regions = self.cell_regions(netlist)?;

        // Run placement with carry chain awareness
        let mut result = match self.config.algorithm {
            PlacementAlgorithm::AnalyticalWithRefinement
            | PlacementAlgorithm::AnalyticalTimingDriven => {
                // Analytical with carry chain column constraints
                let mut analytical =
                    AnalyticalPlacer::new(&self.device).with_fill_limit(fill_limit);
                if matches!(
                    self.config.algorithm,
                    PlacementAlgorithm::AnalyticalTimingDriven
                ) {
                    analytical = analytical.with_timing(self.delay_model());
                }
                let t_stage = std::time::Instant::now();
                let initial = if carry_chains.is_empty() {
                    analytical.place(netlist)?
                } else {
                    analytical.place_with_carry_chains(netlist, carry_chains)?
                };
                log::info!(
                    "placer: analytical placement took {:.1} s",
                    t_stage.elapsed().as_secs_f64()
                );
                Self::log_placement_stats(&initial, netlist);
                Self::log_hard_blocks("analytical", &initial, netlist);

                // Legalize with carry chain consecutive-row constraints
                let legalizer = Legalizer::new(&self.device)
                    .with_fill_limit(fill_limit)
                    .with_regions(regions.clone());
                let t_stage = std::time::Instant::now();
                let legalized =
                    legalizer.legalize_with_carry_chains(initial, netlist, carry_chains)?;
                log::info!(
                    "placer: legalization took {:.1} s",
                    t_stage.elapsed().as_secs_f64()
                );
                Self::log_placement_stats(&legalized, netlist);
                self.log_congestion("legalized", &legalized, netlist);
                Self::log_hard_blocks("legalized", &legalized, netlist);

                // SA refinement with carry chain awareness
                let timing_weight = if matches!(
                    self.config.algorithm,
                    PlacementAlgorithm::AnalyticalTimingDriven
                ) {
                    self.config.timing_weight
                } else {
                    0.0
                };

                let annealer = |congestion_weight: f64| {
                    if timing_weight > 0.0 {
                        SimulatedAnnealing::new_timing_driven(
                            &self.device,
                            self.config.initial_temperature * 0.5,
                            self.config.cooling_rate,
                            self.config.max_iterations / 2,
                            timing_weight,
                        )
                    } else {
                        SimulatedAnnealing::new(
                            &self.device,
                            self.config.initial_temperature * 0.5,
                            self.config.cooling_rate,
                            self.config.max_iterations / 2,
                        )
                    }
                    .with_parallel(self.config.parallel)
                    .with_refinement(true)
                    .with_batch_size(self.config.parallel_batch_size)
                    .with_quick_cooling(self.config.quick_annealing)
                    .with_congestion_weight(congestion_weight)
                    .with_seed(self.config.seed)
                    .with_fill_limit(fill_limit)
                    .with_delay_model(self.delay_model())
                    .with_carry_chains(carry_chains.to_vec())
                    .with_fixed_cells(regions.keys().copied().collect())
                };

                let t_stage = std::time::Instant::now();
                let mut congestion_weight = annealing::CONGESTION_WEIGHT;
                let mut annealed = annealer(congestion_weight).optimize(legalized, netlist)?;
                // A placement left asking more routing of parts of the
                // device than they have is annealed again, with congestion
                // weighing more against wirelength each time
                for _ in 0..CONGESTION_PASSES {
                    let Some(overflow) = self.congestion_overflow(&annealed, netlist) else {
                        break;
                    };
                    if overflow <= CONGESTED_OVERFLOW {
                        break;
                    }
                    congestion_weight *= CONGESTION_WEIGHT_STEP;
                    log::info!(
                        "placer: annealing left a routing overflow of {overflow:.0} (over \
                         {CONGESTED_OVERFLOW:.0} the router struggles); annealing again with \
                         congestion weighed {congestion_weight:.0}"
                    );
                    annealed = annealer(congestion_weight).optimize(annealed, netlist)?;
                }
                log::info!(
                    "placer: annealing took {:.1} s",
                    t_stage.elapsed().as_secs_f64()
                );
                self.log_congestion("annealed", &annealed, netlist);
                Self::log_hard_blocks("annealed", &annealed, netlist);
                annealed
            }
            _ => {
                // For other algorithms, fall back to regular placement
                return self.place(netlist);
            }
        };

        // Apply I/O constraints
        if !resolved_constraints.is_empty() {
            self.apply_io_constraints(&mut result, netlist, &resolved_constraints)?;
        }
        Self::check_control_sets(&self.device, &result, netlist)?;
        Self::check_regions(&result, netlist, &regions)?;

        // Calculate final metrics
        result.wirelength = self.calculate_wirelength(&result, netlist);
        result.utilization = self.calculate_utilization(&result);
        result.cost = self.calculate_cost(&result, netlist);

        Ok(result)
    }

    /// The region each region-constrained cell must be placed in, checked
    /// against the device's grid
    fn cell_regions(
        &self,
        netlist: &GateNetlist,
    ) -> Result<HashMap<CellId, constraints::PlacementRegion>> {
        if !self.config.io_constraints.has_region_constraints() {
            return Ok(HashMap::new());
        }
        let regions = self.config.io_constraints.cell_regions(netlist)?;
        let (width, height) = self.device.grid_size();
        if let Some(region) = regions
            .values()
            .find(|r| r.x_max >= width || r.y_max >= height)
        {
            return Err(PlaceRouteError::InvalidConstraint(format!(
                "region '{}' (tiles {}..={}, {}..={}) is not inside the device's {}x{} tiles",
                region.name, region.x_min, region.x_max, region.y_min, region.y_max, width, height
            )));
        }
        log::info!("placer: {} cells constrained to regions", regions.len());
        Ok(regions)
    }

    /// Refuse a placement that leaves a region-constrained cell outside its
    /// region
    fn check_regions(
        result: &PlacementResult,
        netlist: &GateNetlist,
        regions: &HashMap<CellId, constraints::PlacementRegion>,
    ) -> Result<()> {
        for (cell, region) in regions {
            if let Some(loc) = result.placements.get(cell) {
                if !region.contains(loc.tile_x, loc.tile_y) {
                    let name = netlist.get_cell(*cell).map_or("?", |c| c.path.as_str());
                    return Err(PlaceRouteError::PlacementFailed(format!(
                        "{name} is at tile ({}, {}), outside its region '{}'",
                        loc.tile_x, loc.tile_y, region.name
                    )));
                }
            }
        }
        Ok(())
    }

    /// Refuse a placement that puts flip-flops with different clock, reset
    /// or enable in one control group. Every algorithm keeps them apart; a
    /// placement that does not would build hardware that misbehaves (a
    /// flip-flop reset by its neighbour's reset, or held in reset).
    fn check_control_sets(
        device: &D,
        result: &PlacementResult,
        netlist: &GateNetlist,
    ) -> Result<()> {
        let sets = control_sets::control_sets(netlist);
        match control_sets::control_set_conflicts(device, result, &sets)
            .into_iter()
            .next()
        {
            None => Ok(()),
            Some((x, y, group, cells)) => {
                let names: Vec<&str> = cells
                    .iter()
                    .filter_map(|&c| netlist.get_cell(c).map(|c| c.path.as_str()))
                    .collect();
                Err(PlaceRouteError::PlacementFailed(format!(
                    "flip-flops with different clock, reset or enable share control group \
                     {group} of tile ({x}, {y}): {}",
                    names.join(", ")
                )))
            }
        }
    }

    /// Place a design
    pub fn place(&mut self, netlist: &GateNetlist) -> Result<PlacementResult> {
        // Check device capacity
        self.check_capacity(netlist)?;
        self.check_clock_edges(netlist)?;
        // The source's floorplan, in this device's tiles
        let (width, height) = self.device.grid_size();
        self.config
            .io_constraints
            .add_floorplan(&netlist.floorplan, width, height);
        let fill_limit = self.fill_limit(netlist);
        log::info!(
            "placer: filling tiles to at most {:.0}%",
            fill_limit * 100.0
        );

        // Extract inline constraints from cell parameters (LOC, IO_STANDARD, etc.)
        let inline_constraints = Self::extract_inline_constraints(netlist);
        if !inline_constraints.is_empty() {
            for constraint in inline_constraints.all() {
                if !self
                    .config
                    .io_constraints
                    .has_constraint(&constraint.signal_name)
                {
                    self.config.io_constraints.add(constraint.clone());
                }
            }
        }

        // Validate and resolve I/O constraints
        let resolved_constraints = if !self.config.io_constraints.is_empty() {
            self.config.io_constraints.validate(&self.device)?;
            self.config.io_constraints.resolve(&self.device)?
        } else {
            HashMap::new()
        };

        let regions = self.cell_regions(netlist)?;
        if !regions.is_empty()
            && !matches!(
                self.config.algorithm,
                PlacementAlgorithm::AnalyticalWithRefinement
                    | PlacementAlgorithm::AnalyticalTimingDriven
            )
        {
            return Err(PlaceRouteError::InvalidConstraint(format!(
                "region constraints need a placement that legalizes (analytical with \
                 refinement, or analytical timing-driven), not {:?}",
                self.config.algorithm
            )));
        }

        // Run placement algorithm
        let mut result = match self.config.algorithm {
            PlacementAlgorithm::Random => self.random_placement(netlist)?,
            PlacementAlgorithm::Analytical => {
                let analytical = AnalyticalPlacer::new(&self.device)
                    .with_fill_limit(fill_limit)
                    .with_resolved_constraints(resolved_constraints.clone());
                analytical.place(netlist)?
            }
            PlacementAlgorithm::ForceDirected => {
                // Use analytical as base for force-directed
                let analytical = AnalyticalPlacer::new(&self.device)
                    .with_fill_limit(fill_limit)
                    .with_resolved_constraints(resolved_constraints.clone());
                analytical.place(netlist)?
            }
            PlacementAlgorithm::SimulatedAnnealing => {
                // Start with random, then anneal
                let initial = self.random_placement(netlist)?;
                let annealer = SimulatedAnnealing::new(
                    &self.device,
                    self.config.initial_temperature,
                    self.config.cooling_rate,
                    self.config.max_iterations,
                )
                .with_parallel(self.config.parallel)
                .with_batch_size(self.config.parallel_batch_size)
                .with_quick_cooling(self.config.quick_annealing)
                .with_seed(self.config.seed)
                .with_fill_limit(fill_limit);
                annealer.optimize(initial, netlist)?
            }
            PlacementAlgorithm::AnalyticalWithRefinement => {
                // Analytical + legalization + SA refinement
                let analytical = AnalyticalPlacer::new(&self.device)
                    .with_fill_limit(fill_limit)
                    .with_resolved_constraints(resolved_constraints.clone());
                let initial = analytical.place(netlist)?;

                // Legalize
                let legalizer = Legalizer::new(&self.device)
                    .with_fill_limit(fill_limit)
                    .with_regions(regions.clone());
                let legalized = legalizer.legalize(initial, netlist)?;

                // SA refinement
                let annealer = SimulatedAnnealing::new(
                    &self.device,
                    self.config.initial_temperature * 0.5, // Lower temp for refinement
                    self.config.cooling_rate,
                    self.config.max_iterations / 2,
                )
                .with_parallel(self.config.parallel)
                .with_refinement(true)
                .with_batch_size(self.config.parallel_batch_size)
                .with_quick_cooling(self.config.quick_annealing)
                .with_seed(self.config.seed)
                .with_fill_limit(fill_limit)
                .with_fixed_cells(regions.keys().copied().collect());
                annealer.optimize(legalized, netlist)?
            }
            PlacementAlgorithm::TimingDriven => {
                // Timing-driven simulated annealing from random start
                let initial = self.random_placement(netlist)?;
                let annealer = SimulatedAnnealing::new_timing_driven(
                    &self.device,
                    self.config.initial_temperature,
                    self.config.cooling_rate,
                    self.config.max_iterations,
                    self.config.timing_weight,
                )
                .with_parallel(self.config.parallel)
                .with_batch_size(self.config.parallel_batch_size)
                .with_quick_cooling(self.config.quick_annealing)
                .with_seed(self.config.seed)
                .with_fill_limit(fill_limit);
                annealer.optimize(initial, netlist)?
            }
            PlacementAlgorithm::AnalyticalTimingDriven => {
                // Analytical + legalization + timing-driven SA refinement
                let analytical = AnalyticalPlacer::new(&self.device)
                    .with_fill_limit(fill_limit)
                    .with_timing(self.delay_model())
                    .with_resolved_constraints(resolved_constraints.clone());
                let initial = analytical.place(netlist)?;

                // Legalize
                let legalizer = Legalizer::new(&self.device)
                    .with_fill_limit(fill_limit)
                    .with_regions(regions.clone());
                let legalized = legalizer.legalize(initial, netlist)?;

                // Timing-driven SA refinement
                let annealer = SimulatedAnnealing::new_timing_driven(
                    &self.device,
                    self.config.initial_temperature * 0.5,
                    self.config.cooling_rate,
                    self.config.max_iterations / 2,
                    self.config.timing_weight,
                )
                .with_parallel(self.config.parallel)
                .with_refinement(true)
                .with_batch_size(self.config.parallel_batch_size)
                .with_quick_cooling(self.config.quick_annealing)
                .with_seed(self.config.seed)
                .with_fill_limit(fill_limit)
                .with_delay_model(self.delay_model())
                .with_fixed_cells(regions.keys().copied().collect());
                annealer.optimize(legalized, netlist)?
            }
        };

        // Apply I/O constraints - override placements for constrained I/O cells
        if !resolved_constraints.is_empty() {
            self.apply_io_constraints(&mut result, netlist, &resolved_constraints)?;
        }

        Self::check_control_sets(&self.device, &result, netlist)?;
        Self::check_regions(&result, netlist, &regions)?;

        // Calculate final metrics
        result.wirelength = self.calculate_wirelength(&result, netlist);
        result.utilization = self.calculate_utilization(&result);
        result.cost = self.calculate_cost(&result, netlist);

        Ok(result)
    }

    /// Extract inline IO constraints from cell parameters
    ///
    /// Reads LOC, IO_STANDARD, and DRIVE_STRENGTH from IO cell parameters
    /// (set by tech mapper from inline annotations like `@ { pin: "A1" }`)
    pub(crate) fn extract_inline_constraints(netlist: &GateNetlist) -> IoConstraints {
        let mut constraints = IoConstraints::new();

        for cell in &netlist.cells {
            let is_io = matches!(
                &cell.function,
                Some(CellFunction::InputPad)
                    | Some(CellFunction::OutputPad)
                    | Some(CellFunction::BidirPad)
                    | Some(CellFunction::ClockPad)
            );

            if !is_io {
                continue;
            }

            if let Some(loc) = cell.parameters.get("LOC") {
                // Extract signal name from path, stripping buffer suffixes
                let signal_name = cell.path.split('.').next_back().unwrap_or(&cell.path);
                let signal_name = signal_name
                    .strip_suffix("_ibuf")
                    .or_else(|| signal_name.strip_suffix("_obuf"))
                    .unwrap_or(signal_name);

                let mut constraint = PinConstraint::new(signal_name, loc.as_str());

                if let Some(standard) = cell.parameters.get("IO_STANDARD") {
                    constraint = constraint.with_io_standard(standard.as_str());
                }
                if let Some(drive) = cell.parameters.get("DRIVE_STRENGTH") {
                    if let Ok(strength) = drive.parse::<u8>() {
                        constraint = constraint.with_drive_strength(strength);
                    }
                }

                constraints.add(constraint);
            }
        }

        constraints
    }

    /// The share of each tile's BELs of a type placement may fill: the
    /// configured [`PlacerConfig::max_tile_fill`], or [`DEFAULT_TILE_FILL`]
    /// raised to what the design needs to fit, with some headroom. A
    /// design's demand per BEL type counts its cells and the LUTs carry and
    /// distributed-RAM cells use up beside their own BEL.
    pub fn fill_limit(&self, netlist: &GateNetlist) -> f64 {
        if let Some(fill) = self.config.max_tile_fill {
            return fill.clamp(0.0, 1.0);
        }
        // BELs of each type on the device, and BELs a RAM cell blocks
        let (width, height) = self.device.grid_size();
        let mut available: HashMap<BelType, usize> = HashMap::new();
        let mut ram_footprint = 0usize;
        let mut wide_footprint = 0usize;
        for y in 0..height {
            for x in 0..width {
                let Some(tile) = self.device.tile_at(x, y) else {
                    continue;
                };
                let bels = tile.bels();
                let luts_under = |i: usize| {
                    self.device
                        .bel_footprint(x, y, i)
                        .iter()
                        .filter(|&&b| bels.get(b).is_some_and(|b| b.bel_type.is_lut()))
                        .count()
                };
                for (i, bel) in bels.iter().enumerate() {
                    *available.entry(bel.bel_type).or_default() += 1;
                    if bel.bel_type == BelType::DistRam && ram_footprint == 0 {
                        ram_footprint = luts_under(i);
                    }
                    if bel.bel_type == BelType::WideLut && wide_footprint == 0 {
                        wide_footprint = luts_under(i);
                    }
                }
            }
        }
        let luts_per_carry = self
            .device
            .carry_chain_layout()
            .and_then(|l| l.slots.first().map(|s| s.lut_bels.len()))
            .unwrap_or(0);
        let mut demand: HashMap<BelType, usize> = HashMap::new();
        for cell in netlist
            .cells
            .iter()
            .filter(|c| !is_constant_cell(&c.cell_type))
        {
            let required = cell_bel_type(cell);
            *demand.entry(required).or_default() += 1;
            let blocked_luts = match required {
                BelType::Carry => luts_per_carry,
                BelType::DistRam => ram_footprint,
                BelType::WideLut => wide_footprint,
                _ => 0,
            };
            *demand.entry(BelType::Lut4).or_default() += blocked_luts;
        }
        let needed = demand
            .iter()
            .filter(|&(_, &n)| n > 0)
            .map(|(&required, &n)| {
                let bels: usize = available
                    .iter()
                    .filter(|&(&t, _)| sites::bel_types_compatible(t, required))
                    .map(|(_, &c)| c)
                    .sum();
                if bels == 0 {
                    1.0
                } else {
                    n as f64 / bels as f64
                }
            })
            .fold(0.0f64, f64::max);
        (needed * FILL_HEADROOM).clamp(DEFAULT_TILE_FILL, 1.0)
    }

    /// Check if design fits on device
    /// Refuse falling-edge flip-flops where the device's backend cannot
    /// build them
    fn check_clock_edges(&self, netlist: &GateNetlist) -> Result<()> {
        if self.device.falling_edge_ffs() {
            return Ok(());
        }
        match netlist
            .cells
            .iter()
            .find(|c| c.clock.is_some() && skalp_lir::gate_netlist::ff_clock_falling(c))
        {
            Some(cell) => Err(PlaceRouteError::PlacementFailed(format!(
                "flip-flop '{}' loads on the falling edge of its clock, which this \
                 device's backend does not support yet",
                cell.path
            ))),
            None => Ok(()),
        }
    }

    fn check_capacity(&self, netlist: &GateNetlist) -> Result<()> {
        let stats = self.device.stats();

        // Count required resources
        let mut required_luts = 0usize;
        let mut required_ffs = 0usize;
        let mut required_ios = 0usize;
        let mut required_brams = 0usize;
        let mut required_dsps = 0usize;

        for cell in &netlist.cells {
            if is_constant_cell(&cell.cell_type) {
                continue;
            }
            let cell_type = &cell.cell_type;
            if cell_type.contains("LUT") || cell_type.starts_with("SB_LUT") {
                required_luts += 1;
            } else if cell_type.contains("DFF") || cell_type.starts_with("SB_DFF") {
                required_ffs += 1;
            } else if cell_type.contains("IO") || cell_type.starts_with("SB_IO") {
                required_ios += 1;
            } else if cell_type.contains("RAM") || cell_type.starts_with("SB_RAM") {
                required_brams += 1;
            } else if cell_type.contains("MAC")
                || cell_type.starts_with("SB_MAC")
                || cell_type.contains("MULT")
            {
                required_dsps += 1;
            }
        }

        // Check capacity
        if required_luts > stats.total_luts {
            return Err(PlaceRouteError::CapacityExceeded {
                resource: "LUTs".to_string(),
                required: required_luts,
                available: stats.total_luts,
            });
        }
        if required_ffs > stats.total_ffs {
            return Err(PlaceRouteError::CapacityExceeded {
                resource: "FFs".to_string(),
                required: required_ffs,
                available: stats.total_ffs,
            });
        }
        if required_ios > stats.total_ios {
            return Err(PlaceRouteError::CapacityExceeded {
                resource: "I/Os".to_string(),
                required: required_ios,
                available: stats.total_ios,
            });
        }
        if required_brams > stats.total_brams {
            return Err(PlaceRouteError::CapacityExceeded {
                resource: "BRAMs".to_string(),
                required: required_brams,
                available: stats.total_brams,
            });
        }
        if required_dsps > stats.total_dsps {
            return Err(PlaceRouteError::CapacityExceeded {
                resource: "DSPs".to_string(),
                required: required_dsps,
                available: stats.total_dsps,
            });
        }

        Ok(())
    }

    /// Apply I/O constraints to placement result
    fn apply_io_constraints(
        &self,
        result: &mut PlacementResult,
        netlist: &GateNetlist,
        resolved_constraints: &HashMap<String, (u32, u32, usize)>,
    ) -> Result<()> {
        // Build a map from signal name to cell ID
        // For I/O cells, the path typically contains the port name
        let mut signal_to_cell: HashMap<&str, CellId> = HashMap::new();

        for cell in &netlist.cells {
            // Check if this is an I/O cell
            if cell.cell_type.contains("IO") || cell.cell_type.starts_with("SB_IO") {
                // Extract signal name from path (e.g., "top.clk" -> "clk")
                let signal_name = cell.path.split('.').next_back().unwrap_or(&cell.path);
                signal_to_cell.insert(signal_name, cell.id);

                // Also try the full path
                signal_to_cell.insert(&cell.path, cell.id);
            }
        }

        // Apply each constraint
        for (signal_name, &(tile_x, tile_y, bel_index)) in resolved_constraints {
            // Find the cell for this signal
            let cell_id = if let Some(&id) = signal_to_cell.get(signal_name.as_str()) {
                id
            } else {
                // Try matching by port name suffix
                let mut found = None;
                for (name, &id) in &signal_to_cell {
                    if name.ends_with(signal_name) || signal_name.ends_with(name) {
                        found = Some(id);
                        break;
                    }
                }
                match found {
                    Some(id) => id,
                    None => {
                        // Signal not found - this is a warning, not an error
                        // The signal might not exist in the design
                        continue;
                    }
                }
            };

            // Update the placement
            let bel_type = if let Some(existing) = result.placements.get(&cell_id) {
                existing.bel_type
            } else {
                BelType::IoCell
            };

            result.placements.insert(
                cell_id,
                PlacementLoc::new(tile_x, tile_y, bel_index, bel_type),
            );
        }

        Ok(())
    }

    /// Random placement (baseline)
    fn random_placement(&self, netlist: &GateNetlist) -> Result<PlacementResult> {
        use rand::{Rng, SeedableRng};
        let mut rng = rand::rngs::StdRng::seed_from_u64(self.config.seed);

        let mut result = PlacementResult::new();
        let (width, height) = self.device.grid_size();

        // Track used BELs
        let mut used_bels: HashMap<(u32, u32, usize), CellId> = HashMap::new();
        // Flip-flops share a control group only with the same control set
        let sets = control_sets::control_sets(netlist);

        for cell in &netlist.cells {
            // Skip constant cells (TIE_HIGH/TIE_LOW/GND/VCC) — on iCE40 these
            // use hardwired fabric resources, not physical LUTs
            if is_constant_cell(&cell.cell_type) {
                continue;
            }

            let cell_id = cell.id;
            // Determine required BEL type
            let bel_type = cell_bel_type(cell);
            let tile_type = self.bel_to_tile_type(bel_type);

            // Find a random valid location
            let mut attempts = 0;
            loop {
                let x = rng.gen_range(0..width);
                let y = rng.gen_range(0..height);

                if let Some(tile) = self.device.tile_at(x, y) {
                    // Check tile type match, or fallback: check if tile has a compatible BEL
                    // (needed for BELs like PLL that live in IO tiles on HX/LP devices)
                    let tile_ok = tile.tile_type() == tile_type
                        || tile
                            .bels()
                            .iter()
                            .any(|b| Self::bel_types_compatible(b.bel_type, bel_type));
                    if tile_ok {
                        // Find an unused BEL
                        for (bel_idx, bel) in tile.bels().iter().enumerate() {
                            if Self::bel_types_compatible(bel.bel_type, bel_type)
                                && !used_bels.contains_key(&(x, y, bel_idx))
                                && control_sets::fits_control_group(
                                    &self.device,
                                    &sets,
                                    cell_id,
                                    &PlacementLoc::new(x, y, bel_idx, bel_type),
                                    &[],
                                    |x, y, b| used_bels.get(&(x, y, b)).copied(),
                                )
                            {
                                used_bels.insert((x, y, bel_idx), cell_id);
                                result
                                    .placements
                                    .insert(cell_id, PlacementLoc::new(x, y, bel_idx, bel_type));
                                break;
                            }
                        }
                        if result.placements.contains_key(&cell_id) {
                            break;
                        }
                    }
                }

                attempts += 1;
                if attempts > 10000 {
                    return Err(PlaceRouteError::NoBelForCell {
                        cell_type: cell.cell_type.clone(),
                        path: cell.path.clone(),
                    });
                }
            }
        }

        Ok(result)
    }

    /// Convert BEL type to tile type
    fn bel_to_tile_type(&self, bel_type: BelType) -> TileType {
        match bel_type {
            BelType::Lut4
            | BelType::Lut6
            | BelType::Dff
            | BelType::DffE
            | BelType::DffSr
            | BelType::DffSrE
            | BelType::Carry
            | BelType::WideLut
            | BelType::DistRam => TileType::Logic,
            BelType::IoCell => TileType::IoTop, // Will be refined during placement
            BelType::RamSlice | BelType::LargeRam => TileType::RamTop,
            BelType::GlobalBuf => TileType::GlobalBuf,
            BelType::Pll => TileType::Pll,
            BelType::DspSlice => TileType::Dsp,
            BelType::VrefGen | BelType::Adc | BelType::DdrBlock | BelType::HardIp => {
                TileType::IpCon
            }
        }
    }

    /// Check if two BEL types are compatible for placement
    /// In iCE40, all DFF variants use the same hardware with different config bits
    fn bel_types_compatible(available: BelType, required: BelType) -> bool {
        if available == required {
            return true;
        }
        matches!(
            (available, required),
            // A basic Dff BEL can implement any DFF variant
            (BelType::Dff, BelType::DffE)
                | (BelType::Dff, BelType::DffSr)
                | (BelType::Dff, BelType::DffSrE)
                // Any FF type can implement a basic DFF
                | (BelType::DffE, BelType::Dff)
                | (BelType::DffSr, BelType::Dff)
                | (BelType::DffSrE, BelType::Dff)
                | (BelType::DffSrE, BelType::DffE)
                | (BelType::DffSrE, BelType::DffSr)
        )
    }

    /// Log how spread out the placed nets are: total half-perimeter
    /// wirelength, and the HPWL of the median, 99th-percentile and longest
    /// net. Long nets make the router search large regions, so this is the
    /// first thing to look at when routing is slow.
    pub fn log_placement_stats(result: &PlacementResult, netlist: &GateNetlist) {
        if !log::log_enabled!(log::Level::Info) {
            return;
        }
        let mut lengths: Vec<u32> = netlist
            .nets
            .iter()
            .filter_map(|net| {
                let mut cells = net.driver.iter().chain(net.fanout.iter().map(|(c, _)| c));
                let first = result.placements.get(cells.next()?)?;
                let (mut x0, mut x1, mut y0, mut y1) =
                    (first.tile_x, first.tile_x, first.tile_y, first.tile_y);
                let mut pins = 1;
                for loc in cells.filter_map(|c| result.placements.get(c)) {
                    x0 = x0.min(loc.tile_x);
                    x1 = x1.max(loc.tile_x);
                    y0 = y0.min(loc.tile_y);
                    y1 = y1.max(loc.tile_y);
                    pins += 1;
                }
                (pins > 1).then_some(x1 - x0 + y1 - y0)
            })
            .collect();
        if lengths.is_empty() {
            return;
        }
        lengths.sort_unstable();
        let at = |q: f64| lengths[((lengths.len() - 1) as f64 * q) as usize];
        log::info!(
            "placer: {} nets, HPWL total {}, median {}, p99 {}, max {}",
            lengths.len(),
            lengths.iter().map(|&l| l as u64).sum::<u64>(),
            at(0.5),
            at(0.99),
            lengths[lengths.len() - 1]
        );
        if log::log_enabled!(log::Level::Debug) {
            Self::log_routing_demand(result, netlist);
        }
    }

    /// Debug: routing demand against the device's routing supply
    /// ([`congestion::CongestionMap`]): the overflow cost and the busiest
    /// bins
    /// Debug: each multiplier and block RAM, against the median position of
    /// the cells it connects to
    fn log_hard_blocks(stage: &str, result: &PlacementResult, netlist: &GateNetlist) {
        if !log::log_enabled!(log::Level::Debug) {
            return;
        }
        let mut neighbours: HashMap<CellId, Vec<CellId>> = HashMap::new();
        for net in netlist.nets.iter().filter(|n| is_routed_net(n, netlist)) {
            let pins: Vec<CellId> = net
                .driver
                .iter()
                .copied()
                .chain(net.fanout.iter().map(|(c, _)| *c))
                .collect();
            if pins.len() > 64 {
                continue;
            }
            for &a in &pins {
                neighbours
                    .entry(a)
                    .or_default()
                    .extend(pins.iter().filter(|&&b| b != a));
            }
        }
        let mut lines = Vec::new();
        for cell in &netlist.cells {
            let t = &cell.cell_type;
            if !(t.contains("MULT")
                || t.contains("DP16K")
                || t.contains("PDP")
                || t.contains("EBR"))
            {
                continue;
            }
            let Some(loc) = result.placements.get(&cell.id) else {
                continue;
            };
            let (mut xs, mut ys): (Vec<u32>, Vec<u32>) = neighbours
                .get(&cell.id)
                .into_iter()
                .flatten()
                .filter_map(|c| result.placements.get(c))
                .map(|l| (l.tile_x, l.tile_y))
                .unzip();
            xs.sort_unstable();
            ys.sort_unstable();
            let med = |v: &[u32]| v.get(v.len() / 2).copied().unwrap_or(0);
            lines.push(format!(
                "{} {} at ({},{}) neighbours' median ({},{}) of {}",
                t,
                cell.path,
                loc.tile_x,
                loc.tile_y,
                med(&xs),
                med(&ys),
                xs.len()
            ));
        }
        log::debug!("placer: {stage}: hard blocks: {}", lines.join("; "));
    }

    /// The routing overflow of a placement ([`congestion::CongestionMap::total`]):
    /// none for a device that does not say which of its wires are general
    /// routing
    fn congestion_overflow(&self, result: &PlacementResult, netlist: &GateNetlist) -> Option<f64> {
        let mut map = congestion::CongestionMap::new(&self.device)?;
        map.build(netlist, result);
        Some(map.total())
    }

    fn log_congestion(&self, stage: &str, result: &PlacementResult, netlist: &GateNetlist) {
        if !log::log_enabled!(log::Level::Debug) {
            return;
        }
        let Some(mut map) = congestion::CongestionMap::new(&self.device) else {
            return;
        };
        map.build(netlist, result);
        let busiest: Vec<String> = map
            .busiest(12)
            .into_iter()
            .map(|(x, y, d, c)| format!("({x},{y}) {:.2}", d / c))
            .collect();
        log::debug!(
            "placer: {stage}: congestion overflow {:.0}, mean load {:.2}; busiest bins (x, y) \
             demand/capacity: {}",
            map.total(),
            map.mean_load(),
            busiest.join(" ")
        );
    }

    /// Debug: where the placement asks most of the routing, by 8x8-tile
    /// block: cells placed there, and the routing demand of the nets
    /// crossing it (RUDY: each net spreads its half-perimeter evenly over
    /// its bounding box)
    fn log_routing_demand(result: &PlacementResult, netlist: &GateNetlist) {
        const BLOCK: u32 = 8;
        let mut cells: HashMap<(u32, u32), usize> = HashMap::new();
        for loc in result.placements.values() {
            *cells
                .entry((loc.tile_x / BLOCK * BLOCK, loc.tile_y / BLOCK * BLOCK))
                .or_default() += 1;
        }
        let mut demand: HashMap<(u32, u32), f64> = HashMap::new();
        for net in netlist.nets.iter().filter(|n| is_routed_net(n, netlist)) {
            let mut locs = net
                .driver
                .iter()
                .chain(net.fanout.iter().map(|(c, _)| c))
                .filter_map(|c| result.placements.get(c));
            let Some(first) = locs.next() else { continue };
            let (mut x0, mut x1, mut y0, mut y1) =
                (first.tile_x, first.tile_x, first.tile_y, first.tile_y);
            let mut pins = 1;
            for loc in locs {
                x0 = x0.min(loc.tile_x);
                x1 = x1.max(loc.tile_x);
                y0 = y0.min(loc.tile_y);
                y1 = y1.max(loc.tile_y);
                pins += 1;
            }
            if pins < 2 {
                continue;
            }
            let (w, h) = ((x1 - x0 + 1) as f64, (y1 - y0 + 1) as f64);
            let per_tile = (w + h) / (w * h);
            for y in y0..=y1 {
                for x in x0..=x1 {
                    *demand
                        .entry((x / BLOCK * BLOCK, y / BLOCK * BLOCK))
                        .or_default() += per_tile;
                }
            }
        }
        let mut demand: Vec<((u32, u32), f64)> = demand.into_iter().collect();
        demand.sort_by(|a, b| b.1.total_cmp(&a.1).then_with(|| a.0.cmp(&b.0)));
        let top: Vec<((u32, u32), usize, usize)> = demand
            .iter()
            .take(20)
            .map(|&(block, d)| {
                (
                    block,
                    d.round() as usize,
                    cells.get(&block).copied().unwrap_or(0),
                )
            })
            .collect();
        log::debug!("placer: routing demand by 8x8 block ((x, y), demand, cells): {top:?}");
        let mut columns: Vec<(u32, usize)> = Vec::new();
        for (&(x, _), &n) in &cells {
            match columns.iter_mut().find(|c| c.0 == x) {
                Some(c) => c.1 += n,
                None => columns.push((x, n)),
            }
        }
        columns.sort_unstable();
        log::debug!("placer: cells by 8-column band (x, cells): {columns:?}");
    }

    /// Calculate total wirelength (HPWL)
    fn calculate_wirelength(&self, result: &PlacementResult, netlist: &GateNetlist) -> u64 {
        let mut total_wl = 0u64;

        for net in netlist.nets.iter().filter(|n| is_routed_net(n, netlist)) {
            // Get all connected cells
            let mut min_x = u32::MAX;
            let mut max_x = 0u32;
            let mut min_y = u32::MAX;
            let mut max_y = 0u32;

            // Driver
            if let Some(driver_id) = net.driver {
                if let Some(loc) = result.placements.get(&driver_id) {
                    min_x = min_x.min(loc.tile_x);
                    max_x = max_x.max(loc.tile_x);
                    min_y = min_y.min(loc.tile_y);
                    max_y = max_y.max(loc.tile_y);
                }
            }

            // Fanout
            for (cell_id, _pin) in &net.fanout {
                if let Some(loc) = result.placements.get(cell_id) {
                    min_x = min_x.min(loc.tile_x);
                    max_x = max_x.max(loc.tile_x);
                    min_y = min_y.min(loc.tile_y);
                    max_y = max_y.max(loc.tile_y);
                }
            }

            // HPWL (Half-Perimeter Wire Length)
            if min_x <= max_x && min_y <= max_y {
                total_wl += (max_x - min_x + max_y - min_y) as u64;
            }
        }

        total_wl
    }

    /// Calculate device utilization
    fn calculate_utilization(&self, result: &PlacementResult) -> f64 {
        let stats = self.device.stats();
        let total_resources = stats.total_luts + stats.total_ffs;
        if total_resources == 0 {
            return 0.0;
        }
        result.placements.len() as f64 / total_resources as f64
    }

    /// Estimate routing congestion using RUDY (Rectangular Uniform wire DensitY).
    ///
    /// For each net: demand = HPWL * 2 / bbox_area
    /// This distributes wire demand uniformly across the bounding box,
    /// weighted by the expected wire density (proportional to HPWL).
    /// Track capacity comes from the iCE40 device model (~48 tracks/tile).
    fn estimate_congestion(&self, result: &PlacementResult, netlist: &GateNetlist) -> f64 {
        let (grid_x, grid_y) = self.device.grid_size();

        // iCE40 HX1K: 8 LCs per tile, each with local + span4 routing
        // Approximately 48 routing tracks per tile (8 local + 20 span4H + 20 span4V)
        let tracks_per_tile: f64 = 48.0;

        // Track estimated wire demand per tile
        let mut wire_demand: HashMap<(u32, u32), f64> = HashMap::new();

        // For each net, compute RUDY demand
        for net in &netlist.nets {
            let mut min_x = u32::MAX;
            let mut max_x = 0u32;
            let mut min_y = u32::MAX;
            let mut max_y = 0u32;
            let mut pin_count = 0u32;

            if let Some(driver_id) = net.driver {
                if let Some(loc) = result.placements.get(&driver_id) {
                    min_x = min_x.min(loc.tile_x);
                    max_x = max_x.max(loc.tile_x);
                    min_y = min_y.min(loc.tile_y);
                    max_y = max_y.max(loc.tile_y);
                    pin_count += 1;
                }
            }

            for (cell_id, _pin) in &net.fanout {
                if let Some(loc) = result.placements.get(cell_id) {
                    min_x = min_x.min(loc.tile_x);
                    max_x = max_x.max(loc.tile_x);
                    min_y = min_y.min(loc.tile_y);
                    max_y = max_y.max(loc.tile_y);
                    pin_count += 1;
                }
            }

            if pin_count < 2 || min_x > max_x || min_y > max_y {
                continue;
            }

            let dx = (max_x - min_x + 1) as f64;
            let dy = (max_y - min_y + 1) as f64;
            let hpwl = (max_x - min_x + max_y - min_y) as f64;
            let bbox_area = dx * dy;

            // RUDY: demand = HPWL * 2 / bbox_area
            // The factor of 2 accounts for both horizontal and vertical wires
            let demand_per_tile = if bbox_area > 0.0 {
                hpwl * 2.0 / bbox_area
            } else {
                0.0
            };

            for x in min_x..=max_x {
                for y in min_y..=max_y {
                    *wire_demand.entry((x, y)).or_insert(0.0) += demand_per_tile;
                }
            }
        }

        // Calculate congestion metric
        let mut max_congestion: f64 = 0.0;
        let mut total_congestion: f64 = 0.0;
        let mut congested_tiles: u32 = 0;

        for x in 0..grid_x {
            for y in 0..grid_y {
                let demand = wire_demand.get(&(x, y)).copied().unwrap_or(0.0);
                let tile_congestion = demand / tracks_per_tile;
                if tile_congestion > max_congestion {
                    max_congestion = tile_congestion;
                }
                total_congestion += tile_congestion;
                if tile_congestion > 1.0 {
                    congested_tiles += 1;
                }
            }
        }

        let total_tiles = (grid_x * grid_y) as f64;
        let avg_congestion = total_congestion / total_tiles;
        let congested_ratio = congested_tiles as f64 / total_tiles;

        // Combined metric: penalize both hotspots and widespread congestion
        0.5 * max_congestion + 0.3 * avg_congestion + 0.2 * congested_ratio * 10.0
    }

    /// Calculate combined placement cost
    fn calculate_cost(&self, result: &PlacementResult, netlist: &GateNetlist) -> f64 {
        let wl = self.calculate_wirelength(result, netlist) as f64;
        let timing = result.timing_score;
        let congestion = self.estimate_congestion(result, netlist);

        self.config.wirelength_weight * wl
            + self.config.timing_weight * timing
            + self.config.congestion_weight * congestion
    }
}
