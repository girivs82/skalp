//! FPGA Routing Engine
//!
//! Implements routing algorithms for FPGA designs:
//! - A* shortest path routing
//! - PathFinder negotiated congestion routing
//! - Global clock/reset routing

mod astar;
mod carry_chain;
mod global_nets;
mod graph;
mod lookahead;
mod lut_permutation;
mod pathfinder;

pub use astar::{AStarRouter, SearchBounds};
pub use carry_chain::CarryChainRouter;
pub use global_nets::GlobalNetRouter;
pub use graph::RoutingGraph;
pub use lut_permutation::{
    all_lut4_permutations, permute_lut4_init, LutPermutation, LutPermutationOptimizer,
};
pub use pathfinder::{PathFinder, SharedGraph};

use crate::collections::{HashMap, HashMapExt, HashSet, HashSetExt};
use crate::device::{Device, PipId, WireId};
use crate::error::Result;
use crate::placer::PlacementResult;
use serde::{Deserialize, Serialize};
use skalp_lir::gate_netlist::{CellId, GateNetId, GateNetlist};

/// Routing algorithm selection
#[derive(Debug, Clone, PartialEq, Eq, Default)]
pub enum RoutingAlgorithm {
    /// PathFinder with A*, minimising congestion and wire use only
    PathFinderAStar,
    /// Simple maze routing (fast but lower quality)
    MazeRouting,
    /// PathFinder with A* that also charges each net's PIP delays in
    /// proportion to how critical the net is (the default)
    #[default]
    TimingDriven,
}

/// Router configuration
#[derive(Debug, Clone)]
pub struct RouterConfig {
    /// Routing algorithm
    pub algorithm: RoutingAlgorithm,
    /// Maximum routing iterations
    pub max_iterations: usize,
    /// Allow rip-up and reroute
    pub allow_ripup: bool,
    /// Maximum allowed congestion
    pub max_congestion: f64,
    /// History cost factor for PathFinder
    pub history_cost_factor: f64,
    /// Present congestion factor
    pub present_congestion_factor: f64,
    /// Timing weight for timing-driven routing
    pub timing_weight: f64,
    /// Strict congestion check: require congestion <= 1.0 for success
    /// When false, accepts congestion <= 4.0 (for development/debugging)
    pub strict_congestion: bool,
}

impl Default for RouterConfig {
    fn default() -> Self {
        Self {
            algorithm: RoutingAlgorithm::TimingDriven,
            max_iterations: 100,
            allow_ripup: true,
            max_congestion: 1.5,
            history_cost_factor: 1.0,
            present_congestion_factor: 1.5,
            // On a RISC-V board design on LIFCL-40, 4 seeds: 0.5 gave
            // 74.0 MHz and 1.0 gave 74.6 MHz, against 67.8 untimed
            timing_weight: 1.0,
            strict_congestion: true,
        }
    }
}

impl RouterConfig {
    /// Create a configuration with convergence-based termination.
    ///
    /// Sets a generous cap of 200 iterations; actual termination is handled by
    /// convergence detection in PathFinder (stops when congestion ≤ 1.0 or
    /// < 5% improvement for 5 consecutive iterations).
    pub fn for_design_size(_net_count: usize) -> Self {
        Self {
            max_iterations: 200,
            ..Default::default()
        }
    }

    /// Create a relaxed configuration for development/debugging
    /// Accepts higher congestion levels as "success"
    pub fn relaxed() -> Self {
        Self {
            strict_congestion: false,
            ..Default::default()
        }
    }
}

/// Per-sink branch information for skew analysis on matched-delay (NCL fork) nets.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct BranchInfo {
    /// The sink wire this branch routes to
    pub sink: WireId,
    /// The destination cell ID
    pub dest_cell: Option<CellId>,
    /// Wires used by this branch (may overlap with shared trunk wires)
    pub wires: Vec<WireId>,
    /// PIPs used by this branch
    pub pips: Vec<PipId>,
    /// Delay of this branch in picoseconds (sum of PIP delays)
    pub delay_ps: u32,
}

/// A routed net
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct Route {
    /// Net ID
    pub net_id: GateNetId,
    /// Source wire
    pub source: WireId,
    /// Sink wires
    pub sinks: Vec<WireId>,
    /// Wires used in the route
    pub wires: Vec<WireId>,
    /// PIPs (switches) enabled
    pub pips: Vec<PipId>,
    /// Total delay (ps)
    pub delay: u32,
    /// Per-sink branch info (populated for NCL matched-delay nets).
    /// Empty for regular nets (zero overhead).
    #[serde(default)]
    pub branches: Vec<BranchInfo>,
    /// Sinks the router found no path (or no pin wire) to
    #[serde(default)]
    pub unrouted_sinks: usize,
}

impl Route {
    /// Create a new empty route
    pub fn new(net_id: GateNetId) -> Self {
        Self {
            net_id,
            source: WireId(0),
            sinks: Vec::new(),
            wires: Vec::new(),
            pips: Vec::new(),
            delay: 0,
            branches: Vec::new(),
            unrouted_sinks: 0,
        }
    }

    /// Get the wirelength of this route
    pub fn wirelength(&self) -> usize {
        self.wires.len()
    }

    /// Compute skew between branches in picoseconds.
    /// Returns 0 if fewer than 2 branches.
    pub fn branch_skew_ps(&self) -> u32 {
        if self.branches.len() < 2 {
            return 0;
        }
        let max = self.branches.iter().map(|b| b.delay_ps).max().unwrap_or(0);
        let min = self.branches.iter().map(|b| b.delay_ps).min().unwrap_or(0);
        max - min
    }
}

/// Extra bit configuration (absolute bitstream position)
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct ExtraBitConfig {
    /// Bank number
    pub bank: u32,
    /// Row address
    pub addr_x: u32,
    /// Column address
    pub addr_y: u32,
}

/// Routing result
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct RoutingResult {
    /// Routes for each net
    pub routes: HashMap<GateNetId, Route>,
    /// Maximum congestion
    pub congestion: f64,
    /// Total wirelength
    pub wirelength: u64,
    /// Number of routing iterations used
    pub iterations: usize,
    /// Whether all nets were successfully routed
    pub success: bool,
    /// Extra bits to set (e.g., padin_glb_netwk for GBUF routing)
    pub extra_bits: Vec<ExtraBitConfig>,
    /// Number of unresolved NCL skew violations (0 for non-NCL designs)
    #[serde(default)]
    pub skew_violations: usize,
    /// Maximum skew violation in ps (0 if none)
    #[serde(default)]
    pub max_skew_violation_ps: f64,
    /// Sink connections left unrouted (no path, or no pin wire); a result
    /// with any is not a success
    #[serde(default)]
    pub unrouted_connections: usize,
}

impl RoutingResult {
    /// Create a new empty routing result
    pub fn new() -> Self {
        Self {
            routes: HashMap::new(),
            congestion: 0.0,
            wirelength: 0,
            iterations: 0,
            success: true,
            extra_bits: Vec::new(),
            skew_violations: 0,
            max_skew_violation_ps: 0.0,
            unrouted_connections: 0,
        }
    }
}

impl Default for RoutingResult {
    fn default() -> Self {
        Self::new()
    }
}

/// Main router struct
pub struct Router<D: Device> {
    /// Configuration
    config: RouterConfig,
    /// Target device
    device: D,
    /// Routes the general router starts from
    initial: HashMap<GateNetId, Route>,
    /// The nets whose route to start from is not known to fit the others
    unchecked: HashSet<GateNetId>,
    /// The general router's graph, built earlier
    graph: Option<pathfinder::SharedGraph>,
}

impl<D: Device + Clone> Router<D> {
    /// Create a new router
    pub fn new(config: RouterConfig, device: D) -> Self {
        Self {
            config,
            device,
            initial: HashMap::new(),
            unchecked: HashSet::new(),
            graph: None,
        }
    }

    /// Give the general router a graph built earlier
    /// ([`PathFinder::with_graph`])
    pub fn with_graph(mut self, graph: pathfinder::SharedGraph) -> Self {
        self.graph = Some(graph);
        self
    }

    /// Start the general router from `routes`, an earlier routing of nets
    /// whose ends have not moved ([`PathFinder::with_initial_routes`])
    pub fn with_initial_routes(mut self, routes: HashMap<GateNetId, Route>) -> Self {
        self.initial = routes;
        self
    }

    /// The nets among the routes to start from whose route is not known
    /// to fit the others ([`PathFinder::with_unchecked_routes`])
    pub fn with_unchecked_routes(mut self, nets: HashSet<GateNetId>) -> Self {
        self.unchecked = nets;
        self
    }

    /// Route a design using integrated specialized routers
    ///
    /// The routing flow:
    /// 1. Route global nets (clocks/resets) through dedicated GBUF network
    /// 2. Route carry chain nets through dedicated carry wires
    /// 3. Route remaining nets through PathFinder/A*
    pub fn route(
        &mut self,
        netlist: &GateNetlist,
        placement: &PlacementResult,
    ) -> Result<RoutingResult> {
        let mut result = RoutingResult::new();

        // Phase 1: Route global nets (clocks and resets) through dedicated resources
        let mut global_router = GlobalNetRouter::new(&self.device);
        let carry_router = CarryChainRouter::new(&self.device);

        let mut global_net_ids = Vec::new();
        let mut carry_net_ids = Vec::new();
        let mut regular_net_ids = Vec::new();

        // Classify nets
        for net in &netlist.nets {
            if net.driver.is_none() || net.fanout.is_empty() {
                continue;
            }

            if global_router.is_global_net(net) {
                global_net_ids.push(net.id);
            } else if carry_router.is_carry_net(net, netlist) {
                carry_net_ids.push(net.id);
            } else {
                regular_net_ids.push(net.id);
            }
        }

        log::info!(
            "router: {} global, {} carry, {} regular nets",
            global_net_ids.len(),
            carry_net_ids.len(),
            regular_net_ids.len()
        );
        // Route global nets through GBUF network
        for net_id in &global_net_ids {
            match global_router.route_clock(*net_id, netlist, placement) {
                Ok(route) => {
                    result.wirelength += route.wires.len() as u64;
                    result.routes.insert(*net_id, route);
                }
                Err(_) => {
                    // Fall back to regular routing if global routing fails
                    regular_net_ids.push(*net_id);
                }
            }
        }

        // Collect extra bits (padin_glb_netwk) from successful GBUF routes
        result.extra_bits = global_router.take_extra_bits();

        // Route carry chain nets through dedicated wires
        for net_id in &carry_net_ids {
            match carry_router.route_carry(*net_id, netlist, placement) {
                Ok(route) => {
                    result.wirelength += route.wires.len() as u64;
                    result.routes.insert(*net_id, route);
                }
                Err(_) => {
                    // Fall back to regular routing if carry routing fails
                    regular_net_ids.push(*net_id);
                }
            }
        }

        // Phase 2: Route remaining nets through PathFinder
        let pathfinder_result = match self.config.algorithm {
            RoutingAlgorithm::PathFinderAStar => {
                let pathfinder = PathFinder::new(
                    &self.device,
                    self.config.max_iterations,
                    self.config.history_cost_factor,
                    self.config.present_congestion_factor,
                )
                .with_initial_routes(std::mem::take(&mut self.initial))
                .with_unchecked_routes(std::mem::take(&mut self.unchecked))
                .with_graph_if(self.graph.clone());
                pathfinder.route_nets(netlist, placement, &regular_net_ids)
            }
            RoutingAlgorithm::MazeRouting => {
                let astar = AStarRouter::with_delay_model(
                    &self.device,
                    crate::timing::DelayModel::ice40_default(),
                );
                self.simple_astar_route(&astar, netlist, placement)
            }
            RoutingAlgorithm::TimingDriven => {
                let pathfinder = PathFinder::new_timing_driven(
                    &self.device,
                    self.config.max_iterations,
                    self.config.history_cost_factor,
                    self.config.present_congestion_factor,
                    self.config.timing_weight,
                )
                .with_initial_routes(std::mem::take(&mut self.initial))
                .with_unchecked_routes(std::mem::take(&mut self.unchecked))
                .with_graph_if(self.graph.clone());
                pathfinder.route_nets(netlist, placement, &regular_net_ids)
            }
        }?;

        log::info!(
            "router: after dedicated routing, {} nets left for the general fabric",
            regular_net_ids.len()
        );
        // Merge PathFinder results (only for non-global/carry nets)
        for (net_id, route) in pathfinder_result.routes {
            if let std::collections::hash_map::Entry::Vacant(e) = result.routes.entry(net_id) {
                result.wirelength += route.wires.len() as u64;
                e.insert(route);
            }
        }

        result.congestion = pathfinder_result.congestion;
        result.iterations = pathfinder_result.iterations;
        result.skew_violations = pathfinder_result.skew_violations;
        // Counted over the routes kept: PathFinder's own count includes its
        // attempts at nets the global and carry routers routed above
        result.unrouted_connections = result.routes.values().map(|r| r.unrouted_sinks).sum();
        result.max_skew_violation_ps = pathfinder_result.max_skew_violation_ps;
        // In strict mode, require congestion <= 1.0; in relaxed mode, accept <= 4.0
        if self.config.strict_congestion {
            result.success = result.congestion <= 1.0 && result.unrouted_connections == 0;
        } else {
            result.success = result.congestion <= 4.0 && result.unrouted_connections == 0;
        }

        Ok(result)
    }

    /// Simple A* routing (no congestion negotiation)
    fn simple_astar_route(
        &self,
        astar: &AStarRouter<D>,
        netlist: &GateNetlist,
        placement: &PlacementResult,
    ) -> Result<RoutingResult> {
        let mut result = RoutingResult::new();

        // Route each net
        for net in &netlist.nets {
            let net_id = net.id;
            // Skip undriven nets
            if net.driver.is_none() || net.fanout.is_empty() {
                continue;
            }

            // Get source location
            let driver_id = net.driver.unwrap();
            let source_loc = match placement.get(driver_id) {
                Some(loc) => loc,
                None => continue,
            };

            // Get sink locations
            let sinks: Vec<_> = net
                .fanout
                .iter()
                .filter_map(|(cell_id, _)| placement.get(*cell_id))
                .collect();

            if sinks.is_empty() {
                continue;
            }

            // Find source wire
            let source_wires = self.device.tile_wires(source_loc.tile_x, source_loc.tile_y);
            let source_wire = source_wires.first().copied().unwrap_or(WireId(0));

            // Create route
            let mut route = Route::new(net_id);
            route.source = source_wire;

            // Route to each sink
            for sink_loc in sinks {
                let sink_wires = self.device.tile_wires(sink_loc.tile_x, sink_loc.tile_y);
                if let Some(&sink_wire) = sink_wires.first() {
                    route.sinks.push(sink_wire);

                    // Find path
                    if let Ok((path_wires, path_pips)) =
                        astar.find_path(source_wire, sink_wire, &[])
                    {
                        route.wires.extend(path_wires);
                        route.pips.extend(path_pips);
                    }
                }
            }

            result.wirelength += route.wires.len() as u64;
            result.routes.insert(net_id, route);
        }

        result.success = true;
        Ok(result)
    }
}
