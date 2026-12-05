//! Timing Analysis Module
//!
//! Implements static timing analysis (STA) for FPGA designs.

pub mod clock_targets;
pub mod sta;

mod delays;
pub mod fabric_model;
pub mod retime_delays;
pub mod route_delays;

pub use delays::DelayModel;
pub use route_delays::RouteDelayTable;

use crate::collections::{HashMap, HashMapExt, HashSet, HashSetExt};
use crate::device::Device;
use crate::error::Result;
use crate::placer::PlacementResult;
use crate::router::RoutingResult;
use serde::{Deserialize, Serialize};
use skalp_lir::gate_netlist::{GateNetId, GateNetlist};

/// Timing configuration
#[derive(Debug, Clone)]
pub struct TimingConfig {
    /// Target frequency in MHz
    pub target_frequency: f64,
    /// Setup margin in ns
    pub setup_margin: f64,
    /// Hold margin in ns
    pub hold_margin: f64,
    /// Clock uncertainty in ns
    pub clock_uncertainty: f64,
    /// Enable multicycle path analysis
    pub multicycle_analysis: bool,
    /// Maximum critical paths to report
    pub max_critical_paths: usize,
}

impl Default for TimingConfig {
    fn default() -> Self {
        Self {
            target_frequency: 100.0,
            setup_margin: 0.2,
            hold_margin: 0.1,
            clock_uncertainty: 0.1,
            multicycle_analysis: false,
            max_critical_paths: 10,
        }
    }
}

/// Clock domain summary
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct ClockSummary {
    /// Clock name
    pub name: String,
    /// Achieved frequency in MHz
    pub frequency: f64,
    /// Number of registers in this domain
    pub register_count: usize,
    /// Worst slack in ns
    pub worst_slack: f64,
}

/// Critical path information
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct CriticalPath {
    /// Path delay in ns
    pub delay: f64,
    /// Required time in ns
    pub required: f64,
    /// Slack in ns (required - delay)
    pub slack: f64,
    /// Source register
    pub source: String,
    /// Destination register
    pub destination: String,
    /// Path elements (cell names)
    pub path: Vec<String>,
    /// Each net on the path with the cell driving it, from the launching
    /// register to the endpoint (empty when the analyzer doesn't record them)
    #[serde(default)]
    pub steps: Vec<PathStep>,
}

/// One net on a critical path.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct PathStep {
    /// The net
    pub net: String,
    /// Cell driving the net (instance path)
    pub cell: String,
    /// Library cell type of the driver
    pub cell_type: String,
    /// Tile of the driver, if placed
    pub tile: Option<(u32, u32)>,
    /// Arrival time at the driver's output, in ns
    pub arrival: f64,
    /// Routing delay into the driver on the input the path comes through, in ns
    pub route_in: f64,
    /// Delay through the driver from that input (or clock-to-output), in ns
    pub cell_delay: f64,
}

/// Time a critical path spends in one instance: a run of consecutive steps
/// whose driving cells sit in the same instance.
#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub struct InstanceTime {
    /// Instance path (a driving cell's path without its last component)
    pub instance: String,
    /// Routing into those cells plus their delays, in ns
    pub delay: f64,
    /// Cells of the path in this run
    pub cells: usize,
}

impl CriticalPath {
    /// Where the path spends its time, instance by instance in path order.
    /// Consecutive steps in one instance are merged, so a path that leaves an
    /// instance and comes back shows it twice. Empty when the analyzer did not
    /// record steps.
    pub fn time_by_instance(&self) -> Vec<InstanceTime> {
        let mut runs: Vec<InstanceTime> = Vec::new();
        for step in &self.steps {
            let instance = match step.cell.rsplit_once('.') {
                Some((parent, _)) => parent,
                None => "",
            };
            let delay = step.route_in + step.cell_delay;
            match runs.last_mut() {
                Some(run) if run.instance == instance => {
                    run.delay += delay;
                    run.cells += 1;
                }
                _ => runs.push(InstanceTime {
                    instance: instance.to_string(),
                    delay,
                    cells: 1,
                }),
            }
        }
        runs
    }
}

/// Timing analysis report
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct TimingReport {
    /// Whether timing constraints are met
    pub meets_timing: bool,
    /// Achieved design frequency in MHz
    pub design_frequency: f64,
    /// Target frequency in MHz
    pub target_frequency: f64,
    /// Worst negative slack in ns
    pub worst_negative_slack: f64,
    /// Number of failing paths
    pub failing_paths: usize,
    /// Clock domain summaries
    pub clock_summaries: Vec<ClockSummary>,
    /// Critical paths
    pub critical_paths: Vec<CriticalPath>,
    /// Hold check at the fast corner, when the analyzer ran one
    #[serde(default)]
    pub hold: Option<HoldReport>,
    /// Matched delays of bundled-data async blocks, checked with routed
    /// delays (worst corner)
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub bundles: Vec<BundleReport>,
    /// The same checks at each corner they were made at, by corner name
    /// (`bundles` keeps the worst of them): for choosing matched-delay taps
    /// for a part measured against one corner
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub bundles_by_corner: Vec<(String, Vec<BundleReport>)>,
    /// Failing endpoints counted by the instance they are in, worst first:
    /// where the design misses its target, beyond the few paths listed
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub failing_by_instance: Vec<FailingInstance>,
    /// Routed switches the device's timing data has no delay for, timed as
    /// 0 ps: every path through one is faster here than on silicon
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub untimed_switches: Vec<UntimedSwitches>,
}

/// The switches one routed net goes through, in route order (each branch
/// from its source wire), for analysis outside place and route: fitting
/// the timing data's switch delays to silicon, for example
#[derive(Debug, Clone, Default, PartialEq, Serialize, Deserialize)]
pub struct RoutedNetSwitches {
    /// The net's name
    pub net: String,
    /// Its switches
    pub switches: Vec<RoutedSwitch>,
}

/// One routed switch (PIP)
#[derive(Debug, Clone, Default, PartialEq, Serialize, Deserialize)]
pub struct RoutedSwitch {
    /// The wire it drives from
    pub from: String,
    /// The wire it drives
    pub to: String,
    /// Its delay class in the timing data, where the device has classes
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub class: Option<String>,
    /// Its delay at the corner the list was made for, in picoseconds
    pub ps: i64,
}

/// Where a cell was placed
#[derive(Debug, Clone, Default, PartialEq, Serialize, Deserialize)]
pub struct PlacedCell {
    /// The cell's path
    pub cell: String,
    /// Tile column
    pub x: u32,
    /// Tile row
    pub y: u32,
    /// Site index within the tile
    pub bel: usize,
}

/// Routed switches of one delay class that the timing data has no delay for
#[derive(Debug, Clone, Default, Serialize, Deserialize)]
pub struct UntimedSwitches {
    /// The delay class (`jpclkcibl0 -> jhpf_mid`), or the switch's wire names
    /// where the device has no class for it
    pub class: String,
    /// Routed switches of the class
    pub switches: usize,
    /// Nets routed through them
    pub nets: usize,
    /// One of those nets
    pub example_net: String,
}

/// The failing endpoints of one instance
#[derive(Debug, Clone, Default, Serialize, Deserialize)]
pub struct FailingInstance {
    /// Instance path (an endpoint cell's path without its last component)
    pub instance: String,
    /// Endpoints in it that miss their requirement
    pub endpoints: usize,
    /// The worst slack among them, in ns
    pub worst_slack: f64,
}

/// One matched delay of a bundled-data async block, checked after routing
#[derive(Debug, Clone, Default, Serialize, Deserialize)]
pub struct BundleReport {
    /// The async block (`top.u`)
    pub block: String,
    /// Path of the matched delay's cell
    pub delay: String,
    /// What it times: "registers", "acknowledge" or "next state"
    pub times: String,
    /// Latest data arrival (plus setup), in ns, at the corner of the worst slack
    pub data_ns: f64,
    /// Arrival of the delayed control, in ns, at that corner
    pub control_ns: f64,
    /// Control minus data at the worst corner, in ns (negative: too short)
    pub slack_ns: f64,
    /// Buffers in the delay's chain
    pub chain_len: usize,
    /// Delay corner of the worst slack ("slow" or "fast")
    #[serde(default)]
    pub corner: String,
    /// An arbiter or step decision whose wait was sized from assumed
    /// settle-time figures: the family's device data has no measured one, so
    /// the wait is generous but not signed off
    #[serde(default, skip_serializing_if = "std::ops::Not::not")]
    pub unmeasured_settle: bool,
    /// For each tap of the delay, its number `k` (`<delay>_tap<k>`) and how
    /// much earlier the control arrives with that tap set, in ns, at that
    /// corner
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub tap_saves_ns: Vec<(usize, f64)>,
}

/// Hold check: whether data launched by a clock edge reaches each register
/// too early, overwriting what that edge should capture. Checked with the
/// fastest delays, since faster silicon makes a hold failure more likely.
#[derive(Debug, Clone, Default, Serialize, Deserialize)]
pub struct HoldReport {
    /// Smallest hold slack, in ns (negative: a violation)
    pub worst_slack: f64,
    /// Number of register inputs that violate hold
    pub violations: usize,
    /// The paths with the least hold slack, least first. `delay` is the
    /// earliest data arrival and `required` the hold requirement, both
    /// measured from the capturing clock edge at its source.
    pub paths: Vec<CriticalPath>,
}

impl Default for TimingReport {
    fn default() -> Self {
        Self {
            meets_timing: true,
            design_frequency: 0.0,
            target_frequency: 0.0,
            worst_negative_slack: 0.0,
            failing_paths: 0,
            clock_summaries: Vec::new(),
            critical_paths: Vec::new(),
            hold: None,
            bundles: Vec::new(),
            bundles_by_corner: Vec::new(),
            failing_by_instance: Vec::new(),
            untimed_switches: Vec::new(),
        }
    }
}

/// Static timing analyzer
#[allow(dead_code)]
pub struct TimingAnalyzer<D: Device> {
    /// Configuration
    config: TimingConfig,
    /// Target device
    device: D,
    /// Delay model
    delay_model: DelayModel,
}

impl<D: Device + Clone> TimingAnalyzer<D> {
    /// Create a new timing analyzer
    pub fn new(config: TimingConfig, device: D) -> Self {
        let delay_model = DelayModel::ice40_default();
        Self {
            config,
            device,
            delay_model,
        }
    }

    /// Create a timing analyzer with a specific delay model (e.g., variant-aware)
    pub fn with_delay_model(config: TimingConfig, device: D, delay_model: DelayModel) -> Self {
        Self {
            config,
            device,
            delay_model,
        }
    }

    /// Analyze timing for a design
    pub fn analyze_timing(
        &mut self,
        netlist: &GateNetlist,
        placement: &PlacementResult,
        routing: &RoutingResult,
    ) -> Result<TimingReport> {
        let mut report = TimingReport {
            target_frequency: self.config.target_frequency,
            ..Default::default()
        };

        // Find clock domains
        let clock_domains = self.find_clock_domains(netlist);

        // Analyze each clock domain
        for (clock_net, registers) in &clock_domains {
            let summary =
                self.analyze_clock_domain(*clock_net, registers, netlist, placement, routing);
            report.clock_summaries.push(summary);
        }

        // Find critical paths
        report.critical_paths =
            self.find_critical_paths(netlist, placement, routing, &clock_domains);

        // Calculate overall metrics
        report.worst_negative_slack = report
            .critical_paths
            .iter()
            .map(|p| -p.slack)
            .fold(0.0, f64::max);

        report.failing_paths = report
            .critical_paths
            .iter()
            .filter(|p| p.slack < 0.0)
            .count();

        // Calculate achieved frequency
        let min_clock_period = report
            .clock_summaries
            .iter()
            .map(|s| 1000.0 / s.frequency) // Convert to ns
            .fold(0.0, f64::max);

        report.design_frequency = if min_clock_period > 0.0 {
            1000.0 / min_clock_period
        } else {
            self.config.target_frequency
        };

        report.meets_timing = report.failing_paths == 0;

        Ok(report)
    }

    /// Find clock domains in the design
    fn find_clock_domains(
        &self,
        netlist: &GateNetlist,
    ) -> HashMap<GateNetId, Vec<skalp_lir::gate_netlist::CellId>> {
        let mut domains: HashMap<GateNetId, Vec<skalp_lir::gate_netlist::CellId>> = HashMap::new();

        for cell in &netlist.cells {
            // Check if cell is sequential (has clock)
            if let Some(clock_net) = cell.clock {
                domains.entry(clock_net).or_default().push(cell.id);
            }
        }

        // If no clock domains found, create a synthetic one
        if domains.is_empty() {
            // Find nets marked as clock
            for net in &netlist.nets {
                if net.is_clock {
                    domains.insert(net.id, Vec::new());
                    break;
                }
            }
        }

        // If still no clock domains, create a default
        if domains.is_empty() {
            domains.insert(GateNetId(0), Vec::new());
        }

        domains
    }

    /// Analyze a single clock domain
    fn analyze_clock_domain(
        &self,
        clock_net: GateNetId,
        registers: &[skalp_lir::gate_netlist::CellId],
        netlist: &GateNetlist,
        placement: &PlacementResult,
        routing: &RoutingResult,
    ) -> ClockSummary {
        let clock_name = netlist
            .nets
            .get(clock_net.0 as usize)
            .map(|n| n.name.clone())
            .unwrap_or_else(|| format!("clock_{}", clock_net.0));

        // Calculate worst path delay in this domain
        let mut worst_delay = 0.0f64;

        if registers.is_empty() {
            // Combinational-only design: trace PI→PO paths
            for net in &netlist.nets {
                if net.is_output {
                    let delay = self.trace_path_delay(
                        net.id,
                        netlist,
                        placement,
                        routing,
                        &mut HashSet::new(),
                    );
                    // Add IO output delay for the output pad
                    let total = delay + self.delay_model.io_output_delay;
                    worst_delay = worst_delay.max(total);
                }
            }
        } else {
            for &reg_id in registers {
                // Find paths to this register
                let paths = self.find_paths_to_register(reg_id, netlist, placement, routing);
                for path_delay in paths {
                    worst_delay = worst_delay.max(path_delay);
                }
            }
        }

        // Ensure minimum realistic path delay
        let min_realistic_delay = if !registers.is_empty() {
            // Sequential: reg→reg includes clk-to-Q + routing + setup
            self.delay_model.dff_clk_to_q
                + self.delay_model.dff_setup
                + self.delay_model.local_wire_delay * 2.0
                + self.delay_model.span4_delay
                + self.delay_model.pip_delay * 3.0
        } else {
            // Combinational: just I/O pad delay + minimal routing
            self.delay_model.io_input_delay
                + self.delay_model.io_output_delay
                + self.delay_model.local_wire_delay * 2.0
                + self.delay_model.pip_delay * 2.0
        };
        worst_delay = worst_delay.max(min_realistic_delay);

        // For sequential designs, add setup time of destination register
        let setup_time = if !registers.is_empty() {
            self.delay_model.dff_setup
        } else {
            0.0
        };
        let period =
            worst_delay + setup_time + self.config.setup_margin + self.config.clock_uncertainty;
        let frequency = 1000.0 / period; // MHz

        let target_period = 1000.0 / self.config.target_frequency;
        let worst_slack = target_period - worst_delay - self.config.setup_margin;

        ClockSummary {
            name: clock_name,
            frequency,
            register_count: registers.len(),
            worst_slack,
        }
    }

    /// Find paths to a register
    fn find_paths_to_register(
        &self,
        reg_id: skalp_lir::gate_netlist::CellId,
        netlist: &GateNetlist,
        placement: &PlacementResult,
        routing: &RoutingResult,
    ) -> Vec<f64> {
        let mut delays = Vec::new();

        // Get the register's input net
        let cell = match netlist.get_cell(reg_id) {
            Some(c) => c,
            None => return delays,
        };

        for &input_net_id in &cell.inputs {
            // Trace back through combinational logic
            let delay = self.trace_path_delay(
                input_net_id,
                netlist,
                placement,
                routing,
                &mut HashSet::new(),
            );
            delays.push(delay);
        }

        delays
    }

    /// Trace path delay through combinational logic
    #[allow(clippy::only_used_in_recursion)]
    fn trace_path_delay(
        &self,
        net_id: GateNetId,
        netlist: &GateNetlist,
        placement: &PlacementResult,
        routing: &RoutingResult,
        visited: &mut HashSet<GateNetId>,
    ) -> f64 {
        // Prevent infinite loops
        if visited.contains(&net_id) {
            return 0.0;
        }
        visited.insert(net_id);

        let net = match netlist.nets.get(net_id.0 as usize) {
            Some(n) => n,
            None => return 0.0,
        };

        // Get routing delay for this net
        let routing_delay = routing
            .routes
            .get(&net_id)
            .map(|r| r.delay as f64 / 1000.0) // Convert ps to ns
            .unwrap_or(0.1);

        // If this is a primary input or clock, stop here
        if net.is_input || net.is_clock {
            let io_delay = if net.is_input && !net.is_clock {
                self.delay_model.io_input_delay
            } else {
                0.0
            };
            return routing_delay + io_delay;
        }

        // Get the driver cell
        let driver_id = match net.driver {
            Some(id) => id,
            None => return routing_delay,
        };

        let driver = match netlist.get_cell(driver_id) {
            Some(c) => c,
            None => return routing_delay,
        };

        // If driver is sequential, this is a register-to-register path start
        if driver.clock.is_some() {
            let reg_delay = self.delay_model.register_clock_to_q();
            return reg_delay + routing_delay;
        }

        // Driver is combinational - get its delay and trace inputs
        let cell_delay = self.delay_model.cell_delay(&driver.cell_type);

        // Add fanout-dependent delay (capacitive loading)
        let fanout_delay = self.delay_model.fanout_delay(net.fanout.len());

        // Find maximum input delay
        let mut max_input_delay = 0.0f64;
        for &input_net in &driver.inputs {
            let input_delay =
                self.trace_path_delay(input_net, netlist, placement, routing, visited);
            max_input_delay = max_input_delay.max(input_delay);
        }

        max_input_delay + cell_delay + routing_delay + fanout_delay
    }

    /// Find critical paths
    fn find_critical_paths(
        &self,
        netlist: &GateNetlist,
        placement: &PlacementResult,
        routing: &RoutingResult,
        clock_domains: &HashMap<GateNetId, Vec<skalp_lir::gate_netlist::CellId>>,
    ) -> Vec<CriticalPath> {
        let mut paths = Vec::new();
        let target_period = 1000.0 / self.config.target_frequency;

        for registers in clock_domains.values() {
            for &reg_id in registers {
                let cell = match netlist.get_cell(reg_id) {
                    Some(c) => c,
                    None => continue,
                };

                for &input_net in &cell.inputs {
                    let mut visited = HashSet::new();
                    let delay =
                        self.trace_path_delay(input_net, netlist, placement, routing, &mut visited);

                    let required = target_period - self.config.setup_margin;
                    let slack = required - delay;

                    paths.push(CriticalPath {
                        steps: Vec::new(),
                        delay,
                        required,
                        slack,
                        source: "start".to_string(),
                        destination: cell.path.clone(),
                        path: vec![cell.path.clone()],
                    });
                }
            }
        }

        // Sort by slack (worst first) and take top N
        paths.sort_by(|a, b| {
            a.slack
                .partial_cmp(&b.slack)
                .unwrap_or(std::cmp::Ordering::Equal)
        });
        paths.truncate(self.config.max_critical_paths);

        paths
    }
}

/// Per-net slack information for timing-driven routing
#[derive(Debug, Clone)]
pub struct NetSlack {
    /// Net ID
    pub net_id: GateNetId,
    /// Worst slack on any path through this net (ns, negative = violation)
    pub slack: f64,
    /// Criticality score: max(0, 1 - slack/target_period)
    pub criticality: f64,
}

impl<D: Device + Clone> TimingAnalyzer<D> {
    /// Pre-routing STA using estimated wire delays from placement distances.
    ///
    /// Returns per-net slack/criticality for timing-driven routing.
    /// Wire delay is estimated using `delay_model.estimated_path_delay(manhattan_distance)`.
    pub fn pre_routing_sta(
        &self,
        netlist: &GateNetlist,
        placement: &PlacementResult,
    ) -> Vec<NetSlack> {
        let target_period = 1000.0 / self.config.target_frequency; // ns

        // Build a synthetic RoutingResult with estimated delays
        let mut synthetic_routing = super::router::RoutingResult::new();
        for net in &netlist.nets {
            if net.driver.is_none() || net.fanout.is_empty() {
                continue;
            }

            let mut route = super::router::Route::new(net.id);

            // Estimate delay from placement distance
            if let Some(driver_id) = net.driver {
                if let Some(src_loc) = placement.get(driver_id) {
                    let mut max_dist = 0u32;
                    for (sink_id, _) in &net.fanout {
                        if let Some(sink_loc) = placement.get(*sink_id) {
                            let dist = src_loc.tile_x.abs_diff(sink_loc.tile_x)
                                + src_loc.tile_y.abs_diff(sink_loc.tile_y);
                            max_dist = max_dist.max(dist);
                        }
                    }
                    let delay_ns = self.delay_model.estimated_path_delay(max_dist);
                    route.delay = (delay_ns * 1000.0) as u32; // ns to ps
                }
            }

            synthetic_routing.routes.insert(net.id, route);
        }

        // Run full STA with synthetic routing
        let clock_domains = self.find_clock_domains(netlist);

        // Compute per-net slack by tracing paths
        let mut net_slacks = Vec::new();
        let mut net_worst_slack: HashMap<GateNetId, f64> = HashMap::new();

        for registers in clock_domains.values() {
            for &reg_id in registers {
                let cell = match netlist.get_cell(reg_id) {
                    Some(c) => c,
                    None => continue,
                };

                for &input_net in &cell.inputs {
                    let mut visited = HashSet::new();
                    let delay = self.trace_path_delay(
                        input_net,
                        netlist,
                        placement,
                        &synthetic_routing,
                        &mut visited,
                    );
                    let slack = target_period - delay - self.config.setup_margin;

                    // Attribute slack to all nets on this path
                    for &visited_net in &visited {
                        let entry = net_worst_slack.entry(visited_net).or_insert(f64::MAX);
                        *entry = entry.min(slack);
                    }
                }
            }
        }

        // Also handle combinational paths (PI → PO)
        for net in &netlist.nets {
            if net.is_output {
                let mut visited = HashSet::new();
                let delay = self.trace_path_delay(
                    net.id,
                    netlist,
                    placement,
                    &synthetic_routing,
                    &mut visited,
                );
                let slack = target_period - delay - self.config.setup_margin;
                for &visited_net in &visited {
                    let entry = net_worst_slack.entry(visited_net).or_insert(f64::MAX);
                    *entry = entry.min(slack);
                }
            }
        }

        for (net_id, slack) in net_worst_slack {
            let criticality = (1.0 - slack / target_period).clamp(0.0, 1.0);
            net_slacks.push(NetSlack {
                net_id,
                slack,
                criticality,
            });
        }

        net_slacks
    }
}

/// Timing-driven placer wrapper
pub struct TimingDrivenPlacer<D: Device> {
    /// Underlying placer config
    placer_config: crate::placer::PlacerConfig,
    /// Timing config
    timing_config: TimingConfig,
    /// Device
    device: D,
}

impl<D: Device + Clone> TimingDrivenPlacer<D> {
    /// Create a new timing-driven placer
    pub fn new(
        placer_config: crate::placer::PlacerConfig,
        timing_config: TimingConfig,
        device: D,
    ) -> Self {
        Self {
            placer_config,
            timing_config,
            device,
        }
    }

    /// Place with timing optimization
    pub fn place_with_timing(
        &mut self,
        netlist: &GateNetlist,
    ) -> Result<(PlacementResult, TimingReport)> {
        // Run placement
        let mut placer =
            crate::placer::Placer::new(self.placer_config.clone(), self.device.clone());
        let placement = placer.place(netlist)?;

        // Run basic routing for timing estimation
        let router_config = crate::router::RouterConfig::default();
        let mut router = crate::router::Router::new(router_config, self.device.clone());
        let routing = router.route(netlist, &placement)?;

        // Run timing analysis
        let mut analyzer = TimingAnalyzer::new(self.timing_config.clone(), self.device.clone());
        let report = analyzer.analyze_timing(netlist, &placement, &routing)?;

        Ok((placement, report))
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn step(cell: &str, route_in: f64, cell_delay: f64) -> PathStep {
        PathStep {
            net: format!("{cell}.o"),
            cell: cell.to_string(),
            cell_type: "LUT4".to_string(),
            tile: None,
            arrival: 0.0,
            route_in,
            cell_delay,
        }
    }

    #[test]
    fn test_time_by_instance_merges_consecutive_steps() {
        let path = CriticalPath {
            delay: 4.0,
            required: 10.0,
            slack: 6.0,
            source: "top.a.r".to_string(),
            destination: "top.b.r".to_string(),
            path: Vec::new(),
            steps: vec![
                step("top.a.r", 0.0, 0.5),
                step("top.a.l1", 0.25, 0.25),
                step("top.b.l2", 1.0, 0.5),
                step("top.a.l3", 0.5, 0.5),
                step("top.r", 0.5, 0.0),
            ],
        };
        let runs = path.time_by_instance();
        let summary: Vec<(&str, f64, usize)> = runs
            .iter()
            .map(|r| (r.instance.as_str(), r.delay, r.cells))
            .collect();
        assert_eq!(
            summary,
            vec![
                ("top.a", 1.0, 2),
                ("top.b", 1.5, 1),
                ("top.a", 1.0, 1),
                ("top", 0.5, 1)
            ]
        );
    }
}
