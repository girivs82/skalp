//! Analytical Placement
//!
//! Where each cell goes for the least wire, before the cells are given
//! sites: quadratic wirelength minimization with spreading, in rounds.
//! The nets as springs, the solver and the rounds are those of
//! [`crate::analytic`], which the standard-cell placer uses too. What is
//! the FPGA's own is here: I/O cells tied to their pins, room as the BELs
//! of each kind a tile has, carry chains kept straight, cells in congested
//! routing given more room, and nets weighted by estimated timing.

use super::congestion::CongestionMap;
use super::sites::{bel_types_compatible, SiteMap};
use super::spreading::{spread, CapacityMap, Demand, SpreadCell};
use super::timing_estimate;
use super::{is_constant_cell, is_routed_net, PlacementLoc, PlacementResult};
use crate::analytic::{
    self, Analytic, End, Keep, Limits, Nets, Positions, Pull, Quadratic, Rounds,
};
use crate::collections::{HashMap, HashMapExt};
use crate::device::Device;
use crate::error::{PlaceRouteError, Result};
use crate::packing::CarryChain;
use crate::timing::DelayModel;
use skalp_lir::gate_netlist::{CellId, GateNetlist};

/// Nets with more pins than this use a star model instead of a clique.
const CLIQUE_MAX_PINS: usize = 8;

/// The rounds: one solve for the wire alone (the springs do not depend
/// on where the cells are); at most 30 rounds of spreading; each pulls a
/// cell 0.02 of a two-pin net's weight (1/2) harder towards its spread
/// position; spreading is done once the solved wirelength is within 10%
/// of the spread wirelength (further rounds would move little); and the
/// last round's spread positions, which the device can hold, are the
/// result
const ROUNDS: Rounds = Rounds {
    wire_only: 1,
    most: 30,
    pull_per_round: 0.02,
    met_at: 0.9,
    keep: Keep::Last,
};

/// Share of the (fill-limited) capacity of the region a design is spread
/// over that it may fill
const SPREAD_DENSITY: f64 = 0.9;

/// When a solve stops: once the residual is a small fraction of the
/// right-hand side. Positions are in tiles, so a far tighter solve changes
/// nothing a placement can show.
fn limits(cells: usize) -> Limits {
    Limits {
        relative_tolerance: 1e-5,
        least_residual: 1e-9,
        least_curvature: 1e-12,
        max_steps: (cells * 2).max(10),
    }
}

/// Weight of the tie that holds an I/O cell at its pin
const IO_TIE: f64 = 100.0;

/// Weight of the faint pull of every other cell to the device's middle
const CENTRE_TIE: f64 = 0.01;

/// Carry cells per tile when the device has no chain layout (iCE40: one
/// per logic cell)
const CARRY_CELLS_PER_TILE: usize = 8;

/// First spreading round after which cells in congested routing are
/// inflated: the early rounds' positions are still far from final
const INFLATE_FROM_ROUND: usize = 10;

/// Share of cells, least pressed first, that are never inflated in a round
const INFLATE_QUANTILE: f64 = 0.9;

/// Most a cell is inflated, over all rounds
const MAX_INFLATION: f64 = 2.0;

/// A carry chain's cells (position indices, chain order) and how chains
/// run on the device.
struct ChainShape {
    cells: Vec<usize>,
    step: (i32, i32),
    per_tile: usize,
}

impl ChainShape {
    /// Lay the chain out straight along the chain direction, centred where
    /// its cells are, as the legalizer will have to place it.
    fn straighten(&self, x: &mut [f64], y: &mut [f64]) {
        let n = self.cells.len() as f64;
        let cx = self.cells.iter().map(|&i| x[i]).sum::<f64>() / n;
        let cy = self.cells.iter().map(|&i| y[i]).sum::<f64>() / n;
        let span = self.cells.len().div_ceil(self.per_tile) as f64;
        for (k, &i) in self.cells.iter().enumerate() {
            let along = (k / self.per_tile) as f64 + 0.5 - span / 2.0;
            x[i] = cx + self.step.0 as f64 * along;
            y[i] = cy + self.step.1 as f64 * along;
        }
    }
}

/// Whether a cell is an I/O pad, held at its pin rather than spread.
fn is_io_cell(cell: &skalp_lir::gate_netlist::Cell) -> bool {
    cell.cell_type.contains("IO") || cell.cell_type.starts_with("SB_IO")
}

/// Position indices of each net's placed cells, for nets of two or more.
fn net_pins(netlist: &GateNetlist, cell_indices: &HashMap<CellId, usize>) -> Vec<Vec<usize>> {
    netlist
        .nets
        .iter()
        .filter(|net| is_routed_net(net, netlist))
        .map(|net| {
            net.driver
                .iter()
                .chain(net.fanout.iter().map(|(c, _)| c))
                .filter_map(|c| cell_indices.get(c).copied())
                .collect::<Vec<usize>>()
        })
        .filter(|pins| pins.len() >= 2)
        .collect()
}

/// Extra weight of a net on the worst path in timing-driven placement (a net
/// with slack to spare keeps weight 1).
const TIMING_NET_WEIGHT: f64 = 8.0;
/// How sharply the extra weight falls off with slack: criticality is raised
/// to this power, so only nets near the worst path gain much.
const TIMING_CRITICALITY_EXPONENT: i32 = 4;

/// A design on a device as analytical placement sees it
struct Tiles<'a> {
    netlist: &'a GateNetlist,
    cell_indices: &'a HashMap<CellId, usize>,
    /// Delays for timing-driven net weights; `None` places for wirelength
    /// only
    delay_model: Option<&'a DelayModel>,
    /// The nets, and each one's index in the netlist
    nets: Nets,
    net_of: Vec<usize>,
    /// The same nets as the cells on each, for the routing estimate
    pins: Vec<Vec<usize>>,
    /// What holds cells in place ([`AnalyticalPlacer::ties`])
    ties: Vec<(usize, (f64, f64), f64)>,
    /// The nets with their weights as they are, and the ties, as springs
    system: Quadratic,
    capacity: CapacityMap,
    /// The cells that are spread, with the room each takes
    movable: Vec<SpreadCell>,
    /// ... as the device counts it, and how much more each has been given
    /// for congested routing where it is
    base_demand: Vec<Demand>,
    inflation: Vec<f64>,
    chains: Vec<ChainShape>,
    routing: Option<CongestionMap>,
    limits: Limits,
}

impl Tiles<'_> {
    /// The quadratic wirelength system: the nets' springs, with I/O cells
    /// tied to their pins and every other cell weakly to the centre
    fn system(nets: &Nets, ties: &[(usize, (f64, f64), f64)]) -> Quadratic {
        let mut system = nets.clique_or_star(CLIQUE_MAX_PINS);
        for &(cell, point, weight) in ties {
            system.tie(cell, point, weight);
        }
        system.springs.settle();
        system
    }
}

impl Analytic for Tiles<'_> {
    fn wirelength(&self, x: &[f64], y: &[f64]) -> f64 {
        self.nets.hpwl(x, y)
    }

    fn solve(&mut self, x: &mut Vec<f64>, y: &mut Vec<f64>, pull: Option<Pull>) {
        let system = &self.system;
        let Some((px, py, weight)) = pull else {
            *x = analytic::solve(
                &system.springs,
                &system.diagonal,
                &system.rhs_x,
                std::mem::take(x),
                &self.limits,
            );
            *y = analytic::solve(
                &system.springs,
                &system.diagonal,
                &system.rhs_y,
                std::mem::take(y),
                &self.limits,
            );
            return;
        };
        // Every cell that is spread is pulled towards its spread position
        let mut diag = system.diagonal.clone();
        let mut bx = system.rhs_x.clone();
        let mut by = system.rhs_y.clone();
        for cell in &self.movable {
            let i = cell.index;
            diag[i] += weight;
            bx[i] += weight * px[i];
            by[i] += weight * py[i];
        }
        *x = analytic::solve(&system.springs, &diag, &bx, std::mem::take(x), &self.limits);
        *y = analytic::solve(&system.springs, &diag, &by, std::mem::take(y), &self.limits);
    }

    fn spread(&mut self, x: &[f64], y: &[f64]) -> Positions {
        let targets = spread(&self.capacity, &self.movable, x, y, SPREAD_DENSITY);
        let mut tx = x.to_vec();
        let mut ty = y.to_vec();
        for (cell, &(px, py)) in self.movable.iter().zip(&targets) {
            tx[cell.index] = px;
            ty[cell.index] = py;
        }
        for chain in &self.chains {
            chain.straighten(&mut tx, &mut ty);
        }
        (tx, ty)
    }

    fn learn(&mut self, round: usize, tx: &[f64], ty: &[f64]) {
        if let Some(map) = self
            .routing
            .as_mut()
            .filter(|_| round >= INFLATE_FROM_ROUND)
        {
            map.build_from_positions(&self.pins, tx, ty);
            // Spread positions ask more of the routing everywhere than
            // the final placement will, so only the most pressed cells
            // (over the limit, and in the top share of all cells) grow
            let pressure: Vec<f64> = self
                .movable
                .iter()
                .map(|c| map.pressure(tx[c.index], ty[c.index]))
                .collect();
            let mut sorted = pressure.clone();
            sorted.sort_by(f64::total_cmp);
            let threshold = sorted[(sorted.len() as f64 * INFLATE_QUANTILE) as usize].max(1.0);
            let mut inflated = 0;
            for (k, cell) in self.movable.iter_mut().enumerate() {
                let p = pressure[k] / threshold;
                if p > 1.0 {
                    self.inflation[k] = (self.inflation[k] * p.sqrt()).min(MAX_INFLATION);
                    inflated += 1;
                }
                cell.demand = self.base_demand[k]
                    .iter()
                    .map(|&(r, a)| (r, a * self.inflation[k]))
                    .collect();
            }
            log::debug!(
                "analytical: round {round}: {inflated} cells where routing is over its limit"
            );
        }

        // Timing-driven: weight each net by how critical it is with the
        // cells where spreading put them.
        if let Some(model) = self.delay_model {
            let cell_indices = self.cell_indices;
            let critical = timing_estimate::net_criticalities(self.netlist, model, |id| {
                cell_indices.get(&id).map(|&i| (tx[i], ty[i]))
            });
            for (weight, &net) in self.nets.weights.iter_mut().zip(&self.net_of) {
                *weight = analytic::weight_of(
                    critical[net],
                    TIMING_NET_WEIGHT,
                    TIMING_CRITICALITY_EXPONENT,
                );
            }
            self.system = Self::system(&self.nets, &self.ties);
        }
    }
}

/// Analytical placer using quadratic wirelength minimization
pub struct AnalyticalPlacer<'a, D: Device> {
    device: &'a D,
    /// Delays for timing-driven net weights; `None` places for wirelength only
    delay_model: Option<DelayModel>,
    /// Resolved I/O constraints: signal_name → (tile_x, tile_y, bel_idx)
    resolved_io_constraints: HashMap<String, (u32, u32, usize)>,
    /// Share of each tile's BELs of a type cells may take
    /// ([`SiteMap::with_fill_limit`])
    fill_limit: f64,
}

impl<'a, D: Device> AnalyticalPlacer<'a, D> {
    /// Create a new analytical placer
    pub fn new(device: &'a D) -> Self {
        Self {
            device,
            delay_model: None,
            resolved_io_constraints: HashMap::new(),
            fill_limit: 1.0,
        }
    }

    /// Weight nets by timing criticality, estimated with these delays
    pub fn with_timing(mut self, delay_model: DelayModel) -> Self {
        self.delay_model = Some(delay_model);
        self
    }

    /// Fill each tile's BELs of a type at most this far (0..=1)
    pub fn with_fill_limit(mut self, fill_limit: f64) -> Self {
        self.fill_limit = fill_limit;
        self
    }

    /// Perform analytical placement with carry chain column constraints
    pub fn place_with_carry_chains(
        &self,
        netlist: &GateNetlist,
        carry_chains: &[CarryChain],
    ) -> Result<PlacementResult> {
        // Build cell index map, excluding constant cells (hardwired VCC/GND on FPGA)
        let cell_indices: HashMap<CellId, usize> = netlist
            .cells
            .iter()
            .filter(|cell| !is_constant_cell(&cell.cell_type))
            .enumerate()
            .map(|(i, cell)| (cell.id, i))
            .collect();

        if cell_indices.is_empty() {
            return Ok(PlacementResult::new());
        }

        let (x_positions, y_positions) = self.global_place(netlist, &cell_indices, carry_chains)?;
        self.positions_to_placement(netlist, &cell_indices, &x_positions, &y_positions)
    }

    /// Perform analytical placement
    pub fn place(&self, netlist: &GateNetlist) -> Result<PlacementResult> {
        // Build cell index map, excluding constant cells (hardwired VCC/GND on FPGA)
        let cell_indices: HashMap<CellId, usize> = netlist
            .cells
            .iter()
            .filter(|cell| !is_constant_cell(&cell.cell_type))
            .enumerate()
            .map(|(i, cell)| (cell.id, i))
            .collect();

        if cell_indices.is_empty() {
            return Ok(PlacementResult::new());
        }

        let (x_positions, y_positions) = self.global_place(netlist, &cell_indices, &[])?;
        self.positions_to_placement(netlist, &cell_indices, &x_positions, &y_positions)
    }

    /// Set resolved I/O constraints (signal_name → tile location).
    /// When set, constrained I/Os use physical pin locations as anchors.
    pub fn with_resolved_constraints(
        mut self,
        constraints: HashMap<String, (u32, u32, usize)>,
    ) -> Self {
        self.resolved_io_constraints = constraints;
        self
    }

    /// The nets placement can shorten, as analytical placement takes them:
    /// each net's placed cells, its driver first. Also returns each such
    /// net's index in the netlist.
    fn nets(netlist: &GateNetlist, cell_indices: &HashMap<CellId, usize>) -> (Nets, Vec<usize>) {
        let mut nets = Nets::new(cell_indices.len());
        let mut net_of = Vec::new();
        for (net_index, net) in netlist.nets.iter().enumerate() {
            if !is_routed_net(net, netlist) {
                continue;
            }
            let ends: Vec<End> = net
                .driver
                .iter()
                .chain(net.fanout.iter().map(|(c, _)| c))
                .filter_map(|c| cell_indices.get(c).copied())
                .map(End::at)
                .collect();
            if ends.len() < 2 {
                continue;
            }
            nets.add(ends, 1.0);
            net_of.push(net_index);
        }
        (nets, net_of)
    }

    /// What holds the placement in place: each I/O cell tied to its pin,
    /// and every other cell weakly to the device's middle. Per cell: its
    /// position index, the point and the weight.
    fn ties(
        &self,
        netlist: &GateNetlist,
        cell_indices: &HashMap<CellId, usize>,
    ) -> Vec<(usize, (f64, f64), f64)> {
        let n = cell_indices.len();
        let (width, height) = self.device.grid_size();
        let initial_positions: Vec<(f64, f64)> = vec![(width as f64 / 2.0, height as f64 / 2.0); n];
        let mut ties = Vec::with_capacity(n);
        for cell in &netlist.cells {
            let idx = match cell_indices.get(&cell.id) {
                Some(&i) => i,
                None => continue, // constant cell, not placed
            };

            if is_io_cell(cell) {
                let signal_name = cell.path.split('.').next_back().unwrap_or(&cell.path);
                let signal_name = signal_name
                    .strip_suffix("_ibuf")
                    .or_else(|| signal_name.strip_suffix("_obuf"))
                    .unwrap_or(signal_name);

                let anchor =
                    if let Some(&(tx, ty, _bel)) = self.resolved_io_constraints.get(signal_name) {
                        (tx as f64, ty as f64)
                    } else {
                        self.get_io_anchor(
                            cell.id,
                            netlist,
                            &initial_positions,
                            cell_indices,
                            width,
                            height,
                        )
                    };
                ties.push((idx, anchor, IO_TIE));
            } else {
                ties.push((idx, (width as f64 / 2.0, height as f64 / 2.0), CENTRE_TIE));
            }
        }
        ties
    }

    /// Convert continuous positions to discrete BEL placements
    fn positions_to_placement(
        &self,
        netlist: &GateNetlist,
        cell_indices: &HashMap<CellId, usize>,
        x_positions: &[f64],
        y_positions: &[f64],
    ) -> Result<PlacementResult> {
        let (width, height) = self.device.grid_size();
        let mut result = PlacementResult::new();
        let mut sites = SiteMap::new(self.device).with_fill_limit(self.fill_limit);
        // Flip-flops share a control group only with the same control set
        let sets = super::control_sets::control_sets(netlist);

        for cell in &netlist.cells {
            let idx = match cell_indices.get(&cell.id) {
                Some(&i) => i,
                None => continue, // constant cell, not placed
            };
            let bel_type = super::cell_bel_type(cell);

            let x = x_positions[idx].clamp(0.0, (width - 1) as f64);
            let y = y_positions[idx].clamp(0.0, (height - 1) as f64);

            let (tile_x, tile_y, bel_index) = sites
                .take_nearest(
                    x,
                    y,
                    bel_type,
                    sets.get(&cell.id).copied(),
                    bel_types_compatible,
                )
                .ok_or_else(|| {
                    PlaceRouteError::PlacementFailed(format!(
                        "No valid location for BEL type {:?}",
                        bel_type
                    ))
                })?;

            result.placements.insert(
                cell.id,
                PlacementLoc::new(tile_x, tile_y, bel_index, bel_type),
            );
        }

        Ok(result)
    }

    /// Continuous positions for every cell: a quadratic wirelength solve,
    /// then rounds of spreading the cells over the device and solving again
    /// with each cell pulled towards its spread position
    /// ([`analytic::place`]), until the solve no longer undoes the
    /// spreading. Returns the last spread positions, which the device can
    /// hold.
    fn global_place(
        &self,
        netlist: &GateNetlist,
        cell_indices: &HashMap<CellId, usize>,
        carry_chains: &[CarryChain],
    ) -> Result<(Vec<f64>, Vec<f64>)> {
        let n = cell_indices.len();
        let (width, height) = self.device.grid_size();

        // Cells to spread: everything but I/O, which stays tied to its pins
        let capacity = CapacityMap::new(self.device, self.fill_limit);
        let mut movable: Vec<SpreadCell> = Vec::new();
        for cell in &netlist.cells {
            let Some(&index) = cell_indices.get(&cell.id) else {
                continue;
            };
            if is_io_cell(cell) {
                continue;
            }
            movable.push(SpreadCell {
                index,
                demand: capacity.demand(super::cell_bel_type(cell)),
            });
        }
        let (nets, net_of) = Self::nets(netlist, cell_indices);
        let ties = self.ties(netlist, cell_indices);
        let base_demand: Vec<Demand> = movable.iter().map(|c| c.demand.clone()).collect();
        let mut tiles = Tiles {
            netlist,
            cell_indices,
            delay_model: self.delay_model.as_ref(),
            system: Tiles::system(&nets, &ties),
            pins: net_pins(netlist, cell_indices),
            nets,
            net_of,
            ties,
            capacity,
            inflation: vec![1.0; movable.len()],
            movable,
            base_demand,
            chains: self.chain_shapes(carry_chains, cell_indices),
            // Routability: cells where the routing is over its limit take
            // more room in later rounds, so spreading thins those areas out
            routing: CongestionMap::new(self.device),
            limits: limits(n),
        };
        let start = (vec![width as f64 / 2.0; n], vec![height as f64 / 2.0; n]);
        if tiles.movable.is_empty() {
            let (mut x, mut y) = start;
            tiles.solve(&mut x, &mut y, None);
            return Ok((x, y));
        }
        let placed = analytic::place(&mut tiles, &ROUNDS, start);
        // Every cell that is spread at its spread position; the I/O cells
        // where the last solve left them
        let (mut x, mut y) = placed.wire;
        for cell in &tiles.movable {
            x[cell.index] = placed.spread.0[cell.index];
            y[cell.index] = placed.spread.1[cell.index];
        }
        Ok((x, y))
    }

    /// Each carry chain's cells in chain order, with the device's chain
    /// direction and positions per tile.
    fn chain_shapes(
        &self,
        carry_chains: &[CarryChain],
        cell_indices: &HashMap<CellId, usize>,
    ) -> Vec<ChainShape> {
        // Without a layout, chains run up a column of logic cells (iCE40)
        let (step, per_tile) = match self.device.carry_chain_layout() {
            Some(layout) => (layout.step, layout.slots.len().max(1)),
            None => ((0, 1), CARRY_CELLS_PER_TILE),
        };
        carry_chains
            .iter()
            .map(|chain| ChainShape {
                cells: chain
                    .cells
                    .iter()
                    .filter_map(|c| cell_indices.get(c).copied())
                    .collect(),
                step,
                per_tile,
            })
            .filter(|c| !c.cells.is_empty())
            .collect()
    }

    /// Get I/O anchor position based on connectivity to internal cells.
    ///
    /// Strategy:
    /// 1. For clock/reset nets, place at bottom center (global buffer locations)
    /// 2. For other I/Os, find connected internal cells and compute their center of gravity,
    ///    then project to the nearest perimeter position.
    /// 3. Fall back to even distribution around perimeter for unconnected I/Os.
    fn get_io_anchor(
        &self,
        cell_id: CellId,
        netlist: &GateNetlist,
        cell_positions: &[(f64, f64)],
        cell_indices: &HashMap<CellId, usize>,
        width: u32,
        height: u32,
    ) -> (f64, f64) {
        // Check if this I/O drives or sinks a clock/reset net
        for net in &netlist.nets {
            let connected =
                net.driver == Some(cell_id) || net.fanout.iter().any(|(id, _)| *id == cell_id);
            if connected && net.is_clock {
                return (width as f64 / 2.0, 0.5);
            }
            if connected && net.is_reset {
                return (width as f64 / 2.0 + 1.0, 0.5);
            }
        }

        // Find center of gravity of connected internal cells
        let mut cx = 0.0f64;
        let mut cy = 0.0f64;
        let mut count = 0u32;

        for net in &netlist.nets {
            let io_connected =
                net.driver == Some(cell_id) || net.fanout.iter().any(|(id, _)| *id == cell_id);
            if !io_connected {
                continue;
            }

            // Collect positions of all connected cells (excluding self)
            if let Some(driver) = net.driver {
                if driver != cell_id {
                    if let Some(&idx) = cell_indices.get(&driver) {
                        cx += cell_positions[idx].0;
                        cy += cell_positions[idx].1;
                        count += 1;
                    }
                }
            }
            for (sink_id, _) in &net.fanout {
                if *sink_id != cell_id {
                    if let Some(&idx) = cell_indices.get(sink_id) {
                        cx += cell_positions[idx].0;
                        cy += cell_positions[idx].1;
                        count += 1;
                    }
                }
            }
        }

        if count > 0 {
            cx /= count as f64;
            cy /= count as f64;

            // Project center of gravity to nearest perimeter position
            let w = width as f64;
            let h = height as f64;

            // Distance to each edge
            let d_left = cx;
            let d_right = w - 1.0 - cx;
            let d_bottom = cy;
            let d_top = h - 1.0 - cy;
            let min_d = d_left.min(d_right).min(d_bottom).min(d_top);

            if min_d == d_left {
                (0.5, cy.clamp(0.5, h - 1.5))
            } else if min_d == d_right {
                (w - 1.5, cy.clamp(0.5, h - 1.5))
            } else if min_d == d_bottom {
                (cx.clamp(0.5, w - 1.5), 0.5)
            } else {
                (cx.clamp(0.5, w - 1.5), h - 1.5)
            }
        } else {
            // No connected internal cells — distribute evenly around perimeter
            let path = &netlist
                .cells
                .iter()
                .find(|c| c.id == cell_id)
                .map(|c| c.path.as_str())
                .unwrap_or("");
            let hash = path.bytes().fold(0u64, |acc, b| acc.wrapping_add(b as u64));
            let perimeter = 2 * (width + height) as u64;
            let pos = hash % perimeter;
            let w = width as u64;
            let h = height as u64;

            if pos < w {
                (pos as f64, 0.5) // Bottom
            } else if pos < w + h {
                ((width - 1) as f64 - 0.5, (pos - w) as f64) // Right
            } else if pos < 2 * w + h {
                ((2 * w + h - pos) as f64, (height - 1) as f64 - 0.5) // Top
            } else {
                (0.5, (2 * w + 2 * h - pos) as f64) // Left
            }
        }
    }
}
