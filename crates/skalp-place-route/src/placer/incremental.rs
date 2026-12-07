//! Placing a netlist again after a small change, keeping the placement it
//! had.
//!
//! A flow that changes a placed and routed netlist a little (a few cells
//! added or removed) and then places it again would otherwise start over:
//! every cell moves, every route changes, and with them every delay the
//! change was meant to fix. Here each cell the earlier placement holds (found
//! by its path) keeps its BEL, and each new cell goes to the free BEL
//! nearest the cells it connects to.

use super::congestion::CongestionMap;
use super::control_sets::control_sets;
use super::sites::{bel_types_compatible, SiteMap};
use super::{cell_bel_type, is_constant_cell, PlacementLoc, PlacementResult, Placer};
use crate::collections::{HashMap, HashSet, HashSetExt};
use crate::device::{BelType, CarrySlot, Device, TileType};
use crate::packing::CarryChain;
use skalp_lir::gate_netlist::{CellId, GateNetlist};

/// What [`Placer::place_around`] did
#[derive(Debug, Clone, Default)]
pub struct PlacedAround {
    /// The placement
    pub placement: PlacementResult,
    /// Cells that kept their BEL
    pub kept: usize,
    /// Cells placed beside the cells they connect to
    pub added: usize,
    /// Those cells
    pub added_cells: Vec<CellId>,
}

/// A new cell goes to the nearest tile within [`NEW_CELL_RADIUS`] tiles of
/// where it belongs that holds under this share of its BELs of the type, and
/// only failing that to the nearest free BEL. Placing 1,400 cells added to a
/// placed 72K-cell design each at the nearest free BEL filled the full
/// tiles around their neighbours, and routing stalled at 500 shared wires
/// there
const NEW_CELL_FILL: f64 = 0.75;
const NEW_CELL_RADIUS: u32 = 6;

/// Added cells are moved again when they raise the placement's routing
/// overflow by more than this share of what the kept cells alone have. A
/// matched delay's few buffers beside their chain add next to nothing and
/// stay where they are; a 2,000-cell block grown out of its few
/// connections into the free BELs of the busiest part of a 72K-cell
/// design took the overflow from 1,100 to 4,300, and routing stalled at
/// 260 shared wires there.
const ADDED_OVERFLOW_GROWTH: f64 = 0.1;

/// Whether cells that took the routing overflow from `kept` to `with_added`
/// are to be moved to where routing has room
/// ([`ADDED_OVERFLOW_GROWTH`])
fn crowds(kept: f64, with_added: f64) -> bool {
    with_added > kept * (1.0 + ADDED_OVERFLOW_GROWTH)
}

impl<D: Device + Clone> Placer<D> {
    /// Place `netlist` keeping the BEL each of its cells had in `previous`
    /// (a placement by cell path), and putting each cell `previous` lacks
    /// next to the cells it connects to; a cell whose earlier BEL no longer
    /// suits it is placed as a new one. `None` when that cannot be done: a
    /// new cell is not plain logic (a LUT or flip-flop: hard blocks, carry
    /// chains and RAM need the full placer), or no BEL is free nearby. The
    /// caller then places from scratch.
    pub fn place_around(
        &self,
        netlist: &GateNetlist,
        previous: &HashMap<String, PlacementLoc>,
    ) -> Option<PlacedAround> {
        self.place_around_with_chains(netlist, previous, &[])
    }

    /// [`place_around_with_chains`](Self::place_around_with_chains), and
    /// when the cells it adds crowd the routing where their neighbours are
    /// ([`ADDED_OVERFLOW_GROWTH`]), [`spread_added`](Self::spread_added)
    pub fn place_around_with_room(
        &self,
        netlist: &GateNetlist,
        previous: &HashMap<String, PlacementLoc>,
        chains: &[CarryChain],
    ) -> crate::error::Result<Option<PlacedAround>> {
        match self.place_around_avoiding(netlist, previous, chains, None) {
            Some(around) => self
                .spread_added(netlist, previous, around, chains)
                .map(Some),
            None => Ok(None),
        }
    }

    /// [`place_around`](Self::place_around), where `chains` are the
    /// netlist's carry chains: a chain all of whose cells are new is placed
    /// whole, on the nearest free run of carry positions to the placed cells
    /// it connects to (a chain only some of whose cells are new is not: the
    /// caller places from scratch)
    pub fn place_around_with_chains(
        &self,
        netlist: &GateNetlist,
        previous: &HashMap<String, PlacementLoc>,
        chains: &[CarryChain],
    ) -> Option<PlacedAround> {
        self.place_around_avoiding(netlist, previous, chains, None)
    }

    /// [`place_around_with_chains`](Self::place_around_with_chains), with
    /// each new LUT or flip-flop in the nearest tile where `busy` (the
    /// routing demand of the kept cells) has room, however far that is
    /// from the cells it connects to
    fn place_around_avoiding(
        &self,
        netlist: &GateNetlist,
        previous: &HashMap<String, PlacementLoc>,
        chains: &[CarryChain],
        busy: Option<&CongestionMap>,
    ) -> Option<PlacedAround> {
        // Cells placed again for routing room are many and are annealed
        // only locally afterwards, so each starts where its wires are
        // shortest
        let among_all = busy.is_some();
        let sets = control_sets(netlist);
        let fill_limit = self.fill_limit(netlist);
        let mut sites = SiteMap::new(&self.device).with_fill_limit(fill_limit);
        // A carry cell also uses its slot's LUTs, which the site map does
        // not know of
        let carry_luts: HashMap<usize, Vec<usize>> = self
            .device
            .carry_chain_layout()
            .map(|layout| {
                layout
                    .slots
                    .into_iter()
                    .map(|s| (s.carry_bel, s.lut_bels))
                    .collect()
            })
            .unwrap_or_default();
        let mut placement = PlacementResult::new();
        let mut new_cells = Vec::new();
        let mut seen_paths: HashSet<&str> = HashSet::new();
        let mut moved = 0usize;
        for cell in &netlist.cells {
            if is_constant_cell(&cell.cell_type) {
                continue;
            }
            // Two cells with one path cannot both be the earlier one
            let earlier = seen_paths
                .insert(cell.path.as_str())
                .then(|| previous.get(&cell.path))
                .flatten();
            match earlier {
                Some(loc) => {
                    let set = sets.get(&cell.id).copied();
                    let fits = bel_types_compatible(loc.bel_type, cell_bel_type(cell));
                    if !fits || !sites.retake(loc.tile_x, loc.tile_y, loc.bel_index, set) {
                        // A changed design can give a name to another kind
                        // of cell (synthesis numbers its gates afresh), or
                        // to one whose control set no longer suits the
                        // slice: it is placed as a new cell
                        log::debug!(
                            "placer: '{}' cannot keep its BEL {:?} ({}); placing it anew",
                            cell.path,
                            loc,
                            if !fits {
                                format!("now a {:?} cell", cell_bel_type(cell))
                            } else if sites.is_taken(loc.tile_x, loc.tile_y, loc.bel_index) {
                                let holders: Vec<String> = placement
                                    .placements
                                    .iter()
                                    .filter(|(_, l)| l.coords() == loc.coords())
                                    .map(|(c, l)| {
                                        format!(
                                            "{} at {}",
                                            netlist.cells[c.0 as usize].path, l.bel_index
                                        )
                                    })
                                    .collect();
                                format!("taken; the tile holds {}", holders.join(", "))
                            } else {
                                "its control set differs".to_string()
                            }
                        );
                        moved += 1;
                        new_cells.push(cell.id);
                        continue;
                    }
                    if loc.bel_type == BelType::Carry {
                        for &lut in carry_luts.get(&loc.bel_index).into_iter().flatten() {
                            sites.take(loc.tile_x, loc.tile_y, lut, None);
                        }
                    }
                    placement.placements.insert(cell.id, *loc);
                }
                None => new_cells.push(cell.id),
            }
        }
        let kept = placement.placements.len();
        if moved > 0 {
            log::info!("placer: {moved} cells could not keep their BELs and are placed anew");
        }
        // The chain each carry cell is in
        let chain_of: HashMap<CellId, usize> = chains
            .iter()
            .enumerate()
            .flat_map(|(i, c)| c.cells.iter().map(move |&id| (id, i)))
            .collect();
        let new_set: HashSet<CellId> = new_cells.iter().copied().collect();
        // Place the new cells nearest the ones they connect to, those next
        // to placed cells first (a new chain grows out from its placed end)
        let mut pending: Vec<CellId> = new_cells;
        // Where cells connected to nothing placed go, once nothing else can
        // be placed: beside the new cells placed so far
        let mut fallback: Option<(f64, f64)> = None;
        while !pending.is_empty() {
            let before = pending.len();
            let mut still = Vec::new();
            for id in pending {
                if placement.placements.contains_key(&id) {
                    // Placed with its carry chain
                    continue;
                }
                let cell = &netlist.cells[id.0 as usize];
                let required = cell_bel_type(cell);
                if required == BelType::Carry {
                    let Some(chain) = chain_of.get(&id).map(|&i| &chains[i]) else {
                        log::info!(
                            "placer: new carry cell '{}' is in no chain; placing from scratch",
                            cell.path
                        );
                        return None;
                    };
                    if !chain.cells.iter().all(|c| new_set.contains(c)) {
                        log::info!(
                            "placer: carry chain of '{}' is partly new; placing from scratch",
                            cell.path
                        );
                        return None;
                    }
                    let centres: Vec<(f64, f64)> = chain
                        .cells
                        .iter()
                        .filter_map(|&c| self.neighbours_centre(netlist, &placement, c, among_all))
                        .collect();
                    let centres = match (centres.is_empty(), fallback) {
                        (false, _) => centres,
                        (true, Some(f)) => vec![f],
                        (true, None) => {
                            still.push(id);
                            continue;
                        }
                    };
                    let n = centres.len() as f64;
                    let centre = (
                        centres.iter().map(|c| c.0).sum::<f64>() / n,
                        centres.iter().map(|c| c.1).sum::<f64>() / n,
                    );
                    let run = self.free_carry_run(&sites, centre, chain.cells.len())?;
                    for (&cid, (x, y, slot)) in chain.cells.iter().zip(run) {
                        let set = sets.get(&cid).copied();
                        if !sites.take(x, y, slot.carry_bel, set) {
                            return None;
                        }
                        for &lut in &slot.lut_bels {
                            sites.take(x, y, lut, None);
                        }
                        placement
                            .placements
                            .insert(cid, PlacementLoc::new(x, y, slot.carry_bel, BelType::Carry));
                    }
                    continue;
                }
                if !matches!(
                    required,
                    BelType::Lut4
                        | BelType::WideLut
                        | BelType::Dff
                        | BelType::DffE
                        | BelType::DffSr
                        | BelType::DffSrE
                ) {
                    log::info!(
                        "placer: new cell '{}' needs a {:?} BEL; placing from scratch",
                        cell.path,
                        required
                    );
                    return None;
                }
                let Some((x, y)) = self
                    .neighbours_centre(netlist, &placement, id, among_all)
                    .or(fallback)
                else {
                    still.push(id);
                    continue;
                };
                let set = sets.get(&id).copied();
                let with_room = busy.and_then(|busy| {
                    sites.take_nearest_where(
                        x,
                        y,
                        required,
                        set,
                        bel_types_compatible,
                        NEW_CELL_FILL,
                        |tx, ty| busy.pressure(tx as f64, ty as f64) < 1.0,
                    )
                });
                let (tx, ty, bel) = match with_room {
                    Some(found) => found,
                    None => sites.take_nearest_spread(
                        x,
                        y,
                        required,
                        set,
                        bel_types_compatible,
                        NEW_CELL_FILL,
                        NEW_CELL_RADIUS,
                    )?,
                };
                let bel_type = self
                    .device
                    .tile_at(tx, ty)
                    .and_then(|t| t.bels().get(bel).map(|b| b.bel_type))
                    .unwrap_or(required);
                placement
                    .placements
                    .insert(id, PlacementLoc::new(tx, ty, bel, bel_type));
            }
            if still.len() == before {
                // Connected to nothing placed (only to constants, or to each
                // other): beside the other new cells, or where the design is
                // when there are none
                let around: Vec<(u32, u32)> = placement
                    .placements
                    .iter()
                    .filter(|(c, _)| new_set.contains(c))
                    .map(|(_, l)| l.coords())
                    .collect();
                let around = if around.is_empty() {
                    placement.placements.values().map(|l| l.coords()).collect()
                } else {
                    around
                };
                if fallback.is_some() || around.is_empty() {
                    log::info!(
                        "placer: {} new cells connect to no placed cell; placing from scratch",
                        still.len()
                    );
                    return None;
                }
                let n = around.len() as f64;
                fallback = Some((
                    around.iter().map(|l| l.0 as f64).sum::<f64>() / n,
                    around.iter().map(|l| l.1 as f64).sum::<f64>() / n,
                ));
                log::info!(
                    "placer: {} new cells connect to no placed cell (first '{}'); placing them beside the other new cells",
                    still.len(),
                    netlist.cells[still[0].0 as usize].path
                );
            }
            pending = still;
        }
        let added = placement.placements.len() - kept;
        let mut added_cells: Vec<CellId> = placement
            .placements
            .keys()
            .copied()
            .filter(|c| new_set.contains(c))
            .collect();
        added_cells.sort_unstable_by_key(|c| c.0);
        Self::check_control_sets(&self.device, &placement, netlist).ok()?;
        placement.wirelength = self.calculate_wirelength(&placement, netlist);
        placement.utilization = self.calculate_utilization(&placement);
        placement.cost = self.calculate_cost(&placement, netlist);
        Some(PlacedAround {
            placement,
            kept,
            added,
            added_cells,
        })
    }

    /// Move the cells [`place_around`](Self::place_around) added to where
    /// the routing has room for them, when beside their neighbours it has
    /// not: when they raise the placement's routing overflow
    /// ([`CongestionMap::total`]) by more than [`ADDED_OVERFLOW_GROWTH`].
    /// They are placed again, each in the nearest tile where the kept
    /// cells leave the routing room, and then annealed as a full placement
    /// is, by wirelength, timing and routing demand, with every kept cell
    /// where it was. A few cells added where there is room are left as
    /// placed.
    pub fn spread_added(
        &self,
        netlist: &GateNetlist,
        previous: &HashMap<String, PlacementLoc>,
        mut around: PlacedAround,
        chains: &[CarryChain],
    ) -> crate::error::Result<PlacedAround> {
        if around.added_cells.is_empty() {
            return Ok(around);
        }
        let Some(overflow) = self.added_overflow(netlist, &around) else {
            return Ok(around);
        };
        let (kept, with_added) = overflow;
        if !crowds(kept, with_added) {
            return Ok(around);
        }
        if let Some(again) = self
            .kept_demand(netlist, &around)
            .and_then(|busy| self.place_around_avoiding(netlist, previous, chains, Some(&busy)))
        {
            around = again;
        }
        let added: HashSet<CellId> = around.added_cells.iter().copied().collect();
        // Carry chains move whole or not at all, and a cell held to a
        // region stays in it: neither is moved here
        let mut fixed: HashSet<CellId> = around
            .placement
            .placements
            .keys()
            .copied()
            .filter(|c| !added.contains(c))
            .collect();
        fixed.extend(self.cell_regions(netlist)?.into_keys());
        let timing_weight = if matches!(
            self.config.algorithm,
            super::PlacementAlgorithm::AnalyticalTimingDriven
        ) {
            self.config.timing_weight
        } else {
            0.0
        };
        let annealer = super::annealing::SimulatedAnnealing::new_timing_driven(
            &self.device,
            self.config.initial_temperature * 0.5,
            self.config.cooling_rate,
            self.config.max_iterations / 2,
            timing_weight,
        )
        .with_refinement(true)
        .with_quick_cooling(self.config.quick_annealing)
        .with_seed(self.config.seed)
        .with_fill_limit(self.fill_limit(netlist))
        .with_delay_model(self.delay_model())
        .with_carry_chains(chains.to_vec())
        .with_fixed_cells(fixed);
        let start = std::time::Instant::now();
        around.placement = annealer.optimize(around.placement, netlist)?;
        Self::check_control_sets(&self.device, &around.placement, netlist)?;
        let after = self
            .added_overflow(netlist, &around)
            .map_or(f64::NAN, |(_, with_added)| with_added);
        log::info!(
            "placer: the {} added cells raised the routing overflow from {kept:.0} to \
             {with_added:.0} beside their neighbours; moved to where routing has room in \
             {:.1} s, it is {after:.0}",
            around.added,
            start.elapsed().as_secs_f64()
        );
        around.placement.wirelength = self.calculate_wirelength(&around.placement, netlist);
        around.placement.utilization = self.calculate_utilization(&around.placement);
        around.placement.cost = self.calculate_cost(&around.placement, netlist);
        Ok(around)
    }

    /// The routing overflow of the kept cells alone, and with the added
    /// cells (`None` on a device with no routing capacities)
    fn added_overflow(&self, netlist: &GateNetlist, around: &PlacedAround) -> Option<(f64, f64)> {
        let mut map = CongestionMap::new(&self.device)?;
        map.build(netlist, &around.placement);
        let with_added = map.total();
        Some((self.kept_demand(netlist, around)?.total(), with_added))
    }

    /// The routing demand of the kept cells alone
    fn kept_demand(&self, netlist: &GateNetlist, around: &PlacedAround) -> Option<CongestionMap> {
        let mut kept = around.placement.clone();
        for cell in &around.added_cells {
            kept.placements.remove(cell);
        }
        let mut map = CongestionMap::new(&self.device)?;
        map.build(netlist, &kept);
        Some(map)
    }

    /// The free run of `n` carry positions (in chain order, tile by tile
    /// along the chain's step) whose start is nearest `centre`, with each
    /// position's carry BEL and LUTs free
    fn free_carry_run(
        &self,
        sites: &SiteMap,
        centre: (f64, f64),
        n: usize,
    ) -> Option<Vec<(u32, u32, CarrySlot)>> {
        let layout = self.device.carry_chain_layout()?;
        let slots = layout.slots.len();
        if slots == 0 {
            return None;
        }
        let (width, height) = self.device.grid_size();
        let max_bel = layout
            .slots
            .iter()
            .flat_map(|s| std::iter::once(s.carry_bel).chain(s.lut_bels.iter().copied()))
            .max()
            .unwrap_or(0);
        let advance = |x: u32, y: u32, slot: usize, i: usize| -> Option<(u32, u32, usize)> {
            let p = slot + i;
            let tiles = (p / slots) as i64;
            let nx = x as i64 + layout.step.0 as i64 * tiles;
            let ny = y as i64 + layout.step.1 as i64 * tiles;
            (nx >= 0 && ny >= 0 && nx < width as i64 && ny < height as i64).then_some((
                nx as u32,
                ny as u32,
                p % slots,
            ))
        };
        let free = |x: u32, y: u32, slot: usize| -> bool {
            let Some(tile) = self.device.tile_at(x, y) else {
                return false;
            };
            if tile.tile_type() != TileType::Logic || tile.bels().len() <= max_bel {
                return false;
            }
            let s = &layout.slots[slot];
            !sites.is_taken(x, y, s.carry_bel)
                && s.lut_bels.iter().all(|&l| !sites.is_taken(x, y, l))
        };
        let (tx, ty) = (centre.0.round() as i64, centre.1.round() as i64);
        for r in 0..=(width.max(height) as i64) {
            for dy in -r..=r {
                for dx in -r..=r {
                    if dx.abs() != r && dy.abs() != r {
                        continue;
                    }
                    let (x, y) = (tx + dx, ty + dy);
                    if x < 0 || y < 0 || x >= width as i64 || y >= height as i64 {
                        continue;
                    }
                    for slot in 0..slots {
                        let run: Option<Vec<_>> = (0..n)
                            .map(|i| {
                                advance(x as u32, y as u32, slot, i)
                                    .filter(|&(px, py, ps)| free(px, py, ps))
                                    .map(|(px, py, ps)| (px, py, layout.slots[ps].clone()))
                            })
                            .collect();
                        if run.is_some() {
                            return run;
                        }
                    }
                }
            }
        }
        None
    }

    /// The mean tile of the placed cells cell `id` connects to (its
    /// inputs' drivers first; its outputs' loads when no driver is placed),
    /// or with `among_all` the middle tile of its drivers and loads together
    fn neighbours_centre(
        &self,
        netlist: &GateNetlist,
        placement: &PlacementResult,
        id: CellId,
        among_all: bool,
    ) -> Option<(f64, f64)> {
        let cell = &netlist.cells[id.0 as usize];
        let mean = |locs: Vec<(u32, u32)>| {
            (!locs.is_empty()).then(|| {
                let n = locs.len() as f64;
                (
                    locs.iter().map(|l| l.0 as f64).sum::<f64>() / n,
                    locs.iter().map(|l| l.1 as f64).sum::<f64>() / n,
                )
            })
        };
        let placed_cell = |c: CellId| {
            let other = netlist.get_cell(c)?;
            if is_constant_cell(&other.cell_type) {
                return None;
            }
            placement.get(c).map(PlacementLoc::coords)
        };
        // A copy of a placed cell goes next to it
        if let Some(near) = cell
            .parameters
            .get(skalp_lir::gate_netlist::PLACE_NEAR_PARAM)
            .and_then(|path| netlist.cells.iter().find(|c| &c.path == path))
            .and_then(|c| placement.get(c.id))
        {
            let (x, y) = near.coords();
            return Some((x as f64, y as f64));
        }
        let drivers: Vec<(u32, u32)> = cell
            .inputs
            .iter()
            .filter_map(|&net| netlist.nets.get(netlist.resolve_alias(net).0 as usize))
            .filter_map(|net| net.driver.and_then(placed_cell))
            .collect();
        let loads = || -> Vec<(u32, u32)> {
            cell.outputs
                .iter()
                .filter_map(|&net| netlist.nets.get(net.0 as usize))
                .flat_map(|net| net.fanout.iter().filter_map(|&(c, _)| placed_cell(c)))
                .collect()
        };
        if among_all {
            // The tile that leaves the least wire to every placed cell it
            // connects to: the middle one along each axis. One far driver
            // does not pull a cell away from its many loads
            let mut all = drivers;
            all.extend(loads());
            return middle(all);
        }
        mean(drivers).or_else(|| mean(loads()))
    }
}

/// The middle tile of `tiles` along each axis (the mean of the two middle
/// ones of an even number), which leaves the least wire to all of them
fn middle(tiles: Vec<(u32, u32)>) -> Option<(f64, f64)> {
    if tiles.is_empty() {
        return None;
    }
    let along = |mut v: Vec<u32>| {
        v.sort_unstable();
        let n = v.len();
        (v[(n - 1) / 2] as f64 + v[n / 2] as f64) / 2.0
    };
    Some((
        along(tiles.iter().map(|t| t.0).collect()),
        along(tiles.iter().map(|t| t.1).collect()),
    ))
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::collections::HashMapExt;
    use crate::device::ice40::{Ice40Device, Ice40Variant};
    use crate::placer::PlacerConfig;
    use skalp_lir::gate_netlist::{Cell, GateNet, GateNetId};

    #[test]
    fn the_middle_of_many_loads_is_not_pulled_by_one_far_driver() {
        assert_eq!(middle(vec![]), None);
        assert_eq!(middle(vec![(4, 9)]), Some((4.0, 9.0)));
        assert_eq!(middle(vec![(2, 2), (4, 8)]), Some((3.0, 5.0)));
        let mut tiles = vec![(100, 50)];
        tiles.extend((0..5).map(|i| (10 + i, 20)));
        assert_eq!(middle(tiles), Some((12.5, 20.0)));
    }

    /// A chain of `n` LUTs from net `a`, named `top.c<i>`
    fn chain(n: usize) -> GateNetlist {
        let mut netlist = GateNetlist::new("chain".to_string(), "ice40".to_string());
        let mut net = netlist.add_net(GateNet::new(GateNetId(0), "a".into()));
        for i in 0..n {
            net = add_lut(&mut netlist, &format!("top.c{i}"), net);
        }
        netlist
    }

    fn add_lut(netlist: &mut GateNetlist, path: &str, input: GateNetId) -> GateNetId {
        let out = netlist.add_net(GateNet::new(GateNetId(0), format!("{path}_o")));
        netlist.add_cell(Cell::new_comb(
            CellId(0),
            "SB_LUT4".to_string(),
            "ice40".to_string(),
            0.0,
            path.to_string(),
            vec![input],
            vec![out],
        ));
        netlist.rebuild_net_connectivity();
        out
    }

    fn by_path(
        netlist: &GateNetlist,
        placement: &PlacementResult,
    ) -> HashMap<String, PlacementLoc> {
        netlist
            .cells
            .iter()
            .filter_map(|c| Some((c.path.clone(), *placement.get(c.id)?)))
            .collect()
    }

    /// Cells keep their BELs; a cell added at the end of a chain goes next
    /// to the cell driving it; a removed cell's BEL is free again
    #[test]
    fn placing_around_keeps_cells_and_puts_new_ones_beside_their_driver() {
        let device = Ice40Device::new(Ice40Variant::Hx1k);
        let mut netlist = chain(40);
        let mut placer = Placer::new(PlacerConfig::default(), device.clone());
        let first = placer.place(&netlist).expect("place");
        let previous = by_path(&netlist, &first);

        let last = netlist.cells.last().unwrap().outputs[0];
        add_lut(&mut netlist, "top.extra", last);
        let around = placer
            .place_around(&netlist, &previous)
            .expect("place around");
        assert_eq!((around.kept, around.added), (40, 1));
        let again = by_path(&netlist, &around.placement);
        for (path, loc) in &previous {
            assert_eq!(again[path], *loc, "{path} moved");
        }
        let extra = again["top.extra"];
        let driver = previous["top.c39"];
        let distance = extra.tile_x.abs_diff(driver.tile_x) + extra.tile_y.abs_diff(driver.tile_y);
        assert!(
            distance <= 1,
            "new cell {extra:?} far from its driver {driver:?}"
        );
        assert!(
            again.values().filter(|l| **l == extra).count() == 1,
            "new cell shares a BEL"
        );
    }

    /// Added cells are moved again only when they add to the routing
    /// overflow by more than a little
    #[test]
    fn only_cells_that_add_overflow_are_moved_again() {
        assert!(crowds(1100.0, 4300.0));
        assert!(crowds(0.0, 5.0));
        assert!(!crowds(1100.0, 1150.0));
        assert!(!crowds(0.0, 0.0));
        assert!(!crowds(1100.0, 1000.0));
    }

    /// A cell added where the routing has room stays where it was placed
    #[test]
    fn an_added_cell_with_room_stays_beside_its_driver() {
        let device = Ice40Device::new(Ice40Variant::Hx1k);
        let mut netlist = chain(40);
        let mut placer = Placer::new(PlacerConfig::default(), device.clone());
        let first = placer.place(&netlist).expect("place");
        let previous = by_path(&netlist, &first);
        let last = netlist.cells.last().unwrap().outputs[0];
        add_lut(&mut netlist, "top.extra", last);
        let around = placer
            .place_around(&netlist, &previous)
            .expect("place around");
        assert_eq!(around.added_cells.len(), 1);
        let placed = by_path(&netlist, &around.placement);
        let spread = placer
            .spread_added(&netlist, &previous, around, &[])
            .expect("spread the added cell");
        assert_eq!(by_path(&netlist, &spread.placement), placed);
    }

    /// A cell placed again for routing room goes to the nearest tile whose
    /// routing the kept cells leave room in, not beside its driver
    #[test]
    fn a_cell_added_where_routing_is_full_goes_where_it_has_room() {
        let device = Ice40Device::new(Ice40Variant::Hx8k);
        let mut netlist = chain(40);
        let mut placer = Placer::new(PlacerConfig::default(), device.clone());
        let first = placer.place(&netlist).expect("place");
        let previous = by_path(&netlist, &first);
        let last = netlist.cells.last().unwrap().outputs[0];
        add_lut(&mut netlist, "top.extra", last);
        // Hardly any routing anywhere: every bin a kept net crosses is
        // full, and so are the blocks of bins around it
        let mut busy = CongestionMap::uniform(&device, 1e-9);
        busy.build(&netlist, &first);
        let driver = previous["top.c39"];
        assert!(busy.pressure(driver.tile_x as f64, driver.tile_y as f64) >= 1.0);

        let around = placer
            .place_around_avoiding(&netlist, &previous, &[], Some(&busy))
            .expect("place around");
        assert_eq!(around.kept, 40);
        assert_eq!(around.added_cells.len(), 1);
        let extra = by_path(&netlist, &around.placement)["top.extra"];
        assert!(busy.pressure(extra.tile_x as f64, extra.tile_y as f64) < 1.0);
        // The kept cells are where they were
        for (path, loc) in &previous {
            assert_eq!(by_path(&netlist, &around.placement)[path], *loc);
        }
    }

    /// A new cell connected to no placed cell (only to other new ones, or
    /// to nothing) goes beside the new cells placed so far rather than
    /// sending the caller back to the full placer; a copy of a placed cell
    /// goes next to the cell it names
    #[test]
    fn placing_around_places_unconnected_new_cells_and_copies() {
        let device = Ice40Device::new(Ice40Variant::Hx1k);
        let mut netlist = chain(40);
        let mut placer = Placer::new(PlacerConfig::default(), device.clone());
        let first = placer.place(&netlist).expect("place");
        let previous = by_path(&netlist, &first);

        // A new cell beside its placed driver, and an island of two new
        // cells driven by nothing
        let last = netlist.cells.last().unwrap().outputs[0];
        add_lut(&mut netlist, "top.extra", last);
        let free = netlist.add_net(GateNet::new(GateNetId(0), "free".into()));
        let island = add_lut(&mut netlist, "top.island0", free);
        add_lut(&mut netlist, "top.island1", island);
        // A copy of the chain's first cell, driven by nothing either
        let copy_in = netlist.add_net(GateNet::new(GateNetId(0), "copy_in".into()));
        add_lut(&mut netlist, "top.copy", copy_in);
        let copy = netlist.cells.len() - 1;
        netlist.cells[copy].parameters.insert(
            skalp_lir::gate_netlist::PLACE_NEAR_PARAM.to_string(),
            "top.c0".to_string(),
        );
        let around = placer
            .place_around(&netlist, &previous)
            .expect("place around");
        assert_eq!((around.kept, around.added), (40, 4));
        let again = by_path(&netlist, &around.placement);
        let distance = |a: PlacementLoc, b: PlacementLoc| {
            a.tile_x.abs_diff(b.tile_x) + a.tile_y.abs_diff(b.tile_y)
        };
        assert!(distance(again["top.copy"], previous["top.c0"]) <= 1);
        // The island goes beside the middle of the new cells placed before
        // it, wherever the first placement left their neighbours
        let (extra, copy) = (again["top.extra"], again["top.copy"]);
        let middle = (
            (extra.tile_x + copy.tile_x) as f64 / 2.0,
            (extra.tile_y + copy.tile_y) as f64 / 2.0,
        );
        let island = again["top.island0"];
        let from_middle =
            (island.tile_x as f64 - middle.0).abs() + (island.tile_y as f64 - middle.1).abs();
        assert!(from_middle <= 2.0, "{island:?} from {middle:?}");
        assert!(distance(again["top.island1"], again["top.island0"]) <= 2);
    }

    /// A new cell that needs a block the incremental placement does not
    /// handle sends the caller back to the full placer
    #[test]
    fn placing_around_refuses_what_it_cannot_place() {
        let device = Ice40Device::new(Ice40Variant::Hx1k);
        let netlist = chain(4);
        let mut placer = Placer::new(PlacerConfig::default(), device.clone());
        let first = placer.place(&netlist).expect("place");
        let previous = by_path(&netlist, &first);

        let mut with_ram = netlist.clone();
        let out = with_ram.add_net(GateNet::new(GateNetId(0), "r".into()));
        let input = with_ram.cells[3].outputs[0];
        with_ram.add_cell(Cell::new_comb(
            CellId(0),
            "SB_RAM40_4K".to_string(),
            "ice40".to_string(),
            0.0,
            "top.ram".to_string(),
            vec![input],
            vec![out],
        ));
        with_ram.rebuild_net_connectivity();
        assert!(placer.place_around(&with_ram, &previous).is_none());
    }

    /// A cell whose earlier BEL it cannot have again (another cell of the
    /// earlier placement holds it, as when a changed design numbered its
    /// gates afresh) is placed as a new cell; the others keep theirs
    #[test]
    fn placing_around_places_a_cell_that_lost_its_bel_anew() {
        let device = Ice40Device::new(Ice40Variant::Hx1k);
        let netlist = chain(4);
        let mut placer = Placer::new(PlacerConfig::default(), device.clone());
        let first = placer.place(&netlist).expect("place");
        let mut previous = by_path(&netlist, &first);
        let shared = previous["top.c0"];
        previous.insert("top.c1".to_string(), shared);

        let around = placer
            .place_around(&netlist, &previous)
            .expect("place around");
        assert_eq!((around.kept, around.added), (3, 1));
        let again = by_path(&netlist, &around.placement);
        assert_eq!(again["top.c0"], shared);
        assert_ne!(again["top.c1"], shared);
        for path in ["top.c2", "top.c3"] {
            assert_eq!(again[path], previous[path], "{path} moved");
        }
    }

    /// A kept carry cell keeps its slot's LUTs: new LUTs go elsewhere
    #[test]
    fn placing_around_leaves_a_carry_cells_luts_alone() {
        use crate::device::nexus::{NexusDevice, NexusVariant};
        use crate::device::TileType;
        let device = NexusDevice::new(NexusVariant::Lfcpnx100);
        let layout = device.carry_chain_layout().expect("carry layout");
        let (width, height) = device.grid_size();
        let (x, y) = (0..height)
            .flat_map(|y| (0..width).map(move |x| (x, y)))
            .find(|&(x, y)| {
                device
                    .tile_at(x, y)
                    .is_some_and(|t| t.tile_type() == TileType::Logic && !t.bels().is_empty())
            })
            .expect("a logic tile");
        let slot = &layout.slots[0];

        let mut netlist = GateNetlist::new("carry".to_string(), "nexus".to_string());
        let a = netlist.add_net(GateNet::new(GateNetId(0), "a".into()));
        let s0 = netlist.add_net(GateNet::new(GateNetId(0), "s0".into()));
        let mut carry = Cell::new_comb(
            CellId(0),
            "CCU2".to_string(),
            "nexus".to_string(),
            0.0,
            "top.carry".to_string(),
            vec![a],
            vec![s0],
        );
        carry.function = Some(skalp_lir::CellFunction::Ccu2);
        netlist.add_cell(carry);
        netlist.rebuild_net_connectivity();
        for i in 0..8 {
            add_lut(&mut netlist, &format!("top.l{i}"), s0);
        }
        let mut previous = HashMap::new();
        previous.insert(
            "top.carry".to_string(),
            PlacementLoc::new(x, y, slot.carry_bel, BelType::Carry),
        );
        let placer = Placer::new(PlacerConfig::default(), device.clone());
        let around = placer
            .place_around(&netlist, &previous)
            .expect("place around");
        assert_eq!((around.kept, around.added), (1, 8));
        for cell in netlist.cells.iter().filter(|c| c.path.starts_with("top.l")) {
            let loc = around.placement.get(cell.id).unwrap();
            assert!(
                !(loc.coords() == (x, y) && slot.lut_bels.contains(&loc.bel_index)),
                "{} took a LUT of the carry cell's slot",
                cell.path
            );
        }
    }

    /// A new carry chain is placed whole, on consecutive carry positions
    /// near the placed cell it connects to, clear of the kept cells
    #[test]
    fn placing_around_places_a_new_carry_chain_whole() {
        use crate::device::nexus::{NexusDevice, NexusVariant};
        let device = NexusDevice::new(NexusVariant::Lfcpnx100);
        let layout = device.carry_chain_layout().expect("carry layout");
        let mut placer = Placer::new(PlacerConfig::default(), device.clone());
        let mut netlist = chain(4);
        netlist.library_name = "nexus".into();
        for cell in &mut netlist.cells {
            cell.cell_type = "OXIDE_COMB".into();
        }
        let first = placer.place(&netlist).expect("place");
        let previous = by_path(&netlist, &first);

        // A 10-cell chain fed by the last LUT: COUT (2) -> CIN (8)
        let feed = netlist.cells[3].outputs[0];
        let mut carry_in = feed;
        let mut ids = Vec::new();
        for i in 0..10 {
            let sum = netlist.add_net(GateNet::new(GateNetId(0), format!("s{i}")));
            let s1 = netlist.add_net(GateNet::new(GateNetId(0), format!("t{i}")));
            let cout = netlist.add_net(GateNet::new(GateNetId(0), format!("co{i}")));
            let mut inputs = vec![feed; 8];
            inputs.push(carry_in);
            let mut carry = Cell::new_comb(
                CellId(0),
                "CCU2".to_string(),
                "nexus".to_string(),
                0.0,
                format!("top.ccu{i}"),
                inputs,
                vec![sum, s1, cout],
            );
            carry.function = Some(skalp_lir::CellFunction::Ccu2);
            ids.push(netlist.add_cell(carry));
            carry_in = cout;
        }
        netlist.rebuild_net_connectivity();
        let chains = vec![CarryChain {
            cells: ids.clone(),
            associated_luts: vec![None; 10],
            associated_dffs: vec![None; 10],
            chain_id: 0,
        }];
        // Without the chains: the full placer is needed
        assert!(placer.place_around(&netlist, &previous).is_none());
        let around = placer
            .place_around_with_chains(&netlist, &previous, &chains)
            .expect("place around");
        assert_eq!((around.kept, around.added), (4, 10));
        // Consecutive positions in chain order
        let slots = layout.slots.len();
        let locs: Vec<PlacementLoc> = ids
            .iter()
            .map(|&id| *around.placement.get(id).unwrap())
            .collect();
        let position = |l: &PlacementLoc| {
            let slot = layout
                .slots
                .iter()
                .position(|s| s.carry_bel == l.bel_index)
                .unwrap();
            (l.tile_x as i64, l.tile_y as i64, slot)
        };
        for pair in locs.windows(2) {
            let (x0, y0, s0) = position(&pair[0]);
            let (x1, y1, s1) = position(&pair[1]);
            if s0 + 1 < slots {
                assert_eq!((x1, y1, s1), (x0, y0, s0 + 1));
            } else {
                assert_eq!(
                    (x1, y1, s1),
                    (x0 + layout.step.0 as i64, y0 + layout.step.1 as i64, 0)
                );
            }
        }
        // Clear of the kept LUTs, and near them
        let again = by_path(&netlist, &around.placement);
        for (path, loc) in &previous {
            assert_eq!(again[path], *loc, "{path} moved");
            for l in &locs {
                let slot = &layout.slots[position(l).2];
                assert!(
                    !(loc.coords() == l.coords() && slot.lut_bels.contains(&loc.bel_index)),
                    "the chain took {path}'s LUT"
                );
            }
        }
        let driver = previous["top.c3"];
        let head = locs[0];
        assert!(head.tile_x.abs_diff(driver.tile_x) + head.tile_y.abs_diff(driver.tile_y) <= 6);
    }
}
