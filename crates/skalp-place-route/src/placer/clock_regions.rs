//! Keep the clocks of each part of a device to the clock lines it has.
//!
//! The clock pins of a stretch of a device share a few lines of the clock
//! network ([`clock_pin_lines`]), each of which carries one clock. Placement
//! puts flip-flops where their data is, whatever their clocks, so a design
//! with many clocks can end with more clocks among such pins than there are
//! lines, and then no routing of the clocks exists. (A design of 14 clocks,
//! 13 of them made in the fabric, had 9 in two stretches of 8 lines.)

use crate::bitstream::prepare::prepare_for_routing;
use crate::clock_routing::clock_pin_lines;
use crate::collections::{HashMap, HashMapExt, HashSet};
use crate::device::{is_clock_pin, CellPin, Device, WireId, FF_PIN_CLK};
use skalp_lir::gate_netlist::{CellId, GateNetId, GateNetlist};
use std::collections::BTreeMap;

use super::control_sets::control_sets;
use super::sites::bel_types_compatible;
use super::{cell_bel_type, PlacementResult, Placer};

/// Clock pins that share their lines, and the clocks placed on them
#[derive(Debug, Default)]
struct ClockRegion {
    /// How many clocks its lines carry
    lines: usize,
    /// The cells placed on its pins, by clock net (its number)
    clocks: BTreeMap<u32, Vec<CellId>>,
}

impl ClockRegion {
    fn over(&self) -> bool {
        self.lines > 0 && self.clocks.len() > self.lines
    }

    /// Whether a cell clocked by `clock` can be added
    fn takes(&self, clock: GateNetId) -> bool {
        self.lines == 0 || self.clocks.contains_key(&clock.0) || self.clocks.len() < self.lines
    }
}

/// The clock regions of a device, found from its clock pins as they are
/// asked for
#[derive(Debug, Default)]
struct ClockRegions {
    regions: Vec<ClockRegion>,
    by_lines: HashMap<Vec<WireId>, usize>,
    by_pin: HashMap<WireId, usize>,
}

impl ClockRegions {
    /// The region of clock pin wire `pin`
    fn of<D: Device + ?Sized>(&mut self, device: &D, pin: WireId) -> usize {
        if let Some(&region) = self.by_pin.get(&pin) {
            return region;
        }
        let lines = clock_pin_lines(device, pin);
        let next = self.regions.len();
        let count = lines.len();
        let region = *self.by_lines.entry(lines).or_insert(next);
        if region == next {
            self.regions.push(ClockRegion {
                lines: count,
                clocks: BTreeMap::new(),
            });
        }
        self.by_pin.insert(pin, region);
        region
    }
}

/// The clock among `clocks` (cells by clock net) to move away: the one
/// with the fewest cells all of which `movable` holds for, the lowest net
/// first among equals. `None` when no clock can be moved whole.
fn clock_to_move(
    clocks: &BTreeMap<u32, Vec<CellId>>,
    movable: impl Fn(CellId) -> bool,
) -> Option<GateNetId> {
    clocks
        .iter()
        .filter(|(_, cells)| cells.iter().all(|&c| movable(c)))
        .min_by_key(|(&net, cells)| (cells.len(), net))
        .map(|(&net, _)| GateNetId(net))
}

impl<D: Device + Clone> Placer<D> {
    /// Move flip-flops so that no stretch of the device has more clocks on
    /// its clock pins than it has clock lines: from each stretch with too
    /// many, the flip-flops of the clock with the fewest there go to the
    /// nearest free sites whose own stretch has that clock already or a
    /// line to spare. Gives the number of cells moved (0 for nearly every
    /// design: one clock, or a few).
    ///
    /// Cells that are not plain flip-flops (RAM, hard blocks) and cells
    /// held to a region stay; a stretch that only they overfill is left
    /// for clock routing to report.
    pub fn fit_clock_regions(
        &self,
        netlist: &GateNetlist,
        placement: &mut PlacementResult,
    ) -> crate::error::Result<usize> {
        let device = &self.device;
        let (routable, _) = prepare_for_routing(netlist, device);
        let mut found = ClockRegions::default();
        let mut region_of_cell: HashMap<CellId, usize> = HashMap::new();
        for net in &routable.nets {
            for &(cell, pin) in net.fanout.iter().filter(|(_, pin)| is_clock_pin(*pin)) {
                let Some(loc) = placement.get(cell) else {
                    continue;
                };
                let Some(wire) =
                    device.bel_pin_wire(loc.tile_x, loc.tile_y, loc.bel_index, CellPin::Input(pin))
                else {
                    continue;
                };
                let region = found.of(device, wire);
                found.regions[region]
                    .clocks
                    .entry(net.id.0)
                    .or_default()
                    .push(cell);
                region_of_cell.insert(cell, region);
            }
        }
        if !found.regions.iter().any(ClockRegion::over) {
            return Ok(0);
        }

        // The regions each tile's flip-flops are in
        let (width, height) = device.grid_size();
        let mut tile_regions: HashMap<(u32, u32), Vec<usize>> = HashMap::new();
        for y in 0..height {
            for x in 0..width {
                let Some(tile) = device.tile_at(x, y) else {
                    continue;
                };
                let mut regions: Vec<usize> = Vec::new();
                for (bel, info) in tile.bels().iter().enumerate() {
                    if !info.bel_type.is_ff() {
                        continue;
                    }
                    if let Some(wire) = device.bel_pin_wire(x, y, bel, CellPin::Input(FF_PIN_CLK)) {
                        let region = found.of(device, wire);
                        if !regions.contains(&region) {
                            regions.push(region);
                        }
                    }
                }
                if !regions.is_empty() {
                    tile_regions.insert((x, y), regions);
                }
            }
        }

        let sets = control_sets(netlist);
        let held: HashSet<CellId> = self.cell_regions(netlist)?.into_keys().collect();
        let movable = |cell: CellId| sets.contains_key(&cell) && !held.contains(&cell);
        // (A site a moved cell leaves stays taken here: nothing moves in)
        let mut sites = self.site_map(netlist, placement);
        let mut moved = 0usize;
        let over: Vec<usize> = (0..found.regions.len())
            .filter(|&r| found.regions[r].over())
            .collect();
        for from in over {
            while found.regions[from].over() {
                let Some(clock) = clock_to_move(&found.regions[from].clocks, movable) else {
                    break;
                };
                let cells = found.regions[from]
                    .clocks
                    .remove(&clock.0)
                    .unwrap_or_default();
                let mut stay = Vec::new();
                for cell in cells {
                    let Some(&loc) = placement.get(cell) else {
                        continue;
                    };
                    let regions = &found.regions;
                    let site = sites.take_nearest_where(
                        loc.tile_x as f64,
                        loc.tile_y as f64,
                        cell_bel_type(&netlist.cells[cell.0 as usize]),
                        sets.get(&cell).copied(),
                        bel_types_compatible,
                        1.0,
                        |x, y| {
                            tile_regions.get(&(x, y)).is_some_and(|there| {
                                there.iter().all(|&r| r != from && regions[r].takes(clock))
                            })
                        },
                    );
                    let Some((x, y, bel)) = site else {
                        stay.push(cell);
                        continue;
                    };
                    placement
                        .placements
                        .insert(cell, self.replica_loc(x, y, bel));
                    for &to in &tile_regions[&(x, y)] {
                        found.regions[to]
                            .clocks
                            .entry(clock.0)
                            .or_default()
                            .push(cell);
                    }
                    moved += 1;
                }
                if !stay.is_empty() {
                    // No site left for these: the clock stays, and the
                    // region with it
                    found.regions[from].clocks.insert(clock.0, stay);
                    break;
                }
            }
        }
        if moved > 0 {
            Self::check_control_sets(device, placement, netlist)?;
            placement.wirelength = self.calculate_wirelength(placement, netlist);
            placement.utilization = self.calculate_utilization(placement);
            placement.cost = self.calculate_cost(placement, netlist);
        }
        Ok(moved)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn the_clock_with_the_fewest_movable_cells_leaves() {
        let c = |ids: &[u32]| ids.iter().map(|&i| CellId(i)).collect::<Vec<_>>();
        let clocks: BTreeMap<u32, Vec<CellId>> = [
            (1, c(&[1, 2, 3])),
            (2, c(&[4])),
            (3, c(&[5, 6])),
            (4, c(&[7])),
        ]
        .into_iter()
        .collect();
        // The smallest, and the lower net of two as small
        assert_eq!(clock_to_move(&clocks, |_| true), Some(GateNetId(2)));
        // A clock with a cell that cannot move stays whole
        assert_eq!(clock_to_move(&clocks, |c| c.0 != 4), Some(GateNetId(4)));
        assert_eq!(
            clock_to_move(&clocks, |c| c.0 != 4 && c.0 != 7),
            Some(GateNetId(3))
        );
        assert_eq!(clock_to_move(&clocks, |_| false), None);
    }

    #[test]
    fn a_region_takes_its_own_clocks_and_new_ones_while_lines_last() {
        let mut region = ClockRegion {
            lines: 2,
            clocks: BTreeMap::new(),
        };
        assert!(region.takes(GateNetId(1)));
        region.clocks.insert(1, vec![CellId(0)]);
        region.clocks.insert(2, vec![CellId(1)]);
        assert!(!region.over());
        assert!(region.takes(GateNetId(2)));
        assert!(!region.takes(GateNetId(3)));
        region.clocks.insert(3, vec![CellId(2)]);
        assert!(region.over());
        // Pins no dedicated line reaches have no limit
        let free = ClockRegion::default();
        assert!(!free.over());
        assert!(free.takes(GateNetId(9)));
    }

    /// Nine flip-flops, each on a clock of its own made by a LUT, in nine
    /// tiles of one stretch of a row: one more clock than the stretch has
    /// lines
    #[test]
    fn a_stretch_with_a_clock_too_many_gives_one_up() {
        use crate::device::nexus::prjoxide_load::find_database;
        use crate::device::nexus::{NexusDevice, NexusVariant};
        use crate::placer::{BelType, PlacementLoc, PlacerConfig};
        use skalp_lir::gate_netlist::{Cell, GateNet};

        let Some(db) = find_database() else {
            eprintln!("PRJOXIDE_DB not found — skipping");
            return;
        };
        let device = NexusDevice::from_prjoxide_bbox(NexusVariant::Lfcpnx100, &db, (0, 0, 80, 60))
            .expect("build device");
        let ff_bel = |x: u32, y: u32, nth: usize| {
            let tile = device.tile_at(x, y)?;
            tile.bels()
                .iter()
                .enumerate()
                .filter(|(_, b)| b.bel_type.is_ff())
                .nth(nth)
                .map(|(i, _)| i)
        };
        let lines_at = |x: u32, y: u32| {
            let bel = ff_bel(x, y, 0)?;
            let wire = device.bel_pin_wire(x, y, bel, CellPin::Input(FF_PIN_CLK))?;
            Some(clock_pin_lines(&device, wire))
        };
        // The tiles of row 20 that share the lines of the one at column 40
        let lines = lines_at(40, 20).expect("a flip-flop with a clock pin");
        assert_eq!(lines.len(), 8, "{lines:?}");
        let stretch: Vec<u32> = (0..80)
            .filter(|&x| lines_at(x, 20).as_ref() == Some(&lines))
            .collect();
        assert!(stretch.len() >= 9, "{stretch:?}");
        assert_ne!(lines_at(40, 21), Some(lines.clone()), "rows share lines");

        let mut n = GateNetlist::new("t".to_string(), "test".to_string());
        let net = |n: &mut GateNetlist, name: String| n.add_net(GateNet::new(GateNetId(0), name));
        let cell = |kind: &str, name: String, inputs: Vec<GateNetId>, out: GateNetId| {
            Cell::new_comb(
                CellId(0),
                kind.to_string(),
                "nexus".to_string(),
                0.0,
                name,
                inputs,
                vec![out],
            )
        };
        let mut placement = PlacementResult::new();
        let a = net(&mut n, "a".to_string());
        n.inputs.push(a);
        let mut ffs = Vec::new();
        for (k, &x) in stretch.iter().take(9).enumerate() {
            let clk = net(&mut n, format!("clk{k}"));
            let lut = n.add_cell(cell("OXIDE_COMB", format!("osc{k}"), vec![a], clk));
            let lut_bel = device
                .tile_at(x, 20)
                .unwrap()
                .bels()
                .iter()
                .position(|b| b.bel_type == BelType::Lut4)
                .unwrap();
            placement
                .placements
                .insert(lut, PlacementLoc::new(x, 20, lut_bel, BelType::Lut4));
            let q = net(&mut n, format!("q{k}"));
            n.outputs.push(q);
            let mut ff = cell("OXIDE_FF", format!("ff{k}"), vec![a], q);
            ff.clock = Some(clk);
            ff.function = Some(skalp_lir::tech_library::CellFunction::Dff);
            let ff = n.add_cell(ff);
            placement.placements.insert(
                ff,
                PlacementLoc::new(x, 20, ff_bel(x, 20, 0).unwrap(), BelType::Dff),
            );
            ffs.push(ff);
        }

        let placer = Placer::new(PlacerConfig::default(), device.clone());
        let before = placement.placements.clone();
        assert_eq!(placer.fit_clock_regions(&n, &mut placement).unwrap(), 1);
        let moved: Vec<CellId> = before
            .iter()
            .filter(|(id, loc)| placement.placements[*id] != **loc)
            .map(|(&id, _)| id)
            .collect();
        // The lowest clock of nine as small: its flip-flop, and nothing else
        assert_eq!(moved, vec![ffs[0]]);
        let loc = placement.placements[&ffs[0]];
        assert_ne!(
            lines_at(loc.tile_x, loc.tile_y),
            Some(lines),
            "moved within the stretch: {loc:?}"
        );
        // As near as another stretch is: the next row
        assert!(loc.tile_y.abs_diff(20) <= 1, "{loc:?}");
        // Nothing is left to do
        assert_eq!(placer.fit_clock_regions(&n, &mut placement).unwrap(), 0);
    }
}
