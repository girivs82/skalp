//! Physical design on a PDK's standard cells
//!
//! A netlist mapped onto a PDK's cell library (see
//! `skalp_lir::pdk_netlist`) is placed here into standard cell rows:
//!
//! - [`lef`] reads the PDK's LEF files: sites, routing layers, and each
//!   cell's outline and pins.
//! - [`design`] is the placement database (rows, components, pins, nets,
//!   all in integer database units) and [`def`] reads and writes it as DEF,
//!   the format the PDK's own tools exchange placements in.
//! - [`floorplan`] sizes the core, lays out its rows, puts in the well taps
//!   and places the pins on the chip's edge.
//! - [`global`] spreads the cells over the core with the least wire,
//!   [`legalize`] moves each onto a row site without overlap, and
//!   [`detail`] shortens the wires further by local moves.
//! - [`check`] verifies a placement: every cell on a site of a row, inside
//!   the core, overlapping nothing.
//!
//! - [`wires`] estimates what each net's wire will weigh once routed, from
//!   the placement and the PDK's extraction rules.
//! - [`repair`] sizes up drivers and adds buffers where a placed net loads
//!   its driver beyond a clean transition.
//!
//! - [`spef`] writes those wires in the format timing tools read.
//! - [`timing`] works out when every signal of the placed netlist arrives
//!   and checks it against the design's clocks.
//!
//! [`place`] runs the placement steps in order; [`place_and_repair`] also
//! repairs the netlist and places what repair adds.

pub mod check;
pub mod def;
pub mod design;
pub mod detail;
pub mod floorplan;
pub mod global;
pub mod lef;
pub mod repair;
pub mod spef;
pub mod timing;
pub mod wires;

pub mod legalize;
#[cfg(test)]
mod tests;

pub use design::{Component, Design, Net, NetPin, Orient, Pin, Row, Status, Terminals};
pub use floorplan::FloorplanOptions;
pub use lef::Lef;
pub use repair::{RepairOptions, RepairReport};
pub use timing::{TimingOptions, TimingReport};
pub use wires::{ExtractionRules, WireEstimate, WireModel};

use skalp_lir::pdk_netlist::PhysicalNetlist;

/// What went wrong in physical design
#[derive(Debug, thiserror::Error)]
pub enum AsicError {
    /// A LEF or DEF file that cannot be read
    #[error("{file}:{line}: {message}")]
    Parse {
        file: String,
        line: usize,
        message: String,
    },
    /// A design that cannot be placed as asked
    #[error("{0}")]
    Design(String),
}

pub type Result<T> = std::result::Result<T, AsicError>;

/// What a placement run did
#[derive(Debug, Clone)]
pub struct PlacementReport {
    /// Cells placed
    pub cells: usize,
    /// Fixed cells (well taps)
    pub taps: usize,
    /// Rows of the core
    pub rows: usize,
    /// Die width and height in microns
    pub die_um: (f64, f64),
    /// Area of the netlist's cells over the area of the rows
    pub utilization: f64,
    /// Half-perimeter wirelength in microns after global placement (cells
    /// still overlapping), after legalization, and at the end
    pub hpwl_global_um: f64,
    pub hpwl_legal_um: f64,
    pub hpwl_um: f64,
    /// Mean distance in microns legalization moved a cell
    pub mean_legalization_move_um: f64,
}

/// Place a netlist: floorplan, global placement, legalization and
/// refinement. The result has passed [`check::check`].
pub fn place(
    netlist: &PhysicalNetlist,
    lef: &Lef,
    options: &FloorplanOptions,
) -> Result<(Design, PlacementReport)> {
    let mut design = floorplan::floorplan(netlist, lef, options)?;
    let report = place_design(&mut design, lef, true)?;
    Ok((design, report))
}

/// Place the movable cells of a design that has its floorplan (die, rows,
/// fixed cells): one [`floorplan::floorplan`] made, or one read from a DEF
/// file another tool wrote. Cells already placed are placed anew.
///
/// With `move_pins` the pins are placed too, each on the edge nearest its
/// cells; without, they stay where the floorplan has them (pins it has not
/// placed are placed either way). The result has passed [`check::check`].
pub fn place_design(design: &mut Design, lef: &Lef, move_pins: bool) -> Result<PlacementReport> {
    if design.rows.is_empty() {
        return Err(AsicError::Design(
            "the design has no rows to place cells in".into(),
        ));
    }
    let taps = design
        .components
        .iter()
        .filter(|c| c.status == Status::Fixed)
        .count();
    let cells = design.components.len() - taps;

    // Pins start in port order around the edge; once the cells have
    // settled each pin moves to the edge point nearest its cells, and the
    // cells are placed again around them.
    let move_pins = move_pins || design.pins.iter().any(|pin| !pin.placed);
    if move_pins {
        floorplan::spread_pins(design, lef)?;
        for _ in 0..2 {
            global::place(design, lef)?;
            floorplan::assign_pins(design, lef)?;
        }
    }
    global::place(design, lef)?;
    let hpwl_global = design.hpwl(lef);

    let moved = legalize::legalize(design)?;
    let hpwl_legal = design.hpwl(lef);
    detail::refine(design, lef);

    let violations = check::check(design, lef);
    if !violations.is_empty() {
        return Err(AsicError::Design(format!(
            "the placement is not legal (a defect in the placer): {}",
            violations
                .iter()
                .take(5)
                .map(String::as_str)
                .collect::<Vec<_>>()
                .join("; ")
        )));
    }

    let to_um = |dbu: i64| dbu as f64 / design.dbu as f64;
    Ok(PlacementReport {
        cells,
        taps,
        rows: design.rows.len(),
        die_um: (
            to_um(design.die.2 - design.die.0),
            to_um(design.die.3 - design.die.1),
        ),
        utilization: design.utilization(),
        hpwl_global_um: to_um(hpwl_global),
        hpwl_legal_um: to_um(hpwl_legal),
        hpwl_um: to_um(design.hpwl(lef)),
        mean_legalization_move_um: if cells == 0 {
            0.0
        } else {
            to_um(moved) / cells as f64
        },
    })
}

/// Rounds of repair at most: each places its buffers before the next
/// looks at the loads again
const MAX_REPAIR_ROUNDS: usize = 8;

/// Place a netlist and repair its loads: [`place`], then rounds of
/// [`repair::repair_round`], each followed by placing the buffers it added
/// (and making room for the cells it widened) with as little movement of
/// the rest as legalization allows. The netlist is changed by the repair,
/// and the design returned is of the changed netlist.
pub fn place_and_repair(
    netlist: &mut skalp_lir::GateNetlist,
    library: &skalp_lir::TechLibrary,
    lef: &Lef,
    options: &FloorplanOptions,
    repair_options: &RepairOptions,
) -> Result<(Design, PlacementReport, RepairReport)> {
    let view_of = |netlist: &skalp_lir::GateNetlist| {
        skalp_lir::pdk_netlist::physical_netlist(netlist, library).map_err(|problems| {
            AsicError::Design(format!(
                "the design cannot be placed on library {}:\n  {}",
                library.name,
                problems.join("\n  ")
            ))
        })
    };
    let slew_ps = repair::slew_target_ps(library, repair_options)?;
    let mut view = view_of(netlist)?;
    let (mut design, mut report) = place(&view, lef, options)?;
    let mut repaired = RepairReport {
        max_slew_ps: slew_ps,
        ..Default::default()
    };

    for round_number in 0..=MAX_REPAIR_ROUNDS {
        let round = repair::repair_round(
            netlist,
            library,
            &view,
            &design,
            lef,
            slew_ps,
            repair_options.rules.as_ref(),
        )?;
        if round_number == 0 {
            repaired.overloaded = round.overloaded.len();
        }
        log::debug!(
            "repair round {round_number}: {} nets over their load, {} drivers resized, {} \
             buffers added",
            round.overloaded.len(),
            round.resized,
            round.buffers
        );
        if !round.changed() || round_number == MAX_REPAIR_ROUNDS {
            repaired.unrepaired = round.overloaded;
            break;
        }
        repaired.resized += round.resized;
        repaired.buffers += round.buffers;

        // The changed netlist on the same floorplan: every cell where it
        // was, the new buffers where repair wants them
        view = view_of(netlist)?;
        let mut next = Design::from_netlist(&view, lef)?;
        next.die = design.die;
        next.rows = design.rows.clone();
        next.tracks = design.tracks.clone();
        {
            let placed = design.component_index();
            for c in &mut next.components {
                if let Some(&old) = placed.get(c.name.as_str()) {
                    let old = &design.components[old];
                    (c.x, c.y, c.orient) = (old.x, old.y, old.orient);
                } else if let Some(&(x, y)) = round.hints.get(&c.name) {
                    (c.x, c.y) = (x, y);
                }
                c.status = Status::Placed;
            }
        }
        next.components.extend(
            design
                .components
                .iter()
                .filter(|c| c.physical_only)
                .cloned(),
        );
        for (pin, old) in next.pins.iter_mut().zip(&design.pins) {
            debug_assert_eq!(pin.name, old.name);
            let net = pin.net;
            *pin = old.clone();
            pin.net = net;
        }
        design = next;
        legalize::legalize(&mut design)?;
        detail::refine(&mut design, lef);
    }

    let violations = check::check(&design, lef);
    if !violations.is_empty() {
        return Err(AsicError::Design(format!(
            "the placement is not legal after repair (a defect in the placer): {}",
            violations
                .iter()
                .take(5)
                .map(String::as_str)
                .collect::<Vec<_>>()
                .join("; ")
        )));
    }
    report.cells = design
        .components
        .iter()
        .filter(|c| !c.physical_only)
        .count();
    report.utilization = design.utilization();
    report.hpwl_um = design.hpwl(lef) as f64 / design.dbu as f64;
    Ok((design, report, repaired))
}
