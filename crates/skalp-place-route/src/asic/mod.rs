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
//! [`place`] runs them in order.

pub mod check;
pub mod def;
pub mod design;
pub mod detail;
pub mod floorplan;
pub mod global;
pub mod lef;

pub mod legalize;
#[cfg(test)]
mod tests;

pub use design::{Component, Design, Net, NetPin, Orient, Pin, Row, Status};
pub use floorplan::FloorplanOptions;
pub use lef::Lef;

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
