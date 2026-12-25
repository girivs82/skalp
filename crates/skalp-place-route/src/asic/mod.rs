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
//! - [`clock_tree`] makes each clock net a tree of buffers.
//! - [`hold`] adds delay where data comes too early for the flip-flop
//!   that reads it.
//! - [`route`] finds every net a way over a grid of routing tracks and
//!   says where the wires do not fit.
//! - [`spef`] writes those wires in the format timing tools read.
//! - [`timing`] works out when every signal of the placed netlist arrives
//!   and checks it against the design's clocks.
//!
//! [`place`] runs the placement steps in order; [`place_and_repair`] also
//! repairs the netlist and places what repair adds.

pub mod antenna;
pub mod check;
pub mod clock_tree;
pub mod def;
pub mod design;
pub mod detail;
pub mod finish;
pub mod floorplan;
pub mod gds;
pub mod global;
pub mod hold;
pub mod lef;
pub mod netlist;
pub mod pads;
pub mod power;
pub mod repair;
pub mod route;
pub mod spef;
pub mod timing;
pub mod wires;
pub mod wiring;

pub mod legalize;
#[cfg(test)]
mod tests;

pub use design::{Component, Design, Net, NetPin, Orient, Pin, Row, Status, Terminals};
pub use floorplan::FloorplanOptions;
pub use hold::{HoldOptions, HoldReport};
pub use lef::Lef;
pub use power::{PowerGrid, PowerOptions};
pub use repair::{MeasuredRepair, RepairOptions, RepairReport};
pub use timing::{TimingOptions, TimingReport};
pub use wires::{ExtractionRules, WireEstimate, WireModel};

use crate::analytic;
use crate::collections::HashMap;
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
    /// A power grid that cannot be laid as asked
    #[error("{0}")]
    Power(String),
    /// Cells that do not fit the rows
    #[error("{0}")]
    Full(String),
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
    let view = view_of(netlist, library)?;
    let (design, mut report) = place(&view, lef, options)?;
    let (design, repaired) = repair_placed(netlist, library, lef, design, repair_options)?;
    finish_report(&mut report, &design, lef);
    Ok((design, report, repaired))
}

fn view_of(
    netlist: &skalp_lir::GateNetlist,
    library: &skalp_lir::TechLibrary,
) -> Result<PhysicalNetlist> {
    skalp_lir::pdk_netlist::physical_netlist(netlist, library).map_err(|problems| {
        AsicError::Design(format!(
            "the design cannot be placed on library {}:\n  {}",
            library.name,
            problems.join("\n  ")
        ))
    })
}

/// Time a placed and routed netlist against its constraints, with every
/// net's wire as its route lays it (see [`timing::analyze_routed`]).
/// `None` when the design has nothing to time against (no clock).
pub fn time_routed(
    netlist: &skalp_lir::GateNetlist,
    library: &skalp_lir::TechLibrary,
    lef: &Lef,
    design: &Design,
    routed: &route::Routed,
    constraints: &skalp_lir::timing_constraints::TimingConstraints,
    options: &TimingOptions,
) -> Result<Option<TimingReport>> {
    match skalp_lir::pdk_netlist::TimedDesign::of(netlist, constraints) {
        Ok(Some(timed)) => {
            timing::analyze_routed(netlist, library, design, lef, &timed, options, routed).map(Some)
        }
        _ => Ok(None),
    }
}

/// As [`time_routed`], with the wires as detailed routing drew them
/// (see [`timing::analyze_wired`]).
#[allow(clippy::too_many_arguments)]
pub fn time_wired(
    netlist: &skalp_lir::GateNetlist,
    library: &skalp_lir::TechLibrary,
    lef: &Lef,
    design: &Design,
    routed: &route::Routed,
    wired: &wiring::Wired,
    constraints: &skalp_lir::timing_constraints::TimingConstraints,
    options: &TimingOptions,
) -> Result<Option<TimingReport>> {
    match skalp_lir::pdk_netlist::TimedDesign::of(netlist, constraints) {
        Ok(Some(timed)) => timing::analyze_wired(
            netlist, library, design, lef, &timed, options, routed, wired,
        )
        .map(Some),
        _ => Ok(None),
    }
}

/// Time a finished design against another library of the same cells: a
/// corner of the process, voltage and temperature other than the one
/// the design was built at. The wires are those of the design as it is
/// (`wires`: its global routes, and the drawn wires where there are
/// any; as placement estimates them without).
///
/// Nothing is changed for the corner; this says how the design that
/// was built would fare there. The corner's library must have every
/// cell of the netlist, with the same pins and with timing tables, or
/// its figures would be of another design.
#[allow(clippy::too_many_arguments)]
pub fn time_at_corner(
    netlist: &skalp_lir::GateNetlist,
    library: &skalp_lir::TechLibrary,
    corner: &skalp_lir::TechLibrary,
    lef: &Lef,
    design: &Design,
    wires: Option<(&route::Routed, Option<&wiring::Wired>)>,
    constraints: &skalp_lir::timing_constraints::TimingConstraints,
    options: &TimingOptions,
) -> Result<Option<TimingReport>> {
    corner_fits(netlist, library, corner)?;
    // The corner alone: both kinds of check with its library
    let options = &TimingOptions {
        setup_library: None,
        hold_libraries: &[],
        ..*options
    };
    match wires {
        None => time_placed(netlist, corner, lef, design, constraints, options),
        Some((routed, None)) => {
            time_routed(netlist, corner, lef, design, routed, constraints, options)
        }
        Some((routed, Some(wired))) => time_wired(
            netlist,
            corner,
            lef,
            design,
            routed,
            wired,
            constraints,
            options,
        ),
    }
}

/// Whether `corner` is a library of the cells `netlist` is built of in
/// `library`: each with the same pins, and with timing tables where the
/// build's own library has them. [`time_at_corner`] asks this of the
/// finished design; a flow can ask it of the netlist it starts from, to
/// refuse a library of other cells before it has built anything.
pub fn corner_fits(
    netlist: &skalp_lir::GateNetlist,
    library: &skalp_lir::TechLibrary,
    corner: &skalp_lir::TechLibrary,
) -> Result<()> {
    timing::same_cells(netlist, library, corner)
}

/// A placement report's figures that repair changes
fn finish_report(report: &mut PlacementReport, design: &Design, lef: &Lef) {
    report.cells = design
        .components
        .iter()
        .filter(|c| !c.physical_only)
        .count();
    report.utilization = design.utilization();
    report.hpwl_um = design.hpwl(lef) as f64 / design.dbu as f64;
}

/// A changed netlist on the floorplan of the design it was changed from:
/// every cell where it was, each new cell as near as it legally fits to
/// where `hints` wants it (instance name to lower left corner).
///
/// A design that is not `settled` makes room: cells move aside for the
/// new ones, and the placement is then refined for shorter wires, which
/// can move a cell anywhere. A settled design has its wires, and a cell
/// that moves loses them and the delays measured on them (one flip-flop
/// a site aside has its clock net routed again, and every flip-flop on
/// that net its clock a little sooner or later). There every cell stays
/// exactly where it is, and the new ones, with those changed for a cell
/// of another width, take the nearest free sites.
///
/// The nets keep the weights a placement for timing gave them
/// ([`place_for_timing`]), by name, so that the refinement goes by them.
/// The clock nets of `design` are clock nets of the new design too, and
/// so are those named in `clocks` (the nets of trees just built): the
/// buffer a clock's port drives stays where it is put when the placement
/// is refined (see [`detail::refine`]).
fn carry_over(
    view: &PhysicalNetlist,
    lef: &Lef,
    design: &Design,
    hints: &HashMap<String, (i64, i64)>,
    clocks: &[&str],
    settled: bool,
) -> Result<Design> {
    let mut next = Design::from_netlist(view, lef)?;
    next.die = design.die;
    next.rows = design.rows.clone();
    next.tracks = design.tracks.clone();
    {
        let clock: std::collections::HashSet<&str> = design
            .nets
            .iter()
            .filter(|net| net.is_clock)
            .map(|net| net.name.as_str())
            .chain(clocks.iter().copied())
            .collect();
        let weights: HashMap<&str, f64> = design
            .nets
            .iter()
            .filter(|net| net.weight != 1.0)
            .map(|net| (net.name.as_str(), net.weight))
            .collect();
        for net in &mut next.nets {
            if clock.contains(net.name.as_str()) {
                net.is_clock = true;
            }
            if let Some(weight) = weights.get(net.name.as_str()) {
                net.weight = *weight;
            }
        }
    }
    // The cells held in place while the new ones are put between them
    let mut held = Vec::new();
    {
        let placed = design.component_index();
        for (index, c) in next.components.iter_mut().enumerate() {
            c.status = Status::Placed;
            if let Some(&old) = placed.get(c.name.as_str()) {
                let old = &design.components[old];
                (c.x, c.y, c.orient) = (old.x, old.y, old.orient);
                // A cell changed for one of another width is where it
                // was only if it still fits there
                if settled && c.width == old.width {
                    c.status = Status::Fixed;
                    held.push(index);
                }
            } else if let Some(&(x, y)) = hints.get(&c.name) {
                (c.x, c.y) = (x, y);
            }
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
    // The pad ring is the floorplan's, and the ports are where they were
    next.ring = design.ring.clone();
    // The grid lies on the floorplan; cells that are new may bring
    // power pins of other names
    next.power = design.power.clone();
    if let Some(grid) = &mut next.power {
        grid.connect(&next.components, lef);
    }
    let legal = legalize::legalize(&mut next);
    for index in held {
        next.components[index].status = Status::Placed;
    }
    legal?;
    if !settled {
        detail::refine(&mut next, lef);
    }
    Ok(next)
}

/// Repair the loads of a placed netlist (see [`place_and_repair`]):
/// `design` is the placement of `netlist`, and the design returned that
/// of the netlist as repaired.
fn repair_placed(
    netlist: &mut skalp_lir::GateNetlist,
    library: &skalp_lir::TechLibrary,
    lef: &Lef,
    mut design: Design,
    repair_options: &RepairOptions,
) -> Result<(Design, RepairReport)> {
    let slew_ps = repair::slew_target_ps(library, repair_options)?;
    let mut view = view_of(netlist, library)?;
    let mut repaired = RepairReport {
        max_slew_ps: slew_ps,
        repaired_to_ps: repair::repair_to_ps(library, repair_options)?,
        ..Default::default()
    };

    for round_number in 0..=MAX_REPAIR_ROUNDS {
        let round =
            repair::repair_round(netlist, library, &view, &design, lef, repair_options, None)?;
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
        if !round.changed() {
            repaired.unrepaired = round.overloaded;
            break;
        }
        repaired.resized += round.resized;
        repaired.buffers += round.buffers;

        // The round changed the netlist: the design follows it, in the
        // last round as in any other
        view = view_of(netlist, library)?;
        design = carry_over(&view, lef, &design, &round.hints, &[], false)?;
        if round_number == MAX_REPAIR_ROUNDS {
            repaired.unrepaired = round.overloaded;
        }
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
    Ok((design, repaired))
}

/// Rounds of repair against measured transitions, each followed by
/// measuring again
const MAX_MEASURED_ROUNDS: usize = 4;

/// The nets of a design that timing measured slower than `slew_ps`
/// somewhere along them, clock nets apart (their trees are built to a
/// limit of their own): name and slowest transition, the slowest first
fn slow_nets(design: &Design, timing: &TimingReport, slew_ps: f64) -> Vec<(String, f64)> {
    slow_among(design, timing, slew_ps, false)
}

/// The same of the clock nets (`clocks`), or of all the others
fn slow_among(
    design: &Design,
    timing: &TimingReport,
    slew_ps: f64,
    clocks: bool,
) -> Vec<(String, f64)> {
    let mut slow: Vec<(String, f64)> = design
        .nets
        .iter()
        .zip(&timing.net_slew_ps)
        .filter(|(net, _)| net.is_clock == clocks)
        .filter_map(|(net, slew)| Some((net, (*slew)?)))
        .filter(|(_, slew)| slew.over(slew_ps))
        .map(|(net, slew)| (net.name.clone(), slew.slowest_ps))
        .collect();
    slow.sort_by(|a, b| b.1.total_cmp(&a.1).then(a.0.cmp(&b.0)));
    slow
}

/// The nets of input pads that the analysis weighs heavier than the
/// pads' library lets their pad drive: name and load in femtofarads,
/// the heaviest first
fn heavy_nets(design: &Design, timing: &TimingReport) -> Vec<(String, f64)> {
    let mut heavy: Vec<(String, f64)> = design
        .nets
        .iter()
        .zip(&timing.net_slew_ps)
        .filter(|(net, _)| !net.is_clock)
        .filter_map(|(net, slew)| Some((net, (*slew)?)))
        .filter(|(_, slew)| slew.heavy())
        .map(|(net, slew)| (net.name.clone(), slew.load_ff))
        .collect();
    heavy.sort_by(|a, b| b.1.total_cmp(&a.1).then(a.0.cmp(&b.0)));
    heavy
}

/// One round of load repair against what `timing` measured on `design`
/// (see [`repair::repair_round`]), with the changed netlist carried onto
/// the placement. `None` when the round found nothing it could change,
/// or (`Err(AsicError::Full)`) no room for what it wanted. `settled`: the
/// design has its wires (see [`carry_over`]).
fn measured_round(
    netlist: &skalp_lir::GateNetlist,
    library: &skalp_lir::TechLibrary,
    lef: &Lef,
    design: &Design,
    timing: &TimingReport,
    repair_options: &RepairOptions,
    settled: bool,
) -> Result<Option<(skalp_lir::GateNetlist, Design, repair::Round)>> {
    let mut candidate = netlist.clone();
    let view = view_of(netlist, library)?;
    let round = repair::repair_round(
        &mut candidate,
        library,
        &view,
        design,
        lef,
        repair_options,
        Some(&timing.net_slew_ps),
    )?;
    if !round.changed() {
        return Ok(None);
    }
    let view = view_of(&candidate, library)?;
    let mut next = carry_over(&view, lef, design, &round.hints, &[], settled)?;
    let violations = check::check(&next, lef);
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
    // The nets of the clock trees stay clock nets
    let clock: std::collections::HashSet<&str> = design
        .nets
        .iter()
        .filter(|net| net.is_clock)
        .map(|net| net.name.as_str())
        .collect();
    for net in &mut next.nets {
        if clock.contains(net.name.as_str()) {
            net.is_clock = true;
        }
    }
    Ok(Some((candidate, next, round)))
}

/// One round of mending the clock trees against what `timing` measured
/// on the wires of `design` (see [`clock_tree::mend`]), with the changed
/// netlist carried onto the placement, where every cell stays as it is.
/// `None` when the round found nothing it could change, or
/// (`Err(AsicError::Full)`) no room for what it wanted.
fn clock_round(
    netlist: &skalp_lir::GateNetlist,
    library: &skalp_lir::TechLibrary,
    lef: &Lef,
    design: &Design,
    timing: &TimingReport,
    repair_options: &RepairOptions,
    aim_ps: f64,
) -> Result<Option<(skalp_lir::GateNetlist, Design, clock_tree::Mended)>> {
    let mut candidate = netlist.clone();
    let view = view_of(netlist, library)?;
    let round = clock_tree::mend(
        &mut candidate,
        library,
        &view,
        design,
        lef,
        aim_ps,
        &timing.net_slew_ps,
        repair_options.rules.as_ref(),
    )?;
    if !round.changed() {
        return Ok(None);
    }
    let view = view_of(&candidate, library)?;
    let clocks: Vec<&str> = round.nets.iter().map(String::as_str).collect();
    let next = carry_over(&view, lef, design, &round.hints, &clocks, true)?;
    let violations = check::check(&next, lef);
    if !violations.is_empty() {
        return Err(AsicError::Design(format!(
            "the placement is not legal after the clock trees were mended (a defect in the \
             placer): {}",
            violations
                .iter()
                .take(5)
                .map(String::as_str)
                .collect::<Vec<_>>()
                .join("; ")
        )));
    }
    Ok(Some((candidate, next, round)))
}

/// Time a placed netlist with its wires as placement estimates them
fn time_placed(
    netlist: &skalp_lir::GateNetlist,
    library: &skalp_lir::TechLibrary,
    lef: &Lef,
    design: &Design,
    constraints: &skalp_lir::timing_constraints::TimingConstraints,
    options: &TimingOptions,
) -> Result<Option<TimingReport>> {
    match skalp_lir::pdk_netlist::TimedDesign::of(netlist, constraints) {
        Ok(Some(timed)) => {
            timing::analyze(netlist, library, design, lef, &timed, options).map(Some)
        }
        _ => Ok(None),
    }
}

/// Repair the loads of a placed design against the transitions timing
/// analysis measures on it.
///
/// [`place_and_repair`] holds each driver to the load a straight line
/// through its transition table allows: for a sharp edge at the driver's
/// input and a wire without resistance. The analysis knows better: a
/// buffer behind a slow edge is slower itself, and an edge is slower at
/// the far end of a long wire than at its driver. Every net it measures
/// slower than the target is held to as much less than the target as the
/// measurement was over the line, its driver sized up or its readers
/// parted behind buffers, and the design is measured again, for up to
/// four rounds. A design with no clock is not timed and comes back as it
/// was.
pub fn repair_measured(
    netlist: &mut skalp_lir::GateNetlist,
    library: &skalp_lir::TechLibrary,
    lef: &Lef,
    mut placed: Placed,
    repair_options: &RepairOptions,
    constraints: &skalp_lir::timing_constraints::TimingConstraints,
    timing_options: &TimingOptions,
) -> Result<Placed> {
    let Some(mut timing) = placed.timing.clone() else {
        return Ok(placed);
    };
    let slew_ps = repair::slew_target_ps(library, repair_options)?;
    // Repaired is what is slower than the target less the margin; still
    // slow at the end is what is slower than the target itself
    let aim_ps = repair::repair_to_ps(library, repair_options)?;
    let options = TimingOptions {
        propagated: timing.propagated,
        ..*timing_options
    };
    let mut report = MeasuredRepair {
        max_slew_ps: slew_ps,
        repaired_to_ps: aim_ps,
        slow: slow_nets(&placed.design, &timing, aim_ps).len(),
        heavy: heavy_nets(&placed.design, &timing).len(),
        ..Default::default()
    };
    while report.rounds < MAX_MEASURED_ROUNDS
        && !(slow_nets(&placed.design, &timing, aim_ps).is_empty()
            && heavy_nets(&placed.design, &timing).is_empty())
    {
        let round = match measured_round(
            netlist,
            library,
            lef,
            &placed.design,
            &timing,
            repair_options,
            false,
        ) {
            Ok(Some(round)) => round,
            Ok(None) => break,
            Err(AsicError::Full(_)) => {
                report.no_room = true;
                break;
            }
            Err(other) => return Err(other),
        };
        let (candidate, design, round) = round;
        let Some(then) = time_placed(&candidate, library, lef, &design, constraints, &options)?
        else {
            break;
        };
        *netlist = candidate;
        placed.design = design;
        timing = then;
        report.rounds += 1;
        report.resized += round.resized;
        report.buffers += round.buffers;
        report.copies += round.copies;
    }
    report.still_slow = slow_nets(&placed.design, &timing, slew_ps);
    finish_report(&mut placed.placement, &placed.design, lef);
    placed.timing = Some(timing);
    placed.measured = Some(report);
    Ok(placed)
}

/// A placed design's wires: its global routes, the wires drawn from
/// them, and its timing with them
#[derive(Debug, Clone)]
pub struct Wires {
    pub routed: route::Routed,
    /// With detailed routing
    pub wired: Option<wiring::Wired>,
    /// With detailed routing: every time the wires were drawn, in
    /// order. The first draws all of them; each later one follows a
    /// repair on the wires and draws what the repair touched, and the
    /// wires of a repair that was taken back are not the design's
    pub passes: Vec<WiringPass>,
    /// The design timed with the wires as drawn, or else as the global
    /// routes lay them; `None` for a design with nothing to time against
    pub timing: Option<TimingReport>,
    /// With drawn wires: worst setup and hold slack, in picoseconds, with
    /// the wires as the global routes lay them
    pub global_slack_ps: Option<(Option<f64>, Option<f64>)>,
    /// With `repair_options` and a timed design: what repair did where
    /// a net was slower than the target on these wires
    pub repair: Option<MeasuredRepair>,
    /// With hold options and a timed design: what hold repair did where
    /// data came too early on these wires
    pub hold: Option<HoldReport>,
    /// With `repair_options`, clock trees and a timed design: what was
    /// done where a net of a tree was slower on these wires than the
    /// trees were built to
    pub clocks: Option<ClockRepair>,
    /// With drawn wires and an antenna diode in the library: what was
    /// done where a gate bore more metal than the antenna rules allow
    /// after the router had done what it could
    pub antennas: Option<AntennaRepair>,
    /// With `repair_options`, on a design placed for timing that failed
    /// a setup check on these wires: what sizing its cells again did
    pub sized: Option<RoutedSizing>,
}

/// What sizing for timing on the wires did (see [`route_and_repair`])
#[derive(Debug, Clone, Default, PartialEq)]
pub struct RoutedSizing {
    /// Worst setup slack and total negative slack, in picoseconds, on
    /// the wires before any cell was changed, and at the end
    pub before_ps: (f64, f64),
    pub after_ps: (f64, f64),
    /// Rounds that were kept, and the cells they replaced by faster
    /// ones of their kind
    pub rounds: usize,
    pub sized: usize,
    /// Rounds routed and measured that were not kept
    pub not_kept: usize,
    /// Rounds that were not routed: the same cells as a round tried
    /// before, or clearly worse already with the wires as placement
    /// estimates them
    pub not_routed: usize,
    /// The rows had no room for the cells a round wanted
    pub no_room: bool,
    /// The share of the worst slack below which the next round sizes a
    /// path's cells (see [`place_for_timing`])
    share: f64,
}

/// What putting antenna diodes beside gates did (see
/// [`antenna::add_diodes`])
#[derive(Debug, Clone, Default, PartialEq)]
pub struct AntennaRepair {
    /// Gates over a limit on the wires as first drawn
    pub over: usize,
    /// Diodes added, and the rounds that added them: each is followed
    /// by routing the nets it touched and measuring again
    pub diodes: usize,
    pub rounds: usize,
    /// The rows had no room for the diodes a round wanted
    pub no_room: bool,
}

/// Rounds of putting diodes beside the gates that bear too much metal,
/// each followed by routing their nets and measuring again
const ANTENNA_DIODE_ROUNDS: usize = 8;

/// One round of antenna diodes against what the wires of `design` come
/// to (see [`antenna::add_diodes`]), with the changed netlist carried
/// onto the placement, where every cell stays as it is. `None` when
/// there is nothing to do or nothing to do it with: no wires drawn, no
/// diode in the library, no gate over a limit, the rounds used up, or no
/// room in the rows.
fn antenna_round(
    netlist: &skalp_lir::GateNetlist,
    library: &skalp_lir::TechLibrary,
    lef: &Lef,
    design: &Design,
    laid: &Laid,
    so_far: &mut Option<AntennaRepair>,
) -> Result<Option<(skalp_lir::GateNetlist, Design)>> {
    let Some(wired) = &laid.wired else {
        return Ok(None);
    };
    if library
        .find_cells_by_function(&skalp_lir::tech_library::CellFunction::Diode)
        .is_empty()
    {
        return Ok(None);
    }
    let found = antenna::check(design, lef, wired);
    let so_far = so_far.get_or_insert_with(|| AntennaRepair {
        over: found.over(),
        ..Default::default()
    });
    log::debug!(
        "antenna diodes: {} gates over a limit after {} rounds and {} diodes",
        found.over(),
        so_far.rounds,
        so_far.diodes
    );
    if found.findings.is_empty() || so_far.rounds >= ANTENNA_DIODE_ROUNDS || so_far.no_room {
        return Ok(None);
    }
    let mut candidate = netlist.clone();
    let view = view_of(netlist, library)?;
    let round = antenna::add_diodes(&mut candidate, library, &view, design, lef, &found.findings);
    if round.added == 0 {
        return Ok(None);
    }
    let view = view_of(&candidate, library)?;
    let next = match carry_over(&view, lef, design, &round.hints, &[], true) {
        Ok(next) => next,
        Err(AsicError::Full(_)) => {
            so_far.no_room = true;
            return Ok(None);
        }
        Err(other) => return Err(other),
    };
    let violations = check::check(&next, lef);
    if !violations.is_empty() {
        return Err(AsicError::Design(format!(
            "the placement is not legal after antenna diodes were added (a defect in the \
             placer): {}",
            violations
                .iter()
                .take(5)
                .map(String::as_str)
                .collect::<Vec<_>>()
                .join("; ")
        )));
    }
    so_far.rounds += 1;
    so_far.diodes += round.added;
    Ok(Some((candidate, next)))
}

/// What mending the clock trees on their wires did (see
/// [`clock_tree::mend`])
#[derive(Debug, Clone, Default, PartialEq)]
pub struct ClockRepair {
    /// The slowest transition the trees were built to, in picoseconds,
    /// and what their nets are mended to (that less the margin of
    /// [`RepairOptions::margin`])
    pub max_slew_ps: f64,
    pub repaired_to_ps: f64,
    /// Clock nets measured slower than they are mended to before anything
    /// was changed
    pub slow: usize,
    /// Buffers changed for a stronger cell, copies put beside buffers,
    /// and buffers added over the copies of a clock's first buffer
    pub resized: usize,
    pub copies: usize,
    pub added: usize,
    /// Rounds that changed the netlist: each is followed by routing what
    /// it touched and measuring again
    pub rounds: usize,
    /// Clock nets still slower than the trees were built to at the end,
    /// with their slowest transition in picoseconds, the slowest first
    pub still_slow: Vec<(String, f64)>,
    /// The rows had no room for the cells a round wanted
    pub no_room: bool,
}

impl Wires {
    /// The report of the wires as drawn: every time they were drawn,
    /// then what [`wiring::Wired::text`] says of them as they are
    pub fn wiring_text(&self, design: &Design) -> Option<String> {
        use std::fmt::Write as _;
        let wired = self.wired.as_ref()?;
        let mut out = String::new();
        let _ = writeln!(out, "Passes of detailed routing: {}", self.passes.len());
        for (index, pass) in self.passes.iter().enumerate() {
            let _ = writeln!(out, "  {}: {}", index + 1, pass.text());
        }
        out.push_str(&wired.text(design, &self.routed));
        Some(out)
    }
}

impl WiringPass {
    /// The pass in a line
    pub fn text(&self) -> String {
        let mut out = format!(
            "{:.1} s, {} nets, {} kept as drawn, {} taken up and routed again ({} of them in part)",
            self.seconds, self.nets, self.kept, self.reroutes, self.in_part
        );
        if self.unrouted > 0 {
            out.push_str(&format!(", {} not routed", self.unrouted));
        }
        if self.for_antennas > 0 {
            out.push_str(&format!(
                ", {} routed again for the antenna rules",
                self.for_antennas
            ));
        }
        out
    }
}

/// One time a design's wires were drawn
#[derive(Debug, Clone, Copy, PartialEq)]
pub struct WiringPass {
    /// How long it took, in seconds
    pub seconds: f64,
    /// Nets with wires at its end
    pub nets: usize,
    /// Of them, the nets that kept the wires they had before it
    pub kept: usize,
    /// How often a net was taken up and routed again, and how often
    /// only in part
    pub reroutes: usize,
    pub in_part: usize,
    /// Nets it could not route
    pub unrouted: usize,
    /// How often a net was routed again for the antenna rules (see
    /// [`wiring::Wired::for_antennas`])
    pub for_antennas: usize,
}

/// A design's wires as one routing left them: what [`lay`] returns
struct Laid {
    routed: route::Routed,
    wired: Option<wiring::Wired>,
    timing: Option<TimingReport>,
    global_slack_ps: Option<(Option<f64>, Option<f64>)>,
}

/// What every routing of one design has in common
struct Laying<'a> {
    library: &'a skalp_lir::TechLibrary,
    lef: &'a Lef,
    constraints: &'a skalp_lir::timing_constraints::TimingConstraints,
    options: TimingOptions<'a>,
    /// Whether the design has clocks to time it against
    timed: bool,
    /// Every time the wires were drawn so far
    passes: std::cell::RefCell<Vec<WiringPass>>,
    /// Whether the wires are drawn, or the global routes all there is
    detailed: bool,
}

impl Laying<'_> {
    /// Route `design` and time it with its wires. With `earlier` (the
    /// design as last routed, and its wires) every net keeps the global
    /// route and the wires it had there, where nothing about it changed.
    fn lay(
        &self,
        netlist: &skalp_lir::GateNetlist,
        design: &Design,
        earlier: Option<(&Design, &Laid)>,
        options: &TimingOptions,
    ) -> Result<Laid> {
        self.lay_with(netlist, design, earlier, options, false)
    }

    /// The same; with `trial` the wires are drawn sparingly (see
    /// [`wiring::WiringOptions::sparing`]): for a change that is given
    /// up where its nets find no way
    fn lay_with(
        &self,
        netlist: &skalp_lir::GateNetlist,
        design: &Design,
        earlier: Option<(&Design, &Laid)>,
        options: &TimingOptions,
        trial: bool,
    ) -> Result<Laid> {
        // Each net of the design now is the net of that name then
        let then: Vec<Option<usize>> = match earlier {
            Some((before, _)) => {
                let by_name: HashMap<&str, usize> = before
                    .nets
                    .iter()
                    .enumerate()
                    .map(|(index, net)| (net.name.as_str(), index))
                    .collect();
                design
                    .nets
                    .iter()
                    .map(|net| by_name.get(net.name.as_str()).copied())
                    .collect()
            }
            None => Vec::new(),
        };
        let routed = route::route_keeping(
            design,
            self.lef,
            &route::RouteOptions::default(),
            earlier.map(|(_, laid)| (&laid.routed, then.as_slice())),
        )?;
        let mut timing = match self.timed {
            true => time_routed(
                netlist,
                self.library,
                self.lef,
                design,
                &routed,
                self.constraints,
                options,
            )?,
            false => None,
        };
        let (mut wired, mut global_slack_ps) = (None, None);
        if self.detailed {
            let started = std::time::Instant::now();
            let keep = match earlier {
                Some((
                    before,
                    Laid {
                        routed: routes,
                        wired: Some(wires),
                        ..
                    },
                )) => Some(wires_to_keep(
                    (before, routes, wires),
                    (design, &routed),
                    &then,
                )),
                _ => None,
            };
            let drawn = wiring::wire_keeping(
                design,
                self.lef,
                &routed,
                &wiring::WiringOptions {
                    sparing: trial,
                    ..Default::default()
                },
                keep.as_ref(),
            )?;
            let wiring_seconds = started.elapsed().as_secs_f64();
            self.passes.borrow_mut().push(WiringPass {
                seconds: wiring_seconds,
                nets: drawn.nets.iter().flatten().count(),
                kept: drawn.kept,
                reroutes: drawn.reroutes,
                in_part: drawn.in_part,
                unrouted: drawn.unrouted.len(),
                for_antennas: drawn.for_antennas,
            });
            log::debug!(
                "detailed routing: {wiring_seconds:.1} s, {} nets kept as drawn, {} routed again",
                drawn.kept,
                drawn.reroutes
            );
            if let Some(global) = &timing {
                global_slack_ps = Some((global.setup.worst_ps, global.hold.worst_ps));
                timing = time_wired(
                    netlist,
                    self.library,
                    self.lef,
                    design,
                    &routed,
                    &drawn,
                    self.constraints,
                    options,
                )?;
            }
            wired = Some(drawn);
        }
        Ok(Laid {
            routed,
            wired,
            timing,
            global_slack_ps,
        })
    }

    /// Time `design` again with the wires it has
    fn time(
        &self,
        netlist: &skalp_lir::GateNetlist,
        design: &Design,
        laid: &Laid,
        options: &TimingOptions,
    ) -> Result<Option<TimingReport>> {
        if !self.timed {
            return Ok(None);
        }
        match &laid.wired {
            Some(wired) => time_wired(
                netlist,
                self.library,
                self.lef,
                design,
                &laid.routed,
                wired,
                self.constraints,
                options,
            ),
            None => time_routed(
                netlist,
                self.library,
                self.lef,
                design,
                &laid.routed,
                self.constraints,
                options,
            ),
        }
    }
}

/// Route a placed design (global routes, and with `detailed` the wires
/// drawn from them), time it with those wires, and with `repair_options`
/// repair what is slower than the target on them, and with `hold` what
/// comes too early on them.
///
/// Until the wires are there, every transition is an estimate: a net
/// that load repair left just within the target can be over it once its
/// real wire is weighed, and the nets with the most pins are the ones
/// whose wire is hardest to foresee. Each net measured slower than the
/// target on its wires is repaired as [`repair_measured`] does it, the
/// new cells are put in the rows, and the design is routed and timed
/// again, for up to four rounds. Routed again are the nets the repair
/// touched: the others keep their global routes
/// ([`route::route_keeping`]) and, where their pins stand as they did,
/// their wires ([`wiring::wire_keeping`]).
///
/// The clock trees are built on estimated wires too. With the loads as
/// they will be, each net of a tree that is slower on its wires than
/// the trees were built to, less the margin of the repair options, is
/// mended as [`clock_tree::mend`] does it (a stronger cell for its whole
/// level, or the level split once more), routed and measured again the
/// same way, for up to four rounds, and the trees' report is of the
/// trees as they are then.
///
/// The hold checks are estimates until then just the same, and a repair
/// of the loads or the trees after routing moves what [`repair_hold`]
/// decided on.
/// With `hold`, the ends whose data comes too early on the wires get
/// delay as [`repair_hold`] adds it, each round routed (the same way:
/// only what it touched) and timed on its wires before it is kept, for
/// up to [`MAX_ROUTED_HOLD_TRIES`] routings.
///
/// `placed` comes back with the design as routed, and its estimated
/// timing is of that design.
#[allow(clippy::too_many_arguments)]
pub fn route_and_repair(
    netlist: &mut skalp_lir::GateNetlist,
    library: &skalp_lir::TechLibrary,
    lef: &Lef,
    placed: &mut Placed,
    repair_options: Option<&RepairOptions>,
    hold: Option<&HoldOptions>,
    constraints: &skalp_lir::timing_constraints::TimingConstraints,
    timing_options: &TimingOptions,
    detailed: bool,
) -> Result<Wires> {
    let propagated = placed.timing.as_ref().is_some_and(|t| t.propagated);
    let options = TimingOptions {
        propagated,
        ..*timing_options
    };
    let laying = Laying {
        library,
        lef,
        constraints,
        options,
        timed: placed.timing.is_some(),
        passes: std::cell::RefCell::new(Vec::new()),
        detailed,
    };
    // The target, and what is repaired to: the target less the margin
    let slew_ps = match repair_options {
        Some(repair_options) => Some((
            repair::slew_target_ps(library, repair_options)?,
            repair::repair_to_ps(library, repair_options)?,
        )),
        None => None,
    };
    // The same for the nets of the clock trees, against the limit the
    // trees were built to
    let clock_slew_ps = match (repair_options, placed.clock_trees.as_ref()) {
        (Some(repair_options), Some(trees)) => Some((
            trees.max_slew_ps,
            trees.max_slew_ps * (1.0 - repair_options.margin),
        )),
        _ => None,
    };
    let mut report: Option<MeasuredRepair> = None;
    let mut clocks: Option<ClockRepair> = None;
    let mut antennas: Option<AntennaRepair> = None;
    let mut sized: Option<RoutedSizing> = None;
    let mut laid = laying.lay(netlist, &placed.design, None, &options)?;
    loop {
        // Whether anything is slower than the target on these wires, and
        // can be repaired
        let mut round = None;
        if let (Some(repair_options), Some((slew_ps, aim_ps)), Some(now)) =
            (repair_options, slew_ps, laid.timing.as_ref())
        {
            let slow = slow_nets(&placed.design, now, aim_ps);
            let heavy = heavy_nets(&placed.design, now);
            let so_far = report.get_or_insert_with(|| MeasuredRepair {
                max_slew_ps: slew_ps,
                repaired_to_ps: aim_ps,
                slow: slow.len(),
                heavy: heavy.len(),
                ..Default::default()
            });
            if !(slow.is_empty() && heavy.is_empty()) && so_far.rounds < MAX_MEASURED_ROUNDS {
                round = match measured_round(
                    netlist,
                    library,
                    lef,
                    &placed.design,
                    now,
                    repair_options,
                    true,
                ) {
                    Ok(round) => round,
                    Err(AsicError::Full(_)) => {
                        so_far.no_room = true;
                        None
                    }
                    Err(other) => return Err(other),
                };
            }
            if round.is_none() {
                so_far.still_slow = slow_nets(&placed.design, now, slew_ps);
            }
        }
        let mut next = None;
        if let Some((candidate, design, round)) = round {
            if let Some(so_far) = report.as_mut() {
                so_far.rounds += 1;
                so_far.resized += round.resized;
                so_far.buffers += round.buffers;
                so_far.copies += round.copies;
            }
            next = Some((candidate, design));
        } else if let (Some(repair_options), Some((limit_ps, aim_ps)), Some(now)) =
            (repair_options, clock_slew_ps, laid.timing.as_ref())
        {
            // With the loads as they will be, the clock trees: a net of
            // one that is slower on its wires than the tree was built to
            let slow = slow_among(&placed.design, now, aim_ps, true);
            let so_far = clocks.get_or_insert_with(|| ClockRepair {
                max_slew_ps: limit_ps,
                repaired_to_ps: aim_ps,
                slow: slow.len(),
                ..Default::default()
            });
            let mut round = None;
            if !slow.is_empty() && so_far.rounds < CLOCK_TREE_ROUNDS {
                round = match clock_round(
                    netlist,
                    library,
                    lef,
                    &placed.design,
                    now,
                    repair_options,
                    aim_ps,
                ) {
                    Ok(round) => round,
                    Err(AsicError::Full(_)) => {
                        so_far.no_room = true;
                        None
                    }
                    Err(other) => return Err(other),
                };
            }
            match round {
                Some((candidate, design, round)) => {
                    so_far.rounds += 1;
                    so_far.resized += round.resized;
                    so_far.copies += round.copies;
                    so_far.added += round.added;
                    if let Some(trees) = placed.clock_trees.as_mut() {
                        for (clock, level, cell, count) in round.levels {
                            let Some(tree) = trees.trees.iter_mut().find(|t| t.net == clock) else {
                                continue;
                            };
                            if level < tree.levels.len() {
                                tree.levels[level] = (cell, count);
                            } else if level == tree.levels.len() {
                                tree.levels.push((cell, count));
                            }
                        }
                    }
                    next = Some((candidate, design));
                }
                None => so_far.still_slow = slow_among(&placed.design, now, limit_ps, true),
            }
        }
        // With loads and trees as they will be, the gates that bear
        // more metal than the antenna rules allow
        if next.is_none() {
            next = antenna_round(netlist, library, lef, &placed.design, &laid, &mut antennas)?;
        }
        let Some((candidate, design)) = next else {
            // With everything within its limits, the setup checks: the
            // cells on the paths that fail on these wires, sized again
            let (Some(repair_options), true) = (repair_options, placed.for_timing.timing_driven)
            else {
                break;
            };
            let aims = (
                slew_ps.map(|(_, aim_ps)| aim_ps),
                clock_slew_ps.map(|(_, aim_ps)| aim_ps),
            );
            let Some((candidate, design, sized_laid)) = sized_on_wires(
                netlist,
                library,
                lef,
                &placed.design,
                &laid,
                &laying,
                repair_options,
                aims,
                &mut sized,
            )?
            else {
                break;
            };
            *netlist = candidate;
            placed.design = design;
            finish_report(&mut placed.placement, &placed.design, lef);
            placed.timing =
                time_placed(netlist, library, lef, &placed.design, constraints, &options)?;
            laid = sized_laid;
            continue;
        };
        *netlist = candidate;
        let before = std::mem::replace(&mut placed.design, design);
        finish_report(&mut placed.placement, &placed.design, lef);
        placed.timing = time_placed(netlist, library, lef, &placed.design, constraints, &options)?;
        laid = laying.lay(netlist, &placed.design, Some((&before, &laid)), &options)?;
    }
    // The hold checks on these wires
    let mut held = None;
    if let (Some(hold), true) = (hold, laid.timing.is_some()) {
        let mut ground = OnWires {
            laying: &laying,
            laid,
            tried: None,
        };
        let done = hold_rounds(netlist, library, lef, placed, hold, &options, &mut ground)?;
        laid = ground.laid;
        if let Some((done, timed)) = done {
            if done.rounds > 0 {
                finish_report(&mut placed.placement, &placed.design, lef);
                placed.timing =
                    time_placed(netlist, library, lef, &placed.design, constraints, &options)?;
                // The delay cells' nets are held to the same transition
                // as every other: say so where one is not
                if let (Some(report), Some((slew_ps, _))) = (report.as_mut(), slew_ps) {
                    report.still_slow = slow_nets(&placed.design, &timed, slew_ps);
                }
                if let Some(clocks) = clocks.as_mut() {
                    clocks.still_slow =
                        slow_among(&placed.design, &timed, clocks.max_slew_ps, true);
                }
                laid.timing = Some(timed);
            }
            held = Some(done);
        }
    }
    // The delay cells have wires too, and their nets gates: the same
    // once more for what the hold repair drew
    let mut after_hold = false;
    while let Some((candidate, design)) =
        antenna_round(netlist, library, lef, &placed.design, &laid, &mut antennas)?
    {
        *netlist = candidate;
        let before = std::mem::replace(&mut placed.design, design);
        finish_report(&mut placed.placement, &placed.design, lef);
        placed.timing = time_placed(netlist, library, lef, &placed.design, constraints, &options)?;
        laid = laying.lay(netlist, &placed.design, Some((&before, &laid)), &options)?;
        after_hold = true;
    }
    if let (true, Some(timed)) = (after_hold, laid.timing.as_ref()) {
        if let (Some(report), Some((slew_ps, _))) = (report.as_mut(), slew_ps) {
            report.still_slow = slow_nets(&placed.design, timed, slew_ps);
        }
        if let Some(clocks) = clocks.as_mut() {
            clocks.still_slow = slow_among(&placed.design, timed, clocks.max_slew_ps, true);
        }
    }
    Ok(Wires {
        antennas,
        routed: laid.routed,
        wired: laid.wired,
        passes: laying.passes.into_inner(),
        timing: laid.timing,
        global_slack_ps: laid.global_slack_ps,
        repair: report,
        hold: held,
        clocks,
        sized,
    })
}

/// A round of sizing on the wires is routed only if the wires as
/// placement estimates them do not time it worse than the design as it
/// is by more than this, in picoseconds: routing is the dear part of a
/// round, and the estimate tells most of the rounds apart that are not
/// kept. (Measured on 66 rounds of sky130, gf180mcu and IHP builds at
/// rates they fail: the estimate and the wires agreed on a round's gain
/// or loss within some 20 ps for all but two; of the 31 rounds the
/// estimate timed worse by more than 6.8 ps none was kept, and the 16
/// that were kept it timed between 2.6 ps worse and 120 ps better.)
const MOST_ESTIMATED_LOSS_PS: f64 = 5.0;

/// One kept round of sizing for timing on the wires of `design`, or
/// `None` when the design meets its setup checks on them or no round
/// that was tried is better.
///
/// A round is [`repair::speed_round`]'s, on the slack each net has on
/// its wires: the drivers on the failing paths are replaced by faster
/// cells of their kind. The cells stay where they are (one that is
/// wider now takes the nearest room), the nets the round touched are
/// routed again (sparingly: other nets' wires give way to them only so
/// often, see [`wiring::WiringOptions::sparing`]) and the design is
/// timed on its wires. The round is kept
/// if that is better (worst setup slack, then total negative slack)
/// and nothing is the worse for it: no more nets slower than the
/// transitions they are repaired to (`aims`: the others', the clock
/// trees'), no more nets without wires, no more gates that bear more
/// metal than the antenna rules allow. A round that is not kept takes
/// the worse half of the paths next, as before placement
/// ([`place_for_timing`]); `so_far` counts all of them, over all calls,
/// up to [`MAX_SPEED_ROUNDS`] routings. A round is not routed at all
/// where it changes the same cells as one already tried, or where the
/// wires as estimated time it clearly worse
/// ([`MOST_ESTIMATED_LOSS_PS`]).
#[allow(clippy::too_many_arguments)]
fn sized_on_wires(
    netlist: &skalp_lir::GateNetlist,
    library: &skalp_lir::TechLibrary,
    lef: &Lef,
    design: &Design,
    laid: &Laid,
    laying: &Laying,
    repair_options: &RepairOptions,
    aims: (Option<f64>, Option<f64>),
    so_far: &mut Option<RoutedSizing>,
) -> Result<Option<(skalp_lir::GateNetlist, Design, Laid)>> {
    let figures = |timing: &TimingReport| {
        (
            timing.setup.worst_ps.unwrap_or(f64::INFINITY),
            timing.setup.total_negative_ps,
        )
    };
    let Some(now) = laid.timing.as_ref().filter(|now| figures(now).0 < 0.0) else {
        return Ok(None);
    };
    let best = figures(now);
    let so_far = so_far.get_or_insert_with(|| RoutedSizing {
        before_ps: best,
        after_ps: best,
        ..Default::default()
    });
    // What a round may not make worse
    let slow = |design: &Design, timing: &TimingReport| {
        (
            aims.0
                .map_or(0, |aim_ps| slow_nets(design, timing, aim_ps).len()),
            aims.1
                .map_or(0, |aim_ps| slow_among(design, timing, aim_ps, true).len()),
        )
    };
    let unrouted = |laid: &Laid| laid.wired.as_ref().map_or(0, |wired| wired.unrouted.len());
    // Gates that bear more metal than the antenna rules allow
    let over = |design: &Design, laid: &Laid| {
        laid.wired
            .as_ref()
            .map_or(0, |wired| antenna::check(design, lef, wired).over())
    };
    let (slow_now, unrouted_now) = (slow(design, now), unrouted(laid));
    let over_now = over(design, laid);
    let view = view_of(netlist, library)?;
    // The worst setup slack with the wires as placement estimates them
    let estimate = |netlist: &skalp_lir::GateNetlist, design: &Design| -> Result<f64> {
        Ok(time_placed(
            netlist,
            library,
            lef,
            design,
            laying.constraints,
            &laying.options,
        )?
        .map_or(f64::INFINITY, |timing| figures(&timing).0))
    };
    let estimated_now = estimate(netlist, design)?;
    let mut tried: Vec<Vec<String>> = Vec::new();
    while so_far.rounds + so_far.not_kept < MAX_SPEED_ROUNDS && !so_far.no_room {
        let mut candidate = netlist.clone();
        let round = repair::speed_round(
            &mut candidate,
            library,
            &view,
            design,
            lef,
            repair_options,
            &now.net_slack_ps,
            best.0 * so_far.share,
        )?;
        if !round.changed() {
            break;
        }
        let next = match carry_over(
            &view_of(&candidate, library)?,
            lef,
            design,
            &round.hints,
            &[],
            true,
        ) {
            Ok(next) => next,
            Err(AsicError::Full(_)) => {
                so_far.no_room = true;
                break;
            }
            Err(other) => return Err(other),
        };
        let violations = check::check(&next, lef);
        if !violations.is_empty() {
            return Err(AsicError::Design(format!(
                "the placement is not legal after sizing for timing on the wires (a defect in \
                 the placer): {}",
                violations
                    .iter()
                    .take(5)
                    .map(String::as_str)
                    .collect::<Vec<_>>()
                    .join("; ")
            )));
        }
        // Routing is the dear part of a round: one that is the same
        // as one tried, or that the wires as estimated already time
        // clearly worse, is not routed
        let cells: Vec<String> = candidate
            .cells
            .iter()
            .map(|cell| cell.cell_type.clone())
            .collect();
        let estimated = estimate(&candidate, &next)?;
        log::debug!(
            "sizing for timing on the wires: {} cells (paths below {:.1} ps), by the estimate \
             setup {:.1} ps (was {:.1})",
            round.resized,
            best.0 * so_far.share,
            estimated,
            estimated_now
        );
        if tried.contains(&cells) || estimated < estimated_now - MOST_ESTIMATED_LOSS_PS {
            so_far.not_routed += 1;
            if so_far.share > 0.8 {
                break;
            }
            so_far.share = (1.0 + so_far.share) / 2.0;
            continue;
        }
        tried.push(cells);
        let then = laying.lay_with(
            &candidate,
            &next,
            Some((design, laid)),
            &laying.options,
            true,
        )?;
        let Some(timed) = then.timing.as_ref() else {
            break;
        };
        let new = figures(timed);
        let (slow_then, unrouted_then) = (slow(&next, timed), unrouted(&then));
        let over_then = over(&next, &then);
        log::debug!(
            "sizing for timing on the wires: {} cells (paths below {:.1} ps), setup {:.1} ps \
             (was {:.1}), total negative {:.1} (was {:.1}), slow nets {slow_then:?} (were \
             {slow_now:?}), unrouted {unrouted_then} (were {unrouted_now}), gates over an antenna \
             limit {over_then} (were {over_now})",
            round.resized,
            best.0 * so_far.share,
            new.0,
            best.0,
            new.1,
            best.1
        );
        let better = new.0 > best.0 + SMALLEST_TIMING_GAIN_PS
            || (new.0 >= best.0 && new.1 > best.1 + SMALLEST_TIMING_GAIN_PS);
        if better
            && slow_then.0 <= slow_now.0
            && slow_then.1 <= slow_now.1
            && unrouted_then <= unrouted_now
            && over_then <= over_now
        {
            so_far.rounds += 1;
            so_far.sized += round.resized;
            so_far.after_ps = new;
            return Ok(Some((candidate, next, then)));
        }
        so_far.not_kept += 1;
        if so_far.share > 0.8 {
            break;
        }
        so_far.share = (1.0 + so_far.share) / 2.0;
    }
    Ok(None)
}

/// The wires of an earlier routing that a design changed since may
/// keep: those of each net that has the same pins in the same places
/// (the same cells, where and as they stood, and the same ports) and
/// the same global route. `then` gives each net's index in the earlier
/// design.
fn wires_to_keep(
    (before, routes, wires): (&Design, &route::Routed, &wiring::Wired),
    (design, routed): (&Design, &route::Routed),
    then: &[Option<usize>],
) -> wiring::Keep {
    let same_pin = |old: &NetPin, new: &NetPin| match (old, new) {
        (NetPin::Port(old), NetPin::Port(new)) => {
            let (old, new) = (&before.pins[*old], &design.pins[*new]);
            (&old.name, &old.layer, old.shape, old.x, old.y)
                == (&new.name, &new.layer, new.shape, new.x, new.y)
        }
        (
            NetPin::Cell {
                component: old,
                pin: old_pin,
            },
            NetPin::Cell {
                component: new,
                pin: new_pin,
            },
        ) => {
            let (old, new) = (&before.components[*old], &design.components[*new]);
            old_pin == new_pin
                && (&old.name, &old.cell, old.x, old.y, old.orient)
                    == (&new.name, &new.cell, new.x, new.y, new.orient)
        }
        _ => false,
    };
    let astray: std::collections::HashSet<usize> = wires.astray.iter().copied().collect();
    let (mut moved, mut rerouted) = (0, 0);
    let mut keep = wiring::Keep {
        vias: wires.vias.clone(),
        nets: vec![None; design.nets.len()],
        astray: vec![false; design.nets.len()],
        parts: vec![None; design.nets.len()],
    };
    for (index, net) in design.nets.iter().enumerate() {
        let Some(old) = then.get(index).copied().flatten() else {
            continue;
        };
        let Some(drawn) = wires.nets.get(old).and_then(|drawn| drawn.as_ref()) else {
            continue;
        };
        let was = &before.nets[old];
        let same_pins = was.pins.len() == net.pins.len()
            && was
                .pins
                .iter()
                .zip(&net.pins)
                .all(|(old, new)| same_pin(old, new));
        let same_route = match (&routes.nets[old], &routed.nets[index]) {
            (Some(old), Some(new)) => old.steps == new.steps && old.ends == new.ends,
            (None, None) => true,
            _ => false,
        };
        if same_pins && same_route {
            keep.nets[index] = Some(drawn.clone());
            keep.parts[index] = wires.parts.get(old).cloned().flatten();
            keep.astray[index] = astray.contains(&old);
        } else {
            moved += usize::from(!same_pins);
            rerouted += usize::from(same_pins && !same_route);
        }
    }
    log::debug!(
        "wires to keep: {} of {} nets; {moved} have a pin that moved or changed, {rerouted} \
         more a new global route",
        keep.nets.iter().flatten().count(),
        design.nets.len()
    );
    keep
}

/// Rounds of placing again with the nets weighed by how little time
/// their paths have to spare
const MAX_TIMING_ROUNDS: usize = 8;

/// At most this many rounds of sizing for timing before placement for
/// timing: each sizes every driver on a failing path one step
const MAX_SPEED_ROUNDS: usize = 12;

/// Each round a net on the longest path has its weight multiplied by one
/// more than this; a net with a whole path's delay to spare keeps its own
const CRITICAL_NET_GAIN: f64 = 4.0;

/// How sharply a net's share of that falls off with its slack: the gain
/// goes with this power of how critical the net is (1 on the worst path,
/// 0 with the longest path's whole delay to spare), so that the nets
/// pulled shorter are the few that decide the timing
const CRITICALITY_POWER: i32 = 4;

/// How finely a net's criticality is told apart when it is weighed for
/// placement: in steps of a part in this many. Timing is worked out with
/// exponentials and powers, which two machines' mathematics libraries
/// give in the last digit differently; a placement made from weights
/// that differ in their last digit comes out another placement, some
/// tens of picoseconds better or worse, by chance. In steps this coarse
/// two machines weigh every net alike (a net would have to lie within
/// that last digit of the middle between two steps not to), and a
/// thousandth of a path's delay is far below what the weights tell apart
const CRITICALITY_STEPS: f64 = 1024.0;

/// How critical a net is for placement, from 0 (a whole path's delay
/// to spare, or no check beyond it) to 1 (on the worst path): by how
/// much of the longest path's delay its slack is above the worst, in
/// steps of [`CRITICALITY_STEPS`]
fn criticality(slack_ps: Option<f64>, worst_ps: f64, longest_path_ps: f64) -> f64 {
    let critical = slack_ps.map_or(0.0, |slack| {
        (1.0 - (slack - worst_ps) / longest_path_ps).clamp(0.0, 1.0)
    });
    (critical * CRITICALITY_STEPS).round() / CRITICALITY_STEPS
}

/// A placement for timing may leave this share of the tracks its wires
/// take over all crossings beyond what the crossings have, as global
/// routing counts them: a detailed router finds those few a way by
/// letting nets leave their plan. (Measured on sky130 and IHP: a build
/// with 0.07% beyond routes as quickly as with none; one with 3% took
/// three times as long; with about 5 to 7% the router did not finish
/// in a quarter of an hour.)
const MOST_WIRES_OVER: f64 = 0.01;

/// A round must gain at least this much worst slack (or, at the same
/// worst slack, total negative slack) to be kept, in picoseconds
const SMALLEST_TIMING_GAIN_PS: f64 = 1.0;

/// A step of changing cells for timing: faster cells, or buffers before
/// the readers a failing net does not wait for
#[derive(Debug, Clone, Copy, PartialEq)]
enum Step {
    Size,
    Part,
}

/// What placing for timing did
#[derive(Debug, Clone, Default)]
pub struct TimingPlacementReport {
    /// The round whose placement is returned: 0 for the placement for
    /// wirelength alone
    pub rounds: usize,
    /// Worst setup slack and total negative slack, in picoseconds, of the
    /// placement for wirelength alone, and at the end
    pub before_ps: Option<(f64, f64)>,
    pub after_ps: Option<(f64, f64)>,
    /// Half-perimeter wirelength in microns of the placement for
    /// wirelength alone: what the timing gained was paid for with (the
    /// final figure is in the [`PlacementReport`])
    pub wirelength_before_um: f64,
    /// Cells on failing paths replaced by faster ones of their kind
    /// before any placement for timing (see [`repair::speed_round`]),
    /// and the worst setup slack and total negative slack that left
    pub sized: usize,
    pub sized_ps: Option<(f64, f64)>,
    /// Buffers put before readers with slack to spare on failing nets
    /// (see [`repair::part_round`]); `sized_ps` is what is left after
    /// both
    pub parted: usize,
    /// The rows had no room for the cells a round of sizing wanted
    pub no_room: bool,
    /// A placement that timed better was not kept: its wires did not
    /// fit the tracks, as global routing counts them
    pub crowded: bool,
    /// Cells sized and buffers added for timing that were taken back:
    /// with them the rows had no room to place the design again, and
    /// without them the design placed again times better (`sized` and
    /// `parted` do not count them)
    pub taken_back: (usize, usize),
    /// Whether the design was placed for timing at all: the steps after
    /// placement change cells for timing only where it was
    pub timing_driven: bool,
}

/// A netlist placed, with what each step reports
#[derive(Debug, Clone)]
pub struct Placed {
    pub design: Design,
    pub placement: PlacementReport,
    /// When the loads were repaired
    pub repair: Option<RepairReport>,
    /// When the design has clocks to time it against
    pub timing: Option<TimingReport>,
    pub for_timing: TimingPlacementReport,
    /// When the clock trees were built ([`build_clock_trees`])
    pub clock_trees: Option<ClockTreeReport>,
    /// When early data was looked for and delayed ([`repair_hold`])
    pub hold: Option<HoldReport>,
    /// When the loads were repaired against measured transitions on the
    /// wires as placement estimates them ([`repair_measured`])
    pub measured: Option<MeasuredRepair>,
}

/// What building the clock trees did
#[derive(Debug, Clone, Default)]
pub struct ClockTreeReport {
    /// The slew target the trees were built to, in picoseconds
    pub max_slew_ps: f64,
    /// The clocks that got buffers
    pub trees: Vec<clock_tree::Tree>,
    /// The design's timing before, with ideal clocks
    pub ideal: Option<TimingReport>,
    /// When a check failed with the first trees and they were built
    /// again tighter: what they started from. The trees here are those
    /// of all rounds that fail the least.
    pub tightened: Option<Tightened>,
    /// The rows had no room for the buffers of trees built again
    /// tighter: the trees here are the tightest there was room for
    pub no_room: bool,
}

/// Build the clock trees of a placed netlist (see [`clock_tree`]): the
/// buffers are added to the netlist and placed as near as they legally
/// fit to where the trees want them, and the design is timed again with
/// its clocks followed through the trees. `placed.timing` is then that
/// timing, and the timing with ideal clocks is kept in the report.
///
/// `clock_slew_ps` is the slowest transition a clock net may have; without
/// it, the target the loads are repaired to (see [`repair`]).
#[allow(clippy::too_many_arguments)]
pub fn build_clock_trees(
    netlist: &mut skalp_lir::GateNetlist,
    library: &skalp_lir::TechLibrary,
    lef: &Lef,
    placed: Placed,
    repair_options: &RepairOptions,
    clock_slew_ps: Option<f64>,
    constraints: &skalp_lir::timing_constraints::TimingConstraints,
    timing_options: &TimingOptions,
) -> Result<Placed> {
    let slew_ps = match clock_slew_ps {
        Some(slew_ps) if slew_ps > 0.0 => slew_ps,
        Some(slew_ps) => {
            return Err(AsicError::Design(format!(
                "a clock slew limit of {slew_ps} ps is not positive"
            )))
        }
        None => repair::slew_target_ps(library, repair_options)?,
    };
    let start = (netlist.clone(), placed);
    let mut aims: HashMap<String, f64> = HashMap::default();
    let (mut for_slew, mut for_timing) = (0, 0);
    // The best trees so far by what their timing fails, with the netlist
    // they are in
    let mut best: Option<(f64, usize, skalp_lir::GateNetlist, Placed)> = None;
    let mut first: Option<(f64, f64)> = None;
    // The trees built last, when they were slower than asked and are
    // being built again tighter: what stands if the rows have no room
    // for the tighter ones
    let mut last: Option<(skalp_lir::GateNetlist, Placed)> = None;
    let mut no_room = false;
    loop {
        *netlist = start.0.clone();
        let (mut placed, trees, ideal) = match clock_tree_round(
            netlist,
            library,
            lef,
            start.1.clone(),
            repair_options,
            slew_ps,
            &aims,
            constraints,
            timing_options,
        ) {
            Ok(round) => round,
            // Tighter trees are more buffers. Where the rows have no
            // room for them, the trees there was room for stand: those
            // kept so far, or else the ones this round was to better.
            // Only the first trees of all must fit
            Err(AsicError::Full(_)) if best.is_some() || last.is_some() => {
                no_room = true;
                if best.is_none() {
                    let (kept, placed) = last.take().expect("trees were built before");
                    best = Some((0.0, for_timing, kept, placed));
                }
                break;
            }
            Err(error) => return Err(error),
        };
        let measured = |net: &str| {
            placed
                .timing
                .iter()
                .flat_map(|timing| &timing.clocks)
                .find(|clock| clock.name == net)
                .and_then(|clock| clock.slew_ps)
        };
        // A tree is built to its limit on the wire its groups are
        // estimated to take, with each buffer at the middle of its group;
        // the tree as placed is what timing analysis measures. A clock
        // that comes out slower than the limit is built again from the
        // same placement, to a limit tighter by as much as it was over
        // than what its lowest level was built to bring.
        let mut over = false;
        for tree in &trees {
            log::debug!(
                "clock tree of {}: built to {:.1} ps, {:?} ps measured as placed",
                tree.net,
                tree.built_to_ps,
                measured(&tree.net)
            );
        }
        if for_slew + 1 < CLOCK_TREE_ROUNDS {
            for tree in &trees {
                if let Some(measured) = measured(&tree.net) {
                    if measured > slew_ps && !tree.overloaded && !tree.levels.is_empty() {
                        let aim = aims.entry(tree.net.clone()).or_insert(slew_ps);
                        *aim = clock_tree::tighter_aim(*aim, tree.built_to_ps, slew_ps, measured);
                        over = true;
                    }
                }
            }
        }
        if over {
            for_slew += 1;
            placed.clock_trees = Some(ClockTreeReport {
                max_slew_ps: slew_ps,
                trees,
                ideal,
                tightened: None,
                no_room: false,
            });
            last = Some((netlist.clone(), placed));
            continue;
        }
        last = None;
        // Within its limit a tree is as light as it can be. A lighter
        // tree is a later and less even clock; that is worth buffers only
        // when a check fails with it. Then the clocks of the failing
        // checks are built again to half the transition they have, while
        // that helps: the trees kept are those that fail the least.
        let (setup, hold): (f64, f64) = placed.timing.as_ref().map_or((0.0, 0.0), |timing| {
            (
                timing.setup.worst_ps.unwrap_or(0.0),
                timing.hold.worst_ps.unwrap_or(0.0),
            )
        });
        let short = setup.min(0.0) + hold.min(0.0);
        first.get_or_insert((setup, hold));
        let failing: std::collections::HashSet<&str> = placed
            .timing
            .iter()
            .flat_map(|timing| timing.setup.ends.iter().chain(&timing.hold.ends))
            .filter(|end| end.slack_ps < 0.0)
            .flat_map(|end| [end.launch.as_str(), end.capture.as_str()])
            .collect();
        let mut tighter = false;
        if short < 0.0 && for_timing < CLOCK_TREE_TIMING_ROUNDS {
            for tree in &trees {
                if !failing.contains(tree.net.as_str()) || tree.overloaded || tree.levels.is_empty()
                {
                    continue;
                }
                if let Some(measured) = measured(&tree.net) {
                    let aim = aims.entry(tree.net.clone()).or_insert(slew_ps);
                    *aim = aim.min(measured) / 2.0;
                    tighter = true;
                }
            }
        }
        // A tree built tighter that its source cannot drive is not one
        // to take for a check, whatever the check gains: where no buffer
        // drives more than two of the level below within the aim, it is
        // a buffer for every other flip-flop and levels of them above,
        // and early data is delayed for far less. The trees before it
        // stand.
        let beyond = for_timing > 0
            && trees
                .iter()
                .any(|tree| tree.overloaded && aims.contains_key(&tree.net));
        placed.clock_trees = Some(ClockTreeReport {
            max_slew_ps: slew_ps,
            trees,
            ideal,
            tightened: None,
            no_room: false,
        });
        if !beyond && best.as_ref().is_none_or(|(least, ..)| short > *least) {
            best = Some((short, for_timing, netlist.clone(), placed));
        }
        if !tighter || beyond {
            break;
        }
        for_timing += 1;
        for_slew = 0;
    }
    let (_, kept_round, kept, mut placed) = best.expect("a round was kept");
    *netlist = kept;
    if let Some(report) = placed.clock_trees.as_mut() {
        report.no_room = no_room;
    }
    if for_timing > 0 {
        if let (Some(report), Some((setup_ps, hold_ps))) = (placed.clock_trees.as_mut(), first) {
            report.tightened = Some(Tightened {
                rounds: for_timing,
                kept: kept_round,
                setup_ps,
                hold_ps,
            });
        }
    }
    Ok(placed)
}

/// How often a clock's tree is built again to a tighter limit when the
/// tree as placed is slower than asked
const CLOCK_TREE_ROUNDS: usize = 4;

/// How often the trees of failing checks are built again to half their
/// transition
const CLOCK_TREE_TIMING_ROUNDS: usize = 4;

/// What building trees again for timing started from
#[derive(Debug, Clone, Copy, PartialEq)]
pub struct Tightened {
    /// Times the trees were built again
    pub rounds: usize,
    /// Which of them is kept: 0 when none failed less than the first
    pub kept: usize,
    /// Worst setup and hold slack with the first trees, in picoseconds
    pub setup_ps: f64,
    pub hold_ps: f64,
}

/// One building of the clock trees of [`build_clock_trees`]: the placement
/// with the trees, the trees, and the timing with ideal clocks from before
#[allow(clippy::too_many_arguments)]
fn clock_tree_round(
    netlist: &mut skalp_lir::GateNetlist,
    library: &skalp_lir::TechLibrary,
    lef: &Lef,
    mut placed: Placed,
    repair_options: &RepairOptions,
    slew_ps: f64,
    aims: &HashMap<String, f64>,
    constraints: &skalp_lir::timing_constraints::TimingConstraints,
    timing_options: &TimingOptions,
) -> Result<(Placed, Vec<clock_tree::Tree>, Option<TimingReport>)> {
    let view = view_of(netlist, library)?;
    // What drives the input ports, for the edge a clock port brings to
    // its tree
    let ports: HashMap<_, _> = match skalp_lir::pdk_netlist::TimedDesign::of(netlist, constraints) {
        Ok(Some(timed)) => timed
            .ports
            .iter()
            .filter(|port| port.is_input)
            .map(|port| (port.net, port.drive.clone()))
            .collect(),
        _ => HashMap::default(),
    };
    let built = clock_tree::build(
        netlist,
        library,
        &view,
        &placed.design,
        lef,
        slew_ps,
        aims,
        &ports,
        repair_options.rules.as_ref(),
    )?;
    let view = view_of(netlist, library)?;
    if !built.hints.is_empty() {
        let clocks: Vec<&str> = view
            .net_ids
            .iter()
            .zip(&view.nets)
            .filter(|(id, _)| built.nets.contains(id))
            .map(|(_, name)| name.as_str())
            .collect();
        placed.design = carry_over(&view, lef, &placed.design, &built.hints, &clocks, false)?;
        let violations = check::check(&placed.design, lef);
        if !violations.is_empty() {
            return Err(AsicError::Design(format!(
                "the placement is not legal with its clock trees (a defect in the placer): {}",
                violations
                    .iter()
                    .take(5)
                    .map(String::as_str)
                    .collect::<Vec<_>>()
                    .join("; ")
            )));
        }
        finish_report(&mut placed.placement, &placed.design, lef);
    }
    // Every net of a tree is a clock net, whatever pins are on it
    {
        let name_of: HashMap<skalp_lir::gate_netlist::GateNetId, &str> = view
            .net_ids
            .iter()
            .zip(&view.nets)
            .map(|(id, name)| (*id, name.as_str()))
            .collect();
        let clock: std::collections::HashSet<&str> = built
            .nets
            .iter()
            .filter_map(|id| name_of.get(id).copied())
            .collect();
        for net in &mut placed.design.nets {
            if clock.contains(net.name.as_str()) {
                net.is_clock = true;
            }
        }
    }
    let ideal = placed.timing.take();
    placed.timing = match skalp_lir::pdk_netlist::TimedDesign::of(netlist, constraints) {
        Ok(Some(timed)) => Some(timing::analyze(
            netlist,
            library,
            &placed.design,
            lef,
            &timed,
            &TimingOptions {
                propagated: true,
                ..*timing_options
            },
        )?),
        _ => None,
    };
    Ok((placed, built.trees, ideal))
}

/// Rounds of hold repair at most: each places its delay cells and times
/// the design before the next looks at what is still short
const MAX_HOLD_ROUNDS: usize = 12;

/// A round of hold repair is kept when the hold checks are short of the
/// margin by less in sum, and neither the hold nor the setup checks fail
/// by more than this much more in sum, in picoseconds
const SMALLEST_HOLD_GAIN_PS: f64 = 1.0;

/// Add delay where data comes too early (see [`hold`]): rounds of
/// [`hold::repair_round`], each followed by placing the cells it added
/// as near as they legally fit to the inputs they delay, and by timing
/// the design again. `placed` is the netlist as placed, with its clock
/// trees when it has them: the clocks are followed through the netlist
/// when its timing was so. `placed.timing` is then the timing at the
/// end.
///
/// A round is sized on what each input has to spare against setup, and
/// on delays estimated before the new cells have places. One that, once
/// placed and timed, fails a setup check that was met (or fails one by
/// more) is taken back and tried again with half of that to spare; one
/// whose cells make room for themselves at the cost of the hold checks
/// (a check that fails does so by more, or the checks are short of the
/// margin by no less in sum) is taken back too, and tried again with
/// half the cells. Delay cells take room in the rows: a round adds no
/// more than the rows have free, and half as many cells again when they
/// still find no place. With a margin, the checks that fail outright are
/// repaired first, and the others to the margin only once none fails.
pub fn repair_hold(
    netlist: &mut skalp_lir::GateNetlist,
    library: &skalp_lir::TechLibrary,
    lef: &Lef,
    mut placed: Placed,
    options: &HoldOptions,
    constraints: &skalp_lir::timing_constraints::TimingConstraints,
    timing_options: &TimingOptions,
) -> Result<Placed> {
    let propagated = placed.timing.as_ref().is_some_and(|t| t.propagated);
    let options_then = TimingOptions {
        propagated,
        ..*timing_options
    };
    let mut ground = OnEstimates {
        library,
        lef,
        constraints,
        options: options_then,
    };
    let done = hold_rounds(
        netlist,
        library,
        lef,
        &mut placed,
        options,
        &options_then,
        &mut ground,
    )?;
    if let Some((report, timed)) = done {
        finish_report(&mut placed.placement, &placed.design, lef);
        placed.timing = Some(timed);
        placed.hold = Some(report);
    }
    Ok(placed)
}

/// What rounds of hold repair measure a design on
trait HoldGround {
    /// The design as it stands, timed with `margin_ps` as the margin of
    /// its hold checks
    fn kept(
        &mut self,
        netlist: &skalp_lir::GateNetlist,
        design: &Design,
        margin_ps: f64,
    ) -> Result<Option<TimingReport>>;
    /// A round's netlist and design, changed from `before`, timed
    fn tried(
        &mut self,
        netlist: &skalp_lir::GateNetlist,
        design: &Design,
        before: &Design,
        margin_ps: f64,
    ) -> Result<Option<TimingReport>>;
    /// Whether what was last tried has a way for every wire the design
    /// had one for: a round whose nets find none is taken back
    fn fits(&self) -> bool {
        true
    }
    /// What was last tried is the design from now on
    fn keep(&mut self);
    /// Rounds at most, the ones taken back counted
    fn most_tries(&self) -> usize;
    /// Whether the design has its wires, so that the cells a round does
    /// not touch stay where they are (see [`carry_over`])
    fn settled(&self) -> bool;
}

/// Hold repair on the wires as placement estimates them
struct OnEstimates<'a> {
    library: &'a skalp_lir::TechLibrary,
    lef: &'a Lef,
    constraints: &'a skalp_lir::timing_constraints::TimingConstraints,
    options: TimingOptions<'a>,
}

impl HoldGround for OnEstimates<'_> {
    fn kept(
        &mut self,
        netlist: &skalp_lir::GateNetlist,
        design: &Design,
        margin_ps: f64,
    ) -> Result<Option<TimingReport>> {
        time_placed(
            netlist,
            self.library,
            self.lef,
            design,
            self.constraints,
            &TimingOptions {
                hold_short_of_ps: Some(margin_ps),
                ..self.options
            },
        )
    }

    fn tried(
        &mut self,
        netlist: &skalp_lir::GateNetlist,
        design: &Design,
        _before: &Design,
        margin_ps: f64,
    ) -> Result<Option<TimingReport>> {
        self.kept(netlist, design, margin_ps)
    }

    fn keep(&mut self) {}

    fn most_tries(&self) -> usize {
        MAX_HOLD_ROUNDS
    }

    fn settled(&self) -> bool {
        false
    }
}

/// Routings at most that hold repair on routed wires asks for: each
/// round is routed before it is known whether it is kept
pub const MAX_ROUTED_HOLD_TRIES: usize = 6;

/// Hold repair on the wires as routed: every round is routed, keeping
/// what it did not touch, and timed on its wires
struct OnWires<'a, 'b> {
    laying: &'a Laying<'b>,
    /// The wires of the design as it stands
    laid: Laid,
    /// The wires of the round last tried
    tried: Option<Laid>,
}

impl HoldGround for OnWires<'_, '_> {
    fn kept(
        &mut self,
        netlist: &skalp_lir::GateNetlist,
        design: &Design,
        margin_ps: f64,
    ) -> Result<Option<TimingReport>> {
        self.laying.time(
            netlist,
            design,
            &self.laid,
            &TimingOptions {
                hold_short_of_ps: Some(margin_ps),
                ..self.laying.options
            },
        )
    }

    fn tried(
        &mut self,
        netlist: &skalp_lir::GateNetlist,
        design: &Design,
        before: &Design,
        margin_ps: f64,
    ) -> Result<Option<TimingReport>> {
        // Drawn sparingly, as any change that may be taken back: the
        // wires of the other nets give way to the round's own only so
        // often, and a round whose nets then have no way does not fit
        let laid = self.laying.lay_with(
            netlist,
            design,
            Some((before, &self.laid)),
            &TimingOptions {
                hold_short_of_ps: Some(margin_ps),
                ..self.laying.options
            },
            true,
        )?;
        let timing = laid.timing.clone();
        self.tried = Some(laid);
        Ok(timing)
    }

    fn fits(&self) -> bool {
        let unrouted = |laid: &Laid| laid.wired.as_ref().map_or(0, |wired| wired.unrouted.len());
        self.tried
            .as_ref()
            .is_none_or(|tried| unrouted(tried) <= unrouted(&self.laid))
    }

    fn keep(&mut self) {
        if let Some(laid) = self.tried.take() {
            self.laid = laid;
        }
    }

    fn most_tries(&self) -> usize {
        MAX_ROUTED_HOLD_TRIES
    }

    fn settled(&self) -> bool {
        true
    }
}

/// The rounds of [`repair_hold`], on the estimated wires or the routed
/// ones (`ground`): the report and the design's timing at the end, or
/// `None` for a design with nothing to time against. `placed.design` and
/// the netlist are as the rounds kept left them.
fn hold_rounds(
    netlist: &mut skalp_lir::GateNetlist,
    library: &skalp_lir::TechLibrary,
    lef: &Lef,
    placed: &mut Placed,
    options: &HoldOptions,
    timing_options: &TimingOptions,
    ground: &mut dyn HoldGround,
) -> Result<Option<(HoldReport, TimingReport)>> {
    let Some(mut timed) = ground.kept(netlist, &placed.design, options.margin_ps)? else {
        return Ok(None);
    };

    let short_of =
        |timing: &TimingReport| -> f64 { timing.hold_short.iter().map(|end| end.short_ps).sum() };
    let mut report = HoldReport {
        margin_ps: options.margin_ps,
        // An end short at several corners is one end
        short: timed
            .hold_short
            .iter()
            .map(|end| end.end.as_str())
            .collect::<std::collections::HashSet<_>>()
            .len(),
        worst_before_ps: timed.hold.worst_ps,
        ..Default::default()
    };
    let setup_floor_ps = timed.setup.total_negative_ps;
    let mut cells: Vec<(String, usize)> = Vec::new();
    let mut trust = 1.0;
    // The most area a round may add, when one that added more was
    // taken back
    let mut limit: Option<i64> = None;
    // A margin is room for later; a check that fails is a failure now.
    // While any fails, the repair is of those alone, so that where room
    // or setup is short they are not left for the margin of others.
    let mut margin_ps = options.margin_ps;
    if timed.hold.violations > 0 && margin_ps > 0.0 {
        margin_ps = 0.0;
        timed.hold_short.retain_mut(|end| {
            end.short_ps -= options.margin_ps;
            end.short_ps > 0.0
        });
    }
    let mut tries = 0;
    loop {
        if timed.hold_short.is_empty() && margin_ps < options.margin_ps {
            // The failures are over: now the margin
            margin_ps = options.margin_ps;
            (trust, limit) = (1.0, None);
            match ground.kept(netlist, &placed.design, margin_ps)? {
                Some(then) => timed = then,
                None => break,
            }
        }
        if timed.hold_short.is_empty() || tries == ground.most_tries() {
            break;
        }
        tries += 1;
        let free = {
            let design = &placed.design;
            let rows: i64 = design
                .rows
                .iter()
                .map(|r| r.sites * r.step * r.height)
                .sum();
            let cells: i64 = design.components.iter().map(|c| c.width * c.height).sum();
            (rows - cells).max(0).min(limit.unwrap_or(i64::MAX))
        };
        let mut candidate = netlist.clone();
        let view = view_of(&candidate, library)?;
        // A delay cell is as slow as it is where hold is checked
        let round = hold::repair_round(
            &mut candidate,
            timing_options
                .hold_libraries
                .first()
                .copied()
                .unwrap_or(library),
            &view,
            &placed.design,
            lef,
            &timed,
            options.max_slew_ps,
            trust,
            free,
            timing_options.rules,
        )?;
        report.held_by_setup = round.stuck;
        // Whether the rows have room is what a round with all of it to
        // use says. One held to less (after cells pushed aside cost
        // more than they gained) says nothing of the rows, and leaves
        // what the last such round found
        if limit.is_none() {
            report.no_room = round.crowded > 0;
        }
        if round.added.is_empty() {
            break;
        }
        let view = view_of(&candidate, library)?;
        let mut design = match carry_over(
            &view,
            lef,
            &placed.design,
            &round.hints,
            &[],
            ground.settled(),
        ) {
            Ok(design) => design,
            Err(AsicError::Full(_)) => {
                // Free area in pieces too small for the cells: fewer
                limit = Some(round.area / 2);
                report.no_room = true;
                continue;
            }
            Err(other) => return Err(other),
        };
        let violations = check::check(&design, lef);
        if !violations.is_empty() {
            return Err(AsicError::Design(format!(
                "the placement is not legal after hold repair (a defect in the placer): {}",
                violations
                    .iter()
                    .take(5)
                    .map(String::as_str)
                    .collect::<Vec<_>>()
                    .join("; ")
            )));
        }
        // The nets of the clock trees stay clock nets
        {
            let clock: std::collections::HashSet<&str> = placed
                .design
                .nets
                .iter()
                .filter(|net| net.is_clock)
                .map(|net| net.name.as_str())
                .collect();
            for net in &mut design.nets {
                if clock.contains(net.name.as_str()) {
                    net.is_clock = true;
                }
            }
        }
        let Some(then) = ground.tried(&candidate, &design, &placed.design, margin_ps)? else {
            break;
        };
        log::debug!(
            "hold repair: {} cells, hold short by {:.1} ps in sum (was {:.1}), setup by {:.1} \
             (was {:.1})",
            round.added.len(),
            short_of(&then),
            short_of(&timed),
            -then.setup.total_negative_ps,
            -setup_floor_ps
        );
        if !ground.fits() {
            // Its cells' wires found no way among the others: half as
            // many
            log::debug!("hold repair: the round's wires found no way");
            limit = Some(round.area / 2);
            continue;
        }
        if then.setup.total_negative_ps < setup_floor_ps - SMALLEST_HOLD_GAIN_PS {
            // More delay than there was room for: again, with less
            trust /= 2.0;
            continue;
        }
        if short_of(&then) >= short_of(&timed)
            || then.hold.total_negative_ps < timed.hold.total_negative_ps - SMALLEST_HOLD_GAIN_PS
        {
            // No better for its cells: what they pushed aside to find
            // room (flip-flops, the clocks' buffers) cost more than they
            // gained. Again, with half as many
            limit = Some(round.area / 2);
            continue;
        }
        limit = None;
        ground.keep();
        *netlist = candidate;
        placed.design = design;
        timed = then;
        report.rounds += 1;
        for kind in round.added {
            match cells.iter_mut().find(|(name, _)| *name == kind) {
                Some((_, count)) => *count += 1,
                None => cells.push((kind, 1)),
            }
        }
    }
    if margin_ps < options.margin_ps {
        // Still on the failures: what is short of the margin is more
        if let Some(then) = ground.kept(netlist, &placed.design, options.margin_ps)? {
            timed = then;
        }
    }
    cells.sort_by(|a, b| b.1.cmp(&a.1).then(a.0.cmp(&b.0)));
    report.cells = cells;
    report.unrepaired = Vec::new();
    for end in &timed.hold_short {
        if !report.unrepaired.contains(&end.end) {
            report.unrepaired.push(end.end.clone());
        }
    }
    if report.unrepaired.is_empty() {
        report.held_by_setup = 0;
        report.no_room = false;
    }
    Ok(Some((report, timed)))
}

/// [`place_and_repair`] (or [`place`] alone, without `repair_options`),
/// then, with `timing_driven`, while a setup check fails (a design that
/// meets its timing keeps its cells and the placement for the least
/// wire: slack it does not need is not worth area or longer wires):
/// first, with `repair_options`, the cells on the failing paths are
/// sized for timing ([`repair::speed_round`]: each round replaces
/// drivers by faster cells of their kind, repairs the loads and is
/// kept if timing measures it better; a round that is not is tried
/// again on the worse half of the failing paths), then buffers take
/// the readers with slack to spare off the nets that still fail
/// ([`repair::part_round`], round by round in the same way) and the
/// cells are sized once more; then placement again
/// for timing. Each round of that
/// the placed netlist is timed (see [`timing`]), every net's weight grows
/// by how close its slack is to the worst, and the cells are placed again
/// with those weights (the floorplan and pins as they are), repaired and
/// timed. A net that stays critical gains weight round after round. The
/// design returned is the one of all rounds whose measured timing is
/// best (worst setup slack, then total negative slack), with its timing:
/// never worse than the placement for wirelength alone, at the price of
/// longer wires elsewhere. Its nets keep the weights it was placed with,
/// for the refinements of the steps after it.
///
/// `constraints` give the clocks; a design with no clock, or a clock of
/// unknown period, is placed for wirelength and comes back with no
/// timing.
#[allow(clippy::too_many_arguments)]
pub fn place_for_timing(
    netlist: &mut skalp_lir::GateNetlist,
    library: &skalp_lir::TechLibrary,
    lef: &Lef,
    options: &FloorplanOptions,
    repair_options: Option<&RepairOptions>,
    constraints: &skalp_lir::timing_constraints::TimingConstraints,
    timing_options: &TimingOptions,
    timing_driven: bool,
) -> Result<Placed> {
    let (mut design, mut report, mut repaired) = match repair_options {
        Some(repair_options) => {
            let (design, report, repaired) =
                place_and_repair(netlist, library, lef, options, repair_options)?;
            (design, report, Some(repaired))
        }
        None => {
            let (design, report) = place(&view_of(netlist, library)?, lef, options)?;
            (design, report, None)
        }
    };
    let time =
        |netlist: &skalp_lir::GateNetlist, design: &Design| -> Result<Option<TimingReport>> {
            match skalp_lir::pdk_netlist::TimedDesign::of(netlist, constraints) {
                Ok(Some(timed)) => {
                    timing::analyze(netlist, library, design, lef, &timed, timing_options).map(Some)
                }
                _ => Ok(None),
            }
        };
    let figures = |timing: &TimingReport| {
        (
            timing.setup.worst_ps.unwrap_or(f64::INFINITY),
            timing.setup.total_negative_ps,
        )
    };
    let mut timed = time(netlist, &design)?;
    let mut outcome = TimingPlacementReport {
        before_ps: timed.as_ref().map(figures),
        wirelength_before_um: design.hpwl(lef) as f64 / design.dbu as f64,
        timing_driven,
        ..Default::default()
    };
    // The design before each round of cells that was kept: what placing
    // again goes back to where the rows have no room for it with all
    // of them
    type State = (
        skalp_lir::GateNetlist,
        Design,
        Option<TimingReport>,
        Option<RepairReport>,
        TimingPlacementReport,
    );
    let mut earlier: Vec<State> = Vec::new();
    // First the cells: while a setup check fails, the drivers on the
    // failing paths are replaced by faster cells of their kind, where
    // the library's lines say the path gains, the loads are repaired
    // for what the new cells weigh, and the round is kept if timing
    // measures it better. That moves no cell far and costs no wire
    if let (true, Some(repair_options)) = (timing_driven, repair_options) {
        // The share of the worst slack below which a path's cells are
        // sized: all that fail at first. A round that sized too many
        // at once (every stronger cell loads the one before it) is
        // not kept, and the next takes the worse half of the paths
        //
        // Then the loads: on the nets that still fail, the readers with
        // slack to spare go behind buffers ([`repair::part_round`]),
        // kept by the same measure; and the cells are sized once more
        // for the loads that leaves them
        let steps = [Step::Size, Step::Part, Step::Size];
        let (mut at, mut over) = (0, false);
        let mut share = 0.0;
        let mut rounds = 0;
        let mut parted = false;
        loop {
            if over {
                at += 1;
                share = 0.0;
                rounds = 0;
                over = false;
            }
            let Some(step) = steps.get(at).copied() else {
                break;
            };
            // Sizing again is for what the buffers changed
            if rounds == MAX_SPEED_ROUNDS || (at == 2 && !parted) {
                over = true;
                continue;
            }
            rounds += 1;
            let Some(now) = timed.as_ref().filter(|now| figures(now).0 < 0.0) else {
                break;
            };
            let best = figures(now);
            let mut candidate_netlist = netlist.clone();
            let view = view_of(netlist, library)?;
            let round = match step {
                Step::Size => repair::speed_round(
                    &mut candidate_netlist,
                    library,
                    &view,
                    &design,
                    lef,
                    repair_options,
                    &now.net_slack_ps,
                    best.0 * share,
                )?,
                Step::Part => repair::part_round(
                    &mut candidate_netlist,
                    library,
                    &view,
                    &design,
                    lef,
                    repair_options,
                    &now.net_slack_ps,
                    &now.pin_slack_ps,
                    best.0 * share,
                )?,
            };
            if !round.changed() {
                over = true;
                continue;
            }
            let view = view_of(&candidate_netlist, library)?;
            // Stronger cells are wider: where the rows have no room for
            // them the design stays as it is
            let placed =
                carry_over(&view, lef, &design, &round.hints, &[], false).and_then(|candidate| {
                    repair_placed(
                        &mut candidate_netlist,
                        library,
                        lef,
                        candidate,
                        repair_options,
                    )
                });
            let (candidate, repair) = match placed {
                Ok(placed) => placed,
                Err(AsicError::Full(_)) => {
                    outcome.no_room = true;
                    break;
                }
                Err(error) => return Err(error),
            };
            let Some(then) = time(&candidate_netlist, &candidate)? else {
                break;
            };
            let (new_worst, new_total) = figures(&then);
            log::debug!(
                "{step:?} for timing: {} cells, {} buffers (paths below {:.1} ps), setup {:.1} ps \
                 (was {:.1}), total negative {:.1} (was {:.1})",
                round.resized,
                round.buffers,
                best.0 * share,
                new_worst,
                best.0,
                new_total,
                best.1
            );
            let better = new_worst > best.0 + SMALLEST_TIMING_GAIN_PS
                || (new_worst >= best.0 && new_total > best.1 + SMALLEST_TIMING_GAIN_PS);
            if !better {
                if share > 0.8 {
                    over = true;
                } else {
                    share = (1.0 + share) / 2.0;
                }
                continue;
            }
            earlier.push((
                std::mem::replace(netlist, candidate_netlist),
                std::mem::replace(&mut design, candidate),
                timed.clone(),
                repaired.clone(),
                outcome.clone(),
            ));
            if let Some(total) = repaired.as_mut() {
                total.resized += repair.resized;
                total.buffers += repair.buffers;
                total.unrepaired = repair.unrepaired;
            }
            outcome.sized += round.resized;
            outcome.parted += round.buffers;
            parted |= round.buffers > 0;
            outcome.sized_ps = Some((new_worst, new_total));
            timed = Some(then);
        }
    }
    // The cells sized wider and the buffers can leave the rows too full
    // to place the design again. Then placing again is tried from the
    // design as it was before the last round of them that was kept,
    // and before the one before, until there is room; what comes of
    // that stands if it times better than all the cells did unplaced
    let mut unplaced: Option<State> = None;
    loop {
        // What the search works on: the last placement tried, whether kept
        // or not, with the weights its timing added to
        let mut trial = (netlist.clone(), design.clone(), timed.clone());
        let mut round = 0;
        // What global routing leaves beyond the tracks on the placement
        // the rounds begin from: found when a round first asks
        let mut over: Option<u64> = None;
        // No placement was made at all: the rows had no room to place the
        // cells again, or to repair the loads of the first new placement
        let mut blocked = false;
        while round < MAX_TIMING_ROUNDS && timing_driven {
            // Timing that is met is not bought more slack with wire
            let enough = timed.as_ref().is_none_or(|best| figures(best).0 >= 0.0);
            if enough {
                break;
            }
            round += 1;
            let Some(now) = trial.2.as_ref() else {
                break;
            };
            let (worst, _) = figures(now);
            if !worst.is_finite() || now.longest_path_ps <= 0.0 {
                break;
            }
            // The same cells and floorplan, placed again with the nets on
            // the paths nearest the worst pulled shorter. A net that stays
            // critical round after round gains weight each time.
            let mut candidate = trial.1.clone();
            for (net, slack) in candidate.nets.iter_mut().zip(&now.net_slack_ps) {
                let critical = criticality(*slack, worst, now.longest_path_ps);
                net.weight *= analytic::weight_of(critical, CRITICAL_NET_GAIN, CRITICALITY_POWER);
            }
            let weights: HashMap<String, f64> = candidate
                .nets
                .iter()
                .map(|net| (net.name.clone(), net.weight))
                .collect();
            let mut candidate_netlist = trial.0.clone();
            // The cells sized for timing are wider, and placed anew they may
            // not all find a row with room (the rows are in pieces between
            // the taps): then the placement as it is stays
            match place_design(&mut candidate, lef, false) {
                Ok(_) => {}
                Err(AsicError::Full(_)) => {
                    outcome.no_room = true;
                    blocked = round == 1;
                    break;
                }
                Err(error) => return Err(error),
            }
            let mut candidate_repair = None;
            if let Some(repair_options) = repair_options {
                // A placement whose loads the rows have no room to repair
                // is none to keep: the search ends on the best it measured
                let (design, repair) = match repair_placed(
                    &mut candidate_netlist,
                    library,
                    lef,
                    candidate,
                    repair_options,
                ) {
                    Ok(repaired) => repaired,
                    Err(AsicError::Full(_)) => {
                        outcome.no_room = true;
                        blocked = round == 1;
                        break;
                    }
                    Err(error) => return Err(error),
                };
                candidate = design;
                candidate_repair = Some(repair);
            }
            // Repair builds the design anew: the weights go back on by name
            for net in &mut candidate.nets {
                if let Some(weight) = weights.get(&net.name) {
                    net.weight = *weight;
                }
            }
            let Some(then) = time(&candidate_netlist, &candidate)? else {
                break;
            };
            let best = timed
                .as_ref()
                .map(figures)
                .unwrap_or((f64::NEG_INFINITY, 0.0));
            let (new_worst, new_total) = figures(&then);
            let better = new_worst > best.0 + SMALLEST_TIMING_GAIN_PS
                || (new_worst >= best.0 && new_total > best.1 + SMALLEST_TIMING_GAIN_PS);
            // Timing is bought with wire, and a placement whose wires no
            // longer fit their tracks is none to keep (a detailed router
            // takes such nets up over and over and may leave some
            // unrouted): its nets are routed over the grid, and it may
            // leave no more wires beyond the tracks of a crossing than
            // the placement the rounds began from, or than the few a
            // detailed router finds a way for ([`MOST_WIRES_OVER`])
            let fits = |design: &Design| -> Result<(u64, u64)> {
                let routed = route::route(design, lef, &route::RouteOptions::default())?;
                let taken = routed.layer_use().iter().map(|layer| layer.usage).sum();
                Ok((routed.overflow(), taken))
            };
            let better = better
                && {
                    let room = match over {
                        Some(room) => room,
                        None => *over.insert(fits(&design)?.0),
                    };
                    let (wanted, taken) = fits(&candidate)?;
                    let room = room.max((MOST_WIRES_OVER * taken as f64) as u64);
                    if wanted > room {
                        log::debug!(
                        "placing for timing: round {round} times better ({new_worst:.1} ps) and is \
                         not kept: {wanted} wires beyond the tracks of their crossings (at most {room})"
                    );
                        outcome.crowded = true;
                    }
                    wanted <= room
                };
            if better {
                *netlist = candidate_netlist.clone();
                design = candidate.clone();
                if let (Some(total), Some(round)) = (repaired.as_mut(), candidate_repair) {
                    total.resized += round.resized;
                    total.buffers += round.buffers;
                    total.unrepaired = round.unrepaired;
                }
                timed = Some(then.clone());
                outcome.rounds = round;
            }
            trial = (candidate_netlist, candidate, Some(then));
        }
        let Some(before) = earlier.pop().filter(|_| blocked) else {
            break;
        };
        let all = (
            std::mem::replace(netlist, before.0),
            std::mem::replace(&mut design, before.1),
            std::mem::replace(&mut timed, before.2),
            std::mem::replace(&mut repaired, before.3),
            std::mem::replace(&mut outcome, before.4),
        );
        unplaced.get_or_insert(all);
    }
    if let Some(all) = unplaced {
        let of = |timed: &Option<TimingReport>| {
            timed
                .as_ref()
                .map(figures)
                .unwrap_or((f64::NEG_INFINITY, 0.0))
        };
        let (placed, cells) = (of(&timed), of(&all.2));
        if placed.0 > cells.0 || (placed.0 == cells.0 && placed.1 > cells.1) {
            log::debug!(
                "placing for timing: {} cells sized and {} buffers taken back to place again \
                 (setup {:.1} ps placed again, {:.1} with them all)",
                all.4.sized - outcome.sized,
                all.4.parted - outcome.parted,
                placed.0,
                cells.0
            );
            outcome.taken_back = (all.4.sized - outcome.sized, all.4.parted - outcome.parted);
            outcome.no_room = true;
        } else {
            (*netlist, design, timed, repaired, outcome) = all;
        }
    }
    // The weights stay on the nets of the placement that is kept. What
    // comes after (repairs, clock trees, delay cells) puts new cells into
    // it and refines it for shorter wires; judged without the weights,
    // that refinement moves the cells of the critical paths back to where
    // the least wire is, and takes back what the weights bought.
    finish_report(&mut report, &design, lef);
    log::debug!(
        "for timing: the rows are filled to {:.1}%",
        100.0 * design.utilization()
    );
    outcome.after_ps = timed.as_ref().map(figures);
    Ok(Placed {
        design,
        placement: report,
        repair: repaired,
        timing: timed,
        for_timing: outcome,
        clock_trees: None,
        hold: None,
        measured: None,
    })
}
