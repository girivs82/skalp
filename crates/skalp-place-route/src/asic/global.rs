//! Global placement: where each cell goes for the least wire, before the
//! cells are made to fit rows
//!
//! The method is the one of SimPL (Kim, Lee, Markov, "SimPL: an effective
//! placement algorithm", 2010). Two placements are kept and pulled
//! together:
//!
//! - the *wire* placement minimizes wirelength alone. Each net is a set of
//!   springs between its outermost pins and the others, weighted so that
//!   the springs' energy equals the net's half-perimeter at the current
//!   positions (the bound-to-bound model); the cells' positions are then
//!   the solution of two sparse linear systems, one for x and one for y.
//!   Nothing keeps cells apart, so they overlap.
//! - the *spread* placement takes the wire placement and moves cells out
//!   of every region that holds more than its share, keeping their order:
//!   the region is cut in two halves of equal room and the cells in two
//!   groups that fit them, again and again down to small bins.
//!
//! Each round solves the wire placement again with every cell also tied,
//! a little harder than the round before, to its place in the spread
//! placement. The two meet in a placement that is spread out and still
//! short of wire. The spread placement is the result.
//!
//! The springs, the solver and the rounds are those of [`crate::analytic`],
//! which the FPGA placer uses too. What is the chip's own is here: the
//! pins' offsets on their cells, the rows' free area as room, and
//! spreading by area.

use super::design::{Design, Status, Terminals};
use super::lef::Lef;
use super::Result;
use crate::analytic::{
    self, solve, Analytic, End, Keep, Limits, Nets, Positions, Pull, Rounds, Springs,
};

/// How much fuller than the design as a whole a region may be: with half
/// of the rows' area in use, cells are spread until no bin is over 60%
const DENSITY_ABOVE_UTILIZATION: f64 = 0.10;

/// The rounds: six solves for the wire alone first (the springs depend
/// on where the cells are, and settle over a few solves); each round ties
/// a cell to its place in the spread placement 0.02 of a two-pin net of
/// the same length harder; the run ends when the wire placement's
/// wirelength is within 8% of the spread placement's; and the spread
/// placement of the least wirelength of all rounds is the result
const ROUNDS: Rounds = Rounds {
    wire_only: 6,
    most: 120,
    pull_per_round: 0.02,
    met_at: 0.92,
    keep: Keep::Least,
};

/// When a solve of one axis stops: positions are in database units, so
/// the residual is judged against the right-hand side alone
const SOLVE: Limits = Limits {
    relative_tolerance: 1e-7,
    least_residual: 1e-37,
    least_curvature: 0.0,
    max_steps: 500,
};

struct Model {
    /// The nets placement can shorten, among the movable cells
    nets: Nets,
    /// Movable cells: width and height
    size: Vec<(f64, f64)>,
    /// The rows' box
    core: (f64, f64, f64, f64),
    /// Smallest distance a spring's weight is computed for
    min_distance: f64,
}

impl Model {
    /// Solve one axis at the positions given. `pull` ties each cell to a
    /// point with the weight given.
    fn solve_axis(&self, x_axis: bool, at: &mut Vec<f64>, pull: Option<(&[f64], f64)>) {
        let mut springs = Springs::new(at.len());
        let mut diagonal = vec![0.0; at.len()];
        let mut rhs = vec![0.0; at.len()];
        self.nets.bound_to_bound(
            x_axis,
            at,
            self.min_distance,
            &mut springs,
            &mut diagonal,
            &mut rhs,
        );
        // The pull is linearized like a net: its energy at the positions
        // given is the distance pulled over, not its square
        if let Some((points, weight)) = pull {
            for (i, point) in points.iter().enumerate() {
                let w = weight / (at[i] - point).abs().max(self.min_distance);
                diagonal[i] += w;
                rhs[i] += w * point;
            }
        }
        // A cell nothing pulls stays where it is; and a faint pull to the
        // middle keeps a design with no fixed point from drifting
        let middle = if x_axis {
            (self.core.0 + self.core.2) / 2.0
        } else {
            (self.core.1 + self.core.3) / 2.0
        };
        let faint = 1e-6 / self.min_distance;
        for ((diagonal, rhs), at) in diagonal.iter_mut().zip(&mut rhs).zip(at.iter()) {
            if *diagonal == 0.0 {
                *diagonal = 1.0;
                *rhs = *at;
            } else {
                *diagonal += faint;
                *rhs += faint * middle;
            }
        }
        springs.settle();
        *at = solve(&springs, &diagonal, &rhs, std::mem::take(at), &SOLVE);
    }

    fn keep_inside(&self, x: &mut [f64], y: &mut [f64]) {
        for (i, (w, h)) in self.size.iter().enumerate() {
            x[i] = x[i].clamp(
                self.core.0 + w / 2.0,
                (self.core.2 - w / 2.0).max(self.core.0 + w / 2.0),
            );
            y[i] = y[i].clamp(
                self.core.1 + h / 2.0,
                (self.core.3 - h / 2.0).max(self.core.1 + h / 2.0),
            );
        }
    }
}

/// The design as analytical placement sees it: its nets as springs
/// between pins, and room as the rows' free area
struct Rows {
    model: Model,
    bins: Bins,
}

impl Analytic for Rows {
    fn wirelength(&self, x: &[f64], y: &[f64]) -> f64 {
        self.model.nets.hpwl(x, y)
    }

    /// Solve both axes again at the positions given, and keep every cell
    /// inside the core
    fn solve(&mut self, x: &mut Vec<f64>, y: &mut Vec<f64>, pull: Option<Pull>) {
        self.model
            .solve_axis(true, x, pull.map(|(px, _, w)| (px, w)));
        self.model
            .solve_axis(false, y, pull.map(|(_, py, w)| (py, w)));
        self.model.keep_inside(x, y);
    }

    fn spread(&mut self, x: &[f64], y: &[f64]) -> Positions {
        let (mut spread_x, mut spread_y) = (x.to_vec(), y.to_vec());
        self.bins
            .spread(&self.model.size, &mut spread_x, &mut spread_y);
        self.model.keep_inside(&mut spread_x, &mut spread_y);
        (spread_x, spread_y)
    }
}

/// The core cut into bins, each with the room it has for movable cells
struct Bins {
    x0: f64,
    y0: f64,
    bin_w: f64,
    bin_h: f64,
    nx: usize,
    ny: usize,
    /// Free area per bin, row by row
    room: Vec<f64>,
    /// The share of a bin's room cells may fill
    density: f64,
}

impl Bins {
    fn bin_of(&self, x: f64, y: f64) -> (usize, usize) {
        let bx = (((x - self.x0) / self.bin_w).floor().max(0.0) as usize).min(self.nx - 1);
        let by = (((y - self.y0) / self.bin_h).floor().max(0.0) as usize).min(self.ny - 1);
        (bx, by)
    }

    /// Room of the bins `bx0..bx1` by `by0..by1`
    fn room_of(&self, bx0: usize, bx1: usize, by0: usize, by1: usize) -> f64 {
        (by0..by1)
            .map(|by| {
                self.room[by * self.nx + bx0..by * self.nx + bx1]
                    .iter()
                    .sum::<f64>()
            })
            .sum()
    }

    /// The spread placement of the positions given: cells moved out of
    /// every region over the density, order kept
    fn spread(&self, size: &[(f64, f64)], x: &mut [f64], y: &mut [f64]) {
        let area = |cell: usize| size[cell].0 * size[cell].1;
        let mut members: Vec<Vec<usize>> = vec![Vec::new(); self.nx * self.ny];
        let mut used = vec![0.0; self.nx * self.ny];
        for cell in 0..x.len() {
            let (bx, by) = self.bin_of(x[cell], y[cell]);
            members[by * self.nx + bx].push(cell);
            used[by * self.nx + bx] += area(cell);
        }
        // Bins over the density, fullest first
        let over = |bin: usize, used: &[f64]| used[bin] - self.density * self.room[bin];
        let mut crowded: Vec<usize> = (0..used.len()).filter(|b| over(*b, &used) > 0.0).collect();
        crowded.sort_by(|a, b| {
            over(*b, &used)
                .partial_cmp(&over(*a, &used))
                .unwrap_or(std::cmp::Ordering::Equal)
                .then(a.cmp(b))
        });
        let mut done = vec![false; used.len()];
        for bin in crowded {
            if done[bin] || over(bin, &used) <= 0.0 {
                continue;
            }
            // Grow a box of bins around it until the box has room enough
            let (mut bx0, mut by0) = (bin % self.nx, bin / self.nx);
            let (mut bx1, mut by1) = (bx0 + 1, by0 + 1);
            loop {
                let in_box: f64 = (by0..by1)
                    .map(|by| {
                        used[by * self.nx + bx0..by * self.nx + bx1]
                            .iter()
                            .sum::<f64>()
                    })
                    .sum();
                let whole = bx0 == 0 && by0 == 0 && bx1 == self.nx && by1 == self.ny;
                if in_box <= self.density * self.room_of(bx0, bx1, by0, by1) || whole {
                    break;
                }
                bx0 = bx0.saturating_sub(1);
                by0 = by0.saturating_sub(1);
                bx1 = (bx1 + 1).min(self.nx);
                by1 = (by1 + 1).min(self.ny);
            }
            let mut cells: Vec<usize> = Vec::new();
            for by in by0..by1 {
                for bx in bx0..bx1 {
                    cells.append(&mut members[by * self.nx + bx]);
                    used[by * self.nx + bx] = 0.0;
                    done[by * self.nx + bx] = true;
                }
            }
            self.split(&mut cells, (bx0, bx1, by0, by1), size, x, y);
            for cell in cells {
                let (bx, by) = self.bin_of(x[cell], y[cell]);
                members[by * self.nx + bx].push(cell);
                used[by * self.nx + bx] += area(cell);
            }
        }
    }

    /// Spread the cells of a box of bins over it: cut the box where its
    /// room halves, the cells (in order across the cut) where their area
    /// divides alike, scale each group into its half, and do the same to
    /// both halves until each is one bin
    fn split(
        &self,
        cells: &mut [usize],
        (bx0, bx1, by0, by1): (usize, usize, usize, usize),
        size: &[(f64, f64)],
        x: &mut [f64],
        y: &mut [f64],
    ) {
        if cells.is_empty() || (bx1 - bx0 <= 1 && by1 - by0 <= 1) {
            return;
        }
        // Cut across the longer side
        let cut_x = (bx1 - bx0) as f64 * self.bin_w >= (by1 - by0) as f64 * self.bin_h
            && bx1 - bx0 > 1
            || by1 - by0 <= 1;
        let (b0, b1) = if cut_x { (bx0, bx1) } else { (by0, by1) };
        // The bin boundary that halves the box's room most evenly
        let slab = |b: usize| {
            if cut_x {
                self.room_of(b, b + 1, by0, by1)
            } else {
                self.room_of(bx0, bx1, b, b + 1)
            }
        };
        let total: f64 = (b0..b1).map(slab).sum();
        let (mut cut, mut before, mut best) = (b0 + 1, 0.0, f64::INFINITY);
        let mut running = 0.0;
        for b in b0..b1 - 1 {
            running += slab(b);
            let uneven = (running - total / 2.0).abs();
            if uneven < best {
                (cut, before, best) = (b + 1, running, uneven);
            }
        }
        let share = if total > 0.0 { before / total } else { 0.5 };

        let at: &mut [f64] = if cut_x { &mut *x } else { &mut *y };
        cells.sort_by(|a, b| {
            at[*a]
                .partial_cmp(&at[*b])
                .unwrap_or(std::cmp::Ordering::Equal)
                .then(a.cmp(b))
        });
        let area = |cell: usize| size[cell].0 * size[cell].1;
        let cell_area: f64 = cells.iter().map(|c| area(*c)).sum();
        // As many cells on the low side as fill its share of the area
        let mut count = 0;
        let mut low_area = 0.0;
        while count < cells.len() && low_area + area(cells[count]) / 2.0 <= share * cell_area {
            low_area += area(cells[count]);
            count += 1;
        }

        let (origin, bin) = if cut_x {
            (self.x0, self.bin_w)
        } else {
            (self.y0, self.bin_h)
        };
        let low_edge = origin + b0 as f64 * bin;
        let cut_edge = origin + cut as f64 * bin;
        let high_edge = origin + b1 as f64 * bin;
        // Where the two groups meet now
        let (low, high) = cells.split_at_mut(count);
        let meet = match (low.last(), high.first()) {
            (Some(a), Some(b)) => (at[*a] + at[*b]) / 2.0,
            (Some(_), None) => high_edge,
            (None, _) => low_edge,
        }
        .clamp(low_edge, high_edge);
        // Scale each group from the span it has to the span it gets. Cells
        // at one point have no span to scale: they are laid out evenly.
        let mut scale = |group: &[usize], from: (f64, f64), to: (f64, f64)| {
            let (Some(first), Some(last)) = (group.first(), group.last()) else {
                return;
            };
            if group.len() > 1 && at[*last] - at[*first] < 1e-6 {
                for (i, cell) in group.iter().enumerate() {
                    at[*cell] = to.0 + (to.1 - to.0) * (i as f64 + 0.5) / group.len() as f64;
                }
            } else if from.1 - from.0 < 1e-6 {
                for cell in group {
                    at[*cell] = at[*cell].clamp(to.0, to.1);
                }
            } else {
                for cell in group {
                    let t = ((at[*cell] - from.0) / (from.1 - from.0)).clamp(0.0, 1.0);
                    at[*cell] = to.0 + t * (to.1 - to.0);
                }
            }
        };
        scale(low, (low_edge, meet), (low_edge, cut_edge));
        scale(high, (meet, high_edge), (cut_edge, high_edge));

        if cut_x {
            self.split(low, (bx0, cut, by0, by1), size, x, y);
            self.split(high, (cut, bx1, by0, by1), size, x, y);
        } else {
            self.split(low, (bx0, bx1, by0, cut), size, x, y);
            self.split(high, (bx0, bx1, cut, by1), size, x, y);
        }
    }
}

/// Place the design's movable cells: positions for the least wire with the
/// cells spread evenly enough to be made legal with little movement. The
/// cells may still overlap and are not on sites; see [`super::legalize`].
pub fn place(design: &mut Design, lef: &Lef) -> Result<()> {
    let terminals = Terminals::of(design, lef);
    // Movable cells, numbered
    let mut number = vec![usize::MAX; design.components.len()];
    let mut movable = Vec::new();
    for (i, c) in design.components.iter().enumerate() {
        if c.status != Status::Fixed {
            number[i] = movable.len();
            movable.push(i);
        }
    }
    if movable.is_empty() || design.rows.is_empty() {
        return Ok(());
    }
    let core = design.core();
    let size: Vec<(f64, f64)> = movable
        .iter()
        .map(|&i| {
            (
                design.components[i].width as f64,
                design.components[i].height as f64,
            )
        })
        .collect();
    let mut nets = Nets::new(movable.len());
    for (net, of) in terminals.nets.iter().zip(&design.nets) {
        let ends: Vec<End> = net
            .iter()
            .map(|t| {
                if !t.is_port && number[t.index] != usize::MAX {
                    let c = &design.components[t.index];
                    End::Cell {
                        cell: number[t.index],
                        ox: (t.dx - c.width / 2) as f64,
                        oy: (t.dy - c.height / 2) as f64,
                    }
                } else {
                    let (x, y) = terminals.position(design, t);
                    End::Fixed {
                        x: x as f64,
                        y: y as f64,
                    }
                }
            })
            .collect();
        let moves = ends.iter().any(|e| matches!(e, End::Cell { .. }));
        if ends.len() >= 2 && moves {
            nets.add(ends, of.weight);
        }
    }
    let row = &design.rows[0];
    let model = Model {
        nets,
        size,
        core: (core.0 as f64, core.1 as f64, core.2 as f64, core.3 as f64),
        min_distance: 1.5 * row.step as f64,
    };

    // Bins about two rows on a side, with the room the fixed cells leave
    let bin = 2.0 * row.height as f64;
    let (core_w, core_h) = (model.core.2 - model.core.0, model.core.3 - model.core.1);
    let nx = ((core_w / bin).round() as usize).max(1);
    let ny = ((core_h / bin).round() as usize).max(1);
    let (bin_w, bin_h) = (core_w / nx as f64, core_h / ny as f64);
    let mut room = vec![0.0; nx * ny];
    let overlap = |a0: f64, a1: f64, b0: f64, b1: f64| (a1.min(b1) - a0.max(b0)).max(0.0);
    let add = |x0: f64, y0: f64, x1: f64, y1: f64, sign: f64, room: &mut [f64]| {
        let bx0 = (((x0 - model.core.0) / bin_w).floor().max(0.0) as usize).min(nx - 1);
        let bx1 = (((x1 - model.core.0) / bin_w).ceil().max(0.0) as usize).min(nx);
        let by0 = (((y0 - model.core.1) / bin_h).floor().max(0.0) as usize).min(ny - 1);
        let by1 = (((y1 - model.core.1) / bin_h).ceil().max(0.0) as usize).min(ny);
        for by in by0..by1 {
            for bx in bx0..bx1 {
                let cx = model.core.0 + bx as f64 * bin_w;
                let cy = model.core.1 + by as f64 * bin_h;
                room[by * nx + bx] +=
                    sign * overlap(x0, x1, cx, cx + bin_w) * overlap(y0, y1, cy, cy + bin_h);
            }
        }
    };
    for r in &design.rows {
        add(
            r.x as f64,
            r.y as f64,
            r.end() as f64,
            (r.y + r.height) as f64,
            1.0,
            &mut room,
        );
    }
    for c in &design.components {
        if c.status == Status::Fixed {
            add(
                c.x as f64,
                c.y as f64,
                (c.x + c.width) as f64,
                (c.y + c.height) as f64,
                -1.0,
                &mut room,
            );
        }
    }
    for r in &mut room {
        *r = r.max(0.0);
    }
    let bins = Bins {
        x0: model.core.0,
        y0: model.core.1,
        bin_w,
        bin_h,
        nx,
        ny,
        room,
        density: (design.utilization() + DENSITY_ABOVE_UTILIZATION).min(1.0),
    };

    let n = movable.len();
    let start = (
        vec![(model.core.0 + model.core.2) / 2.0; n],
        vec![(model.core.1 + model.core.3) / 2.0; n],
    );
    let mut rows = Rows { model, bins };
    let (best_x, best_y) = analytic::place(&mut rows, &ROUNDS, start).spread;
    for (i, &component) in movable.iter().enumerate() {
        let c = &mut design.components[component];
        c.x = (best_x[i] - c.width as f64 / 2.0).round() as i64;
        c.y = (best_y[i] - c.height as f64 / 2.0).round() as i64;
        c.status = Status::Placed;
    }
    Ok(())
}
