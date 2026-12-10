//! Legalization: every cell onto sites of a row, overlapping nothing,
//! moved as little as possible from where global placement put it
//!
//! The method is Abacus (Spindler, Schlichtmann, Johannes, "Abacus: fast
//! legalization of standard cell circuits with minimal movement", 2008).
//! Cells are taken from left to right. Each is tried at the end of the
//! rows near it; in a row, cells that would overlap are merged into a
//! cluster that is placed as one, where the squared movement of its cells
//! is least. The cell goes to the row where the total movement grows
//! least. Fixed cells (well taps) cut each row into segments, and a
//! cluster never leaves its segment.

use super::design::{Design, Status};
use super::{AsicError, Result};

/// Cells placed as one block
#[derive(Clone, Copy)]
struct Cluster {
    /// Left edge
    x: i64,
    /// Number of cells
    e: f64,
    /// Sum over the cells of (wanted x - offset in the cluster)
    q: f64,
    /// Sum of the squares of the same
    c2: f64,
    /// Total width
    w: i64,
    /// Index of the cluster's first cell in its segment
    first: usize,
}

impl Cluster {
    /// Squared movement of the cluster's cells with its left edge at `x`
    fn cost(&self, x: i64) -> f64 {
        let x = x as f64;
        self.e * x * x - 2.0 * self.q * x + self.c2
    }
}

/// A stretch of a row free of fixed cells
struct Segment {
    row: usize,
    low: i64,
    high: i64,
    step: i64,
    /// Cells in order: component and width
    cells: Vec<(usize, i64)>,
    clusters: Vec<Cluster>,
    used: i64,
}

impl Segment {
    /// The best left edge on the site grid for a cluster
    fn best_x(&self, e: f64, q: f64, w: i64) -> i64 {
        let wanted = q / e;
        let sites = ((wanted - self.low as f64) / self.step as f64).round() as i64;
        (self.low + sites * self.step).clamp(self.low, self.high - w)
    }

    /// Add a cell of width `w` wanted at `x` to the end of the segment.
    /// Returns how much the segment's squared movement grows; the segment
    /// is changed only when `commit`.
    fn add(&mut self, component: usize, wanted: i64, w: i64, commit: bool) -> f64 {
        let wanted = wanted as f64;
        let mut merged = Cluster {
            x: 0,
            e: 1.0,
            q: wanted,
            c2: wanted * wanted,
            w,
            first: self.cells.len(),
        };
        let mut keep = self.clusters.len();
        let mut before = 0.0;
        loop {
            merged.x = self.best_x(merged.e, merged.q, merged.w);
            let Some(previous) = keep.checked_sub(1).map(|i| self.clusters[i]) else {
                break;
            };
            if previous.x + previous.w <= merged.x {
                break;
            }
            // The cells so far follow the previous cluster's: each moves
            // right by its width within the merged cluster
            let shift = previous.w as f64;
            merged = Cluster {
                x: 0,
                e: previous.e + merged.e,
                q: previous.q + merged.q - merged.e * shift,
                c2: previous.c2 + merged.c2 - 2.0 * shift * merged.q + merged.e * shift * shift,
                w: previous.w + merged.w,
                first: previous.first,
            };
            before += previous.cost(previous.x);
            keep -= 1;
        }
        let growth = merged.cost(merged.x) - before;
        if commit {
            self.clusters.truncate(keep);
            self.clusters.push(merged);
            self.cells.push((component, w));
            self.used += w;
        }
        growth
    }
}

/// The free segments of every row
fn segments(design: &Design) -> Vec<Segment> {
    let mut segments = Vec::new();
    for (index, row) in design.rows.iter().enumerate() {
        // Fixed cells on the row, as spans of whole sites
        let mut blocked: Vec<(i64, i64)> = design
            .components
            .iter()
            .filter(|c| {
                c.status == Status::Fixed && c.y < row.y + row.height && c.y + c.height > row.y
            })
            .map(|c| {
                let low = row.x + (c.x - row.x).div_euclid(row.step) * row.step;
                let high =
                    row.x + (c.x + c.width - row.x + row.step - 1).div_euclid(row.step) * row.step;
                (low, high)
            })
            .collect();
        blocked.sort_unstable();
        let mut at = row.x;
        for (low, high) in blocked.into_iter().chain([(row.end(), row.end())]) {
            if low > at {
                segments.push(Segment {
                    row: index,
                    low: at,
                    high: low.min(row.end()),
                    step: row.step,
                    cells: Vec::new(),
                    clusters: Vec::new(),
                    used: 0,
                });
            }
            at = at.max(high);
        }
    }
    segments
}

/// Make the placement legal. Returns the total distance the cells moved,
/// in database units.
pub fn legalize(design: &mut Design) -> Result<i64> {
    let mut segments = segments(design);
    // Segments of each row, and the rows by height
    let mut of_row: Vec<Vec<usize>> = vec![Vec::new(); design.rows.len()];
    for (i, segment) in segments.iter().enumerate() {
        of_row[segment.row].push(i);
    }
    let mut rows_by_y: Vec<usize> = (0..design.rows.len()).collect();
    rows_by_y.sort_by_key(|&r| design.rows[r].y);

    let mut order: Vec<usize> = (0..design.components.len())
        .filter(|&i| design.components[i].status != Status::Fixed)
        .collect();
    order.sort_by_key(|&i| (design.components[i].x, i));

    for component in order {
        let (x, y, w, h) = {
            let c = &design.components[component];
            (c.x, c.y, c.width, c.height)
        };
        // Rows outward from the one nearest the cell, until a row is
        // farther away than the best place found costs
        let nearest = rows_by_y.partition_point(|&r| design.rows[r].y < y);
        let (mut below, mut above) = (nearest as i64 - 1, nearest);
        let mut best: Option<(f64, usize)> = None;
        loop {
            let dy_below = (below >= 0).then(|| y - design.rows[rows_by_y[below as usize]].y);
            let dy_above = (above < rows_by_y.len()).then(|| design.rows[rows_by_y[above]].y - y);
            let (row, dy) = match (dy_below, dy_above) {
                (Some(b), Some(a)) if b <= a => {
                    below -= 1;
                    (rows_by_y[(below + 1) as usize], b)
                }
                (_, Some(a)) => {
                    above += 1;
                    (rows_by_y[above - 1], a)
                }
                (Some(b), None) => {
                    below -= 1;
                    (rows_by_y[(below + 1) as usize], b)
                }
                (None, None) => break,
            };
            let dy2 = (dy as f64) * (dy as f64);
            if best.is_some_and(|(cost, _)| dy2 >= cost) {
                break;
            }
            if design.rows[row].height != h {
                continue;
            }
            for &s in &of_row[row] {
                let segment = &mut segments[s];
                if segment.used + w > segment.high - segment.low {
                    continue;
                }
                // The least this segment can cost: the cell at its nearest
                // point of it
                let reach = (x.clamp(segment.low, segment.high - w) - x) as f64;
                if best.is_some_and(|(cost, _)| dy2 + reach * reach >= cost) {
                    continue;
                }
                let cost = dy2 + segment.add(component, x, w, false);
                if best.is_none_or(|(least, _)| cost < least) {
                    best = Some((cost, s));
                }
            }
        }
        let Some((_, s)) = best else {
            return Err(AsicError::Design(format!(
                "the rows have no room left for `{}`",
                design.components[component].name
            )));
        };
        segments[s].add(component, x, w, true);
    }

    let mut moved = 0;
    for segment in &segments {
        let row = &design.rows[segment.row];
        for (k, cluster) in segment.clusters.iter().enumerate() {
            let end = segment
                .clusters
                .get(k + 1)
                .map_or(segment.cells.len(), |next| next.first);
            let mut x = cluster.x;
            for &(component, w) in &segment.cells[cluster.first..end] {
                let c = &mut design.components[component];
                moved += (c.x - x).abs() + (c.y - row.y).abs();
                c.x = x;
                c.y = row.y;
                // Turned as the row is, still mirrored if it was
                c.orient = if c.orient.is_mirrored() {
                    row.orient.mirrored()
                } else {
                    row.orient
                };
                c.status = Status::Placed;
                x += w;
            }
        }
    }
    Ok(moved)
}
