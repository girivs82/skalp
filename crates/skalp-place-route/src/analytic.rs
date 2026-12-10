//! Analytical placement, shared by every target
//!
//! Placing cells on an FPGA's tiles and placing standard cells in the rows
//! of a chip start the same way: find where each cell would sit for the
//! least wire, then make the cells fit what the target has room for. This
//! module is that common start, written once. It knows nothing of tiles,
//! BELs, rows or sites: positions are numbers in whatever unit the target
//! counts in.
//!
//! What is shared:
//!
//! - the placement's nets as a target-neutral database ([`Nets`]): each net
//!   a list of [`End`]s, on a movable cell (with the pin's offset from the
//!   cell's position) or at a fixed point, and a weight;
//! - two models of a net as springs, whose energy the placement minimizes:
//!   [`Nets::clique_or_star`], which does not depend on where the cells
//!   are, and [`Nets::bound_to_bound`], which is rebuilt at each placement
//!   and whose energy there equals the net's half perimeter;
//! - the linear algebra: [`Springs`] and [`solve`];
//! - the rounds that bring a placement for the least wire and a placement
//!   the target has room for together ([`place`], after SimPL: Kim, Lee,
//!   Markov, "SimPL: an effective placement algorithm", 2010);
//! - how much a net's weight grows with its timing criticality
//!   ([`weight_of`]).
//!
//! What each target brings, as an [`Analytic`]: its nets and which model
//! they are solved with, what holds its fixed cells in place, how cells are
//! spread over what the target has room for (BELs of the right kind per
//! tile on an FPGA, free row area on a chip), and anything it learns
//! between rounds (routing congestion, timing). Making the result legal
//! (sites, carry chains and control sets; rows and well taps), timing it
//! and routing it stay with the target: those have nothing in common
//! between an FPGA and a chip.
//!
//! The FPGA placer ([`crate::placer`]) and the standard-cell placer
//! ([`crate::asic`]) are both built on this.

/// What a net end is on: a movable cell (its number) with the pin's offset
/// from the cell's position, or a point that does not move
#[derive(Debug, Clone, Copy, PartialEq)]
pub enum End {
    Cell { cell: usize, ox: f64, oy: f64 },
    Fixed { x: f64, y: f64 },
}

impl End {
    /// The end of a net at a cell's own position
    pub fn at(cell: usize) -> Self {
        End::Cell {
            cell,
            ox: 0.0,
            oy: 0.0,
        }
    }

    fn position(&self, x: &[f64], y: &[f64]) -> (f64, f64) {
        match *self {
            End::Cell { cell, ox, oy } => (x[cell] + ox, y[cell] + oy),
            End::Fixed { x, y } => (x, y),
        }
    }

    /// Along one axis: the coordinate, the cell if the end moves, and the
    /// offset from it
    fn along(&self, x_axis: bool, at: &[f64]) -> (f64, Option<usize>, f64) {
        match *self {
            End::Cell { cell, ox, oy } => {
                let o = if x_axis { ox } else { oy };
                (at[cell] + o, Some(cell), o)
            }
            End::Fixed { x, y } => (if x_axis { x } else { y }, None, 0.0),
        }
    }
}

/// The nets placement can shorten, among `cells` movable cells
#[derive(Debug, Clone, Default)]
pub struct Nets {
    /// How many cells the ends count among
    pub cells: usize,
    /// Each net's ends
    pub ends: Vec<Vec<End>>,
    /// Each net's weight: 1 for a net like any other, more for one whose
    /// wire costs more (see [`weight_of`])
    pub weights: Vec<f64>,
}

impl Nets {
    pub fn new(cells: usize) -> Self {
        Nets {
            cells,
            ends: Vec::new(),
            weights: Vec::new(),
        }
    }

    /// Add a net; returns its number
    pub fn add(&mut self, ends: Vec<End>, weight: f64) -> usize {
        self.ends.push(ends);
        self.weights.push(weight);
        self.ends.len() - 1
    }

    /// Half-perimeter wirelength of all nets with the cells at `x`, `y`
    /// (weights not counted)
    pub fn hpwl(&self, x: &[f64], y: &[f64]) -> f64 {
        self.ends
            .iter()
            .map(|net| {
                let (mut x0, mut x1) = (f64::MAX, f64::MIN);
                let (mut y0, mut y1) = (f64::MAX, f64::MIN);
                for end in net {
                    let (px, py) = end.position(x, y);
                    x0 = x0.min(px);
                    x1 = x1.max(px);
                    y0 = y0.min(py);
                    y1 = y1.max(py);
                }
                (x1 - x0) + (y1 - y0)
            })
            .sum()
    }

    /// The nets as springs that do not depend on where the cells are: a
    /// net of up to `clique_most` ends as a spring between every two of
    /// them (each of the net's weight over its number of ends), a larger
    /// one as a spring from its first end to each other (half the net's
    /// weight each, which keeps the net's total the clique's while a net
    /// of thousands of ends costs thousands of springs, not millions).
    /// One matrix serves both axes.
    pub fn clique_or_star(&self, clique_most: usize) -> Quadratic {
        let mut system = Quadratic {
            springs: Springs::new(self.cells),
            diagonal: vec![0.0; self.cells],
            rhs_x: vec![0.0; self.cells],
            rhs_y: vec![0.0; self.cells],
        };
        for (net, &net_weight) in self.ends.iter().zip(&self.weights) {
            let k = net.len();
            if k < 2 {
                continue;
            }
            if k <= clique_most {
                let weight = net_weight / k as f64;
                for i in 0..k {
                    for j in (i + 1)..k {
                        system.join(net[i], net[j], weight);
                    }
                }
            } else {
                let weight = 0.5 * net_weight;
                for end in &net[1..] {
                    system.join(net[0], *end, weight);
                }
            }
        }
        system
    }

    /// One axis of the nets as springs whose energy, with the cells at
    /// `at`, equals the nets' half perimeter there (the bound-to-bound
    /// model): a spring between a net's two outermost ends, and from every
    /// other end to both, each weighted by `2 / (ends - 1)` over its
    /// length. `min_distance` is the shortest length a spring is weighted
    /// for. The springs between two cells go to `springs`, the rest to
    /// `diagonal` and `rhs`.
    pub fn bound_to_bound(
        &self,
        x_axis: bool,
        at: &[f64],
        min_distance: f64,
        springs: &mut Springs,
        diagonal: &mut [f64],
        rhs: &mut [f64],
    ) {
        let mut ends: Vec<(f64, Option<usize>, f64)> = Vec::new();
        for (net, weight) in self.ends.iter().zip(&self.weights) {
            ends.clear();
            ends.extend(net.iter().map(|end| end.along(x_axis, at)));
            let p = ends.len();
            if p < 2 {
                continue;
            }
            let (mut low, mut high) = (0, 0);
            for (i, end) in ends.iter().enumerate() {
                if end.0 < ends[low].0 {
                    low = i;
                }
                if end.0 > ends[high].0 {
                    high = i;
                }
            }
            if low == high {
                // All ends at one coordinate: any two serve as the outer ones
                high = (low + 1) % p;
            }
            let scale = weight * 2.0 / (p as f64 - 1.0);
            let mut spring = |a: usize, b: usize| {
                let (pa, ca, oa) = ends[a];
                let (pb, cb, ob) = ends[b];
                let w = scale / (pa - pb).abs().max(min_distance);
                match (ca, cb) {
                    (Some(ca), Some(cb)) if ca != cb => {
                        diagonal[ca] += w;
                        diagonal[cb] += w;
                        springs.join(ca, cb, w);
                        rhs[ca] += w * (ob - oa);
                        rhs[cb] += w * (oa - ob);
                    }
                    (Some(ca), None) => {
                        diagonal[ca] += w;
                        rhs[ca] += w * (pb - oa);
                    }
                    (None, Some(cb)) => {
                        diagonal[cb] += w;
                        rhs[cb] += w * (pa - ob);
                    }
                    _ => {}
                }
            };
            spring(low, high);
            for i in 0..p {
                if i != low && i != high {
                    spring(i, low);
                    spring(i, high);
                }
            }
        }
    }
}

/// The springs between cells: the part of a placement's matrix off its
/// diagonal, a negative weight per pair of cells a spring joins. What a
/// spring adds to the diagonal is its caller's to add (see
/// [`Quadratic::join`] and [`Nets::bound_to_bound`]).
#[derive(Debug, Clone)]
pub struct Springs {
    rows: Vec<Vec<(usize, f64)>>,
}

impl Springs {
    pub fn new(cells: usize) -> Self {
        Springs {
            rows: vec![Vec::new(); cells],
        }
    }

    /// A spring of weight `weight` between cells `a` and `b`
    pub fn join(&mut self, a: usize, b: usize, weight: f64) {
        self.rows[a].push((b, -weight));
        self.rows[b].push((a, -weight));
    }

    /// Bring each cell's springs into order, the springs to one cell as
    /// one: less to store, and less to multiply by in every step of a solve
    pub fn settle(&mut self) {
        for row in &mut self.rows {
            row.sort_unstable_by_key(|&(column, _)| column);
            let mut merged: Vec<(usize, f64)> = Vec::with_capacity(row.len());
            for &(column, value) in row.iter() {
                if let Some(last) = merged.last_mut() {
                    if last.0 == column {
                        last.1 += value;
                        continue;
                    }
                }
                merged.push((column, value));
            }
            *row = merged;
        }
    }

    /// `out = (diagonal + springs) v`
    fn multiply(&self, diagonal: &[f64], v: &[f64], out: &mut [f64]) {
        for (i, row) in self.rows.iter().enumerate() {
            let mut sum = diagonal[i] * v[i];
            for &(j, value) in row {
                sum += value * v[j];
            }
            out[i] = sum;
        }
    }
}

/// A placement's two linear systems, one per axis, over one matrix: for
/// springs that do not depend on where the cells are
/// ([`Nets::clique_or_star`])
#[derive(Debug, Clone)]
pub struct Quadratic {
    pub springs: Springs,
    pub diagonal: Vec<f64>,
    pub rhs_x: Vec<f64>,
    pub rhs_y: Vec<f64>,
}

impl Quadratic {
    /// A spring of weight `weight` between two net ends
    fn join(&mut self, a: End, b: End, weight: f64) {
        match (a, b) {
            (
                End::Cell {
                    cell: ca,
                    ox: ax,
                    oy: ay,
                },
                End::Cell {
                    cell: cb,
                    ox: bx,
                    oy: by,
                },
            ) => {
                self.diagonal[ca] += weight;
                self.diagonal[cb] += weight;
                self.springs.join(ca, cb, weight);
                self.rhs_x[ca] += weight * (bx - ax);
                self.rhs_x[cb] += weight * (ax - bx);
                self.rhs_y[ca] += weight * (by - ay);
                self.rhs_y[cb] += weight * (ay - by);
            }
            (End::Cell { cell, ox, oy }, End::Fixed { x, y })
            | (End::Fixed { x, y }, End::Cell { cell, ox, oy }) => {
                self.diagonal[cell] += weight;
                self.rhs_x[cell] += weight * (x - ox);
                self.rhs_y[cell] += weight * (y - oy);
            }
            (End::Fixed { .. }, End::Fixed { .. }) => {}
        }
    }

    /// Tie a cell to a point with the weight given
    pub fn tie(&mut self, cell: usize, (x, y): (f64, f64), weight: f64) {
        self.diagonal[cell] += weight;
        self.rhs_x[cell] += weight * x;
        self.rhs_y[cell] += weight * y;
    }
}

/// When a solve stops. Positions are in the target's own unit, so what
/// counts as solved is the target's to say.
#[derive(Debug, Clone, Copy)]
pub struct Limits {
    /// Stop once the residual is this share of the right-hand side
    pub relative_tolerance: f64,
    /// ... or under this, when the right-hand side is next to nothing
    pub least_residual: f64,
    /// Stop when a step's curvature (`p A p`) is under this: nothing left
    /// to move along
    pub least_curvature: f64,
    /// Steps at most
    pub max_steps: usize,
}

/// Solve `(diagonal + springs) x = rhs` by conjugate gradients,
/// preconditioned with the diagonal, starting from `x`
pub fn solve(
    springs: &Springs,
    diagonal: &[f64],
    rhs: &[f64],
    x: Vec<f64>,
    limits: &Limits,
) -> Vec<f64> {
    let n = rhs.len();
    let mut x = x;
    let mut ap = vec![0.0; n];
    springs.multiply(diagonal, &x, &mut ap);
    let mut r: Vec<f64> = rhs.iter().zip(&ap).map(|(bi, ai)| bi - ai).collect();
    let inv_diag: Vec<f64> = diagonal
        .iter()
        .map(|&d| if d != 0.0 { 1.0 / d } else { 1.0 })
        .collect();
    let mut z: Vec<f64> = r.iter().zip(&inv_diag).map(|(ri, m)| ri * m).collect();
    let mut p = z.clone();
    let mut r_dot_z: f64 = r.iter().zip(&z).map(|(a, b)| a * b).sum();

    let b_norm = rhs.iter().map(|v| v * v).sum::<f64>().sqrt();
    let tolerance = (limits.relative_tolerance * b_norm).max(limits.least_residual);

    for _ in 0..limits.max_steps {
        if r.iter().map(|v| v * v).sum::<f64>().sqrt() < tolerance {
            break;
        }
        springs.multiply(diagonal, &p, &mut ap);
        let p_dot_ap: f64 = p.iter().zip(&ap).map(|(a, b)| a * b).sum();
        if p_dot_ap.abs() < limits.least_curvature || p_dot_ap <= 0.0 {
            break;
        }
        let alpha = r_dot_z / p_dot_ap;
        for i in 0..n {
            x[i] += alpha * p[i];
            r[i] -= alpha * ap[i];
            z[i] = r[i] * inv_diag[i];
        }
        let r_dot_z_new: f64 = r.iter().zip(&z).map(|(a, b)| a * b).sum();
        let beta = r_dot_z_new / r_dot_z;
        r_dot_z = r_dot_z_new;
        for i in 0..n {
            p[i] = z[i] + beta * p[i];
        }
    }
    x
}

/// Where every cell is: one coordinate per cell on each axis
pub type Positions = (Vec<f64>, Vec<f64>);

/// A pull of every cell towards a point of its own (`.0`, `.1`), of the
/// strength `.2` relative to a two-pin net
pub type Pull<'a> = (&'a [f64], &'a [f64], f64);

/// What a target brings to analytical placement (see the module's text)
pub trait Analytic {
    /// The wirelength the rounds compare, with the cells at `x`, `y`
    fn wirelength(&self, x: &[f64], y: &[f64]) -> f64;

    /// Move the cells to where the wire is least, starting from where they
    /// are; with `pull`, every cell is also drawn towards its point there
    fn solve(&mut self, x: &mut Vec<f64>, y: &mut Vec<f64>, pull: Option<Pull>);

    /// The cells at `x`, `y` moved apart until the target has room for
    /// them where they are, keeping their order
    fn spread(&mut self, x: &[f64], y: &[f64]) -> Positions;

    /// Called each round that is not the last, between spreading and the
    /// next solve, with the round's number (from 1) and the spread
    /// placement: for what a target learns from where its cells are
    /// (congested routing, timing) and solves with from then on
    fn learn(&mut self, _round: usize, _spread_x: &[f64], _spread_y: &[f64]) {}
}

/// Which spread placement [`place`] returns
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Keep {
    /// The last round's
    Last,
    /// The one of the least wirelength of all rounds
    Least,
}

/// How the rounds of [`place`] run
#[derive(Debug, Clone, Copy)]
pub struct Rounds {
    /// Solves for the least wire alone before spreading starts (a model
    /// that depends on where the cells are needs several to settle)
    pub wire_only: usize,
    /// Rounds of spreading at most
    pub most: usize,
    /// How much harder each round pulls a cell towards its place in the
    /// spread placement, relative to a two-pin net
    pub pull_per_round: f64,
    /// The rounds end once the wire placement's wirelength is this share
    /// of the spread placement's: the two have met
    pub met_at: f64,
    pub keep: Keep,
}

/// What [`place`] found
#[derive(Debug, Clone)]
pub struct Placed {
    /// The placement for the least wire as last solved
    pub wire: Positions,
    /// The spread placement kept ([`Rounds::keep`])
    pub spread: Positions,
    /// Rounds of spreading run
    pub rounds: usize,
}

/// Place by rounds: two placements are kept and pulled together. The wire
/// placement minimizes wirelength alone, so its cells overlap; the spread
/// placement is the wire placement with the cells moved apart to what the
/// target has room for. Each round solves the wire placement again with
/// every cell also pulled, a little harder than the round before, towards
/// its place in the spread placement, until the two meet in a placement
/// that is spread out and still short of wire.
pub fn place<A: Analytic>(target: &mut A, rounds: &Rounds, start: Positions) -> Placed {
    let (mut x, mut y) = start;
    for _ in 0..rounds.wire_only {
        target.solve(&mut x, &mut y, None);
    }
    let mut kept: Option<(f64, Positions)> = None;
    let mut run = 0;
    for round in 1..=rounds.most {
        run = round;
        let (spread_x, spread_y) = target.spread(&x, &y);
        let spread = target.wirelength(&spread_x, &spread_y);
        let wire = target.wirelength(&x, &y);
        log::debug!(
            "analytical placement round {round}: wirelength {wire:.0} for the least wire, \
             {spread:.0} spread"
        );
        let met = wire >= rounds.met_at * spread;
        let keep = match rounds.keep {
            Keep::Last => true,
            Keep::Least => kept.as_ref().is_none_or(|(least, _)| spread < *least),
        };
        if met {
            if keep {
                kept = Some((spread, (spread_x, spread_y)));
            }
            break;
        }
        target.learn(round, &spread_x, &spread_y);
        let pull = rounds.pull_per_round * round as f64;
        target.solve(&mut x, &mut y, Some((&spread_x, &spread_y, pull)));
        if keep {
            kept = Some((spread, (spread_x, spread_y)));
        }
    }
    let spread = match kept {
        Some((_, spread)) => spread,
        None => (x.clone(), y.clone()),
    };
    Placed {
        wire: (x, y),
        spread,
        rounds: run,
    }
}

/// The weight of a net of timing criticality `criticality` (1 on the worst
/// path, 0 with a whole path's delay to spare), relative to a net with
/// time to spare: `1 + gain * criticality^power`. The power makes the gain
/// fall off sharply with slack, so that the nets pulled shorter are the
/// few that decide the timing; what `gain` and `power` are worth on a
/// target is measured there.
pub fn weight_of(criticality: f64, gain: f64, power: i32) -> f64 {
    1.0 + gain * criticality.clamp(0.0, 1.0).powi(power)
}

#[cfg(test)]
mod tests {
    use super::*;

    const LIMITS: Limits = Limits {
        relative_tolerance: 1e-10,
        least_residual: 1e-12,
        least_curvature: 0.0,
        max_steps: 200,
    };

    /// Two fixed points with a chain of cells between them
    fn chain(cells: usize, weight_of_first: f64) -> Nets {
        let mut nets = Nets::new(cells);
        nets.add(
            vec![End::Fixed { x: 0.0, y: 0.0 }, End::at(0)],
            weight_of_first,
        );
        for cell in 1..cells {
            nets.add(vec![End::at(cell - 1), End::at(cell)], 1.0);
        }
        nets.add(
            vec![End::at(cells - 1), End::Fixed { x: 12.0, y: 6.0 }],
            1.0,
        );
        nets
    }

    #[test]
    fn springs_of_equal_weight_space_a_chain_evenly() {
        let nets = chain(3, 1.0);
        let system = nets.clique_or_star(8);
        let x = solve(
            &system.springs,
            &system.diagonal,
            &system.rhs_x,
            vec![0.0; 3],
            &LIMITS,
        );
        let y = solve(
            &system.springs,
            &system.diagonal,
            &system.rhs_y,
            vec![0.0; 3],
            &LIMITS,
        );
        for (i, (x, y)) in x.iter().zip(&y).enumerate() {
            assert!((x - 3.0 * (i + 1) as f64).abs() < 1e-6, "{x}");
            assert!((y - 1.5 * (i + 1) as f64).abs() < 1e-6, "{y}");
        }
        assert!((nets.hpwl(&x, &y) - 18.0).abs() < 1e-6);
    }

    #[test]
    fn a_net_that_weighs_more_is_solved_shorter() {
        let plain = chain(3, 1.0).clique_or_star(8);
        let heavy = chain(3, 5.0).clique_or_star(8);
        let at = |system: &Quadratic| {
            solve(
                &system.springs,
                &system.diagonal,
                &system.rhs_x,
                vec![0.0; 3],
                &LIMITS,
            )[0]
        };
        assert!(at(&heavy) < at(&plain) - 1.0);
    }

    #[test]
    fn a_pin_offset_moves_the_cell_not_the_pin() {
        // One cell between two fixed points 10 apart, its pins 1 to either
        // side of it: the cell still sits in the middle
        let mut nets = Nets::new(1);
        nets.add(
            vec![
                End::Fixed { x: 0.0, y: 0.0 },
                End::Cell {
                    cell: 0,
                    ox: -1.0,
                    oy: 0.0,
                },
            ],
            1.0,
        );
        nets.add(
            vec![
                End::Cell {
                    cell: 0,
                    ox: 1.0,
                    oy: 0.0,
                },
                End::Fixed { x: 10.0, y: 0.0 },
            ],
            1.0,
        );
        let system = nets.clique_or_star(8);
        let x = solve(
            &system.springs,
            &system.diagonal,
            &system.rhs_x,
            vec![0.0],
            &LIMITS,
        );
        assert!((x[0] - 5.0).abs() < 1e-9, "{}", x[0]);
        assert!((nets.hpwl(&x, &[0.0]) - 8.0).abs() < 1e-9);
    }

    #[test]
    fn a_large_net_is_a_star_of_the_same_total_weight() {
        let mut nets = Nets::new(4);
        nets.add((0..4).map(End::at).collect(), 1.0);
        let clique = nets.clique_or_star(4);
        let star = nets.clique_or_star(3);
        // Clique: three springs of 1/4 at every cell. Star: three of 1/2
        // at the first, one at each other. Six quarters or three halves.
        assert_eq!(clique.diagonal, vec![0.75; 4]);
        assert_eq!(star.diagonal, vec![1.5, 0.5, 0.5, 0.5]);
        let total = |q: &Quadratic| q.diagonal.iter().sum::<f64>() / 2.0;
        assert_eq!(total(&clique), total(&star));
    }

    #[test]
    fn bound_to_bound_energy_is_the_half_perimeter() {
        // Four ends on a line: the springs' energy, sum of w * length^2,
        // is the distance between the outermost two
        let mut nets = Nets::new(2);
        nets.add(
            vec![
                End::Fixed { x: 1.0, y: 0.0 },
                End::at(0),
                End::at(1),
                End::Fixed { x: 9.0, y: 0.0 },
            ],
            1.0,
        );
        let at = [3.0, 4.5];
        let mut springs = Springs::new(2);
        let (mut diagonal, mut rhs) = (vec![0.0; 2], vec![0.0; 2]);
        nets.bound_to_bound(true, &at, 1e-3, &mut springs, &mut diagonal, &mut rhs);
        // Energy = 1/2 x'Ax - b'x + c; with the fixed ends' part c written
        // out, it is easier to add the springs up directly
        let points: [f64; 4] = [1.0, 3.0, 4.5, 9.0];
        let scale = 2.0 / 3.0;
        let mut energy = 0.0_f64;
        let mut spring = |a: usize, b: usize| {
            let length: f64 = (points[a] - points[b]).abs();
            energy += scale / length * length * length;
        };
        spring(0, 3);
        for inner in [1, 2] {
            spring(inner, 0);
            spring(inner, 3);
        }
        assert!((energy / 2.0 - 8.0).abs() < 1e-9, "{energy}");
        // And the system built is that of those springs: at its solution
        // the two cells stay between the fixed ends, in order
        springs.settle();
        let x = solve(&springs, &diagonal, &rhs, at.to_vec(), &LIMITS);
        assert!(1.0 < x[0] && x[0] < x[1] && x[1] < 9.0, "{x:?}");
    }

    /// A row of unit cells between two fixed points, with room for one
    /// cell per unit of length
    struct Row {
        nets: Nets,
        length: f64,
    }

    impl Analytic for Row {
        fn wirelength(&self, x: &[f64], y: &[f64]) -> f64 {
            self.nets.hpwl(x, y)
        }

        fn solve(&mut self, x: &mut Vec<f64>, y: &mut Vec<f64>, pull: Option<Pull>) {
            let mut system = self.nets.clique_or_star(8);
            if let Some((px, py, weight)) = pull {
                for cell in 0..x.len() {
                    system.tie(cell, (px[cell], py[cell]), weight);
                }
            }
            system.springs.settle();
            *x = solve(
                &system.springs,
                &system.diagonal,
                &system.rhs_x,
                x.clone(),
                &LIMITS,
            );
            *y = solve(
                &system.springs,
                &system.diagonal,
                &system.rhs_y,
                y.clone(),
                &LIMITS,
            );
        }

        fn spread(&mut self, x: &[f64], y: &[f64]) -> Positions {
            // Cells in their order along the row, one per unit, centred
            let mut order: Vec<usize> = (0..x.len()).collect();
            order.sort_by(|a, b| x[*a].total_cmp(&x[*b]).then(a.cmp(b)));
            let first = (self.length - x.len() as f64) / 2.0 + 0.5;
            let mut spread = x.to_vec();
            for (place, cell) in order.into_iter().enumerate() {
                spread[cell] = first + place as f64;
            }
            (spread, y.to_vec())
        }
    }

    #[test]
    fn rounds_end_spread_out_and_in_order() {
        // Eight cells in a chain tied only at its two ends, both at the
        // row's start: for the least wire the cells all sit there
        let mut nets = Nets::new(8);
        nets.add(vec![End::Fixed { x: 0.0, y: 0.0 }, End::at(0)], 1.0);
        for cell in 1..8 {
            nets.add(vec![End::at(cell - 1), End::at(cell)], 1.0);
        }
        let mut row = Row { nets, length: 8.0 };
        let rounds = Rounds {
            wire_only: 1,
            most: 60,
            pull_per_round: 0.02,
            met_at: 0.9,
            keep: Keep::Least,
        };
        let placed = place(&mut row, &rounds, (vec![4.0; 8], vec![0.0; 8]));
        assert!(placed.rounds > 1 && placed.rounds < 60, "{}", placed.rounds);
        // The spread placement has one cell per unit, in chain order
        let (x, _) = &placed.spread;
        for cell in 0..8 {
            assert!((x[cell] - (cell as f64 + 0.5)).abs() < 1e-9, "{x:?}");
        }
        // And the wire placement has come to meet it
        let wire = row.wirelength(&placed.wire.0, &placed.wire.1);
        let spread = row.wirelength(&placed.spread.0, &placed.spread.1);
        assert!(wire >= 0.9 * spread, "{wire} against {spread}");
    }

    #[test]
    fn weight_grows_only_near_the_worst_path() {
        assert_eq!(weight_of(0.0, 4.0, 4), 1.0);
        assert_eq!(weight_of(1.0, 4.0, 4), 5.0);
        assert!(weight_of(0.5, 4.0, 4) < 1.3);
        // Out of range is the nearest end of it
        assert_eq!(weight_of(1.5, 8.0, 4), 9.0);
        assert_eq!(weight_of(-0.5, 8.0, 4), 1.0);
    }
}
