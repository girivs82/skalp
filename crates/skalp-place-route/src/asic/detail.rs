//! Detailed placement: shorter wires by local changes to a legal
//! placement, each of which leaves it legal
//!
//! Four kinds of change are tried, cell by cell, and kept when the
//! half-perimeter wirelength of the nets involved goes down:
//!
//! - sliding a cell within the free space beside it,
//! - moving it into a gap, or swapping it with a cell, near the place its
//!   nets would have it (the middle of the boxes around each net's other
//!   pins),
//! - swapping it with its right neighbour,
//! - mirroring it left to right.
//!
//! Passes over all cells repeat until one gains almost nothing.

use super::design::{Design, NetPin, Orient, Status, Terminals};
use super::lef::{Lef, PinDirection};

/// Nets with more ends than this (clocks, resets) are left out of the
/// wirelength a change is judged by: one cell barely changes their box,
/// and measuring it for every trial would dominate the run time
const LARGEST_NET_JUDGED: usize = 400;

/// Passes at most
const MAX_PASSES: usize = 12;

/// A pass that gains less than this share of the wirelength is the last
const SMALLEST_GAIN: f64 = 0.002;

struct Refiner<'a> {
    design: &'a mut Design,
    terminals: Terminals,
    /// Per row: its components in order of x
    rows: Vec<Vec<usize>>,
    /// Per component: its row
    row_of: Vec<usize>,
    /// Per component: may be mirrored (the cell is symmetric about Y)
    may_mirror: Vec<bool>,
    /// Per component: the nets it is judged by
    nets_of: Vec<Vec<usize>>,
}

/// One component's place, to try a change and take it back
#[derive(Clone, Copy)]
struct Place {
    x: i64,
    y: i64,
    orient: Orient,
}

impl Refiner<'_> {
    fn place_of(&self, c: usize) -> Place {
        let c = &self.design.components[c];
        Place {
            x: c.x,
            y: c.y,
            orient: c.orient,
        }
    }

    fn put(&mut self, c: usize, place: Place) {
        let c = &mut self.design.components[c];
        (c.x, c.y, c.orient) = (place.x, place.y, place.orient);
    }

    /// A net's wirelength as it counts here: by the net's weight
    fn weighed(&self, net: usize) -> i64 {
        let length = self.terminals.net_hpwl(self.design, net);
        let weight = self.design.nets[net].weight;
        if weight == 1.0 {
            length
        } else {
            (weight * length as f64).round() as i64
        }
    }

    /// Wirelength of the nets of one or two cells, each net once
    fn wirelength(&self, a: usize, b: Option<usize>) -> i64 {
        let mut total: i64 = self.nets_of[a].iter().map(|&n| self.weighed(n)).sum();
        if let Some(b) = b {
            total += self.nets_of[b]
                .iter()
                .filter(|n| !self.nets_of[a].contains(n))
                .map(|&n| self.weighed(n))
                .sum::<i64>();
        }
        total
    }

    /// Where the cell's nets would have its lower left corner: the middle
    /// of the boxes around each net's other ends. `None` for a cell on no
    /// net with another end.
    fn wanted(&self, c: usize) -> Option<(i64, i64)> {
        let (mut xs, mut ys) = (Vec::new(), Vec::new());
        for &n in &self.nets_of[c] {
            let others = self.terminals.nets[n]
                .iter()
                .filter(|t| t.is_port || t.index != c)
                .map(|t| self.terminals.position(self.design, t));
            let (mut x0, mut x1, mut y0, mut y1) = (i64::MAX, i64::MIN, i64::MAX, i64::MIN);
            for (x, y) in others {
                x0 = x0.min(x);
                x1 = x1.max(x);
                y0 = y0.min(y);
                y1 = y1.max(y);
            }
            if x0 <= x1 {
                xs.extend([x0, x1]);
                ys.extend([y0, y1]);
            }
        }
        if xs.is_empty() {
            return None;
        }
        xs.sort_unstable();
        ys.sort_unstable();
        let middle = |v: &[i64]| (v[v.len() / 2 - 1] + v[v.len() / 2]) / 2;
        let comp = &self.design.components[c];
        Some((middle(&xs) - comp.width / 2, middle(&ys) - comp.height / 2))
    }

    /// Position of a component in its row's list
    fn index_in_row(&self, c: usize) -> usize {
        let row = &self.rows[self.row_of[c]];
        let x = self.design.components[c].x;
        let at = row.partition_point(|&o| self.design.components[o].x < x);
        debug_assert_eq!(row[at], c);
        at
    }

    /// The free span around position `at` of a row, were its cell absent:
    /// from the end of the cell before to the start of the cell after
    fn span(&self, row: usize, at: usize) -> (i64, i64) {
        let r = &self.design.rows[row];
        let members = &self.rows[row];
        let low = match at
            .checked_sub(1)
            .map(|i| &self.design.components[members[i]])
        {
            Some(before) => before.x + before.width,
            None => r.x,
        };
        let high = members
            .get(at + 1)
            .map_or(r.end(), |&after| self.design.components[after].x);
        (low, high)
    }

    /// `x` moved onto the row's site grid, within `low..=high`
    fn on_site(&self, row: usize, x: i64, low: i64, high: i64) -> i64 {
        let r = &self.design.rows[row];
        let sites = ((x - r.x) as f64 / r.step as f64).round() as i64;
        (r.x + sites * r.step).clamp(low, high)
    }

    /// Slide a cell within its free span toward where its nets want it
    fn slide(&mut self, c: usize, wanted_x: i64) -> i64 {
        let row = self.row_of[c];
        let (low, high) = self.span(row, self.index_in_row(c));
        let width = self.design.components[c].width;
        let x = self.on_site(row, wanted_x, low, high - width);
        let old = self.place_of(c);
        if x == old.x {
            return 0;
        }
        let before = self.wirelength(c, None);
        self.put(c, Place { x, ..old });
        let gain = before - self.wirelength(c, None);
        if gain <= 0 {
            self.put(c, old);
            return 0;
        }
        gain
    }

    /// Take a component out of its row's list
    fn remove(&mut self, c: usize) {
        let at = self.index_in_row(c);
        self.rows[self.row_of[c]].remove(at);
    }

    /// Put a component (already positioned) into a row's list
    fn insert(&mut self, c: usize, row: usize) {
        let x = self.design.components[c].x;
        let at = self.rows[row].partition_point(|&o| self.design.components[o].x < x);
        self.rows[row].insert(at, c);
        self.row_of[c] = row;
    }

    /// Move a cell into a gap near where its nets want it, or swap it with
    /// a cell there
    fn relocate(&mut self, c: usize, wanted: (i64, i64)) -> i64 {
        let width = self.design.components[c].width;
        let height = self.design.components[c].height;
        let old = self.place_of(c);
        let home = self.row_of[c];
        let before_alone = self.wirelength(c, None);

        // The rows nearest the wanted place
        let mut rows: Vec<usize> = (0..self.design.rows.len())
            .filter(|&r| self.design.rows[r].height == height)
            .collect();
        rows.sort_by_key(|&r| ((self.design.rows[r].y - wanted.1).abs(), r));
        rows.truncate(3);

        // The best change found: gain, and how to make it
        enum Change {
            Gap {
                row: usize,
                x: i64,
            },
            Swap {
                other: usize,
                c_x: i64,
                other_x: i64,
            },
        }
        let mut best: Option<(i64, Change)> = None;
        for row in rows {
            let count = self.rows[row].len();
            let near = self.rows[row].partition_point(|&o| self.design.components[o].x < wanted.0);
            let from = near.saturating_sub(3);
            let to = (near + 3).min(count);
            let orient = self.design.rows[row].orient;
            // Gaps: before each of these cells, and after the last
            for at in from..=to {
                let low = match at.checked_sub(1).and_then(|i| self.rows[row].get(i)) {
                    Some(&b) => self.design.components[b].x + self.design.components[b].width,
                    None => self.design.rows[row].x,
                };
                let high = self.rows[row]
                    .get(at)
                    .map_or(self.design.rows[row].end(), |&a| {
                        self.design.components[a].x
                    });
                // The cell's own place is no gap to move to
                let own = row == home && (low == old.x + width || high == old.x);
                if high - low < width || own {
                    continue;
                }
                let x = self.on_site(row, wanted.0, low, high - width);
                let y = self.design.rows[row].y;
                self.put(c, Place { x, y, orient });
                let gain = before_alone - self.wirelength(c, None);
                self.put(c, old);
                if gain > best.as_ref().map_or(0, |b| b.0) {
                    best = Some((gain, Change::Gap { row, x }));
                }
            }
            // Swaps with the cells there
            for at in from..to {
                let other = self.rows[row][at];
                if other == c || self.design.components[other].status == Status::Fixed {
                    continue;
                }
                let other_old = self.place_of(other);
                let other_width = self.design.components[other].width;
                // Each must fit the span the other leaves
                let (low, high) = self.span(row, at);
                let (c_low, c_high) = self.span(home, self.index_in_row(c));
                // Neighbours bound each other's span; swapping those is
                // the neighbour swap's work
                if high - low < width
                    || c_high - c_low < other_width
                    || (row == home && (low == old.x + width || high == old.x))
                {
                    continue;
                }
                let c_x = self.on_site(row, other_old.x, low, high - width);
                let other_x = self.on_site(home, old.x, c_low, c_high - other_width);
                let before = self.wirelength(c, Some(other));
                self.put(
                    c,
                    Place {
                        x: c_x,
                        y: other_old.y,
                        orient,
                    },
                );
                self.put(
                    other,
                    Place {
                        x: other_x,
                        y: old.y,
                        orient: self.design.rows[home].orient,
                    },
                );
                let gain = before - self.wirelength(c, Some(other));
                self.put(c, old);
                self.put(other, other_old);
                if gain > best.as_ref().map_or(0, |b| b.0) {
                    best = Some((
                        gain,
                        Change::Swap {
                            other,
                            c_x,
                            other_x,
                        },
                    ));
                }
            }
        }
        let Some((gain, change)) = best else {
            return 0;
        };
        match change {
            Change::Gap { row, x } => {
                self.remove(c);
                let (y, orient) = (self.design.rows[row].y, self.design.rows[row].orient);
                self.put(c, Place { x, y, orient });
                self.insert(c, row);
            }
            Change::Swap {
                other,
                c_x,
                other_x,
            } => {
                let row = self.row_of[other];
                self.remove(c);
                self.remove(other);
                let there = &self.design.rows[row];
                let (y, orient) = (there.y, there.orient);
                self.put(c, Place { x: c_x, y, orient });
                let here = &self.design.rows[home];
                let (y, orient) = (here.y, here.orient);
                self.put(
                    other,
                    Place {
                        x: other_x,
                        y,
                        orient,
                    },
                );
                self.insert(c, row);
                self.insert(other, home);
            }
        }
        gain
    }

    /// Swap a cell with its right neighbour within the space the two hold
    fn swap_right(&mut self, c: usize) -> i64 {
        let row = self.row_of[c];
        let at = self.index_in_row(c);
        let Some(&right) = self.rows[row].get(at + 1) else {
            return 0;
        };
        if self.design.components[right].status == Status::Fixed {
            return 0;
        }
        let (old_c, old_right) = (self.place_of(c), self.place_of(right));
        let (w_c, w_right) = (
            self.design.components[c].width,
            self.design.components[right].width,
        );
        let before = self.wirelength(c, Some(right));
        self.put(
            right,
            Place {
                x: old_c.x,
                ..old_right
            },
        );
        self.put(
            c,
            Place {
                x: old_right.x + w_right - w_c,
                ..old_c
            },
        );
        let gain = before - self.wirelength(c, Some(right));
        if gain <= 0 {
            self.put(c, old_c);
            self.put(right, old_right);
            return 0;
        }
        self.rows[row].swap(at, at + 1);
        gain
    }

    /// Mirror a cell left to right
    fn mirror(&mut self, c: usize) -> i64 {
        if !self.may_mirror[c] {
            return 0;
        }
        let old = self.place_of(c);
        let before = self.wirelength(c, None);
        self.put(
            c,
            Place {
                orient: old.orient.mirrored(),
                ..old
            },
        );
        let gain = before - self.wirelength(c, None);
        if gain <= 0 {
            self.put(c, old);
            return 0;
        }
        gain
    }
}

/// Shorten the wires of a legal placement by local changes. Returns the
/// wirelength gained, in database units.
pub fn refine(design: &mut Design, lef: &Lef) -> i64 {
    // The buffers of a clock tree stay where they are: the tree put
    // each where it drives its pins within the clock's limit, from the
    // transition the buffer above brings it there, and what it was
    // built to is what timing then finds only if they stay. The box
    // around a net, which is all that is judged here, is the same
    // wherever in it the driver is, so nothing here would hold one
    // back: the buffer a clock's port drives would go all the way to
    // the port at the edge of the die, and the clock reach the pins on
    // the far side later than those on the near one. A tree's buffer is
    // a cell that reads a clock net, drives one, and is on no other.
    let direction = |component: usize, pin: &str| {
        lef.macros
            .get(&design.components[component].cell)
            .and_then(|m| m.pins.get(pin))
            .map(|p| p.direction)
    };
    let reads_a_clock: std::collections::HashSet<usize> = design
        .nets
        .iter()
        .filter(|net| net.is_clock)
        .flat_map(|net| &net.pins)
        .filter_map(|pin| match pin {
            NetPin::Cell { component, pin }
                if direction(*component, pin) == Some(PinDirection::Input) =>
            {
                Some(*component)
            }
            _ => None,
        })
        .collect();
    let on_other_nets: std::collections::HashSet<usize> = design
        .nets
        .iter()
        .filter(|net| !net.is_clock)
        .flat_map(|net| &net.pins)
        .filter_map(|pin| match pin {
            NetPin::Cell { component, .. } => Some(*component),
            NetPin::Port(_) => None,
        })
        .collect();
    let held: Vec<usize> = design
        .nets
        .iter()
        .filter(|net| net.is_clock)
        .flat_map(|net| &net.pins)
        .filter_map(|pin| match pin {
            NetPin::Cell { component, pin }
                if direction(*component, pin) == Some(PinDirection::Output)
                    && reads_a_clock.contains(component)
                    && !on_other_nets.contains(component)
                    && design.components[*component].status == Status::Placed =>
            {
                Some(*component)
            }
            _ => None,
        })
        .collect();
    for &c in &held {
        design.components[c].status = Status::Fixed;
    }
    let gained = refine_movable(design, lef);
    for &c in &held {
        design.components[c].status = Status::Placed;
    }
    gained
}

/// [`refine`] of the cells that are not fixed
fn refine_movable(design: &mut Design, lef: &Lef) -> i64 {
    let terminals = Terminals::of(design, lef);
    let mut rows: Vec<Vec<usize>> = vec![Vec::new(); design.rows.len()];
    let mut row_of = vec![usize::MAX; design.components.len()];
    for (i, c) in design.components.iter().enumerate() {
        let row = design
            .rows
            .iter()
            .position(|r| r.y == c.y && c.x >= r.x && c.x + c.width <= r.end());
        if let (Some(row), true) = (row, c.status != Status::Unplaced) {
            rows[row].push(i);
            row_of[i] = row;
        }
    }
    for row in &mut rows {
        row.sort_by_key(|&i| (design.components[i].x, i));
    }
    let may_mirror = design
        .components
        .iter()
        .map(|c| {
            lef.macros
                .get(&c.cell)
                .is_some_and(|m| m.symmetry.iter().any(|s| s == "Y"))
        })
        .collect();
    let nets_of = terminals
        .nets_of
        .iter()
        .map(|nets| {
            nets.iter()
                .copied()
                .filter(|&n| terminals.nets[n].len() <= LARGEST_NET_JUDGED)
                .collect()
        })
        .collect();
    let movable: Vec<usize> = (0..design.components.len())
        .filter(|&i| design.components[i].status == Status::Placed && row_of[i] != usize::MAX)
        .collect();
    let mut total = terminals.hpwl(design);
    let mut refiner = Refiner {
        design,
        terminals,
        rows,
        row_of,
        may_mirror,
        nets_of,
    };

    let mut gained = 0;
    for _ in 0..MAX_PASSES {
        let mut pass = 0;
        for &c in &movable {
            if let Some(wanted) = refiner.wanted(c) {
                pass += refiner.relocate(c, wanted);
                if let Some(wanted) = refiner.wanted(c) {
                    pass += refiner.slide(c, wanted.0);
                }
            }
            pass += refiner.swap_right(c);
            pass += refiner.mirror(c);
        }
        gained += pass;
        total -= pass;
        if (pass as f64) < SMALLEST_GAIN * total.max(1) as f64 {
            break;
        }
    }
    gained
}
