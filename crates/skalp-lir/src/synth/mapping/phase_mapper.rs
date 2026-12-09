//! Covering for standard-cell libraries, with both polarities of every signal
//!
//! An AIG node stands for one polarity of a signal, and which one is an
//! accident of how the graph was built: a multiplexer is an AND node whose
//! value is the complement of the selected input. A standard cell computes
//! one fixed function, so a cover that builds every node as the graph has it
//! pays for those accidents in inverters, and breaks a chain of multiplexers
//! into AND-OR gates because each stage reads the complement of the one
//! before.
//!
//! Here each node has two phases, the node's value and its complement. A
//! library cell matches a cut when it computes the cut's function or the
//! complement, reading each leaf in either phase
//! ([`CellMatcher::find_phased_matches`](super::CellMatcher::find_phased_matches)).
//! A phase is built by such a cell, or by an inverter after the cell of the
//! other phase. The cover then asks each node only for the phases its
//! readers take.
//!
//! The passes are those of the single-phase mapper in `cut_mapper`: a
//! delay-first forward pass, then area recovery under required times.

use super::cut_mapper::{CutMapper, MappingResult, CELL_SHARE_OF_PERIOD};
use super::{MappedNode, PhasedMatch};
use crate::gate_netlist::TimingException;
use crate::synth::cuts::CutEnumeration;
use crate::synth::{Aig, AigLit, AigNode, AigNodeId};
use std::collections::HashMap;
use std::rc::Rc;

const EPS: f64 = 1e-6;

/// Delay and area of an AND node no library cell matches, which the
/// netlist writer builds from the library's AND cell
const FALLBACK_DELAY: f64 = 25.0;
const FALLBACK_AREA: f64 = 2.0;

/// One way to build a node: a library cell over a cut
#[derive(Clone)]
struct Candidate {
    leaves: Rc<[AigNodeId]>,
    truth_table: u64,
    matches: Rc<Vec<PhasedMatch>>,
    index: usize,
}

impl Candidate {
    fn cell(&self) -> &PhasedMatch {
        &self.matches[self.index]
    }

    /// The phase of the node the cell's output is
    fn phase(&self) -> usize {
        self.cell().output_inverted as usize
    }
}

/// Where one phase of a node comes from
#[derive(Clone, Copy, PartialEq, Debug)]
enum Source {
    /// Nothing to build: an input, a register output or a constant
    Given,
    /// A cell: the node's candidate of this index
    Cell(usize),
    /// An inverter after the other phase, which the candidate of this
    /// index builds (`None` where the other phase is not a cell)
    Inverter(Option<usize>),
    /// The AND cell the writer falls back to
    Fallback,
}

#[derive(Clone, Copy, Debug)]
struct Phase {
    source: Source,
    arrival: f64,
    flow: f64,
}

/// What the cover builds for a node
#[derive(Clone, PartialEq, Debug, Default)]
struct Built {
    /// The node's cell (candidate index), if a library cell
    cell: Option<usize>,
    /// A second cell, for the other phase
    second: Option<usize>,
    /// Whether an inverter follows the cell
    inverter: bool,
}

/// A cover: what is built per node, and what it asks of each node
struct Cover {
    built: Vec<Built>,
    /// Whether a phase is read
    wanted: Vec<[bool; 2]>,
    /// Readers of each phase
    refs: Vec<[f64; 2]>,
    /// Latest time each phase may arrive
    required: Vec<[f64; 2]>,
    area: f64,
}

impl CutMapper {
    /// Map `aig` onto a standard-cell library, choosing per node which
    /// polarity its cell computes
    pub(super) fn map_phased(&self, aig: &Aig, cuts: &CutEnumeration) -> MappingResult {
        let order = self.topological_sort(aig);
        let size = aig
            .iter_nodes()
            .map(|(id, _)| id.0 as usize + 1)
            .max()
            .unwrap_or(0);
        let (inverter_area, inverter_delay) = self.matcher.inverter();

        // Candidates per node, with the matches of each cut function
        // looked up once
        let mut by_function: HashMap<(u64, usize), Rc<Vec<PhasedMatch>>> = HashMap::new();
        let mut candidates: Vec<Vec<Candidate>> = vec![Vec::new(); size];
        for &id in &order {
            if !matches!(aig.get_node(id), Some(AigNode::And { .. })) {
                continue;
            }
            let Some(cut_set) = cuts.get_cuts(id) else {
                continue;
            };
            for cut in &cut_set.cuts {
                if cut.leaves.is_empty() || cut.leaves.contains(&id) {
                    continue;
                }
                let matches = by_function
                    .entry((cut.truth_table, cut.leaves.len()))
                    .or_insert_with(|| {
                        Rc::new(
                            self.matcher
                                .find_phased_matches(cut.truth_table, cut.leaves.len()),
                        )
                    })
                    .clone();
                let leaves: Rc<[AigNodeId]> = cut.leaves.as_slice().into();
                for index in 0..matches.len() {
                    candidates[id.0 as usize].push(Candidate {
                        leaves: leaves.clone(),
                        truth_table: cut.truth_table,
                        matches: matches.clone(),
                        index,
                    });
                }
            }
        }

        // Readers of each node in the graph, the first estimate of how
        // many share its cell
        let mut fanout = vec![0.0f64; size];
        for (_, node) in aig.iter_nodes() {
            for lit in node.fanins() {
                fanout[lit.node.0 as usize] += 1.0;
            }
        }
        let (roots, exceptions) = Self::root_literals(aig);
        for root in &roots {
            fanout[root.node.0 as usize] += 1.0;
        }

        let given = Phase {
            source: Source::Given,
            arrival: 0.0,
            flow: 0.0,
        };
        let mut phases: Vec<[Phase; 2]> = vec![[given; 2]; size];

        // Delay-first forward pass
        let unbounded = vec![[f64::INFINITY; 2]; size];
        let estimate: Vec<[f64; 2]> = fanout.iter().map(|&f| [f.max(1.0); 2]).collect();
        self.phased_forward(
            aig,
            &order,
            &candidates,
            &estimate,
            &unbounded,
            false,
            &mut phases,
        );
        let fastest: Vec<f64> = roots
            .iter()
            .map(|root| phases[root.node.0 as usize][root.inverted as usize].arrival)
            .collect();
        let targets = self.root_targets(&fastest, &exceptions);
        let target = targets.as_slice();

        let mut best = self.phased_cover(aig, &order, &roots, &candidates, &phases, target);
        let mut best_phases = phases.clone();

        // Area recovery by area flow: with the required times and reader
        // counts of the cover as it stands, each phase takes its cheapest
        // source that still arrives in time
        let mut current_refs: Vec<[f64; 2]> = estimate
            .iter()
            .zip(&best.refs)
            .map(|(graph, cover)| {
                // The graph's readers, split between the phases as the
                // cover reads them (evenly where it reads neither)
                let total = cover[0] + cover[1];
                if total > 0.0 {
                    [graph[0] * cover[0] / total, graph[0] * cover[1] / total]
                } else {
                    [graph[0] / 2.0; 2]
                }
            })
            .collect();
        let mut current_required = best.required.clone();
        let mut current_built = best.built.clone();
        for _ in 0..self.config.recovery_iterations.min(8) {
            self.phased_forward(
                aig,
                &order,
                &candidates,
                &current_refs,
                &current_required,
                true,
                &mut phases,
            );
            let cover = self.phased_cover(aig, &order, &roots, &candidates, &phases, target);
            let unchanged = cover.built == current_built;
            // Reader counts move a third of the way to the new cover's:
            // a node the cover passes over keeps some of the readers the
            // graph gives it, or it would look too dear to ever bring back
            for (estimate, actual) in current_refs.iter_mut().zip(&cover.refs) {
                for phase in 0..2 {
                    estimate[phase] = (2.0 * estimate[phase] + actual[phase]) / 3.0;
                }
            }
            current_required.clone_from(&cover.required);
            current_built.clone_from(&cover.built);
            if cover.area < best.area - EPS {
                best = cover;
                best_phases.clone_from(&phases);
            }
            if unchanged {
                break;
            }
        }

        // Area recovery by exact area: area flow shares a cell's cost among
        // the readers it might have, and so takes a cut through a shared
        // node's inside for cheap when it duplicates that node. Counting
        // what a choice really adds and frees settles those.
        let mut exact = Exact::new(
            aig,
            &candidates,
            &best,
            &best_phases,
            inverter_area,
            inverter_delay,
        );
        let mut area = exact.build(&roots);
        if self.config.area_recovery {
            for _ in 0..self.config.recovery_iterations.min(8) {
                exact.improve(&order, &roots, target);
                let improved = exact.area(&order);
                if improved > area - EPS {
                    break;
                }
                area = improved;
            }
        }
        exact.result(&order, &roots)
    }

    /// The literals the cover must compute: outputs, and what registers
    /// and barriers read. With each, the timing exception of the register
    /// whose data it is, when the design declares one: the paths that end
    /// there have their own time.
    fn root_literals(aig: &Aig) -> (Vec<AigLit>, Vec<Option<TimingException>>) {
        let mut roots: Vec<(AigLit, Option<TimingException>)> =
            aig.outputs().iter().map(|(_, lit)| (*lit, None)).collect();
        let plain = |lit: AigLit| (lit, None);
        for (_, node) in aig.iter_nodes() {
            match node {
                AigNode::Latch {
                    data,
                    clock,
                    reset,
                    timing,
                    ..
                } => {
                    roots.push((*data, *timing));
                    roots.extend(clock.iter().map(|&c| plain(AigLit::new(c))));
                    roots.extend(reset.iter().copied().map(plain));
                }
                AigNode::Barrier {
                    data,
                    enable,
                    clock,
                    reset,
                    ..
                } => {
                    roots.push(plain(*data));
                    roots.extend(enable.iter().copied().map(plain));
                    roots.extend(clock.iter().map(|&c| plain(AigLit::new(c))));
                    roots.extend(reset.iter().copied().map(plain));
                }
                _ => {}
            }
        }
        roots.retain(|(lit, _)| lit.node != AigNodeId::FALSE);
        roots.into_iter().unzip()
    }

    /// The delay the cover may take to each root, given the fastest cover's
    /// delay to it.
    ///
    /// Roots share one delay (see [`CutMapper::required_delay`]) unless the
    /// library has real delays and the design a clock period. Then the
    /// paths into a register have the cells' share of the time its
    /// declaration gives them: `N` periods for `#[multicycle(N)]`, the
    /// time itself for `#[max_delay]`, any time for `#[false_path]` and
    /// the first register of a synchronizer, one period otherwise. Where
    /// even the fastest cover takes longer than the period allows, every
    /// clocked path gets the period the slowest of them allows (a path
    /// with `N` periods allows an `N`th of its delay), so that no cell is
    /// spent on making a path faster than the design can run.
    fn root_targets(&self, fastest: &[f64], exceptions: &[Option<TimingException>]) -> Vec<f64> {
        let slowest = fastest.iter().copied().fold(0.0f64, f64::max);
        let period = match self.config.target_delay {
            Some(period) if self.matcher.has_real_delays() => period,
            _ => return vec![self.required_delay(slowest); fastest.len()],
        };
        let periods = |exception: &Option<TimingException>| match exception {
            Some(TimingException::Multicycle(cycles)) => Some((*cycles).max(1) as f64),
            Some(TimingException::MaxDelay(_) | TimingException::UntimedTo) => None,
            Some(TimingException::UntimedFrom | TimingException::DividesClock(_)) | None => {
                Some(1.0)
            }
        };
        let allowed = fastest
            .iter()
            .zip(exceptions)
            .filter_map(|(delay, exception)| Some(delay / periods(exception)?))
            .fold(period, f64::max);
        fastest
            .iter()
            .zip(exceptions)
            .map(|(&delay, exception)| match exception {
                Some(TimingException::UntimedTo) => f64::INFINITY,
                Some(TimingException::MaxDelay(picoseconds)) => {
                    delay.max(*picoseconds as f64 * CELL_SHARE_OF_PERIOD)
                }
                _ => allowed * periods(exception).unwrap_or(1.0),
            })
            .collect()
    }

    /// Choose the source of both phases of every node, in topological
    /// order.
    ///
    /// Without `by_area` the earliest arrival wins and area flow breaks
    /// ties. With it the least area flow wins among the sources that arrive
    /// by the phase's required time.
    #[allow(clippy::too_many_arguments)]
    fn phased_forward(
        &self,
        aig: &Aig,
        order: &[AigNodeId],
        candidates: &[Vec<Candidate>],
        refs: &[[f64; 2]],
        required: &[[f64; 2]],
        by_area: bool,
        phases: &mut [[Phase; 2]],
    ) {
        let (inverter_area, inverter_delay) = self.matcher.inverter();
        // Whether (arrival, flow) `a` is the better of two
        let better = |a: (f64, f64), b: (f64, f64)| {
            if by_area {
                a.1 < b.1 - EPS || (a.1 < b.1 + EPS && a.0 < b.0 - EPS)
            } else {
                a.0 < b.0 - 0.01 || (a.0 < b.0 + 0.01 && a.1 < b.1 - 0.001)
            }
        };

        for &id in order {
            let n = id.0 as usize;
            let readers = [refs[n][0].max(1.0), refs[n][1].max(1.0)];
            let all_readers = (refs[n][0] + refs[n][1]).max(1.0);
            match aig.get_node(id) {
                Some(AigNode::And { left, right }) => {
                    let (left, right) = (*left, *right);
                    // Best cell per phase: by the phase's own required
                    // time, and by the tighter one that also lets an
                    // inverter after it serve the other phase in time
                    let own = required[n];
                    let both = [
                        own[0].min(own[1] - inverter_delay),
                        own[1].min(own[0] - inverter_delay),
                    ];
                    // (candidate, arrival, flow)
                    let mut loose: [Option<(usize, f64, f64)>; 2] = [None; 2];
                    let mut tight: [Option<(usize, f64, f64)>; 2] = [None; 2];
                    for (index, candidate) in candidates[n].iter().enumerate() {
                        let cell = candidate.cell();
                        let phase = candidate.phase();
                        let mut arrival = 0.0f64;
                        let mut flow = cell.area;
                        for (leaf, &inverted) in candidate.leaves.iter().zip(&cell.leaf_inverted) {
                            let source = &phases[leaf.0 as usize][inverted as usize];
                            arrival = arrival.max(source.arrival);
                            flow += source.flow;
                        }
                        arrival += cell.delay;
                        flow /= all_readers;
                        for (slot, limit) in [(&mut loose, own[phase]), (&mut tight, both[phase])] {
                            if by_area && arrival > limit + EPS {
                                continue;
                            }
                            if slot[phase].is_none_or(|(_, a, f)| better((arrival, flow), (a, f))) {
                                slot[phase] = Some((index, arrival, flow));
                            }
                        }
                    }

                    if candidates[n].is_empty() {
                        // No library cell: the writer's AND of the fanins
                        let arrival = |lit: AigLit| {
                            phases[lit.node.0 as usize][lit.inverted as usize].arrival
                        };
                        let direct = Phase {
                            source: Source::Fallback,
                            arrival: arrival(left).max(arrival(right)) + FALLBACK_DELAY,
                            flow: FALLBACK_AREA,
                        };
                        phases[n] = [
                            direct,
                            Phase {
                                source: Source::Inverter(None),
                                arrival: direct.arrival + inverter_delay,
                                flow: direct.flow + inverter_area / readers[1],
                            },
                        ];
                        continue;
                    }

                    let mut chosen = [None, None];
                    for phase in 0..2 {
                        let mut pick: Option<Phase> = None;
                        if let Some((index, arrival, flow)) = loose[phase] {
                            pick = Some(Phase {
                                source: Source::Cell(index),
                                arrival,
                                flow,
                            });
                        }
                        if let Some((index, arrival, flow)) = tight[1 - phase] {
                            let through = Phase {
                                source: Source::Inverter(Some(index)),
                                arrival: arrival + inverter_delay,
                                flow: flow + inverter_area / readers[phase],
                            };
                            let in_time = !by_area || through.arrival <= own[phase] + EPS;
                            if in_time
                                && pick.is_none_or(|p| {
                                    better((through.arrival, through.flow), (p.arrival, p.flow))
                                })
                            {
                                pick = Some(through);
                            }
                        }
                        chosen[phase] = pick;
                    }
                    // A phase nothing reaches in time keeps its fastest
                    // source: a required time that cannot be met (none is
                    // set below what the delay-first pass reached) must not
                    // leave the node without a cell
                    for phase in 0..2 {
                        if chosen[phase].is_none() {
                            chosen[phase] = self.fastest_source(
                                &candidates[n],
                                phases,
                                phase,
                                all_readers,
                                readers[phase],
                            );
                        }
                    }
                    if let [Some(plain), Some(complement)] = chosen {
                        phases[n] = [plain, complement];
                    }
                }
                Some(AigNode::Const) | None => {}
                Some(_) => {
                    // An input or a register output: its complement is an
                    // inverter away
                    phases[n][1] = Phase {
                        source: Source::Inverter(None),
                        arrival: inverter_delay,
                        flow: inverter_area / readers[1],
                    };
                }
            }
        }
    }

    /// The source of `phase` that arrives first, whatever its area
    fn fastest_source(
        &self,
        candidates: &[Candidate],
        phases: &[[Phase; 2]],
        phase: usize,
        all_readers: f64,
        phase_readers: f64,
    ) -> Option<Phase> {
        let (inverter_area, inverter_delay) = self.matcher.inverter();
        let mut pick: Option<Phase> = None;
        for (index, candidate) in candidates.iter().enumerate() {
            let cell = candidate.cell();
            let mut arrival = 0.0f64;
            let mut flow = cell.area;
            for (leaf, &inverted) in candidate.leaves.iter().zip(&cell.leaf_inverted) {
                let source = &phases[leaf.0 as usize][inverted as usize];
                arrival = arrival.max(source.arrival);
                flow += source.flow;
            }
            arrival += cell.delay;
            flow /= all_readers;
            let option = if candidate.phase() == phase {
                Phase {
                    source: Source::Cell(index),
                    arrival,
                    flow,
                }
            } else {
                Phase {
                    source: Source::Inverter(Some(index)),
                    arrival: arrival + inverter_delay,
                    flow: flow + inverter_area / phase_readers,
                }
            };
            if pick.is_none_or(|p| option.arrival < p.arrival - EPS) {
                pick = Some(option);
            }
        }
        pick
    }

    /// Walk back from the roots through the chosen sources: what each node
    /// builds, which phases are read, by how many, and by when.
    fn phased_cover(
        &self,
        aig: &Aig,
        order: &[AigNodeId],
        roots: &[AigLit],
        candidates: &[Vec<Candidate>],
        phases: &[[Phase; 2]],
        targets: &[f64],
    ) -> Cover {
        let size = phases.len();
        let (inverter_area, inverter_delay) = self.matcher.inverter();
        let mut cover = Cover {
            built: vec![Built::default(); size],
            wanted: vec![[false; 2]; size],
            refs: vec![[0.0; 2]; size],
            required: vec![[f64::INFINITY; 2]; size],
            area: 0.0,
        };
        for (root, &target) in roots.iter().zip(targets) {
            let (n, phase) = (root.node.0 as usize, root.inverted as usize);
            cover.wanted[n][phase] = true;
            cover.refs[n][phase] += 1.0;
            cover.required[n][phase] = cover.required[n][phase].min(target);
        }

        for &id in order.iter().rev() {
            let n = id.0 as usize;
            let wanted = cover.wanted[n];
            if !wanted[0] && !wanted[1] {
                continue;
            }
            let required = cover.required[n];
            let Some(AigNode::And { left, right }) = aig.get_node(id) else {
                // An input or register output read complemented
                if wanted[1] && phases[n][1].source != Source::Given {
                    cover.area += inverter_area;
                }
                continue;
            };

            if phases[n][0].source == Source::Fallback {
                let needed = required[0].min(required[1] - inverter_delay) - FALLBACK_DELAY;
                for lit in [left, right] {
                    let (leaf, phase) = (lit.node.0 as usize, lit.inverted as usize);
                    cover.wanted[leaf][phase] = true;
                    cover.refs[leaf][phase] += 1.0;
                    cover.required[leaf][phase] = cover.required[leaf][phase].min(needed);
                }
                cover.area += FALLBACK_AREA + if wanted[1] { inverter_area } else { 0.0 };
                cover.built[n].inverter = wanted[1];
                continue;
            }

            // The cell that builds a phase, and whether it is that phase's
            // own cell
            let cell_of = |phase: usize| match phases[n][phase].source {
                Source::Cell(index) => Some((index, true)),
                Source::Inverter(Some(index)) => Some((index, false)),
                _ => None,
            };
            // (candidate, required time of its output)
            let mut cells: Vec<(usize, f64)> = Vec::new();
            let mut inverter = false;
            match (wanted[0], wanted[1]) {
                (true, true) => {
                    let (Some((plain, plain_own)), Some((complement, complement_own))) =
                        (cell_of(0), cell_of(1))
                    else {
                        continue;
                    };
                    let through = |cell: usize, other: usize| {
                        // `cell` builds the other phase and an inverter
                        // gives phase `other`
                        (
                            cell,
                            required[1 - other].min(required[other] - inverter_delay),
                        )
                    };
                    match (plain_own, complement_own) {
                        // One cell and an inverter already
                        (true, false) if complement == plain => {
                            cells.push(through(plain, 1));
                            inverter = true;
                        }
                        (false, true) if plain == complement => {
                            cells.push(through(complement, 0));
                            inverter = true;
                        }
                        // The phase read through an inverter names a cell
                        // that is in time for both: one cell serves
                        (true, false) => {
                            cells.push(through(complement, 1));
                            inverter = true;
                        }
                        (false, true) => {
                            cells.push(through(plain, 0));
                            inverter = true;
                        }
                        (false, false) => {
                            // Each phase would invert the other's cell:
                            // keep the smaller cell
                            let area = |c: usize| candidates[n][c].cell().area;
                            if area(complement) <= area(plain) {
                                // `complement` builds phase 0
                                cells.push(through(complement, 1));
                            } else {
                                cells.push(through(plain, 0));
                            }
                            inverter = true;
                        }
                        (true, true) => {
                            // Two cells. An inverter after one replaces the
                            // other where that is still in time: the larger
                            // cell goes first.
                            let area = |c: usize| candidates[n][c].cell().area;
                            let drop_complement = phases[n][0].arrival + inverter_delay
                                <= required[1] + EPS
                                && inverter_area < area(complement);
                            let drop_plain = phases[n][1].arrival + inverter_delay
                                <= required[0] + EPS
                                && inverter_area < area(plain);
                            if drop_complement && (!drop_plain || area(complement) >= area(plain)) {
                                cells.push(through(plain, 1));
                                inverter = true;
                            } else if drop_plain {
                                cells.push(through(complement, 0));
                                inverter = true;
                            } else {
                                cells.push((plain, required[0]));
                                cells.push((complement, required[1]));
                            }
                        }
                    }
                }
                (true, false) | (false, true) => {
                    let phase = wanted[1] as usize;
                    let Some((cell, own)) = cell_of(phase) else {
                        continue;
                    };
                    if own {
                        cells.push((cell, required[phase]));
                    } else {
                        cells.push((cell, required[phase] - inverter_delay));
                        inverter = true;
                    }
                }
                (false, false) => unreachable!("checked above"),
            }

            for &(index, needed) in &cells {
                let candidate = &candidates[n][index];
                let cell = candidate.cell();
                cover.area += cell.area;
                for (leaf, &inverted) in candidate.leaves.iter().zip(&cell.leaf_inverted) {
                    let (leaf, phase) = (leaf.0 as usize, inverted as usize);
                    cover.wanted[leaf][phase] = true;
                    cover.refs[leaf][phase] += 1.0;
                    cover.required[leaf][phase] =
                        cover.required[leaf][phase].min(needed - cell.delay);
                }
            }
            if inverter {
                cover.area += inverter_area;
            }
            cover.built[n] = Built {
                cell: cells.first().map(|&(index, _)| index),
                second: cells.get(1).map(|&(index, _)| index),
                inverter,
            };
        }
        cover
    }
}

/// How one phase of a node is built, once the cover is settled
#[derive(Clone, Copy, PartialEq, Debug)]
enum Build {
    /// An input, a register output or a constant
    Given,
    /// The node's candidate of this index
    Cell(usize),
    /// An inverter after the other phase
    Inverter,
    /// The AND cell the writer falls back to
    Fallback,
}

/// A cover held by reference counts, for exact area recovery.
///
/// Every node has a way to build each phase, read or not. `refs` counts a
/// phase's readers: the cells and roots that read it, and its node's other
/// phase where that is an inverter after it. A phase with readers is in the
/// netlist, and so is what it reads.
struct Exact<'a> {
    aig: &'a Aig,
    candidates: &'a [Vec<Candidate>],
    build: Vec<[Build; 2]>,
    refs: Vec<[u32; 2]>,
    arrival: Vec<[f64; 2]>,
    inverter_area: f64,
    inverter_delay: f64,
}

impl<'a> Exact<'a> {
    fn new(
        aig: &'a Aig,
        candidates: &'a [Vec<Candidate>],
        cover: &Cover,
        phases: &[[Phase; 2]],
        inverter_area: f64,
        inverter_delay: f64,
    ) -> Self {
        let size = phases.len();
        let mut build = vec![[Build::Given; 2]; size];
        for (id, node) in aig.iter_nodes() {
            let n = id.0 as usize;
            build[n] = match node {
                AigNode::Const => [Build::Given; 2],
                AigNode::And { .. } => {
                    let built = &cover.built[n];
                    let cell = |index: usize| (candidates[n][index].phase(), Build::Cell(index));
                    let mut pair = [Build::Inverter; 2];
                    if let Some(first) = built.cell {
                        // As the cover has it
                        for (phase, build) in
                            [Some(first), built.second].into_iter().flatten().map(cell)
                        {
                            pair[phase] = build;
                        }
                    } else {
                        // Not in the cover: as the forward pass chose
                        match (phases[n][0].source, phases[n][1].source) {
                            (Source::Fallback, _) => pair[0] = Build::Fallback,
                            (Source::Cell(plain), Source::Cell(complement)) => {
                                pair = [Build::Cell(plain), Build::Cell(complement)];
                            }
                            (Source::Cell(index), _)
                            | (_, Source::Cell(index))
                            | (Source::Inverter(Some(index)), _)
                            | (_, Source::Inverter(Some(index))) => {
                                let (phase, build) = cell(index);
                                pair[phase] = build;
                            }
                            _ => pair[0] = Build::Fallback,
                        }
                    }
                    pair
                }
                _ => [Build::Given, Build::Inverter],
            };
        }
        Self {
            aig,
            candidates,
            build,
            refs: vec![[0; 2]; size],
            arrival: vec![[0.0; 2]; size],
            inverter_area,
            inverter_delay,
        }
    }

    /// Reference the roots, which puts the cover in the netlist
    fn build(&mut self, roots: &[AigLit]) -> f64 {
        roots
            .iter()
            .map(|root| self.reference(root.node.0 as usize, root.inverted as usize))
            .sum()
    }

    /// What a phase reads, as (node, phase)
    fn reads(&self, n: usize, phase: usize) -> Vec<(usize, usize)> {
        match self.build[n][phase] {
            Build::Given => Vec::new(),
            Build::Inverter => vec![(n, 1 - phase)],
            Build::Cell(index) => {
                let candidate = &self.candidates[n][index];
                candidate
                    .leaves
                    .iter()
                    .zip(&candidate.cell().leaf_inverted)
                    .map(|(leaf, &inverted)| (leaf.0 as usize, inverted as usize))
                    .collect()
            }
            Build::Fallback => match self.aig.get_node(AigNodeId(n as u32)) {
                Some(AigNode::And { left, right }) => [left, right]
                    .iter()
                    .map(|lit| (lit.node.0 as usize, lit.inverted as usize))
                    .collect(),
                _ => Vec::new(),
            },
        }
    }

    /// Area of the cell that builds a phase
    fn own_area(&self, n: usize, phase: usize) -> f64 {
        match self.build[n][phase] {
            Build::Given => 0.0,
            Build::Inverter => self.inverter_area,
            Build::Cell(index) => self.candidates[n][index].cell().area,
            Build::Fallback => FALLBACK_AREA,
        }
    }

    /// Add a reader of a phase: the area that enters the netlist for it
    fn reference(&mut self, n: usize, phase: usize) -> f64 {
        // Explicit stack: a carry chain is as deep as it is long
        let mut area = 0.0;
        let mut stack = vec![(n, phase)];
        while let Some((n, phase)) = stack.pop() {
            self.refs[n][phase] += 1;
            if self.refs[n][phase] == 1 {
                area += self.own_area(n, phase);
                stack.extend(self.reads(n, phase));
            }
        }
        area
    }

    /// Remove a reader of a phase: the area that leaves the netlist
    fn dereference(&mut self, n: usize, phase: usize) -> f64 {
        let mut area = 0.0;
        let mut stack = vec![(n, phase)];
        while let Some((n, phase)) = stack.pop() {
            self.refs[n][phase] -= 1;
            if self.refs[n][phase] == 0 {
                area += self.own_area(n, phase);
                stack.extend(self.reads(n, phase));
            }
        }
        area
    }

    /// When each phase of a node is ready, as it is built now
    fn arrival_of(&self, n: usize) -> [f64; 2] {
        // A phase's own cell; `None` behind an inverter
        let own = |phase: usize| {
            let ready = || {
                self.reads(n, phase)
                    .iter()
                    .map(|&(leaf, leaf_phase)| self.arrival[leaf][leaf_phase])
                    .fold(0.0f64, f64::max)
            };
            match self.build[n][phase] {
                Build::Given => Some(0.0),
                Build::Cell(index) => Some(ready() + self.candidates[n][index].cell().delay),
                Build::Fallback => Some(ready() + FALLBACK_DELAY),
                Build::Inverter => None,
            }
        };
        match (own(0), own(1)) {
            (Some(plain), Some(complement)) => [plain, complement],
            (Some(plain), None) => [plain, plain + self.inverter_delay],
            (None, Some(complement)) => [complement + self.inverter_delay, complement],
            (None, None) => [0.0; 2],
        }
    }

    /// Latest time each phase in the netlist may be ready
    fn required_times(
        &self,
        order: &[AigNodeId],
        roots: &[AigLit],
        targets: &[f64],
    ) -> Vec<[f64; 2]> {
        let mut required = vec![[f64::INFINITY; 2]; self.build.len()];
        for (root, &target) in roots.iter().zip(targets) {
            let slot = &mut required[root.node.0 as usize][root.inverted as usize];
            *slot = slot.min(target);
        }
        for &id in order.iter().rev() {
            let n = id.0 as usize;
            // The phase behind an inverter first, then what the cells read
            let phases = if self.build[n][1] == Build::Inverter {
                [1, 0]
            } else {
                [0, 1]
            };
            for phase in phases {
                if self.refs[n][phase] == 0 {
                    continue;
                }
                let delay = match self.build[n][phase] {
                    Build::Given => continue,
                    Build::Inverter => self.inverter_delay,
                    Build::Cell(index) => self.candidates[n][index].cell().delay,
                    Build::Fallback => FALLBACK_DELAY,
                };
                let needed = required[n][phase] - delay;
                for (leaf, leaf_phase) in self.reads(n, phase) {
                    required[leaf][leaf_phase] = required[leaf][leaf_phase].min(needed);
                }
            }
        }
        required
    }

    /// One pass of exact area recovery: each node in the netlist, taken out
    /// and put back the way that adds the least area and is still in time
    fn improve(&mut self, order: &[AigNodeId], roots: &[AigLit], targets: &[f64]) {
        let required = self.required_times(order, roots, targets);
        for &id in order {
            let n = id.0 as usize;
            if !matches!(self.aig.get_node(id), Some(AigNode::And { .. }))
                || self.build[n].contains(&Build::Fallback)
            {
                self.arrival[n] = self.arrival_of(n);
                continue;
            }
            // Readers other than the node's own inverter
            let mut outside = self.refs[n];
            for phase in 0..2 {
                if self.build[n][phase] == Build::Inverter && self.refs[n][phase] > 0 {
                    outside[1 - phase] -= 1;
                }
            }
            if outside == [0, 0] {
                self.arrival[n] = self.arrival_of(n);
                continue;
            }

            // Take the node out, down to one reader per phase read
            let wanted: Vec<usize> = (0..2).filter(|&p| outside[p] > 0).collect();
            for &phase in &wanted {
                self.refs[n][phase] -= outside[phase] - 1;
            }
            for &phase in &wanted {
                self.dereference(n, phase);
            }

            // The way it was, then every cell with an inverter for the
            // phase the cell does not give
            let current = self.build[n];
            let mut options = vec![current];
            for (index, candidate) in self.candidates[n].iter().enumerate() {
                let mut option = [Build::Inverter; 2];
                option[candidate.phase()] = Build::Cell(index);
                if option != current {
                    options.push(option);
                }
            }
            // (area, arrival, build)
            let mut best: Option<(f64, f64, [Build; 2])> = None;
            for (position, option) in options.into_iter().enumerate() {
                self.build[n] = option;
                let at = self.arrival_of(n);
                let in_time = wanted.iter().all(|&p| at[p] <= required[n][p] + EPS);
                if position > 0 && !in_time {
                    continue;
                }
                let mut area = 0.0;
                for &phase in &wanted {
                    area += self.reference(n, phase);
                }
                for &phase in &wanted {
                    self.dereference(n, phase);
                }
                let latest = wanted.iter().map(|&p| at[p]).fold(0.0f64, f64::max);
                if best
                    .is_none_or(|(a, t, _)| area < a - EPS || (area < a + EPS && latest < t - EPS))
                {
                    best = Some((area, latest, option));
                }
            }
            if let Some((_, _, option)) = best {
                self.build[n] = option;
            }
            for &phase in &wanted {
                self.reference(n, phase);
            }
            for &phase in &wanted {
                self.refs[n][phase] += outside[phase] - 1;
            }
            self.arrival[n] = self.arrival_of(n);
        }
    }

    /// Area of the netlist as it stands
    fn area(&self, order: &[AigNodeId]) -> f64 {
        order
            .iter()
            .map(|id| id.0 as usize)
            .flat_map(|n| (0..2).map(move |phase| (n, phase)))
            .filter(|&(n, phase)| self.refs[n][phase] > 0)
            .map(|(n, phase)| self.own_area(n, phase))
            .sum()
    }

    /// The mapping the netlist stands for
    fn result(&mut self, order: &[AigNodeId], roots: &[AigLit]) -> MappingResult {
        let mut result = MappingResult::new();
        let mapped = |candidate: &Candidate| {
            let cell = candidate.cell();
            MappedNode {
                cell_type: cell.cell_type.clone(),
                inputs: candidate
                    .leaves
                    .iter()
                    .copied()
                    .zip(cell.leaf_inverted.iter().copied())
                    .collect(),
                area: cell.area,
                delay: cell.delay,
                output_inverted: cell.output_inverted,
                truth_table: Some(candidate.truth_table),
                pin_mapping: Some(cell.pin_mapping.clone()),
            }
        };

        for &id in order {
            let n = id.0 as usize;
            self.arrival[n] = self.arrival_of(n);
            if self.refs[n] == [0, 0] {
                continue;
            }
            match self.aig.get_node(id) {
                Some(AigNode::Latch { data, .. }) => {
                    result.stats.record_cell("DFF_X1", 4.0);
                    result.mapped_nodes.insert(
                        id,
                        MappedNode {
                            cell_type: "DFF_X1".to_string(),
                            inputs: vec![(data.node, data.inverted)],
                            area: 4.0,
                            delay: 50.0,
                            output_inverted: false,
                            truth_table: None,
                            pin_mapping: None,
                        },
                    );
                }
                Some(AigNode::Barrier { data, .. }) => {
                    result.stats.record_cell("BARRIER_X1", 2.0);
                    result.mapped_nodes.insert(
                        id,
                        MappedNode {
                            cell_type: "BARRIER_X1".to_string(),
                            inputs: vec![(data.node, data.inverted)],
                            area: 2.0,
                            delay: 30.0,
                            output_inverted: false,
                            truth_table: None,
                            pin_mapping: None,
                        },
                    );
                }
                _ => {}
            }
            for phase in 0..2 {
                if self.refs[n][phase] == 0 {
                    continue;
                }
                match self.build[n][phase] {
                    Build::Cell(index) => {
                        let candidate = &self.candidates[n][index];
                        let cell = candidate.cell();
                        result.stats.record_cell(&cell.cell_type, cell.area);
                        if result.mapped_nodes.contains_key(&id) {
                            result.complements.insert(id, mapped(candidate));
                        } else {
                            result.mapped_nodes.insert(id, mapped(candidate));
                        }
                    }
                    Build::Inverter => result.stats.record_cell("INV", self.inverter_area),
                    Build::Given | Build::Fallback => {}
                }
            }
        }

        result.stats.critical_delay = roots
            .iter()
            .map(|root| self.arrival[root.node.0 as usize][root.inverted as usize])
            .fold(0.0, f64::max);
        result
    }
}
