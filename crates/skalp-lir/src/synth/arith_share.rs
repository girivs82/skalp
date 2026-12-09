//! One adder for an addition and a subtraction of the same operands
//!
//! `if sub { a - b } else { a + b }` names two operations of which one
//! result is used at a time. Subtracting is adding the complement with a
//! carry in, so one adder with `b ^ sub` on its second operand and `sub` as
//! its carry in computes whichever is used, and the carry out of the
//! subtraction is the unsigned comparison of the same operands.
//!
//! The results are shared only where nothing can see the difference: every
//! reader of the addition is behind a multiplexer that passes it on while
//! the select has one value, and every reader of the subtraction (and of a
//! comparison) is behind the other value of the same select.

use crate::lir::{Lir, LirNode, LirOp, LirSignalId};
use std::collections::{HashMap, HashSet};

/// An addition and a subtraction built as one adder
#[derive(Debug, Clone, PartialEq)]
pub struct SharedAddSub {
    /// Index of the `Add` node, which is where the adder is built
    pub add: usize,
    /// Index of the `Sub` node
    pub sub: usize,
    /// Signal that tells which of the two is in use
    pub select: LirSignalId,
    /// Value of `select` while the subtraction is in use
    pub subtract_when: bool,
    /// Unsigned comparisons of the same operands, in use only while the
    /// subtraction is: node index, and whether the node's value is the
    /// complement of `a < b`
    pub compares: Vec<(usize, bool)>,
}

/// How far a result is followed through plain logic to the multiplexer
/// that gates it
const MAX_DEPTH: usize = 8;

struct Readers<'a> {
    lir: &'a Lir,
    /// Nodes that read each signal as an input
    readers: HashMap<u32, Vec<usize>>,
    /// Signals seen from outside the logic: ports, clocks and resets
    pinned: HashSet<u32>,
}

impl<'a> Readers<'a> {
    fn new(lir: &'a Lir) -> Self {
        let mut readers: HashMap<u32, Vec<usize>> = HashMap::new();
        let mut pinned: HashSet<u32> = lir
            .outputs
            .iter()
            .chain(&lir.detection_signals)
            .chain(&lir.clocks)
            .chain(&lir.resets)
            .map(|s| s.0)
            .collect();
        for (idx, node) in lir.nodes.iter().enumerate() {
            for input in &node.inputs {
                readers.entry(input.0).or_default().push(idx);
            }
            pinned.extend(node.clock.iter().chain(node.reset.iter()).map(|s| s.0));
        }
        Self {
            lir,
            readers,
            pinned,
        }
    }

    /// Whether the value of `signal` matters only while `select` is
    /// `value`: each reader is a multiplexer on `select` that takes it on
    /// that side alone, or plain logic whose own result matters only then.
    fn observed_only_when(
        &self,
        signal: LirSignalId,
        select: LirSignalId,
        value: bool,
        depth: usize,
    ) -> bool {
        if depth > MAX_DEPTH || signal == select || self.pinned.contains(&signal.0) {
            return false;
        }
        // A signal nothing reads is observed at no time at all (the
        // overflow flag of a library adder whose user takes only the sum)
        let Some(readers) = self.readers.get(&signal.0) else {
            return true;
        };
        readers.iter().all(|&reader| {
            let node = &self.lir.nodes[reader];
            match &node.op {
                LirOp::Mux2 { .. } if node.inputs.first() == Some(&select) => {
                    // Inputs: [sel, else_value, then_value]
                    let other_side = if value { 1 } else { 2 };
                    node.inputs.len() == 3 && node.inputs[other_side] != signal
                }
                LirOp::Mux2 { .. }
                | LirOp::And { .. }
                | LirOp::Or { .. }
                | LirOp::Xor { .. }
                | LirOp::Not { .. }
                | LirOp::Nand { .. }
                | LirOp::Nor { .. }
                | LirOp::Buf { .. }
                | LirOp::Buffer { .. }
                | LirOp::Eq { .. }
                | LirOp::Ne { .. }
                | LirOp::RedAnd { .. }
                | LirOp::RedOr { .. }
                | LirOp::RedXor { .. }
                | LirOp::Concat { .. }
                | LirOp::BitSelect { .. }
                | LirOp::RangeSelect { .. }
                | LirOp::ZeroExtend { .. }
                | LirOp::SignExtend { .. } => {
                    self.observed_only_when(node.output, select, value, depth + 1)
                }
                _ => false,
            }
        })
    }
}

impl Readers<'_> {
    /// The multiplexers that take `signal`, or plain logic of it, on one
    /// side alone: each one's select, and whether that side is its `then`
    fn gating_muxes(
        &self,
        signal: LirSignalId,
        depth: usize,
        found: &mut Vec<(LirSignalId, bool)>,
    ) {
        if depth > MAX_DEPTH {
            return;
        }
        for &reader in self.readers.get(&signal.0).into_iter().flatten() {
            let node = &self.lir.nodes[reader];
            match &node.op {
                LirOp::Mux2 { .. } if node.inputs.len() == 3 && node.inputs[0] != signal => {
                    // Inputs: [sel, else_value, then_value]
                    let on_else = node.inputs[1] == signal;
                    let on_then = node.inputs[2] == signal;
                    if on_else != on_then && !found.contains(&(node.inputs[0], on_then)) {
                        found.push((node.inputs[0], on_then));
                    }
                }
                LirOp::Buf { .. }
                | LirOp::Buffer { .. }
                | LirOp::Concat { .. }
                | LirOp::RangeSelect { .. }
                | LirOp::ZeroExtend { .. }
                | LirOp::SignExtend { .. } => self.gating_muxes(node.output, depth + 1, found),
                _ => {}
            }
        }
    }
}

/// The additions and subtractions of `lir` that one adder can serve.
///
/// `eligible` says whether a node is built as logic here at all (not on a
/// carry chain, for one).
pub fn find_shared_add_sub(lir: &Lir, eligible: impl Fn(&LirNode) -> bool) -> Vec<SharedAddSub> {
    if lir.is_ncl {
        return Vec::new();
    }
    let readers = Readers::new(lir);
    // Subtractions and comparisons by (minuend, subtrahend, width)
    let mut subs: HashMap<(u32, u32, u32), usize> = HashMap::new();
    let mut compares: HashMap<(u32, u32, u32), Vec<(usize, bool)>> = HashMap::new();
    for (idx, node) in lir.nodes.iter().enumerate() {
        if node.inputs.len() != 2 || !eligible(node) {
            continue;
        }
        let (first, second) = (node.inputs[0].0, node.inputs[1].0);
        match &node.op {
            LirOp::Sub {
                width,
                has_borrow: false,
            } => {
                subs.entry((first, second, *width)).or_insert(idx);
            }
            // As `a < b` of the subtraction `a - b`
            LirOp::Lt { width } => compares
                .entry((first, second, *width))
                .or_default()
                .push((idx, false)),
            LirOp::Ge { width } => compares
                .entry((first, second, *width))
                .or_default()
                .push((idx, true)),
            LirOp::Gt { width } => compares
                .entry((second, first, *width))
                .or_default()
                .push((idx, false)),
            LirOp::Le { width } => compares
                .entry((second, first, *width))
                .or_default()
                .push((idx, true)),
            _ => {}
        }
    }

    let mut shared = Vec::new();
    let mut taken: HashSet<usize> = HashSet::new();
    for (idx, node) in lir.nodes.iter().enumerate() {
        let LirOp::Add {
            width,
            has_carry: false,
            const_b: None,
        } = &node.op
        else {
            continue;
        };
        if node.inputs.len() != 2 || !eligible(node) {
            continue;
        }
        let key = (node.inputs[0].0, node.inputs[1].0, *width);
        let Some(&sub) = subs.get(&key) else {
            continue;
        };
        if taken.contains(&sub) {
            continue;
        }
        let sub_output = lir.nodes[sub].output;

        // The select of a multiplexer that takes the sum on one side,
        // directly or behind plain logic (a library adder passes its sum
        // through a selection and buffers)
        let mut candidates: Vec<(LirSignalId, bool)> = Vec::new();
        readers.gating_muxes(node.output, 0, &mut candidates);
        let Some(&(select, add_when)) = candidates.iter().find(|&&(select, add_when)| {
            readers.observed_only_when(node.output, select, add_when, 0)
                && readers.observed_only_when(sub_output, select, !add_when, 0)
        }) else {
            continue;
        };

        taken.insert(sub);
        shared.push(SharedAddSub {
            add: idx,
            sub,
            select,
            subtract_when: !add_when,
            compares: compares
                .get(&key)
                .into_iter()
                .flatten()
                .copied()
                .filter(|&(compare, _)| {
                    readers.observed_only_when(lir.nodes[compare].output, select, !add_when, 0)
                })
                .collect(),
        });
    }
    shared
}
