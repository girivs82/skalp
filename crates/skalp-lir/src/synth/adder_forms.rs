//! Additions written with a carry in, read back as plain arithmetic
//!
//! The standard library's adder computes `{0, a} + {0, b} + carry_in`, one
//! bit wider than its operands so that the carry out is the top bit, and
//! `a - b` is that adder on `a`, `~b` and a carry in of 1. Built as
//! written, each is two chains of full adders (the second adds one bit),
//! and nothing downstream can tell that one of them subtracts.
//!
//! Where the carry in is a constant, this pass rewrites the pair of
//! additions as what it computes:
//!
//! - carry in 0: `a + b`, with the carry out as the top bit;
//! - carry in 1 and a complemented second operand: `a - b`, whose top bit
//!   is `a >= b` (there is a carry out exactly when nothing is borrowed).
//!
//! The results are then ordinary `Add`, `Sub` and `Ge` nodes: one chain
//! each, and open to sharing one adder between an addition and a
//! subtraction of the same operands ([`super::arith_share`]).
//!
//! It is for targets that build arithmetic as logic. A target with a carry
//! chain maps the additions as they are written.

use crate::lir::{Lir, LirOp, LirSignalId};
use std::collections::{HashMap, HashSet};

/// The source of `signal` behind buffers that only pass it on
fn behind_buffers(lir: &Lir, driver: &HashMap<u32, usize>, mut signal: LirSignalId) -> LirSignalId {
    for _ in 0..lir.nodes.len() {
        let Some(&idx) = driver.get(&signal.0) else {
            break;
        };
        let node = &lir.nodes[idx];
        match node.op {
            LirOp::Buf { .. } | LirOp::Buffer { .. } if node.inputs.len() == 1 => {
                let source = node.inputs[0];
                if lir.signals[source.0 as usize].width != lir.signals[signal.0 as usize].width {
                    break;
                }
                signal = source;
            }
            _ => break,
        }
    }
    signal
}

/// The value of `signal` when a constant drives it
fn constant(lir: &Lir, driver: &HashMap<u32, usize>, signal: LirSignalId) -> Option<u64> {
    let signal = behind_buffers(lir, driver, signal);
    match lir.nodes[*driver.get(&signal.0)?].op {
        LirOp::Constant { value, .. } => Some(value),
        _ => None,
    }
}

/// The operand of `{0, operand}`: a concatenation of a constant zero bit
/// above a signal of `width` bits
fn zero_extended(
    lir: &Lir,
    driver: &HashMap<u32, usize>,
    signal: LirSignalId,
    width: u32,
) -> Option<LirSignalId> {
    let signal = behind_buffers(lir, driver, signal);
    let node = &lir.nodes[*driver.get(&signal.0)?];
    let LirOp::Concat { widths } = &node.op else {
        return None;
    };
    // The first operand of a concatenation is its most significant
    if widths.as_slice() != [1, width] || node.inputs.len() != 2 {
        return None;
    }
    if constant(lir, driver, node.inputs[0])? & 1 != 0 {
        return None;
    }
    let operand = node.inputs[1];
    (lir.signals[operand.0 as usize].width == width).then_some(operand)
}

/// The operand of `~operand`, of `width` bits
fn complemented(
    lir: &Lir,
    driver: &HashMap<u32, usize>,
    signal: LirSignalId,
    width: u32,
) -> Option<LirSignalId> {
    let signal = behind_buffers(lir, driver, signal);
    let node = &lir.nodes[*driver.get(&signal.0)?];
    match node.op {
        LirOp::Not { width: w } if w == width && node.inputs.len() == 1 => Some(node.inputs[0]),
        _ => None,
    }
}

/// Whether `op` only computes its output from its inputs, so that it
/// matters only as far as its output does
fn is_plain_logic(op: &LirOp) -> bool {
    matches!(
        op,
        LirOp::And { .. }
            | LirOp::Or { .. }
            | LirOp::Xor { .. }
            | LirOp::Not { .. }
            | LirOp::Nand { .. }
            | LirOp::Nor { .. }
            | LirOp::Buf { .. }
            | LirOp::Buffer { .. }
            | LirOp::Eq { .. }
            | LirOp::Ne { .. }
            | LirOp::Lt { .. }
            | LirOp::Le { .. }
            | LirOp::Gt { .. }
            | LirOp::Ge { .. }
            | LirOp::Mux2 { .. }
            | LirOp::RedAnd { .. }
            | LirOp::RedOr { .. }
            | LirOp::RedXor { .. }
            | LirOp::Concat { .. }
            | LirOp::RangeSelect { .. }
            | LirOp::ZeroExtend { .. }
            | LirOp::SignExtend { .. }
            | LirOp::Constant { .. }
    )
}

/// The signals whose value reaches something outside the plain logic: an
/// output, a register, a memory, or any operation not known to be plain
fn used_signals(lir: &Lir, driver: &HashMap<u32, usize>, pinned: &HashSet<u32>) -> HashSet<u32> {
    let mut used: HashSet<u32> = pinned.clone();
    let mut stack: Vec<u32> = pinned.iter().copied().collect();
    for node in &lir.nodes {
        if !is_plain_logic(&node.op) {
            for input in &node.inputs {
                if used.insert(input.0) {
                    stack.push(input.0);
                }
            }
        }
    }
    while let Some(signal) = stack.pop() {
        let Some(&idx) = driver.get(&signal) else {
            continue;
        };
        for input in &lir.nodes[idx].inputs {
            if used.insert(input.0) {
                stack.push(input.0);
            }
        }
    }
    used
}

/// Whether anything can read bit `bit` of `signal`: a reader whose own
/// result is used takes it. A buffer passes the question on, and a
/// selection of other bits does not take it.
fn bit_is_read(
    lir: &Lir,
    readers: &HashMap<u32, Vec<usize>>,
    used: &HashSet<u32>,
    signal: LirSignalId,
    bit: u32,
    depth: usize,
) -> bool {
    if depth > 16 {
        return true;
    }
    readers.get(&signal.0).into_iter().flatten().any(|&idx| {
        let node = &lir.nodes[idx];
        if is_plain_logic(&node.op) && !used.contains(&node.output.0) {
            return false;
        }
        match node.op {
            LirOp::RangeSelect { high, low, .. } => (low..=high).contains(&bit),
            LirOp::Buf { .. } | LirOp::Buffer { .. } => {
                bit_is_read(lir, readers, used, node.output, bit, depth + 1)
            }
            _ => true,
        }
    })
}

/// Rewrite each `{0, a} + {0, b} + carry_in` with a constant carry in as
/// the addition or subtraction it computes. Returns `None` when the design
/// has none, and the rewritten design otherwise.
pub fn plain_arithmetic(lir: &Lir) -> Option<Lir> {
    if lir.is_ncl {
        return None;
    }
    let mut driver: HashMap<u32, usize> = HashMap::new();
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
        driver.insert(node.output.0, idx);
        for input in &node.inputs {
            readers.entry(input.0).or_default().push(idx);
        }
        pinned.extend(node.clock.iter().chain(node.reset.iter()).map(|s| s.0));
    }

    let used = used_signals(lir, &driver, &pinned);

    /// One pair of additions to rewrite
    struct Found {
        /// The addition of the two operands, and the one of the carry in
        inner: usize,
        outer: usize,
        a: LirSignalId,
        b: LirSignalId,
        subtract: bool,
        width: u32,
    }
    let mut found: Vec<Found> = Vec::new();
    for (outer, node) in lir.nodes.iter().enumerate() {
        let LirOp::Add {
            width: wide,
            has_carry: false,
            const_b: None,
        } = node.op
        else {
            continue;
        };
        if node.inputs.len() != 2 || wide < 2 {
            continue;
        }
        let width = wide - 1;
        // Either operand may be the carry in
        for (sum, carry) in [(0, 1), (1, 0)] {
            let carry_in = node.inputs[carry];
            if lir.signals[carry_in.0 as usize].width != 1 {
                continue;
            }
            let Some(carry_in) = constant(lir, &driver, carry_in).map(|value| value & 1) else {
                continue;
            };
            let partial = node.inputs[sum];
            let Some(&inner) = driver.get(&partial.0) else {
                continue;
            };
            let inner_node = &lir.nodes[inner];
            let is_plain_add = matches!(
                inner_node.op,
                LirOp::Add { width: w, has_carry: false, const_b: None } if w == wide
            );
            // The partial sum is rewritten away, so nothing else may read it
            let only_reader = readers.get(&partial.0).is_some_and(|r| r == &[outer]);
            if !is_plain_add
                || inner_node.inputs.len() != 2
                || !only_reader
                || pinned.contains(&partial.0)
            {
                continue;
            }
            let (Some(a), Some(b)) = (
                zero_extended(lir, &driver, inner_node.inputs[0], width),
                zero_extended(lir, &driver, inner_node.inputs[1], width),
            ) else {
                continue;
            };
            if carry_in == 0 {
                found.push(Found {
                    inner,
                    outer,
                    a,
                    b,
                    subtract: false,
                    width,
                });
            } else if let Some(b) = complemented(lir, &driver, b, width) {
                found.push(Found {
                    inner,
                    outer,
                    a,
                    b,
                    subtract: true,
                    width,
                });
            } else if let Some(a) = complemented(lir, &driver, a, width) {
                // ~a + b + 1 is b - a
                found.push(Found {
                    inner,
                    outer,
                    a: b,
                    b: a,
                    subtract: true,
                    width,
                });
            }
            break;
        }
    }
    if found.is_empty() {
        return None;
    }

    let mut out = lir.clone();
    for (count, pair) in found.iter().enumerate() {
        let Found {
            inner,
            outer,
            a,
            b,
            subtract,
            width,
        } = *pair;
        let result = lir.nodes[outer].output;
        let path = lir.nodes[outer].path.clone();
        let base = lir.signals[result.0 as usize].name.clone();
        let top_is_read =
            pinned.contains(&result.0) || bit_is_read(lir, &readers, &used, result, width, 0);

        // The node of the partial sum becomes the arithmetic itself, and
        // the node of the carry in puts the top bit above its result
        let partial = lir.nodes[inner].output;
        out.signals[partial.0 as usize].driver = None;
        let top = out.add_signal(format!("{base}__top{count}"), 1);
        if !subtract && top_is_read {
            // One chain gives the sum and its carry out together
            out.nodes[inner].op = LirOp::Add {
                width,
                has_carry: true,
                const_b: None,
            };
            out.nodes[inner].inputs = vec![a, b];
            out.nodes[inner].output = result;
            out.signals[result.0 as usize].driver = Some(out.nodes[inner].id);
            // The second addition is gone; its node drives a constant
            // nothing reads
            out.nodes[outer].op = LirOp::Constant { width: 1, value: 0 };
            out.nodes[outer].inputs = Vec::new();
            out.nodes[outer].output = top;
            out.signals[top.0 as usize].driver = Some(out.nodes[outer].id);
            continue;
        }
        let low = out.add_signal(format!("{base}__plain{count}"), width);
        if subtract {
            out.nodes[inner].op = LirOp::Sub {
                width,
                has_borrow: false,
            };
            out.nodes[inner].inputs = vec![a, b];
            out.nodes[inner].output = low;
            if top_is_read {
                // A carry out of a + ~b + 1 means nothing was borrowed
                out.add_node(LirOp::Ge { width }, vec![a, b], top, path.clone());
            } else {
                out.add_node(
                    LirOp::Constant { width: 1, value: 0 },
                    vec![],
                    top,
                    path.clone(),
                );
            }
            out.nodes[outer].op = LirOp::Concat {
                widths: vec![1, width],
            };
            out.nodes[outer].inputs = vec![top, low];
        } else {
            out.nodes[inner].op = LirOp::Add {
                width,
                has_carry: false,
                const_b: None,
            };
            out.nodes[inner].inputs = vec![a, b];
            out.nodes[inner].output = low;
            out.add_node(
                LirOp::Constant { width: 1, value: 0 },
                vec![],
                top,
                path.clone(),
            );
            out.nodes[outer].op = LirOp::Concat {
                widths: vec![1, width],
            };
            out.nodes[outer].inputs = vec![top, low];
        }
        out.signals[low.0 as usize].driver = Some(out.nodes[inner].id);
    }
    Some(out)
}
