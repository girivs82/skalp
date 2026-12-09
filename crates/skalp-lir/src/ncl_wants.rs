//! Registered wants: a self-timed block's `ready` read from registers
//!
//! A self-timed block steps when `ready` is high: the AND, over its
//! channels, of "the next step does not use this channel, or it is ready"
//! (see `skalp_frontend::ncl_streams`). Whether the next step uses a channel
//! is a function of the block's state, and in a processor that function can
//! be large: which channels an instruction uses depends on the decoded
//! instruction, hundreds of state bits through hundreds of gates. Every step
//! changes that state, so `ready` can glitch until the whole cone has
//! settled, and only a timing check (the done delay outlasting the cone)
//! keeps the step latch from taking a glitch as a new step.
//!
//! This pass moves that part of `ready` in front of the block's registers.
//! Each largest piece of `ready`'s cone that reads nothing but the block's
//! own state (a "want": the next step uses this channel, say) gets a
//! register clocked by the block's strobe, loaded with the same function of
//! the registers' *next* values. After every step the register holds what
//! the piece would compute from the new state, so the block behaves exactly
//! as before, but `ready` now reads only these registers and the channels'
//! phase bits:
//!
//! * while the block waits, the wants are constant and each channel's phase
//!   bit changes at most once, so `ready` only rises, once, and cannot
//!   glitch;
//! * just after a step the wants change with the other registers, and
//!   `ready` settles within a register's clock-to-output and the few gates
//!   left in front of the step latch, a short local path inside the done
//!   delay instead of the whole cone.
//!
//! The new registers' data inputs are ordinary next-state logic, timed by
//! the existing "next state" bundle check. Their start values are the
//! pieces evaluated on the registers' start values. A piece whose logic
//! cannot be evaluated here (an operation this pass does not model, wider
//! than 64 bits, or reading a memory) is left as it was.

use crate::lir::{Lir, LirOp, LirSignalId};
use std::collections::{HashMap, HashSet};

/// Path prefix of the want registers and their next-value logic, under the
/// block's prefix
pub const WANT_PATH: &str = "ncl_bundle.want";

/// Give the pieces of `ready`'s cone that read only the block's own state
/// (registers clocked by `go`) registers of their own, loaded with the next
/// state's value (see the module documentation). Returns the signal the
/// step control should read as `ready` (a want register when the whole of
/// `ready` reads only state, else `ready` itself) and the number of want
/// registers added.
pub fn register_wants(lir: &mut Lir, ready: LirSignalId, go: LirSignalId) -> (LirSignalId, usize) {
    let mut analysis = Analysis::new(lir, go);
    let mut frontier: Vec<LirSignalId> = Vec::new();
    let mut cone_nodes: HashSet<usize> = HashSet::new();
    let mut seen: HashSet<LirSignalId> = HashSet::new();
    analysis.walk(ready, &mut frontier, &mut cone_nodes, &mut seen);

    let mut new_ready = ready;
    let mut added = 0usize;
    let mut next_memo: HashMap<LirSignalId, LirSignalId> = HashMap::new();
    for piece in frontier {
        let Some(init) = analysis.eval_initial(piece) else {
            continue;
        };
        let width = lir.signals[piece.0 as usize].width;
        let Some(next) = copy_on_next_state(lir, go, piece, &mut next_memo) else {
            continue;
        };
        let k = added;
        let want = lir.add_signal(format!("__ncl_want{k}"), width);
        lir.signals[want.0 as usize].initial = Some(init);
        let reg = lir.add_node(
            LirOp::Reg {
                width,
                has_enable: false,
                has_reset: false,
                async_reset: false,
                reset_value: Some(init),
            },
            vec![next],
            want,
            format!("{WANT_PATH}{k}"),
        );
        lir.nodes[reg.0 as usize].clock = Some(go);
        added += 1;
        if piece == ready {
            new_ready = want;
            continue;
        }
        // Only the nodes between the pieces and `ready` read the want; the
        // piece's other readers (send and receive conditions, data) keep the
        // combinational value, which equals the want once a step has settled
        for &node in &cone_nodes {
            for input in lir.nodes[node].inputs.iter_mut() {
                if *input == piece {
                    *input = want;
                }
            }
        }
    }
    (new_ready, added)
}

/// What `register_wants` needs to know about a block's signals
struct Analysis {
    /// Driving node of each signal
    driver: Vec<Option<usize>>,
    /// Ops, inputs, clocks and start values, copied so the netlist can grow
    nodes: Vec<(LirOp, Vec<LirSignalId>, Option<LirSignalId>)>,
    widths: Vec<u32>,
    initial: Vec<Option<u64>>,
    go: LirSignalId,
    state_only: HashMap<LirSignalId, bool>,
}

impl Analysis {
    fn new(lir: &Lir, go: LirSignalId) -> Self {
        Self {
            driver: lir
                .signals
                .iter()
                .map(|s| s.driver.map(|d| d.0 as usize))
                .collect(),
            nodes: lir
                .nodes
                .iter()
                .map(|n| (n.op.clone(), n.inputs.clone(), n.clock))
                .collect(),
            widths: lir.signals.iter().map(|s| s.width).collect(),
            initial: lir.signals.iter().map(|s| s.initial).collect(),
            go,
            state_only: HashMap::new(),
        }
    }

    /// A register of the block's state (a flip-flop the strobe clocks)
    fn is_state(&self, node: usize) -> bool {
        matches!(self.nodes[node].0, LirOp::Reg { .. }) && self.nodes[node].2 == Some(self.go)
    }

    /// Whether `sig` is computed from the block's state (and constants)
    /// alone, through logic this pass can copy and evaluate
    fn reads_only_state(&mut self, sig: LirSignalId) -> bool {
        if let Some(&known) = self.state_only.get(&sig) {
            return known;
        }
        // cycles through combinational logic do not occur; mark first so a
        // malformed netlist cannot recurse for ever
        self.state_only.insert(sig, false);
        let result = match self.driver.get(sig.0 as usize).copied().flatten() {
            None => false,
            Some(node) if self.is_state(node) => true,
            Some(node) => {
                if !copyable(&self.nodes[node].0) || self.widths[sig.0 as usize] > 64 {
                    false
                } else {
                    let inputs = self.nodes[node].1.clone();
                    inputs.iter().all(|&i| self.reads_only_state(i))
                }
            }
        };
        self.state_only.insert(sig, result);
        result
    }

    /// Whether `sig`'s cone reaches a state register at all (and is not a
    /// constant)
    fn reads_some_state(&self, sig: LirSignalId, seen: &mut HashSet<LirSignalId>) -> bool {
        if !seen.insert(sig) {
            return false;
        }
        match self.driver.get(sig.0 as usize).copied().flatten() {
            None => false,
            Some(node) if self.is_state(node) => true,
            Some(node) => self.nodes[node]
                .1
                .clone()
                .into_iter()
                .any(|i| self.reads_some_state(i, seen)),
        }
    }

    /// Walk `ready`'s cone from `sig`: the largest pieces that read only
    /// state go to `frontier`, the nodes passed on the way to `cone`
    fn walk(
        &mut self,
        sig: LirSignalId,
        frontier: &mut Vec<LirSignalId>,
        cone: &mut HashSet<usize>,
        seen: &mut HashSet<LirSignalId>,
    ) {
        if !seen.insert(sig) {
            return;
        }
        let Some(node) = self.driver.get(sig.0 as usize).copied().flatten() else {
            return;
        };
        if self.is_state(node) || matches!(self.nodes[node].0, LirOp::Constant { .. }) {
            return;
        }
        if self.reads_only_state(sig) {
            // a constant piece needs no register
            if self.reads_some_state(sig, &mut HashSet::new()) {
                frontier.push(sig);
            }
            return;
        }
        if !copyable(&self.nodes[node].0) {
            // arbiters, takes, matched delays: their own timing applies
            return;
        }
        cone.insert(node);
        for input in self.nodes[node].1.clone() {
            self.walk(input, frontier, cone, seen);
        }
    }

    /// The value of `sig` with every register at its start value, if this
    /// pass can evaluate its logic
    fn eval_initial(&self, sig: LirSignalId) -> Option<u64> {
        let mut memo = HashMap::new();
        self.eval(sig, &mut memo)
    }

    fn eval(&self, sig: LirSignalId, memo: &mut HashMap<LirSignalId, u64>) -> Option<u64> {
        if let Some(&v) = memo.get(&sig) {
            return Some(v);
        }
        let width = *self.widths.get(sig.0 as usize)?;
        if width > 64 {
            return None;
        }
        let node = self.driver.get(sig.0 as usize).copied().flatten()?;
        let value = if self.is_state(node) {
            self.initial[sig.0 as usize].unwrap_or(0)
        } else {
            let (op, inputs, _) = &self.nodes[node];
            let mut args = Vec::with_capacity(inputs.len());
            for &i in inputs {
                args.push((self.eval(i, memo)?, *self.widths.get(i.0 as usize)?));
            }
            eval_op(op, &args)?
        };
        let value = value & mask(width);
        memo.insert(sig, value);
        Some(value)
    }
}

/// Whether this pass can copy an operation in front of the registers and
/// evaluate it: plain combinational word logic
fn copyable(op: &LirOp) -> bool {
    matches!(
        op,
        LirOp::Constant { .. }
            | LirOp::Buf { .. }
            | LirOp::Buffer { .. }
            | LirOp::Not { .. }
            | LirOp::And { .. }
            | LirOp::Or { .. }
            | LirOp::Xor { .. }
            | LirOp::Nand { .. }
            | LirOp::Nor { .. }
            | LirOp::Eq { .. }
            | LirOp::Ne { .. }
            | LirOp::Lt { .. }
            | LirOp::Le { .. }
            | LirOp::Gt { .. }
            | LirOp::Ge { .. }
            | LirOp::Mux2 { .. }
            | LirOp::MuxN { .. }
            | LirOp::Concat { .. }
            | LirOp::BitSelect { .. }
            | LirOp::RangeSelect { .. }
            | LirOp::ZeroExtend { .. }
            | LirOp::RedAnd { .. }
            | LirOp::RedOr { .. }
            | LirOp::RedXor { .. }
            | LirOp::Add { .. }
            | LirOp::Sub { .. }
            | LirOp::Shl { .. }
            | LirOp::Shr { .. }
    )
}

fn mask(width: u32) -> u64 {
    if width >= 64 {
        u64::MAX
    } else {
        (1u64 << width) - 1
    }
}

/// One operation on values of at most 64 bits, each with its width; `None`
/// where the operation is not modelled
pub(crate) fn eval_op(op: &LirOp, args: &[(u64, u32)]) -> Option<u64> {
    let a = |i: usize| args.get(i).map(|&(v, _)| v);
    let fold = |f: fn(u64, u64) -> u64| -> Option<u64> {
        let mut it = args.iter().map(|&(v, _)| v);
        let first = it.next()?;
        Some(it.fold(first, f))
    };
    Some(match op {
        LirOp::Constant { value, .. } => *value,
        LirOp::Buf { .. } | LirOp::Buffer { .. } => a(0)?,
        LirOp::Not { width } => !a(0)? & mask(*width),
        LirOp::And { .. } => fold(|x, y| x & y)?,
        LirOp::Or { .. } => fold(|x, y| x | y)?,
        LirOp::Xor { .. } => fold(|x, y| x ^ y)?,
        LirOp::Nand { width } => !fold(|x, y| x & y)? & mask(*width),
        LirOp::Nor { width } => !fold(|x, y| x | y)? & mask(*width),
        LirOp::Eq { width } => u64::from(a(0)? & mask(*width) == a(1)? & mask(*width)),
        LirOp::Ne { width } => u64::from(a(0)? & mask(*width) != a(1)? & mask(*width)),
        LirOp::Lt { width } => u64::from(a(0)? & mask(*width) < a(1)? & mask(*width)),
        LirOp::Le { width } => u64::from(a(0)? & mask(*width) <= a(1)? & mask(*width)),
        LirOp::Gt { width } => u64::from(a(0)? & mask(*width) > a(1)? & mask(*width)),
        LirOp::Ge { width } => u64::from(a(0)? & mask(*width) >= a(1)? & mask(*width)),
        // [sel, else, then]
        LirOp::Mux2 { .. } => {
            if a(0)? & 1 == 1 {
                a(2)?
            } else {
                a(1)?
            }
        }
        // [sel, way 0, way 1, ...]; a way past the last reads 0
        LirOp::MuxN { .. } => {
            let sel = a(0)? as usize;
            args.get(1 + sel).map_or(0, |&(v, _)| v)
        }
        // the first operand is the most significant
        LirOp::Concat { widths } => {
            let mut value = 0u64;
            let mut shift = 0u32;
            for (i, &w) in widths.iter().enumerate().rev() {
                if shift + w > 64 {
                    return None;
                }
                value |= (a(i)? & mask(w)) << shift;
                shift += w;
            }
            value
        }
        LirOp::BitSelect { .. } => {
            let index = a(1)?;
            if index >= 64 {
                0
            } else {
                (a(0)? >> index) & 1
            }
        }
        LirOp::RangeSelect { high, low, .. } => {
            if *high >= 64 || low > high {
                return None;
            }
            (a(0)? >> low) & mask(high - low + 1)
        }
        LirOp::ZeroExtend { from, .. } => a(0)? & mask(*from),
        LirOp::RedAnd { width } => u64::from(a(0)? & mask(*width) == mask(*width)),
        LirOp::RedOr { width } => u64::from(a(0)? & mask(*width) != 0),
        LirOp::RedXor { width } => u64::from((a(0)? & mask(*width)).count_ones() % 2 == 1),
        LirOp::Add {
            width,
            has_carry,
            const_b,
        } => {
            let b = match a(1) {
                Some(b) => b,
                None => (*const_b)?,
            };
            let sum =
                (a(0)? as u128 + b as u128) & ((1u128 << (width + u32::from(*has_carry))) - 1);
            u64::try_from(sum).ok()?
        }
        LirOp::Sub { width, has_borrow } => {
            if *has_borrow {
                return None;
            }
            a(0)?.wrapping_sub(a(1)?) & mask(*width)
        }
        LirOp::Shl { width } => {
            let by = a(1)?;
            if by >= 64 {
                0
            } else {
                (a(0)? << by) & mask(*width)
            }
        }
        LirOp::Shr { width } => {
            let by = a(1)?;
            if by >= 64 {
                0
            } else {
                (a(0)? & mask(*width)) >> by
            }
        }
        _ => return None,
    })
}

/// A copy of `sig`'s logic reading each state register's next value (what
/// it loads on the next step) in place of its output. `None` if the cone
/// holds something that cannot be copied.
fn copy_on_next_state(
    lir: &mut Lir,
    go: LirSignalId,
    sig: LirSignalId,
    memo: &mut HashMap<LirSignalId, LirSignalId>,
) -> Option<LirSignalId> {
    if let Some(&copy) = memo.get(&sig) {
        return Some(copy);
    }
    let node = lir.signals[sig.0 as usize].driver?.0 as usize;
    let op = lir.nodes[node].op.clone();
    let copy = match op {
        LirOp::Reg {
            width,
            has_enable,
            has_reset,
            async_reset,
            reset_value,
        } if lir.nodes[node].clock == Some(go) => {
            // next = (srst ? reset value : (en ? d : q))
            let inputs = lir.nodes[node].inputs.clone();
            let name = lir.signals[sig.0 as usize].name.clone();
            let mut next = *inputs.first()?;
            if has_enable {
                let en = *inputs.get(1)?;
                let held = lir.add_signal(format!("{name}__want_next_en"), width);
                lir.add_node(
                    LirOp::Mux2 { width },
                    vec![en, sig, next],
                    held,
                    format!("{WANT_PATH}.next_en.{name}"),
                );
                next = held;
            }
            if has_reset && !async_reset {
                let srst = lir.nodes[node].reset?;
                let value = lir.add_signal(format!("{name}__want_next_rv"), width);
                lir.add_node(
                    LirOp::Constant {
                        width,
                        value: reset_value.unwrap_or(0),
                    },
                    Vec::new(),
                    value,
                    format!("{WANT_PATH}.next_rv.{name}"),
                );
                let reset = lir.add_signal(format!("{name}__want_next_rst"), width);
                lir.add_node(
                    LirOp::Mux2 { width },
                    vec![srst, next, value],
                    reset,
                    format!("{WANT_PATH}.next_rst.{name}"),
                );
                next = reset;
            }
            next
        }
        LirOp::Constant { .. } => sig,
        op if copyable(&op) => {
            let inputs = lir.nodes[node].inputs.clone();
            let mut copied = Vec::with_capacity(inputs.len());
            for input in inputs {
                copied.push(copy_on_next_state(lir, go, input, memo)?);
            }
            let name = lir.signals[sig.0 as usize].name.clone();
            let width = lir.signals[sig.0 as usize].width;
            let out = lir.add_signal(format!("{name}__want_next"), width);
            lir.add_node(op, copied, out, format!("{WANT_PATH}.next.{name}"));
            out
        }
        _ => return None,
    };
    memo.insert(sig, copy);
    Some(copy)
}

#[cfg(test)]
mod tests {
    use super::*;

    /// A block with one channel used only when a 4-bit counter is odd:
    /// `ready = !(cnt[0] == 1) | ok`, cnt loaded with cnt + 1 each step
    fn block() -> (Lir, LirSignalId, LirSignalId, LirSignalId, LirSignalId) {
        let mut lir = Lir::new("b".into());
        let go = lir.add_input("__ncl_go".into(), 1);
        let ok = lir.add_input("ok".into(), 1);
        let cnt = lir.add_signal("cnt".into(), 4);
        lir.signals[cnt.0 as usize].initial = Some(3);
        let one = lir.add_signal("one".into(), 4);
        lir.add_node(
            LirOp::Constant { width: 4, value: 1 },
            vec![],
            one,
            "one".into(),
        );
        let inc = lir.add_signal("inc".into(), 4);
        lir.add_node(
            LirOp::Add {
                width: 4,
                has_carry: false,
                const_b: None,
            },
            vec![cnt, one],
            inc,
            "inc".into(),
        );
        let reg = lir.add_node(
            LirOp::Reg {
                width: 4,
                has_enable: false,
                has_reset: false,
                async_reset: false,
                reset_value: Some(3),
            },
            vec![inc],
            cnt,
            "cnt_reg".into(),
        );
        lir.nodes[reg.0 as usize].clock = Some(go);
        let zero_idx = lir.add_signal("idx".into(), 2);
        lir.add_node(
            LirOp::Constant { width: 2, value: 0 },
            vec![],
            zero_idx,
            "idx".into(),
        );
        let odd = lir.add_signal("odd".into(), 1);
        lir.add_node(
            LirOp::BitSelect { width: 4 },
            vec![cnt, zero_idx],
            odd,
            "odd".into(),
        );
        let unused = lir.add_signal("unused".into(), 1);
        lir.add_node(LirOp::Not { width: 1 }, vec![odd], unused, "unused".into());
        let ready = lir.add_signal("__ncl_ready".into(), 1);
        lir.add_node(
            LirOp::Or { width: 1 },
            vec![unused, ok],
            ready,
            "ready".into(),
        );
        (lir, go, ok, ready, unused)
    }

    #[test]
    fn the_state_part_of_ready_gets_a_register_loaded_from_the_next_state() {
        let (mut lir, go, ok, ready, unused) = block();
        let (new_ready, added) = register_wants(&mut lir, ready, go);
        assert_eq!(added, 1);
        assert_eq!(new_ready, ready);
        let want = lir.get_signal("__ncl_want0").unwrap();
        // start value: cnt starts at 3 (odd), so the channel is wanted
        assert_eq!(want.initial, Some(0));
        let want_id = want.id;
        let reg = &lir.nodes[want.driver.unwrap().0 as usize];
        assert_eq!(reg.clock, Some(go));
        assert!(matches!(reg.op, LirOp::Reg { width: 1, .. }));
        // ready reads the want and the channel, nothing else
        let ready_node = &lir.nodes[lir.signals[ready.0 as usize].driver.unwrap().0 as usize];
        assert_eq!(ready_node.inputs, vec![want_id, ok]);
        // the want's data is the copy evaluated on cnt's next value (inc)
        let analysis = Analysis::new(&lir, go);
        let next = reg.inputs[0];
        // with cnt at its start value 3, inc = 4 (even): next want = 1
        assert_eq!(analysis.eval_initial(next), Some(1));
        // the original piece keeps its other readers
        assert!(lir.signals[unused.0 as usize].driver.is_some());
    }

    #[test]
    fn a_ready_reading_only_state_is_replaced_whole() {
        let mut lir = Lir::new("b".into());
        let go = lir.add_input("__ncl_go".into(), 1);
        let s = lir.add_signal("s".into(), 1);
        lir.signals[s.0 as usize].initial = Some(1);
        let ns = lir.add_signal("ns".into(), 1);
        lir.add_node(LirOp::Not { width: 1 }, vec![s], ns, "ns".into());
        let reg = lir.add_node(
            LirOp::Reg {
                width: 1,
                has_enable: false,
                has_reset: false,
                async_reset: false,
                reset_value: Some(1),
            },
            vec![ns],
            s,
            "s_reg".into(),
        );
        lir.nodes[reg.0 as usize].clock = Some(go);
        let ready = lir.add_signal("__ncl_ready".into(), 1);
        lir.add_node(LirOp::Buf { width: 1 }, vec![ns], ready, "ready".into());
        let (new_ready, added) = register_wants(&mut lir, ready, go);
        assert_eq!(added, 1);
        assert_ne!(new_ready, ready);
        assert_eq!(lir.signals[new_ready.0 as usize].initial, Some(0));
    }

    #[test]
    fn a_constant_piece_gets_no_register() {
        let mut lir = Lir::new("b".into());
        let go = lir.add_input("__ncl_go".into(), 1);
        let ok = lir.add_input("ok".into(), 1);
        let one = lir.add_signal("one".into(), 1);
        lir.add_node(
            LirOp::Constant { width: 1, value: 1 },
            vec![],
            one,
            "one".into(),
        );
        let never = lir.add_signal("never".into(), 1);
        lir.add_node(LirOp::Not { width: 1 }, vec![one], never, "never".into());
        let ready = lir.add_signal("__ncl_ready".into(), 1);
        lir.add_node(
            LirOp::Or { width: 1 },
            vec![never, ok],
            ready,
            "ready".into(),
        );
        assert_eq!(register_wants(&mut lir, ready, go), (ready, 0));
    }

    #[test]
    fn inputs_and_other_clocks_are_not_state() {
        let mut lir = Lir::new("b".into());
        let go = lir.add_input("__ncl_go".into(), 1);
        let other = lir.add_input("clk".into(), 1);
        let x = lir.add_input("x".into(), 1);
        let q = lir.add_signal("q".into(), 1);
        let reg = lir.add_node(
            LirOp::Reg {
                width: 1,
                has_enable: false,
                has_reset: false,
                async_reset: false,
                reset_value: Some(0),
            },
            vec![x],
            q,
            "q_reg".into(),
        );
        lir.nodes[reg.0 as usize].clock = Some(other);
        let ready = lir.add_signal("__ncl_ready".into(), 1);
        lir.add_node(LirOp::And { width: 1 }, vec![q, x], ready, "ready".into());
        let (new_ready, added) = register_wants(&mut lir, ready, go);
        assert_eq!((new_ready, added), (ready, 0));
    }

    #[test]
    fn operations_evaluate_as_synthesis_maps_them() {
        // Concat: first operand most significant
        assert_eq!(
            eval_op(&LirOp::Concat { widths: vec![4, 4] }, &[(0xA, 4), (0x5, 4)]),
            Some(0xA5)
        );
        // Mux2 [sel, else, then]
        assert_eq!(
            eval_op(&LirOp::Mux2 { width: 4 }, &[(1, 1), (2, 4), (9, 4)]),
            Some(9)
        );
        assert_eq!(
            eval_op(
                &LirOp::MuxN { width: 4, ways: 3 },
                &[(2, 2), (1, 4), (2, 4), (3, 4)]
            ),
            Some(3)
        );
        assert_eq!(
            eval_op(
                &LirOp::RangeSelect {
                    width: 8,
                    high: 5,
                    low: 2
                },
                &[(0b1011_0100, 8)]
            ),
            Some(0b1101)
        );
        assert_eq!(
            eval_op(
                &LirOp::Sub {
                    width: 4,
                    has_borrow: false
                },
                &[(1, 4), (2, 4)]
            ),
            Some(0xF)
        );
        assert_eq!(eval_op(&LirOp::RedXor { width: 3 }, &[(0b110, 3)]), Some(0));
        assert_eq!(
            eval_op(
                &LirOp::Mul {
                    width: 4,
                    result_width: 8,
                    signed: false
                },
                &[]
            ),
            None
        );
    }
}
