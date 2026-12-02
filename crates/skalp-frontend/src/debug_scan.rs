//! Debug scan of self-timed blocks: which blocks still step, and which
//! channels hold a value nobody takes
//!
//! A hung async design gives no clock to stop and no cycle to look at: every
//! block simply waits on some channel. To see where, `skalp synth
//! --debug-scan` adds to every async block a step counter (Gray coded, so a
//! clocked reader that samples it while it changes is off by at most one
//! step), and collects, for every instance of such a block, its step count and
//! both phase bits of each of its stream channels into one vector at the top:
//!
//! * a channel is full while its sender's phase bit (`req`) differs from its
//!   receiver's (`ack`): a value is waiting to be taken;
//! * a block whose count does not move between two reads while one of its
//!   inputs is full, or while it waits to send on a full output, is stuck.
//!
//! The vector reaches the top through an output port added to every entity
//! between the top and the async blocks ([`SCAN_PORT`]). A clocked reader
//! (the standard library's `debug_scan_core`) synchronizes it, takes a
//! snapshot when the host asks, and sends it over the board's UART; it runs
//! on the design's clock, so it answers while every async block is stuck.
//!
//! [`scan_layout`] computes the vector's layout without changing anything
//! (the reader's width must be known before it is added to the source);
//! [`add_debug_scan`] adds the counters and ports and drives the top's
//! [`SCAN_VECTOR_SIGNAL`], which the added source declares.

use crate::hir::{
    EntityId, Hir, HirAssignmentType, HirBinaryOp, HirEventBlock, HirExpression, HirLValue,
    HirLiteral, HirPortDirection, HirStatement, HirType, PortId,
};
use crate::ncl_streams::{
    assign, bin, new_port, new_signal, Ids, STREAM_ACK_SUFFIX, STREAM_REQ_SUFFIX,
};
use serde::{Deserialize, Serialize};
use std::collections::HashMap;

/// Output port carrying the scan bits of an entity's async instances
pub const SCAN_PORT: &str = "__scan";
/// Output port of an async block: its step count, Gray coded
pub const SCAN_STEPS_PORT: &str = "__scan_steps";
/// The top's signal the collected bits drive (declared by the added source)
pub const SCAN_VECTOR_SIGNAL: &str = "__scan_vec";
/// The top's signal that takes over the design's own drive of its UART
/// transmit port (declared by the added source)
pub const SCAN_USER_TX_SIGNAL: &str = "__scan_user_tx";
/// The top's signal that drives the UART transmit port instead: the design's
/// own line, or the reader's while it sends (declared by the added source)
pub const SCAN_TX_SIGNAL: &str = "__scan_tx";
/// The step counter's registers in an async block: binary and Gray
const STEPS_BIN: &str = "__scan_bin";
const STEPS_GRAY: &str = "__scan_gray";

/// Where each async block's bits sit in the top's scan vector
#[derive(Debug, Clone, Serialize, Deserialize, PartialEq)]
pub struct ScanMap {
    /// The top entity
    pub design: String,
    /// Bits in the vector
    pub width: usize,
    /// Bits of each step counter
    pub steps_width: u32,
    pub blocks: Vec<ScanBlock>,
}

/// One instance of an async block
#[derive(Debug, Clone, Serialize, Deserialize, PartialEq)]
pub struct ScanBlock {
    /// Instance path from the top, `a.b.c`
    pub path: String,
    pub entity: String,
    /// First bit of its step count (Gray coded, `steps_width` bits)
    pub steps: usize,
    pub channels: Vec<ScanChannel>,
}

/// One stream port of an async block
#[derive(Debug, Clone, Serialize, Deserialize, PartialEq)]
pub struct ScanChannel {
    pub name: String,
    /// A stream output (the block sends) or input (it receives)
    pub output: bool,
    /// Bit of the sender's phase
    pub req: usize,
    /// Bit of the receiver's phase
    pub ack: usize,
}

/// A stream port of an async entity, after stream lowering: the data port
/// `P` with its phase ports `P__req` and `P__ack`
struct Stream {
    name: String,
    output: bool,
}

/// What an entity contributes to the scan vector
#[derive(Clone)]
enum Layout {
    /// An async block: its step counter and its streams' phase bits
    Block { streams: Vec<StreamName> },
    /// A clocked entity with async blocks below it: their bits, in
    /// instance order
    Parent { width: usize },
    /// Nothing below it steps on its own
    None,
}

#[derive(Clone)]
struct StreamName {
    name: String,
    output: bool,
}

fn streams_of(hir: &Hir, entity: EntityId) -> Vec<Stream> {
    let Some(e) = hir.entities.iter().find(|e| e.id == entity) else {
        return Vec::new();
    };
    let mut out = Vec::new();
    for p in &e.ports {
        let req = e
            .ports
            .iter()
            .find(|q| q.name == format!("{}{STREAM_REQ_SUFFIX}", p.name));
        let has_ack = e
            .ports
            .iter()
            .any(|q| q.name == format!("{}{STREAM_ACK_SUFFIX}", p.name));
        if let (Some(req), true) = (req, has_ack) {
            out.push(Stream {
                name: p.name.clone(),
                output: matches!(req.direction, HirPortDirection::Output),
            });
        }
    }
    out.sort_by(|a, b| a.name.cmp(&b.name));
    out
}

/// The `on()` block of an implementation (an event block with no trigger)
fn on_block(hir: &Hir, entity: EntityId) -> Option<usize> {
    let i = hir.implementations.iter().find(|i| i.entity == entity)?;
    i.event_blocks.iter().position(|b| b.triggers.is_empty())
}

struct Layouts<'a> {
    hir: &'a Hir,
    steps_width: u32,
    memo: HashMap<EntityId, Layout>,
}

impl Layouts<'_> {
    fn width(&mut self, entity: EntityId) -> usize {
        match self.layout(entity) {
            Layout::Block { streams } => self.steps_width as usize + 2 * streams.len(),
            Layout::Parent { width } => width,
            Layout::None => 0,
        }
    }

    fn layout(&mut self, entity: EntityId) -> Layout {
        if let Some(l) = self.memo.get(&entity) {
            return l.clone();
        }
        // a cycle of instances cannot occur in a valid design; guard anyway
        self.memo.insert(entity, Layout::None);
        let is_async = self
            .hir
            .entities
            .iter()
            .find(|e| e.id == entity)
            .is_some_and(|e| e.is_async);
        let layout = if is_async {
            if on_block(self.hir, entity).is_some() {
                Layout::Block {
                    streams: streams_of(self.hir, entity)
                        .into_iter()
                        .map(|s| StreamName {
                            name: s.name,
                            output: s.output,
                        })
                        .collect(),
                }
            } else {
                Layout::None
            }
        } else {
            let children: Vec<EntityId> = self
                .hir
                .implementations
                .iter()
                .find(|i| i.entity == entity)
                .map(|i| i.instances.iter().map(|x| x.entity).collect())
                .unwrap_or_default();
            let width: usize = children.into_iter().map(|c| self.width(c)).sum();
            if width == 0 {
                Layout::None
            } else {
                Layout::Parent { width }
            }
        };
        self.memo.insert(entity, layout.clone());
        layout
    }
}

fn entity_named(hir: &Hir, name: &str) -> Result<EntityId, String> {
    hir.entities
        .iter()
        .find(|e| e.name == name)
        .map(|e| e.id)
        .ok_or_else(|| format!("debug scan: no entity `{name}`"))
}

fn entity_name(hir: &Hir, id: EntityId) -> String {
    hir.entities
        .iter()
        .find(|e| e.id == id)
        .map(|e| e.name.clone())
        .unwrap_or_default()
}

/// The blocks under `entity`, with their bits from `base` on
fn collect_blocks(
    layouts: &mut Layouts<'_>,
    entity: EntityId,
    path: &str,
    base: usize,
    out: &mut Vec<ScanBlock>,
) {
    match layouts.layout(entity) {
        Layout::None => {}
        Layout::Block { streams } => {
            let w = layouts.steps_width as usize;
            out.push(ScanBlock {
                path: path.to_string(),
                entity: entity_name(layouts.hir, entity),
                steps: base,
                channels: streams
                    .iter()
                    .enumerate()
                    .map(|(k, s)| ScanChannel {
                        name: s.name.clone(),
                        output: s.output,
                        req: base + w + 2 * k,
                        ack: base + w + 2 * k + 1,
                    })
                    .collect(),
            });
        }
        Layout::Parent { .. } => {
            let instances: Vec<(String, EntityId)> = layouts
                .hir
                .implementations
                .iter()
                .find(|i| i.entity == entity)
                .map(|i| {
                    i.instances
                        .iter()
                        .map(|x| (x.name.clone(), x.entity))
                        .collect()
                })
                .unwrap_or_default();
            let mut off = base;
            for (name, child) in instances {
                let child_path = if path.is_empty() {
                    name
                } else {
                    format!("{path}.{name}")
                };
                collect_blocks(layouts, child, &child_path, off, out);
                off += layouts.width(child);
            }
        }
    }
}

/// The scan vector's layout for top entity `top`, on a design whose streams
/// have been lowered (`ncl_streams::lower_async_streams`). Changes nothing.
pub fn scan_layout(hir: &Hir, top: &str, steps_width: u32) -> Result<ScanMap, String> {
    let top_id = entity_named(hir, top)?;
    let mut layouts = Layouts {
        hir,
        steps_width,
        memo: HashMap::new(),
    };
    let width = layouts.width(top_id);
    if width == 0 {
        return Err(format!(
            "debug scan: `{top}` has no async block below it to scan"
        ));
    }
    if matches!(layouts.layout(top_id), Layout::Block { .. }) {
        return Err(format!(
            "debug scan: the top `{top}` is itself an async block; the scan needs a clocked top"
        ));
    }
    let mut blocks = Vec::new();
    collect_blocks(&mut layouts, top_id, "", 0, &mut blocks);
    Ok(ScanMap {
        design: top.to_string(),
        width,
        steps_width,
        blocks,
    })
}

fn lit(v: u64) -> HirExpression {
    HirExpression::Literal(HirLiteral::Integer(v))
}

/// Rewrites every assignment to port `from` (or to part of it) into one to
/// signal `to`
fn retarget_lvalue(lv: &mut HirLValue, from: PortId, to: crate::hir::SignalId) {
    match lv {
        HirLValue::Port(p) if *p == from => *lv = HirLValue::Signal(to),
        HirLValue::Index(base, _) | HirLValue::Range(base, _, _) => retarget_lvalue(base, from, to),
        HirLValue::FieldAccess { base, .. } => retarget_lvalue(base, from, to),
        _ => {}
    }
}

fn retarget_statements(stmts: &mut [HirStatement], from: PortId, to: crate::hir::SignalId) {
    for s in stmts {
        match s {
            HirStatement::Assignment(a) => retarget_lvalue(&mut a.lhs, from, to),
            HirStatement::If(i) => {
                retarget_statements(&mut i.then_statements, from, to);
                if let Some(e) = &mut i.else_statements {
                    retarget_statements(e, from, to);
                }
            }
            HirStatement::Match(m) => {
                for arm in &mut m.arms {
                    retarget_statements(&mut arm.statements, from, to);
                }
            }
            HirStatement::Block(b) => retarget_statements(b, from, to),
            HirStatement::For(f) => retarget_statements(&mut f.body, from, to),
            _ => {}
        }
    }
}

/// Adds the debug scan to a design whose streams have been lowered: a step
/// counter in every async block, an output port [`SCAN_PORT`] on every
/// clocked entity between `top` and them, and the drive of the top's
/// [`SCAN_VECTOR_SIGNAL`]. With `tx_port`, the top's UART transmit port: the
/// design's own drive of it moves to [`SCAN_USER_TX_SIGNAL`] and the port
/// follows [`SCAN_TX_SIGNAL`] (both declared by the added source, with the
/// reader between them).
pub fn add_debug_scan(
    hir: &mut Hir,
    others: &[&Hir],
    top: &str,
    steps_width: u32,
    tx_port: Option<&str>,
) -> Result<ScanMap, String> {
    let map = scan_layout(hir, top, steps_width)?;
    let top_id = entity_named(hir, top)?;
    let layouts: HashMap<EntityId, Layout> = {
        let mut l = Layouts {
            hir,
            steps_width,
            memo: HashMap::new(),
        };
        let ids: Vec<EntityId> = hir.entities.iter().map(|e| e.id).collect();
        for id in ids {
            l.layout(id);
        }
        l.memo
    };
    let widths: HashMap<EntityId, usize> = layouts
        .iter()
        .map(|(id, l)| {
            let w = match l {
                Layout::Block { streams } => steps_width as usize + 2 * streams.len(),
                Layout::Parent { width } => *width,
                Layout::None => 0,
            };
            (*id, w)
        })
        .collect();
    let mut all: Vec<&Hir> = vec![hir];
    all.extend_from_slice(others);
    let mut ids = Ids::new(&all);

    // 1. Ports: the step count of every async block, the scan bits of every
    //    clocked entity with async blocks below it (but the top)
    let mut steps_ports: HashMap<EntityId, PortId> = HashMap::new();
    let mut scan_ports: HashMap<EntityId, PortId> = HashMap::new();
    for e in &mut hir.entities {
        match layouts.get(&e.id) {
            Some(Layout::Block { .. }) => {
                let id = ids.port();
                e.ports.push(new_port(
                    id,
                    SCAN_STEPS_PORT.to_string(),
                    HirPortDirection::Output,
                    HirType::Bit(steps_width),
                ));
                steps_ports.insert(e.id, id);
            }
            Some(Layout::Parent { width }) if e.id != top_id => {
                let id = ids.port();
                e.ports.push(new_port(
                    id,
                    SCAN_PORT.to_string(),
                    HirPortDirection::Output,
                    HirType::Bit(*width as u32),
                ));
                scan_ports.insert(e.id, id);
            }
            _ => {}
        }
    }

    // 2. Implementations
    for implementation in &mut hir.implementations {
        let entity = implementation.entity;
        match layouts.get(&entity) {
            Some(Layout::Block { .. }) => {
                // the counter: binary, and Gray from the same next value, so
                // the Gray register changes one bit per step
                let bin_id = ids.signal();
                let gray_id = ids.signal();
                implementation.signals.push(new_signal(
                    bin_id,
                    STEPS_BIN.to_string(),
                    HirType::Bit(steps_width),
                    Some(0),
                ));
                implementation.signals.push(new_signal(
                    gray_id,
                    STEPS_GRAY.to_string(),
                    HirType::Bit(steps_width),
                    Some(0),
                ));
                let next = bin(HirExpression::Signal(bin_id), HirBinaryOp::Add, lit(1));
                let gray = bin(
                    next.clone(),
                    HirBinaryOp::Xor,
                    bin(next.clone(), HirBinaryOp::RightShift, lit(1)),
                );
                let a = assign(
                    &mut ids,
                    HirLValue::Signal(bin_id),
                    next,
                    HirAssignmentType::NonBlocking,
                );
                let g = assign(
                    &mut ids,
                    HirLValue::Signal(gray_id),
                    gray,
                    HirAssignmentType::NonBlocking,
                );
                let block: &mut HirEventBlock = implementation
                    .event_blocks
                    .iter_mut()
                    .find(|b| b.triggers.is_empty())
                    .expect("an async block in the layout has an on() block");
                block.statements.push(HirStatement::Assignment(a));
                block.statements.push(HirStatement::Assignment(g));
                implementation.assignments.push(assign(
                    &mut ids,
                    HirLValue::Port(steps_ports[&entity]),
                    HirExpression::Signal(gray_id),
                    HirAssignmentType::Combinational,
                ));
            }
            Some(Layout::Parent { .. }) => {
                // this entity's bits: each instance's, the first at bit 0
                let mut pieces: Vec<HirExpression> = Vec::new();
                for inst in &implementation.instances {
                    let field = |port: String| HirExpression::FieldAccess {
                        base: Box::new(match inst.variable_id {
                            Some(v) => HirExpression::Variable(v),
                            None => HirExpression::GenericParam(inst.name.clone()),
                        }),
                        field: port,
                    };
                    let connected = |port: String| {
                        inst.connections
                            .iter()
                            .find(|c| c.port == port)
                            .map(|c| c.expr.clone())
                            .unwrap_or_else(|| lit(0))
                    };
                    match layouts.get(&inst.entity) {
                        Some(Layout::Block { streams }) => {
                            pieces.push(field(SCAN_STEPS_PORT.to_string()));
                            for s in streams {
                                let req = format!("{}{STREAM_REQ_SUFFIX}", s.name);
                                let ack = format!("{}{STREAM_ACK_SUFFIX}", s.name);
                                // the block drives its own phase port; the
                                // other end's comes in on its connection
                                let (r, a) = if s.output {
                                    (field(req), connected(ack))
                                } else {
                                    (connected(req), field(ack))
                                };
                                pieces.push(r);
                                pieces.push(a);
                            }
                        }
                        Some(Layout::Parent { .. }) => {
                            pieces.push(field(SCAN_PORT.to_string()));
                        }
                        _ => {}
                    }
                }
                // a concatenation lists the most significant part first
                pieces.reverse();
                let value = if pieces.len() == 1 {
                    pieces.pop().unwrap()
                } else {
                    HirExpression::Concat(pieces)
                };
                let lhs = if entity == top_id {
                    let sig = implementation
                        .signals
                        .iter()
                        .find(|s| s.name == SCAN_VECTOR_SIGNAL)
                        .ok_or_else(|| {
                            format!("debug scan: the top `{top}` has no `{SCAN_VECTOR_SIGNAL}`")
                        })?;
                    if !matches!(sig.signal_type, HirType::Bit(w) if w as usize == widths[&top_id])
                    {
                        return Err(format!(
                            "debug scan: `{SCAN_VECTOR_SIGNAL}` must be bit[{}]",
                            widths[&top_id]
                        ));
                    }
                    HirLValue::Signal(sig.id)
                } else {
                    HirLValue::Port(scan_ports[&entity])
                };
                implementation.assignments.push(assign(
                    &mut ids,
                    lhs,
                    value,
                    HirAssignmentType::Combinational,
                ));
            }
            _ => {}
        }
    }

    // 3. The UART transmit port: the design's drive goes through the reader
    if let Some(tx) = tx_port {
        let port = hir
            .entities
            .iter()
            .find(|e| e.id == top_id)
            .and_then(|e| e.ports.iter().find(|p| p.name == tx))
            .map(|p| p.id)
            .ok_or_else(|| format!("debug scan: `{top}` has no port `{tx}`"))?;
        let implementation = hir
            .implementations
            .iter_mut()
            .find(|i| i.entity == top_id)
            .ok_or_else(|| format!("debug scan: `{top}` has no implementation"))?;
        let find = |name: &str| {
            implementation
                .signals
                .iter()
                .find(|s| s.name == name)
                .map(|s| s.id)
                .ok_or_else(|| format!("debug scan: the top `{top}` has no `{name}`"))
        };
        let user = find(SCAN_USER_TX_SIGNAL)?;
        let line = find(SCAN_TX_SIGNAL)?;
        for a in &mut implementation.assignments {
            retarget_lvalue(&mut a.lhs, port, user);
        }
        for b in &mut implementation.event_blocks {
            retarget_statements(&mut b.statements, port, user);
        }
        retarget_statements(&mut implementation.statements, port, user);
        implementation.assignments.push(assign(
            &mut ids,
            HirLValue::Port(port),
            HirExpression::Signal(line),
            HirAssignmentType::Combinational,
        ));
    }
    Ok(map)
}
