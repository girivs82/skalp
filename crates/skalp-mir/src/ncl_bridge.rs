//! What remains in MIR of the NCL handshake support
//!
//! The handshake bridge between clocked parents and `async` instances (the
//! registered request, the synchronised acknowledge, the reset, the
//! behavioural acknowledge) is a HIR pass, `skalp_frontend::ncl_bridge`, so
//! every flow sees it. What is left here is
//! [`handshake_clocked_process`], the behavioural model of an async
//! module's `on()` block, which the simulator uses. The step clock of async
//! modules coalesced into a self-timed block is added on HIR too
//! (`skalp_frontend::ncl_bridge::step_coalesced_children`).

use crate::mir::{
    Assignment, AssignmentKind, Block, ContinuousAssign, DataType, EdgeSensitivity, EdgeType,
    Expression, ExpressionKind, LValue, Mir, Module, ModuleId, PortDirection, Process, ProcessId,
    ProcessKind, SensitivityList, Signal, SignalId, Statement, Value,
};
use skalp_frontend::hir::{NCL_ACK_PORT, NCL_REQ_PORT, NCL_RST_PORT};
use skalp_frontend::ncl_streams::{NCL_READY_SIGNAL, NCL_TICK_PORT};
use std::collections::HashMap;

pub use skalp_frontend::ncl_bridge::{NCL_STEP_EN_PORT, NCL_STEP_TICK_PORT};

/// The behavioural model of an `async` module's `on()` block: its registers
/// take one write per request, at the rising edge of `ncl_req` (in hardware,
/// the bundled-data `go` strobe, a matched delay after the request). `None`
/// for any other process, or a module without the request port.
pub fn handshake_clocked_process(module: &Module, process: &Process) -> Option<Process> {
    if !module.is_async || process.kind != ProcessKind::Async {
        return None;
    }
    if !block_has_nonblocking(&process.body) {
        return None;
    }
    let req = module
        .ports
        .iter()
        .find(|p| p.name == NCL_REQ_PORT && p.direction == PortDirection::Input)?;
    // A self-timed block (stream ports) takes one step per rising edge of its
    // tick (the parent's clock) while it runs and its channels are ready
    let tick = module
        .ports
        .iter()
        .find(|p| p.name == NCL_TICK_PORT && p.direction == PortDirection::Input);
    let ready = module.signals.iter().find(|s| s.name == NCL_READY_SIGNAL);
    // An async child coalesced into a self-timed block steps with it
    let step_tick = module
        .ports
        .iter()
        .find(|p| p.name == NCL_STEP_TICK_PORT && p.direction == PortDirection::Input);
    let step_en = module
        .ports
        .iter()
        .find(|p| p.name == NCL_STEP_EN_PORT && p.direction == PortDirection::Input);
    if let (Some(tick), Some(en)) = (step_tick, step_en) {
        return Some(Process {
            id: process.id,
            kind: ProcessKind::Sequential,
            sensitivity: SensitivityList::Edge(vec![EdgeSensitivity {
                signal: LValue::Port(tick.id),
                edge: EdgeType::Rising,
            }]),
            body: Block {
                statements: vec![Statement::If(crate::mir::IfStatement {
                    condition: Expression::with_unknown_type(ExpressionKind::Ref(LValue::Port(
                        en.id,
                    ))),
                    then_block: process.body.clone(),
                    else_block: None,
                    span: None,
                })],
            },
            span: process.span.clone(),
        });
    }
    if let (Some(tick), Some(ready)) = (tick, ready) {
        let enabled = Expression::with_unknown_type(ExpressionKind::Binary {
            op: crate::mir::BinaryOp::LogicalAnd,
            left: Box::new(Expression::with_unknown_type(ExpressionKind::Ref(
                LValue::Port(req.id),
            ))),
            right: Box::new(Expression::with_unknown_type(ExpressionKind::Ref(
                LValue::Signal(ready.id),
            ))),
        });
        return Some(Process {
            id: process.id,
            kind: ProcessKind::Sequential,
            sensitivity: SensitivityList::Edge(vec![EdgeSensitivity {
                signal: LValue::Port(tick.id),
                edge: EdgeType::Rising,
            }]),
            body: Block {
                statements: vec![Statement::If(crate::mir::IfStatement {
                    condition: enabled,
                    then_block: process.body.clone(),
                    else_block: None,
                    span: None,
                })],
            },
            span: process.span.clone(),
        });
    }
    Some(Process {
        id: process.id,
        kind: ProcessKind::Sequential,
        sensitivity: SensitivityList::Edge(vec![EdgeSensitivity {
            signal: LValue::Port(req.id),
            edge: EdgeType::Rising,
        }]),
        body: process.body.clone(),
        span: process.span.clone(),
    })
}

fn block_has_nonblocking(block: &Block) -> bool {
    block.statements.iter().any(|s| match s {
        Statement::Assignment(a) => a.kind == AssignmentKind::NonBlocking,
        Statement::Block(b) => block_has_nonblocking(b),
        Statement::If(i) => {
            block_has_nonblocking(&i.then_block)
                || i.else_block.as_ref().is_some_and(block_has_nonblocking)
        }
        Statement::Case(c) => {
            c.items
                .iter()
                .any(|item| block_has_nonblocking(&item.block))
                || c.default.as_ref().is_some_and(block_has_nonblocking)
        }
        _ => false,
    })
}
