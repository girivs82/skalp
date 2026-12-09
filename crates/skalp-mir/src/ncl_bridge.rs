//! Handshake bridge between clocked modules and `async` (NCL) instances
//!
//! Every `async` entity has two implicit ports (see
//! `skalp_frontend::hir::NCL_REQ_PORT` / `NCL_ACK_PORT`): a request input and
//! an acknowledge output. A clocked parent drives an async instance with a
//! four-phase handshake: it sets the instance's data inputs, raises
//! `ncl_req`, waits for `ncl_ack`, reads the outputs, lowers `ncl_req` and
//! waits for `ncl_ack` to fall before changing the inputs again.
//!
//! This pass makes that handshake safe in hardware:
//!
//! * the request is registered once more in the parent's clock domain, so the
//!   data inputs (set in the same cycle as the request) have a full clock
//!   period to settle before the async instance sees the request;
//! * the acknowledge is synchronised into the parent's clock domain with two
//!   flip-flops, since it comes from a clockless block.
//!
//! It also gives every `async` module a behavioural acknowledge
//! (`ncl_ack = ncl_req`) when the design does not drive it. Synthesis replaces
//! that with a matched-delay completion signal (see `skalp_lir::ncl_expand`).

use crate::mir::{
    Assignment, AssignmentKind, Block, ContinuousAssign, DataType, EdgeSensitivity, EdgeType,
    Expression, ExpressionKind, LValue, Mir, Module, ModuleId, PortDirection, Process, ProcessId,
    ProcessKind, SensitivityList, Signal, SignalId, Statement, Value,
};
use skalp_frontend::hir::{NCL_ACK_PORT, NCL_REQ_PORT, NCL_RST_PORT};
use skalp_frontend::ncl_streams::{NCL_READY_SIGNAL, NCL_TICK_PORT};
use std::collections::HashMap;

/// Signal name suffixes of the bridge registers added to a clocked parent
const REQ_REG_SUFFIX: &str = "__ncl_req_q";
const ACK_RAW_SUFFIX: &str = "__ncl_ack_raw";
const ACK_SYNC_SUFFIX: &str = "__ncl_ack_s1";
const RST_A_SUFFIX: &str = "__ncl_rst_a";
const RST_B_SUFFIX: &str = "__ncl_rst_b";
const RST_ACK_S1_SUFFIX: &str = "__ncl_rst_ack_s1";
const RST_ACK_S2_SUFFIX: &str = "__ncl_rst_ack_s2";
const RST_SUFFIX: &str = "__ncl_rst";

/// Mark `id` as the first flip-flop of a two-flop synchroniser (as `#[cdc]`
/// would): its input, an async instance's acknowledge, changes with no
/// relation to the parent's clock, so static timing does not time paths into
/// it and simulators treat a change inside its window as a sample to resolve,
/// not a timing violation.
fn mark_synchroniser_first_stage(module: &mut Module, id: SignalId) {
    if let Some(signal) = module.signals.iter_mut().find(|s| s.id == id) {
        signal.cdc_config = Some(skalp_frontend::hir::CdcConfig {
            sync_stages: 2,
            from_domain: None,
            to_domain: None,
            cdc_type: skalp_frontend::hir::CdcType::TwoFF,
        });
    }
}

/// Apply the handshake bridge to every module of `mir`.
///
/// Returns one message per problem found in a module whose name is in
/// `reachable` (an empty set checks every module).
pub fn apply_ncl_bridges(
    mir: &mut Mir,
    reachable: &std::collections::HashSet<String>,
) -> Vec<String> {
    let mut errors = Vec::new();

    for module in mir.modules.iter_mut().filter(|m| m.is_async) {
        add_behavioural_ack(module);
    }

    let async_modules: HashMap<ModuleId, String> = mir
        .modules
        .iter()
        .filter(|m| m.is_async)
        .map(|m| (m.id, m.name.clone()))
        .collect();
    if async_modules.is_empty() {
        return errors;
    }

    add_reset_ports(mir);
    for module in mir.modules.iter_mut().filter(|m| m.is_async) {
        share_parent_request(module, &async_modules);
    }
    step_coalesced_children(mir);

    // Self-timed async modules and the name of their behavioural tick input
    let tick_ports: HashMap<ModuleId, String> = mir
        .modules
        .iter()
        .filter(|m| m.is_async && m.ports.iter().any(|p| p.name == NCL_TICK_PORT))
        .map(|m| (m.id, NCL_TICK_PORT.to_string()))
        .collect();

    for module in mir.modules.iter_mut().filter(|m| !m.is_async) {
        let check = reachable.is_empty() || reachable.contains(&module.name);
        if let Err(e) = bridge_module(module, &async_modules, &tick_ports) {
            if check {
                errors.extend(e);
            }
        }
    }
    errors
}

/// An async instance inside an async module is part of its parent's block
/// (it coalesces): its `on()` registers step with the parent's, once per
/// parent request. Connect its unconnected `ncl_req` to the parent's, so the
/// behavioural model steps it on the same edge and synthesis clocks it by the
/// parent's `go` strobe (see `skalp_lir::ncl_expand`).
fn share_parent_request(module: &mut Module, async_modules: &HashMap<ModuleId, String>) {
    let Some(req) = module
        .ports
        .iter()
        .find(|p| p.name == NCL_REQ_PORT && p.direction == PortDirection::Input)
        .map(|p| p.id)
    else {
        return;
    };
    for inst in module
        .instances
        .iter_mut()
        .filter(|i| async_modules.contains_key(&i.module))
    {
        inst.connections
            .entry(NCL_REQ_PORT.to_string())
            .or_insert_with(|| {
                Expression::with_unknown_type(ExpressionKind::Ref(LValue::Port(req)))
            });
    }
}

/// Give every instantiated async module the reset input `NCL_RST_PORT` (a
/// top-level async entity has none: it has no clocked parent to drive it),
/// and connect each async instance of an async module to its parent's
fn add_reset_ports(mir: &mut Mir) {
    let instantiated: std::collections::HashSet<ModuleId> = mir
        .modules
        .iter()
        .flat_map(|m| m.instances.iter().map(|i| i.module))
        .collect();
    let mut next_port = mir
        .modules
        .iter()
        .flat_map(|m| m.ports.iter().map(|p| p.id.0 + 1))
        .max()
        .unwrap_or(0);
    for module in mir
        .modules
        .iter_mut()
        .filter(|m| m.is_async && instantiated.contains(&m.id))
    {
        if module.ports.iter().any(|p| p.name == NCL_RST_PORT) {
            continue;
        }
        let Some(mut port) = module
            .ports
            .iter()
            .find(|p| p.name == NCL_REQ_PORT && p.direction == PortDirection::Input)
            .cloned()
        else {
            continue;
        };
        port.id = crate::mir::PortId(next_port);
        next_port += 1;
        port.name = NCL_RST_PORT.to_string();
        port.port_type = DataType::Bit(1);
        module.ports.push(port);
    }
    let with_reset: std::collections::HashSet<ModuleId> = mir
        .modules
        .iter()
        .filter(|m| m.ports.iter().any(|p| p.name == NCL_RST_PORT))
        .map(|m| m.id)
        .collect();
    for module in mir.modules.iter_mut().filter(|m| m.is_async) {
        let Some(rst) = port_ref(module, NCL_RST_PORT) else {
            continue;
        };
        for inst in module
            .instances
            .iter_mut()
            .filter(|i| with_reset.contains(&i.module))
        {
            inst.connections
                .entry(NCL_RST_PORT.to_string())
                .or_insert_with(|| rst.clone());
        }
    }
}

/// Behavioural step clock of an async module coalesced into a self-timed block
pub const NCL_STEP_TICK_PORT: &str = "__ncl_step_tick";
/// Behavioural step enable of an async module coalesced into a self-timed block
pub const NCL_STEP_EN_PORT: &str = "__ncl_step_en";

/// A self-timed block (stream ports) takes many steps while its request
/// stays high, so an async child coalesced into it must step with it on every
/// step, not on the request's rising edge. Give each such child (and its own
/// async children, recursively) a behavioural step clock and enable, driven
/// by the self-timed parent's tick and `ncl_req && __ncl_ready`. A module that
/// is also instantiated where it steps by request is cloned. Synthesis leaves
/// these ports unread: there the child's registers are clocked by the
/// parent's `go` strobe (see `skalp_lir::ncl_expand`).
fn step_coalesced_children(mir: &mut Mir) {
    let self_timed = |m: &Module| {
        m.is_async
            && m.ports.iter().any(|p| p.name == NCL_TICK_PORT)
            && m.signals.iter().any(|s| s.name == NCL_READY_SIGNAL)
    };
    let index: HashMap<ModuleId, usize> = mir
        .modules
        .iter()
        .enumerate()
        .map(|(i, m)| (m.id, i))
        .collect();
    // A child that would take the step ports: async, not itself self-timed
    let candidate = |id: &ModuleId, mir: &Mir| {
        index
            .get(id)
            .is_some_and(|&i| mir.modules[i].is_async && !self_timed(&mir.modules[i]))
    };

    // Which versions of each candidate are needed: stepped (under a
    // self-timed block) and/or plain (stepped by its own request)
    let mut stepped: std::collections::HashSet<ModuleId> = Default::default();
    let mut plain: std::collections::HashSet<ModuleId> = Default::default();
    let instantiated: std::collections::HashSet<ModuleId> = mir
        .modules
        .iter()
        .flat_map(|m| m.instances.iter().map(|i| i.module))
        .collect();
    for m in &mir.modules {
        if candidate(&m.id, mir) && !instantiated.contains(&m.id) {
            plain.insert(m.id);
        }
    }
    loop {
        let mut changed = false;
        for m in &mir.modules {
            let (gives_step, gives_plain) = if !m.is_async {
                (false, true)
            } else if self_timed(m) {
                (true, false)
            } else {
                (stepped.contains(&m.id), plain.contains(&m.id))
            };
            for inst in m.instances.iter().filter(|i| candidate(&i.module, mir)) {
                if gives_step {
                    changed |= stepped.insert(inst.module);
                }
                if gives_plain {
                    changed |= plain.insert(inst.module);
                }
            }
        }
        if !changed {
            break;
        }
    }
    if stepped.is_empty() {
        return;
    }

    // The stepped version of each module: converted in place, or a clone
    // when the plain version is needed too
    let mut next_module = mir.modules.iter().map(|m| m.id.0 + 1).max().unwrap_or(0);
    let mut stepped_version: HashMap<ModuleId, ModuleId> = HashMap::new();
    let mut ordered: Vec<ModuleId> = stepped.iter().copied().collect();
    ordered.sort_by_key(|id| id.0);
    for id in ordered {
        if plain.contains(&id) {
            let mut clone = mir.modules[index[&id]].clone();
            clone.id = ModuleId(next_module);
            next_module += 1;
            clone.name = format!("{}__stepped", clone.name);
            stepped_version.insert(id, clone.id);
            mir.modules.push(clone);
        } else {
            stepped_version.insert(id, id);
        }
    }
    let stepped_ids: std::collections::HashSet<ModuleId> =
        stepped_version.values().copied().collect();
    // Port ids are unique across the design (later passes look ports up by id)
    let mut next_port = mir
        .modules
        .iter()
        .flat_map(|m| m.ports.iter().map(|p| p.id.0 + 1))
        .max()
        .unwrap_or(0);

    for module in mir.modules.iter_mut() {
        let parent_stepped = stepped_ids.contains(&module.id);
        if parent_stepped {
            add_step_ports(module, &mut next_port);
        } else if !self_timed(module) {
            continue;
        }
        let tick = port_ref(
            module,
            if parent_stepped {
                NCL_STEP_TICK_PORT
            } else {
                NCL_TICK_PORT
            },
        );
        let en = if parent_stepped {
            port_ref(module, NCL_STEP_EN_PORT)
        } else {
            let req = port_ref(module, NCL_REQ_PORT);
            let ready = module
                .signals
                .iter()
                .find(|s| s.name == NCL_READY_SIGNAL)
                .map(|s| Expression::with_unknown_type(ExpressionKind::Ref(LValue::Signal(s.id))));
            match (req, ready) {
                (Some(req), Some(ready)) => {
                    Some(Expression::with_unknown_type(ExpressionKind::Binary {
                        op: crate::mir::BinaryOp::LogicalAnd,
                        left: Box::new(req),
                        right: Box::new(ready),
                    }))
                }
                _ => None,
            }
        };
        let (Some(tick), Some(en)) = (tick, en) else {
            continue;
        };
        for inst in module.instances.iter_mut() {
            let Some(&target) = stepped_version.get(&inst.module) else {
                continue;
            };
            inst.module = target;
            inst.connections
                .insert(NCL_STEP_TICK_PORT.to_string(), tick.clone());
            inst.connections
                .insert(NCL_STEP_EN_PORT.to_string(), en.clone());
        }
    }
}

fn port_ref(module: &Module, name: &str) -> Option<Expression> {
    module
        .ports
        .iter()
        .find(|p| p.name == name && p.direction == PortDirection::Input)
        .map(|p| Expression::with_unknown_type(ExpressionKind::Ref(LValue::Port(p.id))))
}

/// Add the behavioural step clock and enable inputs to a coalesced child
fn add_step_ports(module: &mut Module, next_port: &mut u32) {
    let Some(template) = module
        .ports
        .iter()
        .find(|p| p.name == NCL_REQ_PORT && p.direction == PortDirection::Input)
        .cloned()
    else {
        return;
    };
    for name in [NCL_STEP_TICK_PORT, NCL_STEP_EN_PORT] {
        if module.ports.iter().any(|p| p.name == name) {
            continue;
        }
        let mut port = template.clone();
        port.id = crate::mir::PortId(*next_port);
        *next_port += 1;
        port.name = name.to_string();
        port.port_type = DataType::Bit(1);
        module.ports.push(port);
    }
}

/// Drive `ncl_ack` from `ncl_req` in an async module that leaves it undriven
fn add_behavioural_ack(module: &mut Module) {
    let Some(ack) = module
        .ports
        .iter()
        .find(|p| p.name == NCL_ACK_PORT && p.direction == PortDirection::Output)
        .map(|p| p.id)
    else {
        return;
    };
    let Some(req) = module
        .ports
        .iter()
        .find(|p| p.name == NCL_REQ_PORT && p.direction == PortDirection::Input)
        .map(|p| p.id)
    else {
        return;
    };
    let driven = module
        .assignments
        .iter()
        .any(|a| lvalue_is_port(&a.lhs, ack))
        || module
            .processes
            .iter()
            .any(|p| block_drives_port(&p.body, ack));
    if !driven {
        module.assignments.push(ContinuousAssign {
            lhs: LValue::Port(ack),
            rhs: Expression::with_unknown_type(ExpressionKind::Ref(LValue::Port(req))),
            span: None,
        });
    }
}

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

fn lvalue_is_port(lv: &LValue, port: crate::mir::PortId) -> bool {
    matches!(lv, LValue::Port(p) if *p == port)
}

fn block_drives_port(block: &Block, port: crate::mir::PortId) -> bool {
    block.statements.iter().any(|s| match s {
        Statement::Assignment(a) => lvalue_is_port(&a.lhs, port),
        Statement::Block(b) => block_drives_port(b, port),
        Statement::If(i) => {
            block_drives_port(&i.then_block, port)
                || i.else_block
                    .as_ref()
                    .is_some_and(|b| block_drives_port(b, port))
        }
        _ => false,
    })
}

/// The single rising-edge clock of a clocked module's processes, if there is
/// exactly one
fn single_clock(module: &Module) -> Result<Option<LValue>, Vec<LValue>> {
    let mut clocks: Vec<LValue> = Vec::new();
    for process in &module.processes {
        if let SensitivityList::Edge(edges) = &process.sensitivity {
            for e in edges {
                if e.edge == EdgeType::Rising && !clocks.contains(&e.signal) {
                    clocks.push(e.signal.clone());
                }
            }
        }
    }
    match clocks.len() {
        0 => Ok(None),
        1 => Ok(clocks.pop()),
        _ => Err(clocks),
    }
}

fn bridge_module(
    module: &mut Module,
    async_modules: &HashMap<ModuleId, String>,
    tick_ports: &HashMap<ModuleId, String>,
) -> Result<(), Vec<String>> {
    let async_instances: Vec<usize> = module
        .instances
        .iter()
        .enumerate()
        .filter(|(_, i)| async_modules.contains_key(&i.module))
        .map(|(idx, _)| idx)
        .collect();
    if async_instances.is_empty() {
        return Ok(());
    }

    let mut errors = Vec::new();
    let clock = match single_clock(module) {
        Ok(Some(clk)) => clk,
        Ok(None) => {
            for &idx in &async_instances {
                let inst = &module.instances[idx];
                errors.push(format!(
                    "in `{}`: async instance `{}` of `{}` needs a clocked parent to drive its `{}`/`{}` handshake, but `{}` has no clocked process",
                    module.name,
                    inst.name,
                    async_modules[&inst.module],
                    NCL_REQ_PORT,
                    NCL_ACK_PORT,
                    module.name
                ));
            }
            return Err(errors);
        }
        Err(_) => {
            for &idx in &async_instances {
                let inst = &module.instances[idx];
                errors.push(format!(
                    "in `{}`: async instance `{}` of `{}` is in a module with several clocks; put it in a module with one clock so its `{}`/`{}` handshake has one clock domain",
                    module.name,
                    inst.name,
                    async_modules[&inst.module],
                    NCL_REQ_PORT,
                    NCL_ACK_PORT
                ));
            }
            return Err(errors);
        }
    };

    // Clock domain of the parent's existing registers on this clock, so the
    // bridge registers land in the same domain
    let clock_domain = module.signals.iter().find_map(|s| s.clock_domain);

    let mut statements: Vec<Statement> = Vec::new();
    let mut next_signal = module.signals.iter().map(|s| s.id.0 + 1).max().unwrap_or(0);

    for idx in async_instances {
        let inst_name = module.instances[idx].name.clone();
        let target = async_modules[&module.instances[idx].module].clone();

        let Some(req_expr) = module.instances[idx].connections.get(NCL_REQ_PORT).cloned() else {
            errors.push(format!(
                "in `{}`: async instance `{}` of `{}` is under a clocked parent but its `{}` is not connected; raise `{}` once its inputs are set and wait for `{}.{}`",
                module.name, inst_name, target, NCL_REQ_PORT, NCL_REQ_PORT, inst_name, NCL_ACK_PORT
            ));
            continue;
        };

        let mut new_signal = |module: &mut Module, suffix: &str| -> SignalId {
            let id = SignalId(next_signal);
            next_signal += 1;
            module.signals.push(Signal {
                id,
                name: format!("{}{}", inst_name, suffix),
                signal_type: DataType::Bit(1),
                initial: Some(Value::Integer(0)),
                clock_domain,
                clock_domain_name: None,
                span: None,
                memory_config: None,
                trace_config: None,
                cdc_config: None,
                path_exception: None,
                breakpoint_config: None,
                power_config: None,
                safety_context: None,
                detection_config: None,
                power_domain: None,
            });
            id
        };

        // A self-timed block (stream ports) steps on the parent's clock in
        // behavioural simulation
        if let Some(tick) = tick_ports.get(&module.instances[idx].module) {
            module.instances[idx]
                .connections
                .entry(tick.clone())
                .or_insert_with(|| {
                    Expression::with_unknown_type(ExpressionKind::Ref(clock.clone()))
                });
        }

        // Acknowledge, as the instance drives it
        let ack_raw = new_signal(module, ACK_RAW_SUFFIX);
        let read_ack = module.instances[idx].connections.get(NCL_ACK_PORT).cloned();
        module.instances[idx].connections.insert(
            NCL_ACK_PORT.to_string(),
            Expression::with_unknown_type(ExpressionKind::Ref(LValue::Signal(ack_raw))),
        );

        // Reset (see `NCL_RST_PORT`): high from power-up until the instance
        // has been seen idle (its acknowledge low, through two flip-flops),
        // two clocks at least; it never rises again
        let rst_a = new_signal(module, RST_A_SUFFIX);
        let rst_b = new_signal(module, RST_B_SUFFIX);
        let idle_s1 = new_signal(module, RST_ACK_S1_SUFFIX);
        mark_synchroniser_first_stage(module, idle_s1);
        let idle_s2 = new_signal(module, RST_ACK_S2_SUFFIX);
        let rst = new_signal(module, RST_SUFFIX);
        for id in [rst_a, rst_b, rst] {
            if let Some(signal) = module.signals.iter_mut().find(|s| s.id == id) {
                signal.initial = Some(Value::Integer(1));
            }
        }
        statements.push(nonblocking(
            LValue::Signal(rst_a),
            Expression::with_unknown_type(ExpressionKind::Literal(Value::Integer(0))),
        ));
        statements.push(nonblocking(LValue::Signal(rst_b), signal_ref(rst_a)));
        statements.push(nonblocking(LValue::Signal(idle_s1), signal_ref(ack_raw)));
        statements.push(nonblocking(LValue::Signal(idle_s2), signal_ref(idle_s1)));
        statements.push(nonblocking(
            LValue::Signal(rst),
            binary(
                crate::mir::BinaryOp::LogicalOr,
                signal_ref(rst_b),
                binary(
                    crate::mir::BinaryOp::LogicalAnd,
                    signal_ref(rst),
                    signal_ref(idle_s2),
                ),
            ),
        ));
        module.instances[idx]
            .connections
            .insert(NCL_RST_PORT.to_string(), signal_ref(rst));

        // Request: one more register stage in the parent's domain, held low
        // while the instance is in reset and for the clock after it leaves
        let req_q = new_signal(module, REQ_REG_SUFFIX);
        let not_rst = Expression::with_unknown_type(ExpressionKind::Unary {
            op: crate::mir::UnaryOp::Not,
            operand: Box::new(signal_ref(rst)),
        });
        statements.push(nonblocking(
            LValue::Signal(req_q),
            binary(crate::mir::BinaryOp::LogicalAnd, req_expr, not_rst),
        ));
        module.instances[idx]
            .connections
            .insert(NCL_REQ_PORT.to_string(), signal_ref(req_q));

        // Acknowledge: two-flop synchroniser into the parent's domain, only
        // when the parent reads it
        if let Some(read) = read_ack {
            let ExpressionKind::Ref(read_lv) = read.kind else {
                errors.push(format!(
                    "in `{}`: `{}.{}` is connected to an expression; read it as a signal",
                    module.name, inst_name, NCL_ACK_PORT
                ));
                continue;
            };
            let s1 = new_signal(module, ACK_SYNC_SUFFIX);
            mark_synchroniser_first_stage(module, s1);
            statements.push(nonblocking(LValue::Signal(s1), signal_ref(ack_raw)));
            statements.push(nonblocking(read_lv, signal_ref(s1)));
        }
    }

    if !statements.is_empty() {
        let id = ProcessId(
            module
                .processes
                .iter()
                .map(|p| p.id.0 + 1)
                .max()
                .unwrap_or(0),
        );
        module.processes.push(Process {
            id,
            kind: ProcessKind::Sequential,
            sensitivity: SensitivityList::Edge(vec![EdgeSensitivity {
                signal: clock,
                edge: EdgeType::Rising,
            }]),
            body: Block { statements },
            span: None,
        });
    }

    if errors.is_empty() {
        Ok(())
    } else {
        Err(errors)
    }
}

fn signal_ref(id: SignalId) -> Expression {
    Expression::with_unknown_type(ExpressionKind::Ref(LValue::Signal(id)))
}

fn binary(op: crate::mir::BinaryOp, left: Expression, right: Expression) -> Expression {
    Expression::with_unknown_type(ExpressionKind::Binary {
        op,
        left: Box::new(left),
        right: Box::new(right),
    })
}

fn nonblocking(lhs: LValue, rhs: Expression) -> Statement {
    Statement::Assignment(Assignment {
        lhs,
        rhs,
        kind: AssignmentKind::NonBlocking,
        span: None,
    })
}
