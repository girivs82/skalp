//! Handshake bridge between clocked entities and `async` (NCL) instances
//!
//! Every `async` entity has two implicit ports ([`NCL_REQ_PORT`],
//! [`NCL_ACK_PORT`]): a request input and an acknowledge output. A clocked
//! parent drives an async instance with a four-phase handshake: it sets the
//! instance's data inputs, raises `ncl_req`, waits for `ncl_ack`, reads the
//! outputs, lowers `ncl_req` and waits for `ncl_ack` to fall before changing
//! the inputs again.
//!
//! This pass makes that handshake safe in hardware, on HIR, so every flow
//! sees the same design (MIR lowering, simulation, synthesis, and the
//! SystemVerilog, VHDL and skalp emitters):
//!
//! * the request is registered once more in the parent's clock domain, so
//!   the data inputs (set in the same cycle as the request) have a full clock
//!   period to settle before the async instance sees the request;
//! * the acknowledge is synchronised into the parent's clock domain with two
//!   flip-flops, since it comes from a clockless block;
//! * every instantiated async entity gets the reset input [`NCL_RST_PORT`]:
//!   a clocked parent holds it high from power-up until the instance has been
//!   seen idle; an async parent passes its own to its async children.
//!
//! It also gives every `async` entity a behavioural acknowledge
//! (`ncl_ack = ncl_req`) when the design does not drive it. Synthesis
//! replaces that with a matched-delay completion signal (see
//! `skalp_lir::ncl_expand`), and an async child under an async parent shares
//! the parent's request (it coalesces into the parent's block).

use crate::hir::*;
use crate::ncl_streams::{map_expr_mut, map_statements_mut, new_port, new_signal, Ids};
use crate::ncl_streams::{NCL_READY_SIGNAL, NCL_TICK_PORT};
use std::collections::{HashMap, HashSet};

/// Signal name suffixes of the bridge registers added to a clocked parent
const REQ_REG_SUFFIX: &str = "__ncl_req_q";
const ACK_SYNC_SUFFIX: &str = "__ncl_ack_s1";
const ACK_SYNC2_SUFFIX: &str = "__ncl_ack_s2";
const RST_A_SUFFIX: &str = "__ncl_rst_a";
const RST_B_SUFFIX: &str = "__ncl_rst_b";
const RST_ACK_S1_SUFFIX: &str = "__ncl_rst_ack_s1";
const RST_ACK_S2_SUFFIX: &str = "__ncl_rst_ack_s2";
const RST_SUFFIX: &str = "__ncl_rst";

/// Behavioural step clock of an async entity coalesced into a self-timed block
pub const NCL_STEP_TICK_PORT: &str = "__ncl_step_tick";
/// Behavioural step enable of an async entity coalesced into a self-timed block
pub const NCL_STEP_EN_PORT: &str = "__ncl_step_en";

/// A problem the bridge found: the entity it is in, and the message
pub type BridgeError = (String, String);

/// Apply the handshake bridge to every entity of `hir`. Returns one error
/// per problem, with the entity it is in, so the caller can report those of
/// the entities the design uses.
pub fn apply_ncl_bridges(hir: &mut Hir) -> Vec<BridgeError> {
    let mut errors = Vec::new();
    let async_entities: HashMap<EntityId, String> = hir
        .entities
        .iter()
        .filter(|e| e.is_async)
        .map(|e| (e.id, e.name.clone()))
        .collect();
    if async_entities.is_empty() {
        return errors;
    }
    let mut ids = Ids::new(&[&*hir]);
    let mut next_block = hir
        .implementations
        .iter()
        .flat_map(|i| i.event_blocks.iter().map(|b| b.id.0 + 1))
        .max()
        .unwrap_or(0);

    add_behavioural_acks(hir, &mut ids);
    add_reset_ports(hir, &mut ids);
    connect_async_children(hir);

    let tick_entities: HashSet<EntityId> = hir
        .entities
        .iter()
        .filter(|e| e.is_async && e.ports.iter().any(|p| p.name == NCL_TICK_PORT))
        .map(|e| e.id)
        .collect();
    let clocked: Vec<(usize, String)> = hir
        .implementations
        .iter()
        .enumerate()
        .filter_map(|(idx, imp)| {
            let entity = hir.entities.iter().find(|e| e.id == imp.entity)?;
            (!entity.is_async).then(|| (idx, entity.name.clone()))
        })
        .collect();
    for (idx, name) in clocked {
        let block = BlockId(next_block);
        let imp = &mut hir.implementations[idx];
        match bridge_implementation(imp, &name, &async_entities, &tick_entities, &mut ids, block) {
            Ok(true) => next_block += 1,
            Ok(false) => {}
            Err(e) => errors.extend(e.into_iter().map(|m| (name.clone(), m))),
        }
    }
    step_coalesced_children(hir, &mut ids);
    errors
}

/// Whether `entity` is a self-timed block: async, with stream ports (its
/// tick input and ready signal)
fn is_self_timed(entity: &HirEntity, imp: Option<&HirImplementation>) -> bool {
    entity.is_async
        && entity.ports.iter().any(|p| p.name == NCL_TICK_PORT)
        && imp.is_some_and(|i| i.signals.iter().any(|s| s.name == NCL_READY_SIGNAL))
}

/// A self-timed block (stream ports) takes many steps while its request
/// stays high, so an async child coalesced into it must step with it on
/// every step, not on the request's rising edge. Give each such child (and
/// its own async children, recursively) a behavioural step clock and enable
/// ([`NCL_STEP_TICK_PORT`], [`NCL_STEP_EN_PORT`]), driven by the self-timed
/// parent's tick and `ncl_req && __ncl_ready`. An entity that is also
/// instantiated where it steps by request is cloned (`<name>__stepped`).
/// Synthesis leaves these ports unread: there the child's registers are
/// clocked by the parent's `go` strobe (see `skalp_lir::ncl_expand`).
///
/// Returns the names of the entities whose instances it changed.
fn step_coalesced_children(hir: &mut Hir, ids: &mut Ids) -> Vec<String> {
    let impl_of: HashMap<EntityId, usize> = hir
        .implementations
        .iter()
        .enumerate()
        .map(|(i, imp)| (imp.entity, i))
        .collect();
    let self_timed: HashSet<EntityId> = hir
        .entities
        .iter()
        .filter(|e| is_self_timed(e, impl_of.get(&e.id).map(|&i| &hir.implementations[i])))
        .map(|e| e.id)
        .collect();
    // A child that would take the step ports: async, not itself self-timed
    let candidates: HashSet<EntityId> = hir
        .entities
        .iter()
        .filter(|e| e.is_async && !self_timed.contains(&e.id))
        .map(|e| e.id)
        .collect();
    let is_async: HashSet<EntityId> = hir
        .entities
        .iter()
        .filter(|e| e.is_async)
        .map(|e| e.id)
        .collect();

    // Which versions of each candidate are needed: stepped (under a
    // self-timed block) and/or plain (stepped by its own request)
    let mut stepped: HashSet<EntityId> = HashSet::new();
    let mut plain: HashSet<EntityId> = HashSet::new();
    let instantiated: HashSet<EntityId> = hir
        .implementations
        .iter()
        .flat_map(|i| i.instances.iter().map(|inst| inst.entity))
        .collect();
    for id in &candidates {
        if !instantiated.contains(id) {
            plain.insert(*id);
        }
    }
    loop {
        let mut changed = false;
        for imp in &hir.implementations {
            let (gives_step, gives_plain) = if !is_async.contains(&imp.entity) {
                (false, true)
            } else if self_timed.contains(&imp.entity) {
                (true, false)
            } else {
                (stepped.contains(&imp.entity), plain.contains(&imp.entity))
            };
            for inst in imp
                .instances
                .iter()
                .filter(|i| candidates.contains(&i.entity))
            {
                if gives_step {
                    changed |= stepped.insert(inst.entity);
                }
                if gives_plain {
                    changed |= plain.insert(inst.entity);
                }
            }
        }
        if !changed {
            break;
        }
    }
    if stepped.is_empty() {
        return Vec::new();
    }

    // The stepped version of each entity: converted in place, or a clone
    // when the plain version is needed too
    let mut next_entity = hir.entities.iter().map(|e| e.id.0 + 1).max().unwrap_or(0);
    let mut stepped_version: HashMap<EntityId, EntityId> = HashMap::new();
    let mut ordered: Vec<EntityId> = stepped.iter().copied().collect();
    ordered.sort_by_key(|id| id.0);
    for id in ordered {
        if plain.contains(&id) {
            let Some(entity) = hir.entities.iter().find(|e| e.id == id).cloned() else {
                continue;
            };
            let mut clone = entity;
            clone.id = EntityId(next_entity);
            next_entity += 1;
            clone.name = format!("{}__stepped", clone.name);
            if let Some(&i) = impl_of.get(&id) {
                let mut imp = hir.implementations[i].clone();
                imp.entity = clone.id;
                hir.implementations.push(imp);
            }
            stepped_version.insert(id, clone.id);
            hir.entities.push(clone);
        } else {
            stepped_version.insert(id, id);
        }
    }

    // Step ports on each stepped version
    let mut step_ports: HashMap<EntityId, (PortId, PortId)> = HashMap::new();
    for entity in hir.entities.iter_mut() {
        if !stepped_version.values().any(|&v| v == entity.id) {
            continue;
        }
        let mut port = |name: &str, entity: &mut HirEntity| -> PortId {
            if let Some(p) = entity.ports.iter().find(|p| p.name == name) {
                return p.id;
            }
            let id = ids.port();
            entity.ports.push(new_port(
                id,
                name.to_string(),
                HirPortDirection::Input,
                HirType::Bit(1),
            ));
            id
        };
        let tick = port(NCL_STEP_TICK_PORT, entity);
        let en = port(NCL_STEP_EN_PORT, entity);
        step_ports.insert(entity.id, (tick, en));
    }

    // Connect them: from a self-timed parent's tick and enable, or from a
    // stepped parent's own step ports
    let entity_ports: HashMap<EntityId, Vec<HirPort>> = hir
        .entities
        .iter()
        .map(|e| (e.id, e.ports.clone()))
        .collect();
    let input = |entity: EntityId, name: &str| {
        entity_ports.get(&entity).and_then(|ports| {
            ports
                .iter()
                .find(|p| p.name == name && matches!(p.direction, HirPortDirection::Input))
                .map(|p| p.id)
        })
    };
    let mut changed = Vec::new();
    for imp in hir.implementations.iter_mut() {
        let parent = imp.entity;
        let (tick, en) = if let Some(&(tick, en)) = step_ports.get(&parent) {
            (HirExpression::Port(tick), HirExpression::Port(en))
        } else if self_timed.contains(&parent) {
            let (Some(tick), Some(req), Some(ready)) = (
                input(parent, NCL_TICK_PORT),
                input(parent, NCL_REQ_PORT),
                imp.signals
                    .iter()
                    .find(|s| s.name == NCL_READY_SIGNAL)
                    .map(|s| s.id),
            ) else {
                continue;
            };
            (
                HirExpression::Port(tick),
                binary(
                    HirExpression::Port(req),
                    HirBinaryOp::LogicalAnd,
                    HirExpression::Signal(ready),
                ),
            )
        } else {
            continue;
        };
        let mut touched = false;
        for inst in imp.instances.iter_mut() {
            let Some(&target) = stepped_version.get(&inst.entity) else {
                continue;
            };
            inst.entity = target;
            set_connection(inst, NCL_STEP_TICK_PORT, tick.clone());
            set_connection(inst, NCL_STEP_EN_PORT, en.clone());
            touched = true;
        }
        if touched {
            if let Some(e) = entity_ports.keys().find(|&&id| id == parent) {
                changed.push(*e);
            }
        }
    }
    changed
        .into_iter()
        .filter_map(|id| {
            hir.entities
                .iter()
                .find(|e| e.id == id)
                .map(|e| e.name.clone())
        })
        .collect()
}

fn port_id(entity: &HirEntity, name: &str, output: bool) -> Option<PortId> {
    entity
        .ports
        .iter()
        .find(|p| {
            p.name == name
                && if output {
                    matches!(p.direction, HirPortDirection::Output)
                } else {
                    matches!(p.direction, HirPortDirection::Input)
                }
        })
        .map(|p| p.id)
}

/// Drive `ncl_ack` from `ncl_req` in each async entity that leaves it undriven
fn add_behavioural_acks(hir: &mut Hir, ids: &mut Ids) {
    let acks: HashMap<EntityId, (PortId, PortId)> = hir
        .entities
        .iter()
        .filter(|e| e.is_async)
        .filter_map(|e| {
            let ack = port_id(e, NCL_ACK_PORT, true)?;
            let req = port_id(e, NCL_REQ_PORT, false)?;
            Some((e.id, (ack, req)))
        })
        .collect();
    for imp in &mut hir.implementations {
        let Some(&(ack, req)) = acks.get(&imp.entity) else {
            continue;
        };
        let driven = imp
            .assignments
            .iter()
            .any(|a| lvalue_root_is_port(&a.lhs, ack))
            || imp
                .event_blocks
                .iter()
                .any(|b| statements_drive_port(&b.statements, ack))
            || statements_drive_port(&imp.statements, ack);
        if !driven {
            imp.assignments.push(HirAssignment {
                id: ids.assignment(),
                comments: Vec::new(),
                lhs: HirLValue::Port(ack),
                assignment_type: HirAssignmentType::Combinational,
                rhs: HirExpression::Port(req),
            });
        }
    }
}

fn lvalue_root_is_port(lv: &HirLValue, port: PortId) -> bool {
    match lv {
        HirLValue::Port(p) => *p == port,
        HirLValue::Index(base, _)
        | HirLValue::Range(base, _, _)
        | HirLValue::FieldAccess { base, .. } => lvalue_root_is_port(base, port),
        _ => false,
    }
}

fn statements_drive_port(statements: &[HirStatement], port: PortId) -> bool {
    statements.iter().any(|s| match s {
        HirStatement::Assignment(a) => lvalue_root_is_port(&a.lhs, port),
        HirStatement::Block(b) => statements_drive_port(b, port),
        HirStatement::If(i) => {
            statements_drive_port(&i.then_statements, port)
                || i.else_statements
                    .as_ref()
                    .is_some_and(|e| statements_drive_port(e, port))
        }
        HirStatement::Match(m) => m
            .arms
            .iter()
            .any(|arm| statements_drive_port(&arm.statements, port)),
        HirStatement::For(f) => statements_drive_port(&f.body, port),
        _ => false,
    })
}

/// Give every instantiated async entity the reset input [`NCL_RST_PORT`]
/// (a top-level async entity has none: it has no parent to drive it)
fn add_reset_ports(hir: &mut Hir, ids: &mut Ids) {
    let instantiated: HashSet<EntityId> = hir
        .implementations
        .iter()
        .flat_map(|i| i.instances.iter().map(|inst| inst.entity))
        .collect();
    for entity in hir
        .entities
        .iter_mut()
        .filter(|e| e.is_async && instantiated.contains(&e.id))
    {
        if entity.ports.iter().any(|p| p.name == NCL_RST_PORT) {
            continue;
        }
        let Some(req) = entity
            .ports
            .iter()
            .find(|p| p.name == NCL_REQ_PORT && matches!(p.direction, HirPortDirection::Input))
        else {
            continue;
        };
        let mut port = new_port(
            ids.port(),
            NCL_RST_PORT.to_string(),
            HirPortDirection::Input,
            HirType::Bit(1),
        );
        port.clock_domain_name = req.clock_domain_name.clone();
        entity.ports.push(port);
    }
}

/// An async instance inside an async entity is part of its parent's block
/// (it coalesces): its `on()` registers step with the parent's, once per
/// parent request, and it leaves reset with the parent. Connect its
/// unconnected `ncl_req` and `ncl_rst` to the parent's, so the behavioural
/// model steps it on the same edge and synthesis clocks it by the parent's
/// `go` strobe (see `skalp_lir::ncl_expand`).
fn connect_async_children(hir: &mut Hir) {
    // For each async parent: its request and reset ports, if it has them
    let mut parents: HashMap<EntityId, (Option<PortId>, Option<PortId>)> = HashMap::new();
    let mut children: HashMap<EntityId, (bool, bool)> = HashMap::new();
    for e in hir.entities.iter().filter(|e| e.is_async) {
        let req = port_id(e, NCL_REQ_PORT, false);
        let rst = port_id(e, NCL_RST_PORT, false);
        parents.insert(e.id, (req, rst));
        children.insert(e.id, (req.is_some(), rst.is_some()));
    }
    for imp in &mut hir.implementations {
        let Some(&(req, rst)) = parents.get(&imp.entity) else {
            continue;
        };
        for inst in &mut imp.instances {
            let Some(&(has_req, has_rst)) = children.get(&inst.entity) else {
                continue;
            };
            for (port, has, parent) in [(NCL_REQ_PORT, has_req, req), (NCL_RST_PORT, has_rst, rst)]
            {
                let Some(parent) = parent else { continue };
                if has && !inst.connections.iter().any(|c| c.port == port) {
                    inst.connections.push(HirConnection {
                        port: port.to_string(),
                        expr: HirExpression::Port(parent),
                    });
                }
            }
        }
    }
}

/// The single rising-edge clock of a clocked implementation's event blocks:
/// `Ok(None)` when it has none, `Err` when it has several
fn single_clock(imp: &HirImplementation) -> Result<Option<HirEventSignal>, ()> {
    let mut clocks: Vec<HirEventSignal> = Vec::new();
    for block in &imp.event_blocks {
        for t in &block.triggers {
            if matches!(t.edge, HirEdgeType::Rising) && !clocks.iter().any(|c| same(c, &t.signal)) {
                clocks.push(t.signal.clone());
            }
        }
    }
    match clocks.len() {
        0 => Ok(None),
        1 => Ok(clocks.pop()),
        _ => Err(()),
    }
}

fn same(a: &HirEventSignal, b: &HirEventSignal) -> bool {
    match (a, b) {
        (HirEventSignal::Port(x), HirEventSignal::Port(y)) => x == y,
        (HirEventSignal::Signal(x), HirEventSignal::Signal(y)) => x == y,
        _ => false,
    }
}

fn event_signal_expr(s: &HirEventSignal) -> HirExpression {
    match s {
        HirEventSignal::Port(p) => HirExpression::Port(*p),
        HirEventSignal::Signal(s) => HirExpression::Signal(*s),
    }
}

fn assign(ids: &mut Ids, lhs: SignalId, rhs: HirExpression) -> HirStatement {
    HirStatement::Assignment(HirAssignment {
        id: ids.assignment(),
        comments: Vec::new(),
        lhs: HirLValue::Signal(lhs),
        assignment_type: HirAssignmentType::NonBlocking,
        rhs,
    })
}

fn binary(left: HirExpression, op: HirBinaryOp, right: HirExpression) -> HirExpression {
    crate::ncl_streams::bin(left, op, right)
}

fn not(e: HirExpression) -> HirExpression {
    HirExpression::Unary(HirUnaryExpr {
        op: HirUnaryOp::Not,
        operand: Box::new(e),
    })
}

/// The instance's acknowledge, as it drives it: `inst.ncl_ack`
fn instance_ack(var: VariableId) -> HirExpression {
    HirExpression::FieldAccess {
        base: Box::new(HirExpression::Variable(var)),
        field: NCL_ACK_PORT.to_string(),
    }
}

fn is_instance_ack(e: &HirExpression, var: VariableId) -> bool {
    matches!(e, HirExpression::FieldAccess { base, field }
        if field == NCL_ACK_PORT && matches!(base.as_ref(), HirExpression::Variable(v) if *v == var))
}

/// Call `f` on every expression an implementation reads
fn for_each_read_mut(imp: &mut HirImplementation, f: &mut dyn FnMut(&mut HirExpression)) {
    for a in &mut imp.assignments {
        map_expr_mut(&mut a.rhs, f);
    }
    for b in &mut imp.event_blocks {
        map_statements_mut(&mut b.statements, f);
    }
    map_statements_mut(&mut imp.statements, f);
    for inst in &mut imp.instances {
        for c in &mut inst.connections {
            map_expr_mut(&mut c.expr, f);
        }
    }
    for s in &mut imp.signals {
        if let Some(init) = &mut s.initial_value {
            map_expr_mut(init, f);
        }
    }
}

/// Bridge the async instances of one clocked implementation: registers and
/// synchronisers in one new event block on the parent's clock. Returns
/// whether it added that block.
fn bridge_implementation(
    imp: &mut HirImplementation,
    name: &str,
    async_entities: &HashMap<EntityId, String>,
    tick_entities: &HashSet<EntityId>,
    ids: &mut Ids,
    block: BlockId,
) -> Result<bool, Vec<String>> {
    let async_instances: Vec<usize> = imp
        .instances
        .iter()
        .enumerate()
        .filter(|(_, i)| async_entities.contains_key(&i.entity))
        .map(|(idx, _)| idx)
        .collect();
    if async_instances.is_empty() {
        return Ok(false);
    }

    let mut errors = Vec::new();
    let clock = match single_clock(imp) {
        Ok(Some(clock)) => clock,
        Ok(None) => {
            for &idx in &async_instances {
                let inst = &imp.instances[idx];
                errors.push(format!(
                    "in `{}`: async instance `{}` of `{}` needs a clocked parent to drive its `{}`/`{}` handshake, but `{}` has no clocked process",
                    name, inst.name, async_entities[&inst.entity], NCL_REQ_PORT, NCL_ACK_PORT, name
                ));
            }
            return Err(errors);
        }
        Err(()) => {
            for &idx in &async_instances {
                let inst = &imp.instances[idx];
                errors.push(format!(
                    "in `{}`: async instance `{}` of `{}` is in a module with several clocks; put it in a module with one clock so its `{}`/`{}` handshake has one clock domain",
                    name, inst.name, async_entities[&inst.entity], NCL_REQ_PORT, NCL_ACK_PORT
                ));
            }
            return Err(errors);
        }
    };

    // Clock domain of the parent's existing registers, so the bridge
    // registers land in the same domain
    let clock_domain = imp.signals.iter().find_map(|s| s.clock_domain);
    let mut signals: Vec<HirSignal> = Vec::new();
    let mut statements: Vec<HirStatement> = Vec::new();
    let mut ack_reads: Vec<(VariableId, SignalId)> = Vec::new();

    for idx in async_instances {
        let inst_name = imp.instances[idx].name.clone();
        let target = async_entities[&imp.instances[idx].entity].clone();
        let Some(req_expr) = imp.instances[idx]
            .connections
            .iter()
            .find(|c| c.port == NCL_REQ_PORT)
            .map(|c| c.expr.clone())
        else {
            errors.push(format!(
                "in `{}`: async instance `{}` of `{}` is under a clocked parent but its `{}` is not connected; raise `{}` once its inputs are set and wait for `{}.{}`",
                name, inst_name, target, NCL_REQ_PORT, NCL_REQ_PORT, inst_name, NCL_ACK_PORT
            ));
            continue;
        };
        let Some(var) = imp.instances[idx].variable_id else {
            errors.push(format!(
                "in `{}`: async instance `{}` of `{}` has no name to read its `{}` through",
                name, inst_name, target, NCL_ACK_PORT
            ));
            continue;
        };

        let mut new = |ids: &mut Ids, suffix: &str, init: u64, synchroniser: bool| {
            bridge_signal(
                ids,
                &mut signals,
                format!("{inst_name}{suffix}"),
                init,
                synchroniser,
                clock_domain,
            )
        };

        // A self-timed block (stream ports) steps on the parent's clock in
        // behavioural simulation
        if tick_entities.contains(&imp.instances[idx].entity)
            && !imp.instances[idx]
                .connections
                .iter()
                .any(|c| c.port == NCL_TICK_PORT)
        {
            imp.instances[idx].connections.push(HirConnection {
                port: NCL_TICK_PORT.to_string(),
                expr: event_signal_expr(&clock),
            });
        }

        // Reset (see `NCL_RST_PORT`): high from power-up until the instance
        // has been seen idle (its acknowledge low, through two flip-flops),
        // two clocks at least; it never rises again
        let rst_a = new(ids, RST_A_SUFFIX, 1, false);
        let rst_b = new(ids, RST_B_SUFFIX, 1, false);
        let idle_s1 = new(ids, RST_ACK_S1_SUFFIX, 0, true);
        let idle_s2 = new(ids, RST_ACK_S2_SUFFIX, 0, false);
        let rst = new(ids, RST_SUFFIX, 1, false);
        statements.push(assign(
            ids,
            rst_a,
            HirExpression::Literal(HirLiteral::Integer(0)),
        ));
        statements.push(assign(ids, rst_b, HirExpression::Signal(rst_a)));
        statements.push(assign(ids, idle_s1, instance_ack(var)));
        statements.push(assign(ids, idle_s2, HirExpression::Signal(idle_s1)));
        statements.push(assign(
            ids,
            rst,
            binary(
                HirExpression::Signal(rst_b),
                HirBinaryOp::LogicalOr,
                binary(
                    HirExpression::Signal(rst),
                    HirBinaryOp::LogicalAnd,
                    HirExpression::Signal(idle_s2),
                ),
            ),
        ));
        set_connection(
            &mut imp.instances[idx],
            NCL_RST_PORT,
            HirExpression::Signal(rst),
        );

        // Request: one more register stage in the parent's domain, held low
        // while the instance is in reset and for the clock after it leaves
        let req_q = new(ids, REQ_REG_SUFFIX, 0, false);
        statements.push(assign(
            ids,
            req_q,
            binary(
                req_expr,
                HirBinaryOp::LogicalAnd,
                not(HirExpression::Signal(rst)),
            ),
        ));
        set_connection(
            &mut imp.instances[idx],
            NCL_REQ_PORT,
            HirExpression::Signal(req_q),
        );

        // Acknowledge: two-flop synchroniser into the parent's domain, only
        // when the parent reads it
        let mut reads_ack = false;
        for_each_read_mut(imp, &mut |e| reads_ack |= is_instance_ack(e, var));
        if reads_ack {
            let s1 = new(ids, ACK_SYNC_SUFFIX, 0, true);
            let s2 = new(ids, ACK_SYNC2_SUFFIX, 0, false);
            statements.push(assign(ids, s1, instance_ack(var)));
            statements.push(assign(ids, s2, HirExpression::Signal(s1)));
            ack_reads.push((var, s2));
        }
    }

    // The parent's reads of each acknowledge go through its synchroniser
    // (the bridge block, added below, still reads the instance's own)
    for (var, synced) in &ack_reads {
        for_each_read_mut(imp, &mut |e| {
            if is_instance_ack(e, *var) {
                *e = HirExpression::Signal(*synced);
            }
        });
    }

    let added = !statements.is_empty();
    imp.signals.extend(signals);
    if added {
        imp.event_blocks.push(HirEventBlock {
            id: block,
            comments: vec!["Handshake bridge to async instances (ncl_bridge)".to_string()],
            triggers: vec![HirEventTrigger {
                signal: clock,
                edge: HirEdgeType::Rising,
            }],
            statements,
        });
    }
    if errors.is_empty() {
        Ok(added)
    } else {
        Err(errors)
    }
}

/// A one-bit bridge register, with its start value
fn bridge_signal(
    ids: &mut Ids,
    signals: &mut Vec<HirSignal>,
    name: String,
    init: u64,
    synchroniser: bool,
    clock_domain: Option<ClockDomainId>,
) -> SignalId {
    let id = ids.signal();
    let mut signal = new_signal(id, name, HirType::Bit(1), Some(init));
    signal.clock_domain = clock_domain;
    if synchroniser {
        // Its input, an async instance's acknowledge, changes with no
        // relation to the parent's clock: static timing does not time paths
        // into it, and simulators treat a change inside its window as a
        // sample to resolve, not a violation
        signal.cdc_config = Some(CdcConfig {
            sync_stages: 2,
            from_domain: None,
            to_domain: None,
            cdc_type: CdcType::TwoFF,
        });
    }
    signals.push(signal);
    id
}

fn set_connection(inst: &mut HirInstance, port: &str, expr: HirExpression) {
    match inst.connections.iter_mut().find(|c| c.port == port) {
        Some(c) => c.expr = expr,
        None => inst.connections.push(HirConnection {
            port: port.to_string(),
            expr,
        }),
    }
}
