//! Pipeline stages for `#[pipeline(stages = N)]`, added to HIR.
//!
//! `stages = N` asks for an entity latency of N cycles: the least number of
//! registers on any path from one of its data inputs (not a clock or a
//! reset) to one of its outputs. The latency is measured on the lowered
//! design (`skalp_mir::pipelining`), where generics, trait operators and
//! instances are resolved; the stages it is missing are added here, on HIR,
//! so every flow sees them: MIR lowering, simulation, synthesis and the
//! emitters that work from HIR.
//!
//! The entity keeps its id, name and ports and becomes a wrapper around its
//! original body, which moves to a new entity `<name>__core`. The wrapper
//! delays every input except the clock by the missing number of cycles with
//! plain registers and passes the outputs straight through, so it behaves
//! exactly like the original entity run that many cycles later. The reset
//! input is delayed with the others, which keeps that equivalence: the
//! registers start in reset, and a reset reaches the body when the data
//! around it does.
//!
//! Where the added registers end up is a job for retiming after technology
//! mapping, which moves them into the body to balance the real delays.

use crate::hir::*;
use crate::ncl_streams::{new_signal, Ids};

/// Suffix of the entity that holds the original body
pub const CORE_SUFFIX: &str = "__core";

/// Whether `entity` asks for stages the latency check has to look at:
/// `#[retime]` adds none, and a bare `#[pipeline]` whose latency the lock
/// file does not record yet keeps its own
pub fn wants_stages(entity: &HirEntity) -> bool {
    entity
        .pipeline_config
        .as_ref()
        .is_some_and(|c| !c.retime_only && !(c.auto && c.stages == 0))
        && entity.generics.is_empty()
}

/// Turn entity `name` into a wrapper that delays its inputs by `extra`
/// cycles around its original body, renamed `<name>__core`
pub fn add_pipeline_stages(hir: &mut Hir, name: &str, extra: u32) -> Result<(), String> {
    let entity_index = hir
        .entities
        .iter()
        .position(|e| e.name == name && e.generics.is_empty())
        .ok_or_else(|| {
            format!("`{name}` has #[pipeline(stages = ...)] but is not in the design")
        })?;
    let original = hir.entities[entity_index].clone();
    let impl_index = hir
        .implementations
        .iter()
        .position(|i| i.entity == original.id)
        .ok_or_else(|| {
            format!("`{name}` has #[pipeline(stages = ...)] but no implementation to add stages to")
        })?;

    let clocks: Vec<&HirPort> = original
        .ports
        .iter()
        .filter(|p| matches!(p.direction, HirPortDirection::Input))
        .filter(|p| matches!(p.port_type, HirType::Clock(_)))
        .collect();
    let clock = match clocks.as_slice() {
        [one] => (*one).clone(),
        [] => {
            return Err(format!(
                "`{name}` has #[pipeline(stages = ...)] but no clock input, so there is no clock to add stages with"
            ))
        }
        _ => {
            return Err(format!(
                "`{name}` has #[pipeline(stages = ...)] and {} clock inputs; adding stages to a multi-clock entity is not supported",
                clocks.len()
            ))
        }
    };
    if let Some(port) = original.ports.iter().find(|p| {
        matches!(
            p.direction,
            HirPortDirection::Bidirectional | HirPortDirection::Protocol
        )
    }) {
        return Err(format!(
            "`{name}` has #[pipeline(stages = ...)] and an inout port `{}`, which cannot be delayed",
            port.name
        ));
    }
    let edge = clock_edge(&hir.implementations[impl_index], clock.id);
    let clock_domain = hir.implementations[impl_index]
        .signals
        .iter()
        .find_map(|s| s.clock_domain);

    let mut ids = Ids::new(&[&*hir]);
    let core_id = EntityId(hir.entities.iter().map(|e| e.id.0 + 1).max().unwrap_or(0));
    let instance_id = InstanceId(
        hir.implementations
            .iter()
            .flat_map(|i| i.instances.iter().map(|inst| inst.id.0 + 1))
            .max()
            .unwrap_or(0),
    );
    let block_id = BlockId(
        hir.implementations
            .iter()
            .flat_map(|i| i.event_blocks.iter().map(|b| b.id.0 + 1))
            .max()
            .unwrap_or(0),
    );
    let mut core_name = format!("{name}{CORE_SUFFIX}");
    while hir.entities.iter().any(|e| e.name == core_name) {
        core_name.push('_');
    }

    // The original body moves to the core entity, with its ports; the
    // wrapper keeps the entity id, so every instance of it, and the choice
    // of top entity, now reach the wrapper
    let mut core = original.clone();
    core.id = core_id;
    core.name = core_name;
    core.pipeline_config = None;
    hir.implementations[impl_index].entity = core_id;

    let mut wrapper = original.clone();
    wrapper.assignments = Vec::new();
    wrapper.signals = Vec::new();
    let mut port_map = Vec::new();
    for port in &mut wrapper.ports {
        let id = ids.port();
        port_map.push((port.id, id));
        port.id = id;
    }
    let wrapper_port = |old: PortId| {
        port_map
            .iter()
            .find(|(o, _)| *o == old)
            .map(|(_, n)| *n)
            .expect("every port mapped")
    };

    let mut signals = Vec::new();
    let mut statements = Vec::new();
    let mut assignments = Vec::new();
    let mut connections = Vec::new();
    for port in &original.ports {
        let outer = wrapper_port(port.id);
        match port.direction {
            HirPortDirection::Input if port.id == clock.id => connections.push(HirConnection {
                port: port.name.clone(),
                expr: HirExpression::Port(outer),
            }),
            HirPortDirection::Input => {
                // Delayed copies start at rest: a reset starts asserted, so
                // the body sees reset until the first real input reaches it
                let init = match &port.port_type {
                    HirType::Reset {
                        polarity: HirResetPolarity::ActiveHigh,
                        ..
                    } => 1,
                    _ => 0,
                };
                let mut previous = HirExpression::Port(outer);
                for stage in 1..=extra {
                    let id = ids.signal();
                    let mut signal = new_signal(
                        id,
                        format!("{}__stage{stage}", port.name),
                        port.port_type.clone(),
                        Some(init),
                    );
                    signal.clock_domain = clock_domain;
                    signals.push(signal);
                    statements.push(HirStatement::Assignment(HirAssignment {
                        id: ids.assignment(),
                        comments: Vec::new(),
                        lhs: HirLValue::Signal(id),
                        assignment_type: HirAssignmentType::NonBlocking,
                        rhs: previous,
                    }));
                    previous = HirExpression::Signal(id);
                }
                connections.push(HirConnection {
                    port: port.name.clone(),
                    expr: previous,
                });
            }
            HirPortDirection::Output => {
                let id = ids.signal();
                signals.push(new_signal(
                    id,
                    format!("{}{CORE_SUFFIX}", port.name),
                    port.port_type.clone(),
                    None,
                ));
                connections.push(HirConnection {
                    port: port.name.clone(),
                    expr: HirExpression::Signal(id),
                });
                assignments.push(HirAssignment {
                    id: ids.assignment(),
                    comments: Vec::new(),
                    lhs: HirLValue::Port(outer),
                    assignment_type: HirAssignmentType::Combinational,
                    rhs: HirExpression::Signal(id),
                });
            }
            HirPortDirection::Bidirectional | HirPortDirection::Protocol => {
                unreachable!("rejected above")
            }
        }
    }

    let wrapper_impl = HirImplementation {
        name: None,
        entity: original.id,
        signals,
        variables: Vec::new(),
        constants: Vec::new(),
        functions: Vec::new(),
        event_blocks: vec![HirEventBlock {
            id: block_id,
            comments: vec![format!(
                "#[pipeline]: {extra} input stage(s) added to `{name}`"
            )],
            triggers: vec![HirEventTrigger {
                signal: HirEventSignal::Port(wrapper_port(clock.id)),
                edge,
            }],
            statements,
        }],
        assignments,
        instances: vec![HirInstance {
            is_inst: true,
            id: instance_id,
            name: "core".to_string(),
            comments: Vec::new(),
            entity: core_id,
            generic_args: Vec::new(),
            named_generic_args: Default::default(),
            connections,
            safety_config: None,
            latency: None,
            variable_id: None,
        }],
        covergroups: Vec::new(),
        formal_blocks: Vec::new(),
        statements: Vec::new(),
    };

    hir.entities[entity_index] = wrapper;
    hir.entities.push(core);
    hir.implementations.push(wrapper_impl);
    Ok(())
}

/// The edge the body's own registers use on `clock`, rising if none says
fn clock_edge(imp: &HirImplementation, clock: PortId) -> HirEdgeType {
    imp.event_blocks
        .iter()
        .flat_map(|b| b.triggers.iter())
        .find(|t| matches!(t.signal, HirEventSignal::Port(p) if p == clock))
        .map(|t| t.edge.clone())
        .unwrap_or(HirEdgeType::Rising)
}
