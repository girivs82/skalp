//! Operators on types with operator traits, lowered on HIR.
//!
//! `a * b` on `fp32` means `Mul::mul(a, b)` from `impl Mul for fp32`, whose
//! body instantiates the hardware:
//!
//! ```text
//! impl Mul for fp32 {
//!     fn mul(a: Self, b: Self) -> Self {
//!         signal result: fp32;
//!         signal flags: bit[5];
//!         let multiplier = FpMul<IEEE754_32> { a: a, b: b, result: result, flags: flags };
//!         result
//!     }
//! }
//! ```
//!
//! This pass expands such a call where it is written, in the entity's
//! implementation: each `signal` of the body becomes a signal of the
//! implementation, each entity literal an instance, and the operator is
//! replaced by the body's result. Every flow then sees the same instances:
//! MIR lowering, simulation, synthesis, and the emitters that work from HIR.
//!
//! It expands what it can express as instances: operators in the
//! implementation's continuous assignments, signal initialisers and instance
//! connections, on operands it can type, whose impl body is only signals,
//! entity literals and a result. Everything else stays an operator, and MIR
//! lowering inlines it as before (`skalp_mir`'s `trait_operators`).
//! Operators on `bit` types stay operators: SystemVerilog has them.

use crate::hir::*;
use crate::ncl_streams::Ids;
use std::collections::HashMap;

/// Expand the operators of every non-generic implementation of `hir`.
/// `others` are the loaded module HIRs, searched for trait impls and
/// definitions after `hir`. Returns how many operators it expanded.
pub fn lower_trait_operators(hir: &mut Hir, others: &[&Hir]) -> usize {
    let traits = TraitIndex::new(hir, others);
    if traits.impls.is_empty() {
        return 0;
    }
    let entity_ports: HashMap<String, (EntityId, Vec<HirPort>)> = hir
        .entities
        .iter()
        .filter(|e| e.generics.is_empty())
        .map(|e| (e.name.clone(), (e.id, e.ports.clone())))
        .collect();
    let generic: std::collections::HashSet<EntityId> = hir
        .entities
        .iter()
        .filter(|e| !e.generics.is_empty())
        .map(|e| e.id)
        .collect();
    let ports_of: HashMap<EntityId, Vec<HirPort>> = hir
        .entities
        .iter()
        .map(|e| (e.id, e.ports.clone()))
        .collect();
    let mut ids = Ids::new(&[&*hir]);
    let mut next_instance = hir
        .implementations
        .iter()
        .flat_map(|i| i.instances.iter().map(|inst| inst.id.0 + 1))
        .max()
        .unwrap_or(0);

    let mut expanded = 0;
    for imp in hir
        .implementations
        .iter_mut()
        .filter(|i| i.entity != EntityId::GLOBAL_IMPL && !generic.contains(&i.entity))
    {
        let ports = ports_of.get(&imp.entity).cloned().unwrap_or_default();
        let mut site = Site {
            traits: &traits,
            entities: &entity_ports,
            ports: &ports,
            types: imp
                .signals
                .iter()
                .map(|s| (s.id, s.signal_type.clone()))
                .collect(),
            ids: &mut ids,
            next_instance: &mut next_instance,
            signals: Vec::new(),
            instances: Vec::new(),
            count: 0,
        };
        for a in &mut imp.assignments {
            site.expand(&mut a.rhs);
        }
        for s in &mut imp.signals {
            if let Some(init) = &mut s.initial_value {
                site.expand(init);
            }
        }
        for inst in &mut imp.instances {
            for c in &mut inst.connections {
                site.expand(&mut c.expr);
            }
        }
        let Site {
            signals,
            instances,
            count,
            ..
        } = site;
        imp.signals.extend(signals);
        imp.instances.extend(instances);
        expanded += count;
    }
    expanded
}

/// The trait impls and definitions a design can use, by name
struct TraitIndex {
    /// (trait, type name) -> the method bodies of that impl
    impls: HashMap<(String, String), Vec<HirTraitMethodImpl>>,
    /// (trait, method) -> its parameter names
    params: HashMap<(String, String), Vec<String>>,
}

impl TraitIndex {
    fn new(hir: &Hir, others: &[&Hir]) -> Self {
        let mut impls = HashMap::new();
        let mut params = HashMap::new();
        for h in std::iter::once(hir).chain(others.iter().copied()) {
            for t in &h.trait_implementations {
                if !t.generics.is_empty() {
                    continue;
                }
                let TraitImplTarget::Type(target) = &t.target else {
                    continue;
                };
                let Some(name) = custom_type_name(target) else {
                    continue;
                };
                impls
                    .entry((t.trait_name.clone(), name))
                    .or_insert_with(|| t.method_implementations.clone());
            }
            for d in &h.trait_definitions {
                for m in &d.methods {
                    params
                        .entry((d.name.clone(), m.name.clone()))
                        .or_insert_with(|| m.parameters.iter().map(|p| p.name.clone()).collect());
                }
            }
        }
        TraitIndex { impls, params }
    }
}

/// The name operator traits are implemented for: a named type, or a float
fn custom_type_name(ty: &HirType) -> Option<String> {
    match ty {
        HirType::Custom(name) => Some(name.clone()),
        HirType::Float16 => Some("fp16".to_string()),
        HirType::Float32 => Some("fp32".to_string()),
        HirType::Float64 => Some("fp64".to_string()),
        _ => None,
    }
}

/// The trait and method of an operator that has one
fn operator_trait(op: &HirBinaryOp) -> Option<(&'static str, &'static str)> {
    Some(match op {
        HirBinaryOp::Add => ("Add", "add"),
        HirBinaryOp::Sub => ("Sub", "sub"),
        HirBinaryOp::Mul => ("Mul", "mul"),
        HirBinaryOp::Div => ("Div", "div"),
        HirBinaryOp::Mod => ("Rem", "rem"),
        _ => return None,
    })
}

/// One implementation being expanded
struct Site<'a> {
    traits: &'a TraitIndex,
    entities: &'a HashMap<String, (EntityId, Vec<HirPort>)>,
    ports: &'a [HirPort],
    types: HashMap<SignalId, HirType>,
    ids: &'a mut Ids,
    next_instance: &'a mut u32,
    signals: Vec<HirSignal>,
    instances: Vec<HirInstance>,
    count: usize,
}

impl Site<'_> {
    /// Expand the operators in `expr`, innermost first
    fn expand(&mut self, expr: &mut HirExpression) {
        match expr {
            HirExpression::Binary(b) => {
                self.expand(&mut b.left);
                self.expand(&mut b.right);
            }
            HirExpression::Unary(u) => self.expand(&mut u.operand),
            HirExpression::Cast(c) => self.expand(&mut c.expr),
            HirExpression::Index(a, i) => {
                self.expand(a);
                self.expand(i);
            }
            HirExpression::Range(a, h, l) => {
                self.expand(a);
                self.expand(h);
                self.expand(l);
            }
            HirExpression::FieldAccess { base, .. } => self.expand(base),
            HirExpression::Concat(v) => v.iter_mut().for_each(|e| self.expand(e)),
            HirExpression::Ternary {
                condition,
                true_expr,
                false_expr,
            } => {
                self.expand(condition);
                self.expand(true_expr);
                self.expand(false_expr);
            }
            HirExpression::If(i) => {
                self.expand(&mut i.condition);
                self.expand(&mut i.then_expr);
                self.expand(&mut i.else_expr);
            }
            _ => {}
        }
        if let HirExpression::Binary(b) = expr {
            if b.impl_style == ImplStyle::Primitive {
                return;
            }
            if let Some(result) = self.expand_operator(b) {
                *expr = result;
            }
        }
    }

    /// The type of an operand, where it is plain to see
    fn type_of(&self, e: &HirExpression) -> Option<HirType> {
        match e {
            HirExpression::Signal(id) => self.types.get(id).cloned(),
            HirExpression::Port(id) => self
                .ports
                .iter()
                .find(|p| p.id == *id)
                .map(|p| p.port_type.clone()),
            HirExpression::Cast(c) => Some(c.target_type.clone()),
            _ => None,
        }
    }

    /// `left op right` as an instance of its trait impl's hardware
    fn expand_operator(&mut self, b: &HirBinaryExpr) -> Option<HirExpression> {
        let (trait_name, method) = operator_trait(&b.op)?;
        let self_type = self.type_of(&b.left)?;
        let type_name = custom_type_name(&self_type)?;
        let body = &self
            .traits
            .impls
            .get(&(trait_name.to_string(), type_name.clone()))?
            .iter()
            .find(|m| m.name == method)?
            .body;
        let params = self
            .traits
            .params
            .get(&(trait_name.to_string(), method.to_string()))?;
        if params.len() != 2 || !reads_only_wires(&b.left) || !reads_only_wires(&b.right) {
            return None;
        }
        let operands: HashMap<&str, &HirExpression> = [
            (params[0].as_str(), b.left.as_ref()),
            (params[1].as_str(), b.right.as_ref()),
        ]
        .into_iter()
        .collect();

        // The body: signals, entity literals, then the result
        let (last, rest) = body.split_last()?;
        let result = match last {
            HirStatement::Expression(e) | HirStatement::Return(Some(e)) => e,
            _ => return None,
        };
        let prefix = format!("__{method}{}", self.count);
        let mut locals: HashMap<VariableId, SignalId> = HashMap::new();
        let mut signals = Vec::new();
        let mut literals = Vec::new();
        // `signal = inst.port` after an entity literal: the instance's
        // output read into one of the body's signals
        let mut reads: Vec<(VariableId, VariableId, String)> = Vec::new();
        for s in rest {
            let l = match s {
                HirStatement::Let(l) => l,
                HirStatement::Assignment(a) => match (&a.lhs, &a.rhs) {
                    (HirLValue::Variable(local), HirExpression::FieldAccess { base, field }) => {
                        match base.as_ref() {
                            HirExpression::Variable(inst) => {
                                reads.push((*local, *inst, field.clone()));
                                continue;
                            }
                            _ => return None,
                        }
                    }
                    _ => return None,
                },
                _ => return None,
            };
            match &l.value {
                HirExpression::StructLiteral(lit) if self.entities.contains_key(&lit.type_name) => {
                    literals.push((l.id, l.name.clone(), lit))
                }
                _ if l.is_placeholder => {
                    let id = self.ids.signal();
                    let ty = match &l.var_type {
                        HirType::Custom(n) if n == "Self" => self_type.clone(),
                        other => other.clone(),
                    };
                    locals.insert(l.id, id);
                    signals.push(crate::ncl_streams::new_signal(
                        id,
                        format!("{prefix}_{}", l.name),
                        ty,
                        None,
                    ));
                }
                _ => return None,
            }
        }

        let mut instances = Vec::new();
        for (var, name, lit) in literals {
            let (entity, ports) = &self.entities[&lit.type_name];
            let mut connections: Vec<HirConnection> = Vec::new();
            for field in &lit.fields {
                let port = ports.iter().find(|p| p.name == field.name)?;
                let expr = match port.direction {
                    HirPortDirection::Input => substitute(&field.value, &operands, &locals)?,
                    // An output drives one of the body's signals
                    HirPortDirection::Output => match strip_casts(&field.value) {
                        HirExpression::Variable(v) => HirExpression::Signal(*locals.get(v)?),
                        _ => return None,
                    },
                    _ => return None,
                };
                connections.push(HirConnection {
                    port: field.name.clone(),
                    expr,
                });
            }
            for (local, _, port_name) in reads.iter().filter(|(_, inst, _)| *inst == var) {
                let port = ports.iter().find(|p| &p.name == port_name)?;
                if !matches!(port.direction, HirPortDirection::Output) {
                    return None;
                }
                let target = HirExpression::Signal(*locals.get(local)?);
                match connections.iter().find(|c| &c.port == port_name) {
                    // The literal connected it already: to the same signal
                    Some(c) if matches!((&c.expr, &target), (HirExpression::Signal(x), HirExpression::Signal(y)) if x == y) =>
                        {}
                    Some(_) => return None,
                    None => connections.push(HirConnection {
                        port: port_name.clone(),
                        expr: target,
                    }),
                }
            }
            instances.push(HirInstance {
                is_inst: true,
                id: InstanceId(*self.next_instance),
                name: format!("{prefix}_{name}"),
                comments: vec![format!("{trait_name}::{method} for {type_name}")],
                entity: *entity,
                generic_args: Vec::new(),
                named_generic_args: Default::default(),
                connections,
                safety_config: None,
                latency: None,
                variable_id: None,
            });
            *self.next_instance += 1;
        }
        let result = substitute(result, &operands, &locals)?;

        for s in &signals {
            self.types.insert(s.id, s.signal_type.clone());
        }
        self.signals.extend(signals);
        self.instances.extend(instances);
        self.count += 1;
        Some(result)
    }
}

/// Whether `e` reads only values that exist outside any process: ports,
/// signals, constants and literals (not a process's local variables)
fn reads_only_wires(e: &HirExpression) -> bool {
    match e {
        HirExpression::Variable(_) | HirExpression::Call(_) | HirExpression::Block { .. } => false,
        HirExpression::Binary(b) => reads_only_wires(&b.left) && reads_only_wires(&b.right),
        HirExpression::Unary(u) => reads_only_wires(&u.operand),
        HirExpression::Cast(c) => reads_only_wires(&c.expr),
        HirExpression::Index(a, i) => reads_only_wires(a) && reads_only_wires(i),
        HirExpression::Range(a, h, l) => {
            reads_only_wires(a) && reads_only_wires(h) && reads_only_wires(l)
        }
        HirExpression::FieldAccess { base, .. } => reads_only_wires(base),
        HirExpression::Concat(v) => v.iter().all(reads_only_wires),
        HirExpression::Ternary {
            condition,
            true_expr,
            false_expr,
        } => {
            reads_only_wires(condition)
                && reads_only_wires(true_expr)
                && reads_only_wires(false_expr)
        }
        HirExpression::Literal(_)
        | HirExpression::Signal(_)
        | HirExpression::Port(_)
        | HirExpression::Constant(_) => true,
        _ => false,
    }
}

fn strip_casts(e: &HirExpression) -> &HirExpression {
    match e {
        HirExpression::Cast(c) => strip_casts(&c.expr),
        other => other,
    }
}

/// A body expression in the implementation: parameters become the operands,
/// the body's signals the signals made for them. `None` for anything else
/// the body refers to.
fn substitute(
    e: &HirExpression,
    operands: &HashMap<&str, &HirExpression>,
    locals: &HashMap<VariableId, SignalId>,
) -> Option<HirExpression> {
    let sub = |e: &HirExpression| substitute(e, operands, locals);
    Some(match e {
        HirExpression::GenericParam(name) => (*operands.get(name.as_str())?).clone(),
        HirExpression::Variable(v) => HirExpression::Signal(*locals.get(v)?),
        HirExpression::Literal(_) | HirExpression::Constant(_) => e.clone(),
        // `a as fp<IEEE754_32>` of an `fp32` operand: the same bits, under
        // the name the body's generic entity uses
        HirExpression::Cast(c) if matches!(c.target_type, HirType::FpParametric { .. }) => {
            sub(&c.expr)?
        }
        HirExpression::Cast(c) => HirExpression::Cast(HirCastExpr {
            expr: Box::new(sub(&c.expr)?),
            target_type: c.target_type.clone(),
        }),
        HirExpression::Binary(b) => HirExpression::Binary(HirBinaryExpr {
            left: Box::new(sub(&b.left)?),
            right: Box::new(sub(&b.right)?),
            ..b.clone()
        }),
        HirExpression::Unary(u) => HirExpression::Unary(HirUnaryExpr {
            operand: Box::new(sub(&u.operand)?),
            ..u.clone()
        }),
        HirExpression::Index(a, i) => HirExpression::Index(Box::new(sub(a)?), Box::new(sub(i)?)),
        HirExpression::Range(a, h, l) => {
            HirExpression::Range(Box::new(sub(a)?), Box::new(sub(h)?), Box::new(sub(l)?))
        }
        HirExpression::Concat(v) => {
            HirExpression::Concat(v.iter().map(sub).collect::<Option<Vec<_>>>()?)
        }
        HirExpression::Ternary {
            condition,
            true_expr,
            false_expr,
        } => HirExpression::Ternary {
            condition: Box::new(sub(condition)?),
            true_expr: Box::new(sub(true_expr)?),
            false_expr: Box::new(sub(false_expr)?),
        },
        _ => return None,
    })
}
