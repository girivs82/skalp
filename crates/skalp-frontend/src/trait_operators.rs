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

use crate::const_eval::{specialized_name_suffix, ConstEvaluator, ConstValue};
use crate::hir::*;
use crate::ncl_streams::Ids;
use std::collections::HashMap;

/// A specialization of a generic entity an expansion instantiates, which
/// the design does not have yet (`FpMul<IEEE754_32>` from an impl in a
/// module the design never imported): the caller specializes `generic`
/// as `name` and points `instances` at it
#[derive(Debug, Clone)]
pub struct NeededSpecialization {
    pub name: String,
    pub generic: String,
    pub const_args: Vec<(String, ConstValue)>,
    /// (the implementation's entity, instance name)
    pub instances: Vec<(EntityId, String)>,
}

/// What [`lower_trait_operators`] did
#[derive(Debug, Default)]
pub struct TraitLowering {
    /// How many operators it expanded
    pub expanded: usize,
    /// Specializations its instances need
    pub specializations: Vec<NeededSpecialization>,
}

/// Expand the operators of every non-generic implementation of `hir`.
/// `others` are the loaded module HIRs, searched for trait impls and
/// definitions after `hir`.
pub fn lower_trait_operators(hir: &mut Hir, others: &[&Hir]) -> TraitLowering {
    let traits = TraitIndex::new(hir, others);
    if traits.impls.is_empty() {
        return TraitLowering::default();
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

    let mut lowering = TraitLowering::default();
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
            taken: imp.signals.iter().map(|s| s.name.clone()).collect(),
            owner: imp.entity,
            specializations: &mut lowering.specializations,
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
        lowering.expanded += count;
    }
    lowering
}

/// The trait impls and definitions a design can use, by name
struct TraitIndex {
    /// (trait, type name) -> the method bodies of that impl, and the index
    /// (in `constants`) of the HIR that defines it
    impls: HashMap<(String, String), (Vec<HirTraitMethodImpl>, usize)>,
    /// The top-level constants of each HIR (the design's first)
    constants: Vec<Vec<HirConstant>>,
    /// Generic entities by name: their generics and ports
    generics: HashMap<String, (Vec<HirGeneric>, Vec<HirPort>)>,
    /// Functions the design defines: a call to one is not a trait method
    functions: std::collections::HashSet<String>,
    /// (trait, method) -> its parameter names
    params: HashMap<(String, String), Vec<String>>,
}

impl TraitIndex {
    fn new(hir: &Hir, others: &[&Hir]) -> Self {
        let mut impls = HashMap::new();
        let mut params = HashMap::new();
        let mut functions = std::collections::HashSet::new();
        let mut constants = Vec::new();
        let mut generics = HashMap::new();
        for (origin, h) in std::iter::once(hir)
            .chain(others.iter().copied())
            .enumerate()
        {
            constants.push(
                h.implementations
                    .iter()
                    .filter(|i| i.entity == EntityId::GLOBAL_IMPL)
                    .flat_map(|i| i.constants.iter().cloned())
                    .collect(),
            );
            for e in h.entities.iter().filter(|e| !e.generics.is_empty()) {
                generics
                    .entry(e.name.clone())
                    .or_insert_with(|| (e.generics.clone(), e.ports.clone()));
            }
            functions.extend(h.functions.iter().map(|f| f.name.clone()));
            for imp in &h.implementations {
                functions.extend(imp.functions.iter().map(|f| f.name.clone()));
            }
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
                    .or_insert_with(|| (t.method_implementations.clone(), origin));
            }
            for d in &h.trait_definitions {
                for m in &d.methods {
                    params
                        .entry((d.name.clone(), m.name.clone()))
                        .or_insert_with(|| m.parameters.iter().map(|p| p.name.clone()).collect());
                }
            }
        }
        TraitIndex {
            impls,
            constants,
            generics,
            params,
            functions,
        }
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

/// The trait and method of an operator that has one (as MIR lowering
/// resolves them)
fn operator_trait(op: &HirBinaryOp) -> Option<(&'static str, &'static str)> {
    Some(match op {
        HirBinaryOp::Add | HirBinaryOp::WidenAdd => ("Add", "add"),
        HirBinaryOp::Sub => ("Sub", "sub"),
        HirBinaryOp::Mul => ("Mul", "mul"),
        HirBinaryOp::Div => ("Div", "div"),
        HirBinaryOp::Mod => ("Rem", "rem"),
        HirBinaryOp::Less => ("PartialOrd", "lt"),
        HirBinaryOp::LessEqual => ("PartialOrd", "le"),
        HirBinaryOp::Greater => ("PartialOrd", "gt"),
        HirBinaryOp::GreaterEqual => ("PartialOrd", "ge"),
        HirBinaryOp::Equal => ("PartialEq", "eq"),
        HirBinaryOp::NotEqual => ("PartialEq", "ne"),
        HirBinaryOp::And => ("BitAnd", "bitand"),
        HirBinaryOp::Or => ("BitOr", "bitor"),
        HirBinaryOp::Xor => ("BitXor", "bitxor"),
        HirBinaryOp::LeftShift => ("Shl", "shl"),
        HirBinaryOp::RightShift => ("Shr", "shr"),
        HirBinaryOp::LogicalAnd | HirBinaryOp::LogicalOr => return None,
    })
}

/// The trait of a method called by name (`sqrt(x)`, `x.add(y)`)
fn call_trait(function: &str) -> Option<&'static str> {
    Some(match function {
        "sqrt" => "Sqrt",
        "abs" => "Abs",
        "neg" => "Neg",
        "add" => "Add",
        "sub" => "Sub",
        "mul" => "Mul",
        "div" => "Div",
        _ => return None,
    })
}

/// What an entity literal instantiates
enum Target {
    Entity(EntityId, Vec<HirPort>),
    /// A specialization to make; the generic's ports (same names and
    /// directions)
    Specialize(NeededSpecialization, Vec<HirPort>),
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
    /// Names of the implementation's signals before this pass: an earlier
    /// round's expansions keep their names
    taken: Vec<String>,
    /// The entity whose implementation this is
    owner: EntityId,
    specializations: &'a mut Vec<NeededSpecialization>,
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
            HirExpression::Call(c) => c.args.iter_mut().for_each(|a| self.expand(a)),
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
            HirExpression::Match(m) => {
                self.expand(&mut m.expr);
                for arm in &mut m.arms {
                    if let Some(g) = &mut arm.guard {
                        self.expand(g);
                    }
                    self.expand(&mut arm.expr);
                }
            }
            _ => {}
        }
        let expanded = match expr {
            HirExpression::Binary(b) if b.impl_style != ImplStyle::Primitive => {
                operator_trait(&b.op).and_then(|(trait_name, method)| {
                    self.expand_method(trait_name, method, &[&b.left, &b.right])
                })
            }
            HirExpression::Call(c) if !self.traits.functions.contains(&c.function) => {
                call_trait(&c.function).and_then(|trait_name| {
                    let args: Vec<&HirExpression> = c.args.iter().collect();
                    self.expand_method(trait_name, &c.function, &args)
                })
            }
            _ => None,
        };
        if let Some(result) = expanded {
            *expr = result;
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
            // As MIR lowering types it: `4.0fp32 * a` is fp32's `Mul`
            HirExpression::Literal(HirLiteral::Float(_)) => Some(HirType::Float32),
            // An element of a vector or array (`a[i].sub(b[i])` in `VecSub`)
            HirExpression::Index(base, _) => match self.type_of(base)? {
                HirType::Array(element, _)
                | HirType::ArrayExpr(element, _)
                | HirType::Vec2(element)
                | HirType::Vec3(element)
                | HirType::Vec4(element) => Some(*element),
                _ => None,
            },
            _ => None,
        }
    }

    /// `method(args)` of `trait_name`, the trait of the first argument's
    /// type, as instances of its impl's hardware
    fn expand_method(
        &mut self,
        trait_name: &str,
        method: &str,
        args: &[&HirExpression],
    ) -> Option<HirExpression> {
        let self_type = self.type_of(args.first()?)?;
        let type_name = custom_type_name(&self_type)?;
        let (methods, origin) = self
            .traits
            .impls
            .get(&(trait_name.to_string(), type_name.clone()))?;
        let body = &methods.iter().find(|m| m.name == method)?.body;
        let origin = *origin;
        let params = self
            .traits
            .params
            .get(&(trait_name.to_string(), method.to_string()))?;
        if params.len() != args.len() || !args.iter().all(|a| reads_only_wires(a)) {
            return None;
        }
        let operands: HashMap<&str, &HirExpression> = params
            .iter()
            .map(String::as_str)
            .zip(args.iter().copied())
            .collect();

        // The body: signals, entity literals, then the result
        let (last, rest) = body.split_last()?;
        let result = match last {
            HirStatement::Expression(e) | HirStatement::Return(Some(e)) => e,
            _ => return None,
        };
        while prefix_taken(&self.taken, &format!("__{method}{}", self.count)) {
            self.count += 1;
        }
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
                HirExpression::StructLiteral(lit)
                    if self.entities.contains_key(&lit.type_name)
                        || self.traits.generics.contains_key(&lit.type_name) =>
                {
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
        // (instance, specialization it needs)
        let mut needs: Vec<(String, NeededSpecialization)> = Vec::new();
        for (var, name, lit) in literals {
            let instance_name = format!("{prefix}_{name}");
            let (entity, ports) = match self.target(lit, origin)? {
                Target::Entity(id, ports) => (id, ports),
                Target::Specialize(need, ports) => {
                    needs.push((instance_name.clone(), need));
                    // Pointed at the specialization once it exists
                    (EntityId::GLOBAL_IMPL, ports)
                }
            };
            let ports = &ports;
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
                name: instance_name,
                comments: vec![format!("{trait_name}::{method} for {type_name}")],
                entity,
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
        for (instance, need) in needs {
            let owner = self.owner;
            match self
                .specializations
                .iter_mut()
                .find(|n| n.name == need.name)
            {
                Some(n) => n.instances.push((owner, instance)),
                None => self.specializations.push(NeededSpecialization {
                    instances: vec![(owner, instance)],
                    ..need
                }),
            }
        }
        self.count += 1;
        Some(result)
    }

    /// The entity an impl body's entity literal instantiates: a
    /// non-generic entity of the design, or the specialization of a generic
    /// one for the literal's arguments (evaluated with the constants of the
    /// HIR the impl comes from)
    fn target(&self, lit: &HirStructLiteral, origin: usize) -> Option<Target> {
        if lit.generic_args.is_empty() {
            let (id, ports) = self.entities.get(&lit.type_name)?;
            return Some(Target::Entity(*id, ports.clone()));
        }
        let (generics, ports) = self.traits.generics.get(&lit.type_name)?;
        let mut eval = ConstEvaluator::new();
        eval.register_constants(&self.traits.constants[origin]);
        if origin != 0 {
            eval.register_constants(&self.traits.constants[0]);
        }
        // Arguments left out take their defaults; an intent needs none
        if lit.generic_args.len() > generics.len() {
            return None;
        }
        let mut const_args = Vec::new();
        for (g, arg) in generics.iter().zip(&lit.generic_args) {
            const_args.push((g.name.clone(), eval.eval(arg).ok()?));
        }
        for g in &generics[lit.generic_args.len()..] {
            match (&g.param_type, &g.default_value) {
                (HirGenericType::Intent, _) => {}
                (HirGenericType::Const(_), Some(default)) => {
                    const_args.push((g.name.clone(), eval.eval(default).ok()?))
                }
                _ => return None,
            }
        }
        let name = std::iter::once(lit.type_name.clone())
            .chain(
                const_args
                    .iter()
                    .take(lit.generic_args.len())
                    .map(|(_, v)| specialized_name_suffix(v)),
            )
            .collect::<Vec<_>>()
            .join("_");
        if let Some((id, ports)) = self.entities.get(&name) {
            return Some(Target::Entity(*id, ports.clone()));
        }
        Some(Target::Specialize(
            NeededSpecialization {
                name,
                generic: lit.type_name.clone(),
                const_args,
                instances: Vec::new(),
            },
            ports.clone(),
        ))
    }
}

/// Whether a signal named `<prefix>_...` exists already
pub(crate) fn prefix_taken(names: &[String], prefix: &str) -> bool {
    names.iter().any(|n| {
        n.strip_prefix(prefix)
            .is_some_and(|rest| rest.starts_with('_'))
    })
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
