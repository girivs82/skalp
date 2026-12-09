//! Calls of functions that build hardware, inlined on HIR.
//!
//! A function such as
//!
//! ```text
//! pub fn f_add(a: bit[32], b: bit[32]) -> bit[32] {
//!     return ((a as fp32) + (b as fp32)) as bit[32]
//! }
//! ```
//!
//! is not something SystemVerilog can call: its `+` is an instance of
//! `impl Add for fp32`'s `FpAdd_fp32`. MIR lowering inlines such calls (or
//! synthesizes the function as a module) and then expands the operators.
//! This pass does the inlining on HIR instead, where the call is written in
//! an entity's implementation: each `let` of the body becomes a signal of
//! the implementation, the parameters read the call's arguments, and the
//! call is replaced by a signal holding the body's result. The operators
//! now sit in continuous signal initialisers, where `trait_operators`
//! expands them into instances, so every flow sees the same hardware.
//!
//! A function "builds hardware" if its body casts to or declares a type
//! with operator traits (`fp32`, a named type), calls a trait method by
//! name (`sqrt(x)`), has an entity literal, or calls such a function.
//! Other functions stay functions: SystemVerilog has them.
//!
//! It inlines bodies that are a sequence of `let`s, assignments and `if`
//! statements, and a result (blocks with `let`s inside expressions
//! included). A `let mut` variable is a new signal at each assignment, and
//! after an `if` a select of the values its branches leave. A generic
//! function (`cordic_sqrt_fp<const F: FloatFormat>`) is inlined for the
//! arguments of its call: the generics and the body's `const`s are
//! evaluated, its types (`bit[E]`, `fp<F>`) made concrete, and constant
//! expressions folded. An entity literal in the body (`inst c = CordicSqrt
//! { .. }`) becomes an instance of the implementation; an entity the design
//! does not hold yet, or a generic one, is asked for as a specialization,
//! as `trait_operators` does. Anything else (a `return` inside an `if`,
//! `match` and `for` statements, a variable left without a value on one
//! path) stays a call, and MIR lowering handles it as before.
//!
//! The intent queries (`is_latency_optimized(I)`, ...) fold to the
//! constants MIR lowering gives them, and an `if` on a constant picks its
//! branch, so `FpSqrt`'s choice of implementation is made here too.

use crate::const_eval::{specialized_name_suffix, ConstEvaluator, ConstValue};
use crate::hir::*;
use crate::ncl_streams::{new_signal, Ids};
use crate::trait_operators::{prefix_taken, NeededSpecialization};
use std::collections::{HashMap, HashSet};

/// How deep inlined calls may nest (a recursive function stays a call)
const MAX_DEPTH: usize = 16;

/// What [`inline_hardware_calls`] did
#[derive(Debug, Default)]
pub struct HardwareCalls {
    /// How many calls it inlined
    pub inlined: usize,
    /// Specializations (or copies of entities only a module holds) that
    /// the instances of inlined bodies need
    pub specializations: Vec<NeededSpecialization>,
}

/// Inline the calls of hardware-building functions in every non-generic
/// implementation of `hir`. `others` are the loaded module HIRs, searched
/// for functions and entities too.
pub fn inline_hardware_calls(hir: &mut Hir, others: &[&Hir]) -> HardwareCalls {
    let functions = FunctionIndex::new(hir, others);
    let mut result = HardwareCalls::default();
    if functions.hardware.is_empty() {
        return result;
    }
    let entities = EntityIndex::new(hir, others);
    let generic: HashSet<EntityId> = hir
        .entities
        .iter()
        .filter(|e| !e.generics.is_empty())
        .map(|e| e.id)
        .collect();
    let mut ids = Ids::new(&[&*hir]);
    let mut next_instance = hir
        .implementations
        .iter()
        .flat_map(|i| i.instances.iter().map(|inst| inst.id.0 + 1))
        .max()
        .unwrap_or(0);
    for imp in hir
        .implementations
        .iter_mut()
        .filter(|i| i.entity != EntityId::GLOBAL_IMPL && !generic.contains(&i.entity))
    {
        let mut site = Site {
            functions: &functions,
            entities: &entities,
            ids: &mut ids,
            next_instance: &mut next_instance,
            signals: Vec::new(),
            instances: Vec::new(),
            needs: Vec::new(),
            count: 0,
            taken: imp.signals.iter().map(|s| s.name.clone()).collect(),
        };
        for a in &mut imp.assignments {
            site.rewrite(&mut a.rhs);
        }
        for s in &mut imp.signals {
            if let Some(init) = &mut s.initial_value {
                site.rewrite(init);
            }
        }
        for inst in &mut imp.instances {
            for c in &mut inst.connections {
                site.rewrite(&mut c.expr);
            }
        }
        let Site {
            signals,
            instances,
            needs,
            count,
            ..
        } = site;
        imp.signals.extend(signals);
        imp.instances.extend(instances);
        for (instance, need) in needs {
            let owner = imp.entity;
            match result
                .specializations
                .iter_mut()
                .find(|n| n.name == need.name)
            {
                Some(n) => n.instances.push((owner, instance)),
                None => result.specializations.push(NeededSpecialization {
                    instances: vec![(owner, instance)],
                    ..need
                }),
            }
        }
        result.inlined += count;
    }
    result
}

/// The entities a function body can instantiate, by name
struct EntityIndex {
    /// Non-generic entities of the design
    design: HashMap<String, (EntityId, Vec<HirPort>)>,
    /// Entities only a module holds (generic ones of the design included):
    /// their generics and ports, and the index (in `constants`) of the HIR
    /// that defines them
    modules: HashMap<String, (Vec<HirGeneric>, Vec<HirPort>, usize)>,
    /// The top-level constants of each HIR (the design's first)
    constants: Vec<Vec<HirConstant>>,
}

impl EntityIndex {
    fn new(hir: &Hir, others: &[&Hir]) -> Self {
        let design: HashMap<String, (EntityId, Vec<HirPort>)> = hir
            .entities
            .iter()
            .filter(|e| e.generics.is_empty())
            .map(|e| (e.name.clone(), (e.id, e.ports.clone())))
            .collect();
        let mut modules = HashMap::new();
        let mut constants = Vec::new();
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
            for e in &h.entities {
                if !design.contains_key(&e.name) {
                    modules
                        .entry(e.name.clone())
                        .or_insert_with(|| (e.generics.clone(), e.ports.clone(), origin));
                }
            }
        }
        EntityIndex {
            design,
            modules,
            constants,
        }
    }
}

/// The functions a design can call, and which of them build hardware
struct FunctionIndex {
    by_name: HashMap<String, HirFunction>,
    hardware: HashSet<String>,
}

impl FunctionIndex {
    fn new(hir: &Hir, others: &[&Hir]) -> Self {
        let mut by_name: HashMap<String, HirFunction> = HashMap::new();
        let mut operator_types: HashSet<String> = HashSet::new();
        for h in std::iter::once(hir).chain(others.iter().copied()) {
            let all = h
                .functions
                .iter()
                .chain(h.implementations.iter().flat_map(|i| i.functions.iter()));
            for f in all {
                by_name.entry(f.name.clone()).or_insert_with(|| f.clone());
            }
            for t in &h.trait_implementations {
                if let TraitImplTarget::Type(ty) = &t.target {
                    if let Some(name) = operator_type_name(ty) {
                        operator_types.insert(name);
                    }
                }
            }
        }

        // Functions that build hardware themselves, then their callers
        let mut hardware: HashSet<String> = by_name
            .values()
            .filter(|f| builds_hardware_itself(f, &by_name, &operator_types))
            .map(|f| f.name.clone())
            .collect();
        loop {
            let callers: Vec<String> = by_name
                .values()
                .filter(|f| !hardware.contains(&f.name))
                .filter(|f| calls_any(&f.body, &hardware))
                .map(|f| f.name.clone())
                .collect();
            if callers.is_empty() {
                break;
            }
            hardware.extend(callers);
        }
        FunctionIndex { by_name, hardware }
    }
}

/// The name a type has operator traits under, if it can have them
fn operator_type_name(ty: &HirType) -> Option<String> {
    match ty {
        HirType::Custom(name) => Some(name.clone()),
        HirType::Float16 => Some("fp16".to_string()),
        HirType::Float32 => Some("fp32".to_string()),
        HirType::Float64 => Some("fp64".to_string()),
        _ => None,
    }
}

fn is_operator_type(ty: &HirType, operator_types: &HashSet<String>) -> bool {
    matches!(ty, HirType::FpParametric { .. })
        || operator_type_name(ty).is_some_and(|n| operator_types.contains(&n))
}

/// Trait methods MIR lowering resolves when called by name
fn is_trait_method_name(name: &str) -> bool {
    matches!(name, "sqrt" | "abs" | "neg" | "add" | "sub" | "mul" | "div")
}

fn builds_hardware_itself(
    f: &HirFunction,
    functions: &HashMap<String, HirFunction>,
    operator_types: &HashSet<String>,
) -> bool {
    if f.params
        .iter()
        .any(|p| is_operator_type(&p.param_type, operator_types))
        || f.return_type
            .as_ref()
            .is_some_and(|t| is_operator_type(t, operator_types))
    {
        return true;
    }
    let mut found = false;
    let mut check_expr = |e: &HirExpression| match e {
        HirExpression::Cast(c) if is_operator_type(&c.target_type, operator_types) => found = true,
        HirExpression::StructLiteral(_) => found = true,
        HirExpression::Call(c)
            if !functions.contains_key(&c.function) && is_trait_method_name(&c.function) =>
        {
            found = true
        }
        _ => {}
    };
    let mut lets_typed = false;
    for_each_statement_expression(
        &f.body,
        &mut |s| {
            if let HirStatement::Let(l) = s {
                if is_operator_type(&l.var_type, operator_types) {
                    lets_typed = true;
                }
            }
        },
        &mut check_expr,
    );
    found || lets_typed
}

fn calls_any(body: &[HirStatement], names: &HashSet<String>) -> bool {
    let mut found = false;
    for_each_statement_expression(body, &mut |_| {}, &mut |e| {
        if let HirExpression::Call(c) = e {
            if names.contains(&c.function) {
                found = true;
            }
        }
    });
    found
}

/// Call `on_statement` on every statement and `on_expression` on every
/// expression of `body`, blocks inside expressions included
fn for_each_statement_expression(
    body: &[HirStatement],
    on_statement: &mut dyn FnMut(&HirStatement),
    on_expression: &mut dyn FnMut(&HirExpression),
) {
    // `map_statements_mut` reaches every expression but a returned one;
    // the clone keeps the function untouched
    let mut body: Vec<HirStatement> = body
        .iter()
        .map(|s| match s {
            HirStatement::Return(Some(e)) => HirStatement::Expression(e.clone()),
            other => other.clone(),
        })
        .collect();
    crate::ncl_streams::map_statements_mut(&mut body, &mut |e| {
        if let HirExpression::Block { statements, .. } = e {
            walk_statements(statements, on_statement);
        }
        on_expression(e);
    });
    walk_statements(&body, on_statement);
}

fn walk_statements(body: &[HirStatement], f: &mut dyn FnMut(&HirStatement)) {
    for s in body {
        f(s);
        match s {
            HirStatement::Block(b) => walk_statements(b, f),
            HirStatement::If(i) => {
                walk_statements(&i.then_statements, f);
                if let Some(e) = &i.else_statements {
                    walk_statements(e, f);
                }
            }
            HirStatement::Match(m) => {
                for arm in &m.arms {
                    walk_statements(&arm.statements, f);
                }
            }
            _ => {}
        }
    }
}

/// One implementation's calls being inlined
struct Site<'a> {
    functions: &'a FunctionIndex,
    entities: &'a EntityIndex,
    ids: &'a mut Ids,
    next_instance: &'a mut u32,
    /// Signals made for inlined bodies
    signals: Vec<HirSignal>,
    /// Instances made for inlined bodies' entity literals
    instances: Vec<HirInstance>,
    /// (instance, the specialization it needs)
    needs: Vec<(String, NeededSpecialization)>,
    /// Calls inlined so far
    count: usize,
    /// Names of the implementation's signals before this pass: an earlier
    /// round's inlined calls keep their names
    taken: Vec<String>,
}

/// The names one inlined body's parameters and `let`s stand for
#[derive(Default)]
struct Scope {
    prefix: String,
    params: HashMap<String, HirExpression>,
    /// The function's const generics and `const`s, evaluated
    consts: HashMap<String, ConstValue>,
    locals: HashMap<VariableId, SignalId>,
    /// `let`s holding an entity literal: the index of its instance in
    /// `Site::instances`, and that instance's ports
    instances: HashMap<VariableId, (usize, Vec<HirPort>)>,
    /// `let mut` variables: an assignment gives them a new signal
    mutable: HashSet<VariableId>,
    /// Each `let`'s name in the source
    names: HashMap<VariableId, String>,
    /// How many `if` branches the statements being lowered are inside
    branches: usize,
    /// Signals made for new values so far (they are numbered by it)
    versions: usize,
    depth: usize,
}

/// What an entity literal instantiates
enum Target {
    Entity(EntityId, Vec<HirPort>),
    /// A specialization (or copy) to ask for; the ports of the entity it is
    /// made from (same names and directions)
    Specialize(NeededSpecialization, Vec<HirPort>),
}

/// Everything the site has added, to undo a failed inlining
struct Checkpoint {
    signals: usize,
    instances: usize,
    needs: usize,
    count: usize,
    next_instance: u32,
}

impl Site<'_> {
    /// Inline the hardware calls in `expr`, innermost first
    fn rewrite(&mut self, expr: &mut HirExpression) {
        let mut out = expr.clone();
        fold_intents(&mut out, &self.functions.by_name);
        // Outside a body every name is the implementation's own
        let mut scope = Scope::default();
        self.lower_calls(&mut out, &mut scope);
        *expr = out;
    }

    /// Inline the hardware calls inside `expr` in place (no names to
    /// substitute). Calls that cannot be inlined are left as they are.
    fn lower_calls(&mut self, expr: &mut HirExpression, scope: &mut Scope) {
        for child in children_mut(expr) {
            self.lower_calls(child, scope);
        }
        if let HirExpression::Call(c) = expr {
            if let Some(result) = self.inline_call(c, scope) {
                *expr = result;
            }
        }
    }

    fn checkpoint(&self) -> Checkpoint {
        Checkpoint {
            signals: self.signals.len(),
            instances: self.instances.len(),
            needs: self.needs.len(),
            count: self.count,
            next_instance: *self.next_instance,
        }
    }

    fn restore(&mut self, c: Checkpoint) {
        self.signals.truncate(c.signals);
        self.instances.truncate(c.instances);
        self.needs.truncate(c.needs);
        self.count = c.count;
        *self.next_instance = c.next_instance;
    }

    /// `call` (made in `outer`) inlined: a signal holding its result, or
    /// `None` (nothing added) where it cannot be
    fn inline_call(&mut self, call: &HirCallExpr, outer: &Scope) -> Option<HirExpression> {
        if outer.depth >= MAX_DEPTH || !self.functions.hardware.contains(&call.function) {
            return None;
        }
        let functions = self.functions;
        let f = functions.by_name.get(&call.function)?;
        if f.params.len() != call.args.len() {
            return None;
        }
        let consts = bind_generics(f, call, outer)?;
        let checkpoint = self.checkpoint();
        let mut index = self.count;
        while prefix_taken(&self.taken, &format!("__{}{}", f.name, index)) {
            index += 1;
        }
        self.count = index + 1;
        let mut scope = Scope {
            prefix: format!("__{}{}", f.name, index),
            consts,
            depth: outer.depth + 1,
            ..Scope::default()
        };
        let result = (|| {
            let return_type = concrete_type(f.return_type.as_ref()?, &scope.consts)?;
            for (p, arg) in f.params.iter().zip(&call.args) {
                let value = if is_wire(arg) {
                    arg.clone()
                } else {
                    let name = format!("{}_{}", scope.prefix, p.name);
                    let ty = concrete_type(&p.param_type, &scope.consts)?;
                    HirExpression::Signal(self.add_signal(name, ty, Some(arg.clone())))
                };
                scope.params.insert(p.name.clone(), value);
            }
            let (last, rest) = f.body.split_last()?;
            self.lower_body(rest, &mut scope)?;
            let result = match last {
                HirStatement::Return(Some(e)) | HirStatement::Expression(e) => e,
                _ => return None,
            };
            let value = self.lower(result, &mut scope)?;
            let name = format!("{}_result", scope.prefix);
            Some(HirExpression::Signal(self.add_signal(
                name,
                return_type,
                Some(value),
            )))
        })();
        if result.is_none() {
            // Nothing of the failed attempt stays
            self.restore(checkpoint);
        }
        result
    }

    fn add_signal(&mut self, name: String, ty: HirType, value: Option<HirExpression>) -> SignalId {
        let id = self.ids.signal();
        let mut signal = new_signal(id, name, ty, None);
        signal.initial_value = value;
        self.signals.push(signal);
        id
    }

    /// The statements before a body's result: immutable `let`s become
    /// signals of the scope, entity literals instances, and `x = inst.port`
    /// (after `let x` with no value) connects the port to `x`'s signal
    fn lower_body(&mut self, statements: &[HirStatement], scope: &mut Scope) -> Option<()> {
        for s in statements {
            match s {
                HirStatement::Let(l) => self.lower_let(l, scope)?,
                HirStatement::Assignment(a) => {
                    let HirLValue::Variable(target) = &a.lhs else {
                        return None;
                    };
                    let signal = *scope.locals.get(target)?;
                    let index = self.signals.iter().position(|s| s.id == signal)?;
                    if self.signals[index].initial_value.is_some()
                        || scope.branches > 0
                        || self.drives_instance_output(signal)
                    {
                        // A new value of a variable: a new signal from here
                        // on (`r = r * b` reads the old one)
                        if !scope.mutable.contains(target) {
                            return None;
                        }
                        let ty = self.signals[index].signal_type.clone();
                        let value = self.lower(&a.rhs, scope)?;
                        scope.versions += 1;
                        let name = format!(
                            "{}_{}_{}",
                            scope.prefix,
                            scope.names.get(target)?,
                            scope.versions
                        );
                        let id = self.add_signal(name, ty, Some(value));
                        scope.locals.insert(*target, id);
                        continue;
                    }
                    // An instance's output read into the signal: the port
                    // drives it
                    if let HirExpression::FieldAccess { base, field } = &a.rhs {
                        if let HirExpression::Variable(v) = base.as_ref() {
                            if scope.instances.contains_key(v)
                                && self.connect_output(*v, field, signal, scope)?
                            {
                                continue;
                            }
                        }
                    }
                    let value = self.lower(&a.rhs, scope)?;
                    self.signals[index].initial_value = Some(value);
                }
                HirStatement::If(i) => self.lower_if(i, scope)?,
                HirStatement::Block(b) => self.lower_body(b, scope)?,
                _ => return None,
            }
        }
        Some(())
    }

    /// An `if` statement: both branches are built, and each variable a
    /// branch gives a new value is, after the `if`, a select of the two
    fn lower_if(&mut self, i: &HirIfStatement, scope: &mut Scope) -> Option<()> {
        let mut condition = self.lower(&i.condition, scope)?;
        if !is_wire(&condition) {
            scope.versions += 1;
            let name = format!("{}_cond{}", scope.prefix, scope.versions);
            condition =
                HirExpression::Signal(self.add_signal(name, HirType::Bit(1), Some(condition)));
        }
        let before = scope.locals.clone();
        scope.branches += 1;
        self.lower_body(&i.then_statements, scope)?;
        let after_then = std::mem::replace(&mut scope.locals, before.clone());
        if let Some(else_statements) = &i.else_statements {
            self.lower_body(else_statements, scope)?;
        }
        scope.branches -= 1;
        let after_else = std::mem::replace(&mut scope.locals, before.clone());
        // Variables declared before the `if` (those inside it end with it)
        for (var, old) in &before {
            let then_value = after_then.get(var).copied().unwrap_or(*old);
            let else_value = after_else.get(var).copied().unwrap_or(*old);
            if then_value == else_value {
                scope.locals.insert(*var, then_value);
                continue;
            }
            // A variable without a value on one path is a latch: not here
            let undriven = |id: SignalId, site: &Self| {
                site.signals
                    .iter()
                    .find(|s| s.id == id)
                    .is_some_and(|s| s.initial_value.is_none() && !site.drives_instance_output(id))
            };
            if undriven(then_value, self) || undriven(else_value, self) {
                return None;
            }
            let ty = self
                .signals
                .iter()
                .find(|s| s.id == *old)?
                .signal_type
                .clone();
            scope.versions += 1;
            let name = format!(
                "{}_{}_{}",
                scope.prefix,
                scope.names.get(var)?,
                scope.versions
            );
            let merged = HirExpression::Ternary {
                condition: Box::new(condition.clone()),
                true_expr: Box::new(HirExpression::Signal(then_value)),
                false_expr: Box::new(HirExpression::Signal(else_value)),
            };
            let id = self.add_signal(name, ty, Some(merged));
            scope.locals.insert(*var, id);
        }
        Some(())
    }

    /// Whether an instance output drives `signal`
    fn drives_instance_output(&self, signal: SignalId) -> bool {
        self.instances.iter().any(|i| {
            i.connections
                .iter()
                .any(|c| matches!(c.expr, HirExpression::Signal(s) if s == signal))
        })
    }

    fn lower_let(&mut self, l: &HirLetStatement, scope: &mut Scope) -> Option<()> {
        if l.mutable {
            scope.mutable.insert(l.id);
        }
        scope.names.insert(l.id, l.name.clone());
        if let HirExpression::StructLiteral(lit) = &l.value {
            return self.lower_entity_literal(l, lit, scope);
        }
        let ty = concrete_type(&l.var_type, &scope.consts)?;
        let name = format!("{}_{}", scope.prefix, l.name);
        let value = if l.is_placeholder {
            // Given its value by an assignment later in the body
            None
        } else {
            Some(self.lower(&l.value, scope)?)
        };
        let id = self.add_signal(name, ty, value);
        scope.locals.insert(l.id, id);
        Some(())
    }

    /// `let x = Entity { port: value, .. }` (what `inst x = Entity { .. }`
    /// builds to): an instance of the implementation
    fn lower_entity_literal(
        &mut self,
        l: &HirLetStatement,
        lit: &HirStructLiteral,
        scope: &mut Scope,
    ) -> Option<()> {
        let (entity, ports, need) = match self.target(lit, scope)? {
            Target::Entity(id, ports) => (id, ports, None),
            // Pointed at the specialization once it exists
            Target::Specialize(need, ports) => (EntityId::GLOBAL_IMPL, ports, Some(need)),
        };
        // `inst sqrt_cordic = ..` is `let __sqrt_cordic_result = ..`
        let short = l
            .name
            .strip_prefix("__")
            .and_then(|n| n.strip_suffix("_result"))
            .unwrap_or(&l.name);
        let name = format!("{}_{}", scope.prefix, short);
        let mut connections = Vec::new();
        let mut outputs = Vec::new();
        for field in &lit.fields {
            let port = ports.iter().find(|p| p.name == field.name)?;
            match port.direction {
                HirPortDirection::Input => connections.push(HirConnection {
                    port: field.name.clone(),
                    expr: self.lower(&field.value, scope)?,
                }),
                // An output named in the literal drives one of the body's
                // signals
                HirPortDirection::Output => match &field.value {
                    HirExpression::Variable(v) => outputs.push((field.name.clone(), *v)),
                    _ => return None,
                },
                _ => return None,
            }
        }
        self.instances.push(HirInstance {
            is_inst: true,
            id: InstanceId(*self.next_instance),
            name: name.clone(),
            comments: vec![format!("{} in {}", lit.type_name, scope.prefix)],
            entity,
            generic_args: Vec::new(),
            named_generic_args: Default::default(),
            connections,
            safety_config: None,
            latency: None,
            variable_id: None,
        });
        *self.next_instance += 1;
        if let Some(need) = need {
            self.needs.push((name, need));
        }
        scope
            .instances
            .insert(l.id, (self.instances.len() - 1, ports));
        for (port, v) in outputs {
            let signal = *scope.locals.get(&v)?;
            if !self.connect_output(l.id, &port, signal, scope)? {
                return None;
            }
        }
        Some(())
    }

    /// Connect output `port` of the instance `let`-bound to `instance` to
    /// `signal`. `Some(false)` if the port drives another signal already.
    fn connect_output(
        &mut self,
        instance: VariableId,
        port: &str,
        signal: SignalId,
        scope: &Scope,
    ) -> Option<bool> {
        let (index, ports) = scope.instances.get(&instance)?;
        let p = ports.iter().find(|p| p.name == port)?;
        if !matches!(p.direction, HirPortDirection::Output) {
            return None;
        }
        let inst = &mut self.instances[*index];
        match inst.connections.iter().find(|c| c.port == port) {
            Some(c) => Some(matches!(c.expr, HirExpression::Signal(s) if s == signal)),
            None => {
                inst.connections.push(HirConnection {
                    port: port.to_string(),
                    expr: HirExpression::Signal(signal),
                });
                Some(true)
            }
        }
    }

    /// `inst.port` read in an expression: the signal the output drives
    fn read_output(&mut self, instance: VariableId, port: &str, scope: &Scope) -> Option<SignalId> {
        let (index, ports) = scope.instances.get(&instance)?;
        let p = ports.iter().find(|p| p.name == port)?;
        if !matches!(p.direction, HirPortDirection::Output) {
            return None;
        }
        if let Some(c) = self.instances[*index]
            .connections
            .iter()
            .find(|c| c.port == port)
        {
            return match c.expr {
                HirExpression::Signal(s) => Some(s),
                _ => None,
            };
        }
        let ty = concrete_type(&p.port_type, &scope.consts)?;
        let name = format!("{}_{}", self.instances[*index].name, port);
        let signal = self.add_signal(name, ty, None);
        self.instances[*index].connections.push(HirConnection {
            port: port.to_string(),
            expr: HirExpression::Signal(signal),
        });
        Some(signal)
    }

    /// The entity an entity literal of a body instantiates: one of the
    /// design's, or a specialization (a copy, for a non-generic entity only
    /// a module holds) made for the literal's arguments
    fn target(&self, lit: &HirStructLiteral, scope: &Scope) -> Option<Target> {
        let entities = self.entities;
        if lit.generic_args.is_empty() {
            if let Some((id, ports)) = entities.design.get(&lit.type_name) {
                return Some(Target::Entity(*id, ports.clone()));
            }
        }
        let (generics, ports, origin) = entities.modules.get(&lit.type_name)?;
        let mut eval = evaluator(&scope.consts);
        eval.register_constants(&entities.constants[*origin]);
        if *origin != 0 {
            eval.register_constants(&entities.constants[0]);
        }
        if lit.generic_args.len() > generics.len() {
            return None;
        }
        let mut const_args = Vec::new();
        for (g, arg) in generics.iter().zip(&lit.generic_args) {
            const_args.push((g.name.clone(), eval.eval(arg).ok()?));
        }
        // Arguments left out take their defaults; an intent needs none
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
        if let Some((id, ports)) = entities.design.get(&name) {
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

    /// A body expression in the implementation: parameters read the call's
    /// arguments, `let`s their signals, constants fold, blocks' `let`s
    /// become signals, and hardware calls are inlined in turn
    fn lower(&mut self, e: &HirExpression, scope: &mut Scope) -> Option<HirExpression> {
        if let Some(folded) = fold_constant(e, scope) {
            return Some(folded);
        }
        let mut out = match e {
            HirExpression::GenericParam(name) => {
                return Some(scope.params.get(name).cloned().unwrap_or_else(|| e.clone()))
            }
            HirExpression::Variable(v) => {
                return Some(HirExpression::Signal(*scope.locals.get(v)?))
            }
            HirExpression::FieldAccess { base, field } => {
                if let HirExpression::Variable(v) = base.as_ref() {
                    if scope.instances.contains_key(v) {
                        return Some(HirExpression::Signal(self.read_output(*v, field, scope)?));
                    }
                }
                e.clone()
            }
            HirExpression::Block {
                statements,
                result_expr,
            } => {
                self.lower_body(statements, scope)?;
                return self.lower(result_expr, scope);
            }
            HirExpression::Match(m) => {
                if m.arms.iter().any(|a| !pattern_binds_nothing(&a.pattern)) {
                    return None;
                }
                e.clone()
            }
            HirExpression::Cast(c) => HirExpression::Cast(HirCastExpr {
                expr: c.expr.clone(),
                target_type: concrete_type(&c.target_type, &scope.consts)?,
            }),
            // An entity literal outside a `let`: not expressible here
            HirExpression::StructLiteral(_) => return None,
            _ => e.clone(),
        };
        // The children of `out` are still the body's: lower each in turn
        let mut failed = false;
        for child in children_mut(&mut out) {
            match self.lower(child, scope) {
                Some(lowered) => *child = lowered,
                None => failed = true,
            }
        }
        if failed {
            return None;
        }
        if let HirExpression::Call(c) = &out {
            if self.functions.hardware.contains(&c.function) {
                return self.inline_call(c, scope);
            }
        }
        Some(out)
    }
}

/// A function's const generics bound to `call`'s arguments (evaluated in
/// the caller's scope), then its body's `const`s. `None` if one has no
/// value, or a type parameter is involved.
fn bind_generics(
    f: &HirFunction,
    call: &HirCallExpr,
    outer: &Scope,
) -> Option<HashMap<String, ConstValue>> {
    let mut consts = HashMap::new();
    if f.generics.is_empty() {
        if !call.type_args.is_empty() || !call.named_type_args.is_empty() {
            return None;
        }
    } else {
        let mut eval = evaluator(&outer.consts);
        for (i, g) in f.generics.iter().enumerate() {
            let HirGenericType::Const(_) = g.param_type else {
                return None;
            };
            let value = match call
                .named_type_args
                .get(&g.name)
                .or_else(|| call.type_args.get(i))
            {
                Some(HirType::NatExpr(e) | HirType::IntExpr(e)) => eval.eval(e).ok()?,
                Some(_) => return None,
                None => eval.eval(g.default_value.as_ref()?).ok()?,
            };
            eval.bind(g.name.clone(), value.clone());
            consts.insert(g.name.clone(), value);
        }
    }
    let mut eval = evaluator(&consts);
    for c in &f.constants {
        let value = eval.eval(&c.value).ok()?;
        eval.bind(c.name.clone(), value.clone());
        consts.insert(c.name.clone(), value);
    }
    Some(consts)
}

fn evaluator(consts: &HashMap<String, ConstValue>) -> ConstEvaluator {
    let mut eval = ConstEvaluator::new();
    for (name, value) in consts {
        eval.bind(name.clone(), value.clone());
    }
    eval
}

/// `ty` with its width expressions and float formats evaluated
fn concrete_type(ty: &HirType, consts: &HashMap<String, ConstValue>) -> Option<HirType> {
    let width = |e: &HirExpression| -> Option<u32> {
        u32::try_from(evaluator(consts).eval(e).ok()?.as_nat()?).ok()
    };
    Some(match ty {
        HirType::BitExpr(e) => HirType::Bit(width(e)?),
        HirType::LogicExpr(e) => HirType::Logic(width(e)?),
        HirType::IntExpr(e) => HirType::Int(width(e)?),
        HirType::NatExpr(e) => HirType::Nat(width(e)?),
        HirType::FpParametric { format } => match evaluator(consts).eval(format).ok()? {
            ConstValue::FloatFormat(f) => match (f.total_bits, f.exponent_bits) {
                (16, 5) => HirType::Float16,
                (32, 8) => HirType::Float32,
                (64, 11) => HirType::Float64,
                _ => return None,
            },
            _ => return None,
        },
        HirType::Array(inner, n) => HirType::Array(Box::new(concrete_type(inner, consts)?), *n),
        other => other.clone(),
    })
}

/// `e` as a literal, if it is a constant expression naming one of the
/// scope's constants (`W - 1`, `F.bias`, `BIAS`)
fn fold_constant(e: &HirExpression, scope: &Scope) -> Option<HirExpression> {
    if scope.consts.is_empty() || !names_constant(e, scope) || !is_constant(e, scope) {
        return None;
    }
    let value = evaluator(&scope.consts).eval(e).ok()?;
    Some(match value {
        ConstValue::Nat(n) => HirExpression::Literal(HirLiteral::Integer(n as u64)),
        ConstValue::Int(i) if i >= 0 => HirExpression::Literal(HirLiteral::Integer(i as u64)),
        ConstValue::Int(i) => HirExpression::Unary(HirUnaryExpr {
            op: HirUnaryOp::Negate,
            operand: Box::new(HirExpression::Literal(HirLiteral::Integer(
                i.unsigned_abs(),
            ))),
        }),
        ConstValue::Bool(b) => HirExpression::Literal(HirLiteral::Boolean(b)),
        _ => return None,
    })
}

fn names_constant(e: &HirExpression, scope: &Scope) -> bool {
    match e {
        HirExpression::GenericParam(n) => scope.consts.contains_key(n),
        HirExpression::FieldAccess { base, .. } => names_constant(base, scope),
        HirExpression::Binary(b) => {
            names_constant(&b.left, scope) || names_constant(&b.right, scope)
        }
        HirExpression::Unary(u) => names_constant(&u.operand, scope),
        _ => false,
    }
}

/// Built from literals and the scope's constants only
fn is_constant(e: &HirExpression, scope: &Scope) -> bool {
    match e {
        HirExpression::Literal(HirLiteral::Integer(_) | HirLiteral::Boolean(_)) => true,
        HirExpression::GenericParam(n) => {
            scope.consts.contains_key(n) && !scope.params.contains_key(n)
        }
        HirExpression::FieldAccess { base, .. } => is_constant(base, scope),
        HirExpression::Binary(b) => is_constant(&b.left, scope) && is_constant(&b.right, scope),
        HirExpression::Unary(u) => is_constant(&u.operand, scope),
        _ => false,
    }
}

/// The intent queries folded to the constants MIR lowering gives them (an
/// implementation prefers latency), and an `if` or `?:` on a constant
/// replaced by its branch. A function of the design's own with such a name
/// is a call like any other.
fn fold_intents(e: &mut HirExpression, functions: &HashMap<String, HirFunction>) {
    for child in children_mut(e) {
        fold_intents(child, functions);
    }
    let replacement = match e {
        HirExpression::Call(c) if !functions.contains_key(&c.function) => {
            let value = match c.function.as_str() {
                "is_latency_optimized" => true,
                "is_area_optimized" | "is_throughput_optimized" => false,
                _ => return,
            };
            HirExpression::Literal(HirLiteral::BitVector(vec![value]))
        }
        HirExpression::If(i) => match literal_truth(&i.condition) {
            Some(true) => unwrap_block(&i.then_expr),
            Some(false) => unwrap_block(&i.else_expr),
            None => return,
        },
        HirExpression::Ternary {
            condition,
            true_expr,
            false_expr,
        } => match literal_truth(condition) {
            Some(true) => (**true_expr).clone(),
            Some(false) => (**false_expr).clone(),
            None => return,
        },
        _ => return,
    };
    *e = replacement;
}

fn literal_truth(e: &HirExpression) -> Option<bool> {
    match e {
        HirExpression::Literal(HirLiteral::Boolean(b)) => Some(*b),
        HirExpression::Literal(HirLiteral::BitVector(bits)) if bits.len() == 1 => Some(bits[0]),
        _ => None,
    }
}

/// `{ x }` as `x`
fn unwrap_block(e: &HirExpression) -> HirExpression {
    match e {
        HirExpression::Block {
            statements,
            result_expr,
        } if statements.is_empty() => unwrap_block(result_expr),
        other => other.clone(),
    }
}

/// Reads nothing but wires and constants: safe to repeat at every use
fn is_wire(e: &HirExpression) -> bool {
    matches!(
        e,
        HirExpression::Signal(_)
            | HirExpression::Port(_)
            | HirExpression::Literal(_)
            | HirExpression::Constant(_)
    )
}

fn pattern_binds_nothing(p: &HirPattern) -> bool {
    match p {
        HirPattern::Literal(_) | HirPattern::Wildcard | HirPattern::Path(..) => true,
        HirPattern::Tuple(v) => v.iter().all(pattern_binds_nothing),
        HirPattern::Variable(_) | HirPattern::TupleVariant(..) => false,
    }
}

/// The expressions directly inside `e` (a block's statements excluded)
fn children_mut(e: &mut HirExpression) -> Vec<&mut HirExpression> {
    match e {
        HirExpression::Binary(b) => vec![&mut *b.left, &mut *b.right],
        HirExpression::Unary(u) => vec![&mut *u.operand],
        HirExpression::Call(c) => c.args.iter_mut().collect(),
        HirExpression::Index(a, b) => vec![&mut **a, &mut **b],
        HirExpression::Range(a, b, c) => vec![&mut **a, &mut **b, &mut **c],
        HirExpression::FieldAccess { base, .. } => vec![&mut **base],
        HirExpression::Concat(v)
        | HirExpression::TupleLiteral(v)
        | HirExpression::ArrayLiteral(v) => v.iter_mut().collect(),
        HirExpression::Ternary {
            condition,
            true_expr,
            false_expr,
        } => vec![&mut **condition, &mut **true_expr, &mut **false_expr],
        HirExpression::Cast(c) => vec![&mut *c.expr],
        HirExpression::ArrayRepeat { value, count } => vec![&mut **value, &mut **count],
        HirExpression::If(i) => vec![&mut *i.condition, &mut *i.then_expr, &mut *i.else_expr],
        HirExpression::Match(m) => {
            let mut v: Vec<&mut HirExpression> = vec![&mut *m.expr];
            for arm in &mut m.arms {
                if let Some(g) = &mut arm.guard {
                    v.push(g);
                }
                v.push(&mut arm.expr);
            }
            v
        }
        HirExpression::StructLiteral(s) => s.fields.iter_mut().map(|f| &mut f.value).collect(),
        _ => Vec::new(),
    }
}
