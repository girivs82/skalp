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
//! It inlines bodies that are a sequence of immutable `let`s and a result
//! (blocks with `let`s inside expressions included), in non-generic
//! functions. Anything else (mutable variables, statements with control
//! flow, generic functions) stays a call, and MIR lowering handles it as
//! before.

use crate::hir::*;
use crate::ncl_streams::{new_signal, Ids};
use crate::trait_operators::prefix_taken;
use std::collections::{HashMap, HashSet};

/// How deep inlined calls may nest (a recursive function stays a call)
const MAX_DEPTH: usize = 16;

/// Inline the calls of hardware-building functions in every non-generic
/// implementation of `hir`. `others` are the loaded module HIRs, searched
/// for functions too. Returns how many calls it inlined.
pub fn inline_hardware_calls(hir: &mut Hir, others: &[&Hir]) -> usize {
    let functions = FunctionIndex::new(hir, others);
    if functions.hardware.is_empty() {
        return 0;
    }
    let generic: HashSet<EntityId> = hir
        .entities
        .iter()
        .filter(|e| !e.generics.is_empty())
        .map(|e| e.id)
        .collect();
    let mut ids = Ids::new(&[&*hir]);
    let mut inlined = 0;
    for imp in hir
        .implementations
        .iter_mut()
        .filter(|i| i.entity != EntityId::GLOBAL_IMPL && !generic.contains(&i.entity))
    {
        let mut site = Site {
            functions: &functions,
            ids: &mut ids,
            signals: Vec::new(),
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
        let Site { signals, count, .. } = site;
        imp.signals.extend(signals);
        inlined += count;
    }
    inlined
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
    ids: &'a mut Ids,
    /// Signals made for inlined bodies
    signals: Vec<HirSignal>,
    /// Calls inlined so far
    count: usize,
    /// Names of the implementation's signals before this pass: an earlier
    /// round's inlined calls keep their names
    taken: Vec<String>,
}

/// The names one inlined body's parameters and `let`s stand for
struct Scope {
    prefix: String,
    params: HashMap<String, HirExpression>,
    locals: HashMap<VariableId, SignalId>,
    depth: usize,
}

impl Site<'_> {
    /// Inline the hardware calls in `expr`, innermost first
    fn rewrite(&mut self, expr: &mut HirExpression) {
        let mut out = expr.clone();
        let mut scope = Scope {
            prefix: String::new(),
            params: HashMap::new(),
            locals: HashMap::new(),
            depth: 0,
        };
        // Outside a body every name is the implementation's own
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
            if let Some(result) = self.inline_call(c, scope.depth) {
                *expr = result;
            }
        }
    }

    /// `call` inlined: a signal holding its result, or `None` (nothing
    /// added) where it cannot be
    fn inline_call(&mut self, call: &HirCallExpr, depth: usize) -> Option<HirExpression> {
        if depth >= MAX_DEPTH || !self.functions.hardware.contains(&call.function) {
            return None;
        }
        let functions = self.functions;
        let f = functions.by_name.get(&call.function)?;
        if !f.generics.is_empty() || !call.type_args.is_empty() || f.params.len() != call.args.len()
        {
            return None;
        }
        let return_type = f.return_type.clone()?;
        let checkpoint = self.signals.len();
        let count = self.count;
        let mut index = count;
        while prefix_taken(&self.taken, &format!("__{}{}", f.name, index)) {
            index += 1;
        }
        self.count = index + 1;
        let mut scope = Scope {
            prefix: format!("__{}{}", f.name, index),
            params: HashMap::new(),
            locals: HashMap::new(),
            depth: depth + 1,
        };
        let result = (|| {
            for (p, arg) in f.params.iter().zip(&call.args) {
                let value = if is_wire(arg) {
                    arg.clone()
                } else {
                    let name = format!("{}_{}", scope.prefix, p.name);
                    HirExpression::Signal(self.add_signal(name, p.param_type.clone(), arg.clone()))
                };
                scope.params.insert(p.name.clone(), value);
            }
            let (last, rest) = f.body.split_last()?;
            self.lower_lets(rest, &mut scope)?;
            let result = match last {
                HirStatement::Return(Some(e)) | HirStatement::Expression(e) => e,
                _ => return None,
            };
            let value = self.lower(result, &mut scope)?;
            let name = format!("{}_result", scope.prefix);
            Some(HirExpression::Signal(self.add_signal(
                name,
                return_type,
                value,
            )))
        })();
        if result.is_none() {
            // Nothing of the failed attempt stays
            self.signals.truncate(checkpoint);
            self.count = count;
        }
        result
    }

    fn add_signal(&mut self, name: String, ty: HirType, value: HirExpression) -> SignalId {
        let id = self.ids.signal();
        let mut signal = new_signal(id, name, ty, None);
        signal.initial_value = Some(value);
        self.signals.push(signal);
        id
    }

    /// Each immutable `let` of `statements` as a signal of the scope
    fn lower_lets(&mut self, statements: &[HirStatement], scope: &mut Scope) -> Option<()> {
        for s in statements {
            let HirStatement::Let(l) = s else {
                return None;
            };
            if l.mutable || l.is_placeholder {
                return None;
            }
            let value = self.lower(&l.value, scope)?;
            let name = format!("{}_{}", scope.prefix, l.name);
            let id = self.add_signal(name, l.var_type.clone(), value);
            scope.locals.insert(l.id, id);
        }
        Some(())
    }

    /// A body expression in the implementation: parameters read the call's
    /// arguments, `let`s their signals, blocks' `let`s become signals, and
    /// hardware calls are inlined in turn
    fn lower(&mut self, e: &HirExpression, scope: &mut Scope) -> Option<HirExpression> {
        let mut out = match e {
            HirExpression::GenericParam(name) => {
                return Some(scope.params.get(name).cloned().unwrap_or_else(|| e.clone()))
            }
            HirExpression::Variable(v) => {
                return Some(HirExpression::Signal(*scope.locals.get(v)?))
            }
            HirExpression::Block {
                statements,
                result_expr,
            } => {
                self.lower_lets(statements, scope)?;
                return self.lower(result_expr, scope);
            }
            HirExpression::Match(m) => {
                if m.arms.iter().any(|a| !pattern_binds_nothing(&a.pattern)) {
                    return None;
                }
                e.clone()
            }
            // An entity literal is an instance: not expressible here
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
                return self.inline_call(c, scope.depth);
            }
        }
        Some(out)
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
