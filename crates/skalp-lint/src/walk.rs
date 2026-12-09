//! Walking the HIR: what a piece of a design reads, writes and calls.
//!
//! Every match here names each variant of the HIR enums it walks, with no
//! catch-all arm, so a new kind of expression or statement fails to compile
//! here until the walker knows where its reads are. A read the walker
//! missed would make the lints report a used signal as unused.

use skalp_frontend::hir::*;
use std::collections::{HashMap, HashSet};

/// A value a design reads or writes by id. Ids are scoped: ports to their
/// entity, signals and variables to their implementation (or function).
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum Ref {
    Signal(SignalId),
    Port(PortId),
    Variable(VariableId),
}

/// The target of a write and whether the write covers all of it (`x = ...`)
/// or only part (`x[3] = ...`, `x[7:4] = ...`, `x.field = ...`).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Write {
    pub target: Ref,
    pub whole: bool,
}

/// What a part of a design reads and calls, and the names it refers to as
/// generic parameters (a function's parameters are referred to that way).
#[derive(Default)]
pub struct Uses {
    pub reads: HashSet<Ref>,
    pub calls: HashSet<String>,
    pub names: HashSet<String>,
    /// Writes made through instance outputs (`inst { y: s }` with `y` an
    /// output of the instantiated entity)
    pub instance_writes: Vec<Write>,
}

/// The entities of a design by id, to look up the direction of an
/// instance's ports.
pub type Entities<'a> = HashMap<EntityId, &'a HirEntity>;

impl Uses {
    pub fn expr(&mut self, e: &HirExpression) {
        match e {
            HirExpression::Literal(_)
            | HirExpression::EnumVariant { .. }
            | HirExpression::AssociatedConstant { .. }
            | HirExpression::Constant(_) => {}
            HirExpression::Signal(id) => {
                self.reads.insert(Ref::Signal(*id));
            }
            HirExpression::Port(id) => {
                self.reads.insert(Ref::Port(*id));
            }
            HirExpression::Variable(id) => {
                self.reads.insert(Ref::Variable(*id));
            }
            HirExpression::GenericParam(name) => {
                self.names.insert(name.clone());
            }
            HirExpression::Binary(b) => {
                self.expr(&b.left);
                self.expr(&b.right);
            }
            HirExpression::Unary(u) => self.expr(&u.operand),
            HirExpression::Call(c) => {
                self.calls.insert(c.function.clone());
                for a in &c.args {
                    self.expr(a);
                }
            }
            HirExpression::Index(base, index) => {
                self.expr(base);
                self.expr(index);
            }
            HirExpression::Range(base, high, low) => {
                self.expr(base);
                self.expr(high);
                self.expr(low);
            }
            HirExpression::FieldAccess { base, .. } => self.expr(base),
            HirExpression::ArrayRepeat { value, count } => {
                self.expr(value);
                self.expr(count);
            }
            HirExpression::Concat(items)
            | HirExpression::TupleLiteral(items)
            | HirExpression::ArrayLiteral(items) => {
                for i in items {
                    self.expr(i);
                }
            }
            HirExpression::Ternary {
                condition,
                true_expr,
                false_expr,
            } => {
                self.expr(condition);
                self.expr(true_expr);
                self.expr(false_expr);
            }
            HirExpression::StructLiteral(s) => {
                for g in &s.generic_args {
                    self.expr(g);
                }
                for f in &s.fields {
                    self.expr(&f.value);
                }
            }
            HirExpression::If(i) => {
                self.expr(&i.condition);
                self.expr(&i.then_expr);
                self.expr(&i.else_expr);
            }
            HirExpression::Match(m) => {
                self.expr(&m.expr);
                for arm in &m.arms {
                    if let Some(g) = &arm.guard {
                        self.expr(g);
                    }
                    self.expr(&arm.expr);
                }
            }
            HirExpression::Cast(c) => self.expr(&c.expr),
            HirExpression::Block {
                statements,
                result_expr,
            } => {
                self.statements(statements, None);
                self.expr(result_expr);
            }
        }
    }

    /// The reads of a write target: its index and range expressions (the
    /// target itself is written, not read)
    pub fn lvalue(&mut self, lv: &HirLValue) {
        match lv {
            HirLValue::Signal(_) | HirLValue::Variable(_) | HirLValue::Port(_) => {}
            HirLValue::Index(base, index) => {
                self.lvalue(base);
                self.expr(index);
            }
            HirLValue::Range(base, high, low) => {
                self.lvalue(base);
                self.expr(high);
                self.expr(low);
            }
            HirLValue::FieldAccess { base, .. } => self.lvalue(base),
        }
    }

    /// `entities` is needed for instances inside generate bodies; without
    /// it their connections count as reads.
    pub fn statements(&mut self, stmts: &[HirStatement], entities: Option<&Entities>) {
        for s in stmts {
            self.statement(s, entities);
        }
    }

    pub fn statement(&mut self, s: &HirStatement, entities: Option<&Entities>) {
        match s {
            HirStatement::Assignment(a) => {
                self.lvalue(&a.lhs);
                self.expr(&a.rhs);
            }
            HirStatement::If(i) => {
                self.expr(&i.condition);
                self.statements(&i.then_statements, entities);
                if let Some(e) = &i.else_statements {
                    self.statements(e, entities);
                }
            }
            HirStatement::Match(m) => {
                self.expr(&m.expr);
                for arm in &m.arms {
                    if let Some(g) = &arm.guard {
                        self.expr(g);
                    }
                    self.statements(&arm.statements, entities);
                }
            }
            HirStatement::Flow(f) => {
                self.pipeline_stage(&f.pipeline.start, entities);
                for stage in &f.pipeline.stages {
                    self.pipeline_stage(stage, entities);
                }
            }
            HirStatement::Block(b) => self.statements(b, entities),
            HirStatement::Assert(a) => self.expr(&a.condition),
            HirStatement::Assume(a) => self.expr(&a.condition),
            HirStatement::Property(p) => {
                self.property(&p.property);
                if let Some(c) = &p.clock {
                    self.expr(c);
                }
                if let Some(d) = &p.disable {
                    self.expr(d);
                }
            }
            HirStatement::Cover(c) => self.property(&c.property),
            HirStatement::Let(l) => self.expr(&l.value),
            HirStatement::Return(r) => {
                if let Some(e) = r {
                    self.expr(e);
                }
            }
            HirStatement::Expression(e) => self.expr(e),
            HirStatement::For(f) => {
                self.range(&f.range);
                self.statements(&f.body, entities);
            }
            HirStatement::While(w) => {
                self.expr(&w.condition);
                self.statements(&w.body, entities);
            }
            HirStatement::GenerateFor(g) => {
                self.range(&g.range);
                self.generate_body(&g.body, entities);
            }
            HirStatement::GenerateIf(g) => {
                self.expr(&g.condition);
                self.generate_body(&g.then_body, entities);
                if let Some(e) = &g.else_body {
                    self.generate_body(e, entities);
                }
            }
            HirStatement::GenerateMatch(g) => {
                self.expr(&g.expr);
                for arm in &g.arms {
                    self.generate_body(&arm.body, entities);
                }
            }
            HirStatement::Barrier(_) => {}
        }
    }

    fn range(&mut self, r: &HirRange) {
        self.expr(&r.start);
        self.expr(&r.end);
        if let Some(step) = &r.step {
            self.expr(step);
        }
    }

    fn pipeline_stage(&mut self, stage: &HirPipelineStage, entities: Option<&Entities>) {
        match stage {
            HirPipelineStage::Expression(e) => self.expr(e),
            HirPipelineStage::Block(b) => self.statements(b, entities),
        }
    }

    pub fn generate_body(&mut self, body: &HirGenerateBody, entities: Option<&Entities>) {
        for s in &body.signals {
            self.signal_decl(s);
        }
        for v in &body.variables {
            if let Some(init) = &v.initial_value {
                self.expr(init);
            }
        }
        for c in &body.constants {
            self.expr(&c.value);
        }
        for inst in &body.instances {
            self.instance(inst, entities);
        }
        for eb in &body.event_blocks {
            self.event_block(eb, entities);
        }
        for a in &body.assignments {
            self.lvalue(&a.lhs);
            self.expr(&a.rhs);
        }
        self.statements(&body.generate_stmts, entities);
    }

    pub fn signal_decl(&mut self, s: &HirSignal) {
        if let Some(init) = &s.initial_value {
            self.expr(init);
        }
    }

    pub fn event_block(&mut self, eb: &HirEventBlock, entities: Option<&Entities>) {
        for t in &eb.triggers {
            match t.signal {
                HirEventSignal::Port(id) => {
                    self.reads.insert(Ref::Port(id));
                }
                HirEventSignal::Signal(id) => {
                    self.reads.insert(Ref::Signal(id));
                }
            }
        }
        self.statements(&eb.statements, entities);
    }

    /// An instance's generic arguments and connections. A connection to an
    /// output of the instantiated entity writes its expression's target;
    /// every other connection reads it. Without `entities`, or for an entity
    /// the design doesn't define, a connection counts as both.
    pub fn instance(&mut self, inst: &HirInstance, entities: Option<&Entities>) {
        for g in &inst.generic_args {
            self.expr(g);
        }
        for g in inst.named_generic_args.values() {
            self.expr(g);
        }
        let child = entities.and_then(|e| e.get(&inst.entity));
        for conn in &inst.connections {
            let direction = child.and_then(|c| {
                c.ports
                    .iter()
                    .find(|p| p.name == conn.port)
                    .map(|p| p.direction.clone())
            });
            let target = expression_target(&conn.expr);
            match (direction, target) {
                (Some(HirPortDirection::Output), Some(write)) => {
                    self.instance_writes.push(write);
                    self.target_indices(&conn.expr);
                }
                (Some(HirPortDirection::Input), _) | (Some(_), None) => self.expr(&conn.expr),
                (Some(HirPortDirection::Bidirectional | HirPortDirection::Protocol), Some(w))
                | (None, Some(w)) => {
                    self.expr(&conn.expr);
                    self.instance_writes.push(w);
                }
                (None, None) => self.expr(&conn.expr),
            }
        }
    }

    /// The index and range expressions of an expression used as a write
    /// target (`s[i]` reads `i`)
    fn target_indices(&mut self, e: &HirExpression) {
        match e {
            HirExpression::Index(base, index) => {
                self.target_indices(base);
                self.expr(index);
            }
            HirExpression::Range(base, high, low) => {
                self.target_indices(base);
                self.expr(high);
                self.expr(low);
            }
            HirExpression::FieldAccess { base, .. } => self.target_indices(base),
            _ => {}
        }
    }

    pub fn property(&mut self, p: &HirProperty) {
        match p {
            HirProperty::Expression(e) => self.expr(e),
            HirProperty::Sequence(s) => {
                for el in &s.elements {
                    self.sequence_element(el);
                }
            }
            HirProperty::Implication {
                antecedent,
                consequent,
            }
            | HirProperty::OverlappingImplication {
                antecedent,
                consequent,
            } => {
                self.property(antecedent);
                self.property(consequent);
            }
            HirProperty::And(a, b) | HirProperty::Or(a, b) => {
                self.property(a);
                self.property(b);
            }
            HirProperty::Not(a) | HirProperty::Always(a) | HirProperty::Eventually(a) => {
                self.property(a)
            }
            HirProperty::Until { left, right, .. } | HirProperty::Throughout { left, right } => {
                self.property(left);
                self.property(right);
            }
            HirProperty::Clocked {
                clock_edge,
                property,
            } => {
                self.clock_edge(clock_edge);
                self.property(property);
            }
        }
    }

    fn sequence_element(&mut self, el: &HirSequenceElement) {
        match el {
            HirSequenceElement::Expression(e) => self.expr(e),
            HirSequenceElement::Delay(_) | HirSequenceElement::DelayRange(_, _) => {}
            HirSequenceElement::Repetition(inner, _)
            | HirSequenceElement::RepetitionRange(inner, _, _)
            | HirSequenceElement::ConsecutiveRepetition(inner, _)
            | HirSequenceElement::ConsecutiveRepetitionRange(inner, _, _)
            | HirSequenceElement::GotoRepetition(inner, _)
            | HirSequenceElement::GotoRepetitionRange(inner, _, _) => self.sequence_element(inner),
            HirSequenceElement::Concatenation(items) => {
                for i in items {
                    self.sequence_element(i);
                }
            }
            HirSequenceElement::Intersection(a, b) | HirSequenceElement::Union(a, b) => {
                self.sequence_element(a);
                self.sequence_element(b);
            }
        }
    }

    pub fn clock_edge(&mut self, edge: &HirClockEdge) {
        match edge {
            HirClockEdge::Posedge(e) | HirClockEdge::Negedge(e) | HirClockEdge::Edge(e) => {
                self.expr(e)
            }
        }
    }

    /// Everything an implementation reads, writes through instances and
    /// calls. Functions declared in it are walked too, for the signals and
    /// ports they read and the functions they call (their own variables are
    /// a separate scope and are not added).
    pub fn implementation(
        &mut self,
        entity: &HirEntity,
        imp: &HirImplementation,
        entities: &Entities,
    ) {
        for a in &entity.assignments {
            self.lvalue(&a.lhs);
            self.expr(&a.rhs);
        }
        for s in &entity.signals {
            self.signal_decl(s);
        }
        for s in &imp.signals {
            self.signal_decl(s);
        }
        for v in &imp.variables {
            if let Some(init) = &v.initial_value {
                self.expr(init);
            }
        }
        for c in &imp.constants {
            self.expr(&c.value);
        }
        for f in &imp.functions {
            let mut inner = Uses::default();
            inner.statements(&f.body, Some(entities));
            self.calls.extend(inner.calls);
            self.reads.extend(
                inner
                    .reads
                    .into_iter()
                    .filter(|r| !matches!(r, Ref::Variable(_))),
            );
        }
        for eb in &imp.event_blocks {
            self.event_block(eb, Some(entities));
        }
        for a in &imp.assignments {
            self.lvalue(&a.lhs);
            self.expr(&a.rhs);
        }
        for inst in &imp.instances {
            self.instance(inst, Some(entities));
        }
        for cg in &imp.covergroups {
            if let Some(edge) = &cg.sampling_event {
                self.clock_edge(edge);
            }
            for cp in &cg.coverpoints {
                self.expr(&cp.expression);
            }
        }
        for fb in &imp.formal_blocks {
            for p in &fb.properties {
                self.property(&p.property);
                if let Some(edge) = &p.clock_domain {
                    self.clock_edge(edge);
                }
            }
            for a in &fb.assumptions {
                self.property(a);
            }
        }
        self.statements(&imp.statements, Some(entities));
    }
}

/// The value an expression names when it is used as a write target (an
/// output connection): `s`, `s[i]`, `s[7:4]`, `s.field`
pub fn expression_target(e: &HirExpression) -> Option<Write> {
    match e {
        HirExpression::Signal(id) => Some(Write {
            target: Ref::Signal(*id),
            whole: true,
        }),
        HirExpression::Port(id) => Some(Write {
            target: Ref::Port(*id),
            whole: true,
        }),
        HirExpression::Variable(id) => Some(Write {
            target: Ref::Variable(*id),
            whole: true,
        }),
        HirExpression::Index(base, _)
        | HirExpression::Range(base, _, _)
        | HirExpression::FieldAccess { base, .. } => expression_target(base).map(|w| Write {
            target: w.target,
            whole: false,
        }),
        _ => None,
    }
}

/// The value an assignment writes, and whether it writes all of it
pub fn lvalue_target(lv: &HirLValue) -> Write {
    match lv {
        HirLValue::Signal(id) => Write {
            target: Ref::Signal(*id),
            whole: true,
        },
        HirLValue::Variable(id) => Write {
            target: Ref::Variable(*id),
            whole: true,
        },
        HirLValue::Port(id) => Write {
            target: Ref::Port(*id),
            whole: true,
        },
        HirLValue::Index(base, _)
        | HirLValue::Range(base, _, _)
        | HirLValue::FieldAccess { base, .. } => Write {
            target: lvalue_target(base).target,
            whole: false,
        },
    }
}

/// Every assignment in `stmts`, nested ones included, with generate bodies'
/// assignments and the statements of their event blocks.
pub fn assignments<'a>(stmts: &'a [HirStatement], out: &mut Vec<&'a HirAssignment>) {
    for s in stmts {
        match s {
            HirStatement::Assignment(a) => out.push(a),
            HirStatement::If(i) => {
                assignments(&i.then_statements, out);
                if let Some(e) = &i.else_statements {
                    assignments(e, out);
                }
            }
            HirStatement::Match(m) => {
                for arm in &m.arms {
                    assignments(&arm.statements, out);
                }
            }
            HirStatement::Flow(f) => {
                for stage in std::iter::once(&f.pipeline.start).chain(&f.pipeline.stages) {
                    if let HirPipelineStage::Block(b) = stage {
                        assignments(b, out);
                    }
                }
            }
            HirStatement::Block(b) => assignments(b, out),
            HirStatement::For(f) => assignments(&f.body, out),
            HirStatement::While(w) => assignments(&w.body, out),
            HirStatement::GenerateFor(g) => generate_assignments(&g.body, out),
            HirStatement::GenerateIf(g) => {
                generate_assignments(&g.then_body, out);
                if let Some(e) = &g.else_body {
                    generate_assignments(e, out);
                }
            }
            HirStatement::GenerateMatch(g) => {
                for arm in &g.arms {
                    generate_assignments(&arm.body, out);
                }
            }
            HirStatement::Assert(_)
            | HirStatement::Assume(_)
            | HirStatement::Property(_)
            | HirStatement::Cover(_)
            | HirStatement::Let(_)
            | HirStatement::Return(_)
            | HirStatement::Expression(_)
            | HirStatement::Barrier(_) => {}
        }
    }
}

fn generate_assignments<'a>(body: &'a HirGenerateBody, out: &mut Vec<&'a HirAssignment>) {
    out.extend(body.assignments.iter());
    for eb in &body.event_blocks {
        assignments(&eb.statements, out);
    }
    assignments(&body.generate_stmts, out);
}

/// Every `let` in `stmts`, nested ones included
pub fn lets<'a>(stmts: &'a [HirStatement], out: &mut Vec<&'a HirLetStatement>) {
    for s in stmts {
        match s {
            HirStatement::Let(l) => {
                out.push(l);
                let_exprs(&l.value, out);
            }
            HirStatement::If(i) => {
                lets(&i.then_statements, out);
                if let Some(e) = &i.else_statements {
                    lets(e, out);
                }
            }
            HirStatement::Match(m) => {
                for arm in &m.arms {
                    lets(&arm.statements, out);
                }
            }
            HirStatement::Flow(f) => {
                for stage in std::iter::once(&f.pipeline.start).chain(&f.pipeline.stages) {
                    if let HirPipelineStage::Block(b) = stage {
                        lets(b, out);
                    }
                }
            }
            HirStatement::Block(b) => lets(b, out),
            HirStatement::For(f) => lets(&f.body, out),
            HirStatement::While(w) => lets(&w.body, out),
            HirStatement::Assignment(a) => let_exprs(&a.rhs, out),
            HirStatement::Return(Some(e)) | HirStatement::Expression(e) => let_exprs(e, out),
            HirStatement::GenerateFor(_)
            | HirStatement::GenerateIf(_)
            | HirStatement::GenerateMatch(_)
            | HirStatement::Assert(_)
            | HirStatement::Assume(_)
            | HirStatement::Property(_)
            | HirStatement::Cover(_)
            | HirStatement::Return(None)
            | HirStatement::Barrier(_) => {}
        }
    }
}

/// The `let`s inside block expressions (`{ let x = ...; x + 1 }`)
fn let_exprs<'a>(e: &'a HirExpression, out: &mut Vec<&'a HirLetStatement>) {
    if let HirExpression::Block { statements, .. } = e {
        lets(statements, out);
    }
}
