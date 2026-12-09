//! Visiting every expression of HIR statements and expressions

use skalp_frontend::hir::*;

/// Call `f` on `e` and every expression inside it
pub(crate) fn visit_expr<'a>(e: &'a HirExpression, f: &mut dyn FnMut(&'a HirExpression)) {
    f(e);
    match e {
        HirExpression::Literal(_)
        | HirExpression::Signal(_)
        | HirExpression::Port(_)
        | HirExpression::Variable(_)
        | HirExpression::Constant(_)
        | HirExpression::GenericParam(_)
        | HirExpression::EnumVariant { .. }
        | HirExpression::AssociatedConstant { .. } => {}
        HirExpression::Binary(b) => {
            visit_expr(&b.left, f);
            visit_expr(&b.right, f);
        }
        HirExpression::Unary(u) => visit_expr(&u.operand, f),
        HirExpression::Call(c) => {
            for a in &c.args {
                visit_expr(a, f);
            }
        }
        HirExpression::Index(b, i) => {
            visit_expr(b, f);
            visit_expr(i, f);
        }
        HirExpression::Range(b, h, l) => {
            visit_expr(b, f);
            visit_expr(h, f);
            visit_expr(l, f);
        }
        HirExpression::FieldAccess { base, .. } => visit_expr(base, f),
        HirExpression::ArrayRepeat { value, count } => {
            visit_expr(value, f);
            visit_expr(count, f);
        }
        HirExpression::Concat(es)
        | HirExpression::TupleLiteral(es)
        | HirExpression::ArrayLiteral(es) => {
            for x in es {
                visit_expr(x, f);
            }
        }
        HirExpression::Ternary {
            condition,
            true_expr,
            false_expr,
        } => {
            visit_expr(condition, f);
            visit_expr(true_expr, f);
            visit_expr(false_expr, f);
        }
        HirExpression::StructLiteral(s) => {
            for field in &s.fields {
                visit_expr(&field.value, f);
            }
        }
        HirExpression::If(i) => {
            visit_expr(&i.condition, f);
            visit_expr(&i.then_expr, f);
            visit_expr(&i.else_expr, f);
        }
        HirExpression::Match(m) => {
            visit_expr(&m.expr, f);
            for arm in &m.arms {
                if let Some(g) = &arm.guard {
                    visit_expr(g, f);
                }
                visit_expr(&arm.expr, f);
            }
        }
        HirExpression::Cast(c) => visit_expr(&c.expr, f),
        HirExpression::Block {
            statements,
            result_expr,
        } => {
            visit_stmts(statements, f);
            visit_expr(result_expr, f);
        }
    }
}

fn visit_lvalue<'a>(l: &'a HirLValue, f: &mut dyn FnMut(&'a HirExpression)) {
    match l {
        HirLValue::Signal(_) | HirLValue::Variable(_) | HirLValue::Port(_) => {}
        HirLValue::Index(b, i) => {
            visit_lvalue(b, f);
            visit_expr(i, f);
        }
        HirLValue::Range(b, h, lo) => {
            visit_lvalue(b, f);
            visit_expr(h, f);
            visit_expr(lo, f);
        }
        HirLValue::FieldAccess { base, .. } => visit_lvalue(base, f),
    }
}

/// Call `f` on every expression in `stmts`, nested ones included
pub(crate) fn visit_stmts<'a>(stmts: &'a [HirStatement], f: &mut dyn FnMut(&'a HirExpression)) {
    for s in stmts {
        match s {
            HirStatement::Assignment(a) => {
                visit_lvalue(&a.lhs, f);
                visit_expr(&a.rhs, f);
            }
            HirStatement::If(i) => {
                visit_expr(&i.condition, f);
                visit_stmts(&i.then_statements, f);
                if let Some(e) = &i.else_statements {
                    visit_stmts(e, f);
                }
            }
            HirStatement::Match(m) => {
                visit_expr(&m.expr, f);
                for arm in &m.arms {
                    if let Some(g) = &arm.guard {
                        visit_expr(g, f);
                    }
                    visit_stmts(&arm.statements, f);
                }
            }
            HirStatement::Block(b) => visit_stmts(b, f),
            HirStatement::Assert(a) => visit_expr(&a.condition, f),
            HirStatement::Assume(a) => visit_expr(&a.condition, f),
            HirStatement::Cover(c) => visit_expr(&c.condition, f),
            HirStatement::Let(l) => visit_expr(&l.value, f),
            HirStatement::Return(Some(e)) | HirStatement::Expression(e) => visit_expr(e, f),
            HirStatement::Return(None) => {}
            HirStatement::For(fs) => {
                visit_expr(&fs.range.start, f);
                visit_expr(&fs.range.end, f);
                visit_stmts(&fs.body, f);
            }
            HirStatement::While(w) => {
                visit_expr(&w.condition, f);
                visit_stmts(&w.body, f);
            }
            HirStatement::Flow(_)
            | HirStatement::GenerateFor(_)
            | HirStatement::GenerateIf(_)
            | HirStatement::GenerateMatch(_)
            | HirStatement::Barrier(_) => {}
        }
    }
}

/// Call `f` on every expression of an implementation that describes
/// hardware: signal values, assignments, instance connections and event
/// blocks
pub(crate) fn visit_implementation<'a>(
    entity: &'a HirEntity,
    imp: &'a HirImplementation,
    f: &mut dyn FnMut(&'a HirExpression),
) {
    for s in entity.signals.iter().chain(imp.signals.iter()) {
        if let Some(init) = &s.initial_value {
            visit_expr(init, f);
        }
    }
    for a in entity.assignments.iter().chain(imp.assignments.iter()) {
        visit_lvalue(&a.lhs, f);
        visit_expr(&a.rhs, f);
    }
    for k in &imp.constants {
        visit_expr(&k.value, f);
    }
    for inst in &imp.instances {
        for c in &inst.connections {
            visit_expr(&c.expr, f);
        }
    }
    for eb in &imp.event_blocks {
        visit_stmts(&eb.statements, f);
    }
    visit_stmts(&imp.statements, f);
}
