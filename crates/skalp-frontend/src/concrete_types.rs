//! Concrete widths for parametric types outside generics.
//!
//! Named scalar types (`distinct fp32 = bit[32]`, type aliases) become the
//! type they name.
//!
//! `fp<IEEE754_32>`, `fixed<16, 8, true>` and `int<W, S>` written in a
//! non-generic entity name their parameters through constants. Monomorphization
//! turns them into plain bit types inside the specializations it makes, but
//! leaves them as written everywhere else. A backend that only needs widths
//! (the HIR SystemVerilog emitter) resolves them here, on a copy of the HIR:
//! `fp<F>` becomes `bit[F.total_bits]`, `fixed<W, _, true>` becomes `int[W]`.
//! A type whose parameters do not evaluate (a generic's own) is left as is.

use crate::const_eval::{ConstEvaluator, ConstValue};
use crate::hir::*;

/// Resolve the parametric types of every non-generic entity and its
/// implementation, and of the design's functions
pub fn concretize_parametric_types(hir: &mut Hir) {
    let mut eval = ConstEvaluator::new();
    for imp in hir
        .implementations
        .iter()
        .filter(|i| i.entity == EntityId::GLOBAL_IMPL)
    {
        eval.register_constants(&imp.constants);
    }
    // `distinct fp32 = bit[32]` and type aliases name a scalar type
    let named: std::collections::HashMap<String, HirType> = hir
        .distinct_types
        .iter()
        .filter(|d| d.generics.is_empty())
        .map(|d| (d.name.clone(), d.base_type.clone()))
        .chain(
            hir.type_aliases
                .iter()
                .filter(|a| a.generics.is_empty())
                .map(|a| (a.name.clone(), a.target_type.clone())),
        )
        .collect();
    let mut resolve = |ty: &mut HirType| *ty = concrete(&unname(ty, &named, 0), &mut eval);

    let generic: std::collections::HashSet<EntityId> = hir
        .entities
        .iter()
        .filter(|e| !e.generics.is_empty())
        .map(|e| e.id)
        .collect();
    for entity in hir.entities.iter_mut().filter(|e| e.generics.is_empty()) {
        for port in &mut entity.ports {
            resolve(&mut port.port_type);
        }
        for signal in &mut entity.signals {
            resolve(&mut signal.signal_type);
        }
    }
    for imp in hir
        .implementations
        .iter_mut()
        .filter(|i| !generic.contains(&i.entity))
    {
        for s in &mut imp.signals {
            resolve(&mut s.signal_type);
        }
        for v in &mut imp.variables {
            resolve(&mut v.var_type);
        }
        for c in &mut imp.constants {
            resolve(&mut c.const_type);
        }
        for f in imp.functions.iter_mut().filter(|f| f.generics.is_empty()) {
            function_types(f, &mut resolve);
        }
        for a in &mut imp.assignments {
            expr_types(&mut a.rhs, &mut resolve);
        }
        for b in &mut imp.event_blocks {
            statement_types(&mut b.statements, &mut resolve);
        }
        for inst in &mut imp.instances {
            for c in &mut inst.connections {
                expr_types(&mut c.expr, &mut resolve);
            }
        }
        statement_types(&mut imp.statements, &mut resolve);
        for s in &mut imp.signals {
            if let Some(init) = &mut s.initial_value {
                expr_types(init, &mut resolve);
            }
        }
    }
    for f in hir.functions.iter_mut().filter(|f| f.generics.is_empty()) {
        function_types(f, &mut resolve);
    }
}

/// `ty` with a named scalar type (a distinct type or alias of a bit,
/// int or float type) replaced by what it names
fn unname(
    ty: &HirType,
    named: &std::collections::HashMap<String, HirType>,
    depth: usize,
) -> HirType {
    match ty {
        HirType::Custom(name) if depth < 16 => match named.get(name) {
            Some(base) if is_scalar(base) || matches!(base, HirType::Custom(_)) => {
                unname(base, named, depth + 1)
            }
            _ => ty.clone(),
        },
        HirType::Array(inner, n) => HirType::Array(Box::new(unname(inner, named, depth)), *n),
        HirType::ArrayExpr(inner, n) => {
            HirType::ArrayExpr(Box::new(unname(inner, named, depth)), n.clone())
        }
        _ => ty.clone(),
    }
}

fn is_scalar(ty: &HirType) -> bool {
    matches!(
        ty,
        HirType::Bit(_)
            | HirType::Logic(_)
            | HirType::Int(_)
            | HirType::Nat(_)
            | HirType::Bool
            | HirType::Float16
            | HirType::Float32
            | HirType::Float64
            | HirType::FpParametric { .. }
            | HirType::FixedParametric { .. }
            | HirType::IntParametric { .. }
    )
}

/// `ty` with its parametric parts evaluated, where they evaluate
fn concrete(ty: &HirType, eval: &mut ConstEvaluator) -> HirType {
    let nat = |e: &HirExpression, eval: &mut ConstEvaluator| match eval.eval(e) {
        Ok(v) => v.as_nat().map(|n| n as u32),
        Err(_) => None,
    };
    match ty {
        HirType::FpParametric { format } => match eval.eval(format) {
            Ok(ConstValue::FloatFormat(fmt)) => HirType::Bit(fmt.total_bits as u32),
            Ok(v) => v
                .as_nat()
                .map(|n| HirType::Bit(n as u32))
                .unwrap_or_else(|| ty.clone()),
            Err(_) => ty.clone(),
        },
        HirType::FixedParametric { width, signed, .. } => {
            match (
                nat(width, eval),
                eval.eval(signed).ok().and_then(|s| s.as_bool()),
            ) {
                (Some(w), Some(true)) => HirType::Int(w),
                (Some(w), Some(false)) => HirType::Bit(w),
                _ => ty.clone(),
            }
        }
        HirType::IntParametric { width, signed } => {
            match (
                nat(width, eval),
                eval.eval(signed).ok().and_then(|s| s.as_bool()),
            ) {
                (Some(w), Some(true)) => HirType::Int(w),
                (Some(w), Some(false)) => HirType::Bit(w),
                _ => ty.clone(),
            }
        }
        HirType::Array(inner, n) => HirType::Array(Box::new(concrete(inner, eval)), *n),
        HirType::ArrayExpr(inner, n) => {
            HirType::ArrayExpr(Box::new(concrete(inner, eval)), n.clone())
        }
        _ => ty.clone(),
    }
}

fn function_types(f: &mut HirFunction, resolve: &mut dyn FnMut(&mut HirType)) {
    for p in &mut f.params {
        resolve(&mut p.param_type);
    }
    if let Some(r) = &mut f.return_type {
        resolve(r);
    }
    statement_types(&mut f.body, resolve);
}

fn statement_types(statements: &mut [HirStatement], resolve: &mut dyn FnMut(&mut HirType)) {
    for s in statements {
        match s {
            HirStatement::Assignment(a) => expr_types(&mut a.rhs, resolve),
            HirStatement::Let(l) => {
                resolve(&mut l.var_type);
                expr_types(&mut l.value, resolve);
            }
            HirStatement::Expression(e) => expr_types(e, resolve),
            HirStatement::Return(Some(e)) => expr_types(e, resolve),
            HirStatement::Block(b) => statement_types(b, resolve),
            HirStatement::If(i) => {
                expr_types(&mut i.condition, resolve);
                statement_types(&mut i.then_statements, resolve);
                if let Some(e) = &mut i.else_statements {
                    statement_types(e, resolve);
                }
            }
            HirStatement::Match(m) => {
                expr_types(&mut m.expr, resolve);
                for arm in &mut m.arms {
                    if let Some(g) = &mut arm.guard {
                        expr_types(g, resolve);
                    }
                    statement_types(&mut arm.statements, resolve);
                }
            }
            HirStatement::For(l) => statement_types(&mut l.body, resolve),
            HirStatement::While(w) => {
                expr_types(&mut w.condition, resolve);
                statement_types(&mut w.body, resolve);
            }
            _ => {}
        }
    }
}

fn expr_types(expr: &mut HirExpression, resolve: &mut dyn FnMut(&mut HirType)) {
    match expr {
        HirExpression::Cast(c) => {
            resolve(&mut c.target_type);
            expr_types(&mut c.expr, resolve);
        }
        HirExpression::Binary(b) => {
            expr_types(&mut b.left, resolve);
            expr_types(&mut b.right, resolve);
        }
        HirExpression::Unary(u) => expr_types(&mut u.operand, resolve),
        HirExpression::Call(c) => c.args.iter_mut().for_each(|a| expr_types(a, resolve)),
        HirExpression::Index(a, b) => {
            expr_types(a, resolve);
            expr_types(b, resolve);
        }
        HirExpression::Range(a, b, c) => {
            expr_types(a, resolve);
            expr_types(b, resolve);
            expr_types(c, resolve);
        }
        HirExpression::FieldAccess { base, .. } => expr_types(base, resolve),
        HirExpression::Concat(v)
        | HirExpression::TupleLiteral(v)
        | HirExpression::ArrayLiteral(v) => v.iter_mut().for_each(|e| expr_types(e, resolve)),
        HirExpression::Ternary {
            condition,
            true_expr,
            false_expr,
        } => {
            expr_types(condition, resolve);
            expr_types(true_expr, resolve);
            expr_types(false_expr, resolve);
        }
        HirExpression::ArrayRepeat { value, count } => {
            expr_types(value, resolve);
            expr_types(count, resolve);
        }
        HirExpression::If(i) => {
            expr_types(&mut i.condition, resolve);
            expr_types(&mut i.then_expr, resolve);
            expr_types(&mut i.else_expr, resolve);
        }
        HirExpression::Match(m) => {
            expr_types(&mut m.expr, resolve);
            for arm in &mut m.arms {
                if let Some(g) = &mut arm.guard {
                    expr_types(g, resolve);
                }
                expr_types(&mut arm.expr, resolve);
            }
        }
        HirExpression::Block {
            statements,
            result_expr,
        } => {
            statement_types(statements, resolve);
            expr_types(result_expr, resolve);
        }
        HirExpression::StructLiteral(s) => {
            for field in &mut s.fields {
                expr_types(&mut field.value, resolve);
            }
        }
        _ => {}
    }
}
