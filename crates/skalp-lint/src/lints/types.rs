//! `implicit_truncation`: an assignment that drops the high bits of a
//! wider value without saying so
//!
//! `y = a` with `y: bit[4]` and `a: bit[8]` builds and keeps `a[3:0]`. The
//! lint asks for the slice to be written out. It reports only widths it is
//! sure of: those of declared and inferred types, and of operators whose
//! result width doesn't depend on the target (`+`, `&`, comparisons,
//! concatenation, slices with constant bounds, casts, shifts). An unsized
//! literal, a product, a quotient or a generic width is never reported.

use crate::walk;
use crate::{Lint, LintContext, LintLevel, Span, Unit};
use skalp_frontend::hir::*;
use std::collections::HashMap;

pub static IMPLICIT_TRUNCATION: Lint = Lint {
    name: "implicit_truncation",
    description: "an assignment that silently drops the high bits of a wider value",
    default_level: LintLevel::Warn,
};

/// The width of a value of type `ty`, when it is a fixed number of bits
pub fn type_width(ty: &HirType) -> Option<u32> {
    match ty {
        HirType::Bit(w)
        | HirType::Logic(w)
        | HirType::Int(w)
        | HirType::Nat(w)
        | HirType::Ncl(w) => Some(*w),
        HirType::Bool | HirType::Clock(_) | HirType::Reset { .. } | HirType::Event => Some(1),
        HirType::Float16 => Some(16),
        HirType::Float32 => Some(32),
        HirType::Float64 => Some(64),
        // Composite, parametric and named types: the lint doesn't size them
        HirType::String
        | HirType::Stream(_)
        | HirType::Array(_, _)
        | HirType::Custom(_)
        | HirType::Struct(_)
        | HirType::Enum(_)
        | HirType::Union(_)
        | HirType::BitParam(_)
        | HirType::LogicParam(_)
        | HirType::IntParam(_)
        | HirType::NatParam(_)
        | HirType::NclParam(_)
        | HirType::BitExpr(_)
        | HirType::LogicExpr(_)
        | HirType::IntExpr(_)
        | HirType::NatExpr(_)
        | HirType::NclExpr(_)
        | HirType::ArrayExpr(_, _)
        | HirType::Vec2(_)
        | HirType::Vec3(_)
        | HirType::Vec4(_)
        | HirType::FpParametric { .. }
        | HirType::FixedParametric { .. }
        | HirType::IntParametric { .. }
        | HirType::VecParametric { .. }
        | HirType::Tuple(_) => None,
    }
}

/// The declared widths of what an implementation names
struct Widths<'a> {
    ports: HashMap<PortId, &'a HirType>,
    signals: HashMap<SignalId, &'a HirType>,
    variables: HashMap<VariableId, &'a HirType>,
    constants: HashMap<ConstantId, &'a HirType>,
    functions: HashMap<&'a str, &'a HirFunction>,
}

impl Widths<'_> {
    /// The width of `e`, when it is certain
    fn of(&self, e: &HirExpression) -> Option<u32> {
        match e {
            HirExpression::Port(id) => self.ports.get(id).and_then(|t| type_width(t)),
            HirExpression::Signal(id) => self.signals.get(id).and_then(|t| type_width(t)),
            HirExpression::Variable(id) => self.variables.get(id).and_then(|t| type_width(t)),
            HirExpression::Constant(id) => self.constants.get(id).and_then(|t| type_width(t)),
            HirExpression::Literal(HirLiteral::Boolean(_)) => Some(1),
            HirExpression::Literal(HirLiteral::BitVector(bits)) => Some(bits.len() as u32),
            // An unsized number takes the width it is assigned to
            HirExpression::Literal(_) => None,
            HirExpression::Binary(b) => {
                let (l, r) = (self.of(&b.left), self.of(&b.right));
                match b.op {
                    HirBinaryOp::Add
                    | HirBinaryOp::Sub
                    | HirBinaryOp::And
                    | HirBinaryOp::Or
                    | HirBinaryOp::Xor => Some(l?.max(r?)),
                    HirBinaryOp::WidenAdd => Some(l?.max(r?) + 1),
                    HirBinaryOp::Equal
                    | HirBinaryOp::NotEqual
                    | HirBinaryOp::Less
                    | HirBinaryOp::LessEqual
                    | HirBinaryOp::Greater
                    | HirBinaryOp::GreaterEqual
                    | HirBinaryOp::LogicalAnd
                    | HirBinaryOp::LogicalOr => Some(1),
                    HirBinaryOp::LeftShift => l,
                    // Shifting right by a constant clears the top bits
                    HirBinaryOp::RightShift => match constant(&b.right) {
                        Some(n) => Some(l?.saturating_sub(n.min(u32::MAX as u64) as u32).max(1)),
                        None => l,
                    },
                    // A product, quotient or remainder: how many bits the
                    // result needs depends on the values (`x / 128` fits
                    // in one bit of an 8-bit `x`)
                    HirBinaryOp::Mul | HirBinaryOp::Div | HirBinaryOp::Mod => None,
                }
            }
            HirExpression::Unary(u) => match u.op {
                HirUnaryOp::Not | HirUnaryOp::Negate | HirUnaryOp::BitwiseNot => {
                    self.of(&u.operand)
                }
                HirUnaryOp::AndReduce | HirUnaryOp::OrReduce | HirUnaryOp::XorReduce => Some(1),
            },
            HirExpression::Concat(items) => items.iter().map(|i| self.of(i)).sum(),
            HirExpression::Range(_, high, low) => {
                let (h, l) = (constant(high)?, constant(low)?);
                (h >= l).then(|| (h - l + 1) as u32)
            }
            HirExpression::Index(base, _) => match base.as_ref() {
                // A bit of a vector
                HirExpression::Port(_) | HirExpression::Signal(_) | HirExpression::Variable(_)
                    if self.of(base).is_some() =>
                {
                    Some(1)
                }
                _ => None,
            },
            HirExpression::Cast(c) => type_width(&c.target_type),
            HirExpression::Ternary {
                true_expr,
                false_expr,
                ..
            } => Some(self.of(true_expr)?.max(self.of(false_expr)?)),
            HirExpression::If(i) => Some(self.of(&i.then_expr)?.max(self.of(&i.else_expr)?)),
            HirExpression::Match(m) => {
                let mut w = 0;
                for arm in &m.arms {
                    w = w.max(self.of(&arm.expr)?);
                }
                (!m.arms.is_empty()).then_some(w)
            }
            HirExpression::Call(c) => {
                let f = self.functions.get(c.function.as_str())?;
                if !f.generics.is_empty() {
                    return None;
                }
                f.return_type.as_ref().and_then(type_width)
            }
            HirExpression::Block { result_expr, .. } => self.of(result_expr),
            HirExpression::GenericParam(_)
            | HirExpression::FieldAccess { .. }
            | HirExpression::EnumVariant { .. }
            | HirExpression::AssociatedConstant { .. }
            | HirExpression::ArrayRepeat { .. }
            | HirExpression::StructLiteral(_)
            | HirExpression::TupleLiteral(_)
            | HirExpression::ArrayLiteral(_) => None,
        }
    }

    /// The width an assignment writes, when it is certain
    fn of_target(&self, lv: &HirLValue) -> Option<u32> {
        match lv {
            HirLValue::Port(id) => self.ports.get(id).and_then(|t| type_width(t)),
            HirLValue::Signal(id) => self.signals.get(id).and_then(|t| type_width(t)),
            HirLValue::Variable(id) => self.variables.get(id).and_then(|t| type_width(t)),
            HirLValue::Range(_, high, low) => {
                let (h, l) = (constant(high)?, constant(low)?);
                (h >= l).then(|| (h - l + 1) as u32)
            }
            HirLValue::Index(_, _) | HirLValue::FieldAccess { .. } => None,
        }
    }

    fn target_name<'b>(&self, lv: &'b HirLValue, unit: &'b Unit) -> String {
        match lv {
            HirLValue::Port(id) => unit
                .entity
                .ports
                .iter()
                .find(|p| p.id == *id)
                .map(|p| p.name.clone()),
            HirLValue::Signal(id) => unit
                .entity
                .signals
                .iter()
                .chain(&unit.imp.signals)
                .find(|s| s.id == *id)
                .map(|s| s.name.clone()),
            HirLValue::Variable(id) => unit
                .imp
                .variables
                .iter()
                .find(|v| v.id == *id)
                .map(|v| v.name.clone()),
            HirLValue::Range(base, high, low) => constant(high)
                .zip(constant(low))
                .map(|(h, l)| format!("{}[{h}:{l}]", self.target_name(base, unit))),
            HirLValue::Index(base, _) | HirLValue::FieldAccess { base, .. } => {
                Some(self.target_name(base, unit))
            }
        }
        .unwrap_or_else(|| "?".to_string())
    }
}

/// The value of an integer literal
fn constant(e: &HirExpression) -> Option<u64> {
    match e {
        HirExpression::Literal(HirLiteral::Integer(v)) => Some(*v),
        _ => None,
    }
}

pub fn check(hir: &Hir, units: &[Unit], ctx: &mut LintContext) {
    let functions: HashMap<&str, &HirFunction> =
        hir.functions.iter().map(|f| (f.name.as_str(), f)).collect();
    for unit in units {
        check_unit(unit, &functions, ctx);
    }
}

fn check_unit(unit: &Unit, functions: &HashMap<&str, &HirFunction>, ctx: &mut LintContext) {
    let Unit { entity, imp } = unit;
    let mut assigns: Vec<&HirAssignment> = Vec::new();
    assigns.extend(entity.assignments.iter());
    assigns.extend(imp.assignments.iter());
    for eb in &imp.event_blocks {
        walk::assignments(&eb.statements, &mut assigns);
    }
    walk::assignments(&imp.statements, &mut assigns);

    let mut lets = Vec::new();
    for eb in &imp.event_blocks {
        walk::lets(&eb.statements, &mut lets);
    }
    walk::lets(&imp.statements, &mut lets);

    let mut widths = Widths {
        ports: entity.ports.iter().map(|p| (p.id, &p.port_type)).collect(),
        signals: entity
            .signals
            .iter()
            .chain(&imp.signals)
            .map(|s| (s.id, &s.signal_type))
            .collect(),
        variables: imp.variables.iter().map(|v| (v.id, &v.var_type)).collect(),
        constants: imp
            .constants
            .iter()
            .map(|c| (c.id, &c.const_type))
            .collect(),
        functions: functions.clone(),
    };
    for l in &lets {
        widths.variables.entry(l.id).or_insert(&l.var_type);
    }

    let mut found: Vec<(String, u32, u32)> = Vec::new();
    for a in assigns {
        if let (Some(target), Some(value)) = (widths.of_target(&a.lhs), widths.of(&a.rhs)) {
            if value > target {
                found.push((widths.target_name(&a.lhs, unit), value, target));
            }
        }
    }
    for l in &lets {
        if let (Some(target), Some(value)) = (type_width(&l.var_type), widths.of(&l.value)) {
            if value > target {
                found.push((l.name.clone(), value, target));
            }
        }
    }
    for (name, value, target) in found {
        ctx.emit_lint_with_suggestion(
            &IMPLICIT_TRUNCATION,
            entity.span.as_ref().and_then(Span::from_source),
            format!(
                "assigning a {value}-bit value to `{name}` ({target} bits) in `{}` drops its top {} bit(s)",
                entity.name,
                value - target
            ),
            format!(
                "select the bits you mean explicitly (`value[{}:0]`), or widen `{name}`",
                target - 1
            ),
        );
    }
}
