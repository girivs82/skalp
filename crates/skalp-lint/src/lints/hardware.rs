//! `deep_combinational`: long chains of logic between registers
//!
//! The depth of a value is the number of operators on the longest path
//! from a register or input to it, following continuous assignments and
//! `let`s through the implementation (a register starts a new path). Each
//! binary and unary operator, conditional and `match` counts as one level;
//! wiring (concatenation, constant slices, casts) counts as none. The lint
//! reports the ends of paths: outputs and register inputs deeper than
//! [`MAX_COMBINATIONAL_DEPTH`].

use crate::walk::{self, Ref};
use crate::{Lint, LintContext, LintLevel, Span, Unit};
use skalp_frontend::hir::*;
use std::collections::{HashMap, HashSet};

pub static DEEP_COMBINATIONAL: Lint = Lint {
    name: "deep_combinational",
    description: "an output or register input reached through more levels of logic than \
                  one clock period usually allows",
    default_level: LintLevel::Warn,
};

/// Levels of logic beyond which a path is reported
pub const MAX_COMBINATIONAL_DEPTH: usize = 32;

pub fn check(_hir: &Hir, units: &[Unit], ctx: &mut LintContext) {
    for unit in units {
        check_unit(unit, ctx);
    }
}

/// Depths of the values of one implementation
struct Depths<'a> {
    /// What each combinationally driven value is computed from
    drivers: HashMap<Ref, &'a HirExpression>,
    memo: HashMap<Ref, usize>,
    /// Values being computed: a combinational loop stops here
    active: HashSet<Ref>,
}

impl<'a> Depths<'a> {
    fn of_ref(&mut self, r: Ref) -> usize {
        if let Some(d) = self.memo.get(&r) {
            return *d;
        }
        let Some(expr) = self.drivers.get(&r).copied() else {
            // An input, a register or a value this lint doesn't follow
            return 0;
        };
        if !self.active.insert(r) {
            return 0;
        }
        let d = self.of(expr);
        self.active.remove(&r);
        self.memo.insert(r, d);
        d
    }

    fn of(&mut self, e: &'a HirExpression) -> usize {
        match e {
            HirExpression::Literal(_)
            | HirExpression::Constant(_)
            | HirExpression::GenericParam(_)
            | HirExpression::EnumVariant { .. }
            | HirExpression::AssociatedConstant { .. } => 0,
            HirExpression::Signal(id) => self.of_ref(Ref::Signal(*id)),
            HirExpression::Port(id) => self.of_ref(Ref::Port(*id)),
            HirExpression::Variable(id) => self.of_ref(Ref::Variable(*id)),
            HirExpression::Binary(b) => 1 + self.of(&b.left).max(self.of(&b.right)),
            HirExpression::Unary(u) => 1 + self.of(&u.operand),
            HirExpression::Ternary {
                condition,
                true_expr,
                false_expr,
            } => {
                1 + self
                    .of(condition)
                    .max(self.of(true_expr))
                    .max(self.of(false_expr))
            }
            HirExpression::If(i) => {
                1 + self
                    .of(&i.condition)
                    .max(self.of(&i.then_expr))
                    .max(self.of(&i.else_expr))
            }
            HirExpression::Match(m) => {
                let mut d = self.of(&m.expr);
                for arm in &m.arms {
                    if let Some(g) = &arm.guard {
                        d = d.max(self.of(g));
                    }
                    d = d.max(self.of(&arm.expr));
                }
                1 + d
            }
            // A variable index selects through a multiplexer
            HirExpression::Index(base, index) => {
                let b = self.of(base);
                match index.as_ref() {
                    HirExpression::Literal(_) => b,
                    _ => 1 + b.max(self.of(index)),
                }
            }
            HirExpression::Range(base, high, low) => {
                self.of(base).max(self.of(high)).max(self.of(low))
            }
            HirExpression::FieldAccess { base, .. } => self.of(base),
            HirExpression::Cast(c) => self.of(&c.expr),
            HirExpression::ArrayRepeat { value, .. } => self.of(value),
            HirExpression::Concat(items)
            | HirExpression::TupleLiteral(items)
            | HirExpression::ArrayLiteral(items) => {
                items.iter().map(|i| self.of(i)).max().unwrap_or(0)
            }
            HirExpression::StructLiteral(s) => s
                .fields
                .iter()
                .map(|f| self.of(&f.value))
                .max()
                .unwrap_or(0),
            // The logic inside a function isn't counted, only its arguments'
            HirExpression::Call(c) => c.args.iter().map(|a| self.of(a)).max().unwrap_or(0),
            HirExpression::Block { result_expr, .. } => self.of(result_expr),
        }
    }
}

fn check_unit(unit: &Unit, ctx: &mut LintContext) {
    let Unit { entity, imp } = unit;
    let mut depths = Depths {
        drivers: HashMap::new(),
        memo: HashMap::new(),
        active: HashSet::new(),
    };
    for a in entity.assignments.iter().chain(&imp.assignments) {
        let w = walk::lvalue_target(&a.lhs);
        if w.whole {
            depths.drivers.insert(w.target, &a.rhs);
        }
    }

    let name_of = |r: Ref| -> String {
        match r {
            Ref::Port(id) => entity
                .ports
                .iter()
                .find(|p| p.id == id)
                .map(|p| p.name.clone()),
            Ref::Signal(id) => entity
                .signals
                .iter()
                .chain(&imp.signals)
                .find(|s| s.id == id)
                .map(|s| s.name.clone()),
            Ref::Variable(id) => imp
                .variables
                .iter()
                .find(|v| v.id == id)
                .map(|v| v.name.clone()),
        }
        .unwrap_or_else(|| "?".to_string())
    };

    let mut deep: Vec<(String, usize, &'static str)> = Vec::new();
    // Outputs
    for port in &entity.ports {
        if matches!(port.direction, HirPortDirection::Output) {
            let d = depths.of_ref(Ref::Port(port.id));
            if d > MAX_COMBINATIONAL_DEPTH {
                deep.push((port.name.clone(), d, "output"));
            }
        }
    }
    // Register inputs: the deepest value each clocked block stores in a
    // register
    let mut registers: HashMap<Ref, usize> = HashMap::new();
    for eb in &imp.event_blocks {
        let mut assigns = Vec::new();
        walk::assignments(&eb.statements, &mut assigns);
        for a in assigns {
            let d = depths.of(&a.rhs);
            let target = walk::lvalue_target(&a.lhs).target;
            let e = registers.entry(target).or_insert(0);
            *e = (*e).max(d);
        }
    }
    let mut registers: Vec<_> = registers.into_iter().collect();
    registers.sort_by_key(|(r, _)| format!("{r:?}"));
    for (r, d) in registers {
        if d > MAX_COMBINATIONAL_DEPTH {
            deep.push((name_of(r), d, "register"));
        }
    }

    for (name, d, kind) in deep {
        ctx.emit_lint_with_suggestion(
            &DEEP_COMBINATIONAL,
            entity.span.as_ref().and_then(Span::from_source),
            format!(
                "{kind} `{name}` in `{}` is computed through {d} levels of logic \
                 (more than {MAX_COMBINATIONAL_DEPTH})",
                entity.name
            ),
            "add pipeline registers on the path (`#[pipeline]`), or split the computation \
             across cycles"
                .to_string(),
        );
    }
}
