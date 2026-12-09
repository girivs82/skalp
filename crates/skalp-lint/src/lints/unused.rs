//! Unused and undriven declarations
//!
//! - `unused_signal`, `unused_variable`, `unused_input`: declared, never read
//! - `undriven_signal`: read, but nothing writes it and it has no initial
//!   value, so it reads as a constant
//! - `unused_function`, `unused_parameter`: never called, never read (a
//!   file with no implementation is a library, and its functions are not
//!   reported unused)

use crate::walk::{self, Entities, Ref, Uses};
use crate::{Lint, LintContext, LintLevel, LintOptions, Span, Unit};
use skalp_frontend::hir::*;
use skalp_frontend::SourceSpan;
use std::collections::HashSet;

pub static UNUSED_SIGNAL: Lint = Lint {
    name: "unused_signal",
    description: "a signal that is never read",
    default_level: LintLevel::Warn,
};

pub static UNUSED_VARIABLE: Lint = Lint {
    name: "unused_variable",
    description: "a `let` binding that is never read",
    default_level: LintLevel::Warn,
};

pub static UNUSED_INPUT: Lint = Lint {
    name: "unused_input",
    description: "an input port the implementation never reads",
    default_level: LintLevel::Warn,
};

pub static UNDRIVEN_SIGNAL: Lint = Lint {
    name: "undriven_signal",
    description: "a signal that is read but never written and has no initial value",
    default_level: LintLevel::Warn,
};

pub static UNUSED_FUNCTION: Lint = Lint {
    name: "unused_function",
    description: "a function nothing calls",
    default_level: LintLevel::Warn,
};

pub static UNUSED_PARAMETER: Lint = Lint {
    name: "unused_parameter",
    description: "a function parameter the body never reads",
    default_level: LintLevel::Warn,
};

/// Whether a name is exempt from the unused lints: a leading `_` says the
/// author means it, and `__` marks a name the compiler made up
pub(crate) fn exempt(name: &str) -> bool {
    name.starts_with('_') || name.contains("__")
}

fn span(s: Option<&SourceSpan>) -> Option<Span> {
    s.and_then(Span::from_source)
}

pub fn check(hir: &Hir, units: &[Unit], options: &LintOptions, ctx: &mut LintContext) {
    let entities: Entities = hir.entities.iter().map(|e| (e.id, e)).collect();
    for unit in units {
        check_unit(unit, &entities, ctx);
    }
    check_functions(hir, &entities, options, ctx);
}

fn check_unit(unit: &Unit, entities: &Entities, ctx: &mut LintContext) {
    let Unit { entity, imp } = unit;
    let mut uses = Uses::default();
    uses.implementation(entity, imp, entities);

    // Writes: assignments anywhere in the implementation, and instance
    // outputs
    let mut written: HashSet<Ref> = uses.instance_writes.iter().map(|w| w.target).collect();
    let mut all_assignments: Vec<&HirAssignment> = Vec::new();
    all_assignments.extend(entity.assignments.iter());
    all_assignments.extend(imp.assignments.iter());
    for eb in &imp.event_blocks {
        walk::assignments(&eb.statements, &mut all_assignments);
    }
    walk::assignments(&imp.statements, &mut all_assignments);
    for a in all_assignments {
        written.insert(walk::lvalue_target(&a.lhs).target);
    }

    let entity_span = entity.span.as_ref();
    let where_ = |name: &str| format!("`{}` in `{}`", name, entity.name);

    // Signals
    for signal in entity.signals.iter().chain(imp.signals.iter()) {
        if exempt(&signal.name) {
            continue;
        }
        let r = Ref::Signal(signal.id);
        let read = uses.reads.contains(&r);
        let driven = written.contains(&r) || signal.initial_value.is_some();
        let s = span(signal.span.as_ref().or(entity_span));
        if !read {
            // A signal kept for a debugger or a breakpoint is read by the
            // tool, not the design
            if signal.trace_config.is_some() || signal.breakpoint_config.is_some() {
                continue;
            }
            let what = if driven {
                "is never read"
            } else {
                "is never used"
            };
            ctx.emit_lint_with_suggestion(
                &UNUSED_SIGNAL,
                s,
                format!("signal {} {what}", where_(&signal.name)),
                format!(
                    "remove it, or name it `_{}` if it is kept on purpose",
                    signal.name
                ),
            );
        } else if !driven {
            ctx.emit_lint_with_suggestion(
                &UNDRIVEN_SIGNAL,
                s,
                format!(
                    "signal {} is read but never written, so it reads as 0",
                    where_(&signal.name)
                ),
                "assign it, or give it an initial value if it is a constant".to_string(),
            );
        }
    }

    // Variables: the implementation's, and the `let`s of its blocks
    let mut variables: Vec<(VariableId, &str, Option<&SourceSpan>)> = imp
        .variables
        .iter()
        .map(|v| (v.id, v.name.as_str(), v.span.as_ref()))
        .collect();
    let mut lets = Vec::new();
    for eb in &imp.event_blocks {
        walk::lets(&eb.statements, &mut lets);
    }
    walk::lets(&imp.statements, &mut lets);
    let declared: HashSet<VariableId> = variables.iter().map(|v| v.0).collect();
    for l in lets {
        if !declared.contains(&l.id) && !l.is_placeholder {
            variables.push((l.id, l.name.as_str(), None));
        }
    }
    let mut reported = HashSet::new();
    for (id, name, decl_span) in variables {
        if exempt(name) || uses.reads.contains(&Ref::Variable(id)) || !reported.insert(id) {
            continue;
        }
        ctx.emit_lint_with_suggestion(
            &UNUSED_VARIABLE,
            span(decl_span.or(entity_span)),
            format!("variable {} is never read", where_(name)),
            format!("remove it, or name it `_{name}` if it is kept on purpose"),
        );
    }

    // Inputs. An entity with no logic of its own (a vendor primitive, a
    // black box) reads its inputs where this lint can't see.
    if entity.vendor_ip_config.is_some() || entity.compiled_ip_config.is_some() {
        return;
    }
    for port in &entity.ports {
        if !matches!(port.direction, HirPortDirection::Input) || exempt(&port.name) {
            continue;
        }
        // Every async entity has the NCL handshake; one with no stages of
        // its own leaves the request to the boundary logic
        if entity.is_async && port.name == "ncl_req" {
            continue;
        }
        if !uses.reads.contains(&Ref::Port(port.id)) {
            ctx.emit_lint_with_suggestion(
                &UNUSED_INPUT,
                span(entity_span),
                format!("input {} is never read", where_(&port.name)),
                format!(
                    "remove the port, or name it `_{}` if the interface needs it",
                    port.name
                ),
            );
        }
    }
}

fn check_functions(hir: &Hir, entities: &Entities, options: &LintOptions, ctx: &mut LintContext) {
    // Every call in the design, wherever it is
    let mut uses = Uses::default();
    for imp in &hir.implementations {
        if let Some(entity) = entities.get(&imp.entity) {
            uses.implementation(entity, imp, entities);
        }
    }
    for f in &hir.functions {
        uses.statements(&f.body, Some(entities));
    }
    for t in &hir.trait_implementations {
        for m in &t.method_implementations {
            uses.statements(&m.body, Some(entities));
        }
    }
    for t in &hir.trait_definitions {
        for m in &t.methods {
            if let Some(body) = &m.default_implementation {
                uses.statements(body, Some(entities));
            }
        }
    }
    let called: HashSet<&str> = uses
        .calls
        .iter()
        .map(|c| c.rsplit("::").next().unwrap_or(c))
        .collect();

    // A file with no implementation of its own is a library: its functions
    // are there for the designs that import it
    let is_library = !hir.implementations.iter().any(|imp| {
        entities
            .get(&imp.entity)
            .is_some_and(|e| options.includes(e.span.as_ref()))
    });

    let functions = hir
        .functions
        .iter()
        .chain(hir.implementations.iter().flat_map(|i| i.functions.iter()));
    for f in functions {
        if !options.includes(f.span.as_ref()) {
            continue;
        }
        let s = span(f.span.as_ref());
        if !is_library && !exempt(&f.name) && f.name != "main" && !called.contains(f.name.as_str())
        {
            ctx.emit_lint_with_suggestion(
                &UNUSED_FUNCTION,
                s.clone(),
                format!("function `{}` is never called", f.name),
                format!(
                    "remove it, or name it `_{}` if it is kept on purpose",
                    f.name
                ),
            );
        }
        let mut body = Uses::default();
        body.statements(&f.body, Some(entities));
        for p in &f.params {
            if !exempt(&p.name) && !body.names.contains(&p.name) {
                ctx.emit_lint_with_suggestion(
                    &UNUSED_PARAMETER,
                    s.clone(),
                    format!(
                        "parameter `{}` of function `{}` is never read",
                        p.name, f.name
                    ),
                    format!("remove it, or name it `_{}`", p.name),
                );
            }
        }
    }
}
