//! `multiple_drivers`: a signal or output driven from more than one place
//!
//! A value has one driver: one continuous assignment, one clocked block,
//! one combinational block or one instance output. The compiler keeps only
//! one of two continuous assignments to the same output (`y = a` then
//! `y = b` builds and drops one), and a signal assigned both continuously
//! and in a clocked block has no meaning in hardware.
//!
//! Writes to different bits of a value from different places are allowed
//! (`y[3:0] = a` and `y[7:4] = b`). Two places conflict when at least one
//! writes the whole value, or when one is clocked and the other is not.

use crate::walk::{self, Entities, Ref, Uses, Write};
use crate::{Lint, LintContext, LintLevel, Span, Unit};
use skalp_frontend::hir::*;
use std::collections::HashMap;

pub static MULTIPLE_DRIVERS: Lint = Lint {
    name: "multiple_drivers",
    description: "a signal or output driven from more than one place",
    default_level: LintLevel::Deny,
};

/// A place that drives values
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
enum Site {
    /// A continuous assignment (`y = a` at the top of an `impl`)
    Continuous(usize),
    /// A clocked block (`on(clk.rise) { ... }`)
    Clocked(usize),
    /// A combinational statement at the top of an `impl` (`if (s) { y = a }`)
    Combinational(usize),
    /// An output of an instance
    Instance(usize),
}

impl Site {
    fn clocked(self) -> bool {
        matches!(self, Site::Clocked(_))
    }

    fn describe(self, imp: &HirImplementation) -> String {
        match self {
            Site::Continuous(_) => "a continuous assignment".to_string(),
            Site::Clocked(_) => "a clocked block".to_string(),
            Site::Combinational(_) => "a combinational block".to_string(),
            Site::Instance(i) => format!("instance `{}`", imp.instances[i].name),
        }
    }
}

pub fn check(hir: &Hir, units: &[Unit], ctx: &mut LintContext) {
    let entities: Entities = hir.entities.iter().map(|e| (e.id, e)).collect();
    for unit in units {
        check_unit(unit, &entities, ctx);
    }
}

fn check_unit(unit: &Unit, entities: &Entities, ctx: &mut LintContext) {
    let Unit { entity, imp } = unit;
    let mut drivers: HashMap<Ref, Vec<(Site, bool)>> = HashMap::new();
    let mut add = |site: Site, w: Write| {
        // A `let` is bound once; its own rules apply
        if !matches!(w.target, Ref::Variable(_)) {
            drivers.entry(w.target).or_default().push((site, w.whole));
        }
    };

    for (i, a) in entity
        .assignments
        .iter()
        .chain(&imp.assignments)
        .enumerate()
    {
        add(Site::Continuous(i), walk::lvalue_target(&a.lhs));
    }
    for (i, eb) in imp.event_blocks.iter().enumerate() {
        let mut assigns = Vec::new();
        walk::assignments(&eb.statements, &mut assigns);
        for a in assigns {
            add(Site::Clocked(i), walk::lvalue_target(&a.lhs));
        }
    }
    for (i, s) in imp.statements.iter().enumerate() {
        // Generate blocks replicate their body; the replicas write
        // different bits, which this lint can't tell apart
        if matches!(
            s,
            HirStatement::GenerateFor(_)
                | HirStatement::GenerateIf(_)
                | HirStatement::GenerateMatch(_)
        ) {
            continue;
        }
        let mut assigns = Vec::new();
        walk::assignments(std::slice::from_ref(s), &mut assigns);
        for a in assigns {
            add(Site::Combinational(i), walk::lvalue_target(&a.lhs));
        }
    }
    for (i, inst) in imp.instances.iter().enumerate() {
        let mut uses = Uses::default();
        uses.instance(inst, Some(entities));
        for w in uses.instance_writes {
            add(Site::Instance(i), w);
        }
    }

    let mut conflicts: Vec<(Ref, Vec<Site>)> = Vec::new();
    for (target, writes) in drivers {
        let mut sites: Vec<Site> = Vec::new();
        for (site, _) in &writes {
            if !sites.contains(site) {
                sites.push(*site);
            }
        }
        if sites.len() < 2 {
            continue;
        }
        let any_whole = writes.iter().any(|(_, whole)| *whole);
        let mixed = sites.iter().any(|s| s.clocked()) && sites.iter().any(|s| !s.clocked());
        if any_whole || mixed {
            conflicts.push((target, sites));
        }
    }
    conflicts.sort_by_key(|(t, _)| format!("{t:?}"));

    for (target, sites) in conflicts {
        let (name, decl_span) = match target {
            Ref::Signal(id) => entity
                .signals
                .iter()
                .chain(&imp.signals)
                .find(|s| s.id == id)
                .map(|s| (s.name.as_str(), s.span.as_ref())),
            Ref::Port(id) => entity
                .ports
                .iter()
                .find(|p| p.id == id)
                .map(|p| (p.name.as_str(), None)),
            Ref::Variable(_) => None,
        }
        .unwrap_or(("?", None));
        // "2 continuous assignments, a clocked block"
        let mut places: Vec<(String, usize)> = Vec::new();
        for site in &sites {
            let d = site.describe(imp);
            match places.iter_mut().find(|(p, _)| *p == d) {
                Some((_, n)) => *n += 1,
                None => places.push((d, 1)),
            }
        }
        let places: Vec<String> = places
            .into_iter()
            .map(|(p, n)| match n {
                1 => p,
                _ => format!("{n} {}s", p.trim_start_matches("a ")),
            })
            .collect();
        ctx.emit_lint_with_suggestion(
            &MULTIPLE_DRIVERS,
            decl_span
                .or(entity.span.as_ref())
                .and_then(Span::from_source),
            format!(
                "`{}` in `{}` is driven from {} places: {}",
                name,
                entity.name,
                sites.len(),
                places.join(", ")
            ),
            "drive it from one place: merge the assignments into one expression \
             (a `match` or `if` expression), or split it into separate signals"
                .to_string(),
        );
    }
}
