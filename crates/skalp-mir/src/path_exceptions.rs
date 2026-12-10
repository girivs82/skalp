//! Timing exceptions declared on signals (`#[multicycle(N)]`,
//! `#[false_path]`, `#[max_delay(T)]`)
//!
//! An exception says how the paths that end at a register are timed, so
//! the signal that carries one must be a register: one a clocked block
//! assigns. On any other signal there is no path end to give the timing
//! tools, and the exception would change nothing while looking as if it
//! did; that is an error.
//!
//! A register of an `async` entity has no clock either: it loads when its
//! block's matched delay says the data has settled, and that delay is
//! sized to cover every path into every register of the block. An
//! exception there has nothing to relax or bound, and one that took a
//! path out of the matched delay's cover would let the register load
//! data that has not settled. It is refused as well.

use crate::mir::{LValue, Mir, Module, ProcessKind, SignalId, Statement};
use std::collections::HashSet;

/// Check every timing exception of the design's real modules.
pub fn check(mir: &Mir) -> Result<(), String> {
    let mut problems = Vec::new();
    for module in mir.modules.iter().filter(|m| !m.is_template()) {
        let registers = registers_of(module);
        for signal in &module.signals {
            let Some(exception) = &signal.path_exception else {
                continue;
            };
            if module.is_async {
                problems.push(format!(
                    "{} on signal `{}` of the async entity `{}`: a self-timed block has no \
                     clock period for the attribute to change. Its registers load when the \
                     block's matched delay has covered every path into them. Remove the \
                     attribute.",
                    exception.attribute(),
                    signal.name,
                    module.name
                ));
            } else if !registers.contains(&signal.id) {
                problems.push(format!(
                    "{} on signal `{}` of `{}`: the signal is not a register (no `on(clk.rise)` \
                     block assigns it), so no timed path ends at it. Put the attribute on the \
                     register the paths end at.",
                    exception.attribute(),
                    signal.name,
                    module.name
                ));
            }
        }
    }
    if problems.is_empty() {
        Ok(())
    } else {
        Err(problems.join("\n"))
    }
}

/// The signals the module's clocked processes assign
fn registers_of(module: &Module) -> HashSet<SignalId> {
    let mut registers = HashSet::new();
    for process in &module.processes {
        if process.kind == ProcessKind::Sequential {
            assigned(&process.body.statements, &mut registers);
        }
    }
    registers
}

fn assigned(statements: &[Statement], out: &mut HashSet<SignalId>) {
    fn base_signals(lvalue: &LValue, out: &mut HashSet<SignalId>) {
        match lvalue {
            LValue::Signal(id) => {
                out.insert(*id);
            }
            LValue::BitSelect { base, .. } | LValue::RangeSelect { base, .. } => {
                base_signals(base, out)
            }
            LValue::Concat(parts) => parts.iter().for_each(|part| base_signals(part, out)),
            LValue::Port(_) | LValue::Variable(_) => {}
        }
    }
    for statement in statements {
        match statement {
            Statement::Assignment(assignment) => base_signals(&assignment.lhs, out),
            Statement::If(branch) => {
                assigned(&branch.then_block.statements, out);
                if let Some(otherwise) = &branch.else_block {
                    assigned(&otherwise.statements, out);
                }
            }
            Statement::Case(case) => {
                for item in &case.items {
                    assigned(&item.block.statements, out);
                }
                if let Some(default) = &case.default {
                    assigned(&default.statements, out);
                }
            }
            Statement::Block(block) => assigned(&block.statements, out),
            Statement::Loop(
                crate::mir::LoopStatement::For { body, .. }
                | crate::mir::LoopStatement::While { body, .. },
            ) => assigned(&body.statements, out),
            Statement::ResolvedConditional(conditional) => base_signals(&conditional.target, out),
            Statement::Assert(_) | Statement::Assume(_) | Statement::Cover(_) => {}
        }
    }
}
