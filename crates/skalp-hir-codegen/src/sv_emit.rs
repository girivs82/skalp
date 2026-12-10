//! HIR → SystemVerilog source code emitter

use crate::skalp_emit::emit_expression_inline as sk_expr;
use crate::sv_types::{
    collect_design_types, enum_has_payloads, enum_member_names, enum_tag_bits, enum_variant_value,
    scalar_width, TypeDef, TYPES_PACKAGE,
};
use crate::{emit_comments, indent, is_port_sequential, NameResolver};
use anyhow::Result;
use skalp_frontend::hir::*;
use std::fmt::Write;

pub(crate) fn emit_per_entity(
    entities: &[&HirEntity],
    hir: &Hir,
    resolver: &NameResolver,
) -> Result<Vec<crate::GeneratedFile>> {
    // A part of a vendor primitive's simulation model is not hardware: the
    // wrapper instantiates the vendor's own primitive instead
    let model_only = model_only_entities(hir);
    let entities: Vec<&HirEntity> = entities
        .iter()
        .copied()
        .filter(|e| !model_only.contains(&e.id))
        .collect();
    let entities = entities.as_slice();
    let types = collect_design_types(hir, entities);
    let mut resolver = resolver.clone();
    // Instances name the module each entity is written out as
    for entity in &hir.entities {
        resolver.entities.insert(entity.id, sv_module_name(entity));
    }
    resolver.enum_members = enum_member_names(&types);
    for def in &types {
        if let TypeDef::Enum(e) = def {
            resolver.enums.insert(e.name.clone(), e.clone());
        }
    }
    let resolver = &resolver;
    let mut files = Vec::new();
    if !types.is_empty() {
        files.push(crate::GeneratedFile {
            name: TYPES_PACKAGE.to_string(),
            code: emit_types_package(&types, resolver),
        });
    }
    let has_types = !types.is_empty();
    let modules: Result<Vec<_>> = entities
        .iter()
        .map(|entity| {
            let mut out = String::new();
            let imp = hir
                .implementations
                .iter()
                .find(|imp| imp.entity == entity.id);
            let resolver = resolver.scoped(entity, imp);
            emit_module(&mut out, entity, imp, &resolver, has_types, hir);
            Ok(crate::GeneratedFile {
                name: entity.name.clone(),
                code: out,
            })
        })
        .collect();
    files.extend(modules?);
    Ok(files)
}

/// `package skalp_types` with a typedef for each named type
fn emit_types_package(types: &[TypeDef], resolver: &NameResolver) -> String {
    let mut out = String::new();
    writeln!(out, "package {TYPES_PACKAGE};").unwrap();
    for def in types {
        let ind = indent(1);
        match def {
            TypeDef::Struct(st) => {
                writeln!(out, "{ind}typedef struct packed {{").unwrap();
                for f in &st.fields {
                    writeln!(
                        out,
                        "{ind}    {} {};",
                        emit_type(&f.field_type, resolver),
                        sv_id(&f.name)
                    )
                    .unwrap();
                }
                writeln!(out, "{ind}}} {};", st.name).unwrap();
            }
            TypeDef::Union(un) => {
                writeln!(out, "{ind}typedef union packed {{").unwrap();
                for f in &un.fields {
                    writeln!(
                        out,
                        "{ind}    {} {};",
                        emit_type(&f.field_type, resolver),
                        sv_id(&f.name)
                    )
                    .unwrap();
                }
                writeln!(out, "{ind}}} {};", un.name).unwrap();
            }
            TypeDef::Enum(e) => {
                let w = scalar_width(&e.base_type).unwrap_or(32);
                if enum_has_payloads(e) {
                    // Tag in the low bits, the variant's data above it
                    writeln!(out, "{ind}typedef logic [{}:0] {};", w - 1, e.name).unwrap();
                } else {
                    let members: Vec<String> = (0..e.variants.len())
                        .map(|i| {
                            let name = resolver
                                .enum_members
                                .get(&(e.name.clone(), e.variants[i].name.clone()))
                                .cloned()
                                .unwrap_or_else(|| e.variants[i].name.clone());
                            match enum_variant_value(e, i) {
                                Some(v) => format!("{name} = {w}'d{v}"),
                                None => name,
                            }
                        })
                        .collect();
                    writeln!(
                        out,
                        "{ind}typedef enum logic [{}:0] {{{}}} {};",
                        w - 1,
                        members.join(", "),
                        e.name
                    )
                    .unwrap();
                }
            }
            TypeDef::Alias(name, target) => {
                writeln!(out, "{ind}typedef {} {name};", emit_type(target, resolver)).unwrap();
            }
        }
    }
    writeln!(out, "endpackage").unwrap();
    out
}

fn emit_module(
    out: &mut String,
    entity: &HirEntity,
    imp: Option<&HirImplementation>,
    resolver: &NameResolver,
    import_types: bool,
    hir: &Hir,
) {
    emit_comments(out, &entity.comments, "//", "");
    let module_start = out.len();

    write!(out, "module {}", sv_id(&sv_module_name(entity))).unwrap();
    if import_types {
        write!(out, "\n    import {TYPES_PACKAGE}::*;").unwrap();
    }

    // Parameters
    if !entity.generics.is_empty() {
        let params: Vec<_> = entity
            .generics
            .iter()
            .filter(|g| {
                matches!(
                    g.param_type,
                    HirGenericType::Const(_) | HirGenericType::Width
                )
            })
            .collect();
        if !params.is_empty() {
            writeln!(out, " #(").unwrap();
            for (i, generic) in params.iter().enumerate() {
                let ind = indent(1);
                let ty = match &generic.param_type {
                    HirGenericType::Const(t) => emit_sv_param_type(t),
                    _ => "int".to_string(),
                };
                let sep = if i + 1 < params.len() { "," } else { "" };
                if let Some(ref default) = generic.default_value {
                    writeln!(
                        out,
                        "{ind}parameter {ty} {} = {}{sep}",
                        generic.name,
                        emit_expr(default, resolver)
                    )
                    .unwrap();
                } else {
                    writeln!(out, "{ind}parameter {ty} {}{sep}", generic.name).unwrap();
                }
            }
            out.push(')');
        }
    }

    // Ports. A vendor primitive's simulation-model clock is not a port of
    // the primitive.
    let ports: Vec<&HirPort> = entity
        .ports
        .iter()
        .filter(|p| {
            entity
                .vendor_ip_config
                .as_ref()
                .is_none_or(|c| !c.sim_clocks.contains(&p.name))
        })
        .collect();
    if !ports.is_empty() {
        writeln!(out, " (").unwrap();
        for (i, port) in ports.iter().enumerate() {
            emit_comments(out, &port.comments, "//", &indent(1));
            let ind = indent(1);
            let dir = match port.direction {
                HirPortDirection::Input => "input",
                HirPortDirection::Output => "output",
                HirPortDirection::Bidirectional => "inout",
                HirPortDirection::Protocol => "inout",
            };
            // An output driven from a clocked process is a `reg` (#23):
            // `output reg [7:0] q`, never `output reg logic`
            let is_seq = matches!(port.direction, HirPortDirection::Output)
                && imp.is_some_and(|imp| is_port_sequential(port.id, imp));
            let decl = emit_decl(&port.port_type, &sv_id(&port.name), resolver);
            let decl = match decl.strip_prefix("logic") {
                Some(rest) if is_seq => format!("reg{rest}"),
                _ => decl,
            };
            let sep = if i + 1 < ports.len() { "," } else { "" };
            writeln!(out, "{ind}{dir} {decl}{sep}").unwrap();
        }
        writeln!(out, ");").unwrap();
    } else {
        writeln!(out, ";").unwrap();
    }

    writeln!(out).unwrap();

    // Vendor IP wrapper — emit wrapper module instead of normal body
    if let Some(ref vendor_ip) = entity.vendor_ip_config {
        emit_sv_vendor_ip_wrapper(out, entity, vendor_ip, resolver, 1);
        writeln!(out, "endmodule").unwrap();
        return;
    }

    // Entity-level signal declarations (with synthesis attributes)
    for signal in &entity.signals {
        let ind = indent(1);
        emit_comments(out, &signal.comments, "//", &ind);
        emit_sv_power_attributes(out, signal, 1);
        if signal.cdc_config.is_some() {
            writeln!(out, "{ind}(* ASYNC_REG = \"TRUE\" *)").unwrap();
        }
        emit_signal_decl(out, signal, resolver, &ind);
    }

    // Entity-level breakpoints
    let entity_bp_signals: Vec<_> = entity
        .signals
        .iter()
        .filter(|s| s.breakpoint_config.is_some())
        .collect();
    if !entity_bp_signals.is_empty() {
        let ind = indent(1);
        writeln!(out, "{ind}// Debug Breakpoint Assertions").unwrap();
        for signal in &entity_bp_signals {
            emit_sv_breakpoint(out, signal, 1);
        }
        writeln!(out).unwrap();
    }

    // Entity-level CDC synchronizers
    let entity_cdc_signals: Vec<_> = entity
        .signals
        .iter()
        .filter(|s| s.cdc_config.is_some())
        .collect();
    if !entity_cdc_signals.is_empty() {
        let ind = indent(1);
        writeln!(out, "{ind}// CDC Synchronizer Logic").unwrap();
        for signal in &entity_cdc_signals {
            emit_sv_cdc_synchronizer(out, signal, 1);
        }
        writeln!(out).unwrap();
    }

    // Entity-level power isolation logic
    let entity_iso_signals: Vec<_> = entity
        .signals
        .iter()
        .filter(|s| {
            s.power_config
                .as_ref()
                .is_some_and(|pc| pc.isolation.is_some())
        })
        .collect();
    if !entity_iso_signals.is_empty() {
        let ind = indent(1);
        writeln!(out, "{ind}// Power Isolation Logic").unwrap();
        for signal in &entity_iso_signals {
            emit_sv_isolation_logic(out, signal, resolver, 1);
        }
        writeln!(out).unwrap();
    }

    // Module body
    if let Some(imp) = imp {
        // Constants, ahead of the declarations whose widths use them. One
        // that repeats a generic (VHDL's elaboration copies each generic
        // into a constant) is the module parameter itself.
        let parameters: std::collections::HashSet<&str> = entity
            .generics
            .iter()
            .filter(|g| {
                matches!(
                    g.param_type,
                    HirGenericType::Const(_) | HirGenericType::Width
                )
            })
            .map(|g| g.name.as_str())
            .collect();
        for constant in imp
            .constants
            .iter()
            .filter(|c| !parameters.contains(c.name.as_str()))
        {
            let ind = indent(1);
            emit_comments(out, &constant.comments, "//", &ind);
            // A host integer type (`usize`) is no SystemVerilog type: such
            // a constant is an untyped parameter
            let decl = match &constant.const_type {
                HirType::Custom(name) if is_host_integer_type(name) => sv_id(&constant.name),
                ty => emit_decl(ty, &sv_id(&constant.name), resolver),
            };
            writeln!(
                out,
                "{ind}localparam {decl} = {};",
                emit_expr(&constant.value, resolver)
            )
            .unwrap();
        }

        // Signal declarations (with synthesis attributes for power/CDC)
        for signal in &imp.signals {
            let ind = indent(1);
            emit_comments(out, &signal.comments, "//", &ind);
            // Emit power synthesis attributes before signal
            emit_sv_power_attributes(out, signal, 1);
            if signal.cdc_config.is_some() {
                writeln!(out, "{ind}(* ASYNC_REG = \"TRUE\" *)").unwrap();
            }
            emit_signal_decl(out, signal, resolver, &ind);
        }

        // Variables: impl-level `let` bindings (driven by continuous
        // assignments) and those bound in event blocks
        let signal_names: std::collections::HashSet<&str> = entity
            .signals
            .iter()
            .chain(imp.signals.iter())
            .map(|s| s.name.as_str())
            .chain(entity.ports.iter().map(|p| p.name.as_str()))
            .collect();
        let mut declared_vars = false;
        for var in &imp.variables {
            if resolver.instance_name(var.id).is_some() || signal_names.contains(var.name.as_str())
            {
                continue;
            }
            let ind = indent(1);
            emit_comments(out, &var.comments, "//", &ind);
            writeln!(
                out,
                "{ind}{};",
                emit_decl(&var.var_type, &sv_id(&var.name), resolver)
            )
            .unwrap();
            declared_vars = true;
        }
        for (_, name, ty) in &resolver.block_lets {
            writeln!(
                out,
                "{}{};",
                indent(1),
                emit_decl(ty, &sv_id(name), resolver)
            )
            .unwrap();
            declared_vars = true;
        }

        if !imp.signals.is_empty() || !imp.constants.is_empty() || declared_vars {
            writeln!(out).unwrap();
        }

        // Functions the module calls, and those they call
        for func in called_functions(entity, imp, hir) {
            emit_sv_function(out, func, resolver, 1);
        }

        // Breakpoint assertions
        let breakpoint_signals: Vec<_> = imp
            .signals
            .iter()
            .filter(|s| s.breakpoint_config.is_some())
            .collect();
        if !breakpoint_signals.is_empty() {
            let ind = indent(1);
            writeln!(out, "{ind}// Debug Breakpoint Assertions").unwrap();
            for signal in &breakpoint_signals {
                emit_sv_breakpoint(out, signal, 1);
            }
            writeln!(out).unwrap();
        }

        // Power isolation logic
        let isolation_signals: Vec<_> = imp
            .signals
            .iter()
            .filter(|s| {
                s.power_config
                    .as_ref()
                    .is_some_and(|pc| pc.isolation.is_some())
            })
            .collect();
        if !isolation_signals.is_empty() {
            let ind = indent(1);
            writeln!(out, "{ind}// Power Isolation Logic").unwrap();
            for signal in &isolation_signals {
                emit_sv_isolation_logic(out, signal, resolver, 1);
            }
            writeln!(out).unwrap();
        }

        // CDC synchronizer chains
        let cdc_signals: Vec<_> = imp
            .signals
            .iter()
            .filter(|s| s.cdc_config.is_some())
            .collect();
        if !cdc_signals.is_empty() {
            let ind = indent(1);
            writeln!(out, "{ind}// CDC Synchronizer Logic").unwrap();
            for signal in &cdc_signals {
                emit_sv_cdc_synchronizer(out, signal, 1);
            }
            writeln!(out).unwrap();
        }

        // Nets driven by instance outputs that the port map leaves open;
        // reads of `inst.port` use them, so they are declared before any
        // assignment reads one
        let mut declared_nets = false;
        for inst in &imp.instances {
            for port in instance_open_outputs(inst, resolver) {
                writeln!(
                    out,
                    "{}{};",
                    indent(1),
                    emit_decl(
                        &port.port_type,
                        &instance_output_net(&inst.name, &port.name, resolver),
                        resolver
                    )
                )
                .unwrap();
                declared_nets = true;
            }
        }
        if declared_nets {
            writeln!(out).unwrap();
        }

        // Signals declared with a value that is not a constant
        // (`signal x: bit = a & b`) are driven by it continuously
        for signal in entity.signals.iter().chain(imp.signals.iter()) {
            if let Some(init) = signal
                .initial_value
                .as_ref()
                .filter(|init| !is_constant_expr(init))
            {
                writeln!(
                    out,
                    "{}assign {} = {};",
                    indent(1),
                    sv_id(&signal.name),
                    emit_expr(init, resolver)
                )
                .unwrap();
            }
        }

        // Continuous assignments
        for assign in &imp.assignments {
            let ind = indent(1);
            emit_comments(out, &assign.comments, "//", &ind);
            let lhs = emit_lvalue(&assign.lhs, resolver);
            let rhs = emit_value_for(
                lvalue_type(&assign.lhs, resolver).as_ref(),
                &assign.rhs,
                resolver,
            );
            writeln!(out, "{ind}assign {lhs} = {rhs};").unwrap();
        }

        // Instances
        for inst in &imp.instances {
            emit_sv_instance(out, inst, resolver, 1);
        }

        // Event blocks (always blocks)
        let step = async_step(entity, imp, resolver);
        for eb in &imp.event_blocks {
            emit_always_block(out, eb, resolver, 1, step.as_ref());
        }

        // Assertions and covergroups, which synthesis ignores. Immediate
        // assertions at the top level check the combinational logic once
        // its values settle in a time step (deferred, `final`)
        let immediate: Vec<&HirStatement> = imp
            .statements
            .iter()
            .filter(|s| {
                matches!(
                    s,
                    HirStatement::Assert(_) | HirStatement::Assume(_) | HirStatement::Cover(_)
                )
            })
            .collect();
        if !immediate.is_empty() || !imp.formal_blocks.is_empty() || !imp.covergroups.is_empty() {
            writeln!(out, "`ifndef SYNTHESIS").unwrap();
            for stmt in immediate {
                emit_sv_deferred_check(out, stmt, resolver, 1);
            }
            if imp.formal_blocks.iter().any(|fb| !fb.properties.is_empty()) {
                writeln!(out, "{}// Concurrent Assertions", indent(1)).unwrap();
            }
            for fb in &imp.formal_blocks {
                emit_sv_formal_block(out, fb, resolver, 1);
            }
            for cg in &imp.covergroups {
                emit_sv_covergroup(out, cg, resolver, 1);
            }
            writeln!(out, "`endif").unwrap();
        }
    }

    emit_bit_builtin_functions(out, module_start);
    writeln!(out, "endmodule").unwrap();
}

/// Prefix of the module functions that implement the bit builtins
const BUILTIN_PREFIX: &str = "skalp_builtin_";

/// A call of a bit builtin (`clz(x)`, `min(a, b)`, ...) on a run-time
/// value, as the MIR lowering computes it: `min`/`max` as a select, the
/// counts as a call of a module function for the operand's width (written
/// by [`emit_bit_builtin_functions`]). `None` for anything else, a
/// function of the design's own with the name included.
fn emit_bit_builtin(call: &HirCallExpr, resolver: &NameResolver) -> Option<String> {
    let name = call.function.as_str();
    if resolver.plain_functions.contains(name) {
        return None;
    }
    match (name, call.args.as_slice()) {
        ("min" | "max", [a, b]) => {
            let (a, b) = (emit_expr(a, resolver), emit_expr(b, resolver));
            let (then_expr, else_expr) = if name == "min" { (&a, &b) } else { (&b, &a) };
            Some(format!("(({a} < {b}) ? {then_expr} : {else_expr})"))
        }
        ("clz" | "ctz" | "popcount" | "is_power_of_2", [x]) => {
            let width = operator_type(x, resolver).as_ref().and_then(scalar_width)?;
            Some(format!(
                "{BUILTIN_PREFIX}{name}_w{width}({})",
                emit_expr(x, resolver)
            ))
        }
        _ => None,
    }
}

/// The functions behind the bit builtins the module's text (from `start`)
/// calls, one per builtin and width. A count runs from 0 to the width, so
/// it has just the bits for that.
fn emit_bit_builtin_functions(out: &mut String, start: usize) {
    let mut wanted: std::collections::BTreeSet<(String, u32)> = Default::default();
    let mut rest = &out[start..];
    while let Some(at) = rest.find(BUILTIN_PREFIX) {
        rest = &rest[at + BUILTIN_PREFIX.len()..];
        let Some((name, after)) = rest.split_once("_w") else {
            break;
        };
        let digits: String = after.chars().take_while(|c| c.is_ascii_digit()).collect();
        if let Ok(width) = digits.parse::<u32>() {
            if after[digits.len()..].starts_with('(') {
                wanted.insert((name.to_string(), width));
            }
        }
    }
    for (name, w) in wanted {
        let f = format!("{BUILTIN_PREFIX}{name}_w{w}");
        let c = u32::BITS - w.leading_zeros();
        let x = format!("input logic [{}:0] v", w - 1);
        let body = match name.as_str() {
            // The highest set bit wins
            "clz" => format!(
                "        {f} = {c}'d{w};\n        for (int i = 0; i < {w}; i++)\n            if (v[i]) {f} = {c}'({} - i);\n",
                w - 1
            ),
            // The lowest set bit wins
            "ctz" => format!(
                "        {f} = {c}'d{w};\n        for (int i = {}; i >= 0; i--)\n            if (v[i]) {f} = {c}'(i);\n",
                w - 1
            ),
            "popcount" => format!(
                "        {f} = {c}'d0;\n        for (int i = 0; i < {w}; i++)\n            {f} = {f} + {c}'(v[i]);\n"
            ),
            "is_power_of_2" => format!(
                "        {f} = (v != {w}'d0) && ((v & (v - {w}'d1)) == {w}'d0);\n"
            ),
            _ => continue,
        };
        let ret = if name == "is_power_of_2" {
            "logic".to_string()
        } else {
            format!("logic [{}:0]", c - 1)
        };
        writeln!(out).unwrap();
        writeln!(out, "    function automatic {ret} {f}({x});").unwrap();
        out.push_str(&body);
        writeln!(out, "    endfunction").unwrap();
    }
}

/// When an `async` entity's `on()` registers take their writes: one per
/// request, at the rising edge of `ncl_req` (in hardware, the bundled-data
/// `go` strobe a matched delay after it), or, in a self-timed block (stream
/// ports), at each rising edge of its tick while it runs and its channels
/// are ready. The simulator's model is the same
/// (`skalp_mir::ncl_bridge::handshake_clocked_process`).
struct AsyncStep {
    clock: String,
    enable: Option<String>,
}

fn async_step(
    entity: &HirEntity,
    imp: &HirImplementation,
    resolver: &NameResolver,
) -> Option<AsyncStep> {
    if !entity.is_async {
        return None;
    }
    let input = |name: &str| {
        entity
            .ports
            .iter()
            .find(|p| p.name == name && matches!(p.direction, HirPortDirection::Input))
            .map(|p| sv_id(resolver.port_name(p.id)))
    };
    // An async child coalesced into a self-timed block steps with it
    // (skalp_frontend::ncl_bridge::step_coalesced_children)
    if let (Some(tick), Some(en)) = (
        input(skalp_frontend::ncl_bridge::NCL_STEP_TICK_PORT),
        input(skalp_frontend::ncl_bridge::NCL_STEP_EN_PORT),
    ) {
        return Some(AsyncStep {
            clock: tick,
            enable: Some(en),
        });
    }
    let req = input(NCL_REQ_PORT)?;
    let ready = imp
        .signals
        .iter()
        .find(|s| s.name == skalp_frontend::ncl_streams::NCL_READY_SIGNAL)
        .map(|s| sv_id(resolver.signal_name(s.id)));
    match (input(skalp_frontend::ncl_streams::NCL_TICK_PORT), ready) {
        (Some(tick), Some(ready)) => Some(AsyncStep {
            clock: tick,
            enable: Some(format!("{req} && {ready}")),
        }),
        _ => Some(AsyncStep {
            clock: req,
            enable: None,
        }),
    }
}

fn has_register_write(statements: &[HirStatement]) -> bool {
    statements.iter().any(|s| match s {
        HirStatement::Assignment(a) => {
            matches!(a.assignment_type, HirAssignmentType::NonBlocking)
        }
        HirStatement::Block(b) => has_register_write(b),
        HirStatement::If(i) => {
            has_register_write(&i.then_statements)
                || i.else_statements
                    .as_ref()
                    .is_some_and(|e| has_register_write(e))
        }
        HirStatement::Match(m) => m.arms.iter().any(|a| has_register_write(&a.statements)),
        HirStatement::For(f) => has_register_write(&f.body),
        _ => false,
    })
}

fn emit_always_block(
    out: &mut String,
    eb: &HirEventBlock,
    resolver: &NameResolver,
    level: usize,
    step: Option<&AsyncStep>,
) {
    let ind = indent(level);
    emit_comments(out, &eb.comments, "//", &ind);

    // An `on()` block of an async entity: its registers step per request
    if let Some(step) =
        step.filter(|_| eb.triggers.is_empty() && has_register_write(&eb.statements))
    {
        writeln!(out, "{ind}always_ff @(posedge {}) begin", step.clock).unwrap();
        let body_level = match &step.enable {
            Some(enable) => {
                writeln!(out, "{}if ({enable}) begin", indent(level + 1)).unwrap();
                level + 2
            }
            None => level + 1,
        };
        for stmt in &eb.statements {
            emit_sv_statement(out, stmt, resolver, body_level, true);
        }
        if step.enable.is_some() {
            writeln!(out, "{}end", indent(level + 1)).unwrap();
        }
        writeln!(out, "{ind}end").unwrap();
        return;
    }

    // Determine always type from triggers
    let has_clock_edge = eb
        .triggers
        .iter()
        .any(|t| matches!(t.edge, HirEdgeType::Rising | HirEdgeType::Falling));

    if has_clock_edge {
        // Build sensitivity list, resolving Active/Inactive edges to posedge/negedge
        // based on reset polarity from the signal/port type
        let sens: Vec<String> = eb
            .triggers
            .iter()
            .map(|t| {
                let sig = match &t.signal {
                    HirEventSignal::Port(id) => sv_id(resolver.port_name(*id)),
                    HirEventSignal::Signal(id) => sv_id(resolver.signal_name(*id)),
                };
                let edge = resolve_sv_edge(t, resolver);
                format!("{edge} {sig}")
            })
            .collect();

        writeln!(out, "{ind}always_ff @({}) begin", sens.join(" or ")).unwrap();

        // The HIR body already contains the if/else structure for async reset
        // (when present). Just emit the body directly.
        for stmt in &eb.statements {
            emit_sv_statement(out, stmt, resolver, level + 1, true);
        }
    } else {
        writeln!(out, "{ind}always_comb begin").unwrap();
        for stmt in &eb.statements {
            emit_sv_statement(out, stmt, resolver, level + 1, false);
        }
    }

    writeln!(out, "{ind}end").unwrap();
}

/// Resolve an HirEdgeType to a SystemVerilog edge keyword, looking up
/// reset polarity for Active/Inactive edge types.
fn resolve_sv_edge(trigger: &HirEventTrigger, resolver: &NameResolver) -> &'static str {
    match trigger.edge {
        HirEdgeType::Rising => "posedge",
        HirEdgeType::Falling => "negedge",
        HirEdgeType::Active => {
            if is_reset_active_high(trigger, resolver) {
                "posedge"
            } else {
                "negedge"
            }
        }
        HirEdgeType::Inactive => {
            if is_reset_active_high(trigger, resolver) {
                "negedge"
            } else {
                "posedge"
            }
        }
        HirEdgeType::Both => "posedge", // fallback
    }
}

/// Determine if a reset signal is active-high by looking at its HirType.
fn is_reset_active_high(trigger: &HirEventTrigger, resolver: &NameResolver) -> bool {
    let ty = match &trigger.signal {
        HirEventSignal::Port(id) => resolver.port_type(*id),
        HirEventSignal::Signal(id) => resolver.signal_type(*id),
    };
    match ty {
        Some(HirType::Reset { polarity, .. }) => {
            matches!(polarity, HirResetPolarity::ActiveHigh)
        }
        _ => true, // default to active-high
    }
}

/// Some(true) for an active-high reset port or signal, Some(false) for
/// an active-low one, None for anything else
fn reset_polarity(expr: &HirExpression, resolver: &NameResolver) -> Option<bool> {
    let ty = match expr {
        HirExpression::Port(id) => resolver.port_type(*id),
        HirExpression::Signal(id) => resolver.signal_type(*id),
        _ => None,
    };
    match ty {
        Some(HirType::Reset { polarity, .. }) => {
            Some(matches!(polarity, HirResetPolarity::ActiveHigh))
        }
        _ => None,
    }
}

fn emit_sv_instance(out: &mut String, inst: &HirInstance, resolver: &NameResolver, level: usize) {
    let ind = indent(level);
    emit_comments(out, &inst.comments, "//", &ind);
    let entity_name = sv_id(resolver.entity_name(inst.entity));

    write!(out, "{ind}{entity_name}").unwrap();

    // Parameter overrides
    if !inst.generic_args.is_empty() || !inst.named_generic_args.is_empty() {
        out.push_str(" #(\n");
        let mut args: Vec<String> = Vec::new();
        for (name, arg) in &inst.named_generic_args {
            args.push(format!(".{name}({})", emit_expr(arg, resolver)));
        }
        // Positional args (less common in SV)
        for arg in &inst.generic_args {
            args.push(emit_expr(arg, resolver));
        }
        for (i, arg) in args.iter().enumerate() {
            let sep = if i + 1 < args.len() { "," } else { "" };
            writeln!(out, "{ind}    {arg}{sep}").unwrap();
        }
        write!(out, "{ind})").unwrap();
    }

    write!(out, " {}", sv_id(&inst.name)).unwrap();

    // Port connections: the port map as written, then each output it
    // leaves open on the net that `inst.port` reads use
    let mut conns: Vec<String> = inst
        .connections
        .iter()
        .map(|conn| {
            format!(
                ".{}({})",
                sv_id(&conn.port),
                emit_expr(&conn.expr, resolver)
            )
        })
        .collect();
    for port in instance_open_outputs(inst, resolver) {
        conns.push(format!(
            ".{}({})",
            sv_id(&port.name),
            instance_output_net(&inst.name, &port.name, resolver)
        ));
    }
    if !conns.is_empty() {
        writeln!(out, " (").unwrap();
        for (i, conn) in conns.iter().enumerate() {
            let sep = if i + 1 < conns.len() { "," } else { "" };
            writeln!(out, "{ind}    {conn}{sep}").unwrap();
        }
        writeln!(out, "{ind});").unwrap();
    } else {
        writeln!(out, "();").unwrap();
    }
}

/// Declare `signal`. A constant initializer is its initial value; any
/// other initializer drives it continuously and is emitted as an `assign`
/// with the module's other continuous assignments.
fn emit_signal_decl(out: &mut String, signal: &HirSignal, resolver: &NameResolver, ind: &str) {
    if let Some(memory) = &signal.memory_config {
        emit_memory_decl(out, signal, memory, ind);
        return;
    }
    let decl = emit_decl(&signal.signal_type, &sv_id(&signal.name), resolver);
    match signal
        .initial_value
        .as_ref()
        .filter(|i| is_constant_expr(i))
    {
        Some(init) => writeln!(
            out,
            "{ind}{decl} = {};",
            emit_value_for(Some(&signal.signal_type), init, resolver)
        )
        .unwrap(),
        None => writeln!(out, "{ind}{decl};").unwrap(),
    }
}

/// A `#[memory]` signal: an array of words (unpacked, as RAM inference
/// wants it), its synthesis style, and its contents at power-up
fn emit_memory_decl(out: &mut String, signal: &HirSignal, memory: &MemoryConfig, ind: &str) {
    let element = match &signal.signal_type {
        HirType::Array(element, _) => element.as_ref().clone(),
        other => other.clone(),
    };
    let width = memory.width.or_else(|| scalar_width(&element)).unwrap_or(1);
    let name = sv_id(&signal.name);
    writeln!(
        out,
        "{ind}// Memory: depth={}, width={width}, ports={}, read_latency={}{}",
        memory.depth,
        memory.ports,
        memory.read_latency,
        if memory.read_only { ", read_only" } else { "" }
    )
    .unwrap();
    let style = match memory.style {
        MemoryStyle::Auto => None,
        MemoryStyle::Block => Some("block"),
        MemoryStyle::Distributed => Some("distributed"),
        MemoryStyle::Ultra => Some("ultra"),
        MemoryStyle::Register => Some("registers"),
    };
    if let Some(style) = style {
        writeln!(out, "{ind}(* ram_style = \"{style}\" *)").unwrap();
    }
    let word = if width > 1 {
        format!("logic [{}:0]", width - 1)
    } else {
        "logic".to_string()
    };
    writeln!(out, "{ind}{word} {name} [0:{}];", memory.depth - 1).unwrap();
    // Contents at power-up, from the init file or an array literal of
    // words; words past the given ones start at zero
    let literal_words = || -> Option<Vec<u64>> {
        let Some(HirExpression::ArrayLiteral(elements)) = &signal.initial_value else {
            return None;
        };
        elements
            .iter()
            .map(|e| match e {
                HirExpression::Literal(HirLiteral::Integer(v)) => Some(*v),
                // LSB first
                HirExpression::Literal(HirLiteral::BitVector(bits)) if bits.len() <= 64 => Some(
                    bits.iter()
                        .enumerate()
                        .fold(0u64, |acc, (i, &b)| acc | (u64::from(b) << i)),
                ),
                _ => None,
            })
            .collect()
    };
    if let Some(words) = memory.init.clone().or_else(literal_words) {
        writeln!(out, "{ind}initial begin").unwrap();
        if words.len() < memory.depth as usize {
            writeln!(
                out,
                "{ind}    for (int i = {}; i < {}; i++) {name}[i] = '0;",
                words.len(),
                memory.depth
            )
            .unwrap();
        }
        for (address, value) in words.iter().enumerate() {
            writeln!(out, "{ind}    {name}[{address}] = {width}'h{value:x};").unwrap();
        }
        writeln!(out, "{ind}end").unwrap();
    }
}

/// Whether `expr` has the same value at every time: built only from
/// literals, constants, generic parameters and enum variants
fn is_constant_expr(expr: &HirExpression) -> bool {
    match expr {
        HirExpression::Literal(_)
        | HirExpression::Constant(_)
        | HirExpression::GenericParam(_)
        | HirExpression::EnumVariant { .. }
        | HirExpression::AssociatedConstant { .. } => true,
        HirExpression::Binary(b) => is_constant_expr(&b.left) && is_constant_expr(&b.right),
        HirExpression::Unary(u) => is_constant_expr(&u.operand),
        HirExpression::Cast(c) => is_constant_expr(&c.expr),
        HirExpression::Concat(es)
        | HirExpression::TupleLiteral(es)
        | HirExpression::ArrayLiteral(es) => es.iter().all(is_constant_expr),
        HirExpression::ArrayRepeat { value, count } => {
            is_constant_expr(value) && is_constant_expr(count)
        }
        HirExpression::StructLiteral(s) => s.fields.iter().all(|f| is_constant_expr(&f.value)),
        HirExpression::Ternary {
            condition,
            true_expr,
            false_expr,
        } => {
            is_constant_expr(condition)
                && is_constant_expr(true_expr)
                && is_constant_expr(false_expr)
        }
        HirExpression::If(i) => {
            is_constant_expr(&i.condition)
                && is_constant_expr(&i.then_expr)
                && is_constant_expr(&i.else_expr)
        }
        HirExpression::Block {
            statements,
            result_expr,
        } => statements.is_empty() && is_constant_expr(result_expr),
        _ => false,
    }
}

/// The functions `imp` calls, directly or through other functions, in the
/// order first called. A function of the implementation hides a global one
/// of the same name; generic functions are left out.
fn called_functions<'a>(
    entity: &'a HirEntity,
    imp: &'a HirImplementation,
    hir: &'a Hir,
) -> Vec<&'a HirFunction> {
    let lookup = |name: &str| -> Option<&'a HirFunction> {
        imp.functions
            .iter()
            .chain(hir.functions.iter())
            .find(|f| f.name == name && f.generics.is_empty())
    };
    let mut names: Vec<String> = Vec::new();
    crate::walk::visit_implementation(entity, imp, &mut |e| {
        if let HirExpression::Call(c) = e {
            names.push(c.function.clone());
        }
    });
    let mut found: Vec<&'a HirFunction> = Vec::new();
    let mut i = 0;
    while i < names.len() {
        if let Some(f) = lookup(&names[i]) {
            if !found.iter().any(|g| std::ptr::eq(*g, f)) {
                found.push(f);
                crate::walk::visit_stmts(&f.body, &mut |e| {
                    if let HirExpression::Call(c) = e {
                        names.push(c.function.clone());
                    }
                });
            }
        }
        i += 1;
    }
    found
}

/// `function automatic`, its `let` variables declared first
fn emit_sv_function(out: &mut String, func: &HirFunction, resolver: &NameResolver, level: usize) {
    let ind = indent(level);
    emit_comments(out, &func.comments, "//", &ind);
    let ret = func
        .return_type
        .as_ref()
        .map(|t| emit_type(t, resolver))
        .unwrap_or_else(|| "void".to_string());
    let params: Vec<String> = func
        .params
        .iter()
        .map(|p| {
            format!(
                "input {} {}",
                emit_type(&p.param_type, resolver),
                sv_id(&p.name)
            )
        })
        .collect();
    writeln!(
        out,
        "{ind}function automatic {ret} {}({});",
        sv_id(&func.name),
        params.join(", ")
    )
    .unwrap();
    // Local variables: one per `let`, renamed if a name repeats
    let mut r = resolver.clone();
    let mut bindings = Vec::new();
    crate::collect_block_bindings(&func.body, &mut bindings);
    let mut used: std::collections::HashSet<String> =
        func.params.iter().map(|p| p.name.clone()).collect();
    used.insert(func.name.clone());
    for b in bindings {
        match b {
            crate::Binding::Let(l) => {
                let mut name = l.name.clone();
                let mut n = 1;
                while used.contains(&name) {
                    name = format!("{}_{n}", l.name);
                    n += 1;
                }
                used.insert(name.clone());
                writeln!(
                    out,
                    "{ind}    {};",
                    emit_decl(&l.var_type, &sv_id(&name), resolver)
                )
                .unwrap();
                r.instances.remove(&l.id);
                r.variables.insert(l.id, (name, l.var_type.clone()));
            }
            crate::Binding::ForIterator(id, name) => {
                r.variables.insert(id, (name, HirType::Int(32)));
            }
        }
    }
    for (i, stmt) in func.body.iter().enumerate() {
        match stmt {
            // A trailing expression is the function's value
            HirStatement::Expression(e)
                if i + 1 == func.body.len() && func.return_type.is_some() =>
            {
                writeln!(out, "{ind}    return {};", emit_expr(e, &r)).unwrap();
            }
            _ => emit_sv_statement(out, stmt, &r, level + 1, false),
        }
    }
    writeln!(out, "{ind}endfunction").unwrap();
    writeln!(out).unwrap();
}

/// The net in the parent that carries output `port` of instance `inst`
fn instance_output_net(inst: &str, port: &str, resolver: &NameResolver) -> String {
    resolver
        .instance_nets
        .get(&(inst.to_string(), port.to_string()))
        .cloned()
        .unwrap_or_else(|| format!("{inst}_{port}"))
}

/// The output ports of `inst`'s entity that its port map does not connect
fn instance_open_outputs<'a>(inst: &HirInstance, resolver: &'a NameResolver) -> Vec<&'a HirPort> {
    resolver
        .entity_ports
        .get(&inst.entity)
        .map(|ports| {
            ports
                .iter()
                .filter(|p| matches!(p.direction, HirPortDirection::Output))
                .filter(|p| !inst.connections.iter().any(|c| c.port == p.name))
                .collect()
        })
        .unwrap_or_default()
}

fn emit_sv_statement(
    out: &mut String,
    stmt: &HirStatement,
    resolver: &NameResolver,
    level: usize,
    is_sequential: bool,
) {
    let ind = indent(level);
    match stmt {
        HirStatement::Assignment(assign) => {
            emit_comments(out, &assign.comments, "//", &ind);
            let lhs = emit_lvalue(&assign.lhs, resolver);
            let rhs = emit_value_for(
                lvalue_type(&assign.lhs, resolver).as_ref(),
                &assign.rhs,
                resolver,
            );
            // A `let` variable is procedure-local: assigned immediately
            let local = matches!(assign.lhs, HirLValue::Variable(_));
            let op = if is_sequential && !local { "<=" } else { "=" };
            writeln!(out, "{ind}{lhs} {op} {rhs};").unwrap();
        }
        HirStatement::If(if_stmt) => {
            let cond = emit_expr(&if_stmt.condition, resolver);
            writeln!(out, "{ind}if ({cond}) begin").unwrap();
            for s in &if_stmt.then_statements {
                emit_sv_statement(out, s, resolver, level + 1, is_sequential);
            }
            if let Some(ref else_stmts) = if_stmt.else_statements {
                writeln!(out, "{ind}end else begin").unwrap();
                for s in else_stmts {
                    emit_sv_statement(out, s, resolver, level + 1, is_sequential);
                }
            }
            writeln!(out, "{ind}end").unwrap();
        }
        HirStatement::Match(match_stmt) => {
            let sel = emit_expr(&match_stmt.expr, resolver);
            let simple = match_stmt
                .arms
                .iter()
                .all(|arm| arm.guard.is_none() && pattern_is_case_label(&arm.pattern, resolver));
            if simple {
                // First matching arm wins, as in a `case`
                writeln!(out, "{ind}case ({sel})").unwrap();
                for arm in &match_stmt.arms {
                    let pat = emit_sv_pattern(&arm.pattern, resolver);
                    writeln!(out, "{ind}    {pat}: begin").unwrap();
                    for s in &arm.statements {
                        emit_sv_statement(out, s, resolver, level + 2, is_sequential);
                    }
                    writeln!(out, "{ind}    end").unwrap();
                }
                writeln!(out, "{ind}endcase").unwrap();
            } else {
                // Guards and data-carrying variants: an if / else-if chain,
                // each arm's bindings read from the matched value
                let mut first = true;
                let mut closed = false;
                for arm in &match_stmt.arms {
                    let test = pattern_test(&arm.pattern, &sel, resolver);
                    let arm_resolver = test.bind(resolver);
                    let mut conds: Vec<String> = test.condition.into_iter().collect();
                    if let Some(g) = &arm.guard {
                        conds.push(emit_expr(g, &arm_resolver));
                    }
                    let kw = if first { "if" } else { "end else if" };
                    if conds.is_empty() {
                        if first {
                            writeln!(out, "{ind}begin").unwrap();
                        } else {
                            writeln!(out, "{ind}end else begin").unwrap();
                        }
                    } else {
                        writeln!(out, "{ind}{kw} ({}) begin", conds.join(" && ")).unwrap();
                    }
                    for s in &arm.statements {
                        emit_sv_statement(out, s, &arm_resolver, level + 1, is_sequential);
                    }
                    first = false;
                    if conds.is_empty() {
                        writeln!(out, "{ind}end").unwrap();
                        closed = true;
                        break;
                    }
                }
                if !first && !closed {
                    writeln!(out, "{ind}end").unwrap();
                }
            }
        }
        HirStatement::Let(let_stmt) => {
            // Declared at module level; bound here, immediately (blocking)
            let val = emit_expr(&let_stmt.value, resolver);
            writeln!(
                out,
                "{ind}{} = {val};",
                sv_id(resolver.variable_name(let_stmt.id))
            )
            .unwrap();
        }
        HirStatement::Return(expr) => {
            if let Some(ref e) = expr {
                writeln!(out, "{ind}return {};", emit_expr(e, resolver)).unwrap();
            } else {
                writeln!(out, "{ind}return;").unwrap();
            }
        }
        HirStatement::Expression(expr) => {
            writeln!(out, "{ind}{};", emit_expr(expr, resolver)).unwrap();
        }
        HirStatement::For(for_stmt) => {
            let start = emit_expr(&for_stmt.range.start, resolver);
            let end = emit_expr(&for_stmt.range.end, resolver);
            let op = if for_stmt.range.inclusive { "<=" } else { "<" };
            writeln!(
                out,
                "{ind}for (int {} = {start}; {} {op} {end}; {}++) begin",
                for_stmt.iterator, for_stmt.iterator, for_stmt.iterator
            )
            .unwrap();
            for s in &for_stmt.body {
                emit_sv_statement(out, s, resolver, level + 1, is_sequential);
            }
            writeln!(out, "{ind}end").unwrap();
        }
        HirStatement::Block(stmts) => {
            writeln!(out, "{ind}begin").unwrap();
            for s in stmts {
                emit_sv_statement(out, s, resolver, level + 1, is_sequential);
            }
            writeln!(out, "{ind}end").unwrap();
        }
        HirStatement::GenerateFor(gen) => {
            let start = emit_expr(&gen.range.start, resolver);
            let end = emit_expr(&gen.range.end, resolver);
            let op = if gen.range.inclusive { "<=" } else { "<" };
            writeln!(
                out,
                "{ind}for (genvar {} = {start}; {} {op} {end}; {}++) begin",
                gen.iterator, gen.iterator, gen.iterator
            )
            .unwrap();
            emit_sv_generate_body(out, &gen.body, resolver, level + 1);
            writeln!(out, "{ind}end").unwrap();
        }
        HirStatement::GenerateIf(gen) => {
            let cond = emit_expr(&gen.condition, resolver);
            writeln!(out, "{ind}if ({cond}) begin").unwrap();
            emit_sv_generate_body(out, &gen.then_body, resolver, level + 1);
            if let Some(ref else_body) = gen.else_body {
                writeln!(out, "{ind}end else begin").unwrap();
                emit_sv_generate_body(out, else_body, resolver, level + 1);
            }
            writeln!(out, "{ind}end").unwrap();
        }
        HirStatement::Assert(assert_stmt) => {
            let _scope = AssertionScope::enter(resolver);
            let cond = emit_expr(&assert_stmt.condition, resolver);
            let severity_fn = match assert_stmt.severity {
                HirAssertionSeverity::Info => "$info",
                HirAssertionSeverity::Warning => "$warning",
                HirAssertionSeverity::Error => "$error",
                HirAssertionSeverity::Fatal => "$fatal",
            };
            if let Some(ref msg) = assert_stmt.message {
                writeln!(out, "{ind}assert({cond}) else {severity_fn}(\"{msg}\");").unwrap();
            } else {
                writeln!(
                    out,
                    "{ind}assert({cond}) else {severity_fn}(\"Assertion failed\");"
                )
                .unwrap();
            }
        }
        HirStatement::Assume(assume_stmt) => {
            let _scope = AssertionScope::enter(resolver);
            let cond = emit_expr(&assume_stmt.condition, resolver);
            if let Some(ref msg) = assume_stmt.message {
                writeln!(out, "{ind}assume({cond}); // {msg}").unwrap();
            } else {
                writeln!(out, "{ind}assume({cond});").unwrap();
            }
        }
        HirStatement::Cover(cover_stmt) => {
            let _scope = AssertionScope::enter(resolver);
            let cond = emit_expr(&cover_stmt.condition, resolver);
            if let Some(ref msg) = cover_stmt.message {
                writeln!(out, "{ind}cover({cond}); // {msg}").unwrap();
            } else {
                writeln!(out, "{ind}cover({cond});").unwrap();
            }
        }
        _ => {
            writeln!(out, "{ind}// unsupported statement").unwrap();
        }
    }
}

/// Emit a top-level immediate assertion, assumption or cover as a deferred
/// immediate check (`assert final (c) else $error("msg");`)
fn emit_sv_deferred_check(
    out: &mut String,
    stmt: &HirStatement,
    resolver: &NameResolver,
    level: usize,
) {
    let ind = indent(level);
    // Messages keep the escapes of their source string literal, which
    // SystemVerilog strings share
    match stmt {
        HirStatement::Assert(assert_stmt) => {
            let _scope = AssertionScope::enter(resolver);
            let cond = emit_expr(&assert_stmt.condition, resolver);
            let severity_fn = match assert_stmt.severity {
                HirAssertionSeverity::Info => "$info",
                HirAssertionSeverity::Warning => "$warning",
                HirAssertionSeverity::Error => "$error",
                HirAssertionSeverity::Fatal => "$fatal",
            };
            match &assert_stmt.message {
                Some(msg) => {
                    writeln!(
                        out,
                        "{ind}assert final ({cond}) else {severity_fn}(\"{msg}\");"
                    )
                }
                None => writeln!(out, "{ind}assert final ({cond});"),
            }
            .unwrap();
        }
        HirStatement::Assume(assume_stmt) => {
            let _scope = AssertionScope::enter(resolver);
            let cond = emit_expr(&assume_stmt.condition, resolver);
            match &assume_stmt.message {
                Some(msg) => writeln!(out, "{ind}assume final ({cond}) else $error(\"{msg}\");"),
                None => writeln!(out, "{ind}assume final ({cond});"),
            }
            .unwrap();
        }
        HirStatement::Cover(cover_stmt) => {
            let _scope = AssertionScope::enter(resolver);
            let cond = emit_expr(&cover_stmt.condition, resolver);
            match &cover_stmt.message {
                Some(msg) => writeln!(out, "{ind}cover final ({cond}) $info(\"{msg}\");"),
                None => writeln!(out, "{ind}cover final ({cond});"),
            }
            .unwrap();
        }
        _ => {}
    }
}

/// Emit an SVA property expression.
fn emit_sv_property(prop: &HirProperty, resolver: &NameResolver) -> String {
    let group = |p: &HirProperty| match p {
        HirProperty::Sequence(seq) => emit_sv_sequence_operand(seq, resolver),
        _ => format!("({})", emit_sv_property(p, resolver)),
    };
    match prop {
        HirProperty::Sequence(seq) => emit_sv_sequence(seq, resolver),
        HirProperty::Implication {
            antecedent,
            consequent,
            overlapping,
        } => {
            let op = if *overlapping { "|->" } else { "|=>" };
            format!(
                "{} {op} {}",
                emit_sv_sequence_operand(antecedent, resolver),
                group(consequent)
            )
        }
        HirProperty::And(a, b) => format!("{} and {}", group(a), group(b)),
        HirProperty::Or(a, b) => format!("{} or {}", group(a), group(b)),
        HirProperty::Not(p) => format!("not {}", group(p)),
        HirProperty::Always(p) => format!("always {}", group(p)),
        HirProperty::Eventually(p) => format!("s_eventually {}", group(p)),
        HirProperty::Until {
            left,
            right,
            strong,
        } => {
            let op = if *strong { "s_until" } else { "until" };
            format!("{} {op} {}", group(left), group(right))
        }
    }
}

/// An SVA cycle range: `3`, `[1:4]`, `[1:$]`
fn emit_sv_cycle_range(range: &HirCycleRange) -> String {
    match range.max {
        Some(max) if max == range.min => format!("{max}"),
        Some(max) => format!("[{}:{max}]", range.min),
        None => format!("[{}:$]", range.min),
    }
}

/// Emit an SVA sequence.
fn emit_sv_sequence(seq: &HirSequence, resolver: &NameResolver) -> String {
    match seq {
        HirSequence::Boolean(expr) => emit_expr(expr, resolver),
        HirSequence::Delay {
            before,
            delay,
            after,
        } => {
            let after = emit_sv_sequence_operand(after, resolver);
            let delay = emit_sv_cycle_range(delay);
            match before {
                Some(before) => format!("{} ##{delay} {after}", emit_sv_sequence(before, resolver)),
                None => format!("##{delay} {after}"),
            }
        }
        HirSequence::Repetition {
            sequence,
            kind,
            count,
        } => {
            let op = match kind {
                HirRepetitionKind::Consecutive => "*",
                HirRepetitionKind::Goto => "->",
                HirRepetitionKind::NonConsecutive => "=",
            };
            let count = match count.max {
                Some(max) if max == count.min => format!("{max}"),
                Some(max) => format!("{}:{max}", count.min),
                None => format!("{}:$", count.min),
            };
            format!(
                "{}[{op}{count}]",
                emit_sv_sequence_operand(sequence, resolver)
            )
        }
        HirSequence::Intersect(a, b) => format!(
            "{} intersect {}",
            emit_sv_sequence_operand(a, resolver),
            emit_sv_sequence_operand(b, resolver)
        ),
        HirSequence::Throughout {
            condition,
            sequence,
        } => format!(
            "({}) throughout {}",
            emit_expr(condition, resolver),
            emit_sv_sequence_operand(sequence, resolver)
        ),
    }
}

/// Emit an SVA sequence as an operand of another operator: in parentheses
fn emit_sv_sequence_operand(seq: &HirSequence, resolver: &NameResolver) -> String {
    format!("({})", emit_sv_sequence(seq, resolver))
}

/// Emit a clock edge specification for SVA.
fn emit_sv_clock_edge(edge: &HirClockEdge, resolver: &NameResolver) -> String {
    match edge {
        HirClockEdge::Posedge(expr) => format!("posedge {}", emit_expr(expr, resolver)),
        HirClockEdge::Negedge(expr) => format!("negedge {}", emit_expr(expr, resolver)),
        HirClockEdge::Edge(expr) => emit_expr(expr, resolver),
    }
}

/// The vendor's own module that a vendor IP wrapper instantiates
fn vendor_ip_module_name(config: &VendorIpConfig) -> String {
    // Xilinx Parameterized Macros live under an `xpm_` prefix
    if config.vendor == VendorType::Xilinx
        && config.library.as_deref() == Some("xpm")
        && !config.ip_name.starts_with("xpm_")
    {
        return format!("xpm_{}", config.ip_name);
    }
    config.ip_name.clone()
}

/// The name an entity's module is written out under. A vendor primitive
/// declared under its own name (`ODDRX4`, so a design instantiates it by that
/// name) wraps the vendor's module of the same name; the wrapper takes a
/// suffix so it does not define, and then instantiate, itself, and the vendor
/// library still provides the primitive.
fn sv_module_name(entity: &HirEntity) -> String {
    match &entity.vendor_ip_config {
        Some(config) if !config.black_box && vendor_ip_module_name(config) == entity.name => {
            format!("{}_wrap", entity.name)
        }
        _ => entity.name.clone(),
    }
}

/// Entities instantiated only inside vendor primitives' simulation models
/// (directly, or through other such entities). A vendor IP entity is written
/// as a wrapper around the vendor's primitive, so nothing in the output
/// instantiates them.
fn model_only_entities(hir: &Hir) -> std::collections::HashSet<EntityId> {
    fn body_instances<'a>(body: &'a HirGenerateBody, out: &mut Vec<&'a HirInstance>) {
        out.extend(&body.instances);
        statement_instances(&body.generate_stmts, out);
    }
    fn statement_instances<'a>(stmts: &'a [HirStatement], out: &mut Vec<&'a HirInstance>) {
        for stmt in stmts {
            match stmt {
                HirStatement::GenerateFor(g) => body_instances(&g.body, out),
                HirStatement::GenerateIf(g) => {
                    body_instances(&g.then_body, out);
                    if let Some(e) = &g.else_body {
                        body_instances(e, out);
                    }
                }
                HirStatement::GenerateMatch(g) => {
                    for arm in &g.arms {
                        body_instances(&arm.body, out);
                    }
                }
                _ => {}
            }
        }
    }
    // (parent entity, instantiated entity)
    let mut edges: Vec<(EntityId, EntityId)> = Vec::new();
    for imp in &hir.implementations {
        let mut insts: Vec<&HirInstance> = imp.instances.iter().collect();
        statement_instances(&imp.statements, &mut insts);
        edges.extend(insts.iter().map(|i| (imp.entity, i.entity)));
    }
    let is_vendor = |id: EntityId| {
        hir.entities
            .iter()
            .any(|e| e.id == id && e.vendor_ip_config.is_some())
    };
    let mut model_only = std::collections::HashSet::new();
    loop {
        let mut changed = false;
        for entity in &hir.entities {
            if model_only.contains(&entity.id) {
                continue;
            }
            let mut parents = edges
                .iter()
                .filter(|(_, child)| *child == entity.id)
                .map(|(parent, _)| *parent)
                .peekable();
            if parents.peek().is_none() {
                continue;
            }
            if parents.all(|p| is_vendor(p) || model_only.contains(&p)) {
                model_only.insert(entity.id);
                changed = true;
            }
        }
        if !changed {
            return model_only;
        }
    }
}

/// Emit a vendor IP wrapper module body.
fn emit_sv_vendor_ip_wrapper(
    out: &mut String,
    entity: &HirEntity,
    config: &VendorIpConfig,
    _resolver: &NameResolver,
    level: usize,
) {
    let ind = indent(level);
    let vendor_name = match config.vendor {
        VendorType::Xilinx => "Xilinx (AMD)",
        VendorType::Intel => "Intel (Altera)",
        VendorType::Lattice => "Lattice",
        VendorType::Generic => "Generic",
    };
    writeln!(out, "{ind}// Vendor IP Wrapper: {}", config.ip_name).unwrap();
    writeln!(out, "{ind}// Vendor: {vendor_name}").unwrap();
    if let Some(ref lib) = config.library {
        writeln!(out, "{ind}// Library: {lib}").unwrap();
    }
    if let Some(ref ver) = config.version {
        writeln!(out, "{ind}// Version: {ver}").unwrap();
    }
    writeln!(out, "{ind}// Generated by Skalp - do not edit manually").unwrap();
    writeln!(out).unwrap();

    if config.black_box {
        writeln!(
            out,
            "{ind}// Black-box module - implementation provided externally"
        )
        .unwrap();
        return;
    }

    // Build port mapping (entity_port -> ip_port)
    let port_map: std::collections::HashMap<&str, &str> = config
        .port_map
        .iter()
        .map(|(e, ip)| (e.as_str(), ip.as_str()))
        .collect();

    // `LOC` on a Lattice primitive is SKALP's placement of it (a PLL's
    // corner), not a parameter of the vendor's module
    let is_placement = |key: &str| config.vendor == VendorType::Lattice && key == "LOC";
    if let Some((_, loc)) = config.parameters.iter().find(|(k, _)| is_placement(k)) {
        writeln!(out, "{ind}// placed by SKALP at {loc}").unwrap();
    }

    // IP instantiation
    write!(out, "{ind}{}", vendor_ip_module_name(config)).unwrap();

    // Parameters: the attribute's own, or else the entity's generics passed
    // through by name
    let mut params: Vec<String> = config
        .parameters
        .iter()
        .filter(|(key, _)| !is_placement(key))
        .map(|(key, value)| format!(".{key}({value})"))
        .collect();
    if params.is_empty() {
        params = entity
            .generics
            .iter()
            .filter(|g| {
                matches!(
                    g.param_type,
                    HirGenericType::Const(_) | HirGenericType::Width
                )
            })
            .map(|g| format!(".{0}({0})", g.name))
            .collect();
    }
    if !params.is_empty() {
        writeln!(out, " #(").unwrap();
        for (i, param) in params.iter().enumerate() {
            let sep = if i + 1 < params.len() { "," } else { "" };
            writeln!(out, "{ind}    {param}{sep}").unwrap();
        }
        write!(out, "{ind})").unwrap();
    }

    writeln!(out, " {}_inst (", entity.name).unwrap();

    // Port connections (a simulation model's own clock is not a port of the
    // primitive)
    let mut connections = Vec::new();

    for port in entity
        .ports
        .iter()
        .filter(|p| !config.sim_clocks.contains(&p.name))
    {
        let ip_port = port_map
            .get(port.name.as_str())
            .copied()
            .unwrap_or(&port.name);
        connections.push(format!("{ind}    .{ip_port}({})", port.name));
    }

    // Tie-low ports
    for port in &config.tie_low {
        connections.push(format!("{ind}    .{port}(1'b0)"));
    }

    // Tie-high ports
    for port in &config.tie_high {
        connections.push(format!("{ind}    .{port}(1'b1)"));
    }

    // Unconnected ports
    for port in &config.unconnected {
        connections.push(format!("{ind}    .{port}()"));
    }

    for (i, conn) in connections.iter().enumerate() {
        let sep = if i + 1 < connections.len() { "," } else { "" };
        writeln!(out, "{conn}{sep}").unwrap();
    }
    writeln!(out, "{ind});").unwrap();
}

/// TRIAGE #5: `#[cdc]` is a VERIFICATION annotation over the user's
/// hand-written synchronizer — it must not synthesize hardware. The old
/// emitter declared a sync-reg scaffold (never clocked) and aliased the
/// signal to its last stage, multi-driving the user's own assignments.
/// Emit documentation only; the ASYNC_REG attribute is added at the
/// signal's normal declaration site.
fn emit_sv_cdc_synchronizer(out: &mut String, signal: &HirSignal, level: usize) {
    let ind = indent(level);
    let Some(ref cdc) = signal.cdc_config else {
        return;
    };
    let name = &signal.name;
    let from = cdc.from_domain.as_deref().unwrap_or("src");
    let to = cdc.to_domain.as_deref().unwrap_or("dst");
    writeln!(
        out,
        "{ind}// CDC: {name} ({from} -> {to}, type={:?}, sync_stages={}) — synchronizer implemented by user logic",
        cdc.cdc_type, cdc.sync_stages
    )
    .unwrap();
}

/// Emit synthesis attributes for power intent before a signal declaration.
fn emit_sv_power_attributes(out: &mut String, signal: &HirSignal, level: usize) {
    let ind = indent(level);

    // Power domain comment
    if let Some(ref domain) = signal.power_domain {
        writeln!(out, "{ind}// Power domain: {domain}").unwrap();
    }

    if let Some(ref pc) = signal.power_config {
        if let Some(ref domain_name) = pc.domain_name {
            writeln!(out, "{ind}(* power_domain = \"{domain_name}\" *)").unwrap();
        }

        // Retention attributes
        if let Some(ref ret) = pc.retention {
            writeln!(out, "{ind}(* RETAIN = \"TRUE\" *)").unwrap();
            writeln!(out, "{ind}(* preserve = \"true\" *)").unwrap();
            writeln!(out, "{ind}(* DONT_TOUCH = \"TRUE\" *)").unwrap();
            let strategy = match ret.strategy {
                RetentionStrategy::Auto => "auto",
                RetentionStrategy::BalloonLatch => "balloon_latch",
                RetentionStrategy::ShadowRegister => "shadow_register",
            };
            writeln!(out, "{ind}// Retention strategy: {strategy}").unwrap();
            if let Some(ref save) = ret.save_signal {
                writeln!(out, "{ind}// Save signal: {save}").unwrap();
            }
            if let Some(ref restore) = ret.restore_signal {
                writeln!(out, "{ind}// Restore signal: {restore}").unwrap();
            }
        }

        // Level shifter attributes
        if let Some(ref ls) = pc.level_shift {
            writeln!(out, "{ind}(* LEVEL_SHIFTER = \"TRUE\" *)").unwrap();
            let ls_type = match ls.shifter_type {
                LevelShifterType::Auto => "auto",
                LevelShifterType::LowToHigh => "low_to_high",
                LevelShifterType::HighToLow => "high_to_low",
            };
            writeln!(out, "{ind}// Level shifter: type={ls_type}").unwrap();
            if let Some(ref from) = ls.from_domain {
                writeln!(out, "{ind}// Level shift from domain: {from}").unwrap();
            }
            if let Some(ref to) = ls.to_domain {
                writeln!(out, "{ind}// Level shift to domain: {to}").unwrap();
            }
        }

        // Isolation attributes (logic is emitted separately)
        if let Some(ref iso) = pc.isolation {
            let clamp = match iso.clamp {
                IsolationClamp::Low => "low",
                IsolationClamp::High => "high",
                IsolationClamp::Latch => "latch",
            };
            writeln!(
                out,
                "{ind}// Power Intent: {} isolation clamp={clamp}",
                signal.name
            )
            .unwrap();
            if let Some(ref en) = iso.enable_signal {
                let polarity = if iso.active_high {
                    "active-high"
                } else {
                    "active-low"
                };
                writeln!(out, "{ind}// Isolation enable: {en} ({polarity})").unwrap();
            }
        }
    }
}

/// Emit isolation mux logic for a power-isolated signal.
fn emit_sv_isolation_logic(
    out: &mut String,
    signal: &HirSignal,
    resolver: &NameResolver,
    level: usize,
) {
    let ind = indent(level);
    if let Some(ref pc) = signal.power_config {
        if let Some(ref iso) = pc.isolation {
            if let Some(ref enable) = iso.enable_signal {
                let ty = emit_type(&signal.signal_type, resolver);
                let isolated = format!("{}_isolated", signal.name);
                writeln!(out, "{ind}{ty} {isolated};").unwrap();
                let clamp_val = match iso.clamp {
                    IsolationClamp::Low => "'0",
                    IsolationClamp::High => "'1",
                    IsolationClamp::Latch => {
                        // Latch: no clamp, just comment
                        writeln!(
                            out,
                            "{ind}// Latch isolation: {isolated} holds last value when {enable} active"
                        )
                        .unwrap();
                        return;
                    }
                };
                if iso.active_high {
                    writeln!(
                        out,
                        "{ind}assign {isolated} = {enable} ? {clamp_val} : {};",
                        signal.name
                    )
                    .unwrap();
                } else {
                    writeln!(
                        out,
                        "{ind}assign {isolated} = {enable} ? {} : {clamp_val};",
                        signal.name
                    )
                    .unwrap();
                }
            }
        }
    }
}

/// Emit a breakpoint assertion block for a signal.
fn emit_sv_breakpoint(out: &mut String, signal: &HirSignal, level: usize) {
    let ind = indent(level);
    if let Some(ref bp) = signal.breakpoint_config {
        let bp_name = bp.name.as_deref().unwrap_or(&signal.name);
        let condition = bp.condition.as_deref().unwrap_or(&signal.name);
        let msg = bp.message.as_deref().unwrap_or("triggered");

        writeln!(
            out,
            "{ind}// Breakpoint: {bp_name} (condition: {condition})"
        )
        .unwrap();

        if bp.is_error {
            writeln!(
                out,
                "{ind}always @(*) if ({condition}) begin $error(\"BREAKPOINT [{bp_name}]: {msg}\"); $stop; end"
            )
            .unwrap();
        } else {
            writeln!(
                out,
                "{ind}always @(*) if ({condition}) begin $display(\"BREAKPOINT [{bp_name}]: {msg}\"); $stop; end"
            )
            .unwrap();
        }
    }
}

/// Emit an SVA formal verification block.
fn emit_sv_formal_block(
    out: &mut String,
    fb: &HirFormalBlock,
    resolver: &NameResolver,
    level: usize,
) {
    let _scope = AssertionScope::enter(resolver);
    let ind = indent(level);
    if let Some(ref name) = fb.name {
        writeln!(out, "{ind}// Formal block: {name}").unwrap();
    }
    for fp in &fb.properties {
        // The property's class and bounds, which SVA has no syntax for
        let class = match fp.class {
            HirFormalPropertyType::Assertion => None,
            HirFormalPropertyType::Invariant => Some("invariant"),
            HirFormalPropertyType::Safety => Some("safety"),
            HirFormalPropertyType::Liveness => Some("liveness"),
        };
        let bounds = fp.bounds.as_ref().map(|b| match b.min_depth {
            Some(min) => format!("bounded depth {min}..{}", b.max_depth),
            None => format!("bounded depth {}", b.max_depth),
        });
        let notes: Vec<&str> = class.into_iter().chain(bounds.as_deref()).collect();
        if !notes.is_empty() {
            writeln!(out, "{ind}// {}", notes.join(", ")).unwrap();
        }
        let mut body = format!("@({})", emit_sv_clock_edge(&fp.clock, resolver));
        if let Some(disable) = &fp.disable_iff {
            write!(body, " disable iff ({})", emit_expr(disable, resolver)).unwrap();
        }
        write!(body, " {}", emit_sv_property(&fp.property, resolver)).unwrap();
        let kw = match fp.kind {
            HirAssertionKind::Assert => "assert",
            HirAssertionKind::Assume => "assume",
            HirAssertionKind::Cover => "cover",
        };
        let label = fp
            .name
            .as_ref()
            .map(|name| format!("{name}: "))
            .unwrap_or_default();
        // The message keeps the escapes of its source string literal, which
        // SystemVerilog strings share
        let action = match (&fp.message, fp.kind) {
            (Some(msg), HirAssertionKind::Assert | HirAssertionKind::Assume) => {
                format!(" else $error(\"{msg}\")")
            }
            (Some(msg), HirAssertionKind::Cover) => format!(" $info(\"{msg}\")"),
            (None, _) => String::new(),
        };
        writeln!(out, "{ind}{label}{kw} property ({body}){action};").unwrap();
    }
}

/// Emit a covergroup and its instance.
fn emit_sv_covergroup(out: &mut String, cg: &HirCovergroup, resolver: &NameResolver, level: usize) {
    let _scope = AssertionScope::enter(resolver);
    let ind = indent(level);
    let inner = indent(level + 1);
    writeln!(
        out,
        "{ind}covergroup {}_cg @({});",
        cg.name,
        emit_sv_clock_edge(&cg.sampling_event, resolver)
    )
    .unwrap();
    for cp in &cg.coverpoints {
        let expr = emit_expr(&cp.expression, resolver);
        if cp.bins.is_empty() {
            writeln!(out, "{inner}{}: coverpoint {expr};", cp.name).unwrap();
            continue;
        }
        writeln!(out, "{inner}{}: coverpoint {expr} {{", cp.name).unwrap();
        for bins in &cp.bins {
            let kw = match bins.bins_type {
                HirBinsType::Regular => "bins",
                HirBinsType::Ignore => "ignore_bins",
                HirBinsType::Illegal => "illegal_bins",
            };
            let values = match bins.values.as_slice() {
                [HirBinsValue::Default] => "default".to_string(),
                values => {
                    let items: Vec<_> = values
                        .iter()
                        .map(|v| match v {
                            HirBinsValue::Value(v) => emit_expr(v, resolver),
                            HirBinsValue::Range(low, high) => format!(
                                "[{}:{}]",
                                emit_expr(low, resolver),
                                emit_expr(high, resolver)
                            ),
                            HirBinsValue::Default => "default".to_string(),
                        })
                        .collect();
                    format!("{{{}}}", items.join(", "))
                }
            };
            let shape = match &bins.shape {
                HirBinsShape::Single => String::new(),
                HirBinsShape::PerValue => "[]".to_string(),
                HirBinsShape::Split(count) => format!("[{}]", emit_expr(count, resolver)),
            };
            writeln!(out, "{inner}    {kw} {}{shape} = {values};", bins.name).unwrap();
        }
        writeln!(out, "{inner}}}").unwrap();
    }
    for cross in &cg.crosses {
        writeln!(
            out,
            "{inner}{}: cross {};",
            cross.name,
            cross.coverpoints.join(", ")
        )
        .unwrap();
    }
    writeln!(out, "{ind}endgroup").unwrap();
    writeln!(out, "{ind}{0}_cg {0} = new();", cg.name).unwrap();
}

fn emit_sv_generate_body(
    out: &mut String,
    body: &HirGenerateBody,
    resolver: &NameResolver,
    level: usize,
) {
    for signal in &body.signals {
        let ind = indent(level);
        emit_comments(out, &signal.comments, "//", &ind);
        writeln!(
            out,
            "{ind}{};",
            emit_decl(&signal.signal_type, &sv_id(&signal.name), resolver)
        )
        .unwrap();
    }
    for inst in &body.instances {
        emit_sv_instance(out, inst, resolver, level);
    }
    for eb in &body.event_blocks {
        emit_always_block(out, eb, resolver, level, None);
    }
    for assign in &body.assignments {
        let ind = indent(level);
        emit_comments(out, &assign.comments, "//", &ind);
        let lhs = emit_lvalue(&assign.lhs, resolver);
        let rhs = emit_value_for(
            lvalue_type(&assign.lhs, resolver).as_ref(),
            &assign.rhs,
            resolver,
        );
        writeln!(out, "{ind}assign {lhs} = {rhs};").unwrap();
    }
    for stmt in &body.generate_stmts {
        emit_sv_statement(out, stmt, resolver, level, false);
    }
}

/// A `case` label for a pattern [`pattern_is_case_label`] accepts
fn emit_sv_pattern(pat: &HirPattern, resolver: &NameResolver) -> String {
    match pat {
        HirPattern::Literal(lit) => emit_sv_literal(lit),
        HirPattern::Variable(name) if names_value(name, resolver) => sv_id(name),
        HirPattern::Path(enum_name, variant) => {
            emit_enum_variant(enum_name, variant, &[], resolver)
        }
        _ => "default".to_string(),
    }
}

/// Whether a pattern is a plain `case` label: a literal, a variant of an
/// enum without data, or a catch-all that binds nothing
fn pattern_is_case_label(pat: &HirPattern, resolver: &NameResolver) -> bool {
    match pat {
        HirPattern::Literal(_) | HirPattern::Wildcard => true,
        HirPattern::Variable(name) => names_value(name, resolver),
        HirPattern::Path(enum_name, _) => resolver
            .enums
            .get(enum_name)
            .is_none_or(|e| !enum_has_payloads(e)),
        _ => false,
    }
}

/// Whether a name in a pattern is a value of the module (a signal, port
/// or constant: `IDLE` after `signal IDLE: nat[2] = 0`), which the pattern
/// compares with, as MIR lowering does, rather than a new binding
fn names_value(name: &str, resolver: &NameResolver) -> bool {
    resolver.signals.values().any(|(n, _)| n == name)
        || resolver.ports.values().any(|(n, _)| n == name)
        || resolver.constants.values().any(|(n, _)| n == name)
}

/// What matching a pattern against a value tests, and what it binds
struct PatternTest {
    /// None: the pattern always matches
    condition: Option<String>,
    /// Variables the pattern binds, with the part of the value each reads
    bindings: Vec<(VariableId, String)>,
}

impl PatternTest {
    /// `resolver` with this pattern's bindings read in place
    fn bind(&self, resolver: &NameResolver) -> NameResolver {
        let mut r = resolver.clone();
        for (id, value) in &self.bindings {
            let ty = r
                .variables
                .get(id)
                .map(|(_, t)| t.clone())
                .unwrap_or(HirType::Bit(32));
            r.instances.remove(id);
            r.variables.insert(*id, (format!("({value})"), ty));
        }
        r
    }
}

fn pattern_test(pat: &HirPattern, sel: &str, resolver: &NameResolver) -> PatternTest {
    let none = |condition| PatternTest {
        condition,
        bindings: Vec::new(),
    };
    match pat {
        HirPattern::Variable(name) if names_value(name, resolver) => {
            none(Some(format!("{sel} == {}", sv_id(name))))
        }
        HirPattern::Wildcard | HirPattern::Variable(_) => none(None),
        HirPattern::Literal(lit) => none(Some(format!("{sel} == {}", emit_sv_literal(lit)))),
        HirPattern::Path(enum_name, variant) => match resolver.enums.get(enum_name) {
            Some(e) if enum_has_payloads(e) => {
                let idx = e
                    .variants
                    .iter()
                    .position(|v| &v.name == variant)
                    .unwrap_or(0);
                let tb = enum_tag_bits(e.variants.len());
                none(Some(format!("{sel}[{}:0] == {tb}'d{idx}", tb - 1)))
            }
            _ => none(Some(format!(
                "{sel} == {}",
                emit_enum_variant(enum_name, variant, &[], resolver)
            ))),
        },
        HirPattern::TupleVariant(enum_name, variant, fields) => {
            let Some(e) = resolver.enums.get(enum_name) else {
                return none(Some(
                    "1'b0 /* unsupported: pattern of unknown enum */".into(),
                ));
            };
            let idx = e
                .variants
                .iter()
                .position(|v| &v.name == variant)
                .unwrap_or(0);
            let tb = enum_tag_bits(e.variants.len());
            let data = e.variants[idx].associated_data.clone().unwrap_or_default();
            let mut bindings = Vec::new();
            let mut offset = tb;
            for ((_, id), ty) in fields.iter().zip(data.iter()) {
                let w = scalar_width(ty).unwrap_or(32);
                bindings.push((*id, format!("{sel}[{offset} +: {w}]")));
                offset += w;
            }
            PatternTest {
                condition: Some(format!("{sel}[{}:0] == {tb}'d{idx}", tb - 1)),
                bindings,
            }
        }
        HirPattern::Tuple(_) => none(Some("1'b0 /* unsupported: tuple pattern */".into())),
    }
}

fn emit_sv_literal(lit: &HirLiteral) -> String {
    match lit {
        // An unsized literal is 32 bits: a wider value carries its width
        HirLiteral::Integer(n) if *n > u64::from(u32::MAX) => format!("64'd{n}"),
        HirLiteral::Integer(n) => n.to_string(),
        HirLiteral::Boolean(b) => {
            if *b {
                "1'b1".to_string()
            } else {
                "1'b0".to_string()
            }
        }
        // Hardware has no real numbers: a float literal is the IEEE 754
        // single-precision bit pattern, as the MIR backend writes it
        HirLiteral::Float(f) => format!("32'h{:08X}", (*f as f32).to_bits()),
        HirLiteral::String(s) => format!("\"{s}\""),
        HirLiteral::BitVector(bits) => {
            let width = bits.len();
            let mut s = format!("{width}'b");
            for b in bits.iter().rev() {
                s.push(if *b { '1' } else { '0' });
            }
            s
        }
    }
}

/// Marks the resolver as inside a verification construct until dropped
struct AssertionScope<'a> {
    resolver: &'a NameResolver,
    saved: bool,
}

impl<'a> AssertionScope<'a> {
    fn enter(resolver: &'a NameResolver) -> Self {
        let saved = resolver.in_assertion.replace(true);
        Self { resolver, saved }
    }
}

impl Drop for AssertionScope<'_> {
    fn drop(&mut self) {
        self.resolver.in_assertion.set(self.saved);
    }
}

/// The width an arithmetic operator has in hardware. On `bit<N>` operands
/// `+`, `-` and `*` are the stdlib operator traits (`impl Add for bit<N>`
/// and so on), which keep the operand width (`+`, `-`) or give a 2N-bit
/// product (`*`), unlike SystemVerilog, whose width comes from the context.
/// This follows the MIR lowering's choice of operator (left operand's type,
/// not in assertions, not `#[impl_style::primitive]`).
enum OperatorWidth {
    Keep(u32),
    Product(u32),
}

fn operator_width(bin: &HirBinaryExpr, resolver: &NameResolver) -> Option<OperatorWidth> {
    if bin.impl_style == ImplStyle::Primitive || resolver.in_assertion.get() {
        return None;
    }
    let n = match operator_type(&bin.left, resolver)? {
        HirType::Bit(n) => n,
        _ => return None,
    };
    match bin.op {
        HirBinaryOp::Add | HirBinaryOp::Sub => Some(OperatorWidth::Keep(n)),
        // Wider multipliers stay primitive (see the MIR lowering, TRIAGE #32)
        HirBinaryOp::Mul if n * 2 < 128 => Some(OperatorWidth::Product(n)),
        _ => None,
    }
}

/// Width of `a +: b`: one bit more than the wider operand. An unsized
/// integer literal takes the other operand's width.
fn widen_add_width(bin: &HirBinaryExpr, resolver: &NameResolver) -> Option<u32> {
    if !matches!(bin.op, HirBinaryOp::WidenAdd) {
        return None;
    }
    let width = |e: &HirExpression| match e {
        HirExpression::Literal(HirLiteral::Integer(_)) => None,
        _ => operator_type(e, resolver).as_ref().and_then(scalar_width),
    };
    let w = match (width(&bin.left), width(&bin.right)) {
        (Some(l), Some(r)) => l.max(r),
        (Some(w), None) | (None, Some(w)) => w,
        (None, None) => return None,
    };
    Some(w + 1)
}

/// The type the MIR lowering infers for an operator's left operand
fn operator_type(expr: &HirExpression, resolver: &NameResolver) -> Option<HirType> {
    match expr {
        HirExpression::Literal(lit) => match lit {
            HirLiteral::Integer(_) => Some(HirType::Bit(32)),
            HirLiteral::Boolean(_) => Some(HirType::Bool),
            HirLiteral::Float(_) => Some(HirType::Float32),
            HirLiteral::String(_) => None,
            HirLiteral::BitVector(bits) => Some(HirType::Bit(bits.len() as u32)),
        },
        HirExpression::Signal(id) => resolver.signals.get(id).map(|(_, t)| t.clone()),
        HirExpression::Port(id) => resolver.ports.get(id).map(|(_, t)| t.clone()),
        HirExpression::Variable(id) => resolver.variables.get(id).map(|(_, t)| t.clone()),
        HirExpression::Constant(id) => Some(
            resolver
                .constants
                .get(id)
                .map(|(_, t)| t.clone())
                .unwrap_or(HirType::Bit(32)),
        ),
        HirExpression::Binary(b) if matches!(b.op, HirBinaryOp::WidenAdd) => {
            let width =
                |e: &HirExpression| operator_type(e, resolver).as_ref().and_then(scalar_width);
            match (width(&b.left), width(&b.right)) {
                (Some(l), Some(r)) => Some(HirType::Bit(l.max(r) + 1)),
                _ => operator_type(&b.left, resolver),
            }
        }
        HirExpression::Binary(b) => operator_type(&b.left, resolver),
        HirExpression::Index(base, _) => operator_type(base, resolver).map(|t| match t {
            HirType::Array(elem, _)
            | HirType::ArrayExpr(elem, _)
            | HirType::Vec2(elem)
            | HirType::Vec3(elem)
            | HirType::Vec4(elem) => *elem,
            _ => HirType::Bit(1),
        }),
        HirExpression::Range(base, hi, lo) => {
            use skalp_frontend::const_eval::{ConstEvaluator, ConstValue};
            let mut eval = ConstEvaluator::new();
            if let (Ok(ConstValue::Nat(h)), Ok(ConstValue::Nat(l))) = (eval.eval(hi), eval.eval(lo))
            {
                return Some(HirType::Bit((h - l + 1) as u32));
            }
            // As the MIR lowering: a range it can't size counts as 32 bits
            operator_type(base, resolver).map(|_| HirType::Bit(32))
        }
        HirExpression::Cast(c) => Some(c.target_type.clone()),
        HirExpression::Call(call) => resolver.function_returns.get(&call.function).cloned(),
        HirExpression::FieldAccess { base, field } => match operator_type(base, resolver)? {
            HirType::Struct(st) => st
                .fields
                .iter()
                .find(|f| &f.name == field)
                .map(|f| f.field_type.clone()),
            HirType::Tuple(elements) => field
                .parse::<usize>()
                .ok()
                .and_then(|i| elements.get(i).cloned()),
            HirType::Vec2(e) | HirType::Vec3(e) | HirType::Vec4(e) => Some(*e),
            HirType::Array(e, _) | HirType::ArrayExpr(e, _)
                if matches!(field.as_str(), "x" | "y" | "z" | "w") =>
            {
                Some(*e)
            }
            _ => None,
        },
        _ => None,
    }
}

fn emit_expr(expr: &HirExpression, resolver: &NameResolver) -> String {
    match expr {
        HirExpression::Literal(lit) => emit_sv_literal(lit),
        HirExpression::Signal(id) => sv_id(resolver.signal_name(*id)),
        HirExpression::Port(id) => sv_id(resolver.port_name(*id)),
        HirExpression::Variable(id) => sv_id(resolver.variable_name(*id)),
        HirExpression::Constant(id) => sv_id(resolver.constant_name(*id)),
        HirExpression::GenericParam(name) => name.clone(),
        HirExpression::Binary(bin) => {
            let left = emit_expr(&bin.left, resolver);
            let right = emit_expr(&bin.right, resolver);
            let op = emit_sv_binary_op(&bin.op);
            if let Some(w) = widen_add_width(bin, resolver) {
                // `a +: b`: one bit wider than the wider operand, carry kept
                return format!("{w}'({left} {op} {right})");
            }
            match operator_width(bin, resolver) {
                // `impl Add/Sub for bit<N>`: an N-bit adder, the carry dropped
                Some(OperatorWidth::Keep(n)) => format!("{n}'({left} {op} {right})"),
                // `impl Mul for bit<N>`: an N x N multiplier, 2N-bit product
                Some(OperatorWidth::Product(n)) => {
                    format!("{}'({left} {op} {n}'({right}))", 2 * n)
                }
                None => format!("({left} {op} {right})"),
            }
        }
        HirExpression::Unary(un) => {
            let operand = emit_expr(&un.operand, resolver);
            let op = match un.op {
                HirUnaryOp::Not => "!",
                HirUnaryOp::Negate => "-",
                HirUnaryOp::BitwiseNot => "~",
                HirUnaryOp::AndReduce => "&",
                HirUnaryOp::OrReduce => "|",
                HirUnaryOp::XorReduce => "^",
            };
            format!("{op}{operand}")
        }
        HirExpression::Call(call) => {
            if let Some((enum_name, variant)) = call.function.split_once("::") {
                if resolver.enums.contains_key(enum_name) {
                    return emit_enum_variant(enum_name, variant, &call.args, resolver);
                }
            }
            if let Some(text) = emit_bit_builtin(call, resolver) {
                return text;
            }
            if let Some(text) = emit_math_builtin(call, resolver) {
                return text;
            }
            let args: Vec<_> = call.args.iter().map(|a| emit_expr(a, resolver)).collect();
            format!("{}({})", call.function, args.join(", "))
        }
        // A select of a part-select (`a[39:32][5:2]`) is not SystemVerilog:
        // it is a select of the whole, offset by the part's low bit
        HirExpression::Index(base, idx) => match base.as_ref() {
            HirExpression::Range(inner, _, low) => {
                format!(
                    "{}[{}]",
                    emit_expr(inner, resolver),
                    offset_index(low, idx, resolver)
                )
            }
            // Bit 0 of a one-bit signal, which is declared as a scalar:
            // SystemVerilog cannot select from a scalar
            _ if is_zero(idx) && is_scalar_bit(base, resolver) => emit_expr(base, resolver),
            // SystemVerilog selects only from names (`(m >> i)[0]` does not
            // parse): shift the bit down and keep one bit
            _ if !is_selectable(base) => format!(
                "1'(({}) >> ({}))",
                emit_expr(base, resolver),
                emit_expr(idx, resolver)
            ),
            _ => format!(
                "{}[{}]",
                emit_expr(base, resolver),
                emit_expr(idx, resolver)
            ),
        },
        HirExpression::Range(base, hi, lo) => match base.as_ref() {
            HirExpression::Range(inner, _, low) => {
                let folded = HirExpression::Range(
                    inner.clone(),
                    Box::new(offset_expr(low, hi)),
                    Box::new(offset_expr(low, lo)),
                );
                emit_expr(&folded, resolver)
            }
            _ if is_zero(hi) && is_zero(lo) && is_scalar_bit(base, resolver) => {
                emit_expr(base, resolver)
            }
            // A part-select of an expression: shift the low bit down and
            // keep the part's width
            _ if !is_selectable(base) => emit_part_of_expr(base, hi, lo, resolver),
            _ => format!(
                "{}[{}:{}]",
                emit_expr(base, resolver),
                emit_expr(hi, resolver),
                emit_expr(lo, resolver)
            ),
        },
        // `rst.active` / `rst.inactive`: the reset's level, by its polarity
        HirExpression::FieldAccess { base, field }
            if (field == "active" || field == "inactive")
                && reset_polarity(base, resolver).is_some() =>
        {
            let high = reset_polarity(base, resolver) == Some(true);
            let name = emit_expr(base, resolver);
            if high == (field == "active") {
                name
            } else {
                format!("!{name}")
            }
        }
        HirExpression::FieldAccess { base, field } => match base.as_ref() {
            // An instance's output: read through the net its port drives
            HirExpression::Variable(id) if resolver.instance_name(*id).is_some() => {
                instance_output_net(
                    resolver.instance_name(*id).unwrap_or_default(),
                    field,
                    resolver,
                )
            }
            // A tuple element (`t.0`): the struct member `_0`
            _ if field.chars().all(|c| c.is_ascii_digit()) => {
                format!("{}._{field}", emit_expr(base, resolver))
            }
            _ => format!("{}.{}", emit_expr(base, resolver), sv_id(field)),
        },
        // Member by member into the tuple's packed struct, each converted to
        // its member's width
        HirExpression::TupleLiteral(elements) => {
            let parts: Vec<_> = elements.iter().map(|e| emit_expr(e, resolver)).collect();
            format!("'{{{}}}", parts.join(", "))
        }
        HirExpression::EnumVariant { enum_type, variant } => {
            emit_enum_variant(enum_type, variant, &[], resolver)
        }
        HirExpression::Concat(exprs) => {
            // `{E{1'b1}}` inside a concatenation is bit replication, not an
            // array of E elements
            let parts: Vec<_> = exprs
                .iter()
                .map(|e| match e {
                    HirExpression::ArrayRepeat { value, count } => format!(
                        "{{{}{{{}}}}}",
                        emit_expr(count, resolver),
                        emit_expr(value, resolver)
                    ),
                    _ => emit_expr(e, resolver),
                })
                .collect();
            format!("{{{}}}", parts.join(", "))
        }
        HirExpression::Ternary {
            condition,
            true_expr,
            false_expr,
        } => {
            format!(
                "({} ? {} : {})",
                emit_expr(condition, resolver),
                emit_expr(true_expr, resolver),
                emit_expr(false_expr, resolver)
            )
        }
        HirExpression::Cast(cast) => emit_sv_cast(&cast.expr, &cast.target_type, resolver),
        // `{N{v}}` / `[v; N]`: aggregates are packed here, so replicating
        // a sized value builds both a vector and an array; an unsized
        // literal cannot be replicated, it fills the elements of a pattern
        HirExpression::ArrayRepeat { value, count } => {
            if matches!(
                value.as_ref(),
                HirExpression::Literal(HirLiteral::Integer(_))
            ) {
                format!(
                    "'{{{} {{{}}}}}",
                    emit_expr(count, resolver),
                    emit_expr(value, resolver)
                )
            } else {
                format!(
                    "{{{}{{{}}}}}",
                    emit_expr(count, resolver),
                    emit_expr(value, resolver)
                )
            }
        }
        HirExpression::ArrayLiteral(elements) => {
            let parts: Vec<_> = elements.iter().map(|e| emit_expr(e, resolver)).collect();
            format!("'{{{}}}", parts.join(", "))
        }
        HirExpression::If(if_expr) => {
            format!(
                "({} ? {} : {})",
                emit_expr(&if_expr.condition, resolver),
                emit_expr(&if_expr.then_expr, resolver),
                emit_expr(&if_expr.else_expr, resolver)
            )
        }
        HirExpression::Block {
            statements,
            result_expr,
        } if statements.is_empty() => emit_expr(result_expr, resolver),
        HirExpression::Match(match_expr) => {
            // A chain of conditionals, first matching arm first; with no
            // arm that always matches, the value is 0
            let sel = emit_expr(&match_expr.expr, resolver);
            let mut out = String::from("'0");
            for arm in match_expr.arms.iter().rev() {
                let test = pattern_test(&arm.pattern, &sel, resolver);
                let arm_resolver = test.bind(resolver);
                let mut conds: Vec<String> = test.condition.into_iter().collect();
                if let Some(g) = &arm.guard {
                    conds.push(emit_expr(g, &arm_resolver));
                }
                let val = emit_expr(&arm.expr, &arm_resolver);
                out = if conds.is_empty() {
                    val
                } else {
                    format!("(({}) ? {val} : {out})", conds.join(" && "))
                };
            }
            out
        }
        _ => sk_expr(expr, resolver),
    }
}

/// A value of an enum: a member of a plain enum, or for an enum whose
/// variants carry data, the tag (the variant's index) in the low bits with
/// `args` packed above it, first argument lowest
fn emit_enum_variant(
    enum_name: &str,
    variant: &str,
    args: &[HirExpression],
    resolver: &NameResolver,
) -> String {
    let Some(e) = resolver.enums.get(enum_name) else {
        return variant.to_string();
    };
    let Some(idx) = e.variants.iter().position(|v| v.name == variant) else {
        return variant.to_string();
    };
    if !enum_has_payloads(e) {
        return resolver
            .enum_members
            .get(&(enum_name.to_string(), variant.to_string()))
            .cloned()
            .unwrap_or_else(|| variant.to_string());
    }
    let tag_bits = enum_tag_bits(e.variants.len());
    let mut parts: Vec<String> = Vec::new();
    let data = e.variants[idx].associated_data.clone().unwrap_or_default();
    for (arg, ty) in args.iter().zip(data.iter()).rev() {
        let v = emit_expr(arg, resolver);
        match scalar_width(ty) {
            Some(w) => parts.push(format!("{w}'({v})")),
            None => parts.push(v),
        }
    }
    parts.push(format!("{tag_bits}'d{idx}"));
    format!("{enum_name}'({{{}}})", parts.join(", "))
}

/// The one argument of a call to `name` that the design does not define
/// itself (a VHDL standard or `ieee.math_real` function)
fn builtin_arg<'a>(
    expr: &'a HirExpression,
    names: &[&str],
    resolver: &NameResolver,
) -> Option<&'a HirExpression> {
    match expr {
        HirExpression::Call(c)
            if c.args.len() == 1
                && names.contains(&c.function.as_str())
                && !resolver.functions.values().any(|f| f == &c.function) =>
        {
            Some(&c.args[0])
        }
        _ => None,
    }
}

/// VHDL's numeric conversions and `ieee.math_real` functions, which width
/// expressions use (`natural(ceil(log2(real(N))))`), as SystemVerilog
/// constant functions. `ceil(log2(real(N)))` and `floor(log2(real(N)))` are
/// written with `$clog2`, which is exact where real arithmetic may not be.
fn emit_math_builtin(call: &HirCallExpr, resolver: &NameResolver) -> Option<String> {
    let whole = HirExpression::Call(call.clone());
    let log2_of = |e: &HirExpression| -> Option<String> {
        let x = builtin_arg(e, &["log2"], resolver)?;
        let n = builtin_arg(x, &["real"], resolver)?;
        Some(emit_expr(n, resolver))
    };
    // Through a conversion to an integer: the value is already one
    let unwrapped = builtin_arg(&whole, &["natural", "integer", "positive"], resolver)
        .filter(|inner| {
            builtin_arg(inner, &["ceil", "floor"], resolver)
                .and_then(log2_of)
                .is_some()
        })
        .unwrap_or(&whole);
    if let Some(n) = builtin_arg(unwrapped, &["ceil"], resolver).and_then(log2_of) {
        return Some(format!("$clog2({n})"));
    }
    if let Some(n) = builtin_arg(unwrapped, &["floor"], resolver).and_then(log2_of) {
        return Some(format!("($clog2(({n}) + 1) - 1)"));
    }
    let arg = builtin_arg(
        &whole,
        &[
            "natural", "integer", "positive", "real", "log2", "ceil", "floor", "sqrt",
        ],
        resolver,
    )?;
    let a = emit_expr(arg, resolver);
    Some(match call.function.as_str() {
        // VHDL rounds a real to the nearest integer, as `int'` does
        "natural" | "integer" | "positive" => format!("int'({a})"),
        "real" => format!("real'({a})"),
        "log2" => format!("($ln({a}) / $ln(2.0))"),
        "ceil" => format!("$ceil({a})"),
        "floor" => format!("$floor({a})"),
        _ => format!("$sqrt({a})"),
    })
}

/// The declared type of what `lval` names, when it names a whole signal,
/// port or variable
fn lvalue_type(lval: &HirLValue, resolver: &NameResolver) -> Option<HirType> {
    match lval {
        HirLValue::Signal(id) => resolver.signal_type(*id).cloned(),
        HirLValue::Port(id) => resolver.port_type(*id).cloned(),
        HirLValue::Variable(id) => resolver.variables.get(id).map(|(_, t)| t.clone()),
        _ => None,
    }
}

/// `value` written for a destination of type `target`. An integer literal
/// stored in an enum (VHDL lowers enumeration literals to their positions)
/// is the member with that value, since SystemVerilog does not convert an
/// integer to an enum implicitly; one wider than a sized destination (VHDL's
/// `(others => '1')` is all ones) is cut to the destination's width.
fn emit_value_for(
    target: Option<&HirType>,
    value: &HirExpression,
    resolver: &NameResolver,
) -> String {
    let HirExpression::Literal(HirLiteral::Integer(n)) = value else {
        return emit_expr(value, resolver);
    };
    let enum_name = match target {
        Some(HirType::Enum(e)) => Some(e.name.as_str()),
        Some(HirType::Custom(name)) => Some(name.as_str()),
        _ => None,
    };
    if let Some(e) = enum_name.and_then(|name| resolver.enums.get(name)) {
        if !enum_has_payloads(e) {
            return match (0..e.variants.len())
                .find(|&i| enum_variant_value(e, i) == Some(*n as i64))
            {
                Some(i) => emit_enum_variant(&e.name, &e.variants[i].name, &[], resolver),
                None => format!("{}'({n})", e.name),
            };
        }
    }
    match target.and_then(scalar_width) {
        Some(w) if w > 0 && w < 64 && *n >> w != 0 => {
            format!("{w}'d{}", *n & ((1u64 << w) - 1))
        }
        _ => emit_expr(value, resolver),
    }
}

fn emit_sv_cast(expr: &HirExpression, target: &HirType, resolver: &NameResolver) -> String {
    let inner = emit_expr(expr, resolver);
    match target {
        // Width 0: a conversion that keeps the width (VHDL's `unsigned(x)`,
        // `signed(x)`), so only the signedness changes
        HirType::Int(0) => format!("$signed({inner})"),
        HirType::Nat(0) => format!("$unsigned({inner})"),
        HirType::Bit(0) | HirType::Logic(0) => inner,
        HirType::Int(n) => format!("$signed({n}'({inner}))"),
        HirType::Nat(n) => format!("{n}'({inner})"),
        // `(W)'b0`: an unsized literal sized (it is 32 bits, and not
        // allowed in a concatenation, otherwise)
        HirType::Bit(n) | HirType::Logic(n)
            if matches!(
                expr,
                HirExpression::Literal(HirLiteral::Integer(_) | HirLiteral::Boolean(_))
            ) =>
        {
            format!("{n}'({inner})")
        }
        _ => inner,
    }
}

/// A Rust-style integer type name a constant may be declared with
fn is_host_integer_type(name: &str) -> bool {
    matches!(
        name,
        "usize" | "isize" | "u8" | "u16" | "u32" | "u64" | "i8" | "i16" | "i32" | "i64" | "int"
    )
}

/// Whether SystemVerilog can bit- or part-select `e` directly: a name, a
/// struct member or an array element. Anything else (`(m >> i)`, `a + b`,
/// a call, a concatenation) cannot be followed by `[...]`.
fn is_selectable(e: &HirExpression) -> bool {
    match e {
        HirExpression::Signal(_)
        | HirExpression::Port(_)
        | HirExpression::Variable(_)
        | HirExpression::Constant(_)
        | HirExpression::GenericParam(_) => true,
        HirExpression::FieldAccess { base, .. } | HirExpression::Index(base, _) => {
            is_selectable(base)
        }
        _ => false,
    }
}

/// `expr[hi:lo]` for an expression SystemVerilog cannot select from:
/// `W'((expr) >> (lo))`, with W = hi - lo + 1. A width that is not a
/// constant masks the shifted value instead.
fn emit_part_of_expr(
    base: &HirExpression,
    hi: &HirExpression,
    lo: &HirExpression,
    resolver: &NameResolver,
) -> String {
    use skalp_frontend::const_eval::{ConstEvaluator, ConstValue};
    let shifted = format!(
        "({}) >> ({})",
        emit_expr(base, resolver),
        emit_expr(lo, resolver)
    );
    let mut eval = ConstEvaluator::new();
    match (eval.eval(hi), eval.eval(lo)) {
        (Ok(ConstValue::Nat(h)), Ok(ConstValue::Nat(l))) if h >= l => {
            format!("{}'({shifted})", h - l + 1)
        }
        _ => format!(
            "(({shifted}) & ((1 << (({}) - ({}) + 1)) - 1))",
            emit_expr(hi, resolver),
            emit_expr(lo, resolver)
        ),
    }
}

fn is_zero(e: &HirExpression) -> bool {
    matches!(e, HirExpression::Literal(HirLiteral::Integer(0)))
}

/// A signal declared as one bit (`logic s`, no range)
fn is_scalar_bit(e: &HirExpression, resolver: &NameResolver) -> bool {
    matches!(
        e,
        HirExpression::Signal(_) | HirExpression::Port(_) | HirExpression::Variable(_)
    ) && matches!(
        operator_type(e, resolver),
        Some(
            HirType::Bit(1)
                | HirType::Logic(1)
                | HirType::Bool
                | HirType::Clock(_)
                | HirType::Reset { .. }
        )
    )
}

/// `low + index`, folded to a literal when both are constants
fn offset_expr(low: &HirExpression, index: &HirExpression) -> HirExpression {
    use skalp_frontend::const_eval::{ConstEvaluator, ConstValue};
    let sum = HirExpression::Binary(HirBinaryExpr {
        left: Box::new(low.clone()),
        op: HirBinaryOp::Add,
        right: Box::new(index.clone()),
        is_trait_op: false,
        impl_style: ImplStyle::Primitive,
    });
    match ConstEvaluator::new().eval(&sum) {
        Ok(ConstValue::Nat(n)) => HirExpression::Literal(HirLiteral::Integer(n as u64)),
        _ => sum,
    }
}

fn offset_index(low: &HirExpression, index: &HirExpression, resolver: &NameResolver) -> String {
    emit_expr(&offset_expr(low, index), resolver)
}

fn emit_sv_binary_op(op: &HirBinaryOp) -> &'static str {
    match op {
        HirBinaryOp::Add => "+",
        HirBinaryOp::WidenAdd => "+",
        HirBinaryOp::Sub => "-",
        HirBinaryOp::Mul => "*",
        HirBinaryOp::Div => "/",
        HirBinaryOp::Mod => "%",
        HirBinaryOp::And => "&",
        HirBinaryOp::Or => "|",
        HirBinaryOp::Xor => "^",
        HirBinaryOp::Equal => "==",
        HirBinaryOp::NotEqual => "!=",
        HirBinaryOp::Less => "<",
        HirBinaryOp::LessEqual => "<=",
        HirBinaryOp::Greater => ">",
        HirBinaryOp::GreaterEqual => ">=",
        HirBinaryOp::LogicalAnd => "&&",
        HirBinaryOp::LogicalOr => "||",
        HirBinaryOp::LeftShift => "<<",
        HirBinaryOp::RightShift => ">>",
    }
}

fn emit_type(ty: &HirType, resolver: &NameResolver) -> String {
    match ty {
        HirType::Bit(1) => "logic".to_string(),
        HirType::Bit(n) => format!("logic [{n_1}:0]", n_1 = n - 1),
        HirType::Bool => "logic".to_string(),
        HirType::Logic(1) => "logic".to_string(),
        HirType::Logic(n) => format!("logic [{n_1}:0]", n_1 = n - 1),
        HirType::Int(n) => format!("logic signed [{n_1}:0]", n_1 = n - 1),
        HirType::Nat(n) => format!("logic [{n_1}:0]", n_1 = n - 1),
        HirType::Clock(_) => "logic".to_string(),
        HirType::Reset { .. } => "logic".to_string(),
        // Packed: element i of `logic [0:3][7:0] a` is `a[i]`
        HirType::Array(inner, n) => {
            with_packed_dim(&emit_type(inner, resolver), &format!("[0:{}]", n - 1))
        }
        HirType::ArrayExpr(inner, n) => with_packed_dim(
            &emit_type(inner, resolver),
            &format!("[0:{}-1]", emit_expr(n, resolver)),
        ),
        HirType::Custom(name) => name.clone(),
        HirType::Struct(s) => s.name.clone(),
        HirType::Enum(e) => e.name.clone(),
        HirType::Union(u) => u.name.clone(),
        HirType::Float16 => "logic [15:0]".to_string(),
        HirType::Float32 => "logic [31:0]".to_string(),
        HirType::Float64 => "logic [63:0]".to_string(),
        HirType::BitParam(p) => format!("logic [{p}-1:0]"),
        HirType::NatParam(p) => format!("logic [{p}-1:0]"),
        HirType::IntParam(p) => format!("logic signed [{p}-1:0]"),
        HirType::LogicParam(p) => format!("logic [{p}-1:0]"),
        // A width a generic or a constant sets: `logic [(W)-1:0]`
        HirType::BitExpr(e) | HirType::NatExpr(e) | HirType::LogicExpr(e) => {
            format!("logic [({})-1:0]", emit_expr(e, resolver))
        }
        HirType::IntExpr(e) => format!("logic signed [({})-1:0]", emit_expr(e, resolver)),
        // A tuple is a packed struct of its elements, `_0` first (the most
        // significant bits); `t.0` reads `t._0`
        HirType::Tuple(elements) => {
            let members: Vec<String> = elements
                .iter()
                .enumerate()
                .map(|(i, t)| format!("{} _{i};", emit_type(t, resolver)))
                .collect();
            format!("struct packed {{ {} }}", members.join(" "))
        }
        _ => format!("logic /* unsupported: {:?} */", ty),
    }
}

/// `ty` (packed form) with `dim` as its outermost packed dimension
fn with_packed_dim(ty: &str, dim: &str) -> String {
    match ty.find(" [") {
        Some(i) => format!("{}{dim}{}", &ty[..i + 1], &ty[i + 1..]),
        None => format!("{ty} {dim}"),
    }
}

/// A declaration of `name` with type `ty`. Arrays are unpacked (`logic
/// [7:0] mem [0:15]`), as memories are written; their elements are packed.
fn emit_decl(ty: &HirType, name: &str, resolver: &NameResolver) -> String {
    let mut dims = Vec::new();
    let mut t = ty;
    loop {
        match t {
            HirType::Array(inner, n) => {
                dims.push(format!("[0:{}]", n - 1));
                t = inner;
            }
            HirType::ArrayExpr(inner, n) => {
                dims.push(format!("[0:{}-1]", emit_expr(n, resolver)));
                t = inner;
            }
            _ => break,
        }
    }
    if dims.is_empty() {
        format!("{} {name}", emit_type(t, resolver))
    } else {
        format!("{} {name} {}", emit_type(t, resolver), dims.join(""))
    }
}

fn emit_sv_param_type(ty: &HirType) -> String {
    match ty {
        HirType::Nat(_) | HirType::Int(_) => "int".to_string(),
        HirType::Bool => "bit".to_string(),
        _ => "int".to_string(),
    }
}

fn emit_lvalue(lval: &HirLValue, resolver: &NameResolver) -> String {
    match lval {
        HirLValue::Signal(id) => sv_id(resolver.signal_name(*id)),
        HirLValue::Variable(id) => sv_id(resolver.variable_name(*id)),
        HirLValue::Port(id) => sv_id(resolver.port_name(*id)),
        HirLValue::Index(base, idx) => {
            format!(
                "{}[{}]",
                emit_lvalue(base, resolver),
                emit_expr(idx, resolver)
            )
        }
        HirLValue::Range(base, hi, lo) => {
            format!(
                "{}[{}:{}]",
                emit_lvalue(base, resolver),
                emit_expr(hi, resolver),
                emit_expr(lo, resolver)
            )
        }
        HirLValue::FieldAccess { base, field } => {
            format!("{}.{}", emit_lvalue(base, resolver), sv_id(field))
        }
    }
}

/// `name` as a SystemVerilog identifier: a reserved word (a signal called
/// `force`, a field called `integer`) is written as an escaped identifier.
/// Text a pattern binding substituted in (`(sel[3 +: 4])`) is kept as is.
fn sv_id(name: &str) -> String {
    if name.starts_with('(') || !SV_KEYWORDS.contains(&name) {
        name.to_string()
    } else {
        format!("\\{name} ")
    }
}

/// IEEE 1800-2017 Annex B reserved keywords
const SV_KEYWORDS: &[&str] = &[
    "accept_on",
    "alias",
    "always",
    "always_comb",
    "always_ff",
    "always_latch",
    "and",
    "assert",
    "assign",
    "assume",
    "automatic",
    "before",
    "begin",
    "bind",
    "bins",
    "binsof",
    "bit",
    "break",
    "buf",
    "bufif0",
    "bufif1",
    "byte",
    "case",
    "casex",
    "casez",
    "cell",
    "chandle",
    "checker",
    "class",
    "clocking",
    "cmos",
    "config",
    "const",
    "constraint",
    "context",
    "continue",
    "cover",
    "covergroup",
    "coverpoint",
    "cross",
    "deassign",
    "default",
    "defparam",
    "design",
    "disable",
    "dist",
    "do",
    "edge",
    "else",
    "end",
    "endcase",
    "endchecker",
    "endclass",
    "endclocking",
    "endconfig",
    "endfunction",
    "endgenerate",
    "endgroup",
    "endinterface",
    "endmodule",
    "endpackage",
    "endprimitive",
    "endprogram",
    "endproperty",
    "endspecify",
    "endsequence",
    "endtable",
    "endtask",
    "enum",
    "event",
    "eventually",
    "expect",
    "export",
    "extends",
    "extern",
    "final",
    "first_match",
    "for",
    "force",
    "foreach",
    "forever",
    "fork",
    "forkjoin",
    "function",
    "generate",
    "genvar",
    "global",
    "highz0",
    "highz1",
    "if",
    "iff",
    "ifnone",
    "ignore_bins",
    "illegal_bins",
    "implements",
    "implies",
    "import",
    "incdir",
    "include",
    "initial",
    "inout",
    "input",
    "inside",
    "instance",
    "int",
    "integer",
    "interconnect",
    "interface",
    "intersect",
    "join",
    "join_any",
    "join_none",
    "large",
    "let",
    "liblist",
    "library",
    "local",
    "localparam",
    "logic",
    "longint",
    "macromodule",
    "matches",
    "medium",
    "modport",
    "module",
    "nand",
    "negedge",
    "nettype",
    "new",
    "nexttime",
    "nmos",
    "nor",
    "noshowcancelled",
    "not",
    "notif0",
    "notif1",
    "null",
    "or",
    "output",
    "package",
    "packed",
    "parameter",
    "pmos",
    "posedge",
    "primitive",
    "priority",
    "program",
    "property",
    "protected",
    "pull0",
    "pull1",
    "pulldown",
    "pullup",
    "pulsestyle_ondetect",
    "pulsestyle_onevent",
    "pure",
    "rand",
    "randc",
    "randcase",
    "randsequence",
    "rcmos",
    "real",
    "realtime",
    "ref",
    "reg",
    "reject_on",
    "release",
    "repeat",
    "restrict",
    "return",
    "rnmos",
    "rpmos",
    "rtran",
    "rtranif0",
    "rtranif1",
    "s_always",
    "s_eventually",
    "s_nexttime",
    "s_until",
    "s_until_with",
    "scalared",
    "sequence",
    "shortint",
    "shortreal",
    "showcancelled",
    "signed",
    "small",
    "soft",
    "solve",
    "specify",
    "specparam",
    "static",
    "string",
    "strong",
    "strong0",
    "strong1",
    "struct",
    "super",
    "supply0",
    "supply1",
    "sync_accept_on",
    "sync_reject_on",
    "table",
    "tagged",
    "task",
    "this",
    "throughout",
    "time",
    "timeprecision",
    "timeunit",
    "tran",
    "tranif0",
    "tranif1",
    "tri",
    "tri0",
    "tri1",
    "triand",
    "trior",
    "trireg",
    "type",
    "typedef",
    "union",
    "unique",
    "unique0",
    "unsigned",
    "until",
    "until_with",
    "untyped",
    "use",
    "uwire",
    "var",
    "vectored",
    "virtual",
    "void",
    "wait",
    "wait_order",
    "wand",
    "weak",
    "weak0",
    "weak1",
    "while",
    "wildcard",
    "wire",
    "with",
    "within",
    "wor",
    "xnor",
    "xor",
];
