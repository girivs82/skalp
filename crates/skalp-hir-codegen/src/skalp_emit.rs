//! HIR → skalp source code emitter

use crate::{emit_comments, indent, NameResolver};
use anyhow::Result;
use skalp_frontend::hir::*;
use std::fmt::Write;

pub(crate) fn emit_per_entity(
    entities: &[&HirEntity],
    hir: &Hir,
    resolver: &NameResolver,
) -> Result<Vec<crate::GeneratedFile>> {
    entities
        .iter()
        .map(|entity| {
            let mut out = String::new();
            emit_entity(&mut out, entity, resolver);
            if let Some(imp) = hir
                .implementations
                .iter()
                .find(|imp| imp.entity == entity.id)
            {
                writeln!(out).unwrap();
                emit_impl(&mut out, imp, resolver);
            }
            Ok(crate::GeneratedFile {
                name: entity.name.clone(),
                code: out,
            })
        })
        .collect()
}

fn emit_entity(out: &mut String, entity: &HirEntity, resolver: &NameResolver) {
    emit_comments(out, &entity.comments, "//", "");

    // Vendor IP attribute
    if let Some(ref config) = entity.vendor_ip_config {
        emit_vendor_ip_attribute(out, config);
    }

    if entity.is_async {
        out.push_str("async ");
    }
    write!(out, "entity {}", entity.name).unwrap();

    // Generics
    if !entity.generics.is_empty() {
        out.push('<');
        for (i, generic) in entity.generics.iter().enumerate() {
            if i > 0 {
                out.push_str(", ");
            }
            emit_generic(out, generic);
        }
        out.push('>');
    }

    out.push_str(" {\n");

    // Ports
    for port in &entity.ports {
        emit_comments(out, &port.comments, "//", &indent(1));
        let ind = indent(1);
        let dir = match port.direction {
            HirPortDirection::Input => "in",
            HirPortDirection::Output => "out",
            HirPortDirection::Bidirectional => "inout",
            HirPortDirection::Protocol => "port",
        };
        let ty = emit_type(&port.port_type, resolver);
        writeln!(out, "{ind}{dir} {}: {ty}", port.name).unwrap();
    }

    // Entity-level signals (with attributes)
    for signal in &entity.signals {
        writeln!(out).unwrap();
        emit_signal(out, signal, resolver, 1);
    }

    out.push_str("}\n");
}

fn emit_generic(out: &mut String, generic: &HirGeneric) {
    match &generic.param_type {
        HirGenericType::Width => {
            write!(out, "{}", generic.name).unwrap();
        }
        HirGenericType::Const(ty) => {
            write!(out, "{}: {}", generic.name, emit_type_inline(ty)).unwrap();
        }
        HirGenericType::Type => {
            write!(out, "{}: type", generic.name).unwrap();
        }
        HirGenericType::TypeWithBounds(bounds) => {
            write!(out, "{}: {}", generic.name, bounds.join(" + ")).unwrap();
        }
        HirGenericType::ClockDomain => {
            write!(out, "'{}", generic.name).unwrap();
        }
        HirGenericType::PowerDomain { .. } => {
            write!(out, "'{}", generic.name).unwrap();
        }
        HirGenericType::Intent => {
            write!(out, "{}: intent", generic.name).unwrap();
        }
    }
    if let Some(ref default) = generic.default_value {
        write!(
            out,
            " = {}",
            emit_expression_inline(default, &NameResolver::from_empty())
        )
        .unwrap();
    }
}

fn emit_impl(out: &mut String, imp: &HirImplementation, resolver: &NameResolver) {
    let entity_name = resolver.entity_name(imp.entity);
    writeln!(out, "impl {entity_name} {{").unwrap();

    // Signals
    for signal in &imp.signals {
        emit_signal(out, signal, resolver, 1);
    }

    // Variables
    for variable in &imp.variables {
        emit_variable(out, variable, resolver, 1);
    }

    // Constants
    for constant in &imp.constants {
        emit_constant(out, constant, resolver, 1);
    }

    // Functions
    for func in &imp.functions {
        emit_function(out, func, resolver, 1);
    }

    // Assignments (combinational)
    for assign in &imp.assignments {
        emit_assignment(out, assign, resolver, 1);
    }

    // Instances
    for inst in &imp.instances {
        emit_instance(out, inst, resolver, 1);
    }

    // Event blocks
    for eb in &imp.event_blocks {
        emit_event_block(out, eb, resolver, 1);
    }

    // Immediate assertions, formal verification blocks and covergroups
    for stmt in &imp.statements {
        if matches!(
            stmt,
            HirStatement::Assert(_) | HirStatement::Assume(_) | HirStatement::Cover(_)
        ) {
            emit_statement(out, stmt, resolver, 1);
        }
    }
    for fb in &imp.formal_blocks {
        emit_skalp_formal_block(out, fb, resolver, 1);
    }
    for cg in &imp.covergroups {
        emit_skalp_covergroup(out, cg, resolver, 1);
    }

    out.push_str("}\n");
}

fn emit_signal(out: &mut String, signal: &HirSignal, resolver: &NameResolver, level: usize) {
    let ind = indent(level);
    emit_comments(out, &signal.comments, "//", &ind);

    // Emit annotation attributes before signal
    emit_signal_attributes(out, signal, &ind);

    let ty = emit_type(&signal.signal_type, resolver);
    write!(out, "{ind}signal {}: {ty}", signal.name).unwrap();
    if let Some(ref init) = signal.initial_value {
        write!(out, " = {}", emit_expression_inline(init, resolver)).unwrap();
    }
    writeln!(out).unwrap();
}

/// Emit skalp annotation attributes for a signal (breakpoint, cdc, power, etc.)
fn emit_signal_attributes(out: &mut String, signal: &HirSignal, ind: &str) {
    // Power domain attribute
    if let Some(ref domain) = signal.power_domain {
        writeln!(out, "{ind}#[power('{domain})]").unwrap();
    }

    // Retention attribute
    if let Some(ref pc) = signal.power_config {
        if let Some(ref ret) = pc.retention {
            let mut parts = Vec::new();
            match ret.strategy {
                RetentionStrategy::Auto => {}
                RetentionStrategy::BalloonLatch => {
                    parts.push("strategy=\"balloon_latch\"".to_string())
                }
                RetentionStrategy::ShadowRegister => {
                    parts.push("strategy=\"shadow_register\"".to_string())
                }
            }
            if let Some(ref save) = ret.save_signal {
                parts.push(format!("save=\"{save}\""));
            }
            if let Some(ref restore) = ret.restore_signal {
                parts.push(format!("restore=\"{restore}\""));
            }
            if parts.is_empty() {
                writeln!(out, "{ind}#[retain]").unwrap();
            } else {
                writeln!(out, "{ind}#[retain({})]", parts.join(", ")).unwrap();
            }
        }

        // Isolation attribute
        if let Some(ref iso) = pc.isolation {
            let mut parts = Vec::new();
            match iso.clamp {
                IsolationClamp::Low => parts.push("clamp=low".to_string()),
                IsolationClamp::High => parts.push("clamp=high".to_string()),
                IsolationClamp::Latch => parts.push("clamp=latch".to_string()),
            }
            if let Some(ref en) = iso.enable_signal {
                parts.push(format!("enable=\"{en}\""));
            }
            if !iso.active_high {
                parts.push("active_low".to_string());
            }
            writeln!(out, "{ind}#[isolate({})]", parts.join(", ")).unwrap();
        }

        // Level shift attribute
        if let Some(ref ls) = pc.level_shift {
            let mut parts = Vec::new();
            if let Some(ref from) = ls.from_domain {
                parts.push(format!("from='{from}"));
            }
            if let Some(ref to) = ls.to_domain {
                parts.push(format!("to='{to}"));
            }
            match ls.shifter_type {
                LevelShifterType::Auto => {}
                LevelShifterType::LowToHigh => parts.push("type=\"low_to_high\"".to_string()),
                LevelShifterType::HighToLow => parts.push("type=\"high_to_low\"".to_string()),
            }
            if parts.is_empty() {
                writeln!(out, "{ind}#[level_shift]").unwrap();
            } else {
                writeln!(out, "{ind}#[level_shift({})]", parts.join(", ")).unwrap();
            }
        }
    }

    // CDC attribute
    if let Some(ref cdc) = signal.cdc_config {
        let mut parts = Vec::new();
        match cdc.cdc_type {
            CdcType::TwoFF => {} // default, omit
            CdcType::Gray => parts.push("type=\"gray\"".to_string()),
            CdcType::Pulse => parts.push("type=\"pulse\"".to_string()),
            CdcType::Handshake => parts.push("type=\"handshake\"".to_string()),
            CdcType::AsyncFifo => parts.push("type=\"async_fifo\"".to_string()),
            CdcType::QuasiStatic => parts.push("type=\"quasi_static\"".to_string()),
        }
        if cdc.sync_stages != 2 {
            parts.push(format!("stages={}", cdc.sync_stages));
        }
        if let Some(ref from) = cdc.from_domain {
            parts.push(format!("from='{from}"));
        }
        if let Some(ref to) = cdc.to_domain {
            parts.push(format!("to='{to}"));
        }
        if parts.is_empty() {
            writeln!(out, "{ind}#[cdc]").unwrap();
        } else {
            writeln!(out, "{ind}#[cdc({})]", parts.join(", ")).unwrap();
        }
    }

    // Breakpoint attribute
    if let Some(ref bp) = signal.breakpoint_config {
        let mut parts = Vec::new();
        if let Some(ref name) = bp.name {
            parts.push(format!("name=\"{name}\""));
        }
        if let Some(ref condition) = bp.condition {
            parts.push(format!("condition=\"{condition}\""));
        }
        if let Some(ref message) = bp.message {
            parts.push(format!("message=\"{message}\""));
        }
        if bp.is_error {
            parts.push("error".to_string());
        }
        if parts.is_empty() {
            writeln!(out, "{ind}#[breakpoint]").unwrap();
        } else {
            writeln!(out, "{ind}#[breakpoint({})]", parts.join(", ")).unwrap();
        }
    }
}

/// Emit a `#[vendor_ip(...)]` attribute before an entity declaration
fn emit_vendor_ip_attribute(out: &mut String, config: &VendorIpConfig) {
    let attr_name = match config.vendor {
        VendorType::Xilinx => "xilinx_ip",
        VendorType::Intel => "intel_ip",
        VendorType::Lattice => "lattice_ip",
        VendorType::Generic => "vendor_ip",
    };

    let mut parts = Vec::new();
    // IP name — always present
    parts.push(format!("\"{}\"", config.ip_name));

    if let Some(ref lib) = config.library {
        parts.push(format!("library=\"{lib}\""));
    }
    if let Some(ref ver) = config.version {
        parts.push(format!("version=\"{ver}\""));
    }
    if config.black_box && !matches!(config.vendor, VendorType::Generic) {
        parts.push("black_box".to_string());
    }
    for (key, value) in &config.parameters {
        parts.push(format!("{key}=\"{value}\""));
    }
    if !config.tie_low.is_empty() {
        parts.push(format!("tie_low=[{}]", config.tie_low.join(", ")));
    }
    if !config.tie_high.is_empty() {
        parts.push(format!("tie_high=[{}]", config.tie_high.join(", ")));
    }
    if !config.unconnected.is_empty() {
        parts.push(format!("unconnected=[{}]", config.unconnected.join(", ")));
    }
    for (entity_port, ip_port) in &config.port_map {
        parts.push(format!("{entity_port}=\"{ip_port}\""));
    }

    writeln!(out, "#[{}({})]", attr_name, parts.join(", ")).unwrap();
}

fn emit_variable(out: &mut String, variable: &HirVariable, resolver: &NameResolver, level: usize) {
    let ind = indent(level);
    emit_comments(out, &variable.comments, "//", &ind);
    let ty = emit_type(&variable.var_type, resolver);
    write!(out, "{ind}var {}: {ty}", variable.name).unwrap();
    if let Some(ref init) = variable.initial_value {
        write!(out, " = {}", emit_expression_inline(init, resolver)).unwrap();
    }
    writeln!(out).unwrap();
}

fn emit_constant(out: &mut String, constant: &HirConstant, resolver: &NameResolver, level: usize) {
    let ind = indent(level);
    emit_comments(out, &constant.comments, "//", &ind);
    let ty = emit_type(&constant.const_type, resolver);
    writeln!(
        out,
        "{ind}const {}: {ty} = {}",
        constant.name,
        emit_expression_inline(&constant.value, resolver)
    )
    .unwrap();
}

fn emit_function(out: &mut String, func: &HirFunction, resolver: &NameResolver, level: usize) {
    let ind = indent(level);
    emit_comments(out, &func.comments, "//", &ind);
    if func.is_const {
        write!(out, "{ind}const ").unwrap();
    } else {
        write!(out, "{ind}").unwrap();
    }
    write!(out, "fn {}", func.name).unwrap();

    // Generics
    if !func.generics.is_empty() {
        out.push('<');
        for (i, generic) in func.generics.iter().enumerate() {
            if i > 0 {
                out.push_str(", ");
            }
            emit_generic(out, generic);
        }
        out.push('>');
    }

    // Parameters
    out.push('(');
    for (i, param) in func.params.iter().enumerate() {
        if i > 0 {
            out.push_str(", ");
        }
        let ty = emit_type(&param.param_type, resolver);
        write!(out, "{}: {ty}", param.name).unwrap();
    }
    out.push(')');

    // Return type
    if let Some(ref ret_ty) = func.return_type {
        write!(out, " -> {}", emit_type(ret_ty, resolver)).unwrap();
    }

    writeln!(out, " {{").unwrap();
    for stmt in &func.body {
        emit_statement(out, stmt, resolver, level + 1);
    }
    writeln!(out, "{ind}}}").unwrap();
}

fn emit_assignment(
    out: &mut String,
    assign: &HirAssignment,
    resolver: &NameResolver,
    level: usize,
) {
    let ind = indent(level);
    emit_comments(out, &assign.comments, "//", &ind);
    let lhs = emit_lvalue(&assign.lhs, resolver);
    let rhs = emit_expression_inline(&assign.rhs, resolver);
    writeln!(out, "{ind}{lhs} = {rhs}").unwrap();
}

fn emit_instance(out: &mut String, inst: &HirInstance, resolver: &NameResolver, level: usize) {
    let ind = indent(level);
    emit_comments(out, &inst.comments, "//", &ind);
    let entity_name = resolver.entity_name(inst.entity);
    write!(out, "{ind}let {} = {entity_name}", inst.name).unwrap();

    // Generic arguments
    if !inst.generic_args.is_empty() || !inst.named_generic_args.is_empty() {
        out.push('<');
        let mut first = true;
        for arg in &inst.generic_args {
            if !first {
                out.push_str(", ");
            }
            write!(out, "{}", emit_expression_inline(arg, resolver)).unwrap();
            first = false;
        }
        for (name, arg) in &inst.named_generic_args {
            if !first {
                out.push_str(", ");
            }
            write!(out, "{name}: {}", emit_expression_inline(arg, resolver)).unwrap();
            first = false;
        }
        out.push('>');
    }

    // Port connections
    out.push_str(" {\n");
    for conn in &inst.connections {
        let ind2 = indent(level + 1);
        writeln!(
            out,
            "{ind2}{}: {}",
            conn.port,
            emit_expression_inline(&conn.expr, resolver)
        )
        .unwrap();
    }
    writeln!(out, "{ind}}}").unwrap();
}

fn emit_event_block(out: &mut String, eb: &HirEventBlock, resolver: &NameResolver, level: usize) {
    let ind = indent(level);
    emit_comments(out, &eb.comments, "//", &ind);
    write!(out, "{ind}on(").unwrap();
    for (i, trigger) in eb.triggers.iter().enumerate() {
        if i > 0 {
            out.push_str(" | ");
        }
        let sig = match &trigger.signal {
            HirEventSignal::Port(id) => resolver.port_name(*id).to_string(),
            HirEventSignal::Signal(id) => resolver.signal_name(*id).to_string(),
        };
        let edge = match trigger.edge {
            HirEdgeType::Rising => "rise",
            HirEdgeType::Falling => "fall",
            HirEdgeType::Both => "rise", // approximate
            HirEdgeType::Active => "active",
            HirEdgeType::Inactive => "inactive",
        };
        write!(out, "{sig}.{edge}").unwrap();
    }
    writeln!(out, ") {{").unwrap();
    for stmt in &eb.statements {
        emit_statement(out, stmt, resolver, level + 1);
    }
    writeln!(out, "{ind}}}").unwrap();
}

fn emit_statement(out: &mut String, stmt: &HirStatement, resolver: &NameResolver, level: usize) {
    let ind = indent(level);
    match stmt {
        HirStatement::Assignment(assign) => {
            emit_assignment(out, assign, resolver, level);
        }
        HirStatement::If(if_stmt) => {
            let cond = emit_expression_inline(&if_stmt.condition, resolver);
            writeln!(out, "{ind}if ({cond}) {{").unwrap();
            for s in &if_stmt.then_statements {
                emit_statement(out, s, resolver, level + 1);
            }
            if let Some(ref else_stmts) = if_stmt.else_statements {
                writeln!(out, "{ind}}} else {{").unwrap();
                for s in else_stmts {
                    emit_statement(out, s, resolver, level + 1);
                }
            }
            writeln!(out, "{ind}}}").unwrap();
        }
        HirStatement::Match(match_stmt) => {
            let expr = emit_expression_inline(&match_stmt.expr, resolver);
            writeln!(out, "{ind}match {expr} {{").unwrap();
            for arm in &match_stmt.arms {
                let pat = emit_pattern(&arm.pattern);
                write!(out, "    {pat}").unwrap();
                if let Some(ref guard) = arm.guard {
                    write!(out, " if {}", emit_expression_inline(guard, resolver)).unwrap();
                }
                writeln!(out, " => {{").unwrap();
                for s in &arm.statements {
                    emit_statement(out, s, resolver, level + 2);
                }
                writeln!(out, "{}    }}", indent(level)).unwrap();
            }
            writeln!(out, "{ind}}}").unwrap();
        }
        HirStatement::Let(let_stmt) => {
            let ty = emit_type(&let_stmt.var_type, resolver);
            let val = emit_expression_inline(&let_stmt.value, resolver);
            let mutk = if let_stmt.mutable { "mut " } else { "" };
            writeln!(out, "{ind}let {mutk}{}: {ty} = {val}", let_stmt.name).unwrap();
        }
        HirStatement::Return(expr) => {
            if let Some(ref e) = expr {
                writeln!(out, "{ind}return {}", emit_expression_inline(e, resolver)).unwrap();
            } else {
                writeln!(out, "{ind}return").unwrap();
            }
        }
        HirStatement::Expression(expr) => {
            writeln!(out, "{ind}{}", emit_expression_inline(expr, resolver)).unwrap();
        }
        HirStatement::For(for_stmt) => {
            let start = emit_expression_inline(&for_stmt.range.start, resolver);
            let end = emit_expression_inline(&for_stmt.range.end, resolver);
            let range_op = if for_stmt.range.inclusive {
                "..="
            } else {
                ".."
            };
            writeln!(
                out,
                "{ind}for {} in {start}{range_op}{end} {{",
                for_stmt.iterator
            )
            .unwrap();
            for s in &for_stmt.body {
                emit_statement(out, s, resolver, level + 1);
            }
            writeln!(out, "{ind}}}").unwrap();
        }
        HirStatement::Block(stmts) => {
            writeln!(out, "{ind}{{").unwrap();
            for s in stmts {
                emit_statement(out, s, resolver, level + 1);
            }
            writeln!(out, "{ind}}}").unwrap();
        }
        HirStatement::GenerateFor(gen) => {
            let start = emit_expression_inline(&gen.range.start, resolver);
            let end = emit_expression_inline(&gen.range.end, resolver);
            let range_op = if gen.range.inclusive { "..=" } else { ".." };
            writeln!(
                out,
                "{ind}generate for {} in {start}{range_op}{end} {{",
                gen.iterator
            )
            .unwrap();
            emit_generate_body(out, &gen.body, resolver, level + 1);
            writeln!(out, "{ind}}}").unwrap();
        }
        HirStatement::GenerateIf(gen) => {
            let cond = emit_expression_inline(&gen.condition, resolver);
            writeln!(out, "{ind}generate if ({cond}) {{").unwrap();
            emit_generate_body(out, &gen.then_body, resolver, level + 1);
            if let Some(ref else_body) = gen.else_body {
                writeln!(out, "{ind}}} else {{").unwrap();
                emit_generate_body(out, else_body, resolver, level + 1);
            }
            writeln!(out, "{ind}}}").unwrap();
        }
        HirStatement::Barrier(barrier) => {
            writeln!(out, "{ind}barrier // stage {}", barrier.stage_id).unwrap();
        }
        HirStatement::Assert(assert_stmt) => {
            let cond = emit_expression_inline(&assert_stmt.condition, resolver);
            if let Some(ref msg) = assert_stmt.message {
                writeln!(out, "{ind}assert!({cond}, \"{msg}\")").unwrap();
            } else {
                writeln!(out, "{ind}assert!({cond})").unwrap();
            }
        }
        HirStatement::Assume(assume_stmt) => {
            let cond = emit_expression_inline(&assume_stmt.condition, resolver);
            if let Some(ref msg) = assume_stmt.message {
                writeln!(out, "{ind}assume!({cond}, \"{msg}\")").unwrap();
            } else {
                writeln!(out, "{ind}assume!({cond})").unwrap();
            }
        }
        HirStatement::Cover(cover_stmt) => {
            let cond = emit_expression_inline(&cover_stmt.condition, resolver);
            if let Some(ref msg) = cover_stmt.message {
                writeln!(out, "{ind}cover!({cond}, \"{msg}\")").unwrap();
            } else {
                writeln!(out, "{ind}cover!({cond})").unwrap();
            }
        }
        _ => {
            writeln!(out, "{ind}// unsupported statement").unwrap();
        }
    }
}

/// Emit a skalp formal verification block.
fn emit_skalp_formal_block(
    out: &mut String,
    fb: &HirFormalBlock,
    resolver: &NameResolver,
    level: usize,
) {
    let ind = indent(level);
    let ind2 = indent(level + 1);
    match &fb.name {
        Some(name) => writeln!(out, "{ind}formal {name} {{").unwrap(),
        None => writeln!(out, "{ind}formal {{").unwrap(),
    }
    for fp in &fb.properties {
        writeln!(out, "{ind2}{}", emit_skalp_formal_property(fp, resolver)).unwrap();
    }
    writeln!(out, "{ind}}}").unwrap();
}

/// Emit one property of a formal block in skalp syntax
fn emit_skalp_formal_property(fp: &HirFormalProperty, resolver: &NameResolver) -> String {
    let mut body = format!("@({})", emit_skalp_clock_edge(&fp.clock, resolver));
    if let Some(disable) = &fp.disable_iff {
        write!(
            body,
            " disable iff ({})",
            emit_expression_inline(disable, resolver)
        )
        .unwrap();
    }
    write!(body, " {}", emit_skalp_property(&fp.property, resolver)).unwrap();

    let label = fp
        .name
        .as_ref()
        .map(|name| format!("{name}: "))
        .unwrap_or_default();
    let bounds = fp.bounds.map(|b| match b.min_depth {
        Some(min) => format!("bounded[{min}:{}]", b.max_depth),
        None => format!("bounded[{}]", b.max_depth),
    });
    let message = fp
        .message
        .as_ref()
        .map(|m| format!(", \"{m}\""))
        .unwrap_or_default();
    let class_keyword = match fp.class {
        HirFormalPropertyType::Invariant => Some("invariant"),
        HirFormalPropertyType::Safety => Some("safety"),
        HirFormalPropertyType::Liveness => Some("liveness"),
        HirFormalPropertyType::Assertion => None,
    };
    match (fp.kind, class_keyword) {
        (HirAssertionKind::Assume, _) => format!("assume property ({body}{message});"),
        (HirAssertionKind::Cover, _) => format!("cover property ({body}{message});"),
        (HirAssertionKind::Assert, Some(keyword)) => match bounds {
            Some(bounds) => format!("{keyword} {label}{body} {bounds};"),
            None => format!("{keyword} {label}{body};"),
        },
        (HirAssertionKind::Assert, None) => match (bounds, &fp.name) {
            (Some(bounds), _) => format!("{bounds} {label}{body};"),
            (None, Some(_)) => format!("prove {label}{body};"),
            (None, None) => format!("assert property ({body}{message});"),
        },
    }
}

fn emit_skalp_clock_edge(edge: &HirClockEdge, resolver: &NameResolver) -> String {
    match edge {
        HirClockEdge::Posedge(e) => format!("posedge {}", emit_expression_inline(e, resolver)),
        HirClockEdge::Negedge(e) => format!("negedge {}", emit_expression_inline(e, resolver)),
        HirClockEdge::Edge(e) => emit_expression_inline(e, resolver),
    }
}

/// Emit a skalp property expression.
fn emit_skalp_property(prop: &HirProperty, resolver: &NameResolver) -> String {
    let group = |p: &HirProperty| match p {
        HirProperty::Sequence(seq) => emit_skalp_sequence_operand(seq, resolver),
        _ => format!("({})", emit_skalp_property(p, resolver)),
    };
    match prop {
        HirProperty::Sequence(seq) => emit_skalp_sequence(seq, resolver),
        HirProperty::Implication {
            antecedent,
            consequent,
            overlapping,
        } => {
            let op = if *overlapping { "|->" } else { "|=>" };
            format!(
                "{} {op} {}",
                emit_skalp_sequence_operand(antecedent, resolver),
                group(consequent)
            )
        }
        HirProperty::And(a, b) => format!("{} and {}", group(a), group(b)),
        HirProperty::Or(a, b) => format!("{} or {}", group(a), group(b)),
        HirProperty::Not(p) => format!("not {}", group(p)),
        HirProperty::Always(p) => format!("always {}", group(p)),
        HirProperty::Eventually(p) => format!("eventually {}", group(p)),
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

/// A cycle range: `3`, `[1:4]`, `[1:$]`
fn emit_skalp_cycle_range(range: &HirCycleRange) -> String {
    match range.max {
        Some(max) if max == range.min => format!("{max}"),
        Some(max) => format!("[{}:{max}]", range.min),
        None => format!("[{}:$]", range.min),
    }
}

/// Emit a skalp sequence.
fn emit_skalp_sequence(seq: &HirSequence, resolver: &NameResolver) -> String {
    match seq {
        HirSequence::Boolean(expr) => emit_expression_inline(expr, resolver),
        HirSequence::Delay {
            before,
            delay,
            after,
        } => {
            let after = emit_skalp_sequence_operand(after, resolver);
            let delay = emit_skalp_cycle_range(delay);
            match before {
                Some(before) => format!(
                    "{} ##{delay} {after}",
                    emit_skalp_sequence(before, resolver)
                ),
                None => format!("##{delay} {after}"),
            }
        }
        HirSequence::Repetition {
            sequence,
            kind,
            count,
        } => {
            let op = match kind {
                HirRepetitionKind::Consecutive => "[*",
                HirRepetitionKind::Goto => "[->",
                HirRepetitionKind::NonConsecutive => "[=",
            };
            let count = match count.max {
                Some(max) if max == count.min => format!("{max}"),
                Some(max) => format!("{}:{max}", count.min),
                None => format!("{}:$", count.min),
            };
            format!(
                "{}{op}{count}]",
                emit_skalp_sequence_operand(sequence, resolver)
            )
        }
        HirSequence::Intersect(a, b) => format!(
            "{} intersect {}",
            emit_skalp_sequence_operand(a, resolver),
            emit_skalp_sequence_operand(b, resolver)
        ),
        HirSequence::Throughout {
            condition,
            sequence,
        } => format!(
            "({}) throughout {}",
            emit_expression_inline(condition, resolver),
            emit_skalp_sequence_operand(sequence, resolver)
        ),
    }
}

/// Emit a sequence as an operand of another operator: in parentheses
fn emit_skalp_sequence_operand(seq: &HirSequence, resolver: &NameResolver) -> String {
    format!("({})", emit_skalp_sequence(seq, resolver))
}

/// Emit a covergroup in skalp syntax
fn emit_skalp_covergroup(
    out: &mut String,
    cg: &HirCovergroup,
    resolver: &NameResolver,
    level: usize,
) {
    let ind = indent(level);
    let inner = indent(level + 1);
    writeln!(
        out,
        "{ind}covergroup {} @({}) {{",
        cg.name,
        emit_skalp_clock_edge(&cg.sampling_event, resolver)
    )
    .unwrap();
    for cp in &cg.coverpoints {
        let expr = emit_expression_inline(&cp.expression, resolver);
        if cp.bins.is_empty() {
            writeln!(out, "{inner}coverpoint {}: {expr};", cp.name).unwrap();
            continue;
        }
        writeln!(out, "{inner}coverpoint {}: {expr} {{", cp.name).unwrap();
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
                            HirBinsValue::Value(v) => emit_expression_inline(v, resolver),
                            HirBinsValue::Range(low, high) => format!(
                                "[{}:{}]",
                                emit_expression_inline(low, resolver),
                                emit_expression_inline(high, resolver)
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
                HirBinsShape::Split(count) => {
                    format!("[{}]", emit_expression_inline(count, resolver))
                }
            };
            writeln!(out, "{inner}    {kw} {}{shape} = {values};", bins.name).unwrap();
        }
        writeln!(out, "{inner}}}").unwrap();
    }
    for cross in &cg.crosses {
        writeln!(
            out,
            "{inner}cross {} = {};",
            cross.name,
            cross.coverpoints.join(", ")
        )
        .unwrap();
    }
    writeln!(out, "{ind}}}").unwrap();
}

fn emit_generate_body(
    out: &mut String,
    body: &HirGenerateBody,
    resolver: &NameResolver,
    level: usize,
) {
    for signal in &body.signals {
        emit_signal(out, signal, resolver, level);
    }
    for inst in &body.instances {
        emit_instance(out, inst, resolver, level);
    }
    for eb in &body.event_blocks {
        emit_event_block(out, eb, resolver, level);
    }
    for assign in &body.assignments {
        emit_assignment(out, assign, resolver, level);
    }
    for stmt in &body.generate_stmts {
        emit_statement(out, stmt, resolver, level);
    }
}

fn emit_pattern(pat: &HirPattern) -> String {
    match pat {
        HirPattern::Literal(lit) => emit_literal(lit),
        HirPattern::Variable(name) => name.clone(),
        HirPattern::Wildcard => "_".to_string(),
        HirPattern::Tuple(pats) => {
            let inner: Vec<_> = pats.iter().map(emit_pattern).collect();
            format!("({})", inner.join(", "))
        }
        HirPattern::Path(enum_name, variant) => format!("{enum_name}::{variant}"),
        HirPattern::TupleVariant(enum_name, variant, bindings) => {
            let binding_names: Vec<_> = bindings.iter().map(|(name, _)| name.clone()).collect();
            format!("{enum_name}::{variant}({})", binding_names.join(", "))
        }
    }
}

fn emit_literal(lit: &HirLiteral) -> String {
    match lit {
        HirLiteral::Integer(n) => n.to_string(),
        HirLiteral::Boolean(b) => b.to_string(),
        HirLiteral::Float(f) => format!("{f}"),
        HirLiteral::String(s) => format!("\"{s}\""),
        HirLiteral::BitVector(bits) => {
            let mut s = String::from("0b");
            for b in bits.iter().rev() {
                s.push(if *b { '1' } else { '0' });
            }
            s
        }
    }
}

pub(crate) fn emit_expression_inline(expr: &HirExpression, resolver: &NameResolver) -> String {
    match expr {
        HirExpression::Literal(lit) => emit_literal(lit),
        HirExpression::Signal(id) => resolver.signal_name(*id).to_string(),
        HirExpression::Port(id) => resolver.port_name(*id).to_string(),
        HirExpression::Variable(id) => resolver.variable_name(*id).to_string(),
        HirExpression::Constant(id) => resolver.constant_name(*id).to_string(),
        HirExpression::GenericParam(name) => name.clone(),
        HirExpression::Binary(bin) => {
            let left = emit_expression_inline(&bin.left, resolver);
            let right = emit_expression_inline(&bin.right, resolver);
            let op = emit_binary_op(&bin.op);
            format!("({left} {op} {right})")
        }
        HirExpression::Unary(un) => {
            let operand = emit_expression_inline(&un.operand, resolver);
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
            let args: Vec<_> = call
                .args
                .iter()
                .map(|a| emit_expression_inline(a, resolver))
                .collect();
            format!("{}({})", call.function, args.join(", "))
        }
        HirExpression::Index(base, idx) => {
            format!(
                "{}[{}]",
                emit_expression_inline(base, resolver),
                emit_expression_inline(idx, resolver)
            )
        }
        HirExpression::Range(base, hi, lo) => {
            format!(
                "{}[{}..{}]",
                emit_expression_inline(base, resolver),
                emit_expression_inline(hi, resolver),
                emit_expression_inline(lo, resolver)
            )
        }
        HirExpression::FieldAccess { base, field } => {
            format!("{}.{field}", emit_expression_inline(base, resolver))
        }
        HirExpression::EnumVariant {
            enum_type, variant, ..
        } => {
            format!("{enum_type}::{variant}")
        }
        HirExpression::Concat(exprs) => {
            let parts: Vec<_> = exprs
                .iter()
                .map(|e| emit_expression_inline(e, resolver))
                .collect();
            format!("{{{}}}", parts.join(", "))
        }
        HirExpression::Ternary {
            condition,
            true_expr,
            false_expr,
        } => {
            format!(
                "if ({}) {{ {} }} else {{ {} }}",
                emit_expression_inline(condition, resolver),
                emit_expression_inline(true_expr, resolver),
                emit_expression_inline(false_expr, resolver)
            )
        }
        HirExpression::StructLiteral(sl) => {
            let fields: Vec<_> = sl
                .fields
                .iter()
                .map(|f| format!("{}: {}", f.name, emit_expression_inline(&f.value, resolver)))
                .collect();
            format!("{} {{ {} }}", sl.type_name, fields.join(", "))
        }
        HirExpression::ArrayLiteral(elems) => {
            let parts: Vec<_> = elems
                .iter()
                .map(|e| emit_expression_inline(e, resolver))
                .collect();
            format!("[{}]", parts.join(", "))
        }
        HirExpression::ArrayRepeat { value, count } => {
            format!(
                "[{}; {}]",
                emit_expression_inline(value, resolver),
                emit_expression_inline(count, resolver)
            )
        }
        HirExpression::TupleLiteral(elems) => {
            let parts: Vec<_> = elems
                .iter()
                .map(|e| emit_expression_inline(e, resolver))
                .collect();
            format!("({})", parts.join(", "))
        }
        HirExpression::Cast(cast) => {
            format!(
                "{} as {}",
                emit_expression_inline(&cast.expr, resolver),
                emit_type_inline(&cast.target_type)
            )
        }
        HirExpression::AssociatedConstant {
            type_name,
            constant_name,
        } => {
            format!("{type_name}::{constant_name}")
        }
        HirExpression::If(if_expr) => {
            format!(
                "if ({}) {{ {} }} else {{ {} }}",
                emit_expression_inline(&if_expr.condition, resolver),
                emit_expression_inline(&if_expr.then_expr, resolver),
                emit_expression_inline(&if_expr.else_expr, resolver)
            )
        }
        HirExpression::Match(match_expr) => {
            let mut s = format!(
                "match {} {{ ",
                emit_expression_inline(&match_expr.expr, resolver)
            );
            for arm in &match_expr.arms {
                write!(
                    s,
                    "{} => {}, ",
                    emit_pattern(&arm.pattern),
                    emit_expression_inline(&arm.expr, resolver)
                )
                .unwrap();
            }
            s.push('}');
            s
        }
        HirExpression::Block {
            statements,
            result_expr,
        } => {
            // For inline emission, just show the result expression
            let _ = statements;
            emit_expression_inline(result_expr, resolver)
        }
    }
}

fn emit_binary_op(op: &HirBinaryOp) -> &'static str {
    match op {
        HirBinaryOp::Add => "+",
        HirBinaryOp::WidenAdd => "+:",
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

pub(crate) fn emit_type(ty: &HirType, _resolver: &NameResolver) -> String {
    emit_type_inline(ty)
}

pub(crate) fn emit_type_inline(ty: &HirType) -> String {
    match ty {
        HirType::Bit(1) => "bit".to_string(),
        HirType::Bit(n) => format!("bit[{n}]"),
        HirType::Bool => "bool".to_string(),
        HirType::String => "string".to_string(),
        HirType::Logic(1) => "logic".to_string(),
        HirType::Logic(n) => format!("logic[{n}]"),
        HirType::Int(n) => format!("int[{n}]"),
        HirType::Nat(n) => format!("nat[{n}]"),
        HirType::Ncl(n) => format!("ncl[{n}]"),
        HirType::Clock(_) => "clock".to_string(),
        HirType::Reset { polarity, .. } => match polarity {
            HirResetPolarity::ActiveHigh => "reset(active_high)".to_string(),
            HirResetPolarity::ActiveLow => "reset(active_low)".to_string(),
        },
        HirType::Event => "event".to_string(),
        HirType::Stream(inner) => format!("stream<{}>", emit_type_inline(inner)),
        HirType::Array(inner, n) => format!("[{}; {n}]", emit_type_inline(inner)),
        HirType::Custom(name) => name.clone(),
        HirType::Struct(s) => s.name.clone(),
        HirType::Enum(e) => e.name.clone(),
        HirType::Union(u) => u.name.clone(),
        HirType::BitParam(p) => format!("bit[{p}]"),
        HirType::LogicParam(p) => format!("logic[{p}]"),
        HirType::IntParam(p) => format!("int[{p}]"),
        HirType::NatParam(p) => format!("nat[{p}]"),
        HirType::NclParam(p) => format!("ncl[{p}]"),
        HirType::BitExpr(e) => format!(
            "bit[{}]",
            emit_expression_inline(e, &NameResolver::from_empty())
        ),
        HirType::LogicExpr(e) => format!(
            "logic[{}]",
            emit_expression_inline(e, &NameResolver::from_empty())
        ),
        HirType::IntExpr(e) => format!(
            "int[{}]",
            emit_expression_inline(e, &NameResolver::from_empty())
        ),
        HirType::NatExpr(e) => format!(
            "nat[{}]",
            emit_expression_inline(e, &NameResolver::from_empty())
        ),
        HirType::NclExpr(e) => format!(
            "ncl[{}]",
            emit_expression_inline(e, &NameResolver::from_empty())
        ),
        HirType::ArrayExpr(inner, size) => format!(
            "[{}; {}]",
            emit_type_inline(inner),
            emit_expression_inline(size, &NameResolver::from_empty())
        ),
        HirType::Float16 => "fp16".to_string(),
        HirType::Float32 => "fp32".to_string(),
        HirType::Float64 => "fp64".to_string(),
        HirType::Vec2(inner) => format!("vec2<{}>", emit_type_inline(inner)),
        HirType::Vec3(inner) => format!("vec3<{}>", emit_type_inline(inner)),
        HirType::Vec4(inner) => format!("vec4<{}>", emit_type_inline(inner)),
        HirType::FpParametric { format } => format!(
            "fp<{}>",
            emit_expression_inline(format, &NameResolver::from_empty())
        ),
        HirType::FixedParametric {
            width,
            frac,
            signed,
        } => format!(
            "fixed<{}, {}, {}>",
            emit_expression_inline(width, &NameResolver::from_empty()),
            emit_expression_inline(frac, &NameResolver::from_empty()),
            emit_expression_inline(signed, &NameResolver::from_empty())
        ),
        HirType::IntParametric { width, signed } => format!(
            "int<{}, {}>",
            emit_expression_inline(width, &NameResolver::from_empty()),
            emit_expression_inline(signed, &NameResolver::from_empty())
        ),
        HirType::VecParametric {
            element_type,
            dimension,
        } => format!(
            "vec<{}, {}>",
            emit_type_inline(element_type),
            emit_expression_inline(dimension, &NameResolver::from_empty())
        ),
        HirType::Tuple(types) => {
            let parts: Vec<_> = types.iter().map(emit_type_inline).collect();
            format!("({})", parts.join(", "))
        }
    }
}

fn emit_lvalue(lval: &HirLValue, resolver: &NameResolver) -> String {
    match lval {
        HirLValue::Signal(id) => resolver.signal_name(*id).to_string(),
        HirLValue::Variable(id) => resolver.variable_name(*id).to_string(),
        HirLValue::Port(id) => resolver.port_name(*id).to_string(),
        HirLValue::Index(base, idx) => {
            format!(
                "{}[{}]",
                emit_lvalue(base, resolver),
                emit_expression_inline(idx, resolver)
            )
        }
        HirLValue::Range(base, hi, lo) => {
            format!(
                "{}[{}..{}]",
                emit_lvalue(base, resolver),
                emit_expression_inline(hi, resolver),
                emit_expression_inline(lo, resolver)
            )
        }
        HirLValue::FieldAccess { base, field } => {
            format!("{}.{field}", emit_lvalue(base, resolver))
        }
    }
}
