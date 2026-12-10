//! HIR-based code generation for skalp, VHDL, and SystemVerilog
//!
//! Generates source code directly from the HIR (High-level IR), enabling
//! transpilation between hardware description languages without going
//! through MIR lowering.

mod skalp_emit;
mod sv_emit;
mod sv_types;
mod vhdl_emit;
mod walk;

use anyhow::Result;
use skalp_frontend::hir::*;
use std::collections::HashMap;
use std::fmt::Write;

/// A generated output file: entity name + source code
pub struct GeneratedFile {
    pub name: String,
    pub code: String,
}

/// Fail when an emitter fell through to its "unsupported" placeholder.
///
/// The statement emitters write a COMMENT for constructs they cannot handle
/// (`// unsupported statement`), so the hardware silently disappears while the
/// build reports success. A comment is not an implementation: if a construct
/// reached the backend and produced nothing, the output does not describe the
/// design and the build must say so.
fn reject_unsupported(files: Vec<GeneratedFile>) -> Result<Vec<GeneratedFile>> {
    let mut offenders = Vec::new();
    for f in &files {
        for (i, line) in f.code.lines().enumerate() {
            if line.contains("unsupported statement")
                || line.contains("unsupported property")
                || line.contains("unsupported type")
                || line.contains("unsupported:")
            {
                offenders.push(format!("{}:{}: {}", f.name, i + 1, line.trim()));
            }
        }
    }
    if offenders.is_empty() {
        return Ok(files);
    }
    anyhow::bail!(
        "backend emitted placeholders for constructs it cannot express — the generated \
         source does not describe the design:\n  {}",
        offenders.join("\n  ")
    )
}

/// Generate skalp source code from HIR, one file per entity
pub fn generate_skalp_files(hir: &Hir) -> Result<Vec<GeneratedFile>> {
    let resolver = NameResolver::from_hir(hir);
    let filtered = filter_entities(hir);
    reject_unsupported(skalp_emit::emit_per_entity(&filtered, hir, &resolver)?)
}

/// Generate VHDL source code from HIR, one file per entity
pub fn generate_vhdl_files(hir: &Hir) -> Result<Vec<GeneratedFile>> {
    let resolver = NameResolver::from_hir(hir);
    let filtered = filter_entities(hir);
    reject_unsupported(vhdl_emit::emit_per_entity(&filtered, hir, &resolver)?)
}

/// Generate SystemVerilog source code from HIR, one file per entity
pub fn generate_systemverilog_files(hir: &Hir) -> Result<Vec<GeneratedFile>> {
    // SystemVerilog needs widths: `fp<IEEE754_32>` is 32 bits
    let mut concrete = hir.clone();
    skalp_frontend::concrete_types::concretize_parametric_types(&mut concrete);
    let hir = &concrete;
    let resolver = NameResolver::from_hir(hir);
    let filtered = filter_entities(hir);
    reject_unsupported(sv_emit::emit_per_entity(&filtered, hir, &resolver)?)
}

/// [`generate_systemverilog_files`] for the named entities only: the ones a
/// design is made of (`skalp_mir::MirCompiler::reachable_modules`), leaving
/// out library entities it does not use
pub fn generate_systemverilog_files_for(
    hir: &Hir,
    entities: &std::collections::HashSet<String>,
) -> Result<Vec<GeneratedFile>> {
    // SystemVerilog needs widths: `fp<IEEE754_32>` is 32 bits
    let mut concrete = hir.clone();
    skalp_frontend::concrete_types::concretize_parametric_types(&mut concrete);
    let hir = &concrete;
    let resolver = NameResolver::from_hir(hir);
    let filtered: Vec<&HirEntity> = filter_entities(hir)
        .into_iter()
        .filter(|e| entities.contains(&e.name))
        .collect();
    reject_unsupported(sv_emit::emit_per_entity(&filtered, hir, &resolver)?)
}

/// An error naming the hardware MIR lowering added that the HIR does not
/// describe (`skalp_mir::MirCompiler::hardware_passes`), if there is any:
/// SystemVerilog is emitted from HIR, so such a design has none yet
pub fn check_no_mir_only_hardware(mir_only: &[String]) -> Result<()> {
    if mir_only.is_empty() {
        return Ok(());
    }
    anyhow::bail!(
        "SystemVerilog cannot be emitted for this design yet: it has hardware only MIR \
         lowering adds, which the HIR does not describe (skalp issue #24):\n  - {}",
        mir_only.join("\n  - ")
    )
}

/// A design's SystemVerilog as one file, as `skalp build -t sv` writes it:
/// [`generate_systemverilog_files_for`] the entities the design is made of
/// (`skalp_mir::MirCompiler::reachable_modules`) in the prepared HIR
/// (`MirCompiler::prepared_hir`), the types package first since the modules
/// import it.
///
/// `mir_only` names the hardware MIR lowering added that the HIR does not
/// describe (`MirCompiler::hardware_passes`): such a design has no
/// SystemVerilog, and the error says why.
pub fn generate_systemverilog_design(
    hir: &Hir,
    entities: &std::collections::HashSet<String>,
    design: &str,
    mir_only: &[String],
) -> Result<String> {
    check_no_mir_only_hardware(mir_only)?;
    let mut files = generate_systemverilog_files_for(hir, entities)?;
    files.sort_by_key(|f| f.name != "skalp_types");
    let mut sv = format!("// Generated by SKALP compiler\n// Design: {design}\n\n");
    sv.push_str(
        &files
            .into_iter()
            .map(|f| f.code)
            .collect::<Vec<_>>()
            .join("\n"),
    );
    Ok(sv)
}

/// Generate skalp source code from HIR (single string, for backward compat)
pub fn generate_skalp_source(hir: &Hir) -> Result<String> {
    let files = generate_skalp_files(hir)?;
    Ok(files
        .into_iter()
        .map(|f| f.code)
        .collect::<Vec<_>>()
        .join("\n"))
}

/// Generate VHDL source code from HIR (single string, for backward compat)
pub fn generate_vhdl(hir: &Hir) -> Result<String> {
    let files = generate_vhdl_files(hir)?;
    Ok(files
        .into_iter()
        .map(|f| f.code)
        .collect::<Vec<_>>()
        .join("\n"))
}

/// Generate SystemVerilog source code from HIR (single string, for backward compat)
pub fn generate_systemverilog(hir: &Hir) -> Result<String> {
    let files = generate_systemverilog_files(hir)?;
    Ok(files
        .into_iter()
        .map(|f| f.code)
        .collect::<Vec<_>>()
        .join("\n"))
}

/// Filter entities: skip generic templates that have been monomorphized.
/// An entity with non-empty generics is a template; if a concrete specialization
/// (same name prefix + "_" suffix, empty generics) exists, skip the template.
fn filter_entities(hir: &Hir) -> Vec<&HirEntity> {
    let concrete_names: std::collections::HashSet<&str> = hir
        .entities
        .iter()
        .filter(|e| !e.is_generic())
        .map(|e| e.name.as_str())
        .collect();

    hir.entities
        .iter()
        .filter(|entity| {
            if !entity.is_generic() {
                // Concrete entity (clock or power domain lifetimes are not
                // parameters) — always emit
                true
            } else {
                // Generic template — skip if any monomorphized version
                // exists, or if it can't be one module (a parameter with no
                // default, such as a type: `FpConvert<FROM, TO>`); only its
                // specializations are hardware
                let has_specialization = concrete_names
                    .iter()
                    .any(|name| name.starts_with(&entity.name) && name.len() > entity.name.len());
                let all_defaults = entity.generics.iter().all(|g| {
                    g.default_value.is_some()
                        || matches!(
                            g.param_type,
                            HirGenericType::ClockDomain | HirGenericType::PowerDomain { .. }
                        )
                });
                !has_specialization && all_defaults
            }
        })
        .collect()
}

/// Maps numeric IDs back to names and types for readable emission
#[derive(Clone)]
pub(crate) struct NameResolver {
    pub ports: HashMap<PortId, (String, HirType)>,
    pub signals: HashMap<SignalId, (String, HirType)>,
    pub variables: HashMap<VariableId, (String, HirType)>,
    pub constants: HashMap<ConstantId, (String, HirType)>,
    pub entities: HashMap<EntityId, String>,
    pub functions: HashMap<FunctionId, String>,
    /// Instances by the variable their name is bound to (`inst.port` reads
    /// refer to that variable)
    pub instances: HashMap<VariableId, String>,
    /// Each entity's ports, in declaration order
    pub entity_ports: HashMap<EntityId, Vec<HirPort>>,
    /// Inside one module: the net that carries each (instance, output port)
    /// the port map leaves open, named so it clashes with nothing declared
    pub instance_nets: HashMap<(String, String), String>,
    /// Inside one module: variables bound by `let` in its event blocks,
    /// in order. They are declared once at module level (a procedural
    /// block cannot declare after a statement) and assigned where bound.
    pub block_lets: Vec<(VariableId, String, HirType)>,
    /// Enums by name (SystemVerilog output)
    pub enums: HashMap<String, HirEnumType>,
    /// SystemVerilog name of each (enum, variant) of a plain enum
    pub enum_members: HashMap<(String, String), String>,
    /// Set while emitting an assertion, assumption or cover condition, whose
    /// operators stay primitive (they must not stand for adder hardware)
    pub in_assertion: std::cell::Cell<bool>,
    /// Return type of each function, by name
    pub function_returns: HashMap<String, HirType>,
    /// Names of the non-generic functions (they shadow the bit builtins
    /// `clz`, `ctz`, `popcount`, `is_power_of_2`, `min` and `max`)
    pub plain_functions: std::collections::HashSet<String>,
}

impl NameResolver {
    pub fn from_hir(hir: &Hir) -> Self {
        let mut resolver = Self {
            ports: HashMap::new(),
            signals: HashMap::new(),
            variables: HashMap::new(),
            constants: HashMap::new(),
            entities: HashMap::new(),
            functions: HashMap::new(),
            instances: HashMap::new(),
            entity_ports: HashMap::new(),
            instance_nets: HashMap::new(),
            block_lets: Vec::new(),
            enums: HashMap::new(),
            enum_members: HashMap::new(),
            in_assertion: std::cell::Cell::new(false),
            function_returns: HashMap::new(),
            plain_functions: std::collections::HashSet::new(),
        };

        for entity in &hir.entities {
            resolver.entities.insert(entity.id, entity.name.clone());
            resolver
                .entity_ports
                .insert(entity.id, entity.ports.clone());
            for port in &entity.ports {
                resolver
                    .ports
                    .insert(port.id, (port.name.clone(), port.port_type.clone()));
            }
            for signal in &entity.signals {
                resolver
                    .signals
                    .insert(signal.id, (signal.name.clone(), signal.signal_type.clone()));
            }
        }

        for imp in &hir.implementations {
            for signal in &imp.signals {
                resolver
                    .signals
                    .insert(signal.id, (signal.name.clone(), signal.signal_type.clone()));
            }
            for variable in &imp.variables {
                resolver.variables.insert(
                    variable.id,
                    (variable.name.clone(), variable.var_type.clone()),
                );
            }
            for constant in &imp.constants {
                resolver.constants.insert(
                    constant.id,
                    (constant.name.clone(), constant.const_type.clone()),
                );
            }
            for func in &imp.functions {
                resolver.functions.insert(func.id, func.name.clone());
                if func.generics.is_empty() {
                    resolver.plain_functions.insert(func.name.clone());
                }
                if let Some(ret) = &func.return_type {
                    resolver
                        .function_returns
                        .insert(func.name.clone(), ret.clone());
                }
            }
            for inst in &imp.instances {
                if let Some(var) = inst.variable_id {
                    resolver.instances.insert(var, inst.name.clone());
                }
            }
        }

        for func in &hir.functions {
            resolver.functions.insert(func.id, func.name.clone());
            if func.generics.is_empty() {
                resolver.plain_functions.insert(func.name.clone());
            }
            if let Some(ret) = &func.return_type {
                resolver
                    .function_returns
                    .insert(func.name.clone(), ret.clone());
            }
        }

        resolver
    }

    pub fn port_name(&self, id: PortId) -> &str {
        self.ports
            .get(&id)
            .map(|(n, _)| n.as_str())
            .unwrap_or("unknown_port")
    }

    pub fn signal_name(&self, id: SignalId) -> &str {
        self.signals
            .get(&id)
            .map(|(n, _)| n.as_str())
            .unwrap_or("unknown_signal")
    }

    pub fn variable_name(&self, id: VariableId) -> &str {
        self.variables
            .get(&id)
            .map(|(n, _)| n.as_str())
            .or_else(|| self.instances.get(&id).map(String::as_str))
            .unwrap_or("unknown_var")
    }

    /// This resolver with `entity`'s own ports, signals, variables and
    /// instances taking precedence. IDs are allocated per source file, so
    /// a design built from several files can reuse one; inside a module
    /// the module's own declarations are the ones meant.
    pub fn scoped(&self, entity: &HirEntity, imp: Option<&HirImplementation>) -> Self {
        let mut r = self.clone();
        for port in &entity.ports {
            r.ports
                .insert(port.id, (port.name.clone(), port.port_type.clone()));
        }
        for signal in &entity.signals {
            r.signals
                .insert(signal.id, (signal.name.clone(), signal.signal_type.clone()));
        }
        if let Some(imp) = imp {
            for signal in &imp.signals {
                r.signals
                    .insert(signal.id, (signal.name.clone(), signal.signal_type.clone()));
            }
            for variable in &imp.variables {
                r.instances.remove(&variable.id);
                r.variables.insert(
                    variable.id,
                    (variable.name.clone(), variable.var_type.clone()),
                );
            }
            for constant in &imp.constants {
                r.constants.insert(
                    constant.id,
                    (constant.name.clone(), constant.const_type.clone()),
                );
            }
            for inst in &imp.instances {
                if let Some(var) = inst.variable_id {
                    r.variables.remove(&var);
                    r.instances.insert(var, inst.name.clone());
                }
            }

            // Name the nets of open instance outputs `<inst>_<port>`,
            // avoiding every name the module declares
            let mut used: std::collections::HashSet<String> = entity
                .ports
                .iter()
                .map(|p| p.name.clone())
                .chain(entity.signals.iter().map(|s| s.name.clone()))
                .chain(imp.signals.iter().map(|s| s.name.clone()))
                .chain(imp.variables.iter().map(|v| v.name.clone()))
                .chain(imp.constants.iter().map(|c| c.name.clone()))
                .chain(imp.instances.iter().map(|i| i.name.clone()))
                .collect();
            // `let` bindings in event blocks: one module-level variable
            // each, renamed where two blocks bind the same name
            let mut lets = Vec::new();
            for eb in &imp.event_blocks {
                collect_block_bindings(&eb.statements, &mut lets);
            }
            let mut seen = std::collections::HashSet::new();
            for binding in lets {
                match binding {
                    Binding::Let(l) => {
                        if !seen.insert(l.id) {
                            continue;
                        }
                        let mut name = l.name.clone();
                        let mut n = 1;
                        while used.contains(&name) {
                            name = format!("{}_{n}", l.name);
                            n += 1;
                        }
                        used.insert(name.clone());
                        r.instances.remove(&l.id);
                        r.variables.insert(l.id, (name.clone(), l.var_type.clone()));
                        r.block_lets.push((l.id, name, l.var_type.clone()));
                    }
                    Binding::ForIterator(id, name) => {
                        r.variables.insert(id, (name, HirType::Int(32)));
                    }
                }
            }

            for inst in &imp.instances {
                let Some(ports) = r.entity_ports.get(&inst.entity) else {
                    continue;
                };
                let open: Vec<String> = ports
                    .iter()
                    .filter(|p| matches!(p.direction, HirPortDirection::Output))
                    .filter(|p| !inst.connections.iter().any(|c| c.port == p.name))
                    .map(|p| p.name.clone())
                    .collect();
                for port in open {
                    let base = format!("{}_{}", inst.name, port);
                    let mut name = base.clone();
                    let mut n = 1;
                    while used.contains(&name) {
                        name = format!("{base}_{n}");
                        n += 1;
                    }
                    used.insert(name.clone());
                    r.instance_nets.insert((inst.name.clone(), port), name);
                }
            }
        }
        r
    }

    /// The instance whose name `id` is bound to, if it is one
    pub fn instance_name(&self, id: VariableId) -> Option<&str> {
        self.instances.get(&id).map(String::as_str)
    }

    pub fn constant_name(&self, id: ConstantId) -> &str {
        self.constants
            .get(&id)
            .map(|(n, _)| n.as_str())
            .unwrap_or("unknown_const")
    }

    pub fn entity_name(&self, id: EntityId) -> &str {
        self.entities
            .get(&id)
            .map(|n| n.as_str())
            .unwrap_or("unknown_entity")
    }

    pub fn port_type(&self, id: PortId) -> Option<&HirType> {
        self.ports.get(&id).map(|(_, t)| t)
    }

    pub fn signal_type(&self, id: SignalId) -> Option<&HirType> {
        self.signals.get(&id).map(|(_, t)| t)
    }

    pub(crate) fn from_empty() -> Self {
        Self {
            ports: HashMap::new(),
            signals: HashMap::new(),
            variables: HashMap::new(),
            constants: HashMap::new(),
            entities: HashMap::new(),
            functions: HashMap::new(),
            instances: HashMap::new(),
            entity_ports: HashMap::new(),
            instance_nets: HashMap::new(),
            block_lets: Vec::new(),
            enums: HashMap::new(),
            in_assertion: std::cell::Cell::new(false),
            function_returns: HashMap::new(),
            plain_functions: std::collections::HashSet::new(),
            enum_members: HashMap::new(),
        }
    }
}

/// A name bound inside procedural statements
pub(crate) enum Binding<'a> {
    Let(&'a HirLetStatement),
    ForIterator(VariableId, String),
}

/// Every `let` and loop iterator bound in `stmts`, nested ones included
pub(crate) fn collect_block_bindings<'a>(stmts: &'a [HirStatement], out: &mut Vec<Binding<'a>>) {
    for stmt in stmts {
        match stmt {
            HirStatement::Let(l) => out.push(Binding::Let(l)),
            HirStatement::If(i) => {
                collect_block_bindings(&i.then_statements, out);
                if let Some(e) = &i.else_statements {
                    collect_block_bindings(e, out);
                }
            }
            HirStatement::Match(m) => {
                for arm in &m.arms {
                    collect_block_bindings(&arm.statements, out);
                }
            }
            HirStatement::Block(b) => collect_block_bindings(b, out),
            HirStatement::For(f) => {
                out.push(Binding::ForIterator(f.iterator_var_id, f.iterator.clone()));
                collect_block_bindings(&f.body, out);
            }
            HirStatement::While(w) => collect_block_bindings(&w.body, out),
            _ => {}
        }
    }
}

/// Check if an output port is assigned inside any sequential (clocked) event block.
/// Used by SV emitter to decide `output reg` vs `output`.
pub(crate) fn is_port_sequential(port_id: PortId, imp: &HirImplementation) -> bool {
    for eb in &imp.event_blocks {
        let has_clock_edge = eb
            .triggers
            .iter()
            .any(|t| matches!(t.edge, HirEdgeType::Rising | HirEdgeType::Falling));
        if has_clock_edge {
            for stmt in &eb.statements {
                if lvalue_assigns_port(stmt, port_id) {
                    return true;
                }
            }
        }
    }
    false
}

/// Recursively check if a statement assigns to the given port.
fn lvalue_assigns_port(stmt: &HirStatement, port_id: PortId) -> bool {
    match stmt {
        HirStatement::Assignment(assign) => lvalue_contains_port(&assign.lhs, port_id),
        HirStatement::If(if_stmt) => {
            if_stmt
                .then_statements
                .iter()
                .any(|s| lvalue_assigns_port(s, port_id))
                || if_stmt
                    .else_statements
                    .as_ref()
                    .is_some_and(|stmts| stmts.iter().any(|s| lvalue_assigns_port(s, port_id)))
        }
        HirStatement::Match(match_stmt) => match_stmt.arms.iter().any(|arm| {
            arm.statements
                .iter()
                .any(|s| lvalue_assigns_port(s, port_id))
        }),
        HirStatement::Block(stmts) => stmts.iter().any(|s| lvalue_assigns_port(s, port_id)),
        HirStatement::For(for_stmt) => for_stmt
            .body
            .iter()
            .any(|s| lvalue_assigns_port(s, port_id)),
        _ => false,
    }
}

/// Check if an LValue contains a reference to the given port.
fn lvalue_contains_port(lval: &HirLValue, port_id: PortId) -> bool {
    match lval {
        HirLValue::Port(id) => *id == port_id,
        HirLValue::Index(base, _) | HirLValue::Range(base, _, _) => {
            lvalue_contains_port(base, port_id)
        }
        HirLValue::FieldAccess { base, .. } => lvalue_contains_port(base, port_id),
        _ => false,
    }
}

/// Emit comments with the given prefix and indentation
pub(crate) fn emit_comments(out: &mut String, comments: &[String], prefix: &str, indent: &str) {
    for comment in comments {
        let _ = writeln!(out, "{indent}{prefix} {comment}");
    }
}

/// Generate timing constraints TOML for vendor IP entities.
/// Returns None if no vendor IP configuration is present.
pub fn generate_constraints_toml(hir: &Hir) -> Result<Option<String>> {
    for entity in &hir.entities {
        if let Some(ref config) = entity.vendor_ip_config {
            let has_constraints = !config.clocks.is_empty()
                || !config.async_groups.is_empty()
                || !config.input_delays.is_empty()
                || !config.output_delays.is_empty();

            if !has_constraints {
                return Ok(None);
            }

            let mut out = String::new();
            writeln!(out, "# Timing constraints for {}", entity.name).unwrap();
            writeln!(out, "# Generated by Skalp - convert to XDC/SDC as needed").unwrap();
            writeln!(out).unwrap();

            for (port, freq) in &config.clocks {
                writeln!(out, "[clocks.{port}]").unwrap();
                writeln!(out, "port = \"{port}\"").unwrap();
                writeln!(out, "frequency_mhz = {freq}").unwrap();
                writeln!(out).unwrap();
            }

            for (clk1, clk2) in &config.async_groups {
                writeln!(out, "[[async_groups]]").unwrap();
                writeln!(out, "clocks = [\"{clk1}\", \"{clk2}\"]").unwrap();
                writeln!(out).unwrap();
            }

            for (port, delay, clock) in &config.input_delays {
                writeln!(out, "[[input_delays]]").unwrap();
                writeln!(out, "port = \"{port}\"").unwrap();
                writeln!(out, "delay_ns = {delay}").unwrap();
                writeln!(out, "clock = \"{clock}\"").unwrap();
                writeln!(out).unwrap();
            }

            for (port, delay, clock) in &config.output_delays {
                writeln!(out, "[[output_delays]]").unwrap();
                writeln!(out, "port = \"{port}\"").unwrap();
                writeln!(out, "delay_ns = {delay}").unwrap();
                writeln!(out, "clock = \"{clock}\"").unwrap();
                writeln!(out).unwrap();
            }

            return Ok(Some(out));
        }
    }
    Ok(None)
}

/// Generate indentation string
pub(crate) fn indent(level: usize) -> String {
    "    ".repeat(level)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn test_alu_transpile() {
        let source = r#"
// Arithmetic Logic Unit
entity ALU {
    in a: bit[32]
    in b: bit[32]
    in op: bit[3]
    in clk: clock
    out result: bit[32]
    out zero: bit[1]
}

impl ALU {
    signal result_comb: bit[32]

    // ALU operations
    result_comb = match op {
        0b000 => a + b,
        0b001 => a - b,
        0b010 => a & b,
        0b011 => a | b,
        _ => 0
    };

    zero = if result_comb == 0 { 1 } else { 0 };

    on(clk.rise) {
        result = result_comb
    }
}
"#;
        let hir = skalp_frontend::parse_and_build_hir(source).unwrap();

        let vhdl = generate_vhdl(&hir).unwrap();
        println!("=== VHDL ===\n{vhdl}");
        assert!(vhdl.contains("entity ALU is"));
        assert!(
            !vhdl.contains("match op"),
            "VHDL should not contain skalp match syntax"
        );
        assert!(
            vhdl.contains("when"),
            "VHDL should use when...else for match"
        );

        let sv = generate_systemverilog(&hir).unwrap();
        println!("=== SystemVerilog ===\n{sv}");
        assert!(sv.contains("module ALU"));
        assert!(
            !sv.contains("match op"),
            "SV should not contain skalp match syntax"
        );
        assert!(sv.contains("?"), "SV should use ternary for match");

        let sk = generate_skalp_source(&hir).unwrap();
        println!("=== Skalp (round-trip) ===\n{sk}");
        assert!(sk.contains("entity ALU"));
        assert!(
            sk.contains("0b000"),
            "Binary literals should preserve correct bit order"
        );
    }
}
