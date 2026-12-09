//! Named types (structs, unions, enums, aliases) for SystemVerilog output
//!
//! Every named type a design uses is declared once, in the package
//! [`TYPES_PACKAGE`], and each module imports it. Plain enums become
//! `typedef enum`; an enum whose variants carry data becomes a vector laid
//! out as the rest of the compiler lays it out: the variant's index (its
//! tag) in the low bits and its data above it.

use skalp_frontend::hir::*;
use std::collections::{HashMap, HashSet};

/// The package that holds the design's type definitions
pub(crate) const TYPES_PACKAGE: &str = "skalp_types";

/// A named type to declare
#[derive(Clone)]
pub(crate) enum TypeDef {
    Struct(HirStructType),
    Union(HirUnionType),
    Enum(HirEnumType),
    Alias(String, HirType),
}

impl TypeDef {
    fn name(&self) -> &str {
        match self {
            TypeDef::Struct(s) => &s.name,
            TypeDef::Union(u) => &u.name,
            TypeDef::Enum(e) => &e.name,
            TypeDef::Alias(n, _) => n,
        }
    }
}

/// Bits used for the tag of an enum with `n` variants (as in MIR lowering)
pub(crate) fn enum_tag_bits(n: usize) -> u32 {
    if n <= 1 {
        1
    } else {
        (n as f64).log2().ceil() as u32
    }
}

/// Whether any variant of `e` carries data
pub(crate) fn enum_has_payloads(e: &HirEnumType) -> bool {
    e.variants.iter().any(|v| v.associated_data.is_some())
}

/// Width in bits of a scalar type, if it has a fixed one
pub(crate) fn scalar_width(ty: &HirType) -> Option<u32> {
    match ty {
        HirType::Bit(w) | HirType::Logic(w) | HirType::Int(w) | HirType::Nat(w) => Some(*w),
        HirType::Bool | HirType::Clock(_) | HirType::Reset { .. } => Some(1),
        HirType::Float16 => Some(16),
        HirType::Float32 => Some(32),
        HirType::Float64 => Some(64),
        _ => None,
    }
}

/// The value of variant `idx` of a plain enum: its explicit value, else its index
pub(crate) fn enum_variant_value(e: &HirEnumType, idx: usize) -> Option<i64> {
    match &e.variants[idx].value {
        None => Some(idx as i64),
        Some(HirExpression::Literal(HirLiteral::Integer(v))) => Some(*v as i64),
        Some(_) => None,
    }
}

/// Collects the named types reachable from a design, definitions before uses
#[derive(Default)]
pub(crate) struct TypeCollector {
    defs: Vec<TypeDef>,
    seen: HashSet<String>,
    aliases: HashMap<String, HirType>,
}

impl TypeCollector {
    pub(crate) fn new(hir: &Hir) -> Self {
        let mut c = Self::default();
        for alias in &hir.type_aliases {
            if alias.generics.is_empty() {
                c.aliases
                    .insert(alias.name.clone(), alias.target_type.clone());
            }
        }
        c
    }

    /// Record `ty` and every named type inside it
    pub(crate) fn add(&mut self, ty: &HirType) {
        match ty {
            HirType::Struct(s) => {
                for f in &s.fields {
                    self.add(&f.field_type);
                }
                self.push(TypeDef::Struct(s.clone()));
            }
            HirType::Union(u) => {
                for f in &u.fields {
                    self.add(&f.field_type);
                }
                self.push(TypeDef::Union(u.clone()));
            }
            HirType::Enum(e) => self.push(TypeDef::Enum((**e).clone())),
            HirType::Array(inner, _) | HirType::ArrayExpr(inner, _) => self.add(inner),
            HirType::Custom(name) => {
                if let Some(target) = self.aliases.get(name).cloned() {
                    if !self.seen.contains(name) {
                        self.add(&target);
                        self.push(TypeDef::Alias(name.clone(), target));
                    }
                }
            }
            _ => {}
        }
    }

    fn push(&mut self, def: TypeDef) {
        if self.seen.insert(def.name().to_string()) {
            self.defs.push(def);
        }
    }

    pub(crate) fn finish(self) -> Vec<TypeDef> {
        self.defs
    }
}

/// Every type a set of modules (and the functions they call) uses
pub(crate) fn collect_design_types(hir: &Hir, entities: &[&HirEntity]) -> Vec<TypeDef> {
    let mut c = TypeCollector::new(hir);
    for udt in &hir.user_defined_types {
        c.add(&udt.type_def);
    }
    for entity in entities {
        for p in &entity.ports {
            c.add(&p.port_type);
        }
        for s in &entity.signals {
            c.add(&s.signal_type);
        }
        if let Some(imp) = hir.implementations.iter().find(|i| i.entity == entity.id) {
            for s in &imp.signals {
                c.add(&s.signal_type);
            }
            for v in &imp.variables {
                c.add(&v.var_type);
            }
            for k in &imp.constants {
                c.add(&k.const_type);
            }
            for f in &imp.functions {
                add_function_types(&mut c, f);
            }
        }
    }
    for f in &hir.functions {
        add_function_types(&mut c, f);
    }
    c.finish()
}

fn add_function_types(c: &mut TypeCollector, f: &HirFunction) {
    if !f.generics.is_empty() {
        return;
    }
    for p in &f.params {
        c.add(&p.param_type);
    }
    if let Some(rt) = &f.return_type {
        c.add(rt);
    }
}

/// The SystemVerilog member name of each plain-enum variant. A variant keeps
/// its own name unless two enums share it, then both are prefixed with
/// their enum's name (enum members share one namespace in SystemVerilog).
pub(crate) fn enum_member_names(defs: &[TypeDef]) -> HashMap<(String, String), String> {
    let mut count: HashMap<&str, usize> = HashMap::new();
    for def in defs {
        if let TypeDef::Enum(e) = def {
            if !enum_has_payloads(e) {
                for v in &e.variants {
                    *count.entry(v.name.as_str()).or_default() += 1;
                }
            }
        }
    }
    let mut names = HashMap::new();
    for def in defs {
        if let TypeDef::Enum(e) = def {
            if !enum_has_payloads(e) {
                for v in &e.variants {
                    let sv = if count[v.name.as_str()] > 1 {
                        format!("{}_{}", e.name, v.name)
                    } else {
                        v.name.clone()
                    };
                    names.insert((e.name.clone(), v.name.clone()), sv);
                }
            }
        }
    }
    names
}
