//! Associated constants (`T::ZERO`, `fp32::ONE`) resolved on HIR.
//!
//! In a specialization (`LightingPipeline_fp32`) a type parameter's constant
//! names the type it was specialized with, through the entity's
//! `specialized_type_args`. Its value comes from the traits the type
//! implements (`impl Numeric for q16_16 { const ZERO = .. }`), else from the
//! constants built into the numeric types (`ZERO`, `ONE`, `MAX_VALUE`,
//! `MIN_VALUE`, and `INFINITY`, `NEG_INFINITY`, `NAN` on the IEEE 754
//! formats), as MIR lowering resolves them.
//!
//! Resolving them here, before the operator passes, lets those passes see
//! the value: `dot < T::ZERO` on fp32 is then an `FpCompare` with a
//! constant operand, and every backend writes the constant's bits. A
//! constant this pass cannot resolve is left as it is, and MIR lowering
//! reports it.

use crate::hir::*;
use crate::ncl_streams::{map_expr_mut, map_statements_mut};

/// Resolve the associated constants in every non-generic implementation of
/// `hir`. `others` are the loaded module HIRs, searched for trait impls and
/// definitions too. Returns how many it resolved.
pub fn resolve_associated_constants(hir: &mut Hir, others: &[&Hir]) -> usize {
    let traits = TraitConstants::new(hir, others);
    let bindings: Vec<(EntityId, indexmap::IndexMap<String, HirType>)> = hir
        .entities
        .iter()
        .filter(|e| e.generics.is_empty())
        .map(|e| (e.id, e.specialized_type_args.clone()))
        .collect();
    let mut resolved = 0;
    for (entity, type_args) in bindings {
        for imp in hir
            .implementations
            .iter_mut()
            .filter(|i| i.entity == entity)
        {
            let mut resolve = |e: &mut HirExpression| {
                let value = match e {
                    HirExpression::AssociatedConstant {
                        type_name,
                        constant_name,
                    } => traits.value(type_name, constant_name, &type_args),
                    // The builder reads `Name::MEMBER` as an enum variant when
                    // it cannot tell what `Name` is (`fp<F>::ZERO`)
                    HirExpression::EnumVariant { enum_type, variant }
                        if !traits.enums.contains(enum_type.as_str()) =>
                    {
                        traits.value(enum_type, variant, &type_args)
                    }
                    _ => None,
                };
                if let Some(value) = value {
                    *e = value;
                    resolved += 1;
                }
            };
            for s in &mut imp.signals {
                if let Some(init) = &mut s.initial_value {
                    map_expr_mut(init, &mut resolve);
                }
            }
            for c in &mut imp.constants {
                map_expr_mut(&mut c.value, &mut resolve);
            }
            for a in &mut imp.assignments {
                map_expr_mut(&mut a.rhs, &mut resolve);
            }
            for inst in &mut imp.instances {
                for c in &mut inst.connections {
                    map_expr_mut(&mut c.expr, &mut resolve);
                }
            }
            for block in &mut imp.event_blocks {
                map_statements_mut(&mut block.statements, &mut resolve);
            }
            map_statements_mut(&mut imp.statements, &mut resolve);
        }
    }
    resolved
}

/// The trait impls and definitions of a design and its modules, which give
/// the associated constants
struct TraitConstants {
    impls: Vec<HirTraitImplementation>,
    definitions: Vec<HirTraitDefinition>,
    /// Names of the enums (whose `Enum::VARIANT` is not a constant)
    enums: std::collections::HashSet<String>,
}

impl TraitConstants {
    fn new(hir: &Hir, others: &[&Hir]) -> Self {
        let hirs = || std::iter::once(hir).chain(others.iter().copied());
        TraitConstants {
            impls: hirs()
                .flat_map(|h| h.trait_implementations.iter().cloned())
                .collect(),
            definitions: hirs()
                .flat_map(|h| h.trait_definitions.iter().cloned())
                .collect(),
            enums: hirs().flat_map(enum_names).collect(),
        }
    }

    /// `type_name::constant_name` as a value, `type_name` a parameter bound
    /// in `type_args` or a type's own name
    fn value(
        &self,
        type_name: &str,
        constant_name: &str,
        type_args: &indexmap::IndexMap<String, HirType>,
    ) -> Option<HirExpression> {
        let bound = type_args.get(type_name);
        let lookup = match bound {
            Some(ty) => lookup_name(ty)?,
            None => type_name.to_string(),
        };
        match self.in_traits(&lookup, constant_name) {
            Lookup::Found(value, declared) => {
                let value = *value;
                // The trait's declared type (`Self` is the type itself)
                let ty = declared.map(|t| match t {
                    HirType::Custom(n) if n == "Self" => bound
                        .cloned()
                        .unwrap_or_else(|| HirType::Custom(lookup.clone())),
                    other => other,
                });
                return Some(match ty {
                    Some(target_type) if !matches!(value, HirExpression::Cast(_)) => {
                        HirExpression::Cast(HirCastExpr {
                            expr: Box::new(value),
                            target_type,
                        })
                    }
                    _ => value,
                });
            }
            // An error MIR lowering reports
            Lookup::Ambiguous => return None,
            Lookup::None => {}
        }
        builtin_constant(&lookup, constant_name)
    }

    /// Among the traits `type_name` implements: the constant's value and
    /// the type the trait declares for it
    fn in_traits(&self, type_name: &str, constant_name: &str) -> Lookup {
        let mut found: Vec<(&str, HirExpression, Option<HirType>)> = Vec::new();
        {
            for imp in &self.impls {
                let TraitImplTarget::Type(target) = &imp.target else {
                    continue;
                };
                if !target_matches(target, type_name)
                    || found.iter().any(|(t, _, _)| *t == imp.trait_name)
                {
                    continue;
                }
                let declared = self
                    .definitions
                    .iter()
                    .find(|t| t.name == imp.trait_name)
                    .and_then(|t| {
                        t.associated_constants
                            .iter()
                            .find(|c| c.name == constant_name)
                    });
                let value = imp
                    .const_implementations
                    .iter()
                    .find(|c| c.name == constant_name)
                    .map(|c| &c.value)
                    .or_else(|| declared.and_then(|c| c.default_value.as_ref()));
                match value {
                    Some(value) => found.push((
                        imp.trait_name.as_str(),
                        value.clone(),
                        declared.map(|c| c.const_type.clone()),
                    )),
                    None if declared.is_some() => return Lookup::Ambiguous,
                    None => {}
                }
            }
        }
        match found.len() {
            0 => Lookup::None,
            1 => {
                let (_, value, ty) = found.pop().expect("one");
                Lookup::Found(Box::new(value), ty)
            }
            _ => Lookup::Ambiguous,
        }
    }
}

/// The enums a HIR declares or uses in a port or signal
fn enum_names(h: &Hir) -> Vec<String> {
    let types = h
        .user_defined_types
        .iter()
        .map(|u| &u.type_def)
        .chain(
            h.entities
                .iter()
                .flat_map(|e| e.ports.iter().map(|p| &p.port_type)),
        )
        .chain(
            h.implementations
                .iter()
                .flat_map(|i| i.signals.iter().map(|s| &s.signal_type)),
        );
    types
        .filter_map(|t| match t {
            HirType::Enum(e) => Some(e.name.clone()),
            _ => None,
        })
        .collect()
}

enum Lookup {
    Found(Box<HirExpression>, Option<HirType>),
    /// Two traits define it, or the impl gives no value: an error left to
    /// MIR lowering
    Ambiguous,
    None,
}

/// The name a type is looked up by in trait impls and built-in constants
/// (`fp32`, `nat[8]`, `MyStruct`)
fn lookup_name(ty: &HirType) -> Option<String> {
    Some(match ty {
        HirType::Custom(name) => name.clone(),
        HirType::Struct(s) => s.name.clone(),
        HirType::Enum(e) => e.name.clone(),
        HirType::Union(u) => u.name.clone(),
        HirType::Float16 => "fp16".to_string(),
        HirType::Float32 => "fp32".to_string(),
        HirType::Float64 => "fp64".to_string(),
        HirType::Bit(w) => format!("bit[{w}]"),
        HirType::Logic(w) => format!("logic[{w}]"),
        HirType::Nat(w) => format!("nat[{w}]"),
        HirType::Int(w) => format!("int[{w}]"),
        HirType::Bool => "bool".to_string(),
        _ => return None,
    })
}

/// Whether `impl .. for target` is an impl for the type named `type_name`
fn target_matches(target: &HirType, type_name: &str) -> bool {
    match target {
        HirType::Custom(name) => name == type_name,
        HirType::Struct(s) => s.name == type_name,
        HirType::Enum(e) => e.name == type_name,
        HirType::Union(u) => u.name == type_name,
        HirType::Float32 => type_name == "fp32",
        HirType::Float64 => type_name == "fp64",
        HirType::Float16 => type_name == "fp16",
        // `impl Trait for bit` matches every width
        HirType::Bit(1) => type_name.starts_with("bit["),
        HirType::Bit(w) => type_name == format!("bit[{w}]"),
        HirType::BitParam(_) => type_name.starts_with("bit["),
        HirType::Bool => type_name == "bool",
        HirType::Int(w) => type_name == format!("int[{w}]"),
        HirType::Nat(w) => type_name == format!("nat[{w}]"),
        HirType::Logic(w) => type_name == format!("logic[{w}]"),
        _ => false,
    }
}

/// The constants built into the numeric types, as their bit patterns
/// (`fp32::ONE` is `0x3F800000`)
fn builtin_constant(type_name: &str, constant_name: &str) -> Option<HirExpression> {
    // `fp<F>::ZERO` arrives without its format; zero is all zeros in every
    // format, the other constants are not
    if type_name == "fp" && constant_name == "ZERO" {
        return Some(HirExpression::Literal(HirLiteral::Integer(0)));
    }
    let float_format = match type_name {
        "fp16" => Some((5u32, 10u32)),
        "bf16" => Some((8, 7)),
        "fp32" => Some((8, 23)),
        "fp64" => Some((11, 52)),
        _ => None,
    };
    let (width, bits) = if let Some((exp_bits, man_bits)) = float_format {
        let width = 1 + exp_bits + man_bits;
        let bias = (1u64 << (exp_bits - 1)) - 1;
        let exp_all_ones = (1u64 << exp_bits) - 1;
        let sign = 1u64 << (width - 1);
        let man_all_ones = (1u64 << man_bits) - 1;
        let pack = |exp: u64, man: u64| (exp << man_bits) | man;
        let bits = match constant_name {
            "ZERO" => 0,
            "ONE" => pack(bias, 0),
            "MAX_VALUE" => pack(exp_all_ones - 1, man_all_ones),
            "MIN_VALUE" => sign | pack(exp_all_ones - 1, man_all_ones),
            "INFINITY" => pack(exp_all_ones, 0),
            "NEG_INFINITY" => sign | pack(exp_all_ones, 0),
            "NAN" => pack(exp_all_ones, 1u64 << (man_bits - 1)),
            _ => return None,
        };
        (width, bits)
    } else {
        let (signed, width) = if type_name == "bool" {
            (false, 1u32)
        } else {
            let (kind, rest) = type_name.split_once('[')?;
            let width: u32 = rest.strip_suffix(']')?.parse().ok()?;
            match kind {
                "bit" | "logic" | "nat" => (false, width),
                "int" => (true, width),
                _ => return None,
            }
        };
        if width == 0 || width > 64 {
            return None;
        }
        let mask = if width == 64 {
            u64::MAX
        } else {
            (1u64 << width) - 1
        };
        let bits = match (constant_name, signed) {
            ("ZERO", _) => 0,
            // int[1] holds 0 and -1
            ("ONE", true) if width == 1 => return None,
            ("ONE", _) => 1,
            ("MAX_VALUE", false) => mask,
            ("MAX_VALUE", true) => mask >> 1,
            ("MIN_VALUE", false) => 0,
            ("MIN_VALUE", true) => 1u64 << (width - 1),
            _ => return None,
        };
        (width, bits)
    };
    // Least significant bit first
    Some(HirExpression::Literal(HirLiteral::BitVector(
        (0..width).map(|i| (bits >> i) & 1 == 1).collect(),
    )))
}
