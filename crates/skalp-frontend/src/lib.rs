#![allow(dead_code, unused_variables, unused_imports)]
//! SKALP Frontend - Lexer, Parser, and AST
//!
//! This crate handles:
//! - Lexical analysis (tokenization)
//! - Parsing SKALP source to AST
//! - Semantic analysis and type checking
//! - HIR (High-level IR) generation

pub mod associated_constants;
pub mod ast;
pub mod boards;
pub mod concrete_types;
pub mod const_eval;
pub mod constraints;
pub mod debug_scan;
pub mod diagnostic_render;
pub mod formatter;
pub mod generics;
pub mod hardware_functions;
pub mod hir;
pub mod hir_builder;
pub mod hir_calls;
pub mod lexer;
pub mod macros;
pub mod memory_init;
pub mod module_resolver;
pub mod monomorphization;
pub mod ncl_bridge;
pub mod ncl_streams;
pub mod parse;
pub mod parser;
pub mod pipeline_lock;
pub mod pipeline_stages;
pub mod safety_attributes;
pub mod semantic;
pub mod span;
pub mod syntax;
pub mod trait_operators;
pub mod typeck;
pub mod types;

#[cfg(test)]
mod stream_test;

pub use hir::Hir;
pub use lexer::Lexer;
pub use parser::Parser;
pub use span::{LineIndex, SourceSpan};

use anyhow::{Context, Result};
use indexmap::{IndexMap, IndexSet};
use module_resolver::ModuleResolver;
use std::path::{Path, PathBuf};

/// Compilation context containing the main HIR and all loaded module HIRs
/// This allows the MIR compiler to resolve functions in their proper module scope
pub struct CompilationContext {
    /// The main/merged HIR for the top-level module
    pub main_hir: Hir,
    /// All loaded module HIRs (path -> HIR) for scope resolution
    pub module_hirs: IndexMap<PathBuf, Hir>,
    /// The module of the top entity asked for when building (see
    /// [`parse_and_build_compilation_context_for_top`]): the entity's own
    /// name, or for a generic entity its specialization with default generics.
    /// `None` when no top was asked for or the design does not define it.
    pub top_module: Option<String>,
}

/// Find the project root by searching for skalp.toml
///
/// Searches upward from the source file, but only up to 3 levels
/// to avoid finding unrelated project manifests
fn find_project_root(start_path: &Path) -> Option<PathBuf> {
    let mut current = start_path.to_path_buf();

    // If start_path is a file, start from its parent
    if current.is_file() {
        current = current.parent()?.to_path_buf();
    }

    // Walk up the directory tree looking for skalp.toml (max 3 levels)
    for _ in 0..3 {
        let manifest_path = current.join("skalp.toml");
        if manifest_path.exists() {
            return Some(current);
        }

        // Try to go up one level
        {
            let parent = current.parent()?;
            current = parent.to_path_buf()
        }
    }

    None
}

/// Parse and build HIR from a file with full module resolution
/// Returns a CompilationContext containing both the main HIR and all module HIRs
pub fn parse_and_build_compilation_context(file_path: &Path) -> Result<CompilationContext> {
    parse_and_build_compilation_context_for_device(file_path, None)
}

/// Like [`parse_and_build_compilation_context`], for a design built for
/// `device` (a part or family name, as `--device` takes it). The design can
/// then instantiate the vendor primitives of the device's family by name
/// (`inst o = ODDRX4 { ... }`) without declaring them: their declarations,
/// with a simulation model as the body, come from the family's primitive
/// library in the standard library (`skalp/primitives/<family>/`).
pub fn parse_and_build_compilation_context_for_device(
    file_path: &Path,
    device: Option<&str>,
) -> Result<CompilationContext> {
    let source = std::fs::read_to_string(file_path)
        .with_context(|| format!("Failed to read source file: {:?}", file_path))?;
    parse_and_build_compilation_context_from_source_for_device(file_path, source, device)
}

/// Like [`parse_and_build_compilation_context_for_device`], for running the
/// design from the entity `top`. A generic `top` runs with its default
/// generics, even when the file also uses other specializations of it, so it
/// is specialized that way too; [`CompilationContext::top_module`] names the
/// module to run. A generic `top` with a generic that has no default is an
/// error.
pub fn parse_and_build_compilation_context_for_top(
    file_path: &Path,
    device: Option<&str>,
    top: &str,
) -> Result<CompilationContext> {
    let source = std::fs::read_to_string(file_path)
        .with_context(|| format!("Failed to read source file: {:?}", file_path))?;
    build_compilation_context(file_path, source, device, Some(top))
}

/// Like [`parse_and_build_compilation_context`], for source text held in
/// memory, such as a design with generated debug logic added. `file_path`
/// still locates the modules it imports.
pub fn parse_and_build_compilation_context_from_source(
    file_path: &Path,
    source: String,
) -> Result<CompilationContext> {
    parse_and_build_compilation_context_from_source_for_device(file_path, source, None)
}

/// The primitive-library family of a device: the directory under
/// `skalp/primitives/` that holds the simulation models of its vendor
/// primitives. Part numbers and family aliases are accepted.
pub fn primitive_family(device: &str) -> Option<&'static str> {
    let d: String = device
        .to_ascii_lowercase()
        .chars()
        .filter(|c| c.is_ascii_alphanumeric())
        .collect();
    const NEXUS: [&str; 9] = [
        "nexus",
        "lfcpnx",
        "lifcl",
        "lfd2nx",
        "lfmxo5",
        "certus",
        "crosslink",
        "machxo5",
        "latticenexus",
    ];
    if NEXUS.iter().any(|p| d.starts_with(p)) {
        return Some("nexus");
    }
    if d.starts_with("ice40") || d.starts_with("ice5") {
        return Some("ice40");
    }
    if d.starts_with("xc7") || d.starts_with("artix7") || d.starts_with("kintex7") {
        return Some("xc7");
    }
    None
}

/// Merge the declarations of the target family's primitives that `hir` does
/// not declare itself (a design that declares a primitive keeps its own).
/// The models are built into SKALP (`skalp-stdlib`'s
/// `skalp/primitives/<family>/`); a family without a library adds nothing, so
/// a primitive it would need is reported as an unknown entity.
fn merge_primitive_library(hir: &mut Hir, device: &str) -> Result<()> {
    let Some(files) = primitive_family(device).and_then(skalp_stdlib::primitive_models) else {
        return Ok(());
    };
    for (name, source) in files {
        let module = primitive_library_hir(name, source)?;
        // Helper functions first, so the models that call them find them
        for function in &module.functions {
            if !hir.functions.iter().any(|f| f.name == function.name) {
                merge_symbol(hir, &module, &function.name)?;
            }
        }
        for entity in &module.entities {
            if !hir.entities.iter().any(|e| e.name == entity.name) {
                merge_symbol(hir, &module, &entity.name)?;
            }
        }
    }
    Ok(())
}

/// One file of a primitive library, parsed
fn primitive_library_hir(name: &str, source: &str) -> Result<Hir> {
    let (syntax_tree, parse_errors) = parse::parse_with_errors(source);
    if let Some(e) = parse_errors.first() {
        let line = source[..e.position.min(source.len())]
            .lines()
            .count()
            .max(1);
        anyhow::bail!(
            "primitive library {name}, line {line}: {} ({} parse errors)",
            e.message,
            parse_errors.len()
        );
    }
    let mut builder =
        hir_builder::HirBuilderContext::with_source(source, Some(PathBuf::from(name)));
    builder.build(&syntax_tree).map_err(|errors| {
        anyhow::anyhow!(
            "primitive library {name}: {}",
            errors
                .iter()
                .map(|e| e.to_string())
                .collect::<Vec<_>>()
                .join("\n  ")
        )
    })
}

/// [`parse_and_build_compilation_context_from_source`] for a design built for
/// `device` (see [`parse_and_build_compilation_context_for_device`])
pub fn parse_and_build_compilation_context_from_source_for_device(
    file_path: &Path,
    source: String,
    device: Option<&str>,
) -> Result<CompilationContext> {
    build_compilation_context(file_path, source, device, None)
}

fn build_compilation_context(
    file_path: &Path,
    source: String,
    device: Option<&str>,
    top: Option<&str>,
) -> Result<CompilationContext> {
    use module_resolver::ModuleResolver;

    // Find the project root by looking for skalp.toml
    let root_dir = find_project_root(file_path).unwrap_or_else(|| {
        file_path
            .parent()
            .unwrap_or_else(|| Path::new("."))
            .to_path_buf()
    });

    // Create module resolver, with the project's dependencies
    let mut resolver = ModuleResolver::new(root_dir);
    resolver.load_packages()?;

    // Parse source to syntax tree
    let (syntax_tree, parse_errors) = parse::parse_with_errors(&source);

    if !parse_errors.is_empty() {
        let filename = file_path.display().to_string();
        let renderer = diagnostic_render::DiagnosticRenderer::new(&filename, &source);
        let diags: Vec<diagnostic_render::DiagnosticMessage> = parse_errors
            .iter()
            .map(|e| diagnostic_render::DiagnosticMessage {
                severity: diagnostic_render::Severity::Error,
                message: &e.message,
                start: e.position,
                end: e.position, // ParseError has only a point position
                labels: &[],
            })
            .collect();

        for d in &diags {
            renderer.emit(d);
        }

        let rendered = renderer.render_all_to_string(&diags);
        anyhow::bail!(
            "Parsing failed with {} error(s):\n{}",
            parse_errors.len(),
            rendered
        );
    }

    // Entities that share a name with an entity of another file get names of
    // their own, so the design keeps them apart
    resolver
        .plan_entity_names(file_path, &syntax_tree)
        .context("Failed to resolve the entities the design's files import")?;

    // Build HIR (first pass - will have incomplete instances for imported entities)
    let mut builder =
        hir_builder::HirBuilderContext::with_source(&source, Some(file_path.to_path_buf()));
    builder.set_entity_names(resolver.entity_names_for(file_path));
    let mut hir = builder.build(&syntax_tree).map_err(|errors| {
        let filename = file_path.display().to_string();
        let renderer = diagnostic_render::DiagnosticRenderer::new(&filename, &source);
        let diags: Vec<diagnostic_render::DiagnosticMessage> = errors
            .iter()
            .map(|e| {
                let (start, end) = e.span.as_ref().map(|s| (s.start, s.end)).unwrap_or((0, 0));
                diagnostic_render::DiagnosticMessage {
                    severity: diagnostic_render::Severity::Error,
                    message: &e.message,
                    start,
                    end,
                    labels: &[],
                }
            })
            .collect();

        for d in &diags {
            renderer.emit(d);
        }

        let rendered = renderer.render_all_to_string(&diags);
        anyhow::anyhow!("HIR build failed:\n{}", rendered)
    })?;

    // Record which entities are defined in the main file itself — imports have not
    // been merged yet, so hir.entities is exactly the main file's entity set.
    // Used later to scope MIR conversion errors to reachable modules.
    let main_entity_names: Vec<String> = hir.entities.iter().map(|e| e.name.clone()).collect();

    // Resolve and load all dependencies
    let dependencies = resolver
        .resolve_dependencies(&hir)
        .context("Failed to resolve module dependencies")?;

    // Merge symbols from dependencies into HIR
    hir = merge_imports(&hir, &dependencies, &resolver)
        .context("Failed to merge imported symbols")?;

    // Preload stdlib numeric modules for fp32/fp16/fp64 trait implementations
    // This ensures trait implementations are available even without explicit imports
    resolver
        .preload_stdlib_numeric()
        .context("Failed to preload stdlib numeric modules")?;

    // The vendor primitives of the target device's family, with their
    // simulation models
    if let Some(device) = device {
        merge_primitive_library(&mut hir, device)?;
    }

    // Second pass: Rebuild instances now that all entities are available
    // BUG FIX: Rebuild instances for ALL loaded modules, not just the main file
    // Previously, when cc_cv.sk was parsed, PiController wasn't available yet,
    // so `let voltage_loop = PiController { ... }` failed to build as an instance.
    // Now we rebuild instances for all modules after the merge.
    hir = rebuild_instances_for_all_modules(&hir, file_path, &source, &resolver)
        .context("Failed to rebuild instances with imports")?;

    // All imports are merged and instances rebuilt: any instance whose entity is
    // still unresolved names an entity that does not exist. Silently dropping it
    // would emit wrong hardware (the instance simply vanishes), so fail instead.
    if !hir.unresolved_instances.is_empty() {
        let details = hir
            .unresolved_instances
            .iter()
            .map(|(inst, entity)| format!("`{}` (instance `{}`)", entity, inst))
            .collect::<Vec<_>>()
            .join(", ");
        anyhow::bail!(
            "unknown entity in instantiation: {} — no entity with this name exists in the design or its imports",
            details
        );
    }

    // Every generic argument must bind a generic the entity has: a named
    // argument whose name the entity lacks (a typo, or a generic that lives on
    // another entity) was dropped and the default used, silently building
    // different hardware from what the source asks for
    check_instance_generic_args(&hir)?;

    // Ports bound to a board's pins take their pins from it, and every pin
    // of an entity on a board is checked against it
    boards::resolve_board_bindings(&mut hir)
        .map_err(|errors| anyhow::anyhow!("board pin errors:\n  {}", errors.join("\n  ")))?;

    // Monomorphize
    use monomorphization::MonomorphizationEngine;
    let mut engine =
        MonomorphizationEngine::new().with_tops(top.map(str::to_string).into_iter().collect());
    let mut monomorphized_hir = engine.monomorphize(&hir);
    monomorphized_hir.main_entity_names = main_entity_names;
    let top_module = match top {
        Some(top) => match engine.top_name(top) {
            Some(name) => Some(name.to_string()),
            None if hir.entities.iter().any(|e| e.name == top) => anyhow::bail!(
                "top entity `{top}` has a generic without a default value, so it cannot \
                 run on its own: give every generic a default, or run an entity that \
                 instantiates it"
            ),
            None => None,
        },
        None => None,
    };

    // Extract all loaded module HIRs from the resolver
    let mut module_hirs: IndexMap<PathBuf, Hir> = resolver
        .loaded_modules()
        .map(|(path, hir)| (path.clone(), hir.clone()))
        .collect();

    // An async entity has no clock: each step takes as long as its own
    // logic, so there are no stages to add or registers to retime.
    // #[pipeline] and #[retime] on one are ignored, which lets one source
    // serve both a clocked and an async build of a design.
    let mut ignored = strip_async_pipelining(&mut monomorphized_hir);
    for module in module_hirs.values_mut() {
        ignored.extend(strip_async_pipelining(module));
    }
    ignored.sort();
    ignored.dedup();
    for name in ignored {
        tracing::info!(
            "`{name}` is async: its #[pipeline] / #[retime] is ignored (an async entity has \
             no clock to pipeline against)"
        );
    }

    // Latencies synthesis chose for bare #[pipeline] entities: the design's
    // own lock file, then the lock files beside the files defining them
    let defining = pipeline_lock::defining_files(&module_hirs);
    let (lock, taken) = pipeline_lock::with_entity_locks(
        pipeline_lock::read(file_path)?,
        &mut monomorphized_hir,
        &defining,
    )?;
    for (name, from) in taken {
        tracing::info!(
            "`{name}` takes its #[pipeline] latency from {}",
            from.display()
        );
    }
    for name in pipeline_lock::apply(&mut monomorphized_hir, &lock) {
        tracing::warn!(
            "`{name}` has #[pipeline] without stages and {} records no latency for it, \
             so it keeps its own; synthesis for a target clock records one",
            pipeline_lock::lock_path(file_path).display()
        );
    }

    Ok(CompilationContext {
        main_hir: monomorphized_hir,
        module_hirs,
        top_module,
    })
}

/// Drop `#[pipeline]` / `#[retime]` from the async entities of `hir`,
/// returning their names
/// Fail on an instance whose generic arguments name a generic its entity
/// does not have, or give more positional arguments than it has generics.
fn check_instance_generic_args(hir: &Hir) -> Result<()> {
    let mut errors = Vec::new();
    for imp in &hir.implementations {
        let parent = hir
            .entities
            .iter()
            .find(|e| e.id == imp.entity)
            .map(|e| e.name.as_str())
            .unwrap_or("?");
        for inst in &imp.instances {
            let Some(entity) = hir.entities.iter().find(|e| e.id == inst.entity) else {
                continue;
            };
            for name in inst.named_generic_args.keys() {
                if !entity.generics.iter().any(|g| &g.name == name) {
                    let known = entity
                        .generics
                        .iter()
                        .map(|g| g.name.as_str())
                        .collect::<Vec<_>>()
                        .join(", ");
                    errors.push(format!(
                        "instance `{}` in `{}`: `{}` has no generic `{}` (its generics: {})",
                        inst.name,
                        parent,
                        entity.name,
                        name,
                        if known.is_empty() { "none" } else { &known }
                    ));
                }
            }
            if inst.generic_args.len() > entity.generics.len() {
                errors.push(format!(
                    "instance `{}` in `{}`: {} generic arguments for `{}`, which has {}",
                    inst.name,
                    parent,
                    inst.generic_args.len(),
                    entity.name,
                    entity.generics.len()
                ));
            }
        }
    }
    if errors.is_empty() {
        Ok(())
    } else {
        anyhow::bail!("bad generic arguments:\n  {}", errors.join("\n  "))
    }
}

fn strip_async_pipelining(hir: &mut Hir) -> Vec<String> {
    hir.entities
        .iter_mut()
        .filter(|e| e.is_async)
        .filter_map(|e| e.pipeline_config.take().map(|_| e.name.clone()))
        .collect()
}

/// Parse and build HIR from a file with full module resolution (backward compatibility)
/// Returns only the main HIR. For proper module scope resolution, use parse_and_build_compilation_context()
pub fn parse_and_build_hir_from_file(file_path: &Path) -> Result<Hir> {
    let context = parse_and_build_compilation_context(file_path)?;
    Ok(context.main_hir)
}

/// Rebuild instances with imported entities now available
fn rebuild_instances_with_imports(
    hir: &Hir,
    file_path: &Path,
    entity_names: IndexMap<String, String>,
) -> Result<Hir> {
    let source = std::fs::read_to_string(file_path)
        .with_context(|| format!("Failed to read source file for rebuild: {:?}", file_path))?;
    rebuild_instances_from_source(hir, file_path, &source, entity_names)
}

/// Rebuild instances of `source`, the text of `file_path`, with imported
/// entities now available. The text is passed in rather than re-read, so a
/// design built from edited source (such as `synth --debug`) keeps its edits.
/// `entity_names` maps the file's names for entities to their design-wide
/// names (see `ModuleResolver::plan_entity_names`).
fn rebuild_instances_from_source(
    hir: &Hir,
    file_path: &Path,
    source: &str,
    entity_names: IndexMap<String, String>,
) -> Result<Hir> {
    // Parse to syntax tree
    let (syntax_tree, _) = parse::parse_with_errors(source);

    // Create a new builder with all entities pre-registered
    let mut builder =
        hir_builder::HirBuilderContext::with_source(source, Some(file_path.to_path_buf()));
    builder.set_entity_names(entity_names);

    // Pre-register all entities in the symbol table
    for entity in &hir.entities {
        builder.preregister_entity(entity);
    }

    // Pre-register all functions with their return types (BUG FIX #67)
    // This ensures imported function return types are available for type inference

    // Preregister top-level functions (these come from imports like 'use foo::*')
    for function in &hir.functions {
        builder.preregister_function(function);
    }

    // Preregister functions from implementation blocks
    for implementation in &hir.implementations {
        for function in &implementation.functions {
            builder.preregister_function(function);
        }
    }

    // Pre-register distinct types so they're available during type resolution
    // This is critical for trait-based FP operators: `use skalp::numeric::formats::fp32`
    for distinct in &hir.distinct_types {
        builder.preregister_distinct_type(distinct);
    }

    // BUG FIX #117: Pre-register type aliases from merged HIR (for width resolution)
    for type_alias in &hir.type_aliases {
        builder.preregister_type_alias(type_alias);
    }

    // Pre-register constants from impl blocks (BUG #170 FIX)
    // This is critical for const generic resolution: `FpAdd<IEEE754_32>`
    // IEEE754_32 needs to be in the symbol table so it resolves to Constant(id)
    // instead of GenericParam("IEEE754_32")
    for implementation in &hir.implementations {
        for constant in &implementation.constants {
            builder.preregister_constant(constant);
        }
    }

    // Rebuild implementations (this will now find imported entities)
    let rebuilt_hir = builder.build(&syntax_tree).map_err(|errors| {
        anyhow::anyhow!(
            "HIR rebuild failed: {}",
            errors
                .first()
                .map(|e| e.to_string())
                .unwrap_or_else(|| "unknown error".to_string())
        )
    })?;

    // Keep all entities from the merged HIR (including imports)
    // But use implementations from the rebuilt HIR (which now have correct instances)
    // ALSO replace main file entities with rebuilt ones (they have correct port types from pre-registered distinct types)
    //
    // CRITICAL: Entity IDs from rebuilt_hir may collide with IDs in hir!
    // The parser assigns IDs starting from 0 for each fresh parse.
    // We must remap rebuilt entity IDs to avoid collision.
    let mut final_hir = hir.clone();

    // Find the maximum entity ID in hir to start remapping from
    let max_existing_id = hir.entities.iter().map(|e| e.id.0).max().unwrap_or(0);

    // Build a remapping table for rebuilt entity IDs
    // Map each rebuilt entity ID to a new unique ID
    let mut rebuilt_id_remap: std::collections::HashMap<hir::EntityId, hir::EntityId> =
        std::collections::HashMap::new();
    let mut next_new_id = max_existing_id + 1;
    for entity in &rebuilt_hir.entities {
        // Check if this entity should keep its ID (if it exists in hir with the same ID and name)
        let keep_existing_id = hir
            .entities
            .iter()
            .find(|e| e.name == entity.name)
            .map(|e| e.id);

        if let Some(existing_id) = keep_existing_id {
            // Remap to the existing ID from hir
            rebuilt_id_remap.insert(entity.id, existing_id);
        } else {
            // Assign a new unique ID
            rebuilt_id_remap.insert(entity.id, hir::EntityId(next_new_id));
            next_new_id += 1;
        }
    }

    // Replace main file entities with rebuilt entities (they have correct port types)
    // The rebuilt HIR has types resolved with pre-registered distinct types (e.g., Custom("fp32") instead of Float32)
    let rebuilt_entity_names: std::collections::HashSet<_> = rebuilt_hir
        .entities
        .iter()
        .map(|e| e.name.clone())
        .collect();
    final_hir
        .entities
        .retain(|e| !rebuilt_entity_names.contains(&e.name));

    // Add rebuilt entities with remapped IDs
    for mut entity in rebuilt_hir.entities.clone() {
        if let Some(&new_id) = rebuilt_id_remap.get(&entity.id) {
            entity.id = new_id;
        }
        final_hir.entities.push(entity);
    }

    // CRITICAL FIX (Bug #22 & #34): Don't overwrite ALL implementations!
    // The merged HIR includes implementations from imported modules (like AsyncFifo).
    // It also includes imported constants in the global implementation block (EntityId(0)).
    // Only replace implementations for entities that were rebuilt (main file entities).
    // But preserve imported constants in the global implementation block.
    //
    // BUG FIX: Match implementations by entity NAME, not entity ID!
    // Entity IDs from the rebuilt HIR start fresh at 0, which can collide with
    // entity IDs from the original HIR. Matching by name ensures we replace
    // the correct implementations.

    // Save the imported constants from the global implementation block before modifying
    let mut imported_constants = Vec::new();
    if let Some(global_impl) = final_hir
        .implementations
        .iter()
        .find(|i| i.entity == hir::EntityId::GLOBAL_IMPL)
    {
        imported_constants = global_impl.constants.clone();
    }

    // Build a map from entity ID to entity name for the rebuilt HIR
    let rebuilt_entity_id_to_name: std::collections::HashMap<_, _> = rebuilt_hir
        .entities
        .iter()
        .map(|e| (e.id, e.name.clone()))
        .collect();

    // Find which entity NAMES have implementations in the rebuilt HIR
    let rebuilt_entity_names_with_impls: std::collections::HashSet<_> = rebuilt_hir
        .implementations
        .iter()
        .filter_map(|impl_block| rebuilt_entity_id_to_name.get(&impl_block.entity).cloned())
        .collect();

    // Build a map from entity ID to entity name for the original HIR
    let original_entity_id_to_name: std::collections::HashMap<_, _> = hir
        .entities
        .iter()
        .map(|e| (e.id, e.name.clone()))
        .collect();

    // Keep only imported implementations (those whose entity NAME was NOT rebuilt)
    // Also keep global impl (EntityId::GLOBAL_IMPL)
    final_hir.implementations.retain(|impl_block| {
        if impl_block.entity == hir::EntityId::GLOBAL_IMPL {
            // Global impl needs special handling below
            return true;
        }
        // Look up the entity name for this implementation
        if let Some(entity_name) = original_entity_id_to_name.get(&impl_block.entity) {
            // Keep if this entity was NOT rebuilt
            !rebuilt_entity_names_with_impls.contains(entity_name)
        } else {
            // Unknown entity ID - keep it to be safe
            true
        }
    });

    // Remap rebuilt implementations using the ID remap table
    for mut impl_block in rebuilt_hir.implementations {
        if impl_block.entity == hir::EntityId::GLOBAL_IMPL {
            // Handle global impl separately below
            continue;
        }
        // Remap implementation's entity ID
        if let Some(&new_entity_id) = rebuilt_id_remap.get(&impl_block.entity) {
            impl_block.entity = new_entity_id;

            // Also remap instance entity IDs
            for instance in &mut impl_block.instances {
                if let Some(&new_inst_entity_id) = rebuilt_id_remap.get(&instance.entity) {
                    instance.entity = new_inst_entity_id;
                }
            }

            final_hir.implementations.push(impl_block);
        } else {
            // Entity not in remap table - this shouldn't happen for valid impls
        }
    }

    // BUG #34 FIX: Restore imported constants to the global implementation block
    if !imported_constants.is_empty() {
        // Find or create the global implementation block
        if let Some(global_impl) = final_hir
            .implementations
            .iter_mut()
            .find(|i| i.entity == hir::EntityId::GLOBAL_IMPL)
        {
            // Merge imported constants with any constants from the rebuilt HIR
            // Add imported constants that aren't already present
            for imported_const in imported_constants {
                if !global_impl
                    .constants
                    .iter()
                    .any(|c| c.name == imported_const.name)
                {
                    global_impl.constants.push(imported_const);
                }
            }
        } else {
            // No global implementation block exists - create one with the imported constants
            final_hir.implementations.push(hir::HirImplementation {
                name: None,
                entity: hir::EntityId::GLOBAL_IMPL,
                signals: Vec::new(),
                variables: Vec::new(),
                constants: imported_constants,
                functions: Vec::new(),
                event_blocks: Vec::new(),
                assignments: Vec::new(),
                instances: Vec::new(),
                covergroups: Vec::new(),
                formal_blocks: Vec::new(),
                statements: Vec::new(),
            });
        }
    }

    // The rebuild pass ran with all imported entities pre-registered, so its
    // unresolved-instance list is authoritative: anything still unresolved here
    // names an entity that genuinely does not exist anywhere.
    final_hir.unresolved_instances = rebuilt_hir.unresolved_instances.clone();

    Ok(final_hir)
}

/// Rebuild instances for all modules, not just the main file
/// BUG FIX: When cc_cv.sk is parsed initially, PiController isn't available yet,
/// so `let voltage_loop = PiController { ... }` fails to build as an instance.
/// This function rebuilds instances for all loaded modules after the merge.
fn rebuild_instances_for_all_modules(
    hir: &Hir,
    main_file_path: &Path,
    main_source: &str,
    resolver: &ModuleResolver,
) -> Result<Hir> {
    use std::collections::HashSet;

    // Start with the main file rebuild, from the text that was parsed
    let mut result_hir = rebuild_instances_from_source(
        hir,
        main_file_path,
        main_source,
        resolver.entity_names_for(main_file_path),
    )
    .context("Failed to rebuild main file instances")?;

    // Collect all loaded module paths (excluding stdlib and main file)
    let module_paths: Vec<PathBuf> = resolver
        .loaded_modules()
        .map(|(path, _)| path.clone())
        .filter(|path| {
            // Skip the main file (already processed)
            path != main_file_path &&
            // Skip stdlib modules - they don't have cross-module instance dependencies
            !path.to_string_lossy().contains("skalp/lib") &&
            !path.to_string_lossy().contains("stdlib")
        })
        .collect();

    // For each module, rebuild its instances
    for module_path in &module_paths {
        // Rebuild this module's instances with full entity set
        match rebuild_instances_with_imports(
            &result_hir,
            module_path,
            resolver.entity_names_for(module_path),
        ) {
            Ok(rebuilt) => {
                // Build a map of entity name -> instances in rebuilt HIR
                // Only update implementations that now have MORE instances
                let mut rebuilt_instances_by_name: IndexMap<String, Vec<hir::HirInstance>> =
                    IndexMap::new();
                for rebuilt_impl in &rebuilt.implementations {
                    // Find entity name - first try rebuilt.entities, then result_hir.entities
                    let entity_name = rebuilt
                        .entities
                        .iter()
                        .find(|e| e.id == rebuilt_impl.entity)
                        .map(|e| e.name.clone())
                        .or_else(|| {
                            result_hir
                                .entities
                                .iter()
                                .find(|e| e.id == rebuilt_impl.entity)
                                .map(|e| e.name.clone())
                        });

                    if let Some(ref name) = entity_name {
                        if !rebuilt_impl.instances.is_empty() {
                            rebuilt_instances_by_name
                                .insert(name.clone(), rebuilt_impl.instances.clone());
                        }
                    }
                }

                // Update implementations in result_hir
                for (entity_name, rebuilt_instances) in &rebuilt_instances_by_name {
                    // Find the entity in result_hir by name
                    let result_entity = result_hir
                        .entities
                        .iter()
                        .find(|e| &e.name == entity_name)
                        .cloned();

                    // Find the entity in rebuilt by name
                    let rebuilt_entity = rebuilt
                        .entities
                        .iter()
                        .find(|e| &e.name == entity_name)
                        .cloned();

                    if let Some(ref result_ent) = result_entity {
                        // Build port/signal ID remap from rebuilt entity to result entity
                        // This maps port names to (rebuilt_id, result_id) for remapping
                        let mut port_remap: std::collections::HashMap<hir::PortId, hir::PortId> =
                            std::collections::HashMap::new();
                        let mut signal_remap: std::collections::HashMap<
                            hir::SignalId,
                            hir::SignalId,
                        > = std::collections::HashMap::new();

                        if let Some(ref rebuilt_ent) = rebuilt_entity {
                            // Build port ID remap by name
                            for rebuilt_port in &rebuilt_ent.ports {
                                if let Some(result_port) = result_ent
                                    .ports
                                    .iter()
                                    .find(|p| p.name == rebuilt_port.name)
                                {
                                    if rebuilt_port.id != result_port.id {
                                        port_remap.insert(rebuilt_port.id, result_port.id);
                                    }
                                }
                            }
                        }

                        // Also check signals from the implementation
                        if let Some(rebuilt_impl) = rebuilt.implementations.iter().find(|i| {
                            rebuilt_entity
                                .as_ref()
                                .map(|e| i.entity == e.id)
                                .unwrap_or(false)
                        }) {
                            if let Some(result_impl) = result_hir
                                .implementations
                                .iter()
                                .find(|i| i.entity == result_ent.id)
                            {
                                for rebuilt_sig in &rebuilt_impl.signals {
                                    if let Some(result_sig) = result_impl
                                        .signals
                                        .iter()
                                        .find(|s| s.name == rebuilt_sig.name)
                                    {
                                        if rebuilt_sig.id != result_sig.id {
                                            signal_remap.insert(rebuilt_sig.id, result_sig.id);
                                        }
                                    }
                                }
                            }
                        }

                        // Find the implementation in result_hir by entity ID
                        if let Some(existing_impl) = result_hir
                            .implementations
                            .iter_mut()
                            .find(|i| i.entity == result_ent.id)
                        {
                            let old_count = existing_impl.instances.len();
                            if rebuilt_instances.len() > old_count {
                                // Need to remap instance entity IDs from rebuilt HIR to result HIR
                                let mut remapped_instances = Vec::new();
                                for inst in rebuilt_instances {
                                    // Find the entity name for this instance
                                    // IMPORTANT: The instance's entity ID points to a pre-registered entity,
                                    // which is NOT in rebuilt.entities (only parsed entities are there).
                                    // Pre-registered entities came from result_hir, so look there first.
                                    let inst_entity_name = result_hir
                                        .entities
                                        .iter()
                                        .find(|e| e.id == inst.entity)
                                        .map(|e| e.name.clone())
                                        .or_else(|| {
                                            // Fallback to rebuilt.entities in case of local entity
                                            rebuilt
                                                .entities
                                                .iter()
                                                .find(|e| e.id == inst.entity)
                                                .map(|e| e.name.clone())
                                        });

                                    if let Some(inst_ent_name) = inst_entity_name {
                                        // Find the entity ID in result_hir
                                        if let Some(result_inst_entity_id) = result_hir
                                            .entities
                                            .iter()
                                            .find(|e| e.name == inst_ent_name)
                                            .map(|e| e.id)
                                        {
                                            let mut remapped = inst.clone();
                                            remapped.entity = result_inst_entity_id;

                                            // Remap port/signal IDs in connection expressions
                                            for conn in &mut remapped.connections {
                                                remap_port_signal_ids_in_expr(
                                                    &mut conn.expr,
                                                    &port_remap,
                                                    &signal_remap,
                                                );
                                            }

                                            remapped_instances.push(remapped);
                                        }
                                    }
                                }

                                if !remapped_instances.is_empty() {
                                    existing_impl.instances = remapped_instances;
                                }
                            }
                        }
                    }
                }
            }
            Err(_) => {
                // Log but don't fail - some modules may not have implementations
            }
        }
    }

    Ok(result_hir)
}

/// Recursively remap port and signal IDs in an HIR expression
/// This is needed when copying instances from a rebuilt HIR where port/signal IDs
/// may differ from the merged HIR.
fn remap_port_signal_ids_in_expr(
    expr: &mut hir::HirExpression,
    port_remap: &std::collections::HashMap<hir::PortId, hir::PortId>,
    signal_remap: &std::collections::HashMap<hir::SignalId, hir::SignalId>,
) {
    use hir::HirExpression;

    match expr {
        HirExpression::Port(id) => {
            if let Some(new_id) = port_remap.get(id) {
                *id = *new_id;
            }
        }
        HirExpression::Signal(id) => {
            if let Some(new_id) = signal_remap.get(id) {
                *id = *new_id;
            }
        }
        HirExpression::Binary(bin) => {
            remap_port_signal_ids_in_expr(&mut bin.left, port_remap, signal_remap);
            remap_port_signal_ids_in_expr(&mut bin.right, port_remap, signal_remap);
        }
        HirExpression::Unary(un) => {
            remap_port_signal_ids_in_expr(&mut un.operand, port_remap, signal_remap);
        }
        HirExpression::Call(call) => {
            for arg in &mut call.args {
                remap_port_signal_ids_in_expr(arg, port_remap, signal_remap);
            }
        }
        HirExpression::Index(base, idx) => {
            remap_port_signal_ids_in_expr(base, port_remap, signal_remap);
            remap_port_signal_ids_in_expr(idx, port_remap, signal_remap);
        }
        HirExpression::Range(base, hi, lo) => {
            remap_port_signal_ids_in_expr(base, port_remap, signal_remap);
            remap_port_signal_ids_in_expr(hi, port_remap, signal_remap);
            remap_port_signal_ids_in_expr(lo, port_remap, signal_remap);
        }
        HirExpression::FieldAccess { base, .. } => {
            remap_port_signal_ids_in_expr(base, port_remap, signal_remap);
        }
        HirExpression::ArrayRepeat { value, count } => {
            remap_port_signal_ids_in_expr(value, port_remap, signal_remap);
            remap_port_signal_ids_in_expr(count, port_remap, signal_remap);
        }
        HirExpression::Concat(exprs) => {
            for e in exprs {
                remap_port_signal_ids_in_expr(e, port_remap, signal_remap);
            }
        }
        HirExpression::Ternary {
            condition,
            true_expr,
            false_expr,
        } => {
            remap_port_signal_ids_in_expr(condition, port_remap, signal_remap);
            remap_port_signal_ids_in_expr(true_expr, port_remap, signal_remap);
            remap_port_signal_ids_in_expr(false_expr, port_remap, signal_remap);
        }
        HirExpression::StructLiteral(lit) => {
            for field in &mut lit.fields {
                remap_port_signal_ids_in_expr(&mut field.value, port_remap, signal_remap);
            }
        }
        HirExpression::TupleLiteral(exprs) | HirExpression::ArrayLiteral(exprs) => {
            for e in exprs {
                remap_port_signal_ids_in_expr(e, port_remap, signal_remap);
            }
        }
        HirExpression::If(if_expr) => {
            remap_port_signal_ids_in_expr(&mut if_expr.condition, port_remap, signal_remap);
            remap_port_signal_ids_in_expr(&mut if_expr.then_expr, port_remap, signal_remap);
            remap_port_signal_ids_in_expr(&mut if_expr.else_expr, port_remap, signal_remap);
        }
        HirExpression::Match(match_expr) => {
            remap_port_signal_ids_in_expr(&mut match_expr.expr, port_remap, signal_remap);
            for arm in &mut match_expr.arms {
                remap_port_signal_ids_in_expr(&mut arm.expr, port_remap, signal_remap);
            }
        }
        HirExpression::Cast(cast) => {
            remap_port_signal_ids_in_expr(&mut cast.expr, port_remap, signal_remap);
        }
        HirExpression::Block {
            statements,
            result_expr,
        } => {
            // Recursively handle statements if they contain expressions
            for stmt in statements {
                remap_port_signal_ids_in_stmt(stmt, port_remap, signal_remap);
            }
            remap_port_signal_ids_in_expr(result_expr, port_remap, signal_remap);
        }
        // Literals, constants, variables, enums, generic params - no port/signal IDs to remap
        HirExpression::Literal(_)
        | HirExpression::Variable(_)
        | HirExpression::Constant(_)
        | HirExpression::GenericParam(_)
        | HirExpression::EnumVariant { .. }
        | HirExpression::AssociatedConstant { .. } => {}
    }
}

/// Helper to remap IDs in statements (needed for Block expressions)
fn remap_port_signal_ids_in_stmt(
    stmt: &mut hir::HirStatement,
    port_remap: &std::collections::HashMap<hir::PortId, hir::PortId>,
    signal_remap: &std::collections::HashMap<hir::SignalId, hir::SignalId>,
) {
    use hir::HirStatement;

    match stmt {
        HirStatement::Assignment(assign) => {
            remap_port_signal_ids_in_expr(&mut assign.rhs, port_remap, signal_remap);
        }
        HirStatement::If(if_stmt) => {
            remap_port_signal_ids_in_expr(&mut if_stmt.condition, port_remap, signal_remap);
            for s in &mut if_stmt.then_statements {
                remap_port_signal_ids_in_stmt(s, port_remap, signal_remap);
            }
            if let Some(ref mut else_stmts) = if_stmt.else_statements {
                for s in else_stmts {
                    remap_port_signal_ids_in_stmt(s, port_remap, signal_remap);
                }
            }
        }
        HirStatement::Block(stmts) => {
            for s in stmts {
                remap_port_signal_ids_in_stmt(s, port_remap, signal_remap);
            }
        }
        HirStatement::Let(let_stmt) => {
            remap_port_signal_ids_in_expr(&mut let_stmt.value, port_remap, signal_remap);
        }
        HirStatement::Return(Some(e)) => {
            remap_port_signal_ids_in_expr(e, port_remap, signal_remap);
        }
        HirStatement::Expression(e) => {
            remap_port_signal_ids_in_expr(e, port_remap, signal_remap);
        }
        // Other statement types don't contain expressions we need to remap
        _ => {}
    }
}

/// Merge imported symbols from dependencies into HIR
fn merge_imports(hir: &Hir, dependencies: &[PathBuf], resolver: &ModuleResolver) -> Result<Hir> {
    use hir::HirImportPath;

    let mut merged_hir = hir.clone();

    // For each import in the current HIR
    for import in &hir.imports {
        // Find the corresponding loaded module
        let module_path = resolver.resolve_import_path(import)?;
        let loaded_module = resolver
            .get_module(&module_path)
            .ok_or_else(|| anyhow::anyhow!("Module not loaded: {:?}", module_path))?;

        // Extract and merge symbols based on import type
        match &import.path {
            HirImportPath::Simple { segments } => {
                // Import a specific symbol
                if let Some(symbol_name) = segments.last() {
                    let symbol_name = resolver
                        .design_entity_name(&module_path, symbol_name)
                        .unwrap_or(symbol_name);
                    merge_symbol(&mut merged_hir, loaded_module, symbol_name)?;
                }
            }
            HirImportPath::Renamed { segments, alias } => {
                if let Some(symbol_name) = segments.last() {
                    merge_renamed_import(
                        &mut merged_hir,
                        loaded_module,
                        resolver,
                        &module_path,
                        symbol_name,
                        alias,
                    )?;
                }
            }
            HirImportPath::Glob { segments: _ } => {
                // Import all public symbols
                merge_all_symbols(&mut merged_hir, loaded_module)?;
            }
            HirImportPath::Nested { prefix: _, paths } => {
                // Import multiple symbols
                for path in paths {
                    match path {
                        HirImportPath::Simple { segments } => {
                            if let Some(symbol_name) = segments.last() {
                                let symbol_name = resolver
                                    .design_entity_name(&module_path, symbol_name)
                                    .unwrap_or(symbol_name);
                                merge_symbol(&mut merged_hir, loaded_module, symbol_name)?;
                            }
                        }
                        HirImportPath::Renamed { segments, alias } => {
                            if let Some(symbol_name) = segments.last() {
                                merge_renamed_import(
                                    &mut merged_hir,
                                    loaded_module,
                                    resolver,
                                    &module_path,
                                    symbol_name,
                                    alias,
                                )?;
                            }
                        }
                        _ => {}
                    }
                }
            }
        }
    }

    Ok(merged_hir)
}

/// Merge trait implementations from source into target for types that already exist in target
/// This is called after importing any symbol to ensure trait impls are available
fn merge_trait_implementations_for_existing_types(target: &mut Hir, source: &Hir) -> Result<()> {
    // Get all type names we have in target (distinct types and user-defined types)
    let target_types: std::collections::HashSet<String> = target
        .distinct_types
        .iter()
        .map(|d| d.name.clone())
        .chain(target.user_defined_types.iter().map(|t| t.name.clone()))
        .collect();

    // BUG #FP16-IEEE754 FIX: Build a map of constant names to IDs from the source HIR
    // This is needed to rewrite GenericParam("IEEE754_16") to Constant(id) in trait impls
    let constant_map = build_constant_name_map(source);

    // Track which trait definitions we need to merge
    let mut traits_to_merge: std::collections::HashSet<String> = std::collections::HashSet::new();

    // Merge trait implementations that target types we have
    for trait_impl in &source.trait_implementations {
        // Extract the type name from the target, handling both Custom types
        // and primitive float types (which may be used due to fallback resolution)
        let type_name = match &trait_impl.target {
            hir::TraitImplTarget::Type(hir::HirType::Custom(name)) => Some(name.clone()),
            // Handle primitive float types - these may be used when fp32/fp64/fp16
            // are resolved via fallback before distinct types are in scope
            hir::TraitImplTarget::Type(hir::HirType::Float32) => Some("fp32".to_string()),
            hir::TraitImplTarget::Type(hir::HirType::Float64) => Some("fp64".to_string()),
            hir::TraitImplTarget::Type(hir::HirType::Float16) => Some("fp16".to_string()),
            _ => None,
        };

        if let Some(type_name) = type_name {
            if target_types.contains(&type_name) {
                // Check if we already have this trait implementation
                let already_exists = target.trait_implementations.iter().any(|ti| {
                    ti.trait_name == trait_impl.trait_name && {
                        let ti_type_name = match &ti.target {
                            hir::TraitImplTarget::Type(hir::HirType::Custom(n)) => Some(n.as_str()),
                            hir::TraitImplTarget::Type(hir::HirType::Float32) => Some("fp32"),
                            hir::TraitImplTarget::Type(hir::HirType::Float64) => Some("fp64"),
                            hir::TraitImplTarget::Type(hir::HirType::Float16) => Some("fp16"),
                            _ => None,
                        };
                        ti_type_name == Some(type_name.as_str())
                    }
                });
                if !already_exists {
                    // Track that we need this trait definition
                    traits_to_merge.insert(trait_impl.trait_name.clone());
                    // BUG #FP16-IEEE754 FIX: Rewrite GenericParam references to Constant
                    // before pushing the trait implementation to target
                    let rewritten_impl =
                        rewrite_trait_impl_generic_params(trait_impl.clone(), &constant_map);
                    target.trait_implementations.push(rewritten_impl);
                }
            }
        }
    }

    // Also merge the trait DEFINITIONS for any traits we imported implementations for
    // This is critical for trait-based operator resolution - we need the trait definition
    // to get method signatures (parameters, return type)
    for trait_name in traits_to_merge {
        // Check if we already have this trait definition
        let already_has_trait = target
            .trait_definitions
            .iter()
            .any(|td| td.name == trait_name);

        if !already_has_trait {
            // Find and merge the trait definition from source
            if let Some(trait_def) = source
                .trait_definitions
                .iter()
                .find(|td| td.name == trait_name)
            {
                target.trait_definitions.push(trait_def.clone());
            }
        }
    }

    Ok(())
}

/// Remap port IDs in an implementation (BUG #33 FIX)
/// This is needed when merging modules - port IDs get renumbered but impl expressions still reference old IDs
fn remap_impl_ports(
    mut impl_block: hir::HirImplementation,
    port_id_map: &IndexMap<hir::PortId, hir::PortId>,
) -> hir::HirImplementation {
    // Remap ports in assignments
    for assignment in &mut impl_block.assignments {
        assignment.lhs = remap_lvalue_ports(&assignment.lhs, port_id_map);
        assignment.rhs = remap_expr_ports(&assignment.rhs, port_id_map);
    }

    // Remap ports in event blocks
    for event_block in &mut impl_block.event_blocks {
        // Remap trigger ports
        for trigger in &mut event_block.triggers {
            if let hir::HirEventSignal::Port(old_id) = trigger.signal {
                if let Some(&new_id) = port_id_map.get(&old_id) {
                    trigger.signal = hir::HirEventSignal::Port(new_id);
                }
            }
        }

        // Remap ports in statements
        for statement in &mut event_block.statements {
            *statement = remap_statement_ports(statement, port_id_map);
        }
    }

    // BUG FIX: Remap ports in instance connections
    // When entities are merged, their sub-instances' connection expressions may reference ports
    for instance in &mut impl_block.instances {
        for connection in &mut instance.connections {
            connection.expr = remap_expr_ports(&connection.expr, port_id_map);
        }
        // Also remap any generic arguments that might reference ports
        for arg in &mut instance.generic_args {
            *arg = remap_expr_ports(arg, port_id_map);
        }
        for arg in instance.named_generic_args.values_mut() {
            *arg = remap_expr_ports(arg, port_id_map);
        }
    }

    // Remap ports in signal initial values
    for signal in &mut impl_block.signals {
        if let Some(ref init) = signal.initial_value {
            signal.initial_value = Some(remap_expr_ports(init, port_id_map));
        }
    }

    // Remap ports in formal blocks and covergroups
    impl_block.for_each_verification_expression_mut(&mut |expr| {
        *expr = remap_expr_ports(expr, port_id_map);
    });

    // Remap ports in impl-level statements. A `generate for` whose bounds are
    // generic is preserved HERE as a template and elaborated later, during
    // specialisation. Skipping it left the template holding the port ids of the
    // module it was imported FROM: `VecAdd`'s ports became 38..40 on import
    // while its template still said 3..5, specialisation mapped 38..40 -> 68..70
    // and left 5 untouched, and the elaborated `result[i] = ..` named a port
    // belonging to no entity. It could not be lowered, and the diagnostic
    // pointed at the right-hand side because that is what the assignment
    // printed.
    for statement in &mut impl_block.statements {
        *statement = remap_statement_ports(statement, port_id_map);
    }

    impl_block
}

/// Remap port IDs in an LValue
fn remap_lvalue_ports(
    lvalue: &hir::HirLValue,
    port_id_map: &IndexMap<hir::PortId, hir::PortId>,
) -> hir::HirLValue {
    match lvalue {
        hir::HirLValue::Port(old_id) => port_id_map
            .get(old_id)
            .map_or(lvalue.clone(), |&new_id| hir::HirLValue::Port(new_id)),
        hir::HirLValue::Index(base, idx) => {
            let new_base = remap_lvalue_ports(base, port_id_map);
            let new_idx = remap_expr_ports(idx, port_id_map);
            hir::HirLValue::Index(Box::new(new_base), new_idx)
        }
        hir::HirLValue::Range(base, high, low) => {
            let new_base = remap_lvalue_ports(base, port_id_map);
            let new_high = remap_expr_ports(high, port_id_map);
            let new_low = remap_expr_ports(low, port_id_map);
            hir::HirLValue::Range(Box::new(new_base), new_high, new_low)
        }
        hir::HirLValue::FieldAccess { base, field } => {
            let new_base = remap_lvalue_ports(base, port_id_map);
            hir::HirLValue::FieldAccess {
                base: Box::new(new_base),
                field: field.clone(),
            }
        }
        _ => lvalue.clone(),
    }
}

/// Remap port IDs in an expression
fn remap_expr_ports(
    expr: &hir::HirExpression,
    port_id_map: &IndexMap<hir::PortId, hir::PortId>,
) -> hir::HirExpression {
    match expr {
        hir::HirExpression::Port(old_id) => port_id_map
            .get(old_id)
            .map_or(expr.clone(), |&new_id| hir::HirExpression::Port(new_id)),
        hir::HirExpression::Binary(bin) => {
            let left = remap_expr_ports(&bin.left, port_id_map);
            let right = remap_expr_ports(&bin.right, port_id_map);
            hir::HirExpression::Binary(hir::HirBinaryExpr {
                op: bin.op.clone(),
                left: Box::new(left),
                right: Box::new(right),
                is_trait_op: bin.is_trait_op,
                impl_style: bin.impl_style,
            })
        }
        hir::HirExpression::Unary(unary) => {
            let operand = remap_expr_ports(&unary.operand, port_id_map);
            hir::HirExpression::Unary(hir::HirUnaryExpr {
                op: unary.op.clone(),
                operand: Box::new(operand),
            })
        }
        hir::HirExpression::Index(base, index) => {
            let new_base = remap_expr_ports(base, port_id_map);
            let new_index = remap_expr_ports(index, port_id_map);
            hir::HirExpression::Index(Box::new(new_base), Box::new(new_index))
        }
        hir::HirExpression::Range(base, high, low) => {
            let new_base = remap_expr_ports(base, port_id_map);
            let new_high = remap_expr_ports(high, port_id_map);
            let new_low = remap_expr_ports(low, port_id_map);
            hir::HirExpression::Range(Box::new(new_base), Box::new(new_high), Box::new(new_low))
        }
        hir::HirExpression::FieldAccess { base, field } => {
            let new_base = remap_expr_ports(base, port_id_map);
            hir::HirExpression::FieldAccess {
                base: Box::new(new_base),
                field: field.clone(),
            }
        }
        hir::HirExpression::Call(call) => {
            let new_args = call
                .args
                .iter()
                .map(|arg| remap_expr_ports(arg, port_id_map))
                .collect();
            hir::HirExpression::Call(hir::HirCallExpr {
                function: call.function.clone(),
                type_args: call.type_args.clone(), // Preserve type args during port remapping
                named_type_args: call.named_type_args.clone(), // Preserve named type args
                args: new_args,
                impl_style: call.impl_style,
            })
        }
        hir::HirExpression::If(if_expr) => {
            let new_cond = remap_expr_ports(&if_expr.condition, port_id_map);
            let new_then = remap_expr_ports(&if_expr.then_expr, port_id_map);
            let new_else = remap_expr_ports(&if_expr.else_expr, port_id_map);
            hir::HirExpression::If(hir::HirIfExpr {
                condition: Box::new(new_cond),
                then_expr: Box::new(new_then),
                else_expr: Box::new(new_else),
            })
        }
        hir::HirExpression::Concat(exprs) => {
            let new_exprs = exprs
                .iter()
                .map(|e| remap_expr_ports(e, port_id_map))
                .collect();
            hir::HirExpression::Concat(new_exprs)
        }
        // BUG FIX: Handle Ternary expressions (condition ? true : false)
        // Without this, port IDs inside ternary expressions are NOT remapped,
        // causing references like `port_9` instead of actual port names.
        hir::HirExpression::Ternary {
            condition,
            true_expr,
            false_expr,
        } => {
            let new_cond = remap_expr_ports(condition, port_id_map);
            let new_true = remap_expr_ports(true_expr, port_id_map);
            let new_false = remap_expr_ports(false_expr, port_id_map);
            hir::HirExpression::Ternary {
                condition: Box::new(new_cond),
                true_expr: Box::new(new_true),
                false_expr: Box::new(new_false),
            }
        }
        // BUG FIX: Handle ArrayRepeat expressions {count{value}}
        hir::HirExpression::ArrayRepeat { count, value } => {
            let new_count = remap_expr_ports(count, port_id_map);
            let new_value = remap_expr_ports(value, port_id_map);
            hir::HirExpression::ArrayRepeat {
                count: Box::new(new_count),
                value: Box::new(new_value),
            }
        }
        // BUG FIX: Handle Block expressions { statements; result_expr }
        // Block expressions appear inside If expressions (then_expr/else_expr).
        // Without this, port IDs inside block result expressions are NOT remapped.
        hir::HirExpression::Block {
            statements,
            result_expr,
        } => {
            let new_statements = statements
                .iter()
                .map(|s| remap_statement_ports(s, port_id_map))
                .collect();
            let new_result = remap_expr_ports(result_expr, port_id_map);
            hir::HirExpression::Block {
                statements: new_statements,
                result_expr: Box::new(new_result),
            }
        }
        // BUG #223 FIX: Handle Cast expressions (e.g., current_magnitude as nat[16])
        // Without this, port IDs inside cast expressions are NOT remapped,
        // causing incorrect port bindings in submodule instances.
        hir::HirExpression::Cast(cast_expr) => {
            let new_inner = remap_expr_ports(&cast_expr.expr, port_id_map);
            hir::HirExpression::Cast(hir::HirCastExpr {
                expr: Box::new(new_inner),
                target_type: cast_expr.target_type.clone(),
            })
        }
        // BUG #223 FIX: Handle Match expressions
        // Match arms may contain expressions with port references
        hir::HirExpression::Match(match_expr) => {
            let new_scrutinee = remap_expr_ports(&match_expr.expr, port_id_map);
            let new_arms = match_expr
                .arms
                .iter()
                .map(|arm| hir::HirMatchArmExpr {
                    pattern: arm.pattern.clone(),
                    guard: arm.guard.as_ref().map(|g| remap_expr_ports(g, port_id_map)),
                    expr: remap_expr_ports(&arm.expr, port_id_map),
                })
                .collect();
            hir::HirExpression::Match(hir::HirMatchExpr {
                expr: Box::new(new_scrutinee),
                arms: new_arms,
                mux_style: match_expr.mux_style,
            })
        }
        // BUG #223 FIX: Handle StructLiteral expressions
        // Struct fields may contain expressions with port references
        hir::HirExpression::StructLiteral(struct_lit) => {
            let new_fields = struct_lit
                .fields
                .iter()
                .map(|field| hir::HirStructFieldInit {
                    name: field.name.clone(),
                    value: remap_expr_ports(&field.value, port_id_map),
                })
                .collect();
            let new_generic_args = struct_lit
                .generic_args
                .iter()
                .map(|arg| remap_expr_ports(arg, port_id_map))
                .collect();
            hir::HirExpression::StructLiteral(hir::HirStructLiteral {
                type_name: struct_lit.type_name.clone(),
                fields: new_fields,
                generic_args: new_generic_args,
            })
        }
        // BUG #223 FIX: Handle TupleLiteral expressions
        hir::HirExpression::TupleLiteral(elements) => {
            let new_elements = elements
                .iter()
                .map(|e| remap_expr_ports(e, port_id_map))
                .collect();
            hir::HirExpression::TupleLiteral(new_elements)
        }
        // BUG #223 FIX: Handle ArrayLiteral expressions
        hir::HirExpression::ArrayLiteral(elements) => {
            let new_elements = elements
                .iter()
                .map(|e| remap_expr_ports(e, port_id_map))
                .collect();
            hir::HirExpression::ArrayLiteral(new_elements)
        }
        _ => expr.clone(),
    }
}

/// Remap port IDs in a statement
fn remap_statement_ports(
    stmt: &hir::HirStatement,
    port_id_map: &IndexMap<hir::PortId, hir::PortId>,
) -> hir::HirStatement {
    match stmt {
        hir::HirStatement::Assignment(assign) => {
            let mut new_assign = assign.clone();
            new_assign.lhs = remap_lvalue_ports(&assign.lhs, port_id_map);
            new_assign.rhs = remap_expr_ports(&assign.rhs, port_id_map);
            hir::HirStatement::Assignment(new_assign)
        }
        hir::HirStatement::If(if_stmt) => {
            let mut new_if = if_stmt.clone();
            new_if.condition = remap_expr_ports(&if_stmt.condition, port_id_map);
            new_if.then_statements = if_stmt
                .then_statements
                .iter()
                .map(|s| remap_statement_ports(s, port_id_map))
                .collect();
            new_if.else_statements = if_stmt.else_statements.as_ref().map(|stmts| {
                stmts
                    .iter()
                    .map(|s| remap_statement_ports(s, port_id_map))
                    .collect()
            });
            hir::HirStatement::If(new_if)
        }
        hir::HirStatement::Match(match_stmt) => {
            let mut new_match = match_stmt.clone();
            new_match.expr = remap_expr_ports(&match_stmt.expr, port_id_map);
            new_match.arms = match_stmt
                .arms
                .iter()
                .map(|arm| {
                    let mut new_arm = arm.clone();
                    new_arm.guard = arm.guard.as_ref().map(|g| remap_expr_ports(g, port_id_map));
                    new_arm.statements = arm
                        .statements
                        .iter()
                        .map(|s| remap_statement_ports(s, port_id_map))
                        .collect();
                    new_arm
                })
                .collect();
            hir::HirStatement::Match(new_match)
        }
        hir::HirStatement::Let(let_stmt) => {
            let mut new_let = let_stmt.clone();
            new_let.value = remap_expr_ports(&let_stmt.value, port_id_map);
            hir::HirStatement::Let(new_let)
        }
        // BUG #271 FIX: Block statements must be recursively remapped.
        // Previously fell through to the catch-all clone, causing port references
        // inside blocks (e.g., match arm bodies wrapped in Block) to keep their
        // original port IDs after import merging.
        // The body of a preserved `generate for` is real hardware waiting to be
        // unrolled, so its ports need remapping exactly like any other.
        hir::HirStatement::GenerateFor(gf) => {
            let mut new_gf = gf.clone();
            new_gf.range.start = remap_expr_ports(&gf.range.start, port_id_map);
            new_gf.range.end = remap_expr_ports(&gf.range.end, port_id_map);
            for assign in &mut new_gf.body.assignments {
                assign.lhs = remap_lvalue_ports(&assign.lhs, port_id_map);
                assign.rhs = remap_expr_ports(&assign.rhs, port_id_map);
            }
            for signal in &mut new_gf.body.signals {
                if let Some(ref init) = signal.initial_value {
                    signal.initial_value = Some(remap_expr_ports(init, port_id_map));
                }
            }
            for instance in &mut new_gf.body.instances {
                for connection in &mut instance.connections {
                    connection.expr = remap_expr_ports(&connection.expr, port_id_map);
                }
                for arg in &mut instance.generic_args {
                    *arg = remap_expr_ports(arg, port_id_map);
                }
            }
            new_gf.body.generate_stmts = gf
                .body
                .generate_stmts
                .iter()
                .map(|s| remap_statement_ports(s, port_id_map))
                .collect();
            hir::HirStatement::GenerateFor(new_gf)
        }
        hir::HirStatement::Block(stmts) => {
            let remapped_stmts = stmts
                .iter()
                .map(|s| remap_statement_ports(s, port_id_map))
                .collect();
            hir::HirStatement::Block(remapped_stmts)
        }
        hir::HirStatement::For(for_stmt) => {
            let mut new_for = for_stmt.clone();
            new_for.range.start = remap_expr_ports(&for_stmt.range.start, port_id_map);
            new_for.range.end = remap_expr_ports(&for_stmt.range.end, port_id_map);
            if let Some(step) = &for_stmt.range.step {
                new_for.range.step = Some(Box::new(remap_expr_ports(step, port_id_map)));
            }
            new_for.body = for_stmt
                .body
                .iter()
                .map(|s| remap_statement_ports(s, port_id_map))
                .collect();
            hir::HirStatement::For(new_for)
        }
        // A bare expression statement (`o.send(v)`, a call for its effect)
        // and the other expression-carrying statements need their ports
        // remapped too, or an imported entity's body keeps the port ids of
        // the module it came from.
        hir::HirStatement::Expression(expr) => {
            hir::HirStatement::Expression(remap_expr_ports(expr, port_id_map))
        }
        hir::HirStatement::Return(expr) => {
            hir::HirStatement::Return(expr.as_ref().map(|e| remap_expr_ports(e, port_id_map)))
        }
        hir::HirStatement::While(while_stmt) => {
            let mut new_while = while_stmt.clone();
            new_while.condition = remap_expr_ports(&while_stmt.condition, port_id_map);
            new_while.body = while_stmt
                .body
                .iter()
                .map(|s| remap_statement_ports(s, port_id_map))
                .collect();
            hir::HirStatement::While(new_while)
        }
        hir::HirStatement::Assert(assert_stmt) => {
            let mut new_assert = assert_stmt.clone();
            new_assert.condition = remap_expr_ports(&assert_stmt.condition, port_id_map);
            hir::HirStatement::Assert(new_assert)
        }
        hir::HirStatement::Assume(assume_stmt) => {
            let mut new_assume = assume_stmt.clone();
            new_assume.condition = remap_expr_ports(&assume_stmt.condition, port_id_map);
            hir::HirStatement::Assume(new_assume)
        }
        _ => stmt.clone(),
    }
}

// ============================================================================
// GenericParam to Constant Rewriting (BUG #FP16-IEEE754 FIX)
// ============================================================================
// When trait implementations are imported from modules, their method bodies
// may contain GenericParam("IEEE754_16") references that should be Constant(id)
// references. This happens because when the source module was built, the
// constants weren't in the symbol table yet. We fix this by rewriting
// GenericParam references to Constant references when merging trait impls.

/// Build a map of constant names to their IDs from the HIR
fn build_constant_name_map(hir: &Hir) -> IndexMap<String, hir::ConstantId> {
    let mut map = IndexMap::new();

    // Collect constants from all implementation blocks
    for implementation in &hir.implementations {
        for constant in &implementation.constants {
            map.insert(constant.name.clone(), constant.id);
        }
    }

    map
}

/// Rewrite GenericParam expressions to Constant expressions where a matching constant exists
fn rewrite_generic_params_to_constants(
    expr: &hir::HirExpression,
    constant_map: &IndexMap<String, hir::ConstantId>,
) -> hir::HirExpression {
    match expr {
        // This is the key fix: convert GenericParam to Constant if we have a matching constant
        hir::HirExpression::GenericParam(name) => {
            if let Some(&constant_id) = constant_map.get(name) {
                hir::HirExpression::Constant(constant_id)
            } else {
                expr.clone()
            }
        }
        hir::HirExpression::Binary(bin) => {
            let left = rewrite_generic_params_to_constants(&bin.left, constant_map);
            let right = rewrite_generic_params_to_constants(&bin.right, constant_map);
            hir::HirExpression::Binary(hir::HirBinaryExpr {
                op: bin.op.clone(),
                left: Box::new(left),
                right: Box::new(right),
                is_trait_op: bin.is_trait_op,
                impl_style: bin.impl_style,
            })
        }
        hir::HirExpression::Unary(unary) => {
            let operand = rewrite_generic_params_to_constants(&unary.operand, constant_map);
            hir::HirExpression::Unary(hir::HirUnaryExpr {
                op: unary.op.clone(),
                operand: Box::new(operand),
            })
        }
        hir::HirExpression::Index(base, index) => {
            let new_base = rewrite_generic_params_to_constants(base, constant_map);
            let new_index = rewrite_generic_params_to_constants(index, constant_map);
            hir::HirExpression::Index(Box::new(new_base), Box::new(new_index))
        }
        hir::HirExpression::Range(base, high, low) => {
            let new_base = rewrite_generic_params_to_constants(base, constant_map);
            let new_high = rewrite_generic_params_to_constants(high, constant_map);
            let new_low = rewrite_generic_params_to_constants(low, constant_map);
            hir::HirExpression::Range(Box::new(new_base), Box::new(new_high), Box::new(new_low))
        }
        hir::HirExpression::FieldAccess { base, field } => {
            let new_base = rewrite_generic_params_to_constants(base, constant_map);
            hir::HirExpression::FieldAccess {
                base: Box::new(new_base),
                field: field.clone(),
            }
        }
        hir::HirExpression::Call(call) => {
            let new_args = call
                .args
                .iter()
                .map(|arg| rewrite_generic_params_to_constants(arg, constant_map))
                .collect();
            // Note: type_args and named_type_args are HirType, not HirExpression
            // They don't contain GenericParam expressions, so we don't rewrite them
            hir::HirExpression::Call(hir::HirCallExpr {
                function: call.function.clone(),
                type_args: call.type_args.clone(),
                named_type_args: call.named_type_args.clone(),
                args: new_args,
                impl_style: call.impl_style,
            })
        }
        hir::HirExpression::If(if_expr) => {
            let new_cond = rewrite_generic_params_to_constants(&if_expr.condition, constant_map);
            let new_then = rewrite_generic_params_to_constants(&if_expr.then_expr, constant_map);
            let new_else = rewrite_generic_params_to_constants(&if_expr.else_expr, constant_map);
            hir::HirExpression::If(hir::HirIfExpr {
                condition: Box::new(new_cond),
                then_expr: Box::new(new_then),
                else_expr: Box::new(new_else),
            })
        }
        hir::HirExpression::Concat(exprs) => {
            let new_exprs = exprs
                .iter()
                .map(|e| rewrite_generic_params_to_constants(e, constant_map))
                .collect();
            hir::HirExpression::Concat(new_exprs)
        }
        hir::HirExpression::Cast(cast_expr) => {
            let new_expr = rewrite_generic_params_to_constants(&cast_expr.expr, constant_map);
            hir::HirExpression::Cast(hir::HirCastExpr {
                expr: Box::new(new_expr),
                target_type: cast_expr.target_type.clone(),
            })
        }
        hir::HirExpression::StructLiteral(struct_lit) => {
            // Rewrite generic_args which may contain GenericParam expressions
            let new_generic_args = struct_lit
                .generic_args
                .iter()
                .map(|arg| rewrite_generic_params_to_constants(arg, constant_map))
                .collect();
            // Rewrite field values
            let new_fields = struct_lit
                .fields
                .iter()
                .map(|field| hir::HirStructFieldInit {
                    name: field.name.clone(),
                    value: rewrite_generic_params_to_constants(&field.value, constant_map),
                })
                .collect();
            hir::HirExpression::StructLiteral(hir::HirStructLiteral {
                type_name: struct_lit.type_name.clone(),
                generic_args: new_generic_args,
                fields: new_fields,
            })
        }
        _ => expr.clone(),
    }
}

/// Rewrite GenericParam references to Constant in a statement
fn rewrite_statement_generic_params(
    stmt: &hir::HirStatement,
    constant_map: &IndexMap<String, hir::ConstantId>,
) -> hir::HirStatement {
    match stmt {
        hir::HirStatement::Assignment(assign) => {
            let mut new_assign = assign.clone();
            new_assign.rhs = rewrite_generic_params_to_constants(&assign.rhs, constant_map);
            hir::HirStatement::Assignment(new_assign)
        }
        hir::HirStatement::If(if_stmt) => {
            let mut new_if = if_stmt.clone();
            new_if.condition =
                rewrite_generic_params_to_constants(&if_stmt.condition, constant_map);
            new_if.then_statements = if_stmt
                .then_statements
                .iter()
                .map(|s| rewrite_statement_generic_params(s, constant_map))
                .collect();
            new_if.else_statements = if_stmt.else_statements.as_ref().map(|stmts| {
                stmts
                    .iter()
                    .map(|s| rewrite_statement_generic_params(s, constant_map))
                    .collect()
            });
            hir::HirStatement::If(new_if)
        }
        hir::HirStatement::Match(match_stmt) => {
            let mut new_match = match_stmt.clone();
            new_match.expr = rewrite_generic_params_to_constants(&match_stmt.expr, constant_map);
            new_match.arms = match_stmt
                .arms
                .iter()
                .map(|arm| {
                    let mut new_arm = arm.clone();
                    new_arm.statements = arm
                        .statements
                        .iter()
                        .map(|s| rewrite_statement_generic_params(s, constant_map))
                        .collect();
                    // Also rewrite the guard expression if present
                    new_arm.guard = arm
                        .guard
                        .as_ref()
                        .map(|g| rewrite_generic_params_to_constants(g, constant_map));
                    new_arm
                })
                .collect();
            hir::HirStatement::Match(new_match)
        }
        hir::HirStatement::Let(let_stmt) => {
            let mut new_let = let_stmt.clone();
            new_let.value = rewrite_generic_params_to_constants(&let_stmt.value, constant_map);
            hir::HirStatement::Let(new_let)
        }
        hir::HirStatement::Return(Some(expr)) => hir::HirStatement::Return(Some(
            rewrite_generic_params_to_constants(expr, constant_map),
        )),
        hir::HirStatement::Expression(expr) => {
            hir::HirStatement::Expression(rewrite_generic_params_to_constants(expr, constant_map))
        }
        hir::HirStatement::Block(stmts) => hir::HirStatement::Block(
            stmts
                .iter()
                .map(|s| rewrite_statement_generic_params(s, constant_map))
                .collect(),
        ),
        hir::HirStatement::For(for_stmt) => {
            let mut new_for = for_stmt.clone();
            new_for.range.start =
                rewrite_generic_params_to_constants(&for_stmt.range.start, constant_map);
            new_for.range.end =
                rewrite_generic_params_to_constants(&for_stmt.range.end, constant_map);
            if let Some(step) = &for_stmt.range.step {
                new_for.range.step = Some(Box::new(rewrite_generic_params_to_constants(
                    step,
                    constant_map,
                )));
            }
            new_for.body = for_stmt
                .body
                .iter()
                .map(|s| rewrite_statement_generic_params(s, constant_map))
                .collect();
            hir::HirStatement::For(new_for)
        }
        _ => stmt.clone(),
    }
}

/// Rewrite GenericParam references in a trait implementation's method bodies
fn rewrite_trait_impl_generic_params(
    mut trait_impl: hir::HirTraitImplementation,
    constant_map: &IndexMap<String, hir::ConstantId>,
) -> hir::HirTraitImplementation {
    // Rewrite method implementations
    for method in &mut trait_impl.method_implementations {
        method.body = method
            .body
            .iter()
            .map(|stmt| rewrite_statement_generic_params(stmt, constant_map))
            .collect();
    }

    trait_impl
}

/// Add an imported `constant` to the global implementation block of
/// `target`, creating the block if there is none yet, unless a constant of
/// that name is already there.
///
/// Imported constants must go in that block: when the importing file is
/// rebuilt, the implementations of its own entities are replaced, and only
/// the constants of the global block are carried over
fn add_global_constant(target: &mut Hir, constant: hir::HirConstant) {
    let index = match target
        .implementations
        .iter()
        .position(|i| i.entity == hir::EntityId::GLOBAL_IMPL)
    {
        Some(index) => index,
        None => {
            target.implementations.push(hir::HirImplementation {
                name: None,
                entity: hir::EntityId::GLOBAL_IMPL,
                signals: Vec::new(),
                variables: Vec::new(),
                constants: Vec::new(),
                functions: Vec::new(),
                event_blocks: Vec::new(),
                assignments: Vec::new(),
                instances: Vec::new(),
                covergroups: Vec::new(),
                formal_blocks: Vec::new(),
                statements: Vec::new(),
            });
            target.implementations.len() - 1
        }
    };
    let global_impl = &mut target.implementations[index];
    if !global_impl
        .constants
        .iter()
        .any(|c| c.name == constant.name)
    {
        global_impl.constants.push(constant);
    }
}

/// Merge a specific symbol from a module into the current HIR
fn merge_symbol(target: &mut Hir, source: &Hir, symbol_name: &str) -> Result<()> {
    if let Some(board) = source.boards.iter().find(|b| b.name == symbol_name) {
        if !target.boards.iter().any(|b| b.name == symbol_name) {
            target.boards.push(board.clone());
        }
        return Ok(());
    }

    // FIRST: Merge trait implementations for types we already have
    // This ensures that when we import an entity from a module that has trait impls
    // for types we already have (like fp32), those impls are available
    merge_trait_implementations_for_existing_types(target, source)?;

    // Try to find the symbol in entities
    if let Some(entity) = source.entities.iter().find(|e| e.name == symbol_name) {
        // Already merged — importing it again would push a SECOND entity with
        // the same name. That is not a harmless duplicate: each copy carries
        // its own implementation, monomorphizes separately, and reaches the
        // MIR as its own module, so the design ends up with two definitions of
        // the same module name — invalid SystemVerilog, and two copies of the
        // hardware. It happens on a perfectly ordinary import list:
        // `use skalp::numeric::fp::{fp32, FpAdd, ...}` merges fp32 first, whose
        // `impl Add for fp32` pulls FpAdd in as a method dependency, and the
        // explicit FpAdd that follows then merged it a second time.
        // Name is the right key here — later resolution keys on the name too,
        // so a second copy under a different id is not reachable as anything
        // distinguishable, only duplicable.
        if target.entities.iter().any(|e| e.name == symbol_name) {
            return Ok(());
        }
        let old_entity_id = entity.id;

        // Assign a new unique entity ID to avoid collisions
        let new_entity_id =
            hir::EntityId(target.entities.iter().map(|e| e.id.0).max().unwrap_or(0) + 1);

        // Renumber ports to avoid collisions
        let next_port_id = target
            .entities
            .iter()
            .flat_map(|e| e.ports.iter())
            .map(|p| p.id.0)
            .max()
            .unwrap_or(0)
            + 1;

        let mut imported_entity = entity.clone();
        imported_entity.id = new_entity_id;

        // Renumber all ports and build port ID mapping
        let mut port_id_map = IndexMap::new();
        for (i, port) in imported_entity.ports.iter_mut().enumerate() {
            let old_id = port.id;
            let new_id = hir::PortId(next_port_id + i as u32);
            port_id_map.insert(old_id, new_id);
            port.id = new_id;
        }

        target.entities.push(imported_entity);

        // CRITICAL: Also merge the implementation for this entity (needed for generic entities)
        // BUG #33 FIX: Remap port IDs in the implementation to match the renumbered ports!
        if let Some(impl_block) = source
            .implementations
            .iter()
            .find(|i| i.entity == old_entity_id)
        {
            // BUG FIX: Also import dependency entities referenced in instances
            // This ensures sub-entities (like CordicHyperbolicIteration in CordicSqrt) are available
            for instance in &impl_block.instances {
                // Find the entity referenced by this instance
                if let Some(dep_entity) = source.entities.iter().find(|e| e.id == instance.entity) {
                    // Check if this entity is already in target
                    let already_imported =
                        target.entities.iter().any(|e| e.name == dep_entity.name);
                    if !already_imported {
                        // Recursively import the dependency entity
                        merge_symbol(target, source, &dep_entity.name)?;
                    }
                }
            }

            let mut imported_impl = impl_block.clone();
            // Update implementation to point to the new entity ID
            imported_impl.entity = new_entity_id;
            // BUG #33 FIX: Remap port IDs in all assignments
            imported_impl = remap_impl_ports(imported_impl, &port_id_map);

            // After recursively importing dependencies, update instance entity IDs to new IDs
            for instance in &mut imported_impl.instances {
                // Find the new entity ID by name
                if let Some(dep_entity) = source.entities.iter().find(|e| e.id == instance.entity) {
                    if let Some(new_dep_entity) =
                        target.entities.iter().find(|e| e.name == dep_entity.name)
                    {
                        instance.entity = new_dep_entity.id;
                    }
                }
            }

            target.implementations.push(imported_impl);

            // The imported implementation is compiled from the merged HIR alone,
            // so the free functions it calls (and the ones those call) have to
            // come with it. Without them every call is left unresolved and the
            // assignment that makes it cannot be lowered: importing `Core` alone
            // failed with "`port = Call('helper', ..)` could not be lowered" while
            // importing `{Core, helper}` worked.
            merge_called_functions(target, source, impl_block)?;
        }

        // Also merge GLOBAL_IMPL constants from source — imported entities may reference them.
        // E.g., CordicRotate16's impl uses CORDIC_GAIN_INV_16 from cordic.sk's GLOBAL_IMPL.
        for src_impl in &source.implementations {
            if src_impl.entity == hir::EntityId::GLOBAL_IMPL {
                for constant in &src_impl.constants {
                    add_global_constant(target, constant.clone());
                }
            }
        }

        return Ok(());
    }

    // Try to find the symbol in trait definitions
    if let Some(trait_def) = source
        .trait_definitions
        .iter()
        .find(|t| t.name == symbol_name)
    {
        target.trait_definitions.push(trait_def.clone());
        return Ok(());
    }

    // Try to find the symbol in functions
    if let Some(function) = source.functions.iter().find(|f| f.name == symbol_name) {
        target.functions.push(function.clone());
        return Ok(());
    }

    // Try to find the symbol in type aliases
    if let Some(type_alias) = source.type_aliases.iter().find(|t| t.name == symbol_name) {
        target.type_aliases.push(type_alias.clone());
        return Ok(());
    }

    // Try to find the symbol in user-defined types (structs, enums, unions)
    if let Some(user_type) = source
        .user_defined_types
        .iter()
        .find(|t| t.name == symbol_name)
    {
        target.user_defined_types.push(user_type.clone());
        return Ok(());
    }

    // Try to find the symbol in distinct types (e.g., fp32)
    if let Some(distinct) = source.distinct_types.iter().find(|d| d.name == symbol_name) {
        target.distinct_types.push(distinct.clone());

        // BUG #FP16-IEEE754 FIX: Build constant map for rewriting GenericParams
        let constant_map = build_constant_name_map(source);

        // Also merge all trait implementations that target this type
        // This is critical for trait-based operator resolution (e.g., impl Add for fp32)
        for trait_impl in &source.trait_implementations {
            // BUG #207 FIX: Check for both Custom types and primitive float types
            // Trait impls for fp32/fp64/fp16 may have target HirType::Float32/Float64/Float16
            // due to fallback resolution during parsing
            let target_matches = match &trait_impl.target {
                hir::TraitImplTarget::Type(hir::HirType::Custom(type_name)) => {
                    type_name == symbol_name
                }
                hir::TraitImplTarget::Type(hir::HirType::Float32) => symbol_name == "fp32",
                hir::TraitImplTarget::Type(hir::HirType::Float64) => symbol_name == "fp64",
                hir::TraitImplTarget::Type(hir::HirType::Float16) => symbol_name == "fp16",
                _ => false,
            };

            if target_matches {
                // Check if we already have this trait implementation
                let already_exists = target.trait_implementations.iter().any(|ti| {
                    ti.trait_name == trait_impl.trait_name
                        && matches!(&ti.target, hir::TraitImplTarget::Type(hir::HirType::Custom(tn)) if tn == symbol_name)
                });
                if !already_exists {
                    // BUG #FP16-IEEE754 FIX: Rewrite GenericParam references to Constant
                    let rewritten_impl =
                        rewrite_trait_impl_generic_params(trait_impl.clone(), &constant_map);
                    target.trait_implementations.push(rewritten_impl);

                    // BUG #207 FIX: Also merge entities that this trait impl's methods depend on
                    // When a trait impl like `impl Add for fp32` has a method that instantiates
                    // an entity (e.g., FpAdd<IEEE754_32>), we need to merge that entity
                    for method in &trait_impl.method_implementations {
                        // Entities the method body instantiates — and, transitively,
                        // the ones THOSE bodies instantiate. Merging an
                        // implementation without its children leaves its instances
                        // pointing into `source`'s id space, and EntityIds restart
                        // per HIR, so such an id silently resolves to whatever
                        // `target` happens to number the same. Measured: merging
                        // `FpSub` alone left `inst adder = FpAdd<F>` on FpAdd's id
                        // in fp.sk, which in the user's HIR is their own top-level
                        // entity, and the wrong module got wired in.
                        // Merge each entity the body instantiates through the
                        // same path an explicit import takes. A hand-rolled clone
                        // stood here and was NOT equivalent to one: it gave the
                        // entity a fresh id but left its PORTS in the source's id
                        // space, skipped remap_impl_ports, never pulled in the
                        // GLOBAL_IMPL constants the body reads, and merged
                        // children by the same lossy rule. Such a copy cannot be
                        // monomorphized. A design that ALSO imported the name
                        // explicitly got a second, good copy and used that one,
                        // which is exactly what hid this — until the duplicate was
                        // removed and the stub was all that remained, leaving the
                        // instance wired to an empty module.
                        //
                        // merge_symbol recurses into its own instance dependencies,
                        // so the transitive closure arrives without a worklist here,
                        // and it returns early on a name the target already has.
                        for entity_name in extract_entity_refs_from_statements(&method.body) {
                            if source.entities.iter().any(|e| e.name == entity_name) {
                                merge_symbol(target, source, &entity_name)?;
                            }
                        }
                    }
                }
            }
        }

        return Ok(());
    }

    // BUG #34 FIX: Try to find the symbol in constants (from implementation blocks)
    for impl_block in &source.implementations {
        if let Some(constant) = impl_block.constants.iter().find(|c| c.name == symbol_name) {
            // BUG #234 FIX: Preserve original constant ID instead of remapping.
            // The hash-based ID generation (using qualified names like "global::CONST_NAME")
            // already ensures uniqueness. Remapping IDs breaks expression references
            // because HirExpression::Constant(id) still has the original ID.
            add_global_constant(target, constant.clone());
            return Ok(());
        }
    }

    // BUG #67 FIX: Try to find the symbol in functions (from implementation blocks)
    // This is critical for importing stdlib functions with their return types
    for impl_block in &source.implementations {
        if let Some(function) = impl_block.functions.iter().find(|f| f.name == symbol_name) {
            // Add the function to the target's global implementation block
            // Create one if it doesn't exist
            if target.implementations.is_empty() {
                target.implementations.push(hir::HirImplementation {
                    name: None,
                    entity: hir::EntityId::GLOBAL_IMPL, // Dummy entity ID for global scope
                    signals: Vec::new(),
                    variables: Vec::new(),
                    constants: Vec::new(),
                    functions: Vec::new(),
                    event_blocks: Vec::new(),
                    assignments: Vec::new(),
                    instances: Vec::new(),
                    covergroups: Vec::new(),
                    formal_blocks: Vec::new(),
                    statements: Vec::new(),
                });
            }
            // Add function to the first implementation (global scope)
            if let Some(impl_block) = target.implementations.first_mut() {
                impl_block.functions.push(function.clone());
            }
            return Ok(());
        }
    }

    // Symbol not found - this might be okay if it's a type or other symbol
    // For now, we don't error
    Ok(())
}

/// A free function defined in `hir`: at file level, or in an implementation
/// block that holds file-level functions.
fn find_free_function<'a>(hir: &'a Hir, name: &str) -> Option<&'a hir::HirFunction> {
    hir.functions.iter().find(|f| f.name == name).or_else(|| {
        hir.implementations
            .iter()
            .filter(|i| i.entity == hir::EntityId::GLOBAL_IMPL)
            .flat_map(|i| i.functions.iter())
            .find(|f| f.name == name)
    })
}

/// Merge into `target` every free function of `source` that `impl_block`
/// calls, directly or through other functions of `source`. Functions the
/// implementation defines itself, names `source` does not define (builtins,
/// trait methods, other modules' functions) and functions `target` already
/// has are left alone.
fn merge_called_functions(
    target: &mut Hir,
    source: &Hir,
    impl_block: &hir::HirImplementation,
) -> Result<()> {
    let local: IndexSet<&str> = impl_block
        .functions
        .iter()
        .map(|f| f.name.as_str())
        .collect();
    let mut pending: Vec<String> = hir_calls::called_in_implementation(impl_block)
        .into_iter()
        .filter(|name| !local.contains(name.as_str()))
        .collect();
    let mut visited = IndexSet::new();
    while let Some(name) = pending.pop() {
        if !visited.insert(name.clone()) {
            continue;
        }
        let Some(function) = find_free_function(source, &name) else {
            continue;
        };
        if find_free_function(target, &name).is_none() {
            merge_symbol(target, source, &name)?;
        }
        pending.extend(hir_calls::called_in_function(function));
    }
    Ok(())
}

/// Merge `use module::symbol_name as alias` into `target`.
///
/// The imported thing keeps its own identity; only the importing file
/// calls it `alias`:
/// - an entity is merged under its own (design-wide) name, and the
///   importer's builder maps `alias` to it (see
///   [`ModuleResolver::plan_entity_names`]), so its ports, implementation
///   and dependencies are the same as for a plain import;
/// - a type is merged under its own name, and `alias` becomes a type alias
///   of it, so values of the two names are one type;
/// - a function is merged with the functions it calls, and `alias` is a
///   copy of it (calls are resolved by name);
/// - anything else (a constant, a trait) is merged as a renamed copy.
fn merge_renamed_import(
    target: &mut Hir,
    source: &Hir,
    resolver: &ModuleResolver,
    module_path: &Path,
    symbol_name: &str,
    alias: &str,
) -> Result<()> {
    // The module's entity goes by its design-wide name when another file
    // defines one of the same name
    let entity_name = resolver
        .design_entity_name(module_path, symbol_name)
        .unwrap_or(symbol_name);
    if source.entities.iter().any(|e| e.name == entity_name) {
        return merge_symbol(target, source, entity_name);
    }

    if let Some(function) = find_free_function(source, symbol_name) {
        merge_function_with_callees(target, source, symbol_name)?;
        if find_free_function(target, alias).is_none() {
            let mut renamed = function.clone();
            renamed.name = alias.to_string();
            target.functions.push(renamed);
        }
        return Ok(());
    }

    let generic_type = source
        .type_aliases
        .iter()
        .find(|t| t.name == symbol_name)
        .map(|t| !t.generics.is_empty())
        .or_else(|| {
            source
                .distinct_types
                .iter()
                .find(|t| t.name == symbol_name)
                .map(|t| !t.generics.is_empty())
        })
        .or_else(|| {
            source
                .user_defined_types
                .iter()
                .find(|t| t.name == symbol_name)
                .map(|_| false)
        });
    if generic_type == Some(false) {
        merge_symbol(target, source, symbol_name)?;
        if !target.type_aliases.iter().any(|t| t.name == alias) {
            target.type_aliases.push(hir::HirTypeAlias {
                name: alias.to_string(),
                visibility: hir::HirVisibility::Private,
                generics: Vec::new(),
                target_type: hir::HirType::Custom(symbol_name.to_string()),
            });
        }
        return Ok(());
    }

    merge_symbol_with_rename(target, source, symbol_name, alias)
}

/// Merge the free function `name` of `source`, and every free function of
/// `source` it calls, directly or through others, into `target`
fn merge_function_with_callees(target: &mut Hir, source: &Hir, name: &str) -> Result<()> {
    let mut pending = vec![name.to_string()];
    let mut visited = IndexSet::new();
    while let Some(name) = pending.pop() {
        if !visited.insert(name.clone()) {
            continue;
        }
        let Some(function) = find_free_function(source, &name) else {
            continue;
        };
        if find_free_function(target, &name).is_none() {
            merge_symbol(target, source, &name)?;
        }
        pending.extend(hir_calls::called_in_function(function));
    }
    Ok(())
}

/// Merge a specific symbol with a renamed alias
fn merge_symbol_with_rename(
    target: &mut Hir,
    source: &Hir,
    symbol_name: &str,
    alias: &str,
) -> Result<()> {
    // Try to find the symbol in entities
    if let Some(entity) = source.entities.iter().find(|e| e.name == symbol_name) {
        let old_entity_id = entity.id;

        // Assign a new unique entity ID to avoid collisions
        let new_entity_id =
            hir::EntityId(target.entities.iter().map(|e| e.id.0).max().unwrap_or(0) + 1);

        // Renumber ports to avoid collisions
        let next_port_id = target
            .entities
            .iter()
            .flat_map(|e| e.ports.iter())
            .map(|p| p.id.0)
            .max()
            .unwrap_or(0)
            + 1;

        let mut renamed_entity = entity.clone();
        renamed_entity.id = new_entity_id;
        renamed_entity.name = alias.to_string();

        // Renumber all ports and build port ID mapping
        let mut port_id_map = IndexMap::new();
        for (i, port) in renamed_entity.ports.iter_mut().enumerate() {
            let old_id = port.id;
            let new_id = hir::PortId(next_port_id + i as u32);
            port_id_map.insert(old_id, new_id);
            port.id = new_id;
        }

        target.entities.push(renamed_entity);

        // CRITICAL: Also merge the implementation for this entity (needed for generic entities)
        // BUG #33 FIX: Remap port IDs in the implementation to match the renumbered ports!
        if let Some(impl_block) = source
            .implementations
            .iter()
            .find(|i| i.entity == old_entity_id)
        {
            let mut renamed_impl = impl_block.clone();
            // Update implementation to point to the new entity ID
            renamed_impl.entity = new_entity_id;
            // BUG #33 FIX: Remap port IDs in all assignments
            renamed_impl = remap_impl_ports(renamed_impl, &port_id_map);
            target.implementations.push(renamed_impl);
        }

        return Ok(());
    }

    // Try to find the symbol in trait definitions
    if let Some(trait_def) = source
        .trait_definitions
        .iter()
        .find(|t| t.name == symbol_name)
    {
        let mut renamed_trait = trait_def.clone();
        renamed_trait.name = alias.to_string();
        target.trait_definitions.push(renamed_trait);
        return Ok(());
    }

    // Try to find the symbol in functions
    if let Some(function) = source.functions.iter().find(|f| f.name == symbol_name) {
        let mut renamed_function = function.clone();
        renamed_function.name = alias.to_string();
        target.functions.push(renamed_function);
        return Ok(());
    }

    // Try to find the symbol in type aliases
    if let Some(type_alias) = source.type_aliases.iter().find(|t| t.name == symbol_name) {
        let mut renamed_type_alias = type_alias.clone();
        renamed_type_alias.name = alias.to_string();
        target.type_aliases.push(renamed_type_alias);
        return Ok(());
    }

    // Try to find the symbol in user-defined types (structs, enums, unions)
    if let Some(user_type) = source
        .user_defined_types
        .iter()
        .find(|t| t.name == symbol_name)
    {
        let mut renamed_user_type = user_type.clone();
        renamed_user_type.name = alias.to_string();
        // Also need to update the name in the type_def itself
        renamed_user_type.type_def = match &renamed_user_type.type_def {
            hir::HirType::Struct(s) => {
                let mut new_struct = s.clone();
                new_struct.name = alias.to_string();
                hir::HirType::Struct(new_struct)
            }
            hir::HirType::Enum(e) => {
                let mut new_enum = e.as_ref().clone();
                new_enum.name = alias.to_string();
                hir::HirType::Enum(Box::new(new_enum))
            }
            hir::HirType::Union(u) => {
                let mut new_union = u.clone();
                new_union.name = alias.to_string();
                hir::HirType::Union(new_union)
            }
            other => other.clone(),
        };
        target.user_defined_types.push(renamed_user_type);
        return Ok(());
    }

    // BUG #34 FIX: Try to find the symbol in constants (from implementation blocks)
    for impl_block in &source.implementations {
        if let Some(constant) = impl_block.constants.iter().find(|c| c.name == symbol_name) {
            // The renamed copy takes the ID the builder gives a global
            // constant of that name, like every other constant
            let mut renamed_constant = constant.clone();
            renamed_constant.name = alias.to_string();
            renamed_constant.id = hir_builder::constant_id_for(&format!("global::{alias}"));
            add_global_constant(target, renamed_constant);
            return Ok(());
        }
    }

    Ok(())
}

/// BUG #207 FIX: Extract entity names referenced in statements (via StructLiteral)
/// This is used to find entities that trait impl methods depend on
fn extract_entity_refs_from_statements(stmts: &[hir::HirStatement]) -> Vec<String> {
    let mut entity_names = Vec::new();
    for stmt in stmts {
        extract_entity_refs_from_stmt(stmt, &mut entity_names);
    }
    entity_names
}

fn extract_entity_refs_from_stmt(stmt: &hir::HirStatement, names: &mut Vec<String>) {
    match stmt {
        hir::HirStatement::Let(let_stmt) => {
            extract_entity_refs_from_expr(&let_stmt.value, names);
        }
        hir::HirStatement::Assignment(assign) => {
            extract_entity_refs_from_expr(&assign.rhs, names);
        }
        hir::HirStatement::If(if_stmt) => {
            extract_entity_refs_from_expr(&if_stmt.condition, names);
            for then_stmt in &if_stmt.then_statements {
                extract_entity_refs_from_stmt(then_stmt, names);
            }
            if let Some(else_stmts) = &if_stmt.else_statements {
                for else_stmt in else_stmts {
                    extract_entity_refs_from_stmt(else_stmt, names);
                }
            }
        }
        hir::HirStatement::Match(match_stmt) => {
            extract_entity_refs_from_expr(&match_stmt.expr, names);
            for arm in &match_stmt.arms {
                for arm_stmt in &arm.statements {
                    extract_entity_refs_from_stmt(arm_stmt, names);
                }
            }
        }
        hir::HirStatement::Block(stmts) => {
            for sub_stmt in stmts {
                extract_entity_refs_from_stmt(sub_stmt, names);
            }
        }
        hir::HirStatement::Return(Some(expr)) => {
            extract_entity_refs_from_expr(expr, names);
        }
        hir::HirStatement::Return(None) => {}
        _ => {}
    }
}

fn extract_entity_refs_from_expr(expr: &hir::HirExpression, names: &mut Vec<String>) {
    match expr {
        hir::HirExpression::StructLiteral(struct_lit) => {
            // This might be an entity instantiation
            if !names.contains(&struct_lit.type_name) {
                names.push(struct_lit.type_name.clone());
            }
            // Also check field values
            for field in &struct_lit.fields {
                extract_entity_refs_from_expr(&field.value, names);
            }
        }
        hir::HirExpression::Binary(bin) => {
            extract_entity_refs_from_expr(&bin.left, names);
            extract_entity_refs_from_expr(&bin.right, names);
        }
        hir::HirExpression::Unary(unary) => {
            extract_entity_refs_from_expr(&unary.operand, names);
        }
        hir::HirExpression::Call(call) => {
            for arg in &call.args {
                extract_entity_refs_from_expr(arg, names);
            }
        }
        hir::HirExpression::Index(base, index) => {
            extract_entity_refs_from_expr(base, names);
            extract_entity_refs_from_expr(index, names);
        }
        hir::HirExpression::Range(base, start, end) => {
            extract_entity_refs_from_expr(base, names);
            extract_entity_refs_from_expr(start, names);
            extract_entity_refs_from_expr(end, names);
        }
        hir::HirExpression::Cast(cast) => {
            extract_entity_refs_from_expr(&cast.expr, names);
        }
        hir::HirExpression::Concat(parts) => {
            for part in parts {
                extract_entity_refs_from_expr(part, names);
            }
        }
        hir::HirExpression::Ternary {
            condition,
            true_expr,
            false_expr,
        } => {
            extract_entity_refs_from_expr(condition, names);
            extract_entity_refs_from_expr(true_expr, names);
            extract_entity_refs_from_expr(false_expr, names);
        }
        hir::HirExpression::FieldAccess { base, .. } => {
            extract_entity_refs_from_expr(base, names);
        }
        _ => {}
    }
}

/// Merge all public symbols from a module
fn merge_all_symbols(target: &mut Hir, source: &Hir) -> Result<()> {
    use hir::HirVisibility;

    for board in &source.boards {
        if !target.boards.iter().any(|b| b.name == board.name) {
            target.boards.push(board.clone());
        }
    }

    // BUG #183 FIX: Use two-pass approach to ensure all entities are available
    // before processing implementations (which may reference other entities)

    // PASS 1: Merge all public entities (without implementations)
    // Build mapping from old entity ID to (new entity ID, port ID map)
    let mut entity_id_map: IndexMap<
        hir::EntityId,
        (hir::EntityId, IndexMap<hir::PortId, hir::PortId>),
    > = IndexMap::new();

    for entity in &source.entities {
        if entity.visibility == HirVisibility::Public {
            // Same rule as merge_symbol: a name already in the target is
            // already merged. Leaving it out of entity_id_map also makes
            // pass 2 skip its implementation, which is what we want — the
            // implementation that is already there belongs to the copy that
            // is already there.
            if target.entities.iter().any(|e| e.name == entity.name) {
                continue;
            }
            let old_entity_id = entity.id;

            // Assign new unique entity ID
            let new_entity_id =
                hir::EntityId(target.entities.iter().map(|e| e.id.0).max().unwrap_or(0) + 1);

            // Renumber ports to avoid collisions
            let next_port_id = target
                .entities
                .iter()
                .flat_map(|e| e.ports.iter())
                .map(|p| p.id.0)
                .max()
                .unwrap_or(0)
                + 1;

            let mut imported_entity = entity.clone();
            imported_entity.id = new_entity_id;

            // Renumber all ports and build port ID mapping
            let mut port_id_map = IndexMap::new();
            for (i, port) in imported_entity.ports.iter_mut().enumerate() {
                let old_id = port.id;
                let new_id = hir::PortId(next_port_id + i as u32);
                port_id_map.insert(old_id, new_id);
                port.id = new_id;
            }

            // Store mapping for pass 2
            entity_id_map.insert(old_entity_id, (new_entity_id, port_id_map));

            target.entities.push(imported_entity);
        }
    }

    // PASS 2: Merge all implementations (now all entities are in target)
    for entity in &source.entities {
        if entity.visibility != HirVisibility::Public {
            continue;
        }

        let old_entity_id = entity.id;

        // Get the mapping we created in pass 1
        let (new_entity_id, port_id_map) = match entity_id_map.get(&old_entity_id) {
            Some((id, map)) => (*id, map.clone()),
            None => continue,
        };

        // Find and merge the implementation for this entity
        if let Some(impl_block) = source
            .implementations
            .iter()
            .find(|i| i.entity == old_entity_id)
        {
            let mut imported_impl = impl_block.clone();
            // Update implementation to point to the new entity ID
            imported_impl.entity = new_entity_id;
            // BUG #33 FIX: Remap port IDs in all assignments
            imported_impl = remap_impl_ports(imported_impl, &port_id_map);

            // BUG #183 FIX: Update instance entity IDs to point to entities in target
            // This is critical for nested generic instantiations (e.g., FpSub -> FpAdd)
            for instance in &mut imported_impl.instances {
                let old_entity_id = instance.entity;
                // Find the entity in source by the instance's current entity ID
                if let Some(dep_entity) = source.entities.iter().find(|e| e.id == instance.entity) {
                    // Find the corresponding entity in target by name
                    if let Some(new_dep_entity) =
                        target.entities.iter().find(|e| e.name == dep_entity.name)
                    {
                        instance.entity = new_dep_entity.id;
                    }
                }
            }

            target.implementations.push(imported_impl);
        }
    }

    // Merge all public trait definitions
    for trait_def in &source.trait_definitions {
        // Traits don't have visibility in current HIR, so import all
        target.trait_definitions.push(trait_def.clone());
    }

    // BUG #FP16-IEEE754 FIX: Build constant map for rewriting GenericParams to Constants
    // When trait implementations are imported, their method bodies may contain
    // GenericParam("IEEE754_16") that should be Constant(id). We fix this by
    // rewriting during the merge.
    let constant_map = build_constant_name_map(source);

    // Merge all trait implementations (needed for trait-based operator resolution)
    for trait_impl in &source.trait_implementations {
        // BUG #FP16-IEEE754 FIX: Rewrite GenericParam references to Constant
        let rewritten_impl = rewrite_trait_impl_generic_params(trait_impl.clone(), &constant_map);
        target.trait_implementations.push(rewritten_impl);
    }

    // Merge all public distinct types (needed for proper type resolution)
    for distinct in &source.distinct_types {
        if distinct.visibility == HirVisibility::Public {
            target.distinct_types.push(distinct.clone());
        }
    }

    // Merge all public functions
    for function in &source.functions {
        // Functions don't have visibility in current HIR, so import all
        target.functions.push(function.clone());
    }

    // Merge all public type aliases
    for type_alias in &source.type_aliases {
        if type_alias.visibility == HirVisibility::Public {
            target.type_aliases.push(type_alias.clone());
        }
    }

    // Merge all public user-defined types (structs, enums, unions)
    for user_type in &source.user_defined_types {
        if user_type.visibility == HirVisibility::Public {
            target.user_defined_types.push(user_type.clone());
        }
    }

    // BUG #34 FIX: Merge all public constants (from implementation blocks)
    // Note: Constants don't currently have a visibility field in HIR, but we only merge
    // constants from the "global" implementation block (EntityId(0)) which are effectively public
    for impl_block in &source.implementations {
        // Only merge constants from the global scope (entity ID 0)
        if impl_block.entity == hir::EntityId::GLOBAL_IMPL {
            for constant in &impl_block.constants {
                // BUG #85 FIX: Find or create GLOBAL_IMPL in target, don't just use first impl
                // The previous code used target.implementations.first_mut() which was wrong -
                // if target already had entity implementations, constants would go to the wrong place
                let global_impl_idx = target
                    .implementations
                    .iter()
                    .position(|i| i.entity == hir::EntityId::GLOBAL_IMPL);

                if global_impl_idx.is_none() {
                    // Create GLOBAL_IMPL if it doesn't exist
                    target.implementations.push(hir::HirImplementation {
                        name: None,
                        entity: hir::EntityId::GLOBAL_IMPL,
                        signals: Vec::new(),
                        variables: Vec::new(),
                        constants: Vec::new(),
                        functions: Vec::new(),
                        event_blocks: Vec::new(),
                        assignments: Vec::new(),
                        instances: Vec::new(),
                        covergroups: Vec::new(),
                        formal_blocks: Vec::new(),
                        statements: Vec::new(),
                    });
                }

                // Find GLOBAL_IMPL and add constant to it
                // BUG #234 FIX: Preserve original constant ID instead of remapping.
                if let Some(global_impl) = target
                    .implementations
                    .iter_mut()
                    .find(|i| i.entity == hir::EntityId::GLOBAL_IMPL)
                {
                    if !global_impl.constants.iter().any(|c| c.id == constant.id) {
                        global_impl.constants.push(constant.clone());
                    }
                }
            }
        }
    }

    // BUG #67 FIX: Merge all functions (from implementation blocks)
    // This is critical for glob imports of stdlib functions with their return types
    for impl_block in &source.implementations {
        // Only merge functions from the global scope (entity ID 0)
        if impl_block.entity == hir::EntityId::GLOBAL_IMPL {
            for function in &impl_block.functions {
                // BUG #85 FIX: Find or create GLOBAL_IMPL in target
                let global_impl_idx = target
                    .implementations
                    .iter()
                    .position(|i| i.entity == hir::EntityId::GLOBAL_IMPL);

                if global_impl_idx.is_none() {
                    target.implementations.push(hir::HirImplementation {
                        name: None,
                        entity: hir::EntityId::GLOBAL_IMPL,
                        signals: Vec::new(),
                        variables: Vec::new(),
                        constants: Vec::new(),
                        functions: Vec::new(),
                        event_blocks: Vec::new(),
                        assignments: Vec::new(),
                        instances: Vec::new(),
                        covergroups: Vec::new(),
                        formal_blocks: Vec::new(),
                        statements: Vec::new(),
                    });
                }

                // Add function to GLOBAL_IMPL (not just first impl)
                if let Some(global_impl) = target
                    .implementations
                    .iter_mut()
                    .find(|i| i.entity == hir::EntityId::GLOBAL_IMPL)
                {
                    if !global_impl
                        .functions
                        .iter()
                        .any(|f| f.name == function.name)
                    {
                        global_impl.functions.push(function.clone());
                    }
                }
            }
        }
    }

    Ok(())
}

/// Parse and build HIR directly from source (without module resolution)
pub fn parse_and_build_hir(source: &str) -> Result<Hir> {
    // Parse source to syntax tree with error reporting
    let (syntax_tree, parse_errors) = parse::parse_with_errors(source);

    // Check for parse errors
    if !parse_errors.is_empty() {
        return Err(anyhow::anyhow!(
            "Parsing failed with {} errors: {}",
            parse_errors.len(),
            parse_errors[0].message
        ));
    }

    // Build HIR from syntax tree with source tracking for spans
    let mut builder = hir_builder::HirBuilderContext::with_source(source, None);
    let hir = match builder.build(&syntax_tree) {
        Ok(hir) => hir,
        Err(errors) => {
            let error_messages: Vec<String> = errors.iter().map(|e| e.to_string()).collect();
            return Err(anyhow::anyhow!(
                "HIR building failed with {} errors:\n  {}",
                errors.len(),
                error_messages.join("\n  ")
            ));
        }
    };

    // Type checking is temporarily disabled to avoid conflicts with existing type resolution
    // let mut checker = typeck::TypeChecker::new();
    // if let Err(errors) = checker.check_source_file(&syntax_tree) {
    //     return Err(anyhow::anyhow!("Type checking failed with {} errors", errors.len()));
    // }

    // Apply monomorphization to generate concrete implementations from generics
    let mut mono_engine = monomorphization::MonomorphizationEngine::new();
    let monomorphized_hir = mono_engine.monomorphize(&hir);

    Ok(monomorphized_hir)
}

/// Parse a SKALP source file (compatibility wrapper)
pub fn parse_file(source: &str) -> Result<ast::SourceFile> {
    // For compatibility, return empty AST
    // The actual parsing happens in parse_and_build_hir
    Ok(ast::SourceFile { items: Vec::new() })
}

/// Build HIR from AST (compatibility wrapper)
pub fn build_hir(_ast: &ast::SourceFile) -> Result<Hir> {
    // This is now a no-op since we skip the AST phase
    // Return empty HIR - actual work happens in parse_and_build_hir
    Ok(Hir {
        name: "design".to_string(),
        comments: vec![],
        entities: Vec::new(),
        entity_aliases: Vec::new(),
        implementations: Vec::new(),
        protocols: Vec::new(),
        intents: Vec::new(),
        requirements: Vec::new(),
        trait_definitions: Vec::new(),
        trait_implementations: Vec::new(),
        type_aliases: Vec::new(),
        distinct_types: Vec::new(),
        user_defined_types: Vec::new(),
        global_constraints: Vec::new(),
        modules: Vec::new(),
        imports: Vec::new(),
        functions: Vec::new(),
        safety_definitions: safety_attributes::ModuleSafetyDefinitions::default(),
        unresolved_instances: Vec::new(),
        main_entity_names: Vec::new(),
        power_domain_decls: Vec::new(),
        power_states_decl: None,
        boards: Vec::new(),
    })
}

/// Type check HIR (compatibility wrapper)
pub fn typecheck(_hir: &Hir) -> Result<()> {
    // Type checking is now done during parse_and_build_hir
    Ok(())
}

/// Format AST back to source code
pub fn format_ast(ast: &ast::SourceFile) -> Result<String> {
    // Simple formatter - would be more sophisticated in production
    Ok(format!("{:#?}", ast))
}
