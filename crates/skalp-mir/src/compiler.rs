//! Main MIR compiler pipeline
//!
//! This module provides the main compilation pipeline from HIR to SystemVerilog

use crate::cdc_analysis::{CdcAnalyzer, CdcSeverity, CdcViolation};
use crate::hir_to_mir::HirToMir;
use crate::mir::Mir;
use crate::optimize::{ConstantFolding, DeadCodeElimination, OptimizationPass};
use crate::ssa_conversion::apply_ssa_conversion;
use anyhow::Result;
use indexmap::IndexMap;
use skalp_frontend::const_eval::{ConstEvaluator, ConstValue};
use skalp_frontend::hir::{Hir, HirPortDirection, HirPowerCtrl, HirPowerDerivation};
use std::path::PathBuf;
use tracing::trace;

/// Optimization level
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum OptimizationLevel {
    /// No optimizations
    None,
    /// Basic optimizations (dead code elimination)
    Basic,
    /// Full optimizations (all available passes)
    Full,
}

/// Pending on-demand specializations recorded by the transform:
/// specialized name -> (generic entity name, generic-arg bindings in
/// declaration order).
type PendingSpecializations = IndexMap<
    String,
    (
        String,
        Vec<(String, skalp_frontend::const_eval::ConstValue)>,
    ),
>;

/// One specialization still to be built: (specialized name, generic entity
/// name, generic-arg bindings in declaration order).
type SpecializationRequest = (String, String, Vec<(String, ConstValue)>);

/// MIR compiler
pub struct MirCompiler {
    /// Optimization level
    opt_level: OptimizationLevel,
    /// Enable verbose output
    verbose: bool,
    /// Add the debug scan of async blocks (`skalp_frontend::debug_scan`)
    debug_scan: Option<DebugScanOptions>,
    /// The scan vector's layout, once a compile has added the debug scan
    debug_scan_map: std::sync::Mutex<Option<skalp_frontend::debug_scan::ScanMap>>,
    /// The MIR passes that added hardware in the last compile
    hardware_passes: std::sync::Mutex<Vec<HardwarePass>>,
    /// Problems the HIR handshake bridge found in the last `prepare_hir`
    /// (entity, message), reported for the entities the design uses
    bridge_errors: std::sync::Mutex<Vec<(String, String)>>,
    /// Names of the modules reachable from the design's top entities in the
    /// last compile (stdlib entities only when the design instantiates them)
    reachable: std::sync::Mutex<std::collections::HashSet<String>>,
    /// The HIR the last compile lowered, after `prepare_hir`
    prepared: std::sync::Mutex<Option<Hir>>,
}

/// A MIR pass that adds hardware the HIR does not describe. A backend that
/// emits from HIR (`skalp_hir_codegen`) does not see what it adds, so it
/// must not be used for a design one of these changed until the pass runs
/// on HIR (issue #24).
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum HardwarePass {
    /// Stages added for `#[pipeline(stages = N)]` (`crate::pipelining`):
    /// the entity, its latency before and after
    PipelineStages {
        entity: String,
        before: u32,
        after: u32,
    },
    /// An operator on a non-bit type (`fp32 * fp32`) lowered by inlining
    /// the type's operator trait: the entity and the operand type
    TraitOperator { entity: String, type_name: String },
}

impl std::fmt::Display for HardwarePass {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            HardwarePass::PipelineStages {
                entity,
                before,
                after,
            } => write!(
                f,
                "#[pipeline] stages for `{entity}` (latency {before} -> {after})"
            ),
            HardwarePass::TraitOperator { entity, type_name } => write!(
                f,
                "operators on `{type_name}` in `{entity}`, lowered through its operator traits"
            ),
        }
    }
}

/// What [`MirCompiler::with_debug_scan`] adds
#[derive(Debug, Clone)]
pub struct DebugScanOptions {
    /// The top entity, whose `__scan_vec` signal the scan drives
    pub top: String,
    /// Bits of each async block's step counter
    pub steps_width: u32,
    /// The top's UART transmit port, which the scan reader shares with the
    /// design (None: the reader has a port of its own)
    pub tx_port: Option<String>,
}

/// The debug scan's layout for `top` (see `skalp_frontend::debug_scan`), on
/// a design as `MirCompiler` lowers it, without changing the design
pub fn debug_scan_layout(
    hir: &Hir,
    module_hirs: &IndexMap<PathBuf, Hir>,
    top: &str,
    steps_width: u32,
) -> Result<skalp_frontend::debug_scan::ScanMap, String> {
    let mut lowered = hir.clone();
    if skalp_frontend::ncl_streams::has_async_streams(hir) {
        let others: Vec<&Hir> = module_hirs.values().collect();
        let lowering = skalp_frontend::ncl_streams::lower_async_streams(&mut lowered, &others);
        if !lowering.errors.is_empty() {
            return Err(lowering.errors.join("\n"));
        }
    }
    skalp_frontend::debug_scan::scan_layout(&lowered, top, steps_width)
}

impl MirCompiler {
    /// Create a new MIR compiler
    pub fn new() -> Self {
        Self {
            opt_level: OptimizationLevel::Basic,
            verbose: false,
            debug_scan: None,
            debug_scan_map: std::sync::Mutex::new(None),
            hardware_passes: std::sync::Mutex::new(Vec::new()),
            bridge_errors: std::sync::Mutex::new(Vec::new()),
            reachable: std::sync::Mutex::new(std::collections::HashSet::new()),
            prepared: std::sync::Mutex::new(None),
        }
    }

    /// Names of the modules reachable from the design's top entities in the
    /// last compile: the hardware the design is made of
    pub fn reachable_modules(&self) -> std::collections::HashSet<String> {
        self.reachable.lock().map(|r| r.clone()).unwrap_or_default()
    }

    /// The HIR the last compile lowered: the design after the HIR passes of
    /// `prepare_hir`, which a backend that emits from HIR must start from
    pub fn prepared_hir(&self) -> Option<Hir> {
        self.prepared.lock().ok()?.clone()
    }

    /// The MIR passes that added hardware in the last compile, in the
    /// reachable part of the design
    pub fn hardware_passes(&self) -> Vec<HardwarePass> {
        self.hardware_passes
            .lock()
            .map(|p| p.clone())
            .unwrap_or_default()
    }

    /// Add the debug scan of async blocks to the design
    pub fn with_debug_scan(mut self, options: DebugScanOptions) -> Self {
        self.debug_scan = Some(options);
        self
    }

    /// The scan vector's layout, after a compile with the debug scan
    pub fn debug_scan_map(&self) -> Option<skalp_frontend::debug_scan::ScanMap> {
        self.debug_scan_map.lock().ok()?.clone()
    }

    /// Set optimization level
    pub fn with_optimization_level(mut self, level: OptimizationLevel) -> Self {
        self.opt_level = level;
        self
    }

    /// Enable verbose output
    pub fn with_verbose(mut self, verbose: bool) -> Self {
        self.verbose = verbose;
        self
    }

    /// Compile HIR to MIR with CDC analysis
    ///
    /// If module_hirs is provided, the compiler can properly resolve function calls
    /// in their original module scope, enabling proper transitive imports.
    pub fn compile_to_mir(&self, hir: &Hir) -> Result<Mir, String> {
        self.compile_to_mir_with_modules(hir, &IndexMap::new())
    }

    /// The HIR passes every flow applies before emitting or lowering a
    /// design: async stream ports become data and phase ports
    /// (`skalp_frontend::ncl_streams`), operators on types with operator
    /// traits become instances (`skalp_frontend::trait_operators`), the
    /// debug scan is added when asked for, and clocked parents reach their async instances through the
    /// handshake bridge (`skalp_frontend::ncl_bridge`; its errors are
    /// reported by `compile_to_mir_with_modules`, for the entities the
    /// design uses). `compile_to_mir_with_modules` lowers the result; a
    /// backend that emits from HIR must start from it too.
    pub fn prepare_hir(
        &self,
        hir: &Hir,
        module_hirs: &IndexMap<PathBuf, Hir>,
    ) -> Result<Hir, String> {
        let mut prepared = hir.clone();
        if skalp_frontend::ncl_streams::has_async_streams(&prepared) {
            let others: Vec<&Hir> = module_hirs.values().collect();
            let skalp_frontend::ncl_streams::StreamLowering { errors, warnings } =
                skalp_frontend::ncl_streams::lower_async_streams(&mut prepared, &others);
            for w in &warnings {
                eprintln!("Stream warning: {}", w);
            }
            if !errors.is_empty() {
                return Err(format!(
                    "stream check failed with {} error(s):\n  {}",
                    errors.len(),
                    errors.join("\n  ")
                ));
            }
        }
        // Operators on types with operator traits (`fp32 * fp32`) become
        // instances of their impl's hardware (also in the functions the
        // implementations call); the entities those need are
        // specialized (or copied from their module), and expanded in turn
        // Rounds until nothing is left to expand: the entities a round
        // specializes or copies in have operators of their own
        for _round in 0..8 {
            let others: Vec<&Hir> = module_hirs.values().collect();
            // Calls of functions that build hardware (`f(a, b)` whose body
            // has fp32 operators), inlined so their operators are expanded
            // `T::ZERO` in a specialization: its value, which the operator
            // passes can then use
            let constants = skalp_frontend::associated_constants::resolve_associated_constants(
                &mut prepared,
                &others,
            );
            let calls =
                skalp_frontend::hardware_functions::inline_hardware_calls(&mut prepared, &others);
            let lowering =
                skalp_frontend::trait_operators::lower_trait_operators(&mut prepared, &others);
            // Both passes' instances may need the same specialization
            let mut needed = calls.specializations;
            for need in lowering.specializations {
                match needed.iter_mut().find(|n| n.name == need.name) {
                    Some(n) => n.instances.extend(need.instances),
                    None => needed.push(need),
                }
            }
            if needed.is_empty() {
                if constants == 0 && calls.inlined == 0 && lowering.expanded == 0 {
                    break;
                }
                continue;
            }
            Self::add_needed_specializations(&mut prepared, &needed, module_hirs)?;
        }
        // The debug scan: step counters and channel phase bits up to the top
        if let Some(options) = &self.debug_scan {
            let others: Vec<&Hir> = module_hirs.values().collect();
            let map = skalp_frontend::debug_scan::add_debug_scan(
                &mut prepared,
                &others,
                &options.top,
                options.steps_width,
                options.tx_port.as_deref(),
            )?;
            if let Ok(mut slot) = self.debug_scan_map.lock() {
                *slot = Some(map);
            }
        }
        // The handshake bridge between clocked parents and async instances
        let errors = skalp_frontend::ncl_bridge::apply_ncl_bridges(&mut prepared);
        if let Ok(mut slot) = self.bridge_errors.lock() {
            *slot = errors;
        }
        Self::add_pipeline_stages(&mut prepared, module_hirs)?;
        Ok(prepared)
    }

    /// Specialize the generic entities the expanded trait operators
    /// instantiate (`FpMul<IEEE754_32>` from an impl in a module the design
    /// never imported) and point their instances at them
    fn add_needed_specializations(
        prepared: &mut Hir,
        needed: &[skalp_frontend::trait_operators::NeededSpecialization],
        module_hirs: &IndexMap<PathBuf, Hir>,
    ) -> Result<(), String> {
        if needed.is_empty() {
            return Ok(());
        }
        let pending: PendingSpecializations = needed
            .iter()
            .map(|n| (n.name.clone(), (n.generic.clone(), n.const_args.clone())))
            .collect();
        let before = prepared.entities.len();
        Self::apply_pending_specializations(prepared, &pending, module_hirs);
        // The free functions the new specializations call come from the
        // modules they were specialized from, as importing them would bring
        // them (`clz32` in `FpAdd`)
        let added: std::collections::HashSet<skalp_frontend::hir::EntityId> =
            prepared.entities[before..].iter().map(|e| e.id).collect();
        let mut wanted: Vec<String> = prepared
            .implementations
            .iter()
            .filter(|i| added.contains(&i.entity))
            .flat_map(|i| {
                let own: std::collections::HashSet<&str> =
                    i.functions.iter().map(|f| f.name.as_str()).collect();
                skalp_frontend::hir_calls::called_in_implementation(i)
                    .into_iter()
                    .filter(|c| !own.contains(c.as_str()))
                    .collect::<Vec<_>>()
            })
            .collect();
        while let Some(name) = wanted.pop() {
            if prepared.functions.iter().any(|f| f.name == name) {
                continue;
            }
            let Some(function) = module_hirs
                .values()
                .flat_map(|h| h.functions.iter())
                .find(|f| f.name == name)
                .cloned()
            else {
                continue;
            };
            wanted.extend(skalp_frontend::hir_calls::called_in_function(&function));
            prepared.functions.push(function);
        }
        for n in needed {
            let id = prepared
                .entities
                .iter()
                .find(|e| e.name == n.name)
                .map(|e| e.id)
                .ok_or_else(|| {
                    format!(
                        "could not specialize `{}` as `{}` for an operator's trait impl",
                        n.generic, n.name
                    )
                })?;
            for (owner, instance) in &n.instances {
                for imp in prepared
                    .implementations
                    .iter_mut()
                    .filter(|i| i.entity == *owner)
                {
                    for inst in imp.instances.iter_mut().filter(|i| &i.name == instance) {
                        inst.entity = id;
                    }
                }
            }
        }
        Ok(())
    }

    /// The stages `#[pipeline(stages = N)]` asks for
    /// (`skalp_frontend::pipeline_stages`). Latency is a property of the
    /// lowered design (generics, trait operators and instances resolved),
    /// so the design is lowered once to measure it; the missing stages are
    /// then added to HIR, where every flow sees them.
    fn add_pipeline_stages(
        prepared: &mut Hir,
        module_hirs: &IndexMap<PathBuf, Hir>,
    ) -> Result<(), String> {
        if !prepared
            .entities
            .iter()
            .any(skalp_frontend::pipeline_stages::wants_stages)
        {
            return Ok(());
        }
        let (mir, conversion_errors, _) = Self::lower(prepared, module_hirs);
        if !conversion_errors.is_empty() {
            // The full compile reports these; a latency measured on a
            // design that did not lower is meaningless
            return Ok(());
        }
        let plan = crate::pipelining::plan_pipeline_stages(&mir)
            .map_err(|e| format!("pipeline stage insertion failed:\n  {e}"))?;
        let mut errors = Vec::new();
        for (name, before, after) in plan {
            if after == before
                || !prepared
                    .entities
                    .iter()
                    .any(|e| e.name == name && skalp_frontend::pipeline_stages::wants_stages(e))
            {
                continue;
            }
            match skalp_frontend::pipeline_stages::add_pipeline_stages(
                prepared,
                &name,
                after - before,
            ) {
                Ok(()) => tracing::info!("pipeline: `{name}` latency {before} -> {after} cycles"),
                Err(e) => errors.push(e),
            }
        }
        if errors.is_empty() {
            Ok(())
        } else {
            Err(format!(
                "pipeline stage insertion failed:\n  {}",
                errors.join("\n  ")
            ))
        }
    }

    /// Compile HIR to MIR with CDC analysis and module scope resolution
    ///
    /// The module_hirs parameter provides access to all loaded module HIRs, allowing
    /// the compiler to resolve function calls in their proper module scope.
    /// This fixes Bug #84: transitive imports now work correctly.
    pub fn compile_to_mir_with_modules(
        &self,
        hir: &Hir,
        module_hirs: &IndexMap<PathBuf, Hir>,
    ) -> Result<Mir, String> {
        if let Ok(mut passes) = self.hardware_passes.lock() {
            passes.clear();
        }
        let prepared = self.prepare_hir(hir, module_hirs)?;
        if let Ok(mut slot) = self.prepared.lock() {
            *slot = Some(prepared.clone());
        }
        let hir = &prepared;
        // Step 1: Transform HIR to MIR.
        //
        // Trait-method inlining happens during this transform — AFTER frontend
        // monomorphization — so an inlined trait body that instantiates a
        // generic entity (`std_adder<8>` from `impl Add for bit<N>`) may need a
        // specialization that does not exist yet. The transform records those
        // as pending; we specialize them at HIR level and re-run the transform
        // until fixpoint (bounded), so the emitted design contains real
        // specialized modules instead of dangling generic references.
        let (mut mir, conversion_errors, trait_operators) = Self::lower(hir, module_hirs);

        // Modules reachable from the main design. Silently-wrong-hardware checks
        // are scoped to these — stdlib entities are monomorphized even when
        // unused, and a latent problem in an unused stdlib entity must not block
        // an unrelated design.
        // Entities defined in module HIRs (the preloaded stdlib). A main file
        // with NO entities of its own (a functions-only library file) must not
        // treat these as check roots: they are generic templates monomorphized
        // wholesale — never specialized by this design — and their unresolved
        // conversions read as undriven outputs for hardware nothing emits.
        let external_entity_names: std::collections::HashSet<String> = module_hirs
            .values()
            .flat_map(|h| h.entities.iter().map(|e| e.name.clone()))
            .collect();
        let reachable_names = Self::reachable_module_names(&mir, hir, &external_entity_names);
        if let Ok(mut slot) = self.reachable.lock() {
            *slot = reachable_names.clone();
        }
        // Operators on non-bit types (`fp32 * fp32`) are lowered here by
        // inlining the type's operator trait; HIR still holds the bare
        // operator, so a HIR backend would emit an integer operator.
        {
            let lowered: Vec<HardwarePass> = trait_operators
                .iter()
                // Outside any entity (a function made into a module) it
                // counts wherever it is
                .filter(|(entity, _)| entity.as_ref().is_none_or(|e| reachable_names.contains(e)))
                .map(|(entity, type_name)| HardwarePass::TraitOperator {
                    entity: entity.clone().unwrap_or_else(|| "a function".to_string()),
                    type_name: type_name.clone(),
                })
                .collect();
            if !lowered.is_empty() {
                if let Ok(mut passes) = self.hardware_passes.lock() {
                    passes.extend(lowered);
                }
            }
        }
        if !conversion_errors.is_empty() {
            use std::collections::HashSet;
            let mut seen = HashSet::new();
            // The entity name is what tells the user *where* to look, so it
            // belongs in the rendered message and not just in the reachability
            // filter — dedup on the pair, or two entities failing the same way
            // collapse into one report that names neither.
            let relevant: Vec<String> = conversion_errors
                .iter()
                .filter(|(entity, _)| {
                    // Module names for monomorphized entities equal the entity name
                    reachable_names.contains(entity.as_str())
                })
                .filter(|(entity, msg)| seen.insert((entity.as_str(), msg.as_str())))
                .map(|(entity, msg)| format!("in `{}`: {}", entity, msg))
                .collect();

            if !relevant.is_empty() {
                return Err(format!(
                    "MIR conversion failed with {} error(s):\n  {}",
                    relevant.len(),
                    relevant.join("\n  ")
                ));
            }
        }

        // An instance of a generic module whose arguments never resolved: a
        // trait body that names a constant the evaluator could not see
        // (`FpSqrt<IEEE754_32>` from a design that never imported the fp
        // module) fell back to the bare template, which has parameters and no
        // body. The build succeeded and the instance's outputs floated.
        {
            use crate::mir::GenericParameterType;
            let modules_by_id: std::collections::HashMap<_, _> =
                mir.modules.iter().map(|m| (m.id, m)).collect();
            let mut template_errors: Vec<String> = Vec::new();
            for module in mir
                .modules
                .iter()
                .filter(|m| reachable_names.contains(&m.name))
            {
                for instance in &module.instances {
                    let Some(target) = modules_by_id.get(&instance.module) else {
                        continue;
                    };
                    let unresolved: Vec<&str> = target
                        .parameters
                        .iter()
                        .filter(|p| {
                            matches!(
                                p.param_type,
                                GenericParameterType::Const(_)
                                    | GenericParameterType::Width
                                    | GenericParameterType::Type
                            ) && p.default.is_none()
                                && !instance.parameters.contains_key(&p.name)
                        })
                        .map(|p| p.name.as_str())
                        .collect();
                    if !unresolved.is_empty() {
                        template_errors.push(format!(
                            "in `{}`: instance `{}` of `{}` has no value for generic parameter(s) {} — its generic arguments could not be resolved, so it would be the unspecialized template",
                            module.name,
                            instance.name,
                            target.name,
                            unresolved
                                .iter()
                                .map(|n| format!("`{n}`"))
                                .collect::<Vec<_>>()
                                .join(", ")
                        ));
                    }
                }
            }
            if !template_errors.is_empty() {
                return Err(format!(
                    "MIR conversion failed with {} error(s):\n  {}",
                    template_errors.len(),
                    template_errors.join("\n  ")
                ));
            }
        }

        // TRIAGE #11 + legacy-let removal (reachability-scoped): every
        // reachable instance must use `inst`, and every input port of the
        // instantiated entity must be connected — the docs promise
        // "forgetting a port is a compile error". Cross-file and generic
        // (post-monomorphization) instances are covered here; the
        // hir_builder check only sees same-file entities.
        {
            use skalp_frontend::hir::HirPortDirection;
            let mut inst_errors: Vec<String> = Vec::new();
            for implementation in &hir.implementations {
                let Some(owner) = hir.entities.iter().find(|e| e.id == implementation.entity)
                else {
                    continue;
                };
                if !reachable_names.contains(&owner.name) {
                    continue;
                }
                for instance in &implementation.instances {
                    let target = hir.entities.iter().find(|e| e.id == instance.entity);
                    let target_name = target.map(|e| e.name.as_str()).unwrap_or("<unknown>");
                    if !instance.is_inst {
                        inst_errors.push(format!(
                            "entity instantiation with `let` was removed — use `inst {n} = {t} {{ inputs... }}` and read outputs via `{n}.<port>` (in entity `{o}`)",
                            n = instance.name,
                            t = target_name,
                            o = owner.name
                        ));
                        continue;
                    }
                    let Some(target) = target else { continue };
                    if !target.generics.is_empty() {
                        // Generic template — the monomorphized specialization
                        // (also present post-mono) carries the real ports.
                        continue;
                    }
                    for port in &target.ports {
                        if matches!(
                            port.direction,
                            HirPortDirection::Input | HirPortDirection::Bidirectional
                        ) && !instance.connections.iter().any(|c| c.port == port.name)
                            // checked by the NCL bridge (only a clocked parent needs it)
                            && port.name != skalp_frontend::hir::NCL_REQ_PORT
                            // driven by the bridge where a parent has one to
                            // give (an async top level's children have none)
                            && port.name != skalp_frontend::hir::NCL_RST_PORT
                            && port.name != skalp_frontend::ncl_streams::NCL_TICK_PORT
                            // wired by the simulator (`sim_clocks::wire_sim_clocks`)
                            && !target
                                .vendor_ip_config
                                .as_ref()
                                .is_some_and(|v| v.sim_clocks.contains(&port.name))
                        {
                            inst_errors.push(format!(
                                "input port `{p}` of `{t}` is not connected in `inst {n}` (in entity `{o}`)",
                                p = port.name,
                                t = target_name,
                                n = instance.name,
                                o = owner.name
                            ));
                        }
                    }
                }
            }
            if !inst_errors.is_empty() {
                let mut seen = std::collections::HashSet::new();
                let unique: Vec<&String> = inst_errors.iter().filter(|m| seen.insert(*m)).collect();
                return Err(format!(
                    "instance check failed with {} error(s):\n  {}",
                    unique.len(),
                    unique
                        .iter()
                        .map(|s| s.as_str())
                        .collect::<Vec<_>>()
                        .join("\n  ")
                ));
            }
        }

        // TRIAGE #12 (reachability-scoped): the type converter strips
        // `stream<T>` to the bare inner type. Stream ports are lowered to
        // channels (request/acknowledge phase bits and a data register)
        // before MIR, so any stream type still here (a stream-typed signal,
        // or a port the channel lowering did not take) would be plain wires
        // with no handshaking: reject it instead of building that.
        {
            fn contains_stream(ty: &skalp_frontend::hir::HirType) -> bool {
                use skalp_frontend::hir::HirType;
                match ty {
                    HirType::Stream(_) => true,
                    HirType::Array(inner, _) => contains_stream(inner),
                    _ => false,
                }
            }
            let mut stream_errors: Vec<String> = Vec::new();
            for entity in &hir.entities {
                if !reachable_names.contains(&entity.name) {
                    continue;
                }
                for port in &entity.ports {
                    if contains_stream(&port.port_type) {
                        stream_errors.push(format!(
                            "port `{p}` of entity `{e}`: `stream<T>` was not lowered to a channel — no handshaking is generated; use it with `send`/`recv` between blocks, or declare explicit `data`/`valid`/`ready` ports",
                            p = port.name,
                            e = entity.name
                        ));
                    }
                }
            }
            for implementation in &hir.implementations {
                let Some(owner) = hir.entities.iter().find(|e| e.id == implementation.entity)
                else {
                    continue;
                };
                if !reachable_names.contains(&owner.name) {
                    continue;
                }
                for signal in &implementation.signals {
                    if contains_stream(&signal.signal_type) {
                        stream_errors.push(format!(
                            "signal `{s}` in entity `{e}`: `stream<T>` signals are not implemented (streams are ports joining blocks) — declare explicit `data`/`valid`/`ready` signals instead",
                            s = signal.name,
                            e = owner.name
                        ));
                    }
                }
            }
            if !stream_errors.is_empty() {
                let mut seen = std::collections::HashSet::new();
                let unique: Vec<&String> =
                    stream_errors.iter().filter(|m| seen.insert(*m)).collect();
                return Err(format!(
                    "stream type check failed with {} error(s):\n  {}",
                    unique.len(),
                    unique
                        .iter()
                        .map(|s| s.as_str())
                        .collect::<Vec<_>>()
                        .join("\n  ")
                ));
            }
        }

        // Clocked parents drive async instances through a registered request
        // and a synchronised acknowledge (and async modules get a behavioural
        // acknowledge) before the undriven-output check runs.
        {
            let mut ncl_errors: Vec<String> = self
                .bridge_errors
                .lock()
                .map(|errors| {
                    errors
                        .iter()
                        .filter(|(entity, _)| reachable_names.contains(entity))
                        .map(|(_, message)| message.clone())
                        .collect()
                })
                .unwrap_or_default();
            ncl_errors.dedup();
            if !ncl_errors.is_empty() {
                return Err(format!(
                    "async handshake check failed with {} error(s):\n  {}",
                    ncl_errors.len(),
                    ncl_errors.join("\n  ")
                ));
            }
        }

        // Fail on undriven outputs: an output port nothing writes to is a
        // dropped-statement lowering bug or a design error — the emitted
        // netlist would drive the port from nothing.
        {
            let reachable_refs: std::collections::HashSet<&str> =
                reachable_names.iter().map(|s| s.as_str()).collect();
            // An empty reachable set is only "check everything" when there are
            // no external module HIRs to exclude — with a functions-only main
            // file and a preloaded stdlib, empty means nothing user-reachable
            // exists and the check has nothing legitimate to inspect.
            let undriven = if reachable_refs.is_empty() && !external_entity_names.is_empty() {
                Vec::new()
            } else {
                crate::undriven::check_undriven_outputs(&mir, &reachable_refs)
            };
            if !undriven.is_empty() {
                return Err(format!(
                    "undriven output check failed with {} error(s):\n  {}",
                    undriven.len(),
                    undriven.join("\n  ")
                ));
            }
        }

        // Bank/VCCIO compatibility: an io_standard on a port must match its
        // bank's declared rail voltage. Runs whenever bank constraints exist.
        {
            let bank_errors = crate::fpga_power::check_bank_io_compatibility(hir);
            if !bank_errors.is_empty() {
                return Err(format!(
                    "bank/VCCIO compatibility check failed with {} error(s):\n  {}",
                    bank_errors.len(),
                    bank_errors.join("\n  ")
                ));
            }
        }

        // Power-domain checks (spec power-domain subset). Run only when the
        // design declares a supply tree; legacy annotation-only designs are
        // untouched.
        if !hir.power_domain_decls.is_empty() {
            let (ccf_errors, pdc_warnings) = Self::check_power_domains(hir);
            for w in &pdc_warnings {
                eprintln!("PDC warning: {}", w);
            }
            if !ccf_errors.is_empty() {
                return Err(format!(
                    "power-domain dependent-failure check failed with {} error(s):\n  {}",
                    ccf_errors.len(),
                    ccf_errors.join("\n  ")
                ));
            }
        }

        // Normalization: a signal driven by a CONTINUOUS assignment is a
        // wire — its declaration initializer is dead. Keeping both made the
        // behavioral SIR simulator prefer the initial value (output stuck at
        // the init) while gates used the assign, and emitted redundant
        // `logic x = 0; assign x = ...` SV. Exposed by inst dot-access
        // wiring, which assigns onto user signals that carry `= 0` inits.
        for module in &mut mir.modules {
            use std::collections::HashSet;
            let assigned: HashSet<crate::mir::SignalId> = module
                .assignments
                .iter()
                .filter_map(|a| match &a.lhs {
                    crate::mir::LValue::Signal(id) => Some(*id),
                    _ => None,
                })
                .collect();
            for signal in &mut module.signals {
                if signal.initial.is_some() && assigned.contains(&signal.id) {
                    signal.initial = None;
                }
            }
        }

        // Pipeline stages from `#[pipeline(stages = N)]`: added here, before
        // anything reads the design, so every flow sees the same latency
        // Entities get theirs on HIR (`add_pipeline_stages`); what is left
        // here is MIR-only hardware, such as a function synthesised to a module
        for (name, before, after) in crate::pipelining::insert_pipeline_stages(&mut mir)
            .map_err(|e| format!("pipeline stage insertion failed:\n  {e}"))?
        {
            if after == before {
                continue;
            }
            tracing::info!("pipeline: `{name}` latency {before} -> {after} cycles");
            if let Ok(mut passes) = self.hardware_passes.lock() {
                passes.push(HardwarePass::PipelineStages {
                    entity: name,
                    before,
                    after,
                });
            }
        }
        crate::pipelining::check_instance_latencies(&mir)
            .map_err(|e| format!("instance latency check failed:\n  {e}"))?;

        // Step 2: Perform CDC analysis
        let violations = self.perform_cdc_analysis(&mir);

        // Check for critical CDC violations and report them
        if !violations.is_empty() {
            self.report_cdc_violations(&violations);

            // Fail compilation if there are critical violations
            let critical_violations: Vec<_> = violations
                .iter()
                .filter(|v| v.severity == CdcSeverity::Critical)
                .collect();

            if !critical_violations.is_empty() {
                let details: Vec<String> = critical_violations
                    .iter()
                    .map(|v| {
                        let module = v.location.as_deref().unwrap_or("?");
                        format!("[{}] {}", module, v.description)
                    })
                    .collect();
                return Err(format!(
                    "Compilation failed due to {} critical CDC violation(s):\n  {}",
                    critical_violations.len(),
                    details.join("\n  ")
                ));
            }
        }

        // Step 3: Apply SSA conversion
        // This eliminates combinational cycles from mutable variable reassignment (x = f(x))
        // by transforming to unique variables (x_0 = value, x_1 = f(x_0), etc.)
        apply_ssa_conversion(&mut mir);

        // Step 4: Apply optimizations
        self.apply_optimizations(&mut mir);

        // Step 5: Drop generic templates that no real hardware reaches.
        //
        // Monomorphization emits `FpMAC_fp32` carrying the logic and leaves the
        // generic `FpMAC` behind as parameters and ports with no body.
        // Instances point at the specialization, so the template reaches
        // SystemVerilog as `module FpMAC #(parameter F) (...); endmodule` —
        // dead output that reads like a compiler bug.
        //
        // Reachability, not emptiness, is the test. A template body legitimately
        // instantiates other templates: `VecNormalize<T, N>` contains
        // `inst dot = VecDot<T, N>`, whose arguments are its own type parameters
        // and cannot resolve to anything until it is specialized. Dropping only
        // BODILESS templates left those chains standing — VecNormalize was kept
        // because it had an instance, and it kept VecLength, VecDot and VecScale
        // alive behind it, none of them reachable from any hardware.
        //
        // So: every module WITHOUT parameters is real hardware and is a root.
        // A template is kept when some root reaches it through instance edges,
        // and dropped otherwise. Two consequences worth stating:
        //
        //   - A bodiless module with NO parameters is a root by construction and
        //     can never be dropped. That matters: it is not a template, it is
        //     the "ports but no logic" miscompile this project shipped until
        //     7c258b9, and a cleanup pass must never tidy it out of the output.
        //   - A template a root still instantiates stays, whatever its body
        //     looks like, because the alternative is an instance that dangles at
        //     elaboration. If that template is bodiless the design is wrong, and
        //     it stays visible rather than being quietly removed.
        //
        // The exception is a template the design itself declared as a top entity
        // with no specialization anywhere: nothing used it, but removing a
        // module the user wrote by name would be a surprise, so it is kept.
        {
            let is_template: std::collections::HashMap<crate::mir::ModuleId, bool> = mir
                .modules
                .iter()
                .map(|m| (m.id, m.is_template()))
                .collect();
            // Entities preloaded from module HIRs (the stdlib) are library code,
            // not the user's hardware: they are monomorphized wholesale whether
            // or not anything uses them. Such a module is never a root; it is
            // kept only when the user's hardware instantiates it. Without this
            // every design built with a stdlib path emitted ~20 unused stdlib
            // modules into its netlist.
            let matches_entity = |name: &str, entity: &str| {
                name == entity
                    || (name.len() > entity.len()
                        && name.starts_with(entity)
                        && name.as_bytes()[entity.len()] == b'_')
            };
            let main_declared = |m: &crate::mir::Module| {
                hir.main_entity_names
                    .iter()
                    .any(|n| n == &m.name || m.specialization_of.as_deref() == Some(n.as_str()))
            };
            let is_library: std::collections::HashMap<crate::mir::ModuleId, bool> = mir
                .modules
                .iter()
                .map(|m| {
                    let library = !main_declared(m)
                        && external_entity_names.iter().any(|e| {
                            matches_entity(&m.name, e)
                                || m.specialization_of.as_deref() == Some(e.as_str())
                        });
                    (m.id, library)
                })
                .collect();
            let mut reachable: std::collections::HashSet<crate::mir::ModuleId> = mir
                .modules
                .iter()
                .filter(|m| !m.is_template() && !is_library[&m.id])
                .map(|m| m.id)
                .collect();
            let mut queue: std::collections::VecDeque<crate::mir::ModuleId> =
                reachable.iter().copied().collect();
            while let Some(id) = queue.pop_front() {
                let Some(module) = mir.modules.iter().find(|m| m.id == id) else {
                    continue;
                };
                for inst in &module.instances {
                    if reachable.insert(inst.module) {
                        queue.push_back(inst.module);
                    }
                }
            }
            // A sibling named `Base_arg` is the evidence that this template's
            // hardware exists elsewhere under its specialized name.
            let specialized: std::collections::HashSet<String> = mir
                .modules
                .iter()
                .filter_map(|m| m.name.rsplit_once('_').map(|(base, _)| base.to_string()))
                .collect();
            let first = mir.modules.first().map(|m| m.id);
            mir.modules.retain(|m| {
                let library = is_library.get(&m.id).copied().unwrap_or(false);
                if library {
                    if !reachable.contains(&m.id) {
                        trace!("dropping unused library module '{}'", m.name);
                    }
                    return reachable.contains(&m.id);
                }
                if !is_template.get(&m.id).copied().unwrap_or(false) {
                    return true;
                }
                if reachable.contains(&m.id) {
                    return true;
                }
                let declared_here =
                    Some(m.id) == first || hir.main_entity_names.iter().any(|n| n == &m.name);
                if declared_here && !specialized.contains(m.name.as_str()) {
                    return true;
                }
                trace!("dropping unreachable generic template '{}'", m.name);
                false
            });
        }

        // Imported entities are merged into the main HIR, so every module looks
        // like it came from the main file until provenance is applied: a
        // module is the user's when its entity, or the generic entity it
        // specializes, is declared in the main source file.
        if !hir.main_entity_names.is_empty() {
            let declared_here = |name: &str| hir.main_entity_names.iter().any(|n| n == name);
            for module in &mut mir.modules {
                module.is_from_main_source = declared_here(&module.name)
                    || module
                        .specialization_of
                        .as_deref()
                        .is_some_and(declared_here);
            }
        }

        // A timing exception must sit on a register
        crate::path_exceptions::check(&mir)?;

        // Every instance of real hardware must name a module the design
        // has. A backend that meets one that does not can only leave it
        // out, and the logic it stood for is then silently gone (an adder
        // dropped this way left its register fed a constant).
        let present: std::collections::HashSet<crate::mir::ModuleId> =
            mir.modules.iter().map(|m| m.id).collect();
        let missing: Vec<String> = mir
            .modules
            .iter()
            .filter(|m| !m.is_template())
            .flat_map(|m| {
                m.instances
                    .iter()
                    .filter(|inst| !present.contains(&inst.module))
                    .map(move |inst| format!("`{}` in `{}`", inst.name, m.name))
            })
            .collect();
        if !missing.is_empty() {
            return Err(format!(
                "internal error: the module of an instance was removed from the design ({}). \
                 The hardware it stands for would be missing from the output; please report \
                 this.",
                missing.join(", ")
            ));
        }

        Ok(mir)
    }

    /// Compile HIR to MIR (without codegen - that's handled by skalp-codegen crate)
    pub fn compile(&self, hir: &Hir) -> Result<Mir, String> {
        self.compile_to_mir(hir)
    }

    /// Names of modules reachable from the main design's entities.
    ///
    /// Roots are the modules for entities defined in the main source file
    /// (`hir.main_entity_names`); an empty list means provenance is unknown
    /// (e.g. direct-HIR callers like the VHDL frontend) — every module is
    /// treated as a root in that case. Reachability follows instance edges.
    /// Dependent-failure (CCF) + isolation checks over the declared supply
    /// tree (spec power-domain subset).
    ///
    /// - CCF: a `#[safety_mechanism]` entity instantiated in a context whose
    ///   effective power domain shares a supply ancestor with the mechanism's
    ///   own effective domain is NOT supply-independent from the logic it
    ///   monitors — a common-cause failure. Error, downgraded to a warning by
    ///   `#[power_domain(x, allow_shared_supply)]` (the ISO 26262 "justified
    ///   and documented" escape hatch).
    /// - Isolation (coarse, v1): an instantiation edge that crosses power
    ///   domains is flagged as a warning when neither side declares any
    ///   `#[isolation]` strategy. Port-granular checking is future work.
    ///
    /// Effective domain = the entity's own `#[power_domain]` binding, else
    /// inherited from the instantiating context (containment).
    /// Run the power-domain checks over a HIR and return
    /// `(errors, warnings)`. Public so tools and tests can inspect the
    /// findings directly instead of scraping stderr.
    pub fn check_power_domains(hir: &Hir) -> (Vec<String>, Vec<String>) {
        use skalp_frontend::hir::HirPowerDerivation;
        use std::collections::{HashMap, HashSet};

        let mut errors = Vec::new();
        let mut warnings = Vec::new();

        // Supply-tree ancestry (validated acyclic at HIR build; guard anyway)
        let parent_of: HashMap<&str, Option<&str>> = hir
            .power_domain_decls
            .iter()
            .map(|d| {
                let p = match &d.derivation {
                    HirPowerDerivation::External => None,
                    HirPowerDerivation::Regulated { parent, .. }
                    | HirPowerDerivation::Switched { parent, .. } => Some(parent.as_str()),
                };
                (d.name.as_str(), p)
            })
            .collect();
        let ancestors = |name: &str| -> HashSet<String> {
            let mut set = HashSet::new();
            let mut cur = Some(name);
            while let Some(n) = cur {
                if !set.insert(n.to_string()) {
                    break;
                }
                cur = parent_of.get(n).copied().flatten();
            }
            set
        };
        let independent = |a: &str, b: &str| -> bool { ancestors(a).is_disjoint(&ancestors(b)) };

        let entity_by_id: HashMap<_, _> = hir.entities.iter().map(|e| (e.id, e)).collect();
        let impl_of: HashMap<_, _> = hir.implementations.iter().map(|i| (i.entity, i)).collect();
        let has_isolation = |entity_id| -> bool {
            impl_of
                .get(&entity_id)
                .map(|im| {
                    im.signals.iter().any(|s| {
                        s.power_config
                            .as_ref()
                            .is_some_and(|pc| pc.isolation.is_some())
                    })
                })
                .unwrap_or(false)
        };

        // A domain is DE-ENERGIZABLE if it (or any supply ancestor) declares an
        // `off` state — a state with no voltage — or is reached through a power
        // switch. Isolation is only needed when the SOURCE of a net can be off
        // while its SINK is still up; a net from an always-on rail into a
        // gated one needs no isolation cell (there is nothing to clamp).
        let decl_by_name: HashMap<&str, &skalp_frontend::hir::HirPowerDomainDecl> = hir
            .power_domain_decls
            .iter()
            .map(|d| (d.name.as_str(), d))
            .collect();
        let can_power_off = |name: &str| -> bool {
            ancestors(name).iter().any(|a| {
                decl_by_name.get(a.as_str()).is_some_and(|d| {
                    matches!(d.derivation, HirPowerDerivation::Switched { .. })
                        || d.states.iter().any(|st| st.voltage_mv.is_none())
                })
            })
        };
        // Operating voltage of a domain = the voltage of its highest declared
        // powered state. None when the domain declares no voltages (an
        // undeclared external rail); level shifting is then unknown, not absent.
        let operating_mv = |name: &str| -> Option<u32> {
            decl_by_name
                .get(name)
                .and_then(|d| d.states.iter().filter_map(|st| st.voltage_mv).max())
        };
        // With a declared PST, isolation is required only if some declared
        // system state actually has the source off while the sink is on.
        // Without one, fall back to the conservative ancestry rule.
        let needs_isolation = |src: &str, sink: &str| -> bool {
            if src == sink {
                return false;
            }
            match &hir.power_states_decl {
                Some(pst) => pst.states.iter().any(|sys| {
                    let s = |d: &str| {
                        sys.assignments
                            .iter()
                            .find(|(dd, _)| dd == d)
                            .map(|(_, st)| st.as_str())
                    };
                    s(src) == Some("off") && s(sink).is_some_and(|st| st != "off")
                }),
                None => can_power_off(src),
            }
        };

        // Roots: entities nothing instantiates (covers main entities).
        let instantiated: HashSet<_> = hir
            .implementations
            .iter()
            .flat_map(|i| i.instances.iter().map(|inst| inst.entity))
            .collect();

        // Control-cone checks for switched domains (spec §18): resolve the
        // on_when/ack_on path's FIRST segment against the hierarchy root —
        // an instance name (its entity's effective domain) or a root-local
        // signal (the root's own domain).
        //
        // - No-self-power (ERROR): the control/ack driver must not live in
        //   the switched domain or any of its descendants — a domain cannot
        //   switch its own supply back on.
        // - Controller liveness (WARNING, simplified): the controller should
        //   be always-on. A controller in a domain that is itself switched
        //   or declares an `off` state may be down exactly when the target
        //   needs switching. Full PST-liveness (per-state analysis) is
        //   future work.
        {
            let descendants_of = |root_name: &str| -> HashSet<String> {
                // Domains whose ancestor chain contains root_name
                hir.power_domain_decls
                    .iter()
                    .filter(|d| ancestors(&d.name).contains(root_name))
                    .map(|d| d.name.clone())
                    .collect()
            };
            let domain_can_power_off = |name: &str| -> bool {
                hir.power_domain_decls.iter().any(|d| {
                    d.name == name
                        && (matches!(d.derivation, HirPowerDerivation::Switched { .. })
                            || d.states.iter().any(|s| s.voltage_mv.is_none()))
                })
            };

            // Hierarchy root: prefer a declared main entity nothing instantiates.
            let root_entity = {
                let uninstantiated: Vec<_> = hir
                    .entities
                    .iter()
                    .filter(|e| {
                        !hir.implementations
                            .iter()
                            .flat_map(|i| i.instances.iter())
                            .any(|inst| inst.entity == e.id)
                    })
                    .collect();
                hir.main_entity_names
                    .iter()
                    .find_map(|n| uninstantiated.iter().find(|e| &e.name == n))
                    .copied()
                    .or_else(|| uninstantiated.first().copied())
            };

            // Resolve a control path's driving DOMAIN at the root. See
            // `resolve_ctrl_domain_at_root` — shared with the retention
            // control-cone check below so both cannot drift apart.
            let resolve_ctrl_domain = |ctrl: &HirPowerCtrl| -> Option<String> {
                Self::resolve_ctrl_domain_at_root(hir, ctrl)
            };

            for decl in &hir.power_domain_decls {
                let HirPowerDerivation::Switched {
                    on_when, ack_on, ..
                } = &decl.derivation
                else {
                    continue;
                };
                let forbidden = descendants_of(&decl.name);
                for (what, ctrl) in [("on_when", on_when), ("ack_on", ack_on)] {
                    let Some(ctrl) = ctrl else { continue };
                    let path_str = format!(
                        "{}{}",
                        if ctrl.inverted { "!" } else { "" },
                        ctrl.path.join(".")
                    );
                    match resolve_ctrl_domain(ctrl) {
                        Some(ctrl_domain) => {
                            if forbidden.contains(&ctrl_domain) {
                                errors.push(format!(
                                    "power_domain `{}`: {} control `{}` is driven from domain `{}`, which is `{}` itself or a descendant — a domain cannot switch its own supply (no-self-power)",
                                    decl.name, what, path_str, ctrl_domain, decl.name
                                ));
                            } else if let Some(pst) = &hir.power_states_decl {
                                let ctrl_state_in = |sys_name: &str| -> Option<String> {
                                    pst.states
                                        .iter()
                                        .find(|s| s.name == sys_name)
                                        .and_then(|sys| {
                                            sys.assignments
                                                .iter()
                                                .find(|(d, _)| d == &ctrl_domain)
                                                .map(|(_, st)| st.clone())
                                        })
                                };
                                let target_state_in = |sys_name: &str| -> Option<String> {
                                    pst.states
                                        .iter()
                                        .find(|s| s.name == sys_name)
                                        .and_then(|sys| {
                                            sys.assignments
                                                .iter()
                                                .find(|(d, _)| d == &decl.name)
                                                .map(|(_, st)| st.clone())
                                        })
                                };
                                if pst.transitions.is_empty() {
                                    // No transition graph: conservative rule —
                                    // the controller must be `on` in EVERY
                                    // declared system state.
                                    for sys in &pst.states {
                                        if let Some(st) = ctrl_state_in(&sys.name) {
                                            if st != "on" {
                                                errors.push(format!(
                                                    "power_domain `{}`: {} control `{}` is driven from domain `{}`, which is `{}` in system power state `{}` — the controller must be on in every declared state (PST-liveness; declare `transitions` for per-edge analysis)",
                                                    decl.name, what, path_str, ctrl_domain, st, sys.name
                                                ));
                                            }
                                        }
                                    }
                                } else {
                                    // Per-edge: the controller must be `on` at
                                    // BOTH endpoints of every transition where
                                    // the TARGET domain's state changes.
                                    for (from, to) in &pst.transitions {
                                        let changes =
                                            match (target_state_in(from), target_state_in(to)) {
                                                (Some(a), Some(b)) => a != b,
                                                _ => false,
                                            };
                                        if !changes {
                                            continue;
                                        }
                                        for endpoint in [from, to] {
                                            if let Some(st) = ctrl_state_in(endpoint) {
                                                if st != "on" {
                                                    errors.push(format!(
                                                        "power_domain `{}`: transition `{} -> {}` switches it, but its {} controller domain `{}` is `{}` in state `{}` — the controller must be on at both endpoints of a switching transition (PST-liveness)",
                                                        decl.name, from, to, what, ctrl_domain, st, endpoint
                                                    ));
                                                }
                                            }
                                        }
                                    }
                                }
                            } else if domain_can_power_off(&ctrl_domain) {
                                warnings.push(format!(
                                    "power_domain `{}`: {} control `{}` is driven from domain `{}`, which can itself power off — the controller may be down when `{}` needs switching; drive switch controls from an always-on domain",
                                    decl.name, what, path_str, ctrl_domain, decl.name
                                ));
                            }
                        }
                        None => {
                            warnings.push(format!(
                                "power_domain `{}`: {} control `{}` does not resolve to an instance or signal of the top entity — the control cone cannot be checked",
                                decl.name, what, path_str
                            ));
                        }
                    }
                }
            }
        }

        // Power state table checks (spec §18): with a declared PST,
        // - Ancestry legality (ERROR): in every system state, a domain that
        //   is powered (any state but `off`) must not have a supply ancestor
        //   assigned `off` — a rail cannot be up while its source is down.
        // - Full PST-liveness (ERROR, replaces the simplified warning): a
        //   switched domain's resolved controller domain must be `on` in
        //   every declared system state (a switch may need to operate
        //   entering or leaving any state; no transition graph is modeled,
        //   so the conservative rule applies).
        if let Some(pst) = &hir.power_states_decl {
            // With a transition graph declared, warn about isolated states —
            // a system state no transition enters or leaves is unreachable
            // (or the graph is incomplete).
            if !pst.transitions.is_empty() {
                for sys in &pst.states {
                    let touched = pst
                        .transitions
                        .iter()
                        .any(|(f, t)| f == &sys.name || t == &sys.name);
                    if !touched {
                        warnings.push(format!(
                            "system power state `{}` appears in no transition — unreachable, or the transition graph is incomplete",
                            sys.name
                        ));
                    }
                }
            }
            let state_of =
                |sys: &skalp_frontend::hir::HirSystemPowerState, domain: &str| -> Option<String> {
                    sys.assignments
                        .iter()
                        .find(|(d, _)| d == domain)
                        .map(|(_, s)| s.clone())
                };
            for sys in &pst.states {
                for (domain, state) in &sys.assignments {
                    if state == "off" {
                        continue;
                    }
                    // Every ancestor with a PST assignment must not be off
                    for anc in ancestors(domain) {
                        if &anc == domain {
                            continue;
                        }
                        if state_of(sys, &anc).as_deref() == Some("off") {
                            errors.push(format!(
                                "system power state `{}`: domain `{}` is `{}` while its supply ancestor `{}` is `off` — a rail cannot be up while its source is down",
                                sys.name, domain, state, anc
                            ));
                        }
                    }
                }
            }
        }

        // Top-down containment walk; per-instance-edge checks.
        let mut stack: Vec<(skalp_frontend::hir::EntityId, Option<String>, Vec<&str>)> = hir
            .entities
            .iter()
            .filter(|e| !instantiated.contains(&e.id))
            .map(|e| {
                (
                    e.id,
                    e.power_domain_config
                        .as_ref()
                        .map(|c| c.domain_name.clone()),
                    vec![e.name.as_str()],
                )
            })
            .collect();
        let mut warned_edges: HashSet<(String, String)> = HashSet::new();

        while let Some((eid, eff, path)) = stack.pop() {
            if path.len() > 64 {
                continue; // recursion guard
            }
            let Some(implementation) = impl_of.get(&eid) else {
                continue;
            };
            for inst in &implementation.instances {
                let Some(child) = entity_by_id.get(&inst.entity) else {
                    continue;
                };
                let child_cfg = child.power_domain_config.as_ref();
                let child_eff = child_cfg
                    .map(|c| c.domain_name.clone())
                    .or_else(|| eff.clone());

                // CCF: safety mechanism vs the domain of the context it lives in
                if child.safety_mechanism_config.is_some() {
                    if let (Some(mech_domain), Some(ctx_domain)) = (&child_eff, &eff) {
                        if !independent(mech_domain, ctx_domain) {
                            let allow = child_cfg.map(|c| c.allow_shared_supply).unwrap_or(false);
                            let msg = format!(
                                "safety mechanism `{}` (instance `{}` in `{}`) is in power domain `{}`, which shares a supply ancestor with its context's domain `{}` — not supply-independent from the logic it monitors (common-cause failure)",
                                child.name,
                                inst.name,
                                path.join("."),
                                mech_domain,
                                ctx_domain
                            );
                            if allow {
                                warnings.push(format!("{} [downgraded: allow_shared_supply]", msg));
                            } else {
                                errors.push(format!(
                                    "{} — bind it to an independent supply, or justify with #[power_domain({}, allow_shared_supply)]",
                                    msg, mech_domain
                                ));
                            }
                        }
                    }
                }

                // Port-granular crossing analysis (spec §18.11). Every port of
                // a child bound to a different domain crosses the boundary; the
                // direction decides which domain is the SOURCE, and the source
                // is what determines whether an isolation cell is required.
                // Level shifting is inferred from the declared state voltages
                // and needs no annotation at all.
                if let (Some(cd), Some(pd)) = (&child_eff, &eff) {
                    if cd != pd {
                        // An `#[isolation]` signal declares a strategy for THAT
                        // signal. It says nothing about the entity's other
                        // ports, so it must not blanket-suppress them — that
                        // would defeat the per-port analysis. A signal whose
                        // name matches the port (the `timeout_q` -> `timeout`
                        // idiom) still counts as covering it.
                        let covered_by_signal = |name: &str| -> bool {
                            impl_of.get(&child.id).into_iter().any(|im| {
                                im.signals.iter().any(|sig| {
                                    sig.power_config
                                        .as_ref()
                                        .is_some_and(|pc| pc.isolation.is_some())
                                        && (sig.name == name
                                            || sig.name.trim_end_matches("_q") == name)
                                })
                            })
                        };
                        for port in &child.ports {
                            // source -> sink across this port
                            let (src, sink) = match port.direction {
                                HirPortDirection::Output => (cd.as_str(), pd.as_str()),
                                HirPortDirection::Input => (pd.as_str(), cd.as_str()),
                                // Bidirectional: either end can drive, so it
                                // needs isolation if EITHER side can go down.
                                HirPortDirection::Bidirectional | HirPortDirection::Protocol => {
                                    (cd.as_str(), pd.as_str())
                                }
                            };
                            let bidir = matches!(
                                port.direction,
                                HirPortDirection::Bidirectional | HirPortDirection::Protocol
                            );

                            if (needs_isolation(src, sink) || (bidir && needs_isolation(sink, src)))
                                && port.isolation_config.is_none()
                                && !covered_by_signal(&port.name)
                                && warned_edges.insert((
                                    format!("iso:{}:{}", path.join("."), inst.name),
                                    port.name.clone(),
                                ))
                            {
                                warnings.push(format!(
                                    "port `{}.{}` crosses from power domain `{}` (which can be off) into `{}` (which can be on) with no #[isolation] strategy — an un-clamped net from a de-energized domain floats",
                                    inst.name, port.name, src, sink
                                ));
                            }

                            // Level-shifter inference from declared voltages.
                            // A domain that declares no voltage yields None:
                            // the requirement is UNKNOWN, not absent.
                            match (operating_mv(src), operating_mv(sink)) {
                                (Some(sv), Some(kv))
                                    if sv != kv
                                        && warned_edges.insert((
                                            format!("ls:{}:{}", path.join("."), inst.name),
                                            port.name.clone(),
                                        )) =>
                                {
                                    warnings.push(format!(
                                            "port `{}.{}` needs a level shifter ({}): `{}` operates at {}.{:02} V, `{}` at {}.{:02} V",
                                            inst.name,
                                            port.name,
                                            if kv > sv { "up" } else { "down" },
                                            src,
                                            sv / 1000,
                                            (sv % 1000) / 10,
                                            sink,
                                            kv / 1000,
                                            (kv % 1000) / 10,
                                        ));
                                }
                                _ => {}
                            }
                        }
                    }
                }

                let mut child_path = path.clone();
                child_path.push(child.name.as_str());
                stack.push((child.id, child_eff, child_path));
            }
        }

        // Isolation-enable liveness (spec §18.11): a clamp is useless if the
        // signal that asserts it dies with the domain being clamped. This is
        // the first checkable piece of transition sequencing — the enable must
        // be controllable exactly when the clamp is needed.
        {
            for entity in &hir.entities {
                let Some(src) = entity
                    .power_domain_config
                    .as_ref()
                    .map(|c| c.domain_name.clone())
                else {
                    continue;
                };
                if !can_power_off(&src) {
                    continue; // nothing to clamp
                }
                let enables = entity
                    .ports
                    .iter()
                    .filter_map(|p| {
                        p.isolation_config
                            .as_ref()
                            .and_then(|c| c.enable_signal.clone())
                            .map(|e| (p.name.clone(), e))
                    })
                    .chain(impl_of.get(&entity.id).into_iter().flat_map(|im| {
                        im.signals.iter().filter_map(|sig| {
                            sig.power_config
                                .as_ref()
                                .and_then(|pc| pc.isolation.as_ref())
                                .and_then(|c| c.enable_signal.clone())
                                .map(|e| (sig.name.clone(), e))
                        })
                    }));

                for (elem, enable) in enables {
                    // A bare name that matches a signal or port of THIS
                    // entity is local to it, so it lives in the entity's own
                    // domain. Root-relative resolution would otherwise report
                    // the top-level domain and miss the very case that
                    // matters: a clamp enabled from inside what it clamps.
                    let local = !enable.contains('.')
                        && (entity.ports.iter().any(|p| p.name == enable)
                            || impl_of
                                .get(&entity.id)
                                .is_some_and(|im| im.signals.iter().any(|sig| sig.name == enable)));
                    let enable_domain = if local {
                        src.clone()
                    } else {
                        let ctrl = HirPowerCtrl {
                            path: enable.split('.').map(|s| s.to_string()).collect(),
                            inverted: false,
                        };
                        match Self::resolve_ctrl_domain_at_root(hir, &ctrl) {
                            Some(d) => d,
                            None => continue,
                        }
                    };
                    if ancestors(&enable_domain).contains(&src) {
                        errors.push(format!(
                            "isolation on `{}.{}`: enable `{}` is driven from `{}`, which is inside `{}` — the clamp control dies with the domain it is meant to clamp",
                            entity.name, elem, enable, enable_domain, src
                        ));
                        continue;
                    }
                    // With a PST, the enable's domain must be up in every
                    // declared state where the clamped domain is off.
                    if let Some(pst) = &hir.power_states_decl {
                        for sys in &pst.states {
                            let state_of = |d: &str| {
                                sys.assignments
                                    .iter()
                                    .find(|(dd, _)| dd == d)
                                    .map(|(_, st)| st.as_str())
                            };
                            if state_of(&src) == Some("off")
                                && state_of(&enable_domain) == Some("off")
                            {
                                errors.push(format!(
                                    "system power state `{}`: `{}` is off and its isolation enable `{}` (domain `{}`) is off too — nothing can assert the clamp on `{}.{}`",
                                    sys.name, src, enable, enable_domain, entity.name, elem
                                ));
                            }
                        }
                    }
                }
            }
        }

        // Retention checks (spec §18.12).
        {
            // Effective domain(s) per entity: an entity instantiated in two
            // contexts can land in two domains, so this is a set.
            let mut entity_domains: HashMap<skalp_frontend::hir::EntityId, HashSet<String>> =
                HashMap::new();
            let mut rstack: Vec<(skalp_frontend::hir::EntityId, Option<String>, usize)> = hir
                .entities
                .iter()
                .filter(|e| !instantiated.contains(&e.id))
                .map(|e| {
                    (
                        e.id,
                        e.power_domain_config
                            .as_ref()
                            .map(|c| c.domain_name.clone()),
                        0usize,
                    )
                })
                .collect();
            for (eid, dom, _) in &rstack {
                if let Some(d) = dom {
                    entity_domains.entry(*eid).or_default().insert(d.clone());
                }
            }
            while let Some((eid, eff, depth)) = rstack.pop() {
                if depth > 64 {
                    continue;
                }
                let Some(imp) = impl_of.get(&eid) else {
                    continue;
                };
                for inst in &imp.instances {
                    let Some(child) = entity_by_id.get(&inst.entity) else {
                        continue;
                    };
                    let child_eff = child
                        .power_domain_config
                        .as_ref()
                        .map(|c| c.domain_name.clone())
                        .or_else(|| eff.clone());
                    if let Some(d) = &child_eff {
                        entity_domains
                            .entry(child.id)
                            .or_default()
                            .insert(d.clone());
                    }
                    rstack.push((child.id, child_eff, depth + 1));
                }
            }

            // Retained elements per domain, and their declared save/restore.
            let mut retained: HashMap<String, Vec<String>> = HashMap::new();
            let mut controls: Vec<(String, String, &str)> = Vec::new(); // (domain, signal, what)
            for entity in &hir.entities {
                let Some(domains) = entity_domains.get(&entity.id) else {
                    continue;
                };
                let mut hits: Vec<(String, &skalp_frontend::hir::RetentionConfig)> = Vec::new();
                for port in &entity.ports {
                    if let Some(rc) = &port.retention_config {
                        hits.push((format!("{}.{}", entity.name, port.name), rc));
                    }
                }
                if let Some(im) = impl_of.get(&entity.id) {
                    for sig in &im.signals {
                        if let Some(rc) = sig
                            .power_config
                            .as_ref()
                            .and_then(|pc| pc.retention.as_ref())
                        {
                            hits.push((format!("{}.{}", entity.name, sig.name), rc));
                        }
                    }
                }
                for (elem, rc) in hits {
                    for d in domains {
                        retained.entry(d.clone()).or_default().push(elem.clone());
                        for (what, sig) in [
                            ("save", rc.save_signal.as_ref()),
                            ("restore", rc.restore_signal.as_ref()),
                        ] {
                            if let Some(sig) = sig {
                                controls.push((d.clone(), sig.clone(), what));
                            }
                        }
                    }
                }
            }

            // 1. Retention in a domain that can never be de-energized buys
            //    nothing — retention cells cost area and leakage.
            for (domain, elems) in &retained {
                if !can_power_off(domain) {
                    warnings.push(format!(
                        "`{}` is #[retention]-annotated in power domain `{}`, which never powers off — retention cells cost area and leakage but preserve nothing here",
                        elems.first().cloned().unwrap_or_default(),
                        domain
                    ));
                }
            }

            // 2. A declared reduced-voltage (retention) state that nothing
            //    uses: the state table promises retention the design does not
            //    implement.
            for decl in &hir.power_domain_decls {
                let volts: Vec<u32> = decl.states.iter().filter_map(|s| s.voltage_mv).collect();
                let Some(&top) = volts.iter().max() else {
                    continue;
                };
                let has_reduced = volts.iter().any(|v| *v < top);
                if has_reduced && !retained.contains_key(&decl.name) {
                    warnings.push(format!(
                        "power domain `{}` declares a reduced-voltage state but no element in it is #[retention]-annotated — the state table promises state retention the design does not implement",
                        decl.name
                    ));
                }
            }

            // 3. Retention save/restore control must survive the power-down it
            //    sequences — the same argument as switch controls.
            for (domain, signal, what) in &controls {
                let ctrl = HirPowerCtrl {
                    path: signal.split('.').map(|s| s.to_string()).collect(),
                    inverted: false,
                };
                if let Some(ctrl_domain) = Self::resolve_ctrl_domain_at_root(hir, &ctrl) {
                    let inside = ancestors(&ctrl_domain).contains(domain);
                    if can_power_off(&ctrl_domain) && inside {
                        errors.push(format!(
                            "power domain `{}`: retention {} control `{}` is driven from `{}`, which is inside the domain being retained — the control dies with the state it is meant to preserve",
                            domain, what, signal, ctrl_domain
                        ));
                    } else if can_power_off(&ctrl_domain) {
                        warnings.push(format!(
                            "power domain `{}`: retention {} control `{}` is driven from domain `{}`, which can itself power off — drive retention controls from an always-on domain",
                            domain, what, signal, ctrl_domain
                        ));
                    }
                }
            }
        }

        (errors, warnings)
    }

    /// Resolve a power-control path to the DOMAIN that drives it, walking
    /// from the hierarchy root through as many leading segments as name
    /// instances (deep paths like `soc.pmu.gpu_sleep`) with containment
    /// inheritance at each hop. Resolution stops at the first segment that
    /// is not an instance — the remainder is a signal/port of the entity
    /// reached so far.
    fn resolve_ctrl_domain_at_root(hir: &Hir, ctrl: &HirPowerCtrl) -> Option<String> {
        let uninstantiated: Vec<_> = hir
            .entities
            .iter()
            .filter(|e| {
                !hir.implementations
                    .iter()
                    .flat_map(|i| i.instances.iter())
                    .any(|inst| inst.entity == e.id)
            })
            .collect();
        let root = hir
            .main_entity_names
            .iter()
            .find_map(|n| uninstantiated.iter().find(|e| &e.name == n))
            .copied()
            .or_else(|| uninstantiated.first().copied())?;

        let mut entity = root;
        let mut eff_domain = root
            .power_domain_config
            .as_ref()
            .map(|c| c.domain_name.clone());
        for (hops, segment) in ctrl.path.iter().enumerate() {
            if hops > 64 {
                break;
            }
            let Some(imp) = hir.implementations.iter().find(|i| i.entity == entity.id) else {
                break;
            };
            let Some(inst) = imp.instances.iter().find(|i| &i.name == segment) else {
                break; // remainder is a signal/port of `entity`
            };
            let Some(child) = hir.entities.iter().find(|e| e.id == inst.entity) else {
                break;
            };
            eff_domain = child
                .power_domain_config
                .as_ref()
                .map(|c| c.domain_name.clone())
                .or(eff_domain);
            entity = child;
        }
        eff_domain
    }

    fn reachable_module_names(
        mir: &Mir,
        hir: &Hir,
        external_entity_names: &std::collections::HashSet<String>,
    ) -> std::collections::HashSet<String> {
        use std::collections::{HashSet, VecDeque};
        let is_external = |name: &str| {
            external_entity_names.iter().any(|n| {
                n == name
                    || (name.len() > n.len()
                        && name.starts_with(n.as_str())
                        && name.as_bytes()[n.len()] == b'_')
            })
        };
        let mut reachable: HashSet<crate::mir::ModuleId> = if hir.main_entity_names.is_empty() {
            // No declared mains: every module is a root — EXCEPT entities that
            // came from module HIRs (stdlib preload), which are only reachable
            // through an actual instantiation edge from user hardware.
            mir.modules
                .iter()
                .filter(|m| !is_external(&m.name))
                .map(|m| m.id)
                .collect()
        } else {
            mir.modules
                .iter()
                .filter(|m| {
                    hir.main_entity_names.iter().any(|n| {
                        // Exact match, or a monomorphized specialization of a
                        // main entity (e.g. "TmrCounter_8" for generic entity
                        // "TmrCounter"). Specialized top modules are not
                        // instantiated by anything, so they must be roots.
                        n == &m.name
                            || (m.name.len() > n.len()
                                && m.name.starts_with(n.as_str())
                                && m.name.as_bytes()[n.len()] == b'_')
                    })
                })
                .map(|m| m.id)
                .collect()
        };
        let mut queue: VecDeque<crate::mir::ModuleId> = reachable.iter().copied().collect();
        while let Some(mid) = queue.pop_front() {
            if let Some(module) = mir.modules.iter().find(|m| m.id == mid) {
                for inst in &module.instances {
                    if reachable.insert(inst.module) {
                        queue.push_back(inst.module);
                    }
                }
            }
        }
        mir.modules
            .iter()
            .filter(|m| reachable.contains(&m.id))
            .map(|m| m.name.clone())
            .collect()
    }

    /// Lower `hir` to MIR: the transform, re-run with the generic
    /// specializations it asks for until none are missing (bounded).
    /// Returns the MIR, the conversion errors, and the (entity, type) pairs
    /// whose operators were lowered through the type's operator traits.
    #[allow(clippy::type_complexity)]
    fn lower(
        hir: &Hir,
        module_hirs: &IndexMap<PathBuf, Hir>,
    ) -> (Mir, Vec<(String, String)>, Vec<(Option<String>, String)>) {
        let (mut mir, mut conversion_errors, mut pending, mut trait_operators) =
            Self::run_transform(hir, module_hirs);
        let mut augmented: Option<Hir> = None;
        for _round in 0..8 {
            if pending.is_empty() {
                break;
            }
            let mut base: Hir = augmented.take().unwrap_or_else(|| hir.clone());
            if !Self::apply_pending_specializations(&mut base, &pending, module_hirs) {
                break;
            }
            let (m, ce, p, t) = Self::run_transform(&base, module_hirs);
            mir = m;
            conversion_errors = ce;
            pending = p;
            trait_operators = t;
            augmented = Some(base);
        }
        (mir, conversion_errors, trait_operators)
    }

    /// One HIR→MIR transform pass, returning owned results so the transformer
    /// (and its borrow of the HIR) does not outlive the call.
    #[allow(clippy::type_complexity)]
    fn run_transform(
        hir: &Hir,
        module_hirs: &IndexMap<PathBuf, Hir>,
    ) -> (
        Mir,
        Vec<(String, String)>,
        IndexMap<
            String,
            (
                String,
                Vec<(String, skalp_frontend::const_eval::ConstValue)>,
            ),
        >,
        Vec<(Option<String>, String)>,
    ) {
        let mut transformer = HirToMir::new_with_modules(module_hirs);
        let mir = transformer.transform(hir);
        let conversion_errors = transformer.conversion_errors().to_vec();
        let pending = transformer.pending_entity_specializations();
        let trait_operators = transformer.trait_operators().iter().cloned().collect();
        (mir, conversion_errors, pending, trait_operators)
    }

    /// Specialize the pending generic entities at HIR level and append the
    /// specializations to `base`. Returns true if at least one specialization
    /// was added (i.e. re-running the transform can make progress).
    ///
    /// The generic entity + implementation are looked up in `base` first, then
    /// in each module HIR (entity and impl must come from the SAME Hir — ids
    /// collide across HIRs). The specialized entity keeps the exact name the
    /// instantiation site constructed, so the re-run finds it by name.
    fn apply_pending_specializations(
        base: &mut Hir,
        pending: &PendingSpecializations,
        module_hirs: &IndexMap<PathBuf, Hir>,
    ) -> bool {
        use skalp_frontend::monomorphization::{Instantiation, MonomorphizationEngine};

        let mut next_entity_id = base
            .entities
            .iter()
            .map(|e| e.id.0)
            .chain(
                module_hirs
                    .values()
                    .flat_map(|h| h.entities.iter().map(|e| e.id.0)),
            )
            .max()
            .unwrap_or(0)
            + 1;
        let mut next_port_id: u32 = base
            .entities
            .iter()
            .flat_map(|e| e.ports.iter())
            .map(|p| p.id.0)
            .chain(
                module_hirs
                    .values()
                    .flat_map(|h| h.entities.iter().flat_map(|e| e.ports.iter()))
                    .map(|p| p.id.0),
            )
            .max()
            .unwrap_or(0)
            + 1;

        let mut engine = MonomorphizationEngine::new();
        let mut added = false;

        // An `EntityId` is only meaningful inside the Hir that minted it: the
        // main file and every preloaded stdlib module HIR each number their
        // entities from 0. Copying a generic implementation out of a module HIR
        // into `base` therefore carries ids that mean something else here —
        // measured, `inst adder = FpAdd<F>` inside the monomorphized
        // `FpSub_fp32` kept FpAdd's id in the fp module HIR, EntityId(0), which
        // resolves in `base` to whatever entity happens to be numbered 0: the
        // user's own top-level entity.
        //
        // So ids are translated at the boundary, by name, exactly as
        // `merge_import_into_hir` already does on the frontend's import path.
        // A child that names a generic is redirected to that generic's
        // specialization, queueing it when it does not exist yet — which is why
        // this is a worklist and not a plain loop: `FpSub_fp32` pulls in
        // `FpAdd_fp32`, and its id has to be known before its parent's instance
        // can point at it.
        let mut planned: IndexMap<String, skalp_frontend::hir::EntityId> = base
            .entities
            .iter()
            .map(|e| (e.name.clone(), e.id))
            .collect();
        let mut queue: std::collections::VecDeque<SpecializationRequest> =
            std::collections::VecDeque::new();
        let enqueue = |name: String,
                       generic: String,
                       args: Vec<(String, ConstValue)>,
                       planned: &mut IndexMap<String, skalp_frontend::hir::EntityId>,
                       next_id: &mut u32,
                       queue: &mut std::collections::VecDeque<_>|
         -> skalp_frontend::hir::EntityId {
            if let Some(&id) = planned.get(&name) {
                return id;
            }
            let id = skalp_frontend::hir::EntityId(*next_id);
            *next_id += 1;
            planned.insert(name.clone(), id);
            queue.push_back((name, generic, args));
            id
        };

        for (specialized_name, (generic_name, const_args)) in pending {
            enqueue(
                specialized_name.clone(),
                generic_name.clone(),
                const_args.clone(),
                &mut planned,
                &mut next_entity_id,
                &mut queue,
            );
        }

        while let Some((specialized_name, generic_name, const_args)) = queue.pop_front() {
            if base.entities.iter().any(|e| e.name == specialized_name) {
                continue;
            }
            let Some(&spec_entity_id) = planned.get(&specialized_name) else {
                continue;
            };
            // Find the generic entity and its implementation from the same HIR.
            // Capture that HIR's entity names too: they are the only way to say
            // what an instance inside the specialized body actually refers to.
            let found = std::iter::once(&*base)
                .chain(module_hirs.values())
                .find_map(|h| {
                    let e = h.entities.iter().find(|e| e.name == generic_name)?;
                    let i = h.implementations.iter().find(|i| i.entity == e.id).cloned();
                    let names: IndexMap<skalp_frontend::hir::EntityId, (String, Vec<String>)> = h
                        .entities
                        .iter()
                        .map(|e| {
                            (
                                e.id,
                                (
                                    e.name.clone(),
                                    e.generics.iter().map(|g| g.name.clone()).collect(),
                                ),
                            )
                        })
                        .collect();
                    Some((e.clone(), i, names))
                });
            let Some((generic_entity, generic_impl, src_entity_names)) = found else {
                continue;
            };

            let instantiation = Instantiation {
                entity_name: generic_entity.name.clone(),
                entity_id: generic_entity.id,
                type_args: IndexMap::new(),
                const_args: const_args.iter().cloned().collect(),
                intent_args: IndexMap::new(),
            };

            let (mut spec_entity, port_id_map) = engine.specialize_entity(
                &generic_entity,
                &instantiation,
                spec_entity_id,
                &mut next_port_id,
            );
            // Keep the exact name the instantiation site will look up — the
            // engine's mangling sorts params alphabetically, which can differ
            // from declaration order for multi-parameter entities.
            spec_entity.name = specialized_name.clone();

            let spec_impl = generic_impl.map(|gi| {
                let mut si = engine.specialize_implementation(
                    &gi,
                    &spec_entity,
                    &instantiation,
                    &port_id_map,
                );
                si.entity = spec_entity.id;
                si
            });

            base.entities.push(spec_entity);
            if let Some(mut si) = spec_impl {
                for instance in &mut si.instances {
                    let Some((child_name, child_generics)) =
                        src_entity_names.get(&instance.entity).cloned()
                    else {
                        // Not from the source HIR's id space — already a `base`
                        // id (the generic came from `base` itself). Leave it.
                        continue;
                    };

                    // A child naming a generic resolves to that generic's
                    // specialization, which is what the rest of the pipeline
                    // looks up. The const args come from the instance's own
                    // generic arguments, already substituted with this
                    // instantiation's bindings by specialize_implementation.
                    let mut evaluator = ConstEvaluator::new();
                    evaluator.bind_all(const_args.iter().cloned().collect());
                    let mut child_args: Vec<(String, ConstValue)> = Vec::new();
                    for (param, arg) in child_generics.iter().zip(instance.generic_args.iter()) {
                        match evaluator.eval(arg) {
                            Ok(v) => child_args.push((param.clone(), v)),
                            Err(_) => break,
                        }
                    }

                    if child_args.len() == child_generics.len() && !child_args.is_empty() {
                        let mut parts = vec![child_name.clone()];
                        for (_, v) in &child_args {
                            parts.push(crate::hir_to_mir::specialized_name_suffix(v));
                        }
                        instance.entity = enqueue(
                            parts.join("_"),
                            child_name,
                            child_args,
                            &mut planned,
                            &mut next_entity_id,
                            &mut queue,
                        );
                        // The specialization takes no generic arguments
                        instance.generic_args.clear();
                        instance.named_generic_args.clear();
                    } else if let Some(&id) = planned.get(&child_name) {
                        // Non-generic child that `base` already knows by name.
                        instance.entity = id;
                    } else if child_generics.is_empty() {
                        // A non-generic child only the source module has
                        // (`CordicSqrt` under `FpSqrt`): copied into `base`
                        // like a specialization with no arguments, so the
                        // design holds every entity it instantiates
                        instance.entity = enqueue(
                            child_name.clone(),
                            child_name,
                            Vec::new(),
                            &mut planned,
                            &mut next_entity_id,
                            &mut queue,
                        );
                    }
                    // Otherwise the id stays as-is and the mis-resolution guard
                    // in hir_to_mir reports it rather than wiring the wrong
                    // module in silently.
                }
                base.implementations.push(si);
            }
            added = true;
        }
        added
    }

    /// Apply optimization passes based on optimization level
    fn apply_optimizations(&self, mir: &mut Mir) {
        match self.opt_level {
            OptimizationLevel::None => {}
            OptimizationLevel::Basic => {
                // Apply dead code elimination
                self.apply_pass(mir, &mut DeadCodeElimination::new());
            }
            OptimizationLevel::Full => {
                // Apply all optimizations in order
                self.apply_pass(mir, &mut ConstantFolding::new());
                self.apply_pass(mir, &mut DeadCodeElimination::new());
            }
        }
    }

    /// Apply a single optimization pass
    fn apply_pass(&self, mir: &mut Mir, pass: &mut dyn OptimizationPass) {
        pass.apply(mir);
    }

    /// Perform CDC analysis on all modules in the MIR
    fn perform_cdc_analysis(&self, mir: &Mir) -> Vec<CdcViolation> {
        let mut all_violations = Vec::new();

        for module in &mir.modules {
            // A vendor primitive's body is its simulation model, which
            // describes a hard block and is never synthesized: the block's
            // own clocking is the vendor's, not the design's to check
            if module.vendor_ip_config.is_some() {
                continue;
            }
            let mut analyzer = CdcAnalyzer::new();
            let mut violations = analyzer.analyze_module(module);
            // Carry the module name for diagnostics (TRIAGE #10)
            for v in &mut violations {
                if v.location.is_none() {
                    v.location = Some(module.name.clone());
                }
            }
            all_violations.extend(violations);
        }

        all_violations
    }

    /// Report CDC violations to the user
    fn report_cdc_violations(&self, violations: &[CdcViolation]) {
        if violations.is_empty() {
            return;
        }

        // TRIAGE #10: the rendering below had been stripped ("Violation
        // details removed") — critical violations failed the build with only
        // a count. Restored: one line per violation with severity, type,
        // module (carried in `location`), and the analyzer's description.
        for violation in violations.iter() {
            let severity_str = match violation.severity {
                CdcSeverity::Critical => "CRITICAL",
                CdcSeverity::Warning => "WARNING",
                CdcSeverity::Info => "INFO",
            };

            let violation_type_str = match violation.violation_type {
                crate::cdc_analysis::CdcViolationType::DirectCrossing => {
                    "direct clock-domain crossing"
                }
                crate::cdc_analysis::CdcViolationType::CombinationalMixing => {
                    "combinational logic mixing"
                }
                crate::cdc_analysis::CdcViolationType::AsyncResetCrossing => "async reset crossing",
                crate::cdc_analysis::CdcViolationType::ArithmeticMixing => "arithmetic mixing",
            };

            let where_str = violation
                .location
                .as_deref()
                .map(|l| format!(" [{}]", l))
                .unwrap_or_default();
            eprintln!(
                "CDC {}: {}{}: {}",
                severity_str, violation_type_str, where_str, violation.description
            );
        }

        // Summary
        let critical_count = violations
            .iter()
            .filter(|v| v.severity == CdcSeverity::Critical)
            .count();
        let warning_count = violations
            .iter()
            .filter(|v| v.severity == CdcSeverity::Warning)
            .count();
        let info_count = violations
            .iter()
            .filter(|v| v.severity == CdcSeverity::Info)
            .count();

        eprintln!(
            "CDC analysis: {} critical, {} warning(s), {} info",
            critical_count, warning_count, info_count
        );
    }
}

impl Default for MirCompiler {
    fn default() -> Self {
        Self::new()
    }
}

// Old convenience functions removed - use skalp_codegen directly for code generation
