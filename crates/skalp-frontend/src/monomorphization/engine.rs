//! Monomorphization Engine
//!
//! Generates concrete entity definitions from generic ones

use crate::const_eval::{ConstEvaluator, ConstValue};
use crate::hir::{Hir, HirEntity, HirExpression, HirImplementation, HirType, ImplStyle};
use crate::monomorphization::collector::{mangle_type, Instantiation, IntentValue};
use indexmap::IndexMap;
use tracing::trace;

/// Monomorphization engine
pub struct MonomorphizationEngine<'hir> {
    /// Const evaluator
    evaluator: ConstEvaluator,
    /// Reference to HIR for type resolution
    hir: Option<&'hir Hir>,
    /// Current implementation constants (set during specialization)
    current_constants: Vec<crate::hir::HirConstant>,
    /// Entities requested as the design's top (see [`Self::with_tops`])
    tops: Vec<String>,
    /// Each requested top's module name after monomorphization
    top_names: IndexMap<String, String>,
}

impl<'hir> MonomorphizationEngine<'hir> {
    /// Create a new monomorphization engine
    pub fn new() -> Self {
        Self {
            evaluator: ConstEvaluator::new(),
            hir: None,
            current_constants: Vec::new(),
            tops: Vec::new(),
            top_names: IndexMap::new(),
        }
    }

    /// Treat `tops` as entities the design may be run from: each one that is
    /// generic is also specialized with its default generics, even if the
    /// design only uses other specializations of it
    pub fn with_tops(mut self, tops: Vec<String>) -> Self {
        self.tops = tops;
        self
    }

    /// The module name of a top passed to [`Self::with_tops`], after
    /// [`Self::monomorphize`]: its own name, or for a generic entity the name of
    /// its default specialization. `None` for an entity the design does not
    /// define, or a generic one with a generic that has no default.
    pub fn top_name(&self, top: &str) -> Option<&str> {
        self.top_names.get(top).map(String::as_str)
    }

    /// Monomorphize the entire HIR
    ///
    /// Uses iterative monomorphization to handle nested generics:
    /// - A generic entity may instantiate another generic entity with substituted parameters
    /// - We repeatedly collect instantiations and specialize until reaching a fixed point
    ///
    /// Example:
    /// ```text
    /// entity Decoder<const SIZE: nat> { ... }
    /// entity Wrapper<const SIZE: nat> {
    ///     let decoder = Decoder<SIZE>  // Nested generic instantiation
    /// }
    /// entity Top {
    ///     let wrapper = Wrapper<256>   // Triggers Wrapper<256> AND Decoder<256>
    /// }
    /// ```
    pub fn monomorphize(&mut self, hir: &'hir Hir) -> Hir {
        // Store HIR reference for type resolution
        self.hir = Some(hir);
        use crate::monomorphization::InstantiationCollector;

        // A requested top keeps its name unless it is generic: then it is the
        // specialization with its default generics
        self.top_names.clear();
        for top in &self.tops {
            let Some(entity) = hir.entities.iter().find(|e| &e.name == top) else {
                continue;
            };
            let generic = entity
                .generics
                .iter()
                .any(|g| matches!(g.param_type, crate::hir::HirGenericType::Const(_)));
            if !generic {
                self.top_names.insert(top.clone(), top.clone());
            } else if let Some(defaults) =
                InstantiationCollector::new(hir).default_instantiation(entity)
            {
                self.top_names.insert(top.clone(), defaults.mangled_name());
            }
        }

        // Track all instantiations across all iterations
        let mut all_instantiations = indexmap::IndexSet::new();

        // Build initial entity and implementation maps
        let mut entity_map = IndexMap::new();
        let mut impl_map = IndexMap::new();

        for entity in &hir.entities {
            entity_map.insert(entity.id, entity.clone());
        }

        for impl_block in &hir.implementations {
            // Find entity name for debugging
            impl_map.insert(impl_block.entity, impl_block.clone());
        }

        // Track next available IDs
        let mut next_entity_id = hir.entities.iter().map(|e| e.id.0).max().unwrap_or(0) + 1;
        let mut next_port_id: u32 = hir
            .entities
            .iter()
            .flat_map(|e| e.ports.iter())
            .map(|p| p.id.0)
            .max()
            .unwrap_or(0)
            + 1;

        // Accumulators for all specialized entities and implementations
        let mut all_specialized_entities = Vec::new();
        let mut all_specialized_implementations = Vec::new();
        let mut specialization_map = IndexMap::new(); // Instantiation -> specialized entity ID

        // ITERATIVE MONOMORPHIZATION: Repeat until no new instantiations found
        // This handles nested generics where specializing one entity reveals new instantiations
        loop {
            // Build temporary HIR with entities and implementations discovered so far
            let current_entities: Vec<HirEntity> = hir
                .entities
                .iter()
                .cloned()
                .chain(all_specialized_entities.iter().cloned())
                .collect();

            let current_implementations: Vec<HirImplementation> = hir
                .implementations
                .iter()
                .cloned()
                .chain(all_specialized_implementations.iter().cloned())
                .collect();

            let current_hir = Hir {
                name: hir.name.clone(),
                comments: hir.comments.clone(),
                entities: current_entities.clone(),
                entity_aliases: hir.entity_aliases.clone(),
                implementations: current_implementations.clone(),
                protocols: hir.protocols.clone(),
                intents: hir.intents.clone(),
                requirements: hir.requirements.clone(),
                trait_definitions: hir.trait_definitions.clone(),
                trait_implementations: hir.trait_implementations.clone(),
                type_aliases: hir.type_aliases.clone(),
                distinct_types: hir.distinct_types.clone(),
                user_defined_types: hir.user_defined_types.clone(),
                global_constraints: hir.global_constraints.clone(),
                modules: hir.modules.clone(),
                imports: hir.imports.clone(),
                functions: hir.functions.clone(),
                safety_definitions: hir.safety_definitions.clone(),
                unresolved_instances: hir.unresolved_instances.clone(),
                main_entity_names: hir.main_entity_names.clone(),
                power_domain_decls: hir.power_domain_decls.clone(),
                power_states_decl: hir.power_states_decl.clone(),
                boards: hir.boards.clone(),
            };

            // Collect instantiations from current state
            let collector = InstantiationCollector::new(&current_hir).with_tops(&self.tops);
            let new_instantiations_set = collector.collect(&current_hir);

            // Find truly new instantiations (not seen before)
            // Sort by mangled name to ensure deterministic processing order
            // (even though IndexSet preserves insertion order, the order of discovery
            // during collection may not be deterministic)
            let mut new_instantiations: Vec<Instantiation> = new_instantiations_set
                .into_iter()
                .filter(|inst| !all_instantiations.contains(inst))
                .collect();
            new_instantiations.sort_by_key(|inst| inst.mangled_name());

            // If no new instantiations, we've reached a fixed point
            if new_instantiations.is_empty() {
                trace!("[MONOMORPHIZE] No new instantiations, breaking loop");
                break;
            }

            // Add new instantiations to the set of all seen instantiations
            for inst in &new_instantiations {
                all_instantiations.insert(inst.clone());
            }

            // Specialize each new instantiation
            for instantiation in &new_instantiations {
                // Get entity from either original or specialized entities
                let entity = entity_map.get(&instantiation.entity_id).or_else(|| {
                    all_specialized_entities
                        .iter()
                        .find(|e| e.id == instantiation.entity_id)
                });

                if let Some(entity) = entity {
                    // BUG #232 FIX: Skip specializing "pass-through" instantiations.
                    // These are instantiations from struct literals within generic entities
                    // (like `Foo::<PERIOD>` where PERIOD is the outer entity's generic param).
                    // They have empty const_args because the value isn't known yet.
                    // They'll be properly instantiated when the outer generic is specialized.
                    let has_const_generics = entity
                        .generics
                        .iter()
                        .any(|g| matches!(g.param_type, crate::hir::HirGenericType::Const(_)));
                    if has_const_generics && instantiation.const_args.is_empty() {
                        continue;
                    }
                    // Generate unique entity ID for specialized version
                    let specialized_id = crate::hir::EntityId(next_entity_id);
                    next_entity_id += 1;

                    let (specialized_entity, port_id_map) = self.specialize_entity(
                        entity,
                        instantiation,
                        specialized_id,
                        &mut next_port_id,
                    );

                    // Record the mapping from instantiation to specialized entity
                    specialization_map.insert(instantiation.clone(), specialized_id);

                    // If there's an implementation for this entity, specialize it too
                    let impl_block = impl_map.get(&instantiation.entity_id).or_else(|| {
                        all_specialized_implementations
                            .iter()
                            .find(|i| i.entity == instantiation.entity_id)
                    });

                    if let Some(impl_block) = impl_block {
                        // BUG #175 FIX: The impl_block was parsed with port IDs starting from 0,
                        // but after module merging, the entity's port IDs may have been reassigned
                        // to different values (e.g., 3, 4, 5, 6). We need to create a combined
                        // mapping from impl_block's port IDs to specialized port IDs.
                        //
                        // Create mapping: impl port index (0, 1, ...) -> specialized port ID
                        // by matching port positions
                        let mut impl_to_specialized_map = IndexMap::new();
                        // BUG #178 FIX: The impl_block does NOT necessarily use sequential port IDs
                        // starting from 0. When modules are merged, the impl block retains its
                        // original port IDs from parsing. We need to find the actual port IDs
                        // referenced by the impl block and map them correctly.
                        //
                        // Strategy: Look at what port IDs are actually used in the impl block's
                        // assignments and map them by position to the entity's ports.
                        // Collect unique port IDs used in impl block
                        let mut impl_port_ids_used: Vec<crate::hir::PortId> = Vec::new();
                        // From assignments (LHS and RHS)
                        for assign in &impl_block.assignments {
                            Self::collect_port_ids_from_lvalue(
                                &assign.lhs,
                                &mut impl_port_ids_used,
                            );
                            Self::collect_port_ids_from_expr(&assign.rhs, &mut impl_port_ids_used);
                        }
                        // From signal initial values
                        for signal in &impl_block.signals {
                            if let Some(ref init_expr) = signal.initial_value {
                                Self::collect_port_ids_from_expr(
                                    init_expr,
                                    &mut impl_port_ids_used,
                                );
                            }
                        }
                        // BUG FIX: Also collect port IDs from instance connections
                        // Instance connections like `a: a` where the right-side `a` is a port
                        // need to be tracked for port ID remapping
                        for instance in &impl_block.instances {
                            for connection in &instance.connections {
                                Self::collect_port_ids_from_expr(
                                    &connection.expr,
                                    &mut impl_port_ids_used,
                                );
                            }
                            // Also check named generic args
                            for arg in instance.named_generic_args.values() {
                                Self::collect_port_ids_from_expr(arg, &mut impl_port_ids_used);
                            }
                            // And regular generic args
                            for arg in &instance.generic_args {
                                Self::collect_port_ids_from_expr(arg, &mut impl_port_ids_used);
                            }
                        }
                        // BUG #231 FIX: Also collect port IDs from event_block triggers
                        // Event blocks like `on(clk.rise)` reference port IDs that need remapping
                        for event_block in &impl_block.event_blocks {
                            for trigger in &event_block.triggers {
                                if let crate::hir::HirEventSignal::Port(port_id) = &trigger.signal {
                                    impl_port_ids_used.push(*port_id);
                                }
                            }
                            // Also collect from statements within the event block
                            for stmt in &event_block.statements {
                                Self::collect_port_ids_from_statement(
                                    stmt,
                                    &mut impl_port_ids_used,
                                );
                            }
                        }
                        impl_port_ids_used.sort_by_key(|id| id.0);
                        impl_port_ids_used.dedup();

                        // BUG #237 FIX: Include ALL entity ports in the mapping, not just those used in impl_port_ids_used.
                        // The previous approach only mapped ports explicitly referenced in the impl block,
                        // but some port references can come from nested expressions or instance connections
                        // that weren't captured by collect_port_ids_from_expr. Using the full port_id_map
                        // ensures all port references are correctly remapped.
                        //
                        // The port_id_map from specialize_entity contains: old entity port ID -> new specialized port ID
                        // We add all of these to impl_to_specialized_map.
                        for (&old_port_id, &new_port_id) in &port_id_map {
                            impl_to_specialized_map.insert(old_port_id, new_port_id);
                        }

                        // Also try positional matching for ports in impl_port_ids_used that weren't matched
                        // by direct ID (handles cases where the impl block uses sequential IDs like 0, 1, 2, ...)
                        for &impl_port_id in &impl_port_ids_used {
                            if let indexmap::map::Entry::Vacant(e) =
                                impl_to_specialized_map.entry(impl_port_id)
                            {
                                // Use the impl port ID as a position index
                                let idx = impl_port_id.0 as usize;
                                if let Some(entity_port) = entity.ports.get(idx) {
                                    if let Some(&specialized_port_id) =
                                        port_id_map.get(&entity_port.id)
                                    {
                                        e.insert(specialized_port_id);
                                    }
                                }
                            }
                        }

                        let specialized_impl = self.specialize_implementation(
                            impl_block,
                            &specialized_entity,
                            instantiation,
                            &impl_to_specialized_map,
                        );
                        all_specialized_implementations.push(specialized_impl);
                    }

                    all_specialized_entities.push(specialized_entity);
                }
            }
        }

        // If no instantiations found at all, return unchanged
        if all_instantiations.is_empty() {
            return hir.clone();
        }

        // Convert to sorted vec for deterministic ordering
        let mut instantiations: Vec<Instantiation> = all_instantiations.into_iter().collect();
        instantiations.sort_by_key(|a| a.mangled_name());

        // Update instance references in all implementations to point to specialized entities
        let mut new_implementations = hir.implementations.clone();
        new_implementations.extend(all_specialized_implementations.clone());

        // Build combined entity map including specialized entities
        let mut all_entities_map = entity_map.clone();
        for entity in &all_specialized_entities {
            all_entities_map.insert(entity.id, entity.clone());
        }

        for impl_block in &mut new_implementations {
            // Parent signals connected to a specialized instance's outputs
            // whose type still names the generic's own parameters
            // (`__mul__result: fp<F>`, made from the generic's port type)
            let mut output_types: Vec<(crate::hir::SignalId, HirType)> = Vec::new();
            for instance in &mut impl_block.instances {
                // Check if this instance uses a generic entity
                // Look in both original and specialized entities
                if let Some(entity) = all_entities_map.get(&instance.entity) {
                    if entity.is_generic() {
                        // This is a generic instantiation - find the specialized entity
                        // BUG #239 FIX: Handle both explicit generic args AND default values.
                        // Previously only instances with explicit generic_args were matched,
                        // but instances using default generic values (empty generic_args) were
                        // left pointing to the unspecialized entity template (which has 0 signals).
                        let instantiation_opt = if !instance.generic_args.is_empty()
                            || !instance.named_generic_args.is_empty()
                        {
                            // Explicit generic args (positional or named) - use normal matching
                            self.find_matching_instantiation(entity, instance, &instantiations)
                        } else {
                            // No explicit args - try to find instantiation using default values
                            self.find_instantiation_with_defaults(entity, &instantiations)
                        };

                        if let Some(instantiation) = instantiation_opt {
                            if let Some(&specialized_id) = specialization_map.get(instantiation) {
                                // Update instance to reference specialized entity
                                instance.entity = specialized_id;
                                if let Some(specialized) = all_entities_map.get(&specialized_id) {
                                    for conn in &instance.connections {
                                        let HirExpression::Signal(sid) = conn.expr else {
                                            continue;
                                        };
                                        if let Some(port) = specialized.ports.iter().find(|p| {
                                            p.name == conn.port
                                                && matches!(
                                                    p.direction,
                                                    crate::hir::HirPortDirection::Output
                                                )
                                        }) {
                                            output_types.push((sid, port.port_type.clone()));
                                        }
                                    }
                                }
                                // Clear generic args since specialized entity doesn't have generics
                                instance.generic_args.clear();
                                instance.named_generic_args.clear();
                            }
                        }
                    }
                }
            }
            for (sid, port_type) in output_types {
                if let Some(signal) = impl_block.signals.iter_mut().find(|s| s.id == sid) {
                    if type_names_generic(&signal.signal_type) {
                        signal.signal_type = port_type;
                    }
                }
            }
        }

        // BUG #207 FIX: Update struct literals in trait implementation method bodies
        // Trait implementations use HirExpression::StructLiteral with type_name (string) to reference
        // entities, not EntityId. After specialization, we need to update these struct literals to
        // reference the specialized entity names instead of the generic entity names with generic_args.
        //
        // Build a map from mangled_name → specialized_entity_name for lookup
        // (Using mangled_name as key since IndexMap<String, ConstValue> doesn't implement Hash)
        let mut struct_literal_update_map: IndexMap<String, String> = IndexMap::new();
        for (instantiation, specialized_id) in &specialization_map {
            // Find the specialized entity to get its name
            if let Some(specialized_entity) = all_specialized_entities
                .iter()
                .find(|e| e.id == *specialized_id)
            {
                struct_literal_update_map.insert(
                    instantiation.mangled_name(),
                    specialized_entity.name.clone(),
                );
            }
        }

        // Update trait implementations
        let new_trait_implementations: Vec<crate::hir::HirTraitImplementation> = hir
            .trait_implementations
            .iter()
            .map(|trait_impl| {
                let mut new_trait_impl = trait_impl.clone();
                new_trait_impl.method_implementations = trait_impl
                    .method_implementations
                    .iter()
                    .map(|method| {
                        let mut new_method = method.clone();
                        new_method.body = method
                            .body
                            .iter()
                            .map(|stmt| {
                                self.update_struct_literals_in_statement(
                                    stmt,
                                    &struct_literal_update_map,
                                    &entity_map,
                                )
                            })
                            .collect();
                        new_method
                    })
                    .collect();
                new_trait_impl
            })
            .collect();

        // Build new HIR - keep ALL entities (including generic templates) for HIR→MIR conversion
        // Generic templates will be filtered out during SystemVerilog codegen
        // This ensures entity_map in HIR→MIR has entries for all entity IDs referenced by instances
        let mut new_entities: Vec<HirEntity> = hir.entities.clone();

        // Add specialized entities
        new_entities.extend(all_specialized_entities);

        // Keep all implementations (including those for generic templates)
        // They will be filtered during codegen
        let new_implementations: Vec<HirImplementation> = new_implementations;

        Hir {
            name: hir.name.clone(),
            comments: hir.comments.clone(),
            entities: new_entities,
            entity_aliases: hir.entity_aliases.clone(),
            implementations: new_implementations,
            protocols: hir.protocols.clone(),
            intents: hir.intents.clone(),
            requirements: hir.requirements.clone(),
            trait_definitions: hir.trait_definitions.clone(),
            trait_implementations: new_trait_implementations,
            type_aliases: hir.type_aliases.clone(),
            distinct_types: hir.distinct_types.clone(),
            user_defined_types: hir.user_defined_types.clone(),
            global_constraints: hir.global_constraints.clone(),
            modules: hir.modules.clone(),
            imports: hir.imports.clone(),
            functions: hir.functions.clone(),
            safety_definitions: hir.safety_definitions.clone(),
            unresolved_instances: hir.unresolved_instances.clone(),
            main_entity_names: hir.main_entity_names.clone(),
            power_domain_decls: hir.power_domain_decls.clone(),
            power_states_decl: hir.power_states_decl.clone(),
            boards: hir.boards.clone(),
        }
    }

    /// Specialize a generic entity with concrete type/const arguments
    /// Returns the specialized entity and a mapping from old port IDs to new port IDs
    pub fn specialize_entity(
        &mut self,
        entity: &HirEntity,
        instantiation: &Instantiation,
        specialized_id: crate::hir::EntityId,
        next_port_id: &mut u32,
    ) -> (HirEntity, IndexMap<crate::hir::PortId, crate::hir::PortId>) {
        // Create new evaluator with const bindings
        let mut evaluator = ConstEvaluator::new();
        evaluator.bind_all(instantiation.const_args.clone());

        // Create mapping from old port IDs to new port IDs
        let mut port_id_map = IndexMap::new();

        // Substitute types in ports and assign new IDs
        let specialized_ports = entity
            .ports
            .iter()
            .map(|port| {
                let old_id = port.id;
                let new_id = crate::hir::PortId(*next_port_id);
                *next_port_id += 1;

                port_id_map.insert(old_id, new_id);

                crate::hir::HirPort {
                    id: new_id,
                    name: port.name.clone(),
                    comments: port.comments.clone(),
                    direction: port.direction.clone(),
                    port_type: self.substitute_type(&port.port_type, instantiation),
                    // TRIAGE #13/#14: domain NAMES survive specialization
                    // verbatim — instantiation sites have no lifetime-binding
                    // syntax today, so the entity's own names are the truth.
                    clock_domain_name: port.clock_domain_name.clone(),
                    physical_constraints: port.physical_constraints.clone(),
                    detection_config: port.detection_config.clone(),
                    power_domain_config: port.power_domain_config.clone(),
                    isolation_config: port.isolation_config.clone(),
                    retention_config: port.retention_config.clone(),
                }
            })
            .collect();

        // BUG #237 FIX: Remap port IDs in entity signals' initial values
        let specialized_signals: Vec<crate::hir::HirSignal> = entity
            .signals
            .iter()
            .map(|signal| {
                let mut new_signal = signal.clone();
                if let Some(ref init_val) = signal.initial_value {
                    new_signal.initial_value = Some(self.remap_expr_ports(init_val, &port_id_map));
                }
                new_signal
            })
            .collect();

        // BUG #237 FIX: Remap port IDs in entity assignments
        let specialized_assignments = entity
            .assignments
            .iter()
            .map(|assign| {
                let mut new_assign = assign.clone();
                new_assign.lhs = self.remap_lvalue_ports(&assign.lhs, &port_id_map);
                new_assign.rhs = self.remap_expr_ports(&assign.rhs, &port_id_map);
                new_assign
            })
            .collect();

        // Create specialized entity with unique ID
        let specialized_entity = HirEntity {
            id: specialized_id,
            name: instantiation.mangled_name(),
            comments: entity.comments.clone(),
            is_async: entity.is_async, // Preserve async status for NCL entities
            visibility: entity.visibility,
            ports: specialized_ports,
            generics: vec![], // No generics in specialized version
            clock_domains: entity.clock_domains.clone(),
            signals: specialized_signals,         // Use remapped signals
            assignments: specialized_assignments, // Use remapped assignments
            span: entity.span.clone(),            // Preserve source span from original entity
            pipeline_config: entity.pipeline_config.clone(), // Preserve pipeline config
            vendor_ip_config: entity
                .vendor_ip_config
                .as_ref()
                .map(|cfg| vendor_config_with_generics(cfg, &instantiation.const_args)),
            power_domains: entity.power_domains.clone(), // Preserve power domains
            power_domain_config: entity.power_domain_config.clone(), // Preserve power domain config for CCF
            safety_mechanism_config: entity.safety_mechanism_config.clone(), // Preserve safety config
            seooc_config: entity.seooc_config.clone(), // Preserve SEooC config
            compiled_ip_config: entity.compiled_ip_config.clone(), // Preserve compiled IP config
            specialized_from: Some(entity.name.clone()),
            specialized_type_args: instantiation.type_args.clone(),
        };

        (specialized_entity, port_id_map)
    }

    /// Specialize a generic implementation with concrete type/const arguments
    pub fn specialize_implementation(
        &mut self,
        impl_block: &HirImplementation,
        specialized_entity: &HirEntity,
        instantiation: &Instantiation,
        port_id_map: &IndexMap<crate::hir::PortId, crate::hir::PortId>,
    ) -> HirImplementation {
        use crate::hir::{HirAssignment, HirConstant, HirSignal, HirVariable};

        // First, evaluate constants with bound generic arguments
        // This is needed for constants like `const E: nat = F.exponent_bits`
        // where F is a generic parameter bound to IEEE754_32
        let mut evaluator = ConstEvaluator::new();
        evaluator.bind_all(instantiation.const_args.clone());

        // Register enums for variant resolution
        if let Some(hir) = self.hir {
            self.register_enums_to_evaluator(&mut evaluator, hir);
        }

        // Evaluate and specialize constants
        // BUG #169 FIX: Evaluate constants with bound generic args and register by ID
        // This handles cases like `const E: nat = F.exponent_bits` where F is bound to FloatFormat
        //
        // BUG #177 FIX: Update self.current_constants INCREMENTALLY as we evaluate each constant.
        // This is critical because substitute_expr uses create_evaluator_with_constants() which
        // reads from self.current_constants. Constants like MAX_EXP = (1 << E) - 1 depend on
        // earlier constants (E), so E must be in self.current_constants BEFORE we evaluate MAX_EXP.
        self.current_constants = Vec::new();

        let specialized_constants: Vec<HirConstant> = impl_block
            .constants
            .iter()
            .map(|constant| {
                // Substitute the value expression with bound generic args
                let subst_value = self.substitute_expr(&constant.value, &instantiation.const_args);

                // Try to evaluate to a concrete value
                match evaluator.eval(&subst_value) {
                    Ok(eval_value) => {
                        // Convert evaluated value to expression for storage
                        let specialized_expr = self.const_value_to_expr(&eval_value);

                        // Register the evaluated value for subsequent evaluations
                        // - By name for GenericParam resolution
                        evaluator.bind(constant.name.clone(), eval_value.clone());
                        // - By ID for Constant(ConstantId) resolution
                        evaluator.register_constant(constant.id, specialized_expr.clone());

                        let new_const = HirConstant {
                            id: constant.id,
                            name: constant.name.clone(),
                            comments: constant.comments.clone(),
                            const_type: constant.const_type.clone(),
                            value: specialized_expr,
                        };

                        // BUG #177 FIX: Add to current_constants immediately so subsequent
                        // constants can reference this one via substitute_expr
                        self.current_constants.push(new_const.clone());

                        new_const
                    }
                    Err(_) => {
                        // Keep original if evaluation fails
                        constant.clone()
                    }
                }
            })
            .collect();

        // Store specialized constants for this implementation (now complete)
        self.current_constants = specialized_constants;

        // Specialize signals - substitute types AND remap port IDs
        let specialized_signals = impl_block
            .signals
            .iter()
            .map(|signal| {
                let mut new_signal = signal.clone();
                new_signal.signal_type = self.substitute_type(&signal.signal_type, instantiation);
                // Substitute initial value expression AND remap port IDs if present
                // BUG #175 FIX: Signal initial values like `a[W-2:M]` reference ports
                // that need to be remapped to the specialized entity's ports
                if let Some(ref init_expr) = signal.initial_value {
                    let substituted = self.substitute_expr(init_expr, &instantiation.const_args);
                    let remapped = self.remap_expr_ports(&substituted, port_id_map);
                    new_signal.initial_value = Some(remapped);
                }
                new_signal
            })
            .collect();

        // Specialize variables - substitute types
        let specialized_variables = impl_block
            .variables
            .iter()
            .map(|variable| {
                let mut new_variable = variable.clone();
                new_variable.var_type = self.substitute_type(&variable.var_type, instantiation);
                // Substitute initial value expression if present
                if let Some(ref init_expr) = variable.initial_value {
                    new_variable.initial_value =
                        Some(self.substitute_expr(init_expr, &instantiation.const_args));
                }
                new_variable
            })
            .collect();

        // Specialize assignments - substitute expressions and remap port IDs
        let specialized_assignments = impl_block
            .assignments
            .iter()
            .map(|assignment| {
                let mut new_assignment = assignment.clone();
                // BUG #28 FIX: Substitute const params in BOTH LHS and RHS
                new_assignment.lhs =
                    self.substitute_lvalue(&assignment.lhs, &instantiation.const_args);
                new_assignment.rhs =
                    self.substitute_expr(&assignment.rhs, &instantiation.const_args);
                // Remap port IDs in both LHS and RHS
                new_assignment.lhs = self.remap_lvalue_ports(&new_assignment.lhs, port_id_map);
                new_assignment.rhs = self.remap_expr_ports(&new_assignment.rhs, port_id_map);
                new_assignment
            })
            .collect();

        // Specialize event blocks - substitute expressions in statements AND remap trigger port IDs
        let specialized_event_blocks = impl_block
            .event_blocks
            .iter()
            .map(|event_block| {
                let mut new_event_block = event_block.clone();
                // CRITICAL: Substitute statements AND remap port IDs within event block
                new_event_block.statements = event_block
                    .statements
                    .iter()
                    .map(|stmt| {
                        self.substitute_statement_with_ports(
                            stmt,
                            &instantiation.const_args,
                            port_id_map,
                        )
                    })
                    .collect();
                // CRITICAL: Remap trigger port IDs to match specialized entity ports
                new_event_block.triggers = event_block
                    .triggers
                    .iter()
                    .map(|trigger| self.remap_event_trigger_ports(trigger, port_id_map))
                    .collect();
                new_event_block
            })
            .collect();

        // Specialize instances - substitute generic arguments AND remap port IDs
        let specialized_instances: Vec<_> = impl_block
            .instances
            .iter()
            .map(|instance| {
                let mut new_instance = instance.clone();
                // Substitute const parameters in generic arguments
                new_instance.generic_args = instance
                    .generic_args
                    .iter()
                    .map(|arg| self.substitute_expr(arg, &instantiation.const_args))
                    .collect();
                // BUG FIX: Substitute const params AND remap port IDs in connection expressions
                // Instance connections like `round_num: START_ROUND` need const substitution,
                // and connections like `a: a` where the right-side `a` is a Port expression
                // need to be remapped to the specialized entity's port IDs
                for connection in &mut new_instance.connections {
                    connection.expr =
                        self.substitute_expr(&connection.expr, &instantiation.const_args);
                    connection.expr = self.remap_expr_ports(&connection.expr, port_id_map);
                }
                // Named generic args get the same const substitution as
                // positional ones (`Child<P: P>` inside `Parent<P>` must pass
                // the parent's value, not fall back to the child's default),
                // and their port IDs remapped (they may reference ports)
                for arg in new_instance.named_generic_args.values_mut() {
                    *arg = self.substitute_expr(arg, &instantiation.const_args);
                    *arg = self.remap_expr_ports(arg, port_id_map);
                }
                new_instance
            })
            .collect();

        // TRIAGE #30: elaborate symbolic generate-fors now that the generic
        // bounds are concrete (hir_builder preserves un-evaluable loops like
        // `generate for i in 0..WIDTH` as HirStatement::GenerateFor templates).
        let mut specialized_signals = specialized_signals;
        let mut specialized_assignments = specialized_assignments;
        let mut specialized_instances = specialized_instances;
        let specialized_statements = self.elaborate_generate_fors(
            &impl_block.statements,
            instantiation,
            port_id_map,
            &mut specialized_signals,
            &mut specialized_assignments,
            &mut specialized_instances,
        );

        // Formal blocks and covergroups read ports and generic parameters
        // like the rest of the implementation
        let mut specialize = |expr: &mut HirExpression| {
            let substituted = self.substitute_expr(expr, &instantiation.const_args);
            *expr = self.remap_expr_ports(&substituted, port_id_map);
        };
        let mut formal_blocks = impl_block.formal_blocks.clone();
        for property in formal_blocks.iter_mut().flat_map(|b| &mut b.properties) {
            property.for_each_expression_mut(&mut specialize);
        }
        let mut covergroups = impl_block.covergroups.clone();
        for group in &mut covergroups {
            group.for_each_expression_mut(&mut specialize);
        }

        // Create specialized implementation
        // BUG #127 FIX: Use the specialized constants from self.current_constants, NOT
        // the original impl_block.constants. The specialized constants have generic params
        // like F.total_bits already evaluated to concrete values like 32.
        HirImplementation {
            name: impl_block.name.clone(),
            entity: specialized_entity.id,
            signals: specialized_signals,
            variables: specialized_variables,
            constants: self.current_constants.clone(), // Use SPECIALIZED constants!
            functions: impl_block.functions.clone(),   // TODO: specialize functions if needed
            event_blocks: specialized_event_blocks,
            assignments: specialized_assignments,
            instances: specialized_instances,
            covergroups,
            formal_blocks,
            statements: specialized_statements,
        }
    }

    /// TRIAGE #30: Elaborate `HirStatement::GenerateFor` templates whose
    /// bounds become concrete after generic-arg binding.
    ///
    /// Per iteration, body-declared signals are cloned with fresh IDs and
    /// `{name}__g{i}` names. Whole-signal writes to OUTER signals (the
    /// accumulator pattern `acc = acc + addend`) become an SSA chain:
    /// iteration i reads the previous iteration's value and writes a fresh
    /// intermediate (`acc__g{i}`); the LAST iteration writes the original
    /// signal, and the accumulator's initial value moves to a synthesized
    /// `{name}__ginit` signal read by iteration 0. Without this, unrolling
    /// would multi-drive the accumulator with a combinational self-loop.
    ///
    /// Statements that are not elaboratable (nested generates, instances,
    /// event blocks in the body, or still-symbolic bounds) pass through
    /// unchanged.
    fn elaborate_generate_fors(
        &mut self,
        statements: &[crate::hir::HirStatement],
        instantiation: &Instantiation,
        port_id_map: &IndexMap<crate::hir::PortId, crate::hir::PortId>,
        signals: &mut Vec<crate::hir::HirSignal>,
        assignments: &mut Vec<crate::hir::HirAssignment>,
        instances: &mut Vec<crate::hir::HirInstance>,
    ) -> Vec<crate::hir::HirStatement> {
        use crate::hir::{
            AssignmentId, GenerateMode, HirAssignment, HirAssignmentType, HirInstance, HirLValue,
            HirSignal, HirStatement, InstanceId, SignalId, VariableId,
        };
        use crate::hir_builder::HirBuilderContext;

        // Fresh-ID allocation above every ID in sight (impl + all templates)
        let mut max_sig = signals.iter().map(|s| s.id.0).max().unwrap_or(0);
        let mut max_assign = assignments.iter().map(|a| a.id.0).max().unwrap_or(0);
        for stmt in statements {
            if let HirStatement::GenerateFor(gf) = stmt {
                for s in &gf.body.signals {
                    max_sig = max_sig.max(s.id.0);
                }
                for a in &gf.body.assignments {
                    max_assign = max_assign.max(a.id.0);
                }
            }
        }
        let mut next_sig = move || {
            max_sig += 1;
            SignalId(max_sig)
        };
        let mut next_assign = move || {
            max_assign += 1;
            AssignmentId(max_assign)
        };
        let mut max_inst = instances.iter().map(|i| i.id.0).max().unwrap_or(0);
        let mut max_var = instances
            .iter()
            .filter_map(|i| i.variable_id.map(|v| v.0))
            .max()
            .unwrap_or(0);
        for stmt in statements {
            if let HirStatement::GenerateFor(gf) = stmt {
                for i in &gf.body.instances {
                    max_inst = max_inst.max(i.id.0);
                    if let Some(v) = i.variable_id {
                        max_var = max_var.max(v.0);
                    }
                }
            }
        }
        let mut next_inst = move || {
            max_inst += 1;
            InstanceId(max_inst)
        };
        let mut next_var = move || {
            max_var += 1;
            VariableId(max_var)
        };

        let mut out = Vec::new();
        'stmts: for stmt in statements {
            let HirStatement::GenerateFor(gf) = stmt else {
                // Immediate assertions at the top level of the implementation
                // read ports and generic parameters like its assignments
                out.push(match stmt {
                    HirStatement::Assert(_) | HirStatement::Assume(_) | HirStatement::Cover(_) => {
                        self.substitute_statement_with_ports(
                            stmt,
                            &instantiation.const_args,
                            port_id_map,
                        )
                    }
                    _ => stmt.clone(),
                });
                continue;
            };
            if gf.mode != GenerateMode::Elaborate
                || !gf.body.generate_stmts.is_empty()
                || !gf.body.variables.is_empty()
                || !gf.body.event_blocks.is_empty()
            {
                out.push(stmt.clone());
                continue;
            }

            // Evaluate bounds with generic args bound
            let start_e = self.substitute_expr(&gf.range.start, &instantiation.const_args);
            let end_e = self.substitute_expr(&gf.range.end, &instantiation.const_args);
            let mut evaluator = ConstEvaluator::new();
            evaluator.bind_all(instantiation.const_args.clone());
            let (start, end) = match (evaluator.eval(&start_e), evaluator.eval(&end_e)) {
                (Ok(s), Ok(e)) => match (s.as_nat(), e.as_nat()) {
                    (Some(s), Some(e)) => (s, e),
                    _ => {
                        out.push(stmt.clone());
                        continue;
                    }
                },
                _ => {
                    out.push(stmt.clone());
                    continue;
                }
            };
            let end_exclusive = if gf.range.inclusive { end + 1 } else { end };
            if end_exclusive <= start {
                continue; // empty loop — nothing to emit
            }

            // Pre-substitute generic args + remap ports in the body ONCE
            let body_signals: Vec<HirSignal> = gf
                .body
                .signals
                .iter()
                .map(|s| {
                    let mut ns = s.clone();
                    ns.signal_type = self.substitute_type(&s.signal_type, instantiation);
                    ns.initial_value = s
                        .initial_value
                        .as_ref()
                        .map(|e| self.substitute_expr(e, &instantiation.const_args));
                    ns
                })
                .collect();
            let body_assigns: Vec<HirAssignment> = gf
                .body
                .assignments
                .iter()
                .map(|a| {
                    let mut na = a.clone();
                    na.lhs = self.substitute_lvalue(&a.lhs, &instantiation.const_args);
                    na.lhs = self.remap_lvalue_ports(&na.lhs, port_id_map);
                    na.rhs = self.substitute_expr(&a.rhs, &instantiation.const_args);
                    na.rhs = self.remap_expr_ports(&na.rhs, port_id_map);
                    na
                })
                .collect();

            let body_sig_ids: std::collections::HashSet<u32> =
                body_signals.iter().map(|s| s.id.0).collect();

            // Accumulators: OUTER signals written whole (not indexed)
            let mut accs: Vec<SignalId> = Vec::new();
            for a in &body_assigns {
                if let HirLValue::Signal(id) = &a.lhs {
                    if !body_sig_ids.contains(&id.0) && !accs.contains(id) {
                        accs.push(*id);
                    }
                }
            }

            // Chain seeds: acc's initial value moves to `{name}__ginit`
            let mut acc_prev: IndexMap<SignalId, SignalId> = IndexMap::new();
            for acc in &accs {
                let Some(pos) = signals.iter().position(|s| s.id == *acc) else {
                    // Accumulator is not an impl signal (e.g. a port) —
                    // chain semantics undefined; keep the statement symbolic.
                    out.push(stmt.clone());
                    continue 'stmts;
                };
                let init_expr = signals[pos].initial_value.take();
                let mut init_sig = signals[pos].clone();
                init_sig.id = next_sig();
                init_sig.name = format!("{}__ginit", signals[pos].name);
                init_sig.initial_value = None;
                let init_id = init_sig.id;
                signals.push(init_sig);
                if let Some(init) = init_expr {
                    assignments.push(HirAssignment {
                        id: next_assign(),
                        lhs: HirLValue::Signal(init_id),
                        assignment_type: HirAssignmentType::Combinational,
                        rhs: init,
                        comments: vec![],
                    });
                }
                acc_prev.insert(*acc, init_id);
            }

            for i in start..end_exclusive {
                let is_last = i + 1 == end_exclusive;

                // Clone body signals for this iteration
                let mut sig_map: IndexMap<SignalId, SignalId> = IndexMap::new();
                for bs in &body_signals {
                    let nid = next_sig();
                    sig_map.insert(bs.id, nid);
                    let mut ns = bs.clone();
                    ns.id = nid;
                    ns.name = format!("{}__g{}", bs.name, i);
                    ns.initial_value = ns.initial_value.map(|e| {
                        HirBuilderContext::substitute_in_expr(
                            &e,
                            gf.iterator_var_id,
                            &gf.iterator,
                            i as i64,
                        )
                    });
                    signals.push(ns);
                }

                // Reads: body signals via sig_map; accumulators via previous link
                let mut read_map = sig_map.clone();
                for (acc, prev) in &acc_prev {
                    read_map.insert(*acc, *prev);
                }
                // Writes: body signals via sig_map; accumulators via fresh
                // intermediate (or the original signal on the last iteration)
                let mut write_map = sig_map.clone();
                for acc in &accs {
                    let target = if is_last {
                        *acc
                    } else {
                        let (name, ty) = signals
                            .iter()
                            .find(|s| s.id == *acc)
                            .map(|s| (s.name.clone(), s.signal_type.clone()))
                            .expect("accumulator signal exists");
                        let mut ns = signals
                            .iter()
                            .find(|s| s.id == *acc)
                            .expect("accumulator signal exists")
                            .clone();
                        ns.id = next_sig();
                        ns.name = format!("{}__g{}", name, i);
                        ns.signal_type = ty;
                        ns.initial_value = None;
                        let nid = ns.id;
                        signals.push(ns);
                        nid
                    };
                    write_map.insert(*acc, target);
                    acc_prev.insert(*acc, target);
                }

                // One instance per iteration, each with its own variable so
                // `m.result` in iteration i reaches iteration i's instance.
                // Reads of it were resolved against the template's variable
                // when the body was built once, so they are remapped alongside
                // the signals below.
                let mut var_map: IndexMap<VariableId, VariableId> = IndexMap::new();
                let mut inst_vars: IndexMap<String, VariableId> = IndexMap::new();
                for bi in &gf.body.instances {
                    let mut ni: HirInstance = bi.clone();
                    ni.id = next_inst();
                    ni.name = format!("{}__g{}", bi.name, i);
                    // Always give the iteration's instance its own variable:
                    // that variable is what `m.result` resolves to, and the
                    // template may carry none at all.
                    let nv = next_var();
                    if let Some(old_var) = bi.variable_id {
                        var_map.insert(old_var, nv);
                    }
                    inst_vars.insert(bi.name.clone(), nv);
                    ni.variable_id = Some(nv);
                    for conn in &mut ni.connections {
                        conn.expr = self.substitute_expr(&conn.expr, &instantiation.const_args);
                        conn.expr = self.remap_expr_ports(&conn.expr, port_id_map);
                        conn.expr = HirBuilderContext::substitute_in_expr(
                            &conn.expr,
                            gf.iterator_var_id,
                            &gf.iterator,
                            i as i64,
                        );
                        conn.expr =
                            Self::remap_expr_signals(&conn.expr, &read_map, &var_map, &inst_vars);
                    }
                    ni.generic_args = ni
                        .generic_args
                        .iter()
                        .map(|e| {
                            let e = self.substitute_expr(e, &instantiation.const_args);
                            HirBuilderContext::substitute_in_expr(
                                &e,
                                gf.iterator_var_id,
                                &gf.iterator,
                                i as i64,
                            )
                        })
                        .collect();
                    for arg in ni.named_generic_args.values_mut() {
                        let e = self.substitute_expr(arg, &instantiation.const_args);
                        *arg = HirBuilderContext::substitute_in_expr(
                            &e,
                            gf.iterator_var_id,
                            &gf.iterator,
                            i as i64,
                        );
                    }
                    instances.push(ni);
                }

                for ba in &body_assigns {
                    let mut na = ba.clone();
                    na.id = next_assign();
                    na.lhs = HirBuilderContext::substitute_in_lvalue(
                        &na.lhs,
                        gf.iterator_var_id,
                        &gf.iterator,
                        i as i64,
                    );
                    na.rhs = HirBuilderContext::substitute_in_expr(
                        &na.rhs,
                        gf.iterator_var_id,
                        &gf.iterator,
                        i as i64,
                    );
                    na.rhs = Self::remap_expr_signals(&na.rhs, &read_map, &var_map, &inst_vars);
                    na.lhs = Self::remap_lvalue_signals(
                        &na.lhs, &write_map, &read_map, &var_map, &inst_vars,
                    );
                    assignments.push(na);
                }
            }
            // GenerateFor consumed — not pushed to `out`.
        }
        out
    }

    /// Rewrite signal references in an expression per `map` (recursive).
    fn remap_expr_signals(
        expr: &HirExpression,
        map: &IndexMap<crate::hir::SignalId, crate::hir::SignalId>,
        vars: &IndexMap<crate::hir::VariableId, crate::hir::VariableId>,
        insts: &IndexMap<String, crate::hir::VariableId>,
    ) -> HirExpression {
        use crate::hir::HirExpression as E;
        let r = |e: &HirExpression| Self::remap_expr_signals(e, map, vars, insts);
        match expr {
            E::Signal(id) => E::Signal(map.get(id).copied().unwrap_or(*id)),
            // Instances unrolled from a generate-for body get one variable per
            // iteration; reads of them were bound to the template's variable
            // when the body was built once. Threaded through THIS walker rather
            // than a parallel copy of it: a second recursive match over the
            // expression tree would silently miss whichever node kinds it
            // forgot, and the miss looks like a correct build.
            E::Variable(id) => E::Variable(vars.get(id).copied().unwrap_or(*id)),
            // `m.result` inside a generate-for body: the body is built once,
            // before any instance named `m` exists, so the reference lands here
            // as an unresolved identifier. Each unrolled iteration binds that
            // name to its OWN instance's variable.
            E::GenericParam(n) if insts.contains_key(n) => E::Variable(insts[n]),
            E::Binary(bin) => E::Binary(crate::hir::HirBinaryExpr {
                op: bin.op.clone(),
                left: Box::new(r(&bin.left)),
                right: Box::new(r(&bin.right)),
                is_trait_op: bin.is_trait_op,
                impl_style: bin.impl_style,
            }),
            E::Unary(u) => E::Unary(crate::hir::HirUnaryExpr {
                op: u.op.clone(),
                operand: Box::new(r(&u.operand)),
            }),
            E::Call(c) => {
                let mut nc = c.clone();
                nc.args = c.args.iter().map(&r).collect();
                E::Call(nc)
            }
            E::Index(base, idx) => E::Index(Box::new(r(base)), Box::new(r(idx))),
            E::Range(base, hi, lo) => E::Range(Box::new(r(base)), Box::new(r(hi)), Box::new(r(lo))),
            E::FieldAccess { base, field } => E::FieldAccess {
                base: Box::new(r(base)),
                field: field.clone(),
            },
            E::ArrayRepeat { value, count } => E::ArrayRepeat {
                value: Box::new(r(value)),
                count: Box::new(r(count)),
            },
            E::Concat(es) => E::Concat(es.iter().map(&r).collect()),
            E::Ternary {
                condition,
                true_expr,
                false_expr,
            } => E::Ternary {
                condition: Box::new(r(condition)),
                true_expr: Box::new(r(true_expr)),
                false_expr: Box::new(r(false_expr)),
            },
            E::TupleLiteral(es) => E::TupleLiteral(es.iter().map(&r).collect()),
            E::ArrayLiteral(es) => E::ArrayLiteral(es.iter().map(&r).collect()),
            E::If(if_expr) => {
                let mut ni = if_expr.clone();
                ni.condition = Box::new(r(&if_expr.condition));
                ni.then_expr = Box::new(r(&if_expr.then_expr));
                ni.else_expr = Box::new(r(&if_expr.else_expr));
                E::If(ni)
            }
            E::Match(m) => {
                let mut nm = m.clone();
                nm.expr = Box::new(r(&m.expr));
                for arm in &mut nm.arms {
                    arm.expr = r(&arm.expr);
                }
                E::Match(nm)
            }
            E::Cast(c) => {
                let mut nc = c.clone();
                nc.expr = Box::new(r(&c.expr));
                E::Cast(nc)
            }
            E::StructLiteral(sl) => {
                let mut nsl = sl.clone();
                for f in &mut nsl.fields {
                    f.value = r(&f.value);
                }
                E::StructLiteral(nsl)
            }
            E::Block {
                statements,
                result_expr,
            } => E::Block {
                // Block statements in expression position are rare (the common
                // shape is `{ expr }` from if-expression branches) — remap the
                // result; statements pass through.
                statements: statements.clone(),
                result_expr: Box::new(r(result_expr)),
            },
            // Leaves: Literal, Port, Constant, GenericParam, EnumVariant,
            // AssociatedConstant
            other => other.clone(),
        }
    }

    /// Rewrite signal references in an lvalue: the base (write target) uses
    /// `write_map`; index/range expressions are READS and use `read_map`.
    fn remap_lvalue_signals(
        lv: &crate::hir::HirLValue,
        write_map: &IndexMap<crate::hir::SignalId, crate::hir::SignalId>,
        read_map: &IndexMap<crate::hir::SignalId, crate::hir::SignalId>,
        vars: &IndexMap<crate::hir::VariableId, crate::hir::VariableId>,
        insts: &IndexMap<String, crate::hir::VariableId>,
    ) -> crate::hir::HirLValue {
        use crate::hir::HirLValue as L;
        match lv {
            L::Signal(id) => L::Signal(write_map.get(id).copied().unwrap_or(*id)),
            L::Index(base, idx) => L::Index(
                Box::new(Self::remap_lvalue_signals(
                    base, write_map, read_map, vars, insts,
                )),
                Self::remap_expr_signals(idx, read_map, vars, insts),
            ),
            L::Range(base, lo, hi) => L::Range(
                Box::new(Self::remap_lvalue_signals(
                    base, write_map, read_map, vars, insts,
                )),
                Self::remap_expr_signals(lo, read_map, vars, insts),
                Self::remap_expr_signals(hi, read_map, vars, insts),
            ),
            L::FieldAccess { base, field } => L::FieldAccess {
                base: Box::new(Self::remap_lvalue_signals(
                    base, write_map, read_map, vars, insts,
                )),
                field: field.clone(),
            },
            other => other.clone(),
        }
    }

    /// Substitute const parameters AND remap port IDs in a statement
    fn substitute_statement_with_ports(
        &self,
        stmt: &crate::hir::HirStatement,
        const_args: &IndexMap<String, ConstValue>,
        port_id_map: &IndexMap<crate::hir::PortId, crate::hir::PortId>,
    ) -> crate::hir::HirStatement {
        use crate::hir::HirStatement;

        match stmt {
            HirStatement::Assignment(assign) => {
                let mut new_assign = assign.clone();
                // BUG #28 FIX: Substitute const params in BOTH LHS and RHS
                new_assign.lhs = self.substitute_lvalue(&assign.lhs, const_args);
                new_assign.rhs = self.substitute_expr(&assign.rhs, const_args);
                // CRITICAL: Remap port IDs in assignment
                new_assign.lhs = self.remap_lvalue_ports(&new_assign.lhs, port_id_map);
                new_assign.rhs = self.remap_expr_ports(&new_assign.rhs, port_id_map);
                HirStatement::Assignment(new_assign)
            }
            HirStatement::If(if_stmt) => {
                let mut new_if = if_stmt.clone();
                new_if.condition = self.substitute_expr(&if_stmt.condition, const_args);
                // CRITICAL: Remap port IDs in condition!
                new_if.condition = self.remap_expr_ports(&new_if.condition, port_id_map);
                new_if.then_statements = if_stmt
                    .then_statements
                    .iter()
                    .map(|s| self.substitute_statement_with_ports(s, const_args, port_id_map))
                    .collect();
                new_if.else_statements = if_stmt.else_statements.as_ref().map(|stmts| {
                    stmts
                        .iter()
                        .map(|s| self.substitute_statement_with_ports(s, const_args, port_id_map))
                        .collect()
                });
                HirStatement::If(new_if)
            }
            HirStatement::Match(match_stmt) => {
                let mut new_match = match_stmt.clone();
                new_match.expr = self.substitute_expr(&match_stmt.expr, const_args);
                // CRITICAL: Remap port IDs in match expression
                new_match.expr = self.remap_expr_ports(&new_match.expr, port_id_map);
                // Substitute in all match arms
                new_match.arms = match_stmt
                    .arms
                    .iter()
                    .map(|arm| {
                        let mut new_arm = arm.clone();
                        new_arm.statements = arm
                            .statements
                            .iter()
                            .map(|s| {
                                self.substitute_statement_with_ports(s, const_args, port_id_map)
                            })
                            .collect();
                        new_arm
                    })
                    .collect();
                HirStatement::Match(new_match)
            }
            HirStatement::Let(let_stmt) => {
                let mut new_let = let_stmt.clone();
                new_let.value = self.substitute_expr(&let_stmt.value, const_args);
                // CRITICAL: Remap port IDs in let value
                new_let.value = self.remap_expr_ports(&new_let.value, port_id_map);
                new_let.var_type = self.substitute_type(
                    &let_stmt.var_type,
                    &Instantiation {
                        entity_name: String::new(),
                        entity_id: crate::hir::EntityId(0),
                        type_args: IndexMap::new(),
                        const_args: const_args.clone(),
                        intent_args: IndexMap::new(),
                    },
                );
                HirStatement::Let(new_let)
            }
            // Block statement - recursively substitute statements inside the block
            // BUG #242 FIX: Block statements were previously falling through to the default case,
            // which caused generic parameters inside match arms to not be substituted.
            // Example: PRECHARGE_CYCLES in `match state { Precharge => { if timer > PRECHARGE_CYCLES ... } }`
            HirStatement::Block(stmts) => {
                let substituted_stmts = stmts
                    .iter()
                    .map(|s| self.substitute_statement_with_ports(s, const_args, port_id_map))
                    .collect();
                HirStatement::Block(substituted_stmts)
            }
            HirStatement::For(for_stmt) => {
                let mut new_for = for_stmt.clone();
                new_for.range.start = self.substitute_expr(&for_stmt.range.start, const_args);
                new_for.range.start = self.remap_expr_ports(&new_for.range.start, port_id_map);
                new_for.range.end = self.substitute_expr(&for_stmt.range.end, const_args);
                new_for.range.end = self.remap_expr_ports(&new_for.range.end, port_id_map);
                if let Some(step) = &for_stmt.range.step {
                    let mut new_step = self.substitute_expr(step, const_args);
                    new_step = self.remap_expr_ports(&new_step, port_id_map);
                    new_for.range.step = Some(Box::new(new_step));
                }
                new_for.body = for_stmt
                    .body
                    .iter()
                    .map(|s| self.substitute_statement_with_ports(s, const_args, port_id_map))
                    .collect();
                HirStatement::For(new_for)
            }
            HirStatement::Return(Some(expr)) => {
                let mut new_expr = self.substitute_expr(expr, const_args);
                new_expr = self.remap_expr_ports(&new_expr, port_id_map);
                HirStatement::Return(Some(new_expr))
            }
            HirStatement::Expression(expr) => {
                let mut new_expr = self.substitute_expr(expr, const_args);
                new_expr = self.remap_expr_ports(&new_expr, port_id_map);
                HirStatement::Expression(new_expr)
            }
            HirStatement::Assert(assert_stmt) => {
                let mut new_assert = assert_stmt.clone();
                let condition = self.substitute_expr(&assert_stmt.condition, const_args);
                new_assert.condition = self.remap_expr_ports(&condition, port_id_map);
                HirStatement::Assert(new_assert)
            }
            HirStatement::Assume(assume_stmt) => {
                let mut new_assume = assume_stmt.clone();
                let condition = self.substitute_expr(&assume_stmt.condition, const_args);
                new_assume.condition = self.remap_expr_ports(&condition, port_id_map);
                HirStatement::Assume(new_assume)
            }
            HirStatement::Cover(cover_stmt) => {
                let mut new_cover = cover_stmt.clone();
                let condition = self.substitute_expr(&cover_stmt.condition, const_args);
                new_cover.condition = self.remap_expr_ports(&condition, port_id_map);
                HirStatement::Cover(new_cover)
            }
            // Other statement types pass through (for now)
            _ => stmt.clone(),
        }
    }

    /// Create a const evaluator with current constants and enums registered
    fn create_evaluator_with_constants(&self) -> ConstEvaluator {
        let mut eval = ConstEvaluator::new();
        // Register enums for enum variant resolution AND module-level constants
        // BUG #170 FIX: Module-level constants like IEEE754_32 need to be registered
        // for const generic argument evaluation to work correctly
        if let Some(hir) = self.hir {
            self.register_enums_to_evaluator(&mut eval, hir);
            // BUG #179 FIX: Only register constants from GLOBAL impl blocks (EntityId(0))
            // Entity-specific constants (like W, E, M in impl FpAdd<F>) have IDs that may
            // collide with global constants (like MODE_SYSTOLIC). If we register all constants
            // from all impl blocks, entity-specific constants can overwrite global constants.
            // Entity-specific constants should only be used when processing that entity.
            // BUG #232: Global impl now uses EntityId::GLOBAL_IMPL
            for impl_block in &hir.implementations {
                if impl_block.entity == crate::hir::EntityId::GLOBAL_IMPL {
                    eval.register_constants(&impl_block.constants);
                }
            }
        }
        // BUG #171 FIX: Register specialized constants LAST so they take precedence
        // over the original unspecialized constants from HIR impl blocks.
        // This ensures `const E: nat = F.exponent_bits` evaluates to `8` (specialized)
        // rather than `F.exponent_bits` (unspecialized).
        //
        // BUG #172 FIX: When modules are merged, constants from different modules
        // may have colliding IDs. Constants that couldn't be converted to numeric
        // literals (like FloatFormat structs) get value Literal(Integer(0)), which
        // would incorrectly overwrite valid numeric constants with the same ID.
        // Solution: Only register constants that have valid numeric values, skip
        // struct literals that were converted to 0.
        for c in &self.current_constants {
            // Skip constants that are struct literals that failed conversion
            // (they become Literal(Integer(0)) but shouldn't override actual values)
            let is_failed_struct_conversion = matches!(
                &c.value,
                HirExpression::Literal(crate::hir::HirLiteral::Integer(0))
            ) && matches!(
                &c.const_type,
                HirType::Custom(_) // FloatFormat and other custom types
            );

            if !is_failed_struct_conversion {
                eval.register_constant(c.id, c.value.clone());
                eval.register_named_constant(c.name.clone(), c.value.clone());
            }
        }
        eval
    }

    /// Extract and register enum types from HIR to a const evaluator
    fn register_enums_to_evaluator(&self, eval: &mut ConstEvaluator, hir: &Hir) {
        for user_type in &hir.user_defined_types {
            if let HirType::Enum(enum_type) = &user_type.type_def {
                eval.register_enum(enum_type.as_ref().clone());
            }
        }
    }

    /// Resolve a custom type to its actual definition
    fn resolve_custom_type(&self, ty: &HirType) -> HirType {
        match ty {
            HirType::Custom(name) => {
                // Look up the type in HIR's user-defined types
                if let Some(hir) = self.hir {
                    for user_type in &hir.user_defined_types {
                        if user_type.name == *name {
                            // Found it - return the type definition
                            // Don't recursively resolve to avoid infinite loops
                            return user_type.type_def.clone();
                        }
                    }

                    // Also check type aliases
                    for type_alias in &hir.type_aliases {
                        if type_alias.name == *name {
                            // Recursively resolve type aliases
                            return self.resolve_custom_type(&type_alias.target_type);
                        }
                    }
                }
                // Type not found - return as-is
                ty.clone()
            }
            // For non-custom types, return as-is
            _ => ty.clone(),
        }
    }

    /// Map a binary operator to its corresponding trait name
    fn operator_to_trait_name(op: &crate::hir::HirBinaryOp) -> Option<&'static str> {
        use crate::hir::HirBinaryOp;
        match op {
            HirBinaryOp::Add => Some("Add"),
            HirBinaryOp::Sub => Some("Sub"),
            HirBinaryOp::Mul => Some("Mul"),
            HirBinaryOp::Div => Some("Div"),
            HirBinaryOp::Mod => Some("Mod"),
            HirBinaryOp::Less => Some("Ord"),
            HirBinaryOp::LessEqual => Some("Ord"),
            HirBinaryOp::Greater => Some("Ord"),
            HirBinaryOp::GreaterEqual => Some("Ord"),
            HirBinaryOp::Equal => Some("Eq"),
            HirBinaryOp::NotEqual => Some("Eq"),
            // Bitwise and logical operators don't use traits
            _ => None,
        }
    }

    /// Check if a type has a trait implementation for the given trait name
    fn has_trait_impl_for_type(&self, ty: &HirType, trait_name: &str) -> bool {
        let Some(hir) = self.hir else {
            return false;
        };

        // Resolve the type to handle type aliases
        let resolved_type = self.resolve_custom_type(ty);

        for trait_impl in &hir.trait_implementations {
            if trait_impl.trait_name != trait_name {
                continue;
            }

            match &trait_impl.target {
                crate::hir::TraitImplTarget::Type(impl_type) => {
                    // Check if types match (simple comparison for now)
                    if Self::types_match(&resolved_type, impl_type) {
                        return true;
                    }
                }
                crate::hir::TraitImplTarget::Entity(_) => {
                    // Entity trait impls are handled separately
                }
            }
        }

        false
    }

    /// Check if two types match (for trait impl lookup)
    fn types_match(ty1: &HirType, ty2: &HirType) -> bool {
        match (ty1, ty2) {
            (HirType::Float32, HirType::Float32) => true,
            (HirType::Float16, HirType::Float16) => true,
            (HirType::Float64, HirType::Float64) => true,
            (HirType::Custom(n1), HirType::Custom(n2)) => n1 == n2,
            (HirType::Bit(w1), HirType::Bit(w2)) => w1 == w2,
            (HirType::Nat(w1), HirType::Nat(w2)) => w1 == w2,
            // Add more type matching as needed
            _ => false,
        }
    }

    /// Infer the type of an expression (limited, for trait detection)
    fn infer_expr_type(&self, expr: &HirExpression) -> Option<HirType> {
        match expr {
            HirExpression::Cast(cast_expr) => Some(cast_expr.target_type.clone()),
            HirExpression::Literal(lit) => match lit {
                crate::hir::HirLiteral::Integer(_) => None, // Could be various integer types
                crate::hir::HirLiteral::Float(_) => Some(HirType::Float32),
                crate::hir::HirLiteral::Boolean(_) => Some(HirType::Bool),
                _ => None,
            },
            HirExpression::Binary(bin) => {
                // For binary expressions, the result type is typically the operand type
                self.infer_expr_type(&bin.left)
                    .or_else(|| self.infer_expr_type(&bin.right))
            }
            HirExpression::Call(call) => {
                // Look up function return type
                if let Some(hir) = self.hir {
                    for func in &hir.functions {
                        if func.name == call.function {
                            return func.return_type.clone();
                        }
                    }
                    // Check in implementations
                    for impl_block in &hir.implementations {
                        for func in &impl_block.functions {
                            if func.name == call.function {
                                return func.return_type.clone();
                            }
                        }
                    }
                }
                None
            }
            // Variable types require context - can't infer here
            _ => None,
        }
    }

    /// Substitute type parameters in a type
    #[allow(clippy::only_used_in_recursion)]
    fn substitute_type(&self, ty: &HirType, instantiation: &Instantiation) -> HirType {
        match ty {
            // Custom type might be a type parameter
            HirType::Custom(name) => {
                if let Some(concrete_ty) = instantiation.type_args.get(name) {
                    // A parameter bound to ITSELF (`T -> T`) would recurse
                    // forever here, and an infinite recursion in a compiler is
                    // a stack overflow with no diagnostic at all. Callers are
                    // expected not to build such a binding; this makes it
                    // terminate regardless of who does.
                    if matches!(concrete_ty, HirType::Custom(n) if n == name) {
                        return self.resolve_custom_type(ty);
                    }
                    // Recursively substitute and resolve the concrete type
                    let substituted = self.substitute_type(concrete_ty, instantiation);
                    // Resolve custom types to their definitions
                    self.resolve_custom_type(&substituted)
                } else {
                    // Not a type parameter - try to resolve as a user-defined type
                    self.resolve_custom_type(ty)
                }
            }

            // Array: recursively substitute element type
            HirType::Array(elem, size) => {
                let elem_substituted = self.substitute_type(elem, instantiation);
                // Also resolve any custom types in the element
                let elem_resolved = self.resolve_custom_type(&elem_substituted);
                HirType::Array(Box::new(elem_resolved), *size)
            }

            // Parametric types: evaluate to concrete types
            // BUG #169 FIX: Handle fp<F> where F is a FloatFormat const generic
            HirType::FpParametric { format } => {
                // Evaluate format expression to get concrete bit width
                let mut eval = self.create_evaluator_with_constants();
                eval.bind_all(instantiation.const_args.clone());

                match eval.eval(format) {
                    Ok(value) => {
                        // Handle both direct nat values and FloatFormat values
                        if let Some(n) = value.as_nat() {
                            // Direct bit width specification
                            HirType::Bit(n as u32)
                        } else if let crate::const_eval::ConstValue::FloatFormat(fmt) = value {
                            // FloatFormat struct - extract total_bits
                            HirType::Bit(fmt.total_bits as u32)
                        } else {
                            ty.clone()
                        }
                    }
                    Err(_) => ty.clone(),
                }
            }

            HirType::FixedParametric {
                width,
                frac,
                signed,
            } => {
                let mut eval = self.create_evaluator_with_constants();
                eval.bind_all(instantiation.const_args.clone());

                if let (Ok(w), Ok(_f), Ok(s)) =
                    (eval.eval(width), eval.eval(frac), eval.eval(signed))
                {
                    if let Some(width_val) = w.as_nat() {
                        // BUG FIX #247: Preserve signedness of fixed-point types
                        // If signed=true, use Int (signed) instead of Bit (unsigned)
                        let is_signed = s.as_bool().unwrap_or(false);
                        if is_signed {
                            HirType::Int(width_val as u32)
                        } else {
                            HirType::Bit(width_val as u32)
                        }
                    } else {
                        ty.clone()
                    }
                } else {
                    ty.clone()
                }
            }

            HirType::IntParametric { width, signed } => {
                let mut eval = self.create_evaluator_with_constants();
                eval.bind_all(instantiation.const_args.clone());

                if let (Ok(w), Ok(s)) = (eval.eval(width), eval.eval(signed)) {
                    if let Some(width_val) = w.as_nat() {
                        // BUG FIX #247: Preserve signedness of parametric int types
                        let is_signed = s.as_bool().unwrap_or(false);
                        if is_signed {
                            HirType::Int(width_val as u32)
                        } else {
                            HirType::Bit(width_val as u32)
                        }
                    } else {
                        ty.clone()
                    }
                } else {
                    ty.clone()
                }
            }

            HirType::VecParametric {
                element_type,
                dimension,
            } => {
                let elem_substituted = self.substitute_type(element_type, instantiation);
                let mut eval = self.create_evaluator_with_constants();
                eval.bind_all(instantiation.const_args.clone());

                if let Ok(dim_val) = eval.eval(dimension) {
                    if let Some(n) = dim_val.as_nat() {
                        HirType::Array(Box::new(elem_substituted), n as u32)
                    } else {
                        ty.clone()
                    }
                } else {
                    ty.clone()
                }
            }

            // BitParam, LogicParam, etc. - parameter names that need substitution
            HirType::BitParam(param_name)
            | HirType::LogicParam(param_name)
            | HirType::IntParam(param_name)
            | HirType::NatParam(param_name) => {
                if let Some(value) = instantiation.const_args.get(param_name) {
                    if let Some(width) = value.as_nat() {
                        match ty {
                            HirType::BitParam(_) => HirType::Bit(width as u32),
                            HirType::LogicParam(_) => HirType::Logic(width as u32),
                            HirType::IntParam(_) => HirType::Int(width as u32),
                            HirType::NatParam(_) => HirType::Nat(width as u32),
                            _ => unreachable!(),
                        }
                    } else {
                        ty.clone()
                    }
                } else {
                    ty.clone()
                }
            }

            // BitExpr, LogicExpr, etc. - expressions that need evaluation
            HirType::BitExpr(expr)
            | HirType::LogicExpr(expr)
            | HirType::IntExpr(expr)
            | HirType::NatExpr(expr) => {
                let mut eval = self.create_evaluator_with_constants();
                eval.bind_all(instantiation.const_args.clone());

                // Substitute expr first
                let subst_expr = self.substitute_expr(expr, &instantiation.const_args);

                if let Ok(value) = eval.eval(&subst_expr) {
                    if let Some(width) = value.as_nat() {
                        match ty {
                            HirType::BitExpr(_) => HirType::Bit(width as u32),
                            HirType::LogicExpr(_) => HirType::Logic(width as u32),
                            HirType::IntExpr(_) => HirType::Int(width as u32),
                            HirType::NatExpr(_) => HirType::Nat(width as u32),
                            _ => unreachable!(),
                        }
                    } else {
                        ty.clone()
                    }
                } else {
                    ty.clone()
                }
            }

            // ArrayExpr - array with expression-based size
            HirType::ArrayExpr(elem_type, size_expr) => {
                let elem_substituted = self.substitute_type(elem_type, instantiation);
                let mut eval = self.create_evaluator_with_constants();
                eval.bind_all(instantiation.const_args.clone());

                let subst_expr = self.substitute_expr(size_expr, &instantiation.const_args);

                if let Ok(value) = eval.eval(&subst_expr) {
                    if let Some(size) = value.as_nat() {
                        HirType::Array(Box::new(elem_substituted), size as u32)
                    } else {
                        ty.clone()
                    }
                } else {
                    ty.clone()
                }
            }

            // Vec types - recursively substitute element type
            HirType::Vec2(elem) | HirType::Vec3(elem) | HirType::Vec4(elem) => {
                let elem_substituted = self.substitute_type(elem, instantiation);
                // Also resolve any custom types in the element
                let elem_resolved = self.resolve_custom_type(&elem_substituted);
                match ty {
                    HirType::Vec2(_) => HirType::Vec2(Box::new(elem_resolved)),
                    HirType::Vec3(_) => HirType::Vec3(Box::new(elem_resolved)),
                    HirType::Vec4(_) => HirType::Vec4(Box::new(elem_resolved)),
                    _ => unreachable!(),
                }
            }

            // Other types pass through unchanged
            _ => ty.clone(),
        }
    }

    /// Substitute const parameters in an expression
    fn substitute_expr(
        &self,
        expr: &HirExpression,
        const_args: &IndexMap<String, ConstValue>,
    ) -> HirExpression {
        match expr {
            // Generic parameter reference - substitute with value
            HirExpression::GenericParam(name) => {
                if let Some(value) = const_args.get(name) {
                    self.const_value_to_expr(value)
                } else {
                    expr.clone()
                }
            }

            // Binary expression - recursively substitute
            HirExpression::Binary(bin) => {
                let left = self.substitute_expr(&bin.left, const_args);
                let right = self.substitute_expr(&bin.right, const_args);

                // Try to evaluate at compile time
                let mut eval = self.create_evaluator_with_constants();
                eval.bind_all(const_args.clone());

                // Determine if this is a trait operation by checking:
                // 1. Does the operator map to a trait?
                // 2. Does the operand type have a trait impl?
                let is_trait_op = if bin.is_trait_op {
                    // Already marked as trait op
                    true
                } else if let Some(trait_name) = Self::operator_to_trait_name(&bin.op) {
                    // Try to infer the operand type and check for trait impl
                    if let Some(operand_type) = self.infer_expr_type(&left) {
                        self.has_trait_impl_for_type(&operand_type, trait_name)
                    } else {
                        false
                    }
                } else {
                    false
                };

                let new_bin = crate::hir::HirBinaryExpr {
                    op: bin.op.clone(),
                    left: Box::new(left.clone()),
                    right: Box::new(right.clone()),
                    is_trait_op,
                    impl_style: bin.impl_style,
                };

                // If we can evaluate, replace with literal
                if let Ok(result) = eval.eval(&HirExpression::Binary(new_bin.clone())) {
                    self.const_value_to_expr(&result)
                } else {
                    HirExpression::Binary(new_bin)
                }
            }

            // If expression - may be intent-based conditional
            // An if-expression's branches are blocks — `if S { a[W-1] } else
            // { a[0] }` puts `a[W-1]` inside one. Without this arm a block fell
            // to the catch-all and was cloned verbatim, so const parameters
            // inside it were never substituted: the condition and everything
            // outside the `if` specialised correctly while the branch bodies
            // kept `W`, which then read as an undefined identifier.
            HirExpression::Block {
                statements,
                result_expr,
            } => HirExpression::Block {
                // Statements in expression position are rare — the common
                // shape is `{ expr }` from an if-branch — so substitute the
                // result and pass statements through, matching what
                // remap_expr_signals does with the same node.
                statements: statements.clone(),
                result_expr: Box::new(self.substitute_expr(result_expr, const_args)),
            },

            HirExpression::If(if_expr) => {
                let cond = self.substitute_expr(&if_expr.condition, const_args);
                let then_expr = self.substitute_expr(&if_expr.then_expr, const_args);
                let else_expr = self.substitute_expr(&if_expr.else_expr, const_args);

                // Try to evaluate condition
                let mut eval = self.create_evaluator_with_constants();
                eval.bind_all(const_args.clone());

                if let Ok(cond_val) = eval.eval(&cond) {
                    if let Some(b) = cond_val.as_bool() {
                        // Condition is known at compile time - select branch
                        return if b { then_expr } else { else_expr };
                    }
                }

                // Condition not compile-time constant, keep if expression
                HirExpression::If(crate::hir::HirIfExpr {
                    condition: Box::new(cond),
                    then_expr: Box::new(then_expr),
                    else_expr: Box::new(else_expr),
                })
            }

            // Field access - might be intent field or struct field access
            HirExpression::FieldAccess { base, field } => {
                // First, try to evaluate the ORIGINAL expression with bindings
                // This handles cases like F.total_bits where F is bound to FloatFormat
                let mut eval = self.create_evaluator_with_constants();
                eval.bind_all(const_args.clone());

                // Try evaluating the original expression directly
                if let Ok(result) = eval.eval(expr) {
                    return self.const_value_to_expr(&result);
                }

                // If direct evaluation failed, try substituting the base and evaluating again
                let base_subst = self.substitute_expr(base, const_args);
                let field_expr = HirExpression::FieldAccess {
                    base: Box::new(base_subst.clone()),
                    field: field.clone(),
                };

                if let Ok(result) = eval.eval(&field_expr) {
                    self.const_value_to_expr(&result)
                } else {
                    field_expr
                }
            }

            // Index expression - recursively substitute base and index
            // BUG #30 FIX: Array index expressions need const param substitution
            // Example: mem[rd_ptr % DEPTH] where DEPTH is a const generic
            HirExpression::Index(base, index) => {
                let base_subst = self.substitute_expr(base, const_args);
                let index_subst = self.substitute_expr(index, const_args);
                HirExpression::Index(Box::new(base_subst), Box::new(index_subst))
            }

            // Range expression - recursively substitute base, high, and low
            HirExpression::Range(base, high, low) => {
                let base_subst = self.substitute_expr(base, const_args);
                let high_subst = self.substitute_expr(high, const_args);
                let low_subst = self.substitute_expr(low, const_args);
                HirExpression::Range(
                    Box::new(base_subst),
                    Box::new(high_subst),
                    Box::new(low_subst),
                )
            }

            // Constant reference - try to resolve using evaluator
            // BUG #176 FIX: Constants like M = ConstantId(2) need to be resolved to their
            // literal values when used in signal initial expressions like a[W-2:M].
            // The evaluator has proper bindings from current_constants and const_args.
            HirExpression::Constant(id) => {
                // First, look up in current_constants (which has specialized values)
                if let Some(c) = self.current_constants.iter().find(|c| c.id == *id) {
                    // If the value is already a literal, return it directly
                    if let HirExpression::Literal(_) = &c.value {
                        return c.value.clone();
                    }
                }

                let mut eval = self.create_evaluator_with_constants();
                eval.bind_all(const_args.clone());
                match eval.eval(expr) {
                    Ok(result) => self.const_value_to_expr(&result),
                    Err(_) => expr.clone(),
                }
            }

            // Ternary expression - substitute in all three parts
            // BUG #180 FIX: Ternary expressions (cond ? true : false) need recursion
            HirExpression::Ternary {
                condition,
                true_expr,
                false_expr,
            } => {
                let cond = self.substitute_expr(condition, const_args);
                let true_e = self.substitute_expr(true_expr, const_args);
                let false_e = self.substitute_expr(false_expr, const_args);

                // Try to evaluate condition
                let mut eval = self.create_evaluator_with_constants();
                eval.bind_all(const_args.clone());

                if let Ok(cond_val) = eval.eval(&cond) {
                    if let Some(b) = cond_val.as_bool() {
                        // Condition is known at compile time - select branch
                        return if b { true_e } else { false_e };
                    }
                }

                // Condition not compile-time constant, keep ternary expression
                HirExpression::Ternary {
                    condition: Box::new(cond),
                    true_expr: Box::new(true_e),
                    false_expr: Box::new(false_e),
                }
            }

            // Concat expression - substitute in all elements
            // BUG #181 FIX: Concat elements need generic param substitution
            HirExpression::Concat(elements) => {
                let substituted: Vec<_> = elements
                    .iter()
                    .map(|e| self.substitute_expr(e, const_args))
                    .collect();
                HirExpression::Concat(substituted)
            }

            // ArrayRepeat expression - substitute in both count and value
            // BUG #181 FIX: ArrayRepeat needs generic param substitution for count
            // E.g., {E{1'b1}} where E is a const generic parameter
            HirExpression::ArrayRepeat { count, value } => {
                let count_subst = self.substitute_expr(count, const_args);
                let value_subst = self.substitute_expr(value, const_args);
                HirExpression::ArrayRepeat {
                    count: Box::new(count_subst),
                    value: Box::new(value_subst),
                }
            }

            // BUG #208 FIX: StructLiteral expression - substitute generic_args and field values
            // Example: FpAdd<F> { a, b, result } where F is bound to IEEE754_32 (fp32)
            // The generic_args need to be substituted so the correct specialized entity is used.
            HirExpression::StructLiteral(struct_lit) => {
                // Substitute generic_args
                let substituted_generic_args: Vec<_> = struct_lit
                    .generic_args
                    .iter()
                    .map(|arg| self.substitute_expr(arg, const_args))
                    .collect();

                // Substitute field values
                let substituted_fields: Vec<_> = struct_lit
                    .fields
                    .iter()
                    .map(|field| crate::hir::HirStructFieldInit {
                        name: field.name.clone(),
                        value: self.substitute_expr(&field.value, const_args),
                    })
                    .collect();

                HirExpression::StructLiteral(crate::hir::HirStructLiteral {
                    type_name: struct_lit.type_name.clone(),
                    generic_args: substituted_generic_args,
                    fields: substituted_fields,
                })
            }

            // A cast's target width may name a parameter: `(WIDTH)'b0` is
            // `Cast(0, bit<WIDTH>)`. Without these arms the cast fell to the
            // catch-all, so the specialized module kept an unresolved
            // `bit<WIDTH>` and the sized zero lost its width.
            HirExpression::Cast(cast) => HirExpression::Cast(crate::hir::HirCastExpr {
                expr: Box::new(self.substitute_expr(&cast.expr, const_args)),
                target_type: self.substitute_width_type(&cast.target_type, const_args),
            }),
            HirExpression::Unary(unary) => HirExpression::Unary(crate::hir::HirUnaryExpr {
                op: unary.op.clone(),
                operand: Box::new(self.substitute_expr(&unary.operand, const_args)),
            }),
            HirExpression::Call(call) => {
                let mut new_call = call.clone();
                new_call.args = call
                    .args
                    .iter()
                    .map(|a| self.substitute_expr(a, const_args))
                    .collect();
                // `fast_sqrt<F>(x)` in `FpSqrt<F>`: the specialization
                // passes its own format on, not the parameter's name
                new_call.type_args = call
                    .type_args
                    .iter()
                    .map(|t| self.substitute_width_type(t, const_args))
                    .collect();
                new_call.named_type_args = call
                    .named_type_args
                    .iter()
                    .map(|(n, t)| (n.clone(), self.substitute_width_type(t, const_args)))
                    .collect();
                HirExpression::Call(new_call)
            }
            // A match arm's value can be a const parameter (`5 => MR5,`).
            // Without this arm the match fell to the catch-all, so the
            // specialised module kept `MR5`, which then read as an undefined
            // identifier in MIR.
            HirExpression::Match(match_expr) => HirExpression::Match(crate::hir::HirMatchExpr {
                expr: Box::new(self.substitute_expr(&match_expr.expr, const_args)),
                arms: match_expr
                    .arms
                    .iter()
                    .map(|arm| crate::hir::HirMatchArmExpr {
                        pattern: arm.pattern.clone(),
                        guard: arm
                            .guard
                            .as_ref()
                            .map(|g| self.substitute_expr(g, const_args)),
                        expr: self.substitute_expr(&arm.expr, const_args),
                    })
                    .collect(),
                mux_style: match_expr.mux_style,
            }),

            // Other expressions pass through
            _ => expr.clone(),
        }
    }

    /// Resolve a width-expression type (`bit<W * 2>`, `nat<N>`, ...) whose
    /// expression names const parameters, given just the const arguments.
    fn substitute_width_type(
        &self,
        ty: &HirType,
        const_args: &IndexMap<String, ConstValue>,
    ) -> HirType {
        let expr = match ty {
            HirType::BitExpr(e)
            | HirType::LogicExpr(e)
            | HirType::IntExpr(e)
            | HirType::NatExpr(e) => e,
            _ => return ty.clone(),
        };
        let subst_expr = self.substitute_expr(expr, const_args);
        let mut eval = self.create_evaluator_with_constants();
        eval.bind_all(const_args.clone());
        match eval.eval(&subst_expr).ok().and_then(|v| v.as_nat()) {
            Some(width) => match ty {
                HirType::BitExpr(_) => HirType::Bit(width as u32),
                HirType::LogicExpr(_) => HirType::Logic(width as u32),
                HirType::IntExpr(_) => HirType::Int(width as u32),
                _ => HirType::Nat(width as u32),
            },
            None => match ty {
                HirType::BitExpr(_) => HirType::BitExpr(Box::new(subst_expr)),
                HirType::LogicExpr(_) => HirType::LogicExpr(Box::new(subst_expr)),
                HirType::IntExpr(_) => HirType::IntExpr(Box::new(subst_expr)),
                _ => HirType::NatExpr(Box::new(subst_expr)),
            },
        }
    }

    /// Convert ConstValue to HirExpression
    fn const_value_to_expr(&self, value: &ConstValue) -> HirExpression {
        match value {
            ConstValue::Nat(n) => {
                HirExpression::Literal(crate::hir::HirLiteral::Integer(*n as u64))
            }
            ConstValue::Int(i) => {
                HirExpression::Literal(crate::hir::HirLiteral::Integer(*i as u64))
            }
            ConstValue::Bool(b) => HirExpression::Literal(crate::hir::HirLiteral::Boolean(*b)),
            ConstValue::String(s) => {
                HirExpression::Literal(crate::hir::HirLiteral::String(s.clone()))
            }
            ConstValue::Float(f) => HirExpression::Literal(crate::hir::HirLiteral::Float(*f)),
            // BUG #127 FIX: Convert FloatFormat back to StructLiteral
            // This is critical because FloatFormat constants like IEEE754_32 need to be
            // preserved as StructLiterals so they can be re-evaluated correctly.
            ConstValue::FloatFormat(ff) => {
                use crate::hir::{HirLiteral, HirStructFieldInit, HirStructLiteral};
                HirExpression::StructLiteral(HirStructLiteral {
                    type_name: "FloatFormatImpl".to_string(),
                    generic_args: vec![],
                    fields: vec![
                        HirStructFieldInit {
                            name: "total_bits".to_string(),
                            value: HirExpression::Literal(HirLiteral::Integer(
                                ff.total_bits as u64,
                            )),
                        },
                        HirStructFieldInit {
                            name: "exponent_bits".to_string(),
                            value: HirExpression::Literal(HirLiteral::Integer(
                                ff.exponent_bits as u64,
                            )),
                        },
                        HirStructFieldInit {
                            name: "mantissa_bits".to_string(),
                            value: HirExpression::Literal(HirLiteral::Integer(
                                ff.mantissa_bits as u64,
                            )),
                        },
                        HirStructFieldInit {
                            name: "bias".to_string(),
                            value: HirExpression::Literal(HirLiteral::Integer(ff.bias as u64)),
                        },
                    ],
                })
            }
            _ => {
                // Complex values can't be directly converted
                HirExpression::Literal(crate::hir::HirLiteral::Integer(0))
            }
        }
    }

    /// Evaluate intent-based conditional and select implementation
    pub fn evaluate_intent_conditional(
        &self,
        expr: &HirExpression,
        intent: &IntentValue,
    ) -> HirExpression {
        match expr {
            HirExpression::If(if_expr) => {
                // Check if condition references intent
                if self.is_intent_condition(&if_expr.condition, intent) {
                    // Evaluate condition with intent values
                    let mut eval = self.create_evaluator_with_constants();

                    // Bind intent fields
                    for (field_name, field_value) in &intent.fields {
                        eval.bind(field_name.clone(), field_value.clone());
                    }

                    if let Ok(cond_result) = eval.eval(&if_expr.condition) {
                        if let Some(b) = cond_result.as_bool() {
                            // Select branch based on condition
                            return if b {
                                self.evaluate_intent_conditional(&if_expr.then_expr, intent)
                            } else {
                                self.evaluate_intent_conditional(&if_expr.else_expr, intent)
                            };
                        }
                    }
                }

                // Not intent-based or can't evaluate - recurse
                let cond = self.evaluate_intent_conditional(&if_expr.condition, intent);
                let then_expr = self.evaluate_intent_conditional(&if_expr.then_expr, intent);
                let else_expr = self.evaluate_intent_conditional(&if_expr.else_expr, intent);

                HirExpression::If(crate::hir::HirIfExpr {
                    condition: Box::new(cond),
                    then_expr: Box::new(then_expr),
                    else_expr: Box::new(else_expr),
                })
            }
            _ => expr.clone(),
        }
    }

    /// Check if expression is an intent-based condition
    fn is_intent_condition(&self, expr: &HirExpression, _intent: &IntentValue) -> bool {
        match expr {
            HirExpression::Binary(bin) => {
                // Check if either side references intent
                self.references_intent(&bin.left) || self.references_intent(&bin.right)
            }
            HirExpression::FieldAccess { base, .. } => self.references_intent(base),
            _ => false,
        }
    }

    /// Check if expression references intent parameter
    #[allow(clippy::only_used_in_recursion)]
    fn references_intent(&self, expr: &HirExpression) -> bool {
        match expr {
            HirExpression::GenericParam(name) => {
                // Check if this is an intent parameter (conventionally named I)
                name == "I" || name.ends_with("_INTENT")
            }
            HirExpression::FieldAccess { base, .. } => self.references_intent(base),
            HirExpression::Binary(bin) => {
                self.references_intent(&bin.left) || self.references_intent(&bin.right)
            }
            _ => false,
        }
    }

    /// Find the instantiation that matches a given instance
    fn find_matching_instantiation<'a>(
        &self,
        entity: &HirEntity,
        instance: &crate::hir::HirInstance,
        instantiations: &'a [Instantiation],
    ) -> Option<&'a Instantiation> {
        // Evaluate instance's generic arguments
        let mut const_args = IndexMap::new();
        // Use helper to create evaluator with constants AND enums registered
        // BUG #168 FIX: Previously only enums were registered, causing FloatFormat
        // constants like IEEE754_32 to not be found during evaluation
        let mut evaluator = self.create_evaluator_with_constants();

        // Arguments are matched to parameters POSITIONALLY, so the two lists
        // have to describe the same positions. They do not always: an entity
        // declared `Fifo<'wr, 'rd, const WIDTH: nat, const DEPTH: nat>` has four
        // generics, while `inst f = Fifo<'sys, 'other, 8, 16>` arrives carrying
        // only the two VALUE arguments. Zipped straight, 8 pairs with `'wr` and
        // 16 with `'rd`; both are lifetimes, so both are skipped, `const_args`
        // comes out empty, no instantiation matches, and the instance is left
        // pointing at the generic template. The specialization exists — the
        // frontend built `Fifo_16_8` — and nothing ever points at it, so
        // codegen writes no module for the template and the instance dangles.
        //
        // Match against whichever list the arguments actually correspond to,
        // rather than assuming: lifetimes included when the counts say so, and
        // value parameters only when they do not.
        let value_generics: Vec<&crate::hir::HirGeneric> = entity
            .generics
            .iter()
            .filter(|g| {
                !matches!(
                    g.param_type,
                    crate::hir::HirGenericType::ClockDomain
                        | crate::hir::HirGenericType::PowerDomain { .. }
                )
            })
            .collect();
        let positional: Vec<&crate::hir::HirGeneric> =
            if instance.generic_args.len() == entity.generics.len() {
                entity.generics.iter().collect()
            } else {
                value_generics
            };

        for (i, arg) in instance.generic_args.iter().enumerate() {
            if i >= positional.len() {
                break;
            }

            let generic = positional[i];
            if let crate::hir::HirGenericType::Const(_) = generic.param_type {
                if let Ok(value) = evaluator.eval(arg) {
                    const_args.insert(generic.name.clone(), value);
                }
            }
        }

        // Named arguments (`M<P: 1>`) and defaults for every parameter not
        // given, as the collector does when it records the instantiation.
        // Without them `M<P: 1>` matched as if it had no arguments and was
        // pointed at the all-defaults specialization `M_0`, and a partial
        // positional list (`M<1>` on `M<A, B = 4>`) matched nothing and stayed
        // on the unspecialised template.
        for (name, arg) in &instance.named_generic_args {
            let is_const = entity.generics.iter().any(|g| {
                &g.name == name && matches!(g.param_type, crate::hir::HirGenericType::Const(_))
            });
            if is_const {
                if let Ok(value) = evaluator.eval(arg) {
                    const_args.insert(name.clone(), value);
                }
            }
        }
        for generic in &entity.generics {
            if let crate::hir::HirGenericType::Const(_) = generic.param_type {
                if const_args.contains_key(&generic.name) {
                    continue;
                }
                if let Some(ref default_expr) = generic.default_value {
                    if let Ok(value) = evaluator.eval(default_expr) {
                        const_args.insert(generic.name.clone(), value);
                    }
                }
            }
        }

        // Type arguments given at the instance (`G<fp32>`, `G<T: nat[8]>`).
        // Matching on the const arguments alone sent every instance of an
        // entity whose parameters are all types to the first specialization:
        // `G<Wide>` and `G<nat[8]>` both became `G_Wide`.
        let mut type_args: IndexMap<String, String> = IndexMap::new();
        for (i, arg) in instance.generic_args.iter().enumerate() {
            let Some(generic) = positional.get(i) else {
                break;
            };
            if matches!(
                generic.param_type,
                crate::hir::HirGenericType::Type | crate::hir::HirGenericType::TypeWithBounds(_)
            ) {
                if let HirExpression::Cast(cast) = arg {
                    type_args.insert(generic.name.clone(), mangle_type(&cast.target_type));
                }
            }
        }
        for (name, arg) in &instance.named_generic_args {
            let is_type = entity.generics.iter().any(|g| {
                &g.name == name
                    && matches!(
                        g.param_type,
                        crate::hir::HirGenericType::Type
                            | crate::hir::HirGenericType::TypeWithBounds(_)
                    )
            });
            if let (true, HirExpression::Cast(cast)) = (is_type, arg) {
                type_args.insert(name.clone(), mangle_type(&cast.target_type));
            }
        }

        // Find matching instantiation. A type argument the instance does not
        // spell out (one inferred from a port connection) constrains nothing
        // here.
        instantiations.iter().find(|inst| {
            inst.entity_id == entity.id
                && inst.const_args == const_args
                && type_args.iter().all(|(name, mangled)| {
                    inst.type_args
                        .get(name)
                        .is_some_and(|ty| mangle_type(ty) == *mangled)
                })
        })
    }

    /// BUG #239 FIX: Find an instantiation for an entity that uses default generic values.
    /// This is called when an instance has no explicit generic_args but the entity has generics.
    fn find_instantiation_with_defaults<'a>(
        &self,
        entity: &HirEntity,
        instantiations: &'a [Instantiation],
    ) -> Option<&'a Instantiation> {
        // Check if all generics have default values
        let all_have_defaults = entity.generics.iter().all(|g| {
            // Const generics need default values for this to work
            match &g.param_type {
                crate::hir::HirGenericType::Const(_) => g.default_value.is_some(),
                _ => true, // Non-const generics are OK (type inference, etc.)
            }
        });

        if !all_have_defaults {
            return None;
        }

        // Build const_args from default values
        let mut const_args = IndexMap::new();
        let mut evaluator = self.create_evaluator_with_constants();

        for generic in &entity.generics {
            if let crate::hir::HirGenericType::Const(_) = generic.param_type {
                if let Some(ref default_expr) = generic.default_value {
                    if let Ok(value) = evaluator.eval(default_expr) {
                        const_args.insert(generic.name.clone(), value);
                    }
                }
            }
        }

        // Find matching instantiation with these default values
        instantiations
            .iter()
            .find(|inst| inst.entity_id == entity.id && inst.const_args == const_args)
    }

    /// Remap port IDs in an event trigger
    fn remap_event_trigger_ports(
        &self,
        trigger: &crate::hir::HirEventTrigger,
        port_id_map: &IndexMap<crate::hir::PortId, crate::hir::PortId>,
    ) -> crate::hir::HirEventTrigger {
        use crate::hir::{HirEventSignal, HirEventTrigger};

        let new_signal = match &trigger.signal {
            HirEventSignal::Port(old_port_id) => {
                if let Some(&new_port_id) = port_id_map.get(old_port_id) {
                    HirEventSignal::Port(new_port_id)
                } else {
                    // Port not in map - keep old ID (shouldn't happen for well-formed code)
                    trigger.signal.clone()
                }
            }
            HirEventSignal::Signal(_) => {
                // Signal IDs don't change during entity specialization
                trigger.signal.clone()
            }
        };

        HirEventTrigger {
            signal: new_signal,
            edge: trigger.edge.clone(),
        }
    }

    /// Substitute const parameters in an LValue (BUG #28 FIX)
    /// This is needed because LValues can contain index expressions with GenericParam references
    /// Example: mem[wr_ptr % DEPTH] where DEPTH is a const generic parameter
    #[allow(clippy::only_used_in_recursion)]
    fn substitute_lvalue(
        &self,
        lvalue: &crate::hir::HirLValue,
        const_args: &IndexMap<String, ConstValue>,
    ) -> crate::hir::HirLValue {
        use crate::hir::HirLValue;

        match lvalue {
            HirLValue::Index(base, idx) => {
                let new_base = self.substitute_lvalue(base, const_args);
                let new_idx = self.substitute_expr(idx, const_args); // BUG #28 FIX: substitute const params!
                HirLValue::Index(Box::new(new_base), new_idx)
            }
            HirLValue::Range(base, high, low) => {
                let new_base = self.substitute_lvalue(base, const_args);
                let new_high = self.substitute_expr(high, const_args); // BUG #28 FIX: substitute const params!
                let new_low = self.substitute_expr(low, const_args); // BUG #28 FIX: substitute const params!
                HirLValue::Range(Box::new(new_base), new_high, new_low)
            }
            HirLValue::FieldAccess { base, field } => {
                let new_base = self.substitute_lvalue(base, const_args);
                HirLValue::FieldAccess {
                    base: Box::new(new_base),
                    field: field.clone(),
                }
            }
            _ => lvalue.clone(),
        }
    }

    /// Remap port IDs in an LValue
    #[allow(clippy::only_used_in_recursion)]
    fn remap_lvalue_ports(
        &self,
        lvalue: &crate::hir::HirLValue,
        port_id_map: &IndexMap<crate::hir::PortId, crate::hir::PortId>,
    ) -> crate::hir::HirLValue {
        use crate::hir::HirLValue;

        match lvalue {
            HirLValue::Port(old_id) => {
                if let Some(&new_id) = port_id_map.get(old_id) {
                    HirLValue::Port(new_id)
                } else {
                    lvalue.clone()
                }
            }
            HirLValue::Index(base, idx) => {
                let new_base = self.remap_lvalue_ports(base, port_id_map);
                let new_idx = self.remap_expr_ports(idx, port_id_map);
                HirLValue::Index(Box::new(new_base), new_idx)
            }
            HirLValue::Range(base, high, low) => {
                let new_base = self.remap_lvalue_ports(base, port_id_map);
                let new_high = self.remap_expr_ports(high, port_id_map);
                let new_low = self.remap_expr_ports(low, port_id_map);
                HirLValue::Range(Box::new(new_base), new_high, new_low)
            }
            HirLValue::FieldAccess { base, field } => {
                let new_base = self.remap_lvalue_ports(base, port_id_map);
                HirLValue::FieldAccess {
                    base: Box::new(new_base),
                    field: field.clone(),
                }
            }
            _ => lvalue.clone(),
        }
    }

    /// Remap port IDs in an expression
    #[allow(clippy::only_used_in_recursion)]
    fn remap_expr_ports(
        &self,
        expr: &HirExpression,
        port_id_map: &IndexMap<crate::hir::PortId, crate::hir::PortId>,
    ) -> HirExpression {
        match expr {
            HirExpression::Port(old_id) => {
                if let Some(&new_id) = port_id_map.get(old_id) {
                    HirExpression::Port(new_id)
                } else {
                    // Port not in remap map - this can happen for ports from other entities
                    // or for ports that were already remapped. Pass through unchanged.
                    expr.clone()
                }
            }
            HirExpression::Binary(bin) => {
                let left = self.remap_expr_ports(&bin.left, port_id_map);
                let right = self.remap_expr_ports(&bin.right, port_id_map);
                HirExpression::Binary(crate::hir::HirBinaryExpr {
                    op: bin.op.clone(),
                    left: Box::new(left),
                    right: Box::new(right),
                    is_trait_op: bin.is_trait_op,
                    // Preserve impl_style — dropping it re-enabled trait
                    // resolution inside stdlib entity bodies marked
                    // #[impl_style::primitive], causing infinite std_adder
                    // specialization recursion (std_adder_8 → _9 → …).
                    impl_style: bin.impl_style,
                })
            }
            HirExpression::Unary(unary) => {
                let operand = self.remap_expr_ports(&unary.operand, port_id_map);
                HirExpression::Unary(crate::hir::HirUnaryExpr {
                    op: unary.op.clone(),
                    operand: Box::new(operand),
                })
            }
            HirExpression::Index(base, index) => {
                let new_base = self.remap_expr_ports(base, port_id_map);
                let new_index = self.remap_expr_ports(index, port_id_map);
                HirExpression::Index(Box::new(new_base), Box::new(new_index))
            }
            HirExpression::Range(base, high, low) => {
                let new_base = self.remap_expr_ports(base, port_id_map);
                let new_high = self.remap_expr_ports(high, port_id_map);
                let new_low = self.remap_expr_ports(low, port_id_map);
                HirExpression::Range(Box::new(new_base), Box::new(new_high), Box::new(new_low))
            }
            HirExpression::FieldAccess { base, field } => {
                let new_base = self.remap_expr_ports(base, port_id_map);
                HirExpression::FieldAccess {
                    base: Box::new(new_base),
                    field: field.clone(),
                }
            }
            HirExpression::Call(call) => {
                let new_args = call
                    .args
                    .iter()
                    .map(|arg| self.remap_expr_ports(arg, port_id_map))
                    .collect();
                HirExpression::Call(crate::hir::HirCallExpr {
                    function: call.function.clone(),
                    type_args: call.type_args.clone(), // Preserve type args during port remapping
                    named_type_args: call.named_type_args.clone(), // Preserve named type args
                    args: new_args,
                    impl_style: call.impl_style,
                })
            }
            HirExpression::If(if_expr) => {
                let new_cond = self.remap_expr_ports(&if_expr.condition, port_id_map);
                let new_then = self.remap_expr_ports(&if_expr.then_expr, port_id_map);
                let new_else = self.remap_expr_ports(&if_expr.else_expr, port_id_map);
                HirExpression::If(crate::hir::HirIfExpr {
                    condition: Box::new(new_cond),
                    then_expr: Box::new(new_then),
                    else_expr: Box::new(new_else),
                })
            }
            HirExpression::Concat(exprs) => {
                let new_exprs = exprs
                    .iter()
                    .map(|e| self.remap_expr_ports(e, port_id_map))
                    .collect();
                HirExpression::Concat(new_exprs)
            }
            // BUG #180 FIX: Handle Ternary expressions (separate from If expressions)
            HirExpression::Ternary {
                condition,
                true_expr,
                false_expr,
            } => {
                let new_cond = self.remap_expr_ports(condition, port_id_map);
                let new_true = self.remap_expr_ports(true_expr, port_id_map);
                let new_false = self.remap_expr_ports(false_expr, port_id_map);
                HirExpression::Ternary {
                    condition: Box::new(new_cond),
                    true_expr: Box::new(new_true),
                    false_expr: Box::new(new_false),
                }
            }
            // BUG #181 FIX: Handle ArrayRepeat expressions
            HirExpression::ArrayRepeat { count, value } => {
                let new_count = self.remap_expr_ports(count, port_id_map);
                let new_value = self.remap_expr_ports(value, port_id_map);
                HirExpression::ArrayRepeat {
                    count: Box::new(new_count),
                    value: Box::new(new_value),
                }
            }
            // BUG #223 FIX: Handle Cast expressions (e.g., current_magnitude as nat[16])
            // Without this, port IDs inside cast expressions are NOT remapped,
            // causing incorrect port bindings in submodule instances.
            HirExpression::Cast(cast_expr) => {
                let new_inner = self.remap_expr_ports(&cast_expr.expr, port_id_map);
                HirExpression::Cast(crate::hir::HirCastExpr {
                    expr: Box::new(new_inner),
                    target_type: cast_expr.target_type.clone(),
                })
            }
            // BUG #223 FIX: Handle Match expressions
            HirExpression::Match(match_expr) => {
                let new_scrutinee = self.remap_expr_ports(&match_expr.expr, port_id_map);
                let new_arms = match_expr
                    .arms
                    .iter()
                    .map(|arm| crate::hir::HirMatchArmExpr {
                        pattern: arm.pattern.clone(),
                        guard: arm
                            .guard
                            .as_ref()
                            .map(|g| self.remap_expr_ports(g, port_id_map)),
                        expr: self.remap_expr_ports(&arm.expr, port_id_map),
                    })
                    .collect();
                HirExpression::Match(crate::hir::HirMatchExpr {
                    expr: Box::new(new_scrutinee),
                    arms: new_arms,
                    mux_style: match_expr.mux_style,
                })
            }
            // BUG #223 FIX: Handle StructLiteral expressions
            HirExpression::StructLiteral(struct_lit) => {
                let new_fields = struct_lit
                    .fields
                    .iter()
                    .map(|field| crate::hir::HirStructFieldInit {
                        name: field.name.clone(),
                        value: self.remap_expr_ports(&field.value, port_id_map),
                    })
                    .collect();
                let new_generic_args = struct_lit
                    .generic_args
                    .iter()
                    .map(|arg| self.remap_expr_ports(arg, port_id_map))
                    .collect();
                HirExpression::StructLiteral(crate::hir::HirStructLiteral {
                    type_name: struct_lit.type_name.clone(),
                    fields: new_fields,
                    generic_args: new_generic_args,
                })
            }
            // BUG #223 FIX: Handle TupleLiteral expressions
            HirExpression::TupleLiteral(elements) => {
                let new_elements = elements
                    .iter()
                    .map(|e| self.remap_expr_ports(e, port_id_map))
                    .collect();
                HirExpression::TupleLiteral(new_elements)
            }
            // BUG #223 FIX: Handle ArrayLiteral expressions
            HirExpression::ArrayLiteral(elements) => {
                let new_elements = elements
                    .iter()
                    .map(|e| self.remap_expr_ports(e, port_id_map))
                    .collect();
                HirExpression::ArrayLiteral(new_elements)
            }
            // BUG #223 FIX: Handle Block expressions
            HirExpression::Block {
                statements,
                result_expr,
            } => {
                let new_statements = statements
                    .iter()
                    .map(|s| self.remap_statement_ports(s, port_id_map))
                    .collect();
                let new_result = self.remap_expr_ports(result_expr, port_id_map);
                HirExpression::Block {
                    statements: new_statements,
                    result_expr: Box::new(new_result),
                }
            }
            _ => expr.clone(),
        }
    }

    /// Remap port IDs in a statement (helper for Block expression handling)
    fn remap_statement_ports(
        &self,
        stmt: &crate::hir::HirStatement,
        port_id_map: &IndexMap<crate::hir::PortId, crate::hir::PortId>,
    ) -> crate::hir::HirStatement {
        use crate::hir::HirStatement;
        match stmt {
            HirStatement::Assignment(assign) => {
                let mut new_assign = assign.clone();
                new_assign.lhs = self.remap_lvalue_ports(&assign.lhs, port_id_map);
                new_assign.rhs = self.remap_expr_ports(&assign.rhs, port_id_map);
                HirStatement::Assignment(new_assign)
            }
            HirStatement::If(if_stmt) => {
                let mut new_if = if_stmt.clone();
                new_if.condition = self.remap_expr_ports(&if_stmt.condition, port_id_map);
                new_if.then_statements = if_stmt
                    .then_statements
                    .iter()
                    .map(|s| self.remap_statement_ports(s, port_id_map))
                    .collect();
                new_if.else_statements = if_stmt.else_statements.as_ref().map(|stmts| {
                    stmts
                        .iter()
                        .map(|s| self.remap_statement_ports(s, port_id_map))
                        .collect()
                });
                HirStatement::If(new_if)
            }
            HirStatement::Match(match_stmt) => {
                let mut new_match = match_stmt.clone();
                new_match.expr = self.remap_expr_ports(&match_stmt.expr, port_id_map);
                new_match.arms = match_stmt
                    .arms
                    .iter()
                    .map(|arm| {
                        let mut new_arm = arm.clone();
                        new_arm.statements = arm
                            .statements
                            .iter()
                            .map(|s| self.remap_statement_ports(s, port_id_map))
                            .collect();
                        new_arm
                    })
                    .collect();
                HirStatement::Match(new_match)
            }
            HirStatement::Let(let_stmt) => {
                let mut new_let = let_stmt.clone();
                new_let.value = self.remap_expr_ports(&let_stmt.value, port_id_map);
                HirStatement::Let(new_let)
            }
            _ => stmt.clone(),
        }
    }

    /// Collect port IDs referenced in an LValue
    fn collect_port_ids_from_lvalue(
        lval: &crate::hir::HirLValue,
        port_ids: &mut Vec<crate::hir::PortId>,
    ) {
        use crate::hir::HirLValue;
        match lval {
            HirLValue::Port(id) => {
                if !port_ids.contains(id) {
                    port_ids.push(*id);
                }
            }
            HirLValue::Signal(_) => {}
            HirLValue::Variable(_) => {}
            HirLValue::Index(base, index) => {
                Self::collect_port_ids_from_lvalue(base, port_ids);
                Self::collect_port_ids_from_expr(index, port_ids);
            }
            HirLValue::Range(base, high, low) => {
                Self::collect_port_ids_from_lvalue(base, port_ids);
                Self::collect_port_ids_from_expr(high, port_ids);
                Self::collect_port_ids_from_expr(low, port_ids);
            }
            HirLValue::FieldAccess { base, .. } => {
                Self::collect_port_ids_from_lvalue(base, port_ids);
            }
        }
    }

    /// Collect port IDs referenced in an expression
    fn collect_port_ids_from_expr(expr: &HirExpression, port_ids: &mut Vec<crate::hir::PortId>) {
        match expr {
            HirExpression::Port(id) if !port_ids.contains(id) => {
                port_ids.push(*id);
            }
            HirExpression::Binary(bin) => {
                Self::collect_port_ids_from_expr(&bin.left, port_ids);
                Self::collect_port_ids_from_expr(&bin.right, port_ids);
            }
            HirExpression::Unary(unary) => {
                Self::collect_port_ids_from_expr(&unary.operand, port_ids);
            }
            HirExpression::Index(base, index) => {
                Self::collect_port_ids_from_expr(base, port_ids);
                Self::collect_port_ids_from_expr(index, port_ids);
            }
            HirExpression::Range(base, high, low) => {
                Self::collect_port_ids_from_expr(base, port_ids);
                Self::collect_port_ids_from_expr(high, port_ids);
                Self::collect_port_ids_from_expr(low, port_ids);
            }
            HirExpression::If(if_expr) => {
                Self::collect_port_ids_from_expr(&if_expr.condition, port_ids);
                Self::collect_port_ids_from_expr(&if_expr.then_expr, port_ids);
                Self::collect_port_ids_from_expr(&if_expr.else_expr, port_ids);
            }
            HirExpression::Ternary {
                condition,
                true_expr,
                false_expr,
            } => {
                Self::collect_port_ids_from_expr(condition, port_ids);
                Self::collect_port_ids_from_expr(true_expr, port_ids);
                Self::collect_port_ids_from_expr(false_expr, port_ids);
            }
            HirExpression::Concat(exprs) => {
                for e in exprs {
                    Self::collect_port_ids_from_expr(e, port_ids);
                }
            }
            HirExpression::Call(call) => {
                for arg in &call.args {
                    Self::collect_port_ids_from_expr(arg, port_ids);
                }
            }
            // BUG #181 FIX: Handle ArrayRepeat expressions
            HirExpression::ArrayRepeat { count, value } => {
                Self::collect_port_ids_from_expr(count, port_ids);
                Self::collect_port_ids_from_expr(value, port_ids);
            }
            _ => {}
        }
    }

    /// BUG #231 FIX: Collect port IDs referenced in a statement
    fn collect_port_ids_from_statement(
        stmt: &crate::hir::HirStatement,
        port_ids: &mut Vec<crate::hir::PortId>,
    ) {
        use crate::hir::HirStatement;
        match stmt {
            HirStatement::Assignment(assign) => {
                Self::collect_port_ids_from_lvalue(&assign.lhs, port_ids);
                Self::collect_port_ids_from_expr(&assign.rhs, port_ids);
            }
            HirStatement::If(if_stmt) => {
                Self::collect_port_ids_from_expr(&if_stmt.condition, port_ids);
                for s in &if_stmt.then_statements {
                    Self::collect_port_ids_from_statement(s, port_ids);
                }
                if let Some(else_stmts) = &if_stmt.else_statements {
                    for s in else_stmts {
                        Self::collect_port_ids_from_statement(s, port_ids);
                    }
                }
            }
            HirStatement::Match(match_stmt) => {
                Self::collect_port_ids_from_expr(&match_stmt.expr, port_ids);
                for arm in &match_stmt.arms {
                    for s in &arm.statements {
                        Self::collect_port_ids_from_statement(s, port_ids);
                    }
                }
            }
            HirStatement::Let(let_stmt) => {
                Self::collect_port_ids_from_expr(&let_stmt.value, port_ids);
            }
            _ => {}
        }
    }

    /// BUG #207 FIX: Update struct literals in a statement to reference specialized entities
    fn update_struct_literals_in_statement(
        &self,
        stmt: &crate::hir::HirStatement,
        update_map: &IndexMap<String, String>,
        entity_map: &IndexMap<crate::hir::EntityId, HirEntity>,
    ) -> crate::hir::HirStatement {
        use crate::hir::HirStatement;

        match stmt {
            HirStatement::Let(let_stmt) => {
                let mut new_let = let_stmt.clone();
                new_let.value = self.update_struct_literals_in_expression(
                    &let_stmt.value,
                    update_map,
                    entity_map,
                );
                HirStatement::Let(new_let)
            }
            HirStatement::Assignment(assign) => {
                let mut new_assign = assign.clone();
                new_assign.rhs =
                    self.update_struct_literals_in_expression(&assign.rhs, update_map, entity_map);
                HirStatement::Assignment(new_assign)
            }
            HirStatement::If(if_stmt) => {
                let mut new_if = if_stmt.clone();
                new_if.condition = self.update_struct_literals_in_expression(
                    &if_stmt.condition,
                    update_map,
                    entity_map,
                );
                new_if.then_statements = if_stmt
                    .then_statements
                    .iter()
                    .map(|s| self.update_struct_literals_in_statement(s, update_map, entity_map))
                    .collect();
                new_if.else_statements = if_stmt.else_statements.as_ref().map(|stmts| {
                    stmts
                        .iter()
                        .map(|s| {
                            self.update_struct_literals_in_statement(s, update_map, entity_map)
                        })
                        .collect()
                });
                HirStatement::If(new_if)
            }
            HirStatement::Match(match_stmt) => {
                let mut new_match = match_stmt.clone();
                new_match.expr = self.update_struct_literals_in_expression(
                    &match_stmt.expr,
                    update_map,
                    entity_map,
                );
                new_match.arms = match_stmt
                    .arms
                    .iter()
                    .map(|arm| {
                        let mut new_arm = arm.clone();
                        new_arm.statements = arm
                            .statements
                            .iter()
                            .map(|s| {
                                self.update_struct_literals_in_statement(s, update_map, entity_map)
                            })
                            .collect();
                        new_arm
                    })
                    .collect();
                HirStatement::Match(new_match)
            }
            HirStatement::For(for_stmt) => {
                let mut new_for = for_stmt.clone();
                new_for.body = for_stmt
                    .body
                    .iter()
                    .map(|s| self.update_struct_literals_in_statement(s, update_map, entity_map))
                    .collect();
                HirStatement::For(new_for)
            }
            HirStatement::Return(Some(expr)) => HirStatement::Return(Some(
                self.update_struct_literals_in_expression(expr, update_map, entity_map),
            )),
            // Other statement types pass through unchanged
            _ => stmt.clone(),
        }
    }

    /// BUG #207 FIX: Update struct literals in an expression to reference specialized entities
    fn update_struct_literals_in_expression(
        &self,
        expr: &HirExpression,
        update_map: &IndexMap<String, String>,
        entity_map: &IndexMap<crate::hir::EntityId, HirEntity>,
    ) -> HirExpression {
        match expr {
            HirExpression::StructLiteral(struct_lit) => {
                // Check if this struct literal references a generic entity
                // Find the entity by name
                let entity_opt = entity_map.values().find(|e| e.name == struct_lit.type_name);

                if let Some(entity) = entity_opt {
                    if entity.is_generic() {
                        // Evaluate the generic arguments to get const_args
                        let mut evaluator = self.create_evaluator_with_constants();
                        let mut const_args = IndexMap::new();

                        for (i, arg) in struct_lit.generic_args.iter().enumerate() {
                            if i >= entity.generics.len() {
                                break;
                            }
                            let generic = &entity.generics[i];
                            if let crate::hir::HirGenericType::Const(_) = generic.param_type {
                                if let Ok(value) = evaluator.eval(arg) {
                                    const_args.insert(generic.name.clone(), value);
                                }
                            }
                        }

                        // Build a mangled name for lookup (same algorithm as Instantiation::mangled_name)
                        let mangled_name = {
                            use crate::monomorphization::collector::mangle_const_value;
                            let mut parts = vec![struct_lit.type_name.clone()];
                            // Sort const_args by key for determinism
                            let mut const_keys: Vec<_> = const_args.keys().collect();
                            const_keys.sort();
                            for key in const_keys {
                                if let Some(value) = const_args.get(key) {
                                    parts.push(mangle_const_value(value));
                                }
                            }
                            parts.join("_")
                        };

                        // Look up the specialized entity name
                        if let Some(specialized_name) = update_map.get(&mangled_name) {
                            // Create new struct literal with specialized name and no generic args
                            return HirExpression::StructLiteral(crate::hir::HirStructLiteral {
                                type_name: specialized_name.clone(),
                                generic_args: vec![], // Specialized entity has no generics
                                fields: struct_lit
                                    .fields
                                    .iter()
                                    .map(|f| {
                                        let mut new_field = f.clone();
                                        new_field.value = self
                                            .update_struct_literals_in_expression(
                                                &f.value, update_map, entity_map,
                                            );
                                        new_field
                                    })
                                    .collect(),
                            });
                        }
                    }
                }

                // Not a generic entity or not found in update_map - recurse into fields
                HirExpression::StructLiteral(crate::hir::HirStructLiteral {
                    type_name: struct_lit.type_name.clone(),
                    generic_args: struct_lit.generic_args.clone(),
                    fields: struct_lit
                        .fields
                        .iter()
                        .map(|f| {
                            let mut new_field = f.clone();
                            new_field.value = self.update_struct_literals_in_expression(
                                &f.value, update_map, entity_map,
                            );
                            new_field
                        })
                        .collect(),
                })
            }
            HirExpression::Binary(binary) => {
                let mut new_binary = binary.clone();
                new_binary.left = Box::new(self.update_struct_literals_in_expression(
                    &binary.left,
                    update_map,
                    entity_map,
                ));
                new_binary.right = Box::new(self.update_struct_literals_in_expression(
                    &binary.right,
                    update_map,
                    entity_map,
                ));
                HirExpression::Binary(new_binary)
            }
            HirExpression::Unary(unary) => {
                let mut new_unary = unary.clone();
                new_unary.operand = Box::new(self.update_struct_literals_in_expression(
                    &unary.operand,
                    update_map,
                    entity_map,
                ));
                HirExpression::Unary(new_unary)
            }
            HirExpression::Ternary {
                condition,
                true_expr,
                false_expr,
            } => HirExpression::Ternary {
                condition: Box::new(
                    self.update_struct_literals_in_expression(condition, update_map, entity_map),
                ),
                true_expr: Box::new(
                    self.update_struct_literals_in_expression(true_expr, update_map, entity_map),
                ),
                false_expr: Box::new(
                    self.update_struct_literals_in_expression(false_expr, update_map, entity_map),
                ),
            },
            HirExpression::Index(base, idx) => HirExpression::Index(
                Box::new(self.update_struct_literals_in_expression(base, update_map, entity_map)),
                Box::new(self.update_struct_literals_in_expression(idx, update_map, entity_map)),
            ),
            HirExpression::Call(call) => {
                let mut new_call = call.clone();
                new_call.args = call
                    .args
                    .iter()
                    .map(|a| self.update_struct_literals_in_expression(a, update_map, entity_map))
                    .collect();
                HirExpression::Call(new_call)
            }
            HirExpression::Cast(cast) => {
                let mut new_cast = cast.clone();
                new_cast.expr = Box::new(
                    self.update_struct_literals_in_expression(&cast.expr, update_map, entity_map),
                );
                HirExpression::Cast(new_cast)
            }
            HirExpression::Concat(elements) => HirExpression::Concat(
                elements
                    .iter()
                    .map(|e| self.update_struct_literals_in_expression(e, update_map, entity_map))
                    .collect(),
            ),
            HirExpression::ArrayLiteral(elements) => HirExpression::ArrayLiteral(
                elements
                    .iter()
                    .map(|e| self.update_struct_literals_in_expression(e, update_map, entity_map))
                    .collect(),
            ),
            HirExpression::TupleLiteral(elements) => HirExpression::TupleLiteral(
                elements
                    .iter()
                    .map(|e| self.update_struct_literals_in_expression(e, update_map, entity_map))
                    .collect(),
            ),
            // Other expression types pass through unchanged
            _ => expr.clone(),
        }
    }
}

/// A vendor primitive's configuration for one specialization of its entity:
/// the entity's generics are the primitive's parameters, so each const
/// argument becomes a parameter of the cell (`inst d = DELAYB<DEL_VALUE: 9>`
/// gives the cell `DEL_VALUE = "9"`), over the attribute's own value of the
/// same name. Arguments with no scalar value (types, structs, float
/// formats) are not parameters and are left out.
fn vendor_config_with_generics(
    cfg: &crate::hir::VendorIpConfig,
    const_args: &IndexMap<String, ConstValue>,
) -> crate::hir::VendorIpConfig {
    let mut cfg = cfg.clone();
    for (name, value) in const_args {
        let text = match value {
            ConstValue::Nat(n) => n.to_string(),
            ConstValue::Int(i) => i.to_string(),
            ConstValue::Bool(b) => if *b { "TRUE" } else { "FALSE" }.to_string(),
            ConstValue::String(s) => s.clone(),
            ConstValue::Float(_) | ConstValue::FloatFormat(_) | ConstValue::Struct(_) => continue,
        };
        // Attribute values keep their quotes until the cell is made
        let quoted = format!("\"{text}\"");
        match cfg.parameters.iter_mut().find(|(k, _)| k == name) {
            Some((_, v)) => *v = quoted,
            None => cfg.parameters.push((name.clone(), quoted)),
        }
        if !cfg.generics.contains(name) {
            cfg.generics.push(name.clone());
        }
    }
    cfg
}

impl Default for MonomorphizationEngine<'_> {
    fn default() -> Self {
        Self::new()
    }
}

/// Whether `ty` depends on a generic parameter (`fp<F>`, `bit<N>`), so it
/// has no meaning outside the generic it came from
fn type_names_generic(ty: &HirType) -> bool {
    fn expr_names_generic(e: &HirExpression) -> bool {
        match e {
            HirExpression::GenericParam(_) => true,
            HirExpression::Binary(b) => expr_names_generic(&b.left) || expr_names_generic(&b.right),
            HirExpression::Unary(u) => expr_names_generic(&u.operand),
            HirExpression::FieldAccess { base, .. } => expr_names_generic(base),
            HirExpression::Call(c) => c.args.iter().any(expr_names_generic),
            _ => false,
        }
    }
    match ty {
        HirType::BitParam(_)
        | HirType::NatParam(_)
        | HirType::IntParam(_)
        | HirType::LogicParam(_) => true,
        HirType::BitExpr(e) | HirType::NatExpr(e) | HirType::IntExpr(e) | HirType::LogicExpr(e) => {
            expr_names_generic(e)
        }
        HirType::FpParametric { format } => expr_names_generic(format),
        HirType::FixedParametric {
            width,
            frac,
            signed,
        } => expr_names_generic(width) || expr_names_generic(frac) || expr_names_generic(signed),
        HirType::IntParametric { width, signed } => {
            expr_names_generic(width) || expr_names_generic(signed)
        }
        HirType::Array(inner, _) => type_names_generic(inner),
        HirType::ArrayExpr(inner, n) => type_names_generic(inner) || expr_names_generic(n),
        _ => false,
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::hir::{EntityId, HirPort, HirPortDirection};

    #[test]
    fn test_substitute_type() {
        let engine = MonomorphizationEngine::new();

        let mut inst = Instantiation {
            entity_name: "Test".to_string(),
            entity_id: EntityId(0),
            type_args: IndexMap::new(),
            const_args: IndexMap::new(),
            intent_args: IndexMap::new(),
        };

        // Type parameter substitution
        inst.type_args
            .insert("T".to_string(), HirType::Custom("fp32".to_string()));

        let original_type = HirType::Custom("T".to_string());
        let substituted = engine.substitute_type(&original_type, &inst);

        assert!(matches!(substituted, HirType::Custom(name) if name == "fp32"));
    }

    #[test]
    fn test_const_value_to_expr() {
        let engine = MonomorphizationEngine::new();

        let expr = engine.const_value_to_expr(&ConstValue::Nat(42));
        assert!(matches!(
            expr,
            HirExpression::Literal(crate::hir::HirLiteral::Integer(42))
        ));

        let expr = engine.const_value_to_expr(&ConstValue::Bool(true));
        assert!(matches!(
            expr,
            HirExpression::Literal(crate::hir::HirLiteral::Boolean(true))
        ));
    }
}
