//! HIR builder for SKALP
//!
//! Transforms the syntax tree into HIR (High-level Intermediate Representation)

use crate::hir::*;
use crate::lexer::{parse_binary, parse_float, parse_hex};
use crate::safety_attributes::{
    AsilLevel, HsrAllocation, HsrDef, SafetyGoalDef, SafetyMechanismDef, VerificationMethod,
};
use crate::span::{LineIndex, SourceSpan};
use crate::syntax::{SyntaxElement, SyntaxKind, SyntaxNode, SyntaxNodeExt};
use crate::typeck::TypeChecker;
use indexmap::IndexMap;
use std::path::PathBuf;
use tracing::trace;

mod temporal;

/// Maximum recursion depth to prevent stack overflow
/// Note: Deeply nested expressions should use intermediate let bindings instead
const MAX_RECURSION_DEPTH: usize = 100;

// Stack growth constants for deeply recursive expression building
// Red zone: minimum stack space before growing (256KB)
const STACK_RED_ZONE: usize = 256 * 1024;
// Stack size: how much to grow by when needed (8MB)
const STACK_GROW_SIZE: usize = 8 * 1024 * 1024;

/// List of builtin/intrinsic functions that don't require symbol resolution
const BUILTIN_FUNCTIONS: &[&str] = &[
    // Logarithmic & Exponential
    "clog2",
    "pow2",
    "pow",
    // Bit Manipulation
    "popcount",
    "clz",
    "ctz",
    "reverse_bits",
    "is_power_of_2",
    // Arithmetic
    "min",
    "max",
    "abs",
    "gcd",
    "lcm",
    // Gray Code
    "gray_encode",
    "gray_decode",
];

/// Context for tracking where we are in the HIR building process
/// Used for context-based assignment type inference (unified assignment operator)
#[derive(Debug, Clone)]
enum BuilderContext {
    /// Inside impl MyEntity { ... } block - continuous assignments
    ImplBlock,
    /// Inside on(clk.posedge) { ... } block - sequential/non-blocking assignments
    EventBlock,
    /// Inside a function body - blocking assignments
    FunctionBody,
}

/// BUG #85: Info about a signal whose type resolves to an entity name.
/// These are converted to HirInstance objects during post-processing.
struct EntitySignalInfo {
    name: String,
    entity_id: EntityId,
    entity_name: String,
    generic_args: Vec<HirExpression>,
    named_generic_args: IndexMap<String, HirExpression>,
}

/// HIR builder context
pub struct HirBuilderContext {
    /// Next IDs for various HIR elements
    next_entity_id: u32,
    next_port_id: u32,
    next_signal_id: u32,
    next_variable_id: u32,
    next_constant_id: u32,
    /// AUDIT-2 #8: constant values by id so generate-if/const contexts can
    /// resolve `const X: bool = true` references at build time.
    constant_value_exprs: std::collections::HashMap<ConstantId, HirExpression>,
    /// BUG #179 FIX: Track current impl entity name for generating unique constant IDs
    /// When building constants inside `impl FpAdd<F> { const W = ... }`, this is "FpAdd"
    /// When building top-level constants, this is None (global namespace)
    current_impl_entity_name: Option<String>,
    next_function_id: u32,
    next_block_id: u32,
    next_assignment_id: u32,
    next_protocol_id: u32,
    next_intent_id: u32,
    next_requirement_id: u32,
    next_instance_id: u32,
    next_clock_domain_id: u32,
    next_power_domain_id: u32,
    next_assertion_id: u32,
    /// Next ID of a formal property, formal block, covergroup, coverpoint,
    /// bins or cross
    next_formal_id: u32,
    next_cover_id: u32,
    /// Named sequences and properties, and clocks, of the implementation
    /// being built
    temporal_scope: temporal::TemporalScope,
    next_import_id: u32,
    next_for_loop_id: u32,
    next_barrier_stage_id: u32,

    /// Instances whose entity name could not be resolved (instance_name, entity_name).
    /// Tolerated in the first build pass (entity may come from a pending import);
    /// checked after the final rebuild pass, where any survivor is a compile error.
    unresolved_instances: Vec<(String, String)>,

    /// Symbol table for name resolution
    symbols: SymbolTable,

    /// Type checker for type information
    type_checker: TypeChecker,

    /// Errors collected during HIR building
    errors: Vec<HirError>,

    /// Built entities (for accessing ports during impl building)
    built_entities: IndexMap<String, HirEntity>,

    /// Design-wide names of the entities this file names differently: an
    /// entity defined under one name in several files of a design gets a
    /// distinct name in all but one of them, and each file's own name for it
    /// (its definition, or the import it came in by) maps to that name
    entity_names: IndexMap<String, String>,

    /// Recursion depth counter to prevent infinite loops
    recursion_depth: usize,

    /// Intent definitions: maps intent name to its MuxStyle constraint
    /// Built from `intent parallel = mux_style::parallel;` declarations
    intent_mux_styles: IndexMap<String, MuxStyle>,

    /// Pending MuxStyle hint from most recent attribute
    /// Set when we see `#[parallel]` before a statement
    pending_mux_style: Option<MuxStyle>,

    /// Intent definitions: maps intent name to its PipelineStyle constraint
    /// Built from `intent pipelined = pipeline_style::manual;` declarations
    intent_pipeline_styles: IndexMap<String, PipelineStyle>,

    /// Pending PipelineStyle hint from most recent attribute
    /// Set when we see `#[pipelined]` before a flow block
    pending_pipeline_style: Option<PipelineStyle>,

    /// Pending unroll config from most recent attribute
    /// Set when we see `#[unroll]` or `#[unroll(N)]` before a for loop
    pending_unroll_config: Option<UnrollConfig>,

    /// Intent definitions: maps intent name to its ImplStyle constraint
    /// Built from `intent fast = impl_style::parallel;` declarations
    intent_impl_styles: IndexMap<String, ImplStyle>,

    /// Pending ImplStyle hint from most recent attribute
    /// Set when we see `#[impl_style::parallel]` before a let statement with function call
    pending_impl_style: Option<ImplStyle>,

    /// Pending preserve_generate flag from most recent attribute
    /// Set when we see `#[preserve_generate]` before a generate statement
    pending_preserve_generate: Option<bool>,

    /// Pending pipeline config from most recent attribute
    /// Set when we see `#[pipeline(stages=N)]` before a function declaration
    pending_pipeline_config: Option<PipelineConfig>,

    /// The `const`s declared in the function body being built
    function_constants: Vec<HirConstant>,

    /// Pending memory config from most recent attribute
    /// Set when we see `#[memory(depth=N)]` before a signal declaration
    pending_memory_config: Option<MemoryConfig>,

    /// Pending trace config from most recent attribute
    /// Set when we see `#[trace]` or `#[trace(group="...")]` before a signal declaration
    pending_trace_config: Option<TraceConfig>,

    /// Pending CDC config from most recent attribute
    /// Set when we see `#[cdc(sync_stages=N)]` before a signal declaration
    pending_cdc_config: Option<CdcConfig>,
    /// Timing exception from `#[multicycle(N)]`, `#[false_path]` or
    /// `#[max_delay(T)]`, with the attribute's span, for the signal
    /// declaration that follows
    pending_path_exception: Option<(crate::hir::PathException, SyntaxNode)>,

    /// Pending vendor IP config from most recent attribute
    /// Set when we see `#[xilinx_ip("...")]` or similar before an entity declaration
    pending_vendor_ip_config: Option<VendorIpConfig>,

    /// Pending compiled IP config from most recent attribute
    /// Set when we see `#[compiled_ip("path.skb")]` before an entity declaration
    pending_compiled_ip_config: Option<CompiledIpConfig>,

    /// Pending breakpoint config from most recent attribute
    /// Set when we see `#[breakpoint]` or `#[breakpoint(condition="...")]` before a signal
    pending_breakpoint_config: Option<BreakpointConfig>,

    /// Pending power config from most recent power intent attribute
    /// Set when we see `#[retention]`, `#[isolation]`, `#[pdc]`, or `#[level_shift]` before a signal
    pending_power_config: Option<PowerConfig>,

    /// Pending safety config from most recent safety attribute
    /// Set when we see `#[implements(...)]` before a signal or instance declaration
    pending_safety_config: Option<SafetyConfig>,
    /// `#[latency(N)]` waiting for the instance it is written on
    pending_latency: Option<u32>,

    /// Pending safety mechanism config from most recent attribute
    /// Set when we see `#[safety_mechanism(...)]` before an entity declaration
    pending_safety_mechanism_config: Option<SafetyMechanismConfig>,

    /// Pending detection signal config from most recent attribute
    /// Set when we see `#[detection_signal]` or `#[detection_signal(mode = "...")]`
    /// before a port declaration
    pending_detection_config: Option<DetectionConfig>,

    /// Pending power domain config from most recent attribute
    /// Set when we see `#[power_domain("name")]` before a port/entity declaration
    /// Used for Common Cause Failure (CCF) analysis
    pending_power_domain_config: Option<PowerDomainConfig>,

    /// Pending SEooC config from most recent #[seooc(asil = "D")] attribute
    /// Applied to next entity declaration
    pending_seooc_config: Option<crate::hir::SeoocConfig>,

    /// Pending assumed mechanisms from #[assumed_mechanism(...)] attributes
    /// Collected and applied to next entity with SEooC config
    pending_assumed_mechanisms: Vec<crate::hir::AssumedMechanismConfig>,

    /// User-defined types found inside impl blocks (enums, structs, unions)
    /// These are accumulated during build_implementation and drained by build()
    pending_impl_udts: Vec<HirUserDefinedType>,

    /// Current entity's default power domain (set during impl block processing)
    /// Used for signal power domain inheritance when signal doesn't specify one
    current_default_power_domain: Option<String>,

    /// Line index for converting byte offsets to line:column positions
    line_index: Option<LineIndex>,

    /// Source file path (for error reporting)
    source_file: Option<PathBuf>,

    /// Context stack for tracking where we are during HIR building
    /// Used for context-based assignment type inference (unified = operator)
    context_stack: Vec<BuilderContext>,
}

/// What a clock-domain lifetime is bound to in a generic parameter list
enum ClockBound {
    /// Its frequency, in hertz
    Frequency(u64),
    /// The clock it is made from
    Derived(ClockRelation),
}

/// Symbol table for name resolution
#[derive(Debug, Clone)]
struct SymbolTable {
    /// Maps names to their HIR IDs
    entities: IndexMap<String, EntityId>,
    ports: IndexMap<String, PortId>,
    signals: IndexMap<String, SignalId>,
    variables: IndexMap<String, VariableId>,
    constants: IndexMap<String, ConstantId>,
    clock_domains: IndexMap<String, ClockDomainId>,
    /// Frequency constraints for clock domains (name → Hz)
    clock_domain_frequencies: IndexMap<String, u64>,
    /// Clock domains made from another (name → what it is made from)
    clock_domain_relations: IndexMap<String, ClockRelation>,
    /// Lifetimes of the generic parameter list being read, in order
    entity_lifetimes: Vec<String>,
    power_domains: IndexMap<String, PowerDomainId>,

    /// User-defined types (struct, enum, union)
    user_types: IndexMap<String, HirType>,

    /// Types of let-bound variables (for type inference in tuple destructuring)
    variable_types: IndexMap<VariableId, HirType>,

    /// BUG FIX #5: Signal types for type inference
    signal_types: IndexMap<SignalId, HirType>,

    /// BUG FIX #5: Port types for type inference
    port_types: IndexMap<PortId, HirType>,

    /// Function return types (for type inference of function call expressions)
    /// BUG FIX #67: Track function return types to properly infer tuple types
    function_return_types: IndexMap<String, HirType>,

    /// BUG FIX #166: Track generic parameter types (function parameters)
    /// Maps parameter names to their types for proper type inference in match/if expressions
    generic_param_types: IndexMap<String, HirType>,

    /// BUG FIX #117: Type alias/distinct type target types (for width resolution in type inference)
    type_alias_targets: IndexMap<String, HirType>,

    /// Current scope for nested lookups
    scopes: Vec<IndexMap<String, SymbolId>>,
}

/// Generic symbol ID
#[derive(Debug, Clone)]
enum SymbolId {
    Entity(EntityId),
    Port(PortId),
    Signal(SignalId),
    Variable(VariableId),
    Constant(ConstantId),
    Function(FunctionId),
    GenericParam(String), // Generic parameter name (e.g., WIDTH)
}

/// HIR building errors with source location for better diagnostics
#[derive(Debug, Clone)]
pub struct HirError {
    pub message: String,
    /// Source span for error location (line:column format when available)
    pub span: Option<SourceSpan>,
}

impl std::fmt::Display for HirError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match &self.span {
            Some(span) => write!(f, "{}: {}", span, self.message),
            None => write!(f, "{}", self.message),
        }
    }
}

impl std::error::Error for HirError {}

impl HirBuilderContext {
    /// Create a new HIR builder context
    pub fn new() -> Self {
        Self {
            next_entity_id: 0,
            next_port_id: 0,
            next_signal_id: 0,
            next_variable_id: 0,
            next_constant_id: 0,
            constant_value_exprs: std::collections::HashMap::new(),
            current_impl_entity_name: None,
            next_function_id: 0,
            next_block_id: 0,
            next_assignment_id: 0,
            next_protocol_id: 0,
            next_intent_id: 0,
            next_requirement_id: 0,
            next_instance_id: 0,
            next_clock_domain_id: 0,
            next_power_domain_id: 0,
            next_assertion_id: 0,
            next_formal_id: 0,
            next_cover_id: 0,
            temporal_scope: temporal::TemporalScope::default(),
            next_import_id: 0,
            next_for_loop_id: 0,
            next_barrier_stage_id: 0,
            unresolved_instances: Vec::new(),
            symbols: SymbolTable::new(),
            type_checker: TypeChecker::new(),
            errors: Vec::new(),
            built_entities: IndexMap::new(),
            entity_names: IndexMap::new(),
            recursion_depth: 0,
            intent_mux_styles: IndexMap::new(),
            pending_mux_style: None,
            intent_pipeline_styles: IndexMap::new(),
            pending_pipeline_style: None,
            pending_unroll_config: None,
            pending_pipeline_config: None,
            function_constants: Vec::new(),
            pending_memory_config: None,
            pending_trace_config: None,
            pending_cdc_config: None,
            pending_path_exception: None,
            pending_vendor_ip_config: None,
            pending_compiled_ip_config: None,
            pending_breakpoint_config: None,
            pending_power_config: None,
            pending_safety_config: None,
            pending_latency: None,
            pending_safety_mechanism_config: None,
            pending_detection_config: None,
            pending_power_domain_config: None,
            pending_seooc_config: None,
            pending_assumed_mechanisms: Vec::new(),
            pending_impl_udts: Vec::new(),
            current_default_power_domain: None,
            intent_impl_styles: IndexMap::new(),
            pending_impl_style: None,
            pending_preserve_generate: None,
            line_index: None,
            source_file: None,
            context_stack: Vec::new(),
        }
    }

    /// Create a new HIR builder context with source information for span tracking
    pub fn with_source(source: &str, file: Option<PathBuf>) -> Self {
        let mut ctx = Self::new();
        ctx.line_index = Some(LineIndex::new(source));
        ctx.source_file = file;
        ctx
    }

    /// Create a span from syntax node's text range. Whitespace is tokenized
    /// (tree text == source text), so offsets are true source positions; a
    /// node's range includes the trailing trivia its parser consumed, which
    /// we trim so the caret covers only the construct itself.
    fn make_span(&self, node: &SyntaxNode) -> Option<SourceSpan> {
        let line_index = self.line_index.as_ref()?;
        let range = node.text_range();
        let start = u32::from(range.start()) as usize;
        let text = node.text().to_string();
        let end = start + text.trim_end().len();
        let mut span = SourceSpan::from_offset_range(start, end, line_index);
        if let Some(ref file) = self.source_file {
            span = span.with_file(file.clone());
        }
        Some(span)
    }

    /// Collect leading comments from preceding siblings of a CST node.
    /// Returns comment text with the `//` or `/* */` prefix stripped.
    fn collect_leading_comments(node: &SyntaxNode) -> Vec<String> {
        let mut comments = Vec::new();
        let mut prev = node.prev_sibling_or_token();
        // Walk backward, collecting comments and skipping whitespace
        while let Some(ref element) = prev {
            match element {
                SyntaxElement::Token(tok) if tok.kind() == SyntaxKind::Whitespace => {
                    prev = element.prev_sibling_or_token();
                }
                SyntaxElement::Token(tok) if tok.kind() == SyntaxKind::Comment => {
                    let text = tok.text().to_string();
                    // Strip comment prefix
                    let stripped = if let Some(s) = text.strip_prefix("//") {
                        s.trim().to_string()
                    } else if let Some(s) =
                        text.strip_prefix("/*").and_then(|s| s.strip_suffix("*/"))
                    {
                        s.trim().to_string()
                    } else {
                        text
                    };
                    comments.push(stripped);
                    prev = element.prev_sibling_or_token();
                }
                _ => break,
            }
        }
        // Reverse since we collected back-to-front
        comments.reverse();
        comments
    }

    /// A bare comparison as a statement inside an on() block is the
    /// SystemVerilog non-blocking-assignment habit (`r <= d`): it parses as a
    /// discarded comparison and synthesizes NOTHING (an empty always block).
    /// Hard error with a fix-it instead of silently dropping the state update.
    /// Function bodies are exempt — a trailing expression there is the return
    /// value, not a discarded statement.
    fn check_discarded_comparison(&mut self, expr: &HirExpression, node: &SyntaxNode) {
        if !self.is_inside_event_block() || self.is_inside_function_body() {
            return;
        }
        if let HirExpression::Binary(bin) = expr {
            let op_txt = match bin.op {
                HirBinaryOp::LessEqual => "<=",
                HirBinaryOp::Less => "<",
                HirBinaryOp::GreaterEqual => ">=",
                HirBinaryOp::Greater => ">",
                HirBinaryOp::Equal => "==",
                HirBinaryOp::NotEqual => "!=",
                _ => return,
            };
            self.errors.push(HirError {
                message: format!(
                    "statement discards the result of `{op}` — this comparison produces no hardware. \
                     Assignments in SKALP use `=` (registered inside on(), continuous at impl level); \
                     `{op}` is comparison only",
                    op = op_txt
                ),
                span: self.make_span(node),
            });
        }
    }

    // ========== Context Stack Methods (for unified assignment operator) ==========

    /// Push a context onto the stack (e.g., when entering an on() block)
    fn push_context(&mut self, ctx: BuilderContext) {
        self.context_stack.push(ctx);
    }

    /// Pop the top context from the stack (e.g., when exiting an on() block)
    fn pop_context(&mut self) {
        self.context_stack.pop();
    }

    /// Check if we're inside an event block (on() block) - assignments should be non-blocking
    fn is_inside_event_block(&self) -> bool {
        self.context_stack
            .iter()
            .any(|ctx| matches!(ctx, BuilderContext::EventBlock))
    }

    /// Check if we're inside a function body - assignments should be blocking
    fn is_inside_function_body(&self) -> bool {
        self.context_stack
            .iter()
            .any(|ctx| matches!(ctx, BuilderContext::FunctionBody))
    }

    /// Check if we're at impl level (not inside on() or function) - assignments should be combinational
    fn is_at_impl_level(&self) -> bool {
        // At impl level if context is empty or top is ImplBlock (not inside event/function)
        !self.is_inside_event_block() && !self.is_inside_function_body()
    }

    /// Determine assignment type from context (for unified = operator)
    /// This is the core inference logic for the unified assignment operator
    fn infer_assignment_type_from_context(&self) -> HirAssignmentType {
        if self.is_inside_event_block() {
            // Inside on(clk.posedge) { ... } - sequential, non-blocking
            HirAssignmentType::NonBlocking
        } else if self.is_inside_function_body() {
            // Inside function body - blocking (immediate evaluation)
            HirAssignmentType::Blocking
        } else {
            // At module/impl level - continuous/combinational
            HirAssignmentType::Combinational
        }
    }

    /// Pre-register entities from merged HIR (for handling imports)
    /// Name entities the way the design does: `names` maps the names this
    /// file uses for entities (in their definitions, implementations and
    /// instances) to the design-wide names given to entities that share a
    /// name with an entity of another file
    pub fn set_entity_names(&mut self, names: IndexMap<String, String>) {
        self.entity_names = names;
    }

    /// The design-wide name of the entity this file calls `name`
    fn entity_name_in_design(&self, name: String) -> String {
        match self.entity_names.get(&name) {
            Some(global) => global.clone(),
            None => name,
        }
    }

    pub fn preregister_entity(&mut self, entity: &HirEntity) {
        self.symbols.entities.insert(entity.name.clone(), entity.id);
        // Entities of this file that were not preregistered (in a module, the
        // ones nobody imported) get fresh ids. Those must not reuse a
        // preregistered id: two entities with one id let an implementation be
        // matched to the wrong entity, so one entity's body, instances and all,
        // replaced another's.
        self.next_entity_id = self.next_entity_id.max(entity.id.0.saturating_add(1));
        self.built_entities
            .insert(entity.name.clone(), entity.clone());
    }

    /// Pre-register function return types from merged HIR (for handling imports)
    /// BUG FIX #67: Register imported function return types for type inference
    pub fn preregister_function(&mut self, function: &HirFunction) {
        if let Some(ref return_type) = function.return_type {
            trace!(
                "\u{1f4e6} BUG #67 FIX: Pre-registering imported function '{}' with return type: {:?}",
                function.name, return_type
            );
            self.symbols
                .function_return_types
                .insert(function.name.clone(), return_type.clone());
        }
    }

    /// Pre-register distinct types from merged HIR (for handling imports)
    /// This ensures imported distinct types like `fp32` resolve to `HirType::Custom("fp32")`
    /// instead of falling back to hardcoded `HirType::Float32`
    pub fn preregister_distinct_type(&mut self, distinct: &crate::hir::HirDistinctType) {
        self.symbols.user_types.insert(
            distinct.name.clone(),
            HirType::Custom(distinct.name.clone()),
        );
        // BUG FIX #117: Also register base type for width resolution
        self.symbols
            .type_alias_targets
            .insert(distinct.name.clone(), distinct.base_type.clone());
    }

    /// Pre-register type aliases from merged HIR (for width resolution in type inference)
    /// BUG FIX #117: Ensures get_type_width can resolve Custom("q8_8") -> FixedParametric width
    pub fn preregister_type_alias(&mut self, alias: &crate::hir::HirTypeAlias) {
        self.symbols
            .type_alias_targets
            .insert(alias.name.clone(), alias.target_type.clone());
    }

    /// Pre-register constants from merged HIR (for handling imports)
    /// BUG #170 FIX: Register imported constants like IEEE754_32 for const generic resolution
    /// BUG #214 FIX: Also add to scope so build_ident_expr can find constants during identifier lookup
    pub fn preregister_constant(&mut self, constant: &crate::hir::HirConstant) {
        self.symbols
            .constants
            .insert(constant.name.clone(), constant.id);
        // Add to current scope (global at this point) so lookup() finds it
        self.symbols
            .add_to_scope(&constant.name, SymbolId::Constant(constant.id));
    }

    /// Build HIR from syntax tree
    pub fn build(&mut self, root: &SyntaxNode) -> Result<Hir, Vec<HirError>> {
        // Type checking is temporarily disabled during HIR building to avoid conflicts
        // with the existing type resolution system. The type checker enhancements
        // are available for standalone use.
        //
        // if let Err(type_errors) = self.type_checker.check_source_file(root) {
        //     for err in type_errors {
        //         self.errors.push(HirError {
        //             message: format!("Type error: {}", err.error),
        //             location: None,
        //         });
        //     }
        // }

        let mut hir = Hir::new("main".to_string());

        // Track pending visibility (from Visibility node that precedes item declarations)
        let mut pending_visibility = HirVisibility::Private;

        // Build HIR from source file
        for child in root.children() {
            match child.kind() {
                SyntaxKind::Visibility => {
                    // Check if this Visibility node contains PubKw
                    pending_visibility = if child.children_with_tokens().any(|c| {
                        c.as_token()
                            .map(|t| t.kind() == SyntaxKind::PubKw)
                            .unwrap_or(false)
                    }) {
                        HirVisibility::Public
                    } else {
                        HirVisibility::Private
                    };
                }
                SyntaxKind::Attribute => {
                    // Process top-level attributes (like #[pipeline(stages=N)] before entities/functions)
                    self.process_attribute(&child);
                }
                SyntaxKind::GlobalConstraintBlock => {
                    self.build_global_constraints(&child, &mut hir);
                }
                SyntaxKind::PowerStatesDecl => {
                    let decl = self.build_power_states_decl(&child);
                    if hir.power_states_decl.is_some() {
                        self.errors.push(HirError {
                            message: "duplicate power_states block — declare the system power state table once".to_string(),
                            span: self.make_span(&child),
                        });
                    } else {
                        hir.power_states_decl = Some(decl);
                    }
                }
                SyntaxKind::PowerDomainDecl => {
                    if let Some(decl) = self.build_power_domain_decl(&child) {
                        hir.power_domain_decls.push(decl);
                    }
                }
                SyntaxKind::BoardDecl => {
                    if let Some(board) = self.build_board(&child) {
                        if hir.boards.iter().any(|b| b.name == board.name) {
                            self.errors.push(HirError {
                                message: format!("board '{}' is declared twice", board.name),
                                span: self.make_span(&child),
                            });
                        } else {
                            hir.boards.push(board);
                        }
                    }
                }
                SyntaxKind::EntityDecl => {
                    if let Some(mut entity) = self.build_entity(&child) {
                        // Apply pending visibility
                        entity.visibility = pending_visibility;
                        pending_visibility = HirVisibility::Private; // Reset after use
                                                                     // Store entity for later access by implementations
                        self.built_entities
                            .insert(entity.name.clone(), entity.clone());
                        hir.entities.push(entity);
                    }
                }
                SyntaxKind::ImplBlock => {
                    if let Some(implementation) = self.build_implementation(&child) {
                        hir.implementations.push(implementation);
                    }
                    // Drain any type definitions found inside the impl block
                    hir.user_defined_types.append(&mut self.pending_impl_udts);
                }
                SyntaxKind::ProtocolDecl => {
                    if let Some(protocol) = self.build_protocol(&child) {
                        hir.protocols.push(protocol);
                    }
                }
                SyntaxKind::TraitDef => {
                    if let Some(trait_def) = self.build_trait_def(&child) {
                        hir.trait_definitions.push(trait_def);
                    }
                }
                SyntaxKind::TraitImpl => {
                    if let Some(trait_impl) = self.build_trait_impl(&child) {
                        hir.trait_implementations.push(trait_impl);
                    }
                }
                SyntaxKind::IntentDecl => {
                    if let Some(intent) = self.build_intent(&child) {
                        hir.intents.push(intent);
                    }
                }
                SyntaxKind::RequirementDecl => {
                    if let Some(requirement) = self.build_requirement(&child) {
                        hir.requirements.push(requirement);
                    }
                }
                SyntaxKind::StructDecl => {
                    if let Some(struct_type) = self.build_struct_type(&child) {
                        let name = struct_type.name.clone();
                        let type_def = HirType::Struct(struct_type);

                        // Use pending visibility (from preceding Visibility node)
                        let visibility = pending_visibility;
                        pending_visibility = HirVisibility::Private; // Reset after use

                        // Store struct type for later reference in symbol table
                        self.symbols
                            .user_types
                            .insert(name.clone(), type_def.clone());

                        // Add to HIR for export
                        hir.user_defined_types.push(HirUserDefinedType {
                            name,
                            visibility,
                            type_def,
                        });
                    }
                }
                SyntaxKind::EnumDecl => {
                    if let Some(enum_type) = self.build_enum_type(&child) {
                        let name = enum_type.name.clone();
                        let type_def = HirType::Enum(Box::new(enum_type));

                        // Use pending visibility (from preceding Visibility node)
                        let visibility = pending_visibility;
                        pending_visibility = HirVisibility::Private; // Reset after use

                        // Store enum type for later reference in symbol table
                        self.symbols
                            .user_types
                            .insert(name.clone(), type_def.clone());

                        // Add to HIR for export
                        hir.user_defined_types.push(HirUserDefinedType {
                            name,
                            visibility,
                            type_def,
                        });
                    }
                }
                SyntaxKind::UnionDecl => {
                    if let Some(union_type) = self.build_union_type(&child) {
                        let name = union_type.name.clone();
                        let type_def = HirType::Union(union_type);

                        // Use pending visibility (from preceding Visibility node)
                        let visibility = pending_visibility;
                        pending_visibility = HirVisibility::Private; // Reset after use

                        // Store union type for later reference in symbol table
                        self.symbols
                            .user_types
                            .insert(name.clone(), type_def.clone());

                        // Add to HIR for export
                        hir.user_defined_types.push(HirUserDefinedType {
                            name,
                            visibility,
                            type_def,
                        });
                    }
                }
                SyntaxKind::ConstantDecl => {
                    if let Some(constant) = self.build_constant(&child) {
                        // Store constant in HIR for later use
                        // Top-level constants are added to a special "global" implementation
                        // BUG #232 FIX: Use EntityId::GLOBAL_IMPL to avoid collision with EntityId(0)
                        // which is assigned to the first parsed entity

                        // Find or create global impl by EntityId, not by position
                        let global_impl = hir
                            .implementations
                            .iter_mut()
                            .find(|i| i.entity == EntityId::GLOBAL_IMPL);

                        if let Some(impl_block) = global_impl {
                            impl_block.constants.push(constant);
                        } else {
                            // Create global impl if it doesn't exist
                            hir.implementations.push(HirImplementation {
                                name: None,
                                entity: EntityId::GLOBAL_IMPL,
                                signals: Vec::new(),
                                variables: Vec::new(),
                                constants: vec![constant],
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
                }
                SyntaxKind::FunctionDecl => {
                    if let Some(function) = self.build_function(&child) {
                        // Store function in HIR for later use
                        hir.functions.push(function);
                    }
                }
                SyntaxKind::UseDecl => {
                    if let Some(mut import) = self.build_import(&child) {
                        // Apply pending visibility (from pub use)
                        import.visibility = pending_visibility;
                        pending_visibility = HirVisibility::Private; // Reset after use
                        hir.imports.push(import);
                    }
                }
                SyntaxKind::TypeAlias => {
                    if let Some(mut type_alias) = self.build_type_alias(&child) {
                        // BUG FIX: Apply pending visibility (from preceding Visibility node)
                        // The visibility check inside build_type_alias may not work if the
                        // syntax tree has a separate Visibility node preceding TypeAlias
                        type_alias.visibility = pending_visibility;
                        pending_visibility = HirVisibility::Private; // Reset after use
                                                                     // BUG FIX #117: Register target type for width resolution
                        self.symbols
                            .type_alias_targets
                            .insert(type_alias.name.clone(), type_alias.target_type.clone());
                        hir.type_aliases.push(type_alias);
                    }
                }
                SyntaxKind::EntityAlias => {
                    if let Some(mut entity_alias) = self.build_entity_alias(&child) {
                        entity_alias.visibility = pending_visibility;
                        pending_visibility = HirVisibility::Private; // Reset after use
                        hir.entity_aliases.push(entity_alias);
                    }
                }
                SyntaxKind::DistinctTypeDecl => {
                    if let Some(mut distinct_type) = self.build_distinct_type(&child) {
                        // BUG FIX: Apply pending visibility (from preceding Visibility node)
                        distinct_type.visibility = pending_visibility;
                        pending_visibility = HirVisibility::Private; // Reset after use
                                                                     // Register distinct type in user_types for type lookup
                                                                     // Store as HirType::Custom so trait resolution can work
                        self.symbols.user_types.insert(
                            distinct_type.name.clone(),
                            HirType::Custom(distinct_type.name.clone()),
                        );
                        // BUG FIX #117: Register base type for width resolution
                        self.symbols
                            .type_alias_targets
                            .insert(distinct_type.name.clone(), distinct_type.base_type.clone());
                        hir.distinct_types.push(distinct_type);
                    }
                }
                SyntaxKind::SafetyGoalDecl => {
                    if let Some(safety_goal) = self.build_safety_goal(&child) {
                        hir.safety_definitions.add_safety_goal(safety_goal);
                    }
                }
                SyntaxKind::SafetyEntityDecl => {
                    // Safety entities define implementation details for safety goals
                    // They are processed but their data flows into safety_definitions
                    self.process_safety_entity(&child, &mut hir);
                }
                _ => {}
            }
        }

        hir.unresolved_instances = std::mem::take(&mut self.unresolved_instances);

        self.validate_power_domain_decls(&hir);

        if self.errors.is_empty() {
            Ok(hir)
        } else {
            Err(self.errors.clone())
        }
    }

    /// Build a HirPowerDomainDecl from a PowerDomainDecl syntax node.
    ///
    /// Token layout (validated by the parser):
    ///   power_domain NAME ':' external [fields] ';'
    ///   power_domain NAME '=' (regulated|switched) '(' PARENT [fields] ')' ';'
    /// where fields are `, key = [!] path` at this token level; `states`
    /// content lives in a nested PowerStateList node.
    fn build_power_domain_decl(&mut self, node: &SyntaxNode) -> Option<HirPowerDomainDecl> {
        use crate::hir::{HirPowerCtrl, HirPowerDerivation, HirPowerState};

        let toks: Vec<_> = node
            .children_with_tokens()
            .filter_map(|e| e.into_token())
            .filter(|t| !t.kind().is_trivia())
            .collect();

        // Name = first Ident after the power_domain keyword
        let name = toks
            .iter()
            .skip_while(|t| t.kind() != SyntaxKind::PowerDomainKw)
            .skip(1)
            .find(|t| t.kind() == SyntaxKind::Ident)
            .map(|t| t.text().to_string())?;

        // Kind word: "external" | "regulated" | "switched"
        let kind_word = toks
            .iter()
            .find(|t| {
                t.kind() == SyntaxKind::Ident
                    && matches!(t.text(), "external" | "regulated" | "switched")
            })
            .map(|t| t.text().to_string());

        // Parent = first Ident after '(' (regulated/switched forms)
        let parent = toks
            .iter()
            .skip_while(|t| t.kind() != SyntaxKind::LParen)
            .skip(1)
            .find(|t| t.kind() == SyntaxKind::Ident)
            .map(|t| t.text().to_string());

        // key = [!] path fields at this token level (macro / on_when / ack_on)
        let mut macro_name: Option<String> = None;
        let mut on_when: Option<HirPowerCtrl> = None;
        let mut ack_on: Option<HirPowerCtrl> = None;
        let mut i = 0;
        while i < toks.len() {
            if toks[i].kind() == SyntaxKind::Ident
                && matches!(toks[i].text(), "macro" | "on_when" | "ack_on")
                && i + 1 < toks.len()
                && toks[i + 1].kind() == SyntaxKind::Assign
            {
                let key = toks[i].text().to_string();
                let mut j = i + 2;
                let inverted = j < toks.len() && toks[j].kind() == SyntaxKind::Bang;
                if inverted {
                    j += 1;
                }
                let mut path = Vec::new();
                while j < toks.len() && toks[j].kind() == SyntaxKind::Ident {
                    path.push(toks[j].text().to_string());
                    if j + 1 < toks.len() && toks[j + 1].kind() == SyntaxKind::Dot {
                        j += 2;
                    } else {
                        j += 1;
                        break;
                    }
                }
                if !path.is_empty() {
                    match key.as_str() {
                        "macro" => macro_name = Some(path.join(".")),
                        "on_when" => on_when = Some(HirPowerCtrl { path, inverted }),
                        "ack_on" => ack_on = Some(HirPowerCtrl { path, inverted }),
                        _ => unreachable!(),
                    }
                }
                i = j;
            } else {
                i += 1;
            }
        }

        // States from the nested PowerStateList node
        let mut states = Vec::new();
        if let Some(list) = node
            .children()
            .find(|n| n.kind() == SyntaxKind::PowerStateList)
        {
            let st: Vec<_> = list
                .children_with_tokens()
                .filter_map(|e| e.into_token())
                .filter(|t| !t.kind().is_trivia())
                .collect();
            let mut k = 0;
            while k < st.len() {
                if st[k].kind() == SyntaxKind::Ident {
                    let state_name = st[k].text().to_string();
                    let mut voltage_mv = None;
                    if k + 2 < st.len() && st[k + 1].kind() == SyntaxKind::Colon {
                        let val = st[k + 2].text().replace('_', "");
                        let unit = st
                            .get(k + 3)
                            .filter(|t| t.kind() == SyntaxKind::Ident)
                            .map(|t| t.text().to_string());
                        voltage_mv = match unit.as_deref() {
                            Some("mV") => val.parse::<f64>().ok().map(|v| v as u32),
                            // volts (explicit V or bare number)
                            _ => val.parse::<f64>().ok().map(|v| (v * 1000.0).round() as u32),
                        };
                        k += if unit.is_some() { 4 } else { 3 };
                    } else {
                        k += 1;
                    }
                    states.push(HirPowerState {
                        name: state_name,
                        voltage_mv,
                    });
                    if k < st.len() && st[k].kind() == SyntaxKind::Comma {
                        k += 1;
                    }
                } else {
                    k += 1;
                }
            }
        }

        let derivation = match kind_word.as_deref() {
            Some("external") => HirPowerDerivation::External,
            Some("regulated") => {
                let Some(parent) = parent else {
                    self.errors.push(HirError {
                        message: format!(
                            "power_domain `{}`: regulated(...) requires a parent domain",
                            name
                        ),
                        span: self.make_span(node),
                    });
                    return None;
                };
                HirPowerDerivation::Regulated { parent, macro_name }
            }
            Some("switched") => {
                let Some(parent) = parent else {
                    self.errors.push(HirError {
                        message: format!(
                            "power_domain `{}`: switched(...) requires a parent domain",
                            name
                        ),
                        span: self.make_span(node),
                    });
                    return None;
                };
                HirPowerDerivation::Switched {
                    parent,
                    on_when,
                    ack_on,
                }
            }
            _ => {
                // Parser already reported the syntax error; skip the decl.
                return None;
            }
        };

        Some(HirPowerDomainDecl {
            name,
            derivation,
            states,
            span: self.make_span(node),
        })
    }

    /// Lower a `constraint physical { ... }` block's bank sub-blocks into
    /// `GlobalConstraint::Bank`. (Bank blocks previously parsed but were
    /// never lowered — the bank/VCCIO compatibility check needs them.)
    fn build_global_constraints(&mut self, node: &SyntaxNode, hir: &mut Hir) {
        use crate::hir::{BankConstraint, GlobalConstraint};
        for floorplan in node
            .children()
            .filter(|n| n.kind() == SyntaxKind::FloorplanBlock)
        {
            let regions = self.build_floorplan(&floorplan);
            hir.global_constraints.push(GlobalConstraint::Floorplan(
                crate::hir::FloorplanConstraint { regions },
            ));
        }
        for bank_node in node
            .children()
            .filter(|n| n.kind() == SyntaxKind::BankBlock)
        {
            let toks: Vec<_> = bank_node
                .children_with_tokens()
                .filter_map(|e| e.into_token())
                .filter(|t| !t.kind().is_trivia())
                .collect();
            let Some(bank_id) = toks
                .iter()
                .find(|t| t.kind() == SyntaxKind::IntLiteral)
                .and_then(|t| t.text().parse::<u32>().ok())
            else {
                continue;
            };

            let mut voltage: Option<String> = None;
            let mut io_standard: Option<String> = None;
            let mut domain: Option<String> = None;
            for pair in bank_node
                .children()
                .filter(|n| n.kind() == SyntaxKind::ConstraintPair)
            {
                let ptoks: Vec<_> = pair
                    .children_with_tokens()
                    .filter_map(|e| e.into_token())
                    .filter(|t| !t.kind().is_trivia())
                    .collect();
                let Some(key) = ptoks.first().map(|t| t.text().to_string()) else {
                    continue;
                };
                // Value = everything after the ':' joined (covers `3.3`,
                // `3.3V`, `"LVCMOS33"`)
                let value: String = ptoks
                    .iter()
                    .skip_while(|t| t.kind() != SyntaxKind::Colon)
                    .skip(1)
                    .map(|t| t.text().trim_matches('"').to_string())
                    .collect::<Vec<_>>()
                    .join("");
                match key.as_str() {
                    "voltage" => voltage = Some(value),
                    "io_standard" => io_standard = Some(value),
                    "domain" => domain = Some(value),
                    _ => {}
                }
            }
            hir.global_constraints
                .push(GlobalConstraint::Bank(BankConstraint {
                    bank_id,
                    voltage,
                    io_standard,
                    domain,
                }));
        }
    }

    /// Lower a `floorplan { region "name" { area: (...), instances: [...] } }`
    /// block. A region's area is four percentages of the die (`5%`), so it
    /// fits any device; anything this cannot honour is an error rather than
    /// being dropped.
    fn build_floorplan(&mut self, node: &SyntaxNode) -> Vec<crate::hir::RegionConstraint> {
        let mut regions: Vec<crate::hir::RegionConstraint> = Vec::new();
        for child in node.children() {
            if child.kind() != SyntaxKind::RegionBlock {
                self.errors.push(HirError {
                    message: "floorplan: only `region` blocks are supported".to_string(),
                    span: self.make_span(&child),
                });
                continue;
            }
            let Some(name) = child
                .children_with_tokens()
                .filter_map(|e| e.into_token())
                .find(|t| t.kind() == SyntaxKind::StringLiteral)
                .map(|t| t.text().trim_matches('"').to_string())
            else {
                continue;
            };
            let mut area = None;
            let mut instances = Vec::new();
            for pair in child
                .children()
                .filter(|n| n.kind() == SyntaxKind::ConstraintPair)
            {
                let Some(key) = pair
                    .children_with_tokens()
                    .filter_map(|e| e.into_token())
                    .find(|t| !t.kind().is_trivia())
                    .map(|t| t.text().to_string())
                else {
                    continue;
                };
                match key.as_str() {
                    "area" => match self.region_area(&pair) {
                        Ok(a) => area = Some(a),
                        Err(message) => self.errors.push(HirError {
                            message: format!("floorplan region \"{name}\": {message}"),
                            span: self.make_span(&pair),
                        }),
                    },
                    "instances" => {
                        let Some(list) = pair.first_child_of_kind(SyntaxKind::PinArray) else {
                            self.errors.push(HirError {
                                message: format!(
                                    "floorplan region \"{name}\": instances must be a list, such as [counter, core.alu]"
                                ),
                                span: self.make_span(&pair),
                            });
                            continue;
                        };
                        let mut current = String::new();
                        for token in list
                            .children_with_tokens()
                            .filter_map(|e| e.into_token())
                            .filter(|t| !t.kind().is_trivia())
                        {
                            match token.kind() {
                                SyntaxKind::Ident | SyntaxKind::Dot => current.push_str(token.text()),
                                SyntaxKind::StringLiteral => {
                                    current.push_str(token.text().trim_matches('"'))
                                }
                                SyntaxKind::Comma | SyntaxKind::RBracket
                                    if !current.is_empty() =>
                                {
                                    instances.push(std::mem::take(&mut current));
                                }
                                _ => {}
                            }
                        }
                        if !current.is_empty() {
                            instances.push(current);
                        }
                    }
                    other => self.errors.push(HirError {
                        message: format!(
                            "floorplan region \"{name}\": `{other}` is not supported (expected area or instances)"
                        ),
                        span: self.make_span(&pair),
                    }),
                }
            }
            let span = self.make_span(&child);
            let Some(area) = area else {
                self.errors.push(HirError {
                    message: format!("floorplan region \"{name}\" has no area"),
                    span,
                });
                continue;
            };
            if instances.is_empty() {
                self.errors.push(HirError {
                    message: format!("floorplan region \"{name}\" places no instances"),
                    span,
                });
                continue;
            }
            if regions.iter().any(|r| r.name == name) {
                self.errors.push(HirError {
                    message: format!("floorplan region \"{name}\" is declared twice"),
                    span,
                });
                continue;
            }
            regions.push(crate::hir::RegionConstraint {
                name,
                area,
                instances,
            });
        }
        regions
    }

    /// A region's `area: (x0%, y0%, x1%, y1%)`
    fn region_area(&self, pair: &SyntaxNode) -> Result<(f64, f64, f64, f64), String> {
        let tuple = pair
            .first_child_of_kind(SyntaxKind::ConstraintTuple)
            .ok_or("area must be (x0%, y0%, x1%, y1%) in percent of the die")?;
        let tokens: Vec<_> = tuple
            .children_with_tokens()
            .filter_map(|e| e.into_token())
            .filter(|t| !t.kind().is_trivia())
            .collect();
        let mut values = Vec::new();
        let mut i = 0;
        while i < tokens.len() {
            let t = &tokens[i];
            if matches!(t.kind(), SyntaxKind::IntLiteral | SyntaxKind::FloatLiteral) {
                let value: f64 = t
                    .text()
                    .replace('_', "")
                    .parse()
                    .map_err(|_| format!("`{}` is not a number", t.text()))?;
                if tokens.get(i + 1).map(|u| u.kind()) != Some(SyntaxKind::Percent) {
                    return Err(format!(
                        "area value {} needs a unit: a percentage of the die, such as {}%",
                        t.text(),
                        t.text()
                    ));
                }
                if !(0.0..=100.0).contains(&value) {
                    return Err(format!("area value {value}% is not from 0% to 100%"));
                }
                values.push(value);
                i += 2;
            } else {
                i += 1;
            }
        }
        let [x0, y0, x1, y1] = values[..] else {
            return Err(format!(
                "area must have 4 values (x0%, y0%, x1%, y1%), not {}",
                values.len()
            ));
        };
        if x0 > x1 || y0 > y1 {
            return Err(format!(
                "area ({x0}%, {y0}%, {x1}%, {y1}%) must give its low corner first"
            ));
        }
        Ok((x0, y0, x1, y1))
    }

    /// Build the system power state table from a PowerStatesDecl node.
    fn build_power_states_decl(&mut self, node: &SyntaxNode) -> crate::hir::HirPowerStatesDecl {
        use crate::hir::{HirPowerStatesDecl, HirSystemPowerState};
        let mut states = Vec::new();
        for st in node
            .children()
            .filter(|n| n.kind() == SyntaxKind::SystemPowerState)
        {
            let toks: Vec<_> = st
                .children_with_tokens()
                .filter_map(|e| e.into_token())
                .filter(|t| !t.kind().is_trivia())
                .collect();
            let Some(name) = toks
                .iter()
                .find(|t| t.kind() == SyntaxKind::Ident)
                .map(|t| t.text().to_string())
            else {
                continue;
            };
            // Assignments: after '{', pairs of Ident ':' Ident
            let mut assignments = Vec::new();
            let mut i = 0;
            while i < toks.len() {
                if toks[i].kind() == SyntaxKind::Ident
                    && i + 2 < toks.len()
                    && toks[i + 1].kind() == SyntaxKind::Colon
                    && toks[i + 2].kind() == SyntaxKind::Ident
                    && toks[i].text() != name
                {
                    assignments.push((toks[i].text().to_string(), toks[i + 2].text().to_string()));
                    i += 3;
                } else {
                    i += 1;
                }
            }
            states.push(HirSystemPowerState { name, assignments });
        }
        // Transitions: `from -> to` pairs inside the PowerTransitionList node
        let mut transitions = Vec::new();
        if let Some(list) = node
            .children()
            .find(|n| n.kind() == SyntaxKind::PowerTransitionList)
        {
            let toks: Vec<_> = list
                .children_with_tokens()
                .filter_map(|e| e.into_token())
                .filter(|t| !t.kind().is_trivia())
                .collect();
            let mut i = 0;
            while i + 2 < toks.len() {
                if toks[i].kind() == SyntaxKind::Ident
                    && toks[i + 1].kind() == SyntaxKind::Arrow
                    && toks[i + 2].kind() == SyntaxKind::Ident
                {
                    transitions.push((toks[i].text().to_string(), toks[i + 2].text().to_string()));
                    i += 3;
                } else {
                    i += 1;
                }
            }
        }
        HirPowerStatesDecl {
            states,
            transitions,
            span: self.make_span(node),
        }
    }

    /// Validate the supply tree and every `#[power_domain(...)]` reference.
    /// Runs only when declarations exist — designs without them keep the
    /// legacy annotation-only behavior.
    fn validate_power_domain_decls(&mut self, hir: &Hir) {
        use crate::hir::HirPowerDerivation;
        use std::collections::{HashMap, HashSet};

        if hir.power_domain_decls.is_empty() {
            return;
        }

        let mut by_name: HashMap<&str, &crate::hir::HirPowerDomainDecl> = HashMap::new();
        for decl in &hir.power_domain_decls {
            if by_name.insert(decl.name.as_str(), decl).is_some() {
                self.errors.push(HirError {
                    message: format!("duplicate power_domain declaration `{}`", decl.name),
                    span: decl.span.clone(),
                });
            }
        }

        for decl in &hir.power_domain_decls {
            let parent = match &decl.derivation {
                HirPowerDerivation::External => None,
                HirPowerDerivation::Regulated { parent, .. }
                | HirPowerDerivation::Switched { parent, .. } => Some(parent.as_str()),
            };
            if let Some(parent) = parent {
                if !by_name.contains_key(parent) {
                    self.errors.push(HirError {
                        message: format!(
                            "power_domain `{}`: unknown parent domain `{}`",
                            decl.name, parent
                        ),
                        span: decl.span.clone(),
                    });
                }
            }
            // Duplicate state names within a domain
            let mut seen_states = HashSet::new();
            for st in &decl.states {
                if !seen_states.insert(st.name.as_str()) {
                    self.errors.push(HirError {
                        message: format!(
                            "power_domain `{}`: duplicate state `{}`",
                            decl.name, st.name
                        ),
                        span: decl.span.clone(),
                    });
                }
            }
        }

        // Cycle detection: walk parents with a visited set
        for decl in &hir.power_domain_decls {
            let mut visited = HashSet::new();
            let mut cur = decl.name.as_str();
            loop {
                if !visited.insert(cur) {
                    self.errors.push(HirError {
                        message: format!(
                            "power_domain `{}`: supply tree contains a cycle through `{}`",
                            decl.name, cur
                        ),
                        span: decl.span.clone(),
                    });
                    break;
                }
                let Some(d) = by_name.get(cur) else { break };
                match &d.derivation {
                    HirPowerDerivation::External => break,
                    HirPowerDerivation::Regulated { parent, .. }
                    | HirPowerDerivation::Switched { parent, .. } => {
                        if by_name.contains_key(parent.as_str()) {
                            cur = parent.as_str();
                        } else {
                            break;
                        }
                    }
                }
            }
        }

        // Power state table validation: every referenced domain and state
        // must be declared; every domain that declares states must be
        // assigned in every system state (completeness); duplicate system
        // state names are errors.
        if let Some(pst) = &hir.power_states_decl {
            let mut seen = HashSet::new();
            for sys in &pst.states {
                if !seen.insert(sys.name.as_str()) {
                    self.errors.push(HirError {
                        message: format!("duplicate system power state `{}`", sys.name),
                        span: pst.span.clone(),
                    });
                }
                for (domain, state) in &sys.assignments {
                    match by_name.get(domain.as_str()) {
                        None => self.errors.push(HirError {
                            message: format!(
                                "system power state `{}`: unknown power domain `{}`",
                                sys.name, domain
                            ),
                            span: pst.span.clone(),
                        }),
                        Some(d) => {
                            if !d.states.is_empty() && !d.states.iter().any(|s| &s.name == state) {
                                self.errors.push(HirError {
                                    message: format!(
                                        "system power state `{}`: domain `{}` has no state `{}` (declared: {})",
                                        sys.name,
                                        domain,
                                        state,
                                        d.states
                                            .iter()
                                            .map(|s| s.name.as_str())
                                            .collect::<Vec<_>>()
                                            .join(", ")
                                    ),
                                    span: pst.span.clone(),
                                });
                            }
                        }
                    }
                }
                // Completeness: every domain with declared states must appear
                for decl in &hir.power_domain_decls {
                    if !decl.states.is_empty()
                        && !sys.assignments.iter().any(|(d, _)| d == &decl.name)
                    {
                        self.errors.push(HirError {
                            message: format!(
                                "system power state `{}`: domain `{}` declares states but is not assigned here — every stateful domain must appear in every system state",
                                sys.name, decl.name
                            ),
                            span: pst.span.clone(),
                        });
                    }
                }
            }
        }

        // Transition-graph validation: endpoints must be declared system
        // states; self-loops are meaningless.
        if let Some(pst) = &hir.power_states_decl {
            let names: HashSet<&str> = pst.states.iter().map(|s| s.name.as_str()).collect();
            for (from, to) in &pst.transitions {
                for endpoint in [from, to] {
                    if !names.contains(endpoint.as_str()) {
                        self.errors.push(HirError {
                            message: format!(
                                "power transition `{} -> {}`: unknown system power state `{}`",
                                from, to, endpoint
                            ),
                            span: pst.span.clone(),
                        });
                    }
                }
                if from == to {
                    self.errors.push(HirError {
                        message: format!(
                            "power transition `{} -> {}`: self-loops are not meaningful",
                            from, to
                        ),
                        span: pst.span.clone(),
                    });
                }
            }
        }

        // Checked references: every #[power_domain(name)] on an entity must
        // name a declared domain.
        for entity in &hir.entities {
            if let Some(cfg) = &entity.power_domain_config {
                if !by_name.contains_key(cfg.domain_name.as_str()) {
                    self.errors.push(HirError {
                        message: format!(
                            "entity `{}`: #[power_domain({})] references an undeclared power domain — declare it with `power_domain {}: ...;`",
                            entity.name, cfg.domain_name, cfg.domain_name
                        ),
                        span: entity.span.clone(),
                    });
                }
            }
        }
    }

    /// Build entity from syntax node
    fn build_entity(&mut self, node: &SyntaxNode) -> Option<HirEntity> {
        let name = self.extract_name(node)?;
        let name = self.entity_name_in_design(name);

        // Power-intent attributes (#[retention], #[isolation], ...) are staged
        // in `pending_power_config` by the attribute walk and consumed by the
        // next port or signal built. They must not survive the construct they
        // were written in: an attribute node can be visited more than once, so
        // a leftover would silently attach itself to the FIRST port of the
        // NEXT entity. Discard anything still pending on entry.
        self.pending_power_config = None;

        // BUG #240 FIX: Check if entity was preregistered (from merged HIR during file rebuild).
        // If so, use the preregistered ID to maintain consistency; otherwise generate a new one.
        let id = if let Some(&preregistered_id) = self.symbols.entities.get(&name) {
            preregistered_id
        } else {
            let fresh_id = self.next_entity_id();
            // Register in symbol table only if not preregistered
            self.symbols.entities.insert(name.clone(), fresh_id);
            fresh_id
        };

        // Default visibility (will be overridden by caller using pending_visibility)
        let visibility = HirVisibility::Private;

        // Check if this is an async (NCL) entity
        let is_async = node
            .children_with_tokens()
            .any(|child| child.kind() == SyntaxKind::AsyncKw);

        // IMPORTANT: Consume entity-level power_domain_config BEFORE processing ports
        // Otherwise build_port() will steal it via its own .take()
        let entity_power_domain_config = self.pending_power_domain_config.take();

        // Clock bounds belong to the entity that declares them; domains are
        // known by name, and another entity may have bound the same name
        self.symbols.clock_domain_frequencies.clear();
        self.symbols.clock_domain_relations.clear();

        // Build generics first - this must come before ports since ports may reference generic parameters
        let generics =
            if let Some(generic_list) = node.first_child_of_kind(SyntaxKind::GenericParamList) {
                let params = self.parse_generic_params(&generic_list);

                // Register generic parameters in symbol table so ports can reference them
                for param in &params {
                    self.symbols
                        .add_to_scope(&param.name, SymbolId::GenericParam(param.name.clone()));
                }

                // Register clock domain lifetimes in symbol table
                // (may already be registered by build_generic_param for frequency-bound lifetimes)
                for param in &params {
                    if let HirGenericType::ClockDomain = param.param_type {
                        if !self.symbols.clock_domains.contains_key(&param.name) {
                            let domain_id = ClockDomainId(self.symbols.clock_domains.len() as u32);
                            self.symbols
                                .clock_domains
                                .insert(param.name.clone(), domain_id);
                        }
                    }
                }

                params
            } else {
                Vec::new()
            };

        // Build ports after generics so they can reference generic clock domains
        let mut ports = Vec::new();
        let mut port_spans = Vec::new();
        let mut signals = Vec::new();
        let mut assignments = Vec::new();

        if let Some(port_list) = node.first_child_of_kind(SyntaxKind::PortList) {
            // Single pass: process attributes AND build ports in order
            // This ensures #[detection_signal] applies to the port that follows it
            for child in port_list.children() {
                match child.kind() {
                    SyntaxKind::Attribute => {
                        // Process attribute to set pending flags (detection_signal, memory_config, etc.)
                        self.process_attribute(&child);
                    }
                    SyntaxKind::PortDecl => {
                        if let Some(port) = self.build_port(&child) {
                            ports.push(port);
                            port_spans.push(self.make_span(&child));
                        }
                    }
                    _ => {}
                }
            }
            let io_delay = self.extract_entity_io_delay(&port_list);
            self.settle_port_timing(&mut ports, &port_spans, io_delay);

            // `async` entities get the implicit handshake ports a clocked
            // parent uses to drive them (four-phase req/ack, see
            // `hir::NCL_REQ_PORT`), unless the entity declares them itself.
            if is_async {
                self.add_ncl_handshake_ports(&mut ports);
            }

            // Second pass: build entity body items (signals, assignments, let bindings)
            // Clear only SIGNAL-LEVEL pending attribute state from first pass
            // NOTE: Do NOT clear entity-level attributes (safety_mechanism_config, assumed_mechanisms)
            // as they are consumed later when building the HirEntity
            self.pending_cdc_config = None;
            self.pending_path_exception = None;
            self.pending_trace_config = None;
            self.pending_detection_config = None;

            for child in port_list.children() {
                match child.kind() {
                    SyntaxKind::Attribute => {
                        // Process attributes for signals in the second pass
                        self.process_attribute(&child);
                    }
                    SyntaxKind::PortDecl => {
                        // Already processed in first pass
                    }
                    SyntaxKind::SignalDecl => {
                        if let Some(signal) = self.build_signal(&child) {
                            signals.push(signal);
                        }
                    }
                    SyntaxKind::AssignmentStmt => {
                        // Check if this is a tuple destructuring assignment (LHS is a TupleExpr)
                        if let Some(tuple_expr) =
                            child.children().find(|n| n.kind() == SyntaxKind::TupleExpr)
                        {
                            // Extract signal names from tuple expression
                            let signal_names: Vec<String> = tuple_expr
                                .children()
                                .filter(|n| n.kind() == SyntaxKind::IdentExpr)
                                .filter_map(|n| {
                                    n.children_with_tokens()
                                        .filter_map(|elem| elem.into_token())
                                        .find(|t| t.kind() == SyntaxKind::Ident)
                                        .map(|t| t.text().to_string())
                                })
                                .collect();

                            // Extract RHS expression
                            // Skip the first child (LHS TupleExpr) and collect all RHS nodes
                            // Parser creates function calls as: IdentExpr + CallExpr siblings
                            // Use build_chained_rhs_expression to combine them
                            for (i, ch) in child.children().enumerate() {
                                trace!("  [{}] {:?}", i, ch.kind());
                            }

                            // Build the RHS by combining IdentExpr + CallExpr siblings
                            let rhs_nodes: Vec<_> = child.children().skip(1).collect();
                            trace!(
                                "[HIR_ENTITY_DEBUG] Building RHS from {} nodes",
                                rhs_nodes.len()
                            );

                            let rhs_expr = if rhs_nodes.len() == 2
                                && rhs_nodes[0].kind() == SyntaxKind::IdentExpr
                                && rhs_nodes[1].kind() == SyntaxKind::CallExpr
                            {
                                // IdentExpr + CallExpr pattern: function call
                                // Extract function name from IdentExpr
                                let func_name = rhs_nodes[0]
                                    .children_with_tokens()
                                    .filter_map(|elem| elem.into_token())
                                    .find(|t| t.kind() == SyntaxKind::Ident)
                                    .map(|t| t.text().to_string());

                                // Extract arguments from CallExpr
                                let call_node = &rhs_nodes[1];
                                let args: Vec<HirExpression> = call_node
                                    .children()
                                    .filter_map(|arg_node| self.build_expression(&arg_node))
                                    .collect();

                                func_name.map(|name| {
                                    HirExpression::Call(HirCallExpr {
                                        function: name,
                                        type_args: vec![],
                                        named_type_args: IndexMap::new(),
                                        args,
                                        impl_style: ImplStyle::default(),
                                    })
                                })
                            } else {
                                None
                            };

                            if let Some(rhs_expr) = rhs_expr {
                                trace!(
                                    "[HIR_ENTITY_DEBUG] RHS expression type: {:?}",
                                    std::mem::discriminant(&rhs_expr)
                                );
                                // Create an assignment for each signal: signal_i = rhs.i
                                for (idx, signal_name) in signal_names.iter().enumerate() {
                                    // Find the signal ID by name
                                    if let Some(&signal_id) = self.symbols.signals.get(signal_name)
                                    {
                                        let assignment = HirAssignment {
                                            id: self.next_assignment_id(),
                                            lhs: HirLValue::Signal(signal_id),
                                            assignment_type: HirAssignmentType::Combinational,
                                            rhs: HirExpression::FieldAccess {
                                                base: Box::new(rhs_expr.clone()),
                                                field: idx.to_string(),
                                            },
                                            comments: vec![],
                                        };
                                        assignments.push(assignment);
                                    }
                                }
                            }
                        } else if let Some(assignment) =
                            self.build_assignment(&child, HirAssignmentType::Combinational)
                        {
                            assignments.push(assignment);
                        }
                    }
                    SyntaxKind::LetStmt => {
                        // Let bindings in entity bodies are treated as combinational assignments
                        // Convert let statements to signals + assignments
                        let let_stmts = self.build_let_statements_from_node(&child);
                        for stmt in let_stmts {
                            if let HirStatement::Let(let_stmt) = stmt {
                                // Create a signal for the let binding
                                // BUG #158 FIX: Store the initial value for gate-level synthesis
                                let signal = HirSignal {
                                    id: SignalId(let_stmt.id.0), // Reuse the variable ID as signal ID
                                    name: let_stmt.name.clone(),
                                    signal_type: let_stmt.var_type.clone(),
                                    initial_value: Some(let_stmt.value.clone()),
                                    clock_domain: None,
                                    span: self.make_span(&child),
                                    memory_config: None,
                                    trace_config: None,
                                    cdc_config: None,
                                    path_exception: None,
                                    breakpoint_config: None,
                                    power_config: None,
                                    safety_config: None,
                                    power_domain: self.current_default_power_domain.clone(),
                                    clock_domain_name: None,
                                    comments: vec![],
                                };
                                signals.push(signal);

                                // Create a combinational assignment for the initialization
                                let assignment = HirAssignment {
                                    id: self.next_assignment_id(),
                                    lhs: HirLValue::Signal(SignalId(let_stmt.id.0)),
                                    assignment_type: HirAssignmentType::Combinational,
                                    rhs: let_stmt.value,
                                    comments: vec![],
                                };
                                assignments.push(assignment);
                            }
                        }
                    }
                    _ => {} // Ports are already handled, ignore others
                }
            }
        }

        // Build clock domains - look for lifetime-like annotations
        let mut clock_domains = Vec::new();

        // Extract clock domains from port types, with optional frequency from generic params
        let mut seen_domains = std::collections::HashSet::new();
        for port in &ports {
            let domain_id = match &port.port_type {
                HirType::Clock(Some(domain_id)) => Some(*domain_id),
                HirType::Reset {
                    clock_domain: Some(domain_id),
                    ..
                } => Some(*domain_id),
                _ => None,
            };

            if let Some(domain_id) = domain_id {
                if seen_domains.insert(domain_id) {
                    // Look up domain name and frequency from symbol table
                    let (domain_name, frequency_hz) = self
                        .symbols
                        .clock_domains
                        .iter()
                        .find(|(_, &id)| id == domain_id)
                        .map(|(name, _)| {
                            let freq = self.symbols.clock_domain_frequencies.get(name).copied();
                            (name.clone(), freq)
                        })
                        .unwrap_or_else(|| (format!("clk_{}", domain_id.0), None));
                    let derived_from = self
                        .symbols
                        .clock_domain_relations
                        .get(&domain_name)
                        .cloned();

                    clock_domains.push(HirClockDomain {
                        id: domain_id,
                        name: domain_name,
                        frequency_hz,
                        derived_from,
                    });
                }
            }
        }

        // A domain made from another is recorded even when the entity has
        // no clock port of it: the relation says its data is timed with the
        // source clock's
        for (domain_name, relation) in &self.symbols.clock_domain_relations {
            let Some(&id) = self.symbols.clock_domains.get(domain_name) else {
                continue;
            };
            if seen_domains.insert(id) {
                clock_domains.push(HirClockDomain {
                    id,
                    name: domain_name.clone(),
                    frequency_hz: self
                        .symbols
                        .clock_domain_frequencies
                        .get(domain_name)
                        .copied(),
                    derived_from: Some(relation.clone()),
                });
            }
        }

        trace!(
            "[HIR_ENTITY_DEBUG] Built entity '{}' with {} signals and {} assignments",
            name,
            signals.len(),
            assignments.len()
        );

        // Consume pending pipeline config (from #[pipeline(stages=N)] attribute)
        let pipeline_config = self.pending_pipeline_config.take();

        // Consume pending vendor IP config (from #[xilinx_ip], #[intel_ip], etc. attributes)
        let vendor_ip_config = self.pending_vendor_ip_config.take();

        // Consume pending safety mechanism config (from #[safety_mechanism(...)] attribute)
        let safety_mechanism_config = self.pending_safety_mechanism_config.take();

        // Consume pending SEooC config (from #[seooc(...)] attribute)
        // and merge any pending assumed mechanisms (from #[assumed_mechanism(...)] attributes)
        let seooc_config = {
            let mut config = self.pending_seooc_config.take();
            let assumed_mechanisms = std::mem::take(&mut self.pending_assumed_mechanisms);

            if !assumed_mechanisms.is_empty() {
                // If we have assumed mechanisms, ensure we have a seooc_config
                let config = config.get_or_insert_with(Default::default);
                config.assumed_mechanisms.extend(assumed_mechanisms);
            }

            config
        };

        // Use entity_power_domain_config captured at the top of this function
        // (before processing ports, which also can consume pending_power_domain_config)

        // Build power domains from generic parameters with PowerDomain type
        let mut power_domains = Vec::new();
        let mut default_power_domain: Option<String> = None;

        for (idx, generic) in generics.iter().enumerate() {
            if let HirGenericType::PowerDomain { is_default } = &generic.param_type {
                let domain_id = PowerDomainId(idx as u32);
                power_domains.push(HirPowerDomain {
                    id: domain_id,
                    name: generic.name.clone(),
                    domain_type: PowerDomainType::Switchable, // Default, can be overridden
                    supply: None,
                    voltage_mv: None,
                });

                // Track default power domain
                if *is_default || (power_domains.len() == 1 && default_power_domain.is_none()) {
                    // First power domain is default if only one, or explicit (default) marker
                    default_power_domain = Some(generic.name.clone());
                }
            }
        }

        // Store default power domain in power_domain_config for inheritance
        let entity_power_domain_config = if let Some(default_domain) = default_power_domain {
            Some(PowerDomainConfig {
                domain_name: default_domain,
                ..Default::default()
            })
        } else {
            entity_power_domain_config
        };

        // Consume pending compiled IP config (from #[compiled_ip("path.skb")] attribute)
        let compiled_ip_config = self.pending_compiled_ip_config.take();

        Some(HirEntity {
            id,
            name,
            is_async, // NCL async entity detection
            visibility,
            ports,
            generics,
            clock_domains,
            signals,
            assignments,
            span: self.make_span(node),
            pipeline_config,
            vendor_ip_config,
            power_domains,
            power_domain_config: entity_power_domain_config,
            safety_mechanism_config,
            seooc_config,
            compiled_ip_config,
            comments: Self::collect_leading_comments(node),
            specialized_from: None,
            specialized_type_args: Default::default(),
        })
    }

    /// Build a `board Name { ... }` declaration.
    fn build_board(&mut self, node: &SyntaxNode) -> Option<crate::hir::HirBoard> {
        use crate::hir::{BoardPinKind, HirBoard, HirBoardPin, PinLocation};

        let name = node
            .children_with_tokens()
            .filter_map(|e| e.into_token())
            .filter(|t| t.kind() == SyntaxKind::Ident)
            .nth(1)? // after the contextual 'board'
            .text()
            .to_string();
        let device = node
            .first_child_of_kind(SyntaxKind::BoardDevice)
            .and_then(|d| {
                d.first_token_of_kind(SyntaxKind::StringLiteral)
                    .map(|t| t.text().trim_matches('"').to_string())
            });
        let mut pins: Vec<HirBoardPin> = Vec::new();
        for pin_node in node.children().filter(|c| c.kind() == SyntaxKind::BoardPin) {
            let Some(pin_name) = self.extract_name_allow_keywords(&pin_node) else {
                continue;
            };
            let kind = match pin_node.first_child_of_kind(SyntaxKind::PortDirection) {
                Some(dir) if dir.first_token_of_kind(SyntaxKind::InKw).is_some() => {
                    BoardPinKind::Input
                }
                Some(dir) if dir.first_token_of_kind(SyntaxKind::OutKw).is_some() => {
                    BoardPinKind::Output
                }
                Some(dir) if dir.first_token_of_kind(SyntaxKind::InoutKw).is_some() => {
                    BoardPinKind::Inout
                }
                _ => BoardPinKind::Reserved,
            };
            let block = pin_node.first_child_of_kind(SyntaxKind::PhysicalConstraintBlock);
            let Some(constraints) = block
                .as_ref()
                .and_then(|b| self.extract_physical_constraints(b))
            else {
                continue;
            };
            let width = match &constraints.pin_location {
                Some(PinLocation::Single(_)) | Some(PinLocation::Differential { .. }) => 1,
                Some(PinLocation::Multiple(pins)) => pins.len() as u32,
                None => {
                    self.errors.push(HirError {
                        message: format!(
                            "board pin '{name}.{pin_name}' needs its pins: pin: \"...\" or pins: [...]"
                        ),
                        span: self.make_span(&pin_node),
                    });
                    continue;
                }
            };
            let connected = block
                .as_ref()
                .and_then(|b| Self::constraint_string(b, "connected"));
            if pins.iter().any(|p| p.name == pin_name) {
                self.errors.push(HirError {
                    message: format!("board '{name}' declares pin '{pin_name}' twice"),
                    span: self.make_span(&pin_node),
                });
                continue;
            }
            pins.push(HirBoardPin {
                name: pin_name,
                kind,
                width,
                constraints,
                connected,
            });
        }
        Some(HirBoard { name, device, pins })
    }

    /// A string constraint's value from a constraint block, by key.
    fn constraint_string(block: &SyntaxNode, key: &str) -> Option<String> {
        block
            .children()
            .filter(|c| c.kind() == SyntaxKind::ConstraintPair)
            .find_map(|pair| {
                let mut tokens = pair
                    .children_with_tokens()
                    .filter_map(|e| e.into_token())
                    .filter(|t| !t.kind().is_trivia());
                let k = tokens.next()?;
                if k.text() != key {
                    return None;
                }
                tokens
                    .find(|t| t.kind() == SyntaxKind::StringLiteral)
                    .map(|t| t.text().trim_matches('"').to_string())
            })
    }

    /// `@ Board.pin[hi:lo]`: a port's binding to a board pin, resolved once
    /// imports are merged.
    fn extract_board_pin_binding(&self, node: &SyntaxNode) -> Option<PhysicalConstraints> {
        let tokens: Vec<_> = node
            .children_with_tokens()
            .filter_map(|e| e.into_token())
            .filter(|t| !t.kind().is_trivia())
            .collect();
        // '@' Board '.' pin ['[' hi [':' lo] ']']
        let board = tokens.get(1)?.text().to_string();
        let pin = tokens.get(3)?.text().to_string();
        let numbers: Vec<u32> = tokens
            .iter()
            .skip(4)
            .filter(|t| t.kind() == SyntaxKind::IntLiteral)
            .filter_map(|t| t.text().replace('_', "").parse().ok())
            .collect();
        let bits = match numbers.as_slice() {
            [] => None,
            [bit] => Some((*bit, *bit)),
            [hi, lo, ..] => Some((*hi, *lo)),
        };
        Some(PhysicalConstraints {
            pin_location: None,
            io_standard: None,
            drive_strength: None,
            slew_rate: None,
            termination: None,
            schmitt_trigger: None,
            bank: None,
            diff_term: None,
            pad_type: None,
            pad_cell: None,
            ldo_config: None,
            drive_override: None,
            board_pin: Some(crate::hir::BoardPinRef { board, pin, bits }),
            vref_level: None,
            odt_ohms: None,
            timing: None,
        })
    }

    /// Add the implicit `ncl_req` input and `ncl_ack` output of an `async`
    /// entity to its port list (each only if not declared explicitly)
    fn add_ncl_handshake_ports(&mut self, ports: &mut Vec<HirPort>) {
        for (name, direction) in [
            (crate::hir::NCL_REQ_PORT, HirPortDirection::Input),
            (crate::hir::NCL_ACK_PORT, HirPortDirection::Output),
        ] {
            if ports.iter().any(|p| p.name == name) {
                continue;
            }
            let id = self.next_port_id();
            let port_type = HirType::Bit(1);
            self.symbols.ports.insert(name.to_string(), id);
            self.symbols.port_types.insert(id, port_type.clone());
            self.symbols.add_to_scope(name, SymbolId::Port(id));
            ports.push(HirPort {
                id,
                name: name.to_string(),
                direction,
                port_type,
                clock_domain_name: None,
                physical_constraints: None,
                detection_config: None,
                power_domain_config: None,
                isolation_config: None,
                retention_config: None,
                comments: Vec::new(),
            });
        }
    }

    /// Build port from syntax node
    fn build_port(&mut self, node: &SyntaxNode) -> Option<HirPort> {
        self.reject_stray_path_exception();
        let id = self.next_port_id();
        // Use extract_name_allow_keywords for ports since keywords are valid port names
        let name = self.extract_name_allow_keywords(node)?;

        // Get direction
        let direction = if let Some(dir_node) = node.first_child_of_kind(SyntaxKind::PortDirection)
        {
            self.extract_port_direction(&dir_node)
        } else {
            HirPortDirection::Input // Default
        };

        // Get type - look for TypeAnnotation first
        let port_type =
            if let Some(type_node) = node.first_child_of_kind(SyntaxKind::TypeAnnotation) {
                self.extract_hir_type(&type_node)
            } else {
                self.extract_hir_type(node)
            };

        // TRIAGE #13/#14: clock-domain lifetime from the port's type
        // annotation (`clock<'dst>`, `bit[8]<'src>`, `bit<'src>`)
        // (scan ONLY the type annotation — the Lifetime token kind is also
        // used for based literals like 'b0101 in initializer expressions)
        let clock_domain_name = node
            .first_child_of_kind(SyntaxKind::TypeAnnotation)
            .and_then(|ty| Self::find_domain_lifetime(&ty));

        // Extract physical constraints if present, or a binding to a board pin
        let physical_constraints = node
            .first_child_of_kind(SyntaxKind::PhysicalConstraintBlock)
            .and_then(|constraint_node| self.extract_physical_constraints(&constraint_node))
            .or_else(|| {
                let binding = node.first_child_of_kind(SyntaxKind::BoardPinBinding)?;
                self.extract_board_pin_binding(&binding)
            });

        if let Some(timing) = physical_constraints
            .as_ref()
            .and_then(|c| c.timing.as_ref())
        {
            let span = self.make_span(node);
            self.check_port_timing(&name, &direction, &port_type, timing, span);
        }

        // Register in symbol table
        self.symbols.ports.insert(name.clone(), id);
        self.symbols.port_types.insert(id, port_type.clone()); // BUG FIX #5
                                                               // Also add to general scope for lookup
        self.symbols.add_to_scope(&name, SymbolId::Port(id));

        // Consume pending detection_config from #[detection_signal(...)] attribute
        let detection_config = self.pending_detection_config.take();
        // Consume pending power_domain_config from #[power_domain("name")] attribute
        let power_domain_config = self.pending_power_domain_config.take();

        // `#[isolation(...)]` / `#[retention]` on a PORT land in
        // pending_power_config (the same staging signals use). Without
        // consuming it here, a port annotation was silently dropped — the
        // power-domain crossing check could never be satisfied on the port
        // it names, and the stale value would leak onto the next signal.
        let port_power = self.pending_power_config.take();
        let isolation_config = port_power.as_ref().and_then(|pc| pc.isolation.clone());
        let retention_config = port_power.as_ref().and_then(|pc| pc.retention.clone());

        Some(HirPort {
            id,
            name,
            direction,
            port_type,
            clock_domain_name,
            physical_constraints,
            detection_config,
            power_domain_config,
            isolation_config,
            retention_config,
            comments: Self::collect_leading_comments(node),
        })
    }

    /// Build implementation from syntax node
    /// Drop pending attribute state that belongs to a single signal or
    /// instance (`#[cdc]`, `#[trace]`, `#[memory]`, `#[breakpoint]`, power,
    /// `#[implements]`, latency, detection). Used when attributes are
    /// processed a second time for an item that is not built on that pass.
    /// A timing exception attribute that no signal declaration followed
    /// is an error: it would otherwise change nothing, silently.
    fn reject_stray_path_exception(&mut self) {
        if let Some((exception, attribute)) = self.pending_path_exception.take() {
            let name = match exception {
                crate::hir::PathException::FalsePath => "false_path",
                crate::hir::PathException::Multicycle(_) => "multicycle",
                crate::hir::PathException::MaxDelay { .. } => "max_delay",
            };
            self.errors.push(HirError {
                message: format!(
                    "#[{name}] belongs on the declaration of the register its paths end at \
                     (`signal`); on an input port that does not change use `@ {{ static }}`"
                ),
                span: self.make_span(&attribute),
            });
        }
    }

    fn clear_item_attribute_state(&mut self) {
        self.pending_cdc_config = None;
        self.pending_path_exception = None;
        self.pending_trace_config = None;
        self.pending_memory_config = None;
        self.pending_breakpoint_config = None;
        self.pending_power_config = None;
        self.pending_safety_config = None;
        self.pending_latency = None;
        self.pending_detection_config = None;
    }

    fn build_implementation(&mut self, node: &SyntaxNode) -> Option<HirImplementation> {
        // See build_entity: staged power-intent attributes never cross a
        // construct boundary.
        self.pending_power_config = None;

        // Get target entity name
        let entity_name = self.extract_name(node)?;
        let entity_name = self.entity_name_in_design(entity_name);
        trace!(
            "[HIR_IMPL_DEBUG] build_implementation: entity_name='{}', symbols.entities has {} entries",
            entity_name,
            self.symbols.entities.len()
        );

        // BUG #179 FIX: Set current impl entity name for generating unique constant IDs
        self.current_impl_entity_name = Some(entity_name.clone());

        // Look up entity ID
        let entity = match self.symbols.entities.get(&entity_name) {
            Some(e) => *e,
            None => {
                trace!(
                    "[HIR_IMPL_DEBUG] build_implementation: entity '{}' NOT FOUND in symbols.entities, skipping impl block",
                    entity_name
                );
                self.current_impl_entity_name = None; // Clear on early return
                return None;
            }
        };

        // Enter new scope and add ports to symbol table
        self.symbols.enter_scope();

        // Get the built entity and add its ports and generic parameters to the current scope
        // Also extract default power domain for signal inheritance
        let (ports, generics) = if let Some(built_entity) = self.built_entities.get(&entity_name) {
            // Set current entity's default power domain for signal inheritance
            self.current_default_power_domain = built_entity
                .power_domain_config
                .as_ref()
                .map(|c| c.domain_name.clone());
            (built_entity.ports.clone(), built_entity.generics.clone())
        } else {
            self.current_default_power_domain = None;
            (Vec::new(), Vec::new())
        };

        for port in &ports {
            self.symbols
                .add_to_scope(&port.name, SymbolId::Port(port.id));
            // Event triggers (`on(clk.rise)`) look ports up by name in the flat
            // port table, which otherwise holds the ports of whichever entity was
            // declared last. With `entity A`, `entity B`, `impl A` in one file,
            // A's `on(clk.rise)` bound to B's `clk`, so its process lost its
            // clock and became combinational.
            self.symbols.ports.insert(port.name.clone(), port.id);
        }

        // Add generic parameters to scope so they can be referenced in the impl
        for generic in &generics {
            self.symbols
                .add_to_scope(&generic.name, SymbolId::GenericParam(generic.name.clone()));
        }

        // Named sequences and properties, and the clocks, that the
        // implementation's assertions and covergroups use
        self.enter_temporal_scope(node, &ports);
        // Concurrent assertions, formal blocks and covergroups: built after
        // every other item, so that they can name any signal or instance
        let mut verification_nodes = Vec::new();

        let mut signals = Vec::new();
        let mut variables = Vec::new();
        let mut constants = Vec::new();
        let mut functions = Vec::new();
        let mut event_blocks = Vec::new();
        let mut assignments = Vec::new();
        let mut statements: Vec<HirStatement> = Vec::new();
        let mut instances = Vec::new();

        // BUG #85 FIX: Track signals whose type is an entity name (e.g., `signal mul: FpMul<Fp32Format>`)
        // These will be converted to HirInstance objects in a post-processing step.
        let mut entity_signal_map: IndexMap<SignalId, EntitySignalInfo> = IndexMap::new();

        // Build implementation items
        let children_count = node.children().count();
        trace!(
            "[HIR_IMPL_DEBUG] build_implementation for '{}': {} children in impl block",
            entity_name,
            children_count
        );

        // BUG #85 FIX: Pre-register ALL InstanceDecl names in the symbol table
        // BEFORE processing any other statements. This ensures that expressions
        // like `uart_tx.busy` in assignments can resolve the instance name,
        // even when the entity isn't in scope (external entities).
        for child in node.children() {
            if child.kind() == SyntaxKind::InstanceDecl {
                if let Some(iname) = child
                    .children_with_tokens()
                    .filter_map(|elem| elem.into_token())
                    .find(|t| t.kind() == SyntaxKind::Ident)
                    .map(|t| t.text().to_string())
                {
                    if !self.symbols.variables.contains_key(&iname) {
                        let var_id = self.next_variable_id();
                        self.symbols.variables.insert(iname.clone(), var_id);
                        self.symbols
                            .add_to_scope(&iname, SymbolId::Variable(var_id));
                        trace!(
                            "[BUG #85 FIX] Pre-registered instance '{}' as Variable({:?})",
                            iname,
                            var_id
                        );
                    }
                }
            }
        }

        for child in node.children() {
            trace!("[HIR_IMPL_DEBUG]   child kind: {:?}", child.kind());
            if !matches!(child.kind(), SyntaxKind::Attribute | SyntaxKind::SignalDecl) {
                self.reject_stray_path_exception();
            }
            match child.kind() {
                SyntaxKind::Attribute => {
                    // Process attribute to set pending configs (e.g., #[implements(...)])
                    self.process_attribute(&child);
                }
                SyntaxKind::SignalDecl => {
                    if let Some(signal) = self.build_signal(&child) {
                        // BUG #85 FIX: Check if this signal's type is actually an entity name.
                        // If so, store it in entity_signal_map for later conversion to HirInstance.
                        if let HirType::Custom(ref type_name) = signal.signal_type {
                            let type_name = &self.entity_name_in_design(type_name.clone());
                            if let Some(&entity_id) = self.symbols.entities.get(type_name) {
                                let (generic_args, named_generic_args) = self
                                    .extract_entity_generic_args_from_signal_node(
                                        &child, type_name,
                                    );
                                entity_signal_map.insert(
                                    signal.id,
                                    EntitySignalInfo {
                                        name: signal.name.clone(),
                                        entity_id,
                                        entity_name: type_name.clone(),
                                        generic_args,
                                        named_generic_args,
                                    },
                                );
                                // Don't push to signals — will become an instance
                                continue;
                            }
                        }
                        signals.push(signal);
                    }
                }
                SyntaxKind::VariableDecl => {
                    if let Some(variable) = self.build_variable(&child) {
                        variables.push(variable);
                    }
                }
                SyntaxKind::ConstantDecl => {
                    if let Some(constant) = self.build_constant(&child) {
                        constants.push(constant);
                    }
                }
                SyntaxKind::EnumDecl => {
                    // Handle enum declarations inside impl blocks (e.g., `enum State { Idle, Transfer(bit[3]) }`)
                    // Register the enum type in the symbol table so it can be referenced by signals and expressions
                    if let Some(enum_type) = self.build_enum_type(&child) {
                        let name = enum_type.name.clone();
                        let type_def = HirType::Enum(Box::new(enum_type));
                        self.symbols
                            .user_types
                            .insert(name.clone(), type_def.clone());
                        // Store in pending_impl_types to be added to hir.user_defined_types later
                        self.pending_impl_udts.push(HirUserDefinedType {
                            name,
                            visibility: HirVisibility::Private,
                            type_def,
                        });
                    }
                }
                SyntaxKind::StructDecl => {
                    if let Some(struct_type) = self.build_struct_type(&child) {
                        let name = struct_type.name.clone();
                        let type_def = HirType::Struct(struct_type);
                        self.symbols
                            .user_types
                            .insert(name.clone(), type_def.clone());
                        self.pending_impl_udts.push(HirUserDefinedType {
                            name,
                            visibility: HirVisibility::Private,
                            type_def,
                        });
                    }
                }
                SyntaxKind::FunctionDecl => {
                    if let Some(function) = self.build_function(&child) {
                        functions.push(function);
                    }
                }
                SyntaxKind::EventBlock => {
                    if let Some(block) = self.build_event_block(&child) {
                        event_blocks.push(block);
                    }
                }
                SyntaxKind::AssignmentStmt => {
                    // BUG #10.3 FIX: Auto-create implicit signals for bare combinational
                    // assignments to undeclared names at impl level (e.g., `baud_tick = (expr)`)
                    // Check if LHS is a simple identifier not in the symbol table
                    let lhs_exprs: Vec<_> = child
                        .children()
                        .filter(|n| matches!(n.kind(), SyntaxKind::IdentExpr))
                        .collect();
                    if let Some(lhs_node) = lhs_exprs.first() {
                        let lhs_name = lhs_node
                            .first_token_of_kind(SyntaxKind::Ident)
                            .map(|t| t.text().to_string());
                        if let Some(ref name) = lhs_name {
                            if self.symbols.lookup(name).is_none() {
                                // Create an implicit signal for this undeclared name
                                let sig_id = self.next_signal_id();
                                let implicit_signal = HirSignal {
                                    id: sig_id,
                                    name: name.clone(),
                                    signal_type: HirType::Bit(1), // Default to 1-bit; MIR will infer actual width
                                    initial_value: None,
                                    clock_domain: None,
                                    span: self.make_span(&child),
                                    memory_config: None,
                                    trace_config: None,
                                    cdc_config: None,
                                    path_exception: None,
                                    breakpoint_config: None,
                                    power_config: None,
                                    safety_config: None,
                                    power_domain: self.current_default_power_domain.clone(),
                                    clock_domain_name: None,
                                    comments: vec![],
                                };
                                signals.push(implicit_signal);
                                // Register in symbol table so both LHS and RHS references resolve
                                self.symbols.add_to_scope(name, SymbolId::Signal(sig_id));
                            }
                        }
                    }
                    if let Some(assignment) =
                        self.build_assignment(&child, HirAssignmentType::Combinational)
                    {
                        assignments.push(assignment);
                    }
                }
                SyntaxKind::LetStmt => {
                    // Let bindings in impl blocks are treated as variables with combinational assignments
                    // Handle both simple let and tuple destructuring
                    let let_stmts = self.build_let_statements_from_node(&child);
                    trace!(
                        "[HIR_IMPL_DEBUG] LetStmt produced {} statements",
                        let_stmts.len()
                    );
                    for stmt in let_stmts {
                        if let HirStatement::Let(let_stmt) = stmt {
                            trace!(
                                "[HIR_IMPL_DEBUG] Processing let binding '{}' (id: {:?})",
                                let_stmt.name,
                                let_stmt.id
                            );
                            // A `let` with a port's name hides the port for the rest of the
                            // impl, so the port is never driven. Say so where it happens.
                            if let Some(port) = ports.iter().find(|p| p.name == let_stmt.name) {
                                let hint = if matches!(port.direction, HirPortDirection::Input) {
                                    String::new()
                                } else {
                                    format!("; to drive the port write `{} = ...`", port.name)
                                };
                                self.errors.push(HirError {
                                    message: format!(
                                        "`let {}` shadows port `{}` of `{}`{}",
                                        let_stmt.name, port.name, entity_name, hint
                                    ),
                                    span: self.make_span(&child),
                                });
                            }
                            // BUG #65/#66 DEBUG: Log if creating variable with Float16 type
                            if matches!(let_stmt.var_type, HirType::Float16) {
                                trace!("[BUG #65/#66 FOUND IT IN HIR!] Creating HIR variable '{}' with Float16 type", let_stmt.name);
                            }

                            // Create a variable for the let binding
                            // BUG #158 FIX: Store the initial value so that constants can be
                            // properly synthesized to TIE cells in gate-level synthesis
                            let variable = HirVariable {
                                id: let_stmt.id,
                                name: let_stmt.name.clone(),
                                var_type: let_stmt.var_type.clone(),
                                explicit_type: Self::node_has_type_annotation(&child),
                                initial_value: Some(let_stmt.value.clone()),
                                span: self.make_span(&child),
                                comments: vec![],
                            };

                            // Variables are registered in symbol table by build_let_statement()
                            // (this happens inside build_let_statements_from_node)
                            variables.push(variable);

                            // Create a combinational assignment for the initialization
                            let assignment = HirAssignment {
                                id: self.next_assignment_id(),
                                lhs: HirLValue::Variable(let_stmt.id),
                                assignment_type: HirAssignmentType::Combinational,
                                rhs: let_stmt.value,
                                comments: vec![],
                            };
                            assignments.push(assignment);
                        }
                    }
                }
                // Concurrent assertions, formal blocks and covergroups
                _ if Self::is_verification_item(&child)
                    || matches!(
                        child.kind(),
                        SyntaxKind::FormalBlock | SyntaxKind::CovergroupDecl
                    ) =>
                {
                    verification_nodes.push(child.clone());
                }
                // Immediate assertions in impl blocks
                SyntaxKind::AssertStmt => {
                    if let Some(stmt) = self.build_assert_statement(&child) {
                        statements.push(HirStatement::Assert(stmt));
                    }
                }
                SyntaxKind::AssumeMacroStmt => {
                    if let Some(stmt) = self.build_assume_macro_statement(&child) {
                        statements.push(HirStatement::Assume(stmt));
                    }
                }
                SyntaxKind::CoverMacroStmt => {
                    if let Some(stmt) = self.build_cover_macro_statement(&child) {
                        statements.push(HirStatement::Cover(stmt));
                    }
                }
                SyntaxKind::GenerateForStmt => {
                    // Elaborate generate-for at the impl level: expand the loop
                    // and directly add signals, instances, and assignments.
                    self.elaborate_generate_for_in_impl(
                        &child,
                        &mut signals,
                        &mut instances,
                        &mut assignments,
                        &mut variables,
                        &mut statements,
                    );
                }
                SyntaxKind::WhileStmt => {
                    if let Some(while_stmt) = self.build_while_statement(&child) {
                        statements.push(HirStatement::While(while_stmt));
                    }
                }
                SyntaxKind::IfStmt => {
                    if let Some(if_stmt) = self.build_if_statement(&child) {
                        statements.push(HirStatement::If(if_stmt));
                    }
                }
                _ => {}
            }
        }

        // BUG #85 FIX: Convert entity-typed signals to instances
        if !entity_signal_map.is_empty() {
            self.convert_entity_signals_to_instances(
                &entity_signal_map,
                &mut signals,
                &mut assignments,
                &mut instances,
            );
        }

        self.reject_stray_path_exception();

        // Build instances BEFORE exiting scope so signals are still accessible
        // Process Attributes again in this loop for #[implements(...)] on instances
        for child in node.children() {
            match child.kind() {
                SyntaxKind::Attribute => {
                    // Process attribute to set pending configs (e.g., #[implements(...)])
                    self.process_attribute(&child);
                }
                SyntaxKind::InstanceDecl => {
                    // BUG #85 FIX: Retrieve pre-registered variable_id from symbol table
                    let inst_var_id = child
                        .children_with_tokens()
                        .filter_map(|elem| elem.into_token())
                        .find(|t| t.kind() == SyntaxKind::Ident)
                        .map(|t| t.text().to_string())
                        .and_then(|iname| self.symbols.variables.get(&iname).copied());

                    if let Some(mut instance) = self.build_instance(&child) {
                        instance.variable_id = inst_var_id;
                        instances.push(instance);
                    }
                }
                _ => {
                    // Any other item (signal, event block, ...) was built in
                    // the first pass, which already consumed its attributes.
                    // The re-processed copies must not reach the next
                    // instance or, after the loop, the next implementation.
                    self.clear_item_attribute_state();
                }
            }
        }
        self.clear_item_attribute_state();

        // Concurrent assertions, formal blocks and covergroups. Assertions
        // written directly in the impl form one formal block with no name
        let mut formal_blocks = Vec::new();
        let mut covergroups = Vec::new();
        let mut impl_properties = Vec::new();
        for item in &verification_nodes {
            match item.kind() {
                SyntaxKind::FormalBlock => formal_blocks.extend(self.build_formal_block(item)),
                SyntaxKind::CovergroupDecl => covergroups.extend(self.build_covergroup(item)),
                _ => match self.build_impl_verification_item(item) {
                    Some(temporal::ImplVerificationItem::Property(property)) => {
                        impl_properties.push(property)
                    }
                    Some(temporal::ImplVerificationItem::Immediate(statement)) => {
                        statements.push(statement)
                    }
                    None => {}
                },
            }
        }
        if !impl_properties.is_empty() {
            let id = self.next_formal_id();
            formal_blocks.push(HirFormalBlock {
                id,
                name: None,
                properties: impl_properties,
            });
        }
        self.exit_temporal_scope();

        trace!(
            "[HIR_IMPL_DEBUG] build_implementation '{}' complete: {} signals, {} constants, {} assignments",
            entity_name, signals.len(), constants.len(), assignments.len()
        );

        // Exit scope
        self.symbols.exit_scope();

        let mut implementation = HirImplementation {
            name: None,
            entity,
            signals,
            variables,
            constants,
            functions,
            event_blocks,
            assignments,
            covergroups,
            formal_blocks,
            instances,
            statements,
        };

        // Infer clock domains for signals based on event block assignments
        self.infer_clock_domains(&mut implementation);

        // Clear the current entity's default power domain (leaving impl scope)
        self.current_default_power_domain = None;

        // BUG #179 FIX: Clear current impl entity name (leaving impl scope)
        self.current_impl_entity_name = None;

        Some(implementation)
    }

    /// Convert generic argument expression based on parameter type
    fn convert_generic_arg_expr(
        &self,
        expr: HirExpression,
        param_type: &HirGenericType,
    ) -> HirExpression {
        match param_type {
            HirGenericType::Type => {
                // For type parameters, convert identifier/generic param to type reference
                match &expr {
                    HirExpression::GenericParam(name) => {
                        // Wrap the type in a Cast expression so the collector can extract it
                        HirExpression::Cast(HirCastExpr {
                            expr: Box::new(HirExpression::Literal(HirLiteral::Integer(0))),
                            target_type: HirType::Custom(name.clone()),
                        })
                    }
                    _ => expr, // Already a proper expression (e.g., from parse_type)
                }
            }
            HirGenericType::Const(_) | HirGenericType::Width => {
                // Const and width parameters stay as expressions
                expr
            }
            _ => expr, // Other parameter types pass through unchanged
        }
    }

    /// BUG #85: Extract generic arguments from a signal type annotation like `FpMul<Fp32Format>`.
    /// Walks: SignalDecl → TypeAnnotation → IdentType/CustomType → ArgList → Arg → expression.
    fn extract_entity_generic_args_from_signal_node(
        &mut self,
        signal_node: &SyntaxNode,
        entity_name: &str,
    ) -> (Vec<HirExpression>, IndexMap<String, HirExpression>) {
        let mut generic_args = Vec::new();
        let mut named_generic_args = IndexMap::new();

        // Get entity generics for type conversion
        let entity_generics = self
            .built_entities
            .get(entity_name)
            .map(|e| e.generics.clone())
            .unwrap_or_default();

        // Navigate: SignalDecl → TypeAnnotation → IdentType/CustomType → ArgList
        let type_annotation = signal_node.first_child_of_kind(SyntaxKind::TypeAnnotation);
        let ident_type_node = type_annotation.as_ref().and_then(|ta| {
            ta.first_child_of_kind(SyntaxKind::IdentType)
                .or_else(|| ta.first_child_of_kind(SyntaxKind::CustomType))
        });
        let arg_list = ident_type_node
            .as_ref()
            .and_then(|it| it.first_child_of_kind(SyntaxKind::ArgList));

        if let Some(arg_list) = arg_list {
            let mut arg_index = 0;
            for arg_node in arg_list.children() {
                if arg_node.kind() == SyntaxKind::NamedArg {
                    let name = arg_node
                        .first_token_of_kind(SyntaxKind::Ident)
                        .map(|t| t.text().to_string());
                    if let Some(name) = name {
                        if let Some(expr_node) = arg_node.children().next() {
                            let expr = if expr_node.kind() == SyntaxKind::TypeAnnotation {
                                let ty = self.extract_hir_type(&expr_node);
                                Some(HirExpression::Cast(HirCastExpr {
                                    expr: Box::new(HirExpression::Literal(HirLiteral::Integer(0))),
                                    target_type: ty,
                                }))
                            } else {
                                self.build_expression(&expr_node)
                            };
                            if let Some(mut e) = expr {
                                if let Some(param) = entity_generics.iter().find(|g| g.name == name)
                                {
                                    e = self.convert_generic_arg_expr(e, &param.param_type);
                                }
                                named_generic_args.insert(name, e);
                            }
                        }
                    }
                } else if arg_node.kind() == SyntaxKind::Arg {
                    if let Some(expr_node) = arg_node.children().next() {
                        let expr = if expr_node.kind() == SyntaxKind::TypeAnnotation {
                            let ty = self.extract_hir_type(&expr_node);
                            Some(HirExpression::Cast(HirCastExpr {
                                expr: Box::new(HirExpression::Literal(HirLiteral::Integer(0))),
                                target_type: ty,
                            }))
                        } else {
                            self.build_expression(&expr_node)
                        };
                        if let Some(mut e) = expr {
                            if arg_index < entity_generics.len() {
                                let param = &entity_generics[arg_index];
                                e = self.convert_generic_arg_expr(e, &param.param_type);
                            }
                            generic_args.push(e);
                        }
                    }
                    arg_index += 1;
                }
            }
        }

        (generic_args, named_generic_args)
    }

    /// BUG #85: Convert entity-typed signals and their field-access assignments into HirInstances.
    ///
    /// Scans assignments for:
    /// - LHS field access (`mul.a = expr`) → input port connections
    /// - RHS field access (`expr = mul.result`) → output port connections (creates intermediate signals)
    fn convert_entity_signals_to_instances(
        &mut self,
        entity_signal_map: &IndexMap<SignalId, EntitySignalInfo>,
        signals: &mut Vec<HirSignal>,
        assignments: &mut Vec<HirAssignment>,
        instances: &mut Vec<HirInstance>,
    ) {
        // For each entity signal, collect connections
        let mut connections_map: IndexMap<SignalId, Vec<HirConnection>> = IndexMap::new();
        for &sig_id in entity_signal_map.keys() {
            connections_map.insert(sig_id, Vec::new());
        }

        // Track which assignments to remove (indices)
        let mut remove_indices = Vec::new();

        // Pass 1: Find LHS field access assignments (input ports)
        for (idx, assignment) in assignments.iter().enumerate() {
            if let HirLValue::FieldAccess {
                ref base,
                ref field,
            } = assignment.lhs
            {
                if let HirLValue::Signal(sig_id) = **base {
                    if entity_signal_map.contains_key(&sig_id) {
                        connections_map
                            .get_mut(&sig_id)
                            .unwrap()
                            .push(HirConnection {
                                port: field.clone(),
                                expr: assignment.rhs.clone(),
                            });
                        remove_indices.push(idx);
                    }
                }
            }
        }

        // Pass 2: Find RHS field access expressions (output ports)
        // We need to create intermediate signals for output ports and replace the
        // FieldAccess expressions in the remaining assignments + signal initial values.
        let mut output_replacements: IndexMap<(SignalId, String), SignalId> = IndexMap::new();

        // Scan remaining assignments for RHS field accesses
        for (idx, assignment) in assignments.iter().enumerate() {
            if remove_indices.contains(&idx) {
                continue;
            }
            self.collect_output_field_accesses(
                &assignment.rhs,
                entity_signal_map,
                &mut output_replacements,
                signals,
                &mut connections_map,
            );
        }

        // Also scan signal initial values for output field accesses
        // Can't push to signals while iterating, so collect separately then append
        let mut init_signals = Vec::new();
        for signal in signals.iter() {
            if let Some(ref init) = signal.initial_value {
                self.collect_output_field_accesses(
                    init,
                    entity_signal_map,
                    &mut output_replacements,
                    &mut init_signals,
                    &mut connections_map,
                );
            }
        }
        // Prepend init_signals so they're registered in MIR signal_map before
        // any signals whose initial_value references them (ordering matters).
        signals.splice(0..0, init_signals);

        // Now rewrite remaining assignment RHS expressions
        for (idx, assignment) in assignments.iter_mut().enumerate() {
            if remove_indices.contains(&idx) {
                continue;
            }
            assignment.rhs = Self::rewrite_entity_field_accesses(
                &assignment.rhs,
                entity_signal_map,
                &output_replacements,
            );
        }

        // Rewrite signal initial values
        for signal in signals.iter_mut() {
            if let Some(ref init) = signal.initial_value {
                let rewritten = Self::rewrite_entity_field_accesses(
                    init,
                    entity_signal_map,
                    &output_replacements,
                );
                signal.initial_value = Some(rewritten);
            }
        }

        // Remove consumed assignments (in reverse order to preserve indices)
        remove_indices.sort();
        for idx in remove_indices.into_iter().rev() {
            assignments.remove(idx);
        }

        // Build HirInstance for each entity signal
        for (sig_id, info) in entity_signal_map.iter() {
            let connections = connections_map.shift_remove(sig_id).unwrap_or_default();
            instances.push(HirInstance {
                // Entity-typed signal instantiation, not legacy `let` syntax
                is_inst: true,
                id: InstanceId(0),
                name: info.name.clone(),
                entity: info.entity_id,
                generic_args: info.generic_args.clone(),
                named_generic_args: info.named_generic_args.clone(),
                connections,
                safety_config: None,
                latency: None,
                variable_id: None,
                comments: vec![],
            });
        }
    }

    /// BUG #85 helper: Collect output field accesses in an expression and register
    /// intermediate signals + connections for them.
    fn collect_output_field_accesses(
        &mut self,
        expr: &HirExpression,
        entity_signal_map: &IndexMap<SignalId, EntitySignalInfo>,
        output_replacements: &mut IndexMap<(SignalId, String), SignalId>,
        new_signals: &mut Vec<HirSignal>,
        connections_map: &mut IndexMap<SignalId, Vec<HirConnection>>,
    ) {
        match expr {
            HirExpression::FieldAccess { base, field } => {
                if let HirExpression::Signal(sig_id) = **base {
                    if let Some(info) = entity_signal_map.get(&sig_id) {
                        let key = (sig_id, field.clone());
                        if !output_replacements.contains_key(&key) {
                            // Find port type from entity definition
                            let port_type = self
                                .built_entities
                                .get(&info.entity_name)
                                .and_then(|e| e.ports.iter().find(|p| p.name == *field))
                                .map(|p| p.port_type.clone())
                                .unwrap_or(HirType::Bit(1));

                            // Create intermediate signal
                            let intermediate_id = self.next_signal_id();
                            let intermediate_name = format!("__{}__{}", info.name, field);
                            self.symbols
                                .signals
                                .insert(intermediate_name.clone(), intermediate_id);
                            self.symbols
                                .signal_types
                                .insert(intermediate_id, port_type.clone());
                            self.symbols.add_to_scope(
                                &intermediate_name,
                                SymbolId::Signal(intermediate_id),
                            );

                            new_signals.push(HirSignal {
                                id: intermediate_id,
                                name: intermediate_name,
                                signal_type: port_type,
                                initial_value: None,
                                clock_domain: None,
                                span: None,
                                memory_config: None,
                                trace_config: None,
                                cdc_config: None,
                                path_exception: None,
                                breakpoint_config: None,
                                power_config: None,
                                safety_config: None,
                                power_domain: None,
                                clock_domain_name: None,
                                comments: vec![],
                            });

                            // Add output connection
                            if let Some(conns) = connections_map.get_mut(&sig_id) {
                                conns.push(HirConnection {
                                    port: field.clone(),
                                    expr: HirExpression::Signal(intermediate_id),
                                });
                            }

                            output_replacements.insert(key, intermediate_id);
                        }
                    }
                }
                // Also recurse into base
                self.collect_output_field_accesses(
                    base,
                    entity_signal_map,
                    output_replacements,
                    new_signals,
                    connections_map,
                );
            }
            HirExpression::Cast(cast) => {
                self.collect_output_field_accesses(
                    &cast.expr,
                    entity_signal_map,
                    output_replacements,
                    new_signals,
                    connections_map,
                );
            }
            HirExpression::Binary(bin) => {
                self.collect_output_field_accesses(
                    &bin.left,
                    entity_signal_map,
                    output_replacements,
                    new_signals,
                    connections_map,
                );
                self.collect_output_field_accesses(
                    &bin.right,
                    entity_signal_map,
                    output_replacements,
                    new_signals,
                    connections_map,
                );
            }
            HirExpression::Unary(un) => {
                self.collect_output_field_accesses(
                    &un.operand,
                    entity_signal_map,
                    output_replacements,
                    new_signals,
                    connections_map,
                );
            }
            HirExpression::Ternary {
                condition,
                true_expr,
                false_expr,
            } => {
                self.collect_output_field_accesses(
                    condition,
                    entity_signal_map,
                    output_replacements,
                    new_signals,
                    connections_map,
                );
                self.collect_output_field_accesses(
                    true_expr,
                    entity_signal_map,
                    output_replacements,
                    new_signals,
                    connections_map,
                );
                self.collect_output_field_accesses(
                    false_expr,
                    entity_signal_map,
                    output_replacements,
                    new_signals,
                    connections_map,
                );
            }
            HirExpression::Index(base_expr, idx_expr) => {
                self.collect_output_field_accesses(
                    base_expr,
                    entity_signal_map,
                    output_replacements,
                    new_signals,
                    connections_map,
                );
                self.collect_output_field_accesses(
                    idx_expr,
                    entity_signal_map,
                    output_replacements,
                    new_signals,
                    connections_map,
                );
            }
            _ => {}
        }
    }

    /// BUG #85 helper: Recursively rewrite entity field access expressions to use intermediate signals.
    fn rewrite_entity_field_accesses(
        expr: &HirExpression,
        entity_signal_map: &IndexMap<SignalId, EntitySignalInfo>,
        output_replacements: &IndexMap<(SignalId, String), SignalId>,
    ) -> HirExpression {
        match expr {
            HirExpression::FieldAccess { base, field } => {
                if let HirExpression::Signal(sig_id) = **base {
                    if entity_signal_map.contains_key(&sig_id) {
                        let key = (sig_id, field.clone());
                        if let Some(&intermediate_id) = output_replacements.get(&key) {
                            return HirExpression::Signal(intermediate_id);
                        }
                    }
                }
                // Recurse into base
                let new_base = Self::rewrite_entity_field_accesses(
                    base,
                    entity_signal_map,
                    output_replacements,
                );
                HirExpression::FieldAccess {
                    base: Box::new(new_base),
                    field: field.clone(),
                }
            }
            HirExpression::Cast(cast) => {
                let new_inner = Self::rewrite_entity_field_accesses(
                    &cast.expr,
                    entity_signal_map,
                    output_replacements,
                );
                HirExpression::Cast(HirCastExpr {
                    expr: Box::new(new_inner),
                    target_type: cast.target_type.clone(),
                })
            }
            HirExpression::Binary(bin) => {
                let new_left = Self::rewrite_entity_field_accesses(
                    &bin.left,
                    entity_signal_map,
                    output_replacements,
                );
                let new_right = Self::rewrite_entity_field_accesses(
                    &bin.right,
                    entity_signal_map,
                    output_replacements,
                );
                HirExpression::Binary(HirBinaryExpr {
                    left: Box::new(new_left),
                    op: bin.op.clone(),
                    right: Box::new(new_right),
                    is_trait_op: bin.is_trait_op,
                    impl_style: ImplStyle::default(),
                })
            }
            HirExpression::Unary(un) => {
                let new_operand = Self::rewrite_entity_field_accesses(
                    &un.operand,
                    entity_signal_map,
                    output_replacements,
                );
                HirExpression::Unary(HirUnaryExpr {
                    op: un.op.clone(),
                    operand: Box::new(new_operand),
                })
            }
            HirExpression::Ternary {
                condition,
                true_expr,
                false_expr,
            } => {
                let new_cond = Self::rewrite_entity_field_accesses(
                    condition,
                    entity_signal_map,
                    output_replacements,
                );
                let new_true = Self::rewrite_entity_field_accesses(
                    true_expr,
                    entity_signal_map,
                    output_replacements,
                );
                let new_false = Self::rewrite_entity_field_accesses(
                    false_expr,
                    entity_signal_map,
                    output_replacements,
                );
                HirExpression::Ternary {
                    condition: Box::new(new_cond),
                    true_expr: Box::new(new_true),
                    false_expr: Box::new(new_false),
                }
            }
            HirExpression::Index(base_expr, idx_expr) => {
                let new_base = Self::rewrite_entity_field_accesses(
                    base_expr,
                    entity_signal_map,
                    output_replacements,
                );
                let new_idx = Self::rewrite_entity_field_accesses(
                    idx_expr,
                    entity_signal_map,
                    output_replacements,
                );
                HirExpression::Index(Box::new(new_base), Box::new(new_idx))
            }
            _ => expr.clone(),
        }
    }

    /// Build instance declaration
    fn build_instance(&mut self, node: &SyntaxNode) -> Option<HirInstance> {
        let id = InstanceId(0); // TODO: Add instance ID generation

        // `inst` form: port map binds inputs only, outputs are read via dot-access.
        // Legacy `let` form: outputs may also be bound in the port map.
        let is_inst_form = node
            .children_with_tokens()
            .filter_map(|element| element.into_token())
            .any(|t| t.kind() == SyntaxKind::InstKw);

        // Get instance name (first identifier after 'let')
        let tokens: Vec<_> = node
            .children_with_tokens()
            .filter_map(|element| element.into_token())
            .collect();

        let name = tokens
            .iter()
            .find(|token| token.kind() == SyntaxKind::Ident)
            .map(|t| t.text().to_string())?;

        // Get entity name (second identifier, after '=')
        let entity_name = tokens
            .iter()
            .filter(|token| token.kind() == SyntaxKind::Ident)
            .nth(1)
            .map(|t| t.text().to_string())?;
        let entity_name = self.entity_name_in_design(entity_name);

        // Look up entity ID. If the entity is unknown, record it: this is tolerated
        // in the first build pass (the entity may come from an import that hasn't
        // been merged yet), but after the final rebuild pass any surviving entry
        // fails the build instead of silently dropping the instance.
        let Some(&entity) = self.symbols.entities.get(&entity_name) else {
            self.unresolved_instances
                .push((name.clone(), entity_name.clone()));
            return None;
        };

        // Get the entity definition's generic parameters (clone to avoid borrow issues)
        let entity_generics = self
            .built_entities
            .get(&entity_name)
            .map(|e| e.generics.clone())
            .unwrap_or_default();

        // Extract generic arguments if present
        let mut generic_args = Vec::new();
        let mut named_generic_args = IndexMap::new();
        if let Some(arg_list) = node.first_child_of_kind(SyntaxKind::ArgList) {
            let mut arg_index = 0;
            for arg_node in arg_list.children() {
                // Handle named arguments: `NAME: value`
                if arg_node.kind() == SyntaxKind::NamedArg {
                    // First token is the name identifier
                    let name = arg_node
                        .first_token_of_kind(SyntaxKind::Ident)
                        .map(|t| t.text().to_string());

                    // Find the expression (after the colon)
                    if let Some(name) = name {
                        if let Some(expr_node) = arg_node.children().next() {
                            // BUG #184 FIX: Use extract_hir_type for proper type resolution
                            let expr = if expr_node.kind() == SyntaxKind::TypeAnnotation {
                                let ty = self.extract_hir_type(&expr_node);
                                Some(HirExpression::Cast(HirCastExpr {
                                    expr: Box::new(HirExpression::Literal(HirLiteral::Integer(0))),
                                    target_type: ty,
                                }))
                            } else {
                                self.build_expression(&expr_node)
                            };

                            if let Some(mut e) = expr {
                                // Look up the parameter by name to get its type
                                if let Some(param) = entity_generics.iter().find(|g| g.name == name)
                                {
                                    e = self.convert_generic_arg_expr(e, &param.param_type);
                                }
                                named_generic_args.insert(name, e);
                            }
                        }
                    }
                }
                // Handle positional arguments (existing logic)
                else if arg_node.kind() == SyntaxKind::Arg {
                    // Find the expression or type inside the Arg node
                    if let Some(expr_node) = arg_node.children().next() {
                        // BUG #184 FIX: Use extract_hir_type for proper type resolution
                        let expr = if expr_node.kind() == SyntaxKind::TypeAnnotation {
                            // For type arguments, build the type and wrap in a Cast expression
                            let ty = self.extract_hir_type(&expr_node);
                            Some(HirExpression::Cast(HirCastExpr {
                                expr: Box::new(HirExpression::Literal(HirLiteral::Integer(0))),
                                target_type: ty,
                            }))
                        } else {
                            self.build_expression(&expr_node)
                        };

                        if let Some(mut e) = expr {
                            // Convert expression to appropriate form based on generic parameter type
                            if arg_index < entity_generics.len() {
                                let param = &entity_generics[arg_index];
                                e = self.convert_generic_arg_expr(e, &param.param_type);
                            }
                            generic_args.push(e);
                        }
                    }
                    arg_index += 1;
                }
            }
        }

        // Build connections
        let mut connections = Vec::new();
        if let Some(conn_list) = node.first_child_of_kind(SyntaxKind::ConnectionList) {
            for conn_node in conn_list.children_of_kind(SyntaxKind::Connection) {
                if let Some(connection) = self.build_connection(&conn_node) {
                    connections.push(connection);
                }
            }
        }

        // Consume any pending safety config from preceding #[implements(...)] attribute
        let safety_config = self.pending_safety_config.take();
        let latency = self.pending_latency.take();

        // `inst` form contract checks (uses the entity's declared port directions):
        //  - outputs must NOT appear in the port map (read them via `name.port`)
        //  - every input must be connected (no silently floating inputs)
        if is_inst_form {
            if let Some(entity_def) = self.built_entities.get(&entity_name) {
                let span = self.make_span(node);
                for conn in &connections {
                    if let Some(port) = entity_def.ports.iter().find(|p| p.name == conn.port) {
                        if matches!(port.direction, HirPortDirection::Output) {
                            self.errors.push(HirError {
                                message: format!(
                                    "output port `{}` cannot be bound in an `inst` port map — read it with `{}.{}` instead",
                                    conn.port, name, conn.port
                                ),
                                span: span.clone(),
                            });
                        }
                    } else {
                        self.errors.push(HirError {
                            message: format!(
                                "entity `{}` has no port named `{}`",
                                entity_name, conn.port
                            ),
                            span: span.clone(),
                        });
                    }
                }
                for port in &entity_def.ports {
                    if matches!(
                        port.direction,
                        HirPortDirection::Input | HirPortDirection::Bidirectional
                    ) && !connections.iter().any(|c| c.port == port.name)
                        // `ncl_req` is only required under a clocked parent,
                        // which MIR lowering checks (an async parent coalesces)
                        && port.name != crate::hir::NCL_REQ_PORT
                        // a primitive model's simulation clock is wired by
                        // the simulator, never by the design
                        && !entity_def
                            .vendor_ip_config
                            .as_ref()
                            .is_some_and(|v| v.sim_clocks.contains(&port.name))
                    {
                        self.errors.push(HirError {
                            message: format!(
                                "input port `{}` of entity `{}` is not connected in `inst {}`",
                                port.name, entity_name, name
                            ),
                            span: span.clone(),
                        });
                    }
                }
            }
        }

        Some(HirInstance {
            is_inst: is_inst_form,
            id,
            name,
            entity,
            generic_args,
            named_generic_args,
            connections,
            safety_config,
            latency,
            variable_id: None,
            comments: Self::collect_leading_comments(node),
        })
    }

    /// Build connection
    fn build_connection(&mut self, node: &SyntaxNode) -> Option<HirConnection> {
        // Get port name (first identifier OR keyword, since keywords can be used as port names)
        let port_name = node
            .first_token_of_kind(SyntaxKind::Ident)
            .or_else(|| {
                // If not an Ident, look for any keyword token
                node.children_with_tokens()
                    .filter_map(|elem| elem.into_token())
                    .find(|t| t.kind().is_keyword())
            })
            .map(|t| t.text().to_string())?;

        // Get the expression (everything after the colon)
        // BUG FIX: The parser may create IdentExpr and IndexExpr as siblings (e.g., op[0] becomes
        // [IdentExpr(op), IndexExpr([0])]). We should prefer IndexExpr/FieldExpr when both exist,
        // as build_expression for IndexExpr will properly combine with the preceding IdentExpr.
        // BUG FIX #CAST-PORT: Also include CastExpr for connections like "mode: mode as AdderMode"
        let expr_children: Vec<_> = node
            .children()
            .filter(|n| {
                matches!(
                    n.kind(),
                    SyntaxKind::LiteralExpr
                        | SyntaxKind::IdentExpr
                        | SyntaxKind::BinaryExpr
                        | SyntaxKind::UnaryExpr
                        | SyntaxKind::FieldExpr
                        | SyntaxKind::IndexExpr
                        | SyntaxKind::CastExpr // BUG FIX #CAST-PORT: Support cast expressions in port connections
                        // TRIAGE #11: a missing kind silently DROPS the
                        // connection (the inst check then reports the port
                        // unconnected). PathExpr covers enum values like
                        // `mode: MultiplierMode::Single`.
                        | SyntaxKind::PathExpr
                        | SyntaxKind::CallExpr
                        | SyntaxKind::ParenExpr
                        | SyntaxKind::IfExpr
                        | SyntaxKind::MatchExpr
                        | SyntaxKind::ConcatExpr
                )
            })
            .collect();

        // BUG FIX #CAST-PORT: Handle the parser pattern where CastExpr is a sibling of IdentExpr
        // For "mode: mode as AdderMode", parser creates [IdentExpr(mode), CastExpr(AdderMode)]
        // where CastExpr only contains the type, not the expression to cast.
        let has_cast = expr_children
            .iter()
            .any(|n| n.kind() == SyntaxKind::CastExpr);
        let has_ident_before_cast = expr_children.len() > 1
            && has_cast
            && expr_children
                .iter()
                .take(expr_children.len().saturating_sub(1))
                .any(|n| {
                    matches!(
                        n.kind(),
                        SyntaxKind::IdentExpr | SyntaxKind::FieldExpr | SyntaxKind::IndexExpr
                    )
                });

        if has_ident_before_cast {
            // Parser bug: CastExpr doesn't contain its expression, it's a sibling
            // Find the expression before the cast and the cast's target type
            let cast_node = expr_children
                .iter()
                .find(|n| n.kind() == SyntaxKind::CastExpr)?;

            // Check if CastExpr has no child expression (only TypeAnnotation)
            let cast_has_expr = cast_node.children().any(|n| {
                matches!(
                    n.kind(),
                    SyntaxKind::IdentExpr
                        | SyntaxKind::LiteralExpr
                        | SyntaxKind::BinaryExpr
                        | SyntaxKind::UnaryExpr
                        | SyntaxKind::FieldExpr
                        | SyntaxKind::IndexExpr
                )
            });

            if !cast_has_expr {
                // CastExpr only has TypeAnnotation - build combined cast expression
                // Find the expression to cast (the sibling before CastExpr)
                let base_expr_node = expr_children
                    .iter()
                    .rfind(|n| n.kind() != SyntaxKind::CastExpr)?;

                let base_expr = self.build_expression(base_expr_node)?;
                let target_type = self.extract_hir_type(cast_node);

                return Some(HirConnection {
                    port: port_name,
                    expr: HirExpression::Cast(HirCastExpr {
                        expr: Box::new(base_expr),
                        target_type,
                    }),
                });
            }
        }

        // A call `f(x)` (optionally with postfix `[i]`, `.f` after it) arrives as
        // sibling nodes [IdentExpr(f), CallExpr((x)), ...]. Picking one node built
        // the bare name `f`, which fails, and dropped the connection (the inst
        // check then reported the port unconnected): build the whole chain.
        if expr_children.len() >= 2
            && expr_children[0].kind() == SyntaxKind::IdentExpr
            && expr_children[1].kind() == SyntaxKind::CallExpr
        {
            let expr = self.build_chained_rhs_expression(&expr_children)?;
            return Some(HirConnection {
                port: port_name,
                expr,
            });
        }

        // Prefer IndexExpr/FieldExpr/CastExpr over IdentExpr when both exist
        // BUG #264 FIX: Use .rev().find() to get the LAST matching node.
        // For chained field access like `config.voltage_loop.kp`, parser creates
        // flat siblings [IdentExpr, FieldExpr("voltage_loop"), FieldExpr("kp")].
        // build_field_expr chains backward through preceding siblings, so the LAST
        // FieldExpr ("kp") correctly builds the full nested chain.
        let expr_node = if expr_children.len() > 1 {
            expr_children
                .iter()
                .rev()
                .find(|n| {
                    matches!(
                        n.kind(),
                        SyntaxKind::IndexExpr
                            | SyntaxKind::FieldExpr
                            | SyntaxKind::BinaryExpr
                            | SyntaxKind::CastExpr
                    )
                })
                .or(expr_children.first())
        } else {
            expr_children.first()
        }?;

        // BUG #277 FIX: Skip wildcard (_) bindings for output ports.
        // build_instance_as_statements() already skips wildcards, but build_instance()
        // (used in entity impl blocks) calls build_connection() which didn't handle them.
        // Without this, `port: _` creates a connection with `_` as an identifier expression,
        // which the MIR treats as constant 0 — corrupting the output port's internal logic.
        // TRIAGE #6: `open` is the documented VHDL-style unconnected marker —
        // same semantics as `_` (connection omitted). It used to build as an
        // identifier expression and lower to constant 0 (`.z(0)` in the SV).
        if expr_node.kind() == SyntaxKind::IdentExpr {
            if let Some(tok) = expr_node.first_token_of_kind(SyntaxKind::Ident) {
                if tok.text() == "_" || tok.text() == "open" {
                    return None;
                }
            }
        }

        let expr = self.build_expression(expr_node)?;

        Some(HirConnection {
            port: port_name,
            expr,
        })
    }

    /// Build signal declaration
    fn build_signal(&mut self, node: &SyntaxNode) -> Option<HirSignal> {
        let id = self.next_signal_id();
        let name = self.extract_name(node)?;

        // TRIAGE #13: a signal-level lifetime (`signal gray_cnt<'clk_a>: T`)
        // is a CLOCK-domain annotation per the language spec (§CDC), not a
        // power domain — it previously emitted (* power_domain *) UPF
        // attributes (wrong semantic category). Power domains come only from
        // #[power(...)]-family attributes and #[power_domain] configs.
        let signal_clock_domain = self.extract_signal_power_domain(node).or_else(|| {
            node.first_child_of_kind(SyntaxKind::TypeAnnotation)
                .and_then(|ty| Self::find_domain_lifetime(&ty))
        });

        // Get type - look for TypeAnnotation first
        let signal_type =
            if let Some(type_node) = node.first_child_of_kind(SyntaxKind::TypeAnnotation) {
                self.extract_hir_type(&type_node)
            } else {
                self.extract_hir_type(node)
            };

        // Build initial value
        let initial_value = self.find_initial_value_expr(node);

        // Register in symbol table
        self.symbols.signals.insert(name.clone(), id);
        self.symbols.signal_types.insert(id, signal_type.clone()); // BUG FIX #5
        self.symbols.add_to_scope(&name, SymbolId::Signal(id));

        // Consume any pending memory config from preceding #[memory(...)] attribute
        let memory_config = self.pending_memory_config.take();

        // Consume any pending trace config from preceding #[trace] attribute
        let trace_config = self.pending_trace_config.take();

        // Consume any pending CDC config from preceding #[cdc] attribute
        let cdc_config = self.pending_cdc_config.take();

        // The timing exception of a preceding #[multicycle], #[false_path]
        // or #[max_delay] attribute
        let path_exception = self
            .pending_path_exception
            .take()
            .map(|(exception, _)| exception);

        // Consume any pending breakpoint config from preceding #[breakpoint] attribute
        let breakpoint_config = self.pending_breakpoint_config.take();

        // Power domain comes ONLY from the entity's default power domain
        // (#[power_domain] config) — never from lifetimes (TRIAGE #13).
        let final_power_domain = self.current_default_power_domain.clone();

        // Consume any pending power config from preceding #[retention], #[isolation], #[pdc], #[level_shift] attributes
        // Merge with signal_power_domain from lifetime parameter
        let mut power_config = self.pending_power_config.take();
        if let Some(ref domain_name) = final_power_domain {
            let config = power_config.get_or_insert_with(Default::default);
            config.domain_name = Some(domain_name.clone());
        }

        // Consume any pending safety config from preceding #[implements(...)] attribute
        let safety_config = self.pending_safety_config.take();

        Some(HirSignal {
            id,
            name,
            signal_type,
            initial_value,
            clock_domain: None, // Will be inferred during clock domain analysis
            span: self.make_span(node),
            memory_config,
            trace_config,
            cdc_config,
            path_exception,
            breakpoint_config,
            power_config,
            safety_config,
            power_domain: final_power_domain,
            clock_domain_name: signal_clock_domain,
            comments: Self::collect_leading_comments(node),
        })
    }

    /// TRIAGE #13/#14: first clock-domain lifetime token within a type
    /// annotation subtree (`clock<'dst>`, `bit[8]<'src>`, `bit<'src>`).
    fn find_domain_lifetime(ty: &SyntaxNode) -> Option<String> {
        ty.descendants_with_tokens()
            .filter_map(|e| e.into_token())
            .find(|t| t.kind() == SyntaxKind::Lifetime)
            .map(|t| t.text().trim_start_matches('\'').to_string())
    }

    /// Build signal declaration as a let statement (for use in trait method inlining)
    ///
    /// Signal declarations inside trait method bodies need to be converted to let statements
    /// for inlining purposes. This allows the signal to be captured in the method body and
    /// properly substituted during inlining.
    ///
    /// E.g., `signal result: fp32;` becomes `let result: fp32 = __uninit__();`
    fn build_signal_as_let(&mut self, node: &SyntaxNode) -> Option<HirLetStatement> {
        let name = self.extract_name(node)?;

        // Get type - look for TypeAnnotation first
        let signal_type =
            if let Some(type_node) = node.first_child_of_kind(SyntaxKind::TypeAnnotation) {
                self.extract_hir_type(&type_node)
            } else {
                self.extract_hir_type(node)
            };

        // Create a variable ID for the let statement
        let id = self.next_variable_id();

        // Register in symbol table so the name can be resolved
        self.symbols.variables.insert(name.clone(), id);
        self.symbols.add_to_scope(&name, SymbolId::Variable(id));

        // Extract the actual initial value expression if present (e.g., `signal x: u64 = expr`).
        // Falls back to zero for bare signal declarations without initializers.
        let init = self.find_initial_value_expr(node);
        // TRIAGE #7: a BARE declaration is a placeholder (its value comes
        // from an entity output); an explicit `= 0` initializer is real.
        let is_placeholder = init.is_none();
        let value = init.unwrap_or_else(|| HirExpression::Literal(HirLiteral::Integer(0)));

        Some(HirLetStatement {
            is_placeholder,
            id,
            name,
            mutable: false, // Signals are not mutable in the traditional sense
            var_type: signal_type,
            value,
        })
    }

    /// Convert an entity instance declaration in a function body to statements
    ///
    /// This handles Bug #184: Entity instances in trait method bodies need to be
    /// captured so they can be hoisted to the calling module during inlining.
    ///
    /// Pattern: `let adder = FpAdd { a: x, b: y, result: out, flags: _ };`
    ///
    /// We convert this to:
    /// 1. A call expression representing the entity instantiation
    /// 2. The call returns the output port value(s)
    ///
    /// The key insight is that entity instances in function bodies are syntactic sugar
    /// for creating an entity instance and connecting its ports. The "result" we want
    /// is whatever signal is connected to the entity's output port.
    fn build_instance_as_statements(&mut self, node: &SyntaxNode) -> Option<Vec<HirStatement>> {
        // TRIAGE #11 / legacy-let removal: `let`-instantiation is a hard
        // error at IMPL level (see compiler.rs). Inside FUNCTION bodies the
        // legacy output-binding form remains supported for now — the trait
        // method plumbing (placeholder → entity-output mapping) depends on
        // it across the behavioral/NCL flows; stdlib fp bodies use it.
        // Follow-up: make fn-body dot-access sound in every flow, then
        // extend the removal here.

        // Get instance name (first identifier after 'let')
        let tokens: Vec<_> = node
            .children_with_tokens()
            .filter_map(|element| element.into_token())
            .collect();

        let instance_name = tokens
            .iter()
            .find(|token| token.kind() == SyntaxKind::Ident)
            .map(|t| t.text().to_string())?;

        // Get entity name (second identifier, after '=')
        let entity_name = tokens
            .iter()
            .filter(|token| token.kind() == SyntaxKind::Ident)
            .nth(1)
            .map(|t| t.text().to_string())?;
        let entity_name = self.entity_name_in_design(entity_name);

        // Build the port connections from the connection list
        // InstanceDecl uses ConnectionList > Connection syntax, not StructLiteral
        // BUG #187 FIX: Track ALL port bindings with proper names for MIR processing
        let mut port_bindings: Vec<(String, HirExpression, bool)> = Vec::new(); // (port_name, expr, is_output)
        let mut output_bindings: Vec<(String, String)> = Vec::new(); // (port_name, signal_name) - for creating assignments

        if let Some(conn_list) = node.first_child_of_kind(SyntaxKind::ConnectionList) {
            for connection in conn_list.children_of_kind(SyntaxKind::Connection) {
                // Get port name (first identifier in the connection)
                let port_name = connection
                    .first_token_of_kind(SyntaxKind::Ident)
                    .map(|t| t.text().to_string());

                // Check if this is a wildcard (_) binding - underscore is an Ident with text "_"
                let is_wildcard = connection.children_with_tokens().any(|e| {
                    matches!(e.as_token(), Some(tok) if tok.kind() == SyntaxKind::Ident && tok.text() == "_")
                });

                // TRIAGE #6: `open` (documented unconnected marker) — the
                // expression side only, so a PORT named `open` still binds.
                let is_open = connection
                    .children()
                    .find(|n| n.kind() == SyntaxKind::IdentExpr)
                    .and_then(|n| n.first_token_of_kind(SyntaxKind::Ident))
                    .is_some_and(|tok| tok.text() == "open");

                if is_wildcard || is_open {
                    // Skip unconnected bindings (output ports we don't care about)
                    continue;
                }

                // Get the expression for this connection.
                // The filter must cover every expression kind a connection value
                // can be — a missing kind silently DROPS the connection (the
                // stdlib Sub impl's `b: ~b` lost its UnaryExpr this way,
                // leaving the subtractor's b input unconnected).
                let conn_children: Vec<_> = connection
                    .children()
                    .filter(|n| {
                        matches!(
                            n.kind(),
                            SyntaxKind::IdentExpr
                                | SyntaxKind::CallExpr
                                | SyntaxKind::LiteralExpr
                                | SyntaxKind::CastExpr
                                | SyntaxKind::BinaryExpr
                                | SyntaxKind::UnaryExpr
                                | SyntaxKind::FieldExpr
                                | SyntaxKind::IndexExpr
                                | SyntaxKind::ParenExpr
                                | SyntaxKind::PathExpr
                                | SyntaxKind::IfExpr
                                | SyntaxKind::MatchExpr
                        )
                    })
                    .collect();
                // Prefer IndexExpr/FieldExpr/BinaryExpr when the parser split
                // `data[3:0]` into sibling [IdentExpr, IndexExpr] nodes.
                let picked = if conn_children.len() > 1 {
                    conn_children
                        .iter()
                        .find(|n| {
                            matches!(
                                n.kind(),
                                SyntaxKind::IndexExpr
                                    | SyntaxKind::FieldExpr
                                    | SyntaxKind::BinaryExpr
                            )
                        })
                        .cloned()
                        .or_else(|| conn_children.first().cloned())
                } else {
                    conn_children.first().cloned()
                };
                if let Some(expr_node) = picked {
                    if let (Some(name), Some(expr)) =
                        (port_name.clone(), self.build_expression(&expr_node))
                    {
                        // Determine if this is an input or output port based on common naming
                        // Output ports are typically: result, out, output, q, data_out, etc.
                        let is_output = name == "result"
                            || name.starts_with("out")
                            || name == "q"
                            || name == "flags";

                        // Add to port bindings with proper port name (not positional)
                        port_bindings.push((name.clone(), expr.clone(), is_output));

                        if is_output {
                            // For output ports, also record the binding for creating assignments
                            if let HirExpression::Variable(var_id) = &expr {
                                // Look up the variable name
                                for (vname, vid) in &self.symbols.variables {
                                    if vid == var_id {
                                        output_bindings.push((name.clone(), vname.clone()));
                                        break;
                                    }
                                }
                            } else if let HirExpression::Cast(cast) = &expr {
                                // Handle cast expressions like `result as fp<IEEE754_32>`
                                if let HirExpression::Variable(var_id) = cast.expr.as_ref() {
                                    for (vname, vid) in &self.symbols.variables {
                                        if vid == var_id {
                                            output_bindings.push((name.clone(), vname.clone()));
                                            break;
                                        }
                                    }
                                }
                            }
                        }
                    }
                }
            }
        }

        // BUG #186 FIX: Extract generic arguments from ArgList for entity instantiation
        // This is critical for monomorphization to work correctly with generic entities
        // like FpAdd<IEEE754_32>. Without this, the collector can't see the const args.
        let mut generic_args: Vec<HirExpression> = Vec::new();

        // Try ArgList first (for Entity<IEEE754_32> syntax)
        if let Some(arg_list) = node.first_child_of_kind(SyntaxKind::ArgList) {
            for arg_node in arg_list.children() {
                // Generic args are wrapped in Arg nodes
                if arg_node.kind() == SyntaxKind::Arg {
                    // Look for the actual expression inside the Arg node
                    // It could be an IdentExpr (for IEEE754_32 constant reference)
                    for inner in arg_node.children() {
                        if let Some(arg_expr) = self.build_expression(&inner) {
                            generic_args.push(arg_expr);
                        }
                    }
                } else if arg_node.kind() != SyntaxKind::Comma {
                    // Try building the expression directly if not wrapped
                    if let Some(arg_expr) = self.build_expression(&arg_node) {
                        generic_args.push(arg_expr);
                    }
                }
            }
        }

        // Create a StructLiteral expression to represent the entity instantiation
        // This is essential for the InstantiationCollector to find and process
        // entity instantiations inside trait method bodies.
        // BUG #187 FIX: Include ALL port bindings with proper port names, not just inputs.
        // The MIR needs to find output port bindings (like "result: result") to create
        // the placeholder_signal_to_entity_output mapping for proper wiring.
        let mut struct_fields = Vec::new();
        for (port_name, expr, _is_output) in &port_bindings {
            struct_fields.push(HirStructFieldInit {
                name: port_name.clone(),
                value: expr.clone(),
            });
        }

        let struct_expr = HirExpression::StructLiteral(HirStructLiteral {
            type_name: entity_name.clone(),
            generic_args,
            fields: struct_fields,
        });

        // Create a let statement that binds the entity instantiation result
        // This represents: let __instance_result = EntityName<...> { fields... }
        let result_var_id = self.next_variable_id();
        let result_name = format!("__{}_result", instance_name);
        self.symbols
            .variables
            .insert(result_name.clone(), result_var_id);
        self.symbols
            .add_to_scope(&result_name, SymbolId::Variable(result_var_id));
        // The instance's own name refers to the same binding, so a later
        // `instance.port` in the body (e.g. the `subtractor.sum` that ends
        // `impl Sub for bit<N>`) resolves to that instance's output. Without
        // this the name fell through to an unknown generic parameter, the
        // body had no result, and the operator was lowered inline while the
        // already-created instance stayed behind as dead logic.
        self.symbols
            .variables
            .insert(instance_name.clone(), result_var_id);
        self.symbols
            .add_to_scope(&instance_name, SymbolId::Variable(result_var_id));

        let inst_stmt = HirStatement::Let(HirLetStatement {
            is_placeholder: false,
            id: result_var_id,
            name: result_name.clone(),
            mutable: false,
            var_type: HirType::Bit(32), // Placeholder type - will be inferred during MIR conversion
            value: struct_expr,
        });

        let mut stmts = vec![inst_stmt];

        // For each output binding, create an assignment from the entity output port to the bound signal
        // This represents: signal_name = __instance_result.port_name
        // BUG #187 FIX: Use field access to reference specific output ports from entity instances.
        // Previously we assigned the whole struct which doesn't work in Verilog codegen.
        for (port_name, signal_name) in &output_bindings {
            if let Some(&signal_var_id) = self.symbols.variables.get(signal_name) {
                // Create assignment: signal = __instance_result.port_name
                // This field access will be resolved during MIR conversion to the actual wire name
                let field_access = HirExpression::FieldAccess {
                    base: Box::new(HirExpression::Variable(result_var_id)),
                    field: port_name.clone(),
                };
                let assignment = HirAssignment {
                    id: self.next_assignment_id(),
                    lhs: HirLValue::Variable(signal_var_id),
                    rhs: field_access,
                    assignment_type: HirAssignmentType::Blocking,
                    comments: vec![],
                };
                stmts.push(HirStatement::Assignment(assignment));
            }
        }

        Some(stmts)
    }

    /// Extract power domain from signal's lifetime parameter
    /// Syntax: signal name<'domain>: type
    fn extract_signal_power_domain(&self, node: &SyntaxNode) -> Option<String> {
        // Look for GenericParamList child containing lifetime
        if let Some(generic_list) = node.first_child_of_kind(SyntaxKind::GenericParamList) {
            // Find lifetime token in the generic param list
            for child in generic_list.children() {
                if child.kind() == SyntaxKind::GenericParam {
                    if let Some(lifetime_token) = child.first_token_of_kind(SyntaxKind::Lifetime) {
                        let domain_name =
                            lifetime_token.text().trim_start_matches('\'').to_string();
                        return Some(domain_name);
                    }
                }
            }
        }
        None
    }

    /// Build variable declaration
    fn build_variable(&mut self, node: &SyntaxNode) -> Option<HirVariable> {
        let id = self.next_variable_id();
        let name = self.extract_name(node)?;
        let var_type = self.extract_hir_type(node);

        // Build initial value
        let initial_value = self.find_initial_value_expr(node);

        // Register in symbol table
        self.symbols.variables.insert(name.clone(), id);
        self.symbols.add_to_scope(&name, SymbolId::Variable(id));

        Some(HirVariable {
            id,
            name,
            var_type,
            explicit_type: Self::node_has_type_annotation(node),
            initial_value,
            span: self.make_span(node),
            comments: Self::collect_leading_comments(node),
        })
    }

    /// Build constant declaration
    fn build_constant(&mut self, node: &SyntaxNode) -> Option<HirConstant> {
        // BUG #179 FIX: Extract name first, then generate ID based on qualified name hash
        let name = self.extract_name(node)?;
        let id = self.next_constant_id(&name);
        let const_type = self.extract_hir_type(node);

        // Constants must have a value
        let value = self.find_initial_value_expr(node)?;

        // Register in symbol table
        self.symbols.constants.insert(name.clone(), id);
        self.symbols.add_to_scope(&name, SymbolId::Constant(id));
        // AUDIT-2 #8: remember the value for compile-time evaluation
        self.constant_value_exprs.insert(id, value.clone());

        Some(HirConstant {
            id,
            name,
            const_type,
            value,
            comments: Self::collect_leading_comments(node),
        })
    }

    /// Build function declaration
    fn build_function(&mut self, node: &SyntaxNode) -> Option<HirFunction> {
        let id = self.next_function_id();

        // Check if this is a const function (has ConstKw token before FnKw)
        let is_const = node
            .children_with_tokens()
            .filter_map(|elem| elem.into_token())
            .any(|t| t.kind() == SyntaxKind::ConstKw);

        // Extract function name
        let name = node
            .children_with_tokens()
            .filter_map(|elem| elem.into_token())
            .find(|t| t.kind() == SyntaxKind::Ident)
            .map(|t| t.text().to_string())?;

        // Extract generic parameters (Phase 1)
        let mut generics = Vec::new();
        if let Some(generic_list) = node.first_child_of_kind(SyntaxKind::GenericParamList) {
            for generic_node in generic_list.children_of_kind(SyntaxKind::GenericParam) {
                if let Some(generic) = self.build_generic_param(&generic_node) {
                    generics.push(generic);
                }
            }
        }

        // Build parameters
        let mut params = Vec::new();
        if let Some(param_list) = node.first_child_of_kind(SyntaxKind::ParameterList) {
            for param_node in param_list.children_of_kind(SyntaxKind::Parameter) {
                if let Some(param) = self.build_parameter(&param_node) {
                    params.push(param);
                }
            }
        }

        // Extract optional return type (BUG FIX #67: Support all type nodes including TupleType)
        // The return type appears as a TypeAnnotation child node AFTER the ParameterList
        // NOTE: The arrow (->) is a token, not a node, so we can't search for it in .children()
        let return_type = node
            .children()
            .skip_while(|n| n.kind() == SyntaxKind::ParameterList)
            .find(|n| n.kind() == SyntaxKind::TypeAnnotation)
            .map(|n| self.extract_hir_type(&n));

        // CRITICAL FIX (Bug #32): Push a new scope for function parameters
        // This ensures parameters don't leak into the outer scope
        self.symbols.enter_scope();

        // Register function parameters in the local scope
        // BEFORE building the function body, so parameter references in the body can be resolved
        for param in &params {
            self.symbols
                .add_to_scope(&param.name, SymbolId::GenericParam(param.name.clone()));
            // BUG FIX #166: Register parameter types for type inference
            // This allows infer_expression_type to resolve GenericParam types correctly
            self.symbols
                .generic_param_types
                .insert(param.name.clone(), param.param_type.clone());
        }

        // Build function body (statements from block)
        // Push FunctionBody context for unified assignment operator
        // Assignments inside functions should be blocking (immediate evaluation)
        self.push_context(BuilderContext::FunctionBody);
        let outer_constants = std::mem::take(&mut self.function_constants);
        let body = if let Some(block) = node.first_child_of_kind(SyntaxKind::BlockStmt) {
            self.build_statements(&block)
        } else {
            Vec::new()
        };
        let constants = std::mem::replace(&mut self.function_constants, outer_constants);
        self.pop_context();

        // Pop the function parameter scope
        self.symbols.exit_scope();

        // BUG FIX #166: Clean up parameter types to avoid leaking into outer scope
        for param in &params {
            self.symbols.generic_param_types.shift_remove(&param.name);
        }

        // Register function in symbol table
        self.symbols.add_to_scope(&name, SymbolId::Function(id));

        // BUG FIX #67: Register function return type for type inference of function calls
        // This allows tuple destructuring to correctly infer element types from function call results
        if let Some(ref ret_type) = return_type {
            trace!(
                "\u{1f527} BUG #67 FIX: Registering return type for function '{}': {:?}",
                name,
                ret_type
            );
            self.symbols
                .function_return_types
                .insert(name.clone(), ret_type.clone());
        }

        // Consume pending pipeline config (from #[pipeline(stages=N)] attribute)
        let pipeline_config = self.pending_pipeline_config.take();

        Some(HirFunction {
            id,
            is_const,
            name,
            generics, // Phase 1: Extracted from AST
            params,
            return_type,
            body,
            constants,
            span: self.make_span(node),
            pipeline_config,
            comments: Self::collect_leading_comments(node),
        })
    }

    /// Build event block
    fn build_event_block(&mut self, node: &SyntaxNode) -> Option<HirEventBlock> {
        trace!("[HIR_EVENT] Building event block");
        let id = self.next_block_id();

        // Build triggers
        let mut triggers = Vec::new();
        if let Some(trigger_list) = node.first_child_of_kind(SyntaxKind::EventTriggerList) {
            for trigger_node in trigger_list.children_of_kind(SyntaxKind::EventTrigger) {
                if let Some(trigger) = self.build_event_trigger(&trigger_node) {
                    trace!("[HIR_EVENT]   Found trigger: {:?}", trigger.edge);
                    triggers.push(trigger);
                }
            }
        }
        trace!("[HIR_EVENT] Built {} triggers", triggers.len());

        // Build statements - push EventBlock context for unified assignment operator
        // Assignments inside on() blocks should be non-blocking (generates <=)
        self.push_context(BuilderContext::EventBlock);
        let mut statements = Vec::new();

        if let Some(block) = node.first_child_of_kind(SyntaxKind::BlockStmt) {
            statements = self.build_statements(&block);
        }
        self.pop_context();
        trace!(
            "[HIR_EVENT] Built {} statements in event block",
            statements.len()
        );

        self.check_reset_branch_level(node, &triggers, &statements);

        Some(HirEventBlock {
            id,
            triggers,
            statements,
            comments: Self::collect_leading_comments(node),
        })
    }

    /// Reject an event block whose reset branch tests the reset at the level
    /// opposite to the one its trigger fires on.
    ///
    /// A reset in a condition reads as its raw level: `if rst_n` holds while
    /// the wire is high, whatever polarity the port declares. A block
    /// triggered by `rst_n.active` on a `reset(active_low)` port therefore
    /// resets under `if !rst_n` (or `if rst_n.active`). Written as
    /// `if rst_n`, the branch would run while the reset is released: the
    /// flop would have no asynchronous reset and load its reset value on
    /// every clock edge out of reset.
    fn check_reset_branch_level(
        &mut self,
        node: &SyntaxNode,
        triggers: &[HirEventTrigger],
        statements: &[HirStatement],
    ) {
        for trigger in triggers {
            let on_active = match trigger.edge {
                HirEdgeType::Active => true,
                HirEdgeType::Inactive => false,
                _ => continue,
            };
            let Some(polarity) = self.reset_polarity_of(&trigger.signal) else {
                continue;
            };
            let active_high = matches!(polarity, HirResetPolarity::ActiveHigh);
            // The level of the wire the trigger fires on
            let trigger_high = active_high == on_active;

            let levels: Vec<bool> = Self::top_level_conditions(statements)
                .into_iter()
                .filter_map(|condition| {
                    Self::reset_level_tested(condition, &trigger.signal, active_high)
                })
                .collect();
            if levels.is_empty() || levels.contains(&trigger_high) {
                continue;
            }

            let name = self.event_signal_name(&trigger.signal);
            let (declared, edge) = (
                if active_high {
                    "active_high"
                } else {
                    "active_low"
                },
                if on_active { "active" } else { "inactive" },
            );
            let (level, written, wanted) = if trigger_high {
                ("high", format!("!{name}"), name.clone())
            } else {
                ("low", name.clone(), format!("!{name}"))
            };
            let span = node
                .first_child_of_kind(SyntaxKind::EventTriggerList)
                .and_then(|list| self.make_span(&list))
                .or_else(|| self.make_span(node));
            self.errors.push(HirError {
                message: format!(
                    "`{name}` is reset({declared}), so `{name}.{edge}` fires while it is {level}, \
                     but the block tests `if {written}`, which holds at the other level: \
                     a reset in a condition reads as its raw level. \
                     Write `if {wanted}` or `if {name}.{edge}`"
                ),
                span,
            });
        }
    }

    /// Declared polarity of a reset port or signal; `None` for other types
    fn reset_polarity_of(&self, signal: &HirEventSignal) -> Option<HirResetPolarity> {
        let ty = match signal {
            HirEventSignal::Port(id) => self.symbols.port_types.get(id),
            HirEventSignal::Signal(id) => self.symbols.signal_types.get(id),
        }?;
        match ty {
            HirType::Reset { polarity, .. } => Some(*polarity),
            _ => None,
        }
    }

    /// Name of a port or signal used as an event trigger
    fn event_signal_name(&self, signal: &HirEventSignal) -> String {
        let scoped = self.symbols.scopes.iter().rev().find_map(|scope| {
            scope
                .iter()
                .find_map(|(name, symbol)| match (symbol, signal) {
                    (SymbolId::Port(a), HirEventSignal::Port(b)) if a == b => Some(name.clone()),
                    (SymbolId::Signal(a), HirEventSignal::Signal(b)) if a == b => {
                        Some(name.clone())
                    }
                    _ => None,
                })
        });
        scoped
            .or_else(|| match signal {
                HirEventSignal::Port(id) => self
                    .symbols
                    .ports
                    .iter()
                    .find(|(_, port)| *port == id)
                    .map(|(name, _)| name.clone()),
                HirEventSignal::Signal(id) => self
                    .symbols
                    .signals
                    .iter()
                    .find(|(_, sig)| *sig == id)
                    .map(|(name, _)| name.clone()),
            })
            .unwrap_or_else(|| "reset".to_string())
    }

    /// Conditions of the `if` statements a block runs unconditionally: its
    /// own statements and those of plain nested blocks
    fn top_level_conditions(statements: &[HirStatement]) -> Vec<&HirExpression> {
        let mut conditions = Vec::new();
        for statement in statements {
            match statement {
                HirStatement::If(if_stmt) => conditions.push(&if_stmt.condition),
                HirStatement::Block(inner) => conditions.extend(Self::top_level_conditions(inner)),
                _ => {}
            }
        }
        conditions
    }

    /// The wire level at which `condition` holds, when it is nothing but a
    /// test of `reset`: `rst` (high), `!rst` (low), `rst == 0`, and
    /// `rst.active` / `rst.inactive` by the declared polarity
    fn reset_level_tested(
        condition: &HirExpression,
        reset: &HirEventSignal,
        active_high: bool,
    ) -> Option<bool> {
        let recurse = |expr: &HirExpression| Self::reset_level_tested(expr, reset, active_high);
        match condition {
            HirExpression::Port(id) => {
                matches!(reset, HirEventSignal::Port(r) if r == id).then_some(true)
            }
            HirExpression::Signal(id) => {
                matches!(reset, HirEventSignal::Signal(r) if r == id).then_some(true)
            }
            HirExpression::Unary(unary)
                if matches!(unary.op, HirUnaryOp::Not | HirUnaryOp::BitwiseNot) =>
            {
                recurse(&unary.operand).map(|high| !high)
            }
            HirExpression::FieldAccess { base, field } => {
                let raw_high = recurse(base)?;
                // `.active` of the bare reset holds at its active level
                match (raw_high, field.as_str()) {
                    (true, "active") => Some(active_high),
                    (true, "inactive") => Some(!active_high),
                    _ => None,
                }
            }
            HirExpression::Binary(binary)
                if matches!(binary.op, HirBinaryOp::Equal | HirBinaryOp::NotEqual) =>
            {
                let literal = |expr: &HirExpression| match expr {
                    HirExpression::Literal(HirLiteral::Integer(0))
                    | HirExpression::Literal(HirLiteral::Boolean(false)) => Some(false),
                    HirExpression::Literal(HirLiteral::Integer(1))
                    | HirExpression::Literal(HirLiteral::Boolean(true)) => Some(true),
                    _ => None,
                };
                let (high, compared) = match (
                    recurse(&binary.left),
                    literal(&binary.right),
                    recurse(&binary.right),
                    literal(&binary.left),
                ) {
                    (Some(high), Some(value), _, _) | (_, _, Some(high), Some(value)) => {
                        (high, value)
                    }
                    _ => return None,
                };
                let equal = matches!(binary.op, HirBinaryOp::Equal);
                Some(high == (compared == equal))
            }
            _ => None,
        }
    }

    /// Build event trigger
    fn build_event_trigger(&mut self, node: &SyntaxNode) -> Option<HirEventTrigger> {
        // Get signal name
        let signal_name = node
            .first_token_of_kind(SyntaxKind::Ident)
            .map(|t| t.text().to_string())?;

        // Look the name up as a port or signal in scope, innermost first, skipping other
        // kinds of symbol (clock domain generics, e.g. 'clk stored as "clk", can shadow a
        // port's name). The flat port table holds the ports of every entity built so far, so
        // it is only a fallback: with `entity A { in clk }` and a top whose `signal clk:
        // clock` feeds an A, the top's `on(clk.rise)` bound to A's port and was dropped.
        let in_scope =
            self.symbols
                .scopes
                .iter()
                .rev()
                .find_map(|scope| match scope.get(&signal_name) {
                    Some(SymbolId::Port(id)) => Some(HirEventSignal::Port(*id)),
                    Some(SymbolId::Signal(id)) => Some(HirEventSignal::Signal(*id)),
                    _ => None,
                });
        let signal = if let Some(signal) = in_scope {
            signal
        } else if let Some(&signal_id) = self.symbols.signals.get(&signal_name) {
            HirEventSignal::Signal(signal_id)
        } else if let Some(&port_id) = self.symbols.ports.get(&signal_name) {
            HirEventSignal::Port(port_id)
        } else {
            // Not found in ports or signals
            return None;
        };

        // Get edge type
        let edge = if let Some(edge_node) = node.first_child_of_kind(SyntaxKind::EdgeType) {
            self.extract_edge_type(&edge_node)
        } else {
            HirEdgeType::Rising // Default
        };

        Some(HirEventTrigger { signal, edge })
    }

    /// Build import (use statement) from syntax node
    fn build_import(&mut self, node: &SyntaxNode) -> Option<HirImport> {
        let id = self.next_import_id();

        // For now, visibility is always private (pub use not yet implemented)
        let visibility = HirVisibility::Private;

        // Build the import path
        let path = self.build_import_path(node)?;

        Some(HirImport {
            id,
            visibility,
            path,
        })
    }

    /// Build import path from use declaration
    fn build_import_path(&mut self, node: &SyntaxNode) -> Option<HirImportPath> {
        let use_path = node.first_child_of_kind(SyntaxKind::UsePath)?;
        Self::use_path_to_hir(&use_path)
    }

    /// One `UsePath` node: `a::b::C`, `a::b::C as D`, `a::b::*` or
    /// `a::b::{C, D as E, f::G}`. The items of a `{...}` list are paths
    /// relative to its prefix.
    fn use_path_to_hir(use_path: &SyntaxNode) -> Option<HirImportPath> {
        let mut segments = Vec::new();
        let mut alias = None;
        let mut saw_as = false;
        let mut glob = false;
        let mut tree = None;
        for element in use_path.children_with_tokens() {
            match element {
                rowan::NodeOrToken::Node(child) => {
                    if child.kind() == SyntaxKind::UseTree {
                        tree = Some(child);
                    }
                }
                rowan::NodeOrToken::Token(token) => {
                    let kind = token.kind();
                    if kind == SyntaxKind::AsKw {
                        saw_as = true;
                    } else if kind == SyntaxKind::Star {
                        glob = true;
                    } else if kind == SyntaxKind::Ident || kind.is_keyword() {
                        // The parser accepts keywords as path segments and
                        // aliases (`skalp::numeric::int`, `{fp32 as f}`)
                        let text = token.text().to_string();
                        if saw_as {
                            alias = Some(text);
                        } else {
                            segments.push(text);
                        }
                    }
                }
            }
        }

        if let Some(tree) = tree {
            let paths: Vec<HirImportPath> = tree
                .children()
                .filter(|c| c.kind() == SyntaxKind::UsePath)
                .filter_map(|c| Self::use_path_to_hir(&c))
                .collect();
            if paths.is_empty() {
                return None;
            }
            return Some(HirImportPath::Nested {
                prefix: segments,
                paths,
            });
        }
        if segments.is_empty() {
            return None;
        }
        if glob {
            return Some(HirImportPath::Glob { segments });
        }
        match alias {
            Some(alias) => Some(HirImportPath::Renamed { segments, alias }),
            None => Some(HirImportPath::Simple { segments }),
        }
    }

    /// Build type alias from syntax node
    /// Type alias: `pub type Name<T> = Type;`
    fn build_type_alias(&mut self, node: &SyntaxNode) -> Option<HirTypeAlias> {
        // Extract name (first Ident after TypeKw)
        let name = self.extract_name(node)?;

        // Extract visibility - check for PubKw token in node or parent
        let visibility = if node.children_with_tokens().any(|child| {
            child
                .as_token()
                .map(|t| t.kind() == SyntaxKind::PubKw)
                .unwrap_or(false)
        }) || node
            .parent()
            .and_then(|p| p.first_token_of_kind(SyntaxKind::PubKw))
            .is_some()
        {
            HirVisibility::Public
        } else {
            HirVisibility::Private
        };

        // Extract generic parameters if present
        let generics =
            if let Some(generic_list) = node.first_child_of_kind(SyntaxKind::GenericParamList) {
                self.parse_generic_params(&generic_list)
            } else {
                Vec::new()
            };

        // Extract target type (the type after '=')
        // Find the TypeExpr or TypeAnnotation child node
        let target_type = node
            .children()
            .find(|child| {
                matches!(
                    child.kind(),
                    SyntaxKind::TypeExpr | SyntaxKind::TypeAnnotation
                )
            })
            .map(|type_node| self.extract_hir_type(&type_node))
            .unwrap_or(HirType::Bit(1)); // Fallback to bit<1> if type not found

        Some(HirTypeAlias {
            name,
            visibility,
            generics,
            target_type,
        })
    }

    /// Build entity alias declaration from syntax node
    /// Example: `pub entity FastSim = DabController::<1000, 1000, 10000>;`
    fn build_entity_alias(&mut self, node: &SyntaxNode) -> Option<HirEntityAlias> {
        // Extract name (first Ident after EntityKw)
        let name = self.extract_name(node)?;

        // Extract visibility - check for PubKw token in node or parent
        let visibility = if node.children_with_tokens().any(|child| {
            child
                .as_token()
                .map(|t| t.kind() == SyntaxKind::PubKw)
                .unwrap_or(false)
        }) || node
            .parent()
            .and_then(|p| p.first_child_of_kind(SyntaxKind::PubKw))
            .is_some()
        {
            HirVisibility::Public
        } else {
            HirVisibility::Private
        };

        // Check for async keyword
        let is_async = node.children_with_tokens().any(|child| {
            child
                .as_token()
                .map(|t| t.kind() == SyntaxKind::AsyncKw)
                .unwrap_or(false)
        });

        // Extract target type and generic args (the entity type after '=')
        let type_node = node.children().find(|child| {
            matches!(
                child.kind(),
                SyntaxKind::TypeExpr | SyntaxKind::TypeAnnotation
            )
        });

        let (target_type, generic_args) = if let Some(type_node) = type_node {
            // Look for CustomType with ArgList inside
            let mut target = HirType::Bit(1);
            let mut args = Vec::new();

            // Find the CustomType node which may have generic args
            if let Some(custom_type) = type_node
                .descendants()
                .find(|n| n.kind() == SyntaxKind::CustomType)
            {
                // Extract the entity name
                if let Some(ident) = custom_type.first_token_of_kind(SyntaxKind::Ident) {
                    target = HirType::Custom(ident.text().to_string());
                }

                // Extract generic arguments
                if let Some(arg_list) = custom_type.first_child_of_kind(SyntaxKind::ArgList) {
                    for arg_node in arg_list.children() {
                        // Each arg may be a direct expression or wrapped in Arg node
                        let expr_node = if arg_node.kind() == SyntaxKind::Arg {
                            arg_node.children().next()
                        } else {
                            Some(arg_node.clone())
                        };

                        if let Some(expr_node) = expr_node {
                            if let Some(expr) = self.build_expression(&expr_node) {
                                args.push(expr);
                            }
                        }
                    }
                }
            } else {
                // No CustomType found, just extract the type directly
                target = self.extract_hir_type(&type_node);
            }

            (target, args)
        } else {
            (HirType::Bit(1), Vec::new())
        };

        // Extract source span
        let span = self.make_span(node);

        Some(HirEntityAlias {
            name,
            visibility,
            is_async,
            target_type,
            generic_args,
            span,
        })
    }

    /// Build distinct type declaration from syntax node
    fn build_distinct_type(&mut self, node: &SyntaxNode) -> Option<HirDistinctType> {
        // Extract name (first Ident after DistinctKw)
        let name = self.extract_name(node)?;

        // Extract visibility - check for PubKw token in node or parent
        let visibility = if node.children_with_tokens().any(|child| {
            child
                .as_token()
                .map(|t| t.kind() == SyntaxKind::PubKw)
                .unwrap_or(false)
        }) || node
            .parent()
            .and_then(|p| p.first_token_of_kind(SyntaxKind::PubKw))
            .is_some()
        {
            HirVisibility::Public
        } else {
            HirVisibility::Private
        };

        // Extract generic parameters if present
        let generics =
            if let Some(generic_list) = node.first_child_of_kind(SyntaxKind::GenericParamList) {
                self.parse_generic_params(&generic_list)
            } else {
                Vec::new()
            };

        // Extract base type (the type after '=')
        // Find the TypeExpr or TypeAnnotation child node
        let base_type = node
            .children()
            .find(|child| {
                matches!(
                    child.kind(),
                    SyntaxKind::TypeExpr | SyntaxKind::TypeAnnotation
                )
            })
            .map(|type_node| self.extract_hir_type(&type_node))
            .unwrap_or(HirType::Bit(1)); // Fallback to bit<1> if type not found

        Some(HirDistinctType {
            name,
            visibility,
            generics,
            base_type,
        })
    }

    /// Build statements from block
    fn build_statements(&mut self, node: &SyntaxNode) -> Vec<HirStatement> {
        // Check recursion depth to prevent infinite loops
        if self.recursion_depth >= MAX_RECURSION_DEPTH {
            self.errors.push(HirError {
                message: format!(
                    "Maximum recursion depth ({}) exceeded while building statements",
                    MAX_RECURSION_DEPTH
                ),
                span: self.make_span(node),
            });
            return Vec::new();
        }

        self.recursion_depth += 1;
        let mut statements = Vec::new();

        for child in node.children() {
            match child.kind() {
                SyntaxKind::AssignmentStmt => {
                    // Determine assignment type from operator
                    let assignment_type = self.determine_assignment_type(&child);
                    trace!("[HIR_COLLECT] Found AssignmentStmt, calling build_assignment");
                    if let Some(assignment) = self.build_assignment(&child, assignment_type) {
                        trace!("[HIR_COLLECT] ✓ build_assignment succeeded, added to statements");
                        statements.push(HirStatement::Assignment(assignment));
                    }
                }
                SyntaxKind::IfStmt => {
                    if let Some(if_stmt) = self.build_if_statement(&child) {
                        statements.push(HirStatement::If(if_stmt));
                    }
                }
                // AUDIT-2 #8: generate-if/match/for inside on() blocks were
                // silently SKIPPED — this walker had no arm for them, so
                // the selected branch's assignments never existed and the
                // undriven-output check fired downstream.
                SyntaxKind::GenerateIfStmt
                | SyntaxKind::GenerateMatchStmt
                | SyntaxKind::GenerateForStmt => {
                    if let Some(stmt) = self.build_statement(&child) {
                        statements.push(stmt);
                    }
                }
                SyntaxKind::ForStmt => {
                    if let Some(for_stmt) = self.build_for_statement(&child) {
                        statements.push(HirStatement::For(for_stmt));
                    }
                }
                SyntaxKind::WhileStmt => {
                    if let Some(while_stmt) = self.build_while_statement(&child) {
                        statements.push(HirStatement::While(while_stmt));
                    }
                }
                SyntaxKind::MatchStmt => {
                    if let Some(match_stmt) = self.build_match_statement(&child) {
                        statements.push(HirStatement::Match(match_stmt));
                    }
                }
                SyntaxKind::FlowStmt => {
                    if let Some(flow_stmt) = self.build_flow_statement(&child) {
                        statements.push(HirStatement::Flow(flow_stmt));
                    }
                }
                _ if Self::is_verification_item(&child)
                    || matches!(
                        child.kind(),
                        SyntaxKind::PropertyStmt | SyntaxKind::SequenceStmt
                    ) =>
                {
                    self.reject_procedural_concurrent_assertion(&child);
                }
                SyntaxKind::AssertStmt => {
                    if let Some(assert_stmt) = self.build_assert_statement(&child) {
                        statements.push(HirStatement::Assert(assert_stmt));
                    }
                }
                SyntaxKind::AssumeMacroStmt => {
                    if let Some(assume_stmt) = self.build_assume_macro_statement(&child) {
                        statements.push(HirStatement::Assume(assume_stmt));
                    }
                }
                SyntaxKind::CoverMacroStmt => {
                    if let Some(cover_stmt) = self.build_cover_macro_statement(&child) {
                        statements.push(HirStatement::Cover(cover_stmt));
                    }
                }
                // A function's `const W: nat = F.total_bits`. It is not
                // registered as a design constant: the body reads it by name
                // (`GenericParam("W")`), like a const generic, and two
                // functions may each have their own `W`.
                SyntaxKind::ConstantDecl if self.is_inside_function_body() => {
                    if let (Some(name), Some(value)) = (
                        self.extract_name(&child),
                        self.find_initial_value_expr(&child),
                    ) {
                        let const_type = self.extract_hir_type(&child);
                        let id = self.next_constant_id(&name);
                        self.function_constants.push(HirConstant {
                            id,
                            name,
                            comments: Self::collect_leading_comments(&child),
                            const_type,
                            value,
                        });
                    }
                }
                SyntaxKind::LetStmt => {
                    // Handle both simple let and tuple destructuring
                    let let_stmts = self.build_let_statements_from_node(&child);
                    statements.extend(let_stmts);
                }
                SyntaxKind::SignalDecl => {
                    // Handle signal declarations inside trait method bodies
                    // Convert them to let statements for inlining purposes
                    // E.g., `signal result: fp32;` becomes `let result: fp32;`
                    if let Some(let_stmt) = self.build_signal_as_let(&child) {
                        statements.push(HirStatement::Let(let_stmt));
                    }
                }
                SyntaxKind::InstanceDecl => {
                    // Handle entity instantiation inside function bodies (e.g., trait method implementations)
                    // This is Bug #184: Entity instances in trait methods need special handling
                    //
                    // For now, we extract the output port connections as assignments.
                    // The entity instance itself needs to be hoisted to the calling module.
                    //
                    // Pattern: `let adder = FpAdd { a: x, b: y, result: out, flags: _ };`
                    // We need to track that `out` is driven by `FpAdd.result`
                    if let Some(instance_stmts) = self.build_instance_as_statements(&child) {
                        for stmt in instance_stmts {
                            statements.push(stmt);
                        }
                    }
                    // Note: If instance_stmts is None, the InstanceDecl couldn't be processed
                    // This is typically handled by the entity instance mechanism in MIR
                }
                SyntaxKind::BlockStmt => {
                    let block_stmts = self.build_statements(&child);
                    statements.push(HirStatement::Block(block_stmts));
                }
                SyntaxKind::ExprStmt => {
                    // Expression statement (for implicit returns in functions)
                    if let Some(stmt) = self.build_statement(&child) {
                        statements.push(stmt);
                    }
                }
                SyntaxKind::ReturnStmt => {
                    // Return statement
                    if let Some(stmt) = self.build_statement(&child) {
                        statements.push(stmt);
                    }
                }
                SyntaxKind::Attribute => {
                    // Process attribute and set pending_mux_style for next statement
                    self.process_attribute(&child);
                }
                // BUG #212 FIX: Handle expression children in blocks
                // These are the final result expressions in block statements
                // e.g., `{ let x = 1; x + 1 }` - the `x + 1` is a CastExpr/BinaryExpr/etc.
                SyntaxKind::LiteralExpr
                | SyntaxKind::IdentExpr
                | SyntaxKind::BinaryExpr
                | SyntaxKind::UnaryExpr
                | SyntaxKind::CallExpr
                | SyntaxKind::FieldExpr
                | SyntaxKind::IndexExpr
                | SyntaxKind::PathExpr
                | SyntaxKind::ParenExpr
                | SyntaxKind::IfExpr
                | SyntaxKind::MatchExpr
                | SyntaxKind::CastExpr
                | SyntaxKind::TupleExpr
                | SyntaxKind::StructLiteral
                | SyntaxKind::ArrayLiteral
                | SyntaxKind::ConcatExpr
                | SyntaxKind::SizedCastExpr
                | SyntaxKind::TernaryExpr => {
                    if let Some(expr) = self.build_expression(&child) {
                        statements.push(HirStatement::Expression(expr));
                    }
                }
                _ => {}
            }
        }

        self.recursion_depth -= 1;
        statements
    }

    /// Build single statement
    fn build_statement(&mut self, node: &SyntaxNode) -> Option<HirStatement> {
        // Check recursion depth to prevent infinite loops
        if self.recursion_depth >= MAX_RECURSION_DEPTH {
            self.errors.push(HirError {
                message: format!(
                    "Maximum recursion depth ({}) exceeded while building statement",
                    MAX_RECURSION_DEPTH
                ),
                span: self.make_span(node),
            });
            return None;
        }

        self.recursion_depth += 1;
        let result = match node.kind() {
            SyntaxKind::Attribute => {
                // Process attribute and set pending_mux_style
                self.process_attribute(node);
                // Attributes themselves don't produce statements
                None
            }
            SyntaxKind::AssignmentStmt => {
                let assignment_type = self.determine_assignment_type(node);
                self.build_assignment(node, assignment_type)
                    .map(HirStatement::Assignment)
            }
            SyntaxKind::IfStmt => self.build_if_statement(node).map(HirStatement::If),
            SyntaxKind::ForStmt => self.build_for_statement(node).map(HirStatement::For),
            SyntaxKind::WhileStmt => self.build_while_statement(node).map(HirStatement::While),
            SyntaxKind::MatchStmt => self.build_match_statement(node).map(HirStatement::Match),
            SyntaxKind::FlowStmt => self.build_flow_statement(node).map(HirStatement::Flow),
            _ if Self::is_verification_item(node)
                || matches!(
                    node.kind(),
                    SyntaxKind::PropertyStmt | SyntaxKind::SequenceStmt
                ) =>
            {
                self.reject_procedural_concurrent_assertion(node);
                None
            }
            SyntaxKind::AssertStmt => self.build_assert_statement(node).map(HirStatement::Assert),
            SyntaxKind::AssumeMacroStmt => self
                .build_assume_macro_statement(node)
                .map(HirStatement::Assume),
            SyntaxKind::CoverMacroStmt => self
                .build_cover_macro_statement(node)
                .map(HirStatement::Cover),
            SyntaxKind::LetStmt => {
                // Handle both simple let and tuple destructuring
                let let_stmts = self.build_let_statements_from_node(node);
                if let_stmts.is_empty() {
                    None
                } else if let_stmts.len() == 1 {
                    Some(let_stmts.into_iter().next().unwrap())
                } else {
                    // Tuple destructuring generates multiple statements - wrap in block
                    Some(HirStatement::Block(let_stmts))
                }
            }
            SyntaxKind::ReturnStmt => {
                // Return statement: return [expr]
                // BUG #171 FIX: Handle case where parser creates sibling nodes for cast expressions
                // Example: "return (a_fp * b_fp) as bit[32]" creates:
                //   ReturnStmt
                //     ParenExpr
                //     CastExpr (contains only TypeAnnotation, not the expression)
                // We need to combine these into Cast(ParenExpr, Type)

                let children: Vec<_> = node.children().collect();

                // Check for sibling expression + CastExpr pattern
                let has_cast = children.iter().any(|n| n.kind() == SyntaxKind::CastExpr);
                let non_cast_expr = children.iter().find(|n| {
                    matches!(
                        n.kind(),
                        SyntaxKind::LiteralExpr
                            | SyntaxKind::IdentExpr
                            | SyntaxKind::BinaryExpr
                            | SyntaxKind::UnaryExpr
                            | SyntaxKind::FieldExpr
                            | SyntaxKind::IndexExpr
                            | SyntaxKind::PathExpr
                            | SyntaxKind::ParenExpr
                            | SyntaxKind::IfExpr
                            | SyntaxKind::MatchExpr
                            | SyntaxKind::CallExpr
                            | SyntaxKind::ArrayLiteral
                            | SyntaxKind::TupleExpr
                            | SyntaxKind::ConcatExpr
                            | SyntaxKind::StructLiteral
                            | SyntaxKind::WithIntentExpr
                    )
                });

                let expr = if let (true, Some(expr_node)) = (has_cast, non_cast_expr) {
                    // Try building the CastExpr directly first
                    let cast_node = children.iter().find(|n| n.kind() == SyntaxKind::CastExpr);
                    if let Some(cast) = cast_node {
                        if let Some(built_cast) = self.build_expression(cast) {
                            // CastExpr was self-contained, use it directly
                            Some(built_cast)
                        } else {
                            // CastExpr doesn't contain its expression - combine with sibling
                            // Use build_cast_from_parts to combine expression + cast
                            self.build_cast_from_parts(expr_node, cast)
                        }
                    } else {
                        // No cast node found (shouldn't happen given has_cast check)
                        self.build_expression(expr_node)
                    }
                } else {
                    // No sibling cast pattern - use standard logic
                    // Find the last expression child (in case there are multiple)
                    children
                        .iter()
                        .rev() // IMPORTANT: Reverse to get the last match, not the first
                        .find(|n| {
                            matches!(
                                n.kind(),
                                SyntaxKind::LiteralExpr
                                    | SyntaxKind::IdentExpr
                                    | SyntaxKind::BinaryExpr
                                    | SyntaxKind::UnaryExpr
                                    | SyntaxKind::FieldExpr
                                    | SyntaxKind::IndexExpr
                                    | SyntaxKind::PathExpr
                                    | SyntaxKind::ParenExpr
                                    | SyntaxKind::IfExpr
                                    | SyntaxKind::MatchExpr
                                    | SyntaxKind::CallExpr
                                    | SyntaxKind::ArrayLiteral
                                    | SyntaxKind::TupleExpr
                                    | SyntaxKind::ConcatExpr
                                    | SyntaxKind::CastExpr
                                    | SyntaxKind::StructLiteral
                                    | SyntaxKind::WithIntentExpr
                            )
                        })
                        .and_then(|n| self.build_expression(n))
                };

                Some(HirStatement::Return(expr))
            }
            SyntaxKind::ExprStmt => {
                // Expression statement (implicit return at end of function)
                // Check for function call pattern: IdentExpr followed by CallExpr
                let children: Vec<_> = node.children().collect();

                // Look for IdentExpr + CallExpr pattern (postfix function call)
                for i in 0..children.len().saturating_sub(1) {
                    if children[i].kind() == SyntaxKind::IdentExpr
                        && children[i + 1].kind() == SyntaxKind::CallExpr
                    {
                        // This is a function call - get function name from IdentExpr
                        if let Some(func_name) = children[i]
                            .first_token_of_kind(SyntaxKind::Ident)
                            .map(|t| t.text().to_string())
                        {
                            // Parse arguments from CallExpr
                            // Note: Parser may create intermediate nodes (e.g., IdentExpr) that are
                            // part of larger expressions (e.g., BinaryExpr). We need to identify
                            // the top-level argument expressions.
                            let call_children: Vec<_> = children[i + 1].children().collect();

                            let mut args = Vec::new();
                            let mut skip_next = false;

                            for (idx, arg_child) in call_children.iter().enumerate() {
                                if skip_next {
                                    skip_next = false;
                                    continue;
                                }

                                // Check for nested function call: IdentExpr followed by CallExpr
                                if arg_child.kind() == SyntaxKind::IdentExpr
                                    && idx + 1 < call_children.len()
                                {
                                    let next_kind = call_children[idx + 1].kind();

                                    if next_kind == SyntaxKind::CallExpr {
                                        // This is a nested function call
                                        if let Some(nested_func_name) = arg_child
                                            .first_token_of_kind(SyntaxKind::Ident)
                                            .map(|t| t.text().to_string())
                                        {
                                            // Parse arguments from the nested CallExpr
                                            let mut nested_args = Vec::new();
                                            for nested_arg_child in
                                                call_children[idx + 1].children()
                                            {
                                                if let Some(nested_arg_expr) =
                                                    self.build_expression(&nested_arg_child)
                                                {
                                                    nested_args.push(nested_arg_expr);
                                                }
                                            }

                                            let nested_call = HirExpression::Call(HirCallExpr {
                                                function: nested_func_name,
                                                type_args: Vec::new(), // TODO Phase 1: Parse from AST
                                                named_type_args: IndexMap::new(),
                                                args: nested_args,
                                                impl_style: ImplStyle::default(),
                                            });
                                            args.push(nested_call);
                                            skip_next = true; // Skip the CallExpr in next iteration
                                            continue;
                                        }
                                    } else if matches!(
                                        next_kind,
                                        SyntaxKind::BinaryExpr | SyntaxKind::UnaryExpr
                                    ) {
                                        // IdentExpr is part of a binary/unary expression
                                        continue;
                                    }
                                }

                                if let Some(arg_expr) = self.build_expression(arg_child) {
                                    args.push(arg_expr);
                                }
                            }
                            let call_expr = HirExpression::Call(HirCallExpr {
                                function: func_name,
                                type_args: Vec::new(), // TODO Phase 1: Parse from AST
                                named_type_args: IndexMap::new(),
                                args,
                                impl_style: ImplStyle::default(),
                            });
                            return Some(HirStatement::Expression(call_expr));
                        }
                    }
                }

                // Fall back to original logic if no function call pattern found
                // Search children in reverse to prioritize complex expressions like BinaryExpr
                // over simple ones like IdentExpr (which may not be in scope yet)
                let expr_node = children.into_iter().rev().find(|n| {
                    matches!(
                        n.kind(),
                        SyntaxKind::BinaryExpr
                            | SyntaxKind::UnaryExpr
                            | SyntaxKind::CallExpr
                            | SyntaxKind::IfExpr
                            | SyntaxKind::MatchExpr
                            | SyntaxKind::FieldExpr
                            | SyntaxKind::IndexExpr
                            | SyntaxKind::ParenExpr
                            | SyntaxKind::ArrayLiteral
                            | SyntaxKind::PathExpr
                            | SyntaxKind::LiteralExpr
                            | SyntaxKind::IdentExpr
                            | SyntaxKind::TupleExpr // Bug #85 fix: Support tuple expressions for implicit returns
                            | SyntaxKind::CastExpr // BUG #212 fix: Support cast expressions
                            | SyntaxKind::ConcatExpr // BUG #212 fix: Support concat expressions
                            | SyntaxKind::TernaryExpr // BUG #212 fix: Support ternary expressions
                            | SyntaxKind::StructLiteral // BUG #212 fix: Support struct literals
                    )
                })?;
                let expr = self.build_expression(&expr_node)?;
                self.check_discarded_comparison(&expr, &expr_node);
                Some(HirStatement::Expression(expr))
            }
            SyntaxKind::BlockStmt => {
                let block_stmts = self.build_statements(node);
                Some(HirStatement::Block(block_stmts))
            }
            SyntaxKind::GenerateForStmt => {
                // Generate for statement - elaborates by default, preserves with #[preserve_generate]
                self.build_generate_for_statement(node)
            }
            SyntaxKind::GenerateIfStmt => {
                // Generate if statement - evaluates condition at compile time by default
                self.build_generate_if_statement(node)
            }
            SyntaxKind::GenerateMatchStmt => {
                // Generate match statement - evaluates at compile time by default
                self.build_generate_match_statement(node)
            }
            SyntaxKind::BarrierStmt => {
                // NCL barrier statement - marks pipeline stage boundary
                let stage_id = self.next_barrier_stage_id;
                self.next_barrier_stage_id += 1;
                Some(HirStatement::Barrier(crate::hir::HirBarrier {
                    stage_id,
                    span: self.make_span(node),
                }))
            }
            _ => None,
        };
        self.recursion_depth -= 1;
        result
    }

    /// Build assignment
    fn build_assignment(
        &mut self,
        node: &SyntaxNode,
        assignment_type: HirAssignmentType,
    ) -> Option<HirAssignment> {
        let id = self.next_assignment_id();

        // Get LHS and RHS expressions
        let exprs: Vec<_> = node
            .children()
            .filter(|n| {
                matches!(
                    n.kind(),
                    SyntaxKind::LiteralExpr
                        | SyntaxKind::IdentExpr
                        | SyntaxKind::BinaryExpr
                        | SyntaxKind::UnaryExpr
                        | SyntaxKind::FieldExpr
                        | SyntaxKind::IndexExpr
                        | SyntaxKind::PathExpr
                        | SyntaxKind::ParenExpr
                        | SyntaxKind::IfExpr
                        | SyntaxKind::MatchExpr
                        | SyntaxKind::CallExpr
                        | SyntaxKind::ArrayLiteral
                        | SyntaxKind::TupleExpr // CRITICAL FIX: Support tuple literal assignments
                        | SyntaxKind::CastExpr // BUG FIX: Support cast expressions in assignments (e.g., y = x as fp32)
                        | SyntaxKind::ConcatExpr // BUG FIX: Support concat expressions in assignments (e.g., result = {high, low})
                        | SyntaxKind::ReplicateExpr | SyntaxKind::SizedCastExpr // BUG #182 FIX: Support replication expressions in assignments (e.g., result = {8{1'b1}})
                        | SyntaxKind::TernaryExpr // BUG #180 FIX: Support ternary expressions in assignments (e.g., result = cond ? a : b)
                        | SyntaxKind::StructLiteral // BUG FIX: Support struct literal assignments (e.g., faults = FaultFlags { ov: x, ... })
                        | SyntaxKind::WithIntentExpr // `q = match ... with intent::x` — the intent suffix wraps the RHS; without this the whole assignment was silently dropped
                )
            })
            .collect();

        if exprs.len() < 2 {
            return None;
        }

        // Handle array indexing/slicing: memory[index] <= value or state[3:1] <= value
        // Parser splits this into: IdentExpr("memory"), IndexExpr("[index]"), IdentExpr("value")
        // Also handle field access: pos.x <= value
        // Parser splits this into: IdentExpr("pos"), FieldExpr(".x"), IdentExpr("value")

        // Track where RHS starts (will be updated by LHS parsing)
        let mut rhs_start_idx = 1;

        let lhs = if exprs.len() >= 3 && exprs[1].kind() == SyntaxKind::IndexExpr {
            // Combine base and index/range to form indexed lvalue
            rhs_start_idx = 2; // RHS starts after IndexExpr

            let base = self.build_lvalue(&exprs[0])?;
            let index_node = &exprs[1];

            // Check if it's a range (has colon token) or single index
            let has_colon = index_node.children_with_tokens().any(|element| {
                element
                    .as_token()
                    .is_some_and(|t| t.kind() == SyntaxKind::Colon)
            });

            if has_colon {
                // Range indexing: signal[high:low]
                let index_exprs: Vec<_> = index_node
                    .children()
                    .filter(|n| {
                        matches!(
                            n.kind(),
                            SyntaxKind::IdentExpr
                                | SyntaxKind::LiteralExpr
                                | SyntaxKind::BinaryExpr
                        )
                    })
                    .collect();

                if index_exprs.len() >= 2 {
                    let high_expr = self.build_expression(&index_exprs[0])?;
                    let low_expr = self.build_expression(&index_exprs[1])?;
                    HirLValue::Range(Box::new(base), high_expr, low_expr)
                } else {
                    return None;
                }
            } else {
                // Single index: signal[index]
                // Handles both complex indices (mem[wr_ptr % DEPTH] — sibling
                // BinaryExpr) and nested indexed indices (mem[ptr[3:0]] —
                // sibling IdentExpr + IndexExpr) via build_index_operand.
                let index_children: Vec<SyntaxNode> = index_node.children().collect();
                let index_expr = self.build_index_operand(&index_children)?;

                HirLValue::Index(Box::new(base), index_expr)
            }
        } else if exprs.len() >= 3 && exprs[1].kind() == SyntaxKind::FieldExpr {
            // Field access on LHS: pos.x <= value or nested: out_vertex.position.x <= value
            // Parser creates: [IdentExpr(base), FieldExpr(.field1), FieldExpr(.field2), ..., RHS]
            // We need to build nested FieldAccess LValues

            // Start with the base
            let mut current_lval = self.build_lvalue(&exprs[0])?;

            // Build nested field access for each FieldExpr until we hit the RHS
            for (i, expr) in exprs.iter().enumerate().skip(1) {
                if expr.kind() != SyntaxKind::FieldExpr {
                    // We've hit the RHS, stop building LHS
                    rhs_start_idx = i;
                    break;
                }

                // Extract the field name from this FieldExpr (identifier or numeric literal for tuples)
                let field_name = expr
                    .children_with_tokens()
                    .filter_map(|e| e.into_token())
                    .filter(|t| {
                        t.kind() == SyntaxKind::Ident
                            || t.kind() == SyntaxKind::IntLiteral
                            || t.kind().is_keyword()
                    })
                    .last()
                    .map(|t| t.text().to_string())?;

                // Build nested FieldAccess
                current_lval = HirLValue::FieldAccess {
                    base: Box::new(current_lval),
                    field: field_name,
                };

                rhs_start_idx = i + 1; // RHS starts after this FieldExpr (will be updated if we find more)
            }

            current_lval
        } else {
            self.build_lvalue(&exprs[0])?
        };

        // Handle RHS - if there are multiple expressions, we need to combine them
        trace!(
            "[BUILD_ASSIGNMENT_DEBUG] rhs_start_idx={}, exprs.len()={}",
            rhs_start_idx,
            exprs.len()
        );
        for (idx, expr) in exprs.iter().enumerate() {
            trace!(
                "[BUILD_ASSIGNMENT_DEBUG]   exprs[{}]: {:?}",
                idx,
                expr.kind()
            );
        }

        let rhs = if rhs_start_idx >= exprs.len() {
            return None;
        } else if rhs_start_idx == exprs.len() - 1 {
            // Simple case: single RHS expression
            self.build_expression(&exprs[rhs_start_idx])?
        } else if exprs.len() == 3 && rhs_start_idx == 1 {
            // Special case for old 3-expression patterns (not nested field access)
            // This preserves existing behavior for simple cases
            let second_expr = &exprs[1];
            let third_expr = &exprs[2];

            // Check if this is an indexed assignment (base[index] <= value)
            // In this case, exprs[1] is the IndexExpr which we already consumed in LHS
            if second_expr.kind() == SyntaxKind::IndexExpr {
                // The RHS is exprs[2]
                self.build_expression(&exprs[2])?
            } else if second_expr.kind() == SyntaxKind::FieldExpr {
                // Check if this is a field access on LHS (pos.x <= value)
                // In this case, exprs[1] is the FieldExpr which we already consumed in LHS
                // The RHS is exprs[2]
                self.build_expression(&exprs[2])?
            } else if third_expr.kind() == SyntaxKind::FieldExpr {
                // Case: LHS op BASE_EXPR FIELD_EXPR
                // This happens with field access like "dst_addr <= header.dst"
                // EXPR1 is the base (header), EXPR2 is the field access (.dst)
                self.build_field_access_from_parts(&exprs[1], &exprs[2])?
            } else if third_expr.kind() == SyntaxKind::BinaryExpr {
                // Case: LHS op EXPR1 BINARYEXPR
                // This happens when we have something like "counter <= counter + 1"
                // We need to combine EXPR1 and BINARYEXPR
                //
                // BUG FIX #148: However, if EXPR1 is also a BinaryExpr (chained expression),
                // and EXPR2 (the third_expr) does NOT start with an operator, then EXPR2 is
                // a stray duplicate from the parser's flat structure and should be ignored.
                // Example: "result = a != 0 && b != 0 && c != 0" creates:
                //   exprs[1] = BinaryExpr(a!=0&&b!=0&&c!=0) - complete chained expression
                //   exprs[2] = BinaryExpr(c!=0) - stray duplicate (starts with IdentExpr 'c')
                // We should ONLY use exprs[1] in this case.
                let first_elem = third_expr.children_with_tokens().find(|e| match e {
                    rowan::NodeOrToken::Token(t) => !t.kind().is_trivia(),
                    _ => true,
                });
                let third_starts_with_operator = first_elem
                    .as_ref()
                    .map(|elem| match elem {
                        rowan::NodeOrToken::Token(t) => t.kind().is_operator(),
                        _ => false,
                    })
                    .unwrap_or(false);

                if second_expr.kind() == SyntaxKind::BinaryExpr && third_starts_with_operator {
                    // BUG FIX #148: EXPR1 is a BinaryExpr, and EXPR2 starts with an operator.
                    // This means EXPR2 is a continuation sibling that build_binary_expr will
                    // automatically chain when processing EXPR1. We should NOT combine again
                    // in build_assignment, or we'll duplicate the last operand.
                    // Example: "result = a != 0 && b != 0 && c != 0" with parser structure:
                    //   exprs[1] = BinaryExpr(a!=0...) containing chaining siblings
                    //   exprs[2] = BinaryExpr(&&c!=0) - starts with operator
                    // build_binary_expr on exprs[1] will incorporate exprs[2] via sibling chaining.
                    self.build_expression(&exprs[1])?
                } else if second_expr.kind() == SyntaxKind::BinaryExpr
                    && !third_starts_with_operator
                {
                    // EXPR1 is already a complete BinaryExpr, and EXPR2 doesn't start with
                    // an operator (so it's a stray duplicate). Just use EXPR1.
                    self.build_expression(&exprs[1])?
                } else {
                    // Normal case: combine EXPR1 (non-BinaryExpr like IdentExpr) with the continuation EXPR2
                    // Example: "counter <= counter + 1" where exprs[1] = IdentExpr(counter)
                    let first_expr = self.build_expression(&exprs[1])?;
                    let binary_expr = &exprs[2];

                    // The binary expr should have the operator and second operand
                    // We need to create a new binary expression with first_expr as left operand
                    self.combine_expressions_with_binary(first_expr, binary_expr)?
                }
            } else if third_expr.kind() == SyntaxKind::IndexExpr {
                // Case: LHS op BASE_EXPR INDEX_EXPR
                // This happens with range/index access like "decode_opcode <= fetch_instruction[15:12]"
                // EXPR1 is the base (fetch_instruction), EXPR2 is the index expression ([15:12])
                self.build_index_access_from_parts(&exprs[1], &exprs[2])?
            } else if third_expr.kind() == SyntaxKind::CastExpr {
                // BUG #127 FIX: Case: LHS = EXPR CAST_EXPR
                // This happens with cast expressions like "direct_result = ((a as fp32) / c as fp32) as bit[32]"
                // The parser splits EXPR and the trailing "as Type" into separate nodes
                // EXPR1 is the base expression, EXPR2 is the cast (just the "as Type" part)
                // We need to combine them into a proper Cast expression
                self.build_cast_from_parts(&exprs[1], &exprs[2])?
            } else {
                // Fallback to last expression
                self.build_expression(exprs.last().unwrap())?
            }
        } else {
            // For 4+ expressions, we have a chain like: LHS = BASE FIELD BINARY or LHS = BASE INDEX FIELD BINARY
            // Build the RHS by chaining the expressions left-to-right
            self.build_chained_rhs_expression(&exprs[rhs_start_idx..])?
        };

        Some(HirAssignment {
            id,
            lhs,
            assignment_type,
            rhs,
            comments: vec![],
        })
    }

    /// Combine a left expression with a binary expression node
    fn combine_expressions_with_binary(
        &mut self,
        left_expr: HirExpression,
        binary_node: &SyntaxNode,
    ) -> Option<HirExpression> {
        // Get the operator and right operand from the binary node
        let binary_children: Vec<_> = binary_node
            .children()
            .filter(|n| {
                matches!(
                    n.kind(),
                    SyntaxKind::LiteralExpr
                        | SyntaxKind::IdentExpr
                        | SyntaxKind::BinaryExpr
                        | SyntaxKind::UnaryExpr
                        | SyntaxKind::FieldExpr
                        | SyntaxKind::IndexExpr
                        | SyntaxKind::PathExpr
                        | SyntaxKind::ParenExpr
                        | SyntaxKind::CallExpr
                        | SyntaxKind::ArrayLiteral
                )
            })
            .collect();

        if binary_children.is_empty() {
            return None;
        }

        // The binary node may contain multiple expression children if the right operand has postfix operations
        // For example: "a.x + b.x" parses as BinaryExpr containing [b (IdentExpr), .x (FieldExpr)]
        // We need to chain these into a single right operand: b.x
        let right_expr = if binary_children.len() == 1 {
            self.build_expression(&binary_children[0])?
        } else {
            // Chain the expressions
            self.build_chained_rhs_expression(&binary_children)?
        };

        // Get the operator token from the binary node
        let op_token = binary_node
            .children_with_tokens()
            .filter_map(|elem| elem.into_token())
            .find(|t| t.kind().is_operator())?;

        let op = self.token_to_binary_op(op_token.kind())?;

        Some(HirExpression::Binary(HirBinaryExpr {
            left: Box::new(left_expr),
            op,
            right: Box::new(right_expr),
            is_trait_op: false, // Set during type resolution/monomorphization
            impl_style: ImplStyle::default(),
        }))
    }

    /// Build chained RHS expression from multiple sibling nodes
    /// Parser creates flat structure: BASE FIELD BINARY etc
    /// We need to chain them: (BASE.FIELD) + ...
    fn build_chained_rhs_expression(&mut self, rhs_exprs: &[SyntaxNode]) -> Option<HirExpression> {
        if rhs_exprs.is_empty() {
            return None;
        }

        // Start with the first expression. A plain call `f(a, b)` followed by
        // postfix siblings (`f(a, b)[0]`, `f(a, b).0`) arrives as
        // [IdentExpr(f), CallExpr((a, b)), ...]: the function name is not a
        // value, so building it alone fails and used to drop the whole
        // expression. Start from the CallExpr, which reads its name from the
        // preceding IdentExpr.
        let (mut result, mut i) = if rhs_exprs.len() >= 2
            && rhs_exprs[0].kind() == SyntaxKind::IdentExpr
            && rhs_exprs[1].kind() == SyntaxKind::CallExpr
        {
            (self.build_expression(&rhs_exprs[1])?, 2)
        } else {
            (self.build_expression(&rhs_exprs[0])?, 1)
        };

        // Chain the remaining expressions using a while loop to allow lookahead
        // BUG FIX #71 Part 4e: Need to detect FieldExpr+CallExpr pattern (method calls)
        while i < rhs_exprs.len() {
            let current_node = &rhs_exprs[i];

            match current_node.kind() {
                SyntaxKind::FieldExpr => {
                    // Check if next node is CallExpr (method call pattern)
                    if i + 1 < rhs_exprs.len() && rhs_exprs[i + 1].kind() == SyntaxKind::CallExpr {
                        // This is a method call: FieldExpr(.method) + CallExpr(args)
                        // Current result is the receiver
                        let method_name = current_node
                            .children_with_tokens()
                            .filter_map(|elem| elem.into_token())
                            .find(|t| {
                                t.kind() == SyntaxKind::Ident
                                    || t.kind() == SyntaxKind::IntLiteral
                                    || t.kind().is_keyword()
                            })
                            .map(|t| t.text().to_string())?;

                        trace!("[HIR_CHAINED_RHS] Detected method call pattern: receiver + FieldExpr(.{}) + CallExpr", method_name);

                        // Parse CallExpr arguments
                        let call_node = &rhs_exprs[i + 1];
                        let call_children: Vec<_> = call_node.children().collect();

                        // Build arguments from CallExpr children
                        let mut args = vec![result]; // Receiver is first argument

                        let mut j = 0;
                        while j < call_children.len() {
                            let child = &call_children[j];

                            // Skip IdentExpr if followed by CallExpr (nested function call)
                            if child.kind() == SyntaxKind::IdentExpr
                                && j + 1 < call_children.len()
                                && call_children[j + 1].kind() == SyntaxKind::CallExpr
                            {
                                j += 1;
                                continue;
                            }

                            // Check if this is a primary expression
                            if matches!(
                                child.kind(),
                                SyntaxKind::IdentExpr
                                    | SyntaxKind::LiteralExpr
                                    | SyntaxKind::BinaryExpr
                                    | SyntaxKind::UnaryExpr
                                    | SyntaxKind::CallExpr
                                    | SyntaxKind::StructLiteral
                                    | SyntaxKind::ArrayLiteral
                                    | SyntaxKind::TupleExpr
                                    | SyntaxKind::CastExpr
                                    | SyntaxKind::ParenExpr
                            ) {
                                // Collect this expression and any following postfix operations
                                let arg_start = j;
                                let mut arg_end = j + 1;
                                while arg_end < call_children.len()
                                    && matches!(
                                        call_children[arg_end].kind(),
                                        SyntaxKind::FieldExpr | SyntaxKind::IndexExpr
                                    )
                                {
                                    // Check for nested method call pattern
                                    if call_children[arg_end].kind() == SyntaxKind::FieldExpr
                                        && arg_end + 1 < call_children.len()
                                        && call_children[arg_end + 1].kind() == SyntaxKind::CallExpr
                                    {
                                        // Include the method call in this argument
                                        arg_end += 2; // Include both FieldExpr and CallExpr
                                        break;
                                    }
                                    arg_end += 1;
                                }

                                // Build the argument expression
                                let arg_nodes = &call_children[arg_start..arg_end];
                                if let Some(arg_expr) = self.build_chained_rhs_expression(arg_nodes)
                                {
                                    trace!(
                                        "[HIR_CHAINED_RHS]   Built method call arg from {} nodes",
                                        arg_nodes.len()
                                    );
                                    args.push(arg_expr);
                                }

                                j = arg_end;
                            } else {
                                // Skip non-primary expressions
                                j += 1;
                            }
                        }

                        trace!("[HIR_CHAINED_RHS] Created method call '{}' with {} total args (receiver + {} explicit)", method_name, args.len(), args.len() - 1);

                        result = HirExpression::Call(HirCallExpr {
                            function: method_name,
                            type_args: Vec::new(), // TODO Phase 1: Parse from AST
                            named_type_args: IndexMap::new(),
                            args,
                            impl_style: ImplStyle::default(),
                        });

                        // Skip both the FieldExpr and CallExpr
                        i += 2;
                    } else {
                        // Regular field access
                        let field_name = current_node
                            .children_with_tokens()
                            .filter_map(|elem| elem.into_token())
                            .find(|t| {
                                t.kind() == SyntaxKind::Ident
                                    || t.kind() == SyntaxKind::IntLiteral
                                    || t.kind().is_keyword()
                            })
                            .map(|t| t.text().to_string())?;

                        result = HirExpression::FieldAccess {
                            base: Box::new(result),
                            field: field_name,
                        };

                        i += 1;
                    }
                }
                SyntaxKind::IndexExpr => {
                    // Combine result with index access
                    result = self.build_index_with_base(result, current_node)?;
                    i += 1;
                }
                SyntaxKind::BinaryExpr => {
                    // BUG FIX #148: Check if this BinaryExpr starts with an operator.
                    // If so, and the first expression was also a BinaryExpr, this sibling
                    // was already processed by build_binary_expr's sibling chaining logic.
                    // We should skip it to avoid duplication.
                    let first_elem = current_node.children_with_tokens().find(|e| match e {
                        rowan::NodeOrToken::Token(t) => !t.kind().is_trivia(),
                        _ => true,
                    });
                    let starts_with_operator = first_elem
                        .as_ref()
                        .map(|elem| match elem {
                            rowan::NodeOrToken::Token(t) => t.kind().is_operator(),
                            _ => false,
                        })
                        .unwrap_or(false);

                    if starts_with_operator && rhs_exprs[0].kind() == SyntaxKind::BinaryExpr {
                        // BUG FIX #148: This continuation BinaryExpr was already incorporated
                        // when build_binary_expr processed rhs_exprs[0]. Skip it.
                        i += 1;
                    } else {
                        // Normal case: Combine result with binary operation
                        result = self.combine_expressions_with_binary(result, current_node)?;
                        i += 1;
                    }
                }
                SyntaxKind::CallExpr => {
                    // Function call - just build it normally
                    // The parser should have created proper structure
                    result = self.build_expression(current_node)?;
                    i += 1;
                }
                _ => {
                    // Unknown expression type - skip it
                    i += 1;
                }
            }
        }

        Some(result)
    }

    /// Build index expression with a given base expression
    fn build_index_with_base(
        &mut self,
        base: HirExpression,
        index_node: &SyntaxNode,
    ) -> Option<HirExpression> {
        // Check if it's a range (has colon token) or single index
        let has_colon = index_node.children_with_tokens().any(|element| {
            element
                .as_token()
                .is_some_and(|t| t.kind() == SyntaxKind::Colon)
        });

        if has_colon {
            // Range indexing: base[high:low]
            // BUG FIX: We must split children by the colon position, not just take first two BinaryExpr.
            // For PROD_BITS-3:PROD_BITS-3-M-GUARD_BITS+1, the parser creates multiple BinaryExpr children
            // and we need to take only those BEFORE the colon for high, and AFTER for low.

            // Find the colon token's position among children_with_tokens
            let children_with_tokens: Vec<_> = index_node.children_with_tokens().collect();

            let colon_pos = children_with_tokens
                .iter()
                .position(|e| e.as_token().is_some_and(|t| t.kind() == SyntaxKind::Colon));

            // Get syntax nodes before and after colon
            let (before_colon, after_colon): (Vec<_>, Vec<_>) = {
                let pos = colon_pos?;
                let before: Vec<_> = children_with_tokens[..pos]
                    .iter()
                    .filter_map(|e| e.as_node())
                    .filter(|n| {
                        matches!(
                            n.kind(),
                            SyntaxKind::IdentExpr
                                | SyntaxKind::LiteralExpr
                                | SyntaxKind::BinaryExpr
                        )
                    })
                    .cloned()
                    .collect();
                let after: Vec<_> = children_with_tokens[pos + 1..]
                    .iter()
                    .filter_map(|e| e.as_node())
                    .filter(|n| {
                        matches!(
                            n.kind(),
                            SyntaxKind::IdentExpr
                                | SyntaxKind::LiteralExpr
                                | SyntaxKind::BinaryExpr
                        )
                    })
                    .cloned()
                    .collect();
                (before, after)
            };

            if before_colon.is_empty() || after_colon.is_empty() {
                return None;
            }

            // For HIGH: if there's only one node, use it. If multiple, chain them.
            let high_expr = self.build_chained_expression(&before_colon)?;

            // For LOW: if there's only one node, use it. If multiple (like PROD_BITS-3 then -M then -GUARD_BITS then +1),
            // we need to chain them together into a single expression.
            let low_expr = self.build_chained_expression(&after_colon)?;

            Some(HirExpression::Range(
                Box::new(base),
                Box::new(high_expr),
                Box::new(low_expr),
            ))
        } else {
            // Single index: base[index] — build_index_operand handles both
            // complex indices (sibling BinaryExpr) and sibling-split nested
            // indices (mem[ptr[3:0]] = [IdentExpr(ptr), IndexExpr(3:0)]).
            let index_children: Vec<SyntaxNode> = index_node.children().collect();
            let index_expr = self.build_index_operand(&index_children)?;

            Some(HirExpression::Index(Box::new(base), Box::new(index_expr)))
        }
    }

    /// Build a chained expression from multiple sibling nodes.
    ///
    /// Used for cases like `PROD_BITS-3-M-GUARD_BITS+1` where the parser creates:
    /// - BinaryExpr("PROD_BITS-3")
    /// - BinaryExpr("-M")
    /// - BinaryExpr("-GUARD_BITS")
    /// - BinaryExpr("+1")
    ///
    /// as siblings. We need to chain them: ((((PROD_BITS-3)-M)-GUARD_BITS)+1)
    fn build_chained_expression(&mut self, nodes: &[SyntaxNode]) -> Option<HirExpression> {
        if nodes.is_empty() {
            return None;
        }

        // Start with the first node as the base expression
        let mut result = self.build_expression(&nodes[0])?;

        // Chain subsequent nodes
        for node in &nodes[1..] {
            // Each continuation node should start with an operator token
            // For BinaryExpr nodes like "-M", the structure is: operator + operand
            let first_token = node
                .children_with_tokens()
                .filter_map(|e| e.into_token())
                .find(|t| !t.kind().is_trivia());

            if let Some(op_tok) = first_token {
                if op_tok.kind().is_operator() {
                    let op = self.token_to_binary_op(op_tok.kind())?;

                    // Get the operand - it's the child node(s) of this BinaryExpr
                    let operand_node = node.children().find(|n| {
                        matches!(
                            n.kind(),
                            SyntaxKind::LiteralExpr
                                | SyntaxKind::IdentExpr
                                | SyntaxKind::BinaryExpr
                                | SyntaxKind::UnaryExpr
                                | SyntaxKind::FieldExpr
                                | SyntaxKind::IndexExpr
                                | SyntaxKind::PathExpr
                                | SyntaxKind::ParenExpr
                                | SyntaxKind::CallExpr
                                | SyntaxKind::CastExpr
                        )
                    });

                    if let Some(operand) = operand_node {
                        let right = self.build_expression(&operand)?;
                        result = HirExpression::Binary(HirBinaryExpr {
                            left: Box::new(result),
                            op,
                            right: Box::new(right),
                            is_trait_op: false,
                            impl_style: ImplStyle::default(),
                        });
                    }
                }
            } else {
                // No operator token - this might be a direct operand, just build and chain with Add by default?
                // This shouldn't happen in well-formed expressions, but handle gracefully
                let right = self.build_expression(node)?;
                result = HirExpression::Binary(HirBinaryExpr {
                    left: Box::new(result),
                    op: crate::hir::HirBinaryOp::Add,
                    right: Box::new(right),
                    is_trait_op: false,
                    impl_style: ImplStyle::default(),
                });
            }
        }

        Some(result)
    }

    /// Build if statement
    fn build_if_statement(&mut self, node: &SyntaxNode) -> Option<HirIfStatement> {
        // Get condition expression - we need to find the TOP-LEVEL expression node that is a direct child
        // of the IfStmt, not nested expressions. The parser creates: IfStmt -> Expression -> BlockStmt
        //
        // CRITICAL FIX: For compound conditions like "state == 0 && enable", we must select the outermost
        // BinaryExpr (the && node), not an inner one (the == node). Simply using .find() would return
        // the first match encountered during traversal, which could be an inner expression.
        //
        // Solution: Find the expression node that is a DIRECT CHILD of the IfStmt node (not nested deeper).
        // We look for expression nodes BEFORE the first BlockStmt (the then-block).
        let condition = {
            let mut found_condition = None;
            for child in node.children() {
                // Stop when we hit the then-block
                if child.kind() == SyntaxKind::BlockStmt {
                    break;
                }
                // Capture any expression node (prefer complex over simple)
                // BUG FIX #7: Include CallExpr and FieldExpr for method calls like a.lt(0.0)
                // BUG FIX: IndexExpr must be treated as complex because the parser creates
                // IdentExpr and IndexExpr as siblings for conditions like x[31]
                let is_complex = matches!(
                    child.kind(),
                    SyntaxKind::BinaryExpr
                        | SyntaxKind::UnaryExpr
                        | SyntaxKind::ParenExpr
                        | SyntaxKind::CallExpr // BUG #7: Method calls like lt(), gt()
                        | SyntaxKind::FieldExpr // BUG #7: Field access (part of chained calls)
                        | SyntaxKind::IndexExpr // BUG FIX: x[31] conditions - IndexExpr is sibling to IdentExpr
                );
                let is_simple = matches!(
                    child.kind(),
                    SyntaxKind::IdentExpr | SyntaxKind::LiteralExpr
                );

                if is_complex || (is_simple && found_condition.is_none()) {
                    found_condition = Some(child);
                }
            }
            let cond_node = found_condition?;
            let result = self.build_expression(&cond_node);
            result?
        };

        // Get then and else blocks
        let blocks: Vec<_> = node.children_of_kind(SyntaxKind::BlockStmt);

        let then_statements = if !blocks.is_empty() {
            self.build_statements(&blocks[0])
        } else {
            Vec::new()
        };

        // For else block, check if it's a regular block or an else-if (nested IfStmt)
        let else_statements = if blocks.len() > 1 {
            // Regular else with block: `else { ... }`
            Some(self.build_statements(&blocks[1]))
        } else {
            // Check for else-if pattern: `else if ...`
            // The parser creates: IfStmt -> Condition -> BlockStmt -> [IfStmt | BlockStmt]
            // So we look for an IfStmt child that appears after the first BlockStmt
            let mut found_then_block = false;
            let nested_if = node.children().find_map(|child| {
                if child.kind() == SyntaxKind::BlockStmt {
                    found_then_block = true;
                    None
                } else if found_then_block && child.kind() == SyntaxKind::IfStmt {
                    Some(child)
                } else {
                    None
                }
            });

            nested_if.and_then(|nested_if_node| {
                // Found a nested if statement - this is an else-if
                self.build_if_statement(&nested_if_node)
                    .map(|if_stmt| vec![HirStatement::If(if_stmt)])
            })
        };

        // Use pending mux_style from attribute, then clear it
        let mux_style = self.pending_mux_style.take().unwrap_or_default();

        Some(HirIfStatement {
            condition,
            then_statements,
            else_statements,
            mux_style,
        })
    }

    /// Build a for loop statement from a ForStmt node
    /// Parser creates: ForStmt -> ForKw -> Ident -> InKw -> RangeExpr -> LBrace -> [body] -> RBrace
    fn build_for_statement(&mut self, node: &SyntaxNode) -> Option<HirForStatement> {
        // Extract the iterator variable name (Ident token that is a direct child)
        let iterator = node
            .children_with_tokens()
            .filter_map(|elem| elem.into_token())
            .find(|t| t.kind() == SyntaxKind::Ident)?
            .text()
            .to_string();

        // Create a variable ID for the iterator
        let iterator_var_id = self.next_variable_id();
        // Register the iterator variable in the current scope
        self.symbols
            .variables
            .insert(iterator.clone(), iterator_var_id);

        // Find and build the range expression
        let range_node = node
            .children()
            .find(|c| c.kind() == SyntaxKind::RangeExpr)?;
        let range = self.build_range_expression(&range_node)?;

        // Build the body statements from child statements within the for loop
        // The body statements are between LBrace and RBrace
        let mut body = Vec::new();
        let mut in_body = false;
        for child in node.children_with_tokens() {
            match &child {
                rowan::NodeOrToken::Token(t) if t.kind() == SyntaxKind::LBrace => {
                    in_body = true;
                }
                rowan::NodeOrToken::Token(t) if t.kind() == SyntaxKind::RBrace => {
                    in_body = false;
                }
                rowan::NodeOrToken::Node(n) if in_body => {
                    // Build statement from node
                    if let Some(stmt) = self.build_statement(n) {
                        body.push(stmt);
                    }
                }
                _ => {}
            }
        }

        // Check for unroll attribute (will be set by process_attribute if #[unroll] was present)
        // For now, unroll is None - we'll add attribute handling later
        let unroll = self.pending_unroll_config.take();

        let id = self.next_for_loop_id();

        Some(HirForStatement {
            id,
            iterator,
            iterator_var_id,
            range,
            body,
            unroll,
        })
    }

    /// Build a while loop statement from a WhileStmt node
    /// Parser creates: WhileStmt -> WhileKw -> condition_expr -> LBrace -> [body] -> RBrace
    fn build_while_statement(&mut self, node: &SyntaxNode) -> Option<HirWhileStatement> {
        // The condition is the first expression child (before LBrace)
        let mut condition = None;
        let mut body = Vec::new();
        let mut in_body = false;

        for child in node.children_with_tokens() {
            match &child {
                rowan::NodeOrToken::Token(t) if t.kind() == SyntaxKind::LBrace => {
                    in_body = true;
                }
                rowan::NodeOrToken::Token(t) if t.kind() == SyntaxKind::RBrace => {
                    in_body = false;
                }
                rowan::NodeOrToken::Node(n) if !in_body && condition.is_none() => {
                    // First expression node before body = condition
                    condition = self.build_expression(n);
                }
                rowan::NodeOrToken::Node(n) if in_body => {
                    if let Some(stmt) = self.build_statement(n) {
                        body.push(stmt);
                    }
                }
                _ => {}
            }
        }

        let condition = condition?;
        Some(HirWhileStatement { condition, body })
    }

    /// Build a range expression from a RangeExpr node
    /// Parser creates: RangeExpr -> expr -> (DotDot | DotDotEq) -> expr
    fn build_range_expression(&mut self, node: &SyntaxNode) -> Option<HirRange> {
        // Get all expression children (first is start, second is end)
        let expr_nodes: Vec<_> = node
            .children()
            .filter(|c| {
                matches!(
                    c.kind(),
                    SyntaxKind::LiteralExpr
                        | SyntaxKind::IdentExpr
                        | SyntaxKind::BinaryExpr
                        | SyntaxKind::UnaryExpr
                        | SyntaxKind::CallExpr
                        | SyntaxKind::ParenExpr
                )
            })
            .collect();

        if expr_nodes.len() < 2 {
            return None;
        }

        let start = self.build_expression(&expr_nodes[0])?;
        let end = self.build_expression(&expr_nodes[1])?;

        // Check if inclusive (..= vs ..)
        let inclusive = node
            .children_with_tokens()
            .filter_map(|elem| elem.into_token())
            .any(|t| t.kind() == SyntaxKind::DotDotEq);

        Some(HirRange {
            start,
            end,
            inclusive,
            step: None,
        })
    }

    /// Build a range expression with optional step from a parent node (for generate-for)
    /// The parent_node is the GenerateForStmt, and we look for a StepKw followed by an expression
    fn build_range_expression_with_step(
        &mut self,
        range_node: &SyntaxNode,
        parent_node: &SyntaxNode,
    ) -> Option<HirRange> {
        // Build the basic range first
        let mut range = self.build_range_expression(range_node)?;

        // Look for step in the parent node (GenerateForStmt)
        // The parser puts: RangeExpr, optional StepKw, optional step expression, then LBrace
        let mut found_step_kw = false;
        for elem in parent_node.children_with_tokens() {
            match elem {
                rowan::NodeOrToken::Token(t) if t.kind() == SyntaxKind::StepKw => {
                    found_step_kw = true;
                }
                rowan::NodeOrToken::Node(n) if found_step_kw => {
                    // This should be the step expression
                    if matches!(
                        n.kind(),
                        SyntaxKind::LiteralExpr
                            | SyntaxKind::IdentExpr
                            | SyntaxKind::BinaryExpr
                            | SyntaxKind::UnaryExpr
                            | SyntaxKind::CallExpr
                            | SyntaxKind::ParenExpr
                    ) {
                        if let Some(step_expr) = self.build_expression(&n) {
                            range.step = Some(Box::new(step_expr));
                        }
                    }
                    break; // Only take first expression after step
                }
                _ => {}
            }
        }

        Some(range)
    }

    /// Build a generate for statement from a GenerateForStmt node
    /// In elaboration mode (default), this expands the loop at compile time.
    /// In preserve mode (#[preserve_generate]), this creates a HirGenerateFor that
    /// will be emitted as a Verilog generate block.
    fn build_generate_for_statement(&mut self, node: &SyntaxNode) -> Option<HirStatement> {
        trace!("[build_generate_for_statement] Starting");

        // Check for preserve_generate attribute
        let preserve_mode = self.pending_preserve_generate.take().unwrap_or(false);

        // Extract the iterator variable name (Ident token)
        let iterator = node
            .children_with_tokens()
            .filter_map(|elem| elem.into_token())
            .find(|t| t.kind() == SyntaxKind::Ident)?
            .text()
            .to_string();
        trace!(
            "[build_generate_for_statement] Iterator variable: {}",
            iterator
        );

        // Create a variable ID for the iterator
        let iterator_var_id = self.next_variable_id();
        self.symbols
            .variables
            .insert(iterator.clone(), iterator_var_id);

        // Find and build the range expression (with optional step)
        let range_node = node
            .children()
            .find(|c| c.kind() == SyntaxKind::RangeExpr)?;
        let range = self.build_range_expression_with_step(&range_node, node)?;
        trace!(
            "[build_generate_for_statement] Built range: inclusive={}, has_step={}",
            range.inclusive,
            range.step.is_some()
        );

        // Build the body statements
        let mut body_stmts = Vec::new();
        let mut in_body = false;
        for child in node.children_with_tokens() {
            match &child {
                rowan::NodeOrToken::Token(t) if t.kind() == SyntaxKind::LBrace => {
                    in_body = true;
                }
                rowan::NodeOrToken::Token(t) if t.kind() == SyntaxKind::RBrace => {
                    in_body = false;
                }
                rowan::NodeOrToken::Node(n) if in_body => {
                    if let Some(stmt) = self.build_statement(n) {
                        body_stmts.push(stmt);
                    }
                }
                _ => {}
            }
        }
        trace!(
            "[build_generate_for_statement] Built {} body statements",
            body_stmts.len()
        );

        if preserve_mode {
            // Preserve mode: return HirGenerateFor for Verilog generate block
            Some(HirStatement::GenerateFor(HirGenerateFor {
                iterator,
                iterator_var_id,
                range,
                body: HirGenerateBody {
                    signals: Vec::new(),
                    variables: Vec::new(),
                    constants: Vec::new(),
                    instances: Vec::new(),
                    event_blocks: Vec::new(),
                    assignments: Vec::new(),
                    generate_stmts: body_stmts,
                },
                mode: GenerateMode::Preserve,
            }))
        } else {
            // Elaboration mode: try to expand the loop at compile time
            self.elaborate_generate_for(&iterator, iterator_var_id, &range, &body_stmts)
        }
    }

    /// Elaborate a generate for loop by expanding it at compile time.
    /// For each iteration, clones the body and substitutes the iterator variable
    /// (both Variable(id) and GenericParam(name) forms) with the iteration value.
    fn elaborate_generate_for(
        &mut self,
        iterator: &str,
        iterator_var_id: VariableId,
        range: &HirRange,
        body_stmts: &[HirStatement],
    ) -> Option<HirStatement> {
        // Try to evaluate the range bounds at compile time
        let start_val = self.try_eval_const_expr(&range.start)?;
        let end_val = self.try_eval_const_expr(&range.end)?;

        let mut expanded_stmts = Vec::new();
        let end_exclusive = if range.inclusive {
            end_val + 1
        } else {
            end_val
        };

        for i in start_val..end_exclusive {
            for stmt in body_stmts {
                let substituted = Self::substitute_in_stmt(stmt, iterator_var_id, iterator, i);
                expanded_stmts.push(substituted);
            }
        }

        if expanded_stmts.is_empty() {
            None
        } else if expanded_stmts.len() == 1 {
            Some(expanded_stmts.into_iter().next().unwrap())
        } else {
            Some(HirStatement::Block(expanded_stmts))
        }
    }

    /// Elaborate a generate-for loop at the impl body level.
    /// Instead of producing HirStatements, this directly populates the impl's
    /// signals, instances, assignments, variables, and statements collections.
    /// This is necessary because entity instantiations (InstanceDecl) are not
    /// representable as HirStatements and must be added to the instances list.
    fn elaborate_generate_for_in_impl(
        &mut self,
        node: &SyntaxNode,
        signals: &mut Vec<HirSignal>,
        instances: &mut Vec<HirInstance>,
        assignments: &mut Vec<HirAssignment>,
        variables: &mut Vec<HirVariable>,
        statements: &mut Vec<HirStatement>,
    ) {
        // Parse iterator variable name
        let iterator = match node
            .children_with_tokens()
            .filter_map(|e| e.into_token())
            .find(|t| t.kind() == SyntaxKind::Ident)
        {
            Some(t) => t.text().to_string(),
            None => return,
        };

        // Create a variable ID for the iterator
        let iterator_var_id = self.next_variable_id();
        self.symbols
            .variables
            .insert(iterator.clone(), iterator_var_id);

        // Parse range
        let range_node = match node.children().find(|c| c.kind() == SyntaxKind::RangeExpr) {
            Some(n) => n,
            None => return,
        };
        let range = match self.build_range_expression_with_step(&range_node, node) {
            Some(r) => r,
            None => return,
        };

        // Collect body child nodes (between { and })
        let mut body_children = Vec::new();
        let mut in_body = false;
        for child in node.children_with_tokens() {
            match &child {
                rowan::NodeOrToken::Token(t) if t.kind() == SyntaxKind::LBrace => {
                    in_body = true;
                }
                rowan::NodeOrToken::Token(t) if t.kind() == SyntaxKind::RBrace => {
                    in_body = false;
                }
                rowan::NodeOrToken::Node(n) if in_body => {
                    body_children.push(n.clone());
                }
                _ => {}
            }
        }

        // Evaluate range bounds
        let bounds = (
            self.try_eval_const_expr(&range.start),
            self.try_eval_const_expr(&range.end),
        );
        let (start_val, end_val) = match bounds {
            (Some(s), Some(e)) => (s, e),
            _ => {
                // TRIAGE #30: bounds reference generic parameters (0..WIDTH in
                // a generic impl) — they cannot be evaluated until the impl is
                // specialized. Previously the whole loop body was silently
                // DROPPED here (std_multiplier's shift-add chain never existed
                // in any specialization). Preserve the loop symbolically: build
                // the body ONCE into a HirGenerateBody template; the
                // monomorphization engine elaborates it with concrete bounds
                // during specialization.
                let mut body = HirGenerateBody {
                    signals: Vec::new(),
                    variables: Vec::new(),
                    constants: Vec::new(),
                    instances: Vec::new(),
                    event_blocks: Vec::new(),
                    assignments: Vec::new(),
                    generate_stmts: Vec::new(),
                };
                for child_node in &body_children {
                    match child_node.kind() {
                        SyntaxKind::SignalDecl => {
                            if let Some(signal) = self.build_signal(child_node) {
                                body.signals.push(signal);
                            }
                        }
                        // Must be built BEFORE the assignments that read it —
                        // body_children is in source order, and `inst m = ...`
                        // precedes `x[i] = m.result`, so building it here
                        // registers `m` and those reads resolve to its variable.
                        // Skipping it (as the catch-all below used to) left the
                        // reads as unresolved identifiers, and the instance
                        // itself simply never existed in any specialization.
                        SyntaxKind::InstanceDecl => {
                            if let Some(instance) = self.build_instance(child_node) {
                                body.instances.push(instance);
                            }
                        }
                        SyntaxKind::AssignmentStmt => {
                            if let Some(assignment) =
                                self.build_assignment(child_node, HirAssignmentType::Combinational)
                            {
                                body.assignments.push(assignment);
                            }
                        }
                        SyntaxKind::LetStmt => {
                            for stmt in self.build_let_statements_from_node(child_node) {
                                if let HirStatement::Let(let_stmt) = stmt {
                                    body.variables.push(HirVariable {
                                        id: let_stmt.id,
                                        name: let_stmt.name.clone(),
                                        var_type: let_stmt.var_type.clone(),
                                        explicit_type: Self::node_has_type_annotation(child_node),
                                        initial_value: Some(let_stmt.value.clone()),
                                        span: None,
                                        comments: vec![],
                                    });
                                    body.assignments.push(HirAssignment {
                                        id: self.next_assignment_id(),
                                        lhs: HirLValue::Variable(let_stmt.id),
                                        assignment_type: HirAssignmentType::Combinational,
                                        rhs: let_stmt.value,
                                        comments: vec![],
                                    });
                                }
                            }
                        }
                        SyntaxKind::BarrierStmt => {
                            // Barriers are NCL/pipeline annotations — no-ops in
                            // combinational elaboration; skip.
                        }
                        other => {
                            trace!(
                                "[GEN_FOR_SYMBOLIC] Unsupported body node {:?} in \
                                 symbolic generate-for; skipping",
                                other
                            );
                        }
                    }
                }
                statements.push(HirStatement::GenerateFor(HirGenerateFor {
                    iterator,
                    iterator_var_id,
                    range,
                    body,
                    mode: GenerateMode::Elaborate,
                }));
                return;
            }
        };
        let end_exclusive = if range.inclusive {
            end_val + 1
        } else {
            end_val
        };

        // For each iteration, process each body child
        for i in start_val..end_exclusive {
            for child_node in &body_children {
                self.process_generate_for_body_node(
                    child_node,
                    iterator_var_id,
                    &iterator,
                    i,
                    signals,
                    instances,
                    assignments,
                    variables,
                    statements,
                );
            }
        }
    }

    /// Process a single syntax node inside a generate-for body in an impl block.
    /// Handles InstanceDecl, AssignmentStmt, SignalDecl, LetStmt, IfStmt (compile-time),
    /// and falls back to standard statement building for other node types.
    #[allow(clippy::too_many_arguments)]
    fn process_generate_for_body_node(
        &mut self,
        child_node: &SyntaxNode,
        iterator_var_id: VariableId,
        iterator: &str,
        i: i64,
        signals: &mut Vec<HirSignal>,
        instances: &mut Vec<HirInstance>,
        assignments: &mut Vec<HirAssignment>,
        variables: &mut Vec<HirVariable>,
        statements: &mut Vec<HirStatement>,
    ) {
        match child_node.kind() {
            SyntaxKind::InstanceDecl => {
                if let Some(mut instance) = self.build_instance(child_node) {
                    // Substitute iterator in all connection expressions
                    for conn in &mut instance.connections {
                        conn.expr =
                            Self::substitute_in_expr(&conn.expr, iterator_var_id, iterator, i);
                    }
                    // Substitute in generic args too
                    instance.generic_args = instance
                        .generic_args
                        .iter()
                        .map(|e| Self::substitute_in_expr(e, iterator_var_id, iterator, i))
                        .collect();

                    // Each iteration needs its own instance AND its own
                    // variable. The impl-level pre-registration pass (BUG #85)
                    // walks only the impl's DIRECT children, so an instance
                    // nested in a generate-for was never registered and never
                    // renamed: every iteration produced a module with the SAME
                    // name, `m.result` resolved to none of them, and codegen
                    // wired all N to one set of nets. That is duplicate module
                    // definitions — illegal SystemVerilog — and it compiled
                    // without complaint.
                    //
                    // Registering the base name here rebinds it per iteration.
                    // Body children are processed in source order within each
                    // iteration, so the assignments that read `m` see THIS
                    // iteration's instance. Matches the `__g{i}` naming the
                    // symbolic path uses for the same construct.
                    let base_name = instance.name.clone();
                    let var_id = self.next_variable_id();
                    self.symbols.variables.insert(base_name.clone(), var_id);
                    self.symbols
                        .add_to_scope(&base_name, SymbolId::Variable(var_id));
                    instance.variable_id = Some(var_id);
                    instance.name = format!("{}__g{}", base_name, i);
                    instances.push(instance);
                }
            }
            SyntaxKind::AssignmentStmt => {
                if let Some(mut assignment) =
                    self.build_assignment(child_node, HirAssignmentType::Combinational)
                {
                    assignment.lhs =
                        Self::substitute_in_lvalue(&assignment.lhs, iterator_var_id, iterator, i);
                    assignment.rhs =
                        Self::substitute_in_expr(&assignment.rhs, iterator_var_id, iterator, i);
                    assignments.push(assignment);
                }
            }
            SyntaxKind::SignalDecl => {
                if let Some(mut signal) = self.build_signal(child_node) {
                    if let Some(init) = &signal.initial_value {
                        signal.initial_value =
                            Some(Self::substitute_in_expr(init, iterator_var_id, iterator, i));
                    }
                    signals.push(signal);
                }
            }
            SyntaxKind::LetStmt => {
                let let_stmts = self.build_let_statements_from_node(child_node);
                for stmt in let_stmts {
                    if let HirStatement::Let(let_stmt) = stmt {
                        let variable = HirVariable {
                            id: let_stmt.id,
                            name: let_stmt.name.clone(),
                            var_type: let_stmt.var_type.clone(),
                            explicit_type: Self::node_has_type_annotation(child_node),
                            initial_value: Some(Self::substitute_in_expr(
                                &let_stmt.value,
                                iterator_var_id,
                                iterator,
                                i,
                            )),
                            span: None,
                            comments: vec![],
                        };
                        variables.push(variable);
                        let assignment = HirAssignment {
                            id: self.next_assignment_id(),
                            lhs: HirLValue::Variable(let_stmt.id),
                            assignment_type: HirAssignmentType::Combinational,
                            rhs: Self::substitute_in_expr(
                                &let_stmt.value,
                                iterator_var_id,
                                iterator,
                                i,
                            ),
                            comments: vec![],
                        };
                        assignments.push(assignment);
                    }
                }
            }
            SyntaxKind::IfStmt => {
                // Compile-time if: evaluate condition after iterator substitution
                // and only process the taken branch's body nodes.
                // Find condition expression (before first BlockStmt)
                let mut found_condition = None;
                for child in child_node.children() {
                    if child.kind() == SyntaxKind::BlockStmt {
                        break;
                    }
                    let is_complex = matches!(
                        child.kind(),
                        SyntaxKind::BinaryExpr
                            | SyntaxKind::UnaryExpr
                            | SyntaxKind::ParenExpr
                            | SyntaxKind::CallExpr
                            | SyntaxKind::FieldExpr
                            | SyntaxKind::IndexExpr
                    );
                    let is_simple = matches!(
                        child.kind(),
                        SyntaxKind::IdentExpr | SyntaxKind::LiteralExpr
                    );
                    if is_complex || (is_simple && found_condition.is_none()) {
                        found_condition = Some(child);
                    }
                }
                if let Some(cond_node) = found_condition {
                    if let Some(condition) = self.build_expression(&cond_node) {
                        let substituted_cond =
                            Self::substitute_in_expr(&condition, iterator_var_id, iterator, i);
                        if let Some(cond_val) = Self::eval_const_expr_impl(&substituted_cond) {
                            let blocks: Vec<_> = child_node
                                .children()
                                .filter(|c| c.kind() == SyntaxKind::BlockStmt)
                                .collect();
                            if cond_val != 0 {
                                // Take then-branch
                                if let Some(block) = blocks.first() {
                                    for node in block.children() {
                                        self.process_generate_for_body_node(
                                            &node,
                                            iterator_var_id,
                                            iterator,
                                            i,
                                            signals,
                                            instances,
                                            assignments,
                                            variables,
                                            statements,
                                        );
                                    }
                                }
                            } else {
                                // Take else-branch (if any)
                                if blocks.len() > 1 {
                                    // Regular else block
                                    for node in blocks[1].children() {
                                        self.process_generate_for_body_node(
                                            &node,
                                            iterator_var_id,
                                            iterator,
                                            i,
                                            signals,
                                            instances,
                                            assignments,
                                            variables,
                                            statements,
                                        );
                                    }
                                } else {
                                    // Check for else-if pattern
                                    let mut found_then_block = false;
                                    for child in child_node.children() {
                                        if child.kind() == SyntaxKind::BlockStmt {
                                            found_then_block = true;
                                        } else if found_then_block
                                            && child.kind() == SyntaxKind::IfStmt
                                        {
                                            // Recursively handle else-if
                                            self.process_generate_for_body_node(
                                                &child,
                                                iterator_var_id,
                                                iterator,
                                                i,
                                                signals,
                                                instances,
                                                assignments,
                                                variables,
                                                statements,
                                            );
                                            break;
                                        }
                                    }
                                }
                            }
                        }
                        // If condition can't be evaluated at compile time, silently skip
                    }
                }
            }
            _ => {
                // For other statement types, use the standard path
                if let Some(stmt) = self.build_statement(child_node) {
                    let substituted = Self::substitute_in_stmt(&stmt, iterator_var_id, iterator, i);
                    statements.push(substituted);
                }
            }
        }
    }

    /// Substitute all occurrences of an iterator variable in an HIR expression.
    /// Matches both Variable(id) and GenericParam(name) forms, and constant-folds
    /// binary operations on two integer literals.
    pub(crate) fn substitute_in_expr(
        expr: &HirExpression,
        var_id: VariableId,
        var_name: &str,
        value: i64,
    ) -> HirExpression {
        match expr {
            HirExpression::Variable(id) if *id == var_id => {
                HirExpression::Literal(HirLiteral::Integer(value as u64))
            }
            HirExpression::GenericParam(name) if name == var_name => {
                HirExpression::Literal(HirLiteral::Integer(value as u64))
            }
            HirExpression::Binary(bin) => {
                let left = Self::substitute_in_expr(&bin.left, var_id, var_name, value);
                let right = Self::substitute_in_expr(&bin.right, var_id, var_name, value);
                // Constant fold Binary(Literal, op, Literal)
                if let (
                    HirExpression::Literal(HirLiteral::Integer(l)),
                    HirExpression::Literal(HirLiteral::Integer(r)),
                ) = (&left, &right)
                {
                    let folded = match bin.op {
                        HirBinaryOp::Add => Some(l.wrapping_add(*r)),
                        HirBinaryOp::Sub => Some(l.wrapping_sub(*r)),
                        HirBinaryOp::Mul => Some(l.wrapping_mul(*r)),
                        HirBinaryOp::Div if *r != 0 => Some(l / r),
                        HirBinaryOp::Mod if *r != 0 => Some(l % r),
                        HirBinaryOp::And => Some(l & r),
                        HirBinaryOp::Or => Some(l | r),
                        HirBinaryOp::Xor => Some(l ^ r),
                        HirBinaryOp::LeftShift => Some(l << r),
                        HirBinaryOp::RightShift => Some(l >> r),
                        _ => None,
                    };
                    if let Some(val) = folded {
                        return HirExpression::Literal(HirLiteral::Integer(val));
                    }
                }
                HirExpression::Binary(HirBinaryExpr {
                    left: Box::new(left),
                    op: bin.op.clone(),
                    right: Box::new(right),
                    is_trait_op: bin.is_trait_op,
                    impl_style: ImplStyle::default(),
                })
            }
            HirExpression::Unary(un) => HirExpression::Unary(HirUnaryExpr {
                op: un.op.clone(),
                operand: Box::new(Self::substitute_in_expr(
                    &un.operand,
                    var_id,
                    var_name,
                    value,
                )),
            }),
            HirExpression::Index(base, idx) => HirExpression::Index(
                Box::new(Self::substitute_in_expr(base, var_id, var_name, value)),
                Box::new(Self::substitute_in_expr(idx, var_id, var_name, value)),
            ),
            HirExpression::Range(base, lo, hi) => HirExpression::Range(
                Box::new(Self::substitute_in_expr(base, var_id, var_name, value)),
                Box::new(Self::substitute_in_expr(lo, var_id, var_name, value)),
                Box::new(Self::substitute_in_expr(hi, var_id, var_name, value)),
            ),
            HirExpression::Cast(cast) => HirExpression::Cast(HirCastExpr {
                expr: Box::new(Self::substitute_in_expr(
                    &cast.expr, var_id, var_name, value,
                )),
                target_type: cast.target_type.clone(),
            }),
            HirExpression::Call(call) => HirExpression::Call(HirCallExpr {
                function: call.function.clone(),
                type_args: call.type_args.clone(),
                named_type_args: call.named_type_args.clone(),
                args: call
                    .args
                    .iter()
                    .map(|a| Self::substitute_in_expr(a, var_id, var_name, value))
                    .collect(),
                impl_style: call.impl_style,
            }),
            HirExpression::If(if_expr) => HirExpression::If(HirIfExpr {
                condition: Box::new(Self::substitute_in_expr(
                    &if_expr.condition,
                    var_id,
                    var_name,
                    value,
                )),
                then_expr: Box::new(Self::substitute_in_expr(
                    &if_expr.then_expr,
                    var_id,
                    var_name,
                    value,
                )),
                else_expr: Box::new(Self::substitute_in_expr(
                    &if_expr.else_expr,
                    var_id,
                    var_name,
                    value,
                )),
            }),
            HirExpression::Ternary {
                condition,
                true_expr,
                false_expr,
            } => HirExpression::Ternary {
                condition: Box::new(Self::substitute_in_expr(condition, var_id, var_name, value)),
                true_expr: Box::new(Self::substitute_in_expr(true_expr, var_id, var_name, value)),
                false_expr: Box::new(Self::substitute_in_expr(
                    false_expr, var_id, var_name, value,
                )),
            },
            HirExpression::Concat(exprs) => HirExpression::Concat(
                exprs
                    .iter()
                    .map(|e| Self::substitute_in_expr(e, var_id, var_name, value))
                    .collect(),
            ),
            HirExpression::TupleLiteral(exprs) => HirExpression::TupleLiteral(
                exprs
                    .iter()
                    .map(|e| Self::substitute_in_expr(e, var_id, var_name, value))
                    .collect(),
            ),
            HirExpression::ArrayLiteral(exprs) => HirExpression::ArrayLiteral(
                exprs
                    .iter()
                    .map(|e| Self::substitute_in_expr(e, var_id, var_name, value))
                    .collect(),
            ),
            HirExpression::ArrayRepeat { value: val, count } => HirExpression::ArrayRepeat {
                value: Box::new(Self::substitute_in_expr(val, var_id, var_name, value)),
                count: Box::new(Self::substitute_in_expr(count, var_id, var_name, value)),
            },
            HirExpression::FieldAccess { base, field } => HirExpression::FieldAccess {
                base: Box::new(Self::substitute_in_expr(base, var_id, var_name, value)),
                field: field.clone(),
            },
            HirExpression::StructLiteral(lit) => HirExpression::StructLiteral(HirStructLiteral {
                type_name: lit.type_name.clone(),
                generic_args: lit
                    .generic_args
                    .iter()
                    .map(|e| Self::substitute_in_expr(e, var_id, var_name, value))
                    .collect(),
                fields: lit
                    .fields
                    .iter()
                    .map(|f| HirStructFieldInit {
                        name: f.name.clone(),
                        value: Self::substitute_in_expr(&f.value, var_id, var_name, value),
                    })
                    .collect(),
            }),
            HirExpression::Match(match_expr) => HirExpression::Match(HirMatchExpr {
                expr: Box::new(Self::substitute_in_expr(
                    &match_expr.expr,
                    var_id,
                    var_name,
                    value,
                )),
                arms: match_expr
                    .arms
                    .iter()
                    .map(|arm| HirMatchArmExpr {
                        pattern: arm.pattern.clone(),
                        guard: arm
                            .guard
                            .as_ref()
                            .map(|g| Self::substitute_in_expr(g, var_id, var_name, value)),
                        expr: Self::substitute_in_expr(&arm.expr, var_id, var_name, value),
                    })
                    .collect(),
                mux_style: match_expr.mux_style,
            }),
            HirExpression::Block {
                statements,
                result_expr,
            } => HirExpression::Block {
                statements: statements
                    .iter()
                    .map(|s| Self::substitute_in_stmt(s, var_id, var_name, value))
                    .collect(),
                result_expr: Box::new(Self::substitute_in_expr(
                    result_expr,
                    var_id,
                    var_name,
                    value,
                )),
            },
            // Leaf nodes: Literal, Signal, Port, Constant, other GenericParam, EnumVariant, AssociatedConstant
            _ => expr.clone(),
        }
    }

    /// Substitute all occurrences of an iterator variable in an HIR lvalue.
    pub(crate) fn substitute_in_lvalue(
        lvalue: &HirLValue,
        var_id: VariableId,
        var_name: &str,
        value: i64,
    ) -> HirLValue {
        match lvalue {
            HirLValue::Index(base, idx) => HirLValue::Index(
                Box::new(Self::substitute_in_lvalue(base, var_id, var_name, value)),
                Self::substitute_in_expr(idx, var_id, var_name, value),
            ),
            HirLValue::Range(base, lo, hi) => HirLValue::Range(
                Box::new(Self::substitute_in_lvalue(base, var_id, var_name, value)),
                Self::substitute_in_expr(lo, var_id, var_name, value),
                Self::substitute_in_expr(hi, var_id, var_name, value),
            ),
            HirLValue::FieldAccess { base, field } => HirLValue::FieldAccess {
                base: Box::new(Self::substitute_in_lvalue(base, var_id, var_name, value)),
                field: field.clone(),
            },
            _ => lvalue.clone(),
        }
    }

    /// Substitute all occurrences of an iterator variable in an HIR statement.
    fn substitute_in_stmt(
        stmt: &HirStatement,
        var_id: VariableId,
        var_name: &str,
        value: i64,
    ) -> HirStatement {
        match stmt {
            HirStatement::Assignment(assign) => HirStatement::Assignment(HirAssignment {
                id: assign.id,
                lhs: Self::substitute_in_lvalue(&assign.lhs, var_id, var_name, value),
                assignment_type: assign.assignment_type.clone(),
                rhs: Self::substitute_in_expr(&assign.rhs, var_id, var_name, value),
                comments: assign.comments.clone(),
            }),
            HirStatement::If(if_stmt) => HirStatement::If(HirIfStatement {
                condition: Self::substitute_in_expr(&if_stmt.condition, var_id, var_name, value),
                then_statements: if_stmt
                    .then_statements
                    .iter()
                    .map(|s| Self::substitute_in_stmt(s, var_id, var_name, value))
                    .collect(),
                else_statements: if_stmt.else_statements.as_ref().map(|stmts| {
                    stmts
                        .iter()
                        .map(|s| Self::substitute_in_stmt(s, var_id, var_name, value))
                        .collect()
                }),
                mux_style: if_stmt.mux_style,
            }),
            HirStatement::Match(match_stmt) => HirStatement::Match(HirMatchStatement {
                expr: Self::substitute_in_expr(&match_stmt.expr, var_id, var_name, value),
                arms: match_stmt
                    .arms
                    .iter()
                    .map(|arm| HirMatchArm {
                        pattern: arm.pattern.clone(),
                        guard: arm
                            .guard
                            .as_ref()
                            .map(|g| Self::substitute_in_expr(g, var_id, var_name, value)),
                        statements: arm
                            .statements
                            .iter()
                            .map(|s| Self::substitute_in_stmt(s, var_id, var_name, value))
                            .collect(),
                    })
                    .collect(),
                mux_style: match_stmt.mux_style,
            }),
            HirStatement::Let(let_stmt) => HirStatement::Let(HirLetStatement {
                is_placeholder: let_stmt.is_placeholder,
                id: let_stmt.id,
                name: let_stmt.name.clone(),
                mutable: let_stmt.mutable,
                var_type: let_stmt.var_type.clone(),
                value: Self::substitute_in_expr(&let_stmt.value, var_id, var_name, value),
            }),
            HirStatement::Return(Some(expr)) => HirStatement::Return(Some(
                Self::substitute_in_expr(expr, var_id, var_name, value),
            )),
            HirStatement::Expression(expr) => {
                HirStatement::Expression(Self::substitute_in_expr(expr, var_id, var_name, value))
            }
            HirStatement::For(for_stmt) => HirStatement::For(HirForStatement {
                id: for_stmt.id,
                iterator: for_stmt.iterator.clone(),
                iterator_var_id: for_stmt.iterator_var_id,
                range: HirRange {
                    start: Self::substitute_in_expr(&for_stmt.range.start, var_id, var_name, value),
                    end: Self::substitute_in_expr(&for_stmt.range.end, var_id, var_name, value),
                    inclusive: for_stmt.range.inclusive,
                    step: for_stmt
                        .range
                        .step
                        .as_ref()
                        .map(|s| Box::new(Self::substitute_in_expr(s, var_id, var_name, value))),
                },
                body: for_stmt
                    .body
                    .iter()
                    .map(|s| Self::substitute_in_stmt(s, var_id, var_name, value))
                    .collect(),
                unroll: for_stmt.unroll.clone(),
            }),
            HirStatement::Block(stmts) => HirStatement::Block(
                stmts
                    .iter()
                    .map(|s| Self::substitute_in_stmt(s, var_id, var_name, value))
                    .collect(),
            ),
            HirStatement::Assert(assert_stmt) => HirStatement::Assert(HirAssertStatement {
                id: assert_stmt.id,
                condition: Self::substitute_in_expr(
                    &assert_stmt.condition,
                    var_id,
                    var_name,
                    value,
                ),
                message: assert_stmt.message.clone(),
                severity: assert_stmt.severity.clone(),
            }),
            HirStatement::Assume(assume_stmt) => HirStatement::Assume(HirAssumeStatement {
                id: assume_stmt.id,
                condition: Self::substitute_in_expr(
                    &assume_stmt.condition,
                    var_id,
                    var_name,
                    value,
                ),
                message: assume_stmt.message.clone(),
            }),
            _ => stmt.clone(),
        }
    }

    /// Try to evaluate a constant expression at compile time
    fn try_eval_const_expr(&self, expr: &HirExpression) -> Option<i64> {
        // AUDIT-2 #8: resolve constant references through the value table
        if let HirExpression::Constant(id) = expr {
            let value = self.constant_value_exprs.get(id)?.clone();
            return self.try_eval_const_expr(&value);
        }
        match expr {
            HirExpression::Binary(bin) => {
                // Recurse through self so const references in operands
                // resolve; then apply the operator directly.
                let left = self.try_eval_const_expr(&bin.left)?;
                let right = self.try_eval_const_expr(&bin.right)?;
                match bin.op {
                    HirBinaryOp::Add | HirBinaryOp::WidenAdd => Some(left + right),
                    HirBinaryOp::Sub => Some(left - right),
                    HirBinaryOp::Mul => Some(left * right),
                    HirBinaryOp::Div if right != 0 => Some(left / right),
                    HirBinaryOp::Mod if right != 0 => Some(left % right),
                    HirBinaryOp::Equal => Some((left == right) as i64),
                    HirBinaryOp::NotEqual => Some((left != right) as i64),
                    HirBinaryOp::Less => Some((left < right) as i64),
                    HirBinaryOp::LessEqual => Some((left <= right) as i64),
                    HirBinaryOp::Greater => Some((left > right) as i64),
                    HirBinaryOp::GreaterEqual => Some((left >= right) as i64),
                    HirBinaryOp::And => Some(left & right),
                    HirBinaryOp::Or => Some(left | right),
                    HirBinaryOp::Xor => Some(left ^ right),
                    HirBinaryOp::LogicalAnd => Some((left != 0 && right != 0) as i64),
                    HirBinaryOp::LogicalOr => Some((left != 0 || right != 0) as i64),
                    _ => None,
                }
            }
            _ => Self::eval_const_expr_impl(expr),
        }
    }

    /// Implementation of constant expression evaluation (static to avoid only_used_in_recursion warning)
    fn eval_const_expr_impl(expr: &HirExpression) -> Option<i64> {
        match expr {
            HirExpression::Literal(HirLiteral::Integer(n)) => Some(*n as i64),
            HirExpression::Literal(_) => None,
            HirExpression::Binary(bin) => {
                let left = Self::eval_const_expr_impl(&bin.left)?;
                let right = Self::eval_const_expr_impl(&bin.right)?;
                match bin.op {
                    HirBinaryOp::Add | HirBinaryOp::WidenAdd => Some(left + right),
                    HirBinaryOp::Sub => Some(left - right),
                    HirBinaryOp::Mul => Some(left * right),
                    HirBinaryOp::Div => {
                        if right != 0 {
                            Some(left / right)
                        } else {
                            None
                        }
                    }
                    HirBinaryOp::Mod => {
                        if right != 0 {
                            Some(left % right)
                        } else {
                            None
                        }
                    }
                    HirBinaryOp::Equal => Some(if left == right { 1 } else { 0 }),
                    HirBinaryOp::NotEqual => Some(if left != right { 1 } else { 0 }),
                    HirBinaryOp::Less => Some(if left < right { 1 } else { 0 }),
                    HirBinaryOp::LessEqual => Some(if left <= right { 1 } else { 0 }),
                    HirBinaryOp::Greater => Some(if left > right { 1 } else { 0 }),
                    HirBinaryOp::GreaterEqual => Some(if left >= right { 1 } else { 0 }),
                    HirBinaryOp::LogicalAnd => Some(if left != 0 && right != 0 { 1 } else { 0 }),
                    HirBinaryOp::LogicalOr => Some(if left != 0 || right != 0 { 1 } else { 0 }),
                    HirBinaryOp::And => Some(left & right),
                    HirBinaryOp::Or => Some(left | right),
                    HirBinaryOp::Xor => Some(left ^ right),
                    HirBinaryOp::LeftShift => Some(left << right),
                    HirBinaryOp::RightShift => Some(left >> right),
                }
            }
            HirExpression::Unary(un) => {
                let operand = Self::eval_const_expr_impl(&un.operand)?;
                match un.op {
                    HirUnaryOp::Negate => Some(-operand),
                    HirUnaryOp::Not => Some(if operand == 0 { 1 } else { 0 }),
                    HirUnaryOp::BitwiseNot => Some(!operand),
                    _ => None,
                }
            }
            _ => None,
        }
    }

    /// Build a generate if statement from a GenerateIfStmt node
    fn build_generate_if_statement(&mut self, node: &SyntaxNode) -> Option<HirStatement> {
        trace!("[build_generate_if_statement] Starting");

        let preserve_mode = self.pending_preserve_generate.take().unwrap_or(false);

        // Find the condition expression
        let condition_node = node.children().find(|c| {
            matches!(
                c.kind(),
                SyntaxKind::LiteralExpr
                    | SyntaxKind::IdentExpr
                    | SyntaxKind::BinaryExpr
                    | SyntaxKind::UnaryExpr
                    | SyntaxKind::ParenExpr
            )
        })?;
        let condition = self.build_expression(&condition_node)?;

        // Build then and else branches
        let mut then_stmts = Vec::new();
        let mut else_stmts = Vec::new();
        let mut in_then = false;
        let mut in_else = false;
        let mut brace_depth = 0;

        for child in node.children_with_tokens() {
            match &child {
                rowan::NodeOrToken::Token(t) if t.kind() == SyntaxKind::LBrace => {
                    brace_depth += 1;
                    if brace_depth == 1 && !in_else {
                        in_then = true;
                    }
                }
                rowan::NodeOrToken::Token(t) if t.kind() == SyntaxKind::RBrace => {
                    brace_depth -= 1;
                    if brace_depth == 0 {
                        in_then = false;
                    }
                }
                rowan::NodeOrToken::Token(t) if t.kind() == SyntaxKind::ElseKw => {
                    in_else = true;
                }
                rowan::NodeOrToken::Node(n) if in_then && brace_depth == 1 => {
                    if let Some(stmt) = self.build_statement(n) {
                        then_stmts.push(stmt);
                    }
                }
                rowan::NodeOrToken::Node(n) if in_else && brace_depth == 1 => {
                    if let Some(stmt) = self.build_statement(n) {
                        else_stmts.push(stmt);
                    }
                }
                _ => {}
            }
        }

        if preserve_mode {
            // Preserve mode: return HirGenerateIf for Verilog generate block
            Some(HirStatement::GenerateIf(HirGenerateIf {
                condition,
                then_body: HirGenerateBody {
                    signals: Vec::new(),
                    variables: Vec::new(),
                    constants: Vec::new(),
                    instances: Vec::new(),
                    event_blocks: Vec::new(),
                    assignments: Vec::new(),
                    generate_stmts: then_stmts,
                },
                else_body: if else_stmts.is_empty() {
                    None
                } else {
                    Some(HirGenerateBody {
                        signals: Vec::new(),
                        variables: Vec::new(),
                        constants: Vec::new(),
                        instances: Vec::new(),
                        event_blocks: Vec::new(),
                        assignments: Vec::new(),
                        generate_stmts: else_stmts,
                    })
                },
                mode: GenerateMode::Preserve,
            }))
        } else {
            // Elaboration mode: try to evaluate condition at compile time
            if let Some(cond_val) = self.try_eval_const_bool(&condition) {
                let selected_stmts = if cond_val { then_stmts } else { else_stmts };
                if selected_stmts.is_empty() {
                    None
                } else if selected_stmts.len() == 1 {
                    Some(selected_stmts.into_iter().next().unwrap())
                } else {
                    Some(HirStatement::Block(selected_stmts))
                }
            } else {
                self.errors.push(HirError {
                    message: "generate if condition must be evaluable at compile time".to_string(),
                    span: self.make_span(&condition_node),
                });
                None
            }
        }
    }

    /// Try to evaluate a boolean expression at compile time
    fn try_eval_const_bool(&self, expr: &HirExpression) -> Option<bool> {
        match expr {
            HirExpression::Literal(HirLiteral::Boolean(b)) => Some(*b),
            // AUDIT-2 #8: `generate if ENABLE_PIPELINE` — a bare reference
            // to `const X: bool = ...` fell to the None arm, the error was
            // only PUSHED (not fatal), and the whole generate-if silently
            // vanished (caught downstream as an undriven output).
            HirExpression::Constant(id) => {
                let value = self.constant_value_exprs.get(id)?.clone();
                self.try_eval_const_bool(&value)
                    .or_else(|| self.try_eval_const_expr(&value).map(|v| v != 0))
            }
            HirExpression::Binary(bin) => match bin.op {
                HirBinaryOp::Equal => {
                    let left = self.try_eval_const_expr(&bin.left)?;
                    let right = self.try_eval_const_expr(&bin.right)?;
                    Some(left == right)
                }
                HirBinaryOp::NotEqual => {
                    let left = self.try_eval_const_expr(&bin.left)?;
                    let right = self.try_eval_const_expr(&bin.right)?;
                    Some(left != right)
                }
                HirBinaryOp::Less => {
                    let left = self.try_eval_const_expr(&bin.left)?;
                    let right = self.try_eval_const_expr(&bin.right)?;
                    Some(left < right)
                }
                HirBinaryOp::LessEqual => {
                    let left = self.try_eval_const_expr(&bin.left)?;
                    let right = self.try_eval_const_expr(&bin.right)?;
                    Some(left <= right)
                }
                HirBinaryOp::Greater => {
                    let left = self.try_eval_const_expr(&bin.left)?;
                    let right = self.try_eval_const_expr(&bin.right)?;
                    Some(left > right)
                }
                HirBinaryOp::GreaterEqual => {
                    let left = self.try_eval_const_expr(&bin.left)?;
                    let right = self.try_eval_const_expr(&bin.right)?;
                    Some(left >= right)
                }
                HirBinaryOp::And => {
                    let left = self.try_eval_const_bool(&bin.left)?;
                    let right = self.try_eval_const_bool(&bin.right)?;
                    Some(left && right)
                }
                HirBinaryOp::Or => {
                    let left = self.try_eval_const_bool(&bin.left)?;
                    let right = self.try_eval_const_bool(&bin.right)?;
                    Some(left || right)
                }
                _ => None,
            },
            HirExpression::Unary(un) if matches!(un.op, HirUnaryOp::Not) => {
                let operand = self.try_eval_const_bool(&un.operand)?;
                Some(!operand)
            }
            _ => None,
        }
    }

    /// Build a generate match statement from a GenerateMatchStmt node
    fn build_generate_match_statement(&mut self, node: &SyntaxNode) -> Option<HirStatement> {
        trace!("[build_generate_match_statement] Starting");

        let preserve_mode = self.pending_preserve_generate.take().unwrap_or(false);

        // Find the match expression
        let expr_node = node.children().find(|c| {
            matches!(
                c.kind(),
                SyntaxKind::LiteralExpr
                    | SyntaxKind::IdentExpr
                    | SyntaxKind::BinaryExpr
                    | SyntaxKind::UnaryExpr
                    | SyntaxKind::ParenExpr
            )
        })?;
        let match_expr = self.build_expression(&expr_node)?;

        // Build match arms
        let mut arms = Vec::new();
        for child in node.children() {
            if child.kind() == SyntaxKind::MatchArm {
                if let Some(arm) = self.build_generate_match_arm(&child) {
                    arms.push(arm);
                }
            }
        }

        if preserve_mode {
            // Preserve mode: return HirGenerateMatch for Verilog generate case
            Some(HirStatement::GenerateMatch(HirGenerateMatch {
                expr: match_expr,
                arms: arms
                    .into_iter()
                    .map(|(pattern, stmts)| HirGenerateArm {
                        pattern,
                        body: HirGenerateBody {
                            signals: Vec::new(),
                            variables: Vec::new(),
                            constants: Vec::new(),
                            instances: Vec::new(),
                            event_blocks: Vec::new(),
                            assignments: Vec::new(),
                            generate_stmts: stmts,
                        },
                    })
                    .collect(),
                mode: GenerateMode::Preserve,
            }))
        } else {
            // Elaboration mode: try to evaluate match expression at compile time
            if let Some(match_val) = self.try_eval_const_expr(&match_expr) {
                // Find matching arm
                for (pattern, stmts) in arms {
                    if self.pattern_matches(&pattern, match_val) {
                        if stmts.is_empty() {
                            return None;
                        } else if stmts.len() == 1 {
                            return Some(stmts.into_iter().next().unwrap());
                        } else {
                            return Some(HirStatement::Block(stmts));
                        }
                    }
                }
                None
            } else {
                self.errors.push(HirError {
                    message: "generate match expression must be evaluable at compile time"
                        .to_string(),
                    span: self.make_span(&expr_node),
                });
                None
            }
        }
    }

    /// Build a generate match arm
    fn build_generate_match_arm(
        &mut self,
        node: &SyntaxNode,
    ) -> Option<(HirPattern, Vec<HirStatement>)> {
        // Get the pattern
        let pattern_node = node.children().find(|c| {
            matches!(
                c.kind(),
                SyntaxKind::LiteralPattern | SyntaxKind::IdentPattern | SyntaxKind::WildcardPattern
            )
        })?;
        let pattern = self.build_pattern(&pattern_node)?;

        // Get the arm body statements
        let mut stmts = Vec::new();
        let mut in_body = false;
        for child in node.children_with_tokens() {
            match &child {
                rowan::NodeOrToken::Token(t) if t.kind() == SyntaxKind::LBrace => {
                    in_body = true;
                }
                rowan::NodeOrToken::Token(t) if t.kind() == SyntaxKind::RBrace => {
                    in_body = false;
                }
                rowan::NodeOrToken::Node(n) if in_body => {
                    if let Some(stmt) = self.build_statement(n) {
                        stmts.push(stmt);
                    }
                }
                _ => {}
            }
        }

        Some((pattern, stmts))
    }

    /// Check if a pattern matches a value (for compile-time evaluation)
    fn pattern_matches(&self, pattern: &HirPattern, value: i64) -> bool {
        match pattern {
            HirPattern::Literal(HirLiteral::Integer(n)) => *n as i64 == value,
            HirPattern::Literal(_) => false,
            HirPattern::Wildcard => true,
            HirPattern::Variable(_) => true, // Variable patterns always match
            _ => false,
        }
    }

    /// Build let statement(s) from a LetStmt node, handling tuple destructuring
    /// Returns a vector of statements (single for simple let, multiple for tuple destructuring)
    fn build_let_statements_from_node(&mut self, node: &SyntaxNode) -> Vec<HirStatement> {
        // Check if this is a tuple pattern
        if let Some(pattern_node) = node
            .children()
            .find(|n| n.kind() == SyntaxKind::TuplePattern)
        {
            return self.build_tuple_destructuring(node, &pattern_node);
        }

        // Simple identifier pattern - delegate to original function
        if let Some(let_stmt) = self.build_let_statement(node) {
            vec![HirStatement::Let(let_stmt)]
        } else {
            // A `let` that cannot be built would otherwise vanish, and every later use of its
            // name reports an undefined identifier far from the cause.
            let name = node
                .descendants_with_tokens()
                .filter_map(|elem| elem.into_token())
                .find(|t| t.kind() == SyntaxKind::Ident)
                .map(|t| t.text().to_string())
                .unwrap_or_default();
            self.errors.push(HirError {
                message: format!("cannot build the value of `let {name}`"),
                span: self.make_span(node),
            });
            Vec::new()
        }
    }

    /// Build tuple destructuring: let (a, b, c) = expr
    /// Expands to: let _tmp = expr; let a = _tmp.0; let b = _tmp.1; let c = _tmp.2;
    fn build_tuple_destructuring(
        &mut self,
        let_node: &SyntaxNode,
        pattern_node: &SyntaxNode,
    ) -> Vec<HirStatement> {
        let mut statements = Vec::new();

        // Extract mutability flag (Bug #78 fix)
        // For tuple destructuring, all variables inherit the mutability from the let statement
        let mutable = let_node
            .children_with_tokens()
            .filter_map(|elem| elem.into_token())
            .any(|t| t.kind() == SyntaxKind::MutKw);

        // Extract variable names from tuple pattern
        let var_names: Vec<String> = pattern_node
            .children()
            .filter(|n| n.kind() == SyntaxKind::IdentPattern)
            .filter_map(|n| {
                n.children_with_tokens()
                    .filter_map(|elem| elem.into_token())
                    .find(|t| t.kind() == SyntaxKind::Ident)
                    .map(|t| t.text().to_string())
            })
            .collect();

        if var_names.is_empty() {
            return statements;
        }

        // Extract the initializer expression
        let expr_children: Vec<_> = let_node
            .children()
            .filter(|n| {
                matches!(
                    n.kind(),
                    SyntaxKind::LiteralExpr
                        | SyntaxKind::IdentExpr
                        | SyntaxKind::BinaryExpr
                        | SyntaxKind::UnaryExpr
                        | SyntaxKind::CallExpr
                        | SyntaxKind::IndexExpr
                        | SyntaxKind::FieldExpr
                        | SyntaxKind::ParenExpr
                        | SyntaxKind::IfExpr
                        | SyntaxKind::MatchExpr
                        | SyntaxKind::TupleExpr
                        | SyntaxKind::CastExpr // CRITICAL FIX (Bug #38): Support cast expressions in tuple destructuring
                )
            })
            .collect();

        let value_node = expr_children
            .iter()
            .find(|n| n.kind() == SyntaxKind::BinaryExpr)
            .or_else(|| {
                expr_children
                    .iter()
                    .find(|n| n.kind() == SyntaxKind::UnaryExpr)
            })
            .or_else(|| {
                expr_children
                    .iter()
                    .find(|n| n.kind() == SyntaxKind::CallExpr)
            })
            .or_else(|| expr_children.last());

        let Some(value) = value_node.and_then(|n| self.build_expression(n)) else {
            return statements;
        };

        // Extract optional type annotation (will be a tuple type)
        let tuple_type = let_node
            .children()
            .find(|n| n.kind() == SyntaxKind::TupleType)
            .map(|n| self.extract_hir_type(&n));

        // Create temporary variable for the tuple expression
        let tmp_id = self.next_variable_id();
        let tmp_name = format!("_tuple_tmp_{}", tmp_id.0);

        // Infer or use explicit tuple type
        let tmp_type = if let Some(HirType::Tuple(element_types)) = tuple_type {
            HirType::Tuple(element_types.clone())
        } else {
            // Try to infer type from RHS expression
            // If RHS is a tuple literal, we can infer from the number of elements
            if let HirExpression::TupleLiteral(ref elements) = value {
                // Create tuple type with placeholders matching element count
                // Type inference will refine these later
                let element_types = vec![HirType::Nat(32); elements.len()];
                HirType::Tuple(element_types)
            } else if let HirExpression::Variable(var_id) = value {
                // If RHS is a variable, look up its type from the variable_types map
                let var_type = self
                    .symbols
                    .variable_types
                    .get(&var_id)
                    .cloned()
                    .unwrap_or_else(|| {
                        // Fallback: Create tuple type with Nat(32) placeholders
                        let element_types = vec![HirType::Nat(32); var_names.len()];
                        HirType::Tuple(element_types)
                    });
                var_type
            } else if let HirExpression::Call(ref call_expr) = value {
                // BUG FIX #69: If RHS is a function call, look up its return type from function_return_types
                let func_return_type = self
                    .symbols
                    .function_return_types
                    .get(&call_expr.function)
                    .cloned()
                    .unwrap_or_else(|| {
                        // Fallback: Create tuple type with Nat(32) placeholders
                        let element_types = vec![HirType::Nat(32); var_names.len()];
                        HirType::Tuple(element_types)
                    });
                func_return_type
            } else {
                // Fallback: Create tuple type with Nat(32) placeholders for each element
                let element_types = vec![HirType::Nat(32); var_names.len()];
                HirType::Tuple(element_types)
            }
        };

        // Register temporary variable
        self.symbols.variables.insert(tmp_name.clone(), tmp_id);
        self.symbols
            .add_to_scope(&tmp_name, SymbolId::Variable(tmp_id));
        // Register type for type inference
        self.symbols.variable_types.insert(tmp_id, tmp_type.clone());

        // Create let statement for temporary: let _tuple_tmp_N = expr
        statements.push(HirStatement::Let(HirLetStatement {
            is_placeholder: false,
            id: tmp_id,
            name: tmp_name.clone(),
            mutable, // Inherit mutability from original let statement
            var_type: tmp_type.clone(),
            value,
        }));

        // Create let statements for each tuple element: let a = _tuple_tmp_N.0
        for (index, var_name) in var_names.iter().enumerate() {
            let var_id = self.next_variable_id();

            // Determine element type from tuple type if available
            let element_type = if let HirType::Tuple(ref element_types) = tmp_type {
                element_types
                    .get(index)
                    .cloned()
                    .unwrap_or(HirType::Nat(32))
            } else {
                HirType::Nat(32)
            };

            // DEBUG: Log element type assignment for tuple destructuring

            // Create field access expression: _tuple_tmp_N.index
            let field_access = HirExpression::FieldAccess {
                base: Box::new(HirExpression::Variable(tmp_id)),
                field: index.to_string(),
            };

            // Register variable in symbol table
            self.symbols.variables.insert(var_name.clone(), var_id);
            self.symbols
                .add_to_scope(var_name, SymbolId::Variable(var_id));
            // Register type for type inference
            self.symbols
                .variable_types
                .insert(var_id, element_type.clone());

            // Create let statement: let var = _tuple_tmp_N.index
            statements.push(HirStatement::Let(HirLetStatement {
                is_placeholder: false,
                id: var_id,
                name: var_name.clone(),
                mutable, // Inherit mutability from original let statement
                var_type: element_type,
                value: field_access,
            }));
        }

        statements
    }

    /// Build simple let statement (single identifier pattern)
    /// TRIAGE #15: does this let/var declaration carry an explicit type
    /// annotation? (Mirrors build_let_statement's explicit_type detection.)
    fn node_has_type_annotation(node: &SyntaxNode) -> bool {
        node.children().any(|n| {
            matches!(
                n.kind(),
                SyntaxKind::TypeAnnotation
                    | SyntaxKind::BitType
                    | SyntaxKind::LogicType
                    | SyntaxKind::IntType
                    | SyntaxKind::NatType
                    | SyntaxKind::CustomType
                    | SyntaxKind::ArrayType
                    | SyntaxKind::TupleType
            )
        })
    }

    fn build_let_statement(&mut self, node: &SyntaxNode) -> Option<HirLetStatement> {
        // Extract mutability flag (Bug #78 fix)
        let mutable = node
            .children_with_tokens()
            .filter_map(|elem| elem.into_token())
            .any(|t| t.kind() == SyntaxKind::MutKw);

        // Extract variable name - look for IdentPattern first, then fallback to bare Ident
        let name = node
            .children()
            .find(|n| n.kind() == SyntaxKind::IdentPattern)
            .and_then(|pattern_node| {
                pattern_node
                    .children_with_tokens()
                    .filter_map(|elem| elem.into_token())
                    .find(|t| t.kind() == SyntaxKind::Ident)
                    .map(|t| t.text().to_string())
            })
            .or_else(|| {
                // Fallback: look for direct Ident token (legacy behavior)
                node.children_with_tokens()
                    .filter_map(|elem| elem.into_token())
                    .find(|t| t.kind() == SyntaxKind::Ident)
                    .map(|t| t.text().to_string())
            });
        let name = name?;

        // Extract optional type annotation
        let explicit_type = node
            .children()
            .find(|n| {
                matches!(
                    n.kind(),
                    SyntaxKind::TypeAnnotation
                        | SyntaxKind::BitType
                        | SyntaxKind::LogicType
                        | SyntaxKind::IntType
                        | SyntaxKind::NatType
                        | SyntaxKind::CustomType
                        | SyntaxKind::ArrayType
                        | SyntaxKind::TupleType
                )
            })
            .map(|n| self.extract_hir_type(&n));

        // Extract initializer expression
        // For "let x = a + b", the parser may create multiple expression children:
        // IdentExpr(a), BinaryExpr(+ b), etc. We want the complete expression,
        // which is typically the LAST expression child or a BinaryExpr/UnaryExpr.
        // Priority: BinaryExpr > UnaryExpr > other expressions
        let expr_children: Vec<_> = node
            .children()
            .filter(|n| {
                matches!(
                    n.kind(),
                    SyntaxKind::LiteralExpr
                        | SyntaxKind::IdentExpr
                        | SyntaxKind::BinaryExpr
                        | SyntaxKind::UnaryExpr
                        | SyntaxKind::CallExpr
                        | SyntaxKind::IndexExpr
                        | SyntaxKind::FieldExpr
                        | SyntaxKind::ParenExpr
                        | SyntaxKind::IfExpr
                        | SyntaxKind::MatchExpr
                        | SyntaxKind::TupleExpr
                        | SyntaxKind::CastExpr // CRITICAL FIX (Bug #38): Support cast expressions in let bindings
                        | SyntaxKind::StructLiteral // BUG FIX #71: Support struct literal expressions in let bindings
                        | SyntaxKind::ArrayLiteral // BUG FIX #148: Support array/concat literals in let bindings
                        | SyntaxKind::ConcatExpr // BUG FIX #148: Support concat expressions in let bindings
                        | SyntaxKind::WithIntentExpr // Support 'with intent::' expressions
                )
            })
            .collect();

        let value_node = expr_children
            .iter()
            .find(|n| n.kind() == SyntaxKind::BinaryExpr)
            .or_else(|| {
                expr_children
                    .iter()
                    .find(|n| n.kind() == SyntaxKind::UnaryExpr)
            })
            .or_else(|| expr_children.last());

        // WORKAROUND for parser bug: When the value_node is a CastExpr, the parser may have
        // created the source expression as a SIBLING instead of a child of CastExpr.
        // For example: "let x = a as fp32" creates: LetStmt { IdentExpr(a), CastExpr(fp32) }
        // instead of: LetStmt { CastExpr { IdentExpr(a), TypeAnnotation(fp32) } }
        // If we detect this pattern, manually build the cast expression.
        let value = if let Some(vn) = value_node {
            if vn.kind() == SyntaxKind::CastExpr && expr_children.len() >= 2 {
                // Check if CastExpr has no child expression (only TypeAnnotation)
                let has_expr_child = vn.children().any(|n| {
                    matches!(
                        n.kind(),
                        SyntaxKind::LiteralExpr
                            | SyntaxKind::IdentExpr
                            | SyntaxKind::BinaryExpr
                            | SyntaxKind::UnaryExpr
                            | SyntaxKind::CallExpr
                            | SyntaxKind::FieldExpr
                            | SyntaxKind::IndexExpr
                            | SyntaxKind::PathExpr
                            | SyntaxKind::ParenExpr
                    )
                });

                if !has_expr_child {
                    // Parser Bug #43: CastExpr has no child expression, source is a sibling
                    // Find the expression that should be inside the cast (the one before CastExpr)
                    let cast_expr_pos = expr_children
                        .iter()
                        .position(|n| n.kind() == SyntaxKind::CastExpr);
                    if let Some(pos) = cast_expr_pos {
                        if pos > 0 {
                            let source_expr_node = &expr_children[pos - 1];

                            // Build the source expression and extract target type
                            // BUG #184 FIX: Use extract_hir_type for proper type resolution
                            self.build_expression(source_expr_node)
                                .and_then(|source_expr| {
                                    vn.children()
                                        .find(|n| n.kind() == SyntaxKind::TypeAnnotation)
                                        .map(|n| self.extract_hir_type(&n))
                                        .map(|target_type| {
                                            HirExpression::Cast(HirCastExpr {
                                                expr: Box::new(source_expr),
                                                target_type,
                                            })
                                        })
                                })
                        } else {
                            None
                        }
                    } else {
                        None
                    }
                } else {
                    self.build_expression(vn)
                }
            } else {
                self.build_expression(vn)
            }
        } else {
            None
        }?;

        // Allocate a variable ID for this let binding
        let id = self.next_variable_id();

        // Use explicit type if provided, otherwise infer from expression
        let var_type = explicit_type.unwrap_or_else(|| self.infer_expression_type(&value));

        // Register in symbol table so the variable can be resolved
        self.symbols.variables.insert(name.clone(), id);
        self.symbols.add_to_scope(&name, SymbolId::Variable(id));
        // Register type for type inference
        self.symbols.variable_types.insert(id, var_type.clone());

        Some(HirLetStatement {
            is_placeholder: false,
            id,
            name,
            mutable,
            var_type,
            value,
        })
    }

    /// The expression a `match` (statement or expression) examines: every
    /// expression node before the arm list. The parser emits postfix
    /// operations as siblings, so `match f3[1:0]` is IdentExpr(f3) followed by
    /// IndexExpr([1:0]); building only the first node matched against the
    /// whole of `f3`.
    fn build_match_scrutinee(&mut self, node: &SyntaxNode) -> Option<HirExpression> {
        let nodes: Vec<SyntaxNode> = node
            .children()
            .take_while(|n| n.kind() != SyntaxKind::MatchArmList)
            .filter(|n| {
                matches!(
                    n.kind(),
                    SyntaxKind::LiteralExpr
                        | SyntaxKind::IdentExpr
                        | SyntaxKind::BinaryExpr
                        | SyntaxKind::UnaryExpr
                        | SyntaxKind::CallExpr
                        | SyntaxKind::FieldExpr
                        | SyntaxKind::IndexExpr
                        | SyntaxKind::PathExpr
                        | SyntaxKind::ParenExpr
                        | SyntaxKind::IfExpr
                        | SyntaxKind::MatchExpr
                        | SyntaxKind::ConcatExpr
                        | SyntaxKind::CastExpr
                        // Tuple scrutinee: match (a == b, b == c) { (true, true) => ... }
                        // Omitting this silently dropped the entire enclosing
                        // assignment (the match built to None).
                        | SyntaxKind::TupleExpr
                )
            })
            .collect();
        match nodes.as_slice() {
            [] => None,
            [single] => self.build_expression(single),
            several => self.build_chained_rhs_expression(several),
        }
    }

    /// Build match statement
    fn build_match_statement(&mut self, node: &SyntaxNode) -> Option<HirMatchStatement> {
        let expr = self.build_match_scrutinee(node)?;

        // Build match arms from MATCH_ARM_LIST
        let mut arms = Vec::new();
        if let Some(arm_list) = node
            .children()
            .find(|n| n.kind() == SyntaxKind::MatchArmList)
        {
            for arm_node in arm_list
                .children()
                .filter(|n| n.kind() == SyntaxKind::MatchArm)
            {
                if let Some(arm) = self.build_match_arm(&arm_node) {
                    arms.push(arm);
                }
            }
        }

        // Use pending mux_style from attribute, then clear it
        let mux_style = self.pending_mux_style.take().unwrap_or_default();

        Some(HirMatchStatement {
            expr,
            arms,
            mux_style,
        })
    }

    /// Build match arm
    fn build_match_arm(&mut self, node: &SyntaxNode) -> Option<HirMatchArm> {
        // Find pattern — check for enum variant with payload (IdentPattern followed by TuplePattern)
        let pattern_nodes: Vec<_> = node
            .children()
            .filter(|n| {
                matches!(
                    n.kind(),
                    SyntaxKind::LiteralPattern
                        | SyntaxKind::IdentPattern
                        | SyntaxKind::WildcardPattern
                        | SyntaxKind::TuplePattern
                )
            })
            .collect();

        let pattern = if pattern_nodes.len() >= 2
            && pattern_nodes[0].kind() == SyntaxKind::IdentPattern
            && pattern_nodes[1].kind() == SyntaxKind::TuplePattern
        {
            // Enum variant with payload: State::Transfer(count)
            // IdentPattern has the path (State::Transfer), TuplePattern has bindings (count)
            let path_pattern = self.build_pattern(&pattern_nodes[0])?;
            if let HirPattern::Path(enum_name, variant_name) = path_pattern {
                // Build payload bindings from TuplePattern — extract variable names
                // and allocate VariableIds for them
                let mut bindings = Vec::new();
                for child in pattern_nodes[1].children() {
                    if child.kind() == SyntaxKind::IdentPattern {
                        // Extract the identifier name directly
                        let name = child
                            .children_with_tokens()
                            .filter_map(|e| {
                                e.as_token()
                                    .filter(|t| t.kind() == SyntaxKind::Ident)
                                    .map(|t| t.text().to_string())
                            })
                            .next();
                        if let Some(name) = name {
                            if name != "_" {
                                let var_id = self.next_variable_id();
                                bindings.push((name, var_id));
                            }
                        }
                    }
                }
                Some(HirPattern::TupleVariant(enum_name, variant_name, bindings))
            } else {
                Some(path_pattern)
            }
        } else if let Some(first) = pattern_nodes.first() {
            self.build_pattern(first)
        } else {
            None
        }?;

        // Find optional guard
        let guard = node
            .children()
            .find(|n| n.kind() == SyntaxKind::MatchGuard)
            .and_then(|guard_node| {
                // Find the expression inside the guard
                guard_node
                    .children()
                    .find(|n| {
                        matches!(
                            n.kind(),
                            SyntaxKind::LiteralExpr
                                | SyntaxKind::IdentExpr
                                | SyntaxKind::BinaryExpr
                                | SyntaxKind::UnaryExpr
                                | SyntaxKind::FieldExpr
                                | SyntaxKind::IndexExpr
                                | SyntaxKind::PathExpr
                                | SyntaxKind::ParenExpr
                                | SyntaxKind::IfExpr
                                | SyntaxKind::MatchExpr
                                | SyntaxKind::CallExpr
                                | SyntaxKind::ArrayLiteral
                        )
                    })
                    .and_then(|n| self.build_expression(&n))
            });

        // Register payload variable bindings from TupleVariant patterns
        // so they can be referenced in the arm body
        let has_payload_bindings;
        if let HirPattern::TupleVariant(_, _, ref bindings) = pattern {
            has_payload_bindings = !bindings.is_empty();
            if has_payload_bindings {
                self.symbols.enter_scope();
                for (name, var_id) in bindings {
                    self.symbols.variables.insert(name.clone(), *var_id);
                    self.symbols.add_to_scope(name, SymbolId::Variable(*var_id));
                }
            }
        } else {
            has_payload_bindings = false;
        }

        // Find statements or expression (after the arrow)
        // BUG FIX #147: Match arms can have either:
        // 1. A list of statements (for block-style arms)
        // 2. A single expression (for expression-style arms like `0 => a + b`)
        let mut statements = Vec::new();
        for child in node.children() {
            match child.kind() {
                SyntaxKind::AssignmentStmt
                | SyntaxKind::IfStmt
                | SyntaxKind::MatchStmt
                | SyntaxKind::BlockStmt => {
                    if let Some(stmt) = self.build_statement(&child) {
                        statements.push(stmt);
                    }
                }
                // BUG FIX #147: Handle expression arms (e.g., `0 => a + b`)
                // When the arm body is just an expression, wrap it in HirStatement::Expression
                SyntaxKind::LiteralExpr
                | SyntaxKind::IdentExpr
                | SyntaxKind::BinaryExpr
                | SyntaxKind::UnaryExpr
                | SyntaxKind::FieldExpr
                | SyntaxKind::IndexExpr
                | SyntaxKind::PathExpr
                | SyntaxKind::ParenExpr
                | SyntaxKind::IfExpr
                | SyntaxKind::MatchExpr
                | SyntaxKind::CallExpr
                | SyntaxKind::ArrayLiteral
                | SyntaxKind::BlockExpr => {
                    if let Some(expr) = self.build_expression(&child) {
                        // Wrap the expression as an Expression statement (implicit return)
                        statements.push(HirStatement::Expression(expr));
                    }
                }
                _ => {}
            }
        }

        // Pop payload variable scope if we pushed one
        if has_payload_bindings {
            self.symbols.exit_scope();
        }

        Some(HirMatchArm {
            pattern,
            guard,
            statements,
        })
    }

    /// Build flow statement
    fn build_flow_statement(&mut self, node: &SyntaxNode) -> Option<HirFlowStatement> {
        // Find the flow pipeline
        let pipeline = node
            .children()
            .find(|n| n.kind() == SyntaxKind::FlowPipeline)
            .and_then(|n| self.build_flow_pipeline(&n))?;

        Some(HirFlowStatement { pipeline })
    }

    /// Build flow pipeline
    fn build_flow_pipeline(&mut self, node: &SyntaxNode) -> Option<HirFlowPipeline> {
        // Find all pipeline stages
        let stage_nodes: Vec<_> = node
            .children()
            .filter(|n| n.kind() == SyntaxKind::PipelineStage)
            .collect();

        if stage_nodes.is_empty() {
            return None;
        }

        // Build the first stage
        let start = self.build_pipeline_stage(&stage_nodes[0])?;

        // Build remaining stages
        let mut stages = Vec::new();
        for stage_node in stage_nodes.iter().skip(1) {
            if let Some(stage) = self.build_pipeline_stage(stage_node) {
                stages.push(stage);
            }
        }

        Some(HirFlowPipeline { start, stages })
    }

    /// Build pipeline stage
    fn build_pipeline_stage(&mut self, node: &SyntaxNode) -> Option<HirPipelineStage> {
        for child in node.children() {
            match child.kind() {
                SyntaxKind::BlockStmt => {
                    let statements = self.build_statements(&child);
                    return Some(HirPipelineStage::Block(statements));
                }
                SyntaxKind::LiteralExpr
                | SyntaxKind::IdentExpr
                | SyntaxKind::BinaryExpr
                | SyntaxKind::UnaryExpr
                | SyntaxKind::FieldExpr
                | SyntaxKind::IndexExpr => {
                    if let Some(expr) = self.build_expression(&child) {
                        return Some(HirPipelineStage::Expression(expr));
                    }
                }
                _ => {}
            }
        }
        None
    }

    /// Build assert statement
    fn build_assert_statement(&mut self, node: &SyntaxNode) -> Option<HirAssertStatement> {
        let id = self.next_assertion_id();

        // Find the condition expression (first expression)
        let expressions: Vec<_> = node
            .children()
            .filter(|n| {
                matches!(
                    n.kind(),
                    SyntaxKind::LiteralExpr
                        | SyntaxKind::IdentExpr
                        | SyntaxKind::BinaryExpr
                        | SyntaxKind::UnaryExpr
                        | SyntaxKind::FieldExpr
                        | SyntaxKind::IndexExpr
                        | SyntaxKind::ParenExpr
                        | SyntaxKind::CallExpr
                        | SyntaxKind::IfExpr
                        | SyntaxKind::MatchExpr
                        | SyntaxKind::PathExpr
                )
            })
            .collect();

        let condition = if let Some(expr_node) = expressions.first() {
            self.build_expression(expr_node)?
        } else {
            // Default to a literal false if no condition is found
            HirExpression::Literal(HirLiteral::Boolean(false))
        };

        // Check for optional message (second expression)
        let message = if expressions.len() > 1 {
            if let Some(expr) = self.build_expression(&expressions[1]) {
                match expr {
                    HirExpression::Literal(HirLiteral::String(s)) => Some(s),
                    _ => None,
                }
            } else {
                None
            }
        } else {
            None
        };

        Some(HirAssertStatement {
            id,
            condition,
            message,
            severity: HirAssertionSeverity::Error, // Default severity
        })
    }

    /// Build assume macro statement (assume!(condition) or assume!(condition, "message"))
    fn build_assume_macro_statement(&mut self, node: &SyntaxNode) -> Option<HirAssumeStatement> {
        let id = self.next_assertion_id();

        // Find the condition expression (first expression)
        let expressions: Vec<_> = node
            .children()
            .filter(|n| {
                matches!(
                    n.kind(),
                    SyntaxKind::LiteralExpr
                        | SyntaxKind::IdentExpr
                        | SyntaxKind::BinaryExpr
                        | SyntaxKind::UnaryExpr
                        | SyntaxKind::FieldExpr
                        | SyntaxKind::IndexExpr
                        | SyntaxKind::ParenExpr
                        | SyntaxKind::CallExpr
                        | SyntaxKind::IfExpr
                        | SyntaxKind::MatchExpr
                        | SyntaxKind::PathExpr
                )
            })
            .collect();

        let condition = if let Some(expr_node) = expressions.first() {
            self.build_expression(expr_node)?
        } else {
            // Default to a literal false if no condition is found
            HirExpression::Literal(HirLiteral::Boolean(false))
        };

        // Check for optional message (second expression)
        let message = if expressions.len() > 1 {
            if let Some(expr) = self.build_expression(&expressions[1]) {
                match expr {
                    HirExpression::Literal(HirLiteral::String(s)) => Some(s),
                    _ => None,
                }
            } else {
                None
            }
        } else {
            None
        };

        Some(HirAssumeStatement {
            id,
            condition,
            message,
        })
    }

    /// Build cover macro statement (cover!(condition) or cover!(condition, "message"))
    fn build_cover_macro_statement(&mut self, node: &SyntaxNode) -> Option<HirCoverStatement> {
        let id = self.next_cover_id();

        // Find the condition expression (first expression)
        let expressions: Vec<_> = node
            .children()
            .filter(|n| {
                matches!(
                    n.kind(),
                    SyntaxKind::LiteralExpr
                        | SyntaxKind::IdentExpr
                        | SyntaxKind::BinaryExpr
                        | SyntaxKind::UnaryExpr
                        | SyntaxKind::FieldExpr
                        | SyntaxKind::IndexExpr
                        | SyntaxKind::ParenExpr
                        | SyntaxKind::CallExpr
                        | SyntaxKind::IfExpr
                        | SyntaxKind::MatchExpr
                        | SyntaxKind::PathExpr
                )
            })
            .collect();

        let condition = if let Some(expr_node) = expressions.first() {
            self.build_expression(expr_node)?
        } else {
            // Default to a literal false if no condition is found
            HirExpression::Literal(HirLiteral::Boolean(false))
        };

        // Check for optional message (second expression)
        let message = if expressions.len() > 1 {
            if let Some(expr) = self.build_expression(&expressions[1]) {
                match expr {
                    HirExpression::Literal(HirLiteral::String(s)) => Some(s),
                    _ => None,
                }
            } else {
                None
            }
        } else {
            None
        };

        Some(HirCoverStatement {
            id,
            condition,
            message,
        })
    }

    /// Build pattern
    #[allow(clippy::only_used_in_recursion, clippy::comparison_chain)]
    fn build_pattern(&mut self, node: &SyntaxNode) -> Option<HirPattern> {
        // Check recursion depth to prevent infinite loops
        if self.recursion_depth >= MAX_RECURSION_DEPTH {
            self.errors.push(HirError {
                message: format!(
                    "Maximum recursion depth ({}) exceeded while building pattern",
                    MAX_RECURSION_DEPTH
                ),
                span: self.make_span(node),
            });
            return None;
        }

        self.recursion_depth += 1;
        let result = match node.kind() {
            SyntaxKind::LiteralPattern => {
                // Find literal token (it's a token, not a node)
                let literal_token = node.children_with_tokens().find(|element| {
                    #[allow(unknown_lints, clippy::unnecessary_map_or)]
                    {
                        element.as_token().map_or(false, |t| {
                            matches!(
                                t.kind(),
                                SyntaxKind::IntLiteral
                                    | SyntaxKind::BinLiteral
                                    | SyntaxKind::HexLiteral
                                    | SyntaxKind::StringLiteral
                                    // Boolean literal patterns: (true, false) tuple
                                    // arms silently built to Tuple([]) without these
                                    | SyntaxKind::TrueKw
                                    | SyntaxKind::FalseKw
                            )
                        })
                    }
                })?;

                if let Some(token) = literal_token.as_token() {
                    let literal = match token.kind() {
                        SyntaxKind::IntLiteral => {
                            // Plain (`3`, `1_000`) or sized (`12'h001`): the
                            // lexer gives both this kind. A sized pattern used
                            // to fail to parse here, and the arm was dropped
                            // without a word.
                            match parse_int_literal_text(token.text()) {
                                Some(literal) => literal,
                                None => {
                                    self.errors.push(HirError {
                                        message: format!(
                                            "cannot read match pattern literal `{}`",
                                            token.text()
                                        ),
                                        span: self.make_span(node),
                                    });
                                    self.recursion_depth -= 1;
                                    return None;
                                }
                            }
                        }
                        SyntaxKind::BinLiteral => {
                            let text = token.text();
                            let value = parse_binary(text)?;
                            // Convert to bit vector, preserving the original bit width from source
                            // Extract the binary digits after "0b" prefix, removing underscores
                            let bin_digits = text[2..].replace('_', "");
                            let bits: Vec<bool> =
                                bin_digits.chars().rev().map(|c| c == '1').collect();
                            HirLiteral::BitVector(bits)
                        }
                        SyntaxKind::HexLiteral => {
                            let text = token.text();
                            let value = parse_hex(text)?;
                            HirLiteral::Integer(value)
                        }
                        SyntaxKind::TrueKw => HirLiteral::Boolean(true),
                        SyntaxKind::FalseKw => HirLiteral::Boolean(false),
                        SyntaxKind::StringLiteral => {
                            let text = token.text();
                            // Remove quotes
                            let s = text
                                .trim_start_matches('"')
                                .trim_end_matches('"')
                                .to_string();
                            HirLiteral::String(s)
                        }
                        _ => return None,
                    };
                    Some(HirPattern::Literal(literal))
                } else {
                    None
                }
            }
            SyntaxKind::IdentPattern => {
                // Check if this is a path pattern (Enum::Variant) or just a variable
                let idents: Vec<_> = node
                    .children_with_tokens()
                    .filter_map(|element| {
                        element
                            .as_token()
                            .filter(|t| t.kind() == SyntaxKind::Ident)
                            .map(|t| t.text().to_string())
                    })
                    .collect();

                if idents.len() == 2 {
                    // Path pattern: Enum::Variant
                    Some(HirPattern::Path(idents[0].clone(), idents[1].clone()))
                } else if idents.len() == 1 {
                    // Single identifier - check if it's a constant
                    let name = &idents[0];

                    // BUG #33 FIX: Check if this identifier refers to a constant
                    // If yes, mark it as a constant pattern using Path("__CONST__", name)
                    // This will be resolved to the constant's value during MIR conversion
                    if let Some(SymbolId::Constant(_)) = self.symbols.lookup(name) {
                        // Found a constant - use special Path pattern to mark it
                        Some(HirPattern::Path("__CONST__".to_string(), name.clone()))
                    } else {
                        // Not a constant - treat as variable binding
                        Some(HirPattern::Variable(name.clone()))
                    }
                } else {
                    // Fallback to first identifier
                    let name = node
                        .first_token_of_kind(SyntaxKind::Ident)
                        .map(|t| t.text().to_string())?;

                    // BUG #33 FIX: Check if it's a constant
                    if let Some(SymbolId::Constant(_)) = self.symbols.lookup(&name) {
                        Some(HirPattern::Path("__CONST__".to_string(), name))
                    } else {
                        Some(HirPattern::Variable(name))
                    }
                }
            }
            SyntaxKind::WildcardPattern => Some(HirPattern::Wildcard),
            SyntaxKind::TuplePattern => {
                // Build patterns for tuple elements
                let mut patterns = Vec::new();
                for child in node.children() {
                    if matches!(
                        child.kind(),
                        SyntaxKind::LiteralPattern
                            | SyntaxKind::IdentPattern
                            | SyntaxKind::WildcardPattern
                            | SyntaxKind::TuplePattern
                    ) {
                        if let Some(pattern) = self.build_pattern(&child) {
                            patterns.push(pattern);
                        }
                    }
                }
                Some(HirPattern::Tuple(patterns))
            }
            _ => None,
        };
        self.recursion_depth -= 1;
        result
    }

    /// Build literal for pattern matching
    fn build_literal_for_pattern(&mut self, node: &SyntaxNode) -> Option<HirLiteral> {
        if let Some(token) = node.first_child_or_token() {
            match token.kind() {
                SyntaxKind::IntLiteral => {
                    let text = token.as_token().map(|t| t.text())?;
                    let value = text.parse::<u64>().ok()?;
                    Some(HirLiteral::Integer(value))
                }
                SyntaxKind::BinLiteral => {
                    let text = token.as_token().map(|t| t.text())?;
                    let value = parse_binary(text)?;
                    // Convert to bit vector, preserving the original bit width from source
                    // Extract the binary digits after "0b" prefix, removing underscores
                    let bin_digits = text[2..].replace('_', "");
                    let bits: Vec<bool> = bin_digits.chars().rev().map(|c| c == '1').collect();
                    Some(HirLiteral::BitVector(bits))
                }
                SyntaxKind::HexLiteral => {
                    let text = token.as_token().map(|t| t.text())?;
                    let value = parse_hex(text)?;
                    Some(HirLiteral::Integer(value))
                }
                SyntaxKind::StringLiteral => {
                    let text = token.as_token().map(|t| t.text())?;
                    // Remove quotes
                    let s = text
                        .trim_start_matches('"')
                        .trim_end_matches('"')
                        .to_string();
                    Some(HirLiteral::String(s))
                }
                _ => None,
            }
        } else {
            None
        }
    }

    /// Build L-value expression
    fn build_lvalue(&mut self, node: &SyntaxNode) -> Option<HirLValue> {
        match node.kind() {
            SyntaxKind::IdentExpr => {
                // Accept both identifiers AND keywords (like "output") as L-value names
                // This is needed because the parser allows keywords as signal/port names
                let name = node
                    .first_token_of_kind(SyntaxKind::Ident)
                    .or_else(|| {
                        // If not an Ident, look for any keyword token
                        node.children_with_tokens()
                            .filter_map(|elem| elem.into_token())
                            .find(|t| t.kind().is_keyword())
                    })
                    .map(|t| t.text().to_string())?;

                // Look up symbol
                if let Some(symbol) = self.symbols.lookup(&name) {
                    match symbol {
                        SymbolId::Port(id) => {
                            // For ports, create a port L-value
                            Some(HirLValue::Port(*id))
                        }
                        SymbolId::Signal(id) => Some(HirLValue::Signal(*id)),
                        SymbolId::Variable(id) => Some(HirLValue::Variable(*id)),
                        _ => None,
                    }
                } else {
                    None
                }
            }
            SyntaxKind::IndexExpr => {
                // Handle indexed L-values like signal[index] or signal[start:end]
                let children: Vec<_> = node.children().collect();

                if children.is_empty() {
                    return None;
                }

                // First child is the base L-value
                let base = self.build_lvalue(&children[0])?;

                // Look for index expressions after the base
                let index_exprs: Vec<_> = node
                    .children()
                    .filter(|n| {
                        matches!(
                            n.kind(),
                            SyntaxKind::LiteralExpr
                                | SyntaxKind::IdentExpr
                                | SyntaxKind::BinaryExpr
                                | SyntaxKind::UnaryExpr
                        )
                    })
                    .skip(1) // Skip the base
                    .collect();

                if index_exprs.is_empty() {
                    return None;
                }

                // Check if it's a range (has colon token between indices)
                let has_colon = node.children_with_tokens().any(|element| {
                    element
                        .as_token()
                        .is_some_and(|t| t.kind() == SyntaxKind::Colon)
                });

                if has_colon && index_exprs.len() >= 2 {
                    // Range indexing: signal[start:end]
                    let start_expr = self.build_expression(&index_exprs[0])?;
                    let end_expr = self.build_expression(&index_exprs[1])?;
                    Some(HirLValue::Range(Box::new(base), start_expr, end_expr))
                } else {
                    // Single indexing: signal[index] — build_index_operand
                    // handles sibling-split nested indices (signal[ptr[3:0]])
                    let index_expr = self.build_index_operand(&index_exprs)?;
                    Some(HirLValue::Index(Box::new(base), index_expr))
                }
            }
            SyntaxKind::FieldExpr => {
                // Handle field access like pos.x or nested like out_vertex.position.x
                // Get all identifier tokens
                let tokens: Vec<_> = node
                    .children_with_tokens()
                    .filter_map(|e| e.into_token())
                    .filter(|t| t.kind() == SyntaxKind::Ident)
                    .collect();

                if tokens.len() < 2 {
                    return None;
                }

                // Build nested field access from left to right
                // For "out_vertex.position.x": tokens = [out_vertex, position, x]
                // Result: FieldAccess { base: FieldAccess { base: Signal(out_vertex), field: "position" }, field: "x" }

                let base_name = tokens[0].text().to_string();

                // Look up the base as a signal/variable/port
                let mut current_lval = {
                    let symbol = self.symbols.lookup(&base_name)?;
                    match symbol {
                        SymbolId::Signal(id) => HirLValue::Signal(*id),
                        SymbolId::Variable(id) => HirLValue::Variable(*id),
                        SymbolId::Port(id) => HirLValue::Port(*id),
                        _ => return None,
                    }
                };

                // Build nested field accesses for each remaining field
                for token in tokens.iter().skip(1) {
                    let field_name = token.text().to_string();
                    current_lval = HirLValue::FieldAccess {
                        base: Box::new(current_lval),
                        field: field_name,
                    };
                }

                Some(current_lval)
            }
            _ => None,
        }
    }

    /// Build expression
    ///
    /// This wrapper ensures we have enough stack space for deeply recursive expression building.
    #[allow(clippy::comparison_chain)]
    fn build_expression(&mut self, node: &SyntaxNode) -> Option<HirExpression> {
        stacker::maybe_grow(STACK_RED_ZONE, STACK_GROW_SIZE, || {
            self.build_expression_impl(node)
        })
    }

    /// Implementation of expression building
    #[allow(clippy::comparison_chain)]
    fn build_expression_impl(&mut self, node: &SyntaxNode) -> Option<HirExpression> {
        trace!(
            "[HIR_BUILD_EXPR] Building expression, node kind: {:?}",
            node.kind()
        );
        // Check recursion depth to prevent infinite loops
        if self.recursion_depth >= MAX_RECURSION_DEPTH {
            self.errors.push(HirError {
                message: format!(
                    "Maximum recursion depth ({}) exceeded while building expression",
                    MAX_RECURSION_DEPTH
                ),
                span: self.make_span(node),
            });
            return None;
        }

        self.recursion_depth += 1;
        let result = match node.kind() {
            SyntaxKind::LiteralExpr => self.build_literal_expr(node),
            SyntaxKind::IdentExpr => self.build_ident_expr(node),
            SyntaxKind::BinaryExpr => self.build_binary_expr(node),
            SyntaxKind::UnaryExpr => self.build_unary_expr(node),
            SyntaxKind::CallExpr => self.build_call_expr(node),
            SyntaxKind::StructLiteral => self.build_struct_literal(node),
            SyntaxKind::ArrayLiteral => self.build_array_literal(node),
            SyntaxKind::TupleExpr => self.build_tuple_expr(node),
            SyntaxKind::ConcatExpr => self.build_concat_expr(node),
            SyntaxKind::ReplicateExpr => self.build_replicate_expr(node),
            SyntaxKind::SizedCastExpr => self.build_sized_cast_expr(node),
            SyntaxKind::TernaryExpr => self.build_ternary_expr(node),
            SyntaxKind::FieldExpr => self.build_field_expr(node),
            SyntaxKind::IndexExpr => self.build_index_expr(node),
            SyntaxKind::PathExpr => self.build_path_expr(node),
            SyntaxKind::IfExpr => self.build_if_expr(node),
            SyntaxKind::MatchExpr => self.build_match_expr(node),
            SyntaxKind::CastExpr => self.build_cast_expr(node),
            SyntaxKind::BlockExpr => self.build_block_expr(node),
            SyntaxKind::WithIntentExpr => self.build_with_intent_expr(node),
            SyntaxKind::ParenExpr => {
                // Unwrap parentheses - but handle parser bug where complex expressions
                // inside parens are represented as multiple sibling BinaryExpr nodes
                // For example: (a & b & c) becomes:
                //   ParenExpr
                //     IdentExpr(a)
                //     BinaryExpr(& b)
                //     BinaryExpr(& c)

                let children: Vec<_> = node.children().collect();
                let binary_count = children
                    .iter()
                    .filter(|n| n.kind() == SyntaxKind::BinaryExpr)
                    .count();

                if binary_count > 1 {
                    // Multiple binary expressions - need to combine them
                    // Treat the ParenExpr itself as a BinaryExpr for building
                    self.build_binary_expr(node)
                } else if binary_count == 1 {
                    // Single binary expression - just process it
                    let binary = children
                        .iter()
                        .find(|n| n.kind() == SyntaxKind::BinaryExpr)?;
                    self.build_expression(binary)
                } else {
                    // No binary expressions - just unwrap to the single expression inside
                    // BUG #188 FIX: Include TernaryExpr, ConcatExpr, ReplicateExpr
                    // BUG #261 FIX: Handle sibling expression + CastExpr pattern
                    // Parser creates "(expr as Type)" as ParenExpr with two siblings:
                    //   ParenExpr (or other expr)  +  CastExpr (with only TypeAnnotation)
                    // Without this fix, find() returns the first child (the expression),
                    // completely ignoring the CastExpr → cast is dropped
                    let children: Vec<_> = node.children().collect();
                    let has_cast = children.iter().any(|n| n.kind() == SyntaxKind::CastExpr);
                    let non_cast_expr = children.iter().find(|n| {
                        matches!(
                            n.kind(),
                            SyntaxKind::LiteralExpr
                                | SyntaxKind::IdentExpr
                                | SyntaxKind::UnaryExpr
                                | SyntaxKind::CallExpr
                                | SyntaxKind::FieldExpr
                                | SyntaxKind::IndexExpr
                                | SyntaxKind::ArrayLiteral
                                | SyntaxKind::TupleExpr
                                | SyntaxKind::PathExpr
                                | SyntaxKind::ParenExpr
                                | SyntaxKind::IfExpr
                                | SyntaxKind::MatchExpr
                                | SyntaxKind::TernaryExpr
                                | SyntaxKind::ConcatExpr
                                | SyntaxKind::ReplicateExpr
                                | SyntaxKind::SizedCastExpr
                        )
                    });

                    if !has_cast && Self::is_postfix_sibling_chain(&children) {
                        // A postfix operand in parentheses: the parser emits
                        // `(x[i])` as ParenExpr [IdentExpr(x), IndexExpr(i)]
                        // and `(p.b)` as [IdentExpr(p), FieldExpr(.b)].
                        // Picking the first child dropped the postfix part,
                        // so `(x[i]) ^ z` became `x ^ z`. Rebuild the chain.
                        self.build_chained_rhs_expression(&children)
                    } else if let (true, Some(expr_node)) = (has_cast, non_cast_expr) {
                        let cast_node = children.iter().find(|n| n.kind() == SyntaxKind::CastExpr);
                        if let Some(cast) = cast_node {
                            if let Some(built_cast) = self.build_expression(cast) {
                                Some(built_cast)
                            } else {
                                self.build_cast_from_parts(expr_node, cast)
                            }
                        } else {
                            self.build_expression(expr_node)
                        }
                    } else {
                        // No cast sibling - find single expression child
                        children
                            .iter()
                            .find(|n| {
                                matches!(
                                    n.kind(),
                                    SyntaxKind::LiteralExpr
                                        | SyntaxKind::IdentExpr
                                        | SyntaxKind::UnaryExpr
                                        | SyntaxKind::CallExpr
                                        | SyntaxKind::FieldExpr
                                        | SyntaxKind::IndexExpr
                                        | SyntaxKind::ArrayLiteral
                                        | SyntaxKind::TupleExpr
                                        | SyntaxKind::PathExpr
                                        | SyntaxKind::ParenExpr
                                        | SyntaxKind::IfExpr
                                        | SyntaxKind::MatchExpr
                                        | SyntaxKind::CastExpr
                                        | SyntaxKind::TernaryExpr
                                        | SyntaxKind::ConcatExpr
                                        | SyntaxKind::ReplicateExpr
                                        | SyntaxKind::SizedCastExpr
                                )
                            })
                            .and_then(|n| self.build_expression(n))
                    }
                }
            }
            _ => None,
        };
        self.recursion_depth -= 1;
        result
    }

    /// Build literal expression
    fn build_literal_expr(&mut self, node: &SyntaxNode) -> Option<HirExpression> {
        if let Some(token) = node.first_child_or_token() {
            trace!(
                "[HIR_LITERAL_DEBUG] build_literal_expr: token.kind() = {:?}",
                token.kind()
            );
            if let Some(t) = token.as_token() {}
            match token.kind() {
                SyntaxKind::IntLiteral => {
                    let text = token.as_token().map(|t| t.text())?;
                    // BUG #172 FIX: Verilog-style width-prefixed literals
                    // (224'b0, 8'hFF) are tokenized as IntLiteral too.
                    parse_int_literal_text(text).map(HirExpression::Literal)
                }
                SyntaxKind::BinLiteral => {
                    let text = token.as_token().map(|t| t.text())?;
                    let value = parse_binary(text)?;
                    // Convert to bit vector, preserving the original bit width from source
                    // Extract the binary digits after "0b" prefix, removing underscores
                    let bin_digits = text[2..].replace('_', "");
                    let bits: Vec<bool> = bin_digits.chars().rev().map(|c| c == '1').collect();
                    Some(HirExpression::Literal(HirLiteral::BitVector(bits)))
                }
                SyntaxKind::HexLiteral => {
                    let text = token.as_token().map(|t| t.text())?;
                    let value = parse_hex(text)?;
                    Some(HirExpression::Literal(HirLiteral::Integer(value)))
                }
                SyntaxKind::FloatLiteral => {
                    let text = token.as_token().map(|t| t.text())?;
                    let value = parse_float(text)?;
                    Some(HirExpression::Literal(HirLiteral::Float(value)))
                }
                SyntaxKind::StringLiteral => {
                    let text = token.as_token().map(|t| t.text())?;
                    // Remove quotes
                    let s = text
                        .trim_start_matches('"')
                        .trim_end_matches('"')
                        .to_string();
                    Some(HirExpression::Literal(HirLiteral::String(s)))
                }
                SyntaxKind::TrueKw => Some(HirExpression::Literal(HirLiteral::Boolean(true))),
                SyntaxKind::FalseKw => Some(HirExpression::Literal(HirLiteral::Boolean(false))),
                _ => None,
            }
        } else {
            None
        }
    }

    /// Build identifier expression
    fn build_ident_expr(&mut self, node: &SyntaxNode) -> Option<HirExpression> {
        let name = node
            .first_token_of_kind(SyntaxKind::Ident)
            .map(|t| t.text().to_string())?;

        // Look up symbol FIRST - user-defined symbols (ports, signals, variables) take
        // precedence over builtin functions. This allows users to name ports "min", "max", etc.
        if let Some(symbol) = self.symbols.lookup(&name) {
            trace!(
                "[HIR_IDENT_DEBUG] build_ident_expr: '{}' FOUND in symbol table -> {:?}",
                name,
                symbol
            );
            match symbol {
                SymbolId::Port(id) => {
                    // For ports in expressions, use port reference
                    Some(HirExpression::Port(*id))
                }
                SymbolId::Signal(id) => Some(HirExpression::Signal(*id)),
                SymbolId::Variable(id) => Some(HirExpression::Variable(*id)),
                SymbolId::Constant(id) => Some(HirExpression::Constant(*id)),
                SymbolId::GenericParam(param_name) => {
                    // Generic parameters in expressions - create a Constant expression
                    // They will be resolved during monomorphization
                    // For now, look up the constant ID or create a placeholder
                    if let Some(const_id) = self.symbols.constants.get(param_name) {
                        Some(HirExpression::Constant(*const_id))
                    } else {
                        // Create a variable reference for the generic param
                        // This will be resolved during type checking/monomorphization
                        Some(HirExpression::GenericParam(param_name.clone()))
                    }
                }
                _ => None,
            }
        } else {
            // Symbol not found in table - check if it's a builtin function
            if BUILTIN_FUNCTIONS.contains(&name.as_str()) {
                // Builtin functions should only appear in call expressions
                // If we see them as plain identifiers, something is wrong with the parse tree
                // Return None to indicate this should be handled differently
                return None;
            }

            // Treat unresolved identifiers as generic parameters or function parameters
            // This allows const function parameters to be referenced in function bodies
            // They will be bound during const evaluation
            trace!(
                "[HIR_IDENT_DEBUG] build_ident_expr: '{}' NOT FOUND -> treating as GenericParam",
                name
            );
            Some(HirExpression::GenericParam(name))
        }
    }

    /// Build function call expression
    fn build_call_expr(&mut self, node: &SyntaxNode) -> Option<HirExpression> {
        trace!("[HIR_BUILD_CALL] Building call expression");
        // Check if this is a method call: CallExpr preceded by a FieldExpr sibling
        // The parser creates FieldExpr and CallExpr as SIBLINGS, not parent-child:
        //   Statement
        //     FieldExpr(receiver, method_name)  ← sibling
        //     CallExpr(args)                    ← sibling
        //
        // We transform receiver.method(args) to: method(receiver, args)
        if let Some(parent) = node.parent() {
            trace!("[HIR_BUILD_CALL] Has parent");

            let siblings: Vec<_> = parent.children().collect();
            let call_pos = siblings.iter().position(|n| n == node)?;

            if call_pos > 0 {
                if let Some(prev_sibling) = siblings.get(call_pos - 1) {
                    if prev_sibling.kind() == SyntaxKind::FieldExpr {
                        // This is a method call!
                        let field_expr = prev_sibling;

                        // Extract method name from FieldExpr (last Ident token after the dot)
                        let method_name_result = field_expr
                            .children_with_tokens()
                            .filter_map(|elem| elem.into_token())
                            .filter(|t| t.kind() == SyntaxKind::Ident)
                            .last() // Method name is the last identifier
                            .map(|t| t.text().to_string());

                        let method_name = method_name_result?;

                        // Build receiver expression - it's the sibling BEFORE the FieldExpr
                        // In the parse tree: IdentExpr(x), FieldExpr, CallExpr are all siblings
                        // We need to find the expression sibling that comes before FieldExpr
                        let field_expr_pos = siblings.iter().position(|n| n == field_expr)?;

                        // Find the receiver (expression node before FieldExpr)
                        let receiver_node_result = siblings[..field_expr_pos]
                            .iter()
                            .rev() // Search backwards from FieldExpr
                            .find(|n| {
                                matches!(
                                    n.kind(),
                                    SyntaxKind::IdentExpr
                                        | SyntaxKind::CallExpr
                                        | SyntaxKind::FieldExpr
                                        | SyntaxKind::IndexExpr
                                        | SyntaxKind::LiteralExpr
                                        | SyntaxKind::CastExpr
                                        | SyntaxKind::ParenExpr
                                        | SyntaxKind::BinaryExpr
                                        | SyntaxKind::UnaryExpr
                                )
                            });

                        let receiver_node = receiver_node_result?;

                        // BUG FIX #5: Handle chained field access method calls like a.x.add(b.x)
                        // If receiver is a FieldExpr with no children, it's just ".field" and we need
                        // to find the base in an earlier sibling
                        let receiver = if receiver_node.kind() == SyntaxKind::FieldExpr
                            && receiver_node.children().count() == 0
                        {
                            // This is a bare FieldExpr like ".x" - need to find the base before it
                            let receiver_field_pos =
                                siblings.iter().position(|n| n == receiver_node)?;

                            // Find the base expression before this FieldExpr
                            let base_node =
                                siblings[..receiver_field_pos].iter().rev().find(|n| {
                                    matches!(
                                        n.kind(),
                                        SyntaxKind::IdentExpr
                                            | SyntaxKind::CallExpr
                                            | SyntaxKind::FieldExpr
                                            | SyntaxKind::IndexExpr
                                            | SyntaxKind::LiteralExpr
                                    )
                                })?;

                            // Build the field access from parts
                            self.build_field_access_from_parts(base_node, receiver_node)?
                        } else {
                            // Normal receiver - build as expression
                            self.build_expression(receiver_node)?
                        };

                        // Parse arguments from CallExpr children
                        // BUG FIX #5: Arguments may be chained expressions (e.g., b.x where b is IdentExpr and .x is FieldExpr)
                        // The parser creates these as sibling children, not nested
                        let mut args = vec![receiver]; // Receiver is the first argument

                        let call_children: Vec<_> = node.children().collect();

                        // Group children into arguments by building chained expressions
                        // Each argument starts with a primary expression (IdentExpr, LiteralExpr, etc.)
                        // and may be followed by postfix operations (FieldExpr, IndexExpr)
                        trace!("[HIR_METHOD_CALL] Method '{}': parsing {} CallExpr children as arguments", method_name, call_children.len());
                        let mut i = 0;
                        while i < call_children.len() {
                            let child = &call_children[i];
                            trace!("[HIR_METHOD_CALL]   child[{}]: {:?}", i, child.kind());

                            // BUG FIX #71 Part 4b: Skip IdentExpr if followed by CallExpr
                            // This pattern indicates a function call: IdentExpr(function_name) + CallExpr(args)
                            // Example: vec_dot(a, b) creates [IdentExpr("vec_dot"), CallExpr([a,b])]
                            // We should skip the IdentExpr and process only the CallExpr
                            if child.kind() == SyntaxKind::IdentExpr
                                && i + 1 < call_children.len()
                                && call_children[i + 1].kind() == SyntaxKind::CallExpr
                            {
                                trace!("[HIR_METHOD_CALL]   Skipping IdentExpr (function name for following CallExpr)");
                                i += 1;
                                continue;
                            }

                            // Check if this is a primary expression that starts an argument
                            if matches!(
                                child.kind(),
                                SyntaxKind::IdentExpr
                                    | SyntaxKind::LiteralExpr
                                    | SyntaxKind::BinaryExpr
                                    | SyntaxKind::UnaryExpr
                                    | SyntaxKind::CallExpr
                                    | SyntaxKind::StructLiteral
                                    | SyntaxKind::ArrayLiteral
                                    | SyntaxKind::TupleExpr
                                    | SyntaxKind::CastExpr
                                    | SyntaxKind::ParenExpr
                                    // concatenations, conditionals and other
                                    // compound expressions are arguments too
                                    // (`o.send({a, b})`, `o.send(if c { a } else { b })`)
                                    | SyntaxKind::ConcatExpr
                                    | SyntaxKind::ReplicateExpr
                                    | SyntaxKind::SizedCastExpr
                                    | SyntaxKind::TernaryExpr
                                    | SyntaxKind::IfExpr
                                    | SyntaxKind::MatchExpr
                                    | SyntaxKind::PathExpr
                                    | SyntaxKind::BlockExpr
                            ) {
                                // BUG FIX #71 Part 4e: Collect postfix operations (FieldExpr, IndexExpr)
                                // INCLUDE FieldExpr+CallExpr pattern (nested method calls) in the argument
                                // Example: a.x.mul(b) creates [IdentExpr(a), FieldExpr(.x), FieldExpr(.mul), CallExpr([b])]
                                // We want nodes[0..4] as one arg (a.x.mul(b)), not nodes[0..2] (a.x)
                                let arg_start = i;
                                let mut arg_end = i + 1;
                                while arg_end < call_children.len()
                                    && matches!(
                                        call_children[arg_end].kind(),
                                        SyntaxKind::FieldExpr | SyntaxKind::IndexExpr
                                    )
                                {
                                    // Check if this FieldExpr is followed by a CallExpr (method call pattern)
                                    if call_children[arg_end].kind() == SyntaxKind::FieldExpr
                                        && arg_end + 1 < call_children.len()
                                        && call_children[arg_end + 1].kind() == SyntaxKind::CallExpr
                                    {
                                        // This FieldExpr+CallExpr is a nested method call
                                        // INCLUDE both in the argument range
                                        // BUG FIX #71 Part 4f: Continue collecting to handle chained method calls
                                        // Example: (4.0).mul(a).mul(c) should collect all of: Literal(4.0), FieldExpr(.mul), CallExpr([a]), FieldExpr(.mul), CallExpr([c])
                                        trace!("[HIR_METHOD_CALL]   Including FieldExpr+CallExpr pattern (nested method call) in argument");
                                        arg_end += 2; // Include both FieldExpr and CallExpr
                                                      // Don't break - continue to collect more chained method calls
                                    } else {
                                        arg_end += 1;
                                    }
                                }

                                // Build chained expression from arg_start to arg_end
                                trace!(
                                    "[HIR_METHOD_CALL]   Building arg from nodes[{}..{}]",
                                    arg_start,
                                    arg_end
                                );
                                #[allow(clippy::needless_range_loop)]
                                for j in arg_start..arg_end {
                                    trace!(
                                        "[HIR_METHOD_CALL]     arg_node[{}]: {:?}",
                                        j,
                                        call_children[j].kind()
                                    );
                                }
                                let arg_nodes = &call_children[arg_start..arg_end];
                                if let Some(arg_expr) = self.build_chained_rhs_expression(arg_nodes)
                                {
                                    trace!("[HIR_METHOD_CALL]   Successfully built arg, adding to args list");
                                    args.push(arg_expr);
                                } else {
                                    trace!("[HIR_METHOD_CALL]   WARNING: build_chained_rhs_expression returned None, argument DROPPED!");
                                }

                                i = arg_end;
                            } else {
                                // Not a primary expression
                                // Skip non-primary expressions (delimiters, tokens, etc.)
                                // Note: With Bug Fix #71 Part 4e, FieldExpr+CallExpr patterns are now
                                // included in the primary expression's argument range, so we shouldn't
                                // encounter them here in the non-primary branch
                                trace!("[HIR_METHOD_CALL]   Skipping non-primary expression");
                                i += 1;
                            }
                        }
                        trace!("[HIR_METHOD_CALL] Method '{}': created Call with {} total args (receiver + {} explicit)", method_name, args.len(), args.len() - 1);

                        return Some(HirExpression::Call(HirCallExpr {
                            function: method_name,
                            type_args: Vec::new(), // TODO Phase 1: Parse from AST
                            named_type_args: IndexMap::new(),
                            args,
                            impl_style: ImplStyle::default(),
                        }));
                    }
                }
            }
        }

        // Regular function call (not a method call)
        // Get function name - try direct Ident token first,
        // then check for preceding sibling IdentExpr (postfix call syntax)
        //
        // NOTE: Do NOT use first_child_of_kind(IdentExpr) as the function name!
        // All IdentExpr children inside CallExpr are arguments, not the function name.
        let function = if let Some(ident_token) = node.first_token_of_kind(SyntaxKind::Ident) {
            ident_token.text().to_string()
        } else {
            let parent = node.parent()?;
            // Postfix call: IdentExpr and CallExpr are siblings
            // Look for preceding IdentExpr sibling
            let siblings: Vec<_> = parent.children().collect();
            let call_pos = siblings.iter().position(|n| n == node)?;

            if call_pos > 0 {
                {
                    let prev_sibling = siblings.get(call_pos - 1)?;
                    if prev_sibling.kind() == SyntaxKind::IdentExpr {
                        prev_sibling
                            .first_token_of_kind(SyntaxKind::Ident)
                            .map(|t| t.text().to_string())?
                    } else if prev_sibling.kind() == SyntaxKind::PathExpr {
                        // BUG #21 FIX: Handle module-qualified function calls (e.g., imported_funcs::process_data)
                        // PathExpr contains multiple Ident tokens separated by :: tokens
                        let mut idents = Vec::new();
                        for elem in prev_sibling.children_with_tokens() {
                            if let Some(token) = elem.as_token() {
                                if token.kind() == SyntaxKind::Ident {
                                    idents.push(token.text().to_string());
                                }
                            }
                        }
                        if idents.is_empty() {
                            return None;
                        }
                        // Join all identifiers with "::" to reconstruct the full path
                        idents.join("::")
                    } else {
                        return None;
                    }
                }
            } else {
                return None;
            }
        };

        // Extract type arguments (Phase 1: Generic function calls like func::<T>(args))
        // Also handles named generic arguments like func::<W: 32>(args)
        let mut type_args = Vec::new();
        let mut named_type_args = IndexMap::new();
        if let Some(arg_list) = node.first_child_of_kind(SyntaxKind::ArgList) {
            trace!(
                "[HIR_TYPE_ARGS] Found ArgList with {} children",
                arg_list.children().count()
            );
            for arg_node in arg_list.children() {
                trace!(
                    "[HIR_TYPE_ARGS] Processing arg_node kind: {:?}",
                    arg_node.kind()
                );

                // Handle named generic arguments: NAME: value
                if arg_node.kind() == SyntaxKind::NamedArg {
                    // Extract name (first Ident token in NamedArg)
                    if let Some(name_token) = arg_node.first_token_of_kind(SyntaxKind::Ident) {
                        let name = name_token.text().to_string();
                        let hir_type = self.extract_hir_type(&arg_node);
                        trace!("[HIR_TYPE_ARGS] Named arg '{}' = {:?}", name, hir_type);
                        named_type_args.insert(name, hir_type);
                    }
                } else {
                    // Positional argument: a type, or a const argument. A
                    // const argument that is not a literal (`fast_sqrt<F>`
                    // with `F` a `FloatFormat`, `f<W - 1>`) is kept as its
                    // expression, as literals are (`NatExpr`); reading it as
                    // a type gave `bit[8]`
                    let hir_type = match self.const_generic_argument(&arg_node) {
                        Some(expr) => HirType::NatExpr(Box::new(expr)),
                        None => self.extract_hir_type(&arg_node),
                    };
                    trace!("[HIR_TYPE_ARGS] Extracted type: {:?}", hir_type);
                    type_args.push(hir_type);
                }
            }
        }

        // Parse arguments - need to handle nested function calls correctly
        // Skip ArgList children (those are type arguments, not value arguments)
        // BUG FIX: Skip IdentExpr if followed by CallExpr (nested function call pattern)
        let mut args = Vec::new();

        let call_children: Vec<_> = node.children().collect();
        let mut i = 0;
        while i < call_children.len() {
            let child = &call_children[i];

            // Skip ArgList (type arguments)
            if child.kind() == SyntaxKind::ArgList {
                i += 1;
                continue;
            }

            // Skip IdentExpr if followed by CallExpr (nested function call pattern)
            // Example: fp_mul(fp_sub(a, b), c) creates [IdentExpr("fp_sub"), CallExpr([a,b]), IdentExpr("c")]
            // We should skip the IdentExpr and process only the CallExpr
            if child.kind() == SyntaxKind::IdentExpr
                && i + 1 < call_children.len()
                && call_children[i + 1].kind() == SyntaxKind::CallExpr
            {
                trace!("[HIR_CALL_FIX] Skipping IdentExpr (function name for following CallExpr)");
                i += 1;
                continue;
            }

            // BUG #112 FIX: Skip IdentExpr/FieldExpr/PathExpr if followed by IndexExpr (slice as argument)
            // Example: fp_add(data[31:0], data[63:32]) creates:
            //   [IdentExpr("data"), IndexExpr([31:0]), IdentExpr("data"), IndexExpr([63:32])]
            // We should skip the IdentExpr and process only the IndexExpr which contains the full expression
            if matches!(
                child.kind(),
                SyntaxKind::IdentExpr
                    | SyntaxKind::FieldExpr
                    | SyntaxKind::PathExpr
                    | SyntaxKind::ParenExpr
            ) && i + 1 < call_children.len()
                && call_children[i + 1].kind() == SyntaxKind::IndexExpr
            {
                i += 1;
                continue;
            }

            // Process as argument
            if let Some(expr) = self.build_expression(child) {
                args.push(expr);
            }

            i += 1;
        }

        // Consume pending impl_style from attribute (e.g., #[impl_style::parallel])
        let impl_style = self.pending_impl_style.take().unwrap_or_default();

        Some(HirExpression::Call(HirCallExpr {
            function,
            type_args,       // Phase 1: Extracted from AST (positional)
            named_type_args, // Named generic arguments like func::<W: 32>()
            args,
            impl_style,
        }))
    }

    /// Build struct literal expression
    fn build_struct_literal(&mut self, node: &SyntaxNode) -> Option<HirExpression> {
        // The StructLiteral node should have:
        // - A type name token (first Ident)
        // - Optional generic arguments in ArgList
        // - Multiple StructFieldInit children

        // Get the type name - it's the first identifier token in the StructLiteral node
        let type_name = node
            .children_with_tokens()
            .filter_map(|elem| elem.into_token())
            .find(|t| t.kind() == SyntaxKind::Ident)
            .map(|t| t.text().to_string())?;

        // Parse generic arguments if present (e.g., FpAdd<IEEE754_32> { ... })
        let mut generic_args = Vec::new();
        if let Some(arg_list) = node.first_child_of_kind(SyntaxKind::ArgList) {
            trace!(
                "[HIR_STRUCT_DEBUG] Found ArgList with {} children for struct '{}'",
                arg_list.children().count(),
                type_name
            );
            for arg_child in arg_list.children() {
                if arg_child.kind() == SyntaxKind::Arg {
                    // Find the expression inside the Arg node
                    if let Some(expr_node) = arg_child.children().next() {
                        if let Some(expr) = self.build_expression(&expr_node) {
                            generic_args.push(expr);
                        }
                    }
                } else {
                    // Sometimes the expression is directly in ArgList
                    if let Some(expr) = self.build_expression(&arg_child) {
                        generic_args.push(expr);
                    }
                }
            }
        }

        // Parse field initializations
        let mut fields = Vec::new();
        let all_children: Vec<_> = node.children().collect();
        trace!(
            "[HIR_STRUCT_DEBUG] StructLiteral {} has {} total children, {} generic_args",
            type_name,
            all_children.len(),
            generic_args.len()
        );
        for (i, child) in all_children.iter().enumerate() {
            trace!("  child[{}]: {:?}", i, child.kind());
            if child.kind() == SyntaxKind::StructFieldInit {
                if let Some(field_init) = self.build_struct_field_init(child) {
                    fields.push(field_init);
                }
            }
        }

        trace!(
            "[HIR_STRUCT_DEBUG] build_struct_literal: type={}, {} fields, {} generic_args",
            type_name,
            fields.len(),
            generic_args.len()
        );
        for (i, f) in fields.iter().enumerate() {
            trace!("  [{}] field: {}", i, f.name);
        }

        Some(HirExpression::StructLiteral(HirStructLiteral {
            type_name,
            generic_args,
            fields,
        }))
    }

    /// Build array literal: [1, 2, 3] or [value; count]
    fn build_array_literal(&mut self, node: &SyntaxNode) -> Option<HirExpression> {
        // Check if this is a repeat array [value; count] by looking for semicolon token
        let has_semicolon = node.children_with_tokens().any(|elem| {
            elem.as_token()
                .is_some_and(|t| t.kind() == SyntaxKind::Semicolon)
        });

        if has_semicolon {
            // Repeat syntax: [value; count]
            let expressions: Vec<_> = node
                .children()
                .filter(|n| {
                    matches!(
                        n.kind(),
                        SyntaxKind::LiteralExpr
                            | SyntaxKind::IdentExpr
                            | SyntaxKind::BinaryExpr
                            | SyntaxKind::PathExpr
                            | SyntaxKind::CallExpr
                            | SyntaxKind::UnaryExpr
                            | SyntaxKind::FieldExpr
                            | SyntaxKind::IndexExpr
                            | SyntaxKind::ParenExpr
                    )
                })
                .collect();

            if expressions.len() == 2 {
                let value = Box::new(self.build_expression(&expressions[0])?);
                let count = Box::new(self.build_expression(&expressions[1])?);
                return Some(HirExpression::ArrayRepeat { value, count });
            }
        } else {
            // Regular array literal: [elem1, elem2, ...]
            let elements: Vec<_> = node
                .children()
                .filter(|n| {
                    matches!(
                        n.kind(),
                        SyntaxKind::LiteralExpr
                            | SyntaxKind::IdentExpr
                            | SyntaxKind::BinaryExpr
                            | SyntaxKind::PathExpr
                            | SyntaxKind::CallExpr
                            | SyntaxKind::UnaryExpr
                            | SyntaxKind::FieldExpr
                            | SyntaxKind::IndexExpr
                            | SyntaxKind::ParenExpr
                            | SyntaxKind::IfExpr
                            | SyntaxKind::MatchExpr
                            | SyntaxKind::RangeExpr
                            | SyntaxKind::TernaryExpr
                            | SyntaxKind::ArrayLiteral
                            | SyntaxKind::ConcatExpr
                    )
                })
                .filter_map(|n| self.build_expression(&n))
                .collect();

            if !elements.is_empty() {
                return Some(HirExpression::ArrayLiteral(elements));
            }
        }

        None
    }

    /// Build tuple literal expression: (elem1, elem2, ...)
    ///
    /// Handles parser quirk where binary expressions are flattened.
    /// For example: (input_val + 5, input_val[7:0] + 1) becomes:
    ///   TupleExpr
    ///     IdentExpr(input_val)
    ///     BinaryExpr(+ 5)
    ///     Comma
    ///     IdentExpr(input_val)
    ///     IndexExpr([7:0])
    ///     BinaryExpr(+ 1)
    ///
    /// We split by comma delimiters and reconstruct each element.
    fn build_tuple_expr(&mut self, node: &SyntaxNode) -> Option<HirExpression> {
        // Split children into groups by comma tokens
        let mut element_groups: Vec<Vec<SyntaxNode>> = Vec::new();
        let mut current_group: Vec<SyntaxNode> = Vec::new();

        for child_or_token in node.children_with_tokens() {
            match child_or_token {
                rowan::NodeOrToken::Token(t)
                    if t.kind() == SyntaxKind::Comma
                    // Comma delimits elements
                    && !current_group.is_empty() =>
                {
                    element_groups.push(std::mem::take(&mut current_group));
                }
                rowan::NodeOrToken::Node(n) => {
                    // Only collect expression nodes, not parens
                    if matches!(
                        n.kind(),
                        SyntaxKind::LiteralExpr
                            | SyntaxKind::IdentExpr
                            | SyntaxKind::BinaryExpr
                            | SyntaxKind::UnaryExpr
                            | SyntaxKind::CallExpr
                            | SyntaxKind::FieldExpr
                            | SyntaxKind::IndexExpr
                            | SyntaxKind::PathExpr
                            | SyntaxKind::ParenExpr
                            | SyntaxKind::IfExpr
                            | SyntaxKind::MatchExpr
                            | SyntaxKind::StructLiteral
                            | SyntaxKind::ArrayLiteral
                            | SyntaxKind::TupleExpr
                            | SyntaxKind::ConcatExpr
                            | SyntaxKind::CastExpr
                    ) {
                        current_group.push(n);
                    }
                }
                _ => {}
            }
        }

        // Add the last group
        if !current_group.is_empty() {
            element_groups.push(current_group);
        }

        // Build each element from its group
        let elements: Vec<HirExpression> = element_groups
            .into_iter()
            .filter_map(|group| self.build_tuple_element(group))
            .collect();

        if elements.is_empty() {
            None
        } else {
            Some(HirExpression::TupleLiteral(elements))
        }
    }

    /// Build a single tuple element from a group of nodes (handles parser bug for binary expressions)
    fn build_tuple_element(&mut self, nodes: Vec<SyntaxNode>) -> Option<HirExpression> {
        if nodes.is_empty() {
            return None;
        }

        // If there's only one node, just build it normally
        if nodes.len() == 1 {
            return self.build_expression(&nodes[0]);
        }

        // Multiple nodes - need to reconstruct the expression
        // Common patterns:
        // 1. [IdentExpr, BinaryExpr] -> binary expression with IdentExpr as left operand
        // 2. [IdentExpr, IndexExpr, BinaryExpr] -> binary expression with IndexExpr as left operand

        // First, handle IdentExpr + IndexExpr pairs (convert to proper IndexExpr)
        let mut processed_nodes = Vec::new();
        let mut i = 0;
        while i < nodes.len() {
            if i + 1 < nodes.len()
                && matches!(
                    nodes[i].kind(),
                    SyntaxKind::IdentExpr
                        | SyntaxKind::FieldExpr
                        | SyntaxKind::PathExpr
                        | SyntaxKind::ParenExpr
                )
                && nodes[i + 1].kind() == SyntaxKind::IndexExpr
            {
                // Build the IndexExpr which will incorporate the IdentExpr
                if let Some(expr) = self.build_expression(&nodes[i + 1]) {
                    processed_nodes.push(expr);
                }
                i += 2; // Skip both nodes
            } else {
                // Build the node normally
                if let Some(expr) = self.build_expression(&nodes[i]) {
                    processed_nodes.push(expr);
                }
                i += 1;
            }
        }

        // Now, if we have [expr, BinaryExpr], reconstruct the binary expression
        // The BinaryExpr node contains the operator and right operand
        if processed_nodes.len() == 2 {
            // Check if the second is a binary expression
            if let HirExpression::Binary(bin_expr) = &processed_nodes[1] {
                // The first expression is the left operand
                // Replace the binary expression's left operand
                return Some(HirExpression::Binary(HirBinaryExpr {
                    left: Box::new(processed_nodes[0].clone()),
                    op: bin_expr.op.clone(),
                    right: bin_expr.right.clone(),
                    is_trait_op: bin_expr.is_trait_op,
                    impl_style: ImplStyle::default(),
                }));
            }
        }

        // If we couldn't reconstruct, return the first expression
        processed_nodes.into_iter().next()
    }

    /// Build concatenation expression: {a, b, c}
    fn build_concat_expr(&mut self, node: &SyntaxNode) -> Option<HirExpression> {
        // The parser emits postfix operations and binary-operator continuations
        // as SIBLINGS of their base, so one element can be several child nodes:
        // `{a[14:0], a[15] ^ a[13]}` has the children
        // `[IdentExpr(a), IndexExpr([14:0]), IdentExpr(a), IndexExpr([15]), BinaryExpr(^ a), IndexExpr([13])]`.
        // Building each child on its own (as this used to, beyond pairing an
        // identifier with one index) turned the XOR into extra elements. Split
        // the children at the top-level commas (or `++`) and build each element
        // as one sibling chain.
        let mut groups: Vec<Vec<SyntaxNode>> = vec![Vec::new()];
        for elem in node.children_with_tokens() {
            match elem {
                // `a ++ b` builds the same node as `{a, b}`, with `++` between elements.
                rowan::NodeOrToken::Token(t)
                    if matches!(t.kind(), SyntaxKind::Comma | SyntaxKind::PlusPlus) =>
                {
                    groups.push(Vec::new());
                }
                rowan::NodeOrToken::Node(n)
                    if Self::is_replicate_operand_kind(n.kind())
                        || matches!(
                            n.kind(),
                            SyntaxKind::MatchExpr | SyntaxKind::StructLiteral
                        ) =>
                {
                    groups.last_mut().expect("groups starts non-empty").push(n);
                }
                _ => {}
            }
        }

        let expressions: Vec<HirExpression> = groups
            .iter()
            .filter(|group| !group.is_empty())
            .filter_map(|group| self.build_chained_rhs_expression(group))
            .collect();
        trace!(
            "[HIR_CONCAT_DEBUG] {} elements in concat",
            expressions.len()
        );
        if expressions.is_empty() {
            None
        } else {
            Some(HirExpression::Concat(expressions))
        }
    }

    /// Build replication expression: {count{value}}
    /// This is Verilog-style replication like {8{1'b1}} which repeats 1'b1 eight times.
    /// BUG #181 FIX: Added support for ReplicateExpr nodes in HIR builder
    fn build_replicate_expr(&mut self, node: &SyntaxNode) -> Option<HirExpression> {
        // `{count{value}}` arrives as one ReplicateExpr holding the tokens
        // `{`, count..., `{`, value..., `}`, `}`. Either operand may be several
        // sibling nodes, because the parser emits postfix operations as
        // siblings of their base: `{32{x[31]}}` has the value children
        // `[IdentExpr(x), IndexExpr([31])]`. Taking "the second expression
        // child" (as this used to) built `{32{x}}` — silently replicating the
        // whole of `x` instead of its sign bit. Split the children at the inner
        // `{` and build each side as a full sibling chain.
        let mut count_nodes: Vec<SyntaxNode> = Vec::new();
        let mut value_nodes: Vec<SyntaxNode> = Vec::new();
        let mut braces_seen = 0;
        for elem in node.children_with_tokens() {
            match elem {
                rowan::NodeOrToken::Token(t) if t.kind() == SyntaxKind::LBrace => {
                    braces_seen += 1;
                }
                rowan::NodeOrToken::Node(n) if Self::is_replicate_operand_kind(n.kind()) => {
                    match braces_seen {
                        1 => count_nodes.push(n),
                        2 => value_nodes.push(n),
                        _ => {}
                    }
                }
                _ => {}
            }
        }

        let count = self.build_chained_rhs_expression(&count_nodes)?;
        let value = self.build_chained_rhs_expression(&value_nodes)?;
        Some(HirExpression::ArrayRepeat {
            count: Box::new(count),
            value: Box::new(value),
        })
    }

    /// Node kinds that can make up an operand of `{count{value}}`, including
    /// the postfix siblings (`FieldExpr`, `IndexExpr`, `CallExpr`) and the
    /// operator-led `BinaryExpr` continuations the parser splits out.
    fn is_replicate_operand_kind(kind: SyntaxKind) -> bool {
        matches!(
            kind,
            SyntaxKind::LiteralExpr
                | SyntaxKind::IdentExpr
                | SyntaxKind::BinaryExpr
                | SyntaxKind::UnaryExpr
                | SyntaxKind::CallExpr
                | SyntaxKind::FieldExpr
                | SyntaxKind::IndexExpr
                | SyntaxKind::PathExpr
                | SyntaxKind::ParenExpr
                | SyntaxKind::ConcatExpr
                | SyntaxKind::ReplicateExpr
                | SyntaxKind::SizedCastExpr
                | SyntaxKind::CastExpr
                | SyntaxKind::IfExpr
                | SyntaxKind::TupleExpr
                | SyntaxKind::ArrayLiteral
        )
    }

    /// Build sized cast expression: (WIDTH)'b0, (N)'hFF, (EXPR)'d15
    /// Verilog-style sized literal where the width is a dynamic expression.
    /// Becomes: Cast(Literal(value), Bit(width_expr))
    fn build_sized_cast_expr(&mut self, node: &SyntaxNode) -> Option<HirExpression> {
        // First child should be the width expression (e.g., ParenExpr containing W2)
        let width_expr = node
            .children()
            .next()
            .and_then(|n| self.build_expression(&n));

        // Find the Lifetime token which contains base+digits (e.g., "b0", "hFF", "d15")
        let lifetime_text = node
            .children_with_tokens()
            .filter_map(|el| el.into_token())
            .find(|t| t.kind() == SyntaxKind::Lifetime)
            .map(|t| t.text().to_string());

        if let (Some(width_expr), Some(lit_text)) = (width_expr, lifetime_text) {
            // Parse the literal value from the lifetime text (strip leading apostrophe)
            let stripped = lit_text.strip_prefix('\'').unwrap_or(&lit_text);
            let (base, digits) = stripped.split_at(1);
            let value: u64 = match base {
                "b" => u64::from_str_radix(digits.trim_start_matches('_'), 2).unwrap_or(0),
                "h" => u64::from_str_radix(digits.trim_start_matches('_'), 16).unwrap_or(0),
                "d" => digits.parse().unwrap_or(0),
                _ => 0,
            };

            // Create a cast of the literal to bit<width_expr>
            Some(HirExpression::Cast(HirCastExpr {
                expr: Box::new(HirExpression::Literal(HirLiteral::Integer(value))),
                target_type: HirType::BitExpr(Box::new(width_expr)),
            }))
        } else {
            None
        }
    }

    /// Build ternary conditional expression: condition ? true_expr : false_expr
    fn build_ternary_expr(&mut self, node: &SyntaxNode) -> Option<HirExpression> {
        // BUG #188 FIX: Collect child nodes and handle IdentExpr+IndexExpr pairs
        // The parser creates separate IdentExpr and IndexExpr siblings for expressions like a[i]
        let child_nodes: Vec<SyntaxNode> = node.children().collect();

        // DEBUG: Show what children the TernaryExpr has
        trace!(
            "[TERNARY_DEBUG] TernaryExpr has {} children:",
            child_nodes.len()
        );
        for (idx, child) in child_nodes.iter().enumerate() {
            trace!(
                "[TERNARY_DEBUG]   child[{}]: {:?} = '{}'",
                idx,
                child.kind(),
                child.text()
            );
        }

        let mut expressions: Vec<HirExpression> = Vec::new();
        let mut i = 0;
        while i < child_nodes.len() {
            let n = &child_nodes[i];

            // Check if this is an IdentExpr followed by IndexExpr (e.g., mant_rounded[M])
            if n.kind() == SyntaxKind::IdentExpr
                && i + 1 < child_nodes.len()
                && child_nodes[i + 1].kind() == SyntaxKind::IndexExpr
            {
                // Build the IdentExpr as base
                if let Some(base) = self.build_expression(n) {
                    // Build index expression with base context
                    if let Some(indexed) =
                        self.build_index_expr_with_base(&child_nodes[i + 1], base)
                    {
                        expressions.push(indexed);
                        i += 2; // Skip both IdentExpr and IndexExpr
                        continue;
                    }
                }
                // Fallback: try building normally
                if let Some(expr) = self.build_expression(n) {
                    expressions.push(expr);
                }
                i += 1;
            } else if matches!(
                n.kind(),
                SyntaxKind::LiteralExpr
                    | SyntaxKind::IdentExpr
                    | SyntaxKind::BinaryExpr
                    | SyntaxKind::UnaryExpr
                    | SyntaxKind::CallExpr
                    | SyntaxKind::FieldExpr
                    | SyntaxKind::IndexExpr
                    | SyntaxKind::PathExpr
                    | SyntaxKind::ParenExpr
                    | SyntaxKind::IfExpr
                    | SyntaxKind::MatchExpr
                    | SyntaxKind::StructLiteral
                    | SyntaxKind::ArrayLiteral
                    | SyntaxKind::ConcatExpr
                    | SyntaxKind::TernaryExpr
                    | SyntaxKind::CastExpr
            ) {
                if let Some(expr) = self.build_expression(n) {
                    expressions.push(expr);
                }
                i += 1;
            } else {
                i += 1;
            }
        }

        // Ternary expression should have exactly 3 parts: condition, true_expr, false_expr
        if expressions.len() == 3 {
            Some(HirExpression::Ternary {
                condition: Box::new(expressions[0].clone()),
                true_expr: Box::new(expressions[1].clone()),
                false_expr: Box::new(expressions[2].clone()),
            })
        } else {
            None
        }
    }

    /// Build struct field initialization
    fn build_struct_field_init(&mut self, node: &SyntaxNode) -> Option<HirStructFieldInit> {
        // StructFieldInit has: field_name : expression
        let name = node
            .first_token_of_kind(SyntaxKind::Ident)
            .map(|t| t.text().to_string())?;

        // Debug: Show all children of this StructFieldInit
        let all_children: Vec<_> = node.children().collect();
        trace!(
            "[HIR_FIELD_DEBUG] StructFieldInit '{}' has {} children:",
            name,
            all_children.len()
        );
        for (i, child) in all_children.iter().enumerate() {
            trace!("  child[{}]: {:?}", i, child.kind());
        }

        // Find the expression child
        // BUG #173 FIX: The parser may create IdentExpr and IndexExpr as siblings
        // (e.g., data[31:0] becomes [IdentExpr(data), IndexExpr([31:0])]).
        // We should prefer IndexExpr/FieldExpr when both exist, as build_expression
        // for IndexExpr will properly combine with the preceding IdentExpr.
        let expr_children: Vec<_> = node
            .children()
            .filter(|n| {
                matches!(
                    n.kind(),
                    SyntaxKind::LiteralExpr
                        | SyntaxKind::IdentExpr
                        | SyntaxKind::BinaryExpr
                        | SyntaxKind::UnaryExpr
                        | SyntaxKind::CallExpr
                        | SyntaxKind::FieldExpr
                        | SyntaxKind::IndexExpr
                        | SyntaxKind::PathExpr
                        | SyntaxKind::ParenExpr
                        | SyntaxKind::IfExpr
                        | SyntaxKind::MatchExpr
                        | SyntaxKind::StructLiteral
                        | SyntaxKind::ArrayLiteral
                        | SyntaxKind::CastExpr
                )
            })
            .collect();

        // Prefer IndexExpr/FieldExpr over IdentExpr when both exist (parser splits data[31:0] into two nodes)
        let expr_child = if expr_children.len() > 1 {
            expr_children
                .iter()
                .find(|n| {
                    matches!(
                        n.kind(),
                        SyntaxKind::IndexExpr | SyntaxKind::FieldExpr | SyntaxKind::BinaryExpr
                    )
                })
                .cloned()
                .or_else(|| expr_children.first().cloned())
        } else {
            expr_children.first().cloned()
        };

        if expr_child.is_none() {
            trace!(
                "[HIR_FIELD_DEBUG] StructFieldInit '{}': NO MATCHING EXPRESSION CHILD FOUND!",
                name
            );
            return None;
        }

        // BUG FIX: Check if this is a wildcard (_) binding
        // Wildcard bindings for output ports (e.g., `result: _`) should be skipped
        // so that a local signal is created for the output instead
        if let Some(ref child) = expr_child {
            if child.kind() == SyntaxKind::IdentExpr {
                if let Some(tok) = child.first_token_of_kind(SyntaxKind::Ident) {
                    // TRIAGE #6: `open` = documented unconnected marker,
                    // same skip semantics as `_`.
                    if tok.text() == "_" || tok.text() == "open" {
                        trace!(
                            "[HIR_FIELD_DEBUG] StructFieldInit '{}': SKIPPING unconnected binding",
                            name
                        );
                        return None;
                    }
                }
            }
        }

        trace!(
            "[HIR_FIELD_DEBUG] StructFieldInit '{}': found expression child {:?}",
            name,
            expr_child.as_ref().unwrap().kind()
        );

        let value = self.build_expression(expr_child.as_ref().unwrap());
        if value.is_none() {
            trace!(
                "[HIR_FIELD_DEBUG] StructFieldInit '{}': build_expression RETURNED NONE!",
                name
            );
            return None;
        }

        Some(HirStructFieldInit {
            name,
            value: value.unwrap(),
        })
    }

    /// Build binary expression
    fn build_binary_expr(&mut self, node: &SyntaxNode) -> Option<HirExpression> {
        // Find all expression children (filter out tokens and other nodes)
        let mut expr_children: Vec<_> = node
            .children()
            .filter(|n| {
                matches!(
                    n.kind(),
                    SyntaxKind::LiteralExpr
                        | SyntaxKind::IdentExpr
                        | SyntaxKind::BinaryExpr
                        | SyntaxKind::UnaryExpr
                        | SyntaxKind::FieldExpr
                        | SyntaxKind::IndexExpr
                        | SyntaxKind::PathExpr
                        | SyntaxKind::ParenExpr
                        | SyntaxKind::IfExpr
                        | SyntaxKind::MatchExpr
                        | SyntaxKind::CallExpr
                        | SyntaxKind::ArrayLiteral
                        | SyntaxKind::CastExpr // BUG #127: Include CastExpr as valid operand
                        | SyntaxKind::TernaryExpr // BUG #188: Include TernaryExpr as valid operand
                        | SyntaxKind::ConcatExpr // BUG #188: Include ConcatExpr as valid operand
                        | SyntaxKind::ReplicateExpr | SyntaxKind::SizedCastExpr // BUG #188: Include ReplicateExpr as valid operand
                        | SyntaxKind::TupleExpr // BUG #188: Include TupleExpr as valid operand
                )
            })
            .collect();

        // BUG FIX #9: Filter out expressions that are immediately followed by FieldExpr or CallExpr
        // When the parser creates "a.x", it makes siblings [IdentExpr(a), FieldExpr(.x)]
        // The FieldExpr will handle the IdentExpr as its base, so we shouldn't treat
        // the IdentExpr as a separate operand in the binary expression
        // BUG FIX #86: Same for function calls - "fp_lt(a,b)" creates [IdentExpr(fp_lt), CallExpr((a,b))]
        // The CallExpr's build_call_expr will find the function name from its preceding sibling
        let mut indices_to_skip = Vec::new();
        for i in 0..expr_children.len() {
            let next_kind = if i + 1 < expr_children.len() {
                Some(expr_children[i + 1].kind())
            } else {
                None
            };
            // Skip IdentExpr if followed by FieldExpr or CallExpr
            if expr_children[i].kind() == SyntaxKind::IdentExpr
                && matches!(
                    next_kind,
                    Some(SyntaxKind::FieldExpr) | Some(SyntaxKind::CallExpr)
                )
            {
                // Check if they're adjacent siblings (not separated by other nodes)
                if let Some(parent) = expr_children[i].parent() {
                    if parent == expr_children[i + 1].parent().unwrap_or(parent.clone()) {
                        let siblings: Vec<_> = parent.children().collect();
                        if let (Some(curr_pos), Some(next_pos)) = (
                            siblings.iter().position(|n| n == &expr_children[i]),
                            siblings.iter().position(|n| n == &expr_children[i + 1]),
                        ) {
                            if next_pos == curr_pos + 1 {
                                // They're adjacent - skip the current node
                                indices_to_skip.push(i);
                            }
                        }
                    }
                }
            }
        }

        // Remove skipped indices in reverse order
        for &idx in indices_to_skip.iter().rev() {
            expr_children.remove(idx);
        }

        // SPECIAL CASE: If we're being called on a ParenExpr with multiple BinaryExpr children,
        // we need to handle the flattened structure where each BinaryExpr only contains operator + right operand
        if node.kind() == SyntaxKind::ParenExpr {
            let binary_children: Vec<_> = expr_children
                .iter()
                .filter(|n| n.kind() == SyntaxKind::BinaryExpr)
                .collect();

            if binary_children.len() > 1 || (binary_children.len() == 1 && expr_children.len() > 1)
            {
                // First, clean up IdentExpr + IndexExpr pairs (parser bug)
                // For example: [(IdentExpr, "a"), (IndexExpr, "[31]")] should be treated as one IndexExpr
                let mut indices_to_skip = Vec::new();
                for i in 0..expr_children.len() {
                    if expr_children[i].kind() == SyntaxKind::IndexExpr && i > 0 {
                        let prev = &expr_children[i - 1];
                        if matches!(
                            prev.kind(),
                            SyntaxKind::IdentExpr
                                | SyntaxKind::FieldExpr
                                | SyntaxKind::PathExpr
                                | SyntaxKind::ParenExpr
                        ) {
                            // Check if they're adjacent
                            if let (Some(prev_parent), Some(index_parent)) =
                                (prev.parent(), expr_children[i].parent())
                            {
                                if prev_parent == index_parent {
                                    let siblings: Vec<_> = prev_parent.children().collect();
                                    if let (Some(prev_pos), Some(index_pos)) = (
                                        siblings.iter().position(|n| n == prev),
                                        siblings.iter().position(|n| n == &expr_children[i]),
                                    ) {
                                        if index_pos == prev_pos + 1 {
                                            // Mark the IdentExpr for skipping, keep the IndexExpr
                                            indices_to_skip.push(i - 1);
                                        }
                                    }
                                }
                            }
                        }
                    }
                }

                // We have a flattened expression like: first_operand BinaryExpr(op operand) BinaryExpr(op operand) ...
                // Or all BinaryExprs where the first one contains both operands
                // Build it left-associatively
                let mut result_expr = None;

                // BUGFIX: Check if all children are BinaryExprs (no separate first operand)
                // In this case, the first BinaryExpr contains both operands, not just op + right
                let non_binary_count = expr_children
                    .iter()
                    .filter(|n| n.kind() != SyntaxKind::BinaryExpr)
                    .count();

                let mut start_idx = 0;
                if non_binary_count == 0
                    && !expr_children.is_empty()
                    && expr_children[0].kind() == SyntaxKind::BinaryExpr
                {
                    // All children are BinaryExprs - first one is a complete binary expr
                    result_expr = self.build_binary_expr(&expr_children[0]);
                    start_idx = 1; // Start chaining from second BinaryExpr

                    // BUG FIX #148: If the remaining BinaryExpr siblings start with operators,
                    // they were already processed by build_binary_expr via sibling chaining.
                    // Skip all such siblings to avoid duplication.
                    while start_idx < expr_children.len() {
                        let next = &expr_children[start_idx];
                        if next.kind() == SyntaxKind::BinaryExpr {
                            let first_elem = next.children_with_tokens().find(|e| match e {
                                rowan::NodeOrToken::Token(t) => !t.kind().is_trivia(),
                                _ => true,
                            });
                            let starts_with_operator = first_elem
                                .as_ref()
                                .map(|elem| match elem {
                                    rowan::NodeOrToken::Token(t) => t.kind().is_operator(),
                                    _ => false,
                                })
                                .unwrap_or(false);
                            if starts_with_operator {
                                // This sibling starts with an operator - it was already consumed
                                start_idx += 1;
                            } else {
                                break; // Not a continuation, stop skipping
                            }
                        } else {
                            break; // Not a BinaryExpr, stop skipping
                        }
                    }
                }

                for (idx, child) in expr_children.iter().enumerate().skip(start_idx) {
                    // Skip IdentExprs that are part of IndexExprs
                    if indices_to_skip.contains(&idx) {
                        continue;
                    }

                    if child.kind() == SyntaxKind::BinaryExpr {
                        // This is an operator + operand
                        // Extract the operator
                        let op_token = child
                            .children_with_tokens()
                            .filter_map(|e| e.into_token())
                            .find(|t| {
                                matches!(
                                    t.kind(),
                                    SyntaxKind::Plus
                                        | SyntaxKind::WidenAdd
                                        | SyntaxKind::Minus
                                        | SyntaxKind::Star
                                        | SyntaxKind::Slash
                                        | SyntaxKind::Percent
                                        | SyntaxKind::Amp
                                        | SyntaxKind::Pipe
                                        | SyntaxKind::Caret
                                        | SyntaxKind::Shl
                                        | SyntaxKind::Shr
                                        | SyntaxKind::Eq
                                        | SyntaxKind::Neq
                                        | SyntaxKind::Lt
                                        | SyntaxKind::Le
                                        | SyntaxKind::Gt
                                        | SyntaxKind::Ge
                                        | SyntaxKind::AmpAmp
                                        | SyntaxKind::PipePipe
                                )
                            });

                        // Extract the right operand from this BinaryExpr's children
                        let binary_expr_children: Vec<_> = child
                            .children()
                            .filter(|n| {
                                matches!(
                                    n.kind(),
                                    SyntaxKind::LiteralExpr
                                        | SyntaxKind::IdentExpr
                                        | SyntaxKind::BinaryExpr
                                        | SyntaxKind::UnaryExpr
                                        | SyntaxKind::FieldExpr
                                        | SyntaxKind::IndexExpr
                                        | SyntaxKind::PathExpr
                                        | SyntaxKind::ParenExpr
                                        | SyntaxKind::IfExpr
                                        | SyntaxKind::MatchExpr
                                        | SyntaxKind::CallExpr
                                        | SyntaxKind::ArrayLiteral
                                        | SyntaxKind::CastExpr
                                        | SyntaxKind::TernaryExpr
                                        | SyntaxKind::ConcatExpr
                                        | SyntaxKind::ReplicateExpr
                                        | SyntaxKind::SizedCastExpr
                                        | SyntaxKind::TupleExpr
                                )
                            })
                            .collect();

                        // Parser bug: If we have [(IdentExpr, "x"), (IndexExpr, "[i]")], use the IndexExpr
                        // BUG #220 FIX: Also handle [(IdentExpr, "base"), (FieldExpr, ".field")]
                        // which should be combined into a FieldAccess
                        let right_node = if binary_expr_children.len() >= 2 {
                            if binary_expr_children[1].kind() == SyntaxKind::IndexExpr
                                && matches!(
                                    binary_expr_children[0].kind(),
                                    SyntaxKind::IdentExpr
                                        | SyntaxKind::FieldExpr
                                        | SyntaxKind::PathExpr
                                        | SyntaxKind::ParenExpr
                                )
                            {
                                &binary_expr_children[1]
                            } else if binary_expr_children[1].kind() == SyntaxKind::FieldExpr
                                && matches!(
                                    binary_expr_children[0].kind(),
                                    SyntaxKind::IdentExpr | SyntaxKind::PathExpr
                                )
                            {
                                // BUG #220 FIX: Use the FieldExpr - build_expression on it will
                                // find the preceding sibling IdentExpr and create proper FieldAccess
                                &binary_expr_children[1]
                            } else {
                                binary_expr_children.first()?
                            }
                        } else {
                            binary_expr_children.first()?
                        };

                        if let Some(op_tok) = op_token {
                            let op = self.token_to_binary_op(op_tok.kind())?;
                            let right_expr = self.build_expression(right_node)?;
                            let right = Box::new(right_expr);

                            if let Some(left_expr) = result_expr {
                                // Chain: (previous result) op right
                                result_expr = Some(HirExpression::Binary(HirBinaryExpr {
                                    left: Box::new(left_expr),
                                    op,
                                    right,
                                    is_trait_op: false,
                                    impl_style: ImplStyle::default(),
                                }));
                            } else {
                                return None; // Error: found BinaryExpr but no left operand yet
                            }
                        }
                    } else {
                        // This is a regular operand
                        let operand = self.build_expression(child)?;
                        if result_expr.is_none() {
                            // First operand
                            result_expr = Some(operand);
                        } else {
                            // Unexpected: operand after we already have a result?
                            // This shouldn't happen in well-formed expressions
                        }
                    }
                }

                return result_expr;
            }
        }

        // WORKAROUND FOR PARSER BUG: If we have an IndexExpr as a child, the base might also be a child
        // For example: "a << b[2:0]" might have children [IdentExpr(b), IndexExpr([2:0])]
        // We need to identify which IdentExprs are actually bases of IndexExprs (adjacent siblings)
        // and which are separate operands

        // Build a list of indices to remove (IdentExpr/FieldExpr that immediately precede IndexExpr in tree order)
        let mut indices_to_remove = Vec::new();

        for i in 0..expr_children.len() {
            if expr_children[i].kind() == SyntaxKind::IndexExpr && i > 0 {
                // Check if the previous child is likely the base
                let prev = &expr_children[i - 1];
                if matches!(
                    prev.kind(),
                    SyntaxKind::IdentExpr
                        | SyntaxKind::FieldExpr
                        | SyntaxKind::PathExpr
                        | SyntaxKind::ParenExpr
                ) {
                    // Check if they're adjacent in the CST (no nodes/tokens between them)
                    // We can check this by seeing if prev's next sibling is the IndexExpr
                    if let (Some(prev_parent), Some(index_parent)) =
                        (prev.parent(), expr_children[i].parent())
                    {
                        if prev_parent == index_parent {
                            // They share the same parent (this BinaryExpr node)
                            // Check if prev immediately precedes index in the sibling list
                            let siblings: Vec<_> = prev_parent.children().collect();
                            if let (Some(prev_pos), Some(index_pos)) = (
                                siblings.iter().position(|n| n == prev),
                                siblings.iter().position(|n| n == &expr_children[i]),
                            ) {
                                // Only remove if they're immediately adjacent (no other nodes between)
                                if index_pos == prev_pos + 1 {
                                    indices_to_remove.push(i - 1);
                                }
                            }
                        }
                    }
                }
            }
        }

        // Remove in reverse order to maintain correct indices
        for &idx in indices_to_remove.iter().rev() {
            expr_children.remove(idx);
        }

        // WORKAROUND FOR PARSER BUG: Due to how the parser implements Pratt parsing,
        // the left operand of a binary expression may be a SIBLING of the BinaryExpr node
        // instead of a child. If we only have 1 child, look for the left operand in the parent.
        // BUG FIX #66: Also check for NEXT siblings which represent chained operations!
        if let Some(parent) = node.parent() {
            // Only the sibling nodes of THIS element: a separator token (the
            // `,` between concatenation elements, call arguments or tuple
            // fields) ends it. Scanning past one chained the next element's
            // `| u3 | u4` continuations onto this one: `{t1|t2|t3|t4,
            // u1|u2|u3|u4}` built its first element as t1|t2|t3|t4|u3|u4.
            let mut siblings: Vec<SyntaxNode> = Vec::new();
            let mut own_start = 0;
            let mut seen_self = false;
            for elem in parent.children_with_tokens() {
                match elem {
                    rowan::NodeOrToken::Token(t)
                        if !t.kind().is_trivia() && !t.kind().is_operator() =>
                    {
                        if seen_self {
                            break;
                        }
                        own_start = siblings.len();
                    }
                    rowan::NodeOrToken::Token(_) => {}
                    rowan::NodeOrToken::Node(n) => {
                        if &n == node {
                            seen_self = true;
                        }
                        siblings.push(n);
                    }
                }
            }
            let siblings: Vec<SyntaxNode> = siblings.split_off(own_start);

            // Find our position in siblings
            if let Some(pos) = siblings.iter().position(|n| n == node) {
                // Check for previous sibling (left operand for this expression)
                if expr_children.len() == 1 && pos > 0 {
                    let prev = &siblings[pos - 1];
                    if matches!(
                        prev.kind(),
                        SyntaxKind::LiteralExpr
                            | SyntaxKind::IdentExpr
                            | SyntaxKind::BinaryExpr
                            | SyntaxKind::UnaryExpr
                            | SyntaxKind::FieldExpr
                            | SyntaxKind::IndexExpr
                            | SyntaxKind::PathExpr
                            | SyntaxKind::ParenExpr
                            | SyntaxKind::IfExpr
                            | SyntaxKind::MatchExpr
                            | SyntaxKind::CallExpr
                            | SyntaxKind::ArrayLiteral
                    ) {
                        // Insert the previous sibling as the left operand
                        expr_children.insert(0, prev.clone());
                    }
                }

                // BUG FIX #66: Check for next siblings (chained operations like "+ c")
                // If there are more BinaryExpr siblings after us, they represent chained operations
                // BUG FIX #145: BUT only do this if our parent is NOT a BinaryExpr!
                // If the parent is a BinaryExpr, then our siblings are operands at a DIFFERENT
                // precedence level and should NOT be treated as chained operations.
                // For example, in "a != 0 && b != 0":
                // - Parent BinaryExpr(&&) has children [BinaryExpr(a!=0), BinaryExpr(b!=0)]
                // - When processing BinaryExpr(a!=0), we should NOT add BinaryExpr(b!=0) as chained
                //
                // BUG FIX #146: Additional check - only add sibling BinaryExprs that START with an operator.
                // For flat parser structures like "a!=0&&b!=0" + "&&c!=0" as siblings under AssignmentStmt,
                // the continuation BinaryExpr "&&c!=0" starts with the && operator.
                // But "b!=0" as a sibling of "a!=0" under BinaryExpr parent doesn't start with an operator.
                // BUG FIX #189: Also exclude TernaryExpr parent - sibling BinaryExprs
                // are the then/else branches, not chained operations!
                // BUG FIX #190: Also exclude IndexExpr parent - sibling BinaryExprs in
                // range expressions like `a[high:low]` are the HIGH and LOW expressions
                // which should NOT be chained together! We handle chaining separately
                // in build_chained_expression when building Range expressions.
                if !matches!(
                    parent.kind(),
                    SyntaxKind::BinaryExpr | SyntaxKind::TernaryExpr | SyntaxKind::IndexExpr
                ) {
                    for next in siblings.iter().skip(pos + 1) {
                        if next.kind() == SyntaxKind::BinaryExpr {
                            // Only add this sibling if it's a continuation (starts with an operator)
                            // BUG FIX #189: Must check the FIRST ELEMENT (node or token), not
                            // just the first TOKEN! For "a + b", first token would be "+" but
                            // first element is IdentExpr(a), so it should NOT be added.
                            let first_element = next.children_with_tokens().find(|e| match e {
                                rowan::NodeOrToken::Token(t) => !t.kind().is_trivia(),
                                _ => true,
                            });
                            let starts_with_operator = match &first_element {
                                Some(rowan::NodeOrToken::Token(t)) => t.kind().is_operator(),
                                _ => false, // First element is a Node or nothing
                            };
                            if starts_with_operator {
                                // This is a chained operation starting with an operator!
                                expr_children.push(next.clone());
                            }
                        } else if matches!(
                            next.kind(),
                            SyntaxKind::LiteralExpr
                                | SyntaxKind::IdentExpr
                                | SyntaxKind::UnaryExpr
                                | SyntaxKind::FieldExpr
                                | SyntaxKind::IndexExpr
                                | SyntaxKind::PathExpr
                                | SyntaxKind::ParenExpr
                                | SyntaxKind::IfExpr
                                | SyntaxKind::MatchExpr
                                | SyntaxKind::CallExpr
                                | SyntaxKind::ArrayLiteral
                        ) {
                            // Also could be a regular operand
                            // But break at non-expression nodes
                            break;
                        } else {
                            // Stop at non-expression nodes
                            break;
                        }
                    }
                }
            }
        }

        if expr_children.len() < 2 {
            return None;
        }

        let node_tokens: Vec<_> = node
            .children_with_tokens()
            .filter_map(|e| e.into_token())
            .map(|t| (t.kind(), t.text().to_string()))
            .collect();

        // BUG FIX #145: For BinaryExprs with exactly 2 expression children and 1 operator token,
        // use the standard path directly. This is the common case for properly structured ASTs.
        // Skip the "chained operations" path which is only needed for parser workarounds.
        if expr_children.len() == 2
            && node_tokens.iter().filter(|(k, _)| k.is_operator()).count() == 1
        {
            let left = Box::new(self.build_expression(&expr_children[0])?);
            let right = Box::new(self.build_expression(&expr_children[1])?);

            let op = node_tokens
                .iter()
                .find(|(k, _)| k.is_operator())
                .and_then(|(k, _)| self.token_to_binary_op(*k));

            let op = op?;

            return Some(HirExpression::Binary(HirBinaryExpr {
                left,
                op,
                right,
                is_trait_op: false,
                impl_style: ImplStyle::default(),
            }));
        }

        // BUG FIX #66: Handle chained operations (a + b + c)
        // If we have more than 2 children, the first is the left operand and subsequent
        // children are nested BinaryExprs that need to be combined left-associatively
        //
        // BUG FIX #147: Distinguish between:
        // - Direct RHS operands (don't start with an operator) - use PARENT's operator
        // - Sibling continuations (start with an operator) - use THEIR OWN operator
        if expr_children.len() > 2 {
            // Build left-associative chain: ((a op b) op c) op d ...
            let mut result = self.build_expression(&expr_children[0])?;

            // Get the parent node's operator for direct RHS children
            let parent_op_token = node_tokens
                .iter()
                .find(|(k, _)| k.is_operator())
                .and_then(|(k, _)| self.token_to_binary_op(*k));

            for child in &expr_children[1..] {
                // Check if this child STARTS with an operator token (continuation) or a node (direct RHS)
                // Important: we need to check the FIRST element (node or token), not just the first token
                let first_element = child.children_with_tokens().find(|e| match e {
                    rowan::NodeOrToken::Token(t) => !t.kind().is_trivia(),
                    _ => true,
                });

                let child_starts_with_operator = match &first_element {
                    Some(rowan::NodeOrToken::Token(t)) => t.kind().is_operator(),
                    _ => false, // First element is a Node or nothing, so not a continuation
                };

                if child_starts_with_operator && child.kind() == SyntaxKind::BinaryExpr {
                    // This is a continuation (like "&&c!=0") - use its own operator
                    let op_token = child
                        .children_with_tokens()
                        .filter_map(|e| e.into_token())
                        .find(|t| t.kind().is_operator());

                    if let Some(op_tok) = op_token {
                        let op = self.token_to_binary_op(op_tok.kind())?;

                        // Extract right operand from this BinaryExpr's children
                        let binary_expr_children: Vec<_> = child
                            .children()
                            .filter(|n| {
                                matches!(
                                    n.kind(),
                                    SyntaxKind::LiteralExpr
                                        | SyntaxKind::IdentExpr
                                        | SyntaxKind::BinaryExpr
                                        | SyntaxKind::UnaryExpr
                                        | SyntaxKind::FieldExpr
                                        | SyntaxKind::IndexExpr
                                        | SyntaxKind::PathExpr
                                        | SyntaxKind::ParenExpr
                                        | SyntaxKind::IfExpr
                                        | SyntaxKind::MatchExpr
                                        | SyntaxKind::CallExpr
                                        | SyntaxKind::CastExpr
                                        | SyntaxKind::ArrayLiteral
                                )
                            })
                            .collect();

                        // BUG FIX #191: Check if first child is IdentExpr/FieldExpr/PathExpr
                        // followed by IndexExpr (e.g., data[0]). If so, combine them properly.
                        // BUG FIX #220: Also handle IdentExpr followed by FieldExpr (e.g., foo.bar)
                        let right_expr = if binary_expr_children.len() >= 2
                            && matches!(
                                binary_expr_children[0].kind(),
                                SyntaxKind::IdentExpr
                                    | SyntaxKind::FieldExpr
                                    | SyntaxKind::PathExpr
                            )
                            && binary_expr_children[1].kind() == SyntaxKind::IndexExpr
                        {
                            // Build the IdentExpr as base, then use it with the IndexExpr
                            let base = self.build_expression(&binary_expr_children[0])?;
                            self.build_index_expr_with_base(&binary_expr_children[1], base)?
                        } else if binary_expr_children.len() >= 2
                            && matches!(
                                binary_expr_children[0].kind(),
                                SyntaxKind::IdentExpr | SyntaxKind::PathExpr
                            )
                            && binary_expr_children[1].kind() == SyntaxKind::FieldExpr
                        {
                            // BUG FIX #220: Use the FieldExpr - build_expression on it will
                            // find the preceding sibling IdentExpr and create proper FieldAccess
                            self.build_expression(&binary_expr_children[1])?
                        } else {
                            let right_node = binary_expr_children.first()?;
                            self.build_expression(right_node)?
                        };

                        result = HirExpression::Binary(HirBinaryExpr {
                            left: Box::new(result),
                            op,
                            right: Box::new(right_expr),
                            is_trait_op: false,
                            impl_style: ImplStyle::default(),
                        });
                    }
                } else {
                    // This is a direct RHS operand - use the PARENT's operator
                    if let Some(ref op) = parent_op_token {
                        let right = Box::new(self.build_expression(child)?);
                        result = HirExpression::Binary(HirBinaryExpr {
                            left: Box::new(result),
                            op: op.clone(),
                            right,
                            is_trait_op: false,
                            impl_style: ImplStyle::default(),
                        });
                    }
                }
            }

            trace!("[HIR_CHAIN_RESULT] Final chained result: {:?}", result);
            return Some(result);
        }

        // Standard case: exactly 2 children
        let left = Box::new(self.build_expression(&expr_children[0])?);
        let right = Box::new(self.build_expression(&expr_children[1])?);

        // Get operator
        let tokens: Vec<_> = node
            .children_with_tokens()
            .filter_map(|elem| elem.into_token())
            .collect();

        let op = tokens
            .iter()
            .find(|t| t.kind().is_operator())
            .and_then(|t| self.token_to_binary_op(t.kind()));

        let op = op?;

        Some(HirExpression::Binary(HirBinaryExpr {
            left,
            op,
            right,
            is_trait_op: false,
            impl_style: ImplStyle::default(),
        }))
    }

    /// Build unary expression
    fn build_unary_expr(&mut self, node: &SyntaxNode) -> Option<HirExpression> {
        // WORKAROUND FOR PARSER BUG: Similar to binary expressions, if we have an IndexExpr,
        // the base might also be a child. For "~a[3]", we might have [IdentExpr(a), IndexExpr([3])]
        // We want to use IndexExpr, not IdentExpr
        // BUG #157 FIX: Added CastExpr to allow expressions like "-5.0 as fp32"
        // BUG #188 FIX: Added TernaryExpr, ConcatExpr, ReplicateExpr, TupleExpr for complex operands
        let expr_children: Vec<_> = node
            .children()
            .filter(|n| {
                matches!(
                    n.kind(),
                    SyntaxKind::LiteralExpr
                        | SyntaxKind::IdentExpr
                        | SyntaxKind::BinaryExpr
                        | SyntaxKind::UnaryExpr
                        | SyntaxKind::FieldExpr
                        | SyntaxKind::IndexExpr
                        | SyntaxKind::PathExpr
                        | SyntaxKind::ParenExpr
                        | SyntaxKind::IfExpr
                        | SyntaxKind::MatchExpr
                        | SyntaxKind::CallExpr
                        | SyntaxKind::ArrayLiteral
                        | SyntaxKind::CastExpr
                        | SyntaxKind::TernaryExpr
                        | SyntaxKind::ConcatExpr
                        | SyntaxKind::ReplicateExpr
                        | SyntaxKind::SizedCastExpr
                        | SyntaxKind::TupleExpr
                )
            })
            .collect();

        // An operand with a call in it, `~f(a)`, `~f(a)[3]` or `-a.m(1)`, arrives as a sibling
        // chain ([IdentExpr(f), CallExpr((a)), ...] or [IdentExpr(a), FieldExpr(.m),
        // CallExpr((1))]). Picking one child dropped the call: `~f(a)` failed to build and the
        // `let` it was in vanished, `-a.m(1)` became `-a`. Build the whole chain.
        let is_call_chain = expr_children.len() >= 2
            && expr_children[1..]
                .iter()
                .any(|n| n.kind() == SyntaxKind::CallExpr)
            && expr_children[1..].iter().all(|n| {
                matches!(
                    n.kind(),
                    SyntaxKind::CallExpr | SyntaxKind::FieldExpr | SyntaxKind::IndexExpr
                )
            });

        // If we have both IdentExpr and IndexExpr/FieldExpr, use the last one (it's the complete expression)
        let operand_node = if expr_children.len() > 1 {
            // Check if last is IndexExpr and previous is IdentExpr/FieldExpr/PathExpr
            if expr_children
                .last()
                .is_some_and(|n| n.kind() == SyntaxKind::IndexExpr)
                && expr_children.len() >= 2
                && matches!(
                    expr_children[expr_children.len() - 2].kind(),
                    SyntaxKind::IdentExpr
                        | SyntaxKind::FieldExpr
                        | SyntaxKind::PathExpr
                        | SyntaxKind::ParenExpr
                )
            {
                expr_children.last()?
            } else if expr_children
                .last()
                .is_some_and(|n| n.kind() == SyntaxKind::FieldExpr)
                && expr_children.len() >= 2
                && matches!(
                    expr_children[expr_children.len() - 2].kind(),
                    SyntaxKind::IdentExpr | SyntaxKind::PathExpr | SyntaxKind::FieldExpr
                )
            {
                // BUG #85 FIX: Handle field access on entity instances inside unary expressions.
                // For `!tx_fifo.empty`, the parser creates UnaryExpr with children:
                //   [IdentExpr(tx_fifo), FieldExpr(.empty)]
                // Use the FieldExpr — build_field_expr will look up the preceding sibling
                // IdentExpr to construct the proper FieldAccess expression.
                expr_children.last()?
            } else {
                expr_children.first()?
            }
        } else {
            expr_children.first()?
        };

        let operand = if is_call_chain {
            self.build_chained_rhs_expression(&expr_children)?
        } else {
            self.build_expression(operand_node)?
        };

        // Get operator
        // BUG #188 FIX: Include Pipe for reduction OR operator (|expr)
        let op = node
            .children_with_tokens()
            .filter_map(|elem| elem.into_token())
            .find(|t| {
                matches!(
                    t.kind(),
                    SyntaxKind::Bang
                        | SyntaxKind::Tilde
                        | SyntaxKind::Minus
                        | SyntaxKind::Amp
                        | SyntaxKind::Caret
                        | SyntaxKind::Pipe // Reduction OR
                )
            })
            .and_then(|t| self.token_to_unary_op(t.kind()))?;

        Some(HirExpression::Unary(HirUnaryExpr {
            op,
            operand: Box::new(operand),
        }))
    }

    /// Build field expression
    fn build_field_expr(&mut self, node: &SyntaxNode) -> Option<HirExpression> {
        // BUG FIX #75: Check if this FieldExpr is followed by a CallExpr (method call pattern)
        // If so, return None - this FieldExpr should be consumed by the CallExpr, not built independently
        if let Some(parent) = node.parent() {
            let siblings: Vec<_> = parent.children().collect();
            if let Some(pos) = siblings.iter().position(|n| n == node) {
                if pos + 1 < siblings.len() && siblings[pos + 1].kind() == SyntaxKind::CallExpr {
                    // Extract field name for logging
                    let field_name = node
                        .children_with_tokens()
                        .filter_map(|elem| elem.into_token())
                        .find(|t| {
                            matches!(
                                t.kind(),
                                SyntaxKind::Ident
                                    | SyntaxKind::IntLiteral
                                    | SyntaxKind::ActiveKw
                                    | SyntaxKind::InactiveKw
                                    | SyntaxKind::RiseKw
                                    | SyntaxKind::FallKw
                            ) || t.kind().is_keyword()
                        })
                        .map(|t| t.text().to_string());

                    return None;
                }
            }
        }

        // Get base expression and field name
        let children: Vec<_> = node.children().collect();
        trace!(
            "[HIR_FIELD_EXPR_DEBUG] build_field_expr: {} children",
            children.len()
        );

        // Also show children_with_tokens to see what's in this node
        let all_elems: Vec<_> = node.children_with_tokens().collect();
        trace!(
            "[HIR_FIELD_EXPR_DEBUG] build_field_expr: {} children_with_tokens:",
            all_elems.len()
        );
        for (i, elem) in all_elems.iter().enumerate() {
            if let Some(token) = elem.as_token() {
                trace!(
                    "  [{}] TOKEN: kind={:?}, text={}",
                    i,
                    token.kind(),
                    token.text()
                );
            } else if let Some(child) = elem.as_node() {
                trace!("  [{}] NODE: kind={:?}", i, child.kind());
            }
        }

        // BUG FIX #71 Part 3b: Handle parser bug where FieldExpr has no children
        // Parser creates sibling structure: [IdentExpr, FieldExpr] instead of FieldExpr(IdentExpr)
        // Example: "a_col0.0" becomes siblings [IdentExpr(a_col0), FieldExpr(.0)]
        if children.is_empty() {
            // Find the field name from tokens (TRIAGE #11: keyword-named
            // ports like `output` are valid field names after '.')
            let field_name = node
                .children_with_tokens()
                .filter_map(|elem| elem.into_token())
                .find(|t| {
                    matches!(
                        t.kind(),
                        SyntaxKind::Ident
                            | SyntaxKind::IntLiteral
                            | SyntaxKind::ActiveKw
                            | SyntaxKind::InactiveKw
                            | SyntaxKind::RiseKw
                            | SyntaxKind::FallKw
                    ) || t.kind().is_keyword()
                })
                .map(|t| t.text().to_string())?;

            // Look for a preceding sibling that could be the base
            if let Some(parent) = node.parent() {
                let siblings: Vec<_> = parent.children().collect();
                if let Some(pos) = siblings.iter().position(|n| n == node) {
                    if pos > 0 {
                        let prev = &siblings[pos - 1];
                        trace!(
                            "[HIR_FIELD_EXPR_DEBUG] build_field_expr: found preceding sibling {:?}",
                            prev.kind()
                        );

                        // Check if the previous sibling is a valid base expression
                        if matches!(
                            prev.kind(),
                            SyntaxKind::IdentExpr
                                | SyntaxKind::PathExpr
                                | SyntaxKind::FieldExpr
                                | SyntaxKind::IndexExpr
                                | SyntaxKind::CallExpr
                                | SyntaxKind::ParenExpr
                        ) {
                            if let Some(base_expr) = self.build_expression(prev) {
                                return Some(HirExpression::FieldAccess {
                                    base: Box::new(base_expr),
                                    field: field_name.clone(),
                                });
                            }
                        }
                    }
                }
            }

            return None;
        }

        trace!(
            "[HIR_FIELD_EXPR_DEBUG] build_field_expr: child[0] kind = {:?}",
            children[0].kind()
        );
        let base = Box::new(self.build_expression(&children[0])?);

        // Find the field name (identifier for struct fields, or numeric literal for tuple indices)
        let all_tokens: Vec<_> = node
            .children_with_tokens()
            .filter_map(|elem| elem.into_token())
            .collect();
        trace!(
            "[HIR_FIELD_EXPR_DEBUG] build_field_expr: {} tokens total",
            all_tokens.len()
        );
        for (i, token) in all_tokens.iter().enumerate() {
            trace!(
                "  token[{}]: kind={:?}, text={}",
                i,
                token.kind(),
                token.text()
            );
        }

        let field_name = node
            .children_with_tokens()
            .filter_map(|elem| elem.into_token())
            .find(|t| {
                matches!(
                    t.kind(),
                    SyntaxKind::Ident
                        | SyntaxKind::IntLiteral
                        | SyntaxKind::ActiveKw
                        | SyntaxKind::InactiveKw
                        | SyntaxKind::RiseKw
                        | SyntaxKind::FallKw
                )
            })
            .map(|t| {
                // For tuple indices, convert numeric literal to string (e.g., "0", "1", "2")
                // For struct fields, just use the identifier as-is
                t.text().to_string()
            });

        if field_name.is_none() {
            trace!("[HIR_FIELD_EXPR_DEBUG] build_field_expr: FIELD NAME NOT FOUND, returning None");
            return None;
        }

        trace!(
            "[HIR_FIELD_EXPR_DEBUG] build_field_expr: SUCCESS, field='{}'",
            field_name.as_ref().unwrap()
        );
        Some(HirExpression::FieldAccess {
            base,
            field: field_name.unwrap(),
        })
    }

    /// Build field access from separate base and field expression nodes
    fn build_field_access_from_parts(
        &mut self,
        base_node: &SyntaxNode,
        field_node: &SyntaxNode,
    ) -> Option<HirExpression> {
        // Build the base expression from the base node
        let base = Box::new(self.build_expression(base_node)?);

        // Extract the field name from the field node (identifier or numeric literal for tuples)
        let field_name = field_node
            .children_with_tokens()
            .filter_map(|elem| elem.into_token())
            .find(|t| {
                t.kind() == SyntaxKind::Ident
                    || t.kind() == SyntaxKind::IntLiteral
                    || t.kind().is_keyword()
            })
            .map(|t| t.text().to_string())?;

        Some(HirExpression::FieldAccess {
            base,
            field: field_name,
        })
    }

    /// Build index access from separate base and index expression nodes
    fn build_index_access_from_parts(
        &mut self,
        base_node: &SyntaxNode,
        index_node: &SyntaxNode,
    ) -> Option<HirExpression> {
        // Build the base expression from the base node
        let base = Box::new(self.build_expression(base_node)?);

        // Parse the index expression to get the indices
        let indices: Vec<_> = index_node
            .children()
            .filter(|n| {
                matches!(
                    n.kind(),
                    SyntaxKind::LiteralExpr
                        | SyntaxKind::IdentExpr
                        | SyntaxKind::BinaryExpr
                        | SyntaxKind::UnaryExpr
                )
            })
            .collect();

        // Check if it's a range access [start:end] by looking for colon token
        let has_colon = index_node.children_with_tokens().any(|element| {
            element
                .as_token()
                .is_some_and(|t| t.kind() == SyntaxKind::Colon)
        });

        // A single index of any other form (`t[{a, b}]`, `t[(i)]`, `t[f(x)]`):
        // the assignment holding it used to be dropped without a word
        if indices.is_empty() {
            if has_colon {
                return None;
            }
            let raw_children: Vec<SyntaxNode> = index_node.children().collect();
            let index_expr = self.build_index_operand(&raw_children)?;
            return Some(HirExpression::Index(base, Box::new(index_expr)));
        }

        if has_colon && indices.len() >= 2 {
            // Range access: base[start:end]
            // BUG FIX: Split by colon position, not just first two indices
            let children_with_tokens: Vec<_> = index_node.children_with_tokens().collect();
            let colon_pos = children_with_tokens
                .iter()
                .position(|e| e.as_token().is_some_and(|t| t.kind() == SyntaxKind::Colon));

            let (before_colon, after_colon): (Vec<_>, Vec<_>) = {
                let pos = colon_pos?;
                let before: Vec<_> = children_with_tokens[..pos]
                    .iter()
                    .filter_map(|e| e.as_node())
                    .filter(|n| {
                        matches!(
                            n.kind(),
                            SyntaxKind::LiteralExpr
                                | SyntaxKind::IdentExpr
                                | SyntaxKind::BinaryExpr
                                | SyntaxKind::UnaryExpr
                        )
                    })
                    .cloned()
                    .collect();
                let after: Vec<_> = children_with_tokens[pos + 1..]
                    .iter()
                    .filter_map(|e| e.as_node())
                    .filter(|n| {
                        matches!(
                            n.kind(),
                            SyntaxKind::LiteralExpr
                                | SyntaxKind::IdentExpr
                                | SyntaxKind::BinaryExpr
                                | SyntaxKind::UnaryExpr
                        )
                    })
                    .cloned()
                    .collect();
                (before, after)
            };

            if before_colon.is_empty() || after_colon.is_empty() {
                return None;
            }

            // Use build_chained_expression to handle multiple sibling BinaryExpr nodes
            let start = Box::new(self.build_chained_expression(&before_colon)?);
            let end = Box::new(self.build_chained_expression(&after_colon)?);
            Some(HirExpression::Range(base, start, end))
        } else {
            // Single index access: base[index]
            // The index may itself be a sibling-split nested index (`mem[ptr[3:0]]`
            // parses the outer index's children as [IdentExpr(ptr), IndexExpr(3:0)]);
            // build_index_operand reassembles that shape. The `indices` filter above
            // drops IndexExpr children, so check the raw children here.
            let raw_children: Vec<SyntaxNode> = index_node.children().collect();
            if Self::is_postfix_sibling_chain(&raw_children) || Self::is_call_chain(&raw_children) {
                let index_expr = self.build_index_operand(&raw_children)?;
                return Some(HirExpression::Index(base, Box::new(index_expr)));
            }
            // Fix for Bug #30: Handle parser quirk where binary expressions are split
            // Parser creates: [IdentExpr(rd_ptr), BinaryExpr(% DEPTH)] for "rd_ptr % DEPTH"
            // The BinaryExpr only contains the operator and right operand; left operand is separate
            let index_expr = if indices.len() == 2
                && matches!(
                    indices[0].kind(),
                    SyntaxKind::IdentExpr | SyntaxKind::LiteralExpr
                )
                && indices[1].kind() == SyntaxKind::BinaryExpr
            {
                // Combine left operand (indices[0]) with binary expression (indices[1])
                let left_expr = self.build_expression(&indices[0])?;
                self.combine_expressions_with_binary(left_expr, &indices[1])?
            } else if let Some(binary_node) =
                indices.iter().find(|n| n.kind() == SyntaxKind::BinaryExpr)
            {
                // Found a standalone BinaryExpr
                self.build_expression(binary_node)?
            } else {
                // Simple index: just use the first (and only) expression
                self.build_expression(&indices[0])?
            };

            Some(HirExpression::Index(base, Box::new(index_expr)))
        }
    }

    /// Build path expression (e.g., State::Idle, fp32::ZERO)
    fn build_path_expr(&mut self, node: &SyntaxNode) -> Option<HirExpression> {
        // Get the type/enum name and variant/constant name from the tokens
        let mut idents = Vec::new();
        for elem in node.children_with_tokens() {
            if let Some(token) = elem.as_token() {
                if token.kind() == SyntaxKind::Ident {
                    idents.push(token.text().to_string());
                }
            }
        }

        if idents.len() >= 2 {
            let type_name = idents[0].clone();
            let member_name = idents[1].clone();

            // Use type metadata to determine if this is an enum variant or associated constant
            // Priority:
            // 1. Check if type_name is a known enum type with this variant -> EnumVariant
            // 2. Check if type_name is a known type with associated constants -> AssociatedConstant
            // 3. Default to EnumVariant (more common case, will error later if wrong)

            // A type parameter in scope (`T::ZERO` inside `impl Foo<T>`) names
            // an associated constant of whatever type `T` is bound to. Left to
            // the fallback below it became an enum variant of a nonexistent
            // enum `T`, which lowered to 0 without a word.
            if matches!(
                self.symbols.lookup(&type_name),
                Some(SymbolId::GenericParam(_))
            ) {
                return Some(HirExpression::AssociatedConstant {
                    type_name,
                    constant_name: member_name,
                });
            }

            // Check if type_name is a known enum type
            if let Some(user_type) = self.symbols.user_types.get(&type_name) {
                if let crate::hir::HirType::Enum(enum_def) = user_type {
                    // Verify the variant exists in this enum
                    let variant_exists = enum_def.variants.iter().any(|v| v.name == member_name);
                    if variant_exists {
                        return Some(HirExpression::EnumVariant {
                            enum_type: type_name,
                            variant: member_name,
                        });
                    }
                    // Variant doesn't exist - could be a typo, but treat as enum variant
                    // to get a proper error message later
                    return Some(HirExpression::EnumVariant {
                        enum_type: type_name,
                        variant: member_name,
                    });
                }
                // It's a known type but not an enum - treat as associated constant
                return Some(HirExpression::AssociatedConstant {
                    type_name,
                    constant_name: member_name,
                });
            }

            // Check if type_name is a built-in type with associated constants (fp32, fp16, etc.)
            let is_builtin_fp_type = matches!(
                type_name.as_str(),
                "fp32" | "fp16" | "fp64" | "bf16" | "fp8_e4m3" | "fp8_e5m2"
            );

            if is_builtin_fp_type {
                // Floating-point types have associated constants like ZERO, ONE, etc.
                return Some(HirExpression::AssociatedConstant {
                    type_name,
                    constant_name: member_name,
                });
            }

            // Unknown type - default to EnumVariant since that's more common
            // This handles cases where the enum is defined in an imported module
            // that hasn't been fully resolved yet
            Some(HirExpression::EnumVariant {
                enum_type: type_name,
                variant: member_name,
            })
        } else {
            None
        }
    }

    /// Build if expression
    fn build_if_expr(&mut self, node: &SyntaxNode) -> Option<HirExpression> {
        // Parse structure: if <condition> { <then_block> } else { <else_block> } or else if ...
        // Due to parser bug, sub-expressions may appear as siblings.
        // We need to filter based on tokens to find the correct expressions and blocks.

        // Find expressions and blocks by looking at tokens:
        // Structure: if <cond> { <then_block> } else { <else_block> }

        let mut found_if = false;
        let mut found_lbrace1 = false;
        let mut found_rbrace1 = false;
        let mut found_else = false;
        let mut found_lbrace2 = false;

        let mut condition_expr = None;
        let mut then_block = None;
        let mut else_block = None;

        for element in node.children_with_tokens() {
            match element {
                rowan::NodeOrToken::Token(t) => match t.kind() {
                    SyntaxKind::IfKw => found_if = true,
                    SyntaxKind::LBrace if !found_lbrace1 => found_lbrace1 = true,
                    SyntaxKind::RBrace if !found_rbrace1 => found_rbrace1 = true,
                    SyntaxKind::ElseKw => found_else = true,
                    SyntaxKind::LBrace if found_else && !found_lbrace2 => found_lbrace2 = true,
                    _ => {}
                },
                rowan::NodeOrToken::Node(n) => {
                    // Look for BlockExpr nodes for then and else blocks
                    if n.kind() == SyntaxKind::BlockExpr {
                        if found_lbrace1 && !found_rbrace1 && then_block.is_none() {
                            then_block = Some(n);
                        } else if found_else && else_block.is_none() {
                            else_block = Some(n);
                        }
                    }
                    // Look for condition expression and fallback for else if
                    else if matches!(
                        n.kind(),
                        SyntaxKind::LiteralExpr
                            | SyntaxKind::IdentExpr
                            | SyntaxKind::BinaryExpr
                            | SyntaxKind::UnaryExpr
                            | SyntaxKind::CallExpr
                            | SyntaxKind::FieldExpr
                            | SyntaxKind::IndexExpr
                            | SyntaxKind::PathExpr
                            | SyntaxKind::ParenExpr
                            | SyntaxKind::IfExpr
                            | SyntaxKind::MatchExpr
                            | SyntaxKind::ConcatExpr
                    ) {
                        if found_if && !found_lbrace1 {
                            // Take the LAST expression before the first brace (to handle sub-expressions)
                            condition_expr = Some(n);
                        } else if found_else && n.kind() == SyntaxKind::IfExpr {
                            // else if chain - take the IfExpr as the else block
                            else_block = Some(n);
                        }
                    }
                }
            }
        }

        // Build the condition expression
        let condition = self.build_expression(&condition_expr?)?;

        // Build then block or expression
        let then = if let Some(block_node) = then_block {
            self.build_block_expr(&block_node)?
        } else {
            // Fallback: look for a direct expression (for backwards compatibility)
            let expr_node = node.children().find(|n| {
                matches!(
                    n.kind(),
                    SyntaxKind::LiteralExpr
                        | SyntaxKind::IdentExpr
                        | SyntaxKind::BinaryExpr
                        | SyntaxKind::UnaryExpr
                        | SyntaxKind::CallExpr
                        | SyntaxKind::FieldExpr
                        | SyntaxKind::IndexExpr
                        | SyntaxKind::PathExpr
                        | SyntaxKind::ParenExpr
                        | SyntaxKind::IfExpr
                        | SyntaxKind::MatchExpr
                        | SyntaxKind::ConcatExpr
                )
            })?;
            self.build_expression(&expr_node)?
        };

        // Build else block or expression
        let else_val = if let Some(block_node) = else_block {
            if block_node.kind() == SyntaxKind::BlockExpr {
                self.build_block_expr(&block_node)?
            } else {
                // else if chain
                self.build_expression(&block_node)?
            }
        } else {
            // Fallback: look for a direct expression
            let expr_node = node
                .children()
                .skip_while(|n| n.kind() != SyntaxKind::ElseKw)
                .find(|n| {
                    matches!(
                        n.kind(),
                        SyntaxKind::LiteralExpr
                            | SyntaxKind::IdentExpr
                            | SyntaxKind::BinaryExpr
                            | SyntaxKind::UnaryExpr
                            | SyntaxKind::CallExpr
                            | SyntaxKind::FieldExpr
                            | SyntaxKind::IndexExpr
                            | SyntaxKind::PathExpr
                            | SyntaxKind::ParenExpr
                            | SyntaxKind::IfExpr
                            | SyntaxKind::MatchExpr
                            | SyntaxKind::ConcatExpr
                    )
                })?;
            self.build_expression(&expr_node)?
        };

        Some(HirExpression::If(HirIfExpr {
            condition: Box::new(condition),
            then_expr: Box::new(then),
            else_expr: Box::new(else_val),
        }))
    }

    /// Build block expression with statements and a final expression
    /// Example: { let x = 10; x + 5 } - statements followed by final expression
    fn build_block_expr(&mut self, node: &SyntaxNode) -> Option<HirExpression> {
        let mut statements = Vec::new();
        let mut result_expr = None;

        // Process all children of the BlockExpr node
        for child in node.children() {
            match child.kind() {
                // Statements
                SyntaxKind::LetStmt => {
                    // Build let statement(s) - this handles tuple destructuring too
                    let let_stmts = self.build_let_statements_from_node(&child);
                    statements.extend(let_stmts);
                }
                SyntaxKind::IfStmt => {
                    if let Some(if_stmt) = self.build_if_statement(&child) {
                        statements.push(HirStatement::If(if_stmt));
                    }
                }
                SyntaxKind::ForStmt => {
                    if let Some(for_stmt) = self.build_for_statement(&child) {
                        statements.push(HirStatement::For(for_stmt));
                    }
                }
                SyntaxKind::WhileStmt => {
                    if let Some(while_stmt) = self.build_while_statement(&child) {
                        statements.push(HirStatement::While(while_stmt));
                    }
                }
                SyntaxKind::MatchStmt => {
                    if let Some(match_stmt) = self.build_match_statement(&child) {
                        statements.push(HirStatement::Match(match_stmt));
                    }
                }
                SyntaxKind::ReturnStmt => {
                    // Return statements - build them as generic statements
                    if let Some(stmt) = self.build_statement(&child) {
                        statements.push(stmt);
                    }
                }
                SyntaxKind::Attribute => {
                    // Process attribute and set pending_mux_style for next statement/expression
                    self.process_attribute(&child);
                }
                // Expressions - the last one becomes the result
                _ if matches!(
                    child.kind(),
                    SyntaxKind::LiteralExpr
                        | SyntaxKind::IdentExpr
                        | SyntaxKind::BinaryExpr
                        | SyntaxKind::UnaryExpr
                        | SyntaxKind::CallExpr
                        | SyntaxKind::FieldExpr
                        | SyntaxKind::IndexExpr
                        | SyntaxKind::PathExpr
                        | SyntaxKind::ParenExpr
                        | SyntaxKind::IfExpr
                        | SyntaxKind::MatchExpr
                        | SyntaxKind::CastExpr
                        | SyntaxKind::TupleExpr
                        | SyntaxKind::StructLiteral
                        | SyntaxKind::ArrayLiteral
                        | SyntaxKind::ConcatExpr
                ) =>
                {
                    // BUG #170 FIX: Handle case where CastExpr is a sibling of the expression
                    // it should wrap (parser creates "ParenExpr CastExpr" as siblings instead
                    // of nesting ParenExpr inside CastExpr)
                    if child.kind() == SyntaxKind::CastExpr {
                        if let Some(built_expr) = self.build_expression(&child) {
                            result_expr = Some(built_expr);
                        } else if let Some(prev_expr) = result_expr.take() {
                            // CastExpr has no expression child - combine with previous result_expr
                            // Extract just the TypeAnnotation from the CastExpr
                            // BUG #184 FIX: Use extract_hir_type for proper type resolution
                            if let Some(target_type) = child
                                .children()
                                .find(|n| n.kind() == SyntaxKind::TypeAnnotation)
                                .map(|type_node| self.extract_hir_type(&type_node))
                            {
                                result_expr = Some(HirExpression::Cast(HirCastExpr {
                                    expr: Box::new(prev_expr),
                                    target_type,
                                }));
                            } else {
                                // No type annotation found, restore the previous expression
                                result_expr = Some(prev_expr);
                            }
                        }
                        // If neither works, result_expr stays None
                    } else {
                        // Normal case: just build the expression
                        result_expr = self.build_expression(&child);
                    }
                }
                _ => {
                    // Unknown node kind - skip
                }
            }
        }

        // If there's no explicit result expression, use a unit/void value (literal 0)
        let final_expr =
            result_expr.unwrap_or_else(|| HirExpression::Literal(HirLiteral::Integer(0)));

        Some(HirExpression::Block {
            statements,
            result_expr: Box::new(final_expr),
        })
    }

    /// Build expression with intent annotation
    /// Handles: `expr with intent::name` or `with intent::name { block }`
    fn build_with_intent_expr(&mut self, node: &SyntaxNode) -> Option<HirExpression> {
        // Extract the intent name from IntentRef child
        let intent_name = node
            .children()
            .find(|n| n.kind() == SyntaxKind::IntentRef)
            .and_then(|ref_node| {
                // IntentRef contains: 'with' 'intent' '::' ident ['+' 'intent' '::' ident]*
                // Extract the first intent name (after the '::')
                ref_node
                    .children_with_tokens()
                    .filter_map(|elem| elem.into_token())
                    .find(|t| t.kind() == SyntaxKind::Ident)
                    .map(|t| t.text().to_string())
            });

        // Map intent name to ImplStyle
        if let Some(name) = &intent_name {
            let impl_style = match name.as_str() {
                "impl_style_parallel" | "parallel" => Some(ImplStyle::Parallel),
                "impl_style_tree" | "tree" => Some(ImplStyle::Tree),
                "impl_style_sequential" | "sequential" => Some(ImplStyle::Sequential),
                "impl_style_primitive" | "primitive" => Some(ImplStyle::Primitive),
                "impl_style_auto" | "auto" => Some(ImplStyle::Auto),
                // For other intents, we'd look them up in intent definitions
                // For now, default to Auto
                _ => {
                    trace!(
                        "[HIR_INTENT] Unknown intent '{}', using Auto impl_style",
                        name
                    );
                    Some(ImplStyle::Auto)
                }
            };

            if let Some(style) = impl_style {
                self.pending_impl_style = Some(style);
            }
        }

        // Find the inner expression or block
        // For `expr with intent::name`, the expression comes before IntentRef
        // For `with intent::name { block }`, there's a BlockStmt child
        let inner_expr = node
            .children()
            .find(|n| {
                matches!(
                    n.kind(),
                    SyntaxKind::LiteralExpr
                        | SyntaxKind::IdentExpr
                        | SyntaxKind::BinaryExpr
                        | SyntaxKind::UnaryExpr
                        | SyntaxKind::CallExpr
                        | SyntaxKind::FieldExpr
                        | SyntaxKind::IndexExpr
                        | SyntaxKind::PathExpr
                        | SyntaxKind::ParenExpr
                        | SyntaxKind::IfExpr
                        | SyntaxKind::MatchExpr
                        | SyntaxKind::CastExpr
                        | SyntaxKind::TernaryExpr
                        | SyntaxKind::ConcatExpr
                        | SyntaxKind::ReplicateExpr
                        | SyntaxKind::SizedCastExpr
                        | SyntaxKind::TupleExpr
                        | SyntaxKind::ArrayLiteral
                        | SyntaxKind::StructLiteral
                        | SyntaxKind::BlockStmt
                        | SyntaxKind::BlockExpr
                )
            })
            .and_then(|n| {
                if n.kind() == SyntaxKind::BlockStmt {
                    // For block statements, build as block expression
                    self.build_block_expr(&n)
                } else {
                    self.build_expression(&n)
                }
            });

        // Clear pending impl_style after building (consumed or not)
        self.pending_impl_style = None;

        inner_expr
    }

    /// Build match expression
    fn build_match_expr(&mut self, node: &SyntaxNode) -> Option<HirExpression> {
        // Parse structure: match <expr> { <arms> }

        let expr = self.build_match_scrutinee(node)?;

        // Build match arms from MATCH_ARM_LIST
        let mut arms = Vec::new();
        if let Some(arm_list) = node
            .children()
            .find(|n| n.kind() == SyntaxKind::MatchArmList)
        {
            for arm_node in arm_list
                .children()
                .filter(|n| n.kind() == SyntaxKind::MatchArm)
            {
                if let Some(arm) = self.build_match_arm_expr(&arm_node) {
                    arms.push(arm);
                }
            }
        }

        // Use pending mux_style from attribute, then clear it
        let mux_style = self.pending_mux_style.take().unwrap_or_default();

        Some(HirExpression::Match(HirMatchExpr {
            expr: Box::new(expr),
            arms,
            mux_style,
        }))
    }

    /// Build cast expression (expr as Type)
    fn build_cast_expr(&mut self, node: &SyntaxNode) -> Option<HirExpression> {
        // CastExpr structure from parser (manual tree building):
        //   ParenExpr (or other expression)
        //   TypeAnnotation
        // BUG #18 FIX: The parser creates sibling IdentExpr + FieldExpr nodes for field access
        // Example: "my_vec.x as bit[32]" creates:
        //   CastExpr
        //     IdentExpr("my_vec")
        //     FieldExpr(".x")
        //     TypeAnnotation("bit[32]")
        // We need to combine these into FieldAccess(Ident("my_vec"), "x")

        // Check if we have both IdentExpr and FieldExpr as siblings
        let has_ident = node.children().any(|n| n.kind() == SyntaxKind::IdentExpr);
        let has_field = node.children().any(|n| n.kind() == SyntaxKind::FieldExpr);

        let expr = if has_ident && has_field {
            // Build field access from sibling Ident + Field nodes
            let base = node
                .children()
                .find(|n| n.kind() == SyntaxKind::IdentExpr)
                .and_then(|n| self.build_expression(&n))?;

            let field_text = node
                .children()
                .find(|n| n.kind() == SyntaxKind::FieldExpr)
                .map(|n| n.text().to_string())?;

            // Extract field name (remove leading '.')
            // Node text includes trivia now that whitespace is tokenized —
            // trim it or the field name carries trailing spaces and every
            // name-keyed lookup downstream misses.
            let field_name = field_text.trim_start_matches('.').trim();

            Some(HirExpression::FieldAccess {
                base: Box::new(base),
                field: field_name.to_string(),
            })
        } else {
            // Normal case: find expression child
            // BUG #95 FIX: Use .last() instead of .find() because the parser may create
            // sibling nodes (e.g., IdentExpr + CallExpr for "func(args) as Type")
            // We want the outermost/last expression node, not the first sub-expression
            node.children()
                .filter(|n| {
                    matches!(
                        n.kind(),
                        SyntaxKind::LiteralExpr
                            | SyntaxKind::IdentExpr
                            | SyntaxKind::BinaryExpr
                            | SyntaxKind::UnaryExpr
                            | SyntaxKind::CallExpr
                            | SyntaxKind::FieldExpr
                            | SyntaxKind::IndexExpr
                            | SyntaxKind::PathExpr
                            | SyntaxKind::ParenExpr
                            | SyntaxKind::IfExpr
                            | SyntaxKind::MatchExpr
                            | SyntaxKind::CastExpr // BUG #95: Support nested casts
                            | SyntaxKind::ConcatExpr // BUG #212: Support concat in cast
                            | SyntaxKind::BlockExpr // BUG #212: Support block in cast
                    )
                })
                .last()
                .and_then(|n| self.build_expression(&n))
        }?;

        // Find the target type from TypeAnnotation
        // BUG #184 FIX: Use extract_hir_type instead of build_hir_type
        // build_hir_type doesn't handle IdentType/CustomType (e.g., fp32)
        // which causes types like fp32 to fall through to default Bit(8)
        let target_type = node
            .children()
            .find(|n| n.kind() == SyntaxKind::TypeAnnotation)
            .map(|type_node| self.extract_hir_type(&type_node))?;

        Some(HirExpression::Cast(HirCastExpr {
            expr: Box::new(expr),
            target_type,
        }))
    }

    /// BUG #127 FIX: Build a Cast expression from separate expression and cast nodes
    /// This handles cases where the parser splits "expr as Type" into sibling nodes
    /// rather than nesting the expression inside the CastExpr
    fn build_cast_from_parts(
        &mut self,
        expr_node: &SyntaxNode,
        cast_node: &SyntaxNode,
    ) -> Option<HirExpression> {
        // Build the expression from expr_node
        let expr = self.build_expression(expr_node)?;

        // Find the target type from the TypeAnnotation in cast_node
        // BUG #184 FIX: Use extract_hir_type for proper type resolution
        let target_type = cast_node
            .children()
            .find(|n| n.kind() == SyntaxKind::TypeAnnotation)
            .map(|type_node| self.extract_hir_type(&type_node))?;

        Some(HirExpression::Cast(HirCastExpr {
            expr: Box::new(expr),
            target_type,
        }))
    }

    /// Build match arm for match expressions
    fn build_match_arm_expr(&mut self, node: &SyntaxNode) -> Option<HirMatchArmExpr> {
        // Find pattern
        let pattern = node
            .children()
            .find(|n| {
                matches!(
                    n.kind(),
                    SyntaxKind::LiteralPattern
                        | SyntaxKind::IdentPattern
                        | SyntaxKind::WildcardPattern
                        | SyntaxKind::TuplePattern
                )
            })
            .and_then(|n| self.build_pattern(&n))?;

        // Find optional guard
        let guard = node
            .children()
            .find(|n| n.kind() == SyntaxKind::MatchGuard)
            .and_then(|guard_node| {
                guard_node
                    .children()
                    .find(|n| {
                        matches!(
                            n.kind(),
                            SyntaxKind::LiteralExpr
                                | SyntaxKind::IdentExpr
                                | SyntaxKind::BinaryExpr
                                | SyntaxKind::UnaryExpr
                                | SyntaxKind::FieldExpr
                                | SyntaxKind::IndexExpr
                                | SyntaxKind::PathExpr
                                | SyntaxKind::ParenExpr
                                | SyntaxKind::CallExpr
                                | SyntaxKind::ArrayLiteral
                                | SyntaxKind::IfExpr
                                | SyntaxKind::MatchExpr
                                | SyntaxKind::ConcatExpr
                        )
                    })
                    .and_then(|n| self.build_expression(&n))
            });

        // Find the arm expression (after the arrow)
        // The parser structure is: MatchArm contains pattern, optional guard, and expression
        // Due to Rowan's CST, sub-expressions may appear as direct children
        // We need to find the ROOT expression node by looking at children_with_tokens
        // and finding the first expression node that comes AFTER the FatArrow (=>)

        // Find all expression nodes after the arrow
        // Take the LAST one, as it will be the outermost expression
        // (Earlier ones are sub-expressions that are also children of the outermost one)
        let expr_nodes_after_arrow: Vec<_> = node
            .children_with_tokens()
            .skip_while(|e| {
                #[allow(unknown_lints, clippy::unnecessary_map_or)]
                {
                    e.as_token()
                        .map_or(true, |t| t.kind() != SyntaxKind::FatArrow)
                }
            })
            .skip(1) // Skip the arrow itself
            .filter_map(|e| {
                e.as_node()
                    .filter(|n| {
                        matches!(
                            n.kind(),
                            SyntaxKind::LiteralExpr
                                | SyntaxKind::IdentExpr
                                | SyntaxKind::BinaryExpr
                                | SyntaxKind::UnaryExpr
                                | SyntaxKind::FieldExpr
                                | SyntaxKind::IndexExpr
                                | SyntaxKind::PathExpr
                                | SyntaxKind::ParenExpr
                                | SyntaxKind::CallExpr
                                | SyntaxKind::ArrayLiteral
                                | SyntaxKind::IfExpr
                                | SyntaxKind::MatchExpr
                                | SyntaxKind::BlockExpr // FIX: Support block expressions in match arms
                                | SyntaxKind::ConcatExpr // FIX: Support concat expressions in match arms
                                | SyntaxKind::CastExpr // BUG #94 FIX: Support cast expressions in match arms (e.g., clz32(x) as bit[32])
                        )
                    })
                    .cloned()
            })
            .collect();

        // BUG FIX: Handle split CastExpr in match arms
        // The parser may create sibling nodes for cast expressions in match arms:
        //   ParenExpr("(i_charge_max >> 2)")  CastExpr("as int[16]")
        // Instead of the expected nested structure:
        //   CastExpr(ParenExpr("(i_charge_max >> 2)"), TypeAnnotation("int[16]"))
        // When this happens, use build_cast_from_parts to combine them.
        let expr = if expr_nodes_after_arrow.len() >= 2
            && expr_nodes_after_arrow.last().map(|n| n.kind()) == Some(SyntaxKind::CastExpr)
        {
            let cast_node = &expr_nodes_after_arrow[expr_nodes_after_arrow.len() - 1];
            let inner_node = &expr_nodes_after_arrow[expr_nodes_after_arrow.len() - 2];
            // Try building the CastExpr directly first (in case it does contain its operand)
            if let Some(e) = self.build_expression(cast_node) {
                e
            } else {
                // CastExpr is incomplete — combine with the preceding expression node
                self.build_cast_from_parts(inner_node, cast_node)?
            }
        } else {
            let expr_node = expr_nodes_after_arrow.last()?;
            self.build_expression(expr_node)?
        };

        Some(HirMatchArmExpr {
            pattern,
            guard,
            expr,
        })
    }

    /// True when `nodes` is one operand the parser split into a base and its
    /// postfix operations, e.g. `[IdentExpr(s), FieldExpr(.a), IndexExpr(3:0)]`
    /// for `s.a[3:0]`. A bare `[IdentExpr(f), CallExpr(..)]` call is excluded:
    /// it is already handled wherever a CallExpr is built.
    /// A call and the postfix operations on its result, split into siblings:
    /// `f(a)` is [IdentExpr(f), CallExpr((a))], `f(a)[0]` adds an IndexExpr
    fn is_call_chain(nodes: &[SyntaxNode]) -> bool {
        nodes.len() >= 2
            && matches!(
                nodes[0].kind(),
                SyntaxKind::IdentExpr | SyntaxKind::FieldExpr | SyntaxKind::PathExpr
            )
            && nodes[1].kind() == SyntaxKind::CallExpr
            && nodes[2..].iter().all(|n| {
                matches!(
                    n.kind(),
                    SyntaxKind::FieldExpr | SyntaxKind::IndexExpr | SyntaxKind::CallExpr
                )
            })
    }

    fn is_postfix_sibling_chain(nodes: &[SyntaxNode]) -> bool {
        nodes.len() >= 2
            && matches!(
                nodes[0].kind(),
                SyntaxKind::IdentExpr
                    | SyntaxKind::FieldExpr
                    | SyntaxKind::PathExpr
                    | SyntaxKind::ParenExpr
            )
            && nodes[1..].iter().all(|n| {
                matches!(
                    n.kind(),
                    SyntaxKind::FieldExpr | SyntaxKind::IndexExpr | SyntaxKind::CallExpr
                )
            })
            && nodes[1..]
                .iter()
                .any(|n| matches!(n.kind(), SyntaxKind::FieldExpr | SyntaxKind::IndexExpr))
    }

    /// Build index expression
    /// Build the INDEX operand of an indexing expression from the index node's
    /// children, handling the parser's sibling split for nested indexed
    /// expressions.
    ///
    /// `mem[ptr[3:0]]` parses the outer index's children as siblings
    /// `[IdentExpr(ptr), IndexExpr(3:0)]`. Every call site used to pick a
    /// single child (`BinaryExpr` else first), silently DROPPING the sibling
    /// slice — `mem[ptr[3:0]]` became `mem[ptr]` (out-of-range indexing after
    /// pointer wrap; tutorial ch08 AsyncFIFO).
    fn build_index_operand(&mut self, children: &[SyntaxNode]) -> Option<HirExpression> {
        if children.is_empty() {
            return None;
        }
        // Sibling pattern: a base expression followed only by its own postfix
        // operations — `ptr[3:0]` is [IdentExpr(ptr), IndexExpr(3:0)] and
        // `s.a[3:0]` (an instance output slice) is
        // [IdentExpr(s), FieldExpr(.a), IndexExpr(3:0)]. Rebuild the whole
        // chain. Only the two-node form used to be recognised, so
        // `mem[s.a[3:0]]` indexed `mem` with the instance `s` itself and
        // failed to lower.
        // a call (`t[f(a, b)]` is [IdentExpr(f), CallExpr((a, b))])
        if Self::is_call_chain(children) {
            return self.build_chained_rhs_expression(children);
        }
        if Self::is_postfix_sibling_chain(children) {
            if children.len() == 2 && children[1].kind() == SyntaxKind::IndexExpr {
                let inner_base = self.build_expression(&children[0])?;
                return self.build_index_expr_with_base(&children[1], inner_base);
            }
            return self.build_chained_rhs_expression(children);
        }
        // Prefer BinaryExpr over IdentExpr for complex indices
        // (mem[wr_ptr % DEPTH] parses as [IdentExpr(wr_ptr), BinaryExpr(% DEPTH)])
        let index_node = children
            .iter()
            .find(|n| n.kind() == SyntaxKind::BinaryExpr)
            .or_else(|| children.first())?;
        self.build_expression(index_node)
    }

    fn build_index_expr(&mut self, node: &SyntaxNode) -> Option<HirExpression> {
        let children: Vec<_> = node.children().collect();
        // Determine if this is a range by checking for colon token
        let has_colon = node
            .children_with_tokens()
            .any(|e| e.as_token().is_some_and(|t| t.kind() == SyntaxKind::Colon));

        // WORKAROUND FOR PARSER BUG: The base expression is ALWAYS a sibling, not a child
        // Look for base in parent/siblings
        let mut base_expr = None;
        if let Some(parent) = node.parent() {
            let siblings: Vec<_> = parent.children().collect();
            if let Some(pos) = siblings.iter().position(|n| n == node) {
                if pos > 0 {
                    let prev = &siblings[pos - 1];
                    // CallExpr: `f(a, b)[0]` splits into the siblings
                    // [IdentExpr(f), CallExpr((a, b)), IndexExpr([0])]; the
                    // call result is the base. Without it the whole index
                    // expression came back None and the enclosing `let`,
                    // `return` or assignment was silently dropped.
                    // ParenExpr: `(m >> i)[0]` is [ParenExpr, IndexExpr([0])]
                    // the same way; as an operand (`(m >> i)[0] == 1`) it
                    // has no other route to its base, so the comparison,
                    // and the assignment holding it, used to vanish.
                    if matches!(
                        prev.kind(),
                        SyntaxKind::IdentExpr
                            | SyntaxKind::FieldExpr
                            | SyntaxKind::IndexExpr
                            | SyntaxKind::PathExpr
                            | SyntaxKind::CallExpr
                            | SyntaxKind::ParenExpr
                    ) {
                        base_expr = Some(prev.clone());
                    }
                }
            }
        }

        let base_expr = base_expr?;

        if has_colon {
            // Range expression: base[high:low]
            // BUG FIX: Split children by colon position (same fix as build_index_with_base)
            let children_with_tokens: Vec<_> = node.children_with_tokens().collect();
            let colon_pos = children_with_tokens
                .iter()
                .position(|e| e.as_token().is_some_and(|t| t.kind() == SyntaxKind::Colon));

            let (before_colon, after_colon): (Vec<_>, Vec<_>) = {
                let pos = colon_pos?;
                let before: Vec<_> = children_with_tokens[..pos]
                    .iter()
                    .filter_map(|e| e.as_node())
                    .filter(|n| {
                        matches!(
                            n.kind(),
                            SyntaxKind::IdentExpr
                                | SyntaxKind::LiteralExpr
                                | SyntaxKind::BinaryExpr
                        )
                    })
                    .cloned()
                    .collect();
                let after: Vec<_> = children_with_tokens[pos + 1..]
                    .iter()
                    .filter_map(|e| e.as_node())
                    .filter(|n| {
                        matches!(
                            n.kind(),
                            SyntaxKind::IdentExpr
                                | SyntaxKind::LiteralExpr
                                | SyntaxKind::BinaryExpr
                        )
                    })
                    .cloned()
                    .collect();
                (before, after)
            };

            if before_colon.is_empty() || after_colon.is_empty() {
                return None;
            }

            // Use build_chained_expression to handle multiple sibling BinaryExpr nodes
            let base = Box::new(self.build_expression(&base_expr)?);
            let high = Box::new(self.build_chained_expression(&before_colon)?);
            let low = Box::new(self.build_chained_expression(&after_colon)?);
            Some(HirExpression::Range(base, high, low))
        } else {
            // Single index: base[index]
            // children should be [index] (or sibling-split nested index)
            if children.is_empty() {
                return None;
            }

            let base = Box::new(self.build_expression(&base_expr)?);
            let index = Box::new(self.build_index_operand(&children)?);
            Some(HirExpression::Index(base, index))
        }
    }

    /// Build index expression with an explicitly provided base (BUG #188 FIX)
    /// Used when the parser creates IdentExpr and IndexExpr as siblings (not parent-child)
    fn build_index_expr_with_base(
        &mut self,
        node: &SyntaxNode,
        base: HirExpression,
    ) -> Option<HirExpression> {
        let children: Vec<_> = node.children().collect();
        // Determine if this is a range by checking for colon token
        let has_colon = node
            .children_with_tokens()
            .any(|e| e.as_token().is_some_and(|t| t.kind() == SyntaxKind::Colon));

        if has_colon {
            // Range expression: base[high:low]
            // BUG FIX: Split children by colon position and use build_chained_expression
            let children_with_tokens: Vec<_> = node.children_with_tokens().collect();
            let colon_pos = children_with_tokens
                .iter()
                .position(|e| e.as_token().is_some_and(|t| t.kind() == SyntaxKind::Colon));

            let (before_colon, after_colon): (Vec<_>, Vec<_>) = {
                let pos = colon_pos?;
                let before: Vec<_> = children_with_tokens[..pos]
                    .iter()
                    .filter_map(|e| e.as_node())
                    .filter(|n| {
                        matches!(
                            n.kind(),
                            SyntaxKind::IdentExpr
                                | SyntaxKind::LiteralExpr
                                | SyntaxKind::BinaryExpr
                        )
                    })
                    .cloned()
                    .collect();
                let after: Vec<_> = children_with_tokens[pos + 1..]
                    .iter()
                    .filter_map(|e| e.as_node())
                    .filter(|n| {
                        matches!(
                            n.kind(),
                            SyntaxKind::IdentExpr
                                | SyntaxKind::LiteralExpr
                                | SyntaxKind::BinaryExpr
                        )
                    })
                    .cloned()
                    .collect();
                (before, after)
            };

            if before_colon.is_empty() || after_colon.is_empty() {
                return None;
            }

            let high = Box::new(self.build_chained_expression(&before_colon)?);
            let low = Box::new(self.build_chained_expression(&after_colon)?);
            Some(HirExpression::Range(Box::new(base), high, low))
        } else {
            // Single index: base[index] (or sibling-split nested index)
            if children.is_empty() {
                return None;
            }

            let index = Box::new(self.build_index_operand(&children)?);
            Some(HirExpression::Index(Box::new(base), index))
        }
    }

    /// Build protocol (stub)
    fn build_protocol(&mut self, node: &SyntaxNode) -> Option<HirProtocol> {
        let id = self.next_protocol_id();
        let name = self.extract_name(node)?;

        // Build protocol signals
        let mut signals = Vec::new();
        if let Some(signal_list) = node.first_child_of_kind(SyntaxKind::ProtocolSignalList) {
            for signal_node in signal_list.children_of_kind(SyntaxKind::ProtocolSignal) {
                if let Some(signal) = self.build_protocol_signal(&signal_node) {
                    signals.push(signal);
                }
            }
        }

        Some(HirProtocol { id, name, signals })
    }

    /// Build protocol signal
    fn build_protocol_signal(&mut self, node: &SyntaxNode) -> Option<HirProtocolSignal> {
        // Extract signal name
        let name = node
            .children_with_tokens()
            .filter_map(|elem| elem.into_token())
            .find(|t| t.kind() == SyntaxKind::Ident)
            .map(|t| t.text().to_string())?;

        // Extract direction
        let direction = {
            let direction_node = node.first_child_of_kind(SyntaxKind::ProtocolDirection)?;
            if direction_node
                .first_token_of_kind(SyntaxKind::InKw)
                .is_some()
            {
                HirProtocolDirection::In
            } else if direction_node
                .first_token_of_kind(SyntaxKind::OutKw)
                .is_some()
            {
                HirProtocolDirection::Out
            } else {
                return None;
            }
        };

        // Extract type
        let signal_type =
            if let Some(type_annotation) = node.first_child_of_kind(SyntaxKind::TypeAnnotation) {
                self.extract_hir_type(&type_annotation)
            } else {
                HirType::Custom("unknown".to_string())
            };

        Some(HirProtocolSignal {
            name,
            direction,
            signal_type,
        })
    }

    /// Build intent with constraints
    fn build_intent(&mut self, node: &SyntaxNode) -> Option<HirIntent> {
        let id = self.next_intent_id();
        let name = self.extract_name(node)?;

        // Check for single-line intent syntax: `intent parallel = mux_style::parallel;`
        // or `intent pipelined = pipeline_style::manual;`
        // This creates an IntentValue node containing the value expression
        if let Some(intent_value) = node.first_child_of_kind(SyntaxKind::IntentValue) {
            // Extract the intent value path (e.g., "mux_style::parallel")
            if let Some(mux_style) = self.extract_mux_style_from_intent_value(&intent_value) {
                // Store this intent's mux_style for later lookup
                self.intent_mux_styles.insert(name.clone(), mux_style);
            }
            // Extract pipeline_style (e.g., "pipeline_style::manual")
            if let Some(pipeline_style) =
                self.extract_pipeline_style_from_intent_value(&intent_value)
            {
                // Store this intent's pipeline_style for later lookup
                self.intent_pipeline_styles
                    .insert(name.clone(), pipeline_style);
            }
            // Extract impl_style (e.g., "impl_style::parallel")
            if let Some(impl_style) = self.extract_impl_style_from_intent_value(&intent_value) {
                // Store this intent's impl_style for later lookup
                self.intent_impl_styles.insert(name.clone(), impl_style);
            }

            // Single-line intents don't have traditional constraints
            return Some(HirIntent {
                id,
                name,
                description: String::new(),
                constraints: Vec::new(),
            });
        }

        // Parse intent constraints (block form)
        let mut constraints = Vec::new();
        if let Some(constraint_list) = node.first_child_of_kind(SyntaxKind::IntentConstraintList) {
            for constraint_node in constraint_list.children() {
                if constraint_node.kind() == SyntaxKind::IntentConstraint {
                    if let Some(constraint) = self.build_intent_constraint(&constraint_node) {
                        constraints.push(constraint);
                    }
                }
            }
        }

        Some(HirIntent {
            id,
            name,
            description: String::new(),
            constraints,
        })
    }

    /// Extract MuxStyle from single-line intent value like `mux_style::parallel`
    fn extract_mux_style_from_intent_value(&self, node: &SyntaxNode) -> Option<MuxStyle> {
        // Collect all identifier tokens from the intent value
        let tokens: Vec<String> = node
            .children_with_tokens()
            .filter_map(|elem| elem.into_token())
            .filter(|token| token.kind() == SyntaxKind::Ident)
            .map(|token| token.text().to_string())
            .collect();

        // Check for mux_style::parallel or mux_style::priority patterns
        if tokens.len() >= 2 && tokens[0] == "mux_style" {
            match tokens[1].as_str() {
                "parallel" => return Some(MuxStyle::Parallel),
                "priority" => return Some(MuxStyle::Priority),
                "auto" => return Some(MuxStyle::Auto),
                _ => {}
            }
        }

        // Also check for direct intent name references (e.g., `parallel` alone)
        // This supports composition: `intent fast = parallel + critical;`
        if tokens.len() == 1 {
            if let Some(&style) = self.intent_mux_styles.get(&tokens[0]) {
                return Some(style);
            }
        }

        None
    }

    /// Extract PipelineStyle from single-line intent value like `pipeline_style::manual`
    fn extract_pipeline_style_from_intent_value(&self, node: &SyntaxNode) -> Option<PipelineStyle> {
        // Collect all identifier tokens from the intent value
        let tokens: Vec<String> = node
            .children_with_tokens()
            .filter_map(|elem| elem.into_token())
            .filter(|token| token.kind() == SyntaxKind::Ident)
            .map(|token| token.text().to_string())
            .collect();

        // Check for pipeline_style::manual or pipeline_style::combinational patterns
        if tokens.len() >= 2 && tokens[0] == "pipeline_style" {
            match tokens[1].as_str() {
                "auto" => return Some(PipelineStyle::Auto),
                "combinational" => return Some(PipelineStyle::Combinational),
                "manual" => return Some(PipelineStyle::Manual),
                "retimed" => return Some(PipelineStyle::Retimed),
                _ => {}
            }
        }

        // Also check for direct intent name references (e.g., `pipelined` alone)
        // This supports composition: `intent fast = pipelined + parallel;`
        if tokens.len() == 1 {
            if let Some(&style) = self.intent_pipeline_styles.get(&tokens[0]) {
                return Some(style);
            }
        }

        None
    }

    /// Extract ImplStyle from single-line intent value like `impl_style::parallel`
    fn extract_impl_style_from_intent_value(&self, node: &SyntaxNode) -> Option<ImplStyle> {
        // Collect all identifier tokens from the intent value
        let tokens: Vec<String> = node
            .children_with_tokens()
            .filter_map(|elem| elem.into_token())
            .filter(|token| token.kind() == SyntaxKind::Ident)
            .map(|token| token.text().to_string())
            .collect();

        // Check for impl_style::parallel or impl_style::tree patterns
        if tokens.len() >= 2 && tokens[0] == "impl_style" {
            match tokens[1].as_str() {
                "auto" => return Some(ImplStyle::Auto),
                "parallel" => return Some(ImplStyle::Parallel),
                "tree" => return Some(ImplStyle::Tree),
                "sequential" => return Some(ImplStyle::Sequential),
                "primitive" => return Some(ImplStyle::Primitive),
                _ => {}
            }
        }

        // Also check for direct intent name references (e.g., `fast_impl` alone)
        // This supports composition: `intent fast = impl_style::parallel;`
        if tokens.len() == 1 {
            if let Some(&style) = self.intent_impl_styles.get(&tokens[0]) {
                return Some(style);
            }
        }

        None
    }

    /// Process an Attribute node and set pending_mux_style/pending_pipeline_style/pending_impl_style/pending_unroll_config/pending_memory_config if applicable
    /// Called when we see `#[parallel]` or `#[mux_style::parallel]` or `#[pipeline_style::manual]` or `#[impl_style::parallel]` or `#[unroll]` or `#[memory(depth=N)]` before a statement
    fn process_attribute(&mut self, node: &SyntaxNode) {
        // Extract the intent/attribute name from the Attribute node
        // Attribute contains IntentValue which contains identifiers
        if let Some(intent_value) = node.first_child_of_kind(SyntaxKind::IntentValue) {
            // Try to extract unroll config (e.g., #[unroll] or #[unroll(4)])
            if let Some(config) = self.extract_unroll_config_from_intent_value(&intent_value) {
                self.pending_unroll_config = Some(config);
                return;
            }

            // Try to extract mux_style directly (e.g., #[mux_style::parallel])
            if let Some(style) = self.extract_mux_style_from_intent_value(&intent_value) {
                self.pending_mux_style = Some(style);
                return;
            }

            // Try to extract pipeline_style directly (e.g., #[pipeline_style::manual])
            if let Some(style) = self.extract_pipeline_style_from_intent_value(&intent_value) {
                self.pending_pipeline_style = Some(style);
                return;
            }

            // Try to extract impl_style directly (e.g., #[impl_style::parallel])
            if let Some(style) = self.extract_impl_style_from_intent_value(&intent_value) {
                self.pending_impl_style = Some(style);
                return;
            }

            // Expected latency of an instance (e.g., #[latency(4)])
            if let Some(latency) = Self::extract_latency_from_intent_value(&intent_value) {
                self.pending_latency = Some(latency);
                return;
            }

            // Try to extract pipeline config (e.g., #[pipeline(stages=3)])
            if let Some(config) = self.extract_pipeline_config_from_intent_value(&intent_value) {
                self.pending_pipeline_config = Some(config);
                return;
            }

            // Try to extract memory config (e.g., #[memory(depth=1024)])
            if let Some(config) = self.extract_memory_config_from_intent_value(&intent_value) {
                self.pending_memory_config = Some(config);
                return;
            }

            // Try to extract trace config (e.g., #[trace] or #[trace(group="debug")])
            if let Some(config) = self.extract_trace_config_from_intent_value(&intent_value) {
                self.pending_trace_config = Some(config);
                return;
            }

            // Try to extract CDC config (e.g., #[cdc] or #[cdc(sync_stages=3)])
            if let Some(config) = self.extract_cdc_config_from_intent_value(&intent_value) {
                self.pending_cdc_config = Some(config);
                return;
            }

            // A timing exception (#[multicycle(2)], #[false_path], #[max_delay(3ns)])
            if let Some(exception) = self.extract_path_exception_from_intent_value(&intent_value) {
                if let Some(exception) = exception {
                    self.pending_path_exception = Some((exception, node.clone()));
                }
                return;
            }

            // Try to extract vendor IP config (e.g., #[xilinx_ip("xpm_fifo_sync")])
            if let Some(config) = self.extract_vendor_ip_config_from_intent_value(&intent_value) {
                self.pending_vendor_ip_config = Some(config);
                return;
            }

            // Try to extract compiled IP config (e.g., #[compiled_ip("path.skb")])
            if let Some(config) = self.extract_compiled_ip_config_from_intent_value(&intent_value) {
                self.pending_compiled_ip_config = Some(config);
                return;
            }

            // Try to extract breakpoint config (e.g., #[breakpoint] or #[breakpoint(condition="...")])
            if let Some(config) = self.extract_breakpoint_config_from_intent_value(&intent_value) {
                self.pending_breakpoint_config = Some(config);
                return;
            }

            // Try to extract power config (e.g., #[retention], #[isolation], #[pdc], #[level_shift])
            if let Some(config) = self.extract_power_config_from_intent_value(&intent_value) {
                self.pending_power_config = Some(config);
                return;
            }

            // Try to extract safety config (e.g., #[implements(GoalName::MechanismName)])
            if let Some(config) = self.extract_safety_config_from_intent_value(&intent_value) {
                self.pending_safety_config = Some(config);
                return;
            }

            // Try to extract safety mechanism config (e.g., #[safety_mechanism(type: crc, dc: 99.0)])
            if let Some(config) =
                self.extract_safety_mechanism_config_from_intent_value(&intent_value)
            {
                self.pending_safety_mechanism_config = Some(config);
                return;
            }

            // Check for #[detection_signal] or #[detection_signal(mode = "...")] attribute on ports
            if let Some(config) = self.extract_detection_config_from_intent_value(&intent_value) {
                self.pending_detection_config = Some(config);
                return;
            }

            // Check for #[power_domain("name")] attribute for CCF analysis
            if let Some(config) = self.extract_power_domain_config_from_intent_value(&intent_value)
            {
                self.pending_power_domain_config = Some(config);
                return;
            }

            // Check for #[seooc(asil = "D")] attribute for SEooC analysis
            if let Some(config) = self.extract_seooc_config_from_intent_value(&intent_value) {
                self.pending_seooc_config = Some(config);
                return;
            }

            // Check for #[assumed_mechanism(...)] attribute - collect multiple
            if let Some(config) = self.extract_assumed_mechanism_from_intent_value(&intent_value) {
                self.pending_assumed_mechanisms.push(config);
                return;
            }

            // Otherwise, look up the intent by name (e.g., #[parallel] or #[pipelined])
            let tokens: Vec<String> = intent_value
                .children_with_tokens()
                .filter_map(|elem| elem.into_token())
                .filter(|token| token.kind() == SyntaxKind::Ident)
                .map(|token| token.text().to_string())
                .collect();

            if let Some(intent_name) = tokens.first() {
                // Check mux_style intents
                if let Some(&style) = self.intent_mux_styles.get(intent_name) {
                    self.pending_mux_style = Some(style);
                }
                // Check pipeline_style intents
                if let Some(&style) = self.intent_pipeline_styles.get(intent_name) {
                    self.pending_pipeline_style = Some(style);
                }
                // Check impl_style intents
                if let Some(&style) = self.intent_impl_styles.get(intent_name) {
                    self.pending_impl_style = Some(style);
                }
            }
        }
    }

    /// `#[latency(N)]`: the latency in cycles an instance is expected to have
    fn extract_latency_from_intent_value(intent_value: &SyntaxNode) -> Option<u32> {
        let tokens: Vec<_> = intent_value
            .descendants_with_tokens()
            .filter_map(|e| e.into_token())
            .filter(|t| !t.kind().is_trivia())
            .collect();
        let first = tokens.first()?;
        if first.kind() != SyntaxKind::Ident || first.text() != "latency" {
            return None;
        }
        tokens
            .iter()
            .find(|t| t.kind() == SyntaxKind::IntLiteral)
            .and_then(|t| t.text().replace('_', "").parse().ok())
    }

    /// Extract unroll config from an IntentValue node
    /// Handles: #[unroll] -> Full, #[unroll(4)] -> Factor(4)
    fn extract_unroll_config_from_intent_value(
        &self,
        intent_value: &SyntaxNode,
    ) -> Option<UnrollConfig> {
        // Get all tokens from the intent value
        let tokens: Vec<_> = intent_value
            .children_with_tokens()
            .filter_map(|elem| elem.into_token())
            .collect();

        // Look for "unroll" identifier
        let has_unroll = tokens
            .iter()
            .any(|t| t.kind() == SyntaxKind::Ident && t.text() == "unroll");

        if !has_unroll {
            return None;
        }

        // Look for a number argument (for Factor variant)
        let factor = tokens.iter().find_map(|t| {
            if t.kind() == SyntaxKind::IntLiteral {
                t.text().parse::<u32>().ok()
            } else {
                None
            }
        });

        match factor {
            Some(n) => Some(UnrollConfig::Factor(n)),
            None => Some(UnrollConfig::Full),
        }
    }

    /// Extract pipeline config from an IntentValue node
    /// Handles: #[pipeline(stages=N)] -> PipelineConfig with N stages
    fn extract_pipeline_config_from_intent_value(
        &self,
        intent_value: &SyntaxNode,
    ) -> Option<PipelineConfig> {
        // Recursively collect all tokens from the intent value and its children
        fn collect_all_tokens(
            node: &SyntaxNode,
        ) -> Vec<rowan::SyntaxToken<crate::syntax::SkalplLanguage>> {
            let mut tokens = Vec::new();
            for elem in node.children_with_tokens() {
                match elem {
                    rowan::NodeOrToken::Token(token) => tokens.push(token),
                    rowan::NodeOrToken::Node(child) => tokens.extend(collect_all_tokens(&child)),
                }
            }
            tokens
        }

        let tokens = collect_all_tokens(intent_value);

        // #[retime]: latency kept, registers may move
        let idents: Vec<&str> = tokens
            .iter()
            .filter(|t| t.kind() == SyntaxKind::Ident)
            .map(|t| t.text())
            .collect();
        if idents == ["retime"] {
            return Some(PipelineConfig::retime_only());
        }

        // Look for "pipeline" identifier
        let has_pipeline = idents.contains(&"pipeline");

        if !has_pipeline {
            return None;
        }

        // #[pipeline(stages = N)], #[pipeline(max_stages = N)] or a bare
        // #[pipeline]; also target_freq = Hz and auto_balance
        let mut stages: Option<u32> = None;
        let mut max_stages: Option<u32> = None;
        let mut target_freq: Option<u64> = None;
        let mut auto_balance = false;
        let mut key: Option<&str> = None;

        for token in tokens.iter() {
            match token.kind() {
                SyntaxKind::Ident => match token.text() {
                    "stages" => key = Some("stages"),
                    "max_stages" => key = Some("max_stages"),
                    "target_freq" => key = Some("target_freq"),
                    "auto_balance" => {
                        auto_balance = true;
                        key = None;
                    }
                    _ => {}
                },
                SyntaxKind::IntLiteral => {
                    // Remove underscores from integer literals like "100_000_000"
                    let text = token.text().replace('_', "");
                    match key.take() {
                        Some("stages") => stages = text.parse().ok(),
                        Some("max_stages") => max_stages = text.parse().ok(),
                        Some("target_freq") => target_freq = text.parse().ok(),
                        _ => {}
                    }
                }
                _ => {}
            }
        }

        // Without stages = N, synthesis picks the latency (recorded in the
        // pipeline lock file and filled in from there)
        let config = PipelineConfig {
            stages: stages.unwrap_or(0),
            target_freq,
            auto_balance,
            auto: stages.is_none(),
            max_stages,
            retime_only: false,
        };

        Some(config)
    }

    /// Extract memory config from an IntentValue node
    /// Handles: #[memory(depth=N)] or #[memory(depth=N, width=M, style=block)]
    fn extract_memory_config_from_intent_value(
        &mut self,
        intent_value: &SyntaxNode,
    ) -> Option<MemoryConfig> {
        // Recursively collect all tokens from the intent value and its children
        fn collect_all_tokens(
            node: &SyntaxNode,
        ) -> Vec<rowan::SyntaxToken<crate::syntax::SkalplLanguage>> {
            let mut tokens = Vec::new();
            for elem in node.children_with_tokens() {
                match elem {
                    rowan::NodeOrToken::Token(token) => tokens.push(token),
                    rowan::NodeOrToken::Node(child) => tokens.extend(collect_all_tokens(&child)),
                }
            }
            tokens
        }

        let tokens = collect_all_tokens(intent_value);

        // Look for "memory" identifier
        let has_memory = tokens
            .iter()
            .any(|t| t.kind() == SyntaxKind::Ident && t.text() == "memory");

        if !has_memory {
            return None;
        }

        // Parse key=value pairs
        let mut depth: Option<u32> = None;
        let mut width: Option<u32> = None;
        let mut ports: Option<u32> = None;
        let mut style: Option<MemoryStyle> = None;
        let mut read_latency: Option<u32> = None;
        let mut read_only = false;
        let mut unknown_style: Option<String> = None;
        let mut init_file: Option<String> = None;

        let mut current_key: Option<&str> = None;

        for token in tokens.iter() {
            if token.kind() == SyntaxKind::Ident {
                let text = token.text();
                match text {
                    "depth" | "width" | "ports" | "style" | "read_latency" | "init" => {
                        current_key = Some(text);
                    }
                    "read_only" | "rom" => {
                        read_only = true;
                        current_key = None;
                    }
                    "block" => {
                        if current_key == Some("style") {
                            style = Some(MemoryStyle::Block);
                        }
                        current_key = None;
                    }
                    "distributed" => {
                        if current_key == Some("style") {
                            style = Some(MemoryStyle::Distributed);
                        }
                        current_key = None;
                    }
                    "ultra" => {
                        if current_key == Some("style") {
                            style = Some(MemoryStyle::Ultra);
                        }
                        current_key = None;
                    }
                    // `registers` is the spelling the guide documents and the
                    // one the emitted attribute uses; accept both.
                    "register" | "registers" => {
                        if current_key == Some("style") {
                            style = Some(MemoryStyle::Register);
                        }
                        current_key = None;
                    }
                    "auto" => {
                        if current_key == Some("style") {
                            style = Some(MemoryStyle::Auto);
                        }
                        current_key = None;
                    }
                    // An unrecognized style used to fall through here and be
                    // SILENTLY IGNORED, leaving the memory on Auto: a typo, or
                    // the documented-but-unhandled `registers`, produced no
                    // ram_style attribute and no diagnostic.
                    other if current_key == Some("style") => {
                        unknown_style = Some(other.to_string());
                        current_key = None;
                    }
                    _ => {}
                }
            } else if token.kind() == SyntaxKind::StringLiteral && current_key == Some("init") {
                init_file = Some(token.text().trim_matches('"').to_string());
                current_key = None;
            } else if token.kind() == SyntaxKind::IntLiteral {
                // Remove underscores from integer literals like "1_024"
                let text = token.text().replace('_', "");
                if let Ok(val) = text.parse::<u32>() {
                    match current_key {
                        Some("depth") => depth = Some(val),
                        Some("width") => width = Some(val),
                        Some("ports") => ports = Some(val),
                        Some("read_latency") => read_latency = Some(val),
                        _ => {
                            // First number without key is assumed to be depth
                            if depth.is_none() {
                                depth = Some(val);
                            }
                        }
                    }
                    current_key = None;
                }
            }
        }

        if let Some(bad) = unknown_style {
            self.errors.push(HirError {
                message: format!(
                    "#[memory]: unknown style `{}` — expected auto, block, distributed, ultra, or registers",
                    bad
                ),
                span: self.make_span(intent_value),
            });
        }

        // depth is required
        let depth = depth?;

        let init = init_file.and_then(|name| {
            let loaded = crate::memory_init::load_hex_file(&name, self.source_file.as_deref())
                .and_then(|words| {
                    if words.len() > depth as usize {
                        Err(format!(
                            "`{name}` holds {} words but the memory has {depth}",
                            words.len()
                        ))
                    } else {
                        Ok(words)
                    }
                });
            match loaded {
                Ok(words) => Some(words),
                Err(message) => {
                    self.errors.push(HirError {
                        message: format!("#[memory]: init: {message}"),
                        span: self.make_span(intent_value),
                    });
                    None
                }
            }
        });
        if init.is_some() && style == Some(MemoryStyle::Register) {
            self.errors.push(HirError {
                message: "#[memory]: init is not supported with style=registers; \
                          use auto, block or distributed"
                    .to_string(),
                span: self.make_span(intent_value),
            });
        }

        Some(MemoryConfig {
            depth,
            width,
            ports: ports.unwrap_or(1),
            style: style.unwrap_or_default(),
            read_latency: read_latency.unwrap_or(1),
            read_only,
            init,
        })
    }

    /// Extract trace config from an IntentValue node
    /// Handles: #[trace] or #[trace(group="debug", radix=hex)]
    fn extract_trace_config_from_intent_value(
        &mut self,
        intent_value: &SyntaxNode,
    ) -> Option<TraceConfig> {
        // Recursively collect all tokens from the intent value and its children
        fn collect_all_tokens(
            node: &SyntaxNode,
        ) -> Vec<rowan::SyntaxToken<crate::syntax::SkalplLanguage>> {
            let mut tokens = Vec::new();
            for elem in node.children_with_tokens() {
                match elem {
                    rowan::NodeOrToken::Token(token) => tokens.push(token),
                    rowan::NodeOrToken::Node(child) => tokens.extend(collect_all_tokens(&child)),
                }
            }
            tokens
        }

        let tokens = collect_all_tokens(intent_value);

        // Look for "trace" identifier
        let has_trace = tokens
            .iter()
            .any(|t| t.kind() == SyntaxKind::Ident && t.text() == "trace");

        if !has_trace {
            return None;
        }

        // Parse key=value pairs
        let mut group: Option<String> = None;
        let mut radix: Option<TraceRadix> = None;
        let mut display_name: Option<String> = None;

        let mut current_key: Option<&str> = None;
        let mut unknown: Option<String> = None;

        for token in tokens.iter() {
            // Handle both identifiers and keywords (like 'group')
            let is_ident_or_keyword =
                token.kind() == SyntaxKind::Ident || token.kind() == SyntaxKind::GroupKw;

            if is_ident_or_keyword {
                let text = token.text();
                match text {
                    "group" | "radix" | "name" | "display_name" => {
                        current_key = Some(text);
                    }
                    "binary" | "bin" => {
                        if current_key == Some("radix") {
                            radix = Some(TraceRadix::Binary);
                        }
                        current_key = None;
                    }
                    "hex" | "hexadecimal" => {
                        if current_key == Some("radix") {
                            radix = Some(TraceRadix::Hex);
                        }
                        current_key = None;
                    }
                    "unsigned" | "decimal" => {
                        if current_key == Some("radix") {
                            radix = Some(TraceRadix::Unsigned);
                        }
                        current_key = None;
                    }
                    "signed" => {
                        if current_key == Some("radix") {
                            radix = Some(TraceRadix::Signed);
                        }
                        current_key = None;
                    }
                    "ascii" => {
                        if current_key == Some("radix") {
                            radix = Some(TraceRadix::Ascii);
                        }
                        current_key = None;
                    }
                    // A silent `_ => {}` here meant a typo'd radix
                    // (`radix = hexx`) or key (`grp = "x"`) was accepted and
                    // dropped — the annotation looked applied and did nothing.
                    "trace" => {}
                    other => {
                        if current_key == Some("radix") {
                            unknown = Some(format!(
                                "unknown radix `{}` — expected binary, hex, unsigned, signed, or ascii",
                                other
                            ));
                        } else {
                            unknown = Some(format!(
                                "unknown key `{}` — expected group, radix, name, or display_name",
                                other
                            ));
                        }
                        current_key = None;
                    }
                }
            } else if token.kind() == SyntaxKind::StringLiteral {
                // String values for group or display_name
                let text = token.text();
                // Remove quotes from string literal
                let unquoted = text.trim_matches('"').to_string();
                match current_key {
                    Some("group") => group = Some(unquoted),
                    Some("name") | Some("display_name") => display_name = Some(unquoted),
                    _ => {}
                }
                current_key = None;
            }
        }

        if let Some(msg) = unknown {
            self.errors.push(HirError {
                message: format!("#[trace]: {}", msg),
                span: self.make_span(intent_value),
            });
        }

        // Return trace config (even with all defaults)
        Some(TraceConfig {
            group,
            radix: radix.unwrap_or_default(),
            display_name,
        })
    }

    /// Read a timing exception attribute: `#[multicycle(N)]`,
    /// `#[false_path]` or `#[max_delay(<time>)]`. `None` when the attribute
    /// is another one; `Some(None)` when it is one of these but wrong (the
    /// error is reported here).
    fn extract_path_exception_from_intent_value(
        &mut self,
        intent_value: &SyntaxNode,
    ) -> Option<Option<crate::hir::PathException>> {
        use crate::hir::{DelayAmount, PathException};
        let tokens: Vec<_> = intent_value
            .descendants_with_tokens()
            .filter_map(|e| e.into_token())
            .filter(|t| !t.kind().is_trivia())
            .collect();
        let name = tokens.first()?;
        if name.kind() != SyntaxKind::Ident {
            return None;
        }
        let name = name.text().to_string();
        if !matches!(name.as_str(), "multicycle" | "false_path" | "max_delay") {
            return None;
        }
        // What stands between the parentheses
        let arguments: Vec<_> = tokens[1..]
            .iter()
            .filter(|t| !matches!(t.kind(), SyntaxKind::LParen | SyntaxKind::RParen))
            .collect();
        let result = match name.as_str() {
            "false_path" => {
                if arguments.is_empty() {
                    Ok(PathException::FalsePath)
                } else {
                    Err("#[false_path] takes no argument".to_string())
                }
            }
            "multicycle" => match arguments.as_slice() {
                [cycles] if cycles.kind() == SyntaxKind::IntLiteral => {
                    match cycles.text().replace('_', "").parse::<u32>() {
                        Ok(cycles) if cycles >= 2 => Ok(PathException::Multicycle(cycles)),
                        _ => Err(format!(
                            "#[multicycle({})]: the number of clock periods must be 2 or more \
                             (1 is how every register is timed)",
                            cycles.text()
                        )),
                    }
                }
                _ => Err(
                    "#[multicycle(N)] takes the number of clock periods the register's paths \
                     have, as in #[multicycle(2)]"
                        .to_string(),
                ),
            },
            _ => {
                let number = arguments.first().filter(|t| {
                    matches!(t.kind(), SyntaxKind::IntLiteral | SyntaxKind::FloatLiteral)
                });
                let unit: String = arguments.iter().skip(1).map(|t| t.text()).collect();
                match number.and_then(|t| t.text().replace('_', "").parse::<f64>().ok()) {
                    Some(number) => match DelayAmount::parse(number, &unit) {
                        Ok(DelayAmount::Picoseconds(picoseconds)) if picoseconds > 0.0 => {
                            Ok(PathException::MaxDelay { picoseconds })
                        }
                        Ok(DelayAmount::Picoseconds(_)) => {
                            Err("#[max_delay]: the time must be more than zero".to_string())
                        }
                        Ok(DelayAmount::ShareOfPeriod(_)) => Err(
                            "#[max_delay] takes a time, as in #[max_delay(3ns)]: it holds \
                             whatever the clock"
                                .to_string(),
                        ),
                        Err(message) => Err(format!("#[max_delay]: {message}")),
                    },
                    None => Err(
                        "#[max_delay(T)] takes the time the register's paths have, as in \
                         #[max_delay(3ns)]"
                            .to_string(),
                    ),
                }
            }
        };
        match result {
            Ok(exception) => Some(Some(exception)),
            Err(message) => {
                // An implementation's attributes are read on two passes
                let span = self.make_span(intent_value);
                if !self
                    .errors
                    .iter()
                    .any(|e| e.message == message && e.span == span)
                {
                    self.errors.push(HirError { message, span });
                }
                Some(None)
            }
        }
    }

    /// Extract CDC config from an IntentValue node
    /// Handles: #[cdc] or #[cdc(sync_stages=3)] or #[cdc(from='src, to='dst, cdc_type=gray)]
    ///
    /// Integrates with the lifetime-based clock domain system:
    /// - `from = 'src` references source clock domain lifetime
    /// - `to = 'dst` references destination clock domain lifetime
    fn extract_cdc_config_from_intent_value(
        &mut self,
        intent_value: &SyntaxNode,
    ) -> Option<CdcConfig> {
        // Recursively collect all tokens from the intent value and its children
        fn collect_all_tokens(
            node: &SyntaxNode,
        ) -> Vec<rowan::SyntaxToken<crate::syntax::SkalplLanguage>> {
            let mut tokens = Vec::new();
            for elem in node.children_with_tokens() {
                match elem {
                    rowan::NodeOrToken::Token(token) => tokens.push(token),
                    rowan::NodeOrToken::Node(child) => tokens.extend(collect_all_tokens(&child)),
                }
            }
            tokens
        }

        let tokens = collect_all_tokens(intent_value);
        let mut unknown: Option<String> = None;

        // Look for "cdc" identifier
        let has_cdc = tokens
            .iter()
            .any(|t| t.kind() == SyntaxKind::Ident && t.text() == "cdc");

        if !has_cdc {
            return None;
        }

        // Parse key=value pairs
        let mut sync_stages: Option<u32> = None;
        let mut cdc_type: Option<CdcType> = None;
        let mut from_domain: Option<String> = None;
        let mut to_domain: Option<String> = None;

        let mut current_key: Option<&str> = None;

        for token in tokens.iter() {
            if token.kind() == SyntaxKind::Ident {
                let text = token.text();
                match text {
                    // Keys for domain references
                    "from" | "from_domain" | "src" | "source" => {
                        current_key = Some("from");
                    }
                    "to" | "to_domain" | "dst" | "dest" | "destination" => {
                        current_key = Some("to");
                    }
                    // Keys for other parameters
                    "sync_stages" | "stages" => {
                        current_key = Some("stages");
                    }
                    "type" | "cdc_type" => {
                        current_key = Some("type");
                    }
                    // CDC type values
                    "two_ff" | "twoFF" | "2ff" => {
                        if current_key == Some("type") {
                            cdc_type = Some(CdcType::TwoFF);
                        }
                        current_key = None;
                    }
                    "gray" => {
                        if current_key == Some("type") {
                            cdc_type = Some(CdcType::Gray);
                        }
                        current_key = None;
                    }
                    "handshake" => {
                        if current_key == Some("type") {
                            cdc_type = Some(CdcType::Handshake);
                        }
                        current_key = None;
                    }
                    "pulse" => {
                        if current_key == Some("type") {
                            cdc_type = Some(CdcType::Pulse);
                        }
                        current_key = None;
                    }
                    "async_fifo" | "fifo" => {
                        if current_key == Some("type") {
                            cdc_type = Some(CdcType::AsyncFifo);
                        }
                        current_key = None;
                    }
                    "quasi_static" => {
                        if current_key == Some("type") {
                            cdc_type = Some(CdcType::QuasiStatic);
                        }
                        current_key = None;
                    }
                    // Identifier value for domain (e.g., from = fast without quote)
                    _ => match current_key {
                        Some("from") => {
                            from_domain = Some(text.to_string());
                            current_key = None;
                        }
                        Some("to") => {
                            to_domain = Some(text.to_string());
                            current_key = None;
                        }
                        // A typo'd cdc_type used to land here and vanish,
                        // leaving the crossing unclassified while looking
                        // annotated.
                        Some("type") => {
                            unknown = Some(format!(
                                "unknown cdc_type `{}` — expected two_ff, gray, handshake, pulse, async_fifo, or quasi_static",
                                text
                            ));
                            current_key = None;
                        }
                        _ => {}
                    },
                }
            } else if token.kind() == SyntaxKind::TypeKw {
                // `type = ...` spelling of `cdc_type`; `type` lexes as a keyword.
                current_key = Some("type");
            } else if token.kind() == SyntaxKind::Lifetime {
                // Lifetime token (e.g., 'fast, 'slow) - the lexer strips the leading '
                let domain_name = token.text().to_string();
                match current_key {
                    Some("from") => {
                        from_domain = Some(domain_name);
                        current_key = None;
                    }
                    Some("to") => {
                        to_domain = Some(domain_name);
                        current_key = None;
                    }
                    _ => {}
                }
            } else if token.kind() == SyntaxKind::IntLiteral {
                // Integer values for sync_stages
                let text = token.text().replace('_', "");
                if let Ok(val) = text.parse::<u32>() {
                    match current_key {
                        Some("stages") => sync_stages = Some(val),
                        _ => {
                            // First number without key is assumed to be sync_stages
                            if sync_stages.is_none() {
                                sync_stages = Some(val);
                            }
                        }
                    }
                    current_key = None;
                }
            }
        }

        if let Some(msg) = unknown {
            self.errors.push(HirError {
                message: format!("#[cdc]: {}", msg),
                span: self.make_span(intent_value),
            });
        }

        // Return CDC config with defaults for unspecified values
        Some(CdcConfig {
            sync_stages: sync_stages.unwrap_or(2), // Default: 2-stage synchronizer
            from_domain,
            to_domain,
            cdc_type: cdc_type.unwrap_or_default(),
        })
    }

    /// Extract vendor IP config from an IntentValue node
    /// Handles: #[xilinx_ip("name")] or #[intel_ip("name")] or #[vendor_ip(name = "...", library = "...")]
    ///
    /// Supported syntax:
    /// - `#[xilinx_ip("xpm_fifo_sync")]` - Simple Xilinx IP
    /// - `#[intel_ip("altera_fifo")]` - Simple Intel IP
    /// - `#[xilinx_ip(name = "xpm_memory_spram", library = "xpm")]` - With parameters
    /// - `#[vendor_ip(name = "my_ip", vendor = xilinx)]` - Generic with vendor
    fn extract_vendor_ip_config_from_intent_value(
        &self,
        intent_value: &SyntaxNode,
    ) -> Option<VendorIpConfig> {
        // Recursively collect all tokens from the intent value and its children
        fn collect_all_tokens(
            node: &SyntaxNode,
        ) -> Vec<rowan::SyntaxToken<crate::syntax::SkalplLanguage>> {
            let mut tokens = Vec::new();
            for elem in node.children_with_tokens() {
                match elem {
                    rowan::NodeOrToken::Token(token) => tokens.push(token),
                    rowan::NodeOrToken::Node(child) => tokens.extend(collect_all_tokens(&child)),
                }
            }
            tokens
        }

        let tokens = collect_all_tokens(intent_value);

        // Determine vendor from attribute name
        let vendor = tokens.iter().find_map(|t| {
            if t.kind() == SyntaxKind::Ident {
                match t.text() {
                    "xilinx_ip" => Some(VendorType::Xilinx),
                    "intel_ip" | "altera_ip" => Some(VendorType::Intel),
                    "lattice_ip" => Some(VendorType::Lattice),
                    "vendor_ip" | "blackbox" | "black_box" => Some(VendorType::Generic),
                    _ => None,
                }
            } else {
                None
            }
        })?;

        // Parse key=value pairs or simple string argument
        // Any unrecognized key=value becomes an IP parameter (passed to vendor tools)
        let mut ip_name: Option<String> = None;
        let mut library: Option<String> = None;
        let mut version: Option<String> = None;
        let mut black_box = matches!(vendor, VendorType::Generic);
        let mut parameters: Vec<(String, String)> = Vec::new();
        let mut explicit_vendor: Option<VendorType> = None;
        let mut tie_low: Vec<String> = Vec::new();
        let mut tie_high: Vec<String> = Vec::new();
        let mut unconnected: Vec<String> = Vec::new();
        let mut sim_clocks: Vec<String> = Vec::new();
        let mut port_map: Vec<(String, String)> = Vec::new();
        let mut clocks: Vec<(String, f64)> = Vec::new();
        let mut async_groups: Vec<(String, String)> = Vec::new();
        let mut input_delays: Vec<(String, f64, String)> = Vec::new();
        let mut output_delays: Vec<(String, f64, String)> = Vec::new();

        // Track current key as owned String to support unknown IP parameters
        let mut current_key: Option<String> = None;
        // Track if we're inside a list (for tie_low = [a, b, c] syntax)
        let mut in_list: bool = false;
        let mut current_list: Vec<String> = Vec::new();

        for token in tokens.iter() {
            // Handle both Ident tokens and keyword tokens that can be used as identifiers
            let is_ident_like = token.kind() == SyntaxKind::Ident
                || token.kind() == SyntaxKind::LibraryKw
                || token.kind() == SyntaxKind::TypeKw;

            if is_ident_like {
                let text = token.text();
                match text {
                    // Known key names (Skalp-specific)
                    "name" | "ip_name" | "ip" => {
                        current_key = Some("name".to_string());
                    }
                    "library" | "lib" => {
                        current_key = Some("library".to_string());
                    }
                    "version" | "ver" => {
                        current_key = Some("version".to_string());
                    }
                    "vendor" => {
                        current_key = Some("vendor".to_string());
                    }
                    "black_box" | "blackbox" => {
                        current_key = Some("black_box".to_string());
                    }
                    // Port tie-off keys
                    "tie_low" | "tielow" | "tie_0" | "tie0" => {
                        current_key = Some("tie_low".to_string());
                    }
                    "tie_high" | "tiehigh" | "tie_1" | "tie1" => {
                        current_key = Some("tie_high".to_string());
                    }
                    "unconnected" | "nc" | "open" => {
                        current_key = Some("unconnected".to_string());
                    }
                    "sim_clock" | "sim_clocks" => {
                        current_key = Some("sim_clock".to_string());
                    }
                    "port_map" | "portmap" | "map" => {
                        current_key = Some("port_map".to_string());
                    }
                    // Timing constraint keys
                    "clocks" | "clock" => {
                        current_key = Some("clocks".to_string());
                    }
                    "async_groups" | "async" | "async_clocks" => {
                        current_key = Some("async_groups".to_string());
                    }
                    "input_delays" | "input_delay" => {
                        current_key = Some("input_delays".to_string());
                    }
                    "output_delays" | "output_delay" => {
                        current_key = Some("output_delays".to_string());
                    }
                    // Vendor type values
                    "xilinx" | "amd" => {
                        if current_key.as_deref() == Some("vendor") {
                            explicit_vendor = Some(VendorType::Xilinx);
                            current_key = None;
                        } else if current_key.is_some() {
                            // Value for an IP parameter
                            let key = current_key.take().unwrap();
                            parameters.push((key, text.to_string()));
                        }
                    }
                    "intel" | "altera" => {
                        if current_key.as_deref() == Some("vendor") {
                            explicit_vendor = Some(VendorType::Intel);
                            current_key = None;
                        } else if current_key.is_some() {
                            let key = current_key.take().unwrap();
                            parameters.push((key, text.to_string()));
                        }
                    }
                    "lattice" => {
                        if current_key.as_deref() == Some("vendor") {
                            explicit_vendor = Some(VendorType::Lattice);
                            current_key = None;
                        } else if current_key.is_some() {
                            let key = current_key.take().unwrap();
                            parameters.push((key, text.to_string()));
                        }
                    }
                    // Skip attribute name identifiers
                    "xilinx_ip" | "intel_ip" | "altera_ip" | "lattice_ip" | "vendor_ip" => {}
                    // Unknown identifier - either a key or a value
                    _ => {
                        if in_list {
                            // Collecting items in a list like [rst, sleep, ...]
                            current_list.push(text.to_string());
                        } else if current_key.is_some() {
                            // It's a value for the current key (e.g., an enum value)
                            let key = current_key.take().unwrap();
                            parameters.push((key, text.to_string()));
                        } else {
                            // It's a new key (IP parameter name like FIFO_DEPTH)
                            current_key = Some(text.to_string());
                        }
                    }
                }
            } else if token.kind() == SyntaxKind::StringLiteral {
                // String values
                let text = token.text();
                let unquoted = text.trim_matches('"').to_string();
                match current_key.as_deref() {
                    Some("name") => {
                        ip_name = Some(unquoted);
                        current_key = None;
                    }
                    Some("library") => {
                        library = Some(unquoted);
                        current_key = None;
                    }
                    Some("version") => {
                        version = Some(unquoted);
                        current_key = None;
                    }
                    Some("tie_low") => {
                        // Comma-separated list of ports to tie low
                        tie_low = unquoted.split(',').map(|s| s.trim().to_string()).collect();
                        current_key = None;
                    }
                    Some("tie_high") => {
                        // Comma-separated list of ports to tie high
                        tie_high = unquoted.split(',').map(|s| s.trim().to_string()).collect();
                        current_key = None;
                    }
                    Some("sim_clock") => {
                        // Ports a simulation model ticks on, wired by the simulator
                        sim_clocks = unquoted.split(',').map(|s| s.trim().to_string()).collect();
                        current_key = None;
                    }
                    Some("unconnected") => {
                        // Comma-separated list of ports to leave unconnected
                        unconnected = unquoted.split(',').map(|s| s.trim().to_string()).collect();
                        current_key = None;
                    }
                    Some("port_map") => {
                        // Comma-separated list of entity:ip port mappings
                        // Format: "entity_port:ip_port,entity_port2:ip_port2"
                        for mapping in unquoted.split(',') {
                            let parts: Vec<&str> = mapping.trim().split(':').collect();
                            if parts.len() == 2 {
                                port_map.push((
                                    parts[0].trim().to_string(),
                                    parts[1].trim().to_string(),
                                ));
                            }
                        }
                        current_key = None;
                    }
                    Some("clocks") => {
                        // Clock definitions: "clk1:100,clk2:200" (port:freq_mhz)
                        for clock_def in unquoted.split(',') {
                            let parts: Vec<&str> = clock_def.trim().split(':').collect();
                            if parts.len() == 2 {
                                if let Ok(freq) = parts[1].trim().parse::<f64>() {
                                    clocks.push((parts[0].trim().to_string(), freq));
                                }
                            }
                        }
                        current_key = None;
                    }
                    Some("async_groups") => {
                        // Async clock pairs: "clk1:clk2,clk3:clk4"
                        for pair in unquoted.split(',') {
                            let parts: Vec<&str> = pair.trim().split(':').collect();
                            if parts.len() == 2 {
                                async_groups.push((
                                    parts[0].trim().to_string(),
                                    parts[1].trim().to_string(),
                                ));
                            }
                        }
                        current_key = None;
                    }
                    Some("input_delays") => {
                        // Input delays: "port:delay_ns:clock,..."
                        for delay_def in unquoted.split(',') {
                            let parts: Vec<&str> = delay_def.trim().split(':').collect();
                            if parts.len() == 3 {
                                if let Ok(delay) = parts[1].trim().parse::<f64>() {
                                    input_delays.push((
                                        parts[0].trim().to_string(),
                                        delay,
                                        parts[2].trim().to_string(),
                                    ));
                                }
                            }
                        }
                        current_key = None;
                    }
                    Some("output_delays") => {
                        // Output delays: "port:delay_ns:clock,..."
                        for delay_def in unquoted.split(',') {
                            let parts: Vec<&str> = delay_def.trim().split(':').collect();
                            if parts.len() == 3 {
                                if let Ok(delay) = parts[1].trim().parse::<f64>() {
                                    output_delays.push((
                                        parts[0].trim().to_string(),
                                        delay,
                                        parts[2].trim().to_string(),
                                    ));
                                }
                            }
                        }
                        current_key = None;
                    }
                    Some(_) => {
                        // Unknown key with string value - treat as IP parameter
                        // Preserve quotes for string values in generated code
                        let key = current_key.take().unwrap();
                        parameters.push((key, format!("\"{}\"", unquoted)));
                    }
                    None => {
                        // First string without key is assumed to be ip_name
                        if ip_name.is_none() {
                            ip_name = Some(unquoted);
                        }
                    }
                }
            } else if token.kind() == SyntaxKind::IntLiteral {
                // Integer values for IP parameters (e.g., FIFO_DEPTH = 1024)
                if let Some(key) = current_key.take() {
                    parameters.push((key, token.text().to_string()));
                }
            } else if token.kind() == SyntaxKind::TrueKw || token.kind() == SyntaxKind::FalseKw {
                if current_key.as_deref() == Some("black_box") {
                    black_box = token.kind() == SyntaxKind::TrueKw;
                    current_key = None;
                } else if let Some(key) = current_key.take() {
                    // Boolean value for IP parameter
                    let value = if token.kind() == SyntaxKind::TrueKw {
                        "1"
                    } else {
                        "0"
                    };
                    parameters.push((key, value.to_string()));
                }
            } else if token.kind() == SyntaxKind::LBracket {
                // Start of a list (e.g., tie_low = [rst, sleep])
                in_list = true;
                current_list.clear();
            } else if token.kind() == SyntaxKind::RBracket {
                // End of a list - assign to the appropriate vector
                in_list = false;
                if let Some(key) = current_key.take() {
                    match key.as_str() {
                        "tie_low" => tie_low = std::mem::take(&mut current_list),
                        "tie_high" => tie_high = std::mem::take(&mut current_list),
                        "unconnected" => unconnected = std::mem::take(&mut current_list),
                        "sim_clock" => sim_clocks = std::mem::take(&mut current_list),
                        _ => {
                            // Unknown list key - ignore for now
                        }
                    }
                }
            }
        }

        // IP name is required
        let ip_name = ip_name?;

        Some(VendorIpConfig {
            ip_name,
            vendor: explicit_vendor.unwrap_or(vendor),
            library,
            version,
            black_box,
            parameters,
            tie_low,
            tie_high,
            unconnected,
            sim_clocks,
            generics: Vec::new(),
            port_map,
            clocks,
            async_groups,
            input_delays,
            output_delays,
        })
    }

    /// Extract compiled IP configuration from IntentValue
    ///
    /// Parses `#[compiled_ip("path.skb")]` or `#[compiled_ip("path.skb", encrypted = true)]`
    fn extract_compiled_ip_config_from_intent_value(
        &self,
        intent_value: &SyntaxNode,
    ) -> Option<CompiledIpConfig> {
        // Recursively collect all tokens from the intent value and its children
        fn collect_all_tokens(
            node: &SyntaxNode,
        ) -> Vec<rowan::SyntaxToken<crate::syntax::SkalplLanguage>> {
            let mut tokens = Vec::new();
            for elem in node.children_with_tokens() {
                match elem {
                    rowan::NodeOrToken::Token(token) => tokens.push(token),
                    rowan::NodeOrToken::Node(child) => tokens.extend(collect_all_tokens(&child)),
                }
            }
            tokens
        }

        let tokens = collect_all_tokens(intent_value);

        // Look for "compiled_ip" identifier
        let has_compiled_ip = tokens
            .iter()
            .any(|t| t.kind() == SyntaxKind::Ident && t.text() == "compiled_ip");

        if !has_compiled_ip {
            return None;
        }

        // Parse the path and optional parameters
        let mut skb_path: Option<String> = None;
        let mut encrypted = false;
        let mut key_id: Option<String> = None;
        let mut current_key: Option<&str> = None;

        for token in tokens.iter() {
            // First string literal is the path
            if token.kind() == SyntaxKind::StringLiteral && skb_path.is_none() {
                let text = token.text();
                skb_path = Some(text.trim_matches('"').to_string());
                continue;
            }

            // Handle key names
            if token.kind() == SyntaxKind::Ident {
                match token.text() {
                    "encrypted" => current_key = Some("encrypted"),
                    "key_id" | "key" => current_key = Some("key_id"),
                    "true" if current_key == Some("encrypted") => {
                        encrypted = true;
                        current_key = None;
                    }
                    "false" if current_key == Some("encrypted") => {
                        encrypted = false;
                        current_key = None;
                    }
                    _ => {}
                }
            }

            // Handle string values for key_id
            if token.kind() == SyntaxKind::StringLiteral && current_key == Some("key_id") {
                let text = token.text();
                key_id = Some(text.trim_matches('"').to_string());
                current_key = None;
            }

            // Handle bool keywords
            if token.kind() == SyntaxKind::TrueKw && current_key == Some("encrypted") {
                encrypted = true;
                current_key = None;
            }
            if token.kind() == SyntaxKind::FalseKw && current_key == Some("encrypted") {
                encrypted = false;
                current_key = None;
            }
        }

        // Path is required
        let skb_path = skb_path?;

        Some(CompiledIpConfig {
            skb_path,
            encrypted,
            key_id,
        })
    }

    /// Extract breakpoint configuration from IntentValue
    ///
    /// Parses `#[breakpoint]` or `#[breakpoint(condition = "...", name = "...")]`
    fn extract_breakpoint_config_from_intent_value(
        &mut self,
        intent_value: &SyntaxNode,
    ) -> Option<BreakpointConfig> {
        // Recursively collect all tokens from the intent value and its children
        fn collect_all_tokens(
            node: &SyntaxNode,
        ) -> Vec<rowan::SyntaxToken<crate::syntax::SkalplLanguage>> {
            let mut tokens = Vec::new();
            for elem in node.children_with_tokens() {
                match elem {
                    rowan::NodeOrToken::Token(token) => tokens.push(token),
                    rowan::NodeOrToken::Node(child) => tokens.extend(collect_all_tokens(&child)),
                }
            }
            tokens
        }

        let tokens = collect_all_tokens(intent_value);

        // Look for "breakpoint" identifier
        let has_breakpoint = tokens
            .iter()
            .any(|t| t.kind() == SyntaxKind::Ident && t.text() == "breakpoint");

        if !has_breakpoint {
            return None;
        }

        // Parse key=value pairs
        let mut condition: Option<String> = None;
        let mut name: Option<String> = None;
        let mut message: Option<String> = None;
        let mut is_error = false;
        let mut unknown: Option<String> = None;

        let mut current_key: Option<&str> = None;

        for token in tokens.iter() {
            match token.kind() {
                SyntaxKind::Ident => {
                    let text = token.text();
                    match text {
                        // Keys
                        "condition" | "cond" => current_key = Some("condition"),
                        "name" => current_key = Some("name"),
                        "message" | "msg" => current_key = Some("message"),
                        "error" | "is_error" => current_key = Some("error"),
                        // Other identifiers as values
                        other => {
                            // Skip "breakpoint" itself
                            if other != "breakpoint" {
                                if current_key == Some("error") {
                                    // `is_error = yes` used to be swallowed
                                    // here, silently leaving is_error false —
                                    // the breakpoint downgraded itself from an
                                    // error to a log with no diagnostic.
                                    unknown = Some(format!(
                                        "`is_error` expects true or false, found `{}`",
                                        other
                                    ));
                                } else if current_key.is_none() {
                                    unknown = Some(format!(
                                        "unknown key `{}` — expected condition, name, message, or is_error",
                                        other
                                    ));
                                }
                                current_key = None; // Value was captured elsewhere
                            }
                        }
                    }
                }
                // Handle boolean keywords (true/false are keywords, not identifiers)
                SyntaxKind::TrueKw => {
                    if current_key == Some("error") {
                        is_error = true;
                    }
                    current_key = None;
                }
                SyntaxKind::FalseKw => {
                    if current_key == Some("error") {
                        is_error = false;
                    }
                    current_key = None;
                }
                SyntaxKind::StringLiteral => {
                    // Remove quotes from string literal
                    let text = token.text();
                    let value = text[1..text.len() - 1].to_string();
                    match current_key {
                        Some("condition") => condition = Some(value),
                        Some("name") => name = Some(value),
                        Some("message") => message = Some(value),
                        _ => {}
                    }
                    current_key = None;
                }
                SyntaxKind::IntLiteral => {
                    let text = token.text();
                    if current_key == Some("error") {
                        is_error = text == "1";
                    }
                    current_key = None;
                }
                _ => {}
            }
        }

        if let Some(msg) = unknown {
            self.errors.push(HirError {
                message: format!("#[breakpoint]: {}", msg),
                span: self.make_span(intent_value),
            });
        }

        Some(BreakpointConfig {
            condition,
            name,
            message,
            is_error,
        })
    }

    /// Extract detection config from #[detection_signal] or #[detection_signal(mode = "...")]
    ///
    /// Used to mark output ports as fault detection signals for safety analysis.
    /// The mode parameter determines when the detection is active:
    /// - "continuous" (default): Runtime detection, contributes to SPFM
    /// - "boot": Boot-time detection (e.g., BIST), contributes to LFM only
    /// - "periodic": Periodic detection, contributes to LFM with interval factor
    /// - "on_demand": On-demand detection, requires SW trigger
    ///
    /// Examples:
    /// - `#[detection_signal]` - defaults to continuous
    /// - `#[detection_signal(mode = "boot")]`
    /// - `#[detection_signal(mode = "periodic", interval_ms = 100)]`
    fn extract_detection_config_from_intent_value(
        &self,
        intent_value: &SyntaxNode,
    ) -> Option<DetectionConfig> {
        // Recursively collect all tokens from the intent value and its children
        fn collect_all_tokens(
            node: &SyntaxNode,
        ) -> Vec<rowan::SyntaxToken<crate::syntax::SkalplLanguage>> {
            let mut tokens = Vec::new();
            for elem in node.children_with_tokens() {
                match elem {
                    rowan::NodeOrToken::Token(token) => tokens.push(token),
                    rowan::NodeOrToken::Node(child) => tokens.extend(collect_all_tokens(&child)),
                }
            }
            tokens
        }

        let tokens = collect_all_tokens(intent_value);

        // Check if this is a detection_signal attribute
        let is_detection = tokens
            .iter()
            .any(|t| t.kind() == SyntaxKind::Ident && t.text() == "detection_signal");

        if !is_detection {
            return None;
        }

        // Default config (continuous mode)
        let mut config = DetectionConfig::default();

        // Look for mode parameter: mode = "continuous" | "boot" | "periodic" | "on_demand"
        let mut i = 0;
        while i < tokens.len() {
            if tokens[i].kind() == SyntaxKind::Ident && tokens[i].text() == "mode" {
                // Look for = and then the string value
                if i + 2 < tokens.len() && tokens[i + 1].kind() == SyntaxKind::Assign {
                    let mode_str = tokens[i + 2].text().trim_matches('"');
                    config.mode = match mode_str {
                        "continuous" => DetectionMode::Continuous,
                        "boot" => DetectionMode::Boot,
                        "periodic" => DetectionMode::Periodic,
                        "on_demand" => DetectionMode::OnDemand,
                        _ => DetectionMode::Continuous, // default
                    };
                }
            }

            // Look for interval_ms parameter
            if tokens[i].kind() == SyntaxKind::Ident
                && tokens[i].text() == "interval_ms"
                && i + 2 < tokens.len()
                && tokens[i + 1].kind() == SyntaxKind::Assign
            {
                if let Ok(interval) = tokens[i + 2].text().parse::<u32>() {
                    config.interval_ms = Some(interval);
                }
            }

            // Look for requires_always_on parameter
            // #[detection_signal(requires_always_on = true)]
            if tokens[i].kind() == SyntaxKind::Ident
                && tokens[i].text() == "requires_always_on"
                && i + 2 < tokens.len()
                && tokens[i + 1].kind() == SyntaxKind::Assign
            {
                config.requires_always_on = tokens[i + 2].text() == "true";
            }

            i += 1;
        }

        Some(config)
    }

    /// Extract power domain config for CCF (Common Cause Failure) analysis
    ///
    /// Parses: `#[power_domain("vdd_core")]` or `#[power_domain("vdd_io", voltage = 3.3, always_on = true)]`
    fn extract_power_domain_config_from_intent_value(
        &self,
        intent_value: &SyntaxNode,
    ) -> Option<PowerDomainConfig> {
        // Recursively collect all tokens from the intent value and its children
        fn collect_all_tokens(
            node: &SyntaxNode,
        ) -> Vec<rowan::SyntaxToken<crate::syntax::SkalplLanguage>> {
            let mut tokens = Vec::new();
            for elem in node.children_with_tokens() {
                match elem {
                    rowan::NodeOrToken::Token(token) => tokens.push(token),
                    rowan::NodeOrToken::Node(child) => tokens.extend(collect_all_tokens(&child)),
                }
            }
            tokens
        }

        let tokens = collect_all_tokens(intent_value);

        // Check if this is a power_domain attribute
        // Note: power_domain is a keyword, so check for both Ident and PowerDomainKw
        let is_power_domain = tokens.iter().any(|t| {
            (t.kind() == SyntaxKind::Ident || t.kind() == SyntaxKind::PowerDomainKw)
                && t.text() == "power_domain"
        });

        if !is_power_domain {
            return None;
        }

        // Extract the domain name: first string literal (legacy form) or the
        // first bare identifier after the attribute name (checked-reference
        // form, `#[power_domain(vdd_core)]`). `allow_shared_supply` is the
        // dependent-failure justification flag and is not a domain name.
        let mut domain_name = String::new();
        let mut voltage: Option<f64> = None;
        let mut is_always_on = false;
        let mut allow_shared_supply = false;
        let mut seen_attr_name = false;

        let mut i = 0;
        while i < tokens.len() {
            // Look for string literals (domain name)
            if tokens[i].kind() == SyntaxKind::StringLiteral && domain_name.is_empty() {
                domain_name = tokens[i].text().trim_matches('"').to_string();
            }

            if (tokens[i].kind() == SyntaxKind::Ident
                || tokens[i].kind() == SyntaxKind::PowerDomainKw)
                && tokens[i].text() == "power_domain"
            {
                seen_attr_name = true;
            } else if tokens[i].kind() == SyntaxKind::Ident
                && tokens[i].text() == "allow_shared_supply"
            {
                allow_shared_supply = true;
            } else if seen_attr_name
                && domain_name.is_empty()
                && tokens[i].kind() == SyntaxKind::Ident
                && !matches!(tokens[i].text(), "voltage" | "always_on")
                && (i + 1 >= tokens.len() || tokens[i + 1].kind() != SyntaxKind::Assign)
            {
                // Bare identifier form: a checked reference to a declared domain
                domain_name = tokens[i].text().to_string();
            }

            // Look for voltage parameter: voltage = 3.3
            if tokens[i].kind() == SyntaxKind::Ident
                && tokens[i].text() == "voltage"
                && i + 2 < tokens.len()
                && tokens[i + 1].kind() == SyntaxKind::Assign
            {
                if let Ok(v) = tokens[i + 2].text().parse::<f64>() {
                    voltage = Some(v);
                }
            }

            // Look for always_on parameter: always_on = true
            if tokens[i].kind() == SyntaxKind::Ident
                && tokens[i].text() == "always_on"
                && i + 2 < tokens.len()
                && tokens[i + 1].kind() == SyntaxKind::Assign
            {
                is_always_on = tokens[i + 2].text() == "true";
            }

            i += 1;
        }

        // Domain name is required
        if domain_name.is_empty() {
            return None;
        }

        Some(PowerDomainConfig {
            domain_name,
            voltage,
            is_always_on,
            allow_shared_supply,
        })
    }

    // ========================================================================
    // SEooC (Safety Element out of Context) Extractors
    // ========================================================================

    /// Extract SEooC config from IntentValue
    ///
    /// Parses: `#[seooc(asil = "D")]` or `#[seooc(asil = "D", rationale = "...")]`
    fn extract_seooc_config_from_intent_value(
        &self,
        intent_value: &SyntaxNode,
    ) -> Option<crate::hir::SeoocConfig> {
        fn collect_all_tokens(
            node: &SyntaxNode,
        ) -> Vec<rowan::SyntaxToken<crate::syntax::SkalplLanguage>> {
            let mut tokens = Vec::new();
            for elem in node.children_with_tokens() {
                match elem {
                    rowan::NodeOrToken::Token(token) => tokens.push(token),
                    rowan::NodeOrToken::Node(child) => tokens.extend(collect_all_tokens(&child)),
                }
            }
            tokens
        }

        let tokens = collect_all_tokens(intent_value);

        // Check if this is a seooc attribute
        let is_seooc = tokens
            .iter()
            .any(|t| t.kind() == SyntaxKind::Ident && t.text() == "seooc");

        if !is_seooc {
            return None;
        }

        let mut target_asil = String::new();
        let mut rationale: Option<String> = None;

        let mut i = 0;
        while i < tokens.len() {
            // Look for asil parameter: asil = "D"
            // Note: 'asil' is tokenized as AsilKw (keyword), not Ident
            if (tokens[i].kind() == SyntaxKind::Ident || tokens[i].kind() == SyntaxKind::AsilKw)
                && tokens[i].text() == "asil"
                && i + 2 < tokens.len()
                && tokens[i + 1].kind() == SyntaxKind::Assign
            {
                target_asil = tokens[i + 2].text().trim_matches('"').to_string();
            }

            // Look for rationale parameter: rationale = "..."
            if tokens[i].kind() == SyntaxKind::Ident
                && tokens[i].text() == "rationale"
                && i + 2 < tokens.len()
                && tokens[i + 1].kind() == SyntaxKind::Assign
            {
                rationale = Some(tokens[i + 2].text().trim_matches('"').to_string());
            }

            i += 1;
        }

        // asil is required
        if target_asil.is_empty() {
            return None;
        }

        Some(crate::hir::SeoocConfig {
            target_asil,
            rationale,
            assumed_mechanisms: Vec::new(), // Collected separately via #[assumed_mechanism]
        })
    }

    /// Extract assumed mechanism config from IntentValue
    ///
    /// Parses: `#[assumed_mechanism(id = "EXT_VM", type = "voltage_monitor", covers = [VoltageDropout, GroundBounce])]`
    fn extract_assumed_mechanism_from_intent_value(
        &self,
        intent_value: &SyntaxNode,
    ) -> Option<crate::hir::AssumedMechanismConfig> {
        fn collect_all_tokens(
            node: &SyntaxNode,
        ) -> Vec<rowan::SyntaxToken<crate::syntax::SkalplLanguage>> {
            let mut tokens = Vec::new();
            for elem in node.children_with_tokens() {
                match elem {
                    rowan::NodeOrToken::Token(token) => tokens.push(token),
                    rowan::NodeOrToken::Node(child) => tokens.extend(collect_all_tokens(&child)),
                }
            }
            tokens
        }

        let tokens = collect_all_tokens(intent_value);

        // Check if this is an assumed_mechanism attribute
        let is_assumed_mechanism = tokens
            .iter()
            .any(|t| t.kind() == SyntaxKind::Ident && t.text() == "assumed_mechanism");

        if !is_assumed_mechanism {
            return None;
        }

        let mut id = String::new();
        let mut mechanism_type = String::new();
        let mut covers: Vec<String> = Vec::new();
        let mut description: Option<String> = None;

        let mut i = 0;
        while i < tokens.len() {
            // Look for id parameter: id = "EXT_VM"
            if tokens[i].kind() == SyntaxKind::Ident
                && tokens[i].text() == "id"
                && i + 2 < tokens.len()
                && tokens[i + 1].kind() == SyntaxKind::Assign
            {
                id = tokens[i + 2].text().trim_matches('"').to_string();
            }

            // Look for type parameter: mtype = "voltage_monitor" (using mtype to avoid keyword conflict)
            if tokens[i].kind() == SyntaxKind::Ident
                && (tokens[i].text() == "mtype" || tokens[i].text() == "mechanism_type")
                && i + 2 < tokens.len()
                && tokens[i + 1].kind() == SyntaxKind::Assign
            {
                mechanism_type = tokens[i + 2].text().trim_matches('"').to_string();
            }

            // Look for covers parameter: covers = [VoltageDropout, GroundBounce]
            // OR covers = "VoltageDropout,GroundBounce" (comma-separated string)
            // Note: 'covers' is tokenized as CoversKw (keyword), not Ident
            if (tokens[i].kind() == SyntaxKind::Ident || tokens[i].kind() == SyntaxKind::CoversKw)
                && tokens[i].text() == "covers"
                && i + 2 < tokens.len()
                && tokens[i + 1].kind() == SyntaxKind::Assign
            {
                // Check if it's a string (comma-separated) or array
                if tokens[i + 2].kind() == SyntaxKind::StringLiteral {
                    // Parse comma-separated string: covers = "VoltageDropout,GroundBounce"
                    let covers_str = tokens[i + 2].text().trim_matches('"');
                    covers = covers_str
                        .split(',')
                        .map(|s| s.trim().to_string())
                        .filter(|s| !s.is_empty())
                        .collect();
                } else if tokens[i + 2].kind() == SyntaxKind::LBracket {
                    // Parse array: covers = [VoltageDropout, GroundBounce]
                    for token in tokens.iter().skip(i + 3) {
                        if token.kind() == SyntaxKind::RBracket {
                            break;
                        } else if token.kind() == SyntaxKind::Ident {
                            covers.push(token.text().to_string());
                        }
                    }
                }
            }

            // Look for description parameter: description = "..."
            if tokens[i].kind() == SyntaxKind::Ident
                && tokens[i].text() == "description"
                && i + 2 < tokens.len()
                && tokens[i + 1].kind() == SyntaxKind::Assign
            {
                description = Some(tokens[i + 2].text().trim_matches('"').to_string());
            }

            i += 1;
        }

        // id and type are required
        if id.is_empty() || mechanism_type.is_empty() {
            return None;
        }

        Some(crate::hir::AssumedMechanismConfig {
            id,
            mechanism_type,
            covers,
            description,
        })
    }

    // ========================================================================
    // Power Intent Extractors
    // ========================================================================

    /// Extract power config from IntentValue
    ///
    /// Parses power intent attributes: `#[retention]`, `#[isolation]`, `#[pdc]`, `#[level_shift]`
    fn extract_power_config_from_intent_value(
        &mut self,
        intent_value: &SyntaxNode,
    ) -> Option<PowerConfig> {
        // Recursively collect all tokens from the intent value and its children
        fn collect_all_tokens(
            node: &SyntaxNode,
        ) -> Vec<rowan::SyntaxToken<crate::syntax::SkalplLanguage>> {
            let mut tokens = Vec::new();
            for elem in node.children_with_tokens() {
                match elem {
                    rowan::NodeOrToken::Token(token) => tokens.push(token),
                    rowan::NodeOrToken::Node(child) => tokens.extend(collect_all_tokens(&child)),
                }
            }
            tokens
        }

        let tokens = collect_all_tokens(intent_value);

        // Determine which power attribute type this is
        // Note: 'isolation' is a keyword (IsolationKw), while others are identifiers
        let has_retention = tokens
            .iter()
            .any(|t| t.kind() == SyntaxKind::Ident && t.text() == "retention");
        let has_isolation = tokens.iter().any(|t| {
            t.kind() == SyntaxKind::IsolationKw
                || (t.kind() == SyntaxKind::Ident && t.text() == "isolation")
        });
        let has_pdc = tokens
            .iter()
            .any(|t| t.kind() == SyntaxKind::Ident && t.text() == "pdc");
        let has_level_shift = tokens
            .iter()
            .any(|t| t.kind() == SyntaxKind::Ident && t.text() == "level_shift");
        // #[power('domain)] - simple power domain assignment
        let has_power = tokens
            .iter()
            .any(|t| t.kind() == SyntaxKind::Ident && t.text() == "power");

        // Must have at least one power attribute
        if !has_retention && !has_isolation && !has_pdc && !has_level_shift && !has_power {
            return None;
        }

        let mut config = PowerConfig::default();

        if has_retention {
            let (ret, ret_err) = self.extract_retention_from_tokens(&tokens);
            config.retention = ret;
            if let Some(msg) = ret_err {
                self.errors.push(HirError {
                    message: format!("#[retention]: {}", msg),
                    span: self.make_span(intent_value),
                });
            }
        }

        if has_isolation {
            let (iso, iso_err) = self.extract_isolation_from_tokens(&tokens);
            config.isolation = iso;
            if let Some(msg) = iso_err {
                self.errors.push(HirError {
                    message: format!("#[isolation]: {}", msg),
                    span: self.make_span(intent_value),
                });
            }
        }

        if has_pdc || has_level_shift {
            // PDC includes isolation info
            if let (Some(isolation), _) = self.extract_isolation_from_tokens(&tokens) {
                config.isolation = Some(isolation);
            }
            // Level shift config
            config.level_shift = self.extract_level_shift_from_tokens(&tokens);
            // Extract domain_name from the "from" domain (signal's source domain)
            if let Some(ref ls) = config.level_shift {
                if let Some(ref from) = ls.from_domain {
                    config.domain_name = Some(from.clone());
                }
            }
        }

        // #[power(domain = 'name)] - extract power domain name from lifetime
        // Also support just a standalone lifetime after "power" keyword
        if has_power {
            let mut current_key: Option<&str> = None;
            for token in tokens.iter() {
                match token.kind() {
                    SyntaxKind::Ident => {
                        let text = token.text();
                        if text == "domain" {
                            current_key = Some("domain");
                        }
                    }
                    SyntaxKind::Lifetime
                        // Accept lifetime if we saw "domain =" OR just "power" with no key
                        if (current_key == Some("domain") || config.domain_name.is_none()) => {
                            let domain_name = token.text().trim_start_matches('\'').to_string();
                            config.domain_name = Some(domain_name);
                            current_key = None;
                        }
                    _ => {}
                }
            }
        }

        Some(config)
    }

    /// Extract RetentionConfig from tokens
    ///
    /// Parses: `#[retention]`, `#[retention(strategy = auto)]`, `#[retention(save = save_sig, restore = restore_sig)]`
    /// Returns the config plus a diagnostic for anything unrecognized.
    fn extract_retention_from_tokens(
        &self,
        tokens: &[rowan::SyntaxToken<crate::syntax::SkalplLanguage>],
    ) -> (Option<RetentionConfig>, Option<String>) {
        let mut unknown: Option<String> = None;
        let mut strategy = RetentionStrategy::Auto;
        let mut save_signal: Option<String> = None;
        let mut restore_signal: Option<String> = None;

        let mut current_key: Option<&str> = None;

        for token in tokens.iter() {
            match token.kind() {
                SyntaxKind::Ident => {
                    let text = token.text();
                    match text {
                        // Keys
                        "strategy" => current_key = Some("strategy"),
                        "save" | "save_signal" => current_key = Some("save"),
                        "restore" | "restore_signal" => current_key = Some("restore"),
                        // Strategy values
                        "retention" => {}
                        other
                            if current_key == Some("strategy")
                                && !matches!(
                                    other,
                                    "auto"
                                        | "Auto"
                                        | "balloon"
                                        | "balloon_latch"
                                        | "BalloonLatch"
                                        | "shadow"
                                        | "shadow_register"
                                        | "ShadowRegister"
                                ) =>
                        {
                            unknown = Some(format!(
                                "unknown strategy `{}` — expected auto, balloon, or shadow",
                                other
                            ));
                            current_key = None;
                        }
                        "auto" | "Auto" if current_key == Some("strategy") => {
                            strategy = RetentionStrategy::Auto;
                            current_key = None;
                        }
                        "balloon" | "balloon_latch" | "BalloonLatch"
                            if current_key == Some("strategy") =>
                        {
                            strategy = RetentionStrategy::BalloonLatch;
                            current_key = None;
                        }
                        "shadow" | "shadow_register" | "ShadowRegister"
                            if current_key == Some("strategy") =>
                        {
                            strategy = RetentionStrategy::ShadowRegister;
                            current_key = None;
                        }
                        // Signal names as identifiers. A dotted path arrives
                        // as Ident (Dot Ident)*, so append continuations to
                        // the value already captured for this key instead of
                        // overwriting it.
                        _ if text != "retention" => match current_key {
                            Some("save") => {
                                save_signal = Some(text.to_string());
                                current_key = Some("save.");
                            }
                            Some("save.") => {
                                if let Some(v) = save_signal.as_mut() {
                                    v.push('.');
                                    v.push_str(text);
                                }
                            }
                            Some("restore") => {
                                restore_signal = Some(text.to_string());
                                current_key = Some("restore.");
                            }
                            Some("restore.") => {
                                if let Some(v) = restore_signal.as_mut() {
                                    v.push('.');
                                    v.push_str(text);
                                }
                            }
                            _ => {}
                        },
                        _ => {}
                    }
                }
                SyntaxKind::StringLiteral => {
                    let text = token.text();
                    let value = text[1..text.len() - 1].to_string();
                    match current_key {
                        Some("save") => save_signal = Some(value),
                        Some("restore") => restore_signal = Some(value),
                        _ => {}
                    }
                    current_key = None;
                }
                _ => {}
            }
        }

        (
            Some(RetentionConfig {
                strategy,
                save_signal,
                restore_signal,
            }),
            unknown,
        )
    }

    /// Extract IsolationConfig from tokens
    ///
    /// Parses: `#[isolation(clamp = low)]`, `#[isolation(clamp = high, enable = iso_en)]`
    /// Returns the config plus a diagnostic for anything unrecognized: a
    /// silently-ignored clamp or key is indistinguishable from a working
    /// annotation, which is how `style = registers` hid for so long.
    fn extract_isolation_from_tokens(
        &self,
        tokens: &[rowan::SyntaxToken<crate::syntax::SkalplLanguage>],
    ) -> (Option<IsolationConfig>, Option<String>) {
        let mut clamp = IsolationClamp::Low;
        let mut enable_signal: Option<String> = None;
        let mut active_high = true;
        let mut unknown: Option<String> = None;

        let mut current_key: Option<&str> = None;

        for token in tokens.iter() {
            match token.kind() {
                SyntaxKind::Ident => {
                    let text = token.text();
                    match text {
                        // Keys
                        "clamp" => current_key = Some("clamp"),
                        "enable" | "enable_signal" => current_key = Some("enable"),
                        "active_high" | "polarity" => current_key = Some("polarity"),
                        // Clamp values
                        "low" | "Low" | "clamp_low"
                            if (current_key == Some("clamp") || current_key.is_none()) =>
                        {
                            clamp = IsolationClamp::Low;
                            current_key = None;
                        }
                        "high" | "High" | "clamp_high"
                            if (current_key == Some("clamp") || current_key.is_none()) =>
                        {
                            clamp = IsolationClamp::High;
                            current_key = None;
                        }
                        "latch" | "Latch" | "hold"
                            if (current_key == Some("clamp") || current_key.is_none()) =>
                        {
                            clamp = IsolationClamp::Latch;
                            current_key = None;
                        }
                        // Enable signal name
                        _ if text != "isolation"
                            && text != "pdc"
                            && current_key == Some("enable") =>
                        {
                            enable_signal = Some(text.to_string());
                            current_key = None;
                        }
                        // `_ => {}` used to swallow a typo'd clamp
                        // (`clamp = lo`), leaving the default silently.
                        "isolation" | "pdc" => {}
                        other if current_key == Some("clamp") => {
                            unknown = Some(format!(
                                "unknown clamp `{}` — expected low, high, or latch",
                                other
                            ));
                            current_key = None;
                        }
                        other if current_key.is_none() => {
                            unknown = Some(format!(
                                "unknown key `{}` — expected clamp, enable, or active_high",
                                other
                            ));
                        }
                        _ => {}
                    }
                }
                SyntaxKind::TrueKw => {
                    if current_key == Some("polarity") {
                        active_high = true;
                    }
                    current_key = None;
                }
                SyntaxKind::FalseKw => {
                    if current_key == Some("polarity") {
                        active_high = false;
                    }
                    current_key = None;
                }
                SyntaxKind::StringLiteral => {
                    let text = token.text();
                    let value = text[1..text.len() - 1].to_string();
                    if current_key == Some("enable") {
                        enable_signal = Some(value);
                    }
                    current_key = None;
                }
                _ => {}
            }
        }

        (
            Some(IsolationConfig {
                clamp,
                enable_signal,
                active_high,
            }),
            unknown,
        )
    }

    /// Extract LevelShiftConfig from tokens
    ///
    /// Parses: `#[level_shift(from = 'core, to = 'io)]`, `#[pdc(from = 'core, to = 'io, isolation = clamp_low)]`
    fn extract_level_shift_from_tokens(
        &self,
        tokens: &[rowan::SyntaxToken<crate::syntax::SkalplLanguage>],
    ) -> Option<LevelShiftConfig> {
        let mut from_domain: Option<String> = None;
        let mut to_domain: Option<String> = None;
        let mut shifter_type = LevelShifterType::Auto;

        let mut current_key: Option<&str> = None;

        for token in tokens.iter() {
            match token.kind() {
                SyntaxKind::Ident => {
                    let text = token.text();
                    match text {
                        // Keys (same as CDC)
                        "from" | "source" | "src" => current_key = Some("from"),
                        "to" | "destination" | "dst" => current_key = Some("to"),
                        "shifter" | "shifter_type" | "direction" => current_key = Some("shifter"),
                        // Shifter type values
                        "auto" | "Auto" if current_key == Some("shifter") => {
                            shifter_type = LevelShifterType::Auto;
                            current_key = None;
                        }
                        "low_to_high" | "LowToHigh" | "up" if current_key == Some("shifter") => {
                            shifter_type = LevelShifterType::LowToHigh;
                            current_key = None;
                        }
                        "high_to_low" | "HighToLow" | "down" if current_key == Some("shifter") => {
                            shifter_type = LevelShifterType::HighToLow;
                            current_key = None;
                        }
                        // Domain names as identifiers
                        _ if !["level_shift", "pdc", "isolation", "clamp", "enable"]
                            .contains(&text) =>
                        {
                            match current_key {
                                Some("from") => {
                                    from_domain = Some(text.to_string());
                                    current_key = None;
                                }
                                Some("to") => {
                                    to_domain = Some(text.to_string());
                                    current_key = None;
                                }
                                _ => {}
                            }
                        }
                        _ => {}
                    }
                }
                // Handle lifetime tokens ('domain_name) - same as CDC
                SyntaxKind::Lifetime => {
                    let text = token.text();
                    // Strip leading quote from lifetime (e.g., "'core" -> "core")
                    let domain_name = text.strip_prefix('\'').unwrap_or(text).to_string();
                    match current_key {
                        Some("from") => {
                            from_domain = Some(domain_name);
                            current_key = None;
                        }
                        Some("to") => {
                            to_domain = Some(domain_name);
                            current_key = None;
                        }
                        _ => {}
                    }
                }
                SyntaxKind::StringLiteral => {
                    let text = token.text();
                    let value = text[1..text.len() - 1].to_string();
                    match current_key {
                        Some("from") => from_domain = Some(value),
                        Some("to") => to_domain = Some(value),
                        _ => {}
                    }
                    current_key = None;
                }
                _ => {}
            }
        }

        // Always return a config for #[level_shift] - domains are optional
        Some(LevelShiftConfig {
            from_domain,
            to_domain,
            shifter_type,
        })
    }

    /// Extract SafetyConfig from an IntentValue node
    ///
    /// Parses: `#[implements(GoalName::MechanismName)]`
    ///
    /// The annotation declares which safety mechanism covers this element.
    /// DC is always measured from fault injection simulation, never specified in annotations.
    ///
    /// # Examples
    ///
    /// ```skalp
    /// #[implements(BrakingSafety::SensorVoting)]
    /// signal voted_output: bit[12] = voter(sensor_a, sensor_b, sensor_c);
    ///
    /// #[implements(SteeringSafety::DataIntegrity)]
    /// instance controller: MotorController { ... };
    /// ```
    fn extract_safety_config_from_intent_value(
        &self,
        intent_value: &SyntaxNode,
    ) -> Option<SafetyConfig> {
        // Recursively collect all tokens from the intent value and its children
        fn collect_all_tokens(
            node: &SyntaxNode,
        ) -> Vec<rowan::SyntaxToken<crate::syntax::SkalplLanguage>> {
            let mut tokens = Vec::new();
            for elem in node.children_with_tokens() {
                match elem {
                    rowan::NodeOrToken::Token(token) => tokens.push(token),
                    rowan::NodeOrToken::Node(child) => tokens.extend(collect_all_tokens(&child)),
                }
            }
            tokens
        }

        let tokens = collect_all_tokens(intent_value);

        // Look for "implements" keyword (ImplementsKw token)
        let has_implements = tokens.iter().any(|t| {
            t.kind() == SyntaxKind::ImplementsKw
                || (t.kind() == SyntaxKind::Ident && t.text() == "implements")
        });

        if !has_implements {
            return None;
        }

        // Extract identifiers after "implements" to find GoalName::MechanismName
        // We look for a pattern like: implements ( GoalName :: MechanismName )
        // Note: implements is ImplementsKw, not Ident, so we filter for Ident tokens
        let identifiers: Vec<String> = tokens
            .iter()
            .filter(|t| t.kind() == SyntaxKind::Ident)
            .map(|t| t.text().to_string())
            .collect();

        // Check for ColonColon (::) token to separate goal from mechanism
        let has_double_colon = tokens
            .iter()
            .any(|t| t.kind() == SyntaxKind::ColonColon || t.text() == "::");

        // Parse the identifiers
        let (goal, mechanism, implements_path) = if has_double_colon && identifiers.len() >= 2 {
            // GoalName::MechanismName format
            let goal = identifiers.first().cloned();
            let mechanism = identifiers.get(1).cloned();
            let path = format!(
                "{}::{}",
                goal.as_deref().unwrap_or(""),
                mechanism.as_deref().unwrap_or("")
            );
            (goal, mechanism, Some(path))
        } else if !identifiers.is_empty() {
            // Just a mechanism name or goal name
            let name = identifiers.first().cloned();
            (None, name.clone(), name)
        } else {
            return None;
        };

        Some(SafetyConfig {
            goal,
            mechanism,
            implements_path,
            asil_override: None, // ASIL comes from safety goal, not annotation
            dc_override: None,   // DC is ALWAYS measured, never specified
            lc_override: None,   // LC is ALWAYS measured, never specified
        })
    }

    /// Known safety mechanism types for validation
    const KNOWN_MECHANISM_TYPES: &'static [&'static str] = &[
        "tmr",
        "dmr",
        "ecc",
        "crc",
        "lockstep",
        "watchdog",
        "comparator",
        "parity",
        "memory_bist",
        "mbist",
        "logic_bist",
        "lbist",
    ];

    /// Extract safety mechanism config from an IntentValue node
    /// Handles: #[safety_mechanism(type=crc, dc=99, lc=90)]
    ///
    /// Validates:
    /// - Mechanism type is known (warning if custom)
    /// - dc/lc values are in range [0, 100]
    /// - At least one parameter is specified (warning if empty)
    fn extract_safety_mechanism_config_from_intent_value(
        &mut self,
        intent_value: &SyntaxNode,
    ) -> Option<SafetyMechanismConfig> {
        // Recursively collect all tokens from the intent value and its children
        fn collect_all_tokens(
            node: &SyntaxNode,
        ) -> Vec<rowan::SyntaxToken<crate::syntax::SkalplLanguage>> {
            let mut tokens = Vec::new();
            for elem in node.children_with_tokens() {
                match elem {
                    rowan::NodeOrToken::Token(token) => tokens.push(token),
                    rowan::NodeOrToken::Node(child) => tokens.extend(collect_all_tokens(&child)),
                }
            }
            tokens
        }

        let tokens = collect_all_tokens(intent_value);

        // Look for "safety_mechanism" identifier
        let has_safety_mechanism = tokens
            .iter()
            .any(|t| t.kind() == SyntaxKind::Ident && t.text() == "safety_mechanism");

        // Debug: show all tokens in the attribute

        if !has_safety_mechanism {
            return None;
        }

        // Parse key-value pairs: type=crc, dc=99, lc=90
        let mut mechanism_type: Option<String> = None;
        let mut dc: Option<f64> = None;
        let mut lc: Option<f64> = None;

        let mut current_key: Option<&str> = None;

        for token in tokens.iter() {
            match token.kind() {
                // Handle 'type' keyword specifically (tokenized as TypeKw, not Ident)
                SyntaxKind::TypeKw => {
                    current_key = Some("type");
                }
                SyntaxKind::Ident => {
                    let text = token.text();
                    // Check if this is a key or a value
                    match text {
                        "mechanism_type" => current_key = Some("type"),
                        "dc" | "diagnostic_coverage" => current_key = Some("dc"),
                        "lc" | "latent_coverage" => current_key = Some("lc"),
                        "safety_mechanism" => {
                            // Skip the attribute name itself
                        }
                        _ => {
                            // This might be the value for mechanism_type
                            if current_key == Some("type") {
                                mechanism_type = Some(text.to_string());
                                current_key = None;
                            }
                        }
                    }
                }
                SyntaxKind::IntLiteral => {
                    // Handle integer literals (for dc/lc as percentages like 99)
                    if let Some(key) = current_key {
                        let text = token.text().replace('_', "");
                        if let Ok(value) = text.parse::<u64>() {
                            let float_value = value as f64;
                            match key {
                                "dc" => dc = Some(float_value),
                                "lc" => lc = Some(float_value),
                                _ => {}
                            }
                            current_key = None;
                        }
                    }
                }
                SyntaxKind::FloatLiteral => {
                    // Handle float literals (for dc/lc as decimals like 99.0)
                    if let Some(key) = current_key {
                        let text = token.text().replace('_', "");
                        if let Ok(value) = text.parse::<f64>() {
                            match key {
                                "dc" => dc = Some(value),
                                "lc" => lc = Some(value),
                                _ => {}
                            }
                            current_key = None;
                        }
                    }
                }
                SyntaxKind::StringLiteral
                    // Handle string literals for type: "crc"
                    if current_key == Some("type") => {
                        // Remove quotes from string literal
                        let text = token.text();
                        let unquoted = text.trim_matches('"').trim_matches('\'');
                        mechanism_type = Some(unquoted.to_string());
                        current_key = None;
                    }
                _ => {}
            }
        }

        let span = self.make_span(intent_value);

        // Validate mechanism type
        if let Some(ref mtype) = mechanism_type {
            let mtype_lower = mtype.to_lowercase();
            if !Self::KNOWN_MECHANISM_TYPES.contains(&mtype_lower.as_str()) {
                // Emit warning for unknown mechanism type (not error, since custom types are allowed)
                self.errors.push(HirError {
                    message: format!(
                        "Unknown safety mechanism type '{}'. Known types: {}. Custom types are allowed but may not be recognized by safety analysis tools.",
                        mtype,
                        Self::KNOWN_MECHANISM_TYPES.join(", ")
                    ),
                    span: span.clone(),
                });
            }
        }

        // Validate dc is in range [0, 100]
        if let Some(dc_value) = dc {
            if !(0.0..=100.0).contains(&dc_value) {
                self.errors.push(HirError {
                    message: format!(
                        "Invalid diagnostic coverage (dc) value: {}. Must be in range [0, 100].",
                        dc_value
                    ),
                    span: span.clone(),
                });
            }
        }

        // Validate lc is in range [0, 100]
        if let Some(lc_value) = lc {
            if !(0.0..=100.0).contains(&lc_value) {
                self.errors.push(HirError {
                    message: format!(
                        "Invalid latent coverage (lc) value: {}. Must be in range [0, 100].",
                        lc_value
                    ),
                    span: span.clone(),
                });
            }
        }

        // Only return Some if we found at least the mechanism type
        if mechanism_type.is_some() || dc.is_some() || lc.is_some() {
            Some(SafetyMechanismConfig {
                mechanism_type,
                dc,
                lc,
                description: None, // Description not parsed from attribute
            })
        } else {
            // Emit warning for empty safety_mechanism attribute
            self.errors.push(HirError {
                message: "Empty #[safety_mechanism()] attribute. Specify at least 'type' parameter, e.g., #[safety_mechanism(type=watchdog)]".to_string(),
                span,
            });
            // Return a default config if safety_mechanism was found but no parameters
            Some(SafetyMechanismConfig::default())
        }
    }

    /// Build intent constraint from syntax node
    fn build_intent_constraint(&mut self, node: &SyntaxNode) -> Option<HirIntentConstraint> {
        // Extract constraint type identifier
        let constraint_token = node
            .children_with_tokens()
            .filter_map(|elem| elem.into_token())
            .find(|token| token.kind() == SyntaxKind::Ident)?;
        let constraint_type_name = constraint_token.text();

        // Map constraint type name to HirConstraintType
        let constraint_type = match constraint_type_name {
            "timing" => HirConstraintType::Timing,
            "power" => HirConstraintType::Power,
            "area" => HirConstraintType::Area,
            "performance" => HirConstraintType::Performance,
            _ => {
                // Unknown constraint type, default to Performance
                HirConstraintType::Performance
            }
        };

        // Parse constraint expression without symbol resolution
        // Intent constraints are optimization hints, not actual hardware signals
        let expr = node
            .children()
            .find(|child| {
                matches!(
                    child.kind(),
                    SyntaxKind::BinaryExpr
                        | SyntaxKind::UnaryExpr
                        | SyntaxKind::LiteralExpr
                        | SyntaxKind::IdentExpr
                )
            })
            .and_then(|expr_node| Self::build_constraint_expression(&expr_node))
            .unwrap_or({
                // Default expression if parsing fails
                HirExpression::Literal(HirLiteral::Integer(0))
            });

        Some(HirIntentConstraint {
            constraint_type,
            expr,
        })
    }

    /// Build constraint expression without symbol resolution
    /// Intent constraints contain keywords like "maximize", "minimize" which are not symbols
    fn build_constraint_expression(node: &SyntaxNode) -> Option<HirExpression> {
        match node.kind() {
            SyntaxKind::LiteralExpr => {
                // Parse numeric literals
                let token = node.first_token()?;
                let text = token.text();
                if let Ok(val) = text.parse::<u64>() {
                    Some(HirExpression::Literal(HirLiteral::Integer(val)))
                } else {
                    None
                }
            }
            SyntaxKind::IdentExpr => {
                // For constraint expressions, treat identifiers as string literals
                // This handles keywords like "maximize", "minimize", "MHz", "W", etc.
                let token = node.first_token()?;
                let text = token.text().to_string();
                Some(HirExpression::Literal(HirLiteral::String(text)))
            }
            SyntaxKind::BinaryExpr => {
                // Parse binary expressions like "< 1000"
                // For now, just recursively parse the left side
                let left = node
                    .first_child()
                    .and_then(|expr_node| Self::build_constraint_expression(&expr_node))?;
                Some(left)
            }
            _ => None,
        }
    }

    /// Build requirement (stub)
    fn build_requirement(&mut self, node: &SyntaxNode) -> Option<HirRequirement> {
        let id = self.next_requirement_id();
        let name = self.extract_name(node)?;

        Some(HirRequirement {
            id,
            name,
            description: String::new(),
            verification: HirVerificationMethod::Simulation,
        })
    }

    // === Safety Analysis (ISO 26262) Builder Methods ===

    /// Build safety goal from SafetyGoalDecl CST node
    ///
    /// Parses: `safety_goal Name: ASIL_LEVEL { ... }`
    fn build_safety_goal(&mut self, node: &SyntaxNode) -> Option<SafetyGoalDef> {
        let name = self.extract_name(node)?;

        // Extract ASIL level from the declaration
        let asil = self.extract_asil_level(node);

        let mut goal = SafetyGoalDef::new(name).with_asil(asil);

        // Process key-value pairs from tokens in the body
        self.extract_safety_kv_pairs(node, |k, v| match k.as_str() {
            "id" => goal.id = v,
            "description" => goal.description = v,
            "ftti" => {
                if let Ok(ns) = v.replace('_', "").parse::<u64>() {
                    goal.ftti_ns = Some(ns);
                }
            }
            "mechanism" | "mechanisms" => {
                goal.mechanism_refs.push(v);
            }
            "hsi" => {
                goal.hsi_refs.push(v);
            }
            _ => {}
        });

        // Process child nodes (HSR declarations, target blocks)
        for child in node.children() {
            match child.kind() {
                SyntaxKind::HsrDecl => {
                    if let Some(hsr) = self.build_hsr(&child) {
                        goal.hsrs.push(hsr);
                    }
                }
                SyntaxKind::SafetyTargetBlock => {
                    // target { spfm: 99%, lfm: 90%, ... }
                    self.process_safety_target_block(&child, &mut goal);
                }
                _ => {}
            }
        }

        Some(goal)
    }

    /// Extract ASIL level from a safety_goal declaration
    fn extract_asil_level(&self, node: &SyntaxNode) -> AsilLevel {
        // Look for ASIL identifier after the colon (before the brace)
        let mut found_colon = false;
        for elem in node.children_with_tokens() {
            if let Some(token) = elem.as_token() {
                if token.kind() == SyntaxKind::Colon {
                    found_colon = true;
                } else if token.kind() == SyntaxKind::LBrace {
                    break; // Stop at body
                } else if found_colon && token.kind() == SyntaxKind::Ident {
                    let text = token.text();
                    return text.parse().unwrap_or(AsilLevel::Qm);
                }
            }
        }
        AsilLevel::Qm
    }

    /// Extract key-value pairs from a node's token stream
    ///
    /// Parses patterns like: `key: value,` or `key: "string",`
    fn extract_safety_kv_pairs<F>(&self, node: &SyntaxNode, mut handler: F)
    where
        F: FnMut(String, String),
    {
        let mut key: Option<String> = None;
        let mut after_colon = false;

        for elem in node.children_with_tokens() {
            if let Some(token) = elem.as_token() {
                match token.kind() {
                    SyntaxKind::Ident if key.is_none() && !after_colon => {
                        key = Some(token.text().to_string());
                    }
                    SyntaxKind::Colon => {
                        after_colon = true;
                    }
                    SyntaxKind::StringLiteral if after_colon => {
                        if let Some(k) = key.take() {
                            let text = token.text();
                            let value = text.trim_matches('"').to_string();
                            handler(k, value);
                        }
                        after_colon = false;
                    }
                    SyntaxKind::IntLiteral | SyntaxKind::FloatLiteral if after_colon => {
                        if let Some(k) = key.take() {
                            handler(k, token.text().to_string());
                        }
                        after_colon = false;
                    }
                    SyntaxKind::Comma => {
                        key = None;
                        after_colon = false;
                    }
                    SyntaxKind::LBrace | SyntaxKind::RBrace => {
                        // Don't reset on braces - they delimit the body
                    }
                    _ => {}
                }
            }
        }
    }

    /// Process target block with metric targets
    fn process_safety_target_block(&self, node: &SyntaxNode, goal: &mut SafetyGoalDef) {
        // target { spfm: 99%, lfm: 90%, pmhf: 10 }
        let mut targets = Vec::new();

        self.extract_safety_kv_pairs(node, |k, v| {
            targets.push(format!("{}={}", k, v));
        });

        if !targets.is_empty() {
            if goal.description.is_empty() {
                goal.description = format!("Targets: {}", targets.join(", "));
            } else {
                goal.description
                    .push_str(&format!(" | Targets: {}", targets.join(", ")));
            }
        }
    }

    /// Build Hardware Safety Requirement from HsrDecl
    fn build_hsr(&self, node: &SyntaxNode) -> Option<HsrDef> {
        let name = self.extract_name(node)?;
        let mut hsr = HsrDef::new(name);

        // Process HSR body key-value pairs
        self.extract_safety_kv_pairs(node, |k, v| match k.as_str() {
            "id" => hsr.id = v,
            "description" => hsr.description = v,
            "verification" => {
                hsr.verification_methods.push(match v.as_str() {
                    "review" => VerificationMethod::Review,
                    "analysis" => VerificationMethod::Analysis,
                    "simulation" => VerificationMethod::Simulation,
                    "formal" => VerificationMethod::FormalVerification,
                    "test" => VerificationMethod::HardwareTest,
                    "fault_injection" => VerificationMethod::FaultInjection,
                    _ => VerificationMethod::Custom(v),
                });
            }
            "allocation" => {
                hsr.allocation = match v.as_str() {
                    "hardware" | "hw" => HsrAllocation::Hardware,
                    "software" | "sw" => HsrAllocation::Software,
                    "both" => HsrAllocation::Both,
                    _ => HsrAllocation::Hardware,
                };
            }
            _ => {}
        });

        Some(hsr)
    }

    /// Process safety_entity declaration
    ///
    /// Parses: `safety_entity Name implements GoalName { ... }`
    /// This connects design instances to safety goals.
    fn process_safety_entity(&mut self, node: &SyntaxNode, hir: &mut Hir) {
        let _entity_name = match self.extract_name(node) {
            Some(name) => name,
            None => return,
        };

        // Extract the goal name from 'implements GoalName'
        let mut goal_name: Option<String> = None;
        let mut found_implements = false;
        for elem in node.children_with_tokens() {
            if let Some(token) = elem.as_token() {
                if token.kind() == SyntaxKind::ImplementsKw {
                    found_implements = true;
                } else if found_implements && token.kind() == SyntaxKind::Ident {
                    goal_name = Some(token.text().to_string());
                    break;
                }
            }
        }

        let _goal_ref = goal_name.unwrap_or_default();

        // Process safety entity body - covers, PSM overrides, etc.
        for child in node.children() {
            match child.kind() {
                SyntaxKind::CoversBlock => {
                    // covers { top.brake_main, top.brake_aux }
                    // These define which design instances implement this safety entity
                    // For now, we note them but don't process further
                    // Full implementation would link to actual instances
                }
                SyntaxKind::PsmOverride => {
                    // PSM overrides for safety mechanisms
                    if let Some(mechanism) = self.build_safety_mechanism_from_psm(&child) {
                        hir.safety_definitions.add_safety_mechanism(mechanism);
                    }
                }
                SyntaxKind::FmeaBlock => {
                    // FMEA definitions
                    // Full implementation would process FMEA entries
                }
                _ => {}
            }
        }
    }

    /// Build safety mechanism from PSM override block
    fn build_safety_mechanism_from_psm(&self, node: &SyntaxNode) -> Option<SafetyMechanismDef> {
        let name = self.extract_name(node)?;
        let mut mechanism = SafetyMechanismDef::new(name);

        // Process PSM body key-value pairs
        self.extract_safety_kv_pairs(node, |k, v| match k.as_str() {
            "dc" => {
                if let Ok(dc) = v.parse::<f64>() {
                    mechanism.dc_target = dc;
                }
            }
            "lc" => {
                if let Ok(lc) = v.parse::<f64>() {
                    mechanism.lc_target = Some(lc);
                }
            }
            "type" => {
                mechanism.mechanism_type = v.parse().unwrap_or_default();
            }
            "coverage" | "covers" => {
                mechanism.coverage_patterns.push(v);
            }
            "description" => {
                mechanism.description = Some(v);
            }
            _ => {}
        });

        Some(mechanism)
    }

    // === Helper methods ===

    /// Extract name from node
    fn extract_name(&self, node: &SyntaxNode) -> Option<String> {
        node.children_with_tokens()
            .filter_map(|elem| elem.into_token())
            .find(|t| t.kind() == SyntaxKind::Ident)
            .map(|t| t.text().to_string())
    }

    /// Extract name that allows keywords (for contexts like port names where keywords are valid)
    fn extract_name_allow_keywords(&self, node: &SyntaxNode) -> Option<String> {
        node.children_with_tokens()
            .filter_map(|elem| elem.into_token())
            .find(|t| {
                // Accept identifiers and keywords
                t.kind() == SyntaxKind::Ident || t.kind().is_keyword()
            })
            .map(|t| t.text().to_string())
    }

    /// Extract port direction
    fn extract_port_direction(&self, node: &SyntaxNode) -> HirPortDirection {
        if node.first_token_of_kind(SyntaxKind::InKw).is_some() {
            HirPortDirection::Input
        } else if node.first_token_of_kind(SyntaxKind::OutKw).is_some() {
            HirPortDirection::Output
        } else if node.first_token_of_kind(SyntaxKind::InoutKw).is_some() {
            HirPortDirection::Bidirectional
        } else if node.first_token_of_kind(SyntaxKind::PortKw).is_some() {
            HirPortDirection::Protocol
        } else {
            HirPortDirection::Input
        }
    }

    /// Extract edge type
    fn extract_edge_type(&self, node: &SyntaxNode) -> HirEdgeType {
        if node.first_token_of_kind(SyntaxKind::RiseKw).is_some() {
            HirEdgeType::Rising
        } else if node.first_token_of_kind(SyntaxKind::FallKw).is_some() {
            HirEdgeType::Falling
        } else if node.first_token_of_kind(SyntaxKind::ActiveKw).is_some() {
            HirEdgeType::Active
        } else if node.first_token_of_kind(SyntaxKind::InactiveKw).is_some() {
            HirEdgeType::Inactive
        } else {
            // Default to both edges if not specified
            HirEdgeType::Both
        }
    }

    /// Extract physical constraints from constraint block
    fn extract_physical_constraints(&mut self, node: &SyntaxNode) -> Option<PhysicalConstraints> {
        let mut constraints = PhysicalConstraints::empty();

        for pair in node
            .children()
            .filter(|c| c.kind() == SyntaxKind::ConstraintPair)
        {
            // Get key - the first NON-TRIVIA token (keyword or ident).
            // Whitespace is tokenized, so positional walks must skip trivia.
            let key_token = pair
                .children_with_tokens()
                .filter_map(|elem| elem.into_token())
                .find(|t| !t.kind().is_trivia());

            if key_token.is_none() {
                continue;
            }

            let key_text = key_token.unwrap().text().to_string();

            // Find the value (third non-trivia token) - may be string literal or keyword
            let value_token = pair
                .children_with_tokens()
                .filter_map(|elem| elem.into_token())
                .filter(|t| !t.kind().is_trivia())
                .nth(2); // Skip key and colon, get value

            // Extract value text and kind if available
            let (value_text, value_kind) = if let Some(token) = value_token {
                (token.text().to_string(), Some(token.kind()))
            } else {
                (String::new(), None)
            };

            match key_text.as_str() {
                "pin" => {
                    // Remove quotes from string literal
                    constraints.pin_location = Some(PinLocation::Single(
                        value_text.trim_matches('"').to_string(),
                    ));
                }
                "pins" => {
                    // Handle pin array - need to look for PinArray child node
                    for child in pair.children() {
                        if child.kind() == SyntaxKind::PinArray {
                            if let Some(pins) = self.extract_pin_array(&child) {
                                constraints.pin_location = Some(PinLocation::Multiple(pins));
                            }
                        }
                    }
                }
                "pin_p" | "pin_n" => {
                    // Handle differential pairs
                    let pin = value_text.trim_matches('"').to_string();
                    if key_text == "pin_p" {
                        if let Some(negative) = self.find_differential_pair(node, "pin_n") {
                            constraints.pin_location = Some(PinLocation::Differential {
                                positive: pin,
                                negative,
                            });
                        }
                    }
                }
                "drive_override" => {
                    constraints.drive_override = Some(value_text.trim_matches('"').to_string());
                }
                "io_standard" => {
                    constraints.io_standard = Some(value_text.trim_matches('"').to_string());
                }
                "vref" => {
                    match crate::hir::VrefSetting::parse_measured(value_text.trim_matches('"')) {
                        Ok(level) => constraints.vref_level = Some(level),
                        Err(message) => self.errors.push(HirError {
                            message,
                            span: self.make_span(&pair),
                        }),
                    }
                }
                "odt" => match crate::hir::parse_ohms(value_text.trim_matches('"')) {
                    Ok(ohms) => constraints.odt_ohms = Some(ohms),
                    Err(message) => self.errors.push(HirError {
                        message,
                        span: self.make_span(&pair),
                    }),
                },
                "vref_code" => match value_text.trim_matches('"').parse() {
                    Ok(code) => {
                        constraints.vref_level = Some(crate::hir::VrefSetting::DeviceCode(code))
                    }
                    Err(_) => self.errors.push(HirError {
                        message: format!(
                            "vref_code \"{value_text}\" is not a reference generator code"
                        ),
                        span: self.make_span(&pair),
                    }),
                },
                "slew" => {
                    // Look for SlewRate child node or direct keyword
                    if let Some(slew_node) = pair.first_child_of_kind(SyntaxKind::SlewRate) {
                        if slew_node.first_token_of_kind(SyntaxKind::FastKw).is_some() {
                            constraints.slew_rate = Some(SlewRate::Fast);
                        } else if slew_node.first_token_of_kind(SyntaxKind::SlowKw).is_some() {
                            constraints.slew_rate = Some(SlewRate::Slow);
                        } else if slew_node
                            .first_token_of_kind(SyntaxKind::MediumKw)
                            .is_some()
                        {
                            constraints.slew_rate = Some(SlewRate::Medium);
                        }
                    } else {
                        // Try direct keyword
                        match value_kind {
                            Some(SyntaxKind::FastKw) => {
                                constraints.slew_rate = Some(SlewRate::Fast);
                            }
                            Some(SyntaxKind::SlowKw) => {
                                constraints.slew_rate = Some(SlewRate::Slow)
                            }
                            Some(SyntaxKind::MediumKw) => {
                                constraints.slew_rate = Some(SlewRate::Medium)
                            }
                            _ => {}
                        }
                    }
                }
                "pull" => {
                    // Look for Termination child node or direct keyword
                    if let Some(term_node) = pair.first_child_of_kind(SyntaxKind::Termination) {
                        if term_node.first_token_of_kind(SyntaxKind::UpKw).is_some() {
                            constraints.termination = Some(Termination::PullUp);
                        } else if term_node.first_token_of_kind(SyntaxKind::DownKw).is_some() {
                            constraints.termination = Some(Termination::PullDown);
                        } else if term_node.first_token_of_kind(SyntaxKind::NoneKw).is_some() {
                            constraints.termination = Some(Termination::None);
                        } else if term_node
                            .first_token_of_kind(SyntaxKind::KeeperKw)
                            .is_some()
                        {
                            constraints.termination = Some(Termination::Keeper);
                        }
                    } else {
                        // Try direct keyword
                        match value_kind {
                            Some(SyntaxKind::UpKw) => {
                                constraints.termination = Some(Termination::PullUp)
                            }
                            Some(SyntaxKind::DownKw) => {
                                constraints.termination = Some(Termination::PullDown)
                            }
                            Some(SyntaxKind::NoneKw) => {
                                constraints.termination = Some(Termination::None)
                            }
                            Some(SyntaxKind::KeeperKw) => {
                                constraints.termination = Some(Termination::Keeper)
                            }
                            _ => {}
                        }
                    }
                }
                "schmitt" => match value_kind {
                    Some(SyntaxKind::TrueKw) => constraints.schmitt_trigger = Some(true),
                    Some(SyntaxKind::FalseKw) => constraints.schmitt_trigger = Some(false),
                    _ => {}
                },
                "bank" => {
                    if let Ok(bank_num) = value_text.parse::<u32>() {
                        constraints.bank = Some(bank_num);
                    }
                }
                "diff_term" => match value_kind {
                    Some(SyntaxKind::TrueKw) => constraints.diff_term = Some(true),
                    Some(SyntaxKind::FalseKw) => constraints.diff_term = Some(false),
                    _ => {}
                },
                "pad" | "pad_type" => {
                    // Parse pad type: pad: input, pad: output, etc.
                    let value_lower = value_text.to_lowercase();
                    constraints.pad_type = match value_lower.as_str() {
                        "input" => Some(PadType::Input),
                        "output" => Some(PadType::Output),
                        "bidirectional" | "bidir" | "inout" => Some(PadType::Bidirectional),
                        "clock" | "clk" => Some(PadType::Clock),
                        "power" | "vdd" => Some(PadType::Power),
                        "ground" | "gnd" | "vss" => Some(PadType::Ground),
                        "analog" => Some(PadType::Analog),
                        "power_ldo" | "ldo" => Some(PadType::PowerLdo),
                        _ => None,
                    };
                }
                "pad_cell" => {
                    // Specific pad cell name: pad_cell: "IOPAD_IN_X1"
                    constraints.pad_cell = Some(value_text.trim_matches('"').to_string());
                }
                "ldo_vin" | "ldo_input_mv" => {
                    // LDO input voltage: ldo_vin: 3300
                    if let Ok(voltage) = value_text.parse::<u32>() {
                        let ldo = constraints.ldo_config.get_or_insert(LdoConfig {
                            input_voltage_mv: 0,
                            output_voltage_mv: 0,
                            max_current_ma: 0,
                        });
                        ldo.input_voltage_mv = voltage;
                    }
                }
                "ldo_vout" | "ldo_output_mv" => {
                    // LDO output voltage: ldo_vout: 1800
                    if let Ok(voltage) = value_text.parse::<u32>() {
                        let ldo = constraints.ldo_config.get_or_insert(LdoConfig {
                            input_voltage_mv: 0,
                            output_voltage_mv: 0,
                            max_current_ma: 0,
                        });
                        ldo.output_voltage_mv = voltage;
                    }
                }
                "ldo_current" | "ldo_max_ma" => {
                    // LDO max current: ldo_current: 100
                    if let Ok(current) = value_text.parse::<u32>() {
                        let ldo = constraints.ldo_config.get_or_insert(LdoConfig {
                            input_voltage_mv: 0,
                            output_voltage_mv: 0,
                            max_current_ma: 0,
                        });
                        ldo.max_current_ma = current;
                    }
                }
                "input_delay" | "output_delay" => match Self::parse_io_delay(&pair) {
                    Ok(delay) => {
                        let timing = constraints.timing.get_or_insert_with(PortTiming::default);
                        let slot = if key_text == "input_delay" {
                            &mut timing.input_delay
                        } else {
                            &mut timing.output_delay
                        };
                        if slot.replace(delay).is_some() {
                            self.errors.push(HirError {
                                message: format!("`{key_text}` is given twice"),
                                span: self.make_span(&pair),
                            });
                        }
                    }
                    Err(message) => self.errors.push(HirError {
                        message: format!("{key_text}: {message}"),
                        span: self.make_span(&pair),
                    }),
                },
                "input_transition" => match Self::parse_transition(&pair) {
                    Ok(picoseconds) => {
                        let timing = constraints.timing.get_or_insert_with(PortTiming::default);
                        if timing.input_transition_ps.replace(picoseconds).is_some() {
                            self.errors.push(HirError {
                                message: "`input_transition` is given twice".to_string(),
                                span: self.make_span(&pair),
                            });
                        }
                    }
                    Err(message) => self.errors.push(HirError {
                        message: format!("input_transition: {message}"),
                        span: self.make_span(&pair),
                    }),
                },
                "static" => {
                    if value_kind.is_some() {
                        self.errors.push(HirError {
                            message: "`static` takes no value: write it alone, as `@ { static }`"
                                .to_string(),
                            span: self.make_span(&pair),
                        });
                    }
                    constraints
                        .timing
                        .get_or_insert_with(PortTiming::default)
                        .is_static = true;
                }
                "io_delay" => self.errors.push(HirError {
                    message: "`io_delay` is an entity's default (`constraint timing { io_delay: \
                              20% }`); a port takes `input_delay` or `output_delay`"
                        .to_string(),
                    span: self.make_span(&pair),
                }),
                _ => {}
            }
        }

        Some(constraints)
    }

    /// The time an edge takes that a constraint pair gives: `key: 0.2ns`.
    /// One time, more than nothing, and not a share of a clock's period:
    /// how sharp an edge is has nothing to do with how often it comes.
    fn parse_transition(pair: &SyntaxNode) -> Result<f64, String> {
        let delay = Self::parse_io_delay(pair)?;
        match (delay.min, delay.max) {
            (DelayAmount::Picoseconds(min), DelayAmount::Picoseconds(max)) if min == max => {
                if min > 0.0 {
                    Ok(min)
                } else {
                    Err("an edge takes some time: give one above zero, as `0.2ns`".to_string())
                }
            }
            (DelayAmount::Picoseconds(_), DelayAmount::Picoseconds(_)) => {
                Err("give one time, as `0.2ns`, not a range".to_string())
            }
            _ => Err("give a time, as `0.2ns`, not a share of the clock period".to_string()),
        }
    }

    /// The delay a constraint pair gives: `key: 2ns`, `key: 20%`, or a
    /// range from its earliest to its latest, `key: 0.5ns..3ns`.
    fn parse_io_delay(pair: &SyntaxNode) -> Result<IoDelay, String> {
        let tokens: Vec<_> = pair
            .children_with_tokens()
            .filter_map(|elem| elem.into_token())
            .filter(|t| !t.kind().is_trivia())
            .skip(2) // the key and its colon
            .collect();
        let mut position = 0;
        let amount = |position: &mut usize| -> Result<DelayAmount, String> {
            let negative = tokens
                .get(*position)
                .is_some_and(|t| t.kind() == SyntaxKind::Minus);
            if negative {
                *position += 1;
            }
            let number: f64 = tokens
                .get(*position)
                .filter(|t| matches!(t.kind(), SyntaxKind::IntLiteral | SyntaxKind::FloatLiteral))
                .and_then(|t| t.text().replace('_', "").parse().ok())
                .ok_or("expected a delay, as `2ns` or `20%`")?;
            *position += 1;
            let unit = match tokens.get(*position) {
                Some(t) if matches!(t.kind(), SyntaxKind::Ident | SyntaxKind::Percent) => {
                    *position += 1;
                    t.text().to_string()
                }
                _ => String::new(),
            };
            DelayAmount::parse(if negative { -number } else { number }, &unit)
        };
        let min = amount(&mut position)?;
        let is_range = tokens
            .get(position)
            .is_some_and(|t| t.kind() == SyntaxKind::DotDot);
        if !is_range {
            return match tokens.get(position) {
                None => Ok(IoDelay::exactly(min)),
                Some(extra) => Err(format!("unexpected `{}` after the delay", extra.text())),
            };
        }
        position += 1;
        let max = amount(&mut position)?;
        if let Some(extra) = tokens.get(position) {
            return Err(format!("unexpected `{}` after the range", extra.text()));
        }
        match (min, max) {
            (DelayAmount::Picoseconds(low), DelayAmount::Picoseconds(high))
            | (DelayAmount::ShareOfPeriod(low), DelayAmount::ShareOfPeriod(high)) => {
                if low > high {
                    return Err(
                        "a range runs from the earliest delay to the latest: this one starts \
                         at the larger value"
                            .to_string(),
                    );
                }
            }
            _ => {
                return Err(
                    "both ends of a range are times, or both are shares of the period".to_string(),
                )
            }
        }
        Ok(IoDelay { min, max })
    }

    /// Check a port's timing settings against what the port is.
    fn check_port_timing(
        &mut self,
        name: &str,
        direction: &HirPortDirection,
        port_type: &HirType,
        timing: &PortTiming,
        span: Option<SourceSpan>,
    ) {
        let mut problems = Vec::new();
        if matches!(port_type, HirType::Clock(_)) {
            problems.push(format!(
                "`{name}` is a clock: other ports are timed against it, and it takes no \
                 timing setting of its own"
            ));
        } else {
            if timing.input_delay.is_some() && matches!(direction, HirPortDirection::Output) {
                problems.push(format!(
                    "`{name}` is an output: it takes `output_delay`, not `input_delay`"
                ));
            }
            if timing.output_delay.is_some() && matches!(direction, HirPortDirection::Input) {
                problems.push(format!(
                    "`{name}` is an input: it takes `input_delay`, not `output_delay`"
                ));
            }
            if timing.input_transition_ps.is_some() && matches!(direction, HirPortDirection::Output)
            {
                problems.push(format!(
                    "`{name}` is an output: `input_transition` is how sharp an input's edge is"
                ));
            }
            if timing.is_static && (timing.input_delay.is_some() || timing.output_delay.is_some()) {
                problems.push(format!(
                    "`{name}` is `static`, so no path through it is timed: it takes no delay"
                ));
            }
        }
        for message in problems {
            self.errors.push(HirError {
                message,
                span: span.clone(),
            });
        }
    }

    /// An entity's `constraint timing { io_delay: ..., input_transition:
    /// ... }`: the delay of its ports that give none, and how sharp the
    /// edges of its inputs are that do not say.
    fn extract_entity_io_delay(
        &mut self,
        port_list: &SyntaxNode,
    ) -> (Option<IoDelay>, Option<f64>) {
        let mut io_delay = None;
        let mut input_transition = None;
        let blocks: Vec<_> = port_list
            .children()
            .filter(|c| c.kind() == SyntaxKind::TimingConstraintBlock)
            .collect();
        for block in blocks.iter().skip(1) {
            self.errors.push(HirError {
                message: "an entity has one `constraint timing` block".to_string(),
                span: self.make_span(block),
            });
        }
        let Some(block) = blocks.first() else {
            return (None, None);
        };
        for pair in block
            .children()
            .filter(|c| c.kind() == SyntaxKind::ConstraintPair)
        {
            let key = pair
                .children_with_tokens()
                .filter_map(|elem| elem.into_token())
                .find(|t| !t.kind().is_trivia())
                .map(|t| t.text().to_string())
                .unwrap_or_default();
            if key == "input_transition" {
                match Self::parse_transition(&pair) {
                    Ok(picoseconds) if input_transition.is_none() => {
                        input_transition = Some(picoseconds)
                    }
                    Ok(_) => self.errors.push(HirError {
                        message: "`input_transition` is given twice".to_string(),
                        span: self.make_span(&pair),
                    }),
                    Err(message) => self.errors.push(HirError {
                        message: format!("input_transition: {message}"),
                        span: self.make_span(&pair),
                    }),
                }
                continue;
            }
            if key != "io_delay" {
                self.errors.push(HirError {
                    message: format!(
                        "`{key}` is not a timing setting of an entity: it has `io_delay` and \
                         `input_transition`"
                    ),
                    span: self.make_span(&pair),
                });
                continue;
            }
            match Self::parse_io_delay(&pair) {
                Ok(delay) if io_delay.is_none() => io_delay = Some(delay),
                Ok(_) => self.errors.push(HirError {
                    message: "`io_delay` is given twice".to_string(),
                    span: self.make_span(&pair),
                }),
                Err(message) => self.errors.push(HirError {
                    message: format!("io_delay: {message}"),
                    span: self.make_span(&pair),
                }),
            }
        }
        (io_delay, input_transition)
    }

    /// Settle the timing of an entity's ports: every port with a delay must
    /// have a clock to measure it against, and ports that say nothing take
    /// the entity's `io_delay`.
    fn settle_port_timing(
        &mut self,
        ports: &mut [HirPort],
        spans: &[Option<SourceSpan>],
        (io_delay, input_transition): (Option<IoDelay>, Option<f64>),
    ) {
        let clock_domains: Vec<Option<String>> = ports
            .iter()
            .filter(|p| matches!(p.port_type, HirType::Clock(_)))
            .map(|p| p.clock_domain_name.clone())
            .collect();
        for (index, port) in ports.iter_mut().enumerate() {
            if matches!(port.port_type, HirType::Clock(_)) {
                continue;
            }
            // An input that does not say how sharp its edge is takes the
            // entity's word
            if let (Some(picoseconds), HirPortDirection::Input | HirPortDirection::Bidirectional) =
                (input_transition, &port.direction)
            {
                let timing = port
                    .physical_constraints
                    .get_or_insert_with(PhysicalConstraints::empty)
                    .timing
                    .get_or_insert_with(PortTiming::default);
                if !timing.is_static && timing.input_transition_ps.is_none() {
                    timing.input_transition_ps = Some(picoseconds);
                }
            }
            let timing = port
                .physical_constraints
                .as_ref()
                .and_then(|c| c.timing.as_ref());
            let has_delay =
                timing.is_some_and(|t| t.input_delay.is_some() || t.output_delay.is_some());
            if has_delay {
                let problem = match &port.clock_domain_name {
                    Some(domain) if !clock_domains.contains(&Some(domain.clone())) => {
                        Some(format!(
                            "`{}` has a delay against the clock of '{domain}, but the entity \
                             has no clock port of that domain",
                            port.name
                        ))
                    }
                    None if clock_domains.len() != 1 => Some(format!(
                        "`{}` has a delay, but no clock to measure it against: the entity has \
                         {} clock ports, so give the port its clock's domain, as `bit<'clk>`",
                        port.name,
                        clock_domains.len()
                    )),
                    _ => None,
                };
                if let Some(message) = problem {
                    self.errors.push(HirError {
                        message,
                        span: spans.get(index).cloned().flatten(),
                    });
                }
                continue;
            }
            let (Some(delay), false) = (io_delay, timing.is_some_and(|t| t.is_static)) else {
                continue;
            };
            let timing = port
                .physical_constraints
                .get_or_insert_with(PhysicalConstraints::empty)
                .timing
                .get_or_insert_with(PortTiming::default);
            match port.direction {
                HirPortDirection::Input => timing.input_delay = Some(delay),
                HirPortDirection::Output => timing.output_delay = Some(delay),
                HirPortDirection::Bidirectional => {
                    timing.input_delay = Some(delay);
                    timing.output_delay = Some(delay);
                }
                HirPortDirection::Protocol => {}
            }
        }
    }

    /// Extract string literal from node
    fn extract_string_literal(&self, node: &SyntaxNode) -> Option<String> {
        node.children_with_tokens()
            .filter_map(|elem| elem.into_token())
            .find(|t| t.kind() == SyntaxKind::StringLiteral)
            .map(|t| {
                // Remove quotes
                let text = t.text();
                text.trim_matches('"').to_string()
            })
    }

    /// Extract pin array from node
    fn extract_pin_array(&self, array_node: &SyntaxNode) -> Option<Vec<String>> {
        let mut pins = Vec::new();
        for token in array_node
            .children_with_tokens()
            .filter_map(|elem| elem.into_token())
        {
            if token.kind() == SyntaxKind::StringLiteral {
                let pin = token.text().trim_matches('"').to_string();
                pins.push(pin);
            }
        }

        if pins.is_empty() {
            None
        } else {
            Some(pins)
        }
    }

    /// Find differential pair partner in constraint block
    fn find_differential_pair(
        &self,
        constraint_block: &SyntaxNode,
        key_name: &str,
    ) -> Option<String> {
        for pair in constraint_block
            .children()
            .filter(|c| c.kind() == SyntaxKind::ConstraintPair)
        {
            let key = pair
                .children_with_tokens()
                .filter_map(|elem| elem.into_token())
                .find(|t| t.kind() == SyntaxKind::Ident)
                .map(|t| t.text().to_string())?;

            if key == key_name {
                let value_node = pair.children().nth(1)?;
                return self.extract_string_literal(&value_node);
            }
        }
        None
    }

    /// Extract slew rate from node
    fn extract_slew_rate(&self, node: &SyntaxNode) -> Option<SlewRate> {
        let slew_node = node.first_child_of_kind(SyntaxKind::SlewRate)?;

        if slew_node.first_token_of_kind(SyntaxKind::FastKw).is_some() {
            Some(SlewRate::Fast)
        } else if slew_node.first_token_of_kind(SyntaxKind::SlowKw).is_some() {
            Some(SlewRate::Slow)
        } else if slew_node
            .first_token_of_kind(SyntaxKind::MediumKw)
            .is_some()
        {
            Some(SlewRate::Medium)
        } else {
            None
        }
    }

    /// Extract termination from node
    fn extract_termination(&self, node: &SyntaxNode) -> Option<Termination> {
        let term_node = node.first_child_of_kind(SyntaxKind::Termination)?;

        if term_node.first_token_of_kind(SyntaxKind::UpKw).is_some() {
            Some(Termination::PullUp)
        } else if term_node.first_token_of_kind(SyntaxKind::DownKw).is_some() {
            Some(Termination::PullDown)
        } else if term_node.first_token_of_kind(SyntaxKind::NoneKw).is_some() {
            Some(Termination::None)
        } else if term_node
            .first_token_of_kind(SyntaxKind::KeeperKw)
            .is_some()
        {
            Some(Termination::Keeper)
        } else {
            None
        }
    }

    /// Extract boolean from node
    fn extract_boolean(&self, node: &SyntaxNode) -> Option<bool> {
        if node.first_token_of_kind(SyntaxKind::TrueKw).is_some() {
            Some(true)
        } else if node.first_token_of_kind(SyntaxKind::FalseKw).is_some() {
            Some(false)
        } else {
            None
        }
    }

    /// Extract integer from node
    fn extract_integer(&self, node: &SyntaxNode) -> Option<i64> {
        node.children_with_tokens()
            .filter_map(|elem| elem.into_token())
            .find(|t| t.kind() == SyntaxKind::IntLiteral)
            .and_then(|t| t.text().parse().ok())
    }

    /// Extract HIR type from node
    fn extract_hir_type(&mut self, node: &SyntaxNode) -> HirType {
        // Look for type nodes in children
        if let Some(type_node) = node.first_child_of_kind(SyntaxKind::TypeExpr) {
            return self.build_hir_type(&type_node);
        }

        // BUG FIX #86: Handle TypeAnnotation wrapper (common in function parameters)
        if let Some(type_annotation) = node.first_child_of_kind(SyntaxKind::TypeAnnotation) {
            return self.extract_hir_type(&type_annotation);
        }

        // Check for specific type nodes
        for child in node.children() {
            match child.kind() {
                SyntaxKind::BitType => {
                    return self.build_bit_type(&child);
                }
                SyntaxKind::NatType => {
                    return self.build_nat_type(&child);
                }
                SyntaxKind::IntType => {
                    return self.build_int_type(&child);
                }
                SyntaxKind::LogicType => {
                    return self.build_logic_type(&child);
                }
                SyntaxKind::ClockType => {
                    return self.build_clock_type(&child);
                }
                SyntaxKind::ResetType => {
                    return self.build_reset_type(&child);
                }
                SyntaxKind::StreamType => {
                    // Stream<T> type - extract inner type
                    if let Some(inner_type_node) = child.children().next() {
                        let inner = Box::new(self.extract_hir_type(&inner_type_node));
                        return HirType::Stream(inner);
                    } else {
                        // Default to Stream<bit[8]> if no inner type specified
                        return HirType::Stream(Box::new(HirType::Bit(8)));
                    }
                }
                // NOTE: Fp16Type, Fp32Type, Fp64Type syntax kinds removed.
                // fp16, fp32, fp64 are now parsed as IdentType and resolved below.
                SyntaxKind::ArrayType => {
                    return self.build_array_type(&child);
                }
                SyntaxKind::IdentType | SyntaxKind::CustomType => {
                    if let Some(name) = child.first_token_of_kind(SyntaxKind::Ident) {
                        let type_name = name.text().to_string();

                        // Check for generic type arguments (e.g., fp<F>, vec<T, N>)
                        if let Some(arg_list) = child.first_child_of_kind(SyntaxKind::ArgList) {
                            // This is a parametric type with generic arguments
                            trace!(
                                "[TYPE_PARAMETRIC] Found parametric type '{}' with ArgList",
                                type_name
                            );

                            // Special case: fp<F> for floating-point types
                            if type_name == "fp" {
                                // Extract the format expression from the first argument
                                for arg_child in arg_list.children() {
                                    if arg_child.kind() == SyntaxKind::Arg {
                                        if let Some(expr_node) = arg_child.children().next() {
                                            if let Some(expr) = self.build_expression(&expr_node) {
                                                trace!(
                                                    "[TYPE_PARAMETRIC] fp<...> format expr: {:?}",
                                                    expr
                                                );
                                                return HirType::FpParametric {
                                                    format: Box::new(expr),
                                                };
                                            }
                                        }
                                    } else if let Some(expr) = self.build_expression(&arg_child) {
                                        // Direct expression without Arg wrapper
                                        trace!(
                                            "[TYPE_PARAMETRIC] fp<...> direct format expr: {:?}",
                                            expr
                                        );
                                        return HirType::FpParametric {
                                            format: Box::new(expr),
                                        };
                                    }
                                }
                            }

                            // BUG #228 FIX: Handle fixed<WIDTH, FRAC, SIGNED> parametric type
                            if type_name == "fixed" {
                                // Extract width, frac, signed arguments
                                let args: Vec<_> = arg_list
                                    .children()
                                    .filter(|c| {
                                        c.kind() == SyntaxKind::Arg
                                            || self.build_expression(c).is_some()
                                    })
                                    .collect();

                                let mut arg_exprs: Vec<HirExpression> = Vec::new();
                                for arg_child in arg_list.children() {
                                    if arg_child.kind() == SyntaxKind::Arg {
                                        if let Some(expr_node) = arg_child.children().next() {
                                            if let Some(expr) = self.build_expression(&expr_node) {
                                                arg_exprs.push(expr);
                                            }
                                        }
                                    } else if let Some(expr) = self.build_expression(&arg_child) {
                                        // Direct expression without Arg wrapper
                                        arg_exprs.push(expr);
                                    }
                                }

                                if arg_exprs.len() >= 3 {
                                    trace!(
                                        "[TYPE_PARAMETRIC] fixed<...> args: width={:?}, frac={:?}, signed={:?}",
                                        arg_exprs[0], arg_exprs[1], arg_exprs[2]
                                    );
                                    return HirType::FixedParametric {
                                        width: Box::new(arg_exprs[0].clone()),
                                        frac: Box::new(arg_exprs[1].clone()),
                                        signed: Box::new(arg_exprs[2].clone()),
                                    };
                                }
                            }

                            // `vec2<T>`/`vec3<T>`/`vec4<T>`: keep the element
                            // type. HirType::Vec2/3/4 carry it and MIR already
                            // converts them; falling through to Custom("vec3")
                            // threw the argument away, leaving convert_type to
                            // guess — it defaulted to fp32 with a TODO saying
                            // so. The same loss is why `v[i]` could not be
                            // typed: with only a name, infer_hir_type had no
                            // element type to hand back, so indexing fell to
                            // its `_ => Bit(1)` case and `v[i].mul(k)` looked
                            // for `impl Mul for bit[1]`.
                            if matches!(type_name.as_str(), "vec" | "vec2" | "vec3" | "vec4") {
                                // A generic argument parses as an EXPRESSION,
                                // not a type — which is why the `fixed<...>`
                                // case above reads its arguments with
                                // build_expression. So the element arrives as
                                // a bare identifier and is resolved the way any
                                // named type is. Anything that is not a plain
                                // identifier falls through to Custom, i.e. to
                                // the previous behaviour, rather than guessing.
                                let elem = arg_list.children().find_map(|c| {
                                    let inner = if c.kind() == SyntaxKind::Arg {
                                        c.children().next()?
                                    } else {
                                        c.clone()
                                    };
                                    let text = inner.text().to_string();
                                    let name = text.trim();
                                    if name.is_empty()
                                        || !name.chars().all(|ch| ch.is_alphanumeric() || ch == '_')
                                    {
                                        return None;
                                    }
                                    Some(self.symbols.user_types.get(name).cloned().unwrap_or(
                                        match name {
                                            "fp16" => HirType::Float16,
                                            "fp32" => HirType::Float32,
                                            "fp64" => HirType::Float64,
                                            _ => HirType::Custom(name.to_string()),
                                        },
                                    ))
                                });
                                // `vec<T, N>` is the general alias
                                // (`pub type vec<T, const N: nat> = T[N]`), so
                                // it carries a SIZE as well as an element, and
                                // the size may be the generic parameter itself.
                                // HirType::ArrayExpr holds exactly that, and
                                // substitute_type already collapses it to a
                                // concrete Array once N is bound.
                                if type_name == "vec" {
                                    let size = arg_list
                                        .children()
                                        .filter_map(|c| {
                                            let inner = if c.kind() == SyntaxKind::Arg {
                                                c.children().next()?
                                            } else {
                                                c.clone()
                                            };
                                            self.build_expression(&inner)
                                        })
                                        .nth(1);
                                    return match (elem, size) {
                                        (Some(elem), Some(size)) => {
                                            HirType::ArrayExpr(Box::new(elem), Box::new(size))
                                        }
                                        _ => HirType::Custom("vec".to_string()),
                                    };
                                }
                                // `vec2/3/4<T>` are ALIASES for `vec<T, 2/3/4>`
                                // — the stdlib defines them that way — so they
                                // are one type and must have one
                                // representation. Mapping the aliases to
                                // Vec2/3/4 while the general form became an
                                // array split them: the aliases flattened to
                                // x/y/z, the general form to 0/1/2, and a
                                // `VecAdd<T, N>` output could not be read into
                                // a `vec3<T>` signal because `result__0` never
                                // met `new_vel__x`. `.x/.y/.z/.w` are names for
                                // indices 0..3 instead.
                                if let Some(elem) = elem {
                                    let n: u32 = match type_name.as_str() {
                                        "vec2" => 2,
                                        "vec3" => 3,
                                        _ => 4,
                                    };
                                    return HirType::Array(Box::new(elem), n);
                                }
                            }

                            // TODO: Handle other parametric types beyond
                            // `fixed` and `vec2/3/4`; these fall through to
                            // Custom type handling.
                        }

                        // Check if this is a user-defined type (struct, enum, union, distinct) FIRST
                        // This allows stdlib-defined distinct types like fp32 to take precedence
                        if let Some(user_type) = self.symbols.user_types.get(&type_name) {
                            return user_type.clone();
                        }

                        // Fallback for fp16, fp32, fp64 when stdlib isn't loaded
                        // With stdlib, these are distinct types in user_types; without, use primitives
                        match type_name.as_str() {
                            "fp16" => return HirType::Float16,
                            "fp32" => return HirType::Float32,
                            "fp64" => return HirType::Float64,
                            _ => {}
                        }

                        // `ncl<N>` has HIR/MIR/codegen support (dual-rail,
                        // 2x physical width) that NOTHING reaches: the parser
                        // never emits SyntaxKind::NclType, so the name fell
                        // through to Custom("ncl") and MIR mapped it to
                        // Bit(1). A port declared `ncl<8>` silently became one
                        // bit wide. Reject it rather than emit wrong hardware.
                        if type_name == "ncl" {
                            self.errors.push(HirError {
                                message: "`ncl<N>` dual-rail types are not implemented —                                           declare the entity `async` and let NCL synthesis                                           handle the encoding"
                                    .to_string(),
                                span: self.make_span(&child),
                            });
                        }

                        // All other named types resolve to Custom(name)
                        return HirType::Custom(type_name);
                    }
                }
                SyntaxKind::InlineStructType => {
                    // Inline struct: struct { field1: Type1, field2: Type2 }
                    return self.build_inline_struct_type(&child);
                }
                SyntaxKind::InlineEnumType => {
                    // Inline enum: enum { Variant1, Variant2, ... }
                    return self.build_inline_enum_type(&child);
                }
                SyntaxKind::InlineUnionType => {
                    // Inline union: union { field1: Type1, field2: Type2 }
                    return self.build_inline_union_type(&child);
                }
                SyntaxKind::TupleType => {
                    // Tuple type: (Type1, Type2, ...)
                    // Extract all element types from children
                    // Extract all element types from TypeAnnotation children
                    let element_types: Vec<_> = child
                        .children()
                        .filter_map(|c| {
                            // Process TypeAnnotation children to get the actual types
                            if c.kind() == SyntaxKind::TypeAnnotation {
                                Some(self.extract_hir_type(&c))
                            } else {
                                None
                            }
                        })
                        .collect();
                    return HirType::Tuple(element_types);
                }
                SyntaxKind::NclType => {
                    // NCL dual-rail type: ncl<N>
                    return self.build_ncl_type(&child);
                }
                _ => {}
            }
        }

        // Check if this is a literal expression (for const generic arguments like ::<32>)
        // Phase 1: Generic functions with const parameters
        // The node might be wrapped in an Arg node, so check children too
        if node.kind() == SyntaxKind::LiteralExpr {
            if let Some(expr) = self.build_literal_expr(node) {
                // Wrap literals in NatExpr so they can be used as const arguments
                return HirType::NatExpr(Box::new(expr));
            }
        }

        // Check if any child is a literal (for type arguments wrapped in Arg nodes)
        for child in node.children() {
            if child.kind() == SyntaxKind::LiteralExpr {
                if let Some(expr) = self.build_literal_expr(&child) {
                    return HirType::NatExpr(Box::new(expr));
                }
            }
        }

        // Default to bit[8] if no type found
        HirType::Bit(8)
    }

    /// A generic argument of a call that is an expression other than a
    /// literal (`F`, `W - 1`, `F.total_bits`), not a type
    fn const_generic_argument(&mut self, arg_node: &SyntaxNode) -> Option<HirExpression> {
        let is_expression = |k: SyntaxKind| {
            matches!(
                k,
                SyntaxKind::IdentExpr
                    | SyntaxKind::FieldExpr
                    | SyntaxKind::BinaryExpr
                    | SyntaxKind::UnaryExpr
                    | SyntaxKind::ParenExpr
                    | SyntaxKind::PathExpr
            )
        };
        let node = if is_expression(arg_node.kind()) {
            arg_node.clone()
        } else {
            // A type child means a type argument
            if arg_node.children().any(|c| !is_expression(c.kind())) {
                return None;
            }
            arg_node.children().find(|c| is_expression(c.kind()))?
        };
        // A name that is a type (`f<MyStruct>`) is a type argument
        if node.kind() == SyntaxKind::IdentExpr {
            let name = node
                .first_token_of_kind(SyntaxKind::Ident)
                .map(|t| t.text().to_string())?;
            if self.symbols.user_types.contains_key(&name) {
                return None;
            }
        }
        self.build_expression(&node)
    }

    /// Build HIR type from type expression node
    fn build_hir_type(&mut self, node: &SyntaxNode) -> HirType {
        // Recursively extract from type expression
        for child in node.children() {
            match child.kind() {
                SyntaxKind::BitType => return self.build_bit_type(&child),
                SyntaxKind::ClockType => return self.build_clock_type(&child),
                SyntaxKind::ResetType => return self.build_reset_type(&child),
                // NOTE: fp16, fp32, fp64 are no longer reserved keywords.
                // They are now parsed as IdentType and resolved from stdlib.
                SyntaxKind::StreamType => {
                    // Stream<T> type
                    if let Some(inner_type_node) = child.children().next() {
                        let inner = Box::new(self.extract_hir_type(&inner_type_node));
                        return HirType::Stream(inner);
                    } else {
                        return HirType::Stream(Box::new(HirType::Bit(8)));
                    }
                }
                SyntaxKind::TupleType => {
                    // Tuple type: (Type1, Type2, ...)
                    let element_types = child
                        .children()
                        .filter_map(|c| {
                            if c.kind() == SyntaxKind::TypeExpr {
                                Some(self.extract_hir_type(&c))
                            } else {
                                None
                            }
                        })
                        .collect();
                    return HirType::Tuple(element_types);
                }
                SyntaxKind::NclType => {
                    // NCL dual-rail type: ncl<N>
                    return self.build_ncl_type(&child);
                }
                // BUG #183 FIX: Add handlers for NatType and IntType which were missing
                // This caused nat[6] to fall through to default Bit(8)
                SyntaxKind::NatType => return self.build_nat_type(&child),
                SyntaxKind::IntType => return self.build_int_type(&child),
                SyntaxKind::LogicType => return self.build_logic_type(&child),
                _ => {}
            }
        }
        HirType::Bit(8) // Default
    }

    /// Build NCL dual-rail type with width
    /// NCL (Null Convention Logic) uses dual-rail encoding: 2 bits per logical bit
    fn build_ncl_type(&mut self, node: &SyntaxNode) -> HirType {
        // Look for width specification <N>
        if let Some(width_node) = node.first_child_of_kind(SyntaxKind::WidthSpec) {
            // Look for expression inside width spec
            for child in width_node.children() {
                // Check if it's a simple identifier that might be a generic parameter
                if child.kind() == SyntaxKind::IdentExpr {
                    if let Some(ident_token) = child.first_token_of_kind(SyntaxKind::Ident) {
                        let name = ident_token.text().to_string();
                        // Check if this is a generic parameter
                        if let Some(SymbolId::GenericParam(param_name)) = self.symbols.lookup(&name)
                        {
                            return HirType::NclParam(param_name.clone());
                        }
                    }
                }

                // Try to evaluate as a constant expression
                if let Some(expr) = self.build_expression(&child) {
                    // Try to evaluate to a concrete value
                    if let HirExpression::Literal(HirLiteral::Integer(width)) = &expr {
                        return HirType::Ncl(*width as u32);
                    }
                    // Non-constant expression
                    return HirType::NclExpr(Box::new(expr));
                }
            }
        }

        // Check for literal directly in node
        if let Some(lit_token) = node.first_token_of_kind(SyntaxKind::IntLiteral) {
            if let Ok(width) = lit_token.text().parse::<u32>() {
                return HirType::Ncl(width);
            }
        }

        // Default to ncl<32>
        HirType::Ncl(32)
    }

    /// Build bit type with width
    fn build_bit_type(&mut self, node: &SyntaxNode) -> HirType {
        // Look for width specification [N] or <N>
        if let Some(width_node) = node.first_child_of_kind(SyntaxKind::WidthSpec) {
            // Look for expression inside width spec
            for child in width_node.children() {
                // Check if it's a simple identifier that might be a generic parameter
                if child.kind() == SyntaxKind::IdentExpr {
                    if let Some(ident_token) = child.first_token_of_kind(SyntaxKind::Ident) {
                        let name = ident_token.text().to_string();
                        // Check if this is a generic parameter
                        if let Some(SymbolId::GenericParam(param_name)) = self.symbols.lookup(&name)
                        {
                            return HirType::BitParam(param_name.clone());
                        }
                    }
                }

                // Try to build as expression - handles literals, identifiers, binary ops, function calls, etc.
                if let Some(expr) = self.build_expression(&child) {
                    // Check if it's a simple case that can be evaluated immediately
                    match &expr {
                        HirExpression::Literal(HirLiteral::Integer(val)) => {
                            // Concrete value
                            return HirType::Bit(*val as u32);
                        }
                        HirExpression::Variable(_) | HirExpression::Constant(_) => {
                            // Single parameter reference - treat as expression for now
                            return HirType::BitExpr(Box::new(expr));
                        }
                        _ => {
                            // Complex expression (binary op, function call, etc.)
                            return HirType::BitExpr(Box::new(expr));
                        }
                    }
                }
            }
        }
        HirType::Bit(1) // Default to single bit
    }

    /// Build nat type with width
    fn build_nat_type(&mut self, node: &SyntaxNode) -> HirType {
        // Look for width specification [N] or <N>
        if let Some(width_node) = node.first_child_of_kind(SyntaxKind::WidthSpec) {
            // Special case: function call is represented as IdentExpr + CallExpr siblings
            let has_ident = width_node
                .first_child_of_kind(SyntaxKind::IdentExpr)
                .is_some();
            let has_call = width_node
                .first_child_of_kind(SyntaxKind::CallExpr)
                .is_some();

            if has_ident && has_call {
                // This is a function call - combine IdentExpr and CallExpr
                if let Some(func_name) = width_node
                    .first_child_of_kind(SyntaxKind::IdentExpr)
                    .and_then(|n| n.first_token_of_kind(SyntaxKind::Ident))
                    .map(|t| t.text().to_string())
                {
                    if let Some(call_node) = width_node.first_child_of_kind(SyntaxKind::CallExpr) {
                        let mut args = Vec::new();
                        // Collect all children and identify top-level expressions
                        // Skip IdentExpr nodes that are part of larger BinaryExpr
                        let children: Vec<_> = call_node.children().collect();
                        for (idx, arg_child) in children.iter().enumerate() {
                            // Skip IdentExpr if the next node is a BinaryExpr
                            // (it means this ident is part of the binary expr)
                            if arg_child.kind() == SyntaxKind::IdentExpr
                                && idx + 1 < children.len()
                                && children[idx + 1].kind() == SyntaxKind::BinaryExpr
                            {
                                continue; // Skip this - it's part of the next binary expr
                            }

                            if let Some(arg_expr) = self.build_expression(arg_child) {
                                args.push(arg_expr);
                            }
                        }

                        let call_expr = HirExpression::Call(HirCallExpr {
                            function: func_name,
                            type_args: Vec::new(), // TODO Phase 1: Parse from AST
                            named_type_args: IndexMap::new(),
                            args,
                            impl_style: ImplStyle::default(),
                        });
                        return HirType::NatExpr(Box::new(call_expr));
                    }
                }
            }

            // Normal case: try to build each child as an expression
            for child in width_node.children() {
                // Try to build as expression
                if let Some(expr) = self.build_expression(&child) {
                    match &expr {
                        HirExpression::Literal(HirLiteral::Integer(val)) => {
                            return HirType::Nat(*val as u32);
                        }
                        HirExpression::Variable(_) | HirExpression::Constant(_) => {
                            return HirType::NatExpr(Box::new(expr));
                        }
                        _ => {
                            return HirType::NatExpr(Box::new(expr));
                        }
                    }
                }
            }
        }
        HirType::Nat(32) // Default to 32-bit unsigned
    }

    /// Build int type with width
    fn build_int_type(&mut self, node: &SyntaxNode) -> HirType {
        // Look for width specification [N] or <N>
        if let Some(width_node) = node.first_child_of_kind(SyntaxKind::WidthSpec) {
            for child in width_node.children() {
                if let Some(expr) = self.build_expression(&child) {
                    match &expr {
                        HirExpression::Literal(HirLiteral::Integer(val)) => {
                            return HirType::Int(*val as u32);
                        }
                        HirExpression::Variable(_) | HirExpression::Constant(_) => {
                            return HirType::IntExpr(Box::new(expr));
                        }
                        _ => {
                            return HirType::IntExpr(Box::new(expr));
                        }
                    }
                }
            }
        }
        HirType::Int(32) // Default to 32-bit signed
    }

    /// Build logic type with width
    fn build_logic_type(&mut self, node: &SyntaxNode) -> HirType {
        // Look for width specification [N] or <N>
        if let Some(width_node) = node.first_child_of_kind(SyntaxKind::WidthSpec) {
            for child in width_node.children() {
                if let Some(expr) = self.build_expression(&child) {
                    match &expr {
                        HirExpression::Literal(HirLiteral::Integer(val)) => {
                            return HirType::Logic(*val as u32);
                        }
                        HirExpression::Variable(_) | HirExpression::Constant(_) => {
                            return HirType::LogicExpr(Box::new(expr));
                        }
                        _ => {
                            return HirType::LogicExpr(Box::new(expr));
                        }
                    }
                }
            }
        }
        HirType::Logic(1) // Default to single bit logic
    }

    /// Build clock type with optional lifetime domain
    fn build_clock_type(&self, node: &SyntaxNode) -> HirType {
        // Look for lifetime token in the clock type
        if let Some(lifetime_token) = node.first_token_of_kind(SyntaxKind::Lifetime) {
            let lifetime_name = lifetime_token.text().trim_start_matches('\'');
            // Look up the lifetime in the symbol table to get a ClockDomainId
            if let Some(domain_id) = self.symbols.clock_domains.get(lifetime_name) {
                return HirType::Clock(Some(*domain_id));
            } else {
                // Create a new clock domain for this lifetime
                // Note: In a full implementation, this would be handled during
                // generic parameter resolution, but for now we create it dynamically
                let domain_id = ClockDomainId(self.symbols.clock_domains.len() as u32);
                // Note: We can't mutate here, so we'll return None for now
                // This will be properly handled when we add generic parameter support
                return HirType::Clock(None);
            }
        } else if let Some(ident_token) = node.first_token_of_kind(SyntaxKind::Ident) {
            // Old syntax: clock(domain_name) - still supported for compatibility
            let domain_name = ident_token.text();
            if let Some(domain_id) = self.symbols.clock_domains.get(domain_name) {
                return HirType::Clock(Some(*domain_id));
            } else {
                return HirType::Clock(None);
            }
        }

        // No domain specified, return untyped clock
        HirType::Clock(None)
    }

    /// Build reset type from syntax node
    /// Supports: reset, reset(active_high), reset(active_low)
    fn build_reset_type(&self, node: &SyntaxNode) -> HirType {
        // Default polarity is active high
        let mut polarity = HirResetPolarity::ActiveHigh;
        let mut clock_domain = None;

        // Look for polarity specifier in parentheses
        // Syntax: reset(active_high) or reset(active_low)
        if let Some(ident_token) = node.first_token_of_kind(SyntaxKind::Ident) {
            let polarity_str = ident_token.text();
            polarity = match polarity_str {
                "active_low" => HirResetPolarity::ActiveLow,
                "active_high" => HirResetPolarity::ActiveHigh,
                _ => {
                    // Could be a domain name or other parameter
                    // For now, default to active high
                    HirResetPolarity::ActiveHigh
                }
            };
        }

        // Could also look for lifetime for clock domain
        if let Some(lifetime_token) = node.first_token_of_kind(SyntaxKind::Lifetime) {
            let lifetime_name = lifetime_token.text().trim_start_matches('\'');
            if let Some(domain_id) = self.symbols.clock_domains.get(lifetime_name) {
                clock_domain = Some(*domain_id);
            }
        }

        HirType::Reset {
            polarity,
            clock_domain,
        }
    }

    /// Build array type
    fn build_array_type(&mut self, node: &SyntaxNode) -> HirType {
        // Array syntax can be either:
        // 1. Rust-style: [Type; Size] - used by parse_array_type()
        // 2. Postfix style: Type[Size] - created by parse_type() with start_node_at()

        // Collect all children that are types or expressions
        let children: Vec<_> = node.children().collect();

        // For postfix style Type[Size], the structure is:
        // ArrayType
        //   ├─ TypeAnnotation (contains the element type like NatType[8])
        //   └─ LiteralExpr/Expression (the array size)

        // For Rust style [Type; Size], the structure is:
        // ArrayType
        //   ├─ TypeAnnotation/Type (element type)
        //   └─ Expression (array size)

        // Try to find element type and size
        let elem_type = if let Some(first) = children.first() {
            // The first child should be the element type or TypeAnnotation containing it
            Box::new(self.extract_hir_type(first))
        } else {
            Box::new(HirType::Bit(8))
        };

        // Second child (if exists) is the size
        if let Some(size_node) = children.get(1) {
            // Try to parse as literal first
            if let Some(lit) = size_node.first_token_of_kind(SyntaxKind::IntLiteral) {
                let size = lit.text().parse::<u32>().unwrap_or(1);
                return HirType::Array(elem_type, size);
            }

            // Otherwise, it's an expression (IdentExpr, BinaryExpr, CallExpr, etc.)
            if let Some(size_expr) = self.build_expression(size_node) {
                return HirType::ArrayExpr(elem_type, Box::new(size_expr));
            }
        }

        // Fallback: array of size 1
        HirType::Array(elem_type, 1)
    }

    /// Find initial value expression
    fn find_initial_value_expr(&mut self, node: &SyntaxNode) -> Option<HirExpression> {
        // Look for expression after '=' in the node's children_with_tokens
        let mut found_assign = false;
        let mut expr_nodes: Vec<SyntaxNode> = Vec::new();

        // Get signal name for debugging
        let signal_name = self.extract_name(node).unwrap_or_else(|| "?".to_string());

        // Iterate through all children and tokens
        for elem in node.children_with_tokens() {
            if found_assign {
                // We've found the '=' token, collect all expression nodes after it
                if let Some(child_node) = elem.as_node() {
                    // Skip type annotation nodes
                    if child_node.kind() != SyntaxKind::TypeAnnotation {
                        expr_nodes.push(child_node.clone());
                    }
                }
            }
            // Check if this element is the '=' token
            if let Some(token) = elem.as_token() {
                if token.kind() == SyntaxKind::Assign {
                    found_assign = true;
                }
            }
        }

        // Handle sibling expression nodes (e.g., F.total_bits → [IdentExpr("F"), FieldExpr(".total_bits")])
        if expr_nodes.is_empty() {
            return None;
        }

        if expr_nodes.len() == 1 {
            // Single expression node - build normally
            return self.build_expression(&expr_nodes[0]);
        }

        // Multiple nodes - check for a pure field-access chain: IdentExpr
        // followed only by FieldExprs (`F.total_bits`). Anything else after the
        // fields — `a.add(b)` is IdentExpr, FieldExpr, CallExpr — is a method
        // call or a longer chain; reading it as a field chain dropped the call
        // and its arguments (`signal s = a.add(b)` became `a.add`), so those go
        // to the general chained-expression builder, as assignments do.
        if expr_nodes.len() >= 2
            && expr_nodes[0].kind() == SyntaxKind::IdentExpr
            && expr_nodes[1..]
                .iter()
                .all(|n| n.kind() == SyntaxKind::FieldExpr)
        {
            // Build chained field access
            let base = self.build_expression(&expr_nodes[0])?;
            let mut result = base;

            for node in expr_nodes.iter().skip(1) {
                if node.kind() == SyntaxKind::FieldExpr {
                    // Extract field name from FieldExpr
                    let field_name = node
                        .children_with_tokens()
                        .filter_map(|e| e.into_token())
                        .find(|t| {
                            t.kind() == SyntaxKind::Ident
                                || t.kind() == SyntaxKind::IntLiteral
                                || t.kind().is_keyword()
                        })
                        .map(|t| t.text().to_string())?;

                    result = HirExpression::FieldAccess {
                        base: Box::new(result),
                        field: field_name,
                    };
                } else {
                    break;
                }
            }

            return Some(result);
        }

        // BUG #188 FIX: Handle IdentExpr + CallExpr pattern (function calls like clz(x)).
        // Exactly those two nodes: a longer chain (`f(x).field`, `f(x).g(y)`)
        // goes to the general builder below instead of losing its tail.
        if expr_nodes.len() == 2
            && expr_nodes[0].kind() == SyntaxKind::IdentExpr
            && expr_nodes[1].kind() == SyntaxKind::CallExpr
        {
            trace!(
                "[FIND_INIT_VALUE] Signal '{}' using IdentExpr+CallExpr pattern for function call (node text: {:?})",
                signal_name,
                expr_nodes.iter().map(|n| n.text().to_string()).collect::<Vec<_>>()
            );
            // Extract function name from IdentExpr
            let func_name = expr_nodes[0]
                .children_with_tokens()
                .filter_map(|e| e.into_token())
                .find(|t| t.kind() == SyntaxKind::Ident)
                .map(|t| t.text().to_string())?;

            // Extract arguments from CallExpr
            let call_node = &expr_nodes[1];
            let mut args = Vec::new();
            for child in call_node.children() {
                if matches!(
                    child.kind(),
                    SyntaxKind::LiteralExpr
                        | SyntaxKind::IdentExpr
                        | SyntaxKind::BinaryExpr
                        | SyntaxKind::UnaryExpr
                        | SyntaxKind::FieldExpr
                        | SyntaxKind::IndexExpr
                        | SyntaxKind::PathExpr
                        | SyntaxKind::ParenExpr
                        | SyntaxKind::CallExpr
                        | SyntaxKind::CastExpr
                        | SyntaxKind::TernaryExpr
                        | SyntaxKind::ConcatExpr
                        | SyntaxKind::ReplicateExpr
                        | SyntaxKind::SizedCastExpr
                        | SyntaxKind::TupleExpr
                ) {
                    if let Some(arg_expr) = self.build_expression(&child) {
                        args.push(arg_expr);
                    }
                }
            }

            trace!(
                "[FIND_INIT_VALUE] Signal '{}' IdentExpr+CallExpr: built Call expr with func='{}', {} args",
                signal_name,
                func_name,
                args.len()
            );
            return Some(HirExpression::Call(HirCallExpr {
                function: func_name,
                args,
                type_args: Vec::new(),
                named_type_args: IndexMap::new(),
                impl_style: ImplStyle::Auto,
            }));
        }

        // Fallback: build chained expression
        self.build_chained_rhs_expression(&expr_nodes)
    }

    /// Determine assignment type from operator
    fn determine_assignment_type(&self, _node: &SyntaxNode) -> HirAssignmentType {
        // All assignments now use unified `=` with context-based inference
        // Note: NonBlockingAssign (<= for assignment) and BlockingAssign (:=) both removed
        // - Inside on() blocks → NonBlocking (generates <=)
        // - Inside functions → Blocking (immediate evaluation)
        // - At impl level → Combinational (generates assign =)
        self.infer_assignment_type_from_context()
    }

    /// Convert token to binary operator
    fn token_to_binary_op(&self, kind: SyntaxKind) -> Option<HirBinaryOp> {
        match kind {
            SyntaxKind::Plus => Some(HirBinaryOp::Add),
            SyntaxKind::WidenAdd => Some(HirBinaryOp::WidenAdd),
            SyntaxKind::Minus => Some(HirBinaryOp::Sub),
            SyntaxKind::Star => Some(HirBinaryOp::Mul),
            SyntaxKind::Slash => Some(HirBinaryOp::Div),
            SyntaxKind::Percent => Some(HirBinaryOp::Mod),
            SyntaxKind::Amp => Some(HirBinaryOp::And),
            SyntaxKind::Pipe => Some(HirBinaryOp::Or),
            SyntaxKind::Caret => Some(HirBinaryOp::Xor),
            SyntaxKind::Eq => Some(HirBinaryOp::Equal),
            SyntaxKind::Neq => Some(HirBinaryOp::NotEqual),
            SyntaxKind::Lt => Some(HirBinaryOp::Less),
            SyntaxKind::Le => Some(HirBinaryOp::LessEqual),
            SyntaxKind::Gt => Some(HirBinaryOp::Greater),
            SyntaxKind::Ge => Some(HirBinaryOp::GreaterEqual),
            SyntaxKind::AmpAmp => Some(HirBinaryOp::LogicalAnd),
            SyntaxKind::PipePipe => Some(HirBinaryOp::LogicalOr),
            SyntaxKind::Shl => Some(HirBinaryOp::LeftShift),
            SyntaxKind::Shr => Some(HirBinaryOp::RightShift),
            _ => None,
        }
    }

    /// Convert token to unary operator
    fn token_to_unary_op(&self, kind: SyntaxKind) -> Option<HirUnaryOp> {
        match kind {
            SyntaxKind::Bang => Some(HirUnaryOp::Not),
            SyntaxKind::Minus => Some(HirUnaryOp::Negate),
            SyntaxKind::Tilde => Some(HirUnaryOp::BitwiseNot),
            SyntaxKind::Amp => Some(HirUnaryOp::AndReduce),
            SyntaxKind::Pipe => Some(HirUnaryOp::OrReduce),
            SyntaxKind::Caret => Some(HirUnaryOp::XorReduce),
            _ => None,
        }
    }

    /// Build struct type from syntax node
    fn build_struct_type(&mut self, node: &SyntaxNode) -> Option<HirStructType> {
        let name = self.extract_name(node)?;
        let mut fields = Vec::new();

        // Find the field list
        if let Some(field_list) = node.first_child_of_kind(SyntaxKind::StructFieldList) {
            for field_node in field_list.children_of_kind(SyntaxKind::StructField) {
                if let Some(field) = self.build_struct_field(&field_node) {
                    fields.push(field);
                }
            }
        }

        Some(HirStructType {
            name,
            fields,
            packed: false, // TODO: Check for packed attribute
        })
    }

    /// Build type from annotation (for struct/union fields)
    fn build_type_from_annotation(&mut self, node: &SyntaxNode) -> Option<HirType> {
        // Look for TypeAnnotation node
        if let Some(type_node) = node.first_child_of_kind(SyntaxKind::TypeAnnotation) {
            Some(self.extract_hir_type(&type_node))
        } else {
            // Try to extract from the node itself
            Some(self.extract_hir_type(node))
        }
    }

    /// Build struct field from syntax node
    fn build_struct_field(&mut self, node: &SyntaxNode) -> Option<HirStructField> {
        let name = self.extract_name(node)?;
        let field_type = self.build_type_from_annotation(node)?;

        Some(HirStructField { name, field_type })
    }

    /// Build enum type from syntax node
    /// Supports: enum Name { variants } or enum Name: BaseType { variants }
    fn build_enum_type(&mut self, node: &SyntaxNode) -> Option<HirEnumType> {
        let name = self.extract_name(node)?;
        let mut variants = Vec::new();

        // Find the variant list
        if let Some(variant_list) = node.first_child_of_kind(SyntaxKind::EnumVariantList) {
            for variant_node in variant_list.children_of_kind(SyntaxKind::EnumVariant) {
                if let Some(variant) = self.build_enum_variant(&variant_node) {
                    variants.push(variant);
                }
            }
        }

        // Extract base type from type annotation (e.g., `: bit[6]`)
        // If no type annotation, default to nat[32]
        // Note: The parser wraps types in TypeAnnotation, so we must check for that too
        let base_type = node
            .children()
            .find(|n| {
                matches!(
                    n.kind(),
                    SyntaxKind::TypeAnnotation
                        | SyntaxKind::BitType
                        | SyntaxKind::NatType
                        | SyntaxKind::IntType
                        | SyntaxKind::LogicType
                        | SyntaxKind::TypeExpr
                        | SyntaxKind::IdentType
                        | SyntaxKind::CustomType
                )
            })
            .map(|type_node| self.extract_hir_type(&type_node))
            .unwrap_or(HirType::Nat(32));

        Some(HirEnumType {
            name,
            variants,
            base_type: Box::new(base_type),
        })
    }

    /// Build enum variant from syntax node
    fn build_enum_variant(&mut self, node: &SyntaxNode) -> Option<HirEnumVariant> {
        let name = self.extract_name(node)?;

        // Check for explicit discriminant value (e.g., Idle = 0)
        let value = node
            .children()
            .find(|n| {
                matches!(
                    n.kind(),
                    SyntaxKind::LiteralExpr
                        | SyntaxKind::BinaryExpr
                        | SyntaxKind::IdentExpr
                        | SyntaxKind::UnaryExpr
                )
            })
            .and_then(|n| self.build_expression(&n));

        // Check for associated data types (tuple variant syntax)
        // Look for TypeAnnotation nodes between LParen and RParen
        // BUG #184 FIX: Use extract_hir_type for proper type resolution
        // Note: LParen is a TOKEN, not a node, so use children_with_tokens()
        let associated_data = if node
            .children_with_tokens()
            .any(|n| n.kind() == SyntaxKind::LParen)
        {
            let types: Vec<HirType> = node
                .children()
                .filter(|n| n.kind() == SyntaxKind::TypeAnnotation)
                .map(|type_node| self.extract_hir_type(&type_node))
                .collect();

            if types.is_empty() {
                None
            } else {
                Some(types)
            }
        } else {
            None
        };

        Some(HirEnumVariant {
            name,
            value,
            associated_data,
        })
    }

    /// Build union type from syntax node
    fn build_union_type(&mut self, node: &SyntaxNode) -> Option<HirUnionType> {
        let name = self.extract_name(node)?;
        let mut fields = Vec::new();

        // Find the field list
        if let Some(field_list) = node.first_child_of_kind(SyntaxKind::UnionFieldList) {
            for field_node in field_list.children_of_kind(SyntaxKind::UnionField) {
                // Union fields are the same as struct fields
                if let Some(field) = self.build_struct_field(&field_node) {
                    fields.push(field);
                }
            }
        }

        Some(HirUnionType {
            name,
            fields,
            packed: false, // TODO: Check for packed attribute
        })
    }

    /// Build inline struct type from syntax node
    /// Inline struct: `struct { x: bit[32], y: bit[32] }`
    fn build_inline_struct_type(&mut self, node: &SyntaxNode) -> HirType {
        let mut fields = Vec::new();

        // Find the field list (directly under this node, since it's inline)
        if let Some(field_list) = node.first_child_of_kind(SyntaxKind::StructFieldList) {
            for field_node in field_list.children_of_kind(SyntaxKind::StructField) {
                if let Some(field) = self.build_struct_field(&field_node) {
                    fields.push(field);
                }
            }
        }

        // Generate an anonymous name for the inline struct
        let name = format!("__inline_struct_{}", self.next_entity_id);

        HirType::Struct(HirStructType {
            name,
            fields,
            packed: false,
        })
    }

    /// Build inline enum type from syntax node
    /// Inline enum: `enum { Idle, Active, Done }`
    fn build_inline_enum_type(&mut self, node: &SyntaxNode) -> HirType {
        let mut variants = Vec::new();

        // Find the variant list
        if let Some(variant_list) = node.first_child_of_kind(SyntaxKind::EnumVariantList) {
            for variant_node in variant_list.children_of_kind(SyntaxKind::EnumVariant) {
                if let Some(variant) = self.build_enum_variant(&variant_node) {
                    variants.push(variant);
                }
            }
        }

        // Generate an anonymous name for the inline enum
        let name = format!("__inline_enum_{}", self.next_entity_id);

        // Default base type is nat[32]
        let base_type = Box::new(HirType::Nat(32));

        HirType::Enum(Box::new(HirEnumType {
            name,
            variants,
            base_type,
        }))
    }

    /// Build inline union type from syntax node
    /// Inline union: `union { x: bit[32], y: float32 }`
    fn build_inline_union_type(&mut self, node: &SyntaxNode) -> HirType {
        let mut fields = Vec::new();

        // Find the field list
        if let Some(field_list) = node.first_child_of_kind(SyntaxKind::UnionFieldList) {
            for field_node in field_list.children_of_kind(SyntaxKind::UnionField) {
                if let Some(field) = self.build_struct_field(&field_node) {
                    fields.push(field);
                }
            }
        }

        // Generate an anonymous name for the inline union
        let name = format!("__inline_union_{}", self.next_entity_id);

        HirType::Union(HirUnionType {
            name,
            fields,
            packed: false,
        })
    }

    // ID generation methods
    fn next_entity_id(&mut self) -> EntityId {
        let id = EntityId(self.next_entity_id);
        self.next_entity_id += 1;
        id
    }

    fn next_port_id(&mut self) -> PortId {
        let id = PortId(self.next_port_id);
        self.next_port_id += 1;
        id
    }

    fn next_signal_id(&mut self) -> SignalId {
        let id = SignalId(self.next_signal_id);
        self.next_signal_id += 1;
        id
    }

    fn next_variable_id(&mut self) -> VariableId {
        let id = VariableId(self.next_variable_id);
        self.next_variable_id += 1;
        id
    }

    /// BUG #179 FIX: Generate a unique constant ID based on qualified name hash
    /// This prevents ID collisions between constants in different modules/entities
    /// that would otherwise get sequential IDs like 0, 1, 2 which collide.
    fn next_constant_id(&mut self, constant_name: &str) -> ConstantId {
        // Build qualified name: "EntityName::constant_name" or "global::constant_name"
        let qualified_name = match &self.current_impl_entity_name {
            Some(entity) => format!("{}::{}", entity, constant_name),
            None => format!("global::{}", constant_name),
        };
        constant_id_for(&qualified_name)
    }

    fn next_function_id(&mut self) -> FunctionId {
        let id = FunctionId(self.next_function_id);
        self.next_function_id += 1;
        id
    }

    fn next_block_id(&mut self) -> BlockId {
        let id = BlockId(self.next_block_id);
        self.next_block_id += 1;
        id
    }

    fn next_assignment_id(&mut self) -> AssignmentId {
        let id = AssignmentId(self.next_assignment_id);
        self.next_assignment_id += 1;
        id
    }

    fn next_protocol_id(&mut self) -> ProtocolId {
        let id = ProtocolId(self.next_protocol_id);
        self.next_protocol_id += 1;
        id
    }

    fn next_intent_id(&mut self) -> IntentId {
        let id = IntentId(self.next_intent_id);
        self.next_intent_id += 1;
        id
    }

    fn next_requirement_id(&mut self) -> RequirementId {
        let id = RequirementId(self.next_requirement_id);
        self.next_requirement_id += 1;
        id
    }

    pub(super) fn next_assertion_id(&mut self) -> AssertionId {
        let id = AssertionId(self.next_assertion_id);
        self.next_assertion_id += 1;
        id
    }

    pub(super) fn next_cover_id(&mut self) -> CoverId {
        let id = CoverId(self.next_cover_id);
        self.next_cover_id += 1;
        id
    }

    fn next_import_id(&mut self) -> ImportId {
        let id = ImportId(self.next_import_id);
        self.next_import_id += 1;
        id
    }

    fn next_for_loop_id(&mut self) -> ForLoopId {
        let id = ForLoopId(self.next_for_loop_id);
        self.next_for_loop_id += 1;
        id
    }
}

impl SymbolTable {
    fn new() -> Self {
        Self {
            entities: IndexMap::new(),
            ports: IndexMap::new(),
            signals: IndexMap::new(),
            variables: IndexMap::new(),
            constants: IndexMap::new(),
            clock_domains: IndexMap::new(),
            clock_domain_frequencies: IndexMap::new(),
            clock_domain_relations: IndexMap::new(),
            entity_lifetimes: Vec::new(),
            power_domains: IndexMap::new(),
            user_types: IndexMap::new(),
            variable_types: IndexMap::new(),
            signal_types: IndexMap::new(),          // BUG FIX #5
            port_types: IndexMap::new(),            // BUG FIX #5
            function_return_types: IndexMap::new(), // BUG FIX #67
            generic_param_types: IndexMap::new(),   // BUG FIX #166
            type_alias_targets: IndexMap::new(),    // BUG FIX #117
            scopes: vec![IndexMap::new()],          // Start with global scope
        }
    }

    fn enter_scope(&mut self) {
        self.scopes.push(IndexMap::new());
    }

    fn exit_scope(&mut self) {
        if self.scopes.len() > 1 {
            self.scopes.pop();
        }
    }

    fn add_to_scope(&mut self, name: &str, id: SymbolId) {
        if let Some(scope) = self.scopes.last_mut() {
            scope.insert(name.to_string(), id);
        }
    }

    fn lookup(&self, name: &str) -> Option<&SymbolId> {
        // Search from innermost to outermost scope
        for scope in self.scopes.iter().rev() {
            if let Some(id) = scope.get(name) {
                return Some(id);
            }
        }
        None
    }
}

/// Parse binary literal
/// The ID of the constant with the qualified name `qualified_name`
/// (`"Entity::NAME"`, or `"global::NAME"` for one outside any entity).
/// The ID is a hash of that name, so constants of different modules and
/// entities never share one
pub(crate) fn constant_id_for(qualified_name: &str) -> ConstantId {
    use std::collections::hash_map::DefaultHasher;
    use std::hash::{Hash, Hasher};

    let mut hasher = DefaultHasher::new();
    qualified_name.hash(&mut hasher);
    ConstantId(hasher.finish() as u32)
}

fn parse_bin_literal(text: &str) -> u64 {
    let without_prefix = text.strip_prefix("0b").unwrap_or(text);
    u64::from_str_radix(without_prefix, 2).unwrap_or(0)
}

/// Parse hex literal
fn parse_hex_literal(text: &str) -> u64 {
    let without_prefix = text.strip_prefix("0x").unwrap_or(text);
    u64::from_str_radix(without_prefix, 16).unwrap_or(0)
}

impl HirBuilderContext {
    /// Build trait definition
    fn build_trait_def(&mut self, node: &SyntaxNode) -> Option<HirTraitDefinition> {
        let name = self.extract_name(node)?;

        // Parse generic parameters
        let generics =
            if let Some(generic_list) = node.first_child_of_kind(SyntaxKind::GenericParamList) {
                self.parse_generic_params(&generic_list)
            } else {
                Vec::new()
            };

        // Parse trait items
        let mut methods = Vec::new();
        let mut associated_types = Vec::new();
        let mut associated_constants = Vec::new();

        if let Some(trait_items) = node.first_child_of_kind(SyntaxKind::TraitItemList) {
            for item in trait_items.children() {
                match item.kind() {
                    SyntaxKind::TraitMethod => {
                        if let Some(method) = self.build_trait_method(&item) {
                            methods.push(method);
                        }
                    }
                    SyntaxKind::TraitType => {
                        if let Some(assoc_type) = self.build_trait_associated_type(&item) {
                            associated_types.push(assoc_type);
                        }
                    }
                    SyntaxKind::TraitConst => {
                        if let Some(assoc_const) = self.build_trait_associated_const(&item) {
                            associated_constants.push(assoc_const);
                        }
                    }
                    _ => {}
                }
            }
        }

        Some(HirTraitDefinition {
            name,
            generics,
            methods,
            associated_types,
            associated_constants,
        })
    }

    /// Build trait implementation
    fn build_trait_impl(&mut self, node: &SyntaxNode) -> Option<HirTraitImplementation> {
        // Extract generic parameters from impl<...> if present
        let impl_generics =
            if let Some(generic_list) = node.first_child_of_kind(SyntaxKind::GenericParamList) {
                self.parse_generic_params(&generic_list)
            } else {
                Vec::new()
            };

        // Push impl generics into scope so the target type can reference them
        // e.g., `impl<const N: usize> Mul for bit<N>` — N must be in scope for bit<N>
        if !impl_generics.is_empty() {
            self.symbols.enter_scope();
            for generic in &impl_generics {
                self.symbols
                    .add_to_scope(&generic.name, SymbolId::GenericParam(generic.name.clone()));
            }
        }

        // Extract trait name from first identifier
        let ident_tokens: Vec<_> = node
            .children_with_tokens()
            .filter_map(|element| element.into_token())
            .filter(|token| token.kind() == SyntaxKind::Ident)
            .collect();

        if ident_tokens.is_empty() {
            if !impl_generics.is_empty() {
                self.symbols.exit_scope();
            }
            return None;
        }

        // First ident token is the trait name, but skip any that are generic param names
        let trait_name = ident_tokens
            .iter()
            .find(|t| !impl_generics.iter().any(|g| g.name == t.text()))
            .map(|t| t.text().to_string())
            .unwrap_or_else(|| ident_tokens[0].text().to_string());

        // Find the target type (comes after 'for' keyword, now as TypeAnnotation)
        let target = if let Some(type_node) = node.first_child_of_kind(SyntaxKind::TypeAnnotation) {
            // Parse as type (e.g., nat[32], bit[8], fp32, CustomType<T>)
            // With impl generics in scope, `bit<N>` resolves N as a GenericParam
            let target_type = self.extract_hir_type(&type_node);
            TraitImplTarget::Type(target_type)
        } else if ident_tokens.len() >= 2 {
            // Old format: try parsing as entity name for backward compatibility
            let target_name = self.entity_name_in_design(ident_tokens[1].text().to_string());
            {
                let entity_id = self.symbols.entities.get(&target_name)?;
                TraitImplTarget::Entity(*entity_id)
            }
        } else {
            return None;
        };

        // Parse implementation items
        let mut method_implementations = Vec::new();
        let mut type_implementations = Vec::new();
        let mut const_implementations = Vec::new();

        if let Some(trait_items) = node.first_child_of_kind(SyntaxKind::TraitItemList) {
            for item in trait_items.children() {
                match item.kind() {
                    SyntaxKind::TraitMethod => {
                        if let Some(method_impl) = self.build_trait_method_impl(&item) {
                            method_implementations.push(method_impl);
                        }
                    }
                    SyntaxKind::TraitType => {
                        if let Some(type_impl) = self.build_trait_type_impl(&item) {
                            type_implementations.push(type_impl);
                        }
                    }
                    SyntaxKind::TraitConst => {
                        if let Some(const_impl) = self.build_trait_const_impl(&item) {
                            const_implementations.push(const_impl);
                        }
                    }
                    _ => {}
                }
            }
        }

        // Pop the impl generics scope
        if !impl_generics.is_empty() {
            self.symbols.exit_scope();
        }

        Some(HirTraitImplementation {
            trait_name,
            target,
            generics: impl_generics,
            method_implementations,
            type_implementations,
            const_implementations,
        })
    }

    /// Parse generic parameters from list
    fn parse_generic_params(&mut self, node: &SyntaxNode) -> Vec<HirGeneric> {
        let mut generics = Vec::new();
        self.symbols.entity_lifetimes.clear();

        for param_node in node.children_of_kind(SyntaxKind::GenericParam) {
            if let Some(generic) = self.build_generic_param(&param_node) {
                generics.push(generic);
            }
        }

        generics
    }

    /// The bound of a clock-domain lifetime in a generic parameter: its
    /// frequency (`'clk: 100MHz`), or the clock it is made from
    /// (`'slow: 'fast / 2`). `Ok(None)` when the lifetime has no bound.
    fn parse_clock_bound(&self, node: &SyntaxNode) -> Result<Option<ClockBound>, String> {
        let tokens: Vec<_> = node
            .children_with_tokens()
            .filter_map(|elem| elem.into_token())
            .filter(|t| !t.kind().is_trivia())
            .collect();
        let Some(colon) = tokens.iter().position(|t| t.kind() == SyntaxKind::Colon) else {
            return Ok(None);
        };
        let Some(first) = tokens.get(colon + 1) else {
            return Ok(None);
        };

        if first.kind() == SyntaxKind::Lifetime {
            let source = first.text().trim_start_matches('\'').to_string();
            let (mut multiply, mut divide) = (1u32, 1u32);
            if let Some(operator) = tokens.get(colon + 2) {
                let factor: u32 = tokens
                    .get(colon + 3)
                    .and_then(|t| t.text().replace('_', "").parse().ok())
                    .filter(|factor| *factor > 0)
                    .ok_or_else(|| {
                        format!(
                            "a clock made from '{source} needs a whole ratio of at least 1 \
                             after `{}`",
                            operator.text()
                        )
                    })?;
                match operator.kind() {
                    SyntaxKind::Slash => divide = factor,
                    SyntaxKind::Star => multiply = factor,
                    _ => {
                        return Err(format!(
                            "a clock is made from '{source} by `/ N` or `* N`, not `{}`",
                            operator.text()
                        ))
                    }
                }
            }
            return Ok(Some(ClockBound::Derived(ClockRelation {
                source,
                multiply,
                divide,
            })));
        }

        let number: f64 = match first.kind() {
            SyntaxKind::IntLiteral | SyntaxKind::FloatLiteral => first
                .text()
                .replace('_', "")
                .parse()
                .map_err(|_| format!("`{}` is not a clock frequency", first.text()))?,
            _ => return Ok(None),
        };
        // A number with no unit is in hertz
        let unit = tokens
            .get(colon + 2)
            .filter(|t| t.kind() == SyntaxKind::Ident)
            .map(|t| t.text().to_lowercase());
        let scale = match unit.as_deref() {
            Some("ghz") => 1e9,
            Some("mhz") => 1e6,
            Some("khz") => 1e3,
            Some("hz") | None => 1.0,
            Some(other) => {
                return Err(format!(
                    "`{other}` is not a unit of clock frequency: use Hz, kHz, MHz or GHz"
                ))
            }
        };
        let hertz = (number * scale).round();
        if !(hertz >= 1.0 && hertz <= u64::MAX as f64) {
            return Err("a clock frequency must be at least 1 Hz".to_string());
        }
        Ok(Some(ClockBound::Frequency(hertz as u64)))
    }

    /// Build generic parameter
    fn build_generic_param(&mut self, node: &SyntaxNode) -> Option<HirGeneric> {
        // Check if it's a lifetime parameter ('core, 'aon, etc.)
        // Entity-level lifetimes are power domains; clock domains come from clock<'clk> types
        // UNLESS a frequency bound is present ('clk: 100MHz), which makes it a clock domain
        if let Some(lifetime_token) = node.first_token_of_kind(SyntaxKind::Lifetime) {
            // Strip the leading apostrophe from the lifetime name
            let name = lifetime_token.text().trim_start_matches('\'').to_string();

            // A bound makes the lifetime a clock domain: its frequency
            // ('clk: 100MHz) or the clock it is made from ('slow: 'fast / 2)
            let bound = match self.parse_clock_bound(node) {
                Ok(bound) => bound,
                Err(message) => {
                    self.errors.push(HirError {
                        message,
                        span: self.make_span(node),
                    });
                    None
                }
            };
            let declared_before = self.symbols.entity_lifetimes.clone();
            self.symbols.entity_lifetimes.push(name.clone());
            if let Some(bound) = bound {
                match bound {
                    ClockBound::Frequency(hertz) => {
                        self.symbols
                            .clock_domain_frequencies
                            .insert(name.clone(), hertz);
                    }
                    ClockBound::Derived(relation) => {
                        if relation.source == name {
                            self.errors.push(HirError {
                                message: format!("clock '{name} cannot be made from itself"),
                                span: self.make_span(node),
                            });
                        } else if !declared_before.contains(&relation.source) {
                            self.errors.push(HirError {
                                message: format!(
                                    "clock '{name} is made from '{}, which is not a clock \
                                     domain declared before it",
                                    relation.source
                                ),
                                span: self.make_span(node),
                            });
                        } else {
                            let source_hz = self
                                .symbols
                                .clock_domain_frequencies
                                .get(&relation.source)
                                .copied();
                            if let Some(source_hz) = source_hz {
                                let hertz = source_hz as f64 * relation.multiply as f64
                                    / relation.divide as f64;
                                self.symbols
                                    .clock_domain_frequencies
                                    .insert(name.clone(), hertz.round().max(1.0) as u64);
                            }
                            self.symbols
                                .clock_domain_relations
                                .insert(name.clone(), relation);
                        }
                    }
                }
                if !self.symbols.clock_domains.contains_key(&name) {
                    let domain_id = ClockDomainId(self.symbols.clock_domains.len() as u32);
                    self.symbols.clock_domains.insert(name.clone(), domain_id);
                }

                return Some(HirGeneric {
                    name,
                    param_type: HirGenericType::ClockDomain,
                    default_value: None,
                });
            }

            // Check for (default) marker after the lifetime
            // Syntax: 'core (default) or 'core(default) — marks a POWER
            // domain generic explicitly.
            let is_default = node
                .children_with_tokens()
                .filter_map(|elem| elem.into_token())
                .any(|t| t.kind() == SyntaxKind::Ident && t.text() == "default");

            if is_default {
                return Some(HirGeneric {
                    name,
                    param_type: HirGenericType::PowerDomain { is_default },
                    default_value: None,
                });
            }

            // TRIAGE #13: a bare entity lifetime (`entity Sync<'src, 'dst>`)
            // is a CLOCK domain per the language spec — it previously became
            // a POWER domain, so every impl signal inherited a bogus
            // (* power_domain = "src" *) UPF attribute (and read-domain
            // signals were tagged with the write domain).
            if !self.symbols.clock_domains.contains_key(&name) {
                let domain_id = ClockDomainId(self.symbols.clock_domains.len() as u32);
                self.symbols.clock_domains.insert(name.clone(), domain_id);
            }
            Some(HirGeneric {
                name,
                param_type: HirGenericType::ClockDomain,
                default_value: None,
            })
        }
        // Legacy support for apostrophe + ident
        else if node.first_token_of_kind(SyntaxKind::Apostrophe).is_some() {
            let name = node
                .children_with_tokens()
                .filter_map(|elem| elem.into_token())
                .find(|t| t.kind() == SyntaxKind::Ident)
                .map(|t| t.text().to_string())?;

            // TRIAGE #13: same as above — bare lifetimes are clock domains.
            if !self.symbols.clock_domains.contains_key(&name) {
                let domain_id = ClockDomainId(self.symbols.clock_domains.len() as u32);
                self.symbols.clock_domains.insert(name.clone(), domain_id);
            }
            Some(HirGeneric {
                name,
                param_type: HirGenericType::ClockDomain,
                default_value: None,
            })
        }
        // Check if it's an intent parameter (intent I: Intent)
        else if node.first_token_of_kind(SyntaxKind::IntentKw).is_some() {
            // intent I: Intent style parameter
            let name = node
                .children_with_tokens()
                .filter_map(|elem| elem.into_token())
                .find(|t| t.kind() == SyntaxKind::Ident)
                .map(|t| t.text().to_string())?;

            // Extract default value if present (`intent I: Intent = DEFAULT_INTENT`,
            // `= Intent::default()`). Not only literals: the stdlib's defaults are
            // named constants, and dropping them made `FpSqrt<IEEE754_32>` look
            // like it was missing an argument.
            let default_value = node
                .children()
                .nth(1)
                .and_then(|child| self.build_expression(&child));

            Some(HirGeneric {
                name,
                param_type: HirGenericType::Intent,
                default_value,
            })
        }
        // Check if it's a const parameter
        else if node.first_token_of_kind(SyntaxKind::ConstKw).is_some() {
            // const N: nat[32] style parameter
            let name = node
                .children_with_tokens()
                .filter_map(|elem| elem.into_token())
                .find(|t| t.kind() == SyntaxKind::Ident)
                .map(|t| t.text().to_string())?;

            let param_type = self.extract_hir_type(node);

            // BUG #232 FIX: Extract default value if present (e.g., const WIDTH: nat = 8)
            // Previously, this only handled LiteralExpr, but default values can be
            // identifiers (like PWM_PERIOD_100K) or other expressions.
            // Use find_initial_value_expr which handles all expression types.
            let default_value = self.find_initial_value_expr(node);

            Some(HirGeneric {
                name,
                param_type: HirGenericType::Const(param_type),
                default_value,
            })
        } else {
            // Could be a type parameter (T, T: Trait1 + Trait2) or const parameter (WIDTH: nat = 8)
            let name = node
                .first_token_of_kind(SyntaxKind::Ident)
                .map(|t| t.text().to_string())?;

            // BUG #241 FIX: Check if this has a type annotation (e.g., WIDTH: nat[32] = 8).
            // Parameters with type annotations like nat[32], int[16], bit[N] are const parameters,
            // even without the explicit `const` keyword. Type parameters (T, T: Trait) don't have
            // concrete type annotations.
            let has_type_annotation = node
                .first_child_of_kind(SyntaxKind::TypeAnnotation)
                .is_some();

            // Also check for primitive types that indicate const parameters
            let looks_like_const_type = node.children_with_tokens().any(|elem| {
                if let Some(token) = elem.as_token() {
                    // Common const parameter type keywords
                    matches!(
                        token.text(),
                        "nat"
                            | "int"
                            | "bit"
                            | "bool"
                            | "u8"
                            | "u16"
                            | "u32"
                            | "u64"
                            | "i8"
                            | "i16"
                            | "i32"
                            | "i64"
                    )
                } else {
                    false
                }
            });

            if has_type_annotation || looks_like_const_type {
                // This is a const parameter without explicit `const` keyword
                let param_type = self.extract_hir_type(node);
                let default_value = self.find_initial_value_expr(node);

                Some(HirGeneric {
                    name,
                    param_type: HirGenericType::Const(param_type),
                    default_value,
                })
            } else {
                // Check if this is a type parameter with trait bounds
                // Look for TraitBoundList node which indicates trait bounds (T: FloatingPoint)
                let param_type = if let Some(trait_bound_list) =
                    node.first_child_of_kind(SyntaxKind::TraitBoundList)
                {
                    // Extract trait names from TraitBoundList
                    let mut trait_bounds = Vec::new();

                    for trait_bound in trait_bound_list.children_of_kind(SyntaxKind::TraitBound) {
                        if let Some(trait_name) = trait_bound.first_token_of_kind(SyntaxKind::Ident)
                        {
                            trait_bounds.push(trait_name.text().to_string());
                        }
                    }

                    if !trait_bounds.is_empty() {
                        HirGenericType::TypeWithBounds(trait_bounds)
                    } else {
                        HirGenericType::Type
                    }
                } else {
                    // No trait bounds, just a plain type parameter
                    HirGenericType::Type
                };

                // Check for default value (= expression after type)
                let default_value = self.find_initial_value_expr(node);

                Some(HirGeneric {
                    name,
                    param_type,
                    default_value,
                })
            }
        }
    }

    /// Build trait method
    fn build_trait_method(&mut self, node: &SyntaxNode) -> Option<HirTraitMethod> {
        let name = self.extract_name(node)?;

        // Parse parameters
        let parameters = self.parse_method_parameters(node);

        // Parse return type
        let return_type = if node.first_token_of_kind(SyntaxKind::Arrow).is_some() {
            Some(self.extract_hir_type(node))
        } else {
            None
        };

        // Check if it has a default implementation
        let default_implementation = node
            .first_child_of_kind(SyntaxKind::BlockStmt)
            .map(|block| self.build_statements(&block));

        Some(HirTraitMethod {
            name,
            parameters,
            return_type,
            default_implementation,
        })
    }

    /// Parse method parameters
    fn parse_method_parameters(&mut self, node: &SyntaxNode) -> Vec<HirParameter> {
        let mut parameters = Vec::new();

        // Look for ParameterList node first, then iterate its Parameter children
        // This matches how function parameters are parsed (see build_function_definition)
        if let Some(param_list) = node.first_child_of_kind(SyntaxKind::ParameterList) {
            for param_node in param_list.children_of_kind(SyntaxKind::Parameter) {
                if let Some(param) = self.build_parameter(&param_node) {
                    parameters.push(param);
                }
            }
        }

        parameters
    }

    /// Build a single parameter from AST
    fn build_parameter(&mut self, node: &SyntaxNode) -> Option<HirParameter> {
        // Check for 'self' parameter first (special case - uses SelfKw, not Ident)
        if let Some(self_token) = node.first_token_of_kind(SyntaxKind::SelfKw) {
            let name = self_token.text().to_string(); // "self"

            // Extract type if present (e.g., self: Self or self: &Self)
            let mut param_type = self.extract_hir_type(node);

            // If no type annotation, default to Self
            // extract_hir_type returns Bit(8) as default when no type is found
            if matches!(param_type, HirType::Bit(8)) {
                param_type = HirType::Custom("Self".to_string());
            }

            return Some(HirParameter {
                name,
                param_type,
                default_value: None,
            });
        }

        // Extract regular parameter name
        let name = self.extract_name(node)?;

        // Extract parameter type
        let param_type = self.extract_hir_type(node);

        // Look for default value (rare in trait methods but possible in implementations)
        let default_value = None; // Default values are not typically supported in parameters

        Some(HirParameter {
            name,
            param_type,
            default_value,
        })
    }

    /// Build trait associated type
    fn build_trait_associated_type(&mut self, node: &SyntaxNode) -> Option<HirTraitAssociatedType> {
        let name = self.extract_name(node)?;

        // Parse bounds and default type
        let bounds = self.extract_trait_bounds(node);
        let default_type = self.extract_default_type(node);

        Some(HirTraitAssociatedType {
            name,
            bounds,
            default_type,
        })
    }

    /// Extract trait bounds from a node
    fn extract_trait_bounds(&mut self, node: &SyntaxNode) -> Vec<String> {
        let mut bounds = Vec::new();

        // Look for TraitBoundList child
        for child in node.children() {
            if child.kind() == SyntaxKind::TraitBoundList {
                // Iterate through TraitBound children
                for bound_node in child.children() {
                    if bound_node.kind() == SyntaxKind::TraitBound {
                        // Extract the trait name from the bound
                        for token in bound_node.children_with_tokens() {
                            if let Some(ident_token) = token.as_token() {
                                if ident_token.kind() == SyntaxKind::Ident {
                                    bounds.push(ident_token.text().to_string());
                                    break; // Only take the first identifier (trait name)
                                }
                            }
                        }
                    }
                }
            }
        }

        bounds
    }

    /// Extract default type from associated type declaration
    fn extract_default_type(&mut self, node: &SyntaxNode) -> Option<HirType> {
        // Look for an assignment followed by a type
        let mut found_assign = false;
        for child in node.children_with_tokens() {
            if let Some(token) = child.as_token() {
                if token.kind() == SyntaxKind::Assign {
                    found_assign = true;
                }
            } else if let Some(node) = child.as_node() {
                if found_assign && node.kind() == SyntaxKind::TypeAnnotation {
                    return Some(self.extract_hir_type(node));
                }
            }
        }
        None
    }

    /// Build trait associated constant
    fn build_trait_associated_const(
        &mut self,
        node: &SyntaxNode,
    ) -> Option<HirTraitAssociatedConst> {
        let name = self.extract_name(node)?;
        let const_type = self.extract_hir_type(node);

        // Parse default value if present
        let default_value = self.find_initial_value_expr(node);

        Some(HirTraitAssociatedConst {
            name,
            const_type,
            default_value,
        })
    }

    /// Build trait method implementation
    fn build_trait_method_impl(&mut self, node: &SyntaxNode) -> Option<HirTraitMethodImpl> {
        let name = self.extract_name(node)?;

        // Build parameters (like build_function does)
        let mut params = Vec::new();
        if let Some(param_list) = node.first_child_of_kind(SyntaxKind::ParameterList) {
            for param_node in param_list.children_of_kind(SyntaxKind::Parameter) {
                if let Some(param) = self.build_parameter(&param_node) {
                    params.push(param);
                }
            }
        }

        // CRITICAL: Push a new scope for method parameters to avoid collisions
        // with port names from entity contexts (like FpAdd's 'a' and 'b' ports)
        self.symbols.enter_scope();

        // Register method parameters in the local scope
        // This ensures parameter references in the body are resolved as GenericParams,
        // not as Port references from other entity contexts
        for param in &params {
            trace!(
                "[TRAIT_METHOD_IMPL] Registering parameter '{}' in scope as GenericParam",
                param.name
            );
            self.symbols
                .add_to_scope(&param.name, SymbolId::GenericParam(param.name.clone()));
        }

        // Build method body with parameters in scope
        let body = if let Some(block) = node.first_child_of_kind(SyntaxKind::BlockStmt) {
            self.build_statements(&block)
        } else {
            Vec::new()
        };

        // Pop the method parameter scope
        self.symbols.exit_scope();

        Some(HirTraitMethodImpl { name, body })
    }

    /// Build trait type implementation
    fn build_trait_type_impl(&mut self, node: &SyntaxNode) -> Option<HirTraitTypeImpl> {
        let name = self.extract_name(node)?;
        let implementation = self.extract_hir_type(node);

        Some(HirTraitTypeImpl {
            name,
            implementation,
        })
    }

    /// Build trait const implementation
    fn build_trait_const_impl(&mut self, node: &SyntaxNode) -> Option<HirTraitConstImpl> {
        let name = self.extract_name(node)?;
        let value = self.find_initial_value_expr(node)?;

        Some(HirTraitConstImpl { name, value })
    }

    /// Infer clock domains for signals based on event block assignments
    fn infer_clock_domains(&mut self, implementation: &mut HirImplementation) {
        // Create a map to track which signals are assigned in which clock domains
        let mut signal_domains: IndexMap<SignalId, ClockDomainId> = IndexMap::new();

        // Go through each event block and track assignments
        for event_block in &implementation.event_blocks {
            // Determine the clock domain for this event block based on its triggers
            if let Some(clock_domain) = self.get_event_block_clock_domain(event_block) {
                // Collect all signals assigned in this event block
                let assigned_signals = self.collect_assigned_signals(&event_block.statements);

                // Associate these signals with this clock domain
                for signal_id in assigned_signals {
                    signal_domains.insert(signal_id, clock_domain);
                }
            }
        }

        // Update signal clock domains
        for signal in &mut implementation.signals {
            if let Some(domain_id) = signal_domains.get(&signal.id) {
                signal.clock_domain = Some(*domain_id);
            }
        }
    }

    /// Get the clock domain for an event block based on its triggers
    fn get_event_block_clock_domain(&self, event_block: &HirEventBlock) -> Option<ClockDomainId> {
        // For now, create a simple mapping - each unique clock signal gets its own domain
        // In a more sophisticated implementation, this would use the generic parameters
        for trigger in &event_block.triggers {
            match &trigger.signal {
                HirEventSignal::Port(port_id) => {
                    // For clock ports, create/reuse a clock domain
                    // This is a simplified approach - in reality we'd look up the port type
                    return Some(ClockDomainId(port_id.0));
                }
                HirEventSignal::Signal(_) => {
                    // For signal triggers, would need more complex analysis
                    continue;
                }
            }
        }
        None
    }

    /// Collect all signals that are assigned to in a list of statements
    #[allow(clippy::only_used_in_recursion)]
    fn collect_assigned_signals(&self, statements: &[HirStatement]) -> Vec<SignalId> {
        let mut signals = Vec::new();

        for statement in statements {
            match statement {
                HirStatement::Assignment(assignment) => {
                    if let HirLValue::Signal(signal_id) = &assignment.lhs {
                        signals.push(*signal_id);
                    }
                }
                HirStatement::If(if_stmt) => {
                    // Recursively collect from if/else branches
                    signals.extend(self.collect_assigned_signals(&if_stmt.then_statements));
                    if let Some(else_stmts) = &if_stmt.else_statements {
                        signals.extend(self.collect_assigned_signals(else_stmts));
                    }
                }
                HirStatement::Match(match_stmt) => {
                    // Recursively collect from match arms
                    for arm in &match_stmt.arms {
                        signals.extend(self.collect_assigned_signals(&arm.statements));
                    }
                }
                HirStatement::Block(block_stmts) => {
                    // Recursively collect from block statements
                    signals.extend(self.collect_assigned_signals(block_stmts));
                }
                _ => {} // Other statement types don't assign to signals
            }
        }

        signals
    }

    /// Infer the type of an expression for let bindings
    /// This handles the most common cases to determine proper wire widths
    fn infer_expression_type(&self, expr: &HirExpression) -> HirType {
        match expr {
            // Single bit index: a[31] => bit[1]
            HirExpression::Index(_, _) => HirType::Bit(1),

            // Range extraction: a[4:0] => bit[5]
            HirExpression::Range(_, high, low) => {
                // Try to evaluate constant range bounds
                if let (Some(h), Some(l)) = (self.try_eval_const(high), self.try_eval_const(low)) {
                    let width = if h >= l { h - l + 1 } else { 1 };
                    HirType::Bit(width as u32)
                } else {
                    // Can't determine width statically, use default
                    HirType::Bit(32)
                }
            }

            // Binary operations
            HirExpression::Binary(bin_expr) => {
                let left_type = self.infer_expression_type(&bin_expr.left);
                let right_type = self.infer_expression_type(&bin_expr.right);
                self.infer_binary_op_result_type(&bin_expr.op, &left_type, &right_type)
            }

            // Unary operations preserve operand type
            HirExpression::Unary(un_expr) => self.infer_expression_type(&un_expr.operand),

            // Ternary: result type is the type of branches
            HirExpression::Ternary {
                true_expr,
                false_expr,
                ..
            } => {
                let true_type = self.infer_expression_type(true_expr);
                let false_type = self.infer_expression_type(false_expr);
                // Use the wider of the two types
                self.wider_type(&true_type, &false_type)
            }

            // Cast expression: use target type
            HirExpression::Cast(cast_expr) => cast_expr.target_type.clone(),

            // Variable/Signal/Port: look up registered type
            HirExpression::Variable(id) => self
                .symbols
                .variable_types
                .get(id)
                .cloned()
                .unwrap_or(HirType::Nat(32)),

            HirExpression::Signal(id) => {
                // BUG FIX #5: Look up signal type from symbols
                self.symbols
                    .signal_types
                    .get(id)
                    .cloned()
                    .unwrap_or(HirType::Nat(32))
            }

            HirExpression::Port(id) => {
                // BUG FIX #5: Look up port type from symbols
                self.symbols
                    .port_types
                    .get(id)
                    .cloned()
                    .unwrap_or(HirType::Nat(32))
            }

            HirExpression::Constant(_) => {
                // Constant types would need to be tracked separately
                // For now, use default width
                HirType::Nat(32)
            }

            // BUG FIX #5 + #166: Handle GenericParam (function parameters)
            HirExpression::GenericParam(name) => {
                // BUG FIX #166: Look up parameter type from registered types
                // This is critical for proper type inference in match/if expressions
                // Without this, expressions like `a + b` where a: bit[256] would be inferred as 32-bit
                self.symbols
                    .generic_param_types
                    .get(name)
                    .cloned()
                    .unwrap_or(HirType::Nat(32)) // Fallback to Nat(32) if not found
            }

            // Literals: infer from value
            HirExpression::Literal(lit) => match lit {
                HirLiteral::Integer(val) => {
                    // Infer minimum width needed
                    let width = if *val == 0 {
                        1
                    } else {
                        64 - val.leading_zeros()
                    };
                    HirType::Nat(width)
                }
                HirLiteral::BitVector(bits) => HirType::Bit(bits.len() as u32),
                HirLiteral::String(_) => HirType::String,
                HirLiteral::Boolean(_) => HirType::Bool,
                HirLiteral::Float(_) => HirType::Float32,
            },

            // If expression: type of branches
            HirExpression::If(if_expr) => {
                let then_type = self.infer_expression_type(&if_expr.then_expr);
                let else_type = self.infer_expression_type(&if_expr.else_expr);
                self.wider_type(&then_type, &else_type)
            }

            // Match expression: type of first arm (assuming all arms have same type)
            HirExpression::Match(match_expr) => {
                if let Some(first_arm) = match_expr.arms.first() {
                    self.infer_expression_type(&first_arm.expr)
                } else {
                    HirType::Nat(32)
                }
            }

            // Block expression: type of result expression
            HirExpression::Block { result_expr, .. } => self.infer_expression_type(result_expr),

            // Field access: try to infer from base type
            HirExpression::FieldAccess { base, field } => {
                let base_type = self.infer_expression_type(base);
                // For structs, we'd need to look up field type
                // For now, use default
                match base_type {
                    HirType::Struct(struct_type) => {
                        // Look up field type
                        struct_type
                            .fields
                            .iter()
                            .find(|f| f.name == *field)
                            .map(|f| f.field_type.clone())
                            .unwrap_or(HirType::Nat(32))
                    }
                    // BUG FIX #5: Handle vec2/vec3/vec4 field access
                    HirType::Vec2(elem_type)
                    | HirType::Vec3(elem_type)
                    | HirType::Vec4(elem_type)
                        if matches!(field.as_str(), "x" | "y" | "z" | "w") =>
                    {
                        *elem_type
                    }
                    // BUG FIX #5: Handle Custom("vec2"/"vec3"/"vec4") types (Bug #45 workaround)
                    HirType::Custom(type_name)
                        if type_name.starts_with("vec")
                            && matches!(field.as_str(), "x" | "y" | "z" | "w") =>
                    {
                        // Vec components default to Float32
                        HirType::Float32
                    }
                    _ => HirType::Nat(32),
                }
            }

            // Arrays: element type
            HirExpression::ArrayLiteral(elements) => {
                if let Some(first) = elements.first() {
                    let elem_type = self.infer_expression_type(first);
                    HirType::Array(Box::new(elem_type), elements.len() as u32)
                } else {
                    HirType::Array(Box::new(HirType::Nat(32)), 0)
                }
            }

            // Tuples
            HirExpression::TupleLiteral(elements) => {
                let elem_types: Vec<_> = elements
                    .iter()
                    .map(|e| self.infer_expression_type(e))
                    .collect();
                HirType::Tuple(elem_types)
            }

            // Concat: sum of widths
            HirExpression::Concat(exprs) => {
                let total_width: u32 = exprs
                    .iter()
                    .map(|e| {
                        let t = self.infer_expression_type(e);
                        self.get_type_width(&t)
                    })
                    .sum();
                HirType::Bit(total_width)
            }

            // Array repeat: multiply element width by count
            HirExpression::ArrayRepeat { value, count } => {
                let elem_type = self.infer_expression_type(value);
                if let Some(count_val) = self.try_eval_const(count) {
                    HirType::Array(Box::new(elem_type), count_val as u32)
                } else {
                    HirType::Array(Box::new(elem_type), 1)
                }
            }

            // Function calls: Look up return type from function signature
            // BUG FIX #67: Use actual function return types instead of default Nat(32)
            HirExpression::Call(call) => {
                // BUG FIX #5: Check if this is a built-in FP method (add, sub, mul, div, lt, gt, etc.)
                // For these methods, infer type from the receiver (first argument)
                match call.function.as_str() {
                    // FP arithmetic methods return the same type as receiver
                    "add" | "sub" | "mul" | "div" | "sqrt" | "abs" | "neg"
                        if !call.args.is_empty() =>
                    {
                        let receiver_type = self.infer_expression_type(&call.args[0]);
                        if matches!(
                            receiver_type,
                            HirType::Float16 | HirType::Float32 | HirType::Float64
                        ) {
                            return receiver_type;
                        }
                        // Not an FP type, fall through to normal lookup
                    }
                    // FP comparison methods always return bit[1]
                    "lt" | "gt" | "le" | "ge" | "eq" | "ne" if !call.args.is_empty() => {
                        let receiver_type = self.infer_expression_type(&call.args[0]);
                        if matches!(
                            receiver_type,
                            HirType::Float16 | HirType::Float32 | HirType::Float64
                        ) {
                            return HirType::Bit(1);
                        }
                        // Not an FP type, fall through to normal lookup
                    }
                    _ => {
                        // Not a built-in FP method, use normal lookup
                    }
                }

                // Look up in function signatures table
                self.symbols
                    .function_return_types
                    .get(&call.function)
                    .cloned()
                    .unwrap_or(HirType::Nat(32))
            }

            // Enum variants
            HirExpression::EnumVariant { enum_type, .. } => HirType::Custom(enum_type.clone()),

            // Associated constants
            HirExpression::AssociatedConstant { .. } => HirType::Nat(32),

            // Struct literals
            HirExpression::StructLiteral(struct_lit) => {
                HirType::Custom(struct_lit.type_name.clone())
            }
        }
    }

    /// Infer result type of binary operation
    fn infer_binary_op_result_type(
        &self,
        op: &HirBinaryOp,
        left: &HirType,
        right: &HirType,
    ) -> HirType {
        match op {
            // Comparison operators always return 1 bit
            HirBinaryOp::Equal
            | HirBinaryOp::NotEqual
            | HirBinaryOp::Less
            | HirBinaryOp::LessEqual
            | HirBinaryOp::Greater
            | HirBinaryOp::GreaterEqual
            | HirBinaryOp::LogicalAnd
            | HirBinaryOp::LogicalOr => HirType::Bit(1),

            // Shifts preserve left operand type
            HirBinaryOp::LeftShift | HirBinaryOp::RightShift => left.clone(),

            // Widening add: result is 1 bit wider than the wider operand
            HirBinaryOp::WidenAdd => {
                let wider = self.wider_type(left, right);
                // A width named by a generic parameter becomes `PARAM + 1`,
                // so `a +: b` on `bit[WIDTH]` is `bit[WIDTH + 1]` after
                // monomorphization too (it was left `bit[WIDTH]`)
                let plus_one = |width: HirExpression| {
                    Box::new(HirExpression::Binary(HirBinaryExpr {
                        left: Box::new(width),
                        op: HirBinaryOp::Add,
                        right: Box::new(HirExpression::Literal(HirLiteral::Integer(1))),
                        is_trait_op: false,
                        impl_style: ImplStyle::default(),
                    }))
                };
                match wider {
                    HirType::Bit(w) => HirType::Bit(w + 1),
                    HirType::Logic(w) => HirType::Logic(w + 1),
                    HirType::Int(w) => HirType::Int(w + 1),
                    HirType::Nat(w) => HirType::Nat(w + 1),
                    HirType::BitParam(p) => {
                        HirType::BitExpr(plus_one(HirExpression::GenericParam(p)))
                    }
                    HirType::LogicParam(p) => {
                        HirType::LogicExpr(plus_one(HirExpression::GenericParam(p)))
                    }
                    HirType::IntParam(p) => {
                        HirType::IntExpr(plus_one(HirExpression::GenericParam(p)))
                    }
                    HirType::NatParam(p) => {
                        HirType::NatExpr(plus_one(HirExpression::GenericParam(p)))
                    }
                    HirType::BitExpr(e) => HirType::BitExpr(plus_one(*e)),
                    HirType::LogicExpr(e) => HirType::LogicExpr(plus_one(*e)),
                    HirType::IntExpr(e) => HirType::IntExpr(plus_one(*e)),
                    HirType::NatExpr(e) => HirType::NatExpr(plus_one(*e)),
                    other => other,
                }
            }

            // Arithmetic and bitwise operations: use wider type
            HirBinaryOp::Add
            | HirBinaryOp::Sub
            | HirBinaryOp::Mul
            | HirBinaryOp::Div
            | HirBinaryOp::Mod
            | HirBinaryOp::And
            | HirBinaryOp::Or
            | HirBinaryOp::Xor => self.wider_type(left, right),
        }
    }

    /// Get width of a type in bits
    fn get_type_width(&self, ty: &HirType) -> u32 {
        match ty {
            HirType::Bit(w) | HirType::Logic(w) | HirType::Int(w) | HirType::Nat(w) => *w,
            HirType::Bool => 1,
            HirType::Array(elem_type, count) => self.get_type_width(elem_type) * count,
            // BUG FIX #65/#66: IEEE 754 floating-point types have specific widths
            HirType::Float16 => 16,
            HirType::Float32 => 32,
            HirType::Float64 => 64,
            // BUG FIX #117: Resolve parametric fixed-point types
            HirType::FixedParametric { width, .. } => {
                self.try_eval_const(width).unwrap_or(32) as u32
            }
            // BUG FIX #117: Resolve custom types (type aliases + distinct types)
            HirType::Custom(name) => {
                if let Some(target) = self.symbols.type_alias_targets.get(name) {
                    self.get_type_width(target)
                } else {
                    32
                }
            }
            _ => 32, // Default width
        }
    }

    /// Choose the wider of two types
    fn wider_type(&self, left: &HirType, right: &HirType) -> HirType {
        let left_width = self.get_type_width(left);
        let right_width = self.get_type_width(right);

        if left_width >= right_width {
            left.clone()
        } else {
            right.clone()
        }
    }

    /// Try to evaluate a constant expression to u64
    /// Returns Some(value) if the expression is a compile-time constant
    #[allow(clippy::only_used_in_recursion)]
    fn try_eval_const(&self, expr: &HirExpression) -> Option<u64> {
        match expr {
            HirExpression::Literal(HirLiteral::Integer(val)) => Some(*val),
            HirExpression::Binary(bin_expr) => {
                let left = self.try_eval_const(&bin_expr.left)?;
                let right = self.try_eval_const(&bin_expr.right)?;
                match bin_expr.op {
                    HirBinaryOp::Add => Some(left.wrapping_add(right)),
                    HirBinaryOp::Sub => Some(left.wrapping_sub(right)),
                    HirBinaryOp::Mul => Some(left.wrapping_mul(right)),
                    HirBinaryOp::Div if right != 0 => Some(left / right),
                    _ => None,
                }
            }
            HirExpression::Constant(id) => {
                // Would need to look up constant value
                // For now, can't evaluate
                None
            }
            _ => None,
        }
    }
}

impl Default for HirBuilderContext {
    fn default() -> Self {
        Self::new()
    }
}

/// The names of the entities a file defines and the imports it makes, read
/// from its syntax tree without building the file
pub fn scan_entities_and_imports(root: &SyntaxNode) -> (Vec<String>, Vec<HirImport>) {
    let mut builder = HirBuilderContext::new();
    let mut entities = Vec::new();
    let mut imports = Vec::new();
    for child in root.children() {
        match child.kind() {
            SyntaxKind::EntityDecl => entities.extend(builder.extract_name(&child)),
            SyntaxKind::UseDecl => imports.extend(builder.build_import(&child)),
            _ => {}
        }
    }
    (entities, imports)
}

/// Build HIR from syntax tree
pub fn build_hir(root: &SyntaxNode) -> Result<Hir, Vec<HirError>> {
    let mut builder = HirBuilderContext::new();
    builder.build(root)
}

/// Read an integer literal token's text: plain decimal (`42`, `100_000`) or
/// Verilog-style sized (`8'hFF`, `224'b0`, `4'd15`), the latter as a bit
/// vector of exactly its declared width.
fn parse_int_literal_text(text: &str) -> Option<HirLiteral> {
    let Some(apostrophe) = text.find('\'') else {
        return text
            .replace('_', "")
            .parse::<u64>()
            .ok()
            .map(HirLiteral::Integer);
    };
    let width: usize = text[..apostrophe].trim().parse().ok()?;
    let rest = text[apostrophe + 1..].trim_start();
    let mut chars = rest.chars();
    let base = chars.next()?;
    let digits = chars.as_str().replace('_', "");
    let bits: Vec<bool> = match base {
        'b' | 'B' => {
            if !digits.chars().all(|c| c == '0' || c == '1') {
                return None;
            }
            // LSB first, truncated or zero-padded to the declared width.
            let mut bits: Vec<bool> = digits.chars().rev().map(|c| c == '1').take(width).collect();
            bits.resize(width, false);
            bits
        }
        'h' | 'H' | 'd' | 'D' => {
            let value = if matches!(base, 'h' | 'H') {
                u64::from_str_radix(&digits, 16).ok()?
            } else {
                digits.parse::<u64>().ok()?
            };
            (0..width)
                .map(|i| i < 64 && (value >> i) & 1 == 1)
                .collect()
        }
        _ => return None,
    };
    Some(HirLiteral::BitVector(bits))
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::parse::parse;

    #[test]
    fn test_build_simple_entity() {
        let source = r#"
            entity Counter {
                in clk: clock
                out count: nat[8]
            }
        "#;

        let tree = parse(source);
        let result = build_hir(&tree);

        assert!(result.is_ok());
        let hir = result.unwrap();
        assert_eq!(hir.entities.len(), 1);
        assert_eq!(hir.entities[0].name, "Counter");
        assert_eq!(hir.entities[0].ports.len(), 2);
    }

    #[test]
    fn test_build_impl_with_signal() {
        let source = r#"
            entity Counter {
                in clk: clock
                out count: nat[8]
            }

            impl Counter {
                signal counter: nat[8] = 0

                on(clk.rise) {
                    counter = counter + 1
                }

                count = counter
            }
        "#;

        let tree = parse(source);
        let result = build_hir(&tree);

        assert!(result.is_ok());
        let hir = result.unwrap();
        assert_eq!(hir.implementations.len(), 1);
        assert_eq!(hir.implementations[0].signals.len(), 1);
        assert_eq!(hir.implementations[0].event_blocks.len(), 1);
    }

    #[test]
    fn test_implements_attribute_on_signal() {
        let source = r#"
            entity VotedOutput {
                in clk: clock
                out voted: bit[12]
            }

            impl VotedOutput {
                signal a: bit[12] = 0
                signal b: bit[12] = 0
                signal c: bit[12] = 0

                #[implements(BrakingSafety::Voting)]
                signal voted_result: bit[12] = (a & b) | (b & c) | (a & c)

                voted = voted_result
            }
        "#;

        let tree = parse(source);
        let result = build_hir(&tree);

        assert!(result.is_ok());
        let hir = result.unwrap();
        assert_eq!(hir.implementations.len(), 1);

        // Find the voted_result signal
        let impl_block = &hir.implementations[0];
        let voted_signal = impl_block
            .signals
            .iter()
            .find(|s| s.name == "voted_result")
            .expect("voted_result signal not found");

        // Verify it has safety config
        assert!(
            voted_signal.safety_config.is_some(),
            "Safety config should be present on signal with #[implements(...)] attribute"
        );

        let safety_config = voted_signal.safety_config.as_ref().unwrap();
        assert_eq!(safety_config.goal, Some("BrakingSafety".to_string()));
        assert_eq!(safety_config.mechanism, Some("Voting".to_string()));
        // DC should always be None (measured from simulation, never specified)
        assert!(safety_config.dc_override.is_none());
    }

    #[test]
    fn test_implements_attribute_on_instance() {
        let source = r#"
            entity SafetyMechanism {
                in clk: clock
                in data: bit[8]
                out protected: bit[8]
            }

            entity TopLevel {
                in clk: clock
                in raw_data: bit[8]
                out safe_data: bit[8]
            }

            impl TopLevel {
                #[implements(SystemSafety::CrcProtection)]
                let protector = SafetyMechanism {
                    clk: clk,
                    data: raw_data,
                    protected: safe_data
                }
            }
        "#;

        let tree = parse(source);
        let result = build_hir(&tree);

        assert!(result.is_ok());
        let hir = result.unwrap();

        // Find TopLevel implementation
        let top_impl = hir
            .implementations
            .iter()
            .find(|i| {
                hir.entities
                    .iter()
                    .find(|e| e.id == i.entity)
                    .map(|e| e.name == "TopLevel")
                    .unwrap_or(false)
            })
            .expect("TopLevel implementation not found");

        assert_eq!(top_impl.instances.len(), 1);
        let instance = &top_impl.instances[0];
        assert_eq!(instance.name, "protector");

        // Verify it has safety config
        assert!(
            instance.safety_config.is_some(),
            "Safety config should be present on instance with #[implements(...)] attribute"
        );

        let safety_config = instance.safety_config.as_ref().unwrap();
        assert_eq!(safety_config.goal, Some("SystemSafety".to_string()));
        assert_eq!(safety_config.mechanism, Some("CrcProtection".to_string()));
    }
}
