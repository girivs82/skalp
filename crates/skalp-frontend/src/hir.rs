//! HIR - High-level Intermediate Representation
//!
//! Converts the AST into a simplified IR suitable for further processing

use crate::ast::SourceFile;
use crate::safety_attributes::ModuleSafetyDefinitions;
use crate::span::SourceSpan;
use indexmap::IndexMap;
use serde::{Deserialize, Serialize};

// ============================================================================
// Detection Signal Configuration (ISO 26262 Safety Analysis)
// ============================================================================

/// Detection mode for safety mechanism signals
/// Determines when the detection is active and how it contributes to metrics
#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize, Default)]
pub enum DetectionMode {
    /// Continuous runtime detection - contributes to SPFM
    /// Faults are detected immediately during operation
    #[default]
    Continuous,
    /// Boot-time detection (e.g., BIST) - contributes to LFM only
    /// Faults are detected at power-on before operation begins
    Boot,
    /// Periodic detection - contributes to LFM with interval factor
    /// Faults are detected within the specified interval
    Periodic,
    /// On-demand detection - requires software trigger
    /// Does not automatically contribute to metrics
    OnDemand,
}

/// Configuration for detection signals
#[derive(Debug, Clone, Serialize, Deserialize, Default)]
pub struct DetectionConfig {
    /// When this detection is active
    pub mode: DetectionMode,
    /// For Periodic mode: detection interval in milliseconds
    /// Used for PMHF calculation with time-dependent coverage
    #[serde(skip_serializing_if = "Option::is_none")]
    pub interval_ms: Option<u32>,
    /// If true, this detection signal MUST be in an always-on power domain
    /// Use for watchdogs, voltage monitors, and other mechanisms that must
    /// survive power domain failures. Verification will warn if the signal
    /// is placed in a switchable domain.
    #[serde(default, skip_serializing_if = "std::ops::Not::not")]
    pub requires_always_on: bool,
}

// ============================================================================
// Power Domain Configuration (ISO 26262 CCF Analysis)
// ============================================================================

/// Configuration for power domain assignment
/// Used for Common Cause Failure (CCF) analysis - power supply failures
/// affect all cells in a domain simultaneously
#[derive(Debug, Clone, Serialize, Deserialize, Default)]
pub struct PowerDomainConfig {
    /// Power domain name (e.g., "vdd_core", "vdd_io", "vdd_analog")
    pub domain_name: String,
    /// Optional nominal voltage specification (V)
    #[serde(skip_serializing_if = "Option::is_none")]
    pub voltage: Option<f64>,
    /// True if this is an always-on domain (cannot be power-gated)
    #[serde(default)]
    pub is_always_on: bool,
    /// Justified shared-supply exception: downgrades the dependent-failure
    /// (CCF) check from error to warning for this entity
    /// (`#[power_domain(x, allow_shared_supply)]`)
    #[serde(default)]
    pub allow_shared_supply: bool,
}

// ============================================================================
// SEooC (Safety Element out of Context) Configuration
// ============================================================================

/// SEooC configuration for an entity
/// Per ISO 26262-10:9, a SEooC is developed without full knowledge of the
/// integrating system. It declares assumptions about external safety mechanisms
/// that the integrator must provide.
#[derive(Debug, Clone, Serialize, Deserialize, Default)]
pub struct SeoocConfig {
    /// Target ASIL level for this SEooC
    pub target_asil: String, // "A", "B", "C", "D", "QM"
    /// Optional rationale for SEooC status
    #[serde(skip_serializing_if = "Option::is_none")]
    pub rationale: Option<String>,
    /// Assumed external mechanisms (entity-level, NOT port-level)
    /// The response path (interrupt, reset, shutdown) is outside SEooC boundary
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub assumed_mechanisms: Vec<AssumedMechanismConfig>,
}

/// Assumed external mechanism - a requirement on the integrating system
/// NOT tied to any specific port - the response path is outside this SEooC
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct AssumedMechanismConfig {
    /// Unique identifier for this assumed mechanism (for traceability)
    pub id: String,
    /// Type of mechanism (voltage_monitor, watchdog, clock_monitor, etc.)
    pub mechanism_type: String,
    /// Fault types this external mechanism is assumed to detect
    /// e.g., ["VoltageDropout", "GroundBounce"] or ["StuckAt0", "StuckAt1"]
    pub covers: Vec<String>,
    /// Human-readable description
    #[serde(skip_serializing_if = "Option::is_none")]
    pub description: Option<String>,
}

/// High-level Intermediate Representation
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct Hir {
    /// Module name
    pub name: String,
    /// File-level header comments (license, module doc)
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub comments: Vec<String>,
    /// Entities in this HIR
    pub entities: Vec<HirEntity>,
    /// Implementations
    pub implementations: Vec<HirImplementation>,
    /// Protocols
    pub protocols: Vec<HirProtocol>,
    /// Intents
    pub intents: Vec<HirIntent>,
    /// Requirements
    pub requirements: Vec<HirRequirement>,
    /// Trait definitions
    pub trait_definitions: Vec<HirTraitDefinition>,
    /// Trait implementations
    pub trait_implementations: Vec<HirTraitImplementation>,
    /// Type aliases
    pub type_aliases: Vec<HirTypeAlias>,
    /// Entity aliases (entity Name = TargetEntity<params>;)
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub entity_aliases: Vec<HirEntityAlias>,
    /// Distinct types (newtype pattern - same representation, different type)
    pub distinct_types: Vec<HirDistinctType>,
    /// User-defined types (struct, enum, union definitions)
    pub user_defined_types: Vec<HirUserDefinedType>,
    /// Global physical constraints
    pub global_constraints: Vec<GlobalConstraint>,
    /// Module declarations
    pub modules: Vec<HirModule>,
    /// Use statements (imports)
    pub imports: Vec<HirImport>,
    /// Top-level functions (including const functions)
    pub functions: Vec<HirFunction>,
    /// Module-level safety definitions (safety goals, mechanisms, HSI)
    /// ISO 26262 compliance support
    #[serde(default, skip_serializing_if = "ModuleSafetyDefinitions::is_empty")]
    pub safety_definitions: ModuleSafetyDefinitions,
    /// Instances whose entity could not be resolved during HIR building.
    /// Tolerated during the first pass (the entity may come from an import that
    /// has not been merged yet); after the final rebuild pass any remaining
    /// entry is a compile error. (instance_name, entity_name)
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub unresolved_instances: Vec<(String, String)>,
    /// Names of entities defined in the MAIN source file (before imports are
    /// merged in). Used to scope build-failing MIR conversion errors to entities
    /// actually reachable from the user's design, so latent problems in unused
    /// (but always-monomorphized) stdlib entities don't block unrelated builds.
    /// Empty means "unknown" — treat every module as reachable (strict mode).
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub main_entity_names: Vec<String>,
    /// Top-level power-domain declarations (supply tree; spec §20.1)
    #[serde(default)]
    pub power_domain_decls: Vec<HirPowerDomainDecl>,
    /// The system power state table, if declared (spec §18)
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub power_states_decl: Option<HirPowerStatesDecl>,
    /// Development boards declared with `board Name { ... }`
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub boards: Vec<HirBoard>,
}

/// Entity in HIR
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct HirEntity {
    /// Entity identifier
    pub id: EntityId,
    /// Entity name
    pub name: String,
    /// Documentation comments
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub comments: Vec<String>,
    /// Whether this is an async (NCL) entity
    pub is_async: bool,
    /// Visibility
    pub visibility: HirVisibility,
    /// Ports
    pub ports: Vec<HirPort>,
    /// Generic parameters
    pub generics: Vec<HirGeneric>,
    /// Clock domain parameters
    pub clock_domains: Vec<HirClockDomain>,
    /// Continuous assignments in entity body (for direct signal assignments)
    pub assignments: Vec<HirAssignment>,
    /// Signals declared in entity body
    pub signals: Vec<HirSignal>,
    /// Source location span (for error reporting)
    pub span: Option<SourceSpan>,
    /// Pipeline configuration (from #[pipeline(stages=N)] attribute)
    pub pipeline_config: Option<PipelineConfig>,
    /// Vendor IP configuration (from #[xilinx_ip], #[intel_ip], etc. attributes)
    pub vendor_ip_config: Option<VendorIpConfig>,
    /// Power domain declarations (mirrors clock_domains pattern)
    pub power_domains: Vec<HirPowerDomain>,
    /// Power domain configuration for CCF analysis (from #[power_domain("name")] attribute)
    /// When set on entity, all ports/signals inherit this domain unless overridden
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub power_domain_config: Option<PowerDomainConfig>,
    /// Safety mechanism configuration (from #[safety_mechanism(...)] attribute)
    /// When present, indicates this entity is a reusable safety mechanism.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub safety_mechanism_config: Option<SafetyMechanismConfig>,
    /// The generic entity this one is a specialization of (`Core` for
    /// `Core_8`), set by monomorphization
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub specialized_from: Option<String>,
    /// The type arguments this specialization was made with (`T` -> `fp32`
    /// for `Scale<fp32>`), set by monomorphization. Expressions that name a
    /// type parameter, such as the associated constant `T::ZERO`, are
    /// resolved through this map when the entity is lowered.
    #[serde(default, skip_serializing_if = "IndexMap::is_empty")]
    pub specialized_type_args: IndexMap<String, HirType>,
    /// SEooC (Safety Element out of Context) configuration
    /// When present, this entity is developed without full system knowledge.
    /// Skalp will calculate required DC for external mechanisms.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub seooc_config: Option<SeoocConfig>,
    /// Compiled IP configuration (from #[compiled_ip("path.skb")] attribute)
    /// When present, this entity's implementation comes from a pre-compiled .skb file.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub compiled_ip_config: Option<CompiledIpConfig>,
}

/// Safety mechanism configuration for entities (from #[safety_mechanism(...)] attribute)
/// Marks an entity as a reusable safety mechanism component in the stdlib.
///
/// Example:
/// ```skalp
/// #[safety_mechanism(type: crc, dc: 99.0)]
/// entity Crc8Checker<'clk> { ... }
/// ```
#[derive(Debug, Clone, Default, Serialize, Deserialize)]
pub struct SafetyMechanismConfig {
    /// Mechanism type (crc, ecc, tmr, lockstep, watchdog, etc.)
    pub mechanism_type: Option<String>,
    /// Default diagnostic coverage (percentage)
    pub dc: Option<f64>,
    /// Default latent coverage (percentage)
    pub lc: Option<f64>,
    /// Description of the safety mechanism
    pub description: Option<String>,
}

impl SafetyMechanismConfig {
    /// Create an empty safety mechanism config
    pub fn new() -> Self {
        Self::default()
    }

    /// Create a config with type and DC
    pub fn with_type_and_dc(mechanism_type: &str, dc: f64) -> Self {
        Self {
            mechanism_type: Some(mechanism_type.to_string()),
            dc: Some(dc),
            ..Default::default()
        }
    }

    /// Check if this config is populated
    pub fn is_populated(&self) -> bool {
        self.mechanism_type.is_some() || self.dc.is_some() || self.lc.is_some()
    }
}

/// Implementation in HIR
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct HirImplementation {
    /// Architecture/implementation name (None for native .sk, Some("rtl") for VHDL)
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub name: Option<String>,
    /// Target entity
    pub entity: EntityId,
    /// Signals
    pub signals: Vec<HirSignal>,
    /// Variables
    pub variables: Vec<HirVariable>,
    /// Constants
    pub constants: Vec<HirConstant>,
    /// Functions
    pub functions: Vec<HirFunction>,
    /// Event blocks
    pub event_blocks: Vec<HirEventBlock>,
    /// Assignments
    pub assignments: Vec<HirAssignment>,
    /// Module instances
    pub instances: Vec<HirInstance>,
    /// Coverage groups
    pub covergroups: Vec<HirCovergroup>,
    /// Formal verification blocks
    pub formal_blocks: Vec<HirFormalBlock>,
    /// Standalone statements (assertions, etc.) in impl blocks
    pub statements: Vec<HirStatement>,
}

/// Module instance in HIR
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct HirInstance {
    /// TRIAGE #11: true when instantiated with the `inst` keyword. Legacy
    /// `let` instantiation is removed — the compiler errors on any reachable
    /// instance with is_inst == false.
    #[serde(default)]
    pub is_inst: bool,
    /// Instance identifier
    pub id: InstanceId,
    /// Instance name
    pub name: String,
    /// Documentation comments
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub comments: Vec<String>,
    /// Entity to instantiate
    pub entity: EntityId,
    /// Positional generic arguments (for monomorphization)
    pub generic_args: Vec<HirExpression>,
    /// Named generic arguments (parameter_name -> expression)
    /// Supports syntax like `Entity<WIDTH: 32, DEPTH: 16>`
    #[serde(default)]
    pub named_generic_args: IndexMap<String, HirExpression>,
    /// Port connections
    pub connections: Vec<HirConnection>,
    /// Safety configuration (from #[implements(...)] attribute)
    /// When present, indicates this instance implements a safety mechanism from a safety_goal.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub safety_config: Option<SafetyConfig>,
    /// The latency in cycles the instantiating code relies on, from
    /// `#[latency(N)]`. The build fails when the instantiated entity's latency
    /// (after any `#[pipeline]` stages) is different.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub latency: Option<u32>,
    /// Variable ID for symbol table registration (allows field access like `instance.port`)
    #[serde(skip_serializing_if = "Option::is_none")]
    pub variable_id: Option<VariableId>,
}

/// Named generic argument (for clearer code)
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct HirNamedGenericArg {
    /// Parameter name (e.g., "WIDTH", "DEPTH")
    pub name: String,
    /// Argument expression (e.g., `32`, `fp32`)
    pub expr: HirExpression,
}

/// Port connection in HIR
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct HirConnection {
    /// Port name
    pub port: String,
    /// Connected expression
    pub expr: HirExpression,
}

/// Implicit request input of every `async` entity: a clocked parent raises it
/// once the instance's data inputs are stable and lowers it after
/// [`NCL_ACK_PORT`] has risen (four-phase handshake). Only used when the
/// async instance sits under a clocked parent; elsewhere it is ignored.
pub const NCL_REQ_PORT: &str = "ncl_req";
/// Implicit acknowledge output of every `async` entity: high once the
/// outputs hold the result for the current request, low after the request
/// is withdrawn. A clocked parent reads it synchronised to its own clock.
pub const NCL_ACK_PORT: &str = "ncl_ack";

/// Implicit reset input of an `async` instance (added by MIR lowering to
/// every instantiated `async` module): high from power-up until the instance
/// is idle, before its first request. Every state element of the block
/// (latch, flip-flop) is held at its start value while it is high, since
/// storage has no defined value of its own at power-up. A clocked parent
/// drives it from its own clock domain; a coalesced child shares its
/// parent's.
pub const NCL_RST_PORT: &str = "ncl_rst";

/// Whether `name` is one of the implicit handshake ports of an `async` entity
pub fn is_ncl_handshake_port(name: &str) -> bool {
    name == NCL_REQ_PORT || name == NCL_ACK_PORT || name == NCL_RST_PORT
}

/// Port in HIR
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct HirPort {
    /// Port identifier
    pub id: PortId,
    /// Port name
    pub name: String,
    /// Documentation comments
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub comments: Vec<String>,
    /// Port direction
    pub direction: HirPortDirection,
    /// Port type
    pub port_type: HirType,
    /// TRIAGE #13/#14: clock-domain lifetime NAME from the port's type
    /// annotation (`clock<'dst>`, `bit[8]<'src>`). Names survive
    /// monomorphization (numeric domain ids do not — see triage #10), so
    /// the CDC analyzer unifies domains by this name.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub clock_domain_name: Option<String>,
    /// Physical constraints (pin mapping, I/O characteristics)
    pub physical_constraints: Option<PhysicalConstraints>,
    /// Detection signal configuration (for safety analysis)
    /// Set via #[detection_signal] or #[detection_signal(mode = "...")] attribute
    /// None = not a detection signal, Some = detection signal with config
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub detection_config: Option<DetectionConfig>,
    /// Power domain configuration (for CCF analysis)
    /// Set via #[power_domain("name")] attribute
    /// None = default domain, Some = explicit domain assignment
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub power_domain_config: Option<PowerDomainConfig>,
    /// Isolation cell configuration
    /// Set via #[isolation(clamp = 0|1|hold)] attribute on output ports
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub isolation_config: Option<IsolationConfig>,
    /// Retention flip-flop configuration
    /// Set via #[retention] attribute on state registers
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub retention_config: Option<RetentionConfig>,
}

impl HirPort {
    /// Check if this port is a detection signal (any mode)
    /// Backward compatibility helper
    pub fn is_detection_signal(&self) -> bool {
        self.detection_config.is_some()
    }

    /// Get the detection mode if this is a detection signal
    pub fn detection_mode(&self) -> Option<DetectionMode> {
        self.detection_config.as_ref().map(|c| c.mode)
    }
}

/// Port direction in HIR
#[derive(Debug, Clone, Serialize, Deserialize)]
pub enum HirPortDirection {
    Input,
    Output,
    Bidirectional,
    Protocol,
}

/// Signal in HIR
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct HirSignal {
    /// Signal identifier
    pub id: SignalId,
    /// Signal name
    pub name: String,
    /// Documentation comments
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub comments: Vec<String>,
    /// Signal type
    pub signal_type: HirType,
    /// Initial value
    pub initial_value: Option<HirExpression>,
    /// Clock domain this signal belongs to (inferred from assignments)
    pub clock_domain: Option<ClockDomainId>,
    /// TRIAGE #13: clock-domain lifetime NAME from an explicit annotation —
    /// `signal gray_cnt<'clk_a>: bit[4]` or a domain-annotated type. This
    /// was previously misread as a POWER domain (wrong semantic category).
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub clock_domain_name: Option<String>,
    /// Source location span (for error reporting)
    pub span: Option<SourceSpan>,
    /// Memory configuration (from #[memory(depth=N)] attribute)
    /// When present, signal represents a memory array that should be
    /// synthesized as BRAM/SRAM rather than discrete registers.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub memory_config: Option<MemoryConfig>,
    /// Trace configuration (from #[trace] attribute)
    /// When present, signal should be auto-exported to simulation traces/waveforms.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub trace_config: Option<TraceConfig>,
    /// CDC configuration (from #[cdc] attribute)
    /// When present, signal crosses clock domains and needs synchronization.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub cdc_config: Option<CdcConfig>,
    /// Timing exception on the paths that end at this register (from
    /// `#[multicycle(N)]`, `#[false_path]` or `#[max_delay(T)]`)
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub path_exception: Option<PathException>,
    /// Breakpoint configuration (from #[breakpoint] attribute)
    /// When present, generates SVA assertions for debugging.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub breakpoint_config: Option<BreakpointConfig>,
    /// Power intent configuration (from #[retention], #[isolation], #[pdc], #[level_shift] attributes)
    /// When present, specifies power domain crossing, retention, or isolation requirements.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub power_config: Option<PowerConfig>,
    /// Safety configuration (from #[implements(...)] attribute)
    /// When present, indicates this signal implements a safety mechanism from a safety_goal.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub safety_config: Option<SafetyConfig>,
    /// Power domain assignment (from signal<'domain> lifetime syntax)
    /// When present, indicates which power domain this signal belongs to.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub power_domain: Option<String>,
}

/// Variable in HIR
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct HirVariable {
    /// Variable identifier
    pub id: VariableId,
    /// Variable name
    pub name: String,
    /// Documentation comments
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub comments: Vec<String>,
    /// Variable type
    pub var_type: HirType,
    /// TRIAGE #15: true when var_type came from an explicit annotation
    /// (`let x: bit[9] = ...`) rather than inference — a declared type is a
    /// contract and must not be silently widened downstream.
    #[serde(default)]
    pub explicit_type: bool,
    /// Initial value
    pub initial_value: Option<HirExpression>,
    /// Source location for error reporting
    #[serde(skip_serializing_if = "Option::is_none")]
    pub span: Option<crate::SourceSpan>,
}

/// Constant in HIR
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct HirConstant {
    /// Constant identifier
    pub id: ConstantId,
    /// Constant name
    pub name: String,
    /// Documentation comments
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub comments: Vec<String>,
    /// Constant type
    pub const_type: HirType,
    /// Constant value
    pub value: HirExpression,
}

/// Function declaration inside impl block
///
/// Represents combinational logic functions that can be called from
/// sequential blocks, combinational assignments, or other functions.
///
/// Const functions can be evaluated at compile time.
///
/// Generic functions (Phase 1) support parametric polymorphism.
/// During HIR→MIR transformation, generic functions are monomorphized
/// (specialized for each set of type arguments used).
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct HirFunction {
    /// Function identifier
    pub id: FunctionId,
    /// Whether this is a const function
    pub is_const: bool,
    /// Function name
    pub name: String,
    /// Documentation comments
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub comments: Vec<String>,
    /// Generic parameters (Phase 1: type and const parameters)
    pub generics: Vec<HirGeneric>,
    /// Function parameters
    pub params: Vec<HirParameter>,
    /// Return type (None for void functions)
    pub return_type: Option<HirType>,
    /// Function body
    pub body: Vec<HirStatement>,
    /// The body's `const` declarations (`const W: nat = F.total_bits`), in
    /// order. The body reads them by name, as `GenericParam("W")`, like the
    /// function's const generics.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub constants: Vec<HirConstant>,
    /// Source location span (for error reporting)
    pub span: Option<SourceSpan>,
    /// Pipeline configuration from `#[pipeline(stages=N)]` attribute
    #[serde(skip_serializing_if = "Option::is_none")]
    pub pipeline_config: Option<PipelineConfig>,
}

/// Event block in HIR
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct HirEventBlock {
    /// Block identifier
    pub id: BlockId,
    /// Documentation comments
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub comments: Vec<String>,
    /// Event triggers
    pub triggers: Vec<HirEventTrigger>,
    /// Statements
    pub statements: Vec<HirStatement>,
}

/// Event trigger in HIR
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct HirEventTrigger {
    /// Signal being monitored (can be a port or signal)
    pub signal: HirEventSignal,
    /// Edge type
    pub edge: HirEdgeType,
}

/// Signal reference in event trigger
#[derive(Debug, Clone, Serialize, Deserialize)]
pub enum HirEventSignal {
    /// Port reference
    Port(PortId),
    /// Signal reference
    Signal(SignalId),
}

/// Edge types in HIR
#[derive(Debug, Clone, Serialize, Deserialize)]
pub enum HirEdgeType {
    Rising,
    Falling,
    Both,
    Active,   // For reset.active (active level)
    Inactive, // For reset.inactive (inactive level)
}

/// Reset polarity in HIR
#[derive(Debug, Clone, Copy, Serialize, Deserialize, PartialEq, Eq)]
pub enum HirResetPolarity {
    ActiveHigh,
    ActiveLow,
}

/// Assignment in HIR
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct HirAssignment {
    /// Assignment identifier
    pub id: AssignmentId,
    /// Documentation comments
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub comments: Vec<String>,
    /// Left-hand side
    pub lhs: HirLValue,
    /// Assignment type
    pub assignment_type: HirAssignmentType,
    /// Right-hand side
    pub rhs: HirExpression,
}

/// Assignment types in HIR
#[derive(Debug, Clone, Serialize, Deserialize)]
pub enum HirAssignmentType {
    Blocking,
    NonBlocking,
    Combinational,
}

/// Left-hand side value in HIR
#[derive(Debug, Clone, Serialize, Deserialize)]
pub enum HirLValue {
    Signal(SignalId),
    Variable(VariableId),
    Port(PortId),
    Index(Box<HirLValue>, HirExpression),
    Range(Box<HirLValue>, HirExpression, HirExpression),
    FieldAccess { base: Box<HirLValue>, field: String },
}

/// Statements in HIR
#[derive(Debug, Clone, Serialize, Deserialize)]
pub enum HirStatement {
    Assignment(HirAssignment),
    If(HirIfStatement),
    Match(HirMatchStatement),
    Flow(HirFlowStatement),
    Block(Vec<HirStatement>),
    Assert(HirAssertStatement),
    Assume(HirAssumeStatement),
    Cover(HirCoverStatement),
    Let(HirLetStatement),
    Return(Option<HirExpression>),
    Expression(HirExpression),
    For(HirForStatement),
    While(HirWhileStatement),
    GenerateFor(HirGenerateFor),
    GenerateIf(HirGenerateIf),
    GenerateMatch(HirGenerateMatch),
    /// Barrier statement (NCL pipeline stage boundary)
    Barrier(HirBarrier),
}

/// If statement in HIR
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct HirIfStatement {
    /// Condition
    pub condition: HirExpression,
    /// Then statements
    pub then_statements: Vec<HirStatement>,
    /// Else statements
    pub else_statements: Option<Vec<HirStatement>>,
    /// Mux style hint from intent/attribute (defaults to Priority)
    #[serde(default)]
    pub mux_style: MuxStyle,
}

/// For loop statement in HIR
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct HirForStatement {
    /// Unique identifier for this for loop
    pub id: ForLoopId,
    /// Loop iterator variable name
    pub iterator: String,
    /// Iterator variable ID (for use in body)
    pub iterator_var_id: VariableId,
    /// Range to iterate over
    pub range: HirRange,
    /// Loop body statements
    pub body: Vec<HirStatement>,
    /// Unroll configuration (None = sequential loop)
    pub unroll: Option<UnrollConfig>,
}

/// While loop statement in HIR
/// Desugared to unrolled assignments at HIR→MIR when bounds are constant.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct HirWhileStatement {
    /// Condition expression
    pub condition: HirExpression,
    /// Loop body statements
    pub body: Vec<HirStatement>,
}

/// Range expression in HIR (for `start..end` or `start..=end`)
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct HirRange {
    /// Start of range (inclusive)
    pub start: HirExpression,
    /// End of range
    pub end: HirExpression,
    /// Whether the end is inclusive (..= vs ..)
    pub inclusive: bool,
    /// Optional step value for generate-for loops
    pub step: Option<Box<HirExpression>>,
}

/// Loop unrolling configuration
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub enum UnrollConfig {
    /// Fully unroll the loop
    Full,
    /// Unroll by a specific factor
    Factor(u32),
}

/// Pipeline configuration for automatic pipeline register insertion
///
/// Specifies how a function/entity should be pipelined. Used with `#[pipeline(...)]` attribute.
///
/// # Usage
///
/// ```text
/// #[pipeline(stages = 4)]        // total latency 4 cycles
/// #[pipeline]                    // SKALP picks the latency for the clock
/// #[pipeline(max_stages = 6)]    // SKALP picks, at most 6 cycles
/// #[retime]                      // latency kept; registers inside may move
/// ```
///
/// With `stages`, the MIR pass (`skalp_mir::pipelining`) delays the
/// entity's inputs to reach that latency and synthesis retimes the added
/// registers into the logic. Without it (`auto`), synthesis chooses the
/// latency from the clock frequency and records it in the design's
/// pipeline lock file ([`crate::pipeline_lock`]), which every flow reads, so
/// simulation and hardware agree. Until a latency is recorded, an `auto`
/// entity keeps its own latency.
///
/// `#[retime]` (`retime_only`) adds no stages: the entity keeps its latency
/// and behaviour cycle for cycle, but synthesis may move its registers, and
/// stages a `#[pipeline]` entity it feeds may move back into it. It is for
/// logic whose timing other logic depends on, such as an arbiter in a
/// request/grant loop, where added latency would change the protocol.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct PipelineConfig {
    /// Total latency in cycles. For an `auto` entity, the recorded choice,
    /// or 0 while there is none.
    pub stages: u32,
    /// Target clock frequency in Hz (recorded, not acted on: the frequency
    /// comes from the clock)
    pub target_freq: Option<u64>,
    /// Enable automatic balancing of pipeline stages (hint for LIR retiming)
    pub auto_balance: bool,
    /// Latency chosen by synthesis rather than written in the source
    #[serde(default)]
    pub auto: bool,
    /// Most latency an `auto` entity may be given
    #[serde(default)]
    pub max_stages: Option<u32>,
    /// `#[retime]`: no stages added, registers may move
    #[serde(default)]
    pub retime_only: bool,
}

impl PipelineConfig {
    /// Create a pipeline config with specified number of stages
    pub fn with_stages(stages: u32) -> Self {
        Self {
            stages,
            target_freq: None,
            auto_balance: false,
            auto: false,
            max_stages: None,
            retime_only: false,
        }
    }

    /// `#[retime]`: keep the latency, let synthesis move registers
    pub fn retime_only() -> Self {
        Self {
            retime_only: true,
            ..Self::with_stages(0)
        }
    }
}

/// Memory configuration for RAM/ROM inference
///
/// Specifies that a signal should be synthesized as a memory block (BRAM/SRAM/ROM).
/// Used with `#[memory(...)]` attribute on signal declarations.
///
/// # Usage
///
/// ```text
/// #[memory(depth=1024, width=64)]
/// signal mem: bit[64][1024];  // Infers single-port BRAM
///
/// #[memory(depth=256, width=32, ports=2)]
/// signal dual_mem: bit[32][256];  // Infers dual-port BRAM
///
/// #[memory(depth=128, width=16, style=distributed)]
/// signal small_mem: bit[16][128];  // Infers distributed RAM (LUT-based)
///
/// #[memory(depth=256, init="boot.hex")]
/// signal rom: bit[32][256];  // Starts with the words in boot.hex
///
/// #[memory(depth=4)]
/// signal table: bit[8][4] = [1, 2, 4, 8];  // Starts with these words
/// ```
///
/// An init file is read relative to the source file. It holds hex words
/// separated by whitespace, as `$readmemh` reads them: `//` and `/* */`
/// comments are ignored, and `@addr` (hex) moves to that word address.
///
/// # Memory Types
///
/// - `block`: Block RAM (BRAM) - default for larger memories
/// - `distributed`: Distributed RAM (LUT-based) - for smaller memories
/// - `ultra`: UltraRAM (Xilinx) - for very large memories
/// - `register`: Register file - for small, high-port-count memories
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct MemoryConfig {
    /// Memory depth (number of entries)
    pub depth: u32,
    /// Data width in bits (can be inferred from signal type)
    pub width: Option<u32>,
    /// Number of read/write ports (default: 1)
    pub ports: u32,
    /// Memory style hint for synthesis
    pub style: MemoryStyle,
    /// Read latency in cycles (default: 1 for BRAM)
    pub read_latency: u32,
    /// Whether memory is read-only (ROM)
    pub read_only: bool,
    /// Contents at power-up, one value per word from address 0. Words past
    /// the end start at zero. Comes from `#[memory(init = "file.hex")]` or
    /// an array literal on the signal.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub init: Option<Vec<u64>>,
}

/// Memory implementation style hints for synthesis tools
#[derive(Debug, Clone, Copy, PartialEq, Eq, Default, Serialize, Deserialize)]
pub enum MemoryStyle {
    /// Automatic inference (default) - let synthesis tool decide
    #[default]
    Auto,
    /// Block RAM (BRAM)
    Block,
    /// Distributed RAM (LUT-based)
    Distributed,
    /// UltraRAM (Xilinx-specific)
    Ultra,
    /// Register file
    Register,
}

impl MemoryConfig {
    /// Create a basic memory config with specified depth
    pub fn with_depth(depth: u32) -> Self {
        Self {
            depth,
            width: None,
            ports: 1,
            style: MemoryStyle::Auto,
            read_latency: 1,
            read_only: false,
            init: None,
        }
    }

    /// Create a memory config with depth and width
    pub fn with_depth_and_width(depth: u32, width: u32) -> Self {
        Self {
            depth,
            width: Some(width),
            ports: 1,
            style: MemoryStyle::Auto,
            read_latency: 1,
            read_only: false,
            init: None,
        }
    }
}

/// Trace configuration for debug/waveform export
///
/// Specifies that a signal should be automatically included in simulation
/// traces and waveform dumps. Used with `#[trace]` attribute on signal declarations.
///
/// # Usage
///
/// ```text
/// #[trace]
/// signal debug_state: bit[8];  // Auto-exported to VCD/waveform
///
/// #[trace(group = "control")]
/// signal fsm_state: bit[4];  // Grouped trace signal
///
/// #[trace(radix = hex)]
/// signal data_bus: bit[32];  // Display as hex in waveform viewer
/// ```
#[derive(Debug, Clone, Default, Serialize, Deserialize)]
pub struct TraceConfig {
    /// Optional group name for organizing signals in waveform viewers
    pub group: Option<String>,
    /// Display radix hint for waveform viewers
    pub radix: TraceRadix,
    /// Optional custom display name (defaults to signal name)
    pub display_name: Option<String>,
}

/// Display radix for traced signals in waveform viewers
#[derive(Debug, Clone, Copy, PartialEq, Eq, Default, Serialize, Deserialize)]
pub enum TraceRadix {
    /// Binary display (default)
    #[default]
    Binary,
    /// Hexadecimal display
    Hex,
    /// Decimal display (unsigned)
    Unsigned,
    /// Decimal display (signed)
    Signed,
    /// ASCII character display
    Ascii,
}

impl TraceConfig {
    /// Create a basic trace config (all defaults)
    pub fn new() -> Self {
        Self::default()
    }

    /// Create a trace config with a group name
    pub fn with_group(group: impl Into<String>) -> Self {
        Self {
            group: Some(group.into()),
            ..Default::default()
        }
    }
}

/// Breakpoint configuration for debug assertions
///
/// Generates SystemVerilog assertions (SVA) that can trigger simulation
/// breakpoints or coverage events when conditions are met.
///
/// # Example
/// ```skalp
/// // Simple breakpoint on signal value
/// #[breakpoint]
/// signal error_flag: bit;
///
/// // Conditional breakpoint with expression
/// #[breakpoint(condition = "count > 100")]
/// signal overflow_counter: bit[8];
///
/// // Named breakpoint for identification
/// #[breakpoint(name = "FSM_ERROR", condition = "state == 0xF")]
/// signal fsm_state: bit[4];
///
/// // Breakpoint with message
/// #[breakpoint(message = "Unexpected reset")]
/// signal async_reset: bit;
/// ```
#[derive(Debug, Clone, Default, Serialize, Deserialize)]
pub struct BreakpointConfig {
    /// Optional condition expression (Skalp expression syntax)
    /// If None, breakpoint triggers when signal changes
    pub condition: Option<String>,
    /// Optional name for identifying this breakpoint in waveforms/logs
    pub name: Option<String>,
    /// Optional message to display when breakpoint triggers
    pub message: Option<String>,
    /// Whether this is an error breakpoint (simulation should stop)
    pub is_error: bool,
}

impl BreakpointConfig {
    /// Create a basic breakpoint config (triggers on any change)
    pub fn new() -> Self {
        Self::default()
    }

    /// Create a breakpoint with a condition
    pub fn with_condition(condition: impl Into<String>) -> Self {
        Self {
            condition: Some(condition.into()),
            ..Default::default()
        }
    }

    /// Create a named breakpoint with a condition
    pub fn named(name: impl Into<String>, condition: impl Into<String>) -> Self {
        Self {
            name: Some(name.into()),
            condition: Some(condition.into()),
            ..Default::default()
        }
    }
}

/// Clock Domain Crossing (CDC) configuration
///
/// Specifies synchronizer configuration for signals crossing clock domains.
/// Works with the lifetime-based clock domain system (`'domain` syntax).
///
/// # Integration with Clock Domain Lifetimes
///
/// SKALP uses Rust-style lifetimes for compile-time CDC checking:
/// ```text
/// signal data: logic<'fast>[32]   // Signal in 'fast domain
/// signal sync: logic<'slow>[32]   // Signal in 'slow domain
/// ```
///
/// The `#[cdc]` attribute specifies HOW to synchronize when crossing:
/// ```text
/// // Type system detects the crossing; attribute configures synchronizer
/// #[cdc(sync_stages = 2, from = 'fast, to = 'slow)]
/// signal cross_domain: logic<'slow>[8];
/// ```
///
/// # Usage Examples
///
/// ```text
/// // Basic 2-stage synchronizer (default)
/// #[cdc]
/// signal async_input: bit;
///
/// // 3-stage for higher MTBF
/// #[cdc(sync_stages = 3)]
/// signal metastable_input: bit;
///
/// // With explicit domain annotation (references lifetime names)
/// #[cdc(from = 'src, to = 'dst, sync_stages = 2)]
/// signal cross_domain: logic<'dst>[8];
///
/// // Gray code synchronizer for multi-bit values
/// #[cdc(cdc_type = gray, sync_stages = 2)]
/// signal counter_sync: bit[8];
///
/// // Pulse synchronizer for edge detection
/// #[cdc(cdc_type = pulse)]
/// signal trigger_sync: bit;
/// ```
#[derive(Debug, Clone, Default, Serialize, Deserialize)]
pub struct CdcConfig {
    /// Number of synchronizer flip-flop stages (default: 2)
    pub sync_stages: u32,
    /// Source clock domain lifetime name (e.g., "fast" from 'fast)
    /// References the lifetime annotation on the source signal's type
    pub from_domain: Option<String>,
    /// Destination clock domain lifetime name (e.g., "slow" from 'slow)
    /// References the lifetime annotation on the destination signal's type
    pub to_domain: Option<String>,
    /// CDC synchronization pattern type
    pub cdc_type: CdcType,
}

/// Type of CDC synchronization pattern
#[derive(Debug, Clone, Copy, PartialEq, Eq, Default, Serialize, Deserialize)]
pub enum CdcType {
    /// Simple 2-FF synchronizer (default) - for single-bit signals
    #[default]
    TwoFF,
    /// Gray code synchronizer - for multi-bit counters
    Gray,
    /// Handshake synchronizer - for control signals
    Handshake,
    /// Pulse synchronizer - for edge detection across domains
    Pulse,
    /// FIFO-based synchronizer - for data buses
    AsyncFifo,
    /// No synchronizer: a register (on the source side) that changes only
    /// while every clock that reads it is stopped or held, such as a reset
    /// pulsed while the edge clocks are stopped. Static timing does not time
    /// paths from it.
    QuasiStatic,
}

impl CdcConfig {
    /// Create a basic CDC config with default 2 stages
    pub fn new() -> Self {
        Self {
            sync_stages: 2,
            ..Default::default()
        }
    }

    /// Create a CDC config with specified stages
    pub fn with_stages(stages: u32) -> Self {
        Self {
            sync_stages: stages,
            ..Default::default()
        }
    }
}

/// Vendor IP configuration for wrapping vendor-specific IP cores
///
/// Used to mark an entity as a wrapper for vendor IP (Xilinx, Intel, etc.)
/// The entity's ports map directly to the IP's ports.
///
/// # Example
/// ```skalp
/// // Basic Xilinx FIFO wrapper
/// #[xilinx_ip("xpm_fifo_sync")]
/// entity SyncFifo<WIDTH: 32, DEPTH: 512> {
///     in  wr_clk: clock,
///     in  wr_en: bit,
///     in  din: bit[WIDTH],
///     out full: bit,
///     in  rd_en: bit,
///     out dout: bit[WIDTH],
///     out empty: bit,
/// }
///
/// // With custom parameters
/// #[xilinx_ip(name = "xpm_memory_spram", library = "xpm")]
/// entity SinglePortRam<WIDTH: 32, DEPTH: 1024> { ... }
///
/// // Intel/Altera IP
/// #[intel_ip("altera_fifo")]
/// entity AlteraFifo { ... }
/// ```
#[derive(Debug, Clone, Default, Serialize, Deserialize)]
pub struct VendorIpConfig {
    /// IP core name (e.g., "xpm_fifo_sync", "altera_fifo")
    pub ip_name: String,
    /// Vendor (Xilinx, Intel, Lattice, etc.)
    pub vendor: VendorType,
    /// Optional library name (e.g., "xpm" for Xilinx Parameterized Macros)
    pub library: Option<String>,
    /// Optional version constraint
    pub version: Option<String>,
    /// Whether to generate a black-box module or instantiate directly
    pub black_box: bool,
    /// Additional vendor-specific parameters as key-value pairs
    pub parameters: Vec<(String, String)>,
    /// Ports to tie to logic 0 (for unused IP inputs)
    pub tie_low: Vec<String>,
    /// Ports to tie to logic 1 (for unused IP inputs)
    pub tie_high: Vec<String>,
    /// Ports to leave unconnected (for unused IP outputs)
    pub unconnected: Vec<String>,
    /// Clock inputs of the entity's simulation model that the design never
    /// connects (`sim_clock = "tick"`): simulation drives them from the
    /// top-level `sim_tick` input, and they are not ports of the vendor
    /// primitive, so synthesis and netlists leave them out
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub sim_clocks: Vec<String>,
    /// The entity's generic parameters whose values specialization put in
    /// `parameters` (a vendor primitive's generics become its cell
    /// parameters), as against the attribute's own parameters
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub generics: Vec<String>,
    /// Port name mapping: entity_port -> ip_port (for when names differ)
    pub port_map: Vec<(String, String)>,
    /// Clock definitions: (port_name, frequency_mhz)
    pub clocks: Vec<(String, f64)>,
    /// Async clock groups: pairs of clock names that are asynchronous
    pub async_groups: Vec<(String, String)>,
    /// Input delays: (port, delay_ns, clock)
    pub input_delays: Vec<(String, f64, String)>,
    /// Output delays: (port, delay_ns, clock)
    pub output_delays: Vec<(String, f64, String)>,
}

/// Supported FPGA vendors
#[derive(Debug, Clone, Copy, PartialEq, Eq, Default, Serialize, Deserialize)]
pub enum VendorType {
    /// Xilinx (AMD) FPGAs
    #[default]
    Xilinx,
    /// Intel (Altera) FPGAs
    Intel,
    /// Lattice FPGAs
    Lattice,
    /// Generic vendor (black-box)
    Generic,
}

impl VendorIpConfig {
    /// Create a Xilinx IP config
    pub fn xilinx(ip_name: impl Into<String>) -> Self {
        Self {
            ip_name: ip_name.into(),
            vendor: VendorType::Xilinx,
            ..Default::default()
        }
    }

    /// Create an Intel IP config
    pub fn intel(ip_name: impl Into<String>) -> Self {
        Self {
            ip_name: ip_name.into(),
            vendor: VendorType::Intel,
            ..Default::default()
        }
    }

    /// Create a generic black-box IP config
    pub fn generic(ip_name: impl Into<String>) -> Self {
        Self {
            ip_name: ip_name.into(),
            vendor: VendorType::Generic,
            black_box: true,
            ..Default::default()
        }
    }
}

// ============================================================================
// Compiled IP Configuration
// ============================================================================

/// Configuration for compiled IP entities (from #[compiled_ip("path.skb")] attribute)
///
/// When present on an entity, indicates that the entity's implementation
/// comes from a pre-compiled .skb file rather than SKALP source code.
///
/// # Example
///
/// ```skalp
/// #[compiled_ip("lib/dsp_block.skb")]
/// entity DspBlock {
///     in  clk: clock,
///     in  data_in: bit<32>,
///     out data_out: bit<48>
/// }
/// ```
#[derive(Debug, Clone, Default, Serialize, Deserialize)]
pub struct CompiledIpConfig {
    /// Path to the .skb file (relative to the .skh file location)
    pub skb_path: String,
    /// Whether the .skb file is encrypted
    pub encrypted: bool,
    /// Key ID for decryption (if encrypted, for key management)
    pub key_id: Option<String>,
}

impl CompiledIpConfig {
    /// Create a new compiled IP config
    pub fn new(skb_path: impl Into<String>) -> Self {
        Self {
            skb_path: skb_path.into(),
            encrypted: false,
            key_id: None,
        }
    }

    /// Create an encrypted compiled IP config
    pub fn encrypted(skb_path: impl Into<String>, key_id: Option<String>) -> Self {
        Self {
            skb_path: skb_path.into(),
            encrypted: true,
            key_id,
        }
    }
}

// ============================================================================
// Power Intent Configuration
// ============================================================================

/// Power domain identifier (mirrors ClockDomainId pattern)
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Serialize, Deserialize)]
pub struct PowerDomainId(pub u32);

/// Power domain type - specifies power management characteristics
#[derive(Debug, Clone, Copy, PartialEq, Eq, Default, Serialize, Deserialize)]
pub enum PowerDomainType {
    /// Always-on domain - cannot be power-gated
    #[default]
    AlwaysOn,
    /// Switchable domain - can be fully powered off
    Switchable,
    /// Retention domain - retains state during power-down
    Retention,
}

/// Power domain in HIR (mirrors HirClockDomain pattern)
///
/// Power domains use Rust-style lifetimes like clock domains:
/// ```text
/// power_domains {
///     'always_on: AlwaysOn,
///     'core: Switchable { supply: VDD_CORE },
///     'mem: Retention { supply: VDD_MEM },
/// }
/// ```
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct HirPowerDomain {
    /// Power domain identifier
    pub id: PowerDomainId,
    /// Power domain name (e.g., "core" from lifetime 'core)
    pub name: String,
    /// Domain type (AlwaysOn, Switchable, Retention)
    pub domain_type: PowerDomainType,
    /// Supply network name (e.g., VDD_CORE)
    pub supply: Option<String>,
    /// Voltage in millivolts (e.g., 900 for 0.9V)
    pub voltage_mv: Option<u32>,
}

/// A top-level power-domain declaration (spec §20.1 implemented subset).
///
/// ```text
/// power_domain vreg_main: external;
/// power_domain vdd_core = regulated(vreg_main, macro = u_ldo_core,
///                                   states = { on: 0.9V, ret: 0.6V, off });
/// power_domain vdd_gpu  = switched(vdd_core, on_when = !pmu.gpu_sleep,
///                                  ack_on = pmu.gpu_ack);
/// ```
///
/// The supply tree these declarations form is the basis of the
/// dependent-failure (CCF) independence check: two domains are
/// independent iff their ancestor chains are disjoint.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct HirPowerDomainDecl {
    /// Domain name (referenced by `#[power_domain(name)]`)
    pub name: String,
    /// How the domain's supply is derived
    pub derivation: HirPowerDerivation,
    /// Declared supply states (empty means always-on at unspecified voltage)
    pub states: Vec<HirPowerState>,
    /// Source span for diagnostics
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub span: Option<crate::span::SourceSpan>,
}

/// How a declared power domain's supply is produced.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub enum HirPowerDerivation {
    /// A chip supply port; regulation is off-die (board/PMIC)
    External,
    /// New voltage from an on-die regulator referenced as a black-box macro
    Regulated {
        parent: String,
        /// Instance name of the regulator hard macro (analog IP); the
        /// language never models regulation itself
        macro_name: Option<String>,
    },
    /// Same voltage as the parent, gated by power-switch cells
    Switched {
        parent: String,
        /// Boolean control: switch is ON when this (optionally negated)
        /// signal path is true. Polarity is expressed by negation, not a flag.
        on_when: Option<HirPowerCtrl>,
        /// Acknowledge: high when the domain is up (optionally negated)
        ack_on: Option<HirPowerCtrl>,
    },
}

/// The system power state table (spec §18): the set of LEGAL cross-domain
/// state combinations. `power_states { run = { vdd_core: on, vdd_gpu: on },
/// sleep = { vdd_core: ret, vdd_gpu: off } }`. Drives the ancestry
/// legality check and full PST-liveness for switch controls.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct HirPowerStatesDecl {
    pub states: Vec<HirSystemPowerState>,
    /// Legal transitions between system states (`transitions = { run ->
    /// idle, ... }`). Empty means no transition graph is declared and
    /// liveness falls back to the conservative all-states rule.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub transitions: Vec<(String, String)>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub span: Option<crate::span::SourceSpan>,
}

/// One named system power state: an assignment of a supply state to each
/// participating domain.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct HirSystemPowerState {
    pub name: String,
    /// (domain name, domain-state name) pairs
    pub assignments: Vec<(String, String)>,
}

/// An optionally-negated hierarchical signal reference used as switch
/// control/ack (`!pmu.gpu_sleep`). Recorded structurally in this phase;
/// resolution-based checks (no-self-power, PST-liveness) are future work.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct HirPowerCtrl {
    pub path: Vec<String>,
    pub inverted: bool,
}

/// A declared supply state of a power domain (`on: 0.9V`, `off`).
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct HirPowerState {
    pub name: String,
    /// Voltage in millivolts; None for `off`
    pub voltage_mv: Option<u32>,
}

/// Signal power configuration (from #[retention], #[isolation], #[pdc] attributes)
///
/// # Usage Examples
/// ```text
/// // Retention - state preserved during power-down
/// #[retention]
/// signal saved_state<'mem>: bit[32]
///
/// // Isolation - explicit clamp value for domain crossing
/// #[isolation(clamp = low, enable = iso_en)]
/// signal isolated_data<'io>: bit[32]
///
/// // Power domain crossing (mirrors CDC syntax)
/// #[pdc(from = 'core, to = 'io, isolation = clamp_low)]
/// signal cross_domain: bit[32]
///
/// // Level shifter for voltage domain crossing
/// #[level_shift(from = 'core, to = 'io)]
/// signal shifted_signal: bit[16]
/// ```
#[derive(Debug, Clone, Default, Serialize, Deserialize)]
pub struct PowerConfig {
    /// Power domain this signal belongs to (resolved from lifetime)
    pub domain: Option<PowerDomainId>,
    /// Power domain name (from #[power('domain)] or #[pdc(from = 'domain)])
    /// Used for safety analysis before ID resolution
    pub domain_name: Option<String>,
    /// Retention configuration
    pub retention: Option<RetentionConfig>,
    /// Isolation configuration
    pub isolation: Option<IsolationConfig>,
    /// Level shifter configuration
    pub level_shift: Option<LevelShiftConfig>,
}

/// Retention configuration for signals in retention domains
#[derive(Debug, Clone, Default, Serialize, Deserialize)]
pub struct RetentionConfig {
    /// Retention strategy
    pub strategy: RetentionStrategy,
    /// Save signal name (optional, auto-generated if not specified)
    pub save_signal: Option<String>,
    /// Restore signal name (optional, auto-generated if not specified)
    pub restore_signal: Option<String>,
}

/// Retention strategy for preserving state during power-down
#[derive(Debug, Clone, Copy, PartialEq, Eq, Default, Serialize, Deserialize)]
pub enum RetentionStrategy {
    /// Compiler chooses optimal strategy
    #[default]
    Auto,
    /// Balloon latch technique
    BalloonLatch,
    /// Shadow register technique
    ShadowRegister,
}

/// Isolation configuration for cross-domain signals
#[derive(Debug, Clone, Default, Serialize, Deserialize)]
pub struct IsolationConfig {
    /// Isolation clamp value
    pub clamp: IsolationClamp,
    /// Isolation enable signal name (optional)
    pub enable_signal: Option<String>,
    /// Isolation enable polarity (true = active high)
    pub active_high: bool,
}

/// Isolation clamp type for powered-down domain outputs
#[derive(Debug, Clone, Copy, PartialEq, Eq, Default, Serialize, Deserialize)]
pub enum IsolationClamp {
    /// Clamp output to 0
    #[default]
    Low,
    /// Clamp output to 1
    High,
    /// Hold last value (latch)
    Latch,
}

/// Level shifter configuration for voltage domain crossings
#[derive(Debug, Clone, Default, Serialize, Deserialize)]
pub struct LevelShiftConfig {
    /// Source domain name (from lifetime like 'core)
    pub from_domain: Option<String>,
    /// Destination domain name (from lifetime like 'io)
    pub to_domain: Option<String>,
    /// Level shifter type
    pub shifter_type: LevelShifterType,
}

/// Level shifter type for voltage domain crossings
#[derive(Debug, Clone, Copy, PartialEq, Eq, Default, Serialize, Deserialize)]
pub enum LevelShifterType {
    /// Compiler infers direction based on voltage specs
    #[default]
    Auto,
    /// Low voltage to high voltage shifter
    LowToHigh,
    /// High voltage to low voltage shifter
    HighToLow,
}

impl PowerConfig {
    /// Create an empty power config
    pub fn new() -> Self {
        Self::default()
    }

    /// Check if this config has any power intent specified
    pub fn has_power_intent(&self) -> bool {
        self.domain.is_some()
            || self.retention.is_some()
            || self.isolation.is_some()
            || self.level_shift.is_some()
    }
}

impl RetentionConfig {
    /// Create a basic retention config with auto strategy
    pub fn new() -> Self {
        Self::default()
    }

    /// Create a retention config with specified strategy
    pub fn with_strategy(strategy: RetentionStrategy) -> Self {
        Self {
            strategy,
            ..Default::default()
        }
    }
}

impl IsolationConfig {
    /// Create an isolation config with low clamp
    pub fn clamp_low() -> Self {
        Self {
            clamp: IsolationClamp::Low,
            active_high: true,
            ..Default::default()
        }
    }

    /// Create an isolation config with high clamp
    pub fn clamp_high() -> Self {
        Self {
            clamp: IsolationClamp::High,
            active_high: true,
            ..Default::default()
        }
    }

    /// Create an isolation config with latch behavior
    pub fn latch() -> Self {
        Self {
            clamp: IsolationClamp::Latch,
            active_high: true,
            ..Default::default()
        }
    }
}

// ============================================================================
// Safety Configuration (ISO 26262 Support)
// ============================================================================

/// Safety configuration for signals and instances (from #[implements(...)] attribute)
/// When present, indicates this element implements a safety mechanism from a safety_goal.
///
/// Example:
/// ```skalp
/// #[implements(BrakingSafety::SensorVoting)]
/// signal voted_pressure: bit[12] = median(pressure_a, pressure_b, pressure_c);
///
/// #[implements(BrakingSafety::DataIntegrity)]
/// let crc = Crc8Checker { ... }
/// ```
#[derive(Debug, Clone, Default, Serialize, Deserialize)]
pub struct SafetyConfig {
    /// Safety goal name being implemented (e.g., "BrakingSafety")
    pub goal: Option<String>,
    /// Mechanism name within the goal (e.g., "SensorVoting", "DataIntegrity")
    pub mechanism: Option<String>,
    /// Full implements path (e.g., "BrakingSafety::SensorVoting")
    pub implements_path: Option<String>,
    /// ASIL level override (if specified)
    pub asil_override: Option<String>,
    /// Custom diagnostic coverage override (measured value)
    pub dc_override: Option<f64>,
    /// Custom latent coverage override (measured value)
    pub lc_override: Option<f64>,
}

impl SafetyConfig {
    /// Create an empty safety config
    pub fn new() -> Self {
        Self::default()
    }

    /// Create a safety config with implements path
    pub fn implements(path: &str) -> Self {
        let parts: Vec<&str> = path.split("::").collect();
        let (goal, mechanism) = if parts.len() >= 2 {
            (Some(parts[0].to_string()), Some(parts[1..].join("::")))
        } else {
            (Some(path.to_string()), None)
        };

        Self {
            goal,
            mechanism,
            implements_path: Some(path.to_string()),
            ..Default::default()
        }
    }

    /// Check if this config has any safety annotation
    pub fn has_safety_annotation(&self) -> bool {
        self.implements_path.is_some() || self.goal.is_some()
    }

    /// Get the full implements path
    pub fn get_implements_path(&self) -> Option<&str> {
        self.implements_path.as_deref()
    }
}

/// Generate block mode - controls elaboration behavior
#[derive(Debug, Clone, Copy, PartialEq, Eq, Default, Serialize, Deserialize)]
pub enum GenerateMode {
    /// Elaborate mode (default): Expand generate blocks at compile time
    #[default]
    Elaborate,
    /// Preserve mode: Keep generate blocks for Verilog output
    Preserve,
}

/// Generate for statement in HIR
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct HirGenerateFor {
    /// Iterator variable name
    pub iterator: String,
    /// Iterator variable ID
    pub iterator_var_id: VariableId,
    /// Range to iterate over
    pub range: HirRange,
    /// Body items (signals, instances, event blocks, etc.)
    pub body: HirGenerateBody,
    /// Generate mode (elaborate or preserve)
    pub mode: GenerateMode,
}

/// Generate if statement in HIR
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct HirGenerateIf {
    /// Condition expression (must be compile-time constant for elaborate mode)
    pub condition: HirExpression,
    /// Then body items
    pub then_body: HirGenerateBody,
    /// Else body items (optional)
    pub else_body: Option<HirGenerateBody>,
    /// Generate mode (elaborate or preserve)
    pub mode: GenerateMode,
}

/// Generate match statement in HIR
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct HirGenerateMatch {
    /// Expression being matched (must be compile-time constant for elaborate mode)
    pub expr: HirExpression,
    /// Match arms
    pub arms: Vec<HirGenerateArm>,
    /// Generate mode (elaborate or preserve)
    pub mode: GenerateMode,
}

/// Generate match arm in HIR
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct HirGenerateArm {
    /// Pattern
    pub pattern: HirPattern,
    /// Body items
    pub body: HirGenerateBody,
}

/// Body of a generate block containing declarations and statements
#[derive(Debug, Clone, Serialize, Deserialize, Default)]
pub struct HirGenerateBody {
    /// Signals declared in the generate block
    pub signals: Vec<HirSignal>,
    /// Variables declared in the generate block
    pub variables: Vec<HirVariable>,
    /// Constants declared in the generate block
    pub constants: Vec<HirConstant>,
    /// Child instances declared in the generate block
    pub instances: Vec<HirInstance>,
    /// Event blocks (on rising/falling edge)
    pub event_blocks: Vec<HirEventBlock>,
    /// Continuous assignments (using HirAssignment)
    pub assignments: Vec<HirAssignment>,
    /// Nested generate statements
    pub generate_stmts: Vec<HirStatement>,
}

/// Let statement in HIR - local variable binding
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct HirLetStatement {
    /// Variable identifier
    pub id: VariableId,
    /// Variable name
    pub name: String,
    /// Whether the binding is mutable (let mut)
    pub mutable: bool,
    /// Variable type
    pub var_type: HirType,
    /// Initializer expression
    pub value: HirExpression,
    /// TRIAGE #7: true ONLY for compiler-synthesized placeholder bindings —
    /// a bare `signal x: T;` in a trait-method body lowered to `let x = 0`
    /// whose value comes from an entity output, not the initializer. MIR
    /// skips the initializing assignment for these. User-written
    /// `let x = 0` keeps its assignment (the old heuristic keyed on the
    /// literal 0 value and silently dropped it).
    #[serde(default)]
    pub is_placeholder: bool,
}

/// Match statement in HIR
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct HirMatchStatement {
    /// Expression being matched
    pub expr: HirExpression,
    /// Match arms
    pub arms: Vec<HirMatchArm>,
    /// Mux style hint from intent/attribute (defaults to Priority)
    #[serde(default)]
    pub mux_style: MuxStyle,
}

/// Match arm in HIR
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct HirMatchArm {
    /// Pattern
    pub pattern: HirPattern,
    /// Optional guard expression (for `pattern if condition` syntax)
    pub guard: Option<HirExpression>,
    /// Statements
    pub statements: Vec<HirStatement>,
}

/// Flow statement in HIR
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct HirFlowStatement {
    /// Pipeline stages
    pub pipeline: HirFlowPipeline,
}

/// Flow pipeline in HIR
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct HirFlowPipeline {
    /// Starting stage
    pub start: HirPipelineStage,
    /// Subsequent stages
    pub stages: Vec<HirPipelineStage>,
}

/// Pipeline stage in HIR
#[derive(Debug, Clone, Serialize, Deserialize)]
pub enum HirPipelineStage {
    /// Expression stage
    Expression(HirExpression),
    /// Block stage with statements
    Block(Vec<HirStatement>),
}

/// Barrier statement for NCL pipeline stage boundaries
/// In NCL circuits, barriers define completion detection points
/// where all signals must transition through NULL before proceeding
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct HirBarrier {
    /// Unique identifier for this barrier (stage number)
    pub stage_id: u32,
    /// Source location span
    pub span: Option<SourceSpan>,
}

/// Expressions in HIR
#[derive(Debug, Clone, Serialize, Deserialize)]
pub enum HirExpression {
    Literal(HirLiteral),
    Signal(SignalId),
    Port(PortId),
    Variable(VariableId),
    Constant(ConstantId),
    GenericParam(String), // Generic parameter reference (e.g., WIDTH, DEPTH)
    Binary(HirBinaryExpr),
    Unary(HirUnaryExpr),
    Call(HirCallExpr),
    Index(Box<HirExpression>, Box<HirExpression>),
    Range(Box<HirExpression>, Box<HirExpression>, Box<HirExpression>),
    FieldAccess {
        base: Box<HirExpression>,
        field: String,
    },
    EnumVariant {
        enum_type: String,
        variant: String,
    },
    AssociatedConstant {
        type_name: String,
        constant_name: String,
    },
    ArrayRepeat {
        value: Box<HirExpression>,
        count: Box<HirExpression>,
    },
    Concat(Vec<HirExpression>),
    Ternary {
        condition: Box<HirExpression>,
        true_expr: Box<HirExpression>,
        false_expr: Box<HirExpression>,
    },
    StructLiteral(HirStructLiteral),
    /// Tuple literal expression
    /// Example: (result, valid, error_code)
    TupleLiteral(Vec<HirExpression>),
    /// Array literal expression
    /// Example: [1, 2, 3, 4]
    ArrayLiteral(Vec<HirExpression>),
    If(HirIfExpr),
    Match(HirMatchExpr),
    Cast(HirCastExpr),
    /// Block expression with statements and a final expression value
    /// Example: { let x = 10; x + 5 } evaluates to 15
    Block {
        statements: Vec<HirStatement>,
        result_expr: Box<HirExpression>,
    },
}

/// Type cast expression in HIR
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct HirCastExpr {
    /// Expression to cast
    pub expr: Box<HirExpression>,
    /// Target type
    pub target_type: HirType,
}

/// Match expression in HIR
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct HirMatchExpr {
    /// Expression to match on
    pub expr: Box<HirExpression>,
    /// Match arms
    pub arms: Vec<HirMatchArmExpr>,
    /// Mux style hint from intent/attribute (defaults to Priority)
    #[serde(default)]
    pub mux_style: MuxStyle,
}

/// Match arm for match expressions (contains expressions, not statements)
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct HirMatchArmExpr {
    /// Pattern
    pub pattern: HirPattern,
    /// Optional guard expression
    pub guard: Option<HirExpression>,
    /// Arm expression (value of this arm)
    pub expr: HirExpression,
}

/// Literals in HIR
#[derive(Debug, Clone, Serialize, Deserialize)]
pub enum HirLiteral {
    Integer(u64),
    Boolean(bool),
    Float(f64),
    String(String),
    BitVector(Vec<bool>),
}

/// Binary expression in HIR
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct HirBinaryExpr {
    /// Left operand
    pub left: Box<HirExpression>,
    /// Operator
    pub op: HirBinaryOp,
    /// Right operand
    pub right: Box<HirExpression>,
    /// Whether this operation uses a trait implementation (e.g., impl Add for fp32)
    /// This is set during HIR building when trait resolution succeeds.
    /// Used by the inlining heuristic to count trait operations as complex calls.
    #[serde(default)]
    pub is_trait_op: bool,
    /// Implementation style hint from `#[impl_style::primitive]` attribute.
    /// When `Primitive`, bypasses stdlib trait resolution and maps directly to hardware.
    /// When `Auto` (default), the compiler decides based on context:
    ///   - async entity: resolves to stdlib (barriers = NCL completion points)
    ///   - sync entity: may use stdlib or primitive depending on width/context
    #[serde(default)]
    pub impl_style: ImplStyle,
}

/// Binary operators in HIR
#[derive(Debug, Clone, Serialize, Deserialize)]
pub enum HirBinaryOp {
    Add,
    WidenAdd,
    Sub,
    Mul,
    Div,
    Mod,
    And,
    Or,
    Xor,
    Equal,
    NotEqual,
    Less,
    LessEqual,
    Greater,
    GreaterEqual,
    LogicalAnd,
    LogicalOr,
    LeftShift,
    RightShift,
}

impl HirBinaryOp {
    /// Returns the trait name for this operator (e.g., Add -> "Add", Less -> "PartialOrd")
    /// Used for trait-based operator resolution
    pub fn to_trait_name(&self) -> Option<&'static str> {
        match self {
            HirBinaryOp::Add => Some("Add"),
            HirBinaryOp::WidenAdd => None, // Hardware-specific, no trait resolution
            HirBinaryOp::Sub => Some("Sub"),
            HirBinaryOp::Mul => Some("Mul"),
            HirBinaryOp::Div => Some("Div"),
            HirBinaryOp::Less
            | HirBinaryOp::LessEqual
            | HirBinaryOp::Greater
            | HirBinaryOp::GreaterEqual => Some("PartialOrd"),
            HirBinaryOp::Equal | HirBinaryOp::NotEqual => Some("PartialEq"),
            // Bitwise and logical ops don't have trait-based resolution yet
            _ => None,
        }
    }

    /// Returns the method name for this operator (e.g., Add -> "add", Less -> "lt")
    /// Used for trait-based operator resolution
    pub fn to_method_name(&self) -> Option<&'static str> {
        match self {
            HirBinaryOp::Add => Some("add"),
            HirBinaryOp::Sub => Some("sub"),
            HirBinaryOp::Mul => Some("mul"),
            HirBinaryOp::Div => Some("div"),
            HirBinaryOp::Less => Some("lt"),
            HirBinaryOp::LessEqual => Some("le"),
            HirBinaryOp::Greater => Some("gt"),
            HirBinaryOp::GreaterEqual => Some("ge"),
            HirBinaryOp::Equal => Some("eq"),
            HirBinaryOp::NotEqual => Some("ne"),
            // Bitwise and logical ops don't have trait-based resolution yet
            _ => None,
        }
    }
}

/// Unary expression in HIR
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct HirUnaryExpr {
    /// Operator
    pub op: HirUnaryOp,
    /// Operand
    pub operand: Box<HirExpression>,
}

/// Unary operators in HIR
#[derive(Debug, Clone, Serialize, Deserialize)]
pub enum HirUnaryOp {
    Not,
    Negate,
    BitwiseNot,
    /// Reduction AND (&array) - ANDs all bits together
    AndReduce,
    /// Reduction OR (|array) - ORs all bits together
    OrReduce,
    /// Reduction XOR (^array) - XORs all bits together
    XorReduce,
}

/// Function call in HIR
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct HirCallExpr {
    /// Function name
    pub function: String,
    /// Type arguments for generic functions (Phase 1)
    /// Example: func::<T, U>(args) has type_args = [T, U]
    pub type_args: Vec<HirType>,
    /// Named type arguments for generic functions
    /// Example: func::<W: 32>(args) has named_type_args = {"W": Nat(32)}
    pub named_type_args: IndexMap<String, HirType>,
    /// Arguments
    pub args: Vec<HirExpression>,
    /// Implementation style hint from `#[impl_style::parallel]` attribute
    /// Controls which implementation variant is selected for this call
    pub impl_style: ImplStyle,
}

/// Struct literal in HIR
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct HirStructLiteral {
    /// Struct type name
    pub type_name: String,
    /// Generic arguments (e.g., for `FpAdd<IEEE754_32>`, this contains the IEEE754_32 expression)
    #[serde(default)]
    pub generic_args: Vec<HirExpression>,
    /// Field initializations
    pub fields: Vec<HirStructFieldInit>,
}

/// Struct field initialization in HIR
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct HirStructFieldInit {
    /// Field name
    pub name: String,
    /// Field value
    pub value: HirExpression,
}

/// If expression in HIR
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct HirIfExpr {
    /// Condition
    pub condition: Box<HirExpression>,
    /// Then expression
    pub then_expr: Box<HirExpression>,
    /// Else expression
    pub else_expr: Box<HirExpression>,
}

/// Types in HIR
#[derive(Debug, Clone, Serialize, Deserialize)]
pub enum HirType {
    Bit(u32),
    Bool,   // Boolean type (true/false) - distinct from Bit
    String, // String type for testbench messages and debugging (non-synthesizable)
    Logic(u32),
    Int(u32),
    Nat(u32),
    Ncl(u32),                     // NCL dual-rail type (logical width, physical = 2*width)
    Clock(Option<ClockDomainId>), // Clock with optional domain
    Reset {
        polarity: HirResetPolarity,
        clock_domain: Option<ClockDomainId>,
    }, // Reset with polarity and optional domain
    Event,
    Stream(Box<HirType>), // Stream<T> for streaming data with handshaking
    Array(Box<HirType>, u32),
    Custom(String),
    Struct(HirStructType),
    Enum(Box<HirEnumType>),
    Union(HirUnionType),
    // Parameterized types for generics
    BitParam(String),   // bit[WIDTH] where WIDTH is a parameter
    LogicParam(String), // logic[WIDTH] where WIDTH is a parameter
    IntParam(String),   // int[WIDTH] where WIDTH is a parameter
    NatParam(String),   // nat[WIDTH] where WIDTH is a parameter
    NclParam(String),   // ncl<WIDTH> where WIDTH is a parameter
    // Types with const expressions (e.g., bit<SIZE + 1>, nat<clog2(DEPTH)>)
    BitExpr(Box<HirExpression>),
    LogicExpr(Box<HirExpression>),
    IntExpr(Box<HirExpression>),
    NatExpr(Box<HirExpression>),
    NclExpr(Box<HirExpression>), // ncl<EXPR> where EXPR is a const expression
    ArrayExpr(Box<HirType>, Box<HirExpression>), // array<T, SIZE_EXPR>
    // IEEE 754 floating-point types
    Float16, // IEEE 754 half precision (16-bit)
    Float32, // IEEE 754 single precision (32-bit)
    Float64, // IEEE 754 double precision (64-bit)
    // Vector types (SIMD-style packed vectors)
    Vec2(Box<HirType>), // 2-component vector (x, y)
    Vec3(Box<HirType>), // 3-component vector (x, y, z)
    Vec4(Box<HirType>), // 4-component vector (x, y, z, w)

    // Parametric numeric types (from unified type system)
    /// Parametric floating-point type: fp<const F: FloatFormat>
    /// Example: fp<IEEE754_32>, fp<BFLOAT16>
    FpParametric {
        format: Box<HirExpression>, // Const expression evaluating to FloatFormat
    },

    /// Parametric fixed-point type: fixed<const WIDTH: nat, const FRAC: nat, const SIGNED: bool>
    /// Example: fixed<32, 16, true> for Q16.16 fixed-point
    FixedParametric {
        width: Box<HirExpression>,
        frac: Box<HirExpression>,
        signed: Box<HirExpression>,
    },

    /// Parametric integer type: int<const WIDTH: nat, const SIGNED: bool>
    /// Example: int<32, true> for i32, int<64, false> for u64
    IntParametric {
        width: Box<HirExpression>,
        signed: Box<HirExpression>,
    },

    /// Parametric vector type: vec<T, const N: nat>
    /// Example: vec<fp32, 3> for vec3<fp32>
    VecParametric {
        element_type: Box<HirType>,
        dimension: Box<HirExpression>,
    },

    /// Tuple type for multiple return values
    /// Example: (bit[32], bit) for returning (result, valid)
    /// Lowered to anonymous structs during MIR generation
    Tuple(Vec<HirType>),
}

/// Patterns in HIR
#[derive(Debug, Clone, Serialize, Deserialize)]
pub enum HirPattern {
    Literal(HirLiteral),
    Variable(String),
    Wildcard,
    Tuple(Vec<HirPattern>),
    Path(String, String), // enum_name, variant_name for enum matching
    /// Enum variant with payload bindings: State::Transfer(count)
    /// Stores (enum_name, variant_name, [(binding_name, variable_id)])
    TupleVariant(String, String, Vec<(String, VariableId)>),
}

/// Generic parameter in HIR
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct HirGeneric {
    /// Parameter name
    pub name: String,
    /// Parameter type
    pub param_type: HirGenericType,
    /// Default value (for type parameters like WIDTH: nat = 8)
    pub default_value: Option<HirExpression>,
}

/// Generic parameter types
#[derive(Debug, Clone, Serialize, Deserialize)]
pub enum HirGenericType {
    Type,
    /// Type parameter with trait bounds (e.g., T: FloatingPoint + Numeric)
    /// Phase 2: Enables bounded polymorphism for generic functions
    TypeWithBounds(Vec<String>), // trait bound names
    Const(HirType),
    Width,
    ClockDomain, // Clock domain lifetime parameter (from clock<'clk> types)
    /// Power domain lifetime parameter (from entity<'core, 'aon> declarations)
    /// First parameter is default if only one, otherwise signals must specify
    PowerDomain {
        /// True if this is the default power domain for the entity
        is_default: bool,
    },
    Intent, // Intent parameter for HLS optimization
}

impl HirEntity {
    /// Whether the entity is a template that only its specialized copies
    /// make hardware of: it has a type, constant, width or intent
    /// parameter. Clock and power domain lifetimes (`<'clk>`) name domains
    /// of the entity as it stands and are never bound to arguments, so an
    /// entity with only those is hardware itself.
    pub fn is_generic(&self) -> bool {
        self.generics.iter().any(|generic| {
            !matches!(
                generic.param_type,
                HirGenericType::ClockDomain | HirGenericType::PowerDomain { .. }
            )
        })
    }
}

/// Clock domain in HIR
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct HirClockDomain {
    /// Clock domain identifier
    pub id: ClockDomainId,
    /// Clock domain name (e.g., 'clk)
    pub name: String,
    /// Target frequency in Hz (from `'clk: 100MHz` or VHDL `clock_frequency` attribute)
    #[serde(default)]
    pub frequency_hz: Option<u64>,
    /// The clock this one is made from (`'slow: 'fast / 2`): the two keep a
    /// fixed phase, so paths between them are timed
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub derived_from: Option<ClockRelation>,
}

/// A clock made from another by a whole-number ratio.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct ClockRelation {
    /// Name of the domain it is made from
    pub source: String,
    /// Its frequency is the source's times this
    pub multiply: u32,
    /// and divided by this
    pub divide: u32,
}

/// Struct type in HIR
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct HirStructType {
    /// Struct name
    pub name: String,
    /// Struct fields
    pub fields: Vec<HirStructField>,
    /// Packing mode
    pub packed: bool,
}

/// Struct field in HIR
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct HirStructField {
    /// Field name
    pub name: String,
    /// Field type
    pub field_type: HirType,
}

/// Enum type in HIR
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct HirEnumType {
    /// Enum name
    pub name: String,
    /// Enum variants
    pub variants: Vec<HirEnumVariant>,
    /// Base type for enum values
    pub base_type: Box<HirType>,
}

/// Enum variant in HIR
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct HirEnumVariant {
    /// Variant name
    pub name: String,
    /// Variant value (optional, for explicit discriminants)
    pub value: Option<HirExpression>,
    /// Associated data types for tuple variants (e.g., Transfer(bit[3], bit[8]))
    pub associated_data: Option<Vec<HirType>>,
}

/// Union type in HIR
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct HirUnionType {
    /// Union name
    pub name: String,
    /// Union fields
    pub fields: Vec<HirStructField>,
    /// Packing mode
    pub packed: bool,
}

/// Protocol in HIR
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct HirProtocol {
    /// Protocol identifier
    pub id: ProtocolId,
    /// Protocol name
    pub name: String,
    /// Protocol signals
    pub signals: Vec<HirProtocolSignal>,
}

/// Protocol signal in HIR
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct HirProtocolSignal {
    /// Signal name
    pub name: String,
    /// Signal direction
    pub direction: HirProtocolDirection,
    /// Signal type
    pub signal_type: HirType,
}

/// Protocol signal directions (same as port directions)
#[derive(Debug, Clone, Serialize, Deserialize)]
pub enum HirProtocolDirection {
    In,
    Out,
}

/// Intent in HIR
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct HirIntent {
    /// Intent identifier
    pub id: IntentId,
    /// Intent name
    pub name: String,
    /// Intent description
    pub description: String,
    /// Intent constraints
    pub constraints: Vec<HirIntentConstraint>,
}

/// Intent constraint in HIR
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct HirIntentConstraint {
    /// Constraint type
    pub constraint_type: HirConstraintType,
    /// Constraint expression
    pub expr: HirExpression,
}

/// Types of intent constraints
#[derive(Debug, Clone, Serialize, Deserialize)]
pub enum HirConstraintType {
    Timing,
    Power,
    Area,
    Performance,
}

/// Mux style for conditionals and match expressions
/// This determines how conditions are synthesized to hardware muxes
#[derive(Debug, Clone, Copy, PartialEq, Eq, Default, Serialize, Deserialize)]
pub enum MuxStyle {
    /// Priority encoder - cascaded ternary, handles overlapping conditions (default)
    /// Generated as: (c1) ? v1 : ((c2) ? v2 : default)
    #[default]
    Priority,
    /// Parallel one-hot mux - assumes mutually exclusive conditions, shorter critical path
    /// Generated as: ({W{sel==0}} & a) | ({W{sel==1}} & b) | ...
    Parallel,
    /// Compiler analyzes conditions and chooses optimal style
    Auto,
}

/// Pipeline synthesis style - controls register insertion strategy
/// Used with flow { ... |> ... } syntax for pipeline stage control
#[derive(Debug, Clone, Copy, PartialEq, Eq, Default, Serialize, Deserialize)]
pub enum PipelineStyle {
    /// Compiler decides based on timing analysis (default)
    #[default]
    Auto,
    /// Fully combinational - no pipeline registers inserted
    Combinational,
    /// Explicit manual stages - user controls register placement via |> operator
    Manual,
    /// Auto-retiming - compiler inserts registers for target frequency
    Retimed,
}

/// Implementation style - controls which implementation variant is selected for
/// functions that have multiple valid implementations with different area/performance tradeoffs.
/// Applied to function calls to select implementation at the call site.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Default, Serialize, Deserialize)]
pub enum ImplStyle {
    /// Compiler decides based on context and timing constraints (default)
    ///
    /// For arithmetic operators (`+`, `-`, `*`, etc.):
    ///   - async context: resolves to stdlib entity (barriers = NCL completion points)
    ///   - sync clocked context: resolves to stdlib entity (barriers = pipeline registers)
    ///   - sync combinational / small width: uses primitive (direct hardware mapping)
    #[default]
    Auto,
    /// Fully unrolled single-cycle implementation (more area, lower latency)
    /// E.g., popcount32 expands to 32-input OR tree
    Parallel,
    /// Parallel prefix tree implementation (balanced area/latency)
    /// E.g., popcount32 uses adder tree reduction
    Tree,
    /// Multi-cycle iterative implementation (minimal area, higher latency)
    /// E.g., popcount32 generates FSM with counter
    Sequential,
    /// Direct hardware mapping — bypass stdlib, no barriers.
    /// Maps directly to carry chains (add/sub), gate-level (mul), etc.
    /// Used internally by stdlib entities to avoid recursion,
    /// and by users who need raw single-cycle combinational operators.
    Primitive,
}

/// Requirement in HIR
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct HirRequirement {
    /// Requirement identifier
    pub id: RequirementId,
    /// Requirement name
    pub name: String,
    /// Requirement description
    pub description: String,
    /// Verification method
    pub verification: HirVerificationMethod,
}

/// Verification methods for requirements
#[derive(Debug, Clone, Serialize, Deserialize)]
pub enum HirVerificationMethod {
    Simulation,
    FormalVerification,
    Testing,
    Review,
}

// ID types for strong typing
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Serialize, Deserialize)]
pub struct EntityId(pub u32);

impl EntityId {
    /// BUG #232: Sentinel value for global impl (module-level constants).
    /// Using u32::MAX avoids collision with real entity IDs which start at 0.
    pub const GLOBAL_IMPL: EntityId = EntityId(u32::MAX);
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Serialize, Deserialize)]
pub struct PortId(pub u32);

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Serialize, Deserialize)]
pub struct SignalId(pub u32);

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Serialize, Deserialize)]
pub struct VariableId(pub u32);

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Serialize, Deserialize)]
pub struct ConstantId(pub u32);

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Serialize, Deserialize)]
pub struct FunctionId(pub u32);

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Serialize, Deserialize)]
pub struct BlockId(pub u32);

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Serialize, Deserialize)]
pub struct AssignmentId(pub u32);

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Serialize, Deserialize)]
pub struct ProtocolId(pub u32);

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Serialize, Deserialize)]
pub struct IntentId(pub u32);

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Serialize, Deserialize)]
pub struct RequirementId(pub u32);

/// Instance identifier
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Serialize, Deserialize)]
pub struct InstanceId(pub u32);

/// Clock domain identifier
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Serialize, Deserialize)]
pub struct ClockDomainId(pub u32);

/// Assertion identifier
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Serialize, Deserialize)]
pub struct AssertionId(pub u32);

/// Cover identifier
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Serialize, Deserialize)]
pub struct CoverId(pub u32);

/// For loop identifier
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Serialize, Deserialize)]
pub struct ForLoopId(pub u32);

/// HIR builder for converting AST to HIR
pub struct HirBuilder {
    /// Next entity ID
    next_entity_id: u32,
    /// Next port ID
    next_port_id: u32,
    /// Next signal ID
    next_signal_id: u32,
    /// Next variable ID
    next_variable_id: u32,
    /// Next constant ID
    next_constant_id: u32,
    /// Next function ID
    next_function_id: u32,
    /// Next block ID
    next_block_id: u32,
    /// Next assignment ID
    next_assignment_id: u32,
    /// Next protocol ID
    next_protocol_id: u32,
    /// Next intent ID
    next_intent_id: u32,
    /// Next requirement ID
    next_requirement_id: u32,
    /// Next instance ID
    next_instance_id: u32,
    /// Next clock domain ID
    next_clock_domain_id: u32,
    /// Next assertion ID
    next_assertion_id: u32,
    /// Next cover ID
    next_cover_id: u32,
    /// Next module ID
    next_module_id: u32,
    /// Next import ID
    next_import_id: u32,
    /// Next for loop ID
    next_for_loop_id: u32,
}

impl HirBuilder {
    /// Create a new HIR builder
    pub fn new() -> Self {
        Self {
            next_entity_id: 0,
            next_port_id: 0,
            next_signal_id: 0,
            next_variable_id: 0,
            next_constant_id: 0,
            next_function_id: 0,
            next_block_id: 0,
            next_assignment_id: 0,
            next_protocol_id: 0,
            next_intent_id: 0,
            next_requirement_id: 0,
            next_instance_id: 0,
            next_clock_domain_id: 0,
            next_assertion_id: 0,
            next_cover_id: 0,
            next_module_id: 0,
            next_import_id: 0,
            next_for_loop_id: 0,
        }
    }

    /// Generate a new for loop ID
    pub fn next_for_loop_id(&mut self) -> ForLoopId {
        let id = ForLoopId(self.next_for_loop_id);
        self.next_for_loop_id += 1;
        id
    }

    /// Build HIR from AST
    pub fn build(&mut self, _source_file: &SourceFile) -> Hir {
        // Stub implementation - will be expanded in Week 4
        Hir {
            name: "main".to_string(),
            power_domain_decls: Vec::new(),
            power_states_decl: None,
            boards: Vec::new(),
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
            safety_definitions: ModuleSafetyDefinitions::default(),
            unresolved_instances: Vec::new(),
            main_entity_names: Vec::new(),
        }
    }

    /// Generate next entity ID
    fn next_entity_id(&mut self) -> EntityId {
        let id = EntityId(self.next_entity_id);
        self.next_entity_id += 1;
        id
    }

    /// Generate next port ID
    fn next_port_id(&mut self) -> PortId {
        let id = PortId(self.next_port_id);
        self.next_port_id += 1;
        id
    }

    /// Generate next signal ID
    fn next_signal_id(&mut self) -> SignalId {
        let id = SignalId(self.next_signal_id);
        self.next_signal_id += 1;
        id
    }

    /// Generate next function ID
    fn next_function_id(&mut self) -> FunctionId {
        let id = FunctionId(self.next_function_id);
        self.next_function_id += 1;
        id
    }

    /// Generate next instance ID
    fn next_instance_id(&mut self) -> InstanceId {
        let id = InstanceId(self.next_instance_id);
        self.next_instance_id += 1;
        id
    }

    /// Generate next clock domain ID
    fn next_clock_domain_id(&mut self) -> ClockDomainId {
        let id = ClockDomainId(self.next_clock_domain_id);
        self.next_clock_domain_id += 1;
        id
    }

    /// Generate next assertion ID
    fn next_assertion_id(&mut self) -> AssertionId {
        let id = AssertionId(self.next_assertion_id);
        self.next_assertion_id += 1;
        id
    }

    /// Generate next cover ID
    fn next_cover_id(&mut self) -> CoverId {
        let id = CoverId(self.next_cover_id);
        self.next_cover_id += 1;
        id
    }
}

impl Default for HirBuilder {
    fn default() -> Self {
        Self::new()
    }
}

impl Hir {
    /// Create a new empty HIR
    pub fn new(name: String) -> Self {
        Self {
            name,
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
            safety_definitions: ModuleSafetyDefinitions::default(),
            unresolved_instances: Vec::new(),
            main_entity_names: Vec::new(),
            power_domain_decls: Vec::new(),
            power_states_decl: None,
            boards: Vec::new(),
        }
    }
}

/// Trait definition in HIR
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct HirTraitDefinition {
    /// Trait name
    pub name: String,
    /// Generic parameters
    pub generics: Vec<HirGeneric>,
    /// Trait methods
    pub methods: Vec<HirTraitMethod>,
    /// Associated types
    pub associated_types: Vec<HirTraitAssociatedType>,
    /// Associated constants
    pub associated_constants: Vec<HirTraitAssociatedConst>,
}

/// Target for trait implementation (entity or type)
#[derive(Debug, Clone, Serialize, Deserialize)]
pub enum TraitImplTarget {
    /// Implementation for an entity
    Entity(EntityId),
    /// Implementation for a type (e.g., impl Trait for nat[32])
    Type(HirType),
}

/// Trait implementation in HIR
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct HirTraitImplementation {
    /// Trait name being implemented
    pub trait_name: String,
    /// Target (entity or type)
    pub target: TraitImplTarget,
    /// Generic parameters on the impl block (e.g., `impl<const N: usize> Mul for bit<N>`)
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub generics: Vec<HirGeneric>,
    /// Method implementations
    pub method_implementations: Vec<HirTraitMethodImpl>,
    /// Type implementations
    pub type_implementations: Vec<HirTraitTypeImpl>,
    /// Constant implementations
    pub const_implementations: Vec<HirTraitConstImpl>,
}

/// Trait method definition
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct HirTraitMethod {
    /// Method name
    pub name: String,
    /// Method parameters
    pub parameters: Vec<HirParameter>,
    /// Return type
    pub return_type: Option<HirType>,
    /// Default implementation
    pub default_implementation: Option<Vec<HirStatement>>,
}

/// Method parameter
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct HirParameter {
    /// Parameter name
    pub name: String,
    /// Parameter type
    pub param_type: HirType,
    /// Default value
    pub default_value: Option<HirExpression>,
}

/// Trait associated type
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct HirTraitAssociatedType {
    /// Type name
    pub name: String,
    /// Type bounds
    pub bounds: Vec<String>,
    /// Default type
    pub default_type: Option<HirType>,
}

/// Trait associated constant
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct HirTraitAssociatedConst {
    /// Constant name
    pub name: String,
    /// Constant type
    pub const_type: HirType,
    /// Default value
    pub default_value: Option<HirExpression>,
}

/// Trait method implementation
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct HirTraitMethodImpl {
    /// Method name
    pub name: String,
    /// Implementation body
    pub body: Vec<HirStatement>,
}

/// Trait type implementation
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct HirTraitTypeImpl {
    /// Type name
    pub name: String,
    /// Type implementation
    pub implementation: HirType,
}

/// Trait constant implementation
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct HirTraitConstImpl {
    /// Constant name
    pub name: String,
    /// Constant value
    pub value: HirExpression,
}

/// Type alias in HIR
///
/// Represents a named alias for an existing type.
///
/// Example:
/// ```skalp
/// pub type Vec3 = vec3<fp32>;
/// pub type Matrix4x4 = [[fp32; 4]; 4];
/// ```
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct HirTypeAlias {
    /// Type alias name
    pub name: String,
    /// Visibility
    pub visibility: HirVisibility,
    /// Generic parameters
    pub generics: Vec<HirGeneric>,
    /// Target type (what this alias resolves to)
    pub target_type: HirType,
}

/// Entity alias declaration in HIR
///
/// Creates an alias for a generic entity instantiation, avoiding the need
/// to redeclare all ports. Commonly used for test configurations.
///
/// Example:
/// ```skalp
/// pub entity DabController_FastSim = DabBatteryController::<1000, 1000, 10000>;
/// ```
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct HirEntityAlias {
    /// Entity alias name
    pub name: String,
    /// Visibility
    pub visibility: HirVisibility,
    /// Whether this is an async (NCL) entity alias
    pub is_async: bool,
    /// Target entity type (the entity being aliased)
    pub target_type: HirType,
    /// Generic arguments for the target entity (const generic values)
    pub generic_args: Vec<HirExpression>,
    /// Source location span (for error reporting)
    pub span: Option<SourceSpan>,
}

/// Distinct type declaration in HIR (newtype pattern)
///
/// Creates a new type with the same representation as the base type,
/// but is not implicitly convertible. Requires explicit `as` cast.
///
/// Example:
/// ```skalp
/// pub distinct fp32 = bit[32];
/// pub distinct celsius = fp32;
/// ```
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct HirDistinctType {
    /// Distinct type name
    pub name: String,
    /// Visibility
    pub visibility: HirVisibility,
    /// Generic parameters
    pub generics: Vec<HirGeneric>,
    /// Base type (the underlying representation)
    pub base_type: HirType,
}

/// User-defined type definition in HIR
///
/// Represents a struct, enum, or union type definition that can be imported.
///
/// Example:
/// ```skalp
/// pub struct Vec3 {
///     pub x: fp32,
///     pub y: fp32,
///     pub z: fp32
/// }
/// ```
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct HirUserDefinedType {
    /// Type name
    pub name: String,
    /// Visibility
    pub visibility: HirVisibility,
    /// The actual type definition
    pub type_def: HirType,
}

/// Immediate assertion statement in HIR
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct HirAssertStatement {
    /// Assertion identifier
    pub id: AssertionId,
    /// Condition to assert
    pub condition: HirExpression,
    /// Optional message for assertion failure
    pub message: Option<String>,
    /// Assertion severity level
    pub severity: HirAssertionSeverity,
}

/// Simple assume statement in HIR (verification assumptions)
/// Used for assume!(condition) macro-style assumptions
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct HirAssumeStatement {
    /// Assumption identifier
    pub id: AssertionId,
    /// Condition to assume
    pub condition: HirExpression,
    /// Optional message for assumption
    pub message: Option<String>,
}

/// Immediate cover statement in HIR: `cover!(condition)`
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct HirCoverStatement {
    /// Cover identifier
    pub id: CoverId,
    /// Condition whose occurrence is counted
    pub condition: HirExpression,
    /// Optional message naming the cover point
    pub message: Option<String>,
}

/// Assertion severity levels
#[derive(Debug, Clone, Serialize, Deserialize)]
pub enum HirAssertionSeverity {
    Info,
    Warning,
    Error,
    Fatal,
}

// ============================================================================
// Temporal layer: sequences, properties, concurrent assertions
// ============================================================================

/// A number of clock cycles, or a range of them, as a temporal operator
/// takes it: `##3` is `3..=3`, `##[1:4]` is `1..=4`, `##[1:$]` is one or
/// more with no upper bound (`max: None`)
#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize)]
pub struct HirCycleRange {
    pub min: u32,
    /// `None` for an unbounded range (`$`)
    pub max: Option<u32>,
}

impl HirCycleRange {
    /// Exactly `n` cycles
    pub fn exactly(n: u32) -> Self {
        Self {
            min: n,
            max: Some(n),
        }
    }
}

/// Kind of a sequence repetition
#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize)]
pub enum HirRepetitionKind {
    /// `s[*n]`: `s` matches in `n` consecutive cycles
    Consecutive,
    /// `b[->n]`: the `n`th cycle in which `b` holds, ending there
    Goto,
    /// `b[=n]`: `b` holds in `n` cycles, not necessarily consecutive
    NonConsecutive,
}

/// A sequence: a pattern of boolean conditions over clock cycles
#[derive(Debug, Clone, Serialize, Deserialize)]
pub enum HirSequence {
    /// A boolean condition, matched in one cycle
    Boolean(HirExpression),
    /// `before ##delay after`, or `##delay after` with no `before`
    Delay {
        before: Option<Box<HirSequence>>,
        delay: HirCycleRange,
        after: Box<HirSequence>,
    },
    /// `sequence[*n]`, `[->n]` or `[=n]`
    Repetition {
        sequence: Box<HirSequence>,
        kind: HirRepetitionKind,
        count: HirCycleRange,
    },
    /// `a intersect b`: both match, starting and ending together
    Intersect(Box<HirSequence>, Box<HirSequence>),
    /// `condition throughout sequence`: `condition` holds in every cycle of
    /// the match of `sequence`
    Throughout {
        condition: HirExpression,
        sequence: Box<HirSequence>,
    },
}

/// A property: what a concurrent assertion checks
#[derive(Debug, Clone, Serialize, Deserialize)]
pub enum HirProperty {
    /// The sequence matches
    Sequence(HirSequence),
    /// `antecedent |-> consequent` (`overlapping`: the consequent starts in
    /// the cycle where the antecedent's match ends) or `antecedent |=>
    /// consequent` (it starts in the cycle after)
    Implication {
        antecedent: HirSequence,
        consequent: Box<HirProperty>,
        overlapping: bool,
    },
    /// `a and b`
    And(Box<HirProperty>, Box<HirProperty>),
    /// `a or b`
    Or(Box<HirProperty>, Box<HirProperty>),
    /// `not p`
    Not(Box<HirProperty>),
    /// `always p`: `p` holds from every cycle on
    Always(Box<HirProperty>),
    /// `eventually p`: `p` holds in some later cycle (a strong, unbounded
    /// liveness obligation)
    Eventually(Box<HirProperty>),
    /// `left until right`: `left` holds until `right` does; `strong` also
    /// requires that `right` eventually holds
    Until {
        left: Box<HirProperty>,
        right: Box<HirProperty>,
        strong: bool,
    },
}

/// Clock edge specification for assertions and covergroups
#[derive(Debug, Clone, Serialize, Deserialize)]
pub enum HirClockEdge {
    /// Positive edge (posedge)
    Posedge(HirExpression),
    /// Negative edge (negedge)
    Negedge(HirExpression),
    /// Any edge
    Edge(HirExpression),
}

/// What a concurrent assertion does with its property
#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize)]
pub enum HirAssertionKind {
    /// The property must hold
    Assert,
    /// The property is taken to hold (a constraint for formal tools)
    Assume,
    /// Count or reach the cases where the property holds
    Cover,
}

/// The class a formal block gives a property. Every class is checked the
/// same way; the class says what the property is meant to establish
#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize)]
pub enum HirFormalPropertyType {
    /// `assert property`, `assume property`, `cover property`, `prove`
    Assertion,
    /// `invariant`: holds in every reachable state
    Invariant,
    /// `safety`: something bad never happens
    Safety,
    /// `liveness`: something good eventually happens
    Liveness,
}

/// A concurrent assertion: a clocked property, asserted, assumed or covered
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct HirFormalProperty {
    /// Property identifier
    pub id: FormalPropertyId,
    /// Label of the property, if it has one
    pub name: Option<String>,
    /// Assert, assume or cover
    pub kind: HirAssertionKind,
    /// Class in its formal block
    pub class: HirFormalPropertyType,
    /// Clock the property is sampled on
    pub clock: HirClockEdge,
    /// `disable iff (condition)`: while the condition holds, the property
    /// is not checked
    pub disable_iff: Option<HirExpression>,
    /// The property
    pub property: HirProperty,
    /// `bounded[...]`: depth for bounded model checking
    pub bounds: Option<HirVerificationBounds>,
    /// Message reported when the assertion fails
    pub message: Option<String>,
}

/// Verification bounds for bounded model checking: `bounded[max]` or
/// `bounded[min:max]`
#[derive(Debug, Clone, Copy, Serialize, Deserialize)]
pub struct HirVerificationBounds {
    /// Minimum depth for verification
    pub min_depth: Option<u32>,
    /// Maximum depth for verification
    pub max_depth: u32,
}

/// Formal verification block in HIR: `formal name { ... }`. The concurrent
/// assertions written directly in an implementation are gathered in one
/// block with no name
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct HirFormalBlock {
    /// Block identifier
    pub id: FormalBlockId,
    /// Block name
    pub name: Option<String>,
    /// Properties of the block
    pub properties: Vec<HirFormalProperty>,
}

/// Coverage group definition in HIR
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct HirCovergroup {
    /// Covergroup identifier
    pub id: CovergroupId,
    /// Covergroup name
    pub name: String,
    /// Clock edge the covergroup samples on
    pub sampling_event: HirClockEdge,
    /// Coverage points
    pub coverpoints: Vec<HirCoverpoint>,
    /// Coverage crosses
    pub crosses: Vec<HirCross>,
}

/// Coverage point definition in HIR
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct HirCoverpoint {
    /// Coverpoint identifier
    pub id: CoverpointId,
    /// Coverpoint name: its label, or the signal it covers
    pub name: String,
    /// Expression to cover
    pub expression: HirExpression,
    /// Bins definition (none: one bin for each value)
    pub bins: Vec<HirBins>,
}

/// Bins definition in HIR
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct HirBins {
    /// Bins identifier
    pub id: BinsId,
    /// Bins name
    pub name: String,
    /// Bins type
    pub bins_type: HirBinsType,
    /// How the values are spread over bins
    pub shape: HirBinsShape,
    /// Values and ranges of values the bin counts
    pub values: Vec<HirBinsValue>,
}

/// How the values of a bins declaration are spread over bins
#[derive(Debug, Clone, Serialize, Deserialize)]
pub enum HirBinsShape {
    /// `bins name = ...`: one bin counts every value
    Single,
    /// `bins name[] = ...`: a bin for each value
    PerValue,
    /// `bins name[n] = ...`: the values spread evenly over `n` bins
    Split(HirExpression),
}

/// Types of bins in HIR
#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize)]
pub enum HirBinsType {
    /// Regular bins for coverage
    Regular,
    /// Ignore bins (not counted in coverage)
    Ignore,
    /// Illegal bins (cause error if hit)
    Illegal,
}

/// Bins value specification in HIR
#[derive(Debug, Clone, Serialize, Deserialize)]
pub enum HirBinsValue {
    /// Single value
    Value(HirExpression),
    /// Range of values `[min:max]`, both included
    Range(HirExpression, HirExpression),
    /// Every value no other bin counts (`default`)
    Default,
}

/// Coverage cross definition in HIR
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct HirCross {
    /// Cross identifier
    pub id: CrossId,
    /// Cross name
    pub name: String,
    /// The coverpoints crossed, by name
    pub coverpoints: Vec<String>,
}

impl HirClockEdge {
    /// The clock expression
    pub fn clock(&self) -> &HirExpression {
        match self {
            HirClockEdge::Posedge(e) | HirClockEdge::Negedge(e) | HirClockEdge::Edge(e) => e,
        }
    }

    /// The clock expression, to change
    pub fn clock_mut(&mut self) -> &mut HirExpression {
        match self {
            HirClockEdge::Posedge(e) | HirClockEdge::Negedge(e) | HirClockEdge::Edge(e) => e,
        }
    }
}

impl HirSequence {
    /// Call `f` on every expression of the sequence
    pub fn for_each_expression<'a>(&'a self, f: &mut dyn FnMut(&'a HirExpression)) {
        match self {
            HirSequence::Boolean(e) => f(e),
            HirSequence::Delay { before, after, .. } => {
                if let Some(before) = before {
                    before.for_each_expression(f);
                }
                after.for_each_expression(f);
            }
            HirSequence::Repetition { sequence, .. } => sequence.for_each_expression(f),
            HirSequence::Intersect(a, b) => {
                a.for_each_expression(f);
                b.for_each_expression(f);
            }
            HirSequence::Throughout {
                condition,
                sequence,
            } => {
                f(condition);
                sequence.for_each_expression(f);
            }
        }
    }

    /// Call `f` on every expression of the sequence, to change it
    pub fn for_each_expression_mut(&mut self, f: &mut dyn FnMut(&mut HirExpression)) {
        match self {
            HirSequence::Boolean(e) => f(e),
            HirSequence::Delay { before, after, .. } => {
                if let Some(before) = before {
                    before.for_each_expression_mut(f);
                }
                after.for_each_expression_mut(f);
            }
            HirSequence::Repetition { sequence, .. } => sequence.for_each_expression_mut(f),
            HirSequence::Intersect(a, b) => {
                a.for_each_expression_mut(f);
                b.for_each_expression_mut(f);
            }
            HirSequence::Throughout {
                condition,
                sequence,
            } => {
                f(condition);
                sequence.for_each_expression_mut(f);
            }
        }
    }
}

impl HirProperty {
    /// Call `f` on every expression of the property
    pub fn for_each_expression<'a>(&'a self, f: &mut dyn FnMut(&'a HirExpression)) {
        match self {
            HirProperty::Sequence(s) => s.for_each_expression(f),
            HirProperty::Implication {
                antecedent,
                consequent,
                ..
            } => {
                antecedent.for_each_expression(f);
                consequent.for_each_expression(f);
            }
            HirProperty::And(a, b) | HirProperty::Or(a, b) => {
                a.for_each_expression(f);
                b.for_each_expression(f);
            }
            HirProperty::Not(p) | HirProperty::Always(p) | HirProperty::Eventually(p) => {
                p.for_each_expression(f)
            }
            HirProperty::Until { left, right, .. } => {
                left.for_each_expression(f);
                right.for_each_expression(f);
            }
        }
    }

    /// Call `f` on every expression of the property, to change it
    pub fn for_each_expression_mut(&mut self, f: &mut dyn FnMut(&mut HirExpression)) {
        match self {
            HirProperty::Sequence(s) => s.for_each_expression_mut(f),
            HirProperty::Implication {
                antecedent,
                consequent,
                ..
            } => {
                antecedent.for_each_expression_mut(f);
                consequent.for_each_expression_mut(f);
            }
            HirProperty::And(a, b) | HirProperty::Or(a, b) => {
                a.for_each_expression_mut(f);
                b.for_each_expression_mut(f);
            }
            HirProperty::Not(p) | HirProperty::Always(p) | HirProperty::Eventually(p) => {
                p.for_each_expression_mut(f)
            }
            HirProperty::Until { left, right, .. } => {
                left.for_each_expression_mut(f);
                right.for_each_expression_mut(f);
            }
        }
    }
}

impl HirFormalProperty {
    /// Call `f` on every expression of the assertion: its clock, `disable
    /// iff` condition and property
    pub fn for_each_expression<'a>(&'a self, f: &mut dyn FnMut(&'a HirExpression)) {
        f(self.clock.clock());
        if let Some(disable) = &self.disable_iff {
            f(disable);
        }
        self.property.for_each_expression(f);
    }

    /// Call `f` on every expression of the assertion, to change it
    pub fn for_each_expression_mut(&mut self, f: &mut dyn FnMut(&mut HirExpression)) {
        f(self.clock.clock_mut());
        if let Some(disable) = &mut self.disable_iff {
            f(disable);
        }
        self.property.for_each_expression_mut(f);
    }
}

impl HirCovergroup {
    /// Call `f` on every expression of the covergroup: its sampling clock,
    /// the expressions it covers and the values of its bins
    pub fn for_each_expression<'a>(&'a self, f: &mut dyn FnMut(&'a HirExpression)) {
        f(self.sampling_event.clock());
        for point in &self.coverpoints {
            f(&point.expression);
            for bins in &point.bins {
                if let HirBinsShape::Split(count) = &bins.shape {
                    f(count);
                }
                for value in &bins.values {
                    match value {
                        HirBinsValue::Value(v) => f(v),
                        HirBinsValue::Range(low, high) => {
                            f(low);
                            f(high);
                        }
                        HirBinsValue::Default => {}
                    }
                }
            }
        }
    }

    /// Call `f` on every expression of the covergroup, to change it
    pub fn for_each_expression_mut(&mut self, f: &mut dyn FnMut(&mut HirExpression)) {
        f(self.sampling_event.clock_mut());
        for point in &mut self.coverpoints {
            f(&mut point.expression);
            for bins in &mut point.bins {
                if let HirBinsShape::Split(count) = &mut bins.shape {
                    f(count);
                }
                for value in &mut bins.values {
                    match value {
                        HirBinsValue::Value(v) => f(v),
                        HirBinsValue::Range(low, high) => {
                            f(low);
                            f(high);
                        }
                        HirBinsValue::Default => {}
                    }
                }
            }
        }
    }
}

impl HirImplementation {
    /// Call `f` on every expression of the implementation's formal blocks
    /// and covergroups
    pub fn for_each_verification_expression<'a>(&'a self, f: &mut dyn FnMut(&'a HirExpression)) {
        for block in &self.formal_blocks {
            for property in &block.properties {
                property.for_each_expression(f);
            }
        }
        for group in &self.covergroups {
            group.for_each_expression(f);
        }
    }

    /// Call `f` on every expression of the implementation's formal blocks
    /// and covergroups, to change it
    pub fn for_each_verification_expression_mut(&mut self, f: &mut dyn FnMut(&mut HirExpression)) {
        for block in &mut self.formal_blocks {
            for property in &mut block.properties {
                property.for_each_expression_mut(f);
            }
        }
        for group in &mut self.covergroups {
            group.for_each_expression_mut(f);
        }
    }
}

/// Unique identifiers for coverage constructs
pub type CovergroupId = u32;
pub type CoverpointId = u32;
pub type BinsId = u32;
pub type CrossId = u32;

/// Unique identifiers for formal verification constructs
pub type FormalPropertyId = u32;
pub type FormalBlockId = u32;

// ============================================================================
// Physical Constraints
// ============================================================================

/// Physical constraints for FPGA pin mapping and I/O configuration
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct PhysicalConstraints {
    /// Pin location assignment
    pub pin_location: Option<PinLocation>,
    /// I/O electrical standard (e.g., "LVCMOS33", "LVDS_25")
    pub io_standard: Option<String>,
    /// Drive strength
    pub drive_strength: Option<DriveStrength>,
    /// Slew rate
    pub slew_rate: Option<SlewRate>,
    /// Termination/pull resistor
    pub termination: Option<Termination>,
    /// Schmitt trigger enable
    pub schmitt_trigger: Option<bool>,
    /// I/O bank assignment
    pub bank: Option<u32>,
    /// Differential termination (for LVDS, etc.)
    pub diff_term: Option<bool>,
    /// I/O pad type for ASIC designs
    pub pad_type: Option<PadType>,
    /// Specific pad cell to use (overrides automatic selection)
    pub pad_cell: Option<String>,
    /// LDO configuration (only valid when pad_type is PowerLdo)
    pub ldo_config: Option<LdoConfig>,
    /// Why this output may drive a pin the board's safe list does not include
    #[serde(default)]
    pub drive_override: Option<String>,
    /// A binding to a declared board's pin (`@ Board.pin[hi:lo]`), which
    /// [`crate::boards::resolve_board_bindings`] turns into the pins and
    /// I/O settings above
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub board_pin: Option<BoardPinRef>,
    /// Level of the internal reference this input compares against, for
    /// I/O standards that compare against one (LVSTL): a measurable value
    /// (`vref: "30%"` of the bank's I/O supply, or `vref: "330mV"`), or
    /// the device's own generator code (`vref_code: 49`), which does not
    /// carry over to another device. The backend sets up the generator of
    /// the pin's bank; pins of a bank share it, so they must agree. A
    /// design that trains the level instead drives an `INPUT_REFERENCE`
    /// primitive.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub vref_level: Option<VrefSetting>,
    /// On-die termination of the pad's input, in ohms (`odt: "60ohm"`),
    /// for I/O standards that terminate on the die (LVSTL terminates to
    /// ground). The backend picks the device's setting of that value and
    /// refuses one it does not have.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub odt_ohms: Option<u32>,
    /// When the port's value arrives or is needed, against the clock of its
    /// domain (`input_delay`, `output_delay`, `static`). Timing analysis
    /// constraints (SDC) are written from it.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub timing: Option<PortTiming>,
}

impl PhysicalConstraints {
    /// Constraints that say nothing
    pub fn empty() -> Self {
        Self {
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
            board_pin: None,
            vref_level: None,
            odt_ohms: None,
            timing: None,
        }
    }
}

/// An amount of time in a timing constraint.
#[derive(Debug, Clone, Copy, PartialEq, Serialize, Deserialize)]
pub enum DelayAmount {
    /// A time, in picoseconds (`2ns` is 2000)
    Picoseconds(f64),
    /// A share of the clock's period (`20%` is 0.2)
    ShareOfPeriod(f64),
}

impl DelayAmount {
    /// The time in picoseconds, for a clock of the given period
    pub fn picoseconds(self, period_ps: f64) -> f64 {
        match self {
            Self::Picoseconds(ps) => ps,
            Self::ShareOfPeriod(share) => share * period_ps,
        }
    }

    /// Read `<number><unit>`, the unit one of `ps`, `ns`, `us`, `ms` or `%`.
    pub fn parse(number: f64, unit: &str) -> Result<Self, String> {
        if !number.is_finite() {
            return Err("a delay must be a finite number".to_string());
        }
        match unit {
            "ps" => Ok(Self::Picoseconds(number)),
            "ns" => Ok(Self::Picoseconds(number * 1e3)),
            "us" => Ok(Self::Picoseconds(number * 1e6)),
            "ms" => Ok(Self::Picoseconds(number * 1e9)),
            "%" => Ok(Self::ShareOfPeriod(number / 100.0)),
            "" => Err(format!(
                "a delay needs a unit: a time (`{number}ns`) or a share of the clock period \
                 (`{number}%`)"
            )),
            other => Err(format!(
                "`{other}` is not a unit of a delay: use ps, ns, us, ms, or % of the clock period"
            )),
        }
    }
}

/// How the paths that end at a register are timed, when not in one clock
/// period: declared on the register's signal.
#[derive(Debug, Clone, Copy, PartialEq, Serialize, Deserialize)]
pub enum PathException {
    /// `#[false_path]`: the paths are not timed at all
    FalsePath,
    /// `#[multicycle(N)]`: the register takes a new value at most every
    /// `N` clock periods, so its paths have `N` periods
    Multicycle(u32),
    /// `#[max_delay(3ns)]`: the paths have this long, whatever the clock
    MaxDelay {
        /// The time, in picoseconds
        picoseconds: f64,
    },
}

impl PathException {
    /// The attribute that declares it, as the source spells it
    pub fn attribute(&self) -> String {
        match self {
            Self::FalsePath => "#[false_path]".to_string(),
            Self::Multicycle(cycles) => format!("#[multicycle({cycles})]"),
            Self::MaxDelay { picoseconds } => format!("#[max_delay({picoseconds}ps)]"),
        }
    }
}

/// The delay outside the design on a port's path: the earliest and the
/// latest it can be (`0.5ns..3ns`), equal when one value is given.
#[derive(Debug, Clone, Copy, PartialEq, Serialize, Deserialize)]
pub struct IoDelay {
    pub min: DelayAmount,
    pub max: DelayAmount,
}

impl IoDelay {
    /// The same delay at its earliest and its latest
    pub fn exactly(amount: DelayAmount) -> Self {
        Self {
            min: amount,
            max: amount,
        }
    }
}

/// A port's timing against the clock of its domain.
#[derive(Debug, Clone, Default, PartialEq, Serialize, Deserialize)]
pub struct PortTiming {
    /// How long after the clock edge an input's value arrives
    /// (`input_delay: 2ns`)
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub input_delay: Option<IoDelay>,
    /// How long before the clock edge whatever reads an output needs its
    /// value (`output_delay: 3ns`)
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub output_delay: Option<IoDelay>,
    /// The port does not change while the design runs (`static`), so no
    /// path through it is timed
    #[serde(default)]
    pub is_static: bool,
    /// How long an input's edge takes at the port, in picoseconds
    /// (`input_transition: 0.2ns`): whatever drives the port from
    /// outside is no perfect source. Without it, and with no driving
    /// cell named to the backend, the edge is a clean step.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub input_transition_ps: Option<f64>,
}

/// Parse an on-die termination value: a whole number of ohms with its
/// unit (`"60ohm"`, `"60 ohm"`, `"60Ω"`).
pub fn parse_ohms(text: &str) -> Result<u32, String> {
    let text = text.trim();
    let digits = text
        .strip_suffix("ohm")
        .or_else(|| text.strip_suffix("ohms"))
        .or_else(|| text.strip_suffix('Ω'))
        .ok_or_else(|| format!("odt \"{text}\" needs a unit: ohms, as \"60ohm\""))?;
    digits
        .trim()
        .parse()
        .map_err(|_| format!("odt \"{text}\" is not a whole number of ohms"))
}

/// An input reference level (`vref` / `vref_code` pin settings).
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Serialize, Deserialize)]
pub enum VrefSetting {
    /// A fraction of the bank's I/O supply, in hundredths of a percent
    /// (`"30%"` is 3000), the unit JEDEC gives DRAM reference levels in
    SupplyHundredthsPercent(u32),
    /// An absolute level, in millivolts (`"330mV"`, `"0.33V"`)
    Millivolts(u32),
    /// A device's own reference generator code (`vref_code: 49`)
    DeviceCode(u32),
}

impl VrefSetting {
    /// Parse a `vref` value: a number with a unit, `%` (of the bank's I/O
    /// supply), `mV` or `V`.
    pub fn parse_measured(text: &str) -> Result<Self, String> {
        let text = text.trim();
        let number = |digits: &str, scale: f64| -> Result<u32, String> {
            let value: f64 = digits
                .trim()
                .parse()
                .map_err(|_| format!("vref \"{text}\" is not a number with a unit"))?;
            if !(value.is_finite() && value >= 0.0) {
                return Err(format!("vref \"{text}\" must not be negative"));
            }
            Ok((value * scale).round() as u32)
        };
        if let Some(digits) = text.strip_suffix('%') {
            let hundredths = number(digits, 100.0)?;
            if hundredths > 10_000 {
                return Err(format!("vref \"{text}\" is more than the whole supply"));
            }
            Ok(Self::SupplyHundredthsPercent(hundredths))
        } else if let Some(digits) = text.strip_suffix("mV") {
            Ok(Self::Millivolts(number(digits, 1.0)?))
        } else if let Some(digits) = text.strip_suffix('V') {
            Ok(Self::Millivolts(number(digits, 1000.0)?))
        } else {
            Err(format!(
                "vref \"{text}\" needs a unit: a share of the bank's I/O supply (\"30%\") \
                 or a voltage (\"330mV\"); a device's own generator code goes in `vref_code`"
            ))
        }
    }

    /// The setting as a netlist parameter value, read back by
    /// [`VrefSetting::from_param`].
    pub fn to_param(self) -> String {
        match self {
            Self::SupplyHundredthsPercent(h) => format!("{}.{:02}%", h / 100, h % 100),
            Self::Millivolts(mv) => format!("{mv}mV"),
            Self::DeviceCode(code) => format!("code {code}"),
        }
    }

    /// Read a setting written by [`VrefSetting::to_param`].
    pub fn from_param(text: &str) -> Result<Self, String> {
        match text.trim().strip_prefix("code ") {
            Some(code) => code
                .trim()
                .parse()
                .map(Self::DeviceCode)
                .map_err(|_| format!("reference generator code \"{code}\" is not a number")),
            None => Self::parse_measured(text),
        }
    }
}

impl std::fmt::Display for VrefSetting {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::DeviceCode(code) => write!(f, "generator code {code}"),
            other => f.write_str(&other.to_param()),
        }
    }
}

/// A port's binding to a board pin group, or part of one.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct BoardPinRef {
    /// The board's name
    pub board: String,
    /// The pin group's name on the board
    pub pin: String,
    /// The bits of the group bound, `(hi, lo)`; the whole group when `None`
    pub bits: Option<(u32, u32)>,
}

/// What a board pin group is to the FPGA.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize)]
pub enum BoardPinKind {
    /// Something on the board drives it (a switch, a clock)
    Input,
    /// The FPGA may drive it (an LED, a free header pin)
    Output,
    /// Either
    Inout,
    /// Wired to something the design must leave alone
    Reserved,
}

/// A group of a board's pins.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct HirBoardPin {
    pub name: String,
    pub kind: BoardPinKind,
    /// Pins in the group, one per bit (bit 0 first)
    pub width: u32,
    /// Its pins and I/O settings
    pub constraints: PhysicalConstraints,
    /// What it is wired to, for messages
    pub connected: Option<String>,
}

/// A development board: the FPGA it carries and what each pin is.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct HirBoard {
    pub name: String,
    /// The FPGA device, as `skalp build -d` names it
    pub device: Option<String>,
    pub pins: Vec<HirBoardPin>,
}

/// Pin location specification
#[derive(Debug, Clone, Serialize, Deserialize)]
pub enum PinLocation {
    /// Single pin (e.g., "A1")
    Single(String),
    /// Multiple pins for a bus (e.g., ["A1", "A2", "A3"])
    Multiple(Vec<String>),
    /// Differential pair
    Differential {
        /// Positive pin
        positive: String,
        /// Negative pin
        negative: String,
    },
}

/// Drive strength specification
#[derive(Debug, Clone, Serialize, Deserialize, PartialEq, Eq)]
pub enum DriveStrength {
    /// 4mA drive strength
    Ma4,
    /// 8mA drive strength
    Ma8,
    /// 12mA drive strength
    Ma12,
    /// 16mA drive strength
    Ma16,
}

/// Slew rate specification
#[derive(Debug, Clone, Serialize, Deserialize, PartialEq, Eq)]
pub enum SlewRate {
    /// Fast slew rate
    Fast,
    /// Slow slew rate
    Slow,
    /// Medium slew rate
    Medium,
}

/// Termination/pull resistor specification
#[derive(Debug, Clone, Serialize, Deserialize, PartialEq, Eq)]
pub enum Termination {
    /// No termination
    None,
    /// Pull-up resistor
    PullUp,
    /// Pull-down resistor
    PullDown,
    /// Keeper (weak latch)
    Keeper,
}

/// I/O Pad type specification for ASIC designs
#[derive(Debug, Clone, Serialize, Deserialize, PartialEq, Eq)]
pub enum PadType {
    /// Input pad (external → core)
    Input,
    /// Output pad (core → external)
    Output,
    /// Bidirectional pad with output enable
    Bidirectional,
    /// Clock input pad with low-jitter characteristics
    Clock,
    /// Power pad (VDD) with ESD protection
    Power,
    /// Ground pad (VSS) with ESD protection
    Ground,
    /// Analog pass-through pad
    Analog,
    /// Power pad with integrated LDO voltage regulator
    PowerLdo,
}

/// LDO (Low Dropout Regulator) configuration for integrated voltage regulation
#[derive(Debug, Clone, Serialize, Deserialize, PartialEq, Eq)]
pub struct LdoConfig {
    /// Input voltage in millivolts
    pub input_voltage_mv: u32,
    /// Output (regulated) voltage in millivolts
    pub output_voltage_mv: u32,
    /// Maximum current capability in milliamps
    pub max_current_ma: u32,
}

/// Global constraint for device-wide settings
#[derive(Debug, Clone, Serialize, Deserialize)]
pub enum GlobalConstraint {
    /// Device selection constraint
    Device(DeviceConstraint),
    /// Bank voltage and I/O standard constraint
    Bank(BankConstraint),
    /// Floorplan constraint
    Floorplan(FloorplanConstraint),
    /// Global I/O defaults
    IoDefaults(IoDefaults),
}

/// Device selection constraint
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct DeviceConstraint {
    /// Device name (e.g., "iCE40HX8K-CT256")
    pub device_name: String,
}

/// Bank voltage and I/O standard constraint
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct BankConstraint {
    /// Bank identifier
    pub bank_id: u32,
    /// Bank voltage (e.g., "3.3V", "1.8V")
    pub voltage: Option<String>,
    /// Default I/O standard for the bank
    pub io_standard: Option<String>,
    /// Power domain feeding this bank's rail (`bank 0 { domain: vddio_a }`).
    /// The rail voltage then comes from the domain's `on` state; a literal
    /// `voltage:` and a `domain:` may not disagree.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub domain: Option<String>,
}

/// Floorplan constraint
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct FloorplanConstraint {
    /// Placement regions
    pub regions: Vec<RegionConstraint>,
}

/// Placement region constraint: `region "name" { area: (x0%, y0%, x1%,
/// y1%), instances: [a, b.c] }` in a `constraint physical { floorplan {
/// ... } }` block
#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub struct RegionConstraint {
    /// Region name
    pub name: String,
    /// The rectangle `(x0, y0, x1, y1)`, in percent of the die's width (x,
    /// from its first column) and height (y, from its first row), corners
    /// included. Being relative, it carries over to any device or die
    /// size; the backend turns it into its own placement grid.
    pub area: (f64, f64, f64, f64),
    /// What goes in the region: signals and instances of the top entity,
    /// by name, or below it by hierarchical path (`core.alu`)
    pub instances: Vec<String>,
}

/// Global I/O defaults
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct IoDefaults {
    /// Default I/O standard
    pub io_standard: Option<String>,
    /// Default drive strength
    pub drive_strength: Option<DriveStrength>,
    /// Default slew rate
    pub slew_rate: Option<SlewRate>,
    /// Default termination
    pub termination: Option<Termination>,
}

/// Module declaration in HIR
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct HirModule {
    /// Module identifier
    pub id: ModuleId,
    /// Module name
    pub name: String,
    /// Visibility
    pub visibility: HirVisibility,
    /// Items in the module (if inline)
    pub items: Option<Vec<HirModuleItem>>,
}

/// Items that can appear in a module
#[derive(Debug, Clone, Serialize, Deserialize)]
pub enum HirModuleItem {
    Entity(Box<HirEntity>),
    Module(HirModule),
    Import(HirImport),
    TraitDef(HirTraitDefinition),
}

/// Use statement (import) in HIR
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct HirImport {
    /// Import identifier
    pub id: ImportId,
    /// Visibility (pub use re-exports)
    pub visibility: HirVisibility,
    /// Path being imported
    pub path: HirImportPath,
}

/// Path in an import statement
#[derive(Debug, Clone, Serialize, Deserialize)]
pub enum HirImportPath {
    /// Simple path: use foo::bar::Baz;
    Simple { segments: Vec<String> },
    /// Renamed import: use foo::bar::Baz as Qux;
    Renamed {
        segments: Vec<String>,
        alias: String,
    },
    /// Glob import: use foo::bar::*;
    Glob { segments: Vec<String> },
    /// Nested imports: use foo::bar::{Baz, Qux};
    Nested {
        prefix: Vec<String>,
        paths: Vec<HirImportPath>,
    },
}

/// Visibility in HIR
#[derive(Debug, Clone, Copy, Serialize, Deserialize, PartialEq, Eq)]
pub enum HirVisibility {
    /// Public - visible everywhere
    Public,
    /// Crate-local - visible within the crate
    Crate,
    /// Super-local - visible to parent module
    Super,
    /// Private - only visible in the same module (default)
    Private,
}

/// Module identifier
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Serialize, Deserialize)]
pub struct ModuleId(pub u32);

/// Import identifier
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Serialize, Deserialize)]
pub struct ImportId(pub u32);

#[cfg(test)]
mod vref_setting_tests {
    use super::VrefSetting;

    #[test]
    fn levels_need_a_unit_and_round_trip() {
        let parse = VrefSetting::parse_measured;
        assert_eq!(parse("22%"), Ok(VrefSetting::SupplyHundredthsPercent(2200)));
        assert_eq!(
            parse("22.27%"),
            Ok(VrefSetting::SupplyHundredthsPercent(2227))
        );
        assert_eq!(parse("245mV"), Ok(VrefSetting::Millivolts(245)));
        assert_eq!(parse("0.245V"), Ok(VrefSetting::Millivolts(245)));
        assert!(parse("49").unwrap_err().contains("vref_code"));
        assert!(parse("101%").is_err());
        assert!(parse("-5mV").is_err());
        for setting in [
            VrefSetting::SupplyHundredthsPercent(2227),
            VrefSetting::Millivolts(245),
            VrefSetting::DeviceCode(49),
        ] {
            assert_eq!(VrefSetting::from_param(&setting.to_param()), Ok(setting));
        }
    }

    #[test]
    fn termination_needs_ohms() {
        assert_eq!(super::parse_ohms("60ohm"), Ok(60));
        assert_eq!(super::parse_ohms("48 ohms"), Ok(48));
        assert_eq!(super::parse_ohms("40Ω"), Ok(40));
        assert!(super::parse_ohms("60").is_err());
        assert!(super::parse_ohms("6.5ohm").is_err());
    }
}
