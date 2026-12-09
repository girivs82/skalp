//! And-Inverter Graph (AIG) Data Structure
//!
//! AIGs represent Boolean functions using only AND gates and inverters.
//! This canonical form enables efficient optimization algorithms like
//! structural hashing and cut-based rewriting.

use crate::gate_netlist::{CellId, CellSafetyClassification, GateNetId};
use indexmap::IndexMap;
use std::collections::HashSet;

/// Type of optimization barrier (power domain boundary cells)
///
/// These cells represent boundaries between power domains and should NOT
/// be optimized through to prevent cross-domain logic optimization.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub enum BarrierType {
    /// Level shifter from low voltage to high voltage domain
    LevelShifterLH,
    /// Level shifter from high voltage to low voltage domain
    LevelShifterHL,
    /// Always-on buffer (power domain safe buffer)
    AlwaysOnBuf,
    /// Isolation cell (AND type) - output = input & enable
    IsolationAnd,
    /// Isolation cell (OR type) - output = input | enable
    IsolationOr,
    /// Isolation latch
    IsolationLatch,
    /// Retention flip-flop
    RetentionDff,
    /// Retention flip-flop with reset
    RetentionDffR,
    /// Power switch (header type)
    PowerSwitchHeader,
    /// Power switch (footer type)
    PowerSwitchFooter,

    // I/O Pad barriers - optimization boundaries at chip interface
    /// Input pad: external → core (with ESD protection)
    InputPad,
    /// Output pad: core → external (with ESD protection)
    OutputPad,
    /// Bidirectional pad: both directions with enable
    BidirPad,
    /// Clock input pad: low-jitter clock input
    ClockPad,
    /// Analog pad: analog pass-through with ESD
    AnalogPad,
}

/// Unique identifier for an AIG node
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, PartialOrd, Ord)]
pub struct AigNodeId(pub u32);

impl AigNodeId {
    /// The constant false node
    pub const FALSE: AigNodeId = AigNodeId(0);

    /// The constant true node (inverted false)
    pub const TRUE: AigNodeId = AigNodeId(0);
}

/// A literal in the AIG (node reference with optional inversion)
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct AigLit {
    /// The referenced node
    pub node: AigNodeId,
    /// Whether this reference is inverted
    pub inverted: bool,
}

impl AigLit {
    /// Create a new positive literal
    pub fn new(node: AigNodeId) -> Self {
        Self {
            node,
            inverted: false,
        }
    }

    /// Create a new negative (inverted) literal
    pub fn not(node: AigNodeId) -> Self {
        Self {
            node,
            inverted: true,
        }
    }

    /// Create the constant false literal
    pub fn false_lit() -> Self {
        Self {
            node: AigNodeId::FALSE,
            inverted: false,
        }
    }

    /// Create the constant true literal
    pub fn true_lit() -> Self {
        Self {
            node: AigNodeId::TRUE,
            inverted: true,
        }
    }

    /// Invert this literal
    pub fn invert(self) -> Self {
        Self {
            node: self.node,
            inverted: !self.inverted,
        }
    }

    /// This literal, inverted when `inverted` is set: a literal read
    /// through another that stands for its node.
    pub fn invert_if(self, inverted: bool) -> Self {
        if inverted {
            self.invert()
        } else {
            self
        }
    }

    /// Check if this is a constant
    pub fn is_const(&self) -> bool {
        self.node == AigNodeId::FALSE
    }

    /// Get constant value if this is a constant literal
    pub fn const_value(&self) -> Option<bool> {
        if self.node == AigNodeId::FALSE {
            Some(self.inverted)
        } else {
            None
        }
    }
}

/// An AIG node
#[derive(Debug, Clone)]
pub enum AigNode {
    /// Constant false (node 0)
    Const,

    /// Primary input
    Input {
        /// Input name
        name: String,
        /// Source net ID from gate netlist (for traceability)
        source_net: Option<GateNetId>,
        /// True if this is a pseudo-input for a physical node output
        /// (NCL decode, BRAM, DSP). Replaces the `__phys_` prefix convention.
        is_physical: bool,
    },

    /// AND gate with two inputs
    And {
        /// Left input
        left: AigLit,
        /// Right input
        right: AigLit,
    },

    /// Latch (sequential element)
    Latch {
        /// Data input
        data: AigLit,
        /// Initial value (if known)
        init: Option<bool>,
        /// Clock input node
        clock: Option<AigNodeId>,
        /// Reset input: the literal that is 1 while the latch is in reset
        /// (inverted for a reset that is active low)
        reset: Option<AigLit>,
        /// AUDIT-2 #4: reset is SYNCHRONOUS — must fold into D (Dff +
        /// ResetMux), never the async reset pin of a DFFR.
        sync_reset: bool,
        /// Loads on the falling edge of `clock` (an `on(clk.fall)` register)
        clock_falling: bool,
        /// Static timing exception on the flip-flop built for it (`#[cdc]`)
        timing: Option<crate::gate_netlist::TimingException>,
    },

    /// Power domain barrier (optimization boundary)
    ///
    /// These nodes represent power domain boundary cells like level shifters,
    /// isolation cells, and retention elements. They are NOT optimized through
    /// to prevent unsafe cross-domain logic optimization.
    Barrier {
        /// Barrier type
        barrier_type: BarrierType,
        /// Data input (main signal)
        data: AigLit,
        /// Enable/control input (for isolation cells, power switches)
        enable: Option<AigLit>,
        /// Clock input (for sequential barriers like retention DFFs)
        clock: Option<AigNodeId>,
        /// Literal that is 1 while a sequential barrier is in reset
        /// (inverted for a reset that is active low)
        reset: Option<AigLit>,
        /// Initial value (for sequential barriers)
        init: Option<bool>,
    },
}

impl AigNode {
    /// Check if this is an AND node
    pub fn is_and(&self) -> bool {
        matches!(self, AigNode::And { .. })
    }

    /// Check if this is an input node
    pub fn is_input(&self) -> bool {
        matches!(self, AigNode::Input { .. })
    }

    /// Check if this is a latch
    pub fn is_latch(&self) -> bool {
        matches!(self, AigNode::Latch { .. })
    }

    /// Check if this is the constant node
    pub fn is_const(&self) -> bool {
        matches!(self, AigNode::Const)
    }

    /// Check if this is a barrier (power domain boundary)
    pub fn is_barrier(&self) -> bool {
        matches!(self, AigNode::Barrier { .. })
    }

    /// Get the fanin literals for this node
    pub fn fanins(&self) -> Vec<AigLit> {
        match self {
            AigNode::Const | AigNode::Input { .. } => vec![],
            AigNode::And { left, right } => vec![*left, *right],
            AigNode::Latch { data, .. } => vec![*data],
            AigNode::Barrier { data, enable, .. } => {
                let mut result = vec![*data];
                if let Some(en) = enable {
                    result.push(*en);
                }
                result
            }
        }
    }
}

/// Safety information preserved through AIG transformations
#[derive(Debug, Clone, Default)]
pub struct AigSafetyInfo {
    /// FIT rate (maximum from merged nodes for conservative estimate)
    pub fit: f64,
    /// Safety classification
    pub classification: Option<CellSafetyClassification>,
    /// Source cells from gate netlist (for traceability)
    pub source_cells: Vec<CellId>,
}

impl AigSafetyInfo {
    /// Create empty safety info
    pub fn empty() -> Self {
        Self::default()
    }

    /// Create safety info from a single cell
    pub fn from_cell(cell_id: CellId, fit: f64, classification: CellSafetyClassification) -> Self {
        Self {
            fit,
            classification: Some(classification),
            source_cells: vec![cell_id],
        }
    }

    /// Merge two safety infos (conservative: max FIT, union of sources)
    pub fn merge(&self, other: &AigSafetyInfo) -> Self {
        let merged_classification = match (&self.classification, &other.classification) {
            (None, None) => None,
            (Some(c), None) | (None, Some(c)) => Some(c.clone()),
            (Some(a), Some(b)) => {
                // If either is a safety mechanism, the merged result is SM (conservative)
                if a.is_safety_mechanism() || b.is_safety_mechanism() {
                    if a.is_safety_mechanism() {
                        Some(a.clone())
                    } else {
                        Some(b.clone())
                    }
                } else {
                    Some(a.clone())
                }
            }
        };

        let mut sources = self.source_cells.clone();
        for cell in &other.source_cells {
            if !sources.contains(cell) {
                sources.push(*cell);
            }
        }

        Self {
            fit: self.fit.max(other.fit),
            classification: merged_classification,
            source_cells: sources,
        }
    }
}

/// And-Inverter Graph
#[derive(Debug, Clone)]
pub struct Aig {
    /// Design name
    pub name: String,

    /// All nodes (index 0 is always the constant false node)
    nodes: Vec<AigNode>,

    /// Primary outputs as (name, literal) pairs
    outputs: Vec<(String, AigLit)>,

    /// Safety info per node (parallel to nodes vec)
    safety_info: Vec<AigSafetyInfo>,

    /// Mapping from gate net IDs to AIG literals (for building)
    net_to_lit: IndexMap<GateNetId, AigLit>,

    /// Structural hash for AND nodes: (left, right) -> node_id
    strash_map: IndexMap<(AigLit, AigLit), AigNodeId>,

    /// Choice nodes: representative node -> list of equivalent alternatives
    ///
    /// When FRAIG or other equivalence-detecting passes find that multiple nodes
    /// compute the same function, they can be recorded as choices. The technology
    /// mapper can then explore all alternatives to find the best implementation.
    ///
    /// Each alternative is stored as an AigLit to handle potential inversions.
    choices: IndexMap<AigNodeId, Vec<AigLit>>,

    /// Input node IDs that are clock signals
    pub clock_inputs: HashSet<AigNodeId>,

    /// Input node IDs that are reset signals
    pub reset_inputs: HashSet<AigNodeId>,

    /// The design's name for each latch that has one (the register it
    /// holds, a bit of it as `name[i]`), which the netlist writer gives the
    /// flip-flop's output net. The passes that rebuild the AIG carry it over
    /// ([`Aig::copy_latch_name`]).
    latch_names: IndexMap<AigNodeId, String>,
}

impl Aig {
    /// Create a new empty AIG
    pub fn new(name: String) -> Self {
        let mut aig = Self {
            name,
            nodes: Vec::new(),
            outputs: Vec::new(),
            safety_info: Vec::new(),
            net_to_lit: IndexMap::new(),
            strash_map: IndexMap::new(),
            choices: IndexMap::new(),
            clock_inputs: HashSet::new(),
            reset_inputs: HashSet::new(),
            latch_names: IndexMap::new(),
        };

        // Node 0 is always constant false
        aig.nodes.push(AigNode::Const);
        aig.safety_info.push(AigSafetyInfo::empty());

        aig
    }

    /// Get the number of nodes
    pub fn node_count(&self) -> usize {
        self.nodes.len()
    }

    /// Get the number of AND nodes
    pub fn and_count(&self) -> usize {
        self.nodes.iter().filter(|n| n.is_and()).count()
    }

    /// Get the number of input nodes
    pub fn input_count(&self) -> usize {
        self.nodes.iter().filter(|n| n.is_input()).count()
    }

    /// Get the number of latch nodes
    pub fn latch_count(&self) -> usize {
        self.nodes.iter().filter(|n| n.is_latch()).count()
    }

    /// Get the number of barrier nodes (power domain boundaries)
    pub fn barrier_count(&self) -> usize {
        self.nodes.iter().filter(|n| n.is_barrier()).count()
    }

    /// Get the number of outputs
    pub fn output_count(&self) -> usize {
        self.outputs.len()
    }

    /// Get a node by ID
    pub fn get_node(&self, id: AigNodeId) -> Option<&AigNode> {
        self.nodes.get(id.0 as usize)
    }

    /// Get safety info for a node
    pub fn get_safety_info(&self, id: AigNodeId) -> Option<&AigSafetyInfo> {
        self.safety_info.get(id.0 as usize)
    }

    /// Get all outputs
    pub fn outputs(&self) -> &[(String, AigLit)] {
        &self.outputs
    }

    /// Iterate over all nodes
    pub fn iter_nodes(&self) -> impl Iterator<Item = (AigNodeId, &AigNode)> {
        self.nodes
            .iter()
            .enumerate()
            .map(|(i, n)| (AigNodeId(i as u32), n))
    }

    /// Iterate over all AND nodes
    pub fn iter_and_nodes(&self) -> impl Iterator<Item = (AigNodeId, AigLit, AigLit)> + '_ {
        self.nodes.iter().enumerate().filter_map(|(i, n)| match n {
            AigNode::And { left, right } => Some((AigNodeId(i as u32), *left, *right)),
            _ => None,
        })
    }

    /// Iterate over all input nodes
    pub fn iter_inputs(&self) -> impl Iterator<Item = (AigNodeId, &str)> + '_ {
        self.nodes.iter().enumerate().filter_map(|(i, n)| match n {
            AigNode::Input { name, .. } => Some((AigNodeId(i as u32), name.as_str())),
            _ => None,
        })
    }

    /// Iterate over all latch nodes
    pub fn iter_latches(&self) -> impl Iterator<Item = (AigNodeId, &AigNode)> + '_ {
        self.nodes.iter().enumerate().filter_map(|(i, n)| match n {
            AigNode::Latch { .. } => Some((AigNodeId(i as u32), n)),
            _ => None,
        })
    }

    /// Add a primary input
    pub fn add_input(&mut self, name: String, source_net: Option<GateNetId>) -> AigNodeId {
        let id = AigNodeId(self.nodes.len() as u32);
        self.nodes.push(AigNode::Input {
            name,
            source_net,
            is_physical: false,
        });
        self.safety_info.push(AigSafetyInfo::empty());
        id
    }

    /// Add a physical pseudo-input (NCL decode, BRAM, DSP output).
    /// These are driven by physical cells added later in the tech mapper,
    /// not by external signals. Replaces the `__phys_` prefix convention.
    pub fn add_physical_input(&mut self, name: String) -> AigNodeId {
        let id = AigNodeId(self.nodes.len() as u32);
        self.nodes.push(AigNode::Input {
            name,
            source_net: None,
            is_physical: true,
        });
        self.safety_info.push(AigSafetyInfo::empty());
        id
    }

    /// Add a primary input with safety info
    pub fn add_input_with_safety(
        &mut self,
        name: String,
        source_net: Option<GateNetId>,
        safety: AigSafetyInfo,
    ) -> AigNodeId {
        let id = AigNodeId(self.nodes.len() as u32);
        self.nodes.push(AigNode::Input {
            name,
            source_net,
            is_physical: false,
        });
        self.safety_info.push(safety);
        id
    }

    /// Copy clock/reset input metadata from an old AIG, remapping node IDs.
    /// Call this after copying inputs from old_aig to preserve clock/reset flags.
    pub fn copy_clock_reset_metadata(
        &mut self,
        old_aig: &Aig,
        node_map: &indexmap::IndexMap<AigNodeId, AigLit>,
    ) {
        for &old_id in &old_aig.clock_inputs {
            if let Some(lit) = node_map.get(&old_id) {
                self.clock_inputs.insert(lit.node);
            }
        }
        for &old_id in &old_aig.reset_inputs {
            if let Some(lit) = node_map.get(&old_id) {
                self.reset_inputs.insert(lit.node);
            }
        }
    }

    /// Copy clock/reset input metadata using a HashMap mapping.
    pub fn copy_clock_reset_metadata_hashmap(
        &mut self,
        old_aig: &Aig,
        node_map: &std::collections::HashMap<AigNodeId, AigLit>,
    ) {
        for &old_id in &old_aig.clock_inputs {
            if let Some(lit) = node_map.get(&old_id) {
                self.clock_inputs.insert(lit.node);
            }
        }
        for &old_id in &old_aig.reset_inputs {
            if let Some(lit) = node_map.get(&old_id) {
                self.reset_inputs.insert(lit.node);
            }
        }
    }

    /// Add an AND gate with structural hashing
    pub fn add_and(&mut self, mut left: AigLit, mut right: AigLit) -> AigLit {
        // Normalize: smaller node ID first (for structural hashing)
        if left.node.0 > right.node.0 {
            std::mem::swap(&mut left, &mut right);
        }

        // Trivial cases
        // a & 0 = 0
        if left.is_const() && !left.inverted {
            return AigLit::false_lit();
        }
        // a & 1 = a
        if left.is_const() && left.inverted {
            return right;
        }
        // a & a = a
        if left == right {
            return left;
        }
        // a & !a = 0
        if left.node == right.node && left.inverted != right.inverted {
            return AigLit::false_lit();
        }

        // Check strash map
        let key = (left, right);
        if let Some(&existing) = self.strash_map.get(&key) {
            return AigLit::new(existing);
        }

        // Create new AND node
        let id = AigNodeId(self.nodes.len() as u32);
        self.nodes.push(AigNode::And { left, right });

        // Merge safety info from inputs
        let left_safety = self.safety_info.get(left.node.0 as usize).cloned();
        let right_safety = self.safety_info.get(right.node.0 as usize).cloned();
        let merged = match (left_safety, right_safety) {
            (Some(a), Some(b)) => a.merge(&b),
            (Some(a), None) | (None, Some(a)) => a,
            (None, None) => AigSafetyInfo::empty(),
        };
        self.safety_info.push(merged);

        self.strash_map.insert(key, id);
        AigLit::new(id)
    }

    /// Add an AND gate with explicit safety info
    pub fn add_and_with_safety(
        &mut self,
        left: AigLit,
        right: AigLit,
        safety: AigSafetyInfo,
    ) -> AigLit {
        let lit = self.add_and(left, right);
        // Override the auto-merged safety info
        if let Some(info) = self.safety_info.get_mut(lit.node.0 as usize) {
            *info = safety;
        }
        lit
    }

    /// Add a latch (sequential element)
    pub fn add_latch(
        &mut self,
        data: AigLit,
        init: Option<bool>,
        clock: Option<AigNodeId>,
        reset: Option<AigLit>,
    ) -> AigNodeId {
        let id = AigNodeId(self.nodes.len() as u32);
        self.nodes.push(AigNode::Latch {
            data,
            init,
            clock,
            reset,
            sync_reset: false,
            clock_falling: false,
            timing: None,
        });

        // Copy safety from data input
        let data_safety = self
            .safety_info
            .get(data.node.0 as usize)
            .cloned()
            .unwrap_or_default();
        self.safety_info.push(data_safety);

        id
    }

    /// Add a latch with explicit safety info
    pub fn add_latch_with_safety(
        &mut self,
        data: AigLit,
        init: Option<bool>,
        clock: Option<AigNodeId>,
        reset: Option<AigLit>,
        safety: AigSafetyInfo,
    ) -> AigNodeId {
        let id = AigNodeId(self.nodes.len() as u32);
        self.nodes.push(AigNode::Latch {
            data,
            init,
            clock,
            reset,
            sync_reset: false,
            clock_falling: false,
            timing: None,
        });
        self.safety_info.push(safety);
        id
    }

    /// Mark a latch's reset as SYNCHRONOUS (stored ON the node so it
    /// survives optimization passes that rebuild the AIG).
    pub fn mark_latch_sync_reset(&mut self, latch_id: AigNodeId) {
        if let Some(AigNode::Latch { sync_reset, .. }) = self.nodes.get_mut(latch_id.0 as usize) {
            *sync_reset = true;
        }
    }

    /// Mark a latch as loading on the falling edge of its clock (stored on
    /// the node so it survives the passes that rebuild the AIG).
    pub fn mark_latch_clock_falling(&mut self, latch_id: AigNodeId) {
        if let Some(AigNode::Latch { clock_falling, .. }) = self.nodes.get_mut(latch_id.0 as usize)
        {
            *clock_falling = true;
        }
    }

    /// Set the static timing exception of a latch's flip-flop (stored on the
    /// node so it survives the passes that rebuild the AIG).
    pub fn set_latch_timing(
        &mut self,
        latch_id: AigNodeId,
        exception: Option<crate::gate_netlist::TimingException>,
    ) {
        if let Some(AigNode::Latch { timing, .. }) = self.nodes.get_mut(latch_id.0 as usize) {
            *timing = exception;
        }
    }

    /// Name a latch after the register it holds
    pub fn set_latch_name(&mut self, latch_id: AigNodeId, name: String) {
        self.latch_names.insert(latch_id, name);
    }

    /// The name of the register a latch holds, if it has one
    pub fn latch_name(&self, latch_id: AigNodeId) -> Option<&str> {
        self.latch_names.get(&latch_id).map(String::as_str)
    }

    /// Give latch `to` of this AIG the name latch `from` has in `source` (a
    /// pass that rebuilds an AIG calls this for each latch it copies)
    pub fn copy_latch_name(&mut self, to: AigNodeId, source: &Aig, from: AigNodeId) {
        if let Some(name) = source.latch_name(from) {
            self.set_latch_name(to, name.to_string());
        }
    }

    /// The static timing exception of a latch's flip-flop
    pub fn latch_timing(
        &self,
        latch_id: AigNodeId,
    ) -> Option<crate::gate_netlist::TimingException> {
        match self.nodes.get(latch_id.0 as usize) {
            Some(AigNode::Latch { timing, .. }) => *timing,
            _ => None,
        }
    }

    /// Does this latch load on the falling edge of its clock?
    pub fn is_latch_clock_falling(&self, latch_id: AigNodeId) -> bool {
        matches!(
            self.nodes.get(latch_id.0 as usize),
            Some(AigNode::Latch {
                clock_falling: true,
                ..
            })
        )
    }

    /// Is this latch's reset synchronous?
    pub fn is_latch_sync_reset(&self, latch_id: AigNodeId) -> bool {
        matches!(
            self.nodes.get(latch_id.0 as usize),
            Some(AigNode::Latch {
                sync_reset: true,
                ..
            })
        )
    }

    /// Update the data input of an existing latch node
    /// This is used for handling feedback loops where latch outputs are needed
    /// before their data inputs can be computed
    pub fn update_latch_data(&mut self, latch_id: AigNodeId, new_data: AigLit) {
        if let Some(AigNode::Latch { data, .. }) = self.nodes.get_mut(latch_id.0 as usize) {
            *data = new_data;
        }
    }

    /// Set the clock and reset of a latch or a sequential barrier.
    ///
    /// Passes that rebuild an AIG create latches before the logic, so a
    /// clock or reset computed by logic has no node yet at that point: they
    /// set it with this once every node is rebuilt.
    pub fn set_sequential_controls(
        &mut self,
        id: AigNodeId,
        new_clock: Option<AigNodeId>,
        new_reset: Option<AigLit>,
    ) {
        match self.nodes.get_mut(id.0 as usize) {
            Some(AigNode::Latch { clock, reset, .. })
            | Some(AigNode::Barrier { clock, reset, .. }) => {
                *clock = new_clock;
                *reset = new_reset;
            }
            _ => {}
        }
    }

    /// Fill in a latch's clock and reset where it was created without them
    /// (their signals were not built yet), leaving ones it has alone
    pub fn complete_latch_controls(
        &mut self,
        latch_id: AigNodeId,
        new_clock: Option<AigNodeId>,
        new_reset: Option<AigLit>,
    ) {
        if let Some(AigNode::Latch { clock, reset, .. }) = self.nodes.get_mut(latch_id.0 as usize) {
            if clock.is_none() {
                *clock = new_clock;
            }
            if reset.is_none() {
                *reset = new_reset;
            }
        }
    }

    /// Update a barrier node's data and enable inputs after creation
    ///
    /// Used by optimization passes that need to pre-create barriers before
    /// their inputs are available (for handling sequential feedback loops).
    pub fn update_barrier_data(
        &mut self,
        barrier_id: AigNodeId,
        new_data: AigLit,
        new_enable: Option<AigLit>,
    ) {
        if let Some(AigNode::Barrier { data, enable, .. }) =
            self.nodes.get_mut(barrier_id.0 as usize)
        {
            *data = new_data;
            *enable = new_enable;
        }
    }

    /// Add a power domain barrier (optimization boundary)
    ///
    /// Barriers represent cells that cross power domain boundaries and should
    /// NOT be optimized through. This prevents unsafe cross-domain optimization.
    pub fn add_barrier(
        &mut self,
        barrier_type: BarrierType,
        data: AigLit,
        enable: Option<AigLit>,
        clock: Option<AigNodeId>,
        reset: Option<AigLit>,
        init: Option<bool>,
    ) -> AigNodeId {
        let id = AigNodeId(self.nodes.len() as u32);
        self.nodes.push(AigNode::Barrier {
            barrier_type,
            data,
            enable,
            clock,
            reset,
            init,
        });

        // Copy safety info from data input (barriers preserve safety characteristics)
        let data_safety = self
            .safety_info
            .get(data.node.0 as usize)
            .cloned()
            .unwrap_or_default();
        self.safety_info.push(data_safety);

        id
    }

    /// Add a power domain barrier with explicit safety info
    #[allow(clippy::too_many_arguments)]
    pub fn add_barrier_with_safety(
        &mut self,
        barrier_type: BarrierType,
        data: AigLit,
        enable: Option<AigLit>,
        clock: Option<AigNodeId>,
        reset: Option<AigLit>,
        init: Option<bool>,
        safety: AigSafetyInfo,
    ) -> AigNodeId {
        let id = AigNodeId(self.nodes.len() as u32);
        self.nodes.push(AigNode::Barrier {
            barrier_type,
            data,
            enable,
            clock,
            reset,
            init,
        });
        self.safety_info.push(safety);
        id
    }

    /// Add a primary output
    pub fn add_output(&mut self, name: String, lit: AigLit) {
        self.outputs.push((name, lit));
    }

    /// Truncate outputs to the given count (removes trailing entries)
    pub fn truncate_outputs(&mut self, count: usize) {
        self.outputs.truncate(count);
    }

    /// Register a net mapping (used during building)
    pub fn register_net(&mut self, net_id: GateNetId, lit: AigLit) {
        self.net_to_lit.insert(net_id, lit);
    }

    /// Look up a net mapping
    pub fn get_net_lit(&self, net_id: GateNetId) -> Option<AigLit> {
        self.net_to_lit.get(&net_id).copied()
    }

    /// Build an OR gate: a | b = !(!a & !b)
    pub fn add_or(&mut self, left: AigLit, right: AigLit) -> AigLit {
        let nand = self.add_and(left.invert(), right.invert());
        nand.invert()
    }

    /// Build an XOR gate: a ^ b = (a & !b) | (!a & b)
    pub fn add_xor(&mut self, left: AigLit, right: AigLit) -> AigLit {
        let and1 = self.add_and(left, right.invert());
        let and2 = self.add_and(left.invert(), right);
        self.add_or(and1, and2)
    }

    /// Build a MUX: sel ? then : else = (sel & then) | (!sel & else)
    pub fn add_mux(&mut self, sel: AigLit, then_lit: AigLit, else_lit: AigLit) -> AigLit {
        if then_lit == else_lit {
            return then_lit;
        }
        let sel_then = self.add_and(sel, then_lit);
        let not_sel_else = self.add_and(sel.invert(), else_lit);
        self.add_or(sel_then, not_sel_else)
    }

    // ==================== Choice Node Management ====================

    /// Add a choice (equivalent alternative) for a node
    ///
    /// Records that `alternative` computes the same function as `representative`.
    /// The `inverted` flag indicates if the alternative is the inverse of the representative.
    /// During technology mapping, the mapper can explore both implementations and
    /// choose the one that results in better area/delay.
    ///
    /// # Arguments
    /// * `representative` - The main node ID that represents this equivalence class
    /// * `alternative` - An equivalent node (stored as AigLit to handle inversions)
    ///
    /// # Returns
    /// `true` if the choice was added, `false` if it was a duplicate
    pub fn add_choice(&mut self, representative: AigNodeId, alternative: AigLit) -> bool {
        // Don't add self-references
        if alternative.node == representative && !alternative.inverted {
            return false;
        }

        // Don't add constant nodes as choices
        if alternative.node == AigNodeId::FALSE {
            return false;
        }

        let choices = self.choices.entry(representative).or_default();

        // Check for duplicates
        if choices.contains(&alternative) {
            return false;
        }

        choices.push(alternative);
        true
    }

    /// Get all choices (equivalent alternatives) for a node
    ///
    /// Returns a slice of AigLit representing equivalent implementations.
    /// An empty slice means no choices have been recorded.
    pub fn get_choices(&self, node: AigNodeId) -> &[AigLit] {
        self.choices.get(&node).map(|v| v.as_slice()).unwrap_or(&[])
    }

    /// Check if a node has any choices
    pub fn has_choices(&self, node: AigNodeId) -> bool {
        self.choices
            .get(&node)
            .map(|v| !v.is_empty())
            .unwrap_or(false)
    }

    /// Get the total number of choice nodes (nodes with at least one alternative)
    pub fn choice_node_count(&self) -> usize {
        self.choices.iter().filter(|(_, v)| !v.is_empty()).count()
    }

    /// Get the total number of choices across all nodes
    pub fn total_choice_count(&self) -> usize {
        self.choices.values().map(|v| v.len()).sum()
    }

    /// Iterate over all nodes that have choices
    pub fn iter_choice_nodes(&self) -> impl Iterator<Item = (AigNodeId, &[AigLit])> + '_ {
        self.choices
            .iter()
            .filter(|(_, v)| !v.is_empty())
            .map(|(id, choices)| (*id, choices.as_slice()))
    }

    /// Clear all choices
    pub fn clear_choices(&mut self) {
        self.choices.clear();
    }

    /// Every node after its fanins and, for a node with choices, after its
    /// alternatives too, so the cuts of a node's alternatives are known when
    /// its own are enumerated. Latches, barriers and inputs start timing
    /// paths and come first only as their readers need them.
    ///
    /// Assumes the choices are acyclic ([`Aig::prune_cyclic_choices`]).
    pub fn choice_topological_order(&self) -> Vec<AigNodeId> {
        self.choice_dfs().0
    }

    /// Make every reader of a node that has a representative (a node it is a
    /// choice of) read the representative instead, as ABC's choice AIG
    /// does: the alternatives of a class then share the classes below them,
    /// so the mapper can mix them. Each node computes the same function as
    /// before. A representative is always older than its alternatives, so
    /// AND edges still go to older nodes and the AIG stays acyclic. Returns
    /// the number of fanins redirected.
    pub fn redirect_to_representatives(&mut self) -> usize {
        let mut repr_of: std::collections::HashMap<AigNodeId, AigLit> =
            std::collections::HashMap::new();
        for (&repr, alternatives) in &self.choices {
            for alt in alternatives {
                if repr.0 < alt.node.0 {
                    // alt.node == repr ^ alt.inverted
                    repr_of.insert(
                        alt.node,
                        AigLit {
                            node: repr,
                            inverted: alt.inverted,
                        },
                    );
                }
            }
        }
        let redirect = |lit: AigLit| match repr_of.get(&lit.node) {
            Some(r) => AigLit {
                node: r.node,
                inverted: r.inverted != lit.inverted,
            },
            None => lit,
        };
        let mut redirected = 0;
        for node in &mut self.nodes {
            match node {
                AigNode::And { left, right } => {
                    let (l, r) = (redirect(*left), redirect(*right));
                    // A pair that degenerates (x & x, x & !x) keeps its
                    // original fanins
                    if l.node == r.node || (l == *left && r == *right) {
                        continue;
                    }
                    redirected += (l != *left) as usize + (r != *right) as usize;
                    *left = l;
                    *right = r;
                }
                AigNode::Latch { data, .. } => *data = redirect(*data),
                AigNode::Barrier { data, enable, .. } => {
                    *data = redirect(*data);
                    if let Some(en) = enable {
                        *en = redirect(*en);
                    }
                }
                _ => {}
            }
        }
        for (_, lit) in &mut self.outputs {
            *lit = redirect(*lit);
        }
        // Structural hashing over the new fanins (the first node of each
        // pair wins; later duplicates stay as choices of their class)
        self.strash_map.clear();
        for (i, node) in self.nodes.iter().enumerate() {
            if let AigNode::And { left, right } = node {
                let key = if left.node.0 > right.node.0 {
                    (*right, *left)
                } else {
                    (*left, *right)
                };
                self.strash_map.entry(key).or_insert(AigNodeId(i as u32));
            }
        }
        redirected
    }

    /// Drop every choice that would make the AIG cyclic when the mapper
    /// replaces a node by an alternative: an alternative that reads its
    /// representative, directly or through other choices. Returns how many
    /// were dropped.
    pub fn prune_cyclic_choices(&mut self) -> usize {
        let mut dropped = 0;
        // An alternative reading its own representative through its fanins
        // (the common case) is found by a search bounded by the
        // representative's id: AND fanins are always older nodes.
        let reprs: Vec<AigNodeId> = self.choices.keys().copied().collect();
        for repr in reprs {
            let alternatives = self.choices[&repr].clone();
            let kept: Vec<AigLit> = alternatives
                .iter()
                .copied()
                .filter(|alt| !self.reads(alt.node, repr))
                .collect();
            dropped += alternatives.len() - kept.len();
            self.choices.insert(repr, kept);
        }
        // Cycles through several choice classes: drop the choice edge that
        // closes each one until none is left
        while let (_, Some((repr, alt))) = self.choice_dfs() {
            let Some(list) = self.choices.get_mut(&repr) else {
                break;
            };
            let before = list.len();
            list.retain(|lit| lit.node != alt);
            if list.len() == before {
                // Not a choice edge: AND edges alone are acyclic, so this
                // cannot happen; stop rather than loop
                tracing::warn!("[DCH] cycle without a choice edge at {:?}", repr);
                break;
            }
            dropped += 1;
        }
        self.choices.retain(|_, list| !list.is_empty());
        dropped
    }

    /// Whether `target` is in the transitive fanin of `node` (AND edges).
    fn reads(&self, node: AigNodeId, target: AigNodeId) -> bool {
        let mut stack = vec![node];
        let mut seen = std::collections::HashSet::new();
        while let Some(n) = stack.pop() {
            if n == target {
                return true;
            }
            if n.0 < target.0 || !seen.insert(n) {
                continue;
            }
            if let Some(AigNode::And { left, right }) = self.get_node(n) {
                stack.push(left.node);
                stack.push(right.node);
            }
        }
        false
    }

    /// Depth-first post-order over AND fanins and choice edges. Also returns
    /// a choice edge (representative, alternative) that closes a cycle, if
    /// any; the order is then incomplete.
    fn choice_dfs(&self) -> (Vec<AigNodeId>, Option<(AigNodeId, AigNodeId)>) {
        #[derive(Clone, Copy, PartialEq)]
        enum Mark {
            New,
            Open,
            Done,
        }
        let n = self.nodes.len();
        let mut mark = vec![Mark::New; n];
        let mut order = Vec::with_capacity(n);
        // An open node of the DFS: its edges (the fanins, then the
        // choices, each flagged when it is a choice), the next one to take,
        // and the representative whose choice edge it was entered through.
        struct Frame {
            node: AigNodeId,
            edges: Vec<(AigNodeId, bool)>,
            next: usize,
            via: Option<AigNodeId>,
        }
        let edges = |id: AigNodeId| -> Vec<(AigNodeId, bool)> {
            let mut out = Vec::new();
            if let Some(AigNode::And { left, right }) = self.nodes.get(id.0 as usize) {
                out.push((left.node, false));
                out.push((right.node, false));
            }
            for alt in self.get_choices(id) {
                out.push((alt.node, true));
            }
            out
        };
        for root in 0..n {
            if mark[root] != Mark::New {
                continue;
            }
            let root = AigNodeId(root as u32);
            let mut stack = vec![Frame {
                node: root,
                edges: edges(root),
                next: 0,
                via: None,
            }];
            mark[root.0 as usize] = Mark::Open;
            while let Some(top) = stack.last_mut() {
                let node = top.node;
                let step = top.edges.get(top.next).copied();
                top.next += 1;
                let Some((child, is_choice)) = step else {
                    mark[node.0 as usize] = Mark::Done;
                    order.push(node);
                    stack.pop();
                    continue;
                };
                match mark[child.0 as usize] {
                    Mark::Done => {}
                    Mark::Open => {
                        // A cycle: blame the newest choice edge on it
                        let cut = if is_choice {
                            Some((node, child))
                        } else {
                            stack
                                .iter()
                                .rev()
                                .take_while(|frame| frame.node != child)
                                .find_map(|frame| frame.via.map(|repr| (repr, frame.node)))
                        };
                        return (order, cut.or(Some((node, child))));
                    }
                    Mark::New => {
                        mark[child.0 as usize] = Mark::Open;
                        let via = is_choice.then_some(node);
                        stack.push(Frame {
                            node: child,
                            edges: edges(child),
                            next: 0,
                            via,
                        });
                    }
                }
            }
        }
        (order, None)
    }

    /// Get the representative node for a choice class
    ///
    /// Given any node in a choice class, returns the representative node.
    /// This is useful for normalizing node references.
    pub fn get_representative(&self, node: AigNodeId) -> AigNodeId {
        // Check if this node is an alternative in some choice class
        for (&rep, choices) in &self.choices {
            for choice in choices {
                if choice.node == node {
                    return rep;
                }
            }
        }
        // Not found as an alternative - it's either a representative or has no choices
        node
    }

    /// Merge two choice classes
    ///
    /// When two nodes are proven equivalent, merge their choice classes.
    /// The node with the smaller ID becomes the representative.
    pub fn merge_choice_classes(&mut self, node1: AigNodeId, node2: AigNodeId, inverted: bool) {
        if node1 == node2 {
            return;
        }

        // Smaller ID becomes representative
        let (rep, other) = if node1.0 < node2.0 {
            (node1, node2)
        } else {
            (node2, node1)
        };

        // Add the other node as a choice
        let other_lit = if inverted {
            AigLit::not(other)
        } else {
            AigLit::new(other)
        };
        self.add_choice(rep, other_lit);

        // Move choices from other to rep
        if let Some(other_choices) = self.choices.shift_remove(&other) {
            for choice in other_choices {
                let adjusted = if inverted { choice.invert() } else { choice };
                self.add_choice(rep, adjusted);
            }
        }
    }

    // ==================== End Choice Node Management ====================

    /// Compute AIG statistics
    pub fn compute_stats(&self) -> AigStats {
        let and_count = self.and_count();
        let input_count = self.input_count();
        let latch_count = self.latch_count();
        let output_count = self.output_count();

        // Compute levels (depth) using topological order
        let mut levels = vec![0u32; self.nodes.len()];
        for (id, node) in self.iter_nodes() {
            if let AigNode::And { left, right } = node {
                // Validate node references before accessing
                if left.node.0 as usize >= self.nodes.len() {
                    continue;
                }
                if right.node.0 as usize >= self.nodes.len() {
                    continue;
                }
                let left_level = levels[left.node.0 as usize];
                let right_level = levels[right.node.0 as usize];
                levels[id.0 as usize] = left_level.max(right_level) + 1;
            }
        }
        let max_level = *levels.iter().max().unwrap_or(&0);

        // Compute fanout (with validation)
        let mut fanout = vec![0u32; self.nodes.len()];
        for node in &self.nodes {
            for lit in node.fanins() {
                if let Some(f) = fanout.get_mut(lit.node.0 as usize) {
                    *f += 1;
                }
            }
        }
        for (_, lit) in &self.outputs {
            if let Some(f) = fanout.get_mut(lit.node.0 as usize) {
                *f += 1;
            }
        }
        let max_fanout = *fanout.iter().max().unwrap_or(&0);
        let avg_fanout = if self.nodes.len() > 1 {
            fanout.iter().sum::<u32>() as f64 / (self.nodes.len() - 1) as f64
        } else {
            0.0
        };

        // Total FIT
        let total_fit: f64 = self.safety_info.iter().map(|s| s.fit).sum();

        // Choice statistics
        let choice_node_count = self.choice_node_count();
        let total_choice_count = self.total_choice_count();

        AigStats {
            node_count: self.nodes.len(),
            and_count,
            input_count,
            output_count,
            latch_count,
            max_level,
            max_fanout,
            avg_fanout,
            total_fit,
            choice_node_count,
            total_choice_count,
        }
    }

    /// Clear the structural hash (for rebuilding)
    pub fn clear_strash(&mut self) {
        self.strash_map.clear();
    }

    /// Rebuild structural hash from current nodes
    pub fn rebuild_strash(&mut self) {
        self.strash_map.clear();
        for (id, node) in self.nodes.iter().enumerate() {
            if let AigNode::And { left, right } = node {
                let mut l = *left;
                let mut r = *right;
                if l.node.0 > r.node.0 {
                    std::mem::swap(&mut l, &mut r);
                }
                self.strash_map.insert((l, r), AigNodeId(id as u32));
            }
        }
    }

    /// Apply substitutions to all nodes and outputs
    ///
    /// For each entry (old_node, new_lit) in the map, replaces all references
    /// to old_node with new_lit (applying the correct inversion).
    pub fn apply_substitutions(&mut self, subst_map: &IndexMap<AigNodeId, AigLit>) {
        if subst_map.is_empty() {
            return;
        }

        // Helper to resolve a literal through the substitution map.
        // Chase chains transitively: if A -> B and B -> C, resolve A to C.
        // This is needed because when building replacements, structural hashing
        // may return nodes that are themselves substitution targets.
        let resolve = |lit: AigLit| -> AigLit {
            let mut current = lit;
            let max_depth = subst_map.len();
            for _ in 0..max_depth {
                if let Some(&new_lit) = subst_map.get(&current.node) {
                    current = if current.inverted {
                        new_lit.invert()
                    } else {
                        new_lit
                    };
                } else {
                    break;
                }
            }
            current
        };

        // Update all AND, Latch, and Barrier nodes
        for node in &mut self.nodes {
            match node {
                AigNode::And { left, right } => {
                    *left = resolve(*left);
                    *right = resolve(*right);
                }
                AigNode::Latch { data, .. } => {
                    *data = resolve(*data);
                }
                AigNode::Barrier { data, enable, .. } => {
                    *data = resolve(*data);
                    if let Some(en) = enable {
                        *en = resolve(*en);
                    }
                }
                _ => {}
            }
        }

        // Update all outputs
        for (_, lit) in &mut self.outputs {
            *lit = resolve(*lit);
        }

        // Invalidate structural hash (needs rebuilding)
        self.strash_map.clear();
    }
}

/// Statistics for an AIG
#[derive(Debug, Clone, Default)]
pub struct AigStats {
    /// Total nodes (including const)
    pub node_count: usize,
    /// Number of AND nodes
    pub and_count: usize,
    /// Number of input nodes
    pub input_count: usize,
    /// Number of output nodes
    pub output_count: usize,
    /// Number of latch nodes
    pub latch_count: usize,
    /// Maximum logic level (depth)
    pub max_level: u32,
    /// Maximum fanout
    pub max_fanout: u32,
    /// Average fanout
    pub avg_fanout: f64,
    /// Total FIT rate
    pub total_fit: f64,
    /// Number of nodes with choices (equivalent alternatives)
    pub choice_node_count: usize,
    /// Total number of choices across all nodes
    pub total_choice_count: usize,
}

impl std::fmt::Display for AigStats {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        writeln!(f, "AIG Statistics:")?;
        writeln!(f, "  Nodes: {} ({} AND)", self.node_count, self.and_count)?;
        writeln!(f, "  Inputs: {}", self.input_count)?;
        writeln!(f, "  Outputs: {}", self.output_count)?;
        writeln!(f, "  Latches: {}", self.latch_count)?;
        writeln!(f, "  Levels: {}", self.max_level)?;
        writeln!(f, "  Max fanout: {}", self.max_fanout)?;
        writeln!(f, "  Avg fanout: {:.2}", self.avg_fanout)?;
        if self.choice_node_count > 0 {
            writeln!(
                f,
                "  Choices: {} nodes with {} alternatives",
                self.choice_node_count, self.total_choice_count
            )?;
        }
        writeln!(f, "  Total FIT: {:.4}", self.total_fit)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn test_aig_creation() {
        let aig = Aig::new("test".to_string());
        assert_eq!(aig.node_count(), 1); // Just const node
        assert_eq!(aig.and_count(), 0);
    }

    #[test]
    fn test_aig_input() {
        let mut aig = Aig::new("test".to_string());
        let a = aig.add_input("a".to_string(), None);
        let b = aig.add_input("b".to_string(), None);

        assert_eq!(aig.input_count(), 2);
        assert!(aig.get_node(a).unwrap().is_input());
        assert!(aig.get_node(b).unwrap().is_input());
    }

    #[test]
    fn test_aig_and() {
        let mut aig = Aig::new("test".to_string());
        let a = aig.add_input("a".to_string(), None);
        let b = aig.add_input("b".to_string(), None);

        let and_lit = aig.add_and(AigLit::new(a), AigLit::new(b));

        assert_eq!(aig.and_count(), 1);
        assert!(!and_lit.inverted);
    }

    #[test]
    fn test_aig_strash() {
        let mut aig = Aig::new("test".to_string());
        let a = aig.add_input("a".to_string(), None);
        let b = aig.add_input("b".to_string(), None);

        // Add same AND twice - should return same node
        let and1 = aig.add_and(AigLit::new(a), AigLit::new(b));
        let and2 = aig.add_and(AigLit::new(a), AigLit::new(b));
        let and3 = aig.add_and(AigLit::new(b), AigLit::new(a)); // Order swapped

        assert_eq!(and1, and2);
        assert_eq!(and1, and3);
        assert_eq!(aig.and_count(), 1);
    }

    #[test]
    fn test_aig_trivial_cases() {
        let mut aig = Aig::new("test".to_string());
        let a = aig.add_input("a".to_string(), None);

        // a & 0 = 0
        let and_zero = aig.add_and(AigLit::new(a), AigLit::false_lit());
        assert_eq!(and_zero, AigLit::false_lit());

        // a & 1 = a
        let and_one = aig.add_and(AigLit::new(a), AigLit::true_lit());
        assert_eq!(and_one, AigLit::new(a));

        // a & a = a
        let and_same = aig.add_and(AigLit::new(a), AigLit::new(a));
        assert_eq!(and_same, AigLit::new(a));

        // a & !a = 0
        let and_comp = aig.add_and(AigLit::new(a), AigLit::not(a));
        assert_eq!(and_comp, AigLit::false_lit());
    }

    #[test]
    fn test_aig_or() {
        let mut aig = Aig::new("test".to_string());
        let a = aig.add_input("a".to_string(), None);
        let b = aig.add_input("b".to_string(), None);

        let or_lit = aig.add_or(AigLit::new(a), AigLit::new(b));

        // OR is implemented as inverted NAND
        assert!(or_lit.inverted);
        assert_eq!(aig.and_count(), 1);
    }

    #[test]
    fn test_aig_xor() {
        let mut aig = Aig::new("test".to_string());
        let a = aig.add_input("a".to_string(), None);
        let b = aig.add_input("b".to_string(), None);

        let xor_lit = aig.add_xor(AigLit::new(a), AigLit::new(b));

        // XOR uses 3 AND nodes
        assert_eq!(aig.and_count(), 3);
        assert!(!xor_lit.is_const());
    }

    #[test]
    fn test_aig_mux() {
        let mut aig = Aig::new("test".to_string());
        let s = aig.add_input("s".to_string(), None);
        let a = aig.add_input("a".to_string(), None);
        let b = aig.add_input("b".to_string(), None);

        let mux_lit = aig.add_mux(AigLit::new(s), AigLit::new(a), AigLit::new(b));

        // MUX uses 3 AND nodes
        assert_eq!(aig.and_count(), 3);
        assert!(!mux_lit.is_const());
    }

    #[test]
    fn test_aig_latch() {
        let mut aig = Aig::new("test".to_string());
        let clk = aig.add_input("clk".to_string(), None);
        let d = aig.add_input("d".to_string(), None);

        let q = aig.add_latch(AigLit::new(d), Some(false), Some(clk), None);

        assert_eq!(aig.latch_count(), 1);
        assert!(aig.get_node(q).unwrap().is_latch());
    }

    #[test]
    fn test_aig_output() {
        let mut aig = Aig::new("test".to_string());
        let a = aig.add_input("a".to_string(), None);
        let b = aig.add_input("b".to_string(), None);
        let and_lit = aig.add_and(AigLit::new(a), AigLit::new(b));

        aig.add_output("y".to_string(), and_lit);

        assert_eq!(aig.output_count(), 1);
        assert_eq!(aig.outputs()[0].0, "y");
    }

    #[test]
    fn test_aig_stats() {
        let mut aig = Aig::new("test".to_string());
        let a = aig.add_input("a".to_string(), None);
        let b = aig.add_input("b".to_string(), None);
        let c = aig.add_input("c".to_string(), None);

        let ab = aig.add_and(AigLit::new(a), AigLit::new(b));
        let abc = aig.add_and(ab, AigLit::new(c));
        aig.add_output("y".to_string(), abc);

        let stats = aig.compute_stats();
        assert_eq!(stats.input_count, 3);
        assert_eq!(stats.and_count, 2);
        assert_eq!(stats.output_count, 1);
        assert_eq!(stats.max_level, 2);
    }

    #[test]
    fn test_safety_info_merge() {
        let a = AigSafetyInfo {
            fit: 0.1,
            classification: Some(CellSafetyClassification::Functional),
            source_cells: vec![CellId(0)],
        };
        let b = AigSafetyInfo {
            fit: 0.2,
            classification: Some(CellSafetyClassification::SafetyMechanism {
                goal_name: "Test".to_string(),
                mechanism_name: "SM1".to_string(),
            }),
            source_cells: vec![CellId(1)],
        };

        let merged = a.merge(&b);

        // Max FIT
        assert!((merged.fit - 0.2).abs() < 0.001);
        // SM takes precedence
        assert!(merged
            .classification
            .as_ref()
            .unwrap()
            .is_safety_mechanism());
        // All sources included
        assert_eq!(merged.source_cells.len(), 2);
    }

    #[test]
    fn test_choice_basic() {
        let mut aig = Aig::new("test".to_string());
        let a = aig.add_input("a".to_string(), None);
        let b = aig.add_input("b".to_string(), None);
        let c = aig.add_input("c".to_string(), None);

        // Create two equivalent implementations: (a & b) and (b & a)
        // In practice, strash would merge these, but for testing we manually add choice
        let ab = aig.add_and(AigLit::new(a), AigLit::new(b));
        let bc = aig.add_and(AigLit::new(b), AigLit::new(c));

        // No choices initially
        assert!(!aig.has_choices(ab.node));
        assert_eq!(aig.choice_node_count(), 0);
        assert_eq!(aig.total_choice_count(), 0);

        // Add bc as a choice for ab
        assert!(aig.add_choice(ab.node, AigLit::new(bc.node)));

        assert!(aig.has_choices(ab.node));
        assert_eq!(aig.choice_node_count(), 1);
        assert_eq!(aig.total_choice_count(), 1);

        let choices = aig.get_choices(ab.node);
        assert_eq!(choices.len(), 1);
        assert_eq!(choices[0].node, bc.node);
        assert!(!choices[0].inverted);
    }

    #[test]
    fn test_choice_inverted() {
        let mut aig = Aig::new("test".to_string());
        let a = aig.add_input("a".to_string(), None);
        let b = aig.add_input("b".to_string(), None);

        let ab = aig.add_and(AigLit::new(a), AigLit::new(b));
        let nab = aig.add_and(AigLit::not(a), AigLit::not(b)); // !(a | b) = !a & !b by De Morgan

        // Add inverted choice
        assert!(aig.add_choice(ab.node, AigLit::not(nab.node)));

        let choices = aig.get_choices(ab.node);
        assert_eq!(choices.len(), 1);
        assert!(choices[0].inverted);
    }

    #[test]
    fn test_choice_no_duplicates() {
        let mut aig = Aig::new("test".to_string());
        let a = aig.add_input("a".to_string(), None);
        let b = aig.add_input("b".to_string(), None);
        let c = aig.add_input("c".to_string(), None);

        // Create genuinely different nodes (not merged by strash)
        let ab = aig.add_and(AigLit::new(a), AigLit::new(b));
        let bc = aig.add_and(AigLit::new(b), AigLit::new(c)); // Different from ab

        // Add the same choice twice
        assert!(aig.add_choice(ab.node, AigLit::new(bc.node)));
        assert!(!aig.add_choice(ab.node, AigLit::new(bc.node))); // Duplicate

        assert_eq!(aig.total_choice_count(), 1);
    }

    #[test]
    fn test_choice_no_self_reference() {
        let mut aig = Aig::new("test".to_string());
        let a = aig.add_input("a".to_string(), None);
        let b = aig.add_input("b".to_string(), None);

        let ab = aig.add_and(AigLit::new(a), AigLit::new(b));

        // Can't add self as choice
        assert!(!aig.add_choice(ab.node, AigLit::new(ab.node)));
        assert_eq!(aig.total_choice_count(), 0);
    }

    #[test]
    fn test_choice_merge_classes() {
        let mut aig = Aig::new("test".to_string());
        let a = aig.add_input("a".to_string(), None);
        let b = aig.add_input("b".to_string(), None);
        let c = aig.add_input("c".to_string(), None);

        let ab = aig.add_and(AigLit::new(a), AigLit::new(b));
        let bc = aig.add_and(AigLit::new(b), AigLit::new(c));
        let ac = aig.add_and(AigLit::new(a), AigLit::new(c));

        // ab has bc as choice
        aig.add_choice(ab.node, AigLit::new(bc.node));
        // ac also is a choice
        aig.add_choice(ac.node, AigLit::new(bc.node));

        // Merge: ab and ac are equivalent
        aig.merge_choice_classes(ab.node, ac.node, false);

        // The smaller ID (ab) should be the representative
        // and should have both bc and ac as choices
        let choices = aig.get_choices(ab.node);
        assert!(choices.len() >= 2); // ac and bc
    }

    #[test]
    fn test_choice_stats() {
        let mut aig = Aig::new("test".to_string());
        let a = aig.add_input("a".to_string(), None);
        let b = aig.add_input("b".to_string(), None);
        let c = aig.add_input("c".to_string(), None);

        let ab = aig.add_and(AigLit::new(a), AigLit::new(b));
        let bc = aig.add_and(AigLit::new(b), AigLit::new(c));
        let ac = aig.add_and(AigLit::new(a), AigLit::new(c));

        aig.add_choice(ab.node, AigLit::new(bc.node));
        aig.add_choice(ab.node, AigLit::new(ac.node));

        let stats = aig.compute_stats();
        assert_eq!(stats.choice_node_count, 1);
        assert_eq!(stats.total_choice_count, 2);
    }

    #[test]
    fn test_choice_clear() {
        let mut aig = Aig::new("test".to_string());
        let a = aig.add_input("a".to_string(), None);
        let b = aig.add_input("b".to_string(), None);
        let c = aig.add_input("c".to_string(), None);

        // Create genuinely different nodes
        let ab = aig.add_and(AigLit::new(a), AigLit::new(b));
        let bc = aig.add_and(AigLit::new(b), AigLit::new(c));

        aig.add_choice(ab.node, AigLit::new(bc.node));
        assert_eq!(aig.choice_node_count(), 1);

        aig.clear_choices();
        assert_eq!(aig.choice_node_count(), 0);
        assert_eq!(aig.total_choice_count(), 0);
    }
}
