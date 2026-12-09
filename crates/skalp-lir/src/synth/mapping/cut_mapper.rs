//! Cut-Based Technology Mapping
//!
//! This module implements the core cut-based mapping algorithm that
//! maps an AIG to technology library cells.
//!
//! # Features
//!
//! - Priority-based cut selection (area, delay, balanced)
//! - Two-phase mapping: delay-optimal + area recovery
//! - Choice-aware mapping for exploring equivalent implementations

use super::{CellMatcher, CutMatch, MappedNode, MappingObjective, MappingStats};
use crate::synth::cuts::{CutEnumeration, CutParams, CutPriority};
use crate::synth::{Aig, AigLit, AigNode, AigNodeId, Cut};
use crate::tech_library::TechLibrary;
use indexmap::IndexMap;
use std::collections::HashSet;

/// Configuration for the cut-based mapper
#[derive(Debug, Clone)]
pub struct CutMapperConfig {
    /// Maximum cut size (K)
    pub cut_size: usize,
    /// Maximum cuts per node
    pub max_cuts: usize,
    /// Whether to use priority-based cut enumeration
    pub use_priority_cuts: bool,
    /// Whether to enable area recovery phase
    pub area_recovery: bool,
    /// Area recovery iterations
    pub recovery_iterations: usize,
    /// Whether to use choice nodes for exploration
    pub use_choices: bool,
    /// Delay (ps) the logic between registers may take, on a library whose
    /// cells give real delays: the mapper takes the smallest cover that
    /// meets it, or its fastest cover where that is slower still. `None`
    /// there asks for the smallest cover at any speed. Unused on libraries
    /// without real delays, which are mapped as fast as they go.
    pub target_delay: Option<f64>,
}

/// Share of the clock period the mapper gives to the cells of a path. The
/// rest is left for what it cannot see: wires, the capturing register's
/// setup time, clock skew and delays at the design's inputs and outputs.
pub(super) const CELL_SHARE_OF_PERIOD: f64 = 0.7;

fn target_delay_for(library: &crate::tech_library::TechLibrary) -> Option<f64> {
    library
        .mapping_clock_period_ps
        .map(|period| period * CELL_SHARE_OF_PERIOD)
}

impl Default for CutMapperConfig {
    fn default() -> Self {
        Self {
            cut_size: 4,
            max_cuts: 12,
            use_priority_cuts: true,
            area_recovery: true,
            recovery_iterations: 4,
            use_choices: false,
            target_delay: None,
        }
    }
}

impl CutMapperConfig {
    /// Configuration for fast mapping (minimal optimization)
    pub fn fast() -> Self {
        Self {
            cut_size: 4,
            max_cuts: 4,
            use_priority_cuts: false,
            area_recovery: false,
            recovery_iterations: 0,
            use_choices: false,
            target_delay: None,
        }
    }

    /// Configuration for best quality mapping
    pub fn quality() -> Self {
        Self {
            cut_size: 6,
            max_cuts: 12,
            use_priority_cuts: true,
            area_recovery: true,
            recovery_iterations: 3,
            use_choices: true,
            target_delay: None,
        }
    }

    /// Set cut size (for configuring based on library LUT size)
    pub fn with_cut_size(mut self, k: usize) -> Self {
        self.cut_size = k;
        self
    }

    /// Configuration optimized for a specific library
    ///
    /// For FPGA libraries with lut_size, uses that as the cut size.
    /// For ASIC libraries, uses a larger cut size for more optimization freedom.
    pub fn for_library(library: &crate::tech_library::TechLibrary) -> Self {
        let cut_size = library.max_lut_inputs();
        Self {
            cut_size,
            max_cuts: if cut_size <= 4 { 12 } else { 16 },
            use_priority_cuts: true,
            area_recovery: true,
            recovery_iterations: 5,
            use_choices: false,
            target_delay: target_delay_for(library),
        }
    }

    /// Fast configuration optimized for a specific library
    pub fn fast_for_library(library: &crate::tech_library::TechLibrary) -> Self {
        Self {
            cut_size: library.max_lut_inputs(),
            max_cuts: 4,
            use_priority_cuts: false,
            area_recovery: false,
            recovery_iterations: 0,
            use_choices: false,
            target_delay: target_delay_for(library),
        }
    }

    /// Quality configuration optimized for a specific library
    pub fn quality_for_library(library: &crate::tech_library::TechLibrary) -> Self {
        let cut_size = library.max_lut_inputs();
        Self {
            cut_size,
            max_cuts: if cut_size <= 4 { 16 } else { 20 },
            use_priority_cuts: true,
            area_recovery: true,
            recovery_iterations: 8,
            use_choices: true,
            target_delay: target_delay_for(library),
        }
    }
}

/// Cut-based technology mapper
pub struct CutMapper {
    /// Cell matcher
    pub(super) matcher: CellMatcher,
    /// Cut parameters
    cut_params: CutParams,
    /// Mapping objective
    objective: MappingObjective,
    /// Area weight (for balanced objective)
    area_weight: f64,
    /// Delay weight (for balanced objective)
    delay_weight: f64,
    /// Mapper configuration
    pub(super) config: CutMapperConfig,
}

impl CutMapper {
    /// Create a mapper that uses cells from a technology library
    ///
    /// This is the only way to create a CutMapper for production use.
    /// The mapper will only use cells available in the library.
    pub fn from_library(library: &TechLibrary) -> Self {
        Self {
            matcher: CellMatcher::from_library(library),
            cut_params: CutParams::default(),
            objective: MappingObjective::Balanced,
            area_weight: 1.0,
            delay_weight: 1.0,
            config: CutMapperConfig::default(),
        }
    }

    /// Create mapper from library with specific configuration
    pub fn from_library_with_config(library: &TechLibrary, config: CutMapperConfig) -> Self {
        let cut_params = CutParams {
            k: config.cut_size,
            max_cuts: config.max_cuts,
            use_choices: config.use_choices,
            ..Default::default()
        };

        Self {
            matcher: CellMatcher::from_library(library),
            cut_params,
            objective: MappingObjective::Balanced,
            area_weight: 1.0,
            delay_weight: 1.0,
            config,
        }
    }

    /// Create mapper from library with specific objective
    pub fn from_library_with_objective(library: &TechLibrary, objective: MappingObjective) -> Self {
        Self {
            matcher: CellMatcher::from_library(library),
            cut_params: CutParams::default(),
            objective,
            area_weight: 1.0,
            delay_weight: 1.0,
            config: CutMapperConfig::default(),
        }
    }

    /// Create a new mapper with hardcoded cells for testing only
    #[cfg(test)]
    #[allow(clippy::new_without_default)]
    pub fn new() -> Self {
        Self {
            matcher: CellMatcher::new(),
            cut_params: CutParams::default(),
            objective: MappingObjective::Balanced,
            area_weight: 1.0,
            delay_weight: 1.0,
            config: CutMapperConfig::default(),
        }
    }

    /// Create mapper with specific objective for testing only
    #[cfg(test)]
    pub fn with_objective(objective: MappingObjective) -> Self {
        Self {
            matcher: CellMatcher::new(),
            cut_params: CutParams::default(),
            objective,
            area_weight: 1.0,
            delay_weight: 1.0,
            config: CutMapperConfig::default(),
        }
    }

    /// Create mapper with specific configuration for testing only
    #[cfg(test)]
    pub fn with_config(config: CutMapperConfig) -> Self {
        let cut_params = CutParams {
            k: config.cut_size,
            max_cuts: config.max_cuts,
            use_choices: config.use_choices,
            ..Default::default()
        };

        Self {
            matcher: CellMatcher::new(),
            cut_params,
            objective: MappingObjective::Balanced,
            area_weight: 1.0,
            delay_weight: 1.0,
            config,
        }
    }

    /// Set the mapping objective
    pub fn set_objective(&mut self, objective: MappingObjective) {
        self.objective = objective;
    }

    /// Set weights for balanced mapping
    pub fn set_weights(&mut self, area_weight: f64, delay_weight: f64) {
        self.area_weight = area_weight;
        self.delay_weight = delay_weight;
    }

    /// Set configuration
    pub fn set_config(&mut self, config: CutMapperConfig) {
        self.config = config.clone();
        self.cut_params.k = config.cut_size;
        self.cut_params.max_cuts = config.max_cuts;
        self.cut_params.use_choices = config.use_choices;
    }

    /// Map an AIG to a technology netlist
    pub fn map(&self, aig: &Aig) -> MappingResult {
        if self.config.use_priority_cuts && self.config.area_recovery {
            self.map_with_recovery(aig)
        } else if self.config.use_priority_cuts {
            self.map_with_priority(aig)
        } else {
            self.map_basic(aig)
        }
    }

    /// Two-phase mapping: delay-optimal followed by area recovery
    fn map_with_recovery(&self, aig: &Aig) -> MappingResult {
        // Phase 1: Delay-optimal mapping
        let mut params = self.cut_params.clone();
        params.priority = CutPriority::Delay;

        let has_any_choices = aig.choice_node_count() > 0;
        let cuts = if self.config.use_choices && has_any_choices {
            CutEnumeration::enumerate_with_choices(aig, params.clone())
        } else {
            CutEnumeration::enumerate_with_priority(aig, params.clone())
        };

        let mut result = self.map_internal(aig, &cuts);
        let initial_delay = result.stats.critical_delay;

        // Phase 2: Area recovery with delay bound
        if self.config.area_recovery && self.config.recovery_iterations > 0 {
            // Area is recovered at the delay-optimal depth: a slower
            // mapping is a lower Fmax, which area cannot buy back.
            let delay_bound = self.required_delay(initial_delay) + 1e-6;

            for _ in 0..self.config.recovery_iterations {
                params.priority = CutPriority::AreaWithDelayBound;
                params.delay_bound = delay_bound as f32;

                let recovery_cuts = if self.config.use_choices {
                    CutEnumeration::enumerate_with_choices(aig, params.clone())
                } else {
                    CutEnumeration::enumerate_with_priority(aig, params.clone())
                };

                let recovery_result = self.map_internal(aig, &recovery_cuts);

                // Accept if area improved without violating delay
                if recovery_result.stats.total_area < result.stats.total_area
                    && recovery_result.stats.critical_delay <= delay_bound
                {
                    result = recovery_result;
                }
            }
        }

        result
    }

    /// Priority-based mapping (single phase)
    fn map_with_priority(&self, aig: &Aig) -> MappingResult {
        let mut params = self.cut_params.clone();
        params.priority = match self.objective {
            MappingObjective::Area => CutPriority::Area,
            MappingObjective::Delay => CutPriority::Delay,
            MappingObjective::Balanced => CutPriority::AreaDelay,
        };

        let cuts = if self.config.use_choices {
            CutEnumeration::enumerate_with_choices(aig, params)
        } else {
            CutEnumeration::enumerate_with_priority(aig, params)
        };

        self.map_internal(aig, &cuts)
    }

    /// Single-pass mapping on a small cut set, ranked by depth so the
    /// cuts that save levels are kept (the forward pass picks the
    /// delay-optimal cut of each node).
    fn map_basic(&self, aig: &Aig) -> MappingResult {
        let mut params = self.cut_params.clone();
        params.priority = CutPriority::Delay;
        let cuts = CutEnumeration::enumerate_with_priority(aig, params);
        self.map_internal(aig, &cuts)
    }

    /// Internal mapping implementation — ABC's `if` algorithm.
    ///
    /// Three phases:
    /// 1. **Forward pass**: Compute delay-optimal mapping for each node
    /// 2. **Backward covering**: Select which nodes need cells (from outputs back)
    /// 3. **Area recovery**: Re-select cuts to minimize area within delay budget
    ///
    /// Reference: Mishchenko, Chatterjee, Brayton. "Combinational and sequential
    /// mapping with priority cuts." DAC 2007.
    fn map_internal(&self, aig: &Aig, cuts: &CutEnumeration) -> MappingResult {
        if self.matcher.maps_phases() {
            return self.map_phased(aig, cuts);
        }
        let topo_order = self.topological_sort(aig);

        // ──────────────────────────────────────────────────────────────
        // Phase 1: Forward pass — compute best cut for each AND node
        // ──────────────────────────────────────────────────────────────
        // For each node, store: (best_cut, delay, area_flow)
        let mut node_delay: IndexMap<AigNodeId, f64> = IndexMap::new();
        let mut node_area_flow: IndexMap<AigNodeId, f64> = IndexMap::new();
        let mut node_best_cut: IndexMap<AigNodeId, Option<CutMatch>> = IndexMap::new();

        // Compute fanout counts for area flow
        let mut fanout_count: IndexMap<AigNodeId, usize> = IndexMap::new();
        for (id, node) in aig.iter_nodes() {
            if let AigNode::And { left, right } = node {
                *fanout_count.entry(left.node).or_insert(0) += 1;
                *fanout_count.entry(right.node).or_insert(0) += 1;
            }
            if let AigNode::Latch { data, .. } = node {
                *fanout_count.entry(data.node).or_insert(0) += 1;
            }
        }
        // Output consumers
        for (_, lit) in aig.outputs() {
            *fanout_count.entry(lit.node).or_insert(0) += 1;
        }

        for &node_id in &topo_order {
            let Some(node) = aig.get_node(node_id) else {
                continue;
            };

            match node {
                AigNode::Input { .. } | AigNode::Const => {
                    node_delay.insert(node_id, 0.0);
                    node_area_flow.insert(node_id, 0.0);
                    node_best_cut.insert(node_id, None);
                }
                AigNode::Latch { .. } | AigNode::Barrier { .. } => {
                    node_delay.insert(node_id, 0.0); // Latch output starts a new timing path
                    node_area_flow.insert(node_id, 0.0);
                    node_best_cut.insert(node_id, None);
                }
                AigNode::And { left, right } => {
                    let best = self.find_best_match_if(
                        aig,
                        node_id,
                        cuts,
                        &node_delay,
                        &node_area_flow,
                        &fanout_count,
                    );

                    if let Some(ref match_) = best {
                        let arrival = self.compute_arrival(&match_.cut, &node_delay);
                        node_delay.insert(node_id, arrival + match_.delay);

                        // ABC-style area flow: each leaf's contribution divided by its fanout
                        let leaf_area: f64 = match_
                            .cut
                            .leaves
                            .iter()
                            .map(|l| {
                                let af = node_area_flow.get(l).copied().unwrap_or(0.0);
                                let leaf_fo = fanout_count.get(l).copied().unwrap_or(1).max(1);
                                af / leaf_fo as f64
                            })
                            .sum();
                        let fo = fanout_count.get(&node_id).copied().unwrap_or(1).max(1);
                        node_area_flow.insert(node_id, (match_.area + leaf_area) / fo as f64);
                    } else {
                        // AND2 fallback
                        let left_d = node_delay.get(&left.node).copied().unwrap_or(0.0);
                        let right_d = node_delay.get(&right.node).copied().unwrap_or(0.0);
                        node_delay.insert(node_id, left_d.max(right_d) + 25.0);
                        node_area_flow.insert(node_id, 2.0);
                    }

                    node_best_cut.insert(node_id, best);
                }
            }
        }

        let global_required = node_delay.values().copied().fold(0.0f64, f64::max);

        // ──────────────────────────────────────────────────────────────
        // Phase 2: Backward covering — determine which nodes need cells
        // ──────────────────────────────────────────────────────────────
        // Start from outputs and latch data inputs, walk backward through
        // selected cuts. Only cut roots become mapped cells.
        let roots = Self::cover_roots(aig);
        let mut required_nodes = Self::cover(aig, &roots, &node_best_cut);

        // ──────────────────────────────────────────────────────────────
        // Phase 3: Area recovery under required times
        // ──────────────────────────────────────────────────────────────
        // Each cell on the cover gets a required time: the delay-optimal
        // depth at the roots, carried back through the chosen cuts. A pass
        // then walks the nodes in topological order, recomputes each arrival
        // from the cuts as they now stand, and takes the cut with the least
        // area flow that still arrives by the node's required time. A node's
        // previous cut always still meets it, so recovery never makes the
        // mapping deeper than the delay-optimal one.
        let fastest = roots
            .iter()
            .filter_map(|n| node_delay.get(n))
            .copied()
            .fold(0.0f64, f64::max);
        let target = self.required_delay(fastest);
        let recovery_iters = self.config.recovery_iterations.min(8);
        const EPS: f64 = 1e-6;

        for _iter in 0..recovery_iters {
            let required = Self::required_times(
                aig,
                &topo_order,
                &roots,
                &required_nodes,
                &node_best_cut,
                target,
            );

            // References from the current cover, for area flow.
            let mut ref_counts: IndexMap<AigNodeId, usize> = IndexMap::new();
            for &nid in &required_nodes {
                if let Some(Some(m)) = node_best_cut.get(&nid) {
                    for &leaf in &m.cut.leaves {
                        *ref_counts.entry(leaf).or_insert(0) += 1;
                    }
                } else if let Some(AigNode::And { left, right }) = aig.get_node(nid) {
                    *ref_counts.entry(left.node).or_insert(0) += 1;
                    *ref_counts.entry(right.node).or_insert(0) += 1;
                }
            }
            let refs_of = |n: &AigNodeId| ref_counts.get(n).copied().unwrap_or(1).max(1) as f64;

            let mut changed = false;
            for &node_id in &topo_order {
                let Some(AigNode::And { left, right }) = aig.get_node(node_id) else {
                    continue;
                };
                let req = required.get(&node_id).copied().unwrap_or(f64::INFINITY);
                let refs = refs_of(&node_id);
                let flow_of = |cut: &Cut, area: f64| {
                    let leaves: f64 = cut
                        .leaves
                        .iter()
                        .map(|l| node_area_flow.get(l).copied().unwrap_or(0.0) / refs_of(l))
                        .sum();
                    (area + leaves) / refs
                };

                let current = node_best_cut.get(&node_id).cloned().flatten();
                // (area flow, arrival, match)
                let mut best: Option<(f64, f64, CutMatch)> = None;
                let mut consider = |flow: f64, arrival: f64, m: CutMatch| {
                    if arrival > req + EPS {
                        return;
                    }
                    let better = match &best {
                        None => true,
                        Some((f, a, _)) => flow < f - EPS || (flow < f + EPS && arrival < a - EPS),
                    };
                    if better {
                        best = Some((flow, arrival, m));
                    }
                };
                if let Some(m) = &current {
                    let arrival = self.compute_arrival(&m.cut, &node_delay) + m.delay;
                    consider(flow_of(&m.cut, m.area), arrival, m.clone());
                }
                if let Some(cut_set) = cuts.get_cuts(node_id) {
                    for cut in &cut_set.cuts {
                        if cut.leaves.is_empty()
                            || (cut.leaves.len() == 1 && cut.leaves[0] == node_id)
                        {
                            continue;
                        }
                        let arrival = self.compute_arrival(cut, &node_delay);
                        for mut m in self.matcher.find_matches(cut.truth_table, cut.leaves.len()) {
                            m.cut = cut.clone();
                            let total = arrival + m.delay;
                            let flow = flow_of(cut, m.area);
                            consider(flow, total, m);
                        }
                    }
                }

                let chosen = match best {
                    Some((_, _, m)) => Some(m),
                    None => current.clone(),
                };
                let (arrival, flow) = match &chosen {
                    Some(m) => (
                        self.compute_arrival(&m.cut, &node_delay) + m.delay,
                        flow_of(&m.cut, m.area),
                    ),
                    None => {
                        let l = node_delay.get(&left.node).copied().unwrap_or(0.0);
                        let r = node_delay.get(&right.node).copied().unwrap_or(0.0);
                        (l.max(r) + 25.0, 2.0)
                    }
                };
                let same = match (&chosen, &current) {
                    (Some(a), Some(b)) => {
                        a.cut.leaves == b.cut.leaves
                            && a.cell_type == b.cell_type
                            && a.output_inverted == b.output_inverted
                    }
                    (None, None) => true,
                    _ => false,
                };
                changed |= !same;
                node_delay.insert(node_id, arrival);
                node_area_flow.insert(node_id, flow);
                node_best_cut.insert(node_id, chosen);
            }

            required_nodes = Self::cover(aig, &roots, &node_best_cut);
            if !changed {
                break;
            }
        }

        self.complement_nodes_read_inverted(aig, &required_nodes, &mut node_best_cut);

        // ──────────────────────────────────────────────────────────────
        // Phase 4: Build result — only map required AND nodes
        // ──────────────────────────────────────────────────────────────
        let mut result = MappingResult::new();

        for &node_id in &topo_order {
            if !required_nodes.contains(&node_id) {
                continue;
            }
            let Some(node) = aig.get_node(node_id) else {
                continue;
            };

            match node {
                AigNode::Latch { data, .. } => {
                    result.stats.record_cell("DFF_X1", 4.0);
                    result.mapped_nodes.insert(
                        node_id,
                        MappedNode {
                            cell_type: "DFF_X1".to_string(),
                            inputs: vec![(data.node, data.inverted)],
                            area: 4.0,
                            delay: 50.0,
                            output_inverted: false,
                            truth_table: None,
                            pin_mapping: None,
                        },
                    );
                }
                AigNode::Barrier { data, .. } => {
                    result.stats.record_cell("BARRIER_X1", 2.0);
                    result.mapped_nodes.insert(
                        node_id,
                        MappedNode {
                            cell_type: "BARRIER_X1".to_string(),
                            inputs: vec![(data.node, data.inverted)],
                            area: 2.0,
                            delay: 30.0,
                            output_inverted: false,
                            truth_table: None,
                            pin_mapping: None,
                        },
                    );
                }
                AigNode::And { left, right } => {
                    if let Some(Some(match_)) = node_best_cut.get(&node_id) {
                        let inputs: Vec<(AigNodeId, bool)> = match_
                            .cut
                            .leaves
                            .iter()
                            .zip(match_.input_inversions.iter())
                            .map(|(&leaf, &inv)| (leaf, inv))
                            .collect();

                        result.stats.record_cell(&match_.cell_type, match_.area);
                        result.mapped_nodes.insert(
                            node_id,
                            MappedNode {
                                cell_type: match_.cell_type.clone(),
                                inputs,
                                area: match_.area,
                                delay: match_.delay,
                                output_inverted: match_.output_inverted,
                                truth_table: Some(match_.cut.truth_table),
                                pin_mapping: Some(match_.pin_mapping.clone()),
                            },
                        );
                    } else {
                        // AND2 fallback
                        result.stats.record_cell("AND2_X1", 2.0);
                        result.mapped_nodes.insert(
                            node_id,
                            MappedNode {
                                cell_type: "AND2_X1".to_string(),
                                inputs: vec![
                                    (left.node, left.inverted),
                                    (right.node, right.inverted),
                                ],
                                area: 2.0,
                                delay: 25.0,
                                output_inverted: false,
                                truth_table: Some(0x8),
                                pin_mapping: None,
                            },
                        );
                    }
                }
                _ => {}
            }
        }

        // Step 3: Add inverters for inverted output signals
        self.add_output_inverters(aig, &mut result, &node_delay);

        // Critical delay of the cover: the latest arrival at a root.
        result.stats.critical_delay = roots
            .iter()
            .filter_map(|n| node_delay.get(n))
            .copied()
            .fold(0.0, f64::max);

        result
    }

    /// The delay the cover may take, given the fastest cover's: that delay,
    /// or with real cell delays the target where it is slower (any delay
    /// without a target)
    pub(super) fn required_delay(&self, fastest: f64) -> f64 {
        if !self.matcher.has_real_delays() {
            return fastest;
        }
        match self.config.target_delay {
            Some(target) => fastest.max(target),
            None => f64::INFINITY,
        }
    }

    /// Give a node that is only ever read inverted the cell of its
    /// complement, where the library has one.
    ///
    /// Cuts are functions of their leaves' own values, so a node that feeds
    /// other cells is needed as it is. A node read only by outputs and
    /// register pins, and by all of them inverted (`q = !(a & b)`), is
    /// different: built as it is, it needs an inverter after its cell, while
    /// the cell of its complement (a NAND) drives those readers directly.
    fn complement_nodes_read_inverted(
        &self,
        aig: &Aig,
        covered: &HashSet<AigNodeId>,
        best_cut: &mut IndexMap<AigNodeId, Option<CutMatch>>,
    ) {
        if self.matcher.has_universal_lut() {
            // A LUT computes either polarity
            return;
        }
        let mut plain: HashSet<AigNodeId> = HashSet::new();
        let mut inverted: HashSet<AigNodeId> = HashSet::new();
        let mut read = |lit: AigLit| {
            if lit.inverted {
                inverted.insert(lit.node);
            } else {
                plain.insert(lit.node);
            }
        };
        for &node_id in covered {
            if let Some(Some(m)) = best_cut.get(&node_id) {
                m.cut
                    .leaves
                    .iter()
                    .for_each(|&leaf| read(AigLit::new(leaf)));
            } else if let Some(AigNode::And { left, right }) = aig.get_node(node_id) {
                read(*left);
                read(*right);
            }
        }
        for (_, lit) in aig.outputs() {
            read(*lit);
        }
        for (_, node) in aig.iter_nodes() {
            match node {
                AigNode::Latch {
                    data, clock, reset, ..
                } => {
                    read(*data);
                    clock.iter().for_each(|&c| read(AigLit::new(c)));
                    reset.iter().for_each(|&r| read(r));
                }
                AigNode::Barrier {
                    data,
                    enable,
                    clock,
                    reset,
                    ..
                } => {
                    read(*data);
                    enable.iter().for_each(|&e| read(e));
                    clock.iter().for_each(|&c| read(AigLit::new(c)));
                    reset.iter().for_each(|&r| read(r));
                }
                _ => {}
            }
        }

        for &node_id in covered {
            if plain.contains(&node_id) || !inverted.contains(&node_id) {
                continue;
            }
            let Some(Some(current)) = best_cut.get(&node_id) else {
                continue;
            };
            if current.output_inverted {
                continue;
            }
            let leaves = current.cut.leaves.len();
            let Some(mut complement) = self
                .matcher
                .find_complement_cell(current.cut.truth_table, leaves)
            else {
                continue;
            };
            if complement.area >= current.area + self.matcher.inverter_area() {
                continue;
            }
            complement.cut = current.cut.clone();
            best_cut.insert(node_id, Some(complement));
        }
    }

    /// Nodes the cover must compute: output drivers and the data, enable,
    /// clock and reset inputs of latches and barriers.
    fn cover_roots(aig: &Aig) -> Vec<AigNodeId> {
        let mut roots: Vec<AigNodeId> = aig
            .outputs()
            .iter()
            .map(|(_, lit)| lit.node)
            .filter(|&n| n != AigNodeId::FALSE)
            .collect();
        for (_, node) in aig.iter_nodes() {
            match node {
                AigNode::Latch {
                    data, clock, reset, ..
                } => {
                    roots.push(data.node);
                    roots.extend(clock.iter().copied());
                    roots.extend(reset.iter().map(|r| r.node));
                }
                AigNode::Barrier {
                    data,
                    enable,
                    clock,
                    reset,
                    ..
                } => {
                    roots.push(data.node);
                    roots.extend(enable.iter().map(|e| e.node));
                    roots.extend(clock.iter().copied());
                    roots.extend(reset.iter().map(|r| r.node));
                }
                _ => {}
            }
        }
        roots
    }

    /// The nodes that become cells: everything reachable from `roots`
    /// through the chosen cuts (both inputs of an AND without one).
    fn cover(
        aig: &Aig,
        roots: &[AigNodeId],
        best_cut: &IndexMap<AigNodeId, Option<CutMatch>>,
    ) -> HashSet<AigNodeId> {
        let mut covered: HashSet<AigNodeId> = HashSet::new();
        let mut worklist: Vec<AigNodeId> = roots.to_vec();
        while let Some(node_id) = worklist.pop() {
            if !covered.insert(node_id) {
                continue;
            }
            if let Some(Some(m)) = best_cut.get(&node_id) {
                worklist.extend(m.cut.leaves.iter().copied());
            } else if let Some(AigNode::And { left, right }) = aig.get_node(node_id) {
                worklist.push(left.node);
                worklist.push(right.node);
            }
        }
        covered
    }

    /// Required time of each covered node: `target` at the roots, less each
    /// chosen cell's delay going back through the cover.
    fn required_times(
        aig: &Aig,
        topo_order: &[AigNodeId],
        roots: &[AigNodeId],
        covered: &HashSet<AigNodeId>,
        best_cut: &IndexMap<AigNodeId, Option<CutMatch>>,
        target: f64,
    ) -> std::collections::HashMap<AigNodeId, f64> {
        let mut required: std::collections::HashMap<AigNodeId, f64> =
            roots.iter().map(|&r| (r, target)).collect();
        for &node_id in topo_order.iter().rev() {
            if !covered.contains(&node_id) {
                continue;
            }
            let Some(&req) = required.get(&node_id) else {
                continue;
            };
            let (leaves, delay): (Vec<AigNodeId>, f64) = match best_cut.get(&node_id) {
                Some(Some(m)) => (m.cut.leaves.clone(), m.delay),
                _ => match aig.get_node(node_id) {
                    Some(AigNode::And { left, right }) => (vec![left.node, right.node], 25.0),
                    _ => continue,
                },
            };
            for leaf in leaves {
                let slot = required.entry(leaf).or_insert(f64::INFINITY);
                *slot = slot.min(req - delay);
            }
        }
        required
    }

    /// Find the best cut match for a node
    fn find_best_match(
        &self,
        aig: &Aig,
        node_id: AigNodeId,
        cuts: &CutEnumeration,
        node_delay: &IndexMap<AigNodeId, f64>,
        node_area: &IndexMap<AigNodeId, f64>,
    ) -> Option<CutMatch> {
        let cut_set = cuts.get_cuts(node_id)?;

        let mut best: Option<CutMatch> = None;
        let mut best_cost = f64::MAX;

        for cut in &cut_set.cuts {
            // Skip trivial cuts (empty leaves or self-referencing)
            if cut.leaves.is_empty() {
                continue;
            }
            if cut.leaves.len() == 1 && cut.leaves[0] == node_id {
                continue;
            }

            // Find matching cells
            let matches = self.matcher.find_matches(cut.truth_table, cut.leaves.len());

            for mut match_ in matches {
                // Copy cut leaves to the match
                match_.cut = cut.clone();

                // Compute cost based on objective
                let arrival = self.compute_arrival(cut, node_delay);
                let area = self.compute_cut_area(cut, node_area);

                let cost = match self.objective {
                    MappingObjective::Area => area + match_.area,
                    MappingObjective::Delay => arrival + match_.delay,
                    MappingObjective::Balanced => {
                        self.area_weight * (area + match_.area)
                            + self.delay_weight * (arrival + match_.delay)
                    }
                };

                if cost < best_cost {
                    best_cost = cost;
                    best = Some(match_);
                }
            }
        }

        best
    }

    /// Find the best cut match for a node using ABC's `if` cost function.
    ///
    /// Uses delay as primary criterion, then area flow as tie-breaker.
    /// This ensures delay-optimal mapping in the forward pass.
    fn find_best_match_if(
        &self,
        aig: &Aig,
        node_id: AigNodeId,
        cuts: &CutEnumeration,
        node_delay: &IndexMap<AigNodeId, f64>,
        node_area_flow: &IndexMap<AigNodeId, f64>,
        fanout_count: &IndexMap<AigNodeId, usize>,
    ) -> Option<CutMatch> {
        let cut_set = cuts.get_cuts(node_id)?;

        let mut best: Option<CutMatch> = None;
        let mut best_delay = f64::MAX;
        let mut best_area_flow = f64::MAX;
        let mut best_num_leaves = usize::MAX;

        for cut in &cut_set.cuts {
            if cut.leaves.is_empty() {
                continue;
            }
            if cut.leaves.len() == 1 && cut.leaves[0] == node_id {
                continue;
            }

            let matches = self.matcher.find_matches(cut.truth_table, cut.leaves.len());

            for mut match_ in matches {
                match_.cut = cut.clone();

                let arrival = self.compute_arrival(cut, node_delay);
                let total_delay = arrival + match_.delay;

                // ABC-style area flow: divide each leaf's contribution by its fanout
                // to avoid over-counting shared nodes. This properly incentivizes
                // larger cuts that cover more internal logic.
                let leaf_area: f64 = cut
                    .leaves
                    .iter()
                    .map(|l| {
                        let af = node_area_flow.get(l).copied().unwrap_or(0.0);
                        let leaf_fo = fanout_count.get(l).copied().unwrap_or(1).max(1);
                        af / leaf_fo as f64
                    })
                    .sum();
                let fo = fanout_count.get(&node_id).copied().unwrap_or(1).max(1);
                let area_flow = (match_.area + leaf_area) / fo as f64;

                // Selection: minimize delay first, then area flow within delay band
                // Within the same delay tier, accept ANY area improvement (no 5% threshold)
                // and prefer larger cuts that cover more logic when area is similar
                let is_better = total_delay < best_delay - 0.01
                    || (total_delay < best_delay + 0.01
                        && (area_flow < best_area_flow - 0.001
                            || ((area_flow - best_area_flow).abs() < 0.001
                                && cut.leaves.len() > best_num_leaves)));

                if is_better {
                    best_delay = total_delay;
                    best_area_flow = area_flow;
                    best_num_leaves = cut.leaves.len();
                    best = Some(match_);
                }
            }
        }

        best
    }

    /// Compute arrival time for a cut (max of leaf arrivals)
    fn compute_arrival(&self, cut: &Cut, node_delay: &IndexMap<AigNodeId, f64>) -> f64 {
        cut.leaves
            .iter()
            .filter_map(|&leaf| node_delay.get(&leaf).copied())
            .fold(0.0, f64::max)
    }

    /// Compute area for a cut using area flow
    /// Area flow divides the cost of each leaf by its fanout count,
    /// giving a more accurate estimate of the marginal cost of using this cut
    fn compute_cut_area(&self, cut: &Cut, node_area: &IndexMap<AigNodeId, f64>) -> f64 {
        // Use the cut's pre-computed area_flow if available
        if cut.area_flow > 0.0 {
            return cut.area_flow as f64;
        }

        // Otherwise, sum the areas of the cut leaves
        // This gives an upper bound on the area contribution
        cut.leaves
            .iter()
            .filter_map(|&leaf| node_area.get(&leaf).copied())
            .sum()
    }

    /// Add inverters for inverted outputs
    fn add_output_inverters(
        &self,
        aig: &Aig,
        result: &mut MappingResult,
        node_delay: &IndexMap<AigNodeId, f64>,
    ) {
        for (name, lit) in aig.outputs() {
            if lit.inverted {
                // Need to add an inverter
                let inv_area = 1.0;
                let inv_delay = 15.0;

                result.stats.record_cell("INV_X1", inv_area);
                // Note: We're tracking this for statistics but not adding to mapped_nodes
                // since the output inverter is handled in netlisting
            }
        }
    }

    /// Topological sort of AIG nodes
    pub(super) fn topological_sort(&self, aig: &Aig) -> Vec<AigNodeId> {
        // A node's chosen cut may read its alternatives' nodes, which are
        // newer than it: order by choices too
        if self.config.use_choices && aig.choice_node_count() > 0 {
            return aig.choice_topological_order();
        }
        let mut order = Vec::new();
        let mut visited = HashSet::new();

        fn visit(
            aig: &Aig,
            node: AigNodeId,
            visited: &mut HashSet<AigNodeId>,
            order: &mut Vec<AigNodeId>,
        ) {
            if visited.contains(&node) {
                return;
            }
            visited.insert(node);

            // Only AND edges are combinational. A latch's (or barrier's) data
            // is read at the next clock edge: following it would let a
            // sequential loop put a node ahead of one of its fanins, which
            // the forward pass would then take to arrive at time 0.
            if let Some(AigNode::And { left, right }) = aig.get_node(node) {
                visit(aig, left.node, visited, order);
                visit(aig, right.node, visited, order);
            }

            order.push(node);
        }

        for (id, _) in aig.iter_nodes() {
            visit(aig, id, &mut visited, &mut order);
        }

        order
    }
}

/// Result of technology mapping
#[derive(Debug, Clone)]
pub struct MappingResult {
    /// Mapped nodes
    pub mapped_nodes: IndexMap<AigNodeId, MappedNode>,
    /// A second cell for a node, computing the polarity its cell in
    /// `mapped_nodes` does not: where both polarities are read and an
    /// inverter after the one cell would be too slow
    pub complements: IndexMap<AigNodeId, MappedNode>,
    /// Mapping statistics
    pub stats: MappingStats,
}

impl MappingResult {
    /// Create new empty result
    pub fn new() -> Self {
        Self {
            mapped_nodes: IndexMap::new(),
            complements: IndexMap::new(),
            stats: MappingStats::new(),
        }
    }

    /// Get a mapped node
    pub fn get_node(&self, id: AigNodeId) -> Option<&MappedNode> {
        self.mapped_nodes.get(&id)
    }

    /// Check if mapping was successful
    pub fn is_success(&self) -> bool {
        !self.mapped_nodes.is_empty()
    }
}

impl Default for MappingResult {
    fn default() -> Self {
        Self::new()
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// A five-input XOR, one level deep on a library with 5-input LUTs.
    #[test]
    fn five_input_function_maps_to_one_wide_lut() {
        let library = crate::get_stdlib_library("nexus").unwrap();
        assert_eq!(library.max_lut_inputs(), 5);
        let mut aig = Aig::new("xor5".to_string());
        let inputs: Vec<AigLit> = (0..5)
            .map(|i| AigLit::new(aig.add_input(format!("x{i}"), None)))
            .collect();
        let xor = inputs[1..]
            .iter()
            .fold(inputs[0], |acc, &x| aig.add_xor(acc, x));
        aig.add_output("y".to_string(), xor);

        for config in [
            CutMapperConfig::fast_for_library(&library),
            CutMapperConfig::quality_for_library(&library),
        ] {
            let result = CutMapper::from_library_with_config(&library, config).map(&aig);
            let cells: Vec<&str> = result
                .mapped_nodes
                .values()
                .map(|n| n.cell_type.as_str())
                .collect();
            assert_eq!(cells, ["OXIDE_LUT5"], "{cells:?}");
        }
    }

    /// A sequential loop through two latches must not put a node ahead of
    /// its fanins in the mapper's order. Latch `l` is visited first and its
    /// data `x` reads latch `m`, whose data `z` reads `x`: following latch
    /// data edges would order `z` before `x`, and the forward pass would
    /// then see `x` arrive at time 0 when it picks `z`'s cut.
    #[test]
    fn sequential_loop_keeps_combinational_order() {
        let mut aig = Aig::new("loop".to_string());
        let l = aig.add_latch(AigLit::false_lit(), None, None, None);
        let m = aig.add_latch(AigLit::false_lit(), None, None, None);
        let a = AigLit::new(aig.add_input("a".to_string(), None));
        let b = AigLit::new(aig.add_input("b".to_string(), None));
        let ab = aig.add_and(a, b);
        let x = aig.add_and(AigLit::new(m), ab);
        let e = AigLit::new(aig.add_input("e".to_string(), None));
        let z = aig.add_and(x, e);
        aig.update_latch_data(l, x);
        aig.update_latch_data(m, z);

        let order = CutMapper::new().topological_sort(&aig);
        assert_eq!(order.len(), aig.node_count());
        let position: IndexMap<AigNodeId, usize> =
            order.iter().enumerate().map(|(i, &id)| (id, i)).collect();
        for (id, node) in aig.iter_nodes() {
            if let AigNode::And { left, right } = node {
                for fanin in [left.node, right.node] {
                    assert!(
                        position[&fanin] < position[&id],
                        "{fanin:?} must come before {id:?}: {order:?}"
                    );
                }
            }
        }
    }

    #[test]
    fn test_cut_mapper_simple() {
        let mut aig = Aig::new("test".to_string());
        let a = aig.add_input("a".to_string(), None);
        let b = aig.add_input("b".to_string(), None);
        let ab = aig.add_and(AigLit::new(a), AigLit::new(b));
        aig.add_output("y".to_string(), ab);

        let mapper = CutMapper::new();
        let result = mapper.map(&aig);

        assert!(result.is_success());
        assert!(result.stats.cell_count >= 1);
    }

    #[test]
    fn test_cut_mapper_chain() {
        let mut aig = Aig::new("chain".to_string());
        let a = aig.add_input("a".to_string(), None);
        let b = aig.add_input("b".to_string(), None);
        let c = aig.add_input("c".to_string(), None);

        let ab = aig.add_and(AigLit::new(a), AigLit::new(b));
        let abc = aig.add_and(ab, AigLit::new(c));
        aig.add_output("y".to_string(), abc);

        let mapper = CutMapper::new();
        let result = mapper.map(&aig);

        assert!(result.is_success());
        // Should map to either AND3 or two AND2s
        assert!(result.stats.cell_count >= 1);
    }

    #[test]
    fn test_cut_mapper_objectives() {
        let mut aig = Aig::new("test".to_string());
        let a = aig.add_input("a".to_string(), None);
        let b = aig.add_input("b".to_string(), None);
        let ab = aig.add_and(AigLit::new(a), AigLit::new(b));
        aig.add_output("y".to_string(), ab);

        // Area-focused mapping
        let mapper_area = CutMapper::with_objective(MappingObjective::Area);
        let result_area = mapper_area.map(&aig);

        // Delay-focused mapping
        let mapper_delay = CutMapper::with_objective(MappingObjective::Delay);
        let result_delay = mapper_delay.map(&aig);

        // Both should succeed
        assert!(result_area.is_success());
        assert!(result_delay.is_success());
    }

    #[test]
    fn test_mapping_result() {
        let result = MappingResult::new();
        assert!(!result.is_success());
        assert!(result.get_node(AigNodeId(0)).is_none());
    }

    #[test]
    fn test_cut_mapper_config_default() {
        let config = CutMapperConfig::default();
        assert_eq!(config.cut_size, 4);
        assert_eq!(config.max_cuts, 12);
        assert!(config.use_priority_cuts);
        assert!(config.area_recovery);
        assert_eq!(config.recovery_iterations, 4);
        assert!(!config.use_choices);
    }

    #[test]
    fn test_cut_mapper_config_fast() {
        let config = CutMapperConfig::fast();
        assert!(!config.use_priority_cuts);
        assert!(!config.area_recovery);
        assert_eq!(config.max_cuts, 4);
    }

    #[test]
    fn test_cut_mapper_config_quality() {
        let config = CutMapperConfig::quality();
        assert!(config.use_priority_cuts);
        assert!(config.area_recovery);
        assert_eq!(config.cut_size, 6);
        assert_eq!(config.max_cuts, 12);
        assert!(config.use_choices);
    }

    #[test]
    fn test_cut_mapper_with_config() {
        let mut aig = Aig::new("test".to_string());
        let a = aig.add_input("a".to_string(), None);
        let b = aig.add_input("b".to_string(), None);
        let c = aig.add_input("c".to_string(), None);

        let ab = aig.add_and(AigLit::new(a), AigLit::new(b));
        let abc = aig.add_and(ab, AigLit::new(c));
        aig.add_output("y".to_string(), abc);

        // Test with fast config
        let mapper_fast = CutMapper::with_config(CutMapperConfig::fast());
        let result_fast = mapper_fast.map(&aig);
        assert!(result_fast.is_success());

        // Test with quality config
        let mapper_quality = CutMapper::with_config(CutMapperConfig::quality());
        let result_quality = mapper_quality.map(&aig);
        assert!(result_quality.is_success());
    }

    #[test]
    fn test_cut_mapper_priority_mapping() {
        let mut aig = Aig::new("test".to_string());
        let a = aig.add_input("a".to_string(), None);
        let b = aig.add_input("b".to_string(), None);
        let c = aig.add_input("c".to_string(), None);
        let d = aig.add_input("d".to_string(), None);

        // Create a more complex circuit for priority mapping to show difference
        let ab = aig.add_and(AigLit::new(a), AigLit::new(b));
        let cd = aig.add_and(AigLit::new(c), AigLit::new(d));
        let abcd = aig.add_and(ab, cd);
        aig.add_output("y".to_string(), abcd);

        // Priority mapping should work
        let config = CutMapperConfig {
            use_priority_cuts: true,
            area_recovery: false,
            ..Default::default()
        };

        let mapper = CutMapper::with_config(config);
        let result = mapper.map(&aig);

        assert!(result.is_success());
        assert!(result.stats.cell_count >= 1);
    }

    #[test]
    fn test_cut_mapper_area_recovery() {
        let mut aig = Aig::new("test".to_string());
        let a = aig.add_input("a".to_string(), None);
        let b = aig.add_input("b".to_string(), None);
        let c = aig.add_input("c".to_string(), None);

        let ab = aig.add_and(AigLit::new(a), AigLit::new(b));
        let abc = aig.add_and(ab, AigLit::new(c));
        aig.add_output("y".to_string(), abc);

        // Enable area recovery
        let config = CutMapperConfig {
            area_recovery: true,
            recovery_iterations: 2,
            ..Default::default()
        };

        let mapper = CutMapper::with_config(config);
        let result = mapper.map(&aig);

        assert!(result.is_success());
        // Area recovery should complete without error
        assert!(result.stats.critical_delay > 0.0);
    }

    #[test]
    fn test_cut_mapper_set_config() {
        let mut mapper = CutMapper::new();

        let config = CutMapperConfig::quality();
        mapper.set_config(config);

        let mut aig = Aig::new("test".to_string());
        let a = aig.add_input("a".to_string(), None);
        let b = aig.add_input("b".to_string(), None);
        let ab = aig.add_and(AigLit::new(a), AigLit::new(b));
        aig.add_output("y".to_string(), ab);

        let result = mapper.map(&aig);
        assert!(result.is_success());
    }
}
