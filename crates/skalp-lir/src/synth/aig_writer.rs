//! AIG Writer - Converts AIG back to GateNetlist
//!
//! This module handles the conversion from AIG (And-Inverter Graph) back to
//! a gate-level netlist using library cells.

use crate::gate_netlist::{
    Cell, CellId, CellSafetyClassification, GateNet, GateNetId, GateNetlist, FF_RESET_HELD_PARAM,
};
use crate::tech_library::{CellFunction, TechLibrary};

use super::aig::{Aig, AigLit, AigNode, AigNodeId, BarrierType};
use super::dff_decompose::LatchDecomp;
use super::mapping::{eval_pin_order, MappedNode, MappingResult};

use indexmap::IndexMap;
use std::collections::{HashMap, HashSet};

/// Writer for converting AIG to GateNetlist
pub struct AigWriter<'a> {
    /// Target technology library
    library: &'a TechLibrary,
    /// Optional mapping result for technology-mapped output
    mapping_result: Option<&'a MappingResult>,
    /// Cofactor-based latch decompositions (enable/reset extraction)
    latch_decomps: HashMap<AigNodeId, LatchDecomp>,
}

impl<'a> AigWriter<'a> {
    /// Create a new writer
    pub fn new(library: &'a TechLibrary) -> Self {
        Self {
            library,
            mapping_result: None,
            latch_decomps: HashMap::new(),
        }
    }

    /// Create a writer with technology mapping results
    ///
    /// When mapping results are provided, the writer will use the mapped
    /// cell types (NAND2, NOR2, XOR2, MUX2, etc.) instead of just AND2/INV.
    pub fn with_mapping(library: &'a TechLibrary, mapping: &'a MappingResult) -> Self {
        Self {
            library,
            mapping_result: Some(mapping),
            latch_decomps: HashMap::new(),
        }
    }

    /// Set latch decomposition results from cofactor analysis
    pub fn set_latch_decompositions(&mut self, decomps: HashMap<AigNodeId, LatchDecomp>) {
        self.latch_decomps = decomps;
    }

    /// Write AIG to gate netlist
    pub fn write(&self, aig: &Aig) -> GateNetlist {
        // Pre-compute AND nodes that need cells even when the technology mapper
        // considers them interior to a cut (unmapped). An unmapped AND node needs
        // a cell if it's used as:
        // - A cut leaf of any mapped node
        // - A latch data/enable/reset input
        // - A primary output
        let mut required_unmapped = HashSet::new();
        if let Some(mapping) = self.mapping_result {
            // Collect all cut leaves from mapped nodes
            for mapped in mapping
                .mapped_nodes
                .values()
                .chain(mapping.complements.values())
            {
                for &(leaf_id, _inverted) in &mapped.inputs {
                    if matches!(aig.get_node(leaf_id), Some(AigNode::And { .. }))
                        && !mapping.mapped_nodes.contains_key(&leaf_id)
                    {
                        required_unmapped.insert(leaf_id);
                    }
                }
            }

            // Also mark AND nodes in the transitive fanin of latch data inputs
            for (_id, node) in aig.iter_nodes() {
                if let AigNode::Latch { data, .. } = node {
                    mark_and_fanin_unmapped(
                        aig,
                        data.node,
                        &mapping.mapped_nodes,
                        &mut required_unmapped,
                    );
                }
            }

            // Mark AND nodes in latch decomposition fanin cones
            fn mark_and_fanin(aig: &Aig, node_id: AigNodeId, nodes: &mut HashSet<AigNodeId>) {
                if nodes.contains(&node_id) || node_id == AigNodeId::FALSE {
                    return;
                }
                if let Some(AigNode::And { left, right }) = aig.get_node(node_id) {
                    nodes.insert(node_id);
                    mark_and_fanin(aig, left.node, nodes);
                    mark_and_fanin(aig, right.node, nodes);
                }
            }
            // Mark unmapped AND nodes in the transitive fanin, stopping at mapped nodes
            fn mark_and_fanin_unmapped(
                aig: &Aig,
                node_id: AigNodeId,
                mapped: &IndexMap<AigNodeId, MappedNode>,
                nodes: &mut HashSet<AigNodeId>,
            ) {
                if nodes.contains(&node_id) || node_id == AigNodeId::FALSE {
                    return;
                }
                if mapped.contains_key(&node_id) {
                    return; // Mapped nodes get proper cells
                }
                if let Some(AigNode::And { left, right }) = aig.get_node(node_id) {
                    nodes.insert(node_id);
                    mark_and_fanin_unmapped(aig, left.node, mapped, nodes);
                    mark_and_fanin_unmapped(aig, right.node, mapped, nodes);
                }
            }
            for decomp in self.latch_decomps.values() {
                mark_and_fanin(aig, decomp.data.node, &mut required_unmapped);
                if let Some(e) = decomp.enable {
                    mark_and_fanin(aig, e.node, &mut required_unmapped);
                }
                if let Some(r) = decomp.sync_reset {
                    mark_and_fanin(aig, r.node, &mut required_unmapped);
                }
            }

            // Remove nodes that ARE mapped — those get proper cells from emit_mapped_cell
            for id in mapping.mapped_nodes.keys() {
                required_unmapped.remove(id);
            }
        }
        let latch_decomp_nodes = required_unmapped;

        let mut state = AigWriterState {
            library: self.library,
            mapping_result: self.mapping_result,
            netlist: GateNetlist::new(aig.name.clone(), self.library.name.clone()),
            node_to_net: IndexMap::new(),
            lit_to_net: IndexMap::new(),
            next_cell_id: 0,
            latch_decomps: &self.latch_decomps,
            latch_decomp_nodes,
            physical_nets: HashSet::new(),
        };

        // Phase 1: Create nets for inputs
        state.create_input_nets(aig);

        // Phase 2: Create constant nets
        state.create_const_nets(aig);

        // Phase 3: Pre-create latch output nets (needed for sequential circuits with feedback)
        state.pre_create_latch_nets(aig);

        // Phase 4: Process nodes in topological order
        state.process_nodes(aig);

        // Phase 5: Create outputs
        state.create_outputs(aig);

        // Phase 6: Remove dead cells (cells whose outputs have no fanout)
        // Iterate until fixed point — backward covering may leave chains of
        // unmapped intermediate cells that cascade when removed.
        loop {
            let removed = state.netlist.remove_dead_cells();
            if removed == 0 {
                break;
            }
        }

        // Phase 7: Compute lut_init for FPGA LUT cells that don't have it set.
        // The AIG writer creates cells via Cell::new_comb for inversions and
        // unmapped AND nodes — these don't get lut_init from the mapping pass.
        if self.library.is_fpga() {
            // Collect init values first to avoid borrow conflict
            let inits: Vec<(usize, u64)> = state
                .netlist
                .cells
                .iter()
                .enumerate()
                .filter(|(_, c)| c.lut_init.is_none() && c.cell_type.contains("LUT4"))
                .filter_map(|(i, c)| {
                    state
                        .netlist
                        .compute_lut4_init(&c.cell_type)
                        .map(|v| (i, v as u64))
                })
                .collect();
            for (i, init) in inits {
                state.netlist.cells[i].lut_init = Some(init);
            }
        }

        state.netlist.update_stats();
        state.netlist
    }
}

/// Internal state for AIG writing
struct AigWriterState<'a> {
    /// Target technology library
    library: &'a TechLibrary,

    /// Optional mapping result for technology-mapped output
    mapping_result: Option<&'a MappingResult>,

    /// The netlist being built
    netlist: GateNetlist,

    /// Mapping from AIG node to output net ID
    node_to_net: IndexMap<AigNodeId, GateNetId>,

    /// Mapping from (node, inverted) to net ID
    lit_to_net: IndexMap<(AigNodeId, bool), GateNetId>,

    /// Next cell ID
    next_cell_id: u32,

    /// Cofactor-based latch decompositions
    latch_decomps: &'a HashMap<AigNodeId, LatchDecomp>,

    /// AND nodes needed by latch decompositions (their transitive fan-in)
    /// When mapping is active, these nodes need AND2 cells even if not in mapped_nodes.
    latch_decomp_nodes: HashSet<AigNodeId>,

    /// Nets created from physical AIG pseudo-inputs (NCL decode, BRAM, DSP).
    /// Used to prevent renaming physical nets during output creation.
    physical_nets: HashSet<GateNetId>,
}

impl AigWriterState<'_> {
    /// Create nets for primary inputs
    fn create_input_nets(&mut self, aig: &Aig) {
        for (id, node) in aig.iter_nodes() {
            if let AigNode::Input {
                name,
                source_net,
                is_physical,
            } = node
            {
                // Use AIG-level clock/reset flags (populated from GateNet.is_clock/is_reset
                // during AIG building). Fall back to name matching with a warning.
                let is_clock = if aig.clock_inputs.contains(&id) {
                    true
                } else if name.contains("clk") || name.contains("clock") {
                    eprintln!(
                        "warning: clock input '{}' detected by name only (no is_clock flag)",
                        name
                    );
                    true
                } else {
                    false
                };

                let is_reset = if aig.reset_inputs.contains(&id) {
                    true
                } else if !is_clock && (name.contains("rst") || name.contains("reset")) {
                    eprintln!(
                        "warning: reset input '{}' detected by name only (no is_reset flag)",
                        name
                    );
                    true
                } else {
                    false
                };

                let net_id = if is_clock {
                    self.netlist.add_clock(name.clone())
                } else if is_reset {
                    self.netlist.add_reset(name.clone())
                } else {
                    self.netlist.add_input(name.clone())
                };

                // Track physical pseudo-inputs for output creation
                if *is_physical {
                    self.physical_nets.insert(net_id);
                }

                self.node_to_net.insert(id, net_id);
                self.lit_to_net.insert((id, false), net_id);
            }
        }
    }

    /// Create nets for constants, using TIE cells from the library when available
    fn create_const_nets(&mut self, _aig: &Aig) {
        // Create constant 0 net
        let const0 = self
            .netlist
            .add_net(GateNet::new(GateNetId(0), "const_0".to_string()));
        self.node_to_net.insert(AigNodeId::FALSE, const0);
        self.lit_to_net.insert((AigNodeId::FALSE, false), const0);

        // If the library has a TIE_LOW cell, instantiate it to drive const_0
        if let Some((tie_low_name, tie_low_fit)) = self.try_find_tie_low_cell() {
            let mut cell = Cell::new_comb(
                CellId(self.next_cell_id),
                tie_low_name,
                self.library.name.clone(),
                tie_low_fit,
                "tie_low_inst".to_string(),
                vec![], // No inputs
                vec![const0],
            );
            cell.function = Some(CellFunction::TieLow);
            self.next_cell_id += 1;
            self.netlist.add_cell(cell);
        }

        // Create constant 1 net and TIE_HIGH cell if available
        let const1 = self
            .netlist
            .add_net(GateNet::new(GateNetId(0), "const_1".to_string()));
        self.lit_to_net.insert((AigNodeId::FALSE, true), const1);

        if let Some((tie_high_name, tie_high_fit)) = self.try_find_tie_high_cell() {
            let mut cell = Cell::new_comb(
                CellId(self.next_cell_id),
                tie_high_name,
                self.library.name.clone(),
                tie_high_fit,
                "tie_high_inst".to_string(),
                vec![], // No inputs
                vec![const1],
            );
            cell.function = Some(CellFunction::TieHigh);
            self.next_cell_id += 1;
            self.netlist.add_cell(cell);
        }
    }

    /// Pre-create latch output nets before processing nodes
    ///
    /// This is needed for sequential circuits with feedback loops where
    /// AND nodes may reference latch outputs before the latches are processed.
    fn pre_create_latch_nets(&mut self, aig: &Aig) {
        // A latch's net takes the name of the register it holds, unless a
        // port has that name or another net already does (net names are
        // looked up by name, so they must stay unique); else `q<id>`. A
        // latch that drives an output is renamed to it anyway
        // (create_outputs).
        let ports: HashSet<&str> = aig
            .outputs()
            .iter()
            .map(|(name, _)| name.as_str())
            .collect();
        for (id, node) in aig.iter_nodes() {
            if let AigNode::Latch { .. } = node {
                let name = aig
                    .latch_name(id)
                    .filter(|name| !ports.contains(name) && self.netlist.get_net_id(name).is_none())
                    .map_or_else(|| format!("q{}", id.0), str::to_string);
                // Create output net for this latch
                let output_net = self.netlist.add_net(GateNet::new(GateNetId(0), name));
                self.node_to_net.insert(id, output_net);
                self.lit_to_net.insert((id, false), output_net);
            }
        }
    }

    /// Process all nodes
    fn process_nodes(&mut self, aig: &Aig) {
        // Get nodes in topological order
        let order = self.topological_order(aig);

        for id in order {
            let node = aig.get_node(id).unwrap().clone();
            match &node {
                AigNode::Const | AigNode::Input { .. } => {
                    // Already handled
                }
                AigNode::And { left, right } => {
                    self.process_and_node(aig, id, *left, *right);
                }
                AigNode::Latch {
                    data,
                    init,
                    clock,
                    reset,
                    sync_reset: _,
                    clock_falling,
                    timing,
                } => {
                    let first_cell = self.netlist.cells.len();
                    self.process_latch_node(aig, id, *data, *init, *clock, *reset);
                    self.mark_power_up_high(aig, id, *init, *reset);
                    if *clock_falling {
                        // The flip-flops just built for this latch load on
                        // the clock's falling edge
                        for cell in &mut self.netlist.cells[first_cell..] {
                            if cell.clock.is_some() {
                                cell.parameters.insert(
                                    crate::gate_netlist::FF_CLOCK_EDGE_PARAM.to_string(),
                                    crate::gate_netlist::FF_CLOCK_FALLING.to_string(),
                                );
                            }
                        }
                    }
                    if let Some(exception) = timing {
                        // ... and are not timed from (or into), as the design says
                        for cell in &mut self.netlist.cells[first_cell..] {
                            if cell.clock.is_some() {
                                cell.parameters.insert(
                                    crate::gate_netlist::FF_TIMING_PARAM.to_string(),
                                    exception.param(),
                                );
                            }
                        }
                    }
                }
                AigNode::Barrier {
                    barrier_type,
                    data,
                    enable,
                    clock,
                    reset,
                    init,
                } => {
                    self.process_barrier_node(
                        aig,
                        id,
                        barrier_type.clone(),
                        *data,
                        *enable,
                        *clock,
                        *reset,
                        *init,
                    );
                }
            }
        }
    }

    /// Get topological order of nodes
    ///
    /// For latches with decompositions, also visits the decomposed data/enable
    /// nodes before the latch so they're processed first. A mapped node comes
    /// after the leaves of its cut, which (with choices) need not be its AIG
    /// fanins.
    fn topological_order(&self, aig: &Aig) -> Vec<AigNodeId> {
        let mut result = Vec::new();
        let mut visited = vec![false; aig.node_count()];
        let mapping = self.mapping_result;

        let fanins = |id: AigNodeId| -> Vec<AigNodeId> {
            if let Some(mapped) = mapping.and_then(|m| m.mapped_nodes.get(&id)) {
                let second = mapping.and_then(|m| m.complements.get(&id));
                return mapped
                    .inputs
                    .iter()
                    .chain(second.iter().flat_map(|s| s.inputs.iter()))
                    .map(|&(leaf, _)| leaf)
                    .collect();
            }
            aig.get_node(id)
                .map(|node| node.fanins().iter().map(|f| f.node).collect())
                .unwrap_or_default()
        };
        let visit = |root: AigNodeId, visited: &mut [bool], result: &mut Vec<AigNodeId>| {
            if root.0 as usize >= visited.len() || visited[root.0 as usize] {
                return;
            }
            visited[root.0 as usize] = true;
            let mut stack = vec![(root, fanins(root), 0usize)];
            while let Some((id, list, next)) = stack.last_mut() {
                if let Some(&child) = list.get(*next) {
                    *next += 1;
                    // A latch read by logic is a leaf here: its output net
                    // exists from the start (`pre_create_latch_nets`), and
                    // writing it before that logic would leave it without a
                    // clock or reset computed from it (a flip-flop clocked by
                    // logic of its own output). Each latch is written as a
                    // root below, after its clock, reset and data.
                    let is_latch = matches!(aig.get_node(child), Some(AigNode::Latch { .. }));
                    if !is_latch && (child.0 as usize) < visited.len() && !visited[child.0 as usize]
                    {
                        visited[child.0 as usize] = true;
                        let grand = fanins(child);
                        stack.push((child, grand, 0));
                    }
                } else {
                    result.push(*id);
                    stack.pop();
                }
            }
        };

        // First pass: visit all nodes normally
        for (id, node) in aig.iter_nodes() {
            // For latches with decompositions, visit decomp nodes first
            if let AigNode::Latch { .. } = node {
                if let Some(decomp) = self.latch_decomps.get(&id) {
                    visit(decomp.data.node, &mut visited, &mut result);
                    if let Some(e) = decomp.enable {
                        visit(e.node, &mut visited, &mut result);
                    }
                    if let Some(r) = decomp.sync_reset {
                        visit(r.node, &mut visited, &mut result);
                    }
                }
            }
            // A latch's clock and reset (which may be computed by logic)
            // get their nets before the latch's cell is written
            match node {
                AigNode::Latch { clock, reset, .. } | AigNode::Barrier { clock, reset, .. } => {
                    if let Some(c) = clock {
                        visit(*c, &mut visited, &mut result);
                    }
                    if let Some(r) = reset {
                        visit(r.node, &mut visited, &mut result);
                    }
                }
                _ => {}
            }
            visit(id, &mut visited, &mut result);
        }

        result
    }

    /// Process an AND node
    fn process_and_node(&mut self, aig: &Aig, id: AigNodeId, left: AigLit, right: AigLit) {
        // A node a consumer needed before its turn in the topological order
        // was written then (see get_or_create_lit_net); writing it again here
        // would add a second, identical cell on a second net of the same name
        // (which hierarchical flattening then merges into one net with two
        // drivers).
        if self.node_to_net.contains_key(&id) {
            return;
        }
        // Check if we have a technology-mapped cell for this node
        if let Some(mapping) = self.mapping_result {
            if let Some(mapped) = mapping.mapped_nodes.get(&id) {
                self.emit_mapped_cell(aig, id, mapped, false);
                if let Some(second) = mapping.complements.get(&id) {
                    self.emit_mapped_cell(aig, id, second, true);
                }
                return;
            }
            // Unmapped AND node — might be interior to a cut, or might be needed
            // as a cut leaf by another mapped node. Create an AND2 cell for it;
            // DCE will remove truly unused cells afterward.
            // (Previously we skipped cell creation, but that left undriven nets
            // when this node was used as a cut leaf by another mapped cell.)
        }

        // Select the best cell based on input inversions and library availability.
        // Strategy: Try specialized cells first (ANDNOT, NOR2), fall back to AND2+INV.
        // This is library-agnostic - we query what cells are available.
        let (cell_type, cell_fit, input_a, input_b): (String, f64, AigLit, AigLit) =
            self.select_best_and_cell(left, right);

        // Get input nets (now using the adjusted inputs without redundant inversions)
        let left_net = self.get_or_create_lit_net(aig, input_a);
        let right_net = self.get_or_create_lit_net(aig, input_b);

        // Create output net
        let output_net = self
            .netlist
            .add_net(GateNet::new(GateNetId(0), format!("n{}", id.0)));

        // Get safety info
        let safety = aig
            .get_safety_info(id)
            .map(|s| {
                s.classification
                    .clone()
                    .unwrap_or(CellSafetyClassification::Functional)
            })
            .unwrap_or(CellSafetyClassification::Functional);

        // Create cell
        let mut cell = Cell::new_comb(
            CellId(self.next_cell_id),
            cell_type.clone(),
            self.library.name.clone(),
            cell_fit,
            format!("aig.n{}", id.0),
            vec![left_net, right_net],
            vec![output_net],
        )
        .with_safety_classification(safety);
        if let Some(func) = self.lookup_cell_function(&cell_type) {
            cell = cell.with_function(func);
        }

        self.next_cell_id += 1;
        self.netlist.add_cell(cell);

        // Store mapping
        self.node_to_net.insert(id, output_net);
        self.lit_to_net.insert((id, false), output_net);
    }

    /// Emit a technology-mapped cell (NAND2, XOR2, MUX2, etc.)
    ///
    /// `second` is for a node's second cell, which computes the polarity its
    /// first does not (`MappingResult::complements`).
    fn emit_mapped_cell(&mut self, aig: &Aig, id: AigNodeId, mapped: &MappedNode, second: bool) {
        // Create output net
        let (net_name, path) = if second {
            (format!("n{}_c", id.0), format!("aig.c{}", id.0))
        } else {
            (format!("n{}", id.0), format!("aig.n{}", id.0))
        };
        let output_net = self.netlist.add_net(GateNet::new(GateNetId(0), net_name));

        // Get safety info
        let safety = aig
            .get_safety_info(id)
            .map(|s| {
                s.classification
                    .clone()
                    .unwrap_or(CellSafetyClassification::Functional)
            })
            .unwrap_or(CellSafetyClassification::Functional);

        // For FPGA LUT targets with truth tables, absorb input and output inversions
        // into the truth table instead of creating physical inverter cells.
        // A LUT4 can implement ANY 4-input boolean function, so inversions are free.
        let is_fpga_lut = mapped.truth_table.is_some() && self.library.is_fpga();

        // Get input nets — for FPGA LUTs, use non-inverted base nets
        let raw_input_nets: Vec<GateNetId> = mapped
            .inputs
            .iter()
            .map(|(node, inverted)| {
                let lit = AigLit {
                    node: *node,
                    inverted: if is_fpga_lut { false } else { *inverted },
                };
                self.get_or_create_lit_net(aig, lit)
            })
            .collect();

        // Reorder inputs based on pin_mapping and the cell function's eval pin order.
        // pin_mapping[i] = "X" means cut leaf i maps to functional pin X.
        // eval_pin_order tells us what order gate_eval expects those pins in.
        // We place each leaf's net at the position its functional pin occupies
        // in the eval order — driven by pin function, not alphabetical sorting.
        let leaf_order_nets = raw_input_nets.clone();
        let input_nets: Vec<GateNetId> = if let Some(ref pm) = mapped.pin_mapping {
            let function = self.lookup_cell_function(&mapped.cell_type);
            // A truth-table cell takes its inputs in the library's pin order
            let table_order: Option<Vec<&str>> = match function {
                Some(CellFunction::Table { .. }) => self
                    .library
                    .get_cell(&mapped.cell_type)
                    .map(|cell| cell.inputs.iter().map(String::as_str).collect()),
                _ => None,
            };
            let eval_order: Option<&[&str]> = match &table_order {
                Some(order) => Some(order.as_slice()),
                None => function.as_ref().and_then(|f| eval_pin_order(f)),
            };
            if let Some(order) = eval_order {
                if order.len() == raw_input_nets.len() && pm.len() == raw_input_nets.len() {
                    let mut reordered = vec![raw_input_nets[0]; order.len()];
                    for (leaf_idx, pin_name) in pm.iter().enumerate() {
                        // Find where this pin goes in eval order
                        if let Some(eval_pos) = order.iter().position(|&p| p == pin_name) {
                            reordered[eval_pos] = raw_input_nets[leaf_idx];
                        }
                    }
                    reordered
                } else {
                    raw_input_nets
                }
            } else {
                raw_input_nets
            }
        } else {
            raw_input_nets
        };

        // Create cell — use LUT cell when truth table is available (FPGA mapping)
        let cell = if let Some(tt) = mapped.truth_table {
            if self.library.is_fpga() {
                let num_inputs = mapped.inputs.len();

                // Absorb input inversions into truth table
                let mut adjusted_tt = tt;
                for (i, &(_node, inverted)) in mapped.inputs.iter().enumerate() {
                    if inverted {
                        adjusted_tt = complement_tt_input(adjusted_tt, i, num_inputs);
                    }
                }

                // For FPGA LUTs, do NOT apply output inversion — the LUT can implement
                // any function directly via its INIT value. Applying output inversion
                // would flip the polarity (LUT computes !f) while lit_to_net stores
                // it as (id, false), causing every consumer to see wrong polarity
                // and create extra INV cells.
                // (Output inversion is only needed for ASIC cells with fixed functions.)

                let lut_init = expand_truth_table_to_lut4(adjusted_tt, num_inputs);

                // AUDIT-2 #6b: the truth table is indexed by CUT-LEAF order
                // (adjusted_tt complements leaf i, the simulator forms the
                // LUT address positionally), so the LUT cell must be wired
                // in leaf order too. The eval-pin-order reorder above is for
                // ASIC cells whose function primitive fixes the pin meaning
                // — applying it here left an asymmetric cell (MUX2: init
                // 0xCACA = [d0,d1,sel]) wired [sel,d0,d1], and every ice40
                // gate-level mux read the wrong pins.
                let mut padded_inputs = leaf_order_nets;
                while padded_inputs.len() < 4 {
                    padded_inputs.push(padded_inputs[0]);
                }

                Cell::new_lut(
                    CellId(self.next_cell_id),
                    mapped.cell_type.clone(),
                    self.library.name.clone(),
                    mapped.area,
                    path.clone(),
                    padded_inputs,
                    vec![output_net],
                    lut_init,
                )
                .with_safety_classification(safety)
            } else {
                Cell::new_comb(
                    CellId(self.next_cell_id),
                    mapped.cell_type.clone(),
                    self.library.name.clone(),
                    mapped.area,
                    path.clone(),
                    input_nets,
                    vec![output_net],
                )
                .with_safety_classification(safety)
            }
        } else {
            Cell::new_comb(
                CellId(self.next_cell_id),
                mapped.cell_type.clone(),
                self.library.name.clone(),
                mapped.area,
                path.clone(),
                input_nets,
                vec![output_net],
            )
            .with_safety_classification(safety)
        };

        // Attach library cell function for reliable simulation dispatch
        let cell = if let Some(func) = self.lookup_cell_function(&mapped.cell_type) {
            cell.with_function(func)
        } else {
            cell
        };

        self.next_cell_id += 1;
        self.netlist.add_cell(cell);

        // Store mapping based on output polarity
        if second {
            self.lit_to_net
                .insert((id, mapped.output_inverted), output_net);
        } else if is_fpga_lut {
            // For FPGA LUTs, output inversion was absorbed into the truth table
            self.node_to_net.insert(id, output_net);
            self.lit_to_net.insert((id, false), output_net);
        } else if mapped.output_inverted {
            // Cell output is inverted relative to the AIG node
            // (id, true) -> output_net means requesting inverted output gets the cell directly
            self.node_to_net.insert(id, output_net);
            self.lit_to_net.insert((id, true), output_net);
            // Note: (id, false) will create an inverter if needed
        } else {
            // Normal case: cell output matches AIG node
            self.node_to_net.insert(id, output_net);
            self.lit_to_net.insert((id, false), output_net);
        }
    }

    /// Record that a flip-flop powers up high.
    ///
    /// An asynchronous reset to one stores the inverted value, so it powers up
    /// reading one without help.
    fn mark_power_up_high(
        &mut self,
        aig: &Aig,
        id: AigNodeId,
        init: Option<bool>,
        reset: Option<AigLit>,
    ) {
        if init != Some(true) || (reset.is_some() && !aig.is_latch_sync_reset(id)) {
            return;
        }
        let Some(&q) = self.node_to_net.get(&id) else {
            return;
        };
        if let Some(flip_flop) = self
            .netlist
            .cells
            .iter_mut()
            .rev()
            .find(|c| c.clock.is_some() && c.outputs.contains(&q))
        {
            flip_flop.parameters.insert(
                crate::gate_netlist::FF_INIT_PARAM.to_string(),
                "1".to_string(),
            );
        }
    }

    /// Process a latch node
    fn process_latch_node(
        &mut self,
        aig: &Aig,
        id: AigNodeId,
        data: AigLit,
        _init: Option<bool>,
        clock: Option<AigNodeId>,
        reset: Option<AigLit>,
    ) {
        // Get pre-created output net (created in pre_create_latch_nets phase)
        let output_net = self.node_to_net.get(&id).copied().unwrap_or_else(|| {
            // Fallback: create if not pre-created (shouldn't happen normally)
            self.netlist
                .add_net(GateNet::new(GateNetId(0), format!("q{}", id.0)))
        });

        // Get clock and reset nets
        let clock_net = clock.and_then(|c| self.node_to_net.get(&c).copied());
        // The reset pin takes the literal with its polarity: an active-low
        // reset reaches it through an inverter (or the inverting cell the
        // mapper chose)
        // (made on use for a synchronous reset, which may need no net: an
        // enable or the data itself can carry it)
        let sync_reset = reset.is_some() && aig.is_latch_sync_reset(id);
        let reset_net = reset
            .filter(|_| !sync_reset)
            .map(|r| self.get_or_create_lit_net(aig, r));

        // Get safety info
        let safety = aig
            .get_safety_info(id)
            .map(|s| {
                s.classification
                    .clone()
                    .unwrap_or(CellSafetyClassification::Functional)
            })
            .unwrap_or(CellSafetyClassification::Functional);

        // Enable extracted by dff_decompose (exact, structural).
        // When technology mapping is active, only use the decomposition if all referenced
        // nodes have cells or nets (the decomposition creates AND nodes that the mapper's
        // backward covering may not have reached).
        let enable_pattern = self.latch_decomps.get(&id).and_then(|decomp| {
            let enable = decomp.enable?;
            // Check that the decomposed nodes have nets (mapped or pre-created)
            let data_ok = decomp.data.node == AigNodeId::FALSE
                || self.node_to_net.contains_key(&decomp.data.node);
            let enable_ok =
                enable.node == AigNodeId::FALSE || self.node_to_net.contains_key(&enable.node);
            if data_ok && enable_ok {
                Some((enable, decomp.data))
            } else {
                None // Decomposed nodes not available, fall back to raw data
            }
        });

        // dff_decompose folds a synchronous reset into the enable and data;
        // an asynchronous one stays on the reset pin of a DffRE
        let async_reset = reset_net;
        let enable_pattern = enable_pattern.and_then(|pattern| {
            let cell = match async_reset {
                Some(_) => self.find_dffre_cell()?,
                None => self.find_sdffe_cell()?,
            };
            Some((pattern, cell))
        });

        if let Some(((enable_lit, new_data_lit), (cell_type, cell_fit))) = enable_pattern {
            // A DffRE resets to 0: a register resetting to 1 stores its
            // inverse, as the DffR path below does
            let reset_to_one = async_reset.is_some() && _init == Some(true);
            let enable_net = self.get_or_create_lit_net(aig, enable_lit);
            let stored_data = if reset_to_one {
                new_data_lit.invert()
            } else {
                new_data_lit
            };
            let new_data_net = self.get_or_create_lit_net(aig, stored_data);
            let q_net = if reset_to_one {
                self.netlist
                    .add_net(GateNet::new(GateNetId(0), format!("latch{}_qint", id.0)))
            } else {
                output_net
            };

            // Inputs: [D, E]; an asynchronous reset is the cell's reset.
            // AUDIT-2 #4: function must be set — analyses (and the DffR/Dff
            // counting in tests) key off CellFunction, and the NCL runtime
            // rejects function-less cells.
            let mut cell = Cell::new_seq_with_enable(
                CellId(self.next_cell_id),
                cell_type.clone(),
                self.library.name.clone(),
                cell_fit,
                format!("aig.latch{}", id.0),
                new_data_net,
                enable_net,
                q_net,
                clock_net.unwrap_or(GateNetId(0)),
                async_reset,
            )
            .with_safety_classification(safety);
            if let Some(func) = self.lookup_cell_function(&cell_type) {
                cell = cell.with_function(func);
            }

            self.next_cell_id += 1;
            self.netlist.add_cell(cell);
            if reset_to_one {
                self.add_output_inverter(id, q_net, output_net);
            }
        } else {
            // With an asynchronous reset pin, the data dff_decompose freed
            // of the reset (when its node got a cell or a net)
            let data = self
                .latch_decomps
                .get(&id)
                .filter(|decomp| decomp.enable.is_none() && reset_net.is_some())
                .map(|decomp| decomp.data)
                .filter(|released| {
                    released.is_const() || self.node_to_net.contains_key(&released.node)
                })
                .unwrap_or(data);
            let data_net = self.get_or_create_lit_net(aig, data);
            let reset_to_one = reset_net.is_some() && _init == Some(true);
            // The data of a register built from RTL already carries its
            // synchronous reset (`!rst & d`): a reset multiplexer after it
            // would apply the reset a second time. Only for a reset to 0:
            // the multiplexer of a reset to 1 is also how the simulator and
            // the equivalence checker learn the reset value.
            let reset_in_data = sync_reset
                && _init != Some(true)
                && reset.is_some_and(|rst| {
                    super::dff_decompose::value_while(aig, rst, data) == Some(false)
                });

            if sync_reset && !reset_in_data {
                // AUDIT-2 #4: SYNC reset — plain DFF with the reset folded
                // into the D input: D_eff = reset ? reset_value : data.
                // Using DFFR here would reset ASYNCHRONOUSLY — different
                // hardware than the source semantics.
                let init_lit = if _init == Some(true) {
                    AigLit::true_lit()
                } else {
                    AigLit::false_lit()
                };
                let init_net = self.get_or_create_lit_net(aig, init_lit);
                let sync_reset_net = self.get_or_create_lit_net(
                    aig,
                    reset.expect("a synchronous reset has a reset literal"),
                );
                let mux_out = self
                    .netlist
                    .add_net(GateNet::new(GateNetId(0), format!("latch{}_rstmux", id.0)));
                let (mux_type, mux_fit) = self.find_mux2_cell();
                let library_init = self.library.get_cell(&mux_type).and_then(|c| c.lut_init);
                let mut mux = Cell::new_comb(
                    CellId(self.next_cell_id),
                    mux_type.clone(),
                    self.library.name.clone(),
                    mux_fit,
                    format!("aig.latch{}_rstmux", id.0),
                    // A generic MUX2 takes [sel, d0, d1]; an FPGA MUX2 is a LUT
                    // whose truth table reads [d0, d1, sel].
                    if library_init.is_some() {
                        vec![data_net, init_net, sync_reset_net]
                    } else {
                        vec![sync_reset_net, data_net, init_net]
                    },
                    vec![mux_out],
                );
                mux.lut_init = library_init;
                mux.source_op = Some("ResetMux".to_string());
                if let Some(func) = self.lookup_cell_function(&mux_type) {
                    mux = mux.with_function(func);
                }
                self.next_cell_id += 1;
                self.netlist.add_cell(mux);

                let (cell_type, cell_fit, held) = self.find_dff_cell();
                let mut cell = Cell::new_seq(
                    CellId(self.next_cell_id),
                    cell_type.clone(),
                    self.library.name.clone(),
                    cell_fit,
                    format!("aig.latch{}", id.0),
                    vec![mux_out],
                    vec![output_net],
                    clock_net.unwrap_or(GateNetId(0)),
                    None, // sync reset lives in the mux, not on a reset pin
                )
                .with_safety_classification(safety);
                if let Some(func) = self.lookup_cell_function(&cell_type) {
                    cell = cell.with_function(func);
                }
                if held {
                    self.hold_reset_off(&mut cell);
                }
                self.next_cell_id += 1;
                self.netlist.add_cell(cell);
            } else if reset_to_one {
                // AUDIT-2 #4: async reset to ONE — DFFR cells reset to 0, so
                // store the INVERTED value: INV on D going in, INV on Q
                // coming out. Reset drives the internal latch to 0, which
                // reads back as 1 through the output inverter.
                let (inv_type, inv_fit) = self.find_inv_cell();
                let d_inv = self
                    .netlist
                    .add_net(GateNet::new(GateNetId(0), format!("latch{}_dinv", id.0)));
                let mut invd = Cell::new_comb(
                    CellId(self.next_cell_id),
                    inv_type.clone(),
                    self.library.name.clone(),
                    inv_fit,
                    format!("aig.latch{}_dinv", id.0),
                    vec![data_net],
                    vec![d_inv],
                );
                invd.source_op = Some("AsyncResetInvD".to_string());
                if let Some(func) = self.lookup_cell_function(&inv_type) {
                    invd = invd.with_function(func);
                }
                self.next_cell_id += 1;
                self.netlist.add_cell(invd);

                let q_int = self
                    .netlist
                    .add_net(GateNet::new(GateNetId(0), format!("latch{}_qint", id.0)));
                let (cell_type, cell_fit) = self.find_dffr_cell();
                let mut cell = Cell::new_seq(
                    CellId(self.next_cell_id),
                    cell_type.clone(),
                    self.library.name.clone(),
                    cell_fit,
                    format!("aig.latch{}", id.0),
                    vec![d_inv],
                    vec![q_int],
                    clock_net.unwrap_or(GateNetId(0)),
                    reset_net,
                )
                .with_safety_classification(safety);
                if let Some(func) = self.lookup_cell_function(&cell_type) {
                    cell = cell.with_function(func);
                }
                self.next_cell_id += 1;
                self.netlist.add_cell(cell);

                self.add_output_inverter(id, q_int, output_net);
            } else {
                // Async reset to 0, a synchronous reset the data carries,
                // or no reset: DFFR/DFF directly.
                let (cell_type, cell_fit, held) = if reset_net.is_some() {
                    let (cell_type, cell_fit) = self.find_dffr_cell();
                    (cell_type, cell_fit, false)
                } else {
                    self.find_dff_cell()
                };

                // Create cell (AUDIT-2 #4: with CellFunction — see above)
                let mut cell = Cell::new_seq(
                    CellId(self.next_cell_id),
                    cell_type.clone(),
                    self.library.name.clone(),
                    cell_fit,
                    format!("aig.latch{}", id.0),
                    vec![data_net],
                    vec![output_net],
                    clock_net.unwrap_or(GateNetId(0)),
                    reset_net,
                )
                .with_safety_classification(safety);
                if let Some(func) = self.lookup_cell_function(&cell_type) {
                    cell = cell.with_function(func);
                }
                if held {
                    self.hold_reset_off(&mut cell);
                }

                self.next_cell_id += 1;
                self.netlist.add_cell(cell);
            }
        }

        // Note: node_to_net and lit_to_net are already set in pre_create_latch_nets
    }

    /// Get or create a net for a literal (handling inversion)
    fn get_or_create_lit_net(&mut self, aig: &Aig, lit: AigLit) -> GateNetId {
        // Check if we already have this exact literal
        if let Some(&net) = self.lit_to_net.get(&(lit.node, lit.inverted)) {
            return net;
        }

        // If not inverted, try to get the base net — but only if the cell output
        // is NOT the inverted form. When output_inverted=true was used during
        // tech mapping, node_to_net stores the inverted output (e.g., XOR2 for
        // an XNOR node). In that case, we need to create an INV on top to get
        // the non-inverted form.
        if !lit.inverted {
            if let Some(&net) = self.node_to_net.get(&lit.node) {
                if self.lit_to_net.contains_key(&(lit.node, true)) {
                    // output_inverted case: node_to_net holds the inverted form.
                    // Create an inverter to get the non-inverted form.
                    let inv_net = self.netlist.add_net(GateNet::new(
                        GateNetId(0),
                        format!("n{}_noninv", lit.node.0),
                    ));
                    let (cell_type, cell_fit) = self.find_inv_cell();
                    let safety = aig
                        .get_safety_info(lit.node)
                        .map(|s| {
                            s.classification
                                .clone()
                                .unwrap_or(CellSafetyClassification::Functional)
                        })
                        .unwrap_or(CellSafetyClassification::Functional);
                    let mut cell = Cell::new_comb(
                        CellId(self.next_cell_id),
                        cell_type.clone(),
                        self.library.name.clone(),
                        cell_fit,
                        format!("aig.noninv{}", lit.node.0),
                        vec![net],
                        vec![inv_net],
                    )
                    .with_safety_classification(safety);
                    if let Some(func) = self.lookup_cell_function(&cell_type) {
                        cell = cell.with_function(func);
                    }
                    self.next_cell_id += 1;
                    self.netlist.add_cell(cell);
                    self.lit_to_net.insert((lit.node, false), inv_net);
                    return inv_net;
                } else {
                    // Normal case: node_to_net holds the non-inverted form
                    self.lit_to_net.insert((lit.node, false), net);
                    return net;
                }
            }
        }

        // Handle constant
        if lit.node == AigNodeId::FALSE {
            if lit.inverted {
                // Constant 1 - use pre-created net from create_const_nets
                if let Some(&net) = self.lit_to_net.get(&(AigNodeId::FALSE, true)) {
                    return net;
                }
                // Fallback: create if not exists (shouldn't happen if create_const_nets was called)
                let const1 = self
                    .netlist
                    .add_net(GateNet::new(GateNetId(0), "const_1".to_string()));
                self.lit_to_net.insert((AigNodeId::FALSE, true), const1);
                return const1;
            } else {
                // Constant 0
                return *self.node_to_net.get(&AigNodeId::FALSE).unwrap();
            }
        }

        // Need to create an inverter (or the base net is missing)
        let base_net = if let Some(&net) = self.node_to_net.get(&lit.node) {
            net
        } else if let Some(AigNode::And { left, right }) = aig.get_node(lit.node).cloned() {
            // AND node not yet processed — emit it on demand.
            // This can happen when the topological sort or tech mapper misses
            // AND nodes in the transitive fanin of latch data inputs.
            self.process_and_node(aig, lit.node, left, right);
            // CORRECTNESS: the on-demand emission may have produced an
            // OUTPUT-INVERTED mapped cell (e.g. NAND3 implementing an AND node),
            // registering node_to_net with the complemented net. Re-resolve
            // through the polarity-aware paths above instead of blindly taking
            // node_to_net as the non-inverted value — doing the latter silently
            // flipped the phase of every consumer that requested the literal
            // before the producer was written (preset-dependent miscompiles:
            // the SpiMaster/FSM `count == 7` inversion, see BUG_TRIAGE doc).
            if self.node_to_net.contains_key(&lit.node)
                || self.lit_to_net.contains_key(&(lit.node, lit.inverted))
            {
                return self.get_or_create_lit_net(aig, lit);
            }
            self.netlist
                .add_net(GateNet::new(GateNetId(0), format!("n{}", lit.node.0)))
        } else {
            // Non-AND node without a net — create placeholder
            self.netlist
                .add_net(GateNet::new(GateNetId(0), format!("n{}", lit.node.0)))
        };

        if lit.inverted {
            // Create inverter
            let inv_net = self
                .netlist
                .add_net(GateNet::new(GateNetId(0), format!("n{}_inv", lit.node.0)));

            let (cell_type, cell_fit) = self.find_inv_cell();

            // Get safety from source node
            let safety = aig
                .get_safety_info(lit.node)
                .map(|s| {
                    s.classification
                        .clone()
                        .unwrap_or(CellSafetyClassification::Functional)
                })
                .unwrap_or(CellSafetyClassification::Functional);

            let mut cell = Cell::new_comb(
                CellId(self.next_cell_id),
                cell_type.clone(),
                self.library.name.clone(),
                cell_fit,
                format!("aig.inv{}", lit.node.0),
                vec![base_net],
                vec![inv_net],
            )
            .with_safety_classification(safety);
            if let Some(func) = self.lookup_cell_function(&cell_type) {
                cell = cell.with_function(func);
            }

            self.next_cell_id += 1;
            self.netlist.add_cell(cell);

            self.lit_to_net.insert((lit.node, true), inv_net);
            inv_net
        } else {
            self.lit_to_net.insert((lit.node, false), base_net);
            base_net
        }
    }

    /// Create output nets
    fn create_outputs(&mut self, aig: &Aig) {
        for (name, lit) in aig.outputs() {
            // For constant outputs, create a dedicated net with a tie cell
            // This ensures each output has its own net even if multiple outputs
            // are tied to the same constant
            if lit.node == AigNodeId::FALSE {
                let is_one = lit.inverted;
                // Create a dedicated net for this output
                let output_net = self
                    .netlist
                    .add_net(GateNet::new(GateNetId(0), name.clone()));

                // Add tie cell to drive the net
                self.netlist.add_tie_cell(name, if is_one { 1 } else { 0 });

                // Mark as output
                if let Some(gate_net) = self.netlist.get_net_mut(output_net) {
                    gate_net.is_output = true;
                }
                self.netlist.outputs.push(output_net);
            } else {
                // Non-constant output - use the existing logic
                let source_net = self.get_or_create_lit_net(aig, *lit);

                // Check if this net is already used as another output.
                // This happens when two outputs share the same AIG literal
                // (e.g., shift: stage2_out[0] = stage1_out[1], so their
                // inverted forms share the same AIG node). Each output needs
                // its own dedicated net to avoid rename conflicts.
                let is_already_output = self
                    .netlist
                    .get_net_mut(source_net)
                    .map(|n| n.is_output)
                    .unwrap_or(false);

                let output_net = if is_already_output {
                    // Create a dedicated net and a BUF to drive it
                    let new_net = self
                        .netlist
                        .add_net(GateNet::new(GateNetId(0), name.clone()));
                    let (buf_type, buf_fit) = self.find_buf_cell();
                    let mut cell = Cell::new_comb(
                        CellId(self.next_cell_id),
                        buf_type.clone(),
                        self.library.name.clone(),
                        buf_fit,
                        format!("aig.out_buf_{}", name),
                        vec![source_net],
                        vec![new_net],
                    );
                    if let Some(func) = self.lookup_cell_function(&buf_type) {
                        cell = cell.with_function(func);
                    }
                    self.next_cell_id += 1;
                    self.netlist.add_cell(cell);
                    new_net
                } else {
                    // Check if this net is a physical pseudo-input (NCL decode,
                    // BRAM, DSP) or a PRIMARY INPUT. Don't rename those — create
                    // a BUF so the net keeps its original name.
                    //
                    // For primary inputs this is load-bearing for hierarchical
                    // synthesis: a passthrough output (e.g. `sm_state = sm_st`
                    // where `sm_st` is a promoted input driven by a child
                    // instance) used to RENAME the input net to the output name.
                    // The stitcher then connected the child's driver to a
                    // freshly-created net with the old input name, leaving the
                    // real output net floating (BMC caught the netlist driving
                    // outputs from nothing; see BUG_TRIAGE FIXED-6).
                    let is_phys = self.physical_nets.contains(&source_net);
                    let is_primary_input = self
                        .netlist
                        .get_net_mut(source_net)
                        .map(|n| n.is_input)
                        .unwrap_or(false);
                    if is_phys || is_primary_input {
                        let new_net = self
                            .netlist
                            .add_net(GateNet::new(GateNetId(0), name.clone()));
                        let (buf_type, buf_fit) = self.find_buf_cell();
                        let mut cell = Cell::new_comb(
                            CellId(self.next_cell_id),
                            buf_type.clone(),
                            self.library.name.clone(),
                            buf_fit,
                            format!("aig.phys_buf_{}", name),
                            vec![source_net],
                            vec![new_net],
                        );
                        if let Some(func) = self.lookup_cell_function(&buf_type) {
                            cell = cell.with_function(func);
                        }
                        self.next_cell_id += 1;
                        self.netlist.add_cell(cell);
                        new_net
                    } else {
                        // First use of this net as output — rename in place
                        self.netlist.rename_net(source_net, name.clone());
                        source_net
                    }
                };

                // Mark this net as output
                if let Some(gate_net) = self.netlist.get_net_mut(output_net) {
                    gate_net.is_output = true;
                }

                // Add to outputs list if not already there
                if !self.netlist.outputs.contains(&output_net) {
                    self.netlist.outputs.push(output_net);
                }
            }
        }
    }

    /// Look up the CellFunction for a cell type name from the library.
    /// Returns None if the cell is not in the library.
    fn lookup_cell_function(&self, cell_type: &str) -> Option<CellFunction> {
        self.library.get_cell(cell_type).map(|c| c.function.clone())
    }

    /// Find an AND2 cell in the library
    ///
    /// Panics if the library doesn't contain an AND2 or NAND2 cell.
    fn find_and2_cell(&self) -> (String, f64) {
        // First try to find an AND2
        let and2_cells = self.library.find_cells_by_function(&CellFunction::And2);
        if let Some(cell) = and2_cells.first() {
            return (cell.name.clone(), cell.fit);
        }

        // Fall back to NAND2 + INV (will be handled by optimizer)
        let nand2_cells = self.library.find_cells_by_function(&CellFunction::Nand2);
        if let Some(cell) = nand2_cells.first() {
            // Return NAND2 - the output inversion is handled by AIG lit
            return (cell.name.clone(), cell.fit);
        }

        panic!(
            "Technology library '{}' does not contain AND2 or NAND2 cells. \
             Cannot synthesize combinational logic without these primitives.",
            self.library.name
        )
    }

    /// Try to find an ANDNOT cell in the library (computes A & ~B)
    /// Returns None if the library doesn't have this cell type
    fn try_find_andnot_cell(&self) -> Option<(String, f64)> {
        self.library
            .find_best_cell(&CellFunction::AndNot)
            .map(|cell| (cell.name.clone(), cell.fit))
    }

    /// Try to find a NOR2 cell in the library
    /// Returns None if the library doesn't have this cell type
    fn try_find_nor2_cell(&self) -> Option<(String, f64)> {
        self.library
            .find_best_cell(&CellFunction::Nor2)
            .map(|cell| (cell.name.clone(), cell.fit))
    }

    /// Try to find an ORNOT cell in the library (computes A | ~B)
    /// Returns None if the library doesn't have this cell type
    fn try_find_ornot_cell(&self) -> Option<(String, f64)> {
        self.library
            .find_best_cell(&CellFunction::OrNot)
            .map(|cell| (cell.name.clone(), cell.fit))
    }

    /// Try to find a NAND2 cell in the library
    /// Returns None if the library doesn't have this cell type
    fn try_find_nand2_cell(&self) -> Option<(String, f64)> {
        self.library
            .find_best_cell(&CellFunction::Nand2)
            .map(|cell| (cell.name.clone(), cell.fit))
    }

    /// Select the best cell for an AND operation based on input inversions
    /// and what cells are available in the technology library.
    ///
    /// This is the core library-agnostic optimization: we query what primitives
    /// are available and pick the best option for each pattern.
    fn select_best_and_cell(&self, left: AigLit, right: AigLit) -> (String, f64, AigLit, AigLit) {
        let (and2_name, and2_fit) = self.find_and2_cell();
        let (inv_name, inv_fit) = self.find_inv_cell();
        let _ = inv_name; // Will be used for cost calculation

        match (left.inverted, right.inverted) {
            (false, false) => {
                // AND(a, b) → AND2 (no alternatives needed)
                (and2_name, and2_fit, left, right)
            }

            (true, false) | (false, true) => {
                // AND(~a, b) or AND(a, ~b) → Try ANDNOT, else AND2 + INV
                let (inverted_input, non_inverted_input) = if left.inverted {
                    (left, right)
                } else {
                    (right, left)
                };

                // Option 1: Use ANDNOT if available
                // ANDNOT computes A & ~B, so A=non_inverted, B=inverted.node
                if let Some((andnot_name, andnot_fit)) = self.try_find_andnot_cell() {
                    let uninverted = AigLit {
                        node: inverted_input.node,
                        inverted: false,
                    };
                    // Cost comparison: ANDNOT vs AND2 + INV
                    if andnot_fit <= and2_fit + inv_fit {
                        return (andnot_name, andnot_fit, non_inverted_input, uninverted);
                    }
                }

                // Option 2: Use NAND + output_inversion pattern
                // ~(a & b) with inverted output = a & b
                // For AND(~x, y): we could use ~NAND(x, ~y) but that's more complex

                // Fallback: Use AND2 with inverted input (inverter will be created)
                (and2_name, and2_fit, left, right)
            }

            (true, true) => {
                // AND(~a, ~b) = ~(a | b) = NOR2(a, b) by DeMorgan
                let uninverted_left = AigLit {
                    node: left.node,
                    inverted: false,
                };
                let uninverted_right = AigLit {
                    node: right.node,
                    inverted: false,
                };

                // Option 1: Use NOR2 if available (best option, single cell)
                if let Some((nor2_name, nor2_fit)) = self.try_find_nor2_cell() {
                    // Cost: NOR2 vs AND2 + 2*INV
                    if nor2_fit <= and2_fit + 2.0 * inv_fit {
                        return (nor2_name, nor2_fit, uninverted_left, uninverted_right);
                    }
                }

                // Option 2: Use NAND with inverted output
                // AND(~a, ~b) = ~NAND(~a, ~b) - but NAND(~a,~b) = ~(~a & ~b) = a | b
                // So ~NAND(~a,~b) = ~(a | b) = NOR - same as NOR2
                // This doesn't help unless we can share the output inversion

                // Fallback: Use AND2 with both inputs inverted
                (and2_name, and2_fit, left, right)
            }
        }
    }

    /// Find an inverter cell in the library
    ///
    /// Panics if the library doesn't contain an INV cell.
    fn find_mux2_cell(&self) -> (String, f64) {
        self.library
            .find_best_cell(&crate::tech_library::CellFunction::Mux2)
            .map(|c| (c.name.clone(), c.fit))
            .unwrap_or_else(|| ("MUX2_X1".to_string(), 0.3))
    }

    fn find_inv_cell(&self) -> (String, f64) {
        let inv_cells = self.library.find_cells_by_function(&CellFunction::Inv);
        if let Some(cell) = inv_cells.first() {
            return (cell.name.clone(), cell.fit);
        }
        panic!(
            "Technology library '{}' does not contain INV cell. \
             Cannot synthesize without an inverter primitive.",
            self.library.name
        )
    }

    /// Find a BUF cell in the library
    fn find_buf_cell(&self) -> (String, f64) {
        let buf_cells = self.library.find_cells_by_function(&CellFunction::Buf);
        if let Some(cell) = buf_cells.first() {
            return (cell.name.clone(), cell.fit);
        }
        // Fallback: use two inverters conceptually, but just use INV name
        // since we only need a buffer for output isolation
        let inv = self.find_inv_cell();
        (format!("BUF_from_{}", inv.0), inv.1 * 2.0)
    }

    /// The cell for a flip-flop that is never reset, and whether it is
    /// one with a reset pin all the same: a library whose every
    /// flip-flop has one (IHP's sg13g2) builds a plain flip-flop from it
    /// with the reset held off (see [`Self::hold_reset_off`]).
    ///
    /// Panics if the library has neither.
    fn find_dff_cell(&self) -> (String, f64, bool) {
        let dff_cells = self.library.find_cells_by_function(&CellFunction::Dff);
        if let Some(cell) = dff_cells.first() {
            return (cell.name.clone(), cell.fit, false);
        }
        let with_reset = self.library.find_cells_by_function(&CellFunction::DffR);
        if let Some(cell) = with_reset.first() {
            return (cell.name.clone(), cell.fit, true);
        }
        panic!(
            "Technology library '{}' does not contain DFF cell. \
             Cannot synthesize sequential logic without a flip-flop primitive.",
            self.library.name
        )
    }

    /// Put the reset of a flip-flop that is never reset on the constant
    /// that keeps it off (a cell's reset net is active high here), and
    /// mark the cell as held
    fn hold_reset_off(&self, cell: &mut Cell) {
        cell.reset = Some(self.node_to_net[&AigNodeId::FALSE]);
        cell.parameters
            .insert(FF_RESET_HELD_PARAM.to_string(), "1".to_string());
    }

    /// Find a DFFR cell in the library
    ///
    /// Panics if the library doesn't contain a DFFR cell.
    fn find_dffr_cell(&self) -> (String, f64) {
        let dffr_cells = self.library.find_cells_by_function(&CellFunction::DffR);
        if let Some(cell) = dffr_cells.first() {
            return (cell.name.clone(), cell.fit);
        }
        panic!(
            "Technology library '{}' does not contain DFFR (DFF with reset) cell. \
             Cannot synthesize latches with reset without this primitive.",
            self.library.name
        )
    }

    /// Find a DffE cell (DFF with synchronous enable) in the library. A
    /// library without one (a PDK whose enable flip-flop is excluded from
    /// synthesis) keeps the enable as logic on a plain flip-flop's data.
    fn find_sdffe_cell(&self) -> Option<(String, f64)> {
        self.library
            .find_cells_by_function(&CellFunction::DffE)
            .first()
            .map(|cell| (cell.name.clone(), cell.fit))
    }

    /// Find a DffRE cell (DFF with enable and reset) in the library.
    fn find_dffre_cell(&self) -> Option<(String, f64)> {
        self.library
            .find_cells_by_function(&CellFunction::DffRE)
            .first()
            .map(|cell| (cell.name.clone(), cell.fit))
    }

    /// The inverter that reads a register storing its inverse (to reset to
    /// 1 with a cell that resets to 0) back into its output net.
    fn add_output_inverter(&mut self, latch: AigNodeId, stored: GateNetId, output: GateNetId) {
        let (inv_type, inv_fit) = self.find_inv_cell();
        let mut invq = Cell::new_comb(
            CellId(self.next_cell_id),
            inv_type.clone(),
            self.library.name.clone(),
            inv_fit,
            format!("aig.latch{}_qinv", latch.0),
            vec![stored],
            vec![output],
        );
        invq.source_op = Some("AsyncResetInvQ".to_string());
        if let Some(func) = self.lookup_cell_function(&inv_type) {
            invq = invq.with_function(func);
        }
        self.next_cell_id += 1;
        self.netlist.add_cell(invq);
    }

    /// Try to find a TIE_HIGH cell in the library (constant 1 driver)
    /// Returns None if the library doesn't have this cell type
    fn try_find_tie_high_cell(&self) -> Option<(String, f64)> {
        self.library
            .find_best_cell(&CellFunction::TieHigh)
            .map(|cell| (cell.name.clone(), cell.fit))
    }

    /// Try to find a TIE_LOW cell in the library (constant 0 driver)
    /// Returns None if the library doesn't have this cell type
    fn try_find_tie_low_cell(&self) -> Option<(String, f64)> {
        self.library
            .find_best_cell(&CellFunction::TieLow)
            .map(|cell| (cell.name.clone(), cell.fit))
    }

    /// Process a barrier node (power domain boundary)
    #[allow(clippy::too_many_arguments)]
    fn process_barrier_node(
        &mut self,
        aig: &Aig,
        id: AigNodeId,
        barrier_type: BarrierType,
        data: AigLit,
        enable: Option<AigLit>,
        clock: Option<AigNodeId>,
        reset: Option<AigLit>,
        _init: Option<bool>,
    ) {
        // Get input nets
        let data_net = self.get_or_create_lit_net(aig, data);

        // Create output net
        let output_net = self
            .netlist
            .add_net(GateNet::new(GateNetId(0), format!("barrier{}", id.0)));

        // Get safety info
        let safety = aig
            .get_safety_info(id)
            .map(|s| {
                s.classification
                    .clone()
                    .unwrap_or(CellSafetyClassification::Functional)
            })
            .unwrap_or(CellSafetyClassification::Functional);

        // Find appropriate cell and create it
        let (cell_type, cell_fit, inputs, is_seq) = match barrier_type {
            BarrierType::LevelShifterLH => {
                let (name, fit) = self.find_level_shifter_lh_cell();
                (name, fit, vec![data_net], false)
            }
            BarrierType::LevelShifterHL => {
                let (name, fit) = self.find_level_shifter_hl_cell();
                (name, fit, vec![data_net], false)
            }
            BarrierType::AlwaysOnBuf => {
                let (name, fit) = self.find_always_on_buf_cell();
                (name, fit, vec![data_net], false)
            }
            BarrierType::IsolationAnd => {
                let enable_net = enable
                    .map(|e| self.get_or_create_lit_net(aig, e))
                    .unwrap_or_else(|| {
                        // Use pre-created constant 1 net if no enable
                        *self
                            .lit_to_net
                            .get(&(AigNodeId::FALSE, true))
                            .expect("const_1 net should be pre-created")
                    });
                let (name, fit) = self.find_isolation_and_cell();
                (name, fit, vec![data_net, enable_net], false)
            }
            BarrierType::IsolationOr => {
                let enable_net = enable
                    .map(|e| self.get_or_create_lit_net(aig, e))
                    .unwrap_or_else(|| {
                        // Create a constant 0 net if no enable
                        *self.node_to_net.get(&AigNodeId::FALSE).unwrap()
                    });
                let (name, fit) = self.find_isolation_or_cell();
                (name, fit, vec![data_net, enable_net], false)
            }
            BarrierType::IsolationLatch => {
                let (name, fit) = self.find_isolation_latch_cell();
                (name, fit, vec![data_net], true)
            }
            BarrierType::RetentionDff => {
                let (name, fit) = self.find_retention_dff_cell();
                (name, fit, vec![data_net], true)
            }
            BarrierType::RetentionDffR => {
                let (name, fit) = self.find_retention_dffr_cell();
                (name, fit, vec![data_net], true)
            }
            BarrierType::PowerSwitchHeader => {
                let (name, fit) = self.find_power_switch_header_cell();
                (name, fit, vec![data_net], false)
            }
            BarrierType::PowerSwitchFooter => {
                let (name, fit) = self.find_power_switch_footer_cell();
                (name, fit, vec![data_net], false)
            }
            // I/O Pad barriers
            BarrierType::InputPad => {
                let (name, fit) = self.find_input_pad_cell();
                (name, fit, vec![data_net], false)
            }
            BarrierType::OutputPad => {
                let enable_net = enable
                    .map(|e| self.get_or_create_lit_net(aig, e))
                    .unwrap_or_else(|| {
                        // Use pre-created constant 1 (always enabled) if no OE
                        *self
                            .lit_to_net
                            .get(&(AigNodeId::FALSE, true))
                            .expect("const_1 net should be pre-created")
                    });
                let (name, fit) = self.find_output_pad_cell();
                (name, fit, vec![data_net, enable_net], false)
            }
            BarrierType::BidirPad => {
                let enable_net = enable
                    .map(|e| self.get_or_create_lit_net(aig, e))
                    .unwrap_or_else(|| {
                        // Use pre-created constant 1 (output enabled) if no OE
                        *self
                            .lit_to_net
                            .get(&(AigNodeId::FALSE, true))
                            .expect("const_1 net should be pre-created")
                    });
                let (name, fit) = self.find_bidir_pad_cell();
                (name, fit, vec![data_net, enable_net], false)
            }
            BarrierType::ClockPad => {
                let (name, fit) = self.find_clock_pad_cell();
                (name, fit, vec![data_net], false)
            }
            BarrierType::AnalogPad => {
                let (name, fit) = self.find_analog_pad_cell();
                (name, fit, vec![data_net], false)
            }
        };

        // Create the cell
        let cell = if is_seq {
            let clock_net = clock.and_then(|c| self.node_to_net.get(&c).copied());
            let reset_net = reset.map(|r| self.get_or_create_lit_net(aig, r));

            Cell::new_seq(
                CellId(self.next_cell_id),
                cell_type,
                self.library.name.clone(),
                cell_fit,
                format!("aig.barrier{}", id.0),
                inputs,
                vec![output_net],
                clock_net.unwrap_or(GateNetId(0)),
                reset_net,
            )
            .with_safety_classification(safety)
        } else {
            Cell::new_comb(
                CellId(self.next_cell_id),
                cell_type,
                self.library.name.clone(),
                cell_fit,
                format!("aig.barrier{}", id.0),
                inputs,
                vec![output_net],
            )
            .with_safety_classification(safety)
        };

        self.next_cell_id += 1;
        self.netlist.add_cell(cell);

        // Store mapping
        self.node_to_net.insert(id, output_net);
        self.lit_to_net.insert((id, false), output_net);
    }

    /// Find a level shifter LH cell in the library
    ///
    /// Panics if the library doesn't contain a level shifter LH cell.
    fn find_level_shifter_lh_cell(&self) -> (String, f64) {
        let cells = self
            .library
            .find_cells_by_function(&CellFunction::LevelShifterLH);
        if let Some(cell) = cells.first() {
            return (cell.name.clone(), cell.fit);
        }
        panic!(
            "Technology library '{}' does not contain LevelShifterLH cell. \
             Cannot synthesize level shifter barriers without this primitive.",
            self.library.name
        )
    }

    /// Find a level shifter HL cell in the library
    ///
    /// Panics if the library doesn't contain a level shifter HL cell.
    fn find_level_shifter_hl_cell(&self) -> (String, f64) {
        let cells = self
            .library
            .find_cells_by_function(&CellFunction::LevelShifterHL);
        if let Some(cell) = cells.first() {
            return (cell.name.clone(), cell.fit);
        }
        panic!(
            "Technology library '{}' does not contain LevelShifterHL cell. \
             Cannot synthesize level shifter barriers without this primitive.",
            self.library.name
        )
    }

    /// Find an always-on buffer cell in the library
    ///
    /// Panics if the library doesn't contain an always-on buffer cell.
    fn find_always_on_buf_cell(&self) -> (String, f64) {
        let cells = self
            .library
            .find_cells_by_function(&CellFunction::AlwaysOnBuf);
        if let Some(cell) = cells.first() {
            return (cell.name.clone(), cell.fit);
        }
        panic!(
            "Technology library '{}' does not contain AlwaysOnBuf cell. \
             Cannot synthesize always-on buffers without this primitive.",
            self.library.name
        )
    }

    /// Find an isolation AND cell in the library
    ///
    /// Panics if the library doesn't contain an isolation AND cell.
    fn find_isolation_and_cell(&self) -> (String, f64) {
        let cells = self
            .library
            .find_cells_by_function(&CellFunction::IsolationAnd);
        if let Some(cell) = cells.first() {
            return (cell.name.clone(), cell.fit);
        }
        panic!(
            "Technology library '{}' does not contain IsolationAnd cell. \
             Cannot synthesize isolation barriers without this primitive.",
            self.library.name
        )
    }

    /// Find an isolation OR cell in the library
    ///
    /// Panics if the library doesn't contain an isolation OR cell.
    fn find_isolation_or_cell(&self) -> (String, f64) {
        let cells = self
            .library
            .find_cells_by_function(&CellFunction::IsolationOr);
        if let Some(cell) = cells.first() {
            return (cell.name.clone(), cell.fit);
        }
        panic!(
            "Technology library '{}' does not contain IsolationOr cell. \
             Cannot synthesize isolation barriers without this primitive.",
            self.library.name
        )
    }

    /// Find an isolation latch cell in the library
    ///
    /// Panics if the library doesn't contain an isolation latch cell.
    fn find_isolation_latch_cell(&self) -> (String, f64) {
        let cells = self
            .library
            .find_cells_by_function(&CellFunction::IsolationLatch);
        if let Some(cell) = cells.first() {
            return (cell.name.clone(), cell.fit);
        }
        panic!(
            "Technology library '{}' does not contain IsolationLatch cell. \
             Cannot synthesize isolation latches without this primitive.",
            self.library.name
        )
    }

    /// Find a retention DFF cell in the library
    ///
    /// Panics if the library doesn't contain a retention DFF cell.
    fn find_retention_dff_cell(&self) -> (String, f64) {
        let cells = self
            .library
            .find_cells_by_function(&CellFunction::RetentionDff);
        if let Some(cell) = cells.first() {
            return (cell.name.clone(), cell.fit);
        }
        panic!(
            "Technology library '{}' does not contain RetentionDff cell. \
             Cannot synthesize retention registers without this primitive.",
            self.library.name
        )
    }

    /// Find a retention DFFR cell in the library
    ///
    /// Panics if the library doesn't contain a retention DFFR cell.
    fn find_retention_dffr_cell(&self) -> (String, f64) {
        let cells = self
            .library
            .find_cells_by_function(&CellFunction::RetentionDffR);
        if let Some(cell) = cells.first() {
            return (cell.name.clone(), cell.fit);
        }
        panic!(
            "Technology library '{}' does not contain RetentionDffR cell. \
             Cannot synthesize retention registers with reset without this primitive.",
            self.library.name
        )
    }

    /// Find a power switch header cell in the library
    ///
    /// Panics if the library doesn't contain a power switch header cell.
    fn find_power_switch_header_cell(&self) -> (String, f64) {
        let cells = self
            .library
            .find_cells_by_function(&CellFunction::PowerSwitchHeader);
        if let Some(cell) = cells.first() {
            return (cell.name.clone(), cell.fit);
        }
        panic!(
            "Technology library '{}' does not contain PowerSwitchHeader cell. \
             Cannot synthesize power switch barriers without this primitive.",
            self.library.name
        )
    }

    /// Find a power switch footer cell in the library
    ///
    /// Panics if the library doesn't contain a power switch footer cell.
    fn find_power_switch_footer_cell(&self) -> (String, f64) {
        let cells = self
            .library
            .find_cells_by_function(&CellFunction::PowerSwitchFooter);
        if let Some(cell) = cells.first() {
            return (cell.name.clone(), cell.fit);
        }
        panic!(
            "Technology library '{}' does not contain PowerSwitchFooter cell. \
             Cannot synthesize power switch barriers without this primitive.",
            self.library.name
        )
    }

    // ========================================================================
    // I/O Pad Cell Finders
    // ========================================================================

    /// Find an input pad cell in the library
    ///
    /// Panics if the library doesn't contain an input pad cell.
    fn find_input_pad_cell(&self) -> (String, f64) {
        let cells = self.library.find_cells_by_function(&CellFunction::InputPad);
        if let Some(cell) = cells.first() {
            return (cell.name.clone(), cell.fit);
        }
        panic!(
            "Technology library '{}' does not contain InputPad cell. \
             Cannot synthesize input pads without this primitive.",
            self.library.name
        )
    }

    /// Find an output pad cell in the library
    ///
    /// Panics if the library doesn't contain an output pad cell.
    fn find_output_pad_cell(&self) -> (String, f64) {
        let cells = self
            .library
            .find_cells_by_function(&CellFunction::OutputPad);
        if let Some(cell) = cells.first() {
            return (cell.name.clone(), cell.fit);
        }
        panic!(
            "Technology library '{}' does not contain OutputPad cell. \
             Cannot synthesize output pads without this primitive.",
            self.library.name
        )
    }

    /// Find a bidirectional pad cell in the library
    ///
    /// Panics if the library doesn't contain a bidirectional pad cell.
    fn find_bidir_pad_cell(&self) -> (String, f64) {
        let cells = self.library.find_cells_by_function(&CellFunction::BidirPad);
        if let Some(cell) = cells.first() {
            return (cell.name.clone(), cell.fit);
        }
        panic!(
            "Technology library '{}' does not contain BidirPad cell. \
             Cannot synthesize bidirectional pads without this primitive.",
            self.library.name
        )
    }

    /// Find a clock pad cell in the library
    ///
    /// Panics if the library doesn't contain a clock pad cell.
    fn find_clock_pad_cell(&self) -> (String, f64) {
        let cells = self.library.find_cells_by_function(&CellFunction::ClockPad);
        if let Some(cell) = cells.first() {
            return (cell.name.clone(), cell.fit);
        }
        panic!(
            "Technology library '{}' does not contain ClockPad cell. \
             Cannot synthesize clock pads without this primitive.",
            self.library.name
        )
    }

    /// Find an analog pad cell in the library
    ///
    /// Panics if the library doesn't contain an analog pad cell.
    fn find_analog_pad_cell(&self) -> (String, f64) {
        let cells = self
            .library
            .find_cells_by_function(&CellFunction::AnalogPad);
        if let Some(cell) = cells.first() {
            return (cell.name.clone(), cell.fit);
        }
        panic!(
            "Technology library '{}' does not contain AnalogPad cell. \
             Cannot synthesize analog pads without this primitive.",
            self.library.name
        )
    }
}

/// Simplified writer that maps AND nodes directly to NAND2 gates
/// This is the basic mapping; the optimizer can improve it later.
pub fn write_aig_to_gates(aig: &Aig, library: &TechLibrary) -> GateNetlist {
    let writer = AigWriter::new(library);
    writer.write(aig)
}

/// Expand a K-input truth table to a 16-bit LUT4 INIT value.
///
/// For K<4 inputs, the K-bit pattern is replicated to fill 16 bits.
/// This ensures that unused higher-order inputs don't affect the output.
/// Example: 2-input AND (tt=0x8, K=2) → 0x8888 (replicated 4×).
/// A wider table (K>4, a LUT5 cell) is kept whole.
fn expand_truth_table_to_lut4(tt: u64, num_inputs: usize) -> u64 {
    let k_bits = 1usize << num_inputs; // number of entries in the K-input truth table
    let k_mask = (1u64 << k_bits) - 1;
    let base = tt & k_mask;

    match num_inputs {
        0 => {
            // Constant: replicate bit 0 across all 16 bits
            if base & 1 != 0 {
                0xFFFF
            } else {
                0x0000
            }
        }
        1 => {
            // 2-entry → replicate 8 times to fill 16 bits
            let mut init = 0u64;
            for i in 0..8 {
                init |= base << (i * 2);
            }
            init & 0xFFFF
        }
        2 => {
            // 4-entry → replicate 4 times
            let mut init = 0u64;
            for i in 0..4 {
                init |= base << (i * 4);
            }
            init & 0xFFFF
        }
        3 => {
            // 8-entry → replicate 2 times
            (base | (base << 8)) & 0xFFFF
        }
        4 => {
            // Already 16 entries, just mask
            base & 0xFFFF
        }
        _ => {
            // A wider LUT (LUT5 and up) holds its whole table.
            base
        }
    }
}

/// Complement a truth table variable (absorb input inversion).
///
/// If input `k` is inverted, the LUT sees `!xk` instead of `xk`.
/// We transform the truth table so that `tt'[...xk...] = tt[...!xk...]`,
/// i.e., swap all pairs of bit positions that differ only in bit `k`.
fn complement_tt_input(tt: u64, input: usize, num_inputs: usize) -> u64 {
    let num_entries = 1usize << num_inputs;
    let mut result = 0u64;
    for i in 0..num_entries {
        // For each truth table entry, read from the position with bit `input` flipped
        let j = i ^ (1 << input);
        if (tt >> j) & 1 == 1 {
            result |= 1u64 << i;
        }
    }
    result
}

/// Post-processing pass: absorb INV cells into downstream LUT truth tables.
///
/// On FPGA, every INV cell wastes a full LUT4. This pass finds INV cells
/// whose output feeds only into LUT4 cells, and absorbs the inversion by
/// complementing the appropriate truth table variable. The INV cell is then
/// removed and the LUT input is connected directly to the INV's source.
pub fn absorb_inverters_into_luts(netlist: &mut GateNetlist) -> usize {
    // Step 1: Build consumer map: output_net → [(cell_index, input_pin_index)]
    let mut consumers: HashMap<GateNetId, Vec<(usize, usize)>> = HashMap::new();
    for (cell_idx, cell) in netlist.cells.iter().enumerate() {
        for (pin_idx, &net_id) in cell.inputs.iter().enumerate() {
            consumers
                .entry(net_id)
                .or_default()
                .push((cell_idx, pin_idx));
        }
        // Clock and reset pins cannot absorb an inversion: an inverter
        // that drives one stays
        if let Some(clk_net) = cell.clock {
            consumers
                .entry(clk_net)
                .or_default()
                .push((cell_idx, CLOCK_PIN));
        }
        if let Some(rst_net) = cell.reset {
            consumers
                .entry(rst_net)
                .or_default()
                .push((cell_idx, RESET_PIN));
        }
    }

    // Also track output port nets — can't remove INVs driving output ports
    let output_nets: HashSet<GateNetId> = netlist.outputs.iter().copied().collect();

    // Step 2: Find INV cells whose output feeds only LUT4 cells
    let mut inv_removals: Vec<(usize, GateNetId, GateNetId)> = Vec::new(); // (cell_idx, inv_input_net, inv_output_net)

    for (cell_idx, cell) in netlist.cells.iter().enumerate() {
        // Detect INV cells: function is Inv, or cell_type contains "INV" and has 1 input, 1 output
        let is_inv = cell
            .function
            .as_ref()
            .is_some_and(|f| matches!(f, CellFunction::Inv))
            || (cell.cell_type.contains("INV")
                && cell.inputs.len() == 1
                && cell.outputs.len() == 1);

        if !is_inv || cell.inputs.is_empty() || cell.outputs.is_empty() {
            continue;
        }

        let inv_input = cell.inputs[0];
        let inv_output = cell.outputs[0];

        // Skip if the INV output is a primary output
        if output_nets.contains(&inv_output) {
            continue;
        }

        // Check all consumers of the INV output
        let consumer_list = match consumers.get(&inv_output) {
            Some(list) if !list.is_empty() => list,
            _ => continue, // No consumers or dead — skip (DCE will handle dead)
        };

        // ALL consumers must be LUT cells (have lut_init)
        let all_consumers_are_luts = consumer_list.iter().all(|&(ci, pin)| {
            pin < RESET_PIN
                && netlist.cells[ci].lut_variables().is_some()
                && !netlist.cells[ci].is_kept()
        });

        if all_consumers_are_luts {
            inv_removals.push((cell_idx, inv_input, inv_output));
        }
    }

    let removed = inv_removals.len();

    // Step 3: Apply absorption — complement LUT truth tables and rewire
    let inv_cell_indices: HashSet<usize> = inv_removals.iter().map(|&(idx, _, _)| idx).collect();

    for &(_cell_idx, inv_input, inv_output) in &inv_removals {
        if let Some(consumer_list) = consumers.get(&inv_output) {
            for &(ci, pin_idx) in consumer_list {
                // Complement the truth table at this input position
                if let (Some(init), Some(vars)) = (
                    netlist.cells[ci].lut_init,
                    netlist.cells[ci].lut_variables(),
                ) {
                    let new_init = complement_tt_input(init, pin_idx, vars);
                    netlist.cells[ci].lut_init = Some(new_init);
                }
                // Rewire: connect the LUT input directly to the INV's source
                netlist.cells[ci].inputs[pin_idx] = inv_input;
            }
        }
    }

    // Step 4: Remove INV cells (in reverse order to preserve indices)
    let mut indices: Vec<usize> = inv_cell_indices.into_iter().collect();
    indices.sort_unstable();
    for &idx in indices.iter().rev() {
        netlist.cells.remove(idx);
    }
    netlist.rebuild_net_connectivity();

    removed
}

/// Consumer-map pin numbers for a cell's clock and reset inputs.
const CLOCK_PIN: usize = usize::MAX;
const RESET_PIN: usize = usize::MAX - 1;

/// Post-processing pass: push INV cells backward into producing LUT truth tables.
///
/// Complements `absorb_inverters_into_luts` which absorbs INV→LUT (forward).
/// This pass handles INV cells that feed non-LUT consumers (DFFs, outputs) by
/// flipping the producing LUT's INIT value instead, eliminating the INV cell.
///
/// Only safe when ALL consumers of the producing LUT's output go through INV cells
/// (i.e., nobody needs the non-inverted value directly).
pub fn push_inverters_into_producing_luts(netlist: &mut GateNetlist) -> usize {
    // Build maps: net → driver cell, net → consumer cells
    let mut net_driver: HashMap<GateNetId, usize> = HashMap::new();
    let mut net_consumers: HashMap<GateNetId, Vec<(usize, usize)>> = HashMap::new(); // net → [(cell_idx, pin_idx)]

    for (cell_idx, cell) in netlist.cells.iter().enumerate() {
        for &out_net in &cell.outputs {
            net_driver.insert(out_net, cell_idx);
        }
        for (pin_idx, &in_net) in cell.inputs.iter().enumerate() {
            net_consumers
                .entry(in_net)
                .or_default()
                .push((cell_idx, pin_idx));
        }
        if let Some(clk) = cell.clock {
            net_consumers
                .entry(clk)
                .or_default()
                .push((cell_idx, CLOCK_PIN));
        }
        if let Some(rst) = cell.reset {
            net_consumers
                .entry(rst)
                .or_default()
                .push((cell_idx, RESET_PIN));
        }
    }

    // Track output port nets
    let output_nets: HashSet<GateNetId> = netlist.outputs.iter().copied().collect();

    // Find INV cells whose producing LUT can absorb the inversion
    let mut inv_to_remove: Vec<usize> = Vec::new();
    // Track which LUTs to flip: producer_idx → [(inv_idx, inv_output_net, non-INV LUT consumers)]
    type LutFlip = (usize, GateNetId, Vec<(usize, usize)>);
    let mut luts_to_flip: HashMap<usize, Vec<LutFlip>> = HashMap::new();

    for (cell_idx, cell) in netlist.cells.iter().enumerate() {
        let is_inv = cell
            .function
            .as_ref()
            .is_some_and(|f| matches!(f, CellFunction::Inv))
            || (cell.cell_type.contains("INV")
                && cell.inputs.len() == 1
                && cell.outputs.len() == 1);

        if !is_inv || cell.inputs.is_empty() || cell.outputs.is_empty() {
            continue;
        }

        let inv_input_net = cell.inputs[0];
        let inv_output_net = cell.outputs[0];

        // Find the producing cell
        let Some(&producer_idx) = net_driver.get(&inv_input_net) else {
            continue;
        };

        // Producer must be a LUT whose table can be complemented, and not an
        // inverter itself: that one may be removed into its own producer in
        // this same pass, leaving the net this inverter's readers would be
        // moved to without a driver (a double inversion, `!!x`, in front of
        // a register)
        let producer = &netlist.cells[producer_idx];
        let producer_is_inv = producer
            .function
            .as_ref()
            .is_some_and(|f| matches!(f, CellFunction::Inv))
            || (producer.cell_type.contains("INV")
                && producer.inputs.len() == 1
                && producer.outputs.len() == 1);
        if producer.lut_variables().is_none() || producer_is_inv {
            continue;
        }

        // Skip if the producer's output net is a primary output
        if output_nets.contains(&inv_input_net) {
            continue;
        }

        // Classify consumers of the producer's output:
        // - INV cells: will be removed if we flip
        // - LUT cells: can absorb polarity change via truth table complement (free)
        // - Other cells (DFF, output): need the true value, so no flip
        let Some(consumers) = net_consumers.get(&inv_input_net) else {
            continue;
        };

        let mut inv_consumers = Vec::new(); // (cell_idx, inv_output_net)
        let mut lut_consumers = Vec::new(); // (cell_idx, pin_idx) — non-INV LUT consumers
        let mut other_count = 0usize; // non-INV, non-LUT consumers

        for &(ci, pin) in consumers {
            let c = &netlist.cells[ci];
            let is_inv = c
                .function
                .as_ref()
                .is_some_and(|f| matches!(f, CellFunction::Inv))
                || (c.cell_type.contains("INV") && c.inputs.len() == 1 && c.outputs.len() == 1);

            if is_inv {
                inv_consumers.push(ci);
            } else if pin < RESET_PIN && c.lut_variables().is_some() {
                lut_consumers.push((ci, pin));
            } else {
                other_count += 1;
            }
        }

        // Also check if the producer's output is a primary output
        if output_nets.contains(&inv_input_net) {
            other_count += 1;
        }

        // Flip only when every consumer can take the inverted value: the
        // inverters go away and the LUT consumers complement their input. A
        // register, RAM, clock or port reading the true value would see it
        // inverted, and nothing here adds an inverter back for it.
        // The flipped LUT's net takes the name of a port an inverter drove;
        // it can carry only one.
        let port_inverters = inv_consumers
            .iter()
            .filter(|&&ci| {
                netlist.cells[ci]
                    .outputs
                    .first()
                    .is_some_and(|o| output_nets.contains(o))
            })
            .count();
        if !inv_consumers.is_empty() && other_count == 0 && port_inverters <= 1 {
            luts_to_flip.entry(producer_idx).or_default().push((
                cell_idx,
                inv_output_net,
                lut_consumers.clone(),
            ));
        }
    }

    // Apply: flip LUT INITs, remove INV cells, complement LUT consumers' truth tables
    let mut total_removed = 0;
    for (producer_idx, flip_info) in &luts_to_flip {
        let producer_output = netlist.cells[*producer_idx].outputs[0];
        // Flip the LUT's INIT
        let producer = &mut netlist.cells[*producer_idx];
        if let (Some(init), Some(vars)) = (producer.lut_init, producer.lut_variables()) {
            producer.lut_init = Some(!init & crate::gate_netlist::truth_table_mask(vars));
        }

        // Complement non-INV LUT consumers' truth tables at the affected input
        // (they were consuming non-inverted; now the LUT produces inverted)
        let mut complemented_luts: HashSet<(usize, usize)> = HashSet::new();
        for (_, _, lut_consumers) in flip_info {
            for &(ci, pin_idx) in lut_consumers {
                if complemented_luts.insert((ci, pin_idx)) {
                    let consumer = &mut netlist.cells[ci];
                    if let (Some(init), Some(vars)) = (consumer.lut_init, consumer.lut_variables())
                    {
                        consumer.lut_init = Some(complement_tt_input(init, pin_idx, vars));
                    }
                }
            }
        }

        // The flipped LUT drives the port an inverter drove, if any, so the
        // port keeps its net and name; otherwise it keeps its own net.
        let target = flip_info
            .iter()
            .map(|&(_, out, _)| out)
            .find(|out| output_nets.contains(out))
            .unwrap_or(producer_output);
        let rewire = |netlist: &mut GateNetlist, consumers: &[(usize, usize)]| {
            for &(ci, pin_idx) in consumers {
                let cell = &mut netlist.cells[ci];
                match pin_idx {
                    CLOCK_PIN => cell.clock = Some(target),
                    RESET_PIN => cell.reset = Some(target),
                    _ if pin_idx < cell.inputs.len() => cell.inputs[pin_idx] = target,
                    _ => {}
                }
            }
        };
        if target != producer_output {
            netlist.cells[*producer_idx].outputs[0] = target;
            if let Some(consumers) = net_consumers.get(&producer_output) {
                rewire(netlist, consumers);
            }
            if let Some(net) = netlist.nets.get_mut(producer_output.0 as usize) {
                net.driver = None;
            }
            let producer_id = netlist.cells[*producer_idx].id;
            if let Some(net) = netlist.nets.get_mut(target.0 as usize) {
                net.driver = Some(producer_id);
            }
        }

        // Each inverter's readers now read the flipped LUT
        for &(inv_idx, inv_output_net, _) in flip_info {
            if inv_output_net != target {
                if let Some(consumers) = net_consumers.get(&inv_output_net) {
                    rewire(netlist, consumers);
                }
            }
            inv_to_remove.push(inv_idx);
            total_removed += 1;
        }
    }

    // Remove INV cells (reverse order to preserve indices)
    inv_to_remove.sort_unstable();
    inv_to_remove.dedup();
    for &idx in inv_to_remove.iter().rev() {
        netlist.cells.remove(idx);
    }
    netlist.rebuild_net_connectivity();

    total_removed
}

/// Post-mapping LUT merging pass: combine adjacent small LUTs into one.
///
/// When a producer LUT has a single fanout into a consumer LUT, and the
/// combined input count fits in a LUT4 (≤4 unique inputs), compose the truth
/// tables and merge into a single LUT cell. This eliminates under-utilized
/// LUTs (e.g., INV→AND2 → single LUT4, AND2→AND2 → single LUT4).
///
/// Returns the number of LUT cells removed.
pub fn merge_adjacent_luts(netlist: &mut GateNetlist) -> usize {
    let max_lut_inputs = 4usize;
    let mut total_merged = 0;

    // Iterate until no more merges are found (merging can create new opportunities)
    loop {
        // Build net→driver and net→consumer maps
        let mut net_driver: HashMap<GateNetId, usize> = HashMap::new();
        let mut net_consumers: HashMap<GateNetId, Vec<(usize, usize)>> = HashMap::new();

        for (cell_idx, cell) in netlist.cells.iter().enumerate() {
            for &out_net in &cell.outputs {
                net_driver.insert(out_net, cell_idx);
            }
            for (pin_idx, &in_net) in cell.inputs.iter().enumerate() {
                net_consumers
                    .entry(in_net)
                    .or_default()
                    .push((cell_idx, pin_idx));
            }
            if let Some(clk) = cell.clock {
                net_consumers
                    .entry(clk)
                    .or_default()
                    .push((cell_idx, usize::MAX));
            }
        }

        // Track output port nets — can't remove LUTs driving primary outputs
        let output_nets: HashSet<GateNetId> = netlist.outputs.iter().copied().collect();

        // Find merge candidates: producer LUT → consumer LUT (single fanout)
        let mut merges: Vec<(usize, usize, usize)> = Vec::new(); // (producer_idx, consumer_idx, pin_in_consumer)
        let mut consumed_producers: HashSet<usize> = HashSet::new();
        let mut consumed_consumers: HashSet<usize> = HashSet::new();

        for (prod_idx, cell) in netlist.cells.iter().enumerate() {
            // Must be a LUT4 cell (a wider LUT's table does not compose here)
            if cell.lut_init.is_none()
                || cell.outputs.is_empty()
                || cell.inputs.len() > 4
                || cell.is_kept()
            {
                continue;
            }

            let prod_output = cell.outputs[0];

            // Skip if output is a primary output
            if output_nets.contains(&prod_output) {
                continue;
            }

            // Must have exactly one consumer (single fanout)
            let consumers = match net_consumers.get(&prod_output) {
                Some(list) => list,
                None => continue,
            };
            if consumers.len() != 1 {
                continue;
            }

            let (cons_idx, pin_idx) = consumers[0];
            if pin_idx == usize::MAX {
                continue; // Clock pin, not data
            }

            let consumer = &netlist.cells[cons_idx];
            if consumer.lut_init.is_none() || consumer.inputs.len() > 4 || consumer.is_kept() {
                continue; // Consumer must also be a LUT4
            }

            // Count unique combined inputs
            let prod_inputs = &cell.inputs;
            let cons_inputs = &consumer.inputs;

            // Collect unique nets: consumer inputs (except the merged pin) + producer inputs
            let mut combined: Vec<GateNetId> = Vec::new();
            for (i, &net) in cons_inputs.iter().enumerate() {
                if i == pin_idx {
                    continue; // Skip the internal wire
                }
                if !combined.contains(&net) {
                    combined.push(net);
                }
            }
            for &net in prod_inputs {
                if !combined.contains(&net) {
                    combined.push(net);
                }
            }

            if combined.len() <= max_lut_inputs
                && !consumed_producers.contains(&prod_idx)
                && !consumed_consumers.contains(&cons_idx)
                && prod_idx != cons_idx
            {
                merges.push((prod_idx, cons_idx, pin_idx));
                consumed_producers.insert(prod_idx);
                consumed_consumers.insert(cons_idx);
                // Also prevent consumer from being used as a producer in the same round
                consumed_producers.insert(cons_idx);
            }
        }

        if merges.is_empty() {
            break;
        }

        // Apply merges
        let mut cells_to_remove: HashSet<usize> = HashSet::new();

        for &(prod_idx, cons_idx, pin_idx) in &merges {
            let prod_init = netlist.cells[prod_idx].lut_init.unwrap();
            let cons_init = netlist.cells[cons_idx].lut_init.unwrap();
            let prod_inputs = netlist.cells[prod_idx].inputs.clone();
            let cons_inputs = netlist.cells[cons_idx].inputs.clone();

            // Build the combined input list and mapping
            let mut combined_inputs: Vec<GateNetId> = Vec::new();

            // Map: for each original consumer input, what index in combined_inputs?
            let mut cons_input_map: Vec<usize> = Vec::new();
            for (i, &net) in cons_inputs.iter().enumerate() {
                if i == pin_idx {
                    cons_input_map.push(usize::MAX); // placeholder for producer output
                    continue;
                }
                let pos = combined_inputs
                    .iter()
                    .position(|&n| n == net)
                    .unwrap_or_else(|| {
                        combined_inputs.push(net);
                        combined_inputs.len() - 1
                    });
                cons_input_map.push(pos);
            }

            // Map: for each producer input, what index in combined_inputs?
            let mut prod_input_map: Vec<usize> = Vec::new();
            for &net in &prod_inputs {
                let pos = combined_inputs
                    .iter()
                    .position(|&n| n == net)
                    .unwrap_or_else(|| {
                        combined_inputs.push(net);
                        combined_inputs.len() - 1
                    });
                prod_input_map.push(pos);
            }

            let num_combined = combined_inputs.len();
            if num_combined > max_lut_inputs {
                continue; // Safety check (shouldn't happen due to earlier check)
            }

            // Compute composed truth table
            let num_prod_inputs = prod_inputs.len();
            let num_cons_inputs = cons_inputs.len();
            let mut new_tt = 0u64;

            for row in 0..(1u64 << num_combined) {
                // Evaluate producer: extract producer input bits from the combined row
                let mut prod_row = 0usize;
                for (pi, &ci) in prod_input_map.iter().enumerate() {
                    if (row >> ci) & 1 == 1 {
                        prod_row |= 1 << pi;
                    }
                }
                let prod_out = (prod_init >> prod_row) & 1;

                // Evaluate consumer: extract consumer input bits, substituting producer output
                let mut cons_row = 0usize;
                for (ci_pin, &mapped) in cons_input_map.iter().enumerate() {
                    if ci_pin == pin_idx {
                        // This is the pin fed by the producer
                        if prod_out == 1 {
                            cons_row |= 1 << ci_pin;
                        }
                    } else if (row >> mapped) & 1 == 1 {
                        cons_row |= 1 << ci_pin;
                    }
                }
                let cons_out = (cons_init >> cons_row) & 1;

                if cons_out == 1 {
                    new_tt |= 1u64 << row;
                }
            }

            // Expand to LUT4 (pad if fewer than 4 inputs)
            let lut4_init = expand_truth_table_to_lut4(new_tt, num_combined);

            // Pad inputs to 4
            let mut padded = combined_inputs.clone();
            while padded.len() < 4 {
                if padded.is_empty() {
                    // Constant — use any net (won't matter)
                    if let Some(&net) = netlist.inputs.first() {
                        padded.push(net);
                    } else {
                        break;
                    }
                } else {
                    padded.push(padded[0]);
                }
            }

            // Update consumer cell in-place with merged LUT
            netlist.cells[cons_idx].inputs = padded;
            netlist.cells[cons_idx].lut_init = Some(lut4_init);

            // Mark producer for removal
            cells_to_remove.insert(prod_idx);
        }

        // Remove merged producer cells (reverse order to preserve indices)
        let mut indices: Vec<usize> = cells_to_remove.into_iter().collect();
        indices.sort_unstable();
        for &idx in indices.iter().rev() {
            netlist.cells.remove(idx);
        }
        netlist.rebuild_net_connectivity();

        total_merged += merges.len();
    }

    total_merged
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::gate_netlist::{Cell, CellId, GateNet, GateNetId, GateNetlist};
    use crate::get_stdlib_library;
    use crate::synth::AigBuilder;

    fn create_simple_netlist() -> GateNetlist {
        let mut netlist = GateNetlist::new("test".to_string(), "generic_asic".to_string());

        let a = netlist.add_input("a".to_string());
        let b = netlist.add_input("b".to_string());
        let and_out = netlist.add_net(GateNet::new(GateNetId(0), "and_out".to_string()));
        let y = netlist.add_output("y".to_string());

        let and_cell = Cell::new_comb(
            CellId(0),
            "AND2_X1".to_string(),
            "generic_asic".to_string(),
            0.1,
            "top.and".to_string(),
            vec![a, b],
            vec![and_out],
        );
        netlist.add_cell(and_cell);

        let buf_cell = Cell::new_comb(
            CellId(0),
            "BUF_X1".to_string(),
            "generic_asic".to_string(),
            0.05,
            "top.buf".to_string(),
            vec![and_out],
            vec![y],
        );
        netlist.add_cell(buf_cell);

        netlist
    }

    /// A LUT over `inputs` driving `out`, an inverter on `out`, and a register
    /// on the inverter's output; with `direct`, a second register reads `out`.
    fn lut_inverter_register(inputs: usize, init: u64, direct: bool) -> GateNetlist {
        let mut n = GateNetlist::new("t".to_string(), "nexus".to_string());
        let clk = n.add_input("clk".to_string());
        let ins: Vec<GateNetId> = (0..inputs).map(|i| n.add_input(format!("i{i}"))).collect();
        let out = n.add_net(GateNet::new(GateNetId(0), "out".to_string()));
        let inv = n.add_net(GateNet::new(GateNetId(0), "inv".to_string()));
        let q = n.add_output("q".to_string());
        let mut lut = Cell::new_lut(
            CellId(0),
            "LUT".to_string(),
            "nexus".to_string(),
            0.0,
            "lut".to_string(),
            ins,
            vec![out],
            init,
        );
        lut.function = Some(if inputs > 4 {
            CellFunction::Lut5
        } else {
            CellFunction::Lut4
        });
        n.add_cell(lut);
        let mut not = Cell::new_comb(
            CellId(0),
            "OXIDE_COMB_INV".to_string(),
            "nexus".to_string(),
            0.0,
            "inv".to_string(),
            vec![out],
            vec![inv],
        );
        not.function = Some(CellFunction::Inv);
        n.add_cell(not);
        let register = |n: &mut GateNetlist, d: GateNetId, q: GateNetId, name: &str| {
            let mut ff = Cell::new_comb(
                CellId(0),
                "OXIDE_FF".to_string(),
                "nexus".to_string(),
                0.0,
                name.to_string(),
                vec![d],
                vec![q],
            );
            ff.clock = Some(clk);
            n.add_cell(ff);
        };
        register(&mut n, inv, q, "ff");
        if direct {
            let q2 = n.add_output("q2".to_string());
            register(&mut n, out, q2, "ff_direct");
        }
        n
    }

    #[test]
    fn inverter_folds_into_the_wide_lut_that_drives_it() {
        let mut n = lut_inverter_register(5, 0x6996_9669, false);
        assert_eq!(push_inverters_into_producing_luts(&mut n), 1);
        assert!(n
            .cells
            .iter()
            .all(|c| c.function != Some(CellFunction::Inv)));
        let lut = n.cells.iter().find(|c| c.path == "lut").unwrap();
        assert_eq!(lut.lut_init, Some(0x9669_6996));
        let ff = n.cells.iter().find(|c| c.path == "ff").unwrap();
        assert_eq!(ff.inputs[0], lut.outputs[0]);
    }

    #[test]
    fn folded_inverter_leaves_the_port_on_its_own_net() {
        let mut n = GateNetlist::new("t".to_string(), "ice40".to_string());
        let a = n.add_input("a".to_string());
        let b = n.add_input("b".to_string());
        let out = n.add_net(GateNet::new(GateNetId(0), "out".to_string()));
        let y = n.add_output("y".to_string());
        n.add_cell(Cell::new_lut(
            CellId(0),
            "SB_LUT4".to_string(),
            "ice40".to_string(),
            0.0,
            "lut".to_string(),
            vec![a, b],
            vec![out],
            0x8888,
        ));
        let mut not = Cell::new_comb(
            CellId(0),
            "SB_LUT4_INV".to_string(),
            "ice40".to_string(),
            0.0,
            "inv".to_string(),
            vec![out],
            vec![y],
        );
        not.function = Some(CellFunction::Inv);
        n.add_cell(not);

        assert_eq!(push_inverters_into_producing_luts(&mut n), 1);
        assert_eq!(n.cells.len(), 1);
        assert_eq!(n.cells[0].outputs, vec![y]);
        assert_eq!(n.cells[0].lut_init, Some(0x7777));
        assert_eq!(n.outputs, vec![y]);
        assert_eq!(n.nets[y.0 as usize].name, "y");
    }

    /// `!!x` in front of a register, the inverters LUTs: the first folds
    /// into the LUT that drives it, and the second stays, so the register
    /// still has a driven input (it used to fold into the first and leave
    /// the register reading a net nothing drove)
    #[test]
    fn double_inversion_before_a_register_keeps_its_driver() {
        let mut n = GateNetlist::new("t".to_string(), "ice40".to_string());
        let clk = n.add_input("clk".to_string());
        let a = n.add_input("a".to_string());
        let b = n.add_input("b".to_string());
        let q = n.add_output("q".to_string());
        let out = n.add_net(GateNet::new(GateNetId(0), "out".to_string()));
        let once = n.add_net(GateNet::new(GateNetId(0), "once".to_string()));
        let twice = n.add_net(GateNet::new(GateNetId(0), "twice".to_string()));
        n.add_cell(Cell::new_lut(
            CellId(0),
            "SB_LUT4".to_string(),
            "ice40".to_string(),
            0.0,
            "lut".to_string(),
            vec![a, b],
            vec![out],
            0x8888,
        ));
        for (name, from, to) in [("inv1", out, once), ("inv2", once, twice)] {
            let mut not = Cell::new_lut(
                CellId(0),
                "SB_LUT4".to_string(),
                "ice40".to_string(),
                0.0,
                name.to_string(),
                vec![from],
                vec![to],
                0x5555,
            );
            not.function = Some(CellFunction::Inv);
            n.add_cell(not);
        }
        let mut ff = Cell::new_comb(
            CellId(0),
            "SB_DFF".to_string(),
            "ice40".to_string(),
            0.0,
            "ff".to_string(),
            vec![twice],
            vec![q],
        );
        ff.clock = Some(clk);
        n.add_cell(ff);

        push_inverters_into_producing_luts(&mut n);
        n.rebuild_net_connectivity();
        assert!(n.undriven_nets_with_fanout().is_empty());
        // The register still reads `a & b`: the LUT and whatever inverters
        // are left between it and the register
        let mut net = n.cells.iter().find(|c| c.path == "ff").unwrap().inputs[0];
        let mut inversions = 0;
        loop {
            let driver = n.cells.iter().find(|c| c.outputs.contains(&net)).unwrap();
            if driver.path == "lut" {
                let flipped = driver.lut_init == Some(0x7777);
                assert_eq!((inversions + usize::from(flipped)) % 2, 0);
                break;
            }
            assert_eq!(driver.function, Some(CellFunction::Inv));
            inversions += 1;
            net = driver.inputs[0];
        }
    }

    #[test]
    fn inverter_stays_when_a_register_reads_the_true_value() {
        let mut n = lut_inverter_register(4, 0x8000, true);
        assert_eq!(push_inverters_into_producing_luts(&mut n), 0);
        let lut = n.cells.iter().find(|c| c.path == "lut").unwrap();
        assert_eq!(lut.lut_init, Some(0x8000));
    }

    #[test]
    fn test_round_trip_simple() {
        let library = get_stdlib_library("generic_asic").expect("Failed to load library");
        let netlist = create_simple_netlist();

        // Build AIG
        let builder = AigBuilder::new(&netlist);
        let aig = builder.build();

        assert_eq!(aig.input_count(), 2);
        assert_eq!(aig.output_count(), 1);

        // Write back to netlist
        let result = write_aig_to_gates(&aig, &library);

        // Should have same I/O
        assert_eq!(result.inputs.len(), 2);
        assert_eq!(result.outputs.len(), 1);
    }

    #[test]
    fn test_inversion_handling() {
        let library = get_stdlib_library("generic_asic").expect("Failed to load library");
        let mut netlist = GateNetlist::new("test".to_string(), "generic_asic".to_string());

        let a = netlist.add_input("a".to_string());
        let y = netlist.add_output("y".to_string());

        // Create inverter
        let inv_cell = Cell::new_comb(
            CellId(0),
            "INV_X1".to_string(),
            "generic_asic".to_string(),
            0.05,
            "top.inv".to_string(),
            vec![a],
            vec![y],
        );
        netlist.add_cell(inv_cell);

        // Build AIG
        let builder = AigBuilder::new(&netlist);
        let aig = builder.build();

        // Output should be inverted input
        let (_, out_lit) = &aig.outputs()[0];
        assert!(out_lit.inverted);

        // Write back
        let result = write_aig_to_gates(&aig, &library);

        assert_eq!(result.inputs.len(), 1);
        assert_eq!(result.outputs.len(), 1);
    }
}
