//! AIG Builder - Converts GateNetlist to AIG
//!
//! This module handles the conversion from gate-level netlist (with library cells
//! like NAND2, XOR2, DFF, etc.) to the AIG (And-Inverter Graph) representation.

use crate::gate_netlist::{Cell, CellId, GateNet, GateNetId, GateNetlist};
use indexmap::IndexMap;
use std::collections::HashSet;

/// Set to true to enable verbose AIG builder debug output
use crate::tech_library::CellFunction;

use super::aig::{Aig, AigLit, AigNode, AigNodeId, AigSafetyInfo, BarrierType};

/// Builder for converting GateNetlist to AIG
pub struct AigBuilder<'a> {
    /// Source gate netlist
    netlist: &'a GateNetlist,

    /// The AIG being built
    aig: Aig,

    /// Mapping from GateNetId to AigLit
    net_map: Vec<Option<AigLit>>,

    /// Clock input node IDs
    clock_nodes: Vec<AigNodeId>,

    /// Reset input node IDs
    reset_nodes: Vec<AigNodeId>,
}

impl<'a> AigBuilder<'a> {
    /// Create a new builder from a gate netlist
    pub fn new(netlist: &'a GateNetlist) -> Self {
        Self {
            netlist,
            aig: Aig::new(netlist.name.clone()),
            net_map: vec![None; netlist.nets.len()],
            clock_nodes: Vec::new(),
            reset_nodes: Vec::new(),
        }
    }

    /// Build the AIG from the gate netlist
    pub fn build(mut self) -> Aig {
        // Phase 1: Create input nodes for primary inputs
        self.build_inputs();

        // Phase 2: Pre-create latch nodes for sequential feedback
        // This handles cycles where combinational cells depend on latch outputs
        self.pre_create_latches();

        // Phase 3: Process cells in topological order
        self.process_cells();

        // Phase 3b: a clock or reset driven by logic had no node when its
        // latch was pre-created; connect them now that every net has one
        self.connect_sequential_controls();

        // Phase 4: Create outputs
        self.build_outputs();

        self.aig
    }

    /// Set the clock and reset of every pre-created latch from the nets
    /// of its cell, keeping the reset's polarity.
    fn connect_sequential_controls(&mut self) {
        for cell in &self.netlist.cells {
            if cell.clock.is_none() {
                continue;
            }
            let Some(q) = cell
                .outputs
                .first()
                .and_then(|n| self.net_map[n.0 as usize])
            else {
                continue;
            };
            if !matches!(
                self.aig.get_node(q.node),
                Some(AigNode::Latch { .. } | AigNode::Barrier { .. })
            ) {
                continue;
            }
            let clock = cell
                .clock
                .and_then(|c| self.net_map[c.0 as usize])
                .map(|l| l.node);
            let reset = cell.reset.and_then(|r| self.net_map[r.0 as usize]);
            self.aig.set_sequential_controls(q.node, clock, reset);
        }
    }

    /// Pre-create latch nodes for all DFF cells to handle feedback loops
    /// This ensures latch output nets are mapped before combinational cells try to read them
    fn pre_create_latches(&mut self) {
        for cell in &self.netlist.cells {
            // Use cell.function (set by tech mapper) for reliable detection,
            // with name-based fallback for cells without a function field
            let is_dff = match &cell.function {
                Some(
                    CellFunction::Dff
                    | CellFunction::DffR
                    | CellFunction::DffE
                    | CellFunction::DffRE
                    | CellFunction::Latch,
                ) => true,
                _ => {
                    // Fallback: check cell type name segments for cells without function field.
                    // Use .any() so vendor-prefixed names like "SB_DFF" match on the "DFF" segment.
                    let cell_type = cell.cell_type.to_uppercase();
                    cell_type.split('_').any(|seg| {
                        matches!(
                            seg,
                            "DFF" | "DFFR" | "DFFE" | "DFFRE" | "DFFRQ" | "DFFQ" | "LATCH"
                        )
                    })
                }
            };

            if is_dff {
                // Pre-create latch node with placeholder input
                // The real input will be connected when the cell is processed
                let clock_lit = cell.clock.and_then(|c| self.net_map[c.0 as usize]);
                let clock = clock_lit.map(|l| l.node);
                let reset = cell.reset.and_then(|r| self.net_map[r.0 as usize]);

                // A flip-flop that powers up high keeps doing so through
                // re-synthesis.
                let init = (cell
                    .parameters
                    .get(crate::gate_netlist::FF_INIT_PARAM)
                    .map(String::as_str)
                    == Some("1"))
                .then_some(true);
                // Create latch with false_lit as placeholder - will be updated later
                let latch_id = self.aig.add_latch(AigLit::false_lit(), init, clock, reset);
                // A falling-edge flip-flop (or one on an inverted clock net)
                if crate::gate_netlist::ff_clock_falling(cell)
                    != clock_lit.is_some_and(|l| l.inverted)
                {
                    self.aig.mark_latch_clock_falling(latch_id);
                }
                self.aig
                    .set_latch_timing(latch_id, crate::gate_netlist::ff_timing_exception(cell));
                if let Some(&q) = cell.outputs.first() {
                    let name = self.netlist.nets[q.0 as usize].name.clone();
                    self.aig.set_latch_name(latch_id, name);
                }
                let latch_lit = AigLit::new(latch_id);

                // Map all output nets to this latch
                for &output_net in &cell.outputs {
                    self.net_map[output_net.0 as usize] = Some(latch_lit);
                    self.aig.register_net(output_net, latch_lit);
                }
            }
        }
    }

    /// Create AIG inputs for primary inputs
    fn build_inputs(&mut self) {
        for &net_id in &self.netlist.inputs {
            let net = &self.netlist.nets[net_id.0 as usize];

            // Create AIG input node
            let aig_id = self.aig.add_input(net.name.clone(), Some(net_id));

            let lit = AigLit::new(aig_id);
            self.net_map[net_id.0 as usize] = Some(lit);
            self.aig.register_net(net_id, lit);

            // Track clock and reset inputs (both in builder and in AIG)
            if net.is_clock {
                self.clock_nodes.push(aig_id);
                self.aig.clock_inputs.insert(aig_id);
            }
            if net.is_reset {
                self.reset_nodes.push(aig_id);
                self.aig.reset_inputs.insert(aig_id);
            }
        }
    }

    /// Process all cells and convert to AIG nodes
    fn process_cells(&mut self) {
        // Build a lookup map from CellId to Cell reference
        // since CellIds may not be contiguous indices
        let cells_by_id: IndexMap<CellId, &Cell> =
            self.netlist.cells.iter().map(|c| (c.id, c)).collect();

        // Topological sort cells by dependency
        let cell_order = self.topological_order();

        for cell_id in cell_order {
            if let Some(cell) = cells_by_id.get(&cell_id) {
                self.process_cell(cell);
            }
        }
    }

    /// Get cells in topological order
    fn topological_order(&self) -> Vec<CellId> {
        use std::collections::{HashSet, VecDeque};

        let mut result = Vec::with_capacity(self.netlist.cells.len());
        let mut ready: VecDeque<CellId> = VecDeque::new();
        let mut processed: HashSet<CellId> = HashSet::new();

        // Build dependency map: cell -> cells it depends on
        // Use HashMap since CellIds may not be contiguous
        let mut deps: IndexMap<CellId, HashSet<CellId>> = IndexMap::new();

        for cell in &self.netlist.cells {
            let cell_deps = deps.entry(cell.id).or_default();
            for &input_net in &cell.inputs {
                if (input_net.0 as usize) < self.netlist.nets.len() {
                    let net = &self.netlist.nets[input_net.0 as usize];
                    if let Some(driver_id) = net.driver {
                        cell_deps.insert(driver_id);
                    }
                }
            }
        }

        // Find cells with no dependencies (or only primary inputs)
        for cell in &self.netlist.cells {
            if deps.get(&cell.id).map(|d| d.is_empty()).unwrap_or(true) {
                ready.push_back(cell.id);
            }
        }

        // Process in topological order
        while let Some(cell_id) = ready.pop_front() {
            if processed.contains(&cell_id) {
                continue;
            }

            result.push(cell_id);
            processed.insert(cell_id);

            // Find cells that depend on this one and may now be ready
            for cell in &self.netlist.cells {
                if !processed.contains(&cell.id) {
                    if let Some(cell_deps) = deps.get_mut(&cell.id) {
                        cell_deps.remove(&cell_id);
                        if cell_deps.is_empty() || cell_deps.iter().all(|d| processed.contains(d)) {
                            ready.push_back(cell.id);
                        }
                    }
                }
            }
        }

        // Handle any remaining cells (cycles - shouldn't happen in valid netlists)
        for cell in &self.netlist.cells {
            if !processed.contains(&cell.id) {
                result.push(cell.id);
            }
        }

        result
    }

    /// AIG literal for a LUT with truth table `init` over `inputs` (input 0 is
    /// the least significant index bit), by Shannon expansion on the top input.
    fn lut_lit(&mut self, init: u64, inputs: &[AigLit]) -> AigLit {
        let n = inputs.len();
        let mask = if n >= 6 {
            u64::MAX
        } else {
            (1u64 << (1 << n)) - 1
        };
        let init = init & mask;
        if init == 0 {
            return AigLit::false_lit();
        }
        if init == mask {
            return AigLit::true_lit();
        }
        let half = 1usize << (n - 1);
        let low = init & ((1u64 << half) - 1);
        let high = init >> half;
        let f0 = self.lut_lit(low, &inputs[..n - 1]);
        let f1 = self.lut_lit(high, &inputs[..n - 1]);
        if f0 == f1 {
            return f0;
        }
        self.aig.add_mux(inputs[n - 1], f1, f0)
    }

    /// Process a single cell
    fn process_cell(&mut self, cell: &Cell) {
        // Get input literals
        let inputs: Vec<AigLit> = cell
            .inputs
            .iter()
            .map(|&net_id| self.get_or_create_net_lit(net_id))
            .collect();

        // Use cell's function field if available, otherwise parse from cell type name.
        // Name-based fallback is kept for external netlist compatibility.
        let function = cell.function.clone().unwrap_or_else(|| {
            let parsed = self.parse_cell_function(&cell.cell_type);
            if !matches!(parsed, CellFunction::Custom(_)) {
                eprintln!(
                    "warning: cell '{}' type '{}' has no function field; inferred {:?} from name",
                    cell.path, cell.cell_type, parsed
                );
            }
            parsed
        });

        // Build AIG for this cell
        let safety =
            AigSafetyInfo::from_cell(cell.id, cell.fit, cell.safety_classification.clone());

        let output_lit = match function {
            // Inverter
            CellFunction::Inv => {
                let a = inputs.first().copied().unwrap_or(AigLit::false_lit());
                a.invert()
            }

            // Buffer
            CellFunction::Buf => inputs.first().copied().unwrap_or(AigLit::false_lit()),

            // Tie cells (constant outputs)
            CellFunction::TieHigh => AigLit::true_lit(),
            CellFunction::TieLow => AigLit::false_lit(),

            // AND gates
            CellFunction::And2 => {
                let a = inputs.first().copied().unwrap_or(AigLit::false_lit());
                let b = inputs.get(1).copied().unwrap_or(AigLit::false_lit());
                self.aig.add_and_with_safety(a, b, safety.clone())
            }
            CellFunction::And3 => {
                let a = inputs.first().copied().unwrap_or(AigLit::false_lit());
                let b = inputs.get(1).copied().unwrap_or(AigLit::false_lit());
                let c = inputs.get(2).copied().unwrap_or(AigLit::false_lit());
                let ab = self.aig.add_and(a, b);
                self.aig.add_and_with_safety(ab, c, safety.clone())
            }
            CellFunction::And4 => {
                let a = inputs.first().copied().unwrap_or(AigLit::false_lit());
                let b = inputs.get(1).copied().unwrap_or(AigLit::false_lit());
                let c = inputs.get(2).copied().unwrap_or(AigLit::false_lit());
                let d = inputs.get(3).copied().unwrap_or(AigLit::false_lit());
                let ab = self.aig.add_and(a, b);
                let cd = self.aig.add_and(c, d);
                self.aig.add_and_with_safety(ab, cd, safety.clone())
            }

            // NAND gates
            CellFunction::Nand2 => {
                let a = inputs.first().copied().unwrap_or(AigLit::false_lit());
                let b = inputs.get(1).copied().unwrap_or(AigLit::false_lit());
                self.aig.add_and_with_safety(a, b, safety.clone()).invert()
            }
            CellFunction::Nand3 => {
                let a = inputs.first().copied().unwrap_or(AigLit::false_lit());
                let b = inputs.get(1).copied().unwrap_or(AigLit::false_lit());
                let c = inputs.get(2).copied().unwrap_or(AigLit::false_lit());
                let ab = self.aig.add_and(a, b);
                self.aig.add_and_with_safety(ab, c, safety.clone()).invert()
            }
            CellFunction::Nand4 => {
                let a = inputs.first().copied().unwrap_or(AigLit::false_lit());
                let b = inputs.get(1).copied().unwrap_or(AigLit::false_lit());
                let c = inputs.get(2).copied().unwrap_or(AigLit::false_lit());
                let d = inputs.get(3).copied().unwrap_or(AigLit::false_lit());
                let ab = self.aig.add_and(a, b);
                let cd = self.aig.add_and(c, d);
                self.aig
                    .add_and_with_safety(ab, cd, safety.clone())
                    .invert()
            }

            // OR gates: a | b = !(!a & !b)
            CellFunction::Or2 => {
                let a = inputs.first().copied().unwrap_or(AigLit::false_lit());
                let b = inputs.get(1).copied().unwrap_or(AigLit::false_lit());
                // OR is NAND of inverted inputs - assign safety to the AND node
                let nand = self
                    .aig
                    .add_and_with_safety(a.invert(), b.invert(), safety.clone());
                nand.invert()
            }
            CellFunction::Or3 => {
                let a = inputs.first().copied().unwrap_or(AigLit::false_lit());
                let b = inputs.get(1).copied().unwrap_or(AigLit::false_lit());
                let c = inputs.get(2).copied().unwrap_or(AigLit::false_lit());
                let ab = self.aig.add_or(a, b);
                let nand = self
                    .aig
                    .add_and_with_safety(ab.invert(), c.invert(), safety.clone());
                nand.invert()
            }
            CellFunction::Or4 => {
                let a = inputs.first().copied().unwrap_or(AigLit::false_lit());
                let b = inputs.get(1).copied().unwrap_or(AigLit::false_lit());
                let c = inputs.get(2).copied().unwrap_or(AigLit::false_lit());
                let d = inputs.get(3).copied().unwrap_or(AigLit::false_lit());
                let ab = self.aig.add_or(a, b);
                let cd = self.aig.add_or(c, d);
                let nand = self
                    .aig
                    .add_and_with_safety(ab.invert(), cd.invert(), safety.clone());
                nand.invert()
            }

            // NOR gates: !(a | b) = !a & !b
            CellFunction::Nor2 => {
                let a = inputs.first().copied().unwrap_or(AigLit::false_lit());
                let b = inputs.get(1).copied().unwrap_or(AigLit::false_lit());
                self.aig
                    .add_and_with_safety(a.invert(), b.invert(), safety.clone())
            }

            // ANDNOT: a & ~b
            CellFunction::AndNot => {
                let a = inputs.first().copied().unwrap_or(AigLit::false_lit());
                let b = inputs.get(1).copied().unwrap_or(AigLit::false_lit());
                self.aig.add_and_with_safety(a, b.invert(), safety.clone())
            }

            // ORNOT: a | ~b = ~(~a & b)
            CellFunction::OrNot => {
                let a = inputs.first().copied().unwrap_or(AigLit::false_lit());
                let b = inputs.get(1).copied().unwrap_or(AigLit::false_lit());
                self.aig
                    .add_and_with_safety(a.invert(), b, safety.clone())
                    .invert()
            }

            CellFunction::Nor3 => {
                let a = inputs.first().copied().unwrap_or(AigLit::false_lit());
                let b = inputs.get(1).copied().unwrap_or(AigLit::false_lit());
                let c = inputs.get(2).copied().unwrap_or(AigLit::false_lit());
                let ab = self.aig.add_and(a.invert(), b.invert());
                self.aig.add_and_with_safety(ab, c.invert(), safety.clone())
            }
            CellFunction::Nor4 => {
                let a = inputs.first().copied().unwrap_or(AigLit::false_lit());
                let b = inputs.get(1).copied().unwrap_or(AigLit::false_lit());
                let c = inputs.get(2).copied().unwrap_or(AigLit::false_lit());
                let d = inputs.get(3).copied().unwrap_or(AigLit::false_lit());
                let ab = self.aig.add_and(a.invert(), b.invert());
                let cd = self.aig.add_and(c.invert(), d.invert());
                self.aig.add_and_with_safety(ab, cd, safety.clone())
            }

            // XOR gate: a ^ b = (a & !b) | (!a & b)
            CellFunction::Xor2 => {
                let a = inputs.first().copied().unwrap_or(AigLit::false_lit());
                let b = inputs.get(1).copied().unwrap_or(AigLit::false_lit());
                self.aig.add_xor(a, b)
            }

            // XNOR gate: !(a ^ b) = (a & b) | (!a & !b)
            CellFunction::Xnor2 => {
                let a = inputs.first().copied().unwrap_or(AigLit::false_lit());
                let b = inputs.get(1).copied().unwrap_or(AigLit::false_lit());
                self.aig.add_xor(a, b).invert()
            }

            // AOI21: !((a & b) | c)
            CellFunction::Aoi21 => {
                let a = inputs.first().copied().unwrap_or(AigLit::false_lit());
                let b = inputs.get(1).copied().unwrap_or(AigLit::false_lit());
                let c = inputs.get(2).copied().unwrap_or(AigLit::false_lit());
                let ab = self.aig.add_and(a, b);
                self.aig.add_or(ab, c).invert()
            }

            // AOI22: !((a & b) | (c & d))
            CellFunction::Aoi22 => {
                let a = inputs.first().copied().unwrap_or(AigLit::false_lit());
                let b = inputs.get(1).copied().unwrap_or(AigLit::false_lit());
                let c = inputs.get(2).copied().unwrap_or(AigLit::false_lit());
                let d = inputs.get(3).copied().unwrap_or(AigLit::false_lit());
                let ab = self.aig.add_and(a, b);
                let cd = self.aig.add_and(c, d);
                self.aig.add_or(ab, cd).invert()
            }

            // OAI21: !((a | b) & c)
            CellFunction::Oai21 => {
                let a = inputs.first().copied().unwrap_or(AigLit::false_lit());
                let b = inputs.get(1).copied().unwrap_or(AigLit::false_lit());
                let c = inputs.get(2).copied().unwrap_or(AigLit::false_lit());
                let ab = self.aig.add_or(a, b);
                self.aig.add_and(ab, c).invert()
            }

            // OAI22: !((a | b) & (c | d))
            CellFunction::Oai22 => {
                let a = inputs.first().copied().unwrap_or(AigLit::false_lit());
                let b = inputs.get(1).copied().unwrap_or(AigLit::false_lit());
                let c = inputs.get(2).copied().unwrap_or(AigLit::false_lit());
                let d = inputs.get(3).copied().unwrap_or(AigLit::false_lit());
                let ab = self.aig.add_or(a, b);
                let cd = self.aig.add_or(c, d);
                self.aig.add_and(ab, cd).invert()
            }

            // MUX2: sel ? d1 : d0
            CellFunction::Mux2 => {
                // Inputs are typically: sel, d0, d1
                let sel = inputs.first().copied().unwrap_or(AigLit::false_lit());
                let d0 = inputs.get(1).copied().unwrap_or(AigLit::false_lit());
                let d1 = inputs.get(2).copied().unwrap_or(AigLit::false_lit());
                self.aig.add_mux(sel, d1, d0)
            }

            // A truth table: Shannon expansion, last input first
            CellFunction::Table {
                inputs: count,
                table,
            } => {
                let mut pins = inputs.clone();
                pins.resize(count as usize, AigLit::false_lit());
                self.table_lit(table, &pins)
            }

            // Carry cell: CO = majority(I0, I1, CI) = (I0 & I1) | (I0 & CI) | (I1 & CI)
            CellFunction::Carry => {
                let i0 = inputs.first().copied().unwrap_or(AigLit::false_lit());
                let i1 = inputs.get(1).copied().unwrap_or(AigLit::false_lit());
                let ci = inputs.get(2).copied().unwrap_or(AigLit::false_lit());
                let i0_and_i1 = self.aig.add_and(i0, i1);
                let i0_and_ci = self.aig.add_and(i0, ci);
                let i1_and_ci = self.aig.add_and(i1, ci);
                let ab_or_ac = self.aig.add_or(i0_and_i1, i0_and_ci);
                self.aig.add_or(ab_or_ac, i1_and_ci)
            }

            // Lattice CCU2: two LUT4 propagate / LUT3 generate halves on a carry chain
            CellFunction::Ccu2 => {
                let Some((init0, init1)) = crate::carry_chain::ccu2_inits(cell) else {
                    panic!("CCU2 cell '{}' has no INIT0/INIT1 parameters", cell.path);
                };
                let pin = |i: usize| inputs.get(i).copied().unwrap_or(AigLit::false_lit());
                let mut carry = pin(8);
                let mut outs = Vec::with_capacity(3);
                for (half, init) in [(0usize, init0), (1usize, init1)] {
                    let base = half * 4;
                    let p = self.lut_lit(
                        init as u64,
                        &[pin(base), pin(base + 1), pin(base + 2), pin(base + 3)],
                    );
                    let g = self.lut_lit(
                        (init & 0xFF) as u64,
                        &[pin(base), pin(base + 1), pin(base + 2)],
                    );
                    outs.push(self.aig.add_xor(p, carry));
                    carry = self.aig.add_mux(p, carry, g);
                }
                outs.push(carry);
                for (&net, &lit) in cell.outputs.iter().zip(outs.iter()) {
                    self.net_map[net.0 as usize] = Some(lit);
                    self.aig.register_net(net, lit);
                }
                return;
            }

            // HalfAdder: Sum = A ⊕ B, Cout = A & B (single output = Sum for AIG)
            CellFunction::HalfAdder => {
                let a = inputs.first().copied().unwrap_or(AigLit::false_lit());
                let b = inputs.get(1).copied().unwrap_or(AigLit::false_lit());
                // HalfAdder has 2 outputs: [Sum, Cout] — handle multi-output below
                let sum = self.aig.add_xor(a, b);
                let cout = self.aig.add_and(a, b);
                // Map outputs individually
                if cell.outputs.len() >= 2 {
                    self.net_map[cell.outputs[0].0 as usize] = Some(sum);
                    self.aig.register_net(cell.outputs[0], sum);
                    self.net_map[cell.outputs[1].0 as usize] = Some(cout);
                    self.aig.register_net(cell.outputs[1], cout);
                    return; // Skip default output mapping
                }
                sum // Fallback: single output
            }

            // FullAdder: Sum = A ⊕ B ⊕ Cin, Cout = majority(A,B,Cin)
            CellFunction::FullAdder => {
                let a = inputs.first().copied().unwrap_or(AigLit::false_lit());
                let b = inputs.get(1).copied().unwrap_or(AigLit::false_lit());
                let cin = inputs.get(2).copied().unwrap_or(AigLit::false_lit());
                let a_xor_b = self.aig.add_xor(a, b);
                let sum = self.aig.add_xor(a_xor_b, cin);
                let ab = self.aig.add_and(a, b);
                let axb_cin = self.aig.add_and(a_xor_b, cin);
                let cout = self.aig.add_or(ab, axb_cin);
                // Map outputs individually: [Sum, Cout]
                if cell.outputs.len() >= 2 {
                    self.net_map[cell.outputs[0].0 as usize] = Some(sum);
                    self.aig.register_net(cell.outputs[0], sum);
                    self.net_map[cell.outputs[1].0 as usize] = Some(cout);
                    self.aig.register_net(cell.outputs[1], cout);
                    return; // Skip default output mapping
                }
                sum // Fallback: single output
            }

            // Sequential elements
            // Note: Latches are pre-created in pre_create_latches() to handle feedback loops
            // Here we just update their data input with the computed value
            CellFunction::Dff | CellFunction::DffR | CellFunction::DffE | CellFunction::DffRE => {
                let d = inputs.first().copied().unwrap_or(AigLit::false_lit());

                // Find the pre-created latch for this cell's output
                if let Some(&output_net) = cell.outputs.first() {
                    if let Some(existing_lit) = self.net_map[output_net.0 as usize] {
                        // Update the latch with the real data input
                        self.aig.update_latch_data(existing_lit.node, d);
                        return; // Already mapped, don't create new one
                    }
                }

                // Fallback: create new latch if not pre-created
                let clock_lit = cell.clock.and_then(|c| self.net_map[c.0 as usize]);
                let clock = clock_lit.map(|l| l.node);
                let reset = cell.reset.and_then(|r| self.net_map[r.0 as usize]);

                let latch_id =
                    self.aig
                        .add_latch_with_safety(d, None, clock, reset, safety.clone());
                if crate::gate_netlist::ff_clock_falling(cell)
                    != clock_lit.is_some_and(|l| l.inverted)
                {
                    self.aig.mark_latch_clock_falling(latch_id);
                }
                self.aig
                    .set_latch_timing(latch_id, crate::gate_netlist::ff_timing_exception(cell));
                if let Some(&q) = cell.outputs.first() {
                    let name = self.netlist.nets[q.0 as usize].name.clone();
                    self.aig.set_latch_name(latch_id, name);
                }
                AigLit::new(latch_id)
            }

            CellFunction::Latch => {
                let d = inputs.first().copied().unwrap_or(AigLit::false_lit());

                // Find the pre-created latch for this cell's output
                if let Some(&output_net) = cell.outputs.first() {
                    if let Some(existing_lit) = self.net_map[output_net.0 as usize] {
                        // Update the latch with the real data input
                        self.aig.update_latch_data(existing_lit.node, d);
                        return; // Already mapped, don't create new one
                    }
                }

                // Fallback: create new latch if not pre-created
                let clock = cell
                    .clock
                    .and_then(|c| self.net_map[c.0 as usize])
                    .map(|l| l.node);

                let latch_id = self
                    .aig
                    .add_latch_with_safety(d, None, clock, None, safety.clone());
                AigLit::new(latch_id)
            }

            // Tristate (model as buffer for now - full tristate needs Z support)
            CellFunction::Tristate => {
                let a = inputs.first().copied().unwrap_or(AigLit::false_lit());
                let en = inputs.get(1).copied().unwrap_or(AigLit::true_lit());
                // Model as: en ? a : 0 (simplified)
                self.aig.add_and(en, a)
            }

            // Power infrastructure cells - create BARRIER nodes to prevent cross-domain optimization
            CellFunction::LevelShifterLH => {
                let data = inputs.first().copied().unwrap_or(AigLit::false_lit());
                let barrier_id = self.aig.add_barrier_with_safety(
                    BarrierType::LevelShifterLH,
                    data,
                    None,
                    None,
                    None,
                    None,
                    safety.clone(),
                );
                AigLit::new(barrier_id)
            }

            CellFunction::LevelShifterHL => {
                let data = inputs.first().copied().unwrap_or(AigLit::false_lit());
                let barrier_id = self.aig.add_barrier_with_safety(
                    BarrierType::LevelShifterHL,
                    data,
                    None,
                    None,
                    None,
                    None,
                    safety.clone(),
                );
                AigLit::new(barrier_id)
            }

            CellFunction::AlwaysOnBuf => {
                let data = inputs.first().copied().unwrap_or(AigLit::false_lit());
                let barrier_id = self.aig.add_barrier_with_safety(
                    BarrierType::AlwaysOnBuf,
                    data,
                    None,
                    None,
                    None,
                    None,
                    safety.clone(),
                );
                AigLit::new(barrier_id)
            }

            CellFunction::IsolationAnd => {
                let data = inputs.first().copied().unwrap_or(AigLit::false_lit());
                let enable = inputs.get(1).copied();
                let barrier_id = self.aig.add_barrier_with_safety(
                    BarrierType::IsolationAnd,
                    data,
                    enable,
                    None,
                    None,
                    None,
                    safety.clone(),
                );
                AigLit::new(barrier_id)
            }

            CellFunction::IsolationOr => {
                let data = inputs.first().copied().unwrap_or(AigLit::false_lit());
                let enable = inputs.get(1).copied();
                let barrier_id = self.aig.add_barrier_with_safety(
                    BarrierType::IsolationOr,
                    data,
                    enable,
                    None,
                    None,
                    None,
                    safety.clone(),
                );
                AigLit::new(barrier_id)
            }

            CellFunction::IsolationLatch => {
                let d = inputs.first().copied().unwrap_or(AigLit::false_lit());
                let clock = cell
                    .clock
                    .and_then(|c| self.net_map[c.0 as usize])
                    .map(|l| l.node);

                let barrier_id = self.aig.add_barrier_with_safety(
                    BarrierType::IsolationLatch,
                    d,
                    None,
                    clock,
                    None,
                    None,
                    safety.clone(),
                );
                AigLit::new(barrier_id)
            }

            CellFunction::RetentionDff => {
                let d = inputs.first().copied().unwrap_or(AigLit::false_lit());
                let clock = cell
                    .clock
                    .and_then(|c| self.net_map[c.0 as usize])
                    .map(|l| l.node);

                let barrier_id = self.aig.add_barrier_with_safety(
                    BarrierType::RetentionDff,
                    d,
                    None,
                    clock,
                    None,
                    None,
                    safety.clone(),
                );
                AigLit::new(barrier_id)
            }

            CellFunction::RetentionDffR => {
                let d = inputs.first().copied().unwrap_or(AigLit::false_lit());
                let clock = cell
                    .clock
                    .and_then(|c| self.net_map[c.0 as usize])
                    .map(|l| l.node);
                let reset = cell.reset.and_then(|r| self.net_map[r.0 as usize]);

                let barrier_id = self.aig.add_barrier_with_safety(
                    BarrierType::RetentionDffR,
                    d,
                    None,
                    clock,
                    reset,
                    None,
                    safety.clone(),
                );
                AigLit::new(barrier_id)
            }

            CellFunction::PowerSwitchHeader => {
                let data = inputs.first().copied().unwrap_or(AigLit::true_lit());
                let barrier_id = self.aig.add_barrier_with_safety(
                    BarrierType::PowerSwitchHeader,
                    data,
                    None,
                    None,
                    None,
                    None,
                    safety.clone(),
                );
                AigLit::new(barrier_id)
            }

            CellFunction::PowerSwitchFooter => {
                let data = inputs.first().copied().unwrap_or(AigLit::true_lit());
                let barrier_id = self.aig.add_barrier_with_safety(
                    BarrierType::PowerSwitchFooter,
                    data,
                    None,
                    None,
                    None,
                    None,
                    safety.clone(),
                );
                AigLit::new(barrier_id)
            }

            // N-bit adders and MUX4 - complex cells decomposed elsewhere
            CellFunction::Adder(_) | CellFunction::Mux4 => {
                // These should be decomposed before reaching AIG builder
                // For now, just pass through first input
                inputs.first().copied().unwrap_or(AigLit::false_lit())
            }

            // FP32 operations - soft macros that bypass AIG synthesis
            CellFunction::FpAdd32
            | CellFunction::FpSub32
            | CellFunction::FpMul32
            | CellFunction::FpDiv32
            | CellFunction::FpLt32
            | CellFunction::FpGt32
            | CellFunction::FpLe32
            | CellFunction::FpGe32 => {
                // FP operations are handled as soft macros and not decomposed to AIGs
                // The SIR evaluator handles them as behavioral primitives
                inputs.first().copied().unwrap_or(AigLit::false_lit())
            }

            // I/O Pads - these are physical interface cells, pass through signal
            // InputPad: pad → core (data flows from external to internal)
            CellFunction::InputPad => {
                // First input is the pad signal, output is core signal
                inputs.first().copied().unwrap_or(AigLit::false_lit())
            }
            // OutputPad: core → pad (data flows from internal to external)
            CellFunction::OutputPad => {
                // First input is core signal, second is output enable
                inputs.first().copied().unwrap_or(AigLit::false_lit())
            }
            // BidirPad: bidirectional with OE
            CellFunction::BidirPad => {
                // First input is core_out signal
                inputs.first().copied().unwrap_or(AigLit::false_lit())
            }
            // ClockPad: low-jitter clock input
            CellFunction::ClockPad => inputs.first().copied().unwrap_or(AigLit::false_lit()),
            // PowerPad: VDD pad (no logic signal)
            CellFunction::PowerPad => {
                AigLit::true_lit() // Power is always "high"
            }
            // GroundPad: VSS pad (no logic signal)
            CellFunction::GroundPad => {
                AigLit::false_lit() // Ground is always "low"
            }
            // AnalogPad: analog pass-through
            CellFunction::AnalogPad => inputs.first().copied().unwrap_or(AigLit::false_lit()),
            // PowerPadLdo: LDO power pad with enable and power-good
            CellFunction::PowerPadLdo => {
                // First input is voltage input, second is enable
                // Output would be the regulated voltage and pgood
                inputs.first().copied().unwrap_or(AigLit::true_lit())
            }

            // LUT cells — FPGA primitives, should be partitioned out before AIG optimization
            CellFunction::Lut4 | CellFunction::Lut5 | CellFunction::Lut6 => {
                panic!(
                    "Cannot convert LUT cell to AIG — LUT cells should be partitioned out. \
                     LUT4/LUT6 are FPGA output primitives, not AIG input cells."
                );
            }

            CellFunction::Custom(name) => {
                panic!(
                    "Cannot convert Custom('{}') cell to AIG — should be partitioned out",
                    name
                );
            }

            // NCL Threshold Gates - These are stateful (hysteresis) and should not be
            // optimized through AIG. NCL circuits bypass the AIG optimization pass.
            CellFunction::CElement
            | CellFunction::Th12
            | CellFunction::Th22
            | CellFunction::Th13
            | CellFunction::Th23
            | CellFunction::Th33
            | CellFunction::Th14
            | CellFunction::Th24
            | CellFunction::Th34
            | CellFunction::Th44
            | CellFunction::Thmn { .. } => {
                panic!(
                    "Cannot convert NCL threshold gate '{:?}' to AIG. \
                     NCL circuits use state-holding gates with hysteresis that \
                     cannot be represented in combinational AIG. NCL designs \
                     should bypass AIG optimization.",
                    function
                );
            }

            CellFunction::NclCompletion { width } => {
                panic!(
                    "Cannot convert NCL completion detector (width={}) to AIG. \
                     NCL circuits should bypass AIG optimization.",
                    width
                );
            }

            CellFunction::Blackbox { name, .. } => {
                // Blackbox cells should not be converted to AIG - they should be
                // preserved as-is in the gate netlist. If we reach here, it means
                // the synthesis flow incorrectly tried to synthesize a blackbox.
                panic!(
                    "Cannot convert blackbox cell '{}' to AIG. \
                     Blackboxes should be preserved in the gate netlist.",
                    name
                );
            }
            CellFunction::DistRam16x4 => {
                panic!(
                    "Cannot convert distributed RAM cell to AIG. \
                     RAM cells should be preserved in the gate netlist."
                );
            }
            CellFunction::Ram => {
                // RAM cells should not be converted to AIG - they are
                // preserved as technology primitives in the gate netlist.
                panic!(
                    "Cannot convert RAM cell to AIG. \
                     RAM cells should be preserved in the gate netlist."
                );
            }
            CellFunction::Dsp => {
                // DSP cells should not be converted to AIG - they are
                // preserved as technology primitives in the gate netlist.
                panic!(
                    "Cannot convert DSP cell to AIG. \
                     DSP cells should be preserved in the gate netlist."
                )
            }
            CellFunction::ClkBuf => {
                panic!(
                    "Cannot convert clock buffer cell to AIG. \
                     Clock buffer cells should be preserved in the gate netlist."
                )
            }
            CellFunction::DelayBuf => {
                panic!(
                    "Cannot convert delay buffer cell to AIG. \
                     Delay cells are added after placement, as buffers."
                )
            }
            CellFunction::Diode => {
                panic!(
                    "Cannot convert an antenna diode to AIG. \
                     Diodes are added after routing and have no output."
                )
            }
            CellFunction::Pll => {
                panic!(
                    "Cannot convert PLL cell to AIG. \
                     PLL cells should be preserved in the gate netlist."
                )
            }
            CellFunction::ClkDiv => {
                panic!(
                    "Cannot convert clock divider cell to AIG. \
                     Clock divider cells should be preserved in the gate netlist."
                )
            }
        };

        // Map cell outputs to AIG literals
        for &output_net in &cell.outputs {
            self.net_map[output_net.0 as usize] = Some(output_lit);
            self.aig.register_net(output_net, output_lit);
        }
    }

    /// Get or create a literal for a net
    /// The function `table` of `pins` (bit `k` of a row is pin `k`)
    fn table_lit(&mut self, table: u64, pins: &[AigLit]) -> AigLit {
        let Some((&last, rest)) = pins.split_last() else {
            return if table & 1 == 1 {
                AigLit::true_lit()
            } else {
                AigLit::false_lit()
            };
        };
        let half = 1u32 << rest.len();
        let mask = if half >= 64 {
            u64::MAX
        } else {
            (1u64 << half) - 1
        };
        let low = self.table_lit(table & mask, rest);
        let high = self.table_lit((table >> half) & mask, rest);
        if low == high {
            low
        } else {
            self.aig.add_mux(last, high, low)
        }
    }

    fn get_or_create_net_lit(&mut self, net_id: GateNetId) -> AigLit {
        if let Some(lit) = self.net_map[net_id.0 as usize] {
            return lit;
        }

        let net = &self.netlist.nets[net_id.0 as usize];

        // Generic: check if driven by a constant tie cell (technology-independent)
        if let Some(driver_id) = net.driver {
            if let Some(cell) = self.netlist.get_cell(driver_id) {
                match &cell.function {
                    Some(CellFunction::TieLow) => {
                        let lit = AigLit::false_lit();
                        self.net_map[net_id.0 as usize] = Some(lit);
                        return lit;
                    }
                    Some(CellFunction::TieHigh) => {
                        let lit = AigLit::true_lit();
                        self.net_map[net_id.0 as usize] = Some(lit);
                        return lit;
                    }
                    _ => {}
                }
            }
        }

        // Fallback: name-based detection for nets without driver info
        // This fires for external netlists that lack tie cell drivers — emit a warning
        if net.name.contains("const_0") || net.name.contains("gnd") || net.name.contains("vss") {
            eprintln!(
                "warning: constant-low net '{}' detected by name only (no TieLow driver cell)",
                net.name
            );
            let lit = AigLit::false_lit();
            self.net_map[net_id.0 as usize] = Some(lit);
            return lit;
        }
        if net.name.contains("const_1") || net.name.contains("vdd") || net.name.contains("vcc") {
            eprintln!(
                "warning: constant-high net '{}' detected by name only (no TieHigh driver cell)",
                net.name
            );
            let lit = AigLit::true_lit();
            self.net_map[net_id.0 as usize] = Some(lit);
            return lit;
        }

        // Unknown net - treat as primary input
        // This can happen for nets that weren't explicitly added as inputs
        // but are referenced by cells (e.g., internal nets without drivers)
        let id = self.aig.add_input(net.name.clone(), Some(net_id));
        let lit = AigLit::new(id);
        self.net_map[net_id.0 as usize] = Some(lit);
        self.aig.register_net(net_id, lit);
        lit
    }

    /// Create AIG outputs
    fn build_outputs(&mut self) {
        for &net_id in &self.netlist.outputs {
            let net = &self.netlist.nets[net_id.0 as usize];
            let lit = self.get_or_create_net_lit(net_id);
            self.aig.add_output(net.name.clone(), lit);
        }
    }

    /// Parse cell function from cell type name
    fn parse_cell_function(&self, cell_type: &str) -> CellFunction {
        // First check for power domain cells (which have multi-part names like LVLSHIFT_LH_X1)
        let upper = cell_type.to_uppercase();

        // Check power domain cells first (need to check before stripping suffix)
        if upper.starts_with("LVLSHIFT_LH") || upper.starts_with("LVLSHIFTLH") {
            return CellFunction::LevelShifterLH;
        }
        if upper.starts_with("LVLSHIFT_HL") || upper.starts_with("LVLSHIFTHL") {
            return CellFunction::LevelShifterHL;
        }
        if upper.starts_with("ISO_AND") || upper.starts_with("ISOAND") {
            return CellFunction::IsolationAnd;
        }
        if upper.starts_with("ISO_OR") || upper.starts_with("ISOOR") {
            return CellFunction::IsolationOr;
        }
        if upper.starts_with("ISO_LATCH") || upper.starts_with("ISOLATCH") {
            return CellFunction::IsolationLatch;
        }
        if upper.starts_with("AON_BUF") || upper.starts_with("AONBUF") {
            return CellFunction::AlwaysOnBuf;
        }
        if upper.starts_with("RET_DFF_R") || upper.starts_with("RETDFFR") {
            return CellFunction::RetentionDffR;
        }
        if upper.starts_with("RET_DFF") || upper.starts_with("RETDFF") {
            return CellFunction::RetentionDff;
        }
        if upper.starts_with("PSW_HDR") || upper.starts_with("PSWHDR") {
            return CellFunction::PowerSwitchHeader;
        }
        if upper.starts_with("PSW_FTR") || upper.starts_with("PSWFTR") {
            return CellFunction::PowerSwitchFooter;
        }

        // Check tie cells (TIE_HIGH, TIE_LOW have underscore in name)
        if upper.starts_with("TIE_HIGH")
            || upper.starts_with("TIEHIGH")
            || upper.starts_with("TIEHI")
        {
            return CellFunction::TieHigh;
        }
        if upper.starts_with("TIE_LOW") || upper.starts_with("TIELOW") || upper.starts_with("TIELO")
        {
            return CellFunction::TieLow;
        }

        // Check I/O pad cells
        if upper.starts_with("IOPAD_IN")
            || upper.starts_with("INPUT_PAD")
            || upper.starts_with("IPAD")
        {
            return CellFunction::InputPad;
        }
        if upper.starts_with("IOPAD_OUT")
            || upper.starts_with("OUTPUT_PAD")
            || upper.starts_with("OPAD")
        {
            return CellFunction::OutputPad;
        }
        if upper.starts_with("IOPAD_BIDIR")
            || upper.starts_with("BIDIR_PAD")
            || upper.starts_with("IOPAD")
        {
            return CellFunction::BidirPad;
        }
        if upper.starts_with("IOPAD_CLK")
            || upper.starts_with("CLOCK_PAD")
            || upper.starts_with("CLKPAD")
        {
            return CellFunction::ClockPad;
        }
        if upper.starts_with("IOPAD_VDD")
            || upper.starts_with("POWER_PAD")
            || upper.starts_with("VDDPAD")
        {
            // Check for LDO variant first
            if upper.contains("LDO") {
                return CellFunction::PowerPadLdo;
            }
            return CellFunction::PowerPad;
        }
        if upper.starts_with("IOPAD_VSS")
            || upper.starts_with("GROUND_PAD")
            || upper.starts_with("VSSPAD")
            || upper.starts_with("GNDPAD")
        {
            return CellFunction::GroundPad;
        }
        if upper.starts_with("IOPAD_ANALOG")
            || upper.starts_with("ANALOG_PAD")
            || upper.starts_with("APAD")
        {
            return CellFunction::AnalogPad;
        }

        // Normalize name (remove drive strength suffix like _X1, _X2)
        let base_name = cell_type
            .split('_')
            .next()
            .unwrap_or(cell_type)
            .to_uppercase();

        match base_name.as_str() {
            "INV" | "NOT" => CellFunction::Inv,
            "BUF" | "BUFF" | "BUFFER" => CellFunction::Buf,
            "NAND2" => CellFunction::Nand2,
            "NAND3" => CellFunction::Nand3,
            "NAND4" => CellFunction::Nand4,
            "NOR2" => CellFunction::Nor2,
            "NOR3" => CellFunction::Nor3,
            "NOR4" => CellFunction::Nor4,
            "AND2" => CellFunction::And2,
            "AND3" => CellFunction::And3,
            "AND4" => CellFunction::And4,
            "OR2" => CellFunction::Or2,
            "OR3" => CellFunction::Or3,
            "OR4" => CellFunction::Or4,
            "XOR2" | "XOR" => CellFunction::Xor2,
            "XNOR2" | "XNOR" => CellFunction::Xnor2,
            "AOI21" => CellFunction::Aoi21,
            "AOI22" => CellFunction::Aoi22,
            "OAI21" => CellFunction::Oai21,
            "OAI22" => CellFunction::Oai22,
            "MUX2" | "MUX" => CellFunction::Mux2,
            "MUX4" => CellFunction::Mux4,
            "HA" | "HALFADDER" => CellFunction::HalfAdder,
            "FA" | "FULLADDER" => CellFunction::FullAdder,
            "DFF" | "DFFQ" => CellFunction::Dff,
            "DFFR" | "DFFRQ" => CellFunction::DffR,
            "DFFE" | "DFFEQ" => CellFunction::DffE,
            "DFFRE" | "DFFREQ" => CellFunction::DffRE,
            "LATCH" | "LAT" => CellFunction::Latch,
            "TRI" | "TRISTATE" | "TRIBUF" => CellFunction::Tristate,
            // Tie cells for constant outputs
            "TIE_HIGH" | "TIEHIGH" | "TIEHI" | "VDD" => CellFunction::TieHigh,
            "TIE_LOW" | "TIELOW" | "TIELO" | "VSS" | "GND" => CellFunction::TieLow,
            _ => CellFunction::Custom(cell_type.to_string()),
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::gate_netlist::{Cell, GateNet, GateNetlist};

    fn create_simple_netlist() -> GateNetlist {
        let mut netlist = GateNetlist::new("test".to_string(), "generic".to_string());

        // Add inputs
        let a = netlist.add_input("a".to_string());
        let b = netlist.add_input("b".to_string());

        // Add internal net
        let and_out = netlist.add_net(GateNet::new(GateNetId(0), "and_out".to_string()));

        // Add output
        let y = netlist.add_output("y".to_string());

        // Add AND gate
        let and_cell = Cell::new_comb(
            CellId(0),
            "AND2_X1".to_string(),
            "generic".to_string(),
            0.1,
            "top.and".to_string(),
            vec![a, b],
            vec![and_out],
        );
        netlist.add_cell(and_cell);

        // Add buffer to output
        let buf_cell = Cell::new_comb(
            CellId(0),
            "BUF_X1".to_string(),
            "generic".to_string(),
            0.05,
            "top.buf".to_string(),
            vec![and_out],
            vec![y],
        );
        netlist.add_cell(buf_cell);

        netlist
    }

    #[test]
    fn test_builder_basic() {
        let netlist = create_simple_netlist();
        let builder = AigBuilder::new(&netlist);
        let aig = builder.build();

        assert_eq!(aig.input_count(), 2);
        assert_eq!(aig.output_count(), 1);
        // Should have 1 AND node (buffer is pass-through)
        assert_eq!(aig.and_count(), 1);
    }

    #[test]
    fn test_builder_nand() {
        let mut netlist = GateNetlist::new("test".to_string(), "generic".to_string());

        let a = netlist.add_input("a".to_string());
        let b = netlist.add_input("b".to_string());
        let y = netlist.add_output("y".to_string());

        let nand_cell = Cell::new_comb(
            CellId(0),
            "NAND2_X1".to_string(),
            "generic".to_string(),
            0.1,
            "top.nand".to_string(),
            vec![a, b],
            vec![y],
        );
        netlist.add_cell(nand_cell);

        let builder = AigBuilder::new(&netlist);
        let aig = builder.build();

        assert_eq!(aig.and_count(), 1);
        // Output should be inverted
        let (_, out_lit) = &aig.outputs()[0];
        assert!(out_lit.inverted);
    }

    #[test]
    fn test_builder_xor() {
        let mut netlist = GateNetlist::new("test".to_string(), "generic".to_string());

        let a = netlist.add_input("a".to_string());
        let b = netlist.add_input("b".to_string());
        let y = netlist.add_output("y".to_string());

        let xor_cell = Cell::new_comb(
            CellId(0),
            "XOR2_X1".to_string(),
            "generic".to_string(),
            0.2,
            "top.xor".to_string(),
            vec![a, b],
            vec![y],
        );
        netlist.add_cell(xor_cell);

        let builder = AigBuilder::new(&netlist);
        let aig = builder.build();

        // XOR uses 3 AND gates
        assert_eq!(aig.and_count(), 3);
    }

    #[test]
    fn test_builder_with_dff() {
        let mut netlist = GateNetlist::new("test".to_string(), "generic".to_string());

        let clk = netlist.add_clock("clk".to_string());
        let d = netlist.add_input("d".to_string());
        let q = netlist.add_output("q".to_string());

        let dff_cell = Cell::new_seq(
            CellId(0),
            "DFF_X1".to_string(),
            "generic".to_string(),
            0.2,
            "top.dff".to_string(),
            vec![d],
            vec![q],
            clk,
            None,
        );
        netlist.add_cell(dff_cell);

        let builder = AigBuilder::new(&netlist);
        let aig = builder.build();

        assert_eq!(aig.latch_count(), 1);
        assert_eq!(aig.input_count(), 2); // clk and d
    }

    #[test]
    fn test_half_adder_in_aig_builder() {
        // HalfAdder cells are now handled by inferred function (no longer panic)
        let mut netlist = GateNetlist::new("test".to_string(), "generic".to_string());

        let a = netlist.add_input("a".to_string());
        let b = netlist.add_input("b".to_string());
        let sum = netlist.add_output("sum".to_string());
        let carry = netlist.add_output("carry".to_string());

        let ha_cell = Cell::new_comb(
            CellId(0),
            "HA_X1".to_string(),
            "generic".to_string(),
            0.2,
            "top.ha".to_string(),
            vec![a, b],
            vec![sum, carry],
        );
        netlist.add_cell(ha_cell);

        let builder = AigBuilder::new(&netlist);
        let _aig = builder.build(); // Should succeed (inferred HalfAdder)
    }

    #[test]
    fn test_full_adder_in_aig_builder() {
        // FullAdder cells are now handled by inferred function (no longer panic)
        let mut netlist = GateNetlist::new("test".to_string(), "generic".to_string());

        let a = netlist.add_input("a".to_string());
        let b = netlist.add_input("b".to_string());
        let cin = netlist.add_input("cin".to_string());
        let sum = netlist.add_output("sum".to_string());
        let cout = netlist.add_output("cout".to_string());

        let fa_cell = Cell::new_comb(
            CellId(0),
            "FA_X1".to_string(),
            "generic".to_string(),
            0.3,
            "top.fa".to_string(),
            vec![a, b, cin],
            vec![sum, cout],
        );
        netlist.add_cell(fa_cell);

        let builder = AigBuilder::new(&netlist);
        let _aig = builder.build(); // Should succeed (inferred FullAdder)
    }
}
