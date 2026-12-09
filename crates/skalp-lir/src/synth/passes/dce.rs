//! Dead Code Elimination Pass
//!
//! This pass removes nodes that do not contribute to any output.
//! It performs a backward traversal from outputs and removes any
//! nodes that are not reachable.
//!
//! # References
//!
//! - Standard compiler optimization technique.
//! - ABC User Guide: Dead node removal is part of `cleanup` and implicit in synthesis.

use super::{Pass, PassResult};
use crate::synth::{Aig, AigLit, AigNode, AigNodeId, BarrierType};
use indexmap::IndexMap;
use std::collections::HashSet;

/// Dead code elimination pass
pub struct Dce {
    /// Number of nodes removed
    removed_count: usize,
    /// Node mapping from old to new IDs (populated after run)
    node_map: Option<IndexMap<AigNodeId, AigLit>>,
}

/// Mark a node and its fanin cone as live
fn mark_live(aig: &Aig, node_id: AigNodeId, live: &mut HashSet<AigNodeId>) {
    if live.contains(&node_id) {
        return;
    }
    live.insert(node_id);

    if let Some(node) = aig.get_node(node_id) {
        for fanin in node.fanins() {
            mark_live(aig, fanin.node, live);
        }
    }
}

impl Dce {
    /// Create a new DCE pass
    pub fn new() -> Self {
        Self {
            removed_count: 0,
            node_map: None,
        }
    }

    /// Get the node mapping from old to new IDs (available after `run`)
    pub fn node_map(&self) -> Option<&IndexMap<AigNodeId, AigLit>> {
        self.node_map.as_ref()
    }
}

impl Default for Dce {
    fn default() -> Self {
        Self::new()
    }
}

impl Pass for Dce {
    fn name(&self) -> &str {
        "dce"
    }

    #[allow(clippy::type_complexity)]
    fn run(&mut self, aig: &mut Aig) -> PassResult {
        let mut result = PassResult::new(self.name());
        result.record_before(aig);

        self.removed_count = 0;

        // Mark all live nodes starting from outputs
        let mut live = HashSet::new();
        live.insert(AigNodeId::FALSE); // Constant is always live

        for (_, lit) in aig.outputs() {
            mark_live(aig, lit.node, &mut live);
        }

        // Also mark latches/barriers as live (their outputs might feed back)
        // and mark their clock/reset inputs as live (not included in fanins())
        for (id, node) in aig.iter_nodes() {
            match node {
                AigNode::Latch {
                    data: _,
                    clock,
                    reset,
                    ..
                } => {
                    live.insert(id);
                    for fanin in node.fanins() {
                        mark_live(aig, fanin.node, &mut live);
                    }
                    // The clock is a node and the reset a literal; mark both
                    // cones (marking a node live first would stop `mark_live`
                    // at it, leaving the logic that computes it dead)
                    if let Some(clk) = clock {
                        mark_live(aig, *clk, &mut live);
                    }
                    if let Some(rst) = reset {
                        mark_live(aig, rst.node, &mut live);
                    }
                }
                AigNode::Barrier { clock, reset, .. } => {
                    live.insert(id);
                    for fanin in node.fanins() {
                        mark_live(aig, fanin.node, &mut live);
                    }
                    if let Some(clk) = clock {
                        mark_live(aig, *clk, &mut live);
                    }
                    if let Some(rst) = reset {
                        mark_live(aig, rst.node, &mut live);
                    }
                }
                _ => {}
            }
        }

        // Count dead nodes
        let total_nodes = aig.node_count();
        let live_nodes = live.len();
        self.removed_count = total_nodes.saturating_sub(live_nodes);

        // If no dead nodes, return early with identity map
        if self.removed_count == 0 {
            let mut identity_map = IndexMap::new();
            for (id, _) in aig.iter_nodes() {
                identity_map.insert(id, AigLit::new(id));
            }
            identity_map.insert(AigNodeId::FALSE, AigLit::false_lit());
            self.node_map = Some(identity_map);
            result.record_after(aig);
            return result;
        }

        // Build new AIG with only live nodes using two-phase approach for sequential circuits:
        // Phase 1: Process inputs, pre-create latches/barriers, then process AND nodes
        // Phase 2: Update latch/barrier data with resolved values
        let mut new_aig = Aig::new(aig.name.clone());
        let mut node_map: IndexMap<AigNodeId, AigLit> = IndexMap::new();

        // Map constant
        node_map.insert(AigNodeId::FALSE, AigLit::false_lit());

        // Collect latches and barriers for two-phase processing
        let mut latch_ids: Vec<(
            AigNodeId,
            AigLit,
            Option<bool>,
            Option<AigNodeId>,
            Option<AigLit>,
        )> = Vec::new();
        let mut barrier_ids: Vec<(
            AigNodeId,
            BarrierType,
            AigLit,
            Option<AigLit>,
            Option<AigNodeId>,
            Option<AigLit>,
            Option<bool>,
        )> = Vec::new();

        // Phase 1a: Process inputs FIRST (must be in node_map before latches reference them)
        for (id, node) in aig.iter_nodes() {
            if !live.contains(&id) {
                continue;
            }
            if let AigNode::Input {
                name, source_net, ..
            } = node
            {
                let safety = aig.get_safety_info(id).cloned().unwrap_or_default();
                let new_id = new_aig.add_input_with_safety(name.clone(), *source_net, safety);
                node_map.insert(id, AigLit::new(new_id));
            }
        }

        // Propagate clock/reset input metadata to new AIG
        new_aig.copy_clock_reset_metadata(aig, &node_map);

        // Phase 1a': Pre-create latches and barriers (now clock/reset inputs are in node_map)
        for (id, node) in aig.iter_nodes() {
            if !live.contains(&id) {
                continue;
            }
            match node {
                AigNode::Latch {
                    data,
                    init,
                    clock,
                    reset,
                    sync_reset,
                    clock_falling,
                    timing,
                } => {
                    // Pre-create latch with placeholder data
                    let new_clock = clock.and_then(|c| node_map.get(&c).map(|lit| lit.node));
                    let new_reset = reset
                        .and_then(|r| node_map.get(&r.node).map(|lit| lit.invert_if(r.inverted)));
                    let safety = aig.get_safety_info(id).cloned().unwrap_or_default();
                    let new_id = new_aig.add_latch_with_safety(
                        AigLit::false_lit(),
                        *init,
                        new_clock,
                        new_reset,
                        safety,
                    );
                    if *sync_reset {
                        new_aig.mark_latch_sync_reset(new_id);
                    }
                    if *clock_falling {
                        new_aig.mark_latch_clock_falling(new_id);
                    }
                    new_aig.set_latch_timing(new_id, *timing);
                    new_aig.copy_latch_name(new_id, aig, id);
                    node_map.insert(id, AigLit::new(new_id));
                    latch_ids.push((id, *data, *init, *clock, *reset));
                }
                AigNode::Barrier {
                    barrier_type,
                    data,
                    enable,
                    clock,
                    reset,
                    init,
                } => {
                    // Pre-create barrier with placeholder data
                    let new_clock = clock.and_then(|c| node_map.get(&c).map(|lit| lit.node));
                    let new_reset = reset
                        .and_then(|r| node_map.get(&r.node).map(|lit| lit.invert_if(r.inverted)));
                    let safety = aig.get_safety_info(id).cloned().unwrap_or_default();
                    let new_id = new_aig.add_barrier_with_safety(
                        barrier_type.clone(),
                        AigLit::false_lit(),
                        None,
                        new_clock,
                        new_reset,
                        *init,
                        safety,
                    );
                    node_map.insert(id, AigLit::new(new_id));
                    barrier_ids.push((
                        id,
                        barrier_type.clone(),
                        *data,
                        *enable,
                        *clock,
                        *reset,
                        *init,
                    ));
                }
                _ => {
                    // Const, Input, And handled elsewhere
                }
            }
        }

        // Phase 1b: Process AND nodes (now latch outputs are in node_map)
        for (id, node) in aig.iter_nodes() {
            if !live.contains(&id) {
                continue;
            }

            if let AigNode::And { left, right } = node {
                let new_left = resolve_lit(&node_map, *left);
                let new_right = resolve_lit(&node_map, *right);

                let safety = aig.get_safety_info(id).cloned().unwrap_or_default();
                let new_lit = new_aig.add_and_with_safety(new_left, new_right, safety);
                node_map.insert(id, new_lit);
            }
        }

        // Phase 2: Update latch/barrier data with resolved values
        for (id, data, _init, clock, reset) in latch_ids {
            let new_node_id = node_map.get(&id).map(|lit| lit.node).unwrap();
            let new_data = resolve_lit(&node_map, data);
            new_aig.update_latch_data(new_node_id, new_data);
            let new_clock = clock.and_then(|c| node_map.get(&c).map(|l| l.node));
            let new_reset =
                reset.and_then(|r| node_map.get(&r.node).map(|l| l.invert_if(r.inverted)));
            new_aig.set_sequential_controls(new_node_id, new_clock, new_reset);
        }

        for (id, _barrier_type, data, enable, clock, reset, _init) in barrier_ids {
            let new_node_id = node_map.get(&id).map(|lit| lit.node).unwrap();
            let new_data = resolve_lit(&node_map, data);
            let new_enable = enable.map(|e| resolve_lit(&node_map, e));
            new_aig.update_barrier_data(new_node_id, new_data, new_enable);
            let new_clock = clock.and_then(|c| node_map.get(&c).map(|l| l.node));
            let new_reset =
                reset.and_then(|r| node_map.get(&r.node).map(|l| l.invert_if(r.inverted)));
            new_aig.set_sequential_controls(new_node_id, new_clock, new_reset);
        }

        // Copy outputs with resolved literals
        for (name, lit) in aig.outputs() {
            let new_lit = resolve_lit(&node_map, *lit);
            new_aig.add_output(name.clone(), new_lit);
        }

        // Store the node mapping for external use (e.g., remapping latch decompositions)
        self.node_map = Some(node_map);

        // Replace the AIG
        *aig = new_aig;

        result.record_after(aig);
        result.add_extra("removed", &self.removed_count.to_string());
        result
    }
}

/// Resolve a literal through the node mapping, returning None if the node was removed.
pub fn try_resolve_lit(map: &IndexMap<AigNodeId, AigLit>, lit: AigLit) -> Option<AigLit> {
    if lit.node == AigNodeId::FALSE {
        return Some(lit);
    }
    map.get(&lit.node).map(|&mapped| {
        if lit.inverted {
            mapped.invert()
        } else {
            mapped
        }
    })
}

/// Resolve a literal through the node mapping
fn resolve_lit(map: &IndexMap<AigNodeId, AigLit>, lit: AigLit) -> AigLit {
    if lit.node == AigNodeId::FALSE {
        return lit;
    }
    if let Some(&mapped) = map.get(&lit.node) {
        if lit.inverted {
            mapped.invert()
        } else {
            mapped
        }
    } else {
        panic!(
            "resolve_lit: node {:?} not found in map — likely forward reference \
             from apply_substitutions without topological rebuild",
            lit.node
        );
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// A flip-flop clocked by logic of its own output (and of another
    /// flip-flop), reset by logic too: the logic computing the clock and the
    /// reset stays, all of it, though no output reads it. Marking the clock
    /// node live before walking its cone used to stop the walk there, and
    /// the rebuild then met a gate whose inputs had been removed.
    #[test]
    fn dce_keeps_the_logic_of_a_computed_clock_and_reset() {
        let mut aig = Aig::new("ring".to_string());
        let go = aig.add_input("go".to_string(), None);
        let a = aig.add_latch(AigLit::false_lit(), Some(false), None, None);
        let b = aig.add_latch(AigLit::false_lit(), Some(false), None, None);
        // clock = !(a ^ b) & go, built from three gates
        let x1 = aig.add_and(AigLit::new(a), AigLit::new(b).invert());
        let x2 = aig.add_and(AigLit::new(a).invert(), AigLit::new(b));
        let xnor = aig.add_and(x1.invert(), x2.invert());
        let clock = aig.add_and(xnor, AigLit::new(go));
        // reset = a & go
        let reset = aig.add_and(AigLit::new(a), AigLit::new(go));
        aig.update_latch_data(a, AigLit::new(a).invert());
        aig.set_sequential_controls(a, Some(clock.node), Some(reset));
        aig.update_latch_data(b, AigLit::new(b).invert());
        aig.set_sequential_controls(b, Some(clock.node), None);
        // A gate nothing reads
        aig.add_and(AigLit::new(go), AigLit::new(b));
        let ands = aig.and_count();

        let mut pass = Dce::new();
        pass.run(&mut aig);

        // Only the unread gate goes; the clock is still the same function
        assert_eq!(aig.and_count(), ands - 1);
        let latches: Vec<_> = aig
            .iter_nodes()
            .filter_map(|(_, n)| match n {
                AigNode::Latch { clock, reset, .. } => Some((*clock, *reset)),
                _ => None,
            })
            .collect();
        assert_eq!(latches.len(), 2);
        let (Some(clk), Some(_)) = latches[0] else {
            panic!("the first latch lost its clock or reset: {latches:?}");
        };
        assert_eq!(latches[1].0, Some(clk));
        assert!(matches!(aig.get_node(clk), Some(AigNode::And { .. })));
    }

    #[test]
    fn test_dce_removes_dead_nodes() {
        let mut aig = Aig::new("test".to_string());
        let a = aig.add_input("a".to_string(), None);
        let b = aig.add_input("b".to_string(), None);
        let c = aig.add_input("c".to_string(), None);

        // Create some AND gates
        let ab = aig.add_and(AigLit::new(a), AigLit::new(b)); // Used
        let bc = aig.add_and(AigLit::new(b), AigLit::new(c)); // Dead

        // Only output ab
        aig.add_output("y".to_string(), ab);

        let before_ands = aig.and_count();
        assert_eq!(before_ands, 2);

        let mut pass = Dce::new();
        let result = pass.run(&mut aig);

        // bc should be removed
        assert_eq!(aig.and_count(), 1);
        assert!(result.changed);
    }

    #[test]
    fn test_dce_keeps_all_used() {
        let mut aig = Aig::new("test".to_string());
        let a = aig.add_input("a".to_string(), None);
        let b = aig.add_input("b".to_string(), None);

        let ab = aig.add_and(AigLit::new(a), AigLit::new(b));
        aig.add_output("y".to_string(), ab);

        let before_ands = aig.and_count();

        let mut pass = Dce::new();
        let result = pass.run(&mut aig);

        // Nothing should be removed
        assert_eq!(aig.and_count(), before_ands);
    }

    #[test]
    fn test_dce_with_chain() {
        let mut aig = Aig::new("test".to_string());
        let a = aig.add_input("a".to_string(), None);
        let b = aig.add_input("b".to_string(), None);
        let c = aig.add_input("c".to_string(), None);

        // Chain: a & b -> (a&b) & c
        let ab = aig.add_and(AigLit::new(a), AigLit::new(b));
        let abc = aig.add_and(ab, AigLit::new(c));

        // Dead chain: b & c
        let _bc = aig.add_and(AigLit::new(b), AigLit::new(c));

        aig.add_output("y".to_string(), abc);

        assert_eq!(aig.and_count(), 3);

        let mut pass = Dce::new();
        let result = pass.run(&mut aig);

        // Only ab and abc should remain
        assert_eq!(aig.and_count(), 2);
        assert!(result.changed);
    }
}
